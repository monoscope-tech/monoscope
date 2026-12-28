-- | Ingestion end to end: OTLP logs, traces and metrics (resource and header auth) → PG and
-- TimeFusion rows → explorer, chart and session reads → trace-session propagation →
-- semantic-convention normalisation and endpoint identity → SDK request messages → extraction
-- worker → the dual-write failure contract and DLQ replay → Kafka consumer polling and commits.
module Opentelemetry.IngestionSpec (spec) where

import BackgroundJobs qualified
import Control.Concurrent.STM (check, stateTVar)
import Control.Exception (ErrorCall (..), evaluate)
import Control.Lens ((%~), (.~), (?~), (^.))
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Lens qualified as AEL
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Cache qualified as Cache
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Sleep (sleepMicros)
import Data.HashMap.Strict qualified as HM
import Data.List (isInfixOf)
import Data.List qualified as L
import Data.Map qualified as Map
import Data.Pool (withResource)
import Data.ProtoLens (defMessage, encodeMessage)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime, getCurrentTime, nominalDay)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUIDV4
import Data.Vector qualified as V
import Database.PostgreSQL.Simple (Query, execute_)
import Effectful (Eff, IOE, (:>))
import Effectful.Concurrent.Async (concurrently)
import Effectful.Dispatch.Dynamic (interpose, interpret, passthrough)
import Effectful.Error.Static (catchError, runErrorNoCallStack, throwError)
import Hasql.Errors qualified as HE
import Hasql.Interpolate qualified as HI
import Hasql.Pool qualified as HP
import Kafka.Consumer qualified as K
import Kafka.Effectful qualified as KE
import Kafka.Effectful.Consumer.Effect (KafkaConsumer (..))
import Kafka.Effectful.Producer.Effect (KafkaProducer (..))
import Kafka.Producer qualified as KP
import Ki qualified
import Log.Data (LogMessage (..))
import Models.Apis.Endpoints qualified as Endpoints
import Models.Apis.LogQueries qualified as LogQueries
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.Telemetry qualified as Telemetry hiding (BulkCol (..))
import Network.GRPC.Client (Address (..), ConnParams (..), Server (..), recvFinalOutput, sendFinalInput, sendNextInput, withConnection, withRPC)
import Network.GRPC.Common (GrpcError (..), GrpcException (..), NoMetadata, RequestMetadata, ResponseInitialMetadata, ResponseTrailingMetadata)
import Network.GRPC.Common.Binary (RawRpc)
import Network.GRPC.Common.Compression qualified as Compr
import Network.GRPC.Common.Protobuf (Proto (..))
import Network.GRPC.Server.Run (InsecureConfig (..), ServerConfig (..), runServerWithHandlers)
import Network.HTTP.Types (status200, status503, statusCode)
import Network.Socket qualified as NS
import Network.Wai (RequestBodyLength (..), requestBodyLength, requestMethod, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Test (SRequest (..), defaultRequest, runSession, setPath, simpleStatus, srequest)
import OpenTelemetry.Instrumentation.Hasql qualified as OHasql
import OpenTelemetry.Trace (SpanKind (Consumer))
import OpenTelemetry.Trace.Core (SpanHot (hotName))
import Opentelemetry.OtlpServer qualified as OtlpServer
import Pages.Charts.Charts qualified as Charts
import Pages.LogExplorer.Log qualified as Log
import Pages.Replay qualified as Replay
import Pages.Telemetry qualified as TelemetryPage
import Pkg.DeriveUtils (AesonText (..), mkHasqlPool, rawSql)
import Pkg.Drain qualified as Drain
import Pkg.ExtractionWorker qualified as ExtractionWorker
import Pkg.IngestBudget qualified as IngestBudget
import Pkg.QueryCache qualified as QueryCache
import Pkg.Queue qualified as Queue
import Pkg.TestUtils
import ProcessMessage (PathClassifier (..), emptyPathClassifier, processMessages, processSpanToEntities, stampHashesAtIngest)
import Proto.Opentelemetry.Proto.Collector.Logs.V1.LogsService_Fields qualified as LSF
import Proto.Opentelemetry.Proto.Collector.Metrics.V1.MetricsService qualified as MS
import Proto.Opentelemetry.Proto.Collector.Metrics.V1.MetricsService_Fields qualified as MSF
import Proto.Opentelemetry.Proto.Collector.Trace.V1.TraceService_Fields qualified as TSF
import Proto.Opentelemetry.Proto.Common.V1.Common qualified as PC
import Proto.Opentelemetry.Proto.Common.V1.Common_Fields qualified as PCF
import Proto.Opentelemetry.Proto.Logs.V1.Logs_Fields qualified as PLF
import Proto.Opentelemetry.Proto.Metrics.V1.Metrics qualified as PM
import Proto.Opentelemetry.Proto.Metrics.V1.Metrics_Fields qualified as PMF
import Proto.Opentelemetry.Proto.Resource.V1.Resource_Fields qualified as PRF
import Proto.Opentelemetry.Proto.Trace.V1.Trace qualified as PT
import Proto.Opentelemetry.Proto.Trace.V1.Trace_Fields qualified as PTF
import Relude.Unsafe qualified as Unsafe
import Servant (ServerError (..))
import System.Config (AuthContext (..), EnvConfig (..))
import System.Config qualified as Config
import System.IO qualified as IO
import System.Process.Typed qualified as Process
import System.Server qualified as Server
import System.Timeout (timeout)
import System.Types (ATBackgroundCtx, runBackground)
import UnliftIO.Async (Async, race_, wait, withAsync)
import UnliftIO.Concurrent (forkIO, threadDelay)
import UnliftIO.Exception (bracket, finally, throwIO, try)
import Utils (toXXHash)


-- | The logs Export method as raw bytes, so a test can send any payload with any compression.
type OtlpLogsRaw = RawRpc "opentelemetry.proto.collector.logs.v1.LogsService" "Export"


type instance RequestMetadata OtlpLogsRaw = NoMetadata
type instance ResponseInitialMetadata OtlpLogsRaw = NoMetadata
type instance ResponseTrailingMetadata OtlpLogsRaw = NoMetadata


spec :: Spec
spec = do
  it "pure transforms: redaction, endpoint identity, and http.route as the framework's matched route" do
    let now = frozenTime
        redacted =
          Telemetry.redactOtelSpan
            (emptySpan now)
              { Telemetry.attributes = Just $ AesonText $ Map.singleton "http.request.headers.authorization" (AE.Array $ V.singleton $ AE.String "Bearer secret")
              , Telemetry.resource = Just $ AesonText $ Map.singleton "cookie" (AE.String "session-secret")
              , Telemetry.body = Just $ AesonText $ AE.object ["password" AE..= ("secret" :: Text)]
              , Telemetry.events = Just $ AesonText $ AE.object ["set-cookie" AE..= ("session-secret" :: Text)]
              }
    (redacted.attributes >>= \(AesonText m) -> Map.lookup "http.request.headers.authorization" m) `shouldBe` Just (AE.Array $ V.singleton $ AE.String "[REDACTED]")
    (redacted.resource >>= \(AesonText m) -> Map.lookup "cookie" m) `shouldBe` Just (AE.String "[REDACTED]")
    (redacted.body <&> \(AesonText v) -> v) `shouldBe` Just (AE.object ["password" AE..= ("[REDACTED]" :: Text)])
    (redacted.events <&> \(AesonText v) -> v) `shouldBe` Just (AE.object ["set-cookie" AE..= ("[REDACTED]" :: Text)])
    -- An unparseable project_id used to be `Unsafe.fromJust . UUID.fromText`, crashing the
    -- whole batch; the owning ProjectId is threaded in typed instead.
    let entities c sp = processSpanToEntities c testPid sp
        mints c sp = isJust $ (\(mk, _, _, _) -> mk UUID.nil) (entities c sp)
        rootSpan = (emptySpan now){Telemetry.name = Just "GET /"}
    fmap (.projectId) ((\(mk, _, _, _) -> mk UUID.nil) $ entities emptyPathClassifier rootSpan{Telemetry.project_id = "not-a-uuid"}) `shouldBe` Just testPid
    -- isNewEndpoint reads knownHashes: a hash already there is not re-minted.
    hashOf <- maybe (fail "no endpoint hash stamped") pure $ (\(_, hs, _, _) -> hs V.!? 0) (entities emptyPathClassifier rootSpan)
    (mints emptyPathClassifier rootSpan, mints emptyPathClassifier{knownHashes = fromList [hashOf]} rootSpan) `shouldBe` (True, False)
    -- A browser fetch to another site (a consent banner's CDN) is a third party's API; the page's own api.* subdomain is the project's.
    let browserFetch :: Text -> Telemetry.OtelLogsAndSpans
        browserFetch h = (emptySpan now){Telemetry.kind = Just "client", Telemetry.attributes = Just $ AesonText $ Map.fromList [("http", AE.object ["host" AE..= (h :: Text), "request" AE..= AE.object ["method" AE..= ("GET" :: Text)], "route" AE..= ("/logo.svg" :: Text)]), ("page", AE.object ["url" AE..= ("https://app.monoscope.tech/p/1" :: Text)])]}
    map (mints emptyPathClassifier . browserFetch) ["cdn.cookielaw.org", "api.monoscope.tech"] `shouldBe` [False, True]
    let pathOf c sp = (\(_, _, np, _) -> np) $ entities c sp
        fwHashOf c sp = (\(_, _, _, fw) -> fw) $ entities c sp
        stampOne sp = V.head $ stampHashesAtIngest (one (testPid, Projects.defaultProjectCache)) (V.singleton sp)
        attrsOf row = maybe (fail "missing stamped attributes") (\(AesonText m) -> pure m) row.attributes
        endpointAttr r inferred = Just (AE.object ["endpoint" AE..= AE.object ["route" AE..= (r :: Text), "route_inferred" AE..= inferred]])
        storesPath = "/api/stores/6a42926ba6838426a09a58c0/business-hours"
    -- A batch's route declarations stay within their own project.
    let otherPid = UUIDId $ UUID.fromWords 1 2 3 4
        declaredElsewhere = (route "/api/stores/:id/business-hours" storesPath now){Telemetry.project_id = otherPid.toText}
        stamped = stampHashesAtIngest (HM.fromList [(testPid, Projects.defaultProjectCache), (otherPid, Projects.defaultProjectCache)]) $ V.fromList [declaredElsewhere, route "" storesPath now]
    ((.hashes) <$> stamped V.!? 1) `shouldBe` Just (Just $ V.singleton $ toXXHash $ testPid.toText <> "GET" <> "/api/stores/{uuid}/business-hours")
    -- Legacy host and lower-case method are canonicalised for endpoint filters.
    legacy <- attrsOf $ stampOne (emptySpan now){Telemetry.kind = Just "client", Telemetry.attributes = Just $ AesonText $ Map.fromList [("http", AE.object ["request" AE..= AE.object ["method" AE..= ("post" :: Text)]]), ("net", AE.object ["host" AE..= AE.object ["name" AE..= ("integrations.routelift.com" :: Text)]]), ("url", AE.object ["path" AE..= ("/v1/deliveries/estimate/v2" :: Text)])]}
    (Map.lookup "server" legacy, Map.lookup "url" legacy, Map.lookup "http" legacy, Map.lookup "monoscope" legacy)
      `shouldBe` (Just (AE.object ["address" AE..= ("integrations.routelift.com" :: Text)]), Just (AE.object ["path" AE..= ("/v1/deliveries/estimate/v2" :: Text)]), Just (AE.object ["request" AE..= AE.object ["method" AE..= ("POST" :: Text), "method_original" AE..= ("post" :: Text)], "route" AE..= ("/v1/deliveries/estimate/v2" :: Text)]), endpointAttr "/v1/deliveries/estimate/v2" True)
    -- A client url.template defines the inferred route.
    let templated = stampOne (emptySpan now){Telemetry.kind = Just "client", Telemetry.attributes = Just $ AesonText $ Map.fromList [("http", AE.object ["request" AE..= AE.object ["method" AE..= ("GET" :: Text)]]), ("url", AE.object ["path" AE..= ("/orders/42" :: Text), "template" AE..= ("/orders/{id}" :: Text)])]}
    templated.hashes `shouldBe` Just (V.singleton $ toXXHash $ testPid.toText <> "GET/orders/{id}")
    templatedAttrs <- attrsOf templated
    (Map.lookup "http" templatedAttrs, Map.lookup "url" templatedAttrs, Map.lookup "monoscope" templatedAttrs)
      `shouldBe` (Just (AE.object ["request" AE..= AE.object ["method" AE..= ("GET" :: Text)], "route" AE..= ("/orders/{id}" :: Text)]), Just (AE.object ["path" AE..= ("/orders/42" :: Text), "template" AE..= ("/orders/{id}" :: Text)]), endpointAttr "/orders/{id}" True)
    -- Django's named-group regex used to be truncated at "(?P<" into 162 bogus endpoints; it
    -- becomes its own canonical template, which discovery may never merge away.
    let django = route "api/v1/wallets/(?P<pk>[^/.]+)/initiate_bank_transfer/$" "/api/v1/wallets/75261113-6245-431c-a1d0-bb45bcb9f7e4/initiate_bank_transfer/" now
    (pathOf emptyPathClassifier django, fwHashOf emptyPathClassifier django) `shouldBe` (Just "/api/v1/wallets/{pk}/initiate_bank_transfer/", Just (toXXHash $ testPid.toText <> "GET" <> "/api/v1/wallets/{pk}/initiate_bank_transfer/"))
    -- A project already holding the flattened row keeps it rather than re-minting under the framework's name.
    let flattened = route "/v1/rates/:id/history" "/v1/rates/8821/history" now
        known = emptyPathClassifier{knownHashes = fromList [toXXHash $ testPid.toText <> "GET" <> "/v1/rates/{param}/history"]}
    (pathOf known flattened, fwHashOf known flattened) `shouldBe` (Just "/v1/rates/{param}/history", Nothing)
    -- Old SDKs sent concrete URLs as http.route: not authority, so id heuristics still run.
    let concrete = route "/users/550e8400-e29b-41d4-a716-446655440000" "/users/550e8400-e29b-41d4-a716-446655440000" now
    (pathOf emptyPathClassifier concrete, fwHashOf emptyPathClassifier concrete) `shouldBe` (Just "/users/{uuid}", Nothing)
    -- A catch-all with no literal segment would swallow every path of its length.
    fwHashOf emptyPathClassifier (route "/{path}" "/anything" now) `shouldBe` Nothing

  it "pure transforms: drain batch membership and trace-session cache eviction" do
    let batch = V.fromList [("first", "Connected to database primary"), ("second", "Connected to database replica"), ("third", "Connected to database <*> <*>")]
        build = Drain.buildDrainBatch (V.fromList . T.words . snd) fst (Just . snd)
        (tree, patterns) = build Drain.emptyDrainTree batch frozenTime
        merged = Drain.mergeByJaccard Drain.jaccardMergeThreshold patterns
        members = concatMap (V.toList . (.logIds)) . V.toList
        frequency = sum . map (.frequency) . V.toList
    (V.length merged, frequency merged) `shouldBe` (1, 3)
    members merged `shouldMatchList` ["first", "second", "third"]
    V.all (V.null . (.logIds)) (Drain.getAllLogGroups tree) `shouldBe` True
    frequency (snd $ build tree (V.singleton ("fourth", "Connected to database backup")) frozenTime) `shouldBe` 1
    let evictionBatch = V.fromList [(show n, "event a" <> show n <> " b" <> show n <> " c" <> show n) | n <- [1 .. 1002 :: Int]]
        (bounded, evicted) = build Drain.emptyDrainTree evictionBatch frozenTime
        repeated = V.fromList [(show n, "same event") | n <- [1 .. 600 :: Int]]
    V.length (Drain.getAllLogGroups bounded) `shouldBe` 1000
    members evicted `shouldMatchList` V.toList (V.map fst evictionBatch)
    members (snd $ build Drain.emptyDrainTree repeated frozenTime) `shouldMatchList` V.toList (V.map fst repeated)
    -- 300s idle evicts t0; then an LRU cap of 1 keeps only the newest.
    cache <- QueryCache.newTraceSessionCache
    let info t = QueryCache.TraceSessionInfo (Just "s") Nothing Nothing Nothing Nothing t
        now = addUTCTime 400 frozenTime
    atomicModifyIORef' cache $ const (HM.fromList [(("p", "tr" <> show i), info (addUTCTime (100 * fromIntegral i) frozenTime)) | i <- [0 .. 2 :: Int]], ())
    QueryCache.evictStaleEntries cache 300 10 now `shouldReturn` 1
    sort . HM.keys <$> readIORef cache `shouldReturn` [("p", "tr1"), ("p", "tr2")]
    QueryCache.evictStaleEntries cache 300 1 now `shouldReturn` 1
    HM.keys <$> readIORef cache `shouldReturn` [("p", "tr2")]

  around withTestResources do
    it "logs and traces: resource and header auth across keys, invalid keys rejected, minted ids, explorer and chart reads, bulk insert" \tr -> do
      pid <- createTestProject tr "otlp-ingest"
      other <- createTestProject tr "otlp-other"
      keys@(k1 : k2 : _) <- traverse (createTestAPIKey tr pid) ["key-1", "key-2", "key-3"]
      otherKey <- createTestAPIKey tr other "other-key"
      for_ (zip3 keys ["Log from key 1", "Log from key 2", "Log from key 3"] ["GET /api/users", "POST /api/posts", "DELETE /api/comments"]) \(key, body, name) ->
        ingestLog tr key body frozenTime >> ingestTrace tr key name frozenTime
      -- Header-only records carry no resource key; they land in the header key's project.
      ingestLogWithHeader tr k1 "Log via header auth" frozenTime
      ingestTraceWithHeader tr k1 "GET /api/header-auth" frozenTime
      -- Resource and header keys are both resolved; the record follows its resource key.
      runTestBg frozenTime tr $ OtlpServer.processLogsRequest (Just otherKey) (createOtelLogAtTime k2 ["Dual auth log"] frozenTime)
      for_ ([0 .. 5] :: [Int]) \i -> ingestLog tr k1 "Log entry" (addUTCTime (fromIntegral (i * 60)) frozenTime)
      let unauthenticated = \case GrpcException{grpcError = GrpcUnauthenticated} -> True; _ -> False
      OtlpServer.logsServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto $ createOtelLogAtTime "invalid-key-that-does-not-exist" ["Should not be stored"] frozenTime) `shouldThrow` unauthenticated
      traceReq <- createOtelTraceAtTime "" "Test Span" frozenTime
      OtlpServer.traceServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto traceReq) `shouldThrow` unauthenticated
      OtlpServer.metricsServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto $ createGaugeMetricAtTime "definitely-not-a-valid-key" [] [] "rejected.metric" 99.9 frozenTime) `shouldThrow` unauthenticated
      runTestBg frozenTime tr (OtlpServer.processLogsRequest (Just "invalid-header-key") (createOtelLogAtTime "" ["Should not be stored"] frozenTime)) `shouldThrow` unauthenticated
      -- otlpExport_manyDistinctKeys_isRefused: every distinct key in one export cost a lookup.
      let manyKeys = createOtelLogAtTime k1 ["many keys"] frozenTime & LSF.resourceLogs %~ \rls -> [rl & PLF.resource . PRF.attributes .~ [mkAttr "at-project-key" (T.justifyLeft 48 'k' (show i))] | i <- [1 .. 64 :: Int], rl <- rls] <> rls
          invalidArgument = \case GrpcException{grpcError = GrpcInvalidArgument} -> True; _ -> False
      OtlpServer.logsServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto manyKeys) `shouldThrow` invalidArgument
      -- An at-project-id alone wrote into any project whose UUID was known; only OTLP_KEYLESS_PROJECT_IDS keep it.
      legacy <- createTestProject tr "legacy sender"
      let keylessCtx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.otlpKeylessProjectIds = [legacy]}}
          byIdOnly p = OtlpServer.logsServiceExport tr.trLogger keylessCtx tr.trTracerProvider (Proto $ createOtelLogAtTime "" ["by id only"] frozenTime & LSF.resourceLogs %~ map (PLF.resource . PRF.attributes .~ [mkAttr "at-project-id" p.toText]))
      byIdOnly pid `shouldThrow` unauthenticated
      void $ byIdOnly legacy
      drainExtractionWorker tr
      void $ runAllBackgroundJobs frozenTime tr.trATCtx
      logRows <- queryLogs tr pid (Just "kind == \"log\"")
      traces <- queryLogs tr pid (Just "kind != \"log\"")
      everything <- queryLogs tr pid Nothing
      (logRows.error, V.length logRows.logsData, V.length traces.logsData, V.length everything.logsData) `shouldBe` (Nothing, 11, 4, 15)
      telemetryDbOne tr [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? AND kind = 'log' AND level IS NOT NULL AND status_code IS DISTINCT FROM level |] (Only pid) `shouldReturn` (0 :: Int)
      forM [(p, b) | p <- [pid, other], b <- ["%Dual auth log%", "%Log via header auth%" :: Text]] (telemetryDbOne tr [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? AND body::text LIKE ? |]) `shouldReturn` [1 :: Int, 1, 0, 0]
      -- Ids are minted upstream of bulkInsertOtelLogsAndSpansTF: a call site that skips
      -- mintOtelLogIds collides distinct rows or lands the nil UUID. (Repeated log content
      -- shares an id by design; timestamp is the other dedup key.)
      ids <- map fromOnly <$> telemetryDbQuery @_ @(Only Text) tr [sql| SELECT id::text FROM otel_logs_and_spans WHERE project_id = ? AND body::text IS DISTINCT FROM '"Log entry"' |] (Only pid)
      (length ids, length (ordNub ids), UUID.toText UUID.nil `elem` ids) `shouldBe` (9, 9, False)
      -- A backend query failure surfaces as LogResult.error, not an empty "no events" table.
      failed <- queryLogs tr pid (Just "notarealcolumn_xyz == \"x\"")
      failed.error `shouldSatisfy` isJust
      chart <- metricsQuery tr pid (Just Charts.DTMetric) "spans" "summarize count(*) by bin_auto(timestamp)"
      (V.null chart.dataset, "timestamp" `elem` chart.headers) `shouldBe` (False, True)
      -- The whole bulk request goes in one column-oriented INSERT…SELECT…unnest.
      void $ OtlpServer.logsServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto $ createOtelLogAtTime k1 ["bulk-8.1/" <> show i | i <- [1 .. 2000 :: Int]] frozenTime)
      telemetryDbOne tr [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? AND body::text LIKE '%bulk-8.1/%' |] (Only pid) `shouldReturn` (2000 :: Int)

    it "GRPC_HOSTS opens IPv4 and IPv6 listeners and stopping the receiver retires its periodic logger" \tr -> Ki.scoped \scope -> do
      for_ [Nothing, Just scope] \backgroundScope -> do
        let hosts = ["127.0.0.1", "::1"] :: [String]
            ctx = tr.trATCtx{config = tr.trATCtx.config{grpcHosts = toText <$> hosts, grpcPort = 14317}, backgroundScope}
            connects host = do
              addr : _ <- toList <$> NS.getAddrInfo (Just NS.defaultHints{NS.addrSocketType = NS.Stream}) (Just host) (Just "14317")
              isRight <$> try @_ @SomeException (bracket (NS.openSocket addr) NS.close (`NS.connect` NS.addrAddress addr))
        withAsync (OtlpServer.runServer tr.trLogger ctx tr.trTracerProvider) \_ -> traverse (\h -> eventually (connects h) id) hosts `shouldReturn` [True, True]
        timeout 500000 (OtlpServer.runServer tr.trLogger ctx{config = ctx.config{grpcHosts = []}} tr.trTracerProvider) `shouldReturn` Just ()
        timeout 500000 (atomically $ Ki.awaitAll scope) `shouldReturn` Just ()
    it "otlpExportLimits_oversizeRefusedBeforeDecode: gRPC exports past the cap as sent or as inflated, HTTP /v1 bodies past it; replay uploads keep their own limit" \tr -> do
      key <- createTestAPIKey tr testPid "otlp-grpc"
      let mib :: Num a => a
          mib = 1024 * 1024
          ctx = tr.trATCtx{config = tr.trATCtx.config{grpcHosts = ["127.0.0.1"], grpcPort = 14318}}
          -- Compression applies once a connection has negotiated it, so each export follows a small one.
          -- Receive alongside the send, as real clients do: the server stops reading at the cap.
          export (compr, body) =
            withConnection def{connCompression = compr} (ServerInsecure $ Address "127.0.0.1" 14318 Nothing) \conn ->
              for_ @[] [keyed, body] \b -> withRPC conn def (Proxy @OtlpLogsRaw) \rpc -> withAsync (sendFinalInput rpc b) \_ -> void (recvFinalOutput rpc)
          logOf n = BL.fromStrict $ encodeMessage $ createOtelLogAtTime "" [T.replicate n "a"] frozenTime
          keyed = BL.fromStrict $ encodeMessage $ createOtelLogAtTime key ["grpc"] frozenTime
          http atCtx k = first errHTTPCode <$> OtlpServer.httpLogsExport tr.trLogger atCtx tr.trTracerProvider (k <$ guard (k /= "")) Nothing (encodeMessage $ createOtelLogAtTime k ["http"] frozenTime)
          status = fmap (first (.grpcError)) . try @_ @GrpcException . export
      withAsync (OtlpServer.runServer tr.trLogger ctx tr.trTracerProvider) \_ -> do
        void $ eventually (try @_ @SomeException $ export (Compr.none, keyed)) isRight
        -- No key on any of them: a 64 MiB gzip bomb used to be inflated and decoded before auth.
        traverse @[] (timeout 30000000 . status) [(Compr.none, keyed), (Compr.insist Compr.gzip, logOf (64 * mib)), (Compr.none, logOf (17 * mib))]
          `shouldReturn` [Just (Right ()), Just (Left GrpcResourceExhausted), Just (Left GrpcResourceExhausted)]
        -- otlpDecode_preAuthBytes_areBounded: direct exports were decoded before their key was checked, with no
        -- bound on the bytes decoding at once. Past the budget a call is refused with a status exporters retry,
        -- and every call hands back what it reserved.
        let budget = tr.trATCtx.ingestBudget
            holdingAll :: (Bool -> IO a) -> IO a
            holdingAll = bracket (IngestBudget.reserveDecode budget IngestBudget.ingestByteLimit) (`when` IngestBudget.releaseDecode budget IngestBudget.ingestByteLimit)
        holdingAll (\_ -> (,) <$> status (Compr.none, logOf 1) <*> http tr.trATCtx key)
          `shouldReturn` (Left GrpcUnavailable, Left 503)
        eventually (holdingAll pure) id `shouldReturn` True
        http tr.trATCtx key >>= (`shouldSatisfy` isRight)
        -- otlpDecode_inflatedBytes_areReserved: a compressed export reserved only what it sent, not what is decoded.
        let allBut64KiB = IngestBudget.ingestByteLimit - 64 * 1024
        bracket (IngestBudget.reserveDecode budget allBut64KiB) (`when` IngestBudget.releaseDecode budget allBut64KiB) \_ ->
          traverse @[] status [(Compr.insist Compr.gzip, logOf mib), (Compr.insist Compr.gzip, logOf 1024)] `shouldReturn` [Left GrpcUnavailable, Left GrpcUnauthenticated]
        eventually (holdingAll pure) id `shouldReturn` True
        -- grpcFailure_answeredAsSuccess: a failed export was logged, then answered OK, so the client dropped it.
        status (Compr.none, logOf 1) `shouldReturn` Left GrpcUnauthenticated
        -- otlpHttp_invalidKey_is401: a missing or malformed key answered 500, as if the server had failed.
        traverse @[] (http tr.trATCtx) ["", "not-a-key"] `shouldReturn` [Left 401, Left 401]
      -- Postgres down, on a key not yet looked up: it fails at once, where a write retries for its whole budget.
      unseen <- createTestAPIKey tr testPid "otlp-pg-down"
      broken <- breakPools True False tr{trATCtx = ctx}
      http broken.trATCtx unseen `shouldReturn` Left 503
      withAsync (OtlpServer.runServer tr.trLogger broken.trATCtx tr.trTracerProvider) \_ -> do
        eventually (try @_ @SomeException $ export (Compr.none, keyed)) isRight >>= (`shouldSatisfy` isRight)
        status (Compr.none, BL.fromStrict $ encodeMessage $ createOtelLogAtTime unseen ["grpc"] frozenTime) `shouldReturn` Left GrpcUnavailable
      let app = Server.otlpBodyLimit \req respond -> strictRequestBody req >> respond (responseLBS status200 [] "")
          post (path, n) = statusCode . simpleStatus <$> runSession (srequest $ SRequest (setPath defaultRequest{requestMethod = "POST", requestBodyLength = KnownLength (fromIntegral n)} path) (BL.replicate n 0)) app
      traverse @[] post [("/v1/logs", 1024), ("/v1/traces", 17 * mib), ("/api/v1/rrweb", 17 * mib)] `shouldReturn` [200, 413, 200]

    -- otlpReceive_unfinishedExport_isEnded: a call that never finished sending kept its share of the decode budget.
    it "an OTLP call that never finishes sending its export is ended, and gives back what it reserved" \tr -> do
      key <- createTestAPIKey tr testPid "otlp-unfinished"
      let keyed = BL.fromStrict $ encodeMessage $ createOtelLogAtTime key ["grpc"] frozenTime
          budget = tr.trATCtx.ingestBudget
          budgetFree = bracket (IngestBudget.reserveDecode budget IngestBudget.ingestByteLimit) (`when` IngestBudget.releaseDecode budget IngestBudget.ingestByteLimit) pure
          export send = try @_ @SomeException $ withConnection def (ServerInsecure $ Address "127.0.0.1" 14319 Nothing) \conn -> withRPC conn def (Proxy @OtlpLogsRaw) \rpc -> send rpc keyed >> void (recvFinalOutput rpc)
          listener = ServerConfig{serverInsecure = Just (InsecureConfig (Just "127.0.0.1") 14319), serverSecure = Nothing}
      withAsync (runServerWithHandlers (OtlpServer.otlpServerParams 2 budget) listener (OtlpServer.services tr.trLogger tr.trATCtx tr.trTracerProvider)) \_ -> do
        eventually (export sendFinalInput) isRight >>= (`shouldSatisfy` isRight)
        eventually budgetFree id `shouldReturn` True
        withAsync (export sendNextInput) \unfinished -> do
          eventually budgetFree not `shouldReturn` False
          fmap (first $ fmap (.grpcError) . fromException @GrpcException) <$> timeout 20_000_000 (wait unfinished) `shouldReturn` Just (Left (Just GrpcUnavailable))
          eventually budgetFree id `shouldReturn` True

    it "storedAttributes_neverKeepIngestCredentials: metric points and nested grpc.metadata / http.headers maps" \tr -> do
      pid <- createTestProject tr "otlp-credential-strip"
      key <- createTestAPIKey tr pid "strip-key"
      let headers k = defMessage & PCF.key .~ k & PCF.value . PCF.kvlistValue . PCF.values .~ [mkAttr "x-api-key" key, mkAttr "Authorization" ("Bearer " <> key), mkAttr "user-agent" "sdk"]
          resAttrs = [headers "grpc.metadata", headers "http.headers"]
          stored tbl = telemetryDbQuery tr ("SELECT (attributes::text || resource::text) LIKE ?, resource::text LIKE '%user-agent%' FROM " <> tbl <> " WHERE project_id = ?") ("%" <> key <> "%", pid.toText)
      ingestMetric tr key resAttrs [mkAttr "x-api-key" key, mkAttr "route" "/"] "strip.metric" 1 frozenTime
      runTestBg frozenTime tr $ OtlpServer.processLogsRequest Nothing (createOtelLogAtTime key ["strip log"] frozenTime & LSF.resourceLogs . traverse . PLF.resource . PRF.attributes %~ (<> resAttrs))
      traverse @[] stored ["otel_metrics", "otel_logs_and_spans"] `shouldReturn` [[(False, True)], [(False, True)]]

    it "HTTP credentials: header-only exports persist, keyed siblings stay isolated, and resource keys retain precedence" \tr -> do
      pid <- createTestProject tr "otlp-http-credentials"
      other <- createTestProject tr "otlp-http-other"
      key <- createTestAPIKey tr pid "resource-key"
      otherKey <- createTestAPIKey tr other "header-key"
      let sendBoth header logs traces =
            for_ [OtlpServer.httpLogsExport tr.trLogger tr.trATCtx tr.trTracerProvider header Nothing (encodeMessage logs), OtlpServer.httpTracesExport tr.trLogger tr.trATCtx tr.trTracerProvider header Nothing (encodeMessage traces)] \export ->
              export `shouldReturn` (Right "" :: Either ServerError ByteString)
          assertRows project service expected = do
            result <- queryLogs tr project (Just $ "resource.service.name == \"" <> service <> "\"")
            result.error `shouldBe` Nothing
            V.length result.logsData `shouldBe` expected
          headerService = "header-only-http-exports"
          headerResource = defMessage & PRF.attributes .~ [mkAttr "service.name" headerService]
          headerLogs = createOtelLogAtTime "" ["Log via header auth"] frozenTime & LSF.resourceLogs . traverse . PLF.resource .~ headerResource
          headerTraces = createOtelSpanAtTime "" "abc123" "def456" Nothing "GET /header-auth" frozenTime & TSF.resourceSpans . traverse . PTF.resource .~ headerResource
      sendBoth (Just key) headerLogs headerTraces
      assertRows pid headerService 2
      let siblingService = "resource-only-sibling-exports"
          uncredentialed = defMessage & PRF.attributes .~ [mkAttr "service.name" siblingService, mkAttr "qa.sibling" "uncredentialed"]
          siblingLogs =
            createOtelLogAtTime key ["Resource-only log"] frozenTime
              & LSF.resourceLogs
              . traverse
              . PLF.resource
              .~ mkResource key [mkAttr "service.name" siblingService]
                & LSF.resourceLogs
              %~ (\resources -> resources <> map (PLF.resource .~ uncredentialed) resources)
          siblingTraces =
            createOtelSpanAtTime key "abc124" "def457" Nothing "GET /resource-only" frozenTime
              & TSF.resourceSpans
              . traverse
              . PTF.resource
              .~ mkResource key [mkAttr "service.name" siblingService]
                & TSF.resourceSpans
              %~ (\resources -> resources <> map ((PTF.scopeSpans . traverse . PTF.spans . traverse . PTF.spanId .~ "sibling") . (PTF.resource .~ uncredentialed)) resources)
      sendBoth Nothing siblingLogs siblingTraces
      assertRows pid siblingService 2
      assertRows other siblingService 0
      let dualService = "dual-auth-log"
          dualRequest = createOtelLogAtTime key ["Dual auth log"] frozenTime & LSF.resourceLogs . traverse . PLF.resource .~ mkResource key [mkAttr "service.name" dualService]
      OtlpServer.httpLogsExport tr.trLogger tr.trATCtx tr.trTracerProvider (Just otherKey) Nothing (encodeMessage dualRequest) `shouldReturn` (Right "" :: Either ServerError ByteString)
      assertRows pid dualService 1
      assertRows other dualService 0

    it "metrics: gauges, histograms, exponential histograms and summaries keep native columns; catalog and pages; replays dedupe; overflow poisoned; every write target idempotent" \tr -> do
      -- TimeFusion is one shared store, so every count here is over a project of this example's own.
      mpid <- createTestProject tr "otlp-metrics"
      keys@(key : _) <- traverse (createTestAPIKey tr mpid) ["metric-key-1", "metric-key-2", "metric-key-3", "metric-key-4"]
      for_ (zip3 keys ["cpu.usage", "cpu.limit", "memory.usage", "disk.usage"] [75.5, 82.3, 45.1, 10]) \(k, name, value) -> ingestMetric tr k [] [] name value frozenTime
      void $ runAllBackgroundJobs frozenTime tr.trATCtx
      -- Catalog writes are buffered and flushed at a threshold or hourly, not by background jobs.
      runTestBg frozenTime tr $ Telemetry.flushMetricCatalog tr.trATCtx.metricCatalogBuffer
      counted <- metricsQuery tr mpid (Just Charts.DTMetric) "metrics" "metrics | summarize count(*) by bin_auto(timestamp)"
      V.null counted.dataset `shouldBe` False
      tf tr [HI.sql| SELECT count(*)::bigint FROM otel_metrics WHERE project_id = #{mpid.toText} |] `shouldReturn` V.singleton (4 :: Int)
      -- No point stores an id; the explorer names each by its series and time.
      tf tr [HI.sql| SELECT count(id)::bigint FROM otel_metrics WHERE project_id = #{mpid.toText} |] `shouldReturn` V.singleton (0 :: Int)
      dbOne tr [sql| SELECT count(*)::int FROM otel_metrics_meta WHERE project_id = ? |] (Only mpid) `shouldReturn` (4 :: Int)
      dbOne tr [sql| SELECT array_to_string(metric_labels, ',') FROM otel_metrics_meta WHERE project_id = ? AND metric_name = 'cpu.usage' |] (Only mpid) >>= (`shouldSatisfy` T.isInfixOf "resource.service.name")
      -- Metric cards query the native scalar column, not the removed telemetry.metrics JSON payload.
      overview <- renderT <$> call tr (TelemetryPage.metricsOverViewGetH mpid (Just "charts") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing)
      overview `shouldContainAll` ["metrics | where metric_name"]
      breakdown <- renderT <$> call tr (TelemetryPage.metricBreakdownGetH mpid "cpu.usage" (Just "resource.service.name"))
      breakdown `shouldContainAll` ["summarize avg(value) by bin_auto(timestamp),resource.service.name"]
      details <- renderT <$> call tr (TelemetryPage.metricDetailsGetH mpid "cpu.usage" Nothing Nothing Nothing Nothing Nothing)
      details `shouldContainAll` ["Available dimensions", "Reporting services", "resource.service.name", "Group chart by resource.service.name", "id=\"metric-related-content\""]
      -- Related metrics need the whole catalogue, so the tab defers them to metricRelatedGetH.
      for_ ([">Metric detail<", "Metric attributes", "Same cpu namespace"] :: [Text]) \gone -> details `shouldNotSatisfy` T.isInfixOf gone
      related <- renderT <$> call tr (TelemetryPage.metricRelatedGetH mpid "cpu.usage" Nothing)
      related `shouldContainAll` ["cpu.limit", "Same cpu namespace"]
      -- The datapoints link carries the cursor too, so a reload from a deep page returns there.
      -- With no time params the tab once ran an unbounded COUNT over the whole history (the
      -- shape that OOM-killed TimeFusion): it now shows its default window and counts need one.
      dataPoints <- renderT <$> call tr (TelemetryPage.metricsOverViewGetH mpid (Just "datapoints") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing)
      dataPoints `shouldContainAll` ["&amp;expand=cpu.usage", "tab=datapoints", "Last hour"]
      points <- runTestBg frozenTime tr $ Telemetry.getDataPointsData (Telemetry.CatalogWithCounts (addUTCTime (-1) frozenTime, addUTCTime 1 frozenTime)) mpid
      find ((== "cpu.usage") . (.metricName)) points `shouldSatisfy` isJust
      let export resourceMetrics = void $ OtlpServer.metricsServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto $ defMessage & MSF.resourceMetrics .~ [resourceMetrics])
          resourceWith metric = defMessage & PMF.resource .~ mkResource key [] & PMF.scopeMetrics .~ [defMessage & PMF.metrics .~ [metric]]
          countOf :: Text -> IO (V.Vector Int)
          countOf name = tf tr [HI.sql| SELECT count(*)::bigint FROM otel_metrics WHERE project_id = #{mpid.toText} AND metric_name = #{name} |]
      ingestMetricWithHeader tr key [] [] "header.metric" 123.45 frozenTime
      countOf "header.metric" `shouldReturn` V.singleton 1
      -- Replayed exports dedupe on the deterministic raw-point id.
      replicateM_ 2 $ ingestMetric tr key [] [] "replayed.metric" 42 frozenTime
      countOf "replayed.metric" `shouldReturn` V.singleton 1
      let start = addUTCTime (-30) frozenTime
          gaugePoint = defMessage & PMF.timeUnixNano .~ toNanos frozenTime & PMF.startTimeUnixNano .~ toNanos start & PMF.asDouble .~ 42
      export $ defMessage & PMF.resource .~ (mkResource key [] & PRF.droppedAttributesCount .~ 7) & PMF.schemaUrl .~ "https://example.test/resource/1" & PMF.scopeMetrics .~ [defMessage & PMF.schemaUrl .~ "https://example.test/scope/1" & PMF.metrics .~ [defMessage & PMF.name .~ "metadata.gauge" & PMF.unit .~ "1" & PMF.gauge .~ (defMessage & PMF.dataPoints .~ [gaugePoint])]]
      tf tr [HI.sql| SELECT start_timestamp, resource_schema_url, scope_schema_url, dropped_attributes_count FROM otel_metrics WHERE project_id = #{mpid.toText} AND metric_name = 'metadata.gauge' |]
        `shouldReturn` V.singleton (start, "https://example.test/resource/1" :: Text, "https://example.test/scope/1" :: Text, 7 :: Int)
      export $ resourceWith $ defMessage & PMF.name .~ "request.duration" & PMF.histogram .~ (defMessage & PMF.dataPoints .~ [defMessage & PMF.timeUnixNano .~ toNanos frozenTime & PMF.count .~ 3 & PMF.bucketCounts .~ [0, 2, 1] & PMF.explicitBounds .~ [10, 20]])
      map parseNumArray . V.toList <$> tf tr [HI.sql| SELECT hist_bucket_counts::text FROM otel_metrics WHERE project_id = #{mpid.toText} AND metric_name = 'request.duration' |] `shouldReturn` [[0, 2, 1]]
      let exemplar = defMessage & PMF.timeUnixNano .~ toNanos frozenTime & PMF.asDouble .~ (5.5 :: Double) :: PM.Exemplar
          histPoint = defMessage & PMF.timeUnixNano .~ toNanos frozenTime & PMF.count .~ 7 & PMF.sum .~ 12.5 & PMF.min .~ 0.5 & PMF.max .~ 9.0 & PMF.bucketCounts .~ [1, 4, 2] & PMF.explicitBounds .~ [10, 20] & PMF.exemplars .~ [exemplar] :: PM.HistogramDataPoint
      export $ resourceWith $ defMessage & PMF.name .~ "request.duration.full" & PMF.histogram .~ (defMessage & PMF.aggregationTemporality .~ PM.AGGREGATION_TEMPORALITY_CUMULATIVE & PMF.dataPoints .~ [histPoint])
      runTestBg frozenTime tr $ Telemetry.flushMetricCatalog tr.trATCtx.metricCatalogBuffer
      renderT <$> call tr (TelemetryPage.metricDetailsGetH mpid "request.duration.full" Nothing Nothing Nothing Nothing Nothing) >>= (`shouldContainAll` ["sum(distribution_sum) / sum(distribution_count)"])
      renderT <$> call tr (TelemetryPage.metricCardGetH mpid "request.duration.full" Nothing Nothing) >>= (`shouldContainAll` ["request.duration.full · mean"])
      mean <- metricsQuery tr mpid (Just Charts.DTMetric) "metrics" "metrics | where metric_name == \"request.duration.full\" and distribution_count > 0 and distribution_sum != null | summarize sum(distribution_sum) / sum(distribution_count) by bin_auto(timestamp)"
      (mean.error, V.null mean.dataset) `shouldBe` (Nothing, False)
      hist <- tf tr [HI.sql| SELECT distribution_count, distribution_sum, distribution_min, distribution_max, hist_explicit_bounds::text, aggregation_temporality FROM otel_metrics WHERE project_id = #{mpid.toText} AND metric_name = 'request.duration.full' |]
      (\(c, s, mn, mx, bounds, temporality) -> (c, s, mn, mx, parseNumArray bounds, temporality)) <$> V.toList hist `shouldBe` [(7 :: Int64, 12.5 :: Double, 0.5 :: Double, 9.0 :: Double, [10, 20], "CUMULATIVE" :: Text)]
      -- exemplars is jsonb, which real TimeFusion's pgwire reports as jsonb even under ::text.
      exemplars <- tf tr [HI.sql| SELECT exemplars FROM otel_metrics WHERE project_id = #{mpid.toText} AND metric_name = 'request.duration.full' |]
      (decodeUtf8 . AE.encode <$> V.toList (exemplars :: V.Vector AE.Value)) `shouldSatisfy` any (T.isInfixOf "5.5")
      let buckets off counts = defMessage & PMF.offset .~ off & PMF.bucketCounts .~ counts :: PM.ExponentialHistogramDataPoint'Buckets
          expPoint = defMessage & PMF.timeUnixNano .~ toNanos frozenTime & PMF.count .~ 20 & PMF.sum .~ 55.0 & PMF.min .~ 0.1 & PMF.max .~ 12.0 & PMF.zeroCount .~ 3 & PMF.scale .~ 4 & PMF.zeroThreshold .~ 0.001 & PMF.positive .~ buckets 2 [1, 3, 5] & PMF.negative .~ buckets (-1) [2, 4] :: PM.ExponentialHistogramDataPoint
      export $ resourceWith $ defMessage & PMF.name .~ "request.size.exp" & PMF.exponentialHistogram .~ (defMessage & PMF.aggregationTemporality .~ PM.AGGREGATION_TEMPORALITY_DELTA & PMF.dataPoints .~ [expPoint])
      -- The int4 columns are cast to bigint so hasql's Int64 decoder matches the column OID.
      expRows <- tf tr [HI.sql| SELECT distribution_count, distribution_sum, exp_hist_scale::bigint, exp_hist_zero_count, exp_hist_zero_threshold, exp_hist_pos_offset::bigint, exp_hist_pos_buckets::text, exp_hist_neg_offset::bigint, exp_hist_neg_buckets::text, aggregation_temporality FROM otel_metrics WHERE project_id = #{mpid.toText} AND metric_name = 'request.size.exp' |]
      (\(c, s, scale, zc, zt, posOff, posB, negOff, negB, temporality) -> ((c, s, scale, zc, zt, posOff, negOff, temporality), parseNumArray posB, parseNumArray negB))
        <$> V.toList expRows
        `shouldBe` [((20 :: Int64, 55.0 :: Double, 4 :: Int64, 3 :: Int64, 0.001 :: Double, 2 :: Int64, -1 :: Int64, "DELTA" :: Text), [1, 3, 5], [2, 4])]
      let quantile q v = defMessage & PMF.quantile .~ q & PMF.value .~ v :: PM.SummaryDataPoint'ValueAtQuantile
      export $ resourceWith $ defMessage & PMF.name .~ "request.latency.summary" & PMF.summary .~ (defMessage & PMF.dataPoints .~ [defMessage & PMF.timeUnixNano .~ toNanos frozenTime & PMF.count .~ 12 & PMF.sum .~ 640.0 & PMF.quantileValues .~ [quantile 0.5 100, quantile 0.99 250]])
      summaries <- tf tr [HI.sql| SELECT distribution_count, distribution_sum, summary_quantiles::text, summary_values::text FROM otel_metrics WHERE project_id = #{mpid.toText} AND metric_name = 'request.latency.summary' |]
      (\(c, s, qs, vs) -> (c, s, parseNumArray qs, parseNumArray vs)) <$> V.toList summaries `shouldBe` [(12 :: Int64, 640.0 :: Double, [0.5, 0.99], [100, 250])]
      -- The metric read path sums the ingested points (data_type omitted: the CLI --assert path).
      ingestMetric tr key [] [] "tf.read.match" 10 frozenTime
      ingestMetric tr key [] [] "tf.read.match" 32 (addUTCTime 1 frozenTime)
      scalar <- metricsQuery tr mpid Nothing "metrics" "metrics | where metric_name == \"tf.read.match\" | summarize sum(value)"
      (scalar.error, scalar.dataFloat) `shouldBe` (Nothing, Just 42)
      let metricsCeType = HM.singleton "ce-type" "org.opentelemetry.otlp.metrics.v1"
          processMetrics msgs attrs = runTestBg frozenTime tr $ OtlpServer.processList msgs attrs
      -- A uint64 count beyond BIGINT is poisoned, never a write failure.
      let overflowPoint = defMessage & PMF.timeUnixNano .~ toNanos frozenTime & PMF.count .~ (maxBound :: Word64) :: PM.HistogramDataPoint
          overflow = defMessage & MSF.resourceMetrics .~ [resourceWith $ defMessage & PMF.name .~ "overflow.histogram" & PMF.histogram .~ (defMessage & PMF.dataPoints .~ [overflowPoint])] :: MS.ExportMetricsServiceRequest
      processMetrics [("overflow-ack", encodeMessage overflow)] metricsCeType >>= \case
        Right (acks, poison) -> (acks, map (\(ack, _, reason) -> (ack, reason)) poison) `shouldBe` ([], [("overflow-ack", "OTLP metric count exceeds BIGINT maximum")])
        Left failure -> expectationFailure $ "expected poison, got write failure: " <> toString (Telemetry.writeFailureSummary failure)
      -- otlpExport_withNoItems_isAckedNotDeadLettered: the collector's sqlquery receiver exports a resource and
      -- scope with no metrics; its zero rows lose nothing, yet ~1.6k a day went to the DLQ as "unresolved project".
      let emptyExport = defMessage & MSF.resourceMetrics .~ [defMessage & PMF.resource .~ mkResource key [] & PMF.scopeMetrics .~ [defMessage]] :: MS.ExportMetricsServiceRequest
      processMetrics [("empty-ack", encodeMessage emptyExport)] metricsCeType >>= either (fail . toString . Telemetry.writeFailureSummary) (`shouldBe` (["empty-ack"], []))
      -- A write persists the point exactly once, and a replay of it is idempotent.
      for_ ([("wt.live", Nothing), ("wt.replay", Just "tf-failed")] :: [(Text, Maybe Text)]) \(name, failure) -> do
        let send = processMetrics [("wt-ack", encodeMessage (createGaugeMetricAtTime key [] [] name 7 frozenTime))] (maybe id (HM.insert "monoscope-write-failure") failure metricsCeType)
        replicateM_ 2 $ send >> ((V.head <$> countOf name) `shouldReturn` 1)

    it "usageTotals_backDatedRows_billedByReceiveTime: rows claiming an earlier time count in the window they arrive in, not the one they claim" \tr -> do
      unless tr.trATCtx.timefusionWrite.stampsReceipt $ pendingWith "this TimeFusion has no ingested_at column, so receive time is not stamped"
      pid <- createTestProject tr "usage-back-dated"
      key <- createTestAPIKey tr pid "usage-back-dated-key"
      now <- getCurrentTime
      let backDated = addUTCTime (-2 * 86400) now
          totalsIn t = runTestBg frozenTime tr $ Telemetry.getUsageTotals pid (addUTCTime (-60) t) (addUTCTime 600 t)
      ingestLog tr key "back-dated log" backDated
      ingestMetric tr key [] [] "back.dated" 1 backDated
      received <- totalsIn now
      claimed <- totalsIn backDated
      (received.events, received.metrics, claimed.events, claimed.metrics) `shouldBe` (1, 1, 0, 0)

    -- usageMeter_futureDatedBilled_pastRetentionNot: a Pub/Sub message dated a year ahead is billed when it
    -- arrives. A log dated past the 7-day retention is not: bounding the count there is what lets TimeFusion
    -- prune partitions, and unbounded counts timed out ~40 times an hour (2026-12-11), billing nothing.
    it "usageMeter_futureDatedBilled_pastRetentionNot" \tr -> do
      unless tr.trATCtx.timefusionWrite.stampsReceipt $ pendingWith "this TimeFusion has no ingested_at column, so receive time is not stamped"
      pid <- createTestProject tr "usage-out-of-band"
      key <- createTestAPIKey tr pid "usage-out-of-band-key"
      now <- getCurrentTime
      ingestLog tr key "ancient log" (addUTCTime (-9 * 86400) now)
      let future = toText $ formatTime defaultTimeLocale "%FT%T%QZ" $ addUTCTime (365 * 86400) frozenTime
          msg = toStrict . AE.encode . Unsafe.fromJust . convert $ testRequestMsgs.reqMsg1 future & AEL.key "project_id" .~ AE.toJSON pid
      runTestBg frozenTime tr (processMessages [("future", msg, Just key)] HM.empty) >>= either (const $ fail "processMessages returned Left WriteFailure") ((`shouldBe` ["future"]) . fst)
      telemetryDbOne tr [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? |] (Only pid) `shouldReturn` (2 :: Int)
      let eventsAround t = (.events) <$> runTestBg frozenTime tr (Telemetry.getUsageTotals pid (addUTCTime (-3600) t) (addUTCTime 3600 t))
      (,) <$> eventsAround now <*> eventsAround frozenTime `shouldReturn` (0, 1)

    -- patternsOnAttributePath_runsOnTimeFusion (2026-12-12): the fallback bound the path as a
    -- text[] parameter, which TimeFusion read as NULL ("json_as_text … got Null"), so patterns over
    -- any attributes.* field without precomputed patterns failed.
    it "patternsOnAttributePath_runsOnTimeFusion" \tr -> do
      pid <- createTestProject tr "patterns-attribute-path"
      key <- createTestAPIKey tr pid "patterns-attribute-path-key"
      for_ ["vanilla", "vanilla", "pistachio"] \flavor -> ingestSessionEvent tr key "GET /scoop" [("custom.flavor", flavor)] Nothing frozenTime
      Log.PatternsView total rows _ _ <- call tr (Log.logPatternsH pid Nothing Nothing (Just $ fst testTimeRange) (Just $ snd testTimeRange) (Just "spans") (Just "attributes.custom.flavor") Nothing)
      (total, sort [(r.logPattern, r.count) | r <- V.toList rows]) `shouldBe` (2, [("pistachio", 1), ("vanilla", 2)])

    -- Windows over two days are read in pieces: an event on a cut, or on either end, counts once.
    it "sessions: one that spans the pieces of a long window reads as one session" \tr -> do
      spid <- createTestProject tr "sessions-pieces"
      key <- createTestAPIKey tr spid "sessions-pieces-key"
      let daysAgo d = addUTCTime (negate $ d * 86400) frozenTime
          stamp = Just . toText . iso8601Show . daysAgo
          event d attrs isError = ingestSessionEvent tr key "GET /long" (("session.id", "long") : attrs) ("error" <$ guard isError) (daysAgo d)
          sessionsOver from = call tr (Log.logSessionsH spid Nothing Nothing (stamp from) (stamp 0) Nothing Nothing Nothing)
      event 5 [("user.id", "u1"), ("url.path", "/first")] False
      event 3 [("url.path", "/later"), ("user_agent.original", "Mozilla/5.0 Later")] True
      event 2.5 [("user.email", "long@example.com")] False
      event 0 [] True
      ingestSessionEvent tr key "GET /short" [("session.id", "short")] Nothing (daysAgo 1)
      void $ runAllBackgroundJobs frozenTime tr.trATCtx
      Log.SessionsView total rows summaryM <- sessionsOver 5
      (total, (.totalEvents) <$> summaryM, (.erroredSessions) <$> summaryM) `shouldBe` (2, Just 5, Just 1)
      [(r.eventCount, r.errorCount, r.userId, r.userEmail, r.firstSeen, length r.services) | r <- V.toList rows, r.sessionId == "long"]
        `shouldBe` [(4, 2, Just "u1", Just "long@example.com", daysAgo 5, 1)]
      -- First values come from the oldest piece that has one.
      [(r.landingUrl, r.userAgent) | r <- V.toList rows, r.sessionId == "long"] `shouldBe` [(Just "/first", Just "Mozilla/5.0 Later")]
      Log.SessionsView _ short _ <- sessionsOver 1.5
      sort (V.toList $ (\r -> (r.sessionId, r.eventCount)) <$> short) `shouldBe` [("long", 1), ("short", 1)]

    it "sessions: aggregated by session and user identity with a reconciled summary, sorted, filtered, expanded, replay-flagged, isolated per project" \tr -> do
      -- Sessions derive from user identity, so project-wide totals are only meaningful over a
      -- project of this example's own (TimeFusion is shared).
      spid <- createTestProject tr "grpc-sessions"
      key <- createTestAPIKey tr spid "sessions-key"
      let alice = [("session.id", "abc"), ("user.id", "u1"), ("user.email", "alice@example.com")]
          bob = [("session.id", "xyz"), ("user.id", "u2"), ("user.email", "bob@example.com")]
          session name attrs isError = ingestSessionEvent tr key name attrs ("error" <$ guard isError) frozenTime
          rowsOf (Log.SessionsView _ rows _) = rows
          find' sid view = V.find ((== sid) . (.sessionId)) (rowsOf view)
          expand sessionKey q = do
            v <- call tr (Log.apiLogExpandH spid (Just "session") sessionKey Nothing q Nothing (Just $ fst testTimeRange) (Just $ snd testTimeRange))
            let field k = case v of AE.Object o -> KM.lookup k o; _ -> Nothing
                decoded :: AE.FromJSON a => AE.Key -> Maybe a
                decoded k = AE.decode . AE.encode =<< field k
            pure (fromMaybe [] (decoded "rows") :: [AE.Value], fromMaybe [] (decoded "cols") :: [Text], decoded "hasMore" :: Maybe Bool)
      for_ ([1 .. 3] :: [Int]) \i -> session ("GET /alice/" <> show i) alice False
      session "GET /alice/boom" alice True
      for_ ([1 .. 2] :: [Int]) \i -> session ("GET /bob/" <> show i) bob False
      void $ runAllBackgroundJobs frozenTime tr.trATCtx
      firstPage <- sessionsView tr spid Nothing Nothing
      let Log.SessionsView total rows summaryM = firstPage
      (total, V.length rows) `shouldBe` (2, 2)
      (find' "abc" firstPage <&> \s -> (s.eventCount, s.errorCount, s.userEmail, s.userId)) `shouldBe` Just (4, 1, Just "alice@example.com", Just "u1")
      (find' "xyz" firstPage <&> \s -> (s.eventCount, s.errorCount, s.userEmail)) `shouldBe` Just (2, 0, Just "bob@example.com")
      -- The summary comes from the same scan as the rows and reconciles with them.
      (summaryM <&> \s -> (s.totalSessions, s.erroredSessions, s.uniqueUsers, s.totalEvents, s.uniqueServices, s.medianEvents, (sum s.clean, sum s.errored))) `shouldBe` Just (2, 1, 2, 6, 1, 3, (1, 1))
      V.toList . fmap (.sessionId) . rowsOf <$> sessionsView tr spid Nothing (Just "errors") `shouldReturn` ["abc", "xyz"]
      session "GET /a" [("session.id", "s1-filter"), ("user.email", "alice-filter@example.com")] False
      session "GET /b" [("session.id", "s2-filter"), ("user.email", "bob-filter@example.com")] False
      for_ ([1 .. 3] :: [Int]) \i -> session ("GET /anon/" <> show i) [("session.id", "anon-sess")] False
      for_ ([1 .. 3] :: [Int]) \i -> session ("GET /expand/" <> show i) [("session.id", "expand-sess"), ("user.id", "eu1")] False
      -- SDKs without setSession emit identity but no session.id; sessions fall back to the user key.
      let derived = [("user.id", "derived-u1"), ("user.email", "derived@example.com")]
      for_ ([1 .. 2] :: [Int]) \i -> session ("GET /derived/" <> show i) derived False
      session "GET /derived/boom" derived True
      let ctxAttrs = [("session.id", "ctx-sess"), ("user.email", "ctx@example.com"), ("url.path", "/login"), ("user_agent.original", "Mozilla/5.0 ContextProbe")]
      session "GET /login" ctxAttrs False
      ingestSessionEvent tr key "POST /login" ctxAttrs (Just "error") (addUTCTime 1 frozenTime)
      -- The Replay action shows only for sessions with a recording, matched on the parsed UUID
      -- whatever case the SDK chose.
      [recorded, plain, shouty] <- replicateM 3 UUIDV4.nextRandom
      for_ ([("GET /recorded", UUID.toText recorded), ("GET /plain", UUID.toText plain), ("GET /shouty", T.toUpper (UUID.toText shouty))] :: [(Text, Text)]) \(name, sid) -> session name [("session.id", sid)] False
      for_ ([recorded, shouty] :: [UUID.UUID]) \sid -> dbExec tr [sql| INSERT INTO projects.replay_sessions (session_id, project_id) VALUES (?, ?) |] (sid, spid)
      void $ runAllBackgroundJobs frozenTime tr.trATCtx
      filtered <- sessionsView tr spid (Just "attributes.user.email == \"alice-filter@example.com\"") Nothing
      V.toList ((.sessionId) <$> rowsOf filtered) `shouldBe` ["s1-filter"]
      everything <- sessionsView tr spid Nothing Nothing
      (find' "anon-sess" everything <&> \s -> (s.eventCount, s.userId, s.userEmail, s.userName)) `shouldBe` Just (3, Nothing, Nothing, Nothing)
      let counts = V.toList $ (.eventCount) <$> rowsOf everything
      V.toList . fmap (.eventCount) . rowsOf <$> sessionsView tr spid Nothing (Just "events") `shouldReturn` sortBy (flip compare) counts
      let replayOf sid = (.hasReplay) <$> V.find ((== UUID.toText sid) . T.toLower . (.sessionId)) (rowsOf everything)
          sessionTag sid = "session;right-neutral\8658" <> UUID.toText sid
          wire = decodeUtf8 (AE.encode everything) :: Text
      (replayOf recorded, replayOf plain, replayOf shouty) `shouldBe` (Just True, Just False, Just True)
      (sessionTag recorded `T.isInfixOf` wire, sessionTag plain `T.isInfixOf` wire) `shouldBe` (True, False)
      -- Pins RawSessionRow's column order against fetchSessions' SELECT.
      ctx <- sessionsView tr spid (Just "attributes.session.id == \"ctx-sess\"") Nothing
      (find' "ctx-sess" ctx <&> \s -> (s.landingUrl, s.userAgent, (/= Just "") s.firstError && isJust s.firstError)) `shouldBe` Just (Just "/login", Just "Mozilla/5.0 ContextProbe", True)
      derivedView@(Log.SessionsView derivedTotal _ _) <- sessionsView tr spid (Just "attributes.user.email == \"derived@example.com\"") Nothing
      (derivedTotal, find' "derived-u1" derivedView <&> \s -> (s.eventCount, s.errorCount, s.userEmail)) `shouldBe` (1, Just (3, 1, Just "derived@example.com"))
      (expandRows, cols, hasMore) <- expand (Just "expand-sess") Nothing
      (length expandRows, "timestamp" `elem` cols, hasMore) `shouldBe` (3, True, Just False)
      (derivedExpand, _, _) <- expand (Just "derived-u1") Nothing
      length derivedExpand `shouldBe` 3
      let badRequest = \(ErrorCall msg) -> "400" `isInfixOf` msg
          expand400 kind sessionKey = (call tr (Log.apiLogExpandH spid kind sessionKey Nothing Nothing Nothing (Just $ fst testTimeRange) (Just $ snd testTimeRange)) >>= evaluate) `shouldThrow` badRequest
      expand400 (Just "session") Nothing
      expand400 (Just "invalid") (Just "some-key")
      -- A user filter must not erase project_id scoping in fetchSessions / fetchEventExamples.
      other <- createTestProject tr "sessions-other"
      leakId <- UUID.toText <$> UUIDV4.nextRandom
      telemetryDbExec
        tr
        [sql| INSERT INTO otel_logs_and_spans (id, project_id, timestamp, date, name, context___trace_id, attributes___session___id, attributes___user___email, attributes___user___id, summary)
                      VALUES (?, ?, ?, ?, 'GET /leak', 'trace-leak', 'cross-project-leak-sess', 'leak@external.com', 'leak-user', ARRAY[]::text[]) |]
        (leakId, other.toText, frozenTime, frozenTime)
      session "GET /own" [("session.id", "cross-project-leak-sess"), ("user.email", "own@example.com")] False
      void $ runAllBackgroundJobs frozenTime tr.trATCtx
      Log.SessionsView leakTotal leakRows _ <- sessionsView tr spid (Just "attributes.user.email == \"leak@external.com\"") Nothing
      (leakTotal, V.length leakRows) `shouldBe` (0, 0)
      (leakExpand, _, _) <- expand (Just "cross-project-leak-sess") (Just "attributes.user.email == \"leak@external.com\"")
      leakExpand `shouldBe` []
      -- replaySessionGetH scopes session metadata by project too.
      shared <- UUIDV4.nextRandom
      dbExec tr [sql| INSERT INTO projects.replay_sessions (session_id, project_id, last_event_at, user_id, user_email, user_name) VALUES (?, ?, ?, 'leaked-user', 'leaked@external.com', 'Leaked Name') |] (shared, other, frozenTime)
      replay <- call tr (Replay.replaySessionGetH spid shared)
      (replay.meta >>= \m -> m.userId <|> m.userEmail <|> m.userName) `shouldBe` Nothing

    it "sessions: keeps context when a span end precedes its start" \tr -> do
      spid <- createTestProject tr "sessions-reversed-span-times"
      key <- createTestAPIKey tr spid "sessions-reversed-key"
      let req =
            mkSpanRequest
              "reversed-end-trace"
              "reversed-end-span"
              Nothing
              "GET /reversed"
              []
              Nothing
              [ mkAttr "session.id" "reversed-end-session"
              , mkAttr "user.email" "reversed@example.com"
              , mkAttr "url.path" "/reversed"
              , mkAttr "user_agent.original" "Mozilla/5.0 Reversed"
              ]
              (mkResource key [])
              frozenTime
              & TSF.resourceSpans
              . traverse
              . PTF.scopeSpans
              . traverse
              . PTF.spans
              . traverse
              . PTF.endTimeUnixNano
              .~ toNanos (addUTCTime (-1) frozenTime)
      ingestSpanReq tr req
      void $ runAllBackgroundJobs frozenTime tr.trATCtx
      Log.SessionsView total rows _ <- sessionsView tr spid Nothing Nothing
      let context = V.find ((== "reversed-end-session") . (.sessionId)) rows <&> (\r -> (r.landingUrl, r.userAgent))
      (total, context) `shouldBe` (1, Just (Just "/reversed", Just "Mozilla/5.0 Reversed"))

    it "trace sessions: identity spreads across batches via the cache, never overwrites, merges partial info, backfills rows the cache missed" \tr -> do
      key <- createTestAPIKey tr testPid "sess-prop"
      let send trId spanId name attrs ts = ingestSpanReq tr $ mkSpanRequest trId spanId Nothing name [] Nothing (uncurry mkAttr <$> attrs) (mkResource key []) ts
          columns trId =
            telemetryDbQuery
              tr
              [sql| SELECT name, attributes___session___id, attributes___user___id, attributes___user___email, attributes___user___name, attributes___user___full_name
                                         FROM otel_logs_and_spans WHERE project_id = ? AND context___trace_id = ? ORDER BY name |]
              (testPid, trId)
          sessionAndUser trId = map (\(n, s, u, _, _, _) -> (n, s, u)) <$> (columns trId :: IO [(Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text)])
          fullIdentity = [("session.id", "sess-100"), ("user.id", "usr-200"), ("user.email", "u@test.com"), ("user.name", "uname"), ("user.full_name", "User Full")]
      send "aabbccdd11223344aabbccdd11223344" "span1aabbccdd" "frontend-span" fullIdentity frozenTime
      send "aabbccdd11223344aabbccdd11223344" "span2aabbccdd" "backend-span" [] frozenTime
      columns "aabbccdd11223344aabbccdd11223344"
        `shouldReturn` [(n, Just "sess-100", Just "usr-200", Just "u@test.com", Just "uname", Just "User Full") | n <- ["backend-span", "frontend-span" :: Text]]
      -- The backend span converted without identity still advertises the inherited one.
      backendSummary <- telemetryDbOne tr [sql| SELECT summary FROM otel_logs_and_spans WHERE project_id = ? AND name = 'backend-span' |] (Only testPid)
      backendSummary `shouldSatisfy` \s -> all (`V.elem` (s :: V.Vector Text)) ["session;right-badge-neutral⇒sess-100", "user email;right-badge-neutral⇒u@test.com"]
      send "11223344aabbccdd11223344aabbccdd" "spanaaaa1111" "span-A" [("session.id", "sess-A")] frozenTime
      send "11223344aabbccdd11223344aabbccdd" "spanbbbb2222" "span-B" [("session.id", "sess-B")] frozenTime
      sessionAndUser "11223344aabbccdd11223344aabbccdd" `shouldReturn` [("span-A", Just "sess-A", Nothing), ("span-B", Just "sess-B", Nothing)]
      send "deadbeef11223344deadbeef11223344" "span11112222" "has-session" [("session.id", "sess-merge")] frozenTime
      send "deadbeef11223344deadbeef11223344" "span33334444" "has-user" [("user.id", "usr-merge")] frozenTime
      send "deadbeef11223344deadbeef11223344" "span55556666" "has-neither" [] frozenTime
      find (\(n, _, _) -> n == "has-neither") <$> sessionAndUser "deadbeef11223344deadbeef11223344" `shouldReturn` Just ("has-neither", Just "sess-merge", Just "usr-merge")
      -- Spans aged 5 min land in the sweep's lagged 2–17 min window, which only rows the ingest cache missed reach.
      -- Its clock is a day of its own: another shard's server sweeps the shared TimeFusion on the real one, and got here first.
      let base = addUTCTime (-3 * nominalDay) frozenTime
      send "cafebabe11223344cafebabe11223344" "spaneeee1111" "early-span" [] (addUTCTime (-300) base)
      send "cafebabe11223344cafebabe11223344" "spanffff2222" "late-span" [("session.id", "sess-backfill"), ("user.id", "usr-backfill")] (addUTCTime (-300) base)
      find (\(n, _, _) -> n == "early-span") <$> sessionAndUser "cafebabe11223344cafebabe11223344" `shouldReturn` Just ("early-span", Nothing, Nothing)
      -- Its project list is a cross-project scan, which sees flushed rows only (prod's 2–17 min lag covers it),
      -- and reaches a FLUSH's commit a moment after FLUSH returns.
      flushTelemetry tr
      void $ eventually (runTestBg base tr $ Hasql.withHasqlTimefusion $ BackgroundJobs.activeSessionProjects (addUTCTime (-600) base) base) (elem testPid)
      runTestBg base tr (BackgroundJobs.backfillSessionAttributes tr.trATCtx) `shouldReturn` 1
      find (\(n, _, _) -> n == "early-span") <$> sessionAndUser "cafebabe11223344cafebabe11223344" `shouldReturn` Just ("early-span", Just "sess-backfill", Just "usr-backfill")

    it "geoIngest_placesEveryRecordNotOnlyErrors: client.address, a browser's sender via collector or /v1/traces, SDK geo kept, a server's sender ignored" \tr -> do
      apiKey <- createTestAPIKey tr testPid "geo"
      let export name attrs resource = do
            trId <- show <$> UUIDV4.nextRandom
            spanId' <- show <$> UUIDV4.nextRandom
            ingestSpanReq tr $ mkSpanRequest trId spanId' Nothing name [] Nothing attrs (mkResource apiKey resource) frozenTime
          sender = mkAttr "monoscope.sender_ip" "89.160.20.112"
      export "geo-server" [mkAttr "client.address" "81.2.69.142:4711"] []
      -- Older and socket-level conventions name only the peer; on a server span that peer is the client,
      -- on a client span it is the server it called.
      let peer kind name attr = do
            trId <- show <$> UUIDV4.nextRandom
            spanId' <- show <$> UUIDV4.nextRandom
            ingestSpanReq tr $ withSpanKind kind $ mkSpanRequest trId spanId' Nothing name [] Nothing [mkAttr attr "81.2.69.142"] (mkResource apiKey []) frozenTime
      peer PT.Span'SPAN_KIND_SERVER "geo-peer-server" "net.peer.ip"
      peer PT.Span'SPAN_KIND_CLIENT "geo-peer-client" "network.peer.address"
      export "geo-browser" [] [mkAttr "telemetry.sdk.language" "webjs", sender]
      export "geo-sdk" [mkAttr "client.address" "81.2.69.142", mkAttr "geo.country.iso_code" "NG"] []
      export "geo-proxied" [] [mkAttr "telemetry.sdk.language" "nodejs", sender]
      -- The OTel web SDK sets neither marker; a page view is a browser by its name, as RUM counts it.
      export "Pageview geo-otelweb" [] [sender]
      -- A browser exporting straight to /v1/traces is placed by the address it connected from.
      let direct = mkSpanRequest "c0ffee00c0ffee00c0ffee00c0ffee00" "c0ffee00c0ffee01" Nothing "geo-direct" [] Nothing [] (mkResource apiKey [mkAttr "user_agent.original" "Mozilla/5.0"]) frozenTime
      OtlpServer.httpTracesExport tr.trLogger tr.trATCtx tr.trTracerProvider Nothing (Just "81.2.69.142") (encodeMessage direct) `shouldReturn` (Right "" :: Either ServerError ByteString)
      telemetryDbQuery
        tr
        [sql| SELECT name, attributes->'client'->>'address', attributes___geo___country___iso_code, attributes->'geo'->'locality'->>'name', resource -> 'monoscope' IS NOT NULL
                       FROM otel_logs_and_spans WHERE project_id = ? AND name LIKE '%geo-%' ORDER BY name |]
        (Only testPid)
        `shouldReturn` ( [ ("Pageview geo-otelweb", Just "89.160.20.112", Just "SE", Just "Linköping", False)
                         , ("geo-browser", Just "89.160.20.112", Just "SE", Just "Linköping", False)
                         , ("geo-direct", Just "81.2.69.142", Just "GB", Just "London", False)
                         , ("geo-peer-client", Nothing, Nothing, Nothing, False)
                         , ("geo-peer-server", Nothing, Just "GB", Just "London", False)
                         , ("geo-proxied", Nothing, Nothing, Nothing, False)
                         , ("geo-sdk", Just "81.2.69.142", Just "NG", Nothing, False)
                         , ("geo-server", Just "81.2.69.142:4711", Just "GB", Just "London", False)
                         ]
                           :: [(Text, Maybe Text, Maybe Text, Maybe Text, Bool)]
                       )

    it "standard OTel spans: SDK conventions normalised, outgoing summaries name their host, methods recovered, endpoints keyed without hosts, routes shared across a batch, one row per export" \tr -> do
      pid <- createTestProject tr "standard-otel"
      apiKey <- createTestAPIKey tr pid "std-otel"
      let export kind name attrs resource = do
            trId <- show <$> UUIDV4.nextRandom
            spanId' <- show <$> UUIDV4.nextRandom
            ingestSpanReq tr $ withSpanKind kind $ mkSpanRequest trId spanId' Nothing name [] Nothing attrs resource frozenTime
          -- An auto-instrumented HTTP span (not our SDK).
          stdSpan name method path status host =
            export PT.Span'SPAN_KIND_SERVER name [mkAttr "http.request.method" method, mkAttr "http.response.status_code" (show (status :: Int)), mkAttr "url.path" path, mkAttr "server.address" host] (mkResource apiKey [mkAttr "telemetry.sdk.name" "opentelemetry", mkAttr "telemetry.sdk.language" "nodejs"])
          countWhere :: Query -> Text -> IO Int
          countWhere q v = telemetryDbOne tr q (pid, v)
      for_
        ( [ ("java", PT.Span'SPAN_KIND_SERVER, [mkAttr "http.method" "GET", mkAttr "http.target" "/orders/42?expand=true", mkAttr "net.host.name" "api.java.test", mkAttr "http.route" "/orders/{id}"], "/orders/42", "api.java.test", "GET", "/orders/{id}")
          , ("python", PT.Span'SPAN_KIND_SERVER, [mkAttr "http.request.method" "GET", mkAttr "url.path" "/orders/43", mkAttr "server.address" "api.python.test"], "/orders/43", "api.python.test", "GET", "/orders/{number}")
          , ("nodejs", PT.Span'SPAN_KIND_CLIENT, [mkAttr "http.request.method" "POST", mkAttr "url.full" "https://api.node.test/v1/send/44?expand=true"], "/v1/send/44", "api.node.test", "POST", "/v1/send/{number}")
          , ("go", PT.Span'SPAN_KIND_CLIENT, [mkAttr "http.request.method" "GET", mkAttr "url.full" "https://api.go.test/orders/45", mkAttr "url.template" "/orders/:id"], "/orders/45", "api.go.test", "GET", "/orders/{id}")
          , ("ruby", PT.Span'SPAN_KIND_CLIENT, [mkAttr "http.request.method" "GET", mkAttr "url.path" "/orders/46", mkAttr "server.address" "api.ruby.test"], "/orders/46", "api.ruby.test", "GET", "/orders/{number}")
          ]
            :: [(Text, PT.Span'SpanKind, [PC.KeyValue], Text, Text, Text, Text)]
        )
        \(language, kind, attrs, path, host, method, endpointPath) -> do
          export kind (language <> " HTTP") attrs (mkResource apiKey [mkAttr "telemetry.sdk.language" language, mkAttr "service.name" "fallback-svc"])
          telemetryDbQuery
            tr
            [sql| SELECT attributes___url___path, attributes___http___route, attributes___server___address, attributes___http___request___method, attributes->'monoscope'->'endpoint'->>'route'
                           FROM otel_logs_and_spans WHERE project_id = ? AND name = ? |]
            (pid, language <> " HTTP")
            `shouldReturn` [(Just path, Just endpointPath, Just host, Just method, Just endpointPath)]
          -- Outgoing summaries name the called host, so the provider is visible in the list row.
          summary <- telemetryDbOne tr [sql| SELECT summary FROM otel_logs_and_spans WHERE project_id = ? AND name = ? |] (pid, language <> " HTTP")
          V.elem ("host;neutral⇒" <> host) summary `shouldBe` (kind == PT.Span'SPAN_KIND_CLIENT)
      -- A missing method is recovered from the span name, never assumed to be GET.
      for_ ([("POST /orders/{id}", "POST", "/orders/{id}", True, True), ("HTTP /orders/{id}", "_OTHER", "/orders/{id}", True, True), ("HTTP /orders/42", "_OTHER", "/orders/{number}", False, True), ("PATCH /orders/{id}", "PATCH", "/orders/{id}", False, False)] :: [(Text, Text, Text, Bool, Bool)]) \(name, method, endpointRoute, hasRoute, hasPath) -> do
        export PT.Span'SPAN_KIND_SERVER name ([mkAttr "url.path" "/orders/42" | hasPath] <> [mkAttr "http.route" "/orders/{id}" | hasRoute]) (mkResource apiKey [])
        telemetryDbQuery tr [sql| SELECT attributes___http___request___method, attributes___http___route FROM otel_logs_and_spans WHERE project_id = ? AND name = ? |] (pid, name)
          `shouldReturn` [(Just method, Just endpointRoute)]
      -- #631 re-keyed every endpoint of a project whose server spans carry no host, and minted
      -- `_OTHER` endpoints for Express middleware and browser documentFetch spans.
      for_
        ( [ (PT.Span'SPAN_KIND_SERVER, "POST", [mkAttr "http.request.method" "POST", mkAttr "url.path" "/identity/login"])
          , (PT.Span'SPAN_KIND_INTERNAL, "request middleware - /identity/:id", [mkAttr "http.route" "/identity/:id", mkAttr "express.type" "middleware"])
          , (PT.Span'SPAN_KIND_INTERNAL, "request handler - /identity/:id", [mkAttr "http.request.method" "_OTHER", mkAttr "http.route" "/identity/:id", mkAttr "server.address" "", mkAttr "express.type" "request_handler"])
          , (PT.Span'SPAN_KIND_INTERNAL, "documentFetch", [mkAttr "http.request.method" "GET", mkAttr "url.full" "https://identity.example.com/identity/page"])
          ]
            :: [(PT.Span'SpanKind, Text, [PC.KeyValue])]
        )
        \(kind, name, attrs) -> export kind name attrs (mkResource apiKey [mkAttr "service.name" "identity-svc"])
      replicateM_ 3 $ stdSpan "GET /api/orders" "GET" "/api/orders/12345" 200 "orders.example.com"
      replicateM_ 3 $ stdSpan "POST /api/payments" "POST" "/api/payments" 201 "orders.example.com"
      replicateM_ 3 $ stdSpan "GET" "GET" "/admin/companies/ec8213d0-20e6-4225-bf05-5d8215193d9b/employee-details" 200 "admin.example.com"
      stdSpan "GET /api/users" "GET" "/api/users/550e8400-e29b-41d4-a716-446655440000" 200 "api.example.com"
      stdSpan "GET /nodup" "GET" "/nodup" 200 "nodup.example.com"
      stdSpan "GET /health" "GET" "/health" 200 "mixed.example.com"
      ingestTrace tr apiKey "apitoolkit-http-span" frozenTime
      export PT.Span'SPAN_KIND_SERVER "db.query" [] (mkResource apiKey [])
      -- A batch shares a span's declared route with its unrouted siblings, in either order.
      let storesPath = "/api/stores/6a42926ba6838426a09a58c0/business-hours"
          declared = (route "/api/stores/:id/business-hours" storesPath frozenTime){Telemetry.project_id = pid.toText}
          unrouted = (route "" storesPath frozenTime){Telemetry.project_id = pid.toText}
          caches = one (pid, Projects.defaultProjectCache)
          storesHash = toXXHash $ pid.toText <> "GET" <> "/api/stores/{id}/business-hours"
          canonical = "/api/stores/{id}/business-hours" :: Text
      for_ ([[declared, unrouted], [unrouted, declared]] :: [[Telemetry.OtelLogsAndSpans]]) \spans -> V.map (.hashes) (stampHashesAtIngest caches $ V.fromList spans) `shouldBe` V.replicate 2 (Just $ V.singleton storesHash)
      let stamped = stampHashesAtIngest caches $ V.fromList [unrouted, declared]
      for_ (V.zip stamped (V.fromList [True, False])) \(sp, inferred) -> do
        AesonText attrs <- maybe (fail "missing stamped attributes") pure sp.attributes
        (Map.lookup "url" attrs, Map.lookup "http" attrs, Map.lookup "monoscope" attrs)
          `shouldBe` (Just (AE.object ["path" AE..= storesPath]), Just (AE.object ["request" AE..= AE.object ["method" AE..= ("GET" :: Text)], "route" AE..= canonical]), Just (AE.object ["endpoint" AE..= AE.object ["route" AE..= canonical, "route_inferred" AE..= inferred]]))
      runTestBg frozenTime tr $ Telemetry.handOffBatches tr.trATCtx.extractionWorker caches stamped
      drainExtractionWorker tr
      let endpointsLike :: Text -> IO [(Text, Text, Text)]
          endpointsLike p = dbQuery tr [sql| SELECT method, host, url_path FROM apis.endpoints WHERE project_id = ? AND url_path LIKE ? ORDER BY url_path |] (pid, p)
      endpointsLike "/identity%" `shouldReturn` [("POST", "identity-svc", "/identity/login")]
      telemetryDbQuery tr [sql| SELECT attributes___server___address FROM otel_logs_and_spans WHERE project_id = ? AND name IN ('POST', 'request handler - /identity/:id') ORDER BY name |] (Only pid)
        `shouldReturn` replicate 2 (Only (Just ("identity-svc" :: Text)))
      map (\(_, _, p) -> p)
        <$> dbQuery @_ @(Text, Text, Text) tr [sql| SELECT method, host, url_path FROM apis.endpoints WHERE project_id = ? AND host = 'orders.example.com' ORDER BY url_path |] (Only pid)
        `shouldReturn` ["/api/orders/{number}", "/api/payments"]
      dbQuery tr [sql| SELECT url_path FROM apis.endpoints WHERE project_id = ? AND host = 'admin.example.com' |] (Only pid) `shouldReturn` [Only ("/admin/companies/{uuid}/employee-details" :: Text)]
      dbQuery tr [sql| SELECT url_path, hash FROM apis.endpoints WHERE project_id = ? AND url_path LIKE '/api/stores%' |] (Only pid) `shouldReturn` [(canonical, storesHash)]
      -- Standard spans keep their names (not renamed to monoscope.http); SDK HTTP spans are;
      -- non-HTTP spans are not. With no real TimeFusion, WriteBoth once inserted every span twice.
      countWhere [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? AND name = ? |] `traverse` ["GET /api/users", "GET /health", "monoscope.http", "db.query"] `shouldReturn` [1, 1, 1, 1]
      countWhere [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? AND attributes___server___address = ? |] "nodup.example.com" `shouldReturn` 1
      -- A single-span trace reports its own duration (the end-time fold once ignored the first span).
      trId <- telemetryDbOne tr [sql| SELECT context___trace_id FROM otel_logs_and_spans WHERE project_id = ? AND name = 'db.query' |] (Only pid)
      details <- runTestBg frozenTime tr $ Telemetry.getTraceDetails pid trId (Just frozenTime) frozenTime
      fmap (\(t, ss) -> (t.traceDurationNs > 0, length ss)) details `shouldBe` Just (True, 1)

    it "SDK request messages: acked, secrets redacted before storage, hashes and routes stamped at ingest, endpoints minted" \tr -> do
      pid <- createTestProject tr "sdk-request-messages"
      key <- createTestAPIKey tr pid "sdk-request-messages-key"
      nowTxt <- toText . formatTime defaultTimeLocale "%FT%T%QZ" <$> getCurrentTime
      let scoped value = value & AEL.key "project_id" .~ AE.toJSON pid
          encoded = toStrict . AE.encode . Unsafe.fromJust . convert
          process msgs = runTestBg frozenTime tr (processMessages [(a, m, Just key) | (a, m) <- msgs] HM.empty)
          acks msgs = process msgs >>= either (const $ fail "processMessages returned Left WriteFailure") (pure . fst)
      -- Hashes once arrived only via the extraction worker's UPDATE, minting a duplicate row
      -- version per span in TimeFusion's merge-on-read store; rows carry them before any job runs.
      acks [("m1", encoded $ scoped $ testRequestMsgs.reqMsg1 nowTxt)] `shouldReturn` ["m1"]
      telemetryDbQuery tr [sql| SELECT array_to_string(hashes, ',') FROM otel_logs_and_spans WHERE project_id = ? |] (Only pid) `shouldReturn` [Only (toXXHash $ pid.toText <> "172.31.29.11" <> "GET" <> "/")]
      telemetryDbQuery tr [sql| SELECT attributes___http___route, attributes->'monoscope'->'endpoint'->>'route' FROM otel_logs_and_spans WHERE project_id = ? |] (Only pid) `shouldReturn` [(Just "/" :: Maybe Text, Just "/" :: Maybe Text)]
      let secret = "Bearer must-not-reach-storage" :: Text
          withSecret = case scoped (testRequestMsgs.reqMsg1 nowTxt) of
            AE.Object fields -> AE.Object $ KM.insert "request_headers" (AE.object ["authorization" AE..= ([secret] :: [Text])]) fields
            value -> value
      acks [("redaction", toStrict $ AE.encode withSecret)] `shouldReturn` ["redaction"]
      telemetryDbQuery tr [sql| SELECT attributes->'http'->'request'->'headers'->>'authorization', attributes::text LIKE ? FROM otel_logs_and_spans WHERE project_id = ? AND attributes->'http'->'request'->'headers'->>'authorization' IS NOT NULL |] ("%" <> secret <> "%", pid)
        `shouldReturn` [("[\"[REDACTED]\"]" :: Text, False)]
      telemetryDbOne tr [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? AND attributes::text LIKE ? |] (pid, "%" <> secret <> "%") `shouldReturn` (0 :: Int)
      let rawMsg = "{\"duration\":737639,\"host\":\"3.228.92.161\",\"method\":\"POST\",\"path_params\":{\"0\":\"/service/extension/backup/mboximport\"},\"project_id\":\"00000000-0000-0000-0000-000000000000\",\"proto_minor\":1,\"proto_major\":1,\"query_params\":{\"account-name\":[\"admin\"],\"account-status\":[\"1\"],\"ow\":[\"cmd\"]},\"raw_url\":\"/service/extension/backup/mboximport?account-name=admin&account-status=1&ow=cmd\",\"referer\":\"\",\"request_body\":\"e30=\",\"request_headers\":{\"connection\":[\"upgrade\"],\"host\":[\"3.228.92.161\"],\"x-real-ip\":[\"172.31.5.55\"],\"x-forwarded-for\":[\"138.199.34.206, 172.31.5.55\"],\"content-length\":[\"716\"],\"x-forwarded-proto\":[\"http\"],\"x-forwarded-port\":[\"80\"],\"x-amzn-trace-id\":[\"Root=1-65e01ff0-22108e1659ac458930d6e9b0\"],\"user-agent\":[\"Mozilla/5.0 (Windows NT 6.3; Win64; x64; rv:92.0) Gecko/20100101 Firefox/92.0\"],\"accept-encoding\":[\"gzip, deflate\"],\"content-type\":[\"application/x-www-form-urlencoded\"]},\"response_body\":\"Tm90IEZvdW5k\",\"response_headers\":{\"x-powered-by\":[\"Express\"],\"vary\":[\"Origin\"],\"access-control-allow-credentials\":[\"true\"],\"content-type\":[\"text/html; charset=utf-8\"],\"content-length\":[\"9\"],\"etag\":[\"W/\\\"9-0gXL1ngzMqISxa6S1zx3F4wtLyg\\\"\"]},\"sdk_type\":\"JsExpress\",\"status_code\":404,\"timestamp\":\"" <> nowTxt <> "\",\"url_path\":\"/service/extension/backup/mboximport\",\"errors\":[],\"tags\":[],\"msg_id\":\"fdadc75d-5710-49cd-adfd-2d7547c9ab17\"}"
      rawValue <- either fail pure $ AE.eitherDecodeStrict' (encodeUtf8 rawMsg)
      acks [("raw", toStrict $ AE.encode $ scoped rawValue)] `shouldReturn` ["raw"]
      acks [("m1", encoded $ scoped $ testRequestMsgs.reqMsg1 nowTxt), ("m2", encoded $ scoped $ testRequestMsgs.reqMsg2 nowTxt)] `shouldReturn` ["m1", "m2"]
      drainExtractionWorker tr
      void $ runAllBackgroundJobs frozenTime tr.trATCtx
      endpoints <- fmap fst $ runTestBg frozenTime tr $ Endpoints.endpointRequestStatsPageByProject Endpoints.WithStats pid Endpoints.EndpointQuery{direction = Endpoints.Incoming, archived = False, host = Nothing, search = Nothing, sort = Endpoints.SortEvents, page = 0, perPage = 200, period = Endpoints.Window24h, service = Nothing}
      sort (V.toList $ (.urlPath) <$> endpoints) `shouldBe` ["/", "/api/v1/user/login"]

    -- pubsubMessage_inactiveProject_isDropped: the body names the project, and an unknown or deleted id
    -- was written as a tenant of its own.
    it "pubsubMessage_inactiveProject_isDropped" \tr -> do
      gone <- createTestProject tr "sdk-request-deleted"
      dbExec tr [sql| UPDATE projects.projects SET deleted_at = now(), active = false WHERE id = ? |] (Only gone)
      unknown <- UUIDId <$> UUIDV4.nextRandom
      nowTxt <- toText . formatTime defaultTimeLocale "%FT%T%QZ" <$> getCurrentTime
      let msg pid = toStrict . AE.encode . Unsafe.fromJust . convert $ testRequestMsgs.reqMsg1 nowTxt & AEL.key "project_id" .~ AE.toJSON pid
      runTestBg frozenTime tr (processMessages [("gone", msg gone, Nothing), ("unknown", msg unknown, Nothing)] HM.empty) >>= either (const $ fail "processMessages returned Left WriteFailure") ((`shouldBe` ["gone", "unknown"]) . fst)
      for_ [gone, unknown] \pid -> telemetryDbOne tr [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? |] (Only pid) `shouldReturn` (0 :: Int)

    -- pubsubMessage_keyOfOtherProject_isDropped: the body names the project, so any key holder could
    -- publish into another tenant. A message's x-api-key attribute must resolve to the project it names;
    -- a message without one is taken only by a project that opted out (pre-existing projects).
    -- pubsub_legacyProjectIdUnboundToCredential_isRefused: new projects required no key by default.
    it "pubsubMessage_keyOfOtherProject_isDropped" \tr -> do
      (a, b) <- (,) <$> createTestProject tr "pubsub-bound-a" <*> createTestProject tr "pubsub-bound-b"
      -- Keys must be well-formed (48 base64 chars), or they are refused before any lookup.
      let apiKeyOf = T.justifyLeft 48 '0'
      for_ @[] [(a, apiKeyOf "pubsubA"), (b, apiKeyOf "pubsubB")] \(pid, apiKey) ->
        dbExec tr [sql| INSERT INTO projects.project_api_keys (id, project_id, title, key_prefix) VALUES (gen_random_uuid(), ?, 'pubsub', ?) |] (pid, apiKey)
      let legacy pid =
            dbExec
              tr
              [sql| WITH p AS (UPDATE projects.projects SET require_bound_pubsub = false WHERE id = ? RETURNING id)
                                       INSERT INTO projects.pubsub_unkeyed SELECT id, now() - interval '31 days' FROM p |]
              (Only pid)
      legacy a
      nowTxt <- toText . formatTime defaultTimeLocale "%FT%T%QZ" <$> getCurrentTime
      let msg pid = UUIDV4.nextRandom <&> \mid -> toStrict . AE.encode . Unsafe.fromJust . convert $ testRequestMsgs.reqMsg1 nowTxt & AEL.key "project_id" .~ AE.toJSON pid & AEL.atKey "msg_id" ?~ AE.toJSON mid
          rows pid = telemetryDbOne tr [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? |] (Only pid)
          process msgs = do
            batch <- forM msgs \(ackId, pid, key) -> (ackId,,key) <$> msg pid
            runTestBg frozenTime tr (processMessages batch HM.empty) >>= either (const $ fail "processMessages returned Left WriteFailure") (pure . fst)
      process [("own", a, Just (apiKeyOf "pubsubA")), ("forged", b, Just (apiKeyOf "pubsubA")), ("unknown", a, Just (apiKeyOf "nosuchkey")), ("unbound-a", a, Nothing), ("unbound-b", b, Nothing)]
        `shouldReturn` ["own", "forged", "unknown", "unbound-a", "unbound-b"]
      (,) <$> rows a <*> rows b `shouldReturn` (2 :: Int, 0 :: Int)
      process [("own-b", b, Just (apiKeyOf "pubsubB"))] `shouldReturn` ["own-b"]
      rows b `shouldReturn` 1
      -- pubsub_legacyProjectIdUnboundToCredential_quietLegacyProjectIsBound: 0327 left every older project
      -- taking unkeyed messages. 30 days after 0330 started its window it requires its key. Unkeyed
      -- messages used to restart the window, and anyone holding the shared publisher credential can send
      -- them, so a still-sending project (a, then by the batch above) stayed open; now only an admin
      -- turning the requirement off (d) keeps unkeyed messages coming.
      c <- createTestProject tr "pubsub-legacy-quiet"
      d <- createTestProject tr "pubsub-legacy-opted-out"
      legacy c >> legacy d
      runTestBg frozenTime tr $ traverse_ (Projects.setRequireBoundPubsub d) [True, False]
      runTestBg frozenTime tr $ BackgroundJobs.runHourlyJob frozenTime 0
      process [("unbound-a2", a, Nothing), ("unbound-c", c, Nothing), ("unbound-d", d, Nothing)] `shouldReturn` ["unbound-a2", "unbound-c", "unbound-d"]
      (,,) <$> rows a <*> rows c <*> rows d `shouldReturn` (2, 0, 1)

    it "extraction worker: flushed patterns tag every event, eager batches derive endpoints and hashes" \tr -> do
      -- Its own project: TimeFusion is shared, so a testPid read could see an earlier run's rows.
      pid <- createTestProject tr "extraction-worker"
      worker <- ExtractionWorker.initWorkerState 1 100
      let service = "pattern-membership-regression"
          spans =
            [ ExtractionWorker.BufferedSpan "10000000-0000-4000-8000-000000000001" "pattern-first" "pattern-trace" frozenTime "Connected to database primary" True
            , ExtractionWorker.BufferedSpan "10000000-0000-4000-8000-000000000002" "pattern-second" "pattern-trace" frozenTime "Connected to database replica" False
            , ExtractionWorker.BufferedSpan "10000000-0000-4000-8000-000000000003" "" "" frozenTime "Connected to database <*> <*>" False
            ]
      for_ spans \s ->
        telemetryDbExec
          tr
          [sql| INSERT INTO otel_logs_and_spans (id, project_id, timestamp, start_time, date, kind, context___span_id, context___trace_id, summary)
                        VALUES (?, ?, ?, ?, ?, 'SERVER', NULLIF(?, ''), NULLIF(?, ''), ARRAY[?]) |]
          (s.eventId, pid.toText, frozenTime, frozenTime, frozenTime, s.spanCtxId, s.traceId, s.summary)
      for_ worker.shards \shard -> runTestBg frozenTime tr $ BackgroundJobs.flushDrainTask shard ExtractionWorker.DrainFlushTask{projectId = pid, serviceName = service, spans, flushedAt = frozenTime}
      [(patHash, occurrences, isError)] <- dbQuery tr [sql| SELECT pattern_hash, occurrence_count::int, is_error FROM apis.log_patterns WHERE project_id = ? AND service_name = ? |] (pid, service)
      (occurrences, isError) `shouldBe` (3 :: Int, True)
      telemetryDbOne tr [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? AND array_to_string(hashes, ',') LIKE ? |] (pid.toText, "%pat:" <> (patHash :: Text) <> "%") `shouldReturn` (3 :: Int)
      apiKey <- createTestAPIKey tr pid "extraction-worker"
      replicateM_ 3 $ ingestTrace tr apiKey "GET /api/parity/check" frozenTime
      replicateM_ 3 $ ingestTrace tr apiKey "POST /api/parity/submit" frozenTime
      drainExtractionWorker tr
      dbOne tr [sql| SELECT count(*)::int FROM apis.endpoints WHERE project_id = ? AND url_path LIKE '/api/parity/%' |] (Only pid) `shouldReturn` (2 :: Int)
      tfHashes <- tf tr [HI.sql| SELECT array_to_string(hashes, chr(31)) FROM otel_logs_and_spans WHERE project_id = #{pid.toText} AND name = 'GET /api/parity/check' |]
      V.toList (tfHashes :: V.Vector Text) `shouldSatisfy` \hs -> not (null hs) && all (T.isInfixOf "pat:") hs

    -- extractionShard_noisyProject_leavesRoomForCoTenants: one project filling its shard's queue
    -- made every co-sharded project's batches be refused, so they were stored but never enriched.
    it "extractionShard_noisyProject_leavesRoomForCoTenants" \_ -> do
      worker <- ExtractionWorker.initWorkerState 1 4
      atomically $ writeTVar worker.lifecycle ExtractionWorker.Accepting
      let submit pid = atomically $ ExtractionWorker.submitBatch worker ExtractionWorker.ExtractionBatch{projectId = pid, projectCache = Projects.defaultProjectCache, spans = V.empty @(), spanIds = V.empty, traceIds = V.empty, batchMinTs = frozenTime, batchMaxTs = frozenTime}
      (,) <$> replicateM 4 (submit testPid) <*> submit (UUIDId $ UUID.fromWords 1 2 3 4) `shouldReturn` ([True, True, False, False], True)

    -- processList surfaces dual-write outcomes as 'Either WriteFailure', never a swallowed
    -- exception or a silent ack: Pkg.Queue routes Left to the DLQ with side-tracking headers so
    -- the replay tool rewrites only the missing side.
    it "write retries: transient resets retried within the budget, poison fails fast, TuplesOk swallowed, slow failures stop at the time budget" \tr -> do
      -- B1 of the 2026-06-21 fix: the per-batch project-id / cache lookups retry a transient
      -- reset — an EMPTY SQLSTATE, as pgdog / datafusion-postgres send when resetting a backend
      -- mid-statement — instead of dead-lettering a batch the write path would accept. A real
      -- SQLSTATE stays poison: fail fast → DLQ.
      let retryReadWithin budget t sqlState = do
            counter <- newIORef (0 :: Int)
            res <- try @_ @SomeException $ runTestBg frozenTime t $ Hasql.retryTransientEff budget "read-gate" do
              n <- atomicModifyIORef' counter \c -> (c + 1, c + 1)
              maybe (pure n) (throwIO . serverError) (sqlState n)
            (rightToMaybe res,) <$> readIORef counter
          retryRead = retryReadWithin 2_000_000 tr
      retryRead (\n -> "" <$ guard (n < 3)) `shouldReturn` (Just 3, 3)
      retryRead (const $ Just "23505") `shouldReturn` (Nothing, 1)
      -- Dec 2026: each TimeFusion restart logged hundreds of ERROR lines for retries that then succeeded.
      -- A retry is a warning; only a budget the error outlasts needs a person.
      let retriesIn = logsNamed "retryTransientEff: transient read error, retrying"
          gaveUp = logsNamed "Transient database error outlasted its retry budget"
      (_, recovered) <- withCapturedLogs tr \logged -> retryReadWithin 2_000_000 logged (\n -> "" <$ guard (n < 3))
      (map (elem "warn" . (.lmDomain)) (retriesIn recovered), gaveUp recovered) `shouldBe` ([True, True], [])
      (_, exhausted) <- withCapturedLogs tr \logged -> retryReadWithin 300_000 logged (const $ Just "")
      map (elem "warn" . (.lmDomain)) (gaveUp exhausted) `shouldBe` [False]
      -- TimeFusion's PGWire answers an INSERT with TuplesOk; retryHasqlWrite swallows that into
      -- a 0-row success without reading back. That fabricated success made the 2026-06-12 loss
      -- silent; the under-persist cross-check below is what catches it now.
      runTestBg frozenTime tr (Telemetry.retryHasqlWrite 500_000 "tf" (throwIO (ErrorCall "TimeFusion PGWire: Unexpected result status: TuplesOk")))
        >>= either (\e -> expectationFailure $ "expected the TuplesOk swallow; got Left " <> show (e :: SomeException)) (\(bir :: Telemetry.BulkInsertResult) -> bir.rowsInserted `shouldBe` 0)
      -- An attempt count only bounds the sleeps: with 30s acquisition timeouts TF's 42 attempts
      -- held one batch ~23 minutes past the 300s stall alarm.
      for_ ([(Telemetry.tfWriteBudgetMicros, 6)] :: [(Int, Int)]) \(budget, attempts) -> do
        counter <- newIORef (0 :: Int)
        res <- runTestBg frozenTime tr $ Telemetry.retryHasqlWrite budget "tf" do
          atomicModifyIORef' counter \c -> (c + 1, ())
          sleepMicros 30_000_000
          throwIO (Hasql.HasqlException HP.AcquisitionTimeoutUsageError)
        isLeft (res :: Either SomeException Telemetry.BulkInsertResult) `shouldBe` True
        readIORef counter `shouldReturn` attempts

    it "processList outcomes: acks with one batch identity, TF down or silent → Left, PG down throws, poison isolated, unresolvable keys never silently acked, replays rewrite the batch" \tr -> do
      key <- createTestAPIKey tr testPid "tf-write-failure-spec"
      let send res msgs attrs = runTestBg frozenTime res $ OtlpServer.processList msgs attrs
          right = either (\wf -> expectationFailure ("expected Right; got Left " <> toString (Telemetry.writeFailureSummary wf)) $> ([], [])) (pure . second (map (\(a, _, r) -> (a, r))))
          expectThat what = \case
            Left _ -> pass
            Right (acks, poison) -> expectationFailure $ "expected " <> what <> "; got Right acks=" <> show acks <> " poison=" <> show (map (\(a, _, _) -> a) poison)
          retried = logsNamed "retryHasqlWrite: transient error, retrying"
      -- kafkaAtProjectId_withoutKey_refused: the collector feeding Kafka is the public, unauthenticated
      -- edge, so a project id alone wrote into any project whose UUID was known. It is now dropped
      -- (acked, logged at warn, counted) across logs, traces and metrics unless in OTLP_KEYLESS_PROJECT_IDS.
      forgedPid <- createTestProject tr "forged-kafka-target"
      traceOnly <- (& (TSF.resourceSpans %~ map (PTF.resource . PRF.attributes .~ [mkAttr "at-project-id" testPid.toText]))) <$> createOtelTraceAtTime "" "keyless-span" frozenTime
      let ackProjectOnly :: Text
          ackProjectOnly = "ack-project-id-only"
          projectOnly p = createOtelLogAtTime "" ["valid record from " <> ackProjectOnly] frozenTime & (LSF.resourceLogs %~ map (PLF.resource . PRF.attributes .~ [mkAttr "at-project-id" p.toText]))
          metricOnly = createGaugeMetricAtTime "" [] [] "keyless.metric" 1 frozenTime & (MSF.resourceMetrics %~ map (PMF.resource . PRF.attributes .~ [mkAttr "at-project-id" testPid.toText]))
          signals :: [(Text, HM.HashMap Text Text, BS.ByteString)]
          signals =
            [ ("logs", logsAttrs, encodeMessage (projectOnly testPid))
            , ("traces", HM.singleton "ce-type" "org.opentelemetry.otlp.traces.v1", encodeMessage traceOnly)
            , ("metrics", HM.singleton "ce-type" "org.opentelemetry.otlp.metrics.v1", encodeMessage metricOnly)
            ]
          keyless = tr{trATCtx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.otlpKeylessProjectIds = [testPid]}}}
      before <- countDemoSpans tr ackProjectOnly
      for_ signals \(sig, ceAttrs, payload) -> do
        (forged, refusedLogs) <- withCapturedLogs tr \logged -> send logged [("ack-forged-" <> sig, payload)] ceAttrs
        right forged >>= (`shouldBe` (["ack-forged-" <> sig], []))
        [("warn" `elem` e.lmDomain, logField "label" e, logField "project_id" e) | e <- logsNamed "processList: at-project-id without an API key refused" refusedLogs]
          `shouldBe` [(True, Just (AE.String sig), Just (AE.toJSON testPid))]
        logsNamed "telemetry.write_acknowledged" refusedLogs `shouldBe` []
        (_, allowedLogs) <- withCapturedLogs keyless \logged -> send logged [(ackProjectOnly <> "-" <> sig, payload)] ceAttrs
        map (logField "record_count") (logsNamed "telemetry.write_acknowledged" allowedLogs) `shouldBe` [Just (AE.Number 1)]
      countDemoSpans tr ackProjectOnly `shouldReturn` (before + 1)
      (mixed, mixedLogs) <- withCapturedLogs tr \logged -> send logged [validLogMsg key "ack-keyed-sibling", ("ack-forged-sibling", encodeMessage (projectOnly forgedPid))] logsAttrs
      right mixed >>= (`shouldBe` (["ack-keyed-sibling", "ack-forged-sibling"], []))
      countDemoSpans tr "ack-keyed-sibling" `shouldReturn` 1
      map (logField "project_id") (logsNamed "processList: at-project-id without an API key refused" mixedLogs) `shouldBe` [Just (AE.toJSON forgedPid)]
      -- Two TF write attempts fail like a draining TimeFusion; both batches still ack under one
      -- batch id shared by the retries and the acknowledgment.
      let msgs = [validLogMsg key "ack-good-1", validLogMsg key "ack-good-2"]
          retryDDL =
            [ "CREATE SEQUENCE test_tf_batch_attempt"
            , -- The volatile counter sits behind its own IF: SQL may reorder AND operands.
              "CREATE FUNCTION test_tf_batch_retry() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN IF current_setting('test.retry_tf', true) = 'on' THEN IF nextval('test_tf_batch_attempt') <= 2 THEN RAISE EXCEPTION 'TimeFusion is draining for deployment; retry on the replacement' USING ERRCODE = 'XX000'; END IF; END IF; RETURN NEW; END $$"
            , "CREATE TRIGGER test_tf_batch_retry BEFORE INSERT ON otel_logs_and_spans FOR EACH ROW EXECUTE FUNCTION test_tf_batch_retry()"
            ]
      pgTelemetryTable tr
      withResource tr.trPool \c -> for_ (retryDDL :: [Query]) (execute_ c)
      (results, entries) <-
        withCapturedLogs tr (\logged -> withPgBackedTf logged " options='-c test.retry_tf=on'" \retrying -> forM [msgs, reverse msgs] \batch -> send retrying batch logsAttrs)
          `finally` withResource tr.trPool \c -> for_ (["DROP FUNCTION IF EXISTS test_tf_batch_retry() CASCADE", "DROP SEQUENCE IF EXISTS test_tf_batch_attempt"] :: [Query]) (execute_ c)
      for_ results $ right >=> \(acks, poison) -> (L.sort acks, poison) `shouldBe` (["ack-good-1", "ack-good-2"], [])
      let completed = logsNamed "telemetry.write_acknowledged" entries
          ids = map batchIdOf completed
      (length (retried entries), map (logField "store") (retried entries), map batchIdOf (retried entries)) `shouldBe` (2, replicate 2 (Just "tf"), replicate 2 (join $ listToMaybe ids))
      (length completed, length (L.nub ids), all isJust ids) `shouldBe` (2, 1, True)
      map (\e -> (logField "record_count" e, logField "write.table" e)) completed `shouldBe` replicate 2 (Just (AE.Number 2), Just "otel_logs_and_spans")
      -- Metric acknowledgments carry identity, never payload (direct exports may lack trace context).
      (_, metricEntries) <- withCapturedLogs tr \logged -> ingestMetric logged key [] [] "private.metric.canary" 1 frozenTime
      [metricAck] <- pure $ logsNamed "telemetry.write_acknowledged" metricEntries
      batchIdOf metricAck `shouldSatisfy` isJust
      (case metricAck.lmData of AE.Object o -> L.sort (KM.keys $ KM.delete "span_id" $ KM.delete "trace_id" o); _ -> [])
        `shouldBe` ["elapsed_us", "record_count", "write.batch_id", "write.table"]
      (logField "write.table" metricAck, logField "record_count" metricAck) `shouldBe` (Just "otel_metrics", Just (AE.Number 1))
      -- TF down → Left That, with one batch identity across retries and the terminal failure.
      (_, downEntries) <- withCapturedLogs tr \logged -> breakPools False True logged >>= \down -> send down [validLogMsg key "ack-1"] logsAttrs >>= expectThat "TF-only failure"
      let failed = logsNamed "TF_WRITE_FAILED" downEntries
      (null (retried downEntries), length failed, logsNamed "telemetry.write_acknowledged" downEntries) `shouldBe` (False, 1, [])
      for_ (retried downEntries <> failed) \e -> (batchIdOf e, logField "write.table" e) `shouldBe` (listToMaybe failed >>= batchIdOf, Just "otel_logs_and_spans")
      (listToMaybe failed >>= batchIdOf) `shouldSatisfy` isJust
      -- 2026-06-12: a reachable TF that accepts inserts yet persists nothing (a row trigger keyed
      -- on a GUC only this pool's connection carries) was acked as success; the rows-persisted
      -- cross-check now turns it into Left That → DLQ.
      withResource tr.trPool \c -> mapM_ (execute_ c) silentTfDDL
      (_, silentEntries) <-
        withCapturedLogs tr (\logged -> withPgBackedTf logged " options='-c test.silent_tf=on'" \silent -> send silent [validLogMsg key "ack-silent-tf"] logsAttrs >>= expectThat "TF silent under-persist")
          `finally` withResource tr.trPool \c -> void (execute_ c "DROP TRIGGER IF EXISTS test_silent_tf ON otel_logs_and_spans")
      (map batchIdOf (logsNamed "WRITE_UNDERPERSIST_DETECTED" silentEntries) <&> isJust, logsNamed "telemetry.write_acknowledged" silentEntries) `shouldBe` ([True], [])
      -- PG down trips the project-key lookup before any write (a key not yet looked up misses
      -- the cache): processList throws and Pkg.Queue's outer tryAny routes it via DLQ-or-redeliver.
      uncachedKey <- createTestAPIKey tr testPid "pg-down"
      for_ ([(True, False), (True, True)] :: [(Bool, Bool)]) \(pgDown, tfDown) -> do
        broken <- breakPools pgDown tfDown tr
        try @_ @SomeException (send broken [validLogMsg uncachedKey "ack-1"] logsAttrs) >>= (`shouldSatisfy` isLeft)
      breakPools False True tr >>= \down -> send down [validLogMsg key "ack-good", corruptMsg "ack-poison"] logsAttrs >>= expectThat "TF-only failure on a mixed batch"
      send tr [corruptMsg "ack-poison"] logsAttrs >>= right <&> second (map fst) >>= (`shouldBe` ([], ["ack-poison"]))
      send tr [validLogMsg key "ack-good", corruptMsg "ack-poison"] logsAttrs >>= right <&> second (map fst) >>= (`shouldBe` (["ack-good"], ["ack-poison"]))
      -- An unsupported ce-type once returned Right ([], []): never committed, a hot redelivery loop.
      send tr [validLogMsg key "ack-unsup-1", corruptMsg "ack-unsup-2"] (HM.singleton "ce-type" "org.rrweb.events.v1")
        >>= right
        >>= (`shouldBe` ([], [("ack-unsup-1", "unsupported ce-type"), ("ack-unsup-2", "unsupported ce-type")]))
      -- 2026-07-27: during a 9-minute TimeFusion OOM ~200k rows vanished with no DLQ entry. A
      -- key projectIdsByProjectApiKeys can't resolve drops out of keyToId, convert yields zero
      -- records for a payload that carried spans, and the allEmpty branch acked every offset.
      -- Converted to zero rows is a DROP: it must surface as poison or a failure, never a clean ack.
      -- deadKeyClassifiedFresh: a payload under a key absent from or revoked in the database is acked
      -- and never stored. A live key behind a cached miss (a key racing its own creation) still goes
      -- to the DLQ: classifying it from the cache loses its rows.
      liveBehindMiss <- createTestAPIKey tr testPid "cached-miss-2026-07-27"
      revoked <- createTestAPIKey tr testPid "revoked-2026-07-27"
      dbExec tr [sql| UPDATE projects.project_api_keys SET active = false WHERE key_prefix = ? |] (Only revoked)
      for_ [liveBehindMiss, revoked] \k -> Cache.insert tr.trATCtx.projectKeyCache k Nothing
      let unresolvable = [("ack-unknown-key", "no-such-project-key-2026-07-27"), ("ack-revoked-key", revoked), ("ack-cached-miss", liveBehindMiss)]
      unresolvedBefore <- traverse (countDemoSpans tr . fst) unresolvable
      send tr [validLogMsg k a | (a, k) <- unresolvable] logsAttrs
        >>= right
        >>= ( `shouldBe`
                ( ["ack-unknown-key", "ack-revoked-key"]
                , [("ack-cached-miss", "unresolved project: payload carried telemetry but did not resolve or convert")]
                )
            )
      traverse (countDemoSpans tr . fst) unresolvable `shouldReturn` unresolvedBefore
      -- A DLQ replay rewrites the batch to TimeFusion.
      tfReplayBefore <- countDemoSpans tr "ack-tf-replay"
      send tr [validLogMsg key "ack-tf-replay"] (HM.insert "monoscope-write-failure" "tf-failed" logsAttrs) >>= right >>= (`shouldBe` (["ack-tf-replay"], []))
      countDemoSpans tr "ack-tf-replay" `shouldReturn` (tfReplayBefore + 1)

    -- deadKeyFlood_notStored: one sender's never-issued key raised two attention logs per retry pass
    -- (2026-12-10), and another put ~70k messages through the DLQ in a night (2026-12-24), which
    -- alerted as write failures. It is acked with one info log that carries only a key prefix.
    it "deadKeyFlood_notStored" \tr -> do
      (outcome, logs) <- withCapturedLogs tr \logged -> runTestBg frozenTime logged $ OtlpServer.processList [validLogMsg "no-such-project-key-2026-12-10" "ack-dead-only"] logsAttrs
      (second (map (\(a, _, r) -> (a, r))) <$> rightToMaybe outcome) `shouldBe` Just (["ack-dead-only"], [])
      logsNamed "processList: unresolved or zero-row payload — routing to DLQ instead of acking" logs `shouldBe` []
      map (logField "keys") (logsNamed "processList: dead api key payloads dropped" logs) `shouldBe` [Just (AE.toJSON @[Text] ["no-such-…"])]

    -- kafka_oneUnresolvedKeyParksCobatchedTenantRecords: the public collector batches every sender into one
    -- Kafka record, so a junk or read-only key beside a valid one withheld and parked the valid tenant's rows.
    it "kafka_oneUnresolvedKeyParksCobatchedTenantRecords" \tr -> do
      pid <- createTestProject tr "kafka-cobatched"
      key <- createTestAPIKey tr pid "kafka-cobatched-key"
      let readKey = T.justifyLeft 48 '0' "kafkaCobatchedRead"
      dbExec tr [sql| INSERT INTO projects.project_api_keys (id, project_id, title, key_prefix, key_scope) VALUES (gen_random_uuid(), ?, 'read', ?, 'read') |] (pid, readKey)
      let resourcesOf other k = createOtelLogAtTime k ["cobatched beside " <> other] frozenTime ^. LSF.resourceLogs
          cobatched other = encodeMessage $ createOtelLogAtTime key [] frozenTime & LSF.resourceLogs .~ resourcesOf other key <> resourcesOf other other
      runTestBg frozenTime tr (OtlpServer.processList [("ack-junk", cobatched "no-such-project-key-cobatched"), ("ack-read", cobatched readKey)] logsAttrs)
        >>= either (const $ fail "processList returned Left WriteFailure") (pure . second (map (\(a, _, r) -> (a, r))))
        >>= (`shouldBe` (["ack-junk", "ack-read"], []))
      telemetryDbOne tr [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? |] (Only pid) `shouldReturn` (2 :: Int)

    -- metrics_firstKeyOwnsWholeRecord: a metrics record was filed whole under its first key's project,
    -- so a dead key ahead of live ones lost their metrics and a live one received its neighbours'.
    it "metrics_firstKeyOwnsWholeRecord" \tr -> do
      pids <- traverse (createTestProject tr) ["metrics-cobatched-a", "metrics-cobatched-b"]
      keys <- traverse (\pid -> createTestAPIKey tr pid "metrics-cobatched") pids
      let resourcesOf name k = createGaugeMetricAtTime k [] [] name 1 frozenTime ^. MSF.resourceMetrics
          cobatched name = defMessage & MSF.resourceMetrics .~ concatMap (resourcesOf name) ("no-such-project-key-metrics" : keys)
          stored name = traverse (\pid -> telemetryDbOne tr [sql| SELECT count(*)::int FROM otel_metrics WHERE project_id = ? AND metric_name = ? |] (pid, name :: Text)) pids
      runTestBg frozenTime tr (OtlpServer.processList [("ack-metrics", encodeMessage $ cobatched "cobatched.queue")] (HM.singleton "ce-type" "org.opentelemetry.otlp.metrics.v1"))
        >>= either (fail . toString . Telemetry.writeFailureSummary) (pure . second (map (\(a, _, r) -> (a, r))))
        >>= (`shouldBe` (["ack-metrics"], []))
      runTestBg frozenTime tr $ OtlpServer.processMetricsRequest Nothing (cobatched "cobatched.direct")
      traverse stored ["cobatched.queue", "cobatched.direct"] `shouldReturn` [[1, 1], [1, 1 :: Int]]

    -- tfInsert_oneTenantsPoisonRow_failsCoTenants: a chunk is one TimeFusion insert, so one row TF rejects
    -- (JSON nested past its depth limit, a number past a double) sent every tenant's rows to the DLQ.
    it "tfInsert_oneTenantsPoisonRow_failsCoTenants" \tr -> do
      (innocent, attacker) <- (,) <$> createTestProject tr "tf-poison-innocent" <*> createTestProject tr "tf-poison-attacker"
      (goodKey, badKey) <- (,) <$> createTestAPIKey tr innocent "tf-poison-innocent" <*> createTestAPIKey tr attacker "tf-poison-attacker"
      let deep :: PC.AnyValue
          deep = foldl' (&) (defMessage & PCF.stringValue .~ "deep") (replicate 130 \v -> defMessage & PCF.arrayValue . PCF.values .~ one v)
          poison = createOtelLogAtTime badKey ["poison"] frozenTime & (LSF.resourceLogs . traverse . PLF.scopeLogs . traverse . PLF.logRecords . traverse %~ (PLF.body .~ deep) . (PLF.attributes .~ [mkAttr "payload" "{\"x\":1e400}"]))
      runTestBg frozenTime tr (OtlpServer.processList [validLogMsg goodKey "ack-innocent", ("ack-poison", encodeMessage poison)] logsAttrs)
        >>= either (fail . toString . Telemetry.writeFailureSummary) (pure . fst)
        >>= (`shouldBe` ["ack-innocent", "ack-poison"])
      -- Pub/Sub: an end_time past 2262 overflowed TimeFusion's nanosecond timestamps.
      nowTxt <- toText . formatTime defaultTimeLocale "%FT%T%QZ" <$> getCurrentTime
      let request pid edit = UUIDV4.nextRandom <&> \mid -> toStrict . AE.encode . Unsafe.fromJust . convert $ testRequestMsgs.reqMsg1 nowTxt & AEL.key "project_id" .~ AE.toJSON pid & AEL.atKey "msg_id" ?~ AE.toJSON mid & edit
      legacy <- sequence [("legacy-innocent",,Just goodKey) <$> request innocent id, ("legacy-poison",,Just badKey) <$> request attacker (AEL.key "duration" .~ AE.toJSON (9_000_000_000_000_000_000 :: Int64))]
      runTestBg frozenTime tr (processMessages legacy HM.empty)
        >>= either (fail . toString . Telemetry.writeFailureSummary) (pure . fst)
        >>= (`shouldBe` ["legacy-innocent", "legacy-poison"])
      for_ [innocent, attacker] \pid -> telemetryDbOne tr [sql| SELECT count(*)::int FROM otel_logs_and_spans WHERE project_id = ? |] (Only pid) `shouldReturn` (2 :: Int)
      -- A row the store refuses for a reason not sanitised away: the chunk is split so its other messages land.
      pgTelemetryTable tr
      let refuseDDL =
            [ "CREATE FUNCTION test_tf_refuse_row() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN IF NEW.body::text LIKE '%tf-refused-row%' THEN RAISE EXCEPTION 'refused row' USING ERRCODE = '22023'; END IF; RETURN NEW; END $$"
            , "CREATE TRIGGER test_tf_refuse_row BEFORE INSERT ON otel_logs_and_spans FOR EACH ROW EXECUTE FUNCTION test_tf_refuse_row()"
            ]
      withResource tr.trPool \c -> for_ (refuseDDL :: [Query]) (execute_ c)
      -- pubsubInsert_oneRefusedRow_failsCoTenants: a pull is one insert too, and had no such split.
      pulled <- sequence [("pull-kept",,Just goodKey) <$> request innocent id, ("pull-refused",,Just badKey) <$> request attacker (AEL.key "request_body" .~ AE.toJSON @Text "InRmLXJlZnVzZWQtcm93Ig=="), ("pull-far-future",,Just badKey) <$> request attacker (AEL.key "timestamp" .~ AE.toJSON @Text "12000-01-01T00:00:00Z")]
      (pulledSplit, split) <-
        withPgBackedTf tr "" (\pg -> (,) <$> runTestBg frozenTime pg (processMessages pulled HM.empty) <*> runTestBg frozenTime pg (OtlpServer.processList [validLogMsg goodKey "ack-split-kept", validLogMsg badKey "tf-refused-row", validLogMsg "no-such-project-key-split" "ack-split-dead"] logsAttrs))
          `finally` withResource tr.trPool \c -> void (execute_ c "DROP FUNCTION IF EXISTS test_tf_refuse_row() CASCADE")
      either (fail . toString . Telemetry.writeFailureSummary) (pure . second (map \(a, _, _) -> a)) split `shouldReturn` (["ack-split-dead", "ack-split-kept"], ["tf-refused-row"])
      either (fail . toString . Telemetry.writeFailureSummary) (pure . second (map \(a, _, _) -> a)) pulledSplit `shouldReturn` (["pull-kept", "pull-far-future"], ["pull-refused"])

    -- kafkaKeys_distinctPerBatch_resolveInOneQuery: the Kafka path resolved every distinct key of a poll
    -- batch with its own sequential query on the app pool; anyone can name thousands of well-formed keys.
    it "kafkaKeys_distinctPerBatch_resolveInOneQuery" \tr -> do
      let keys name = [T.justifyLeft 48 '0' (name <> show i) | i <- [1 .. 200 :: Int]]
          msg i = ("ack-distinct-" <> show i, encodeMessage $ createOtelLogAtTime "" [] frozenTime & LSF.resourceLogs .~ concatMap (\k -> createOtelLogAtTime k ["distinct"] frozenTime ^. LSF.resourceLogs) (take 50 $ drop (50 * i) (keys "kafkaDistinct")))
          sessions run = length . filter (("hasql.session" `T.isPrefixOf`) . hotName . snd) . snd <$> withCapturedSpans \tp -> run tr{trTracerProvider = tp}
      sessions (\t -> runTestBg frozenTime t $ OtlpServer.processList (map msg [0 .. 3 :: Int]) logsAttrs) >>= (`shouldSatisfy` (<= 2))
      -- The legacy Pub/Sub path resolved its keys one query each too.
      nowTxt <- toText . formatTime defaultTimeLocale "%FT%T%QZ" <$> getCurrentTime
      pubsub <- forM (take 100 (keys "pubsubDistinct")) \k -> UUIDV4.nextRandom <&> \mid -> (k, toStrict . AE.encode . Unsafe.fromJust . convert $ testRequestMsgs.reqMsg1 nowTxt & AEL.key "project_id" .~ AE.toJSON testPid & AEL.atKey "msg_id" ?~ AE.toJSON mid, Just k)
      sessions (\t -> runTestBg frozenTime t $ processMessages pubsub HM.empty) >>= (`shouldSatisfy` (<= 2))

    it "native Kafka delivery: a broker timeout cannot become a successful producer flush" \tr -> do
      reports <- newTVarIO ([] :: [KP.DeliveryReport])
      let props =
            KP.brokersList [K.BrokerAddress "127.0.0.1:1"]
              <> KP.extraProp "delivery.timeout.ms" "300"
              <> KP.extraProp "request.timeout.ms" "100"
              <> KP.extraProp "linger.ms" "0"
              <> KP.logLevel KP.KafkaLogEmerg
              <> KP.setCallback (KP.deliveryCallback (\report -> atomically $ modifyTVar' reports (report :)))
          acquire = either throwIO pure =<< KP.newProducer props
          record = KP.ProducerRecord (K.TopicName "native-delivery-regression") KP.UnassignedPartition Nothing (Just "payload") (K.headersFromList [])
      bracket acquire KP.closeProducer \producer -> do
        outcome <- timeout 5_000_000
          $ runBackground tr.trLogger tr.trATCtx tr.trTracerProvider
          $ runErrorNoCallStack @K.KafkaError
          $ Queue.runKafkaProducerWith (pure producer)
          $ do
            KE.produceMessage record
            let failed = (False <$ KE.flushProducer) `catchError` (\_ (_ :: K.KafkaError) -> pure True)
            outcomes <- concurrently failed failed
            liftIO $ outcomes `shouldBe` (True, True)
            KE.flushProducer
        observed <- timeout 1_000_000 $ atomically do
          received <- readTVar reports
          check $ not (null received)
          pure received
        observed `shouldSatisfy` maybe False (any (\case KP.DeliveryFailure{} -> True; KP.NoMessageError{} -> True; _ -> False))
        outcome `shouldSatisfy` maybe False isLeft
        fresh <-
          timeout 5_000_000
            $ runBackground tr.trLogger tr.trATCtx tr.trTracerProvider
            $ runErrorNoCallStack @K.KafkaError
            $ Queue.runKafkaProducerWith (pure producer) KE.flushProducer
        fresh `shouldBe` Just (Right ())

    it "parkingReplay_failedDeliveryDoesNotCommitAndHealthyRetryPreservesPayload" \tr -> do
      let dlq = "parking-delivery-regression"
          parking = Queue.parkingTopicFor dlq
      Process.withProcessTerm (Process.setStdin Process.createPipe $ Process.setStdout Process.createPipe $ Process.proc "python3" ["test/fixtures/kafka-delivery-broker.py", toString parking, toString dlq]) \broker -> do
        address <- toText <$> IO.hGetLine (Process.getStdout broker)
        let props = K.brokersList [K.BrokerAddress address] <> K.groupId (K.ConsumerGroupId "parking-delivery-regression") <> K.logLevel K.KafkaLogEmerg <> K.noAutoCommit <> K.extraProp "session.timeout.ms" "6000" <> K.extraProp "heartbeat.interval.ms" "1000"
            withConsumer :: Text -> (K.KafkaConsumer -> IO a) -> IO a
            withConsumer topic = bracket (either throwIO pure =<< K.newConsumer (props <> K.groupId (K.ConsumerGroupId $ "parking-delivery-regression" <> if topic == parking then "" else "-verify") <> K.callbackPollMode K.CallbackPollModeSync) (K.topics [K.TopicName topic] <> K.offsetReset K.Earliest)) (void . K.closeConsumer)
            -- Each probe joins and abandons the replay's group mid-join; the mock coordinator then holds the next
            -- join (and this probe's offset fetch) until that ghost member's session expires.
            committed = withConsumer parking \consumer -> map (.tpOffset) <$> (either throwIO pure =<< K.committed consumer (K.Timeout 15000) [(K.TopicName parking, K.PartitionId 0)])
            control command = do
              IO.hPutStrLn (Process.getStdin broker) command
              IO.hFlush $ Process.getStdin broker
              IO.hGetLine (Process.getStdout broker) `shouldReturn` "ok"
            run producer cap = runBackground tr.trLogger tr.trATCtx tr.trTracerProvider $ runErrorNoCallStack @K.KafkaError $ Queue.runParkingReplayWith (pure producer) props dlq cap
            headers = K.headersFromList [("monoscope-attempt-count", "9"), ("monoscope-next-due-at", "future"), ("monoscope-poison-reason", "old failure"), ("kept", "value")]
            record value = KP.ProducerRecord (K.TopicName parking) (KP.SpecifiedPartition 0) (Just "key") (Just value) headers
            publish value = bracket (either throwIO pure =<< KP.newProducer (KP.brokersList [K.BrokerAddress address] <> KP.logLevel KP.KafkaLogEmerg)) KP.closeProducer \producer -> do
              KP.produceMessage producer (record value) `shouldReturn` Nothing
              KP.flushProducer producer
        bracket (either throwIO pure =<< KP.newProducer (KP.brokersList [K.BrokerAddress address] <> KP.logLevel KP.KafkaLogEmerg)) KP.closeProducer \producer -> do
          publish "first"
          control "fail"
          outcome <- timeout 20_000_000 $ run producer 1
          committed `shouldReturn` [K.PartitionOffsetInvalid]
          outcome `shouldBe` Just (Left $ K.KafkaResponseError K.RdKafkaRespErrTopicAuthorizationFailed)
          control "allow"
          publish "second"
          timeout 45_000_000 (run producer 2) `shouldReturn` Just (Right 2)
          committed `shouldReturn` [K.PartitionOffset 2]
          withConsumer dlq \consumer -> do
            messages <- replicateM 2 $ either throwIO pure =<< K.pollMessage consumer (K.Timeout 10000)
            map (.crValue) messages `shouldBe` [Just "first", Just "second"]
            for_ messages \message -> do
              message.crKey `shouldBe` Just "key"
              let actual = K.headersToList message.crHeaders
              L.lookup "kept" actual `shouldBe` Just "value"
              filter ((`elem` ["monoscope-attempt-count", "monoscope-next-due-at", "monoscope-poison-reason"]) . fst) actual `shouldBe` []

    it "native Kafka delivery: broker success permits repeated flushes" \tr -> do
      let props = KP.extraProp "test.mock.num.brokers" "1" <> KP.extraProp "message.max.bytes" "1000" <> KP.logLevel KP.KafkaLogEmerg
          acquire = either throwIO pure =<< KP.newProducer props
          record = KP.ProducerRecord (K.TopicName "native-delivery-success") KP.UnassignedPartition Nothing (Just "payload") (K.headersFromList [])
      bracket acquire KP.closeProducer \producer -> do
        outcome <-
          timeout 5_000_000
            $ runBackground tr.trLogger tr.trATCtx tr.trTracerProvider
            $ runErrorNoCallStack @K.KafkaError
            $ Queue.runKafkaProducerWith (pure producer)
            $ do
              rejected <- (False <$ KE.produceMessage record{KP.prValue = Just $ BS.replicate 2000 0}) `catchError` (\_ (_ :: K.KafkaError) -> pure True)
              liftIO $ rejected `shouldBe` True
              KE.produceMessage record >> KE.flushProducer >> KE.flushProducer
        outcome `shouldBe` Just (Right ())

    it "pubsub acknowledgement: wait for DLQ flush, retain flush failures, skip Kafka for stored messages" \tr -> do
      broker <- newTVarIO emptyBroker
      let messages = [("source-ack", "poison bytes")]
          poison reason = Right $ Right ([], [("source-ack", "poison bytes", reason)])
          unavailable = K.KafkaBadSpecification "delivery unavailable"
          settle failFlush attrs outcome =
            runBackground tr.trLogger tr.trATCtx tr.trTracerProvider
              $ runErrorNoCallStack @K.KafkaError
              $ runMockProducer broker
              $ interpose @KafkaProducer
                ( \handlerEnv operation -> case operation of
                    FlushProducer | failFlush -> throwError unavailable
                    other -> passthrough handlerEnv other
                )
              $ Queue.pubsubBatchAcks (Queue.retried "otlp_deadletter") "otlp_logs" messages attrs outcome
          delivered expected = do
            afterBatch <- readTVarIO broker
            (length (Map.findWithDefault [] "otlp_deadletter" afterBatch.logs), null afterBatch.pending) `shouldBe` (expected, True)
      settle False mempty (poison "invalid payload") `shouldReturn` Right ["source-ack"]
      delivered 1
      -- A stored batch does not depend on a Kafka connection.
      settle True mempty (Right $ Right (["source-ack"], [])) `shouldReturn` Right ["source-ack"]
      delivered 1
      settle True mempty (poison "invalid payload") `shouldReturn` Left unavailable
      (length . (.pending) <$> readTVarIO broker) `shouldReturn` 1
      -- A retry can duplicate the DLQ copy, but never release an unconfirmed source ack.
      settle False mempty (poison "invalid payload") `shouldReturn` Right ["source-ack"]
      delivered 3

    it "kafka polling: a count-based poll is bounded by bytes, an oversized record is admitted alone, the count limit holds, nothing is committed" \tr -> do
      let poll bVar n = runBackground tr.trLogger tr.trATCtx tr.trTracerProvider $ runErrorNoCallStack @K.KafkaError $ runMockProducer bVar $ runMockConsumer ["otlp_logs"] bVar $ Queue.pollKafkaBatch n
          seeded n value hdrs = newTVarIO $ appendRecords "otlp_logs" hdrs (replicate n value) emptyBroker
      big <- seeded 32 (BS.replicate (8 * 1024 * 1024) 0) (K.headersFromList [])
      fmap (map (fmap (.crOffset))) <$> poll big 5000 `shouldReturn` Right (map (Right . K.Offset) [0 .. 7])
      readTVarIO big >>= \b -> (Map.lookup ("otlp_logs", 0) b.cursor, b.committed) `shouldBe` (Just 8, mempty)
      for_ ([(K.headersFromList [("large", BS.replicate (64 * 1024 * 1024) 0)], 5000, 1), (K.headersFromList [], 2, 2)] :: [(K.Headers, Int, Int)]) \(hdrs, countLimit, expected) -> do
        bVar <- seeded 3 "x" hdrs
        fmap length <$> poll bVar countLimit `shouldReturn` Right expected
        (Map.lookup ("otlp_logs", 0) . (.cursor) <$> readTVarIO bVar) `shouldReturn` Just expected

    -- A partition that went silent as its consumer joined held records unread until the next rebalance, and nothing said so.
    it "watchPartitions_heldPartitionStopsDelivering_alertsNamingIt" \tr -> do
      let topics = ["otlp_logs", "otlp_metrics", "otlp_traces"]
      -- Logs are read to the end, metrics stopped at 2 of 5, traces never delivered.
      bVar <- newTVarIO $ foldl' (\b t -> appendRecords t (K.headersFromList []) (offsets [0 .. 4]) b) emptyBroker{cursor = Map.fromList [(("otlp_logs", 0), 5), (("otlp_metrics", 0), 2)]} topics
      let ends (K.TopicName t) _ = readTVarIO bVar <&> \b -> (K.Offset 0, K.Offset $ fromIntegral $ length $ Map.findWithDefault [] t b.logs)
      (_, logs) <- withCapturedLogs tr \logged ->
        timeout 1_000_000 $ runBackground logged.trLogger logged.trATCtx logged.trTracerProvider $ void $ runErrorNoCallStack @K.KafkaError $ runMockProducer bVar $ runMockConsumer topics bVar $ Queue.watchPartitions 10_000 "test-client" ends
      ordNub [(logField "topic" l, logField "partition" l, logField "lag" l) | l <- logsNamed "kafka.consumer.partition_silent" logs]
        `shouldMatchList` [(Just "otlp_metrics", Just (AE.Number 0), Just (AE.Number 3)), (Just "otlp_traces", Just (AE.Number 0), Just (AE.Number 5))]

    -- The Error effect throws asynchronously, so a handler for ordinary exceptions let it end the consumer.
    -- singleLookupTimeout_pagedOnDeploy: one timed-out lookup during a shutdown sent a critical alert (2026-12-28).
    it "watchPartitions_kafkaLookupFails_keepsWatchingAndAlertsOnlyWhenItRepeats" \tr -> do
      let watching failsAt = do
            bVar <- newTVarIO $ appendRecords "otlp_logs" (K.headersFromList []) (offsets [0 .. 4]) emptyBroker
            asked <- newTVarIO (0 :: Int)
            let ends _ _ = do
                  n <- atomically $ stateTVar asked \n -> (n, n + 1)
                  if failsAt n then throwError K.KafkaInvalidReturnValue else pure (K.Offset 0, K.Offset 5)
            (_, logs) <- withCapturedLogs tr \logged ->
              timeout 1_000_000 $ runBackground logged.trLogger logged.trATCtx logged.trTracerProvider $ void $ runErrorNoCallStack @K.KafkaError $ runMockProducer bVar $ runMockConsumer ["otlp_logs"] bVar $ Queue.watchPartitions 10_000 "test-client" ends
            pure (null $ logsNamed "kafka.consumer.partition_watch_failed" logs, null $ logsNamed "kafka.consumer.partition_silent" logs)
      -- (no failure alert, no silent-partition alert)
      watching (== 0) `shouldReturn` (True, False)
      watching even `shouldReturn` (True, False)
      watching (const True) `shouldReturn` (False, True)

    it "kafka commits: contiguous watermark, DLQ flushed before commit, incomplete-ack chunks reseeked, chunks concurrent, capacity shared across consumers" \tr -> do
      let committedTo n bVar = readTVar bVar >>= \b -> check (Map.lookup ("otlp_logs", 0) b.committed == Just n)
          ackAll tuples _ = pure (Right (map fst tuples, []))
          seeded = newTVarIO $ appendRecords "otlp_logs" (K.headersFromList []) (offsets [0 .. 4]) emptyBroker
      bVar <- seeded
      receivedVar <- newTVarIO ([] :: [(Text, ByteString)])
      (b, spans) <- withCapturedSpans \tp -> drive tr{trTracerProvider = tp} bVar ["otlp_logs"] Queue.KafkaPrimary (\tuples attrs -> atomically (modifyTVar' receivedVar (<> tuples)) >> ackAll tuples attrs) (committedTo 5 bVar)
      [(k, textAttr h "messaging.system", textAttr h "messaging.destination.name") | (k, h) <- spans, hotName h == "kafka.process_batch"] `shouldSatisfy` \bs -> not (null bs) && all (== (Consumer, Just "kafka", Just "otlp_logs")) bs
      received <- readTVarIO receivedVar
      sort (map snd received) `shouldBe` sort (map (encodeUtf8 . show) [0 .. 4 :: Int64])
      length (ordNub $ map fst received) `shouldBe` length received
      Map.lookup ("otlp_logs", 0) b.committed `shouldBe` Just 5
      -- Every record poisoned: the DLQ records become durable (leave `pending`) only when the
      -- committer flushes, right before it commits. Without the gate they stay buffered.
      dlqVar <- seeded
      dlq <- drive tr dlqVar ["otlp_logs"] Queue.KafkaPrimary (\tuples _ -> pure (Right ([], [(t, raw, "forced poison") | (t, raw) <- tuples]))) (committedTo 5 dlqVar)
      let deadLetters = Map.findWithDefault [] "otlp_deadletter" dlq.logs
      (length deadLetters, null dlq.pending, Map.lookup ("otlp_logs", 0) dlq.committed) `shouldBe` (5, True, Just 5)
      let firstHeaders = foldMap (K.headersToList . (.crHeaders)) (take 1 deadLetters)
      map (\name -> snd <$> find ((== name) . fst) firstHeaders) ["monoscope-attempt-count", "original-topic"] `shouldBe` [Just "1", Just "otlp_logs"]
      -- Poison that has exhausted the retry tiers parks, and commits.
      parkVar <- newTVarIO $ appendRecords "otlp_logs" (K.headersFromList [("monoscope-attempt-count", "3")]) (offsets [0 .. 4]) emptyBroker
      parked <- drive tr parkVar ["otlp_logs"] Queue.KafkaPrimary (\tuples _ -> pure (Right ([], [(t, raw, "forced poison") | (t, raw) <- tuples]))) (committedTo 5 parkVar)
      (sort $ map (.crValue) (Map.findWithDefault [] "otlp_deadletter-parking" parked.logs), Map.lookup ("otlp_logs", 0) parked.committed) `shouldBe` (Just <$> offsets [0 .. 4], Just 5)
      -- 2026-06-25 commit-starvation wedge: a no-ack chunk pinned the commit base while the poll
      -- cursor moved on, and librdkafka never redelivers in-session (a 7.6M-lag stall). The loop
      -- seeks back to an un-acked base, including partial acks; ≥2 calls proves a retry happened.
      for_ [const [], take 1, concat . replicate 5 . take 1, const ["unrelated" :: Text]] \firstAcks -> do
        reseekVar <- seeded
        attemptVar <- newTVarIO (0 :: Int)
        healed <- drive tr reseekVar ["otlp_logs"] Queue.KafkaPrimary (\tuples _ -> atomically (stateTVar attemptVar \k -> (k, k + 1)) <&> \n -> Right (if n == 0 then (firstAcks $ map fst tuples, []) else (map fst tuples, []))) (committedTo 5 reseekVar)
        Map.lookup ("otlp_logs", 0) healed.committed `shouldBe` Just 5
        readTVarIO attemptVar >>= (`shouldSatisfy` (>= 2))
      -- Four normal 8MB chunks run concurrently within the shared byte budget.
      let tr4 = tr{trATCtx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.kafkaGroupConcurrency = 4}}}
      fourVar <- newTVarIO $ appendRecords "otlp_logs" (K.headersFromList []) (replicate 8 $ BS.replicate (8 * 1024 * 1024) 0) emptyBroker
      entered <- newTVarIO (0 :: Int)
      four <- drive tr4 fourVar ["otlp_logs"] Queue.KafkaPrimary (\tuples attrs -> atomically (modifyTVar' entered (+ 1)) >> atomically (readTVar entered >>= check . (== 4)) >> ackAll tuples attrs) (committedTo 8 fourVar)
      (,Map.lookup ("otlp_logs", 0) four.committed) <$> readTVarIO entered `shouldReturn` (4, Just 8)
      -- A 64MB chunk holding the shared processing capacity stalls a second consumer, which
      -- resumes once it is released; both commit without losing offsets.
      large <- newTVarIO $ appendRecords "otlp_logs" (K.headersFromList []) [BS.replicate (64 * 1024 * 1024) 0] emptyBroker
      small <- newTVarIO $ appendRecords "otlp_logs" (K.headersFromList []) (offsets [0]) emptyBroker
      (largeEntered, resumed, release) <- (,,) <$> newEmptyMVar <*> newEmptyMVar <*> newEmptyMVar
      withAsync (drive tr large ["otlp_logs"] Queue.KafkaPrimary (\tuples attrs -> liftIO (putMVar largeEntered () >> takeMVar release) >> ackAll tuples attrs) (committedTo 1 large)) \largeWorker -> do
        timeout 2_000_000 (takeMVar largeEntered) `shouldReturn` Just ()
        withAsync (drive tr small ["otlp_logs"] Queue.KafkaPrimary (\tuples attrs -> liftIO (putMVar resumed ()) >> ackAll tuples attrs) (committedTo 1 small)) \smallWorker -> do
          timeout 2_000_000 (atomically $ readTVar small >>= \s -> check (Map.lookup ("otlp_logs", 0) s.cursor == Just 1)) `shouldReturn` Just ()
          timeout 100_000 (takeMVar resumed) `shouldReturn` Nothing
          putMVar release ()
          timeout 2_000_000 (takeMVar resumed) `shouldReturn` Just ()
          for_ ([largeWorker, smallWorker] :: [Async Broker]) $ wait >=> \w -> Map.lookup ("otlp_logs", 0) w.committed `shouldBe` Just 1

    -- 2026-07-09: during a 7h TimeFusion outage the DLQ replay consumer polled retry-tier
    -- records before their next-due-at; subChunksFor skipped them without seeding a tracker
    -- entry, a later due chunk seeded the commit base PAST them, and ~1.9M messages were
    -- committed over — never written nor escalated. A skipped record must also be processed once
    -- due within the session, not stranded until the next rebalance.
    it "kafka DLQ replay: not-yet-due records are redelivered once due, never committed over" \tr -> do
      now <- floor . toRational <$> getPOSIXTime
      let committedAtLeast n bVar = readTVar bVar >>= \s -> check (maybe False (>= n) (Map.lookup ("otlp_deadletter", 0) s.committed))
          -- Stamped monoscope-next-due-at as every retry-tier publish is; KafkaDlqReplay skips them while now < due.
          seedDue bVar due = atomically . modifyTVar' bVar . appendRecords "otlp_deadletter" (K.headersFromList [("monoscope-next-due-at", show due)]) . offsets
      overtaken <- newTVarIO emptyBroker
      alone <- newTVarIO emptyBroker
      for_ ([overtaken, alone] :: [TVar Broker]) \bVar -> seedDue bVar (now + 2 :: Int) [0 .. 4]
      receivedVar <- newTVarIO ([] :: [ByteString])
      -- 1s in, after the first poll skipped 0..4, already-due records land behind them.
      _ <- forkIO $ threadDelay 1_000_000 >> seedDue overtaken (now - 1) [5 .. 9]
      withAsync (drive tr alone ["otlp_deadletter"] Queue.KafkaDlqReplay (\tuples _ -> pure (Right (map fst tuples, []))) (committedAtLeast 5 alone)) \aloneWorker -> do
        b <- drive tr overtaken ["otlp_deadletter"] Queue.KafkaDlqReplay (\tuples _ -> atomically (modifyTVar' receivedVar (<> map snd tuples)) $> Right (map fst tuples, [])) (committedAtLeast 10 overtaken)
        -- Committing 10 declares 0..9 durable and survives restarts: anything unprocessed is lost.
        Map.lookup ("otlp_deadletter", 0) b.committed `shouldBe` Just 10
        sort <$> readTVarIO receivedVar `shouldReturn` sort (map (encodeUtf8 . show) [0 .. 9 :: Int64])
        -- Due 2s in with a 15s backstop: Nothing here is the stranding bug.
        wait aloneWorker >>= \a -> Map.lookup ("otlp_deadletter", 0) a.committed `shouldBe` Just 5

    -- replayStorage_ownBucketFailure_leavesThePartition: such messages used to be held for redelivery.
    it "kafka replay: recordings a project's own bucket did not take move to the retry tiers and are stored once it recovers" \tr -> do
      pid <- createTestProject tr "replay-retry-bucket"
      sid <- UUIDV4.nextRandom
      up <- newIORef False
      let serve _ respond = readIORef up >>= \ok -> respond $ responseLBS (bool status503 status200 ok) [("ETag", "\"e\"")] ""
          recording = toStrict $ AE.encode $ AE.object ["events" AE..= V.singleton (AE.object ["type" AE..= (3 :: Int), "timestamp" AE..= (1 :: Int)]), "sessionId" AE..= sid, "projectId" AE..= pid, "timestamp" AE..= frozenTime]
          tiers = map fst $ Queue.retryTiers "rrweb_undelivered"
          run bVar topics role topic n = do
            b <- driveWith (Replay.replayDeadLetters tr.trATCtx.config) tr bVar topics role Replay.processReplayEvents (readTVar bVar >>= \s -> check (Map.lookup (topic, 0) s.committed == Just n))
            pure (Map.lookup (topic, 0) b.committed, [(t, map (.crValue) rs) | (t, rs) <- Map.toList b.logs, t /= "rrweb-client"])
          stored = length <$> runQueryEffect tr (Replay.sessionFileKeys pid sid)
      Warp.testWithApplication (pure serve) \port -> do
        void $ runQueryEffect tr $ Projects.updateProjectS3Bucket pid $ Just Projects.ProjectS3Bucket{accessKey = "k", secretKey = "s", region = "us-east-1", bucket = "replays", endpointUrl = "http://127.0.0.1:" <> show port}
        bVar <- newTVarIO $ appendRecords "rrweb-client" (K.headersFromList []) [recording, "{"] emptyBroker
        run bVar ["rrweb-client"] Queue.KafkaPrimary "rrweb-client" 2 `shouldReturn` (Just 2, [("rrweb_deadletter", [Just "{"]), ("rrweb_undelivered", [Just recording])])
        -- A message the last tier could not deliver is parked; an undecodable one never enters the tiers.
        exhausted <- newTVarIO $ appendRecords "rrweb_undelivered-retry-600s" (K.headersFromList [("monoscope-attempt-count", "3")]) [recording, "{"] emptyBroker
        (_, parked) <- run exhausted tiers Queue.KafkaDlqReplay "rrweb_undelivered-retry-600s" 2
        filter ((/= "rrweb_undelivered-retry-600s") . fst) parked `shouldBe` [("rrweb_deadletter", [Just "{"]), ("rrweb_undelivered-parking", [Just recording])]
        stored `shouldReturn` 0
        writeIORef up True
        (fst <$> run bVar tiers Queue.KafkaDlqReplay "rrweb_undelivered" 1) `shouldReturn` Just 1
        stored `shouldReturn` 1


testTimeRange :: (Text, Text)
testTimeRange = (toText $ iso8601Show $ addUTCTime (-3600) frozenTime, toText $ iso8601Show $ addUTCTime 3600 frozenTime)


queryLogs :: TestResources -> Projects.ProjectId -> Maybe Text -> IO Log.LogResult
queryLogs tr pid q = call tr (Log.logExplorerDataH pid def{Log.query = q, Log.from = Just (fst testTimeRange), Log.to = Just (snd testTimeRange)})


sessionsView :: TestResources -> Projects.ProjectId -> Maybe Text -> Maybe Text -> IO Log.SessionsView
sessionsView tr pid q order = call tr (Log.logSessionsH pid q Nothing (Just $ fst testTimeRange) (Just $ snd testTimeRange) Nothing order Nothing)


metricsQuery :: TestResources -> Projects.ProjectId -> Maybe Charts.DataType -> Text -> Text -> IO Charts.MetricsData
metricsQuery tr pid dataType source q = runQueryEffect tr $ Charts.queryMetrics Nothing dataType (Just pid) (Just q) Nothing Nothing (Just $ fst testTimeRange) (Just $ snd testTimeRange) (Just source) Nothing []


tf :: HI.DecodeResult a => TestResources -> HI.Sql -> IO a
tf tr = runTestBg frozenTime tr . Hasql.withHasqlTimefusion . Hasql.interp


-- | An array column's @::text@ as numbers, in both the Postgres (@{1,3,5}@) and real
-- TimeFusion (@[1, 3, 5]@) renderings.
parseNumArray :: Text -> [Double]
parseNumArray = mapMaybe (readMaybe . toString) . filter (not . T.null) . T.split (`elem` (",{}[] " :: [Char]))


emptySpan :: UTCTime -> Telemetry.OtelLogsAndSpans
emptySpan now = Telemetry.OtelLogsAndSpans{project_id = testPid.toText, id = "", timestamp = now, observed_timestamp = Nothing, context = Nothing, level = Nothing, severity = Nothing, body = Nothing, attributes = Nothing, resource = Nothing, hashes = Nothing, kind = Nothing, status_code = Nothing, status_message = Nothing, start_time = now, end_time = Nothing, events = Nothing, links = Nothing, duration = Nothing, name = Nothing, parent_id = Nothing, summary = V.empty, date = now, errors = Nothing, message_size_bytes = 0}


-- | A server span declaring http.route @r@ for url.path @p@.
route :: Text -> Text -> UTCTime -> Telemetry.OtelLogsAndSpans
route r p now = (emptySpan now){Telemetry.kind = Just "server", Telemetry.attributes = Just $ AesonText $ fromList [("http", AE.object ["request" AE..= AE.object ["method" AE..= ("GET" :: Text)], "route" AE..= r]), ("url", AE.object ["path" AE..= p])]}


logsAttrs :: HM.HashMap Text Text
logsAttrs = HM.singleton "ce-type" "org.opentelemetry.otlp.logs.v1"


-- | The ack id in the body is what makes a row attributable to one message.
validLogMsg :: Text -> Text -> (Text, ByteString)
validLogMsg apiKey ackId = (ackId, encodeMessage $ createOtelLogAtTime apiKey ["valid record from " <> ackId] frozenTime)


corruptMsg :: Text -> (Text, ByteString)
corruptMsg ackId = (ackId, "this is not a valid protobuf payload")


-- | Rows one message wrote to the demo project, in the store the write leg targets. Scoped to
-- the ack id, not the project: CI shards share ONE TimeFusion and 31 spec files write to the
-- nil demo project, which is what made a project-wide count fail in CI but pass locally. The
-- hasql TF pool is read when TF writes are on (trPool always points at the main DB); a genuine
-- duplicate of THIS message still counts 2.
countDemoSpans :: TestResources -> Text -> IO Int
countDemoSpans tr ackId =
  fromIntegral @Int64
    <$> runTestBg frozenTime tr (Hasql.withHasqlTimefusion (Hasql.interpScalar (rawSql $ "SELECT count(*)::int8 FROM otel_logs_and_spans WHERE project_id = '" <> testPid.toText <> "' AND body::text LIKE '%valid record from " <> ackId <> "%'")))


-- | TF writes on, with the main and/or TimeFusion hasql pool pointed at a closed loopback
-- port, so acquisition fails with ECONNREFUSED and write failures need no second DB.
breakPools :: Bool -> Bool -> TestResources -> IO TestResources
breakPools pgDown tfDown tr = do
  let ctx = tr.trATCtx
      broken down pool = if down then mkHasqlPool 1 "postgresql://postgres:postgres@127.0.0.1:1/postgres" else pure pool
  pg <- broken pgDown ctx.hasqlPool
  tfPool <- broken tfDown ctx.hasqlTimefusionPool
  pure tr{trATCtx = ctx{hasqlPool = pg, hasqlTimefusionPool = tfPool}}


-- | Postgres holds no telemetry (migration 0313): the PG-backed TimeFusion below writes to a Postgres copy
-- of TimeFusion's own @otel_logs_and_spans@, its Variant columns as jsonb.
pgTelemetryTable :: TestResources -> IO ()
pgTelemetryTable tr = do
  cols <- telemetryDbQuery @_ @(Text, Text) tr "SELECT column_name, data_type FROM information_schema.columns WHERE table_name = 'otel_logs_and_spans'" ()
  let pgType c t
        | c `elem` ["attributes", "body", "context", "errors", "events", "resource", "severity"] = "jsonb"
        | otherwise = fromMaybe (bool (bool "text" "text[]" ("List(" `T.isPrefixOf` t)) "timestamptz" ("Timestamp" `T.isPrefixOf` t)) $ L.lookup t [("Boolean", "boolean"), ("Int32", "integer"), ("Int64", "bigint"), ("Float64", "double precision"), ("Date32", "date"), ("List(Float64)", "double precision[]"), ("List(Int64)", "bigint[]")]
  dbExec tr (fromString $ toString $ "CREATE TABLE IF NOT EXISTS otel_logs_and_spans (" <> T.intercalate ", " ["\"" <> c <> "\" " <> pgType c t | (c, t) <- cols] <> ")") ()


-- | A TimeFusion pool on the test DB whose connections carry @options@ (e.g. a GUC a test trigger keys on).
withPgBackedTf :: TestResources -> ByteString -> (TestResources -> IO a) -> IO a
withPgBackedTf tr options action = bracket (mkHasqlPool 1 $ tr.trConnStr <> options) OHasql.release \pool ->
  let ctx = tr.trATCtx
   in action tr{trATCtx = ctx{hasqlTimefusionPool = pool, timefusionWrite = Telemetry.TfWrite True False}}


silentTfDDL :: [Query]
silentTfDDL =
  [ "CREATE OR REPLACE FUNCTION test_silent_tf_discard() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN IF current_setting('test.silent_tf', true) = 'on' THEN RETURN NULL; END IF; RETURN NEW; END $$"
  , "DROP TRIGGER IF EXISTS test_silent_tf ON otel_logs_and_spans"
  , "CREATE TRIGGER test_silent_tf BEFORE INSERT ON otel_logs_and_spans FOR EACH ROW EXECUTE FUNCTION test_silent_tf_discard()"
  ]


-- | A hasql server error with the given SQLSTATE.
serverError :: Text -> Hasql.HasqlException
serverError code = Hasql.HasqlException $ HP.SessionUsageError (HE.StatementSessionError 1 0 "select 1" [] True (HE.ServerStatementError (HE.ServerError code "Server error" Nothing Nothing Nothing)))


logField :: AE.Key -> LogMessage -> Maybe AE.Value
logField key message = case message.lmData of AE.Object fields -> KM.lookup key fields; _ -> Nothing


batchIdOf :: LogMessage -> Maybe UUID.UUID
batchIdOf message = logField "write.batch_id" message >>= \case AE.String v -> UUID.fromText v; _ -> Nothing


logsNamed :: Text -> [LogMessage] -> [LogMessage]
logsNamed name = filter ((== name) . (.lmMessage))


-- | An in-memory Kafka shared by the producer and consumer interpreters: each topic is an
-- append-only log (offset = index). Produced records wait in @pending@ (librdkafka's async send
-- queue) until 'FlushProducer' makes them durable, so the consumer's flush-before-commit gate is
-- exercised end to end.
data Broker = Broker
  { logs :: Map Text [K.ConsumerRecord (Maybe ByteString) (Maybe ByteString)]
  , pending :: [(Text, Maybe ByteString, K.Headers)]
  , cursor :: Map (Text, Int) Int
  , committed :: Map (Text, Int) Int64
  }


emptyBroker :: Broker
emptyBroker = Broker mempty mempty mempty mempty


appendRecord :: Text -> Maybe ByteString -> K.Headers -> Broker -> Broker
appendRecord topic val hdrs b =
  let existing = Map.findWithDefault [] topic b.logs
   in b{logs = Map.insert topic (existing <> [K.ConsumerRecord (K.TopicName topic) (K.PartitionId 0) (K.Offset $ fromIntegral $ length existing) K.NoTimestamp hdrs Nothing val]) b.logs}


runMockProducer :: IOE :> es => TVar Broker -> Eff (KafkaProducer ': es) a -> Eff es a
runMockProducer bVar = interpret \_ -> \case
  ProduceMessage KP.ProducerRecord{KP.prTopic = topic, KP.prValue = val, KP.prHeaders = hdrs} -> atomically $ modifyTVar' bVar \b -> b{pending = b.pending <> [(topic.unTopicName, val, hdrs)]}
  FlushProducer -> atomically $ modifyTVar' bVar \b -> (foldl' (\acc (t, v, h) -> appendRecord t v h acc) b b.pending){pending = []}
  -- Spelled out so a kafka-effectful bump that adds an op fails to compile here too (see cabal.project).
  AskProducerHandle -> error "runMockProducer: AskProducerHandle"
  ProduceMessage' _ _ -> error "runMockProducer: ProduceMessage'"
  ProduceMessageSync _ -> error "runMockProducer: ProduceMessageSync"
  ProduceMessageBatch _ -> error "runMockProducer: ProduceMessageBatch"
  InitTransactions _ -> error "runMockProducer: InitTransactions"
  BeginTransaction -> error "runMockProducer: BeginTransaction"
  CommitTransaction _ -> error "runMockProducer: CommitTransaction"
  AbortTransaction _ -> error "runMockProducer: AbortTransaction"
  SendOffsetsToTransaction{} -> error "runMockProducer: SendOffsetsToTransaction"


-- | Reads the subscribed @topics@ in offset order; commit records the high-water offset per (topic, 0).
runMockConsumer :: IOE :> es => [Text] -> TVar Broker -> Eff (KafkaConsumer ': es) a -> Eff es a
runMockConsumer topics bVar = interpret \_ -> \case
  PollMessage _ -> viaNonEmpty head <$> pullBatch 1
  PollMessageBatch _ (K.BatchSize n) -> map Right <$> pullBatch n
  CommitPartitionsOffsets _ tps -> atomically $ modifyTVar' bVar \b -> b{committed = foldl' recordTp b.committed tps}
  SeekPartitions tps _ -> atomically $ modifyTVar' bVar \b -> b{cursor = foldl' seekCursor b.cursor tps}
  PausePartitions _ -> pass
  ResumePartitions _ -> pass
  Assignment -> pure $ Map.fromList [(K.TopicName t, [K.PartitionId 0]) | t <- topics]
  Position tps -> readTVarIO bVar <&> \b -> offsetsIn (fromIntegral <$> b.cursor) tps
  Committed _ tps -> readTVarIO bVar <&> \b -> offsetsIn b.committed tps
  _ -> error "runMockConsumer: unmocked consumer op"
  where
    offsetsIn :: Map (Text, Int) Int64 -> [(K.TopicName, K.PartitionId)] -> [K.TopicPartition]
    offsetsIn at tps = [K.TopicPartition t p $ maybe K.PartitionOffsetInvalid K.PartitionOffset $ Map.lookup (t.unTopicName, p.unPartitionId) at | (t, p) <- tps]
    pullBatch n = do
      batch <- atomically do
        b <- readTVar bVar
        let pull (acc, st) topic
              | length acc >= n = (acc, st)
              | otherwise =
                  let c = Map.findWithDefault 0 (topic, 0) st
                      taken = take (n - length acc) (drop c (Map.findWithDefault [] topic b.logs))
                   in (acc <> taken, Map.insert (topic, 0) (c + length taken) st)
            (recs, cursor') = foldl' pull ([], b.cursor) topics
        writeTVar bVar b{cursor = cursor'}
        pure recs
      when (null batch) (threadDelay 20_000)
      pure batch
    recordTp m (K.TopicPartition (K.TopicName t) (K.PartitionId p) (K.PartitionOffset o)) = Map.insertWith max (t, p) o m
    recordTp m _ = m
    seekCursor c (K.TopicPartition (K.TopicName t) (K.PartitionId p) (K.PartitionOffset o)) = Map.insert (t, fromIntegral p) (fromIntegral o) c
    seekCursor c _ = c


-- | Run decoupledLoop against the in-memory broker until @done@ fires (15s backstop); returns the final broker.
drive :: TestResources -> TVar Broker -> [Text] -> Queue.KafkaRole -> ([(Text, ByteString)] -> HashMap Text Text -> ATBackgroundCtx (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))) -> STM () -> IO Broker
drive = driveWith (Queue.retried "otlp_deadletter")


driveWith :: Queue.DeadLetters -> TestResources -> TVar Broker -> [Text] -> Queue.KafkaRole -> ([(Text, ByteString)] -> HashMap Text Text -> ATBackgroundCtx (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))) -> STM () -> IO Broker
driveWith deadLetters tr bVar topics role fn done = do
  let loop = runBackground tr.trLogger tr.trATCtx tr.trTracerProvider $ void $ runErrorNoCallStack @K.KafkaError $ runMockProducer bVar $ runMockConsumer topics bVar $ Queue.decoupledLoop tr.trATCtx role 1000 "test-client" deadLetters fn
  void $ timeout 15_000_000 $ race_ loop (atomically done)
  readTVarIO bVar


appendRecords :: Text -> K.Headers -> [ByteString] -> Broker -> Broker
appendRecords topic hdrs vals b = foldl' (\acc v -> appendRecord topic (Just v) hdrs acc) b vals


-- | Record payloads naming their offsets, so a test can tell which records were processed.
offsets :: [Int64] -> [ByteString]
offsets = map show
