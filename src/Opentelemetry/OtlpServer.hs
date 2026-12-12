{-# LANGUAGE StrictData #-}

-- The Relude redirect rule self-matches the bare 'fromException' (no-op rewrite).
{- HLINT ignore "Use 'fromException' from Relude" -}

module Opentelemetry.OtlpServer (
  processList,
  runServer,
  httpTracesExport,
  httpLogsExport,
  -- Exported for testing
  logsServiceExport,
  traceServiceExport,
  metricsServiceExport,
  processLogsRequest,
  processTraceRequest,
  processMetricsRequest,
  migrateHttpSemanticConventions,
  parseConnectionString,
  migrateElasticsearchPathParts,
  deriveClientAddress,
  placeRecords,
  countryOf,
  ingestOtelRecords,
  collectUsageReport,
  geoFields,
  nanosecondsToUTC,
  attrPairsToJSON,
  maxOtlpBytes,
  validTsOr,
) where

import Control.Concurrent (threadDelay)
import Control.Exception.Annotated (checkpoint)
import Control.Lens (ASetter', lengthOf)
import Data.Aeson qualified as AE
import Data.Aeson.Extra (lodashMerge)
import Data.Aeson.Key qualified as AEK
import Data.Aeson.KeyMap qualified as KEM
import Data.Annotation (toAnnotation)
import Data.Base64.Types qualified as B64
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Cache qualified as Cache
import Data.CaseInsensitive qualified as CI
import Data.Char (isDigit)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Sleep (Sleep)
import Data.Fixed (Fixed (MkFixed))
import Data.GeoIP2 qualified as GeoIP2
import Data.HashMap.Strict qualified as HM
import Data.HashSet qualified as HS
import Data.IP (IP)
import Data.List qualified as L
import Data.Map qualified as Map
import Data.ProtoLens.Encoding (decodeMessage, encodeMessage)
import Data.ProtoLens.Field (field)
import Data.Scientific (fromFloatDigits)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Data.Time.Clock (secondsToNominalDiffTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import Effectful
import Effectful.Concurrent (Concurrent)
import Effectful.Error.Static (throwError)
import Effectful.Exception (try)
import Effectful.Labeled (Labeled)
import Effectful.Log (Log)
import Effectful.Reader.Static (ask)
import Effectful.Reader.Static qualified as Eff
import Effectful.Time qualified as Time
import Log (LogLevel (..), Logger, runLogT)
import Log qualified as LogBase
import Models.Projects.ProjectApiKeys qualified as ProjectApiKeys
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.Telemetry (Context (..), OtelLogsAndSpans (..), Severity (..), generateSummary)
import Models.Telemetry.Telemetry qualified as Telemetry
import Network.GRPC.Common
import Network.GRPC.Common.Compression qualified as Compr
import Network.GRPC.Common.Protobuf
import Network.GRPC.Server (ClientDisconnected (..), RequestHandler, RpcHandler, ServerParams (..), SomeRpcHandler, getRequestMetadata, mkRpcHandler, recvFinalInput, sendFinalOutput)
import Network.GRPC.Server.Run hiding (runServer)
import Network.GRPC.Server.StreamType (Methods (..), fromMethods)
import Network.HTTP.Semantics (InpObj (..))
import Network.HTTP.Semantics.Server (responseNoBody)
import Network.HTTP.Semantics.Server.Internal (Request (..))
import Network.HTTP.Types (status200)
import OpenTelemetry.Attributes qualified as OA
import OpenTelemetry.Trace (TracerProvider)
import Pkg.DeriveUtils (AesonText (..), unAesonTextMaybe, unUUIDId)
import Pkg.GenAI qualified as GenAI
import Pkg.IngestBudget qualified as IngestBudget
import Pkg.LiveTail qualified as LiveTail
import Pkg.Metrics (wireTypeErrorsRef)
import Pkg.Metrics qualified as Metrics
import Pkg.Parser qualified as Parser
import Pkg.QueryCache qualified as QueryCache
import Pkg.UsageTelemetry qualified as UsageTelemetry
import ProcessMessage (ensureUrlParams, fetchIngestCaches, overFreeTierQuota, sampleMetrics, sampleSpans, stampHashesAtIngest, urlPathFromRawUrl)
import Relude hiding (ask)
import Relude.Extra.Enum (safeToEnum)
import Servant (NoContent (..), ServerError (..), err400, err404, err503)
import System.Config (AuthContext (..), EnvConfig (..))
import System.IO.Unsafe (unsafePerformIO)
import System.Logging qualified as Log
import System.Tracing (SpanKind (Server), Tracing, batchSpanAttrs, withSpanKind, withSpan_)
import System.Types (ATBackgroundCtx, ATBaseCtx, DB, runBackground)
import UnliftIO.Async (forConcurrently_, race_)
import UnliftIO.Exception (bracket, finally, handleJust, impureThrow, throwIO, tryAny)
import Utils (b64ToJson, jsonToMap, nestedJsonFromDotNotation)
import "base16-bytestring" Data.ByteString.Base16 qualified as B16
import "base64" Data.ByteString.Base64 qualified as B64
import "monoscope-proto" Proto.Opentelemetry.Proto.Collector.Logs.V1.LogsService qualified as LS
import "monoscope-proto" Proto.Opentelemetry.Proto.Collector.Logs.V1.LogsService_Fields qualified as LSF
import "monoscope-proto" Proto.Opentelemetry.Proto.Collector.Metrics.V1.MetricsService qualified as MS
import "monoscope-proto" Proto.Opentelemetry.Proto.Collector.Metrics.V1.MetricsService_Fields qualified as MSF
import "monoscope-proto" Proto.Opentelemetry.Proto.Collector.Trace.V1.TraceService qualified as TS
import "monoscope-proto" Proto.Opentelemetry.Proto.Collector.Trace.V1.TraceService_Fields qualified as TSF
import "monoscope-proto" Proto.Opentelemetry.Proto.Common.V1.Common qualified as PC
import "monoscope-proto" Proto.Opentelemetry.Proto.Common.V1.Common_Fields qualified as PCF
import "monoscope-proto" Proto.Opentelemetry.Proto.Logs.V1.Logs qualified as PL
import "monoscope-proto" Proto.Opentelemetry.Proto.Logs.V1.Logs_Fields qualified as PLF
import "monoscope-proto" Proto.Opentelemetry.Proto.Metrics.V1.Metrics qualified as PM
import "monoscope-proto" Proto.Opentelemetry.Proto.Metrics.V1.Metrics_Fields qualified as PMF
import "monoscope-proto" Proto.Opentelemetry.Proto.Resource.V1.Resource qualified as PR
import "monoscope-proto" Proto.Opentelemetry.Proto.Resource.V1.Resource_Fields qualified as PRF
import "monoscope-proto" Proto.Opentelemetry.Proto.Trace.V1.Trace qualified as PT
import "monoscope-proto" Proto.Opentelemetry.Proto.Trace.V1.Trace_Fields qualified as PTF


-- | Custom request metadata for OTLP services containing optional API key from Authorization header
newtype OtlpRequestMetadata = OtlpRequestMetadata {apiKey :: Maybe Text}
  deriving (Eq, Show)


-- | Parse API key from gRPC metadata (Authorization header, x-api-key header)
instance ParseMetadata OtlpRequestMetadata where
  parseMetadata metadata = do
    let findHeader name = find (\case CustomMetadata (AsciiHeader n) _ -> CI.mk n == CI.mk name; _ -> False) metadata
        extractValue (CustomMetadata _ value) = T.strip $ decodeUtf8 value
        stripBearer v = fromMaybe v $ T.stripPrefix "Bearer " v
        apiKey = (stripBearer . extractValue <$> findHeader "authorization") <|> (extractValue <$> findHeader "x-api-key")
    pure $ OtlpRequestMetadata{apiKey}


-- | OTLP common.proto v1.10 added `AnyValue.string_value_strindex`, a reference
-- into `ProfilesDictionary.string_table`. The spec scopes it to the Profiling
-- signal and instructs non-profiling receivers to treat it as absent and emit
-- a non-fatal warning. We don't ingest profiles, so we always treat it as
-- absent. The counter is bumped from a pure context (anyValueToJSON), so we
-- use the same unsafePerformIO+NOINLINE trick as `wireTypeErrorsRef` itself,
-- and force evaluation by threading the value through.
noteProfilingStrindex :: a -> a
{-# NOINLINE noteProfilingStrindex #-}
noteProfilingStrindex x = unsafePerformIO $ do
  atomicModifyIORef' wireTypeErrorsRef $ \(m, dropped) ->
    let example = AE.object ["spec" AE..= ("AnyValue.string_value_strindex is profiling-only per OTLP common.proto v1.10; treated as absent per spec" :: Text)]
     in ((HM.alter (Just . maybe (1, example) (first (+ 1))) "schema:profiling_strindex_in_telemetry" m, dropped), ())
  pure x


-- | Minimum valid timestamp in nanoseconds (Year 2000)
-- We consider any timestamp before this as invalid/unset
minValidTimestampNanos :: Word64
minValidTimestampNanos = 946684800000000000


-- | Keys that carry project identity and must not be stored in telemetry payloads
projectSecretKeys :: [Text]
projectSecretKeys = ["at-project-key", "at-project-id", "x-api-key"]


-- | Extract a string attribute by key from a KeyValue list
getAttr :: Text -> [PC.KeyValue] -> Maybe Text
getAttr !key kvs = (^. PCF.value . PCF.stringValue) <$> find ((== key) . (^. PCF.key)) kvs


-- | Extract a string from inside a kvlist attribute (e.g. x-api-key inside grpc.metadata)
getNestedAttr :: Text -> Text -> [PC.KeyValue] -> Maybe Text
getNestedAttr !outerKey !innerKey kvs = do
  kv <- find ((== outerKey) . (^. PCF.key)) kvs
  PC.AnyValue'KvlistValue kvl <- kv ^. PCF.value . PCF.maybe'value
  (^. PCF.value . PCF.stringValue) <$> find ((== innerKey) . (^. PCF.key)) (kvl ^. PCF.values)


-- | Extract API key from attributes, checking at-project-key, x-api-key, then x-api-key inside grpc.metadata/http.headers
getApiKeyAttr :: [PC.KeyValue] -> Maybe Text
getApiKeyAttr kvs =
  getAttr "at-project-key" kvs
    <|> getAttr "x-api-key" kvs
    <|> getNestedAttr "grpc.metadata" "x-api-key" kvs
    <|> getNestedAttr "http.headers" "x-api-key" kvs


-- | Per-resource attribute lookup: resource-level attrs, falling back to the
-- first record's attrs that carries the key. Parameterized by the resource-attrs
-- accessor and the flattened per-record attrs accessor so spans/logs share it.
resourceAttributeValue :: (r -> [PC.KeyValue]) -> (r -> [[PC.KeyValue]]) -> Text -> V.Vector r -> V.Vector Text
resourceAttributeValue resAttrs recAttrs !attribute =
  V.mapMaybe (\r -> getAttr attribute (resAttrs r) <|> listToMaybe (mapMaybe (getAttr attribute) (recAttrs r)))


getSpanAttributeValue :: Text -> V.Vector PT.ResourceSpans -> V.Vector Text
getSpanAttributeValue =
  resourceAttributeValue
    (^. PTF.resource . PRF.attributes)
    (\rs -> [s' ^. PTF.attributes | ss <- rs ^. PTF.scopeSpans, s' <- ss ^. PTF.spans])


getSpanApiKey :: V.Vector PT.ResourceSpans -> V.Vector Text
getSpanApiKey = V.mapMaybe (\rs -> getApiKeyAttr (rs ^. PTF.resource . PRF.attributes))


getLogAttributeValue :: Text -> V.Vector PL.ResourceLogs -> V.Vector Text
getLogAttributeValue =
  resourceAttributeValue
    (^. PLF.resource . PRF.attributes)
    (\rl -> [r' ^. PLF.attributes | sl <- rl ^. PLF.scopeLogs, r' <- sl ^. PLF.logRecords])


getLogApiKey :: V.Vector PL.ResourceLogs -> V.Vector Text
getLogApiKey = V.mapMaybe (\rl -> getApiKeyAttr (rl ^. PLF.resource . PRF.attributes))


-- | Narrow the batch's key→project map to the keys a single message carried.
pidsForKeys :: HM.HashMap Text Projects.ProjectId -> V.Vector Text -> V.Vector (Text, Projects.ProjectId)
pidsForKeys keyToId pkeys = V.fromList [kv | kv@(k, _) <- HM.toList keyToId, k `V.elem` pkeys]


getMetricAttributeValue :: Text -> V.Vector PM.ResourceMetrics -> Maybe Text
getMetricAttributeValue !attribute !rms = V.mapMaybe (\rm -> getAttr attribute (rm ^. PMF.resource . PRF.attributes)) rms V.!? 0


getMetricApiKey :: V.Vector PM.ResourceMetrics -> Maybe Text
getMetricApiKey !rms = V.mapMaybe (\rm -> getApiKeyAttr (rm ^. PMF.resource . PRF.attributes)) rms V.!? 0


-- | Best-effort session stamping; falls back to unstamped spans on failure (backfill timer catches them).
stampOrPassthrough :: (IOE :> es, Log :> es, Time.Time :> es) => AuthContext -> V.Vector Telemetry.OtelLogsAndSpans -> Eff es (V.Vector Telemetry.OtelLogsAndSpans)
stampOrPassthrough appCtx v =
  try (QueryCache.lookupAndStamp appCtx.traceSessionCache v) >>= \case
    Right stamped -> pure stamped
    Left (e :: SomeException) -> do
      Log.logAttention "trace-session-cache:stamp-failed" (AE.object ["error" AE..= show @Text e, "span_count" AE..= V.length v])
      pure v


-- | Shared tail of every logs/traces ingest path (queue and direct OTLP): session-stamp, mint
-- ids, normalize routes, offer to Live Tail, then write. The batch succeeds or fails as a unit.
ingestOtelRecords
  :: (Hasql.Hasql :> es, IOE :> es, Labeled "timefusion" Hasql.Hasql :> es, Log :> es, Sleep :> es, Time.Time :> es)
  => AuthContext
  -> HM.HashMap Projects.ProjectId Projects.ProjectCache
  -> V.Vector Telemetry.OtelLogsAndSpans
  -> Eff es (Either Telemetry.WriteFailure ())
ingestOtelRecords appCtx caches records = do
  stamped <- stampOrPassthrough appCtx records
  -- Mint before route normalization: records without a span ID hash their raw attributes,
  -- so retry IDs stay independent of the current endpoint-template cache.
  -- Sample before hashing: hashes for rows sampling drops are wasted work.
  -- Placed after minting: a refreshed GeoIP database must not change a replayed record's id.
  minted <- placeRecords appCtx.geoDb . stampHashesAtIngest caches <$> sampleSpans caches (Telemetry.mintOtelLogIds stamped)
  -- Live Tail, before the durable write: the whole point is that a browser sees the log
  -- sooner than a query could return it. Runs after minting so the streamed row carries the
  -- same id the stored row will, and so "open the full record" resolves once the write lands.
  -- Bounded and total by construction — see 'LiveTail.publishMatches'. Every ingest path
  -- (Kafka, Pub/Sub, direct OTLP gRPC/HTTP) goes through here: when the direct path lacked
  -- this hook, Live Tail was silently dead in queue-less deployments.
  fanOutToLiveTail appCtx $ Telemetry.redactOtelSpan <$> minted
  Telemetry.insertAndHandOff appCtx.timefusionWrite appCtx.extractionWorker caches minted


-- | Hand each project's records to its active Live Tail subscriptions.
--
-- Grouped by project because 'LiveTail.publishMatches' looks subscriptions up per project, and
-- a batch routinely carries several tenants. There is no transport check: every deployment has
-- a working one, and a project nobody is tailing already costs a single lookup.
fanOutToLiveTail :: (IOE :> es, Log :> es) => AuthContext -> V.Vector Telemetry.OtelLogsAndSpans -> Eff es ()
fanOutToLiveTail appCtx recs = do
  stats <- fold <$> traverse publishOne (HM.toList byProject)
  -- Metrics before logs: these are rates, and the log lines below fire only on the failure
  -- paths. Attributed by transport only — see the cardinality note in "Pkg.Metrics".
  let transport = [("transport", OA.toAttribute (case appCtx.liveTail.transport of LiveTail.KafkaTopic _ -> "kafka" :: Text; LiveTail.PostgresRelay -> "relay"))]
  for_ @[] [(Metrics.liveTailEvaluated, stats.evaluated), (Metrics.liveTailMatched, stats.matched), (Metrics.liveTailFilterErrors, stats.failed), (Metrics.liveTailPublishFailed, stats.publishFailed), (Metrics.liveTailOversized, stats.oversized), (Metrics.liveTailSkipped, stats.skipped)] \(counter, Sum n) ->
    Metrics.count counter n transport
  -- Aggregate, not per row: these fail for every row in a batch, so per-row logging would be a
  -- flood proportional to ingest volume rather than a diagnostic.
  when (getSum stats.failed > 0)
    $ Log.logAttention
      "live_tail: filters could not be evaluated; rows treated as non-matching"
      (AE.object ["failed" AE..= getSum stats.failed, "evaluated" AE..= getSum stats.evaluated])
  -- A matched row the transport refused is a row a human is waiting for and will never see.
  when (getSum stats.publishFailed > 0)
    $ Log.logAttention
      "live_tail: matched rows could not be published; those tails are missing logs"
      (AE.object ["publish_failed" AE..= getSum stats.publishFailed, "matched" AE..= getSum stats.matched])
  -- Both of these are rows dropped on purpose, which is exactly why they have to be said out
  -- loud: to the user they are indistinguishable from a filter that matched nothing.
  when (getSum stats.oversized > 0)
    $ Log.logAttention
      "live_tail: matched rows exceeded the envelope size cap and were dropped"
      (AE.object ["oversized" AE..= getSum stats.oversized, "cap_bytes" AE..= LiveTail.maxEnvelopeBytes])
  when (getSum stats.skipped > 0)
    $ Log.logAttention
      "live_tail: batch hit the evaluation budget; trailing records were not matched"
      (AE.object ["skipped" AE..= getSum stats.skipped, "budget" AE..= LiveTail.maxEvalsPerBatch])
  where
    byProject = HM.fromListWith (<>) [(pid, V.singleton r) | r <- V.toList recs, Just pid <- [Projects.projectIdFromText r.project_id]]
    publishOne (pid, rs) = LiveTail.publishMatches appCtx.liveTail pid rs


-- | Fail a gRPC handler with a status code and message.
throwGrpc :: MonadIO m => GrpcError -> Text -> m a
throwGrpc err message =
  liftIO $ throwIO GrpcException{grpcError = err, grpcErrorMessage = Just message, grpcErrorMetadata = [], grpcErrorDetails = Nothing}


-- | Boundary adapter: convert a 'WriteFailure' to a gRPC INTERNAL error.
-- Used at the gRPC handler edge where clients expect status codes via throw,
-- not Either. Internal pipeline code stays Either-based.
throwOnWriteFailure :: IOE :> es => Either Telemetry.WriteFailure () -> Eff es ()
throwOnWriteFailure = either (throwGrpc GrpcInternal . ("OTLP write failed: " <>) . Telemetry.writeFailureSummary) pure


-- | Process a list of OTLP-encoded messages. On success, returns
-- @(writeAckIds, poisonMsgs)@: writeAckIds are the messages that landed in
-- both stores; poisonMsgs are decode failures whose raw bytes must be DLQ'd
-- by Pkg.Queue before committing offsets. On dual-write failure, returns
-- 'Left WriteFailure'. Never throws on write/decode failure.
processList :: (Concurrent :> es, DB es, Eff.Reader AuthContext :> es, IOE :> es, Labeled "timefusion" Hasql.Hasql :> es, Log :> es, Sleep :> es, Time.Time :> es, Tracing :> es) => [(Text, ByteString)] -> HM.HashMap Text Text -> Eff es (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))
processList [] _ = pure (Right ([], []))
processList msgs !attrs =
  withSpan_ "otlp.process_list" (batchSpanAttrs (length msgs) attrs)
    $ checkpoint "processList" do
      startTime <- Time.currentTime
      result <- process startTime
      endTime <- Time.currentTime

      let duration = diffUTCTime endTime startTime
      Log.logTrace
        "processList: batch processing completed"
        ( AE.object
            [ "ce-type" AE..= HM.lookup "ce-type" attrs
            , "event_count" AE..= length msgs
            , "duration_seconds" AE..= realToFrac @_ @Double duration
            , "duration_ms" AE..= (round (duration * 1000) :: Int)
            , "outcome" AE..= either Telemetry.writeFailureSummary (const "ok") result
            ]
        )
      pure result
  where
    process fallbackTime = do
      appCtx <- ask @AuthContext
      let keyless = keylessSet appCtx
          concatRecs perMsg = V.concat [recs | (_, _, recs) <- perMsg]
          spansInsert label caches perMsg = checkpoint (fromString $ "processList:" <> label <> ":bulkInsert") $ ingestOtelRecords appCtx caches (concatRecs perMsg)
      case HM.lookup "ce-type" attrs of
        Just "org.opentelemetry.otlp.logs.v1" ->
          processBatchPipeline @LS.ExportLogsServiceRequest
            "logs"
            msgs
            appCtx
            fallbackTime
            (\req -> getLogApiKey (V.fromList $ req ^. PLF.resourceLogs))
            (\req -> V.toList $ V.catMaybes $ Projects.projectIdFromText <$> getLogAttributeValue "at-project-id" (V.fromList $ req ^. PLF.resourceLogs))
            (const Nothing)
            ( \ft caches keyToId req ->
                let !rls = V.fromList $ req ^. PLF.resourceLogs
                    !pids = pidsForKeys keyToId (getLogApiKey rls)
                 in V.concatMap (V.fromList . convertResourceLogsToOtelLogs ft caches (ProjectRouting Nothing pids keyless)) rls
            )
            (spansInsert "logs")
        Just "org.opentelemetry.otlp.traces.v1" ->
          processBatchPipeline @TS.ExportTraceServiceRequest
            "traces"
            msgs
            appCtx
            fallbackTime
            (\req -> getSpanApiKey (V.fromList $ req ^. PTF.resourceSpans))
            (\req -> V.toList $ V.catMaybes $ Projects.projectIdFromText <$> getSpanAttributeValue "at-project-id" (V.fromList $ req ^. PTF.resourceSpans))
            (const Nothing)
            ( \ft caches keyToId req ->
                let !rss = V.fromList $ req ^. PTF.resourceSpans
                 in V.fromList $ convertResourceSpansToOtelLogs ft caches (ProjectRouting Nothing (pidsForKeys keyToId (getSpanApiKey rss)) keyless) rss
            )
            (spansInsert "traces")
        Just "org.opentelemetry.otlp.metrics.v1" ->
          processBatchPipeline @MS.ExportMetricsServiceRequest
            "metrics"
            msgs
            appCtx
            fallbackTime
            (\req -> maybe V.empty V.singleton $ getMetricApiKey (V.fromList $ req ^. PMF.resourceMetrics))
            (\req -> maybeToList $ Projects.projectIdFromText =<< getMetricAttributeValue "at-project-id" (V.fromList $ req ^. PMF.resourceMetrics))
            (\req -> "OTLP metric count exceeds BIGINT maximum" <$ guard (metricRequestHasOverflow req))
            ( \ft caches keyToId req ->
                let !rms = V.fromList $ req ^. PMF.resourceMetrics
                    !pidM = getMetricApiKey rms >>= (`HM.lookup` keyToId)
                    !pid2M = parseKeylessId keyless (getMetricAttributeValue "at-project-id" rms)
                 in maybe V.empty (\pid -> V.fromList $ convertResourceMetricsToMetricRecords ft caches pid rms) (pidM <|> pid2M)
            )
            ( \caches perMsg ->
                checkpoint "processList:metrics:bulkInsert"
                  $ Telemetry.bulkInsertOtelMetrics appCtx.metricCatalogBuffer appCtx.timefusionWrite.pgTypes
                  . Telemetry.mintMetricIds
                  =<< sampleMetrics caches (concatRecs perMsg)
            )
        _ -> do
          Log.logAttention "processList: unsupported opentelemetry data type" (AE.object ["ce-type" AE..= HM.lookup "ce-type" attrs])
          -- Poison (→ DLQ) instead of Right ([], []): empty acks never
          -- commit/ack, which would stall the partition on these records
          -- forever (hot redelivery loop).
          pure (Right ([], [(ackId, raw, "unsupported ce-type") | (ackId, raw) <- msgs]))


processBatchPipeline
  :: forall req res es
   . (DB es, Eff.Reader AuthContext :> es, IOE :> es, Log :> es, OtlpExport req, Time.Time :> es)
  => Text
  -> [(Text, ByteString)]
  -> AuthContext
  -> UTCTime
  -> (req -> V.Vector Text) -- extract project keys
  -> (req -> [Projects.ProjectId]) -- extract project IDs
  -> (req -> Maybe Text) -- invalid payload reason
  -> (UTCTime -> HM.HashMap Projects.ProjectId Projects.ProjectCache -> HM.HashMap Text Projects.ProjectId -> req -> V.Vector res) -- per-message converter
  -> (HM.HashMap Projects.ProjectId Projects.ProjectCache -> [(Text, ByteString, V.Vector res)] -> Eff es (Either Telemetry.WriteFailure ())) -- DB insert; the batch lands or fails as a unit
  -> Eff es (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))
processBatchPipeline !label msgs appCtx fallbackTime extractKeys extractIds invalidReason convert dbInsert =
  checkpoint (cp "") do
    -- The collector feeding Kafka is the public, unauthenticated edge: as on the direct path, an
    -- @at-project-id@ names a project without a key only for 'Config.otlpKeylessProjectIds'.
    let !keyless = keylessSet appCtx
        !decodedMsgs = [(ackId, msg, decodeMessage msg :: Either String req) | (ackId, msg) <- msgs]
        !msgMeta = [(ackId, raw, req, extractKeys req, L.partition (`HS.member` keyless) (hashNub (extractIds req))) | (ackId, raw, Right req) <- decodedMsgs]
        !uniqueProjectKeys = V.fromList $ hashNub $ V.toList $ V.concat [keys | (_, _, _, keys, _) <- msgMeta]
        !atIds = concat [allowed | (_, _, _, _, (allowed, _)) <- msgMeta]

    (!keyToIdMap, !projectCachesMap) <-
      if V.null uniqueProjectKeys && null atIds
        then pure (HM.empty, HM.empty)
        -- A single transient blip (dropped conn / empty-SQLSTATE pgdog reset) on
        -- these read-side lookups used to dead-letter the whole batch before the
        -- TF write was even attempted (2026-06-21 DLQ flood). Retry transient
        -- errors; a non-transient/exhausted failure still throws → Pkg.Queue DLQs.
        else Hasql.retryTransientEff Telemetry.readBudgetMicros "getProjectCaches" do
          !projectIdsAndKeys <- checkpoint (cp ":getProjectIds") $ ProjectApiKeys.projectIdsByProjectApiKeys uniqueProjectKeys
          let !keyToId = HM.fromList $ V.toList projectIdsAndKeys
              !projectIds = hashNub $ atIds <> HM.elems keyToId
          !projectCaches <- checkpoint (cp ":getProjectCaches") $ fetchIngestCaches projectIds
          pure (keyToId, projectCaches)

    let refused =
          HM.fromListWith
            (+)
            [ (pid, 1 :: Int)
            | (_, _, _, keys, (_, unkeyed)) <- msgMeta
            , let keyed = mapMaybe (`HM.lookup` keyToIdMap) (V.toList keys)
            , pid <- unkeyed
            , pid `notElem` keyed
            ]
    forM_ (HM.toList refused) \(pid, n) -> do
      Log.logWarn "processList: at-project-id without an API key refused" (AE.object ["label" AE..= label, "project_id" AE..= pid, "messages" AE..= n])
      Metrics.count Metrics.unkeyedProjectRefused n [("otlp.signal", OA.toAttribute label)]
    let !decodePoison = [(ackId, raw, toText err) | (ackId, raw, Left err) <- decodedMsgs]
        -- invalidReason can be a full-request scan (metrics overflow) — evaluate once per message.
        -- An export with no items (the collector's sqlquery receiver sends a bare resource and scope)
        -- converts to zero rows and loses nothing, so it is acked, not dead-lettered as unresolved.
        !emptyAcks = [ackId | (ackId, _, req, _, _) <- msgMeta, items req == 0]
        !checked = [(ackId, raw, req, keys, allowed, invalidReason req) | (ackId, raw, req, keys, (allowed, _)) <- msgMeta, items req > 0]
        !invalidPoison = [(ackId, raw, err) | (ackId, raw, _, _, _, Just err) <- checked]
        !converted = [(ackId, raw, keys, allowed, convert fallbackTime projectCachesMap keyToIdMap req) | (ackId, raw, req, keys, allowed, Nothing) <- checked]
        -- 'all capped []' holds, so a payload naming nothing is accounted for either way.
        accounted recs pids = all (`HM.member` projectCachesMap) pids && (not (V.null recs) || all capped pids)
        capped p = any overFreeTierQuota (HM.lookup p projectCachesMap)
    -- Unresolved keys are re-read past 'projectKeyCache' (it caches misses): only a payload whose
    -- every identity is dead there gets the reason Pkg.Queue drops once the retry tiers run out.
    -- A failed read leaves it "unresolved project", so it still parks.
    dead <- case hashNub [k | (_, _, keys, _, _) <- converted, k <- V.toList keys, not (HM.member k keyToIdMap)] of
      [] -> pure HS.empty
      ks ->
        try @SomeException (ProjectApiKeys.deadApiKeys ks)
          >>= either (\e -> HS.empty <$ Log.logWarn "processList: dead api key lookup failed" (AE.object ["label" AE..= label, "error" AE..= show @Text e])) (pure . HS.fromList)
    -- DLQ, never ack, a payload naming an unresolved project, or one converting to zero rows
    -- unless every project it names is capped (2026-07-27: an ack lost ~200k rows). A mixed
    -- payload goes whole, resolved rows included, so the unresolved part survives. A dead key is
    -- not unresolved beside a live identity: the public collector batches every sender into one
    -- record, and the converter already skips the dead resources.
    let stuck (_, _, keys, allowed, recs) =
          maybe True (\pids -> let ps = pids <> allowed in (null ps && not (V.null keys)) || not (accounted recs ps))
            $ traverse (`HM.lookup` keyToIdMap) (filter (not . (`HS.member` dead)) (V.toList keys))
        (!unresolved, !written) = L.partition stuck converted
        !deadSkipped = [(a, n) | (a, _, keys, _, _) <- written, let n = V.length (V.filter (`HS.member` dead) keys), n > 0]
    unless (null deadSkipped)
      $ Log.logAttention
        "processList: resources under a dead api key dropped from records written for their live co-tenants"
        (AE.object ["label" AE..= label, "dropped_resources" AE..= sum (map snd deadSkipped), "ack_ids" AE..= map fst deadSkipped])
    let !dropPoison =
          [ (ackId, raw, reason)
          | (ackId, raw, keys, allowed, _) <- unresolved
          , let reason
                  | null allowed && not (V.null keys) && all (`HS.member` dead) keys = Telemetry.deadIdentityReasonFor (V.toList keys)
                  | otherwise = "unresolved project: payload carried telemetry but did not resolve or convert"
          ]
        !dropAckIds = HS.fromList [ackId | (ackId, _, _) <- dropPoison]
        !writeReady = [(ackId, raw, recs) | (ackId, raw, _, _, recs) <- converted, not (HS.member ackId dropAckIds)]
        !writeAckIds = emptyAcks <> [ackId | (ackId, _, _) <- writeReady]
        !allEmpty = all (\(_, _, recs) -> V.null recs) writeReady
        poison = decodePoison <> invalidPoison <> dropPoison

    forM_ (decodePoison <> invalidPoison) \(_, raw, err) -> recordProtoError label (toString err) raw
    -- A dead key is a sender's problem, not ours: it is counted where Pkg.Queue drops it, and at
    -- attention it raised one issue per retry pass (~2/s from one stale sender on 2026-12-10).
    let (deadPoison, unresolvedPoison) = L.partition (\(_, _, r) -> Telemetry.deadIdentityReason `T.isPrefixOf` r) dropPoison
        dlqLog ps = AE.object ["label" AE..= label, "dropped_messages" AE..= length ps, "ack_ids" AE..= [a | (a, _, _) <- ps], "reasons" AE..= ordNub [r | (_, _, r) <- ps]]
    unless (null unresolvedPoison) $ Log.logAttention "processList: unresolved or zero-row payload — routing to DLQ instead of acking" (dlqLog unresolvedPoison)
    unless (null deadPoison) $ Log.logInfo "processList: dead api key payload routed to the DLQ" (dlqLog deadPoison)

    if allEmpty
      then pure (Right (writeAckIds, poison))
      else do
        -- dbInsert duration is emitted as a separate trace line so dashboards
        -- alerting on per-batch DB latency keep their metric.
        (result, dbDur) <- Log.timeAction (dbInsert projectCachesMap writeReady)
        Log.logTrace "processBatchPipeline: dbInsert complete"
          $ AE.object ["label" AE..= label, "db_insert_ms" AE..= (round (dbDur * 1000) :: Int)]
        case result of
          -- The chunk shares one insert across tenants: a row the store refuses would send every
          -- co-tenant's message to the DLQ with it, so each message is written alone instead.
          Left wf | length writeReady > 1 && Hasql.isStatementRefusal wf -> do
            Log.logAttention "processList: store refused the batch; writing its messages one at a time" (AE.object ["label" AE..= label, "messages" AE..= length writeReady, "error" AE..= show @Text wf])
            alone <- forM writeReady \msg@(ackId, raw, _) -> (ackId,raw,) <$> dbInsert projectCachesMap [msg]
            pure $ Right (emptyAcks <> [a | (a, _, Right ()) <- alone], poison <> [(a, raw, Telemetry.writeFailureSummary e) | (a, raw, Left e) <- alone])
          _ -> pure $ result $> (writeAckIds, poison)
  where
    cp suffix = fromString $ toString $ "processList:" <> label <> suffix


-- Helper functions

-- | Parse a database connection string to extract server address and port
--
-- >>> import qualified Data.Aeson as AE
-- >>> import "monoscope" Opentelemetry.OtlpServer qualified as OS
--
-- >>> OS.parseConnectionString "Server=localhost:5432"
-- [("server.address",String "localhost"),("server.port",String "5432")]
--
-- >>> OS.parseConnectionString "Server=localhost,1433"
-- [("server.address",String "localhost"),("server.port",String "1433")]
--
-- >>> OS.parseConnectionString "Server=localhost,1433;Database=mydb;User Id=myuser;Password=mypass;"
-- [("server.address",String "localhost"),("server.port",String "1433")]
--
-- >>> OS.parseConnectionString "Server=(localdb)\\v11.0;Integrated Security=true;"
-- [("server.address",String "(localdb)\\v11.0")]
--
-- >>> OS.parseConnectionString "Server=db.example.com"
-- [("server.address",String "db.example.com")]
--
-- >>> OS.parseConnectionString "Host=localhost"
-- [("server.address",String "localhost")]
--
-- >>> OS.parseConnectionString ""
-- []
parseConnectionString :: Text -> [(Text, AE.Value)]
parseConnectionString connStr =
  case T.breakOn "=" connStr of
    (prefix, serverPart)
      | not (T.null serverPart) && T.toLower prefix `elem` ["server", "host"] ->
          let serverVal = T.drop 1 serverPart
              -- Remove any trailing semicolons
              cleanVal = T.takeWhile (/= ';') serverVal
              -- Handle both colon and comma separators
              (host, portPart) = second (T.drop 1) $ (if T.any (== ':') cleanVal then T.breakOn ":" else T.breakOn ",") cleanVal
           in if T.null host
                then []
                else
                  ("server.address", AE.String host)
                    : [("server.port", AE.String portNum) | let portNum = T.takeWhile isDigit portPart, not (T.null portNum)]
    _ -> []


-- | Migrate Elasticsearch path parts to db.operation.parameter
--
-- >>> import qualified Data.Aeson as AE
-- >>> import "monoscope" Opentelemetry.OtlpServer qualified as OS
-- >>> OS.migrateElasticsearchPathParts [("db.elasticsearch.path_parts.index", AE.String "users"), ("db.elasticsearch.path_parts.id", AE.String "123")]
-- [("db.operation.parameter.index",String "users"),("db.operation.parameter.id",String "123")]
--
-- >>> OS.migrateElasticsearchPathParts [("other.field", AE.String "value"), ("db.elasticsearch.path_parts.doc_type", AE.String "customer")]
-- [("db.operation.parameter.doc_type",String "customer")]
--
-- >>> OS.migrateElasticsearchPathParts []
-- []
--
-- >>> OS.migrateElasticsearchPathParts [("db.system", AE.String "elasticsearch")]
-- []
migrateElasticsearchPathParts :: [(Text, AE.Value)] -> [(Text, AE.Value)]
migrateElasticsearchPathParts keyVals =
  [ ("db.operation.parameter." <> T.drop (T.length "db.elasticsearch.path_parts.") k, v)
  | (k, v) <- keyVals
  , "db.elasticsearch.path_parts." `T.isPrefixOf` k
  ]


-- | Migrate HTTP semantic convention fields to their new paths/formats
-- This function handles migration of deprecated OpenTelemetry semantic convention fields
-- to their new standardized names according to the latest OTEL spec.
--
-- >>> import qualified Data.Aeson as AE
-- >>> import "monoscope" Opentelemetry.OtlpServer qualified as OS
--
-- == HTTP field migrations
-- >>> OS.migrateHttpSemanticConventions [("http.method", AE.String "GET")]
-- [("http.request.method",String "GET")]
--
-- >>> OS.migrateHttpSemanticConventions [("http.status_code", AE.Number 200)]
-- [("http.response.status_code",Number 200.0)]
--
-- >>> OS.migrateHttpSemanticConventions [("http.url", AE.String "https://example.com"), ("http.client_ip", AE.String "192.168.1.1")]
-- [("url.full",String "https://example.com"),("client.address",String "192.168.1.1"),("url.path",String "/")]
--
-- == Database field migrations
-- >>> OS.migrateHttpSemanticConventions [("db.system", AE.String "postgresql"), ("db.name", AE.String "users")]
-- [("db.system.name",String "postgresql"),("db.namespace",String "users")]
--
-- >>> OS.migrateHttpSemanticConventions [("db.statement", AE.String "SELECT * FROM users")]
-- [("db.query.text",String "SELECT * FROM users")]
--
-- >>> OS.migrateHttpSemanticConventions [("db.cassandra.table", AE.String "products"), ("db.cassandra.consistency_level", AE.String "quorum")]
-- [("db.collection.name",String "products"),("cassandra.consistency.level",String "quorum")]
--
-- == Special migrations
-- >>> OS.migrateHttpSemanticConventions [("db.connection_string", AE.String "Server=db.example.com:5432")]
-- [("server.address",String "db.example.com"),("server.port",String "5432")]
--
-- >>> OS.migrateHttpSemanticConventions [("db.elasticsearch.path_parts.index", AE.String "logs-2024"), ("db.elasticsearch.path_parts.id", AE.String "abc123")]
-- [("db.operation.parameter.index",String "logs-2024"),("db.operation.parameter.id",String "abc123")]
--
-- >>> OS.migrateHttpSemanticConventions [("db.redis.database_index", AE.Number 3)]
-- [("db.namespace",String "3")]
--
-- == Deprecated fields removal
-- >>> OS.migrateHttpSemanticConventions [("db.user", AE.String "admin"), ("db.jdbc.driver_classname", AE.String "org.postgresql.Driver")]
-- []
--
-- == HTTP target migration
-- >>> OS.migrateHttpSemanticConventions [("http.target", AE.String "/api/users?page=1&limit=10")]
-- [("url.path",String "/api/users"),("url.query",String "page=1&limit=10")]
--
-- >>> OS.migrateHttpSemanticConventions [("http.target", AE.String "/api/users"), ("url.path", AE.String "/api/users")]
-- [("url.path",String "/api/users")]
-- >>> OS.migrateHttpSemanticConventions [("url.full", AE.String "https://api.example.com/orders/42?expand=true")]
-- [("url.full",String "https://api.example.com/orders/42?expand=true"),("url.path",String "/orders/42")]
--
-- A browser pageview names its page in @page.url@ only; a fetch's own @url.full@ outranks it:
-- >>> OS.migrateHttpSemanticConventions [("page.url", AE.String "https://app.test/pricing?ref=x")]
-- [("page.url",String "https://app.test/pricing?ref=x"),("url.path",String "/pricing"),("http.route",String "/pricing")]
-- >>> OS.migrateHttpSemanticConventions [("page.url", AE.String "https://shop.test/product/9SIQT8TOJO")]
-- [("page.url",String "https://shop.test/product/9SIQT8TOJO"),("url.path",String "/product/9SIQT8TOJO"),("http.route",String "/product/{param}")]
-- >>> OS.migrateHttpSemanticConventions [("page.url", AE.String "https://app.test/p/00000000-0000-0000-0000-000000000000/dashboards/b6fa4c4b-0e9e-4fe8-8641-ae0cc5f6eeba/tab/overview")]
-- [("page.url",String "https://app.test/p/00000000-0000-0000-0000-000000000000/dashboards/b6fa4c4b-0e9e-4fe8-8641-ae0cc5f6eeba/tab/overview"),("url.path",String "/p/00000000-0000-0000-0000-000000000000/dashboards/b6fa4c4b-0e9e-4fe8-8641-ae0cc5f6eeba/tab/overview"),("http.route",String "/p/{uuid}/dashboards/{uuid_1}/tab/overview")]
-- >>> OS.migrateHttpSemanticConventions [("page.url", AE.String "https://app.test/pricing"), ("url.full", AE.String "https://api.test/v1/cart")]
-- [("page.url",String "https://app.test/pricing"),("url.full",String "https://api.test/v1/cart"),("url.path",String "/v1/cart")]
--
-- == HTTP method _OTHER migration
-- >>> OS.migrateHttpSemanticConventions [("http.method", AE.String "_OTHER"), ("http.request.method_original", AE.String "PROPFIND")]
-- [("http.request.method",String "PROPFIND")]
--
-- == Browser error.* → OTel exception.* normalization
-- Browser SDKs commonly use @error.{name,type,message,stack}@ rather than the
-- OTel @exception.*@ semconv. We copy into @exception.*@ at ingest time so the
-- extraction and Issues pipelines only have to understand one namespace.
-- error.name (JS class, e.g. "TypeError") is preferred over error.type
-- (category, e.g. "uncaught_exception") for exception.type.
-- >>> OS.migrateHttpSemanticConventions [("error.name", AE.String "TypeError"), ("error.message", AE.String "x is null"), ("error.stack", AE.String "at f()")]
-- [("error.name",String "TypeError"),("error.message",String "x is null"),("error.stack",String "at f()"),("exception.type",String "TypeError"),("exception.message",String "x is null"),("exception.stacktrace",String "at f()")]
--
-- Existing @exception.*@ fields win when both are present:
-- >>> OS.migrateHttpSemanticConventions [("error.name", AE.String "TypeError"), ("exception.type", AE.String "DomainError")]
-- [("error.name",String "TypeError"),("exception.type",String "DomainError")]
--
-- Legacy host attributes are copied onto @server.address@ (semconv 1.21) so host
-- resolution reads a flat column instead of the attributes blob. Originals are kept:
-- >>> OS.migrateHttpSemanticConventions [("net.host.name", AE.String "api.test.com")]
-- [("net.host.name",String "api.test.com"),("server.address",String "api.test.com")]
--
-- @net.host.name@ outranks @http.host@ when both are present:
-- >>> OS.migrateHttpSemanticConventions [("net.host.name", AE.String "api.test.com"), ("http.host", AE.String "proxy.test.com")]
-- [("net.host.name",String "api.test.com"),("http.host",String "proxy.test.com"),("server.address",String "api.test.com")]
--
-- An existing @server.address@ is never overwritten, and @net.peer.name@ already maps
-- onto it — so neither case emits a duplicate:
-- >>> OS.migrateHttpSemanticConventions [("http.host", AE.String "proxy.test.com"), ("server.address", AE.String "real.test.com")]
-- [("http.host",String "proxy.test.com"),("server.address",String "real.test.com")]
-- >>> OS.migrateHttpSemanticConventions [("net.host.name", AE.String "api.test.com"), ("net.peer.name", AE.String "peer.test.com")]
-- [("net.host.name",String "api.test.com"),("server.address",String "peer.test.com")]
--
-- A person is @user.id@; a producer that only sets @user.email@ is identified by it:
-- >>> OS.migrateHttpSemanticConventions [("user.email", AE.String "ada@acme.test")]
-- [("user.email",String "ada@acme.test"),("user.id",String "ada@acme.test")]
-- >>> OS.migrateHttpSemanticConventions [("user.email", AE.String "ada@acme.test"), ("user.id", AE.String "u1")]
-- [("user.email",String "ada@acme.test"),("user.id",String "u1")]
fieldMappingsMap :: HM.HashMap Text Text
fieldMappingsMap =
  HM.fromList
    [ ("http.method", "http.request.method")
    , ("http.status_code", "http.response.status_code")
    , ("http.request_content_length", "http.request.body.size")
    , ("http.response_content_length", "http.response.body.size")
    , ("net.protocol.name", "network.protocol.name")
    , ("net.protocol.version", "network.protocol.version")
    , ("net.sock.peer.addr", "network.peer.address")
    , ("net.sock.peer.port", "network.peer.port")
    , ("http.url", "url.full")
    , ("http.resend_count", "http.request.resend_count")
    , ("net.peer.name", "server.address")
    , ("net.peer.port", "server.port")
    , ("http.scheme", "url.scheme")
    , ("http.client_ip", "client.address")
    , ("db.cassandra.consistency_level", "cassandra.consistency.level")
    , ("db.cassandra.coordinator.dc", "cassandra.coordinator.dc")
    , ("db.cassandra.coordinator.id", "cassandra.coordinator.id")
    , ("db.cassandra.idempotence", "cassandra.query.idempotent")
    , ("db.cassandra.page_size", "cassandra.page.size")
    , ("db.cassandra.speculative_execution_count", "cassandra.speculative_execution.count")
    , ("db.cassandra.table", "db.collection.name")
    , ("db.cosmosdb.client_id", "azure.client.id")
    , ("db.cosmosdb.connection_mode", "azure.cosmosdb.connection.mode")
    , ("db.cosmosdb.consistency_level", "azure.cosmosdb.consistency.level")
    , ("db.cosmosdb.container", "db.collection.name")
    , ("db.cosmosdb.regions_contacted", "azure.cosmosdb.operation.contacted_regions")
    , ("db.cosmosdb.request_charge", "azure.cosmosdb.operation.request_charge")
    , ("db.cosmosdb.request_content_length", "azure.cosmosdb.request.body.size")
    , ("db.cosmosdb.status_code", "db.response.status_code")
    , ("db.cosmosdb.sub_status_code", "azure.cosmosdb.response.sub_status_code")
    , ("db.elasticsearch.cluster.name", "db.namespace")
    , ("db.elasticsearch.node.name", "elasticsearch.node.name")
    , ("db.mongodb.collection", "db.collection.name")
    , ("db.name", "db.namespace")
    , ("db.operation", "db.operation.name")
    , ("db.redis.database_index", "db.namespace")
    , ("db.sql.table", "db.collection.name")
    , ("db.statement", "db.query.text")
    , ("db.system", "db.system.name")
    ]


migrateHttpSemanticConventions :: [(Text, AE.Value)] -> [(Text, AE.Value)]
migrateHttpSemanticConventions !keyVals =
  let
    -- Pre-build lookups for efficiency
    kvMap = HM.fromList keyVals
    hasUrlPath = HM.member "url.path" kvMap
    httpMethodM = HM.lookup "http.method" kvMap
    httpTargetM = HM.lookup "http.target" kvMap
    methodOriginalM = HM.lookup "http.request.method_original" kvMap

    -- Deprecated with no replacement, plus the fields the special migrations below rewrite
    -- (connection string, http.target, redis index, elasticsearch path parts, _OTHER method).
    dropped :: [Text]
    dropped =
      ["db.user", "db.instance.id", "db.jdbc.driver_classname", "db.mssql.instance_name", "db.cosmosdb.operation_type", "db.connection_string", "http.target", "db.redis.database_index"]
        <> bool [] ["http.method", "http.request.method_original"] (httpMethodM == Just (AE.String "_OTHER") && isJust methodOriginalM)
    mgVals = [(HM.lookupDefault k k fieldMappingsMap, v) | (k, v) <- keyVals, k `notElem` dropped, not ("db.elasticsearch.path_parts." `T.isPrefixOf` k)]

    -- Handle special migrations

    -- Handle db.connection_string -> server.address, server.port
    migrateConnectionString = case HM.lookup "db.connection_string" kvMap of
      Just (AE.String connStr) -> parseConnectionString connStr
      _ -> []

    -- Handle db.redis.database_index special case (convert to string for db.namespace)
    migrateRedisIndex = case HM.lookup "db.redis.database_index" kvMap of
      Just (AE.Number n) -> [("db.namespace", AE.String (show (round n :: Int)))]
      _ -> []

    -- Handle the special case of http.target -> url.path and url.query
    migrateHttpTarget = case httpTargetM of
      Just (AE.String target)
        | not hasUrlPath ->
            let (path, query) = T.breakOn "?" target
             in ("url.path", AE.String path) : [("url.query", AE.String (T.drop 1 query)) | not (T.null query)]
      _ -> []

    migrateUrlFullPath
      | hasUrlPath || isJust httpTargetM = []
      | Just (AE.String full) <- HM.lookup "url.full" kvMap <|> HM.lookup "http.url" kvMap, "://" `T.isInfixOf` full = [("url.path", AE.String $ urlPathFromRawUrl full)]
      -- A page view's route is its path with id segments collapsed, so flows and funnels group pages, not ids.
      | Just (AE.String page) <- HM.lookup "page.url" kvMap
      , "://" `T.isInfixOf` page =
          let path = urlPathFromRawUrl page
              (route, _, _) = ensureUrlParams path
           in ("url.path", AE.String path) : [("http.route", AE.String route) | not (HM.member "http.route" kvMap)]
      | otherwise = []

    -- Migrate method "_OTHER" case
    migrateMethodOther = case (httpMethodM, methodOriginalM) of
      (Just (AE.String "_OTHER"), Just originalMethod)
        | not (HM.member "http.request.method" kvMap) ->
            [("http.request.method", originalMethod)]
      _ -> []

    -- Copy a legacy attribute onto its canonical semconv key, additively: the original
    -- stays queryable and an existing canonical value is never overwritten.
    pick k = HM.lookup k kvMap
    emit target src = [(target, v) | not (HM.member target kvMap), Just v <- [src], v /= AE.String ""]

    -- Browser SDKs use attributes.error.*; copy into OTel attributes.exception.*
    -- so the Issues pipeline has a single canonical namespace. Keeps the
    -- originals so bespoke queries / detail views that know about error.* still work.
    migrateBrowserError =
      emit "exception.type" (pick "error.name" <|> pick "error.type")
        ++ emit "exception.message" (pick "error.message")
        ++ emit "exception.stacktrace" (pick "error.stacktrace" <|> pick "error.stack")

    -- semconv 1.21 deprecated net.host.name/http.host in favour of server.address, which
    -- means the same thing in both directions: the local server on a server span, the
    -- remote one on a client span. Without this, host lives only in the attributes blob
    -- and every query needing it pays to read that blob instead of the
    -- attributes___server___address column.
    migrateServerAddress
      -- Already renamed onto server.address by fieldMappingsMap, so it counts as present.
      | HM.member "net.peer.name" kvMap = []
      | otherwise = emit "server.address" (pick "net.host.name" <|> pick "http.host")

    -- Derive client.address from common proxy/CDN request headers when the
    -- producer didn't already set it. Real client IPs land at the edge in
    -- vendor-specific headers; without this, all spans behind a proxy show
    -- the proxy's address (or nothing) in attributes___client___address.
    migrateClientAddress = deriveClientAddress kvMap
   in
    mgVals ++ migrateHttpTarget ++ migrateUrlFullPath ++ migrateMethodOther ++ migrateConnectionString ++ migrateElasticsearchPathParts keyVals ++ migrateRedisIndex ++ migrateBrowserError ++ migrateServerAddress ++ migrateClientAddress ++ emit "user.id" (pick "user.email")


-- | Derive @client.address@ from common proxy/CDN headers when not explicitly set.
-- Header values may be a String or an Array of Strings (OTel semconv uses arrays).
-- For @x-forwarded-for@, takes the leftmost (originating client) IP.
-- For @forwarded@ (RFC 7239), parses the first @for=@ parameter.
--
-- >>> import qualified Data.Aeson as AE
-- >>> import qualified Data.HashMap.Strict as HM
-- >>> import "monoscope" Opentelemetry.OtlpServer qualified as OS
-- >>> OS.deriveClientAddress (HM.fromList [("http.request.header.cf-connecting-ip", AE.String "102.218.59.65")])
-- [("client.address",String "102.218.59.65")]
--
-- Array form (OTel semconv):
-- >>> import qualified Data.Vector as V
-- >>> OS.deriveClientAddress (HM.fromList [("http.request.header.cf-connecting-ip", AE.Array (V.fromList [AE.String "102.218.59.65"]))])
-- [("client.address",String "102.218.59.65")]
--
-- x-forwarded-for: leftmost IP wins:
-- >>> OS.deriveClientAddress (HM.fromList [("http.request.header.x-forwarded-for", AE.String "203.0.113.1, 70.41.3.18, 150.172.238.178")])
-- [("client.address",String "203.0.113.1")]
--
-- RFC 7239 forwarded header:
-- >>> OS.deriveClientAddress (HM.fromList [("http.request.header.forwarded", AE.String "for=192.0.2.60;proto=http;by=203.0.113.43")])
-- [("client.address",String "192.0.2.60")]
--
-- Forwarded with quoted IPv6:
-- >>> OS.deriveClientAddress (HM.fromList [("http.request.header.forwarded", AE.String "for=\"[2001:db8::1]:4711\"")])
-- [("client.address",String "2001:db8::1")]
--
-- Priority: cf-connecting-ip > true-client-ip > x-real-ip > x-forwarded-for:
-- >>> OS.deriveClientAddress (HM.fromList [("http.request.header.x-forwarded-for", AE.String "9.9.9.9"), ("http.request.header.cf-connecting-ip", AE.String "1.1.1.1")])
-- [("client.address",String "1.1.1.1")]
--
-- Existing client.address is never overwritten:
-- >>> OS.deriveClientAddress (HM.fromList [("client.address", AE.String "5.5.5.5"), ("http.request.header.cf-connecting-ip", AE.String "1.1.1.1")])
-- []
--
-- No header present:
-- >>> OS.deriveClientAddress (HM.fromList [("http.request.method", AE.String "GET")])
-- []
--
-- RFC 7239 obfuscated identifiers and "unknown" sentinels are skipped; lower-priority
-- headers are tried next:
-- >>> OS.deriveClientAddress (HM.fromList [("http.request.header.cf-connecting-ip", AE.String "unknown"), ("http.request.header.x-real-ip", AE.String "8.8.8.8")])
-- [("client.address",String "8.8.8.8")]
--
-- >>> OS.deriveClientAddress (HM.fromList [("http.request.header.forwarded", AE.String "for=_hidden")])
-- []
deriveClientAddress :: HM.HashMap Text AE.Value -> [(Text, AE.Value)]
deriveClientAddress kvMap
  | HM.member "client.address" kvMap = []
  | otherwise = maybeToList $ (\ip -> ("client.address", AE.String ip)) <$> asum (map tryHeader clientIpHeaders)
  where
    -- Priority order: vendor-specific (single, trustworthy) before XFF (chainable, spoofable).
    clientIpHeaders :: [(Text, Text -> Text)]
    clientIpHeaders =
      map (,T.strip) ["cf-connecting-ip", "true-client-ip", "fastly-client-ip", "x-real-ip", "x-client-ip", "x-cluster-client-ip"]
        <> [("x-forwarded-for", T.strip . fst . T.breakOn ","), ("forwarded", parseForwardedFor)]
    tryHeader (key, parse) = do
      raw <- headerString =<< HM.lookup ("http.request.header." <> key) kvMap
      let ip = parse raw
      -- Reject RFC 7239 §6.3 obfuscated identifiers ("_hidden") and the legacy
      -- nginx "unknown" sentinel — both are explicitly not IPs.
      guard (not (T.null ip) && not ("_" `T.isPrefixOf` ip) && T.toLower ip /= "unknown")
      pure ip
    headerString = \case
      AE.String t -> Just t
      AE.Array xs | Just (AE.String t) <- xs V.!? 0 -> Just t
      _ -> Nothing
    -- RFC 7239: pick first 'for=' token; strip optional quotes, brackets, port.
    parseForwardedFor s =
      case [ T.drop 4 trimmed
           | part <- T.splitOn ";" (fst (T.breakOn "," s))
           , let trimmed = T.strip part
           , "for=" `T.isPrefixOf` T.toLower trimmed
           ] of
        (v : _) ->
          let unquoted = T.dropAround (== '"') (T.strip v)
              -- "[ipv6]:port" → "ipv6"; "ipv4:port" → "ipv4"; bare host → unchanged.
              stripped
                | "[" `T.isPrefixOf` unquoted = T.takeWhile (/= ']') (T.drop 1 unquoted)
                | T.count ":" unquoted == 1 = fst (T.breakOn ":" unquoted)
                | otherwise = unquoted
           in T.strip stripped
        [] -> ""


-- | Place each record by its client's address (OTel @geo.*@) unless its SDK already did. A browser's
-- client is the sender itself, which the collector (@static/public/otelcol.yaml@) and the OTLP/HTTP
-- routes record on the resource as @monoscope.sender_ip@; it becomes the browser's @client.address@.
-- Any other sender is a server, so for it the attribute is only dropped. One lookup per distinct address.
placeRecords :: Maybe GeoIP2.GeoDB -> V.Vector OtelLogsAndSpans -> V.Vector OtelLogsAndSpans
placeRecords geoM recs = place <$> adopted
  where
    adopted = adoptSender <$> recs
    attrsOf r = unAesonTextMaybe r.attributes
    merge k v r = r{attributes = Just $ AesonText $ Map.insertWith lodashMerge k v $ maybeToMonoid (attrsOf r)}
    -- Without client.address, a server span's peer is its client (older and socket-level conventions
    -- name only the peer); a client span's peer is the server it called, so it is not used.
    clientIp r = asum [Telemetry.atMapText k (attrsOf r) | k <- "client.address" : bool [] ["net.peer.ip", "network.peer.address"] (r.kind == Just "server")]
    places = HM.fromList [(ip, g) | db <- toList geoM, ip <- ordNub (mapMaybe clientIp (V.toList adopted)), Just g <- [lookupGeo db ip]]
    place r = case (`HM.lookup` places) =<< clientIp r of
      Just g | isNothing (Telemetry.atMapText "geo.country.iso_code" (attrsOf r)) -> merge "geo" g r
      _ -> r
    lookupGeo db ip = do
      addr <- addressOf ip
      fields <- geoFields <$> rightToMaybe (GeoIP2.rawGeoData db addr)
      nestedJsonFromDotNotation (second AE.String <$> fields) <$ L.lookup "country.iso_code" fields
    adoptSender r = case unAesonTextMaybe r.resource of
      Just res
        | Just ip <- Telemetry.atMapText "monoscope.sender_ip" (Just res) ->
            let browser = Parser.isBrowserRecord (AE.object ["resource" AE..= res, "name" AE..= r.name])
                dropSender = \case AE.Object (KEM.delete "sender_ip" -> o) -> AE.Object o <$ guard (not $ KEM.null o); v -> Just v
             in (if browser then merge "client" (AE.object ["address" AE..= ip]) else Relude.id) r{resource = Just $ AesonText $ Map.update dropSender "monoscope" res}
      _ -> r


-- | Ingests a report into Monoscope's usage project as one log event. The sender's address is used
-- only to name its country and is never stored.
collectUsageReport :: Maybe Text -> UsageTelemetry.Report -> ATBaseCtx NoContent
collectUsageReport sender report = do
  ctx <- ask @AuthContext
  pid <- maybe (throwError err404) pure ctx.config.telemetryProjectId
  let encoded = AE.encode report
  -- The route is public: only the current schema, at a report's size, is stored.
  when (report.schema /= UsageTelemetry.schemaVersion || LBS.length encoded > 2048) $ throwError err400
  now <- Time.currentTime
  caches <- fetchIngestCaches [pid]
  let country = countryOf ctx.geoDb =<< sender
      attributes = Map.fromList $ ("monoscope", AE.object ["usage_report" AE..= report]) : [("geo", AE.object ["country" AE..= AE.object ["iso_code" AE..= c]]) | c <- toList country]
      record =
        OtelLogsAndSpans
          { project_id = pid.toText
          , id = UUID.toText UUID.nil
          , timestamp = now
          , observed_timestamp = Just now
          , context = Nothing
          , level = Just "INFO"
          , severity = Just Severity{severity_text = Just Telemetry.SLInfo, severity_number = 9}
          , body = Just $ AesonText $ AE.String "monoscope.usage_report"
          , attributes = Just $ AesonText attributes
          , resource = Just $ AesonText $ Map.fromList [("service", AE.object ["name" AE..= ("monoscope" :: Text), "version" AE..= report.version])]
          , hashes = Just V.empty
          , kind = Just "log"
          , status_code = Nothing
          , status_message = Nothing
          , duration = Nothing
          , start_time = now
          , end_time = Nothing
          , events = Nothing
          , links = Nothing
          , name = Just "monoscope.usage_report"
          , parent_id = Nothing
          , summary = V.empty
          , date = now
          , errors = Nothing
          , message_size_bytes = LBS.length encoded
          }
  void $ ingestOtelRecords ctx caches (V.singleton record{summary = generateSummary record})
  pure NoContent


-- | "203.0.113.9:4711" is an address too; IPv6 parses on the first attempt.
addressOf :: Text -> Maybe IP
addressOf ip = readMaybe (toString ip) <|> readMaybe (toString $ fst $ T.breakOn ":" ip)


-- | An address's ISO country and nothing finer: usage reports keep the country, never the address.
countryOf :: Maybe GeoIP2.GeoDB -> Text -> Maybe Text
countryOf geoM ip = do
  db <- geoM
  L.lookup "country.iso_code" . geoFields =<< rightToMaybe . GeoIP2.rawGeoData db =<< addressOf ip


-- | The @geo.*@ fields (without the @geo.@ prefix) one MaxMind-format record holds. MaxMind databases nest
-- (@country.iso_code@, @subdivisions[0].iso_code@, @city.names.en@; DB-IP names the subdivision without an
-- iso_code); IPinfo's are flat (@country_code@, @region@ as a name, @city@).
--
-- >>> import Data.GeoIP2 qualified as GeoIP2
-- >>> import Data.Map qualified as GeoMap
-- >>> import "monoscope" Opentelemetry.OtlpServer qualified as OS
-- >>> let m = GeoIP2.DataMap . GeoMap.fromList . map (\(k, v) -> (GeoIP2.DataString k, v)); s = GeoIP2.DataString
-- >>> OS.geoFields (m [("country", m [("iso_code", s "US")]), ("city", m [("names", m [("en", s "Santa Clara")])]), ("subdivisions", GeoIP2.DataArray [m [("iso_code", s "CA")]])])
-- [("country.iso_code","US"),("region.iso_code","CA"),("locality.name","Santa Clara")]
-- >>> OS.geoFields (m [("country", m [("iso_code", s "US")]), ("subdivisions", GeoIP2.DataArray [m [("names", m [("en", s "California")])]])])
-- [("country.iso_code","US"),("region.name","California")]
-- >>> OS.geoFields (m [("country_code", s "NG"), ("region", s "Lagos"), ("city", s "Ikeja")])
-- [("country.iso_code","NG"),("region.name","Lagos"),("locality.name","Ikeja")]
-- >>> OS.geoFields (m [("asn", s "AS1")])
-- []
geoFields :: GeoIP2.GeoField -> [(Text, Text)]
geoFields f =
  [ (k, v)
  | (k, paths) <- [("country.iso_code", [["country", "iso_code"], ["country_code"]]), ("region.iso_code", [["subdivisions", "iso_code"]]), ("region.name", [["subdivisions", "names", "en"], ["region"]]), ("locality.name", [["city", "names", "en"], ["city"]])]
  , Just v <- [asum (map (`walk` f) paths)]
  ]
  where
    walk [] (GeoIP2.DataString t) = Just t
    walk (k : ks) (GeoIP2.DataMap m) = walk ks =<< Map.lookup (GeoIP2.DataString k) m
    walk ks (GeoIP2.DataArray (x : _)) = walk ks x
    walk _ _ = Nothing


-- | Record a protobuf decode error, categorizing wire type, UTF-8, and EOF errors
recordProtoError :: (IOE :> es, Log :> es) => Text -> String -> ByteString -> Eff es ()
recordProtoError prefix err msg = do
  -- splitOn never yields [], so the tail after the first ':' is always well-defined.
  let details = T.strip $ unwords $ drop 1 $ T.splitOn ":" (toText err)
      errorInfo =
        AE.object
          [ "err_type" AE..= T.takeWhileEnd (/= ':') details
          , "field_path" AE..= T.takeWhile (/= ':') details
          , "full_err" AE..= err
          , "msg_size" AE..= BS.length msg
          ]
      categorize
        | "Unknown wire type" `L.isInfixOf` err = Just (prefix <> ":wire_type_error")
        | "Cannot decode byte" `L.isInfixOf` err && "Invalid UTF-8 stream" `L.isInfixOf` err = Just (prefix <> ":utf8_decode_error")
        | "Unexpected end of input" `L.isInfixOf` err = Just (prefix <> ":unexpected_eof_error")
        | otherwise = Nothing
  case categorize of
    -- Cap distinct keys at 100; beyond that only already-tracked keys keep counting.
    Just errorKey -> liftIO $ atomicModifyIORef' wireTypeErrorsRef $ \(m, dropped) ->
      if HM.size m >= 100 && not (HM.member errorKey m)
        then ((m, dropped + 1), ())
        else ((HM.alter (Just . maybe (1, errorInfo) (first (+ 1))) errorKey m, dropped), ())
    Nothing -> Log.logAttention ("processList:" <> prefix <> ": unable to parse service request") errorInfo


-- Convert nanoseconds to UTCTime. Integer picosecond math (not Double /1e9):
-- a 2026 nanosecond value (~1.78e18) exceeds Double's 52-bit mantissa, which
-- injected a sub-µs residue and desynced the TS/TF wire text (see
-- 'roundUTCToMicros'). @MkFixed (ns*1000)@ builds an exact Pico (E12) value.
nanosecondsToUTC :: Word64 -> UTCTime
nanosecondsToUTC !ns = posixSecondsToUTCTime (secondsToNominalDiffTime (MkFixed (fromIntegral ns * 1000)))


-- | Convert a sender's nanosecond timestamp to UTC, falling back when it's unset (zero or
-- before the Year-2000 floor) or more than an hour ahead of @receipt@: a future-dated row
-- would sit outside every usage-metering window and retention sweep until its date arrived.
--
-- >>> import "monoscope" Opentelemetry.OtlpServer qualified as OS
-- >>> let ns = 1767225600000000000; t = OS.nanosecondsToUTC ns; fb = OS.nanosecondsToUTC 0
-- >>> map (OS.validTsOr t fb) [ns - 3600 * 10 ^ 9, ns + 3600 * 10 ^ 9, ns + 3601 * 10 ^ 9, 0]
-- [2025-12-31 23:00:00 UTC,2026-01-01 01:00:00 UTC,1970-01-01 00:00:00 UTC,1970-01-01 00:00:00 UTC]
validTsOr :: UTCTime -> UTCTime -> Word64 -> UTCTime
validTsOr receipt fallback ns = if ns >= minValidTimestampNanos && ts <= addUTCTime 3600 receipt then ts else fallback
  where
    ts = nanosecondsToUTC ns


-- Convert ByteString to hex Text
byteStringToHexText :: BS.ByteString -> Text
byteStringToHexText !bs = decodeUtf8 (B16.encode bs)


-- | Hex-encode a span/parent id, collapsing empty and all-zero bytes to
-- Nothing. Some producers send 8/16 zero bytes to mean "no parent" instead
-- of an empty field — downstream queries must not treat "0000…" as a real id.
hexIdMaybe :: BS.ByteString -> Maybe Text
hexIdMaybe bs
  | BS.null bs || BS.all (== 0) bs = Nothing
  | otherwise = Just (byteStringToHexText bs)


-- | Attribute pairs → JSON object with dot notation expanded and credentials stripped, so no
-- stored attribute map (record, resource, scope, metric point, exemplar, event, link) keeps one.
--
-- >>> import qualified Data.Aeson as AE
-- >>> import "monoscope" Opentelemetry.OtlpServer qualified as OS
-- >>> let hdrs = AE.object ["x-api-key" AE..= ("k" :: Text), "Authorization" AE..= ("Bearer k" :: Text), "user-agent" AE..= ("sdk" :: Text)]
-- >>> AE.encode $ OS.attrPairsToJSON [("x-api-key", "k"), ("at-project-key", "k"), ("grpc.metadata", hdrs), ("http.headers", hdrs), ("app.authorization", "kept"), ("app.nested", AE.object ["x-api-key" AE..= ("k" :: Text)])]
-- "{\"app\":{\"authorization\":\"kept\",\"nested\":{}},\"grpc\":{\"metadata\":{\"user-agent\":\"sdk\"}},\"http\":{\"headers\":{\"user-agent\":\"sdk\"}}}"
attrPairsToJSON :: [(Text, AE.Value)] -> AE.Value
attrPairsToJSON = removeProjectId . nestedJsonFromDotNotation


keyValuePairs :: [PC.KeyValue] -> [(Text, AE.Value)]
keyValuePairs kvs = [(kv ^. PCF.key, anyValueToJSON (kv ^. PCF.value)) | kv <- kvs]


keyValueToJSON :: [PC.KeyValue] -> AE.Value
keyValueToJSON !kvs = attrPairsToJSON $ migrateHttpSemanticConventions $ keyValuePairs kvs


-- | A span's or log record's own attributes, where LLM telemetry lives; metric, scope, event
-- and link attributes keep their producer's keys so metric series identity never shifts.
recordAttributesToJSON :: [PC.KeyValue] -> AE.Value
recordAttributesToJSON = attrPairsToJSON . GenAI.normalizeGenAI . migrateHttpSemanticConventions . keyValuePairs


anyValueToJSON :: PC.AnyValue -> AE.Value
anyValueToJSON av =
  case av ^. PCF.maybe'value of
    Nothing -> AE.Null
    Just (PC.AnyValue'StringValue txt) ->
      let !stripped = T.strip txt
       in if T.isPrefixOf "{" stripped
            then case AE.eitherDecodeStrict' (encodeUtf8 stripped) of
              Right v -> AE.Object v
              Left _ -> AE.String txt
            else AE.String txt
    Just (PC.AnyValue'BoolValue b) -> AE.Bool b
    Just (PC.AnyValue'IntValue i) -> AE.Number (fromInteger (toInteger i))
    Just (PC.AnyValue'DoubleValue d) -> AE.Number (fromFloatDigits d)
    Just (PC.AnyValue'ArrayValue arr) ->
      AE.Array . V.fromList $ map anyValueToJSON (arr ^. PCF.values)
    Just (PC.AnyValue'KvlistValue kvl) ->
      AE.Object $ KEM.fromList [(AEK.fromText (pv ^. PCF.key), anyValueToJSON (pv ^. PCF.value)) | pv <- kvl ^. PCF.values]
    Just (PC.AnyValue'BytesValue bs) -> AE.String $ B64.extractBase64 $ B64.encodeBase64 bs
    -- Profiling-signal-only field; per OTLP v1.10 spec, treat as absent for
    -- non-profiling receivers. Counter feeds the periodic warning summary.
    Just (PC.AnyValue'StringValueStrindex _) -> noteProfilingStrindex AE.Null


-- | Resource attributes to JSON. Unlike 'keyValueToJSON', no semconv migration.
resourceToJSON :: Maybe PR.Resource -> AE.Value
resourceToJSON = maybe AE.Null (attrPairsToJSON . keyValuePairs . (^. PRF.attributes))


-- | Drop 'projectSecretKeys' at any depth, and @authorization@ inside the @grpc.metadata@ /
-- @http.headers@ maps 'getApiKeyAttr' reads credentials from. Keys compare case-insensitively.
removeProjectId :: AE.Value -> AE.Value
removeProjectId = go []
  where
    go path = \case
      AE.Object o -> AE.Object $ KEM.mapWithKey (\k -> go (AEK.toText k : path)) $ KEM.filterWithKey (\k _ -> T.toLower (AEK.toText k) `notElem` secretsAt path) o
      AE.Array arr -> AE.Array $ go path <$> arr
      v -> v
    secretsAt path = projectSecretKeys <> ["authorization" | path `elem` [["metadata", "grpc"], ["headers", "http"]]]


-- | Gate a project's converted records on its cache: an unknown project yields nothing, so
-- 'processBatchPipeline' can tell it from a project whose rows sampling later leaves out.
forKnownProject :: HM.HashMap Projects.ProjectId Projects.ProjectCache -> Projects.ProjectId -> [a] -> [a]
forKnownProject projectCaches pid records = bool [] records (HM.member pid projectCaches)


data ProjectRouting = ProjectRouting
  { metadataProject :: Maybe Projects.ProjectId
  , resourceProjects :: V.Vector (Text, Projects.ProjectId)
  , keylessProjects :: HS.HashSet Projects.ProjectId
  -- ^ The only projects a resource's @at-project-id@ alone may route to ('Config.otlpKeylessProjectIds').
  }


keylessSet :: AuthContext -> HS.HashSet Projects.ProjectId
keylessSet = HS.fromList . (.config.otlpKeylessProjectIds)


parseKeylessId :: HS.HashSet Projects.ProjectId -> Maybe Text -> Maybe Projects.ProjectId
parseKeylessId keyless = mfilter (`HS.member` keyless) . (Projects.projectIdFromText =<<)


resourceProject :: ProjectRouting -> Maybe Text -> Maybe Text -> Maybe Projects.ProjectId
resourceProject routing key projectId =
  (key >>= \k -> snd <$> find ((== k) . fst) routing.resourceProjects)
    <|> parseKeylessId routing.keylessProjects projectId
    <|> routing.metadataProject


-- | Convert ResourceLogs to OtelLogsAndSpans
convertResourceLogsToOtelLogs :: UTCTime -> HM.HashMap Projects.ProjectId Projects.ProjectCache -> ProjectRouting -> PL.ResourceLogs -> [OtelLogsAndSpans]
convertResourceLogsToOtelLogs !fallbackTime !projectCaches routing resourceLogs =
  let projectId = resourceProject routing (getApiKeyAttr (resourceLogs ^. PLF.resource . PRF.attributes)) ((V.!? 0) (getLogAttributeValue "at-project-id" (V.singleton resourceLogs)))
   in maybe [] (\pid -> forKnownProject projectCaches pid $ convertScopeLogsToOtelLogs fallbackTime pid (Just $ resourceLogs ^. PLF.resource) resourceLogs) projectId


filterEmptyEvents :: OtelLogsAndSpans -> Bool
filterEmptyEvents x =
  not (all T.null x.name && isAesonTextEmpty x.body && isAesonTextEmpty x.attributes && isAesonTextEmpty x.resource && all T.null x.parent_id)


-- | Convert ScopeLogs to OtelLogsAndSpans
convertScopeLogsToOtelLogs :: UTCTime -> Projects.ProjectId -> Maybe PR.Resource -> PL.ResourceLogs -> [OtelLogsAndSpans]
convertScopeLogsToOtelLogs fallbackTime pid resourceM resourceLogs =
  filter
    filterEmptyEvents
    [ convertLogRecordToOtelLog fallbackTime pid resourceM logRecord
    | scopeLog <- resourceLogs ^. PLF.scopeLogs
    , logRecord <- scopeLog ^. PLF.logRecords
    ]


-- | Convert LogRecord to OtelLogsAndSpans
convertLogRecordToOtelLog :: UTCTime -> Projects.ProjectId -> Maybe PR.Resource -> PL.LogRecord -> OtelLogsAndSpans
convertLogRecordToOtelLog !fallbackTime !pid resourceM logRecord =
  let !timeNano = logRecord ^. PLF.timeUnixNano
      !observedTimeNano = logRecord ^. PLF.observedTimeUnixNano
      !severityText = logRecord ^. PLF.severityText
      !severityNumber = fromEnum (logRecord ^. PLF.severityNumber)
      !validObservedTimestamp = validTsOr fallbackTime fallbackTime observedTimeNano
      -- Priority: timestamp → observed_timestamp → fallback.
      !validTimestamp = validTsOr fallbackTime validObservedTimestamp timeNano

      !parentId = hexIdMaybe (logRecord ^. PLF.spanId)
      !severity' = Telemetry.parseSeverity severityText

      otelLog =
        OtelLogsAndSpans
          { project_id = pid.toText
          , id = UUID.toText UUID.nil
          , timestamp = validTimestamp
          , observed_timestamp = Just validObservedTimestamp
          , context =
              Just
                $ Context
                  { trace_id = Just $ byteStringToHexText $ logRecord ^. PLF.traceId
                  , span_id = Nothing
                  , trace_state = Nothing
                  , trace_flags = Nothing
                  , is_remote = Nothing
                  }
          , level = fst <$> severity'
          , severity =
              Just
                $ Severity
                  { severity_text = snd <$> severity'
                  , severity_number = severityNumber
                  }
          , body = Just $ AesonText $ anyValueToJSON $ logRecord ^. PLF.body
          , attributes = fmap AesonText $ jsonToMap $ recordAttributesToJSON $ logRecord ^. PLF.attributes
          , resource = fmap AesonText $ jsonToMap $ resourceToJSON resourceM
          , hashes = Just V.empty
          , kind = Just "log"
          , status_code = Nothing
          , status_message = Nothing
          , duration = Nothing
          , start_time = validObservedTimestamp
          , end_time = Nothing
          , events = Nothing
          , links = Nothing
          , name = Nothing
          , parent_id = parentId
          , summary = V.empty -- Will be populated after creation
          , date = validTimestamp
          , errors = Nothing
          , message_size_bytes = fromIntegral $ BS.length (encodeMessage logRecord)
          }
   in otelLog{summary = generateSummary otelLog}


-- | Convert ResourceSpans to OtelLogsAndSpans
convertResourceSpansToOtelLogs :: UTCTime -> HM.HashMap Projects.ProjectId Projects.ProjectCache -> ProjectRouting -> V.Vector PT.ResourceSpans -> [OtelLogsAndSpans]
convertResourceSpansToOtelLogs !fallbackTime !projectCaches routing !resourceSpans = concatMap convertOne (V.toList resourceSpans)
  where
    convertOne rs =
      let projectId = resourceProject routing (getApiKeyAttr (rs ^. PTF.resource . PRF.attributes)) ((V.!? 0) (getSpanAttributeValue "at-project-id" (V.singleton rs)))
       in maybe [] (\pid -> forKnownProject projectCaches pid $ convertScopeSpansToOtelLogs fallbackTime pid (Just $ rs ^. PTF.resource) rs) projectId


-- | Convert ScopeSpans to OtelLogsAndSpansF
convertScopeSpansToOtelLogs :: UTCTime -> Projects.ProjectId -> Maybe PR.Resource -> PT.ResourceSpans -> [OtelLogsAndSpans]
convertScopeSpansToOtelLogs fallbackTime pid resourceM resourceSpans =
  filter
    filterEmptyEvents
    [ convertSpanToOtelLog fallbackTime pid resourceM pSpan
    | scopeSpan <- resourceSpans ^. PTF.scopeSpans
    , pSpan <- scopeSpan ^. PTF.spans
    ]


-- | Convert Span to OtelLogsAndSpans
convertSpanToOtelLog :: UTCTime -> Projects.ProjectId -> Maybe PR.Resource -> PT.Span -> OtelLogsAndSpans
convertSpanToOtelLog !fallbackTime !pid resourceM pSpan =
  let !startTimeNano = pSpan ^. PTF.startTimeUnixNano
      !endTimeNano = pSpan ^. PTF.endTimeUnixNano
      !validStartTime = validTsOr fallbackTime fallbackTime startTimeNano
      !validEndTime = validTsOr fallbackTime validStartTime endTimeNano -- If end time is invalid, use start time
      !durationNanos =
        if startTimeNano > 0 && endTimeNano > startTimeNano
          then endTimeNano - startTimeNano
          else 0
      spanKindText = Just $ case pSpan ^. PTF.kind of
        PT.Span'SPAN_KIND_INTERNAL -> "internal"
        PT.Span'SPAN_KIND_SERVER -> "server"
        PT.Span'SPAN_KIND_CLIENT -> "client"
        PT.Span'SPAN_KIND_PRODUCER -> "producer"
        PT.Span'SPAN_KIND_CONSUMER -> "consumer"
        _ -> "unspecified"
      status = pSpan ^. PTF.status
      statusCodeText = Just $ case status ^. PTF.code of
        PT.Status'STATUS_CODE_OK -> "OK"
        PT.Status'STATUS_CODE_ERROR -> "ERROR"
        _ -> "UNSET"
      statusMsgText = Just $ status ^. PTF.message
      parentId = hexIdMaybe (pSpan ^. PTF.parentSpanId)

      -- Convert events/links only if non-empty
      eventsJson = case pSpan ^. PTF.events of
        [] -> Nothing
        evs ->
          Just
            $! AE.toJSON
            $! [ AE.object
                   [ "event_name" AE..= (ev ^. PTF.name)
                   , "event_time" AE..= validTsOr fallbackTime fallbackTime (ev ^. PTF.timeUnixNano)
                   , "event_attributes" AE..= keyValueToJSON (ev ^. PTF.attributes)
                   , "event_dropped_attributes_count" AE..= (ev ^. PTF.droppedAttributesCount)
                   ]
               | ev <- evs
               ]
      linksJson = case pSpan ^. PTF.links of
        [] -> Nothing
        lks ->
          Just
            $! show
            $! AE.toJSON
            $! [ AE.object
                   [ "link_span_id" AE..= byteStringToHexText (link ^. PTF.spanId)
                   , "link_trace_id" AE..= byteStringToHexText (link ^. PTF.traceId)
                   , "link_attributes" AE..= keyValueToJSON (link ^. PTF.attributes)
                   , "link_dropped_attributes_count" AE..= (link ^. PTF.droppedAttributesCount)
                   , "link_flags" AE..= (link ^. PTF.traceState)
                   ]
               | link <- lks
               ]
      !attributes = jsonToMap $ recordAttributesToJSON $ pSpan ^. PTF.attributes
      spanName' = pSpan ^. PTF.name
      -- "monoscope.http" included so re-ingested spans get consistent body/attribute processing
      isOurSdkSpan = spanName' `elem` Telemetry.sdkSpanNames
      (req, res) = case Map.lookup "http" =<< attributes of
        Just (AE.Object http) -> (KEM.lookup "request" http, KEM.lookup "response" http)
        _ -> (Nothing, Nothing)
      body = AE.object ["request_body" AE..= extractBody req, "response_body" AE..= extractBody res] <$ guard isOurSdkSpan
      extractBody = \case
        Just (AE.Object obj) | Just (AE.String b) <- KEM.lookup "body" obj -> b64ToJson b
        _ -> AE.Null
      -- Bodies were lifted into `body` above; drop them from the attributes copy.
      newAttributes' = case (isOurSdkSpan, Map.lookup "http" =<< attributes, req, res) of
        (True, Just (AE.Object http), Just (AE.Object re), Just (AE.Object rs)) ->
          let http' =
                KEM.insert "response" (AE.Object $ KEM.delete "body" rs)
                  $ KEM.insert "request" (AE.Object $ KEM.delete "body" re) http
           in Map.insert "http" (AE.Object http') <$> attributes
        _ -> attributes
      -- Prefer the request host or URL; use the local service only when neither exists.
      !resourceAttrs = jsonToMap $ resourceToJSON resourceM
      newAttributes = case newAttributes' of
        Just attrs | hasNoHost attrs ->
          case hostFromUrlFull attrs <|> serviceName of
            Just sn | not (T.null sn) -> Just $ Map.insertWith mergeObjects "server" (AE.Object $ KEM.singleton "address" (AE.String sn)) attrs
            _ -> newAttributes'
        _ -> newAttributes'
      hasNoHost attrs =
        all
          (maybe True (\case AE.String h -> T.null h; _ -> True))
          ([lookupNested "net" "host" attrs, lookupNested "server" "address" attrs, lookupNested "http" "host" attrs] :: [Maybe AE.Value])
      lookupNested outer inner attrs =
        Map.lookup outer attrs >>= \case
          AE.Object o -> KEM.lookup (AEK.fromText inner) o
          _ -> Nothing
      hostFromUrlFull attrs =
        lookupNested "url" "full" attrs >>= \case
          AE.String u ->
            let stripped = fromMaybe u $ T.stripPrefix "https://" u <|> T.stripPrefix "http://" u
             in guarded (not . T.null) $ T.takeWhile (\c -> c /= '/' && c /= '?' && c /= ':') stripped
          _ -> Nothing
      serviceName =
        (resourceAttrs >>= lookupNested "service" "name") >>= \case AE.String n -> Just n; _ -> Nothing
      mergeObjects (AE.Object new) (AE.Object old) = AE.Object (KEM.union new old)
      mergeObjects new _ = new
      otelSpan =
        OtelLogsAndSpans
          { project_id = pid.toText
          , id = UUID.toText UUID.nil
          , timestamp = validStartTime
          , observed_timestamp = Just validStartTime
          , context =
              Just
                $ Context
                  { trace_id = Just $ byteStringToHexText $ pSpan ^. PTF.traceId
                  , span_id = Just $ byteStringToHexText $ pSpan ^. PTF.spanId
                  , trace_state = Just $ pSpan ^. PTF.traceState
                  , trace_flags = Nothing
                  , is_remote = Nothing
                  }
          , level = Nothing
          , severity = Nothing
          , body = fmap AesonText body
          , attributes = fmap AesonText newAttributes
          , resource = fmap AesonText resourceAttrs
          , hashes = Just V.empty
          , kind = if spanName' == "apitoolkit-http-span" then Just "server" else spanKindText
          , status_code = statusCodeText
          , status_message = statusMsgText
          , duration = Just $ fromIntegral durationNanos
          , start_time = validStartTime
          , end_time = Just validEndTime
          , events = fmap AesonText eventsJson
          , links = linksJson
          , name = Just $ if isOurSdkSpan then Telemetry.sdkSpanStoredName else spanName'
          , parent_id = parentId
          , summary = V.empty -- Will be populated after creation
          , date = validStartTime
          , errors = Nothing
          , message_size_bytes = fromIntegral $ BS.length (encodeMessage pSpan)
          }
   in otelSpan{summary = generateSummary otelSpan}


-- | True when a protobuf uint64 cannot be represented by the BIGINT metric
-- schema. Callers turn this into a direct gRPC error or a queue poison record.
metricRequestHasOverflow :: MS.ExportMetricsServiceRequest -> Bool
metricRequestHasOverflow req =
  any
    metricOverflow
    [ metric
    | resource <- req ^. PMF.resourceMetrics
    , scope <- resource ^. PMF.scopeMetrics
    , metric <- scope ^. PMF.metrics
    ]
  where
    tooLarge n = n > fromIntegral (maxBound :: Int64)
    metricOverflow metric = case metric ^. PMF.maybe'data' of
      Just (PM.Metric'Histogram histogram) -> any histogramOverflow (histogram ^. PMF.dataPoints)
      Just (PM.Metric'ExponentialHistogram histogram) -> any exponentialHistogramOverflow (histogram ^. PMF.dataPoints)
      Just (PM.Metric'Summary summary) -> any (tooLarge . (^. PMF.count)) (summary ^. PMF.dataPoints)
      Just (PM.Metric'Gauge _) -> False
      Just (PM.Metric'Sum _) -> False
      Nothing -> False
    histogramOverflow point = tooLarge (point ^. PMF.count) || any tooLarge (point ^. PMF.bucketCounts)
    exponentialHistogramOverflow point =
      tooLarge (point ^. PMF.count)
        || tooLarge (point ^. PMF.zeroCount)
        || maybe False (any tooLarge . (^. PMF.bucketCounts)) (point ^. PMF.maybe'positive)
        || maybe False (any tooLarge . (^. PMF.bucketCounts)) (point ^. PMF.maybe'negative)


-- | Convert ResourceMetrics to MetricRecords
convertResourceMetricsToMetricRecords :: UTCTime -> HM.HashMap Projects.ProjectId Projects.ProjectCache -> Projects.ProjectId -> V.Vector PM.ResourceMetrics -> [Telemetry.MetricRecord]
convertResourceMetricsToMetricRecords !fallbackTime !projectCaches !pid !resourceMetrics =
  forKnownProject
    projectCaches
    pid
    [ record
    | rm <- V.toList resourceMetrics
    , let resourceM = Just $ rm ^. PMF.resource
    , sm <- rm ^. PMF.scopeMetrics
    , metric <- sm ^. PMF.metrics
    , record <- convertMetricToMetricRecords fallbackTime pid resourceM (rm ^. PMF.schemaUrl) (fromIntegral $ rm ^. PMF.resource . PRF.droppedAttributesCount) (Just $ sm ^. PMF.scope) (sm ^. PMF.schemaUrl) metric
    ]


-- | Convert a single Metric to MetricRecords
convertMetricToMetricRecords :: UTCTime -> Projects.ProjectId -> Maybe PR.Resource -> Text -> Int -> Maybe PC.InstrumentationScope -> Text -> PM.Metric -> [Telemetry.MetricRecord]
convertMetricToMetricRecords fallbackTime pid resourceM resourceSchemaUrl droppedAttributesCount scopeM scopeSchemaUrl metric =
  case metric ^. PMF.maybe'data' of
    Just (PM.Metric'Gauge gauge) -> convertNumberDataPoints (gauge ^. PMF.dataPoints) Telemetry.MTGauge Telemetry.GaugeValue Nothing Nothing
    Just (PM.Metric'Sum s) ->
      convertNumberDataPoints (s ^. PMF.dataPoints) Telemetry.MTSum Telemetry.SumValue (temporality $ s ^. PMF.aggregationTemporality) (Just $ s ^. PMF.isMonotonic)
    Just (PM.Metric'Histogram hist) -> mapMaybe (convertHistogramPoint $ temporality $ hist ^. PMF.aggregationTemporality) $ hist ^. PMF.dataPoints
    Just (PM.Metric'ExponentialHistogram ehist) -> mapMaybe (convertExpHistogramPoint $ temporality $ ehist ^. PMF.aggregationTemporality) $ ehist ^. PMF.dataPoints
    Just (PM.Metric'Summary summary) -> mapMaybe convertSummaryPoint $ summary ^. PMF.dataPoints
    Nothing -> []
  where
    !res = resourceToJSON resourceM
    !mName = metric ^. PMF.name
    !mDesc = metric ^. PMF.description
    !mUnit = metric ^. PMF.unit
    !scopeJSON = flip (maybe AE.Null) scopeM \scope ->
      AE.object
        [ "name" AE..= (scope ^. PCF.name)
        , "version" AE..= (scope ^. PCF.version)
        , "attributes" AE..= keyValueToJSON (scope ^. PCF.attributes)
        ]
    !metaJSON = maybe AE.Null (\scope -> AE.object ["scope" AE..= (scope ^. PCF.name)]) scopeM

    temporality :: PM.AggregationTemporality -> Maybe Telemetry.AggregationTemporality
    temporality = safeToEnum . fromEnum

    pointTime = validTsOr fallbackTime fallbackTime
    pointAttrs point = keyValueToJSON (V.toList $ point ^. PMF.vec'attributes)
    exemplarsToJSON :: V.Vector PM.Exemplar -> AE.Value
    exemplarsToJSON = AE.toJSON . fmap exemplarToJSON . V.toList
    exemplarToJSON :: PM.Exemplar -> AE.Value
    exemplarToJSON exemplar =
      AE.object
        [ "timestamp" AE..= pointTime (exemplar ^. PMF.timeUnixNano)
        , "value"
            AE..= ( case exemplar ^. PMF.maybe'value of
                      Just (PM.Exemplar'AsDouble value) -> AE.toJSON value
                      Just (PM.Exemplar'AsInt value) -> AE.toJSON value
                      Nothing -> AE.Null
                  )
        , "filtered_attributes" AE..= keyValueToJSON (V.toList $ exemplar ^. PMF.vec'filteredAttributes)
        , "trace_id" AE..= byteStringToHexText (exemplar ^. PMF.traceId)
        , "span_id" AE..= byteStringToHexText (exemplar ^. PMF.spanId)
        ]

    validStartTime n = if n == 0 then Nothing else Just $ pointTime n

    mkRecord validTime startTime attrs exemplars_ mType mValue fls temporality_ monotonic_ payloadBytes =
      Telemetry.MetricRecord
        { projectId = unUUIDId pid
        , id = Nothing
        , metricName = mName
        , metricDescription = mDesc
        , metricUnit = mUnit
        , timestamp = fallbackTime
        , metricTime = validTime
        , startTimestamp = startTime
        , resource = res
        , resourceSchemaUrl
        , instrumentationScope = scopeJSON
        , scopeSchemaUrl
        , droppedAttributesCount
        , metricValue = mValue
        , exemplars = exemplars_
        , metricType = mType
        , flags = fls
        , attributes = attrs
        , metricMetadata = metaJSON
        , aggregationTemporality = temporality_
        , isMonotonic = monotonic_
        , messageSizeBytes = payloadBytes
        }

    convertNumberDataPoints points mType wrap temporality_ monotonic_ = map go points
      where
        go point =
          let !value = case point ^. PMF.maybe'value of
                Just (PM.NumberDataPoint'AsDouble d) -> Telemetry.GaugeSum (Just d) Nothing
                Just (PM.NumberDataPoint'AsInt i) -> Telemetry.GaugeSum Nothing (Just i)
                Nothing -> Telemetry.GaugeSum Nothing (Just 0)
              !pSize = fromIntegral $ BS.length (encodeMessage point)
           in mkRecord (pointTime $ point ^. PMF.timeUnixNano) (validStartTime $ point ^. PMF.startTimeUnixNano) (pointAttrs point) (exemplarsToJSON $ point ^. PMF.vec'exemplars) mType (wrap value) (fromIntegral $ point ^. PMF.flags) temporality_ monotonic_ pSize

    convertHistogramPoint temporality_ point
      | VU.length vBCounts /= VU.length vEBounds + 1 = Nothing -- OTLP spec: len(bucket_counts) == len(explicit_bounds) + 1
      | otherwise = do
          count <- boundedCount $ point ^. PMF.count
          bucketCounts <- traverse boundedCount $ point ^. PMF.bucketCounts
          pure $ mkRecord (pointTime $ point ^. PMF.timeUnixNano) (validStartTime $ point ^. PMF.startTimeUnixNano) (pointAttrs point) (exemplarsToJSON $ point ^. PMF.vec'exemplars) Telemetry.MTHistogram (Telemetry.HistogramValue Telemetry.Histogram{sum = point ^. PMF.maybe'sum, count, bucketCounts = V.fromList bucketCounts, explicitBounds = V.fromList $ point ^. PMF.explicitBounds, pointMin = point ^. PMF.maybe'min, pointMax = point ^. PMF.maybe'max}) (fromIntegral $ point ^. PMF.flags) temporality_ Nothing (fromIntegral $ BS.length (encodeMessage point))
      where
        vBCounts = point ^. PMF.vec'bucketCounts
        vEBounds = point ^. PMF.vec'explicitBounds

    convertExpHistogramPoint temporality_ point = do
      count <- boundedCount $ point ^. PMF.count
      zeroCount <- boundedCount $ point ^. PMF.zeroCount
      positive <- traverse toBucket $ point ^. PMF.maybe'positive
      negative <- traverse toBucket $ point ^. PMF.maybe'negative
      pure $ mkRecord (pointTime $ point ^. PMF.timeUnixNano) (validStartTime $ point ^. PMF.startTimeUnixNano) (pointAttrs point) (exemplarsToJSON $ point ^. PMF.vec'exemplars) Telemetry.MTExponentialHistogram (Telemetry.ExponentialHistogramValue Telemetry.ExponentialHistogram{sum = point ^. PMF.maybe'sum, count, pointMin = point ^. PMF.maybe'min, pointMax = point ^. PMF.maybe'max, zeroCount, scale = fromIntegral $ point ^. PMF.scale, pointPositive = positive, pointNegative = negative, zeroThreshold = point ^. PMF.zeroThreshold}) (fromIntegral $ point ^. PMF.flags) temporality_ Nothing (fromIntegral $ BS.length (encodeMessage point))
      where
        toBucket bucket = Telemetry.EHBucket (fromIntegral $ bucket ^. PMF.offset) . V.fromList <$> traverse boundedCount (bucket ^. PMF.bucketCounts)

    convertSummaryPoint point = do
      count <- boundedCount $ point ^. PMF.count
      pure $ mkRecord (pointTime $ point ^. PMF.timeUnixNano) (validStartTime $ point ^. PMF.startTimeUnixNano) (pointAttrs point) AE.Null Telemetry.MTSummary (Telemetry.SummaryValue Telemetry.Summary{sum = point ^. PMF.sum, count, quantiles = V.fromList $ map (\q -> Telemetry.Quantile{quantile = q ^. PMF.quantile, value = q ^. PMF.value}) $ point ^. PMF.quantileValues}) (fromIntegral $ point ^. PMF.flags) Nothing Nothing (fromIntegral $ BS.length (encodeMessage point))

    boundedCount :: Word64 -> Maybe Int64
    boundedCount = toIntegralSized


---------------------------------------------------------------------------------------
-- Server
---------------------------------------------------------------------------------------

runServer :: Logger -> AuthContext -> TracerProvider -> IO ()
runServer appLogger appCtx tp =
  race_ reportErrors $ forConcurrently_ appCtx.config.grpcHosts \host -> runServerWithHandlers (otlpServerParams appCtx.ingestBudget) ServerConfig{serverInsecure = Just (InsecureConfig (Just $ toString host) (fromIntegral appCtx.config.grpcPort)), serverSecure = Nothing} (services appLogger appCtx tp)
  where
    reportErrors = forever do
      threadDelay (60 * 1000000) -- 60 seconds
      (errors, dropped) <- atomicModifyIORef' wireTypeErrorsRef ((HM.empty, 0),)
      unless (HM.null errors) $ do
        let totalErrors = sum $ map fst $ HM.elems errors
            errorDetails =
              AE.object
                $ [ "period_seconds" AE..= (60 :: Int)
                  , "total_errors" AE..= totalErrors
                  , "error_types"
                      AE..= AE.object
                        [ AEK.fromText k
                            AE..= AE.object
                              [ "count" AE..= count
                              , "example" AE..= example
                              ]
                        | (k, (count, example)) <- HM.toList errors
                        ]
                  ]
                ++ ["dropped_categories" AE..= dropped | dropped > 0]
        runLogT "monoscope" appLogger LogAttention
          $ LogBase.logAttention "Wire type errors summary" errorDetails


-- | Process trace request with optional API key from gRPC metadata (extracted for testing)
processTraceRequest :: (DB es, Eff.Reader AuthContext :> es, IOE :> es, Labeled "timefusion" Hasql.Hasql :> es, Log :> es, Sleep :> es, Time.Time :> es) => Maybe Text -> TS.ExportTraceServiceRequest -> Eff es ()
processTraceRequest metadataApiKey req =
  let !resourceSpans = V.fromList $ req ^. TSF.resourceSpans
   in processSignalRequest "Traces" "traces" "Received trace export request" "spans" "span_count" metadataApiKey (getSpanApiKey resourceSpans) (V.toList $ getSpanAttributeValue "at-project-id" resourceSpans) $ \currentTime projectCaches routing ->
        V.fromList $ convertResourceSpansToOtelLogs currentTime projectCaches routing resourceSpans


-- | Process logs request with optional API key from gRPC metadata (extracted for testing)
processLogsRequest :: (DB es, Eff.Reader AuthContext :> es, IOE :> es, Labeled "timefusion" Hasql.Hasql :> es, Log :> es, Sleep :> es, Time.Time :> es) => Maybe Text -> LS.ExportLogsServiceRequest -> Eff es ()
processLogsRequest metadataApiKey req =
  let !resourceLogs = V.fromList $ req ^. PLF.resourceLogs
   in processSignalRequest "Logs" "logs" "Received logs export request" "logs" "log_count" metadataApiKey (getLogApiKey resourceLogs) (V.toList $ getLogAttributeValue "at-project-id" resourceLogs) $ \currentTime projectCaches routing ->
        V.fromList $ concatMap (convertResourceLogsToOtelLogs currentTime projectCaches routing) (V.toList resourceLogs)


-- | Shared gRPC-direct ingestion pipeline for traces and logs: auth-verify, cache-fetch,
-- convert (via the signal-specific converter), then stamp/mint/insert. Throws GrpcUnauthenticated
-- on bad auth and throwOnWriteFailure on write failure. @label@ is the human log prefix
-- ("Traces"/"Logs"), @signal@ the checkpoint/span label ("traces"/"logs"), @noun@/@countKey@
-- the converted/inserted record noun and its log count key ("spans"/"span_count").
processSignalRequest
  :: (DB es, Eff.Reader AuthContext :> es, IOE :> es, Labeled "timefusion" Hasql.Hasql :> es, Log :> es, Sleep :> es, Time.Time :> es)
  => Text
  -> Text
  -> Text
  -> Text
  -> AE.Key
  -> Maybe Text
  -> V.Vector Text
  -> [Text]
  -> (UTCTime -> HM.HashMap Projects.ProjectId Projects.ProjectCache -> ProjectRouting -> V.Vector OtelLogsAndSpans)
  -> Eff es ()
processSignalRequest label signal receivedMsg noun countKey metadataApiKey projectKeys atIds' convert = do
  Log.logTrace receivedMsg AE.Null

  currentTime <- Time.currentTime
  appCtx <- ask @AuthContext

  -- Combine API key from metadata with keys from resource attributes
  let !allApiKeys = V.fromList $ hashNub $ maybe identity (:) metadataApiKey (V.toList projectKeys)
  when (V.length allApiKeys > maxKeysPerRequest) do
    Metrics.bump Metrics.apiKeysOverRequestLimit [("otlp.signal", OA.toAttribute signal)]
    throwGrpc GrpcInvalidArgument $ "An export may carry at most " <> show maxKeysPerRequest <> " distinct project API keys"

  projectIdsAndKeys <-
    checkpoint (toAnnotation $ "processList:" <> signal <> ":getProjectIds")
      $ ProjectApiKeys.projectIdsByProjectApiKeys allApiKeys
  -- These are the public gRPC/HTTP endpoints, so a presented key names a project; an
  -- @at-project-id@ alone does only for 'Config.otlpKeylessProjectIds'. It used to for any project whose
  -- UUID was known. The Kafka path ('processBatchPipeline') applies the same rule.
  let keyless = keylessSet appCtx
      legacyIds = mapMaybe (parseKeylessId keyless . Just) atIds'
      allProjectIds = hashNub $ map snd (V.toList projectIdsAndKeys) <> legacyIds
  when (null allProjectIds) $ throwGrpc GrpcUnauthenticated "Invalid or missing project API key"
  Log.logTrace
    (label <> ": Authentication successful")
    (AE.object ["project_ids" AE..= map unUUIDId allProjectIds, "at_project_ids" AE..= atIds', "project_keys" AE..= V.toList allApiKeys, "metadata_auth" AE..= isJust metadataApiKey])

  projectCaches <- checkpoint (toAnnotation $ "processList:" <> signal <> ":getProjectCaches") $ fetchIngestCaches allProjectIds
  let routing = ProjectRouting (metadataApiKey >>= \key -> snd <$> find ((== key) . fst) projectIdsAndKeys) projectIdsAndKeys keyless
      !records = convert currentTime projectCaches routing

  Log.logTrace
    (label <> ": Converted resource " <> noun <> " to OtelLogs")
    (AE.object [countKey AE..= V.length records])

  unless (V.null records) do
    ingestOtelRecords appCtx projectCaches records >>= throwOnWriteFailure
    Log.logTrace
      (label <> ": Successfully inserted " <> noun <> " into database")
      (AE.object ["inserted_count" AE..= V.length records])


-- | Each distinct key in an export may cost a lookup, so one export can name only this many.
maxKeysPerRequest :: Int
maxKeysPerRequest = 64


-- | OTLP/HTTP (application/x-protobuf) ingestion — same processing pipeline
-- as the gRPC handlers, for SDK exporters that speak http/protobuf
-- (hs-opentelemetry's does) and self-hosted setups without a collector in
-- front. The x-api-key HTTP header plays the role of gRPC metadata auth.
httpTracesExport, httpLogsExport :: Logger -> AuthContext -> TracerProvider -> Maybe Text -> Maybe Text -> BS.ByteString -> IO (Either ServerError BS.ByteString)
httpTracesExport = httpExport "ExportTraceServiceRequest" rejectTraces processTraceRequest (TSF.resourceSpans . traverse . PTF.resource . PRF.attributes)
httpLogsExport = httpExport "ExportLogsServiceRequest" rejectLogs processLogsRequest (LSF.resourceLogs . traverse . PLF.resource . PRF.attributes)


-- | The sender is recorded on every resource as the collector records it ('placeRecords').
httpExport :: (Message req, Message res) => Text -> (req -> res) -> (Maybe Text -> req -> ATBackgroundCtx ()) -> ASetter' req [PC.KeyValue] -> Logger -> AuthContext -> TracerProvider -> Maybe Text -> Maybe Text -> BS.ByteString -> IO (Either ServerError BS.ByteString)
httpExport reqName reject process resourceAttrs appLogger appCtx tp keyM sender body =
  bracket (IngestBudget.reserveDecode appCtx.ingestBudget (BS.length body)) (`when` IngestBudget.releaseDecode appCtx.ingestBudget (BS.length body)) \case
    False -> Left err503{errBody = decodeBusy} <$ Metrics.bump Metrics.otlpDecodeBusyRejected [("transport", OA.toAttribute ("http" :: Text))]
    True -> case decodeMessage body of
      Left err -> pure $ Left err400{errBody = encodeUtf8 ("invalid " <> reqName <> " protobuf: " <> toText err)}
      Right req' ->
        let req = req' & resourceAttrs %~ (<> [defMessage & PCF.key .~ "monoscope.sender_ip" & PCF.value . PCF.stringValue .~ ip | Just ip <- [sender]])
         in Right . encodeMessage <$> withFreeTierGate appCtx keyM reject req (defMessage <$ runBackground appLogger appCtx tp (process keyM req))


-- | Shared body of the metadata-less Export handlers below: dispatch the signal's
-- processing in the background and answer with an empty success response. Those
-- handlers exist for direct calls from tests; the RpcHandler variants further down
-- carry the gRPC metadata api-key.
otlpExport :: Message res => (Maybe Text -> req -> ATBackgroundCtx ()) -> Logger -> AuthContext -> TracerProvider -> Proto req -> IO (Proto res)
otlpExport process appLogger appCtx tp (Proto req) = Proto defMessage <$ runBackground appLogger appCtx tp (process Nothing req)


traceServiceExport :: Logger -> AuthContext -> TracerProvider -> Proto TS.ExportTraceServiceRequest -> IO (Proto TS.ExportTraceServiceResponse)
traceServiceExport = otlpExport processTraceRequest


logsServiceExport :: Logger -> AuthContext -> TracerProvider -> Proto LS.ExportLogsServiceRequest -> IO (Proto LS.ExportLogsServiceResponse)
logsServiceExport = otlpExport processLogsRequest


-- | Process metrics request with optional API key from gRPC metadata (extracted for testing)
processMetricsRequest :: (Concurrent :> es, DB es, Eff.Reader AuthContext :> es, IOE :> es, Labeled "timefusion" Hasql.Hasql :> es, Log :> es, Sleep :> es, Time.Time :> es) => Maybe Text -> MS.ExportMetricsServiceRequest -> Eff es ()
processMetricsRequest metadataApiKey req = do
  Log.logTrace "Received metrics export request" AE.Null
  when (metricRequestHasOverflow req) $ throwGrpc GrpcInternal "OTLP metric count exceeds BIGINT maximum"

  currentTime <- Time.currentTime
  appCtx <- ask @AuthContext

  let !resourceMetrics = V.fromList $ req ^. PMF.resourceMetrics
      !projectKey = getMetricApiKey resourceMetrics

  -- Metadata API key first, then the resource attribute key, then a legacy sender's project id
  -- (see 'processSignalRequest').
  keyPidM <- asum <$> traverse ProjectApiKeys.getProjectIdByApiKey (maybeToList metadataApiKey <> maybeToList projectKey)
  case keyPidM <|> parseKeylessId (keylessSet appCtx) (getMetricAttributeValue "at-project-id" resourceMetrics) of
    Just pid -> do
      Log.logTrace
        "Metrics: Authentication successful"
        (AE.object ["project_id" AE..= unUUIDId pid, "project_key" AE..= projectKey, "metadata_auth" AE..= isJust metadataApiKey])

      !projectCaches <- fetchIngestCaches [pid]
      let !metricRecords = convertResourceMetricsToMetricRecords currentTime projectCaches pid resourceMetrics

      Log.logTrace
        "Metrics: Converted resource metrics to MetricRecords"
        (AE.object ["metric_count" AE..= length metricRecords])

      unless (null metricRecords) do
        records <- Telemetry.mintMetricIds <$> sampleMetrics projectCaches (V.fromList metricRecords)
        Telemetry.bulkInsertOtelMetrics appCtx.metricCatalogBuffer appCtx.timefusionWrite.pgTypes records >>= throwOnWriteFailure
        Log.logTrace
          "Metrics: Successfully inserted metrics into database"
          (AE.object ["inserted_count" AE..= V.length records])
    -- Return authentication error for gRPC requests with invalid or missing keys
    Nothing -> throwGrpc GrpcUnauthenticated "Invalid or missing project API key"


metricsServiceExport :: Logger -> AuthContext -> TracerProvider -> Proto MS.ExportMetricsServiceRequest -> IO (Proto MS.ExportMetricsServiceResponse)
metricsServiceExport = otlpExport processMetricsRequest


isAesonTextEmpty :: AE.ToJSON a => Maybe (AesonText a) -> Bool
isAesonTextEmpty = maybe True \(AesonText v) -> case AE.toJSON v of
  AE.Object o -> KEM.null o
  AE.Array arr -> V.null arr
  AE.String t -> T.null t
  AE.Null -> True
  _ -> False


-- | Answer an export with @reject req@ when the API key resolves to a capped project past its
-- daily limit, otherwise run @accept@. Cache-only (non-blocking): a cold cache accepts, and the
-- background path warms it and drops the slice there. Shared by the gRPC and HTTP exporters.
withFreeTierGate :: AuthContext -> Maybe Text -> (req -> res) -> req -> IO res -> IO res
withFreeTierGate appCtx keyM reject req accept = do
  exceeded <-
    isJust <$> runMaybeT do
      pid <- MaybeT . fmap (fmap fst . join) . Cache.lookup appCtx.projectKeyCache =<< hoistMaybe keyM
      guard . overFreeTierQuota =<< MaybeT (Cache.lookup appCtx.projectCache pid)
  if exceeded then reject req <$ Metrics.bump Metrics.freeTierBatchesDropped [] else accept


-- | OTLP partial-success rejection of all @n@ items of a capped project's export, with a message
-- the collector logs. Kept at OK (not RESOURCE_EXHAUSTED) so clients don't buffer and retry into
-- a burst at 00:00 UTC.
rejectAll :: (HasField p "errorMessage" Text, HasField res "partialSuccess" p, Message p, Message res) => ASetter' p Int64 -> Int -> res
rejectAll rejected n = defMessage & field @"partialSuccess" .~ (defMessage & rejected .~ fromIntegral n & field @"errorMessage" .~ Projects.freeTierExceededMessage)


-- | An OTLP export request and the items it carries: spans, log records or metrics.
class Message req => OtlpExport req where
  items :: req -> Int


instance OtlpExport TS.ExportTraceServiceRequest where
  items = lengthOf (TSF.resourceSpans . traverse . PTF.scopeSpans . traverse . PTF.spans . traverse)


instance OtlpExport LS.ExportLogsServiceRequest where
  items = lengthOf (LSF.resourceLogs . traverse . PLF.scopeLogs . traverse . PLF.logRecords . traverse)


instance OtlpExport MS.ExportMetricsServiceRequest where
  items = lengthOf (MSF.resourceMetrics . traverse . PMF.scopeMetrics . traverse . PMF.metrics . traverse)


rejectTraces :: TS.ExportTraceServiceRequest -> TS.ExportTraceServiceResponse
rejectTraces = rejectAll TSF.rejectedSpans . items


rejectLogs :: LS.ExportLogsServiceRequest -> LS.ExportLogsServiceResponse
rejectLogs = rejectAll LSF.rejectedLogRecords . items


rejectMetrics :: MS.ExportMetricsServiceRequest -> MS.ExportMetricsServiceResponse
rejectMetrics = rejectAll MSF.rejectedDataPoints . items


-- | Shared skeleton for the three OTLP export RpcHandlers: read metadata/api-key,
-- recv the request, and either reject (free-tier exceeded) with a per-signal
-- partialSuccess response or dispatch the per-signal processing in the background.
mkOtlpRpcHandler
  :: ( Input (Protobuf service meth) ~ Proto req
     , Message res
     , Output (Protobuf service meth) ~ Proto res
     , RequestMetadata (Protobuf service meth) ~ OtlpRequestMetadata
     , ResponseInitialMetadata (Protobuf service meth) ~ NoMetadata
     , ResponseTrailingMetadata (Protobuf service meth) ~ NoMetadata
     )
  => Logger
  -> AuthContext
  -> TracerProvider
  -> Text
  -> (req -> res)
  -> (Maybe Text -> req -> ATBackgroundCtx ())
  -> RpcHandler IO (Protobuf service meth)
mkOtlpRpcHandler appLogger appCtx tp label reject process = mkRpcHandler $ \call -> do
  metadata <- getRequestMetadata call
  Proto req <- recvFinalInput call
  res <- withFreeTierGate appCtx metadata.apiKey reject req $ defMessage <$ grpcRunBackground appLogger appCtx tp label (process metadata.apiKey req)
  sendFinalOutput call (Proto res, NoMetadata)


-- | Ceiling on one OTLP export, both as sent and as inflated, matching the bundled collector's
-- @max_recv_msg_size_mib: 16@. Enforced before the export is decoded or its key checked.
maxOtlpBytes :: Int64
maxOtlpBytes = 16 * 1024 * 1024


-- | 'def' with every call capped at 'maxOtlpBytes': the bytes read off the stream, and what a
-- compressed message inflates to (lazily, so a decompression bomb stops at the cap). The bytes
-- read are also reserved from the decode budget ('IngestBudget.reserveDecode') until the call ends.
-- Either cap, or a full budget, fails grapesy's inbound side, which can then no longer answer, so
-- the refusal is sent here as Trailers-Only: RESOURCE_EXHAUSTED for a cap, UNAVAILABLE for the
-- budget, the status OTLP exporters retry without a RetryInfo.

{- HLINT ignore otlpServerParams "Avoid lambda" -}
otlpServerParams :: IngestBudget.IngestBudget -> ServerParams
otlpServerParams budget =
  defaults
    { serverCompression = Compr.chooseFirst (capInflate <$> Compr.allSupportedCompression)
    , -- A selector applied in a lambda: neither record dot nor (.) can carry the field's rank-2 type.
      serverTopLevel = \h -> serverTopLevel defaults (capStream h)
    }
  where
    defaults = def @ServerParams
    refusing code msg = GrpcException{grpcError = code, grpcErrorMessage = Just msg, grpcErrorMetadata = [], grpcErrorDetails = Nothing}
    oversize = refusing GrpcResourceExhausted "OTLP export exceeds the 16 MiB limit"
    capInflate c = c{Compr.decompress = \bs -> let out = Compr.decompress c bs in bool out (impureThrow oversize) (LBS.length (LBS.take (maxOtlpBytes + 1) out) > maxOtlpBytes)}
    refusal e = find ((`elem` [GrpcResourceExhausted, GrpcUnavailable]) . (.grpcError)) $ mapMaybe (fromException @GrpcException) [e, maybe e (.clientDisconnectedException) (fromException @ClientDisconnected e)]
    capStream :: RequestHandler () -> RequestHandler ()
    capStream h unmask (Request o) respond = do
      seen <- newIORef 0
      let body = do
            chunk@(bytes, _) <- inpObjBody o
            unlessM (IngestBudget.reserveDecode budget (BS.length bytes)) (throwIO $ refusing GrpcUnavailable decodeBusy)
            n <- atomicModifyIORef' seen (\s -> (s + BS.length bytes, s + BS.length bytes))
            chunk <$ when (fromIntegral n > maxOtlpBytes) (throwIO oversize)
      handleJust refusal refuse (h unmask (Request o{inpObjBody = body}) respond) `finally` (IngestBudget.releaseDecode budget =<< readIORef seen)
      where
        refuse e = do
          let busy = e.grpcError == GrpcUnavailable
          Metrics.bump (bool Metrics.otlpOversizeRejected Metrics.otlpDecodeBusyRejected busy) [("transport", OA.toAttribute ("grpc" :: Text))]
          void $ tryAny $ respond $ responseNoBody status200 [("content-type", "application/grpc"), ("grpc-status", bool "8" "14" busy), ("grpc-message", foldMap encodeUtf8 e.grpcErrorMessage)]


decodeBusy :: IsString s => s
decodeBusy = "OTLP ingest is decoding too many exports at once; retry"


-- | Run a background task for gRPC handlers, catching exceptions to prevent server crash.
-- Transient DB errors were propagating up and crashing the entire process via waitAnyCancel.
-- Deliberately swallow & log: the OTLP collector treats no-response as retryable, so the
-- client will resend rather than seeing an INTERNAL status.
grpcRunBackground :: Logger -> AuthContext -> TracerProvider -> Text -> ATBackgroundCtx () -> IO ()
grpcRunBackground appLogger appCtx tp label task =
  tryAny (runBackground appLogger appCtx tp $ withSpanKind Server ("otlp.grpc." <> label) [("otlp.signal", OA.toAttribute label), ("rpc.system", "grpc")] (const task)) >>= \case
    Right _ -> pass
    Left e ->
      let kind = if isJust (fromException @Hasql.HasqlException e) then "hasql" else "other" :: Text
       in runLogT "monoscope" appLogger LogAttention
            $ LogBase.logAttention "GRPC_HANDLER_CAUGHT"
            $ AE.object
              [ "error_id" AE..= ("GRPC_HANDLER_CAUGHT" :: Text)
              , "handler" AE..= label
              , "kind" AE..= kind
              , "error" AE..= show @Text e
              ]


services :: Logger -> AuthContext -> TracerProvider -> [SomeRpcHandler IO]
services appLogger appCtx tp =
  fromMethods
    $ RawMethod
      ( mkOtlpRpcHandler appLogger appCtx tp "traces" rejectTraces processTraceRequest
          :: RpcHandler IO (Protobuf TS.TraceService "export")
      )
    $ RawMethod
      ( mkOtlpRpcHandler appLogger appCtx tp "logs" rejectLogs processLogsRequest
          :: RpcHandler IO (Protobuf LS.LogsService "export")
      )
    $ RawMethod
      ( mkOtlpRpcHandler appLogger appCtx tp "metrics" rejectMetrics processMetricsRequest
          :: RpcHandler IO (Protobuf MS.MetricsService "export")
      )
      NoMoreMethods


type instance RequestMetadata (Protobuf TS.TraceService "export") = OtlpRequestMetadata
type instance ResponseInitialMetadata (Protobuf TS.TraceService "export") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf TS.TraceService "export") = NoMetadata


type instance RequestMetadata (Protobuf LS.LogsService "export") = OtlpRequestMetadata
type instance ResponseInitialMetadata (Protobuf LS.LogsService "export") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf LS.LogsService "export") = NoMetadata


type instance RequestMetadata (Protobuf MS.MetricsService "export") = OtlpRequestMetadata
type instance ResponseInitialMetadata (Protobuf MS.MetricsService "export") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf MS.MetricsService "export") = NoMetadata
