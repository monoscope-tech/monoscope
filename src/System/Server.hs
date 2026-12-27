module System.Server (runMonoscope, publishedDefaults, mkServer, ShutdownPlan (..), awaitShutdown, drainExtraction, cancelAllConcurrently, hashedAssetMiddleware, otlpBodyLimit, clientDisconnects) where

import BackgroundJobs qualified
import Colourista.IO (blueMessage)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (Async, AsyncCancelled, async, cancel, mapConcurrently_, race, waitAnyCatch)
import Control.Concurrent.STM (check)
import Control.Exception.Safe qualified as Safe
import Data.Aeson qualified as AE
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Char8 qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive qualified as CI
import Data.HashMap.Strict qualified as HM
import Data.Pool as Pool (destroyAllResources)
import Data.Text qualified as T
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
import Data.Vector qualified as V
import Effectful
import Effectful.Concurrent (runConcurrent)
import Effectful.Fail (runFailIO)
import Effectful.Ki qualified as Ki
import Effectful.Time (runTime)
import GHC.Profiling (startHeapProfTimer, startProfTimer, stopHeapProfTimer, stopProfTimer)
import Kafka.Consumer qualified as KC
import Kafka.Producer qualified as KProd
import Kafka.Types qualified as KT
import Log (LogLevel (..), runLogT)
import Log qualified as LogBase
import Models.Apis.SchemaCatalog qualified as SchemaCatalog
import Models.Projects.ProjectApiKeys qualified as ProjectApiKeys
import Network.HTTP.Types (methodGet, methodHead, status200, status403, status404, status413, status500, statusCode)
import Network.HTTP.Types.Header (hCacheControl, hContentType, hVary)
import Network.Wai
import Network.Wai.Handler.Warp (InvalidRequest (ConnectionClosedByPeer), defaultSettings, defaultShouldDisplayException, runSettings, setGracefulShutdownTimeout, setHost, setOnException, setOnExceptionResponse, setPort)
import Network.Wai.Internal (Response (ResponseBuilder))
import Network.Wai.Log qualified as WaiLog
import Network.Wai.Middleware.Cors
import Network.Wai.Middleware.Gzip (GzipFiles (..), GzipSettings (..), defaultGzipSettings, gzip)
import Network.Wai.Middleware.RequestSizeLimit (defaultRequestSizeLimitSettings, requestSizeLimitMiddleware, setMaxLengthForRequest, setOnLengthExceeded)
import OpenTelemetry.Attributes qualified as OA
import OpenTelemetry.Context qualified as Context
import OpenTelemetry.Instrumentation.Wai (newOpenTelemetryWaiMiddleware, requestContext)
import OpenTelemetry.Trace (TracerProvider)
import OpenTelemetry.Trace.Core (SpanStatus (Ok), addAttributes, setStatus)
import Opentelemetry.OtlpServer qualified as OtlpServer
import Pages.BodyWrapper (frontendBuild)
import Pages.Replay (processReplayEvents, replayDeadLetters)
import Pkg.AdConversions qualified as AdConversions
import Pkg.DeriveUtils (addKeepaliveParams, staticAssetHashes, stripAssetHash)
import Pkg.ExtractionWorker qualified as ExtractionWorker
import Pkg.HostedActivation qualified as HostedActivation
import Pkg.LiveTail qualified as LiveTail
import Pkg.Metrics qualified as Metrics
import Pkg.Queue qualified as Queue
import ProcessMessage (processMessages)
import Relude
import Servant (FromHttpApiData (..))
import Servant qualified
import Servant.Server.Generic (genericServeTWithContext)
import System.Config (
  AuthContext (backgroundScope, config, extractionWorker, jobsPool, liveTail, pool, projectKeyCache, timefusionPgPool),
  DeploymentEnv (Dev),
  EnvConfig (..),
  getAppContext,
  hostedActivation,
 )
import System.Exit (ExitCode (ExitFailure))
import System.Logging qualified as Logging
import System.Posix.Process (exitImmediately)
import System.Posix.Signals (Handler (Catch), Signal, installHandler, sigINT, sigTERM, sigUSR2)
import System.TimeManager (TimeoutThread)
import System.Timeout (timeout)
import System.Tracing (NotInstrumented, inRootSpan, withSpan_)
import System.Types (ATBackgroundCtx, effToServantHandler, runBackground)
import Web.Auth qualified as Auth
import Web.OAuth qualified as OAuth
import Web.Routes qualified as Routes


runMonoscope :: TracerProvider -> IO ()
runMonoscope tp =
  Safe.bracket
    (getAppContext & runFailIO & runEff)
    (runEff . shutdownMonoscope)
    \env -> runEff . runTime . runConcurrent . Ki.runStructuredConcurrency $ Ki.scoped \backgroundScope -> do
      let baseURL = "http://localhost:" <> show env.config.port
      liftIO $ blueMessage $ "Starting Monoscope server on " <> baseURL
      let withLogger = Logging.makeLogger env.config.loggingDestination
      -- App-lifetime scope for fire-and-forget handler work (Slack/Twilio). The scope
      -- lives until shutdown, then ki reaps any still-running background fibers.
      envWithLiveTail <- liftIO (withLiveTailTransport env)
      withLogger \l -> do
        let published = publishedDefaults env.config
        for_ published \k -> runLogT "startup" l LogInfo $ LogBase.logAttention "Insecure default configuration: change it before exposing this deployment" (AE.object ["setting" AE..= k])
        when (env.config.environment /= Dev && not (null published))
          $ die
          $ toString
          $ "Refusing to start outside ENVIRONMENT=DEV with the published default "
          <> T.intercalate ", " published
          <> "; set your own values."
        -- Before serving: a pre-v1 git PAT no longer decrypts until it is re-sealed.
        retired <- liftIO (Safe.tryAny $ runBackground l env tp $ ProjectApiKeys.retireLegacyCtr $ encodeUtf8 env.config.apiKeyEncryptionSecretKey)
        runLogT "startup" l LogInfo case retired of
          Left e -> LogBase.logAttention "Legacy AES-CTR ciphertexts were not retired" (AE.object ["error" AE..= show @Text e])
          Right (keys, pats, left) -> (if left > 0 then LogBase.logAttention else LogBase.logInfo) "Legacy AES-CTR ciphertexts retired" (AE.object ["api_keys" AE..= keys, "git_pats" AE..= pats, "git_pats_unreadable" AE..= left])
        browserKey <- liftIO $ runBackground l env tp $ ProjectApiKeys.browserTelemetryKey env.config.telemetryApiKey
        runServer l envWithLiveTail{backgroundScope = Just backgroundScope, config = env.config{telemetryApiKey = browserKey}} tp


-- | Settings still on the values the quick-start compose publishes: with them anyone can forge
-- chart links and API keys, or sign in as sudo.
publishedDefaults :: EnvConfig -> [Text]
publishedDefaults cfg =
  [k | (k, True) <- [("API_KEY_ENCRYPTION_SECRET_KEY", cfg.apiKeyEncryptionSecretKey == "monoscope123456monoscope12345678"), ("BASIC_AUTH_PASSWORD", cfg.basicAuthEnabled && cfg.basicAuthPassword `elem` ["changeme", ""])]]


-- | One log shape for every Live Tail fiber.
--
-- Seven call sites wrote this by hand; the source name and level are decisions that should be
-- made once, not re-typed per fiber where they can quietly diverge.
liveTailLog :: LogBase.Logger -> Text -> AE.Value -> IO ()
liveTailLog lg msg = runLogT "live-tail" lg LogInfo . LogBase.logAttention msg


-- | A supervised Live Tail fiber: run @act@ on a tick, forever, surviving any exception.
--
-- The catch is the point. These fibers sit beside ingestion, and one that dies on a transient
-- database blip takes a feature down silently until the next deploy. Expressing "never exits"
-- once means it cannot be forgotten in the next fiber someone adds.
liveTailFiber :: LogBase.Logger -> Text -> Int -> IO () -> NotInstrumented (IO ())
liveTailFiber lg what intervalMs act =
  forever $ do
    Safe.handleAny (\(e :: SomeException) -> liveTailLog lg ("live_tail: " <> what <> " failed") (AE.object ["error" AE..= show @Text e])) act
    threadDelay (intervalMs * 1000)


-- | Record a Live Tail event inside its own span, so the counter carries an exemplar.
--
-- Metrics recorded outside a span get no trace link — silently, since nothing fails and the
-- counter still moves. 'runBackground' interprets the 'Tracing' effect but does not open a
-- span, so every fiber-side counter was landing without one: the chart would show a spike with
-- nothing to click through to.
--
-- Called only on ticks that have something to record, never per tick. The relay poller runs
-- four times a second and the cache refresher every two — a span each would be hundreds of
-- thousands of empty spans per pod per day, which is a cost we would be paying to describe
-- nothing happening. The events these wrap (overflow, rejected filters, decode failures) are
-- rare, so the baseline is zero and the exemplar exists exactly when someone wants to drill.
--
-- Levels are deliberately excluded. 'Metrics.liveTailCacheLoaded' records every tick and needs
-- no exemplar: nobody drills from "500 subscriptions loaded" into a trace.
liveTailEvent :: LogBase.Logger -> AuthContext -> TracerProvider -> Text -> ATBackgroundCtx () -> IO ()
liveTailEvent lg env tp name act = runBackground lg env tp (withSpan_ name [] act)


-- | Run @act@ at most once per @interval@, tracked by @ref@.
--
-- Extracted from two hand-rolled copies. The hazard it removes is specific: forgetting the
-- reset write turns a throttle into a busy loop, and nothing about the symptom points at the
-- missing line.
everyN :: NominalDiffTime -> IORef UTCTime -> IO () -> NotInstrumented (IO ())
everyN interval ref act = do
  now <- getCurrentTime
  prev <- readIORef ref
  when (diffUTCTime now prev >= interval) (writeIORef ref now >> act)


-- | Point Live Tail's @emit@ at the transport this deployment actually has.
--
-- 'System.Config.configToEnv' wires the local hub, which is right for a single process and
-- wrong the moment ingest and web are separate pods. Rebinding here rather than there is what
-- keeps a context built outside the server (tests, CLI, jobs) working without a broker.
withLiveTailTransport :: AuthContext -> IO AuthContext
withLiveTailTransport env = case env.liveTail.transport of
  LiveTail.KafkaTopic topic -> do
    producer <- Queue.getOrInitKafkaProducer env.config
    let emit e =
          void
            $ KProd.produceMessage
              producer
              KProd.ProducerRecord
                { KProd.prTopic = KT.TopicName topic
                , -- Keyed by subscription so one tail's rows keep their order within a
                  -- partition. Ordering across subscriptions is meaningless — they are
                  -- separate screens.
                  KProd.prKey = Just (encodeUtf8 e.subscriptionId.toText)
                , KProd.prPartition = KProd.UnassignedPartition
                , KProd.prValue = Just (toStrict (AE.encode e))
                , KProd.prHeaders = mempty
                }
    pure env{liveTail = env.liveTail{LiveTail.emit = emit}}
  LiveTail.PostgresRelay ->
    -- One insert per matched row would put a round trip on the ingest hot path, so the relay
    -- emit only buffers; `liveTailRelayFlusher` drains the buffer on a tick. A full buffer
    -- drops rather than blocks, for the same reason the per-browser queue does.
    pure env{liveTail = env.liveTail{LiveTail.emit = LiveTail.bufferForRelay env.liveTail.relayBuffer}}


-- | Reload the ingest pod's subscription cache, forever.
--
-- Runs wherever telemetry is processed. A failed refresh keeps the previous contents rather
-- than clearing them: subscriptions carry their own expiry, so a stale cache degrades to
-- "tails keep working until their lease would have lapsed anyway", while an emptied one would
-- black out every live tail in the fleet on a single transient query error.
liveTailCacheRefresher :: LogBase.Logger -> AuthContext -> TracerProvider -> NotInstrumented (IO ())
liveTailCacheRefresher appLogger env tp =
  liveTailFiber appLogger "subscription cache refresh" (LiveTail.cacheRefreshSecs * 1000) do
    rows <- runBackground appLogger env tp (LiveTail.activeSubscriptions LiveTail.maxCached)
    now <- getCurrentTime
    bad <- LiveTail.refreshSubCache env.liveTail.cache now rows
    -- A level, not an event: recorded every tick and outside a span on purpose.
    Metrics.recordMs Metrics.liveTailCacheLoaded (fromIntegral (length rows)) []
    unless (null bad) do
      -- The log is for us; the notice is for the person staring at a tail that will never
      -- produce another row. Without it the only symptom is silence, which reads as "nothing
      -- is happening" rather than "this stopped working".
      liveTailEvent appLogger env tp "live_tail.filters_rejected" do
        Metrics.count Metrics.liveTailCacheRejected (length bad) []
        LiveTail.noticeBrokenFilters env.liveTail bad
      liveTailLog appLogger "live_tail: stored filters no longer compile; those subscriptions will not match" (AE.object ["count" AE..= length bad])
    when (length rows >= LiveTail.maxCached)
      $ liveTailLog appLogger "live_tail: subscription cache hit its cap; some tails are not being matched" (AE.object ["cap" AE..= LiveTail.maxCached])


-- | Drain the buffered relay rows into Postgres, and sweep expired ones.
--
-- Runs on ingest pods. Batched on a tick rather than written per row: the alternative is a
-- database round trip inside the ingestion path, which is the one thing Live Tail is not
-- allowed to cost.
liveTailRelayFlusher :: LogBase.Logger -> AuthContext -> TracerProvider -> IO ()
liveTailRelayFlusher appLogger env tp =
  liveTailFiber appLogger "relay flush" LiveTail.relayPollMs do
    (pending, lost) <- LiveTail.takeRelayBuffer env.liveTail.relayBuffer
    -- Overflow means the writer fell behind ingest; the rows are gone either way, but going
    -- quietly is what makes it undiagnosable.
    when (lost > 0) do
      liveTailEvent appLogger env tp "live_tail.relay_overflow" $ Metrics.count Metrics.liveTailRelayDropped lost []
      liveTailLog appLogger "live_tail: relay buffer overflowed; those tails are missing rows" (AE.object ["dropped" AE..= lost])
    -- Guarded so an idle pod does not pay for an effect-stack setup every tick.
    unless (null pending) $ runBackground appLogger env tp (LiveTail.relayPublish pending)


-- | Poll the relay for rows addressed to this pod's connections.
--
-- Starts at the current end of the table, matching the Kafka consumer's @Latest@: a row
-- written before this pod held a connection is a row already missed, and replaying it would
-- show a "live" tail rows from minutes ago. Skips the query entirely while no connection is
-- open, so a pod nobody is tailing through costs nothing.
liveTailRelayPoller :: LogBase.Logger -> AuthContext -> TracerProvider -> IO ()
liveTailRelayPoller appLogger env tp = do
  watermark <- newIORef =<< runBackground appLogger env tp LiveTail.relayWatermark
  lastReap <- newIORef =<< getCurrentTime
  skewed <- newIORef (0 :: Int, 0 :: Int)
  lastReport <- newIORef =<< getCurrentTime
  liveTailFiber appLogger "relay poll" LiveTail.relayPollMs do
    idle <- LiveTail.hubIsEmpty env.liveTail.hub
    unless idle do
      seen <- readIORef watermark
      (results, next) <- runBackground appLogger env tp (LiveTail.relayDrain seen)
      writeIORef watermark next
      -- Same three-way handling as the Kafka consumer: a version skew is expected mid-deploy
      -- and someone else's to deliver, an undecodable row never is, and both are counted
      -- rather than silently skipped.
      for_ results \case
        LiveTail.Delivered e -> LiveTail.deliver env.liveTail.hub e
        LiveTail.VersionMismatch _ -> modifyIORef' skewed (first (+ 1))
        LiveTail.Undecodable _ -> modifyIORef' skewed (second (+ 1))
    reportSkew appLogger env tp skewed lastReport
    -- Any pod may reap; both deletes are idempotent and bounded by age. The subscription
    -- reaper rides the same timer rather than its own: it only reclaims space (expiry, not
    -- deletion, is what makes a subscription inactive), so its cadence does not matter — but
    -- without it running at all, live_tail_subscriptions grows for the life of the install.
    everyN (fromIntegral LiveTail.relayRetentionSecs) lastReap
      $ runBackground appLogger env tp (LiveTail.relayReap >> LiveTail.reapExpiredSubscriptions)


-- | Fan the side-topic into this pod's hub.
--
-- Every web pod needs every message, because a load balancer may put any browser's SSE
-- connection on any pod — hence a consumer group unique to this process rather than a shared
-- one, which would instead split the partitions between pods and deliver each row to exactly
-- one of them (the wrong pod, most of the time).
--
-- Starts at the latest offset and never commits: there is nothing here worth resuming. A row
-- a browser was not connected to receive is a row it has already missed, and replaying it on
-- reconnect would show a "live" tail rows from minutes ago.
liveTailConsumer :: LogBase.Logger -> AuthContext -> TracerProvider -> Text -> NotInstrumented (IO ())
liveTailConsumer appLogger env tp topic = do
  nonce <- T.take 8 . UUID.toText <$> UUID.nextRandom
  let props =
        KC.brokersList (map KC.BrokerAddress env.config.kafkaBrokers)
          <> KC.groupId (KC.ConsumerGroupId ("mono_live_tail_" <> nonce))
          <> KC.clientId (KC.ClientId ("mono-live-tail-" <> nonce))
          <> KC.noAutoCommit
          <> foldMap (uncurry KC.extraProp) (Queue.kafkaSaslExtraProps env.config)
          <> Queue.singlePoll
      sub = KC.topics [KT.TopicName topic] <> KC.offsetReset KC.Latest
  Safe.bracket (KC.newConsumer props sub) (either (const pass) (void . KC.closeConsumer)) \case
    Left e -> liveTailLog appLogger "live_tail: consumer failed to start" (AE.object ["error" AE..= show @Text e])
    Right c -> do
      -- Skew and corruption are counted, not logged per message: both fail for *every* message
      -- while they last, so a per-message line would be a flood proportional to ingest volume.
      -- The summary is what a human can act on — and silence here is what would turn a
      -- half-finished rolling deploy into an unexplained fleet-wide empty tail.
      skewed <- newIORef (0 :: Int, 0 :: Int) -- (version-mismatched, undecodable)
      lastReport <- newIORef =<< getCurrentTime
      forever do
        KC.pollMessage c (KT.Timeout 1000) >>= \case
          Left _ -> pass -- timeout or transient: the next poll retries
          Right rec -> forM_ (KC.crValue rec) \raw ->
            case LiveTail.decodeEnvelope raw of
              LiveTail.Delivered e -> LiveTail.deliver env.liveTail.hub e
              LiveTail.VersionMismatch _ -> modifyIORef' skewed (first (+ 1))
              LiveTail.Undecodable _ -> modifyIORef' skewed (second (+ 1))
        reportSkew appLogger env tp skewed lastReport


-- | Surface accumulated live-tail decode failures once a minute, then reset.
--
-- A version mismatch is expected mid-deploy and resolves itself; one that persists means a pod
-- is stuck on an old build and its users' tails are silently empty. Undecodable messages are
-- never expected at all.
reportSkew :: LogBase.Logger -> AuthContext -> TracerProvider -> IORef (Int, Int) -> IORef UTCTime -> NotInstrumented (IO ())
reportSkew appLogger env tp skewed lastReport = everyN 60 lastReport do
  (vers, bad) <- atomicModifyIORef' skewed ((0, 0),)
  when (vers > 0 || bad > 0) do
    -- Shared by the Kafka consumer and the relay poller, so both transports report a skew the
    -- same way. `reason` is bounded to these two values.
    liveTailEvent appLogger env tp "live_tail.decode_failed" do
      Metrics.count Metrics.liveTailDecodeFailed vers [("reason", OA.toAttribute ("skew" :: Text))]
      Metrics.count Metrics.liveTailDecodeFailed bad [("reason", OA.toAttribute ("undecodable" :: Text))]
    liveTailLog
      appLogger
      "live_tail: side-topic messages dropped; those tails are missing rows"
      (AE.object ["version_mismatched" AE..= vers, "undecodable" AE..= bad, "envelope_version" AE..= LiveTail.envelopeVersion])


-- | Serve @…/main.2c58501e.js@ from @…/main.js@ on disk — the read side of 'assetUrl',
-- against the same 'staticAssetHashes' the URL was rendered from.
--
-- The hash is verified rather than merely stripped. During a rolling deploy a request
-- for the new build's URL can land on a replica still holding the old file; answering
-- it with those bytes is what poisons the CDN for the whole (year-long) max-age, so a
-- replica that doesn't have the requested build must 404 instead. Paths that exist
-- verbatim — Vite's own hashed output, and the unhashed URLs the TS bundle falls back
-- to — are passed straight through.
-- | 413 for an OTLP/HTTP export (@/v1/*@) past 'OtlpServer.maxOtlpBytes', before the body is
-- buffered or its key checked. Other routes, e.g. multi-MB replay uploads, keep their own limits.
otlpBodyLimit :: Middleware
otlpBodyLimit =
  requestSizeLimitMiddleware
    $ defaultRequestSizeLimitSettings
    & setMaxLengthForRequest (\req -> pure $ fromIntegral OtlpServer.maxOtlpBytes <$ guard (take 1 (pathInfo req) == ["v1"]))
    & setOnLengthExceeded \_ _ _ respond -> do
      Metrics.bump Metrics.otlpOversizeRejected [("transport", OA.toAttribute ("http" :: Text))]
      respond $ responseLBS status413 [] "OTLP export exceeds the 16 MiB limit"


hashedAssetMiddleware :: Middleware
hashedAssetMiddleware app req respond
  | not ("public/" `T.isPrefixOf` path) || HM.member path staticAssetHashes = app req respond
  | Just (onDisk, claimed) <- stripAssetHash path =
      if HM.lookup onDisk staticAssetHashes == Just claimed
        then app req{pathInfo = T.splitOn "/" onDisk, rawPathInfo = encodeUtf8 $ "/" <> onDisk} respond
        else respond $ responseLBS status404 [] ""
  | otherwise = app req respond
  where
    path = T.intercalate "/" req.pathInfo


optionsMiddleware :: Middleware
optionsMiddleware app req respond =
  if requestMethod req == "OPTIONS"
    then
      respond
        $ responseLBS
          status200
          [ ("Access-Control-Allow-Origin", "*")
          , ("Access-Control-Allow-Methods", "GET,POST,PUT,DELETE,OPTIONS,PATCH,HEAD")
          , ("Access-Control-Allow-Headers", "*")
          ]
          ""
    else app req respond


-- | A client that leaves mid-response (navigation, a closed stream) is not a server failure. The request span
-- is marked Ok, which outranks the Error the tracing middleware sets next, and the exception still reaches
-- Warp: absorbing it would skip Warp's keep-alive bookkeeping ("keepAliveRef not filled").
clientDisconnects :: Middleware
clientDisconnects app req respond =
  app req respond `Safe.catch` \e -> do
    when (e == ConnectionClosedByPeer) $ traverse_ (`setStatus` Ok) (Context.lookupSpan =<< requestContext req)
    Safe.throwIO e


runServer :: IOE :> es => LogBase.Logger -> AuthContext -> TracerProvider -> Eff es ()
runServer appLogger env tp = do
  loggingMiddleware <- Logging.runLog (show env.config.environment) appLogger env.config.logLevel WaiLog.mkLogMiddleware
  let server = mkServer appLogger env tp
  -- Warp's request-handler threads can outlive `waitAnyCancel` and call
  -- onException after the bulk logger has shut down; swallow that.
  -- Warp's own filter drops client disconnects (ConnectionClosedByPeer, ECONNRESET) and async
  -- exceptions such as its per-connection TimeoutThread: logging them at attention buried real
  -- unhandled exceptions (2026-07-06 wedged node; ~1.3k "Client closed connection" a week).
  let onExc _ exception
        | not (defaultShouldDisplayException exception) = pass
        | otherwise = void $ Safe.tryAny $ runLogT "monoscope" appLogger LogAttention do
            LogBase.logAttention "Unhandled exception" (AE.object ["exception" AE..= show @String exception])
  let onExcResp _ = responseLBS status500 [("Content-Type", "text/html; charset=utf-8")] (Auth.errorPageHtml env.config 500)
  let warpSettings =
        defaultSettings
          & setPort env.config.port
          & setHost (fromString $ toString env.config.httpHost)
          & setGracefulShutdownTimeout (Just 30)
          & setOnException onExc
          & setOnExceptionResponse onExcResp
  let compressionSettings =
        defaultGzipSettings
          { gzipFiles = GzipCompress
          , gzipSizeThreshold = 860 -- Compress responses larger than 860 bytes
          , -- Never compress an SSE stream. The size threshold alone would hold the first 860
            -- bytes of a Live Tail response waiting to decide, and a compressor sitting on a
            -- connection whose whole purpose is to deliver a row the instant it exists is the
            -- one buffering hop no response header can opt out of.
            -- Prefix, not equality: a later edit that appends a charset to the content type
            -- would otherwise silently switch compression back on.
            gzipCheckMime = \mime -> not ("text/event-stream" `BS.isPrefixOf` mime) && defaultGzipSettings.gzipCheckMime mime
          }

  let corsPolicy =
        simpleCorsResourcePolicy
          { corsOrigins = Nothing -- allow all origins
          , corsMethods = ["GET", "POST", "PUT", "DELETE", "OPTIONS", "PATCH", "HEAD"]
          , corsRequestHeaders = ["*"] -- allow all headers
          , corsExposedHeaders = Nothing
          , corsMaxAge = Just 86400
          }
  otelWaiMw <- liftIO newOpenTelemetryWaiMiddleware
  let wrappedServer =
        optionsMiddleware
          . cors (const $ Just corsPolicy)
          . heartbeatMiddleware
          . gzip compressionSettings
          . otelWaiMw
          . clientDisconnects
          -- Behind the proxy the span's peer is the proxy; ingest reads the client from these ('deriveClientAddress').
          . (\app req respond -> traverse_ (\sp -> addAttributes sp $ HM.fromList [("http.request.header." <> decodeUtf8 (CI.foldedCase k), OA.toAttribute ([decodeUtf8 v] :: [Text])) | (k, v) <- requestHeaders req, k `elem` ["x-forwarded-for", "x-real-ip", "cf-connecting-ip"]]) (Context.lookupSpan =<< requestContext req) >> app req respond)
          -- . loggingMiddleware
          . otlpBodyLimit
          . AdConversions.attributionMiddleware
          . hashedAssetMiddleware
          . (\app req respond -> app req (respond . mapResponseHeaders (("X-Monoscope-Build", encodeUtf8 frontendBuild) :)))
          $ server
  let bgJobWorker = BackgroundJobs.jobsWorkerInitWithTools appLogger env tp (Just Routes.mcpProjectTools)
      effectiveReplayBatch =
        if env.config.replayBatchSize == 0
          then max 1 (env.config.messagesPerPubsubPullBatch `div` 2)
          else env.config.replayBatchSize
  let logAt = logException (show env.config.environment) appLogger env.config.logLevel
      logExc = logAt LogAttention
  -- Extraction worker shard fibers. Each shard runs `processEagerBatch` per
  -- batch inside its own `runBackground` effect stack. The error-decay fiber
  -- owns propagateMergedCounts/updateOccurrenceCounts on a 1-minute tick.
  let runEager batch shard = void $ inRootSpan tp "eager-batch" $ runBackground appLogger env tp $ BackgroundJobs.processEagerBatch batch shard
  let shardsIndexed = zip [0 :: Int ..] (V.toList env.extractionWorker.shards)
  let fiber = supervise logExc
  -- Per-instance buffer drainers: the extraction / schema-learning pipeline
  -- flushes the spans THIS instance ingested, so it must run anywhere ingestion
  -- runs — including CONSUMER_ONLY replicas (schema learning powers stats/facets).
  let extractionFibers =
        [ fiber ("extraction-worker-" <> show i) $ ExtractionWorker.runShardWorker (logExc ("extraction-worker-" <> show i)) runEager shard
        | (i, shard) <- shardsIndexed
        ]
          <> [fiber ("drain-flusher-" <> show i) $ BackgroundJobs.runDrainFlusher appLogger env tp shard | (i, shard) <- shardsIndexed]
          <> [fiber ("rehydration-worker-" <> show i) $ ExtractionWorker.runRehydrationWorker (logExc ("rehydration-worker-" <> show i)) shard | (i, shard) <- shardsIndexed]
      schemaFibers =
        [ fiber "drain-age-flush" $ BackgroundJobs.runDrainAgeFlushTimer appLogger env
        , fiber "schema-flusher" $ void $ BackgroundJobs.runSchemaFlusherFiber appLogger env tp
        ]
  -- Global periodic-job timers operating on shared DB state — single-owner,
  -- so they belong with the main server and are skipped on CONSUMER_ONLY replicas.
  let jobFibers =
        [ fiber "error-decay" $ BackgroundJobs.runErrorDecayFiber appLogger env tp
        , fiber "session-backfill" $ BackgroundJobs.runSessionBackfillTimer appLogger env tp
        ]
          <> [ fiber "hosted-activation" $ forever do
                 result <- Safe.tryAny $ timeout (10 * 60_000_000) $ runBackground appLogger env tp HostedActivation.refresh
                 case result of
                   Right (Just ()) -> pass
                   _ -> logExc "hosted-activation" "activation refresh failed or timed out"
                 threadDelay (15 * 60_000_000)
             | hostedActivation env.config
             ]
  let consumerOnly = env.config.consumerOnly -- CONSUMER_ONLY: queue consumers + schema-learning workers; skip Warp/gRPC/odd-jobs/global-timers
  -- Live Tail splits across two roles, and one process can hold both. Matching needs the
  -- subscription cache wherever telemetry is processed; delivery needs the side-topic
  -- consumer wherever a browser can connect.
  --
  -- The cache and the relay writer are deliberately __unconditional__. They used to be gated
  -- on @enableKafkaService || enablePubsubService || enableOtlpGrpcService@, which is a guess
  -- at "does this process ingest?" — and it is wrong for OTLP-over-HTTP, which arrives on the
  -- ordinary web listener with none of those flags set. A pod that ingests without a refreshed
  -- cache matches every record against an empty subscription list, so the tail reports @live@
  -- and stays empty forever. This is the same lesson as 'LiveTail.Transport': the failure was
  -- never the cost of running the fiber, it was inferring the topology. An idle cache refresh
  -- is one indexed query every 'cacheRefreshSecs' returning nothing, and the relay flusher on
  -- an empty buffer does no work at all.
      liveTailKafkaTopic = case env.liveTail.transport of LiveTail.KafkaTopic t -> Just t; LiveTail.PostgresRelay -> Nothing
      liveTailRelay = env.liveTail.transport == LiveTail.PostgresRelay
  -- Always accept hand-offs: every ingesting instance (incl. CONSUMER_ONLY) feeds its extraction worker.
  liftIO $ atomically $ writeTVar env.extractionWorker.lifecycle ExtractionWorker.Accepting
  -- Runtime profiling switch: SIGUSR2 toggles both the CPU sampling windows
  -- and the heap-census timer without a restart (`docker kill -s USR2 <ctr>`).
  -- Starts DISABLED — the RTS timers from GHCRTS (-p, -hc -i60) are stopped at
  -- boot and armed on the first SIGUSR2 after deployment. A no-op in vanilla
  -- dev builds (rts_isProfiled = 0).
  profilingOn <- liftIO $ newTVarIO False
  when (rtsIsProfiled /= 0) $ liftIO $ stopProfTimer >> stopHeapProfTimer
  void
    $ liftIO
    $ installHandler
      sigUSR2
      ( Catch do
          nowOn <- atomically $ modifyTVar' profilingOn not >> readTVar profilingOn
          if nowOn then startHeapProfTimer else stopProfTimer >> stopHeapProfTimer
          logExc "profiling" $ if nowOn then "enabled via SIGUSR2" else "disabled via SIGUSR2"
      )
      Nothing
  let services =
        catMaybes
          $ [ -- intentionally unsupervised: Warp crash triggers waitAnyCancel → process exit.
              -- The exception is logged here because `awaitShutdown` discards fiber results,
              -- so an unlogged Warp death is a silent crash-loop (2026-08-04 incident: healthy
              -- replicas dropped their listener every ~10-50min with nothing in the logs).
              guard (not consumerOnly) $> ((runSettings warpSettings wrappedServer >> logExc "warp" "runSettings returned cleanly") `Safe.withException` \(e :: SomeException) -> unless (isJust $ Safe.fromException @AsyncCancelled e) (logExc "warp" ("runSettings threw: " <> show e)))
            , guard env.config.enablePubsubService $> fiber "pubsub" (Queue.pubsubService appLogger env tp env.config.requestPubsubTopics processMessages)
            , guard (not consumerOnly && env.config.enableBackgroundJobs) $> fiber "background-jobs" bgJobWorker
            , guard (not consumerOnly && env.config.enableOtlpGrpcService) $> fiber "otlp-grpc" (OtlpServer.runServer appLogger env tp)
            , -- TWO identical ingest consumers per node, on purpose (commit 4ee5350a, "Extra
              -- kafka processor fiber per node"): they join the same consumer group, so the
              -- broker splits the partitions between them and the node gets a second
              -- independent poll/decode/insert pipeline. Not a copy-paste — deleting either
              -- line halves this node's ingest throughput.
              guard (env.config.enableKafkaService && not (any T.null env.config.kafkaTopics)) $> fiber "kafka" (Queue.kafkaService appLogger env tp Queue.KafkaPrimary "ingest" (Queue.retried env.config.kafkaDeadLetterTopic) env.config.kafkaTopics env.config.messagesPerPubsubPullBatch OtlpServer.processList)
            , guard (env.config.enableKafkaService && not (any T.null env.config.kafkaTopics)) $> fiber "kafka" (Queue.kafkaService appLogger env tp Queue.KafkaPrimary "ingest" (Queue.retried env.config.kafkaDeadLetterTopic) env.config.kafkaTopics env.config.messagesPerPubsubPullBatch OtlpServer.processList)
            , -- Small batch: DLQ replay is a retry carousel, not steady-state ingest;
              -- a poison-heavy batch should not stall a large offset window.
              guard (env.config.enableKafkaService && env.config.enableKafkaDeadLetterService && not (T.null env.config.kafkaDeadLetterTopic)) $> fiber "kafka-dlq" (Queue.kafkaService appLogger env tp Queue.KafkaDlqReplay "dlq" (Queue.retried env.config.kafkaDeadLetterTopic) (map fst (Queue.retryTiers env.config.kafkaDeadLetterTopic)) 1000 OtlpServer.processList)
            , guard env.config.enableReplayService $> fiber "kafka-replay" (Queue.kafkaService appLogger env tp Queue.KafkaPrimary "replay" (replayDeadLetters env.config) env.config.rrwebTopics effectiveReplayBatch processReplayEvents)
            , guard env.config.enableReplayService $> fiber "kafka-replay-retry" (Queue.kafkaService appLogger env tp Queue.KafkaDlqReplay "replay_retry" (replayDeadLetters env.config) (map fst (Queue.retryTiers env.config.rrwebRetryTopic)) effectiveReplayBatch processReplayEvents)
            , guard (rtsIsProfiled /= 0) $> fiber "cpu-profiler" (cpuProfileCycler profilingOn)
            , -- Matching happens wherever telemetry lands, and every process is a place telemetry
              -- can land — OTLP/HTTP needs no ingest flag at all. Unconditional beats guessing.
              Just $ fiber "live-tail-cache" (liveTailCacheRefresher appLogger env tp)
            , -- Every process resolves keys, so every process hears of another's revocation.
              Just $ fiber "api-key-invalidation" (ProjectApiKeys.listenKeyInvalidations (addKeepaliveParams $ encodeUtf8 env.config.databaseUrl) env.projectKeyCache)
            , -- Relay writer follows ingest, reader follows HTTP; both are no-ops on the Kafka
              -- transport, which carries the rows itself. Neither is gated on a role: the writer
              -- flushes an empty buffer for free, and the reader skips its query outright while
              -- this pod's hub has no connections ('hubIsEmpty').
              guard liveTailRelay $> fiber "live-tail-relay-write" (liveTailRelayFlusher appLogger env tp)
            , guard liveTailRelay $> fiber "live-tail-relay-read" (liveTailRelayPoller appLogger env tp)
            , -- Delivery happens wherever the browser lands, so the consumer follows HTTP. Kafka
              -- transport only: with the local hub, publish and deliver are already the same
              -- process and a consumer would deliver a second copy of every row.
              [ fiber "live-tail-consumer" (liveTailConsumer appLogger env tp t)
              | not consumerOnly
              , Just t <- [liveTailKafkaTopic]
              ]
                & listToMaybe
            , guard (isJust env.config.impactReviewWorkspaceMaintenance) $> fiber "workspace-maintenance" (BackgroundJobs.runWorkspaceMaintenanceTimer appLogger env tp)
            , guard (isJust env.config.impactReviewAgent && not consumerOnly) $> fiber "review-worker-heartbeat" (BackgroundJobs.runReviewWorkerHeartbeat appLogger env tp)
            ]
          <> fmap Just schemaFibers
          <> (if consumerOnly then [] else fmap Just jobFibers)
  -- The hard-exit watchdog calls exitImmediately (_exit), which under ghcid
  -- (`make live-reload`) would kill the whole `cabal repl` process on every
  -- reload's interrupt-driven teardown. Only arm it in deployed envs.
  liftIO $ awaitShutdown (`logAt` "shutdown") (env.config.environment /= Dev) ShutdownPlan{services, workers = extractionFibers, drainWorkers = drainExtraction appLogger env tp}


-- | Wall-clock budget for tearing every service fiber down once shutdown
-- begins. A backstop only: a well-behaved fiber dies on the first
-- AsyncCancelled, so this caps the wait when one is wedged (uninterruptible
-- librdkafka poll, Warp mid-drain) and guarantees the process eventually exits.
shutdownDeadlineUs :: Int
shutdownDeadlineUs = 15_000_000


-- | Hard backstop from the moment shutdown begins to a guaranteed process exit.
-- Generous enough for a normal graceful drain (buffer flush + pool close, ~20-25s)
-- but bounded so a wedged fiber reap / kafka-producer close / pool destroy can't
-- leave a zombie — a live process whose Warp socket is already closed still holds
-- its swarm VIP slot and black-holes 1/N of traffic (2026-07-06 incident).
hardExitDeadlineUs :: Int
hardExitDeadlineUs = 40_000_000


-- | Services stop before extraction drains; workers stop after it.
type ShutdownPlan :: (Type -> Type) -> Type -> Type
data ShutdownPlan f a = ShutdownPlan
  { services :: [f a]
  , workers :: [f a]
  , drainWorkers :: IO ()
  }


-- | Block until either a service fiber exits on its own or we receive
-- SIGINT/SIGTERM, then stop services, drain extraction, and stop workers.
-- Replaces async's @waitAnyCancel@,
-- whose @mapM_ cancel@ cancels sequentially and blocks on each fiber's death
-- before signalling the next — so one slow fiber (Warp's graceful drain, a
-- stuck poll) kept every other fiber alive, which is why Ctrl-C left the kafka
-- workers retrying dead-DB writes instead of exiting. Catching SIGTERM also lets
-- @docker stop@/k8s drain gracefully (flush buffers, close pools) rather than
-- SIGKILL-dropping in-flight data.
--
-- The cancellation step runs in 'finally', not sequenced after the 'race':
-- an exception landing on this thread while blocked in 'race' (e.g. ghcid's
-- interrupt-then-reload on `make live-reload`, which throws 'UserInterrupt'
-- into the running `:run Start.startApp`) used to skip straight past
-- 'cancelAllConcurrently', leaking every fiber — including the OTLP gRPC
-- listener — as an orphaned thread with its socket still bound. The next
-- reload's `otlp-grpc` fiber then failed to bind port 4317 ("Address already
-- in use") and, being wrapped in 'supervise', retried that failure forever.
awaitShutdown :: (LogLevel -> Text -> IO ()) -> Bool -> ShutdownPlan IO a -> IO ()
awaitShutdown logEnd hardExit plan = do
  owned <- newIORef ShutdownPlan{services = [], workers = [], drainWorkers = plan.drainWorkers}
  stop <- newEmptyMVar
  -- Arm the hard-exit watchdog the instant shutdown starts (a fiber died or a
  -- signal arrived). It outlives the fiber reap and 'shutdownMonoscope' cleanup
  -- that run after this returns, so even if one of those wedges the process still
  -- dies and Swarm gets a clean restart instead of a black-holing zombie.
  -- Skipped under ghcid/dev ('hardExit' False): 'exitImmediately' is _exit and
  -- would kill the shared 'cabal repl' process on every reload's teardown.
  let teardown = do
        running <- readIORef owned
        when hardExit $ void $ forkIO $ threadDelay hardExitDeadlineUs >> exitImmediately (ExitFailure 1)
        (cancelAllConcurrently shutdownDeadlineUs running.services >> running.drainWorkers)
          `Safe.finally` cancelAllConcurrently shutdownDeadlineUs running.workers
  -- Say WHY we are shutting down: signal vs a service fiber ending (and how it
  -- ended). Fiber results are otherwise discarded, which made crashes invisible.
  -- tryAsync (not try): an ASYNC exception landing on this thread — e.g. a ki
  -- background-scope child dying — is otherwise never logged, because the rethrow
  -- races the hard-exit watchdog while the ki scope reap blocks on a wedged
  -- librdkafka fiber, so the process dies before the RTS can print it
  -- (2026-08-05 silent crash-loop).
  Safe.bracket
    (forM ([sigINT, sigTERM] :: [Signal]) \s -> (s,) <$> installHandler s (Catch (void $ tryPutMVar stop ())) Nothing)
    (traverse_ \(s, previous) -> void $ installHandler s previous Nothing)
    \_ -> Safe.mask \restore ->
      ( do
          -- Fork and registration share the mask; children run in the caller's
          -- original masking state. Teardown owns even a partially started plan.
          let launch actions retain = for_ actions \action -> do
                child <- async (restore action)
                modifyIORef' owned (retain child)
          launch plan.workers (\child running -> running{workers = child : running.workers})
          launch plan.services (\child running -> running{services = child : running.services})
          running <- readIORef owned
          Safe.tryAsync (restore $ race (takeMVar stop) (waitAnyCatch $ running.services <> running.workers)) >>= \case
            Left (e :: SomeException) -> logEnd LogAttention ("shutdown thread killed by: " <> show e) >> Safe.throwIO e
            -- Every deploy and scale-down sends SIGTERM: routine, so it must not file an issue.
            Right (Left ()) -> logEnd LogInfo "SIGINT/SIGTERM received; shutting down"
            Right (Right (_, Right _)) -> logEnd LogAttention "a service fiber exited cleanly; shutting down"
            Right (Right (_, Left e)) -> logEnd LogAttention ("a service fiber died: " <> show e <> "; shutting down")
      )
        `Safe.finally` teardown


-- | Cancel every fiber CONCURRENTLY (vs async's sequential @mapM_ cancel@),
-- bounded by @deadlineUs@ so a fiber that refuses to die can't hang shutdown.
cancelAllConcurrently :: Int -> [Async a] -> IO ()
cancelAllConcurrently deadlineUs asyncs = void $ timeout deadlineUs $ mapConcurrently_ cancel asyncs


instance FromHttpApiData ByteString where
  parseUrlPiece = Right . encodeUtf8


mkServer :: LogBase.Logger -> AuthContext -> TracerProvider -> Servant.Application
mkServer logger env tp =
  privateByDefault
    . errorsAsPages env
    . agentChangesRefused
    . OAuth.mcpRelay env
    $ genericServeTWithContext
      (effToServantHandler env logger tp)
      -- OTLP/HTTP handlers injected here: Routes can't import OtlpServer
      -- (proto-lens orphan IsLabel instances clash with generic-lens #labels)
      (Routes.server env.config.trustedProxyCidrs (OtlpServer.httpTracesExport logger env tp) (OtlpServer.httpLogsExport logger env tp) OtlpServer.collectUsageReport \pid run -> runBackground logger env tp $ BackgroundJobs.processBackgroundJobWithTools (Just Routes.mcpProjectTools) env $ BackgroundJobs.RunConversation pid run)
      (Routes.genAuthServerContext logger env)


-- | A response that names no cache policy is private: a session page reached under an asset-like
-- path (@…/services/x.css@) must never land in an edge cache keyed by extension. Static assets
-- and handlers that set their own Cache-Control keep it.
--
-- Pages may be framed only by Monoscope itself, or another site could overlay a signed-in (or
-- basic-auth) page and steer its clicks. Public share links and status pages stay embeddable.
-- Every response refuses MIME sniffing and keeps full URLs (project ids, query strings) out of
-- cross-origin Referer headers.
privateByDefault :: Middleware
privateByDefault app req respond = app req $ respond . mapResponseHeaders policy
  where
    section = take 1 req.pathInfo
    policy hs =
      setIfAbsent "X-Content-Type-Options" "nosniff"
        . setIfAbsent "Referrer-Policy" "strict-origin-when-cross-origin"
        . (if section `elem` [["public"], ["share"], ["status"]] then id else setIfAbsent "Content-Security-Policy" "frame-ancestors 'self'" . setIfAbsent "X-Frame-Options" "SAMEORIGIN")
        $ if section == ["public"] || any ((== hCacheControl) . fst) hs then hs else (hCacheControl, "private, no-store") : (hVary, "Cookie, Authorization") : hs
    setIfAbsent k v hs = if any ((== k) . fst) hs then hs else (k, v) : hs


-- | A handler's bare @throwError err403@ has no body, which a browser opening the address shows as a
-- blank page. Such a request gets the error page instead; htmx, scripts and API clients keep the bare status.
errorsAsPages :: AuthContext -> Middleware
errorsAsPages env app req respond
  | req.requestMethod == methodGet && "text/html" `BS.isPrefixOf` header "Accept" && BS.null (header "HX-Request") = app req \case
      ResponseBuilder status hs body
        | statusCode status >= 400 && LBS.null (toLazyByteString body) ->
            respond $ responseLBS status ((hContentType, "text/html; charset=utf-8") : filter ((/= hContentType) . fst) hs) $ Auth.errorPageHtml env.config $ statusCode status
      response -> respond response
  | otherwise = app req respond
  where
    header name = maybe "" snd $ find ((== name) . fst) req.requestHeaders


-- | The tab marks requests its assistant's click or fill starts (ai-browser-call.ts). They may only read:
-- a page control has no review class, so changes go through catalogued operations, which authorize each.
agentChangesRefused :: Middleware
agentChangesRefused app req respond
  | req.requestMethod `notElem` [methodGet, methodHead] && any ((== "X-Monoscope-Agent") . fst) req.requestHeaders =
      respond $ responseLBS status403 [] "Changes made through the page need the person's own click."
  | otherwise = app req respond


-- | Called while extraction workers and their pools are still alive.
drainExtraction :: LogBase.Logger -> AuthContext -> TracerProvider -> IO ()
drainExtraction logger env tp = do
  let logEnd = logException (show env.config.environment) logger env.config.logLevel LogAttention "shutdown"
      worker = env.extractionWorker
      wait = atomically $ ExtractionWorker.allQueuesDrained worker >>= check
      within label budget action = MaybeT do
        result <- timeout budget action
        when (isNothing result) $ logEnd ("extraction drain timed out in " <> label)
        pure result
  atomically $ writeTVar worker.lifecycle ExtractionWorker.Draining
  void $ runMaybeT do
    within "Draining" 5_000_000 wait
    within "Flushing" 2_500_000 do
      now <- getCurrentTime
      ExtractionWorker.forceFlushAllBuffers worker now
      wait
    within "Persisting" 2_500_000
      $ when env.config.enableSchemaLearning
      $ runBackground logger env tp
      $ for_ worker.shards
      $ void
      . SchemaCatalog.flushDirty
      . (.schemaState)


shutdownMonoscope :: AuthContext -> Eff '[IOE] ()
shutdownMonoscope env =
  liftIO $ do
    Queue.closeSharedKafkaProducer
    Pool.destroyAllResources env.pool
    Pool.destroyAllResources env.jobsPool
    Pool.destroyAllResources env.timefusionPgPool


-- | Non-zero iff the binary was built the profiling way (production Dockerfile:
-- @profiling-detail: late@). Vanilla dev builds return 0, so the cpu-profiler
-- fiber never starts locally.
foreign import ccall unsafe "rts_isProfiled" rtsIsProfiled :: Int


-- | Duty-cycled always-on CPU profiling, mirroring timefusion's rolling 60s
-- pprof windows. The RTS time profiler (+RTS -p, from the image's GHCRTS)
-- streams cost-centre samples into the eventlog; sampling continuously would
-- grow it by GBs/day, so run a 60s window every 15 min. Heap censuses
-- (-hc -i60) are independent of this timer and stay on continuously.
-- Parks while the SIGUSR2 kill switch is off (a mid-window disable stops
-- samples immediately via the handler's stopProfTimer; the parked check here
-- just prevents new windows). Analyze off-host: hs-speedscope (CPU),
-- eventlog2html (heap).
cpuProfileCycler :: TVar Bool -> NotInstrumented (IO ())
cpuProfileCycler enabled = forever do
  atomically $ check =<< readTVar enabled
  startProfTimer
  threadDelay 60_000_000
  stopProfTimer
  threadDelay (14 * 60_000_000)


logException :: Text -> LogBase.Logger -> LogLevel -> LogLevel -> Text -> Text -> IO ()
logException envTxt logger logLevel level name msg =
  runLogT envTxt logger logLevel
    $ LogBase.logMessage level ("Service thread " <> name) (AE.toJSON msg)


-- | Supervisor: restarts on crash with 1s delay. Rethrows async exceptions for
-- shutdown, except `TimeoutThread` (per-HTTP-op timeout, not a shutdown signal).
supervise :: (Text -> Text -> IO ()) -> Text -> IO () -> NotInstrumented (IO ())
supervise logExc name action = forever $ do
  Safe.tryAsync action >>= \case
    Right () -> logExc name "exited cleanly, restarting"
    Left e
      | Just (_ :: TimeoutThread) <- Safe.fromException e -> logExc name ("recoverable timeout: " <> show @Text e)
      | Safe.isAsyncException e -> Safe.throwIO e
      | otherwise -> logExc name ("crashed: " <> show @Text e)
  threadDelay 1_000_000


heartbeatMiddleware :: Middleware
heartbeatMiddleware app req sendResponse =
  case rawPathInfo req of
    "/heartbeat" ->
      if getVerb
        then heartbeat
        else app req sendResponse
    _ -> app req sendResponse
  where
    getVerb = (requestMethod req == methodGet) || (requestMethod req == methodHead)
    heartbeat = sendResponse $ responseLBS status200 [("Content-Type", "text/plain")] "Ok"
