module System.LoggingSpec (spec) where

import Control.Lens ((.~))
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.Effectful.Notify qualified as Notify
import Data.Effectful.Wreq qualified as HTTP
import Effectful (Eff, IOE, runEff, type (:>))
import Effectful.Dispatch.Dynamic (interpose, send)
import Effectful.Reader.Static qualified as Reader
import Log (LogLevel (..), LogMessage (..), mkLogger)
import Log.Internal.Logger (Logger (..), loggerWaitForWrite)
import Network.HTTP.Types (status429)
import Network.Wreq qualified as Wreq
import OpenTelemetry.Context qualified as Context
import OpenTelemetry.Context.ThreadLocal qualified as Context
import OpenTelemetry.Trace.Core qualified as Trace
import OpenTelemetry.Trace.Id qualified as TraceId
import Pkg.TestUtils
import System.Config qualified as Config
import System.Logging qualified as Logging


spec :: Spec
spec = describe "System.Logging" do
  it "tags a message with the trace and span it was logged in, whichever API logged it" do
    seen <- newIORef []
    logger <- Logging.tolerantLogger <$> mkLogger "capture" (\m -> modifyIORef' seen (m :))
    let write = loggerWriteMessage logger (LogMessage "c" [] frozenTime LogInfo "m" (AE.object ["k" AE..= ("v" :: Text)]))
        ids d = (,) <$> KM.lookup "trace_id" d <*> KM.lookup "span_id" d
        hex enc = AE.String . decodeUtf8 . enc TraceId.Base16
    write
    -- Attached the way 'System.Tracing.runTracing' attaches every span.
    provider <- Trace.createTracerProvider [] Trace.emptyTracerProviderOptions
    ctx <- Context.getContext
    sp <- Trace.createSpan (Trace.makeTracer provider "test" Trace.tracerOptions) ctx "logs" Trace.defaultSpanArguments
    Context.adjustContext (Context.insertSpan sp) >> write >> Context.adjustContext (const ctx)
    expected <- Trace.getSpanContext sp <&> \c -> (hex TraceId.traceIdBaseEncodedByteString c.traceId, hex TraceId.spanIdBaseEncodedByteString c.spanId)
    loggerWaitForWrite logger
    map (\m -> case m.lmData of AE.Object d -> (KM.lookup "k" d, ids d); _ -> (Nothing, Nothing))
      . reverse
      <$> readIORef seen
      `shouldReturn` [(Just "v", Nothing), (Just "v", Just expected)]

  it "keeps a non-object payload under data, and a warning in the warn domain" do
    seen <- newIORef []
    logger <- Logging.tolerantLogger <$> mkLogger "capture" (\m -> modifyIORef' seen (m :))
    runEff $ Logging.runLog "test" logger LogTrace (Logging.logInfo "tuple" ("a" :: Text, 1 :: Int) >> Logging.logWarn "careful" ())
    loggerWaitForWrite logger
    map (\m -> (m.lmDomain, m.lmData))
      . reverse
      <$> readIORef seen
      `shouldReturn` [([], AE.object ["data" AE..= ("a" :: Text, 1 :: Int)]), (["warn"], AE.object ["data" AE..= ([] :: [Int])])]

  it "Slack delivery rate limited is logged as a warning" do
    seen <- newIORef []
    requests <- newIORef []
    logger <- Logging.tolerantLogger <$> mkLogger "capture" (\m -> modifyIORef' seen (m :))
    let rateLimitedHTTP :: forall x es. IOE :> es => Eff (HTTP.HTTP ': es) x -> Eff es x
        rateLimitedHTTP action =
          HTTP.runHTTPRecord requests $ interpose @HTTP.HTTP (\_ request -> case request of
            HTTP.PostWith options url body ->
              send (HTTP.PostWith options url body) <&> \response ->
                response & Wreq.responseStatus .~ status429 & Wreq.responseHeaders .~ [("Retry-After", "5")]
            _ -> send @HTTP.HTTP (coerce request)) action
        authContext = Config.AuthContext
          { env = error "unused AuthContext field"
          , httpManager = error "unused AuthContext field"
          , scrapeManager = error "unused AuthContext field"
          , probeManager = error "unused AuthContext field"
          , pool = error "unused AuthContext field"
          , jobsPool = error "unused AuthContext field"
          , timefusionPgPool = error "unused AuthContext field"
          , hasqlPool = error "unused AuthContext field"
          , hasqlJobsPool = error "unused AuthContext field"
          , hasqlTimefusionPool = error "unused AuthContext field"
          , hasqlTimefusionUsesPgTypes = error "unused AuthContext field"
          , projectCache = error "unused AuthContext field"
          , logsPatternCache = error "unused AuthContext field"
          , hostStatsCache = error "unused AuthContext field"
          , endpointStatsCache = error "unused AuthContext field"
          , rawQueryFlights = error "unused AuthContext field"
          , infrastructureCache = error "unused AuthContext field"
          , codeBlobCache = error "unused AuthContext field"
          , repoListCache = error "unused AuthContext field"
          , projectKeyCache = error "unused AuthContext field"
          , extractionWorker = error "unused AuthContext field"
          , traceSessionCache = error "unused AuthContext field"
          , tfCircuit = error "unused AuthContext field"
          , ingestBudget = error "unused AuthContext field"
          , metricCatalogBuffer = error "unused AuthContext field"
          , liveTail = error "unused AuthContext field"
          , config = error "unused AuthContext field"
          , backgroundScope = error "unused AuthContext field"
          , geoDb = error "unused AuthContext field"
          }
        deliver = case Notify.slackNotification "C1" "token" (AE.object []) of
          Notify.SlackNotification sd -> Notify.deliverSlack Notify.SlackPost sd
          _ -> pure Notify.SlackAmbiguous
    result <- runEff
      $ Logging.runLog "test" logger LogTrace
      $ Reader.runReader authContext
      $ rateLimitedHTTP (Notify.runNotifyProduction deliver)
    result `shouldBe` Notify.SlackRateLimited 5
    loggerWaitForWrite logger
    logged <- readIORef seen
    unless (any (\m -> m.lmMessage == "Slack delivery rate limited" && m.lmDomain == ["warn"]) logged) $
      expectationFailure "Slack delivery rate limited was not logged in the warn domain"
