module System.LoggingSpec (spec) where

import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.Text qualified as T
import Effectful (runEff)
import Log (LogLevel (..), LogMessage (..), mkLogger)
import Log.Internal.Logger (Logger (..))
import OpenTelemetry.Context qualified as Context
import OpenTelemetry.Context.ThreadLocal qualified as Context
import OpenTelemetry.Trace.Core qualified as Trace
import OpenTelemetry.Trace.Id qualified as TraceId
import Pages.Bots.Whatsapp (whatsappIncomingPostH)
import Pkg.TestUtils
import Servant.Server qualified as ServantS
import System.Config (AuthContext (config), EnvConfig (..))
import System.IO (hGetEncoding)
import System.IO.Error (userError)
import System.Logging qualified as Logging
import UnliftIO.Concurrent (forkIO, threadDelay)
import UnliftIO.Exception (throwIO)
import Web.FormUrlEncoded (Form (..))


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

  -- uncaughtException_nonAsciiMessage_reachesTheLogger: GHC printed a dead thread's exception to stderr in the
  -- container's ASCII encoding, so an em dash threw "hPutChar: invalid argument" and lost the original (2026-12-27).
  it "logs an uncaught thread exception, em dash and all, through the logger" do
    seen <- newIORef []
    logger <- mkLogger "capture" (\m -> modifyIORef' seen (m :))
    Logging.logUncaught logger do
      void $ forkIO $ throwIO $ userError "scrape failed — target unreachable"
      threadDelay 200_000
    loggerWaitForWrite logger
    map (\m -> (m.lmLevel, "target unreachable" `T.isInfixOf` m.lmMessage)) <$> readIORef seen `shouldReturn` [(LogAttention, True)]
    show @Text <$> hGetEncoding stderr `shouldReturn` "Just UTF-8"

  it "keeps a non-object payload under data, and a warning in the warn domain" do
    seen <- newIORef []
    logger <- Logging.tolerantLogger <$> mkLogger "capture" (\m -> modifyIORef' seen (m :))
    runEff $ Logging.runLog "test" logger LogTrace (Logging.logInfo "tuple" ("a" :: Text, 1 :: Int) >> Logging.logWarn "careful" ())
    loggerWaitForWrite logger
    map (\m -> (m.lmDomain, m.lmData))
      . reverse
      <$> readIORef seen
      `shouldReturn` [([], AE.object ["data" AE..= ("a" :: Text, 1 :: Int)]), (["warn"], AE.object ["data" AE..= ([] :: [Int])])]

  it "WhatsApp invalid signatures are warnings, not error issues" do
    withTestResources \tr -> do
      seen <- newIORef []
      logger <- Logging.tolerantLogger <$> mkLogger "capture" (\m -> modifyIORef' seen (m :))
      let authCtx = tr.trATCtx{config = tr.trATCtx.config{twilioAuthToken = "test-token", hostUrl = "https://app.example.com"}}
      response <-
        ( whatsappIncomingPostH Nothing Nothing (Form mempty)
            & effToServantHandlerTest tr.trTestClock tr.trUUIDRef authCtx logger tr.trTracerProvider
            & ServantS.runHandler
        )
      response `shouldSatisfy` \case
        Left err -> err.errHTTPCode == 403
        Right _ -> False
      loggerWaitForWrite logger
      domains <-
        map (.lmDomain)
          . filter ((== "WhatsApp webhook rejected: bad or missing X-Twilio-Signature") . (.lmMessage))
          <$> readIORef seen
      unless (domains == [["warn"]]) $ expectationFailure "missing signature must be logged as warn"
