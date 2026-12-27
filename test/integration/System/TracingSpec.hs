module System.TracingSpec (spec) where

import BackgroundJobs qualified
import BackgroundJobs.Types qualified as Jobs
import Control.Exception (AsyncException (ThreadKilled), ErrorCall (..), bracket, throwIO, try)
import Data.Effectful.Wreq qualified as W
import Data.List (lookup)
import Data.Pool (withResource)
import Data.Text qualified as T
import Database.PostgreSQL.Simple qualified as PG
import Effectful (runEff)
import Effectful.Ki qualified as Ki
import Network.HTTP.Client (defaultManagerSettings)
import Network.HTTP.Types (status200, status400)
import Network.Wai (defaultRequest, requestHeaders, responseLBS)
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Internal (ResponseReceived (..))
import OpenTelemetry.Exporter.InMemory.Span (inMemoryListExporter)
import OpenTelemetry.Instrumentation.Wai (newOpenTelemetryWaiMiddleware)
import OpenTelemetry.Internal.Logging (getGlobalErrorHandler, setGlobalErrorHandler)
import OpenTelemetry.Propagator (setGlobalTextMapPropagator)
import OpenTelemetry.Propagator.W3CTraceContext (w3cTraceContextPropagator)
import OpenTelemetry.Trace (SpanKind (..), SpanStatus (..), createTracerProvider, emptyTracerProviderOptions)
import OpenTelemetry.Trace qualified as Trace
import OpenTelemetry.Trace.Core (ImmutableSpan (..), SpanContext (..), SpanHot (..))
import Pkg.DeriveUtils (pgSpan)
import Pkg.ExtractionWorker qualified as ExtractionWorker
import Pkg.TestUtils
import System.Config (AuthContext (..))
import System.Server qualified as Server
import System.Tracing qualified as Tracing
import System.Types (runBackground)


spec :: Spec
spec = around withTestResources do
  it "outbound HTTP, SQL and job enqueues are Client/Producer spans; in-process spans are Internal" \tr -> do
    -- Prod's initializeGlobalTracerProvider installs this; the test harness never calls it.
    setGlobalTextMapPropagator w3cTraceContextPropagator
    traceparent <- newIORef Nothing
    let app req respond = writeIORef traceparent (lookup "traceparent" (requestHeaders req)) >> respond (responseLBS status200 [] "ok")
        token = "xoxbAbCdEfGhIjKlMnOpQrSt" :: Text
    (_, spans) <- withCapturedSpans \tp -> Warp.testWithApplication (pure app) \port -> do
      mgr <- Tracing.newTracedManager defaultManagerSettings
      void $ runEff $ W.runHTTPWreqVia mgr $ W.get ("http://localhost:" <> show port <> "/services/T0/B0/" <> toString token <> "?key=secret")
      -- A literal ? (jsonb's key-exists operator) must not be formatted, and a bound value must not be recorded.
      withResource tr.trATCtx.pool \c -> do
        let literal = "SELECT 1 AS probe WHERE '{\"a\":1}'::jsonb ? 'a'"; bound = "SELECT ?::text AS probe"
        void (pgSpan c literal (PG.query_ c literal) :: IO [PG.Only Int])
        void (pgSpan c bound (PG.query c bound (PG.Only token)) :: IO [PG.Only Text])
      BackgroundJobs.enqueueJobs tr.trATCtx [Jobs.DailyJob]
      runBackground tr.trLogger tr.trATCtx tp $ Tracing.withSpan_ "in.process" [] pass
    let spanNamed n = maybe (fail $ "no span " <> toString n <> " in " <> show (map (hotName . snd) spans)) pure $ find ((== n) . hotName . snd) spans
    (httpKind, http) <- spanNamed "GET"
    httpKind `shouldBe` Client
    readIORef traceparent >>= (`shouldSatisfy` isJust)
    -- Webhook credentials ride in the path: no URL attribute may keep them.
    let urlAttrs = mapMaybe (textAttr http) ["url.full", "http.url", "url.path", "url.query", "http.target"]
    urlAttrs `shouldSatisfy` (\as -> length as == 5 && not (any (\a -> T.isInfixOf token a || T.isInfixOf "secret" a) as))
    let sqlSpans = [(k, textAttr h "db.system", textAttr h "db.statement") | (k, h) <- spans, maybe False (T.isInfixOf "probe") (textAttr h "db.statement")]
    sqlSpans `shouldMatchList` [(Client, Just "postgresql", Just "SELECT 1 AS probe WHERE '{\"a\":1}'::jsonb ? 'a'"), (Client, Just "postgresql", Just "SELECT ?::text AS probe")]
    (jobKind, job) <- spanNamed "send background_jobs"
    (jobKind, textAttr job "messaging.system") `shouldBe` (Producer, Just "odd_jobs")
    fst <$> spanNamed "in.process" `shouldReturn` Internal

  -- Prod 2026-11-22: error.type was the shown exception, per-request headers and all, so each
  -- failed Twilio/PagerDuty call became its own issue.
  it "a failed outbound request is one low-cardinality error: its status code, not the rendered exchange" \_ -> do
    let app _ respond = respond (responseLBS status400 [("Request-Id", "RQ0123")] "nope")
    (_, spans) <- withCapturedSpans \_ -> Warp.testWithApplication (pure app) \port -> do
      mgr <- Tracing.newTracedManager defaultManagerSettings
      void $ try @SomeException $ runEff $ W.runHTTPWreqVia mgr $ W.get ("http://localhost:" <> show port <> "/x")
    [(textAttr h "error.type", hotStatus h) | (Client, h) <- spans] `shouldBe` [(Just "400", Error "Bad Request from localhost")]

  -- 2026-12-27: http-client leaves a context of its own on the thread, so putting the thread's back warned on stderr,
  -- which failed every uptime job where stderr could not encode the message.
  it "an outbound request in a forked or root span puts the thread's context back without a warning" \_ -> do
    warnings <- newIORef []
    void $ withCapturedSpans \tp -> Warp.testWithApplication (pure \_ respond -> respond $ responseLBS status200 [] "ok") \port -> do
      mgr <- Tracing.newTracedManager defaultManagerSettings
      let request = void $ runEff $ W.runHTTPWreqVia mgr $ W.get $ "http://localhost:" <> show port
      bracket (getGlobalErrorHandler <* setGlobalErrorHandler (modifyIORef' warnings . (:))) setGlobalErrorHandler \_ -> do
        runEff $ Ki.runStructuredConcurrency $ void $ Tracing.forConcurrentlyWithCtx [(), ()] $ const $ liftIO request
        Tracing.inRootSpan tp "tick" request
    readIORef warnings `shouldReturn` []

  -- 2026-11-29: every deploy cancelled in-flight ticks, and each tick's root span became an error.
  it "a root span cancelled by shutdown is not an error; a failing one still is" \_ -> do
    (_, spans) <- withCapturedSpans \tp -> do
      void $ try @SomeException $ Tracing.inRootSpan tp "tick.cancelled" (throwIO ThreadKilled)
      void $ try @SomeException $ Tracing.inRootSpan tp "tick.failed" (throwIO $ ErrorCall "boom")
    [(hotName h, hotStatus h) | (_, h) <- spans, "tick." `T.isPrefixOf` hotName h] `shouldMatchList` [("tick.cancelled", Unset), ("tick.failed", Error "boom")]

  -- Dec 2026: ~2k request spans a week ended ERROR with InvalidRequest "Client closed connection prematurely":
  -- a client left mid-response (a page navigated away, a stream closed). That is not a server failure; a handler
  -- failing still is. The exception still reaches Warp, which needs it to finish the connection.
  it "a request the client left is not an error; a failing one still is" \_ -> do
    (outcomes, spans) <- withCapturedSpans \_ -> do
      traced <- newOpenTelemetryWaiMiddleware
      forM [throwIO Warp.ConnectionClosedByPeer, throwIO $ ErrorCall "boom"] \failure ->
        isLeft <$> try @SomeException (traced (Server.clientDisconnects \_ _ -> failure) defaultRequest (const $ pure ResponseReceived))
    outcomes `shouldBe` [True, True]
    [hotStatus h | (Server, h) <- spans] `shouldMatchList` [Ok, Error "boom"]

  -- 2026-11-22: per-call helpers were ~60% of prod's 620k self-spans/hour.
  it "AutoInstrument skips NotInstrumented helpers but still wraps the rest" \tr -> do
    (_, spans) <- withCapturedSpans \tp -> do
      cb <- ExtractionWorker.newCircuitBreaker
      runBackground tr.trLogger tr.trATCtx tp $ void $ ExtractionWorker.runCircuitBreaker cb pass
    let names = map (hotName . snd) spans
    when (null names) $ pendingWith "library compiled without the AutoInstrument plugin (test-dev)"
    names `shouldMatchList` ["newCircuitBreaker"]

  -- 2026-11-28: every schema-flush pass ran under its fiber's never-ending span, so a day of
  -- one-per-tick upserts shared a trace and read as a 165x N+1.
  it "inRootSpan starts a new trace per tick and restores the fiber's context" \_ -> do
    (processor, ended) <- inMemoryListExporter
    tp <- createTracerProvider [processor] emptyTracerProviderOptions
    let tracer = Tracing.monoscopeTracer tp
        inner n = Trace.inSpan tracer n Trace.defaultSpanArguments pass
    Trace.inSpan tracer "fiber" Trace.defaultSpanArguments do
      replicateM_ 2 $ Tracing.inRootSpan tp "tick" (inner "work")
      inner "after"
    spans <- readIORef ended
    named <- forM spans \imm -> (,(spanContext imm).traceId,isNothing (spanParent imm)) . hotName <$> readIORef (spanHot imm)
    let traceOf n = [t | (n', t, _) <- named, n' == n]
    [root | ("tick", _, root) <- named] `shouldBe` [True, True]
    ordNub (traceOf "work") `shouldSatisfy` ((== 2) . length)
    ordNub (traceOf "tick") `shouldBe` ordNub (traceOf "work")
    traceOf "after" `shouldBe` traceOf "fiber"
    traceOf "work" `shouldSatisfy` all (`notElem` traceOf "fiber")
