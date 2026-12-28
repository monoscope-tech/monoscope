-- | Tests for the CLI's renderers that need more than one assertion or a
-- fixture to state. Single-expression facts (formatting, link building, flag
-- parsing) live as doctests on the functions themselves — the runner covers
-- @cli\/CLI@ — so anything that fits on one line does not belong here.
module Main (main) where

import Brick qualified as B
import Brick.Widgets.List qualified as BL
import CLI.Chart
import CLI.Commands (cliExporterConfig)
import CLI.Config (CLIConfig (..), Credential (..))
import CLI.Core (APIError (..), OutputMode (..), renderAPIError, runIngestionStatic)
import CLI.Dashboard qualified as Dash
import CLI.Experiment (Agent (..), Check (..), ExperimentOpts (..), runExperiment)
import CLI.LogView
import CLI.UI (drawList)
import Control.Concurrent (threadDelay)
import Data.Aeson qualified as AE
import Data.Aeson.QQ.Simple (aesonQQ)
import Data.ByteString qualified as BS
import Data.Char (isControl)
import Data.Effectful.Wreq (runHTTPWreq)
import Data.String.UTF8 qualified as UTF8
import Data.Text qualified as T
import Data.Vector qualified as V
import Effectful (runEff)
import Effectful.Environment (runEnvironment)
import Graphics.Vty.Output qualified as VO
import Graphics.Vty.Output.Mock (mockTerminal)
import Network.HTTP.Types (status200, status400, status500)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import OpenTelemetry.Exporter.OTLP.Span qualified as OTLP
import Relude
import System.Directory (listDirectory)
import System.Environment (setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec


main :: IO ()
main = hspec do
  -- cliOtlpEnvHeaders_toRepoChosenEndpoint: send-event and telemetrygen sent OTEL_EXPORTER_OTLP_HEADERS (often
  -- another vendor's token) to the api_url a cloned repository's .monoscope.yaml chose.
  describe "CLI.Commands.cliExporterConfig" do
    it "keeps the user's OTLP headers away from an api_url a repository chose" do
      setEnv "OTEL_EXPORTER_OTLP_HEADERS" "authorization=dummy-secret"
      traverse_ unsetEnv ["OTEL_EXPORTER_OTLP_ENDPOINT", "OTEL_EXPORTER_OTLP_TRACES_ENDPOINT", "OTEL_EXPORTER_OTLP_TRACES_HEADERS"]
      conf <- OTLP.loadExporterEnvironmentVariables
      let repo = CLIConfig{apiUrl = "http://127.0.0.1:9", credential = Nothing, projectId = Nothing, logins = [], untrustedBy = Just ".monoscope.yaml"}
          headers c = (OTLP.otlpHeaders c, OTLP.otlpTracesHeaders c)
      headers (cliExporterConfig repo "k" conf) `shouldBe` (Nothing, Just [("x-api-key", "k")])
      headers (cliExporterConfig repo{untrustedBy = Nothing} "k" conf) `shouldBe` (Nothing, Just [("x-api-key", "k"), ("authorization", "dummy-secret")])
      headers (cliExporterConfig repo "k" conf{OTLP.otlpEndpoint = Just "https://collector.example"}) `shouldBe` (Nothing, Just [("x-api-key", "k"), ("authorization", "dummy-secret")])

  describe "CLI.Experiment.runExperiment" do
    it "asks an agent every question, whatever becomes of the others, and exports each answer" do
      requests <- newIORef []
      let app req respond = do
            body <- toStrict <$> Wai.strictRequestBody req
            modifyIORef' requests ((Wai.rawPathInfo req, body, any ((== "traceparent") . fst) (Wai.requestHeaders req)) :)
            respond $ uncurry (`Wai.responseLBS` []) case Wai.rawPathInfo req of
              "/api/v1/me" -> (status200, AE.encode [aesonQQ|{"project_id": "p1", "host_url": "https://app.example/"}|])
              "/api/v1/llm_datasets/a%20b" -> (status200, AE.encode [aesonQQ|{"name": "a b", "cases": [{"name": "good", "inputs": "good", "expected_output": "x"}, {"name": "down", "inputs": "down", "expected_output": null}, {"name": "wrong", "inputs": "wrong", "expected_output": "y"}]}|])
              "/chat" | "down" `BS.isInfixOf` body -> (status500, "agent down")
              "/chat" -> (status200, toLazy body)
              "/api/v1/llm_datasets/judge" -> (status200, bool "{\"passed\": false, \"likelihood\": 0.1}" "{\"passed\": true, \"likelihood\": 0.9}" $ "good" `BS.isInfixOf` body)
              "/v1/traces" | "reject-this" `BS.isInfixOf` body && "wrong" `BS.isInfixOf` body -> (status400, "")
              _ -> (status200, "")
      testWithApplication (pure app) \port -> do
        let host = "http://127.0.0.1:" <> show port
            cfg = CLIConfig{apiUrl = host, credential = Just $ ApiKey "k", projectId = Nothing, untrustedBy = Nothing, logins = []}
            asking = ExperimentOpts{dataset = "a b", name = "v2", agent = Endpoint $ host <> "/chat", check = ByModel, failUnder = Nothing, timeoutSeconds = 10}
            run o = runEff $ runHTTPWreq $ runEnvironment $ runIngestionStatic "k" $ runExperiment cfg o OutputJSON
            sent path = reverse . filter (\(p, _, _) -> p == path) <$> readIORef requests
        traverse_ unsetEnv ["OTEL_EXPORTER_OTLP_ENDPOINT", "OTEL_EXPORTER_OTLP_TRACES_ENDPOINT"]
        run asking
        map (\(_, _, traced) -> traced) <$> sent "/chat" `shouldReturn` [True, True, True]
        length <$> sent "/api/v1/llm_datasets/judge" `shouldReturn` 2
        exported <- map (\(_, body, _) -> body) <$> sent "/v1/traces"
        [[t | t <- ["good", "agent down", "wrong", "assertion_pass_rate"], t `BS.isInfixOf` body] | body <- exported] `shouldBe` [["good"], ["agent down"], ["wrong"], ["assertion_pass_rate"]]
        -- A crashed case is no evidence of a pass, so it fails a gate the answered cases would clear.
        run asking{agent = Program "sh" ["-c", "read -r q; [ \"$q\" = down ] && exit 3; echo \"$q $TRACEPARENT\""], check = ByCommand "grep -q 00-", failUnder = Just 0} `shouldThrow` (== ExitFailure 1)
        run asking{agent = Program "sh" ["-c", "cat; echo $TRACEPARENT"], check = ByCommand "grep -q 00-", failUnder = Just 100}
        -- blankAnswers_leftThePassRate: the judge refuses an empty answer, so half blank and half right read as 100%.
        writeIORef requests []
        run asking{agent = Program "true" []}
        length <$> sent "/api/v1/llm_datasets/judge" `shouldReturn` 0
        -- timedOutAgent_leftItsChildrenRunning: only the shell was stopped, and what it started went on.
        withSystemTempDirectory "agent" \dir -> do
          run asking{agent = Program "sh" ["-c", "sh -c 'sleep 3; touch " <> dir <> "/late'; echo late"], check = Unchecked, timeoutSeconds = 1}
          threadDelay 3_000_000
          listDirectory dir `shouldReturn` []
        -- failedExport_lostTheRun: the run's own span goes last, and a failure before it hid every case.
        writeIORef requests []
        run asking{agent = Program "echo" ["reject-this"], check = Unchecked} `shouldThrow` (== ExitFailure 1)
        length <$> sent "/v1/traces" `shouldReturn` 4

  describe "CLI.Chart" do
    it "sizes the plot to the requested rows and columns" do
      let out = renderTimeseries opts{width = 40, height = 6} [Series "a" [(fromIntegral i, Just (fromIntegral (i * i))) | i <- [0 :: Int .. 9]]]
      -- 6 plot rows + axis + x labels; every row fits the width budget.
      length out `shouldBe` 8
      all ((<= 40) . visibleWidth) out `shouldBe` True

    it "says so rather than drawing an empty grid when there is no data" do
      renderTimeseries opts [Series "a" []] `shouldSatisfy` any ("no data in range" `T.isInfixOf`)

    it "survives a flat series (zero-height y range)" do
      let out = renderTimeseries opts [Series "a" [(fromIntegral i, Just 5) | i <- [0 :: Int .. 5]]]
      out `shouldSatisfy` any (T.any (> '\x2800'))

    it "scales bars against the largest value, not the sum" do
      let out = renderBars opts{width = 40} [("a", 10), ("b", 5)]
      -- The top bar fills its track; the half-size one is visibly shorter.
      let blocks i = T.length (T.filter (== '\x2588') (fromMaybe "" (out !!? i)))
      blocks 0 `shouldSatisfy` (> blocks 1)

    it "keeps every bar row inside the width budget" do
      all ((<= 40) . visibleWidth) (renderBars opts{width = 40} [("a-very-long-service-name-here", 10), ("b", 5)]) `shouldBe` True

    it "reads a leading timestamp column as the x axis" do
      let md =
            decodeOrDie
              [aesonQQ|{ "headers": ["timestamp","hits"]
                                    , "dataset": [[1000, 5], [2000, 7]]
                                    , "data_float": null, "data_json": [], "data_text": []
                                    , "rows_count": 2, "rows_per_min": null
                                    , "from": null, "to": null, "stats": null, "error": null }|]
      map (.points) (seriesFromMetrics md) `shouldBe` [[(1000, Just 5), (2000, Just 7)]]

  describe "CLI.Core" do
    it "prints a structured error's message, never its raw JSON" do
      let render code = renderAPIError . APIError code . decodeUtf8 . AE.encode
      render 404 [aesonQQ|{"error": {"code": "not_found", "message": "Issue not found"}}|] `shouldBe` "HTTP 404: Issue not found"
      render 400 [aesonQQ|{"error": {"code": "unknown_field", "message": "Unknown field \"x\"", "suggestion": "quote it", "details": "raw sql"}}|] `shouldBe` "Unknown field \"x\" (quote it)"
      renderAPIError (APIError 502 "Bad gateway") `shouldBe` "HTTP 502: Bad gateway"

  describe "CLI.LogView" do
    it "renders one line per event, within the width budget" do
      let out = map (renderEventLine False 100) (eventRows sampleEvents)
      length out `shouldBe` 2
      all ((<= 100) . visibleWidth) out `shouldBe` True

    it "puts the clock time, service and message on the line" do
      let l = fromMaybe "" (viaNonEmpty head (map (renderEventLine False 120) (eventRows sampleEvents)))
      l `shouldSatisfy` T.isInfixOf "01:02:03.456"
      l `shouldSatisfy` T.isInfixOf "checkout"
      l `shouldSatisfy` T.isInfixOf "GET /cart"

    it "flags an error row" do
      let ls = map (renderEventLine False 120) (eventRows sampleEvents)
      ls !!? 1 `shouldSatisfy` maybe False (T.isInfixOf "ERR")

    it "emits greppable key=value pairs in logfmt" do
      let l = fromMaybe "" (viaNonEmpty head (map renderLogfmt (eventRows sampleEvents)))
      l `shouldSatisfy` T.isInfixOf "service=checkout"
      l `shouldSatisfy` T.isInfixOf "trace=t1"

    it "draws a waterfall with a row per span, children indented under their parent" do
      let out = renderWaterfall False 100 (eventRows sampleEvents)
      length out `shouldBe` 3 -- header + 2 spans
      -- The child is nested via parent_id -> latency_breakdown (the span id),
      -- not via the row UUID; keying on the wrong column loses all indentation.
      out !!? 1 `shouldSatisfy` maybe False ("GET /cart" `T.isPrefixOf`)
      out !!? 2 `shouldSatisfy` maybe False (" SELECT" `T.isPrefixOf`)

    it "still renders when a span's parent is missing from the result" do
      renderWaterfall False 80 (eventRows orphanEvent) `shouldSatisfy` ((== 2) . length)

  describe "CLI.Dashboard" do
    it "puts side-by-side widgets on the same terminal row" do
      let out = Dash.renderDashboard False 80 (decodeOrDie sampleDashboard)
      -- Both titles land on one line because both widgets span half the grid.
      out `shouldSatisfy` any (\l -> "Left" `T.isInfixOf` l && "Right" `T.isInfixOf` l)

    it "never exceeds the terminal width" do
      all ((<= 80) . visibleWidth) (Dash.renderDashboard False 80 (decodeOrDie sampleDashboard)) `shouldBe` True

    it "shows a widget's query error instead of an empty box" do
      Dash.renderDashboard False 80 (decodeOrDie sampleDashboard) `shouldSatisfy` any (T.isInfixOf "query failed")

    it "dashboardRender_telemetryControlChars_areEscaped" do
      let osc = "\ESC]52;c;SGVsbG8=\a" :: Text
          widget = AE.object ["title" AE..= osc, "w_type" AE..= ("table" :: Text), "headers" AE..= [osc], "rows" AE..= ([] :: [Text]), "columns" AE..= ([] :: [Text]), "text_rows" AE..= [[osc]], "children" AE..= ([] :: [Text])]
          d = decodeOrDie $ AE.object ["title" AE..= osc, "tab" AE..= osc, "tabs" AE..= [osc, osc], "widgets" AE..= [widget]]
      Dash.renderDashboard False 80 d `shouldSatisfy` (not . any (T.any (\c -> isControl c && c /= '\t')))

  describe "CLI.UI" do
    it "pickerLabels_notControlEscaped_reachTerminalInert" do
      (bytes, out) <- mockTerminal (80, 24)
      dc <- VO.displayContext out (80, 24)
      VO.outputPicture dc $ B.renderWidget Nothing (drawList "t\ESC]2;x\a" (BL.list () (V.fromList [("x", "a\ESC]0;pwned\ab")]) 1)) (80, 24)
      readIORef bytes >>= (`shouldNotSatisfy` BS.elem 0x1b) . UTF8.toRep


opts :: ChartOpts
opts = defaultChartOpts{colorful = False}


decodeOrDie :: AE.FromJSON a => AE.Value -> a
decodeOrDie v = case AE.fromJSON v of
  AE.Success a -> a
  AE.Error e -> error (toText e)


-- | Two rows in the server's column-indexed envelope: a parent span and its
-- failing child.
--
-- @id@ is the store's row UUID and @latency_breakdown@ is the OTel span id
-- (the server's default projection aliases @context___span_id@ to that name).
-- @parent_id@ points at the /span/ id, which is what the waterfall keys on —
-- getting this wrong makes every span look like a root.
sampleEvents :: AE.Value
sampleEvents =
  [aesonQQ|{ "colIdxMap": { "id": 0, "timestamp": 1, "service": 2, "span_name": 3
                          , "duration": 4, "trace_id": 5, "parent_id": 6
                          , "start_time_ns": 7, "errors": 8, "kind": 9
                          , "latency_breakdown": 10 }
           , "logsData":
               [ ["uuid-1", "2026-08-06T01:02:03.456789Z", "checkout", "GET /cart", "120000000", "t1", "", "1000000000", "false", "server", "aaaa000000000001"]
               , ["uuid-2", "2026-08-06T01:02:03.500000Z", "cart-db",  "SELECT",    "40000000",  "t1", "aaaa000000000001", "1040000000", "true",  "client", "aaaa000000000002"]
               ]
           }|]


orphanEvent :: AE.Value
orphanEvent =
  [aesonQQ|{ "colIdxMap": { "id": 0, "timestamp": 1, "span_name": 2, "duration": 3, "parent_id": 4, "start_time_ns": 5, "latency_breakdown": 6 }
           , "logsData": [["uuid-9", "2026-08-06T01:02:03Z", "orphan", "5000000", "missing-parent", "1000000000", "bbbb000000000001"]]
           }|]


sampleDashboard :: AE.Value
sampleDashboard =
  [aesonQQ|{ "title": "Ops", "tab": null, "tabs": [], "since": "1h"
           , "widgets":
               [ { "id": "l", "title": "Left", "subtitle": null, "w_type": "timeseries", "unit": null
                 , "layout": {"x": 0, "y": 0, "w": 6, "h": 3}, "value": null
                 , "headers": ["timestamp", "hits"], "rows": [[1000, 3], [2000, 9]]
                 , "text_rows": [], "error": null, "columns": [], "children": [] }
               , { "id": "r", "title": "Right", "subtitle": null, "w_type": "timeseries", "unit": null
                 , "layout": {"x": 6, "y": 0, "w": 6, "h": 3}, "value": null
                 , "headers": [], "rows": [], "text_rows": [], "error": "boom", "columns": [], "children": [] }
               ]
           }|]
