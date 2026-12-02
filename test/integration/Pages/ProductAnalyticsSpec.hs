module Pages.ProductAnalyticsSpec (spec) where

import Data.Effectful.Hasql qualified as Hasql
import Data.List (elemIndex)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addDays, addUTCTime)
import Data.Vector qualified as V
import Pages.Charts.Charts qualified as Charts
import Pages.Cohorts qualified as Cohorts
import Pages.LogExplorer.Log qualified as Log
import Pkg.Components.Widget qualified as Widget
import Pkg.TestUtils
import Proto.Opentelemetry.Proto.Trace.V1.Trace qualified as PT


spec :: Spec
spec = around withTestResources $ describe "Product analytics" do
  it "computes funnels, retention and user flows per person from ingested spans" \tr -> do
    pid <- createTestProject tr "Product analytics"
    key <- createTestAPIKey tr pid "analytics"
    now <- getTestTime tr.trTestClock
    -- Day-aligned, so retention periods fall on whole days.
    let at mins = addUTCTime (mins * 60) (UTCTime (addDays (-3) (utctDay now)) 0)
        visit user (route, t) = do
          (trId, spanId) <- (,) <$> hexId <*> (T.take 16 <$> hexId)
          ingestSpanReq tr $ (if route == "POST /checkout" && user == "u1" then withSpanStatus PT.Status'STATUS_CODE_ERROR else id) $ mkSpanRequest trId spanId Nothing route [] Nothing [mkAttr "user.id" user] (mkResource key []) t
        journey :: Text -> [(Text, UTCTime)] -> IO ()
        journey user = mapM_ (visit user)
    journey "u1" [("GET /pricing", at 0), ("GET /signup", at 5), ("POST /checkout", at 10), ("GET /home", at 1450)]
    journey "u2" [("GET /pricing", at 0), ("GET /signup", at 5), ("GET /home", at 2890)]
    journey "u3" [("GET /pricing", at 0)]
    journey "u4" [("GET /signup", at 0)]
    -- Checkout two days later falls outside the 1d window.
    journey "u5" [("GET /pricing", at 0), ("GET /signup", at 2900)]
    -- Out of order: loose ordering still reaches signup, strict ordering stops at checkout.
    journey "u6" [("GET /pricing", at 0), ("POST /checkout", at 3), ("GET /signup", at 6)]
    flushTelemetry tr
    let chart q = do
          let (query, decoder) = Widget.chartQuery (def :: Widget.Widget){Widget.wType = Widget.WTFunnel, Widget.query = Just q}
          runQueryEffect tr $ Charts.queryMetrics (Just Hasql.SqlTimefusion) (Just decoder) (Just pid) query Nothing (Just "7D") Nothing Nothing Nothing Nothing []
        run q = do
          md <- chart q
          md.error `shouldBe` Nothing
          pure (V.toList md.headers, V.toList <$> V.toList md.dataText)
        steps = "steps (name == \"GET /pricing\", name == \"GET /signup\", name == \"POST /checkout\")"
        cols ns (h, rows) = [mapMaybe (\n -> (r !!?) =<< elemIndex n h) ns | r <- rows]

    loose <- run $ "funnel by attributes.user.id " <> steps
    cols ["step", "persons"] loose `shouldBe` [["1", "5"], ["2", "3"], ["3", "1"]]
    -- The checkout step carries its error rate and a trace to open.
    cols ["label", "error_rate"] loose `shouldBe` [["name == \"GET /pricing\"", "0.0"], ["name == \"GET /signup\"", "0.0"], ["name == \"POST /checkout\"", "1.0"]]
    strict <- run $ "funnel by attributes.user.id within 1d strict " <> steps
    cols ["persons"] strict `shouldBe` [["5"], ["2"], ["1"]]
    -- One breakdown value splits nothing; scoping to a trace stops everyone at step 1, as each visit is its own trace.
    broken <- run $ "funnel by attributes.user.id " <> steps <> " breakdown resource.service.name"
    (fst broken, cols ["step", "persons"] broken) `shouldBe` (["step", "label", "breakdown", "persons", "p50_convert_ms", "p95_duration_ms", "error_rate", "sample_trace_id", "sampled_share"], cols ["step", "persons"] loose)
    scoped <- run $ "funnel by attributes.user.id scope trace_id " <> steps
    cols ["step", "persons"] scoped `shouldBe` [["1", "5"]]

    -- Four sign up on day 0 (u5 on day 2); u1 returns a day later, u2 two days later.
    (_, retention) <- run "retention by attributes.user.id start (name == \"GET /signup\") return (name == \"GET /home\") period 1d count 3"
    sort [take 2 (drop 1 r) | r <- retention] `shouldBe` [["0", "1"], ["0", "4"], ["1", "1"], ["2", "1"]]

    (_, flows) <- run "paths by attributes.user.id node name from (name == \"GET /pricing\") depth 2"
    map (take 4) flows `shouldContain` [["1", "GET /pricing", "GET /signup", "3"]]
    map (take 4) flows `shouldContain` [["2", "GET /signup", "$exit", "1"]]

    -- A saved cohort (u1 and u6 checked out) narrows any query to its people; an unknown one is an error.
    Right _ <- call tr $ Cohorts.cohortPostH pid (Cohorts.CohortForm "checkout" "name == \"POST /checkout\"" 30)
    Left _ <- call tr $ Cohorts.cohortPostH pid (Cohorts.CohortForm "broken" "name ==" 30)
    call tr (Cohorts.cohortsGetH pid) >>= (`shouldContainAll` ["checkout", "name == &quot;POST /checkout&quot;", "Last 30 days"]) . renderT
    cohortFunnel <- run $ "attributes.user.id in cohort(\"checkout\") | funnel by attributes.user.id " <> steps
    cols ["persons"] cohortFunnel `shouldBe` [["2"], ["2"], ["1"]]
    -- The explorer's rows read cohorts too: u1's four events and u6's three.
    rows <- call tr $ Log.logExplorerDataH pid def{Log.query = Just "attributes.user.id in cohort(\"checkout\")", Log.since = Just "7D"}
    (rows.error, V.length rows.logsData) `shouldBe` (Nothing, 7)
    (.error) <$> chart "attributes.user.id in cohort(\"nope\") | funnel steps (name == \"GET /pricing\")" `shouldReturn` Just "Unknown cohort \"nope\""
