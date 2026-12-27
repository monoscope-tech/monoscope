module Pages.ProductAnalyticsSpec (spec) where

import Data.Aeson qualified as AE
import Data.Effectful.Hasql qualified as Hasql
import Data.List (elemIndex)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime (..), addDays, addUTCTime)
import Data.Vector qualified as V
import Models.Apis.LogQueries qualified as LogQueries
import Pages.Bots.Utils qualified as Bots
import Pages.Charts.Charts qualified as Charts
import Pages.Cohorts qualified as Cohorts
import Pages.Dashboards qualified as Dashboards
import Pages.LogExplorer.Log qualified as Log
import Pkg.Components.Widget qualified as Widget
import Pkg.Parser (parseQueryToAST)
import Pkg.TestUtils
import Proto.Opentelemetry.Proto.Trace.V1.Trace qualified as PT
import Web.Routes qualified as Routes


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
    -- Every project has built-in cohorts: u1's checkout failed three days ago, so only u1 hit errors this week.
    cols ["persons"] <$> run ("attributes.user.id in cohort(\"hit-errors\") | funnel by attributes.user.id " <> steps) `shouldReturn` [["1"], ["1"], ["1"]]
    call tr (Cohorts.cohortsGetH pid) >>= (`shouldContainAll` ["Built-in", "active-7d", "active-30d", "hit-errors", "slow-requests"]) . renderT
    -- Their names are reserved, so cohort("hit-errors") means the same thing in every project.
    Left _ <- call tr $ Cohorts.cohortPostH pid (Cohorts.CohortForm "hit-errors" "name == \"x\"" 7)
    -- Bots, the AI's kql tool and impact review read through selectLogTable, which resolves cohorts itself.
    Right cohortAst <- pure $ parseQueryToAST "attributes.user.id in cohort(\"checkout\")"
    fmap (\(t, _, _) -> V.length t) <$> runQueryEffect tr (LogQueries.selectLogTable pid cohortAst "" Nothing (Just (addUTCTime (-(7 * 86400)) now), Just now) [] Nothing Nothing Nothing Nothing) `shouldReturn` Right 7
    -- A bot says which cohort is wrong instead of claiming the query didn't parse.
    reply <- runQueryEffect tr $ Bots.queryTableReply Bots.Discord "" pid (Nothing, Nothing) "attributes.user.id in cohort(\"nope\")"
    decodeUtf8 @Text (AE.encode reply) `shouldSatisfy` T.isInfixOf "Unknown cohort"
    -- "Copy SQL" shows the members the query runs with, not a COHORT() call TimeFusion rejects.
    copied <- call tr $ Dashboards.widgetSqlTextGetH pid (Just "attributes.user.id in cohort(\"checkout\")") Nothing (Just "7D") Nothing Nothing
    copied `shouldSatisfy` \q -> all (`T.isInfixOf` q) ["'u1'", "'u6'"] && not ("COHORT" `T.isInfixOf` q)
    -- cohort() anywhere but after in / !in is refused rather than sent to SQL.
    (.error) <$> chart "attributes.user.id == cohort(\"checkout\") | funnel steps (name == \"GET /pricing\")" `shouldReturn` Just "Use cohort(\"checkout\") after in or !in"

  -- Regressions: the Overview filled its funnel with three "commonest" steps nobody picked, and with
  -- none picked ran `url.path == ""` and said "No data". The funnel now has its own tab that asks for
  -- its steps, reached from a flows node, over browser page views that name their page in page.url only.
  it "funnels live on their own tab over page views and ask for their steps" \tr -> do
    pid <- createTestProject tr "Product analytics pickers"
    key <- createTestAPIKey tr pid "pickers"
    _ <- runAuthHandler tr $ Dashboards.entrypointRedirectGetH "product-analytics.yaml" pid []
    did <- dbOne tr "SELECT id FROM projects.dashboards WHERE project_id = ? AND base_template = 'product-analytics.yaml'" (Only pid)
    let tab slug ps = renderT <$> call tr (Dashboards.dashboardTabGetH pid did slug Nothing Nothing Nothing (Just "7D") Nothing ps)
        funnelUrl = "/p/" <> pid.toText <> "/dashboards/" <> did.toText <> "/tab/funnel"
        prompt = ["aria-label=\"Choose Step " <> n <> "\"" | n <- ["1", "2", "3"]]
    overview <- tab "overview" []
    overview `shouldNotSatisfy` T.isInfixOf "name=\"step1\""
    overview `shouldNotSatisfy` T.isInfixOf ("role=\"tab\" href=\"" <> funnelUrl)
    -- A flows node's "Funnel from here" goes to the funnel tab.
    overview `shouldSatisfy` T.isInfixOf ("data-href=\"" <> funnelUrl <> "\"")
    -- Like a person's profile, the funnel joins the tab strip once its first step is picked.
    tab "overview" [("var-step1", Just "/")] >>= (`shouldContainAll` ["role=\"tab\" href=\"" <> funnelUrl, "Funnel · /"])
    -- blankPicker_isUnpicked: the tab strip took a blank step as picked while the funnel asked for it.
    tab "overview" [("var-step1", Just " ")] >>= (`shouldNotSatisfy` T.isInfixOf ("role=\"tab\" href=\"" <> funnelUrl))
    tab "funnel" [] >>= (`shouldContainAll` prompt)
    tab "funnel" [("var-step1", Just "/"), ("var-step2", Just "/pricing")] >>= (`shouldSatisfy` T.isInfixOf "Choose Step 3")
    tab "funnel" [("var-step1", Just "/"), ("var-step2", Just "/pricing"), ("var-step3", Just "/signup")] >>= (`shouldNotSatisfy` T.isInfixOf "aria-label=\"Choose Step ")
    tab "overview" [] >>= (`shouldNotSatisfy` T.isInfixOf "/tab/profile")
    tab "overview" [("var-person", Just "u1")] >>= (`shouldSatisfy` T.isInfixOf "/tab/profile")
    -- pickerChange_rendersAsReload: a picker sets its variable without a request, and the waiting
    -- widgets asked /widget, which rendered them unlike a reload (another frame, a server-built
    -- dataset). The canvas now re-renders through the tab route whenever the URL's empty pickers
    -- differ from those it waits on: set (prompt to chart) and cleared (chart to prompt) alike.
    let canvas = T.takeWhile (/= '>') . snd . T.breakOn "id=\"tab-panel-"
        rerender html = (T.isInfixOf ("\"" <> funnelUrl <> "\"") (canvas html), T.takeWhile (/= '"') $ snd $ T.breakOnEnd "data-awaited=\"" $ canvas html)
    rerender <$> tab "funnel" [("var-step1", Just "/")] `shouldReturn` (True, "[&quot;step2&quot;,&quot;step3&quot;]")
    rerender <$> tab "funnel" [("var-step1", Just "/"), ("var-step2", Just "/pricing"), ("var-step3", Just "/signup")] `shouldReturn` (True, "[]")
    -- Awaiting is the server's verdict: a client that claims it still gets the chart.
    let claimed = decodeUtf8 $ AE.encode (def :: Widget.Widget){Widget.wType = Widget.WTFunnel, Widget.id = Just "funnel", Widget.query = Just "funnel steps (attributes.url.path == \"/\")", Widget.awaitingInput = Just $ Widget.Awaiting (("step1", "Step 1") :| [])}
    call tr (Routes.widgetGetH pid (Just claimed) Nothing (Just "7D") Nothing Nothing []) >>= (`shouldNotSatisfy` T.isInfixOf "Choose Step 1") . renderT
    -- Page views name their page in page.url only; ingest derives url.path and the route. A person is user.id (else
    -- user.email), else session.id, and an empty user.id (a signed-out visitor) is no one's: sc and sd are two people.
    now <- getTestTime tr.trTestClock
    let view attrs (url, mins) = do
          (trId, spanId) <- (,) <$> hexId <*> (T.take 16 <$> hexId)
          ingestSpanReq tr $ mkSpanRequest trId spanId Nothing "pageview" [] Nothing (mkAttr "page.url" ("https://app.test" <> url <> "?ref=x") : attrs) (mkResource key []) (addUTCTime (negate $ 3600 - mins * 60) now)
    -- Two products are one page: the route collapses their ids.
    mapM_ (view [mkAttr "user.id" "a", mkAttr "session.id" "sa"]) ([("/", 0), ("/pricing", 1), ("/product/9SIQT8TOJO", 2)] :: [(Text, NominalDiffTime)])
    mapM_ (view [mkAttr "session.id" "sb"]) ([("/", 0), ("/pricing", 1), ("/product/6E92ZMYYFZ", 2)] :: [(Text, NominalDiffTime)])
    mapM_ (\sid -> view [mkAttr "user.id" "", mkAttr "session.id" sid] ("/", 0)) ["sc", "sd"]
    -- No user.id but an email: the email is the person, so two sessions are one person reaching step 2.
    view [mkAttr "user.email" "eve@acme.test", mkAttr "session.id" "se"] ("/", 0)
    view [mkAttr "user.email" "eve@acme.test", mkAttr "session.id" "sf"] ("/pricing", 1)
    let (query, decoder) = Widget.chartQuery (def :: Widget.Widget){Widget.wType = Widget.WTFunnel, Widget.query = Just "name == \"pageview\" | funnel within 1d steps (attributes.http.route == \"/\", attributes.http.route == \"/pricing\", attributes.http.route == \"/product/{param}\")"}
    md <- runQueryEffect tr $ Charts.queryMetrics (Just Hasql.SqlTimefusion) (Just decoder) (Just pid) query Nothing (Just "7D") Nothing Nothing Nothing Nothing []
    md.error `shouldBe` Nothing
    let persons = mapMaybe (\r -> (V.toList r !!?) =<< elemIndex "persons" (V.toList md.headers)) (V.toList md.dataText)
    persons `shouldBe` ["5", "3", "2"]
