module Models.DashboardTemplatesSpec (spec) where

import Data.Effectful.Hasql (SqlSource (..))
import Data.List qualified as L (isSuffixOf)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Models.Projects.DashboardTemplates (dashboardTemplatesCompiled)
import Models.Projects.Dashboards qualified as Dashboards
import Models.Projects.GitSync qualified as GitSync
import Pkg.Components.Widget qualified as Widget
import Pkg.Parser (BinDensity (BarDensity), TemplateLang (..), browserKql, fillQueryTemplate, fixedUTCTime, kqlConstants, parseQueryToAST, requestKql, variablePresets)
import Relude
import System.Directory (listDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, runIO, shouldBe, shouldSatisfy)


templatesDir :: FilePath
templatesDir = "static/public/dashboards"


-- | Replace {{placeholder}} spans with a literal so template queries parse standalone.
stripPlaceholders :: Text -> Text
stripPlaceholders t = case T.splitOn "{{" $ Map.foldrWithKey (\k v -> T.replace ("{{" <> k <> "}}") v) (T.replace "{{const-endpointFilter}}" "hashes[*] == \"x\"" t) kqlConstants of
  (prefix : rest) -> prefix <> mconcat [(\(_, after) -> "x" <> T.drop 2 after) (T.breakOn "}}" seg) | seg <- rest]
  [] -> t


-- | Templates whose integration is detected from ingested metric names.
autoProvisionable :: [Text]
autoProvisionable = ["postgresql.yaml", "mysql.yaml", "redis.yaml", "docker.yaml", "kubernetes.yaml", "host-prometheus.yaml", "timefusion.yaml", "impact-reviews.yaml"]


spec :: Spec
spec = describe "dashboard templates" do
  files <- runIO $ sort . filter (".yaml" `L.isSuffixOf`) <$> listDirectory templatesDir
  templates <- runIO $ Dashboards.readDashboardsFromDisk templatesDir
  let withEndpointTemplate action = maybe (expectationFailure "missing template: endpoint-stats.yaml") action $ find (\d -> d.file == Just "endpoint-stats.yaml") templates

  it "every template YAML parses into a Dashboard" do
    map (.file) templates `shouldBe` map (Just . fromString) files
    map (.file) dashboardTemplatesCompiled `shouldBe` map (.file) templates

  it "every KQL widget query parses" do
    let broken =
          [ (d.file, q)
          | d <- templates
          , w <- Dashboards.allWidgets d
          , Just q <- [w.query]
          , Left _ <- [parseQueryToAST (stripPlaceholders q)]
          ]
    unless (null broken) $ expectationFailure $ "unparseable widget queries: " <> show broken

  it "every handwritten sortable SQL widget declares table_sort and default_sort" do
    let broken =
          [ (d.file, w.title)
          | d <- templates
          , w <- Dashboards.allWidgets d
          , Just sql <- [w.sql]
          , any ((== Just True) . (.sortable)) $ fromMaybe [] w.columns
          , not ("{{table_sort}}" `T.isInfixOf` sql) || isNothing w.defaultSort
          ]
    broken `shouldBe` []

  it "rejects uploaded YAML that advertises sortable SQL without the server sort contract" do
    let invalid = "title: Broken\nwidgets:\n  - type: table\n    columns:\n      - field: duration\n        title: Duration\n        sortable: true\n    sql: SELECT duration FROM spans LIMIT 20\n"
    GitSync.yamlToDashboard invalid `shouldSatisfy` isLeft

  it "integration templates declare discovery_metrics and query the metrics source" do
    forM_ autoProvisionable \file ->
      case find (\d -> d.file == Just file) templates of
        Nothing -> expectationFailure $ "missing template: " <> toString file
        Just d -> do
          d.discoveryMetrics `shouldSatisfy` isJust
          let metricQueries = [q | w <- Dashboards.allWidgets d, Just q <- [w.query], "metrics" `T.isPrefixOf` T.strip q]
          metricQueries `shouldSatisfy` (not . null)

  it "RUM widgets all carry the environment and application scope" do
    case find (\d -> d.file == Just "rum.yaml") templates of
      Nothing -> expectationFailure "missing template: rum.yaml"
      Just d -> do
        let sqlWidgets = [w | w <- Dashboards.allWidgets d, isJust w.sql]
            expand = fillQueryTemplate SqlTemplate $ variablePresets BarDensity "project" Nothing Nothing [] fixedUTCTime
        sqlWidgets `shouldSatisfy` (not . null)
        forM_ sqlWidgets \w -> (w.title, any (T.isInfixOf "{{query_ast_filters}}" . expand) w.sql, any (T.isInfixOf "{{var-app}}") w.query) `shouldBe` (w.title, True, True)

  it "endpoint latency summaries average percentile buckets and declare milliseconds" $ withEndpointTemplate \d -> do
    let flatten w = w : maybe [] (concatMap flatten) w.children
        latencyWidgets = maybe [] (concatMap flatten . (.widgets)) $ find ((== "Latency") . (.name)) (fromMaybe [] d.tabs)
        summaryTitles = ["P50 Latency", "P75 Latency", "P95 Latency", "P99 Latency"]
        summaries = filter (\w -> w.title `elem` (Just <$> summaryTitles)) latencyWidgets
        trend = find (\w -> w.title == Just "Latency Percentiles Over Time") latencyWidgets
    length summaries `shouldBe` length summaryTitles
    forM_ summaries \w -> do
      w.summarizeBy `shouldBe` Just Widget.SBMean
      w.unit `shouldBe` Just "ms"
    (trend >>= (.unit)) `shouldBe` Just "ms"

  it "endpoint analytics ships a direct-dependency investigation map" $ withEndpointTemplate \d -> do
    let maps = filter (\w -> w.wType == Widget.WTServiceMap) (Dashboards.allWidgets d)
    maps `shouldSatisfy` (not . null)
    forM_ maps \w -> do
      w.title `shouldBe` Just "Endpoint Dependency Map"
      (w.layout >>= (.w)) `shouldBe` Just 12

  it "endpoint analytics only advertises replay when its session index has a recording" $ withEndpointTemplate \d -> do
    let sessionWidget = find (\w -> w.title == Just "Endpoint Sessions") (Dashboards.allWidgets d)
    (sessionWidget >>= (.dbSource)) `shouldBe` Just SqlPostgres
    (sessionWidget >>= (.sql)) `shouldSatisfy` maybe False (T.isInfixOf "projects.replay_sessions")
    (sessionWidget >>= (.sql)) `shouldSatisfy` maybe False (T.isInfixOf "'Available'")

  it "endpoint analytics only joins Web Vitals with an explicit browser session correlation" $ withEndpointTemplate \d -> do
    let vitalsWidget = find (\w -> w.title == Just "Request-linked Web Vitals") (Dashboards.allWidgets d)
    (vitalsWidget >>= (.dbSource)) `shouldBe` Just SqlPostgres
    (vitalsWidget >>= (.sql)) `shouldSatisfy` maybe False (T.isInfixOf "endpoint_sessions")
    (vitalsWidget >>= (.sql)) `shouldSatisfy` maybe False (T.isInfixOf "endpoint_sessions.session_id = vital_samples.session_id")

  it "endpoint analytics derives browser cohorts only from observed browser telemetry" $ withEndpointTemplate \d -> do
    let cohortWidget = find (\w -> w.title == Just "Browser Cohorts") (Dashboards.allWidgets d)
    (cohortWidget >>= (.dbSource)) `shouldBe` Just SqlPostgres
    (cohortWidget >>= (.sql)) `shouldSatisfy` maybe False (T.isInfixOf "resource___user_agent___original")
    (cohortWidget >>= (.sql)) `shouldSatisfy` maybe False (T.isInfixOf "COUNT(DISTINCT NULLIF(attributes___session___id, ''))")
