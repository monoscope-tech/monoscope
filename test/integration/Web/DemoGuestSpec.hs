module Web.DemoGuestSpec (spec) where

import Control.Concurrent.QSem (newQSem)
import Control.Lens ((.~))
import Data.Effectful.Hasql qualified as Hasql
import Data.Text qualified as T
import Data.Time (addUTCTime)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUIDV4
import Data.Vector qualified as V
import Effectful.Error.Static (catchError)
import Models.Apis.Uptime qualified as UptimeM
import Opentelemetry.OtlpServer qualified as OtlpServer
import Pages.AIThreads qualified as AIThreads
import Pages.Charts.Charts qualified as Charts
import Pages.Dashboards qualified as Dashboards
import Pages.Home qualified as Home
import Pages.LogExplorer.Log qualified as Log
import Pages.Monitors qualified as Monitors
import Pages.Onboarding qualified as Onboarding
import Pages.Settings (PrometheusForm (..))
import Pages.Settings qualified as Settings
import Pages.Uptime qualified as Uptime
import Pkg.TestUtils
import Proto.Opentelemetry.Proto.Collector.Logs.V1.LogsService_Fields qualified as LSF
import Proto.Opentelemetry.Proto.Logs.V1.Logs_Fields qualified as PLF
import Servant qualified
import System.Config qualified as Config
import System.Timeout (timeout)
import Web.Auth qualified as Auth
import Web.FormUrlEncoded (FromForm, urlDecodeAsForm)
import Web.I18n qualified as I18n


-- | The session every cookieless visitor to the public demo project gets.
asDemoGuest :: TestResources -> IO TestResources
asDemoGuest tr =
  runTestEffect tr.trPool tr.trATCtx.hasqlPool tr.trLogger tr.trTracerProvider (Auth.sessionByID Nothing "requestID" False "light" I18n.En Nothing Nothing (Just "/p/00000000-0000-0000-0000-000000000000/") Auth.ChallengeRedirect)
    >>= either (fail . show) \guest -> pure tr{trSessAndHeader = guest}


formOf :: FromForm a => Text -> a
formOf = fromRightShow . urlDecodeAsForm . encodeUtf8


spec :: Spec
spec = around withTestResources $ describe "Shared demo guest" do
  it "demoGuest_outboundAndPublicWrites_needARealMember" \tr -> do
    guest <- asDemoGuest tr
    let uptime = Uptime.UptimeForm "Probe" "https://shop.example.com/health" (Just 60) (Just 200) [] Nothing Nothing Nothing Nothing []
        scrape = PrometheusForm{name = "probe", url = "http://127.0.0.1/metrics", scrapeInterval = Nothing, authHeader = Nothing, extraLabels = Nothing}
        writes who slug =
          sequence
            [ httpStatus who (Uptime.uptimeCheckPostH testPid uptime)
            , httpStatus who (Uptime.statusPagePostH testPid (Uptime.StatusPageForm "Acme Status" slug (Just "x") UptimeM.VPublic []))
            , httpStatus who (Settings.prometheusTestH testPid scrape)
            , httpStatus who (Onboarding.onboardingCreateUptimesPostH testPid Onboarding.CreateUptimesForm{selected = ["https://api.acme.com/health||Acme"]})
            , httpStatus who (AIThreads.routineInstallPostH testPid (AIThreads.RoutineTemplateForm "unknown"))
            , httpStatus who (AIThreads.startThreadPostHWithTools Nothing testPid (formOf "query=Every+hour&mode=routine&intervalMinutes=15"))
            , httpStatus who (Monitors.alertUpsertPostH testPid (formOf "alertThreshold=1&direction=above&title=t&severity=warning&subject=s&message=m&query=name%20!%3D%20null&since=1H&from=&to="))
            , httpStatus who (Dashboards.widgetAlertUpsertH testPid "any" Nothing (formOf "widgetId=any&query=name%20!%3D%20null&alertThreshold=1&direction=above"))
            ]
    writes guest "guest-acme" `shouldReturn` replicate 8 403
    writes tr "member-acme" `shouldReturn` replicate 8 200
    httpStatus guest (Home.slackConnectPostH testPid) `shouldReturn` 403

  it "demoGuest_agentTurns_neverRunWithAutonomy" \tr -> do
    guest <- asDemoGuest tr
    request <- UUIDId <$> UUIDV4.nextRandom
    Right _ <- call guest $ AIThreads.startThreadPostHWithTools Nothing testPid $ formOf $ "query=Post+this+to+Slack&mode=chat&allowActions=true&requestId=" <> request.toText
    dbOne tr "SELECT policy_limit #>> '{}' FROM apis.ai_routine_runs WHERE id = ?" (Only request) `shouldReturn` ("observe" :: Text)

  it "demoReads_holdAtMostTheDemoSlots_onEveryPool" \tr -> do
    none <- newQSem 0
    other <- createTestProject tr "Not the demo"
    let starved = tr{trATCtx = tr.trATCtx{Config.demoReadSlots = none}}
        events pid = toBaseServantResponse starved $ Log.queryEvents pid Nothing (Just "1h") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
        pgChart pid = runQueryEffect starved $ Charts.queryMetrics (Just Hasql.SqlPostgres) (Just Charts.DTFloat) (Just pid) Nothing (Just "SELECT 1::float") (Just "24H") Nothing Nothing Nothing Nothing []
    timeout 1_000_000 (void $ events testPid) `shouldReturn` Nothing
    timeout 1_000_000 (pgChart testPid) >>= (`shouldSatisfy` isNothing)
    void $ events other
    (.error) <$> pgChart other `shouldReturn` Nothing

  it "eventsQuery_kqlTake_staysWithinTheDemoRowCap" \tr -> do
    apiKey <- createTestAPIKey tr testPid "take-cap"
    service <- ("take-cap-" <>) . UUID.toText <$> UUIDV4.nextRandom
    void $ runTestBg frozenTime tr $ OtlpServer.processLogsRequest (Just apiKey) $ createOtelLogAtTime apiKey ["row " <> show i | i <- [1 .. 600 :: Int]] (addUTCTime (-60) frozenTime) & (LSF.resourceLogs . traverse . PLF.resource .~ mkResource apiKey [mkAttr "service.name" service])
    page <- toBaseServantResponse tr $ Log.queryEvents testPid (Just $ "resource.service.name == \"" <> service <> "\" | take 10000000") (Just "100000D") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    (V.length page.logsData, page.hasMore) `shouldBe` (500, True)

  it "eventsQuery_oversizedKql_isRefusedBeforeParse" \tr -> do
    refusal <- toBaseServantResponse tr $ catchError @Servant.ServerError (Log.queryEvents testPid (Just $ unwords $ replicate 50000 "a") (Just "1h") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing $> Nothing) (\_ err -> pure $ Just err)
    (\e -> (e.errHTTPCode, "the limit is 4000" `T.isInfixOf` decodeUtf8 e.errBody)) <$> refusal `shouldBe` Just (400, True)
