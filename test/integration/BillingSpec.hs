-- | Billing end to end: onboarding to the first event and a plan → project settings and
-- storage → Stripe and Lemon Squeezy subscriptions (checkout, dunning, lapse, reactivation,
-- deletion) → ReportUsage metering per dimension → the free tier's cap and sampling.
--
-- Every outbound Stripe/Lemon Squeezy call runs under a recording interpreter or a fixture:
-- the golden interpreter makes a REAL request on a cache miss. The one golden-served state is
-- the billing page of a GraduatedPricing project on sub_test123.
module BillingSpec (spec) where

import BackgroundJobs qualified as BJ
import BackgroundJobs.Types qualified as Jobs
import Control.Concurrent (threadDelay)
import Control.Lens ((%~), (.~), (^.), _1)
import Data.Aeson qualified as AE
import Data.Aeson.Key qualified as AEKey
import Data.Aeson.KeyMap qualified as AEKM
import "ram" Data.ByteArray qualified as BA
import Data.ByteString.Base16 qualified as B16
import Data.Cache qualified as Cache
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Notify (EmailData (..), Notification (EmailNotification))
import Data.Effectful.Wreq (HTTP, Options)
import Data.HashMap.Strict qualified as HM
import Data.List (lookup)
import Data.List qualified as L
import Data.Pool (withResource)
import Data.ProtoLens (decodeMessage, defMessage, encodeMessage)
import Data.Text qualified as T
import Data.Time (Day, UTCTime (..), addUTCTime, fromGregorian, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Database.PostgreSQL.Simple qualified as PGS
import Database.PostgreSQL.Simple.Newtypes (Aeson (..), getAeson)
import Effectful.Dispatch.Dynamic (interpose)
import Effectful.Error.Static (catchError)
import Hasql.Transaction.Sessions qualified as TxS
import Models.Apis.Issues qualified as Issues
import Models.Projects.Activation qualified as Activation
import Models.Projects.GitSync qualified as GitSync
import Models.Projects.OnboardingInstrument qualified as OI
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as Projects
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), defaultRequest)
import Network.HTTP.Client.Internal (Response (..))
import Network.HTTP.Types qualified as H
import Network.HTTP.Types.URI (parseSimpleQuery)
import OddJobs.Job qualified as OddJobs
import OpenTelemetry.Instrumentation.Hasql qualified as OHasql
import Opentelemetry.OtlpServer qualified as OtlpServer
import Pages.BodyWrapper (PageCtx (..))
import Pages.Dashboards qualified as Dashboards
import Pages.Home qualified as Home
import Pages.LogExplorer.Log qualified as Log
import Pages.Monitors qualified as Monitors
import Pages.Onboarding qualified as Onboarding
import Pages.Projects qualified as CreateProject
import Pages.Replay qualified as Replay
import Pages.Settings qualified as Settings
import Pkg.DeriveUtils (mkHasqlPool)
import Pkg.Git qualified as Git
import Pkg.HostedActivation qualified as Hosted
import Pkg.IngestBudget qualified as IngestBudget
import Pkg.TestUtils
import Proto.Opentelemetry.Proto.Collector.Logs.V1.LogsService qualified as LS
import Proto.Opentelemetry.Proto.Collector.Logs.V1.LogsService_Fields qualified as LSF
import Proto.Opentelemetry.Proto.Collector.Metrics.V1.MetricsService_Fields qualified as MSF
import Proto.Opentelemetry.Proto.Collector.Trace.V1.TraceService_Fields qualified as TSF
import Proto.Opentelemetry.Proto.Trace.V1.Trace qualified as PT
import Proto.Opentelemetry.Proto.Trace.V1.Trace_Fields qualified as PTF
import Servant.API (ResponseHeader (..), getResponse, lookupResponseHeader)
import Servant.API.UVerb (matchUnion)
import Servant.Server qualified as ServantS
import System.Config qualified as Config
import System.IO.Error (userError)
import System.Timeout qualified as Timeout
import System.Types (ATBackgroundCtx, Done (..), RespHeaders, atAuthToBaseTest)
import UnliftIO.Async (concurrently, wait, withAsync)
import UnliftIO.Exception (bracket, throwIO, tryAny)
import Utils (usageSettleTime)
import Web.Auth qualified as Auth
import Web.I18n qualified as I18n
import Web.Links (CookieProtectedRoutes (..), urls)
import "crypton" Crypto.Hash (SHA256)
import "crypton" Crypto.MAC.HMAC qualified as HMAC


spec :: Spec
spec = around withTestResources do
  it "hosted onboarding verifies Kit messages and rechecks subscription before enrollment" \tr -> do
    let past3 = "87576849-4941-49d3-a15d-680fef88a1a8" :: Text
        token = T.replicate 48 "A"
        cfg = tr.trATCtx.config{Config.environment = Config.Prod, Config.hostUrl = "https://app.monoscope.tech/", Config.enableHostedActivation = True, Config.telemetryApiKey = token, Config.activationCutover = Just (toText $ iso8601Show $ addUTCTime (-3600) frozenTime), Config.kitApiKey = "test"}
        hosted = tr{trATCtx = tr.trATCtx{Config.config = cfg}}
    dbExec tr "INSERT INTO projects.projects (id,title,payment_plan,active) VALUES (?::uuid,'past3','Open Source',true)" (Only past3)
    dbExec tr "INSERT INTO projects.project_api_keys (id,project_id,title,key_prefix,key_scope) VALUES (gen_random_uuid(),?::uuid,'activation',?,'ingest')" (past3, token)
    Right templates <- AE.eitherDecodeFileStrict @(AEKM.KeyMap AE.Object) "src/Pkg/ActivationEmails.json"
    let items = zip [1 :: Int ..] (AEKM.toList templates)
        page :: AEKey.Key -> [AE.Value] -> AE.Value
        page field xs = AE.object [field AE..= xs, "pagination" AE..= AE.object ["has_next_page" AE..= False]]
        sequenceRow (i, (name, _)) = AE.object ["name" AE..= ("Monoscope activation / " <> AEKey.toText name), "active" AE..= True, "repeat" AE..= False, "id" AE..= i]
        message fields = AE.Object $ fields <> AEKM.fromList [("delay_value", AE.Number 0), ("email_template_id", AE.Number 3340052), ("published", AE.Bool True)]
        subscriber status = AE.object ["id" AE..= (19 :: Int), "email_address" AE..= ("owner@example.test" :: Text), "state" AE..= (status :: Text), "added_at" AE..= frozenTime]
        endpoints status =
          [ ("sequences/1551852", AE.object ["sequence" AE..= AE.object ["active" AE..= False]])
          , ("sequences", page "sequences" (map sequenceRow items))
          , ("sequences/1551852/subscribers", page "subscribers" [])
          , ("forms/5502985/subscribers", page "subscribers" [subscriber "active"])
          , ("subscribers/19", AE.object ["subscriber" AE..= subscriber status])
          ]
            <> [("sequences/" <> show i <> "/emails", AE.object ["emails" AE..= ([message fields] :: [AE.Value])]) | (i, (_, fields)) <- items]
        run delta status = do
          let fixture _ url = pure $ AE.encode <$> (L.stripPrefix "https://api.kit.com/v4/" url >>= (\path -> lookup path (endpoints status)))
          (requests, ()) <- runTestBgRecordingHTTP (addUTCTime delta frozenTime) hosted $ withHTTPResponses fixture Hosted.refresh
          pure [url | (url, _) <- requests, "/subscribers/19" `T.isSuffixOf` url, "/sequences/" `T.isInfixOf` url]
    run 0 "cancelled" `shouldReturn` []
    length <$> run 901 "active" `shouldReturn` 1
    run 1802 "active" `shouldReturn` []
    dbOne @_ @Bool tr "SELECT confirmed FROM projects.activation_deliveries WHERE subscriber=? AND action='welcome'" (Only (19 :: Int)) `shouldReturn` True

  it "onboarding activation uses real traffic and reserves each email once across workers" \tr -> do
    let run :: ATBackgroundCtx a -> IO a
        run = runTestBackground frozenTime tr.trATCtx
        ago n = addUTCTime (-(86400 * n)) frozenTime
        address = "member@example.test"
        owner = Hosted.Subscriber 19 address "active" (ago 6)
        next = Hosted.eligible frozenTime (ago 7) False owner []
    pid <- createTestProject tr "activation"
    dbExec tr "UPDATE projects.projects SET created_at=? WHERE id=?" (ago 6, pid)
    run (traverse Hosted.claim [frozenTime, frozenTime, addUTCTime 901 frozenTime]) `shouldReturn` [True, False, True]
    run (replicateM 2 $ Hosted.reserve 19 Hosted.Choose frozenTime) `shouldReturn` [True, False]
    dbOne @_ @Bool tr "SELECT confirmed FROM projects.activation_deliveries WHERE subscriber=?" (Only (19 :: Int)) `shouldReturn` False
    let current = run (Hosted.cohort frozenTime) >>= maybe (fail "Project absent from cohort") pure . find (\p -> p.pid == pid)
    p <- current
    let starting = p{Hosted.recipient = Just address}
        installed = starting{Hosted.installed = True}
        linked = installed{Hosted.linked = True}
    map next [starting, installed, linked, linked{Hosted.prompt = Just frozenTime}, linked{Hosted.pending = True}, linked{Hosted.ready = Just frozenTime}, starting{Hosted.usage = True}]
      `shouldBe` [Just Hosted.Start, Just Hosted.Choose, Just Hosted.Instrument, Nothing, Nothing, Just Hosted.Review, Nothing]
    Hosted.eligible frozenTime (ago 7) False owner{Hosted.state = "cancelled"} [] starting `shouldBe` Nothing
    Hosted.eligible frozenTime frozenTime True owner [] starting `shouldBe` Just Hosted.Start
    Hosted.eligible frozenTime frozenTime True owner [("welcome", ago 2)] starting `shouldBe` Nothing
    Hosted.eligible frozenTime (ago 7) False owner [("welcome", frozenTime)] starting `shouldBe` Nothing
    apiKey <- createTestAPIKey tr pid "activation"
    ingestTrace tr apiKey "GET /orders" (ago 1)
    live <- current
    Hosted.stage live `shouldBe` Hosted.Github
    Hosted.stage live{Hosted.linked = True} `shouldBe` Hosted.Explore
    let cfg = tr.trATCtx.config{Config.hostUrl = "https://app.monoscope.tech/", Config.environment = Config.Prod, Config.enableHostedActivation = True, Config.convertkitApiKey = ""}
    Config.hostedKitKey cfg `shouldBe` Nothing
    runTestBackground frozenTime tr.trATCtx{Config.config = cfg{Config.hostUrl = "https://self.example/"}} Hosted.refresh

  it "onboarding walks one project from profile to its first event, a plan and every activation milestone" \tr0 -> do
    (tr, pid) <- onboarded tr0
    let step s = call tr (Onboarding.onboardingGetH pid (Just s)) <&> \(Onboarding.OnboardingGet (PageCtx _ d)) -> d
        redirect h = lookupResponseHeader @"HX-Redirect" h
        trigger h = lookupResponseHeader @"HX-Trigger" h
        noRedirect = MissingHeader :: ResponseHeader "HX-Redirect" Text
        infoStep =
          step Onboarding.Info >>= \case
            Onboarding.InfoStep{..} -> (companyName, companySize, foundUsFrom) `shouldBe` ("ACME Corp", "11 - 25", "google")
            _ -> expectationFailure "expected InfoStep"
    (infoHeaders, _) <- testServant tr $ Onboarding.onboardingInfoPostH pid Onboarding.OnboardingInfoForm{firstName = "John", lastName = "Doe", companyName = "ACME Corp", companySize = "11 - 25", whereDidYouHearAboutUs = "google"}
    redirect infoHeaders `shouldBe` Header ("/p/" <> pid.toText <> "/onboarding?step=Survey")
    infoStep
    (surveyHeaders, _) <- testServant tr $ Onboarding.onboardingConfPostH pid Onboarding.OnboardingConfForm{location = "usa", functionality = ["logs", "analytics"]}
    redirect surveyHeaders `shouldBe` Header ("/p/" <> pid.toText <> "/onboarding?step=NotifChannel")
    step Onboarding.Survey >>= \case
      Onboarding.SurveyStep{..} -> (location, sort functionality) `shouldBe` ("usa", ["analytics", "logs"])
      _ -> expectationFailure "expected SurveyStep"
    -- The survey merges into the same `questions` blob (a jsonb `||`), so the info answers survive it.
    infoStep
    Onboarding.OnboardingPhoneEmailsPost postedPid postedEmails _ <- call tr $ Onboarding.phoneEmailPostH pid Onboarding.NotifChannelForm{phoneNumber = "+1234567890", emails = ["team@example.com", "alerts@example.com"]}
    -- The signed-in member is always included.
    (postedPid, sort (V.toList postedEmails)) `shouldBe` (pid, ["alerts@example.com", "team@example.com", "test@monoscope.tech"])
    step Onboarding.NotifChannel >>= \case
      Onboarding.NotifChannelStep{..} -> (phoneNumber, sort (V.toList emails)) `shouldBe` ("+1234567890", ["alerts@example.com", "team@example.com"])
      _ -> expectationFailure "expected NotifChannelStep"

    -- No events yet: the automatic check stays silent and swaps in a fresh poller; Confirm & Proceed toasts.
    let checked lang = runAuthHandler tr (Onboarding.checkIntegrationGet pid lang) >>= maybe (fail "integration check refused") (\h -> let Done c = getResponse h in pure (h, c)) . matchUnion @(RespHeaders (Done Onboarding.IntegrationCheck))
    (automatic, waiting) <- checked (Just "Javascript")
    (waiting, trigger automatic, redirect automatic) `shouldBe` (Onboarding.AwaitingEvents pid "Javascript", Header ("{}" :: Text), noRedirect)
    goldenHtml "onboarding-integration-waiting" waiting
    call tr (Onboarding.checkIntegrationGet pid Nothing) `shouldReturn` Left Onboarding.NoEventsYet

    apiKey <- createTestAPIKey tr pid "integration-test-key"
    eventTime <- getCurrentTime
    Hasql.setTestTime tr.trTestClock (addUTCTime 2 eventTime)
    ingestTrace tr apiKey "monoscope.onboarding.verify" (addUTCTime (-3) eventTime)
    (_, probe) <- checked (Just "onboarding")
    renderT probe `shouldSatisfy` T.isInfixOf "Waiting for your first event"
    ingestTrace tr apiKey "onboarding-first-span" eventTime
    -- The first verification carries the project's one-time ad activation instead of a toast.
    (verifiedHeaders, preview) <- checked (Just "onboarding")
    renderT preview `shouldContainAll` ["Trace received", "test-service", "onboarding-first-span", "100.0 ms", "Inspect trace", "log_explorer?query=", "trace_id", "target=\"_blank\""]
    ingestTrace tr apiKey "GET /orders" (addUTCTime 1 eventTime)
    (repeatHeaders, stream) <- checked (Just "onboarding")
    renderT stream `shouldContainAll` ["GET /orders", "onboarding-first-span", "app-activity"]
    trigger repeatHeaders `shouldBe` Header ("{}" :: Text)
    Hasql.setTestTime tr.trTestClock (addUTCTime 610 eventTime)
    (_, earlier) <- checked (Just "onboarding")
    renderT earlier `shouldContainAll` ["Your app has sent data", "Open Explorer", "hx-trigger", "app-activity"]
    Hasql.setTestTime tr.trTestClock (addUTCTime 2 eventTime)
    offline <- createTestProject tr "closed onboarding"
    offlineKey <- createTestAPIKey tr offline "offline"
    ingestTrace tr offlineKey "GET /offline" eventTime
    runQueryEffect tr $ Activation.captureTraffic (addUTCTime 1 eventTime)
    runQueryEffect tr (Activation.reachedMilestone offline Activation.AppTraffic) `shouldReturn` True
    (_, verified) <- checked (Just "Javascript")
    (verified, trigger verifiedHeaders, redirect verifiedHeaders) `shouldBe` (Onboarding.Verified, Header ("{\"adConversion\":{\"value\":[{\"id\":\"" <> pid.toText <> "\",\"name\":\"activated\"}]}}" :: Text), noRedirect)
    goldenHtml "onboarding-integration-verified" verified
    -- TF-only deployments write no Postgres telemetry: an event behind the "timefusion" pool
    -- (a schema search_path routes otel_logs_and_spans to) still verifies a project with none.
    tfOnly <- createTestProject tr "tf-only"
    db <- dbOne @_ @Text tr [sql|CREATE SCHEMA tf_only; CREATE TABLE tf_only.otel_logs_and_spans (project_id text, context___span_id text, timestamp timestamptz); INSERT INTO tf_only.otel_logs_and_spans VALUES (?, 'span-1', ?); SELECT current_database()|] (tfOnly.toText, eventTime)
    connInfo <- testConnInfo
    bracket (mkHasqlPool 1 $ PGS.postgreSQLConnectionString (connInfo $ toString db) <> " options='-c search_path=tf_only'") OHasql.release \tfPool -> do
      let ctx = tr.trATCtx
      Right tfVerified <- call tr{trATCtx = ctx{Config.hasqlTimefusionPool = tfPool}} $ Onboarding.checkIntegrationGet tfOnly (Just "Javascript")
      goldenHtml "onboarding-integration-verified" tfVerified
    (integratedHeaders, integrated) <- checked Nothing
    (integrated, redirect integratedHeaders) `shouldBe` (Onboarding.ProceedToPricing pid, Header ("/p/" <> pid.toText <> "/onboarding?step=Pricing"))
    step Onboarding.Integration >>= \case
      Onboarding.IntegrationStep _ stepApiKey -> stepApiKey `shouldNotBe` "<API_KEY>"
      _ -> expectationFailure "expected IntegrationStep"
    let around' d = toText $ iso8601Show $ addUTCTime d eventTime
    events <- call tr $ Log.logExplorerDataH pid def{Log.query = Just "span_name == \"onboarding-first-span\"", Log.from = Just (around' (-60)), Log.to = Just (around' 60)}
    V.length events.logsData `shouldBe` 1

    replicateM_ 2 $ void $ runAuthHandler tr $ Onboarding.promptCopiedH pid
    _ <- testServant tr $ Dashboards.dashboardsPostH pid Dashboards.DashboardForm{file = "", teams = [], title = "First dashboard", fileDir = Nothing, copyWidgetId = Nothing, sourceDashboardId = Nothing, widgetJson = Nothing}
    _ <- testServant tr $ Monitors.alertUpsertPostH pid firstMonitor
    dbExec tr [sql|UPDATE projects.teams SET notify_emails = ARRAY['activation@example.com'] WHERE project_id = ? AND is_everyone AND deleted_at IS NULL|] (Only pid)
    (testNotifications, _) <- testServantWithNotifications tr $ Settings.notificationsTestPostH pid Settings.TestForm{Settings.issueType = "runtime_exception", Settings.channel = Settings.TCEmail, Settings.teamId = Nothing}
    length testNotifications `shouldBe` 1
    dbQuery tr [sql|SELECT milestone FROM projects.activation_milestones WHERE project_id = ? ORDER BY milestone|] (Only pid)
      `shouldReturn` map Only ["app_traffic", "dashboard_created", "ingest_verified", "monitor_created", "notification_test_sent", "prompt_copied" :: Text]

    -- Steps were once recorded by a read-modify-write of the whole array, discarding a step
    -- completed in between; a pricing write must keep it. The conversion service failing must
    -- not block the project's redirect either.
    _ <- runQueryEffect tr $ Projects.completeOnboardingStep pid "explored_logs"
    let configured = tr{trATCtx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.convertkitApiKey = "test-key"}}}
    call configured (interpose @HTTP (\_ _ -> throwIO $ userError "conversion service unavailable") $ CreateProject.pricingUpdateH pid def{CreateProject.isOnboarding = Just True})
      `shouldReturn` Right (CreateProject.PricingOnboarded pid)
    project <- projectOf tr pid
    (project.paymentPlan, sort (V.toList project.onboardingStepsCompleted)) `shouldBe` ("Free", ["Info", "Integration", "NotifChannel", "Pricing", "QuickStart", "Survey", "created_monitor", "explored_logs"])
    landing <- toBaseServantResponse tr $ atAuthToBase tr.trSessAndHeader $ Dashboards.entrypointRedirectGetH "_overview.yaml" pid []

    -- The form's order id was spliced into the provider URL, and its subscription could already
    -- pay for another project: one admin metered their usage onto someone else's bill.
    other <- createTestProject tr "billed elsewhere"
    dbExec tr [sql|UPDATE projects.projects SET first_sub_item_id = '7001' WHERE id = ?|] (Only other)
    -- test/golden/…orders_42… answers with that subscription item.
    let pricing o = call tr $ CreateProject.pricingUpdateH pid def{CreateProject.orderIdM = Just o}
    pricing "42/../x" `shouldReturn` Left CreateProject.SubscriptionLookupFailed
    pricing "42" `shouldReturn` Left CreateProject.SubscriptionBilledElsewhere
    -- pricingUpdateH_inactiveOrder_doesNotRestorePaidPlan: a downgrade keeps the order's ids, and
    -- re-posting an expired or refunded order put the project straight back on the paid plan.
    pricing "43" `shouldReturn` Left CreateProject.SubscriptionNotActive
    -- The signed subscription_created webhook already bound order 44's subscription to `other`.
    dbExec tr [sql|INSERT INTO apis.subscriptions (project_id, subscription_id, order_id, first_sub_id, product_name, user_email) VALUES (?, 74, 44, 7004, 'Pro', 'o@example.com') ON CONFLICT (subscription_id) DO UPDATE SET project_id = EXCLUDED.project_id|] (Only other.toText)
    pricing "44" `shouldReturn` Left CreateProject.SubscriptionBilledElsewhere
    -- billing_pricingUpdateHUnboundOrderId_isRefused: a live order no project held yet was taken by
    -- whichever admin posted its id first. It now needs this project's checkout or the buyer's email.
    pricing "45" `shouldReturn` Left CreateProject.SubscriptionNotBound
    (.paymentPlan) <$> projectOf tr pid `shouldReturn` "Free"
    dbExec tr [sql|INSERT INTO apis.subscriptions (project_id, subscription_id, order_id, first_sub_id, product_name, user_email) VALUES (?, 75, 45, 7005, 'Pro', 'buyer@example.com')|] (Only pid.toText)
    pricing "45" >>= (`shouldSatisfy` isRight)
    pricing "46" >>= (`shouldSatisfy` isRight)
    (.firstSubItemId) <$> projectOf tr pid `shouldReturn` Just "7006"
    lookupResponseHeader @"Location" landing `shouldSatisfy` \case Header l -> ("/p/" <> pid.toText <> "/dashboards/") `T.isPrefixOf` l; _ -> False

  it "onboardingFree_doesNotEmailNewUsersThatTheirSubscriptionWasCancelled" \tr0 -> do
    (tr, pid) <- onboarded tr0
    notices <- newIORef []
    void $ runAsBaseRecordingHTTP tr $ atAuthToBaseTest notices tr.trSessAndHeader $ CreateProject.pricingUpdateH pid def
    (.paymentPlan) <$> projectOf tr pid `shouldReturn` "Free"
    sent <- readIORef notices
    [email.subject | EmailNotification email <- sent, "Plan downgraded" `T.isInfixOf` email.subject] `shouldBe` []

  it "onboardingAlerts_savesEmailAndPhoneTogetherAndKeepsInvalidInputOnTheForm" \tr0 -> do
    (tr, pid) <- onboarded tr0
    let submit phone = call tr (Onboarding.onboardingAlertsPostH pid (Onboarding.NotifChannelForm phone ["alerts@example.com"]))
    submit "+1 202 555 0145" `shouldReturn` Right (Onboarding.OnboardingRedirect $ urls.homeGet pid)
    Onboarding.OnboardingGet (PageCtx _ (Onboarding.AlertsStep{alertsPhone, alertsEmails})) <- call tr (Onboarding.onboardingGetH pid (Just Onboarding.Alerts))
    (alertsPhone, V.toList alertsEmails) `shouldBe` ("+12025550145", ["alerts@example.com"])
    submit "invalid" `shouldReturn` Left Onboarding.InvalidAlertPhone

  it "onboardingRepo_resumesAnInstallationAtItsPickerBeforeOfferingSetupPRs" \tr0 -> do
    (tr, pid) <- onboarded tr0
    let screen = renderT <$> call tr (Onboarding.onboardingGetH pid (Just Onboarding.AutoInstrument))
    Just account <- runQueryEffect tr $ GitSync.upsertGitHubCredential (encodeUtf8 tr.trATCtx.config.apiKeyEncryptionSecretKey) pid Git.GitHub Nothing "northwind" (Just 987654) Nothing
    screen >>= (`shouldContainAll` ["Step 2 of 3", "Which repository runs your app?", "Choose a repository to continue", "Once you select a repository", "Auto Fix", "Auto Improve", "Continue without a repository", "hx-get=\"" <> urls.repositoryConnectGet pid (Just account.id), "hx-select=\"#repository-connect-content\""])
    void $ runQueryEffect tr $ GitSync.connectRepository pid account.id (Git.GitRepo "northwind/checkout" "checkout" True "main")
    screen >>= (`shouldContainAll` ["1 repository connected", "northwind/checkout", "Copy setup prompt", "Let Monoscope set it up", "Request setup PR", "Waiting for your first event", "Connect your coding agent with MCP", "id=\"mcp-server-url\""])
    runQueryEffect tr (Activation.reachedMilestone pid Activation.SetupReached) `shouldReturn` True

  it "onboardingQuickStart_resumesAfterSavedStepsAndKeepsBackNavigation" \tr0 -> do
    (tr, pid) <- onboarded tr0
    let screen target = renderT <$> call tr (Onboarding.onboardingGetH pid target)
    screen Nothing >>= (`shouldNotSatisfy` T.isInfixOf "monitorErrors")
    void $ concurrentlyAtProjectLock tr pid $ testServant tr $ Onboarding.onboardingQuickStartPostH pid (Onboarding.QuickStartForm "Acme" "eu" "repositories")
    screen Nothing >>= (`shouldContainAll` ["Step 2 of 3", "Connect GitHub"])
    screen (Just Onboarding.QuickStart) >>= (`shouldContainAll` ["Step 1 of 3", "Acme"])
    -- Projects that finished alerts while the plan picker still blocked Home resume there, one click from Home.
    void $ runQueryEffect tr $ Projects.completeOnboardingStep pid "Alerts"
    screen Nothing >>= (`shouldContainAll` ["Step 3 of 3", "How should we notify you"])

  it "redesigned quick-start onboarding saves name/region, creates uptime checks, and queues durable repo instrumentation" \tr0 -> do
    (tr, pid) <- onboarded tr0
    let step m = call tr (Onboarding.onboardingGetH pid m) <&> \(Onboarding.OnboardingGet (PageCtx _ d)) -> d
    -- The project starts named from the email, so setup opens on connecting code
    step Nothing >>= \case
      Onboarding.InstrumentHubStep{} -> pass
      other -> expectationFailure $ "expected InstrumentHubStep, got " <> show other
    projectOf tr pid >>= (`shouldNotBe` "Onboarding Project") . (.title)
    -- Submitting QuickStart saves project name + region and routes to MonitorUrl
    (qsHeaders, _) <- testServant tr $ Onboarding.onboardingQuickStartPostH pid Onboarding.QuickStartForm{projectName = "Acme Cloud", location = "eu", next = "url"}
    lookupResponseHeader @"HX-Redirect" qsHeaders `shouldBe` Header ("/p/" <> pid.toText <> "/onboarding?step=MonitorUrl")
    -- Creating uptime checks also creates an internal status page
    created <- call tr $ Onboarding.onboardingCreateUptimesPostH pid Onboarding.CreateUptimesForm{projectName = Nothing, selected = ["{\"url\":\"https://api.acme.com/health\",\"name\":\"Acme Health\",\"expectedStatus\":200}"]}
    length created.createdChecks `shouldBe` 1
    created.createdStatusPage `shouldSatisfy` isJust
    project <- projectOf tr pid
    project.title `shouldBe` "Acme Cloud"
    project.paymentPlan `shouldBe` "ONBOARDING"
    -- onboardingFinish_landsOnHomeOnFreeWithDefaultAlerting: finishing used to stop on the plan picker,
    -- and Home refused every project still on ONBOARDING, so most new projects never saw their data.
    let defaults = dbQuery tr [sql|SELECT alert_config->>'title', ? = ANY(teams) FROM monitors.query_monitors WHERE project_id = ? ORDER BY 1|]
    Just everyone <- runQueryEffect tr $ ProjectMembers.getEveryoneTeam pid
    -- newProject_startedWithNoAlertRecipients: the creator was never added, so alerts were mailed to nobody.
    everyone.notify_emails `shouldBe` ["test@monoscope.tech"]
    replicateM_ 2 do
      (finishHeaders, _) <- testServant tr $ Onboarding.onboardingFinishPostH pid
      lookupResponseHeader @"HX-Redirect" finishHeaders `shouldBe` Header (urls.homeGet pid)
    (.paymentPlan) <$> projectOf tr pid `shouldReturn` "Free"
    defaults (everyone.id, pid) `shouldReturn` [("Error rate above 5%" :: Text, True), ("p95 latency above 2s", True)]
    dbOne @_ @Int tr [sql|SELECT count(*)::int FROM apis.status_pages WHERE project_id = ? AND visibility = 'internal'|] (Only pid) `shouldReturn` 1
    -- Defaults are not the member's own monitor.
    runQueryEffect tr (Activation.reachedMilestone pid Activation.MonitorCreated) `shouldReturn` False
    void $ call tr $ Home.homeGetH pid
    -- Starting durable auto-instrumentation creates a persisted run visible via status endpoint
    started <- call tr $ Onboarding.onboardingStartInstrumentPostH pid Onboarding.StartInstrumentForm{repoFullName = "acme/api", branch = Just "main", targetKind = Just "backend", rootPath = Nothing}
    run <- maybe (fail "expected instrumentation run") pure started.statusRun
    for_ [Nothing, Just run.id] \selection -> do
      fetched <- call tr $ Onboarding.onboardingInstrumentStatusGetH pid selection
      (.id) <$> fetched.statusRun `shouldBe` Just run.id
    runQueryEffect tr (OI.getRun testPid run.id) >>= (`shouldSatisfy` isNothing)
    -- One run at a time on every plan; unpaid projects get one PR and 3 attempts a day
    let start = (.statusRefusal) <$> call tr (Onboarding.onboardingStartInstrumentPostH pid Onboarding.StartInstrumentForm{repoFullName = "acme/api", branch = Nothing, targetKind = Nothing, rootPath = Nothing})
        failRuns = dbExec tr [sql|UPDATE projects.onboarding_instrument_runs SET status = 'failed' WHERE project_id = ?|] (Only pid)
    start `shouldReturn` Just OI.RunInProgress
    (failRuns >> start) `shouldReturn` Nothing
    (failRuns >> start) `shouldReturn` Nothing
    (failRuns >> start) `shouldReturn` Just OI.UnpaidDailyLimit
    dbExec tr [sql|UPDATE projects.onboarding_instrument_runs SET pr_url = 'https://github.com/acme/api/pull/1', created_at = created_at - INTERVAL '2 days' WHERE project_id = ?|] (Only pid)
    start `shouldReturn` Just OI.UnpaidPrUsed
    rendered <- renderT <$> call tr (Onboarding.onboardingStartInstrumentPostH pid Onboarding.StartInstrumentForm{repoFullName = "acme/api", branch = Nothing, targetKind = Nothing, rootPath = Nothing})
    rendered `shouldSatisfy` T.isInfixOf "Free projects include one setup PR"
    dbExec tr [sql|UPDATE projects.projects SET payment_plan = 'Startup' WHERE id = ?|] (Only pid)
    start `shouldReturn` Nothing
    start `shouldReturn` Just OI.RunInProgress
    -- A monorepo run is scoped to the chosen service folder; without GitHub the picker falls back to the root
    failRuns
    scoped <- call tr $ Onboarding.onboardingStartInstrumentPostH pid Onboarding.StartInstrumentForm{repoFullName = "acme/api", branch = Nothing, targetKind = Nothing, rootPath = Just " /services/api/ "}
    (.rootPath) <$> scoped.statusRun `shouldBe` Just "services/api"
    renderT <$> call tr (Onboarding.onboardingServiceRootsGetH pid (Just "acme/api")) >>= (`shouldSatisfy` T.isInfixOf "will start from its root")
    -- onboardingSnippet_fullKey_isNeverShown: the hub's browser snippet ships its key in a public bundle,
    -- and it showed whichever active key came first, a full-access one included.
    dbExec tr [sql|UPDATE projects.project_api_keys SET key_scope = 'full' WHERE project_id = ?|] (Only pid)
    step (Just Onboarding.Instrument) >>= \case
      Onboarding.InstrumentHubStep{apiKey = k} -> dbOne @_ @Text tr [sql|SELECT key_scope FROM projects.project_api_keys WHERE key_prefix = ?|] (Only k) `shouldReturn` "ingest"
      other -> expectationFailure $ "expected InstrumentHubStep, got " <> show other

  it "onboardingInstrument_concurrentStartsAdmitOneRun" \tr0 -> do
    (tr, pid) <- onboarded tr0
    let start = (.statusRefusal) <$> call tr (Onboarding.onboardingStartInstrumentPostH pid Onboarding.StartInstrumentForm{repoFullName = "acme/api", branch = Nothing, targetKind = Nothing, rootPath = Nothing})
    refusals <- concurrentlyAtProjectLock tr pid start
    length (filter isNothing [fst refusals, snd refusals]) `shouldBe` 1
    length (filter (== Just OI.RunInProgress) [fst refusals, snd refusals]) `shouldBe` 1
    dbOne tr [sql|SELECT COUNT(*) FROM projects.onboarding_instrument_runs WHERE project_id = ?|] (Only pid) `shouldReturn` (1 :: Int)

  it "onboardingInstrument_enqueueFailureDoesNotStrandAQueuedRun" \tr0 -> do
    (tr, pid) <- onboarded tr0
    let start = call tr $ Onboarding.onboardingStartInstrumentPostH pid Onboarding.StartInstrumentForm{repoFullName = "acme/api", branch = Nothing, targetKind = Nothing, rootPath = Nothing}
    dbExec
      tr
      [sql|CREATE FUNCTION reject_instrument_job() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN
      IF NEW.payload->>'tag' = 'OnboardingInstrument' THEN RAISE EXCEPTION 'injected enqueue failure'; END IF;
      RETURN NEW; END $$;
      CREATE TRIGGER reject_instrument_job BEFORE INSERT ON background_jobs FOR EACH ROW EXECUTE FUNCTION reject_instrument_job();|]
      ()
    tryAny start >>= (`shouldSatisfy` isLeft)
    dbOne tr [sql|SELECT COUNT(*) FROM projects.onboarding_instrument_runs WHERE project_id = ?|] (Only pid) `shouldReturn` (0 :: Int)
    dbExec tr "DROP TRIGGER reject_instrument_job ON background_jobs" ()
    (.statusRefusal) <$> start `shouldReturn` Nothing
    dbOne tr [sql|SELECT COUNT(*) FROM background_jobs WHERE payload->>'tag' = 'OnboardingInstrument'|] () `shouldReturn` (1 :: Int)

  it "onboardingInstrument_admissionUsesTheCurrentPlanAfterAPlanChange" \tr0 -> do
    (tr, pid) <- onboarded tr0
    let plan name = dbExec tr [sql|UPDATE projects.projects SET payment_plan = ? WHERE id = ?|] (name :: Text, pid)
        start session = call session $ Onboarding.onboardingStartInstrumentPostH pid Onboarding.StartInstrumentForm{repoFullName = "acme/api", branch = Nothing, targetKind = Nothing, rootPath = Nothing}
        complete result = for_ result.statusRun \run ->
          runQueryEffect tr do
            OI.updateRunProgress run.id OI.RunVerifying "test" [] "" []
            OI.queuePublication run.id (OI.PatchPlan "test" "test" [OI.PatchFile "otel.yaml" "test"]) [] "" [] frozenTime
            OI.completeRun run.id [] "https://github.com/acme/api/pull/1" 1
    plan "Free"
    freeSession <- fresh tr
    start freeSession >>= complete
    plan "Startup"
    upgraded <- start freeSession
    upgraded.statusRefusal `shouldBe` Nothing
    complete upgraded
    paidSession <- fresh tr
    plan "Free"
    (.statusRefusal) <$> start paidSession `shouldReturn` Just OI.UnpaidPrUsed

  it "onboardingInstrument_preparationRedeliveryDoesNotEraseAPatchAwaitingPublication" \tr0 -> do
    (tr, pid) <- onboarded tr0
    started <- call tr $ Onboarding.onboardingStartInstrumentPostH pid Onboarding.StartInstrumentForm{repoFullName = "acme/api", branch = Nothing, targetKind = Nothing, rootPath = Nothing}
    run <- maybe (fail "expected instrumentation run") pure started.statusRun
    let phases = OI.initialPhases "acme/api"
        statusPage = call tr $ Onboarding.onboardingInstrumentStatusGetH pid (Just run.id)
        patch = OI.PatchPlan "saved stack" "saved summary" [OI.PatchFile "otel.yaml" "verified contents"]
        publicationJobs = dbQuery @_ @(Only (Aeson BJ.BgJobs)) tr [sql|SELECT payload FROM background_jobs WHERE payload->>'tag' = 'PublishOnboardingInstrument'|] ()
    dbExec
      tr
      [sql|CREATE FUNCTION reject_publication_job() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN
      IF NEW.payload->>'tag' = 'PublishOnboardingInstrument' THEN RAISE EXCEPTION 'injected enqueue failure'; END IF;
      RETURN NEW; END $$;
      CREATE TRIGGER reject_publication_job BEFORE INSERT ON background_jobs FOR EACH ROW EXECUTE FUNCTION reject_publication_job();|]
      ()
    runQueryEffect tr do
      OI.queuePublication run.id patch phases "verified patch" [] frozenTime
      OI.completeRun run.id phases "https://github.com/acme/api/pull/1" 1
    dbOne tr [sql|SELECT status FROM projects.onboarding_instrument_runs WHERE id = ?|] (Only run.id) `shouldReturn` ("queued" :: Text)
    length <$> publicationJobs `shouldReturn` 0
    runQueryEffect tr $ OI.updateRunProgress run.id OI.RunVerifying "saved stack" phases "verified patch" []
    tryAny (runQueryEffect tr $ OI.queuePublication run.id patch phases "verified patch" [] frozenTime) >>= (`shouldSatisfy` isLeft)
    dbQuery tr [sql|SELECT status, verified_event_at FROM projects.onboarding_instrument_runs WHERE id = ?|] (Only run.id) `shouldReturn` [("verifying" :: Text, Nothing :: Maybe UTCTime)]
    length <$> publicationJobs `shouldReturn` 0
    dbExec tr "DROP TRIGGER reject_publication_job ON background_jobs" ()
    runQueryEffect tr $ OI.queuePublication run.id patch phases "verified patch" [] frozenTime
    before <- renderT <$> statusPage
    jobs <- publicationJobs
    map (\(Only (Aeson job)) -> AE.toJSON job) jobs `shouldBe` [AE.toJSON $ BJ.PublishOnboardingInstrument pid run.id patch]
    runTestBgNoReset tr $ BJ.processBackgroundJob tr.trATCtx (BJ.OnboardingInstrument pid run.id)
    runQueryEffect tr do
      OI.queuePublication run.id (OI.PatchPlan "replacement" "replacement" []) [] "wrong patch" [] frozenTime
      OI.updateRunProgress run.id OI.RunCloning "stale" [] "stale" []
      OI.failRun run.id OI.RunCloning [] "stale failure" "stale failure"
    (fmap (.status) . (.statusRun)) <$> statusPage `shouldReturn` Just OI.RunOpeningPr
    renderT <$> statusPage `shouldReturn` before
    map (\(Only (Aeson job)) -> AE.toJSON job) <$> publicationJobs `shouldReturn` [AE.toJSON $ BJ.PublishOnboardingInstrument pid run.id patch]

  it "onboardingWorker_exhaustionSettlesOnlyTheStageThatStillOwnsTheRun" \tr0 -> do
    (tr, pid) <- onboarded tr0
    dbExec tr [sql|UPDATE projects.projects SET payment_plan = 'Startup' WHERE id = ?|] (Only pid)
    for_ [(stage, timeout, retired) | stage <- [OI.Preparing, OI.Publishing], timeout <- [False, True], retired <- [False, True]] \(stage, timedOut, retired) -> do
      run <- runQueryEffect tr (OI.createRun pid Nothing "acme/api" "main" "backend" "") >>= either (fail . show) pure
      let publishing = stage == OI.Publishing
          plan = OI.PatchPlan "saved stack" "saved summary" [OI.PatchFile "otel.yaml" "verified contents"]
          phase = OI.PhaseItem (if publishing then "pr" else "verify") "Active setup stage" OI.PhaseRunning Nothing
          payload = Aeson $ AE.toJSON $ if publishing then BJ.PublishOnboardingInstrument pid run.id plan else BJ.OnboardingInstrument pid run.id
          instrumentationStatus = fmap (fmap (.status)) $ runQueryEffect tr $ OI.getRun pid run.id
          jobState = dbOne @_ @Text tr [sql|SELECT status::text FROM background_jobs WHERE payload = ?|] (Only payload)
      runQueryEffect tr do
        OI.updateRunProgress run.id OI.RunVerifying "saved stack" [phase] "saved patch" []
        when publishing $ OI.queuePublication run.id plan [phase] "saved patch" [] frozenTime
      threads <- newIORef mempty
      let configured = BJ.jobsWorkerConfig tr.trLogger tr.trATCtx tr.trTracerProvider Nothing
          worker = configured{OddJobs.cfgDefaultJobTimeout = if timedOut then 0 else 30, OddJobs.cfgJobRunner = \_ -> if timedOut then threadDelay 1_000_000 else throwIO $ userError "injected onboarding failure", OddJobs.cfgLogger = \_ _ -> pass}
          step = do
            dbExec tr [sql|UPDATE background_jobs SET run_at = clock_timestamp() + interval '1 day' WHERE payload <> ? AND status IN ('queued', 'retry')|] (Only payload)
            Just attempt <- runReaderT (OddJobs.pollRunJob "onboarding-exhaustion-regression" Nothing) $ OddJobs.RunnerEnv worker threads
            void $ tryAny $ wait attempt
      dbExec tr [sql|UPDATE background_jobs SET attempts = ?, run_at = clock_timestamp() - interval '1 second' WHERE payload = ?|] (worker.cfgDefaultMaxAttempts - 2, payload)
      step
      (,) <$> jobState <*> instrumentationStatus `shouldReturn` ("retry", Just $ if publishing then OI.RunOpeningPr else OI.RunVerifying)
      when retired
        $ runQueryEffect tr
        $ if publishing
          then OI.completeRun run.id [phase{OI.state = OI.PhaseDone}] "https://github.com/acme/api/pull/17" 17
          else OI.queuePublication run.id plan [phase{OI.key = "pr"}] "saved patch" [] frozenTime
      dbExec tr [sql|UPDATE background_jobs SET run_at = clock_timestamp() - interval '1 second' WHERE payload = ?|] (Only payload)
      step
      (,) <$> jobState <*> instrumentationStatus `shouldReturn` ("failed", Just $ if not retired then OI.RunFailed else if publishing then OI.RunCompleted else OI.RunOpeningPr)
      final <- runQueryEffect tr (OI.getRun pid run.id) >>= maybe (fail "expected retained run") pure
      map (.state) (getAeson final.phases) `shouldBe` [if not retired then OI.PhaseFailed else if publishing then OI.PhaseDone else OI.PhaseRunning]
      final.errorSummary `shouldBe` if retired then Nothing else Just "The setup agent stopped after exhausting its worker retries. Saved results remain available."
      dbOne tr [sql|SELECT diff_preview FROM projects.onboarding_instrument_runs WHERE id = ?|] (Only run.id) `shouldReturn` ("saved patch" :: Text)

      when (retired && not publishing) $ runQueryEffect tr $ OI.completeRun run.id [] "https://github.com/acme/api/pull/17" 17

  it "onboardingInstrument_terminalRunsSurviveJobRedeliveryAndStaleProgress" \tr0 -> do
    (tr, pid) <- onboarded tr0
    dbExec tr [sql|UPDATE projects.projects SET payment_plan = 'Startup' WHERE id = ?|] (Only pid)
    for_ [OI.RunCompleted, OI.RunFailed] \terminal -> do
      started <- call tr $ Onboarding.onboardingStartInstrumentPostH pid Onboarding.StartInstrumentForm{repoFullName = "acme/api", branch = Nothing, targetKind = Nothing, rootPath = Nothing}
      run <- maybe (fail "expected instrumentation run") pure started.statusRun
      let phases = map (\p -> p{OI.state = if terminal == OI.RunCompleted then OI.PhaseDone else if p.key == "clone" then OI.PhaseFailed else OI.PhasePending}) $ OI.initialPhases "acme/api"
          finish status =
            runQueryEffect tr
              $ if status == OI.RunCompleted
                then do
                  OI.updateRunProgress run.id OI.RunVerifying "test" phases "saved diff" []
                  OI.queuePublication run.id (OI.PatchPlan "test" "test" [OI.PatchFile "otel.yaml" "test"]) phases "saved diff" [] frozenTime
                  OI.completeRun run.id phases "https://github.com/acme/api/pull/1" 1
                else OI.failRun run.id OI.RunQueued phases "saved failure" "saved details"
          statusPage = call tr $ Onboarding.onboardingInstrumentStatusGetH pid (Just run.id)
      finish terminal
      before <- renderT <$> statusPage
      for_ [BJ.OnboardingInstrument pid run.id, BJ.PublishOnboardingInstrument pid run.id (OI.PatchPlan "stale" "stale" [])] \job -> runTestBgNoReset tr $ BJ.processBackgroundJob tr.trATCtx job
      after <- statusPage
      ((.status) <$> after.statusRun) `shouldBe` Just terminal
      renderT after `shouldBe` before
      runQueryEffect tr $ OI.updateRunProgress run.id OI.RunCloning "stale stack" phases "stale diff" []
      finish $ if terminal == OI.RunCompleted then OI.RunFailed else OI.RunCompleted
      renderT <$> statusPage `shouldReturn` before

  it "project settings: defaults, alert toggles, members, storage, super-admin notice and an unbilled deletion" \tr0 -> do
    (tr, pid) <- onboarded tr0
    let settings = do
          CreateProject.CreateProject (PageCtx _ (_, _, _, _, _, form, _, project)) <- call tr (CreateProject.projectSettingsGetH pid)
          pure (project.title, project.description, form.timeZone, (form.errorAlerts, form.endpointAlerts))
        yes = Just "on"
    (title, description, timeZone, toggles) <- settings
    (title /= "", description, timeZone, toggles) `shouldBe` (True, "", "", (yes, yes))
    _ <- testServant tr $ CreateProject.createProjectPostH pid CreateProject.CreateProjectForm{title = "ACME Corp", description = "", emails = [], permissions = [], timeZone = "America/New_York", errorAlerts = yes, endpointAlerts = yes, requireBoundPubsub = Nothing}
    settings `shouldReturn` ("ACME Corp", "", "America/New_York", (yes, yes))
    CreateProject.ManageMembersGet (PageCtx _ (_, members, _, _, _)) <- call tr $ CreateProject.manageMembersGetH pid
    V.length members `shouldBe` 1

    -- A rejected replacement keeps the saved connection and what was typed; Remove clears it.
    let saved = Projects.ProjectS3Bucket "fixture-access" "fixture-secret" "us-east-1" "fixture-bucket" ""
        bucketOf = fmap (.bucket) . (.s3Bucket) <$> projectOf tr pid
        storageContent = elementsWith ["id=\"storage-connection-content\""]
    _ <- runQueryEffect tr $ Projects.updateProjectS3Bucket pid (Just saved)
    rejected <- call tr $ Settings.brings3PostH pid saved{Projects.bucket = "INVALID_bucket", Projects.secretKey = "replacement-secret"}
    (rejected.savedBucket <&> (.bucket), rejected.rejected <&> (.secretKey) . fst) `shouldBe` (Just "fixture-bucket", Just "replacement-secret")
    bucketOf `shouldReturn` Just "fixture-bucket"
    -- storagePageEchoedS3Secret: the editor's form carried the saved secret back in its HTML.
    renderT <$> call tr (Settings.bringS3GetH pid) >>= (`shouldNotSatisfy` T.isInfixOf "fixture-secret")
    -- byoS3EndpointUnvetted: a custom endpoint was probed (and stored) wherever it pointed.
    let prod = tr{trATCtx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.environment = Config.Prod}}}
    -- s3Endpoint_devEnvironment_internalEndpointIsRefused: ENVIRONMENT=DEV, the compose default, skipped that vetting.
    for_ @[] [prod, tr] \env -> connectsTo (\port -> call env $ Settings.brings3PostH pid saved{Projects.endpointUrl = "http://127.0.0.1:" <> show port}) `shouldReturn` False
    fmap (.endpointUrl) . (.s3Bucket) <$> projectOf tr pid `shouldReturn` Just ""
    -- The anonymous demo guest edits the demo project, but never sees its storage settings.
    Right guest <- runTestEffect tr.trPool tr.trATCtx.hasqlPool tr.trLogger tr.trTracerProvider $ Auth.sessionByID Nothing "requestID" False "light" I18n.En Nothing Nothing (Just "/p/00000000-0000-0000-0000-000000000000/") Auth.ChallengeRedirect
    httpStatus tr{trSessAndHeader = guest} (void $ Settings.bringS3GetH Projects.demoProjectId) `shouldReturn` 403
    removed <- call tr $ Settings.brings3RemoveH pid
    for_ @[] ["fixture-access", "fixture-secret", "fixture-bucket"] \stale -> renderT removed `shouldNotSatisfy` T.isInfixOf stale
    bucketOf `shouldReturn` Nothing

    -- A viewer sees which bucket, never its credentials, and cannot change or remove it.
    let uid = (getResponse tr.trSessAndHeader).user.id
    _ <- runQueryEffect tr $ Projects.updateProjectS3Bucket pid (Just saved)
    dbExec tr [sql|UPDATE projects.project_members SET permission = 'view' WHERE project_id = ? AND user_id = ?|] (pid, uid)
    viewer <- call tr $ Settings.bringS3GetH pid
    for_ @[] ["fixture-access", "fixture-secret"] \secret -> renderT viewer `shouldNotSatisfy` T.isInfixOf secret
    goldenParts "settings-storage-states" $ concatMap storageContent [renderT rejected, renderT removed, renderT viewer]
    for_ @[] [void $ Settings.brings3PostH pid saved{Projects.bucket = "INVALID_bucket"}, void $ Settings.brings3RemoveH pid] \mutation ->
      runAuthHandler tr (catchError @ServantS.ServerError (mutation $> 200) (\_ err -> pure err.errHTTPCode)) `shouldReturn` (403 :: Int)
    bucketOf `shouldReturn` Just "fixture-bucket"
    -- s3BucketRemoval_startsRetention_needsAnAdmin: without its bucket a project on a 30-day plan has its older
    -- telemetry deleted by the next daily run, so an editor may change the connection but not drop it.
    dbExec tr [sql|UPDATE projects.project_members SET permission = 'edit' WHERE project_id = ? AND user_id = ?|] (pid, uid)
    editor <- renderT <$> call tr (Settings.bringS3GetH pid)
    (T.isInfixOf "id=\"accessKey\"" editor, T.isInfixOf "remove-modal" editor) `shouldBe` (True, False)
    httpStatus tr (void $ Settings.brings3RemoveH pid) `shouldReturn` 403
    bucketOf `shouldReturn` Just "fixture-bucket"
    -- Save once skipped the membership check: anyone signed in could repoint another project's archive.
    victim <- createTestProject tr "victim"
    assertNonMemberDenied tr victim $ Settings.brings3PostH victim (realS3Form tr)
    isNothing . (.s3Bucket) <$> projectOf tr victim `shouldReturn` True

    -- A super admin outside the project's memberships gets a notice above everything else.
    noticeOf pid tr "super-admin-banner" `shouldReturn` []
    dbExec tr [sql|DELETE FROM projects.project_members WHERE project_id = ? AND user_id = ?|] (pid, uid)
    notice <- noticeOf pid tr "super-admin-banner"
    goldenParts "settings-super-admin-notice" notice
    html <- settingsHtml tr pid
    fst (T.breakOn "id=\"side-nav-menu\"" html) `shouldSatisfy` T.isInfixOf "id=\"super-admin-banner\""
    dbExec tr [sql|UPDATE projects.project_members SET permission = 'admin' WHERE project_id = ? AND user_id = ?|] (pid, uid)
    dbExec tr [sql|INSERT INTO projects.project_members (project_id, user_id, permission) VALUES (?, ?, 'admin') ON CONFLICT DO NOTHING|] (pid, uid)
    (reqs, _) <- runAsBaseRecordingHTTP tr $ atAuthToBase tr.trSessAndHeader $ CreateProject.deleteProjectGetH pid
    reqs `shouldBe` []

  it "connects real S3 storage, renders it, and removes it" \tr0 ->
    requireMinio tr0 pendingWith do
      (tr, pid) <- onboarded tr0
      -- Must be the endpoint withTestResources probed (http://minio:9000 in CI, 127.0.0.1:9000 locally).
      let s3Form = realS3Form tr
          status page = elementsWith [">Connected<", ">Not connected<"] (renderT page)
      connected <- call tr $ Settings.brings3PostH pid s3Form
      savedPage <- call tr $ Settings.bringS3GetH pid
      renderT savedPage `shouldSatisfy` T.isInfixOf s3Form.bucket
      removed <- call tr $ Settings.brings3RemoveH pid
      map (T.isInfixOf ">Connected<") (status connected <> status savedPage <> status removed) `shouldBe` [True, True, False]
      isNothing . (.s3Bucket) <$> projectOf tr pid `shouldReturn` True

  it "configurationOverride_handlersReadTheConfiguredSigningKey" \tr -> do
    now <- getTestTime tr.trTestClock
    let key = "fixture-reconfigured-signing"
        body = stripeEvent "unused.configuration-regression" (AE.object [])
        cfg = tr.trATCtx.config{Config.stripeWebhookSecret = key}
        configured = tr{trATCtx = tr.trATCtx{Config.config = cfg}}
    stripeDeliver configured (\_ _ -> pure Nothing) (Just $ stripeSig key now body) body `shouldReturn` ([], 200)

  it "billingPlanChange_duplicateEventsQueueOneNoticeButDistinctTransitionsStayDistinct" \tr0 ->
    for_ [StripeFixture, LemonFixture] \provider -> do
      (tr, pid, deliver) <- billingTransitionFixture tr0 provider
      let noticeCount = length <$> billingNotices tr pid
      deliver False `shouldReturn` []
      noticeCount `shouldReturn` 1
      deliver False `shouldReturn` []
      noticeCount `shouldReturn` 1
      replicateM_ 2 (deliver True `shouldReturn` [])
      noticeCount `shouldReturn` 2
      deliver False `shouldReturn` []
      noticeCount `shouldReturn` 3
      jobs <- billingNotices tr pid
      (notices, _) <- captureNotifs tr $ traverse_ (BJ.processBackgroundJob tr.trATCtx) jobs
      [(T.isInfixOf "Plan downgraded" email.subject, T.isInfixOf "Plan upgraded" email.subject) | EmailNotification email <- notices]
        `shouldBe` [(True, False), (False, True), (True, False)]
      let upgradedPlan = if provider == StripeFixture then "GraduatedPricing" else "Test Plan"
      any (T.isInfixOf upgradedPlan) [email.htmlBody | EmailNotification email <- notices] `shouldBe` True

  it "billingPlanChange_concurrentTransitionsOwnOneNotice" \tr0 ->
    for_ [StripeFixture, LemonFixture] \provider -> do
      (tr, pid, deliver) <- billingTransitionFixture tr0 provider
      for_ [(False, 1 :: Int), (True, 2)] \(upgraded, expected) -> do
        concurrentlyAtProjectLock tr pid (deliver upgraded) `shouldReturn` ([], [])
        length <$> billingNotices tr pid `shouldReturn` expected

  it "billingPlanChange_samePlanRefreshKeepsMetadataWithoutAnotherNotice" \tr0 -> do
    (tr, pid, deliver) <- billingTransitionFixture tr0 LemonFixture
    deliver True `shouldReturn` []
    runQueryEffect tr (Jobs.queuePlanChange $ Projects.upgradeToPaid 67890 12345 222 $ Projects.PlanName "Test Plan") `shouldReturn` 0
    (.firstSubItemId) <$> projectOf tr pid `shouldReturn` Just "222"
    length <$> billingNotices tr pid `shouldReturn` 1

  it "billingPlanChange_legacyFreeSpellingDoesNotCreateAnotherDowngrade" \tr0 ->
    for_ [StripeFixture, LemonFixture] \provider -> do
      (tr, pid, deliver) <- billingTransitionFixture tr0 provider
      dbExec tr [sql|UPDATE projects.projects SET payment_plan = 'FREE' WHERE id = ?|] (Only pid)
      deliver False `shouldReturn` []
      length <$> billingNotices tr pid `shouldReturn` 0

  it "billingPlanChange_enqueueFailureRollsBackThePlanAndCanRetry" \tr0 -> do
    dbExec
      tr0
      [sql|CREATE FUNCTION reject_billing_notice() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN
      IF NEW.payload->>'tag' = 'BillingPlanChanged' THEN RAISE EXCEPTION 'injected billing notice failure'; END IF;
      RETURN NEW; END $$;|]
      ()
    for_ [StripeFixture, LemonFixture] \provider -> do
      (tr, pid, deliver) <- billingTransitionFixture tr0 provider
      dbExec tr "CREATE TRIGGER reject_billing_notice BEFORE INSERT ON background_jobs FOR EACH ROW EXECUTE FUNCTION reject_billing_notice()" ()
      result <- tryAny $ deliver False
      (.paymentPlan) <$> projectOf tr pid `shouldReturn` "Startup"
      result `shouldSatisfy` isLeft
      dbExec tr "DROP TRIGGER reject_billing_notice ON background_jobs" ()
      deliver False `shouldReturn` []
      (.paymentPlan) <$> projectOf tr pid `shouldReturn` "Free"

  it "a Stripe subscription: one trial per human, Stripe's cycle, replacement, dunning, lapse, reactivation and deletion" \tr0 -> do
    (tr, pid) <- onboarded tr0
    let uid = (getResponse tr.trSessAndHeader).user.id
        project = projectOf tr pid
        plan = (.paymentPlan) <$> project
        billing = fresh tr >>= \t -> call t (Settings.manageBillingGetH pid) <&> \(Settings.BillingGet (PageCtx _ d)) -> d
        stripeAs pl subId = void $ runQueryEffect tr $ Projects.updateStripeProjectBilling pid (Projects.PlanName pl) (Projects.SubId subId) (Projects.SubItemId "si_test") (Projects.CustomerId "cus_test") Nothing
        checkoutWith fixture = do
          t <- fresh tr
          runAsBaseRecordingHTTP tr $ catchError @ServantS.ServerError (withHTTPResponses fixture (atAuthToBase t.trSessAndHeader $ CreateProject.stripeCheckoutInitH pid (CreateProject.StripeCheckoutForm "GraduatedPricing")) $> 200) (\_ err -> pure err.errHTTPCode)
        checkoutForm fixture keys = do
          (reqs, status) <- checkoutWith fixture
          status `shouldBe` (200 :: Int)
          form <- maybe (fail "no checkout session request recorded") (pure . parseSimpleQuery . toStrict) $ lookup (stripeApi "checkout/sessions") reqs
          pure $ map (`lookup` form) keys
        sub status item = AE.object ["id" AE..= ("sub_new" :: Text), "status" AE..= (status :: Text), "items" AE..= AE.object ["data" AE..= ([AE.object ["id" AE..= (item :: Text), "price" AE..= AE.object ["id" AE..= ("price_graduated" :: Text)]]] :: [AE.Value])]]
        noFixture _ _ = pure Nothing
        banner = noticeOf pid tr "billing-downgrade-banner"

    -- One human is one Stripe customer with one trial: projects used to mint their own of
    -- each, which is how one account got two subscriptions on the same card.
    banner `shouldReturn` []
    runQueryEffect tr (Projects.userBilling uid) `shouldReturn` Projects.UserBilling{stripeCustomerId = Nothing, hasSubscribedBefore = False}
    (.trialEligible) <$> billing `shouldReturn` True
    let sessionKeys = ["subscription_data[trial_period_days]", "customer", "allow_promotion_codes", "managed_payments[enabled]"]
    checkoutForm noFixture sessionKeys `shouldReturn` [Just "30", Nothing, Just "true", Just "true"]
    stripeAs "GraduatedPricing" "sub_test123"
    Projects.projectProvider <$> project `shouldReturn` Projects.StripeProvider
    runQueryEffect tr (Projects.userBilling uid) `shouldReturn` Projects.UserBilling{stripeCustomerId = Just "cus_test", hasSubscribedBefore = True}
    checkoutForm noFixture sessionKeys `shouldReturn` [Nothing, Just "cus_test", Just "true", Just "true"]

    -- The cycle shown is the one Stripe bills (its item period, not one derived from created_at);
    -- the draft invoice is the headline, and neither it nor the $0 zero-length opener is a past cycle.
    d <- billing
    (d.cycleStart, d.cycleEnd, (.total) <$> d.currentInvoice) `shouldBe` (fromGregorian 2024 3 15, Just (fromGregorian 2024 4 15), Just 4150)
    map (\c -> (c.start, c.end, (.total) <$> c.invoice, (.hostedUrl) =<< c.invoice)) d.pastCycles
      `shouldBe` ( [ (fromGregorian 2024 2 15, fromGregorian 2024 3 15, Just 3400, Just "https://invoice.stripe.com/i/inv_two")
                   , (fromGregorian 2024 1 15, fromGregorian 2024 2 15, Just 2900, Just "https://invoice.stripe.com/i/inv_one")
                   ]
                     :: [(Day, Day, Maybe Int, Maybe Text)]
                 )
    goldenParts "billing-stripe-cycle" $ elementsWith ["$41.50", "inv_two"] (renderT $ Settings.billingPage d)

    -- Checkout overwrites sub_id, so the subscription held before must be cancelled first.
    replaced <- stripeCheckoutCompleted tr pid "sub_new" []
    map fst replaced `shouldContain` [stripeApi "subscriptions/sub_test123"]
    (.subId) <$> project `shouldReturn` Just "sub_new"

    -- An unsigned, malformed, wrong-secret, stale or tampered event changes nothing and calls no one.
    now <- getTestTime tr.trTestClock
    let unpaidEvent = stripeEvent "customer.subscription.updated" (sub "unpaid" "si_new")
        secret = tr.trATCtx.config.stripeWebhookSecret
    for_ @[] [Nothing, Just "garbage", Just (stripeSig "whsec_wrong" now unpaidEvent), Just (stripeSig secret (addUTCTime (-301) now) unpaidEvent), Just (stripeSig secret now "{}")] \h ->
      stripeDeliver tr noFixture h unpaidEvent `shouldReturn` ([], 400)
    (,) <$> plan <*> ((.subId) <$> project) `shouldReturn` ("GraduatedPricing", Just "sub_new")
    -- Dunning ending at `unpaid` keeps the subscription; paying anywhere flips it back to
    -- `active`, and only customer.subscription.updated says so.
    _ <- stripeWebhook tr noFixture "customer.subscription.updated" (sub "unpaid" "si_new")
    plan `shouldReturn` "Free"
    -- A cancelled Stripe sub can't be revived from the portal, only by a new checkout.
    lapsed <- billing
    lapsed.trialEligible `shouldBe` False
    notice <- banner
    goldenParts "billing-downgrade-notice-stripe" $ notice <> tagsWith ["/manage_subscription\""] (renderT $ Settings.billingPage lapsed)
    _ <- stripeWebhook tr noFixture "customer.subscription.updated" (sub "active" "si_new")
    plan `shouldReturn` "GraduatedPricing"
    banner `shouldReturn` []

    -- Paying a leftover invoice of a sub Stripe already cancelled must not pretend to reactivate.
    _ <- runQueryEffect tr $ Hasql.transaction TxS.ReadCommitted TxS.Write $ Projects.runPlanTransition $ Projects.downgradeToFreeBySubId "sub_new" Projects.SubscriptionCancelled
    let cancelled _ url = pure $ AE.encode (sub "canceled" "si_new") <$ guard (toText url == stripeApi "subscriptions/sub_new")
    (paidReqs, paidStatus) <- stripeWebhook tr cancelled "invoice.paid" $ AE.object ["id" AE..= ("in_gone" :: Text), "customer" AE..= ("cus_test" :: Text), "parent" AE..= AE.object ["subscription_details" AE..= AE.object ["subscription" AE..= ("sub_new" :: Text)]]]
    (paidStatus, stripeApi "subscriptions/sub_new" `elem` map fst paidReqs) `shouldBe` (200, True)
    plan `shouldReturn` "Free"

    -- Reactivating a lapsed sub is one Managed Payments checkout that also carries every open
    -- invoice (Shipbubble, 2026-10-23: $68.37 open on a sub cancelled 2026-09-29).
    let invoice id' remaining = AE.object ["id" AE..= (id' :: Text), "currency" AE..= ("usd" :: Text), "status" AE..= ("open" :: Text), "number" AE..= ("MONO-0003" :: Text), "total" AE..= (6837 :: Int), "amount_remaining" AE..= (remaining :: Int), "period_start" AE..= (1786787328 :: Int), "period_end" AE..= (1789465728 :: Int)]
        page more invs = AE.encode $ AE.object ["has_more" AE..= more, "data" AE..= (invs :: [AE.Value])]
        openInvoices _ url = pure do
          guard $ stripeApi "invoices?" `T.isPrefixOf` toText url
          pure $ if "starting_after=in_owed" `T.isInfixOf` toText url then page False [invoice "in_older" 100] else page True [invoice "in_owed" 6837]
    checkoutForm openInvoices ["line_items[2][price_data][unit_amount]", "line_items[3][price_data][unit_amount]", "line_items[4][price_data][unit_amount]", "metadata[settles_invoices]", "managed_payments[enabled]"]
      `shouldReturn` [Just "6837", Just "100", Nothing, Just "in_owed,in_older", Just "true"]
    settled <- stripeCheckoutCompleted tr pid "sub_back" [("settles_invoices", "in_owed")]
    lookup (stripeApi "invoices/in_owed/pay") settled `shouldBe` Just "paid_out_of_band=true"
    plan `shouldReturn` "GraduatedPricing"
    banner `shouldReturn` []

    -- No checkout without the debt when the invoice lookup fails.
    stripeAs "Free" "sub_lapsed"
    (lookupFailed, lookupStatus) <- checkoutWith \_ url -> if stripeApi "invoices?" `T.isPrefixOf` toText url then throwIO (userError "Stripe temporarily unavailable") else pure Nothing
    (lookupStatus, stripeApi "checkout/sessions" `elem` map fst lookupFailed) `shouldBe` (503, False)

    -- A failed settlement upgrades the project anyway and asks Stripe to retry, which then
    -- pays only what is still open and cancels nothing.
    let checkout status settles = AE.object ["client_reference_id" AE..= pid.toText, "subscription" AE..= ("sub_new" :: Text), "customer" AE..= ("cus_test" :: Text), "payment_status" AE..= (status :: Text), "metadata" AE..= AE.object ["settles_invoices" AE..= (settles :: Text)]]
        settlement failPayment _ url
          | toText url == stripeApi "invoices/in_settled" = pure $ Just "{\"status\":\"paid\"}"
          | failPayment && toText url == stripeApi "invoices/in_owed/pay" = throwIO $ userError "Stripe temporarily unavailable"
          | otherwise = pure Nothing
    snd <$> stripeWebhook tr (settlement True) "checkout.session.completed" (checkout "paid" "in_settled,in_owed") `shouldReturn` 503
    (.subId) <$> project `shouldReturn` Just "sub_new"
    (retried, retryStatus) <- stripeWebhook tr (settlement False) "checkout.session.completed" (checkout "paid" "in_settled,in_owed")
    (retryStatus, lookup (stripeApi "invoices/in_owed/pay") retried) `shouldBe` (200, Just "paid_out_of_band=true")
    map fst retried `shouldNotContain` [stripeApi "subscriptions/sub_new", stripeApi "invoices/in_settled/pay"]

    -- An unpaid (async) checkout waits for the payment before settling or upgrading.
    stripeAs "Free" "sub_lapsed"
    (unpaid, unpaidStatus) <- stripeWebhook tr noFixture "checkout.session.completed" (checkout "unpaid" "in_owed")
    (unpaidStatus, stripeApi "invoices/in_owed/pay" `elem` map fst unpaid) `shouldBe` (200, False)
    plan `shouldReturn` "Free"
    (asyncPaid, asyncStatus) <- stripeWebhook tr noFixture "checkout.session.async_payment_succeeded" (checkout "paid" "in_owed")
    (asyncStatus, lookup (stripeApi "invoices/in_owed/pay") asyncPaid) `shouldBe` (200, Just "paid_out_of_band=true")
    plan `shouldReturn` "GraduatedPricing"

    -- Choosing Free once cleared sub_id but left the Stripe sub billing.
    t <- fresh tr
    (freeReqs, _) <- runAsBaseRecordingHTTP tr $ atAuthToBase t.trSessAndHeader $ CreateProject.pricingUpdateH pid def
    map fst freeReqs `shouldContain` [stripeApi "subscriptions/sub_new"]
    plan `shouldReturn` "Free"
    -- Deleting a project left its subscription live, billing a project nobody could see; and
    -- the deletion must not reset the human's customer or trial history.
    stripeAs "GraduatedPricing" "sub_test123"
    (deleteReqs, _) <- runAsBaseRecordingHTTP tr $ atAuthToBase tr.trSessAndHeader $ CreateProject.deleteProjectGetH pid
    map fst deleteReqs `shouldContain` [stripeApi "subscriptions/sub_test123"]
    runQueryEffect tr (Projects.userBilling uid) `shouldReturn` Projects.UserBilling{stripeCustomerId = Just "cus_test", hasSubscribedBefore = True}

  -- A Stripe trial bills nothing yet, so it keeps the unpaid operator-key AI cap; a billed plan is uncapped.
  it "aiBudget_stripeTrial_keepsTheUnpaidCap" \tr0 -> do
    (tr, pid) <- onboarded tr0
    now <- getTestTime tr.trTestClock
    let subscription subId trialEnd _ url = pure $ guard (toText url == stripeApi ("subscriptions/" <> subId)) $> AE.encode (AE.object ["status" AE..= ("trialing" :: Text), "trial_end" AE..= trialEnd, "items" AE..= AE.object ["data" AE..= ([AE.object ["id" AE..= ("si_trial" :: Text), "price" AE..= AE.object ["id" AE..= ("price_graduated" :: Text)]]] :: [AE.Value])]])
        checkout subId trialEnd = snd <$> stripeWebhook tr (subscription subId trialEnd) "checkout.session.completed" (AE.object ["client_reference_id" AE..= pid.toText, "subscription" AE..= subId, "customer" AE..= ("cus_test" :: Text), "payment_status" AE..= ("paid" :: Text)])
    checkout "sub_trial" (Just (floor (utcTimeToPOSIXSeconds $ addUTCTime 86400 now) :: Int)) `shouldReturn` 200
    dbExec tr [sql|INSERT INTO projects.ai_usage (project_id, model, source, input_tokens, output_tokens, cost_microusd, created_at) VALUES (?, 'model', 'interactive', 20000000, 0, 0, ?)|] (pid, now)
    runQueryEffect tr (Projects.withinAIBudget 0 pid) `shouldReturn` False
    checkout "sub_billed" Nothing `shouldReturn` 200
    runQueryEffect tr (Projects.withinAIBudget 0 pid) `shouldReturn` True
    -- A trial granted later, from Stripe's dashboard or portal, caps it again.
    let extended = AE.object ["id" AE..= ("sub_billed" :: Text), "status" AE..= ("trialing" :: Text), "trial_end" AE..= (floor (utcTimeToPOSIXSeconds $ addUTCTime 86400 now) :: Int), "items" AE..= AE.object ["data" AE..= ([AE.object ["id" AE..= ("si_trial" :: Text), "price" AE..= AE.object ["id" AE..= ("price_graduated" :: Text)]]] :: [AE.Value])]]
    snd <$> stripeWebhook tr (\_ _ -> pure Nothing) "customer.subscription.updated" extended `shouldReturn` 200
    runQueryEffect tr (Projects.withinAIBudget 0 pid) `shouldReturn` False
    -- stripeCheckout_unreadableSubscription_wasTakenAsBilled: Stripe not answering the read left no trial end, which
    -- read as billed. It counts as the trial checkout grants until Stripe says otherwise.
    let unread plan = snd <$> stripeWebhook tr (\_ _ -> pure Nothing) "checkout.session.completed" (AE.object ["client_reference_id" AE..= pid.toText, "subscription" AE..= ("sub_unread_" <> plan), "customer" AE..= ("cus_test" :: Text), "payment_status" AE..= ("paid" :: Text), "metadata" AE..= AE.object ["plan" AE..= (plan :: Text)]])
        active subId = AE.object ["id" AE..= (subId :: Text), "status" AE..= ("active" :: Text), "items" AE..= AE.object ["data" AE..= ([AE.object ["id" AE..= ("si_read" :: Text), "price" AE..= AE.object ["id" AE..= ("price_graduated" :: Text)]]] :: [AE.Value])]]
    unread "GraduatedPricing" `shouldReturn` 200
    runQueryEffect tr (Projects.withinAIBudget 0 pid) `shouldReturn` False
    snd <$> stripeWebhook tr (\_ _ -> pure Nothing) "customer.subscription.updated" (active "sub_unread_GraduatedPricing") `shouldReturn` 200
    runQueryEffect tr (Projects.withinAIBudget 0 pid) `shouldReturn` True
    -- This plan is sold without a trial, so it is billed from the start.
    unread "SystemsPricing" `shouldReturn` 200
    runQueryEffect tr (Projects.withinAIBudget 0 pid) `shouldReturn` True

  it "a Lemon Squeezy subscription: created, locally-cycled, cancelled, expired, resumed and deleted by webhook" \tr0 -> do
    (tr, pid) <- onboarded tr0
    let webhook event = do
          let body = toStrict $ AE.encode $ lsEvent tr.trATCtx.config.lemonSqueezyWebhookSecret event pid
              sig = decodeUtf8 $ B16.encode $ BA.convert (HMAC.hmac (encodeUtf8 @Text @ByteString tr.trATCtx.config.lemonSqueezyWebhookSecret) body :: HMAC.HMAC SHA256)
          (reqs, _) <- runAsBaseRecordingHTTP tr $ Settings.webhookPostH (Just sig) body
          -- No billing-provider call; the plan-change email now goes through the HTTP effect too.
          filter (not . T.isInfixOf "postmarkapp.com" . fst) reqs `shouldBe` []
        plan = (.paymentPlan) <$> projectOf tr pid
        banner = noticeOf pid tr "billing-downgrade-banner"
        billing = do
          t <- fresh tr
          (reqs, Settings.BillingGet (PageCtx _ d)) <- second getResponse <$> runAsBaseRecordingHTTP tr (atAuthToBase t.trSessAndHeader $ Settings.manageBillingGetH pid)
          pure (reqs, d)
    -- The plan is the product bought, not a fixed tier name.
    webhook "subscription_created"
    dbOne @_ @Int tr [sql|SELECT COUNT(*)::INT FROM apis.subscriptions WHERE project_id = ?|] (Only pid.toText) `shouldReturn` 1
    -- The provider is stored explicitly, not guessed at read time.
    dbOne @_ @Text tr [sql|SELECT billing_provider::text FROM projects.projects WHERE id = ?|] (Only pid) `shouldReturn` "lemon_squeezy_provider"
    plan `shouldReturn` "Test Plan"
    -- The subscription_created safety net must not move a subscription already billing one project onto another.
    other <- createTestProject tr "ls-billed-elsewhere"
    let otherBody = toStrict $ AE.encode $ lsEvent tr.trATCtx.config.lemonSqueezyWebhookSecret "subscription_created" other
    void $ runAsBaseRecordingHTTP tr $ Settings.webhookPostH (Just $ decodeUtf8 $ B16.encode $ BA.convert (HMAC.hmac (encodeUtf8 @Text @ByteString tr.trATCtx.config.lemonSqueezyWebhookSecret) otherBody :: HMAC.HMAC SHA256)) otherBody
    (.firstSubItemId) <$> projectOf tr other `shouldReturn` Nothing
    -- A Lemon Squeezy project keeps the locally-derived cycle, with no Stripe call made for it.
    (billingReqs, d) <- billing
    (billingReqs, d.cycleEnd, (.total) <$> d.currentInvoice) `shouldBe` ([], Nothing, Nothing)
    -- Enforced, an unsigned, malformed or wrong-secret event is refused and changes nothing.
    let enforced = tr{trATCtx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.lsWebhookSigEnforce = True}}}
        cancel = toStrict $ AE.encode $ lsEvent tr.trATCtx.config.lemonSqueezyWebhookSecret "subscription_cancelled" pid
        lsSig key = decodeUtf8 $ B16.encode $ BA.convert (HMAC.hmac (encodeUtf8 @Text @ByteString key) cancel :: HMAC.HMAC SHA256)
        deliver h = first (filter (not . T.isInfixOf "postmarkapp.com" . fst)) <$> runAsBaseRecordingHTTP enforced (catchError @ServantS.ServerError (Settings.webhookPostH h cancel $> 200) (\_ err -> pure err.errHTTPCode))
    for_ @[] [Nothing, Just "not-hex", Just (lsSig "wrong-secret")] \h -> deliver h `shouldReturn` ([], 400 :: Int)
    plan `shouldReturn` "Test Plan"
    deliver (Just $ lsSig tr.trATCtx.config.lemonSqueezyWebhookSecret) `shouldReturn` ([], 200)
    plan `shouldReturn` "Free"
    (_, cancelled) <- billing
    notice <- banner
    goldenParts "billing-downgrade-notice-lemon-squeezy" $ notice <> tagsWith ["/manage_subscription\""] (renderT $ Settings.billingPage cancelled)
    webhook "subscription_expired"
    plan `shouldReturn` "Free"
    webhook "subscription_resumed"
    plan `shouldReturn` "Test Plan"
    -- Payloads as Lemon Squeezy sends them (400s in prod, 2026-11-29): an invoice event has no
    -- first_subscription_item, an expiry nulls it and order_id yet still downgrades, by subscription.
    let lsRaw event typ dataId attrs = do
          let body = toStrict $ AE.encode $ AE.object ["meta" AE..= AE.object ["event_name" AE..= (event :: Text)], "data" AE..= AE.object ["type" AE..= (typ :: Text), "id" AE..= (dataId :: Text), "attributes" AE..= AE.object (("user_email" AE..= ("test@example.com" :: Text)) : attrs)]]
              sig = decodeUtf8 $ B16.encode $ BA.convert (HMAC.hmac (encodeUtf8 @Text @ByteString tr.trATCtx.config.lemonSqueezyWebhookSecret) body :: HMAC.HMAC SHA256)
          snd <$> runAsBaseRecordingHTTP tr (catchError @ServantS.ServerError (Settings.webhookPostH (Just sig) body $> 200) (\_ err -> pure err.errHTTPCode))
    lsRaw "subscription_payment_success" "subscription-invoices" "9098357" ["subscription_id" AE..= (12345 :: Int)] `shouldReturn` (200 :: Int)
    plan `shouldReturn` "Test Plan"
    lsRaw "subscription_expired" "subscriptions" "12345" ["order_id" AE..= AE.Null, "first_subscription_item" AE..= AE.Null, "product_name" AE..= ("Test Plan" :: Text)] `shouldReturn` 200
    plan `shouldReturn` "Free"
    webhook "subscription_resumed"
    plan `shouldReturn` "Test Plan"
    -- lsUnpaid_downgrades (Lunix, KrosAI and others kept a paid plan for months): Lemon Squeezy ends failed dunning
    -- with subscription_updated at status unpaid; any other update stays a no-op.
    lsRaw "subscription_updated" "subscriptions" "12345" ["status" AE..= ("active" :: Text), "product_name" AE..= ("Test Plan" :: Text)] `shouldReturn` 200
    plan `shouldReturn` "Test Plan"
    lsRaw "subscription_updated" "subscriptions" "12345" ["status" AE..= ("unpaid" :: Text), "product_name" AE..= ("Test Plan" :: Text)] `shouldReturn` 200
    plan `shouldReturn` "Free"
    webhook "subscription_resumed"
    plan `shouldReturn` "Test Plan"
    banner `shouldReturn` []
    (deleteReqs, _) <- runAsBaseRecordingHTTP tr $ atAuthToBase tr.trSessAndHeader $ CreateProject.deleteProjectGetH pid
    map fst deleteReqs `shouldContain` ["https://api.lemonsqueezy.com/v1/subscriptions/12345"]

  -- The buyer edits checkout[custom][project_id]: Lemon Squeezy signs the event, not who chose the project.
  it "ls_customDataProjectId_buyerControlled_isNotBound" \tr -> do
    victim <- createTestProject tr "ls-checkout-victim"
    dbExec tr [sql|UPDATE projects.projects SET payment_plan = 'Free' WHERE id = ?|] (Only victim)
    let created custom item = do
          let ev = lsEvent tr.trATCtx.config.lemonSqueezyWebhookSecret "subscription_created" victim
              body = toStrict $ AE.encode ev{Settings.dataVal = ev.dataVal{Settings.attributes = ev.dataVal.attributes{Settings.firstSubscriptionItem = Just Settings.FirstSubItem{id = item, subscriptionId = item}}}, Settings.meta = ev.meta{Settings.customData = custom}}
          void $ runAsBaseRecordingHTTP tr $ Settings.webhookPostH (Just $ decodeUtf8 $ B16.encode $ BA.convert (HMAC.hmac (encodeUtf8 @Text @ByteString tr.trATCtx.config.lemonSqueezyWebhookSecret) body :: HMAC.HMAC SHA256)) body
          ((.paymentPlan) &&& (.firstSubItemId)) <$> projectOf tr victim
    let custom sig = Just Settings.CustomData{projectId = Just victim.toText, projectSig = sig}
    created (custom Nothing) 9101 `shouldReturn` ("Free", Nothing)
    created (custom $ Just $ Settings.lsCheckoutSig tr.trATCtx.config.lemonSqueezyWebhookSecret testPid) 9102 `shouldReturn` ("Free", Nothing)
    dbOne @_ @Text tr [sql|SELECT string_agg(project_id, ',') FROM apis.subscriptions WHERE first_sub_id IN (9101, 9102)|] () `shouldReturn` ","
    -- The checkout the billing page builds for the project still binds it.
    created (custom $ Just $ Settings.lsCheckoutSig tr.trATCtx.config.lemonSqueezyWebhookSecret victim) 9103 `shouldReturn` ("Test Plan", Just "9103")

  -- Anyone can compute an HMAC under the empty key: an unset secret must refuse, before the
  -- forged checkout cancels the victim's subscription or pays invoices out of band.
  it "billing webhooks refuse every event when their signing secret is unset" \tr0 -> do
    pid <- createTestProject tr0 "webhook-empty-secret"
    now <- getTestTime tr0.trTestClock
    let tr = tr0{trATCtx = tr0.trATCtx{Config.config = tr0.trATCtx.config{Config.stripeWebhookSecret = "", Config.lemonSqueezyWebhookSecret = ""}}}
        checkout = stripeEvent "checkout.session.completed" $ AE.object ["client_reference_id" AE..= pid.toText, "subscription" AE..= ("sub_forged" :: Text), "customer" AE..= ("cus_forged" :: Text), "payment_status" AE..= ("paid" :: Text), "metadata" AE..= AE.object ["settles_invoices" AE..= ("in_victim" :: Text)]]
        created = toStrict $ AE.encode $ lsEvent "" "subscription_created" pid
        lsForged = decodeUtf8 $ B16.encode $ BA.convert (HMAC.hmac ("" :: ByteString) created :: HMAC.HMAC SHA256)
    stripeDeliver tr (\_ _ -> pure Nothing) (Just $ stripeSig "" now checkout) checkout `shouldReturn` ([], 503)
    runAsBaseRecordingHTTP tr (catchError @ServantS.ServerError (Settings.webhookPostH (Just lsForged) created $> 200) (\_ err -> pure err.errHTTPCode)) `shouldReturn` ([], 503 :: Int)
    ((.subId) &&& (.firstSubItemId)) <$> projectOf tr pid `shouldReturn` (Nothing, Nothing)

  -- ReportUsage bills people. It must never charge wrongly: no submission for a project it
  -- can't attribute, no window reaching back before the current cycle, an auditable failed
  -- row (not a quiet submission) when the provider is unusable, and never a re-sent chunk.
  -- Each case bills a project of its own: TimeFusion is shared across the run, keyed by project.
  it "Stripe metering: unattributable, leased, unaddressable, drained once, never re-sent" \tr -> do
    pid <- createTestProject tr "report-usage"
    seedUsage tr pid frozenTime 3 4 3
    let ancient = UTCTime (fromGregorian 2023 6 1) 0
    setBilling tr pid "GraduatedPricing" Nothing stripeSub ancient
    -- No subscription item: nothing to report against, and the watermark must not move past usage still owed.
    report tr pid frozenTime `shouldReturn` []
    (,,) <$> submissions tr pid <*> dailyUsage tr pid <*> lastReported tr pid `shouldReturn` ([], [], ancient)
    dbExec tr [sql|UPDATE projects.projects SET first_sub_item_id = 'sub_item_1' WHERE id = ?|] (Only pid)
    -- Hourly and daily ticks both enqueue at 00:00; the loser of the lease must not record the window again.
    withLease tr pid (report tr pid frozenTime) `shouldReturn` []
    (,) <$> dailyUsage tr pid <*> lastReported tr pid `shouldReturn` ([], ancient)
    -- No Stripe customer: an enabled meter with nowhere to send is money we're owed, so its chunk
    -- exists and is visibly failed, the window is clamped forward (cycle start 2024-12-02, then the
    -- 7-day retention horizon), and the watermark advances so an outage can't replay it forever.
    report tr pid frozenTime `shouldReturn` []
    rows <- submissions tr pid
    L.nub [(start, status) | (start, _, _, status) <- rows] `shouldBe` [(UTCTime (fromGregorian 2024 12 25) 0, "failed")]
    metered tr pid `shouldReturn` [("events", 3, "failed"), ("metric_datapoints", 4, "failed"), ("session_replays", 3, "failed")]
    (,) <$> dailyUsage tr pid <*> lastReported tr pid `shouldReturn` ([(7, 4, 3)], frozenTime)
    -- Once addressable the chunks drain, each on its OWN Stripe meter, exactly once.
    dbExec tr [sql|UPDATE projects.projects SET customer_id = 'cus_test_reportusage' WHERE id = ?|] (Only pid)
    drained <- report tr pid frozenTime
    (length drained, stripeMeters drained) `shouldBe` (3, [("events_usage", "3"), ("metrics_usage", "4"), ("session_replays_usage", "3")])
    -- Each event carries its chunk id as Stripe's dedup identifier, so a re-send after a cancelled run bills once.
    chunkIds <- dbQuery @_ @(Only Text) tr [sql|SELECT id::text FROM projects.usage_report_submissions WHERE project_id = ? ORDER BY id|] (Only pid)
    sort [decodeUtf8 i | (_, b) <- drained, Just i <- [lookup "identifier" (parseSimpleQuery (toStrict b))]] `shouldBe` [i | Only i <- chunkIds]
    metered tr pid `shouldReturn` [("events", 3, "submitted"), ("metric_datapoints", 4, "submitted"), ("session_replays", 3, "submitted")]
    -- Replays count on an immutable created_at over a half-open window: a later tick counts none again.
    report tr pid (addUTCTime 3600 frozenTime) `shouldReturn` []
    metered tr pid `shouldReturn` [("events", 3, "submitted"), ("metric_datapoints", 4, "submitted"), ("session_replays", 3, "submitted")]
    sum . map (\(_, _, r) -> r) <$> dailyUsage tr pid `shouldReturn` 3

  -- Prod 2026-11-27: a burst stamped just before a window's end landed after it was counted, and
  -- the next window started at that end, so 865k of Talstack Prod's 988,860 events went unbilled.
  it "rows stamped in a report's last minutes that land after it ran are billed by the next one" \tr -> do
    pid <- createTestProject tr "report-usage"
    setBilling tr pid "Free" Nothing Nothing frozenTime
    -- Mid-day, clear of the free tier's 00:00 floor.
    let runAt d = void $ runTestBgRecordingHTTP (addUTCTime d noon) tr (BJ.processBackgroundJob tr.trATCtx (BJ.ReportUsage pid))
        noon = addUTCTime (12 * 3600) frozenTime
    runAt 0
    seedUsage tr pid (addUTCTime (-60) noon) 3 0 0
    runAt 3600
    sum . map (\(e, _, _) -> e) <$> dailyUsage tr pid `shouldReturn` 3

  -- "Open Source" parsed as a paid plan, so with no subscription item every hourly run skipped
  -- the project at attention and recorded no usage (prod dogfood project, ~25 a day).
  it "the self-hosted Open Source edition records usage like Free and is never billed" \tr -> do
    pid <- createTestProject tr "report-usage"
    setBilling tr pid "Open Source" Nothing Nothing frozenTime
    let noon = addUTCTime (12 * 3600) frozenTime
    seedUsage tr pid (addUTCTime (-60) noon) 3 0 0
    report tr pid noon `shouldReturn` []
    map (\(e, _, _) -> e) <$> dailyUsage tr pid `shouldReturn` [3]

  it "Stripe metering bills a replay-only window and AI usage in micro-dollars, each on its own meter" \tr -> do
    let paid seed = do
          pid <- createTestProject tr "report-usage"
          seed pid
          setBilling tr pid "GraduatedPricing" (Just "sub_item_1") stripeSub (addUTCTime (-86400 * 3) frozenTime)
          dbExec tr [sql|UPDATE projects.projects SET customer_id = 'cus_test_reportusage' WHERE id = ?|] (Only pid)
          (pid,) . stripeMeters <$> report tr pid frozenTime
    -- A project can have replays and no telemetry; a guard keyed on events+metrics billed nothing.
    (replayPid, replayPosts) <- paid \pid -> seedUsage tr pid frozenTime 0 0 2
    replayPosts `shouldBe` [("session_replays_usage", "2")]
    (,) <$> dailyUsage tr replayPid <*> metered tr replayPid `shouldReturn` ([(0, 0, 2)], [("session_replays", 2, "submitted")])
    (aiPid, aiPosts) <- paid \pid -> void $ runTestBg frozenTime tr $ Projects.recordAIUsage pid "test-model" Projects.UsageRoutine $ Projects.AIUsageTotals 1200 300 37
    aiPosts `shouldBe` [("ai_usage_microusd", "37")]
    dbQuery tr [sql|SELECT total_ai_input_tokens::INT, total_ai_output_tokens::INT, total_ai_cost_microusd::INT FROM apis.daily_usage WHERE project_id = ?|] (Only aiPid)
      `shouldReturn` [(1200 :: Int, 300 :: Int, 37 :: Int)]
    metered tr aiPid `shouldReturn` [("ai_usage", 37, "submitted")]

  -- One LS item is billed at the events rate, so every dimension rides it restated in that
  -- meter's units — the factor IS the price, hence exact quantities.
  it "Lemon Squeezy metering: an itemless backlog kept owed, restated on the one item, raw on a per-meter item" \tr -> do
    pid <- createTestProject tr "report-usage"
    -- A numeric sub_id marks the project as Lemon Squeezy. With no item the run records nothing
    -- and keeps the watermark, so the backlog is still owed once the item is fixed.
    let before = addUTCTime (-86400 * 3) frozenTime
    seedUsage tr pid frozenTime 0 0 3
    setBilling tr pid "GraduatedPricing" Nothing (Just "812345") before
    report tr pid frozenTime `shouldReturn` []
    (,) <$> metered tr pid <*> lastReported tr pid `shouldReturn` ([], before)
    dbExec tr [sql|UPDATE projects.projects SET first_sub_item_id = '912345' WHERE id = ?|] (Only pid)
    seedUsage tr pid (addUTCTime 1800 frozenTime) 3 40 3
    restated <- report tr pid (addUTCTime 3600 frozenTime)
    -- 40 datapoints at $1/10M are 4 events-units at $1/1M; 6 replays (3 owed) at $1/1,000 are 6,000.
    metered tr pid `shouldReturn` [("events", 3, "submitted"), ("metric_datapoints", 4, "submitted"), ("session_replays", 6000, "submitted")]
    lsPosts restated `shouldSatisfy` \bs -> length bs == 3 && all (T.isInfixOf "912345") bs
    -- A per-meter item is priced for its own dimension: the raw count, against that item, never
    -- the events item first_sub_item_id falls back to.
    void $ runTestBg frozenTime tr $ Projects.setMeterSubItemId pid Projects.SessionReplays "912999"
    seedUsage tr pid (addUTCTime 9000 frozenTime) 0 0 2
    perMeter <- report tr pid (addUTCTime 7200 frozenTime)
    map (\b -> (T.isInfixOf "912999" b, T.isInfixOf "912345" b)) (lsPosts perMeter) `shouldBe` [(True, False)]
    metered tr pid `shouldReturn` [("events", 3, "submitted"), ("metric_datapoints", 4, "submitted"), ("session_replays", 6000, "submitted"), ("session_replays", 2, "submitted")]
    -- A 4xx such as Lemon Squeezy's 422 for an unmetered item fails the same forever: rejected once,
    -- never re-sent, while a 429 stays retriable. Retrying both oldest-first pinned prod's drain on
    -- April's chunks, so the newer ones were never attempted. The 422 answers for the item, not the
    -- chunk: LS sub 445873's backlog spent 50 calls an hour hearing it again, so one call settles it.
    let lsAnswers code t =
          fmap fst
            . runTestBgRecordingHTTP t tr
            . withHTTPResponses (\_ url -> Nothing <$ when ("lemonsqueezy.com" `T.isInfixOf` toText url) (throwIO $ HttpExceptionRequest defaultRequest $ StatusCodeException ((mockResponse "" $> ()){responseStatus = H.mkStatus code ""}) ""))
            $ BJ.processBackgroundJob tr.trATCtx (BJ.ReportUsage pid)
        lastChunks = fmap (map (\(_, q, st) -> (q, st)) . drop 4) (metered tr pid)
    seedUsage tr pid (addUTCTime 10800 frozenTime) 2 0 0
    void $ lsAnswers 429 (addUTCTime 14400 frozenTime)
    seedUsage tr pid (addUTCTime 14500 frozenTime) 5 0 0
    void $ lsAnswers 429 (addUTCTime 16200 frozenTime)
    lastChunks `shouldReturn` [(2, "failed"), (5, "failed")]
    length . lsPosts <$> lsAnswers 422 (addUTCTime 18000 frozenTime) `shouldReturn` 1
    lastChunks `shouldReturn` [(2, "rejected"), (5, "rejected")]
    lsPosts <$> report tr pid (addUTCTime 21600 frozenTime) `shouldReturn` []
    -- usageHold_rejectedMeterRetriedDaily (Engine/API Prod, LS sub 445873, rejected since April): each new
    -- hourly chunk was sent, rejected and logged at attention again. Within a day of a rejection the meter's
    -- new chunks wait, still owed; a day later one call settles them.
    seedUsage tr pid (addUTCTime 22000 frozenTime) 7 0 0
    lsPosts <$> lsAnswers 422 (addUTCTime 25200 frozenTime) `shouldReturn` []
    lastChunks `shouldReturn` [(2, "rejected"), (5, "rejected"), (7, "pending")]
    length . lsPosts <$> lsAnswers 422 (addUTCTime (16200 + 86400) frozenTime) `shouldReturn` 1
    lastChunks `shouldReturn` [(2, "rejected"), (5, "rejected"), (7, "rejected")]

  -- "Engine/API Prod" (LS sub 445873) was left active = false, deleted_at IS NULL by a direct DB
  -- write while its subscription kept billing; once API-key lookup joined on projects.active its
  -- ingestion stopped. Migration 0181 makes that pair unrepresentable.
  it "projects_subscribed_not_deactivated: off while unsubscribed, back on when subscribed, never off while billed" \tr -> do
    pid <- createTestProject tr "subscribed"
    let setActive a = dbExec tr [sql|UPDATE projects.projects SET active = ? WHERE id = ?|] (a, pid)
        flags = dbQuery tr [sql|SELECT active, deleted_at IS NOT NULL FROM projects.projects WHERE id = ?|] (Only pid)
    -- A 2024 cleanup switched off 749 unsubscribed projects on purpose.
    setBilling tr pid "Free" Nothing Nothing frozenTime
    setActive False
    flags `shouldReturn` [(False, False)]
    -- Taking the payment and then rejecting the plan change is the worse half of the bug.
    void $ runTestBg frozenTime tr $ Projects.updateProjectPricing pid (Projects.PlanName "GraduatedPricing") (Projects.SubId "445873") (Projects.SubItemId "377166") (Projects.OrderId "3062810")
    flags `shouldReturn` [(True, False)]
    setActive False `shouldThrow` \e -> PGS.sqlState e == "23514"
    -- Deleting stays fine: deleted_at is the soft-delete marker and the subscription is cancelled on that path.
    void $ runTestBg frozenTime tr $ Projects.deleteProject pid
    flags `shouldReturn` [(False, True)]

  -- The cap is metered from apis.daily_usage, which ReportUsage writes hourly. It used to count
  -- Postgres otel_logs_and_spans, empty under TimeFusion-only writes, so a downgraded project
  -- (Shipbubble, 2026-10) kept ingesting ~4.7M events/day on Free.
  it "free tier: usage recorded never billed, floored at the UTC day, capped ingest dropped and rejected, notices once" \tr0 -> do
    let tr = tr0{trATCtx = tr0.trATCtx{Config.config = tr0.trATCtx.config{Config.enableFreetier = True}}}
    pid <- createTestProject tr "free"
    key <- createTestAPIKey tr pid "free-tier-key"
    -- frozenTime is 00:00 UTC, where a free window floored at the day is empty: run an hour in.
    for_ @[] ["usage line 1", "usage line 2", "usage line 3"] \b -> receiveLog tr0 key b (addUTCTime 1800 frozenTime)
    receiveLog tr0 key "three days ago" (addUTCTime (-86400 * 3) frozenTime)
    setBilling tr pid "Free" (Just "sub_item_free") stripeSub (addUTCTime (-86400 * 5) frozenTime)
    report tr0 pid (addUTCTime 3600 frozenTime) `shouldReturn` []
    -- Recorded (the cap and billing page read it), never submitted, and weeks of backlog never land in one window.
    (,) <$> submissions tr pid <*> dailyUsage tr pid `shouldReturn` ([], [(3, 0, 0)])

    ingestLog tr key "under the cap" frozenTime
    logCount tr pid `shouldReturn` 5
    -- The OTLP export below meters on the wall clock, while the test DB's now() follows the test clock.
    wallNow <- getCurrentTime
    dbExec tr [sql|INSERT INTO apis.daily_usage (project_id, total_requests, total_metrics, window_start, window_end) VALUES (?, ?, 0, ?, ?)|] (pid, IngestBudget.hardCap Projects.freeTierDailyMaxEvents, addUTCTime (-60) wallNow, wallNow)
    Cache.purge tr.trATCtx.projectCache
    ingestLog tr key "over the cap" frozenTime
    logCount tr pid `shouldReturn` 5
    -- Capped data is acked, not dead-lettered as unresolved (~10k capped messages/hour looped the
    -- DLQ tiers, 2026-10-22). So are an export carrying no records and one under a dead key; a dead
    -- key mixed in beside a live one is dropped without holding the rest back.
    uncappedPid <- createTestProject tr "uncapped"
    uncappedKey <- createTestAPIKey tr uncappedPid "uncapped-key"
    let logs k = createOtelLogAtTime k ["capped?"] frozenTime
        mixed = logs key & LSF.resourceLogs %~ (<> (logs "no-such-key" ^. LSF.resourceLogs))
    Right (acks, poison) <-
      runTestBg frozenTime tr
        $ OtlpServer.processList
          [("capped-ack", encodeMessage $ logs key), ("unknown-ack", encodeMessage $ logs "no-such-key"), ("mixed-ack", encodeMessage mixed), ("empty-ack", encodeMessage $ createOtelLogAtTime uncappedKey [] frozenTime)]
          (HM.singleton "ce-type" "org.opentelemetry.otlp.logs.v1")
    (acks, map (^. _1) poison) `shouldBe` (["empty-ack", "unknown-ack", "capped-ack", "mixed-ack"], [])
    Right body <- OtlpServer.httpLogsExport tr.trLogger tr.trATCtx tr.trTracerProvider (Just key) Nothing (encodeMessage $ createOtelLogAtTime key ["rejected"] frozenTime)
    Right (res :: LS.ExportLogsServiceResponse) <- pure $ decodeMessage body
    (res ^. LSF.partialSuccess . LSF.rejectedLogRecords, "00:00 UTC" `T.isInfixOf` (res ^. LSF.partialSuccess . LSF.errorMessage)) `shouldBe` (1, True)
    logCount tr pid `shouldReturn` 5
    -- replayPost_overFreeTierCap_isRejected: session replays used to bypass the cap entirely.
    let replay p = toBaseServantResponse tr $ Replay.replayPostH p Replay.ReplayPost{events = AE.Array mempty, sessionId = UUID.nil, timestamp = frozenTime, userId = Nothing, userEmail = Nothing, userName = Nothing}
        field k = \case AE.Object o -> AEKM.lookup k o; _ -> Nothing
    [capped, uncapped] <- traverse @[] replay [pid, uncappedPid]
    -- The uncapped one goes on to publish, which the test env can't: "warning", not "rejected".
    (field "status" capped, field "message" capped, field "status" uncapped) `shouldBe` (Just "rejected", Just (AE.String Projects.freeTierExceededMessage), Just "warning")
    -- ingestBudget_replayIngestOutsideFreeTierBudget: the cap counted only events and metrics, so a free
    -- project sending few events stored unbounded replays. Its replay bytes now have a daily cap of their own.
    replayPid <- createTestProject tr "free-replays"
    setBilling tr replayPid "Free" Nothing Nothing frozenTime
    let large = AE.toJSON @[Text] [T.replicate (fromIntegral $ Projects.freeTierDailyReplayBytes `div` 2 + 1) "x"]
    statuses <- replicateM 3 $ field "status" <$> toBaseServantResponse tr (Replay.replayPostH replayPid Replay.ReplayPost{events = large, sessionId = UUID.nil, timestamp = frozenTime, userId = Nothing, userEmail = Nothing, userName = Nothing})
    statuses `shouldBe` [Just "warning", Just "warning", Just "rejected"]
    runTestBg frozenTime tr (traverse (Projects.claimFreeTierNotice pid) [Projects.NoticeSampling, Projects.NoticeSampling, Projects.NoticeExceeded, Projects.NoticeExceeded, Projects.NoticeSampling])
      `shouldReturn` [True, False, True, False, False]

  -- One batch can name a project that has since been deleted: its row is gone, so the FK used
  -- to abort the whole counter write and every other project in the batch kept pacing on stale
  -- history. Now a failed counter write also fails the batch it would have judged.
  it "an unknown project in a batch keeps the other projects' sampling counters" \tr -> do
    real <- createTestProject tr "sampling-batch"
    let ghost = UUIDId (fromMaybe UUID.nil $ UUID.fromString "00000000-0000-4000-8000-00000000dead")
    runQueryEffect tr $ Projects.sampleUnderLock frozenTime [] (const ((), [((real, False), Projects.SampleCounts (Sum 1) (Sum 1)), ((ghost, False), Projects.SampleCounts (Sum 1) (Sum 1))]))
    dbQuery tr [sql|SELECT SUM(seen)::INT, SUM(kept)::INT FROM projects.ingest_sampling WHERE project_id = ?|] (Only real) `shouldReturn` [(1 :: Int, 1)]

  -- samplingLock_waitersHoldThePool: every batch of a busy capped project waited for its lock on a connection of the
  -- pool the web and every other project use.
  it "batches of one capped project waiting to be sampled hold one connection between them" \tr0 -> do
    (trC, pid, key) <- cappedExpecting tr0 0
    let send tr body = runTestBg frozenTime tr $ OtlpServer.processLogsRequest Nothing (createOtelLogAtTime key [body] frozenTime)
    send trC "first"
    bracket (mkHasqlPool 2 trC.trConnStr) OHasql.release \pool -> do
      let tr = trC{trATCtx = trC.trATCtx{Config.hasqlPool = pool}}
          waiting = dbOne @_ @Int tr "SELECT count(*)::int FROM pg_locks WHERE locktype = 'advisory' AND NOT granted" ()
      withAsync (withResource tr.trPool \c -> PGS.withTransaction c do
        _ :: [Only Text] <- PGS.query c "SELECT pg_advisory_xact_lock(hashtextextended('ingest_sampling:' || ?::text, 0))::text" (Only pid)
        threadDelay 8_000_000) \_ -> do
        threadDelay 500_000
        withAsync (concurrently (send tr "second") (send tr "third")) \both -> do
          eventually waiting (> 0) >>= (`shouldSatisfy` (> 0))
          threadDelay 1_000_000
          Timeout.timeout 3_000_000 (runQueryEffect tr $ Projects.samplingToday testPid frozenTime) >>= (`shouldSatisfy` isJust)
          void $ wait both
    logCount trC pid `shouldReturn` 3

  -- Past its budget a capped project keeps a share paced across the day, each kept record
  -- weighted by how many it stands for. The bounds are statistical.
  it "free tier sampling keeps a paced weighted share, error traces whole and metric series whole" \tr0 -> do
    -- Yesterday from this hour on brought twice the 8,000-event (non-error) budget: keep half.
    (tr, pid, key) <- cappedExpecting tr0 16000
    runTestBg frozenTime tr $ OtlpServer.processLogsRequest Nothing (createOtelLogAtTime key [show i | i <- [1 .. 400 :: Int]] frozenTime)
    kept <- logCount tr pid
    kept `shouldSatisfy` \k -> k > 160 && k < 240
    dbQuery tr [sql|SELECT SUM(seen)::INT, SUM(kept)::INT FROM projects.ingest_sampling WHERE project_id = ? AND hour >= date_trunc('day', ?::timestamptz, 'UTC')|] (pid, frozenTime) `shouldReturn` [(400 :: Int, kept)]
    telemetryDbQuery tr [sql|SELECT DISTINCT (attributes->'monoscope'->>'sample_weight')::float8 FROM otel_logs_and_spans WHERE project_id = ?|] (Only pid.toText) `shouldReturn` [Only (2 :: Double)]

    -- Errors draw on their own reserve (no history: kept at 1) while the rest is kept at 0.1.
    (trE, errPid, errKey) <- cappedExpecting tr0 80000
    let hex n i = T.justifyRight n '0' (show i)
        spanAt t s err = mkSpanRequest (hex 32 t) (hex 16 (t * 10 + s)) Nothing "op" [] ((defMessage & PTF.code .~ PT.Status'STATUS_CODE_ERROR) <$ guard err) [] (mkResource errKey []) frozenTime
        spans = [spanAt t s (s == 1) | t <- [1 .. 20 :: Int], s <- [1 .. 3]] <> [spanAt t 1 False | t <- [101 .. 300]]
    runTestBg frozenTime trE $ OtlpServer.processTraceRequest Nothing (defMessage & TSF.resourceSpans .~ concatMap (^. TSF.resourceSpans) spans)
    perTrace :: [(Text, Int)] <- telemetryDbQuery trE [sql|SELECT context___trace_id, COUNT(*)::INT FROM otel_logs_and_spans WHERE project_id = ? GROUP BY 1|] (Only errPid.toText)
    let (errorTraces, okTraces) = L.partition ((`elem` map (hex 32) [1 .. 20 :: Int]) . fst) perTrace
    map snd errorTraces `shouldBe` replicate 20 3
    length okTraces `shouldSatisfy` \k -> k > 5 && k < 45

    (trM, metricPid, metricKey) <- cappedExpecting tr0 16000
    let points = [createGaugeMetricAtTime metricKey [] [] ("m" <> show i) 1 t | i <- [1 .. 200 :: Int], t <- [frozenTime, addUTCTime 60 frozenTime]]
    runTestBg frozenTime trM $ OtlpServer.processMetricsRequest Nothing (defMessage & MSF.resourceMetrics .~ concatMap (^. MSF.resourceMetrics) points)
    perSeries :: [(Text, Int)] <- telemetryDbQuery trM [sql|SELECT metric_name, COUNT(*)::INT FROM otel_metrics WHERE project_id = ? GROUP BY 1|] (Only metricPid.toText)
    L.nub (map snd perSeries) `shouldBe` [2]
    length perSeries `shouldSatisfy` \k -> k > 60 && k < 140

  -- freeTierSampling_wholeBatchOneRate_capsAtHardCap: one keep rate, read before the batch, applied to
  -- all of it, so one large export, or several at once, stored past the hard cap.
  it "freeTierSampling_wholeBatchOneRate_capsAtHardCap" \tr0 -> do
    (tr, pid, key) <- cappedExpecting tr0 0
    let nearCap = IngestBudget.hardCap Projects.freeTierDailyMaxEvents - 100
        errSpans n = defMessage & TSF.resourceSpans .~ concat [mkSpanRequest (T.justifyRight 32 '0' (show (n * 1000 + i))) (T.justifyRight 16 '0' (show i)) Nothing "op" [] (Just (defMessage & PTF.code .~ PT.Status'STATUS_CODE_ERROR)) [] (mkResource key []) frozenTime ^. TSF.resourceSpans | i <- [1 .. 150 :: Int]]
    dbExec tr [sql|INSERT INTO projects.ingest_sampling (project_id, hour, is_error, seen, kept) VALUES (?, date_trunc('hour', ?::timestamptz, 'UTC'), false, ?, ?)|] (pid, frozenTime, nearCap, nearCap)
    void $ concurrently (runTestBg frozenTime tr $ OtlpServer.processTraceRequest Nothing (errSpans 1)) (runTestBg frozenTime tr $ OtlpServer.processTraceRequest Nothing (errSpans 2))
    logCount tr pid `shouldReturn` 100


-- | A project created through the onboarding handler, with the session refreshed to see it.
onboarded :: TestResources -> IO (TestResources, Projects.ProjectId)
onboarded tr = do
  Header location <- lookupResponseHeader @"Location" <$> runAuthHandler tr CreateProject.projectOnboardingH
  pid <- maybe (fail $ "no project id in " <> toString location) (pure . UUIDId) $ UUID.fromText $ T.takeWhile (/= '/') $ T.drop 3 location
  (,pid) <$> fresh tr


-- | @tr@ with its session refreshed, so it sees projects created or changed since.
fresh :: TestResources -> IO TestResources
fresh tr = refreshSession tr.trPool tr.trATCtx.hasqlPool tr.trSessAndHeader <&> \s -> tr{trSessAndHeader = s}


settingsHtml :: TestResources -> Projects.ProjectId -> IO Text
settingsHtml tr pid = fresh tr >>= \t -> renderT <$> call t (CreateProject.projectSettingsGetH pid)


-- | The project notice with this id on the settings page, if shown.
noticeOf :: Projects.ProjectId -> TestResources -> Text -> IO [Text]
noticeOf pid tr noticeId = elementsWith ["id=\"" <> noticeId <> "\""] <$> settingsHtml tr pid


realS3Form :: TestResources -> Projects.ProjectS3Bucket
realS3Form tr = let env = tr.trATCtx.config in Projects.ProjectS3Bucket{accessKey = env.s3AccessKey, secretKey = env.s3SecretKey, region = env.s3Region, bucket = env.s3Bucket, endpointUrl = env.s3Endpoint}


firstMonitor :: Monitors.AlertUpsertForm
firstMonitor = Monitors.AlertUpsertForm{unit = Nothing, alertId = Nothing, alertThreshold = 1, warningThreshold = Nothing, recipientEmails = [], recipientSlacks = [], recipientEmailAll = Nothing, direction = Issues.Above, title = "First monitor", severity = "Warning", subject = "First monitor", message = "First monitor", query = "kind == \"server\" | summarize count()", since = "1h", from = "", to = "", frequency = Nothing, timeWindow = Just "1h", conditionType = Just "threshold_exceeded", source = Nothing, vizType = Nothing, teams = [], alertRecoveryThreshold = Nothing, warningRecoveryThreshold = Nothing, widgetId = Nothing, dashboardId = Nothing, notifyAfterCheck = Nothing, notifyAfter = Nothing, stopAfterCheck = Nothing, stopAfter = Nothing, environment = Nothing, service = Nothing}


stripeApi :: Text -> Text
stripeApi = ("https://api.stripe.com/v1/" <>)


billingNotices :: TestResources -> Projects.ProjectId -> IO [BJ.BgJobs]
billingNotices tr pid =
  map (\(Only (Aeson job)) -> job)
    <$> dbQuery
      tr
      [sql|SELECT payload FROM background_jobs WHERE payload->>'tag' = 'BillingPlanChanged' AND payload->'contents'->>0 = ? ORDER BY id|]
      (Only pid.toText)


-- | Release two real requests only after both reach the held project row.
concurrentlyAtProjectLock :: TestResources -> Projects.ProjectId -> IO a -> IO (a, a)
concurrentlyAtProjectLock tr pid request = do
  release <- newEmptyMVar
  withResource tr.trPool \conn ->
    withAsync (takeMVar release >> concurrently request request) \requests -> do
      PGS.withTransaction conn do
        void (PGS.query conn [sql|SELECT id FROM projects.projects WHERE id = ? FOR UPDATE|] (Only pid) :: IO [Only Projects.ProjectId])
        putMVar release ()
        let blocked = do
              void (PGS.query_ conn "SELECT pg_stat_clear_snapshot()" :: IO [Only ()])
              PGS.query_ conn [sql|SELECT COUNT(*) FROM pg_stat_activity WHERE datname = current_database() AND cardinality(pg_blocking_pids(pid)) > 0|] :: IO [Only Int]
        eventually blocked (== [Only 2]) `shouldReturn` [Only 2]
      wait requests


data BillingFixture = StripeFixture | LemonFixture deriving stock (Eq)


-- | Signed subscription transitions; every HTTP request is recorded, including email.
billingTransitionFixture :: TestResources -> BillingFixture -> IO (TestResources, Projects.ProjectId, Bool -> IO [(Text, LByteString)])
billingTransitionFixture tr0 provider = do
  (tr, pid) <- onboarded tr0
  void $ runQueryEffect tr $ case provider of
    StripeFixture -> Projects.updateStripeProjectBilling pid (Projects.PlanName "Startup") (Projects.SubId "sub_notice") (Projects.SubItemId "si_notice") (Projects.CustomerId "cus_notice") Nothing
    LemonFixture -> Projects.updateProjectPricing pid (Projects.PlanName "Startup") (Projects.SubId "12345") (Projects.SubItemId "111") (Projects.OrderId "67890")
  let app = tr.trATCtx
      cfg = app.config{Config.smtpHost = "", Config.postmarkToken = "fixture-token", Config.stripeWebhookSecret = "fixture-stripe-signing", Config.lemonSqueezyWebhookSecret = "fixture-lemon-signing", Config.lsWebhookSigEnforce = True}
      sealed = tr{trATCtx = app{Config.config = cfg}}
      deliver upgraded = do
        now <- getTestTime tr.trTestClock
        (requests, response) <-
          runAsBaseRecordingHTTP
            sealed
            ( case provider of
                StripeFixture -> do
                  let body =
                        stripeEvent (if upgraded then "customer.subscription.updated" else "customer.subscription.deleted")
                          $ if upgraded
                            then AE.object ["id" AE..= ("sub_notice" :: Text), "status" AE..= ("active" :: Text), "items" AE..= AE.object ["data" AE..= V.singleton (AE.object ["id" AE..= ("si_notice" :: Text), "price" AE..= AE.object ["id" AE..= ("price_graduated" :: Text)]])]]
                            else AE.object ["id" AE..= ("sub_notice" :: Text)]
                  Settings.stripeWebhookPostH (Just $ stripeSig cfg.stripeWebhookSecret now body) body
                LemonFixture -> do
                  let body = toStrict $ AE.encode $ lsEvent cfg.lemonSqueezyWebhookSecret (if upgraded then "subscription_resumed" else "subscription_cancelled") pid
                      signature = decodeUtf8 $ B16.encode $ BA.convert (HMAC.hmac (encodeUtf8 @Text @ByteString cfg.lemonSqueezyWebhookSecret) body :: HMAC.HMAC SHA256)
                  Settings.webhookPostH (Just signature) body
            )
        renderT response
          `shouldBe` ( case provider of
                         StripeFixture -> if upgraded then "subscription updated" else "subscription deleted"
                         LemonFixture -> if upgraded then "upgraded" else "downgraded"
                     )
        pure requests
  pure (sealed, pid, deliver)


-- | A signed checkout.session.completed moving @pid@ onto @newSub@; returns the outgoing Stripe requests.
stripeCheckoutCompleted :: TestResources -> Projects.ProjectId -> Text -> [(AE.Key, Text)] -> IO [(Text, LByteString)]
stripeCheckoutCompleted tr pid newSub metadata = do
  (requests, status) <-
    stripeWebhook tr (\_ _ -> pure Nothing) "checkout.session.completed"
      $ AE.object ["client_reference_id" AE..= pid.toText, "subscription" AE..= newSub, "customer" AE..= ("cus_test" :: Text), "payment_status" AE..= ("paid" :: Text), "metadata" AE..= AE.object (map (fmap AE.toJSON) metadata)]
  status `shouldBe` 200
  pure requests


-- | Deliver a Stripe event of @eventType@ wrapping @obj@, signed now with the configured secret.
stripeWebhook :: TestResources -> (Options -> String -> IO (Maybe LByteString)) -> Text -> AE.Value -> IO ([(Text, LByteString)], Int)
stripeWebhook tr responses eventType obj = do
  now <- getTestTime tr.trTestClock
  let body = stripeEvent eventType obj
  stripeDeliver tr responses (Just $ stripeSig tr.trATCtx.config.stripeWebhookSecret now body) body


-- | POST @body@ with the Stripe-Signature header @sigHeader@, answering Stripe calls from
-- @responses@ (invoice reads default to open); returns the outgoing requests and HTTP status.
stripeDeliver :: TestResources -> (Options -> String -> IO (Maybe LByteString)) -> Maybe Text -> ByteString -> IO ([(Text, LByteString)], Int)
stripeDeliver tr responses sigHeader body = do
  let appCtx = tr.trATCtx
      isolated = tr{trATCtx = appCtx{Config.config = appCtx.config{Config.smtpHost = "127.0.0.1", Config.smtpPort = 1, Config.smtpUsername = "", Config.smtpPassword = "", Config.postmarkToken = ""}}}
  runAsBaseRecordingHTTP isolated $ catchError @ServantS.ServerError (withHTTPResponses (\opts url -> (<|> ("{\"status\":\"open\"}" <$ guard (stripeApi "invoices/" `T.isPrefixOf` toText url))) <$> responses opts url) (Settings.stripeWebhookPostH sigHeader body) $> 200) (\_ err -> pure err.errHTTPCode)


stripeEvent :: Text -> AE.Value -> ByteString
stripeEvent eventType obj = toStrict $ AE.encode $ AE.object ["type" AE..= eventType, "data" AE..= AE.object ["object" AE..= obj]]


-- | @t=<epoch>,v1=<hmac>@ over @"<t>.<body>"@, signed with @secret@ at @at@.
stripeSig :: Text -> UTCTime -> ByteString -> Text
stripeSig secret at body = "t=" <> ts <> ",v1=" <> decodeUtf8 (B16.encode $ BA.convert mac)
  where
    ts = show @Text @Integer $ round $ utcTimeToPOSIXSeconds at
    mac = HMAC.hmac (encodeUtf8 @Text @ByteString secret) (encodeUtf8 @Text @ByteString ts <> "." <> body) :: HMAC.HMAC SHA256


-- | Signed with @secret@ as 'Settings.lsCheckoutUrl' signs a checkout for @pid@.
lsEvent :: Text -> Text -> Projects.ProjectId -> Settings.WebhookData
lsEvent secret eventName pid =
  Settings.WebhookData
    { dataVal = Settings.DataVals{id = "sub_123", attributes = Settings.Attributes{firstSubscriptionItem = Just Settings.FirstSubItem{id = 111, subscriptionId = 12345}, subscriptionId = Nothing, productName = Just "Test Plan", orderId = Just 67890, userEmail = "test@example.com", status = Nothing}}
    , meta = Settings.MetaData{customData = Just Settings.CustomData{projectId = Just pid.toText, projectSig = Just $ Settings.lsCheckoutSig secret pid}, eventName}
    }


-- | Put a project on a plan/provider footing. `billing_day` anchors the cycle (2023-01-02, so
-- the current one began this month) and `usage_last_reported` is the watermark the job clamps.
-- A `sub_` prefixed sub_id means Stripe, a numeric one Lemon Squeezy.
setBilling :: TestResources -> Projects.ProjectId -> Text -> Maybe Text -> Maybe Text -> UTCTime -> IO ()
setBilling tr pid plan subItem subId lastReported' =
  dbExec tr [sql|UPDATE projects.projects SET payment_plan = ?, first_sub_item_id = ?, sub_id = ?, billing_day = ?, usage_last_reported = ? WHERE id = ?|] (plan, subItem, subId, UTCTime (fromGregorian 2023 1 2) 0, lastReported', pid)


stripeSub :: Maybe Text
stripeSub = Just "sub_test_reportusage"


-- | Ingest @logs@ log lines and @metrics@ datapoints at @at@, and start @replays@ sessions an
-- hour before it (`created_at`, written once, is what billing counts).
seedUsage :: TestResources -> Projects.ProjectId -> UTCTime -> Int -> Int -> Int -> IO ()
seedUsage tr pid at logs metrics replays = do
  key <- createTestAPIKey tr pid "report-usage-key"
  for_ @[] [1 .. logs] \i -> receiveLog tr key ("usage line " <> show i) at
  for_ @[] [1 .. metrics] \i -> runTestBg at tr $ OtlpServer.processMetricsRequest (Just key) (createGaugeMetricAtTime "" [] [] ("usage.metric." <> show i) (fromIntegral i) at)
  for_ @[] [1 .. replays] \i ->
    dbExec tr [sql|INSERT INTO projects.replay_sessions (session_id, project_id, last_event_at, merged, created_at, updated_at) VALUES (gen_random_uuid(), ?, ?, FALSE, ?, ?)|] (pid, addUTCTime (-3600) at, addUTCTime (fromIntegral i - 3600) at, at)


-- | A log dated and received at @at@ on the test clock: usage is metered on receive time.
receiveLog :: TestResources -> Text -> Text -> UTCTime -> IO ()
receiveLog tr key body at = runTestBg at tr $ OtlpServer.processLogsRequest (Just key) (createOtelLogAtTime "" [body] at)


-- | Run ReportUsage at @t@ with provider calls recorded, never sent.
-- | Report the window ending at @t@, run once it has settled.
report :: TestResources -> Projects.ProjectId -> UTCTime -> IO [(Text, LByteString)]
report tr pid t = fst <$> runTestBgRecordingHTTP (addUTCTime usageSettleTime t) tr (BJ.processBackgroundJob tr.trATCtx (BJ.ReportUsage pid))


withLease :: TestResources -> Projects.ProjectId -> IO a -> IO a
withLease tr pid act = withResource tr.trPool \conn -> PGS.withTransaction conn do
  void (PGS.query conn [sql|SELECT pg_advisory_xact_lock(hashtext(?))|] (Only ("report_usage:" <> pid.toText)) :: IO [Only ()])
  act


-- | (event_name, payload[value]) of each Stripe meter event: the meter identity rides the body.
stripeMeters :: [(Text, LByteString)] -> [(ByteString, ByteString)]
stripeMeters reqs = sort [(n, v) | (u, b) <- reqs, "stripe.com" `T.isInfixOf` u, let f = parseSimpleQuery (toStrict b), Just n <- [lookup "event_name" f], Just v <- [lookup "payload[value]" f]]


lsPosts :: [(Text, LByteString)] -> [Text]
lsPosts reqs = [decodeUtf8 b | (u, b) <- reqs, "lemonsqueezy.com" `T.isInfixOf` u]


submissions :: TestResources -> Projects.ProjectId -> IO [(UTCTime, UTCTime, Int, Text)]
submissions tr pid = dbQuery tr [sql|SELECT window_start, window_end, quantity::INT, status FROM projects.usage_report_submissions WHERE project_id = ? ORDER BY created_at|] (Only pid)


-- | (meter_kind, quantity, status) per chunk.
metered :: TestResources -> Projects.ProjectId -> IO [(Text, Int, Text)]
metered tr pid = dbQuery tr [sql|SELECT meter_kind, quantity::INT, status FROM projects.usage_report_submissions WHERE project_id = ? ORDER BY created_at, meter_kind|] (Only pid)


-- | (total_requests, total_metrics, total_replays) per recorded window.
dailyUsage :: TestResources -> Projects.ProjectId -> IO [(Int, Int, Int)]
dailyUsage tr pid = dbQuery tr [sql|SELECT total_requests::INT, total_metrics::INT, total_replays::INT FROM apis.daily_usage WHERE project_id = ? ORDER BY window_end|] (Only pid)


lastReported :: TestResources -> Projects.ProjectId -> IO UTCTime
lastReported tr pid = dbOne tr [sql|SELECT usage_last_reported FROM projects.projects WHERE id = ?|] (Only pid)


logCount :: TestResources -> Projects.ProjectId -> IO Int
logCount tr pid = sum . map fromOnly <$> telemetryDbQuery tr [sql|SELECT COUNT(*)::INT FROM otel_logs_and_spans WHERE project_id = ?|] (Only pid.toText)


-- | A Free project with the free tier on and yesterday's non-error traffic from this hour on
-- (which paces today's keep rate), plus an API key.
cappedExpecting :: TestResources -> Int -> IO (TestResources, Projects.ProjectId, Text)
cappedExpecting tr0 seenAhead = do
  let tr = tr0{trATCtx = tr0.trATCtx{Config.config = tr0.trATCtx.config{Config.enableFreetier = True}}}
  pid <- createTestProject tr "free-tier-sampling"
  setBilling tr pid "Free" Nothing Nothing frozenTime
  key <- createTestAPIKey tr pid "free-tier-sampling-key"
  dbExec tr [sql|INSERT INTO projects.ingest_sampling (project_id, hour, is_error, seen) VALUES (?, date_trunc('hour', ?::timestamptz, 'UTC') - interval '1 day', false, ?)|] (pid, frozenTime, seenAhead)
  pure (tr, pid, key)
