module Pages.OnboardingSpec (spec) where

import BackgroundJobs (checkTriggeredQueryMonitors)
import Data.Effectful.LLM qualified as ELLM
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Data.UUID.V4 (nextRandom)
import Models.Apis.Monitors qualified as Monitors
import Effectful.Dispatch.Dynamic (interpose, send)
import Models.Apis.Uptime qualified as Health
import Models.Projects.OnboardingInstrument.Types (PatchFile (..), PatchPlan (..))
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as Projects
import Network.HTTP.Client qualified as HC
import Pages.Home qualified as Home
import Pages.Onboarding qualified as Onboarding
import Pages.Uptime qualified as Uptime
import Pkg.OnboardingDiscovery qualified as Discovery
import Pkg.OnboardingInstrument qualified as Instrument
import Pkg.TestUtils
import System.Config (AuthContext (..), EnvConfig (..))
import System.IO.Error (userError)
import UnliftIO.Exception (throwIO)
import Web.Auth qualified as Auth
import Web.I18n qualified as I18n


spec :: Spec
spec = around withTestResources $ describe "Onboarding" do
  it "onboardingUptime_retriesReuseTheCheckWithoutFabricatingProbeResults" \tr -> do
    pid <- createTestProject tr "Shop"
    let create = Onboarding.onboardingCreateUptimesPostH pid (Onboarding.CreateUptimesForm ["{\"url\":\"https://example.com\",\"name\":\"Shop\",\"expectedStatus\":204}"] (Just "Store"))
    replicateM_ 2 do
      confirmation <- renderT <$> call tr create
      confirmation `shouldNotSatisfy` T.isInfixOf "href="
      confirmation `shouldContainAll` ["Store Status", "Internal only"]
    resumed <- renderT <$> call tr (Onboarding.onboardingGetH pid (Just Projects.QuickStart))
    resumed `shouldNotSatisfy` T.isInfixOf ("/p/" <> pid.toText <> "/monitors/")
    dbOne @_ @Int tr [sql|SELECT count(*)::int FROM apis.check_results WHERE project_id = ?|] (Only pid) `shouldReturn` 0
    dbOne @_ @Int tr [sql|SELECT count(*)::int FROM apis.prometheus_scrape_configs WHERE project_id = ? AND kind = 'uptime' AND expected_status = 204|] (Only pid) `shouldReturn` 1
    dbOne @_ @Int tr [sql|SELECT cardinality(check_ids) FROM apis.status_pages WHERE project_id = ?|] (Only pid) `shouldReturn` 1

    invalid <- call tr $ Onboarding.onboardingCreateUptimesPostH pid (Onboarding.CreateUptimesForm ["bad", "{\"url\":\"https://example.com/error\",\"name\":\"error\",\"expectedStatus\":404}"] Nothing)
    invalid.createdChecks `shouldBe` []
    renderT invalid `shouldContainAll` ["Discover endpoints again"]
    conflict <- call tr $ Onboarding.onboardingCreateUptimesPostH pid (Onboarding.CreateUptimesForm ["{\"url\":\"https://example.com/other\",\"name\":\"Shop\",\"expectedStatus\":200}"] Nothing)
    renderT conflict `shouldContainAll` ["already in use"]
    renderT conflict `shouldNotSatisfy` T.isInfixOf "href="
    pages <- renderT <$> call tr (Uptime.statusPagesGetH pid)
    pages `shouldContainAll` ["Store Status", "Awaiting first result"]

  it "onboardingUptime_keepsNewChecksOffExistingPublicPages" \tr -> do
    pid <- createTestProject tr "Shop"
    Right _ <- call tr $ Uptime.statusPagePostH pid (Uptime.StatusPageForm "Public" "shop" Nothing Health.VPublic [])
    created <- call tr $ Onboarding.onboardingCreateUptimesPostH pid (Onboarding.CreateUptimesForm ["{\"url\":\"https://example.com\",\"name\":\"Shop\",\"expectedStatus\":204}"] (Just "Store"))
    (.visibility) <$> created.createdStatusPage `shouldBe` Just Health.VInternal

  -- onboardingMonitors_lowTrafficDoesNotPage: the default error-rate monitor read 1 failure in 3 requests
  -- as 33% and paged a brand-new project; it now needs 20 requests in its window.
  it "onboardingMonitors_lowTrafficDoesNotPage" \tr -> do
    now <- getCurrentTime
    pids <- forM [3, 25] \n -> do
      pid <- createTestProject tr ("Traffic " <> show n)
      dbExec tr "UPDATE projects.projects SET payment_plan = 'ONBOARDING' WHERE id = ?" (Only pid)
      void $ testServant tr $ Onboarding.onboardingFinishPostH pid
      key <- createTestAPIKey tr pid "traffic"
      replicateM_ n $ ingestTraceWithException tr key "GET /checkout" "CheckoutError" "boom" "" now
      pure pid
    advanceMinutes tr 1
    void $ captureNotifs tr checkTriggeredQueryMonitors
    forM pids (\pid -> runQueryEffect tr (fmap (.currentStatus) <$> Monitors.queryMonitorByTitle pid "Error rate above 5%"))
      `shouldReturn` [Just Monitors.MSNormal, Just Monitors.MSAlerting]

  -- 2026-11 audit: quick-start and finish were gated at membership, so a read-only viewer
  -- renamed the project and marked onboarding steps complete.
  -- instrumentationPlan_usesTheConfiguredModelAndKey: the plan call passed its system prompt as the
  -- model and an empty key, so every plan failed and fell back to the template.
  it "instrumentationPlan_usesTheConfiguredModelAndKey" \tr -> do
    seen <- newIORef []
    let cfg = tr.trATCtx.config
        model = interpose @ELLM.LLM \_ -> \case
          ELLM.CallLLM m _ key -> modifyIORef seen ((m, key) :) $> Right "{\"stack\":\"Node.js\",\"summary\":\"OTel setup\",\"files\":[{\"path\":\"otel.ts\",\"content\":\"// otel\"}]}"
          request -> send @ELLM.LLM $ coerce request
    plan <- runTestBg frozenTime tr $ model $ Instrument.generateInstrumentationPlan cfg testPid "Node.js" "acme/shop" ["package.json"] [("package.json", "{}")]
    map (.path) plan.files `shouldBe` ["otel.ts"]
    readIORef seen `shouldReturn` [(cfg.openaiModel, cfg.openaiApiKey)]

  it "onboardingWrites_requireTheEditorRole" \tr -> do
    pid <- createTestProject tr "Acme Shop"
    dbExec tr "UPDATE projects.projects SET payment_plan = 'ONBOARDING' WHERE id = ?" (Only pid)
    let title = dbOne @_ @Text tr [sql|SELECT title FROM projects.projects WHERE id = ?|] (Only pid)
        completedSteps = dbOne @_ @Int tr [sql|SELECT coalesce(array_length(onboarding_steps_completed, 1), 0)::int FROM projects.projects WHERE id = ?|] (Only pid)
        quickStart name = Onboarding.onboardingQuickStartPostH pid (Onboarding.QuickStartForm name "usa" "url")
    setRole tr pid ProjectMembers.PView
    httpStatus tr (void $ Onboarding.promptCopiedH pid) `shouldReturn` 403
    httpStatus tr (void $ quickStart "Renamed by a viewer") `shouldReturn` 403
    httpStatus tr (void $ Onboarding.onboardingFinishPostH pid) `shouldReturn` 403
    -- onboardingInfoPostH/onboardingConfPostH: the step forms had the same membership-only gate.
    httpStatus tr (void $ Onboarding.onboardingInfoPostH pid (Onboarding.OnboardingInfoForm "Vic" "Viewer" "Renamed by a viewer" "1-10" "search")) `shouldReturn` 403
    httpStatus tr (void $ Onboarding.onboardingConfPostH pid (Onboarding.OnboardingConfForm "usa" ["logs"])) `shouldReturn` 403
    (,) <$> title <*> completedSteps `shouldReturn` ("Acme Shop", 0)

    setRole tr pid ProjectMembers.PEdit
    replicateM_ 2 $ httpStatus tr (void $ quickStart "Renamed by an editor") `shouldReturn` 200
    title `shouldReturn` "Renamed by an editor"
    dbOne @_ @Int tr "SELECT count(*)::int FROM monitors.query_monitors WHERE project_id = ? AND deactivated_at IS NULL" (Only pid) `shouldReturn` 0

  -- editorFinish_leavesPlanAndMembers: finishing settled the project on Free, which deactivates everyone but the owner.
  it "onboardingFinish_byAnEditor_leavesThePlanToAnAdmin" \tr -> do
    pid <- createTestProject tr "Acme Shop"
    dbExec tr "UPDATE projects.projects SET payment_plan = 'ONBOARDING' WHERE id = ?" (Only pid)
    colleague <- UUIDId @"user" <$> nextRandom
    dbExec tr [sql|INSERT INTO users.users (id, email) VALUES (?, 'colleague@acme.test')|] (Only colleague)
    dbExec tr [sql|INSERT INTO projects.project_members (project_id, user_id, permission) VALUES (?, ?, 'admin')|] (pid, colleague)
    let plan = dbOne @_ @Text tr [sql|SELECT payment_plan FROM projects.projects WHERE id = ?|] (Only pid)
        colleagueActive = dbOne @_ @Bool tr [sql|SELECT active FROM projects.project_members WHERE project_id = ? AND user_id = ?|] (pid, colleague)
        monitors = dbOne @_ @Int tr [sql|SELECT count(*)::int FROM monitors.query_monitors WHERE project_id = ?|] (Only pid)
        home = httpStatus tr $ void $ Home.homeGetH pid
    setRole tr pid ProjectMembers.PEdit
    home `shouldReturn` 302
    void $ testServant tr $ Onboarding.onboardingFinishPostH pid
    (,,) <$> plan <*> colleagueActive <*> monitors `shouldReturn` ("ONBOARDING", True, 2)
    home `shouldReturn` 200
    -- An admin still settles the plan, on the last step, without a second set of defaults.
    setRole tr pid ProjectMembers.PAdmin
    home `shouldReturn` 302
    void $ testServant tr $ Onboarding.onboardingFinishPostH pid
    (,) <$> plan <*> monitors `shouldReturn` ("Free", 2)
    home `shouldReturn` 200

  -- The same audit: discover-urls is an outbound fetch the caller chooses, so it must refuse
  -- the share-nothing demo guest and a viewer before any request leaves the host.
  it "discoverUrls_refusesTheDemoGuestAndViewerBeforeAnyFetch" \tr -> do
    Right guest <-
      runTestEffect tr.trPool tr.trATCtx.hasqlPool tr.trLogger tr.trTracerProvider
        $ Auth.sessionByID Nothing "requestID" False "light" I18n.En Nothing Nothing (Just "/p/00000000-0000-0000-0000-000000000000/") Auth.ChallengeRedirect
    let form = Onboarding.DiscoverUrlForm "http://127.0.0.1.nip.io:9999/"
        asGuest = tr{trSessAndHeader = guest}
    httpStatus asGuest (void $ Onboarding.onboardingDiscoverUrlsPostH Projects.demoProjectId form) `shouldReturn` 403

    pid <- createTestProject tr "Acme Shop"
    setRole tr pid ProjectMembers.PView
    httpStatus tr (void $ Onboarding.onboardingDiscoverUrlsPostH pid form) `shouldReturn` 403

  -- The probe must run through the caller's manager: that is how the resolved-address guard
  -- ('System.Config.newProbeManagers') applies. A manager that refuses every connection
  -- therefore yields no status at all, even though the name is public.
  it "discovery_probesThroughTheSuppliedManager" \tr -> do
    let settings =
          HC.defaultManagerSettings
            { HC.managerRawConnection = pure \_ _ _ -> throwIO (userError "refused by the destination policy")
            , HC.managerTlsConnection = pure \_ _ _ -> throwIO (userError "refused by the destination policy")
            }
    mgr <- HC.newManager settings
    results <- runQueryEffect tr $ Discovery.probeCandidateUrls mgr "https://example.com"
    results `shouldSatisfy` (not . null)
    for_ results \r -> (r.status, isJust r.err) `shouldBe` (Nothing, True)
