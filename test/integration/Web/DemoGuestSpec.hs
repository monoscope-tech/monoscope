module Web.DemoGuestSpec (spec) where

import BackgroundJobs qualified as Jobs
import Control.Concurrent.QSem (newQSem)
import Control.Lens ((.~))
import Data.Aeson qualified as AE
import Data.ByteString qualified as BS
import Data.Effectful.Hasql qualified as Hasql
import Data.List (lookup)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Display (display)
import Data.Time (addUTCTime)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUIDV4
import Data.Vector qualified as V
import Effectful.Concurrent (runConcurrent)
import Effectful.Error.Static (catchError)
import Models.Apis.Issues qualified as Issues
import Models.Apis.Monitors qualified as MonitorsM
import Models.Apis.Uptime qualified as UptimeM
import Models.Projects.Dashboards qualified as DashboardsM
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as Projects
import Network.HTTP.Types (hCookie)
import Network.HTTP.Types qualified as H
import Network.Wai qualified as Wai
import Network.Wai.Test qualified as WT
import Opentelemetry.OtlpServer qualified as OtlpServer
import Pages.AIThreads qualified as AIThreads
import Pages.Bots.Discord qualified as Discord
import Pages.Charts.Charts qualified as Charts
import Pages.CommandPalette qualified as CommandPalette
import Pages.Dashboards qualified as Dashboards
import Pages.Endpoints qualified as ApiCatalog
import Pages.Home qualified as Home
import Pages.Issues qualified as IssuesPage
import Pages.LogExplorer.Log qualified as Log
import Pages.LogExplorer.QueryLibrary qualified as QueryLibrary
import Pages.Monitors qualified as Monitors
import Pages.Onboarding qualified as Onboarding
import Pages.Projects (TBulkActionForm (..))
import Pages.Projects qualified as ProjectsPage
import Pages.Settings (PrometheusForm (..))
import Pages.Settings qualified as Settings
import Pages.Share qualified as Share
import Pages.Uptime qualified as Uptime
import Pkg.Components.Widget qualified as Widget
import Pkg.Parser (QueryComponents (finalSqlQuery), TemplateLang (..), defSqlQueryCfg, fillQueryTemplate, parseQueryToAST, parseQueryToComponents)
import Pkg.Parser.Expr (Expr (And, FreeText), Subject (..), ToQueryText (toQText), pExpr)
import Pkg.Parser.Stats (AggFunction (Count), ArithOp (Add), ScalarExpr (SAgg, SArith), definedNames)
import Pkg.TestUtils
import Pkg.Tickets qualified as Tickets
import Proto.Opentelemetry.Proto.Collector.Logs.V1.LogsService_Fields qualified as LSF
import Proto.Opentelemetry.Proto.Logs.V1.Logs_Fields qualified as PLF
import Servant qualified
import System.Config qualified as Config
import System.Server qualified as Server
import System.Timeout (timeout)
import Text.Megaparsec (parse)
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
            , httpStatus who (Onboarding.onboardingCreateUptimesPostH testPid Onboarding.CreateUptimesForm{projectName = Nothing, selected = ["{\"url\":\"https://api.acme.com/health\",\"name\":\"Acme\",\"expectedStatus\":200}"]})
            , httpStatus who (AIThreads.routineInstallPostH testPid (AIThreads.RoutineTemplateForm "unknown"))
            , httpStatus who (AIThreads.startThreadPostHWithTools Nothing testPid (formOf "query=Every+hour&mode=routine&intervalMinutes=15"))
            , httpStatus who (Monitors.alertUpsertPostH testPid (formOf "alertThreshold=1&direction=above&title=t&severity=warning&subject=s&message=m&query=name%20!%3D%20null&since=1H&from=&to="))
            , httpStatus who (Dashboards.widgetAlertUpsertH testPid "any" Nothing (formOf "widgetId=any&query=name%20!%3D%20null&alertThreshold=1&direction=above"))
            ]
    writes guest "guest-acme" `shouldReturn` replicate 8 403
    writes tr "member-acme" `shouldReturn` replicate 8 200
    httpStatus guest (Home.slackConnectPostH testPid) `shouldReturn` 403

  -- refusedPage_wasBlank: the sidebar's Storage link gave a guest an empty 403, a white page with no way back.
  it "refusedPage_opensAsAPageThatSaysSo" \tr -> do
    let open headers = WT.runSession (WT.request $ WT.setPath Wai.defaultRequest{Wai.requestHeaders = headers} "/p/00000000-0000-0000-0000-000000000000/byob_s3") $ Server.mkServer tr.trLogger tr.trATCtx tr.trTracerProvider
        accept = [("Accept", "text/html,application/xhtml+xml,*/*;q=0.8")]
        body = decodeUtf8 . WT.simpleBody
    opened <- open accept
    (H.statusCode $ WT.simpleStatus opened, snd <$> find ((== "Content-Type") . fst) (WT.simpleHeaders opened)) `shouldBe` (403, Just "text/html; charset=utf-8")
    body opened `shouldSatisfy` T.isInfixOf "have permission to access this resource"
    -- A request from script, or a client that didn't ask for a page, keeps the bare refusal.
    for_ [("HX-Request", "true") : accept, [("Accept", "*/*")], []] \headers -> do
      refused <- open headers
      (H.statusCode $ WT.simpleStatus refused, body refused) `shouldBe` (403, "")

  -- demoChartTabs_wereBlank: in production the guest has no membership row on the demo, and asking for a
  -- chart was refused outright because its PNG link may only be signed for a member (#1167).
  it "demoGuest_getsTheChartWithoutASignedPngLink" \tr -> do
    guest <- asDemoGuest tr
    dbExec tr [sql|DELETE FROM projects.project_members WHERE user_id = (SELECT id FROM users.users WHERE email = ?)|] (Only Projects.demoGuestEmail)
    dbExec tr [sql|UPDATE users.users SET is_sudo = FALSE WHERE email = ?|] (Only Projects.demoGuestEmail)
    let chart who = (\w -> (w.title, isJust w.pngUrl)) <$> call who (Widget.widgetPostH testPid Nothing Nothing Nothing def{Widget.wType = Widget.WTTimeseries, Widget.title = Just "Visualization", Widget.pngUrl = Just "https://forged.example/png"})
    chart guest `shouldReturn` (Just "Visualization", False)
    chart tr `shouldReturn` (Just "Visualization", True)

  -- demoGuest_monitorRedefiners_needARealMember: #1231 moved monitor creation to members, but the handlers
  -- that clone, redefine, retitle or reactivate a query monitor still took the guest's demo edit role.
  it "demoGuest_monitorRedefiners_needARealMember" \tr -> do
    guest <- asDemoGuest tr
    let dashForm t = Dashboards.DashboardForm{Dashboards.title = t, Dashboards.file = "", Dashboards.teams = [], Dashboards.fileDir = Nothing, Dashboards.copyWidgetId = Nothing, Dashboards.sourceDashboardId = Nothing, Dashboards.widgetJson = Nothing}
        newDash t = testServant tr (Dashboards.dashboardsPostH testPid (dashForm t)) >> dbOne tr [sql|SELECT id FROM projects.dashboards WHERE project_id = ? AND title = ?|] (testPid, t)
        rename d = Dashboards.dashboardRenamePatchH testPid d Dashboards.DashboardRenameForm{Dashboards.title = "Renamed", Dashboards.fileDir = Nothing, Dashboards.tags = Nothing}
    did <- newDash "Monitored"
    plain <- newDash "Plain"
    saved <- (.widget) . fromRightShow <$> call tr (Dashboards.dashboardWidgetPutH testPid did Nothing Nothing def{Widget.wType = Widget.WTTimeseries, Widget.title = Just "W", Widget.query = Just "name == \"x\""})
    wid <- maybe (fail "the saved widget has no id") pure saved.id
    void $ call tr $ Dashboards.widgetAlertUpsertH testPid wid (Just did) (formOf $ "widgetId=" <> wid <> "&query=name%20%3D%3D%20%22x%22&alertThreshold=1&direction=above")
    mid <- dbOne tr [sql|SELECT id FROM monitors.query_monitors WHERE project_id = ? AND widget_id = ?|] (testPid, wid)
    let monitors = dbOne @_ @Int tr [sql|SELECT count(*)::int FROM monitors.query_monitors WHERE project_id = ? AND deleted_at IS NULL|] (Only testPid)
        writes who =
          traverse
            (httpStatus who)
            [ void $ Dashboards.dashboardWidgetPutH testPid did (Just wid) Nothing saved{Widget.query = Just "name != null", Widget.alertThreshold = Just 0}
            , void $ Dashboards.dashboardDuplicateWidgetPostH testPid did wid Nothing
            , void $ rename did
            , void $ Dashboards.widgetAlertToggleH testPid wid (Just did)
            , void $ Monitors.alertSingleToggleActiveH testPid (MonitorsM.QueryMonitorId mid)
            , void $ Monitors.alertMuteH testPid (MonitorsM.QueryMonitorId mid) Nothing
            , void $ Monitors.alertBulkActionH testPid MonitorsM.BAReactivate (TBulkActionForm [mid])
            ]
    before <- monitors
    writes guest `shouldReturn` replicate 7 403
    monitors `shouldReturn` before
    httpStatus guest (rename plain) `shouldReturn` 200
    plainWidget <- (.widget) . fromRightShow <$> call tr (Dashboards.dashboardWidgetPutH testPid plain Nothing Nothing def{Widget.wType = Widget.WTTimeseries, Widget.title = Just "P", Widget.query = Just "name == \"x\""})
    plainWid <- maybe (fail "the plain widget has no id") pure plainWidget.id
    httpStatus guest (void $ Dashboards.dashboardDuplicateWidgetPostH testPid plain plainWid Nothing) `shouldReturn` 200
    writes tr `shouldReturn` replicate 7 200

  -- demoGuest_removesMonitoringAndTickets: creating these took a member, but removing or rerouting them did not.
  it "demoGuest_monitorRemovalsAndTrackerWrites_needARealMember" \tr -> do
    guest <- asDemoGuest tr
    issue <- seedIssue tr $ issueSeed Issues.RuntimeException "guest-ticket"
    let newDash t = do
          void $ testServant tr $ Dashboards.dashboardsPostH testPid Dashboards.DashboardForm{Dashboards.title = t, Dashboards.file = "", Dashboards.teams = [], Dashboards.fileDir = Nothing, Dashboards.copyWidgetId = Nothing, Dashboards.sourceDashboardId = Nothing, Dashboards.widgetJson = Nothing}
          did <- dbOne tr [sql|SELECT id FROM projects.dashboards WHERE project_id = ? AND title = ?|] (testPid, t)
          widget <- (.widget) . fromRightShow <$> call tr (Dashboards.dashboardWidgetPutH testPid did Nothing Nothing def{Widget.wType = Widget.WTTimeseries, Widget.title = Just "W", Widget.query = Just "name == \"x\""})
          (did,) <$> maybe (fail "the saved widget has no id") pure widget.id
        monitored t = do
          (did, wid) <- newDash t
          void $ call tr $ Dashboards.widgetAlertUpsertH testPid wid (Just did) (formOf $ "widgetId=" <> wid <> "&query=name%20%3D%3D%20%22x%22&alertThreshold=1&direction=above")
          pure (did, wid)
        clear did = void $ Dashboards.dashboardWidgetReorderPatchH testPid did Nothing mempty
        delete did = void $ Dashboards.dashboardDeleteH testPid did
        bulkDelete dids = void $ Dashboards.dashboardBulkActionPostH testPid Dashboards.BADelete (Dashboards.DashboardBulkActionForm dids [])
        assign who = void $ IssuesPage.triagePostH testPid issue $ IssuesPage.TriageForm Nothing who
        severity = void $ IssuesPage.triagePostH testPid issue $ IssuesPage.TriageForm (Just Issues.Warning) Nothing
        monitors = dbOne @_ @Int tr [sql|SELECT count(*)::int FROM monitors.query_monitors WHERE project_id = ? AND deleted_at IS NULL|] (Only testPid)
    [(d1, w1), (d2, _), (d3, _), (d4, _)] <- traverse monitored ["Alerted 1", "Alerted 2", "Alerted 3", "Alerted 4"]
    [(p1, _), (p2, _), (p3, _)] <- traverse newDash ["Plain 1", "Plain 2", "Plain 3"]
    mid <- dbOne tr [sql|SELECT id FROM monitors.query_monitors WHERE project_id = ? AND widget_id = ?|] (testPid, w1)
    let writes who =
          traverse
            (httpStatus who)
            [ void $ Monitors.alertTeamDeleteH testPid (MonitorsM.QueryMonitorId mid) (UUIDId UUID.nil)
            , void $ Dashboards.widgetAlertDeleteH testPid w1 (Just d1)
            , clear d2
            , delete d3
            , bulkDelete [p3, d4]
            , void $ ProjectsPage.pagerdutyDisconnectH testPid
            , void $ ProjectsPage.trackerSettingsH testPid (Tickets.TrackerSettings $ Just True)
            , void $ ProjectsPage.trackerDisconnectH testPid
            , void $ IssuesPage.ticketPostH testPid issue
            , void $ IssuesPage.errorSubscriptionPostH testPid UUID.nil (IssuesPage.ErrorSubscriptionForm $ Just 1)
            , assign $ Just (Servant.getResponse tr.trSessAndHeader).user.id.toText
            ]
    before <- monitors
    writes guest `shouldReturn` replicate 11 403
    monitors `shouldReturn` before
    -- The demo stays editable where no monitor or recipient is involved.
    traverse (httpStatus guest) [clear p1, delete p1, bulkDelete [p2], severity] `shouldReturn` replicate 4 200
    writes tr `shouldReturn` replicate 11 200
    monitors `shouldReturn` before - 4

  it "demoGuest_newProject_isSentToSignIn" \tr -> do
    guest <- asDemoGuest tr
    let projects = dbOne @_ @Int tr [sql|SELECT count(*)::int FROM projects.projects|] ()
        refusedTo who = runAuthHandler who $ catchError @Servant.ServerError (Nothing <$ ProjectsPage.projectOnboardingH) (\_ e -> pure $ snd <$> find ((== "Location") . fst) e.errHeaders)
    before <- projects
    refusedTo guest `shouldReturn` Just "/to_login?redirect_to=/p/new"
    projects `shouldReturn` before
    refusedTo tr `shouldReturn` Nothing
    projects `shouldReturn` before + 1

  -- demoGuest_bindsDiscordGuild: the guest's session id is public, so a scripted callback carrying it and a
  -- state cookie of its own rebound the demo to the visitor's guild. demoGuest_renamesDemoProject: the
  -- onboarding forms wrote the demo's title (and the shared guest's name) on edit rights alone.
  it "demoGuest_cannotRebindOrRetitleTheDemo" \tr -> do
    guest <- asDemoGuest tr
    httpStatus guest (Discord.startInstallGetH testPid False) `shouldReturn` 403
    setupDiscordData tr testPid "operator-guild"
    let st = testPid.toText <> "__n1"
        granted _ url = pure $ AE.encode (AE.object ["guild" AE..= AE.object ["id" AE..= ("attacker-guild" :: Text)]]) <$ guard ("oauth2/token" `T.isInfixOf` toText url)
    void $ runAsBaseRecordingHTTP tr $ withHTTPResponses granted $ Discord.linkDiscordGetH (Just st) (Just "code") (Just "attacker-guild") (Just $ encodeUtf8 $ "monoscope_session=" <> UUID.toText Auth.demoGuestSessionId.getPersistentSessionId <> "; monoscope_discord_state=" <> st)
    dbOne tr [sql|SELECT guild_id FROM apis.discord WHERE project_id = ?|] (Only testPid) `shouldReturn` ("operator-guild" :: Text)
    let title = dbOne @_ @Text tr [sql|SELECT title FROM projects.projects WHERE id = ?|] (Only testPid)
    before <- title
    traverse
      (httpStatus guest)
      [ void $ Onboarding.onboardingQuickStartPostH testPid Onboarding.QuickStartForm{projectName = "Defaced", location = "eu", next = "url"}
      , void $ Onboarding.onboardingInfoPostH testPid Onboarding.OnboardingInfoForm{firstName = "x", lastName = "y", companyName = "Defaced", companySize = "1", whereDidYouHearAboutUs = "z"}
      ]
      `shouldReturn` [403, 403]
    title `shouldReturn` before

  -- membershipOnlyWrites_needTheEditorRole: these writes resolved the project but never the role, so
  -- every anonymous visitor (one shared guest) rewrote the others' query library, saved views, stars and
  -- palette recents, a viewer wrote too, and the guest's public cookie wrote to projects it only views.
  it "membershipOnlyWrites_needTheEditorRole" \tr -> do
    other <- createTestProject tr "Viewer project"
    guestId <- (.user.id) . Servant.getResponse . (.trSessAndHeader) <$> asDemoGuest tr
    dbExec tr [sql|INSERT INTO projects.project_members (project_id, user_id, permission) VALUES (?, ?, 'admin')|] (other, guestId)
    guest <- asDemoGuest tr
    let newDash pid = dbOne tr [sql|INSERT INTO projects.dashboards (project_id, created_by, title) VALUES (?, '00000000-0000-0000-0000-000000000001', 'Shared') RETURNING id|] (Only pid)
        seedQuery pid = dbOne @_ @Text tr [sql|INSERT INTO projects.query_library (project_id, user_id, query_type, query_text, query_ast) VALUES (?, ?, 'saved', gen_random_uuid()::text, '[]') RETURNING id::text|] (pid, guestId)
        shared pid = dbQuery @_ @(Int, Int, Int, Int, Int, Int) tr [sql|SELECT (SELECT count(*)::int FROM projects.query_library WHERE project_id = ?), (SELECT count(*)::int FROM apis.command_palette_recents WHERE project_id = ?), (SELECT count(*)::int FROM apis.share_events WHERE project_id = ?), (SELECT coalesce(sum(cardinality(saved_views)), 0)::int FROM projects.dashboards WHERE project_id = ?), (SELECT count(starred_since)::int FROM projects.dashboards WHERE project_id = ?), (SELECT coalesce(cardinality(onboarding_steps_completed), 0)::int FROM projects.projects WHERE id = ?)|] (pid, pid, pid, pid, pid, pid)
        writes who pid did qid =
          traverse
            (httpStatus who)
            [ void $ QueryLibrary.saveQueryH pid (QueryLibrary.SaveQueryForm (Just "status_code == 500") Nothing (Just "Errors"))
            , void $ QueryLibrary.deleteQueryH pid qid
            , void $ CommandPalette.commandPaletteRecentPostH pid (CommandPalette.RecentForm "Logs" ("/p/" <> pid.toText <> "/log_explorer") "page")
            , void $ Dashboards.dashboardViewPostH pid did (Dashboards.DashboardViewForm "Mine" [])
            , void $ Dashboards.dashboardViewDeleteH pid did "Mine" []
            , void $ Dashboards.dashboardStarPostH pid did
            , void $ Share.shareLinkPostH pid UUID.nil frozenTime Nothing
            , void $ ApiCatalog.apiCatalogBulkActionH pid ApiCatalog.BAArchive Nothing ApiCatalog.HostBulk{itemId = ["api.example.com"]}
            , void $ Onboarding.dismissChecklistH pid
            , void $ Onboarding.onboardingStepSkipped pid (Just Onboarding.Info)
            ]
    for_ [testPid, other] \pid -> do
      (did, qid) <- (,) <$> newDash pid <*> seedQuery pid
      before <- shared pid
      writes guest pid did qid `shouldReturn` replicate 10 403
      shared pid `shouldReturn` before
      -- savedViewsRead_isNotAWrite: the views menu re-renders on every picker change, and its read
      -- shared the writes' editor check, so each change 403'd for the guest and left the menu stale.
      httpStatus guest (void $ Dashboards.dashboardViewsGetH pid did []) `shouldReturn` 200
    -- guestInvite_opensNonDemoProject: the guest's session id is public, so an invite elsewhere made
    -- that project anyone's; outside the demo its membership is ignored and the project never resolves.
    -- The test fixtures seed the guest as sudo, which resolves any project; production's guest is not.
    dbExec tr [sql|UPDATE users.users SET is_sudo = false WHERE id = ?|] (Only guestId)
    plainGuest <- asDemoGuest tr
    httpStatus plainGuest (void $ Projects.sessionAndProject other) `shouldReturn` 302
    did <- newDash other
    qid <- seedQuery other
    setRole tr other ProjectMembers.PView
    writes tr other did qid `shouldReturn` replicate 10 403
    httpStatus tr (void $ Dashboards.dashboardViewsGetH other did []) `shouldReturn` 200
    setRole tr other ProjectMembers.PEdit
    -- 404: the share guard passed and the event lookup ran.
    writes tr other did qid `shouldReturn` [200, 200, 200, 200, 200, 200, 404, 200, 200, 200]

  -- commandPaletteRecents_storedXss: the recent's URL was stored verbatim and rendered as an href, so a
  -- javascript: recent written by the shared demo guest ran in every visitor's session on click.
  it "commandPaletteRecents_keepOnlySameSitePaths" \tr -> do
    let recents = dbOne @_ @Int tr [sql|SELECT count(*)::int FROM apis.command_palette_recents WHERE project_id = ?|] (Only testPid)
        record url = httpStatus tr $ CommandPalette.commandPaletteRecentPostH testPid (CommandPalette.RecentForm "x" url "page")
    traverse record ["javascript:alert(document.cookie)", "data:text/html,<script>alert(1)</script>", "https://evil.example/p", "//evil.example/p", "/\\evil.example"] `shouldReturn` replicate 5 400
    recents `shouldReturn` 0
    record "/p/x/log_explorer" `shouldReturn` 200
    dbExec tr [sql|INSERT INTO apis.command_palette_recents (project_id, user_id, item_type, label, url) VALUES (?, ?, 'page', 'Planted', 'javascript:alert(1)')|] (testPid, (Servant.getResponse tr.trSessAndHeader).user.id)
    palette <- renderT . snd <$> testServant tr (CommandPalette.commandPaletteItemsH testPid)
    (T.isInfixOf "javascript:" palette, T.isInfixOf "/p/x/log_explorer" palette) `shouldBe` (False, True)

  -- Every anonymous visitor is the one guest, so its query history would be everyone's. Recording
  -- moved from the rows GET to the log list's POST, and the skip had to move with it.
  it "demoGuest_historyPost_recordsNothing_viewerRecordsOwn" \tr -> do
    guest <- asDemoGuest tr
    other <- createTestProject tr "Viewer history"
    setRole tr other ProjectMembers.PView
    let post who pid = httpStatus who $ Log.logExplorerHistoryPostH pid (QueryLibrary.SaveQueryForm (Just "status_code == 500") Nothing Nothing)
        recorded pid = dbQuery @_ @(Int, Bool) tr [sql|SELECT (SELECT count(*)::int FROM projects.query_library WHERE project_id = p.id AND query_type = 'history'), 'explored_logs' = ANY(p.onboarding_steps_completed) FROM projects.projects p WHERE p.id = ?|] (Only pid)
    before <- recorded testPid
    post guest testPid `shouldReturn` 200
    recorded testPid `shouldReturn` before
    post tr other `shouldReturn` 200
    recorded other `shouldReturn` [(1, True)]

  it "demoCleanup_removesMonitoringLeftOnTheDemo" \tr -> do
    other <- createTestProject tr "Not the demo"
    for_ [testPid, other] \pid -> do
      void $ httpStatus tr (Uptime.uptimeCheckPostH pid (Uptime.UptimeForm "Probe" "https://shop.example.com/health" (Just 60) (Just 200) [] Nothing Nothing Nothing Nothing []))
      void $ httpStatus tr (Uptime.cronMonitorPostH pid (Uptime.CronForm "nightly" "Nightly" 3600 300))
      void $ httpStatus tr (Uptime.statusPagePostH pid (Uptime.StatusPageForm "Acme Status" ("acme-" <> pid.toText) Nothing UptimeM.VPublic []))
      void $ httpStatus tr (Settings.prometheusPostH pid PrometheusForm{name = "scrape", url = "https://metrics.example.com/metrics", scrapeInterval = Nothing, authHeader = Nothing, extraLabels = Nothing})
    let rows pid = dbOne tr "SELECT (SELECT count(*) FROM apis.prometheus_scrape_configs WHERE project_id = ?) + (SELECT count(*) FROM apis.cron_monitors WHERE project_id = ?) + (SELECT count(*) FROM apis.status_pages WHERE project_id = ?)" (pid, pid, pid) :: IO Int
    kept <- rows other
    rows testPid `shouldReturn` kept
    runTestBg frozenTime tr $ Jobs.processBackgroundJob tr.trATCtx Jobs.CleanupDemoProject
    traverse rows [testPid, other] `shouldReturn` [0, kept]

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
    let explorerReads =
          [ httpStatus starved (Log.logPatternsH testPid Nothing (Just "1h") Nothing Nothing Nothing Nothing Nothing)
          , httpStatus starved (Log.logSessionsH testPid Nothing (Just "1h") Nothing Nothing Nothing Nothing Nothing)
          , httpStatus starved (Log.apiLogExpandH testPid (Just "pattern") (Just "x") Nothing Nothing (Just "1h") Nothing Nothing)
          ]
    traverse (timeout 1_000_000) explorerReads `shouldReturn` [Nothing, Nothing, Nothing]
    void $ events other
    (.error) <$> pgChart other `shouldReturn` Nothing

  -- demoReads_takeTheDemoSlot_atEveryEntry: the slot wrapped chosen call sites, so the datapoint
  -- counts, metric exemplars and the facets fallback ran caller-windowed aggregates on the shared
  -- TimeFusion pool without one, for the anonymous guest and signed-in visitors alike.
  it "demoReads_takeTheDemoSlot_atEveryEntry" \tr -> do
    none <- newQSem 0
    let starved = tr{trATCtx = tr.trATCtx{Config.demoReadSlots = none}}
        app = Server.mkServer tr.trLogger starved.trATCtx tr.trTracerProvider
        fetch hs path = timeout 1_000_000 $ H.statusCode . WT.simpleStatus <$> WT.runSession (WT.request (WT.setPath Wai.defaultRequest{Wai.requestHeaders = hs} path)) app
        demo = "/p/" <> UUID.toASCIIBytes testPid.unUUIDId
        epoch = "?from=1970-01-01T00:00:00Z"
    sequence
      [ fetch [] (demo <> "/metrics/datapoints/counts" <> epoch)
      , fetch [] (demo <> "/metrics/details/http.server.duration/exemplars" <> epoch)
      , fetch [("X-Project-Id", UUID.toASCIIBytes testPid.unUUIDId)] ("/api/v1/facets" <> epoch <> "&field=name")
      ]
      `shouldReturn` [Nothing, Nothing, Nothing]
    let member = [(hCookie, "monoscope_session=" <> UUID.toASCIIBytes (Servant.getResponse tr.trSessAndHeader).sessionId.getPersistentSessionId)]
    traverse (fetch member . (demo <>) . (<> epoch)) ["/metrics/datapoints/counts", "/metrics/details/http.server.duration/exemplars"] `shouldReturn` [Nothing, Nothing]
    -- demoReads_signedInVisitor_takeTheSlotOnEveryPage: the widget SQL pages and the API catalog read
    -- TimeFusion unslotted for anyone signed in, a member of the demo or not.
    other <- createTestProject tr "Not the demo either"
    for_ @[] [testPid, other] \pid -> do
      dbExec tr [sql|INSERT INTO apis.hosts (project_id, host, outgoing) VALUES (?, 'slot.test', false)|] (Only pid)
      dbExec tr [sql|INSERT INTO apis.endpoints (project_id, url_path, method, host, hash, outgoing) VALUES (?, '/slot', 'GET', 'slot.test', ?, false)|] (pid, "slot-" <> pid.toText)
    let cohort = "?since=1H&query=attributes.user.id%20in%20cohort(%22active-7d%22)"
        statsOf = "?stats=true&service_scope=slot-test"
        pages = ["/widget/sql-preview" <> cohort, "/widget/sql-text" <> cohort, "/api_catalog" <> statsOf, "/endpoints" <> statsOf <> "&host=slot.test"]
        within limit pid path = timeout limit $ H.statusCode . WT.simpleStatus <$> WT.runSession (WT.request (WT.setPath Wai.defaultRequest{Wai.requestHeaders = member} ("/p/" <> pid <> path))) app
    traverse (within 20_000_000 (UUID.toASCIIBytes other.unUUIDId)) pages `shouldReturn` map (const $ Just 200) pages
    traverse (within 3_000_000 (UUID.toASCIIBytes testPid.unUUIDId)) pages `shouldReturn` map (const Nothing) pages
    -- The router decodes the project id, so an encoded one is the demo too.
    within 3_000_000 ("%30" <> BS.drop 1 (UUID.toASCIIBytes testPid.unUUIDId)) ("/widget/sql-text" <> cohort) `shouldReturn` Nothing
    -- demoReads_cohortsAndDashboardParams_takeTheSlot: cohort() expansion ran on a TimeFusion handler of
    -- its own, and a dashboard's constant and variable SQL ran unslotted for signed-in visitors.
    fetch [] ("/chart_data?pid=" <> UUID.toASCIIBytes testPid.unUUIDId <> "&since=1H&query=attributes.user.id%20in%20cohort(%22active-7d%22)%20and%20attributes.user.id%20in%20cohort(%22zz-unknown%22)") `shouldReturn` Nothing
    let dash = def{DashboardsM.constants = Just [DashboardsM.Constant "c" (Just $ Hasql.SecuredSql Hasql.SqlTimefusion $ "SELECT name FROM otel_logs_and_spans WHERE project_id = '" <> testPid.toText <> "' LIMIT 1") Nothing Nothing Nothing], DashboardsM.widgets = [def{Widget.query = Just "{{const-c}}"}]}
    timeout 1_000_000 (runQueryEffect starved $ runConcurrent $ Dashboards.resolveDashboardParams Nothing testPid frozenTime (Just "24h", Nothing, Nothing) [] dash) >>= (`shouldSatisfy` isNothing)

  it "eventsQuery_kqlTake_staysWithinTheDemoRowCap" \tr -> do
    apiKey <- createTestAPIKey tr testPid "take-cap"
    service <- ("take-cap-" <>) . UUID.toText <$> UUIDV4.nextRandom
    void $ runTestBg frozenTime tr $ OtlpServer.processLogsRequest (Just apiKey) $ createOtelLogAtTime apiKey ["row " <> show i | i <- [1 .. 600 :: Int]] (addUTCTime (-60) frozenTime) & (LSF.resourceLogs . traverse . PLF.resource .~ mkResource apiKey [mkAttr "service.name" service])
    page <- toBaseServantResponse tr $ Log.queryEvents testPid (Just $ "resource.service.name == \"" <> service <> "\" | take 10000000") (Just "100000D") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    (V.length page.logsData, page.hasMore) `shouldBe` (500, True)

  it "kqlToQText_longAndChain_rendersInLinearTime" \_ -> do
    -- A left-nested chain of 200k terms copied its prefix per level: about 1e11 bytes.
    let roundTrip q = toQText <$> parse pExpr "" q
    roundTrip "a == 1 AND (b != \"x\" OR c > 2)" `shouldBe` Right "a == 1 AND (b != \"x\" OR c > 2)"
    timeout 5_000_000 (evaluateWHNF $ T.length $ toQText $ foldl' And (FreeText "a") (replicate 199_999 (FreeText "a"))) `shouldReturn` Just (200_000 * 3 + 199_999 * 5)
    -- summarizeArithmetic_longChain_rendersInLinearTime: summarize arithmetic kept the strict-Text pattern.
    let chain n = foldl' (\l r -> SArith l Add r) count (replicate (n - 1) count)
        count = SAgg (Count (Subject "*" "*" []) Nothing)
        lengths n = (T.length (display (chain n)), T.length (toQText (chain n)))
        linear f = f (lengths 1) + (f (lengths 2) - f (lengths 1)) * 199_999
    timeout 5_000_000 (evaluateNF (lengths 200_000)) `shouldReturn` Just (linear fst, linear snd)
    -- kqlScalarFunc_nested_rendersLinearly: isempty/isnotempty spliced their argument twice, doubling the SQL per level.
    let rendered d = either (const 0) (T.length . display) $ parse pExpr "" $ T.replicate d "isempty(" <> "x" <> T.replicate d ")"
    timeout 5_000_000 (evaluateNF $ rendered 20) `shouldReturn` Just (rendered 10 + 10 * (rendered 11 - rendered 10))

  it "eventsQuery_oversizedKql_isRefusedBeforeParse" \tr -> do
    refusal <- toBaseServantResponse tr $ catchError @Servant.ServerError (Log.queryEvents testPid (Just $ unwords $ replicate 50000 "a") (Just "1h") Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing $> Nothing) (\_ err -> pure $ Just err)
    (\e -> (e.errHTTPCode, "the limit is 4000" `T.isInfixOf` decodeUtf8 e.errBody)) <$> refusal `shouldBe` Just (400, True)
    -- /widget and /chart_data took KQL of any length.
    md <- runQueryEffect tr $ Charts.queryMetrics Nothing Nothing (Just testPid) (Just $ unwords $ replicate 50000 "a") Nothing (Just "1h") Nothing Nothing Nothing Nothing []
    (("the limit is" `T.isInfixOf`) <$> md.error) `shouldBe` Just True

  it "copySql_isTextToEveryReader" \tr -> do
    let copySql accept = WT.runSession (WT.request (WT.setPath Wai.defaultRequest{Wai.requestHeaders = [(H.hAccept, accept)]} ("/p/" <> UUID.toASCIIBytes testPid.unUUIDId <> "/widget/sql-text?query=name%20%3D%3D%20%22%3Cb%3E%22"))) $ Server.mkServer tr.trLogger tr.trATCtx tr.trTracerProvider
        typed r = (H.statusCode $ WT.simpleStatus r, lookup H.hContentType $ WT.simpleHeaders r, lookup "X-Content-Type-Options" $ WT.simpleHeaders r)
    typed <$> copySql "*/*" `shouldReturn` (200, Just "text/plain;charset=utf-8", Just "nosniff")
    (\(status, _, _) -> status) . typed <$> copySql "text/html" `shouldReturn` 406

  -- One limit, at the parser: /widget parsed and re-rendered a query before the chart limit read it.
  it "kql_overTheLimit_isRefusedBeforeParse" \_ -> do
    let grouped = "summarize count() by" <> T.replicate 65536 " " <> "kind"
    parseQueryToAST grouped `shouldSatisfy` overLimit
    Widget.chartQuery (seriesOf grouped) `shouldBe` (Just grouped, Charts.DTMetric)

  -- Every placeholder multiplied its value before the limit read the result.
  it "queryVariables_filledLength_isBounded" \tr -> do
    let long = T.replicate 1000 "a"
        filled = fillQueryTemplate KqlTemplate (Map.fromList [("var-a", long)]) $ T.replicate 1000 "{{var-a}}"
    T.length filled `shouldBe` 65537
    parseQueryToAST filled `shouldSatisfy` overLimit
    md <- runQueryEffect tr $ runConcurrent $ Dashboards.widgetMetrics testPid (Just "1h", Nothing, Nothing) [("var-a", Just long)] (seriesOf $ "name == \"" <> T.replicate 1000 "{{var-a}}" <> "\"")
    maybe (Right ()) Left md.error `shouldSatisfy` overLimit

  -- Each step doubled the expression every later pass walks.
  it "extendAliases_doublingChain_isRefused" \_ -> do
    let doubling base n = "summarize x0 = " <> base <> T.concat [" | extend x" <> show i <> " = x" <> show (i - 1) <> " + x" <> show (i - 1) | i <- [1 .. n :: Int]]
    parseQueryToAST (doubling "count()" 5) `shouldSatisfy` isRight
    for_ ["count()", "strcat(\"a\", \"b\")"] \base -> timeout 5_000_000 (evaluateWHNF $ isLeft $ parseQueryToAST $ doubling base 40) `shouldReturn` Just True
    -- Only a summarize takes other steps into itself; elsewhere a chain is refused or stays as small as it was written.
    let sized q = either (const True) ((< 100_000) . T.length . (.finalSqlQuery) . snd) $ parseQueryToComponents (defSqlQueryCfg testPid frozenTime Nothing Nothing) q
    for_ [T.replace "extend" "project" $ doubling "count()" 40, T.replace "summarize x0 = count()" "extend x0 = duration" $ doubling "count()" 40] \q -> timeout 10_000_000 (evaluateWHNF $ sized q) `shouldReturn` Just True

  -- The longest query the parser takes, nested as deep as it goes, still renders.
  it "kql_nestedUpToTheLimit_renders" \_ -> do
    let nested (open, inner) = let n = (65536 - 40) `div` (T.length open + 1) in "where " <> T.replicate n open <> inner <> T.replicate n ")"
        rendered = second (T.length . toQText) . parseQueryToAST . nested
    for_ ([("isempty(", "name"), ("(", "name == \"a\"")] :: [(Text, Text)]) \shape -> timeout 60_000_000 (evaluateNF $ rendered shape) >>= (`shouldSatisfy` maybe False (either (const False) (> 60_000)))

  -- Every repeat searched the suffixes from the start.
  it "repeatedAggregates_areNamedInLinearTime" \_ -> do
    let names n = definedNames <$> parseQueryToAST ("summarize count_3 = count(), " <> T.intercalate "," (replicate n "count()"))
    names 4 `shouldBe` Right ["count_3", "count_", "count_1", "count_2", "count_4"]
    timeout 5_000_000 (evaluateNF $ either (const Nothing) (viaNonEmpty last) $ names 8_000) `shouldReturn` Just (Just "count_8000")
  where
    overLimit = either ("the limit is 65536" `T.isInfixOf`) (const False)
    seriesOf q = def{Widget.wType = Widget.WTTimeseries, Widget.query = Just q}
