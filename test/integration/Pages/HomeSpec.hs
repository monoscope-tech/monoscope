module Pages.HomeSpec (spec) where

import BackgroundJobs qualified as Jobs
import Data.Aeson qualified as AE
import Data.Effectful.Hasql qualified as EHasql
import Data.Effectful.Wreq (runHTTPRecordWith)
import Data.Text qualified as T
import Data.Time (addUTCTime, getCurrentTime)
import Data.UUID qualified as UUID
import Effectful.Error.Static (catchError)
import Hasql.Transaction.Sessions qualified as TxS
import Models.Apis.Integrations qualified as Integrations
import Models.Apis.Issues qualified as Issues
import Models.Apis.Monitors qualified as Monitors
import Models.Projects.Activation qualified as Activation
import Models.Projects.GitSync qualified as GitSync
import Models.Projects.OnboardingInstrument qualified as OI
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as Projects
import Pages.BodyWrapper (PageCtx (..))
import Pages.Components (agoText)
import Pages.Dashboards qualified as Dashboards
import Pages.Home qualified as Home
import Pages.Settings qualified as Settings
import Pkg.Components.Widget qualified as Widget
import Pkg.Git qualified as Git
import Pkg.TestUtils
import Servant (ServerError (..))
import System.Config (AuthContext (..), EnvConfig (..))
import Web.Links (CookieProtectedRoutes (..), ProjectsRoutes' (..), urls)
import Web.Routes qualified as Routes


spec :: Spec
spec = around withTestResources $ describe "Home screen" do
  it "home_unfinishedGitHubInstallationResumesAtTheAccountPickerUntilConnected" \tr -> do
    pid <- createTestProject tr "Team"
    let home = renderT <$> call tr (Home.homeGetH pid)
        prompt = "Choose repositories for PR reviews"
    home >>= (`shouldContainAll` ["Connect your application"])
    Just account <- runQueryEffect tr $ GitSync.upsertGitHubCredential (encodeUtf8 tr.trATCtx.config.apiKeyEncryptionSecretKey) pid Git.GitHub Nothing "team" (Just 987654) Nothing
    setRole tr pid ProjectMembers.PView
    home >>= (`shouldNotSatisfy` T.isInfixOf prompt)
    setRole tr pid ProjectMembers.PEdit
    home >>= (`shouldContainAll` [prompt, urls.repositoryConnectGet pid (Just account.id)])
    Just repo <- runQueryEffect tr $ GitSync.connectRepository pid account.id (Git.GitRepo "team/checkout" "checkout" True "main")
    home >>= (`shouldNotSatisfy` T.isInfixOf prompt)
    home >>= (`shouldContainAll` ["Start sending data"])
    Right _ <- runQueryEffect tr $ OI.createRun pid (Just repo.id) "team/checkout" "main" "auto" ""
    home >>= (`shouldContainAll` ["team/checkout linked", "View setup progress"])
    runQueryEffect tr $ Activation.recordActivationMilestone pid Activation.IngestVerified
    home >>= (`shouldContainAll` ["View setup progress"])
    now <- getCurrentTime
    let traffic offset = runQueryEffect tr $ Activation.recordTraffic pid (addUTCTime offset now)
    traffic 0
    home >>= (`shouldContainAll` ["Explore live requests"])
    home >>= (`shouldNotSatisfy` T.isInfixOf "View setup progress")
    traffic (2 * 86400)
    runQueryEffect tr (Activation.reachedMilestone pid Activation.ReturnedNextDay) `shouldReturn` False
    traffic 86400
    dbOne @_ @Bool tr "SELECT activated_in_seven_days AND setup_pr_requested_at IS NOT NULL AND returned_next_day_at IS NOT NULL FROM projects.activation_funnel WHERE project_id = ?" (Only pid)
      `shouldReturn` True
    dbExec tr "DELETE FROM projects.git_credentials WHERE id = ?" (Only account.id)
    home >>= (`shouldContainAll` ["Your app is sending data", "Connect GitHub"])

  it "home_warningUsesTheLatestTriggerAcrossSeverityLevels" \tr -> do
    let mid = Monitors.QueryMonitorId $ UUID.fromWords 0 0 0 906
        recent = addUTCTime (-60) frozenTime
    void $ runTestBg frozenTime tr $ Monitors.queryMonitorUpsert def{Monitors.id = mid, Monitors.projectId = testPid, Monitors.logQuery = "summarize count()", Monitors.alertThreshold = 100, Monitors.checkIntervalMins = 1, Monitors.timeWindowMins = 60, Monitors.alertConfig = def{Monitors.title = "Checkout warning"}}
    dbExec tr "UPDATE monitors.query_monitors SET current_status = 'warning', current_value = 90, alert_last_triggered = ?, warning_last_triggered = ? WHERE id = ?" (addUTCTime (-1860) frozenTime, recent, mid)
    page <- renderT <$> call tr (Home.homeGetH testPid)
    page `shouldContainAll` ["Checkout warning", "since " <> agoText frozenTime recent]

  it "home_showsTodaysIssuesImprovementsAndRoutineFlagsOnce" \tr -> do
    pid <- createTestProject tr "Acme Shop"
    dbExec tr [sql|INSERT INTO apis.issues (project_id, issue_type, title, target_hash, endpoint_hash, created_at) VALUES (?, 'runtime_exception', 'Checkout fails on a null cart', 'home-new', 'home-new', ?)|] (pid, frozenTime)
    resolvedId <- dbOne @_ @Issues.IssueId tr [sql|INSERT INTO apis.issues (project_id, issue_type, title, target_hash, endpoint_hash, created_at, archived_at) VALUES (?, 'runtime_exception', 'Payment gateway timeout', 'home-old', 'home-old', ?::timestamptz - interval '3 days', ?) RETURNING id|] (pid, frozenTime, frozenTime)
    dbExec tr [sql|INSERT INTO apis.issue_activity_log (issue_id, event, created_at) VALUES (?, 'resolved', ?)|] (resolvedId, frozenTime)
    -- A daily routine flagging the same thing twice refreshes one item instead of stacking two.
    let flag kind title = runQueryEffect tr $ EHasql.transaction TxS.ReadCommitted TxS.Write $ Issues.upsertHighlightTx pid Nothing Issues.NewHighlight{kind, title, detail = "412 to 1,980 in an hour.", link = Just $ "/p/" <> pid.toText <> "/issues", source = "Error regression radar"}
    replicateM_ 2 $ flag Issues.HKInsight "Checkout 5xx up 4.8x since deploy v3.2.1"
    flag Issues.HKImprovement "p95 latency on /cart down 38%"
    dbOne @_ @Int tr [sql|SELECT count(*)::int FROM apis.home_highlights WHERE project_id = ?|] (Only pid) `shouldReturn` 2

    -- Starring the overview dashboard must not render its golden signals twice: duplicate DOM ids left the second copy loading forever.
    dbExec tr [sql|INSERT INTO projects.dashboards (id, project_id, created_at, updated_at, created_by, base_template, title, starred_since) VALUES (gen_random_uuid(), ?, now(), now(), '00000000-0000-0000-0000-000000000001', '_overview.yaml', 'Overview', now())|] (Only pid)

    page <- renderT <$> call tr (Home.homeGetH pid)
    map (\w -> T.count ("id=\"" <> w <> "_widgetEl\"") page) ["traffic", "p95-latency", "error-rate", "apdex-score", "home-stack-logs"] `shouldBe` [1, 1, 1, 1, 1]
    page `shouldContainAll` ["Today&#39;s issues", "Checkout fails on a null cart", "Today&#39;s improvements", "Payment gateway timeout", "Resolved", "p95 latency on /cart down 38%", "Flagged by AI", "Checkout 5xx up 4.8x since deploy v3.2.1", "Error regression radar", "Talk to Monoscope engineers in Slack", "home-ask-form", "Connect your coding agent", "/api/v1/mcp", "No custom monitors yet.", "Your stack", "Just you so far", "monoscope config set project " <> pid.toText]

    [hid] <- dbQuery tr [sql|SELECT id FROM apis.home_highlights WHERE project_id = ? AND kind = 'insight'|] (Only pid)
    -- A viewer could clear what the agent flagged for the whole team.
    setRole tr pid ProjectMembers.PView
    httpStatus tr (void $ Home.highlightDismissPostH pid (fromOnly hid)) `shouldReturn` 403
    setRole tr pid ProjectMembers.PAdmin
    void $ call tr $ Home.highlightDismissPostH pid (fromOnly hid)
    dismissed <- renderT <$> call tr (Home.homeGetH pid)
    T.isInfixOf "Checkout 5xx up 4.8x" dismissed `shouldBe` False

  it "home_unfinishedOnboarding_redirectsToOnboarding" \tr -> do
    -- The projects list links to Home, which skipped the onboarding redirect the old dashboard entrypoint had.
    pid <- createTestProject tr "Acme Shop"
    dbExec tr [sql|UPDATE projects.projects SET payment_plan = 'ONBOARDING' WHERE id = ?|] (Only pid)
    runAuthHandler tr (catchError @ServerError ([] <$ Home.homeGetH pid) (\_ e -> pure e.errHeaders))
      `shouldReturn` [("Location", encodeUtf8 @Text $ urls.projects.onboading pid Nothing)]

  it "home_rawSqlWidgets_loadForAViewer" \tr -> do
    -- Home skipped the dashboard's SQL signing, so /widget 403'd a viewer's "Near memory limit" and it stayed a skeleton.
    pid <- createTestProject tr "Acme Shop"
    dbExec tr [sql|UPDATE projects.project_members SET permission = 'view' WHERE project_id = ?|] (Only pid)
    -- The glance is Golden Signals only; "Near memory limit" reaches Home through a starred overview.
    dbExec tr [sql|INSERT INTO projects.dashboards (id, project_id, created_at, updated_at, created_by, base_template, title, starred_since) VALUES (gen_random_uuid(), ?, now(), now(), '00000000-0000-0000-0000-000000000001', '_overview.yaml', 'Overview', now())|] (Only pid)
    Home.HomePage (PageCtx _ d) <- call tr (Home.homeGetH pid)
    let flat w = w : foldMap (concatMap flat) w.children
        sqlWidgets = concatMap (filter (isJust . (.sql)) . flat) (d.glance <> foldMap snd d.starred)
    map (.title) sqlWidgets `shouldSatisfy` elem (Just "Near memory limit")
    for_ sqlWidgets \w -> void $ call tr $ Routes.widgetGetH pid (Just $ decodeUtf8 $ AE.encode w) Nothing Nothing Nothing Nothing []

  it "auditTrail_recordsWhoChangedWhatAndJumpBackInRemembersWhatTheyOpened" \tr -> do
    pid <- createTestProject tr "Acme Shop"
    void $ call tr $ Dashboards.dashboardsPostH pid Dashboards.DashboardForm{file = "", teams = [], title = "Checkout health", fileDir = Nothing, copyWidgetId = Nothing, sourceDashboardId = Nothing, widgetJson = Nothing}
    did <- UUIDId <$> dbOne @_ @UUID.UUID tr [sql|SELECT id FROM projects.dashboards WHERE project_id = ? AND title = 'Checkout health'|] (Only pid)
    -- The change is in the audit trail with its actor and target; the visit is in this person's recents.
    entries <- runQueryEffect tr $ Projects.projectActivity pid [] Nothing Nothing Nothing 10
    [(e.event, e.targetTitle, e.targetId, e.actorKind) | e <- entries, e.source == Projects.ASAudit] `shouldBe` [("dashboard_created", Just "Checkout health", Just did.toText, Projects.AKUser)]
    void $ testServant tr $ Dashboards.dashboardGetH pid did Nothing Nothing Nothing Nothing Nothing []
    owner <- UUIDId <$> dbOne @_ @UUID.UUID tr [sql|SELECT '00000000-0000-0000-0000-000000000001'::uuid|] ()
    (map (.title) <$> runQueryEffect tr (Projects.recentViews owner pid)) `shouldReturn` ["Checkout health"]
    home <- renderT <$> call tr (Home.homeGetH pid)
    home `shouldContainAll` ["Jump back in", "Checkout health", "Dashboard · "]
    audit <- renderT <$> call tr (Settings.auditLogGetH pid Nothing Nothing Nothing)
    audit `shouldContainAll` ["Audit log", "Dashboard created", "Dashboard: Checkout health", "Export CSV"]
    csv <- call tr (Settings.auditLogCsvGetH pid (Just Projects.ASAudit) Nothing)
    csv `shouldContainAll` ["\"dashboard_created\"", "\"Checkout health\""]

  it "slackConnect_createsOneChannelAndInvitesEachMemberOnce" \tr -> do
    pid <- createTestProject tr "Acme Shop"
    owner <- dbOne @_ @Text tr [sql|SELECT lower(email) FROM users.users WHERE id = '00000000-0000-0000-0000-000000000001'|] ()
    ref0 <- newIORef []
    let sync create = do
          ref <- newIORef []
          void $ runTestBackgroundWithHTTP (runHTTPRecordWith (slackReply pid) ref) tr.trTracerProvider tr.trTestClock tr.trLogger tr.trATCtx $ Jobs.processBackgroundJob tr.trATCtx (Jobs.SlackConnectSync pid create)
          reverse <$> readIORef ref
        methods = map (T.drop (T.length "https://slack.com/api/") . fst)
        swept = do
          dbExec tr [sql|DELETE FROM background_jobs WHERE payload->>'tag' = 'SlackConnectSync'|] ()
          void $ runTestBackgroundWithHTTP (runHTTPRecordWith (slackReply pid) ref0) tr.trTracerProvider tr.trTestClock tr.trLogger tr.trATCtx $ Jobs.processBackgroundJob tr.trATCtx Jobs.SlackConnectSweep
          dbOne @_ @Int tr [sql|SELECT count(*)::int FROM background_jobs WHERE payload->>'tag' = 'SlackConnectSync' AND payload->'contents'->>0 = ?|] (Only pid)
    -- A member added before the project is activated waits for the channel; nothing is created.
    sync False `shouldReturn` []
    -- slackConnect_missingScope_namesTheScope: a bot token without groups:write says so, not just "missing_scope".
    scopeless <-
      runTestBackgroundWithHTTP (runHTTPRecordWith (const "{\"ok\":false,\"error\":\"missing_scope\",\"needed\":\"groups:write\"}") ref0) tr.trTracerProvider tr.trTestClock tr.trLogger tr.trATCtx
        $ Integrations.syncSlackConnect "xoxb-test" [] pid Nothing "Acme Shop" True [owner] Nothing
    leftToMaybe (snd scopeless) `shouldBe` Just Integrations.SlackRejected{method = "conversations.create", code = "missing_scope", neededScope = Just "groups:write"}
    -- The daily sweep picks up recently active projects still without a channel, and drops them once synced.
    dbExec tr [sql|INSERT INTO apis.daily_usage (project_id, total_requests, created_at) VALUES (?, 10, ?)|] (pid, frozenTime)
    swept `shouldReturn` 1
    created <- sync True
    methods created `shouldBe` ["conversations.create", "chat.postMessage", "conversations.info", "conversations.rename", "conversations.inviteShared"]
    foldMap (decodeUtf8 . snd) (viaNonEmpty head created) `shouldContainAll` ["name=monoscope-acme-shop-" <> T.take 6 pid.toText]
    foldMap (decodeUtf8 . snd) (viaNonEmpty last created) `shouldContainAll` ["channel=C0HOME", "emails=" <> T.replace "@" "%40" owner, "external_limited=false"]
    -- slackConnect_unconsentedMemberEmails: any typed address became a member, so Monoscope's
    -- workspace sent Slack Connect invites to strangers. Only members who have signed in are invited.
    dbExec tr [sql|INSERT INTO users.users (id, first_name, last_name, email) VALUES ('00000000-0000-0000-0000-00000000a11c', 'Ada', 'L', 'ada@acme.test'), ('00000000-0000-0000-0000-00000000a11d', '', '', 'stranger@elsewhere.test')|] ()
    dbExec tr [sql|INSERT INTO projects.project_members (project_id, user_id, permission) VALUES (?, '00000000-0000-0000-0000-00000000a11c', 'edit'), (?, '00000000-0000-0000-0000-00000000a11d', 'view')|] (pid, pid)
    (methods <$> sync False) `shouldReturn` []
    -- A later member gets one invite once signed in; members already invited are not re-sent.
    dbExec tr [sql|INSERT INTO users.persistent_sessions (user_id) VALUES ('00000000-0000-0000-0000-00000000a11c')|] ()
    later <- sync False
    methods later `shouldBe` ["conversations.inviteShared"]
    foldMap (decodeUtf8 . snd) (viaNonEmpty last later) `shouldContainAll` ["emails=ada%40acme.test"]
    swept `shouldReturn` 0
    Just c <- runQueryEffect tr $ Integrations.getSlackConnect pid
    (c.channelName, sort [(i.email, i.status) | i <- c.invites]) `shouldBe` ("monoscope-acme-shop", sort [("ada@acme.test", Integrations.Invited "I0INVITE"), (owner, Integrations.Invited "I0INVITE")])
    page <- renderT <$> call tr (Home.homeGetH pid)
    -- slackConnect_failedInviteRetriesAreCapped: an address Slack keeps rejecting stops being retried by syncs and the sweep.
    dbExec tr [sql|UPDATE projects.slack_connect_invites SET status = 'failed', invite_id = NULL, error = 'user_not_found', attempts = 5 WHERE email = 'ada@acme.test'|] ()
    (methods <$> sync False) `shouldReturn` []
    swept `shouldReturn` 0
    page `shouldContainAll` ["#monoscope-acme-shop", "Shared with the Monoscope team", "slack.com/app_redirect?channel=C0HOME&amp;team=T0MONO"]
    setRole tr pid ProjectMembers.PView
    httpStatus tr (void $ Home.slackConnectPostH pid) `shouldReturn` 403

  it "slackConnect_nameTaken_reusesTheProjectsOwnChannelInsteadOfASecond" \tr -> do
    -- A concurrent sync, or one whose save was lost, already created this project's channel.
    pid <- createTestProject tr "Lost Save"
    let own = "monoscope-lost-save-" <> T.take 6 pid.toText
        reply url
          | "conversations.create" `T.isSuffixOf` url = "{\"ok\":false,\"error\":\"name_taken\"}"
          | "users.conversations" `T.isSuffixOf` url = "{\"ok\":true,\"channels\":[{\"id\":\"C0OTHER\",\"name\":\"monoscope-lost-save\"},{\"id\":\"C0OWN\",\"name\":\"" <> own <> "\"}],\"response_metadata\":{\"next_cursor\":\"\"}}"
          | otherwise = slackReply pid url
    ref <- newIORef []
    (_, result) <- runTestBackgroundWithHTTP (runHTTPRecordWith reply ref) tr.trTracerProvider tr.trTestClock tr.trLogger tr.trATCtx $ Integrations.syncSlackConnect "xoxb-test" ["U0STAFF"] pid Nothing "Lost Save" True ["ada@acme.test"] Nothing
    map (T.drop (T.length "https://slack.com/api/") . fst) . reverse <$> readIORef ref `shouldReturn` ["conversations.create", "users.conversations", "conversations.info", "conversations.rename", "conversations.inviteShared"]
    (fmap (.channelId) <$> rightToMaybe result) `shouldBe` Just (Just "C0OWN")
    -- Another customer's saved channel under that same name is never adopted.
    dbExec tr [sql|DELETE FROM projects.slack_connect_channels WHERE project_id = ?|] (Only pid)
    other <- createTestProject tr "Name Holder"
    dbExec tr [sql|INSERT INTO projects.slack_connect_channels (project_id, channel_id, channel_name) VALUES (?, 'C0OWN', ?)|] (other, own)
    (_, refusal) <- runTestBackgroundWithHTTP (runHTTPRecordWith reply ref) tr.trTracerProvider tr.trTestClock tr.trLogger tr.trATCtx $ Integrations.syncSlackConnect "xoxb-test" [] pid Nothing "Lost Save" True ["ada@acme.test"] Nothing
    leftToMaybe refusal `shouldBe` Just Integrations.SlackRejected{method = "conversations.create", code = "name_taken", neededScope = Nothing}

  it "slackConnect_projectIdInChannelName_isRenamedAwayForNewAndExistingChannels" \tr -> do
    let legacy = do
          pid <- createTestProject tr "Twin Shop"
          dbExec tr [sql|INSERT INTO projects.slack_connect_channels (project_id, channel_id, channel_name) VALUES (?, ?, ?)|] (pid, "C" <> pid.toText, "monoscope-twin-shop-" <> T.take 6 pid.toText)
          pure pid
        sync = syncAs Nothing
        syncAs company reply pid = do
          ref <- newIORef []
          void $ runTestBackgroundWithHTTP (runHTTPRecordWith (reply pid) ref) tr.trTracerProvider tr.trTestClock tr.trLogger tr.trATCtx $ Integrations.syncSlackConnect "xoxb-test" [] pid company "Twin Shop" False ["ada@acme.test"] Nothing
          calls <- map (bimap (T.drop (T.length "https://slack.com/api/")) (decodeUtf8 @Text)) . reverse <$> readIORef ref
          name <- maybe "" (.channelName) <$> runQueryEffect tr (Integrations.getSlackConnect pid)
          pure (name, calls)
        backlog = runQueryEffect tr $ Integrations.slackConnectBacklog frozenTime
        replyTo method reply pid url = if method `T.isSuffixOf` url then reply else slackReply pid url
    [oldest, twin, blocked, byHand] <- replicateM 4 legacy
    -- The sweep visits them without any recent usage.
    backlog >>= (`shouldSatisfy` \pids -> all (`elem` pids) [oldest, twin, blocked, byHand])
    (name1, calls1) <- sync slackReply oldest
    name1 `shouldBe` "monoscope-twin-shop"
    map fst calls1 `shouldBe` ["conversations.info", "conversations.rename", "conversations.inviteShared"]
    [T.splitOn "&" body | ("conversations.rename", body) <- calls1] `shouldBe` [["channel=C" <> oldest.toText, "name=monoscope-twin-shop"]]
    -- Another project with the same title gets the next number, in its own channel.
    (name2, calls2) <- sync slackReply twin
    name2 `shouldBe` "monoscope-twin-shop-2"
    [T.splitOn "&" body | ("conversations.rename", body) <- calls2] `shouldBe` [["channel=C" <> twin.toText, "name=monoscope-twin-shop-2"]]
    -- Names Slack refuses (channels we don't track) are skipped; running out keeps the old name and still invites.
    (name3, calls3) <- sync (replyTo "conversations.rename" "{\"ok\":false,\"error\":\"name_taken\"}") blocked
    name3 `shouldBe` "monoscope-twin-shop-" <> T.take 6 blocked.toText
    [T.takeWhileEnd (/= '=') body | ("conversations.rename", body) <- calls3] `shouldBe` ["monoscope-twin-shop-" <> show n | n <- [3 :: Int .. 7]]
    (fst <$> viaNonEmpty last calls3) `shouldBe` Just "conversations.inviteShared"
    -- A channel someone already renamed in Slack keeps that name.
    (name4, calls4) <- sync (replyTo "conversations.info" "{\"ok\":true,\"channel\":{\"id\":\"C0HAND\",\"name\":\"twin-vip\"}}") byHand
    (name4, map fst calls4) `shouldBe` ("twin-vip", ["conversations.info", "conversations.inviteShared"])
    -- A work email names the channel after the company; its later projects add their title, then a number.
    replicateM 3 (legacy >>= fmap fst . syncAs (Just "termii.com") slackReply) `shouldReturn` ["monoscope-termii", "monoscope-termii-twin-shop", "monoscope-termii-2"]
    -- A new project there joins that one channel, and only addresses on its domain are invited.
    newest <- createTestProject tr "Campaigns"
    ref <- newIORef []
    (_, joined) <- runTestBackgroundWithHTTP (runHTTPRecordWith (slackReply newest) ref) tr.trTracerProvider tr.trTestClock tr.trLogger tr.trATCtx $ Integrations.syncSlackConnect "xoxb-test" [] newest (Just "termii.com") "Campaigns" True ["jane@termii.com", "intruder@acme.test"] (Just "intruder@acme.test")
    leftToMaybe joined `shouldBe` Just (Integrations.OutsideCompany "termii.com")
    concatMap (filter ("emails=" `T.isPrefixOf`) . T.splitOn "&" . decodeUtf8 . snd) <$> readIORef ref `shouldReturn` ["emails=jane%40termii.com"]
    (fmap (.channelName) <$> runQueryEffect tr (Integrations.getSlackConnect newest)) `shouldReturn` Just "monoscope-termii"
    -- slackConnect_noGroupsRead_stillRenames: production's token lacked groups:read, which refused every rename.
    (name5, calls5) <- legacy >>= syncAs (Just "noread.test") (replyTo "conversations.info" "{\"ok\":false,\"error\":\"missing_scope\",\"needed\":\"groups:read\"}")
    (name5, map fst calls5) `shouldBe` ("monoscope-noread", ["conversations.info", "conversations.rename"])
    -- An existing channel that already let in an outsider never becomes the company's shared one.
    mixed <- legacy
    dbExec tr [sql|INSERT INTO projects.slack_connect_invites (project_id, email, status, invite_id) VALUES (?, 'contractor@gmail.com', 'invited', 'I0OLD')|] (Only mixed)
    fst <$> syncAs (Just "kuda.test") slackReply mixed `shouldReturn` "monoscope-kuda"
    ((.companyDomain) =<<) <$> runQueryEffect tr (Integrations.getSlackConnect mixed) `shouldReturn` Nothing
    -- The founder's work email decides; Monoscope staff on the project do not.
    founded <- createTestProject tr "Ledger"
    dbExec tr [sql|INSERT INTO users.users (id, first_name, last_name, email) VALUES ('00000000-0000-0000-0000-00000000b11c', '', '', 'staff@monoscope.tech'), ('00000000-0000-0000-0000-00000000b11d', '', '', 'ngozi@verity.dev')|] ()
    dbExec tr [sql|INSERT INTO users.persistent_sessions (user_id) VALUES ('00000000-0000-0000-0000-00000000b11c'), ('00000000-0000-0000-0000-00000000b11d')|] ()
    dbExec tr [sql|DELETE FROM projects.project_members WHERE project_id = ?|] (Only founded)
    dbExec tr [sql|INSERT INTO projects.project_members (project_id, user_id, permission, created_at) VALUES (?, '00000000-0000-0000-0000-00000000b11c', 'admin', now() - interval '1 day'), (?, '00000000-0000-0000-0000-00000000b11d', 'admin', now())|] (founded, founded)
    void $ runTestBackgroundWithHTTP (runHTTPRecordWith (slackReply founded) ref) tr.trTracerProvider tr.trTestClock tr.trLogger tr.trATCtx $ Jobs.processBackgroundJob tr.trATCtx (Jobs.SlackConnectSync founded True)
    (fmap (.channelName) <$> runQueryEffect tr (Integrations.getSlackConnect founded)) `shouldReturn` Just "monoscope-verity"
    -- Oldest project first, so a company's original channel becomes its shared one.
    [older, newer] <- replicateM 2 legacy
    dbExec tr [sql|UPDATE projects.projects SET created_at = now() - interval '1 year' WHERE id = ?|] (Only older)
    filter (`elem` [older, newer]) <$> backlog `shouldReturn` [older, newer]
    backlog >>= (`shouldSatisfy` \pids -> [p | p <- [oldest, twin, blocked, byHand], p `elem` pids] == [blocked])
  where
    slackReply pid url
      | any (`T.isSuffixOf` url) ["conversations.create", "conversations.info"] = "{\"ok\":true,\"channel\":{\"id\":\"C0HOME\",\"name\":\"monoscope-acme-shop-" <> T.take 6 pid.toText <> "\",\"context_team_id\":\"T0MONO\"}}"
      | "conversations.inviteShared" `T.isSuffixOf` url = "{\"ok\":true,\"invite_id\":\"I0INVITE\"}"
      | otherwise = "{\"ok\":true}"
