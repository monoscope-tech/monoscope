module Pages.UptimeSpec (spec) where

import BackgroundJobs qualified as Jobs
import Data.ByteString.Lazy qualified as LBS
import Data.Effectful.Notify (EmailData (..), Notification (..))
import Data.Text qualified as T
import Data.Time (addUTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Vector qualified as V
import Models.Apis.Monitors qualified as Monitors
import Models.Apis.PrometheusScrapeConfigs qualified as PromCfg
import Models.Apis.Uptime qualified as UptimeM
import Models.Projects.DashboardTemplates qualified as DashboardTemplates
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Network.HTTP.Client qualified as HC
import Network.HTTP.Types (status200, status302, statusCode)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Pages.Charts.Charts qualified as Charts
import Pages.Settings qualified as Settings
import Pages.Uptime qualified as Uptime
import Pkg.Components.Widget qualified as Widget
import Pkg.TestUtils
import System.Config qualified as Config
import Utils (internalAddress)


spec :: Spec
spec = around withTestResources $ describe "Uptime and status pages" do
  it "keeps expected-status defaults, bounds and saved edits in the uptime forms" \tr -> do
    pid <- createTestProject tr "Status fields"
    let form expected = Uptime.UptimeForm "Health" "https://shop.example.com/health" (Just 60) expected [] Nothing Nothing Nothing Nothing []
        statusInput html = T.takeWhile (/= '>') $ fold $ find (T.isInfixOf "name=\"expectedStatus\"") $ T.splitOn "<input" html
    Right _ <- call tr $ Uptime.uptimeCheckPostH pid (form Nothing)
    [check] <- V.toList <$> runQueryEffect tr (PromCfg.configsByProjectId pid PromCfg.CKUptime)
    overview <- renderT <$> call tr (Uptime.uptimeChecksGetH pid)
    dashboard <- renderT <$> call tr (Uptime.uptimeCheckGetH pid check.id (Just "7D"))
    forM_ [overview, dashboard] \html -> statusInput html `shouldContainAll` ["type=\"number\"", "value=\"200\"", "min=\"100\"", "max=\"599\""]
    Right _ <- call tr $ Uptime.uptimeCheckEditH pid check.id (form $ Just 204)
    editedPage <- renderT <$> call tr (Uptime.uptimeCheckGetH pid check.id (Just "7D"))
    statusInput editedPage `shouldContainAll` ["value=\"204\"", "min=\"100\"", "max=\"599\""]

  it "draws 90 days of each check, publishes a status page, gates probes by region, and keeps history across edits" \tr -> do
    pid <- createTestProject tr "Status"
    void $ call tr $ Uptime.uptimeCheckPostH pid (Uptime.UptimeForm "Checkout API" "https://shop.example.com/health" (Just 60) (Just 200) [] Nothing Nothing Nothing Nothing [])
    void $ call tr $ Uptime.cronMonitorPostH pid (Uptime.CronForm "nightly-billing" "Nightly billing" 86400 3600)
    [shop] <- V.toList <$> runQueryEffect tr (PromCfg.configsByProjectId pid PromCfg.CKUptime)
    [cron] <- runQueryEffect tr $ Monitors.cronMonitorsByProject pid
    -- 15-minute probes for 90 days with a three-hour outage three days ago; daily runs, one of which failed.
    dbExec
      tr
      [sql| INSERT INTO apis.check_results (project_id, check_id, kind, region, checked_at, ok, status_code, duration_ms, message)
            SELECT ?, ?, 'uptime', 'eu-west', t, NOT down, CASE WHEN down THEN 503 ELSE 200 END, 120 + (extract(epoch FROM t)::bigint / 900 % 9) * 40,
                   CASE WHEN down THEN 'status 503, expected 200' ELSE 'ok' END
            FROM generate_series(?::timestamptz - interval '89 days', ?::timestamptz - interval '15 minutes', interval '15 minutes') t,
                 LATERAL (SELECT t >= ?::timestamptz - interval '3 days' AND t < ?::timestamptz - interval '3 days' + interval '3 hours' AS down) d |]
      (pid, shop.id, frozenTime, frozenTime, frozenTime, frozenTime)
    dbExec
      tr
      [sql| INSERT INTO apis.check_results (project_id, check_id, kind, region, checked_at, ok, message)
            SELECT ?, ?, 'cron', 'global', t, t <> ?::timestamptz - interval '5 days', CASE WHEN t = ?::timestamptz - interval '5 days' THEN 'error' ELSE 'ok' END
            FROM generate_series(?::timestamptz - interval '60 days', ?::timestamptz - interval '1 day', interval '1 day') t |]
      (pid, cron.id, frozenTime, frozenTime, frozenTime, frozenTime)
    -- A probe from this node's region records its result and the check reports up.
    runTestBg frozenTime tr $ Jobs.applyUptimeResult shop "eu-west" ("4bf92f3577b34da6a3ce929d0e0e4736", "00f067aa0ba902b7") (addUTCTime (-0.18) frozenTime) frozenTime (Right (200, ""))
    Just probed <- runQueryEffect tr $ PromCfg.getConfigByProject pid PromCfg.CKUptime shop.id

    overview <- renderT <$> call tr (Uptime.uptimeChecksGetH pid)
    overview `shouldContainAll` ["All systems operational", "Checkout API", "Uptime, 30 days", "99.86%", "99.86% uptime over 90 days; failures on Dec 29 (12 failed)"]
    dashboard <- renderT <$> call tr (Uptime.uptimeCheckGetH pid probed.id (Just "7D"))
    dashboard `shouldContainAll` ["Operational", "every 1 min", "expects 200", "status 503, expected 200", "Resolved", "3h", "France · eu-west"]
    cronPage <- renderT <$> call tr (Uptime.cronMonitorGetH pid cron.id)
    cronPage `shouldContainAll` ["Nightly billing", "nightly-billing", "Check-ins", "cron.checkin", "/v1/traces", "error"]

    -- Public pages are served without login; an internal one reads as missing there.
    Right _ <- call tr $ Uptime.statusPagePostH pid (Uptime.StatusPageForm "Acme status" "acme" (Just "Live health of Acme") UptimeM.VPublic [shop.id.unUUIDId, cron.id])
    (void <$> call tr (Uptime.statusPagePostH pid (Uptime.StatusPageForm "Again" "acme" Nothing UptimeM.VPublic []))) `shouldReturn` Left (Uptime.TakenSlug "acme")
    (void <$> call tr (Uptime.statusPagePostH pid (Uptime.StatusPageForm "Ops" "Not Valid" Nothing UptimeM.VPublic []))) `shouldReturn` Left Uptime.InvalidPageSlug
    Right _ <- call tr $ Uptime.statusPagePostH pid (Uptime.StatusPageForm "Ops only" "acme-ops" Nothing UptimeM.VInternal [shop.id.unUUIDId])
    public <- renderT <$> toBaseServantResponse tr (Uptime.publicStatusPageGetH "acme")
    public `shouldContainAll` ["Acme status", "Live health of Acme", "Checkout API", "Nightly billing", "Past incidents", "HTTP 503", "Powered by"]
    -- A public reader sees the status code, never the stored probe message.
    ("expected 200" `T.isInfixOf` public) `shouldBe` False
    renderT <$> toBaseServantResponse tr (Uptime.publicStatusPageGetH "acme-ops") >>= (`shouldContainAll` ["Status page not found"])
    -- The built-in board shows every check and cron monitor, whatever the pages pick.
    renderT <$> call tr (Uptime.statusAllGetH pid) >>= (`shouldContainAll` ["Project status", "Checkout API", "Nightly billing"])
    pages <- runQueryEffect tr $ UptimeM.statusPagesByProject pid
    map (.slug) pages `shouldBe` ["status", "acme", "acme-ops"]
    -- Editing keeps the page's URL unique, and changes what it shows.
    let acme = find ((== "acme") . (.slug)) pages
    acmeId <- maybe (fail "no acme page") (pure . (.id)) acme
    (void <$> call tr (Uptime.statusPageEditH pid acmeId (Uptime.StatusPageForm "Acme" "acme-ops" Nothing UptimeM.VPublic []))) `shouldReturn` Left (Uptime.TakenSlug "acme-ops")
    Right _ <- call tr $ Uptime.statusPageEditH pid acmeId (Uptime.StatusPageForm "Acme API" "acme" Nothing UptimeM.VPublic [shop.id.unUUIDId])
    renderT <$> toBaseServantResponse tr (Uptime.publicStatusPageGetH "acme") >>= \h -> (h `shouldContainAll` ["Acme API", "Checkout API", "every 120s"]) >> (("Nightly billing" `T.isInfixOf` h) `shouldBe` False)
    renderT <$> call tr (Uptime.statusPagesGetH pid) >>= (`shouldContainAll` ["Project status", "Checkout API", "Published pages", "Acme status", "/status/acme", "Ops only", "Internal"])

    -- Edits keep the history; unknown regions are dropped, and a node only probes a check that runs from its region.
    (void <$> call tr (Uptime.uptimeCheckEditH pid shop.id (Uptime.UptimeForm "Checkout" "https://shop.example.com/health" (Just 300) (Just 204) ["us-east"] Nothing Nothing Nothing Nothing []))) `shouldReturn` Left (Uptime.UnservedRegion "us-east")
    Right _ <- call tr $ Uptime.uptimeCheckEditH pid shop.id (Uptime.UptimeForm "Checkout" "https://shop.example.com/health" (Just 300) (Just 204) ["eu-west", "nowhere"] Nothing Nothing Nothing Nothing [])
    Just edited <- runQueryEffect tr $ PromCfg.getConfigByProject pid PromCfg.CKUptime shop.id
    (edited.name, edited.scrapeIntervalSeconds, edited.expectedStatus, edited.regions) `shouldBe` ("Checkout", 300, Just 204, ["eu-west"])
    -- A node leases only checks its region serves; one left with only another region's worker is not its to probe.
    dbExec tr [sql| UPDATE apis.prometheus_scrape_configs SET regions = '{us-east}', last_scraped_at = NULL WHERE id = ? |] (Only shop.id)
    let claimed region = map (.id) <$> runQueryEffect tr (PromCfg.claimDueConfigs region 50)
    claimed "eu-west" `shouldReturn` []
    claimed "us-east" `shouldReturn` [shop.id]
    renderT <$> call tr (Uptime.uptimeCheckGetH pid shop.id (Just "7D")) >>= (`shouldContainAll` ["Virginia · us-east · no worker"])

  -- uptime_unboundedChecks_shareProbeClaimAndJobQueue: one project's checks had no count, took the
  -- fleet-wide claim oldest-first, and re-queued faster than workers drained them.
  it "uptime_checksCapped_claimFair_queueBounded" \tr -> do
    let checks pid n = dbExec tr [sql|INSERT INTO apis.prometheus_scrape_configs (project_id, kind, name, url, scrape_interval_seconds, extra_labels) SELECT ?, 'uptime', 'c' || g, 'https://example.com/' || g, 60, '{}' FROM generate_series(1, ?) g|] (pid, n :: Int)
        tick = runTestBg frozenTime tr $ Jobs.processBackgroundJob tr.trATCtx (Jobs.PrometheusScrapeTick frozenTime)
        queued = dbOne @_ @Int tr [sql|SELECT count(*)::int FROM background_jobs WHERE payload->>'tag' = 'PrometheusScrapeProject' AND status = 'queued'|] ()
    free <- createTestProject tr "uptime-free"
    dbExec tr [sql|UPDATE projects.projects SET payment_plan = 'Free' WHERE id = ?|] (Only free)
    checks free 19
    let add n = void <$> call tr (Uptime.uptimeCheckPostH free (Uptime.UptimeForm n "https://shop.example.com/health" Nothing Nothing [] Nothing Nothing Nothing Nothing []))
    add "twentieth" `shouldReturn` Right ()
    (isLeft <$> add "one too many") `shouldReturn` True
    busy <- createTestProject tr "uptime-busy"
    quiet <- createTestProject tr "uptime-quiet"
    checks busy 1100
    checks quiet 1
    tick
    dbOne @_ @Bool tr [sql|SELECT bool_and(last_scraped_at IS NOT NULL) FROM apis.prometheus_scrape_configs WHERE project_id = ?|] (Only quiet) `shouldReturn` True
    -- Nothing drained: once the interval passes again, the claims must not stack a second batch.
    dbExec tr [sql|UPDATE apis.prometheus_scrape_configs SET last_scraped_at = now() - interval '5 minutes'|] ()
    before <- queued
    before `shouldBe` 3
    tick
    queued `shouldReturn` before
    -- probeBacklog_ofOneProject_leavesOthersClaimable: a full backlog stopped every project's claims.
    late <- createTestProject tr "uptime-late"
    checks late 1
    tick
    dbOne @_ @Bool tr [sql|SELECT last_scraped_at IS NOT NULL FROM apis.prometheus_scrape_configs WHERE project_id = ?|] (Only late) `shouldReturn` True

  it "scrapeBatch_probesEveryTarget_andRequeuesWhatTimeLeft" \tr -> do
    pid <- createTestProject tr "uptime-batch"
    dbExec tr [sql|INSERT INTO apis.prometheus_scrape_configs (project_id, kind, name, url, scrape_interval_seconds, extra_labels) SELECT ?, 'uptime', 'c' || g, 'http://127.0.0.1:1/' || g, 60, '{}' FROM generate_series(1, 25) g|] (Only pid)
    ids <- map (.id) . toList <$> runQueryEffect tr (PromCfg.configsByProjectId pid PromCfg.CKUptime)
    let probed = dbOne @_ @Int tr [sql|SELECT count(last_status)::int FROM apis.prometheus_scrape_configs WHERE project_id = ?|] (Only pid)
        queued = dbQuery @_ @(Only Int) tr [sql|SELECT jsonb_array_length(payload->'contents'->1) FROM background_jobs WHERE payload->>'tag' = 'PrometheusScrapeProject' AND payload->'contents'->>0 = ?|] (Only pid.toText)
    runTestBg frozenTime tr $ Jobs.processBackgroundJob tr.trATCtx (Jobs.PrometheusScrapeProject pid ids)
    (,) <$> probed <*> queued `shouldReturn` (25, [])
    dbExec tr [sql|UPDATE apis.prometheus_scrape_configs SET last_status = NULL WHERE project_id = ?|] (Only pid)
    runTestBg frozenTime tr $ Jobs.scrapePrometheusProject tr.trATCtx 0 pid ids
    (,) <$> probed <*> queued `shouldReturn` (5, [Only 20])
    -- scrapeBatch_leftLockedByAStoppedWorker_holdsNobody: a batch in hand keeps its project's checks unclaimed.
    dbExec tr [sql|UPDATE background_jobs SET status = 'locked', locked_by = 'stopped', locked_at = now() WHERE payload->>'tag' = 'PrometheusScrapeProject'|] ()
    dbExec tr [sql|UPDATE apis.prometheus_scrape_configs SET last_scraped_at = NULL WHERE project_id = ?|] (Only pid)
    let claimed = length <$> runQueryEffect tr (PromCfg.claimDueConfigs "eu-west" 50)
    claimed `shouldReturn` 0
    dbExec tr [sql|UPDATE background_jobs SET locked_at = now() - interval '3 minutes' WHERE payload->>'tag' = 'PrometheusScrapeProject'|] ()
    claimed `shouldReturn` 25

  -- One project's many cron monitors filled the claim, and the others waited their turn behind them.
  it "cronClaim_takesEachProjectInTurn" \tr -> do
    [crowded, few] <- traverse (createTestProject tr) ["cron-many", "cron-few"]
    let add pid n due = dbExec tr [sql|INSERT INTO apis.cron_monitors (project_id, slug, name, interval_secs, grace_secs, created_at, next_eval_at) SELECT ?, 'j' || g, 'Job', 60, 60, now(), now() - make_interval(mins => ?) FROM generate_series(1, ?) g|] (pid, due :: Int, n :: Int)
    add crowded 30 10
    add few 1 5
    claimed <- map (.projectId) <$> runQueryEffect tr (Monitors.claimDueCronMonitors 20)
    (length claimed, length $ filter (== few) claimed) `shouldBe` (20, 1)

  it "a check sends its own request, searches the answer, and alerts only the teams it picked" \tr -> do
    pid <- createTestProject tr "Request"
    dbExec tr [sql|UPDATE projects.projects SET error_alerts = TRUE, payment_plan = 'PAID' WHERE id = ?|] (Only pid)
    let form m hs b c = Uptime.UptimeForm "Health" "https://shop.example.com/health" (Just 60) (Just 200) [] m hs b c
        add f = void <$> call tr (Uptime.uptimeCheckPostH pid f)
    add (form (Just PromCfg.MHead) Nothing Nothing (Just "ok") []) `shouldReturn` Left Uptime.NoBodyToSearch
    add (form Nothing (Just "X-Probe yes") Nothing Nothing []) `shouldReturn` Left (Uptime.BadHeader "X-Probe yes")
    Just ops <- runQueryEffect tr $ ProjectMembers.createTeam pid Nothing ProjectMembers.TeamDetails{name = "Ops", description = "", handle = "ops", members = [], notifyEmails = ["ops@example.com"], slackChannels = [], discordChannels = [], phoneNumbers = [], pagerdutyServices = [], disabledChannels = []}
    Right _ <- add (form (Just PromCfg.MPost) (Just "X-Probe: yes") (Just "{\"ping\":true}") (Just "healthy") [ops])
    [check] <- V.toList <$> runQueryEffect tr (PromCfg.configsByProjectId pid PromCfg.CKUptime)
    (check.httpMethod, check.requestHeaders, check.requestBody, check.responseContains, check.teams) `shouldBe` (PromCfg.MPost, PromCfg.RequestHeaders [("X-Probe", "yes")], Just "{\"ping\":true}", Just "healthy", [ops])
    -- The worker sends the body; the stubbed `{}` answer has the right status but lacks "healthy".
    (reqs, _) <- runTestBgRecordingHTTP frozenTime tr $ Jobs.processBackgroundJob tr.trATCtx (Jobs.PrometheusScrapeOne check.id)
    reqs `shouldBe` [("https://shop.example.com/health", "{\"ping\":true}")]
    Just probed <- runQueryEffect tr $ PromCfg.getConfig check.id
    (probed.consecutiveFailures, T.isPrefixOf "response lacks \"healthy\"" <$> probed.lastStatus) `shouldBe` (1, Just True)
    -- The second failure opens the downtime issue and mails the picked team, not every member.
    (notifs, _) <- captureNotifs tr $ Jobs.applyUptimeResult probed "eu-west" ("4bf92f3577b34da6a3ce929d0e0e4736", "00f067aa0ba902b7") frozenTime (addUTCTime 0.1 frozenTime) (Right (200, "{}"))
    [e.receiver | EmailNotification e <- notifs] `shouldBe` ["ops@example.com"]
    -- Header values may be tokens: the page masks them, and saving the mask back keeps them.
    page <- renderT <$> call tr (Uptime.uptimeCheckGetH pid check.id Nothing)
    page `shouldContainAll` ["POST · expects 200 containing &quot;healthy&quot;", "X-Probe: ••••••"]
    ("X-Probe: yes" `T.isInfixOf` page) `shouldBe` False
    -- A deleted team leaves the check, which then alerts @everyone.
    runQueryEffect tr $ ProjectMembers.deleteTeams pid [ops]
    ((.teams) <$>) <$> runQueryEffect tr (PromCfg.getConfig check.id) `shouldReturn` Just []
    -- GET sends no body, so editing to GET drops it.
    -- maskedUptimeHeaders_retargetedUrl_isRefused: the masked headers followed the check to a new host.
    (void <$> call tr (Uptime.uptimeCheckEditH pid check.id (form (Just PromCfg.MGet) (Just "X-Probe: ••••••") Nothing Nothing []){Uptime.url = "https://collector.example.org/health"})) `shouldReturn` Left Uptime.SecretHeadersMoved
    ((.url) <$>) <$> runQueryEffect tr (PromCfg.getConfig check.id) `shouldReturn` Just "https://shop.example.com/health"
    Right _ <- call tr $ Uptime.uptimeCheckEditH pid check.id (form (Just PromCfg.MGet) (Just "X-Probe: ••••••\nAccept: */*") (Just "{}") Nothing [])
    Just edited <- runQueryEffect tr $ PromCfg.getConfig check.id
    (edited.httpMethod, edited.requestHeaders, edited.requestBody, edited.teams) `shouldBe` (PromCfg.MGet, PromCfg.RequestHeaders [("X-Probe", "yes"), ("Accept", "*/*")], Nothing, [])

  -- Uptime checks and Prometheus targets share a table and an id type, and each route took the other's rows.
  it "scrapeConfigRoutes_onlyActOnTheirOwnKind" \tr -> do
    pid <- createTestProject tr "Kinds"
    let target = Settings.PrometheusForm{name = "target", url = "https://metrics.example.com/m", scrapeInterval = Nothing, authHeader = Just "Bearer kept", extraLabels = Nothing}
        checkForm = Uptime.UptimeForm "Health" "https://shop.example.com/health" (Just 60) (Just 200) [] Nothing (Just "X-Probe: yes") Nothing Nothing []
        saved kind = map (\c -> (c.name, c.url, c.enabled, c.authHeader, c.requestHeaders)) . V.toList <$> runQueryEffect tr (PromCfg.configsByProjectId pid kind)
        idOf kind = runQueryEffect tr (PromCfg.configsByProjectId pid kind) >>= maybe (fail "missing") (pure . (.id)) . (V.!? 0)
        both = (,) <$> saved PromCfg.CKUptime <*> saved PromCfg.CKPrometheus
    Right _ <- call tr $ Uptime.uptimeCheckPostH pid checkForm
    void $ testServant tr $ Settings.prometheusPostH pid target
    check <- idOf PromCfg.CKUptime
    scrape <- idOf PromCfg.CKPrometheus
    before <- both
    edited <- renderT <$> call tr (Settings.prometheusUpdateH pid check target{Settings.name = "moved", Settings.url = "https://collector.example.org/m", Settings.authHeader = Nothing})
    edited `shouldContainAll` ["no longer exists"]
    void $ call tr $ Settings.prometheusToggleH pid check
    void $ call tr $ Settings.prometheusDeleteH pid check
    void $ call tr $ Uptime.uptimeCheckToggleH pid scrape
    void $ call tr $ Uptime.uptimeCheckDeleteH pid scrape
    void $ call tr $ Uptime.uptimeCheckEditH pid scrape checkForm
    httpStatus tr (Uptime.uptimeCheckGetH pid scrape Nothing) `shouldReturn` 404
    both `shouldReturn` before

  it "a plan's number of cron monitors and of Prometheus targets stops new ones, not edits, each counted on its own" \tr -> do
    pid <- createTestProject tr "Check limits"
    dbExec tr [sql|UPDATE projects.projects SET payment_plan = 'Free' WHERE id = ?|] (Only pid)
    let cron slug = void <$> call tr (Uptime.cronMonitorPostH pid $ Uptime.CronForm slug "Nightly" 3600 300)
        target = Settings.PrometheusForm{name = "one-more", url = "https://metrics.example.com/m", scrapeInterval = Nothing, authHeader = Nothing, extraLabels = Nothing}
        targets = V.toList <$> runQueryEffect tr (PromCfg.configsByProjectId pid PromCfg.CKPrometheus)
    dbExec tr [sql|INSERT INTO apis.prometheus_scrape_configs (project_id, kind, name, url) SELECT ?, 'prometheus', 't' || g, 'https://example.com/' || g FROM generate_series(1, 20) g|] (Only pid)
    cron "nightly" `shouldReturn` Right ()
    dbExec tr [sql|INSERT INTO apis.cron_monitors (project_id, slug, name, interval_secs, grace_secs, created_at) SELECT ?, 'c' || g, 'c', 3600, 300, ? FROM generate_series(1, 19) g|] (pid, frozenTime)
    cron "one-more" `shouldReturn` Left (Uptime.CronLimitReached 20)
    (renderT <$> call tr (Settings.prometheusPostH pid target)) >>= (`shouldContainAll` ["This plan allows 20 Prometheus targets per project"])
    saved <- maybe (fail "no target") pure . viaNonEmpty head =<< targets
    void $ call tr $ Settings.prometheusUpdateH pid saved.id target
    (\ts -> (length ts, "one-more" `elem` map (.name) ts)) <$> targets `shouldReturn` (20, True)

  it "a probe reads at most 1 MB of an answer, however large" \_ -> do
    (_, _, probe) <- Config.newProbeManagers Config.resolveHost (const False)
    (_, _, prodProbe) <- Config.newProbeManagers Config.resolveHost internalAddress
    Warp.testWithApplication (pure \_ respond -> respond $ Wai.responseLBS status200 [] (LBS.replicate 3_000_000 120)) \port -> do
      request <- HC.parseRequest $ "http://127.0.0.1:" <> show port
      HC.httpLbs request probe >>= (`shouldBe` 1_048_576) . LBS.length . HC.responseBody
      -- A saved name can resolve to loopback (127.0.0.1.nip.io, DNS rebinding): refused at connect.
      HC.httpLbs request prodProbe `shouldThrow` \case HC.HttpExceptionRequest _ (HC.ConnectionFailure _) -> True; _ -> False

  -- publicOnly vetted one lookup, then the TLS connector (and http-client, when the answer had no
  -- A record) resolved the name again, so a rebinding answer could reach an internal address.
  it "userDestinations_dialTheVettedAddress_followNoRedirect_andCapTheScrapeBody" \_ -> do
    (tenant, scrape, _) <- Config.newProbeManagers (const $ Config.resolveHost "127.0.0.1") (const False)
    -- rebinding.test resolves only through the vetted lookup; resolving it again would fail.
    connectsTo (\port -> HC.parseRequest ("https://rebinding.test:" <> show port) >>= (`HC.httpLbs` tenant)) `shouldReturn` True
    Warp.testWithApplication (pure \req respond -> respond $ if Wai.rawPathInfo req == "/big" then Wai.responseLBS status200 [] (LBS.replicate 12_000_000 120) else Wai.responseLBS status302 [("Location", "/big")] "") \port -> do
      let at path = HC.parseRequest $ "http://127.0.0.1:" <> show port <> path
      statusCode . HC.responseStatus <$> (at "/" >>= (`HC.httpLbs` tenant)) `shouldReturn` 302
      (at "/big" >>= (`HC.httpLbs` scrape)) `shouldThrow` anyException

  it "probes are uptime.probe spans: the embedded dashboard reads daily bars, percentiles, regions and the map from them" \tr -> do
    pid <- createTestProject tr "Probes"
    void $ call tr $ Uptime.uptimeCheckPostH pid (Uptime.UptimeForm "Checkout API" "https://shop.example.com/health" (Just 60) (Just 200) [] Nothing Nothing Nothing Nothing [])
    [shop] <- V.toList <$> runQueryEffect tr (PromCfg.configsByProjectId pid PromCfg.CKUptime)
    let at h = addUTCTime (h * 3600) frozenTime
        probe h region ms outcome = runTestBg (at h) tr $ Jobs.applyUptimeResult shop region ("0af7651916cd43dd8448eb211c80319" <> show (round h `mod` 10 :: Int), "b7ad6b716920333" <> show (round h `mod` 10 :: Int)) (at h) (addUTCTime (ms / 1000) (at h)) ((,"") <$> outcome)
    probe (-50) "eu-west" 120 (Right 200)
    probe (-49) "eu-west" 140 (Right 200)
    probe (-26) "eu-west" 900 (Right 503)
    probe (-25) "us-east" 300 (Right 200)
    probe (-1) "eu-west" 90 (Right 200)
    probe (-2) "us-east" 5000 (Left "connection refused")
    -- Every view the page embeds runs over the spans, with the check filled in.
    let views = concatMap (\t -> DashboardTemplates.templateTab "uptime.yaml" t [("check", shop.id.toText)]) ["Overview", "Performance", "Errors"]
        flat w = maybe [w] (concatMap flat) w.children
        charts = [w | w <- concatMap flat views, w.wType `notElem` [Widget.WTLogs, Widget.WTTable, Widget.WTGroup]]
        window = (Just $ toText $ iso8601Show $ at (-72), Just $ toText $ iso8601Show $ at 1)
        run w = let (q, dt) = Widget.chartQuery w in runQueryEffect tr $ Charts.queryMetrics Nothing (Just dt) (Just pid) q Nothing Nothing (fst window) (snd window) Nothing Nothing []
    length charts `shouldSatisfy` (> 10)
    results <- forM charts \w -> (w,) <$> run w
    [(w.title, md.error) | (w, md) <- results, isJust md.error] `shouldBe` []
    let titled t = maybe (fail $ toString t <> " missing") (pure . snd) $ find ((== Just t) . (.title) . fst) results
    bars <- titled "Daily uptime"
    -- One series per status a day: the 503 and the refused connection are the two ERROR probes.
    let column h = maybe 0 (\i -> sum [fromMaybe 0 (join $ r V.!? (i + 1)) | r <- V.toList bars.dataset]) $ V.elemIndex h (V.drop 1 bars.headers)
    (column "OK", column "ERROR") `shouldBe` (4, 2)
    located <- titled "Probes by location"
    sort (mapMaybe (V.!? 0) $ V.toList located.dataText) `shouldBe` ["FR", "US"]
    -- The cumulative table's SQL runs over the same spans, one row per checked URL.
    tableSql <- maybe (fail "no Checks table") pure $ listToMaybe [q | w <- concatMap flat (DashboardTemplates.templateTab "uptime.yaml" "Overview" []), w.title == Just "Checks", Just q <- [w.sql]]
    let filled = T.replace "{{query_ast_filters}}" ("project_id = '" <> pid.toText <> "' AND name = 'uptime.probe'") tableSql
    telemetryDbQuery @_ @(Text, Int, Int, Double, Maybe Double, Maybe Double, Maybe Text) tr (fromString $ toString filled) ()
      >>= (`shouldBe` [(shop.url, 6, 2, 66.667, True)])
      . map (\(u, n, f, up, avg, p, lst) -> (u, n, f, fromIntegral (round (up * 1000) :: Int) / 1000 :: Double, isJust (avg *> p *> lst)))
    page <- renderT <$> call tr (Uptime.uptimeCheckGetH pid shop.id (Just "7D"))
    page `shouldContainAll` ["Open as dashboard", "Daily uptime", "Probes by location", "Failure reasons", "/uptime/dashboard?var-check=" <> shop.id.toText]
    ("{{var-check}}" `T.isInfixOf` page) `shouldBe` False
