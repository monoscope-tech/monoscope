module Pages.IssuesSpec (spec) where

import BackgroundJobs qualified
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.QQ (aesonQQ)
import Data.Effectful.Hasql qualified as EHasql
import Data.Text qualified as T
import Data.Time (NominalDiffTime, addUTCTime, defaultTimeLocale, formatTime)
import Data.UUID qualified as DataUUID
import Data.UUID.V4 qualified as UUID
import Data.Vector qualified as V
import Database.PostgreSQL.Simple qualified as PGS
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Effectful.Reader.Static qualified as Reader
import Hasql.Interpolate qualified as HI
import Lucid (toHtml)
import Models.Apis.ApiChanges qualified as ApiChanges
import Models.Apis.ErrorPatterns qualified as ErrorPatterns
import Models.Apis.Incidents qualified as Incidents
import Models.Apis.Issues qualified as Issues
import Models.Apis.LogPatterns qualified as LogPatterns
import Models.Apis.Monitors qualified as Monitors
import Models.Projects.GitSync qualified as GitSync
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.Telemetry qualified as Telemetry
import Pages.BodyWrapper (BWConfig (..), PageCtx (..))
import Pages.Issues qualified as IssuesPage
import Pages.Projects qualified as ProjectsPage
import Pages.Telemetry qualified as Trace
import Pkg.Components.Table qualified as Table
import Pkg.Components.TimePicker (TimePicker (..))
import Pkg.Git qualified as Git
import Pkg.SchemaLearning qualified as SchemaLearning
import Pkg.TestUtils
import Pkg.Tickets qualified as Tickets
import Relude.Unsafe qualified as Unsafe
import Servant qualified
import Servant.API (ResponseHeader (..), lookupResponseHeader)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Config qualified as Config
import System.Types (ATBackgroundCtx)
import Web.ApiHandlers qualified as ApiH
import Web.ApiTypes qualified as ApiT


spec :: Spec
spec = around withTestResources $ describe "Issues" do
  it "api change: discovered, acked, drifts, evidence degrades, groups by host, deep-links by hash and range" \tr -> do
    processMessagesAndBackgroundJobs tr [(k, encMsg $ testRequestMsgs.reqMsg1 isoNow, Nothing) | k <- ["m1", "m2", "m3", "m4"]]
    runAnomalyJobs tr
    dbOne tr [sql| SELECT count(*)::int FROM apis.endpoints WHERE project_id=? |] (Only testPid) `shouldReturn` (1 :: Int)
    [iid] <- apiChangeIds tr
    map issueIdOf <$> listRows tr "Inbox" [] `shouldReturn` [iid]
    dbOne tr [sql| SELECT recommended_action FROM apis.issues WHERE id=? |] (Only iid) `shouldReturn` Issues.defaultRecommendedAction

    void $ call tr $ IssuesPage.acknowledgeIssueGetH testPid True iid Nothing
    stamped tr "acknowledged_at" iid `shouldReturn` True
    otherPid <- createTestProject tr "other"
    runTestBg frozenTime tr (Issues.selectIssueById otherPid iid) >>= (`shouldSatisfy` isNothing)
    map issueIdOf <$> listRows tr "Acknowledged" [] `shouldReturn` [iid]

    -- Field drift reaches the open issue: new fields, then type changes, never critical.
    let drift path body = processMessagesAndBackgroundJobs tr [("drift", encMsg $ apiMsg path body, Nothing)] >> runAnomalyJobs tr
        driftIssue = do
          h <- dbOne tr [sql| SELECT hash FROM apis.endpoints WHERE project_id=? AND url_path='/v1/drift' |] (Only testPid)
          i <- runTestBg frozenTime tr (Issues.selectIssueByHash testPid h (Issues.OpenOfType Issues.ApiChange)) >>= maybe (fail "no open drift issue") pure
          case Issues.issuePayload i of
            Just (Issues.ApiChangeP d) -> pure (i, d)
            _ -> fail "api_change issue without an ApiChangeP payload"
        hasField f = V.any (f `T.isSuffixOf`)
    drift "/v1/drift" "eyJ1c2VybmFtZSI6ImFAYi5jbyJ9" -- {"username":"a@b.co"}
    (i0, _) <- driftIssue
    Issues.isNewEndpointOnly i0 `shouldBe` True
    drift "/v1/drift" "eyJ1c2VybmFtZSI6ImFAYi5jbyIsInBhc3N3b3JkIjoieCIsIm5pY2tuYW1lIjoiYSJ9" -- + password, nickname
    (i1, d1) <- driftIssue
    (hasField "password" d1.newFields, V.null d1.modifiedFields, i1.critical) `shouldBe` (True, True, False)
    drift "/v1/drift" "eyJ1c2VybmFtZSI6MiwicGFzc3dvcmQiOiJ4Iiwibmlja25hbWUiOjJ9" -- username, nickname: string -> number
    (i2, d2) <- driftIssue
    (hasField "password" d2.newFields, hasField "username" d2.modifiedFields, hasField "password" d2.modifiedFields, i2.id == i0.id, i2.critical, i2.severity) `shouldBe` (True, True, False, True, False, Issues.Warning)
    current <- detail tr i2.id
    -- issueFields_repeatedAdditions_frozeThePage: another server records a known field as added again, with 60 new ones.
    dbExec
      tr
      [sql| UPDATE apis.anomalies SET field_evidence = field_evidence || (
              SELECT jsonb_agg(jsonb_set(jsonb_set(field_evidence->0, '{path}', to_jsonb(path)), '{before}', 'null'))
              FROM unnest(ARRAY[field_evidence->0->>'path'] || ARRAY(SELECT 'extra_' || n FROM generate_series(1, 60) n)) path)
            WHERE project_id=? AND target_hash IN ? AND cardinality(modified_fields)>0 AND jsonb_array_length(field_evidence)>0 |]
      (testPid, PGS.In $ V.toList d2.anomalyHashes)
    repeated <- renderT <$> detail tr i2.id
    let fieldRows = T.count "<th scope=\"row\"" . renderT
    (T.count "<th scope=\"row\"" repeated - fieldRows current, T.isInfixOf "more fields" repeated, T.isInfixOf "more fields" (renderT current)) `shouldBe` (60, True, False)
    -- Legacy rows captured no field evidence; NULL evidence (checked last) must not hide the issue either.
    dbExec tr [sql| UPDATE apis.anomalies SET field_evidence='[]', created_at=CASE WHEN cardinality(modified_fields)=0 THEN '2026-01-01'::timestamptz ELSE '2026-01-02'::timestamptz END WHERE project_id=? AND target_hash IN ? |] (testPid, PGS.In $ V.toList d2.anomalyHashes)
    legacy <- detail tr i2.id

    -- Same-host api changes collapse into one group without losing their endpoints.
    drift "/v1/grouped-drift" "eyJ1c2VybmFtZSI6ImFAYi5jbyJ9"
    drift "/v1/grouped-drift" "eyJ1c2VybmFtZSI6Mn0="
    dbExec tr [sql| UPDATE apis.issues SET service=NULL WHERE project_id=? AND issue_type='api_change' |] (Only testPid)
    let typed perPage = list tr "Inbox" Nothing (Just perPage) Nothing [] ["api_change"]
    grouped <- listHtml =<< typed "100"
    singleton <- listHtml =<< typed "1"
    goldenHtml "issue-list-api-change-groups" do grouped; singleton

    -- Detail resolves the originating trace and honours relative and absolute ranges on both routes.
    -- Read after the page: other shards write to this project too, and a trace the page found must be in here.
    shownTrace <- fmap fst . (.traceRef) <$> detailView tr iid
    endpointTraces <- map fromOnly <$> telemetryDbQuery tr [sql| SELECT DISTINCT context___trace_id FROM otel_logs_and_spans WHERE project_id=? AND attributes___url___path='/' AND context___trace_id IS NOT NULL |] (Only testPid)
    shownTrace `shouldSatisfy` maybe False (`elem` endpointTraces)
    hashed <- viewOf tr $ IssuesPage.issueDetailHashGetH testPid i0.targetHash Nothing (Just "14D") Nothing Nothing Nothing
    hashed.tp.since `shouldBe` Just "14D"
    let (from, to) = ("2026-09-02T06:04:43Z", "2026-09-02T10:04:43Z")
    absolute <-
      forM [\a b c d e -> IssuesPage.issueDetailGetH testPid i0.id a b c d e Nothing, IssuesPage.issueDetailHashGetH testPid i0.targetHash] \h ->
        viewOf tr (h Nothing Nothing (Just from) (Just to) Nothing)
    map (\v -> (v.tp.from, v.tp.to, v.isFirst)) absolute `shouldBe` replicate 2 (Just from, Just to, False)
    dbExec tr [sql| UPDATE apis.anomalies SET field_evidence='null'::jsonb WHERE project_id=? |] (Only testPid)
    unavailable <- detail tr i2.id
    goldenHtml "issue-api-change-evidence" do toHtml current; toHtml legacy; toHtml unavailable

  it "signals: grouped by the finding they became, noise set apart; the Inbox leads with what is happening now" \tr -> do
    let ago mins = addUTCTime (negate $ mins * 60) frozenTime
        seed ty h = seedIssue tr (issueSeed ty h)
        episode iid source start endM = dbExec tr [sql| INSERT INTO apis.incident_episodes (project_id, source_kind, source_id, issue_id, phase, started_at, last_event_at, closed_at) VALUES (?, 'monitor', ?, ?, ?, ?, ?, ?) |] (testPid, source :: DataUUID.UUID, iid, maybe "active" (const "recovered") endM :: Text, start, fromMaybe start endM, endM)
        verdicts since = do
          PageCtx _ page <- call tr $ IssuesPage.issueSignalsGetH testPid since
          pure (page, [(s.issue.id, (Issues.signalVerdict s.issue.issueType s.evidence.firing s.evidence.recoveries s.evidence.longestAlertSecs s.evidence.markedSpam, s.evidence.events)) | s <- page.found.signals])
    [flappy, outage, slow, err, dup, change] <- zipWithM seed [Issues.QueryAlert, Issues.QueryAlert, Issues.Performance, Issues.RuntimeException, Issues.RuntimeException, Issues.ApiChange] ["sig-flap", "sig-outage", "sig-slow", "sig-err", "sig-dup", "sig-change"]
    [flapSource, outageSource] <- replicateM 2 UUID.nextRandom
    for_ [600, 500, 400] \m -> episode flappy flapSource (ago m) (Just $ ago $ m - 6)
    episode outage outageSource (ago 300) (Just $ ago 100)
    episode outage outageSource (ago 30) Nothing
    Just (kept, [folded]) <- runQueryEffect tr $ mapMaybeM (Issues.selectIssueById testPid) [err, dup] >>= Issues.mergeIssues testPid Nothing Nothing
    dbExec tr [sql| INSERT INTO apis.issue_activity_log (issue_id, event, created_at, metadata) VALUES (?, 'acknowledged', ?, '{"reason": "scanner_probe"}') |] (change, ago 5)
    (page, became) <- verdicts Nothing
    [snd <$> find ((== i) . fst) became | i <- [flappy, outage, slow, kept.id, folded, change]] `shouldBe` [Just (Issues.SignalFlapping, 3), Just (Issues.SignalIssue, 2), Just (Issues.SignalImprovement, 1), Just (Issues.SignalIssue, 2), Nothing, Nothing]
    renderT page `shouldContainAll` ["Noise: flapping", "Recovered by itself 3 times, longest 6.0 min", "Firing now", "2 issues merged", "Improvement #", "8 signals: 2 issues, 1 improvement, 1 noise", "1 endpoint change filtered automatically (from scanners)"]
    -- A stale critical issue ranks below a firing monitor and anything active today.
    dbExec tr [sql| UPDATE apis.issues SET critical = TRUE, severity = 'critical', created_at = ?, updated_at = ? WHERE id = ? |] (ago 100000, ago 100000, slow)
    order <- filter (`elem` [outage, slow, kept.id]) . map issueIdOf <$> listRows tr "Inbox" []
    order `shouldBe` [outage, kept.id, slow]

  it "signals: a new service version is a deployment, linked to the issues first seen after it" \tr -> do
    pid <- createTestProject tr "deploy-signals"
    apiKey <- createTestAPIKey tr pid "deploy-key"
    let ago mins = addUTCTime (negate $ mins * 60) frozenTime
        report service version mins = ingestTraceWithExceptionAttrs tr apiKey ([], [("service.name", service), ("service.version", version), ("deployment.environment.name", "production")], []) "GET /pay" "E" "m" "s" (ago mins)
        sha = T.replicate 40 "a"
        deployedBy runAt = do
          runTestBg frozenTime tr $ BackgroundJobs.recordDeployments runAt
          PageCtx _ page <- call tr $ IssuesPage.issueSignalsGetH pid Nothing
          pure (page, [(d.version, V.toList d.services, V.toList d.issueIds) | d <- page.found.deployments])
    for_ ["pay", "cart"] \service -> report service "v1" 200 >> report service sha 50
    -- Components sharing one service name, all first seen in the same scan.
    report "infra" "13.1.0" 100 >> report "infra" "3.7.0" 50
    for_ ["b1", "b2", "b3", "b4", "b5", "b6"] \build -> report "mobile" build 40
    let failing h service mins = seedIssue tr (issueSeed Issues.RuntimeException h){pid, service = Just service, at = ago mins}
    linked <- failing "dep-after" "pay" 38
    failing "dep-before" "pay" 70 >> void (failing "dep-other" "ads" 38)
    flushTelemetry tr
    -- The first version of a service is where recording began, not a deployment.
    snd <$> deployedBy (ago 150) `shouldReturn` []
    (page, shipped) <- deployedBy frozenTime
    shipped `shouldBe` [(sha, ["cart", "pay"], [linked])]
    renderT page `shouldContainAll` ["Deployed aaaaaaa<", "cart, pay · production", "New within an hour", "12.0 min after aaaaaaa deployed", "1 deployment"]

  it "tickets: one per issue in the connected tracker, with the fix pull request on it" \tr -> do
    [a, b, c, d] <- forM ["ticket-a", "ticket-b", "ticket-c", "ticket-d"] $ seedIssue tr . issueSeed Issues.RuntimeException
    linearUp <- newIORef True
    linearState <- newIORef ("started" :: Text)
    issuesPermission <- newIORef ("read" :: Text)
    githubVisibility <- newIORef ("private" :: Text)
    let secret = "lin_api_fixture" :: Text
        prUrl = "https://github.com/acme/shop/pull/7" :: Text
        linearUrl = "https://linear.app/acme/issue/ENG-1" :: Text
        -- One reply holding every field the Linear calls read, so each parses its own.
        linearReply current up
          | up = [aesonQQ|{"data": {"teams": {"nodes": [{"id": "00000000-0000-0000-0000-0000000000aa", "name": "Engineering"}]}, "issueCreate": {"issue": {"id": "lin-1", "url": #{linearUrl}}}, "attachmentCreate": {"success": true}, "issue": {"id": "lin-1", "url": #{linearUrl}, "state": {"type": #{current}}, "team": {"states": {"nodes": [{"id": "st-done-2", "type": "completed", "position": 5}, {"id": "st-done", "type": "completed", "position": 3}, {"id": "st-todo", "type": "unstarted", "position": 1}]}}}}}|]
          | otherwise = [aesonQQ|{"errors": [{"message": "Authentication required", "extensions": {"code": "AUTHENTICATION_ERROR"}}]}|]
        reply url
          | "linear.app" `T.isInfixOf` url = linearReply <$> readIORef linearState <*> readIORef linearUp
          | "/access_tokens" `T.isSuffixOf` url = pure [aesonQQ|{"token": "fixture-token", "expires_at": "2030-01-01T00:00:00Z"}|]
          | "/app/installations/" `T.isInfixOf` url = readIORef issuesPermission <&> \level -> [aesonQQ|{"events": [], "permissions": {"issues": #{level}}}|]
          | "/issues" `T.isSuffixOf` url = pure [aesonQQ|{"number": 42, "html_url": "https://github.com/acme/shop/issues/42"}|]
          | "/comments" `T.isSuffixOf` url = pure [aesonQQ|{"id": 9}|]
          | otherwise = readIORef githubVisibility <&> \visibility -> [aesonQQ|{"full_name": "acme/shop", "visibility": #{visibility}, "permissions": {"push": true}}|]
        sending :: ATBackgroundCtx r -> IO ([(Text, Text)], r)
        sending action = first (map (second $ decodeUtf8 . toStrict)) <$> runTestBgRecordingHTTP frozenTime tr (withHTTPResponses (\_ url -> Just . AE.encode <$> reply (toText url)) action)
        file iid = fmap (.url) <$> Tickets.fileTicket testPid iid Nothing
        fixed iid = sending $ BackgroundJobs.processBackgroundJob tr.trATCtx $ BackgroundJobs.FileFixTicket testPid iid "Draft fix PR #7" prUrl
        linked iid = dbOne tr [sql| SELECT count(*)::int FROM apis.issue_activity_log WHERE issue_id = ? AND event = 'linked' |] (Only iid) :: IO Int
        -- Runs the updates queued so far, oldest first, and returns what each one sent.
        updates = do
          queued <- dbQuery @_ @(Int, Aeson BackgroundJobs.BgJobs, Bool) tr [sql| DELETE FROM background_jobs WHERE payload->>'tag' = 'UpdateTicket' RETURNING id, payload, run_at > ? |] (Only $ addUTCTime 300 frozenTime)
          forM (sortOn (\(key, _, _) -> key) queued) \(_, Aeson job, waits) -> (waits,) . map snd . fst <$> sending (BackgroundJobs.processBackgroundJob tr.trATCtx job)
        log' iid event = runQueryEffect tr $ Issues.logIssueActivity testPid iid event Nothing Nothing
        feed iid = renderT <$> call tr (IssuesPage.issueActivityGetH testPid iid Nothing Nothing)

    -- Text a sender chose must reach the tracker as text: no live mention, link or image.
    dbExec tr [sql| UPDATE apis.issues SET service = '@acme/oncall [docs](https://example.com/docs)', recommended_action = E'![chart](https://example.com/c.png)\nRestart it' WHERE id IN ? |] (Only $ PGS.In ([b, d] :: [Issues.IssueId]))
    let inert sent = do
          T.concat (map snd sent) `shouldContainAll` ["＠acme/oncall", "\\nRestart it", "[Open in Monoscope](http"]
          for_ ["@acme/oncall", "](https://example.com"] \live -> T.concat (map snd sent) `shouldNotSatisfy` T.isInfixOf live

    -- Without a tracker nothing is sent, by hand or by a published fix.
    (void <$> call tr (IssuesPage.ticketPostH testPid a)) `shouldReturn` Left Tickets.NoTracker
    fst <$> fixed a `shouldReturn` []
    feed a >>= (`shouldSatisfy` T.isInfixOf "Connect Linear or GitHub Issues")

    -- Linear: a key it refuses is not saved; a good one is stored sealed.
    writeIORef linearUp False
    snd <$> sending (void <$> Tickets.connectLinear testPid (Tickets.LinearForm secret "eng")) `shouldReturn` Left (Tickets.ProviderFailed Tickets.Linear "Authentication required")
    isJust <$> runQueryEffect tr (Tickets.getTracker testPid) `shouldReturn` False
    writeIORef linearUp True
    (connected, _) <- sending $ Tickets.connectLinear testPid $ Tickets.LinearForm (secret <> " ") "eng"
    map snd connected `shouldSatisfy` all (T.isInfixOf "\"ENG\"")
    dbOne tr [sql| SELECT linear_key LIKE '%lin_api%' FROM projects.issue_trackers WHERE project_id = ? |] (Only testPid) `shouldReturn` False
    feed a >>= (`shouldSatisfy` T.isInfixOf "Create ticket in Engineering")

    -- A refused create leaves the issue free to try again, and a second click opens nothing.
    writeIORef linearUp False
    snd <$> sending (file a) `shouldReturn` Left (Tickets.ProviderFailed Tickets.Linear "Authentication required")
    writeIORef linearUp True
    (opened, first') <- sending $ file a
    first' `shouldBe` Right linearUrl
    map snd opened `shouldSatisfy` all (T.isInfixOf $ "/issues/" <> a.toText)
    sending (file a) `shouldReturn` ([], Right linearUrl)
    linked a `shouldReturn` 1
    feed a >>= (`shouldNotSatisfy` T.isInfixOf "Create ticket in")

    -- A published fix attaches to that ticket, and opens one for an issue that has none.
    (attached, _) <- fixed a
    map (T.isInfixOf "attachmentCreate" . snd) attached `shouldBe` [True]
    (created, _) <- fixed b
    map (\(_, body) -> (T.isInfixOf "issueCreate" body, T.isInfixOf prUrl body)) created `shouldBe` [(True, True), (False, True)]
    inert created
    linked b `shouldReturn` 1

    -- The ticket hears where its issue stands. Opening it, a comment and a fix say nothing, and an
    -- automatic change waits, then is dropped if another has replaced it.
    void updates
    void $ call tr $ IssuesPage.commentPostH testPid a (IssuesPage.CommentForm "looking")
    void $ call tr $ IssuesPage.resolveIssueGetH testPid a
    resolved <- updates
    map fst resolved `shouldSatisfy` all not
    concatMap snd resolved `shouldSatisfy` \sent -> length sent == 1 && all (\body -> all (`T.isInfixOf` body) ["commentCreate", "lin-1", "**Resolved** in Monoscope by"]) sent
    log' a Issues.IERegressed >> log' a Issues.IEAutoResolved
    updates >>= \case
      [(True, []), (True, [body])] -> body `shouldSatisfy` T.isInfixOf "**Resolved** in Monoscope automatically"
      other -> expectationFailure $ show other
    log' c Issues.IEAutoResolved
    updates `shouldReturn` []
    -- A demo visitor's triage stays in the demo.
    guest <- dbOne tr [sql| SELECT id FROM users.users WHERE email = ? |] (Only Projects.demoGuestEmail)
    runQueryEffect tr $ Issues.logIssueActivity testPid a Issues.IEResolved (Just guest) Nothing
    concatMap snd <$> updates `shouldReturn` []

    -- A project can have its tickets close with their issue. Off by default, as the changes above show; the
    -- state moves before the comment, and a ticket someone cancelled is left alone.
    let closing enabled = call tr $ ProjectsPage.trackerSettingsH testPid $ Tickets.TrackerSettings $ guard enabled $> True
        moves event = log' a event >> map (T.isInfixOf "commentCreate" &&& find (`elem` (["st-done", "st-todo"] :: [Text])) . T.splitOn "\"") . concatMap snd <$> updates
    void $ closing True
    moves Issues.IEResolved `shouldReturn` [(False, Nothing), (False, Just "st-done"), (True, Nothing)]
    writeIORef linearState "completed"
    -- issueMovedBackToTheInbox_reopensItsTicket: this is the event a person's undo records.
    for_ @[] [Issues.IERegressed, Issues.IEUnarchived] \back -> moves back `shouldReturn` [(False, Nothing), (False, Just "st-todo"), (True, Nothing)]
    writeIORef linearState "canceled"
    moves Issues.IEResolved `shouldReturn` [(False, Nothing), (True, Nothing)]
    void $ closing False
    moves Issues.IEResolved `shouldReturn` [(True, Nothing)]

    -- A claim another worker holds is refused, until it is old enough that the worker must have died.
    let claim iid age = dbExec tr [sql| INSERT INTO apis.issue_tickets (issue_id, opened_in, claimed_at) VALUES (?, gen_random_uuid(), ?) |] (iid, addUTCTime (negate age) frozenTime)
    claim c 30
    sending (file c) `shouldReturn` ([], Left Tickets.FilingInProgress)
    dbExec tr [sql| DELETE FROM apis.issue_tickets WHERE issue_id = ? |] (Only c)
    claim c 300
    snd <$> sending (file c) `shouldReturn` Right linearUrl

    -- GitHub Issues: refused while the repository is public, then a ticket that names the fix.
    void $ call tr $ ProjectsPage.trackerDisconnectH testPid
    credential <- runQueryEffect tr $ GitSync.upsertGitHubCredential (encodeUtf8 tr.trATCtx.config.apiKeyEncryptionSecretKey) testPid Git.GitHub Nothing "acme" Nothing (Just "ghp_fixture")
    repository <- dbOne tr [sql| INSERT INTO projects.repositories (project_id, host, owner, repo, credential_id) SELECT project_id, host, 'acme', 'shop', id FROM projects.git_credentials WHERE project_id = ? AND account = 'acme' RETURNING id |] (Only testPid)
    let connect = snd <$> sending (void <$> Tickets.connectGitHub testPid (Tickets.GitHubForm repository))
    writeIORef githubVisibility "public"
    connect `shouldReturn` Left Tickets.PublicRepository
    writeIORef githubVisibility "private"
    connect `shouldReturn` Right ()
    (posted, githubTicket) <- sending $ file d
    inert posted
    githubTicket `shouldBe` Right "https://github.com/acme/shop/issues/42"
    (commented, _) <- fixed d
    [body | (url, body) <- commented, "/issues/42/comments" `T.isSuffixOf` url] `shouldSatisfy` \bodies -> length bodies == 1 && all (T.isInfixOf prUrl) bodies
    log' d Issues.IEArchived
    updates >>= \sent -> filter (T.isInfixOf "**Archived** in Monoscope") (concatMap snd sent) `shouldSatisfy` ((== 1) . length)
    void $ closing True
    log' d Issues.IEResolved
    updates >>= \sent -> concatMap snd sent `shouldSatisfy` any (T.isInfixOf "\"state\":\"closed\"")
    -- movedTracker_commentedOnAnotherReposIssue: the same number in a different repository is a different issue.
    fst <$> fixed a `shouldReturn` []
    dbExec tr [sql| UPDATE apis.issue_tickets SET opened_in = gen_random_uuid() WHERE issue_id = ? |] (Only d)
    fst <$> fixed d `shouldReturn` []

    -- A GitHub App installation must have been granted issue writes.
    app <- githubApp tr
    dbExec tr [sql| UPDATE projects.git_credentials SET installation_id = 42, access_token = NULL WHERE id = ? |] (Only ((.id) <$> credential))
    for_ ([("read", Left Tickets.IssuesPermissionMissing), ("write", Right ())] :: [(Text, Either Tickets.TicketError ())]) \(granted, expected) -> do
      writeIORef issuesPermission granted
      snd <$> sending (Reader.local (\ctx -> ctx{Config.config = app}) $ void <$> Tickets.connectGitHub testPid (Tickets.GitHubForm repository)) `shouldReturn` expected

  it "detail renders each issue type from its typed view" \tr -> do
    let errorIssue :: Text -> Text -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> IO Issues.IssueId
        errorIssue ty msg stack runtime tidM svc env = do
          let h = "err-" <> ty
          let errData = [aesonQQ|{ "when": #{frozenTime}, "error_type": #{ty}, "root_error_type": #{ty}, "message": #{msg}, "root_error_message": #{msg}, "stack_trace": #{stack}, "hash": #{h}, "is_framework": false, "runtime": #{runtime} }|]
          dbExec
            tr
            [sql| INSERT INTO apis.error_patterns (project_id, error_type, message, stacktrace, hash, runtime, first_trace_id, recent_trace_id, error_data, created_at, updated_at)
                  VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) |]
            ((testPid, ty, msg, stack, h, runtime, tidM, tidM, errData) PGS.:. (frozenTime, frozenTime))
          seedIssue tr (issueSeed Issues.RuntimeException h){title = ty <> " issue", service = svc, environment = env, payload = [aesonQQ|{ "error_type": #{ty}, "error_message": #{msg}, "stack_trace": #{stack}, "occurrence_count": 1, "first_seen": #{frozenTime}, "last_seen": #{frozenTime} }|]}
    java <- errorIssue "NullPointerException" "boom" "at com.example.MyClass.doWork(MyClass.java:25)\nat org.springframework.web.servlet.DispatcherServlet.doDispatch(DispatcherServlet.java:1067)" (Just "java") Nothing (Just "checkout") Nothing
    go <- errorIssue "*errors.errorString" "shipping quote failure" "" (Just "go") Nothing (Just "checkout") Nothing
    noTrace <- errorIssue "TypeError" "boom" "" Nothing Nothing (Just "checkout") (Just "production")

    -- The trace is deferred to its own fragment, which is time-budgeted.
    apiKey <- createTestAPIKey tr testPid "trace-key"
    let spanTrace = "5d0e0000000000000000000000000001"
    ingestSpanLinked tr apiKey spanTrace "5d0e000000000001" Nothing "GET /checkout" [] frozenTime
    traced <- errorIssue "SyntaxError" "JSON parse failed" "at parse (a.js:1)" Nothing (Just spanTrace) (Just "checkout") Nothing
    fmap fst . (.traceRef) <$> viewOf tr (IssuesPage.issueDetailGetH testPid traced (Just "true") Nothing Nothing Nothing Nothing Nothing) `shouldReturn` Just spanTrace
    let fetchTrace tr' t = call tr' $ Trace.traceH testPid t (Just frozenTime) Nothing Nothing (Just "true") Nothing
        starved = tr{trATCtx = (tr.trATCtx){config = (tr.trATCtx.config){traceViewTimeoutSecs = 0}}}
    fetchTrace tr spanTrace >>= \case Trace.TraceDetails{} -> pass; _ -> expectationFailure "default budget renders the trace"
    timedOut <- fetchTrace starved spanTrace
    missing <- fetchTrace tr "missing-trace"
    case (timedOut, missing) of
      (Trace.TraceDetailsUnavailable retry _ _ Trace.TraceTimedOut, Trace.TraceDetailsUnavailable _ _ _ Trace.TraceEmpty) -> retry `shouldSatisfy` T.isInfixOf ("/traces/" <> spanTrace)
      _ -> expectationFailure "expected timed-out and empty trace states"

    -- A query alert carries its own query and monitor, keyed by the bare monitor id.
    let storedQueryId = (Monitors.QueryMonitorId DataUUID.nil).toText
    alert <-
      seedIssue tr (issueSeed Issues.QueryAlert "alert-hash"){title = "checkout throughput dropped", service = Just "Monitoring", payload = [aesonQQ|{ "query_id": #{storedQueryId}, "query_name": "checkout throughput", "query_expression": "resource.service.name == \"checkout\" | summarize count(*) by bin_auto(timestamp)", "threshold_value": 5, "actual_value": 0, "threshold_type": "below", "triggered_at": #{frozenTime} }|]}

    -- A log pattern shows its pattern's live counts, not the counts frozen at detection.
    let detectedAt = addUTCTime (-86400) frozenTime
        pat = "kind;text-weak\8658rpc duration;badge-neutral\8658<*> min" :: Text
    dbExec tr [sql| INSERT INTO apis.log_patterns (project_id, log_pattern, pattern_hash, source_field, first_seen_at, last_seen_at, occurrence_count) VALUES (?, ?, 'live-pattern', 'summary', ?, ?, 92) |] (testPid, pat, detectedAt, addUTCTime (-120) frozenTime)
    logPattern <- seedIssue tr (issueSeed Issues.LogPattern "live-pattern"){service = Just "checkout", payload = AE.toJSON $ Issues.LogPatternData "live-pattern" pat Nothing Nothing (Just "checkout") "summary" detectedAt 2, at = detectedAt}
    ((.occurrenceCount) <$>) . (.patternM) <$> detailView tr logPattern `shouldReturn` Just (92 :: Int64)

    -- A span schema has no HTTP endpoint, so no trace may be looked up by placeholder method/path.
    let subject = ApiChanges.SpanSchema SchemaLearning.emptyScope{SchemaLearning.service = Just "checkout", SchemaLearning.spanName = Just "process-order"}
    placeholderId <- DataUUID.toText <$> UUID.nextRandom
    telemetryDbExec tr [sql| INSERT INTO otel_logs_and_spans (id, project_id, timestamp, start_time, date, attributes___http___request___method, attributes___url___path, context___trace_id, summary) VALUES (?, ?, ?, ?, ?, 'UNKNOWN', '/', 'placeholder-trace', ARRAY[]::text[]) |] (placeholderId, testPid, frozenTime, frozenTime, frozenTime)
    spanSchema <- seedIssue tr (issueSeed Issues.ApiChange "span-schema"){title = "Span schema changed", payload = [aesonQQ|{ "subject": #{subject}, "endpoint_method": "UNKNOWN", "endpoint_path": "/", "endpoint_host": "Unknown", "anomaly_hashes": [], "shape_changes": [], "format_changes": [], "new_fields": [], "deleted_fields": [], "modified_fields": [] }|]}
    (.traceRef) <$> detailView tr spanSchema `shouldReturn` Nothing

    pages <- forM [java, go, noTrace, traced, alert, logPattern, spanSchema] (detail tr)
    goldenHtml "issue-detail-types" $ traverse_ toHtml pages

    -- An API change stored before issues kept their source takes it from the learned schema.
    let source = SchemaLearning.emptyScope{SchemaLearning.service = Just "orders-api", SchemaLearning.method = Just "PATCH", SchemaLearning.urlPath = Just "/orders/{id}", SchemaLearning.host = Just "shop.example"}
    dbExec tr [sql| INSERT INTO apis.schema_template (template_hash, key_kind, fields) VALUES ('sourceless-template', 'http_endpoint', '{}') |] ()
    dbExec tr [sql| INSERT INTO apis.schema_catalog (project_id, key_kind, key_hash, template_hash, scope, first_seen, last_seen) VALUES (?, 'http_endpoint', 'sourceless', 'sourceless-template', ?, ?, ?) |] (testPid, Aeson source, frozenTime, frozenTime)
    void $ seedIssue tr (issueSeed Issues.ApiChange "sourceless"){payload = [aesonQQ|{ "endpoint_method": "UNKNOWN", "endpoint_path": "/", "endpoint_host": "Unknown", "anomaly_hashes": [], "shape_changes": [], "format_changes": [], "new_fields": [], "deleted_fields": [], "modified_fields": [] }|]}
    (renderT <$> (listHtml =<< list tr "Inbox" Nothing (Just "100") Nothing [] ["api_change"])) >>= (`shouldContainAll` ["shop.example"])

    forM_ ([("status_code;badge-4xx", Nothing, "ERROR"), ("status_code;badge-5xx", Nothing, "ERROR"), ("status;badge-error⇒ERROR", Nothing, "ERROR"), ("status_code;badge-5xx", Just "warning", "WARN"), ("plain message", Nothing, "Unknown")] :: [(Text, Maybe Text, Text)]) \(patternText, level, chip) -> do
      let hash = patternText <> fold level
      issue <- seedIssue tr (issueSeed Issues.LogPattern hash){payload = AE.toJSON $ Issues.LogPatternData hash patternText Nothing level Nothing "summary" detectedAt 1}
      html <- renderT <$> detail tr issue
      html `shouldSatisfy` T.isInfixOf (">" <> chip <> "</span>")
      BackgroundJobs.isIssueWorthy level patternText `shouldBe` (chip /= "Unknown")

  it "triage: ack, archive, priority, assign, resolve, spam, expiry, collaboration and saved views" \tr -> do
    [a, b] <- forM ([(0, "triage-a"), (60, "triage-b")] :: [(NominalDiffTime, Text)]) \(dt, h) -> seedIssue tr (issueSeed Issues.LogPattern h){title = "triage " <> h, at = addUTCTime dt frozenTime}
    member : _ <- runTestBg frozenTime tr (ProjectMembers.selectActiveProjectMembers testPid)
    let bulk action v ids = void $ call tr $ IssuesPage.issueBulkActionsPostH testPid action Nothing v IssuesPage.IssueBulk{itemId = (.toText) <$> ids}
        reload iid = runTestBg frozenTime tr (Issues.selectIssueById testPid iid) >>= maybe (fail "issue vanished") pure
        inTab tab iid = elem iid . map issueIdOf <$> listRows tr tab []

    bulk IssuesPage.BAAcknowledge Nothing [a]
    (,) <$> inTab "Inbox" a <*> inTab "Acknowledged" a `shouldReturn` (False, True)
    bulk IssuesPage.BAUnacknowledge Nothing [a]
    bulk IssuesPage.BAArchive Nothing [a]
    (,) <$> inTab "Inbox" a <*> inTab "Archived" a `shouldReturn` (False, True)
    bulk IssuesPage.BAUnarchive Nothing [a]
    inTab "Inbox" a `shouldReturn` True

    void $ call tr $ IssuesPage.triagePostH testPid a (IssuesPage.TriageForm (Just Issues.Warning) (Just member.userId.toText))
    ((.severity) &&& (.assigneeId)) <$> reload a `shouldReturn` (Issues.Warning, Just member.userId)
    bulk IssuesPage.BAPriority (Just "warning") [b]
    bulk IssuesPage.BAAssign (Just member.userId.toText) [b]
    ((.severity) &&& (.assigneeId)) <$> reload b `shouldReturn` (Issues.Warning, Just member.userId)
    listed <- listHtml =<< list tr "Inbox" (Just "-users_count") (Just "100") (Just "24h") [] []
    goldenHtml "issue-list-triaged" listed

    -- Timed archive expires; until-escalating wakes only on escalation.
    void $ call tr $ IssuesPage.archiveIssueGetH testPid a (Just (Issues.ArchiveFor 60))
    runTestBg frozenTime tr (Issues.expireArchives (addUTCTime 1800 frozenTime)) `shouldReturn` []
    runTestBg frozenTime tr (Issues.expireArchives (addUTCTime 7200 frozenTime)) `shouldReturn` [(testPid, a)]
    err <- seedIssue tr (issueSeed Issues.RuntimeException "triage-err")
    void $ call tr $ IssuesPage.archiveIssueGetH testPid err (Just Issues.ArchiveUntilEscalating)
    runTestBg frozenTime tr (Issues.expireArchives (addUTCTime 86400 frozenTime)) `shouldReturn` []
    runTestBg frozenTime tr (Issues.wakeOnEscalation testPid "triage-err") `shouldReturn` [err]

    -- Two acked recurrences of one signal expire into one open issue, not a failed sweep.
    void $ call tr $ IssuesPage.acknowledgeIssueGetH testPid True err (Just 1)
    again <- seedIssue tr (issueSeed Issues.RuntimeException "triage-err")
    void $ call tr $ IssuesPage.acknowledgeIssueGetH testPid True again (Just 1)
    expired <- map snd <$> runTestBg frozenTime tr (Issues.expireAcks (addUTCTime 120 frozenTime))
    length (filter (`elem` [err, again]) expired) `shouldBe` 1
    length . filter id <$> forM [err, again] (inTab "Inbox") `shouldReturn` 1

    bulk IssuesPage.BASpam Nothing [b]
    (,) <$> inTab "Inbox" b <*> inTab "Spam" b `shouldReturn` (False, True)
    bulk IssuesPage.BAUnspam Nothing [b]
    inTab "Spam" b `shouldReturn` False
    bulk IssuesPage.BAResolve Nothing [a, b]
    forM [a, b] (runTestBg frozenTime tr . Issues.selectLatestStateEvent) `shouldReturn` replicate 2 (Just Issues.IEResolved)

    -- Views are posted by the page once shown (GET would fire on hover), one per day; comments,
    -- links, acks and monitor recoveries share the timeline.
    replicateM_ 2 $ call tr $ IssuesPage.issueViewedPostH testPid a
    void $ call tr $ IssuesPage.commentPostH testPid a (IssuesPage.CommentForm "Rolled back the cart service")
    forM [IssuesPage.LinkForm "https://github.com/acme/shop/issues/42" (Just "Cart crash"), IssuesPage.LinkForm "javascript:alert(1)" Nothing] (fmap void . call tr . IssuesPage.linkPostH testPid a) `shouldReturn` [Right (), Left IssuesPage.NotAnHttpLink]
    void $ call tr $ IssuesPage.acknowledgeIssueGetH testPid True a Nothing
    Just slack <- pure $ Incidents.slackPayload $ AE.object ["text" AE..= ("checkout alert" :: Text)]
    forM_ [(frozenTime, Incidents.IncidentAlert), (addUTCTime 60 frozenTime, Incidents.IncidentRecovered)] \(observedAt, change) ->
      runTestBg frozenTime tr $ Incidents.recordIncidentEvent Incidents.IncidentUpdate{projectId = testPid, source = Incidents.IssueIncident a, observedAt, change, delivery = Incidents.PublishIncident, issueId = Just a, rootPayload = slack, replyPayload = slack, destinations = []}
    dbOne tr [sql| SELECT count(*)::int FROM apis.issue_activity_log WHERE issue_id = ? AND event = 'viewed' |] (Only a) `shouldReturn` (1 :: Int)
    activity <- call tr $ IssuesPage.issueActivityGetH testPid a Nothing Nothing
    renderT activity `shouldNotSatisfy` T.isInfixOf "javascript:alert"
    goldenHtml "issue-activity" activity

    let saved = map (.name) <$> runTestBg frozenTime tr (Issues.selectIssueViews testPid)
    void $ call tr $ IssuesPage.saveViewPostH testPid (IssuesPage.SaveViewForm "My errors" "filter=Inbox&sort=-created_at&period=24h&type=runtime_exception")
    saved `shouldReturn` ["My errors"]
    views <- forM [[], ["runtime_exception"]] \types -> listHtml =<< list tr "Inbox" Nothing Nothing (Just "24h") [] types
    goldenHtml "issue-list-saved-views" $ sequence_ views
    runTestBg frozenTime tr (Issues.selectIssueViews testPid) >>= traverse_ (call tr . IssuesPage.deleteViewPostH testPid . (.id))
    saved `shouldReturn` []

  it "httpRegressions_compareRatesAndLatencyWithoutCustomMonitors" \tr -> do
    key <- createTestAPIKey tr testPid "http"
    let traffic route ago total failures duration = forM_ ([1 .. total] :: [Int]) \i -> do
          tid <- T.replace "-" "" . DataUUID.toText <$> UUID.nextRandom
          let attrs = [mkAttr "http.route" route, mkAttr "http.request.method" "GET", mkAttr "http.response.status_code" (if i <= failures then "503" else "200")]
          ingestSpanReq tr
            . withSpanDuration duration
            $ mkSpanRequest tid (T.take 16 tid) Nothing ("GET " <> route) [] Nothing attrs (mkResource key []) (addUTCTime (-ago) frozenTime)
        detect = runTestBg frozenTime tr $ BackgroundJobs.detectPerformanceIssues testPid >> Issues.liveHighlights testPid
    traffic "/checkout" 5400 50 0 100_000_000
    traffic "/checkout" 600 50 15 600_000_000
    traffic "/stable" 5400 50 5 100_000_000
    traffic "/stable" 600 100 10 100_000_000
    traffic "/new" 600 50 50 900_000_000
    void $ eventually detect ((== 2) . length)
    highlights <- detect
    sort (map (.title) highlights) `shouldBe` ["5xx rate rose on test-service · GET /checkout", "p95 latency rose on test-service · GET /checkout"]

  -- Seeded through ingestion: CI's detectors read TimeFusion, which a Postgres INSERT never reaches.
  it "detectors open performance, frontend and feedback issues with their evidence" \tr -> do
    apiKey <- createTestAPIKey tr testPid "detector-key"
    let at = (`addUTCTime` frozenTime)
        span' (sid, parent, name, q, durNs, dt) = ingestSpanReq tr . withSpanDuration durNs $ mkSpanRequest "0e7f0000000000000000000000000001" sid parent name [] Nothing (mkAttr "db.system.name" "postgresql" : [mkAttr "db.query.text" q' | Just q' <- [q]]) (mkResource apiKey [mkAttr "service.name" "catalog"]) (at dt)
        click (name, sid, label, dt) = do
          spanId <- T.replace "-" "" . DataUUID.toText <$> UUID.nextRandom
          ingestSpanLinked tr apiKey spanId spanId Nothing name [("session.id", sid), ("page.url", if name == "dead_click" then "javascript:void(0)" else "https://shop.example.com/checkout"), ("monoscope.display.label", label), ("target.tag_name", "button"), ("target.id", "place-order")] (at dt)
        feedback tid msg = ingestSpanLinked tr apiKey tid tid Nothing "user.feedback" [("feedback.message", msg), ("feedback.contact_email", "ada@example.com"), ("user.name", "Ada"), ("url.full", "https://shop.example.com/cart")] (at (-60))
        detect job ty = runTestBg frozenTime tr (job testPid) >> issuesOfType tr ty :: IO [(Issues.IssueId, Text)]
    span' ("1", Nothing, "GET /products", Nothing, 900_000_000, -60)
    span' ("2", Just "1", "ProductController.index", Nothing, 800_000_000, -59)
    forM_ [1 .. 6 :: Integer] \i -> span' ("3" <> show i, Just "2", "SELECT reviews", Just ("SELECT * FROM reviews WHERE product_id = " <> show i), 20_000_000, fromIntegral (i - 58))
    span' ("4", Just "1", "SELECT promotions", Just "SELECT * FROM promotions WHERE active", 1_500_000_000, -40)
    -- 1.6 s end to end, but 1.5 s of it queued for a pool connection: not a slow query (#803).
    ingestSpanReq tr . withSpanDuration 1_600_000_000 $ mkSpanRequest "0e7f0000000000000000000000000001" "5" (Just "1") "SELECT sessions" [] Nothing [mkAttr "db.system.name" "postgresql", mkAttr "db.query.text" "SELECT * FROM sessions WHERE id = 1", mkAttr "db.client.connection.wait_time" "1.5"] (mkResource apiKey [mkAttr "service.name" "catalog"]) (at (-35))
    forM_ [0, 0.4, 0.9, 1.4] \dt -> click ("click", "sess-rage", "Place order", -120 + dt)
    click ("click", "sess-rage", "Continue shopping", -100)
    forM_ ([("sess-a", -90), ("sess-b", -80)] :: [(Text, NominalDiffTime)]) \(sid, dt) -> click ("dead_click", sid, "Apply coupon", dt)
    let tid = "fb000000000000000000000000000001"
    ingestSpanReq tr . withTraceId tid =<< createOtelTraceWithExceptionAtTime apiKey ([], [], []) "POST /cart" "CartError" "boom" "CartError: boom\n    at add (/app/src/cart.js:1:1)" (at (-70))
    feedback tid "The cart button does nothing"
    feedback "fb000000000000000000000000000002" "   "

    void $ eventually (detect BackgroundJobs.detectPerformanceIssues Issues.Performance) ((== 2) . length)
    void $ eventually (detect BackgroundJobs.detectFrontendIssues Issues.Frontend) ((== 2) . length)
    void $ eventually (detect BackgroundJobs.detectFeedback Issues.Feedback) (not . null)
    -- A second pass over the same window folds into the same issues.
    perf <- detect BackgroundJobs.detectPerformanceIssues Issues.Performance
    frontend <- detect BackgroundJobs.detectFrontendIssues Issues.Frontend
    fb <- detect BackgroundJobs.detectFeedback Issues.Feedback
    map (T.takeWhile (/= ':') . snd) perf `shouldBe` ["N+1 Query", "Slow DB Query"]
    map snd frontend `shouldBe` ["Dead Click: Apply coupon", "Rage Click: Place order"]
    map snd fb `shouldBe` ["Feedback: The cart button does nothing"]
    -- frontendIssue_nonWebPageUrl_isInert: the page address is telemetry, so it was linked whatever its scheme.
    deadClick <- foldMap renderT <$> forM (map fst $ take 1 frontend) (detail tr)
    (T.isInfixOf "javascript:void(0)" deadClick, T.isInfixOf "href=\"javascript:" deadClick) `shouldBe` (True, False)
    pages <- forM (map fst $ take 1 perf <> drop 1 frontend <> fb) (detail tr)
    goldenHtml "issue-detail-detected" $ traverse_ toHtml pages

  it "events: stepping, chosen event window, user journey and range-scoped log samples" \tr -> do
    apiKey <- createTestAPIKey tr testPid "step-key"
    let at = (`addUTCTime` frozenTime)
        (ta, tb, tc) = ("57e9000000000000000000000000000a", "57e9000000000000000000000000000b", "57e9000000000000000000000000000c") :: (Text, Text, Text)
        emit tid extra dt = ingestSpanReq tr . withTraceId tid =<< createOtelTraceWithExceptionAtTime apiKey (extra, [], []) "GET /step" "StepProbeError" "step probe" "StepProbeError: step probe\n    at step (/app/src/step.js:1:1)" (at dt)
    -- The oldest carries a replay session and a user, so it is the Recommended one.
    emit ta [("session.id", "sess-1"), ("user.id", "u-1")] (-600)
    emit tb [] (-300)
    emit tc [] 0
    drainExtractionWorker tr
    void $ runAllBackgroundJobs frozenTime tr.trATCtx
    pat <- runTestBg frozenTime tr (ErrorPatterns.getErrorPatterns testPid Nothing 500 0) >>= maybe (fail "no StepProbeError") pure . find ((== "StepProbeError") . (.errorType))
    iid <- (.id) <$> (runTestBg frozenTime tr (Issues.selectIssueByHash testPid pat.hash Issues.AnyIssue) >>= maybe (fail "no issue") pure)
    let step dir from = runTestBg frozenTime tr (EHasql.withHasqlTimefusion $ Telemetry.adjacentHashEvent testPid ("err:" <> pat.hash) dir from)
    mapM (uncurry step) [(Telemetry.Older, at 0), (Telemetry.Newer, at (-600)), (Telemetry.Older, at (-600)), (Telemetry.Recommended, at 1)]
      `shouldReturn` [Just (tb, at (-300)), Just (tb, at (-300)), Nothing, Just (ta, at (-600))]
    -- Past the oldest event the reader stays where they were.
    let stepTo dir ev =
          runAuthHandler tr (IssuesPage.issueStepGetH testPid iid (Just dir) (Just ev)) >>= \h -> case lookupResponseHeader @"Location" h of
            Header loc -> pure loc
            _ -> fail "no Location"
    void $ eventually (stepTo Telemetry.Older (IssuesPage.EventRef tc (at 0))) (T.isInfixOf tb)
    stepTo Telemetry.Older (IssuesPage.EventRef ta (at (-600))) >>= (`shouldSatisfy` \loc -> all (`T.isInfixOf` loc) [ta, "end=older"])
    stepTo Telemetry.Newer (IssuesPage.EventRef ta (at (-600))) >>= (`shouldNotSatisfy` T.isInfixOf "end=")
    -- issueStep_deadEndSaysSo: that click took 2s, changed nothing and said nothing.
    oldest <- renderT <$> call tr (IssuesPage.issueDetailGetH testPid iid Nothing Nothing Nothing Nothing (Just $ IssuesPage.EventRef ta (at (-600))) (Just Telemetry.Older))
    map (`T.isInfixOf` oldest) ["No earlier event in the day before this one", "step?dir=older", "step?dir=newer"] `shouldBe` [True, False, True]
    -- A triage edit must not move a chosen event's window off the event.
    dbExec tr [sql| UPDATE apis.issues SET updated_at=? WHERE id=? |] (at 86400, iid)
    chosen <- viewOf tr $ IssuesPage.issueDetailGetH testPid iid Nothing Nothing Nothing Nothing (Just $ IssuesPage.EventRef tb (at (-300))) Nothing
    (chosen.traceRef, chosen.tp.from, chosen.tp.to) `shouldBe` (Just (tb, at (-300)), Just "2024-12-31T21:55:00Z", Just "2025-01-01T01:55:00Z")
    -- issueActivity_timelineDoesNotWaitOnTheTrace: the journey reads the issue's trace, which took
    -- 42s on prod, and the comments and timeline sat behind it.
    page <- renderT <$> call tr (IssuesPage.issueDetailGetH testPid iid Nothing Nothing Nothing Nothing (Just $ IssuesPage.EventRef tb (at (-300))) Nothing)
    let tagWith marker = find (T.isInfixOf marker) (T.splitOn "<" page)
    (T.isInfixOf "trace_id" <$> tagWith "id=\"issue-activity\"", T.isInfixOf "trace_id" <$> tagWith "hx-select=\"#issue-journey\"") `shouldBe` (Just False, Just True)

    -- gRPC instrumentation emits a bare `message` event per RPC message; the journey skips them.
    let journeyTrace = "70a0000000000000000000000000000a"
        checkoutEvents = [mkSpanEvent "message" [("rpc.message.type", "SENT")] (at 0), mkSpanEvent "log" [("message", "checkout declined")] (at 0)]
    forM_ @[] [(-5, "a0", "page loaded", []), (-4, "b0", "cart opened", []), (-3, "c0", "shipping selected", []), (-2, "a1", "GET /cart", []), (-1, "a2", "cart item missing price", []), (0, "a3", "POST /checkout", checkoutEvents)] \(dt, sid, name, evs) ->
      ingestSpanReq tr $ mkSpanRequest journeyTrace sid Nothing name evs Nothing [] (mkResource apiKey []) (at dt)
    journey <- eventually (call tr (IssuesPage.issueActivityGetH testPid iid (Just journeyTrace) (Just frozenTime))) (T.isInfixOf "checkout declined" . renderT)
    goldenHtml "issue-journey" journey

    -- A log pattern's sample is the latest event inside the reader's range, or the stored snapshot.
    let selectedAt = at (-86400)
        iso = toText . formatTime defaultTimeLocale "%FT%TZ"
        window dt = (Just $ iso $ addUTCTime (-60) dt, Just $ iso $ addUTCTime 60 dt)
        sampleTrace = "5a0000000000000000000000000000aa"
    forM_ [(selectedAt, "selected occurrence" :: Text), (frozenTime, "outside occurrence")] \(t, message) -> do
      rowId <- DataUUID.toText <$> UUID.nextRandom
      telemetryDbExec tr [sql| INSERT INTO otel_logs_and_spans (id, project_id, timestamp, start_time, date, kind, hashes, summary, context___trace_id) VALUES (?, ?, ?, ?, ?, 'log', ARRAY['pat:sample-pattern'], ARRAY[?], ?) |] (rowId, testPid, t, t, t, message, sampleTrace)
    sampled <- seedIssue tr (issueSeed Issues.LogPattern "sample-pattern"){service = Just "checkout", payload = AE.toJSON $ Issues.LogPatternData "sample-pattern" "payment failed <*>" (Just "saved occurrence") Nothing (Just "checkout") "body" selectedAt 2, at = selectedAt}
    let sample pid (from, to) = call tr $ IssuesPage.issueSampleGetH pid sampled Nothing from to
    sample testPid (window selectedAt) >>= \case
      IssuesPage.IssueSample _ (Just "saved occurrence") (IssuesPage.SampleFound t summary (Just tr')) -> (t, summary, tr') `shouldBe` (selectedAt, V.singleton "selected occurrence", sampleTrace)
      _ -> expectationFailure "expected the in-range event"
    sample testPid (window $ at 3600) >>= \case
      IssuesPage.IssueSample _ (Just "saved occurrence") IssuesPage.SampleEmpty -> pass
      _ -> expectationFailure "expected an empty range with the stored snapshot"
    otherPid <- createTestProject tr "other"
    sample otherPid (window selectedAt) >>= \case
      IssuesPage.NoIssueSample -> pass
      _ -> expectationFailure "another project must not read this issue's sample"

  it "tenant isolation: ack cascade, archive, error groups, unmerge and AI chat stay in their project" \tr -> do
    let uid = (Servant.getResponse tr.trSessAndHeader).user.id
    otherPid <- createTestProject tr "other"
    let seed pid h = seedIssue tr (issueSeed Issues.RuntimeException h){pid}
    -- The cascade sweeps by hash prefix, including targets shorter than the indexed prefix, and
    -- reports every swept sibling so its timeline can say why it went quiet.
    parent <- seed testPid "casc-legacy-001"
    child <- seed testPid "casc-legacy-001:child"
    foreignChild <- seed otherPid "casc-legacy-001:child"
    sort <$> runTestBg frozenTime tr (Issues.ackCascade testPid uid Issues.AckIndefinite [parent]) `shouldReturn` sort [parent, child]
    short <- seed testPid "ab1"
    shortChild <- seed testPid "ab1cdef9999"
    void $ runTestBg frozenTime tr $ Issues.ackCascade testPid uid Issues.AckIndefinite [short]
    mapM (stamped tr "acknowledged_at") [child, foreignChild, shortChild] `shouldReturn` [True, False, True]

    -- A tampered bulk form naming another project's issue archives only the caller's.
    own <- seed testPid "arch-shared"
    theirs <- seed otherPid "arch-shared"
    void $ runTestBg frozenTime tr $ Issues.setArchiveState testPid [own, theirs] (Just (frozenTime, Issues.ArchiveIndefinite))
    mapM (stamped tr "archived_at") [own, theirs] `shouldReturn` [True, False]
    -- activityLogUnboundIssueId: the state change was scoped, its activity row was not, so acting
    -- on another project's issue id wrote this user into its audit log, timeline and Slack thread.
    void $ call tr $ IssuesPage.resolveIssueGetH testPid theirs
    void $ call tr $ IssuesPage.archiveIssueGetH testPid theirs Nothing
    void $ call tr $ IssuesPage.acknowledgeIssueGetH testPid False theirs Nothing
    for_ [IssuesPage.BAResolve, IssuesPage.BASpam] \a -> void $ call tr $ IssuesPage.issueBulkActionsPostH testPid a Nothing Nothing IssuesPage.IssueBulk{itemId = [theirs.toText]}
    void $ toBaseServantResponse tr $ ApiH.apiIssuesBulk ApiT.ApiKeyPrincipal testPid ApiT.BulkAction{ApiT.action = "archive", ApiT.ids = [theirs], ApiT.durationMinutes = Nothing, ApiT.reason = Nothing}
    dbOne tr [sql| SELECT count(*)::int FROM apis.issue_activity_log WHERE issue_id = ? |] (Only theirs) `shouldReturn` (0 :: Int)

    -- Error-group reads and unmerges are scoped to the caller's project.
    [canonical, member] <- replicateM 2 UUID.nextRandom
    let errData = [aesonQQ|{"when":"2026-01-01T00:00:00Z","error_type":"SecretTypeError","root_error_type":"SecretTypeError","message":"victim-only-message","root_error_message":"victim-only-message","stack_trace":"","hash":"group-authz","is_framework":false}|]
    dbExec tr [sql| INSERT INTO apis.error_patterns (id, project_id, hash, error_type, message, stacktrace, error_data) VALUES (?, ?, 'group-canonical', 'CanonicalType', 'canonical', '', ?) |] (canonical, otherPid, errData)
    dbExec tr [sql| INSERT INTO apis.error_patterns (id, project_id, hash, error_type, message, stacktrace, error_data, canonical_id, merge_override) VALUES (?, ?, 'group-authz', 'SecretTypeError', 'victim-only-message', '', ?, ?, FALSE) |] (member, otherPid, errData, canonical)
    call tr (IssuesPage.errorGroupMembersGetH testPid canonical) >>= (`shouldSatisfy` null) . (.members)
    void $ call tr $ IssuesPage.errorUnmergePostH testPid member
    dbOne tr [sql| SELECT merge_override FROM apis.error_patterns WHERE id=? |] (Only member) `shouldReturn` False

    assertNonMemberDenied tr otherPid $ IssuesPage.aiChatPostHWithTools Nothing otherPid parent (IssuesPage.AIChatForm "summarise this" Nothing)
    dbOne tr [sql| SELECT count(*)::int FROM apis.ai_chat_messages WHERE project_id=? |] (Only otherPid) `shouldReturn` (0 :: Int)

    -- Hover preloads every hx-get, so no issue mutation may be reachable by GET.
    let actions = renderT do IssuesPage.issueAcknowledgeButton testPid parent frozenTime Nothing; IssuesPage.issueArchiveButton testPid parent False
    (T.count "hx-post=" actions > 2, T.count "hx-get=" actions) `shouldBe` (True, 0)
    -- On a phone the buttons read only as icons; their labels stay visible at every width.
    actions `shouldNotSatisfy` T.isInfixOf "max-md:hidden"

  -- issueWrites_viewer_areRefused: archive/resolve, self-assign (which then unlocked resolving),
  -- subscription, unmerge, saved views and timeline entries were gated on membership alone.
  it "issueWrites_viewer_areRefused" \tr -> do
    let uid = (Servant.getResponse tr.trSessAndHeader).user.id
    pid <- createTestProject tr "viewer writes"
    iid <- seedIssue tr (issueSeed Issues.RuntimeException "viewer-writes"){pid}
    [canonical, member] <- replicateM 2 UUID.nextRandom
    let errData = [aesonQQ|{"when":"2026-01-01T00:00:00Z","error_type":"T","root_error_type":"T","message":"m","root_error_message":"m","stack_trace":"","hash":"viewer-member","is_framework":false}|]
    dbExec tr [sql| INSERT INTO apis.error_patterns (id, project_id, hash, error_type, message, stacktrace, error_data) VALUES (?, ?, 'viewer-canonical', 'T', 'm', '', ?) |] (canonical, pid, errData)
    dbExec tr [sql| INSERT INTO apis.error_patterns (id, project_id, hash, error_type, message, stacktrace, error_data, canonical_id, merge_override, subscribed) VALUES (?, ?, 'viewer-member', 'T', 'm', '', ?, ?, FALSE, TRUE) |] (member, pid, errData, canonical)
    vid <- dbOne @_ @DataUUID.UUID tr [sql| INSERT INTO apis.issue_views (project_id, name, query, created_by) VALUES (?, 'Shared', 'q', ?) RETURNING id |] (pid, uid)
    let snapshot =
          (,,,)
            <$> dbQuery @_ @(Bool, Bool) tr [sql| SELECT archived_at IS NOT NULL, acknowledged_at IS NOT NULL FROM apis.issues WHERE id = ? |] (Only iid)
            <*> dbQuery @_ @(Bool, Bool, Bool, Text) tr [sql| SELECT assignee_id IS NOT NULL, subscribed, merge_override, state::text FROM apis.error_patterns WHERE id = ? |] (Only member)
            <*> dbOne @_ @Int tr [sql| SELECT count(*)::int FROM apis.issue_views WHERE project_id = ? |] (Only pid)
            <*> dbOne @_ @Int tr [sql| SELECT count(*)::int FROM apis.issue_activity_log WHERE issue_id = ? AND event <> 'viewed' |] (Only iid)
    before <- snapshot
    setRole tr pid ProjectMembers.PView
    traverse
      (httpStatus tr)
      [ void $ IssuesPage.archiveIssueGetH pid iid (Just Issues.ArchiveIndefinite)
      , void $ IssuesPage.resolveIssueGetH pid iid
      , void $ IssuesPage.assignErrorPostH pid member (IssuesPage.AssignErrorForm (Just uid.toText))
      , void $ IssuesPage.errorSubscriptionPostH pid member (IssuesPage.ErrorSubscriptionForm (Just 0))
      , void $ IssuesPage.errorUnmergePostH pid member
      , void $ IssuesPage.saveViewPostH pid (IssuesPage.SaveViewForm "Mine" "q")
      , void $ IssuesPage.deleteViewPostH pid vid
      , void $ IssuesPage.commentPostH pid iid (IssuesPage.CommentForm "viewer note")
      , void $ IssuesPage.ticketPostH pid iid
      , void $ IssuesPage.linkPostH pid iid (IssuesPage.LinkForm "https://github.com/acme/shop/issues/1" Nothing)
      ]
      `shouldReturn` replicate 10 403
    -- Unassigned, the viewer's resolve is refused by the assignee rule.
    void $ httpStatus tr (void $ IssuesPage.resolveErrorPostH pid member False)
    call tr (IssuesPage.reopenErrorPostH pid member) <&> void >>= (`shouldBe` Left IssuesPage.ResolveDenied)
    snapshot `shouldReturn` before
    -- Recording that the viewer opened the issue is a read, not a write.
    httpStatus tr (void $ IssuesPage.issueViewedPostH pid iid) `shouldReturn` 200

  it "the test clock drives auto-resolve stamps, the 24h window and scoped lists" \tr -> do
    let errHash = "auto-resolve-hash" :: Text
    dbExec tr [sql| INSERT INTO apis.error_patterns (project_id, error_type, message, stacktrace, hash, state, created_at, updated_at) VALUES (?, 'TestError', 'm', 's', ?, 'new', ?, ?) |] (testPid, errHash, frozenTime, frozenTime)
    resolved <- seedIssue tr (issueSeed Issues.RuntimeException errHash)
    advanceDays tr 5
    expected <- getTestTime tr.trTestClock
    runHasqlEffect tr $ EHasql.interpExecute_ [HI.sql| UPDATE apis.error_patterns SET state = 'resolved' WHERE project_id = #{testPid} AND hash = #{errHash} |]
    dbQuery tr [sql| SELECT created_at FROM apis.issue_activity_log WHERE issue_id = ? AND event = 'auto_resolved' |] (Only resolved) `shouldReturn` [Only expected]

    -- resolvedError_canBeReopened: a mistaken resolve had no undo. Reopening twice records it once, and an
    -- open error is left as it is.
    errId <- dbOne @_ @DataUUID.UUID tr [sql| UPDATE apis.error_patterns SET resolved_in_release = '1.0', error_data = ? WHERE hash = ? RETURNING id |] ([aesonQQ|{"when":"2026-01-01T00:00:00Z","error_type":"T","root_error_type":"T","message":"m","root_error_message":"m","stack_trace":"","hash":"auto-resolve-hash","is_framework":false}|], errHash)
    let reopen = either (fail . show) (pure . renderT) =<< call tr (IssuesPage.reopenErrorPostH testPid errId)
        stored = dbQuery @_ @(Text, Maybe Text, Bool) tr [sql| SELECT state::text, resolved_in_release, resolved_at IS NULL FROM apis.error_patterns WHERE id = ? |] (Only errId)
    control <- reopen
    control `shouldSatisfy` T.isInfixOf "Resolve issue"
    void reopen
    stored `shouldReturn` [("ongoing", Nothing, True)]
    dbOne @_ @Int tr [sql| SELECT count(*)::int FROM apis.issue_activity_log WHERE issue_id = ? AND event = 'reopened' |] (Only resolved) `shouldReturn` 1
    dbExec tr [sql| UPDATE apis.error_patterns SET state = 'regressed' WHERE id = ? |] (Only errId)
    void reopen
    stored `shouldReturn` [("regressed", Nothing, True)]
    dbExec tr [sql| UPDATE apis.error_patterns SET state = 'resolved' WHERE id = ? |] (Only errId)

    recent <- seedIssue tr (issueSeed Issues.RuntimeException "window-target"){at = expected}
    let window = map (\r -> (r.base.id, V.sum r.activityBuckets)) . fst <$> runHasqlEffect tr (Issues.selectIssues testPid Issues.PIssueL Issues.defIssueFilters{Issues.period = "24h", Issues.limit = 100})
    advanceHours tr 23
    find ((== recent) . fst) <$> window >>= (`shouldSatisfy` isJust)
    advanceHours tr 2
    find ((== recent) . fst) <$> window >>= (`shouldSatisfy` maybe True ((== 0) . snd))

    [prod, _, _] <- forM ([("scope-checkout", "production"), ("scope-catalog", "production"), ("scope-checkout", "staging")] :: [(Text, Text)]) \(svc, env) ->
      seedIssue tr (issueSeed Issues.RuntimeException (svc <> "-" <> env)){service = Just svc, environment = Just env}
    map (.id)
      . fst
      <$> runHasqlEffect tr (Issues.selectIssues testPid Issues.PIssue Issues.defIssueFilters{Issues.service = Just "scope-checkout", Issues.environment = Just "production", Issues.limit = 100})
      `shouldReturn` [prod]
    let scoped = tr{trSessAndHeader = (\s -> s{Projects.service = Just "scope-checkout", Projects.environment = Just "production"}) <$> tr.trSessAndHeader}
    list scoped "Inbox" Nothing (Just "100") (Just "24h") ["scope-catalog"] [] >>= rowsOf >>= (`shouldSatisfy` V.null)
  where
    isoNow = toText $ formatTime defaultTimeLocale "%FT%T%QZ" frozenTime
    encMsg = toStrict . AE.encode . Unsafe.fromJust . convert
    -- msg1 at another path with another request body.
    apiMsg path body = case testRequestMsgs.reqMsg1 isoNow of
      AE.Object o -> AE.Object $ KM.fromList [("raw_url", AE.String path), ("url_path", AE.String path), ("request_body", AE.String body)] <> o
      v -> v
    runAnomalyJobs tr = void $ runBackgroundJobsWhere frozenTime tr.trATCtx \case
      BackgroundJobs.NewAnomaly{} -> True
      _ -> False
    apiChangeIds tr = map fromOnly <$> dbQuery tr [sql| SELECT id FROM apis.issues WHERE project_id=? AND issue_type='api_change' ORDER BY created_at |] (Only testPid)
    issuesOfType tr ty = dbQuery @_ @(Issues.IssueId, Text) tr [sql| SELECT id, title FROM apis.issues WHERE project_id = ? AND issue_type = ? ORDER BY title |] (testPid, ty)
    inner = fmap \(PageCtx _ x) -> x
    detail tr iid = inner $ call tr $ IssuesPage.issueDetailGetH testPid iid Nothing Nothing Nothing Nothing Nothing Nothing
    detailView tr = found . detail tr
    viewOf tr = found . inner . call tr
    found act =
      act >>= \case
        IssuesPage.IssueFound v -> pure v
        IssuesPage.IssueNotFound _ -> fail "issue not found"
    rowsOf = fmap (\(PageCtx _ t) -> t.rows) . tablePage
    -- The category and saved-view menus live in the shell's nav tabs, beside the table.
    listHtml = fmap (\(PageCtx bw t) -> sequence_ bw.navTabs >> toHtml t) . tablePage
    list tr tab sortM perPage period services types = call tr $ IssuesPage.issueListGetH testPid (Just tab) sortM Nothing Nothing perPage Nothing period services types
    listRows tr tab types = V.toList <$> (rowsOf =<< list tr tab Nothing (Just "100") Nothing [] types)
    stamped tr col iid = dbOne @_ @Bool tr ("SELECT " <> col <> " IS NOT NULL FROM apis.issues WHERE id=?") (Only iid)
    issueIdOf (IssuesPage.IssueVM _ i) = i.base.id
