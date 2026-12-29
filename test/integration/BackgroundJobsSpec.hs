-- | Scheduled work end to end: daily/weekly system reports (evidence, links, emails, the live
-- preview) → error alerts (sweep, toggles, acknowledgement, subscriptions, endpoint gate) →
-- the hourly notification budget and its digest → retention expiry → dashboard auto-provision
-- → the daily scheduler that seeds every per-project job, ReportUsage included.
module BackgroundJobsSpec (spec) where

import BackgroundJobs qualified
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (isEmptyMVar)
import Control.Concurrent.STM (check)
import Control.Exception (ErrorCall (..), MaskingState (Unmasked), bracket_, getMaskingState, throwIO, uninterruptibleMask_)
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Notify (DiscordData (..), EmailData (..), Notification (..), SlackData (..))
import Data.Effectful.Wreq (runHTTPRecord)
import Data.HashMap.Strict qualified as HM
import Data.Pool (withResource)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUIDV4
import Data.Vector qualified as V
import Database.PostgreSQL.Simple qualified as PGS
import Database.PostgreSQL.Simple.Notification qualified as PGN
import Effectful (runEff)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Ki qualified
import Log (LogLevel (..))
import Models.Apis.ErrorPatterns qualified as ErrorPatterns
import Models.Apis.Issues qualified as Issues
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.Telemetry qualified as Telemetry
import OddJobs.Job qualified as OddJobs
import OddJobs.Types (pgEventName)
import OpenTelemetry.Instrumentation.Hasql qualified as OHasql
import Pages.BodyWrapper (PageCtx (..))
import Pages.Projects qualified as ProjectPages
import Pkg.DeriveUtils (mkHasqlPool)
import Pkg.ExtractionWorker qualified as ExtractionWorker
import Pkg.TestUtils
import Servant qualified
import System.Config qualified as Config
import System.Environment (setEnv, unsetEnv)
import System.Posix.Signals (Handler (Ignore), installHandler, raiseSignal, sigINT, sigTERM)
import System.Server qualified as Server
import System.Timeout qualified as Timeout
import UnliftIO.Async (cancel, wait, withAsync)
import UnliftIO.Exception (bracket, finally, tryAny)


spec :: Spec
spec = around withTestResources do
  it "queuePoll_claimsOneRunnableJobPerAttempt" \tr -> do
    dbExec tr [sql|UPDATE background_jobs SET run_at = clock_timestamp() + interval '1 day'|] ()
    threads <- newIORef mempty
    let configured = BackgroundJobs.jobsWorkerConfig tr.trLogger tr.trATCtx tr.trTracerProvider Nothing
        attempts = dbOne @_ @Int tr [sql|SELECT COALESCE(sum(attempts), 0) FROM background_jobs|] ()
    for_ [0, 30] \deadline -> do
      BackgroundJobs.enqueueJobs tr.trATCtx [BackgroundJobs.DailyJob, BackgroundJobs.QueryMonitorsCheck, BackgroundJobs.DailyJob]
      dbExec tr [sql|UPDATE background_jobs SET status = 'retry', attempts = 9, run_at = clock_timestamp() - interval '1 second' WHERE id = (SELECT min(id) FROM background_jobs WHERE status = 'queued' AND run_at <= clock_timestamp())|] ()
      let worker = configured{OddJobs.cfgDefaultJobTimeout = deadline, OddJobs.cfgJobRunner = const pass, OddJobs.cfgImmediateJobDeletion = const $ pure False, OddJobs.cfgLogger = \_ _ -> pass}
      replicateM_ 3 do
        before <- attempts
        started <- runReaderT (OddJobs.pollRunJob "single-claim-regression" Nothing) $ OddJobs.RunnerEnv worker threads
        attempt <- maybe (fail "expected a runnable job") pure started
        outcome <- tryAny $ wait attempt
        when (deadline /= 0) $ outcome `shouldSatisfy` isRight
        attempts `shouldReturn` before + 1

  it "longQueue_doesNotReclaimAnActiveFixAfterOneHour" \tr -> do
    dbExec tr "DELETE FROM background_jobs_long" ()
    dbExec tr "INSERT INTO background_jobs_long (run_at, status, payload, locked_at, locked_by) VALUES (now() - interval '75 minutes', 'locked', '{}', now() - interval '75 minutes', 'busy')" ()
    threads <- newIORef mempty
    let config = BackgroundJobs.longJobsConfig $ BackgroundJobs.jobsWorkerConfig tr.trLogger tr.trATCtx tr.trTracerProvider Nothing
        worker = config{OddJobs.cfgJobRunner = const pass}
    started <- runReaderT (OddJobs.pollRunJob "other" Nothing) $ OddJobs.RunnerEnv worker threads
    traverse wait started `shouldReturn` Nothing

  it "extractionDrain_finishesBeforeTheServerCancelsWorkers" \_ -> do
    events <- newIORef ([] :: [Text])
    entered <- newEmptyMVar
    blocked <- newEmptyMVar
    let record event = atomicModifyIORef' events \xs -> (xs <> [event], ())
    bracket
      (forM [sigINT, sigTERM] \signal -> (signal,) <$> installHandler signal Ignore Nothing)
      (traverse_ \(signal, previous) -> void $ installHandler signal previous Nothing)
      \_ ->
        Server.awaitShutdown
          (\_ _ -> pass)
          False
          Server.ShutdownPlan
            { services = [takeMVar entered]
            , workers = [(putMVar entered () >> takeMVar blocked) `finally` record "worker stopped"]
            , drainWorkers = record "drain finished"
            }
    readIORef events `shouldReturn` ["drain finished", "worker stopped"]

  it "serverShutdown_sigtermIsRoutineNotAttention" \_ -> do
    logged <- newIORef ([] :: [(LogLevel, Text)])
    Server.awaitShutdown
      (\level msg -> modifyIORef' logged (<> [(level, msg)]))
      False
      Server.ShutdownPlan{services = [raiseSignal sigTERM >> forever (threadDelay maxBound)], workers = [], drainWorkers = pass}
    readIORef logged `shouldReturn` [(LogInfo, "SIGINT/SIGTERM received; shutting down")]

  it "serverStartup_failureRetiresAlreadyStartedWorkers" \_ -> do
    release <- newEmptyMVar
    escaped <- newEmptyMVar
    outcome <-
      tryAny
        $ Server.awaitShutdown
          (\_ _ -> pass)
          False
          Server.ShutdownPlan
            { workers = [takeMVar release >> putMVar escaped ()]
            , services = error "startup configuration failed"
            , drainWorkers = pass
            }
    outcome `shouldSatisfy` isLeft
    putMVar release ()
    Timeout.timeout 100_000 (takeMVar escaped) `shouldReturn` Nothing

  it "serverStartup_cancellationReapsUnmaskedChildren" \_ -> do
    entered <- newEmptyMVar
    stopped <- newEmptyMVar
    blocked <- newEmptyMVar
    let plan =
          Server.ShutdownPlan
            { workers = [(getMaskingState >>= putMVar entered >> takeMVar blocked) `finally` putMVar stopped ()]
            , services = []
            , drainWorkers = pass
            }
    Timeout.timeout
      5_000_000
      ( withAsync (Server.awaitShutdown (\_ _ -> pass) False plan) \server -> do
          takeMVar entered `shouldReturn` Unmasked
          cancel server
          takeMVar stopped
      )
      `shouldReturn` Just ()

  it "serverShutdown_deadlineDoesNotWaitForUninterruptibleWorkers" \_ -> do
    entered <- newEmptyMVar
    release <- newEmptyMVar
    outcome <- withAsync (uninterruptibleMask_ $ putMVar entered () >> takeMVar release) \worker -> do
      takeMVar entered
      withAsync (Server.cancelAllConcurrently 10_000 [worker]) \shutdown ->
        Timeout.timeout 1_000_000 (wait shutdown) `finally` putMVar release ()
    outcome `shouldBe` Just ()

  it "extractionDrain_waitsForADequeuedBatchToFinish" \tr -> do
    worker <- ExtractionWorker.initWorkerState 1 8
    cache <- runTestBgNoReset tr $ Projects.projectCacheById False testPid
    let batch = ExtractionWorker.ExtractionBatch{projectId = testPid, projectCache = cache, spans = V.singleton (), spanIds = V.singleton "span", traceIds = V.singleton "trace", batchMinTs = frozenTime, batchMaxTs = frozenTime}
    shard <- maybe (fail "missing extraction shard") pure (worker.shards V.!? 0)
    atomically $ writeTVar worker.lifecycle ExtractionWorker.Accepting
    atomically (ExtractionWorker.submitBatch worker batch) `shouldReturn` True
    entered <- newEmptyMVar
    release <- newEmptyMVar
    Timeout.timeout
      5_000_000
      ( Ki.scoped \scope -> do
          void $ Ki.fork scope $ ExtractionWorker.runShardWorker (const pass) (\_ _ -> putMVar entered () >> takeMVar release) shard
          takeMVar entered
          atomically (ExtractionWorker.allQueuesDrained worker) `shouldReturn` False
          putMVar release ()
          eventually (atomically $ ExtractionWorker.allQueuesDrained worker) id `shouldReturn` True
      )
      `shouldReturn` Just ()

  it "extractionDrain_releasesFailedAndCancelledClaims" \_ -> do
    worker <- ExtractionWorker.initWorkerState @() 1 8
    shard <- maybe (fail "missing extraction shard") pure (worker.shards V.!? 0)
    failed <- newEmptyMVar
    entered <- newEmptyMVar
    blocked <- newEmptyMVar
    atomically (ExtractionWorker.enqueueWork shard.rehydrationQ (throwIO $ ErrorCall "rehydration failed")) `shouldReturn` True
    Timeout.timeout
      5_000_000
      ( Ki.scoped \scope -> do
          void $ Ki.fork scope $ ExtractionWorker.runRehydrationWorker (const $ putMVar failed ()) shard
          takeMVar failed
          eventually (atomically $ ExtractionWorker.allQueuesDrained worker) id `shouldReturn` True
          atomically (ExtractionWorker.enqueueWork shard.rehydrationQ (putMVar entered () >> takeMVar blocked)) `shouldReturn` True
          takeMVar entered
          atomically (ExtractionWorker.allQueuesDrained worker) `shouldReturn` False
      )
      `shouldReturn` Just ()
    atomically (ExtractionWorker.allQueuesDrained worker) `shouldReturn` True

  it "extractionDrain_keepsPeriodicFlushesNonblockingAndForcesTheFinalBuffers" \_ -> do
    worker <- ExtractionWorker.initWorkerState @() 1 8
    shard <- maybe (fail "missing extraction shard") pure (worker.shards V.!? 0)
    let span' = ExtractionWorker.BufferedSpan{eventId = testPid.toText, spanCtxId = "0000000000000001", traceId = "00000000000000000000000000000001", timestamp = frozenTime, summary = "queued span", isError = False}
        task pid = ExtractionWorker.DrainFlushTask{projectId = pid, serviceName = "queued", spans = [span'], flushedAt = frozenTime}
    for_ [1 .. 32] \n -> atomically (ExtractionWorker.enqueueWork shard.drainFlushQ (task $ UUIDId $ UUID.fromWords 1 2 3 n)) `shouldReturn` True
    let refill = ExtractionWorker.appendBufferedSpans shard testPid 100 frozenTime worker.droppedFlushTasks [("service-" <> show n, span') | n <- [1 :: Int .. 40]]
    refill
    atomically $ writeTVar worker.lifecycle ExtractionWorker.Draining
    Timeout.timeout 5_000_000 (ExtractionWorker.collectAgedFlushes worker 0 frozenTime) `shouldReturn` Just ()
    refill
    processed <- newTVarIO (0 :: Int)
    Timeout.timeout
      5_000_000
      ( Ki.scoped \scope -> do
          flusher <- Ki.fork scope $ ExtractionWorker.forceFlushAllBuffers worker frozenTime
          void $ Ki.fork scope $ forever $ ExtractionWorker.withNextWork shard.drainFlushQ \_ -> atomically $ modifyTVar' processed (+ 1)
          atomically $ Ki.await flusher
          atomically $ ExtractionWorker.allQueuesDrained worker >>= check
      )
      `shouldReturn` Just ()
    readTVarIO processed `shouldReturn` 72
    readIORef worker.droppedFlushTasks `shouldReturn` 40
    HM.null <$> readIORef shard.drainBuffers `shouldReturn` True

  -- extractionQueue_twoBusyProjects_refuseAThird: each could hold half the queue, so two filled it.
  it "extraction queues keep room for a project holding nothing, and one project may hold half" \_ -> do
    worker <- ExtractionWorker.initWorkerState @() 1 8
    shard <- maybe (fail "missing extraction shard") pure (worker.shards V.!? 0)
    let pid = UUIDId . UUID.fromWords 1 2 3
        offer p = atomically $ ExtractionWorker.enqueueWork shard.drainFlushQ ExtractionWorker.DrainFlushTask{projectId = p, serviceName = "s", spans = [], flushedAt = frozenTime}
    replicateM 17 (offer $ pid 1) `shouldReturn` (replicate 16 True <> [False])
    replicateM_ 16 $ offer $ pid 2
    offer (pid 3) `shouldReturn` True

  -- drainBuffers_futureTimestamps_escapeTheBound: a buffer aged from its spans' own times, and the bound gave up at
  -- the first refused flush, so spans dated ahead stayed in memory.
  it "drain buffers age from arrival, and the span bound holds while the flush queue is full" \_ -> do
    worker <- ExtractionWorker.initWorkerState @() 1 8
    shard <- maybe (fail "missing extraction shard") pure (worker.shards V.!? 0)
    let ahead = ExtractionWorker.BufferedSpan{eventId = "e", spanCtxId = "s", traceId = "t", timestamp = addUTCTime 3600 frozenTime, summary = "ahead", isError = False}
        buffer pid n = ExtractionWorker.appendBufferedSpans shard pid 1000 frozenTime worker.droppedFlushTasks [("service-" <> show i, ahead) | i <- [1 .. n :: Int]]
        held = sum . map (.spanCount) . HM.elems <$> readIORef shard.drainBuffers
    buffer testPid 1
    ExtractionWorker.collectAgedFlushes worker 60 (addUTCTime 120 frozenTime)
    held `shouldReturn` 0
    buffer testPid 40
    ExtractionWorker.enforceBufferBound worker 10 frozenTime
    held `shouldReturn` 10
    readIORef worker.droppedFlushTasks >>= (`shouldSatisfy` (> 0))

  -- restartedWorker_releasesItsOwnLocks (2026-11-27): a restarted worker keeps its odd-jobs name, and its jobs
  -- from before the restart stayed locked for the job timeout, stalling every review waiting on them.
  -- restartedWorker_releasesItsReviewLeases (2026-11-28): the reviews it was running kept their thread leases for
  -- 50 minutes, and the project's two-review cap held every other review of the project queued behind them.
  it "a restarted worker requeues the long jobs and review leases it held, and leaves other workers' alone" \tr -> do
    name <- BackgroundJobs.jobRunnerName
    dbExec tr "DELETE FROM background_jobs_long" ()
    for_ [name, "another-host:1"] \owner -> dbExec tr "INSERT INTO background_jobs_long (run_at, status, payload, locked_at, locked_by) VALUES (now(), 'locked', '{}', now(), ?)" (Only owner)
    for_ (zip [1 :: Int ..] ["this-node", "another-node" :: Text]) \(number, node) ->
      dbExec tr "INSERT INTO projects.pr_review_threads (project_id, owner, repo, number, latest_revision, event_at, lease_owner, lease_token, lease_node, lease_until) VALUES (?, 'stale', 'lease', ?, 'r', now(), gen_random_uuid(), gen_random_uuid(), ?, now() + interval '50 minutes')" (testPid, number, node)
    BackgroundJobs.releaseStaleLocks tr.trATCtx.jobsPool "this-node" `shouldReturn` 1
    dbQuery tr "SELECT locked_by, status FROM background_jobs_long ORDER BY id" () `shouldReturn` [(Nothing, "queued" :: Text), (Just "another-host:1", "locked")]
    dbQuery tr "SELECT lease_node, lease_owner IS NOT NULL, lease_token IS NOT NULL, lease_until IS NOT NULL FROM projects.pr_review_threads WHERE owner = 'stale' ORDER BY number" () `shouldReturn` [("this-node" :: Text, False, False, False), ("another-node", True, True, True)]
  it "error alerts: orphan sweep, settings toggle, acknowledgement window, aged subscription, one fingerprint, endpoint gate" \tr -> do
    seedSlackChannel tr
    saveAlertToggle tr (\form v -> form{ProjectPages.errorAlerts = v}) True
    apiKey <- createTestAPIKey tr testPid "notif-key"
    -- 3h back, so processOneMinuteErrors's 15-minute inline notify window misses it.
    ingestTraceWithException tr apiKey "GET /a" "TypeError" "x is undefined" "TypeError: x is undefined\n    at f (/a.js:1:1)" (addUTCTime (-3 * 3600) frozenTime)
    drainExtractionWorker tr
    void $ runAllBackgroundJobs frozenTime tr.trATCtx
    let clearNotified = dbExec tr [sql|UPDATE apis.error_patterns SET last_notified_at = NULL WHERE project_id = ?|] (Only testPid)
        sweep = clearNotified >> fst <$> captureNotifs tr (BackgroundJobs.sweepErrorSubscriptions testPid)
        delivered = sort . map (\case EmailNotification e -> e.receiver; SlackNotification{} -> "slack"; n -> show n) <$> sweep
        -- The incident is already open, so Slack gets a thread reply and its root edit, in one run.
        -- droppedRecipient_stillGotErrorEmails: test@monoscope.tech is a member off the recipient list, and was mailed anyway.
        alerted = delivered `shouldReturn` ["hello@monoscope.tech", "slack", "slack"]
    -- The orphan state seen in prod (last_notified_at NULL) is swept, and stamped so the next tick doesn't double-fire.
    alerted
    dbOne @_ @Int tr [sql|SELECT COUNT(*)::INT FROM apis.error_patterns WHERE project_id = ? AND last_notified_at IS NOT NULL|] (Only testPid) `shouldReturn` 1
    saveAlertToggle tr (\form v -> form{ProjectPages.errorAlerts = v}) False
    sweep `shouldReturn` []
    saveAlertToggle tr (\form v -> form{ProjectPages.errorAlerts = v}) True
    -- A re-sweep at the same instant is the same incident event, so nothing new is sent.
    -- (A one-delivery-per-tick worker used to leak the first alert's root edit into this sweep.)
    delivered `shouldReturn` []

    -- An acknowledgement silences the issue for exactly its window, then hands it back with a trail.
    issueId <- dbOne @_ @Issues.IssueId tr [sql|SELECT id FROM apis.issues WHERE project_id = ? AND issue_type = 'runtime_exception'|] (Only testPid)
    let uid = (Servant.getResponse tr.trSessAndHeader).user.id
    runTestBg frozenTime tr $ void $ Issues.setAckState testPid [issueId] $ Just Issues.AckSet{at = frozenTime, by = Just uid, window = Issues.AckFor 60}
    sweep `shouldReturn` []
    advanceMinutes tr 61
    alerted
    runTestBgNoReset tr $ BackgroundJobs.expireLapsedAcks >> BackgroundJobs.runSlackIncidentDeliveries
    dbQuery tr [sql|SELECT i.acknowledged_at IS NULL, EXISTS (SELECT 1 FROM apis.issue_activity_log a WHERE a.issue_id = i.id AND a.event = 'ack_expired') FROM apis.issues i WHERE i.id = ?|] (Only issueId)
      `shouldReturn` [(True, True)]

    -- "Notify every N" died once its pattern was a day old: project selection bounded every row by created_at.
    -- created_at is compared against SQL now(), the cadence against the app clock.
    -- A minute past the alert above: the same instant would be the same incident event.
    let later = addUTCTime 3720 frozenTime
    dbExec tr [sql|UPDATE apis.error_patterns SET created_at = now() - interval '3 days', subscribed = TRUE, notify_every_minutes = 30, last_notified_at = ? WHERE project_id = ?|] (addUTCTime (-3600) later, testPid)
    (subscribed, _) <- runTestBackgroundWithNotifications later tr.trLogger tr.trATCtx $ BackgroundJobs.runNotificationSweep later
    -- The reminder's thread reply and its root edit.
    [sd.threadTs | SlackNotification sd <- subscribed] `shouldSatisfy` \ts -> length ts == 2 && length (filter isJust ts) == 1
    let mailed ns = [e.receiver | EmailNotification e <- ns]
    mailed subscribed `shouldBe` ["hello@monoscope.tech"]

    -- Unsubscribed reminders for a recurring error decay: daily in its first week, weekly after, never past 30 days.
    -- errorReminders_mailedEachTime: they outnumbered new-error alerts, 250 to 228 in two weeks (2026-12-26). Slack
    -- hears of each; email lists the error once in the daily digest.
    hash <- dbOne @_ @Text tr [sql|SELECT target_hash FROM apis.issues WHERE id = ?|] (Only issueId)
    let remindAt t (ageDays, sinceHours) = do
          dbExec tr [sql|UPDATE apis.error_patterns SET subscribed = FALSE, state = 'ongoing', created_at = ?, last_notified_at = ? WHERE project_id = ? AND hash = ?|] (addUTCTime (-(ageDays * 86400)) t, addUTCTime (-(sinceHours * 3600)) t, testPid, hash)
          dbExec tr [sql|INSERT INTO apis.error_hourly_stats (project_id, error_id, hour_bucket, event_count, user_count) SELECT project_id, id, date_trunc('hour', ?::timestamptz), 1, 1 FROM apis.error_patterns WHERE project_id = ? AND hash = ? ON CONFLICT DO NOTHING|] (t, testPid, hash)
          (sent, ()) <- runTestBackgroundWithNotifications t tr.trLogger tr.trATCtx (BackgroundJobs.notifyErrorSubscriptions testPid (V.singleton hash))
          (,mailed sent,not $ null [() | SlackNotification _ <- sent]) . (== Just t) <$> dbOne @_ @(Maybe UTCTime) tr [sql|SELECT last_notified_at FROM apis.error_patterns WHERE project_id = ? AND hash = ?|] (testPid, hash)
    zipWithM remindAt [addUTCTime (fromIntegral h * 3600) later | h <- [2 :: Int ..]] [(3, 25), (10, 25), (10, 169), (31, 169)] `shouldReturn` [(True, [], True), (False, [], False), (True, [], True), (False, [], False)]
    title <- dbOne @_ @Text tr [sql|SELECT title FROM apis.issues WHERE id = ?|] (Only issueId)
    let digestAt = addUTCTime (30 * 3600) later
    (digest, ()) <- runTestBackgroundWithNotifications digestAt tr.trLogger tr.trATCtx $ BackgroundJobs.runNotificationDigest digestAt
    [(e.receiver, T.count ("Still firing: " <> title) e.htmlBody) | EmailNotification e <- digest] `shouldBe` [("hello@monoscope.tech", 1)]
    [() | SlackNotification _ <- digest] `shouldBe` []

    -- One Warp transport error from different stacks groups to one pattern.
    let warp = "Warp: Client closed connection prematurely"
    ingestTraceWithException tr apiKey "GET /route-a" "InvalidRequest" warp "at Warp.run (Server.hs:42:1)\nat handle (/app/x.hs:7:3)" (addUTCTime (-120) frozenTime)
    ingestTraceWithException tr apiKey "POST /route-b" "InvalidRequest" warp "at Warp.run (Server.hs:42:1)\nat different_caller (/app/y.hs:9:5)" (addUTCTime (-60) frozenTime)
    drainExtractionWorker tr
    void $ runAllBackgroundJobs frozenTime tr.trATCtx
    patterns <- runTestBg frozenTime tr $ ErrorPatterns.getErrorPatterns testPid Nothing 50 0
    length (filter ((== "InvalidRequest") . (.errorType)) patterns) `shouldBe` 1

    -- With new-endpoint alerts off the issue was once stamped notified anyway, so re-enabling recovered nothing.
    let endpointAlerts = saveAlertToggle tr \form v -> form{ProjectPages.endpointAlerts = v}
        row = BackgroundJobs.EndpointAlertRow{label = "GET /gated", host = Nothing, service = Nothing}
    endpointAlerts False
    iid <- dbOne @_ @Issues.IssueId tr [sql|INSERT INTO apis.issues (project_id, issue_type, title, target_hash, endpoint_hash) VALUES (?, 'api_change', 'GET /gated', 'endpoint-gate-hash', 'endpoint-gate-hash') RETURNING id|] (Only testPid)
    let send = fst <$> captureNotifs tr (BackgroundJobs.digestNewEndpoints testPid [(iid, row)])
        notified = dbOne @_ @(Maybe UTCTime) tr [sql|SELECT last_notified_at FROM apis.issues WHERE id = ?|] (Only iid)
    send `shouldReturn` []
    notified `shouldReturn` Nothing
    endpointAlerts True
    send `shouldReturn` []
    isJust <$> notified `shouldReturn` True

  -- newEndpoints_sentPerBatch: each discovery batch mailed every member, then (once email was digested) still
  -- posted to chat, WhatsApp and PagerDuty: 98 batches in a week for one project (2026-12-29).
  it "new endpoints reach email and chat as one digest at 9am project time, and never page" \tr -> do
    runTestBg frozenTime tr pass
    seedSlackChannel tr
    -- 09:00 in Lagos is 08:00 UTC; the clock starts at midnight UTC.
    dbExec tr [sql|UPDATE projects.projects SET endpoint_alerts = TRUE, error_alerts = FALSE, time_zone = 'Africa/Lagos' WHERE id = ?|] (Only testPid)
    dbExec tr [sql|UPDATE projects.teams SET notify_emails = '{test@monoscope.tech}', discord_channels = '{D_TEST}', phone_numbers = '{+4915112345678}', pagerduty_services = '{pd-key}' WHERE project_id = ? AND is_everyone|] (Only testPid)
    let paths = ["GET /one", "GET /two", "GET /three", "GET /four"]
        listed t = [p | p <- paths, p `T.isInfixOf` t]
        channel = \case
          EmailNotification e -> (e.receiver, listed e.htmlBody)
          SlackNotification s -> ("slack", listed $ decodeUtf8 $ AE.encode s.payload)
          DiscordNotification d -> ("discord", listed $ decodeUtf8 $ AE.encode d.payload)
          other -> (show other, [])
        discover path = do
          iid <- dbOne @_ @Issues.IssueId tr [sql|INSERT INTO apis.issues (project_id, issue_type, title, target_hash, endpoint_hash) VALUES (?, 'api_change', ?, ?, ?) RETURNING id|] (testPid, path, path, path)
          map channel . fst <$> captureNotifs tr (BackgroundJobs.digestNewEndpoints testPid [(iid, BackgroundJobs.EndpointAlertRow{label = path, host = Just "api.example.com", service = Nothing})])
        digest = map channel . fst <$> captureNotifs tr (Time.currentTime >>= BackgroundJobs.runNotificationDigest)
        everywhere ps = [("test@monoscope.tech", ps), ("slack", ps), ("discord", ps)]
    traverse discover ["GET /one", "GET /two"] `shouldReturn` [[], []]
    advanceMinutes tr (7 * 60 + 59)
    digest `shouldReturn` []
    advanceMinutes tr 1
    digest `shouldReturn` everywhere ["GET /one", "GET /two"]
    advanceMinutes tr 61
    discover "GET /three" `shouldReturn` []
    digest `shouldReturn` []
    -- An hour late still sends once, and the next day's is back at nine.
    advanceHours tr 24
    digest `shouldReturn` everywhere ["GET /three"]
    digest `shouldReturn` []
    -- A channel switched off is skipped; the others still hear.
    dbExec tr [sql|UPDATE projects.teams SET disabled_channels = '{email}' WHERE project_id = ? AND is_everyone|] (Only testPid)
    void $ discover "GET /four"
    advanceHours tr 23
    digest `shouldReturn` drop 1 (everywhere ["GET /four"])

  it "notification budget: 20 per hour, held for the hour, reset by the next, overflow digested on the test clock" \tr -> do
    let consume = runTestBgNoReset tr $ Time.currentTime >>= BackgroundJobs.consumeNotificationToken testPid
        digestRow title at = UUIDV4.nextRandom >>= \i -> dbExec tr [sql|INSERT INTO apis.notification_digest_queue (id, project_id, reason, title, created_at) VALUES (?, ?, 'rate_limit', ?, ?)|] (i, testPid, title :: Text, at)
    runTestBg frozenTime tr pass
    dbExec tr [sql|UPDATE projects.projects SET error_alerts = true WHERE id = ?|] (Only testPid)
    replicateM 22 consume `shouldReturn` replicate 20 True <> [False, False]
    replicateM_ 4 $ digestRow "t" frozenTime
    advanceMinutes tr 30
    consume `shouldReturn` False
    advanceMinutes tr 31
    consume `shouldReturn` True
    -- The 48h window only selects projects: once selected, every queued row flushes, stamped with
    -- the test clock rather than the wall clock.
    advanceHours tr 9
    let now' = addUTCTime (9 * 3600 + 61 * 60) frozenTime
    digestRow "too-old" (addUTCTime (-50 * 3600) now')
    runTestBgNoReset tr $ BackgroundJobs.runNotificationDigest now'
    dbQuery tr [sql|SELECT sent_at FROM apis.notification_digest_queue WHERE project_id = ?|] (Only testPid) `shouldReturn` replicate 5 (Only (Just now'))

  -- issue_type (an enum) and users.email (citext) decoded as text failed the step, and tryStep
  -- swallowed it: both sections vanished from every daily summary.
  it "admin daily summary posts its New Issues and Active Users sections" \tr -> do
    dbExec tr [sql|INSERT INTO apis.issues (project_id, issue_type, title, target_hash, created_at) VALUES (?, 'runtime_exception', 'summary probe', 'summary-probe', ?)|] (testPid, frozenTime)
    dbExec tr [sql|UPDATE users.persistent_sessions SET updated_at = ?|] (Only frozenTime)
    body <- T.concat <$> opsMessages tr BackgroundJobs.MonoscopeAdminDaily
    map (`T.isInfixOf` body) ["**New Issues**", "**Active Users**"] `shouldBe` [True, True]

  it "announces a new project to the ops Slack channel" \tr -> do
    msgs <- opsMessages tr $ BackgroundJobs.AnnounceNewProject (UUIDId UUID.nil) testPid "Ada Lovelace" ["Go"] "search"
    msgs `shouldSatisfy` any (\m -> all (`T.isInfixOf` m) ["Ada Lovelace", "**Stack**: Go", "/p/" <> testPid.toText])

  -- Telemetry went TF-only, leaving Postgres's copies empty: the audit counted ingested rows there
  -- and flagged every paid project as 100% drift, every day.
  it "usage audit counts ingested rows where telemetry is read, not in Postgres" \tr -> do
    pid <- createTestProject tr "audit-tf-only"
    dbExec tr [sql|UPDATE projects.projects SET payment_plan = 'Pro' WHERE id = ?|] (Only pid)
    dbExec tr [sql|INSERT INTO apis.daily_usage (project_id, total_requests, created_at) VALUES (?, 1000, ?)|] (pid, frozenTime)
    db <-
      dbOne @_ @Text
        tr
        [sql|CREATE SCHEMA audit_tf; CREATE TABLE audit_tf.otel_logs_and_spans (project_id text, timestamp timestamptz, message_size_bytes bigint); CREATE TABLE audit_tf.otel_metrics (LIKE audit_tf.otel_logs_and_spans);
                                 INSERT INTO audit_tf.otel_logs_and_spans SELECT ?, ? FROM generate_series(1, 1000); SELECT current_database()|]
        (pid.toText, addUTCTime (-3600) frozenTime)
    connInfo <- testConnInfo
    bracket (mkHasqlPool 1 $ PGS.postgreSQLConnectionString (connInfo $ toString db) <> " options='-c search_path=audit_tf'") OHasql.release \tfPool -> do
      let ctx = tr.trATCtx
          tfOnly = tr{trATCtx = ctx{Config.hasqlTimefusionPool = tfPool}}
      opsMessages tfOnly BackgroundJobs.UsageAuditReport >>= (`shouldNotSatisfy` any (T.isInfixOf "audit-tf-only"))

  -- Share links keep 30d + 48h grace; replay data (no BYO bucket) keeps 30d. Both cut on the test clock.
  it "retention expires share events after 32 days and replay data after 30" \tr -> do
    share <- UUIDV4.nextRandom
    session <- UUIDV4.nextRandom
    runTestBg frozenTime tr pass
    eventId <- UUIDV4.nextRandom
    dbExec tr [sql|INSERT INTO apis.share_events (id, project_id, created_at, event_id, event_type, event_created_at) VALUES (?, ?, ?, ?, 'log', ?)|] (share, testPid, frozenTime, eventId, frozenTime)
    dbExec tr [sql|INSERT INTO projects.replay_sessions (session_id, project_id, last_event_at) VALUES (?, ?, ?)|] (session, testPid, frozenTime)
    let expireAfter days = do
          advanceDays tr days
          for_ @[] [BackgroundJobs.ExpireShareEvents, BackgroundJobs.ExpireReplayData] $ runTestBgNoReset tr . BackgroundJobs.processBackgroundJob tr.trATCtx
          (,) <$> dbOne @_ @Int tr [sql|SELECT COUNT(*)::INT FROM apis.share_events WHERE id = ?|] (Only share) <*> dbOne @_ @Int tr [sql|SELECT COUNT(*)::INT FROM projects.replay_sessions WHERE session_id = ?|] (Only session)
    expireAfter 29 `shouldReturn` (1, 1)
    expireAfter 2 `shouldReturn` (1, 0)
    expireAfter 2 `shouldReturn` (0, 0)

  it "telemetry expires only after 30 unbroken days on a plan that advertises 30, never for a project on its own bucket" \tr -> do
    let onPlan pid (plan, ownBucket) = dbExec tr [sql|UPDATE projects.projects SET payment_plan = ?, s3_bucket = CASE WHEN ? THEN '{}'::jsonb END WHERE id = ?|] (plan :: Text, ownBucket, pid)
    runTestBg frozenTime tr pass
    pids@[lapsed, _, _, bucketed, unlimited, _, _] <- forM [("free", False), ("GraduatedPricing", False), ("Bring nothing", False), ("Free", True), ("SystemsPricing", False), ("Open Source", False), ("Some future plan", False)] \(plan, ownBucket) -> do
      pid <- createTestProject tr $ "retention-" <> plan <> show ownBucket
      -- The fixture's own plan is limited, and its clock is the wall's.
      for_ @[] [("Open Source", False), (plan, ownBucket)] $ onPlan pid
      dbExec tr [sql|INSERT INTO apis.daily_usage (project_id, total_requests, created_at) VALUES (?, 1, ?)|] (pid, frozenTime)
      pure pid
    dbExec tr [sql|INSERT INTO apis.daily_usage (project_id, total_requests, created_at) VALUES (?, 1, ?)|] (Projects.demoProjectId, frozenTime)
    let everyone = Projects.demoProjectId : pids
        expiringAfter days = do
          advanceDays tr days
          expiring <- runTestBgNoReset tr Projects.thirtyDayRetentionProjects
          pure [i | (i, pid) <- zip [0 :: Int ..] everyone, pid `elem` expiring]
    -- Migration 0377's backfill: already limited means long limited, and the others are not limited at all.
    for_ @[] [Projects.demoProjectId, unlimited] $ dbExec tr [sql|UPDATE projects.projects SET retention_limited_since = 'epoch' WHERE id = ?|] . Only
    expiringAfter 0 `shouldReturn` [0]
    expiringAfter 20 `shouldReturn` [0]
    -- Paying again, then lapsing again, starts over; so does removing the bucket.
    for_ @[] [("SystemsPricing", False), ("Free", False)] $ onPlan lapsed
    onPlan bucketed ("Free", False)
    expiringAfter 11 `shouldReturn` [0, 2, 3]
    expiringAfter 20 `shouldReturn` [0 .. 4]

  it "auto-provision creates a dashboard per detected namespace once, adopts a manual one, and respects deletion" \tr -> do
    let seedMetric name = dbExec tr [sql|INSERT INTO otel_metrics_meta (project_id, metric_name, metric_type, first_seen_at, last_seen_at, first_timestamp, last_timestamp) VALUES (?, ?, 'SUM', now(), now(), now(), now()) ON CONFLICT DO NOTHING|] (testPid, name :: Text)
        provision = void $ runTestBg frozenTime tr $ BackgroundJobs.processBackgroundJob tr.trATCtx (BackgroundJobs.DashboardsAutoProvision frozenTime)
        -- Only this spec's templates, so fixtures like _overview.yaml can't interfere.
        provisioned = map fromOnly <$> dbQuery @_ @(Only Text) tr [sql|SELECT base_template FROM projects.dashboards WHERE project_id = ? AND base_template IN ('postgresql.yaml', 'redis.yaml', 'mysql.yaml') ORDER BY base_template|] (Only testPid)
    seedMetric "mysql.threads"
    dbExec tr [sql|INSERT INTO projects.dashboards (project_id, created_by, base_template, title) VALUES (?, '00000000-0000-0000-0000-000000000001', 'mysql.yaml', 'My MySQL')|] (Only testPid)
    seedMetric "postgresql.backends"
    provision
    provisioned `shouldReturn` ["mysql.yaml", "postgresql.yaml"]
    seedMetric "redis.memory.used"
    provision >> provision
    provisioned `shouldReturn` ["mysql.yaml", "postgresql.yaml", "redis.yaml"]
    dbExec tr [sql|DELETE FROM projects.dashboards WHERE project_id = ? AND base_template = 'postgresql.yaml'|] (Only testPid)
    provision
    provisioned `shouldReturn` ["mysql.yaml", "redis.yaml"]

  -- DailyJob seeds every per-project job, ReportUsage included, so when it stops firing billing
  -- stops with it. Prod ran it 08-24 and 08-26, not 08-25 or 08-27.
  it "the daily job is scheduled despite yesterday's spilled hourly jobs, never twice, wakes the listener, and a disabled worker leaves the queue alone" \tr -> do
    let queueAt tag offset = dbExec tr [sql|INSERT INTO background_jobs (run_at, status, payload) VALUES (date_trunc('day', now()) + ?::interval, 'queued', jsonb_build_object('tag', ?))|] (offset :: Text, tag :: Text)
        dailyJobs = dbOne @_ @Int tr [sql|SELECT COUNT(*)::INT FROM background_jobs WHERE payload->>'tag' = 'DailyJob'|] ()
    -- HourlyJobs are seeded from now(), not the day, so a 17:43 run leaves rows up to 16:43
    -- tomorrow; the guard read those as proof today's DailyJob ran.
    queueAt "HourlyJob" "13 hours"
    queueAt "HourlyJob" "16 hours"
    BackgroundJobs.ensureDailyJobScheduled tr.trATCtx
    dailyJobs `shouldReturn` 1
    -- odd-jobs deletes the completed row, so without this the 30-minute backstop re-inserts every half hour.
    BackgroundJobs.ensureDailyJobScheduled tr.trATCtx
    dailyJobs `shouldReturn` 1
    withResource tr.trPool \listener -> do
      let channel = Only $ pgEventName "background_jobs"
      bracket_ (PGS.execute listener "LISTEN ?" channel) (PGS.execute listener "UNLISTEN ?" channel) do
        queueAt "DailyJob" "-1 hour"
        fmap PGN.notificationChannel <$> Timeout.timeout 5_000_000 (PGN.getNotification listener) `shouldReturn` Just "jobs_created_background_jobs"
    let disabled = tr.trATCtx{Config.config = tr.trATCtx.config{Config.enableBackgroundJobs = False, Config.enableDailyJobScheduling = False}}
    Timeout.timeout 1_000_000 (BackgroundJobs.jobsWorkerInit tr.trLogger disabled tr.trTracerProvider) `shouldReturn` Just ()
    dailyJobs `shouldReturn` 2

  -- jobQueues_long_leavesTheGeneralQueueToTheApp (2026-12-12): the review worker also ran general jobs,
  -- sometimes on a lagging image, and their cron check-ins vanished whenever its telemetry did.
  it "jobQueues_long_leavesTheGeneralQueueToTheApp" \tr -> do
    dbExec tr [sql|INSERT INTO background_jobs (run_at, status, payload) VALUES (now() - interval '1 minute', 'queued', '{"tag": "ExpireShareEvents"}')|] ()
    -- With no VM slots (a web replica) and the general runner skipped, init has nothing to run and
    -- returns; JQAll would block in the general runner and claim the job.
    let longOnly = tr.trATCtx{Config.config = tr.trATCtx.config{Config.jobQueues = Config.JQLong}}
    bracket_ (setEnv "IMPACT_REVIEW_VM_SLOTS" "0,0,0") (unsetEnv "IMPACT_REVIEW_VM_SLOTS")
      $ Timeout.timeout 5_000_000 (BackgroundJobs.jobsWorkerInit tr.trLogger longOnly tr.trTracerProvider)
      `shouldReturn` Just ()
    dbOne @_ @Int tr [sql|SELECT count(*)::int FROM background_jobs WHERE payload->>'tag' = 'ExpireShareEvents' AND status = 'queued'|] () `shouldReturn` 1

  -- A session lock taken and released by separate pool checkouts only worked while both landed on
  -- one server session; a lost unlock would skip every later day, usage metering included.
  it "dailyJob_releasesItsSchedulingLock_soTheNextRunSchedules" \tr -> do
    let enabled = tr.trATCtx{Config.config = tr.trATCtx.config{Config.enableDailyJobScheduling = True}}
        runDaily = void $ runTestBg frozenTime tr $ BackgroundJobs.processBackgroundJob enabled BackgroundJobs.DailyJob
        dailyJobs = dbOne @_ @Int tr [sql|SELECT count(*)::int FROM background_jobs WHERE payload->>'tag' = 'DailyJob'|] ()
        held = dbOne @_ @Int tr [sql|SELECT count(*)::int FROM pg_locks WHERE locktype = 'advisory' AND objsubid = 1 AND objid = (hashtext('daily_job_scheduling')::int8 & 4294967295)::oid|] ()
        lockAs conn f = void (PGS.query conn [sql|SELECT pg_advisory_lock(hashtext('daily_job_scheduling'))::text|] () :: IO [Only Text]) >> f >> void (PGS.query conn [sql|SELECT pg_advisory_unlock(hashtext('daily_job_scheduling'))|] () :: IO [Only Bool])
    before <- dailyJobs
    -- Another pod holding the lock: this one schedules nothing.
    withResource tr.trPool \other -> lockAs other runDaily
    dailyJobs `shouldReturn` before
    runDaily
    dailyJobs `shouldReturn` before + 1
    held `shouldReturn` 0
    dbExec tr [sql|DELETE FROM background_jobs WHERE payload->>'tag' = 'DailyJob'|] ()
    runDaily
    dailyJobs `shouldReturn` 1

  it "tfExec: a TimeFusion UPDATE outwaits a deploy drain instead of dropping the UPDATE" \tr -> do
    -- Two drain refusals, then the write lands: what TimeFusion returns across a handoff.
    dbExec
      tr
      [sql|CREATE SEQUENCE tf_drain_calls; CREATE TABLE tf_drain_target (n int); INSERT INTO tf_drain_target VALUES (0);
           CREATE FUNCTION tf_drain_probe() RETURNS int LANGUAGE plpgsql AS $$ BEGIN
             IF nextval('tf_drain_calls') <= 2 THEN
               RAISE EXCEPTION 'TimeFusion is draining for deployment; retry on the replacement' USING ERRCODE = 'XX000';
             END IF;
             RETURN 1;
           END $$|]
      ()
    -- The drain is simulated in Postgres, so the TimeFusion pool is the Postgres pool.
    let pgAsTf = tr.trATCtx{Config.hasqlTimefusionPool = tr.trATCtx.hasqlPool, Config.timefusionWrite = Telemetry.TfWrite True False}
    void $ runTestBg frozenTime tr{trATCtx = pgAsTf} $ BackgroundJobs.tfExec pgAsTf [HI.sql|UPDATE tf_drain_target SET n = tf_drain_probe()|]
    dbOne @() @Int tr [sql|SELECT n FROM tf_drain_target|] () `shouldReturn` 1

  it "tfExec_failedRecovery_restartsTheCircuitCooldown" \tr -> do
    dbExec
      tr
      [sql|CREATE SEQUENCE tf_circuit_calls; CREATE TABLE tf_circuit_target (n int); INSERT INTO tf_circuit_target VALUES (0);
           CREATE FUNCTION tf_circuit_probe() RETURNS int LANGUAGE plpgsql AS $$ BEGIN
             IF nextval('tf_circuit_calls') <= 6 THEN
               RAISE EXCEPTION 'write rejected' USING ERRCODE = '22012';
             END IF;
             RETURN 1;
           END $$|]
      ()
    let pgAsTf = tr.trATCtx{Config.hasqlTimefusionPool = tr.trATCtx.hasqlPool, Config.timefusionWrite = Telemetry.TfWrite True False}
        runAt seconds = void $ runTestBg (addUTCTime seconds frozenTime) tr{trATCtx = pgAsTf} $ BackgroundJobs.tfExec pgAsTf [HI.sql|UPDATE tf_circuit_target SET n = tf_circuit_probe()|]
        attempts = dbOne @() @Int tr [sql|SELECT last_value::int FROM tf_circuit_calls|] ()
    replicateM_ 5 (runAt 0)
    runAt 59
    attempts `shouldReturn` 5
    runAt 60
    runAt 61
    attempts `shouldReturn` 6
    runAt 119
    attempts `shouldReturn` 6
    runAt 120
    dbOne @() @Int tr [sql|SELECT n FROM tf_circuit_target|] () `shouldReturn` 1

  it "tfExec_circuit_ignoresStaleSuccessAndReleasesACancelledRecoveryProbe" \_ -> do
    cb <- ExtractionWorker.newCircuitBreaker
    attempts <- newIORef (0 :: Int)
    entered <- newEmptyMVar
    release <- newEmptyMVar
    returned <- newEmptyMVar
    let runAt seconds action = do
          clock <- Hasql.newTestClock (addUTCTime seconds frozenTime)
          void $ runEff $ Hasql.runMutableTime clock $ ExtractionWorker.runCircuitBreaker cb action
        failAt seconds = runAt seconds $ liftIO $ throwIO $ ErrorCall "write failed"
        attemptAt seconds = runAt seconds $ liftIO $ modifyIORef' attempts (+ 1)
    Ki.scoped \scope -> do
      old <- Ki.fork scope $ runAt 0 $ liftIO $ putMVar entered () >> takeMVar release
      takeMVar entered
      replicateM_ 5 (failAt 0)
      putMVar release ()
      atomically $ Ki.await old
    attemptAt 59
    readIORef attempts `shouldReturn` 0
    Timeout.timeout
      5_000_000
      ( Ki.scoped \scope -> do
          void $ Ki.fork scope do
            runAt 60 $ liftIO $ putMVar entered () >> takeMVar release
            putMVar returned ()
          takeMVar entered
          attemptAt 60
          readIORef attempts `shouldReturn` 0
      )
      `shouldReturn` Just ()
    isEmptyMVar returned `shouldReturn` True
    attemptAt 119
    readIORef attempts `shouldReturn` 0
    attemptAt 120
    readIORef attempts `shouldReturn` 1
    replicateM_ 5 (failAt 180)
    clock <- Hasql.newTestClock (addUTCTime 240 frozenTime)
    void $ runEff $ Hasql.runMutableTime clock $ ExtractionWorker.runCircuitBreaker cb $ liftIO do
      Hasql.advanceTime clock 180
      throwIO $ ErrorCall "long recovery failed"
    attemptAt 479
    readIORef attempts `shouldReturn` 1
    attemptAt 480
    readIORef attempts `shouldReturn` 2


-- | Markdown a background job posted to the ops Slack webhook.
opsMessages :: TestResources -> BackgroundJobs.BgJobs -> IO [Text]
opsMessages tr job = do
  runTestBg frozenTime tr pass
  ref <- newIORef []
  (ns, ()) <- runTestBackgroundWithHTTP (runHTTPRecord ref) tr.trTracerProvider tr.trTestClock tr.trLogger tr.trATCtx $ BackgroundJobs.processBackgroundJob tr.trATCtx job
  pure [m | SlackNotification SlackData{webhookUrl = Just "https://hooks.slack.test/ops", payload = AE.Object o} <- ns, Just (AE.String m) <- [KM.lookup "text" o]]


-- Round-trips the real settings form so the toggle is written the way the UI writes it.
saveAlertToggle :: TestResources -> (ProjectPages.CreateProjectForm -> Maybe Text -> ProjectPages.CreateProjectForm) -> Bool -> IO ()
saveAlertToggle tr set enabled = do
  ProjectPages.CreateProject (PageCtx _ (_, _, _, _, _, form, _, _)) <- call tr $ ProjectPages.projectSettingsGetH testPid
  void $ testServant tr $ ProjectPages.createProjectPostH testPid $ set form $ bool Nothing (Just "on") enabled
