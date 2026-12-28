-- | The CLI end to end: the built binary (help, packaging, config files, and the
-- wire format against a live server) and the real parser and command pipeline
-- in-process against real handlers ('runCLILifecycle'), one workflow per @it@
-- the way the skills (github.com/monoscope-tech/skills) document it.
module CLI.CLISpec (spec) where

import CLI.Harness (runCLILifecycle, runCLILifecycleLive, runCLILifecyclePicking, runCLILifecycleRecording, withCliBin)
import Control.Lens ((^..), (^?))
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Lens (key, values, _Number, _Object, _String)
import Data.Bits ((.&.))
import Data.Effectful.Hasql qualified as Hasql
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID4
import Data.Yaml qualified as Yaml
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Hasql.Interpolate qualified as HI
import Log.Backend.LogList qualified as LogList
import Log.Data (showLogMessage)
import Models.Apis.Issues qualified as Issues
import Models.Projects.Projects qualified as Projects
import Pages.Charts.Charts qualified as Charts
import Pages.LogExplorer.Log qualified as Log
import Pages.Share qualified as Share
import Pkg.TestUtils
import Servant qualified
import System.Environment (getEnvironment, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Process qualified as Proc
import UnliftIO.Exception (bracket_, finally)


-- | Captured stdout as one JSON document: a search leaking slices as NDJSON fails here.
jsonOut :: Text -> IO AE.Value
jsonOut out = either (\e -> fail $ e <> " in stdout: " <> toString (T.take 500 out)) pure $ AE.eitherDecodeStrict' (encodeUtf8 out)


shouldHaveKeys :: HasCallStack => AE.Value -> [AE.Key] -> Expectation
v `shouldHaveKeys` ks = filter (`notElem` foldMap KM.keys (v ^? _Object)) ks `shouldBe` []


-- | The @id@s of the rows under @field@ (@data@ for lists, @events@ for searches).
idsAt :: AE.Key -> AE.Value -> [Text]
idsAt field v = v ^.. key field . values . key "id" . _String


cliOk :: HasCallStack => TestResources -> [String] -> IO Text
cliOk tr args = do
  (ec, out) <- runCLILifecycle tr args
  (args, ec) `shouldBe` (args, ExitSuccess)
  pure out


cliJson :: HasCallStack => TestResources -> [String] -> IO AE.Value
cliJson tr args = cliOk tr ("--json" : args) >>= jsonOut


-- | Run a CLI binary process, capturing exit code, stdout and stderr.
runBin :: Proc.CreateProcess -> IO (ExitCode, Text, Text)
runBin cp = Proc.readCreateProcessWithExitCode cp "" <&> \(ec, out, err) -> (ec, toText out, toText err)


withEnv :: [(String, String)] -> IO a -> IO a
withEnv vars = bracket_ (for_ vars (uncurry setEnv)) (for_ vars (unsetEnv . fst))


spec :: Spec
spec = around withCliResources $ describe "CLI" do
  it "binary without a server: packaged release, usage for every command, parse and agent-mode errors" \_ -> withCliBin \bin -> do
    path <- fromMaybe "" <$> lookupEnv "PATH"
    -- LC_ALL=C (minimal Linux images): GHC's stdout is ASCII there, and help text with `—`/`→` used to exit 1 mid-usage.
    let run extra args = runBin (Proc.proc bin args){Proc.env = Just $ [("HOME", "/tmp/no-such-monoscope-home-for-tests"), ("PATH", path), ("LC_ALL", "C")] <> extra}
    withSystemTempDirectory "monoscope-release" \dir -> do
      (status, output, errors) <- Proc.readProcessWithExitCode "scripts/package-cli.sh" [bin, dir <> "/monoscope"] ""
      unless (status == ExitSuccess) $ expectationFailure $ output <> errors
      (versionStatus, version, _) <- Proc.readProcessWithExitCode (dir <> "/monoscope") ["--version"] ""
      (versionStatus, "monoscope " `T.isInfixOf` toText version) `shouldBe` (ExitSuccess, True)
    -- A wrong parser wiring prints some other command's usage: a leaf's usage line
    -- names exactly the command, a group's starts with it.
    let leaves = [["me"], ["version"], ["config", "init"], ["monitors", "list"], ["dashboards", "list"], ["api-keys", "list"], ["project", "get"], ["teams", "list"], ["members", "list"]]
        groups =
          map words
            $ [ "monitors", "monitors create", "monitors update", "monitors patch", "monitors apply", "monitors bulk"
              , "dashboards", "dashboards create", "dashboards update", "dashboards patch", "dashboards bulk", "dashboards widget"
              , "dashboards widget upsert", "dashboards widget delete", "dashboards widget reorder", "dashboards render"
              , "chart", "status", "open", "api-keys deactivate", "api-keys revoke", "share-link", "share-link create", "project", "project patch"
              , "issues", "issues list", "issues ack", "issues bulk", "endpoints", "endpoints list", "log-patterns", "log-patterns list", "log-patterns bulk", "reviews", "reviews request"
              , "teams", "teams create", "teams update", "teams patch", "teams bulk", "members", "members add", "members patch", "members remove"
              , "schema", "facets", "services list", "events search", "events context", "events tail", "metrics query", "metrics chart"
              , "auth login", "auth logout", "projects", "projects list", "projects use", "completion", "logs search"
              ]
    misusage <- forM (map (True,) leaves <> map (False,) groups) \(leaf, args) -> do
      (ec, out, _) <- run [] (map toString args <> ["--help"])
      let expected = unwords ("Usage: monoscope" : args)
          usage = maybe "" T.strip $ viaNonEmpty head (lines out)
          ok = ec == ExitSuccess && (usage == expected || not leaf && (expected <> " ") `T.isPrefixOf` usage)
      pure [(args, ec, usage) | not ok]
    concat misusage `shouldBe` []
    forM_ [([], ["events", "metrics", "auth"]), (["events", "search"], ["--since", "--from", "--service worker → in"]), (["issues"], ["Acknowledge issue — pauses"]), (["logs", "search"], ["--since", "--from"]), (["auth", "login"], ["--token"])] \(args, needles) -> do
      (ec, out, _) <- run [] (args <> ["--help"])
      ec `shouldBe` ExitSuccess
      out `shouldContainAll` needles
    -- Audit findings B11 (hint names `monoscope`), C7 (agent mode refuses interactive login), C12 (unknown shell fails loudly).
    forM_ @[]
      [ ([], ["chart", "summarize count()", "--type", "bogus"], ExitFailure 1, "line|bar|stat|table")
      , ([], ["--table", "auth", "status"], ExitSuccess, "Not authenticated. Run: monoscope auth login")
      , ([("MONOSCOPE_AGENT_MODE", "1")], ["auth", "login"], ExitFailure 1, "pass --token; interactive login is disabled")
      , ([], ["completion", "tcsh"], ExitFailure 1, "unknown shell 'tcsh'; supported: bash|zsh|fish")
      ]
      \(extra, args, code, message) -> do
        (ec, out, err) <- run extra args
        ec `shouldBe` code
        (out <> err) `shouldContainAll` [message]

  it "binary config scripts write owner-only files, redact secrets and report errors on stderr without prompting" \_ -> withCliBin \bin -> withSystemTempDirectory "monoscope-config" \dir -> do
    inherited <- getEnvironment
    let isolated = ("XDG_CONFIG_HOME", dir) : filter (\(k, _) -> k /= "XDG_CONFIG_HOME" && not ("MONOSCOPE_" `isPrefixOf` k)) inherited
        run args = runBin (Proc.proc bin ("--json" : args)){Proc.cwd = Just dir, Proc.env = Just isolated}
        mode file = (.&. 0o077) . fileMode <$> getFileStatus (dir <> "/monoscope" <> file)
    forM_ [("/config.yaml", ["config", "set", "api_key"]), ("/tokens.json", ["auth", "login", "--token"])] \(file, args) ->
      forM_ [False, True] \overwrite -> do
        when overwrite $ setFileMode (dir <> "/monoscope") 0o755 >> setFileMode (dir <> "/monoscope" <> file) 0o644
        (ec, out, err) <- run (args <> ["fixture-secret"])
        ec `shouldBe` ExitSuccess
        (out <> err) `shouldNotSatisfy` T.isInfixOf "fixture-secret"
        mapM mode [file, ""] `shouldReturn` [0, 0]
    forM_ [["get"], ["get", "api_key"]] \args -> do
      (ec, out, err) <- run ("config" : args)
      ec `shouldBe` ExitSuccess
      (out <> err) `shouldNotSatisfy` T.isInfixOf "fixture-secret"
      out `shouldSatisfy` T.isInfixOf "********"
    forM_ [["get", "bogus"], ["set", "bogus", "value"], ["init"]] \args -> do
      (ec, out, err) <- run ("config" : args)
      (ec, out) `shouldBe` (ExitFailure 1, "")
      err `shouldSatisfy` T.isInfixOf "message"
    -- repoConfigApiUrl_doesNotReceiveEnvApiKey: a cloned repo's api_url got the exported MONOSCOPE_API_KEY as a bearer token.
    writeFileText (dir <> "/.monoscope.yaml") "api_url: http://127.0.0.1:9\n"
    let withKey extra = runBin (Proc.proc bin ["--json", "config", "get"]){Proc.cwd = Just dir, Proc.env = Just $ extra <> (("MONOSCOPE_API_KEY", "env-secret") : isolated)}
    (ec, out, err) <- withKey []
    (ec, out, "/.monoscope.yaml sets api_url to http://127.0.0.1:9" `T.isInfixOf` err, "env-secret" `T.isInfixOf` err) `shouldBe` (ExitFailure 1, "", True, False)
    (\(e, o, _) -> (e, "********" `T.isInfixOf` o)) <$> withKey [("MONOSCOPE_API_URL", "http://127.0.0.1:9")] `shouldReturn` (ExitSuccess, True)

  -- Wire-format regressions (URL paths, KQL operators, kind mapping, envelopes) only
  -- show against a real HTTP server. MONOSCOPE_API_KEY (+ MONOSCOPE_API_URL,
  -- MONOSCOPE_PROJECT) points this at an external server instead of a local one.
  it "binary against a live server: identity, schema, facets, search filters and validation, services, resource lists" \tr -> withCliBin \bin -> do
    path <- fromMaybe "" <$> lookupEnv "PATH"
    let walk url apiKey project = do
          let run args = runBin (Proc.proc bin args){Proc.env = Just [("MONOSCOPE_API_URL", url), ("MONOSCOPE_API_KEY", apiKey), ("MONOSCOPE_PROJECT", project), ("MONOSCOPE_AGENT_MODE", "1"), ("PATH", path)]}
              runJson args = do
                (ec, out, err) <- run args
                unless (ec == ExitSuccess) $ expectationFailure $ show args <> " exited " <> show ec <> ": " <> toString err
                jsonOut out
          (versionEc, version, _) <- run ["version"]
          (versionEc, "monoscope " `T.isInfixOf` version) `shouldBe` (ExitSuccess, True)
          let search = ["--since", "1h", "--limit", "1"]
          forM_
            ( [ (["me"], ["project_id"])
              , (["events", "search", "", "--since", "1h", "--limit", "5"], ["events", "count", "has_more"])
              , (["events", "search", "", "--service", "monoscope"] <> search, ["events"])
              , (["events", "search", "", "--level", "error"] <> search, ["events"])
              , (["traces", "search", ""] <> search, ["events"])
              , (["events", "search", "", "--kind", "log"] <> search, ["events"])
              , (["events", "search", "", "--since", "1H", "--limit", "1"], ["events"])
              , (["services", "list"], ["services", "count"])
              ]
                <> [([resource, "list"], ["data", "pagination"]) | resource <- ["issues", "endpoints", "log-patterns", "monitors", "dashboards", "teams", "members", "incidents"]]
            )
            \(args, keys) -> runJson args >>= (`shouldHaveKeys` keys)
          forM_ @[]
            [ (["events", "search", "", "--since", "1xyz", "--limit", "1"], "--since")
            , (["events", "search", "", "--kind", "banana"] <> search, "--kind")
            , (["events", "search", "|| invalid {{"] <> search, "invalid query: Syntax error")
            , (["api-keys", "list"], "HTTP 403")
            ]
            \(args, message) -> do
              (ec, _, err) <- run args
              (args, ec) `shouldSatisfy` ((/= ExitSuccess) . snd)
              err `shouldSatisfy` T.isInfixOf message
          schema <- runJson ["schema"]
          let fields = foldMap KM.toList (schema ^? key "fields" . _Object)
          map fst fields `shouldSatisfy` elem "resource.service.name"
          forM_ fields \(_, field) -> field `shouldHaveKeys` ["field_type", "description"]
          runJson ["facets"] >>= (`shouldSatisfy` isJust . (^? _Object))
          serviceFacets <- runJson ["facets", "resource.service.name", "--top", "3"]
          foldMap KM.keys (serviceFacets ^? _Object) `shouldSatisfy` all (`elem` ["resource.service.name", "source"])
          length (serviceFacets ^.. key "resource.service.name" . values) `shouldSatisfy` (<= 3)
    -- A pull request from a fork gets the secret as an empty string.
    mfilter (not . null) <$> lookupEnv "MONOSCOPE_API_KEY" >>= \case
      Nothing -> do
        apiKey <- createTestAPIKey tr testPid "binary-e2e"
        withLiveServer tr \port -> walk ("http://127.0.0.1:" <> show port) (toString apiKey) (UUID.toString UUID.nil)
      Just apiKey -> do
        url <- fromMaybe "https://api.monoscope.tech" <$> lookupEnv "MONOSCOPE_API_URL"
        project <- fromMaybe (UUID.toString UUID.nil) <$> lookupEnv "MONOSCOPE_PROJECT"
        (reachable, _, err) <- runBin (Proc.proc bin ["me"]){Proc.env = Just [("MONOSCOPE_API_URL", url), ("MONOSCOPE_API_KEY", apiKey), ("MONOSCOPE_PROJECT", project), ("MONOSCOPE_AGENT_MODE", "1")]}
        if reachable == ExitSuccess then walk url apiKey project else pendingWith $ "external server " <> url <> " rejected `me`: " <> toString err

  it "scripts: invalid input and missing ids exit 1 before querying; pickers; identity, project and bulk routes" \tr -> do
    let missingIds = [["dashboards", "render"], ["dashboards", "get"], ["monitors", "get"], ["issues", "get"], ["incidents", "get"], ["endpoints", "get"], ["log-patterns", "get"], ["teams", "get"], ["members", "get"], ["api-keys", "get"], ["dashboards", "patch", "dashboard.yaml"], ["members", "patch", "view"], ["dashboards", "widget", "delete", "widget-id"]]
    forM_ ([["events", "search", "", "--limit", l] | l <- ["0", "-1"]] <> [["metrics", "query", "summarize count()", "--since", "nonsense"], ["events", "context", "--at", "not-a-timestamp"]] <> missingIds) \args ->
      (args,) <$> runCLILifecycle tr ("--json" : args) `shouldReturn` (args, (ExitFailure 1, ""))
    (fst <$> runCLILifecyclePicking tr (\_ _ -> expectationFailure "opened an empty picker" >> pure Nothing) ["--table", "dashboards", "get"]) `shouldReturn` ExitFailure 1
    patternId <- dbOne @_ @Int64 tr [sql| INSERT INTO apis.log_patterns (project_id, log_pattern, pattern_hash) VALUES (?, 'picker test', 'picker-pattern') RETURNING id |] (Only testPid)
    let choosePattern _ choices = do
          map fst choices `shouldBe` [show patternId]
          pure (fst <$> viaNonEmpty head choices)
    (pickedEc, picked) <- runCLILifecyclePicking tr choosePattern ["--table", "log-patterns", "get"]
    (pickedEc, "picker test" `T.isInfixOf` picked) `shouldBe` (ExitSuccess, True)
    cliJson tr ["log-patterns", "bulk", "ack", "--ids", show patternId] `shouldReturn` AE.object ["succeeded" AE..= ([patternId] :: [Int64]), "failed" AE..= ([] :: [AE.Value])]
    (cliJson tr ["log-patterns", "get", show patternId] <&> (^? key "summary" . key "state" . _String)) `shouldReturn` Just "acknowledged"
    cliOk tr ["version"] >>= (`shouldSatisfy` T.isInfixOf "monoscope")
    cliJson tr ["me"] >>= (`shouldHaveKeys` ["project", "project_id"])
    cliJson tr ["project", "get"] >>= (`shouldHaveKeys` ["summary"])
    cliJson tr ["incidents", "list"] >>= (`shouldHaveKeys` ["data", "pagination"])

  it "reviews request sends the pull request and prints its status" \_ -> do
    (sent, (ec, out)) <- runCLILifecycleRecording "{\"status\":\"queued\",\"url\":\"https://monoscope.test/reviews\"}" ["--json", "reviews", "request", "acme/checkout#42"]
    [(T.takeWhileEnd (/= '/') url, AE.decode body) | (url, body) <- sent] `shouldBe` [("reviews", Just $ AE.object ["pull_request" AE..= ("acme/checkout#42" :: Text)])]
    (ec, "queued" `T.isInfixOf` out) `shouldBe` (ExitSuccess, True)

  -- An expired login printed {"events":0,"errors":0,...} and exited 0: indistinguishable from a quiet project.
  it "status_rejectedCredential_exitsWithTheAuthError" \tr -> do
    pid <- createTestProject tr "status-auth"
    (ec, out) <- withLiveServer tr \port -> withEnv [("MONOSCOPE_TEST_API_KEY", "not-a-key"), ("MONOSCOPE_API_URL", "http://127.0.0.1:" <> show port)] $ runCLILifecycleLive ["--json", "-p", toString pid.toText, "status"]
    (ec, out) `shouldBe` (ExitFailure 1, "")

  it "issues: status totals beyond the first page, latest-event recency in list and get, picker, bulk acknowledge" \tr -> do
    dbExec
      tr
      [sql| INSERT INTO apis.issues (id, project_id, issue_type, target_hash, endpoint_hash, title, severity, critical, affected_requests, affected_clients, issue_data, created_at, updated_at)
            SELECT gen_random_uuid(), ?, 'runtime_exception', gen_random_uuid()::text, '', 'CLI status issue', 'warning', false, 1, 1, '{}'::jsonb, now(), now() FROM generate_series(1, 6) |]
      (Only testPid)
    status <- cliJson tr ["status"]
    status ^? key "open_issues" . _Number `shouldBe` Just 6
    cliOk tr ["--table", "status"] >>= (`shouldSatisfy` T.isInfixOf "CLI status issue")
    (pickedEc, _) <- runCLILifecyclePicking tr (\_ choices -> (length choices `shouldBe` 6) >> pure (fst <$> viaNonEmpty last choices)) ["--table", "issues", "get"]
    pickedEc `shouldBe` ExitSuccess

    -- `last_seen` comes from the latest pattern event, not the stale issue payload, grouped or not.
    forM_ [False, True] \grouped -> do
      uid <- UUID4.nextRandom
      let target = UUID.toText uid
          patternHash = if grouped then target <> "-child" else target
          latest = addUTCTime 300 frozenTime
          sampled = addUTCTime 60 frozenTime
          payload = AE.object ["error_type" AE..= ("Error" :: Text), "error_message" AE..= ("boom" :: Text), "stack_trace" AE..= ("frame" :: Text), "occurrence_count" AE..= (1 :: Int), "first_seen" AE..= frozenTime, "last_seen" AE..= frozenTime]
      void $ runTestBg frozenTime tr do
        _ <-
          Hasql.interpExecute
            [HI.sql| INSERT INTO apis.error_patterns (project_id, error_type, message, stacktrace, hash, error_data, created_at, updated_at, recent_trace_at, last_event_at, parent_hash, is_framework)
                     VALUES (#{testPid}, 'Error', 'boom', 'frame', #{patternHash}, '{}'::jsonb, #{frozenTime}, #{frozenTime}, #{sampled}, #{latest}, #{if grouped then Just target else Nothing}, #{grouped}) |]
        Hasql.interpExecute
          [HI.sql| INSERT INTO apis.issues (id, project_id, issue_type, title, target_hash, is_framework, issue_data, created_at, updated_at)
                   VALUES (#{uid}, #{testPid}, 'runtime_exception', 'stale last seen', #{target}, #{grouped}, #{Aeson payload}, #{frozenTime}, #{frozenTime}) |]
      issue <- cliJson tr ["issues", "get", toString target]
      issue ^? key "issue_data" . key "last_seen" `shouldBe` Just (AE.toJSON latest)

    oldId <- UUID4.nextRandom
    newerId <- UUID4.nextRandom
    groupId <- UUID4.nextRandom
    let (oldHash, newerHash, groupHash) = (UUID.toText oldId, UUID.toText newerId, UUID.toText groupId)
        later = addUTCTime 60 frozenTime
        latest = addUTCTime 300 frozenTime
        groupLatest = addUTCTime 120 latest
        metadataUpdate = addUTCTime 60 latest
        quietData = AE.toJSON Issues.RuntimeExceptionData{Issues.errorType = "Error", Issues.errorMessage = "quiet now", Issues.stackTrace = "frame", Issues.requestPath = Nothing, Issues.requestMethod = Nothing, Issues.occurrenceCount = 1, Issues.firstSeen = later, Issues.lastSeen = later}
    void $ runTestBg frozenTime tr do
      _ <-
        Hasql.interpExecute
          [HI.sql| INSERT INTO apis.error_patterns (project_id, error_type, message, stacktrace, hash, parent_hash, is_framework, error_data, last_event_at)
                   VALUES (#{testPid}, 'Error', 'still happening', 'frame', #{oldHash}, NULL, false, '{}'::jsonb, #{latest}),
                          (#{testPid}, 'Error', 'framework child', 'frame', #{groupHash <> "-child"}, #{groupHash}, true, '{}'::jsonb, #{groupLatest}) |]
      Hasql.interpExecute
        [HI.sql| INSERT INTO apis.issues (id, project_id, issue_type, title, target_hash, service, is_framework, issue_data, created_at, updated_at)
                 VALUES (#{oldId}, #{testPid}, 'runtime_exception', 'active old issue', #{oldHash}, 'recency-smoke', false, '{}'::jsonb, #{frozenTime}, #{frozenTime}),
                        (#{newerId}, #{testPid}, 'runtime_exception', 'newer quiet issue', #{newerHash}, 'recency-smoke', false, #{Aeson quietData}, #{later}, #{metadataUpdate}),
                        (#{groupId}, #{testPid}, 'runtime_exception', 'grouped active issue', #{groupHash}, 'recency-smoke', true, '{}'::jsonb, #{frozenTime}, #{frozenTime}) |]
    idsAt "data" <$> cliJson tr ["issues", "list", "--service", "recency-smoke", "--per-page", "10"] `shouldReturn` [groupHash, oldHash, newerHash]
    (issues, _) <- runTestBg frozenTime tr $ Issues.selectIssues testPid Issues.PIssueL Issues.defIssueFilters{Issues.service = Just "recency-smoke", Issues.order = Just "-last_seen"}
    map (\i -> (i.base.targetHash, i.lastSeen)) issues `shouldBe` [(groupHash, groupLatest), (oldHash, latest), (newerHash, later)]
    cliJson tr ["issues", "bulk", "acknowledge", "--ids", toString (T.intercalate "," [oldHash, newerHash])] `shouldReturn` AE.object ["succeeded" AE..= ([oldHash, newerHash] :: [Text]), "failed" AE..= ([] :: [AE.Value])]

  it "monitors as code: apply is idempotent by title, the yaml dump round-trips, mute, unmute and delete" \tr -> withSystemTempDirectory "monoscope-monitor" \dir -> do
    let yamlPath = dir <> "/monitor.yaml"
        dumpPath = dir <> "/monitor-dump.yaml"
        monitorIds = idsAt "data" <$> cliJson tr ["monitors", "list"]
    writeFileText yamlPath $ unlines ["title: Lifecycle error-rate alert", "query: 'severity.severity_text == \"error\"'", "alert_threshold: 10", "trigger_less_than: false", "check_interval_mins: 5", "time_window_mins: 15", "emails: []", "slack_channels: []", "teams: []"]
    replicateM_ 2 $ cliOk tr ["--json", "monitors", "apply", yamlPath]
    [mid] <- monitorIds
    cliOk tr ["--table", "monitors", "list"] >>= (`shouldContainAll` ["Lifecycle error-rate alert", mid])
    writeFileText yamlPath
      $ unlines
        [ "title: Lifecycle error-rate alert"
        , "severity: critical"
        , "condition:"
        , "  query: 'severity.severity_text == \"error\"'"
        , "  alert_threshold: 20"
        , "  warning_threshold: 10"
        , "  trigger_less_than: false"
        , "  alert_recovery_threshold: 15"
        , "evaluation:"
        , "  check_interval_mins: 2"
        , "  time_window_mins: 10"
        , "  threshold_sustained_for_mins: 3"
        , "notify:"
        , "  email_all: true"
        , "  emails: [ops@example.com]"
        , "  slack_channels: [\"#alerts\"]"
        , "  subject: Error rate elevated"
        , "  message: Check the error logs."
        , "  notify_after_mins: 30"
        , "  stop_after_count: 4"
        ]
    updated <- cliJson tr ["monitors", "apply", yamlPath]
    updated ^? key "id" . _String `shouldBe` Just mid
    updated ^? key "alert_threshold" . _Number `shouldBe` Just 20
    updated ^? key "threshold_sustained_for_mins" . _Number `shouldBe` Just 3
    updated ^? key "alert_config" . key "email_all" `shouldBe` Just (AE.Bool True)
    updated ^? key "alert_config" . key "emails" `shouldBe` Just (AE.toJSON (["ops@example.com"] :: [Text]))
    updated ^? key "alert_config" . key "slack_channels" `shouldBe` Just (AE.toJSON (["#alerts"] :: [Text]))
    dumped <- cliOk tr ["monitors", "yaml", toString mid]
    dumped `shouldSatisfy` T.isPrefixOf "title:"
    document <- either (fail . show) pure $ Yaml.decodeEither' @AE.Value (encodeUtf8 dumped)
    document ^? key "condition" . key "alert_threshold" . _Number `shouldBe` Just 20
    document ^? key "evaluation" . key "check_interval_mins" . _Number `shouldBe` Just 2
    document ^? key "notify" . key "stop_after_count" . _Number `shouldBe` Just 4
    document ^? key "condition" . key "warning_recovery_threshold" `shouldBe` Nothing
    document ^? key "visualization_type" `shouldBe` Nothing
    writeFileText dumpPath dumped
    void $ cliOk tr ["--json", "monitors", "apply", dumpPath]
    monitorIds `shouldReturn` [mid]
    reapplied <- cliJson tr ["monitors", "get", toString mid]
    for_ ["log_query", "alert_threshold", "warning_threshold", "alert_recovery_threshold", "warning_recovery_threshold", "trigger_less_than", "check_interval_mins", "time_window_mins", "threshold_sustained_for_mins", "alert_config", "renotify_interval_mins", "stop_after_count"] \field ->
      reapplied ^? key field `shouldBe` updated ^? key field
    Just documentObject <- pure $ document ^? _Object
    writeFileText yamlPath (decodeUtf8 $ AE.encode $ AE.Object $ KM.delete "notify" documentObject)
    quiet <- cliJson tr ["monitors", "apply", yamlPath]
    quiet ^? key "id" . _String `shouldBe` Just mid
    quiet ^? key "alert_config" . key "email_all" `shouldBe` Just (AE.Bool False)
    for_ ["emails", "slack_channels"] \field -> quiet ^? key "alert_config" . key field `shouldBe` Just (AE.toJSON ([] :: [Text]))
    forM_ [["mute", toString mid, "--for", "30"], ["unmute", toString mid], ["delete", toString mid]] \args -> cliOk tr ("--json" : "monitors" : args)
    monitorIds `shouldReturn` []

  it "investigation: search to share link that resolves unauthenticated; trace lookup by time; historical context window" \tr -> do
    apiKey <- createTestAPIKey tr testPid "lifecycle-share-key"
    ingestTrace tr apiKey "GET /api/lifecycle/share" frozenTime
    let fromT = iso8601Show (addUTCTime (-3600) frozenTime)
        toT = iso8601Show (addUTCTime 3600 frozenTime)
    -- Scoped to this span: in CI the telemetry store is shared across specs and shards.
    eid <- T.strip <$> cliOk tr ["--json", "traces", "search", "name==\"GET /api/lifecycle/share\"", "--from", fromT, "--to", toT, "--first", "--id-only"]
    eid `shouldSatisfy` (not . T.null)
    event <- cliJson tr ["events", "get", toString eid]
    Just (ts, tid) <- pure $ (,) <$> event ^? key "events" . values . key "timestamp" . _String <*> event ^? key "events" . values . key "trace_id" . _String
    -- A trace id is not an event UUID: --at still finds the span, and only around its time.
    forM_ [(ts, [eid]), (toText toT, [])] \(at, expected) ->
      idsAt "events" <$> cliJson tr ["traces", "get", toString tid, "--at", toString at, "--since", "90d"] `shouldReturn` expected
    cliJson tr ["events", "get", toString eid, "--at", toString ts, "--field", "id"] `shouldReturn` AE.object ["id" AE..= eid]
    cliJson tr ["events", "context", "--at", toString ts, "--window", "5m", "--summary"] >>= (`shouldHaveKeys` ["events"])
    noMatch <- cliJson tr ["events", "search", "nonexistent_xyzzy_42", "--from", fromT, "--to", toT]
    (noMatch ^.. key "events" . values, noMatch ^? key "count" . _Number) `shouldBe` ([], Just 0)
    -- the log explorer's own JSON, which web-components/src/log-worker.ts destructures
    explorer <- AE.toJSON <$> call tr (Log.logExplorerDataH testPid def{Log.from = Just (toText fromT), Log.to = Just (toText toT)})
    explorer `shouldHaveKeys` ["cols", "logsData", "count", "serviceColors", "hasMore"]
    share <- cliJson tr ["share-link", "create", "--event-id", toString eid, "--created-at", toString ts, "--type", "span"]
    share `shouldHaveKeys` ["id", "url"]
    let url = fromMaybe "" (share ^? key "url" . _String)
    url `shouldSatisfy` T.isInfixOf "/share/r/"
    -- the teammate opening the link: shareLinkGetH throws err404 for a dead link
    shareId <- maybe (fail $ "share url did not end in a UUID: " <> toString url) pure $ UUID.fromText (T.takeWhileEnd (/= '/') url)
    void $ toBaseServantResponse tr (Share.shareLinkGetH shareId)

    let center = addUTCTime (-86400) frozenTime
    forM_ [-180, -60, 60, 180] \offset -> ingestLog tr apiKey "context-window" (addUTCTime offset center)
    context <- cliJson tr ["events", "context", "--at", iso8601Show center, "--window", "5m"]
    map (AE.fromJSON @UTCTime) (context ^.. key "events" . values . key "timestamp") `shouldMatchList` [AE.Success (addUTCTime offset center) | offset <- [-60, 60]]

  it "dashboards as code: the yaml dump applies idempotently keyed on file_path; picker, star, duplicate, delete" \tr -> withSystemTempDirectory "monoscope-dashboard" \dir -> do
    let createPath = dir <> "/dashboard.yaml"
        dumpPath = dir <> "/dashboard-dump.yaml"
        dashboardIds = idsAt "data" <$> cliJson tr ["dashboards", "list"]
    writeFileText createPath $ unlines ["title: Lifecycle dashboard", "file_path: dashboards/lifecycle.yaml"]
    void $ cliOk tr ["--json", "dashboards", "create", createPath]
    [did] <- dashboardIds
    cliOk tr ["--table", "dashboards", "list"] >>= (`shouldContainAll` ["Lifecycle dashboard", did])
    let chooseDashboard title choices = do
          (title, map fst choices) `shouldBe` ("Select dashboards", [did])
          map snd choices `shouldSatisfy` any (T.isInfixOf "Lifecycle dashboard")
          pure (Just did)
    (pickEc, picked) <- runCLILifecyclePicking tr chooseDashboard ["--table", "dashboards", "get"]
    pickEc `shouldBe` ExitSuccess
    jsonOut picked >>= (`shouldHaveKeys` ["summary", "schema"])
    runCLILifecyclePicking tr (\_ _ -> pure Nothing) ["--table", "dashboards", "delete"] `shouldReturn` (ExitSuccess, "")
    cliOk tr ["dashboards", "yaml", toString did] >>= writeFileText dumpPath
    replicateM_ 2 $ cliOk tr ["--json", "dashboards", "apply", dumpPath]
    dashboardIds `shouldReturn` [did]
    forM_ ["star", "duplicate"] \action -> cliOk tr ["--json", "dashboards", action, toString did]
    ids <- dashboardIds
    length ids `shouldBe` 2
    forM_ ids \i -> cliOk tr ["--json", "dashboards", "delete", toString i]
    dashboardIds `shouldReturn` []

  it "chunked search: preserves partial-hour windows and global queries; deduplicates newest-first; --limit spans slices" \tr -> do
    apiKey <- createTestAPIKey tr testPid "lifecycle-chunk-key"
    -- chunk windows resolve against the real clock: one event per hourly slice of a 3h window
    now <- getCurrentTime
    Hasql.setTestTime tr.trTestClock now
    forM_ @[] [600, 4200, 7800] \secsAgo -> ingestLog tr apiKey ("chunkevt marker " <> show (secsAgo :: Int)) (addUTCTime (negate (fromIntegral secsAgo)) now)
    wide <- cliJson tr ["events", "search", "chunkevt", "--since", "3h"]
    let ids = idsAt "events" wide
        timestamps = wide ^.. key "events" . values . key "timestamp" . _String
    (length ids, length (ordNub ids)) `shouldBe` (3, 3)
    timestamps `shouldBe` sortOn Down timestamps
    capped <- cliJson tr ["events", "search", "chunkevt", "--since", "3h", "--limit", "2"]
    (length (capped ^.. key "events" . values), capped ^? key "has_more") `shouldBe` (2, Just (AE.Bool True))
    -- Explicit bounds take the single-request path over the same window.
    idsAt "events" <$> cliJson tr ["events", "search", "chunkevt", "--from", iso8601Show (addUTCTime (-10800) now), "--to", iso8601Show (addUTCTime 60 now), "--chunk-hours", "0"] `shouldReturn` ids
    idsAt "events" <$> cliJson tr ["events", "search", "chunkevt", "--since", "150m"] `shouldReturn` ids
    forM_ [("sort by timestamp asc", reverse ids), ("take 2", take 2 ids)] \(operation, expected) ->
      idsAt "events" <$> cliJson tr ["events", "search", "\"chunkevt\" | " <> operation, "--since", "3h"] `shouldReturn` expected
    let aggregate = "\"chunkevt\" | summarize total=count()"
    single <- cliJson tr ["events", "search", aggregate, "--since", "3h", "--chunk-hours", "0"]
    (single ^.. key "events" . values . key "total" . _Number) `shouldBe` [3]
    chunked <- cliJson tr ["events", "search", aggregate, "--since", "3h"]
    (chunked ^.. key "events" . values . key "total" . _Number) `shouldBe` [3]

  it "metrics: query, --assert gates the exit code (and refuses non-scalars), chart, scoped catalog pages, binned stat coercion" \tr -> do
    apiKey <- createTestAPIKey tr testPid "lifecycle-metrics-key"
    -- the server resolves --since against the frozen clock
    forM_ [60, 120] \secsAgo -> ingestLog tr apiKey "metricsevt marker" (addUTCTime (negate secsAgo) frozenTime)
    let count = ["metrics", "query", "body has \"metricsevt\" | summarize count()", "--since", "1h"]
    cliJson tr count >>= (`shouldHaveKeys` ["dataset"])
    cliJson tr ["metrics", "query", "summarize count() by bin_auto(timestamp) | where resource.service.name == 'nonexistent_xyzzy'", "--since", "1h"] >>= \v -> v ^? key "rows_count" . _Number `shouldBe` Just 0
    -- summarizeTwoCountifs_distinctColumns: both were aliased countif_, which DataFusion refuses to plan.
    cliJson tr ["metrics", "query", "summarize countif(duration > 2000000000), countif(duration > 10000000000) by kind", "--since", "1h"] >>= \v -> v ^? key "error" . _String `shouldBe` Nothing
    forM_ [("> 0", ExitSuccess), ("< 0", ExitFailure 1)] \(assertion, code) -> fst <$> runCLILifecycle tr ("--json" : count <> ["--assert", assertion]) `shouldReturn` code
    (nonScalarEc, nonScalar) <- runCLILifecycle tr ["--json", "metrics", "query", "summarize count() by resource.service.name", "--assert", "< 100"]
    nonScalarEc `shouldBe` ExitFailure 1
    jsonOut nonScalar >>= (`shouldHaveKeys` ["dataset"])
    -- A 200 body that isn't a metrics result (the catalog's, via a base URL whose `?` swallows the path) must fail the gate, not skip it.
    forM_ [([], ExitSuccess), (["--assert", "> 0"], ExitFailure 1)] \(assertion, code) ->
      withEnv [("MONOSCOPE_API_URL", "http://cli.test/api/v1/metrics/catalog?")] (fst <$> runCLILifecycle tr ("--json" : count <> assertion)) `shouldReturn` code
    cliOk tr ["metrics", "chart", "body has \"metricsevt\" | summarize count() by bin_auto(timestamp)", "--since", "1h"] >>= (`shouldSatisfy` (not . T.null))
    stat <- runQueryEffect tr $ Charts.queryMetrics Nothing (Just Charts.DTFloat) (Just testPid) (Just "summarize count(*) by bin_auto(timestamp)") Nothing Nothing (Just $ toText $ iso8601Show $ addUTCTime (-3600) frozenTime) (Just $ toText $ iso8601Show $ addUTCTime 3600 frozenTime) (Just "spans") Nothing []
    (stat.error, isJust stat.dataFloat) `shouldBe` (Nothing, True)

    let oldTime = addUTCTime (-(8 * 24 * 3600)) frozenTime
    forM_ @[] [("checkout.duration", frozenTime), ("checkout.requests", frozenTime), ("checkout.old", oldTime)] \(name :: Text, seen) ->
      dbExec
        tr
        [sql| INSERT INTO otel_metrics_meta (project_id, metric_name, metric_type, metric_unit, metric_description, service_name, scope_name, metric_labels, first_seen_at, last_seen_at, first_timestamp, last_timestamp)
              VALUES (?, ?, 'GAUGE', 'ms', 'request metric', 'checkout', 'test', '{}', ?, ?, ?, ?) |]
        (testPid, name, seen, seen, seen, seen)
    let catalog args = cliJson tr (["metrics", "list", "--service", "checkout"] <> args)
        names v = v ^.. key "metrics" . values . key "metricName" . _String
    page <- catalog ["--limit", "1"]
    page `shouldHaveKeys` ["metrics", "total", "active", "hasMore", "activeSince"]
    names page `shouldBe` ["checkout.duration"]
    cliOk tr ["--table", "metrics", "list", "--service", "checkout", "--limit", "1"] >>= (`shouldSatisfy` T.isInfixOf "More metrics are available")
    catalog ["--offset", "5"] >>= \v -> v ^? key "total" `shouldBe` Just (AE.Number 2)
    inactive <- catalog ["--inactive"]
    (names inactive, inactive ^? key "active", inactive ^? key "total") `shouldBe` (["checkout.old"], Just (AE.Bool False), Just (AE.Number 1))

  -- cliSecondLogin_replacedTheFirst: past3 and talstack belong to different accounts, and each login dropped the other.
  it "several accounts: logins add up, a project's name picks its login, logging out of one keeps the other" \tr -> withCliBin \bin -> withSystemTempDirectory "monoscope-accounts" \dir -> do
    mine <- createTestProject tr "Past-3"
    theirs <- createTestProject tr "Talstack"
    other <- UUID4.nextRandom
    dbExec tr [sql|INSERT INTO users.users (id, first_name, last_name, active, email) VALUES (?, 'O', 'A', true, 'other-login@example.test')|] (Only other)
    dbExec tr [sql|UPDATE projects.project_members SET user_id = ? WHERE project_id = ?|] (other, theirs)
    tokens <- forM [(Servant.getResponse tr.trSessAndHeader).user.id, Projects.UserId other] \uid -> do
      token <- UUID4.nextRandom
      UUID.toString token <$ runQueryEffect tr (Projects.insertSession (Projects.PersistentSessionId token) uid (Projects.SessionData mempty))
    withLiveServer tr \port -> do
      inherited <- getEnvironment
      let env = [("XDG_CONFIG_HOME", dir), ("MONOSCOPE_API_URL", "http://127.0.0.1:" <> show port)] <> filter (\(k, _) -> k /= "XDG_CONFIG_HOME" && not ("MONOSCOPE_" `isPrefixOf` k)) inherited
          run args = runBin (Proc.proc bin ("--json" : args)){Proc.cwd = Just dir, Proc.env = Just env}
          ok args = do
            (ec, out, err) <- run args
            (args, ec, bool "" err (ec /= ExitSuccess)) `shouldBe` (args, ExitSuccess, "")
            pure out
          meIn args = (^? key "project_id" . _String) <$> (ok (args <> ["me"]) >>= jsonOut)
      for_ tokens \token -> ok ["auth", "login", "--token", token]
      listed <- ok ["projects", "list"] >>= jsonOut
      [(n, a) | p <- listed ^.. values, Just n <- [p ^? key "name" . _String], n `elem` ["Past-3", "Talstack"], Just a <- [p ^? key "account" . _String]] `shouldSatisfy` \ps -> length ps == 2 && ("Talstack", "other-login@example.test") `elem` ps
      traverse meIn [["-p", "past3"], ["-p", "talstack"], ["-p", toString theirs.toText]] `shouldReturn` map (Just . (.toText)) [mine, theirs, theirs]
      _ <- ok ["projects", "use", "talstack"]
      meIn [] `shouldReturn` Just theirs.toText
      (missingEc, _, missing) <- run ["-p", "nowhere", "me"]
      (missingEc, "monoscope auth login" `T.isInfixOf` missing) `shouldBe` (ExitFailure 1, True)
      _ <- ok ["auth", "logout", "other-login@example.test"]
      meIn ["-p", "past3"] `shouldReturn` Just mine.toText
      (goneEc, _, _) <- run ["-p", "talstack", "me"]
      goneEc `shouldBe` ExitFailure 1
      -- Releases before several accounts saved one bare token, which must survive the upgrade and take a second login.
      for_ [([], "past3", mine), (["auth", "login", "--token"] <> drop 1 tokens, "past3", mine), ([], "talstack", theirs)] \(before, name, pid) -> do
        if null before then when (pid == mine) (writeFile (dir <> "/monoscope/tokens.json") $ "token: " <> fold (take 1 tokens)) else void $ ok before
        meIn ["-p", name] `shouldReturn` Just pid.toText
      -- A key reaches its own project only, so naming another must fail rather than answer for the key's.
      apiKey <- createTestAPIKey tr mine "accounts-key"
      (keyEc, _, _) <- runBin (Proc.proc bin ["--json", "-p", "talstack", "me"]){Proc.cwd = Just dir, Proc.env = Just $ ("MONOSCOPE_API_KEY", toString apiKey) : env}
      keyEc `shouldBe` ExitFailure 1

  it "telemetry export: send-event lands in search, a rejected export exits 1 without claiming delivery, a browser-login session needs no exporter overrides" \tr -> do
    apiKey <- createTestAPIKey tr testPid "lifecycle-send-key"
    runQueryEffect tr $ Projects.insertSession (Projects.PersistentSessionId $ UUID.fromWords 0 0 0 2) (Servant.getResponse tr.trSessAndHeader).user.id (Projects.SessionData mempty)
    withLiveServer tr \port -> do
      let server = "http://127.0.0.1:" <> show port
      withEnv [("MONOSCOPE_TEST_API_KEY", toString apiKey), ("OTEL_EXPORTER_OTLP_ENDPOINT", server <> "/missing")]
        $ forM_ [["telemetrygen", "--kind=trace", "--count=1", "--rate=1000"], ["send-event", "-m", "rejected-event"]] \args -> do
          (ec, out) <- runCLILifecycleLive args
          ec `shouldBe` ExitFailure 1
          out `shouldNotSatisfy` \o -> "Sent " `T.isInfixOf` o || "Event sent" `T.isInfixOf` o
      withEnv [("MONOSCOPE_TEST_API_KEY", toString apiKey), ("OTEL_EXPORTER_OTLP_ENDPOINT", server)]
        $ void
        $ cliOk tr ["send-event", "-m", "Deploy completed lifecycleping", "--service", "lifecycle-cli", "-t", "deploy.id:d1"]
      (loginEc, _) <- withEnv [("MONOSCOPE_TEST_API_KEY", "00000000-0000-0000-0000-000000000002"), ("MONOSCOPE_API_URL", server)] $ runCLILifecycleLive ["telemetrygen", "--kind=trace", "--count=3", "--rate=1000", "--service", "cli-login-regression", "--resource", "service.name:overridden"]
      loginEc `shouldBe` ExitSuccess
    -- spans land at wall-clock time; the in-process server resolves --since against the frozen clock
    now <- getCurrentTime
    let window = ["--from", iso8601Show (addUTCTime (-3600) now), "--to", iso8601Show (addUTCTime 3600 now)]
    sent <- eventually (cliJson tr (["events", "search", "lifecycleping"] <> window)) (not . null . (^.. key "events" . values))
    sent ^.. key "events" . values `shouldSatisfy` (not . null)
    loginSpans <- cliJson tr (["traces", "search", "resource.service.name == \"cli-login-regression\""] <> window)
    length (loginSpans ^.. key "events" . values) `shouldBe` 3
  where
    -- Server logs use their own sink while the in-process CLI captures stdout.
    withCliResources run = withTestResources \tr -> do
      messages <- LogList.newLogList
      LogList.withLogListLogger messages (\logger -> run tr{trLogger = logger})
        `finally` (LogList.getLogList messages >>= mapM_ (putTextLn . showLogMessage Nothing))
