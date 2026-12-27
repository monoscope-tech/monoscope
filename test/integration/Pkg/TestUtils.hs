{-# LANGUAGE NoFieldSelectors #-}

module Pkg.TestUtils (
  -- * Test prelude: what nearly every spec imports
  module Relude,
  module Test.Hspec,
  sql,
  Only (..),
  def,
  UUIDId (..),
  shouldContainAll,
  streamFrames,
  completeFrame,
  linkParams,
  elementsWith,
  tagsWith,
  renderedWidget,
  eventually,
  withSetup,
  testConnInfo,
  withTestResources,
  telemetryDbExec,
  flushTelemetry,
  telemetryDbQuery,
  telemetryDbOne,
  clearFixedProjects,
  fromRightShow,
  TestResources (..),
  testSessionHeader,
  refreshSession,
  projectOf,
  runTestEffect,
  testRequestMsgs,
  TestRequestMessages (..),
  convert,
  runTestBackground,
  runTestBackgroundWithNotifications,
  runTestBgRecordingHTTP,
  runTestBackgroundWithHTTP,
  runTestBg,
  runTestBgNoReset,
  captureNotifs,
  testServant,
  testServantWithNotifications,
  runAllBackgroundJobs,
  getPendingBackgroundJobs,
  runBackgroundJobsWhere,
  toServantResponse,
  runAuthHandler,
  assertNonMemberDenied,
  httpStatus,
  setRole,
  toBaseServantResponse,
  runAsBaseRecordingHTTP,
  atAuthToBase,
  effToServantHandlerTest,
  runQueryEffect,
  runHasqlEffect,
  ackIssue,
  frozenTime,
  -- Mutable test clock — advance time within a single spec to exercise
  -- time-dependent behaviour without re-creating the AuthContext / pool.
  advanceTestTime,
  advanceMinutes,
  advanceHours,
  advanceDays,
  getTestTime,
  -- Helper functions for tests
  drainExtractionWorker,
  deferredBody,
  shellHtml,
  reswapOf,
  hexId,
  renderT,
  call,
  tablePage,
  dbExec,
  dbQuery,
  dbOne,
  seedSlackChannel,
  setupSlackData,
  setupLinkedSlackData,
  slackInteraction,
  setupDiscordData,
  withHTTPResponses,
  githubApp,
  mockResponse,
  signSlackBody,
  signDiscordPayload,
  testDiscordPublicKeyHex,
  receiveSlackEvent,
  slackCallbackEnvelope,
  slackRootEvent,
  IssueSeed (..),
  issueSeed,
  seedIssue,
  countIssues,
  resetSchemaLearning,
  goldenHtml,
  goldenParts,
  goldenText,
  processMessagesAndBackgroundJobs,
  -- OTLP/Telemetry helpers
  createTestProject,
  createTestAPIKey,
  ingestLog,
  ingestLogWithResource,
  ingestErrorLog,
  ingestLogRecord,
  ingestLogRecordWith,
  ingestTrace,
  ingestSpanLinked,
  ingestSpanReq,
  withOwnTelemetry,
  withCapturedLogs,
  withCapturedSpans,
  textAttr,
  withSpanKind,
  withSpanStatus,
  withTraceId,
  withSpanDuration,
  ingestMetric,
  ingestSum,
  ingestLogWithHeader,
  ingestTraceWithHeader,
  ingestMetricWithHeader,
  ingestTraceWithException,
  ingestTraceWithExceptionAttrs,
  ingestSessionEvent,
  -- CLI test helpers
  runHTTPtoServant,
  withLiveServer,
  connectsTo,
  testPid,
  -- OTLP mock data constructors
  createOtelLogAtTime,
  createOtelSpanAtTime,
  createOtelTraceAtTime,
  createOtelTraceWithExceptionAtTime,
  createGaugeMetricAtTime,
  mkSpanRequest,
  mkSpanEvent,
  mergeSpanRequests,
  mkResource,
  mkAttr,
  toNanos,
  -- MinIO test helpers
  requireMinio,
  deciding,
  answering,
  answeringAll,
  slackPayloadViolations,
)
where

import BackgroundJobs qualified
import Configuration.Dotenv qualified as Dotenv
import Control.Concurrent (threadDelay)
import Control.Concurrent.QSem (newQSem)
import Control.Exception (ErrorCall (..), bracket, finally, throwIO, try)
import Control.Exception.Safe qualified as Safe
import Control.Lens ((%~), (.~), (^.), (^..))
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as AEKM
import Data.Aeson.QQ (aesonQQ)
import Data.Aeson.Types (KeyValue (..))
import Data.Base64.Types (extractBase64)
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Lazy qualified as LBS
import Data.Cache (Cache (..), newCache)
import Data.Char (isAlphaNum)
import Data.Default (def)
import Data.Effectful.AgentArtifacts qualified as Artifacts
import Data.Effectful.AgentWorkspace qualified as Workspace
import Data.Effectful.CodeReview qualified as CodeReview
import Data.Effectful.Hasql (Hasql, TestClock, advanceTime, getTestTime, newTestClock, runHasqlPool, runHasqlPoolSynced, runMutableTime, setTestTime)
import Data.Effectful.LLM qualified as ELLM
import Data.Effectful.Notify qualified
import Data.Effectful.Sleep (runNoSleep)
import Data.Effectful.UUID (UUIDEff, runStaticUUID, runStaticUUIDRef, runUUID)
import Data.Effectful.Wreq (HTTP (..), runHTTPGolden, runHTTPRecord, runHTTPWreq)
import Data.Either.Extra
import Data.Generics.Product.Fields (field)
import Data.GeoIP2 qualified as GeoIP2
import Data.HashMap.Strict qualified as HM
import Data.Map.Strict qualified as Map
import Data.Pool (Pool, defaultPoolConfig, destroyAllResources, newPool, setNumStripes, withResource)
import Data.ProtoLens (decodeMessage, defMessage, encodeMessage)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, ZonedTime, getCurrentTime, zonedTimeToUTC)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Data.UUID qualified as UUID
import Data.UUID.V4 (nextRandom)
import Data.Vector qualified as V
import Database.PostgreSQL.Simple (ConnectInfo (..), Connection, Only (..), close, connect, connectPostgreSQL, defaultConnectInfo, execute)
import Database.PostgreSQL.Simple qualified as PGS
import Database.PostgreSQL.Simple.FromField (FromField)
import Database.PostgreSQL.Simple.Migration (MigrationCommand (MigrationDirectory, MigrationInitialization))
import Database.PostgreSQL.Simple.Migration qualified as Migration
import Database.PostgreSQL.Simple.SqlQQ (sql)
import Database.PostgreSQL.Simple.Types (PGArray (..), Query (Query))
import Database.Postgres.Temp (cacheAction, cacheConfig, toConnectionString, withConfig, withDbCache)
import Database.Postgres.Temp qualified as TmpPostgres
import Effectful
import Effectful.Concurrent (runConcurrent)
import Effectful.Dispatch.Dynamic
import Effectful.Error.Static (Error, catchError, runErrorNoCallStack)
import Effectful.Ki qualified as Ki
import Effectful.Labeled (Labeled, runLabeled)
import Effectful.Log (Log)
import Effectful.Reader.Static qualified
import Effectful.Time (Time, runTime)
import Effectful.Time qualified as EffTime
import Effectful.Timeout qualified as Timeout
import Log qualified
import Log.Backend.LogList qualified as LogList
import Log.Data (LogMessage, showLogMessage)
import Log.Logger (mkBulkLogger)
import Lucid qualified
import Models.Apis.Incidents qualified as Incidents
import Models.Apis.Integrations qualified as Integrations
import Models.Apis.Issues qualified as Issues
import Models.Apis.Monitors qualified as Monitors
import Models.Apis.SchemaCatalog qualified as SchemaCatalog
import Models.Projects.ApiKeyScope (ApiKeyScope (..))
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.Telemetry qualified as Telemetry
import Network.GRPC.Common.Protobuf (Proto (..))
import Network.HTTP.Client (createCookieJar, defaultRequest)
import Network.HTTP.Client.Internal (Response (..), ResponseClose (..))
import Network.HTTP.Client.TLS qualified as HCTLS
import Network.HTTP.Types.Status (ok200)
import Network.HTTP.Types.URI (parseQueryText)
import Network.HTTP.Types.Version (http11)
import Network.Minio qualified as Minio
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wreq qualified as W
import OddJobs.Job (Job (..))
import OpenTelemetry.Attributes (Attribute (..), PrimitiveAttribute (..), lookupAttribute)
import OpenTelemetry.Exporter.InMemory.Span (inMemoryListExporter)
import OpenTelemetry.Exporter.OTLP.Span (immutableSpansToProtobuf)
import OpenTelemetry.Instrumentation.Hasql qualified as OHasql
import OpenTelemetry.Propagator.W3CTraceContext (w3cTraceContextPropagator)
import OpenTelemetry.Trace (SpanKind, TracerProvider, getGlobalTracerProvider, setGlobalTracerProvider)
import OpenTelemetry.Trace.Core (ImmutableSpan (spanHot, spanKind, spanTracer), SpanHot (hotAttributes), Tracer (tracerName), TracerProviderOptions (tracerProviderOptionsPropagators), createTracerProvider, emptyTracerProviderOptions)
import Opentelemetry.OtlpServer qualified as OtlpServer
import Pages.BodyWrapper (PageCtx (..))
import Pages.Bots.Slack qualified as SlackBot
import Pages.Charts.Charts qualified as Charts
import Pages.Components (Deferred (..))
import Pages.LogExplorer.Log qualified as Log
import Pages.Settings qualified as Api
import Pkg.Components.Table qualified as Table
import Pkg.Components.Widget qualified as Widget
import Pkg.DeriveUtils (DB, UUIDId (..), mkHasqlPool)
import Pkg.ExtractionWorker qualified as ExtractionWorker
import Pkg.IngestBudget qualified as IngestBudget
import Pkg.LiveTail qualified as LiveTail
import Pkg.QueryCache qualified as QueryCache
import ProcessMessage qualified
import Proto.Opentelemetry.Proto.Collector.Logs.V1.LogsService qualified as LS
import Proto.Opentelemetry.Proto.Collector.Logs.V1.LogsService_Fields qualified as LSF
import Proto.Opentelemetry.Proto.Collector.Metrics.V1.MetricsService qualified as MS
import Proto.Opentelemetry.Proto.Collector.Metrics.V1.MetricsService_Fields qualified as MSF
import Proto.Opentelemetry.Proto.Collector.Trace.V1.TraceService qualified as TS
import Proto.Opentelemetry.Proto.Collector.Trace.V1.TraceService_Fields qualified as TSF
import Proto.Opentelemetry.Proto.Common.V1.Common qualified as PC
import Proto.Opentelemetry.Proto.Common.V1.Common_Fields qualified as PCF
import Proto.Opentelemetry.Proto.Logs.V1.Logs qualified as PL
import Proto.Opentelemetry.Proto.Logs.V1.Logs_Fields qualified as PLF
import Proto.Opentelemetry.Proto.Metrics.V1.Metrics qualified as PM
import Proto.Opentelemetry.Proto.Metrics.V1.Metrics_Fields qualified as PMF
import Proto.Opentelemetry.Proto.Resource.V1.Resource qualified as PR
import Proto.Opentelemetry.Proto.Resource.V1.Resource_Fields qualified as PRF
import Proto.Opentelemetry.Proto.Trace.V1.Trace (Span'Event, Status)
import Proto.Opentelemetry.Proto.Trace.V1.Trace qualified as PT
import Proto.Opentelemetry.Proto.Trace.V1.Trace_Fields qualified as PTF
import Relude
import Relude.Extra.Tuple (toSnd)
import Relude.Unsafe qualified as Unsafe
import Servant qualified
import Servant.API.UVerb (foldMapUnion)
import Servant.Server qualified as ServantS
import Servant.Types.SourceT qualified as Source
import System.Clock (TimeSpec (TimeSpec))
import System.Config (AuthContext (..), DeploymentEnv (Dev), EnvConfig (..), mkTwilioContentSid)
import System.Config qualified as Config
import System.Directory (doesFileExist, getFileSize, listDirectory)
import System.Environment (setEnv)
import System.Envy (DefConfig (..), decodeWithDefaults, fromVar)
import System.IO.Unsafe (unsafePerformIO)
import System.Logging qualified as Logging
import System.Server qualified as Server
import System.Tracing (Tracing)
import System.Tracing qualified as Tracing
import System.Types (ATAuthCtx, ATBackgroundCtx, ATBaseCtx, ActionResult, ApiPrincipal (..), Done (..), Refused (..), RespHeaders, atAuthToBase, atAuthToBaseTest, effToServantHandlerTest, effToServantHandlerTestHTTP)
import Test.Hspec (Expectation, Spec, SpecWith, anyException, around, aroundAll, beforeWith, describe, expectationFailure, it, pendingWith, runIO, sequential, shouldBe, shouldContain, shouldMatchList, shouldNotBe, shouldNotContain, shouldNotSatisfy, shouldReturn, shouldSatisfy, shouldThrow)
import Text.RE.TDFA.Text (ed, (*=~/))
import Unsafe.Coerce (unsafeCoerce)
import Utils (internalAddress, toXXHash)
import Web.ApiHandlers qualified as ApiH
import Web.ApiTypes (ApiActor (..))
import Web.Auth qualified as Auth
import Web.Cookie (SetCookie)
import Web.I18n qualified as I18n
import "base16-bytestring" Data.ByteString.Base16 qualified as B16
import "cryptonite" Crypto.Error (throwCryptoError)
import "cryptonite" Crypto.Hash (SHA256)
import "cryptonite" Crypto.MAC.HMAC qualified as HMAC
import "cryptonite" Crypto.PubKey.Ed25519 qualified as Ed25519


migrationsDirr :: FilePath
migrationsDirr = "./static/migrations/"


-- | Per-file sizes, sorted by name, so a content change that preserves the total
-- size still invalidates the template.
migrationsChecksum :: IO Text
migrationsChecksum = do
  files <- sort <$> listDirectory migrationsDirr
  sizes <- mapM (getFileSize . (migrationsDirr <>)) files
  -- The suffix versions 'ensureTemplateDatabase''s own setup, which a stored template also carries.
  pure $ toText (show (zip files sizes)) <> " retention-off"


-- | A short, filename-safe fingerprint of the migration set.
migrationsFingerprint :: IO Text
migrationsFingerprint = T.take 12 . toXXHash <$> migrationsChecksum


-- | Fixed-seed Ed25519 key: 'signDiscordPayload' signs with it and test configs trust its public half.
testDiscordKey :: Ed25519.SecretKey
testDiscordKey = throwCryptoError $ Ed25519.secretKey $ BS.replicate 32 0x42


testDiscordPublicKeyHex :: Text
testDiscordPublicKeyHex = decodeUtf8 $ B16.encode (BA.convert (Ed25519.toPublic testDiscordKey) :: ByteString)


-- | A Discord interaction body with its signature and timestamp headers.
signDiscordPayload :: ByteString -> Text -> (ByteString, ByteString, ByteString)
signDiscordPayload payload timestamp = (payload, B16.encode $ BA.convert $ Ed25519.sign testDiscordKey (Ed25519.toPublic testDiscordKey) (encodeUtf8 timestamp <> payload), encodeUtf8 timestamp)


testSlackSigningSecret :: Text
testSlackSigningSecret = "test-slack-signing-secret"


-- | Slack's @v0@ request signature under the test signing secret.
signSlackBody :: Text -> ByteString -> Text
signSlackBody timestamp body = "v0=" <> decodeUtf8 (B16.encode $ BA.convert (HMAC.hmac (encodeUtf8 testSlackSigningSecret :: ByteString) ("v0:" <> encodeUtf8 timestamp <> ":" <> body) :: HMAC.HMAC SHA256))


migrate :: TmpPostgres.DB -> IO ()
migrate db = do
  conn <- liftIO $ connectPostgreSQL (TmpPostgres.toConnectionString db)
  initializationRes <- Migration.runMigration conn Migration.defaultOptions MigrationInitialization

  migrationRes <- Migration.runMigration conn Migration.defaultOptions $ MigrationDirectory migrationsDirr
  -- Set nil user as sudo for tests and create test project
  let q =
        [sql| UPDATE users.users SET is_sudo = true WHERE id = '00000000-0000-0000-0000-000000000000';

              INSERT INTO projects.projects (id, title, payment_plan, active, deleted_at, weekly_notif, daily_notif)
              VALUES ('00000000-0000-0000-0000-000000000000', 'Demo Project', 'GraduatedPricing', true, NULL, true, true)
              ON CONFLICT (id) DO UPDATE SET payment_plan = 'GraduatedPricing', active = true, deleted_at = NULL;
              
              INSERT into projects.project_api_keys (active, project_id, title, key_prefix) 
              SELECT True, '00000000-0000-0000-0000-000000000000', 'test', 'z6YeJcRJNH0zy9JOg6ZsQzxM9GHBHdSeu+7ugOpZ9jtR94qV'
              WHERE NOT EXISTS (
                SELECT 1 FROM projects.project_api_keys 
                WHERE key_prefix = 'z6YeJcRJNH0zy9JOg6ZsQzxM9GHBHdSeu+7ugOpZ9jtR94qV'
              );
        |]
  _ <- execute conn q ()
  pass


-- Setup function that spins up a database with the db migrations already executed.
-- source: https://jfischoff.github.io/blog/keeping-database-tests-fast.html
withSetup :: (Pool Connection -> ByteString -> IO ()) -> IO ()
withSetup f = do
  useExternalDB <- lookupEnv "USE_EXTERNAL_DB"
  case useExternalDB of
    Just "true" -> withExternalDBSetup f
    _ -> withLocalSetup f


-- Local setup using tmp-postgres. The callback receives both the postgresql-simple
-- pool and the raw libpq connection string so a parallel hasql pool can be built.
withLocalSetup :: (Pool Connection -> ByteString -> IO ()) -> IO ()
withLocalSetup f = do
  -- Helper to throw exceptions
  let throwE x = either throwIO pure =<< x
  throwE $ withDbCache $ \dbCache -> do
    let combinedConfig =
          cacheConfig dbCache
            <> TmpPostgres.verboseConfig
            <> mempty
              { TmpPostgres.postgresConfigFile =
                  [ ("shared_preload_libraries", "'timescaledb'")
                  , ("max_connections", "200")
                  ]
              }
    dirSize <- sum <$> (listDirectory migrationsDirr >>= mapM (getFileSize . (migrationsDirr <>)))
    migratedConfig <- throwE $ cacheAction ("./.tmp/postgres/" <> show dirSize) migrate combinedConfig
    withConfig migratedConfig $ \db -> do
      let cstr = toConnectionString db
      -- Same per-test budget as withExternalDBSetup: small pool so the parallel
      -- suite stays under Postgres's connection cap (3 pg + 3×2 hasql ≈ 9 per test).
      pool <- newPool (defaultPoolConfig (connectPostgreSQL cstr) close 60 3)
      finally (f pool cstr) (destroyAllResources pool) -- match withExternalDBSetup; no per-example leak


-- The test Postgres comes from DB_HOST and DB_PORT alone, never DATABASE_URL: a local .env points that at production.
testConnInfo :: IO (String -> ConnectInfo)
testConnInfo = do
  host <- fromMaybe "localhost" <$> lookupEnv "DB_HOST"
  port <- maybe (pure 5432) (\p -> maybe (fail $ "DB_PORT is not a port: " <> p) pure (readMaybe p)) =<< lookupEnv "DB_PORT"
  pure \dbName -> defaultConnectInfo{connectHost = host, connectPort = port, connectUser = "postgres", connectPassword = "postgres", connectDatabase = dbName}


-- External database setup using template database approach for better isolation and performance
withExternalDBSetup :: (Pool Connection -> ByteString -> IO ()) -> IO ()
withExternalDBSetup f = do
  connInfo <- testConnInfo
  -- The template name carries the migration set's fingerprint, so two checkouts
  -- with different migrations get different templates instead of dropping and
  -- rebuilding each other's forever. Before this, a branch that added a migration
  -- and a branch that had not would thrash the shared template between them and
  -- every example in both died with `template database ... does not exist` — a
  -- failure that looks exactly like a broken change and is not one.
  migFingerprint <- migrationsFingerprint
  let templateDbName = "monoscope_test_template_" <> migFingerprint

  -- Create or update template database
  ensureTemplateDatabase connInfo templateDbName

  -- Generate unique test database name using UUID (replace hyphens with underscores)
  uuid <- nextRandom
  let testDbName = "monoscope_test_" <> T.replace "-" "_" (show uuid)

  -- Create test database from template (retry on contention)
  masterConn <- connect $ connInfo "postgres"
  -- Jobs and sweeps compare this process's clock with the DB's (odd-jobs polls with
  -- getCurrentTime), so a skewed DB (e.g. under faketime) fails them as if broken.
  hostNow <- getCurrentTime
  [Only skew] <- PGS.query masterConn "SELECT abs(extract(epoch FROM clock_timestamp() - ?::timestamptz))::float8" (Only hostNow)
  when (skew > (300 :: Double)) $ fail $ "test postgres is " <> show (round skew :: Int) <> "s off this machine's clock; restart it with `make timescaledb-docker-tmp`"
  let createFromTemplate attempt = do
        result <- try @SomeException $ execute masterConn (Query $ encodeUtf8 $ "CREATE DATABASE " <> testDbName <> " TEMPLATE " <> templateDbName) ()
        case result of
          Right _ -> pass
          Left e
            | attempt < (3 :: Int)
            , "being accessed by other users" `T.isInfixOf` show e -> do
                -- Terminate connections to template and retry
                void (PGS.query_ masterConn (Query $ encodeUtf8 $ "SELECT pg_terminate_backend(pid) FROM pg_stat_activity WHERE datname = '" <> templateDbName <> "' AND pid <> pg_backend_pid()") :: IO [Only Bool])
                threadDelay (100000 * (attempt + 1))
                createFromTemplate (attempt + 1)
            | otherwise -> throwIO e
  createFromTemplate 0 `finally` close masterConn

  -- Connect to the new test database
  -- Small per-test pool: under `parallel` many test DBs are live at once and the CI
  -- Postgres caps at 100 connections (3 pg + 3×2 hasql ≈ 9 per test).
  pool <- newPool (defaultPoolConfig (connect $ connInfo (toString testDbName)) close 60 3)
  let cstr = PGS.postgreSQLConnectionString $ connInfo (toString testDbName)

  -- Run tests and cleanup
  finally (f pool cstr) $ do
    -- Delete TimescaleDB background jobs before tearing down, so the
    -- scheduler doesn't try to reconnect to a dropped database.
    withResource pool \conn ->
      void (PGS.execute_ conn "SELECT delete_job(job_id) FROM timescaledb_information.jobs WHERE proc_schema = 'apis' OR proc_schema = 'monitors' OR proc_schema = 'tests' OR proc_schema = 'public'" :: IO Int64)
        `Safe.catch` \(_ :: SomeException) -> pass

    -- Close all connections in the pool
    destroyAllResources pool

    -- Give connections time to fully close
    threadDelay 100000 -- 100ms

    -- Forcefully terminate any remaining connections to test database
    masterConn' <- connect $ connInfo "postgres"
    (_ :: [Only Bool]) <-
      PGS.query_
        masterConn'
        (Query $ encodeUtf8 $ "SELECT pg_terminate_backend(pid) FROM pg_stat_activity WHERE datname = '" <> testDbName <> "' AND pid <> pg_backend_pid()")

    -- Now drop the database
    void
      $ execute
        masterConn'
        (Query $ encodeUtf8 $ "DROP DATABASE IF EXISTS " <> testDbName)
        ()
    close masterConn'


-- | Ensure the template database exists and matches the current migrations.
--
-- The template is kept @ALLOW_CONNECTIONS false@ (exactly like Postgres's own
-- @template0@). This is the key to fast tests: TimescaleDB's background-worker
-- scheduler periodically attaches to every DB carrying the extension, and
-- @CREATE DATABASE ... TEMPLATE@ fails outright if *any* session is connected to
-- the source. With connections disabled the scheduler can't attach, so each
-- spec's @CREATE DATABASE@ goes from ~5s of terminate/retry churn to ~0.1s.
--
-- The migration fingerprint is stamped as the template's DB comment (not a table
-- inside it) so cache-invalidation can be checked from the master connection
-- without ever connecting to the locked-down template.
ensureTemplateDatabase :: (String -> ConnectInfo) -> Text -> IO ()
ensureTemplateDatabase connInfo templateDbName = do
  masterConn <- connect $ connInfo "postgres"
  let alter clause = void $ execute masterConn (Query $ encodeUtf8 $ "ALTER DATABASE " <> templateDbName <> " WITH " <> clause) ()

  -- Serialize the check-then-(re)build across parallel examples with a session
  -- advisory lock: only one process builds the template at a time; the rest block
  -- briefly, then find it already built (checksum match) and skip. Without this,
  -- per-example setups race on CREATE/ALTER/COMMENT of the template →
  -- "datname=... already exists" (23505) / "tuple concurrently updated" (XX000).
  -- The lock auto-releases when masterConn closes (incl. on exception via finally).
  flip finally (close masterConn) $ do
    _ <- PGS.query_ masterConn "SELECT pg_advisory_lock(873042)::text" :: IO [Only Text]
    migrationChecksum <- migrationsChecksum

    -- Read the checksum we stamped as the template's DB comment — from master, no
    -- connection to the template (it disallows them). Nothing/mismatch ⇒ (re)build.
    stamped <-
      PGS.query masterConn "SELECT shobj_description(oid, 'pg_database') FROM pg_database WHERE datname = ?" (Only templateDbName)
        :: IO [Only (Maybe Text)]
    let existing = case stamped of [Only c] -> Just c; _ -> Nothing

    when (existing /= Just (Just migrationChecksum)) $ do
      -- Drop a stale template (unlock first: a template DB can't be dropped, and FORCE clears stragglers).
      when (isJust existing) $ do
        alter "IS_TEMPLATE false ALLOW_CONNECTIONS true"
        void $ execute masterConn (Query $ encodeUtf8 $ "DROP DATABASE IF EXISTS " <> templateDbName <> " WITH (FORCE)") ()

      void $ execute masterConn (Query $ encodeUtf8 $ "CREATE DATABASE " <> templateDbName) ()
      -- bracket so templateConn closes even if a migration/seed throws (the template
      -- is then left unstamped, so the next setup rebuilds it).
      Safe.bracket (connect $ connInfo (toString templateDbName)) close $ \templateConn -> do
        _ <- Migration.runMigration templateConn Migration.defaultOptions MigrationInitialization
        _ <- Migration.runMigration templateConn Migration.defaultOptions $ MigrationDirectory migrationsDirr
        -- Retention runs on the server's clock, so it deletes rows dated around 'frozenTime' mid-test.
        void (PGS.query_ templateConn "SELECT remove_retention_policy(format('%I.%I', hypertable_schema, hypertable_name)::regclass)::text FROM timescaledb_information.jobs WHERE proc_name = 'policy_retention'" :: IO [Only (Maybe Text)])
        -- Nil user as sudo + demo project + test API key.
        void
          $ execute
            templateConn
            -- 'GraduatedPricing' is the real paid plan the checkout flow writes (see
            -- createStripeCheckoutSession). payment_plan is open-valued; only "Free"
            -- (case-insensitively, via isFreeTier) is the free tier — and a free-tier demo
            -- project would make manageMembersPostH deactivate non-owner members, breaking
            -- member-management tests (sessionAndProject reads the plan from the session here).
            [sql| UPDATE users.users SET is_sudo = true WHERE id = '00000000-0000-0000-0000-000000000000';

                  INSERT INTO projects.projects (id, title, payment_plan, active, deleted_at, weekly_notif, daily_notif)
                  VALUES ('00000000-0000-0000-0000-000000000000', 'Demo Project', 'GraduatedPricing', true, NULL, true, true)
                  ON CONFLICT (id) DO UPDATE SET payment_plan = 'GraduatedPricing', active = true, deleted_at = NULL;

                  INSERT into projects.project_api_keys (active, project_id, title, key_prefix)
                  SELECT True, '00000000-0000-0000-0000-000000000000', 'test', 'z6YeJcRJNH0zy9JOg6ZsQzxM9GHBHdSeu+7ugOpZ9jtR94qV'
                  WHERE NOT EXISTS (SELECT 1 FROM projects.project_api_keys WHERE key_prefix = 'z6YeJcRJNH0zy9JOg6ZsQzxM9GHBHdSeu+7ugOpZ9jtR94qV');
              |]
            ()

      -- Stamp the checksum (escape quotes defensively) then lock: template + no connections.
      void $ execute masterConn (Query $ encodeUtf8 $ "COMMENT ON DATABASE " <> templateDbName <> " IS '" <> T.replace "'" "''" migrationChecksum <> "'") ()
      alter "IS_TEMPLATE true ALLOW_CONNECTIONS false"


-- | `testSessionHeader` would log a user in and automatically generate a session header
-- which can be reused in subsequent tests
testSessionHeader :: MonadIO m => Pool Connection -> OHasql.TracedPool -> m (Servant.Headers '[Servant.Header "Set-Cookie" SetCookie] Projects.Session)
testSessionHeader pool hpool = do
  pSessId <-
    fst
      <$> Auth.authorizeUserAndPersist Nothing Nothing "firstName" "lastName" "https://placehold.it/500x500" "test@monoscope.tech"
      & runStaticUUID (map (UUID.fromWords 0 0 0) [1 .. 100])
      & runHTTPGolden "./test/golden/"
      & runHasqlPool hpool
      & runTime
      & runEff
      & liftIO

  -- Insert test user into users table
  _ <- liftIO
    $ withResource pool \conn ->
      PGS.execute
        conn
        [sql|UPDATE users.users SET is_sudo = true WHERE id = '00000000-0000-0000-0000-000000000001'|]
        ()

  -- Grant sudo privileges to test user
  _ <- liftIO
    $ withResource pool \conn ->
      PGS.execute
        conn
        [sql|UPDATE users.users SET is_sudo = true WHERE id = '00000000-0000-0000-0000-000000000001'|]
        ()

  -- Create a test project and add it to the user's session
  let testProjectId = UUIDId $ UUID.fromWords 0x12345678 0x9abcdef0 0x12345678 0x9abcdef0
  _ <- liftIO
    $ withResource pool \conn ->
      PGS.execute
        conn
        [sql|INSERT INTO projects.projects (id, title, description, payment_plan, active, deleted_at, weekly_notif, daily_notif)
         VALUES (?, 'Test Project', 'Test Description', 'GraduatedPricing', true, NULL, true, true)
         ON CONFLICT (id) DO UPDATE SET title = 'Test Project', description = 'Test Description', payment_plan = 'GraduatedPricing', active = true, deleted_at = NULL, weekly_notif = true, daily_notif = true|]
        (Only testProjectId)

  -- Add project member permissions (test project and nil UUID project used by many tests)
  _ <- liftIO
    $ withResource pool \conn ->
      PGS.execute
        conn
        [sql|INSERT INTO projects.project_members (project_id, user_id, permission)
         VALUES (?, '00000000-0000-0000-0000-000000000001', 'admin'), ('00000000-0000-0000-0000-000000000000', '00000000-0000-0000-0000-000000000001', 'admin')
         ON CONFLICT (project_id, user_id) DO UPDATE SET permission = 'admin', active = TRUE|]
        (Only testProjectId)

  tp <- liftIO getGlobalTracerProvider
  logger <- liftIO $ Log.mkLogger "test" (const pass)
  runTestEffect pool hpool logger tp (Auth.sessionByID (Just pSessId) "requestID" True "light" I18n.En Nothing Nothing Nothing Auth.ChallengeRedirect)
    & liftIO
    <&> fromRightShow


-- | Refresh a session to pick up any new projects added to the user
refreshSession :: MonadIO m => Pool Connection -> OHasql.TracedPool -> Servant.Headers '[Servant.Header "Set-Cookie" SetCookie] Projects.Session -> m (Servant.Headers '[Servant.Header "Set-Cookie" SetCookie] Projects.Session)
refreshSession pool hpool sessionHeaders = do
  let session = Servant.getResponse sessionHeaders
      pSessId = session.sessionId
  tp <- liftIO getGlobalTracerProvider
  logger <- liftIO $ Log.mkLogger "test" (const pass)
  runTestEffect pool hpool logger tp (Auth.sessionByID (Just pSessId) "requestID" session.isSidebarClosed session.theme session.lang session.environment session.service Nothing Auth.ChallengeRedirect)
    & liftIO
    <&> fromRightShow


fromRightShow :: Show a => Either a b -> b
fromRightShow (Right b) = b
fromRightShow (Left a) = error $ "Unexpected Left value: " <> show a


-- | Test-only equality for ZonedTime, which has no Eq upstream. Compares the
-- instant, so two renderings of the same moment in different zones are equal.
-- Lives here (not in Utils) so it can't leak into production comparisons.
--
-- This was @_ == _ = True@, which made every ZonedTime field of every record
-- compare equal — 'Issues.Issue' alone carries three, so any test asserting on a
-- whole Issue was silently vacuous on all of them.
instance Eq ZonedTime where
  a == b = zonedTimeToUTC a == zonedTimeToUTC b


-- | Default frozen time used in tests
frozenTime :: UTCTime
frozenTime = Unsafe.read "2025-01-01 00:00:00 UTC"


runTestBackground :: UTCTime -> Config.AuthContext -> ATBackgroundCtx a -> IO a
runTestBackground t authCtx action = withSharedLogger \logger ->
  runTestBackgroundWithLogger t logger authCtx action


-- | Run background context and return both notifications and result.
--
-- Backwards-compatible signature: takes a 'UTCTime' which is used to /seed/
-- a fresh mutable clock for this run. Code that wants to advance time
-- inside the run should switch to 'runTestBgClock' and the 'TestClock'
-- helpers ('advanceMinutes', etc.).
runTestBackgroundWithNotifications :: UTCTime -> Log.Logger -> Config.AuthContext -> ATBackgroundCtx a -> IO ([Data.Effectful.Notify.Notification], a)
runTestBackgroundWithNotifications t logger appCtx process = do
  clock <- newTestClock t
  tp <- getGlobalTracerProvider
  runTestBackgroundWithClock tp clock logger appCtx process


-- | Like 'runTestBackgroundWithNotifications' but takes an externally-managed
-- 'TestClock' so callers can advance time across multiple runs in the same
-- spec.
runTestBackgroundWithClock :: TracerProvider -> TestClock -> Log.Logger -> Config.AuthContext -> ATBackgroundCtx a -> IO ([Data.Effectful.Notify.Notification], a)
runTestBackgroundWithClock = runTestBackgroundWithHTTP (runHTTPGolden "./test/golden/")


-- | 'runTestBackgroundWithClock' with the outgoing-HTTP interpreter left to the
-- caller. Jobs that POST to a billing provider must not be run under
-- 'runHTTPGolden' — a cache miss there makes a real request to Stripe or Lemon
-- Squeezy with whatever key the config carries.
runTestBackgroundWithHTTP
  :: (forall x hes. IOE :> hes => Eff (HTTP ': hes) x -> Eff hes x)
  -> TracerProvider
  -> TestClock
  -> Log.Logger
  -> Config.AuthContext
  -> ATBackgroundCtx a
  -> IO ([Data.Effectful.Notify.Notification], a)
runTestBackgroundWithHTTP http tp clock logger appCtx process = do
  notifRef <- newIORef []
  result <-
    process
      & Data.Effectful.Notify.runNotifyTest notifRef
      & Effectful.Reader.Static.runReader appCtx
      & runHasqlPoolSynced clock appCtx.hasqlPool
      & runLabeled @"timefusion" (runHasqlPool appCtx.hasqlTimefusionPool)
      & runMutableTime clock
      & Logging.runLog ("background-job:" <> show appCtx.config.environment) logger appCtx.config.logLevel
      & Tracing.runTracing tp
      & runUUID
      & runNoSleep
      & http
      & ELLM.runLLMGolden (ELLM.LLMTelemetry tp ELLM.SpanOnly appCtx.httpManager) "./test/golden/"
      & CodeReview.runCodeReviewTest (const $ Left "No review agent fixture configured") (const $ Left "No fix agent fixture configured") (const $ Left "No admission agent fixture configured") (const $ Left "No artifact verification fixture configured") (const $ Left "No explanation fixture configured") (const $ Left "No independent fix review fixture configured")
      & Workspace.runWorkspaceTest (\_ _ _ -> Left "No workspace fixture") (\_ _ -> Left Workspace.RegressionUnavailable) (\_ _ -> Left "No prune fixture") (const $ Left "No maintenance fixture")
      & Artifacts.runAgentArtifactsTest (const $ Left Artifacts.StorageUnavailable) (\_ _ -> Left Artifacts.ArtifactUnavailable)
      & runConcurrent
      & Ki.runStructuredConcurrency
      & Timeout.runTimeout
      & Effectful.runEff
  notifications <- reverse <$> readIORef notifRef
  pure (notifications, result)


-- | Run a background job with every outgoing HTTP request recorded rather than
-- sent, returning them as (url, rendered body). The seam for asserting what a
-- job actually submitted to a third party — and for letting a provider call
-- "succeed" in a test without any network.
runTestBgRecordingHTTP :: UTCTime -> TestResources -> ATBackgroundCtx a -> IO ([(Text, LByteString)], a)
runTestBgRecordingHTTP t TestResources{..} action = do
  setTestTime trTestClock t
  reqsRef <- newIORef []
  (notifications, result) <- runTestBackgroundWithHTTP (runHTTPRecord reqsRef) trTracerProvider trTestClock trLogger trATCtx action
  logNotifications trATCtx trLogger notifications
  reqs <- reverse <$> readIORef reqsRef
  pure (reqs, result)


runTestBackgroundWithLogger :: UTCTime -> Log.Logger -> Config.AuthContext -> ATBackgroundCtx a -> IO a
runTestBackgroundWithLogger t logger appCtx process = do
  (notifications, result) <- runTestBackgroundWithNotifications t logger appCtx process
  logNotifications appCtx logger notifications
  pure result


-- | Run an effect action in test context (for non-servant handlers like Auth.sessionByID)
runTestEffect :: Pool Connection -> OHasql.TracedPool -> Log.Logger -> TracerProvider -> (forall es. (DB es, Error ServantS.ServerError :> es, HTTP :> es, Log :> es, Time :> es, Tracing :> es, UUIDEff :> es) => Eff es a) -> IO (Either ServantS.ServerError a)
runTestEffect pool hpool logger tp action = do
  logLevel <- fromMaybe Log.LogTrace . (>>= fromVar) <$> lookupEnv "LOG_LEVEL"
  action
    & runErrorNoCallStack @ServantS.ServerError
    & runHasqlPool hpool
    & runTime
    & Logging.runLog "test" logger logLevel
    & Tracing.runTracing tp
    & runUUID
    & runHTTPWreq
    & runEff


-- | Run a background job action using TestResources.
--
-- Seeds the shared 'trTestClock' to @t@ before running so subsequent
-- 'advanceTestTime' / 'advanceMinutes' / etc. calls (and any further
-- 'runTestBg' in the same spec) observe the advanced clock. SQL queries that go
-- through @app_now()@ see the same clock too, because all test DB access runs
-- under 'runHasqlPoolSynced'.
runTestBg :: UTCTime -> TestResources -> ATBackgroundCtx a -> IO a
runTestBg t TestResources{..} action = do
  setTestTime trTestClock t
  (notifications, result) <- runTestBackgroundWithClock trTracerProvider trTestClock trLogger trATCtx action
  logNotifications trATCtx trLogger notifications
  pure result


-- | Decision models switched on with a test key, each request answered by @reply@; other model calls pass through.
deciding :: (ELLM.LLM :> es, Effectful.Reader.Static.Reader AuthContext :> es, IOE :> es) => (ELLM.Decision -> IO (Map Text ELLM.Answer)) -> Eff es a -> Eff es a
deciding reply =
  Effectful.Reader.Static.local (\ctx -> ctx{config = ctx.config{typesafeApiKey = "ts-test-key-not-real"}})
    . interpose @ELLM.LLM \_ -> \case
      ELLM.Decide _ d -> Right . ELLM.unmetered <$> liftIO (reply d)
      request -> send @ELLM.LLM $ coerce request


-- | Each Noul at @yes@ of its instructions; each Choice on the first option @pick@ accepts, else its first;
-- each Score on its lowest level.
answering :: (Text -> Double) -> (Text -> Bool) -> ELLM.Decision -> Map Text ELLM.Answer
answering yes pick d =
  d.questions <&> \case
    ELLM.Noul i _ -> ELLM.AnswerNoul (yes i)
    ELLM.Choice _ options -> ELLM.AnswerChoice $ Map.fromList $ take 1 $ map (,1) $ filter pick (Map.keys options) <> Map.keys options
    ELLM.Score{} -> ELLM.AnswerScore $ Map.singleton "0" 1


answeringAll :: Double -> ELLM.Decision -> Map Text ELLM.Answer
answeringAll p = answering (const p) (const True)


-- | Like 'runTestBg' but does NOT reset the clock. Use this in multi-tick
-- specs that advance time with 'advanceMinutes' / 'advanceHours' / 'advanceDays'
-- between job runs — otherwise 'runTestBg' would snap the clock back.
runTestBgNoReset :: TestResources -> ATBackgroundCtx a -> IO a
runTestBgNoReset TestResources{..} action = do
  (notifications, result) <- runTestBackgroundWithClock trTracerProvider trTestClock trLogger trATCtx action
  logNotifications trATCtx trLogger notifications
  pure result


-- | Capture notifications without resetting the test clock.
captureNotifs :: TestResources -> ATBackgroundCtx a -> IO ([Data.Effectful.Notify.Notification], a)
captureNotifs TestResources{..} = runTestBackgroundWithClock trTracerProvider trTestClock trLogger trATCtx


-- | Log out notifications gathered during a background run. Lifted out
-- of 'runTestBackgroundWithLogger' so 'runTestBg' can share the format.
logNotifications :: Config.AuthContext -> Log.Logger -> [Data.Effectful.Notify.Notification] -> IO ()
logNotifications appCtx logger notifications =
  forM_ notifications \notification -> do
    let notifInfo = case notification of
          Data.Effectful.Notify.EmailNotification emailData ->
            ("Email" :: Text, Data.Effectful.Notify.receiver emailData, Just (Data.Effectful.Notify.subject emailData))
          Data.Effectful.Notify.SlackNotification slackData ->
            ("Slack" :: Text, slackData.channelId, Nothing :: Maybe Text)
          Data.Effectful.Notify.DiscordNotification discordData ->
            ("Discord" :: Text, discordData.channelId, Nothing :: Maybe Text)
          Data.Effectful.Notify.WhatsAppNotification whatsappData ->
            ("WhatsApp" :: Text, Data.Effectful.Notify.to whatsappData, Just (Data.Effectful.Notify.template whatsappData))
          Data.Effectful.Notify.PagerdutyNotification pdData ->
            ("PagerDuty" :: Text, pdData.dedupKey, Just pdData.summary)
    Log.logInfo "Notification" notifInfo
      & Logging.runLog ("background-job:" <> show appCtx.config.environment) logger appCtx.config.logLevel
      & Effectful.runEff
    Log.logTrace "Notification payload" notification
      & Logging.runLog ("background-job:" <> show appCtx.config.environment) logger appCtx.config.logLevel
      & Effectful.runEff


-- New type to hold all our resources
data TestResources = TestResources
  { trPool :: Pool Connection
  , trConnStr :: ByteString
  -- ^ libpq connection string for the test DB, so tests can stand up extra
  -- pools (e.g. a deliberately-misbehaving TimeFusion pool) against it.
  , trProjectCache :: Cache Projects.ProjectId Projects.ProjectCache
  , trSessAndHeader :: Servant.Headers '[Servant.Header "Set-Cookie" SetCookie] Projects.Session
  , trATCtx :: AuthContext
  , trLogger :: Log.Logger
  , trTracerProvider :: TracerProvider
  , trUUIDRef :: IORef [UUID.UUID]
  -- ^ Pool of deterministic UUIDs shared across handler invocations in one test.
  , trMinioAvailable :: Bool
  -- ^ True if a reachable MinIO/S3 endpoint was probed at setup, the test
  -- bucket exists, and the AuthContext has been configured against it.
  -- Tests that exercise S3 paths should call `requireMinio` to skip
  -- gracefully (`pendingWith`) when this is False.
  , trTestClock :: TestClock
  -- ^ Mutable clock that drives the 'Time' effect inside test runs. Starts
  -- at 'frozenTime'; advance with 'advanceTestTime' / 'advanceMinutes' /
  -- 'advanceHours' / 'advanceDays' to exercise time-dependent behaviour.
  -- @runTestBg t tr@ resets the clock to @t@ at entry so existing tests
  -- that pin a specific time continue to work unchanged.
  }


-- | Advance the test clock by an arbitrary duration. The next 'currentTime'
-- inside an effect run (including SQL queries that call @app_now()@ on a
-- synced connection) sees the new value.
advanceTestTime :: TestResources -> NominalDiffTime -> IO ()
advanceTestTime tr = advanceTime tr.trTestClock


-- | @advanceMinutes tr n@ — convenience for @advanceTestTime tr (n * 60)@.
advanceMinutes :: TestResources -> Int -> IO ()
advanceMinutes tr n = advanceTestTime tr (fromIntegral n * 60)


-- | @advanceHours tr n@ — convenience for @advanceTestTime tr (n * 3600)@.
advanceHours :: TestResources -> Int -> IO ()
advanceHours tr n = advanceTestTime tr (fromIntegral n * 3600)


-- | @advanceDays tr n@ — convenience for @advanceTestTime tr (n * 86400)@.
advanceDays :: TestResources -> Int -> IO ()
advanceDays tr n = advanceTestTime tr (fromIntegral n * 86400)


-- | Probe a MinIO endpoint and ensure the test bucket exists. Returns the
-- (endpoint, accessKey, secretKey, bucket, region) used, or Nothing if the
-- endpoint is unreachable. Idempotent — safe to call repeatedly. Reads
-- MINIO_ENDPOINT / MINIO_ACCESS_KEY / MINIO_SECRET_KEY / MINIO_BUCKET /
-- MINIO_REGION env vars (with sensible defaults for `make minio-local`).
setupTestMinio :: IO (Maybe (Text, Text, Text, Text, Text))
setupTestMinio = do
  endpoint <- toText . fromMaybe "http://127.0.0.1:9000" <$> lookupEnv "MINIO_ENDPOINT"
  accessKey <- toText . fromMaybe "minioadmin" <$> lookupEnv "MINIO_ACCESS_KEY"
  secretKey <- toText . fromMaybe "minioadmin" <$> lookupEnv "MINIO_SECRET_KEY"
  bucket <- toText . fromMaybe "monoscope-test" <$> lookupEnv "MINIO_BUCKET"
  region <- toText . fromMaybe "us-east-1" <$> lookupEnv "MINIO_REGION"
  let creds = Minio.CredentialValue (fromString $ toString accessKey) (fromString $ toString secretKey) Nothing
      conn = Minio.setCreds creds (Minio.setRegion (fromString $ toString region) (fromString $ toString endpoint))
  result <- Safe.try @_ @SomeException $ Minio.runMinio conn $ do
    exists <- Minio.bucketExists (fromString $ toString bucket)
    unless exists $ Minio.makeBucket (fromString $ toString bucket) (Just $ fromString $ toString region)
  case result of
    Right (Right ()) -> pure $ Just (endpoint, accessKey, secretKey, bucket, region)
    _ -> pure Nothing


-- | Inside an `it` body: skip the spec via `pendingWith` if MinIO wasn't
-- reachable during `withTestResources` setup. Use for tests that exercise
-- real S3 round-trips. Pass `pendingWith` itself so this module doesn't
-- need an hspec dependency on its action type.
requireMinio :: TestResources -> (String -> f ()) -> f () -> f ()
requireMinio tr pending action
  | tr.trMinioAvailable = action
  | otherwise = pending "MinIO not reachable — run `make minio-local` (or set MINIO_ENDPOINT)"


-- One process-lifetime bulk logger shared by every example, never shut down.
-- The old per-example `withBulkStdOutLogger` bracket shut its logger down at
-- example end, but the background-job/extraction threads the example spawned keep
-- logging; under `around` + parallel that raced into "attempt to write to a shut
-- down logger" (AssertionFailed) and aborted the whole suite. A single shared
-- logger (log-base loggers are thread-safe) sidesteps the lifecycle entirely.
-- NOINLINE required: without it GHC may re-run the unsafePerformIO and create
-- multiple loggers instead of the single shared CAF.
{-# NOINLINE sharedTestLogger #-}
sharedTestLogger :: Log.Logger
-- tolerantLogger (the production wrapper) swallows write-after-shutdown / flush-thread
-- crashes so a logger hiccup can't take down a parallel worker.
sharedTestLogger = unsafePerformIO $ Logging.tolerantLogger <$> mkBulkLogger "test-stdout-bulk" (mapM_ (putTextLn . showLogMessage Nothing)) pass


withSharedLogger :: (Log.Logger -> m a) -> m a
withSharedLogger act = act sharedTestLogger


-- Compose withSetup with additional IO actions
withTestResources :: (TestResources -> IO ()) -> IO ()
withTestResources f = withSetup $ \pool cstr -> withSharedLogger \logger -> do
  projectCache <- newCache (Just $ TimeSpec (60 * 60) 0)
  projectKeyCache <- newCache (Just $ TimeSpec (60 * 60) 0)
  keyUseStamps <- newCache (Just $ TimeSpec (60 * 60) 0)
  logsPatternCache <- newCache (Just $ TimeSpec (30 * 60) 0) -- Cache for log patterns, 30 minutes TTL
  hostStatsCache <- newCache (Just $ TimeSpec 300 0)
  endpointStatsCache <- newCache (Just $ TimeSpec 300 0)
  rawQueryFlights <- QueryCache.newQueryFlights
  infrastructureCache <- newCache (Just $ TimeSpec 15 0)
  codeBlobCache <- newCache (Just $ TimeSpec (15 * 60) 0)
  repoListCache <- newCache (Just $ TimeSpec (10 * 60) 0)
  tp <- getGlobalTracerProvider
  -- Telemetry lives in TimeFusion only, as in prod: the labeled "timefusion" pool and the
  -- postgres-simple pool charts and user SQL read both point at a real one.
  tfPgUrl <- maybe (fail "TIMEFUSION_PG_TEST_URL is unset: the suite reads a real TimeFusion (make timefusion-start)") (pure . encodeUtf8 . toText) =<< lookupEnv "TIMEFUSION_PG_TEST_URL"
  hasqlMain <- mkHasqlPool 2 cstr
  hasqlJobs <- mkHasqlPool 2 cstr
  hasqlTf <- mkHasqlPool 2 tfPgUrl
  tfChartPool <- newPool $ setNumStripes (Just 1) $ defaultPoolConfig (connectPostgreSQL tfPgUrl) close 60 2
  stampsReceipt <- Config.storeHasReceiptColumn tfChartPool
  sessAndHeader <- testSessionHeader pool hasqlMain

  -- Load .env file for tests (to get OPENAI_API_KEY and other non-database configs)
  _ <- Safe.try (Dotenv.loadFile Dotenv.defaultConfig) :: IO (Either SomeException ())
  -- .env names a real collector; the Pi host's children inherit this environment and must not export test runs.
  setEnv "OTEL_TRACES_EXPORTER" "none"

  -- Load config from environment variables
  envConfig0 <- decodeWithDefaults defConfig
  -- Probe MinIO and populate s3* fields if it's up. Tests that depend on it
  -- gate via `requireMinio`; everything else is unaffected.
  minioInfo <- setupTestMinio
  let (envConfig1, minioReady) = case minioInfo of
        Just (ep, ak, sk, bk, rg) ->
          ( envConfig0
              { s3Endpoint = ep
              , s3AccessKey = ak
              , s3SecretKey = sk
              , s3Bucket = bk
              , s3Region = rg
              }
          , True
          )
        Nothing -> (envConfig0, False)
      -- Bot and billing ingress verify signatures made with the test keys (signSlackBody, signDiscordPayload, BillingSpec).
      -- Tests never use a Kafka broker, whatever KAFKA_BROKERS the local .env sets.
      envConfig = envConfig1{environment = Dev, kafkaBrokers = [], slackSigningSecret = testSlackSigningSecret, slackOpsWebhookUrl = "https://hooks.slack.test/ops", discordPublicKey = testDiscordPublicKeyHex, stripeWebhookSecret = "test-stripe-webhook-secret", lemonSqueezyWebhookSecret = "test-ls-webhook-secret"}
  extractionWorker <- ExtractionWorker.initWorkerState envConfig.extractionWorkerShards envConfig.extractionQueueCapacity
  atomically $ writeTVar extractionWorker.lifecycle ExtractionWorker.Accepting
  traceSessionCache <- QueryCache.newTraceSessionCache
  tfCircuit <- ExtractionWorker.newCircuitBreaker
  demoReadSlots <- newQSem 4
  ingestBudget <- IngestBudget.newIngestBudget
  metricCatalogBuffer <- Telemetry.newMetricCatalogBuffer
  -- Tests are a single process, so the local hub is the honest transport: a test that
  -- registers a subscription and ingests a batch sees the row without a broker.
  liveTailHub <- LiveTail.newHub
  liveTailCache <- LiveTail.newSubCache
  liveTailBuffer <- LiveTail.newRelayBuffer
  let liveTail = LiveTail.Runtime{transport = LiveTail.PostgresRelay, cache = liveTailCache, hub = liveTailHub, relayBuffer = liveTailBuffer, emit = LiveTail.deliver liveTailHub}

  httpManager <- Tracing.newTracedManager HCTLS.tlsManagerSettings
  -- A project's own destinations here are loopback fixtures (MinIO, Git hosts); specs of the refusal build their own.
  (tenantManager, _, _) <- Config.newProbeManagers Config.resolveHost (const False)
  (_, scrapeManager, probeManager) <- Config.newProbeManagers Config.resolveHost internalAddress
  -- MaxMind's published test database: 81.2.69.142 is London, 89.160.20.112 Linköping.
  geoDb <- GeoIP2.openGeoDB "test/fixtures/GeoIP2-City-Test.mmdb"
  let atAuthCtx =
        AuthContext
          httpManager
          tenantManager
          scrapeManager
          probeManager
          pool
          pool
          tfChartPool
          hasqlMain
          hasqlJobs
          hasqlTf
          (Telemetry.TfWrite False stampsReceipt)
          projectCache
          logsPatternCache
          hostStatsCache
          endpointStatsCache
          rawQueryFlights
          infrastructureCache
          codeBlobCache
          repoListCache
          projectKeyCache
          keyUseStamps
          extractionWorker
          traceSessionCache
          tfCircuit
          demoReadSlots
          ingestBudget
          metricCatalogBuffer
          liveTail
          ( envConfig
              { -- Override to ensure test database is used (never production DB from .env)
                databaseUrl = "test-db-connection-from-pool"
              , timefusionPgUrl = "test-db-connection-from-pool"
              , apiKeyEncryptionSecretKey = "monoscope123456123456monoscope12"
              , convertkitApiKey = ""
              , -- Decisions stay off unless a spec opts in ('deciding', or DecisionsSpec's goldens), as in CI.
                typesafeApiKey = ""
              , convertkitApiSecret = ""
              , requestPubsubTopics = ["monoscope-prod-default"]
              , -- Without this the field defaults to "" (no .env in CI), so clientMetadataH's
                -- base64→JSON decode of the pusher service account fails and 500s. "e30=" is base64 of "{}".
                monoscopePusherServiceAccountB64 = bool envConfig.monoscopePusherServiceAccountB64 "e30=" (T.null envConfig.monoscopePusherServiceAccountB64)
              , -- Without this the field defaults to "" (no .env in CI), so DLQ poison
                -- routes to topic "" and the Kafka specs' "otlp_deadletter" lookup finds nothing.
                kafkaDeadLetterTopic = bool envConfig.kafkaDeadLetterTopic "otlp_deadletter" (T.null envConfig.kafkaDeadLetterTopic)
              , enableBackgroundJobs = True
              , enableEventsTableUpdates = True
              , enableDailyJobScheduling = False
              , processedAtCutoff = Unsafe.read "2020-01-01 00:00:00 UTC"
              , -- Fallback values for external services (CI mode without .env)
                -- .env values take priority if set, otherwise use test defaults
                -- Must stay the SID in the committed golden file's name: the golden key is
                -- derived from the request path, so a different fallback asks for a file that
                -- does not exist and the WhatsApp examples die in setup (39de508e2 redacted the
                -- names and contents without moving this default with them).
                twilioAccountSid = bool envConfig.twilioAccountSid "ACREDACTED00000000000000000000000" (T.null envConfig.twilioAccountSid)
              , twilioAuthToken = bool envConfig.twilioAuthToken "test_auth_token_for_tests_only" (T.null envConfig.twilioAuthToken)
              , whatsappFromNumber = bool envConfig.whatsappFromNumber "+15555551234" (T.null envConfig.whatsappFromNumber)
              , whatsappMonitorTemplate = envConfig.whatsappMonitorTemplate <|> mkTwilioContentSid "HX00000000000000000000000000000000"
              , slackConnectBotToken = bool envConfig.slackConnectBotToken "xoxb-test-token-not-real" (T.null envConfig.slackConnectBotToken)
              , discordBotToken = bool envConfig.discordBotToken "test-discord-bot-token" (T.null envConfig.discordBotToken)
              , openaiApiKey = bool envConfig.openaiApiKey "sk-test-key-not-real" (T.null envConfig.openaiApiKey)
              }
          )
          Nothing -- backgroundScope: no app-lifetime ki scope in tests; forkBackground falls back to an untracked fork
          (Just geoDb)
  uuidRef <- newIORef (map (UUID.fromWords 0 0 0) [1 .. 100000])
  testClock <- newTestClock frozenTime
  -- Release the three hasql pools when the example finishes. Under `around`
  -- (per-example resources) they're created once per test; without this each test
  -- leaks ~6 connections, exhausting Postgres's cap across the parallel suite.
  f
    TestResources
      { trPool = pool
      , trConnStr = cstr
      , trProjectCache = projectCache
      , trSessAndHeader = sessAndHeader
      , trATCtx = atAuthCtx
      , trLogger = logger
      , trTracerProvider = tp
      , trUUIDRef = uuidRef
      , trMinioAvailable = minioReady
      , trTestClock = testClock
      }
    -- finally over mapM_ releases every pool even if an earlier release throws
    `finally` (mapM_ OHasql.release ([hasqlMain, hasqlJobs, hasqlTf] :: [OHasql.TracedPool]) `finally` destroyAllResources tfChartPool)


toServantResponse :: TestResources -> ATAuthCtx (RespHeaders a) -> IO (RespHeaders a, a)
toServantResponse tr k = toSnd Servant.getResponse <$> runAuthHandler tr k


-- | Run an authenticated handler of any response type (e.g. a bare @Location@ redirect).
runAuthHandler :: TestResources -> ATAuthCtx a -> IO a
runAuthHandler TestResources{..} k = do
  tp <- getGlobalTracerProvider
  ( atAuthToBase trSessAndHeader k
      & effToServantHandlerTest trTestClock trUUIDRef trATCtx trLogger tp
      & ServantS.runHandler
    )
    <&> fromRightShow


-- | Run a handler as a signed-in, non-sudo user who is not a member of @pid@'s project
-- (membership is dropped first) and assert 'Projects.sessionAndProject' turned it away.
-- Membership is enforced per handler, not by the router, so each handler needs this guard.
assertNonMemberDenied :: TestResources -> Projects.ProjectId -> ATAuthCtx a -> IO ()
assertNonMemberDenied tr pid k = do
  withResource tr.trPool \conn -> void $ PGS.execute conn [sql|DELETE FROM projects.project_members WHERE project_id = ?|] (Only pid)
  try (runAuthHandler tr{trSessAndHeader = tr.trSessAndHeader <&> field @"user" . field @"isSudo" .~ False} k >>= evaluateWHNF) >>= \case
    Left (ErrorCall msg) -> toText msg `shouldSatisfy` T.isInfixOf "missingProjectPermission"
    Right _ -> expectationFailure "a non-member was served another project's data"


-- | A handler's status: 200, or the code of the 'ServantS.ServerError' it threw.
httpStatus :: TestResources -> ATAuthCtx a -> IO Int
httpStatus tr k = runAuthHandler tr $ catchError @ServantS.ServerError (k $> 200) (\_ err -> pure err.errHTTPCode)


-- | Set the session user's role on @pid@.
setRole :: TestResources -> Projects.ProjectId -> ProjectMembers.Permissions -> IO ()
setRole tr pid role = dbExec tr [sql|UPDATE projects.project_members SET permission = ? WHERE project_id = ? AND user_id = ?|] (role, pid, (Servant.getResponse tr.trSessAndHeader).user.id)


testServant :: TestResources -> ATAuthCtx (RespHeaders a) -> IO (RespHeaders a, a)
testServant = toServantResponse


-- | Like testServant but also captures notifications sent during handler execution.
-- A handler error throws here, so a rejected request cannot pass as "sent nothing".
testServantWithNotifications :: TestResources -> ATAuthCtx (RespHeaders a) -> IO ([Data.Effectful.Notify.Notification], (RespHeaders a, a))
testServantWithNotifications TestResources{..} k = do
  tp <- getGlobalTracerProvider
  notifRef <- newIORef []
  headersResp <-
    atAuthToBaseTest notifRef trSessAndHeader k
      & effToServantHandlerTest trTestClock trUUIDRef trATCtx trLogger tp
      & ServantS.runHandler
      >>= either (fail . ("Servant error: " <>) . show) pure
  notifications <- reverse <$> readIORef notifRef
  pure (notifications, (headersResp, Servant.getResponse headersResp))


-- | Run a base context handler (like webhookPostH, replayPostH) in test context.
-- UUIDs come from the example-scoped pool, so ids persisted by successive handler
-- calls in one test stay distinct (a per-call pool re-issued the same ids).
toBaseServantResponse :: TestResources -> ATBaseCtx a -> IO a
toBaseServantResponse TestResources{..} k = do
  tp <- getGlobalTracerProvider
  k
    & effToServantHandlerTest trTestClock trUUIDRef trATCtx trLogger tp
    & ServantS.runHandler
    >>= either (fail . ("Servant error: " <>) . show) pure


-- | Like 'toBaseServantResponse' but records outgoing HTTP requests instead of
-- golden-replaying them, returning them as (url, rendered body) alongside the
-- result — the seam for asserting what a handler actually sent.
runAsBaseRecordingHTTP :: TestResources -> ATBaseCtx a -> IO ([(Text, LByteString)], a)
runAsBaseRecordingHTTP TestResources{..} k = do
  tp <- getGlobalTracerProvider
  reqsRef <- newIORef []
  r <-
    ( k
        & effToServantHandlerTestHTTP (runHTTPRecord reqsRef) trTestClock trUUIDRef trATCtx trLogger tp
        & ServantS.runHandler
    )
      <&> fromRightShow
  reqs <- reverse <$> readIORef reqsRef
  pure (reqs, r)


-- | Run a query effect (like Charts.queryMetrics) in test context
-- This is for effects that return data directly (not wrapped in RespHeaders)
-- Uses frozen time to match background job context
runQueryEffect :: TestResources -> (forall es. (DB es, Effectful.Reader.Static.Reader AuthContext :> es, Error ServantS.ServerError :> es, IOE :> es, Labeled "timefusion" Hasql :> es, Log :> es, Time :> es, Tracing :> es, UUIDEff :> es) => Eff es a) -> IO a
runQueryEffect TestResources{..} action = do
  tp <- getGlobalTracerProvider
  withSharedLogger \logger ->
    action
      & runStaticUUIDRef trUUIDRef
      & runErrorNoCallStack @ServantS.ServerError
      & Effectful.Reader.Static.runReader trATCtx
      & runLabeled @"timefusion" (runHasqlPool trATCtx.hasqlTimefusionPool)
      & runHasqlPoolSynced trTestClock trATCtx.hasqlPool
      & runMutableTime trTestClock
      & Logging.runLog "test" logger trATCtx.config.logLevel
      & Tracing.runTracing tp
      & runEff
      <&> fromRightShow


-- | The project's row, failing the example when it is missing.
projectOf :: TestResources -> Projects.ProjectId -> IO Projects.Project
projectOf tr pid = runQueryEffect tr (Projects.projectById pid) >>= maybe (fail $ "project missing: " <> toString pid.toText) pure


-- | Hasql twin of `runQueryEffect`.
-- | Acknowledge one issue indefinitely at the current (test) clock — the shape
-- specs need when they only want an issue out of the Inbox and silenced.
ackIssue :: (DB es, Time :> es) => Projects.ProjectId -> Projects.UserId -> Issues.IssueId -> Eff es ()
ackIssue pid uid iid = do
  now <- EffTime.currentTime
  void $ Issues.setAckState pid [iid] $ Just Issues.AckSet{at = now, by = Just uid, window = Issues.AckIndefinite}


runHasqlEffect :: TestResources -> (forall es. (Effectful.Reader.Static.Reader AuthContext :> es, Error ServantS.ServerError :> es, Hasql :> es, IOE :> es, Time :> es) => Eff es a) -> IO a
runHasqlEffect TestResources{..} action = do
  action
    & runErrorNoCallStack @ServantS.ServerError
    & Effectful.Reader.Static.runReader trATCtx
    & runHasqlPoolSynced trTestClock trATCtx.hasqlPool
    & runMutableTime trTestClock
    & runEff
    <&> fromRightShow


msg1 :: Text -> AE.Value
msg1 timestamp =
  [aesonQQ|{"duration":476434,
            "host":"172.31.29.11",
            "method":"GET",
            "path_params":{},
            "project_id":"00000000-0000-0000-0000-000000000000",
            "proto_minor":1,
            "proto_major":1,"query_params":{},
            "raw_url":"/","referer":"","request_body":"e30=",
            "request_headers":{
              "connection":["upgrade"],"host":["172.31.29.11"],
              "x-real-ip":["172.31.81.1"],"x-forwarded-for":["172.31.81.1"],
              "user-agent":["ELB-HealthChecker/2.0"],"accept-encoding":["gzip, compressed"]},
              "response_body":"V2VsY29tZSB0byBSZXRhaWxsb29w","response_headers":{"x-powered-by":["Express"],
              "vary":["Origin"],"access-control-allow-credentials":["true"],"content-type":["text/html; charset=utf-8"],
              "content-length":["21"],"etag":["W/\"15-2rFUmgZR2gmQik/+S8kDb7KSIZk\""]
            },
            "sdk_type":"JsExpress",
            "status_code":200,
            "timestamp": #{timestamp},
            "url_path":"/","errors":[],"tags":[]}
      |]


msg2 :: Text -> AE.Value
msg2 timestamp =
  [aesonQQ|{"timestamp": #{timestamp},
            "request_headers":{
                "Accept":["application/json, text/plain, */*"],
                "Accept-Encoding":["gzip, deflate, br"],
                "Accept-Language":["en-US,en;q=0.9"],"Access-Control-Allow-Headers":["Content-Type"],
                "Access-Control-Allow-Origin":["*"],"Authorization":["Bearer null"],"Content-Length":["62"],
                "Content-Type":["application/json"],"Forwarded":["for=\"[2a01:4b00:f65f:0:59b2:efe6:d68b:691c]\";proto=https"],
                "Origin":["https://test-admin-git-selectbox-daemon-team.vercel.app"],
                "Referer":["https://test-admin-git-selectbox-daemon-team.vercel.app/"],
                "Sec-Ch-Ua":["\"Google Chrome\";v=\"117\", \"Not;A=Brand\";v=\"8\", \"Chromium\";v=\"117\""],
                "Sec-Ch-Ua-Mobile":["?0"],"Sec-Ch-Ua-Platform":["\"macOS\""],"Sec-Fetch-Dest":["empty"],
                "Sec-Fetch-Mode":["cors"],"Sec-Fetch-Site":["cross-site"],
                "Traceparent":["00-064f45d39dadb50679db4755b295ff84-e79ae1ef6a4e42c0-00"],
                "User-Agent":["Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/117.0.0.0 Safari/537.36"],
                "X-Cloud-Trace-Context":["064f45d39dadb50679db4755b295ff84/16688899787571741376"],
                "X-Forwarded-For":["2a01:4b00:f65f:0:59b2:efe6:d68b:691c"],"X-Forwarded-Proto":["https"]},
                "query_params":{},"path_params":{},"response_headers":{"Access-Control-Allow-Credentials":["true"],
                "Access-Control-Allow-Origin":["*"],
                "Access-Control-Expose-Headers":["Content-Length,Authorization,X-Access-Token,X-Refresh-Token,Content-Type"],
                "Content-Type":["application/json; charset=utf-8"]},"method":"POST","sdk_type":"GoGin","host":"api.test.com",
                "raw_url":"/api/v1/user/login","referer":"https://test-admin-git-selectbox-daemon-team.vercel.app/",
            "project_id":"00000000-0000-0000-0000-000000000000","url_path":"/api/v1/user/login",
            "response_body":"eyJlcnJvcnMiOiJjcnlwdG8vYmNyeXB0OiBoYXNoZWRQYXNzd29yZCBpcyBub3QgdGhlIGhhc2ggb2YgdGhlIGdpdmVuIHBhc3N3b3JkIiwibWVzc2FnZSI6ImludmFsaWQgY3JlZGVudGlhbHMiLCJzdGF0dXMiOiJVbnByb2Nlc3NhYmxlIEVudGl0eSIsInRpbWVzdGFtcCI6Ik1vbmRheSwgMTYtT2N0LTIzIDIxOjQ3OjQxIFVUQyJ9",
            "request_body":"eyJwYXNzd29yZCI6IltDTElFTlRfUkVEQUNURURdIiwidXNlcm5hbWUiOiJhZG1pbkBncm92ZXBheS5jby51ayJ9",
            "proto_minor":1,
            "status_code":422,"proto_major":1,"duration":103636077}
        |]


testRequestMsgs :: TestRequestMessages
testRequestMsgs =
  RequestMessages
    { reqMsg1 = msg1
    , reqMsg2 = msg2
    }


data TestRequestMessages = RequestMessages
  { reqMsg1 :: Text -> AE.Value
  , reqMsg2 :: Text -> AE.Value
  }


-- FIXME: rename to some clearer. like toRequestMessage.
-- convert is too general
convert :: AE.Value -> Maybe ProcessMessage.RequestMessage
convert val = case AE.fromJSON val of
  AE.Success p -> Just p
  AE.Error _ -> Nothing


-- | Get all pending background jobs without executing them
-- This is useful for assertions and debugging in tests
getPendingBackgroundJobs :: AuthContext -> IO (V.Vector (Job, BackgroundJobs.BgJobs))
getPendingBackgroundJobs authCtx = do
  jobs <- withResource authCtx.pool getBackgroundJobs
  V.forM jobs \job -> do
    bgJob <- BackgroundJobs.throwParsePayload job
    pure (job, bgJob)


runAllBackgroundJobs :: UTCTime -> AuthContext -> IO (V.Vector Job)
runAllBackgroundJobs t authCtx = do
  jobs <- withResource authCtx.pool getBackgroundJobs
  withSharedLogger \logger ->
    -- Run jobs concurrently using Ki structured concurrency
    runEff $ runConcurrent $ Ki.runStructuredConcurrency $ Ki.scoped \scope -> do
      threads <- V.forM jobs $ \job -> Ki.fork scope $ liftIO $ testJobsRunner t logger authCtx job
      V.forM_ threads $ Ki.atomically . Ki.await
  pure jobs


-- | Run background jobs matching a predicate
-- Useful for running only specific job types in tests
runBackgroundJobsWhere :: UTCTime -> AuthContext -> (BackgroundJobs.BgJobs -> Bool) -> IO (V.Vector Job)
runBackgroundJobsWhere t authCtx predicate = do
  jobs <- withResource authCtx.pool getBackgroundJobs
  jobsWithParsed <- V.forM jobs \job -> do
    bgJob <- BackgroundJobs.throwParsePayload job
    pure (job, bgJob)
  let filteredJobs = V.filter (\(_, bgJob) -> predicate bgJob) jobsWithParsed
  withSharedLogger \logger ->
    -- Run filtered jobs concurrently using Ki structured concurrency
    runEff $ runConcurrent $ Ki.runStructuredConcurrency $ Ki.scoped \scope -> do
      threads <- V.forM filteredJobs $ \(job, _) -> Ki.fork scope $ liftIO $ testJobsRunner t logger authCtx job
      V.forM_ threads $ Ki.atomically . Ki.await
  pure $ V.map fst filteredJobs


-- Test version of jobsRunner that uses the test notification runner
testJobsRunner :: UTCTime -> Log.Logger -> Config.AuthContext -> Job -> IO ()
testJobsRunner t logger authCtx job = Relude.when authCtx.config.enableBackgroundJobs $ do
  bgJob <- BackgroundJobs.throwParsePayload job
  void $ runTestBackgroundWithLogger t logger authCtx (BackgroundJobs.processBackgroundJob authCtx bgJob)


getBackgroundJobs :: Connection -> IO (V.Vector Job)
getBackgroundJobs conn = V.fromList <$> PGS.query conn q ()
  where
    q = [sql|SELECT id, created_at, updated_at, run_at, status, payload,last_error, attempts, locked_at, locked_by FROM (SELECT * FROM background_jobs UNION ALL SELECT * FROM background_jobs_long) jobs|]


-- | The loaded body of a deferred response. A shell here means the handler skipped the query
-- the test is asserting on, which is a failure worth naming rather than a pattern-match crash.
deferredBody :: Deferred a -> IO a
deferredBody = \case
  DeferredBody body -> pure body
  DeferredShell{} -> fail "handler answered with the deferred shell; expected the loaded body"


-- | A handler's response rendered to HTML.
shellHtml :: Lucid.ToHtml a => TestResources -> ATAuthCtx (RespHeaders a) -> IO Text
shellHtml tr render = renderT . snd <$> testServant tr render


reswapOf :: RespHeaders a -> Maybe Text
reswapOf h = case Servant.lookupResponseHeader @"HX-Reswap" h of
  Servant.Header v -> Just v
  _ -> Nothing


-- | A random 32-hex-char trace/span id.
hexId :: IO Text
hexId = T.replace "-" "" . UUID.toText <$> nextRandom


renderT :: Lucid.ToHtml a => a -> Text
renderT = toStrict . Lucid.renderText . Lucid.toHtml


-- | A handler's typed payload, for specs that assert on data rather than headers.
call :: Answer r => TestResources -> ATAuthCtx r -> IO (Payload r)
call tr = fmap answerPayload . runAuthHandler tr


-- | What a handler answer carries once the transport wrapper is stripped.
class Answer r where
  type Payload r
  answerPayload :: r -> Payload r


instance Answer (Servant.Headers hs a) where
  type Payload (Servant.Headers hs a) = a
  answerPayload = Servant.getResponse


instance Answer (ActionResult e a) where
  type Payload (ActionResult e a) = Either e a
  answerPayload = foldMapUnion (Proxy @(Settled e a)) settled


-- | Which alternative an action answered with.
class Settled e a x where settled :: x -> Either e a


instance Settled e a (RespHeaders (Done a)) where settled (Servant.getResponse -> Done a) = Right a
instance Settled e a (RespHeaders (Refused e)) where settled (Servant.getResponse -> Refused e) = Left e


-- | The page of a full table response; a rows-only (load-more) fragment fails the test.
tablePage :: Table.TableResponse a -> IO (PageCtx (Table.Table a))
tablePage = \case
  Table.TablePage p -> pure p
  Table.TableRowsOnly _ -> fail "expected a full table page"


-- | A Slack install for @pid@ in workspace @teamId@, alerting to @C_NOTIF_CHANNEL@ through the everyone team.
setupSlackData :: TestResources -> Projects.ProjectId -> Text -> IO ()
setupSlackData tr pid teamId = runTestBg frozenTime tr do
  void $ Integrations.insertAccessToken pid teamId "C_NOTIF_CHANNEL" ("Test Workspace " <> teamId) "x-bot-token" "test-channel" "https://hooks.slack.com/services/test" Nothing
  void $ ProjectMembers.addSlackChannelToEveryoneTeam pid "C_NOTIF_CHANNEL"


-- | 'setupSlackData' whose requester @U0123ABCDEF@ is linked to the test user.
setupLinkedSlackData :: TestResources -> Projects.ProjectId -> Text -> IO ()
setupLinkedSlackData tr pid teamId = do
  setupSlackData tr pid teamId
  dbExec tr [sql|UPDATE apis.slack SET scopes = ARRAY['assistant:write', 'chat:write'] WHERE project_id = ?|] (Only pid)
  dbExec tr [sql|INSERT INTO apis.slack_identities (team_id, slack_user_id, user_id, project_id) VALUES (?, 'U0123ABCDEF', ?, ?)|] (teamId, (Servant.getResponse tr.trSessAndHeader).user.id, pid)


-- | Slash command @cmd@ with @query@ from @U0123ABCDEF@ in channel @C0123ABCDEF@ of workspace @teamId@.
slackInteraction :: Text -> Text -> Text -> SlackBot.SlackInteraction
slackInteraction cmd query teamId = SlackBot.SlackInteraction teamId cmd query ("https://hooks.slack.com/commands/" <> teamId <> "/response") "T.13579.1234567890.abcdef1234567890abcdef1234567890" "C0123ABCDEF" "general" "U0123ABCDEF"


setupDiscordData :: TestResources -> Projects.ProjectId -> Text -> IO ()
setupDiscordData tr pid guildId = dbExec tr [sql|INSERT INTO apis.discord (project_id, guild_id) VALUES (?,?) ON CONFLICT (project_id) DO UPDATE SET guild_id = EXCLUDED.guild_id|] (pid, guildId)


-- | The app's config with a usable GitHub App identity.
githubApp :: TestResources -> IO EnvConfig
githubApp tr = do
  -- Throwaway RSA fixture generated only for these JWT tests; never registered with a GitHub App.
  pem <- readFileBS "test/fixtures/github-app-test.pem"
  pure tr.trATCtx.config{githubAppId = "123", githubAppName = "monoscope-bot", githubAppPrivateKey = extractBase64 $ B64.encodeBase64 pem}


-- | Override the bodies of the responses @fixture@ answers; every request is still recorded.
withHTTPResponses :: (HTTP :> es, IOE :> es) => (W.Options -> String -> IO (Maybe LByteString)) -> Eff es a -> Eff es a
withHTTPResponses fixture = interpose @HTTP \_ -> \case
  GetWith opts url -> send (GetWith opts url) >>= respond opts url
  Get url -> send (Get url) >>= respond W.defaults url
  Post url value -> send (Post url value) >>= respond W.defaults url
  Put url value -> send (Put url value) >>= respond W.defaults url
  Patch url value -> send (Patch url value) >>= respond W.defaults url
  Delete url -> send (Delete url) >>= respond W.defaults url
  PostWith opts url value -> send (PostWith opts url value) >>= respond opts url
  PutWith opts url value -> send (PutWith opts url value) >>= respond opts url
  PatchWith opts url value -> send (PatchWith opts url value) >>= respond opts url
  DeleteWith opts url -> send (DeleteWith opts url) >>= respond W.defaults url
  RequestWith m opts url body -> send (RequestWith m opts url body) >>= respond opts url
  where
    respond opts url response = maybe response (\value -> response & W.responseBody .~ value) <$> liftIO (fixture opts url)


-- | Accept a signed Slack event through the real endpoint and return its receipt.
receiveSlackEvent :: TestResources -> AE.Value -> IO (UUIDId "slack_event")
receiveSlackEvent tr payload = do
  ts <- show @Text . floor @_ @Integer . utcTimeToPOSIXSeconds <$> getTestTime tr.trTestClock
  let body = toStrict $ AE.encode payload
  void $ toBaseServantResponse tr $ SlackBot.slackEventsPostH body (Just ts) (Just $ signSlackBody ts body)
  dbOne tr [sql|SELECT id FROM apis.slack_events WHERE team_id = (?::jsonb)->>'team_id' AND event_id = (?::jsonb)->>'event_id'|] (payload, payload)


-- | The signed callback envelope every Slack event arrives in.
slackCallbackEnvelope :: Text -> Text -> AE.Value -> AE.Value
slackCallbackEnvelope teamId eventId event = AE.object ["type" .= ("event_callback" :: Text), "team_id" .= teamId, "api_app_id" .= ("A_TEST" :: Text), "event_id" .= eventId, "event" .= event]


-- | Slack's echo of an incident root message we posted, carrying its root id in metadata.
slackRootEvent :: Text -> Text -> Text -> Incidents.SlackRootId -> Text -> Text -> AE.Value
slackRootEvent eventId workspace channel rootId timestamp authorApp =
  slackCallbackEnvelope workspace eventId
    $ AE.object
      [ "type" .= ("message" :: Text)
      , "subtype" .= ("bot_message" :: Text)
      , "bot_id" .= ("B_TEST" :: Text)
      , "app_id" .= authorApp
      , "text" .= ("Monitor alert" :: Text)
      , "channel" .= channel
      , "ts" .= timestamp
      , "metadata" .= AE.object ["event_type" .= ("monoscope_incident_root" :: Text), "event_payload" .= AE.object ["root_id" .= rootId]]
      ]


-- | Raw SQL for fixtures and for state no handler exposes, on the test clock so
-- @app_now()@ triggers stamp test time rather than wall time.
dbExec :: PGS.ToRow q => TestResources -> PGS.Query -> q -> IO ()
dbExec tr q args = withClockedConn tr \conn -> void $ PGS.execute conn q args


dbQuery :: forall q r. (PGS.FromRow r, PGS.ToRow q) => TestResources -> PGS.Query -> q -> IO [r]
dbQuery tr q args = withClockedConn tr \conn -> PGS.query conn q args


-- | Slack creds on the everyone team plus error alerts, so notify paths don't short-circuit. Idempotent.
seedSlackChannel :: TestResources -> IO ()
seedSlackChannel tr =
  forM_
    [ [sql| INSERT INTO apis.slack (project_id, team_id, channel_id, team_name, bot_token) VALUES (?, 'T_TEST', 'C_TEST', 'TestTeam', 'xoxb-test')
            ON CONFLICT (project_id) DO UPDATE SET channel_id = 'C_TEST', bot_token = 'xoxb-test' |]
    , [sql| UPDATE projects.teams SET slack_channels = ARRAY['C_TEST']::text[], disabled_channels = '{}' WHERE project_id = ? AND is_everyone = TRUE AND deleted_at IS NULL |]
    , [sql| UPDATE projects.projects SET error_alerts = true WHERE id = ? |]
    ]
    \q -> dbExec tr q (Only testPid)


withClockedConn :: TestResources -> (Connection -> IO a) -> IO a
withClockedConn tr f = withResource tr.trPool \conn -> do
  now <- getTestTime tr.trTestClock
  void $ PGS.query @_ @(Only Text) conn "SELECT set_config('app.current_time', ?::timestamptz::text, false)" (Only now)
  f conn


-- | The single column of the single row a query returns: a count, or an @INSERT … RETURNING@.
dbOne :: forall q r. (FromField r, PGS.ToRow q) => TestResources -> PGS.Query -> q -> IO r
dbOne tr q = singleRow <=< dbQuery tr q


-- | 'dbOne' on the store that holds telemetry (see 'telemetryDbExec').
telemetryDbOne :: forall q r. (FromField r, PGS.ToRow q) => TestResources -> PGS.Query -> q -> IO r
telemetryDbOne tr q = singleRow <=< telemetryDbQuery tr q


singleRow :: [Only r] -> IO r
singleRow = \case
  [Only r] -> pure r
  rows -> fail $ "expected one row, got " <> show (length rows)


-- | An @apis.issues@ row; 'issueSeed' fills the columns most fixtures leave alone.
data IssueSeed = IssueSeed
  { pid :: Projects.ProjectId
  , issueType :: Issues.IssueType
  , title :: Text
  , hash :: Text
  , service :: Maybe Text
  , environment :: Maybe Text
  , payload :: AE.Value
  , at :: UTCTime
  }


issueSeed :: Issues.IssueType -> Text -> IssueSeed
issueSeed ty h = IssueSeed testPid ty h h Nothing Nothing (AE.object []) frozenTime


seedIssue :: TestResources -> IssueSeed -> IO Issues.IssueId
seedIssue tr s =
  UUIDId
    <$> dbOne
      tr
      [sql| INSERT INTO apis.issues (project_id, issue_type, title, target_hash, service, environment, issue_data, created_at, updated_at)
            VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?) RETURNING id |]
      (s.pid, s.issueType, s.title, s.hash, s.service, s.environment, s.payload, s.at, s.at)


countIssues :: TestResources -> Issues.IssueType -> IO Int
countIssues tr ty = dbOne tr [sql| SELECT count(*)::int FROM apis.issues WHERE project_id = ? AND issue_type = ? |] (testPid, ty)


-- | Empty the schema-learning tables for these projects, creating any project row they lack
-- (catalog, summary and anomaly inserts reference it).
resetSchemaLearning :: TestResources -> [Projects.ProjectId] -> IO ()
resetSchemaLearning tr pids = do
  dbExec
    tr
    [sql| INSERT INTO projects.projects (id, title, payment_plan, active, deleted_at, weekly_notif, daily_notif)
                  SELECT id, 'test', 'Free', true, NULL, false, false FROM unnest(?::uuid[]) AS id ON CONFLICT (id) DO NOTHING |]
    (Only arr)
  forM_ @[] ["schema_catalog", "schema_summary", "anomalies"] \t -> dbExec tr ("DELETE FROM apis." <> t <> " WHERE project_id = ANY(?::uuid[])") (Only arr)
  where
    arr = PGArray pids


-- | Snapshot @test/golden/html/<name>.html@, one tag per line, so the diff is reviewable.
-- UUIDs, trace ids, issue numbers and gzipped widget blobs (their bytes follow the platform's
-- zlib) are scrubbed to keep it stable. Issue numbers gap
-- because the seq-num trigger (migration 0051) consumes one per upsert attempt, a known
-- product bug this scrub does not fix.
goldenHtml :: Lucid.ToHtml a => FilePath -> a -> Expectation
goldenHtml name html =
  goldenText ("html/" <> name <> ".html")
    $ T.replace "><" ">\n<" (renderT html)
    *=~/ [ed|widgetZ=[A-Za-z0-9_=-]+///widgetZ=<gz>|]
    *=~/ [ed|[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}///<uuid>|]
    *=~/ [ed|[0-9a-f]{32,}///<hex>|]
    *=~/ [ed|>#[0-9]+///>#<n>|]


-- | A golden of raw HTML fragments, e.g. from 'elementsWith', one per line.
goldenParts :: FilePath -> [Text] -> Expectation
goldenParts name = goldenHtml name . Lucid.toHtmlRaw @Text . unlines


-- | Compare against @test/golden/<path>@; @UPDATE_SNAPSHOTS=true@ (re)writes it, a missing file fails.
-- Deliberately not @UPDATE_GOLDEN@, which also switches HTTP/LLM goldens to live recording.
goldenText :: FilePath -> Text -> Expectation
goldenText name actual = do
  let path = "./test/golden/" <> name
  update <- (== Just "true") <$> lookupEnv "UPDATE_SNAPSHOTS"
  exists <- doesFileExist path
  if
    | update -> writeFileText path actual
    | exists -> readFileBS path >>= (actual `shouldBe`) . decodeUtf8
    | otherwise -> expectationFailure $ "missing golden " <> path <> "; rerun with UPDATE_SNAPSHOTS=true"


-- | Every frame a streaming handler emitted, or the stream's own error.
streamFrames :: Servant.Headers hs (Servant.SourceIO a) -> IO (Either String [a])
streamFrames = runExceptT . Source.runSourceT . Servant.getResponse


-- | The payload of a stream's single @complete@ frame, decoded; fails the test otherwise.
completeFrame :: AE.FromJSON b => Servant.Headers hs (Servant.SourceIO AE.Value) -> IO b
completeFrame response = do
  frames <- streamFrames response >>= either fail pure
  case [v | AE.Object frame <- frames, AEKM.lookup "type" frame == Just (AE.String "complete"), Just v <- [AEKM.lookup "data" frame]] of
    [value] -> case AE.fromJSON value of
      AE.Success decoded -> pure decoded
      AE.Error err -> fail err
    _ -> fail $ "missing stream completion: " <> show frames


-- | Drain all queued extraction batches synchronously, then flush drain
-- buffers and run pattern extraction.
drainExtractionWorker :: TestResources -> IO ()
drainExtractionWorker TestResources{..} = do
  let shards = V.toList trATCtx.extractionWorker.shards
  for_ shards \shard ->
    drainQueue shard.ingressQ \batch ->
      runTestBackgroundWithLogger frozenTime trLogger trATCtx $ BackgroundJobs.processEagerBatch batch shard
  now <- getCurrentTime
  ExtractionWorker.forceFlushAllBuffers trATCtx.extractionWorker now
  for_ shards \shard ->
    drainQueue
      shard.drainFlushQ
      (runTestBackgroundWithLogger frozenTime trLogger trATCtx . BackgroundJobs.flushDrainTask shard)
  -- Persist the schema-learning catalog's dirty entries (and enqueue
  -- NewAnomaly jobs). In prod runSchemaFlusherFiber does this on a timer;
  -- in tests we have to drive it explicitly so anomalies/issues land before
  -- runAllBackgroundJobs picks up the NewAnomaly jobs.
  for_ shards \shard ->
    void
      $ runTestBackgroundWithLogger frozenTime trLogger trATCtx
      $ SchemaCatalog.flushDirty shard.schemaState
  where
    drainQueue queue process = do
      drained <- atomically $ ExtractionWorker.workQueueDrained queue
      unless drained $ ExtractionWorker.withNextWork queue process >> drainQueue queue process


-- | Pub/Sub messages as (ack id, body, x-api-key attribute); a new project takes none without its key.
processMessagesAndBackgroundJobs :: TestResources -> [(Text, ByteString, Maybe Text)] -> IO ()
processMessagesAndBackgroundJobs tr@TestResources{..} msgs = do
  _ <- runTestBg frozenTime tr $ ProcessMessage.processMessages msgs HM.empty
  drainExtractionWorker tr
  void $ runAllBackgroundJobs frozenTime trATCtx


-- OTLP/Telemetry helper functions for ingesting test data
-- These helpers allow tests to ingest data through handlers instead of raw SQL

-- | A paid project of the example's own, under a freshly random id.
--
-- Postgres is per-example (a database cloned from the template), but TimeFusion is ONE
-- shared instance for the whole run and its rows are keyed only by project id — so any
-- spec that ingests into the shared demo project sees every other spec's rows too. Use
-- this whenever an assertion is about counts for a project. The id must be genuinely
-- random: the test UUID stream restarts at the same values every example, which would
-- reintroduce exactly the collision this avoids.
createTestProject :: TestResources -> Text -> IO Projects.ProjectId
createTestProject tr title = do
  pid <- UUIDId <$> nextRandom
  withResource tr.trPool \conn -> do
    void
      $ PGS.execute
        conn
        [sql| INSERT INTO projects.projects (id, title, payment_plan, active, deleted_at, weekly_notif, daily_notif)
              VALUES (?, ?, 'GraduatedPricing', true, NULL, true, true) |]
        (pid, title)
    void
      $ PGS.execute
        conn
        [sql| INSERT INTO projects.project_members (project_id, user_id, permission)
              VALUES (?, '00000000-0000-0000-0000-000000000001', 'admin')
              ON CONFLICT (project_id, user_id) DO NOTHING |]
        (Only pid)
  pure pid


-- | Fold single-span requests into one export so a test needing hundreds of rows
-- pays for one ingest round-trip (and one dual-write) instead of hundreds.
mergeSpanRequests :: [TS.ExportTraceServiceRequest] -> TS.ExportTraceServiceRequest
mergeSpanRequests reqs = defMessage & TSF.resourceSpans .~ concatMap (^. TSF.resourceSpans) reqs


-- | Helper to create an API key for testing using handler
createTestAPIKey :: TestResources -> Projects.ProjectId -> Text -> IO Text
createTestAPIKey tr projectId keyName = do
  (_, result) <- toServantResponse tr $ Api.apiPostH projectId (Api.GenerateAPIKeyForm keyName Nothing (Just ScopeFull))
  case result of
    Done (Api.ApiPost _ _ (Just (_, keyText))) -> pure keyText
    _ -> error "Failed to create API key via handler"


-- | Ingest via resource attribute (key embedded in payload) or via header (key in Authorization header)
ingestLog, ingestLogWithHeader :: TestResources -> Text -> Text -> UTCTime -> IO ()
ingestLog tr apiKey = ingestLogWithResource tr apiKey []
ingestLogWithHeader tr apiKey bodyText timestamp =
  void $ runTestBg frozenTime tr $ OtlpServer.processLogsRequest (Just apiKey) (createOtelLogAtTime "" [bodyText] timestamp)


ingestLogWithResource :: TestResources -> Text -> [(Text, Text)] -> Text -> UTCTime -> IO ()
ingestLogWithResource tr apiKey attributes bodyText timestamp =
  void $ OtlpServer.logsServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider $ Proto $ createOtelLogAtTime apiKey [bodyText] timestamp & LSF.resourceLogs . traverse . PLF.resource .~ mkResource apiKey (map (uncurry mkAttr) attributes)


-- | Ingest an ERROR-severity log record with optional @exception.*@ attributes.
-- Used to exercise the record-level fallback path in getAllATErrors — OTLP log
-- records never carry span events, so error extraction relies on severity +
-- attributes rather than event_attributes.exception.
ingestErrorLog :: TestResources -> Text -> Text -> [(Text, Text)] -> UTCTime -> IO ()
ingestErrorLog tr apiKey = ingestLogRecord tr apiKey ("ERROR", PL.SEVERITY_NUMBER_ERROR)


-- | One log record with the given severity, body and string attributes.
ingestLogRecord :: TestResources -> Text -> (Text, PL.SeverityNumber) -> Text -> [(Text, Text)] -> UTCTime -> IO ()
ingestLogRecord = ingestLogRecordWith id


-- | 'ingestLogRecord' with the record adjusted first, for its event name or the span it was logged in.
ingestLogRecordWith :: (PL.LogRecord -> PL.LogRecord) -> TestResources -> Text -> (Text, PL.SeverityNumber) -> Text -> [(Text, Text)] -> UTCTime -> IO ()
ingestLogRecordWith adjust tr apiKey (severityText, severityNumber) bodyText extras timestamp =
  let attrs = [mkAttr k v | (k, v) <- extras]
      logRecord =
        defMessage
          & PLF.timeUnixNano
          .~ toNanos timestamp
            & PLF.body
          .~ (defMessage & PCF.stringValue .~ bodyText)
            & PLF.severityText
          .~ severityText
            & PLF.severityNumber
          .~ severityNumber
            & PLF.attributes
          .~ attrs
      scopeLog = defMessage & PLF.logRecords .~ [adjust logRecord]
      req = defMessage & LSF.resourceLogs .~ [defMessage & PLF.resource .~ mkResource apiKey [] & PLF.scopeLogs .~ [scopeLog]]
   in void $ OtlpServer.logsServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto req)


ingestTrace, ingestTraceWithHeader :: TestResources -> Text -> Text -> UTCTime -> IO ()
ingestTrace tr apiKey spanName timestamp = do
  req <- createOtelTraceAtTime apiKey spanName timestamp
  void $ OtlpServer.traceServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto req)
ingestTraceWithHeader tr apiKey spanName timestamp = do
  req <- createOtelTraceAtTime "" spanName timestamp
  void $ runTestBg frozenTime tr $ OtlpServer.processTraceRequest (Just apiKey) req


ingestTraceWithException :: TestResources -> Text -> Text -> Text -> Text -> Text -> UTCTime -> IO ()
ingestTraceWithException tr apiKey = ingestTraceWithExceptionAttrs tr apiKey ([], [], [])


-- | 'ingestTraceWithException' with extra (span, resource, exception-event) attributes.
ingestTraceWithExceptionAttrs :: TestResources -> Text -> ([(Text, Text)], [(Text, Text)], [(Text, Text)]) -> Text -> Text -> Text -> Text -> UTCTime -> IO ()
ingestTraceWithExceptionAttrs tr apiKey extra spanName excType excMessage excStacktrace timestamp = do
  req <- createOtelTraceWithExceptionAtTime apiKey extra spanName excType excMessage excStacktrace timestamp
  void $ OtlpServer.traceServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto req)


-- | Ingest a span with arbitrary extra attributes (e.g. session.id, user.id, user.email).
-- Unlike ingestTrace, which hard-codes http.method via createOtelSpanAtTime, this helper
-- threads custom attributes straight through mkSpanRequest. A status message marks the span
-- STATUS_CODE_ERROR with it, so the Sessions aggregator counts it as an error.
ingestSessionEvent :: TestResources -> Text -> Text -> [(Text, Text)] -> Maybe Text -> UTCTime -> IO ()
ingestSessionEvent tr apiKey spanName extras errorM timestamp = do
  trIdText <- UUID.toText <$> nextRandom
  spanIdText <- UUID.toText <$> nextRandom
  let attrs = [mkAttr k v | (k, v) <- extras]
      statusM = errorM <&> \msg -> defMessage & PTF.code .~ PT.Status'STATUS_CODE_ERROR & PTF.message .~ msg
      req = mkSpanRequest trIdText spanIdText Nothing spanName [] statusM attrs (mkResource apiKey []) timestamp
  void $ OtlpServer.traceServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto req)


-- | Ingest one span with full trace/parent linkage control, so tests can build
-- production-shaped *partial* traces. A @parent_id@ that is absent from a query's
-- result set is exactly what makes the log explorer synthesize "Upstream span
-- missing" header rows; ≥2 siblings sharing one (trace_id, missing parent_id)
-- form one orphan group → one synth row. Most explorer/pagination bugs hide in
-- this shape, which the other ingest helpers (parent hard-coded to Nothing)
-- cannot produce. Pass the same @trId@ + @parentM@ for siblings of a group.
-- NB: ids are hex-decoded on ingest ('hexPad'), so @trId@/@spanId@/@parentM@ must
-- be valid hex (a UUID works); a non-hex string decodes to an empty id.
ingestSpanLinked :: TestResources -> Text -> Text -> Text -> Maybe Text -> Text -> [(Text, Text)] -> UTCTime -> IO ()
ingestSpanLinked tr apiKey trId spanId parentM name extras ts =
  ingestSpanReq tr $ mkSpanRequest trId spanId parentM name [] Nothing [mkAttr k v | (k, v) <- extras] (mkResource apiKey []) ts


-- | Export an already-built trace request. Span kind and status are set by composing
-- 'withSpanKind' / 'withSpanStatus' over 'mkSpanRequest', so tests can build the
-- client→server and producer→consumer pairs a service graph is derived from without
-- every 'mkSpanRequest' call site growing two more positional arguments.
ingestSpanReq :: TestResources -> TS.ExportTraceServiceRequest -> IO ()
ingestSpanReq tr = void . OtlpServer.traceServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider . Proto


-- | Monoscope observing itself: run @act@ with a tracer that keeps every span it ends, then
-- export those spans through OTLP ingest into the project that @apiKey@ belongs to.
withOwnTelemetry :: TestResources -> Text -> (TestResources -> IO a) -> IO a
withOwnTelemetry tr apiKey act = do
  (processor, ended) <- inMemoryListExporter
  tp <- createTracerProvider [processor] emptyTracerProviderOptions
  result <- act tr{trTracerProvider = tp}
  spans <- readIORef ended
  exported <- immutableSpansToProtobuf $ HM.fromListWith (<>) [(tracerName (spanTracer imm), V.singleton imm) | imm <- spans]
  req <- either (fail . ("re-decoding exported spans: " <>)) pure $ decodeMessage $ encodeMessage exported
  ingestSpanReq tr $ req & TSF.resourceSpans . traverse . PTF.resource .~ mkResource apiKey []
  pure result


withCapturedLogs :: TestResources -> (TestResources -> IO a) -> IO (a, [LogMessage])
withCapturedLogs tr action = do
  messages <- LogList.newLogList
  result <- LogList.withLogListLogger messages \logger -> action tr{trLogger = logger, trATCtx = tr.trATCtx{config = tr.trATCtx.config{logLevel = Log.LogTrace}}}
  (result,) <$> LogList.getLogList messages


-- | Run @act@ under a tracer provider that keeps every span it ends, installed as the global one
-- too: the http-client, postgresql-simple and odd-jobs enqueue spans read the global provider.
-- It carries prod's propagator because AutoInstrument opens no span under a provider without one.
withCapturedSpans :: (TracerProvider -> IO a) -> IO (a, [(SpanKind, SpanHot)])
withCapturedSpans act = do
  (processor, ended) <- inMemoryListExporter
  tp <- createTracerProvider [processor] emptyTracerProviderOptions{tracerProviderOptionsPropagators = w3cTraceContextPropagator}
  result <- bracket getGlobalTracerProvider setGlobalTracerProvider \_ -> setGlobalTracerProvider tp >> act tp
  (result,) <$> (traverse (\imm -> (spanKind imm,) <$> readIORef (spanHot imm)) =<< readIORef ended)


textAttr :: SpanHot -> Text -> Maybe Text
textAttr h k = case lookupAttribute (hotAttributes h) k of
  Just (AttributeValue (TextAttribute t)) -> Just t
  _ -> Nothing


withSpanKind :: PT.Span'SpanKind -> TS.ExportTraceServiceRequest -> TS.ExportTraceServiceRequest
withSpanKind k = TSF.resourceSpans . traverse . PTF.scopeSpans . traverse . PTF.spans . traverse . PTF.kind .~ k


-- | Pin every span to one trace (hex, as 'mkSpanRequest' takes it), e.g. to link an error to a later record.
withTraceId :: Text -> TS.ExportTraceServiceRequest -> TS.ExportTraceServiceRequest
withTraceId t = TSF.resourceSpans . traverse . PTF.scopeSpans . traverse . PTF.spans . traverse . PTF.traceId .~ hexPad 32 t


-- | Span duration in nanoseconds ('mkSpanRequest' defaults to 100ms).
withSpanDuration :: Word64 -> TS.ExportTraceServiceRequest -> TS.ExportTraceServiceRequest
withSpanDuration ns = TSF.resourceSpans . traverse . PTF.scopeSpans . traverse . PTF.spans . traverse %~ \sp -> sp & PTF.endTimeUnixNano .~ (sp ^. PTF.startTimeUnixNano + ns)


withSpanStatus :: PT.Status'StatusCode -> TS.ExportTraceServiceRequest -> TS.ExportTraceServiceRequest
withSpanStatus c = TSF.resourceSpans . traverse . PTF.scopeSpans . traverse . PTF.spans . traverse . PTF.status .~ (defMessage & PTF.code .~ c)


-- | @resAttrs@ are extra resource attributes on the emitted metric — the only way to produce
-- rows carrying @k8s.pod.name@, @container.name@ and friends, which the container inventory
-- keys on. Pass @[]@ for a plain @service.name@-only metric.
-- | A monotonic sum point; a DELTA point carries its start.
ingestSum :: TestResources -> Text -> [PC.KeyValue] -> Text -> PM.AggregationTemporality -> Maybe UTCTime -> Double -> UTCTime -> IO ()
ingestSum tr apiKey dpAttrs metricName temporality start value timestamp =
  void $ OtlpServer.metricsServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto $ createMetricAtTime (Just (temporality, start)) apiKey [] dpAttrs metricName value timestamp)


ingestMetric, ingestMetricWithHeader :: TestResources -> Text -> [PC.KeyValue] -> [PC.KeyValue] -> Text -> Double -> UTCTime -> IO ()
ingestMetric tr apiKey resAttrs dpAttrs metricName value timestamp =
  void $ OtlpServer.metricsServiceExport tr.trLogger tr.trATCtx tr.trTracerProvider (Proto $ createGaugeMetricAtTime apiKey resAttrs dpAttrs metricName value timestamp)
ingestMetricWithHeader tr apiKey resAttrs dpAttrs metricName value timestamp =
  void $ runTestBg frozenTime tr $ OtlpServer.processMetricsRequest (Just apiKey) (createGaugeMetricAtTime "" resAttrs dpAttrs metricName value timestamp)


extractParams :: W.Options -> [(Text, Text)]
extractParams opts = opts ^. W.params


mockResponse :: LBS.ByteString -> Response LBS.ByteString
mockResponse body =
  Response
    { responseStatus = ok200
    , responseVersion = http11
    , responseHeaders = [("Content-Type", "application/json")]
    , responseBody = body
    , responseCookieJar = createCookieJar []
    , responseClose' = ResponseClose pass
    , responseOriginalRequest = defaultRequest
    , responseEarlyHints = []
    }


testPid :: Projects.ProjectId
testPid = UUIDId UUID.nil


-- | Telemetry on Postgres alone (reads, charts and writes), for a spec that seeds or mutates it with raw SQL.
-- | SQL against TimeFusion, which holds telemetry.
-- For rows OTLP cannot express (a chosen hash, a placeholder endpoint) and their cleanup.
telemetryDbExec :: PGS.ToRow q => TestResources -> PGS.Query -> q -> IO ()
telemetryDbExec tr q args = withResource tr.trATCtx.timefusionPgPool \conn -> void $ PGS.execute conn q args


-- | Flush TimeFusion's write buffer: a scan without a project filter sees only flushed rows.
flushTelemetry :: TestResources -> IO ()
flushTelemetry tr =
  try @SomeException (telemetryDbExec tr "FLUSH" ()) >>= \case
    -- Shards share one TimeFusion, which refuses a flush within ten seconds of another.
    Left e | "rate-limited" `T.isInfixOf` show e -> threadDelay 10_000_000 >> flushTelemetry tr
    result -> either throwIO pure result


telemetryDbQuery :: forall q r. (PGS.FromRow r, PGS.ToRow q) => TestResources -> PGS.Query -> q -> IO [r]
telemetryDbQuery tr q args = withResource tr.trATCtx.timefusionPgPool \conn -> PGS.query conn q args


-- | Once per unsharded test process: each example gets a fresh Postgres, but a long-lived local
-- TimeFusion keeps what earlier runs wrote under the fixed project ids. One id per statement (TF
-- deletes nothing for an IN list). Sharded CI starts from an empty TimeFusion, and its shards'
-- concurrent DELETEs stalled it, so they skip this.
clearFixedProjects :: IO ()
clearFixedProjects = whenNothingM_ (lookupEnv "SHARD_TOTAL") $ whenJustM (lookupEnv "TIMEFUSION_PG_TEST_URL") \url -> bracket (connectPostgreSQL $ encodeUtf8 $ toText url) close \conn ->
  for_ (liftA2 (,) ["otel_logs_and_spans" :: Text, "otel_metrics"] fixedProjectIds) \(tbl, pid) ->
    PGS.execute_ conn (fromString $ toString $ "DELETE FROM " <> tbl <> " WHERE project_id = '" <> pid <> "'")


-- | Project ids specs use verbatim rather than minting one.
fixedProjectIds :: [Text]
fixedProjectIds = ["00000000-0000-0000-0000-0000000000" <> n | n <- ["00", "01", "02", "2a", "d1"]]


-- | Test HTTP interpreter that routes CLI requests to server handlers.
-- Dispatches GET, POST, PUT, PATCH, DELETE to real servant handlers in-process.
runHTTPtoServant :: IOE :> es => TestResources -> Eff (HTTP ': es) a -> Eff es a
runHTTPtoServant tr = interpret $ \_ -> \case
  GetWith opts url -> liftIO $ routeRequest tr (extractPath url) (extractParams opts)
  Get url -> liftIO $ routeRequest tr (extractPath url) []
  -- CLI always sends LBS via AE.encode; the coerce is safe in the test interpreter
  PostWith opts url body -> liftIO $ routeWriteRequest tr "POST" (extractPath url) (extractParams opts) (unsafeCoerce body)
  Post url body -> liftIO $ routeWriteRequest tr "POST" (extractPath url) [] (unsafeCoerce body)
  PutWith opts url body -> liftIO $ routeWriteRequest tr "PUT" (extractPath url) (extractParams opts) (unsafeCoerce body)
  Put url body -> liftIO $ routeWriteRequest tr "PUT" (extractPath url) [] (unsafeCoerce body)
  PatchWith opts url body -> liftIO $ routeWriteRequest tr "PATCH" (extractPath url) (extractParams opts) (unsafeCoerce body)
  Patch url body -> liftIO $ routeWriteRequest tr "PATCH" (extractPath url) [] (unsafeCoerce body)
  DeleteWith _opts url -> liftIO $ routeDeleteRequest tr (extractPath url)
  Delete url -> liftIO $ routeDeleteRequest tr (extractPath url)
  RequestWith m opts url body -> liftIO $ routeWriteRequest tr (toText m) (extractPath url) (extractParams opts) (fold body)


-- | Boot the real WAI app ('Server.mkServer') on an ephemeral port for tests
-- that need a real HTTP listener — e.g. the OTel SDK exporter inside
-- @send-event@, which ships OTLP/HTTP outside the 'HTTP' effect.
withLiveServer :: TestResources -> (Int -> IO a) -> IO a
withLiveServer tr = Warp.testWithApplication (pure $ Server.hashedAssetMiddleware $ Server.mkServer tr.trLogger tr.trATCtx tr.trTracerProvider)


-- | Whether @k@, given a loopback listener's port, opened a TCP connection to it. The listener
-- answers 200 to any HTTP request; what @k@ throws (a failed TLS handshake, a refusal) is ignored.
connectsTo :: (Int -> IO a) -> IO Bool
connectsTo k = do
  opened <- newIORef False
  Warp.testWithApplicationSettings (Warp.setOnOpen (\_ -> True <$ writeIORef opened True) Warp.defaultSettings) (pure \_ respond -> respond $ Wai.responseLBS ok200 [] "") (void . Safe.tryAny . k)
  readIORef opened


extractPath :: String -> Text
extractPath url =
  let t = toText url
      afterScheme = fromMaybe t $ T.stripPrefix "https://" t <|> T.stripPrefix "http://" t
      path = T.dropWhile (/= '/') afterScheme
   in if T.null path then "/" else T.takeWhile (/= '?') path


lookupParam :: Text -> [(Text, Text)] -> Maybe Text
lookupParam key = fmap snd . find ((== key) . fst)


pInt :: Text -> [(Text, Text)] -> Maybe Int
pInt k ps = lookupParam k ps >>= readMaybe . toString


pBool :: Text -> [(Text, Text)] -> Maybe Bool
pBool k ps = lookupParam k ps >>= \case "true" -> Just True; "false" -> Just False; _ -> Nothing


parseUUIDId :: Text -> UUIDId t
parseUUIDId = UUIDId . rawUUID


parseIntId :: Text -> Int64
parseIntId t = fromMaybe (error $ "invalid int in CLI test path: " <> t) (readMaybe (toString t))


routeRequest :: TestResources -> Text -> [(Text, Text)] -> IO (Response LBS.ByteString)
routeRequest tr path params
  | "/api/v1/" `T.isPrefixOf` path = routeApiV1Get tr (T.drop 8 path) params
  | otherwise = error $ "runHTTPtoServant: unhandled GET path: " <> path


-- | Run a handler in the base context and encode its result as a mock HTTP
-- response — the shape almost every arm of the two API routers below shares.
jsonRoute :: AE.ToJSON a => TestResources -> ATBaseCtx a -> IO (Response LBS.ByteString)
jsonRoute tr = fmap (mockResponse . AE.encode) . toBaseServantResponse tr


routeApiV1Get :: TestResources -> Text -> [(Text, Text)] -> IO (Response LBS.ByteString)
routeApiV1Get tr rest params = case T.splitOn "/" rest of
  ["issues"] -> jsonRoute tr (ApiH.apiIssuesList testPid (rightToMaybe . Servant.parseQueryParam =<< lookupParam "status" params) (lookupParam "type" params) (lookupParam "service" params) (pInt "page" params) (pInt "per_page" params))
  ["issues", iid] -> jsonRoute tr (ApiH.apiIssueGet testPid (parseUUIDId iid))
  ["incidents"] -> jsonRoute tr (ApiH.apiIncidentsList testPid Nothing (pInt "limit" params))
  ["incidents", iid] -> jsonRoute tr (ApiH.apiIncidentGet testPid (parseUUIDId iid))
  ["endpoints"] -> jsonRoute tr (ApiH.apiEndpointsList testPid (lookupParam "search" params) (pBool "outgoing" params) (pInt "page" params) (pInt "per_page" params))
  ["endpoints", eid] -> jsonRoute tr (ApiH.apiEndpointGet testPid (parseUUIDId eid))
  ["log_patterns"] -> jsonRoute tr (ApiH.apiLogPatternsList testPid (pInt "page" params) (pInt "per_page" params))
  ["log_patterns", lpid] -> jsonRoute tr (ApiH.apiLogPatternGet testPid (parseIntId lpid))
  ["events"] ->
    jsonRoute
      tr
      (Log.queryEvents testPid (lookupParam "query" params) (lookupParam "since" params) (lookupParam "from" params) (lookupParam "to" params) (lookupParam "source" params) (pInt "limit" params) (pBool "with_children" params) (pBool "include_attributes" params) (lookupParam "environment" params) (lookupParam "service" params))
  ["events", eid, "time", ts] -> jsonRoute tr (ApiH.apiEventGet testPid (rawUUID eid) (parseISOTime ts))
  ["facets"] -> jsonRoute tr (ApiH.apiFacets testPid (lookupParam "since" params) (lookupParam "from" params) (lookupParam "to" params) (lookupParam "field" params))
  ["metrics", "catalog"] -> jsonRoute tr (ApiH.apiMetricsCatalog testPid (lookupParam "service" params) (lookupParam "search" params) (pInt "limit" params) (pInt "offset" params) (pBool "active" params))
  ["metrics"] -> do
    result <-
      runQueryEffect tr
        $ Charts.queryMetrics Nothing Nothing (Just testPid) (lookupParam "query" params) Nothing (lookupParam "since" params) (lookupParam "from" params) (lookupParam "to" params) (lookupParam "source" params) Nothing [("environment", lookupParam "environment" params), ("service", lookupParam "service" params)]
    pure $ mockResponse $ AE.encode result
  ["monitors"] -> jsonRoute tr (ApiH.apiMonitorsList testPid)
  ["monitors", mid] -> jsonRoute tr (ApiH.apiMonitorGet testPid (monitorId mid))
  ["monitors", mid, "yaml"] -> jsonRoute tr (ApiH.apiMonitorYaml testPid (monitorId mid))
  ["dashboards"] -> jsonRoute tr (ApiH.apiDashboardsList testPid (rightToMaybe . Servant.parseQueryParam =<< lookupParam "sort" params) (lookupParam "team_id" params))
  ["dashboards", did] -> jsonRoute tr (ApiH.apiDashboardGet testPid (parseUUIDId did))
  ["dashboards", did, "yaml"] -> jsonRoute tr (ApiH.apiDashboardYaml testPid (parseUUIDId did))
  ["me"] -> jsonRoute tr (ApiH.apiMe testPid)
  ["project"] -> jsonRoute tr (ApiH.apiProjectGet testPid)
  _ -> error $ "runHTTPtoServant: unhandled GET api/v1/" <> rest


routeWriteRequest :: TestResources -> Text -> Text -> [(Text, Text)] -> LBS.ByteString -> IO (Response LBS.ByteString)
routeWriteRequest tr verb path params body
  | "/api/v1/" `T.isPrefixOf` path = routeApiV1Write tr verb (T.drop 8 path) params body
  | otherwise = error $ "runHTTPtoServant: unhandled write path: " <> path


routeApiV1Write :: TestResources -> Text -> Text -> [(Text, Text)] -> LBS.ByteString -> IO (Response LBS.ByteString)
routeApiV1Write tr verb rest params body = case (verb, T.splitOn "/" rest) of
  ("POST", ["issues", iid, "ack"]) -> jsonRoute tr (ApiH.apiIssueAck ApiKeyPrincipal testPid (parseUUIDId iid) (pInt "duration_minutes" params))
  ("POST", ["issues", iid, "unack"]) -> jsonRoute tr (ApiH.apiIssueUnack ApiKeyPrincipal testPid (parseUUIDId iid))
  ("POST", ["issues", iid, "archive"]) -> jsonRoute tr (ApiH.apiIssueArchive ApiKeyPrincipal testPid (parseUUIDId iid))
  ("POST", ["issues", iid, "unarchive"]) -> jsonRoute tr (ApiH.apiIssueUnarchive ApiKeyPrincipal testPid (parseUUIDId iid))
  ("POST", ["issues", "bulk"]) -> jsonRoute tr (ApiH.apiIssuesBulk ApiKeyPrincipal testPid (decodeBody "BulkAction IssueId"))
  ("POST", ["log_patterns", lpid, "ack"]) -> jsonRoute tr (ApiH.apiLogPatternAck ApiKeyPrincipal testPid (parseIntId lpid))
  ("POST", ["log_patterns", "bulk"]) -> jsonRoute tr (ApiH.apiLogPatternsBulk ApiKeyPrincipal testPid (decodeBody "BulkAction Int64"))
  ("POST", ["monitors"]) -> jsonRoute tr (ApiH.apiMonitorCreate cliKey testPid (decodeBody "MonitorInput"))
  ("POST", ["monitors", "apply"]) -> jsonRoute tr (ApiH.apiMonitorApply cliKey testPid (decodeBody "MonitorInput"))
  ("POST", ["share"]) -> jsonRoute tr (ApiH.apiShareLinkCreate cliKey testPid (decodeBody "ShareLinkCreate"))
  ("POST", ["dashboards"]) -> jsonRoute tr (ApiH.apiDashboardCreate cliKey testPid (decodeBody "DashboardInput"))
  ("POST", ["dashboards", "apply"]) -> jsonRoute tr (ApiH.apiDashboardApply cliKey testPid (decodeBody "DashboardYAMLDoc"))
  ("PUT", ["dashboards", did]) -> jsonRoute tr (ApiH.apiDashboardUpdate cliKey testPid (parseUUIDId did) (decodeBody "DashboardInput"))
  ("POST", ["dashboards", did, "duplicate"]) -> jsonRoute tr (ApiH.apiDashboardDuplicate cliKey testPid (parseUUIDId did))
  ("POST", ["dashboards", did, "star"]) -> jsonRoute tr (ApiH.apiDashboardStar testPid (parseUUIDId did))
  ("PUT", ["dashboards", did, "widgets"]) -> jsonRoute tr (ApiH.apiDashboardWidgetUpsert testPid (parseUUIDId did) (decodeBody "Widget"))
  ("PUT", ["monitors", mid]) -> jsonRoute tr (ApiH.apiMonitorUpdate cliKey testPid (monitorId mid) (decodeBody "MonitorInput"))
  ("POST", ["monitors", mid, "mute"]) -> jsonRoute tr (ApiH.apiMonitorMute cliKey testPid (monitorId mid) (pInt "duration_minutes" params))
  ("POST", ["monitors", mid, "unmute"]) -> jsonRoute tr (ApiH.apiMonitorUnmute cliKey testPid (monitorId mid))
  ("POST", ["monitors", mid, "resolve"]) -> jsonRoute tr (ApiH.apiMonitorResolve cliKey testPid (monitorId mid))
  ("POST", ["monitors", mid, "toggle_active"]) -> jsonRoute tr (ApiH.apiMonitorToggleActive cliKey testPid (monitorId mid))
  _ -> error $ "runHTTPtoServant: unhandled " <> verb <> " api/v1/" <> rest
  where
    decodeBody :: AE.FromJSON a => Text -> a
    decodeBody label = fromMaybe (error $ "routeApiV1Write: failed to decode " <> label <> " from: " <> decodeUtf8 body) (AE.decode body)


monitorId :: Text -> Monitors.QueryMonitorId
monitorId t = Monitors.QueryMonitorId (rawUUID t)


rawUUID :: Text -> UUID.UUID
rawUUID t = fromMaybe (error $ "invalid UUID in CLI test path: " <> t) (UUID.fromText t)


parseISOTime :: Text -> UTCTime
parseISOTime t = fromMaybe (error $ "invalid ISO-8601 timestamp in CLI test path: " <> t) (iso8601ParseM (toString t))


routeDeleteRequest :: TestResources -> Text -> IO (Response LBS.ByteString)
routeDeleteRequest tr path
  | "/api/v1/" `T.isPrefixOf` path = case T.splitOn "/" (T.drop 8 path) of
      ["monitors", mid] -> jsonRoute tr (AE.Null <$ ApiH.apiMonitorDelete cliKey testPid (monitorId mid))
      ["dashboards", did] -> jsonRoute tr (AE.Null <$ ApiH.apiDashboardDelete cliKey testPid (parseUUIDId did))
      ["dashboards", did, "star"] -> jsonRoute tr (AE.Null <$ ApiH.apiDashboardUnstar testPid (parseUUIDId did))
      other -> error $ "runHTTPtoServant: unhandled DELETE api/v1/" <> T.intercalate "/" other
  | otherwise = error $ "runHTTPtoServant: unhandled DELETE path: " <> path


cliKey :: Projects.AuditActor
cliKey = ApiH.apiAuditActor ApiKeyPrincipal (APIKey testPid ScopeFull)


----------------------------------------------------------------------
-- OTLP Mock Data Constructors
----------------------------------------------------------------------

mkAttr :: Text -> Text -> PC.KeyValue
mkAttr k v = defMessage & PCF.key .~ k & PCF.value .~ (defMessage & PCF.stringValue .~ v)


-- | Left-pads @t@ with '0' to @len@ hex chars and decodes to bytes.
-- Strips dashes first so dashed UUID text (36 chars) becomes a valid 32-hex trace id;
-- without this every test span would end up with an empty trace_id, collapsing the
-- TraceSessionCache and DISTINCT ON (context___trace_id) in fetchEventExamples.
hexPad :: Int -> Text -> ByteString
hexPad len t =
  let stripped = T.filter (/= '-') t
   in fromRight "" $ B16.decode $ encodeUtf8 $ T.replicate (len - T.length stripped) "0" <> stripped


toNanos :: UTCTime -> Word64
toNanos = round . (* 1e9) . utcTimeToPOSIXSeconds


-- | Defaults are dropped when @extras@ carries the same key, so a test can pin a
-- per-span @service.name@ (needed to build multi-service traces) without relying on
-- the ingest side's duplicate-key fold order.
mkResource :: Text -> [PC.KeyValue] -> PR.Resource
mkResource apiKey extras =
  defMessage & PRF.attributes .~ (filter ((`notElem` (extras ^.. traverse . PCF.key)) . (^. PCF.key)) defaults <> extras)
  where
    defaults = [mkAttr "service.name" "test-service", mkAttr "at-project-key" apiKey]


createOtelLogAtTime :: Text -> [Text] -> UTCTime -> LS.ExportLogsServiceRequest
createOtelLogAtTime apiKey bodyTexts timestamp =
  let mkRec b = defMessage & PLF.timeUnixNano .~ toNanos timestamp & PLF.body .~ (defMessage & PCF.stringValue .~ b) & PLF.severityText .~ "INFO"
      scopeLog = defMessage & PLF.logRecords .~ map mkRec bodyTexts
   in defMessage & LSF.resourceLogs .~ [defMessage & PLF.resource .~ mkResource apiKey [] & PLF.scopeLogs .~ [scopeLog]]


mkSpanRequest :: Text -> Text -> Maybe Text -> Text -> [Span'Event] -> Maybe Status -> [PC.KeyValue] -> PR.Resource -> UTCTime -> TS.ExportTraceServiceRequest
mkSpanRequest trId spanId parentSpanIdM spanName events statusM attrs resource timestamp =
  let startTime = toNanos timestamp
      endTime = startTime + 100000000
      otelSpan =
        defMessage
          & PTF.traceId
          .~ hexPad 32 trId & PTF.spanId
          .~ hexPad 16 spanId
            & PTF.parentSpanId
          .~ maybe "" (hexPad 16) parentSpanIdM
            & PTF.name
          .~ spanName & PTF.kind
          .~ PT.Span'SPAN_KIND_SERVER
            & PTF.startTimeUnixNano
          .~ startTime & PTF.endTimeUnixNano
          .~ endTime
            & PTF.attributes
          .~ attrs & PTF.events
          .~ events
            & maybe id (PTF.status .~) statusM
      scopeSpan = defMessage & PTF.spans .~ [otelSpan]
   in defMessage & TSF.resourceSpans .~ [defMessage & PTF.resource .~ resource & PTF.scopeSpans .~ [scopeSpan]]


mkSpanEvent :: Text -> [(Text, Text)] -> UTCTime -> Span'Event
mkSpanEvent name attrs ts = defMessage & PTF.name .~ name & PTF.timeUnixNano .~ toNanos ts & PTF.attributes .~ map (uncurry mkAttr) attrs


-- | Re-run @act@ until @ok@ holds, then return the last result (which the caller
-- asserts on, so a persistent failure still reports the real value). TimeFusion is
-- an asynchronous store: a row is durable when the write returns but not
-- necessarily readable in the same instant, so a single read is a race.
eventually :: IO a -> (a -> Bool) -> IO a
eventually act ok = go (40 :: Int)
  where
    go n = do
      a <- act
      if ok a || n <= 0 then pure a else threadDelay 250_000 >> go (n - 1)


createOtelSpanAtTime :: Text -> Text -> Text -> Maybe Text -> Text -> UTCTime -> TS.ExportTraceServiceRequest
createOtelSpanAtTime apiKey trId spanId parentSpanIdM spanName =
  let (method, path) = case words spanName of
        (m : p : _) | m `elem` ["GET", "POST", "PUT", "DELETE", "PATCH", "HEAD", "OPTIONS"] -> (m, p)
        _ -> ("GET", "/" <> spanName)
   in mkSpanRequest trId spanId parentSpanIdM spanName [] Nothing [mkAttr "http.method" method, mkAttr "http.route" path] (mkResource apiKey [])


createOtelTraceAtTime :: Text -> Text -> UTCTime -> IO TS.ExportTraceServiceRequest
createOtelTraceAtTime apiKey spanName timestamp = do
  trIdText <- UUID.toText <$> nextRandom
  spanIdText <- UUID.toText <$> nextRandom
  pure $ createOtelSpanAtTime apiKey trIdText spanIdText Nothing spanName timestamp


-- | @dpAttrs@ are datapoint attributes, not resource ones: hostmetrics dimensions a series
-- by logical core, mode or memory state there, and a helper that could not express that made
-- a whole class of aggregation bug untestable.
createGaugeMetricAtTime :: Text -> [PC.KeyValue] -> [PC.KeyValue] -> Text -> Double -> UTCTime -> MS.ExportMetricsServiceRequest
createGaugeMetricAtTime = createMetricAtTime Nothing


-- | A gauge point, or with a temporality (and a DELTA point's start) a monotonic sum point.
createMetricAtTime :: Maybe (PM.AggregationTemporality, Maybe UTCTime) -> Text -> [PC.KeyValue] -> [PC.KeyValue] -> Text -> Double -> UTCTime -> MS.ExportMetricsServiceRequest
createMetricAtTime sumM apiKey resAttrs dpAttrs metricName value timestamp =
  let dataPoint = defMessage & PMF.timeUnixNano .~ toNanos timestamp & PMF.asDouble .~ value & PMF.attributes .~ dpAttrs & PMF.startTimeUnixNano .~ maybe 0 toNanos (snd =<< sumM)
      shaped m = case sumM of
        Nothing -> m & PMF.gauge .~ (defMessage & PMF.dataPoints .~ [dataPoint])
        Just (temporality, _) -> m & PMF.sum .~ (defMessage & PMF.dataPoints .~ [dataPoint] & PMF.aggregationTemporality .~ temporality & PMF.isMonotonic .~ True)
      metric = shaped $ defMessage & PMF.name .~ metricName & PMF.description .~ ("Test metric: " <> metricName) & PMF.unit .~ "1"
      scopeMetric = defMessage & PMF.metrics .~ [metric]
   in defMessage & MSF.resourceMetrics .~ [defMessage & PMF.resource .~ mkResource apiKey resAttrs & PMF.scopeMetrics .~ [scopeMetric]]


createOtelTraceWithExceptionAtTime :: Text -> ([(Text, Text)], [(Text, Text)], [(Text, Text)]) -> Text -> Text -> Text -> Text -> UTCTime -> IO TS.ExportTraceServiceRequest
createOtelTraceWithExceptionAtTime apiKey (spanExtra, resExtra, eventExtra) spanName excType excMessage excStacktrace timestamp = do
  trIdText <- UUID.toText <$> nextRandom
  spanIdText <- UUID.toText <$> nextRandom
  let exceptionEvent = mkSpanEvent "exception" ([("exception.type", excType), ("exception.message", excMessage), ("exception.stacktrace", excStacktrace)] <> eventExtra) timestamp
      spanStatus = defMessage & PTF.code .~ PT.Status'STATUS_CODE_ERROR & PTF.message .~ excMessage
      resource = mkResource apiKey (mkAttr "telemetry.sdk.language" "nodejs" : map (uncurry mkAttr) resExtra)
      -- No http.request.method: exception spans shouldn't match the HTTP span filter (attributes___http___request___method IS NOT NULL)
      attrs = [mkAttr "http.route" "/api/users/:id", mkAttr "http.response.status_code" "500"] <> map (uncurry mkAttr) spanExtra
  pure $ mkSpanRequest trIdText spanIdText Nothing spanName [exceptionEvent] (Just spanStatus) attrs resource timestamp


-- | Slack Block Kit constraints that have actually cost us delivered alerts.
-- Slack rejects the WHOLE message (@invalid_attachments@) when any one of these
-- is violated, so a payload with a stray field silently delivers nothing:
--
--   * button @style@ is an enum of exactly @primary@ / @danger@ — @default@ is
--     not "unstyled", it is invalid;
--   * @image_url@ must be at most 3000 characters (our signed widget URLs can
--     be far longer);
--   * section text is capped at 3000 characters.
--
-- Returns one message per violation; @[]@ means Slack would accept the shape.
slackPayloadViolations :: AE.Value -> [Text]
slackPayloadViolations = go
  where
    go (AE.Object o) = concatMap check (AEKM.toList o) <> concatMap go (AEKM.elems o)
    go (AE.Array xs) = concatMap go (toList xs)
    go _ = []
    check ("style", AE.String s) | s `notElem` ["primary", "danger"] = ["invalid button style: " <> s]
    check ("image_url", AE.String u) | T.length u > 3000 = ["image_url over 3000 chars: " <> show (T.length u)]
    check ("text", AE.String t) | T.length t > 3000 = ["text over 3000 chars: " <> show (T.length t)]
    check _ = []


-- | Assert every needle appears in a rendered page, reporting exactly which are missing —
-- a bare @isInfixOf@ check dumps the whole document and never says which string failed.
shouldContainAll :: HasCallStack => Text -> [Text] -> Expectation
shouldContainAll haystack needles = case filter (not . (`T.isInfixOf` haystack)) needles of
  [] -> pass
  missing -> expectationFailure $ "missing from rendered page: " <> show missing


-- | Decoded query params of every rendered link to @path@, in document order.
linkParams :: Text -> Text -> [[(Text, Text)]]
linkParams path html = [mapMaybe sequence $ parseQueryText $ encodeUtf8 $ T.replace "&amp;" "&" $ T.takeWhile (/= '"') link | link <- drop 1 $ T.splitOn (path <> "?") html]


-- | The elements enclosing each occurrence of a marker, whole and in document order: a
-- marker inside a tag selects that tag's element, a text marker its innermost parent. For
-- goldens of the fragment under test rather than the page around it.
elementsWith :: [Text] -> Text -> [Text]
elementsWith markers html = [T.take (e - s) (T.drop s html) | (s, e) <- sortNub [enclosing (T.length pre) | m <- markers, (pre, _) <- T.breakOnAll m html]]
  where
    tags = htmlTags html
    enclosing p = case [t | t <- tags, t.kind == TagVoid, t.at < p, p < t.end] of
      t : _ -> (t.at, t.end)
      [] -> case foldl' push [] (takeWhile ((< p) . (.at)) tags) of
        t : _ -> (t.at, closing (0 :: Int) (dropWhile ((/= t.at) . (.at)) tags))
        [] -> (p, p)
    push st t = case t.kind of
      TagOpen -> t : st
      TagClose -> drop 1 $ dropWhile ((/= t.name) . (.name)) st
      TagVoid -> st
    closing d = \case
      t : ts -> case t.kind of
        TagOpen -> closing (d + 1) ts
        TagClose -> if d == 1 then t.end else closing (d - 1) ts
        TagVoid -> closing d ts
      [] -> T.length html


-- | Just the opening tags of 'elementsWith': attributes without the subtree.
tagsWith :: [Text] -> Text -> [Text]
tagsWith markers = map (T.takeWhile (/= '>')) . elementsWith markers


data TagKind = TagOpen | TagClose | TagVoid
  deriving stock (Eq)


data HtmlTag = HtmlTag {at :: Int, end :: Int, name :: Text, kind :: TagKind}


-- Lucid escapes @<@ and @>@ everywhere except raw script and style bodies, which are skipped.
htmlTags :: Text -> [HtmlTag]
htmlTags = go 0
  where
    go off t = case T.breakOn "<" t of
      (_, "") -> []
      (a, b) ->
        let raw = T.takeWhile (/= '>') b
            at = off + T.length a
            end = at + T.length raw + 1
            name = T.toLower $ T.takeWhile (\c -> isAlphaNum c || c == '-') $ T.dropWhile (`elem` ['<', '/']) raw
            kind
              | "</" `T.isPrefixOf` raw = TagClose
              | name `elem` ["area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "source", "track", "wbr"] || "/" `T.isSuffixOf` raw = TagVoid
              | otherwise = TagOpen
            rest = T.drop (T.length raw + 1) b
            skipped = if kind == TagOpen && name `elem` ["script", "style"] then T.length (fst $ T.breakOn ("</" <> name) rest) else 0
         in [HtmlTag{at, end, name, kind} | not (T.null name)] <> go (end + skipped) (T.drop skipped rest)


-- | The first widget a rendered page embeds in a @data-widget@ attribute.
renderedWidget :: Text -> IO Widget.Widget
renderedWidget html = either fail pure $ AE.eitherDecodeStrict' $ encodeUtf8 $ T.replace "&quot;" "\"" $ T.takeWhile (/= '"') $ T.drop (T.length "data-widget=\"") $ snd $ T.breakOn "data-widget=\"" html
