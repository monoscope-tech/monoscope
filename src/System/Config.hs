module System.Config (EnvConfig (..), hostedActivation, hostedKitKey, AIPrice, aiPriceMicrousd, TwilioContentSid, mkTwilioContentSid, twilioContentSidText, AuthContext (..), CodeBlobKey, getAppContext, configToEnv, storeHasReceiptColumn, withDemoSlot, withDemoSlotEff, newProbeManagers, resolveHost, DeploymentEnv (..), JobQueues (..), runPendingMigrations) where

import Colourista.IO (blueMessage)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception.Safe qualified as Safe
import Data.Base64.Types qualified as B64
import Data.ByteString qualified as BS
import Data.Cache (Cache, newCache)
import Data.Char (isHexDigit)
import Data.Default (Default (..))
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.LLM (GenAIContentCapture)
import Data.GeoIP2 qualified as GeoIP2
import Data.IP qualified as IP
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as M
import Data.Pool as Pool (Pool, defaultPoolConfig, newPool, setNumStripes)
import Data.Pool qualified as Pool
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Database.PostgreSQL.Simple (Connection)
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Migration qualified as Migrations
import Effectful
import Effectful.Fail (Fail)
import Effectful.Ki qualified as Ki
import Effectful.Labeled (Labeled)
import Effectful.Reader.Static qualified as Reader
import GHC.Clock (getMonotonicTime)
import Log (LogLevel (..), readLogLevelEither, showLogLevel)
import Models.Apis.Endpoints qualified as Endpoints
import Models.Projects.ApiKeyScope (ApiKeyScope, KeyUse)
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.ContainerTypes qualified as Containers
import Models.Telemetry.LLMTypes (LLMReads)
import Models.Telemetry.Telemetry qualified as Telemetry
import Network.Connection qualified as NC
import Network.HTTP.Client qualified as HC
import Network.HTTP.Client.Internal qualified as HCI
import Network.HTTP.Client.TLS qualified as HCTLS
import Network.Socket qualified as NS
import OpenTelemetry.Instrumentation.Hasql qualified as OHasql
import Pkg.DeriveUtils qualified as DeriveUtils
import Pkg.ExtractionWorker qualified as ExtractionWorker
import Pkg.Git qualified as Git
import Pkg.IngestBudget qualified as IngestBudget
import Pkg.LiveTail qualified as LiveTail
import Pkg.Metrics qualified as Metrics
import Pkg.Parser.Expr qualified as ParserExpr
import Pkg.QueryCache qualified as QueryCache
import Relude
import System.Clock (TimeSpec (TimeSpec))
import System.Directory (getDirectoryContents)
import System.Envy (DefConfig (..), FromEnv (..), Var (..), decodeWithDefaults, fromVar, toVar)
import System.IO.Error (userError)
import System.Logging qualified as Logging
import System.Timeout (timeout)
import System.Tracing qualified as Tracing
import Text.Show (showString, showsPrec)
import Utils (internalAddress)
import "base64" Data.ByteString.Base64 qualified as B64
import "cryptohash-md5" Crypto.Hash.MD5 qualified as MD5


-- Default log level is Info (used by the Default deriving for EnvConfig)
instance Default LogLevel where
  def = LogInfo


data EnvConfig = EnvConfig
  { databaseUrl :: Text -- "DATABASE_URL"
  , timefusionPgUrl :: Text -- TIMEFUSION_PG_URL
  , port :: Int
  , grpcPort :: Int -- "GRPC_PORT"
  , grpcHosts :: [Text]
  -- ^ One OTLP/gRPC listener per address. An IPv6 listener accepts only IPv6, so dual-stack is @0.0.0.0,::@.
  , httpHost :: Text
  -- ^ Warp host preference: @*4@ IPv4 (default), @*6@ dual-stack, @!6@ IPv6 only, or one address.
  , trustedProxyCidrs :: [IP.IPRange]
  -- ^ Peers whose @X-Real-IP@ names the client: the reverse proxy in front of the app. Loopback by default.
  , migrationsDir :: Text -- "MIGRATIONS_DIR"
  , chartCliPath :: Maybe Text -- "CHART_CLI_PATH"; unset means ./chart-cli. Local CI points it inside its container so its Linux build never replaces the host binary.
  , auth0ClientId :: Text
  , auth0Secret :: Text
  , auth0Domain :: Text
  , auth0LogoutRedirect :: Text
  , auth0Callback :: Text
  , auth0TrustMissingEmailVerified :: Bool
  -- ^ For an IdP connection that sends no @email_verified@: sign-in then trusts its email unproven,
  -- so any user of any enabled connection could claim that address's account. Off by default.
  , testEmail :: Maybe Text
  , testPhoneNumber :: Maybe Text
  , apiKeyEncryptionSecretKey :: Text
  , messagesPerPubsubPullBatch :: Int
  , migrateAndInitializeOnStart :: Bool
  , requestPubsubTopics :: [Text]
  , enablePubsubService :: Bool
  , kafkaBrokers :: [Text]
  , kafkaGroupId :: Text
  , kafkaTopics :: [Text]
  , kafkaUsername :: Text
  , kafkaPassword :: Text
  , enableKafkaService :: Bool
  , enableOtlpGrpcService :: Bool -- "ENABLE_OTLP_GRPC_SERVICE": bind the gRPC OTLP listener (GRPC_PORT). Off in dev avoids port-4317 rebind clashes on ghcid reload.
  , consumerOnly :: Bool
  -- ^ CONSUMER_ONLY=True runs the message-queue consumers (Kafka/PubSub) plus
  -- the extraction / schema-learning pipeline (it flushes the spans this
  -- instance ingested, and powers stats/facets — so it must run wherever
  -- ingestion runs). Skips only the Warp HTTP server, gRPC OTLP server,
  -- odd-jobs runner and the global periodic-job timers. Lets you spin up an
  -- ingest-only instance without binding PORT/GRPC_PORT or clashing with a
  -- running server.
  , kafkaGroupConcurrency :: Int
  , smtpHost :: Text
  , smtpPort :: Int
  , smtpTls :: Bool
  , smtpUsername :: Text
  , smtpPassword :: Text
  , smtpSender :: Text
  , googleServiceAccountB64 :: TL.Text
  , enableHostedActivation :: Bool
  , activationCutover :: Maybe Text
  , activationRecover :: Bool
  , kitApiKey :: Text
  , convertkitApiKey :: Text
  , convertkitApiSecret :: Text
  , enableBackgroundJobs :: Bool
  , jobQueues :: JobQueues
  , slackClientId :: Text
  , slackClientSecret :: Text
  , slackSigningSecret :: Text
  , slackAppId :: Text
  , slackRedirectUri :: Text
  , slackOidcRedirectUri :: Maybe Text
  -- ^ Sign in with Slack callback (@/slack/identity/callback@). When set, a Slack identity link completes only after
  -- Slack confirms the requesting user. Unset keeps unverified linking until the Slack app has the redirect and scopes.
  , slackConnectBotToken :: Text
  -- ^ A dedicated internal app in Monoscope's workspace, never the customer-facing agent app: creates customers'
  -- private Slack Connect channels and invites them (scopes: groups:write, groups:read, conversations.connect:write, chat:write).
  , otlpKeylessProjectIds :: [Projects.ProjectId]
  -- ^ Legacy projects the public OTLP endpoints still accept by @at-project-id@ alone, without an
  -- API key (comma-separated). Every other sender must present a key. Shrink it; never grow it.
  , slackConnectTeamUserIds :: [Text]
  -- ^ Monoscope staff (Slack user ids) added to every Slack Connect channel.
  , discordRedirectUri :: Text
  , discordClientId :: Text
  , discordClientSecret :: Text
  , discordBotToken :: Text
  , discordPublicKey :: Text
  , slackOpsWebhookUrl :: Text
  -- ^ Incoming webhook for the team's internal ops channel: signups, daily admin digest, usage audit, pipeline alerts.
  , githubAppId :: Text
  , githubAppPrivateKey :: Text
  , githubAppWebhookSecret :: Text
  , githubAppName :: Text
  , githubClientId :: Text
  , githubClientSecret :: Text
  , courierClientKey :: Text
  , courierApiKey :: Text
  , environment :: DeploymentEnv
  , loggingDestination :: Logging.LoggingDestination
  , logLevel :: LogLevel
  , lemonSqueezyApiKey :: Text
  , lemonSqueezyUrl :: Text
  , lemonSqueezyCriticalUrl :: Text
  , postmarkToken :: Text
  , postmarkFromEmail :: Text
  , lemonSqueezyWebhookSecret :: Text
  , lsWebhookSigEnforce :: Bool
  , openaiApiKey :: Text
  , openaiModel :: Text
  , otelInstrumentationGenaiCaptureContent :: GenAIContentCapture
  , impactReviewUsageDir :: Maybe FilePath
  , impactReviewCacheDir :: Maybe FilePath
  , impactReviewWorkspaceMaintenance :: Maybe FilePath
  , -- Object-storage configuration file that a workspace build restores from on a local miss;
    -- the same file the maintenance configuration names as its remote.
    impactReviewWorkspaceRemote :: Maybe FilePath
  , impactReviewAgent :: Maybe FilePath
  , impactReviewGuestImage :: Maybe Text
  , impactReviewPrepareScript :: Maybe FilePath
  , impactReviewDependencyArchive :: Maybe FilePath
  , impactReviewSkills :: [Text]
  , impactReviewProvider :: Text
  , gitHash :: Text
  -- ^ The build this process runs (the image's GIT_HASH): a learned proof setup records the worker build that verified it.
  , impactReviewArtifactBucket :: Maybe Text
  , -- Kill switch for the LLM review of endpoint groups the classifier could
    -- not decide. Report-only regardless; this turns off the spend.
    enableEndpointGroupReview :: Bool
  , -- Whether a verdict that has cleared 'mergeEvidenceMet' may merge rows, as
    -- opposed to only being recorded. Off turns the whole thing into a report.
    enableEndpointGroupAutoApply :: Bool
  , -- The same pair for the error-group review. Kill switch for the spend, and
    -- the gate between "recorded a verdict" and "merged rows on it".
    enableErrorGroupReview :: Bool
  , -- Defaults OFF. The first deploy records verdicts and refutations without
    -- acting on them, so a day of them can be read before anything merges — the
    -- same rollout the endpoint review used.
    enableErrorGroupAutoApply :: Bool
  , -- Whether a merged group may also become a deterministic mask applied at
    -- ingest. Downstream of auto-apply: with nothing merging, nothing is
    -- promotable. Off until merges have been read.
    enableErrorMaskPromotion :: Bool
  , openaiSmallModel :: Text
  , openaiBaseUrl :: Text
  , aiInputMicrousdPerMillionTokens :: AIPrice
  , aiOutputMicrousdPerMillionTokens :: AIPrice
  , -- TypeSafe System One (Jev): typed judgments with calibrated probabilities. Output is free.
    typesafeApiKey :: Text
  , typesafeModel :: Text
  , proofDecisionPercent :: Maybe Int
  , decisionInputMicrousdPerMillionTokens :: AIPrice
  , hostUrl :: Text
  , monoscopePusherServiceAccountB64 :: Text
  , twilioAccountSid :: Text
  , twilioAuthToken :: Text
  , whatsappFromNumber :: Text
  , whatsappErrorTemplate :: Text
  , whatsappEndpointTemplate :: Text
  , whatsappMonitorTemplate :: Maybe TwilioContentSid
  , whatsappBotChart :: Text
  , whatsappBotText :: Text
  , whatsappDashboardList :: Text
  , whatsappShareWidget :: Text
  , rrwebTopics :: [Text]
  , replayBatchSize :: Int
  , s3Endpoint :: Text
  , s3Bucket :: Text
  , s3AccessKey :: Text
  , s3SecretKey :: Text
  , s3Region :: Text
  , enableReplayService :: Bool
  , uptimeProbeRegion :: Text
  -- ^ The probe location this node checks uptime from (a 'Models.Apis.Uptime.regions' code).
  , enableServiceMapRollup :: Bool
  -- ^ Runs the 5-minute service-dependency rollup. Off by default: the rollup is the only
  -- place a span self-join runs against TimeFusion, which is the query shape that has
  -- OOM-killed it before, so it gets a staged rollout rather than shipping on.
  , geoipDbPath :: Text
  -- ^ A MaxMind-format @.mmdb@ (DB-IP City Lite in prod, IPinfo, MaxMind GeoLite2) used to place every
  -- ingested span and log by its @client.address@ when the SDK sent no @geo.*@. Empty disables the lookup.
  , kafkaDeadLetterTopic :: Text
  , rrwebDeadLetterTopic :: Text
  -- ^ Separate dead-letter topic for rrweb session-replay poison. rrweb is NOT
  -- an OTLP ce-type, so the DLQ-replay carousel can't re-process it (it would
  -- loop as "unsupported ce-type"); replay poison lands here and simply sits —
  -- no consumer, a quarantine for inspection. Kept off 'kafkaDeadLetterTopic'
  -- so real OTLP DLQ tracking isn't drowned in rrweb noise.
  , enableKafkaDeadLetterService :: Bool
  -- ^ Consume 'kafkaDeadLetterTopic' back through processList under its own
  -- consumer group. Failures requeue to the DLQ tail with a bumped
  -- attempt-count header — messages loop until they succeed or an engineer
  -- prunes them manually.
  , enableFreetier :: Bool
  , enableBrowserMonitoring :: Bool
  , enableSessionReplay :: Bool
  , -- External scripts configuration
    googleTagManagerId :: Maybe Text
  , googleAdsConversionId :: Maybe Text
  , googleAdsSignupLabel :: Maybe Text
  , googleAdsActivationLabel :: Maybe Text
  , googleAdsPurchaseLabel :: Maybe Text
  , facebookPixelId1 :: Maybe Text
  , facebookPixelId2 :: Maybe Text
  , metaCapiPixelId :: Maybe Text
  -- ^ Dataset (pixel) the Conversions API sends signup and activation to; one of the pixels above, so
  -- browser and server events dedupe. Server-side sending needs this and 'metaCapiAccessToken'.
  , metaCapiAccessToken :: Maybe Text
  , metaCapiTestEventCode :: Maybe Text
  , redditPixelId :: Maybe Text
  , redditConversionsToken :: Maybe Text
  , linkedInPartnerId :: Maybe Text
  , postHogApiKey :: Maybe Text
  , monoscopeTelemetryDisabled :: Maybe Text
  -- ^ Any value but empty, @0@ or @false@ stops anonymous usage reports; so does @DO_NOT_TRACK@.
  , monoscopeTelemetryDebug :: Maybe Text
  -- ^ Logs each usage report instead of sending it.
  , doNotTrack :: Maybe Text
  , telemetryEndpoint :: Text
  , telemetryProjectId :: Maybe Projects.ProjectId
  -- ^ Set on Monoscope's own deployment: the project usage reports are ingested into. It also stops
  -- that deployment reporting on itself.
  , postHogApiHost :: Maybe Text
  , crispWebsiteId :: Maybe Text
  , basicAuthEnabled :: Bool
  , basicAuthUsername :: Text
  , basicAuthPassword :: Text
  , telemetryApiKey :: Text
  , telemetryServiceName :: Text
  , enableEventsTableUpdates :: Bool
  , enableDailyJobScheduling :: Bool
  , maxConcurrentJobs :: Int
  , showDemoProject :: Bool
  , pauseNotifications :: Bool
  , liveReloadDashboards :: Bool
  , stripeSecretKey :: Text
  , stripeWebhookSecret :: Text
  , stripePublishableKey :: Text
  , stripePriceIdGraduated :: Text
  , stripePriceIdGraduatedOverage :: Text
  , stripePriceIdByos :: Text
  , extractionWorkerShards :: Int
  , extractionQueueCapacity :: Int
  , drainFlushBatchSize :: Int
  , drainFlushMaxAgeSecs :: Int
  , drainRehydrateIntervalSecs :: Int
  , maxBufferedSpans :: Int
  , maxDrainTrees :: Int
  , traceViewTimeoutSecs :: Int
  -- ^ Budget for the trace fetch behind a page that only *embeds* a trace (the
  -- issue detail page). A pathological trace — thousands of spans, cold TF
  -- read — has blown past the 60s gateway timeout and 504'd the whole page;
  -- past this budget the page renders without the trace pane instead.
  , enableHashUpdates :: Bool
  -- ^ Kill switch for UPDATE-1 (eager hash merge) and UPDATE-2 (drain `pat:*`
  -- tag append) against `otel_logs_and_spans`. Set False to pause both writes
  -- when the table is under decompression pressure from compressed-chunk
  -- updates. The rest of the pipeline (schema learning, error extraction,
  -- pattern persistence) keeps running.
  , hashUpdateMaxAgeSecs :: Int
  -- ^ Skip UPDATE-1/UPDATE-2 for rows whose `timestamp` is older than this
  -- many seconds. Updates to already-compressed chunks force TimescaleDB to
  -- decompress them; capping at ~2h keeps writes on the hot, uncompressed
  -- tail.
  , -- Schema-learning knobs (see "Pkg.SchemaLearning").
    enableSchemaLearning :: Bool
  -- ^ Kill switch for the in-process schema-learning pipeline. When False,
  -- 'observeSpans' is skipped on the hot path and the flush fiber doesn't
  -- start. Use this if the catalog needs to be disabled in prod without a
  -- redeploy.
  , schemaFlushIntervalSecs :: Int
  , schemaCatalogExamples :: Int
  , schemaCatalogMaxKeysPerProject :: Int
  , schemaCatalogMaxBytesPerShard :: Int
  , schemaCatalogMaxFieldsPerEntry :: Int
  -- ^ Hard cap on @template.fields@ size for a single catalog entry. Past
  -- this, new field paths from the walk are silently dropped. Prevents one
  -- pathological span (deeply-nested vendor payload, high-cardinality JSON
  -- key) from blowing the shard.
  , schemaLearnFullThreshold :: Int
  , schemaLearnSampleEveryN :: Int
  , processedAtCutoff :: UTCTime
  -- ^ Must match the `timestamp >=` literal in migration 0064's partial index.
  -- The safety-net query and the partial-index WHERE clause both filter
  -- rows by this cutoff so pre-deploy rows stay invisible to the worker
  -- and the post-deploy rows get stamped via UPDATE-1.
  }
  deriving stock (Generic)
  deriving anyclass (Default, FromEnv)


-- | Deliberately NOT derived. A third of these fields are secrets (@auth0Secret@,
-- @apiKeyEncryptionSecretKey@, @stripeSecretKey@, @smtpPassword@, @basicAuthPassword@,
-- every bot token…), and 'EnvConfig' is embedded in types that DO derive 'Show'
-- ('Pages.BodyWrapper.BWConfig'), so a single @show@ of a page config in a log line or an
-- exception message would print the deployment's entire credential set. Deriving cannot
-- express redaction, which is the one case that outranks the derive-everything rule; a
-- field-by-field allowlist would silently leak the next secret someone adds.
instance Show EnvConfig where
  showsPrec _ _ = showString "EnvConfig{redacted}"


-- | The project plan does not identify a hosted deployment.
--
-- >>> let cloud = (defConfig :: EnvConfig) {hostUrl = "https://app.monoscope.tech/"}
-- >>> let enabled = cloud {enableHostedActivation = True}
-- >>> map hostedActivation [cloud, enabled, enabled {environment = Dev}, enabled {hostUrl = "https://self.example/"}]
-- [False,True,False,False]
hostedActivation :: EnvConfig -> Bool
hostedActivation cfg = cfg.enableHostedActivation && cfg.environment == Prod && cfg.hostUrl == "https://app.monoscope.tech/"


hostedKitKey :: EnvConfig -> Maybe Text
hostedKitKey cfg = cfg.convertkitApiKey <$ guard (hostedActivation cfg && not (T.null cfg.convertkitApiKey))


-- | An unset ENVIRONMENT is production: Dev opens the public @/dev@ routes, so it must be asked for.
--
-- >>> (defConfig :: EnvConfig).environment
-- Prod
instance DefConfig EnvConfig where
  defConfig =
    (def :: EnvConfig)
      { port = 8080
      , -- Unsigned billing events used to be applied with only a log line, so anyone could put
        -- a project on a paid plan or cancel someone else's. LS_WEBHOOK_SIG_ENFORCE=false
        -- restores logging-only while a signing secret is being rolled out.
        lsWebhookSigEnforce = True
      , grpcHosts = ["0.0.0.0"]
      , httpHost = "*4"
      , trustedProxyCidrs = mapMaybe (readMaybe . toString @Text) ["127.0.0.0/8", "::1/128"]
      , environment = Prod
      , telemetryEndpoint = "https://app.monoscope.tech/telemetry/v1/report"
      , migrationsDir = "./static/migrations/"
      , messagesPerPubsubPullBatch = 1000
      , rrwebTopics = ["rrweb-client"]
      , rrwebDeadLetterTopic = "rrweb_deadletter"
      , replayBatchSize = 0 -- 0 = derive at runtime as messagesPerPubsubPullBatch `div` 2
      , loggingDestination = Logging.StdOut
      , logLevel = LogInfo -- Default to Info level
      , smtpPort = 465
      , smtpTls = True
      , maxConcurrentJobs = 4 -- Sane default, can be increased based on CPU cores
      , showDemoProject = False -- Default to hidden
      , postmarkFromEmail = "hello@monoscope.tech"
      , openaiModel = "gpt-5.6-luna#high"
      , impactReviewProvider = "openai"
      , gitHash = "dev"
      , -- "minimal" is not a reasoning effort gpt-5.6-luna accepts; the API 400s
        -- on it, which silently killed every judge call (log- and error-pattern
        -- merge) with "LLM judge failed". "low" is the cheapest one it takes.
        enableEndpointGroupReview = True
      , enableEndpointGroupAutoApply = True
      , enableErrorGroupReview = True
      , enableErrorGroupAutoApply = False
      , enableErrorMaskPromotion = False
      , openaiSmallModel = "gpt-5.6-luna#low"
      , uptimeProbeRegion = "eu-west"
      , aiInputMicrousdPerMillionTokens = AIPrice 0
      , aiOutputMicrousdPerMillionTokens = AIPrice 0
      , typesafeModel = "jev-latest"
      , decisionInputMicrousdPerMillionTokens = AIPrice 0
      , kafkaGroupConcurrency = 4
      , enableKafkaDeadLetterService = True
      , enableOtlpGrpcService = True
      , geoipDbPath = ""
      , extractionWorkerShards = 4
      , extractionQueueCapacity = 64
      , drainFlushBatchSize = 1000
      , drainFlushMaxAgeSecs = 60
      , drainRehydrateIntervalSecs = 300
      , maxBufferedSpans = 100000
      , maxDrainTrees = 200
      , traceViewTimeoutSecs = 20
      , enableHashUpdates = True
      , hashUpdateMaxAgeSecs = 7200
      , enableSchemaLearning = True
      , schemaFlushIntervalSecs = 60
      , schemaCatalogExamples = 20
      , schemaCatalogMaxKeysPerProject = 500
      , schemaCatalogMaxBytesPerShard = 67108864
      , schemaCatalogMaxFieldsPerEntry = 2000
      , schemaLearnFullThreshold = 200
      , schemaLearnSampleEveryN = 200
      , -- MUST match the literal in static/migrations/0064_processed_at_safety_net.sql.
        -- The partial index `idx_otel_unprocessed` filters on `timestamp >= this`,
        -- so a mismatched default would silently orphan post-cutoff rows from the
        -- safety-net query. `def :: UTCTime` is 1858-11-17 (ModifiedJulianDay 0),
        -- which would make every historical row eligible — the exact failure mode
        -- the migration H1 rationale rules out.
        processedAtCutoff = UTCTime (fromGregorian 2026 4 15) 0
      }


instance Var Projects.ProjectId where
  fromVar = fmap DeriveUtils.UUIDId . UUID.fromString
  toVar = UUID.toString . DeriveUtils.unUUIDId


instance Var [Projects.ProjectId] where
  fromVar = traverse (fromVar . toString) . filter (not . T.null) . map T.strip . T.splitOn "," . toText
  toVar = toString . T.intercalate "," . map (toText . toVar)


-- Support unmarshalling a coma separated text into a text list
instance Var [Text] where
  fromVar = Just . T.splitOn "," . toText
  toVar = toString . T.intercalate ","


instance Var [IP.IPRange] where
  fromVar = traverse (readMaybe . toString) . filter (not . T.null) . map T.strip . T.splitOn "," . toText
  toVar = toString . T.intercalate "," . map show


newtype AIPrice = AIPrice {aiPriceMicrousd :: Int}
  deriving stock (Eq, Generic, Show)
  deriving newtype (Default)


instance Var AIPrice where
  fromVar value = do
    amount <- readMaybe value
    AIPrice amount <$ guard (amount >= 0)
  toVar = show . aiPriceMicrousd


-- | A validated Twilio Content Template SID: "HX" followed by 32 hexadecimal digits.
newtype TwilioContentSid = TwilioContentSid Text
  deriving stock (Eq, Generic, Show)


mkTwilioContentSid :: Text -> Maybe TwilioContentSid
mkTwilioContentSid sid =
  TwilioContentSid sid <$ guard (T.length sid == 34 && T.take 2 sid == "HX" && T.all isHexDigit (T.drop 2 sid))


twilioContentSidText :: TwilioContentSid -> Text
twilioContentSidText (TwilioContentSid sid) = sid


instance Var TwilioContentSid where
  fromVar = mkTwilioContentSid . toText
  toVar = toString . twilioContentSidText


-- | @LOG_LEVEL@: log-base's own spellings (@trace@, @info@, @attention@), case-insensitive.
instance Var LogLevel where
  fromVar = rightToMaybe . readLogLevelEither . T.toLower . toText
  toVar = toString . showLogLevel


-- Rename to AppContext

type HostStatsKey = (Projects.ProjectId, Endpoints.HostQuery)


type EndpointStatsKey = (Projects.ProjectId, Endpoints.EndpointQuery)


-- | Identifies a source blob as fetched: @(credential, host, apiBase, owner, repo, ref, path)@.
-- The credential is part of the key, so a blob is only served under the grant that read it:
-- another project naming the same owner/repo, or another host spelling it alike, misses.
type CodeBlobKey = (DeriveUtils.UUIDId "github_credential", Text, Maybe Text, Text, Text, Text, Text)


data AuthContext = AuthContext
  { httpManager :: HC.Manager
  -- ^ Traced, pooled TLS for every outbound call that names no other manager: S3 and the HTTP effect.
  , tenantManager :: HC.Manager
  -- ^ Git hosts and a project's own S3: internal addresses refused, no redirect followed.
  , scrapeManager :: HC.Manager
  -- ^ Prometheus scrapes and dashboard files: internal addresses refused, 10s timeout, a body over 10 MB fails.
  , probeManager :: HC.Manager
  -- ^ Uptime probes: as 'scrapeManager', but a response body stops at 1 MB.
  , pool :: Pool.Pool Connection
  , jobsPool :: Pool.Pool Connection
  , timefusionPgPool :: Pool.Pool Connection
  , hasqlPool :: OHasql.TracedPool
  , hasqlJobsPool :: OHasql.TracedPool
  , hasqlTimefusionPool :: OHasql.TracedPool
  , timefusionWrite :: Telemetry.TfWrite
  -- ^ Whether the "timefusion" pool actually points at a plain Postgres (tests),
  -- which — like the pg leg — needs id/JSON cast to native uuid/jsonb. Real
  -- TimeFusion rejects those OIDs and coerces bare text→Variant, so prod is False.
  -- This describes pool wiring, hence it lives here and not on env-decoded EnvConfig.
  , projectCache :: Cache Projects.ProjectId Projects.ProjectCache
  , logsPatternCache :: Cache Projects.ProjectId (V.Vector Text)
  , hostStatsCache :: Cache HostStatsKey [Endpoints.HostEvents]
  -- ^ api_catalog per-host traffic stats. The underlying telemetry aggregate scans a
  -- full window of spans (tens of seconds), so tab and period toggles must not re-run
  -- it; a few minutes of staleness is invisible on a rolling 24h count.
  , endpointStatsCache :: Cache EndpointStatsKey (V.Vector Endpoints.EndpointRequestStats, Int)
  -- ^ endpoints-list per-endpoint traffic stats; same deal as 'hostStatsCache'.
  , rawQueryFlights :: QueryCache.RawQueryFlights
  -- ^ Coalesces identical endpoint-widget SQL misses within this web process.
  -- Completed results live in PostgreSQL's query_cache and are shared by replicas.
  , infrastructureCache :: Cache Containers.ContainerSnapshotKey (V.Vector Containers.ContainerRow)
  -- ^ One expensive metrics pivot feeds every infrastructure tab and detail drawer.
  , llmReadsCache :: Cache Containers.ContainerSnapshotKey LLMReads
  -- ^ The LLM page's last telemetry reads, so switching between its tabs shows no skeleton.
  , codeBlobCache :: Cache CodeBlobKey ByteString
  -- ^ Source blobs for stack-trace code context, keyed @(owner, repo, ref, path)@. One git-host
  -- API call per frame opened otherwise, and a hot issue viewed repeatedly re-fetches every
  -- time — a rate-limit stall then presents as the panel silently not filling in. Only
  -- successful fetches are stored, so a 404 or a revoked token is never cached.
  , repoListCache :: Cache (DeriveUtils.UUIDId "github_credential") [Git.GitRepo]
  -- ^ The repository picker on the code-mappings settings page. Listing them mints an
  -- installation token and calls the git host, which put a 1.5s round trip in front of a
  -- settings page that renders in 0.2s otherwise. Keyed by credential, so re-granting or
  -- revoking one is not masked by another's entry, and only successes are stored.
  -- Spelled structurally rather than as @GitSync.GitHubCredentialId@: importing that module
  -- here closes a cycle through 'Models.Projects.ProjectApiKeys'.
  , projectKeyCache :: Cache Text (Maybe (Projects.ProjectId, ApiKeyScope))
  , keyUseStamps :: Cache (KeyUse, Text) ()
  , extractionWorker :: ExtractionWorker.WorkerState Telemetry.OtelLogsAndSpans
  , traceSessionCache :: QueryCache.TraceSessionCache
  , tfCircuit :: ExtractionWorker.CircuitBreaker
  , demoReadSlots :: QSem
  -- ^ How many connections the public demo project's reads ('withDemoSlot') may hold at once
  -- across every pool, so its anonymous readers cannot starve the tenants sharing those pools.
  , ingestBudget :: IngestBudget.IngestBudget
  , metricCatalogBuffer :: Telemetry.MetricCatalogBuffer
  , liveTail :: LiveTail.Runtime
  -- ^ Live Tail's subscription cache, local hub and emit callback. Assembled at startup
  -- because the emit callback depends on the chosen transport, which depends on config that
  -- is only complete here.
  , config :: EnvConfig
  , -- App-lifetime ki scope for fire-and-forget work that must outlive the request
    -- (Slack/Twilio handlers ACK fast, then process in the background). Nothing in
    -- non-server contexts (tests); see 'System.Tracing.forkBackground'.
    backgroundScope :: Maybe Ki.Scope
  , geoDb :: Maybe GeoIP2.GeoDB
  }
  deriving stock (Generic)


-- ===============

-- | @Var@ derived via 'WrappedEnumSC' encodes to "prod"/"staging"/"dev" and
-- decodes case-insensitively (via @toPascal . fromSnake@), so existing
-- @ENVIRONMENT=DEV@/@PROD@/@STAGING@ deployments keep working.
data DeploymentEnv = Prod | Staging | Dev
  deriving stock (Eq, Generic, Read, Show)
  deriving (Var) via DeriveUtils.WrappedEnumSC 'Nothing "" DeploymentEnv


instance Default DeploymentEnv where
  def = Staging


-- | The job tables a process with background jobs runs. The review worker (JOB_QUEUES=long) runs only
-- reviews and workspace builds, the jobs that need its VM slots, and leaves the general queue to the app.
data JobQueues = JQAll | JQLong
  deriving stock (Eq, Generic, Read, Show)
  deriving (Var) via DeriveUtils.WrappedEnumSC 'Nothing "JQ" JobQueues


instance Default JobQueues where
  def = JQAll


-- | Writes stamp @ingested_at@ only once TimeFusion has the column; until then an INSERT naming it fails.
storeHasReceiptColumn :: Pool Connection -> IO Bool
storeHasReceiptColumn p = either (\(_ :: SomeException) -> False) (const True) <$> Safe.try (Pool.withResource p \c -> PG.query_ c "SELECT ingested_at FROM otel_logs_and_spans LIMIT 0" :: IO [PG.Only (Maybe UTCTime)])


withDemoSlot :: (MonadIO m, Safe.MonadMask m) => AuthContext -> Projects.ProjectId -> m a -> m a
withDemoSlot ctx pid
  | pid == Projects.demoProjectId = Safe.bracket_ (liftIO $ waitQSem ctx.demoReadSlots) (liftIO $ signalQSem ctx.demoReadSlots)
  | otherwise = id


-- | The demo's TimeFusion reads in @act@ take the demo slot one statement at a time, so a stream
-- that reads after its handler returns is still bounded and nesting is free.
withDemoSlotEff :: (IOE :> es, Labeled "timefusion" Hasql.Hasql :> es, Reader.Reader AuthContext :> es) => Projects.ProjectId -> Eff es a -> Eff es a
withDemoSlotEff pid act
  | pid == Projects.demoProjectId = Reader.ask @AuthContext >>= \ctx -> Hasql.slotTimefusion ctx.demoReadSlots ctx.hasqlTimefusionPool act
  | otherwise = act


-- | Managers for user-supplied destinations, refusing every address @refused@ matches:
-- (tenant, scrape, probe). The tenant one (Git origins, a project's own S3) follows no redirect,
-- since a redirect would carry its credentials elsewhere, fails a body over 128 MB, above the
-- largest replay object we write, and gives up on a request not sent and answered within 30s:
-- http-client times only the wait for the answer, so an endpoint that stopped reading the body
-- held its caller (a shared kafka worker) forever. Scrape and probe time out after 10s; a scrape
-- body over 10 MB fails, a probe's stops at 1 MB. Reading any body gives up after 30s.
newProbeManagers :: (String -> Int -> IO [NS.AddrInfo]) -> (IP.IP -> Bool) -> IO (HC.Manager, HC.Manager, HC.Manager)
newProbeManagers resolve refused = do
  ctx <- NC.initConnectionContext
  let public = HCTLS.tlsManagerSettings{HC.managerRawConnection = pure $ publicOnly resolve refused ctx False, HC.managerTlsConnection = pure $ publicOnly resolve refused ctx True}
      timed = public{HC.managerResponseTimeout = HC.responseTimeoutMicro 10_000_000}
  (,,)
    <$> Tracing.newTracedManager
      public
        { HC.managerModifyRequest = \r -> pure r{HC.redirectCount = 0}
        , HC.managerModifyResponse = capBody False 134_217_728
        , HC.managerWrapException = \r act -> HC.managerWrapException public r $ maybe (Safe.throwIO $ userError "request not sent and answered within 30s") pure =<< timeout 30_000_000 act
        }
    <*> Tracing.newTracedManager timed{HC.managerModifyResponse = capBody False 10_485_760}
    <*> Tracing.newTracedManager timed{HC.managerModifyResponse = capBody True 1_048_576}
  where
    -- Past @limit@ bytes a truncating body ends, any other fails; so does one still unread at 30s.
    capBody truncating limit response = do
      left <- newIORef (limit :: Int)
      deadline <- (+ 30) <$> getMonotonicTime
      let refuse = Safe.throwIO $ userError "response body over its size or time limit"
      pure
        response
          { HC.responseBody =
              readIORef left >>= \n ->
                if n <= 0 && truncating
                  then pure mempty
                  else do
                    remaining <- (deadline -) <$> getMonotonicTime
                    chunk <- maybe refuse pure =<< timeout (max 0 $ round $ remaining * 1_000_000) (HC.brRead $ HC.responseBody response)
                    writeIORef left (n - BS.length chunk)
                    if BS.length chunk > n && not truncating then refuse else pure $ BS.take n chunk
          }


-- | The system resolver, as 'newProbeManagers' takes it.
resolveHost :: String -> Int -> IO [NS.AddrInfo]
resolveHost host port = NS.getAddrInfo (Just NS.defaultHints{NS.addrSocketType = NS.Stream}) (Just host) (Just $ show port)


-- | Probe, scrape and tenant targets are user-supplied. 'Utils.safeScrapeUrl' vets the URL's
-- literal host when it is saved; this vets every address the name resolves to, then dials one of
-- those very addresses (TLS over that socket, verified against the name). Letting http-client or
-- the TLS library resolve again would let a rebinding answer reach an internal address.
publicOnly :: (String -> Int -> IO [NS.AddrInfo]) -> (IP.IP -> Bool) -> NC.ConnectionContext -> Bool -> Maybe NS.HostAddress -> String -> Int -> IO HCI.Connection
publicOnly resolve refused ctx secure _ host port = do
  addrs <- resolve host port
  let ips = mapMaybe (fmap fst . IP.fromSockAddr . NS.addrAddress) addrs
  vetted <- maybe (Safe.throwIO $ userError $ "refusing to connect to an internal address for " <> host) pure $ guard (not (null ips || any refused ips)) *> nonEmpty addrs
  -- IPv4 first: an unroutable IPv6 answer would otherwise stall the connect.
  sock <- dial $ NE.sortWith ((/= NS.AF_INET) . NS.addrFamily) vetted
  if secure
    then Safe.onException (NC.connectFromSocket ctx sock (NC.ConnectionParams host (fromIntegral port) (Just def) Nothing)) (NS.close sock) >>= \c -> HCI.makeConnection (NC.connectionGetChunk c) (NC.connectionPut c) (NC.connectionClose c)
    else HCI.socketConnection sock 8192
  where
    dial (a :| rest) = Safe.bracketOnError (NS.openSocket a) NS.close (\s -> s <$ NS.connect s (NS.addrAddress a)) `Safe.catchIO` \e -> maybe (Safe.throwIO e) dial (nonEmpty rest)


configToEnv :: IOE :> es => EnvConfig -> Eff es AuthContext
configToEnv config = do
  httpManager <- liftIO $ Tracing.newTracedManager HCTLS.tlsManagerSettings
  (tenantManager, scrapeManager, probeManager) <- liftIO $ newProbeManagers resolveHost internalAddress
  let createPgConnIO = PG.connectPostgreSQL $ DeriveUtils.addKeepaliveParams $ encodeUtf8 config.databaseUrl
      -- Raise TimescaleDB DML decompression limit for UPDATE queries on compressed hypertables
      tfParams =
        DeriveUtils.appendConnParams
          [("options", "-c%20timescaledb.max_tuples_decompressed_per_dml_transaction%3D0")]
          (DeriveUtils.addKeepaliveParams (encodeUtf8 config.timefusionPgUrl))
  let createTimefusionPgConnIO = DeriveUtils.connectPostgreSQL tfParams
  when config.migrateAndInitializeOnStart $ liftIO do
    conn <- createPgConnIO
    initializationRes <- Migrations.runMigration conn Migrations.defaultOptions Migrations.MigrationInitialization
    blueMessage ("migration initialized " <> show initializationRes)
    migrationRes <- runPendingMigrations conn (toString config.migrationsDir :: FilePath)
    blueMessage ("migration result " <> show migrationRes)
    -- Fail-fast on MigrationError. postgresql-simple-migration stops at the
    -- first failure (e.g. a checksum mismatch from an edited migration file)
    -- and previously we logged + continued, so every later migration was
    -- silently skipped and the app booted with a broken schema. Caused the
    -- 2026-05-11 schema-flusher crash loop when an edit to 0091 blocked 0092.
    case migrationRes of
      Migrations.MigrationError msg ->
        Relude.error
          $ "migration failed: "
          <> toText msg
          <> " — refusing to start with a half-applied schema. \
             \If you edited an already-applied migration, add a new \
             \follow-up file instead of editing in place."
      _ -> pass
    remainingTraceSchemas <-
      fromMaybe 0
        . viaNonEmpty head
        . map PG.fromOnly
        <$> PG.query_
          conn
          "SELECT count(*)::bigint FROM projects.dashboards WHERE schema IS NOT NULL AND jsonb_path_exists(schema, 'strict $.** ? (@.type == \"traces\")')"
    Metrics.count Metrics.dashboardLegacyTraceSchemas remainingTraceSchemas []
    PG.close conn
  pool <- liftIO $ Pool.newPool (Pool.defaultPoolConfig createPgConnIO PG.close 30 20 & setNumStripes (Just 4))
  jobsPool <- liftIO $ Pool.newPool (Pool.defaultPoolConfig createPgConnIO PG.close 30 10 & setNumStripes (Just 2))
  -- Keep bursty chart connections reusable, but retire idle handles before the
  -- PGWire proxy's five-minute timeout. Thirty minutes retained closed sockets;
  -- thirty seconds previously caused excessive connection churn.
  let timefusionIdleSeconds = 240 :: Int
  -- This pool bounds the *postgresql-simple* reads against TimeFusion — resource-pool
  -- blocks once it is exhausted, so it staggers a dashboard's widgets for free.
  -- It is NOT the whole concurrency limit: `hasqlTimefusionPool` below opens 30
  -- more, and the log explorer's `selectLogTable` goes through that one. Fleet-wide
  -- the ceiling is (8 + 30) x 3 replicas, and TF's `CLIENT_PGWIRE_POOL` /
  -- `CLIENT_HASQL_POOL` size its sort budget off these two numbers — keep them in step.
  -- It has to be this low, because TF's sort machinery reserves
  -- `sort_spill_reservation_bytes` per partition UP FRONT and unspillably:
  -- the pool must fit N x partitions x that reservation. 8 x 24 x 64 MiB =
  -- 12 GiB of TF's 16 GiB query pool. At the 128 MiB prod was running on
  -- 2026-09-10 even five concurrent sorts filled it, which is how the
  -- Overview/Infra tab killed a 28.8 MiB request with `Resources exhausted`.
  -- Note this pool also serves Anomalies and the log explorer, so it throttles
  -- those reads too — that is the price of not failing them instead.
  timefusionPgPool <- liftIO $ Pool.newPool (Pool.defaultPoolConfig createTimefusionPgConnIO PG.close (fromIntegral timefusionIdleSeconds) 8 & setNumStripes (Just 2))
  let mainHasqlSettings = DeriveUtils.addKeepaliveParams $ encodeUtf8 config.databaseUrl
      tfHasqlSettings = tfParams
  hasqlPool <- liftIO $ DeriveUtils.mkHasqlPool 20 mainHasqlSettings
  hasqlJobsPool <- liftIO $ DeriveUtils.mkHasqlPool 10 mainHasqlSettings
  hasqlTimefusionPool <- liftIO $ DeriveUtils.mkHasqlPoolWithIdleTimeout (fromIntegral timefusionIdleSeconds) 30 tfHasqlSettings
  projectCache <- liftIO $ newCache (Just $ TimeSpec (30 * 60) 0)
  projectKeyCache <- liftIO $ newCache (Just $ TimeSpec (5 * 60) 0)
  keyUseStamps <- liftIO $ newCache (Just $ TimeSpec (60 * 60) 0)
  logsPatternCache <- liftIO $ newCache (Just $ TimeSpec (30 * 60) 0)
  hostStatsCache <- liftIO $ newCache (Just $ TimeSpec 300 0)
  endpointStatsCache <- liftIO $ newCache (Just $ TimeSpec 300 0)
  rawQueryFlights <- liftIO QueryCache.newQueryFlights
  infrastructureCache <- liftIO $ newCache (Just $ TimeSpec 15 0)
  llmReadsCache <- liftIO $ newCache (Just $ TimeSpec 60 0)
  -- 15 min: a mutable ref (a branch name) must not pin a stale blob for long, and the value
  -- here is collapsing the burst of frames opened while reading ONE issue, not long-term
  -- storage. A commit-sha ref is immutable and would tolerate far longer, but the key cannot
  -- tell the two apart, so the shorter bound wins.
  codeBlobCache <- liftIO $ newCache (Just $ TimeSpec (15 * 60) 0)
  -- 10 min: the picker only has to be right by the time someone links a repo, and a repo
  -- added to the installation while the page is open is one reload away either way.
  repoListCache <- liftIO $ newCache (Just $ TimeSpec (10 * 60) 0)
  extractionWorker <- liftIO $ ExtractionWorker.initWorkerState config.extractionWorkerShards config.extractionQueueCapacity
  traceSessionCache <- liftIO QueryCache.newTraceSessionCache
  tfCircuit <- liftIO ExtractionWorker.newCircuitBreaker
  demoReadSlots <- liftIO $ newQSem 4
  ingestBudget <- liftIO IngestBudget.newIngestBudget
  metricCatalogBuffer <- liftIO Telemetry.newMetricCatalogBuffer
  -- The emit callback is the local hub by default. Server startup replaces it with the Kafka
  -- producer when the deployment is split; wiring it here means a context built outside the
  -- server (tests, CLI, jobs) still has a working single-process Live Tail rather than a
  -- partially-initialised field.
  liveTail <- liftIO do
    cache <- LiveTail.newSubCache
    hub <- LiveTail.newHub
    -- Brokers, not 'enableKafkaService': that flag differs between web and ingest pods in a
    -- split deployment, so reading it would have the two roles pick different transports.
    -- Everything else Live Tail needs is a constant in "Pkg.LiveTail" — none of it is a
    -- deployment decision, and an operator asked to pick a lease length has no way to answer.
    relayBuffer <- LiveTail.newRelayBuffer
    pure
      LiveTail.Runtime
        { transport = LiveTail.transportFor config.kafkaBrokers
        , cache
        , hub
        , relayBuffer
        , emit = LiveTail.deliver hub
        }
  -- Seed the parser whitelist + /api/v1/schema handler from a live
  -- introspection of @otel_logs_and_spans@. Non-fatal: a missing table
  -- during partial migration falls back to 'flattenedOtelAttributesBuiltin'
  -- so the server still boots.
  liftIO $ introspectAndCacheOtelColumns pool
  stampsReceipt <- liftIO $ storeHasReceiptColumn timefusionPgPool
  -- A missing or corrupt GeoIP file must not stop the server booting; errors just go unplaced.
  geoDb <-
    liftIO $ join <$> forM (guarded (not . T.null) config.geoipDbPath) \path ->
      Safe.try (GeoIP2.openGeoDB (toString path)) >>= \case
        Right db -> pure (Just db)
        Left (e :: SomeException) -> Nothing <$ blueMessage ("GeoIP disabled, cannot open " <> path <> ": " <> show e)
  pure
    AuthContext
      { pool
      , jobsPool
      , timefusionPgPool
      , hasqlPool
      , hasqlJobsPool
      , hasqlTimefusionPool
      , timefusionWrite = Telemetry.TfWrite{pgTypes = False, stampsReceipt} -- prod TF is a real TimeFusion: bare text→Variant
      , httpManager
      , tenantManager
      , scrapeManager
      , probeManager
      , projectCache
      , projectKeyCache
      , keyUseStamps
      , logsPatternCache
      , hostStatsCache
      , endpointStatsCache
      , rawQueryFlights
      , infrastructureCache
      , llmReadsCache
      , codeBlobCache
      , repoListCache
      , extractionWorker
      , traceSessionCache
      , tfCircuit
      , demoReadSlots
      , ingestBudget
      , metricCatalogBuffer
      , liveTail
      , config
      , backgroundScope = Nothing
      , geoDb
      }


-- | Same effect as @Migrations.runMigration conn defaultOptions (MigrationDirectory dir)@,
-- but checks all already-applied checksums in a single round trip instead of one @SELECT@
-- per file. On a remote/high-latency dev DB, 100+ migration files each costing a round trip
-- turned every ghcid reload into a ~30s stall. Files that are new or checksum-mismatched still
-- go through the library's own 'Migrations.MigrationFile' path, so failure detection (incl. the
-- 2026-05-11-style edited-migration case) is unchanged.
runPendingMigrations :: Connection -> FilePath -> IO (Migrations.MigrationResult String)
runPendingMigrations conn dir = do
  files <- sort . filter (not . isPrefixOf ".") <$> getDirectoryContents dir
  applied <- M.fromList . map (\m -> (decodeUtf8 m.schemaMigrationName, m.schemaMigrationChecksum)) <$> Migrations.getMigrations conn
  let checksum = encodeUtf8 . B64.extractBase64 . B64.encodeBase64 . MD5.hash
      isPending f = (\c -> M.lookup (toText f) applied /= Just (checksum c)) <$> readFileBS (dir <> "/" <> f)
  pending <- filterM isPending files
  Migrations.runMigration conn Migrations.defaultOptions $ Migrations.MigrationCommands [Migrations.MigrationFile f (dir <> "/" <> f) | f <- pending]


getAppContext :: Eff '[Fail, IOE] AuthContext
getAppContext = do
  config <- liftIO (decodeWithDefaults defConfig)
  when (T.null $ T.strip config.timefusionPgUrl) $ fail "TIMEFUSION_PG_URL is required: telemetry is stored in TimeFusion (see docs/configuration.md)"
  configToEnv config


-- | Query 'information_schema.columns' for each queryable telemetry table once
-- at startup and seed its parser column cache (which splits the flattened
-- @___@ columns from the bare ones). Best-effort per table: any exception
-- (missing table during migration, lost pg conn) logs a warning and falls back
-- to the hand-coded builtin so the server still boots.
--
-- Both tables are seeded because KQL validates against whichever one the query
-- reads; before @otel_metrics@ had a column set of its own, metrics queries
-- skipped validation entirely and shipped spans-only fields to TimeFusion.
introspectAndCacheOtelColumns :: Pool.Pool Connection -> IO ()
introspectAndCacheOtelColumns pool =
  forM_ ([("otel_logs_and_spans", ParserExpr.setOtelColumns), ("otel_metrics", ParserExpr.setMetricsColumns)] :: [(Text, [(Text, Text)] -> IO ())]) \(table, seed) -> do
    result <- Safe.try $ Pool.withResource pool $ \conn ->
      ( PG.query
          conn
          "SELECT column_name::text, udt_name::text FROM information_schema.columns \
          \WHERE table_schema = 'public' AND table_name = ?"
          (PG.Only table)
          :: IO [(Text, Text)]
      )
    case result of
      Right cols -> seed cols
      Left (e :: SomeException) ->
        blueMessage $ "C1: " <> table <> " introspection failed, using builtin attribute set: " <> show e
