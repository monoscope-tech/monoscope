module Models.Projects.Projects (
  OnboardingStep (..),
  -- Users
  User (..),
  userDisplayName,
  userLabel,
  UserId,
  pattern UserId,
  systemUserId,
  createUser,
  userIdByEmail,
  insertUser,
  userById,
  userByEmail,
  createEmptyUser,
  -- Projects
  Project (..),
  ProjectListItem (..),
  ProjectId,
  CreateProject (..),
  ProjectS3Bucket (..),
  insertProject,
  projectIdFromText,
  demoProjectId,
  demoGuestEmail,
  isDemoGuest,
  usersByProjectId,
  projectEmailRecipients,
  projectPhoneRecipients,
  accessibleMembership,
  guestOnlyOnDemo,
  freeTierOwner,
  usersByIds,
  selectProjectsForUser,
  restrictedFreeProjectTitles,
  getProjectsByPhoneNumber,
  linkPhoneNumber,
  activeProjects,
  activeNonOnboardingProjectIds,
  recentlyActiveProjectIds,
  newProjectsSince,
  updateProject,
  patchProjectSettings,
  ProjectPatch (..),
  deleteProject,
  updateProjectPricing,
  updateProjectBilling,
  completeOnboardingStep,
  completeOnboardingStepSql,
  PlanName (..),
  PlanChange (..),
  PlanTransition,
  runPlanTransition,
  DowngradeReason (..),
  SubId (..),
  SubItemId (..),
  OrderId (..),
  CustomerId (..),
  projectById,
  activeProjectById,
  SubItemHolder (..),
  subItemHolder,
  projectByOrderId,
  projectByCustomerId,
  UserBilling (..),
  userBilling,
  projectBySubId,
  updateSubscriptionBySubId,
  projectCacheById,
  sampleUnderLock,
  SampleCounts (..),
  samplingToday,
  freeTierDailyMaxEvents,
  PlanLimits (..),
  planLimits,
  projectLimits,
  maxMonitorWindowMins,
  freeTierExceededMessage,
  freeTierDailyReplayBytes,
  freeTierReplayExceededMessage,
  admitFreeTierReplay,
  freeTierDailyLimit,
  claimFreeTierNotice,
  FreeTierNotice (..),
  ProjectCache (..),
  ProjectCacheRow (..),
  defaultProjectCache,
  updateProjectS3Bucket,
  includeAlertUserIdentity,
  setIncludeAlertUserIdentity,
  setRequireBoundPubsub,
  requireKeyOfQuietPubsub,
  QueryLibItemId,
  QueryLibType (..),
  QueryLibItem (..),
  queryLibHistoryForUser,
  queryLibInsert,
  queryLibTitleEdit,
  queryLibItemDelete,
  -- Billing
  BillingProvider (..),
  billingProviderFromSubId,
  projectProvider,
  Plan (..),
  parsePlan,
  isPaidPlan,
  isFreeTier,
  isByosPlan,
  thirtyDayRetentionProjects,
  isOnboarding,
  LemonSub (..),
  LemonSubId,
  pattern LemonSubId,
  addSubscription,
  getTotalUsage,
  getDailyUsageBreakdown,
  DailyUsage (..),
  AIUsageTotals (..),
  AIUsageSource (..),
  recordAIUsage,
  hourlyCallCap,
  AIRefusal (..),
  meteredAI,
  pricedTokens,
  estimatedTokens,
  getAIUsageTotals,
  aiDailyTokenCap,
  withinAIBudget,
  unbilledDailyTokens,
  -- Usage report submissions (chunked provider submissions)
  UsageSubmission (..),
  UsageSubmissionId,
  ChunkQuantity,
  mkChunkQuantity,
  chunkQuantityInt,
  UsageChunk (..),
  splitUsageIntoChunks,
  pendingUsageSubmissions,
  lastRejections,
  recordUsageWindow,
  UsageTotals (..),
  -- Metered billing dimensions
  MeterKind (..),
  meterQuantity,
  stripeMeterEventName,
  lemonSqueezyEventsEquivalent,
  MeterTarget (..),
  DormantReason (..),
  ProjectMeterConfig (..),
  projectMeterConfig,
  resolveMeterTarget,
  meterSubItemIds,
  setMeterSubItemId,
  markUsageSubmissionSucceeded,
  markUsageSubmissionFailed,
  SubmissionFailure (..),
  upgradeToPaid,
  downgradeToFree,
  downgradeToFreeBySubId,
  setPlanBySubId,
  updateStripeProjectBilling,
  -- Sessions
  PersistentSessionId (..),
  PersistentSession (..),
  Session (..),
  sessionAndProject,
  craftSessionCookie,
  SessionData (..),
  PSUser (..),
  PSProjects (..),
  addCookie,
  emptySessionCookie,
  sessionIdFromCookies,
  getSession,
  insertSession,
  sessionMaxAgeDays,
  getPersistentSession,
  SessionLapse (..),
  sessionLapse,
  newSession,
  -- Audit Log
  AuditEvent (..),
  AuditTarget (..),
  AuditTargetKind (..),
  AuditActor (..),
  logAuditS,
  logAudit,
  logAuditAs,
  auditedBulk,
  ActivitySource (..),
  ActorKind (..),
  ActivityEntry (..),
  projectActivity,
  ViewKind (..),
  RecentView (..),
  recordView,
  recentViews,
)
where

import Data.Aeson qualified as AE
import Data.ByteString.Lazy qualified as BSL
import Data.CaseInsensitive qualified as CI
import Data.Char (isDigit)
import Data.Default
import Data.Effectful.Hasql qualified as EHasql
import Data.Effectful.UUID (UUIDEff, genUUID)
import Data.HashMap.Strict qualified as HM
import Data.List (lookup, unzip4)
import Data.Map.Strict qualified as Map
import Data.OpenApi (ToParamSchema, ToSchema)
import Data.Text qualified as T
import Data.Text.Display
import Data.Time (Day, UTCTime (..), ZonedTime, addUTCTime, nominalDay)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Database.PostgreSQL.Entity.Types
import Database.PostgreSQL.Simple (FromRow, ToRow)
import Database.PostgreSQL.Simple.FromField (FromField)
import Database.PostgreSQL.Simple.Newtypes
import Database.PostgreSQL.Simple.ToField (ToField)
import Deriving.Aeson.Stock qualified as DAE
import Effectful
import Effectful.Error.Static qualified as EffError
import Effectful.Reader.Static qualified as EffReader
import Effectful.Time (Time, currentTime)
import GHC.Generics (Generically (..))
import Hasql.Interpolate qualified as HI
import Hasql.Statement (Statement)
import Hasql.Transaction qualified as Tx
import Hasql.Transaction.Sessions qualified as TxS
import Models.Ids (ProjectId, UserId, pattern UserId)
import Models.Projects.ApiKeyScope (announceKeys)
import Pkg.DeriveUtils (DB, SnakeSchema (..), UUIDId (..), WrappedEnumSC (..), WrappedEnumShow (..), columnsAs, idFromText, selectFrom)
import Pkg.IngestBudget qualified as IngestBudget
import Pkg.Parser.Stats (Section)
import Relude
import Servant (FromHttpApiData (..), Header, Headers, ServerError, addHeader, err302, errHeaders, getResponse)
import System.Envy (Var)
import Web.Cookie (SetCookie (setCookieHttpOnly, setCookieMaxAge, setCookieName, setCookiePath, setCookieSameSite, setCookieSecure, setCookieValue), defaultSetCookie, sameSiteLax)
import Web.FormUrlEncoded (FromForm)
import Web.HttpApiData (ToHttpApiData)
import Web.I18n qualified


instance AE.FromJSON (CI.CI Text) where
  parseJSON = fmap CI.mk . AE.parseJSON


instance AE.ToJSON (CI.CI Text) where
  toJSON = AE.toJSON . CI.original


-- | The creator recorded on rows the system makes rather than a person (API and
-- git-sync dashboards).
systemUserId :: UserId
systemUserId = UserId UUID.nil


data User = User
  { id :: UserId
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  , deletedAt :: Maybe UTCTime
  , active :: Bool
  , firstName :: Text
  , lastName :: Text
  , displayImageUrl :: Text
  , email :: CI.CI Text
  , isSudo :: Bool
  , phoneNumber :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default, FromRow, HI.DecodeRow, NFData, ToRow)
  deriving
    (Entity)
    via (GenericEntity '[Schema "users", TableName "users", PrimaryKey "id", FieldModifiers '[CamelToSnake]] User)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake User


-- | A member's name, when they have given one.
userDisplayName :: User -> Maybe Text
userDisplayName u = guarded (not . T.null) $ T.strip $ u.firstName <> " " <> u.lastName


-- | How a member is labelled where a name is required: their name, or their id.
userLabel :: User -> Text
userLabel u = fromMaybe u.id.toText $ userDisplayName u


createUser :: (Time :> es, UUIDEff :> es) => Text -> Text -> Text -> Text -> Eff es User
createUser firstName lastName picture email = do
  uid <- UserId <$> genUUID
  now <- currentTime
  pure
    $ User
      { id = uid
      , createdAt = now
      , updatedAt = now
      , deletedAt = Nothing
      , active = True
      , firstName = firstName
      , lastName = lastName
      , displayImageUrl = picture
      , email = CI.mk email
      , phoneNumber = Nothing
      , isSudo = False
      }


insertUser :: DB es => User -> Eff es ()
insertUser u = EHasql.interpExecute_ [HI.sql| INSERT INTO users.users (id, created_at, updated_at, deleted_at, active, first_name, last_name, display_image_url, email, phone_number, is_sudo) VALUES (#{u.id}, #{u.createdAt}, #{u.updatedAt}, #{u.deletedAt}, #{u.active}, #{u.firstName}, #{u.lastName}, #{u.displayImageUrl}, #{u.email}, #{u.phoneNumber}, #{u.isSudo}) |]


userById :: DB es => UserId -> Eff es (Maybe User)
userById uid = EHasql.interpOne (selectFrom @User <> [HI.sql| WHERE id = #{uid} |])


userByEmail :: DB es => Text -> Eff es (Maybe User)
userByEmail email = EHasql.interpOne (selectFrom @User <> [HI.sql| WHERE email = #{email} |])


userIdByEmail :: DB es => Text -> Eff es (Maybe UserId)
userIdByEmail email = EHasql.interpOne [HI.sql|select id from users.users where email=#{email}|]


-- | Get-or-create by email. @DO UPDATE@ rather than @DO NOTHING@ because
-- @DO NOTHING@ suppresses the @RETURNING@ row, so an email that already existed
-- came back as 'Nothing' — and the invite-members handler turned that into a 500.
-- Its caller does lookup-then-insert with no lock between, so two people inviting
-- the same new address is enough to hit it.
--
-- The @SET@ is a deliberate no-op write on the conflict target: it exists only to
-- make the row visible to @RETURNING@. It must not touch @active@ — assigning
-- @excluded.active@ would silently reactivate a deactivated user on every invite.
createEmptyUser :: DB es => Text -> Eff es (Maybe UserId)
createEmptyUser email = EHasql.interpOne [HI.sql| insert into users.users (email, active) values (#{email}, TRUE) on conflict (email) do update set email = excluded.email returning id |]


---------------------------------
projectIdFromText :: Text -> Maybe ProjectId
projectIdFromText = idFromText


-- | The public demo project. World-readable by design, and the id the auth layers
-- special-case: the nil UUID. Spelled once so the web bypass ('Web.Auth.sessionByID'),
-- the API bypass ('Web.Auth.apiKeyAuthHandler'), the write guard
-- ('Utils.isDemoAndNotSudo') and 'sessionAndProject' below cannot drift apart.
demoProjectId :: ProjectId
demoProjectId = UUIDId UUID.nil


-- | The shared identity behind every anonymous demo visitor, seeded as a demo admin by
-- migration 0001; 'Models.Projects.ProjectMembers.memberPermissionsSql' caps it at view.
demoGuestEmail :: Text
demoGuestEmail = "hello@monoscope.tech"


-- | Keyed on the account, not the shared session id: any other session the guest mints is the guest too.
isDemoGuest :: User -> Bool
isDemoGuest = (== demoGuestEmail) . CI.original . (.email)


data Project = Project
  { id :: ProjectId
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  , deletedAt :: Maybe UTCTime
  , active :: Bool
  , title :: Text
  , description :: Text
  , -- NOTE: We used to have hosts under project, but now hosts should be gotten from the endpoints.
    -- NOTE: If there's heavy need and usage, we caould create a view. Otherwise, the project cache is best, if it meets our needs.
    paymentPlan :: Text
  , questions :: Maybe AE.Value
  , dailyNotif :: Bool
  , weeklyNotif :: Bool
  , timeZone :: Text
  , subId :: Maybe Text
  , firstSubItemId :: Maybe Text
  , orderId :: Maybe Text
  , usageLastReported :: UTCTime
  , billingDay :: Maybe UTCTime
  , onboardingStepsCompleted :: V.Vector Text
  , s3Bucket :: Maybe ProjectS3Bucket
  , endpointAlerts :: Bool
  , errorAlerts :: Bool
  , customerId :: Maybe Text
  , -- Positional decode follows the trailing project settings: billing provider
    -- (migration 0106), alert identity privacy (migration 0185), Pub/Sub key binding (migration 0323).
    billingProvider :: BillingProvider
  , includeUserIdentityInAlerts :: Bool
  , requireBoundPubsub :: Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData)
  deriving
    (Entity)
    via (GenericEntity '[Schema "projects", TableName "projects", PrimaryKey "id", FieldModifiers '[CamelToSnake]] Project)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake Project


-- | Project-list projection: every 'Project' column PLUS a column computed by the join
-- in 'selectProjectsForUser' (@users_display_images@). It is NOT a
-- duplicate of 'Project' to merge away — that column is only available via that aggregate
-- query, so folding them into 'Project' would force every plain project lookup to carry the
-- joins. Kept as a dedicated projection for the project-list page.
data ProjectListItem = ProjectListItem
  { id :: ProjectId
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  , deletedAt :: Maybe UTCTime
  , active :: Bool
  , title :: Text
  , description :: Text
  , paymentPlan :: Text
  , questions :: Maybe AE.Value
  , dailyNotif :: Bool
  , weeklyNotif :: Bool
  , timeZone :: Text
  , subId :: Maybe Text
  , firstSubItemId :: Maybe Text
  , orderId :: Maybe Text
  , usageLastReported :: UTCTime
  , billingDay :: Maybe UTCTime
  , onboardingStepsCompleted :: V.Vector Text
  , s3Bucket :: Maybe ProjectS3Bucket
  , endpointAlerts :: Bool
  , errorAlerts :: Bool
  , customerId :: Maybe Text
  , -- Positional: matches 'projectCols', including trailing billing and alert privacy
    -- settings, before the joined columns below.
    billingProvider :: BillingProvider
  , includeUserIdentityInAlerts :: Bool
  , requireBoundPubsub :: Bool
  , usersDisplayImages :: V.Vector Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default, FromRow, HI.DecodeRow, NFData)


data ProjectS3Bucket = ProjectS3Bucket
  { accessKey :: Text
  , secretKey :: Text
  , region :: Text
  , bucket :: Text
  , endpointUrl :: Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON, FromForm, NFData)
  deriving (FromField, HI.DecodeValue, HI.EncodeValue, ToField) via Aeson ProjectS3Bucket


-- | Ingest-time project state: the stored 'ProjectCacheRow' plus the free-tier cap derived
-- from its plan and ENABLE_FREETIER ('freeTierDailyLimit'). Nothing = uncapped.
data ProjectCache = ProjectCache {row :: ProjectCacheRow, dailyLimit :: Maybe Int}
  deriving stock (Generic, Show)
  deriving anyclass (Default, NFData)


data ProjectCacheRow = ProjectCacheRow
  { -- We need this hosts to mirror all the hosts in the endpoints table, and could use this for validation purposes to skip inserting endpoints just because of hosts
    -- if endpoint exists but host is not in this list, then we have a query specifically for inserting hosts.
    hosts :: V.Vector Text
  , -- maybe we don't need this? See the next point.
    endpointHashes :: V.Vector Text
  , -- Events + metrics recorded in apis.daily_usage since 00:00 UTC
    dailyUsage :: Int
  , paymentPlan :: Text
  , -- Canonical URL path templates for matching at ingestion: "method|host|template_path"
    canonicalPaths :: V.Vector Text
  , -- Literal prefixes this project's ids are known to start with, promoted
    -- from confirmed LLM verdicts once proven not to collide with any segment
    -- the project routes on. Lets ingest recognise the format on a path the
    -- learner has never seen, with no population to wait for.
    idRulePrefixes :: V.Vector Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default, FromRow, HI.DecodeRow, NFData)


defaultProjectCache :: ProjectCache
defaultProjectCache = def{row = def{paymentPlan = "Free"}}


data CreateProject = CreateProject
  { id :: ProjectId
  , title :: Text
  , description :: Text
  , paymentPlan :: Text
  , timeZone :: Text
  , subId :: Maybe Text
  , firstSubItemId :: Maybe Text
  , orderId :: Maybe Text
  , dailyNotif :: Bool
  , weeklyNotif :: Bool
  , endpointAlerts :: Bool
  , errorAlerts :: Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromRow, ToRow)
  deriving
    (Entity)
    via (GenericEntity '[Schema "projects", TableName "projects", PrimaryKey "id", FieldModifiers '[CamelToSnake]] CreateProject)


-- | @freeTierEnabled@ is 'EnvConfig.enableFreetier'; it decides 'dailyLimit' with the plan.
projectCacheById :: (DB es, Time :> es) => Bool -> ProjectId -> Eff es ProjectCache
projectCacheById freeTierEnabled pid = do
  now <- currentTime
  (\r -> ProjectCache r (freeTierDailyLimit freeTierEnabled r.paymentPlan))
    . fromMaybe defaultProjectCache.row
    <$> EHasql.interpOne
      [HI.sql|
    select  coalesce(ARRAY_AGG(DISTINCT hosts ORDER BY hosts ASC),'{}') hosts,
            coalesce(ARRAY_AGG(DISTINCT endpoint_hashes ORDER BY endpoint_hashes ASC),'{}') endpoint_hashes,
            (^{dailyUsageOfDaySql pid now}) daily_usage,
            (SELECT COALESCE((SELECT payment_plan FROM projects.projects WHERE id = #{pid}),'Free')) payment_plan,
            (SELECT COALESCE(ARRAY_AGG(DISTINCT method || '|' || host || '|' || canonical_path), '{}')
             FROM apis.endpoints WHERE project_id = #{pid} AND canonical_path IS NOT NULL
            ) canonical_paths,
            (SELECT COALESCE(ARRAY_AGG(prefix), '{}')
             FROM apis.learned_id_rules WHERE project_id = #{pid} AND disabled_at IS NULL
            ) id_rule_prefixes
    from
      (select e.host hosts, e.hash endpoint_hashes
         from apis.endpoints e
         where e.project_id = #{pid}
       ) enp; |]


-- | The free-tier meter: hourly ReportUsage windows (events + metrics) ending on @t@'s UTC day
-- or later. A window straddling midnight counts toward the new day; the cap need not be exact.
dailyUsageOfDaySql :: ProjectId -> UTCTime -> HI.Sql
dailyUsageOfDaySql pid now =
  [HI.sql| SELECT COALESCE(SUM(total_requests), 0)::bigint FROM apis.daily_usage
            WHERE project_id = #{pid} AND window_end > date_trunc('day', #{now}::timestamptz, 'UTC') |]


-- | One pool of a capped project ('IngestBudget.Tally' plus its key), for the UTC hour containing @now@.
data SamplingTally = SamplingTally {projectId :: ProjectId, isError :: Bool, keptToday, seenYesterdayAhead, seenLastHour, seenThisHour :: Int}
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


-- | Run @decide@ on capped projects' tallies and add the counts it returns to the hour containing
-- @now@, under each project's lock: concurrent batches of one project are judged one after another,
-- each seeing what the last kept, so none can spend the same room ('IngestBudget.room').
sampleUnderLock :: DB es => UTCTime -> V.Vector ProjectId -> (HM.HashMap (ProjectId, Bool) IngestBudget.Tally -> (a, [((ProjectId, Bool), SampleCounts)])) -> Eff es a
sampleUnderLock now pids decide = EHasql.transaction TxS.ReadCommitted TxS.Write do
  void $ EHasql.queryTx @[Text] [HI.sql| SELECT pg_advisory_xact_lock(k)::text FROM (SELECT hashtextextended('ingest_sampling:' || p::text, 0) k FROM unnest(#{pids}) p ORDER BY 1) l |]
  (result, counts) <-
    decide
      . HM.fromList
      . map (\(t :: SamplingTally) -> ((t.projectId, t.isError), IngestBudget.Tally t.keptToday t.seenYesterdayAhead t.seenLastHour t.seenThisHour))
      <$> EHasql.queryTx
        [HI.sql| WITH b AS (SELECT date_trunc('hour', #{now}::timestamptz, 'UTC') AS h, date_trunc('day', #{now}::timestamptz, 'UTC') AS d)
               SELECT s.project_id, s.is_error,
                 COALESCE(SUM(s.kept) FILTER (WHERE s.hour >= b.d), 0)::bigint,
                 COALESCE(SUM(s.seen) FILTER (WHERE s.hour >= b.h - interval '1 day' AND s.hour < b.d), 0)::bigint,
                 COALESCE(SUM(s.seen) FILTER (WHERE s.hour = b.h - interval '1 hour'), 0)::bigint,
                 COALESCE(SUM(s.seen) FILTER (WHERE s.hour = b.h), 0)::bigint
               FROM projects.ingest_sampling s, b
               WHERE s.project_id = ANY(#{pids}) AND s.hour >= b.d - interval '1 day'
               GROUP BY s.project_id, s.is_error |]
  let (cpids, errs, seen, kept) = unzip4 [(pid, err, getSum c.seen, getSum c.kept) | ((pid, err), c) <- counts]
  unless (null counts)
    $ EHasql.executeTx
      [HI.sql| INSERT INTO projects.ingest_sampling AS s (project_id, hour, is_error, seen, kept)
             SELECT p, date_trunc('hour', #{now}::timestamptz, 'UTC'), e, a, k
             FROM unnest(#{V.fromList cpids}::uuid[], #{V.fromList errs}::bool[], #{V.fromList seen}::bigint[], #{V.fromList kept}::bigint[]) u(p, e, a, k)
             -- A batch can still name a project deleted since it was cached; the FK would abort
             -- every other project's counter in that statement, so skip the orphan row instead.
             JOIN projects.projects pr ON pr.id = u.p
             ON CONFLICT (project_id, hour, is_error) DO UPDATE SET seen = s.seen + EXCLUDED.seen, kept = s.kept + EXCLUDED.kept |]
  pure result


-- | One batch's sampling outcome for one pool of a project.
data SampleCounts = SampleCounts {seen, kept :: Sum Int}
  deriving stock (Generic)
  deriving (Monoid, Semigroup) via Generically SampleCounts


-- | (seen, kept) today for one project: what its sampling looks like to the people reading it.
samplingToday :: DB es => ProjectId -> UTCTime -> Eff es (Int, Int)
samplingToday pid now =
  fromMaybe (0, 0)
    <$> EHasql.interpOne
      [HI.sql| SELECT COALESCE(SUM(seen), 0)::bigint, COALESCE(SUM(kept), 0)::bigint FROM projects.ingest_sampling
               WHERE project_id = #{pid} AND hour >= date_trunc('day', #{now}::timestamptz, 'UTC') |]


freeTierDailyMaxEvents :: Int
freeTierDailyMaxEvents = 10000


-- | What a project may schedule on the workers every tenant shares, checked when a monitor or
-- check is saved; rows saved before a limit existed keep running. @checksPerKind@ counts uptime
-- checks, cron monitors and Prometheus targets each on their own.
data PlanLimits = PlanLimits {queryMonitors :: Int, minCheckIntervalMins :: Int, checksPerKind :: Int}
  deriving stock (Eq, Show)


planLimits :: Text -> PlanLimits
planLimits plan = case parsePlan plan of
  (Paid; OpenSource) -> PlanLimits{queryMonitors = 1000, minCheckIntervalMins = 1, checksPerKind = 500}
  Free -> PlanLimits{queryMonitors = 20, minCheckIntervalMins = 60, checksPerKind = 20}
  Onboarding -> PlanLimits{queryMonitors = 20, minCheckIntervalMins = 5, checksPerKind = 20}


-- | The longest lookback a monitor's query may scan each evaluation.
maxMonitorWindowMins :: Int
maxMonitorWindowMins = 30 * 1440


-- | What an ingest endpoint answers a project past its free-tier hard cap.
freeTierExceededMessage :: Text
freeTierExceededMessage = "Monoscope free tier daily limit (" <> show freeTierDailyMaxEvents <> " events) exceeded; data is dropped until 00:00 UTC. Upgrade to keep ingesting."


-- | A capped project's daily session-replay allowance, in payload bytes. Replays are stored for
-- 30 days and never count toward 'freeTierDailyMaxEvents'.
freeTierDailyReplayBytes :: Int64
freeTierDailyReplayBytes = 100 * 1024 * 1024


freeTierReplayExceededMessage :: Text
freeTierReplayExceededMessage = "Monoscope free tier daily session replay limit (" <> show (freeTierDailyReplayBytes `div` (1024 * 1024)) <> " MiB) exceeded; replays are dropped until 00:00 UTC. Upgrade to keep recording."


-- | Count @bytes@ of replay against @pid@'s UTC day of @now@, unless that day already reached
-- 'freeTierDailyReplayBytes'; False (nothing counted) when it had.
admitFreeTierReplay :: DB es => UTCTime -> ProjectId -> Int64 -> Eff es Bool
admitFreeTierReplay now pid bytes =
  isJust
    <$> EHasql.interpOne @(HI.OneColumn Bool)
      [HI.sql| INSERT INTO projects.replay_free_usage AS r (project_id, day, bytes) VALUES (#{pid}, (#{now}::timestamptz AT TIME ZONE 'UTC')::date, #{bytes})
               ON CONFLICT (project_id) DO UPDATE SET bytes = CASE WHEN r.day = EXCLUDED.day THEN r.bytes + EXCLUDED.bytes ELSE EXCLUDED.bytes END, day = EXCLUDED.day
               WHERE r.day <> EXCLUDED.day OR r.bytes < #{freeTierDailyReplayBytes}
               RETURNING true |]


-- | Daily cap for a plan when free-tier limits are on (ENABLE_FREETIER); unpaid plans
-- (Free, ONBOARDING) are capped, paid plans and self-hosted installs are not.
--
-- >>> [freeTierDailyLimit on plan | on <- [True, False], plan <- ["Free", "ONBOARDING", "GraduatedPricing"]]
-- [Just 10000,Just 10000,Nothing,Nothing,Nothing,Nothing]
freeTierDailyLimit :: Bool -> Text -> Maybe Int
freeTierDailyLimit enabled plan = freeTierDailyMaxEvents <$ guard (enabled && not (isPaidPlan (parsePlan plan)))


-- | A free-tier usage email: sampling started today, or the hard ceiling was reached (which
-- supersedes the sampling notice the same day).
data FreeTierNotice = NoticeSampling | NoticeExceeded
  deriving stock (Eq, Show)


-- | Claim today's @notice@. True for exactly one caller per project, day and notice, so
-- concurrent pods never double-send.
claimFreeTierNotice :: (DB es, Time :> es) => ProjectId -> FreeTierNotice -> Eff es Bool
claimFreeTierNotice pid notice = do
  today <- utctDay <$> currentTime
  -- Spelled out (not 'fromEnum') so reordering the constructors can't change what stored rows mean.
  let level :: Int = case notice of
        NoticeSampling -> 1
        NoticeExceeded -> 2
  (== 1)
    <$> EHasql.interpExecute
      [HI.sql| INSERT INTO projects.free_tier_notices AS n (project_id, day, level) VALUES (#{pid}, #{today}, #{level})
               ON CONFLICT (project_id) DO UPDATE SET day = EXCLUDED.day, level = EXCLUDED.level
                WHERE n.day <> EXCLUDED.day OR n.level < EXCLUDED.level |]


insertProject :: DB es => CreateProject -> Eff es ()
insertProject p = EHasql.interpExecute_ [HI.sql| INSERT INTO projects.projects (id, title, description, payment_plan, time_zone, sub_id, first_sub_item_id, order_id, daily_notif, weekly_notif, endpoint_alerts, error_alerts) VALUES (#{p.id}, #{p.title}, #{p.description}, #{p.paymentPlan}, #{p.timeZone}, #{p.subId}, #{p.firstSubItemId}, #{p.orderId}, #{p.dailyNotif}, #{p.weeklyNotif}, #{p.endpointAlerts}, #{p.errorAlerts}) |]


projectCols :: HI.Sql
projectCols = columnsAs @Project "p"


-- | The project row whatever its state — including deactivated and soft-deleted.
--
-- Correct only where the caller must see a project that is going away: the
-- deletion and cancellation jobs, and anything reporting on a project's own
-- teardown. Everywhere else, acting on a row this returns means alerting,
-- billing or serving data for a project that is not supposed to exist —
-- 'activeProjectById' is what those want.
projectById :: DB es => ProjectId -> Eff es (Maybe Project)
projectById pid = EHasql.interpOne [HI.sql| SELECT ^{projectCols} FROM projects.projects p where id=#{pid}|]


projectLimits :: DB es => ProjectId -> Eff es PlanLimits
projectLimits pid = planLimits . maybe "" (.paymentPlan) <$> projectById pid


-- | User identity in alerts is intentionally opt-out. The fallback keeps old
-- rows readable while a rolling migration adds the project column.
includeAlertUserIdentity :: DB es => ProjectId -> Eff es Bool
includeAlertUserIdentity pid =
  fromMaybe True <$> EHasql.interpOne [HI.sql| SELECT include_user_identity_in_alerts FROM projects.projects WHERE id = #{pid} |]


setIncludeAlertUserIdentity :: DB es => ProjectId -> Bool -> Eff es ()
setIncludeAlertUserIdentity pid includeIdentity =
  EHasql.interpExecute_ [HI.sql| UPDATE projects.projects SET include_user_identity_in_alerts = #{includeIdentity} WHERE id = #{pid} |]


-- | Projects that predate the key requirement require it 30 days after their window opened. Unkeyed
-- messages no longer reopen it: anyone holding the shared publisher credential can send them. Only an
-- admin changing the setting ('setRequireBoundPubsub') takes a project off this schedule.
requireKeyOfQuietPubsub :: DB es => Eff es Int64
requireKeyOfQuietPubsub =
  EHasql.interpExecute
    [HI.sql| WITH quiet AS (DELETE FROM projects.pubsub_unkeyed WHERE seen_at < now() - interval '30 days' RETURNING project_id)
             UPDATE projects.projects p SET require_bound_pubsub = TRUE FROM quiet WHERE p.id = quiet.project_id AND NOT p.require_bound_pubsub |]


setRequireBoundPubsub :: DB es => ProjectId -> Bool -> Eff es ()
setRequireBoundPubsub pid required =
  EHasql.interpExecute_
    [HI.sql| WITH changed AS (UPDATE projects.projects SET require_bound_pubsub = #{required} WHERE id = #{pid} AND require_bound_pubsub <> #{required} RETURNING id)
             DELETE FROM projects.pubsub_unkeyed WHERE project_id IN (SELECT id FROM changed) |]


-- | Who a subscription item pays for, seen from @pid@: a live project other than @pid@ or the signed
-- subscription_created webhook binding it to one ('HeldElsewhere'), that webhook binding it to
-- @pid@ ('BoundHere'), or nobody yet.
data SubItemHolder = HeldElsewhere | BoundHere | Unclaimed
  deriving stock (Eq, Show)


subItemHolder :: DB es => ProjectId -> Text -> Eff es SubItemHolder
subItemHolder pid itemId =
  maybe Unclaimed (\(HI.OneColumn elsewhere) -> bool BoundHere HeldElsewhere elsewhere)
    <$> EHasql.interpOne
      [HI.sql| SELECT bool_or(elsewhere) FROM (
                 SELECT true AS elsewhere FROM projects.projects WHERE first_sub_item_id = #{itemId} AND id <> #{pid} AND deleted_at IS NULL
                 UNION ALL SELECT project_id <> #{pid}::text FROM apis.subscriptions WHERE first_sub_id::text = #{itemId} AND project_id <> '') h
               HAVING count(*) > 0 |]


-- | The project only if it is live. A deactivated or soft-deleted project reads
-- as absent, which is the right answer for delivery (alerts, reports), for
-- unauthenticated surfaces (share links) and for authenticating a key against
-- the project that owns it.
activeProjectById :: DB es => ProjectId -> Eff es (Maybe Project)
activeProjectById pid = EHasql.interpOne [HI.sql| SELECT ^{projectCols} FROM projects.projects p WHERE id=#{pid} AND active=TRUE AND deleted_at IS NULL |]


projectByOrderId :: DB es => Text -> Eff es (Maybe Project)
projectByOrderId oid = EHasql.interpOne [HI.sql| SELECT ^{projectCols} FROM projects.projects p where order_id=#{oid}|]


projectByCustomerId :: DB es => Text -> Eff es (Maybe Project)
projectByCustomerId cid = EHasql.interpOne [HI.sql| SELECT ^{projectCols} FROM projects.projects p where customer_id=#{cid}|]


-- | A user's billing footprint across every project they administer. Both fields
-- answer a checkout question that must be asked of the person, not the project:
-- which Stripe customer to reuse (one human is one customer, however many projects
-- they run) and whether they have subscribed before (a second project is not a
-- second free trial). Deleted projects count — a deleted project's subscription is
-- precisely the history we must not lose sight of.
data UserBilling = UserBilling
  { stripeCustomerId :: Maybe Text
  , hasSubscribedBefore :: Bool
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Default, FromRow, HI.DecodeRow, NFData)


-- | Scoped to @admin@ membership: an invited viewer on someone else's paid project
-- has not bought anything, and must keep their own trial.
userBilling :: DB es => UserId -> Eff es UserBilling
userBilling uid =
  fromMaybe def
    <$> EHasql.interpOne
      [HI.sql|
        SELECT (ARRAY_AGG(p.customer_id ORDER BY p.created_at DESC)
                 FILTER (WHERE p.customer_id IS NOT NULL AND p.customer_id <> ''))[1] AS stripe_customer_id,
               COALESCE(BOOL_OR(p.sub_id IS NOT NULL AND p.sub_id <> ''), FALSE) AS has_subscribed_before
        FROM projects.projects p
        JOIN projects.project_members pm ON pm.project_id = p.id
        WHERE pm.user_id = #{uid} AND pm.deleted_at IS NULL AND pm.permission = 'admin'
      |]


projectBySubId :: DB es => Text -> Eff es (Maybe Project)
projectBySubId subId = EHasql.interpOne [HI.sql| SELECT ^{projectCols} FROM projects.projects p where sub_id=#{subId}|]


-- | Mirrors a Stripe subscription's current item and trial end, which the dashboard or portal can change after checkout.
updateSubscriptionBySubId :: DB es => Text -> Maybe UTCTime -> Text -> Eff es Int64
updateSubscriptionBySubId newItemId trialEnd subId = EHasql.interpExecute [HI.sql| update projects.projects set first_sub_item_id=#{newItemId}, trial_ends_at=#{trialEnd} where sub_id=#{subId}|]


-- | The live project @number@ linked ('linkPhoneNumber') while that project still lists it, else every
-- live project listing it: listings are unverified, so one claimed by several is ambiguous.
getProjectsByPhoneNumber :: DB es => Text -> Eff es [Project]
getProjectsByPhoneNumber number =
  EHasql.interp
    [HI.sql| WITH claims AS (
               SELECT ^{projectCols} FROM projects.projects p
               JOIN projects.teams t ON t.project_id = p.id
               WHERE t.is_everyone = TRUE AND t.deleted_at IS NULL AND p.active AND p.deleted_at IS NULL
                 AND #{number} = ANY(t.phone_numbers))
             SELECT c.* FROM claims c LEFT JOIN projects.whatsapp_links l ON l.phone_number = #{number}
             WHERE c.id = l.project_id OR NOT EXISTS (SELECT 1 FROM claims WHERE id = l.project_id) |]


-- | Route @number@ to a project listing it. Only the number's owner may call this: the sender of a
-- Twilio-signed message, never a project editor.
linkPhoneNumber :: DB es => Text -> ProjectId -> Eff es Bool
linkPhoneNumber number pid =
  (> 0)
    <$> EHasql.interpExecute
      [HI.sql| INSERT INTO projects.whatsapp_links (phone_number, project_id)
               SELECT #{number}, t.project_id FROM projects.teams t
               WHERE t.project_id = #{pid} AND t.is_everyone AND t.deleted_at IS NULL AND #{number} = ANY(t.phone_numbers)
               ON CONFLICT (phone_number) DO UPDATE SET project_id = EXCLUDED.project_id, linked_at = now() |]


activeProjects :: DB es => Eff es [Project]
activeProjects = EHasql.interp [HI.sql|SELECT ^{projectCols} FROM projects.projects p WHERE p.active = TRUE AND p.deleted_at IS NULL|]


activeNonOnboardingProjectIds :: DB es => Eff es (V.Vector ProjectId)
activeNonOnboardingProjectIds =
  V.fromList <$> EHasql.interp [HI.sql|SELECT DISTINCT p.id FROM projects.projects p WHERE p.active = TRUE AND p.deleted_at IS NULL AND p.payment_plan != 'ONBOARDING'|]


-- | Projects with telemetry in the last day — the set every per-project
-- background job is seeded for.
--
-- Activity is read from the derived tables, not from @otel_logs_and_spans@.
-- Telemetry moved to TimeFusion and the Postgres table is empty by design, so
-- the join this used to do matched nothing and returned no projects at all —
-- which silently stopped every per-project job from being scheduled: endpoint
-- discovery, log-pattern processing, pattern merge, the span-derivation safety
-- net and usage reporting. Nothing failed; they were simply never created.
--
-- @schema_catalog@ is the primary signal because the observation flush touches
-- it for any span at all. Anomalies are a second source for a project whose
-- catalog rows are all settled.
recentlyActiveProjectIds :: DB es => UTCTime -> Eff es [ProjectId]
recentlyActiveProjectIds since =
  EHasql.interp
    [HI.sql|SELECT p.id FROM projects.projects p
           WHERE p.active = TRUE AND p.deleted_at IS NULL AND p.payment_plan != 'ONBOARDING'
             AND (EXISTS (SELECT 1 FROM apis.schema_catalog c
                           WHERE c.project_id = p.id AND c.updated_at > #{since}::timestamptz - interval '24 hours')
               OR EXISTS (SELECT 1 FROM apis.anomalies a
                           WHERE a.project_id = p.id AND a.created_at > #{since}::timestamptz - interval '24 hours'))|]


newProjectsSince :: DB es => UTCTime -> Eff es [Project]
newProjectsSince since = EHasql.interp [HI.sql|SELECT ^{projectCols} FROM projects.projects p WHERE p.created_at >= #{since}::timestamptz AND p.deleted_at IS NULL ORDER BY p.created_at DESC|]


-- | The user who keeps access on the free tier: the earliest current membership of the
-- project @pid@. Removed rows never own it, else removing the first member locks everyone out.
freeTierOwner :: HI.Sql -> HI.Sql
freeTierOwner pid =
  [HI.sql|(SELECT user_id FROM projects.project_members WHERE project_id = |]
    <> pid
    <> [HI.sql| AND active AND deleted_at IS NULL ORDER BY created_at, id LIMIT 1)|]


-- | Membership queries alias the member as @pm@ and project as @p@.
accessibleMembership :: HI.Sql
accessibleMembership =
  [HI.sql| AND pm.active AND pm.deleted_at IS NULL AND (lower(p.payment_plan) <> 'free' OR pm.user_id = |]
    <> freeTierOwner "p.id"
    <> ")"
    <> guestOnlyOnDemo "p.id" "pm.user_id"


-- | The shared demo guest's session id is public, so its membership counts on the demo alone: an
-- invite anywhere else would hand that project to everyone holding the published cookie.
guestOnlyOnDemo :: HI.Sql -> HI.Sql -> HI.Sql
guestOnlyOnDemo pid uid =
  " AND ("
    <> pid
    <> [HI.sql| = #{demoProjectId} OR NOT EXISTS (SELECT 1 FROM users.users guest WHERE guest.id = |]
    <> uid
    <> [HI.sql| AND guest.email = #{demoGuestEmail}))|]


selectProjectsForUser :: DB es => UserId -> Eff es [ProjectListItem]
selectProjectsForUser uid =
  EHasql.interp
    $ [HI.sql|
        SELECT ^{projectCols},
               ARRAY_AGG('/api/avatar/' || us.id::text) OVER (PARTITION BY p.id)
        FROM projects.projects AS p
        JOIN projects.project_members AS pm ON (p.id = pm.project_id)
        JOIN users.users AS us ON (us.id = pm.user_id)
        WHERE pm.user_id = #{uid} AND p.deleted_at IS NULL
      |]
    <> accessibleMembership
    <> [HI.sql| ORDER BY p.updated_at DESC |]


restrictedFreeProjectTitles :: DB es => UserId -> Eff es [Text]
restrictedFreeProjectTitles uid =
  EHasql.interp
    $ [HI.sql| SELECT p.title FROM projects.projects p
      JOIN projects.project_members pm ON pm.project_id = p.id
      WHERE pm.user_id = #{uid} AND pm.deleted_at IS NULL AND p.deleted_at IS NULL
        AND lower(p.payment_plan) = 'free' AND pm.user_id <> |]
    <> freeTierOwner "p.id"
    <> [HI.sql| ORDER BY p.updated_at DESC |]


-- | Oldest member first.
usersByProjectId :: DB es => ProjectId -> Eff es [User]
usersByProjectId pid =
  EHasql.interp
    $ [HI.sql| select u.id, u.created_at, u.updated_at, u.deleted_at, u.active, u.first_name, u.last_name, u.display_image_url, u.email, u.is_sudo, u.phone_number
                from users.users u join projects.project_members pm on (pm.user_id=u.id)
                JOIN projects.projects p ON p.id = pm.project_id
                where pm.project_id=#{pid} and u.active IS True |]
    <> accessibleMembership
    <> [HI.sql| ORDER BY pm.created_at, pm.id |]


-- | On the free tier, alerts reach only the project's own members' addresses and numbers.
projectEmailRecipients, projectPhoneRecipients :: DB es => ProjectId -> [Text] -> Eff es [Text]
projectEmailRecipients = memberRecipients (Just . (.email))
projectPhoneRecipients = memberRecipients (fmap CI.mk . (.phoneNumber))


memberRecipients :: DB es => (User -> Maybe (CI.CI Text)) -> ProjectId -> [Text] -> Eff es [Text]
memberRecipients key pid recipients =
  projectById pid >>= \case
    Just project | isFreeTier project.paymentPlan -> do
      users <- usersByProjectId pid
      pure $ filter ((`elem` mapMaybe key users) . CI.mk) recipients
    Just _ -> pure recipients
    Nothing -> pure []


usersByIds :: DB es => V.Vector UserId -> Eff es [User]
usersByIds uids
  | V.null uids = pure []
  | otherwise = EHasql.interp (selectFrom @User <> [HI.sql| WHERE id = ANY(#{uids}::uuid[]) |])


updateProject :: DB es => CreateProject -> Eff es Int64
updateProject cp =
  EHasql.interpExecute
    [HI.sql|
       UPDATE projects.projects SET title=#{cp.title}, description=#{cp.description},
        payment_plan=#{cp.paymentPlan}, sub_id=#{cp.subId}, first_sub_item_id=#{cp.firstSubItemId}, order_id=#{cp.orderId},
        time_zone=#{cp.timeZone}, endpoint_alerts=#{cp.endpointAlerts}, error_alerts=#{cp.errorAlerts} where id=#{cp.id};
        |]


-- | Partial project update. Unspecified fields keep their current value (via COALESCE).
-- Returns the number of rows affected (0 ⇒ project not found).
data ProjectPatch = ProjectPatch
  { title :: Maybe Text
  , description :: Maybe Text
  , timeZone :: Maybe Text
  , dailyNotif :: Maybe Bool
  , weeklyNotif :: Maybe Bool
  , endpointAlerts :: Maybe Bool
  , errorAlerts :: Maybe Bool
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake ProjectPatch
  deriving (ToSchema) via SnakeSchema ProjectPatch


patchProjectSettings :: DB es => ProjectId -> ProjectPatch -> UTCTime -> Eff es Int64
patchProjectSettings pid p now =
  EHasql.interpExecute
    [HI.sql|
      UPDATE projects.projects SET
        title = COALESCE(#{p.title}, title),
        description = COALESCE(#{p.description}, description),
        time_zone = COALESCE(#{p.timeZone}, time_zone),
        daily_notif = COALESCE(#{p.dailyNotif}, daily_notif),
        weekly_notif = COALESCE(#{p.weeklyNotif}, weekly_notif),
        endpoint_alerts = COALESCE(#{p.endpointAlerts}, endpoint_alerts),
        error_alerts = COALESCE(#{p.errorAlerts}, error_alerts),
        updated_at = #{now}
      WHERE id = #{pid}
    |]


-- | The billing identifiers a plan-change writes. Each is a distinct type only so
-- that the four adjacent strings cannot be transposed at a call site; every one
-- encodes as its bare 'Text', so the values reaching the columns are unchanged.
--
-- 'PlanName' stays open-valued 'Text' rather than 'Plan': paid tiers carry
-- provider-supplied names ("Startup", "Bring your own storage") and the stored
-- spelling is a contract with Stripe/LemonSqueezy. 'parsePlan' folds it for
-- gating; the column keeps the name verbatim.
newtype PlanName = PlanName {unPlanName :: Text}
  deriving newtype (AE.FromJSON, AE.ToJSON, Eq, HI.EncodeValue, Show)


data DowngradeReason = SubscriptionCancelled | SubscriptionExpired | SubscriptionPaused | PaymentRefunded | SubscriptionUnpaid
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | Persisted job payloads keep the plan label as a bare string.
--
-- >>> import Data.Aeson qualified as AE
-- >>> AE.eitherDecode @PlanChange "{\"tag\":\"PlanUpgraded\",\"contents\":\"Startup\"}" == Right (PlanUpgraded (PlanName "Startup"))
-- True
-- >>> AE.eitherDecode @PlanChange "{\"tag\":\"PlanDowngraded\",\"contents\":\"SubscriptionUnpaid\"}" == Right (PlanDowngraded SubscriptionUnpaid)
-- True
-- >>> AE.toJSON (PlanUpgraded (PlanName "Startup")) == AE.object [("tag", AE.String "PlanUpgraded"), ("contents", AE.String "Startup")]
-- True
data PlanChange = PlanUpgraded PlanName | PlanDowngraded DowngradeReason
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | A plan write and the notice describing that write have one constructor owner.
-- Callers can select a transition, but cannot pair it with a different notice.
data PlanTransition = PlanTransition PlanChange (Tx.Transaction [Project])


runPlanTransition :: PlanTransition -> Tx.Transaction [(Project, PlanChange)]
runPlanTransition (PlanTransition change transition) = map (,change) <$> transition


freePlanName :: PlanName
freePlanName = PlanName "Free"


newtype SubId = SubId {unSubId :: Text}
  deriving newtype (Eq, HI.EncodeValue, Show)


newtype SubItemId = SubItemId {unSubItemId :: Text}
  deriving newtype (Eq, HI.EncodeValue, Show)


newtype OrderId = OrderId {unOrderId :: Text}
  deriving newtype (Eq, HI.EncodeValue, Show)


newtype CustomerId = CustomerId {unCustomerId :: Text}
  deriving newtype (Eq, HI.EncodeValue, Show)


-- | billing_provider inferred from the sub_id shape (same source as the webhooks/backfill):
-- this shared onboarding path carries a real LemonSqueezy sub_id (numeric) for paid plans and "" for Free/Open Source.
--
-- Does /not/ touch @onboarding_steps_completed@: it used to take the caller's already-read
-- vector and write the whole array back, which lost any step recorded in between. Callers
-- that also complete a step call 'completeOnboardingStep' alongside this.
--
-- @active@ rides along on every statement that attaches a subscription (here,
-- 'updateProjectBilling', 'upgradeToPaid', 'updateStripeProjectBilling'): we do not bill a
-- switched-off project, which is the invariant @projects_subscribed_not_deactivated@
-- (migration 0181) enforces. Without it, subscribing one of the projects a manual cleanup
-- switched off would take the payment and then fail the write.
updateProjectPricing :: DB es => ProjectId -> PlanName -> SubId -> SubItemId -> OrderId -> Eff es Int64
updateProjectPricing pid paymentPlan subId firstSubItemId orderId =
  EHasql.interpExecute [HI.sql| UPDATE projects.projects SET payment_plan=#{paymentPlan}, sub_id=#{subId}, first_sub_item_id=#{firstSubItemId}, order_id=#{orderId}, billing_provider=#{billingProviderFromSubId (Just subId.unSubId)}, active=TRUE where id=#{pid};|]


-- | Constructor names are the @?step=@ URL values and the stored @onboarding_steps_completed@ entries.
data OnboardingStep = QuickStart | AutoInstrument | MonitorUrl | Instrument | Alerts | Info | Survey | NotifChannel | Integration | Pricing | Complete
  deriving stock (Eq, Read, Show)
  deriving (FromHttpApiData, ToHttpApiData) via WrappedEnumShow OnboardingStep


-- | Mark an onboarding step complete, idempotently and atomically.
-- The single statement prevents concurrent requests from losing another completed step.
completeOnboardingStep :: DB es => ProjectId -> Text -> Eff es Int64
completeOnboardingStep pid step = EHasql.interpExecute $ completeOnboardingStepSql pid step


completeOnboardingStepSql :: ProjectId -> Text -> HI.Sql
completeOnboardingStepSql pid step =
  [HI.sql| UPDATE projects.projects
             SET onboarding_steps_completed = array_append(onboarding_steps_completed, #{step})
             WHERE id = #{pid} AND NOT (#{step} = ANY(onboarding_steps_completed)) |]


updateProjectBilling :: DB es => ProjectId -> PlanName -> SubId -> SubItemId -> OrderId -> Eff es Int64
updateProjectBilling pid paymentPlan subId firstSubItemId orderId =
  EHasql.interpExecute [HI.sql| UPDATE projects.projects SET payment_plan=#{paymentPlan}, sub_id=#{subId}, first_sub_item_id=#{firstSubItemId}, order_id=#{orderId}, billing_provider=#{LemonSqueezyProvider}, active=TRUE WHERE id=#{pid} AND (first_sub_item_id IS NULL OR first_sub_item_id = '');|]


-- | Its keys stop resolving, so they are announced for every process to drop from its key cache.
deleteProject :: (DB es, Time :> es) => ProjectId -> Eff es ()
deleteProject pid = do
  now <- currentTime
  void
    $ EHasql.interpScalar @Int64
    $ announceKeys
      [HI.sql| p AS (UPDATE projects.projects SET deleted_at=#{now}, active=False WHERE id=#{pid} RETURNING id),
               k AS (SELECT key_prefix FROM projects.project_api_keys WHERE project_id IN (SELECT id FROM p)) |]


updateProjectS3Bucket :: DB es => ProjectId -> Maybe ProjectS3Bucket -> Eff es Int64
updateProjectS3Bucket pid bucket = EHasql.interpExecute [HI.sql| UPDATE projects.projects SET s3_bucket=#{bucket} WHERE id=#{pid}|]


---------------------------------
type QueryLibItemId = UUIDId "querylib"


data QueryLibType = QLTHistory | QLTSaved
  deriving (Eq, Generic, NFData, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON, FromField, HI.DecodeValue, HI.EncodeValue, ToField) via WrappedEnumSC ('Just "projects.query_library_kind") "QLT" QueryLibType


data QueryLibItem = QueryLibItem
  { id :: QueryLibItemId
  , projectId :: ProjectId
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  , userId :: UserId
  , queryType :: QueryLibType
  , queryText :: Text
  , queryAst :: AE.Value
  , title :: Maybe Text
  , byMe :: Bool
  }
  deriving (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON, FromRow, HI.DecodeRow, NFData, ToRow)


queryLibHistoryForUser :: DB es => ProjectId -> UserId -> Eff es [QueryLibItem]
queryLibHistoryForUser pid uid =
  EHasql.interp
    [HI.sql|
      (
        SELECT id, project_id, created_at, updated_at, user_id, query_type, query_text, query_ast, title,  user_id=#{uid}::uuid as byMe
        FROM projects.query_library
        WHERE user_id = #{uid}::uuid AND project_id = #{pid}::uuid AND query_type = 'history'
        ORDER BY created_at DESC
        LIMIT 50
      )
      UNION ALL
      (
        SELECT id, project_id, created_at, updated_at, user_id, query_type, query_text, query_ast, title, user_id=#{uid}::uuid as byMe
        FROM projects.query_library
        WHERE user_id = #{uid}::uuid AND project_id = #{pid}::uuid AND query_type = 'saved'
        ORDER BY created_at DESC
        LIMIT 50
      )
      UNION ALL
      (
        SELECT id, project_id, created_at, updated_at, user_id, query_type, query_text, query_ast,title, user_id=#{uid}::uuid as byMe
        FROM projects.query_library
        WHERE project_id = #{pid}::uuid AND user_id != #{uid}::uuid AND query_type = 'saved'
        ORDER BY created_at DESC
        LIMIT 50
      );
    |]


queryLibInsert :: DB es => QueryLibType -> ProjectId -> UserId -> Text -> [Section] -> Maybe Text -> Eff es ()
queryLibInsert qKind pid uid qt qast title =
  EHasql.interpExecute_
    [HI.sql|
      WITH removed_old AS (
        DELETE FROM projects.query_library
        WHERE id IN (
          SELECT id
          FROM projects.query_library
          WHERE project_id = #{pid} AND user_id = #{uid} AND query_type = #{qKind}::projects.query_library_kind
          ORDER BY created_at ASC
          OFFSET 49
        )
      )
      INSERT INTO projects.query_library (project_id, user_id, query_type, query_text, query_ast, title)
      SELECT #{pid}, #{uid}, #{qKind}::projects.query_library_kind, #{qt}, #{HI.AsJsonb qast}, #{title}
      WHERE NOT EXISTS (
        SELECT 1
        FROM projects.query_library
        WHERE project_id = #{pid} AND user_id = #{uid} AND query_type = #{qKind}::projects.query_library_kind
        AND query_text = #{qt}
        ORDER BY created_at DESC
        LIMIT 1
      )
      ON CONFLICT DO NOTHING;
    |]


queryLibTitleEdit :: DB es => ProjectId -> UserId -> Text -> Text -> Eff es ()
queryLibTitleEdit pid uid qId title = EHasql.interpExecute_ [HI.sql|UPDATE projects.query_library SET title=#{title} where project_id=#{pid} AND user_id=#{uid} AND id=#{qId}::uuid|]


queryLibItemDelete :: DB es => ProjectId -> UserId -> Text -> Eff es ()
queryLibItemDelete pid uid qId = EHasql.interpExecute_ [HI.sql|DELETE from projects.query_library where project_id=#{pid} AND user_id=#{uid} AND id=#{qId}::uuid|]


---------------------------------
-- LemonSqueezy subscription management
type LemonSubId = UUIDId "lemon_sub"


pattern LemonSubId :: UUID.UUID -> LemonSubId
pattern LemonSubId u = UUIDId u


{-# COMPLETE LemonSubId #-}


data LemonSub = LemonSub
  { id :: LemonSubId
  , createdAt :: ZonedTime
  , updatedAt :: ZonedTime
  , projectId :: Text
  , subscriptionId :: Int
  , orderId :: Int
  , firstSubId :: Int
  , productName :: Text
  , userEmail :: Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromRow, NFData, ToRow)
  deriving (Entity) via (GenericEntity '[Schema "apis", TableName "subscriptions", PrimaryKey "id", FieldModifiers '[CamelToSnake]] LemonSub)


addSubscription :: DB es => LemonSub -> Eff es ()
addSubscription s =
  EHasql.interpExecute_
    [HI.sql|
      INSERT INTO apis.subscriptions (id, created_at, updated_at, project_id, subscription_id, order_id, first_sub_id, product_name, user_email)
      VALUES (#{s.id}, #{s.createdAt}, #{s.updatedAt}, #{s.projectId}, #{s.subscriptionId}, #{s.orderId}, #{s.firstSubId}, #{s.productName}, #{s.userEmail})
      ON CONFLICT (subscription_id) DO UPDATE SET
        updated_at = now(),
        order_id = EXCLUDED.order_id,
        first_sub_id = EXCLUDED.first_sub_id,
        product_name = EXCLUDED.product_name,
        user_email = EXCLUDED.user_email,
        project_id = COALESCE(NULLIF(EXCLUDED.project_id, ''), apis.subscriptions.project_id)
    |]


-- | (totalRequests, totalBytes) since `start`, using window_start (when events
-- occurred) rather than created_at. Pre-migration rows without window_start
-- are excluded from billing calculations.
getTotalUsage :: DB es => ProjectId -> UTCTime -> Eff es (Int64, Int64)
getTotalUsage pid start =
  fromMaybe (0, 0)
    <$> EHasql.interpOne
      [HI.sql|
    SELECT COALESCE(SUM(total_requests), 0)::bigint,
           COALESCE(SUM(total_event_bytes + total_metric_bytes), 0)::bigint
    FROM apis.daily_usage
    WHERE project_id = #{pid} AND window_start >= #{start}
  |]


data DailyUsage = DailyUsage
  { day :: Day
  , requests :: Int64
  , metrics :: Int64
  , eventBytes :: Int64
  , metricBytes :: Int64
  , aiInputTokens :: Int64
  , aiOutputTokens :: Int64
  , aiCostMicrousd :: Int64
  }
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | Per-day usage breakdown since `start`, grouped by the day the events
-- occurred (window_start), newest first.
getDailyUsageBreakdown :: DB es => ProjectId -> UTCTime -> Eff es [DailyUsage]
getDailyUsageBreakdown pid start =
  EHasql.interp
    [HI.sql|
      SELECT (window_start AT TIME ZONE 'UTC')::date AS day,
             SUM(total_requests)::bigint,
             SUM(total_metrics)::bigint,
             SUM(total_event_bytes)::bigint,
             SUM(total_metric_bytes)::bigint,
             SUM(total_ai_input_tokens)::bigint,
             SUM(total_ai_output_tokens)::bigint,
             SUM(total_ai_cost_microusd)::bigint
      FROM apis.daily_usage
      WHERE project_id = #{pid} AND window_start >= #{start}
      GROUP BY day
      ORDER BY day DESC
    |]


data AIUsageTotals = AIUsageTotals
  { inputTokens :: Int
  , outputTokens :: Int
  , costMicrousd :: Int
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | Tokens priced at micro-USD per million (input rate, output rate), each side rounded up and saturating.
--
-- >>> pricedTokens 2_500_000 0 1 7
-- AIUsageTotals {inputTokens = 1, outputTokens = 7, costMicrousd = 3}
pricedTokens :: Int -> Int -> Int -> Int -> AIUsageTotals
pricedTokens inRate outRate inputTokens outputTokens = AIUsageTotals{inputTokens, outputTokens, costMicrousd = cost inputTokens inRate + cost outputTokens outRate}
  where
    cost tokens rate = fromInteger $ min (toInteger $ maxBound @Int) $ (toInteger tokens * toInteger rate + 999_999) `div` 1_000_000


estimatedTokens :: AE.ToJSON a => a -> Int
estimatedTokens = ceiling . (/ 4) . (fromIntegral :: Int64 -> Double) . BSL.length . AE.encode


data AIUsageSource = UsageInteractive | UsageRoutine | UsageSlackInvestigation | UsageConversationTitle | UsageMcp | UsageSignal | UsageSignalTrial | UsageBackground
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON, FromField, HI.DecodeValue, HI.EncodeValue, ToField) via WrappedEnumSC 'Nothing "Usage" AIUsageSource


recordAIUsage :: (DB es, Time :> es) => ProjectId -> Text -> AIUsageSource -> AIUsageTotals -> Eff es Int64
recordAIUsage pid model source usage = do
  at <- currentTime
  EHasql.interpScalar
    [HI.sql|
      INSERT INTO projects.ai_usage (project_id, model, source, input_tokens, output_tokens, cost_microusd, created_at)
      VALUES (#{pid}, #{model}, #{source}, #{usage.inputTokens}, #{usage.outputTokens}, #{usage.costMicrousd}, #{at})
      RETURNING id
    |]


-- | Why an operator-key LLM call was not made: the day's tokens are spent, or the source's 'hourlyCallCap' is.
data AIRefusal = DailyAllowanceSpent | HourlyCallsSpent
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | An operator-key LLM call for @pid@, unless its allowance refuses it. The @estimate@d
-- input tokens are recorded, unpriced, before the call, so a call cancelled or failed once sent still
-- counts against the cap without being billed; a reply's priced @usage@ then replaces them.
meteredAI :: (DB es, Time :> es) => ProjectId -> Text -> AIUsageSource -> Int -> (a -> AIUsageTotals) -> Eff es (Either e a) -> Eff es (Either AIRefusal (Either e a))
meteredAI pid model source estimate usage call =
  withinAIBudget 0 pid >>= bool (pure $ Left DailyAllowanceSpent) (maybe (Right <$> record) (fmap (maybeToRight HourlyCallsSpent) . recordWithin) $ hourlyCallCap source) >>= traverse \reserved -> do
    result <- call
    for_ (usage <$> result) \u ->
      EHasql.interpExecute_ [HI.sql|UPDATE projects.ai_usage SET input_tokens = #{u.inputTokens}, output_tokens = #{u.outputTokens}, cost_microusd = #{u.costMicrousd} WHERE id = #{reserved}|]
    pure result
  where
    record = recordAIUsage pid model source $ AIUsageTotals estimate 0 0
    -- Counted and recorded under one lock, so calls made at once cannot share the last place.
    recordWithin cap = do
      at <- currentTime
      EHasql.transaction TxS.ReadCommitted TxS.Write do
        void $ EHasql.queryTx @[Text] [HI.sql| SELECT pg_advisory_xact_lock(hashtextextended(concat_ws('/', 'ai_calls', #{source}::text, #{pid}::text), 0))::text |]
        fmap HI.getOneColumn
          <$> EHasql.queryTx
            [HI.sql|
          INSERT INTO projects.ai_usage (project_id, model, source, input_tokens, output_tokens, cost_microusd, created_at)
          SELECT #{pid}, #{model}, #{source}, #{estimate}, 0, 0, #{at}
          WHERE (SELECT count(*) FROM projects.ai_usage WHERE project_id = #{pid} AND source = #{source} AND created_at > #{addUTCTime (-3600) at}) < #{cap}
          RETURNING id |]


-- | Calls a project may make in an hour, for a source someone can repeat at will: a paid plan has no other limit.
hourlyCallCap :: AIUsageSource -> Maybe Int64
hourlyCallCap = \case
  UsageSignalTrial -> Just 100
  UsageInteractive; UsageRoutine; UsageSlackInvestigation; UsageConversationTitle; UsageMcp; UsageSignal; UsageBackground -> Nothing


-- | Operator-key LLM tokens a project may spend in a rolling day. Paid plans are billed for theirs;
-- nothing bills the public demo, an unpaid plan or a Stripe trial (@trialing@), so they are capped.
--
-- >>> let other = UUIDId (UUID.fromWords 0 0 0 1)
-- >>> [aiDailyTokenCap pid plan trialing | (pid, plan, trialing) <- [(demoProjectId, Paid, False), (other, Free, False), (other, Onboarding, False), (other, Paid, True), (other, Paid, False)]]
-- [Just 10000000,Just 10000000,Just 10000000,Just 10000000,Nothing]
aiDailyTokenCap :: ProjectId -> Plan -> Bool -> Maybe Int
aiDailyTokenCap pid plan trialing = unbilledDailyTokens <$ guard (pid == demoProjectId || trialing || not (isPaidPlan plan))


-- | Operator-key LLM tokens a rolling day allows a project nothing bills and, on every plan, its unasked reviews of forks.
unbilledDailyTokens :: Int
unbilledDailyTokens = 10_000_000


-- | Whether @pid@ may make another operator-key LLM call. An unpaid project shares its cap with every
-- other unpaid project its admins administer or did, deleted or demoted or not, so creating more does not multiply it.
-- @elsewhere@ is spend to count that is not billable AI usage.
withinAIBudget :: (DB es, Time :> es) => Int -> ProjectId -> Eff es Bool
withinAIBudget elsewhere pid = do
  now <- currentTime
  let since = addUTCTime (-nominalDay) now
  projects <-
    EHasql.interp
      [HI.sql| SELECT p.id, p.payment_plan, COALESCE(p.trial_ends_at > #{now}, FALSE), (SELECT COALESCE(SUM(u.input_tokens + u.output_tokens), 0) FROM projects.ai_usage u WHERE u.project_id = p.id AND u.created_at > #{since})::bigint
        FROM projects.projects p
        WHERE p.id = #{pid} OR (#{pid} <> #{demoProjectId} AND p.id <> #{demoProjectId} AND p.id IN (
          SELECT sibling.project_id FROM projects.project_members own JOIN projects.project_members sibling USING (user_id)
          WHERE own.project_id = #{pid} AND own.administered AND sibling.administered)) |]
  let used = elsewhere + sum [spent | (p, plan, trialing, spent) <- projects, p == pid || isJust (aiDailyTokenCap p (parsePlan plan) trialing)]
  pure $ any (\(p, plan, trialing, _) -> p == pid && all (used <) (aiDailyTokenCap pid (parsePlan plan) trialing)) projects


getAIUsageTotals :: DB es => ProjectId -> UTCTime -> UTCTime -> Eff es AIUsageTotals
getAIUsageTotals pid start end =
  fromMaybe (AIUsageTotals 0 0 0)
    <$> EHasql.interpOne
      [HI.sql|
        SELECT COALESCE(SUM(input_tokens), 0)::bigint,
               COALESCE(SUM(output_tokens), 0)::bigint,
               COALESCE(SUM(cost_microusd), 0)::bigint
        FROM projects.ai_usage
        WHERE project_id = #{pid} AND created_at > #{start} AND created_at <= #{end}
      |]


-- | Quantity of events in one submission chunk. Invariant: 0 < n <= 900_000
-- (Lemon Squeezy rejects quantities > 1,000,000; 900k leaves headroom). The
-- smart constructor is the only public way in; splitUsageIntoChunks is the
-- only producer in the codebase.
newtype ChunkQuantity = ChunkQuantity {chunkQuantityInt :: Int}
  deriving stock (Eq, Generic)
  deriving newtype (FromField, HI.DecodeValue, HI.EncodeValue, NFData, Show, ToField)
  deriving anyclass (HI.DecodeRow)


-- | >>> mkChunkQuantity 0
-- Nothing
-- >>> mkChunkQuantity (-1)
-- Nothing
-- >>> mkChunkQuantity 1
-- Just 1
-- >>> mkChunkQuantity 900000
-- Just 900000
-- >>> mkChunkQuantity 900001
-- Nothing
mkChunkQuantity :: Int -> Maybe ChunkQuantity
mkChunkQuantity = fmap ChunkQuantity . guarded (\n -> n > 0 && n <= chunkCap)


-- | Largest quantity a single billing-provider usage record may carry (Lemon Squeezy limit).
chunkCap :: Int
chunkCap = 900_000


type UsageSubmissionId = UUIDId "usage_submission"


-- | Per-chunk record of a usage submission to a billing provider. One window
-- may produce several rows. Bookkeeping (apis.daily_usage + usage_last_reported)
-- is committed atomically with 'Pending' rows BEFORE any provider HTTP call;
-- the outcome is then updated per submission. Non-'Submitted' rows are retried
-- on the next daily ReportUsage tick for the same project.
data UsageSubmission = UsageSubmission
  { id :: UsageSubmissionId
  , projectId :: ProjectId
  , windowStart :: UTCTime
  , windowEnd :: UTCTime
  , quantity :: ChunkQuantity
  , meter :: MeterKind
  , status :: Text
  , submittedAt :: Maybe UTCTime
  , lastError :: Maybe Text
  , createdAt :: UTCTime
  }
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow, NFData)


-- | One provider submission: which meter it bills against and how much. The
-- 900k cap is a Lemon Squeezy POST limit, not a pricing one, so it applies
-- identically to all three meters — the per-unit rate lives provider-side.
data UsageChunk = UsageChunk
  { meter :: MeterKind
  , quantity :: ChunkQuantity
  }
  deriving stock (Eq, Generic, Show)


-- | >>> splitUsageIntoChunks Events 0
-- []
-- >>> splitUsageIntoChunks Events 500
-- [UsageChunk {meter = Events, quantity = 500}]
-- >>> map (.quantity) (splitUsageIntoChunks SessionReplays 900001)
-- [900000,1]
-- >>> map (.quantity) (splitUsageIntoChunks MetricDatapoints 2700000)
-- [900000,900000,900000]
-- >>> map (.meter) (splitUsageIntoChunks MetricDatapoints 2700001)
-- [MetricDatapoints,MetricDatapoints,MetricDatapoints,MetricDatapoints]
splitUsageIntoChunks :: MeterKind -> Int -> [UsageChunk]
splitUsageIntoChunks meter total = UsageChunk meter <$> mapMaybe mkChunkQuantity (replicate fulls chunkCap <> [rem_])
  where
    (fulls, rem_) = max 0 total `divMod` chunkCap


-- | A bounded batch of retriable chunks per tick, never-tried ones first: the drain is one provider
-- call per row, so an unbounded oldest-first backlog of failures outran the 600s job timeout and
-- never reached the newer rows.
pendingUsageSubmissions :: DB es => ProjectId -> Eff es [UsageSubmission]
pendingUsageSubmissions pid =
  EHasql.interp
    [HI.sql|
      SELECT id, project_id, window_start, window_end, quantity::int8, meter_kind, status, submitted_at, last_error, created_at
      FROM projects.usage_report_submissions
      WHERE project_id = #{pid} AND status IN ('pending', 'failed')
      ORDER BY status = 'failed', created_at ASC
      LIMIT 50
    |]


-- | Each meter's newest rejected chunk's window end: about when the provider last refused it.
lastRejections :: DB es => ProjectId -> Eff es [(MeterKind, UTCTime)]
lastRejections pid =
  EHasql.interp
    [HI.sql| SELECT meter_kind, max(window_end) FROM projects.usage_report_submissions
             WHERE project_id = #{pid} AND status = 'rejected' GROUP BY meter_kind |]


-- | Per-window usage totals: row counts split between events (logs+spans) and
-- metrics, plus the encoded-protobuf payload-byte sum for each. `total_requests`
-- (= events + metrics) drives existing pricing/chunking; the per-bucket fields
-- are visibility-only.
data UsageTotals = UsageTotals
  { events :: Int
  , eventBytes :: Int64
  , metrics :: Int
  , metricBytes :: Int64
  , replays :: Int
  , aiInputTokens :: Int
  , aiOutputTokens :: Int
  , aiCostMicrousd :: Int
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Default)


-- | The billable count for one dimension. Single mapping from meter to number,
-- so a dimension cannot silently read the wrong column at one of several sites.
--
-- >>> map (`meterQuantity` def{events = 3, metrics = 7, replays = 2, aiCostMicrousd = 11}) [minBound .. maxBound]
-- [3,7,2,11]
meterQuantity :: MeterKind -> UsageTotals -> Int
meterQuantity = \case
  Events -> (.events)
  MetricDatapoints -> (.metrics)
  SessionReplays -> (.replays)
  AiUsage -> (.aiCostMicrousd)


recordUsageWindow
  :: (DB es, UUIDEff :> es)
  => ProjectId -> UTCTime -> UTCTime -> UsageTotals -> [UsageChunk] -> Eff es ()
recordUsageWindow pid wStart wEnd totals chunks = do
  chunkRows <- forM chunks \c -> (,c) <$> genUUID
  let exec :: HI.Sql -> Tx.Transaction ()
      exec s = void $ Tx.statement () (HI.interp True s :: Statement () HI.RowsAffected)
      -- total_requests historically = events + metrics (drives getTotalUsage and
      -- the Settings billing estimate). Preserve that invariant; new columns are
      -- additive. Replays are deliberately NOT folded in — they are priced 1000x
      -- differently, so adding them would corrupt that estimate.
      totalUsage = totals.events + totals.metrics
      -- Guard on ANY metered dimension, not just total_requests: a replay-only
      -- window (no spans, no metrics, some replays) would otherwise skip both the
      -- daily_usage row and its chunks, and go silently unbilled.
      anyUsage = any (\k -> meterQuantity k totals > 0) [minBound .. maxBound]
  EHasql.transaction TxS.ReadCommitted TxS.Write do
    -- usage_last_reported always advances (even on zero-usage days); otherwise
    -- the next tick re-scans an ever-growing window, which is the failure mode
    -- that produced the original 15-month poison loop.
    exec [HI.sql| UPDATE projects.projects SET usage_last_reported = #{wEnd} WHERE id = #{pid} |]
    when anyUsage do
      exec
        [HI.sql| INSERT INTO apis.daily_usage (project_id, total_requests, total_metrics, total_replays, total_event_bytes, total_metric_bytes, total_ai_input_tokens, total_ai_output_tokens, total_ai_cost_microusd, window_start, window_end)
                       VALUES (#{pid}, #{totalUsage}, #{totals.metrics}, #{totals.replays}, #{totals.eventBytes}, #{totals.metricBytes}, #{totals.aiInputTokens}, #{totals.aiOutputTokens}, #{totals.aiCostMicrousd}, #{wStart}, #{wEnd}) |]
      for_ chunkRows \(cid, UsageChunk meter (ChunkQuantity qty)) ->
        exec
          [HI.sql| INSERT INTO projects.usage_report_submissions (id, project_id, window_start, window_end, quantity, meter_kind)
                      VALUES (#{cid}, #{pid}, #{wStart}, #{wEnd}, #{qty}, #{meter}) |]


markUsageSubmissionSucceeded :: DB es => UsageSubmissionId -> Eff es Int64
markUsageSubmissionSucceeded sid =
  EHasql.interpExecute
    [HI.sql|
      UPDATE projects.usage_report_submissions
      SET status = 'submitted', submitted_at = now(), last_error = NULL
      WHERE id = #{sid}
    |]


-- | The status a failed chunk takes: 'Failed' is re-sent on a later tick; 'Rejected' (a provider
-- 4xx that fails the same way every time) is kept for audit and manual reconcile only.
data SubmissionFailure = Failed | Rejected
  deriving stock (Eq, Generic, Show)
  deriving (HI.EncodeValue) via WrappedEnumSC 'Nothing "" SubmissionFailure


markUsageSubmissionFailed :: DB es => SubmissionFailure -> NonEmpty UsageSubmissionId -> Text -> Eff es Int64
markUsageSubmissionFailed failure sids err =
  EHasql.interpExecute
    [HI.sql|
      UPDATE projects.usage_report_submissions
      SET status = #{failure}, last_error = #{err}
      WHERE id = ANY(#{toList sids}::uuid[])
    |]


-- Keep sub_id/order_id/first_sub_item_id intact on downgrade so resume/payment_success can re-upgrade without a new checkout.
downgradeToFree :: Int -> DowngradeReason -> PlanTransition
-- @projects.projects.order_id@ is TEXT but callers (LemonSqueezy webhooks) pass a
-- numeric id; cast the bind parameter so PG doesn't reject @text = bigint@.
downgradeToFree orderId reason = PlanTransition (PlanDowngraded reason) $ EHasql.queryTx [HI.sql|UPDATE projects.projects p SET payment_plan = #{freePlanName} WHERE order_id = #{orderId}::text AND lower(payment_plan) <> lower(#{freePlanName}) RETURNING ^{projectCols}|]


-- Match on sub_id when available (stable across plan/order changes), else fall back to order_id.
-- Using OR with both risks matching a stale preserved row on a different project after downgrade.
upgradeToPaid :: Int -> Int -> Int -> PlanName -> PlanTransition
upgradeToPaid orderId subId subItemId plan =
  PlanTransition (PlanUpgraded plan)
    $ EHasql.queryTx
      [HI.sql|
      WITH previous AS MATERIALIZED (
        SELECT id, payment_plan FROM projects.projects
        WHERE sub_id = #{subId}::text OR (sub_id IS NULL AND order_id = #{orderId}::text)
        FOR NO KEY UPDATE
      ), updated AS (
        UPDATE projects.projects p
        SET payment_plan = #{plan}, sub_id = #{subId}::text, first_sub_item_id = #{subItemId}::text, billing_provider = #{LemonSqueezyProvider}, active = TRUE
        FROM previous old WHERE p.id = old.id RETURNING ^{projectCols}
      ) SELECT updated.* FROM updated JOIN previous old USING (id)
        WHERE old.payment_plan IS DISTINCT FROM #{plan} |]


-- | The free-tier predicate. `payment_plan` is an open-valued text column (paid tiers
-- carry arbitrary names like "Startup"/"Bring your own storage"), so we can't model it as
-- a closed enum — but the free-tier check must live in exactly ONE place. Comparing the
-- literal inline let two call sites drift ("Free" vs "FREE"), silently disabling the
-- free-tier gate. Case-insensitive so historical "FREE" rows still match.
--
-- >>> map isFreeTier ["Free", "FREE", "free", "Startup", "ONBOARDING"]
-- [True,True,True,False,False]
isFreeTier :: Text -> Bool
isFreeTier = (== T.toLower freePlanName.unPlanName) . T.toLower


-- | >>> map isOnboarding ["ONBOARDING", "onboarding", "Free"]
-- [True,True,False]
isOnboarding :: Text -> Bool
isOnboarding = (== "onboarding") . T.toLower


-- | Bring-your-own-storage: a paid tier, so 'parsePlan' folds it to 'Paid' and cannot
-- answer this. The name is a provider contract (see 'PlanName'), so the check stays on
-- the open 'Text' — but it belongs beside its siblings rather than being spelled out at
-- each call site, which is how the two existing checks ended up case-sensitive while
-- 'isFreeTier' next to them was not.
--
-- >>> map isByosPlan ["Bring your own storage", "BRING YOUR OWN STORAGE", "Startup", "Free"]
-- [True,True,False,False]
isByosPlan :: Text -> Bool
isByosPlan = (== "bring your own storage") . T.toLower


-- | Projects whose logs and traces are kept for 30 days (metrics for 13 months) in our bucket, once that has applied
-- to them for 30 days without a break. Migration 0377's trigger decides who is limited and since when.
thirtyDayRetentionProjects :: (DB es, Time :> es) => Eff es [ProjectId]
thirtyDayRetentionProjects = do
  now <- currentTime
  EHasql.interp
    [HI.sql|SELECT p.id FROM projects.projects p
           WHERE p.retention_limited_since < #{addUTCTime (-(30 * nominalDay)) now}
             AND EXISTS (SELECT 1 FROM apis.daily_usage u WHERE u.project_id = p.id)|]


-- | Payment provider for a project. Stored authoritatively in the
-- @billing_provider@ column (written by the webhook that knows which provider
-- fired) rather than guessed at every read from the shape of @sub_id@.
-- 'NoBillingProvider' is first so the generic 'Default' picks it.
data BillingProvider = NoBillingProvider | StripeProvider | LemonSqueezyProvider
  deriving stock (Eq, Generic, Read, Show)
  deriving anyclass (Default, NFData)
  deriving (AE.FromJSON, AE.ToJSON, FromField, HI.DecodeValue, HI.EncodeValue, ToField) via WrappedEnumSC 'Nothing "" BillingProvider


-- | Provider inferred from the shape of @sub_id@. Only used to backfill the
-- stored column (migration 0106) and as the read fallback in 'projectProvider'
-- for legacy rows whose @billing_provider@ was never written.
--
-- >>> billingProviderFromSubId (Just "sub_abc123")
-- StripeProvider
-- >>> billingProviderFromSubId (Just "12345")
-- LemonSqueezyProvider
-- >>> billingProviderFromSubId Nothing
-- NoBillingProvider
-- >>> billingProviderFromSubId (Just "")
-- NoBillingProvider
billingProviderFromSubId :: Maybe Text -> BillingProvider
billingProviderFromSubId = \case
  Just sid
    | "sub_" `T.isPrefixOf` sid -> StripeProvider
    | not (T.null sid) && T.all isDigit sid -> LemonSqueezyProvider
  _ -> NoBillingProvider


-- | Authoritative provider: the stored column, falling back to shape inference
-- only when unset (legacy rows / paths that never wrote it).
projectProvider :: Project -> BillingProvider
projectProvider p = case p.billingProvider of
  NoBillingProvider -> billingProviderFromSubId p.subId
  StripeProvider -> StripeProvider
  LemonSqueezyProvider -> LemonSqueezyProvider


-- | A separately-metered billing dimension. Constructors are the single source
-- of truth for the meter's spelling everywhere (JSON, the @meter_kind@ column,
-- the @CHECK@ constraint) — @WrappedEnumSC@ derives them all from the constructor
-- name, so they cannot drift apart.
--
-- Rates are provider-side; we only ever submit raw counts:
-- 'Events' $1/1M, 'MetricDatapoints' $1/10M, 'SessionReplays' $1/1k.
data MeterKind = Events | MetricDatapoints | SessionReplays | AiUsage
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Read, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON, FromField, HI.DecodeValue, HI.EncodeValue, ToField, Var) via WrappedEnumSC 'Nothing "" MeterKind


-- | Stripe addresses a meter by @event_name@ against the customer, so a meter
-- name is derivable and needs no config entry. Both of these names are the ones
-- already live in the Stripe account, not ones we chose:
--
--   * @events_usage@ carries the existing overage price and is on every subscription.
--   * @metrics_usage@ predates this work and already has a \"Metrics\" product priced
--     at 0.00001 cents/unit — exactly the \$1 per 10M we want — attached to no
--     subscription yet. Reused rather than duplicated under a tidier name; a second
--     meter would have meant a second product and a second price saying the same thing.
--
-- >>> map stripeMeterEventName [minBound .. maxBound]
-- ["events_usage","metrics_usage","session_replays_usage","ai_usage_microusd"]
stripeMeterEventName :: MeterKind -> Text
stripeMeterEventName = \case
  Events -> "events_usage"
  MetricDatapoints -> "metrics_usage"
  SessionReplays -> "session_replays_usage"
  AiUsage -> "ai_usage_microusd"


-- | Restate a dimension's raw count in units of the **events** meter.
--
-- Lemon Squeezy bills a subscription item at one rate and cannot carry a second
-- item, so a dimension priced differently from events has to be expressed in
-- events units to be billed at all. The factor is just the ratio of the two
-- rates, and it makes the customer pay the intended price:
--
--   * events          \$1/1M    — already the meter's own unit, so unchanged
--   * metric datapoints \$1/10M — ten per unit, so 10M datapoints bill as 1M units = \$1
--   * session replays  \$1/1k    — a thousandth per unit, so 1k replays bill as 1M units = \$1
--
-- Stripe needs none of this: it prices each meter separately, so it submits raw
-- counts and this function is never reached.
--
-- >>> map (\k -> lemonSqueezyEventsEquivalent k 10_000_000) [minBound .. maxBound]
-- [10000000,1000000,10000000000,10000000]
--
-- Division floors, so a partial ten of datapoints is dropped rather than rounded
-- up — at \$1 per 10M that is worth a ten-millionth of a dollar, and erring
-- towards the customer is the right direction for a rounding nobody will audit.
--
-- >>> map (lemonSqueezyEventsEquivalent MetricDatapoints) [0, 9, 10, 19]
-- [0,0,1,1]
lemonSqueezyEventsEquivalent :: MeterKind -> Int -> Int
lemonSqueezyEventsEquivalent = \case
  Events -> Relude.id
  MetricDatapoints -> (`div` 10)
  SessionReplays -> (* 1000)
  AiUsage -> Relude.id


-- | Where one meter's usage is submitted. The two providers address a meter
-- completely differently: Stripe by customer + meter event name, Lemon Squeezy
-- by subscription item. Carrying the resolved address in the type means the
-- submit path cannot be reached without one.
data MeterTarget
  = StripeMeter {customerId :: Text, eventName :: Text}
  | -- | A subscription item of this dimension's own, priced for it. Submit the raw
    -- count. No LS subscription has one today — the API cannot add a second item —
    -- but 'setMeterSubItemId' can record one, so the case is reachable.
    LemonSqueezyMeter {subItemId :: Text}
  | -- | The shared events item, which is all an LS subscription can offer. The count
    -- must be restated in that meter's units first ('lemonSqueezyEventsEquivalent'),
    -- or the customer is billed at the events rate for something priced differently.
    LemonSqueezyEventsItem {subItemId :: Text}
  deriving stock (Eq, Generic, Show)


-- | Why a meter is not submitting. Every reason is logged, so "why is this not
-- being billed" is answerable from logs alone rather than by reading this file.
data DormantReason
  = -- | Stripe project with neither @customer_id@ nor @order_id@ — a misconfig.
    NoStripeCustomer
  | -- | Lemon Squeezy project with neither a per-meter item nor the shared
    -- events item (@first_sub_item_id@) recorded.
    NoSubscriptionItem
  | -- | Paid plan whose provider could not be determined.
    ProviderUnusable
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)


-- | Everything 'resolveMeterTarget' needs about a project, lifted out of
-- 'Project' so the decision stays a pure, totally-testable function.
data ProjectMeterConfig = ProjectMeterConfig
  { provider :: BillingProvider
  , stripeCustomerId :: Maybe Text
  , eventsSubItemId :: Maybe Text
  -- ^ The @Events@ subscription item, from @projects.first_sub_item_id@.
  , subItemIds :: Map MeterKind Text
  -- ^ Per-meter subscription items from @projects.billing_meter_items@.
  }
  deriving stock (Generic, Show)


projectMeterConfig :: Project -> Map MeterKind Text -> ProjectMeterConfig
projectMeterConfig p subItemIds =
  ProjectMeterConfig
    { provider = projectProvider p
    , stripeCustomerId = mfilter (not . T.null) (p.customerId <|> p.orderId)
    , eventsSubItemId = mfilter (not . T.null) p.firstSubItemId
    , subItemIds
    }


-- | The single decision point for "may this meter submit, and to where".
--
-- There is no enable list. Every dimension submits wherever it is addressable,
-- and addressability is the only gate — which puts the off-switch provider-side,
-- where it belongs: a Stripe meter with no price attached bills nothing however
-- many events it receives.
--
-- >>> let ls n = ProjectMeterConfig LemonSqueezyProvider Nothing (Just "si_1") n
--
-- Every Lemon Squeezy dimension falls back to the shared events item, which is the
-- only one a subscription has; a dimension with an item of its own takes it instead.
--
-- >>> resolveMeterTarget (ls mempty) Events
-- Right (LemonSqueezyEventsItem {subItemId = "si_1"})
-- >>> resolveMeterTarget (ls mempty) SessionReplays
-- Right (LemonSqueezyEventsItem {subItemId = "si_1"})
-- >>> resolveMeterTarget (ls (fromList [(SessionReplays, "si_9")])) SessionReplays
-- Right (LemonSqueezyMeter {subItemId = "si_9"})
-- >>> resolveMeterTarget (ProjectMeterConfig StripeProvider (Just "cus_1") Nothing mempty) MetricDatapoints
-- Right (StripeMeter {customerId = "cus_1", eventName = "metrics_usage"})
-- >>> resolveMeterTarget (ProjectMeterConfig StripeProvider Nothing Nothing mempty) Events
-- Left NoStripeCustomer
-- >>> resolveMeterTarget (ProjectMeterConfig NoBillingProvider Nothing Nothing mempty) Events
-- Left ProviderUnusable
-- >>> resolveMeterTarget (ProjectMeterConfig LemonSqueezyProvider Nothing Nothing mempty) SessionReplays
-- Left NoSubscriptionItem
resolveMeterTarget :: ProjectMeterConfig -> MeterKind -> Either DormantReason MeterTarget
resolveMeterTarget cfg kind = case cfg.provider of
  NoBillingProvider -> Left ProviderUnusable
  -- Stripe meter events key off customer + event_name; the subscription item
  -- id is not part of the call, so no per-meter item is needed.
  StripeProvider -> maybeToRight NoStripeCustomer ((`StripeMeter` stripeMeterEventName kind) <$> cfg.stripeCustomerId)
  -- LS usage records are addressed ONLY by subscription item, and an LS
  -- subscription carries exactly one — the API cannot add a second. So every
  -- dimension rides the events item, converted into that meter's units first by
  -- 'lemonSqueezyEventsEquivalent'. The price the customer pays is the intended
  -- one; only the unit it is expressed in differs.
  LemonSqueezyProvider -> maybeToRight NoSubscriptionItem (LemonSqueezyMeter <$> Map.lookup kind cfg.subItemIds <|> LemonSqueezyEventsItem <$> cfg.eventsSubItemId)


-- | Per-meter Lemon Squeezy subscription items. Empty for every project until
-- the metered variants exist provider-side and are recorded here.
meterSubItemIds :: DB es => ProjectId -> Eff es (Map MeterKind Text)
meterSubItemIds pid =
  Map.fromList
    <$> EHasql.interp
      [HI.sql| SELECT meter_kind, sub_item_id FROM projects.billing_meter_items WHERE project_id = #{pid} |]


setMeterSubItemId :: DB es => ProjectId -> MeterKind -> Text -> Eff es Int64
setMeterSubItemId pid kind sid =
  EHasql.interpExecute
    [HI.sql|
      INSERT INTO projects.billing_meter_items (project_id, meter_kind, sub_item_id)
      VALUES (#{pid}, #{kind}, #{sid})
      ON CONFLICT (project_id, meter_kind) DO UPDATE SET sub_item_id = EXCLUDED.sub_item_id, updated_at = now()
    |]


-- | Typed view over the open-valued @payment_plan@ column. Storage stays 'Text'
-- (paid tiers carry arbitrary names, still on @payment_plan@); this is the single
-- parse point folding the onboarding/free/paid distinction so gating code matches
-- exhaustively instead of scattering case-insensitive string compares.
--
-- Phased rollout: the usage-reporting gate uses this today; the remaining
-- 'isFreeTier'/'isOnboarding' call sites (ingestion hot path, several Pages) can
-- migrate onto 'Plan' incrementally. See docs/design-notes/billing-plan-types.md.
--
-- The self-hosted Open Source edition has paid limits but no billing provider: it is never billed.
--
-- >>> map parsePlan ["ONBOARDING", "onboarding", "Free", "FREE", "Startup", "Open Source"]
-- [Onboarding,Onboarding,Free,Free,Paid,OpenSource]
data Plan = Onboarding | Free | OpenSource | Paid
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)


parsePlan :: Text -> Plan
parsePlan t
  | isOnboarding t = Onboarding
  | isFreeTier t = Free
  | T.toLower t == "open source" = OpenSource
  | otherwise = Paid


-- | Paid limits and features, whether or not anyone is billed for them.
--
-- >>> map (isPaidPlan . parsePlan) ["Startup", "Free", "ONBOARDING", "Open Source"]
-- [True,False,False,True]
isPaidPlan :: Plan -> Bool
isPaidPlan = \case
  (Paid; OpenSource) -> True
  (Free; Onboarding) -> False


downgradeToFreeBySubId :: Text -> DowngradeReason -> PlanTransition
downgradeToFreeBySubId sid reason =
  PlanTransition (PlanDowngraded reason)
    $ EHasql.queryTx [HI.sql|UPDATE projects.projects p SET payment_plan = #{freePlanName} WHERE sub_id = #{sid} AND lower(payment_plan) <> lower(#{freePlanName}) RETURNING ^{projectCols}|]


-- Re-enable a previously-downgraded subscription (paused → active, past_due → active).
-- IDs were preserved by downgradeToFree* so we match by sub_id.
setPlanBySubId :: PlanName -> SubItemId -> SubId -> PlanTransition
setPlanBySubId plan firstSubItemId sid =
  PlanTransition (PlanUpgraded plan)
    $ EHasql.queryTx [HI.sql|UPDATE projects.projects p SET payment_plan = #{plan}, first_sub_item_id = #{firstSubItemId} WHERE sub_id = #{sid} AND lower(payment_plan) = lower(#{freePlanName}) RETURNING ^{projectCols}|]


updateStripeProjectBilling :: DB es => ProjectId -> PlanName -> SubId -> SubItemId -> CustomerId -> Maybe UTCTime -> Eff es Int64
updateStripeProjectBilling pid plan subId firstSubItemId customerId trialEnd =
  -- Clear order_id so a late LemonSqueezy cancel webhook (from a prior LS→Stripe
  -- switch) can't rematch this project by order_id and downgrade to Free.
  EHasql.interpExecute [HI.sql|UPDATE projects.projects SET payment_plan = #{plan}, sub_id = #{subId}, first_sub_item_id = #{firstSubItemId}, customer_id = #{customerId}, order_id = NULL, billing_provider = #{StripeProvider}, active = TRUE, trial_ends_at = #{trialEnd} WHERE id = #{pid}|]


-- Sessions

newtype PersistentSessionId = PersistentSessionId {getPersistentSessionId :: UUID.UUID}
  deriving newtype (NFData)
  deriving (Display) via ShowInstance UUID.UUID
  deriving
    (Default, Eq, FromField, FromHttpApiData, HI.DecodeValue, HI.EncodeValue, Show, ToField, ToHttpApiData)
    via UUID.UUID


newtype SessionData = SessionData {getSessionData :: Map Text Text}
  deriving stock (Eq, Generic, Show)
  deriving newtype (NFData)
  deriving anyclass (Default)
  deriving
    (FromField, HI.DecodeValue, HI.EncodeValue, ToField)
    via Aeson (Map Text Text)


newtype PSUser = PSUser {getUser :: User}
  deriving stock (Generic, Show)
  deriving newtype (NFData)
  deriving anyclass (Default)
  deriving
    (FromField, HI.DecodeValue, HI.EncodeValue, ToField)
    via Aeson User


newtype PSProjects = PSProjects {getProjects :: V.Vector Project}
  deriving stock (Generic, Show)
  deriving newtype (NFData)
  deriving anyclass (Default)
  deriving
    (FromField, HI.DecodeValue, HI.EncodeValue, ToField)
    via Aeson (V.Vector Project)


data PersistentSession = PersistentSession
  { id :: PersistentSessionId
  , createdAt :: ZonedTime
  , updatedAt :: ZonedTime
  , userId :: UserId
  , sessionData :: SessionData
  , user :: PSUser
  , isSudo :: Bool
  , projects :: PSProjects
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default, FromRow, HI.DecodeRow, NFData, ToRow)
  deriving
    (Entity)
    via (GenericEntity '[Schema "users", TableName "persistent_sessions", PrimaryKey "id"] PersistentSession)


-- | A fresh, empty session for the user: a login, an approved CLI device, or an MCP client's grant.
-- @credential@ is the basic-auth credential it is minted under ('Web.Auth.basicCredential'), if any.
newSession :: (DB es, UUIDEff :> es) => Maybe ByteString -> UserId -> Eff es PersistentSessionId
newSession credential uid = do
  sid <- PersistentSessionId <$> genUUID
  insertSession sid uid (SessionData Map.empty)
  whenJust credential \digest -> EHasql.interpExecute_ [HI.sql| UPDATE users.persistent_sessions SET basic_credential = #{digest} WHERE id = #{sid} |]
  pure sid


insertSession :: DB es => PersistentSessionId -> UserId -> SessionData -> Eff es ()
-- ON CONFLICT because one session id is fixed rather than generated: two concurrent first
-- requests for the demo guest ('Web.Auth.demoGuestSession') would otherwise race, and the
-- loser would 500 a page that is meant to need no account. That fixed row is re-inserted only
-- once it stops resolving, so the conflict restarts its 'sessionMaxAgeDays' clock instead of
-- leaving the demo locked out. For generated ids it cannot fire.
insertSession psId uid sd = EHasql.interpExecute_ [HI.sql| insert into users.persistent_sessions(id, user_id, session_data) VALUES (#{psId}, #{uid}, #{sd}) ON CONFLICT (id) DO UPDATE SET created_at = now(), updated_at = now() |]


-- | Idle lifetime of a persistent session (web cookie and CLI bearer alike): @updated_at@ is
-- its last use, and once it is older than this the session stops resolving.
-- NOTE: tunable policy — changing it is a product decision; a shorter value logs out
-- older sessions (including CLI device-flow bearers) on the next request.
sessionMaxAgeDays :: Int
sessionMaxAgeDays = 30


getPersistentSession :: DB es => PersistentSessionId -> Eff es (Maybe PersistentSession)
getPersistentSession sessionId =
  EHasql.interpOne
    -- Record the use, at most hourly, in the same round trip; only a session that still resolves is touched.
    $ [HI.sql| WITH touched AS (
          UPDATE users.persistent_sessions SET updated_at = now()
          WHERE id = #{sessionId} AND updated_at < now() - interval '1 hour' AND updated_at > now() - make_interval(days => #{sessionMaxAgeDays}::int)
            AND user_id IN (SELECT id FROM users.users WHERE active AND deleted_at IS NULL))
        select ps.id, ps.created_at, ps.updated_at, ps.user_id, ps.session_data, to_jsonb(u) as user, u.is_sudo,
        COALESCE(jsonb_agg(to_jsonb(p.*) ORDER BY p.updated_at DESC) FILTER (WHERE p.id is not NULL AND p.deleted_at IS NULL),'[]') as projects
        from users.persistent_sessions as ps
        left join users.users u on (u.id=ps.user_id)
        left join projects.project_members pm on (ps.user_id=pm.user_id)
        left join projects.projects p on (p.id=pm.project_id) |]
    <> accessibleMembership
    -- Refuse a session idle past its TTL, or whose user is deactivated or deleted.
    <> [HI.sql|
        where ps.id=#{sessionId}
          AND u.active AND u.deleted_at IS NULL
          AND ps.updated_at > now() - make_interval(days => #{sessionMaxAgeDays}::int)
        GROUP BY ps.created_at, ps.updated_at, ps.id, ps.user_id, ps.session_data, u.* ,u.is_sudo; |]


-- | Why a session that 'getPersistentSession' refused no longer resolves, if it still exists.
data SessionLapse = SessionIdle | SessionUserInactive
  deriving stock (Eq, Show)


sessionLapse :: DB es => PersistentSessionId -> Eff es (Maybe SessionLapse)
sessionLapse sessionId =
  fmap (\(HI.OneColumn inactive) -> bool SessionIdle SessionUserInactive inactive)
    <$> EHasql.interpOne
      [HI.sql| SELECT NOT u.active OR u.deleted_at IS NOT NULL FROM users.persistent_sessions ps JOIN users.users u ON u.id = ps.user_id
        WHERE ps.id = #{sessionId} AND (NOT u.active OR u.deleted_at IS NOT NULL OR ps.updated_at <= now() - make_interval(days => #{sessionMaxAgeDays}::int)) |]


getSession :: EffReader.Reader (Headers '[Header "Set-Cookie" SetCookie] Session) :> es => Eff es Session
getSession = EffReader.asks (getResponse @'[Header "Set-Cookie" SetCookie])


craftSessionCookie :: PersistentSessionId -> Bool -> SetCookie
craftSessionCookie (PersistentSessionId content) rememberSession =
  defaultSetCookie
    { setCookieValue = UUID.toASCIIBytes content
    , setCookieName = "monoscope_session"
    , setCookiePath = Just "/"
    , setCookieHttpOnly = True
    , setCookieSameSite = Just sameSiteLax
    , setCookieMaxAge = if rememberSession then Just 604800 else Nothing
    , setCookieSecure = True
    }


-- | The session a request's cookies carry.
sessionIdFromCookies :: [(ByteString, ByteString)] -> Maybe PersistentSessionId
sessionIdFromCookies = fmap PersistentSessionId . (UUID.fromASCIIBytes <=< lookup "monoscope_session")


emptySessionCookie :: SetCookie
emptySessionCookie =
  defaultSetCookie
    { setCookieName = "monoscope_session"
    , setCookieValue = ""
    , setCookieMaxAge = Just 0
    }


addCookie :: SetCookie -> a -> Headers '[Header "Set-Cookie" SetCookie] a
addCookie = addHeader


data Session = Session
  { sessionId :: PersistentSessionId
  , persistentSession :: PersistentSession
  , user :: User
  , requestID :: Text
  , isSidebarClosed :: Bool
  , theme :: Text
  , lang :: Web.I18n.Language
  -- ^ User-selected UI language, read from the @lang@ cookie at auth time
  -- and threaded down to templates so 'Web.I18n.t' calls can render the
  -- right language without extra context plumbing.
  , environment :: Maybe Text
  -- ^ The selected deployment environment (@prod@, @staging@, …), read from the @env@
  -- cookie at auth time so the choice is sticky across pages, reloads and tabs — the way
  -- Datadog's Env selector behaves. 'Nothing' is every environment, and it is the default:
  -- rows predating the promoted column report no environment, so choosing one for the user
  -- would silently hide their history.
  , service :: Maybe Text
  -- ^ Sticky service selection, read from the @service@ cookie. 'Nothing' means every
  -- service, including rows without a promoted service column.
  , readsDemo :: Bool
  -- ^ The request is for the public demo project, whoever makes it.
  }
  deriving stock (Generic, Show)


sessionAndProject
  :: (DB es, EffError.Error ServerError :> es, EffReader.Reader (Headers '[Header "Set-Cookie" SetCookie] Session) :> es)
  => ProjectId
  -> Eff es (Session, Project)
sessionAndProject pid = do
  sess <- getSession
  let redirect = EffError.throwError $ err302{errHeaders = [("Location", "/?missingProjectPermission")]}
      fetch = projectById pid >>= maybe redirect (pure . (sess,))
  case V.find ((== pid) . (.id)) sess.persistentSession.projects.getProjects of
    -- Onboarding projects in the session cache are stale; re-read them.
    Just p | not (isOnboarding p.paymentPlan) -> pure (sess, p)
    Just _ -> fetch
    Nothing
      | pid == demoProjectId || sess.user.isSudo -> fetch
      | otherwise -> redirect


----------------------------------------------------------------------
-- Audit Log
----------------------------------------------------------------------

data AuditEvent
  = AEProjectDeleted
  | AEProjectCreated
  | AEProjectUpdated
  | AEMemberAdded
  | AEMemberRemoved
  | AEMemberPermissionChanged
  | AEApiKeyCreated
  | AEApiKeyRevoked
  | AEApiKeyActivated
  | AEApiKeyRestricted
  | AEMonitorDeleted
  | AES3Configured
  | AES3Removed
  | AEIntegrationConnected
  | AEIntegrationDisconnected
  | AEPlanChanged
  | AEDashboardCreated
  | AEDashboardRenamed
  | AEDashboardDeleted
  | AEMonitorSaved
  | AEMonitorMuted
  | AEMonitorUnmuted
  | AEMonitorDeactivated
  | AEMonitorReactivated
  | AEMonitorResolved
  | AEShareLinkCreated
  | AERoutineSaved
  | AERoutineDeleted
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving anyclass (NFData)
  deriving (AE.ToJSON, Display, FromField, HI.DecodeValue, HI.EncodeValue, ToField) via WrappedEnumSC 'Nothing "AE" AuditEvent


-- | What an audited change was made to, kept by value so the entry still reads after the thing is gone.
data AuditTarget = AuditTarget {kind :: AuditTargetKind, targetId :: Text, title :: Text}


data AuditTargetKind = ATDashboard | ATMonitor | ATShareLink | ATRoutine
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (Display, HI.DecodeValue, HI.EncodeValue) via WrappedEnumSC 'Nothing "AT" AuditTargetKind


logAuditS :: DB es => ProjectId -> AuditEvent -> Session -> Maybe AE.Value -> Eff es ()
logAuditS pid event sess = logAudit pid event sess Nothing


logAudit :: DB es => ProjectId -> AuditEvent -> Session -> Maybe AuditTarget -> Maybe AE.Value -> Eff es ()
logAudit pid event sess = logAuditAs (ByUser sess.user.id) pid event


-- | Who made an audited change: a person (named by their email), or an @/api/v1@ or MCP caller
-- the request cannot tie to a person, named by its credential.
data AuditActor = ByUser UserId | ByApi Text


logAuditAs :: DB es => AuditActor -> ProjectId -> AuditEvent -> Maybe AuditTarget -> Maybe AE.Value -> Eff es ()
logAuditAs actor pid event target metadataM = do
  let (kind, uid, label) = case actor of ByUser u -> (AKUser, Just u, Nothing); ByApi l -> (AKApi, Nothing, Just l)
  EHasql.interpExecute_
    [HI.sql| INSERT INTO projects.audit_log (project_id, event, actor_kind, actor_id, actor_email, metadata, target_kind, target_id, target_title)
             VALUES (#{pid}, #{event}, #{kind}, #{uid}, COALESCE(#{label}, (SELECT email::text FROM users.users WHERE id = #{uid})), #{HI.AsJsonb <$> metadataM}, #{(.kind) <$> target}, #{(.targetId) <$> target}, #{(.title) <$> target}) |]


-- | A bulk write, logged once with the ids it was asked for when it changed anything.
auditedBulk :: (AE.ToJSON a, DB es) => AuditActor -> ProjectId -> AuditEvent -> [a] -> Eff es Int64 -> Eff es Int64
auditedBulk who pid event ids act = act >>= \n -> n <$ when (n > 0) (logAuditAs who pid event Nothing (Just $ AE.object ["ids" AE..= ids]))


-- | Which ledger an activity entry comes from: people's changes, issue lifecycle, or AI agent operations.
data ActivitySource = ASAudit | ASIssue | ASAgent
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (AE.ToJSON, Display, FromHttpApiData, HI.DecodeValue, HI.EncodeValue, ToHttpApiData, ToParamSchema, ToSchema) via WrappedEnumSC 'Nothing "AS" ActivitySource


-- | 'AKApi' is a caller of @/api/v1@ or MCP: an API key, or a session bearer the principal cannot name.
data ActorKind = AKUser | AKAgent | AKSystem | AKApi
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (AE.ToJSON, Display, HI.DecodeValue, HI.EncodeValue, ToSchema) via WrappedEnumSC 'Nothing "AK" ActorKind


-- | One project's activity from every ledger. Newest first; @before@ pages, the filters narrow.
data ActivityEntry = ActivityEntry
  { at :: UTCTime
  , source :: ActivitySource
  , actorKind :: ActorKind
  , actor :: Maybe Text
  , event :: Text
  , targetKind :: Maybe Text
  , targetTitle :: Maybe Text
  , targetId :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)
  deriving (AE.ToJSON) via DAE.Snake ActivityEntry
  deriving (ToSchema) via SnakeSchema ActivityEntry


-- | A blank actor filter is no filter. Agent operations on a conversation outside @visible@
-- keep their row but not the conversation's title or id.
projectActivity :: DB es => ProjectId -> [UUIDId "conversation"] -> Maybe ActivitySource -> Maybe Text -> Maybe UTCTime -> Int -> Eff es [ActivityEntry]
projectActivity pid visible sourceM actorM before limit =
  EHasql.interp
    [HI.sql| SELECT at, source, actor_kind, actor, event, target_kind, CASE WHEN shown THEN target_title END, CASE WHEN shown THEN target_id END
             FROM projects.activity, LATERAL (SELECT source <> 'agent' OR target_id = ANY(#{map (.toText) visible}::text[]) AS shown) v
             WHERE project_id = #{pid}
               AND (#{sourceM}::text IS NULL OR source = #{sourceM})
               AND (NULLIF(btrim(#{actorM}), '') IS NULL OR strpos(lower(actor), lower(btrim(#{actorM}))) > 0)
               AND (#{before}::timestamptz IS NULL OR at < #{before})
             ORDER BY at DESC LIMIT #{limit} |]


-- | What a person opens, for Home's "Jump back in". One row per thing, refreshed on each visit.
data ViewKind = VKDashboard | VKIssue | VKMonitor | VKThread
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (Display, HI.DecodeValue, HI.EncodeValue) via WrappedEnumSC 'Nothing "VK" ViewKind


data RecentView = RecentView {kind :: ViewKind, title :: Text, url :: Text, viewedAt :: UTCTime}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


recordView :: DB es => UserId -> ProjectId -> ViewKind -> Text -> Text -> Text -> Eff es ()
recordView uid pid kind target title url =
  EHasql.interpExecute_
    [HI.sql| INSERT INTO projects.recent_views (user_id, project_id, kind, target, title, url, viewed_at) VALUES (#{uid}, #{pid}, #{kind}, #{target}, #{title}, #{url}, now())
             ON CONFLICT (user_id, project_id, kind, target) DO UPDATE SET title = EXCLUDED.title, url = EXCLUDED.url, viewed_at = now() |]


recentViews :: DB es => UserId -> ProjectId -> Eff es [RecentView]
recentViews uid pid = EHasql.interp [HI.sql| SELECT kind, title, url, viewed_at FROM projects.recent_views WHERE user_id = #{uid} AND project_id = #{pid} ORDER BY viewed_at DESC LIMIT 8 |]
