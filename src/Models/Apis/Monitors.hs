module Models.Apis.Monitors (
  CronMonitor (..),
  CheckinStatus (..),
  cronExpectedBy,
  isValidCronSlug,
  activeThreshold,
  latestTrigger,
  NotificationIntent (..),
  notificationIntent,
  monitorStatus,
  evaluateThreshold,
  SustainedState,
  EvaluationGeneration,
  cronMonitorsByProject,
  cronMonitorById,
  updateCronMonitor,
  insertCronMonitor,
  deleteCronMonitor,
  claimDueCronMonitors,
  recordCronCheckin,
  queryMonitorsAll,
  queryMonitorByTitle,
  queryMonitorById,
  queryMonitorByProjectId,
  queryMonitorUpsert,
  queryMonitorUpsertSql,
  monitorLimitBreach,
  MonitorLimit (..),
  monitorLimitMessage,
  monitorToggleActiveById,
  MonitorBulkAction (..),
  monitorAuditEvent,
  monitorAct,
  monitorsBulkUpdate,
  QueryMonitor (..),
  MonitorAlertConfig (..),
  recipientTeams,
  QueryMonitorId,
  pattern QueryMonitorId,
  unQueryMonitorId,
  MonitorStatus (..),
  MeasurementFailure (..),
  getAlertsByTeam,
  monitorRemoveTeam,
  getActiveQueryMonitors,
  queryMonitorByWidgetId,
  deleteMonitorsByWidgetIds,
  WidgetAlertStatus (..),
  getWidgetAlertStatuses,
  recordEvaluation,
  recordEvaluationTx,
  getEvaluations,
  pruneEvaluations,
) where

import Control.Lens ((%~), (.~))
import Data.Aeson qualified as AE
import Data.CaseInsensitive qualified as CI
import Data.Char (isAsciiLower, isDigit)
import Data.Default (Default (def))
import Data.Effectful.Hasql qualified as Hasql
import Data.Generics.Labels ()
import Data.OpenApi (ToSchema)
import Data.Text qualified as T
import Data.Text.Display (Display, display)
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Database.PostgreSQL.Entity.Types (CamelToSnake, Entity, FieldModifiers, GenericEntity, PrimaryKey, Schema, TableName)
import Database.PostgreSQL.Simple.FromField (FromField)
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Database.PostgreSQL.Simple.ToField (ToField)
import Deriving.Aeson.Stock qualified as DAE
import Effectful (Eff, type (:>))
import Effectful.Time (Time)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Hasql.Transaction qualified as Tx
import Hasql.Transaction.Sessions qualified as TxS
import Language.Haskell.TH.Syntax qualified as THS
import Models.Apis.Issues qualified as Issues
import Models.Ids qualified as Projects
import Models.Projects.Activation qualified as Activation
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects (AuditActor, AuditEvent (..), AuditTarget (..), AuditTargetKind (ATMonitor), PlanLimits (..), logAuditAs, maxMonitorWindowMins, planLimits, projectLimits)
import Pkg.DeriveUtils (SnakeSchema (..), UUIDId (..), WrappedEnumSC (..), fairClaimSql, liveProjectSql, selectFrom)
import Relude
import Servant (FromHttpApiData, ToHttpApiData (..))
import System.Types (DB)


type QueryMonitorId = UUIDId "query_monitor"


pattern QueryMonitorId :: UUID.UUID -> QueryMonitorId
pattern QueryMonitorId{unQueryMonitorId} = UUIDId unQueryMonitorId


{-# COMPLETE QueryMonitorId #-}


data MeasurementFailure = NoMeasurements | NonFiniteMeasurements | EvaluationFailed
  deriving stock (Eq, Show)


data MonitorStatus = MSNormal | MSWarning | MSAlerting
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show, THS.Lift)
  deriving anyclass (Default, NFData)
  deriving (AE.FromJSON, AE.ToJSON, Display, FromField, FromHttpApiData, HI.DecodeValue, HI.EncodeValue, ToField, ToSchema) via WrappedEnumSC 'Nothing "MS" MonitorStatus


-- | A definition change or explicit reset retires readings from the prior generation.
type EvaluationGeneration = UUIDId "monitor_evaluation"


data ThresholdRun = InRange | Pending UTCTime | Sustained UTCTime
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON, Default, NFData, ToSchema)


-- | Each severity qualifies independently; alert samples also sustain a warning.
data SustainedState = SustainedState {warning :: ThresholdRun, alert :: ThresholdRun}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON, Default, NFData, ToSchema)
  deriving (FromField, HI.DecodeValue, HI.EncodeValue, ToField) via Aeson SustainedState


data NotificationIntent = NoNotification | Recovery | StatusChanged | MissedInitial | Reminder
  deriving stock (Eq, Generic, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" NotificationIntent


-- | The most recent trigger across severity levels, matching SQL GREATEST.
latestTrigger :: QueryMonitor -> Maybe UTCTime
latestTrigger m = max m.alertLastTriggered m.warningLastTriggered


-- | Decide intent before applying delivery muting. Recovery bypasses the count
-- limit; an initial notification suppressed by muting remains due after unmuting.
notificationIntent :: QueryMonitor -> MonitorStatus -> UTCTime -> NotificationIntent
notificationIntent m next now
  | next == MSNormal = if m.currentStatus == MSNormal then NoNotification else Recovery
  | maybe False (m.notificationCount >=) m.stopAfterCount = NoNotification
  | next /= m.currentStatus = StatusChanged
  | m.notificationCount == 0 = MissedInitial
  | Just minutes <- m.renotifyIntervalMins
  , maybe True (\at -> diffUTCTime now at >= fromIntegral (minutes * 60)) (latestTrigger m) =
      Reminder
  | otherwise = NoNotification


-- | The first completed evaluation at a timestamp is immutable. Retries must
-- not rewrite the measurement behind an already delivered alert snapshot.
recordEvaluation :: DB es => Projects.ProjectId -> QueryMonitorId -> UTCTime -> Double -> MonitorStatus -> Eff es ()
recordEvaluation pid mid at value status = Hasql.transaction TxS.ReadCommitted TxS.Write $ recordEvaluationTx pid mid at value status


recordEvaluationTx :: Projects.ProjectId -> QueryMonitorId -> UTCTime -> Double -> MonitorStatus -> Tx.Transaction ()
recordEvaluationTx pid mid at value status =
  Hasql.executeTx
    [HI.sql|INSERT INTO monitors.evaluations (monitor_id, evaluated_at, value, status)
    SELECT id, #{at}, #{value}, #{status} FROM monitors.query_monitors
    WHERE id = #{mid} AND project_id = #{pid}
    ON CONFLICT (monitor_id, evaluated_at) DO NOTHING|]


getEvaluations :: DB es => Projects.ProjectId -> QueryMonitorId -> UTCTime -> UTCTime -> Eff es [(UTCTime, Double)]
getEvaluations pid mid from to =
  Hasql.interp
    [HI.sql|SELECT e.evaluated_at, e.value FROM monitors.evaluations e
      JOIN monitors.query_monitors m ON m.id = e.monitor_id
      WHERE m.project_id = #{pid} AND m.id = #{mid}
        AND e.evaluated_at >= #{from} AND e.evaluated_at <= #{to}
      ORDER BY e.evaluated_at|]


pruneEvaluations :: DB es => UTCTime -> Eff es ()
pruneEvaluations before = Hasql.interpExecute_ [HI.sql|DELETE FROM monitors.evaluations WHERE evaluated_at < #{before}|]


data MonitorAlertConfig = MonitorAlertConfig
  { unit :: Maybe Text
  , title :: Text
  , severity :: Text
  , subject :: Text
  , message :: Text
  , emails :: V.Vector (CI.CI Text)
  , emailAll :: Bool
  , slackChannels :: V.Vector Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default, NFData)
  deriving (FromField, HI.DecodeValue, HI.EncodeValue, ToField) via Aeson MonitorAlertConfig
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake MonitorAlertConfig
  deriving (ToSchema) via SnakeSchema MonitorAlertConfig


-- | The teams as a monitor alerts them: its own addresses, when it lists any, replace theirs, or join them under
-- @emailAll@. A team's email switch governs only the team's addresses.
recipientTeams :: MonitorAlertConfig -> [ProjectMembers.Team] -> [ProjectMembers.Team]
recipientTeams config teams
  | V.null config.emails = teams
  | otherwise =
      teams <&> \t ->
        t
          & #notify_emails
          .~ (CI.original <$> config.emails)
            <> bool mempty t.notify_emails (config.emailAll && ProjectMembers.isChannelEnabled ProjectMembers.Email t)
            & #disabled_channels
          %~ V.filter (/= display ProjectMembers.Email)


data QueryMonitor = QueryMonitor
  { id :: QueryMonitorId
  , projectId :: Projects.ProjectId
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  , evaluationGeneration :: EvaluationGeneration
  , sustainedState :: SustainedState
  , checkIntervalMins :: Int
  , alertThreshold :: Double
  , warningThreshold :: Maybe Double
  , logQuery :: Text
  , logQueryAsSql :: Text
  , -- Nothing until the first evaluation. The column is nullable, so the decoder must be
    -- too: Hasql fails the whole row set on one unexpected NULL, which is how a single
    -- never-evaluated monitor stopped every monitor being checked.
    lastEvaluated :: Maybe UTCTime
  , warningLastTriggered :: Maybe UTCTime
  , alertLastTriggered :: Maybe UTCTime
  , triggerLessThan :: Bool
  , thresholdSustainedForMins :: Int
  , alertConfig :: MonitorAlertConfig
  , deactivatedAt :: Maybe UTCTime
  , deletedAt :: Maybe UTCTime
  , visualizationType :: Text
  , teams :: V.Vector ProjectMembers.TeamId
  , widgetId :: Maybe Text
  , dashboardId :: Maybe (UUIDId "dashboard")
  , alertRecoveryThreshold :: Maybe Double
  , warningRecoveryThreshold :: Maybe Double
  , currentStatus :: MonitorStatus
  , currentValue :: Double
  , mutedUntil :: Maybe UTCTime
  , renotifyIntervalMins :: Maybe Int
  , stopAfterCount :: Maybe Int
  , notificationCount :: Int
  , timeWindowMins :: Int
  , environment :: Maybe Text
  , service :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default, HI.DecodeRow, NFData)
  -- DecodeRow is positional, so every read must project via 'selectFrom' @QueryMonitor
  -- (the Entity instance below), never @SELECT *@ — column order there is attnum order.
  deriving (Entity) via (GenericEntity '[Schema "monitors", TableName "query_monitors", PrimaryKey "id", FieldModifiers '[CamelToSnake]] QueryMonitor)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake QueryMonitor
  deriving (ToSchema) via SnakeSchema QueryMonitor


queryMonitorUpsert :: DB es => QueryMonitor -> Eff es Int64
queryMonitorUpsert qm = do
  updated <- Hasql.interpExecute $ queryMonitorUpsertSql qm
  Activation.recordActivationMilestone qm.projectId Activation.MonitorCreated
  pure updated


-- | Why a project's plan refuses a monitor save.
data MonitorLimit = IntervalBelowPlan Int | WindowTooLong | MonitorCapReached Int
  deriving stock (Eq, Show)


monitorLimitMessage :: MonitorLimit -> Text
monitorLimitMessage = \case
  IntervalBelowPlan m -> "This plan checks a monitor at most every " <> show m <> " minutes"
  WindowTooLong -> "A monitor's time window is at most " <> show maxMonitorWindowMins <> " minutes"
  MonitorCapReached n -> "This plan allows " <> show n <> " monitors per project"


-- | What stops @qm@ being saved over @existing@. A schedule value saved before its limit stays until
-- it is changed, and only a new monitor (or a deleted one brought back) counts against the plan.
monitorLimitBreach :: DB es => Maybe QueryMonitor -> QueryMonitor -> Eff es (Maybe MonitorLimit)
monitorLimitBreach existing qm = do
  limits <- projectLimits qm.projectId
  if
    | changed (.checkIntervalMins), qm.checkIntervalMins < limits.minCheckIntervalMins -> pure $ Just $ IntervalBelowPlan limits.minCheckIntervalMins
    | changed (.timeWindowMins), qm.timeWindowMins > maxMonitorWindowMins -> pure $ Just WindowTooLong
    | isJust saved -> pure Nothing
    | otherwise -> do
        n <- fromMaybe 0 <$> Hasql.interpOne [HI.sql| SELECT count(*) FROM monitors.query_monitors WHERE project_id = #{qm.projectId} AND deleted_at IS NULL |]
        pure $ MonitorCapReached limits.queryMonitors <$ guard (n >= limits.queryMonitors)
  where
    saved = mfilter (isNothing . (.deletedAt)) existing
    changed field = (field <$> saved) /= Just (field qm)


resetEvaluationSql :: HI.Sql
resetEvaluationSql = [HI.sql|sustained_state=#{def @SustainedState}, evaluation_generation=gen_random_uuid()|]


-- | A changed definition restarts pending qualification; evaluation owns its history.
queryMonitorUpsertSql :: QueryMonitor -> HI.Sql
queryMonitorUpsertSql qm =
  -- New columns count as definition unless explicitly classified as runtime.
  let runtimeFields = V.fromList ["created_at", "updated_at", "last_evaluated", "warning_last_triggered", "alert_last_triggered", "current_status", "current_value", "muted_until", "notification_count", "sustained_state", "evaluation_generation"] :: V.Vector Text
   in [HI.sql|
    INSERT INTO monitors.query_monitors (id, project_id, alert_threshold, warning_threshold, log_query,
                  log_query_as_sql, last_evaluated, warning_last_triggered, alert_last_triggered, trigger_less_than,
                  threshold_sustained_for_mins, alert_config, check_interval_mins, visualization_type, teams,
                  widget_id, dashboard_id, alert_recovery_threshold, warning_recovery_threshold,
                  renotify_interval_mins, stop_after_count, time_window_mins, deactivated_at, environment, service)
    VALUES (#{qm.id},#{qm.projectId},#{qm.alertThreshold},#{qm.warningThreshold},#{qm.logQuery},#{qm.logQueryAsSql},#{qm.lastEvaluated},#{qm.warningLastTriggered},#{qm.alertLastTriggered},#{qm.triggerLessThan},#{qm.thresholdSustainedForMins},#{qm.alertConfig},#{qm.checkIntervalMins},#{qm.visualizationType},#{qm.teams}::uuid[],#{qm.widgetId},#{qm.dashboardId},#{qm.alertRecoveryThreshold},#{qm.warningRecoveryThreshold},#{qm.renotifyIntervalMins},#{qm.stopAfterCount},#{qm.timeWindowMins},#{qm.deactivatedAt},#{qm.environment},#{qm.service})
    ON CONFLICT (id) DO UPDATE SET
                  ^{resetEvaluationSql},
                  alert_threshold=EXCLUDED.alert_threshold,
                  warning_threshold=EXCLUDED.warning_threshold,
                  log_query=EXCLUDED.log_query,
                  log_query_as_sql=EXCLUDED.log_query_as_sql,
                  trigger_less_than=EXCLUDED.trigger_less_than,
                  threshold_sustained_for_mins=EXCLUDED.threshold_sustained_for_mins,
                  alert_config=EXCLUDED.alert_config,
                  check_interval_mins=EXCLUDED.check_interval_mins,
                  visualization_type=EXCLUDED.visualization_type,
                  teams=EXCLUDED.teams,
                  widget_id=EXCLUDED.widget_id,
                  dashboard_id=EXCLUDED.dashboard_id,
                  alert_recovery_threshold=EXCLUDED.alert_recovery_threshold,
                  warning_recovery_threshold=EXCLUDED.warning_recovery_threshold,
                  renotify_interval_mins=EXCLUDED.renotify_interval_mins,
                  stop_after_count=EXCLUDED.stop_after_count,
                  time_window_mins=EXCLUDED.time_window_mins,
                  deactivated_at=EXCLUDED.deactivated_at,
                  environment=EXCLUDED.environment,
                  service=EXCLUDED.service
    -- Keyed on id alone, a caller authorised on one project overwrote another project's monitor.
    WHERE monitors.query_monitors.project_id = EXCLUDED.project_id
      AND (to_jsonb(query_monitors) - #{runtimeFields}::text[])
          IS DISTINCT FROM (to_jsonb(EXCLUDED) - #{runtimeFields}::text[])
      |]


queryMonitorById :: DB es => QueryMonitorId -> Eff es (Maybe QueryMonitor)
queryMonitorById mid = Hasql.interpOne (selectFrom @QueryMonitor <> [HI.sql| WHERE id = #{mid} |])


queryMonitorByProjectId :: DB es => Projects.ProjectId -> QueryMonitorId -> Eff es (Maybe QueryMonitor)
queryMonitorByProjectId pid mid = Hasql.interpOne (selectFrom @QueryMonitor <> [HI.sql| WHERE project_id = #{pid} AND id = #{mid} |])


-- | Flip a monitor between active and deactivated.
--
-- Takes the project explicitly and filters on it: keyed on @id@ alone, a caller
-- authorised on one project could toggle another project's monitor — i.e. silence
-- someone else's alerting. The web route did exactly that. Scoping here rather than
-- at the caller makes the mistake unrepresentable for every caller.
monitorToggleActiveById :: (DB es, Time :> es) => AuditActor -> Projects.ProjectId -> QueryMonitorId -> Eff es ()
monitorToggleActiveById who pid mid = do
  now <- Time.currentTime
  toggled <-
    Hasql.interpOne
      [HI.sql|
        UPDATE monitors.query_monitors SET ^{resetEvaluationSql}, deactivated_at=CASE
            WHEN deactivated_at IS NOT NULL THEN NULL
            ELSE #{now}::timestamptz
        END
        where id=#{mid} AND project_id=#{pid}
        RETURNING deactivated_at IS NULL, COALESCE(alert_config->>'title', '')|]
  whenJust toggled \(active, title) -> logAuditAs who pid (bool AEMonitorDeactivated AEMonitorReactivated active) (Just $ AuditTarget ATMonitor mid.toText title) Nothing


-- $setup
-- >>> import Pkg.DeriveUtils (bulkActionSlug)


-- | Every bulk state change on monitors, dispatched by the same action enum the
-- routes capture. The guards make the returned count mean "rows actually changed".
-- The slugs are the existing wire spellings, so live URLs are unchanged:
--
-- >>> map bulkActionSlug [minBound .. maxBound :: MonitorBulkAction]
-- ["deactivate","reactivate","mute","unmute","resolve","delete"]
data MonitorBulkAction = BADeactivate | BAReactivate | BAMute | BAUnmute | BAResolve | BADelete
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (FromHttpApiData, ToHttpApiData) via WrappedEnumSC 'Nothing "BA" MonitorBulkAction


monitorAuditEvent :: MonitorBulkAction -> AuditEvent
monitorAuditEvent = \case
  BADelete -> AEMonitorDeleted
  BAMute -> AEMonitorMuted
  BAResolve -> AEMonitorResolved
  BADeactivate -> AEMonitorDeactivated
  BAReactivate -> AEMonitorReactivated
  BAUnmute -> AEMonitorUnmuted


-- | 'monitorsBulkUpdate' on a single monitor, logged with the monitor's title as it was.
monitorAct :: (DB es, Time :> es) => AuditActor -> Projects.ProjectId -> MonitorBulkAction -> Maybe Int -> QueryMonitorId -> Eff es ()
monitorAct who pid action durationM mid = do
  titleM <- fmap (.alertConfig.title) <$> queryMonitorByProjectId pid mid
  void $ monitorsBulkUpdate pid action durationM [mid]
  logAuditAs who pid (monitorAuditEvent action) (AuditTarget ATMonitor mid.toText <$> titleM) (AE.object . one . ("duration_mins" AE..=) <$> durationM)


-- | Apply @action@ to monitors; @durationMinsM@ only matters for 'BAMute'
-- (Nothing = indefinite).
monitorsBulkUpdate :: (DB es, Time :> es) => Projects.ProjectId -> MonitorBulkAction -> Maybe Int -> [QueryMonitorId] -> Eff es Int64
monitorsBulkUpdate pid action durationMinsM ids = do
  now <- Time.currentTime
  let mutedUntil = maybe Issues.indefiniteUntil (\mins -> addUTCTime (fromIntegral mins * 60) now) durationMinsM
      (set, cond) = case action of
        BADeactivate -> ([HI.sql|deactivated_at = #{now}, ^{resetEvaluationSql}|], [HI.sql|deactivated_at IS NULL|])
        BAReactivate -> ([HI.sql|deactivated_at = NULL, ^{resetEvaluationSql}|], [HI.sql|deactivated_at IS NOT NULL|])
        BAMute -> ([HI.sql|muted_until = #{mutedUntil}|], [HI.sql|TRUE|])
        BAUnmute -> ([HI.sql|muted_until = NULL|], [HI.sql|muted_until IS NOT NULL|])
        BAResolve -> ([HI.sql|current_status = #{MSNormal}, alert_last_triggered = NULL, warning_last_triggered = NULL, notification_count = 0, ^{resetEvaluationSql}|], [HI.sql|current_status != #{MSNormal} OR sustained_state != #{def @SustainedState}|])
        BADelete -> ([HI.sql|deleted_at = #{now}|], [HI.sql|deleted_at IS NULL|])
  Hasql.interpExecute [HI.sql| UPDATE monitors.query_monitors SET ^{set} WHERE project_id = #{pid} AND id = ANY(#{ids}::uuid[]) AND (^{cond}) |]


queryMonitorsAll :: DB es => Projects.ProjectId -> Eff es [QueryMonitor]
queryMonitorsAll pid = Hasql.interp (selectFrom @QueryMonitor <> [HI.sql| WHERE project_id = #{pid} AND deleted_at IS NULL |])


-- | Natural-key lookup for monitors-as-code apply (title is the analogue of
-- dashboards' file_path). Oldest wins if titles ever collide.
queryMonitorByTitle :: DB es => Projects.ProjectId -> Text -> Eff es (Maybe QueryMonitor)
queryMonitorByTitle pid title =
  Hasql.interpOne (selectFrom @QueryMonitor <> [HI.sql| WHERE project_id = #{pid} AND alert_config->>'title' = #{title} AND deleted_at IS NULL ORDER BY created_at LIMIT 1 |])


getAlertsByTeam :: DB es => Projects.ProjectId -> ProjectMembers.TeamId -> Eff es [QueryMonitor]
getAlertsByTeam pid teamId = Hasql.interp (selectFrom @QueryMonitor <> [HI.sql| WHERE project_id = #{pid} AND #{teamId} = ANY(teams) AND deleted_at IS NULL |])


monitorRemoveTeam :: DB es => Projects.ProjectId -> QueryMonitorId -> ProjectMembers.TeamId -> Eff es Int64
monitorRemoveTeam pid monitorId teamId =
  Hasql.interpExecute
    [HI.sql|
    UPDATE monitors.query_monitors
    SET teams = array_remove(teams, #{teamId}::uuid), ^{resetEvaluationSql}
    WHERE project_id = #{pid} AND id = #{monitorId} AND #{teamId}::uuid = ANY(teams)
    |]


-- | The monitors due at @now@, every project's longest-waiting first, so one project's many monitors
-- can't hold every other project's behind them. A plan's minimum interval holds whoever wrote the row.
getActiveQueryMonitors :: DB es => UTCTime -> Eff es [QueryMonitor]
getActiveQueryMonitors now =
  Hasql.interp
    ( selectFrom @QueryMonitor
        <> [HI.sql|
          JOIN projects.projects p ON p.id = query_monitors.project_id AND p.active AND p.deleted_at IS NULL
          WHERE query_monitors.deactivated_at IS NULL AND query_monitors.deleted_at IS NULL
            AND (query_monitors.last_evaluated IS NULL OR query_monitors.last_evaluated <= #{now}::timestamptz - interval '1 minute'
                  * GREATEST(query_monitors.check_interval_mins, CASE lower(p.payment_plan) WHEN 'free' THEN #{minOf "Free"} WHEN 'onboarding' THEN #{minOf "ONBOARDING"} ELSE #{minOf ""} END))
          ORDER BY row_number() OVER (PARTITION BY query_monitors.project_id ORDER BY query_monitors.last_evaluated NULLS FIRST, query_monitors.id), query_monitors.last_evaluated NULLS FIRST
        |]
    )
  where
    minOf = (.minCheckIntervalMins) . planLimits


queryMonitorByWidgetId :: DB es => Projects.ProjectId -> Maybe (UUIDId "dashboard") -> Text -> Eff es (Maybe QueryMonitor)
queryMonitorByWidgetId pid dashboardId wId = Hasql.interpOne (selectFrom @QueryMonitor <> [HI.sql| WHERE project_id = #{pid} AND dashboard_id IS NOT DISTINCT FROM #{dashboardId}::uuid AND widget_id = #{wId} AND deleted_at IS NULL |])


deleteMonitorsByWidgetIds :: DB es => Projects.ProjectId -> Maybe (UUIDId "dashboard") -> [Text] -> Eff es Int64
deleteMonitorsByWidgetIds pid dashboardId widgetIds =
  Hasql.interpExecute [HI.sql|DELETE FROM monitors.query_monitors WHERE project_id = #{pid} AND dashboard_id IS NOT DISTINCT FROM #{dashboardId}::uuid AND widget_id = ANY(#{widgetIds}::text[])|]


data WidgetAlertStatus = WidgetAlertStatus
  { widgetId :: Text
  , monitorId :: QueryMonitorId
  , alertStatus :: MonitorStatus
  , currentValue :: Maybe Double
  , alertThreshold :: Double
  , warningThreshold :: Maybe Double
  , lastTriggeredAt :: Maybe UTCTime
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default, HI.DecodeRow, NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake WidgetAlertStatus


getWidgetAlertStatuses :: DB es => Projects.ProjectId -> UUIDId "dashboard" -> V.Vector Text -> Eff es [WidgetAlertStatus]
getWidgetAlertStatuses pid dashboardId widgetIds
  | V.null widgetIds = pure []
  | otherwise =
      Hasql.interp
        [HI.sql|
      SELECT
        widget_id,
        id,
        current_status,
        current_value,
        alert_threshold,
        warning_threshold,
        GREATEST(alert_last_triggered, warning_last_triggered)
      FROM monitors.query_monitors
      WHERE project_id = #{pid} AND dashboard_id = #{dashboardId} AND widget_id = ANY(#{widgetIds}::text[])
        AND deleted_at IS NULL
        AND deactivated_at IS NULL
    |]


-- | A scheduled job that checks in with a @cron.checkin@ span or log (@monitor.slug@,
-- @monitor.status@). It is late once @interval + grace@ passes without one.
data CronMonitor = CronMonitor
  { id :: UUID.UUID
  , projectId :: Projects.ProjectId
  , slug :: Text
  , name :: Text
  , intervalSecs :: Int
  , graceSecs :: Int
  , createdAt :: UTCTime
  , lastCheckinAt :: Maybe UTCTime
  , lastStatus :: Maybe CheckinStatus
  }
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | A completed run's @monitor.status@; runs still in progress are not check-ins.
data CheckinStatus = CSOk | CSError
  deriving stock (Eq, Read, Show)
  deriving (HI.DecodeValue, HI.EncodeValue) via WrappedEnumSC 'Nothing "CS" CheckinStatus


cronCols :: HI.Sql
cronCols = [HI.sql| id, project_id, slug, name, interval_secs::bigint, grace_secs::bigint, created_at, last_checkin_at, last_status |]


cronMonitorsByProject :: DB es => Projects.ProjectId -> Eff es [CronMonitor]
cronMonitorsByProject pid = Hasql.interp ([HI.sql| SELECT |] <> cronCols <> [HI.sql| FROM apis.cron_monitors WHERE project_id = #{pid} ORDER BY created_at |])


cronMonitorById :: DB es => Projects.ProjectId -> UUID.UUID -> Eff es (Maybe CronMonitor)
cronMonitorById pid mid = Hasql.interpOne ([HI.sql| SELECT |] <> cronCols <> [HI.sql| FROM apis.cron_monitors WHERE project_id = #{pid} AND id = #{mid} |])


updateCronMonitor :: DB es => Projects.ProjectId -> UUID.UUID -> Text -> Int -> Int -> Eff es Int64
updateCronMonitor pid mid name interval grace = Hasql.interpExecute [HI.sql| UPDATE apis.cron_monitors SET name = #{name}, interval_secs = #{interval}, grace_secs = #{grace} WHERE project_id = #{pid} AND id = #{mid} |]


-- | @now@ is the app clock, not the DB's: the first missed window is measured from it.
insertCronMonitor :: DB es => Projects.ProjectId -> Text -> Text -> Int -> Int -> UTCTime -> Eff es Int64
insertCronMonitor pid slug name interval grace now =
  Hasql.interpExecute [HI.sql| INSERT INTO apis.cron_monitors (project_id, slug, name, interval_secs, grace_secs, created_at) VALUES (#{pid}, #{slug}, #{name}, #{interval}, #{grace}, #{now}) ON CONFLICT (project_id, slug) DO NOTHING |]


deleteCronMonitor :: DB es => Projects.ProjectId -> UUID.UUID -> Eff es Int64
deleteCronMonitor pid mid = Hasql.interpExecute [HI.sql| DELETE FROM apis.cron_monitors WHERE project_id = #{pid} AND id = #{mid} |]


-- | Lease monitors due for evaluation for a minute, so concurrent ticks on several
-- nodes each take a disjoint set.
claimDueCronMonitors :: DB es => Int -> Eff es [CronMonitor]
claimDueCronMonitors limit =
  Hasql.interp
    ( [HI.sql| UPDATE apis.cron_monitors SET next_eval_at = now() + interval '1 minute'
               WHERE id IN (^{fairClaimSql "apis.cron_monitors" "next_eval_at" due limit})
               RETURNING |]
        <> cronCols
    )
  where
    due = [HI.sql|t.next_eval_at <= now() AND ^{liveProjectSql "t.project_id"}|]


recordCronCheckin :: DB es => UUID.UUID -> UTCTime -> CheckinStatus -> Eff es Int64
recordCronCheckin mid at status = Hasql.interpExecute [HI.sql| UPDATE apis.cron_monitors SET last_checkin_at = #{at}, last_status = #{status} WHERE id = #{mid} |]


-- | Deadline by which a cron monitor must check in before it is considered missed.
cronExpectedBy :: CronMonitor -> Maybe UTCTime -> UTCTime
cronExpectedBy m lastSeen = addUTCTime (fromIntegral $ m.intervalSecs + m.graceSecs) (fromMaybe m.createdAt lastSeen)


-- | Valid cron monitor slug: non-empty lowercase ASCII, digits, or @_.-@.
--
-- >>> map isValidCronSlug ["daily-backup_1.0", "", "UPPER", "bad slug"]
-- [True,False,False,False]
isValidCronSlug :: Text -> Bool
isValidCronSlug s = not (T.null s) && T.all (\c -> isAsciiLower c || isDigit c || c `elem` ("_.-" :: String)) s


-- | Effective threshold for a monitor transitioning from @m.currentStatus@ into @nextStatus@,
-- honoring hysteresis recovery thresholds when returning to 'MSNormal'.
activeThreshold :: QueryMonitor -> MonitorStatus -> Double
activeThreshold m = \case
  MSWarning -> fromMaybe m.alertThreshold m.warningThreshold
  MSAlerting -> m.alertThreshold
  MSNormal
    | m.currentStatus == MSWarning -> fromMaybe m.alertThreshold (m.warningRecoveryThreshold <|> m.warningThreshold)
    | otherwise -> fromMaybe m.alertThreshold m.alertRecoveryThreshold


-- | Determine monitor status with hysteresis support.
-- Args: triggerLessThan warnThreshold alertThreshold alertRecovery warnRecovery previousStatus value
-- For "above" (triggerLessThan=False): alert when value >= threshold, recover when value < recoveryThreshold
-- For "below" (triggerLessThan=True): alert when value <= threshold, recover when value > recoveryThreshold
--
-- Trigger tests (above direction):
-- >>> import "monoscope" Models.Apis.Monitors qualified as PM
-- >>> PM.monitorStatus False Nothing 100 Nothing Nothing PM.MSNormal 100
-- MSAlerting
-- >>> PM.monitorStatus False Nothing 100 Nothing Nothing PM.MSNormal 150
-- MSAlerting
-- >>> PM.monitorStatus False Nothing 100 Nothing Nothing PM.MSNormal 99
-- MSNormal
--
-- Trigger tests (below direction):
-- >>> PM.monitorStatus True Nothing 100 Nothing Nothing PM.MSNormal 100
-- MSAlerting
-- >>> PM.monitorStatus True Nothing 100 Nothing Nothing PM.MSNormal 50
-- MSAlerting
-- >>> PM.monitorStatus True Nothing 100 Nothing Nothing PM.MSNormal 101
-- MSNormal
--
-- Hysteresis: stays alerting until recovery threshold crossed (above)
-- >>> PM.monitorStatus False Nothing 100 (Just 80) Nothing PM.MSAlerting 95
-- MSAlerting
-- >>> PM.monitorStatus False Nothing 100 (Just 80) Nothing PM.MSAlerting 79
-- MSNormal
--
-- Hysteresis: stays alerting until recovery threshold crossed (below)
-- >>> PM.monitorStatus True Nothing 100 (Just 120) Nothing PM.MSAlerting 105
-- MSAlerting
-- >>> PM.monitorStatus True Nothing 100 (Just 120) Nothing PM.MSAlerting 121
-- MSNormal
--
-- Warning threshold with hysteresis
-- >>> PM.monitorStatus False (Just 80) 100 Nothing (Just 60) PM.MSWarning 75
-- MSWarning
-- >>> PM.monitorStatus False (Just 80) 100 Nothing (Just 60) PM.MSWarning 59
-- MSNormal
--
-- Edge case: recovery > threshold (above) - no hysteresis band
-- >>> PM.monitorStatus False Nothing 100 (Just 120) Nothing PM.MSAlerting 110
-- MSAlerting
-- >>> PM.monitorStatus False Nothing 100 (Just 120) Nothing PM.MSAlerting 99
-- MSNormal
--
-- Edge case: recovery < threshold (below) - no hysteresis band
-- >>> PM.monitorStatus True Nothing 100 (Just 80) Nothing PM.MSAlerting 95
-- MSAlerting
-- >>> PM.monitorStatus True Nothing 100 (Just 80) Nothing PM.MSAlerting 101
-- MSNormal
monitorStatus :: Bool -> Maybe Double -> Double -> Maybe Double -> Maybe Double -> MonitorStatus -> Double -> MonitorStatus
monitorStatus triggerLessThan warnThreshold alertThreshold alertRecovery warnRecovery prev value
  | breached alertThreshold = MSAlerting
  | maybe False breached warnThreshold = MSWarning
  | otherwise = case prev of
      MSAlerting -> holdUnless (recovered alertRecovery alertThreshold)
      MSWarning -> holdUnless (recovered warnRecovery (fromMaybe alertThreshold warnThreshold))
      MSNormal -> MSNormal
  where
    dir = Issues.thresholdDirection triggerLessThan
    holdUnless r = if r then MSNormal else prev
    breached t = Issues.meetsThreshold dir t value
    recovered r t = Issues.recoveredFrom dir (fromMaybe t r) value


-- | Qualify threshold breaches over successive readings. Recovery remains immediate;
-- an already-confirmed severity stays confirmed until its recovery condition holds.
evaluateThreshold :: QueryMonitor -> UTCTime -> Double -> (MonitorStatus, SustainedState)
evaluateThreshold m now value
  | m.thresholdSustainedForMins <= 0 = (candidate, def)
  | otherwise =
      let next =
            SustainedState
              { warning = advance (m.currentStatus /= MSNormal) (candidate /= MSNormal) m.sustainedState.warning
              , alert = advance (m.currentStatus == MSAlerting) (candidate == MSAlerting) m.sustainedState.alert
              }
          status = case (next.alert, next.warning) of
            (Sustained _, _) -> MSAlerting
            (_, Sustained _) -> MSWarning
            _ -> MSNormal
       in (status, next)
  where
    candidate = monitorStatus m.triggerLessThan m.warningThreshold m.alertThreshold m.alertRecoveryThreshold m.warningRecoveryThreshold m.currentStatus value
    advance active breached previous
      | not breached = InRange
      | active || diffUTCTime now since >= fromIntegral m.thresholdSustainedForMins * 60 = Sustained since
      | otherwise = Pending since
      where
        since = case previous of InRange -> now; Pending at -> at; Sustained at -> at
