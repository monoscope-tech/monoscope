module Models.Projects.Activation (
  ActivationMilestone (..),
  recordActivationMilestone,
  recordActivationMilestones,
  reachedMilestone,
  appEvent,
  captureTraffic,
  recordTraffic,
) where

import Data.Effectful.Hasql qualified as Hasql
import Data.Time (UTCTime, addUTCTime)
import Data.Vector qualified as V
import Effectful (Eff, (:>))
import Effectful.Labeled (Labeled)
import Hasql.Interpolate qualified as HI
import Models.Ids qualified as Projects
import Pkg.DeriveUtils (DB, WrappedEnumSC (..))
import Relude


-- | A durable, project-level activation funnel. These values deliberately contain no user,
-- device, endpoint, or query information: the funnel answers whether a project reached value,
-- not who did it or what they observed.
data ActivationMilestone
  = IngestVerified
  | AppTraffic
  | ReturnedNextDay
  | PromptCopied
  | SetupPrRequested
  | DashboardCreated
  | MonitorCreated
  | NotificationTestSent
  | SetupReached
  | McpConnected
  deriving stock (Bounded, Enum, Eq, Show)
  deriving (HI.EncodeValue) via WrappedEnumSC 'Nothing "" ActivationMilestone


-- | First occurrence wins. Repeating a successful notification test should improve operator
-- confidence, but it must not inflate the funnel's project count or reset its elapsed time.
recordActivationMilestone :: DB es => Projects.ProjectId -> ActivationMilestone -> Eff es ()
recordActivationMilestone projectId milestone = void $ recordActivationMilestones milestone Nothing [projectId]


-- | Batch form, returning the projects that reached the milestone in this call. @createdAfter@
-- limits it to projects created since then, so a caller sweeping every active project records
-- (and reports as ad conversions) new projects only, not years of existing ones.
recordActivationMilestones :: DB es => ActivationMilestone -> Maybe UTCTime -> V.Vector Projects.ProjectId -> Eff es [Projects.ProjectId]
recordActivationMilestones milestone createdAfter projectIds =
  Hasql.interp
    [HI.sql|
      INSERT INTO projects.activation_milestones (project_id, milestone)
      SELECT id, #{milestone} FROM projects.projects
      WHERE id = ANY(#{projectIds}::uuid[]) AND (#{createdAfter}::timestamptz IS NULL OR created_at > #{createdAfter})
      ON CONFLICT (project_id, milestone) DO NOTHING
      RETURNING project_id
    |]


reachedMilestone :: DB es => Projects.ProjectId -> ActivationMilestone -> Eff es Bool
reachedMilestone projectId milestone =
  Hasql.interpOne [HI.sql| SELECT EXISTS (SELECT 1 FROM projects.activation_milestones WHERE project_id = #{projectId} AND milestone = #{milestone}) |] <&> fromMaybe False


-- The setup worker and CLI emit internal verification spans. Count application
-- requests, messaging operations and logs independently of the ad conversion.
appEvent :: HI.Sql
appEvent =
  [HI.sql|kind IN ('server', 'client', 'producer', 'consumer', 'log')
                    AND coalesce(name, '') <> 'monoscope.onboarding.verify'
                    AND coalesce(resource___service___name, '') <> 'telemetrygen'|]


-- Project-scoped reads include unflushed events, unlike fleet scans.
captureTraffic :: (DB es, Labeled "timefusion" Hasql.Hasql :> es) => UTCTime -> Eff es ()
captureTraffic now = do
  let since = addUTCTime (-7200) now
  candidates <-
    Hasql.interp
      [HI.sql| SELECT p.id, greatest(#{since}::timestamptz, (date_trunc('day', f.occurred_at AT TIME ZONE 'UTC') + interval '1 day') AT TIME ZONE 'UTC')
             FROM projects.projects p
             LEFT JOIN projects.activation_milestones f ON f.project_id = p.id AND f.milestone = #{AppTraffic}
             WHERE (f.project_id IS NULL AND p.created_at >= #{now}::timestamptz - interval '30 days')
                OR ((#{now}::timestamptz AT TIME ZONE 'UTC')::date - (f.occurred_at AT TIME ZONE 'UTC')::date BETWEEN 1 AND 2
                    AND NOT EXISTS (SELECT FROM projects.activation_milestones WHERE project_id = p.id AND milestone = #{ReturnedNextDay})) |]
  forM_ candidates \(pid, start :: UTCTime) -> do
    event <-
      Hasql.withHasqlTimefusion
        $ Hasql.interpOne
          [HI.sql| SELECT timestamp FROM otel_logs_and_spans WHERE project_id = #{pid.toText}
               AND timestamp >= #{start} AND timestamp <= #{now} AND ^{appEvent} ORDER BY timestamp LIMIT 1 |]
    traverse_ (recordTraffic pid) event


recordTraffic :: DB es => Projects.ProjectId -> UTCTime -> Eff es ()
recordTraffic pid ts =
  Hasql.interpExecute_
    [HI.sql| INSERT INTO projects.activation_milestones (project_id, milestone, occurred_at)
      SELECT p.id, CASE WHEN f.project_id IS NULL THEN #{AppTraffic} ELSE #{ReturnedNextDay} END, #{ts}
      FROM projects.projects p
      LEFT JOIN projects.activation_milestones f ON f.project_id = p.id AND f.milestone = #{AppTraffic}
      WHERE p.id = #{pid} AND (f.project_id IS NULL OR
        (#{ts}::timestamptz AT TIME ZONE 'UTC')::date = (f.occurred_at AT TIME ZONE 'UTC')::date + 1)
      ON CONFLICT DO NOTHING |]
