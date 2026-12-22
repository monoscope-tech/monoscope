{-# LANGUAGE OrPatterns #-}

module Models.Projects.IssueFixes (FixId, StepId, Revision, mkRevision, revisionText, Setup (..), Feedback (..), RevisionBy (..), createRevision, Candidate (..), Step (..), Phase (..), Progress, phase, verifiedRevision, Run (..), Failure (..), runName, createRun, autofixCandidates, jobOwner, getRun, recordStep, queueJob, PullOutcome (..), Recovery (..), MetricWindow (..), Deployment (..), Published (..), publications, recordPublication, TrackedFix (..), draftAvailable, acceptedRevisions, duePublications, observePublication, productionSample, failureTrace, preparationDelay, preparationSetup, Lease, Checkpoint, checkpointContents, getCheckpoint, saveReviewedJob, claimJob, agentRunContext, currentJob, releaseJob, failJob, blockJob, finishJob, completedResult, completedExplanation, CompletedFix, completedFeedback, completedFixContents, publicationForUser, fixedIssue, mediaFor, latestMediaForUser, validateResult, artifactRequest, recordJobStep) where

import BackgroundJobs.Types qualified as Jobs
import Control.Exception.Annotated (try)
import Data.Aeson qualified as AE
import Data.ByteString qualified as BS
import Data.Char (isHexDigit)
import Data.Effectful.AgentArtifacts (RetainedFix, retainedFix)
import Data.Effectful.AgentArtifacts qualified as Artifacts
import Data.Effectful.AgentWorkspace (measuredSpeedup)
import Data.Effectful.CodeReview (FixBlocker (..), ReviewedFix, explainedFixResult, fixExplanation, reviewedFixApproval, reviewedFixResult, validExplanation)
import Data.Effectful.CodeReview.Types (Candidate (..), Failure (..), Revision, Step (..), mkRevision, revisionText)
import Data.Effectful.CodeReview.Types qualified as Agent
import Data.Effectful.GitPublication.Types qualified as Publication
import Data.Effectful.Hasql qualified as Hasql
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, diffUTCTime, nominalDay, zonedTimeToUTC)
import Data.UUID.V5 qualified as UUID5
import Data.Vector qualified as V
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Deriving.Aeson qualified as DAE
import Effectful (Eff, (:>))
import Effectful.Labeled (Labeled)
import Effectful.Time (Time)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Hasql.Transaction qualified as Tx
import Hasql.Transaction.Sessions qualified as TxS
import Models.Apis.Issues (IssueId)
import Models.Apis.Issues qualified as Issues
import Models.Projects.CodeContext (CodeMappingId)
import Models.Projects.GitSync (GitHubCredentialId)
import Models.Projects.ImpactReviews (liveFixes, pendingBuilds)
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects (ProjectId)
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.Telemetry (normalizedQuery, queryExecutionNs, traceEnvironment)
import Pkg.DeriveUtils (SqlEnum (..), UUIDId (..))
import Relude
import System.Logging qualified as Log
import System.Types (DB)
import Utils (truncateText)


type FixId = UUIDId "issue_fix"
type StepId = UUIDId "issue_fix_step"


-- Only the leased persistence boundary returns a retained checkpoint.
data Checkpoint = Checkpoint Agent.FixResult Agent.KnowledgeSnapshot


checkpointContents :: Checkpoint -> (Agent.FixResult, Agent.KnowledgeSnapshot)
checkpointContents (Checkpoint result investigation) = (result, investigation)


-- Existing reviewer requests store a login string. An automatic request
-- names its source run and cannot impersonate a GitHub writer.
data RevisionBy = Reviewer Text | DraftRepair {sourceRun :: FixId}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.CustomJSON '[DAE.SumUntaggedValue] RevisionBy


data Feedback = Feedback {number :: Int, branch :: Text, head :: Revision, marker :: Text, requestedBy :: RevisionBy, body :: Text}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.Rename "requestedBy" "login"]] Feedback


data Setup = Setup {mappingId :: CodeMappingId, credentialId :: GitHubCredentialId, installationId :: Int64, owner :: Text, repo :: Text, service :: Text, base :: Revision, imageBuildId :: UUIDId "guest_image", feedback :: Maybe Feedback}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)
  deriving (HI.DecodeValue) via Aeson Setup


data Phase = Reproducing | Fixing | Verifying | Verified
  deriving stock (Eq, Show)


-- Constructors stay private: only replaying admitted observations creates proof.
newtype Reproduction = Reproduction Agent.CheckReceipt
  deriving stock (Show)


data Verification = AwaitingBase | RerunBase | AwaitingCandidate Reproduction
  deriving stock (Show)


data Progress
  = Collecting
  | Reproduced Reproduction
  | Checking Reproduction Candidate Verification
  | Checked Reproduction Candidate Reproduction Agent.CheckReceipt
  deriving stock (Show)


phase :: Progress -> Phase
phase = \case Collecting -> Reproducing; Reproduced{} -> Fixing; Checking{} -> Verifying; Checked{} -> Verified


verifiedRevision :: Progress -> Maybe Revision
verifiedRevision = \case Checked _ candidate _ _ -> Just candidate.revision; (Collecting; Reproduced{}; Checking{}) -> Nothing


-- The SQL boundary carries a history; traversal replaces it with admitted progress.
data Run progress = Run
  { id :: FixId
  , projectId :: ProjectId
  , issueId :: IssueId
  , setup :: Setup
  , billingProvider :: Projects.BillingProvider
  , customerId :: Maybe Text
  , version :: Int64
  , progress :: progress
  }
  deriving stock (Foldable, Functor, Generic, Show, Traversable)
  deriving anyclass (HI.DecodeRow)


advance :: Setup -> Progress -> Step -> Either Failure Progress
advance _ _ RestartReproduction = Right Collecting
advance setup progress (ProposeCandidate candidate) = do
  unless (candidate.revision /= setup.base && not (T.null $ T.strip candidate.rootCause) && T.length candidate.rootCause <= 1200) $ Left InvalidCandidate
  reproduction <- case progress of
    Collecting -> Left ReproductionRequired
    Reproduced repro -> Right repro
    Checking repro _ _ -> Right repro
    Checked repro _ _ _ -> Right repro
  pure $ Checking reproduction candidate AwaitingBase
advance setup progress (Observe check) = do
  unless (check.imageBuildId == setup.imageBuildId.toText) $ Left WrongImage
  unless (check.cpus > 0 && check.memoryMiB > 0 && digest check.scriptSha256 && digest check.logSha256) $ Left InvalidCheck
  unless (maybe True (digest . (.sha256)) check.regression) $ Left InvalidCheck
  case check.status of
    Agent.Passed -> unless (check.exitCode == Just 0) $ Left InvalidCheck
    Agent.Failed -> unless (maybe False (\code -> code > 0 && code `notElem` [126, 127]) check.exitCode && check.logBytes > 0) $ Left InvalidCheck
    (Agent.Blocked; Agent.Invalidated; Agent.TimedOut; Agent.OutputLimit; Agent.OutOfMemory; Agent.Cancelled; Agent.CleanupFailed) -> pass
  case progress of
    Collecting -> do
      expect Agent.Base setup.base
      when (check.status == Agent.Failed) $ case check.regression of
        Just Agent.InjectedTest{} -> pass
        Just Agent.RetainedTest{} -> pass
        (Nothing; Just Agent.ScriptCheck{}) -> Left TestArtifactRequired
      pure $ if check.status == Agent.Failed then Reproduced (Reproduction check) else Collecting
    Checking repro@(Reproduction frozen) candidate verification -> do
      unless (check.scriptSha256 == frozen.scriptSha256 && fmap (.sha256) check.regression == fmap (.sha256) frozen.regression) $ Left WrongTest
      unless (check.workspace == frozen.workspace) $ Left WrongWorkspace
      unless (check.cpus == frozen.cpus && check.memoryMiB == frozen.memoryMiB) $ Left WrongResources
      case check.side of
        Agent.Base -> do
          expect Agent.Base setup.base
          unless (check.checkId /= frozen.checkId && check.id /= frozen.id) $ Left WrongComparison
          pure case check.status of
            Agent.Failed -> Checking repro candidate $ AwaitingCandidate $ Reproduction check
            Agent.Passed -> Collecting
            (Agent.Blocked; Agent.Invalidated; Agent.TimedOut; Agent.OutputLimit; Agent.OutOfMemory; Agent.Cancelled; Agent.CleanupFailed) -> Checking repro candidate RerunBase
        Agent.Head -> do
          expect Agent.Head candidate.revision
          case verification of
            AwaitingBase -> Left UnexpectedCheck
            -- The verifier pairs base and head; a head check after an unusable base changes nothing.
            RerunBase -> pure $ Checking repro candidate RerunBase
            AwaitingCandidate baseline@(Reproduction baseCheck) -> do
              unless (check.checkId == baseCheck.checkId && check.attemptId == baseCheck.attemptId) $ Left WrongComparison
              when (check.status == Agent.Passed) $ case check.regression of
                Just Agent.RetainedTest{} -> pass
                (Nothing; Just Agent.ScriptCheck{}; Just Agent.InjectedTest{}) -> Left TestArtifactRequired
              pure case check.status of
                Agent.Passed -> Checked repro candidate baseline check
                Agent.Failed -> Reproduced repro
                (Agent.Blocked; Agent.Invalidated; Agent.TimedOut; Agent.OutputLimit; Agent.OutOfMemory; Agent.Cancelled; Agent.CleanupFailed) -> Checking repro candidate AwaitingBase
    (Reproduced{}; Checked{}) -> Left UnexpectedCheck
  where
    digest text = T.length text == 64 && T.all isHexDigit text
    expect side revision = do
      unless (check.side == side) $ Left UnexpectedCheck
      unless (T.toLower check.revision == revisionText revision) $ Left WrongRevision


-- | The credentials fix runs accept, as @c@: a github.com App installation.
appCredential :: HI.Sql
appCredential = [HI.sql|c.host = 'github' AND c.api_base IS NULL AND c.installation_id IS NOT NULL|]


-- | Mapping @m@ covers issue @i@'s service: it names it, or is repository-wide (no service) and the issue has one.
serviceMapped :: HI.Sql
serviceMapped = [HI.sql|coalesce(m.service, i.service) = i.service|]


-- | A run is named by its issue, base revision and agent image, so overlapping sweeps converge on one run while a
-- retry on an unmoved base under a newer image is a new run: under the old name its setup no longer matched and
-- 'createRun' refused it, re-selecting Talstack's issues every hour from 2026-12-11 without ever retrying them.
--
-- >>> import Data.UUID qualified as UUID
-- >>> let Right base = mkRevision (T.replicate 40 "a"); name = runName (UUIDId UUID.nil) base . UUIDId . UUID.fromWords 0 0 0
-- >>> (name 1 == name 1, name 1 == name 2)
-- (True,False)
runName :: IssueId -> Revision -> UUIDId "guest_image" -> FixId
runName issue base image = UUIDId $ UUID5.generateNamed issue.unUUIDId $ BS.unpack $ encodeUtf8 $ revisionText base <> "/" <> image.toText


createRun :: DB es => ProjectId -> FixId -> IssueId -> CodeMappingId -> Revision -> UUIDId "guest_image" -> Eff es (Maybe FixId)
createRun = createRevision Nothing


createRevision :: DB es => Maybe Feedback -> ProjectId -> FixId -> IssueId -> CodeMappingId -> Revision -> UUIDId "guest_image" -> Eff es (Maybe FixId)
createRevision feedback pid fid issue mapping base image =
  Hasql.interpOne
    [HI.sql|INSERT INTO projects.issue_fix_runs (id, project_id, issue_id, setup, billing_provider, customer_id)
    SELECT #{fid}, p.id, i.id, jsonb_build_object('mappingId', m.id, 'credentialId', c.id, 'installationId', c.installation_id, 'owner', m.owner, 'repo', m.repo,
      'service', i.service, 'base', #{base}, 'imageBuildId', #{image}) || coalesce(#{fmap (Aeson . AE.object . pure . ("feedback" AE..=)) feedback}::jsonb, '{}'::jsonb), p.billing_provider, p.customer_id
    FROM projects.projects p JOIN apis.issues i ON i.project_id = p.id
    JOIN projects.code_mappings m ON m.project_id = p.id AND ^{serviceMapped}
    JOIN projects.git_credentials c ON c.id = m.credential_id AND c.project_id = p.id
    WHERE p.id = #{pid} AND p.deleted_at IS NULL AND i.id = #{issue} AND i.archived_at IS NULL
      AND m.id = #{mapping} AND ^{appCredential}
    ON CONFLICT (id) DO UPDATE SET id = EXCLUDED.id
      WHERE issue_fix_runs.project_id = EXCLUDED.project_id AND issue_fix_runs.issue_id = EXCLUDED.issue_id
        AND issue_fix_runs.setup = EXCLUDED.setup
    RETURNING id|]


data Signal = Signal {id :: IssueId, mapping :: CodeMappingId, service :: Text, environment :: Maybe Text, at :: UTCTime, kind :: Issues.IssueType, target :: Maybe Text, covered :: Bool, priority :: Int64}
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


data SignalEvent = SignalEvent {key :: Text, trace :: Text, id :: Text, spanId :: Maybe Text, parent :: Maybe Text, method :: Maybe Text, status :: Maybe Int32}
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


-- Different bugs can recur on every request. Match the same event, or nested
-- server spans reporting the same HTTP failure, never a shared trace alone.
sameFailure :: SignalEvent -> SignalEvent -> Bool
sameFailure a b
  | not (T.null a.id) && a.id == b.id = True
  | Just status <- a.status
  , status >= 400
  , status <= 599
  , a.status == b.status
  , Just method <- a.method
  , not (T.null method)
  , a.method == b.method =
      childOf a b || childOf b a
  | otherwise = False
  where
    childOf x y = maybe False (\sid -> not (T.null sid) && sid /= "0000000000000000" && x.parent == Just sid) y.spanId


-- | Prefer untried issues with a usable mapping. Leave an hour for triage and
-- back off 23, 46, then 92 hours between attempts within the first week.
autofixCandidates :: (DB es, Labeled "timefusion" Hasql.Hasql :> es, Log.Log :> es, Time :> es) => ProjectId -> Int -> Eff es [(IssueId, CodeMappingId)]
autofixCandidates pid n = do
  now <- Time.currentTime
  let severities = [minBound .. maxBound] :: [Issues.IssueSeverity]
      since = addUTCTime (-nominalDay) now
  ranked <-
    Hasql.interp @[Signal]
      [HI.sql|WITH ranked AS (
    SELECT i.id, mapping.id AS mapping, i.service, i.environment, i.created_at, i.issue_type,
      CASE WHEN ep.merge_override IS NOT TRUE AND lp.merge_override IS NOT TRUE THEN i.target_hash END, tried.covered,
      row_number() OVER (PARTITION BY tried.covered ORDER BY tried.n, array_position(#{severities}::text[], i.severity),
      greatest(ep.users_count, i.affected_clients) DESC NULLS LAST,
      coalesce(logs.events, (SELECT sum(event_count) FROM apis.error_hourly_stats
        WHERE project_id = i.project_id AND error_id = ep.id AND hour_bucket > #{since} AND hour_bucket <= #{now}), i.affected_requests) DESC NULLS LAST,
      i.created_at DESC, i.id) AS priority
    FROM apis.issues i
    CROSS JOIN LATERAL (
      SELECT m.id FROM projects.code_mappings m
      JOIN projects.git_credentials c ON c.id = m.credential_id AND c.project_id = i.project_id
      WHERE m.project_id = i.project_id AND ^{serviceMapped} AND ^{appCredential}
      ORDER BY m.service IS NULL, length(m.path_prefix) DESC, m.id LIMIT 1
    ) mapping
    LEFT JOIN apis.error_patterns ep ON i.issue_type = ^{enumLit Issues.RuntimeException}
      AND ep.project_id = i.project_id AND ep.hash = i.target_hash
    LEFT JOIN apis.log_patterns lp ON i.issue_type IN (^{enumLit Issues.LogPattern}, ^{enumLit Issues.LogPatternRateChange})
      AND lp.project_id = i.project_id AND lp.pattern_hash = i.target_hash AND lp.source_field = i.issue_data->>'source_field'
    LEFT JOIN (
      SELECT pattern_hash, sum(event_count) AS events FROM apis.log_pattern_hourly_stats
      WHERE project_id = #{pid} AND hour_bucket > #{since} AND hour_bucket <= #{now} GROUP BY pattern_hash
    ) logs ON i.issue_type IN (^{enumLit Issues.LogPattern}, ^{enumLit Issues.LogPatternRateChange}) AND logs.pattern_hash = i.target_hash
    CROSS JOIN LATERAL (
      SELECT count(*) AS n, max(j.created_at) AS last,
        bool_or(j.finished_at IS NULL) IS TRUE
          OR coalesce(max(j.created_at) FILTER (WHERE j.result IS NOT NULL OR j.blocked->>'duplicateOf' IS NOT NULL) >= coalesce(max(p.recurred_at), '-infinity'), false) AS covered,
        max(p.recurred_at) AS recurred
      FROM projects.issue_fix_runs f JOIN projects.issue_fix_jobs j ON j.run_id = f.id
      LEFT JOIN projects.issue_fix_publications p ON p.run_id = f.id
      WHERE f.issue_id = i.id
    ) tried
    WHERE i.project_id = #{pid} AND i.archived_at IS NULL AND i.spam_at IS NULL AND i.issue_type <> 'api_change'
      AND greatest(i.created_at, tried.recurred) >= #{addUTCTime (-7 * nominalDay) now} AND i.created_at <= #{addUTCTime (-3600) now}
      AND (tried.recurred IS NULL OR i.acknowledged_at IS NULL)
      AND (tried.covered OR tried.n = 0 OR tried.recurred > tried.last OR tried.last < #{now}::timestamptz - make_interval(hours => (23 * 2 ^ (least(tried.n, 3) - 1))::int))
    ) SELECT * FROM ranked WHERE priority <= CASE WHEN covered THEN 64 ELSE #{4 * n} END |]
  let scope s = (s.mapping, s.service, s.environment)
      nearby x y = scope x == scope y && diffUTCTime y.at x.at <= 600
      batches = NE.groupBy nearby $ sortOn (\s -> (scope s, s.at)) ranked
  states <- if all (.covered) ranked then pure mempty else Issues.mergeStates pid ranked
  selected <- concat <$> traverse (distinctIssues states) batches
  pure [(s.id, s.mapping) | s <- take n $ sortOn (.priority) selected]
  where
    -- Group only for this sweep. One matching trace or a truncated sample cannot
    -- establish a recurring failure. Do not copy trace IDs into application state.
    distinctIssues states batch@(anchor :| _) = do
      let key s
            | Map.lookup s.id states == Just Issues.IEUnmerged = Nothing
            | otherwise = (<>) <$> Issues.hashPrefix s.kind <*> s.target
          keys = mapMaybe key $ toList batch
          ordered = sortOn (\s -> (not s.covered, s.priority)) $ toList batch
      rows <-
        if length keys < 2 || all (.covered) batch
          then pure []
          else do
            result <-
              try @Hasql.HasqlException
                $ Hasql.boundTimefusion 10000
                $ Hasql.interpTimefusion @[SignalEvent]
                  [HI.sql|SELECT DISTINCT h, context___trace_id, id, context___span_id, parent_id, method, status FROM (
            SELECT unnest(hashes) AS h, context___trace_id, id, context___span_id, parent_id,
              CASE WHEN kind = 'server' THEN attributes___http___request___method END AS method,
              attributes___http___response___status_code AS status FROM otel_logs_and_spans
            WHERE project_id = #{pid.toText} AND resource___service___name = #{anchor.service}
              AND coalesce(resource___deployment___environment___name, '') = #{fromMaybe "" anchor.environment}
              AND timestamp BETWEEN #{addUTCTime (-600) anchor.at} AND #{addUTCTime 1200 anchor.at}
              AND context___trace_id <> '' AND context___trace_id <> '00000000000000000000000000000000'
          ) evidence WHERE h = ANY(#{V.fromList keys}::text[]) LIMIT 1025|]
            case result of
              Left _ -> [] <$ Log.logWarn "Autofix trace comparison unavailable" (pid, anchor.id)
              Right pairs | length pairs > 1024 -> [] <$ Log.logInfo "Autofix trace comparison exceeded its sample limit" (pid, anchor.id)
              Right pairs -> pure pairs
      let traces = Map.fromListWith (Map.unionWith (<>)) [(e.key, one (e.trace, [e])) | e <- rows]
          sample s = maybeToMonoid $ key s >>= (`Map.lookup` traces)
          coveredBy events others = all (\e -> any (sameFailure e) others) events
          related x y = Map.size x >= 2 && Map.size y <= 4 * Map.size x && Map.isSubmapOfBy coveredBy x y
          admit kept s = case find (related (sample s) . sample) kept of
            Just prior | not s.covered -> kept <$ Log.logInfo "Autofix deferred a related issue" (pid, s.id, prior.id)
            _ -> pure (s : kept)
      filter (not . (.covered)) <$> foldlM admit [] ordered


getRun :: DB es => ProjectId -> FixId -> Eff es (Either Failure (Maybe (Run Progress)))
getRun pid fid = do
  row <-
    Hasql.interpOne @(Run (V.Vector Step))
      [HI.sql|SELECT id, project_id, issue_id, setup, billing_provider, customer_id, version,
    ARRAY(SELECT step FROM projects.issue_fix_steps WHERE run_id = r.id ORDER BY version)
    FROM projects.issue_fix_runs r WHERE project_id = #{pid} AND id = #{fid}|]
  pure $ forM row \run -> do
    unless (run.version == fromIntegral (V.length run.progress)) $ Left InvalidHistory
    traverse (V.foldM (advance run.setup) Collecting) run


recordStep :: DB es => ProjectId -> FixId -> Int64 -> StepId -> Step -> Eff es (Either Failure (Run Progress))
recordStep = recordStepWith ProjectScope


recordJobStep :: DB es => Lease -> Int64 -> StepId -> Step -> Eff es (Either Failure (Run Progress))
recordJobStep (Lease pid fid owner) = recordStepWith (JobScope owner) pid fid


data StepScope = ProjectScope | JobScope (UUIDId "fix_lease")


recordStepWith :: DB es => StepScope -> ProjectId -> FixId -> Int64 -> StepId -> Step -> Eff es (Either Failure (Run Progress))
recordStepWith scope pid fid expected sid step = do
  let owner = case scope of ProjectScope -> Nothing; JobScope token -> Just token
      execution = case step of Observe check -> Just check.id.toText; (RestartReproduction; ProposeCandidate{}) -> Nothing
  previous <-
    Hasql.interp @[(FixId, Step)]
      [HI.sql|SELECT s.run_id, s.step FROM projects.issue_fix_steps s
    JOIN projects.issue_fix_runs r ON r.id = s.run_id WHERE r.project_id = #{pid}
      AND (s.id = #{sid} OR (s.step->>'tag' = 'Observe' AND s.step->'contents'->>'id' = #{execution}))|]
  loaded <- getRun pid fid
  case loaded >>= maybeToRight Unavailable of
    Left err -> pure $ Left err
    Right run -> case previous of
      stored@(_ : _) -> pure $ if all (\(storedRun, storedStep) -> storedRun == fid && AE.toJSON storedStep == AE.toJSON step) stored then Right run else Left StepConflict
      [] | run.version /= expected -> pure $ Left StaleVersion
      [] -> case advance run.setup run.progress step of
        Left err -> pure $ Left err
        Right _ -> do
          saved <-
            Hasql.interpOne @Bool
              [HI.sql|WITH leased AS (
              SELECT j.run_id FROM projects.issue_fix_jobs j JOIN projects.issue_fix_run_access a ON a.run_id = j.run_id AND a.user_id = j.requested_by
              WHERE j.run_id = #{fid} AND a.project_id = #{pid} AND j.lease_owner = #{owner} AND j.lease_until > now() AND j.result IS NULL
              FOR UPDATE OF j
            ), eligible AS (
              SELECT r.id FROM projects.issue_fix_runs r JOIN projects.projects p ON p.id = r.project_id
              JOIN apis.issues i ON i.id = r.issue_id AND i.project_id = p.id
              JOIN projects.code_mappings m ON m.id = (r.setup->>'mappingId')::uuid AND m.project_id = p.id
              JOIN projects.git_credentials c ON c.id = m.credential_id AND c.project_id = p.id
              WHERE r.id = #{fid} AND r.project_id = #{pid} AND r.version = #{expected} AND p.deleted_at IS NULL
                AND ((#{owner} IS NULL AND NOT EXISTS (SELECT 1 FROM projects.issue_fix_jobs j WHERE j.run_id = r.id)) OR r.id IN (SELECT run_id FROM leased))
                AND i.archived_at IS NULL AND i.service = r.setup->>'service' AND ^{serviceMapped}
                AND m.owner = r.setup->>'owner' AND m.repo = r.setup->>'repo'
                AND c.id = (r.setup->>'credentialId')::uuid AND c.installation_id = (r.setup->>'installationId')::bigint
                AND ^{appCredential}
              FOR UPDATE OF r
            ), inserted AS (
              INSERT INTO projects.issue_fix_steps (id, run_id, version, step)
              SELECT #{sid}, id, #{expected} + 1, #{Aeson step} FROM eligible
              ON CONFLICT DO NOTHING RETURNING run_id
            ) UPDATE projects.issue_fix_runs SET version = version + 1
              WHERE id IN (SELECT run_id FROM inserted) RETURNING TRUE|]
          if saved == Just True then fmap (>>= maybeToRight Unavailable) (getRun pid fid) else pure $ Left StepConflict


-- | The member who queued a fix; publication acts with their access.
jobOwner :: DB es => ProjectId -> FixId -> Eff es (Maybe Projects.UserId)
jobOwner pid fid = Hasql.interpOne [HI.sql|SELECT j.requested_by FROM projects.issue_fix_jobs j JOIN projects.issue_fix_runs r ON r.id = j.run_id WHERE r.project_id = #{pid} AND j.run_id = #{fid}|]


preparationSetup :: DB es => ProjectId -> FixId -> Eff es (Maybe Setup)
preparationSetup pid fid = Hasql.interpOneJson [HI.sql|SELECT setup FROM (^{liveFixes}) f WHERE id = #{fid} AND project_id = #{pid}|]


preparationDelay :: ProjectId -> FixId -> HI.Sql
preparationDelay pid fid =
  [HI.sql|(SELECT min(b.delay) FROM projects.issue_fix_runs f JOIN (^{pendingBuilds}) b
    ON (b.project, b.owner, b.repo, b.base) = (f.project_id::text, f.setup->>'owner', f.setup->>'repo', f.setup->>'base')
      AND (b.image IS NULL OR b.image = f.setup->>'imageBuildId')
    WHERE f.id = #{fid} AND f.project_id = #{pid})|]


queueJob :: DB es => ProjectId -> Projects.UserId -> FixId -> Eff es Bool
queueJob pid uid fid = Hasql.transaction TxS.ReadCommitted TxS.Write do
  HI.OneColumn subjectM <-
    Hasql.oneTx @(HI.OneColumn (Maybe Text))
      [HI.sql|SELECT (SELECT issue.title FROM projects.issue_fix_runs fix
      JOIN projects.issue_fix_run_access allowed ON allowed.run_id = fix.id
      JOIN apis.issues issue ON issue.id = fix.issue_id AND issue.project_id = fix.project_id
      WHERE fix.id = #{fid} AND allowed.project_id = #{pid} AND allowed.user_id = #{uid} FOR UPDATE OF fix)|]
  case subjectM of
    Nothing -> pure False
    Just subject -> do
      HI.OneColumn previous <-
        Hasql.oneTx @(HI.OneColumn (Maybe Projects.UserId))
          [HI.sql|SELECT (SELECT requested_by FROM projects.issue_fix_jobs WHERE run_id = #{fid})|]
      case previous of
        Just owner -> pure $ owner == uid
        Nothing -> do
          (identifier, conversation) <- Hasql.oneTx @(UUIDId "ai_routine_run", UUIDId "conversation") [HI.sql|SELECT gen_random_uuid(), gen_random_uuid()|]
          let title = truncateText 99 $ "Fix: " <> subject
              input = "Fix reported issue: " <> subject
          Hasql.executeTx
            [HI.sql|INSERT INTO apis.ai_conversations (project_id, conversation_id, conversation_type, title, context)
            VALUES (#{pid}, #{conversation}, #{Issues.CTWeb}, #{title}, '{}'::jsonb)|]
          Hasql.executeTx
            [HI.sql|INSERT INTO apis.ai_routine_runs
            (id, root_run_id, project_id, conversation_id, requested_by, input, policy, source, scheduled_at, started_at, status, permission_ceiling)
            VALUES (#{identifier}, #{identifier}, #{pid}, #{conversation}, #{uid}, #{input}, #{Issues.Autonomous}, #{Issues.FixRun fid}, now(), now(), 'running', #{ProjectMembers.PAdmin})|]
          Hasql.executeTx [HI.sql|INSERT INTO projects.issue_fix_jobs (run_id, requested_by, agent_run_id) VALUES (#{fid}, #{uid}, #{identifier})|]
          -- Different issues can be admitted simultaneously on the same base.
          void $ Hasql.queryTx @[Text] [HI.sql|SELECT pg_advisory_xact_lock(hashtextextended('workspace:' || #{pid.toText}, 0))::text|]
          Hasql.executeTx
            [HI.sql|INSERT INTO background_jobs_long (run_at, status, payload)
              SELECT now(), 'queued', #{HI.AsJsonb $ Jobs.PrepareFixWorkspace pid fid} WHERE ^{preparationDelay pid fid} IS NULL
              UNION ALL SELECT now(), 'queued', #{HI.AsJsonb $ Jobs.FixIssue pid fid}|]
          pure True


-- $setup
-- >>> import Data.Aeson.Types qualified as AET


-- | Only a successful claim constructs authority to mutate this job.
--
-- >>> AET.parseEither (AE.genericParseJSON AE.defaultOptions :: AE.Value -> AET.Parser Lease) AE.Null
-- ...
-- ...No instance for...Generic Lease...
-- ...
-- >>> HI.decodeRow @Lease `seq` ()
-- ...
-- ...No instance for...DecodeRow Lease...
-- ...
data Lease = Lease ProjectId FixId (UUIDId "fix_lease")
  deriving stock (Show)


claimJob :: DB es => ProjectId -> FixId -> Eff es (Maybe Lease)
claimJob pid fid = Hasql.transaction TxS.ReadCommitted TxS.Write do
  Issues.retireFixRunTx pid fid
  leased <-
    map (\(project, identifier, owner) -> Lease project identifier owner)
      <$> Hasql.queryTx @[(ProjectId, FixId, UUIDId "fix_lease")]
        [HI.sql|UPDATE projects.issue_fix_jobs job SET lease_owner = gen_random_uuid(), lease_until = now() + make_interval(secs => #{fromIntegral @Int @Int32 (Agent.fixSeconds + 300)}), failure = NULL, finished_at = NULL
      FROM projects.issue_fix_run_access allowed, apis.ai_routine_runs run
      WHERE job.run_id = #{fid} AND allowed.run_id = job.run_id AND allowed.project_id = #{pid} AND allowed.user_id = job.requested_by
        AND run.id = job.agent_run_id AND run.status IN ('running', 'failed', 'timed_out') AND run.policy_limit = #{Issues.Autonomous}
        AND EXISTS (SELECT 1 FROM apis.ai_conversations conversation WHERE conversation.project_id = run.project_id AND conversation.conversation_id = run.conversation_id)
        AND job.result IS NULL AND job.blocked IS NULL AND (job.lease_until IS NULL OR job.lease_until < now())
      RETURNING allowed.project_id, job.run_id, job.lease_owner|]
  for_ leased $ \(Lease _ _ owner) ->
    Hasql.executeTx
      [HI.sql|UPDATE apis.ai_routine_runs run SET status = 'running', started_at = clock_timestamp(), finished_at = NULL, error = NULL
      FROM projects.issue_fix_jobs job WHERE job.agent_run_id = run.id AND job.run_id = #{fid} AND job.lease_owner = #{owner}|]
  pure $ listToMaybe leased


agentRunContext :: DB es => Lease -> Eff es (Maybe Issues.RunContext)
agentRunContext (Lease pid fid owner) = do
  identifier <- Hasql.interpOne @(UUIDId "ai_routine_run") [HI.sql|SELECT agent_run_id FROM projects.issue_fix_jobs WHERE run_id = #{fid} AND lease_owner = #{owner}|]
  maybe (pure Nothing) (\run -> Issues.runContextFor pid $ Issues.FixClaim fid run owner) identifier


currentJob :: (DB es, Time :> es) => Lease -> Eff es Bool
currentJob lease@(Lease _ fid owner) = do
  active <-
    fromMaybe False
      <$> Hasql.interpOne @Bool
        [HI.sql|SELECT EXISTS (SELECT 1 FROM projects.issue_fix_jobs
    WHERE run_id = #{fid} AND lease_owner = #{owner} AND lease_until > now() AND result IS NULL)|]
  if not active
    then pure False
    else
      agentRunContext lease >>= \case
        Nothing -> pure False
        Just context ->
          Issues.runContextAuthority context >>= \case
            Just _ -> pure True
            Nothing -> Issues.completeRun context (Issues.CancelledResult Nothing) $> False


releaseJob :: DB es => Lease -> Eff es ()
releaseJob (Lease _ fid owner) =
  Hasql.interpExecute_
    [HI.sql| UPDATE projects.issue_fix_jobs SET lease_owner = NULL, lease_until = NULL WHERE run_id = #{fid} AND lease_owner = #{owner} |]


failJob :: (DB es, Time :> es) => Lease -> Text -> Eff es ()
failJob lease@(Lease _ fid owner) message = do
  now <- Time.currentTime
  context <- agentRunContext lease
  Hasql.transaction TxS.ReadCommitted TxS.Write do
    Hasql.executeTx
      [HI.sql|UPDATE projects.issue_fix_jobs SET failure = #{message}, finished_at = now()
      WHERE run_id = #{fid} AND lease_owner = #{owner} AND result IS NULL|]
    for_ context $ \run -> void $ Issues.completeRunTx now Nothing run $ Issues.FailedResult $ Issues.RunFailure message Issues.RunOnly


-- | A blocked run is terminal: its findings answer the run's conversation and no claim reopens it.
blockJob :: (DB es, Time :> es) => Lease -> FixBlocker -> Eff es Bool
blockJob lease@(Lease _ fid owner) blocked = do
  now <- Time.currentTime
  context <- agentRunContext lease
  Hasql.transaction TxS.ReadCommitted TxS.Write case context of
    Nothing -> pure False
    Just authority ->
      Issues.completeRunTx now Nothing authority (Issues.CompletedResult Issues.ResultNoFindings Issues.PublishAnswer $ Issues.reportAnswer ("**Root cause:** " <> blocked.rootCause <> "\n\n**Not fixed:** " <> blocked.blocker) Nothing) >>= \case
        Issues.RunCompleted Issues.CompletedNoFindings _ -> do
          saved <-
            Hasql.oneTx @Bool
              [HI.sql| WITH blocked AS (UPDATE projects.issue_fix_jobs SET blocked = #{Aeson blocked}, failure = NULL, finished_at = now()
              WHERE run_id = #{fid} AND lease_owner = #{owner} AND lease_until > now() AND result IS NULL RETURNING 1) SELECT EXISTS (SELECT 1 FROM blocked) |]
          unless saved Tx.condemn
          pure saved
        (Issues.CompletionRejected; Issues.RunCompleted{}) -> pure False


completedResult :: DB es => ProjectId -> FixId -> Eff es (Maybe Agent.FixResult)
completedResult pid fid =
  Hasql.interpOneJson
    [HI.sql| SELECT j.result FROM projects.issue_fix_jobs j JOIN projects.issue_fix_runs r ON r.id = j.run_id
    WHERE r.project_id = #{pid} AND r.id = #{fid} AND j.result IS NOT NULL |]


completedExplanation :: DB es => ProjectId -> FixId -> Eff es (Maybe Agent.Explanation)
completedExplanation pid fid =
  Hasql.interpOneJson
    [HI.sql| SELECT j.explanation FROM projects.issue_fix_jobs j JOIN projects.issue_fix_runs r ON r.id = j.run_id
    WHERE r.project_id = #{pid} AND r.id = #{fid} AND j.explanation IS NOT NULL AND j.media_retained_at IS NOT NULL |]


-- Only current authorized reads of a completed, retained result issue this proof.
data CompletedFix = CompletedFix Agent.ArtifactRequest Agent.Explanation (Maybe Feedback)


completedFeedback :: CompletedFix -> Maybe Feedback
completedFeedback (CompletedFix _ _ feedback) = feedback


completedFixContents :: CompletedFix -> (Agent.ArtifactRequest, Agent.Explanation)
completedFixContents (CompletedFix artifacts explanation _) = (artifacts, explanation)


publicationForUser :: DB es => ProjectId -> FixId -> Projects.UserId -> Eff es (Maybe CompletedFix)
publicationForUser pid fid user = do
  saved <- mediaFor pid fid user
  case saved of
    Nothing -> pure Nothing
    Just (result, explanation) -> do
      approved <-
        Hasql.interpOne @Bool
          [HI.sql| SELECT EXISTS (SELECT 1 FROM projects.issue_fix_jobs j JOIN projects.pr_review_attempts t ON t.id = j.review_attempt_id
          WHERE j.run_id = #{fid} AND t.fix_run_id = j.run_id AND t.project_id = #{pid}
            AND j.review_rationale IS NOT NULL AND j.verified_result = #{Aeson result} AND j.result = #{Aeson result}) |]
      current <- getRun pid fid
      pure $ case current of
        Right (Just run) | approved == Just True && validExplanation result explanation -> do
          artifacts <- artifactRequest ("https://github.com/" <> run.setup.owner <> "/" <> run.setup.repo <> ".git") run result
          guard $ explanation.benchmark == measuredSpeedup artifacts.baseline.runtime artifacts.candidate.runtime
          pure $ CompletedFix artifacts explanation run.setup.feedback
        _ -> Nothing


-- | The issue a fix's pull request names, with the impact the issue page shows.
fixedIssue :: DB es => ProjectId -> IssueId -> Eff es (Maybe Artifacts.FixedIssue)
fixedIssue pid iid = fmap (\issue -> Artifacts.FixedIssue issue.title (show issue.severity) issue.service issue.affectedRequests (zonedTimeToUTC issue.createdAt)) <$> Issues.selectIssueById pid iid


-- | Keep the verified revision distinct from the current state of its PR.
data PullOutcome = DraftPR | ReadyPR | ClosedPR | MergedPR Revision Deployment
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)
  deriving (HI.DecodeValue) via Aeson PullOutcome


data Deployment = AwaitingDeployment | DeploymentUnavailable | Deployed Revision UTCTime Recovery
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Recovery = SampleUnavailable | NoSample | Unversioned Int64 Int64 | Watching Int64 | Quiet Int64 | Recurred Int64 | Measured MetricWindow MetricWindow
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data MetricWindow = MetricWindow {traces :: Int64, p95Ms :: Double, callsPerTrace :: Double}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON, HI.DecodeRow)


data Published = Published {id :: FixId, owner :: Text, repo :: Text, number :: Int, changedHead :: Maybe Text, checkedAt :: Maybe UTCTime, checkFailed :: Bool, outcome :: Maybe PullOutcome}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


publications :: DB es => ProjectId -> Projects.UserId -> [FixId] -> Eff es [Published]
publications _ _ [] = pure []
publications pid user ids =
  Hasql.interp
    [HI.sql|SELECT p.run_id, f.setup->>'owner', f.setup->>'repo', p.number::bigint, p.changed_head, p.checked_at, p.check_failed, p.outcome
      FROM projects.issue_fix_publications p JOIN projects.issue_fix_runs f ON f.id = p.run_id
      JOIN projects.issue_fix_run_access a ON a.run_id = p.run_id
      WHERE a.project_id = #{pid} AND a.user_id = #{user} AND p.run_id = ANY(#{V.fromList ids})|]


-- A confirmed GitHub receipt survives failure of the separate proof request.
recordPublication :: DB es => ProjectId -> FixId -> Publication.Receipt -> Eff es Bool
recordPublication _ _ receipt | receipt.number == 0 || receipt.number > fromIntegral (maxBound @Int32) = pure False
recordPublication pid fid receipt =
  let initial = if receipt.state == Publication.Open then Just (if receipt.draft then DraftPR else ReadyPR) else Nothing
   in Hasql.interpScalar
        [HI.sql|WITH saved AS (
          INSERT INTO projects.issue_fix_publications (run_id, number, outcome)
          SELECT j.run_id, #{fromIntegral @Word64 @Int32 receipt.number}, #{Aeson <$> initial}::jsonb
          FROM projects.issue_fix_jobs j JOIN projects.issue_fix_run_access a ON a.run_id = j.run_id AND a.user_id = j.requested_by
          WHERE a.project_id = #{pid} AND j.run_id = #{fid} AND j.result->>'head' = #{receipt.head}
          ON CONFLICT (run_id) DO UPDATE SET number = EXCLUDED.number
            WHERE issue_fix_publications.number = EXCLUDED.number
          RETURNING run_id)
          SELECT EXISTS (SELECT 1 FROM saved)|]


data TrackedFix = TrackedFix {id :: FixId, setup :: Setup, revision :: Aeson Revision, number :: Int, kind :: Issues.IssueType, target :: Text, environment :: Maybe Text, createdAt :: UTCTime, checkedAt :: Maybe UTCTime, sampledAt :: Maybe UTCTime, previous :: Maybe PullOutcome, performance :: Maybe (Aeson AE.Value)}
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


-- A maintainer's in-flight revision takes precedence over an automatic retry.
draftAvailable :: DB es => ProjectId -> IssueId -> FixId -> Eff es Bool
draftAvailable pid issue next =
  Hasql.interpScalar
    [HI.sql|SELECT NOT EXISTS (
      SELECT 1 FROM projects.issue_fix_runs f JOIN projects.issue_fix_jobs j ON j.run_id = f.id
      WHERE f.project_id = #{pid} AND f.issue_id = #{issue} AND (f.id = #{next} OR j.finished_at IS NULL))|]


acceptedRevisions :: DB es => ProjectId -> CodeMappingId -> Eff es [(Aeson Revision, Aeson Revision)]
acceptedRevisions pid mapping =
  Hasql.interp
    [HI.sql|SELECT f.setup->'base', j.result->'head'
      FROM projects.issue_fix_publications p JOIN projects.issue_fix_jobs j ON j.run_id = p.run_id
      JOIN projects.issue_fix_runs f ON f.id = j.run_id
      JOIN projects.issue_fix_run_access a ON a.run_id = j.run_id AND a.user_id = j.requested_by
      WHERE a.project_id = #{pid} AND (f.setup->>'mappingId')::uuid = #{mapping} AND p.outcome->>'tag' = 'MergedPR'
        AND NOT p.check_failed AND p.changed_head IS NULL AND p.recurred_at IS NULL
      ORDER BY p.recorded_at DESC, f.id LIMIT 2|]


duePublications :: (DB es, Time :> es) => ProjectId -> Eff es [TrackedFix]
duePublications pid = do
  now <- Time.currentTime
  Hasql.interp
    [HI.sql|SELECT f.id, f.setup, j.result->'head', p.number::bigint, i.issue_type, i.target_hash, i.environment, i.created_at, p.checked_at, p.sampled_at, p.outcome,
        CASE WHEN i.issue_type = ^{enumLit Issues.Performance} THEN i.issue_data END
      FROM projects.issue_fix_publications p JOIN projects.issue_fix_jobs j ON j.run_id = p.run_id
      JOIN projects.issue_fix_runs f ON f.id = p.run_id JOIN apis.issues i ON i.id = f.issue_id
      JOIN projects.issue_fix_run_access a ON a.run_id = j.run_id AND a.user_id = j.requested_by
      WHERE a.project_id = #{pid} AND p.check_after <= #{now}
      ORDER BY p.check_after, p.recorded_at DESC, p.run_id LIMIT 12|]


observePublication :: (DB es, Time :> es) => ProjectId -> TrackedFix -> Maybe (Revision, PullOutcome) -> Eff es ()
observePublication pid tracked sample = do
  now <- Time.currentTime
  let observed = snd <$> sample
      changed = do
        (headRevision, _) <- sample
        let Aeson verified = tracked.revision
        guard $ headRevision /= verified
        pure $ revisionText headRevision
      recurred = case observed of
        Just (MergedPR _ (Deployed _ _ Recurred{})) -> Just now
        _ -> Nothing
      sampled = case observed of
        Just (MergedPR _ (Deployed _ _ SampleUnavailable)) -> False
        Just (MergedPR _ Deployed{}) -> True
        _ -> False
      next = case observed of
        Just ClosedPR -> Just $ addUTCTime nominalDay now
        Just (MergedPR _ (Deployed _ _ Measured{})) -> Nothing
        Just (MergedPR _ (Deployed _ at _)) | isJust recurred || sampled && diffUTCTime now at > 7 * nominalDay -> Nothing
        _ -> Just $ addUTCTime 3300 now
  Hasql.interpExecute_
    [HI.sql|UPDATE projects.issue_fix_publications p SET checked_at = #{now}, check_failed = #{isNothing observed},
      changed_head = CASE WHEN #{isNothing observed} THEN p.changed_head ELSE #{changed} END,
      sampled_at = CASE WHEN #{sampled} THEN #{now} ELSE p.sampled_at END,
      recurred_at = coalesce(p.recurred_at, #{recurred}::timestamptz), outcome = coalesce(#{Aeson <$> observed}::jsonb, p.outcome), check_after = #{next}
      FROM projects.issue_fix_jobs j JOIN projects.issue_fix_run_access a ON a.run_id = j.run_id AND a.user_id = j.requested_by
      WHERE p.run_id = #{tracked.id} AND j.run_id = p.run_id AND a.project_id = #{pid}
        AND p.checked_at IS NOT DISTINCT FROM #{tracked.checkedAt}::timestamptz|]


-- CapRover labels stdout by its Swarm service. Only pair app spans with a
-- log in the mapped service, project and trace.
traceServices :: Text -> HI.Sql
traceServices service = case T.stripPrefix "srv-captain--" service of
  Just app | not (T.null app) -> [HI.sql|resource___service___name IN (#{service}, #{app})|]
  _ -> [HI.sql|resource___service___name = #{service}|]


incidentWindow :: ProjectId -> Text -> Maybe Text -> UTCTime -> HI.Sql
incidentWindow pid service environment at =
  [HI.sql| project_id = #{pid.toText} AND ^{traceServices service}
    AND ^{scope}
    AND timestamp BETWEEN #{addUTCTime (-600) at} AND #{addUTCTime 600 at}
    AND context___trace_id <> '' AND context___trace_id <> '00000000000000000000000000000000' |]
  where
    scope = case T.toLower $ fromMaybe "" environment of
      "" -> [HI.sql|coalesce(^{traceEnvironment}, 'prod') IN ('prod','production')|]
      env | env `elem` ["prod", "production"] -> [HI.sql|^{traceEnvironment} IN ('prod','production')|]
      env -> [HI.sql|^{traceEnvironment} = #{env}|]


data TraceStep = TraceStep {spanId :: Maybe Text, parent :: Maybe Text, at :: UTCTime, kind :: Text, method :: Maybe Text, status :: Maybe Int32, operation :: Maybe Text, elapsed :: Maybe Int64, matched :: Bool}
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


data PerformanceOperation = PerformanceOperation {predicate :: HI.Sql, duration :: HI.Sql}


performanceOperation :: Issues.PerformanceData -> Maybe PerformanceOperation
performanceOperation metric = case metric.kind of
  Issues.PKSlowEndpoint -> spanTime [HI.sql|kind = 'server' AND concat(attributes___http___request___method, ' ', attributes___http___route) = #{metric.query}|]
  Issues.PKExcessiveRetries -> spanTime [HI.sql|kind = 'client' AND md5(name) = #{metric.query}|]
  Issues.PKRepeatedWork -> spanTime [HI.sql|kind = 'internal' AND md5(name) = #{metric.query}|]
  (Issues.PKNPlusOne; Issues.PKSlowQuery) -> do
    key <- metric.operationKey
    pure $ PerformanceOperation [HI.sql|attributes___db___query___text <> '' AND md5(^{normalizedQuery}) = #{key}|] queryExecutionNs
  where
    spanTime predicate = Just $ PerformanceOperation predicate [HI.sql|duration|]


incidentSignal :: Issues.Issue -> Maybe (UTCTime, HI.Sql)
incidentSignal issue
  | Just prefix <- Issues.hashPrefix issue.issueType
  , not (T.null prefix) =
      Just (zonedTimeToUTC issue.createdAt, [HI.sql|#{prefix <> issue.targetHash}::text = ANY(hashes)|])
  | issue.issueType == Issues.Performance
  , Just (Issues.PerformanceP metric) <- Issues.issuePayload issue = do
      let operation = maybe [HI.sql|timestamp >= #{metric.observedAt} AND timestamp < #{addUTCTime 0.000001 metric.observedAt} AND attributes___db___operation___name <> ''|] (.predicate) $ performanceOperation metric
      pure (metric.observedAt, [HI.sql|context___trace_id = #{metric.traceId} AND ^{operation}|])
  | otherwise = Nothing


-- The model gets a synthetic timeline. Keep span identifiers local to the join
-- and never read paths, headers, statements, log bodies or attribute maps.
failureTrace :: (Labeled "timefusion" Hasql.Hasql :> es, Log.Log :> es) => Issues.Issue -> Eff es [AE.Value]
failureTrace issue
  | Just service <- issue.service
  , Just (at, signal) <- incidentSignal issue = do
      let scope = incidentWindow issue.projectId service issue.environment at
          match = [HI.sql|resource___service___name = #{service} AND coalesce(^{signal},false)|]
      sampled <-
        try @Hasql.HasqlException
          $ Hasql.boundTimefusion 10000
          $ Hasql.interpTimefusion @[TraceStep]
            [HI.sql| SELECT context___span_id, parent_id, timestamp,
        CASE WHEN kind IN ('server','client','internal','producer','consumer') THEN kind ELSE 'event' END,
        CASE WHEN attributes___http___request___method IN ('GET','POST','PUT','PATCH','DELETE','HEAD','OPTIONS') THEN attributes___http___request___method END,
        CASE WHEN attributes___http___response___status_code BETWEEN 100 AND 599 THEN attributes___http___response___status_code END,
        CASE WHEN upper(attributes___db___operation___name) IN ('DELETE','INSERT','UPDATE','SELECT','BEGIN','COMMIT','ROLLBACK') THEN upper(attributes___db___operation___name) END,
        CASE WHEN duration >= 0 THEN cast(duration / 1000000 AS bigint) END, ^{match} AS matched
      FROM otel_logs_and_spans WHERE ^{scope} AND context___trace_id IN (
        SELECT context___trace_id FROM otel_logs_and_spans WHERE ^{scope} AND ^{match} ORDER BY timestamp LIMIT 1)
      ORDER BY matched DESC, timestamp LIMIT 32|]
      case sampled of
        Left _ -> [] <$ Log.logWarn "No trace sample available for fix" issue.id
        Right rows -> case sortOn (.at) rows of
          [] -> pure []
          ordered@(start : _) -> do
            let numbered = zip [1 :: Int ..] ordered
                ids = Map.fromList [(sid, n) | (n, step) <- numbered, step.kind /= "event", Just sid <- [step.spanId], not (T.null sid)]
            pure
              [ AE.object
                  [ "step" AE..= n
                  , "parent" AE..= (step.parent >>= (`Map.lookup` ids) >>= guarded (< n))
                  , "startMs" AE..= (floor (1000 * diffUTCTime step.at start.at) :: Int)
                  , "elapsedMs" AE..= step.elapsed
                  , "kind" AE..= step.kind
                  , "httpMethod" AE..= step.method
                  , "httpStatus" AE..= step.status
                  , "dbOperation" AE..= step.operation
                  , "failureSignal" AE..= step.matched
                  ]
              | (n, step) <- numbered
              ]
failureTrace _ = pure []


data Sample = Sample {version :: Maybe Text, at :: UTCTime, hits :: Int64, requests :: Int64, firstRequest :: Maybe UTCTime, lastRequest :: Maybe UTCTime}
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


productionRevision :: HI.Sql
productionRevision =
  [HI.sql|lower(coalesce(nullif(resource->'vcs'->'ref'->'head'->>'revision',''), nullif(resource->'vcs'->'repository'->'ref'->>'revision',''),
                        nullif(resource->'git'->'commit'->>'sha',''), nullif(resource___service___version,'')))|]


-- Two hours on the exact base before release versus the latest two hours
-- on a verified descendant. Missing operations are not zero-duration calls.
measureDeployment :: (Labeled "timefusion" Hasql.Hasql :> es, Log.Log :> es) => ProjectId -> TrackedFix -> PerformanceOperation -> UTCTime -> UTCTime -> Revision -> Eff es Recovery
measureDeployment pid tracked operation released now revision
  | diffUTCTime now released < 7200 = pure NoSample
  | otherwise = do
      result <-
        try @Hasql.HasqlException
          $ Hasql.boundTimefusion 10000
          $ Hasql.interpTimefusion @[MetricWindow]
            [HI.sql|WITH events AS (
              SELECT timestamp < #{released} AS prior, timestamp, context___trace_id AS tid, ^{productionRevision} AS version, ^{operation.duration} AS ns
              FROM otel_logs_and_spans
              WHERE project_id = #{pid.toText} AND resource___service___name = #{tracked.setup.service}
                AND ^{traceEnvironment} IN ('prod','production') AND ^{operation.predicate}
                AND context___trace_id <> '' AND context___trace_id <> '00000000000000000000000000000000'
                AND ((timestamp >= #{addUTCTime (-7200) released} AND timestamp < #{released})
                  OR (timestamp >= #{addUTCTime (-7200) now} AND timestamp <= #{now}))
            ), per_trace AS (
              SELECT prior, tid, min(timestamp) AS started, count(*) AS calls, sum(ns) / 1e6 AS ms
              FROM events GROUP BY prior, tid
              HAVING count(version) = count(*) AND min(ns) > 0 AND count(ns) = count(*)
                AND min(version) = max(version) AND min(version) = CASE WHEN prior THEN #{revisionText tracked.setup.base} ELSE #{revisionText revision} END
            )
            SELECT count(*)::bigint, approx_percentile_cont(ms,0.95)::double precision, avg(calls)::double precision
            FROM per_trace GROUP BY prior
            HAVING count(*) >= 100 AND max(started) >= min(started) + interval '1 hour' ORDER BY prior DESC|]
      case result of
        Right [baseline, candidate] -> pure $ Measured baseline candidate
        Right _ -> pure NoSample
        Left _ -> SampleUnavailable <$ Log.logWarn "Fix performance comparison unavailable" (pid, tracked.id)


-- Only a production revision confirms recovery. Keep unversioned activity
-- distinct even when GitHub recorded a successful deployment.
productionSample :: (Labeled "timefusion" Hasql.Hasql :> es, Log.Log :> es, Time :> es) => ProjectId -> TrackedFix -> UTCTime -> (Revision -> Eff es (Either Text Bool)) -> Eff es (Maybe (Revision, UTCTime), Recovery)
productionSample pid tracked released contains = do
  now <- Time.currentTime
  let production = guard $ maybe True ((`elem` ["prod", "production"]) . T.toLower) tracked.environment
      fingerprint = do
        production
        (<> tracked.target) <$> Issues.hashPrefix tracked.kind
      service = tracked.setup.service
      incident = incidentWindow pid tracked.setup.service tracked.environment tracked.createdAt
      -- A day of traffic timed out on every backfill. Overlap hourly checks
      -- by an hour, expanding only for gaps after the first successful sample.
      since = max released $ max (addUTCTime (-nominalDay) now) $ min (addUTCTime (-7200) now) $ fromMaybe now tracked.sampledAt
  result <-
    try @Hasql.HasqlException
      $ Hasql.boundTimefusion 10000
      $ Hasql.interpTimefusion @[Sample]
        [HI.sql|WITH traffic AS (
        SELECT timestamp, nullif(nullif(context___trace_id, ''), '00000000000000000000000000000000') AS tid,
          resource___service___name = #{service} AS mapped, kind, attributes___http___request___method AS method, attributes___http___route AS route,
          #{fingerprint}::text = ANY(hashes) AS matched,
          ^{productionRevision} AS version
        FROM otel_logs_and_spans WHERE project_id = #{pid.toText} AND ^{traceServices service}
          AND ^{traceEnvironment} IN ('prod','production')
          AND timestamp BETWEEN #{since} AND #{now}
      ), affected AS (
        SELECT DISTINCT attributes___http___request___method AS method, attributes___http___route AS route
        FROM otel_logs_and_spans WHERE ^{incident} AND kind IN ('server','internal') AND attributes___http___route <> ''
          AND context___trace_id IN (
          SELECT context___trace_id FROM otel_logs_and_spans WHERE ^{incident} AND resource___service___name = #{service}
            AND #{fingerprint}::text = ANY(hashes) LIMIT 64)
      ), traces AS (
        SELECT CASE WHEN min(version) = max(version) AND length(min(version)) IN (40,64) THEN min(version) END AS revision,
          min(s.timestamp) AS first_seen, max(s.timestamp) AS last_seen, count(*) FILTER (WHERE mapped AND matched) AS hits,
          min(s.timestamp) FILTER (WHERE a.route IS NOT NULL) AS first_request, max(s.timestamp) FILTER (WHERE a.route IS NOT NULL) AS last_request
        FROM traffic s LEFT JOIN affected a ON s.method = a.method AND s.route = a.route AND s.kind IN ('server','internal') AND s.tid IS NOT NULL
        WHERE mapped OR tid IS NOT NULL
        GROUP BY s.tid, CASE WHEN s.tid IS NULL THEN version END HAVING bool_or(mapped)
      )
      SELECT revision, min(first_seen), cast(sum(hits) AS bigint), count(first_request), min(first_request), max(last_request)
      FROM traces GROUP BY revision ORDER BY max(last_seen) DESC LIMIT 6|]
  case result of
    Right rows -> do
      let tagged s = s.version >>= rightToMaybe . mkRevision
          untagged = filter (isNothing . tagged) rows
          other = sum $ map (.requests) untagged
          unknown = sum $ map (.hits) untagged
      checks <- forM [(rev, s) | s <- rows, Just rev <- [tagged s]] \(rev, s) -> (,rev,s) <$> contains rev
      let verified = [(rev, s) | (Right True, rev, s) <- checks]
          incomplete = length rows == 6 || any (\(ok, _, _) -> isLeft ok) checks
          activity
            | incomplete = SampleUnavailable
            | unknown > 0 || other > 0 = Unversioned other unknown
            | otherwise = NoSample
          comparison = do
            production
            Aeson payload <- tracked.performance
            Issues.PerformanceP metric <- Issues.parsePayload tracked.kind payload
            performanceOperation metric
      case find ((> 0) . (.hits) . snd) verified <|> listToMaybe verified of
        Nothing -> pure (Nothing, activity)
        Just (rev, s)
          | Just operation <- comparison ->
              (Just (rev, s.at),) <$> measureDeployment pid tracked operation released now rev
        Just (rev, s) ->
          pure
            ( Just (rev, s.at)
            , case (s.firstRequest, s.lastRequest) of
                _
                  | s.hits > 0 -> Recurred s.hits
                  | unknown > 0 || incomplete || s.requests == 0 -> activity
                (Just start, Just end) | s.requests >= 100 && diffUTCTime end start >= 3600 -> Quiet s.requests
                _ -> Watching s.requests
            )
    Left _ -> (Nothing, SampleUnavailable) <$ Log.logWarn "Fix production sample unavailable" (pid, tracked.id)


-- | A completed fix's result and media, for a member it was shared with.
mediaFor :: DB es => ProjectId -> FixId -> Projects.UserId -> Eff es (Maybe (Agent.FixResult, Agent.Explanation))
mediaFor pid fid user = do
  row <-
    Hasql.interpOne @(Aeson Agent.FixResult, Aeson Agent.Explanation)
      $ [HI.sql| SELECT j.result, j.explanation FROM projects.issue_fix_jobs j JOIN projects.issue_fix_runs r ON r.id = j.run_id
    WHERE r.project_id = #{pid} AND j.run_id = #{fid}
      AND j.result IS NOT NULL AND j.explanation IS NOT NULL AND j.media_retained_at IS NOT NULL
      AND EXISTS (SELECT 1 FROM projects.issue_fix_run_access a WHERE a.run_id = j.run_id AND a.project_id = #{pid} AND a.user_id = #{user}) |]
  pure $ (\(Aeson result, Aeson explanation) -> (result, explanation)) <$> row


latestMediaForUser :: DB es => ProjectId -> Projects.UserId -> Word32 -> Eff es [(FixId, Text)]
latestMediaForUser pid user page =
  Hasql.interp
    [HI.sql| SELECT j.run_id, j.result->>'summary' FROM projects.issue_fix_jobs j
    JOIN projects.issue_fix_run_access a ON a.run_id = j.run_id
    WHERE a.project_id = #{pid} AND a.user_id = #{user} AND j.result IS NOT NULL AND j.media_retained_at IS NOT NULL
    ORDER BY j.finished_at DESC, j.run_id LIMIT 21 OFFSET #{20 * fromIntegral @Word32 @Int64 page} |]


validateResult :: Run Progress -> Agent.FixResult -> Bool
validateResult run result = case run.progress of
  Checked _ candidate _ check ->
    (result.projectId, result.runId, result.issueId)
      == (run.projectId, run.id, run.issueId)
      && result.base
      == run.setup.base
      && Candidate result.head result.rootCause
      == candidate
      && (result.attemptId, result.checkId)
      == (check.attemptId, check.checkId)
      && fmap (.sha256) check.regression
      == Just result.regressionSha256
      && all (\hash -> T.length hash == 64 && T.all isHexDigit hash) [result.patchSha256, result.bundleSha256]
      && T.length result.rootCause
      <= 240
      && not (T.null $ T.strip result.summary)
      && T.length result.summary
      <= 180
  (Collecting; Reproduced{}; Checking{}) -> False


artifactRequest :: Text -> Run Progress -> Agent.FixResult -> Maybe Agent.ArtifactRequest
artifactRequest repository run result = case run.progress of
  Checked _ _ (Reproduction baseline) candidate | validateResult run result -> Just $ Agent.ArtifactRequest repository result baseline candidate
  (Collecting; Reproduced{}; Checking{}; Checked{}) -> Nothing


getCheckpoint :: DB es => Lease -> Eff es (Maybe Checkpoint)
getCheckpoint (Lease pid fid owner) = do
  row <-
    Hasql.interpOne @(Aeson Agent.FixResult, Aeson Agent.KnowledgeSnapshot)
      [HI.sql| SELECT j.verified_result, j.checkpoint_investigation
    FROM projects.issue_fix_jobs j JOIN projects.issue_fix_run_access a ON a.run_id = j.run_id AND a.user_id = j.requested_by
    WHERE j.run_id = #{fid} AND a.project_id = #{pid} AND j.lease_owner = #{owner} AND j.lease_until > now()
      AND j.result IS NULL AND j.verified_result IS NOT NULL
      AND j.review_rationale IS NOT NULL AND EXISTS (SELECT 1 FROM projects.pr_review_attempts t WHERE t.id = j.review_attempt_id AND t.fix_run_id = j.run_id AND t.project_id = a.project_id) |]
  pure $ (\(Aeson result, Aeson investigation) -> Checkpoint result investigation) <$> row


saveReviewedJob :: DB es => Lease -> ReviewedFix -> Agent.KnowledgeSnapshot -> Eff es (Maybe Checkpoint)
saveReviewedJob lease@(Lease pid fid owner) verified snapshot = do
  let result = reviewedFixResult verified
      (reviewAttempt, rationale) = reviewedFixApproval verified
  loaded <- getRun pid fid
  case loaded of
    Right (Just run) | validateResult run result -> do
      saved <-
        Hasql.interpOne @Bool
          [HI.sql| WITH pinned AS (
          SELECT j.run_id FROM projects.issue_fix_jobs j JOIN projects.issue_fix_runs r ON r.id = j.run_id
          JOIN projects.issue_fix_run_access a ON a.run_id = j.run_id AND a.user_id = j.requested_by
          WHERE j.run_id = #{fid} AND a.project_id = #{pid} AND r.version = #{run.version}
            AND j.lease_owner = #{owner} AND j.lease_until > now() AND j.result IS NULL
            AND EXISTS (SELECT 1 FROM projects.pr_review_attempts t WHERE t.id = #{reviewAttempt} AND t.fix_run_id = j.run_id AND t.project_id = a.project_id)
            AND (j.review_attempt_id IS NULL OR (j.verified_result = #{Aeson result} AND j.checkpoint_investigation = #{Aeson snapshot} AND j.review_attempt_id = #{reviewAttempt} AND j.review_rationale = #{rationale}))
          FOR UPDATE OF j, r
        ), saved AS (
          UPDATE projects.issue_fix_jobs j SET verified_result = #{Aeson result}, checkpoint_investigation = #{Aeson snapshot}, review_attempt_id = #{reviewAttempt}, review_rationale = #{rationale}
          WHERE j.run_id IN (SELECT run_id FROM pinned) RETURNING j.run_id
        ) SELECT EXISTS (SELECT 1 FROM saved) |]
      if saved == Just True then getCheckpoint lease else pure Nothing
    _ -> pure Nothing


finishJob :: (DB es, Time :> es) => Lease -> RetainedFix -> Checkpoint -> Eff es Bool
finishJob lease@(Lease pid fid owner) verified (Checkpoint expected snapshot) = do
  let result = explainedFixResult $ retainedFix verified
      explanation = fixExplanation $ retainedFix verified
  loaded <- getRun pid fid
  context <- agentRunContext lease
  now <- Time.currentTime
  case (loaded, context) of
    (Right (Just run), Just authority)
      | validateResult run result && result == expected -> do
          let persist =
                Hasql.oneTx @Bool
                  [HI.sql| WITH pinned AS (
        SELECT j.run_id FROM projects.issue_fix_jobs j JOIN projects.issue_fix_runs r ON r.id = j.run_id
        JOIN projects.issue_fix_run_access a ON a.run_id = j.run_id AND a.user_id = j.requested_by
        WHERE j.run_id = #{fid} AND a.project_id = #{pid} AND r.version = #{run.version}
          AND j.lease_owner = #{owner} AND j.lease_until > now() AND j.result IS NULL
          AND j.verified_result = #{Aeson result} AND j.checkpoint_investigation = #{Aeson snapshot}
          AND j.review_rationale IS NOT NULL AND EXISTS (SELECT 1 FROM projects.pr_review_attempts t WHERE t.id = j.review_attempt_id AND t.fix_run_id = j.run_id AND t.project_id = a.project_id) FOR UPDATE OF j, r
      ), finished AS (
        UPDATE projects.issue_fix_jobs j SET result = #{Aeson result}, explanation = #{Aeson explanation}, media_retained_at = now(), investigation = #{Aeson snapshot}, lease_owner = NULL, lease_until = NULL, failure = NULL, finished_at = now()
        WHERE j.run_id IN (SELECT run_id FROM pinned) RETURNING j.run_id
      ), remembered AS (
        INSERT INTO projects.pr_review_knowledge (fix_run_id, project_id, owner, repo, service, revision, summary, evidence_keys, window_start, window_end, evidence)
        SELECT f.run_id, r.project_id, r.setup->>'owner', r.setup->>'repo', note->>'service', #{revisionText result.head}, note->>'summary',
          ARRAY(SELECT jsonb_array_elements_text(note->'evidenceKeys')), #{snapshot.windowStart}, #{snapshot.windowEnd},
          coalesce((SELECT jsonb_agg(e #- '{queryResult,dataset}') FROM jsonb_array_elements(#{Aeson snapshot.evidence}::jsonb) e
            WHERE e->>'key' IN (SELECT jsonb_array_elements_text(note->'evidenceKeys'))), '[]'::jsonb)
        FROM finished f JOIN projects.issue_fix_runs r ON r.id = f.run_id,
          LATERAL jsonb_array_elements(#{Aeson snapshot.knowledge}::jsonb) note
      ) SELECT EXISTS (SELECT 1 FROM finished) |]
          Hasql.transaction TxS.ReadCommitted TxS.Write do
            completed <-
              Issues.completeRunTx now Nothing authority
                $ Issues.CompletedResult Issues.ResultSucceeded Issues.RetainAnswer
                $ Issues.reportAnswer "The verified fix is retained. Administrators can review its artifacts." Nothing
            case completed of
              Issues.RunCompleted Issues.CompletedSucceeded _ -> do
                saved <- persist
                unless saved Tx.condemn
                pure saved
              (Issues.CompletionRejected; Issues.RunCompleted{}) -> pure False
    _ -> pure False
