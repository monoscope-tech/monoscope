module Data.Effectful.CodeReview.Types (reviewSeconds, SideHistory (..), sideSeconds, fixSeconds, AgentAwaitingReview (..), ReviewInput (..), ReviewMemory (..), ReviewContext (..), FixContext (..), Evidence (..), EvidenceKind (..), Observation (..), QueryKind (..), QueryObservation (..), KnowledgeSnapshot (..), ThinkingLevel (..), ReviewMode (..), DraftSubmission (..), Request (..), FixRequest (..), TestArtifact (..), AdmissionRequest (..), AdmissionResult (..), AdmissionDecision (..), PhaseReceipt (..), FixResult (..), ArtifactRequest (..), FixReviewRequest (..), Approval (..), FixReviewDecision (..), FixReviewResult (..), Explanation (..), validExplanation, PricingStatus (..), TelemetryQuery (..), KnowledgeNote (..), KnowledgeRequest (..), ModelUsage (..), ModelCall (..), AllocationReceipt, allocationId, allocationAttempt, Regression (..), CheckReceipt (..), CheckStatus (..), RevisionSide (..), ProofMedia (..), SetupStage (..), SetupReach (..), ProofProgress (..), ProofScript (..), ProofFault (..), proofFault, testRunError, stripSgr, ProofScope (..), ProofAdvice (..), ProofHooks (..), hoistHooks, WorkspaceFingerprint, mkWorkspaceFingerprint, Revision, mkRevision, revisionText, Candidate (..), Step (..), Failure (..)) where

import Data.Aeson qualified as AE
import Data.Char (isDigit, isHexDigit)
import Data.Effectful.AgentWorkspace (AllocationReceipt, CheckRuntime, Medians, TestArtifact (..), VmShape, Workload, allocationAttempt, allocationId, localStoreError)
import Data.Effectful.CodeReview.Policy (missingBrowserHelper)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Vector qualified as V
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Deriving.Aeson qualified as DAE
import Hasql.Interpolate qualified as HI
import Models.Projects.ProjectMemory qualified as Memory
import OpenAI.V1.Models (Model)
import Pkg.DeriveUtils (UUIDId, WrappedEnumSC (..))
import Pkg.Git qualified as Git
import Relude
import Web.HttpApiData (FromHttpApiData, ToHttpApiData)


data ThinkingLevel = Off | Minimal | Low | Medium | High
  deriving stock (Generic, Read, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" ThinkingLevel


data ReviewMode = BoundedPatch | CheckoutHarness
  deriving stock (Eq, Generic, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" ReviewMode


data DraftSubmission = Structured AE.Value | ProviderText Text
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


-- No Show: this subprocess wire request contains the installation token.
data Request run = Request
  { projectId :: UUIDId "project"
  , runId :: UUIDId run
  , attemptId :: UUIDId "agent_attempt"
  , repository :: Text
  , base :: Text
  , head :: Text
  , gitToken :: Text
  , prompt :: Text
  , provider :: Text
  , model :: Model
  , thinkingLevel :: ThinkingLevel
  , shape :: VmShape
  }
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data TelemetryQuery = TelemetryQuery {service :: Text, query :: Text}
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (AE.FromJSON, AE.FromJSONKey, AE.ToJSON, AE.ToJSONKey)


data KnowledgeNote = KnowledgeNote {service :: Text, summary :: Text, evidenceKeys :: NonEmpty Text}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data ReviewInput = ReviewInput {base :: Revision, head :: Revision, provider :: Text, model :: Text, files :: [Git.PullRequestFile], evidence :: [Evidence], coverage :: [Text], windowStart :: UTCTime, windowEnd :: UTCTime, prompt :: Text}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data ReviewMemory = ReviewMemory {evidence :: Map TelemetryQuery Evidence, notes :: [KnowledgeNote], retryProofs :: Maybe (Map Text [Text])}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data ReviewContext = ReviewContext {serviceScope :: Maybe [Text], input :: ReviewInput, memory :: ReviewMemory}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data FixContext = FixContext {attempt :: UUIDId "agent_attempt", issue :: Text, context :: ReviewContext}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | What the agent may read or stage about the project. 'OpenIssues' and 'ServiceMonitors' cover the
-- review's mapped services only.
data KnowledgeRequest = Recall Text | Remember KnowledgeNote | ProjectMemory Memory.Request | OpenIssues | ServiceMonitors
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON)


-- A call is recorded before provider work; absence of usage remains unknown.
data ModelCall = ModelCall {id :: UUIDId "model_call", attemptId :: UUIDId "agent_attempt", provider :: Text, model :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- Provider usage is emitted by the trusted host, never by a repository tool.
data ModelUsage = ModelUsage
  { id :: UUIDId "model_usage"
  , attemptId :: UUIDId "agent_attempt"
  , callId :: Maybe (UUIDId "model_call") -- Legacy receipts predate call starts.
  , provider :: Text
  , model :: Text
  , responseId :: Maybe Text
  , inputTokens :: Word32
  , outputTokens :: Word32
  , cacheReadTokens :: Word32
  , cacheWriteTokens :: Word32
  , costNanousd :: Maybe Word64
  , pricing :: AE.Value
  , succeeded :: Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data RevisionSide = Base | Head
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON, FromHttpApiData, HI.DecodeValue, HI.EncodeValue, ToHttpApiData) via WrappedEnumSC 'Nothing "" RevisionSide


-- | A pull-request review's wall-clock budget. Slow repositories build inside it, so it is long; the
-- review lease and the agent's own limit derive from it.
reviewSeconds :: Int
reviewSeconds = 45 * 60


-- | Within one agent run: the longest check side that finished and the largest per-side limit that timed out.
data SideHistory = SideHistory {took :: Int, timedOut :: Int}


-- | Each side's limit from the agent's remaining seconds: half of what two minutes for submitting leaves, at most
-- fifteen minutes. A limit no longer than a side that already ran, or one that already timed out, is refused rather
-- than started; on 7 days to 2026-12-22, 6% of checks timed out and spent 25% of check time.
--
-- >>> map (sideSeconds 2640) [SideHistory 0 0, SideHistory 899 0]
-- [Right 900,Right 900]
-- >>> map (sideSeconds 400) [SideHistory 139 0, SideHistory 140 0, SideHistory 0 140]
-- [Right 140,Left "Only 140 s remain for each side of a check, and earlier sides took up to 140 s. It cannot finish; conclude with the evidence already recorded.",Left "Only 140 s remain for each side of a check, and earlier sides took up to 0 s; a 140 s limit timed out. It cannot finish; conclude with the evidence already recorded."]
-- >>> map (sideSeconds 200) [SideHistory 30 0, SideHistory 0 0]
-- [Right 60,Right 60]
-- >>> sideSeconds 100 (SideHistory 0 0)
-- Left "Only 0 s remain for each side of a check, and earlier sides took up to 0 s. It cannot finish; conclude with the evidence already recorded."
sideSeconds :: Int -> SideHistory -> Either Text Int
sideSeconds remaining history
  | available <= max history.took history.timedOut =
      Left $ "Only " <> show (max 0 available) <> " s remain for each side of a check, and earlier sides took up to " <> show history.took <> " s" <> (if history.timedOut > 0 then "; a " <> show history.timedOut <> " s limit timed out" else "") <> ". It cannot finish; conclude with the evidence already recorded."
  | otherwise = Right $ max 60 available
  where
    available = min (15 * 60) $ (remaining - 120) `div` 2


-- | A fix builds and tests the repository on both revisions, so it gets longer than a review.
-- 90 minutes: a monoscope fix needs ~20 min of investigation, an ~8 min reproduction and two ~8 min
-- verification sides; at 60 the verifier got ~5 min per side and timed out (run 9a493e89, 2026-11-27).
fixSeconds :: Int
fixSeconds = 90 * 60


-- | One side of a recorded proof: the claim's command replayed under asciinema in a fresh VM,
-- rendered on the host as an animated preview and a video. A UI proof's preview and video come from
-- the browser recording it made, with its labelled screenshots and chapters.
data ProofMedia = ProofMedia {side :: RevisionSide, revision :: Text, exitCode :: Maybe Int, cast :: ByteString, gif :: ByteString, mp4 :: ByteString, browser :: Bool, shots :: [(Text, ByteString)], chapters :: [(Double, Text)], setup :: Maybe SetupReach}


-- | How far a proof's setup got, in order: a repository keeps the setup that got furthest.
-- 'BrowserReady' is the host's: logins worked and a browser recording on the head passed.
data SetupStage = SetupFailed | SetupRan | AppAnswers | SessionsReady | BrowserReady
  deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | A side's setup outcome: its stage, how long it took, the login roles it wrote, and the log tail when it failed.
data SetupReach = SetupReach {stage :: SetupStage, seconds :: Int, roles :: [Text], failure :: Maybe Text}
  deriving stock (Eq, Show)


-- | A review's proofs as they happen, so its comment can show what is planned, running, recorded
-- (under its proof key) or failed. One recording can prove several claims.
data ProofProgress = Planned (NonEmpty Text) | Started (NonEmpty Text) | Recorded (NonEmpty Text) Text | Unproved (NonEmpty Text)


-- | Who owns a proof's outcome. 'Ours': Monoscope's environment could not run the command on either side
-- (setup failed, app unreachable, login rejected, browser did not launch, out of memory, timed out), so it
-- never counts against the pull request. 'AgentError': the reviewer's own script was wrong. 'PullRequest':
-- the command ran, and its result grades the change.
data ProofFault = Ours | AgentError | PullRequest
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON, HI.DecodeValue, HI.EncodeValue) via WrappedEnumSC 'Nothing "" ProofFault


-- | Terminal text without its colour codes.
--
-- >>> stripSgr "\ESC[36m$ curl -si /ping\ESC[0m"
-- "$ curl -si /ping"
stripSgr :: Text -> Text
stripSgr output = T.concat $ take 1 parts <> map uncolour (drop 1 parts)
  where
    parts = T.splitOn "\ESC[" output
    uncolour part = fromMaybe ("\ESC[" <> part) $ T.stripPrefix "m" $ T.dropWhile (\c -> isDigit c || c == ';') part


data TestCount = EmptyRun | Nextest Int | Hspec Int
  deriving stock (Eq)


-- | Reject missing fixtures or inconsistent suite sizes. A failed side may stop before later suites.
--
-- >>> let paired l r = isJust $ testRunError [(Failed, l), (Passed, r)]
-- >>> let tests = "Starting 2 tests across 1 binary"
-- >>> [paired tests "", paired tests (tests <> "\n1 example, 0 failures"), paired "1 example, 1 failure" "\ESC[32m1 example, 0 failures, 1 pending\ESC[0m", paired "curl failed" "ok"] :: [Bool]
-- [True,False,True,False]
-- >>> isJust $ testRunError [(Passed, tests), (Failed, "Starting 1 test across 1 binary")]
-- True
testRunError :: [(CheckStatus, Text)] -> Maybe Text
testRunError checks
  | Just reason <- asum [localStoreError (encodeUtf8 output) | (Failed, output) <- checks] = Just reason
  | [(Failed, base), (Failed, headOutput)] <- logs
  , missing@(_ : _) <- missingTools base
  , missing == missingTools headOutput =
      Just "Both revisions failed to launch the same executable. Build or install it during setup, then rerun the check."
  | any (elem EmptyRun . snd) runs = Just "No tests ran. Check the filter and rebuild the test target."
  | [(left, before), (right, after)] <- runs
  , before /= after
  , not (stoppedEarly left before after || stoppedEarly right after before) =
      Just "The revisions selected different tests. Run the same focused cases on both sides. For a changed test, supply its testPath and rebuild it during setup."
  | otherwise = Nothing
  where
    missingTools = filter \line ->
      not ("$ " `T.isPrefixOf` line)
        && any (`T.isSuffixOf` line) [": command not found", ": startProcess: posix_spawnp: does not exist (No such file or directory)"]
    stoppedEarly status xs ys = status == Failed && not (null xs) && xs `isPrefixOf` ys
    logs = map (second $ map T.strip . lines . stripSgr) checks
    runs = map (second $ mapMaybe count) logs
    count line
      | "all spec items have been filtered" `T.isInfixOf` line || any (`T.isPrefixOf` line) ["No tests found, exiting with code", "no tests ran in ", "error: no tests to run"] = Just EmptyRun
      | otherwise = case words line of
          "Starting" : n : tests : "across" : _ : bins : _ | tests `elem` ["test", "tests"], bins `elem` ["binary", "binaries"] -> selected Nextest <$> number n
          n : examples : _ : failures : rest
            | examples `elem` ["example,", "examples,"]
            , "failure" `T.isPrefixOf` failures -> do
                pending <- case rest of k : "pending" : _ -> number k; _ -> Just 0
                selected Hspec . subtract pending <$> number n
          _ -> Nothing
    selected suite n = if n > 0 then suite n else EmptyRun
    number n = guard (T.length n <= 9 && T.all isDigit n) >> readMaybe (toString n)


-- | A proof's owner from each side's check status, whether its environment failed (its setup, or the
-- proof kit's @monoscope-environment-failed@ marker: no browser, app unreachable, login rejected), and its
-- output. A side whose environment failed while the other's ran means the pull request broke startup or
-- login: the PR's. Both sides failing with the same non-empty output cannot show the pull request's effect, so
-- it is never the PR's: the setup or command is wrong (Talstack #721 rendered the same signed-out page on both).
-- It is not ours either, which would hide a genuine "the pull request does not fix it" behind a refund.
--
-- >>> map proofFault [[(Passed, False, ""), (Failed, False, "")], [(Failed, True, ""), (Failed, True, "")], [(Passed, False, ""), (Failed, True, "")]]
-- [PullRequest,Ours,PullRequest]
-- >>> map proofFault [[(OutOfMemory, False, ""), (Passed, False, "")], [(Invalidated, False, ""), (Passed, False, "")], [(Blocked, False, ""), (Blocked, False, "")]]
-- [Ours,AgentError,AgentError]
-- >>> map proofFault [[(Failed, False, "page took a wrong turn"), (Failed, False, "page took a wrong turn")], [(Failed, False, "FAIL total"), (Failed, False, "FAIL rounding")], [(Failed, False, ""), (Failed, False, "")]]
-- [AgentError,PullRequest,PullRequest]
--
-- >>> let unavailable pid = (Failed, False, pid <> " FATAL:  could not access file \"timescaledb\": No such file or directory")
-- >>> map proofFault [[unavailable "123", unavailable "456"], [(Passed, False, ""), unavailable "456"]]
-- [Ours,PullRequest]
--
-- >>> let timeout page = (Failed, False, "FAIL Save: locator.click: Timeout 5000ms exceeded.\n" <> page)
-- >>> proofFault [timeout "base", timeout "head"]
-- AgentError
-- >>> proofFault [timeout "base", timeout "head\nFAIL Price"]
-- PullRequest
--
-- >>> let waiting page = (Failed, False, "FAIL page.waitForFunction: Timeout 5000ms exceeded.\n" <> page)
-- >>> proofFault [waiting "base", waiting "head"]
-- AgentError
--
-- >>> let absent cmd = (Failed, False, "bash: line 1: " <> cmd <> ": command not found\r\n")
-- >>> proofFault [absent "bun", absent "npm"]
-- PullRequest
--
-- >>> let unbound page = (Failed, False, "FAIL Certificates: waitIdle is not defined\r\n" <> page)
-- >>> map proofFault [[unbound "base", unbound "head"], [unbound "base", (Passed, False, "")]]
-- [AgentError,PullRequest]
--
-- >>> let paired output = proofFault [(Failed, False, output), (Passed, False, "1 example, 0 failures")]
-- >>> map paired ["tests: all spec items have been filtered; failing due to --fail-on=empty", "0 examples, 0 failures", "10 examples, 1 failure", "No tests found, exiting with code 1", "no tests ran in 0.02s"]
-- [AgentError,AgentError,AgentError,AgentError,AgentError]
-- >>> paired "1 example, 1 failure"
-- PullRequest
proofFault :: [(CheckStatus, Bool, Text)] -> ProofFault
proofFault sides
  | any ((`elem` [TimedOut, OutputLimit, OutOfMemory, Cancelled, CleanupFailed]) . fst3) sides = Ours
  | any ((`elem` [Blocked, Invalidated]) . fst3) sides = AgentError
  | all environmentFailed sides = Ours
  | isJust (testRunError [(status, output) | (status, _, output) <- sides]) = AgentError
  | [(Failed, _, baseOutput), (Failed, _, headOutput)] <- sides, not (T.null baseOutput), baseOutput == headOutput || sameBrowserFailure baseOutput headOutput = AgentError
  | otherwise = PullRequest
  where
    environmentFailed (status, failed, output) = failed || status == Failed && "FATAL:  could not access file \"timescaledb\": No such file or directory" `T.isInfixOf` output
    -- Browser snapshots after the same script error contain revision-specific page text.
    sameBrowserFailure a b =
      let outcomes = filter (\line -> any (`T.isPrefixOf` line) ["FAIL ", "PASS ", "CLAIM_"]) . lines . stripSgr
          steps = outcomes a
          failed line
            | isJust (missingBrowserHelper line) = True
            | not ("FAIL " `T.isPrefixOf` line) = False
            | "strict mode violation:" `T.isInfixOf` line = "locator." `T.isInfixOf` line
            | otherwise = ": Timeout " `T.isInfixOf` line && any (`T.isInfixOf` line) ["locator.", "page.waitFor"]
       in steps == outcomes b && any failed steps
    fst3 (status, _, _) = status


-- | What one record_proof ran, so the next review of the pull request can replay it.
data ProofScript = ProofScript {claim :: Text, command :: Text, testPath :: Maybe Text, testBlob :: Maybe Text, benchmark :: Maybe Workload, timing :: Maybe Medians, setup :: Maybe Text}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.CustomJSON '[DAE.OmitNothingFields] ProofScript


data ProofAdvice = CombineClaims (NonEmpty Text) [Text] | DiagnoseProof Text [Text] (Maybe Text)


data ProofScope = ReviewPair (Maybe Text) | SetupHead


-- | How a review stores each recorded proof (returning its key) and reports progress.
-- | setupFailed: a proof's setup failed on the head before anything could be recorded (setup, its log tail).
-- | @environment@: the repository's test credentials, exported to every proof's setup in its VMs only; none for a fork's pull request.
data ProofHooks m = ProofHooks {files :: [Git.PullRequestFile], advise :: ProofAdvice -> m [Text], scope :: ProofScope, loadRegression :: Text -> m (Maybe ProofScript), firstDraft :: AE.Value -> m (Maybe Text), save :: ProofScript -> ProofFault -> NonEmpty ProofMedia -> m (Either Text Text), progress :: ProofProgress -> m (), setupFailed :: Text -> Text -> m (), environment :: [(Text, Text)]}


hoistHooks :: (forall a. m a -> n a) -> ProofHooks m -> ProofHooks n
hoistHooks to hooks = ProofHooks{files = hooks.files, advise = to . hooks.advise, scope = hooks.scope, loadRegression = to . hooks.loadRegression, firstDraft = to . hooks.firstDraft, save = \script fault -> to . hooks.save script fault, progress = to . hooks.progress, setupFailed = \setup -> to . hooks.setupFailed setup, environment = hooks.environment}


data CheckStatus = Passed | Failed | Blocked | Invalidated | TimedOut | OutputLimit | OutOfMemory | Cancelled | CleanupFailed
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" CheckStatus


-- The digest binds command, test patch, and expected assertion; constructors record placement.
data Regression = ScriptCheck {sha256 :: Text} | InjectedTest {sha256 :: Text} | RetainedTest {sha256 :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- Execution metadata comes from the host verifier, without scripts or log bodies.
data CheckReceipt = CheckReceipt
  { id :: UUIDId "check_execution"
  , attemptId :: UUIDId "agent_attempt"
  , checkId :: UUIDId "regression_check"
  , side :: RevisionSide
  , revision :: Text
  , imageBuildId :: Text
  , scriptSha256 :: Text
  , regression :: Maybe Regression
  , status :: CheckStatus
  , exitCode :: Maybe Int
  , durationMs :: Word64
  , cpus :: Word16
  , memoryMiB :: Word32
  , logBytes :: Word32
  , logSha256 :: Text
  , workspace :: Maybe WorkspaceFingerprint
  , restoreMs :: Maybe Word64
  , restoreBytesCopied :: Maybe Word64
  , runtime :: Maybe CheckRuntime
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | Identifies the prepared disk; absence in a receipt means a pristine toolchain image.
-- >>> let fingerprint = mkWorkspaceFingerprint (T.replicate 64 "a")
-- >>> fmap (const True) fingerprint
-- Right True
-- >>> (fingerprint >>= first toText . AE.eitherDecode . AE.encode) == fingerprint
-- True
-- >>> mkWorkspaceFingerprint "invalid"
-- Left "Invalid workspace fingerprint"
newtype WorkspaceFingerprint = WorkspaceFingerprint Text
  deriving stock (Eq, Show)
  deriving newtype (AE.ToJSON)


mkWorkspaceFingerprint :: Text -> Either Text WorkspaceFingerprint
mkWorkspaceFingerprint value
  | T.length value == 64 && T.all (\c -> c `elem` (['0' .. '9'] <> ['a' .. 'f'])) value = Right $ WorkspaceFingerprint value
  | otherwise = Left "Invalid workspace fingerprint"


instance AE.FromJSON WorkspaceFingerprint where
  parseJSON = AE.withText "Workspace fingerprint" $ either (fail . toString) pure . mkWorkspaceFingerprint


-- $setup
-- >>> import Data.Text qualified as T
-- >>> import Data.Aeson qualified as AE
-- >>> import Relude


newtype Revision = Revision Text
  deriving stock (Eq, Show)
  deriving newtype (AE.ToJSON, HI.EncodeValue)


-- | Both the valid round-trip and rejection belong to this boundary.
--
-- >>> fmap revisionText (mkRevision (T.replicate 40 "A")) == Right (T.replicate 40 "a")
-- True
-- >>> mkRevision "branch-name"
-- Left InvalidRevision
mkRevision :: Text -> Either Failure Revision
mkRevision text = if T.length text `elem` [40, 64] && T.all isHexDigit text then Right $ Revision $ T.toLower text else Left InvalidRevision


revisionText :: Revision -> Text
revisionText (Revision text) = text


instance AE.FromJSON Revision where
  parseJSON = AE.withText "Revision" $ either (fail . show) pure . mkRevision


data Candidate = Candidate {revision :: Revision, rootCause :: Text}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Step = Observe CheckReceipt | ProposeCandidate Candidate | RestartReproduction
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)
  deriving (HI.DecodeValue) via Aeson Step


data Failure = InvalidRevision | InvalidCandidate | Unavailable | StaleVersion | StepConflict | ReproductionRequired | TestArtifactRequired | UnexpectedCheck | InvalidCheck | WrongRevision | WrongImage | WrongTest | WrongResources | WrongWorkspace | WrongComparison | InvalidHistory
  deriving stock (Eq, Show)


data FixRequest = FixRequest {request :: Request "issue_fix", issueId :: UUIDId "issue", imageBuildId :: UUIDId "guest_image"}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data PhaseReceipt = PhaseReceipt {id :: UUIDId "issue_fix_step", attemptId :: UUIDId "agent_attempt", step :: Step}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data FixResult = FixResult
  { projectId :: UUIDId "project"
  , runId :: UUIDId "issue_fix"
  , issueId :: UUIDId "issue"
  , attemptId :: UUIDId "agent_attempt"
  , candidateId :: UUIDId "fix_candidate"
  , base :: Revision
  , head :: Revision
  , patchSha256 :: Text
  , bundleSha256 :: Text
  , rootCause :: Text
  , checkId :: UUIDId "regression_check"
  , regressionSha256 :: Text
  , summary :: Text
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data ArtifactRequest = ArtifactRequest {repository :: Text, result :: FixResult, baseline :: CheckReceipt, candidate :: CheckReceipt}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data FixReviewRequest = FixReviewRequest {fix :: FixRequest, artifacts :: ArtifactRequest}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data Approval = Approval {repair :: Text, preservedChecks :: Text, negativeControl :: Text, controlLine :: Text}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data FixReviewDecision = ReviewApproved Approval | ReviewChanges (NonEmpty Text) | ReviewBlocked (NonEmpty Text)
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data FixReviewResult = FixReviewResult {result :: FixResult, decision :: FixReviewDecision}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data PricingStatus = Unpriced
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" PricingStatus


data Explanation = Explanation
  { version :: Word8
  , source :: Text
  , rendererSha256 :: Text
  , projectId :: UUIDId "project"
  , runId :: UUIDId "issue_fix"
  , issueId :: UUIDId "issue"
  , candidateId :: UUIDId "fix_candidate"
  , head :: Revision
  , checkId :: UUIDId "regression_check"
  , regressionSha256 :: Text
  , durationMs :: Word64
  , width :: Word16
  , height :: Word16
  , renderMs :: Word64
  , mediaBytes :: Word64
  , videoBytes :: Word64
  , resourceCostStatus :: PricingStatus
  , tools :: Map Text Text
  , files :: Map Text Text
  , benchmark :: Maybe Medians
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON)


instance AE.ToJSON Explanation where
  toJSON = AE.genericToJSON AE.defaultOptions{AE.omitNothingFields = True}


validExplanation :: FixResult -> Explanation -> Bool
validExplanation result explanation =
  and
    [ (explanation.projectId, explanation.runId, explanation.issueId, explanation.candidateId, explanation.head, explanation.checkId) == (result.projectId, result.runId, result.issueId, result.candidateId, result.head, result.checkId)
    , explanation.regressionSha256 == result.regressionSha256
    , (explanation.version, explanation.durationMs, explanation.width, explanation.height) == (1, 36000, 1280, 720)
    , Map.keys explanation.files == sort ["explanation.mp4", "diagram.svg", "captions.vtt", "before.png", "cause.png", "change.png", "after.png"]
    , all (\hash -> T.length hash == 64 && T.all isHexDigit hash) (explanation.source : explanation.rendererSha256 : Map.elems explanation.files)
    , explanation.renderMs > 0 && explanation.videoBytes > 0 && explanation.videoBytes <= 32 * 1024 * 1024
    , explanation.mediaBytes >= explanation.videoBytes && explanation.mediaBytes <= 7 * 32 * 1024 * 1024
    , Map.keys explanation.tools == ["ffmpeg", "graphviz"] && all (\tool -> not (T.null $ T.strip tool) && T.length tool <= 256) explanation.tools
    ]


-- Admission requests contain installation credentials through the fix request.
data AdmissionRequest = AdmissionRequest {fix :: FixRequest, artifact :: TestArtifact}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


-- | Admission decisions preserve their wire format and carry a bounded rationale.
--
-- >>> let wire = "{\"tag\":\"Admitted\",\"contents\":\"Relevant regression\"}"
-- >>> fmap AE.toJSON (AE.eitherDecode @AdmissionDecision wire) == AE.eitherDecode @AE.Value wire
-- True
-- >>> let decode :: Text -> Either String AdmissionDecision; decode value = AE.eitherDecode (AE.encode $ AE.object ["tag" AE..= ("Rejected" :: Text), "contents" AE..= value])
-- >>> map (isLeft . decode) ["", " ", T.replicate 1201 "x", "bad\NULrationale"]
-- [True,True,True,True]
-- >>> isRight $ decode $ T.replicate 1200 "x"
-- True
data AdmissionDecision = Admitted (Memory.MemoryText 1200) | Rejected (Memory.MemoryText 1200)
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data AdmissionResult = AdmissionResult {artifact :: TestArtifact, decision :: AdmissionDecision}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data EvidenceKind = Telemetry | Monitor | Dashboard
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" EvidenceKind


data Observation = Observation {events :: Int64, errors :: Int64}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Evidence = Evidence
  { key :: Text
  , kind :: EvidenceKind
  , service :: Maybe Text
  , environment :: Maybe Text
  , url :: Text
  , query :: Maybe Text
  , observed :: Maybe Observation
  , chartUrl :: Maybe Text
  , queryResult :: Maybe QueryObservation
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data QueryKind = Aggregated | Sampled
  deriving stock (Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" QueryKind


data QueryObservation = QueryObservation {kind :: QueryKind, headers :: V.Vector Text, dataset :: V.Vector (V.Vector AE.Value), limitReached :: Bool, fieldsTruncated :: Bool}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data KnowledgeSnapshot = KnowledgeSnapshot {evidence :: [Evidence], knowledge :: [KnowledgeNote], windowStart :: UTCTime, windowEnd :: UTCTime}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data AgentAwaitingReview = AgentAwaitingReview (UUIDId "agent_operation") UTCTime
  deriving stock (Show)
  deriving anyclass (Exception)
