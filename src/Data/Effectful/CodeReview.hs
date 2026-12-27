{-# LANGUAGE NoFieldSelectors #-}

module Data.Effectful.CodeReview (CodeReview (..), SessionIdentity (..), SessionSubject (..), NativePause, FixContext (..), ReviewInput (..), ReviewMemory (..), ReviewContext (..), readSessionContext, prepareRepository, recheckProof, resolveImage, Request (..), FixRequest (..), TestArtifact (..), AdmissionRequest (..), AdmissionDecision (..), PhaseReceipt (..), FixResult (..), ArtifactRequest (..), ArtifactStore (..), FixReviewRequest (..), Approval (..), FixReviewDecision (..), Native.FixOutcome (..), Native.FixBlocker (..), ReviewedFix, reviewedFixResult, reviewedFixApproval, FixReviewOutcome (..), VerifiedFix, verifiedFixResult, ExplainedFix, explainedFixResult, fixExplanation, Explanation (..), PricingStatus (..), ThinkingLevel (..), ReviewMode (..), proofBudget, setupRepairs, ProofScope (..), retryClaim, ProofAdvice (..), ProofHooks (..), ProofProgress (..), ProofScript (..), ProofFault (..), proofFault, SetupStage (..), SetupReach (..), hoistHooks, DraftSubmission (..), TelemetryQuery (..), KnowledgeNote (..), KnowledgeRequest (..), ModelUsage (..), ModelCall (..), AllocationReceipt, allocationId, allocationAttempt, Regression (..), CheckReceipt (..), CheckStatus (..), RevisionSide (..), Revision, mkRevision, revisionText, reviewRepository, reviewPatch, reviewSource, fixRepository, admitRegression, verifyFixArtifacts, reviewVerifiedFix, explainVerifiedFix, runCodeReviewReal, runCodeReviewWith, workerHost, runCodeReviewTest, validExplanation, fetchDocument, pageText) where

import Control.Concurrent.STM qualified as STM
import Control.Monad.Trans.Except (except, throwE)
import Control.Monad.Trans.State.Strict qualified as State
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types qualified as AET
import Data.Attoparsec.Text qualified as Atto
import Data.ByteString.Char8 qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum)
import Data.Effectful.AgentWorkspace qualified as Workspace
import Data.Effectful.AgentWorkspace.Guest qualified as Guest
import Data.Effectful.CodeReview.Artifacts (ArtifactStore (..))
import Data.Effectful.CodeReview.Artifacts qualified as Native
import Data.Effectful.CodeReview.Checkout qualified as Checkout
import Data.Effectful.CodeReview.Explanation qualified as Media
import Data.Effectful.CodeReview.Outbox qualified as Outbox
import Data.Effectful.CodeReview.Policy qualified as Policy
import Data.Effectful.CodeReview.Types
import Data.List qualified as List
import Data.OpenApi.Schema.Validation qualified as Schema
import Data.Text qualified as T
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID4
import Deriving.Aeson qualified as DAE
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.TH
import GHC.Clock (getMonotonicTime)
import Models.Projects.ProjectMemory qualified as Memory
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types.Status qualified as HTTP
import Pkg.DeriveUtils (UUIDId (..), UpTo, natInt, unrefine, upTo)
import Relude
import System.Config (newProbeManagers, resolveHost)
import System.Directory (doesFileExist, listDirectory, removeFile, removePathForcibly)
import System.Environment (getEnvironment)
import System.FileLock (SharedExclusive (Exclusive), withTryFileLock)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose)
import System.IO.Error (isDoesNotExistError, isEOFError, tryIOError)
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (ExitCode (..), ProcessConfig, createPipe, getStdin, getStdout, nullStream, proc, setEnv, setStderr, setStdin, setStdout, stopProcess, waitExitCode, waitExitCodeSTM, withProcessTerm)
import Text.HTML.TagSoup qualified as TagSoup
import UnliftIO.Async (forConcurrently)
import UnliftIO.Exception (catch, finally, throwIO, tryAny)
import UnliftIO.Timeout qualified as Timeout
import Utils (internalAddress, safeScrapeUrl, shellQuote)


-- JSON-lines protocol: queries, usage, execution receipts, validation, and result.
data GuestIdentity = Agent | Supervisor


data Message = Checkout () | Tool Policy.Invocation | Query TelemetryQuery | Knowledge KnowledgeRequest | Admit TestArtifact | Guest Guest.Operation | Validate AE.Value | ValidateText Text | Result AE.Value | Suspend ()
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


-- | @record_proof@ arguments; the tool schema calls the shell text @command@.
data ProofArgs = ProofArgs {claim :: Text, shellCommand :: Text, benchmark :: Maybe Workspace.Workload, testPath :: Maybe Text, setup :: Maybe Text, highlight :: Maybe Text, covers :: Maybe [Text]}
  deriving stock (Generic)
  deriving (AE.FromJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.Rename "shellCommand" "command"]] ProofArgs


proofArgs :: ProofHooks IO -> AE.Value -> IO (Either Text (ProofArgs, Maybe ProofScript))
proofArgs hooks raw = case raw of
  AE.Object fields | Just (AE.String key) <- KM.lookup "regression" fields -> do
    saved <- hooks.loadRegression key
    pure do
      script <- maybeToRight "This regression is no longer available for this review." saved
      args <- parse $ AE.Object $ KM.insert "command" (AE.String script.command) fields
      pure (args{testPath = script.testPath, benchmark = script.benchmark} :: ProofArgs, Just script)
  _ -> pure do
    args <- parse raw
    when (isNothing args.testPath) $ for_ (Checkout.selectedTest args.shellCommand hooks.files) \path ->
      Left $ "The selected test appears in the PR. Retry with testPath set to " <> decodeUtf8 (AE.encode path) <> " and rebuild in setup so both revisions run the same test."
    pure (args, Nothing)
  where
    parse = first (const "Tool arguments do not match the host contract") . AET.parseEither (AE.parseJSON @ProofArgs)


-- | Only look past display labels and the proof kit's @run@ wrapper. An earlier command may create the file.
--
-- >>> map sourcesFixture [". /tmp/proof/env", "run 'source /tmp/proof/test.env'", "echo 'Label'; run \". /tmp/proof/env\""]
-- [True,True,True]
-- >>> map sourcesFixture ["echo 'run . /tmp/proof/env'", "echo 'x; . /tmp/proof/env'", "touch /tmp/proof/env; . /tmp/proof/env", "source /workspace/env"]
-- [False,False,False,False]
-- >>> sourcesFixture "echo \"x\\\"; . /tmp/proof/env\""
-- False
sourcesFixture :: Text -> Bool
sourcesFixture =
  isRight . Atto.parseOnly do
    let spaces = Atto.skipMany1 $ Atto.satisfy Atto.isHorizontalSpace
        quoted = Atto.inClass "'\""
    Atto.skipSpace
    Atto.skipMany do
      ("echo" <|> "printf") *> spaces
      q <- Atto.satisfy quoted
      Atto.takeTill (\c -> c == q || (q == '"' && Atto.inClass "\\$`" c)) *> Atto.char q *> Atto.skipWhile Atto.isHorizontalSpace
      (";" <|> "&&" <|> "\n") *> Atto.skipSpace
    Atto.option () $ "run" *> spaces *> Atto.satisfy quoted *> Atto.skipSpace
    ("." <|> "source") *> spaces
    Atto.skipWhile quoted *> Atto.string "/tmp/proof/"


proofArtifact :: Maybe Text -> Text -> Maybe Text -> AE.Value
proofArtifact setup command patch =
  AE.object ["script" AE..= Media.proofScript setup command, "testPatch" AE..= patch, "failureMessage" AE..= Media.proofFailure]


failedEnvironment :: Maybe SetupReach -> Text -> Bool
failedEnvironment reach output = any ((== SetupFailed) . (.stage)) reach || "monoscope-environment-failed:" `T.isInfixOf` output


-- | Proof attempts a review may make. Failed attempts count too: each one costs two VM runs.
type ProofBudget = 8


proofBudget :: Int
proofBudget = natInt @ProofBudget


-- | Proof attempts whose setup or environment failed, refunded so repairing the setup cannot spend the
-- proofs (Talstack #711 and #721 ran out rebuilding their setup mid-review).
setupRepairs :: Int
setupRepairs = 6


-- The report is opaque presentation data; decisions use the typed receipts.
data RegressionWire = RegressionWire {report :: AE.Value, receipts :: [CheckReceipt], isError :: Bool}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data RegressionPatch = InlinePatch Text | PatchFile Text | FileContents Workspace.TestFiles


data ReproductionInput = ReproductionInput Text Text RegressionPatch (Maybe Workspace.Workload)


instance AE.FromJSON ReproductionInput where
  parseJSON = AE.withObject "Issue reproduction" \fields -> do
    patch <-
      (,,) <$> fields AE..:? "testPatch" <*> fields AE..:? "testPatchFile" <*> fields AE..:? "testFiles" >>= \case
        (Just inline, Nothing, Nothing) -> pure $ InlinePatch inline
        (Nothing, Just path, Nothing) -> pure $ PatchFile path
        (Nothing, Nothing, Just files) -> pure $ FileContents files
        _ -> fail "Supply exactly one of testFiles, testPatch or testPatchFile"
    ReproductionInput <$> fields AE..: "script" <*> fields AE..: "failureMessage" <*> pure patch <*> fields AE..:? "benchmark"


data Reproduction = Reproduction {artifact :: TestArtifact, baseline :: CheckReceipt}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data FixProgress candidate = NeedsReproduction | Reproduced Reproduction | Captured Reproduction candidate | Checked Reproduction candidate CheckReceipt CheckReceipt
  deriving stock (Foldable, Functor, Generic, Traversable)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data FixSession = FixSession {id :: UUIDId "verifier_session", baseline :: Workspace.Baseline, progress :: FixProgress Native.CapturedCandidate}


data GuestSession = AdmissionReady | SourceReady | FixReady FixSession


data FlowState = FlowState {progress :: FixProgress Native.CapturedCandidate, remaining :: Int}


data NativePause = DecisionWait AgentAwaitingReview | ProviderWait
  deriving stock (Show)
  deriving anyclass (Exception)


data FlowFailure = ToolRejected Text | Fatal Text | Paused NativePause


type Flow = ExceptT FlowFailure (State.StateT FlowState IO)


data FixActions = FixActions {invoke :: Policy.Invocation -> Flow AE.Value, finish :: Native.FixSummary -> Flow FixResult}


-- Only the artifact interpreter can construct completion proof.
data VerifiedFix = VerifiedFix FixResult [Text]


verifiedFixResult :: VerifiedFix -> FixResult
verifiedFixResult (VerifiedFix result _) = result


-- Only the independent review interpreter can combine verification and approval.
data ReviewedFix = ReviewedFix VerifiedFix (UUIDId "agent_attempt") Text


reviewedFixResult :: ReviewedFix -> FixResult
reviewedFixResult (ReviewedFix verified _ _) = verifiedFixResult verified


reviewedFixApproval :: ReviewedFix -> (UUIDId "agent_attempt", Text)
reviewedFixApproval (ReviewedFix _ attempt rationale) = (attempt, rationale)


data FixReviewOutcome = Reviewed ReviewedFix | ChangesNeeded (NonEmpty Text) | ReviewUnavailable (NonEmpty Text)


data ExplainedFix = ExplainedFix FixResult Explanation


explainedFixResult :: ExplainedFix -> FixResult
explainedFixResult (ExplainedFix result _) = result


fixExplanation :: ExplainedFix -> Explanation
fixExplanation (ExplainedFix _ explanation) = explanation


data SessionIdentity m (context :: Type) = Isolated | Retained (UUIDId "ai_routine_run") (m context)


mapSession :: (m context -> n context) -> SessionIdentity m context -> SessionIdentity n context
mapSession transform = \case Isolated -> Isolated; Retained root capture -> Retained root $ transform capture


data SessionSubject context where
  ReviewSubject :: UUIDId "pr_review" -> SessionSubject ReviewContext
  FixSubject :: UUIDId "issue_fix" -> SessionSubject FixContext
  AdmissionSubject :: UUIDId "issue_fix" -> TestArtifact -> SessionSubject (UUIDId "agent_attempt")
  PeerSubject :: UUIDId "issue_fix" -> ArtifactRequest -> SessionSubject (UUIDId "agent_attempt")


type SubmissionLimit = 5
type FixQueryLimit = 60


submissionLimit, fixQueryLimit :: Int
(submissionLimit, fixQueryLimit) = (natInt @SubmissionLimit, natInt @FixQueryLimit)


-- Only a command change leaves the setup and selected test comparable.
retryClaim :: (Text, Text, Text) -> ((Text, Text, Text), Text) -> Maybe Text
retryClaim (setup, command, path) ((oldSetup, oldCommand, oldPath), claim) =
  claim <$ guard (setup == oldSetup && path == oldPath && command /= oldCommand)


-- | @proofs@ is absent in checkpoints written before proof recording existed.
data SavedGuest = SavedGuest {id :: UUIDId "native_checkpoint", guest :: Guest.Suspended, sha256 :: Text, remaining :: UpTo FixQueryLimit, submissions :: UpTo SubmissionLimit, proofs :: Maybe (UpTo ProofBudget), inconclusive :: Maybe ((Text, Text, Text), Text)}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data SavedFix = SavedFix {id :: UUIDId "verifier_session", progress :: FixProgress Native.CandidateSnapshot}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Suspension = AnalysisSuspended SavedGuest | FixSuspended SavedGuest SavedFix


data RetainedSession = RetainedSession {directory :: FilePath, sessionFile :: FilePath, persist :: NativeProgress -> IO (), saved :: Maybe Suspension}


data Accepted result = Accepted {submission :: AE.Value, validated :: AE.Value, result :: result}


data NativeProgress = Waiting SavedGuest | FixWaiting SavedGuest SavedFix | Finished AE.Value
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data NativeCheckpoint context = NativeCheckpoint {input :: AE.Value, progress :: NativeProgress, context :: context}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data CodeReview :: Effect where
  ReadSessionContext :: SessionSubject context -> UUIDId "ai_routine_run" -> CodeReview m (Either Text (Maybe context))
  ExplainVerifiedFix :: ArtifactStore -> ArtifactRequest -> VerifiedFix -> CodeReview m (Either Text ExplainedFix)
  VerifyFixArtifacts :: ArtifactStore -> ArtifactRequest -> CodeReview m (Either Text VerifiedFix)
  ReviewVerifiedFix :: SessionIdentity m (UUIDId "agent_attempt") -> FixReviewRequest -> VerifiedFix -> (KnowledgeRequest -> m (Either Text AE.Value)) -> (ModelCall -> m ()) -> (ModelUsage -> m ()) -> (AllocationReceipt -> m ()) -> CodeReview m (Either Text FixReviewOutcome)
  ReviewSource :: ReviewMode -> Request "pr_review" -> (ModelCall -> m ()) -> (ModelUsage -> m ()) -> (AllocationReceipt -> m ()) -> (CheckReceipt -> m ()) -> (DraftSubmission -> m (Either Text ())) -> CodeReview m (Either Text Text)
  ReviewPatch :: Request "pr_review" -> (ModelCall -> m ()) -> (ModelUsage -> m ()) -> (Text -> m (Either Text ())) -> CodeReview m (Either Text Text)
  ReviewRepository :: SessionIdentity m ReviewContext -> Request "pr_review" -> (TelemetryQuery -> m (Either Text AE.Value)) -> (KnowledgeRequest -> m (Either Text AE.Value)) -> (ModelCall -> m ()) -> (ModelUsage -> m ()) -> (AllocationReceipt -> m ()) -> (CheckReceipt -> m ()) -> ProofHooks m -> (AE.Value -> m (Either Text ())) -> CodeReview m (Either Text Text)
  -- | Makes the workspace checkpoint at the request's base available on this host: already here,
  -- restored from object storage, or built (warm from the repository's latest build when one exists).
  -- Runs outside any review's budget.
  PrepareRepository :: Workspace.VmShape -> Maybe (UUIDId "guest_image") -> Checkout.Fetch -> CodeReview m (Either Text (Maybe (Workspace.Outcome, Maybe Workspace.CacheReport)))
  RecheckProof :: Workspace.VmShape -> UUIDId "guest_image" -> Checkout.Fetch -> UUIDId "pr_review" -> UUIDId "agent_attempt" -> ProofScript -> CodeReview m (Either Text (CheckReceipt, ProofFault))
  -- | The configured guest image's build, which a fix run pins before its first check.
  ResolveImage :: CodeReview m (Either Text (UUIDId "guest_image"))
  AdmitRegression :: SessionIdentity m (UUIDId "agent_attempt") -> AdmissionRequest -> (KnowledgeRequest -> m (Either Text AE.Value)) -> (ModelCall -> m ()) -> (ModelUsage -> m ()) -> (AllocationReceipt -> m ()) -> CodeReview m (Either Text AdmissionDecision)
  FixRepository :: SessionIdentity m FixContext -> FixRequest -> (TelemetryQuery -> m (Either Text AE.Value)) -> (KnowledgeRequest -> m (Either Text AE.Value)) -> (TestArtifact -> m (Either Text Text)) -> (ModelCall -> m ()) -> (ModelUsage -> m ()) -> (AllocationReceipt -> m ()) -> (CheckReceipt -> m ()) -> (PhaseReceipt -> m (Either Text ())) -> (FixResult -> m (Either Text ReviewedFix)) -> CodeReview m (Either Text (Native.FixOutcome ReviewedFix))


type instance DispatchOf CodeReview = 'Dynamic


makeEffect ''CodeReview


data DraftFormat = JsonDraft | RawText


data Task format where
  PatchTask :: Request "pr_review" -> Task 'RawText
  SourcePatchTask :: Request "pr_review" -> Task 'RawText
  SourceTask :: Request "pr_review" -> Task 'JsonDraft
  AdvisoryTask :: SessionIdentity IO ReviewContext -> Request "pr_review" -> Task 'JsonDraft
  FixTask :: SessionIdentity IO FixContext -> FixRequest -> Task 'JsonDraft
  AdmissionTask :: SessionIdentity IO (UUIDId "agent_attempt") -> AdmissionRequest -> Task 'JsonDraft
  PeerTask :: SessionIdentity IO (UUIDId "agent_attempt") -> FixReviewRequest -> Task 'JsonDraft


-- | Tool calls a task may spend. A fix investigates, writes and runs a regression test, changes code
-- and verifies it on both revisions, which 20 calls could not cover (production fixes ran out of budget).
queryLimit :: Task format -> Int
queryLimit = \case
  FixTask{} -> fixQueryLimit
  (PatchTask{}; SourcePatchTask{}) -> 20
  (SourceTask{}; AdmissionTask{}; PeerTask{}) -> 20
  -- Successful reviews used up to 24 calls; overruns at 23-26 were one parallel telemetry batch.
  AdvisoryTask{} -> 30


data DraftValidator format result where
  StructuredDraft :: (AE.Value -> IO (Either Text result)) -> DraftValidator 'JsonDraft result
  DraftText :: (Text -> IO (Either Text result)) -> DraftValidator 'RawText result


data Callbacks format result = Callbacks
  { respond :: TelemetryQuery -> IO (Either Text AE.Value)
  , knowledge :: KnowledgeRequest -> IO (Either Text AE.Value)
  , admit :: TestArtifact -> IO (Either Text Text)
  , calls :: ModelCall -> IO ()
  , usage :: ModelUsage -> IO ()
  , allocations :: Maybe (AllocationReceipt -> IO ())
  , checks :: Maybe (CheckReceipt -> IO ())
  , proofs :: Maybe (ProofHooks IO)
  , phase :: PhaseReceipt -> IO (Either Text ())
  , validate :: DraftValidator format result
  }


runCodeReviewReal :: IOE :> es => Maybe ArtifactStore -> Either Text (Maybe Guest.Host) -> Maybe FilePath -> [FilePath] -> Eff (CodeReview ': es) a -> Eff es a
runCodeReviewReal artifactStore host executable skills = runCodeReviewWith artifactStore host ((\command environment -> setEnv environment $ setStderr nullStream $ proc command skills) <$> executable)


runCodeReviewWith :: IOE :> es => Maybe ArtifactStore -> Either Text (Maybe Guest.Host) -> Maybe ([(String, String)] -> ProcessConfig () () ()) -> Eff (CodeReview ': es) a -> Eff es a
runCodeReviewWith artifactStore hostConfig executable = interpret \env -> \case
  ReadSessionContext subject root -> liftIO do
    let load :: AE.FromJSON context => Outbox.Scope -> [FilePath] -> IO (Either Text (Maybe context))
        load scope key = case artifactStore of
          Nothing -> pure $ Right Nothing
          Just store -> do
            loaded <- tryAny $ Outbox.withOutbox store scope \outbox -> do
              directory <- Outbox.privateDirectory (Outbox.outboxPath outbox) $ ["sessions", toString root.toText] <> key
              fmap (.context) <$> readNativeCheckpoint directory
            pure $ first (const "Native context could not be restored") loaded
    case subject of
      ReviewSubject review -> load (Outbox.Advisory review) []
      FixSubject fid -> load (Outbox.IssueFix fid) []
      AdmissionSubject fid artifact -> load (Outbox.Admission fid) [nativeKey artifact]
      PeerSubject fid artifacts -> load (Outbox.PeerReview fid) [nativeKey artifacts]
  ReviewRepository sessionScope request respond knowledge recordCall recordUsage recordAllocation recordCheck hooks check -> localSeqUnliftIO env \unlift ->
    liftIO
      $ launch
        (AdvisoryTask (mapSession unlift sessionScope) request)
        Callbacks
          { respond = unlift . respond
          , knowledge = unlift . knowledge
          , admit = const $ pure $ Left "Test admission requires an issue-fix task"
          , calls = unlift . recordCall
          , usage = unlift . recordUsage
          , allocations = Just $ unlift . recordAllocation
          , checks = Just $ unlift . recordCheck
          , proofs = Just $ hoistHooks unlift hooks
          , phase = const $ pure $ Left "Fix phases require an issue-fix task"
          , validate = StructuredDraft $ \value -> (decodeUtf8 (AE.encode value) <$) <$> unlift (check value)
          }
  ReviewSource mode request recordCall recordUsage recordAllocation recordCheck check -> localSeqUnliftIO env \unlift -> liftIO do
    let callbacks :: forall format. Maybe (AllocationReceipt -> IO ()) -> Maybe (CheckReceipt -> IO ()) -> DraftValidator format Text -> Callbacks format Text
        callbacks allocations checks validator =
          Callbacks
            { respond = const $ pure $ Left "Source review has no telemetry tools"
            , knowledge = const $ pure $ Left "Source review has no project memory tools"
            , admit = const $ pure $ Left "Source review cannot admit tests"
            , calls = unlift . recordCall
            , usage = unlift . recordUsage
            , allocations
            , checks
            , proofs = Nothing
            , phase = const $ pure $ Left "Source review cannot advance fix phases"
            , validate = validator
            }
        validateText raw = (raw <$) <$> unlift (check $ ProviderText raw)
        validateValue value = (decodeUtf8 (AE.encode value) <$) <$> unlift (check $ Structured value)
    case mode of
      BoundedPatch -> launch (SourcePatchTask request) $ callbacks Nothing Nothing $ DraftText validateText
      CheckoutHarness -> launch (SourceTask request) $ callbacks (Just $ unlift . recordAllocation) (Just $ unlift . recordCheck) $ StructuredDraft validateValue
  PrepareRepository shape image request -> liftIO case (artifactStore, hostConfig) of
    (Just store, Right (Just host))
      | Just configured <- host.workspace -> withSystemTempDirectory "monoscope-prepare-request" \directory -> runExceptT do
          let requestFile = directory </> "request.json"
              run operation = ExceptT $ runEff $ Workspace.runWorkspaceReal $ Workspace.runWorkspace (Workspace.Options store.cacheDir host.image host.bridge configured.script configured.dependencyArchive configured.remote) operation requestFile
          liftIO . writeFileLBS requestFile . AE.encode =<< except (Workspace.mkRequest request.projectId request.repository request.base image)
          -- A checkpoint already on this host needs no checkout.
          let report prepared = (Workspace.preparedOutcome prepared, Workspace.preparedCache prepared)
              admission = store.cacheDir </> nativeKey (request.projectId, request.repository) <> ".prepare.lock"
          run Workspace.Lookup >>= \case
            Just cached -> pure $ Just $ report cached
            -- A waiting checkout would tie up a job runner and spend its hour before compilation starts.
            Nothing ->
              ExceptT $ sequenceA <$> withTryFileLock admission Exclusive \_ -> runExceptT do
                prepared <- ExceptT $ join . join . first show <$> tryAny (Checkout.withCheckout store (Checkout.Repository request) \fetched _ access -> runExceptT $ run $ Workspace.Prepare shape access fetched.directory Workspace.buildSeconds)
                maybe (throwE "Workspace preparation returned no checkpoint") (pure . report) prepared
    _ -> pure $ Left "Workspace preparation is not configured on this host"
  RecheckProof shape image request rid attempt script -> liftIO case (artifactStore, hostConfig) of
    (Just store, Right (Just host))
      | Just configured <- host.workspace
      , request.base == request.head -> do
          let options = Workspace.Options store.cacheDir host.image host.bridge configured.script configured.dependencyArchive configured.remote
          runExceptT do
            pinned <- except $ Workspace.mkRequest request.projectId request.repository request.base (Just image)
            ExceptT $ fmap (join . first (const "The deployment check could not run")) $ tryAny $ Workspace.leaseWorkspace options pinned \case
              Nothing -> pure $ Left "Waiting for a prepared deployment"
              Just leased ->
                join <$> Checkout.withCheckout store (Checkout.Repository request) \checkout _ _ ->
                  withSystemTempDirectory "monoscope-recheck" \directory -> runExceptT do
                    case (script.testPath, script.testBlob) of
                      (Nothing, Nothing) -> pass
                      (Just path, Just blob) -> void $ ExceptT $ Checkout.proofTestPatch checkout (Just blob) path
                      _ -> throwE "Missing pinned test"
                    session <- lift UUID4.nextRandom
                    let artifact = proofArtifact script.setup script.command Nothing
                        verifier = Workspace.RegressionOptions (directory </> "checks") checkout.directory host.image host.bridge 300 shape
                    check <- except $ Workspace.mkRegressionRequest request.projectId rid attempt session request.base (Workspace.ImageId image.unUUIDId) (Workspace.leasedBaseline $ Just leased) Nothing artifact [("head", request.head)]
                    result <- lift $ Workspace.verifyRegression verifier check
                    case (AE.fromJSON @RegressionWire $ AE.toJSON result, Workspace.regressionLogs verifier result) of
                      (AE.Success RegressionWire{receipts = [receipt]}, [(Workspace.Head, path, _)]) -> do
                        bytes <- readFileBS path
                        let fault = case Media.proofCast bytes of
                              Left _ -> Ours
                              Right (_, output) -> proofFault [(receipt.status, failedEnvironment (Media.setupReach $ decodeUtf8 bytes) output, output)]
                        pure (receipt, fault)
                      _ -> throwE "Missing deployment check receipt"
    _ -> pure $ Left "Deployment verification is unavailable"
  ResolveImage -> liftIO case hostConfig of
    Right (Just host) -> first show <$> tryAny (Workspace.withSandboxRelease (Workspace.VerifierPool Workspace.Standard) host.bridge (const pass) \rpc -> (\(Workspace.ImageId build) -> UUIDId build) . (.buildId) <$> rpc (Workspace.Resolve host.image))
    _ -> pure $ Left "Agent sandbox is not configured on this host"
  ReviewPatch request recordCall recordUsage check -> localSeqUnliftIO env \unlift ->
    liftIO
      $ launch
        (PatchTask request)
        Callbacks
          { respond = const $ pure $ Left "Patch comparison has no telemetry tools"
          , knowledge = const $ pure $ Left "Patch comparison has no knowledge tools"
          , admit = const $ pure $ Left "Patch comparison cannot admit tests"
          , calls = unlift . recordCall
          , usage = unlift . recordUsage
          , allocations = Nothing
          , checks = Nothing
          , proofs = Nothing
          , phase = const $ pure $ Left "Patch comparison cannot advance fix phases"
          , validate = DraftText $ \raw -> (raw <$) <$> unlift (check raw)
          }
  FixRepository sessionScope request respond knowledge admit recordCall recordUsage recordAllocation recordCheck recordPhase check -> localSeqUnliftIO env \unlift ->
    liftIO
      $ launch
        (FixTask (mapSession unlift sessionScope) request)
        Callbacks
          { respond = unlift . respond
          , knowledge = unlift . knowledge
          , admit = unlift . admit
          , calls = unlift . recordCall
          , usage = unlift . recordUsage
          , allocations = Just $ unlift . recordAllocation
          , checks = Just $ unlift . recordCheck
          , proofs = Nothing
          , phase = unlift . recordPhase
          , validate = StructuredDraft $ \value -> case AE.fromJSON @(Native.FixOutcome FixResult) value of
              AE.Error _ -> pure $ Left "Fix result does not match the required schema"
              AE.Success outcome -> sequenceA <$> traverse (\result -> (>>= matchingReview result) <$> unlift (check result)) outcome
          }
  AdmitRegression sessionScope request knowledge recordCall recordUsage recordAllocation -> localSeqUnliftIO env \unlift ->
    liftIO
      $ launch
        (AdmissionTask (mapSession unlift sessionScope) request)
        Callbacks
          { respond = const $ pure $ Left "Admission has no production query capability"
          , knowledge = unlift . knowledge
          , admit = const $ pure $ Left "Admission cannot recursively admit a test"
          , calls = unlift . recordCall
          , usage = unlift . recordUsage
          , allocations = Just $ unlift . recordAllocation
          , checks = Nothing
          , proofs = Nothing
          , phase = const $ pure $ Left "Admission cannot advance a fix phase"
          , validate = StructuredDraft $ \value -> pure $ case AE.fromJSON @AdmissionResult value of
              AE.Success result | result.artifact == request.artifact -> Right result.decision
              _ -> Left "Admission result must bind the exact test artifact and a nonempty rationale"
          }
  ReviewVerifiedFix sessionScope request verified knowledge recordCall recordUsage recordAllocation -> localSeqUnliftIO env \unlift ->
    if not (validReviewContext request verified)
      then pure $ Left "Peer review requires the same verified candidate and a distinct attempt"
      else
        liftIO
          $ launch
            (PeerTask (mapSession unlift sessionScope) request)
            Callbacks
              { respond = const $ pure $ Left "Peer review has no production query capability"
              , knowledge = unlift . knowledge
              , admit = const $ pure $ Left "Peer review cannot admit tests"
              , calls = unlift . recordCall
              , usage = unlift . recordUsage
              , allocations = Just $ unlift . recordAllocation
              , checks = Nothing
              , proofs = Nothing
              , phase = const $ pure $ Left "Peer review cannot advance fix phases"
              , validate = StructuredDraft $ \value -> pure $ case AE.fromJSON @FixReviewResult value of
                  AE.Success response | response.result == request.artifacts.result -> reviewOutcome request verified response.decision
                  _ -> Left "Peer review must bind the exact verified candidate"
              }
  VerifyFixArtifacts store request -> liftIO $ (VerifiedFix request.result <$>) <$> Native.verifyArtifacts store request
  ExplainVerifiedFix store request (VerifiedFix result _)
    | request.result /= result -> pure $ Left "Explanation requires the same verified candidate"
    | otherwise -> liftIO do
        rendered <- Media.renderExplanation store request
        pure $ rendered >>= \explanation -> if validExplanation result explanation then Right $ ExplainedFix result explanation else Left "Explanation must bind the verified candidate and complete media manifest"
  where
    launch :: forall format result. Task format -> Callbacks format result -> IO (Either Text result)
    launch task callbacks = case (hostConfig, executable) of
      (Left failure, _) -> pure $ Left failure
      (_, Nothing) -> pure $ Left "Checkout-backed review agent is not configured"
      (Right host, Just command) -> do
        verifierSession <- UUID4.nextRandom
        proofCount <- newIORef (0 :: Int)
        repairs <- newIORef setupRepairs
        proofAttempts <- newIORef []
        sideHistory <- newIORef $ SideHistory 0 0
        lastInconclusive <- newIORef Nothing
        started <- getMonotonicTime
        -- A review's or fix's agent stops a minute before its job; both run on the long queue. At eight
        -- minutes a fix was killed before its first checkpoint, and its retry could only report the session lost.
        let budget = case task of AdvisoryTask{} -> reviewSeconds - 60; FixTask{} -> fixSeconds - 15 * 60; _ -> 480
            allowance = getMonotonicTime >>= \now -> sideSeconds (budget - ceiling (now - started)) <$> readIORef sideHistory
        let tagged :: AE.ToJSON value => Text -> value -> AE.Value
            tagged tag contents = AE.object ["tag" AE..= tag, "contents" AE..= contents]
            (scope, source, payload, role) = case task of
              PatchTask request -> (Outbox.Advisory request.runId, Checkout.Repository (Checkout.fetchOf (.head) request), tagged "PatchTask" request{gitToken = ""}, Policy.Patch)
              SourcePatchTask request -> (Outbox.Advisory request.runId, Checkout.Repository (Checkout.fetchOf (.head) request), tagged "PatchTask" request{gitToken = ""}, Policy.SourcePatch)
              SourceTask request -> (Outbox.Advisory request.runId, Checkout.Repository (Checkout.fetchOf (.head) request), AE.toJSON request{gitToken = ""}, Policy.Source)
              AdvisoryTask _ request -> (Outbox.Advisory request.runId, Checkout.Repository (Checkout.fetchOf (.head) request), AE.toJSON request{gitToken = ""}, Policy.Advisory)
              FixTask _ request -> (Outbox.IssueFix request.request.runId, Checkout.Repository (Checkout.fetchOf (.base) request.request), tagged "FixTask" request{request = request.request{gitToken = ""}}, Policy.Fix)
              AdmissionTask _ request -> (Outbox.Admission request.fix.request.runId, Checkout.Repository (Checkout.fetchOf (.base) request.fix.request), tagged "AdmitTask" (request{fix = request.fix{request = request.fix.request{gitToken = ""}}} :: AdmissionRequest), Policy.Admission)
              PeerTask _ request -> (Outbox.PeerReview request.fix.request.runId, Checkout.VerifiedCandidate request.artifacts, tagged "ReviewFixTask" (request{fix = request.fix{request = request.fix.request{gitToken = ""}}} :: FixReviewRequest), Policy.Peer)
            record = \case
              Outbox.Call receipt -> callbacks.calls receipt $> Right ()
              Outbox.Usage receipt -> callbacks.usage receipt $> Right ()
              Outbox.Allocation receipt -> maybe (pure $ Left "This task cannot allocate a sandbox") (\save -> save receipt $> Right ()) callbacks.allocations
              Outbox.Check receipt -> maybe (pure $ Left "This task cannot record regression executions") (\save -> save receipt $> Right ()) callbacks.checks
              Outbox.Phase receipt -> callbacks.phase receipt
            input = case role of
              (Policy.Fix; Policy.Admission; Policy.Peer) -> payload
              (Policy.Patch; Policy.SourcePatch; Policy.Source; Policy.Advisory) -> case payload of AE.Object fields -> AE.Object $ KM.delete "attemptId" fields; value -> value
            asPause :: SomeException -> Maybe NativePause
            asPause failure = (DecisionWait <$> fromException failure) <|> fromException failure
            throwPause :: NativePause -> IO value
            throwPause = \case DecisionWait waiting -> throwIO waiting; ProviderWait -> throwIO ProviderWait
            withJournal action = maybe (action Nothing) (\configured -> Outbox.withOutbox configured scope $ action . Just) artifactStore
            runChild :: Maybe Outbox.Outbox -> Maybe RetainedSession -> IO (Either Text result)
            runChild journal retention = do
              let resumed = retention >>= (.saved)
                  paused = (\case AnalysisSuspended saved -> saved; FixSuspended saved _ -> saved) <$> resumed
                  savedFix = case resumed of Just (FixSuspended _ saved) -> Just saved; (Nothing; Just AnalysisSuspended{}) -> Nothing
                  persist progress = for_ retention \retained -> do
                    retained.persist progress
                    pruneNativeSnapshots retained.directory $ case progress of Waiting saved -> Just saved.id; FixWaiting saved _ -> Just saved.id; Finished{} -> Nothing
              -- A resumed session keeps its proof attempts, so the budget is checked before VMs run.
              writeIORef lastInconclusive $ (.inconclusive) =<< paused
              writeIORef proofCount $ maybe 0 unrefine $ (.proofs) =<< paused
              for_ retention \retained -> case paused of
                Nothing -> do
                  removed <- tryIOError $ removeFile $ retained.directory </> retained.sessionFile
                  case removed of Left failed | not (isDoesNotExistError failed) -> throwIO failed; _ -> pass
                Just saved -> do
                  transcript <- Native.readPrivateArtifact (retained.directory </> toString saved.id.toText) "session.jsonl" (64 * 1048576)
                  unless (Native.sha256 transcript == saved.sha256) $ fail "Native continuation transcript has changed"
                  Native.writePrivateArtifact retained.directory retained.sessionFile $ fromStrict transcript
              environment <- getEnvironment
              let selected = [("IMPACT_REVIEW_AGENT_SECONDS", show budget)] <> maybe [] (\outbox -> [("IMPACT_REVIEW_OUTBOX_DIR", Outbox.outboxPath outbox)]) journal <> maybe [] (\retained -> [("IMPACT_REVIEW_SESSION_FILE", retained.directory </> retained.sessionFile)]) retention <> [("OTEL_SERVICE_NAME", service)]
                  service = case role of Policy.Advisory -> "pi-review"; Policy.Fix -> "pi-fix"; Policy.Peer -> "pi-fix-review"; Policy.Admission -> "pi-admission"; Policy.Source -> "pi-source"; (Policy.Patch; Policy.SourcePatch) -> "pi-patch"
                  childEnvironment = selected <> filter ((`notElem` map fst selected) . fst) environment
              withProcessTerm (setStdin createPipe $ setStdout createPipe $ command childEnvironment) \process -> do
                guest <- newIORef Nothing
                let stop =
                      ( do
                          hClose $ getStdin process
                          -- Cleanup is masked; an exception-based timeout cannot end this wait.
                          elapsed <- STM.registerDelay 5000000
                          STM.atomically $ void (waitExitCodeSTM process) `STM.orElse` (STM.readTVar elapsed >>= STM.check)
                      )
                        `finally` stopProcess process
                    writeMessage :: AE.ToJSON value => value -> IO ()
                    writeMessage value = LBS.hPut (getStdin process) (AE.encode value <> "\n") >> hFlush (getStdin process)
                    parseMessage :: AE.Value -> AET.Parser (Either Outbox.Receipt Message)
                    parseMessage value = (Left <$> AE.parseJSON value) <|> (Right <$> AE.parseJSON value)
                    suspend :: Int -> Int -> Maybe AE.Value -> Maybe GuestSession -> IO ()
                    suspend remaining submissions accepted workflowState = for_ retention \retained -> case accepted of
                      Just draft -> persist $ Finished draft
                      Nothing -> do
                        transcript <- Native.readPrivateArtifact retained.directory retained.sessionFile (64 * 1048576)
                        identifier <- UUIDId <$> UUID4.nextRandom
                        generation <- Outbox.privateDirectory retained.directory [toString identifier.toText]
                        Native.writePrivateArtifact generation "session.jsonl" $ fromStrict transcript
                        session <- readIORef guest >>= maybe (fail "Native continuation requires a live guest") pure
                        disk <- session.suspend $ generation </> "guest.qcow2"
                        attempted <- readIORef proofCount
                        inconclusive <- readIORef lastInconclusive
                        -- Grace calls past a spent budget run it negative; 'upTo' clamps so a saved session still decodes.
                        let saved = SavedGuest identifier disk (Native.sha256 transcript) (upTo remaining) (upTo submissions) (Just $ upTo attempted) inconclusive
                        persist $ case workflowState of
                          Just (FixReady current) -> FixWaiting saved $ SavedFix current.id $ Native.candidateSnapshot <$> current.progress
                          (Nothing; Just AdmissionReady; Just SourceReady) -> Waiting saved
                    pause :: Int -> Int -> Maybe GuestSession -> IO value -> IO value
                    pause remaining submissions workflowState action =
                      action `catch` \(failure :: SomeException) -> case asPause failure of
                        Nothing -> throwIO failure
                        Just waiting -> suspend remaining submissions Nothing workflowState >> throwPause waiting
                    active :: (Guest.Session -> IO (Either Text value)) -> IO (Either Text value)
                    anticipate = for_ callbacks.proofs \hooks -> case hooks.scope of
                      SetupHead -> pass
                      ReviewPair{} -> readIORef guest >>= traverse_ (Workspace.preboot . (.standby))
                    active action = readIORef guest >>= maybe (pure $ Left "Guest operations require a host-owned sandbox") action
                    execute privilege argv = active $ \session -> do
                      outcome <- tryAny $ case privilege of
                        Supervisor -> session.root argv $> ""
                        Agent ->
                          session.output (Workspace.agentCommand $ toList argv) 1048576 >>= \case
                            (Workspace.Exited 0, bytes, False) -> pure $ decodeUtf8 bytes
                            ((Workspace.Exited{}, _, _); (Workspace.LogLimit, _, _)) -> fail "Guest workspace command failed or exceeded its output limit"
                      pure $ first (const "Guest workspace command failed") outcome
                    copy hostPath destination = active $ \session -> first (const "Guest copy failed") <$> tryAny (session.copyIn hostPath destination)
                    readGuest path = active $ \session ->
                      session.output (Workspace.agentCommand ["/usr/bin/head", "-c", "262145", "--", path]) 262145 <&> \case
                        (Workspace.Exited 0, bytes, False) -> Right $ decodeUtf8 bytes
                        (Workspace.Exited 0, _, True) -> Left "Regression patch file exceeds its 256 KiB limit"
                        ((Workspace.Exited{}, _, _); (Workspace.LogLimit, _, _)) -> Left "Regression patch file could not be read"
                    protectWorkspace = for_ (["/usr/bin/git" :| ["config", "--system", "--add", "safe.directory", path] | path <- ["/workspace", "/workspace/.git"]] <> ["/bin/chown" :| ["-hR", "0:0", "/workspace"], "/bin/chmod" :| ["-R", "u+rwX,go+rX,go-w", "/workspace"], "/usr/bin/git" :| ["update-index", "--refresh"]] :: [NonEmpty Text]) $ void . ExceptT . execute Supervisor
                    -- @shareLogs@ copies each side's raw log into the agent's VM for it to read.
                    regression :: Workspace.CheckGoal -> Bool -> Request run -> Workspace.Baseline -> UUID.UUID -> AE.Value -> [(Text, Text)] -> Outbox.Outbox -> IO (Either Text (RegressionWire, [(Workspace.Side, FilePath, Text)]))
                    regression goal shareLogs pinned baseline sessionId artifact revisions outbox = active $ \session -> runExceptT do
                      limit <- ExceptT allowance
                      let options = (session.verifier (Outbox.checksPath outbox)){Workspace.sideSeconds = limit}
                      headBaseline <- lift session.headBaseline
                      request <- except $ first (const "Regression arguments do not match the host contract") $ Workspace.mkRegressionRequest pinned.projectId pinned.runId pinned.attemptId sessionId pinned.base session.imageBuildId baseline headBaseline artifact revisions
                      result <- ExceptT $ first (maybe "Local check could not run" Workspace.regressionErrorText . fromException) <$> tryAny (Workspace.verifyPlanned session.standby goal options request)
                      let logs = Workspace.regressionLogs options result
                      when shareLogs $ lift $ for_ logs \(_, hostPath, guestPath) -> session.copyIn hostPath guestPath
                      wire <- except $ first toText $ AET.parseEither AE.parseJSON $ AE.toJSON result
                      lift $ modifyIORef' sideHistory \history -> foldl' (\known receipt -> if receipt.status == TimedOut then known{timedOut = max known.timedOut limit} else known{took = max known.took $ fromIntegral $ (receipt.durationMs + 999) `div` 1000}) history (wire :: RegressionWire).receipts
                      pure (wire, logs)
                    validateRegression (result :: RegressionWire) logs
                      | result.isError = pure $ Left $ decodeUtf8 $ AE.encode result.report
                      | length result.receipts /= length logs = pure $ Left "Missing regression log"
                      | otherwise = do
                          outputs <- forM logs \(_, path, _) -> decodeUtf8 <$> readFileBS path
                          pure $ maybeToLeft result $ testRunError $ zip (map (.status) result.receipts) outputs
                    capturePatch base = runExceptT do
                      void $ ExceptT $ execute Agent $ "/usr/bin/git" :| ["add", "-A"]
                      ExceptT $ execute Agent $ "/usr/bin/git" :| ["diff", "--cached", "--binary", "--no-ext-diff", "--no-textconv", "--no-color", "--no-relative", "--src-prefix=a/", "--dst-prefix=b/", base, "--"]
                    validTool invocation = invocation.name `elem` Policy.toolsForRole role && null (Schema.validateJSON mempty (Policy.toolDefinition role invocation.name).parameters invocation.arguments)
                    workflow :: FixRequest -> Checkout.Prepared -> Outbox.Outbox -> FixSession -> FixActions
                    workflow request checkout outbox session =
                      let reject :: Text -> Flow value
                          reject = throwE . ToolRejected
                          fatal :: Text -> Flow value
                          fatal = throwE . Fatal
                          io :: IO (Either Text value) -> Flow value
                          io action = liftIO action >>= either reject pure
                          requireBudget count = do
                            current <- lift State.get
                            when (current.remaining < count) $ fatal "Review agent exceeded its query budget"
                          spend count = requireBudget count >> lift (State.modify' \current -> FlowState current.progress (current.remaining - count))
                          progress :: Flow (FixProgress Native.CapturedCandidate)
                          progress = (.progress) <$> lift State.get
                          advance value = lift $ State.modify' \current -> (current{progress = value} :: FlowState)
                          phase step = do
                            spend 1
                            liftIO (Outbox.deliverPhase outbox request.request.attemptId step record) >>= either fatal pure
                          root arguments = void $ io $ execute Supervisor arguments
                          checks = Outbox.checksPath outbox
                          assertWorkspace captured = do
                            patch <- io $ capturePatch request.request.base
                            unless (Native.candidateMatchesPatch captured (Native.candidateIdentity captured) patch) $ reject "Workspace changed; propose and verify a new candidate"
                          comparison artifact revisions = do
                            requireBudget $ length revisions
                            (result, logs) <- io $ regression Workspace.Verify True request.request session.baseline session.id.unUUIDId (AE.toJSON artifact) [(case side of { Base -> "base"; Head -> "head" }, revisionText revision) | (side, revision) <- toList revisions] outbox
                            for_ result.receipts \receipt -> do
                              liftIO (Outbox.deliver outbox (Outbox.Check receipt) record) >>= either fatal pure
                              phase $ Observe receipt
                            io $ first ("Native regression did not produce usable evidence.\n" <>) <$> validateRegression result logs
                          describe message result = AE.object ["message" AE..= (message :: Text), "report" AE..= result.report]
                          fingerprint = \case Just (InjectedTest value) -> Just value; Just (RetainedTest value) -> Just value; (Nothing; Just ScriptCheck{}) -> Nothing
                          invoke invocation = do
                            let parsed :: (AE.Value -> AET.Parser value) -> Flow value
                                parsed parser = either (reject . toText) pure $ AET.parseEither parser invocation.arguments
                            case invocation.name of
                              Policy.ReproduceIssue -> do
                                progress >>= \case NeedsReproduction -> pass; (Reproduced{}; Captured{}; Checked{}) -> reject "A regression is already frozen for this run"
                                ReproductionInput script failureMessage patch benchmark <- parsed AE.parseJSON
                                testPatch <- case patch of
                                  InlinePatch text -> pure text
                                  FileContents files -> io $ first Workspace.testPatchErrorText <$> Workspace.renderTestPatch checkout.directory (revisionText checkout.base) files
                                  PatchFile path -> do
                                    text <- io $ readGuest path
                                    when (BS.length (encodeUtf8 text) > 262144) $ reject "Regression patch file exceeds its 256 KiB limit"
                                    pure text
                                when (T.null testPatch || T.length testPatch > 262144) $ reject "Regression patch must be nonempty and within its limit"
                                -- Through the smart constructor: the admission verdict binds to this artifact after a JSON round trip.
                                either reject pure $ Native.checkFixDiff testPatch
                                artifact <- either reject pure $ Workspace.mkTestArtifact script testPatch failureMessage benchmark
                                requireBudget 1
                                admitted <- liftIO $ tryAny $ callbacks.admit artifact
                                rationale <- case admitted of
                                  Left failure -> maybe (liftIO $ throwIO failure) (throwE . Paused) $ asPause failure
                                  Right response -> spend 1 >> either reject pure response
                                when (T.null $ T.strip rationale) $ reject "Host admission requires a recorded rationale"
                                liftIO $ Native.retainAdmission checks request artifact rationale
                                result <- comparison artifact $ (Base, checkout.base) :| []
                                receipt <- case result.receipts of
                                  [receipt] | receipt.side == Base && receipt.status == Failed && isJust (fingerprint receipt.regression) -> pure receipt
                                  _ -> reject "The admitted regression did not fail on base; source edits remain locked"
                                io $ copy (checks </> toString receipt.checkId.toText </> "test.patch") "/run/monoscope-admitted-test.patch"
                                case receipt.regression of
                                  Just RetainedTest{} -> pass
                                  (Nothing; Just ScriptCheck{}; Just InjectedTest{}) -> root $ "/usr/bin/git" :| ["-c", "core.hooksPath=/dev/null", "apply", "--recount", "--index", "/run/monoscope-admitted-test.patch"]
                                root $ "/bin/chown" :| ["-hR", "1000:1000", "/workspace"]
                                advance $ Reproduced $ Reproduction artifact receipt
                                pure $ describe "Regression reproduced and frozen. Source editing is now available." result
                              Policy.ProposeFix -> do
                                artifact <-
                                  progress >>= \case
                                    NeedsReproduction -> reject "Reproduce the issue before proposing a fix"
                                    Reproduced artifact -> pure artifact
                                    Captured artifact _ -> pure artifact
                                    Checked artifact captured _ _ -> advance (Captured artifact captured) $> artifact
                                cause <- parsed $ AE.withObject "Fix proposal" (AE..: "rootCause")
                                requireBudget 2
                                spend 1
                                snapshot <- io $ capturePatch request.request.base
                                patch <- either reject pure $ Native.mkCandidatePatch snapshot cause
                                captured <- io $ Native.captureCandidate checks request checkout.directory patch
                                phase $ Native.candidateStep captured
                                advance $ Captured artifact captured
                                pure $ AE.toJSON captured
                              Policy.VerifyFix -> do
                                (artifact, captured) <-
                                  progress >>= \case
                                    Captured artifact captured -> pure (artifact, captured)
                                    Checked artifact captured _ _ -> pure (artifact, captured)
                                    (NeedsReproduction; Reproduced{}) -> reject "Capture a candidate after reproduction first"
                                advance $ Captured artifact captured
                                assertWorkspace captured
                                result <- comparison artifact.artifact $ (Base, checkout.base) :| [(Head, Native.candidateRevision captured)]
                                (baseline, receipt) <- case result.receipts of
                                  [baseline, candidate]
                                    | baseline.side == Base && baseline.status == Failed && candidate.side == Head && candidate.status == Passed
                                    , Just RetainedTest{} <- candidate.regression
                                    , baseline.checkId == candidate.checkId && fingerprint baseline.regression == fingerprint candidate.regression ->
                                        pure (baseline, candidate)
                                  _ -> reject $ "Candidate verification did not establish a failing base and passing retained test.\n" <> decodeUtf8 (AE.encode result.report)
                                advance $ Checked artifact captured baseline receipt
                                pure $ describe "Frozen regression fails on base and passes on the candidate with its test retained." result
                              (Policy.RunRegression; Policy.RecordProof; Policy.PlanProofs; Policy.QueryTelemetry; Policy.FetchUrl; Policy.ListIssues; Policy.ListMonitors; Policy.SubmitFix; Policy.SubmitAdmission; Policy.SubmitFixReview; Policy.RecallKnowledge; Policy.RememberKnowledge; Policy.ListProjectMemory; Policy.ReadProjectMemory; Policy.WriteProjectMemory; Policy.SubmitReview) -> reject "This tool is not a fix workflow operation"
                          finish summary = do
                            (captured, receipt) <-
                              progress >>= \case
                                Checked _ captured _ receipt -> pure (captured, receipt)
                                (NeedsReproduction; Reproduced{}; Captured{}) -> reject "Capture and verify a source fix before submission"
                            assertWorkspace captured
                            either reject pure $ Native.candidateResult captured receipt summary
                       in FixActions invoke finish
                    reviewSides :: Request "pr_review" -> [(Text, Text)]
                    reviewSides request
                      | Just ProofHooks{scope = SetupHead} <- callbacks.proofs
                      , request.base == request.head =
                          [("head", request.head)]
                      | otherwise = [("base", request.base), ("head", request.head)]
                    runComparison request outbox identifier invocation = active $ \session -> runExceptT do
                      (result, logs) <- ExceptT $ regression Workspace.Verify True request session.baseline identifier invocation.arguments (reviewSides request) outbox
                      for_ result.receipts $ \receipt -> ExceptT $ Outbox.deliver outbox (Outbox.Check receipt) record
                      (.report) <$> ExceptT (validateRegression result logs)

                    -- The model's command is never trusted to report its own result: the host
                    -- replays it on the pinned revisions and keeps only what asciinema recorded.
                    recordProof checkout request outbox invocation hooks =
                      proofArgs hooks invocation.arguments >>= \case
                        Left err -> pure $ Left err
                        Right (supplied, regressionScript) -> do
                          let commandWords = words supplied.shellCommand
                              normalized = unwords commandWords
                              browser = "proof-browser " `T.isInfixOf` normalized
                              setup =
                                (supplied.setup >>= guarded (not . T.null . T.strip)) <|> case hooks.scope of
                                  ReviewPair ready -> guard browser *> ready
                                  SetupHead -> Nothing
                              proof = supplied{setup} :: ProofArgs
                              -- A requested replay still needs its own pinned source check.
                              commandHash = nativeKey (proof.shellCommand, proof.benchmark)
                              pathHash = maybe (nativeKey proof.testPath) (\script -> nativeKey (proof.testPath, script.testBlob)) regressionScript
                              attempt = (toText $ nativeKey setup, toText commandHash, toText pathHash)
                          previous <- readIORef lastInconclusive
                          known <- List.lookup attempt <$> readIORef proofAttempts
                          allowed <- allowance
                          if
                            | browser && isNothing setup -> pure $ Left "Browser proofs start in fresh VMs. Please provide setup that starts the app and writes /tmp/proof/app-url."
                            | isNothing setup
                            , isJust proof.testPath
                            , "$(cabal list-bin " `T.isInfixOf` normalized
                            , not $ any (`T.isInfixOf` normalized) ["cabal build", "cabal test", "cabal run", "make "] ->
                                pure $ Left "Each recording starts in a fresh VM. cabal list-bin only locates a binary. Please provide setup that runs cabal build for the test target on both revisions after the PR test is applied."
                            | isNothing setup && sourcesFixture supplied.shellCommand ->
                                pure $ Left "Each recording starts in a fresh VM. Please provide setup that creates the sourced file in this call or remove the source command."
                            | Just (PullRequest, key) <- known -> pure $ Left $ "These inputs were already recorded as " <> key <> ". Cite it for the behavior it demonstrates. Add a fixture or assertion to test a different claim."
                            | maybe False ((== AgentError) . fst) known || fmap fst previous == Just attempt -> pure $ Left "This exact setup and command already produced inconclusive evidence. Fix the fixture, role or locator before retrying, or report the claim unverified."
                            | Left refused <- allowed -> pure $ Left refused
                            | otherwise -> do
                                taken <- atomicModifyIORef' proofCount \n -> (n + 1, n)
                                if taken >= proofBudget
                                  then pure $ Left "Proof budget exhausted; cite the proofs already recorded"
                                  else do
                                    let covered = proof.claim :| fold proof.covers
                                    hooks.progress $ Started covered
                                    recorded <- recordSides checkout request outbox proof (regressionScript >>= (.testBlob)) hooks previous attempt
                                    case recorded of
                                      Right (fault, key, _) | fault /= Ours -> modifyIORef' proofAttempts ((attempt, (fault, key)) :)
                                      -- Refund setup and infrastructure failures up to setupRepairs.
                                      _ -> whenM (atomicModifyIORef' repairs \n -> (n - 1, n > 0)) $ atomicModifyIORef' proofCount \n -> (n - 1, ())
                                    writeIORef lastInconclusive $ case recorded of
                                      Right (AgentError, _, _) -> Just (attempt, proof.claim)
                                      _ -> Nothing
                                    whenLeft_ recorded $ const $ hooks.progress $ Unproved covered
                                    pure $ (\(_, _, response) -> response) <$> recorded
                    recordSides checkout request outbox proof expectedBlob hooks previous attempt =
                      let exported = guarded (not . T.null) $ T.concat ["export " <> key <> "=" <> shellQuote value <> "\n" | (key, value) <- hooks.environment]
                          -- Setup logs reach the agent and later reviews' prompts; the values they were given must not. Values
                          -- short enough to be flags or ports are no secret, and replacing them would garble the log.
                          secrets = sortOn (Down . T.length) $ filter ((>= 8) . T.length) $ map snd hooks.environment
                          redact = Media.redactSecrets secrets
                       in active \session -> runExceptT do
                            -- With credentials exported, the agent gets only the redacted summary: a raw log can carry a
                            -- value inside the base64 recording, where no literal redaction reaches.
                            -- Each proof is its own comparison session, so proofs never spend the checks' verdict budget.
                            frozen <- traverse (ExceptT . Checkout.proofTestPatch checkout expectedBlob) proof.testPath
                            let patch = frozen >>= snd
                                recordedCommand = foldMap (\path -> "echo " <> shellQuote ("PR test on both revisions: " <> path) <> "\n") proof.testPath <> proof.shellCommand
                            proofSession <- lift UUID4.nextRandom
                            (result, logs) <- ExceptT $ regression (maybe Workspace.Verify Workspace.TimeProof proof.benchmark) (null hooks.environment) request session.baseline proofSession (proofArtifact (exported <> proof.setup) recordedCommand patch) (reviewSides request) outbox
                            for_ result.receipts \receipt -> ExceptT $ Outbox.deliver outbox (Outbox.Check receipt) record
                            -- A setup that failed records nothing, so its error is kept for the next attempt to repair. The hooks
                            -- run review effects, which only this thread may unlift, so it happens before the sides render.
                            for_ proof.setup \setup -> when (any (\r -> r.side == Head && r.status `elem` [Passed, Failed]) result.receipts)
                              $ for_ (listToMaybe [path | (logged, path, _) <- logs, logged == Workspace.Head]) \logFile -> do
                                reach <- Media.setupReach . redact . decodeUtf8 <$> readFileBS logFile
                                for_ (reach >>= (.failure)) $ lift . hooks.setupFailed setup
                            -- Both sides render at once; each is an agg and ffmpeg pass under the review lease.
                            recorded <-
                              ExceptT $ sequence <$> forConcurrently result.receipts \receipt -> runExceptT do
                                let side = case receipt.side of Base -> Workspace.Base; Head -> Workspace.Head
                                logFile <- maybe (throwE "The proof log was not retained") pure $ listToMaybe [path | (logged, path, _) <- logs, logged == side]
                                logBytes <- readFileBS logFile
                                let reach = guard (isJust proof.setup && receipt.status `elem` [Passed, Failed]) *> Media.setupReach (redact $ decodeUtf8 logBytes)
                                (raw, output) <- except $ bimap redact (fmap redact) $ Media.proofCast logBytes
                                cast <- except $ Media.redactCast secrets raw
                                let browser = Media.browserMedia logBytes
                                    -- Logged in as every role and a browser passed on the head (a smoke run or a browser proof): browser ready.
                                    browserPassed = "proof-browser-smoke: ok" `T.isInfixOf` output || (receipt.side == Head && receipt.exitCode == Just 0 && isJust browser.video)
                                    reached = (\r -> if r.stage == SessionsReady && browserPassed then r{stage = BrowserReady} else r) <$> reach
                                    environmentFailed = failedEnvironment reach output
                                (clip, window) <- except $ Media.clipCast proof.highlight cast
                                (gif, mp4, card) <- ExceptT $ maybe (Media.renderProof clip cast) (Media.renderVideo browser.page browser.chapters) browser.video
                                -- Screenshots are the stills; without them, a plain terminal recording is one card.
                                let shots = if null browser.shots then [(T.take 80 proof.claim, png) | Just png <- [card]] else browser.shots
                                let summary = AE.object ["setup" AE..= fmap (\r -> AE.object ["reached" AE..= show @Text r.stage, "seconds" AE..= r.seconds, "roles" AE..= r.roles]) reached, "side" AE..= receipt.side, "revision" AE..= receipt.revision, "status" AE..= receipt.status, "exitCode" AE..= receipt.exitCode, "clip" AE..= (window <$ guard @Maybe (isNothing browser.video)), "output" AE..= T.takeEnd 3000 output, "screenshots" AE..= map fst shots, "video" AE..= isJust browser.video, "advice" AE..= Media.proofAdvice browser.shots card output]
                                pure ((ProofMedia{side = receipt.side, revision = receipt.revision, exitCode = receipt.exitCode, cast, gif, mp4, browser = isJust browser.video, shots, chapters = browser.chapters, setup = reached}, (environmentFailed, output)), summary)
                            let (contrasted, contrast) = Media.contrastSides $ map (fst . fst) recorded
                                observations = [(receipt.status, environmentFailed, output) | (receipt, ((_, (environmentFailed, output)), _)) <- zip result.receipts recorded]
                                timing = case result.receipts of
                                  [base, headCheck] | base.side == Base && headCheck.side == Head && base.status == Passed && headCheck.status == Passed -> Workspace.measuredChange base.runtime headCheck.runtime
                                  _ -> Nothing
                                fault = case proofFault observations of
                                  PullRequest | isJust proof.benchmark && isNothing timing -> AgentError
                                  verdict -> verdict
                            sides <- maybe (throwE "The proof recorded no revision") pure $ nonEmpty contrasted
                            key <- ExceptT $ hooks.save ProofScript{claim = proof.claim, command = proof.shellCommand, testPath = proof.testPath, testBlob = fst <$> frozen, benchmark = proof.benchmark, timing, setup = proof.setup} fault sides
                            lift $ hooks.progress $ Recorded (proof.claim :| fold proof.covers) key
                            let outputs = map (snd . snd . fst) recorded
                                signals = [token | token <- ["locator", "fixture", "missing", "seed", "unauthorized", "forbidden", "401", "403", "role", "login", "not found", "connection refused", "econnrefused", "permission denied"], any (T.isInfixOf token . T.toLower) outputs]
                                retry = previous >>= retryClaim attempt
                            hints <-
                              lift
                                $ if
                                  | fault /= AgentError -> pure []
                                  | any (T.isInfixOf "ambiguous target" . T.toLower) outputs -> pure ["Read the package manifest and select a qualified package:test:suite target on both revisions."]
                                  | any (\o -> all (\term -> term `T.isInfixOf` T.toLower o) ["locator", "element is not visible"]) outputs -> pure ["Use the visible label or role instead of clicking a hidden input. If still blocked, record an independent claim."]
                                  | any (isJust . testRunError . pure . (Passed,)) outputs -> pure ["Check the test selector and file on both revisions before retrying."]
                                  | null signals && isNothing retry -> pure []
                                  | otherwise -> hooks.advise $ DiagnoseProof proof.claim signals retry
                            pure
                              ( fault
                              , key
                              , AE.object
                                  $ ["recoveryHints" AE..= hints | not (null hints)]
                                  <> [ "key" AE..= key
                                     , "claim" AE..= proof.claim
                                     , "fault" AE..= fault
                                     , "sides" AE..= map snd recorded
                                     , "advice" AE..= contrast
                                     , "timing" AE..= timing
                                     , "note" AE..= case fault of
                                         PullRequest | Just times <- timing -> "The head was " <> (if times.headMedianNs < times.baseMedianNs then "faster" else "slower") <> " across 15 timed runs per side with identical output and separated timing intervals. Cite this key and the measured medians."
                                         PullRequest | SetupHead <- hooks.scope -> "Summarize this setup check without making a pull request claim."
                                         PullRequest -> "Cite this key in a claim. The PR author sees both recordings." :: Text
                                         AgentError | Just reason <- testRunError [(status, output) | (status, _, output) <- observations] -> reason
                                         AgentError | isJust proof.benchmark -> "Performance needs both commands to pass, identical output across runs and separated timing intervals. Check the workload or mark this claim unverified."
                                         AgentError -> "The setup or command was wrong on a side, or both sides failed the same way (see status and output), so this recording cannot show the pull request's effect; fix it and record again, or report the claim unverified."
                                         Ours -> "Monoscope's environment could not run this on either side (see setup and exit codes), so the pull request is not at fault: report claims that rest on it as blocked, never differs. Repairing the setup does not spend the proof budget."
                                     ]
                              )

                    receive :: Maybe Checkout.Prepared -> Maybe GuestSession -> Int -> Int -> Maybe (Accepted result) -> IO (Either Text result)
                    receive supplied guestSession remaining submissions accepted = do
                      message <- (AE.eitherDecodeStrict >=> AET.parseEither parseMessage) <$> BS.hGetLine (getStdout process)
                      -- A spent budget answers the call instead of discarding the review: the agent gets three
                      -- more turns to submit what it has (it had evidence; the whole run used to fail and retry).
                      let overBudget
                            | remaining > -3 = writeMessage (Left @Text @AE.Value "Query budget spent: submit your result now with the evidence you already have.") >> receive supplied guestSession (remaining - 1) submissions Nothing
                            | otherwise = pure $ Left "Review agent exceeded its query budget"
                      case message of
                        Left _ -> pure $ Left "Review agent returned an invalid protocol message"
                        Right (Left receipt) -> do
                          let phase = case receipt of Outbox.Phase _ -> True; (Outbox.Call{}; Outbox.Usage{}; Outbox.Allocation{}; Outbox.Check{}) -> False
                              invalidates = case receipt of Outbox.Check _ -> True; Outbox.Phase _ -> True; (Outbox.Call{}; Outbox.Usage{}; Outbox.Allocation{}) -> False
                          if phase && remaining <= 0
                            then pure $ Left "Review agent exceeded its query budget"
                            else do
                              prepared <- case (task, receipt, guestSession) of
                                (SourceTask{}, Outbox.Call{}, Nothing) -> fmap (const $ Just SourceReady) <$> runExceptT protectWorkspace
                                (SourceTask{}, Outbox.Call{}, Just _) -> pure $ Right guestSession
                                ((SourceTask{}, Outbox.Usage{}, _); (SourceTask{}, Outbox.Allocation{}, _); (SourceTask{}, Outbox.Check{}, _); (SourceTask{}, Outbox.Phase{}, _)) -> pure $ Right guestSession
                                ((PatchTask{}, _, _); (SourcePatchTask{}, _, _)) -> pure $ Right guestSession
                                ((AdvisoryTask{}, _, _); (FixTask{}, _, _); (AdmissionTask{}, _, _); (PeerTask{}, _, _)) -> pure $ Right guestSession
                              case prepared of
                                Left failure -> writeMessage (Left failure :: Either Text ()) $> Left failure
                                Right ready -> do
                                  saved <- maybe (record receipt) (\outbox -> Outbox.acknowledge outbox receipt record) journal
                                  writeMessage saved
                                  case saved of
                                    Left failure | not phase -> pure $ Left failure
                                    _ -> receive supplied ready (remaining - bool 0 1 phase) submissions (if invalidates then Nothing else accepted)
                        Right (Right (Checkout ())) -> case (supplied, artifactStore) of
                          (Nothing, Just configured) -> do
                            prepared <- Checkout.withCheckout configured source \fetched evidence _ -> do
                              hint <- Checkout.hints role fetched
                              let checkout = fetched{Checkout.policy = Policy.policy role (revisionText fetched.base) (revisionText fetched.head) (fetched.rootInstructions <> hint)}
                                  deliver ready readySession = (writeMessage (Right ready :: Either Text Checkout.Prepared) >> receive (Just ready) readySession remaining submissions accepted) `finally` stop
                                  own :: Request run -> Maybe (UUIDId "guest_image") -> Guest.Setup -> Maybe Checkout.Envelope -> Guest.Host -> IO (Either Text result)
                                  own request expected setup envelope worker = case Workspace.mkRevision (revisionText checkout.head) of
                                    Left failure -> pure $ Left failure
                                    Right revision -> do
                                      lease <- either (fail . toString) (pure . Guest.Lease configured.cacheDir) $ Workspace.mkRequest request.projectId request.repository request.base expected
                                      let allocate receipt = do
                                            saved <- maybe (record $ Outbox.Allocation receipt) (\outbox -> Outbox.deliver outbox (Outbox.Allocation receipt) record) journal
                                            either (fail . toString) pure saved
                                          retain receipt = for_ journal $ \outbox -> Outbox.retain outbox $ Outbox.Allocation receipt
                                      join <$> Guest.withGuest (case role of (Policy.Admission; Policy.Peer) -> Workspace.Child; (Policy.Patch; Policy.SourcePatch; Policy.Source; Policy.Advisory; Policy.Fix) -> Workspace.Parent) worker{Guest.shape = request.shape} expected checkout.directory revision (maybe (Guest.Fresh setup) (Guest.ResumeSession . (.guest)) paused) (Just lease) request.attemptId allocate retain \session -> do
                                        writeIORef guest $ Just session
                                        initialized <- case task of
                                          FixTask _ job -> case (journal, savedFix) of
                                            (Nothing, _) -> pure $ Left "Fix execution requires a durable outbox"
                                            (Just _, Just saved) -> runExceptT do
                                              progress <- traverse (ExceptT . Native.restoreCandidate configured job checkout.directory) saved.progress
                                              let reproduction = case progress of NeedsReproduction -> Nothing; Reproduced value -> Just value; Captured value _ -> Just value; Checked value _ _ _ -> Just value
                                              for_ reproduction \value -> ExceptT $ Native.verifyReproduction configured job value.artifact value.baseline
                                              case progress of
                                                Checked _ captured baseline candidate -> ExceptT $ Native.verifyComparison configured job.request.repository captured baseline candidate
                                                (NeedsReproduction; Reproduced{}; Captured{}) -> pass
                                              pure $ Just $ FixReady $ FixSession saved.id session.baseline progress
                                            (Just outbox, Nothing) -> do
                                              saved <- Outbox.deliverPhase outbox job.request.attemptId RestartReproduction record
                                              identifier <- UUIDId <$> UUID4.nextRandom
                                              pure $ saved $> Just (FixReady $ FixSession identifier session.baseline NeedsReproduction)
                                          SourceTask{} -> pure $ Right $ Just SourceReady
                                          AdmissionTask{} -> pure $ Right $ Just AdmissionReady
                                          (PatchTask{}; SourcePatchTask{}) -> pure $ Right Nothing
                                          (AdvisoryTask{}; PeerTask{}) -> pure $ Right Nothing
                                        either (pure . Left) (deliver checkout{Checkout.cache = Just session.cache, Checkout.guest = Just session.skills, Checkout.envelope = envelope}) initialized
                              case host of
                                Nothing -> deliver checkout guestSession
                                Just worker -> case task of
                                  PatchTask{} -> deliver checkout guestSession
                                  SourcePatchTask{} -> deliver checkout guestSession
                                  SourceTask request -> own request Nothing Guest.LockForReproduction Nothing worker
                                  AdvisoryTask _ request -> own request Nothing Guest.Explore Nothing worker
                                  FixTask _ job -> own job.request (Just job.imageBuildId) Guest.LockForReproduction Nothing worker
                                  AdmissionTask _ job -> either (pure . Left) (\setup -> own job.fix.request (Just job.fix.imageBuildId) setup (Just $ Checkout.Artifact job.artifact) worker) $ Guest.admissionSetup job.artifact
                                  PeerTask _ job -> own job.fix.request (Just job.fix.imageBuildId) (Guest.ReviewEvidence evidence) (Just $ Checkout.Result job.artifacts.result) worker
                            pure $ join prepared
                          _ -> pure $ Left "Repository checkout was unavailable or already supplied"
                        Right (Right (Tool invocation))
                          | isNothing supplied -> pure $ Left "Tool invocation requires its repository checkout"
                          | invocation.name == Policy.RunRegression && validTool invocation -> do
                              response <- case (task, journal) of
                                (AdvisoryTask _ request, Just outbox) -> runComparison request outbox verifierSession invocation
                                (SourceTask request, Just outbox) -> runComparison request outbox verifierSession invocation
                                ((AdvisoryTask{}, Nothing); (SourceTask{}, Nothing)) -> pure $ Left "Regression requires an authorized source review"
                                ((PatchTask{}, _); (SourcePatchTask{}, _)) -> pure $ Left "Regression requires an authorized source review"
                                ((FixTask{}, _); (AdmissionTask{}, _); (PeerTask{}, _)) -> pure $ Left "Regression requires an authorized source review"
                              when (isRight response) anticipate
                              writeMessage response
                              receive supplied guestSession remaining submissions Nothing
                          | invocation.name == Policy.PlanProofs && validTool invocation && remaining > 0 -> do
                              response <- case (task, callbacks.proofs, AET.parseEither (AE.withObject "Plan" (\o -> (,) <$> o AE..: "claims" <*> (o AE..:? "scriptKeys" AE..!= []))) invocation.arguments) of
                                (AdvisoryTask{}, Just hooks, Right (claims, scripts)) -> do
                                  hooks.progress (Planned claims)
                                  anticipate
                                  hints <- hooks.advise (CombineClaims claims scripts)
                                  pure $ Right $ AE.object $ ("planned" AE..= length claims) : ["suggestions" AE..= hints | not (null hints)]
                                (_, _, Left _) -> pure $ Left "Tool arguments do not match the host contract"
                                ((AdvisoryTask{}, Nothing, Right _); (SourceTask{}, _, Right _); (FixTask{}, _, Right _); (AdmissionTask{}, _, Right _); (PeerTask{}, _, Right _)) -> pure $ Left "Proof requires an authorized pull request review"
                                ((PatchTask{}, _, Right _); (SourcePatchTask{}, _, Right _)) -> pure $ Left "Proof requires an authorized pull request review"
                              -- Each plan edits the PR comment, so it spends the query budget like any other call.
                              writeMessage response
                              receive supplied guestSession (remaining - 1) submissions Nothing
                          | invocation.name == Policy.RecordProof && validTool invocation && remaining > 0
                          , Just checkout <- supplied -> do
                              -- Each attempt also spends the persisted query budget, which a resumed session keeps.
                              response <- case (task, journal, callbacks.proofs) of
                                (AdvisoryTask _ request, Just outbox, Just hooks) -> recordProof checkout request outbox invocation hooks
                                ((AdvisoryTask{}, _, _); (SourceTask{}, _, _); (FixTask{}, _, _); (AdmissionTask{}, _, _); (PeerTask{}, _, _)) -> pure $ Left "Proof requires an authorized pull request review"
                                ((PatchTask{}, _, _); (SourcePatchTask{}, _, _)) -> pure $ Left "Proof requires an authorized pull request review"
                              writeMessage response
                              receive supplied guestSession (remaining - 1) submissions Nothing
                          | invocation.name `elem` [Policy.ReproduceIssue, Policy.ProposeFix, Policy.VerifyFix] && validTool invocation -> case (task, supplied, journal, guestSession) of
                              (FixTask _ request, Just checkout, Just outbox, Just (FixReady session)) -> do
                                (outcome, current) <- State.runStateT (runExceptT $ (workflow request checkout outbox session).invoke invocation) (FlowState session.progress remaining)
                                let workflowState = Just $ FixReady session{progress = current.progress}
                                    continue response = writeMessage response >> receive supplied workflowState current.remaining submissions Nothing
                                case outcome of
                                  Left (Paused waiting) -> suspend current.remaining submissions Nothing workflowState >> throwPause waiting
                                  Left (Fatal failure) -> writeMessage (Left failure :: Either Text AE.Value) $> Left failure
                                  Left (ToolRejected failure) -> continue (Left failure)
                                  Right response -> continue (Right response)
                              ((FixTask{}, _, _, Nothing); (FixTask{}, _, _, Just AdmissionReady); (FixTask{}, _, _, Just SourceReady)) -> pure $ Left "Fix tools require an initialized issue-fix session"
                              (FixTask{}, Nothing, _, Just FixReady{}) -> pure $ Left "Fix tools require an initialized issue-fix session"
                              (FixTask{}, Just _, Nothing, Just FixReady{}) -> pure $ Left "Fix tools require an initialized issue-fix session"
                              ((PatchTask{}, _, _, _); (SourcePatchTask{}, _, _, _)) -> pure $ Left "Fix tools require an initialized issue-fix session"
                              ((SourceTask{}, _, _, _); (AdvisoryTask{}, _, _, _); (AdmissionTask{}, _, _, _); (PeerTask{}, _, _, _)) -> pure $ Left "Fix tools require an initialized issue-fix session"
                          | remaining > 0 -> do
                              let parsed :: (AE.Value -> AET.Parser value) -> (value -> IO (Either Text AE.Value)) -> IO (Either Text AE.Value)
                                  parsed parser = whenRight (Left "Tool arguments do not match the host contract") (AET.parseEither parser invocation.arguments)
                                  property :: AE.FromJSON value => AE.Key -> (value -> IO (Either Text AE.Value)) -> IO (Either Text AE.Value)
                                  property key = parsed $ AE.withObject "Tool arguments" (AE..: key)
                                  request = case invocation.name of
                                    Policy.QueryTelemetry -> parsed AE.parseJSON callbacks.respond
                                    Policy.FetchUrl -> property "url" fetchDocument
                                    Policy.ListIssues -> callbacks.knowledge OpenIssues
                                    Policy.ListMonitors -> callbacks.knowledge ServiceMonitors
                                    Policy.RecallKnowledge -> property "service" $ callbacks.knowledge . Recall
                                    Policy.RememberKnowledge -> parsed AE.parseJSON $ callbacks.knowledge . Remember
                                    Policy.ListProjectMemory -> parsed Memory.parsePageQuery $ callbacks.knowledge . ProjectMemory . maybe Memory.List Memory.Search
                                    Policy.ReadProjectMemory -> property "pageId" $ callbacks.knowledge . ProjectMemory . Memory.Read
                                    Policy.WriteProjectMemory -> parsed AE.parseJSON $ callbacks.knowledge . ProjectMemory . Memory.Write
                                    (Policy.RunRegression; Policy.RecordProof; Policy.PlanProofs; Policy.SubmitFix; Policy.ReproduceIssue; Policy.ProposeFix; Policy.VerifyFix; Policy.SubmitAdmission; Policy.SubmitFixReview; Policy.SubmitReview) -> pure $ Left "This tool requires a native workflow handler"
                              response <- pause remaining submissions guestSession $ if validTool invocation then request else pure $ Left "Tool is unavailable or its arguments violate the host contract"
                              writeMessage response
                              receive supplied guestSession (remaining - 1) submissions Nothing
                          | otherwise -> overBudget
                        Right (Right (Query query))
                          | remaining > 0 -> callbacks.respond query >>= writeMessage >> receive supplied guestSession (remaining - 1) submissions Nothing
                          | otherwise -> overBudget
                        Right (Right (Knowledge requestKnowledge))
                          | remaining > 0 -> callbacks.knowledge requestKnowledge >>= writeMessage >> receive supplied guestSession (remaining - 1) submissions Nothing
                          | otherwise -> overBudget
                        Right (Right (Admit artifact))
                          | isNothing supplied && isJust artifactStore -> pure $ Left "Review agent has not acquired its repository checkout"
                          | remaining > 0 -> do
                              admitted <- callbacks.admit artifact
                              saved <- case (task, admitted) of
                                (FixTask _ request, Right rationale)
                                  | not (T.null $ T.strip rationale) -> for_ journal (\outbox -> Native.retainAdmission (Outbox.checksPath outbox) request artifact rationale) $> admitted
                                  | otherwise -> pure $ Left "Host admission requires a recorded rationale"
                                (FixTask{}, Left _) -> pure admitted
                                ((PatchTask{}, _); (SourcePatchTask{}, _)) -> pure admitted
                                ((SourceTask{}, _); (AdvisoryTask{}, _); (AdmissionTask{}, _); (PeerTask{}, _)) -> pure admitted
                              writeMessage saved
                              receive supplied guestSession (remaining - 1) submissions Nothing
                          | otherwise -> overBudget
                        Right (Right (Guest operation)) -> do
                          response <- active $ \session -> session.operate operation
                          writeMessage response
                          receive supplied guestSession remaining submissions Nothing
                        Right (Right (Validate draft))
                          | FixTask _ request <- task
                          , Just checkout <- supplied
                          , Just outbox <- journal
                          , Just (FixReady session) <- guestSession
                          , submissions > 0 ->
                              case AE.fromJSON @(Native.FixOutcome Native.FixSummary) draft of
                                AE.Error _ -> writeMessage (Left "Fix summary does not match the host contract" :: Either Text AE.Value) >> receive supplied guestSession remaining (submissions - 1) Nothing
                                AE.Success (Native.Unfixed blocker) -> do
                                  checked <- case callbacks.validate of
                                    StructuredDraft validate -> let unfixed = AE.toJSON $ Native.Unfixed @FixResult blocker in fmap (Accepted draft unfixed) <$> pause remaining submissions guestSession (validate unfixed)
                                  writeMessage $ void checked
                                  receive supplied guestSession remaining (submissions - 1) $ rightToMaybe checked
                                AE.Success (Native.Fixed summary) -> do
                                  (outcome, current) <- State.runStateT (runExceptT $ (workflow request checkout outbox session).finish summary) (FlowState session.progress remaining)
                                  let workflowState = Just $ FixReady session{progress = current.progress}
                                  checked <- case outcome of
                                    Left (ToolRejected failure) -> pure $ Left failure
                                    Left (Fatal failure) -> pure $ Left failure
                                    Left (Paused waiting) -> suspend current.remaining submissions Nothing workflowState >> throwPause waiting
                                    Right result -> case callbacks.validate of
                                      StructuredDraft validate -> let fixed = AE.toJSON $ Native.Fixed result in fmap (Accepted draft fixed) <$> pause current.remaining submissions workflowState (validate fixed)
                                  writeMessage $ void checked
                                  receive supplied workflowState current.remaining (submissions - 1) $ rightToMaybe checked
                          | isNothing supplied && isJust artifactStore -> pure $ Left "Review agent has not acquired its repository checkout"
                          | SourceTask{} <- task, isJust artifactStore, Just SourceReady <- guestSession, submissions > 0 -> accept
                          | SourceTask{} <- task, isJust artifactStore -> pure $ Left "Source review requires a protected workspace and remaining submission budget"
                          | AdmissionTask{} <- task, isJust artifactStore, Just AdmissionReady <- guestSession, submissions > 0 -> accept
                          | AdmissionTask{} <- task, isJust artifactStore -> pure $ Left "Admission requires an initialized workspace and remaining submission budget"
                          | submissions > 0 -> accept
                          | otherwise -> pure $ Left "Review agent exceeded its submission budget"
                          where
                            accept = do
                              attempts <- readIORef proofCount
                              inconclusive <- readIORef lastInconclusive
                              repair <- runMaybeT do
                                guard $ submissions == submissionLimit && remaining > 0 && attempts < proofBudget
                                hooks <- hoistMaybe callbacks.proofs
                                requested <- lift $ hooks.firstDraft draft
                                if attempts == 1 && isJust inconclusive
                                  then pure $ "Your only proof was inconclusive. Use its output to correct the command or setup and record again. " <> fromMaybe "If blocked, explain why the claim is unverified." requested
                                  else hoistMaybe requested
                              when (isJust repair) anticipate
                              checked <- case callbacks.validate of
                                StructuredDraft validate -> maybe (validate draft) (pure . Left) repair
                                DraftText{} -> pure $ Left "Review submission requires structured validation"
                              writeMessage $ void checked
                              receive supplied guestSession remaining (submissions - 1) $ either (const Nothing) (Just . Accepted draft draft) checked
                        Right (Right (ValidateText raw)) -> case (callbacks.validate, supplied) of
                          (DraftText validate, Just _) | submissions > 0 -> do
                            checked <- validate raw
                            writeMessage $ void checked
                            receive supplied guestSession remaining (submissions - 1) $ either (const Nothing) (Just . Accepted (AE.String raw) (AE.String raw)) checked
                          (DraftText{}, _) -> pure $ Left "Text submission requires a prepared patch comparison and remaining budget"
                          (StructuredDraft{}, _) -> pure $ Left "Text submission requires a prepared patch comparison and remaining budget"
                        Right (Right (Suspend ())) -> case (retention, accepted) of
                          (Nothing, Nothing) -> writeMessage (Left "Session retention is not configured" :: Either Text ()) $> Left "Session retention is not configured"
                          _ -> do
                            suspend remaining submissions ((.validated) <$> accepted) guestSession
                            writeMessage (Right () :: Either Text ())
                            case accepted of
                              Just checked -> pure $ Right checked.result
                              Nothing -> case role of
                                (Policy.Admission; Policy.Peer) -> throwIO ProviderWait
                                (Policy.Patch; Policy.SourcePatch; Policy.Source; Policy.Advisory; Policy.Fix) -> pure $ Left "Review session interrupted; retry its retained request"
                        Right (Right (Result draft)) -> case accepted of
                          Just checked | checked.submission == draft -> do
                            status <- waitExitCode process
                            if status == ExitSuccess then persist (Finished checked.validated) $> Right checked.result else pure $ Left "Review agent did not produce a validated result"
                          _ -> pure $ Left "Review agent returned an unvalidated draft"
                ( do
                    writeMessage payload
                    receive Nothing Nothing (maybe (queryLimit task) (unrefine . (.remaining)) paused) (maybe submissionLimit (unrefine . (.submissions)) paused) Nothing
                  )
                  `finally` stop
        -- Replay persisted work before starting a child, fetching source or calling a model.
        outcome <- tryAny $ Timeout.timeout (budget * 1000000) $ withJournal \journal -> do
          recovered <- maybe (pure $ Right ()) (`Outbox.replay` record) journal
          case recovered of
            Left message -> pure $ Left message
            Right () -> do
              let retain :: forall context. (AE.FromJSON context, AE.ToJSON context) => SessionIdentity IO context -> [FilePath] -> DraftValidator 'JsonDraft result -> IO (Either Text result)
                  retain Isolated _ _ = runChild journal Nothing
                  retain (Retained root capture) key (StructuredDraft validate) = case journal of
                    Nothing -> fail "Retained sessions require a durable outbox"
                    Just outbox -> do
                      directory <- Outbox.privateDirectory (Outbox.outboxPath outbox) $ ["sessions", toString root.toText] <> key
                      stored <- readNativeCheckpoint @context directory
                      for_ stored \checkpoint -> unless (checkpoint.input == input) $ fail "Native continuation does not match the original request"
                      let persist progress = capture >>= Native.writePrivateArtifact directory "checkpoint.json" . AE.encode . NativeCheckpoint input progress
                          -- pi-otel names a conversation after its transcript's file, so a routine run's sessions share one.
                          begin saved = runChild journal $ Just $ RetainedSession directory (toString root.toText <> ".jsonl") persist saved
                      case stored of
                        Nothing -> begin Nothing
                        Just NativeCheckpoint{progress = Waiting saved} -> case role of
                          Policy.Fix -> fail "Fix continuation has no verified workflow state"
                          (Policy.Patch; Policy.SourcePatch; Policy.Source; Policy.Advisory; Policy.Admission; Policy.Peer) -> begin $ Just $ AnalysisSuspended saved
                        Just NativeCheckpoint{progress = FixWaiting saved workflow} -> case role of
                          Policy.Fix -> begin $ Just $ FixSuspended saved workflow
                          (Policy.Patch; Policy.SourcePatch; Policy.Source; Policy.Advisory; Policy.Admission; Policy.Peer) -> fail "Analysis continuation contains a fix workflow"
                        Just NativeCheckpoint{progress = Finished draft} -> validate draft <* pruneNativeSnapshots directory Nothing
              case task of
                AdvisoryTask selected _ -> retain selected [] callbacks.validate
                FixTask selected _ -> retain selected [] callbacks.validate
                AdmissionTask selected request -> retain selected [nativeKey request.artifact] callbacks.validate
                PeerTask selected request -> retain selected [nativeKey request.artifacts] callbacks.validate
                PatchTask{} -> runChild journal Nothing
                SourcePatchTask{} -> runChild journal Nothing
                SourceTask{} -> runChild journal Nothing

        case outcome of
          Left err
            | Just waiting <- fromException @AgentAwaitingReview err -> throwIO waiting
            | Just ProviderWait <- fromException @NativePause err -> case role of
                (Policy.Admission; Policy.Peer) -> throwIO ProviderWait
                (Policy.Patch; Policy.SourcePatch; Policy.Source; Policy.Advisory; Policy.Fix) -> pure $ Left "Native child session interrupted; retry its retained request"
            -- The child closed its stdout: it stopped (gave up, crashed or was killed) without submitting.
            | Just closed <- fromException err, isEOFError closed -> pure $ Left "Review agent exited without submitting a result"
            | otherwise -> pure $ Left $ "Review agent could not be executed: " <> T.take 300 (toText $ displayException err)
          Right Nothing -> pure $ Left "Review agent exceeded its time budget"
          Right (Just result) -> pure result


-- The durable manifest owns its live generation; cleanup cannot undo a saved result.
pruneNativeSnapshots :: FilePath -> Maybe (UUIDId "native_checkpoint") -> IO ()
pruneNativeSnapshots directory retained = void $ tryIOError do
  files <- listDirectory directory
  for_ files \filename -> for_ (UUID.fromString filename) \identifier ->
    unless (Just (UUIDId identifier) == retained) $ removePathForcibly $ directory </> filename


-- | No checkpoint means nothing to resume. A run killed (deploy, timeout) before its first
-- checkpoint leaves a transcript and maybe an unreferenced snapshot; failing on them retried every
-- such job forever ("Native continuation manifest is missing", ~120 fix jobs a day). The fresh
-- start already discards the transcript, so orphaned snapshots go too.
--
-- >>> withSystemTempDirectory "native" \d -> writeFileText (d </> "run.jsonl") "" >> (,) <$> (isNothing <$> readNativeCheckpoint @AE.Value d) <*> listDirectory d
-- (True,["run.jsonl"])
readNativeCheckpoint :: AE.FromJSON context => FilePath -> IO (Maybe (NativeCheckpoint context))
readNativeCheckpoint directory =
  doesFileExist (directory </> "checkpoint.json") >>= \case
    False -> Nothing <$ pruneNativeSnapshots directory Nothing
    True -> Native.readPrivateArtifact directory "checkpoint.json" (16 * 1048576) >>= either (const $ fail "Invalid native continuation") (pure . Just) . AE.eitherDecodeStrict


runCodeReviewTest :: IOE :> es => (Request "pr_review" -> Either Text Text) -> (FixRequest -> Either Text (Native.FixOutcome FixResult)) -> (AdmissionRequest -> Either Text AdmissionDecision) -> (ArtifactRequest -> Either Text [Text]) -> (ArtifactRequest -> Either Text Explanation) -> (FixReviewRequest -> Either Text FixReviewDecision) -> Eff (CodeReview ': es) a -> Eff es a
runCodeReviewTest respond respondFix respondAdmission respondArtifacts respondExplanation respondReview = interpret \env -> \case
  ReadSessionContext _ _ -> pure $ Right Nothing
  ReviewRepository _ request _ _ _ _ _ _ _ check -> localSeqUnliftIO env $ \unlift -> checked (respond request) (first (const "Review agent returned invalid review JSON") . AE.eitherDecodeStrict . encodeUtf8) (unlift . check)
  ReviewSource mode request _ _ _ _ check -> localSeqUnliftIO env $ \unlift ->
    checked (respond request) (case mode of BoundedPatch -> Right . ProviderText; CheckoutHarness -> fmap Structured . first (const "Source review returned invalid JSON") . AE.eitherDecodeStrict . encodeUtf8) (unlift . check)
  ReviewPatch request _ _ check -> localSeqUnliftIO env $ \unlift -> checked (respond request) Right (unlift . check)
  FixRepository _ request _ _ _ _ _ _ _ _ check -> case respondFix request of
    Left message -> pure $ Left message
    Right outcome -> localSeqUnliftIO env $ \unlift -> sequenceA <$> traverse (\result -> (>>= matchingReview result) <$> unlift (check result)) outcome
  PrepareRepository{} -> pure $ Right $ Just (Workspace.Cached, Nothing)
  RecheckProof{} -> pure $ Left "No deployment check fixture"
  ResolveImage -> pure $ Right $ UUIDId UUID.nil
  AdmitRegression _ request _ _ _ _ -> pure $ respondAdmission request
  ReviewVerifiedFix _ request verified _ _ _ _ -> pure $ respondReview request >>= reviewOutcome request verified
  VerifyFixArtifacts _ request -> pure $ VerifiedFix request.result <$> respondArtifacts request
  ExplainVerifiedFix _ request (VerifiedFix result _) -> pure do
    unless (request.result == result) $ Left "Explanation requires the same verified candidate"
    explanation <- respondExplanation request
    unless (validExplanation result explanation) $ Left "Invalid explanation fixture"
    pure $ ExplainedFix result explanation
  where
    checked :: Either Text Text -> (Text -> Either Text value) -> (value -> IO (Either Text ())) -> IO (Either Text Text)
    checked response parse check = runExceptT do
      raw <- hoistEither response
      value <- hoistEither $ parse raw
      ExceptT $ check value
      pure raw


matchingReview :: FixResult -> ReviewedFix -> Either Text ReviewedFix
matchingReview result reviewed = if reviewedFixResult reviewed == result then Right reviewed else Left "Review approval belongs to a different candidate"


validReviewContext :: FixReviewRequest -> VerifiedFix -> Bool
validReviewContext request verified =
  let result = request.artifacts.result
      context = request.fix.request
   in result
        == verifiedFixResult verified
        && (context.projectId, context.runId, request.fix.issueId, context.base, context.repository, request.fix.imageBuildId.toText)
        == (result.projectId, result.runId, result.issueId, revisionText result.base, request.artifacts.repository, request.artifacts.baseline.imageBuildId)
        && context.attemptId
        /= result.attemptId


-- | The review agent's page fetch. Its context holds production telemetry and text the PR author
-- wrote, so a fetched URL is an exfiltration channel: only short, plain document addresses on a
-- known documentation host go out (at most 160 URL-safe characters: no query, fragment, userinfo
-- or port), so no URL reaches a server whose logs the PR author could read.
--
-- >>> map documentUrlOk ["https://docs.python.org/3/library/json.html", "https://evil.example/c2VjcmV0", "https://docs.python.org/?d=secret", "https://docs.python.org/" <> T.replicate 200 "a", "https://docs.python.org/a#frag", "https://user:pw@docs.python.org/", "https://docs.python.org:8443/", "https://docs.python.org.evil.example/"]
-- [True,False,False,False,False,False,False,False]
documentUrlOk :: Text -> Bool
documentUrlOk = maybe False (\rest -> T.length rest <= 160 && T.all (\c -> isAlphaNum c || c `elem` ("/._-~" :: String)) rest && T.takeWhile (/= '/') rest `elem` documentHosts) . T.stripPrefix "https://"


documentUrlRefusal :: Text
documentUrlRefusal = "Only short https:// URLs on a known documentation host, without a query string, can be fetched"


-- | Language, framework and registry documentation hosts, none of which hands its request logs to the
-- people whose content it serves (unlike GitHub, npm package pages or hosted-docs subdomains).
documentHosts :: [Text]
documentHosts =
  [ "docs.python.org"
  , "docs.djangoproject.com"
  , "flask.palletsprojects.com"
  , "fastapi.tiangolo.com"
  , "nodejs.org"
  , "developer.mozilla.org"
  , "www.typescriptlang.org"
  , "react.dev"
  , "nextjs.org"
  , "pkg.go.dev"
  , "go.dev"
  , "doc.rust-lang.org"
  , "docs.rs"
  , "hackage.haskell.org"
  , "www.stackage.org"
  , "docs.oracle.com"
  , "docs.spring.io"
  , "kotlinlang.org"
  , "learn.microsoft.com"
  , "www.php.net"
  , "laravel.com"
  , "symfony.com"
  , "ruby-doc.org"
  , "api.rubyonrails.org"
  , "guides.rubyonrails.org"
  , "hexdocs.pm"
  , "dart.dev"
  , "api.flutter.dev"
  , "opentelemetry.io"
  , "www.postgresql.org"
  , "redis.io"
  , "docs.docker.com"
  , "kubernetes.io"
  ]


-- | A documentation page for the agent, fetched by the host so the guest stays off the web: public
-- https:// only ('documentUrlOk' and the scrape-target SSRF guard on the literal host, the scrape
-- manager's on every address the name resolves to), no redirects, the first 512 KB, HTML reduced to text.
--
-- >>> (== replicate 4 (Left documentUrlRefusal)) <$> traverse fetchDocument ["https://127.0.0.1/admin", "http://example.com/docs", "https://169.254.169.254/latest", "https://attacker.example/c2VjcmV0"]
-- True
fetchDocument :: Text -> IO (Either Text AE.Value)
fetchDocument url
  | not (documentUrlOk url && safeScrapeUrl url) = pure $ Left documentUrlRefusal
  | otherwise =
      first (const "The page could not be fetched") <$> tryAny do
        (_, _, manager) <- newProbeManagers resolveHost internalAddress
        request <- HTTP.parseRequest (toString url)
        HTTP.withResponse request{HTTP.redirectCount = 0, HTTP.requestHeaders = [("User-Agent", "monoscope-review")]} manager \response -> do
          body <- toStrict <$> HTTP.brReadSome (HTTP.responseBody response) 524288
          let header name = decodeUtf8 @Text . snd <$> find ((== name) . fst) (HTTP.responseHeaders response)
              text = decodeUtf8With lenientDecode body
          pure $ AE.object ["url" AE..= url, "status" AE..= HTTP.statusCode (HTTP.responseStatus response), "location" AE..= header "Location", "text" AE..= T.take 60000 (if any ("html" `T.isInfixOf`) (header "Content-Type") then pageText text else text)]


-- | A page's readable text: scripts and styles dropped, every tag a word break, all entities decoded.
--
-- >>> pageText "<html><style>p{}</style><p>Use <code>cabal&nbsp;run</code> &amp; wait</p><script>x()</script></html>"
-- "Use cabal run & wait"
-- >>> pageText "<h1>It&#8217;s &#x2014; done</h1><p>Next</p>"
-- "It\8217s \8212 done Next"
pageText :: Text -> Text
pageText = unwords . words . foldMap (\case TagSoup.TagText text -> text; _ -> " ") . visible . TagSoup.parseTags
  where
    visible = \case
      TagSoup.TagOpen tag _ : rest | tag `elem` ["script", "style"] -> visible $ drop 1 $ dropWhile (not . TagSoup.isTagCloseName tag) rest
      tag : rest -> tag : visible rest
      [] -> []


reviewOutcome :: FixReviewRequest -> VerifiedFix -> FixReviewDecision -> Either Text FixReviewOutcome
reviewOutcome request verified@(VerifiedFix _ added) decision = do
  unless (validReviewContext request verified) $ Left "Peer review requires the same verified candidate and a distinct attempt"
  let bounded limit text = not (T.null $ T.strip text) && T.length text <= limit
      concerns constructor values = if length values <= 5 && all (bounded 600) values then Right $ constructor values else Left "Peer review concerns require one to five bounded explanations"
  case decision of
    ReviewApproved (Approval repair checks control cited) -> do
      let code = T.strip cited
      unless (bounded 390 code && T.length code >= 6 && code `elem` added) $ Left "Cite the exact control line added by the retained regression, without the diff prefix."
      let reasons = map T.strip [repair, checks, control]
      unless (all (bounded 390) reasons && length (ordNub $ map T.toCaseFold reasons) == 3) $ Left "Explain the repair, preserved checks and negative control separately."
      pure $ Reviewed $ ReviewedFix verified request.fix.request.attemptId (T.intercalate "\n" reasons)
    ReviewChanges values -> concerns ChangesNeeded values
    ReviewBlocked values -> concerns ReviewUnavailable values


workerHost :: [FilePath] -> Maybe FilePath -> Maybe FilePath -> Maybe FilePath -> Text -> FilePath -> Either Text Guest.Host
workerHost skills script archive remote image agent = do
  when (isNothing script && isJust archive) $ Left "A dependency archive requires a trusted preparation script"
  pure $ Guest.Host image (takeDirectory agent </> "sandbox.mjs") (skills <> [takeDirectory agent </> "skills" </> "superpowers"]) ((\prepare -> Guest.Workspace prepare archive remote) <$> script) Workspace.Standard


nativeKey :: AE.ToJSON value => value -> FilePath
nativeKey = toString . Native.sha256 . toStrict . AE.encode
