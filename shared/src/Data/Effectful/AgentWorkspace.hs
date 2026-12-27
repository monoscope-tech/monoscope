{-# LANGUAGE OrPatterns #-}

module Data.Effectful.AgentWorkspace (Workspace, CheckRuntime (..), Workload, Trial (..), Medians (..), measuredChange, measuredSpeedup, CheckGoal (..), testArtifactHash, localStoreError, RestoreStages (..), checkLogLimit, Options (..), PruneOptions (..), PruneReport, pruneBudgetMet, pruneWorkspaces, MaintenanceReport, maintenanceBudgetMet, maintainWorkspaces, CacheAccess (..), Operation (..), Prepared, CacheReport (..), preparedCache, Outcome (..), Start (..), preparedOutcome, CheckpointSummary, checkpointSummary, Leased (..), Request, mkRequest, leaseWorkspace, Baseline, leasedBaseline, Snapshot (..), verifySnapshot, mkFingerprint, captureSnapshot, prepareHead, Revision, mkRevision, revisionText, TestArtifact (..), mkTestArtifact, AllocationReceipt, AllocationOutcome (..), allocationId, allocationAttempt, agentResources, hostAllocation, RPC, resolvePinned, Pool (..), Seat (..), Slots (..), hostSlots, buildSeconds, withSlot, withSandboxRelease, Command (..), Sandbox (..), Isolation (..), GuestCommand (..), Copy (..), LoggedCommand (..), Overflow (..), Execution (..), LogExit (..), Image (..), ImageId (..), agentCommand, testPrefix, checkoutGuest, withOwner, RegressionRequest, mkRegressionRequest, verifyRegression, Standby, withStandby, preboot, verifyPlanned, compileFailed, regressionLogs, Side (..), TestFiles, TestPatchError (..), testPatchErrorText, renderTestPatch, RegressionOptions (..), VmShape (..), RegressionResult, RegressionError (..), regressionErrorText, runWorkspace, withWorkspace, runRegression, runWorkspaceReal, runWorkspaceTest) where

import Conduit (runConduit, (.|))
import Control.Exception qualified as Exception
import Control.Monad (foldM)
import Data.Aeson qualified as AE
import Data.Aeson.Encoding qualified as Encoding
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.TH qualified as ATH
import Data.Aeson.Types qualified as AET
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum, isAscii, isControl)
import Data.Conduit.Combinators qualified as CC
import Data.IntMap.Strict qualified as IntMap
import Data.Sequence qualified as Seq
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, getCurrentTime, nominalDay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID4
import Deriving.Aeson qualified as DAE
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.TH
import GHC.Clock (getMonotonicTime, getMonotonicTimeNSec)
import GHC.Conc (getNumProcessors)
import GHC.TypeLits (Symbol)
import Network.HTTP.Client.TLS qualified as TLS
import Network.Minio qualified as Minio
import Network.URI (URI (..), URIAuth (..), parseURI)
import Pkg.Deriving (UUIDId (..), WrappedEnumSC (..))
import Pkg.GitCommand qualified as HostGit
import Relude hiding (Identity, identity, withFile)
import Relude.Extra.Tuple (traverseToSnd)
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, getModificationTime, listDirectory, removePathForcibly, renameDirectory, renameFile)
import System.Environment (getEnvironment)
import System.FileLock (SharedExclusive (..), lockFile, tryLockFile, unlockFile, withFileLock, withTryFileLock)
import System.FilePath (isAbsolute, takeDirectory, takeFileName, (</>))
import System.IO (SeekMode (AbsoluteSeek), hClose, hSeek, withBinaryFile)
import System.IO.Error (catchIOError, isDoesNotExistError, tryIOError, userError)
import System.IO.Temp (createTempDirectory, withSystemTempDirectory, withTempDirectory, withTempFile)
import System.Posix.Files qualified as Posix
import System.Posix.IO qualified as Posix
import System.Posix.Process (getParentProcessID)
import System.Posix.Signals qualified as Signal
import System.Posix.Unistd (SystemID (..), fileSynchronise, getSystemID)
import System.Process.Typed (ExitCode (..), byteStringInput, createPipe, getPid, getStdin, getStdout, nullStream, proc, readProcessStdout_, setCreateGroup, setEnv, setStderr, setStdin, setStdout, startProcess, stopProcess, useHandleOpen, waitExitCode, withProcessTerm)
import UnliftIO.Async (async, cancel, concurrently, forConcurrently_, poll, pooledForConcurrentlyN, race, wait, withAsync)
import UnliftIO.Concurrent (myThreadId, threadDelay)
import UnliftIO.Exception (bracket, bracketOnError, catchAny, evaluate, handleAny, onException, throwIO, throwTo, tryAny)
import UnliftIO.MVar (withMVar)
import UnliftIO.MVar qualified as MVar
import UnliftIO.Timeout qualified as Timeout
import "cryptonite" Crypto.Hash (Context, Digest, SHA256, digestFromByteString, hash, hashFinalize, hashInit, hashUpdate, hashlazy)


data AllocationOutcome = Released | ReleaseFailed
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" AllocationOutcome


data AllocationData = AllocationData {id :: UUIDId "agent_allocation", attemptId :: UUIDId "agent_attempt", durationMs :: Word64, cpus :: Word16, memoryMiB :: Word32, outcome :: AllocationOutcome}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | The private wire product preserves positive resources through JSON round-trips.
-- >>> let receipt cpus = AE.object ["id" AE..= ("00000000-0000-4000-8000-000000000001" :: Text), "attemptId" AE..= ("00000000-0000-4000-8000-000000000002" :: Text), "durationMs" AE..= (1 :: Int), "cpus" AE..= (cpus :: Int), "memoryMiB" AE..= (1024 :: Int), "outcome" AE..= ("released" :: Text)]
-- >>> let decoded = AE.fromJSON (receipt 2) :: AE.Result AllocationReceipt
-- >>> case decoded of AE.Success _ -> True; _ -> False
-- True
-- >>> (decoded >>= AE.fromJSON . AE.toJSON) == decoded
-- True
-- >>> case (AE.fromJSON (receipt 0) :: AE.Result AllocationReceipt) of AE.Error _ -> True; _ -> False
-- True
newtype AllocationReceipt = AllocationReceipt AllocationData
  deriving stock (Eq, Show)
  deriving newtype (AE.ToJSON)


instance AE.FromJSON AllocationReceipt where
  parseJSON value = do
    receipt <- AE.parseJSON value
    unless (receipt.cpus > 0 && receipt.memoryMiB > 0) $ fail "Allocation resources must be positive"
    pure $ AllocationReceipt receipt


allocationId :: AllocationReceipt -> UUIDId "agent_allocation"
allocationId (AllocationReceipt receipt) = receipt.id


allocationAttempt :: AllocationReceipt -> UUIDId "agent_attempt"
allocationAttempt (AllocationReceipt receipt) = receipt.attemptId


-- | Every agent VM uses this shape, so host-measured receipts cannot report other resources. The agent
-- compiles its regression and candidate here; at 2 CPUs and 1 GB a monoscope build swapped past the fix budget.
agentResources :: (Word16, Word32)
agentResources = (4, 6144)


-- | A repository's build and check VM size. Shapes differ only in memory: the CPU count reaches cabal's
-- configuration hash, so one warm workspace serves both. A request that names none is 'Standard'.
--
-- >>> map AE.encode [Standard, Large]
-- ["\"standard\"","\"large\""]
-- >>> map (AE.decode @VmShape) ["\"large\"", "\"huge\""]
-- [Just Large,Nothing]
data VmShape = Standard | Large
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" VmShape


instance AE.FromJSON VmShape where
  parseJSON = fmap (\(WrappedEnumSC shape) -> shape) . AE.parseJSON @(WrappedEnumSC 'Nothing "" VmShape)
  omittedField = Just Standard


shapeResources :: VmShape -> Resources
shapeResources = \case
  Standard -> Resources 4 6144
  Large -> Resources 4 12288


-- | A check's log carries a proof's recording, screenshots and video between markers.
checkLogLimit :: Word32
checkLogLimit = 24 * 1048576


hostAllocation :: UUIDId "agent_allocation" -> UUIDId "agent_attempt" -> Word64 -> AllocationOutcome -> AllocationReceipt
hostAllocation identifier attempt durationMs = AllocationReceipt . uncurry (AllocationData identifier attempt durationMs) agentResources


-- | The agent proposes only the workload. Its measurements and output digest
-- come from the verifier, on the same VM and budget as the frozen regression.
--
-- >>> let parse args = AE.decode @Workload (AE.encode (args :: [Text]))
-- >>> (fmap AE.toJSON $ parse ["bash","fixture.sh"]) == Just (AE.toJSON (["bash","fixture.sh"] :: [Text]))
-- True
-- >>> all (isNothing . parse) [[], ["bad\0arg"], replicate 65 "echo", [T.replicate 2049 "x"]]
-- True
newtype Workload = Workload (NonEmpty Text)
  deriving stock (Eq, Show)
  deriving newtype (AE.ToJSON)


instance AE.FromJSON Workload where
  parseJSON value = do
    argv <- AE.parseJSON value
    unless (length argv <= 64 && all valid argv && BS.length (toStrict $ AE.encode argv) <= 8192) $ fail "Supply a benchmark command of at most 64 arguments and 8 KiB"
    pure $ Workload argv
    where
      valid arg = not (T.null arg || T.any (== '\0') arg) && T.length arg <= 2048


data Trial = Trial {runsNs :: [Word64], outputSha256 :: Fingerprint}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Medians = Medians {baseMedianNs :: Word64, headMedianNs :: Word64}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | For 15 observations the fourth and twelfth order statistics bound a
-- two-sided sign interval for the median (96.5% under independent sampling).
-- Require separation and identical output. Only expose the two medians.
--
-- >>> let runs n = Trial (replicate 15 n) (sha "same result")
-- >>> map (comparison $ runs 4) [runs 2, runs 5] == [Just (Medians 4 2), Just (Medians 4 5)]
-- True
-- >>> let slowTail = Trial ([1..11] <> [13..16]) (sha "same result")
-- >>> map (comparison (runs 12)) [slowTail, (runs 1){runsNs = [1]}, (runs 1){outputSha256 = sha "changed"}]
-- [Nothing,Nothing,Nothing]
comparison :: Trial -> Trial -> Maybe Medians
comparison before after = do
  guard $ before.outputSha256 == after.outputSha256
  (low, base, high) <- interval before
  (low', candidate, high') <- interval after
  Medians base candidate <$ guard (high' < low || high < low')
  where
    interval trial = case sort trial.runsNs of
      [smallest, _, _, lo, _, _, _, middle, _, _, _, hi, _, _, _] | smallest > 0 -> Just (lo, middle, hi)
      _ -> Nothing


data TestArtifact = TestArtifact {script :: Text, testPatch :: Text, failureMessage :: Text, benchmark :: Maybe Workload}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | The patch is kept without the @*** Begin Patch@ / @*** End Patch@ envelope agents' patch tools wrap
-- around a diff: git rejects it as a corrupt patch, and a fix run spent every reproduction on that.
--
-- >>> (\(TestArtifact _ patch _ _) -> patch) <$> mkTestArtifact "cabal test" "diff --git a/x b/x\n+y\n*** End Patch\n" "boom" Nothing
-- Right "diff --git a/x b/x\n+y\n"
-- >>> mkTestArtifact "cabal test" "*** Begin Patch\n*** End Patch\n" "boom" Nothing
-- Left "Invalid regression artifact"
mkTestArtifact :: Text -> Text -> Text -> Maybe Workload -> Either Text TestArtifact
mkTestArtifact script raw failure benchmark
  | validArtifact script (Just patch) failure = Right $ TestArtifact script patch failure benchmark
  | otherwise = Left "Invalid regression artifact"
  where
    envelope = (`elem` ["*** Begin Patch", "*** End Patch"])
    patch = if any envelope (lines raw) then unlines $ filter (not . envelope) $ lines raw else raw


instance AE.FromJSON TestArtifact where
  parseJSON =
    AE.withObject "Regression artifact" (\fields -> mkTestArtifact <$> fields AE..: "script" <*> fields AE..: "testPatch" <*> fields AE..: "failureMessage" <*> fields AE..:? "benchmark" >>= either (fail . toString) pure)


validArtifact :: Text -> Maybe Text -> Text -> Bool
validArtifact script patch failure = bounded 65536 script && bounded 200 failure && all (bounded 262144) patch
  where
    bounded limit text = not (T.null $ T.strip text) && T.length text <= limit


newtype ProjectId = ProjectId UUID
  deriving stock (Eq, Generic, Show)
  deriving newtype (AE.FromJSON, AE.ToJSON)


newtype ImageId = ImageId UUID
  deriving stock (Eq, Generic, Show)
  deriving newtype (AE.FromJSON, AE.ToJSON)


newtype Revision = Revision Text
  deriving stock (Eq)
  deriving newtype (AE.ToJSON)


mkRevision :: Text -> Either Text Revision
mkRevision value
  | T.length value `elem` [40, 64] && T.all (\c -> c `elem` (['0' .. '9'] <> ['a' .. 'f'])) value = Right $ Revision value
  | otherwise = Left "Invalid revision"


revisionText :: Revision -> Text
revisionText (Revision value) = value


instance AE.FromJSON Revision where
  parseJSON = AE.withText "Pinned revision" $ either (fail . toString) pure . mkRevision


newtype Repository = Repository Text
  deriving stock (Eq)
  deriving newtype (AE.ToJSON)


instance AE.FromJSON Repository where
  parseJSON = AE.withText "Credential-free repository" $ \value -> if validRepository value then pure $ Repository value else fail "Invalid repository"
    where
      validRepository :: Text -> Bool
      validRepository value
        | isAbsolute $ toString value = True
        | otherwise = case T.stripPrefix "https://github.com/" value >>= T.stripSuffix ".git" of
            Just slug | [owner, name] <- T.splitOn "/" slug -> all (\part -> not (T.null part) && part `notElem` [".", ".."] && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ['-', '_', '.'])) part) [owner, name]
            _ -> False


newtype Fingerprint = Fingerprint Text
  deriving stock (Eq, Show)
  deriving newtype (AE.ToJSON)


instance AE.FromJSON Fingerprint where
  parseJSON = AE.withText "SHA-256" $ maybe (fail "Invalid SHA-256") pure . mkFingerprint


mkFingerprint :: Text -> Maybe Fingerprint
mkFingerprint value = if T.length value == 64 && T.all (\c -> c `elem` (['0' .. '9'] <> ['a' .. 'f'])) value then Just $ Fingerprint value else Nothing


data Request = Request {projectId :: ProjectId, repository :: Repository, base :: Revision, expectedImageBuildId :: Maybe ImageId, expectedCheckpoint :: Maybe Fingerprint, ownerPid :: Maybe Word32}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | @remote@ names the object-storage configuration that archive, restore, and a build's restore on miss use.
data Options = Options {cacheDir :: FilePath, image :: Text, bridge :: FilePath, script :: FilePath, dependencyArchive :: Maybe FilePath, remote :: Maybe FilePath}


data CacheAccess = PrivateBuild | DefaultBranch
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" CacheAccess


-- | 'Prepare' builds within its budget in seconds, slot wait included.
data Operation = Lookup | Prepare VmShape CacheAccess FilePath Int | Archive | Restore


data PruneOptions = PruneOptions {cacheDir :: FilePath, remote :: FilePath}


-- | @minFreePercent@: the free share of the disk the budget shrinks to keep (default 15).
data MaintenanceOptions = MaintenanceOptions {cacheDir :: FilePath, remote :: FilePath, maxBytes :: Word64, minFreePercent :: Maybe Word64}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data MaintenanceReport = MaintenanceReport {diskUsedPercent :: Maybe Double, beforeBytes :: Word64, afterBytes :: Word64, targetBytes :: Word64, projects :: [PruneReport], failures :: [ProjectId], unrecognized :: [FilePath], removedImages :: [FilePath], recoveries :: [StageRecovery], cacheUploadedBytes :: Maybe Word64, cacheReusedBytes :: Maybe Word64}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


maintenanceBudgetMet :: MaintenanceReport -> Bool
maintenanceBudgetMet report = report.afterBytes <= report.targetBytes && null report.failures


data ArchivePolicy = RetainUnarchived | ArchiveIdle


data StageKind = DownloadStage | EvictionStage
  deriving stock (Eq, Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Reclamation copy = PartialDownload | ArchivedDownload copy | ArchivedEviction copy
  deriving stock (Foldable, Functor, Generic, Traversable)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data StagePhase = StageDownload | StageReclaiming (Reclamation FileFingerprint) | StageClosed StageKind | StageRecovered (Reclamation FileFingerprint)
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data StageRecord = StageRecord {id :: Identifier "workspace_stage", identity :: Identity, phase :: StagePhase, startedAt :: UTCTime, updatedAt :: UTCTime, resourceCostStatus :: ResourceCost}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Stage = Stage {record :: StageRecord, path :: FilePath, journal :: FilePath}


data VerifiedRemoteCopy = VerifiedRemoteCopy {identity :: Identity, snapshot :: FileFingerprint}


data StageOperation = DownloadOperation Identity | EvictionOperation VerifiedRemoteCopy


data RecoveryOutcome = StageRemoved (Reclamation FileFingerprint) | StageRetained RetainReason | StageRecoveryFailed
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data StageRecovery = StageRecovery {projectId :: ProjectId, id :: Identifier "workspace_stage", outcome :: RecoveryOutcome}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data PruneRequest = PruneRequest {projectId :: ProjectId, maxBytes :: Word64, ownerPid :: Maybe Word32}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data RetainReason = Pinned | ArchiveUnavailable | InvalidEntry
  deriving stock (Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" RetainReason


-- | Discarded: deleted without an archive, because nothing could use it (unreadable, corrupt) or the remote cannot
-- hold it and it sat idle for a week.
data PruneAction = Evicted Fingerprint | Kept Fingerprint RetainReason | EvictionFailed Fingerprint | Discarded Fingerprint
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data PruneReport = PruneReport {projectId :: ProjectId, beforeBytes :: Word64, afterBytes :: Word64, leaseBytes :: Word64, targetBytes :: Word64, entries :: Seq.Seq PruneAction, unrecognized :: [FilePath], resourceCostStatus :: ResourceCost}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


pruneBudgetMet :: PruneReport -> Bool
pruneBudgetMet report = report.afterBytes <= report.targetBytes


data PruneOutcome = PruneStarted | PruneRunning PruneReport | PruneFinished PruneReport Double
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data PruneRecord = PruneRecord {id :: Identifier "workspace_prune", projectId :: ProjectId, startedAt :: UTCTime, outcome :: PruneOutcome}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data CacheEntry = CacheEntry {key :: Fingerprint, manifest :: Manifest, lastUsed :: UTCTime, status :: Posix.FileStatus}


data Remote = Remote {endpoint :: Text, bucket :: Text, region :: Text, accessKey :: Text, secretKey :: Text, maxBytes :: Word64}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data TransferDirection = Upload | Download
  deriving stock (Generic, Read, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" TransferDirection


data TransferOutcome = TransferStarted | TransferCompleted FileFingerprint Double | TransferFailed Double
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data TransferRecord = TransferRecord {id :: Identifier "workspace_transfer", identity :: Identity, direction :: TransferDirection, startedAt :: UTCTime, outcome :: TransferOutcome, resourceCostStatus :: ResourceCost}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data FileFingerprint = FileFingerprint {sha256 :: Fingerprint, bytes :: Word64}
  deriving stock (Eq, Generic)
  deriving anyclass (AE.FromJSON)
  deriving (AE.ToJSON) via DAE.CustomJSON '[DAE.OmitNothingFields] FileFingerprint


-- Declaration order preserves the existing JavaScript cache key encoding.
data Identity = Identity {projectId :: ProjectId, repository :: Repository, base :: Revision, imageBuildId :: ImageId, preparationSha256 :: Fingerprint, dependency :: Maybe FileFingerprint}
  deriving stock (Eq, Generic)
  deriving anyclass (AE.FromJSON)
  deriving (AE.ToJSON) via DAE.CustomJSON '[DAE.OmitNothingFields] Identity


data ResourceCost = Unpriced
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" ResourceCost


data Manifest = Manifest {version :: Word8, cacheAccess :: Maybe CacheAccess, identity :: Identity, assetDir :: FilePath, createdAt :: UTCTime, sha256 :: Fingerprint, durationMs :: Double, bytes :: Word64, cpus :: Word16, memoryMiB :: Word32, resourceCostStatus :: ResourceCost}
  deriving stock (Generic)
  deriving (AE.ToJSON) via DAE.CustomJSON '[DAE.OmitNothingFields] Manifest


instance AE.FromJSON Manifest where
  parseJSON value = do
    manifest <- AE.genericParseJSON AE.defaultOptions value
    unless (manifest.version == 1 && manifest.bytes > 0 && manifest.durationMs >= 0 && not (isInfinite manifest.durationMs || isNaN manifest.durationMs) && Resources manifest.cpus manifest.memoryMiB `elem` map shapeResources [Standard, Large] && manifest.resourceCostStatus == Unpriced) $ fail "Invalid checkpoint manifest"
    pure manifest


data CacheHit = LocalNvme | S3Cold | Miss
  deriving stock (Eq, Generic, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" CacheHit


data Promotion = Promoted | NotPromoted | SkippedFork | SkippedLock
  deriving stock (Eq, Generic, Show)


instance AE.ToJSON Promotion where
  toJSON = \case
    Promoted -> AE.Bool True
    NotPromoted -> AE.Bool False
    SkippedFork -> AE.String "skipped_fork"
    SkippedLock -> AE.String "skipped_lock"


data CacheReport = CacheReport {hit :: CacheHit, promoted :: Promotion, diskUsedBytes :: Word64, slotWaitMs :: Double, checkoutMs :: Double, restoreMs :: Double, scriptMs :: Double, checkpointMs :: Double}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


preparedCache :: Prepared -> Maybe CacheReport
preparedCache prepared = prepared.cache


data Prepared = Prepared {manifest :: Manifest, path :: FilePath, outcome :: Outcome, cache :: Maybe CacheReport}
  deriving stock (Generic)
  deriving (AE.ToJSON) via DAE.CustomJSON '[DAE.OmitNothingFields] Prepared


-- | How a checkpoint reached this host: already here, restored from object storage, or built here.
-- A build carries why a configured restore did not supply it. An unfinished build ran out of time:
-- its progress becomes the repository's latest build, which the next build resumes from, and it
-- counts how many builds in a row ran out.
data Outcome = Cached | Restored | Built Start (Maybe Text) | Unfinished Int
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | A build from scratch, from the repository's latest checkpoint, or from scratch after that warm start failed.
data Start = Cold | Warm | ColdAfterWarm Text
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


preparedOutcome :: Prepared -> Outcome
preparedOutcome prepared = prepared.outcome


data CheckpointSummary = CheckpointSummary {sha256 :: Fingerprint, bytes :: Word64}
  deriving stock (Eq, Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


checkpointSummary :: Leased -> CheckpointSummary
checkpointSummary leased = CheckpointSummary leased.prepared.manifest.sha256 leased.prepared.manifest.bytes


data Leased = Leased {prepared :: Prepared, resumePath :: FilePath}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data Image = Image {assetDir :: FilePath, buildId :: ImageId}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


-- | A copy-on-write root whose only network is read access to package registries ('sandbox.mjs'
-- holds the list), so a guest can install what a build or proof needs without reaching anything else.
data Isolation = RegistryCow
  deriving stock (Generic, Read, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" Isolation


data Sandbox = Sandbox {imagePath :: FilePath, cpus :: Word16, memoryMiB :: Word32, isolation :: Isolation, mounts :: Map Text FilePath}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data GuestCommand = GuestCommand {argv :: NonEmpty Text, cwd :: Maybe Text, quiet :: Bool}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data Copy = Copy {source :: FilePath, destination :: Text}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


-- Verifier logs close their VM at the limit; agent sessions discard the excess and keep running.
data Overflow = CloseSandbox | DiscardOutput
  deriving stock (Generic, Read, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" Overflow


data LoggedCommand = LoggedCommand {command :: GuestCommand, path :: FilePath, limitBytes :: Word32, overflow :: Overflow}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


-- Runs as the unprivileged review account with a reset environment and fixed UTF-8 locale. The
-- guest's egress proxy re-signs HTTPS with its own CA, which the system bundle includes; Node, pip,
-- uv and curl find it only through these variables, which @--reset-env@ clears.
agentCommand :: [Text] -> NonEmpty Text
-- Temporary files go to disk: the guest's 486 MB /tmp tmpfs filled during a full GHC build. Monoscope's chart
-- tests otherwise look for ./chart-cli, which a fresh checkout lacks (#1436).
agentCommand command = "/usr/bin/setpriv" :| ["--reuid=1000", "--regid=1000", "--clear-groups", "--no-new-privs", "--reset-env", "--", "/usr/bin/env", "LANG=C.UTF-8", "LC_ALL=C.UTF-8", "UV_SYSTEM_CERTS=true", "TMPDIR=/home/review-agent/.tmp"] <> map (<> "=/etc/ssl/certs/ca-certificates.crt") ["NODE_EXTRA_CA_CERTS", "SSL_CERT_FILE", "REQUESTS_CA_BUNDLE", "CURL_CA_BUNDLE"] <> ["/bin/sh", "-c", "if [ -x /usr/local/bin/chart-cli ]; then export CHART_CLI_PATH=/usr/local/bin/chart-cli; fi; mkdir -p \"$TMPDIR\" && exec \"$@\"", "agent"] <> command


checkoutGit :: [Text] -> NonEmpty Text
checkoutGit args = "/usr/bin/git" :| (["-c", "safe.directory=/workspace", "-c", "core.hooksPath=/dev/null", "-C", "/workspace"] <> args)


agentGit :: [Text] -> NonEmpty Text
agentGit = agentCommand . toList . checkoutGit


-- | Resumed workspaces retain build outputs while fetching the pinned revision's objects.
checkoutGuest :: (NonEmpty Text -> IO a) -> Bool -> Text -> IO ()
checkoutGuest run resumed revision = do
  if resumed
    then do
      for_ ["/workspace", "/checkout/.git"] $ \path -> void $ run $ "/usr/bin/git" :| ["config", "--system", "--add", "safe.directory", path]
      void $ run $ checkoutGit ["fetch", "--quiet", "--no-tags", "--", "/checkout", revision]
    else void $ run $ "/bin/cp" :| ["-R", "/checkout/.", "/workspace"]
  -- Fetch needs the root-only mount. Checkout as the workspace owner so a warm
  -- verifier need not dirty every ignored compiler artifact just to reset ownership.
  void $ run $ "/bin/chown" :| ["-hR", "1000:1000", if resumed then "/workspace/.git" else "/workspace"]
  void $ run $ agentGit ["checkout", "--quiet", "--detach", revision]


data Command result where
  Resolve :: Text -> Command Image
  Create :: Sandbox -> Command ()
  Execute :: GuestCommand -> Command Execution
  CopyFile :: Copy -> Command ()
  Checkpoint :: FilePath -> Command CheckpointData
  InspectCheckpoint :: FilePath -> Command CheckpointData
  Resume :: (Sandbox, FilePath) -> Command ResumeResult
  AttachCache :: (FilePath, Maybe FilePath) -> Command ()
  PublishCache :: () -> Command Bool
  BuildHead :: (Sandbox, FilePath, FilePath) -> Command ()
  ResumeHead :: (Sandbox, FilePath, FilePath) -> Command ResumeResult
  Preboot :: () -> Command Bool
  Park :: () -> Command ()
  Wake :: () -> Command ()
  GetIdentity :: () -> Command (UUIDId "agent_allocation")
  ExecuteLogged :: LoggedCommand -> Command LogExit
  Close :: () -> Command ()


data RestoreStages = RestoreStages {backingMs :: Double, cacheMs :: Double, cacheAttached :: Bool, checkpointBytes :: Word64, overlayMs :: Double, bootMs :: Double}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data ResumeResult = ResumeResult Word64 (Maybe RestoreStages)


instance AE.FromJSON ResumeResult where
  parseJSON value = case value of
    AE.Object o -> ResumeResult <$> o AE..: "copied" <*> o AE..:? "profile"
    _ -> flip ResumeResult Nothing <$> AE.parseJSON value


data CheckRuntime = CheckRuntime {restore :: Maybe RestoreStages, readyMs :: Word64, prebootMs :: Maybe Word64, wakeMs :: Maybe Word64, setupMs :: Maybe Word64, pgHit :: Maybe Bool, pgReadyMs :: Maybe Word64, listenerSha256 :: Maybe Fingerprint, benchmark :: Maybe Trial}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON)


-- Replaying an older receipt must produce the identical JSON object.
instance AE.ToJSON CheckRuntime where
  toJSON timing = case AE.genericToJSON AE.defaultOptions timing of
    AE.Object fields -> AE.Object $ foldr KM.delete fields (["benchmark" | isNothing timing.benchmark] <> ["prebootMs" | isNothing timing.prebootMs] <> ["wakeMs" | isNothing timing.wakeMs])
    value -> value


measuredChange :: Maybe CheckRuntime -> Maybe CheckRuntime -> Maybe Medians
measuredChange baseline candidate = do
  before <- baseline >>= (.benchmark)
  after <- candidate >>= (.benchmark)
  comparison before after


measuredSpeedup :: Maybe CheckRuntime -> Maybe CheckRuntime -> Maybe Medians
measuredSpeedup baseline candidate =
  mfilter (\times -> times.headMedianNs < times.baseMedianNs) $ measuredChange baseline candidate


data Execution = Execution {exitCode :: Int, stdout :: Text, stderr :: Maybe Text}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data CheckpointData = CheckpointData {createdAt :: UTCTime, guestAssetBuildId :: ImageId, cacheBytes :: Maybe Word64, cacheHit :: Maybe Bool}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


newtype Identifier (kind :: Symbol) = Identifier UUID
  deriving stock (Eq, Generic)
  deriving newtype (AE.FromJSON, AE.ToJSON)


-- | @sideSeconds@ bounds each side of a check, so a review near its deadline gets a timed-out check back
-- in time to submit instead of the job ending first.
data RegressionOptions = RegressionOptions {artifactDir :: FilePath, checkout :: FilePath, image :: Text, bridge :: FilePath, sideSeconds :: Int, shape :: VmShape}


data Artifact = Artifact {script :: Text, testPatch :: Maybe Text, failureMessage :: Text, benchmark :: Maybe Workload}


data TestFile = TestFile {path :: Text, content :: Text}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


instance AE.FromJSON TestFile where
  parseJSON = AE.withObject "Regression file" \fields -> do
    file <- TestFile <$> fields AE..: "path" <*> fields AE..: "content"
    let parts = T.splitOn "/" file.path
    unless (not (T.null file.path) && T.length file.path <= 4096 && not (isAbsolute $ toString file.path) && all (\part -> T.toCaseFold part `notElem` ["", ".", "..", ".git"]) parts && not (T.any (\c -> isControl c || c == '\\') file.path)) $ fail "Test files require ordinary repository-relative paths"
    unless (BS.length (encodeUtf8 file.content) <= 262144) $ fail "Test file exceeds its byte limit"
    pure file


-- $setup
-- >>> import Data.Aeson qualified as AE
-- >>> import Data.ByteString.Lazy qualified as LBS
-- >>> import Data.Text qualified as T
-- >>> import Relude


-- | Complete, bounded file contents with safe, unique repository-relative names.
-- >>> let files :: [(Text, Text)] -> LBS.ByteString; files entries = AE.encode [AE.object ["path" AE..= path, "content" AE..= content] | (path, content) <- entries]
-- >>> let original = AE.eitherDecode @TestFiles (files [("test/a.sh", "*** End Patch\n")])
-- >>> fmap AE.toJSON (original >>= AE.eitherDecode @TestFiles . AE.encode) == fmap AE.toJSON original
-- True
-- >>> map (isLeft . AE.eitherDecode @TestFiles . files) [[], [("../x", "")], [(".git/config", "")], [("a/../b", "")], [("a", ""), ("a", "")]]
-- [True,True,True,True,True]
-- >>> isLeft $ AE.eitherDecode @TestFiles (files [("a", T.replicate 131073 "λ")])
-- True
-- >>> isLeft $ AE.eitherDecode @TestFiles (files [("a", T.replicate 131073 "x"), ("b", T.replicate 131073 "x")])
-- True
-- >>> isLeft $ AE.eitherDecode @TestFiles (files [(show n, "") | n <- [1 :: Int .. 101]])
-- True
newtype TestFiles = TestFiles (NonEmpty TestFile)
  deriving newtype (AE.ToJSON)


instance AE.FromJSON TestFiles where
  parseJSON value = do
    files <- AE.parseJSON @(NonEmpty TestFile) value
    unless (length files <= 100 && length (ordNub $ map (.path) $ toList files) == length files && sum (fmap (BS.length . encodeUtf8 . (.content)) files) <= 262144) $ fail "Supply unique test files within the file and byte limits"
    pure $ TestFiles files


data ArtifactInput = ExistingArtifact Artifact | FileArtifact Text TestFiles Text (Maybe Workload)


instance AE.FromJSON ArtifactInput where
  parseJSON = AE.withObject "Frozen regression" \fields -> do
    script <- fields AE..: "script"
    benchmark <- fields AE..:? "benchmark"
    failure <- fields AE..: "failureMessage"
    unless (validArtifact script Nothing failure) $ fail "Invalid regression artifact"
    case KM.lookup "testFiles" fields of
      Just value -> do
        when (KM.member "testPatch" fields) $ fail "Supply test files or a test patch, not both"
        FileArtifact script <$> AE.parseJSON value <*> pure failure <*> pure benchmark
      Nothing -> do
        patch <- fields AE..:? "testPatch"
        unless (validArtifact script patch failure) $ fail "Invalid regression artifact"
        when (isJust benchmark && isNothing patch) $ fail "A benchmark needs a frozen regression"
        pure $ ExistingArtifact $ Artifact script patch failure benchmark


data Snapshot = Snapshot {path :: FilePath, sha256 :: Fingerprint}
  deriving stock (Eq, Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Baseline = Pristine | PreparedCheckpoint Snapshot
  deriving stock (Eq, Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Side = Base | Head
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" Side


data Revisions = BaseOnly Revision | HeadOnly Revision | Compare Revision Revision


instance AE.FromJSON Revisions where
  parseJSON value =
    AE.parseJSON @[(Side, Revision)] value >>= \case
      [(Base, baseline)] -> pure $ BaseOnly baseline
      [(Head, candidate)] -> pure $ HeadOnly candidate
      [(Base, baseline), (Head, candidate)] -> pure $ Compare baseline candidate
      _ -> fail "Expected pinned baseline, candidate, or ordered baseline/candidate comparison"


-- | @headWorkspace@: the head side resumes from its own build when the session prepared one; otherwise from @workspace@.
data RegressionRequest artifact = RegressionRequest {projectId :: ProjectId, runId :: Identifier "run", attemptId :: Identifier "attempt", sessionId :: Identifier "session", base :: Revision, imageBuildId :: ImageId, workspace :: Baseline, headWorkspace :: Maybe Baseline, artifact :: artifact, revisions :: Revisions, ownerPid :: Maybe Word32}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data ReportState = Running | Completed | Incomplete
  deriving stock (Generic, Read, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" ReportState


data CheckState = Passed | Failed | Blocked | Invalidated | TimedOut | OutputLimit | OutOfMemory | CleanupFailed
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" CheckState


data Placement = Injected | Retained
  deriving stock (Generic, Read, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" Placement


data LogExit = Exited Int | LogLimit
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data Resources = Resources {cpus :: Word16, memoryMiB :: Word32}
  deriving stock (Eq, Generic)
  deriving anyclass (AE.ToJSON)


data ExecutionKey = ExecutionKey {id :: Identifier "execution", side :: Side, revision :: Revision}


data Measurement = Measurement {status :: CheckState, exitCode :: Maybe Int, configuredResources :: Resources, resourceCostStatus :: ResourceCost, durationMs :: Double, logBytes :: Word32, logSha256 :: Fingerprint, tail :: Text, logPath :: Maybe Text, vmId :: Maybe Text, reason :: Maybe Text, sourceBefore :: Maybe Fingerprint, sourceAfter :: Maybe Fingerprint, testFilesSha256 :: Maybe Fingerprint, testPatchDisposition :: Maybe Placement, restoreMs :: Maybe Double, restoreBytesCopied :: Maybe Word64, runtime :: Maybe CheckRuntime}


data CheckExecution = Pending ExecutionKey | Measured ExecutionKey Measurement


instance AE.ToJSON CheckExecution where
  toJSON execution = AE.object $ case execution of
    Pending key -> fields key <> ["status" AE..= ("starting" :: Text), "exitCode" AE..= AE.Null]
    Measured key value ->
      fields key
        <> [ "status" AE..= value.status
           , "exitCode" AE..= value.exitCode
           , "configuredResources" AE..= value.configuredResources
           , "resourceCostStatus" AE..= value.resourceCostStatus
           , "durationMs" AE..= value.durationMs
           , "logBytes" AE..= value.logBytes
           , "logSha256" AE..= value.logSha256
           , "tail" AE..= value.tail
           , "logPath" AE..= value.logPath
           , "vmId" AE..= value.vmId
           , "reason" AE..= value.reason
           , "sourceBefore" AE..= value.sourceBefore
           , "sourceAfter" AE..= value.sourceAfter
           , "testFilesSha256" AE..= value.testFilesSha256
           , "testPatchDisposition" AE..= value.testPatchDisposition
           , "benchmark" AE..= (value.runtime >>= (.benchmark))
           ]
    where
      fields key = ["id" AE..= key.id, "side" AE..= key.side, "revision" AE..= key.revision]


data RegressionReport = RegressionReport {id :: Identifier "check", projectId :: ProjectId, runId :: Identifier "run", attemptId :: Identifier "attempt", imageBuildId :: ImageId, workspace :: Maybe Fingerprint, createdAt :: UTCTime, scriptSha256 :: Fingerprint, testPatchSha256 :: Maybe Fingerprint, regressionSha256 :: Fingerprint, failureMessage :: Text, benchmark :: Maybe Workload, status :: ReportState, results :: [CheckExecution]}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data RegressionKind = ScriptCheck {sha256 :: Fingerprint} | InjectedTest {sha256 :: Fingerprint} | RetainedTest {sha256 :: Fingerprint}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data RegressionReceipt = RegressionReceipt {id :: Identifier "execution", attemptId :: Identifier "attempt", checkId :: Identifier "check", side :: Side, revision :: Revision, imageBuildId :: ImageId, workspace :: Maybe Fingerprint, scriptSha256 :: Fingerprint, regression :: Maybe RegressionKind, status :: CheckState, exitCode :: Maybe Int, durationMs :: Word64, cpus :: Word16, memoryMiB :: Word32, logBytes :: Word32, logSha256 :: Fingerprint, restoreMs :: Maybe Word64, restoreBytesCopied :: Maybe Word64, runtime :: Maybe CheckRuntime}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data RegressionResult = RegressionResult {report :: RegressionReport, receipts :: [RegressionReceipt], isError :: Bool}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data RegressionError = ComparisonBudgetExhausted | RegressionUnavailable | TestFilesRejected TestPatchError
  deriving stock (Show)
  deriving anyclass (Exception)


regressionErrorText :: RegressionError -> Text
regressionErrorText = \case
  ComparisonBudgetExhausted -> "Local check comparison budget is exhausted (3 verdicts, 8 attempts per phase); submit with the evidence already recorded"
  RegressionUnavailable -> "Native regression could not produce retained evidence"
  TestFilesRejected failure -> testPatchErrorText failure


data TestPatchError = InvalidTestTarget | TestPatchTooLarge | TestPatchUnavailable
  deriving stock (Eq, Show)


testPatchErrorText :: TestPatchError -> Text
testPatchErrorText = \case
  InvalidTestTarget -> "Supply only new or changed regular test files; unchanged files, symlinks and directories cannot be frozen through testFiles"
  TestPatchTooLarge -> "Generated regression patch exceeds its 256 KiB byte limit"
  TestPatchUnavailable -> "Git could not generate the regression patch"


renderTestPatch :: FilePath -> Text -> TestFiles -> IO (Either TestPatchError Text)
renderTestPatch checkout base (TestFiles files) = do
  environment <- getEnvironment
  outcome <- tryAny $ withSystemTempDirectory "monoscope-test-index" \temporary -> runExceptT do
    let reject :: TestPatchError -> ExceptT TestPatchError IO value
        reject = hoistEither . Left
        git directory input args = ExceptT $ withProcessTerm (setStdin (byteStringInput $ toLazy input) $ setStdout createPipe $ HostGit.command environment HostGit.Local directory $ ["--literal-pathspecs", "-c", "core.ignoreCase=false"] <> args) \process -> do
          bytes <- BS.hGet (getStdout process) 262145
          if BS.length bytes > 262144
            then pure $ Left TestPatchTooLarge
            else do
              status <- waitExitCode process
              pure $ if status == ExitSuccess then Right bytes else Left TestPatchUnavailable
        bare = temporary </> "index.git"
    -- This private bare index never executes source or exposes alternates to a guest.
    void $ git temporary "" ["clone", "--bare", "--shared", "--", checkout, bare]
    void $ git bare "" ["read-tree", toString base]
    for_ files \file -> do
      entry <- git bare "" ["ls-files", "--stage", "-z", "--", toString file.path]
      (mode, previous) <- case filter (not . T.null) $ T.splitOn "\0" $ decodeUtf8 @Text entry of
        [] -> pure ("100644", Nothing)
        [row] -> case T.splitOn "\t" row of
          [metadata, name] | name == file.path -> case words metadata of
            [mode, blob, "0"] | mode `elem` ["100644", "100755"] -> pure (toString mode, Just blob)
            _ -> reject InvalidTestTarget
          _ -> reject InvalidTestTarget
        _ -> reject InvalidTestTarget
      blob <- T.strip . decodeUtf8 @Text <$> git bare (encodeUtf8 file.content) ["hash-object", "-w", "--stdin"]
      when (previous == Just blob) $ reject InvalidTestTarget
      void $ git bare "" ["update-index", "--add", "--cacheinfo", mode, toString blob, toString file.path]
    bytes <- git bare "" ["diff", "--cached", "--binary", "--no-ext-diff", "--no-textconv", "--no-color", "--no-relative", "--src-prefix=a/", "--dst-prefix=b/", toString base, "--"]
    hoistEither $ if BS.null bytes then Left InvalidTestTarget else first (const InvalidTestTarget) $ decodeUtf8' bytes
  pure $ join $ first (const TestPatchUnavailable) outcome


data SandboxFailure = SandboxCleanupFailed | SandboxOwnerLost
  deriving stock (Show)
  deriving anyclass (Exception)


data Workspace :: Effect where
  MaintainWorkspaces :: FilePath -> Workspace m (Either Text MaintenanceReport)
  PruneWorkspaces :: PruneOptions -> FilePath -> Workspace m (Either Text PruneReport)
  RunWorkspace :: Options -> Operation -> FilePath -> Workspace m (Either Text (Maybe Prepared))
  WithWorkspace :: Options -> FilePath -> (Maybe Leased -> m a) -> Workspace m (Either Text a)
  RunRegression :: RegressionOptions -> FilePath -> Workspace m (Either RegressionError RegressionResult)


type instance DispatchOf Workspace = 'Dynamic


makeEffect ''Workspace


instance AE.ToJSON (Command result) where
  toJSON = $(ATH.mkToJSON AE.defaultOptions ''Command)
  toEncoding = $(ATH.mkToEncoding AE.defaultOptions ''Command)


runWorkspaceTest :: (Options -> Operation -> FilePath -> Either Text (Maybe Prepared)) -> (RegressionOptions -> FilePath -> Either RegressionError RegressionResult) -> (PruneOptions -> FilePath -> Either Text PruneReport) -> (FilePath -> Either Text MaintenanceReport) -> Eff (Workspace ': es) a -> Eff es a
runWorkspaceTest respond respondRegression respondPrune respondMaintenance = interpret $ \env -> \case
  MaintainWorkspaces config -> pure $ respondMaintenance config
  PruneWorkspaces options requestFile -> pure $ respondPrune options requestFile
  RunWorkspace options operation requestFile -> pure $ respond options operation requestFile
  WithWorkspace options requestFile action -> case respond options Lookup requestFile of
    Left message -> pure $ Left message
    Right prepared -> localSeqUnlift env $ \unlift -> Right <$> unlift (action $ fmap (\value -> Leased value (value.path <> ".resume")) prepared)
  RunRegression options requestFile -> pure $ respondRegression options requestFile


runWorkspaceReal :: IOE :> es => Eff (Workspace ': es) a -> Eff es a
runWorkspaceReal = interpret $ \env -> \case
  MaintainWorkspaces config -> liftIO $ bounded "Workspace maintenance" 420 $ maintain =<< decode @MaintenanceOptions =<< readBounded config 65536
  PruneWorkspaces options requestFile -> liftIO $ bounded "Checkpoint pruning" 420 do
    request <- decode @PruneRequest =<< readBounded requestFile 65536
    withOwner request.ownerPid $ prune RetainUnarchived options request
  RunWorkspace options operation requestFile -> liftIO do
    let budget = case operation of Prepare _ _ _ seconds -> seconds; (Lookup; Archive; Restore) -> 420
    bounded "Workspace preparation or integrity verification" budget do
      request <- decode =<< readBounded requestFile 65536
      withOwner request.ownerPid $ case operation of
        Lookup -> do
          root <- canonicalizePath options.cacheDir
          withProjectLock root request.projectId $ lookupWorkspace Nothing options operation request
        Prepare shape access checkout seconds -> do
          started <- getMonotonicTime
          lookupWorkspace Nothing options operation request `Exception.catch` \(WarmStartFailed why) -> do
            left <- (\now -> seconds - ceiling (now - started)) <$> getMonotonicTime
            lookupWorkspace (Just why) options (Prepare shape access checkout left) request
        (Archive; Restore) -> lookupWorkspace Nothing options operation request
  WithWorkspace options requestFile action -> localSeqUnliftIO env $ \unlift -> liftIO do
    outcome <- tryAny do
      request <- decode =<< readBounded requestFile 65536
      withOwner request.ownerPid $ leaseWorkspace options request (tryAny . unlift . action)
    case outcome of
      Left failure -> pure $ Left $ failed "Workspace preparation or integrity verification" failure
      Right result -> Right <$> either throwIO pure result
  RunRegression options requestFile -> liftIO do
    outcome <- tryAny $ Timeout.timeout (420 * 1000000) do
      request <- decode =<< readBounded requestFile (2 * 1048576)
      withOwner request.ownerPid $ verifyRegression options request
    pure $ case outcome of
      Right (Just result) -> Right result
      Left failure -> Left $ fromMaybe RegressionUnavailable $ fromException failure
      _ -> Left RegressionUnavailable
  where
    -- A host step within its budget; a failure names the step and its cause.
    bounded :: Text -> Int -> IO a -> IO (Either Text a)
    bounded step seconds act =
      tryAny (Timeout.timeout (seconds * 1000000) act) <&> \case
        Right (Just a) -> Right a
        Right Nothing -> Left $ step <> " timed out after " <> show seconds <> "s"
        Left e -> Left $ failed step e
    failed :: Text -> SomeException -> Text
    failed step e = step <> " failed: " <> toText (displayException e)


maintain :: MaintenanceOptions -> IO MaintenanceReport
maintain options = do
  createDirectoryIfMissing True options.cacheDir
  root <- canonicalizePath options.cacheDir
  canonical root
  withFileLock (root </> ".maintenance.lock") Exclusive \_ -> do
    names <- listDirectory root
    let project name = do
          uuid <- UUID.fromText $ toText name
          guard $ projectText (ProjectId uuid) == name
          pure $ ProjectId uuid
    recognized <- filterM (doesDirectoryExist . (</> "workspaces") . (root </>) . projectText) $ mapMaybe project names
    before <- allocated root
    recovery <- forM recognized \pid -> do
      outcome <- tryAny $ reclaimLeases root pid >> recoverStages root options.remote pid
      pure (pid, outcome)
    now <- getCurrentTime
    disks <-
      concat <$> forM recognized \pid -> do
        let directory = root </> projectText pid </> "sticky"
        present <- doesDirectoryExist directory
        if not present
          then pure []
          else do
            canonical directory
            paths <- listDirectory directory
            forM [directory </> name | name <- paths, Just key <- [T.stripSuffix ".ext4" (toText name)], isJust (mkFingerprint key)] \path -> do
              status <- Posix.getSymbolicLinkStatus path
              pure (posixSecondsToUTCTime $ Posix.modificationTimeHiRes status, pid, path)
    let oldest = sortWith (\(used, _, _) -> used) disks
        expiry = addUTCTime (negate $ 14 * nominalDay) now
    pending <- filterM (\(_, _, path) -> doesFileExist (path <> ".pending")) oldest
    (backupFailures, backups) <-
      partitionEithers <$> forM (take 2 pending) \(_, pid, path) -> do
        outcome <- tryAny $ Timeout.timeout (90 * 1000000) $ backupCache options.remote pid path
        pure $ maybeToRight pid $ join $ rightToMaybe outcome
    let transferred measure = viaNonEmpty (sum . fmap measure) backups
    space <- rightToMaybe <$> tryAny (diskSpace root)
    let pressure = options.minFreePercent /= Just 0 && maybe False (\(size, free) -> free < size `div` 5) space
    usedAfterRecovery <- allocated root
    budget <- either (const options.maxBytes) (\(size, free) -> pressureBudget (fromMaybe 15 options.minFreePercent) options.maxBytes size free usedAfterRecovery) <$> tryAny (diskSpace root)
    removedImages <- collectImages root recognized budget
    usedAfterImages <- if null removedImages then pure usedAfterRecovery else allocated root
    -- Every project is pruned each run, not only over budget: entries idle for a week leave for the remote anyway.
    initial <- forM recognized \pid -> (pid,) <$> allocated (root </> projectText pid)
    (reports, failed, _) <-
      foldM
        ( \(reports, failed, used) (pid, _) -> do
            let parent = root </> projectText pid
            outcome <- tryAny do
              canonical parent
              Posix.getSymbolicLinkStatus parent >>= ensure . Posix.isDirectory
              leases <- doesDirectoryExist (parent </> "leases")
              bytes <- measureAllocation $ (parent </> "workspaces") :| [parent </> "leases" | leases]
              let target = fromInteger $ max 0 (toInteger bytes - max 0 (toInteger used - toInteger budget))
              prune ArchiveIdle (PruneOptions root options.remote) (PruneRequest pid target Nothing)
            after <- allocated root
            pure $ case outcome of
              Right report -> (report : reports, failed, after)
              Left _ -> (reports, pid : failed, after)
        )
        ([], [pid | (pid, Left _) <- recovery] <> [action.projectId | (_, Right actions) <- recovery, action <- actions, StageRecoveryFailed <- [action.outcome]], usedAfterImages)
        (sortOn (negate . toInteger . snd) initial)
    -- Prefer rebuilding a checkout over throwing away its repository's whole package store.
    remaining <- allocated root
    for_ oldest \(used, _, path) -> when (pressure || remaining > budget || used < expiry)
      $ void
      $ withTryFileLock (path <> ".lock") Exclusive \_ -> do
        status <- Posix.getSymbolicLinkStatus path
        when (Posix.isRegularFile status && Posix.linkCount status == 1) do
          (size, free) <- if pressure then diskSpace root else pure (0, 0)
          overBudget <- if remaining > budget then (> budget) <$> allocated root else pure False
          when (used == posixSecondsToUTCTime (Posix.modificationTimeHiRes status) && (overBudget || used < expiry || free < size * 35 `div` 100)) $ Posix.removeLink path
    after <- allocated root
    let utilization = do
          (size, free) <- space
          guard (size > 0)
          pure $ 100 * (1 - fromIntegral free / fromIntegral size)
    pure $ MaintenanceReport utilization before after budget (reverse reports) (backupFailures <> reverse failed) [name | name <- names, name /= ".maintenance.lock", maybe True (`notElem` recognized) $ project name] removedImages (concat [actions | (_, Right actions) <- recovery]) (transferred fst) (transferred snd)
  where
    allocated path = measureAllocation $ one path
    diskSpace :: FilePath -> IO (Word64, Word64)
    diskSpace path = do
      output <- decodeUtf8 @Text <$> readProcessStdout_ (proc "df" ["-Pk", path])
      case mapMaybe (readMaybe . toString) . words <$> drop 1 (lines output) of
        [size : _ : free : _] -> pure (size * 1024, free * 1024)
        _ -> fail "Unreadable df output"


-- | The cache's budget: its configured size, shrunk by however far the disk it shares has fallen under @percent@ free.
--
-- >>> pressureBudget 15 100 1000 200 50
-- 100
-- >>> pressureBudget 15 1000 1000 100 400
-- 350
-- >>> pressureBudget 15 300 1000 100 400
-- 300
-- >>> pressureBudget 15 1000 1000 0 100
-- 0
-- >>> pressureBudget 0 1000 1000 0 100
-- 1000
pressureBudget :: Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> Word64
pressureBudget percent maxBytes size free used =
  let deficit = toInteger size * toInteger percent `div` 100 - toInteger free
   in if deficit <= 0 then maxBytes else min maxBytes $ fromInteger $ max 0 $ toInteger used - deficit


workspaceManifests :: FilePath -> IO [(FilePath, Manifest)]
workspaceManifests parent = do
  names <- listDirectory parent
  let retained name = isJust (mkFingerprint $ toText name) || "partial-" `isPrefixOf` name
  catMaybes <$> forM (filter retained names) \name ->
    rightToMaybe <$> tryAny do
      let path = parent </> name
      canonical path
      (path,) <$> (decode =<< readBounded (path </> "manifest.json") 65536)


-- | Unreferenced imports expire after three days. Under pressure reclaim the oldest
-- idle imports before dropping a freshly built workspace from a busy project.
collectImages :: FilePath -> [ProjectId] -> Word64 -> IO [FilePath]
collectImages root projects budget = do
  now <- getCurrentTime
  let objects = root </> "gondolin" </> "images" </> "objects"
  retained <- concat <$> traverse (\pid -> workspaceManifests (root </> projectText pid </> "workspaces")) projects
  let referenced = [takeFileName m.assetDir | (_, m) <- retained]
  configured <- lookupEnv "IMPACT_REVIEW_GUEST_IMAGE"
  let active path = do
        metadata <- rightToMaybe <$> tryAny (decode @AE.Object =<< readBounded (path </> "manifest.json") 65536)
        pure $ toString <$> (metadata >>= KM.lookup "buildId" >>= AET.parseMaybe (AE.parseJSON @Text))
      usage name = do
        let image = objects </> name
        canonical image
        modified <- getModificationTime image
        accessed <- listDirectory image >>= traverse (fmap (posixSecondsToUTCTime . Posix.accessTimeHiRes) . Posix.getFileStatus . (image </>))
        pure $ foldr max modified accessed
  pinned <- catMaybes <$> traverse active [path <> suffix | path <- toList configured, suffix <- ["", ".prev"]]
  present <- doesDirectoryExist objects
  candidates <- if present then listDirectory objects else pure []
  imports <- traverse (traverseToSnd usage) $ filter (`notElem` (pinned <> referenced)) candidates
  catMaybes <$> forM (sortWith snd imports) \(name, used) -> runMaybeT do
    guard $ used < addUTCTime (-nominalDay) now
    unless (used < addUTCTime (negate $ 3 * nominalDay) now) do
      guard $ isJust $ UUID.fromString name
      liftIO (measureAllocation $ one root) >>= guard . (> budget)
    liftIO (usage name) >>= guard . (== used)
    name <$ liftIO (removePathForcibly $ objects </> name)


stageKind :: StagePhase -> StageKind
stageKind = \case
  StageDownload -> DownloadStage
  StageReclaiming proof -> kind proof
  StageClosed value -> value
  StageRecovered proof -> kind proof
  where
    kind = \case PartialDownload -> DownloadStage; ArchivedDownload _ -> DownloadStage; ArchivedEviction _ -> EvictionStage


stagePrefix :: StageKind -> FilePath
stagePrefix = \case DownloadStage -> ".restore-"; EvictionStage -> ".evict-"


stagePaths :: FilePath -> StageRecord -> Stage
stagePaths root record =
  let Identifier identifier = record.id
      name = toString $ UUID.toText identifier
      project = root </> projectText record.identity.projectId
   in Stage record (project </> "workspaces" </> (stagePrefix (stageKind record.phase) <> name)) (project </> "stages" </> (name <> ".json"))


withStage :: FilePath -> StageOperation -> (FilePath -> IO a) -> IO a
withStage root operation action = do
  identifier <- Identifier <$> UUID4.nextRandom
  now <- getCurrentTime
  let (identity, phase) = case operation of
        DownloadOperation value -> (value, StageDownload)
        EvictionOperation verified -> (verified.identity, StageReclaiming $ ArchivedEviction verified.snapshot)
      staged = stagePaths root $ StageRecord identifier identity phase now now Unpriced
      records = takeDirectory staged.journal
  createDirectoryIfMissing True records
  canonical records
  Posix.setFileMode records 0o700
  sync $ takeDirectory records
  withFileLock (staged.journal <> ".lock") Exclusive $ \_ ->
    bracket
      (do publish staged.journal staged.record; createDirectory staged.path; Posix.setFileMode staged.path 0o700; sync $ takeDirectory staged.path; pure staged)
      ( \value -> case operation of
          DownloadOperation _ -> do
            removePathForcibly value.path
            saveStage value $ StageClosed DownloadStage
          EvictionOperation verified -> reclaimStage value $ ArchivedEviction verified
      )
      (action . (.path))


saveStage :: Stage -> StagePhase -> IO ()
saveStage staged phase = do
  now <- getCurrentTime
  publish staged.journal staged.record{phase = phase, updatedAt = now}


reclaimStage :: Stage -> Reclamation VerifiedRemoteCopy -> IO ()
reclaimStage staged proof = do
  for_ proof $ ensure . (== staged.record.identity) . (.identity)
  let saved = fmap (.snapshot) proof
  saveStage staged $ StageReclaiming saved
  removePathForcibly staged.path
  sync $ takeDirectory staged.path
  saveStage staged $ StageRecovered saved


checkpointFiles :: StageKind -> [FilePath]
checkpointFiles kind =
  ["baseline.qcow2", "manifest.json", "last-used.json", "baseline.qcow2.verified", "cache.ext4"] <> case kind of
    DownloadStage -> []
    EvictionStage -> ["head.json", "head.qcow2", "head.ext4"]


recoverStages :: FilePath -> FilePath -> ProjectId -> IO [StageRecovery]
recoverStages root remoteFile pid = do
  let parent = root </> projectText pid </> "workspaces"
      records = root </> projectText pid </> "stages"
  present <- doesDirectoryExist records
  if not present
    then pure []
    else do
      canonical parent
      canonical records
      result <- withTryFileLock (parent </> ".native.lock") Exclusive \_ -> do
        names <- listDirectory parent
        forM (mapMaybe parseName names) \(kind, identifier) -> do
          let Identifier uid = identifier
              journal = records </> toString (UUID.toText uid) <> ".json"
          attempted <- tryAny do
            held <- Posix.getSymbolicLinkStatus $ journal <> ".lock"
            ensure $ Posix.isRegularFile held && Posix.linkCount held == 1
            withTryFileLock (journal <> ".lock") Exclusive $ \_ -> do
              record <- decode @StageRecord =<< readBounded journal 65536
              ensure $ record.id == identifier && record.identity.projectId == pid && stageKind record.phase == kind
              let staged = stagePaths root record
              canonical staged.path
              Posix.getSymbolicLinkStatus staged.path >>= ensure . Posix.isDirectory
              let content = if kind == EvictionStage then staged.path </> "entry" else staged.path
              entries <- listDirectory staged.path
              when (kind == EvictionStage) $ ensure $ all (== "entry") entries
              files <-
                if kind == EvictionStage && null entries
                  then pure []
                  else do
                    canonical content
                    listDirectory content
              ensure $ all (`elem` checkpointFiles kind) files
              for_ files \file -> do
                status <- Posix.getSymbolicLinkStatus $ content </> file
                ensure $ Posix.isRegularFile status && Posix.linkCount status == 1
              selected <- case record.phase of
                StageClosed _ -> invalid
                StageRecovered _ -> invalid
                StageReclaiming proof -> pure proof
                StageDownload ->
                  if "manifest.json" `elem` files
                    then do
                      manifest <- decode @Manifest =<< readBounded (content </> "manifest.json") 65536
                      ensure $ manifest.identity == record.identity
                      pure $ ArchivedDownload $ manifestFingerprint manifest
                    else pure PartialDownload
              case selected of
                PartialDownload -> ensure $ "manifest.json" `notElem` files
                ArchivedDownload _ -> pass
                ArchivedEviction _ -> pass
              for_ selected \expected -> do
                when ("baseline.qcow2" `elem` files) $ fingerprint (content </> "baseline.qcow2") >>= ensure . (== expected)
                when ("manifest.json" `elem` files) do
                  manifest <- decode @Manifest =<< readBounded (content </> "manifest.json") 65536
                  ensure $ manifest.identity == record.identity && manifestFingerprint manifest == expected
              archived <- tryAny $ traverse (\expected -> do remote <- readRemote remoteFile; connection <- connectStorage remote; verifyRemote remote connection record.identity expected) selected
              case archived of
                Left _ -> pure $ StageRetained ArchiveUnavailable
                Right verified -> do
                  reclaimed <- tryAny $ reclaimStage staged verified
                  pure $ either (const StageRecoveryFailed) (const $ StageRemoved selected) reclaimed
          pure $ StageRecovery pid identifier $ either (const $ StageRetained InvalidEntry) (fromMaybe $ StageRetained Pinned) attempted
      pure $ fromMaybe [] result
  where
    parseName name =
      viaNonEmpty
        head
        [(kind, Identifier identifier) | kind <- [DownloadStage, EvictionStage], Just text <- [T.stripPrefix (toText $ stagePrefix kind) $ toText name], Just identifier <- [UUID.fromText text], UUID.toText identifier == text]


allocatedSizes :: NonEmpty FilePath -> IO [Word64]
allocatedSizes paths = do
  output <- decodeUtf8 @Text <$> readProcessStdout_ (proc "du" $ "-sk" : toList paths)
  forM (lines output) \line -> do
    size <- maybe invalid pure $ viaNonEmpty head (words line) >>= readMaybe @Word64 . toString
    ensure $ size <= maxBound `div` 1024
    pure $ size * 1024


measureAllocation :: NonEmpty FilePath -> IO Word64
measureAllocation paths = do
  bytes <- sum . map toInteger <$> allocatedSizes paths
  ensure $ bytes <= toInteger (maxBound :: Word64)
  pure $ fromInteger bytes


verifyRemote :: Remote -> Minio.MinioConn -> Identity -> FileFingerprint -> IO VerifiedRemoteCopy
verifyRemote remote connection identity expected = do
  let prefix = "agent-workspaces/v1/" <> toText (projectText identity.projectId) <> "/" <> digestText (identityKey identity) <> "/" <> digestText expected.sha256
  ensure $ expected.bytes <= remote.maxBytes
  encoded <- storage connection do
    response <- Minio.getObject remote.bucket (prefix <> ".json") Minio.defaultGetObjectOptions
    runConduit $ response.gorObjectStream .| CC.takeE 65537 .| CC.sinkLazy
  ensure $ LBS.length encoded <= 65536
  archived <- decode @Manifest $ toStrict encoded
  ensure $ archived.identity == identity && manifestFingerprint archived == expected
  (context, size) <- storage connection do
    response <- Minio.getObject remote.bucket (prefix <> ".qcow2") Minio.defaultGetObjectOptions
    liftIO $ ensure $ response.gorObjectInfo.oiSize == fromIntegral expected.bytes
    runConduit $ response.gorObjectStream .| CC.takeE (fromIntegral expected.bytes + 1) .| CC.foldl (\(!context, !count) chunk -> (hashUpdate context chunk, count + fromIntegral (BS.length chunk))) (hashInit :: Context SHA256, 0 :: Word64)
  ensure $ size == expected.bytes && Fingerprint (show $ hashFinalize context) == expected.sha256
  pure $ VerifiedRemoteCopy identity expected


manifestFingerprint :: Manifest -> FileFingerprint
manifestFingerprint manifest = FileFingerprint manifest.sha256 manifest.bytes


prune :: ArchivePolicy -> PruneOptions -> PruneRequest -> IO PruneReport
prune archivePolicy options request = do
  started <- getMonotonicTimeNSec
  now <- getCurrentTime
  root <- canonicalizePath options.cacheDir
  withProjectLock root request.projectId do
    -- Without object storage nothing can be archived, but the local cleanup still runs.
    objectStore <- rightToMaybe <$> tryAny (readRemote options.remote >>= traverseToSnd connectStorage)
    let project = root </> projectText request.projectId
        parent = project </> "workspaces"
        leases = project </> "leases"
        directory key = parent </> toString (digestText key)
        measure = do
          present <- doesDirectoryExist leases
          when present $ canonical leases
          sizes <- allocatedSizes $ parent :| [leases | present]
          case sizes of
            [cached] -> pure (cached, 0)
            [cached, leased] -> do
              ensure $ toInteger cached + toInteger leased <= toInteger (maxBound :: Word64)
              pure (cached + leased, leased)
            _ -> invalid
        readEntry key = do
          let entry = directory key
          canonical entry
          Posix.getSymbolicLinkStatus entry >>= ensure . Posix.isDirectory
          names <- listDirectory entry
          ensure $ all (`elem` checkpointFiles EvictionStage) names
          manifest <- decode @Manifest =<< readBounded (entry </> "manifest.json") 65536
          ensure $ manifest.identity.projectId == request.projectId && identityKey manifest.identity == key
          stamp <- tryIOError $ readBounded (entry </> "last-used.json") 65536
          lastUsed <- case stamp of Left failure | isDoesNotExistError failure -> pure manifest.createdAt; Left failure -> throwIO failure; Right bytes -> decode bytes
          status <- Posix.getSymbolicLinkStatus $ entry </> "baseline.qcow2"
          ensure $ Posix.isRegularFile status
          pure $ CacheEntry key manifest lastUsed status
    let journals = project </> "prunes"
    createDirectoryIfMissing True journals
    canonical journals
    Posix.setFileMode journals 0o700
    identifier <- Identifier <$> UUID4.nextRandom
    let record = PruneRecord identifier request.projectId now PruneStarted
        Identifier uid = identifier
        save outcome = publish (journals </> toString (UUID.toText uid) <> ".json") (record :: PruneRecord){outcome}
    save PruneStarted
    -- A build killed mid-way (deploy, timeout) leaves its temporary directory; none outlives an hour. A timed-out
    -- build's resumable partial is dropped once nothing has resumed it for two days.
    leftovers <-
      listDirectory parent >>= filterM \name -> do
        let stale age = (< addUTCTime (negate age) now) <$> getModificationTime (parent </> name)
        reclaim <- if ".prepare-" `isPrefixOf` name then stale (6 * 3600) else if "partial-" `isPrefixOf` name then stale (2 * nominalDay) else pure False
        reclaim <$ when reclaim (removePathForcibly $ parent </> name)
    names <- filter (`notElem` leftovers) <$> listDirectory parent
    let keys = mapMaybe (mkFingerprint . toText) names
        idle entry = case archivePolicy of ArchiveIdle -> entry.lastUsed < addUTCTime (negate $ 7 * nominalDay) now; RetainUnarchived -> False
        discard key = either (const $ EvictionFailed key) (const $ Discarded key) <$> tryAny (removePathForcibly (directory key) >> sync parent)
        leasedBy key = either (const False) ((> 1) . Posix.linkCount) <$> tryIOError (Posix.getSymbolicLinkStatus $ directory key </> "baseline.qcow2")
    checked <- forM keys $ \key -> (key,) <$> tryAny (readEntry key)
    -- An entry this build cannot read may be a newer worker's during a rolling deploy, so it stays until a week
    -- unused; then it is an older shape or a stray file nothing will read again.
    unusable <- forM [key | (key, Left _) <- checked] \key -> do
      touched <- foldr max (posixSecondsToUTCTime 0) . rights <$> traverse (tryIOError . getModificationTime) [directory key, directory key </> "last-used.json"]
      stuck <- if touched < addUTCTime (negate $ 7 * nominalDay) now then not <$> leasedBy key else pure False
      if stuck then discard key else pure $ Kept key InvalidEntry
    sticky <- case archivePolicy of
      ArchiveIdle -> elem ("PROOF_CACHE_DRIVES", "1") <$> getEnvironment
      RetainUnarchived -> pure False
    (before, leased) <- measure
    let initial = PruneReport request.projectId before before leased request.maxBytes (Seq.fromList unusable) [name | name <- names, name /= ".native.lock", isNothing $ mkFingerprint $ toText name] Unpriced
    save $ PruneRunning initial
    final <-
      foldM
        ( \report entry ->
            if report.afterBytes <= request.maxBytes && not (idle entry)
              then pure report
              else do
                action <-
                  if
                    | Posix.linkCount entry.status > 1 -> pure $ Kept entry.key Pinned
                    | sticky && isJust entry.manifest.cacheAccess -> discard entry.key
                    | otherwise -> do
                        diskFingerprint <- tryAny $ fingerprint $ directory entry.key </> "baseline.qcow2"
                        case diskFingerprint of
                          Left _ -> discard entry.key
                          Right measured | measured /= FileFingerprint entry.manifest.sha256 entry.manifest.bytes -> discard entry.key
                          Right _ -> do
                            proof <- tryAny do
                              let verify = maybe (fail "No object storage") (\(remote, connection) -> verifyRemote remote connection entry.manifest.identity (manifestFingerprint entry.manifest)) objectStore
                              archived <- tryAny verify
                              case (archived, archivePolicy) of
                                (Right verified, _) -> pure verified
                                (Left failure, RetainUnarchived) -> throwIO failure
                                (Left failure, ArchiveIdle) | sticky -> throwIO failure
                                (Left _, ArchiveIdle) -> do
                                  void $ transfer root entry.manifest.identity Upload options.remote \remote' prefix connection' -> uploadCheckpoint remote' prefix connection' $ Prepared{manifest = entry.manifest, path = directory entry.key </> "baseline.qcow2", outcome = Cached, cache = Nothing}
                                  verify
                            case proof of
                              -- The remote cannot take it (over its object limit, or unreachable); a week unused, it goes.
                              Left _ | idle entry -> discard entry.key
                              Left _ -> pure $ Kept entry.key ArchiveUnavailable
                              Right verified -> do
                                removed <- tryAny $ withStage root (EvictionOperation verified) \temporary -> do
                                  let retired = temporary </> "entry"
                                  renameDirectory (directory entry.key) retired
                                  sync parent
                                pure $ either (const $ EvictionFailed entry.key) (const $ Evicted entry.key) removed
                (after, pinned) <- measure
                let updated = report{afterBytes = after, leaseBytes = pinned, entries = report.entries Seq.|> action}
                save $ PruneRunning updated
                pure updated
        )
        initial
        (sortOn (.lastUsed) $ rights $ map snd checked)
    ended <- getMonotonicTimeNSec
    save $ PruneFinished final (fromIntegral (ended - started) / 1000000)
    pure final


-- | Retained host logs, by side, paired with the guest paths the report advertises for them.
regressionLogs :: RegressionOptions -> RegressionResult -> [(Side, FilePath, Text)]
regressionLogs options result =
  [ (key.side, options.artifactDir </> toString (UUID.toText check) </> (if key.side == Base then "base.log" else "head.log"), path)
  | let Identifier check = result.report.id
  , Measured key measured <- result.report.results
  , Just path <- [measured.logPath]
  ]


artifactHash :: Artifact -> Fingerprint
artifactHash artifact = sha $ toStrict $ Encoding.encodingToLazyByteString $ Encoding.pairs ("script" AE..= artifact.script <> "testPatch" AE..= artifact.testPatch <> "failureMessage" AE..= artifact.failureMessage <> foldMap ("benchmark" AE..=) artifact.benchmark)


testArtifactHash :: TestArtifact -> Text
testArtifactHash artifact = digestText $ artifactHash $ Artifact artifact.script (Just artifact.testPatch) artifact.failureMessage artifact.benchmark


verifierCommand :: [Text] -> GuestCommand
verifierCommand args = GuestCommand (agentCommand args) (Just "/workspace") False


verifierPrefix :: RPC -> IO [Text]
verifierPrefix rpc = testPrefix \command -> (.stdout) <$> rpc @Execution (Execute $ verifierCommand ["/bin/bash", "--noprofile", "--norc", "-c", command])


-- Supply the local object store before checks start. Retrying an absent default cost over six minutes.
-- Keep the curl fallback for guests with the earlier proof kit.
testPrefix :: (Text -> IO Text) -> IO [Text]
testPrefix run = do
  endpoint <-
    run
      """
      command -v proof-service >/dev/null || exit 0
      uses() { git -c safe.directory='*' grep -qIF "$@"; }
      minio() { s3=$(proof-service start minio) && [[ $s3 =~ ^http://minioadmin:minioadmin@127[.]0[.]0[.]1:[0-9]+$ ]]; }
      if [ -d src ] && uses TIMEFUSION_TEST_S3_ENDPOINT -- 'src/*.rs'; then
        if url=$(proof-service bucket timefusion-tests 2>/dev/null); then
          echo "TIMEFUSION_TEST_S3_ENDPOINT=$url"
        elif minio; then
          case $(curl -sS --max-time 10 -o /dev/null -w '%{http_code}' --aws-sigv4 aws:amz:us-east-1:s3 -X PUT "$s3/timefusion-tests") in
            200|409) echo "TIMEFUSION_TEST_S3_ENDPOINT=http://${s3#*@}" ;;
          esac
        fi
      elif uses --all-match -e MINIO_ENDPOINT -e http://127.0.0.1:9000 -- 'test/*' 'tests/*' && minio; then
        echo "MINIO_ENDPOINT=http://${s3#*@}"
      fi
      """
  let (key, address) = T.breakOn "=" $ T.strip endpoint
  pure case T.stripPrefix "=http://127.0.0.1:" address >>= readMaybe @Int . toString of
    Just port | key `elem` ["MINIO_ENDPOINT", "TIMEFUSION_TEST_S3_ENDPOINT"], port > 0 && port <= 65535 -> ["/usr/bin/env", key <> "=http://127.0.0.1:" <> show port]
    _ -> []


runWorkload :: ([Text] -> IO Execution) -> Workload -> IO (Maybe Trial)
runWorkload run (Workload argv) = runMaybeT do
  let execute = do
        start <- liftIO getMonotonicTimeNSec
        result <- liftIO $ run (toList argv)
        end <- liftIO getMonotonicTimeNSec
        let output = encodeUtf8 result.stdout
        guard $ result.exitCode == 0 && end > start && BS.length output <= 4096 && not (T.null $ T.strip result.stdout) && not (T.any (== '\xfffd') result.stdout)
        pure (end - start, sha output)
  (_, expected) <- execute
  let sample = do
        (ns, digest) <- execute
        ns <$ guard (digest == expected)
  void sample
  Trial <$> replicateM 15 sample <*> pure expected


data Verifier = Verifier {rpc :: RPC, vmId :: Text, stages :: Maybe RestoreStages, restoreMs :: Maybe Double, restoreBytesCopied :: Maybe Word64}


data Preloaded = Preloaded {digest :: Fingerprint, prefix :: [Text], prebootMs :: Word64, wakeMs :: Maybe Word64}


data Admission = Allocate Pool | Parked ((Verifier -> Preloaded -> IO ()) -> IO ())


data Standby = Standby {preboot :: IO (), claim :: RegressionOptions -> RegressionRequest Artifact -> (Maybe (Side -> Admission) -> IO ()) -> IO ()}


noStandby :: Standby
noStandby = Standby pass $ \_ _ use -> use Nothing


-- A plan, requested retry or completed exploratory check can arm one fresh pair. No user commands before handoff.
-- Keep the slot locks, bridge and snapshot lease until both closers have returned.
withStandby :: RegressionOptions -> Maybe Request -> ImageId -> Baseline -> IO (Maybe Baseline) -> Revision -> (Standby -> IO a) -> IO a
withStandby options (Just lease) image baseline readHead revision action | options.shape == Standard = do
  armed <- MVar.newMVar Nothing
  let park demand checkout target ref use = do
        ready <- newEmptyMVar
        done <- newEmptyMVar
        let build = withSandbox Held options.bridge \rpc -> do
              start <- getMonotonicTimeNSec
              capable <- rpc $ Preboot ()
              verifier <- startVerifier options checkout image baseline target rpc
              checkoutVerifier verifier target ref invalid
              digest <- sealSource rpc invalid
              prefix <- verifierPrefix rpc
              suspend <- if capable then isNothing <$> MVar.tryReadMVar demand else pure False
              when suspend $ rpc $ Park ()
              end <- getMonotonicTimeNSec
              let resume = do
                    before <- getMonotonicTimeNSec
                    rpc $ Wake ()
                    after <- getMonotonicTimeNSec
                    pure $ (after - before) `div` 1000000
              putMVar ready $ Just (suspend, verifier, Preloaded digest prefix ((end - start) `div` 1000000) <$> if suspend then Just <$> resume else pure Nothing)
              takeMVar done
        withAsync (build `Exception.finally` void (MVar.tryPutMVar ready Nothing)) \task -> do
          let takeGuest = do
                (suspended, verifier, resume) <- takeMVar ready >>= maybe invalid pure
                pure $ (suspended,) do
                  loaded <- resume
                  pure $ Parked \run -> run verifier loaded `Exception.finally` (putMVar done () >> wait task)
          use takeGuest (wait task)
      reserve demand offer = whenLeftM_ (race readHead $ readMVar demand) $ startPair demand offer
      startPair demand offer headSnapshot = withSlot SparePair do
        checkout <- canonicalizePath options.checkout
        idle <- verifiersIdle
        when idle $ park demand checkout baseline lease.base \base closeBase ->
          park demand checkout (fromMaybe baseline headSnapshot) revision \candidate closeHead -> do
            pair <- Timeout.timeout 25000000 $ (,) <$> base <*> candidate
            for_ pair \((pausedBase, wakeBase), (pausedHead, wakeHead)) -> do
              wanted <- waitWhileIdle demand $ if pausedBase && pausedHead then 180 else 45
              when wanted do
                (left, right) <- maybe invalid pure =<< Timeout.timeout 5000000 (concurrently wakeBase wakeHead)
                putMVar offer $ Just (headSnapshot, \case Base -> left; Head -> right)
                closeBase >> closeHead
      matches :: RegressionOptions -> RegressionRequest Artifact -> Maybe Baseline -> Bool
      matches current request cached =
        current.shape
          == Standard
          && current.checkout
          == options.checkout
          && current.image
          == options.image
          && current.bridge
          == options.bridge
          && request.projectId
          == lease.projectId
          && request.base
          == lease.base
          && request.imageBuildId
          == image
          && request.workspace
          == baseline
          && request.headWorkspace
          == cached
          && case request.revisions of Compare base candidate -> base == lease.base && candidate == revision; _ -> False
      arm = Exception.mask \restore -> MVar.modifyMVar_ armed \current -> do
        running <- maybe (pure False) (\(task, _, _) -> isNothing <$> poll task) current
        if running
          then pure current
          else do
            demand <- newEmptyMVar
            offer <- newEmptyMVar
            task <- async $ restore (reserve demand offer) `Exception.finally` void (MVar.tryPutMVar offer Nothing)
            pure $ Just (task, demand, offer)
      disarm = MVar.swapMVar armed Nothing
      stop = traverse_ \(task, _, _) -> cancel task
      claim current request use = bracket disarm stop \case
        Nothing -> use Nothing
        Just (task, demand, offer) -> do
          pair <- if independent request.artifact then putMVar demand () >> takeMVar offer else pure Nothing
          case pair of
            Just (cached, guests) | matches current request cached -> use $ Just guests
            _ -> cancel task >> use Nothing
  action (Standby arm claim) `Exception.finally` (disarm >>= stop)
withStandby _ _ _ _ _ _ action = action noStandby


startVerifier :: RegressionOptions -> FilePath -> ImageId -> Baseline -> Baseline -> RPC -> IO Verifier
startVerifier options checkout imageId baseline target rpc = do
  image <- resolvePinned rpc options.image $ Just imageId
  ensure $ image.buildId == imageId
  let Resources{cpus, memoryMiB} = shapeResources options.shape
      sandbox = Sandbox image.assetDir cpus memoryMiB RegistryCow $ one ("/checkout", checkout)
  (stages, restoreMs, restoreBytesCopied) <- case target of
    Pristine -> rpc (Create sandbox) $> (Nothing, Nothing, Nothing)
    PreparedCheckpoint snapshot -> do
      start <- getMonotonicTimeNSec
      verifySnapshot snapshot
      resume <- case baseline of
        PreparedCheckpoint base | base.path /= snapshot.path -> do
          verifySnapshot base
          pure $ ResumeHead (sandbox, snapshot.path, base.path)
        _ -> pure $ Resume (sandbox, snapshot.path)
      ResumeResult copied profile <- rpc resume
      ready <- getMonotonicTimeNSec
      pure (profile, Just $ fromIntegral (ready - start) / 1000000, Just copied)
  UUIDId allocation <- rpc $ GetIdentity ()
  pure $ Verifier rpc (UUID.toText allocation) stages restoreMs restoreBytesCopied


checkedRoot :: RPC -> IO () -> NonEmpty Text -> IO Text
checkedRoot rpc failed argv = do
  result <- rpc @Execution $ Execute $ GuestCommand argv (Just "/") False
  unless (result.exitCode == 0) $ failed >> invalid
  pure result.stdout


checkoutVerifier :: Verifier -> Baseline -> Revision -> IO () -> IO ()
checkoutVerifier Verifier{rpc} target revision failed =
  checkoutGuest (checkedRoot rpc failed) (case target of Pristine -> False; PreparedCheckpoint{} -> True) (revisionText revision)


sealSource :: RPC -> IO () -> IO Fingerprint
sealSource rpc failed = do
  void $ checkedRoot rpc failed $ "/bin/sh" :| (["-ec", "exec \"$@\" > /run/monoscope-baseline-paths", "tracked"] <> toList (agentGit ["ls-files", "-z"]))
  guestFingerprint rpc "/run/monoscope-baseline-paths"


guestFingerprint :: RPC -> Text -> IO Fingerprint
guestFingerprint rpc paths = do
  result <- rpc @Execution $ Execute $ GuestCommand ("/usr/bin/python3" :| ["-IS", "-c", fingerprintScript, paths]) (Just "/workspace") False
  ensure $ result.exitCode == 0
  maybe invalid pure $ mkFingerprint $ T.strip result.stdout


data CheckGoal = Verify | TimeProof Workload
  deriving stock (Eq)


-- A patch must be frozen on base first. A timed run must not compete with setup on its other side.
independent :: Artifact -> Bool
independent artifact = isNothing artifact.testPatch && isNothing artifact.benchmark


verifyRegression :: RegressionOptions -> RegressionRequest ArtifactInput -> IO RegressionResult
verifyRegression = verifyPlanned noStandby Verify


verifyPlanned :: Standby -> CheckGoal -> RegressionOptions -> RegressionRequest ArtifactInput -> IO RegressionResult
verifyPlanned standby goal options request = do
  artifact <- case request.artifact of
    ExistingArtifact value -> pure value
    FileArtifact script files failure benchmark -> do
      let Revision base = request.base
      patch <- renderTestPatch options.checkout base files >>= either (throwIO . TestFilesRejected) pure
      pure $ Artifact script (Just patch) failure benchmark
  let check = case goal of
        Verify -> artifact
        TimeProof workload -> artifact{benchmark = Just workload} :: Artifact
  verifyArtifactRegression standby goal options request{artifact = check}


verifyArtifactRegression :: Standby -> CheckGoal -> RegressionOptions -> RegressionRequest Artifact -> IO RegressionResult
verifyArtifactRegression standby goal options request = do
  let artifact = request.artifact
      revisions = case request.revisions of BaseOnly baseline -> (Base, baseline) :| []; HeadOnly candidate -> (Head, candidate) :| []; Compare baseline candidate -> (Base, baseline) :| [(Head, candidate)]
      identifierText (Identifier value) = toString $ UUID.toText value
      privateWrite path bytes = writeFileBS path bytes >> Posix.setFileMode path 0o600
  ensure $ isAbsolute options.checkout && isAbsolute options.artifactDir
  checkout <- canonicalizePath options.checkout
  environment <- getEnvironment
  let hostGit args = readProcessStdout_ $ HostGit.command environment HostGit.Local checkout args
  headRevision <- T.strip . decodeUtf8 <$> hostGit ["rev-parse", "HEAD"]
  for_ revisions \(side, revision) -> ensure $ revisionText revision == (if side == Base then revisionText request.base else headRevision)
  root <- canonicalizePath options.artifactDir
  createDirectoryIfMissing True root
  canonical root
  Posix.setFileMode root 0o700
  -- Three verdicts per session for each phase, so probing on base cannot spend the re-verification a review revision
  -- needs; a comparison blocked by setup costs an attempt, not a verdict.
  let budget = takeDirectory root </> ".regression-" <> identifierText request.sessionId <> case request.revisions of BaseOnly _ -> "-base"; (HeadOnly _; Compare _ _) -> ""
      counter = budget <> ".count"
      attemptsFile = budget <> ".attempts"
      readCount path =
        tryIOError (readBounded path 16) >>= \case
          Left failure | isDoesNotExistError failure -> pure (0 :: Word8)
          Left failure -> throwIO failure
          Right bytes -> decode @Word8 bytes
  withFileLock (counter <> ".lock") Exclusive \_ -> do
    count <- readCount counter
    attempts <- readCount attemptsFile
    unless (count < 3 && attempts < 8) $ throwIO ComparisonBudgetExhausted
    publish attemptsFile $ attempts + 1
    checkId <- Identifier <$> UUID4.nextRandom
    created <- getCurrentTime
    let directory = root </> identifierText checkId
        baselineFor side = if side == Head then fromMaybe request.workspace request.headWorkspace else request.workspace
        hashOf = \case Pristine -> Nothing; PreparedCheckpoint snapshot -> Just snapshot.sha256
        workspaceHash = hashOf request.workspace
        template = RegressionReport checkId request.projectId request.runId request.attemptId request.imageBuildId workspaceHash created (sha $ encodeUtf8 artifact.script) (sha . encodeUtf8 <$> artifact.testPatch) (artifactHash artifact) artifact.failureMessage artifact.benchmark Running []
    createDirectory directory
    Posix.setFileMode directory 0o700
    sync root
    privateWrite (directory </> "script.sh") $ encodeUtf8 artifact.script
    for_ artifact.testPatch $ privateWrite (directory </> "test.patch") . encodeUtf8
    traverse_ sync $ [directory </> "script.sh"] <> [directory </> "test.patch" | isJust artifact.testPatch]
    executions <- newIORef []
    receipts <- newIORef []
    reporting <- newMVar ()
    let persist reportState = withMVar reporting \_ -> readIORef executions >>= \results -> publish (directory </> "report.json") template{status = reportState, results}
        currentKey = \case Pending key -> key; Measured key _ -> key
        update key measured = do
          atomicModifyIORef'_ executions $ map \execution -> if (currentKey execution).id == key.id then Measured key measured else execution
          persist Running
        -- Independent sides can share the last free slot in turn instead of waiting for two.
        eachSide prove = standby.claim options request $ \case
          Just guests -> forConcurrently_ revisions $ \pair -> prove (guests $ fst pair) pair
          Nothing
            | independent artifact
            , Compare{} <- request.revisions
            , options.shape == Standard ->
                withSlots VerifierPair \available ->
                  if available == 2 then forConcurrently_ revisions (prove $ Allocate Held) else for_ revisions (prove $ Allocate Held)
            | otherwise -> for_ revisions (prove $ Allocate $ VerifierPool options.shape)
    persist Running
    flip onException (persist Incomplete) do
      requested <- getMonotonicTimeNSec
      eachSide \admission (side, revision) -> do
        released <- all ((/= CleanupFailed) . (.status)) <$> readIORef receipts
        when released do
          key <- (\identifier -> ExecutionKey (Identifier identifier) side revision) <$> UUID4.nextRandom
          atomicModifyIORef'_ executions (<> [Pending key])
          persist Running
          started <- case admission of Allocate{} -> getMonotonicTimeNSec; Parked{} -> pure requested
          observation <- newIORef $ Measurement Blocked Nothing (shapeResources options.shape) Unpriced 0 0 (sha "") "" Nothing Nothing (Just "Check did not complete with usable execution evidence") Nothing Nothing Nothing Nothing Nothing Nothing Nothing
          let logPath = directory </> (if side == Base then "base.log" else "head.log")
              change f = modifyIORef' observation f >> readIORef observation >>= update key
              failed message = change $ \measured -> measured{reason = Just message}
              preparationFailed = failed "Verifier preparation failed"
              checked :: RPC -> NonEmpty Text -> IO Text
              checked rpc = checkedRoot rpc preparationFailed
              checkedWith :: Text -> RPC -> NonEmpty Text -> IO Text
              checkedWith message rpc = checkedRoot rpc $ failed message
              withVerifier run = case admission of
                Allocate pool -> withSandbox pool options.bridge \rpc -> do
                  verifier <- startVerifier options checkout request.imageBuildId request.workspace (baselineFor side) rpc
                  run verifier Nothing
                Parked use -> use $ \verifier loaded -> run verifier $ Just loaded
              copy :: RPC -> FilePath -> Text -> IO ()
              copy rpc path destination = rpc @() $ CopyFile $ Copy path destination
          privateWrite logPath ""
          -- A side's setup can build the head before it runs; a change to a widely imported Haskell module
          -- rebuilds much of the project even from a warm workspace.
          outcome <- tryAny $ Timeout.timeout (options.sideSeconds * 1000000) $ withVerifier \verifier@Verifier{rpc, vmId, stages, restoreMs, restoreBytesCopied} preloaded -> do
            change $ \measured -> measured{vmId = Just vmId, restoreMs, restoreBytesCopied}
            when (isNothing preloaded) $ checkoutVerifier verifier (baselineFor side) revision preparationFailed
            for_ artifact.testPatch \_ -> do
              copy rpc (directory </> "test.patch") "/run/monoscope-test.patch"
              void $ checked rpc $ "/bin/chmod" :| ["0444", "/run/monoscope-test.patch"]
              stats <- checkedWith "Could not inspect the retained Git diff. Supply a unified Git patch with diff --git, ---/+++ and @@ headers; apply_patch markers are unsupported. No repository assertion ran." rpc $ agentGit ["apply", "--recount", "--numstat", "-z", "/run/monoscope-test.patch"]
              paths <- traverse (\entry -> case T.splitOn "\t" entry of _ : _ : path | not (null path) -> pure $ T.intercalate "\t" path; _ -> invalid) $ filter (not . T.null) $ T.splitOn "\0" stats
              ensure $ not (null paths) && length paths <= 100
              privateWrite (directory </> "test-paths") $ encodeUtf8 $ T.intercalate "\0" paths <> "\0"
              copy rpc (directory </> "test-paths") "/run/monoscope-test-paths"
              applicable <- rpc @Execution $ Execute $ GuestCommand (agentGit ["apply", "--recount", "--index", "--check", "/run/monoscope-test.patch"]) (Just "/") False
              placement <-
                if applicable.exitCode == 0
                  then checked rpc (agentGit ["apply", "--recount", "--index", "/run/monoscope-test.patch"]) $> Injected
                  else do
                    retained <- rpc @Execution $ Execute $ GuestCommand (agentGit ["apply", "--recount", "--index", "--reverse", "--check", "/run/monoscope-test.patch"]) (Just "/") False
                    unless (retained.exitCode == 0) do
                      change $ \measured -> measured{reason = Just "Frozen test patch neither applies nor matches this revision"}
                      invalid
                    pure Retained
              change $ \measured -> measured{testPatchDisposition = Just placement}
            before <- maybe (sealSource rpc preparationFailed) (pure . (.digest)) preloaded
            copy rpc (directory </> "script.sh") "/run/monoscope-regression.sh"
            change $ \measured -> measured{sourceBefore = Just before}
            for_ artifact.testPatch \_ -> do
              frozen <- guestFingerprint rpc "/run/monoscope-test-paths"
              change $ \measured -> measured{testFilesSha256 = Just frozen}
              prior <- readIORef executions
              let firstFrozen = viaNonEmpty head prior >>= \case Measured _ measured -> measured.testFilesSha256; _ -> Nothing
              when (side == Head && firstFrozen /= Just frozen) do
                change $ \measured -> measured{reason = Just "Candidate changed the frozen regression files"}
                invalid
            prefix <- maybe (verifierPrefix rpc) (pure . (.prefix)) preloaded
            let check = verifierCommand . (prefix <>)
            preparedAt <- getMonotonicTimeNSec
            let timing = CheckRuntime stages ((preparedAt - started) `div` 1000000) ((.prebootMs) <$> preloaded) (preloaded >>= (.wakeMs)) Nothing Nothing Nothing Nothing
            change $ \measured -> measured{runtime = Just $ timing Nothing}
            result <- rpc @LogExit $ ExecuteLogged $ LoggedCommand (check ["/bin/bash", "--noprofile", "--norc", "/run/monoscope-regression.sh"]) logPath checkLogLimit CloseSandbox
            case result of
              LogLimit -> change $ \measured -> measured{status = OutputLimit, reason = Just "Check output limit"}
              Exited exit -> do
                change $ \measured -> measured{exitCode = Just exit}
                afterTest <- guestFingerprint rpc "/run/monoscope-baseline-paths"
                let benchmark = artifact.benchmark <* guard (goal == Verify || exit == 0)
                (after, trial) <- case benchmark of
                  Just workload | afterTest == before -> do
                    samples <- runWorkload (rpc . Execute . check) workload
                    (,samples) <$> guestFingerprint rpc "/run/monoscope-baseline-paths"
                  _ -> pure (afterTest, Nothing)
                let runtime = Just $ timing trial
                change $ \measured -> measured{runtime}
                baseline <- (viaNonEmpty head >=> (.runtime)) <$> readIORef receipts
                logBytes <- readBounded logPath (fromIntegral checkLogLimit)
                -- Build tools report a killed compiler in their own exit codes (cargo exits 101), so the guest kernel's count says whether memory ran out.
                outOfMemory <-
                  if exit == 0
                    then pure False
                    else (`notElem` ["", "0"]) . T.strip . (.stdout) <$> rpc @Execution (Execute $ GuestCommand ("/usr/bin/awk" :| ["$1 == \"oom_kill\" { print $2 }", "/proc/vmstat"]) (Just "/") False)
                let (status, reason)
                      | before /= after = (Invalidated, Just "Tracked source changed during the check")
                      | outOfMemory = (OutOfMemory, Just $ "The check VM ran out of memory at " <> show ((shapeResources options.shape).memoryMiB `div` 1024) <> " GiB")
                      | exit `elem` [126, 127] = (Blocked, Just "Check command or dependency unavailable")
                      | isJust benchmark && isNothing trial = (Blocked, Just "The benchmark must always exit successfully with the same nonempty output of at most 4 KiB")
                      | goal == Verify && exit == 0 && side == Head && isJust artifact.benchmark && isNothing (measuredSpeedup baseline runtime) = (Invalidated, Just "Benchmark outputs differ or the timing intervals overlap")
                      | exit == 0 = (Passed, Nothing)
                      | Just storeError <- localStoreError logBytes = (Blocked, Just storeError)
                      -- A compiler quotes the source line, so a test that never ran still "emits" its literal.
                      | compileFailed logBytes = (Blocked, Just "The check did not compile. Fix the build error in the log; a compile failure is not a reproduced bug.")
                      | encodeUtf8 artifact.failureMessage `BS.isInfixOf` logBytes = (Failed, Nothing)
                      | otherwise = (Blocked, Just $ "Failure did not emit the expected case-sensitive literal " <> decodeUtf8 (AE.encode artifact.failureMessage) <> ". Inspect the full log and correct the check or assertion text; setup/dependency errors are not reproduced bugs.")
                change $ \measured -> measured{status, reason, exitCode = Just exit, sourceAfter = Just after}
          case outcome of
            Right Nothing -> change $ \measured -> measured{status = TimedOut}
            Left failure | Just SandboxCleanupFailed <- fromException failure -> do
              publish counter (3 :: Word8)
              change $ \measured -> measured{status = CleanupFailed}
            _ -> pass
          log <- readBounded logPath (fromIntegral checkLogLimit)
          sync logPath
          ended <- getMonotonicTimeNSec
          change $ \measured -> measured{durationMs = fromIntegral (ended - started) / 1000000, logBytes = fromIntegral $ BS.length log, logSha256 = sha log, tail = decodeUtf8With lenientDecode $ BS.drop (max 0 $ BS.length log - 4096) log, logPath = Just $ "/run/monoscope-review-output/check-" <> toText (identifierText checkId) <> "-" <> (if side == Base then "base" else "head") <> ".log"}
          measured <- readIORef observation
          let kind = case artifact.testPatch of Nothing -> Just $ ScriptCheck template.regressionSha256; Just _ -> case measured.testPatchDisposition of Just Injected -> Just $ InjectedTest template.regressionSha256; Just Retained -> Just $ RetainedTest template.regressionSha256; Nothing -> Nothing
              -- Accept only bounded measurements from guest output, never arbitrary log fields.
              marker name = viaNonEmpty last $ mapMaybe (B8.stripPrefix name) $ filter ((<= 96) . B8.length) $ B8.lines log
              enrich timing =
                let setup = marker "monoscope-setup-ms: " >>= readMaybe @Word64 . B8.unpack
                    pg = marker "monoscope-pg: " >>= AE.decodeStrict @(Bool, Word64)
                 in timing{setupMs = setup, pgHit = fst <$> pg, pgReadyMs = snd <$> pg, listenerSha256 = marker "monoscope-listener: " >>= mkFingerprint . decodeUtf8}
              receipt = RegressionReceipt key.id request.attemptId checkId side revision request.imageBuildId (hashOf $ baselineFor side) template.scriptSha256 kind measured.status measured.exitCode (ceiling measured.durationMs) measured.configuredResources.cpus measured.configuredResources.memoryMiB measured.logBytes measured.logSha256 (ceiling <$> measured.restoreMs) measured.restoreBytesCopied (enrich <$> measured.runtime)
          publish (takeDirectory root </> identifierText receipt.id <> ".json") $ AE.object ["tag" AE..= ("Check" :: Text), "contents" AE..= receipt]
          atomicModifyIORef'_ receipts (<> [receipt])
      results <- sortOn (\execution -> (currentKey execution).side /= Base) <$> readIORef executions
      saved <- sortOn ((/= Base) . (.side)) <$> readIORef receipts
      let report = template{status = if length results == length revisions then Completed else Incomplete, results}
      publish (directory </> "report.json") report
      when (any (\receipt -> receipt.status `elem` [Passed, Failed]) saved) $ readCount counter >>= publish counter . max (count + 1)
      pure $ RegressionResult report saved $ any (\receipt -> receipt.status `notElem` [Passed, Failed]) saved


transfer :: FilePath -> Identity -> TransferDirection -> FilePath -> (Remote -> Text -> Minio.MinioConn -> IO Prepared) -> IO (Maybe Prepared)
transfer root identity direction remoteFile action = do
  remote <- readRemote remoteFile
  let records = root </> projectText identity.projectId </> "transfers"
  createDirectoryIfMissing True records
  canonical records
  Posix.setFileMode records 0o700
  identifier <- Identifier <$> UUID4.nextRandom
  now <- getCurrentTime
  started <- getMonotonicTimeNSec
  let record = TransferRecord identifier identity direction now TransferStarted Unpriced
      Identifier transferId = identifier
      save outcome = publish (records </> toString (UUID.toText transferId) <> ".json") (record :: TransferRecord){outcome}
      elapsed = (\ended -> fromIntegral (ended - started) / 1000000) <$> getMonotonicTimeNSec
      prefix = projectPrefix identity.projectId <> digestText (identityKey identity) <> "/"
  save TransferStarted
  connection' <- connectStorage remote
  value <- action remote prefix connection' `onException` (elapsed >>= save . TransferFailed)
  elapsed >>= save . TransferCompleted (FileFingerprint value.manifest.sha256 value.manifest.bytes)
  pure $ Just value


diskKey :: Text -> Manifest -> Text
diskKey prefix manifest = prefix <> (case manifest.sha256 of Fingerprint value -> value) <> ".qcow2"


manifestKey :: Text -> Maybe Fingerprint -> Text
manifestKey prefix = (prefix <>) . maybe "manifest.json" (\(Fingerprint digest) -> digest <> ".json")


uploadCheckpoint :: Remote -> Text -> Minio.MinioConn -> Prepared -> IO Prepared
uploadCheckpoint remote prefix connection prepared = do
  ensure $ prepared.manifest.bytes <= remote.maxBytes
  withFile prepared.path \handle bytes -> do
    ensure $ bytes == prepared.manifest.bytes
    void $ storage connection $ Minio.putObject remote.bucket (diskKey prefix prepared.manifest) (CC.sourceHandle handle) (Just $ fromIntegral bytes) Minio.defaultPutObjectOptions
  uploaded <- storage connection $ Minio.statObject remote.bucket (diskKey prefix prepared.manifest) Minio.defaultGetObjectOptions
  ensure $ uploaded.oiSize == fromIntegral prepared.manifest.bytes
  let manifestBytes = AE.encode prepared.manifest
  for_ [manifestKey prefix $ Just prepared.manifest.sha256, manifestKey prefix Nothing, lineagePointer prepared.manifest.identity] \object ->
    void $ storage connection $ Minio.putObject remote.bucket object (CC.sourceLazy manifestBytes) (Just $ LBS.length manifestBytes) Minio.defaultPutObjectOptions
  pure prepared


projectPrefix :: ProjectId -> Text
projectPrefix project = "agent-workspaces/v1/" <> toText (projectText project) <> "/"


-- | Builds with the same repository, image, script and dependencies can share output across revisions.
lineage :: Identity -> Text
lineage identity = digestText $ sha $ toStrict $ AE.encode (identity.repository, identity.imageBuildId, identity.preparationSha256, identity.dependency)


lineagePointer :: Identity -> Text
lineagePointer identity = projectPrefix identity.projectId <> "latest-" <> lineage identity <> ".json"


lookupWorkspace :: Maybe Text -> Options -> Operation -> Request -> IO (Maybe Prepared)
lookupWorkspace warmFailure options operation request = do
  begun <- getMonotonicTime
  scriptBytes <- readBounded options.script (4 * 65536)
  scriptText <- either (const invalid) pure $ decodeUtf8' scriptBytes
  ensure $ T.length scriptText <= 65536 && not (T.null $ T.strip scriptText)
  dependency <- traverse fingerprint options.dependencyArchive
  environment <- getEnvironment
  withSandbox NoVm options.bridge \rpc -> do
    image <- resolvePinned rpc options.image request.expectedImageBuildId
    for_ request.expectedImageBuildId $ ensure . (== image.buildId)
    assetDir <- canonicalizePath image.assetDir
    ensure $ assetDir == image.assetDir
    let Repository repoText = request.repository
        Revision baseText = request.base
        identity = Identity request.projectId request.repository request.base image.buildId (sha scriptBytes) dependency
        key = identityKey identity
        sticky = ("PROOF_CACHE_DRIVES", "1") `elem` environment
    root <- canonicalizePath options.cacheDir
    let parent = root </> projectText request.projectId </> "workspaces"
        directory = parent </> toString (case key of Fingerprint value -> value)
        load = loadWorkspace identity image directory (rpc . InspectCheckpoint)
        locked :: IO a -> IO a
        locked = withProjectLock root request.projectId
        -- Serialize a repository's builds before taking a host slot. A waiter rechecks the published base
        -- and different bases can reuse the same warm build without racing its partial checkpoint.
        preparing = withWorkspaceLock root request.projectId (takeFileName (cacheDisk root identity) <> ".prepare.lock")
        building shape act = do
          queued <- getMonotonicTimeNSec
          withSlot (PreparePool shape) $ getMonotonicTimeNSec >>= act queued
        -- Fork builds cannot overwrite an unfinished trusted build.
        scope = case operation of Prepare _ PrivateBuild _ _ | sticky -> "private-"; _ -> ""
        partial = parent </> ("partial-" <> scope <> toString (lineage identity))
        eligible :: Manifest -> Bool
        eligible m =
          m.identity.projectId == identity.projectId && lineage m.identity == lineage identity && case operation of
            Prepare _ DefaultBranch _ _ | sticky -> m.cacheAccess == Just DefaultBranch
            _ -> True
        -- The last build may already have been evicted while an older one was leased.
        ancestorSnapshot = do
          retained <- workspaceManifests parent
          -- A recipe change still runs the new recipe. Seed it only from a completed
          -- trusted build with the same repository, guest and dependency archive.
          let portable (m :: Manifest) = sticky && m.cacheAccess == Just DefaultBranch && m.identity{base = identity.base, preparationSha256 = identity.preparationSha256} == identity
              candidates =
                [ ((matching, m.createdAt), Snapshot (path </> "baseline.qcow2") m.sha256)
                | (path, m) <- retained
                , let matching = eligible m
                , matching || portable m
                , path == partial || takeFileName path == toString (digestText $ identityKey m.identity)
                ]
          pure $ snd <$> viaNonEmpty last (sortWith fst candidates)
        remoteFile = maybe (throwIO $ userError "No object storage is configured for workspace checkpoints") pure options.remote
        -- An archived checkpoint of @target@ (this request's, or an ancestor's), placed beside the local
        -- ones. Downloads unlocked, so the tenant's reviews keep leasing; only publication takes the lock.
        restoreFrom target expected remote' = transfer root target Download remote' \remote prefix connection -> withStage root (DownloadOperation target) \temporary -> do
          let destination = parent </> toString (digestText (identityKey target))
          encoded <- storage connection do
            response <- Minio.getObject remote.bucket (manifestKey prefix expected) Minio.defaultGetObjectOptions
            runConduit $ response.gorObjectStream .| CC.takeE 65537 .| CC.sinkLazy
          ensure $ LBS.length encoded <= 65536
          archived <- decode @Manifest $ toStrict encoded
          ensure $ archived.identity == target && archived.bytes <= remote.maxBytes
          for_ expected $ ensure . (== archived.sha256)
          let disk = temporary </> "baseline.qcow2"
          withBinaryFile disk WriteMode \handle -> storage connection do
            response <- Minio.getObject remote.bucket (diskKey prefix archived) Minio.defaultGetObjectOptions
            liftIO $ ensure $ response.gorObjectInfo.oiSize == fromIntegral archived.bytes
            runConduit $ response.gorObjectStream .| CC.takeE (fromIntegral archived.bytes + 1) .| CC.sinkHandle handle
          Posix.setFileMode disk 0o600
          writeFileLBS (temporary </> "manifest.json") $ AE.encode (archived :: Manifest){assetDir = image.assetDir}
          Posix.setFileMode (temporary </> "manifest.json") 0o600
          restored <- maybe (invalidBecause "the downloaded checkpoint does not load") pure =<< loadWorkspace target image temporary (rpc . InspectCheckpoint)
          traverse_ sync [disk, temporary </> "manifest.json", temporary]
          locked $ loadWorkspace target image destination (rpc . InspectCheckpoint) >>= \case
            Just published -> pure published
            Nothing -> do
              renameDirectory temporary destination
              sync parent
              pure $ Prepared restored.manifest (destination </> "baseline.qcow2") Restored Nothing
        -- With no local ancestor, the lineage's latest archived build, so a fresh node starts warm too.
        remoteAncestor =
          join <$> (`traverse` options.remote) \remote' ->
            rightToMaybe <$> tryAny do
              remote <- readRemote remote'
              connection <- connectStorage remote
              encoded <- storage connection do
                response <- Minio.getObject remote.bucket (lineagePointer identity) Minio.defaultGetObjectOptions
                runConduit $ response.gorObjectStream .| CC.takeE 65537 .| CC.sinkLazy
              ensure $ LBS.length encoded <= 65536
              latest <- decode @Manifest $ toStrict encoded
              ensure $ eligible latest
              ancestor <- maybe invalid pure =<< restoreFrom latest.identity (Just latest.sha256) remote'
              pure $ Snapshot ancestor.path ancestor.manifest.sha256
    case operation of
      Lookup -> load
      Archive ->
        remoteFile >>= \remote' -> locked $ transfer root identity Upload remote' \remote prefix connection -> do
          prepared <- maybe invalid pure =<< load
          uploadCheckpoint remote prefix connection prepared
      Restore -> locked load >>= maybe (restoreFrom identity request.expectedCheckpoint =<< remoteFile) (pure . Just)
      -- The build runs outside the project lock, so this tenant's other reviews keep looking up and
      -- leasing while it compiles; only publication is locked, and a build that lost the race is discarded.
      Prepare shape access checkout seconds -> preparing do
        ensure $ isAbsolute checkout
        cleanCheckout <- canonicalizePath checkout
        saved <- locked load
        case saved of
          Just _ -> pure saved
          Nothing -> do
            let coldStore = if sticky && isNothing request.expectedCheckpoint then Nothing else options.remote
            traverse (tryAny . restoreFrom identity request.expectedCheckpoint) coldStore >>= \case
              Just (Right (Just prepared)) -> pure $ Just prepared
              restored -> building shape $ \queued admitted -> withTempDirectory parent ".prepare-" \temporary -> withSystemTempDirectory "monoscope-native-baseline" \source -> do
                let clean = source </> "checkout"
                    git args = readProcessStdout_ $ HostGit.command environment HostGit.Local source args
                    execute :: HasCallStack => Maybe Text -> Bool -> NonEmpty Text -> IO Text
                    execute cwd quiet argv = do
                      result <- rpc @Execution $ Execute $ GuestCommand argv cwd quiet
                      unless (result.exitCode == 0) $ throwIO $ userError $ toString (unwords $ toList argv) <> " exited " <> show result.exitCode <> ": " <> toString (T.takeEnd 2000 result.stdout) <> "\n" <> prettyCallStack callStack
                      pure $ T.strip result.stdout
                    guestGit args = execute (Just "/workspace") False $ "/usr/bin/git" :| (["-c", "safe.directory=/workspace", "-c", "core.hooksPath=/dev/null", "-C", "/workspace"] <> args)
                    parseHash value = maybe invalid pure $ viaNonEmpty head (words value) >>= mkFingerprint
                    copy hostPath destination = rpc @() $ CopyFile $ Copy hostPath destination
                void $ git ["init", "--quiet", HostGit.objectFormat baseText, clean]
                void $ git ["-C", clean, "fetch", "--quiet", "--no-tags", "--", cleanCheckout, toString baseText]
                void $ git ["-C", clean, "checkout", "--quiet", "--detach", toString baseText]
                void $ git ["-C", clean, "remote", "add", "origin", toString repoText]
                started <- getMonotonicTimeNSec
                let Resources{cpus, memoryMiB} = shapeResources shape
                    sandbox = Sandbox image.assetDir cpus memoryMiB RegistryCow (one ("/baseline", clean))
                    disk = cacheDisk root identity
                createDirectoryIfMissing True (takeDirectory disk)
                canonical (takeDirectory disk)
                lockKey <- sha . toStrict <$> git ["-C", clean, "ls-files", "-s", "-z", "--", "*.lock", "*.lockb", "*-lock.json", "pnpm-lock.yaml", "go.sum", "requirements*.txt", "cabal.project.freeze", "mise.toml", ".tool-versions"]
                onDisk <- doesFileExist disk
                hydrated <- case options.remote of
                  Just config | sticky && not onDisk -> (== Just True) . join . rightToMaybe <$> tryAny (Timeout.timeout (25 * 1000000) $ hydrateCache config request.projectId disk lockKey)
                  _ -> pure False
                ancestor <- if isJust warmFailure then pure Nothing else ancestorSnapshot >>= maybe (if sticky then pure Nothing else remoteAncestor) (pure . Just)
                case ancestor of
                  Nothing -> do
                    rpc $ AttachCache (disk, Nothing)
                    rpc @() $ Create sandbox
                    for_ [("/bin/mkdir" :: Text) :| ["-p", "/workspace"], "/bin/cp" :| ["-R", "/baseline/.", "/workspace"], "/bin/chown" :| ["-hR", "1000:1000", "/workspace"]] $ void . execute Nothing False
                  -- Warm start: the repository's latest build moves to this base. Ignored build output
                  -- (target/, dist-newstyle/, node_modules/) survives, so the script rebuilds incrementally.
                  -- The ancestor's .git was writable by its build script, so it is replaced by the host's
                  -- checkout. Run as the owner so ignored build outputs need no recursive chown.
                  Just snapshot -> handleAny (throwIO . WarmStartFailed . toText . displayException) do
                    verifySnapshot snapshot
                    let pinned = temporary </> "ancestor.qcow2"
                    cache <- locked $ pinCheckpoint snapshot.path pinned
                    rpc $ AttachCache (disk, cache)
                    for_ cache Posix.removeLink
                    void $ rpc $ Resume (sandbox, pinned)
                    -- Refresh the copied index so reset preserves unchanged mtimes and compiler caches.
                    void $ execute (Just "/workspace") False $ "/bin/sh" :| ["-ec", "exec 2>&1; rm -rf .git; cp -R /baseline/.git .git; chown -hR 1000:1000 .git"]
                    void $ execute (Just "/workspace") False $ agentCommand ["/bin/bash", "--noprofile", "--norc", "-c", "exec 2>&1; set -e; g() { git -c safe.directory=/workspace -c core.hooksPath=/dev/null \"$@\"; }; g update-index -q --refresh; g reset --quiet --hard; g clean -fdq"]
                tracked <- git ["-C", clean, "ls-files", "-z"]
                writeFileLBS (source </> "tracked") tracked
                copy (source </> "tracked") "/run/monoscope-baseline-paths"
                let sourceHash = guestFingerprint rpc "/run/monoscope-baseline-paths"
                before <- sourceHash
                for_ dependency \expected -> do
                  archive <- maybe invalid pure options.dependencyArchive
                  copy archive "/run/monoscope-dependencies.tar"
                  measured <- execute (Just "/workspace") False $ "/usr/bin/sha256sum" :| ["/run/monoscope-dependencies.tar"]
                  actual <- parseHash measured
                  ensure $ actual == expected.sha256
                writeFileBS (source </> "prepare.sh") scriptBytes
                copy (source </> "prepare.sh") "/run/monoscope-prepare.sh"
                -- The script stops with a fifth of the budget left, enough to checkpoint and publish what it built.
                remaining <- (\now -> max 30 $ seconds - ceiling (now - begun) - seconds `div` 5) <$> getMonotonicTime
                -- Logged, not discarded: a failed setup's error carries the end of what the script printed.
                let output = source </> "prepare.log"
                    -- Concurrent rustc processes can exhaust the guest while building a library and its tests.
                    retryEnv = if any (\snapshot -> takeDirectory snapshot.path == partial) ancestor then ["/usr/bin/env", "CARGO_BUILD_JOBS=1"] else []
                writeFileBS output "" >> Posix.setFileMode output 0o600
                ready <- getMonotonicTimeNSec
                ran <- rpc @LogExit $ ExecuteLogged $ LoggedCommand (GuestCommand (agentCommand $ retryEnv <> ["/usr/bin/timeout", "-k", "30", show @Text remaining, "/bin/bash", "--noprofile", "--norc", "/run/monoscope-prepare.sh"]) (Just "/workspace") False) output (8 * 1048576) DiscardOutput
                builtAt <- getMonotonicTimeNSec
                let exitCode = case ran of Exited code -> code; LogLimit -> 1
                    unfinished = exitCode `elem` [124, 137]
                unless (exitCode == 0 || unfinished) $ readFileBS output >>= \printed -> throwIO $ userError $ "prepare.sh exited " <> show exitCode <> ": " <> toString (T.takeEnd 4000 $ decodeUtf8 printed)
                revision <- guestGit ["rev-parse", "HEAD"]
                after <- sourceHash
                ensure $ revision == baseText && before == after
                checkpoint <- rpc @CheckpointData $ Checkpoint $ temporary </> "baseline.qcow2"
                ensure $ checkpoint.guestAssetBuildId == image.buildId
                for_ ancestor $ const $ Posix.removeLink (temporary </> "ancestor.qcow2")
                measured <- sealSnapshot $ temporary </> "baseline.qcow2"
                ended <- getMonotonicTimeNSec
                let manifest = Manifest 1 (if sticky then Just access else Nothing) identity image.assetDir checkpoint.createdAt measured.sha256 (fromIntegral (ended - started) / 1000000) measured.bytes cpus memoryMiB Unpriced
                writeFileLBS (temporary </> "manifest.json") $ AE.encode manifest
                Posix.setFileMode (temporary </> "manifest.json") 0o600
                -- Interleaved revisions share build output but spend separate retry budgets.
                resumes <-
                  if unfinished
                    then do
                      prior <- fromRight [] <$> tryAny (decode @[Revision] =<< readBounded (partial </> "resumes") 65536)
                      let attempts = request.base : take 255 prior
                      writeFileLBS (temporary </> "resumes") $ AE.encode attempts
                      pure $ length $ filter (== request.base) attempts
                    else pure 0
                traverse_ sync [temporary </> "baseline.qcow2", temporary </> "manifest.json", temporary]
                result <- locked do
                  published <- load
                  case published of
                    Just _ -> pure published
                    Nothing
                      | unfinished -> do
                          removePathForcibly partial
                          renameDirectory temporary partial
                          sync parent
                          pure $ Just $ Prepared manifest (partial </> "baseline.qcow2") (Unfinished resumes) Nothing
                      | otherwise -> do
                          renameDirectory temporary directory
                          removePathForcibly partial
                          sync parent
                          let miss = restored >>= either (Just . toText . displayException) (const Nothing)
                              start = maybe (maybe Cold ColdAfterWarm warmFailure) (const Warm) ancestor
                          fmap (\built -> (built :: Prepared){outcome = Built start miss}) <$> load
                let cacheReport (prepared :: Prepared) bytes promotion = do
                      publishedAt <- getMonotonicTimeNSec
                      let ms x y = fromIntegral (y - x) / 1000000
                          hit
                            | hydrated = S3Cold
                            | checkpoint.cacheHit == Just True = LocalNvme
                            | otherwise = Miss
                      pure prepared{cache = Just $ CacheReport hit promotion bytes (ms queued admitted) (ms admitted started) (ms started ready) (ms ready builtAt) (ms builtAt publishedAt)}
                reported <- forM result \prepared -> case (prepared.outcome, checkpoint.cacheBytes) of
                  (Unfinished{}, Just bytes) -> cacheReport prepared bytes NotPromoted
                  (Built{}, Just bytes) -> do
                    promotion <- case access of
                      PrivateBuild -> pure SkippedFork
                      DefaultBranch -> do
                        committed <- withTryFileLock (disk <> ".lock") Exclusive \_ -> do
                          ok <- rpc @Bool (PublishCache ())
                          when (ok && isJust options.remote) $ void $ tryAny do
                            let archived = disk <> ".archived"
                            recent <-
                              rightToMaybe <$> tryAny do
                                previous <- decode @Fingerprint =<< readBounded archived 256
                                savedAt <- getModificationTime archived
                                now <- getCurrentTime
                                pure $ previous == lockKey && savedAt > addUTCTime (-nominalDay) now
                            if recent == Just True then removePathForcibly (disk <> ".pending") else publish (disk <> ".pending") lockKey
                          pure ok
                        pure $ maybe SkippedLock (\ok -> if ok then Promoted else NotPromoted) committed
                    cacheReport prepared bytes promotion
                  _ -> pure prepared
                -- A fresh build is archived where storage is configured, so another node restores it or starts warm from it.
                -- Best effort: the build is saved here either way, and maintenance archives it before evicting it.
                unless sticky $ for_ ((,) <$> options.remote <*> result) \(remote', prepared) -> case prepared.outcome of
                  Built{} -> void $ tryAny $ locked $ transfer root identity Upload remote' \remote prefix connection -> uploadCheckpoint remote prefix connection prepared
                  (Cached; Restored; Unfinished _) -> pass
                pure reported
  where
    loadWorkspace :: Identity -> Image -> FilePath -> (FilePath -> IO CheckpointData) -> IO (Maybe Prepared)
    loadWorkspace identity image directory inspect = do
      loaded <- tryIOError $ readBounded (directory </> "manifest.json") 65536
      case loaded of
        Left failure | isDoesNotExistError failure -> pure Nothing
        Left failure -> throwIO failure
        Right bytes -> do
          manifest <- decode @Manifest bytes
          for_ request.expectedCheckpoint $ ensure . (== manifest.sha256)
          ensure $ manifest.identity == identity && manifest.assetDir == image.assetDir
          let path = directory </> "baseline.qcow2"
          canonical directory
          verifySnapshot $ Snapshot path manifest.sha256
          ensure . (== manifest.bytes) . fromIntegral . Posix.fileSize =<< Posix.getFileStatus path
          checkpoint <- inspect path
          ensure $ checkpoint.guestAssetBuildId == identity.imageBuildId
          publish (directory </> "last-used.json") =<< getCurrentTime
          pure $ Just $ Prepared manifest path Cached Nothing


mkRequest :: UUIDId "project" -> Text -> Text -> Maybe (UUIDId "guest_image") -> Either Text Request
mkRequest project repository base image = first toText $ AET.parseEither AE.parseJSON $ AE.object ["projectId" AE..= project, "repository" AE..= repository, "base" AE..= base, "expectedImageBuildId" AE..= image]


leasedBaseline :: Maybe Leased -> Baseline
leasedBaseline = maybe Pristine $ \leased -> PreparedCheckpoint $ Snapshot leased.prepared.path leased.prepared.manifest.sha256


mkRegressionRequest :: UUIDId "project" -> UUIDId run -> UUIDId "agent_attempt" -> UUID -> Text -> ImageId -> Baseline -> Maybe Baseline -> AE.Value -> [(Text, Text)] -> Either Text (RegressionRequest ArtifactInput)
mkRegressionRequest project run attempt session base image baseline headBaseline artifact revisions = first toText $ AET.parseEither AE.parseJSON $ AE.object ["projectId" AE..= project, "runId" AE..= run, "attemptId" AE..= attempt, "sessionId" AE..= session, "base" AE..= base, "imageBuildId" AE..= image, "headWorkspace" AE..= headBaseline, "workspace" AE..= baseline, "artifact" AE..= artifact, "revisions" AE..= revisions]


-- Each drive is an ordered list of independent 64 MiB Zstandard frames.
-- A chunk is shared only within its project's repository. Publish the index last.
cacheFrameBytes, initialCacheBytes :: Word64
cacheFrameBytes = 64 * 1024 * 1024
initialCacheBytes = 256 * cacheFrameBytes


validCacheSize :: Word64 -> Bool
validCacheSize bytes = bytes == initialCacheBytes || bytes == 2 * initialCacheBytes


cacheScope :: ProjectId -> FilePath -> Text
cacheScope project disk = projectPrefix project <> "sticky/" <> toText (takeFileName disk) <> "/"


frameObject :: Text -> FileFingerprint -> Text
frameObject scope frame = scope <> "frames/" <> digestText frame.sha256 <> ".zst"


backupCache :: FilePath -> ProjectId -> FilePath -> IO (Word64, Word64)
backupCache config project disk = withTempDirectory (takeDirectory disk) ".pack-" \stage -> do
  let source = stage </> "cache.ext4"
      scope = cacheScope project disk
      blockSize = fromIntegral cacheFrameBytes
  key <- withFileLock (disk <> ".lock") Exclusive \_ -> do
    key <- decode @Fingerprint =<< readBounded (disk <> ".pending") 256
    Posix.createLink disk source
    pure key
  remote <- readRemote config
  connection <- connectStorage remote
  -- Sparse cache drives can be almost entirely holes. Encode their shared zero frame once.
  size <- withFile source \_ bytes -> ensure (validCacheSize bytes) $> bytes
  regions <- readProcessStdout_ $ proc "qemu-img" ["map", "-f", "raw", "--output=json", source]
  let hole = AE.withObject "Extent" \extent -> do
        guardM $ extent AE..: "zero"
        start <- extent AE..: "start"
        (start,) . (+ start) <$> extent AE..: "length"
      holes = mapMaybe (AET.parseMaybe hole) $ fromRight [] $ AE.eitherDecode @[AE.Value] regions
      emptyAt i = any (\(start, end) -> start <= i * blockSize && end >= (i + 1) * blockSize) holes
      blocks = [0 .. fromIntegral (size `div` cacheFrameBytes) - 1]
      indices = case find emptyAt blocks of
        Nothing -> blocks
        Just zero -> [if emptyAt i then zero else i | i <- blocks]
  packed <-
    IntMap.fromList <$> pooledForConcurrentlyN 2 (ordNub indices) \i -> do
      block <- withFile source \handle _ -> do
        hSeek handle AbsoluteSeek $ toInteger i * toInteger blockSize
        BS.hGet handle blockSize
      ensure $ BS.length block == blockSize
      let path = stage </> show i
      void $ readProcessStdout_ $ setStdin (byteStringInput $ fromStrict block) $ proc "zstd" ["-q", "-1", "-T1", "-o", path]
      (i,) . (,path) <$> fingerprint path
  frames <- traverse (\i -> maybe invalid pure $ IntMap.lookup i packed) indices
  let total = sum $ map ((.bytes) . fst) frames
  ensure $ total <= remote.maxBytes
  -- Refresh old chunks before the bucket's 30-day expiry can strand a new index.
  recent <- addUTCTime (negate $ 14 * nominalDay) <$> getCurrentTime
  uploaded <-
    sum <$> pooledForConcurrentlyN 4 (ordNubOn (digestText . (.sha256) . fst) frames) \(frame, path) -> do
      let object = frameObject scope frame
      present <- tryAny $ storage connection $ Minio.statObject remote.bucket object Minio.defaultGetObjectOptions
      case present of
        Right info | info.oiSize == fromIntegral frame.bytes && info.oiModTime > recent -> pure 0
        _ -> withFile path $ \handle bytes -> do
          void $ storage connection $ Minio.putObject remote.bucket object (CC.sourceHandle handle) (Just $ fromIntegral bytes) Minio.defaultPutObjectOptions
          pure bytes
  let encoded = AE.encode $ map fst frames
  void $ storage connection $ Minio.putObject remote.bucket (scope <> digestText key <> ".json") (CC.sourceLazy encoded) (Just $ LBS.length encoded) Minio.defaultPutObjectOptions
  withFileLock (disk <> ".lock") Exclusive \_ -> do
    publish (disk <> ".archived") key
    pending <- decode @Fingerprint =<< readBounded (disk <> ".pending") 256
    when (pending == key) $ Posix.removeLink (disk <> ".pending")
  pure (uploaded, total - uploaded)


hydrateCache :: FilePath -> ProjectId -> FilePath -> Fingerprint -> IO Bool
hydrateCache config project disk key = withTempDirectory (takeDirectory disk) ".hydrate-" \stage -> do
  remote <- readRemote config
  connection <- connectStorage remote
  let scope = cacheScope project disk
      prefix = scope <> digestText key
      path (frame :: FileFingerprint) = stage </> toString (digestText frame.sha256)
      raw = stage </> "cache.ext4"
  encoded <- storage connection do
    response <- Minio.getObject remote.bucket (prefix <> ".json") Minio.defaultGetObjectOptions
    liftIO $ ensure $ response.gorObjectInfo.oiSize <= 65536
    runConduit $ response.gorObjectStream .| CC.takeE 65537 .| CC.sinkLazy
  ensure $ LBS.length encoded <= 65536
  (objectFor, frames, size) <- case AE.eitherDecode @[FileFingerprint] encoded of
    Right frames -> do
      let bytes = fromIntegral (length frames) * cacheFrameBytes
      ensure $ validCacheSize bytes && all (\frame -> frame.bytes > 0 && frame.bytes <= 2 * cacheFrameBytes) frames
      pure (frameObject scope, frames, bytes)
    Left _ -> do
      legacy <- decode @FileFingerprint $ toStrict encoded
      pure (const $ prefix <> ".zst", [legacy], initialCacheBytes)
  ensure $ sum (map (.bytes) frames) <= remote.maxBytes
  void $ pooledForConcurrentlyN 4 (ordNubOn (digestText . (.sha256)) frames) \frame -> do
    withBinaryFile (path frame) WriteMode \handle -> storage connection do
      response <- Minio.getObject remote.bucket (objectFor frame) Minio.defaultGetObjectOptions
      liftIO $ ensure $ response.gorObjectInfo.oiSize == fromIntegral frame.bytes
      runConduit $ response.gorObjectStream .| CC.takeE (fromIntegral frame.bytes + 1) .| CC.sinkHandle handle
    fingerprint (path frame) >>= ensure . (== frame)
  -- Bash counts file size in KiB. Bound decompression even for a corrupt frame.
  void $ readProcessStdout_ $ proc "bash" $ ["-c", "ulimit -f " <> show (size `div` 1024) <> " && exec zstd -qdc --sparse -- \"$@\" >\"$0\"", raw] <> map path frames
  withFile raw \_ bytes -> ensure $ bytes == size
  Posix.setFileMode raw 0o400
  withFileLock (disk <> ".lock") Exclusive \_ -> do
    Posix.createLink raw disk
    publish (disk <> ".archived") key
    pure True


-- Pin both halves under the project lock. A newer repository generation may belong to a different revision.
pinCheckpoint :: FilePath -> FilePath -> IO (Maybe FilePath)
pinCheckpoint source target = do
  Posix.createLink source target
  let disk = takeDirectory target </> "cache.ext4"
  (Just disk <$ Posix.createLink (takeDirectory source </> "cache.ext4") disk)
    `catchIOError` \err -> if isDoesNotExistError err then pure Nothing else throwIO err


cacheDisk :: FilePath -> Identity -> FilePath
cacheDisk root identity = root </> projectText identity.projectId </> "sticky" </> toString (digestText $ sha $ toStrict $ AE.encode identity.repository) <> ".ext4"


leaseWorkspace :: Options -> Request -> (Maybe Leased -> IO a) -> IO a
leaseWorkspace options request action = do
  root <- canonicalizePath options.cacheDir
  bracket
    ( withProjectLock root request.projectId do
        prepared <- lookupWorkspace Nothing options Lookup request
        forM prepared \value -> do
          let parent = root </> projectText request.projectId </> "leases"
          createDirectoryIfMissing True parent
          canonical parent
          Posix.setFileMode parent 0o700
          bracketOnError (createTempDirectory parent ".lease-") removePathForcibly \directory -> bracketOnError (lockFile (directory </> "held.lock") Exclusive) unlockFile \held -> do
            let immutable = directory </> "baseline.qcow2"
            void $ pinCheckpoint value.path immutable
            rememberSnapshot (Snapshot immutable value.manifest.sha256)
            pure (Leased value{path = immutable} immutable, held)
    )
    (\prepared -> withProjectLock root request.projectId $ for_ prepared \(leased, held) -> removePathForcibly (takeDirectory leased.resumePath) >> unlockFile held)
    (action . fmap fst)


-- | A lease holds its lock while in use; one whose worker died (a deploy mid-review) would otherwise pin its
-- workspace against eviction forever, so maintenance evicts fresh builds while stale ones stay.
reclaimLeases :: FilePath -> ProjectId -> IO ()
reclaimLeases root pid = void $ withTryFileLock (root </> projectText pid </> "workspaces" </> ".native.lock") Exclusive \_ -> do
  let leases = root </> projectText pid </> "leases"
  present <- doesDirectoryExist leases
  when present $ listDirectory leases >>= traverse_ \name -> when (".lease-" `isPrefixOf` name) do
    free <- withTryFileLock (leases </> name </> "held.lock") Exclusive $ const pass
    when (isJust free) $ removePathForcibly $ leases </> name


projectText :: ProjectId -> FilePath
projectText (ProjectId identifier) = toString $ UUID.toText identifier


digestText :: Fingerprint -> Text
digestText (Fingerprint value) = value


identityKey :: Identity -> Fingerprint
identityKey = sha . toStrict . Encoding.encodingToLazyByteString . AE.genericToEncoding AE.defaultOptions{AE.omitNothingFields = True}


withProjectLock :: FilePath -> ProjectId -> IO a -> IO a
withProjectLock root projectId = withWorkspaceLock root projectId ".native.lock"


withWorkspaceLock :: FilePath -> ProjectId -> FilePath -> IO a -> IO a
withWorkspaceLock root projectId name action = do
  createDirectoryIfMissing True root
  canonical root
  let project = root </> projectText projectId
      workspaces = project </> "workspaces"
  for_ [project, workspaces] \path -> do
    createDirectoryIfMissing True path
    canonical path
    Posix.setFileMode path 0o700
    sync path
  withFileLock (workspaces </> name) Exclusive $ const action


readRemote :: FilePath -> IO Remote
readRemote path = do
  remote <- decode @Remote =<< readBounded path 65536
  case parseURI $ toString remote.endpoint of
    Just uri | uri.uriScheme `elem` ["http:", "https:"], Just authority <- uri.uriAuthority, null authority.uriUserInfo, not (null authority.uriRegName), uri.uriPath `elem` ["", "/"], null uri.uriQuery, null uri.uriFragment -> pass
    _ -> invalid
  ensure $ not (any (T.null . T.strip) [remote.bucket, remote.region, remote.accessKey, remote.secretKey]) && remote.maxBytes > 0 && remote.maxBytes < fromIntegral (maxBound :: Int64)
  pure remote


connectStorage :: Remote -> IO Minio.MinioConn
connectStorage remote = do
  let connection = Minio.setCreds (Minio.CredentialValue (fromString $ toString remote.accessKey) (fromString $ toString remote.secretKey) Nothing) $ Minio.setRegion remote.region $ fromString $ toString remote.endpoint
  Minio.mkMinioConn connection =<< TLS.getGlobalManager


storage :: Minio.MinioConn -> Minio.Minio a -> IO a
storage connection action = either (invalidBecause . ("object storage: " <>) . show) pure =<< Minio.runMinioWith connection action


-- Keep one clean head build per pinned base, separate from the trusted workspace and its archive.
-- Both disks are immutable. Replacing the pair never changes a running proof's links.
prepareHead :: RegressionOptions -> FilePath -> ImageId -> Leased -> Revision -> FilePath -> IO Baseline
prepareHead options script image leased revision cacheRoot
  | revision == source.base = pure $ leasedBaseline (Just leased)
  | otherwise = do
      root <- canonicalizePath cacheRoot
      enabled <- (== Just "1") <$> lookupEnv "PROOF_CACHE_DRIVES"
      scriptHash <- sha <$> readBounded script (4 * 65536)
      parent <- snapshotStamp $ Snapshot leased.resumePath manifest.sha256
      let entry = root </> projectText source.projectId </> "workspaces" </> toString (digestText $ identityKey source)
          note = entry </> "head.json"
          key = sha $ toStrict $ AE.encode (identityKey source, parent, revision, image, options.shape, scriptHash)
          locked :: IO a -> IO a
          locked = withProjectLock root source.projectId
          fresh = bracketOnError (createTempDirectory (takeDirectory leased.resumePath) ".head-") removePathForcibly
          pair path = [(path, entry </> "head.qcow2"), (takeDirectory path </> "cache.ext4", entry </> "head.ext4")]
          stamp (snapshot :: Snapshot) = (,,,) key snapshot.sha256 <$> fileStamp snapshot.path <*> fileStamp (takeDirectory snapshot.path </> "cache.ext4")
          restore = locked do
            canonical entry
            expected@(_, digest, _, _) <- decode =<< readBounded note 2048
            fresh \directory -> do
              let snapshot = Snapshot (directory </> "head.qcow2") digest
              for_ (pair snapshot.path) $ uncurry $ flip Posix.createLink
              ensure . (== expected) =<< stamp snapshot
              rememberSnapshot snapshot
              pure snapshot
          retain snapshot = do
            sealed <- stamp snapshot
            locked do
              canonical entry
              let files = pair snapshot.path
              for_ (note : map snd files) \path -> Posix.removeLink path `catchIOError` \err -> unless (isDoesNotExistError err) $ throwIO err
              traverse_ (uncurry Posix.createLink) files
              publish note sealed
      cached <- if enabled then rightToMaybe <$> tryIOError restore else pure Nothing
      PreparedCheckpoint <$> case cached of
        Just snapshot -> pure snapshot
        Nothing -> fresh \directory -> do
          (snapshot, clean) <- build directory
          when (enabled && clean) $ void $ tryIOError $ retain snapshot
          pure snapshot
  where
    manifest = leased.prepared.manifest
    source = manifest.identity
    build directory = withSandbox (VerifierPool options.shape) options.bridge \rpc -> do
      resolved <- resolvePinned rpc options.image $ Just image
      ensure $ resolved.buildId == image
      let headPath = directory </> "head.qcow2"
          run cwd argv = rpc @Execution $ Execute $ GuestCommand argv cwd True
          requireSuccess (result :: Execution) = unless (result.exitCode == 0) $ throwIO $ userError $ "Head build step failed: " <> toString (T.takeEnd 600 result.stdout)
      let Resources{cpus, memoryMiB} = shapeResources options.shape
      rpc @() $ BuildHead (Sandbox resolved.assetDir cpus memoryMiB RegistryCow $ one ("/checkout", options.checkout), leased.resumePath, headPath)
      checkoutGuest (run (Just "/") >=> requireSuccess) True $ revisionText revision
      before <- sealSource rpc invalid
      rpc @() $ CopyFile $ Copy script "/run/monoscope-prepare.sh"
      result <- run (Just "/workspace") $ agentCommand ["/bin/bash", "--noprofile", "--norc", "/run/monoscope-prepare.sh", "--head"]
      -- prepare.sh returns EX_TEMPFAIL for useful but incomplete builds.
      unless (result.exitCode == 75) $ requireSuccess result
      after <- sealSource rpc invalid
      actual <- checkedRoot rpc invalid $ agentGit ["rev-parse", "HEAD"]
      unless (before == after && T.strip actual == revisionText revision) $ throwIO $ userError "Head preparation changed tracked source"
      (,result.exitCode == 0) <$> captureSnapshot rpc image headPath


-- | Retained fixes can outlive both the configured guest and its previous build.
resolvePinned :: RPC -> Text -> Maybe ImageId -> IO Image
resolvePinned rpc path expected = do
  image <- rpc @Image $ Resolve path
  case expected of
    Just build@(ImageId pinned) | image.buildId /= build -> do
      let matching selector = mfilter ((== build) . (.buildId)) . rightToMaybe <$> tryAny (rpc @Image $ Resolve selector)
      matching (UUID.toText pinned) >>= maybe (fromMaybe image <$> matching (path <> ".prev")) pure
    (Nothing; Just _) -> pure image


captureSnapshot :: RPC -> ImageId -> FilePath -> IO Snapshot
captureSnapshot rpc image path = do
  checkpoint <- rpc $ Checkpoint path
  ensure $ checkpoint.guestAssetBuildId == image
  canonical path
  measured <- sealSnapshot path
  sync path
  sync $ takeDirectory path
  pure $ Snapshot path measured.sha256


sealSnapshot :: FilePath -> IO FileFingerprint
sealSnapshot path = do
  Posix.setFileMode path 0o444
  measured <- fingerprint path
  rememberSnapshot (Snapshot path measured.sha256)
  pure measured


fileStamp :: FilePath -> IO Text
fileStamp path = do
  status <- Posix.getSymbolicLinkStatus path
  ensure $ Posix.isRegularFile status
  pure $ show (Posix.deviceID status, Posix.fileID status, Posix.fileSize status, Posix.modificationTimeHiRes status)


snapshotStamp :: Snapshot -> IO Text
snapshotStamp snapshot = (<> (" " <> digestText snapshot.sha256)) <$> fileStamp snapshot.path


rememberSnapshot :: Snapshot -> IO ()
rememberSnapshot snapshot = publish (snapshot.path <> ".verified") =<< snapshotStamp snapshot


-- A lease hard-links a verified inode. Its parent directory and the note are host-only.
verifySnapshot :: Snapshot -> IO ()
verifySnapshot snapshot = do
  canonical snapshot.path
  before <- snapshotStamp snapshot
  known <- tryIOError $ readBounded (snapshot.path <> ".verified") 1024
  unless ((rightToMaybe known >>= AE.decodeStrict) == Just before) do
    measured <- fingerprint snapshot.path
    ensure $ measured.sha256 == snapshot.sha256
    ensure . (== before) =<< snapshotStamp snapshot
    Posix.setFileMode snapshot.path 0o444
    publish (snapshot.path <> ".verified") before


fingerprint :: FilePath -> IO FileFingerprint
fingerprint path = withFile path \handle size -> do
  ensure $ size > 0
  -- Let OpenSSL use hardware acceleration on large images. Hash the already
  -- validated descriptor so the fast path never reopens a path by name.
  openssl <- if size >= 16 * 1024 * 1024 then findExecutable "openssl" else pure Nothing
  digest <- case openssl of
    Just exe -> do
      raw <- readProcessStdout_ $ setStdin (useHandleOpen handle) $ proc exe ["dgst", "-sha256", "-binary"]
      maybe invalid pure $ digestFromByteString $ toStrict raw
    Nothing -> evaluate . hashlazy =<< LBS.hGetContents handle
  pure $ FileFingerprint (Fingerprint $ show (digest :: Digest SHA256)) size


readBounded :: FilePath -> Word64 -> IO ByteString
readBounded path limit = withFile path \handle size -> do
  ensure $ size <= limit
  bytes <- BS.hGet handle $ fromIntegral limit + 1
  ensure $ fromIntegral (BS.length bytes) == size
  pure bytes


withFile :: FilePath -> (Handle -> Word64 -> IO a) -> IO a
withFile path action =
  bracket
    ( bracketOnError (Posix.openFd path Posix.ReadOnly Posix.defaultFileFlags{Posix.nofollow = True, Posix.nonBlock = True, Posix.cloexec = True}) Posix.closeFd \fd -> do
        status <- Posix.getFdStatus fd
        ensure $ Posix.isRegularFile status && Posix.fileSize status >= 0
        (,fromIntegral $ Posix.fileSize status) <$> Posix.fdToHandle fd
    )
    (hClose . fst)
    (uncurry action)


canonical :: FilePath -> IO ()
canonical path = canonicalizePath path >>= ensure . (== path)


-- | The failing check's location travels with the error, so an operator can tell which one tripped.
ensure :: HasCallStack => Bool -> IO ()
ensure condition = unless condition $ throwIO $ userError $ "Invalid prepared workspace: " <> prettyCallStack callStack


invalid :: IO a
invalid = throwIO $ userError "Invalid prepared workspace"


-- | 'invalid' with its cause: a restore miss read "Invalid prepared workspace" whether the object was never
-- archived (NoSuchKey) or the download broke, so the 19 real failures among 816 misses were undiagnosable.
--
-- >>> import Control.Exception (try, SomeException, displayException)
-- >>> either (displayException @SomeException) show <$> try (decode @Int "\"x\"")
-- "user error (Invalid prepared workspace: Error in $: parsing Int failed, expected Number, but encountered String)"
invalidBecause :: Text -> IO a
invalidBecause cause = throwIO $ userError $ toString $ "Invalid prepared workspace: " <> cause


decode :: AE.FromJSON a => ByteString -> IO a
decode = either (invalidBecause . toText) pure . AE.eitherDecodeStrict


sync :: FilePath -> IO ()
sync path = bracket (Posix.openFd path Posix.ReadOnly Posix.defaultFileFlags{Posix.nofollow = True, Posix.cloexec = True}) Posix.closeFd fileSynchronise


sha :: ByteString -> Fingerprint
sha bytes = Fingerprint $ show (hash bytes :: Digest SHA256)


fingerprintScript :: Text
fingerprintScript =
  """
  import hashlib, os, stat, sys

  def tree(path):
      try:
          mode = os.lstat(path).st_mode
      except (FileNotFoundError, NotADirectoryError):
          mode = 0
      yield path, mode
      if stat.S_ISDIR(mode):
          with os.scandir(path) as entries:
              for entry in entries:
                  yield from tree(entry.path)

  files = open(sys.argv[1], 'rb').read().split(b'\\0')
  if files.pop() or b'' in files:
      raise ValueError('invalid paths')
  total = hashlib.sha256()
  for item in files:
      for path, mode in sorted(tree(b'./' + item)):
          total.update(path[2:] + b'\\0')
          if not mode:
              total.update(b'missing\\0')
              continue
          total.update(b'%x\\n' % mode)
          if stat.S_ISLNK(mode):
              total.update(os.readlink(path) + b'\\0')
          elif stat.S_ISDIR(mode):
              total.update(b'directory\\0')
          elif stat.S_ISREG(mode):
              with os.fdopen(os.open(path, os.O_RDONLY | os.O_NONBLOCK | os.O_NOFOLLOW), 'rb') as f:
                  if os.fstat(f.fileno()).st_mode != mode:
                      raise ValueError('file mode changed')
                  digest = hashlib.sha256()
                  for block in iter(lambda: f.read(131072), b''):
                      digest.update(block)
              # Preserve the GNU sha256sum format used by existing checkpoints.
              escaped = path.replace(b'\\\\', b'\\\\\\\\').replace(b'\\n', b'\\\\n').replace(b'\\r', b'\\\\r')
              total.update((b'\\\\' if path != escaped else b'') + digest.hexdigest().encode() + b'  ' + escaped + b'\\n')
          else:
              raise ValueError('unsupported file')
  print(total.hexdigest())
  """


type RPC = forall value. AE.FromJSON value => Command value -> IO value


withSandbox :: Pool -> FilePath -> (RPC -> IO a) -> IO a
withSandbox pool bridge = withSandboxRelease pool bridge (const pass)


-- | A failed warm start retries cold in a fresh VM within the original time budget.
newtype WarmStartFailed = WarmStartFailed Text
  deriving stock (Show)
  deriving anyclass (Exception)


-- | A workspace build's time budget, slot wait included: a cold build of a large repository.
buildSeconds :: Int
buildSeconds = 3600


-- | Which host-wide VM slots a sandbox draws from. Verifier and child-agent (admission, peer) VMs
-- start while their parent agent VM holds its slot, so they have their own pools and agents can
-- never starve them; long workspace builds have their own slots so they cannot starve proofs.
-- A 'Large' VM needs two slots. 'VerifierPair' runs two standard VMs on one or two slots.
data Pool = AgentPool Seat | VerifierPool VmShape | VerifierPair | SparePair | Held | PreparePool VmShape | NoVm
  deriving stock (Eq, Show)


data Seat = Parent | Child
  deriving stock (Eq, Show)


-- | This node's VM slots per pool. @IMPACT_REVIEW_VM_SLOTS=agents,verifiers,builds@ overrides the
-- default: a quarter of the cores for agents, two verifiers and one build. The agent count is also
-- the node's review admission capacity, so the queue never admits a review the node has no VM for.
-- | @prepares@: this node builds review workspaces (a preparation script is configured), so its
-- reviews wait for their base's build instead of proving on a bare checkout.
data Slots = Slots {node :: Text, agents :: Int, verifiers :: Int, builds :: Int, prepares :: Bool}


hostSlots :: IO Slots
hostSlots = do
  configured <- lookupEnv "IMPACT_REVIEW_VM_SLOTS"
  cores <- getNumProcessors
  node <- toText . nodeName <$> getSystemID
  prepares <- isJust <$> lookupEnv "IMPACT_REVIEW_PREPARE_SCRIPT"
  let (agents, verifiers, builds) = fromMaybe (max 1 (cores `div` 4), 2, 1) $ configured >>= \text -> case mapM (readMaybe . toString) (T.splitOn "," (toText text)) of Just [a, v, b] -> Just (a, v, b); _ -> Nothing
  pure Slots{..}


slotDirectory :: IO FilePath
slotDirectory = fromMaybe "/tmp/monoscope-vm-slots" <$> lookupEnv "IMPACT_REVIEW_VM_SLOT_DIR"


-- Foreground work shares this lock. Only the waiting pair probes it, never a pair already in use.
verifiersIdle :: IO Bool
verifiersIdle = do
  directory <- slotDirectory
  isJust <$> withTryFileLock (directory </> "verifier-active") Exclusive (const pass)


waitWhileIdle :: MVar () -> Int -> IO Bool
waitWhileIdle demand = await
  where
    await 0 = pure False
    await remaining =
      Timeout.timeout 1000000 (readMVar demand) >>= \case
        Just () -> pure True
        Nothing -> verifiersIdle >>= bool (pure False) (await $ remaining - 1)


-- | Holds one of this host's slots for the pool. Slots are lock files, so every process on the node
-- shares them and each node of a cluster counts its own. Admission happens earlier, in the review
-- queue, so a busy agent slot fails fast rather than spending a review's budget. A check waits up to
-- five minutes: the queue admits reviews by agent slot only, and a check that never ran still costs
-- its review one of three proof attempts (134 did in a week at 45 s). A build has its own job budget
-- and waits its turn.
withSlot :: Pool -> IO a -> IO a
withSlot pool action = withSlots pool $ const action


withSlots :: Pool -> (Int -> IO a) -> IO a
withSlots pool action = do
  slots <- hostSlots
  directory <- slotDirectory
  let paths name count = [directory </> name <> "-" <> show n | n <- [1 .. max 1 count :: Int]]
      -- Large VMs need the full reservation. A pair of standard VMs can run in turn.
      acquire weight patience candidates waited = do
        locks <- foldM (\taken path -> if length taken >= weight then pure taken else maybe taken (: taken) <$> tryLockFile path Exclusive) [] candidates
        if
          | length locks >= weight || pool == VerifierPair && not (null locks) -> pure locks
          | waited >= patience -> traverse_ unlockFile locks >> throwIO (userError "Every sandbox slot on this host is busy; retry later")
          | otherwise -> traverse_ unlockFile locks >> threadDelay 1000000 >> acquire weight patience candidates (waited + 1)
      weightOf = \case Standard -> 1; Large -> 2
      -- Only the last two slots on a host with at least four can run speculative work.
      candidatesFor name count = if pool == SparePair then take 2 $ reverse $ drop 2 $ paths name count else paths name count
      held name count patience weight = do
        createDirectoryIfMissing True directory
        let run = bracket (acquire (min (max 1 count) weight) patience (candidatesFor name count) (0 :: Int)) (traverse_ unlockFile) (action . length)
        case pool of
          (VerifierPool{}; VerifierPair) -> withFileLock (directory </> "verifier-active") Shared $ const run
          _ -> run
  case pool of
    (NoVm; Held) -> action 0
    AgentPool Parent -> held "agent" slots.agents 45 1
    AgentPool Child -> held "child" slots.agents 45 1
    VerifierPool shape -> held "verifier" slots.verifiers 300 $ weightOf shape
    VerifierPair -> held "verifier" slots.verifiers 300 2
    SparePair -> held "verifier" slots.verifiers 0 2
    PreparePool shape -> held "prepare" slots.builds buildSeconds $ weightOf shape


data BridgePhase = Ready | ReplyPending


-- | Cleanup is observed before restoring the action's exception, including cancellation.
-- The bridge and the VMs it starts run at the lowest CPU priority and low best-effort I/O priority
-- (idle I/O could starve a guest outright), so ingestion and web requests preempt a guest's compile.
withSandboxRelease :: Pool -> FilePath -> (AllocationOutcome -> IO ()) -> (RPC -> IO a) -> IO a
withSandboxRelease pool bridge released action = withSlot pool do
  environment <- filter (\(key, _) -> key `elem` ["PATH", "HOME", "XDG_CACHE_HOME", "PROOF_CACHE_DRIVES"] || "GONDOLIN_" `isPrefixOf` key) <$> getEnvironment
  ionice <- findExecutable "ionice"
  let lowest = ["-n", "19", bridge]
      (program, arguments) = maybe ("nice", lowest) (,["-c", "2", "-n", "7", "nice"] <> lowest) ionice
  bracket
    (bracketOnError (startProcess $ setCreateGroup True $ setEnv environment $ setStdin createPipe $ setStdout createPipe $ setStderr nullStream $ proc program arguments) stopProcess \process -> (process,) <$> (getPid process >>= maybe invalid pure))
    (\(process, owner) -> stopProcess process `Exception.finally` (Signal.signalProcessGroup Signal.sigKILL owner `catchIOError` \failure -> unless (isDoesNotExistError failure) $ throwIO failure))
    \(process, _) -> Exception.mask \restore -> do
      -- Taking the phase owns the command/reply exchange, including any abandoned reply.
      phase <- newMVar Ready
      let receive = B8.hGetLine $ getStdout process
          validate bytes = ensure $ BS.length bytes <= 1048576
          rpc :: forall value. AE.FromJSON value => Command value -> IO value
          rpc command = Exception.mask \restoreCall -> do
            previous <- takeMVar phase
            let ready = putMVar phase Ready
                pending = putMVar phase ReplyPending
            case previous of
              Ready -> pass
              ReplyPending -> do
                abandoned <- restoreCall receive `Exception.onException` pending
                validate abandoned `Exception.onException` ready
            bytes <-
              (LBS.hPut (getStdin process) (AE.encode command <> "\n") >> hFlush (getStdin process) >> restoreCall receive)
                `Exception.onException` pending
            (validate bytes >> either (invalidBecause . ("sandbox reply: " <>) . toText) (either (fail . toString) pure) (AE.eitherDecodeStrict @(Either Text value) bytes)) `Exception.finally` ready
      result <- Exception.try @SomeException $ restore $ action rpc
      closed <- Exception.try @SomeException $ restore $ Timeout.timeout (2 * 1000000) do
        rpc $ Close ()
        hClose $ getStdin process
        void $ waitExitCode process
      let release = case closed of Right (Just ()) -> Released; _ -> ReleaseFailed
      released release
      case result of
        Left failure -> Exception.throwIO failure
        Right value -> case closed of
          Right (Just ()) -> pure value
          Left failure | isJust (Exception.fromException failure :: Maybe Exception.SomeAsyncException) -> Exception.throwIO failure
          _ -> throwIO SandboxCleanupFailed


publish :: AE.ToJSON value => FilePath -> value -> IO ()
publish path value = withTempFile (takeDirectory path) ".native-" \temporary handle -> do
  LBS.hPut handle $ AE.encode value <> "\n"
  hFlush handle
  sync temporary
  renameFile temporary path
  sync $ takeDirectory path


withOwner :: Maybe Word32 -> IO a -> IO a
withOwner supplied action = do
  parent <- fromIntegral <$> getParentProcessID
  let owner = fromMaybe parent supplied
      present = getParentProcessID >>= \current -> unless (current == fromIntegral owner) $ throwIO SandboxOwnerLost
  present
  thread <- myThreadId
  withAsync (catchAny (forever $ threadDelay 250000 >> present) $ throwTo thread) $ const action


-- | Build and fixture diagnostics can quote the expected failure literal before a test runs.
--
-- >>> let connection = "S3 error: error sending request for url (http://" :: ByteString
-- >>> map (isJust . localStoreError . (connection <>)) ["127.0.0.1:9000/logs)", "localhost:4010/x)", "store.example:9000/x)", "elsewhere)\nhttp://localhost:9000/x"]
-- [True,True,False,False]
-- >>> localStoreError ("ld.lld: error: failed to write output: No space left on device\n" <> BS.replicate 6000 32)
-- Just "The build disk ran out of space. Reuse prepared dependencies and build only the affected test target before retrying."
-- >>> map (isJust . localStoreError) ["retry token was lost: No space left on device", "ld.lld: error: x\nNo space left on device"]
-- [False,False]
localStoreError :: ByteString -> Maybe Text
localStoreError output
  | reported "No space left on device" compiler =
      Just "The build disk ran out of space. Reuse prepared dependencies and build only the affected test target before retrying."
  | reported "S3 error" loopback =
      Just "Local object storage was unreachable. Start MinIO with proof-service and point the test client at its URL before retrying."
  | otherwise = Nothing
  where
    reported message matches = any (\line -> message `BS.isInfixOf` line && matches line) (B8.lines output)
    compiler line = any (`BS.isInfixOf` line) ["rustc-LLVM ERROR:", "error: failed to write", "final link failed:", "ld.lld: error:"]
    loopback line = "error sending request" `BS.isInfixOf` line && any (`BS.isInfixOf` line) ["http://127.0.0.1:", "http://localhost:", "http://[::1]:"]


-- | Whether a check's log shows its build failing, for each stack the guest builds: a failure
-- there never ran the test, whatever text the diagnostics quote.
--
-- >>> map compileFailed ["test/Spec.hs:173:14: error: [GHC-39999]\n  expectationFailure \"boom\"", "error[E0308]: mismatched types", "src/a.ts(3,1): error TS2322: x", "FAIL\tpkg [build failed]", "[ERROR] COMPILATION ERROR :", "expected: 5\n but got: 6\nboom"]
-- [True,True,True,True,True,False]
compileFailed :: ByteString -> Bool
compileFailed logBytes = any (`BS.isInfixOf` logBytes) ["error: [GHC-", "error[E", "): error TS", "[build failed]", "COMPILATION ERROR"]
