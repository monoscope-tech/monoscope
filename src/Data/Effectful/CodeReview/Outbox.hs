{-# LANGUAGE OrPatterns #-}

module Data.Effectful.CodeReview.Outbox (Scope (..), Receipt (..), ProofDecision (..), reviewDecision, Outbox, outboxPath, checksPath, privateDirectory, withOutbox, replay, acknowledge, retain, deliver, deliverPhase) where

import Control.Monad (foldM)
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types qualified as AET
import Data.Effectful.CodeReview.Artifacts (ArtifactStore (..), readPrivateArtifact, writePrivateArtifact)
import Data.Effectful.CodeReview.Artifacts qualified as Native
import Data.Effectful.CodeReview.Types
import Data.UUID.V4 qualified as UUID4
import Effectful (Eff, IOE, (:>))
import Pkg.DeriveUtils (UUIDId (..))
import Relude
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, listDirectory, removeFile)
import System.FileLock (SharedExclusive (..), withFileLock)
import System.FilePath (takeExtension, (</>))
import System.IO.Error (isDoesNotExistError, tryIOError, userError)
import System.Posix.Files qualified as Posix
import System.Posix.IO qualified as Posix
import System.Posix.Unistd (fileSynchronise)
import UnliftIO.Exception (bracket, throwIO)


data Scope = Advisory (UUIDId "pr_review") | IssueFix (UUIDId "issue_fix") | Admission (UUIDId "issue_fix") | PeerReview (UUIDId "issue_fix")


data Receipt = Call ModelCall | Usage ModelUsage | Allocation AllocationReceipt | Check CheckReceipt | Phase PhaseReceipt
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Outbox = Outbox {path :: FilePath, scope :: Scope}


outboxPath :: Outbox -> FilePath
outboxPath = (.path)


checksPath :: Outbox -> FilePath
checksPath outbox = outbox.path </> "checks"


withOutbox :: ArtifactStore -> Scope -> (Outbox -> IO a) -> IO a
withOutbox store scope action = do
  root <- canonicalizePath store.usageDir
  let parts = case scope of
        Advisory run -> [toString run.toText]
        IssueFix run -> ["fixes", toString run.toText]
        Admission run -> ["admissions", toString run.toText]
        PeerReview run -> ["fix-reviews", toString run.toText]
  directory <- privateDirectory root parts
  let outbox = Outbox directory scope
      checks = checksPath outbox
  createDirectoryIfMissing False checks
  canonicalizePath checks >>= ensure . (== checks)
  Posix.setFileMode checks 0o700
  sync directory
  withFileLock (directory </> ".native.lock") Exclusive $ const $ action outbox


privateDirectory :: FilePath -> [FilePath] -> IO FilePath
privateDirectory = foldM \parent part -> do
  let child = parent </> part
  createDirectoryIfMissing False child
  canonicalizePath child >>= ensure . (== child)
  Posix.setFileMode child 0o700
  sync parent
  pure child


-- Only the digest and the decision survive the request. The session directory is private
-- to the host and survives Pi checkpoints, unlike the guest filesystem.
data ProofDecision = ProofDecision
  { model :: Text
  , phase :: Text
  , digest :: Text
  , scores :: Map Text Double
  , elapsedMs :: Int
  , tokens :: Maybe (Double, Double)
  , outcome :: Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


reviewDecision :: (AE.ToJSON key, IOE :> es) => FilePath -> UUIDId "pr_review" -> UUIDId "ai_routine_run" -> key -> (Text -> Eff es ProofDecision) -> Eff es (Bool, ProofDecision)
reviewDecision usageDir review root fingerprint decide = do
  let digest = Native.sha256 $ toStrict $ AE.encode fingerprint
      filename = toString digest <> ".json"
  directory <- liftIO $ canonicalizePath usageDir >>= \dir -> privateDirectory dir [toString review.toText, "sessions", toString root.toText, "decisions"]
  exists <- liftIO $ doesFileExist (directory </> filename)
  if exists
    then liftIO do
      receipt <- readPrivateArtifact directory filename 65536 >>= either fail pure . AE.eitherDecodeStrict
      unless (receipt.digest == digest) $ fail "Mismatched proof decision"
      pure (True, receipt)
    else do
      receipt <- decide digest
      (False, receipt) <$ liftIO (writePrivateArtifact directory filename $ AE.encode receipt)


-- Decode the whole run before any callback; malformed entries stay available for repair.
replay :: Outbox -> (Receipt -> IO (Either Text ())) -> IO (Either Text ())
replay outbox record = do
  files <- filter ((== ".json") . takeExtension) <$> listDirectory outbox.path
  receipts <- traverse (readReceipt outbox) files
  runExceptT $ traverse_ (\receipt -> ExceptT $ acknowledge outbox receipt record) $ sortOn (\receipt -> (rank receipt, receiptId receipt)) receipts
  where
    rank = \case Call _ -> 0 :: Int; Phase _ -> 2; (Usage{}; Allocation{}; Check{}) -> 1


-- Every producer journals before delivery; the database must accept before unlink/ACK.
acknowledge :: Outbox -> Receipt -> (Receipt -> IO (Either Text ())) -> IO (Either Text ())
acknowledge outbox receipt record = do
  let filename = toString (receiptId receipt) <> ".json"
  stored <- readReceipt outbox filename
  ensure $ AE.toJSON stored == AE.toJSON receipt
  result <- record receipt
  for_ result $ \() -> removeFile (outbox.path </> filename) >> sync outbox.path
  pure result


deliverPhase :: Outbox -> UUIDId "agent_attempt" -> Step -> (Receipt -> IO (Either Text ())) -> IO (Either Text ())
deliverPhase outbox attempt step record = do
  identifier <- UUIDId <$> UUID4.nextRandom
  deliver outbox (Phase $ PhaseReceipt identifier attempt step) record


deliver :: Outbox -> Receipt -> (Receipt -> IO (Either Text ())) -> IO (Either Text ())
deliver outbox receipt record = retain outbox receipt >> acknowledge outbox receipt record


retain :: Outbox -> Receipt -> IO ()
retain outbox receipt = do
  ensure $ permitted outbox.scope receipt
  let filename = toString (receiptId receipt) <> ".json"
  existing <- tryIOError $ Posix.getSymbolicLinkStatus $ outbox.path </> filename
  case existing of
    Right _ -> pass
    Left failure
      | isDoesNotExistError failure -> writePrivateArtifact outbox.path filename $ AE.encode receipt <> "\n"
      | otherwise -> throwIO failure


readReceipt :: Outbox -> FilePath -> IO Receipt
readReceipt outbox filename = do
  receipt <- either (const invalid) pure . (AE.eitherDecodeStrict >=> AET.parseEither storedReceipt) =<< readPrivateArtifact outbox.path filename (2 * 1048576)
  ensure $ filename == toString (receiptId receipt) <> ".json"
  ensure $ permitted outbox.scope receipt
  pure receipt
  where
    -- Only files accept legacy untagged usage; the live wire remains a tagged sum.
    storedReceipt value = AE.withObject "Stored receipt" (\fields -> if KM.member "tag" fields then AE.parseJSON value else Usage <$> AE.parseJSON value) value


permitted :: Scope -> Receipt -> Bool
permitted scope receipt = case scope of
  IssueFix{} -> True
  Advisory{} -> case receipt of
    Phase{} -> False
    (Call{}; Usage{}; Allocation{}; Check{}) -> True
  (Admission{}; PeerReview{}) -> case receipt of
    (Phase{}; Check{}) -> False
    (Call{}; Usage{}; Allocation{}) -> True


receiptId :: Receipt -> Text
receiptId = \case
  Call receipt -> receipt.id.toText
  Usage receipt -> receipt.id.toText
  Allocation receipt -> (allocationId receipt).toText
  Check receipt -> receipt.id.toText
  Phase receipt -> receipt.id.toText


sync :: FilePath -> IO ()
sync path = bracket (Posix.openFd path Posix.ReadOnly Posix.defaultFileFlags{Posix.nofollow = True, Posix.cloexec = True}) Posix.closeFd fileSynchronise


ensure :: Bool -> IO ()
ensure condition = unless condition invalid


invalid :: IO a
invalid = throwIO $ userError "Invalid durable agent receipt"
