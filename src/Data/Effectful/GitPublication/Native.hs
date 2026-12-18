{-# LANGUAGE OrPatterns #-}

module Data.Effectful.GitPublication.Native (publish, validToken) where

import Conduit (runConduit, (.|))
import Control.Monad (foldM)
import Control.Monad.Trans.Except (throwE)
import Data.Aeson qualified as AE
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum, isAscii, isHexDigit)
import Data.Conduit.Combinators qualified as CC
import Data.Effectful.AgentArtifacts (appendedBody, fixBranchPrefix, fixMarker, ownsBody)
import Data.Effectful.CodeReview.Artifacts (ArtifactStore (..), artifactCheckout, readPrivateArtifact, withVerifiedArtifacts)
import Data.Effectful.CodeReview.Types (ArtifactRequest (..), Explanation (..), FixResult (..), revisionText, validExplanation)
import Data.Effectful.GitPublication.Types
import Data.Text qualified as T
import Network.HTTP.Types.URI (urlEncode)
import Pkg.Git qualified as Git
import Pkg.GitCommand qualified as HostGit
import Relude
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesPathExist, renameFile)
import System.Environment (getEnvironment)
import System.FileLock (SharedExclusive (..), withFileLock)
import System.FilePath (isAbsolute, (</>))
import System.IO.Temp (withSystemTempDirectory, withTempFile)
import System.Posix.Files qualified as Posix
import System.Posix.IO qualified as Posix
import System.Posix.Unistd (fileSynchronise)
import System.Process.Typed (ExitCode (..), ProcessConfig, createPipe, getStderr, getStdout, nullStream, proc, setEnv, setStderr, setStdin, setStdout, setWorkingDir, waitExitCode, withProcessTerm)
import UnliftIO.Async (concurrently)
import UnliftIO.Exception (bracket, tryAny)
import UnliftIO.Timeout qualified as Timeout


data PublicationState = Prepared | Draft Word64 | Finished Word64
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Journal = Journal {identity :: Authorization, state :: PublicationState}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- Backend returns a receipt, never the application's PublishedFix capability.
publish :: ArtifactStore -> FilePath -> Credential -> ArtifactRequest -> Explanation -> Authorization -> (Stage -> IO (Either Failure ())) -> IO (Either Failure Receipt)
publish store executable credential artifacts explanation context authorize = do
  outcome <- tryAny $ Timeout.timeout (480 * 1000000) $ runExceptT $ do
    ensure NativeUnavailable $ isAbsolute executable && validToken token
    permit Prepare
    ensure IdentityChanged $ validExplanation result explanation && context.projectId == result.projectId && context.runId == result.runId && context.head == result.head && context.source == explanation.source && artifacts.repository == "https://github.com/" <> context.repo <> ".git" && context.stage == Prepare
    root <- liftIO $ canonicalizePath store.usageDir
    let run = root </> "fixes" </> toString result.runId.toText
    liftIO (canonicalizePath run) >>= ensure PathChanged . (== run)
    directory <-
      foldM
        ( \parent part -> do
            let child = parent </> part
            liftIO $ createDirectoryIfMissing False child
            liftIO (canonicalizePath child) >>= ensure PathChanged . (== child)
            liftIO $ Posix.setFileMode child 0o700 >> sync parent
            pure child
        )
        run
        ["publications-native", toString result.candidateId.toText, toString explanation.source]
    ExceptT $ withFileLock (directory </> ".lock") Exclusive $ const $ runExceptT $ do
      let statePath = directory </> "state.json"
          save :: PublicationState -> ExceptT Failure IO ()
          save progress = liftIO $ do
            withTempFile directory ".state" \path handle -> do
              LBS.hPut handle $ AE.encode $ Journal context progress
              hFlush handle
              Posix.setFileMode path 0o600
              sync path
              renameFile path statePath
              sync directory
      exists <- liftIO $ doesPathExist statePath
      journal <- if exists then decode StateChanged =<< liftIO (readPrivateArtifact directory "state.json" 65536) else pure $ Journal context Prepared
      ensure IdentityChanged $ journal.identity == context
      save journal.state
      ExceptT $ withSystemTempDirectory "monoscope-native-publication" \temporary -> runExceptT do
        environment <- liftIO $ filter ((== "PATH") . fst) <$> getEnvironment
        let command :: Failure -> ProcessConfig () () () -> ExceptT Failure IO ByteString
            command failure config = do
              answer <- liftIO $ Timeout.timeout (90 * 1000000) $ withProcessTerm (setStdin nullStream $ setStdout createPipe $ setStderr createPipe config) \process -> do
                let capture handle = toStrict <$> runConduit (CC.sourceHandle handle .| CC.takeE (1048577 :: Int) .| CC.sinkLazy)
                (out, err) <- concurrently (capture $ getStdout process) (capture $ getStderr process)
                status <- waitExitCode process
                pure (status, out, err)
              case answer of
                Just (ExitSuccess, out, err) | BS.length out <= 1048576 && BS.length err <= 1048576 -> pure out
                _ -> throwE failure
            ghEnv = environment <> [("GH_CONFIG_DIR", temporary </> "gh"), ("GH_TOKEN", toString token), ("GH_HOST", "github.com"), ("GH_PROMPT_DISABLED", "1"), ("GH_NO_UPDATE_NOTIFIER", "1")]
            gh args = command GitHubFailure $ setWorkingDir temporary $ setEnv ghEnv $ proc executable args
            git failure cwd transport args = command failure $ HostGit.command environment transport cwd args
            encoded :: Text -> String
            encoded = toString . decodeUtf8 @Text . urlEncode True . encodeUtf8
            endpoint = "/repos/" <> toString context.repo
            api :: AE.FromJSON a => Text -> String -> Maybe AE.Value -> ExceptT Failure IO a
            api method path payload = do
              for_ payload $ liftIO . writeFileLBS (temporary </> "request.json") . AE.encode
              decode GitHubFailure =<< gh (["api", "--hostname", "github.com", "--method", toString method, path] <> [arg | isJust payload, arg <- ["--input", temporary </> "request.json"]])
            -- Pagination flags belong to gh, not the endpoint's query string.
            pages :: AE.FromJSON a => String -> ExceptT Failure IO a
            pages path = decode GitHubFailure =<< gh ["api", "--hostname", "github.com", "--method", "GET", path, "--paginate", "--slurp"]
            refs name = do
              matches <- concat <$> (pages (endpoint <> "/git/matching-refs/heads/" <> encoded name) :: ExceptT Failure IO [[Ref]])
              pure $ (.object.sha) <$> find ((== "refs/heads/" <> name) . (.ref)) matches
            access = do
              metadata <- api "GET" endpoint Nothing
              ensure VisibilityChanged $ (metadata :: Git.RepositoryAccess).visibility == context.visibility
              -- GitHub reports no repository role to an App installation token (every permission false); its
              -- write access is the installation's grant, which the push and pull request enforce themselves.
              ensure AccessRevoked $ metadata.permissions.push || case credential of Installation _ -> True; Personal _ -> False
              ensure IdentityChanged $ T.toCaseFold metadata.fullName == T.toCaseFold context.repo
            guardRemote stage = do
              permit stage
              access
              -- The target may have advanced past the verified base, but not been rewritten under it.
              compared <- decode GitHubFailure =<< gh ["api", "--hostname", "github.com", "--method", "GET", endpoint <> "/compare/" <> toString (revisionText result.base) <> "..." <> encoded context.targetBranch <> "?per_page=1", "--jq", "{status}"]
              ensure SourceChanged $ Git.advanced compared
              when (stage /= Branch) $ refs context.branch >>= ensure SourceChanged . (== Just (revisionText result.head))
            checked :: Git.PublicationPullRequest -> ExceptT Failure IO Git.PublicationPullRequest
            checked pr = do
              ensure PullRequestChanged $ pr.number > 0 && pr.head.sha == revisionText result.head && pr.head.ref == context.branch && pr.base.ref == context.targetBranch && all ((== T.toCaseFold context.repo) . T.toCaseFold) [pr.head.repo.fullName, pr.base.repo.fullName] && T.toCaseFold pr.htmlUrl == T.toCaseFold ("https://github.com/" <> context.repo <> "/pull/" <> show pr.number) && fixMarker result explanation `elem` lines (normalized $ fromMaybe "" pr.body)
              pure pr
            fetch number = api "GET" (endpoint <> "/pulls/" <> show number) Nothing >>= checked
        void $ git InvalidRequest temporary HostGit.Local ["check-ref-format", "refs/heads/" <> toString context.targetBranch]
        -- The verifier owns and cleans up the exact bundle-derived checkout.
        verified <- liftIO $ withVerifiedArtifacts store artifacts \verifiedArtifacts -> runExceptT do
          let checkout = artifactCheckout verifiedArtifacts
          permit Discover
          access
          matches <- concat <$> (pages (endpoint <> "/pulls?state=all&head=" <> encoded (T.takeWhile (/= '/') context.repo <> ":" <> context.branch) <> "&per_page=100") :: ExceptT Failure IO [[Git.PullNumber]])
          existing <- case (context.revisionOf, matches) of
            (Nothing, []) -> pure Nothing
            (Nothing, [pr]) -> Just <$> fetch pr.number
            (Just (number, oldHead, marker), [listed]) -> do
              ensure PullRequestChanged $ listed.number == number && fixBranchPrefix `T.isPrefixOf` context.branch
              current <- api @Git.PublicationPullRequest "GET" (endpoint <> "/pulls/" <> show number) Nothing
              let body = normalized $ fromMaybe "" current.body
                  newHead = revisionText result.head
              if current.head.sha == newHead && ownsBody context.description body
                then Just <$> checked current
                else do
                  ensure PullRequestChanged $ current.number == number && current.state == Open && current.head.ref == context.branch && current.base.ref == context.targetBranch && marker `elem` lines body
                  ensure IdentityChanged $ all @[] ((== T.toCaseFold context.repo) . T.toCaseFold) [current.head.repo.fullName, current.base.repo.fullName]
                  -- Only replace the exact verified bot candidate. A retry after the push only refreshes the description.
                  unless (current.head.sha == newHead) do
                    ensure SourceChanged $ current.head.sha == revisionText oldHead
                    guardRemote Branch
                    let ref = "refs/heads/" <> toString context.branch
                    void $ git PushFailed checkout (HostGit.GitHub $ Just token) ["push", "--porcelain", "--force-with-lease=" <> ref <> ":" <> toString (revisionText oldHead), toString artifacts.repository, toString newHead <> ":" <> ref]
                  guardRemote Create
                  let updated = T.intercalate "\n\n" $ filter (not . T.null) [context.description, appendedBody body]
                  Just <$> (api "PATCH" (endpoint <> "/pulls/" <> show number) (Just $ AE.object ["body" AE..= updated]) >>= checked)
            _ -> throwE PullRequestChanged
          ensure StateChanged $ case journal.state of Prepared -> True; Draft n -> fmap (.number) existing == Just n; Finished n -> fmap (.number) existing == Just n
          pr <- case existing of
            Just found -> pure found
            Nothing -> do
              guardRemote Branch
              previous <- refs context.branch
              ensure SourceChanged $ isNothing previous || previous == Just (revisionText result.head)
              when (isNothing previous) $ void (git PushFailed checkout (HostGit.GitHub $ Just token) ["push", "--porcelain", "--force-with-lease=refs/heads/" <> toString context.branch <> ":", toString artifacts.repository, toString (revisionText result.head) <> ":refs/heads/" <> toString context.branch])
              guardRemote Create
              created <- api "POST" (endpoint <> "/pulls") (Just $ AE.object ["title" AE..= context.title, "head" AE..= context.branch, "base" AE..= context.targetBranch, "draft" AE..= True, "body" AE..= context.description]) >>= checked
              save $ Draft created.number
              pure created
          final <- fetch pr.number
          case journal.state of Finished _ -> permit Complete >> access; (Prepared; Draft{}) | final.state == Closed -> permit Complete >> access; (Prepared; Draft{}) -> guardRemote Complete
          ensure PullRequestChanged $ final.state == Open || final.merged == Just True
          -- Adding labels a pull request already has changes nothing, so a resumed publication adds them again.
          when (final.state == Open) $ void (api "POST" (endpoint <> "/issues/" <> show final.number <> "/labels") (Just $ AE.object ["labels" AE..= context.labels]) :: ExceptT Failure IO AE.Value)
          ensure InvalidReceipt $ ownsBody context.description (fromMaybe "" final.body)
          save $ Finished final.number
          pure $ Receipt final.number final.htmlUrl result.head explanation.source context.mediaSha256 final.draft final.state
        hoistEither $ fromRight (Left SourceChanged) verified
  pure $ case outcome of Left _ -> Left GitHubFailure; Right Nothing -> Left DeadlineExceeded; Right (Just result') -> result'
  where
    result = artifacts.result
    token = credentialToken credential
    permit stage = ExceptT $ authorize stage
    ensure failure = flip unless $ throwE failure
    normalized = T.strip . T.replace "\r\n" "\n"


newtype Object = Object {sha :: Text}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data Ref = Ref {ref :: Text, object :: Object}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


decode :: AE.FromJSON a => Failure -> ByteString -> ExceptT Failure IO a
decode failure = either (const $ throwE failure) pure . AE.eitherDecodeStrict


sync :: FilePath -> IO ()
sync path = bracket (Posix.openFd path Posix.ReadOnly Posix.defaultFileFlags{Posix.nofollow = True, Posix.cloexec = True}) Posix.closeFd fileSynchronise


-- | A GitHub token the CLI may be handed: a classic 40-hex token, or a prefixed one. GitHub's App
-- installation tokens now run to hundreds of characters with @-@ and @.@ (seen 2026-11-27), which the
-- old alphanumeric-only check refused, so every App-token fix failed to publish.
--
-- >>> import Data.Text qualified as T
-- >>> map validToken ["ghs_" <> T.replicate 40 "a" <> "-b.c_d", "ghp_abc", T.replicate 40 "a", "ghs_", "ghs_a b", "ghs_a;rm", "token"]
-- [True,True,True,False,False,False,False]
validToken :: Text -> Bool
validToken value = T.length value == 40 && T.all isHexDigit value || any (\prefix -> maybe False (\rest -> not (T.null rest) && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("_-." :: String))) rest) $ T.stripPrefix prefix value) ["ghp_", "gho_", "ghs_", "github_pat_"]
