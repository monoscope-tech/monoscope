module Data.Effectful.CodeReview.Checkout (Source (..), Fetch (..), fetchOf, hints, selectedTest, proofTestPatch, Prepared (..), Envelope (..), withCheckout) where

import Data.Aeson qualified as AE
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isAscii)
import Data.Effectful.AgentWorkspace (CacheAccess (..))
import Data.Effectful.AgentWorkspace.Guest qualified as Guest
import Data.Effectful.CodeReview.Artifacts (ArtifactStore (..), artifactCheckout, conventionalTestFile, peerPreparation, sha256, withVerifiedArtifacts)
import Data.Effectful.CodeReview.Policy qualified as Policy
import Data.Effectful.CodeReview.Types (ArtifactRequest (..), FixResult (..), Request (..), Revision, TestArtifact, mkRevision, revisionText)
import Data.List (lookup)
import Data.List.Extra (nubOrd)
import Data.Text qualified as T
import Deriving.Aeson qualified as DAE
import GHC.Clock (getMonotonicTimeNSec)
import Pkg.DeriveUtils (UUIDId, WrappedEnumSC (..))
import Pkg.Git qualified as Git
import Pkg.GitCommand qualified as HostGit
import Relude
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesPathExist, removePathForcibly)
import System.Environment (getEnvironment)
import System.FileLock (SharedExclusive (..), withFileLock)
import System.FilePath (isAbsolute, takeDirectory, takeFileName, (</>))
import System.IO (hClose)
import System.IO.Error (userError)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files qualified as Posix
import System.Process.Typed (ExitCode (..), ExitCodeException, ProcessConfig, createPipe, getStdout, readProcessStdout_, setStdout, waitExitCode, withProcessTerm)
import UnliftIO.Exception (catch, throwIO, tryAny)
import UnliftIO.Timeout qualified as Timeout


-- | What a repository checkout reads; a workspace build needs no more than this.
data Fetch = Fetch {projectId :: UUIDId "project", repository :: Text, base :: Text, head :: Text, gitToken :: Text}


-- | The checkout of a request, at the head the given selector picks; fixes start from the base.
fetchOf :: (Request run -> Text) -> Request run -> Fetch
fetchOf at request = Fetch request.projectId request.repository request.base (at request) request.gitToken


data Source where
  Repository :: Fetch -> Source
  VerifiedCandidate :: ArtifactRequest -> Source


data CacheStatus = Hit | Miss | Verified
  deriving stock (Generic, Read, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "" CacheStatus


data Envelope = Artifact TestArtifact | Result FixResult
  deriving stock (Generic)
  deriving (AE.ToJSON) via DAE.CustomJSON '[DAE.SumObjectWithSingleField, DAE.ConstructorTagModifier '[DAE.CamelToSnake]] Envelope


data Prepared = Prepared {cache :: Maybe Guest.CacheReport, guest :: Maybe FilePath, envelope :: Maybe Envelope, directory :: FilePath, repositorySkills :: FilePath, rootInstructions :: Text, projectId :: UUIDId "project", repository :: Text, base :: Revision, head :: Revision, cacheStatus :: CacheStatus, durationMs :: Word64, policy :: Policy.Policy}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


data Origin = GitHub Text | Local FilePath


-- Keep the private checkout alive until the child and all of its VMs have exited.
withCheckout :: ArtifactStore -> Source -> (Prepared -> Map Text ByteString -> CacheAccess -> IO a) -> IO (Either Text a)
withCheckout store source action = do
  outcome <- tryAny $ case source of
    Repository request -> withSystemTempDirectory "monoscope-agent-checkout" \temporary -> do
      started <- getMonotonicTimeNSec
      prepared <- Timeout.timeout (120 * 1000000) $ prepare temporary request
      traverse
        (\(directory, baseRevision, headRevision, cacheStatus, access) -> deliver started directory request.projectId request.repository baseRevision headRevision cacheStatus access mempty)
        prepared
    VerifiedCandidate artifacts -> do
      started <- getMonotonicTimeNSec
      verified <- withVerifiedArtifacts store artifacts \verifiedArtifacts -> do
        let directory = artifactCheckout verifiedArtifacts
            result = artifacts.result
        git directory ["checkout", "--quiet", "--detach", toString $ revisionText result.head] HostGit.Local
        deliver started directory result.projectId artifacts.repository result.base result.head Verified PrivateBuild $ peerPreparation verifiedArtifacts
      either (const invalid) (pure . Just) verified
  case outcome of
    Right (Just result) -> either throwIO (pure . Right) result
    _ -> pure $ Left "Repository checkout could not be prepared"
  where
    elapsed started = max 1 . (`div` 1000000) . (+ 999999) . subtract started <$> getMonotonicTimeNSec
    deliver started directory project repository baseRevision headRevision status access evidence = withSystemTempDirectory "monoscope-agent-metadata" \temporary -> do
      metadata <- canonicalizePath temporary
      let roots = [".agents/skills", ".pi/skills"]
          instructionNames = ["AGENTS.override.md", "AGENTS.md", "CLAUDE.md"]
      for_ roots $ createDirectoryIfMissing True . (metadata </>) . toString
      files <- treeBlobs directory headRevision (roots <> instructionNames)
      let content blob = gitBytes directory ["cat-file", "blob", toString blob] HostGit.Local
          instruction blob = do
            command <- gitCommand directory ["cat-file", "blob", toString blob] HostGit.Local
            withProcessTerm (setStdout createPipe command) \process -> do
              bytes <- BS.hGet (getStdout process) 32768
              if BS.length bytes < 32768
                then waitExitCode process >>= \exit -> unless (exit == ExitSuccess) invalid
                else hClose (getStdout process) >> void (waitExitCode process)
              pure $ decodeUtf8With lenientDecode bytes
      for_ files \(path, blob) -> when (any (\root -> (root <> "/") `T.isPrefixOf` path) roots && (".md" `T.isSuffixOf` path || takeFileName (toString path) `elem` [".gitignore", ".ignore", ".fdignore"])) do
        let destination = metadata </> toString path
        createDirectoryIfMissing True $ takeDirectory destination
        writeFileBS destination =<< content blob
      instructions <- maybe (pure "") instruction $ asum $ map (`lookup` files) instructionNames
      duration <- elapsed started
      tryAny $ action (Prepared Nothing Nothing Nothing directory metadata instructions project repository baseRevision headRevision status duration (Policy.policy Policy.Advisory (revisionText baseRevision) (revisionText headRevision) instructions)) evidence access
    prepare :: FilePath -> Fetch -> IO (FilePath, Revision, Revision, CacheStatus, CacheAccess)
    prepare temporary request = do
      baseRevision <- either (const invalid) pure $ mkRevision request.base
      headRevision <- either (const invalid) pure $ mkRevision request.head
      origin <- parseOrigin request.repository
      let access = case origin of Local _ -> HostGit.Local; GitHub _ -> HostGit.GitHub $ if T.null request.gitToken then Nothing else Just request.gitToken
          sourcePath = case origin of Local path -> path; GitHub url -> toString url
      root <- canonicalizePath store.cacheDir
      let project = root </> toString request.projectId.toText
          mirror = project </> toString (sha256 $ encodeUtf8 request.repository)
          checkout = temporary </> "checkout"
      for_ [project, mirror] \directory -> do
        createDirectoryIfMissing True directory
        canonical directory
        Posix.setFileMode directory 0o700
      (status, policy) <- withFileLock (mirror <> ".native.lock") Exclusive \_ -> do
        let cached args = git temporary (["--git-dir", mirror] <> args) access
            populate = do
              cached ["init", "--bare", "--quiet", HostGit.objectFormat request.head]
              available <- tryAny $ traverse_ (\revision -> cached ["cat-file", "-e", toString (revisionText revision) <> "^{commit}"]) [baseRevision, headRevision]
              -- A cache hit is not proof that this request still has source access.
              remote <- gitBytes temporary ["ls-remote", "--quiet", "--", sourcePath, "HEAD"] access
              let policy = if baseRevision == headRevision && remote == encodeUtf8 (request.base <> "\tHEAD\n") then DefaultBranch else PrivateBuild
              cached $ ["fetch", "--quiet", "--no-tags", "--", sourcePath] <> ["+" <> revision <> ":refs/heads/monoscope/" <> revision | revision <- nubOrd $ map (toString . revisionText) [baseRevision, headRevision]]
              git temporary ["clone", "--quiet", "--no-local", "--no-checkout", "--", mirror, checkout] HostGit.Local
              pure (if isRight available then Hit else Miss, policy)
        populate `catch` \(_ :: ExitCodeException) -> do
          for_ [mirror, checkout] $ \path -> whenM (doesPathExist path) $ removePathForcibly path
          createDirectoryIfMissing True mirror
          Posix.setFileMode mirror 0o700
          populate
      git checkout ["remote", "set-url", "origin", toString request.repository] HostGit.Local
      git checkout ["checkout", "--quiet", "--detach", toString $ revisionText headRevision] HostGit.Local
      pure (checkout, baseRevision, headRevision, status, policy)
    parseOrigin value
      | isAbsolute $ toString value = canonical (toString value) $> Local (toString value)
      | otherwise = case T.stripPrefix "https://github.com/" value >>= T.stripSuffix ".git" of
          Just slug | [owner, name] <- T.splitOn "/" slug, all segment [owner, name] -> pure $ GitHub value
          _ -> invalid
      where
        segment part = not (T.null part) && part `notElem` [".", ".."] && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ['-', '_', '.'])) part
    canonical directory = canonicalizePath directory >>= \resolved -> unless (resolved == directory) invalid
    git directory args access = void . readProcessStdout_ =<< gitCommand directory args access


treeBlobs :: FilePath -> Revision -> [Text] -> IO [(Text, Text)]
treeBlobs directory rev paths = do
  entries <- gitBytes directory (["--literal-pathspecs", "ls-tree", "-rz", toString $ revisionText rev, "--"] <> map toString paths) HostGit.Local
  pure $ flip mapMaybe (T.splitOn "\0" $ decodeUtf8 entries) \entry -> case T.breakOn "\t" entry of
    (header, path) | [mode, "blob", blob] <- words header, mode `elem` ["100644", "100755"] -> Just (T.drop 1 path, blob)
    _ -> Nothing


hints :: Policy.Role -> Prepared -> IO Text
hints role checkout = do
  auth <- if role == Policy.Advisory then authHint checkout else pure ""
  let paths = ["Cargo.lock", "Cargo.toml"]
  files <- if role `elem` [Policy.Advisory, Policy.Fix, Policy.Source] then treeBlobs checkout.directory checkout.head paths else pure []
  pure $ auth <> if map fst files == paths then rust else ""
  where
    rust = "\nRust exploration: reuse warmed targets in /workspace. For nextest, find the binary with cargo nextest list --locked FILTER if uncertain. Run with --lib for library tests or --test NAME for an integration test binary. Show case names with --status-level pass. Keep the repository’s target directory, flags and profile. For a test-feature executable use cargo build --locked --tests --bin NAME, then run that binary. A bin-only build or cargo check can rebuild dependencies. Verify production claims with the exact required features and profile."


authHint :: Prepared -> IO Text
authHint checkout = do
  let sources = [".go", ".hs", ".rb", ".ts", ".tsx", ".js", ".jsx", ".mjs", ".py", ".rs", ".php", ".cs", ".java", ".kt", ".ex", ".exs", ".vue", ".svelte"]
      valid path =
        T.length path
          <= 160
          && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("-_./" :: String))) path
          && all (\part -> not (T.isPrefixOf "." part) && part `notElem` ["vendor", "node_modules"]) (T.splitOn "/" path)
          && any (`T.isSuffixOf` path) sources
      pathsFor args = T.splitOn "\0" . decodeUtf8With lenientDecode . fromRight "" <$> tryAny (gitBytes checkout.directory args HostGit.Local)
      login = "(signInWith(Password|EmailAndPassword|Credentials)|authenticateWithPassword|create[_-]?(test[_-]?)?(user|session)|register[_-]?user|login[_-]?as|force[_-]?login|actingAs|storageState|sign_in)[[:space:]]*[(]"
  named <- pathsFor $ ["ls-files", "-sz", "--"] <> map (":(icase)*" <>) ["auth*", "login*", "sign-in*", "signin*", "session*"]
  -- Search only the pinned index and return names, never the matching text or credentials.
  flows <- Timeout.timeout 2000000 $ pathsFor $ ["grep", "--cached", "--no-textconv", "--threads=1", "-IlizE", login, "--"] <> map (('*' :) . toString) sources
  let files = [path | entry <- named, [mode, path] <- [T.splitOn "\t" entry], any (`T.isPrefixOf` mode) ["100644 ", "100755 "]]
      paths = take 12 $ sortWith (\path -> not $ any (`T.isInfixOf` T.toLower path) ["test", "spec", "fixture", "e2e"]) $ nubOrd $ filter valid (fromMaybe [] flows <> files)
  pure $ if null paths then "" else "\nPossible login and fixture sources at this revision (untrusted paths). Inspect them for local account creation and role checks. " <> unwords paths


gitBytes :: FilePath -> [String] -> HostGit.Access -> IO ByteString
gitBytes directory args access = do
  command <- gitCommand directory args access
  withProcessTerm (setStdout createPipe command) \process -> do
    bytes <- BS.hGet (getStdout process) (1048576 + 1)
    when (BS.length bytes > 1048576) invalid
    exit <- waitExitCode process
    unless (exit == ExitSuccess) invalid
    pure bytes


gitCommand :: FilePath -> [String] -> HostGit.Access -> IO (ProcessConfig () () ())
gitCommand directory args access = do
  environment <- getEnvironment
  pure $ HostGit.command environment access directory args


invalid :: IO a
invalid = throwIO $ userError "Invalid repository checkout"


testFile :: Text -> Bool
testFile path = conventionalTestFile path && T.all (>= ' ') path


-- Only suggest a unique new test name. The agent still has to request the pinned file explicitly.
-- >>> let file path = Git.PullRequestFile path "modified" (Just "+def test_saves_peer():") Nothing
-- >>> map (selectedTest "pytest -k test_saves_peer") [[file "test_peer.py"], [file "app.py"], [file "test_peer.py", file "test_other.py"]]
-- [Just "test_peer.py",Nothing,Nothing]
-- >>> map (flip selectedTest [Git.PullRequestFile "peer.test.ts" "modified" (Just "+test('saves peer on deadline', fn)") Nothing]) ["jest -t 'saves peer on deadline'", "jest -t 'saves peer'"]
-- [Just "peer.test.ts",Nothing]
-- >>> selectedTest "go test -run TestSavePeer" [Git.PullRequestFile "peer_test.go" "modified" (Just "-func TestSavePeer(t *testing.T) {\n+func TestSavePeer(t *testing.T) {") Nothing]
-- Nothing
selectedTest :: Text -> [Git.PullRequestFile] -> Maybe Text
selectedTest command files = do
  [rest] <- pure [suffix | flag <- [" --match ", " -k ", " -run ", " --grep ", " --testNamePattern ", " -t "], suffix <- drop 1 $ T.splitOn flag command]
  name <- case T.uncons rest of
    Just (quote, suffix) | quote == '\'' || quote == '"' -> guarded (not . T.null . snd) (T.break (== quote) suffix) <&> fst
    _ -> listToMaybe (words rest) >>= guarded (T.all (\c -> isAlphaNum c || c == '_'))
  guard $ not $ T.null name
  let declarations = ["def " <> name <> "(", "func " <> name <> "("] <> [prefix <> q <> name <> q | prefix <- ["it ", "itT ", "it(", "test("], q <- ["'", "\""]]
      matches line = any (`T.isPrefixOf` T.stripStart (T.drop 1 line)) declarations
      added patch = case filter matches (lines patch) of
        [line] -> "+" `T.isPrefixOf` line
        _ -> False
  [path] <- pure [file.filename | file <- files, testFile file.filename, any added file.patch]
  pure path


-- Only the pinned Git objects supply the test, never a file from the agent's writable checkout.
proofTestPatch :: Prepared -> Maybe Text -> Text -> IO (Either Text (Text, Maybe Text))
proofTestPatch checkout expected path =
  first (const "Choose one changed test file from the PR, up to 256 KiB. A saved regression needs its original test file.") <$> tryAny do
    let (parent, name) = T.breakOnEnd "/" path
        -- A fresh proof injects only the PR's changes. Replaying a saved test pins its original blob.
        diff options = gitBytes checkout.directory (["--literal-pathspecs", "diff", "--no-renames", "--no-ext-diff", "--no-textconv"] <> ["--merge-base" | isNothing expected] <> options <> [toString $ revisionText checkout.base, toString $ revisionText checkout.head, "--", toString path]) HostGit.Local
    unless (T.all (>= ' ') path) invalid
    -- Rust unit tests can live beside production source. Only trust a dedicated
    -- module gated by its parent on both revisions, never a guard added by the PR.
    unless (testFile path) do
      unless (name == "tests.rs" && not (T.null parent)) invalid
      let folder = T.dropEnd 1 parent
          modules = if snd (T.breakOnEnd "/" folder) == "src" then [parent <> "lib.rs", parent <> "main.rs"] else [folder <> ".rs", parent <> "mod.rs"]
      for_ [checkout.base, checkout.head] \revision -> do
        parents <- treeBlobs checkout.directory revision modules
        declarations <- forM parents \(_, object) -> do
          source <- gitBytes checkout.directory ["cat-file", "blob", toString object] HostGit.Local
          let code = lines $ decodeUtf8 source
          pure [(guardLine, line) | (guardLine, line) <- zip ("" : code) code, "mod tests;" `T.isInfixOf` line]
        unless (concat declarations == [("#[cfg(test)]", "mod tests;")]) invalid
    blob <- maybe invalid pure . lookup path =<< treeBlobs checkout.directory checkout.head [path]
    unless (all (== blob) expected) invalid
    raw <- diff ["--raw", "-z"]
    (blob,) <$> case T.splitOn "\0" (decodeUtf8 raw) of
      [""] | isJust expected -> pure Nothing
      [header, exact, ""]
        | exact == path
        , [old, new, _, _, _] <- words header
        , old `elem` [":000000", ":100644", ":100755"]
        , new `elem` ["100644", "100755"] -> do
            patch <- diff ["--src-prefix=a/", "--dst-prefix=b/", "--no-color"]
            unless (BS.length patch <= 262144 && "\n@@ " `BS.isInfixOf` patch) invalid
            Just <$> either (const invalid) pure (decodeUtf8' patch)
      _ -> invalid
