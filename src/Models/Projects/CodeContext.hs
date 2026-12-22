-- | Source context for a stack frame: given @file@ and @line@, the lines around it.
--
-- This is the Datadog "source code integration" / Sentry "stack trace linking" model. The
-- source is fetched from the linked repository at read time rather than uploaded and stored:
-- an uploaded snapshot is source from whenever it was uploaded, while the repo can be read
-- at the revision that actually threw, and we already hold a GitHub App installation for
-- dashboard sync so there is nothing new to authorise.
module Models.Projects.CodeContext (
  CodeMapping (..),
  CodeMappingId,
  Snippet (..),
  SnippetError (..),
  mappingConnection,
  snippetErrorMessage,
  getCodeMappings,
  insertCodeMapping,
  deleteCodeMapping,
  resolveRepoPath,
  deriveMapping,
  sliceAround,
  fetchSnippet,
  SourceEvidence (..),
  fetchSourceEvidence,
  LinkedRepository (..),
  getLinkedRepositories,
  sourcePaths,
  validRevision,
  fetchDeployments,
  DeploymentError (..),
  RunbookQuery (..),
  RunbookRead (..),
  RunbookError (..),
  RunbookPage (..),
  listRunbooks,
  readRunbook,
) where

import Control.Monad.Trans.Except (throwE)
import Data.Aeson qualified as AE
import Data.ByteString qualified as BS
import Data.Cache (Cache)
import Data.Cache qualified as Cache
import Data.Char (isControl, isHexDigit)
import Data.Default (Default (..))
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Wreq qualified as W
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Data.UUID qualified as UUID
import Database.PostgreSQL.Entity.Types (CamelToSnake, Entity, FieldModifiers, GenericEntity, PrimaryKey, Schema, TableName)
import Database.PostgreSQL.Simple (FromRow, ToRow)
import Deriving.Aeson qualified as DAE
import Effectful (Eff, IOE, (:>))
import Effectful.Log (Log)
import Effectful.Reader.Static qualified as Reader
import Hasql.Interpolate qualified as HI
import Models.Ids (ProjectId)
import Models.Projects.GitSync (GitHubCredentialId, credentialConn, credentialCreds, getGitHubCredential, githubToken)
import Models.Projects.GitSync qualified as GitSync
import Pkg.DeriveUtils (UUIDId (..))
import Pkg.Git qualified as Git
import Relude
import System.Config qualified as Config
import System.Types (DB)


type CodeMappingId = UUIDId "CodeMapping"


-- | How a stack-frame path becomes a path inside a repository, and which repository that is.
--
-- Several per project rather than one root, because a project monitors several services and
-- they do not share a repo. The repo is named here rather than referenced through the
-- config-sync row: an App installation already reaches every repo in its account, so adding
-- the tenth service repo costs a mapping, not an integration. See migration 0124.
data CodeMapping = CodeMapping
  { id :: CodeMappingId
  , projectId :: ProjectId
  , credentialId :: GitHubCredentialId
  -- ^ The grant to read this repo with.
  , owner :: Text
  , repo :: Text
  , ref :: Text
  -- ^ Branch or sha to read when the telemetry does not report its own revision.
  , service :: Maybe Text
  -- ^ 'Nothing' matches any service, which is the common case.
  , pathPrefix :: Text
  -- ^ Leading segment of the frame path to strip. @""@ matches every frame.
  , sourceRoot :: Text
  -- ^ Directory inside the repo the stripped path is relative to. @""@ is the repo root.
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData, ToRow)
  deriving (Entity) via (GenericEntity '[Schema "projects", TableName "code_mappings", PrimaryKey "id", FieldModifiers '[CamelToSnake]] CodeMapping)


-- | The catch-all mapping: every frame, repo root, any service. Also what a test or doctest
-- overrides one field of, rather than spelling out eleven.
instance Default CodeMapping where
  def = CodeMapping (UUIDId UUID.nil) (UUIDId UUID.nil) (UUIDId UUID.nil) "" "" "main" Nothing "" "" epoch epoch
    where
      epoch = UTCTime (fromGregorian 1970 1 1) 0


-- | Why a frame has no source to show.
--
-- Typed rather than a sentence, because the renderer acts on the reason: 'NoMapping' is the
-- one the reader can fix from where they are standing, and it carries the path to fix it
-- with. Matching that case out of prose is how a copy edit silently removes a control.
data SnippetError
  = NoMapping Text
  | -- | The mapping's grant was deleted out from under it.
    CredentialGone
  | -- | Reaching GitHub failed: repo\/path\/ref, and what went wrong.
    ReadFailed Text Text
  | -- | The grant's stored host\/origin\/token cannot make a connection: repo, and why.
    ConnectionInvalid Text Git.GitConnError
  | -- | The line is past the end of the file at that revision — almost always a build\/source mismatch.
    LineOutOfRange Text Int Text
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | The reason as a line of prose for the frame panel.
--
-- >>> snippetErrorMessage (NoMapping "/srv/app/checkout.py")
-- "No linked repository covers /srv/app/checkout.py."
-- >>> snippetErrorMessage (LineOutOfRange "src/checkout.py" 900 "main")
-- "Line 900 is past the end of src/checkout.py at main \8212 the build that threw is probably not this revision."
snippetErrorMessage :: SnippetError -> Text
snippetErrorMessage = \case
  NoMapping path -> "No linked repository covers " <> path <> "."
  CredentialGone -> "The GitHub credential this repository was linked with is no longer configured."
  ReadFailed what err -> "Could not read " <> what <> ": " <> err
  ConnectionInvalid what err -> "Could not read " <> what <> ": " <> Git.gitConnErrorMessage err
  LineOutOfRange path n ref -> "Line " <> show n <> " is past the end of " <> path <> " at " <> ref <> " — the build that threw is probably not this revision."


-- | A window of source around the failing line. @startLine@ is the 1-based line number of
-- the first entry in @body@, so the renderer can number the gutter without recomputing it.
data Snippet = Snippet
  { path :: Text
  , startLine :: Int
  , focusLine :: Int
  , body :: [Text]
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


data SourceEvidence = SourceEvidence
  { host :: Git.GitHost
  , apiOrigin :: Maybe Text
  , repository :: Text
  , revision :: Text
  , snippet :: Snippet
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON)


data LinkedRepository = LinkedRepository
  { mappingId :: CodeMappingId
  , service :: Maybe Text
  , repository :: Text
  , host :: Git.GitHost
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON, HI.DecodeRow)


getLinkedRepositories :: DB es => ProjectId -> Maybe Text -> Eff es (Git.EvidencePage LinkedRepository)
getLinkedRepositories pid service = do
  rows <-
    Hasql.interp
      [HI.sql|SELECT mapping.id, mapping.service, mapping.owner || '/' || mapping.repo, credential.host
      FROM projects.code_mappings mapping JOIN projects.git_credentials credential ON credential.id = mapping.credential_id
      WHERE mapping.project_id = #{pid} AND credential.project_id = #{pid}
        AND (#{service}::text IS NULL OR mapping.service IS NULL OR mapping.service = #{service})
      ORDER BY mapping.service, mapping.owner, mapping.repo, mapping.id LIMIT 50|]
  pure $ Git.EvidencePage rows (length rows == 50)


validRevision :: Text -> Bool
validRevision revision = T.length revision `elem` [40, 64] && T.all isHexDigit revision


sourceMappings :: DB es => ProjectId -> Eff es [CodeMapping]
sourceMappings pid = do
  mappings <- getCodeMappings pid
  repositories <- GitSync.getRepositories pid
  credentials <- GitSync.getGitHubCredentials pid
  let disabled = [(r.host, r.apiBase, r.owner, r.repo) | r <- repositories, not r.sourceEnabled]
  pure $ filter (\m -> not $ any (\c -> c.id == m.credentialId && (c.host, c.apiBase, m.owner, m.repo) `elem` disabled) credentials) mappings


data SourcePaths = SourcePaths {repository :: Text, revision :: Text, paths :: [Text], limitReached :: Bool}
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON)


-- Return only paths that a subsequent source read resolves to the same file.
sourcePaths :: (DB es, IOE :> es, Log :> es, Reader.Reader Config.AuthContext :> es, W.HTTP :> es) => Config.EnvConfig -> ProjectId -> Text -> Text -> Eff es (Either SnippetError SourcePaths)
sourcePaths cfg pid service query = runExceptT do
  mappings <- lift $ sourceMappings pid
  mapping <- case filter (maybe True (== service) . (.service)) mappings of
    [m] -> pure m
    _ -> throwE $ NoMapping service
  let repository = mapping.owner <> "/" <> mapping.repo
      needle = T.toCaseFold $ T.strip query
      root = T.dropWhileEnd (== '/') mapping.sourceRoot
  when (T.null needle || T.length needle > 100) $ throwE $ ReadFailed repository "Use a path fragment of 1 to 100 characters."
  (_, conn) <- ExceptT $ mappingConnection cfg pid mapping
  (revision, entries) <- ExceptT $ first (ReadFailed repository) <$> Git.fetchTree conn (Git.RepoRef mapping.owner mapping.repo mapping.ref) ""
  unless (validRevision revision) $ throwE $ ReadFailed repository "Missing commit hash."
  let match (entry :: Git.TreeEntry) = do
        guard $ entry.isBlob && not (T.any (\c -> c == '\\' || isControl c) entry.path)
        relative <- T.stripPrefix (if T.null root then "" else root <> "/") entry.path
        guard $ needle `T.isInfixOf` T.toCaseFold relative && all (\s -> not $ T.null s || "." `T.isPrefixOf` s) (T.splitOn "/" relative)
        let path = mapping.pathPrefix <> relative
        (target, file) <- resolveRepoPath mappings (Just service) path
        path <$ guard (target.id == mapping.id && file == entry.path && T.length path <= 240)
      matches = take 21 $ mapMaybe match entries
  pure $ SourcePaths repository revision (take 20 matches) (length matches > 20)


data DeploymentError
  = DeploymentMappingMissing CodeMappingId
  | DeploymentConnectionFailed SnippetError
  | DeploymentProviderFailed Git.DeploymentReadError
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON)


fetchDeployments :: (DB es, IOE :> es, Log :> es, Reader.Reader Config.AuthContext :> es, W.HTTP :> es) => Config.EnvConfig -> ProjectId -> CodeMappingId -> Maybe Text -> Eff es (Either DeploymentError (Git.EvidencePage Git.DeploymentEvidence))
fetchDeployments cfg pid mappingId environment = runExceptT do
  mapping <- ExceptT $ maybeToRight (DeploymentMappingMissing mappingId) . find ((== mappingId) . (.id)) <$> getCodeMappings pid
  (_, conn) <- ExceptT $ first DeploymentConnectionFailed <$> mappingConnection cfg pid mapping
  ExceptT $ first DeploymentProviderFailed <$> Git.listDeployments conn (Git.RepoRef mapping.owner mapping.repo mapping.ref) (Git.InEnvironment <$> environment)


-- | Tool input codecs follow the existing snake_case argument names.
data RunbookQuery = RunbookQuery
  { mappingId :: CodeMappingId
  , revision :: Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.CamelToSnake]] RunbookQuery


data RunbookRead = RunbookRead
  { mappingId :: CodeMappingId
  , revision :: Text
  , path :: Text
  , startLine :: Maybe Int
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.CamelToSnake]] RunbookRead


data RunbookError
  = RunbookMappingMissing CodeMappingId
  | RunbookRevisionInvalid
  | RunbookPathInvalid Text
  | RunbookConnectionFailed SnippetError
  | RunbookProviderFailed Text
  | RunbookTooLarge
  | RunbookNotText
  | RunbookLineOutOfRange Int
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON)


data RunbookPage = RunbookPage
  { host :: Git.GitHost
  , apiOrigin :: Maybe Text
  , repository :: Text
  , revision :: Text
  , path :: Text
  , startLine :: Int
  , body :: [Text]
  , nextLine :: Maybe Int
  , linesTruncated :: Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON)


runbookRepository :: (DB es, IOE :> es, Log :> es, Reader.Reader Config.AuthContext :> es, W.HTTP :> es) => Config.EnvConfig -> ProjectId -> CodeMappingId -> Text -> ExceptT RunbookError (Eff es) (CodeMapping, GitSync.GitHubCredential, Git.GitConn)
runbookRepository cfg pid mappingId revision = do
  unless (validRevision revision) $ throwE RunbookRevisionInvalid
  mapping <- ExceptT $ maybeToRight (RunbookMappingMissing mappingId) . find ((== mappingId) . (.id)) <$> getCodeMappings pid
  (credential, connection) <- ExceptT $ first RunbookConnectionFailed <$> mappingConnection cfg pid mapping
  pure (mapping, credential, connection)


-- | Keep repository-relative paths intact; reject traversal and non-document input.
--
-- >>> map validRunbookPath ["docs/runbooks/checkout.md", "../runbook.md", "/runbook.md", "docs/../runbook.md", "runbook.png"]
-- [True,False,False,False,False]
validRunbookPath :: Text -> Bool
validRunbookPath path =
  all (`notElem` ["", ".", ".."]) (T.splitOn "/" path)
    && not (T.any (\c -> c == '\\' || isControl c) path)
    && any (`T.isSuffixOf` T.toLower path) [".md", ".markdown", ".mdx", ".txt", ".rst", ".adoc"]


-- | Discover candidates by conventional path names, not by assuming their contents.
-- Provider truncation remains an error through fetchTree; only the returned candidates
-- are capped here. No per-file reads are needed for discovery.
listRunbooks :: (DB es, IOE :> es, Log :> es, Reader.Reader Config.AuthContext :> es, W.HTTP :> es) => Config.EnvConfig -> ProjectId -> RunbookQuery -> Eff es (Either RunbookError (Git.EvidencePage Text))
listRunbooks cfg pid query = runExceptT do
  (mapping, _, connection) <- runbookRepository cfg pid query.mappingId query.revision
  (_, entries) <- ExceptT $ first RunbookProviderFailed <$> Git.fetchTree connection (Git.RepoRef mapping.owner mapping.repo query.revision) ""
  let candidates = take 20 $ sort $ ordNub [entry.path | entry <- entries, entry.isBlob, validRunbookPath entry.path, any (`T.isInfixOf` T.toLower entry.path) ["runbook", "playbook"]]
  pure $ Git.EvidencePage candidates (length candidates == 20)


-- | Read numbered pages at a pinned commit, without sharing another credential's cache.
readRunbook :: (DB es, IOE :> es, Log :> es, Reader.Reader Config.AuthContext :> es, W.HTTP :> es) => Config.EnvConfig -> ProjectId -> RunbookRead -> Eff es (Either RunbookError RunbookPage)
readRunbook cfg pid query = runExceptT do
  unless (validRunbookPath query.path) $ throwE $ RunbookPathInvalid query.path
  let start = fromMaybe 1 query.startLine
  when (start < 1) $ throwE $ RunbookLineOutOfRange start
  (mapping, credential, connection) <- runbookRepository cfg pid query.mappingId query.revision
  blob <- ExceptT $ first RunbookProviderFailed <$> Git.fetchFile connection (Git.RepoRef mapping.owner mapping.repo query.revision) query.path
  when (BS.length blob > 1_048_576) $ throwE RunbookTooLarge
  document <- hoistEither $ first (const RunbookNotText) $ decodeUtf8' blob
  when (T.any (== '\0') document) $ throwE RunbookNotText
  let documentLines = lines document
      total = length documentLines
      selected = take 100 $ drop (start - 1) documentLines
      next = start + length selected
  when (start > max 1 total) $ throwE $ RunbookLineOutOfRange start
  pure
    RunbookPage
      { host = credential.host
      , apiOrigin = credential.apiBase
      , repository = mapping.owner <> "/" <> mapping.repo
      , revision = query.revision
      , path = query.path
      , startLine = start
      , body = map (T.take 2000) selected
      , nextLine = if next <= total then Just next else Nothing
      , linesTruncated = any ((> 2000) . T.length) selected
      }


mappingConnection :: (DB es, IOE :> es, Log :> es, Reader.Reader Config.AuthContext :> es, W.HTTP :> es) => Config.EnvConfig -> ProjectId -> CodeMapping -> Eff es (Either SnippetError (GitSync.GitHubCredential, Git.GitConn))
mappingConnection cfg pid mapping = runExceptT do
  cred <- ExceptT $ maybeToRight CredentialGone <$> getGitHubCredential (encodeUtf8 cfg.apiKeyEncryptionSecretKey) pid mapping.credentialId
  creds <- hoistEither $ maybeToRight CredentialGone $ credentialCreds cred
  let located = mapping.owner <> "/" <> mapping.repo
  token <- ExceptT $ first (ReadFailed located) <$> githubToken cfg.githubAppId cfg.githubAppPrivateKey creds
  mgr <- lift $ Reader.asks @Config.AuthContext (.tenantManager)
  conn <- hoistEither $ first (ConnectionInvalid located) $ credentialConn mgr cred token
  pure (cred, conn)


getCodeMappings :: DB es => ProjectId -> Eff es [CodeMapping]
getCodeMappings pid = Hasql.interp [HI.sql|SELECT id, project_id, credential_id, owner, repo, ref, service, path_prefix, source_root, created_at, updated_at FROM projects.code_mappings WHERE project_id = #{pid.unUUIDId} ORDER BY length(path_prefix) DESC|]


insertCodeMapping :: DB es => ProjectId -> GitHubCredentialId -> GitSync.RepoRef -> Maybe Text -> Text -> Text -> Eff es ()
insertCodeMapping pid credId r svc prefix root =
  Hasql.interpExecute_
    [HI.sql|WITH registered AS (
              INSERT INTO projects.repositories (project_id, host, api_base, owner, repo, credential_id)
              SELECT project_id, host, api_base, projects.git_identity_name(host, #{r.owner}), projects.git_identity_name(host, #{r.repo}), id FROM projects.git_credentials
              WHERE project_id = #{pid} AND id = #{credId}
              ON CONFLICT (project_id, host, api_base, owner, repo) DO UPDATE SET credential_id = EXCLUDED.credential_id
              RETURNING owner, repo
            )
            INSERT INTO projects.code_mappings (project_id, credential_id, owner, repo, ref, service, path_prefix, source_root)
            SELECT #{pid.unUUIDId}, #{credId.unUUIDId}, owner, repo, #{r.ref}, #{svc}, #{prefix}, #{root} FROM registered WHERE true
            ON CONFLICT (project_id, credential_id, owner, repo, service, path_prefix)
            DO UPDATE SET credential_id = EXCLUDED.credential_id, owner = EXCLUDED.owner, repo = EXCLUDED.repo, ref = EXCLUDED.ref, source_root = EXCLUDED.source_root, updated_at = now()|]


deleteCodeMapping :: DB es => ProjectId -> CodeMappingId -> Eff es ()
deleteCodeMapping pid mid = Hasql.interpExecute_ [HI.sql|DELETE FROM projects.code_mappings WHERE project_id = #{pid.unUUIDId} AND id = #{mid.unUUIDId}|]


-- | Rewrite a stack-frame path into a repo path using the best-matching mapping.
--
-- Longest prefix wins, so a specific mapping beats a catch-all no matter what order the rows
-- arrive in. A mapping bound to a service only answers for that service; an unbound mapping
-- answers for any.
--
-- >>> let m svc prefix root = def{service = svc, pathPrefix = prefix, sourceRoot = root} :: CodeMapping
-- >>> let ms = [m Nothing "/srv/app/" "", m (Just "billing") "/srv/app/vendor/" "third_party/"]
--
-- >>> snd <$> resolveRepoPath ms (Just "checkout") "/srv/app/services/checkout.py"
-- Just "services/checkout.py"
--
-- The longer prefix wins, but only for the service it is bound to:
--
-- >>> snd <$> resolveRepoPath ms (Just "billing") "/srv/app/vendor/stripe.rb"
-- Just "third_party/stripe.rb"
-- >>> snd <$> resolveRepoPath ms (Just "checkout") "/srv/app/vendor/stripe.rb"
-- Just "vendor/stripe.rb"
--
-- A frame no mapping claims resolves to nothing, rather than being guessed at from the repo
-- root — a wrong file rendered as the failing code is worse than no file:
--
-- >>> snd <$> resolveRepoPath ms Nothing "/usr/lib/python3.11/json/decoder.py"
-- Nothing
-- >>> snd <$> resolveRepoPath [] (Just "checkout") "anything.py"
-- Nothing
--
-- An empty prefix is a real catch-all, and @sourceRoot@ joins without doubling separators:
--
-- >>> snd <$> resolveRepoPath [m Nothing "" "src"] Nothing "app/main.go"
-- Just "src/app/main.go"
-- >>> resolveRepoPath [m Nothing "/srv/app/" "src"] Nothing "/srv/app/../../other-repo/file" & isNothing
-- True
-- >>> resolveRepoPath [m Nothing "" ""] Nothing "/absolute/file" & isNothing
-- True
-- >>> resolveRepoPath [m (Just "checkout") "" "", (m (Just "checkout") "" ""){repo = "shared"}] (Just "checkout") "main.py" & isNothing
-- True
resolveRepoPath :: [CodeMapping] -> Maybe Text -> Text -> Maybe (CodeMapping, Text)
resolveRepoPath mappings svc path = do
  (cm, rest) <- listToMaybe $ sortOn (Down . T.length . (.pathPrefix) . fst) candidates
  guard $ all (\(other, _) -> T.length other.pathPrefix /= T.length cm.pathPrefix || (other.credentialId, other.owner, other.repo) == (cm.credentialId, cm.owner, cm.repo)) candidates
  let root = T.dropWhileEnd (== '/') cm.sourceRoot
      repoPath = if T.null root then rest else root <> "/" <> rest
      segments = T.splitOn "/" $ T.replace "\\" "/" repoPath
  guard $ not (T.null repoPath || T.isPrefixOf "/" repoPath || ".." `elem` segments)
  pure (cm, repoPath)
  where
    candidates =
      [ (cm, rest)
      | cm <- mappings
      , maybe True ((== svc) . Just) cm.service
      , Just rest <- [T.stripPrefix cm.pathPrefix path]
      ]


-- | The inverse of 'resolveRepoPath': given the repo's files and one real stack-frame path,
-- work out the @(pathPrefix, sourceRoot)@ that would map the second onto the first, and the
-- repo file it matched.
--
-- Nobody knows offhand that their container mounts the app at @\/srv\/app@ and that the repo
-- keeps it under @src\/@ — but everybody can paste a line out of a stack trace they are
-- looking at. So the two cryptic fields are derived from an example and confirmed by naming
-- the file we found, rather than typed in and discovered to be wrong later.
--
-- >>> let tree = ["README.md", "src/services/checkout.py", "src/main.py"]
-- >>> deriveMapping tree "/srv/app/services/checkout.py"
-- Just ("/srv/app/","src","src/services/checkout.py")
--
-- The longest matching run of trailing segments wins, so a basename that appears twice in the
-- repo resolves to the one whose directory also lines up:
--
-- >>> deriveMapping ["a/util.go", "pkg/db/util.go"] "/build/db/util.go"
-- Just ("/build/","pkg","pkg/db/util.go")
--
-- Frames that are already repo-relative derive the catch-all mapping — empty prefix, repo
-- root — which is exactly the mapping they need:
--
-- >>> deriveMapping ["app/main.go"] "app/main.go"
-- Just ("","","app/main.go")
--
-- Windows separators are normalised, since the frame comes from whatever printed it:
--
-- >>> deriveMapping ["src/App.cs"] "C:\\build\\src\\App.cs"
-- Just ("C:/build/","","src/App.cs")
--
-- A path no file in the repo could be is 'Nothing' rather than a guess — a mapping derived
-- from a mismatch would silently render the wrong file as the failing code:
--
-- >>> deriveMapping ["src/main.py"] "/usr/lib/python3.11/json/decoder.py"
-- Nothing
-- >>> deriveMapping [] "app/main.go"
-- Nothing
deriveMapping :: [Text] -> Text -> Maybe (Text, Text, Text)
deriveMapping tree frame = do
  (k, repoPath) <- listToMaybe $ sortOn (bimap Down T.length) candidates
  let prefix = dropTail k frameRev
  pure (if T.null prefix then "" else prefix <> "/", dropTail k (segsRev repoPath), repoPath)
  where
    segsRev = reverse . T.splitOn "/"
    frameRev = segsRev (T.replace "\\" "/" frame)
    -- takes reversed segments, so dropping the matched tail is a plain 'drop'
    dropTail n = T.intercalate "/" . reverse . drop n
    candidates = [(k, p) | p <- tree, let k = length $ takeWhile identity $ zipWith (==) frameRev (segsRev p), k > 0]


-- | The window of source to show around a line: the failing line plus @ctx@ either side,
-- clamped to the file.
--
-- >>> sliceAround 2 3 ["a", "b", "c", "d", "e", "f", "g"]
-- Just (Snippet {path = "", startLine = 1, focusLine = 3, body = ["a","b","c","d","e"]})
--
-- Clamps at both ends rather than shifting the window, so the focus line stays where the
-- gutter says it is:
--
-- >>> sliceAround 2 1 ["a", "b", "c", "d"]
-- Just (Snippet {path = "", startLine = 1, focusLine = 1, body = ["a","b","c"]})
-- >>> sliceAround 2 4 ["a", "b", "c", "d"]
-- Just (Snippet {path = "", startLine = 2, focusLine = 4, body = ["b","c","d"]})
--
-- A line number outside the file yields 'Nothing' — a build whose line numbers do not match
-- the checked-out revision must say so, not render an arbitrary window as the failure. It is
-- absence rather than an empty 'Snippet' so no caller has to know that @null body@ is how
-- this function reports failure:
--
-- >>> sliceAround 2 99 ["a", "b"]
-- Nothing
-- >>> sliceAround 2 0 ["a", "b"]
-- Nothing
sliceAround :: Int -> Int -> [Text] -> Maybe Snippet
sliceAround ctx focus ls
  | focus < 1 || focus > n = Nothing
  | otherwise = Just $ Snippet "" start focus (take (stop - start + 1) (drop (start - 1) ls))
  where
    n = length ls
    start = max 1 (focus - ctx)
    stop = min n (focus + ctx)


-- | Fetch the source around @(file, line)@ for a project, or say why not.
--
-- Returns 'Left' with a reason rather than 'Nothing': "no mapping covers this path" and "the
-- repo does not have that file at this branch" are different problems with different fixes,
-- and a panel that renders both as silence sends the reader to configure something that is
-- already configured.
fetchSnippet
  :: (DB es, IOE :> es, Log :> es, Reader.Reader Config.AuthContext :> es, W.HTTP :> es)
  => Cache Config.CodeBlobKey ByteString
  -- ^ Blob cache. One git-host API call per frame opened without it, and a hot issue viewed
  -- repeatedly re-fetches every time; a rate-limit stall then presents as the panel silently
  -- not filling in. Cached on the blob fetch alone, so the mapping lookup, the credential
  -- decrypt and the token exchange still run — a revoked credential fails on the next view,
  -- not 15 minutes later.
  -> Config.EnvConfig
  -> ProjectId
  -> Maybe Text
  -> Maybe Text
  -- ^ The revision the telemetry reported, if it reported one. Wins over the mapping's ref:
  -- the snippet must be the source that threw, not the source as it is now.
  -> Text
  -> Int
  -> Eff es (Either SnippetError Snippet)
fetchSnippet blobCache cfg pid svc revM path lineNo = fmap (.snippet) <$> fetchSourceEvidence (Just blobCache) cfg pid svc revM path lineNo


fetchSourceEvidence
  :: (DB es, IOE :> es, Log :> es, Reader.Reader Config.AuthContext :> es, W.HTTP :> es)
  => Maybe (Cache Config.CodeBlobKey ByteString)
  -- ^ 'Nothing' always fetches under the current grant, never serving a blob another credential cached.
  -> Config.EnvConfig
  -> ProjectId
  -> Maybe Text
  -> Maybe Text
  -> Text
  -> Int
  -> Eff es (Either SnippetError SourceEvidence)
fetchSourceEvidence blobCache cfg pid svc revM path lineNo = runExceptT do
  mappings <- lift $ sourceMappings pid
  (cm, repoPath) <- hoistEither $ maybeToRight (NoMapping path) $ resolveRepoPath mappings svc path
  let repoRef = GitSync.RepoRef cm.owner cm.repo (fromMaybe cm.ref revM)
      located = cm.owner <> "/" <> cm.repo <> "/" <> repoPath <> " at " <> repoRef.ref
  (cred, conn) <- ExceptT $ mappingConnection cfg pid cm
  let blobKey = (cred.id, Git.hostSlug cred.host, cred.apiBase, cm.owner, cm.repo, repoRef.ref, repoPath)
  cached <- liftIO $ join <$> traverse (`Cache.lookup` blobKey) blobCache
  blob <- case cached of
    Just b -> pure b
    Nothing -> do
      -- Only a success is stored: caching a failure would keep a transient 502 or a
      -- just-revoked token on screen for the whole TTL.
      b <- ExceptT $ first (ReadFailed located) <$> Git.fetchFile conn repoRef repoPath
      liftIO $ for_ blobCache \c -> Cache.insert c blobKey b
      pure b
  (\s -> SourceEvidence cred.host cred.apiBase (cm.owner <> "/" <> cm.repo) repoRef.ref s{path = repoPath})
    <$> hoistEither (maybeToRight (LineOutOfRange repoPath lineNo repoRef.ref) $ sliceAround 5 lineNo (lines (decodeUtf8 blob)))
