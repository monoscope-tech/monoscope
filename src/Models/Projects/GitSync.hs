-- | The stored side of a git integration: which repository a project syncs its YAML with,
-- and which grants it can read source through.
--
-- The wire side — how to actually talk to each host — is "Pkg.Git", which this module
-- re-exports the vocabulary of so call sites need only one import. What stays here is
-- everything that touches the database, plus the GitHub App token flow, which has no
-- equivalent on the other hosts and so never became part of the host abstraction.
module Models.Projects.GitSync (
  GitHubSync (..),
  GitHubSyncId,
  Repository (..),
  RepositoryId,
  AnalysisSuggestions (..),
  RepositoryAnalysis (..),
  getRepositoryAnalysis,
  repositoryServices,
  getRepositories,
  getRepository,
  connectRepository,
  removeRepository,
  RemovalError (..),
  enableRepositoryDashboardSync,
  SyncAction (..),
  SyncOperation (..),
  SyncFailure (..),
  getGitSyncs,
  getGitSyncsDecrypted,
  getGitSyncById,
  getGitSyncByIdDecrypted,
  getGitSyncsByRepo,
  insertGitHubSync,
  updateGitHubSync,
  pauseGitSync,
  recordImportSuccess,
  setAnnouncedRevision,
  clearAnnouncedRevision,
  recordSyncError,
  recordSyncSuccess,
  SyncLease,
  claimSyncLease,
  releaseSyncLease,
  deleteGitHubSync,
  getRepositoryDashboardState,
  assignDashboardRepository,
  DashboardRepositoryError (..),
  updateDashboardGitInfo,
  GitCreds (..),
  mkGitCreds,
  syncRepoRef,
  syncCreds,
  syncConn,
  credentialConn,
  GitHubCredential (..),
  GitHubCredentialId,
  credentialCreds,
  getGitHubCredentials,
  reusableInstallations,
  GitHubConnection (..),
  githubConnection,
  getGitHubCredential,
  upsertGitHubCredential,
  saveTokenCredential,
  encryptToken,
  decryptToken,
  buildSyncPlan,
  dashboardToYaml,
  yamlToDashboard,
  DashboardYamlError (..),
  titleToFilePath,
  buildSchemaWithMeta,
  getDashboardsPath,
  -- GitHub App integration; GitHub-only by nature
  githubToken,
  generateAppJWT,
  getInstallationToken,
  Installation (..),
  getInstallation,
  installationGaps,
  reviewEvents,
  appInstallations,
  installationSettingsUrl,
  InstallationToken (..),
  InstallDest (..),
  InstallationStep (..),
  InstallationAttempt (..),
  createInstallationAttempt,
  consumeInstallationAttempt,
  InstallationError (..),
  InstallationOwner (..),
  installationErrorMessage,
  authorizeGitHubInstallation,
  -- Re-exported from "Pkg.Git" so a caller needs one import, not two
  Git.GitHost (..),
  Git.GitConn (..),
  Git.RepoRef (..),
  Git.TreeEntry (..),
  Git.GitRepo (..),
  Git.computeContentSha,
  Git.hostLabel,
  Git.hostSlug,
) where

import Control.Lens (toListOf, (.~), (?~), (^.), (^?))
import Data.Aeson qualified as AE
import Data.Aeson.Lens (key, values, _Integer, _String)
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum)
import Data.Default (Default (..), def)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.UUID qualified as UUIDEff
import Data.Effectful.Wreq qualified as W
import Data.Generics.Labels ()
import Data.Generics.Product.Fields qualified as GL
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Data.Yaml qualified as Yaml
import Database.PostgreSQL.Entity.Types (CamelToSnake, Entity, FieldModifiers, GenericEntity, PrimaryKey, Schema, TableName)
import Database.PostgreSQL.Simple (FromRow, ToRow)
import Database.PostgreSQL.Simple.FromField (FromField)
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Database.PostgreSQL.Simple.ToField (ToField)
import Deriving.Aeson qualified as DAE
import Deriving.Aeson.Stock qualified as DAES
import Effectful (Eff, IOE, (:>))
import Effectful.Exception (throwIO)
import Effectful.Log (Log)
import Effectful.Reader.Static (Reader)
import Effectful.Time (Time)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Hasql.Transaction qualified as Tx
import Hasql.Transaction.Sessions qualified as TxS
import Jose.Jwa (JwsAlg (RS256))
import Jose.Jws qualified as Jws
import Jose.Jwt (Jwt (..))
import Models.Projects.DashboardTemplates (Editable, askTemplates, editableIn)
import Models.Projects.Dashboards (Dashboard, DashboardId)
import Models.Projects.Dashboards qualified as Dashboards
import Models.Projects.ProjectApiKeys (decryptSecret, encryptSecret)
import Models.Projects.Projects (PersistentSessionId, ProjectId, UserId)
import Network.HTTP.Client (Manager)
import Network.Wreq qualified as Wreq
import Pkg.DeriveUtils (DB, UUIDId (..), WrappedEnumSC (..), columnsAs, selectFrom)
import Pkg.Git qualified as Git
import Relude hiding (Reader)
import Relude.Extra.Bifunctor (bimapF)
import System.Config (AuthContext)
import System.IO (hClose)
import System.IO.Temp (withSystemTempFile)
import System.Logging (logAttention)
import Text.Casing (fromAny, toKebab)
import "base64" Data.ByteString.Base64 qualified as B64
import "crypton-x509" Data.X509 (PrivKey (..))
import "crypton-x509-store" Data.X509.File (readKeyFile)


type GitHubSyncId = UUIDId "github_sync"


type GitHubCredentialId = UUIDId "github_credential"


type RepositoryId = UUIDId "repository"


-- | A project connection retained independently of its enabled capabilities.
data Repository = Repository
  { id :: RepositoryId
  , projectId :: ProjectId
  , host :: Git.GitHost
  , apiBase :: Maybe Text
  , owner :: Text
  , repo :: Text
  , createdAt :: UTCTime
  , credentialId :: Maybe GitHubCredentialId
  , sourceEnabled :: Bool
  , private :: Maybe Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData, ToRow)
  deriving (Entity) via (GenericEntity '[Schema "projects", TableName "repositories", PrimaryKey "id", FieldModifiers '[CamelToSnake]] Repository)


data AnalysisSuggestions = AnalysisSuggestions {services :: [Text], matchedServices :: [Text], branch :: Text}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAES.Snake AnalysisSuggestions
  deriving (HI.DecodeValue, HI.EncodeValue) via HI.AsJsonb AnalysisSuggestions


data RepositoryAnalysis = RepositoryAnalysis {suggestions :: Maybe AnalysisSuggestions, analyzedAt :: UTCTime, error :: Maybe Text}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | The observed services a repository builds: its own name, or its name plus a component
-- (`talstack-web`, `talstack_api`). Exact-name matching alone left a repository's other
-- services unlinked, so their errors and pull requests got no source context.
--
-- >>> repositoryServices "talstack" ["talstack", "talstack-web", "Talstack_API", "talstack.worker", "talstacker", "web-talstack", "other"]
-- ["talstack","talstack-web","Talstack_API","talstack.worker"]
repositoryServices :: Text -> [Text] -> [Text]
repositoryServices repo = filter $ maybe False ((`elem` ["", "-", "_", "."]) . T.take 1) . T.stripPrefix (T.toLower repo) . T.toLower


getRepositoryAnalysis :: DB es => ProjectId -> RepositoryId -> Eff es (Maybe RepositoryAnalysis)
getRepositoryAnalysis pid rid =
  Hasql.interpOne
    [HI.sql| SELECT CASE WHEN jsonb_typeof(a.suggestions) = 'object' THEN a.suggestions END, a.analyzed_at, a.error
  FROM projects.repository_analysis a JOIN projects.repositories r ON r.id = a.repository_id WHERE r.project_id = #{pid} AND r.id = #{rid} |]


getRepositories :: DB es => ProjectId -> Eff es [Repository]
getRepositories pid = Hasql.interp (selectFrom @Repository <> [HI.sql| WHERE project_id = #{pid} ORDER BY owner, repo, host, api_base |])


getRepository :: DB es => ProjectId -> RepositoryId -> Eff es (Maybe Repository)
getRepository pid rid = Hasql.interp (selectFrom @Repository <> [HI.sql| WHERE project_id = #{pid} AND id = #{rid} |])


connectRepository :: DB es => ProjectId -> GitHubCredentialId -> Git.GitRepo -> Eff es (Maybe Repository)
connectRepository pid cid repository =
  let (owner, repo) = Git.splitFullName repository.fullName
   in Hasql.interp
        [HI.sql| INSERT INTO projects.repositories (project_id, host, api_base, owner, repo, credential_id, private)
                 SELECT project_id, host, api_base, projects.git_identity_name(host, #{owner}), projects.git_identity_name(host, #{repo}), id, #{repository.private} FROM projects.git_credentials
                 WHERE project_id = #{pid} AND id = #{cid}
                 ON CONFLICT (project_id, host, api_base, owner, repo) DO UPDATE SET credential_id = EXCLUDED.credential_id, private = EXCLUDED.private
                 RETURNING ^{columnsAs @Repository "repositories"} |]


data RemovalError = ConnectionMissing | SyncRunning
  deriving stock (Eq, Show)


removeRepository :: (DB es, Time :> es) => ProjectId -> RepositoryId -> Eff es (Either RemovalError ())
removeRepository pid rid = do
  now <- Time.currentTime
  Hasql.transaction TxS.ReadCommitted TxS.Write $ runExceptT do
    found <- lift $ Hasql.queryTx @(Maybe Repository) (selectFrom @Repository <> [HI.sql| WHERE project_id = #{pid} AND id = #{rid} FOR UPDATE |])
    repository <- hoistEither $ maybeToRight ConnectionMissing found
    sync <- lift $ Hasql.queryTx @(Maybe (HI.OneColumn GitHubSyncId)) [HI.sql| SELECT id FROM projects.git_sync WHERE project_id = #{pid} AND host = #{repository.host} AND api_base IS NOT DISTINCT FROM #{repository.apiBase} AND owner = #{repository.owner} AND repo = #{repository.repo} FOR UPDATE |]
    for_ sync \(HI.OneColumn sid) -> ExceptT $ deleteSync sid now
    lift do
      -- Reviews stop with the code mappings deleted below. The settings go too, so reconnecting
      -- starts on the defaults: a "when asked" row left here kept a reconnected repository's
      -- automatic reviews off with nothing on the page saying why.
      when (repository.host == Git.GitHub && isNothing repository.apiBase)
        $ Hasql.executeTx [HI.sql| DELETE FROM projects.pr_review_settings WHERE project_id = #{pid} AND owner = lower(#{repository.owner}) AND repo = lower(#{repository.repo}) |]
      Hasql.executeTx
        [HI.sql| DELETE FROM projects.code_mappings m USING projects.git_credentials c
          WHERE m.project_id = #{pid} AND m.credential_id = c.id AND c.project_id = m.project_id
            AND m.owner = #{repository.owner} AND m.repo = #{repository.repo}
            AND c.host = #{repository.host} AND c.api_base IS NOT DISTINCT FROM #{repository.apiBase} |]
      Hasql.executeTx [HI.sql| DELETE FROM projects.repositories WHERE project_id = #{pid} AND id = #{rid} |]


-- | A token connection gets its own webhook secret; App deliveries are verified with the configured one.
enableRepositoryDashboardSync :: DB es => ProjectId -> RepositoryId -> GitHubCredentialId -> Text -> Text -> Eff es (Maybe GitHubSync)
enableRepositoryDashboardSync pid rid cid branch prefix =
  Hasql.interp
    [HI.sql| WITH connected AS (
               UPDATE projects.repositories r SET credential_id = c.id
               FROM projects.git_credentials c
               WHERE r.project_id = #{pid} AND r.id = #{rid} AND c.project_id = r.project_id AND c.id = #{cid}
                 AND c.host = r.host AND c.api_base IS NOT DISTINCT FROM r.api_base
               RETURNING r.*
             )
             INSERT INTO projects.git_sync (project_id, host, api_base, owner, repo, branch, installation_id, access_token, webhook_secret, path_prefix)
             SELECT r.project_id, r.host, r.api_base, r.owner, r.repo, #{branch}, c.installation_id, c.access_token, CASE WHEN c.installation_id IS NULL THEN gen_random_uuid()::text END, #{prefix}
             FROM connected r JOIN projects.git_credentials c ON c.id = r.credential_id
             ON CONFLICT (project_id, host, api_base, owner, repo) DO NOTHING
             RETURNING ^{columnsAs @GitHubSync "git_sync"} |]


-- | Dashboard file configuration for one repository.
--
-- Field order matches @projects.git_sync@: positional decoding includes columns
-- appended by migrations.
data GitHubSync = GitHubSync
  { id :: GitHubSyncId
  , projectId :: ProjectId
  , owner :: Text
  , repo :: Text
  , branch :: Text
  , accessToken :: Maybe Text -- Encrypted token
  , installationId :: Maybe Int64 -- GitHub App installation ID; GitHub only
  , pathPrefix :: Text -- Directory prefix for dashboards (default: "")
  , webhookSecret :: Maybe Text
  , lastRevision :: Maybe Text
  -- ^ Head commit at the last pull. Not a tree sha: GitLab and Bitbucket have no such thing,
  -- and a commit id answers the only question this was ever asked — has anything changed?
  , syncEnabled :: Bool
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  , host :: Git.GitHost
  , apiBase :: Maybe Text
  -- ^ Already-normalised API base for a self-hosted install; 'Nothing' is the host's SaaS.
  , announcedRevision :: Maybe Text
  -- ^ The head a push webhook announced, held until a fetch actually returns it. Without it
  -- a fetch that answers with a stale head is indistinguishable from one that answers "no
  -- change", and the push is dropped rather than retried. See 0139.
  , announcedAt :: Maybe UTCTime
  -- ^ When that announcement arrived, so the retry it licenses cannot run forever against a
  -- sha a force-push has since made unfetchable.
  , lastError :: Maybe SyncFailure
  , lastSyncedAt :: Maybe UTCTime
  , exportBranch :: Text
  , pullRequestNumber :: Maybe Int64
  , exportPaused :: Bool
  , lastExportHash :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData, ToRow)
  deriving (Entity) via (GenericEntity '[Schema "projects", TableName "git_sync", PrimaryKey "id", FieldModifiers '[CamelToSnake]] GitHubSync)


instance Default GitHubSync where
  def = GitHubSync (UUIDId UUID.nil) (UUIDId UUID.nil) "" "" "main" Nothing Nothing "" Nothing Nothing True epoch epoch Git.GitHub Nothing Nothing Nothing Nothing Nothing "monoscope-dashboards" Nothing False Nothing
    where
      epoch = posixSecondsToUTCTime 0


-- $setup
-- >>> import Data.Aeson qualified as AE
-- >>> import Data.UUID qualified as UUID
-- >>> import Pkg.DeriveUtils (UUIDId(..))


-- | Stored as aeson's default tagged encoding; renaming a constructor needs a migration that rewrites @tag@.
--
-- >>> AE.eitherDecode @SyncOperation "{\"tag\":\"ImportDashboards\"}"
-- Right ImportDashboards
-- >>> AE.encode ImportDashboards
-- "{\"tag\":\"ImportDashboards\"}"
-- >>> AE.eitherDecode @SyncOperation "{\"tag\":\"ExportDashboard\",\"contents\":\"00000000-0000-0000-0000-000000000000\"}" == Right (ExportDashboard (UUIDId UUID.nil))
-- True
-- >>> AE.eitherDecode @SyncOperation "{\"tag\":\"ExportDashboards\"}"
-- Right ExportDashboards
-- >>> traverse (AE.eitherDecode @SyncOperation . AE.encode) ([ImportDashboards, ExportDashboard (UUIDId UUID.nil), ExportDashboards] :: [SyncOperation]) == Right [ImportDashboards, ExportDashboard (UUIDId UUID.nil), ExportDashboards]
-- True
-- >>> isLeft $ AE.eitherDecode @SyncOperation "{\"tag\":\"Unknown\"}"
-- True
data SyncOperation = ImportDashboards | ExportDashboard DashboardId | ExportDashboards
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON, NFData)
  deriving (FromField, HI.DecodeValue, HI.EncodeValue, ToField) via Aeson SyncOperation


data SyncFailure = SyncFailure {operation :: SyncOperation, message :: Text}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON, NFData)
  deriving (FromField, HI.DecodeValue, HI.EncodeValue, ToField) via Aeson SyncFailure


data SyncAction
  = SyncCreate {path :: Text, sha :: Text}
  | SyncUpdate {path :: Text, sha :: Text, resourceId :: DashboardId}
  | SyncDelete {path :: Text, resourceId :: DashboardId}
  | SyncRename {path :: Text, sha :: Text, resourceId :: DashboardId} -- File moved/renamed, same content
  | SyncConflict {path :: Text, resourceId :: DashboardId}
  deriving stock (Generic, Show)


-- Token encryption helpers
encryptToken :: UUIDEff.UUIDEff :> es => ByteString -> Text -> Eff es Text
encryptToken encKey token = encryptSecret encKey (encodeUtf8 token) >>= either throwIO pure


-- | Decrypt an access token. Returns Left with error description if decryption fails.
-- SECURITY: Never falls back to plaintext - callers must handle Left appropriately. Pre-v1
-- ciphertexts are re-sealed at startup ('Models.Projects.ProjectApiKeys.retireLegacyCtr').
decryptToken :: ByteString -> Text -> Either Text Text
decryptToken encKey = bimap show decodeUtf8 . decryptSecret encKey


-- | Decrypt a row's stored PAT in place. A row with no token is a GitHub App installation
-- and comes back unchanged. Generic over the row so a sync and a credential — which hold
-- the token for the same reason — do not each need their own copy of this.
-- @field'@ rather than the @#accessToken@ label: the label's instance cannot be discharged
-- against a row type that is still a variable here.
decryptAccessToken :: GL.HasField' "accessToken" a (Maybe Text) => ByteString -> a -> Either Text a
decryptAccessToken encKey row = case row ^. GL.field' @"accessToken" of
  Nothing -> Right row
  Just token -> decryptToken encKey token <&> \plain -> row & GL.field' @"accessToken" ?~ plain


-- | Drop a row whose PAT would not decrypt, rather than returning it with the ciphertext
-- still in place — that ciphertext would be sent to GitHub as a password.
decryptedOr :: Log :> es => Text -> ProjectId -> Either Text a -> Eff es (Maybe a)
decryptedOr what pid = either (\err -> logAttention ("GitHub " <> what <> " token decryption failed") (pid, err) $> Nothing) (pure . Just)


-- | How to authenticate against an account. The App installation covers every repo in the
-- account, which is why this is separable from 'RepoRef' at all.
--
-- Two constructors rather than two nullable fields: the rows these come from are
-- @CHECK (installation_id IS NOT NULL OR access_token IS NOT NULL)@, so "neither" cannot
-- reach us and a token function should not have an arm claiming it can. The App wins over a
-- PAT when a row somehow carries both, and 'mkGitCreds' is the one place that decides so.
data GitCreds = AppInstallation Int64 | PersonalToken Text
  deriving stock (Eq, Generic, Show)


-- | Parse the two nullable auth columns into the two states they actually denote.
--
-- >>> mkGitCreds (Just 42) (Just "ghp_x")
-- Just (AppInstallation 42)
-- >>> mkGitCreds Nothing (Just "ghp_x")
-- Just (PersonalToken "ghp_x")
-- >>> mkGitCreds Nothing Nothing
-- Nothing
mkGitCreds :: Maybe Int64 -> Maybe Text -> Maybe GitCreds
mkGitCreds instId token = AppInstallation <$> instId <|> PersonalToken <$> token


syncRepoRef :: GitHubSync -> Git.RepoRef
syncRepoRef s = Git.RepoRef s.owner s.repo s.branch


syncCreds :: GitHubSync -> Maybe GitCreds
syncCreds s = mkGitCreds s.installationId s.accessToken


-- | Turn a row plus a resolved token into something that can be talked to.
--
-- The token is resolved separately — for GitHub it may be minted from an App installation,
-- which is an HTTP round trip — so this stays pure and total: given the token, either the row
-- describes a reachable host or it says why not.
syncConn :: Manager -> GitHubSync -> Text -> Either Git.GitConnError Git.GitConn
syncConn mgr s = Git.mkGitConn mgr s.host s.apiBase


credentialConn :: Manager -> GitHubCredential -> Text -> Either Git.GitConnError Git.GitConn
credentialConn mgr c = Git.mkGitConn mgr c.host c.apiBase


-- | A grant to read an account's repositories, held per project.
--
-- A sync row configures dashboard files in one repository; an account grant can supply
-- source access for several service repositories.
data GitHubCredential = GitHubCredential
  { id :: GitHubCredentialId
  , projectId :: ProjectId
  , account :: Text
  -- ^ The org, group, workspace or user the grant covers. Only unique within a host.
  , installationId :: Maybe Int64
  -- ^ GitHub App installation. No other host has an equivalent, and 0125's CHECK constraint
  -- refuses one on a non-GitHub row.
  , accessToken :: Maybe Text
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  , host :: Git.GitHost
  , apiBase :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData, ToRow)
  deriving (Entity) via (GenericEntity '[Schema "projects", TableName "git_credentials", PrimaryKey "id", FieldModifiers '[CamelToSnake]] GitHubCredential)


credentialCreds :: GitHubCredential -> Maybe GitCreds
credentialCreds c = mkGitCreds c.installationId c.accessToken


-- | A project's grants, most recently granted first.
getGitHubCredentials :: DB es => ProjectId -> Eff es [GitHubCredential]
getGitHubCredentials pid = Hasql.interp (selectFrom @GitHubCredential <> [HI.sql| WHERE project_id = #{pid} ORDER BY created_at DESC |])


-- | App installations the user's other projects already use, as (account, installation), for a project that
-- lacks them. GitHub's install page never returns from an account that already has the App.
reusableInstallations :: DB es => UserId -> ProjectId -> Eff es [(Text, Int64)]
reusableInstallations uid pid =
  Hasql.interp
    [HI.sql| SELECT DISTINCT ON (c.installation_id) c.account, c.installation_id
             FROM projects.git_credentials c JOIN projects.project_members m ON m.project_id = c.project_id
             WHERE m.user_id = #{uid} AND m.active AND m.deleted_at IS NULL
               AND c.host = #{Git.GitHub} AND c.api_base IS NULL AND c.installation_id IS NOT NULL
               AND NOT EXISTS (SELECT 1 FROM projects.git_credentials own WHERE own.project_id = #{pid} AND own.installation_id = c.installation_id)
             ORDER BY c.installation_id, c.created_at DESC |]


data GitHubConnection = NoInstallation | Installed GitHubCredentialId | Linked
  deriving stock (Eq, Show)


githubConnection :: DB es => ProjectId -> Eff es GitHubConnection
githubConnection pid = do
  account <-
    Hasql.interpOne
      [HI.sql| SELECT c.id, EXISTS (SELECT 1 FROM projects.repositories r WHERE r.project_id = c.project_id AND r.credential_id = c.id) AS linked
             FROM projects.git_credentials c WHERE c.project_id = #{pid} AND c.installation_id IS NOT NULL
             ORDER BY linked DESC, c.created_at DESC LIMIT 1 |]
  pure case account of
    Nothing -> NoInstallation
    Just (cid, False) -> Installed cid
    Just (_, True) -> Linked


-- | One credential, with its PAT decrypted.
getGitHubCredential :: (DB es, Log :> es) => ByteString -> ProjectId -> GitHubCredentialId -> Eff es (Maybe GitHubCredential)
getGitHubCredential encKey pid cid =
  Hasql.interp (selectFrom @GitHubCredential <> [HI.sql| WHERE project_id = #{pid} AND id = #{cid} |])
    >>= maybe (pure Nothing) (decryptedOr "credential" pid . decryptAccessToken encKey)


-- | Record a grant for an account on a host, or update the one already held for it. Idempotent
-- because the same installation arriving twice is the same grant, not a second one.
--
-- Keyed on project, host, server origin and account.
upsertGitHubCredential :: (DB es, UUIDEff.UUIDEff :> es) => ByteString -> ProjectId -> Git.GitHost -> Maybe Text -> Text -> Maybe Int64 -> Maybe Text -> Eff es (Maybe GitHubCredential)
upsertGitHubCredential encKey pid host apiBase account instId token = do
  encrypted <- traverse (encryptToken encKey) token
  Hasql.interp
    [HI.sql| INSERT INTO projects.git_credentials (project_id, host, api_base, account, installation_id, access_token)
             VALUES (#{pid}, #{host}, #{apiBase}, projects.git_identity_name(#{host}, #{account}), #{instId}, #{encrypted})
             ON CONFLICT (project_id, host, api_base, account)
             DO UPDATE SET installation_id = EXCLUDED.installation_id, access_token = COALESCE(EXCLUDED.access_token, projects.git_credentials.access_token), updated_at = now()
             RETURNING id, project_id, account, installation_id, access_token, created_at, updated_at, host, api_base |]


-- | Create a token grant or replace the exact grant the editor inspected.
saveTokenCredential :: (DB es, UUIDEff.UUIDEff :> es) => ByteString -> ProjectId -> Git.GitHost -> Maybe Text -> Text -> Text -> Maybe GitHubCredential -> Eff es (Maybe GitHubCredential)
saveTokenCredential encKey pid host origin account token observedM = do
  encrypted <- encryptToken encKey token
  case observedM of
    Nothing ->
      Hasql.interp
        [HI.sql| INSERT INTO projects.git_credentials (project_id, host, api_base, account, access_token)
               VALUES (#{pid}, #{host}, #{origin}, projects.git_identity_name(#{host}, #{account}), #{encrypted})
               ON CONFLICT (project_id, host, api_base, account) DO NOTHING
               RETURNING id, project_id, account, installation_id, access_token, created_at, updated_at, host, api_base |]
    Just observed ->
      Hasql.interp
        [HI.sql| UPDATE projects.git_credentials SET access_token = #{encrypted}, updated_at = now()
               WHERE project_id = #{pid} AND id = #{observed.id} AND host = #{host} AND api_base IS NOT DISTINCT FROM #{origin} AND account = projects.git_identity_name(host, #{account})
                 AND installation_id IS NULL AND updated_at = #{observed.updatedAt} AND access_token IS NOT DISTINCT FROM #{observed.accessToken}
               RETURNING id, project_id, account, installation_id, access_token, created_at, updated_at, host, api_base |]


-- DB Operations
getGitSyncs :: DB es => ProjectId -> Eff es [GitHubSync]
getGitSyncs pid = Hasql.interp (selectFrom @GitHubSync <> [HI.sql| WHERE project_id = #{pid} ORDER BY created_at, id |])


getGitSyncById :: DB es => ProjectId -> GitHubSyncId -> Eff es (Maybe GitHubSync)
getGitSyncById pid sid = Hasql.interp (selectFrom @GitHubSync <> [HI.sql| WHERE project_id = #{pid} AND id = #{sid} |])


getGitSyncsDecrypted :: (DB es, Log :> es) => ByteString -> ProjectId -> Eff es [GitHubSync]
getGitSyncsDecrypted encKey pid = getGitSyncs pid >>= fmap catMaybes . traverse (\sync -> decryptSync encKey (maybe ImportDashboards (.operation) sync.lastError) sync)


getGitSyncByIdDecrypted :: (DB es, Log :> es) => ByteString -> ProjectId -> GitHubSyncId -> SyncOperation -> Eff es (Maybe GitHubSync)
getGitSyncByIdDecrypted encKey pid sid operation = getGitSyncById pid sid >>= maybe (pure Nothing) (decryptSync encKey operation)


decryptSync :: (DB es, Log :> es) => ByteString -> SyncOperation -> GitHubSync -> Eff es (Maybe GitHubSync)
decryptSync encKey operation sync = case decryptAccessToken encKey sync of
  Left err -> recordSyncError sync.id operation ("Reconnect this repository: " <> err) >> decryptedOr "sync" sync.projectId (Left err)
  Right plain -> pure $ Just plain


-- | The sync row a webhook delivery is about.
--
-- Keyed on the host as well as the name: two hosts can both have an @acme/config@, and
-- resolving without the host would let a push to one trigger a sync of the other.
getGitSyncsByRepo :: DB es => Git.GitHost -> Text -> Text -> Eff es [GitHubSync]
getGitSyncsByRepo host owner repo = Hasql.interp (selectFrom @GitHubSync <> [HI.sql| WHERE host = #{host} AND lower(owner) = lower(#{owner}) AND lower(repo) = lower(#{repo}) |])


-- | Split the two auth states back into the two nullable columns that denote them. The sum
-- type is what makes the row's @installation_id IS NOT NULL OR access_token IS NOT NULL@
-- check hold by construction rather than by every caller remembering to fill one in.
credColumns :: UUIDEff.UUIDEff :> es => ByteString -> GitCreds -> Eff es (Maybe Int64, Maybe Text)
credColumns encKey = \case
  AppInstallation i -> pure (Just i, Nothing)
  PersonalToken t -> (Nothing,) . Just <$> encryptToken encKey t


-- | Insert a sync config, authenticated either by a GitHub App installation or by a token the
-- user created — the only option on every host except GitHub, and still available there.
insertGitHubSync :: (DB es, UUIDEff.UUIDEff :> es) => ByteString -> ProjectId -> Git.GitHost -> Maybe Text -> Text -> Text -> Text -> GitCreds -> Maybe Text -> Text -> Eff es (Maybe GitHubSync)
insertGitHubSync encKey pid host apiBase ownerVal repoVal branchVal creds webhookSecretVal prefix = do
  (instM, tokenM) <- credColumns encKey creds
  Hasql.interp
    [HI.sql| WITH registered AS (
               INSERT INTO projects.repositories (project_id, host, api_base, owner, repo)
               VALUES (#{pid}, #{host}, #{apiBase}, projects.git_identity_name(#{host}, #{ownerVal}), projects.git_identity_name(#{host}, #{repoVal}))
               ON CONFLICT (project_id, host, api_base, owner, repo) DO NOTHING
             )
             INSERT INTO projects.git_sync (project_id, host, api_base, owner, repo, branch, installation_id, access_token, webhook_secret, path_prefix)
             VALUES (#{pid}, #{host}, #{apiBase}, projects.git_identity_name(#{host}, #{ownerVal}), projects.git_identity_name(#{host}, #{repoVal}), #{branchVal}, #{instM}, #{tokenM}, #{webhookSecretVal}, #{prefix}) RETURNING ^{columnsAs @GitHubSync "git_sync"} |]


-- | Re-point a sync row at a repository. 'Nothing' keeps what is stored: a form that left the
-- token box empty must not blank the credential, and the App path has no folder field to send.
-- Saving always re-enables sync, matching the column default a fresh connection gets.
updateGitHubSync :: (DB es, Time :> es, UUIDEff.UUIDEff :> es) => ByteString -> GitHubSyncId -> Text -> Text -> Text -> Maybe Text -> Maybe Text -> Eff es (Maybe GitHubSync)
updateGitHubSync encKey sid ownerVal repoVal branchVal tokenM prefixM = do
  encrypted <- traverse (encryptToken encKey) tokenM
  now <- Time.currentTime
  Hasql.interp
    [HI.sql| WITH registered AS (
               INSERT INTO projects.repositories (project_id, host, api_base, owner, repo)
               SELECT project_id, host, api_base, projects.git_identity_name(host, #{ownerVal}), projects.git_identity_name(host, #{repoVal}) FROM projects.git_sync WHERE id = #{sid}
               ON CONFLICT (project_id, host, api_base, owner, repo) DO NOTHING
             ), moved AS (
               UPDATE projects.repository_resources r
               SET file_path = CASE WHEN #{prefixM} = '' THEN '' ELSE #{prefixM} || '/' END ||
                   substring(r.file_path FROM length(CASE WHEN s.path_prefix = '' THEN '' ELSE s.path_prefix || '/' END) + 1),
                   merged_definition = NULL, local_baseline = NULL, remote_definition = NULL, conflicted = false
               FROM projects.git_sync s WHERE r.sync_id = s.id AND s.id = #{sid}
                 AND #{prefixM}::text IS NOT NULL AND s.path_prefix <> #{prefixM}
             )
             UPDATE projects.git_sync
             SET owner = projects.git_identity_name(host, #{ownerVal}), repo = projects.git_identity_name(host, #{repoVal}), branch = #{branchVal}, sync_enabled = true, updated_at = #{now}
               , access_token = COALESCE(#{encrypted}, access_token)
               , path_prefix = COALESCE(#{prefixM}, path_prefix)
             WHERE id = #{sid} RETURNING ^{columnsAs @GitHubSync "git_sync"} |]


-- | Record a pull, and retire the announcement it satisfied.
--
-- Clearing the announcement only when it matches what was actually fetched is what stops a
-- stale read from looking like a completed sync: if the host answered with an older head, the
-- announcement survives and the next attempt still knows something is outstanding.
recordImportSuccess :: (DB es, Time :> es) => GitHubSyncId -> Text -> Eff es Int64
recordImportSuccess sid rev = do
  now <- Time.currentTime
  Hasql.interpExecute
    [HI.sql| UPDATE projects.git_sync
             SET last_revision = #{rev}
               , last_error = CASE WHEN last_error->'operation' = #{ImportDashboards} THEN NULL ELSE last_error END, last_synced_at = #{now}
               , announced_revision = CASE WHEN announced_revision = #{rev} THEN NULL ELSE announced_revision END
               , announced_at = CASE WHEN announced_revision = #{rev} THEN NULL ELSE announced_at END
               , updated_at = #{now}
             WHERE id = #{sid} |]


-- | Note the head a push delivery announced, before the job that will chase it is queued.
--
-- Written by the webhook rather than carried in the job payload so that existing queued jobs
-- keep decoding, and so a delivery that arrives while a job is already running still leaves a
-- record that something newer exists.
setAnnouncedRevision :: (DB es, Time :> es) => GitHubSyncId -> Text -> Eff es Int64
setAnnouncedRevision sid rev = do
  now <- Time.currentTime
  Hasql.interpExecute [HI.sql| UPDATE projects.git_sync SET announced_revision = #{rev}, announced_at = #{now} WHERE id = #{sid} |]


-- | Give up chasing an announcement, after 'announcedAt' has aged out.
clearAnnouncedRevision :: DB es => GitHubSyncId -> Eff es Int64
clearAnnouncedRevision sid =
  Hasql.interpExecute [HI.sql| UPDATE projects.git_sync SET announced_revision = NULL, announced_at = NULL WHERE id = #{sid} |]


pauseGitSync :: (DB es, Time :> es) => ProjectId -> GitHubSyncId -> Eff es (Maybe GitHubSync)
pauseGitSync pid sid = do
  now <- Time.currentTime
  Hasql.interp [HI.sql| UPDATE projects.git_sync SET sync_enabled = false, updated_at = #{now} WHERE project_id = #{pid} AND id = #{sid} RETURNING ^{columnsAs @GitHubSync "git_sync"} |]


deleteGitHubSync :: (DB es, Time :> es) => GitHubSyncId -> Eff es (Either RemovalError ())
deleteGitHubSync sid = do
  now <- Time.currentTime
  Hasql.transaction TxS.ReadCommitted TxS.Write $ deleteSync sid now


deleteSync :: GitHubSyncId -> UTCTime -> Tx.Transaction (Either RemovalError ())
deleteSync sid now = runExceptT do
  sync <- lift $ Hasql.queryTx @(Maybe (HI.OneColumn GitHubSyncId)) [HI.sql| SELECT id FROM projects.git_sync WHERE id = #{sid} FOR UPDATE |]
  _ <- hoistEither $ maybeToRight ConnectionMissing sync
  HI.OneColumn busy <- lift $ Hasql.oneTx [HI.sql| SELECT EXISTS (SELECT 1 FROM projects.repository_sync_leases WHERE sync_id = #{sid} AND expires_at > #{now}) |]
  when busy $ hoistEither $ Left SyncRunning
  lift do
    Hasql.executeTx [HI.sql| UPDATE projects.dashboards SET git_sync_id = NULL, file_path = NULL, file_sha = NULL WHERE git_sync_id = #{sid} |]
    Hasql.executeTx [HI.sql| DELETE FROM projects.git_sync WHERE id = #{sid} |]


recordSyncError :: DB es => GitHubSyncId -> SyncOperation -> Text -> Eff es Int64
recordSyncError sid operation message =
  let failure = SyncFailure operation message
   in Hasql.interpExecute [HI.sql| UPDATE projects.git_sync SET last_error = #{failure} WHERE id = #{sid} |]


-- | Clear only the successful operation's failure; retain unrelated failures and the pull cursor.
recordSyncSuccess :: (DB es, Time :> es) => GitHubSyncId -> SyncOperation -> Eff es Int64
recordSyncSuccess sid operation = do
  now <- Time.currentTime
  Hasql.interpExecute
    [HI.sql| UPDATE projects.git_sync SET last_synced_at = #{now}, updated_at = #{now},
    last_error = CASE WHEN last_error->'operation' = #{operation} THEN NULL ELSE last_error END WHERE id = #{sid} |]


-- | Only a successful claim can construct the capability used to release a lease.
newtype SyncLease = SyncLease (GitHubSyncId, UUID.UUID)
  deriving stock (Eq, Show)


claimSyncLease :: (DB es, Time :> es, UUIDEff.UUIDEff :> es) => GitHubSyncId -> Eff es (Maybe SyncLease)
claimSyncLease sid = do
  now <- Time.currentTime
  owner <- UUIDEff.genUUID
  fmap SyncLease
    <$> Hasql.interp
      [HI.sql| WITH sync AS (SELECT id FROM projects.git_sync WHERE id = #{sid} FOR UPDATE)
    INSERT INTO projects.repository_sync_leases (sync_id, owner, expires_at)
    SELECT id, #{owner}, #{now}::timestamptz + interval '3 minutes' FROM sync
    ON CONFLICT (sync_id) DO UPDATE SET owner = EXCLUDED.owner, expires_at = EXCLUDED.expires_at
    WHERE projects.repository_sync_leases.expires_at <= #{now}
    RETURNING sync_id, owner |]


releaseSyncLease :: DB es => SyncLease -> Eff es ()
releaseSyncLease (SyncLease (sid, owner)) =
  Hasql.interpExecute_ [HI.sql| DELETE FROM projects.repository_sync_leases WHERE sync_id = #{sid} AND owner = #{owner} |]


getRepositoryDashboardState :: DB es => ProjectId -> GitHubSyncId -> Eff es (M.Map Text (DashboardId, Maybe Text))
getRepositoryDashboardState pid sid =
  M.fromList
    . map (\(did, path, sha) -> (path, (did, sha)))
    <$> Hasql.interp [HI.sql| SELECT id, file_path, file_sha FROM projects.dashboards WHERE project_id = #{pid} AND git_sync_id = #{sid} AND file_path IS NOT NULL |]


data DashboardRepositoryError = DashboardMissing | RepositoryMissing | OwnedByRepository GitHubSyncId | FileOwnedByDashboard DashboardId | BuiltInReadOnly
  deriving stock (Eq, Show)


-- | Linking hands every later write to git, so a built-in read-only dashboard is refused here;
-- a linked one comes back with its write proof.
assignDashboardRepository :: (DB es, IOE :> es, Reader AuthContext :> es) => ProjectId -> DashboardId -> GitHubSyncId -> Eff es (Either DashboardRepositoryError Editable)
assignDashboardRepository pid did sid =
  askTemplates >>= \templates -> Hasql.transaction TxS.ReadCommitted TxS.Write do
    repositories <- Hasql.queryTx @[GitHubSync] (selectFrom @GitHubSync <> [HI.sql| WHERE project_id = #{pid} AND id = #{sid} FOR UPDATE |])
    dashboards <- Hasql.queryTx @[Dashboards.DashboardVM] (selectFrom @Dashboards.DashboardVM <> [HI.sql| WHERE project_id = #{pid} AND id = #{did} FOR UPDATE |])
    case (listToMaybe repositories, listToMaybe dashboards) of
      (Nothing, _) -> pure $ Left RepositoryMissing
      (_, Nothing) -> pure $ Left DashboardMissing
      (Just sync, Just dash) -> whenRight (Left BuiltInReadOnly) (editableIn templates dash) (link sync dash)
  where
    link sync dash ed = case dash.gitSyncId of
      Just other | other /= sid -> pure $ Left $ OwnedByRepository other
      _ -> do
        let rawPath = fromMaybe (titleToFilePath dash.title) dash.filePath
            path = fromMaybe rawPath $ T.stripPrefix (getDashboardsPath sync) rawPath <|> T.stripPrefix "dashboards/" rawPath
        conflicts <- Hasql.queryTx @[HI.OneColumn DashboardId] [HI.sql| SELECT id FROM projects.dashboards WHERE git_sync_id = #{sid} AND file_path = #{path} AND id <> #{did} LIMIT 1 |]
        case conflicts of
          HI.OneColumn other : _ -> pure $ Left $ FileOwnedByDashboard other
          [] -> Right ed <$ Hasql.executeTx [HI.sql| UPDATE projects.dashboards SET git_sync_id = #{sid}, file_path = #{path}, file_sha = CASE WHEN git_sync_id IS NULL THEN NULL ELSE file_sha END WHERE project_id = #{pid} AND id = #{did} |]


-- | Record dashboards' Git paths and blob shas in one statement. Rows already current are
-- left alone, so a sync that changed nothing does not bump their @updated_at@.
updateDashboardGitInfo :: (DB es, Time :> es) => [(DashboardId, Text, Text)] -> Eff es Int64
updateDashboardGitInfo [] = pure 0
updateDashboardGitInfo rows = do
  now <- Time.currentTime
  let (ids, paths, shas) = V.unzip3 $ V.fromList rows
  Hasql.interpExecute
    [HI.sql| UPDATE projects.dashboards d SET file_path = u.path, file_sha = u.sha, updated_at = #{now}
             FROM unnest(#{ids}::uuid[], #{paths}::text[], #{shas}::text[]) AS u(id, path, sha)
             WHERE d.id = u.id AND (d.file_path, d.file_sha) IS DISTINCT FROM (u.path, u.sha) |]


-- | Get the dashboards folder path including prefix
getDashboardsPath :: GitHubSync -> Text
getDashboardsPath sync
  | T.null sync.pathPrefix = "dashboards/"
  | otherwise = sync.pathPrefix <> "/dashboards/"


-- | A dashboard file we can actually plan against: a blob, under the prefix, ending in YAML,
-- /and/ carrying a content hash. An entry with no sha is one Bitbucket would not tell us about
-- (see 'Git.fetchTree'); planning on it would compare @Nothing@ to @Nothing@ and conclude
-- nothing ever changes.
isDashboardFile :: Text -> Git.TreeEntry -> Bool
isDashboardFile prefix e = e.isBlob && isJust e.sha && prefix `T.isPrefixOf` e.path && any (`T.isSuffixOf` e.path) [".yaml", ".yml"]


-- Sync Logic
buildSyncPlan :: Text -> [Git.TreeEntry] -> M.Map Text (DashboardId, Maybe Text) -> [SyncAction]
buildSyncPlan prefix entries dbState = renames <> creates <> updates <> deletes <> conflicts
  where
    gitFiles = M.fromList [(fromMaybe e.path $ T.stripPrefix prefix e.path, (e.path, sha)) | e <- entries, isDashboardFile prefix e, Just sha <- [e.sha]]
    newFiles = gitFiles `M.difference` dbState
    removedFiles = dbState `M.difference` gitFiles
    removedBySha = M.fromList [(sha, rid) | (rid, Just sha) <- M.elems removedFiles]
    -- A new file whose SHA matches a removed file is a rename, not a create+delete
    (renames, creates) =
      partitionEithers
        [maybe (Right $ SyncCreate p s) (Left . SyncRename p s) (M.lookup s removedBySha) | (p, s) <- M.elems newFiles]
    renamedIds = [rid | SyncRename _ _ rid <- renames]
    deletes = [SyncDelete p rid | (p, (rid, Just _)) <- M.toList removedFiles, rid `notElem` renamedIds]
    updates = [SyncUpdate fullPath s rid | (relPath, (fullPath, s)) <- M.toList gitFiles, Just (rid, Just oldSha) <- [M.lookup relPath dbState], s /= oldSha]

    conflicts = [SyncConflict fullPath rid | (relPath, (fullPath, _)) <- M.toList gitFiles, Just (rid, Nothing) <- [M.lookup relPath dbState]]


dashboardToYaml :: Dashboard -> ByteString
dashboardToYaml = Yaml.encode


-- | Why YAML did not become a dashboard: it did not parse, or the dashboard it describes is invalid.
data DashboardYamlError = YamlUnparseable Text | DashboardInvalid Text
  deriving stock (Eq, Show)


yamlToDashboard :: ByteString -> Either DashboardYamlError Dashboard
yamlToDashboard bytes = first (YamlUnparseable . show) (Yaml.decodeEither' bytes) >>= first DashboardInvalid . Dashboards.validateDashboard


-- | Convert dashboard title to a kebab-case file path.
--
-- Falls back to @untitled@ unless the slug has something nameable in it, which is not a
-- hypothetical: a dashboard saved with an empty title used to round-trip to a file literally
-- named @.yaml@ — a dotfile, invisible in a normal listing and meaningless in a diff.
--
-- >>> titleToFilePath "My Dashboard"
-- "my-dashboard.yaml"
--
-- >>> titleToFilePath "  Performance Stats  "
-- "performance-stats.yaml"
--
-- The invariant: whatever the title, the result names something.
--
-- >>> titleToFilePath ""
-- "untitled.yaml"
--
-- >>> titleToFilePath "   "
-- "untitled.yaml"
--
-- The guard is "contains an alphanumeric", not "is non-empty", because 'toKebab' keeps
-- punctuation rather than dropping it — a title of @!!!@ survives as @!!!@ and would have
-- produced @!!!.yaml@, which is a legal filename and a hostile one.
--
-- >>> titleToFilePath "!!!"
-- "untitled.yaml"
--
-- >>> titleToFilePath "Q3 2026"
-- "q3-2026.yaml"
titleToFilePath :: Text -> Text
titleToFilePath title = (if T.any isAlphaNum slug then slug else "untitled") <> ".yaml"
  where
    slug = toText $ toKebab $ fromAny $ toString $ T.strip title


-- | Build a Dashboard schema with title, tags, and team handles populated
buildSchemaWithMeta :: Maybe Dashboard -> Text -> [Text] -> [Text] -> Dashboard
buildSchemaWithMeta schemaM title tags teamHandles =
  fromMaybe def schemaM
    & #title
    ?~ title
      & #tags
    ?~ tags
      & #teams
    ?~ teamHandles


---------------------------------
-- GitHub App Integration

data InstallationToken = InstallationToken
  { token :: Text
  , expiresAt :: Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.CamelToSnake]] InstallationToken


-- | The token to talk to a host with: an App installation token when GitHub's App is
-- installed, else the stored token as-is.
--
-- Still lives here rather than in "Pkg.Git" because minting an installation token is the
-- GitHub App flow, which no other host has. Every host's 'PersonalToken' path is the identity
-- function, which is exactly why the abstraction downstream takes a resolved token.
githubToken :: (IOE :> es, W.HTTP :> es) => Text -> Text -> GitCreds -> Eff es (Either Text Text)
githubToken appId privateKey = \case
  AppInstallation instId -> bimapF ("Failed to get installation token: " <>) (.token) $ getInstallationToken appId privateKey instId
  PersonalToken token -> pure $ Right token


githubAppOpts :: Text -> W.Options
githubAppOpts jwt =
  W.defaults
    & W.header "Authorization"
    .~ [encodeUtf8 $ "Bearer " <> jwt]
      & W.header "Accept"
    .~ ["application/vnd.github+json"]
      & W.header "User-Agent"
    .~ ["Monoscope-App"]
      & W.header "X-GitHub-Api-Version"
    .~ ["2022-11-28"]


generateAppJWT :: Text -> Text -> IO (Either Text Text)
generateAppJWT appId privateKey = do
  now <- round <$> getPOSIXTime :: IO Int64
  let iat = now - 60
      expTime = now + 300
      payload =
        AE.encode
          $ AE.object
            [ "iat" AE..= iat
            , "exp" AE..= expTime
            , "iss" AE..= appId
            ]

  let normalizedKey = T.strip privateKey
      pemBytes = fromRight (encodeUtf8 normalizedKey) $ B64.decodeBase64Untyped (encodeUtf8 normalizedKey)
  withSystemTempFile "github-key.pem" $ \tmpPath h -> do
    BS.hPut h pemBytes
    hClose h
    readKeyFile tmpPath >>= \case
      (PrivKeyRSA rsaKey : _) ->
        bimapF (("Failed to sign JWT: " <>) . toText . show) (\(Jwt jwtBytes) -> decodeUtf8 jwtBytes)
          $ Jws.rsaEncode RS256 rsaKey (toStrict payload)
      [] -> pure $ Left "No private key found in PEM"
      _ -> pure $ Left "Unsupported key type (expected RSA)"


getInstallationToken :: (IOE :> es, W.HTTP :> es) => Text -> Text -> Int64 -> Eff es (Either Text InstallationToken)
getInstallationToken appId privateKey installationId = appRequest appId privateKey installationId "/access_tokens" \opts url -> W.postWith opts url ("" :: ByteString)


-- | The events an App installation delivers and the permissions it granted.
data Installation = Installation {events :: [Text], permissions :: Map Text Text}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON)


getInstallation :: (IOE :> es, W.HTTP :> es) => Text -> Text -> Int64 -> Eff es (Either Text Installation)
getInstallation appId privateKey installationId = appRequest appId privateKey installationId "" W.getWith


-- | What an installation lacks for pull request reviews and @\@monoscope@ asks: events it does not deliver, and write access to pull requests.
--
-- >>> installationGaps $ Installation ["pull_request", "issue_comment"] (fromList [("pull_requests", "read")])
-- ["pull_request_review","pull_request_review_comment","pull_requests: write"]
-- >>> installationGaps $ Installation ["pull_request", "issue_comment", "pull_request_review", "pull_request_review_comment"] (fromList [("pull_requests", "write")])
-- []
installationGaps :: Installation -> [Text]
installationGaps i = filter (`notElem` i.events) reviewEvents <> ["pull_requests: write" | M.lookup "pull_requests" i.permissions /= Just "write"]


-- | The GitHub webhook events pull request reviews and asks arrive by.
reviewEvents :: [Text]
reviewEvents = ["pull_request", "issue_comment", "pull_request_review", "pull_request_review_comment"]


-- | The github.com App installations a project's credentials use.
appInstallations :: [GitHubCredential] -> [Int64]
appInstallations credentials = ordNub [i | c <- credentials, c.host == Git.GitHub, isNothing c.apiBase, Just i <- [c.installationId]]


-- | A call as the App to @suffix@ under one installation.
appRequest :: (AE.FromJSON a, IOE :> es) => Text -> Text -> Int64 -> Text -> (W.Options -> String -> Eff es (W.Response LByteString)) -> Eff es (Either Text a)
appRequest appId privateKey installationId suffix call =
  liftIO (generateAppJWT appId privateKey) >>= either (pure . Left) \jwt -> do
    Git.tryHttp (call (githubAppOpts jwt) $ toString $ "https://api.github.com/app/installations/" <> show @Text installationId <> suffix)
      <&> (>>= first (\err -> "Failed to parse GitHub App response: " <> toText err) . AE.eitherDecode . (^. W.responseBody))


data InstallDest = InstallCode | InstallSync | InstallOnboarding
  deriving stock (Eq, Generic, Read, Show)
  deriving (FromField, HI.DecodeValue, HI.EncodeValue, ToField) via WrappedEnumSC 'Nothing "Install" InstallDest


data InstallationStep = InstallApp | AuthorizeApp Int64
  deriving stock (Eq, Show)


data InstallationAttempt = InstallationAttempt
  { projectId :: ProjectId
  , destination :: InstallDest
  , step :: InstallationStep
  }
  deriving stock (Eq, Show)


createInstallationAttempt :: (DB es, Time :> es, UUIDEff.UUIDEff :> es) => PersistentSessionId -> InstallationAttempt -> Eff es UUID.UUID
createInstallationAttempt session attempt = do
  nonce <- UUIDEff.genUUID
  now <- Time.currentTime
  let expires = addUTCTime 900 now
      installation = case attempt.step of InstallApp -> Nothing; AuthorizeApp iid -> Just iid
  Hasql.interpExecute_
    [HI.sql| WITH expired AS (DELETE FROM projects.github_installation_attempts WHERE expires_at <= #{now})
    INSERT INTO projects.github_installation_attempts (id, session_id, project_id, destination, installation_id, expires_at)
    VALUES (#{nonce}, #{session}, #{attempt.projectId}, #{attempt.destination}, #{installation}, #{expires}) |]
  pure nonce


-- | Consume only this browser session's unexpired state, atomically against replay.
consumeInstallationAttempt :: (DB es, Time :> es) => PersistentSessionId -> UUID.UUID -> Eff es (Maybe InstallationAttempt)
consumeInstallationAttempt session nonce = do
  now <- Time.currentTime
  row <-
    Hasql.interp @(Maybe (ProjectId, InstallDest, Maybe Int64))
      [HI.sql| DELETE FROM projects.github_installation_attempts
    WHERE id = #{nonce} AND session_id = #{session} AND expires_at > #{now}
    RETURNING project_id, destination, installation_id |]
  pure $ row <&> \(projectId, destination, iid) -> InstallationAttempt projectId destination (maybe InstallApp AuthorizeApp iid)


data InstallationError
  = InstallationConfigurationMissing
  | InstallationAuthorizationFailed
  | InstallationVerificationFailed
  | InstallationNotVisible
  | InstallationOwnershipRequired InstallationOwner
  | InstallationMembersPermissionMissing
  | InstallationAccountMissing
  | InstallationProjectMissing
  deriving stock (Eq, Show)


-- | The account an installation belongs to: only it, or an owner of that organization, may bind it.
data InstallationOwner = PersonalOwner Text | OrganizationOwner Text
  deriving stock (Eq, Show)


installationErrorMessage :: InstallationError -> Text
installationErrorMessage = \case
  InstallationConfigurationMissing -> "GITHUB_APP_ID must be the GitHub App's numeric App ID, shown at the top of the App's settings page."
  InstallationAuthorizationFailed -> "GitHub did not authorize this account. Connect the account again."
  InstallationVerificationFailed -> "Could not verify your GitHub account. Connect the account again."
  InstallationNotVisible -> "Your GitHub account cannot see this installation. Sign in to GitHub as the account or organization owner that installed the App, then connect again."
  InstallationOwnershipRequired (PersonalOwner account) -> "Only @" <> account <> " can connect this installation. Sign in to GitHub as @" <> account <> ", then connect again."
  InstallationOwnershipRequired (OrganizationOwner account) -> "Only an owner of the @" <> account <> " organization can connect this installation. Sign in to GitHub as an owner, then connect again."
  InstallationMembersPermissionMissing -> "GitHub refused to show your organization role. The GitHub App needs the Organization \"Members\" read permission, and the organization must accept that permission update under Settings → GitHub Apps."
  InstallationAccountMissing -> "GitHub returned an installation without an account."
  InstallationProjectMissing -> "This project is no longer available."


-- | GitHub's setup ID is untrusted until its user-token installation listing confirms it.
authorizeGitHubInstallation :: (DB es, UUIDEff.UUIDEff :> es, W.HTTP :> es) => ByteString -> ProjectId -> Text -> Text -> Text -> Text -> Text -> Int64 -> Eff es (Either InstallationError ())
authorizeGitHubInstallation encKey pid appId clientId secret code callback iid = runExceptT do
  expectedApp <- hoistEither $ maybeToRight InstallationConfigurationMissing $ readMaybe @Integer $ toString appId
  response <-
    ExceptT
      $ first (const InstallationAuthorizationFailed)
      <$> Git.tryHttp
        ( W.postWith
            (W.defaults & W.header "Accept" .~ ["application/json"])
            "https://github.com/login/oauth/access_token"
            (AE.object ["client_id" AE..= clientId, "client_secret" AE..= secret, "code" AE..= code, "redirect_uri" AE..= callback])
        )
  token <- hoistEither $ maybeToRight InstallationAuthorizationFailed $ response ^? W.responseBody . key "access_token" . _String
  let github opts path = ExceptT $ first (const InstallationVerificationFailed) <$> Git.tryHttp (W.getWith (opts $ githubAppOpts token) (toString $ "https://api.github.com/" <> path))
      findInstallation page = do
        entries <- toListOf (W.responseBody . key "installations" . values) <$> github Relude.id ("user/installations?per_page=100&page=" <> show @Text page)
        case find (\value -> value ^? key "id" . _Integer == Just (fromIntegral iid) && value ^? key "app_id" . _Integer == Just expectedApp) entries of
          Just entry -> pure entry
          Nothing | length entries == 100 -> findInstallation (page + 1)
          Nothing -> hoistEither $ Left InstallationNotVisible
  installation <- findInstallation (1 :: Int)
  account <- hoistEither $ maybeToRight InstallationAccountMissing $ installation ^? key "account" . key "login" . _String
  let owner = if installation ^? key "account" . key "type" . _String == Just "Organization" then OrganizationOwner account else PersonalOwner account
  owns <- case owner of
    PersonalOwner _ -> (\user -> (T.toLower <$> user ^? W.responseBody . key "login" . _String) == Just (T.toLower account)) <$> github Relude.id "user"
    OrganizationOwner _ -> do
      membership <- github (Wreq.checkResponse ?~ \_ _ -> pass) ("user/memberships/orgs/" <> account)
      -- GitHub answers 403 when the App lacks the Members permission, 404 when the user is no member.
      case membership ^. Wreq.responseStatus . Wreq.statusCode of
        200 -> pure $ (membership ^? W.responseBody . key "state" . _String, membership ^? W.responseBody . key "role" . _String) == (Just "active", Just "admin")
        403 -> hoistEither $ Left InstallationMembersPermissionMissing
        404 -> pure False
        _ -> hoistEither $ Left InstallationVerificationFailed
  unless owns $ hoistEither $ Left $ InstallationOwnershipRequired owner
  credential <- lift $ upsertGitHubCredential encKey pid Git.GitHub Nothing account (Just iid) Nothing
  hoistEither $ maybeToRight InstallationProjectMissing $ void credential


-- | GitHub's own "Repository access" screen for an installation.
--
-- An installation reaches exactly the repositories it was installed on, and nothing on our
-- side widens that — the grant belongs to GitHub, so a picker that is missing a repository
-- has to link out to the one page that can add it. The @\/settings\/@ form is canonical for
-- both personal and organisation installations; GitHub redirects org-owned ones to the org's
-- equivalent page for anyone who may edit it.
--
-- >>> installationSettingsUrl 4242
-- "https://github.com/settings/installations/4242"
installationSettingsUrl :: Int64 -> Text
installationSettingsUrl instId = "https://github.com/settings/installations/" <> show instId
