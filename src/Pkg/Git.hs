-- | Talking to a git host's REST API, in whichever dialect it speaks.
--
-- Four hosts expose the same six operations we need — read a tree, read a file, write a file,
-- list repositories, report a default branch, sign a webhook — behind four different URL
-- shapes, three different auth headers and four different webhook signatures. This module is
-- the one place that knows the differences; every caller works in terms of a 'GitConn'.
--
-- A leaf by construction: 'W.HTTP' and the deriving helpers only, no DB and no
-- @Models.Projects.Dashboards@, so it stays out of the @GitSync → Widget → LogItem@ import
-- cycle that forced "Pages.CodeContext" into its own module.
--
-- See @plans/07-git-hosts.md@.
module Pkg.Git (
  -- * Hosts
  GitHost (..),
  hostSlug,
  parseHostSlug,
  hostLabel,
  hostOriginRule,
  OriginRule (..),

  -- * Connections
  BaseUrl,
  unBaseUrl,
  Sensitive (..),
  GitConn (..),
  GitConnError (..),
  EndpointError (..),
  OriginError (..),
  gitConnErrorMessage,
  mkGitConn,
  validateOrigin,
  normalizeOrigin,
  tryHttp,
  formatHttpError,

  -- * Coordinates
  RepoRef (..),
  TreeEntry (..),
  GitRepo (..),
  splitFullName,

  -- * Operations
  fetchTree,
  fetchFile,
  pushFile,
  listRepos,
  listTokenRepos,
  fetchRepository,
  defaultBranchOf,
  fetchDefaultBranch,
  headRevision,
  computeContentSha,
  Deployment (..),
  DeploymentStatus (..),
  DeploymentState (..),
  DeploymentEvidence (..),
  DeploymentReadError (..),
  EvidencePage (..),
  DeploymentFilter (..),
  listDeployments,
  PullRequest (..),
  CommitRef (..),
  GitHubObjectId (..),
  PullRequestFile (..),
  PullRequestComment (..),
  Visibility (..),
  PullState (..),
  RepositoryPermissions (..),
  RepositoryAccess (..),
  PublicationRepository (..),
  PublicationRef (..),
  PublicationPullRequest (..),
  OpenPullRequest (..),
  githubJson,
  createIssue,
  setIssueClosed,
  PullNumber (..),
  getRepositoryAccess,
  getPublicationPullRequest,
  listOpenPullRequests,
  openPullRequestsPage,
  getPullRequest,
  getPullRequestFiles,
  filesBetween,
  descends,
  deploymentAnchor,
  BranchComparison,
  advanced,
  listPullRequestComments,
  CommentThread (..),
  CommentAuthor (..),
  publishPullRequestComment,
  CheckRun (..),
  CheckStatus (..),
  CheckConclusion (..),
  publishCheckRun,
  failedChecks,
  CommentTarget (..),
  reactToComment,
  canWrite,
  ConfigurationPullRequest (..),
  getConfigurationPullRequest,
  publishConfiguration,
  publishPullRequest,
  editPullRequest,
  PullRequestEdit (..),
  Label (..),
  addLabels,
  removeLabel,
  labelsOn,

  -- * Webhooks
  WebhookReq (..),
  isPushEvent,
  parseWebhookRepo,
  parseWebhookRevision,
  webhookTargetsBranch,
  verifyWebhook,
  WebhookRejection (..),
  webhookRejectionMessage,
) where

import Control.Lens (toListOf, (.~), (^.), (^..), (^?))
import Data.Aeson qualified as AE
import Data.Aeson.Lens (AsValue, key, values, _Bool, _Integer, _String)
import Data.Base64.Types (extractBase64)
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum)
import Data.Effectful.AgentWorkspace qualified as Workspace (revisionText)
import Data.Effectful.Wreq qualified as W
import Data.Text qualified as T
import Data.Time (UTCTime)
import Database.PostgreSQL.Simple.FromField (FromField (..))
import Database.PostgreSQL.Simple.ToField (ToField (..))
import Deriving.Aeson qualified as DAE
import Deriving.Aeson.Stock qualified as DAE
import Effectful (Eff, (:>))
import Effectful.Exception (try)
import Hasql.Interpolate qualified as HI
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), Manager, responseStatus)
import Network.HTTP.Types.Header (HeaderName)
import Network.HTTP.Types.Status (statusCode)
import Network.HTTP.Types.URI (urlEncode)
import Network.URI (URI (..), URIAuth (..), parseURI)
import Network.Wreq (FormParam (..))
import Network.Wreq qualified as Wreq
import Pkg.DeriveUtils (WrappedEnumSC (..), enumFromField, refineText)
import Relude
import Relude.Extra.Bifunctor (firstF)
import "base16-bytestring" Data.ByteString.Base16 qualified as B16

-- Relude re-exports 'Show' without its methods, so the redacting instance below has to name
-- 'showsPrec' from its defining module.
import Text.Show (showString, showsPrec)
import Web.HttpApiData (FromHttpApiData (..), ToHttpApiData (..))
import "base64" Data.ByteString.Base64 qualified as B64
import "cryptonite" Crypto.Hash (Digest, SHA1, hash)
import "cryptonite" Crypto.Hash.Algorithms (SHA256)
import "cryptonite" Crypto.MAC.HMAC qualified as HMAC
import "memory" Data.ByteArray qualified as BA


-- | Which REST dialect a connection speaks.
--
-- The DB stores the slug, not the constructor name: @show GitHub@ would snake-case to
-- @git_hub@. The derived JSON tags preserve the same lowercase spellings as
-- 'hostSlug' and 'parseHostSlug'.
--
-- >>> map AE.toJSON [GitHub, GitLab, Bitbucket, Gitea]
-- [String "github",String "gitlab",String "bitbucket",String "gitea"]
-- >>> map (AE.fromJSON @GitHost . AE.String) ["github", "gitlab", "bitbucket", "gitea"]
-- [Success GitHub,Success GitLab,Success Bitbucket,Success Gitea]
-- >>> AE.decode @GitHost "\"GitHub\"" == Nothing
-- True
data GitHost = GitHub | GitLab | Bitbucket | Gitea
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.CustomJSON '[DAE.ConstructorTagModifier '[DAE.Rename "GitHub" "github", DAE.Rename "GitLab" "gitlab", DAE.Rename "Bitbucket" "bitbucket", DAE.Rename "Gitea" "gitea"]] GitHost


-- | How the host is spelled to a human — which is exactly how it is spelled as a constructor.
--
-- >>> map hostLabel [minBound .. maxBound]
-- ["GitHub","GitLab","Bitbucket","Gitea"]
hostLabel :: GitHost -> Text
hostLabel = show


-- | The stored/wire name of a host.
--
-- Derived from the constructor, which means the doctest below is load-bearing rather than
-- decorative: these four strings are also the values in migration 0125's CHECK constraint and
-- in every @git_sync.host@ row already written, so renaming a constructor would silently
-- change what we persist. The doctest turns that into a failing build.
--
-- >>> map hostSlug [minBound .. maxBound]
-- ["github","gitlab","bitbucket","gitea"]
hostSlug :: GitHost -> Text
hostSlug = T.toLower . hostLabel


-- | The slug back to a host.
--
-- >>> map parseHostSlug ["github", "gitlab", "bitbucket", "gitea"]
-- [Just GitHub,Just GitLab,Just Bitbucket,Just Gitea]
--
-- Anything else is not a host we speak, and guessing would mean sending a token somewhere:
--
-- >>> map parseHostSlug ["git_hub", "GitHub", "sourcehut", ""]
-- [Nothing,Nothing,Nothing,Nothing]
parseHostSlug :: Text -> Maybe GitHost
parseHostSlug = inverseMap hostSlug


-- JSON derives lowercase constructor tags, matching hostSlug and the database
-- slugs. The DB codecs below retain their TEXT representation.
instance ToField GitHost where
  toField = toField . hostSlug


instance FromField GitHost where
  fromField = enumFromField identity toString (parseHostSlug . toText)


instance HI.EncodeValue GitHost where
  encodeValue = contramap hostSlug HI.encodeValue


instance HI.DecodeValue GitHost where
  decodeValue = refineText "GitHost" parseHostSlug


instance HI.DecodeRow GitHost where
  decodeRow = HI.getOneColumn <$> HI.decodeRow


instance FromHttpApiData GitHost where
  parseUrlPiece = maybeToRight "unknown git host" . parseHostSlug


instance ToHttpApiData GitHost where
  toUrlPiece = hostSlug


-- | A token that must never reach a log line, a rendered page, or a @Show@ instance.
--
-- The wrapper exists so that forgetting is impossible rather than merely discouraged:
-- 'GitConn' has no 'Show', and anything that does contain a token shows as @\<redacted\>@.
newtype Sensitive a = Sensitive {reveal :: a}
  deriving stock (Eq, Generic)


-- | >>> print (Sensitive @Text "glpat-hunter2")
-- <redacted>
instance Show (Sensitive a) where
  showsPrec _ _ = showString "<redacted>"


-- | A validated API base. The constructor is hidden: the only way to hold one is through
-- 'mkGitConn', which is where the URL and SSRF rules are applied.
newtype BaseUrl = BaseUrl Text
  deriving stock (Eq, Generic, Show)


unBaseUrl :: BaseUrl -> Text
unBaseUrl (BaseUrl t) = t


-- | Everything one API call needs: whose dialect, where it lives, and the token.
--
-- Deliberately no 'Show' — it holds a credential, and a derived instance is how credentials
-- end up in exception text.
data GitConn = GitConn
  { host :: GitHost
  , apiBase :: BaseUrl
  , token :: Sensitive Text
  , manager :: Manager
  -- ^ Every request goes through it: the tenant manager refuses internal addresses and redirects.
  }
  deriving stock (Generic)


-- | What a host does with a self-hosted origin.
data OriginRule
  = -- | SaaS default; an origin switches it to a self-hosted install at this API path.
    OriginOptional Text Text
  | -- | No SaaS: an origin is required, and the API lives at this path under it.
    OriginRequired Text
  | -- | Cloud only; an origin is a configuration error rather than an unsupported feature.
    OriginRejected Text
  deriving stock (Eq, Generic, Show)


-- | Where each host's API lives, and whether it can be moved.
--
-- >>> hostOriginRule Gitea
-- OriginRequired "/api/v1"
-- >>> hostOriginRule Bitbucket
-- OriginRejected "https://api.bitbucket.org/2.0"
hostOriginRule :: GitHost -> OriginRule
hostOriginRule = \case
  GitHub -> OriginOptional "https://api.github.com" "/api/v3" -- Enterprise Server
  GitLab -> OriginOptional "https://gitlab.com/api/v4" "/api/v4"
  Gitea -> OriginRequired "/api/v1" -- always self-hosted
  Bitbucket -> OriginRejected "https://api.bitbucket.org/2.0" -- Server is EOL; Cloud only


-- | Why a host, origin and token cannot make a connection — decided locally, before any request.
data GitConnError = TokenMissing | BadEndpoint EndpointError
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | Why a host and origin name no API base.
data EndpointError = SelfHostedOnly GitHost | CloudOnly GitHost | BadOrigin OriginError
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | Why a user-supplied origin is not a usable server address.
data OriginError = OriginMissing | OriginInsecure | OriginHasCredentials | OriginHasQuery | OriginUnparseable | OriginNoHost
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | >>> gitConnErrorMessage (BadEndpoint (SelfHostedOnly Gitea))
-- "Gitea is always self-hosted \8212 enter the URL of your server."
gitConnErrorMessage :: GitConnError -> Text
gitConnErrorMessage = \case
  TokenMissing -> "Enter an access token."
  BadEndpoint (SelfHostedOnly h) -> hostLabel h <> " is always self-hosted — enter the URL of your server."
  BadEndpoint (CloudOnly h) -> hostLabel h <> " Cloud only; a server URL is not supported here."
  BadEndpoint (BadOrigin e) -> case e of
    OriginMissing -> "Enter the URL of your server."
    OriginInsecure -> "Use https:// — an http:// server would receive your access token in clear text."
    OriginHasCredentials -> "Remove the username and password from the URL; the access token is the credential."
    OriginHasQuery -> "Remove the query string and fragment; this is a server address, not a link."
    OriginUnparseable -> "That is not a URL we can parse."
    OriginNoHost -> "That URL has no server name in it."


-- | Normalise and vet a user-supplied origin.
--
-- Everything a self-hosted origin is allowed to be: an @https@ scheme, a host, an optional
-- port and an optional path. Credentials in the URL, a query or a fragment are all rejected —
-- they cannot mean anything for an API base, and userinfo in particular is a secret that would
-- then be concatenated into every request URL and logged with it.
--
-- >>> normalizeOrigin "https://git.acme.dev"
-- Right "https://git.acme.dev"
--
-- A trailing slash is noise, and a path prefix is kept because reverse proxies really do
-- mount a forge under one:
--
-- >>> normalizeOrigin "https://acme.dev/gitlab/"
-- Right "https://acme.dev/gitlab"
--
-- A bare host is a typo we can fix rather than reject:
--
-- >>> normalizeOrigin "git.acme.dev"
-- Right "https://git.acme.dev"
--
-- Plaintext would send the token in the clear, so it is refused rather than upgraded — an
-- automatic upgrade would hide a misconfiguration that matters:
--
-- >>> normalizeOrigin "http://git.acme.dev"
-- Left OriginInsecure
--
-- >>> normalizeOrigin "https://user:pw@git.acme.dev"
-- Left OriginHasCredentials
-- >>> normalizeOrigin "https://git.acme.dev?x=1"
-- Left OriginHasQuery
-- >>> normalizeOrigin ""
-- Left OriginMissing
normalizeOrigin :: Text -> Either OriginError Text
normalizeOrigin raw
  | T.null trimmed = Left OriginMissing
  | any (`T.isInfixOf` trimmed) ["?", "#"] = Left OriginHasQuery
  | "http://" `T.isPrefixOf` T.toLower trimmed = Left OriginInsecure
  | otherwise = do
      uri <- maybeToRight OriginUnparseable $ parseURI (toString withScheme)
      auth <- maybeToRight OriginNoHost uri.uriAuthority
      unless (uri.uriScheme == "https:") $ Left OriginInsecure
      unless (null auth.uriUserInfo) $ Left OriginHasCredentials
      unless (null uri.uriQuery && null uri.uriFragment) $ Left OriginHasQuery
      when (null auth.uriRegName) $ Left OriginNoHost
      pure $ T.dropWhileEnd (== '/') $ toText (uri.uriScheme <> "//" <> auth.uriRegName <> auth.uriPort <> uri.uriPath)
  where
    trimmed = T.strip raw
    withScheme = if "https://" `T.isPrefixOf` T.toLower trimmed then trimmed else "https://" <> trimmed


-- | Build a connection, or say why the host and origin cannot make one.
--
-- The one place the "Gitea has no SaaS" and "Bitbucket has no self-hosted" rules are enforced,
-- so no operation downstream needs an arm for a host with nowhere to talk to.
--
-- >>> import Network.HTTP.Client (defaultManagerSettings, newManager)
-- >>> m <- newManager defaultManagerSettings
-- >>> unBaseUrl . (.apiBase) <$> mkGitConn m GitHub Nothing "t"
-- Right "https://api.github.com"
-- >>> unBaseUrl . (.apiBase) <$> mkGitConn m GitLab Nothing "t"
-- Right "https://gitlab.com/api/v4"
-- >>> unBaseUrl . (.apiBase) <$> mkGitConn m GitLab (Just "https://git.acme.dev/") "t"
-- Right "https://git.acme.dev/api/v4"
-- >>> unBaseUrl . (.apiBase) <$> mkGitConn m Gitea (Just "code.acme.dev") "t"
-- Right "https://code.acme.dev/api/v1"
-- >>> unBaseUrl . (.apiBase) <$> mkGitConn m GitHub (Just "https://gh.acme.dev") "t"
-- Right "https://gh.acme.dev/api/v3"
--
-- The two host-shaped errors:
--
-- >>> unBaseUrl . (.apiBase) <$> mkGitConn m Gitea Nothing "t"
-- Left (BadEndpoint (SelfHostedOnly Gitea))
-- >>> unBaseUrl . (.apiBase) <$> mkGitConn m Bitbucket (Just "https://bb.acme.dev") "t"
-- Left (BadEndpoint (CloudOnly Bitbucket))
--
-- A blank token cannot authenticate anything, and failing here beats a 401 from four
-- different hosts in four different shapes:
--
-- >>> unBaseUrl . (.apiBase) <$> mkGitConn m GitHub Nothing "  "
-- Left TokenMissing
mkGitConn :: Manager -> GitHost -> Maybe Text -> Text -> Either GitConnError GitConn
mkGitConn mgr h originM tok = do
  when (T.null $ T.strip tok) $ Left TokenMissing
  base <- first BadEndpoint $ validateOrigin h originM
  pure $ GitConn h base (Sensitive tok) mgr


-- | Where a host and origin say the API lives — the half of 'mkGitConn' that has nothing to
-- do with the token.
--
-- Separate so a settings form can vet a host/origin pair on an update that keeps the stored
-- token, without inventing a placeholder token for the check.
--
-- >>> unBaseUrl <$> validateOrigin GitLab (Just "https://git.acme.dev/")
-- Right "https://git.acme.dev/api/v4"
-- >>> unBaseUrl <$> validateOrigin Gitea Nothing
-- Left (SelfHostedOnly Gitea)
validateOrigin :: GitHost -> Maybe Text -> Either EndpointError BaseUrl
validateOrigin h originM =
  BaseUrl <$> case (hostOriginRule h, mfilter (not . T.null . T.strip) originM) of
    (OriginOptional saas _, Nothing) -> Right saas
    (OriginOptional _ path, Just o) -> bimap BadOrigin (<> path) $ normalizeOrigin o
    (OriginRequired _, Nothing) -> Left $ SelfHostedOnly h
    (OriginRequired path, Just o) -> bimap BadOrigin (<> path) $ normalizeOrigin o
    (OriginRejected saas, Nothing) -> Right saas
    (OriginRejected _, Just _) -> Left $ CloudOnly h


-- | Which repo, at which revision.
data RepoRef = RepoRef {owner :: Text, repo :: Text, ref :: Text}
  deriving stock (Eq, Generic, Show)


-- | One entry in a repository listing.
--
-- @sha@ is 'Maybe' because Bitbucket's directory listing genuinely has no per-file hash: its
-- entries carry a path, a type and a size, and the @commit.hash@ on them is the commit that
-- was listed, not the one that last touched the file. Representing that as @""@ would make
-- "unchanged" and "unknown" the same value to 'buildSyncPlan', which is how a sync silently
-- stops noticing edits.
data TreeEntry = TreeEntry
  { path :: Text
  , isBlob :: Bool
  , sha :: Maybe Text
  , size :: Maybe Int
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (NFData)


-- | A repository as a picker needs it.
data GitRepo = GitRepo
  { fullName :: Text
  , name :: Text
  , private :: Bool
  , defaultBranch :: Text
  }
  deriving stock (Eq, Generic, Show)


-- | Split @owner/repo@ at the *last* separator.
--
-- GitLab namespaces nest arbitrarily, so the owner is everything up to the final slash rather
-- than the first path segment:
--
-- >>> splitFullName "acme/checkout"
-- ("acme","checkout")
-- >>> splitFullName "acme/platform/team/checkout"
-- ("acme/platform/team","checkout")
--
-- A name with no separator has no owner to report, rather than becoming its own owner:
--
-- >>> splitFullName "checkout"
-- ("","checkout")
splitFullName :: Text -> (Text, Text)
splitFullName = first (T.dropWhileEnd (== '/')) . T.breakOnEnd "/"


----------------------------------------------------------------------
-- URL construction
----------------------------------------------------------------------

-- | Percent-encode one path segment. @'/'@ is escaped: every caller here is placing a single
-- segment, and a slash arriving from a branch name or an owner is path traversal, not a
-- separator we meant.
--
-- >>> enc "feature/big bang"
-- "feature%2Fbig%20bang"
-- >>> enc "acme/platform/checkout"
-- "acme%2Fplatform%2Fcheckout"
enc :: Text -> Text
enc = decodeUtf8 . urlEncode True . encodeUtf8


-- | Percent-encode a path that is allowed to keep its separators — a file path inside a repo,
-- where the slashes are real.
--
-- >>> encPath "src/app/main.go"
-- "src/app/main.go"
-- >>> encPath "src/my file.go"
-- "src/my%20file.go"
encPath :: Text -> Text
encPath = T.intercalate "/" . map enc . T.splitOn "/"


-- | The URL piece that names a repository on each host.
--
-- >>> repoSegment GitHub (RepoRef "acme" "checkout" "main")
-- "repos/acme/checkout"
-- >>> repoSegment Gitea (RepoRef "acme" "checkout" "main")
-- "repos/acme/checkout"
-- >>> repoSegment Bitbucket (RepoRef "acme" "checkout" "main")
-- "repositories/acme/checkout"
--
-- GitLab addresses a project by its URL-encoded full path, which is why a nested group works
-- at all:
--
-- >>> repoSegment GitLab (RepoRef "acme/platform" "checkout" "main")
-- "projects/acme%2Fplatform%2Fcheckout"
repoSegment :: GitHost -> RepoRef -> Text
repoSegment h r = case h of
  GitHub; Gitea -> "repos/" <> enc r.owner <> "/" <> enc r.repo
  Bitbucket -> "repositories/" <> enc r.owner <> "/" <> enc r.repo
  GitLab -> "projects/" <> enc (r.owner <> "/" <> r.repo)


url :: GitConn -> Text -> Text
url conn suffix = unBaseUrl conn.apiBase <> "/" <> suffix


repoUrl :: GitConn -> RepoRef -> Text -> Text
repoUrl conn r suffix = url conn (repoSegment conn.host r <> suffix)


----------------------------------------------------------------------
-- Requests
----------------------------------------------------------------------

-- | The auth header each host wants. Three schemes across four hosts.
gitOpts :: GitConn -> W.Options
gitOpts conn =
  foldl'
    (\o (k, v) -> o & W.header k .~ [v])
    (W.defaults & Wreq.manager .~ Right conn.manager)
    [(authName, encodeUtf8 authValue :: ByteString), ("Accept", "application/json"), ("User-Agent", "Monoscope")]
  where
    tok = conn.token.reveal
    -- Both annotations are load-bearing: without them the literals default to 'String'.
    (authName :: HeaderName, authValue :: Text) = case conn.host of
      GitHub -> ("Authorization", "Bearer " <> tok)
      Gitea -> ("Authorization", "token " <> tok)
      Bitbucket -> ("Authorization", "Bearer " <> tok)
      GitLab -> ("PRIVATE-TOKEN", tok)


-- | Run a request, turning the exception a failed one throws into the 'Left' every operation
-- here reports failure through.
tryHttp :: Eff es a -> Eff es (Either Text a)
tryHttp = firstF formatHttpError . try


formatHttpError :: HttpException -> Text
formatHttpError (HttpExceptionRequest _ content) = case content of
  StatusCodeException resp _ -> "HTTP " <> show (statusCode $ responseStatus resp)
  other -> "request failed: " <> show other
formatHttpError (InvalidUrlException u reason) = "invalid URL (" <> toText u <> "): " <> toText reason


get_ :: W.HTTP :> es => GitConn -> Text -> Eff es (Either Text LByteString)
get_ conn u = fmap (^. W.responseBody) <$> tryHttp (W.getWith (gitOpts conn) (toString u))


-- | Walk a host's pagination to the end, or fail loudly. A page shorter than @size@ is the last.
--
-- Never returns a short list quietly: a truncated repository list looks exactly like an
-- account with fewer repositories, and a truncated tree looks exactly like a deleted file —
-- which on the sync path would be read as "delete this dashboard".
paginate :: Monad m => Int -> (Int -> m (Either Text [a])) -> m (Either Text [a])
paginate size fetchPage = go 1 []
  where
    pageLimit = 20 :: Int
    go p acc
      | p > pageLimit = pure $ Left $ "More than " <> show pageLimit <> " pages of results; refusing to continue with a partial list."
      | otherwise =
          fetchPage p >>= \case
            Left e -> pure $ Left e
            Right batch
              | length batch == size -> go (p + 1) (acc <> batch)
              | otherwise -> pure $ Right (acc <> batch)


-- | Every page of a paginated JSON list: @items@ picks the array out of one response body,
-- @dec@ decodes an element and drops the ones missing a field we need.
pagedJson :: W.HTTP :> es => GitConn -> Int -> (LByteString -> [AE.Value]) -> (AE.Value -> Maybe a) -> (Int -> Text) -> Eff es (Either Text [a])
pagedJson conn size items dec mkUrl = paginate size \p -> fmap (mapMaybe dec . items) <$> get_ conn (mkUrl p)


----------------------------------------------------------------------
-- Operations
----------------------------------------------------------------------

data Deployment = Deployment
  { id :: Int64
  , revision :: Text
  , ref :: Text
  , environment :: Text
  , createdAt :: UTCTime
  , description :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.Rename "revision" "sha", DAE.CamelToSnake]] Deployment


data DeploymentState = DSPending | DSQueued | DSInProgress | DSSuccess | DSFailure | DSError | DSInactive
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "DS" DeploymentState


data DeploymentStatus = DeploymentStatus
  { state :: DeploymentState
  , createdAt :: UTCTime
  , description :: Maybe Text
  , logUrl :: Maybe Text
  , environmentUrl :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake DeploymentStatus


-- | A bounded evidence read. Reaching the limit does not prove more rows exist,
-- and callers must not treat a capped page as a complete deployment history.
data EvidencePage a = EvidencePage {entries :: [a], limitReached :: Bool}
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON)


data DeploymentReadError
  = UnsupportedDeploymentHost GitHost
  | DeploymentRequestFailed Text
  | InvalidDeploymentResponse Text
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON)


data DeploymentEvidence = DeploymentEvidence
  { requestUrl :: Text
  , deployment :: Deployment
  , statuses :: Either DeploymentReadError (EvidencePage DeploymentStatus)
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | Coordinates come from the verified installation, never from payload URLs.
data CommitRef = CommitRef {revision :: Text, ref :: Maybe Text, repo :: Maybe PublicationRepository}
  deriving stock (Eq, Generic, Show)
  deriving (AE.FromJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.Rename "revision" "sha"]] CommitRef


newtype GitHubObjectId = GitHubObjectId {id :: Int64}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON)


data PullRequest = PullRequest
  { head :: CommitRef
  , base :: CommitRef
  , state :: Text
  , draft :: Bool
  , changedFiles :: Int
  , updatedAt :: UTCTime
  , title :: Maybe Text
  , body :: Maybe Text
  , merged :: Maybe Bool
  , mergeCommitSha :: Maybe Text
  , mergedAt :: Maybe UTCTime
  , user :: Maybe CommentAuthor
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.Snake PullRequest


data PullRequestFile = PullRequestFile
  { filename :: Text
  , status :: Text
  , patch :: Maybe Text
  , previousFilename :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake PullRequestFile


data PullRequestComment = PullRequestComment
  { id :: Int64
  , body :: Text
  , performedViaGithubApp :: Maybe GitHubObjectId
  , user :: Maybe CommentAuthor
  , path :: Maybe Text
  , authorAssociation :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.Snake PullRequestComment


newtype CommentAuthor = CommentAuthor {login :: Text}
  deriving stock (Generic, Show)
  deriving anyclass (AE.FromJSON)


-- | A pull request's conversation, or the review comments attached to diff lines.
data CommentThread = Conversation | Inline
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Visibility = Public | Private | Internal
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" Visibility


data PullState = Open | Closed
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON) via WrappedEnumSC 'Nothing "" PullState


newtype RepositoryPermissions = RepositoryPermissions {push :: Bool}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data RepositoryAccess = RepositoryAccess {fullName :: Text, visibility :: Visibility, permissions :: RepositoryPermissions}
  deriving stock (Generic)
  deriving (AE.FromJSON) via DAE.Snake RepositoryAccess


-- | A pull request as GitHub's list endpoint names it; the list omits fields a fetched pull request carries.
newtype PullNumber = PullNumber {number :: Word64}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


newtype PublicationRepository = PublicationRepository {fullName :: Text}
  deriving stock (Eq, Generic, Show)
  deriving (AE.FromJSON) via DAE.Snake PublicationRepository


data PublicationRef = PublicationRef {ref :: Text, sha :: Text, repo :: PublicationRepository}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data PublicationPullRequest = PublicationPullRequest {number :: Word64, htmlUrl :: Text, body :: Maybe Text, state :: PullState, draft :: Bool, merged :: Maybe Bool, head :: PublicationRef, base :: PublicationRef}
  deriving stock (Generic)
  deriving (AE.FromJSON) via DAE.Snake PublicationPullRequest


data OpenPullRequest = OpenPullRequest {number :: Word64, title :: Text, body :: Maybe Text, htmlUrl :: Text, head :: CommitRef, user :: Maybe CommentAuthor, draft :: Maybe Bool}
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.Snake OpenPullRequest


getRepositoryAccess :: W.HTTP :> es => GitConn -> RepoRef -> Eff es (Either Text RepositoryAccess)
getRepositoryAccess conn repo = githubJson conn repo ""


getPublicationPullRequest :: W.HTTP :> es => GitConn -> RepoRef -> Word64 -> Eff es (Either Text PublicationPullRequest)
getPublicationPullRequest conn repo number = githubJson conn repo ("/pulls/" <> show number)


listOpenPullRequests :: W.HTTP :> es => GitConn -> RepoRef -> Eff es (Either Text [OpenPullRequest])
listOpenPullRequests conn repo = paginate 100 $ openPullRequestsPage conn repo


openPullRequestsPage :: W.HTTP :> es => GitConn -> RepoRef -> Int -> Eff es (Either Text [OpenPullRequest])
openPullRequestsPage conn repo page = githubJson conn repo ("/pulls?state=open&per_page=100&page=" <> show page)


getPullRequest :: W.HTTP :> es => GitConn -> RepoRef -> Int -> Eff es (Either Text PullRequest)
getPullRequest conn repo number = githubJson conn repo ("/pulls/" <> show number)


-- | Fetch all pages before validating changed-line citations.
getPullRequestFiles :: W.HTTP :> es => GitConn -> RepoRef -> Int -> Eff es (Either Text [PullRequestFile])
getPullRequestFiles conn repo number = paginate 100 \page -> githubJson conn repo ("/pulls/" <> show number <> "/files?per_page=100&page=" <> show page)


-- | Paths changed between two revisions; GitHub truncates at 300 files, so a list that long is an error.
filesBetween :: W.HTTP :> es => GitConn -> RepoRef -> Text -> Text -> Eff es (Either Text [Text])
filesBetween conn repo from to = (>>= \c -> if length c.files >= 300 then Left "GitHub truncated the comparison" else Right (map (.filename) c.files)) <$> githubJson @CommitComparison conn repo ("/compare/" <> from <> "..." <> to)


newtype CommitComparison = CommitComparison {files :: [PullRequestFile]}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


-- | Whether @to@ still contains @from@, i.e. the branch only moved forward from it.
descends :: W.HTTP :> es => GitConn -> RepoRef -> Text -> Text -> Eff es (Either Text Bool)
descends conn repo from to = fmap advanced <$> compareRevisions conn repo from to


-- A prebuilt PR head may be a sibling of its squash. Check branch ancestry
-- from the merge in that case, and run any replay on the observed revision.
deploymentAnchor :: W.HTTP :> es => GitConn -> RepoRef -> Text -> Text -> Text -> Eff es (Either Text (Maybe Text))
deploymentAnchor conn repo merged reviewed observed
  | merged == observed = pure $ Right $ Just merged
  | otherwise = fmap anchor <$> compareRevisions conn repo merged observed
  where
    anchor c
      | advanced c = Just observed
      | reviewed == observed && c == SameBuild merged observed = Just merged
      | otherwise = Nothing


compareRevisions :: W.HTTP :> es => GitConn -> RepoRef -> Text -> Text -> Eff es (Either Text BranchComparison)
compareRevisions conn repo from to = githubJson conn repo ("/compare/" <> from <> "..." <> to <> "?per_page=1")


data BranchComparison = Forward | SameBuild Text Text | OtherHistory
  deriving stock (Eq)


instance AE.FromJSON BranchComparison where
  parseJSON = AE.withObject "Branch comparison" \o -> do
    status <- o AE..: "status"
    case status :: Text of
      "ahead"; "identical" -> pure Forward
      "diverged" -> siblings o <|> pure OtherHistory
      _ -> pure OtherHistory
    where
      single obj field = do
        [item] :: [AE.Object] <- obj AE..: field
        pure item
      objectId obj = Workspace.revisionText <$> obj AE..: "sha"
      build obj = do
        revision <- objectId obj
        parent <- single obj "parents" >>= objectId
        tree <- obj AE..: "commit" >>= (AE..: "tree") >>= objectId
        pure (revision, (parent, tree))
      siblings obj = do
        1 :: Int <- obj AE..: "ahead_by"
        1 :: Int <- obj AE..: "behind_by"
        (base, a) <- obj AE..: "base_commit" >>= build
        (tip, b) <- single obj "commits" >>= build
        guard $ a == b
        pure $ SameBuild base tip


advanced :: BranchComparison -> Bool
advanced = (== Forward)


listPullRequestComments :: W.HTTP :> es => GitConn -> RepoRef -> CommentThread -> Int -> Eff es (Either Text [PullRequestComment])
listPullRequestComments conn repo thread number = paginate 100 \page -> githubJson conn repo (commentResource thread <> show number <> "/comments?per_page=100&page=" <> show page)


githubJson :: (AE.FromJSON a, W.HTTP :> es) => GitConn -> RepoRef -> Text -> Eff es (Either Text a)
githubJson conn repo path
  | conn.host /= GitHub = pure $ Left "Pull request reviews require GitHub"
  | otherwise = (>>= first toText . AE.eitherDecode) <$> get_ conn (repoUrl conn repo path)


publishPullRequestComment :: W.HTTP :> es => GitConn -> RepoRef -> Int -> Maybe Int64 -> Text -> Eff es (Either Text Int64)
publishPullRequestComment conn repo number commentId body
  | conn.host /= GitHub = pure $ Left "Pull request reviews require GitHub"
  | otherwise = do
      let payload = AE.object ["body" AE..= body]
      result <- tryHttp $ case commentId of
        Nothing -> W.postWith (gitOpts conn) (toString $ repoUrl conn repo ("/issues/" <> show number <> "/comments")) payload
        Just cid -> W.patchWith (gitOpts conn) (toString $ repoUrl conn repo ("/issues/comments/" <> show cid)) payload
      pure $ result >>= fmap (.id) . first (const "GitHub did not return a comment ID") . AE.eitherDecode @GitHubObjectId . (^. W.responseBody)


data CreatedIssue = CreatedIssue {number :: Int, htmlUrl :: Text}
  deriving stock (Generic)
  deriving (AE.FromJSON) via DAE.Snake CreatedIssue


-- | Open a GitHub issue, returning its number and page.
createIssue :: W.HTTP :> es => GitConn -> RepoRef -> Text -> Text -> Eff es (Either Text (Int, Text))
createIssue conn repo title body
  | conn.host /= GitHub = pure $ Left "Issues require GitHub"
  | otherwise =
      tryHttp (W.postWith (gitOpts conn) (toString $ repoUrl conn repo "/issues") $ AE.object ["title" AE..= title, "body" AE..= body])
        <&> (>>= bimap toText (\issue -> (issue.number, issue.htmlUrl)) . AE.eitherDecode @CreatedIssue . (^. W.responseBody))


-- | Close a GitHub issue as completed, or open it again. Setting the state it already has changes nothing.
setIssueClosed :: W.HTTP :> es => GitConn -> RepoRef -> Int -> Bool -> Eff es (Either Text ())
setIssueClosed conn repo number closed =
  void <$> tryHttp (W.patchWith (gitOpts conn) (toString $ repoUrl conn repo ("/issues/" <> show number)) $ AE.object ["state" AE..= bool @Text "open" "closed" closed, "state_reason" AE..= bool @Text "reopened" "completed" closed])


data CommitChecks = CommitChecks {totalCount :: Int, checkRuns :: [CommitCheck]}
  deriving stock (Generic)
  deriving (AE.FromJSON) via DAE.Snake CommitChecks


newtype CheckApp = CheckApp {slug :: Maybe Text}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


data CommitCheck = CommitCheck {headSha :: Text, name :: Text, status :: Text, conclusion :: Maybe Text, app :: Maybe CheckApp}
  deriving stock (Generic)
  deriving (AE.FromJSON) via DAE.Snake CommitCheck


-- Ignore a partial, superseded or still-running suite. Never ingest CI logs.
failedChecks :: W.HTTP :> es => GitConn -> RepoRef -> Eff es (Either Text [Text])
failedChecks conn repo = do
  response <- githubJson @CommitChecks conn repo ("/commits/" <> enc repo.ref <> "/check-runs?per_page=100&filter=latest")
  pure do
    suite <- response
    unless (suite.totalCount == length suite.checkRuns && all (\job -> job.headSha == repo.ref && job.status == "completed" && isJust job.conclusion) suite.checkRuns) $ Left "Waiting for a complete check suite"
    pure $ take 5 [T.take 120 $ T.filter (>= ' ') job.name | job <- suite.checkRuns, (job.app >>= (.slug)) == Just "github-actions", Just conclusion <- [job.conclusion], conclusion `elem` ["failure", "timed_out"]]


data CheckConclusion = CheckSuccess | CheckFailure | CheckNeutral
  deriving stock (Eq, Generic, Show)
  deriving (AE.ToJSON) via WrappedEnumSC 'Nothing "Check" CheckConclusion


-- | 'StopPending' ends only a check still running; 'Reopen' restarts only one already concluded.
data CheckStatus = CheckRunning | CheckDone CheckConclusion | StopPending CheckConclusion | Reopen
  deriving stock (Eq, Show)


-- | A GitHub check run on the ref's commit. @externalId@ finds it again, so every update of one run edits one check.
data CheckRun = CheckRun {name :: Text, externalId :: Text, detailsUrl :: Maybe Text, status :: CheckStatus, title :: Text, summary :: Text}
  deriving stock (Eq, Show)


publishCheckRun :: W.HTTP :> es => GitConn -> RepoRef -> Int64 -> CheckRun -> Eff es (Either Text ())
publishCheckRun conn repo appId check = runExceptT do
  found <- ExceptT $ githubJson @AE.Value conn repo ("/commits/" <> enc repo.ref <> "/check-runs?per_page=100&filter=all&app_id=" <> show appId <> "&check_name=" <> enc check.name)
  let (applies, fields) = case check.status of
        CheckRunning -> (const True, running)
        CheckDone conclusion -> (const True, completed conclusion)
        StopPending conclusion -> ((== Just "in_progress"), completed conclusion)
        Reopen -> ((== Just "completed"), running)
      running = ["status" AE..= ("in_progress" :: Text)]
      completed conclusion = ["status" AE..= ("completed" :: Text), "conclusion" AE..= conclusion]
      payload extra =
        AE.object
          $ ["name" AE..= check.name, "external_id" AE..= check.externalId, "output" AE..= AE.object ["title" AE..= T.take 255 check.title, "summary" AE..= T.take 65000 check.summary]]
          <> ["details_url" AE..= link | Just link <- [check.detailsUrl]]
          <> fields
          <> extra
  ExceptT $ tryHttp case [(i, c ^? key "status" . _String) | c <- found ^.. key "check_runs" . values, c ^? key "external_id" . _String == Just check.externalId, Just i <- [c ^? key "id" . _Integer]] of
    (existing, remoteStatus) : _ -> when (applies remoteStatus) $ void $ W.patchWith (gitOpts conn) (toString $ repoUrl conn repo ("/check-runs/" <> show existing)) (payload [])
    [] -> when (applies Nothing) $ void $ W.postWith (gitOpts conn) (toString $ repoUrl conn repo "/check-runs") (payload ["head_sha" AE..= repo.ref])


newtype CollaboratorPermission = CollaboratorPermission {permission :: Text}
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


-- | Whether a GitHub login can push to the repository. Org membership alone does not imply it.
canWrite :: W.HTTP :> es => GitConn -> RepoRef -> Text -> Eff es (Either Text Bool)
canWrite conn repo login
  | T.null login || T.any (\c -> not (isAlphaNum c || c == '-')) login = pure $ Right False
  | otherwise = fmap ((`elem` ["admin", "maintain", "write"]) . (.permission)) <$> githubJson @CollaboratorPermission conn repo ("/collaborators/" <> login <> "/permission")


data CommentTarget = Comment CommentThread Int64 | SubmittedReview Int64
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


reactToComment :: W.HTTP :> es => GitConn -> RepoRef -> CommentThread -> Int64 -> Text -> Eff es (Either Text ())
reactToComment conn repo thread cid content
  | conn.host /= GitHub = pure $ Left "Pull request reviews require GitHub"
  | otherwise = void <$> tryHttp (W.postWith (gitOpts conn) (toString $ repoUrl conn repo $ commentResource thread <> "comments/" <> show cid <> "/reactions") (AE.object ["content" AE..= content]))


commentResource :: CommentThread -> Text
commentResource = \case Conversation -> "/issues/"; Inline -> "/pulls/"


data ConfigurationPullRequest = ConfigurationPullRequest
  { number :: Int
  , state :: Text
  , merged :: Bool
  , htmlUrl :: Text
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON) via DAE.Snake ConfigurationPullRequest


getConfigurationPullRequest :: W.HTTP :> es => GitConn -> RepoRef -> Int -> Eff es (Either Text ConfigurationPullRequest)
getConfigurationPullRequest conn repo number = githubJson conn repo ("/pulls/" <> show number)


-- | A label as a repository defines it: a hex color without its @#@, and what it means.
data Label = Label {name :: Text, color :: Text, description :: Text}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | The color GitHub gives a label it creates because an issue was given one the repository lacks.
unstyled :: Text
unstyled = "ededed"


-- | Adds labels to an issue or pull request, defining those the repository lacks and coloring those it has
-- in GitHub's default gray. A color someone chose is kept.
addLabels :: W.HTTP :> es => GitConn -> RepoRef -> Int -> [Label] -> Eff es (Either Text ())
addLabels _ _ _ [] = pure $ Right ()
addLabels conn repo number labels = runExceptT do
  for_ labels \label -> do
    let at = "/labels/" <> enc label.name
        endpoint = toString . repoUrl conn repo
    lift (githubJson @AE.Value conn repo at) >>= \case
      Left _ -> void $ ExceptT $ tryHttp $ W.postWith (gitOpts conn) (endpoint "/labels") $ AE.toJSON label
      Right found -> when (found ^? key "color" . _String == Just unstyled && label.color /= unstyled) $ void $ ExceptT $ tryHttp $ W.patchWith (gitOpts conn) (endpoint at) $ AE.toJSON label
  void $ ExceptT $ tryHttp $ W.postWith (gitOpts conn) (toString $ repoUrl conn repo ("/issues/" <> show number <> "/labels")) $ AE.object ["labels" AE..= map (.name) labels]


removeLabel :: W.HTTP :> es => GitConn -> RepoRef -> Int -> Text -> Eff es (Either Text ())
removeLabel conn repo number name = void <$> tryHttp (W.deleteWith (gitOpts conn) (toString $ repoUrl conn repo ("/issues/" <> show number <> "/labels/" <> enc name)))


-- | The names of the labels an issue or pull request carries.
labelsOn :: W.HTTP :> es => GitConn -> RepoRef -> Int -> Eff es (Either Text [Text])
labelsOn conn repo number = fmap (\found -> (found :: AE.Value) ^.. values . key "name" . _String) <$> githubJson conn repo ("/issues/" <> show number <> "/labels?per_page=100")


-- | The pull request fields an edit sets; the rest stay as they are.
data PullRequestEdit = PullRequestEdit {state :: Maybe PullState, title :: Maybe Text, body :: Maybe Text}
  deriving stock (Generic)
  deriving (AE.ToJSON) via DAE.CustomJSON '[DAE.OmitNothingFields] PullRequestEdit


editPullRequest :: W.HTTP :> es => GitConn -> RepoRef -> Int -> PullRequestEdit -> Eff es (Either Text ())
editPullRequest conn repo number edit =
  void <$> tryHttp (W.patchWith (gitOpts conn) (toString $ repoUrl conn repo ("/pulls/" <> show number)) (AE.toJSON edit))


-- | Publish one atomic snapshot against the current target branch. No target-branch writes.
publishConfiguration :: W.HTTP :> es => GitConn -> RepoRef -> Text -> Text -> Text -> Maybe ConfigurationPullRequest -> [(Text, Maybe ByteString)] -> Eff es (Either Text Int)
publishConfiguration conn repo branch ownership expectedRevision number files
  | conn.host /= GitHub = pure $ Left "Configuration pull requests currently require GitHub."
  | branch == repo.ref = pure $ Left "The export branch must differ from the target branch."
  | otherwise = runExceptT do
      target <- ExceptT $ githubJson @AE.Value conn repo ("/commits/" <> enc repo.ref)
      targetSha <- hoistEither $ pickSha target
      unless (targetSha == expectedRevision) $ hoistEither $ Left "The target branch changed during sync. The next sync will reconcile its new revision before exporting."
      targetTree <- hoistEither $ maybeToRight "GitHub did not return the target tree." $ target ^? key "commit" . key "tree" . key "sha" . _String
      refs <- ExceptT $ githubJson @[AE.Value] conn repo ("/git/matching-refs/heads/" <> enc branch)
      let existing = find (\value -> value ^? key "ref" . _String == Just ("refs/heads/" <> branch)) refs
      previous <- forM existing $ hoistEither . maybeToRight "GitHub did not return the export branch revision." . (^? key "object" . key "sha" . _String)
      when (isJust previous && isNothing number) do
        branchCommit <- ExceptT $ githubJson @AE.Value conn repo ("/commits/" <> enc branch)
        let owned = maybe False (elem marker . lines) $ branchCommit ^? key "commit" . key "message" . _String
        unless owned $ hoistEither $ Left "The monoscope-dashboards branch belongs to another workflow. Rename it before retrying configuration export."
      recovered <- case number of
        Just pr -> pure $ Just pr
        Nothing | isJust previous -> do
          pulls <- ExceptT $ githubJson @[AE.Value] conn repo ("/pulls?state=all&head=" <> enc (repo.owner <> ":" <> branch))
          let matches = [fromInteger n | value <- pulls, maybe False (elem marker . lines) (value ^? key "body" . _String), Just n <- [value ^? key "number" . _Integer]]
          traverse (ExceptT . getConfigurationPullRequest conn repo) $ listToMaybe matches
        Nothing -> pure Nothing
      for_ recovered \pr -> when (pr.state == "closed" && not pr.merged) $ hoistEither $ Left "The previous configuration PR was closed without merging. Resume export from the repository page."
      tree <-
        post "/git/trees"
          $ AE.object
            [ "base_tree" AE..= targetTree
            , "tree" AE..= [AE.object $ ["path" AE..= path, "mode" AE..= ("100644" :: Text), "type" AE..= ("blob" :: Text)] <> maybe ["sha" AE..= AE.Null] (\body -> ["content" AE..= (decodeUtf8 body :: Text)]) content | (path, content) <- files]
            ]
      treeSha <- hoistEither $ pickSha tree
      commit <- post "/git/commits" $ AE.object ["message" AE..= ("Sync Monoscope dashboards and monitors\n\n" <> marker), "tree" AE..= treeSha, "parents" AE..= ordNub (targetSha : maybeToList previous)]
      commitSha <- hoistEither $ pickSha commit
      case previous of
        Nothing -> void $ post "/git/refs" $ AE.object ["ref" AE..= ("refs/heads/" <> branch), "sha" AE..= commitSha]
        Just _ -> void $ ExceptT $ void <$> tryHttp (W.patchWith (gitOpts conn) (toString $ repoUrl conn repo ("/git/refs/heads/" <> enc branch)) (AE.object ["sha" AE..= commitSha, "force" AE..= False]))
      case recovered of
        Just pr | pr.state == "open" -> pure pr.number
        _ -> do
          response <- post "/pulls" $ AE.object ["title" AE..= ("Sync Monoscope dashboards and monitors" :: Text), "head" AE..= branch, "base" AE..= repo.ref, "body" AE..= ("Changes are already active in Monoscope. Merge to record them in the target branch. Further Monoscope edits update this pull request.\n\n" <> marker)]
          hoistEither $ maybeToRight "GitHub did not return the pull request number." $ fromInteger <$> (response ^? key "number" . _Integer)
  where
    marker = "<!-- monoscope-sync:" <> ownership <> " -->"
    pickSha :: AE.Value -> Either Text Text
    pickSha value = maybeToRight "GitHub did not return an object revision." $ value ^? key "sha" . _String
    post :: W.HTTP :> es => Text -> AE.Value -> ExceptT Text (Eff es) AE.Value
    post path body = ExceptT $ (>>= first toText . AE.eitherDecode . (^. W.responseBody)) <$> tryHttp (W.postWith (gitOpts conn) (toString $ repoUrl conn repo path) body)


data InstrumentationPublication = InstrumentationPending (Maybe Text) | InstrumentationPublished Int Text


-- | Recover an owned PR before publishing. A retry after GitHub accepted the PR must
-- not create another branch/commit or lose its already published result.
publishPullRequest :: W.HTTP :> es => GitConn -> RepoRef -> Text -> Text -> Text -> Text -> [(Text, ByteString)] -> Eff es (Either Text (Int, Text))
publishPullRequest conn repo branch commitMsg prTitle prBody files
  | conn.host /= GitHub = pure $ Left "Automated pull requests currently require GitHub."
  | branch == repo.ref = pure $ Left "The branch name must differ from the target branch."
  | null files = pure $ Left "No instrumentation files to commit."
  | otherwise = runExceptT do
      pulls <- ExceptT $ githubJson @[AE.Value] conn repo ("/pulls?state=all&head=" <> enc (repo.owner <> ":" <> branch) <> "&base=" <> enc repo.ref)
      publication <- case filter owned pulls of
        [] -> do
          refs <- ExceptT $ githubJson @[AE.Value] conn repo ("/git/matching-refs/heads/" <> enc branch)
          branchRevision <- hoistEither $ case find (\value -> value ^? key "ref" . _String == Just ("refs/heads/" <> branch)) refs of
            Nothing -> Right Nothing
            Just value -> Just <$> maybeToRight "GitHub did not return the instrumentation branch revision." (value ^? key "object" . key "sha" . _String)
          pure $ InstrumentationPending branchRevision
        [pull] -> hoistEither do
          number <- maybeToRight "GitHub did not return the published pull request number." $ fromInteger <$> (pull ^? key "number" . _Integer)
          prUrl <- maybeToRight "GitHub did not return the published pull request URL." $ pull ^? key "html_url" . _String
          Right $ InstrumentationPublished number prUrl
        _ -> hoistEither $ Left "Multiple instrumentation pull requests claim this run."
      case publication of
        InstrumentationPublished number prUrl -> pure (number, prUrl)
        InstrumentationPending branchRevision -> do
          case branchRevision of
            Nothing -> do
              target <- ExceptT $ githubJson @AE.Value conn repo ("/commits/" <> enc repo.ref)
              targetSha <- hoistEither $ pickSha target
              targetTree <- hoistEither $ maybeToRight "GitHub did not return the target tree." $ target ^? key "commit" . key "tree" . key "sha" . _String
              tree <-
                post "/git/trees"
                  $ AE.object
                    [ "base_tree" AE..= targetTree
                    , "tree" AE..= [AE.object ["path" AE..= path, "mode" AE..= ("100644" :: Text), "type" AE..= ("blob" :: Text), "content" AE..= (decodeUtf8 body :: Text)] | (path, body) <- files]
                    ]
              treeSha <- hoistEither $ pickSha tree
              commit <- post "/git/commits" $ AE.object ["message" AE..= (commitMsg <> "\n\n" <> marker), "tree" AE..= treeSha, "parents" AE..= ([targetSha] :: [Text])]
              commitSha <- hoistEither $ pickSha commit
              void $ post "/git/refs" $ AE.object ["ref" AE..= ("refs/heads/" <> branch), "sha" AE..= commitSha]
            Just revision -> do
              commit <- ExceptT $ githubJson @AE.Value conn repo ("/git/commits/" <> enc revision)
              unless (maybe False (elem marker . lines) $ commit ^? key "message" . _String)
                $ hoistEither
                $ Left "The instrumentation branch belongs to another workflow."
              for_ files \(path, expected) -> do
                actual <- ExceptT $ fetchFile conn repo{ref = revision} path
                unless (actual == expected) $ hoistEither $ Left "The instrumentation branch contains a different patch."
          response <- post "/pulls" $ AE.object ["title" AE..= prTitle, "head" AE..= branch, "base" AE..= repo.ref, "body" AE..= (prBody <> "\n\n" <> marker)]
          num <- hoistEither $ maybeToRight "GitHub did not return the pull request number." $ fromInteger <$> (response ^? key "number" . _Integer)
          let prUrl = fromMaybe ("https://github.com/" <> repo.owner <> "/" <> repo.repo <> "/pull/" <> show num) $ response ^? key "html_url" . _String
          pure (num, prUrl)
  where
    marker = "<!-- monoscope-instrument:" <> branch <> " -->"
    owned pull =
      maybe False (elem marker . lines) (pull ^? key "body" . _String)
        && (pull ^? key "head" . key "ref" . _String)
        == Just branch
        && (pull ^? key "head" . key "repo" . key "full_name" . _String)
        == Just (repo.owner <> "/" <> repo.repo)
        && (pull ^? key "base" . key "ref" . _String)
        == Just repo.ref
    pickSha :: AE.Value -> Either Text Text
    pickSha value = maybeToRight "GitHub did not return an object revision." $ value ^? key "sha" . _String
    post :: W.HTTP :> es => Text -> AE.Value -> ExceptT Text (Eff es) AE.Value
    post path body = ExceptT $ (>>= first toText . AE.eitherDecode . (^. W.responseBody)) <$> tryHttp (W.postWith (gitOpts conn) (toString $ repoUrl conn repo path) body)


getJson :: (AE.FromJSON a, W.HTTP :> es) => GitConn -> Text -> Eff es (Either DeploymentReadError a)
getJson conn endpoint = (first DeploymentRequestFailed >=> first (InvalidDeploymentResponse . toText) . AE.eitherDecode) <$> get_ conn endpoint


data DeploymentFilter = InEnvironment Text | AtRevision Text


-- | GitHub deployment requests plus reported execution states. A status lookup
-- failure stays explicit for its deployment; it is not an empty successful history.
listDeployments :: W.HTTP :> es => GitConn -> RepoRef -> Maybe DeploymentFilter -> Eff es (Either DeploymentReadError (EvidencePage DeploymentEvidence))
listDeployments conn repo scope
  | conn.host /= GitHub = pure $ Left $ UnsupportedDeploymentHost conn.host
  | otherwise = runExceptT do
      deployments <- ExceptT $ getJson @[Deployment] conn $ repoUrl conn repo ("/deployments?per_page=5" <> foldMap (\case InEnvironment name -> "&environment=" <> enc name; AtRevision commit -> "&sha=" <> enc commit) scope)
      evidence <- lift $ forM (take 5 deployments) \deployment -> do
        let requestUrl = repoUrl conn repo ("/deployments/" <> show deployment.id)
        statuses <- getJson @[DeploymentStatus] conn (requestUrl <> "/statuses?per_page=10")
        pure $ DeploymentEvidence requestUrl deployment $ (\rows -> EvidencePage (take 10 rows) (length rows >= 10)) <$> statuses
      pure $ EvidencePage evidence (length deployments >= 5)


-- | The resolved head commit of @r.ref@ — the revision marker every host can report.
--
-- The commits endpoint rather than the branches one, because @ref@ may already be a commit
-- sha and only the former accepts both.
headRevision :: W.HTTP :> es => GitConn -> RepoRef -> Eff es (Either Text Text)
headRevision conn r = via $ case conn.host of
  GitHub -> ("/commits/" <> enc r.ref, key "sha" . _String)
  Gitea -> ("/git/commits/" <> enc r.ref, key "sha" . _String)
  GitLab -> ("/repository/commits?ref_name=" <> enc r.ref <> "&per_page=1", values . key "id" . _String)
  Bitbucket -> ("/commits/" <> enc r.ref <> "?pagelen=1", key "values" . values . key "hash" . _String)
  where
    via (suffix, pick) =
      get_ conn (repoUrl conn r suffix)
        <&> (>>= maybeToRight (hostLabel conn.host <> " reported no commit for " <> r.ref <> ".") . (^? pick))


-- | Resolve @ref@ once and list that commit, scoped to @prefix@, with its revision.
--
-- @prefix@ is not a convenience: it is what keeps the Bitbucket sha backfill bounded (see
-- below) and it lets GitLab and Bitbucket filter server-side. Pass @""@ for the whole tree
-- when only paths are wanted.
--
-- On Bitbucket the listing carries no per-file hash, so entries under a non-empty @prefix@
-- have their sha backfilled by reading the blob and hashing it the way git would. With an
-- empty prefix that would be one request per file in the repository, so it is skipped and
-- those entries keep @sha = Nothing@ — which 'TreeEntry' makes impossible to mistake for
-- "unchanged".
fetchTree :: W.HTTP :> es => GitConn -> RepoRef -> Text -> Eff es (Either Text (Text, [TreeEntry]))
fetchTree conn r prefix = runExceptT do
  rev <- ExceptT $ headRevision conn r
  let pinned = (r :: RepoRef){ref = rev}
  entries <- ExceptT $ rawEntries pinned
  let scoped = filter (\e -> T.null prefix || prefix `T.isPrefixOf` e.path) entries
  filled <- ExceptT $ backfill pinned scoped
  pure (rev, filled)
  where
    rawEntries pinned = case conn.host of
      GitHub -> githubish ("/git/trees/" <> enc pinned.ref <> "?recursive=1")
      Gitea -> githubish ("/git/trees/" <> enc pinned.ref <> "?recursive=true&per_page=1000")
      -- GitLab's `id` is the git object sha, so blobs arrive already content-addressed.
      GitLab -> pagedJson conn 100 (toListOf values) (entry "blob" (Just "id") False) \p ->
        repoUrl conn pinned ("/repository/tree?ref=" <> enc pinned.ref <> "&recursive=true&per_page=100&page=" <> show p <> pathQ)
      Bitbucket -> pagedJson conn 100 (toListOf (key "values" . values)) (entry "commit_file" Nothing True) \p ->
        repoUrl conn pinned ("/src/" <> enc pinned.ref <> "/" <> encPath prefix <> "?max_depth=100&pagelen=100&page=" <> show p)

    pathQ = if T.null prefix then "" else "&path=" <> enc (T.dropWhileEnd (== '/') prefix)

    -- GitHub and Gitea both answer with git's own tree object, so one decoder serves both.
    githubish suffix =
      get_ conn (repoUrl conn r suffix) <&> (>>= treeObject)
    treeObject body
      | body ^? key "truncated" . _Bool == Just True = Left "Repository listing was truncated by the host; it is too large to sync."
      | otherwise = Right $ mapMaybe (entry "blob" (Just "sha") True) $ toListOf (key "tree" . values) body

    -- An entry from (blob type tag, sha key, whether a size is reported).
    entry blobTy shaKey sized v = do
      p <- v ^? key "path" . _String
      ty <- v ^? key "type" . _String
      pure $ TreeEntry p (ty == blobTy) (shaKey >>= \k -> v ^? key k . _String) (guard sized *> (fromIntegral <$> v ^? key "size" . _Integer))

    backfill pinned es
      | conn.host /= Bitbucket || T.null prefix = pure $ Right es
      | otherwise =
          sequence <$> forM es \e ->
            if not e.isBlob
              then pure $ Right e
              else fmap (\blob -> (e :: TreeEntry){sha = Just (computeContentSha blob)}) <$> fetchFile conn pinned e.path


-- | The blob at @path@ in @r.ref@ — a branch name or a commit sha, since every host's read
-- endpoint takes either. Reading at the sha the telemetry reported is the difference between
-- the source that threw and the source as it is today.
fetchFile :: W.HTTP :> es => GitConn -> RepoRef -> Text -> Eff es (Either Text ByteString)
fetchFile conn r path = case conn.host of
  GitHub; Gitea -> contents
  GitLab -> raw <$> get_ conn (repoUrl conn r ("/repository/files/" <> enc path <> "/raw?ref=" <> enc r.ref))
  Bitbucket -> raw <$> get_ conn (repoUrl conn r ("/src/" <> enc r.ref <> "/" <> encPath path))
  where
    contents = b64 <$> get_ conn (repoUrl conn r ("/contents/" <> encPath path <> "?ref=" <> enc r.ref))
    raw = fmap toStrict
    b64 body = do
      content <- maybeToRight "No content field in the response." . (^? key "content" . _String) =<< body
      B64.decodeBase64Untyped $ encodeUtf8 $ T.filter (/= '\n') content


-- | Write @content@ to @path@, returning @(blob sha, head revision)@.
--
-- @existingSha@ distinguishes create from update. Only GitHub and Gitea can use it as a
-- concurrency precondition; GitLab's equivalent field wants a *commit* id rather than a blob
-- sha, so passing this one there would be a type-confusion bug that silently rejects valid
-- writes — it is omitted instead, and the weaker guarantee is the documented cost.
--
-- GitLab and Bitbucket return no sha at all, so the blob sha is computed locally with
-- 'computeContentSha' — the same value git stores and the same value GitLab's own tree
-- listing reports, so the two agree on the next pull.
pushFile :: W.HTTP :> es => GitConn -> RepoRef -> Text -> ByteString -> Maybe Text -> Text -> Eff es (Either Text (Text, Text))
pushFile conn r path content existingSha message = runExceptT do
  shaM <- ExceptT $ case conn.host of
    GitHub; Gitea -> contentsPut
    GitLab ->
      noSha
        $ maybe W.postWith (const W.putWith) existingSha (gitOpts conn) (toString $ repoUrl conn r ("/repository/files/" <> enc path))
        $ AE.object ["branch" AE..= r.ref, "content" AE..= b64Content, "encoding" AE..= ("base64" :: Text), "commit_message" AE..= message]
    -- form-urlencoded rather than multipart: the field *name* is the file path, and the
    -- commit metadata rides alongside as ordinary fields.
    Bitbucket -> noSha $ W.postWith (gitOpts conn) (toString $ repoUrl conn r "/src") ([encodeUtf8 path := content, "message" := message, "branch" := r.ref] :: [FormParam])
  rev <- ExceptT $ headRevision conn r
  pure (fromMaybe (computeContentSha content) shaM, rev)
  where
    b64Content = extractBase64 (B64.encodeBase64 content)
    noSha = fmap (Nothing <$) . tryHttp
    contentsPut =
      fmap (^? W.responseBody . key "content" . key "sha" . _String)
        <$> tryHttp (W.putWith (gitOpts conn) (toString $ repoUrl conn r ("/contents/" <> encPath path)) $ AE.object $ ["message" AE..= message, "content" AE..= b64Content, "branch" AE..= r.ref] <> maybeToList (("sha" AE..=) <$> existingSha))


-- | Repositories granted to a GitHub App installation, or an account on other hosts.
--
-- A repository-scoped token legitimately reaches one repository, or none it can enumerate, so
-- an empty list is a valid answer and the caller keeps manual entry available.
listRepos :: W.HTTP :> es => GitConn -> Eff es (Either Text [GitRepo])
listRepos conn = case conn.host of
  GitHub -> pagedJson conn 100 (toListOf (key "repositories" . values)) (parseRepository conn.host) \p -> url conn ("installation/repositories?per_page=100&page=" <> show p)
  Gitea -> pagedJson conn 50 (toListOf values) (parseRepository conn.host) \p -> url conn ("user/repos?limit=50&page=" <> show p)
  GitLab -> pagedJson conn 100 (toListOf values) (parseRepository conn.host) \p -> url conn ("projects?membership=true&simple=true&per_page=100&page=" <> show p)
  Bitbucket -> pagedJson conn 100 (toListOf (key "values" . values)) (parseRepository conn.host) \p -> url conn ("repositories?role=member&pagelen=100&page=" <> show p)


-- | Repositories visible to a personal or repository token.
listTokenRepos :: W.HTTP :> es => GitConn -> Eff es (Either Text [GitRepo])
listTokenRepos conn = case conn.host of
  GitHub -> pagedJson conn 100 (toListOf values) (parseRepository conn.host) \p -> url conn ("user/repos?per_page=100&page=" <> show p)
  GitLab; Gitea; Bitbucket -> listRepos conn


fetchRepository :: W.HTTP :> es => GitConn -> RepoRef -> Eff es (Either Text GitRepo)
fetchRepository conn r = get_ conn (repoUrl conn r "") <&> (>>= \body -> first toText (AE.eitherDecode body) >>= maybeToRight "The Git host returned incomplete repository details." . parseRepository conn.host)


parseRepository :: GitHost -> AE.Value -> Maybe GitRepo
parseRepository host v = do
  full <- v ^? key (bool "full_name" "path_with_namespace" (host == GitLab)) . _String
  let (owner, name) = splitFullName full
  guard $ not (T.null owner || T.null name)
  let private = case host of
        GitLab -> v ^? key "visibility" . _String /= Just "public"
        Bitbucket -> v ^? key "is_private" . _Bool == Just True
        GitHub; Gitea -> v ^? key "private" . _Bool == Just True
  pure $ GitRepo full name private (fromMaybe "main" $ branchOf host v)


-- | The repository's default branch, or @main@ when the host will not say.
defaultBranchOf :: W.HTTP :> es => GitConn -> RepoRef -> Eff es Text
defaultBranchOf conn r = fromRight "main" <$> fetchDefaultBranch conn r


fetchDefaultBranch :: W.HTTP :> es => GitConn -> RepoRef -> Eff es (Either Text Text)
fetchDefaultBranch conn r = get_ conn (repoUrl conn r "") <&> (>>= maybeToRight "This repository has no default branch. Choose a branch before enabling sync." . branchOf conn.host)


-- | A repository object's default branch, in this host's spelling.
branchOf :: AsValue v => GitHost -> v -> Maybe Text
branchOf h v = case h of
  Bitbucket -> v ^? key "mainbranch" . key "name" . _String
  GitHub; Gitea; GitLab -> dflt
  where
    dflt = v ^? key "default_branch" . _String


-- | Git's own blob hash: @sha1("blob <len>\\0<content>")@.
--
-- The value git stores, and the value GitLab reports as a tree entry's @id@ — which is what
-- lets a locally computed sha survive a round trip through a host that does not return one.
--
-- >>> computeContentSha "hello\n"
-- "ce013625030ba8dba906f756967f9e9ca394464a"
computeContentSha :: ByteString -> Text
computeContentSha content =
  decodeUtf8 $ B16.encode $ BA.convert (hash ("blob " <> show (BS.length content) <> "\0" <> content) :: Digest SHA1)


----------------------------------------------------------------------
-- Webhooks
----------------------------------------------------------------------

-- | An inbound delivery, before we have decided to believe it.
data WebhookReq = WebhookReq
  { event :: Maybe Text
  , signature :: Maybe Text
  -- ^ The host's signature header, whichever one it uses.
  , gitlabToken :: Maybe Text
  -- ^ @X-Gitlab-Token@ — the pre-19.1 plaintext scheme.
  , gitlabWebhookId :: Maybe Text
  , gitlabTimestamp :: Maybe Text
  , body :: ByteString
  }
  deriving stock (Generic)


-- | Is this the push event, in this host's spelling?
--
-- >>> [isPushEvent h (Just e) | (h, e) <- [(GitHub, "push"), (Gitea, "push"), (GitLab, "Push Hook"), (Bitbucket, "repo:push")]] :: [Bool]
-- [True,True,True,True]
--
-- Anything else is a hook we were sent but did not ask for, and a missing header is not a push:
--
-- >>> [isPushEvent GitHub (Just "pull_request"), isPushEvent GitLab (Just "Tag Push Hook"), isPushEvent GitHub Nothing] :: [Bool]
-- [False,False,False]
isPushEvent :: GitHost -> Maybe Text -> Bool
isPushEvent h = (== Just expected)
  where
    expected = case h of
      GitHub; Gitea -> "push"
      GitLab -> "Push Hook"
      Bitbucket -> "repo:push"


-- | The @owner/repo@ a delivery is about.
--
-- Parsed before verification and used only to find the row that holds the secret — never to
-- act on. Each host puts the same fact under a different key:
--
-- >>> parseWebhookRepo GitHub "{\"repository\":{\"full_name\":\"acme/checkout\"}}"
-- Just "acme/checkout"
-- >>> parseWebhookRepo GitLab "{\"project\":{\"path_with_namespace\":\"acme/team/checkout\"}}"
-- Just "acme/team/checkout"
-- >>> parseWebhookRepo Bitbucket "{\"repository\":{\"full_name\":\"acme/checkout\"}}"
-- Just "acme/checkout"
--
-- >>> parseWebhookRepo GitHub "not json"
-- Nothing
parseWebhookRepo :: GitHost -> ByteString -> Maybe Text
parseWebhookRepo h raw = case h of
  GitLab -> raw ^? key "project" . key "path_with_namespace" . _String
  GitHub; Gitea; Bitbucket -> full
  where
    full = raw ^? key "repository" . key "full_name" . _String


-- | The head commit a push delivery announces.
--
-- Kept so the sync job can tell "the host and I agree nothing changed" apart from "the host is
-- answering with a view older than the push it just told me about". Without it the second case
-- looks exactly like the first, and the push is dropped rather than retried.
--
-- GitHub, Gitea and GitLab all name the resulting head, under three different keys. Bitbucket
-- reports per-branch changes instead, so the new head is the first change's @new.target.hash@.
--
-- >>> parseWebhookRevision GitHub "{\"after\":\"abc123\"}"
-- Just "abc123"
-- >>> parseWebhookRevision Gitea "{\"after\":\"abc123\"}"
-- Just "abc123"
-- >>> parseWebhookRevision GitLab "{\"checkout_sha\":\"abc123\"}"
-- Just "abc123"
-- >>> parseWebhookRevision Bitbucket "{\"push\":{\"changes\":[{\"new\":{\"target\":{\"hash\":\"abc123\"}}}]}}"
-- Just "abc123"
--
-- A branch deletion announces the all-zero sha, which is not a revision anything can be
-- fetched at; treating it as one would pin a retry on a commit that cannot exist.
--
-- >>> parseWebhookRevision GitHub "{\"after\":\"0000000000000000000000000000000000000000\"}"
-- Nothing
-- >>> parseWebhookRevision GitHub "not json"
-- Nothing
parseWebhookRevision :: GitHost -> ByteString -> Maybe Text
parseWebhookRevision h raw = mfilter (T.any (/= '0')) $ case h of
  GitHub; Gitea -> after
  GitLab -> raw ^? key "checkout_sha" . _String
  Bitbucket -> raw ^? key "push" . key "changes" . values . key "new" . key "target" . key "hash" . _String
  where
    after = raw ^? key "after" . _String


-- | Only target-branch pushes are import notifications; proposal branches never are.
--
-- >>> webhookTargetsBranch GitHub "main" "{\"ref\":\"refs/heads/monoscope-dashboards\"}"
-- False
-- >>> webhookTargetsBranch GitHub "main" "{\"ref\":\"refs/heads/main\"}"
-- True
webhookTargetsBranch :: GitHost -> Text -> ByteString -> Bool
webhookTargetsBranch host branch body = case host of
  GitHub; Gitea; GitLab -> ref == Just ("refs/heads/" <> branch)
  Bitbucket -> branch `elem` (body ^.. key "push" . key "changes" . values . key "new" . key "name" . _String)
  where
    ref = body ^? key "ref" . _String


-- | Decide whether a delivery really came from the host that owns this repository.
--
-- Three of the four are HMAC-SHA256 over the raw body, differing only in header name and
-- digest encoding. GitLab is the odd one: it signs @id.timestamp.body@ with a key that is the
-- signing token minus its @whsec_@ prefix, base64-decoded, and it may send several
-- space-separated candidate signatures during a key rotation.
--
-- >>> let payload = "{\"repository\":{\"full_name\":\"acme/checkout\"}}"
-- >>> let signed h s = WebhookReq Nothing (Just s) Nothing Nothing Nothing payload
-- >>> verifyWebhook GitHub (Just "s3cret") (signed GitHub ("sha256=" <> hmacHex "s3cret" payload))
-- Right ()
-- >>> verifyWebhook Gitea (Just "s3cret") (signed Gitea (hmacHex "s3cret" payload))
-- Right ()
-- >>> verifyWebhook Bitbucket (Just "s3cret") (signed Bitbucket ("sha256=" <> hmacHex "s3cret" payload))
-- Right ()
--
-- A wrong signature, and a signature that is simply absent, both fail — a row that has a
-- secret is a row that asked to be checked:
--
-- >>> verifyWebhook GitHub (Just "s3cret") (signed GitHub "sha256=deadbeef")
-- Left SignatureMismatch
-- >>> verifyWebhook GitHub (Just "s3cret") (WebhookReq Nothing Nothing Nothing Nothing Nothing payload)
-- Left SignatureMissing
--
-- GitLab signs @id.timestamp.body@, tolerates several candidates during a key rotation, and
-- falls back to the pre-19.1 plaintext token when it sends no signature at all:
--
-- The signature is a fixed vector rather than one recomputed here: a doctest that reruns the
-- implementation only proves it equals itself. This is HMAC-SHA256 of
-- @"d1.1700000000." <> payload@ under @s3cret@, base64-encoded, computed independently.
--
-- >>> let glSig = "LH0LUfiRgkxfloRO3Blb6m2c/eUFLgXkWyqQFBPPiJo="
-- >>> let glReq s = WebhookReq Nothing (Just s) Nothing (Just "d1") (Just "1700000000") payload
-- >>> verifyWebhook GitLab (Just "s3cret") (glReq ("v1," <> glSig))
-- Right ()
--
-- Several candidates arrive space-separated while a signing key is being rotated, and any one
-- of them matching is enough:
--
-- >>> verifyWebhook GitLab (Just "s3cret") (glReq ("v1,rotated v1," <> glSig))
-- Right ()
--
-- The signed message includes the id and timestamp, so the same body replayed under a
-- different delivery id does not verify:
--
-- >>> verifyWebhook GitLab (Just "s3cret") (WebhookReq Nothing (Just ("v1," <> glSig)) Nothing (Just "d2") (Just "1700000000") payload)
-- Left SignatureMismatch
-- >>> verifyWebhook GitLab (Just "s3cret") (glReq "v1,bm90LXJpZ2h0")
-- Left SignatureMismatch
-- >>> verifyWebhook GitLab (Just "tok") (WebhookReq Nothing Nothing (Just "tok") Nothing Nothing payload)
-- Right ()
-- >>> verifyWebhook GitLab (Just "tok") (WebhookReq Nothing Nothing (Just "nope") Nothing Nothing payload)
-- Left SignatureMismatch
--
-- A row with no secret cannot verify anything. That is only reachable for GitHub rows made
-- before secrets were required, and the caller logs it:
--
-- >>> verifyWebhook GitHub Nothing (WebhookReq Nothing Nothing Nothing Nothing Nothing payload)
-- Right ()
verifyWebhook :: GitHost -> Maybe Text -> WebhookReq -> Either WebhookRejection ()
verifyWebhook _ Nothing _ = Right ()
verifyWebhook h (Just secret) req = case h of
  GitHub; Bitbucket -> hmacOf "sha256="
  Gitea -> hmacOf ""
  GitLab -> gitlab
  where
    matches a b = BA.constEq (encodeUtf8 @Text @ByteString a) (encodeUtf8 @Text @ByteString b)
    eq a b = unless (matches a b) $ Left SignatureMismatch

    hmacOf prefix = do
      sig <- maybeToRight SignatureMissing req.signature
      eq sig (prefix <> hmacHex secret req.body)

    -- The signed message is `id.timestamp.body`, so a delivery replayed later fails on the
    -- timestamp even with a valid signature.
    gitlab = case req.signature of
      Just sigHeader -> do
        wid <- maybeToRight WebhookIdMissing req.gitlabWebhookId
        ts <- maybeToRight TimestampMissing req.gitlabTimestamp
        hmacKey <- gitlabKey secret
        let signed = encodeUtf8 (wid <> "." <> ts <> ".") <> req.body
            expected = extractBase64 $ B64.encodeBase64 $ BA.convert (HMAC.hmac hmacKey signed :: HMAC.HMAC SHA256)
            candidates = mapMaybe (T.stripPrefix "v1,") $ T.splitOn " " sigHeader
        unless (any (matches expected) candidates) $ Left SignatureMismatch
      -- Pre-19.1 self-hosted GitLab has only the plaintext token.
      Nothing -> eq (fromMaybe "" req.gitlabToken) secret


-- | Why a delivery was not accepted as coming from the repository's host.
data WebhookRejection = SignatureMissing | WebhookIdMissing | TimestampMissing | MalformedSecret | SecretNotConfigured | SignatureMismatch
  deriving stock (Eq, Show)


webhookRejectionMessage :: WebhookRejection -> Text
webhookRejectionMessage = \case
  SignatureMissing -> "signature required but not provided"
  WebhookIdMissing -> "webhook-id required but not provided"
  TimestampMissing -> "webhook-timestamp required but not provided"
  MalformedSecret -> "webhook secret is not valid base64"
  SecretNotConfigured -> "GitHub App webhook secret is not configured"
  SignatureMismatch -> "invalid signature"


-- | GitLab signing keys are handed out as @whsec_<base64>@; the HMAC key is the decoded bytes.
gitlabKey :: Text -> Either WebhookRejection ByteString
gitlabKey secret = case T.stripPrefix "whsec_" secret of
  Nothing -> Right $ encodeUtf8 secret
  Just b64 -> first (const MalformedSecret) $ B64.decodeBase64Untyped (encodeUtf8 b64)


-- | HMAC-SHA256 of a body under a secret, hex-encoded — the shape GitHub, Gitea and Bitbucket
-- all use.
hmacHex :: Text -> ByteString -> Text
hmacHex secret payload = decodeUtf8 $ B16.encode $ BA.convert (HMAC.hmac (encodeUtf8 secret :: ByteString) payload :: HMAC.HMAC SHA256)
