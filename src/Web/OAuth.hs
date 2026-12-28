-- | OAuth 2.1 authorization server for remote MCP clients (Claude, ChatGPT, Cursor, VS Code, …).
--
-- A client registers itself (RFC 7591), sends the member through 'authorizeH' with PKCE, and
-- trades the code for tokens at 'tokenH'. Consent mints a persistent session pinned to one
-- project, so an access token is that session: revoking it, its idle expiry and the member's
-- current role all apply. Tokens are honoured only at the MCP endpoint ('Web.Auth.apiKeyAuthHandler').
-- Consent may instead name the member's self-hosted instance: that grant's calls are relayed ('mcpRelay').
module Web.OAuth (
  ProtectedResource,
  AuthServerMetadata,
  protectedResourceH,
  authServerMetadataH,
  ClientRegistration,
  RegisteredClient,
  registerH,
  TokenRequest,
  TokenResponse,
  tokenH,
  revokeH,
  AuthorizeRequest (..),
  Consent,
  authorizeH,
  authorizePostH,
  mcpRelay,
) where

import Control.Exception.Safe qualified as Safe
import Control.Lens ((?~), (^.))
import Data.Aeson qualified as AE
import Data.Base64.Types qualified as B64T
import Data.ByteString qualified as BS
import Data.ByteString.Builder (byteString)
import Data.CaseInsensitive qualified as CI
import Data.Effectful.Hasql qualified as EHasql
import Data.Effectful.UUID (UUIDEff, genUUID)
import Data.Effectful.Wreq qualified as W
import Data.List qualified as L
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Deriving.Aeson.Stock qualified as DAE
import Effectful (Eff, IOE, runEff, (:>))
import Effectful.Error.Static (throwError)
import Effectful.Exception (throwIO, try)
import Effectful.Reader.Static (asks)
import Effectful.Time (currentTime)
import Hasql.Interpolate qualified as HI
import Log qualified
import Lucid
import Models.Apis.PrometheusScrapeConfigs qualified as PromCfg
import Models.Projects.Activation qualified as Activation
import Models.Projects.ProjectApiKeys (decryptSecret, encryptSecret)
import Models.Projects.Projects qualified as Projects
import Network.HTTP.Client qualified as HC
import Network.HTTP.Types (hAuthorization, renderSimpleQuery, status401, status413, status502, statusCode)
import Network.URI (URI (..), URIAuth (..), parseURI)
import Network.Wai qualified as Wai
import Network.Wreq qualified as Wreq
import OpenTelemetry.Attributes qualified as OA
import Pkg.Metrics qualified as Metrics
import Relude hiding (asks)
import Servant (Header, Headers, NoContent (..), addHeader)
import Servant.Server (ServerError (..), err400, err401, err422)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Types (ATAuthCtx, ATBaseCtx)
import Utils (faSprite_, hmacSha256Hex, safeScrapeUrl)
import Web.Auth (basicCredential, bearerProjects, isAppUrl, mcpChallenge, mcpPath, mcpResource, mcpScope, oauthTokenPrefix, plainPage_, standaloneSession, stripBearer, tokenDigest)
import Web.FormUrlEncoded (Form, FromForm (..), ToForm (..), defaultFormOptions, genericFromForm, genericToForm, parseMaybe)
import Web.FormUrlEncoded qualified as Form
import Web.Wire qualified as Wire
import "base64" Data.ByteString.Base64.URL qualified as B64URL


data ProtectedResource = ProtectedResource
  { resource :: Text
  , authorizationServers :: [Text]
  , scopesSupported :: [Text]
  , bearerMethodsSupported :: [Text]
  , resourceName :: Text
  , resourceDocumentation :: Text
  }
  deriving stock (Generic)
  deriving (AE.ToJSON) via DAE.Snake ProtectedResource


data AuthServerMetadata = AuthServerMetadata
  { issuer :: Text
  , authorizationEndpoint :: Text
  , tokenEndpoint :: Text
  , registrationEndpoint :: Text
  , revocationEndpoint :: Text
  , responseTypesSupported :: [Text]
  , grantTypesSupported :: [Text]
  , codeChallengeMethodsSupported :: [Text]
  , tokenEndpointAuthMethodsSupported :: [Text]
  , revocationEndpointAuthMethodsSupported :: [Text]
  , scopesSupported :: [Text]
  , authorizationResponseIssParameterSupported :: Bool
  , serviceDocumentation :: Text
  }
  deriving stock (Generic)
  deriving (AE.ToJSON) via DAE.Snake AuthServerMetadata


supportedGrants :: [Text]
supportedGrants = ["authorization_code", "refresh_token"]


-- | The issuer is the bare host: clients compare it byte for byte with @authorization_servers@.
issuerOf :: EnvConfig -> Text
issuerOf cfg = T.dropWhileEnd (== '/') cfg.hostUrl


docsUrl :: Text
docsUrl = "https://monoscopehq.com/docs/ai/mcp/"


-- | RFC 9728, at the root and at the MCP path (the 'CaptureAll' suffix): there is one resource,
-- named on the host the client called.
protectedResourceH :: [Text] -> Maybe Text -> ATBaseCtx ProtectedResource
protectedResourceH _ host =
  asks @AuthContext (.config) <&> \cfg ->
    ProtectedResource{resource = mcpResource cfg.hostUrl host, authorizationServers = [issuerOf cfg], scopesSupported = [mcpScope], bearerMethodsSupported = ["header"], resourceName = "Monoscope", resourceDocumentation = docsUrl}


-- | RFC 8414. Advertising the @iss@ response parameter binds us to send it on every redirect.
authServerMetadataH :: [Text] -> ATBaseCtx AuthServerMetadata
authServerMetadataH _ =
  asks @AuthContext (.config) <&> \cfg ->
    let at = (issuerOf cfg <>)
     in AuthServerMetadata
          { issuer = issuerOf cfg
          , authorizationEndpoint = at "/oauth/authorize"
          , tokenEndpoint = at "/oauth/token"
          , registrationEndpoint = at "/oauth/register"
          , revocationEndpoint = at "/oauth/revoke"
          , responseTypesSupported = ["code"]
          , grantTypesSupported = supportedGrants
          , codeChallengeMethodsSupported = ["S256"]
          , tokenEndpointAuthMethodsSupported = ["none"]
          , revocationEndpointAuthMethodsSupported = ["none"]
          , scopesSupported = [mcpScope]
          , authorizationResponseIssParameterSupported = True
          , serviceDocumentation = docsUrl
          }


data ClientRegistration = ClientRegistration {redirectUris :: [Text], clientName :: Maybe Text}
  deriving stock (Generic)
  deriving (AE.FromJSON) via DAE.Snake ClientRegistration


data RegisteredClient = RegisteredClient
  { clientId :: UUID.UUID
  , clientName :: Text
  , redirectUris :: [Text]
  , tokenEndpointAuthMethod :: Text
  , grantTypes :: [Text]
  , responseTypes :: [Text]
  , clientIdIssuedAt :: Int
  }
  deriving stock (Generic)
  deriving (AE.ToJSON) via DAE.Snake RegisteredClient


-- | RFC 7591 for public clients: anyone may register, so the stored metadata is bounded.
registerH :: ClientRegistration -> ATBaseCtx RegisteredClient
registerH reg = do
  unless (length reg.redirectUris `elem` [1 .. 10] && all validRedirect reg.redirectUris) $ throwError $ refuse InvalidRedirectUris
  clientId <- genUUID
  issuedAt <- floor . utcTimeToPOSIXSeconds <$> currentTime
  let clientName = maybe "MCP client" (T.take 100) $ mfilter (not . T.null) (T.strip <$> reg.clientName)
  EHasql.interpExecute_ [HI.sql| INSERT INTO users.oauth_clients (client_id, client_name, redirect_uris) VALUES (#{clientId}, #{clientName}, #{V.fromList reg.redirectUris}) |]
  pure RegisteredClient{redirectUris = reg.redirectUris, tokenEndpointAuthMethod = "none", grantTypes = supportedGrants, responseTypes = ["code"], clientIdIssuedAt = issuedAt, ..}


-- | https anywhere, plain http only to loopback (RFC 8252), or a desktop app's own scheme
-- (@cursor://…@); never a scheme a browser would run, and never a fragment. Schemes are case-insensitive (RFC 3986 §3.1).
--
-- >>> map validRedirect ["https://claude.ai/api/mcp/auth_callback", "http://127.0.0.1:33418/callback", "http://localhost/cb", "cursor://anysphere.cursor-mcp/oauth/callback"]
-- [True,True,True,True]
-- >>> map validRedirect ["http://evil.test/cb", "javascript:alert(1)", "data:text/html,x", "https://x.test/cb#f", "https:///nohost", "not a uri"]
-- [False,False,False,False,False,False]
-- >>> map validRedirect ["HTTPS://claude.ai/cb", "HTTP://127.0.0.1/cb", "HTTP://evil.test/cb", "JavaScript:alert(1)", "HTTPS:///nohost"]
-- [True,True,False,False,False]
validRedirect :: Text -> Bool
validRedirect u = T.length u <= 2000 && maybe False ok (parseURI $ toString u)
  where
    ok uri =
      null uri.uriFragment && case T.toLower (toText uri.uriScheme) of
        "https:" -> not (all (null . (.uriRegName)) uri.uriAuthority)
        "http:" -> any (loopback . (.uriRegName)) uri.uriAuthority
        scheme -> scheme `notElem` ["javascript:", "data:", "file:", "vbscript:", "blob:", "about:", "ftp:", "ws:", "wss:"]


loopback :: String -> Bool
loopback = (`elem` ["localhost", "127.0.0.1", "[::1]"])


-- | Exact match, except that a loopback redirect may use any port (RFC 8252 §7.3).
--
-- >>> redirectMatches "http://127.0.0.1/callback" "http://127.0.0.1:54321/callback"
-- True
-- >>> map (redirectMatches "https://claude.ai/api/mcp/auth_callback") ["https://claude.ai/api/mcp/auth_callback", "https://claude.ai:8443/api/mcp/auth_callback", "https://claude.ai/api/mcp/auth_callback?x=1"]
-- [True,False,False]
redirectMatches :: Text -> Text -> Bool
redirectMatches registered given = registered == given || maybe False (uncurry (==)) (bitraverse portless portless (registered, given))
  where
    portless t = parseURI (toString t) >>= \uri -> uri.uriAuthority >>= \a -> guard (loopback a.uriRegName) $> show @Text uri{uriAuthority = Just a{uriPort = ""}}


-- | The authorization request (RFC 6749 §4.1.1 + PKCE), as query parameters and as the consent form's hidden fields.
data AuthorizeRequest = AuthorizeRequest
  { responseType :: Maybe Text
  , clientId :: Maybe Text
  , redirectUri :: Maybe Text
  , state :: Maybe Text
  , codeChallenge :: Maybe Text
  , codeChallengeMethod :: Maybe Text
  , scope :: Maybe Text
  , resource :: Maybe Text
  }
  deriving stock (Generic)


instance FromForm AuthorizeRequest where fromForm = genericFromForm snakeForm


instance ToForm AuthorizeRequest where toForm = genericToForm snakeForm


snakeForm :: Form.FormOptions
snakeForm = defaultFormOptions{Form.fieldLabelModifier = AE.camelTo2 '_'}


-- | A request that names a known client and one of its redirects: from here on errors go back to the client.
data Authorization = Authorization {clientId :: UUID.UUID, clientName :: Text, redirectUri :: Text, state :: Maybe Text, challenge :: Text}


-- | Why an authorization stops. Until the redirect matches the client's registration there is nowhere
-- to send the member; after, the client may hear why at 'backUrl', once the member chooses to go there.
data AuthorizeRefusal = Unredirectable PageRefusal | BackToClient {reason :: OAuthError, destination :: Text, backUrl :: Text}


data PageRefusal = UnknownClient | RedirectMismatch


validate :: AuthorizeRequest -> ATAuthCtx (Either AuthorizeRefusal Authorization)
validate req = runExceptT do
  cfg <- lift $ asks @AuthContext (.config)
  client <- lift $ join <$> forM (UUID.fromText =<< req.clientId) \cid -> fmap (cid,) <$> EHasql.interpOne @(Text, V.Vector Text) [HI.sql| SELECT client_name, redirect_uris FROM users.oauth_clients WHERE client_id = #{cid} |]
  (cid, (clientName, uris)) <- hoistEither $ maybeToRight (Unredirectable UnknownClient) client
  redirectUri <- hoistEither $ maybeToRight (Unredirectable RedirectMismatch) case (req.redirectUri, V.toList uris) of
    (Nothing, [only]) -> Just only
    (Just r, registered) | any (`redirectMatches` r) registered -> Just r
    _ -> Nothing
  -- Clients registered before a rule changed are held to it here.
  unless (validRedirect redirectUri) $ hoistEither $ Left $ Unredirectable RedirectMismatch
  let back reason = BackToClient{reason, destination = destinationOf redirectUri, backUrl = redirectTo cfg redirectUri req.state (errorParams reason)}
      check ok e = unless ok $ hoistEither $ Left $ back e
  check (req.responseType == Just "code") UnsupportedResponseType
  check (all (isAppUrl mcpPath cfg.hostUrl) req.resource) InvalidTarget
  challenge <- hoistEither $ maybeToRight (back PkceRequired) $ mfilter (const $ req.codeChallengeMethod == Just "S256") req.codeChallenge
  pure Authorization{clientId = cid, state = req.state, ..}


-- | Where a redirect leads, as the member reads it: the scheme tells a website from an app that claimed a scheme.
--
-- >>> map destinationOf ["https://claude.ai/api/mcp/auth_callback", "http://127.0.0.1:33418/callback", "HTTPS://user@evil.test:8443/claude.ai", "cursor://anysphere.cursor-mcp/oauth/callback", "app:/callback"]
-- ["https://claude.ai","http://127.0.0.1:33418, an app on this device","https://evil.test:8443","cursor://anysphere.cursor-mcp, an app on this device","app:, an app on this device"]
destinationOf :: Text -> Text
destinationOf u = maybe u named $ parseURI $ toString u
  where
    named uri =
      let scheme = T.toLower $ toText uri.uriScheme
       in scheme <> foldMap (\a -> "//" <> toText (a.uriRegName <> a.uriPort)) uri.uriAuthority <> bool ", an app on this device" "" (scheme == "https:")


-- | The client's redirect with response parameters; @iss@ always (RFC 9207), as the metadata promises.
redirectTo :: EnvConfig -> Text -> Maybe Text -> [(Text, Text)] -> Text
redirectTo cfg uri st params = uri <> bool "?" "&" ("?" `T.isInfixOf` uri) <> decodeUtf8 (renderSimpleQuery False [(encodeUtf8 k, encodeUtf8 v) | (k, v) <- params <> foldMap (one . ("state",)) st <> [("iss", issuerOf cfg)]])


-- | What the consent page shows: the request to allow, or why there is none. @relay@ is a refused
-- self-hosted attempt: the instance URL as entered (never the key) and why.
data Consent
  = Ask {request :: AuthorizeRequest, clientName :: Text, destination :: Text, email :: Text, projects :: [Projects.Project], relay :: Maybe (Text, RelayRefusal)}
  | Unanswerable PageRefusal
  | Malformed {reason :: OAuthError, destination :: Text, backUrl :: Text}
  | SignInFirst


instance ToHtml Consent where
  toHtmlRaw = toHtml
  toHtml consent = plainPage_ "Connect an MCP client" case consent of
    Unanswerable UnknownClient -> refusal "This MCP client is not registered with Monoscope. Remove the connector, add it again and retry."
    Unanswerable RedirectMismatch -> refusal "The redirect address does not match the client's registration."
    Malformed{..} -> do
      let (_, _, description) = oauthError reason
      refusal $ "This MCP client sent a request Monoscope cannot accept. " <> description <> "."
      a_ [href_ backUrl, class_ "link mt-4 inline-block text-sm"] $ "Return to " <> toHtml destination
    SignInFirst -> refusal "Sign in to Monoscope to connect an MCP client."
    Ask{..} -> do
      heading $ "Connect " <> clientName <> " to Monoscope"
      p_ [class_ "mt-2 text-sm text-textWeak"] $ "Signed in as " >> span_ [class_ "font-medium text-textStrong"] (toHtml email)
      p_ [class_ "mt-4 text-sm text-textWeak text-pretty"] "It can search telemetry and read issues, monitors and dashboards in what you pick, and make the changes your role there allows."
      form_ [method_ "POST", action_ "/oauth/authorize", class_ "mt-6"] do
        forM_ (Form.toListStable $ toForm request) \(k, v) -> input_ [type_ "hidden", name_ k, value_ v]
        fieldset_ do
          legend_ [class_ "mb-2 text-sm font-medium text-textStrong"] "Project"
          if null projects
            then p_ [class_ "text-sm text-textWeak"] $ "No cloud project yet. " >> a_ [href_ "/p/new", class_ "link"] "Create a project" >> " or use a self-hosted instance."
            else div_ [class_ "max-h-72 divide-y divide-strokeWeak overflow-y-auto rounded-xl ring-1 ring-strokeWeak"] do
              forM_ (zip [0 :: Int ..] projects) \(i, pr) -> label_ [class_ "flex cursor-pointer items-center gap-3 px-3 py-2.5 hover:bg-fillHover has-[:checked]:bg-fillSelected"] do
                input_ $ [type_ "radio", class_ "radio radio-sm radio-primary", name_ "project_id", value_ pr.id.toText, required_ ""] <> [checked_ | i == 0, isNothing relay]
                span_ [class_ "truncate text-sm"] $ toHtml pr.title
          unless (null projects) $ label_ [class_ "mt-3 flex cursor-pointer items-center gap-3 rounded-xl px-3 py-2.5 ring-1 ring-strokeWeak hover:bg-fillHover has-[:checked]:bg-fillSelected"] do
            input_ [type_ "radio", class_ "radio radio-sm radio-primary", name_ "project_id", value_ "all", required_ ""]
            span_ [class_ "text-sm"] do
              "All my projects"
              span_ [class_ "block text-xs text-textWeak"] "Including any you join later. You can also add your other Monoscope accounts."
          div_ [class_ "group mt-3 rounded-xl px-3 py-2.5 ring-1 ring-strokeWeak has-[:checked]:bg-fillSelected"] do
            label_ [class_ "flex cursor-pointer items-center gap-3"] do
              input_ $ [type_ "radio", class_ "radio radio-sm radio-primary", name_ "project_id", value_ "self_hosted", required_ ""] <> [checked_ | null projects || isJust relay]
              span_ [class_ "text-sm"] "Use self-hosted"
            div_ [class_ "mt-3 hidden space-y-2 group-has-[:checked]:block"] do
              input_ [type_ "url", name_ "instance_url", value_ (maybe "" fst relay), placeholder_ "https://monoscope.example.com", class_ "input input-sm w-full", autocomplete_ "off", term "aria-label" "Instance URL"]
              input_ [type_ "password", name_ "api_key", placeholder_ "API key from that instance", class_ "input input-sm w-full", autocomplete_ "off", term "aria-label" "API key"]
              whenJust relay \(_, why) -> p_ [class_ "text-sm text-textError", role_ "alert"] $ toHtml $ relayMessage why
        div_ [class_ "mt-5 flex items-start gap-2 rounded-lg bg-fillWarning/10 p-3 text-sm text-textWarning", role_ "note"] do
          faSprite_ "triangle-exclamation" "solid" "mt-0.5 size-4 shrink-0"
          span_ $ "You will be sent back to " <> toHtml destination <> ". Allow only if you started this connection."
        div_ [class_ "mt-6 grid grid-cols-2 gap-3"] do
          button_ [type_ "submit", name_ "decision", value_ "deny", class_ "btn btn-ghost ring-1 ring-strokeWeak"] "Deny"
          button_ [type_ "submit", name_ "decision", value_ "allow", class_ "btn btn-primary"] "Allow"
    where
      heading :: Monad m => Text -> HtmlT m ()
      heading = h1_ [class_ "text-xl font-semibold text-textStrong text-balance"] . toHtml
      refusal :: Monad m => Text -> HtmlT m ()
      refusal message = heading "Connect to Monoscope" >> p_ [class_ "mt-2 text-sm text-textError"] (toHtml message)


-- | The consent page. Framing is refused, so another site cannot overlay the Allow button. Anyone may
-- register a client, so opening this URL never redirects: only a member's own click leaves for the client.
authorizeH :: AuthorizeRequest -> ATAuthCtx (Headers '[Header "Content-Security-Policy" Text, Header "X-Frame-Options" Text] Consent)
authorizeH req = do
  sess <- Projects.getSession
  addHeader "frame-ancestors 'none'" . addHeader "DENY" <$> do
    validate req <&> \case
      Left (Unredirectable refusal) -> Unanswerable refusal
      _ | Projects.isDemoGuest sess.user -> SignInFirst
      Left BackToClient{..} -> Malformed{..}
      Right a -> consentFor sess req a Nothing


consentFor :: Projects.Session -> AuthorizeRequest -> Authorization -> Maybe (Text, RelayRefusal) -> Consent
consentFor sess req a relay = Ask{request = req, clientName = a.clientName, destination = destinationOf a.redirectUri, email = CI.original sess.user.email, projects = V.toList sess.persistentSession.projects.getProjects, relay}


-- | What a grant answers for: one of the member's projects, all of them, or a self-hosted origin and its sealed key.
data GrantTarget = CloudProject Projects.ProjectId | AllProjects | Relay Text Text


-- | Allow mints the session and a ten-minute code; Deny answers @access_denied@. Either way the client
-- hears back, except that a self-hosted instance that fails its check re-renders the page saying why.
authorizePostH :: Form -> ATAuthCtx (Headers '[Header "Location" Text] NoContent)
authorizePostH form = do
  req <- either (const $ throwError err400) pure $ fromForm form
  sess <- Projects.getSession
  cfg <- asks @AuthContext (.config)
  validate req >>= \case
    Left refusal@BackToClient{} -> pure $ addHeader refusal.backUrl NoContent
    Left (Unredirectable _) -> throwError err400
    Right a -> do
      let back = pure . flip addHeader NoContent . redirectTo cfg a.redirectUri a.state
          field k = join $ rightToMaybe $ parseMaybe @Text k form
          instanceUrl = fold $ field "instance_url"
          refused why = throwError err422{errBody = renderBS $ toHtml $ consentFor sess req a (Just (instanceUrl, why)), errHeaders = [("Content-Type", "text/html; charset=utf-8"), ("Content-Security-Policy", "frame-ancestors 'none'"), ("X-Frame-Options", "DENY")]}
      target <- case field "project_id" of
        _ | field "decision" /= Just "allow" || Projects.isDemoGuest sess.user -> pure Nothing
        Just "self_hosted" -> connectRelay instanceUrl (fold $ field "api_key") >>= either refused (pure . Just . uncurry Relay)
        Just "all" -> pure $ Just AllProjects
        choice -> pure $ CloudProject <$> mfilter (\pid -> any ((== pid) . (.id)) sess.persistentSession.projects.getProjects) (Projects.projectIdFromText =<< choice)
      issued <- forM target \t -> do
        let (kind :: Text, projectId, allProjects, relayUrl, relayKey) = case t of
              CloudProject pid -> ("project", Just pid, False, Nothing, Nothing)
              AllProjects -> ("all_projects", Nothing, True, Nothing, Nothing)
              Relay origin key -> ("relay", Nothing, False, Just origin, Just key)
        sessId <- Projects.newSession (basicCredential cfg) sess.user.id
        code <- newToken "msc_"
        grantId <- genUUID
        EHasql.interpExecute_
          [HI.sql| INSERT INTO users.oauth_grants (id, client_id, session_id, project_id, all_projects, relay_url, relay_key, redirect_uri, code_challenge, code_hash, code_expires_at)
                   VALUES (#{grantId}, #{a.clientId}, #{sessId}, #{projectId}, #{allProjects}, #{relayUrl}, #{relayKey}, #{a.redirectUri}, #{a.challenge}, #{tokenDigest code}, now() + interval '10 minutes') |]
        Metrics.bump Metrics.mcpOAuthGrants [("kind", OA.toAttribute kind)]
        pure code
      back $ maybe (errorParams AccessDenied) (one . ("code",)) issued


-- | Why a self-hosted instance was not connected.
data RelayRefusal = NotHttpsOrigin | InternalHost | KeyRefused | TooOld | Unreachable
  deriving stock (Eq, Show)


relayMessage :: RelayRefusal -> Text
relayMessage = \case
  NotHttpsOrigin -> "Enter the instance's https address without a path, such as https://monoscope.example.com."
  InternalHost -> "That address is private or local. Monoscope cloud can only reach a public https instance."
  KeyRefused -> "The instance refused this API key. Create one in the instance's project settings, under API keys."
  TooOld -> "The instance did not answer /api/v1/me. It may be too old: it must serve /api/v1/mcp (Monoscope v0.6.20 or later)."
  Unreachable -> "Could not reach the instance. It must be public and serve https with a valid certificate."


-- | A self-hosted instance as an https origin whose literal host is not internal. The name is vetted
-- again on every connect by 'tenantManager', which refuses internal answers and dials the address it vetted.
--
-- >>> map relayOrigin ["https://Monoscope.Example.com/", " https://monoscope.example.com:8443 "]
-- [Right "https://monoscope.example.com",Right "https://monoscope.example.com:8443"]
-- >>> map relayOrigin ["http://monoscope.example.com", "https://user:pw@monoscope.example.com", "https://monoscope.example.com/app", "https://monoscope.example.com/?x=1", "https://monoscope.example.com/#x", "monoscope.example.com", "https://"]
-- [Left NotHttpsOrigin,Left NotHttpsOrigin,Left NotHttpsOrigin,Left NotHttpsOrigin,Left NotHttpsOrigin,Left NotHttpsOrigin,Left NotHttpsOrigin]
-- >>> map relayOrigin ["https://127.0.0.1", "https://localhost", "https://10.1.2.3", "https://172.16.0.1", "https://192.168.1.1", "https://100.64.0.1", "https://169.254.169.254", "https://224.0.0.1", "https://0.0.0.0", "https://2130706433"]
-- [Left InternalHost,Left InternalHost,Left InternalHost,Left InternalHost,Left InternalHost,Left InternalHost,Left InternalHost,Left InternalHost,Left InternalHost,Left InternalHost]
-- >>> map relayOrigin ["https://[::1]", "https://[::]", "https://[fd00::1]", "https://[fe80::1]", "https://[ff02::1]", "https://[::ffff:10.0.0.1]", "https://[2606:4700::1111]"]
-- [Left InternalHost,Left InternalHost,Left InternalHost,Left InternalHost,Left InternalHost,Left InternalHost,Right "https://[2606:4700::1111]"]
relayOrigin :: Text -> Either RelayRefusal Text
relayOrigin raw = do
  let u = T.strip raw
  uri <- maybeToRight NotHttpsOrigin $ parseURI $ toString u
  auth <- maybeToRight NotHttpsOrigin uri.uriAuthority
  unless (uri.uriScheme == "https:" && null auth.uriUserInfo && not (null auth.uriRegName) && uri.uriPath `elem` ["", "/"] && null uri.uriQuery && null uri.uriFragment) $ Left NotHttpsOrigin
  unless (safeScrapeUrl u) $ Left InternalHost
  pure $ "https://" <> T.toLower (toText auth.uriRegName) <> toText auth.uriPort


-- | The instance must accept the key at @/api/v1/me@, served since the release that added @/api/v1/mcp@;
-- then the key is sealed for storage. Yields the origin and the sealed key.
connectRelay :: Text -> Text -> ATAuthCtx (Either RelayRefusal (Text, Text))
connectRelay rawUrl rawKey = runExceptT do
  origin <- hoistEither $ relayOrigin rawUrl
  let key = T.strip rawKey
  when (T.null key) $ hoistEither $ Left KeyRefused
  ctx <- lift $ asks @AuthContext id
  -- Only the status matters: 'probeManager' stops reading the body at 1 MiB.
  let opts = PromCfg.prometheusScrapeOpts ctx.probeManager (Just $ "Bearer " <> key) & Wreq.checkResponse ?~ (\_ _ -> pass)
  answer <- lift $ try @HC.HttpException $ W.getWith opts $ toString $ origin <> "/api/v1/me"
  hoistEither case (^. Wreq.responseStatus . Wreq.statusCode) <$> answer of
    Right 200 -> Right ()
    Right s | s `elem` [401, 403] -> Left KeyRefused
    Right 404 -> Left TooOld
    _ -> Left Unreachable
  lift $ (origin,) <$> (encryptSecret (encodeUtf8 ctx.config.apiKeyEncryptionSecretKey) (encodeUtf8 key) >>= either throwIO pure)


-- | 244 random bits behind a prefix that says what the secret is.
newToken :: UUIDEff :> es => Text -> Eff es Text
newToken prefix = (prefix <>) . T.filter (/= '-') . mconcat <$> replicateM 2 (UUID.toText <$> genUUID)


data TokenRequest = TokenRequest
  { grantType :: Text
  , code :: Maybe Text
  , redirectUri :: Maybe Text
  , clientId :: Maybe Text
  , codeVerifier :: Maybe Text
  , refreshToken :: Maybe Text
  , resource :: Maybe Text
  }
  deriving stock (Generic)


instance FromForm TokenRequest where fromForm = genericFromForm snakeForm


data TokenResponse = TokenResponse {accessToken :: Text, tokenType :: Text, expiresIn :: Int, refreshToken :: Text, scope :: Text}
  deriving stock (Generic)
  deriving (AE.ToJSON) via DAE.Snake TokenResponse


-- | The access and refresh tokens that replace @spent@: derived from it and the grant's stored salt, so for a
-- minute a client that lost the answer can be given the same pair, which neither the database nor the spent
-- token yields alone. A grant's refresh tokens share their first half, the family.
successors :: Text -> Text -> (Text, Text)
successors spent salt = (oauthTokenPrefix <> derive "access", refreshPrefix <> fromMaybe (T.take 32 fresh) (refreshFamily spent) <> T.drop 32 fresh)
  where
    fresh = derive "refresh"
    derive kind = hmacSha256Hex spent $ encodeUtf8 $ kind <> salt


refreshPrefix :: Text
refreshPrefix = "msr_"


-- | What every refresh token of one grant starts with, so one that was already spent is recognized however old.
--
-- >>> let r1 = snd (successors "msc_code" "1"); r2 = snd (successors r1 "2")
-- >>> (r1 /= r2, isJust (refreshFamily r1), refreshFamily r1 == refreshFamily r2, map refreshFamily ["msc_code", "msr_short"])
-- (True,True,True,[Nothing,Nothing])
refreshFamily :: Text -> Maybe Text
refreshFamily = fmap (T.take 32) . mfilter ((== 64) . T.length) . T.stripPrefix refreshPrefix


-- | Code exchange (PKCE-checked, single use) and refresh, both rotating every secret in one
-- UPDATE. A refresh outlives neither its session's idle limit nor a revocation. Within a minute the last
-- spent refresh token yields its successors again; any other spent one is in two hands, so its grant ends (OAuth 2.1 §4.3.1).
tokenH :: TokenRequest -> ATBaseCtx (Headers '[Header "Cache-Control" Text] TokenResponse)
tokenH req = do
  cfg <- asks @AuthContext (.config)
  unless (all (isAppUrl mcpPath cfg.hostUrl) req.resource) $ throwError $ refuse InvalidTarget
  cid <- maybe (throwError $ refuse InvalidClient) pure (UUID.fromText =<< req.clientId)
  let required k = maybe (throwError $ refuse $ Missing k) pure
  -- Both grants rotate every secret in one UPDATE; only which row they may rotate differs.
  (spent, redeemable) <- case req.grantType of
    "authorization_code" -> do
      code <- required "code" req.code
      verifier <- required "code_verifier" req.codeVerifier
      redirectUri <- required "redirect_uri" req.redirectUri
      pure (code, [HI.sql| code_hash = #{tokenDigest code} AND code_expires_at > now() AND redirect_uri = #{redirectUri} AND code_challenge = #{pkceChallenge verifier} |])
    "refresh_token" -> do
      old <- required "refresh_token" req.refreshToken
      pure
        ( old
        , [HI.sql| refresh_hash = #{tokenDigest old} AND session_id IN (SELECT id FROM users.persistent_sessions WHERE updated_at > now() - make_interval(days => #{Projects.sessionMaxAgeDays}::int)
                               AND (#{basicCredential cfg}::bytea IS NULL OR basic_credential = #{basicCredential cfg})) |]
        )
    _ -> throwError $ refuse UnsupportedGrantType
  salt <- newToken ""
  let (access, refresh) = successors spent salt
      family = tokenDigest <$> refreshFamily spent
      answer (accessToken, refreshToken) expiresIn = pure $ addHeader "no-store" TokenResponse{tokenType = "Bearer", scope = mcpScope, ..}
  rotated <-
    EHasql.interpOne @(Maybe Projects.ProjectId, Bool)
      [HI.sql| UPDATE users.oauth_grants SET code_hash = NULL, access_hash = #{tokenDigest access}, access_expires_at = now() + make_interval(secs => #{accessTtlSeconds}::int), refresh_hash = #{tokenDigest refresh},
                 refresh_family = #{tokenDigest <$> refreshFamily refresh}, spent_refresh_hash = #{tokenDigest spent <$ family}, rotation_salt = #{salt}, rotated_at = now()
               WHERE client_id = #{cid} AND ^{redeemable} RETURNING project_id, all_projects |]
  case rotated of
    Just (projectM, allProjects) -> do
      -- A relay grant has no cloud project to record.
      reached <- if allProjects then foldMap (mapMaybe (\(p :: Wire.ProjectInfo) -> Projects.projectIdFromText p.id)) <$> bearerProjects access else pure $ maybeToList projectM
      void $ Activation.recordActivationMilestones Activation.McpConnected Nothing $ V.fromList reached
      answer (access, refresh) accessTtlSeconds
    Nothing ->
      EHasql.interpOne
        [HI.sql| SELECT rotation_salt, extract(epoch FROM access_expires_at - now())::bigint FROM users.oauth_grants
                                WHERE client_id = #{cid} AND #{family}::bytea IS NOT NULL AND spent_refresh_hash = #{tokenDigest spent} AND rotated_at > now() - interval '1 minute' |]
        >>= \case
          Just (lastSalt, expiresIn) -> answer (successors spent lastSalt) expiresIn
          Nothing -> do
            ended <- EHasql.interpExecute [HI.sql| DELETE FROM users.persistent_sessions WHERE id IN (SELECT session_id FROM users.oauth_grants WHERE client_id = #{cid} AND refresh_family = #{family} AND refresh_hash <> #{tokenDigest spent}) |]
            when (ended > 0) $ Log.logInfo "MCP OAuth grant ended: a spent refresh token was used again" ("client_id" :: Text, cid)
            throwError $ refuse InvalidGrant


accessTtlSeconds :: Int
accessTtlSeconds = 3600


-- | RFC 7636 S256: unpadded base64url of the verifier's SHA-256.
--
-- >>> pkceChallenge "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk"
-- "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"
pkceChallenge :: Text -> Text
pkceChallenge = B64T.extractBase64 . B64URL.encodeBase64Unpadded . tokenDigest


-- | RFC 7009: revoking either token ends the grant's session; unknown tokens are not an error.
revokeH :: Form -> ATBaseCtx NoContent
revokeH form = do
  forM_ (join $ rightToMaybe $ parseMaybe @Text "token" form) \t ->
    EHasql.interpExecute_ [HI.sql| DELETE FROM users.persistent_sessions WHERE id IN (SELECT session_id FROM users.oauth_grants WHERE access_hash = #{tokenDigest t} OR refresh_hash = #{tokenDigest t}) |]
  pure NoContent


-- | The RFC 6749 errors this server answers, sent as JSON (RFC 6749 §5.2, RFC 7591 §3.2.2) or as redirect parameters.
data OAuthError = InvalidRedirectUris | InvalidTarget | InvalidClient | Missing Text | PkceRequired | UnsupportedResponseType | UnsupportedGrantType | InvalidGrant | AccessDenied


-- | The status a JSON answer carries, and the code and description either way.
oauthError :: OAuthError -> (ServerError, Text, Text)
oauthError = \case
  InvalidRedirectUris -> (err400, "invalid_redirect_uri", "redirect_uris must hold 1 to 10 https, loopback http or app-scheme URIs without fragments")
  InvalidTarget -> (err400, "invalid_target", "resource must be the Monoscope MCP endpoint")
  InvalidClient -> (err401, "invalid_client", "client_id is required")
  Missing field -> (err400, "invalid_request", field <> " is required")
  PkceRequired -> (err400, "invalid_request", "PKCE is required: send code_challenge with code_challenge_method=S256")
  UnsupportedResponseType -> (err400, "unsupported_response_type", "response_type must be code")
  UnsupportedGrantType -> (err400, "unsupported_grant_type", "grant_type must be authorization_code or refresh_token")
  InvalidGrant -> (err400, "invalid_grant", "The code or refresh token is invalid, expired, already used, or was issued to another client")
  AccessDenied -> (err400, "access_denied", "The member did not allow access")


errorParams :: OAuthError -> [(Text, Text)]
errorParams e = let (_, code, description) = oauthError e in [("error", code), ("error_description", description)]


refuse :: OAuthError -> ServerError
refuse e = let (base, _, _) = oauthError e in base{errBody = AE.encode (Map.fromList (errorParams e)), errHeaders = [("Content-Type", "application/json"), ("Cache-Control", "no-store")]}


-- | An MCP call bearing a relay grant's token goes to that grant's instance, at its MCP endpoint only,
-- with the instance's key in place of the token; anything else passes through. 'tenantManager' dials
-- only a public address it vetted on that very connect (no DNS rebinding), follows no redirect and
-- gives up after 30s. Bodies are never logged, and the answer keeps this server's private cache policy.
-- An instance refusing its key ends the grant, so the client authorizes again rather than refreshing
-- into the same refusal.
mcpRelay :: AuthContext -> Wai.Middleware
mcpRelay ctx app req respond = maybe (pure Nothing) grantOf relayToken >>= maybe (app req respond) forward
  where
    relayToken = guard (decodeUtf8 (Wai.rawPathInfo req) `elem` ([mcpPath, mcpPath <> "/"] :: [Text])) *> mfilter (oauthTokenPrefix `T.isPrefixOf`) (stripBearer . decodeUtf8 <$> L.lookup hAuthorization (Wai.requestHeaders req))
    db :: Eff '[EHasql.Hasql, IOE] a -> IO a
    db = runEff . EHasql.runHasqlPool ctx.hasqlPool
    -- The grant's session must still resolve (idle limit, active member), as for a cloud grant.
    grantOf t = db $ runMaybeT do
      (sessId, origin, sealed) <- MaybeT $ EHasql.interpOne @(UUID.UUID, Text, Text) [HI.sql| SELECT session_id, relay_url, relay_key FROM users.oauth_grants WHERE access_hash = #{tokenDigest t} AND access_expires_at > now() AND relay_url IS NOT NULL |]
      _ <- MaybeT $ standaloneSession ctx.config $ Projects.PersistentSessionId sessId
      -- Unsealable only after the encryption secret changed: counted, then the client is challenged.
      key <- MaybeT $ either (const $ Nothing <$ outcome "unsealable") (pure . Just) $ decryptSecret (encodeUtf8 ctx.config.apiKeyEncryptionSecretKey) sealed
      pure (sessId, origin, key)
    outcome o = Metrics.bump Metrics.mcpRelayCalls [("outcome", OA.toAttribute @Text o)]
    -- JSON-RPC requests are small: a body of unknown or over 1 MiB length is refused before it is read.
    forward grant = case Wai.requestBodyLength req of
      Wai.KnownLength n | n <= 1_048_576 -> relay grant
      _ -> respond $ Wai.responseLBS status413 [] ""
    relay (sessId, origin, key) = do
      body <- Wai.strictRequestBody req
      upstream <- HC.parseRequest $ toString $ origin <> mcpPath
      let sent = upstream{HC.method = Wai.requestMethod req, HC.requestHeaders = (hAuthorization, "Bearer " <> key) : filter ((`elem` ["Accept", "Content-Type", "Mcp-Session-Id", "Mcp-Protocol-Version", "Last-Event-ID"]) . fst) (Wai.requestHeaders req), HC.requestBody = HC.RequestBodyLBS body, HC.redirectCount = 0}
      Safe.bracket (Safe.try @_ @HC.HttpException $ HC.responseOpen sent ctx.tenantManager) (traverse_ HC.responseClose) \case
        Left _ -> outcome "unreachable" >> respond (Wai.responseLBS status502 [("Content-Type", "text/plain")] "The self-hosted Monoscope instance could not be reached.")
        Right res
          | statusCode (HC.responseStatus res) == 401 -> do
              outcome "key_refused"
              db $ EHasql.interpExecute_ [HI.sql| DELETE FROM users.persistent_sessions WHERE id = #{sessId} |]
              respond $ Wai.responseLBS status401 [mcpChallenge ctx.config.hostUrl req] ""
          | otherwise -> do
              outcome "relayed"
              respond $ Wai.responseStream (HC.responseStatus res) (filter ((`elem` ["Content-Type", "Mcp-Session-Id"]) . fst) (HC.responseHeaders res)) \write flush ->
                -- A body past 16 MiB ends there.
                let pump left = HC.brRead (HC.responseBody res) >>= \c -> unless (BS.null c || left <= 0) (write (byteString $ BS.take left c) >> flush >> pump (left - BS.length c))
                 in pump (16_777_216 :: Int)
