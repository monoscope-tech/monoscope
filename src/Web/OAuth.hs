-- | OAuth 2.1 authorization server for remote MCP clients (Claude, ChatGPT, Cursor, VS Code, …).
--
-- A client registers itself (RFC 7591), sends the member through 'authorizeH' with PKCE, and
-- trades the code for tokens at 'tokenH'. Consent mints a persistent session pinned to one
-- project, so an access token is that session: revoking it, its idle expiry and the member's
-- current role all apply. Tokens are honoured only at the MCP endpoint ('Web.Auth.apiKeyAuthHandler').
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
) where

import Data.Aeson qualified as AE
import Data.Base64.Types qualified as B64T
import Data.CaseInsensitive qualified as CI
import Data.Effectful.Hasql qualified as EHasql
import Data.Effectful.UUID (UUIDEff, genUUID)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Deriving.Aeson.Stock qualified as DAE
import Effectful (Eff, (:>))
import Effectful.Error.Static (throwError)
import Effectful.Reader.Static (asks)
import Effectful.Time (currentTime)
import Hasql.Interpolate qualified as HI
import Lucid
import Models.Projects.Projects qualified as Projects
import Network.HTTP.Types (renderSimpleQuery)
import Network.URI (URI (..), URIAuth (..), parseURI)
import Relude hiding (asks)
import Servant (Header, Headers, NoContent (..), addHeader)
import Servant.Server (ServerError (..), err302, err400, err401)
import System.Config (AuthContext (..), EnvConfig (..))
import System.Types (ATAuthCtx, ATBaseCtx)
import Utils (faSprite_)
import Web.Auth (isAppUrl, mcpPath, mcpResource, mcpScope, oauthTokenPrefix, plainPage_, tokenDigest)
import Web.FormUrlEncoded (Form, FromForm (..), ToForm (..), defaultFormOptions, genericFromForm, genericToForm, parseMaybe)
import Web.FormUrlEncoded qualified as Form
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
-- (@cursor://…@); never a scheme a browser would run, and never a fragment.
--
-- >>> map validRedirect ["https://claude.ai/api/mcp/auth_callback", "http://127.0.0.1:33418/callback", "http://localhost/cb", "cursor://anysphere.cursor-mcp/oauth/callback"]
-- [True,True,True,True]
-- >>> map validRedirect ["http://evil.test/cb", "javascript:alert(1)", "data:text/html,x", "https://x.test/cb#f", "https:///nohost", "not a uri"]
-- [False,False,False,False,False,False]
validRedirect :: Text -> Bool
validRedirect u = T.length u <= 2000 && maybe False ok (parseURI $ toString u)
  where
    ok uri =
      null uri.uriFragment && case uri.uriScheme of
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


-- | Why an authorization stops. Until the redirect matches the client's registration the member
-- sees a page, since redirecting there would be an open redirect; after, the client hears why.
data AuthorizeRefusal = Unredirectable PageRefusal | BackToClient Text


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
  let back = BackToClient . redirectTo cfg redirectUri req.state . errorParams
      check ok e = unless ok $ hoistEither $ Left $ back e
  check (req.responseType == Just "code") UnsupportedResponseType
  check (all (isAppUrl mcpPath cfg.hostUrl) req.resource) InvalidTarget
  challenge <- hoistEither $ maybeToRight (back PkceRequired) $ mfilter (const $ req.codeChallengeMethod == Just "S256") req.codeChallenge
  pure Authorization{clientId = cid, state = req.state, ..}


-- | The client's redirect with response parameters; @iss@ always (RFC 9207), as the metadata promises.
redirectTo :: EnvConfig -> Text -> Maybe Text -> [(Text, Text)] -> Text
redirectTo cfg uri st params = uri <> bool "?" "&" ("?" `T.isInfixOf` uri) <> decodeUtf8 (renderSimpleQuery False [(encodeUtf8 k, encodeUtf8 v) | (k, v) <- params <> foldMap (one . ("state",)) st <> [("iss", issuerOf cfg)]])


-- | What the consent page shows: the request to allow, or why there is none.
data Consent
  = Ask {request :: AuthorizeRequest, clientName :: Text, redirectHost :: Text, email :: Text, projects :: [Projects.Project]}
  | Unanswerable PageRefusal
  | SignInFirst
  | NoProject


instance ToHtml Consent where
  toHtmlRaw = toHtml
  toHtml consent = plainPage_ "Connect an MCP client" case consent of
    Unanswerable UnknownClient -> refusal "This MCP client is not registered with Monoscope. Remove the connector, add it again and retry."
    Unanswerable RedirectMismatch -> refusal "The redirect address does not match the client's registration."
    SignInFirst -> refusal "Sign in to Monoscope to connect an MCP client."
    NoProject -> do
      heading "Connect to Monoscope"
      p_ [class_ "mt-2 text-sm text-textWeak"] "Create a project first, then connect again."
      a_ [href_ "/p/new", class_ "btn btn-primary mt-6 w-full"] "Create a project"
    Ask{..} -> do
      heading $ "Connect " <> clientName <> " to Monoscope"
      p_ [class_ "mt-2 text-sm text-textWeak"] $ "Signed in as " >> span_ [class_ "font-medium text-textStrong"] (toHtml email)
      p_ [class_ "mt-4 text-sm text-textWeak text-pretty"] "It can search telemetry and read issues, monitors and dashboards in the project you pick, and make the changes your role there allows."
      form_ [method_ "POST", action_ "/oauth/authorize", class_ "mt-6"] do
        forM_ (Form.toListStable $ toForm request) \(k, v) -> input_ [type_ "hidden", name_ k, value_ v]
        fieldset_ do
          legend_ [class_ "mb-2 text-sm font-medium text-textStrong"] "Project"
          div_ [class_ "max-h-72 divide-y divide-strokeWeak overflow-y-auto rounded-xl ring-1 ring-strokeWeak"] do
            forM_ (zip [0 :: Int ..] projects) \(i, pr) -> label_ [class_ "flex cursor-pointer items-center gap-3 px-3 py-2.5 hover:bg-fillHover has-[:checked]:bg-fillSelected"] do
              input_ $ [type_ "radio", class_ "radio radio-sm radio-primary", name_ "project_id", value_ pr.id.toText, required_ ""] <> [checked_ | i == 0]
              span_ [class_ "truncate text-sm"] $ toHtml pr.title
        div_ [class_ "mt-5 flex items-start gap-2 rounded-lg bg-fillWarning/10 p-3 text-sm text-textWarning", role_ "note"] do
          faSprite_ "triangle-exclamation" "solid" "mt-0.5 size-4 shrink-0"
          span_ $ "You will be sent back to " <> toHtml redirectHost <> ". Allow only if you started this connection."
        div_ [class_ "mt-6 grid grid-cols-2 gap-3"] do
          button_ [type_ "submit", name_ "decision", value_ "deny", class_ "btn btn-ghost ring-1 ring-strokeWeak"] "Deny"
          button_ [type_ "submit", name_ "decision", value_ "allow", class_ "btn btn-primary"] "Allow"
    where
      heading :: Monad m => Text -> HtmlT m ()
      heading = h1_ [class_ "text-xl font-semibold text-textStrong text-balance"] . toHtml
      refusal :: Monad m => Text -> HtmlT m ()
      refusal message = heading "Connect to Monoscope" >> p_ [class_ "mt-2 text-sm text-textError"] (toHtml message)


-- | The consent page. Framing is refused, so another site cannot overlay the Allow button.
authorizeH :: AuthorizeRequest -> ATAuthCtx (Headers '[Header "Content-Security-Policy" Text, Header "X-Frame-Options" Text] Consent)
authorizeH req = do
  sess <- Projects.getSession
  let projects = V.toList sess.persistentSession.projects.getProjects
  consent <-
    validate req <&> \case
      Left (Unredirectable refusal) -> Right $ Unanswerable refusal
      Left (BackToClient url) -> Left url
      Right a
        | Projects.isDemoGuest sess.user -> Right SignInFirst
        | null projects -> Right NoProject
        | otherwise -> Right Ask{request = req, clientName = a.clientName, redirectHost = maybe a.redirectUri (toText . (.uriRegName)) (parseURI (toString a.redirectUri) >>= (.uriAuthority)), email = CI.original sess.user.email, projects}
  either (\url -> throwError err302{errHeaders = [("Location", encodeUtf8 url)]}) (pure . addHeader "frame-ancestors 'none'" . addHeader "DENY") consent


-- | Allow mints the session and a ten-minute code; Deny answers @access_denied@. Either way the client hears back.
authorizePostH :: Form -> ATAuthCtx (Headers '[Header "Location" Text] NoContent)
authorizePostH form = do
  req <- either (const $ throwError err400) pure $ fromForm form
  sess <- Projects.getSession
  cfg <- asks @AuthContext (.config)
  validate req >>= \case
    Left (BackToClient url) -> pure $ addHeader url NoContent
    Left (Unredirectable _) -> throwError err400
    Right a -> do
      let back = pure . flip addHeader NoContent . redirectTo cfg a.redirectUri a.state
          chosen = parseMaybe "project_id" form & either (const Nothing) (>>= \pid -> find ((== pid) . (.id)) sess.persistentSession.projects.getProjects)
      case (parseMaybe @Text "decision" form, chosen) of
        (Right (Just "allow"), Just project) | not (Projects.isDemoGuest sess.user) -> do
          sessId <- Projects.newSession sess.user.id
          code <- newToken "msc_"
          grantId <- genUUID
          EHasql.interpExecute_
            [HI.sql| INSERT INTO users.oauth_grants (id, client_id, session_id, project_id, redirect_uri, code_challenge, code_hash, code_expires_at)
                     VALUES (#{grantId}, #{a.clientId}, #{sessId}, #{project.id}, #{a.redirectUri}, #{a.challenge}, #{tokenDigest code}, now() + interval '10 minutes') |]
          back [("code", code)]
        _ -> back $ errorParams AccessDenied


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


-- | Code exchange (PKCE-checked, single use) and refresh, both rotating every secret in one
-- UPDATE. A refresh outlives neither its session's idle limit nor a revocation.
tokenH :: TokenRequest -> ATBaseCtx (Headers '[Header "Cache-Control" Text] TokenResponse)
tokenH req = do
  cfg <- asks @AuthContext (.config)
  unless (all (isAppUrl mcpPath cfg.hostUrl) req.resource) $ throwError $ refuse InvalidTarget
  cid <- maybe (throwError $ refuse InvalidClient) pure (UUID.fromText =<< req.clientId)
  let required k = maybe (throwError $ refuse $ Missing k) pure
  -- Both grants rotate every secret in one UPDATE; only which row they may rotate differs.
  redeemable <- case req.grantType of
    "authorization_code" -> do
      code <- required "code" req.code
      verifier <- required "code_verifier" req.codeVerifier
      redirectUri <- required "redirect_uri" req.redirectUri
      pure [HI.sql| code_hash = #{tokenDigest code} AND code_expires_at > now() AND redirect_uri = #{redirectUri} AND code_challenge = #{pkceChallenge verifier} |]
    "refresh_token" -> do
      old <- required "refresh_token" req.refreshToken
      pure [HI.sql| refresh_hash = #{tokenDigest old} AND session_id IN (SELECT id FROM users.persistent_sessions WHERE updated_at > now() - make_interval(days => #{Projects.sessionMaxAgeDays}::int)) |]
    _ -> throwError $ refuse UnsupportedGrantType
  access <- newToken oauthTokenPrefix
  refresh <- newToken "msr_"
  rotated <-
    EHasql.interpOne @UUID.UUID
      [HI.sql| UPDATE users.oauth_grants SET code_hash = NULL, access_hash = #{tokenDigest access}, access_expires_at = now() + make_interval(secs => #{accessTtlSeconds}::int), refresh_hash = #{tokenDigest refresh}
               WHERE client_id = #{cid} AND ^{redeemable} RETURNING id |]
  when (isNothing rotated) $ throwError $ refuse InvalidGrant
  pure $ addHeader "no-store" TokenResponse{accessToken = access, tokenType = "Bearer", expiresIn = accessTtlSeconds, refreshToken = refresh, scope = mcpScope}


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
