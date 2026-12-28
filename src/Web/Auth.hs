module Web.Auth (
  logoutH,
  logoutConfirmPage,
  loginRedirectH,
  loginH,
  loginPageH,
  AuthPage (..),
  AuthMode (..),
  authCallbackH,
  oauthStateCookie,
  oauthStateMatches,
  setLanguageH,
  sessionByID,
  AuthChallenge (..),
  challengeFor,
  authHandler,
  apiKeyAuthHandler,
  ApiKeyAuthContext,
  resolveApiPrincipal,
  bearerProjects,
  choosesProject,
  APItoolkitAuthContext,
  authorizeUserAndPersist,
  basicCredential,
  standaloneSession,
  demoGuestSessionId,
  principalRefusal,
  targetsDemoProject,
  stripBearer,
  errorPageHtml,
  htmlServerError,
  servantRejection,
  ClientMetadata (..),
  clientMetadataH,
  DeviceCodeResponse (..),
  DeviceTokenResponse (..),
  ProjectInfo (..),
  deviceCodeH,
  deviceTokenH,
  deviceApproveH,
  deviceUnlinkH,
  deviceLogoutH,
  deviceAccountH,
  accountCode,
  DeviceCodeForm (..),
  plainPage_,
  tokenDigest,
  oauthTokenPrefix,
  mcpScope,
  mcpResource,
  mcpResourceMetadata,
  isAppUrl,
  mcpPath,
  mcpChallenge,
) where

import Control.Error (note)
import Control.Lens qualified as L
import Control.Monad.Except qualified as T
import Data.Aeson qualified as AE
import Data.Aeson.Lens (key, _String)
import Data.Aeson.Types (ToJSON)
import Data.Bits (shiftR, (.&.))
import Data.ByteString qualified as BS
import Data.CaseInsensitive qualified as CI
import Data.Char (isAlphaNum)
import Data.Default (def)
import Data.Effectful.Hasql qualified as EHasql
import Data.Effectful.UUID (UUIDEff, genUUID, runUUID)
import Data.Effectful.Wreq (HTTP, runHTTPWreqVia)
import Data.Effectful.Wreq qualified as W
import Data.List qualified as L
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime)
import Data.UUID qualified as UUID
import Data.UUID.Quasi qualified as UUIDQ
import Data.Vector qualified as V
import Deriving.Aeson qualified as DAE
import Deriving.Aeson.Stock qualified as DAE
import Effectful (
  Eff,
  IOE,
  runEff,
  type (:>),
 )
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Effectful.Log (Log)
import Effectful.Reader.Static (ask, asks)
import Effectful.Reader.Static qualified
import Effectful.Time (Time, currentTime, runTime)
import Hasql.Interpolate qualified as HI
import Log (Logger)
import Log qualified
import Lucid (Html, HtmlT, ToHtml (..), renderBS, renderText, term)
import Lucid.Aria qualified as Aria
import Lucid.Html5
import Models.Projects.ApiKeyScope (ApiKeyScope (..), KeyUse (..))
import Models.Projects.ProjectApiKeys qualified as ProjectApiKeys
import Models.Projects.ProjectMembers qualified as ProjectMembers
import Models.Projects.Projects (craftSessionCookie, emptySessionCookie)
import Models.Projects.Projects qualified as Projects
import Network.HTTP.Types (HeaderName, RequestHeaders, decodePathSegments, hAuthorization, hCookie, hUserAgent, methodGet, methodHead, methodPost, parseQueryText, renderSimpleQuery, urlEncode)
import Network.Wai (Request (queryString, rawPathInfo, rawQueryString, requestHeaderHost, requestHeaders, requestMethod))
import Network.Wreq (FormParam ((:=)), defaults, header, responseBody)
import Pages.BodyWrapper (BWConfig (..), PageCtx (..), bodyWrapper)
import Pages.Components (brandLogo_, signOutButton_)
import Pkg.AdConversions qualified as AdConversions
import Pkg.DeriveUtils (assetUrl)
import Pkg.Git (tryHttp)
import Pkg.Mail (addConvertKitUser)
import Relude hiding (ask, asks)
import Servant (Header, Headers, NoContent (..), addHeader, noHeader)
import Servant qualified
import Servant.Server (Handler, ServerError (..), err302, err401)
import Servant.Server.Experimental.Auth (AuthHandler, mkAuthHandler)
import System.Config (AuthContext (..), EnvConfig (..), hostedKitKey)
import System.Logging qualified as Logging
import System.Tracing (NotInstrumented)
import System.Types (ATAuthCtx, ATBaseCtx, ApiPrincipal (..), DB, RespHeaders, addRespHeaders)
import Utils (constEqText, escapedQueryPartial, faSprite_, hmacSha256, hostPath, nonEmptyT, safeRedirect, toUriStr)
import Web.ApiTypes (ApiError (..), refusal)
import Web.Cookie (SetCookie (..), defaultSetCookie, parseCookies, sameSiteLax)
import Web.FormUrlEncoded (FromForm)
import Web.I18n qualified as I18n
import Web.Wire (DeviceCodeResponse (..), DeviceTokenResponse (..), ProjectInfo (..))
import Web.Wire qualified as Wire
import "base64" Data.ByteString.Base64 qualified as B64
import "crypton" Crypto.Hash qualified as Crypto
import "ram" Data.ByteArray qualified as BA


type APItoolkitAuthContext = AuthHandler Request (Headers '[Header "Set-Cookie" SetCookie] Projects.Session)


-- | The one 401 that asks a client for basic-auth credentials. Written once so the
-- four places that reject an unauthenticated request under @BASIC_AUTH_ENABLED@
-- cannot drift into serving a redirect (or a different realm) from one of them.
basicAuthChallenge :: ServerError
basicAuthChallenge = err401{errHeaders = [("WWW-Authenticate", "Basic realm=\"Monoscope\"")]}


-- | Drop the @Bearer @ scheme from an @Authorization@ value, if present. The scheme is
-- case-insensitive (RFC 6750 §2.1); ChatGPT sends @bearer@.
--
-- >>> map stripBearer ["Bearer abc", "bearer abc", "BEARER abc", "abc", "Bearerabc", " Bearer  abc \n"]
-- ["abc","abc","abc","abc","Bearerabc","abc"]
stripBearer :: Text -> Text
stripBearer (T.strip -> t) = case T.splitAt 7 t of
  (scheme, rest) | T.toLower scheme == "bearer " -> T.strip rest
  _ -> t


-- | The configured basic-auth user, if the header carries its credentials.
-- Compared with 'constEqText' so a wrong password cannot be narrowed down by
-- timing the response.
validateBasicAuth :: EnvConfig -> ByteString -> Maybe Text
validateBasicAuth config authHeader = do
  stripped <- T.stripPrefix "Basic " (decodeUtf8 authHeader)
  case T.splitOn ":" (decodeUtf8 $ B64.decodeBase64Lenient (encodeUtf8 stripped)) of
    [username, password] -> username <$ guard (constEqText username config.basicAuthUsername && constEqText password config.basicAuthPassword)
    _ -> Nothing


authHandler :: Logger -> AuthContext -> APItoolkitAuthContext
authHandler logger env =
  mkAuthHandler \request ->
    handler request
      & Logging.runLog (show env.config.environment) logger env.config.logLevel
      & EHasql.runHasqlPool env.hasqlPool
      & runHTTPWreqVia env.httpManager
      & runUUID
      & runTime
      & runErrorNoCallStack @ServerError
      & runEff
      & liftIO
      >>= either T.throwError pure
  where
    handler :: (DB es, Error ServerError :> es, HTTP :> es, Time :> es, UUIDEff :> es) => Request -> Eff es (Headers '[Header "Set-Cookie" SetCookie] Projects.Session)
    handler req = do
      let headers = requestHeaders req
          cookies = maybe [] parseCookies (L.lookup hCookie headers)
          cookieSessId = Projects.sessionIdFromCookies cookies
          cookieSession = join <$> traverse (standaloneSession env.config) cookieSessId
          scope k = nonEmptyT $ decodeUtf8 <$> join (L.lookup k req.queryString)
          session sessIdM url = do
            requestID <- maybe (UUID.toText <$> genUUID) (pure . decodeUtf8) (L.lookup "X-Request-ID" headers)
            sessionByID sessIdM requestID (L.lookup "isSidebarClosed" cookies == Just "true") (if L.lookup "theme" cookies == Just "light" then "light" else "dark") (I18n.languageFromCookies cookies) (scope "environment") (scope "service_scope") url (challengeFor env.config.basicAuthEnabled headers)
          -- A Bearer session token (CLI device auth flow) takes precedence over the cookie.
          bearerSessId = Projects.PersistentSessionId <$> (L.lookup hAuthorization headers >>= T.stripPrefix "Bearer " . decodeUtf8 >>= UUID.fromText)
          cookieAuth = session (bearerSessId <|> cookieSessId) (Just $ rawPathInfo req <> rawQueryString req)
      -- Ambient credentials (the cookie, cached Basic auth) ride requests other sites make, so a
      -- page elsewhere could act as this user. A bearer is attached by its holder, never ambiently.
      when (isNothing bearerSessId && crossSiteWrite req) $ throwError Servant.err403{errBody = "Cross-site requests may not change state"}
      if not env.config.basicAuthEnabled
        then cookieAuth
        else case L.lookup hAuthorization headers >>= validateBasicAuth env.config of
          Just username -> do
            let basicEmail = username <> "@basic-auth.local"
            -- Browsers resend `Authorization: Basic` on every request, so minting a
            -- session here unconditionally wrote one users.persistent_sessions row per
            -- page load. That is the same failure documented on 'demoGuestSessionId', which
            -- reached 2,569,021 rows. Reuse the cookie's session when it is live AND belongs
            -- to this same basic-auth identity — a cookie for any other user must not be
            -- adopted just because it exists.
            sessId <-
              cookieSession >>= \case
                Just ps | ps.user.getUser.email == CI.mk basicEmail -> pure ps.id
                _ -> fst <$> authorizeUserAndPersist Nothing (basicCredential env.config) "Basic" "Auth" "" basicEmail
            session (Just sessId) Nothing
          -- Browsers resend the credentials on every request, so a cookie alone never gets in:
          -- one minted under a rotated password, by an IdP, or the public demo guest's would.
          Nothing -> throwError basicAuthChallenge


-- | A digest of the basic-auth credentials in force, on a deployment that has them. Sessions minted there
-- carry it, so one minted under credentials since changed is recognized. Keyed, as passwords are guessable.
basicCredential :: EnvConfig -> Maybe ByteString
basicCredential config = guard config.basicAuthEnabled $> hmacSha256 (encodeUtf8 config.apiKeyEncryptionSecretKey) (encodeUtf8 $ config.basicAuthUsername <> ":" <> config.basicAuthPassword)


-- | A session presented without the basic-auth credentials themselves, as a bearer or an MCP grant is: on
-- a basic-auth deployment it counts only while the credentials it was minted under are in force.
standaloneSession :: DB es => EnvConfig -> Projects.PersistentSessionId -> Eff es (Maybe Projects.PersistentSession)
standaloneSession config sid = runMaybeT do
  whenJust (basicCredential config) \digest ->
    MaybeT $ EHasql.interpOne @(HI.OneColumn Bool) [HI.sql| SELECT TRUE FROM users.persistent_sessions WHERE id = #{sid} AND basic_credential = #{digest} |] <&> void
  MaybeT $ Projects.getPersistentSession sid


-- | An unsafe-method request from another site. @Sec-Fetch-Site@ decides when present; a browser
-- too old to send it still sends @Origin@ on writes, which must then name this host. A client
-- sending neither (curl, the CLI) is not a browser carrying someone else's credentials.
--
-- >>> import Network.Wai (defaultRequest)
-- >>> let req m hs = defaultRequest{requestMethod = m, requestHeaders = ("Host", "app.test") : hs}
-- >>> map crossSiteWrite [req "POST" [("Sec-Fetch-Site", "cross-site")], req "GET" [("Sec-Fetch-Site", "cross-site")], req "OPTIONS" [("Sec-Fetch-Site", "cross-site")], req "POST" [("Sec-Fetch-Site", "same-origin"), ("Origin", "https://evil.test")]]
-- [True,False,False,False]
-- >>> map crossSiteWrite [req "POST" [("Origin", "https://evil.test")], req "POST" [("Origin", "null")], req "POST" [("Origin", "https://app.test")], req "POST" []]
-- [True,True,False,False]
crossSiteWrite :: Request -> Bool
crossSiteWrite req =
  requestMethod req `notElem` [methodGet, methodHead, "OPTIONS"] && case (hdr "Sec-Fetch-Site", hdr "Origin") of
    (Just site, _) -> site == "cross-site"
    (Nothing, Just origin) -> Just (BS.drop 2 $ snd $ BS.breakSubstring "//" origin) /= hdr "Host"
    (Nothing, Nothing) -> False
  where
    hdr k = L.lookup k (requestHeaders req)


-- | How to tell an unauthenticated request to authenticate.
--
-- A browser navigation can be redirected. A @fetch@/XHR cannot: it follows the
-- 302 transparently and hands JavaScript a __200 HTML login page__, so every
-- @res.json()@ in the app throws @Unexpected token \'<\', "\<!DOCTYPE "@ with no
-- status to act on. That is one hour-long alert per stale tab, and it ran for
-- 133 days before anyone traced it back to the auth wall.
data AuthChallenge
  = -- | Basic auth is on; ask for credentials whatever the client is.
    ChallengeBasic
  | -- | A top-level navigation: 302 to the login page, as before.
    ChallengeRedirect
  | -- | An htmx swap: 401 + @HX-Redirect@, which htmx navigates on. A 302 here
    -- swaps the login page into whatever fragment asked.
    ChallengeHtmx
  | -- | fetch/XHR: 401 JSON, so the caller sees a status instead of HTML.
    ChallengeJson
  deriving stock (Eq, Show)


-- | Classify a request by how it was issued. @Sec-Fetch-Mode@ is the reliable
-- signal (browsers set it on every request and script cannot forge it); a client
-- too old to send it falls through to the redirect that has always been served.
--
-- >>> challengeFor True [("Sec-Fetch-Mode", "cors")]
-- ChallengeBasic
-- >>> challengeFor False [("Sec-Fetch-Mode", "navigate")]
-- ChallengeRedirect
-- >>> challengeFor False [("HX-Request", "true"), ("Sec-Fetch-Mode", "cors")]
-- ChallengeHtmx
-- >>> challengeFor False [("Sec-Fetch-Mode", "cors")]
-- ChallengeJson
-- >>> challengeFor False [("Accept", "application/json")]
-- ChallengeJson
--
-- No @Sec-Fetch-*@ and no JSON @Accept@ (an old browser, or curl) keeps the old
-- behaviour rather than breaking navigation for it:
--
-- >>> challengeFor False []
-- ChallengeRedirect
challengeFor :: Bool -> RequestHeaders -> AuthChallenge
challengeFor basicAuthEnabled headers
  | basicAuthEnabled = ChallengeBasic
  | isJust (L.lookup "HX-Request" headers) = ChallengeHtmx
  | Just mode <- L.lookup "Sec-Fetch-Mode" headers = if mode == "navigate" then ChallengeRedirect else ChallengeJson
  | maybe False ("application/json" `BS.isInfixOf`) (L.lookup "Accept" headers) = ChallengeJson
  | otherwise = ChallengeRedirect


sessionByID :: (DB es, Error ServerError :> es, Time :> es, UUIDEff :> es) => Maybe Projects.PersistentSessionId -> Text -> Bool -> Text -> I18n.Language -> Maybe Text -> Maybe Text -> Maybe ByteString -> AuthChallenge -> Eff es (Headers '[Header "Set-Cookie" SetCookie] Projects.Session)
sessionByID mbPersistentSessionId requestID isSidebarClosed theme lang environment service url challenge = do
  persistentSession <- maybe guest pure . join =<< traverse Projects.getPersistentSession mbPersistentSessionId
  let user = persistentSession.user.getUser
      sessionId = persistentSession.id
      readsDemo = maybe False targetsDemoProject url
  pure $ Projects.addCookie (Projects.craftSessionCookie sessionId False) (Projects.Session{persistentSession, ..})
  where
    guest = case url of
      Just u
        | targetsDemoProject u -> demoGuestSession >>= maybe (throwError $ unauthenticated "/to_login") pure
        | otherwise -> throwError $ unauthenticated "/login"
      Nothing -> throwError $ unauthenticated "/to_login"
    -- The whole URL is one query *value*, so it needs value-escaping, not
    -- URI-escaping: `escapedQueryPartial` leaves `&` alone, which truncated
    -- `redirect_to=/chart_data?pid=…&since=1H` at the `&` and landed the user on
    -- a URL missing everything after the first parameter.
    loginUrl path = path <> "?redirect_to=" <> decodeUtf8 (urlEncode True (fromMaybe "" url))
    unauthenticated path = case challenge of
      ChallengeBasic -> basicAuthChallenge
      ChallengeRedirect -> err302{errHeaders = [("Location", encodeUtf8 (loginUrl path))]}
      ChallengeHtmx -> err401{errHeaders = [("HX-Redirect", encodeUtf8 (loginUrl path))]}
      ChallengeJson ->
        err401
          { errBody = AE.encode $ AE.object ["error" AE..= ("unauthenticated" :: Text), "login" AE..= loginUrl path]
          , errHeaders = [("Content-Type", "application/json")]
          }


-- | Whether an anonymous request is for the demo project: its path names the demo project, or
-- it names no project and its @pid@ parameter is the demo. Matching the id anywhere in the URL
-- handed the guest session to @/p/<any>/widget?pid=<demo>@ and @/p/new?pid=<demo>@.
--
-- >>> map targetsDemoProject ["/p/00000000-0000-0000-0000-000000000000/log_explorer", "/chart_data?pid=00000000-0000-0000-0000-000000000000&since=1H"]
-- [True,True]
-- >>> map targetsDemoProject ["/p/0a1b2c3d-0000-4000-8000-000000000000/widget?pid=00000000-0000-0000-0000-000000000000", "/p/new?pid=00000000-0000-0000-0000-000000000000", "/x?q=/p/00000000-0000-0000-0000-000000000000", "/p/00000000-0000-0000-0000-0000000000001"]
-- [False,False,False,False]
--
-- Segments are decoded as the router decodes them:
--
-- >>> targetsDemoProject "/p/%300000000-0000-0000-0000-000000000000/log_explorer"
-- True
targetsDemoProject :: ByteString -> Bool
targetsDemoProject url = case filter (not . T.null) (decodePathSegments path) of
  "p" : project : _ -> project == demo
  _ -> any (\(k, v) -> k == "pid" && v == Just demo) (parseQueryText query)
  where
    (path, query) = BS.breakSubstring "?" url
    demo = Projects.demoProjectId.toText


-- | The one session every anonymous demo visitor shares.
--
-- Fixed, not minted per request. It used to call 'authorizeUserAndPersist', which inserts a
-- fresh session row every time — and because 'System.Types.RespHeaders' carries no
-- @Set-Cookie@, the cookie crafted below never reached the browser, so the next request
-- inserted again. That reached 2,569,021 rows, 91% of @users.persistent_sessions@, before it
-- was noticed. At a fixed id the steady state is one SELECT and no write: what a signed-in
-- request already costs.
--
-- The 'SessionData' map is therefore shared between anonymous visitors. That is what a public
-- demo means, and it is not a regression: a per-request session could never carry anything
-- across requests either.
demoGuestSessionId :: Projects.PersistentSessionId
demoGuestSessionId = Projects.PersistentSessionId [UUIDQ.uuid|d3305e55-1000-4000-8000-000000000001|]


demoGuestSession :: (DB es, Time :> es, UUIDEff :> es) => Eff es (Maybe Projects.PersistentSession)
demoGuestSession =
  Projects.getPersistentSession demoGuestSessionId >>= \case
    Just sess -> pure $ Just sess
    Nothing -> do
      uid <- (.userId) <$> userIdForEmail False "Guest" "User" "" Projects.demoGuestEmail
      -- Two concurrent first-requests would both insert; the id is the primary key, so the
      -- loser is a no-op rather than a 500 on a page that is meant to need no account.
      Projects.insertSession demoGuestSessionId uid (Projects.SessionData Map.empty)
      Projects.getPersistentSession demoGuestSessionId


type ApiKeyAuthContext = AuthHandler Request ApiPrincipal


-- | The principal behind a bearer: an API key with its scope, or a session token with its
-- member's role, read from the one session row that proved it (a second read could miss a
-- session deleted in between and fall back to a full key). An OAuth access token stands for
-- the session and project its grant pinned, so it carries that member's current role too.
resolveApiPrincipal :: (DB es, Effectful.Reader.Static.Reader AuthContext :> es, IOE :> es, Log :> es) => Text -> Maybe Projects.ProjectId -> Eff es (Maybe ApiPrincipal)
resolveApiPrincipal bearerToken pidM =
  runMaybeT $ (guard (not oauthLike && isNothing (UUID.fromText token)) *> (uncurry APIKey <$> MaybeT (ProjectApiKeys.resolveApiKey UsedForApi token))) <|> do
    (sessions, pinned) <- bearerSessions token
    let reach = [(p.id, sess) | sess <- toList sessions, p <- V.toList sess.projects.getProjects]
        -- An all-projects grant still needs one project before a tool call names its own: never the demo
        -- if there is another, whose read slot would then bound every call.
        anyOwn = guard oauthLike *> listToMaybe (sortOn (== Projects.demoProjectId) $ map fst reach)
    pid <- hoistMaybe $ pinned <|> pidM <|> anyOwn
    sess <- hoistMaybe $ L.lookup pid reach
    fromMaybe ProjectMembers.PView <$> lift (ProjectMembers.getSessionPermission pid sess.userId) <&> \case
      ProjectMembers.PAdmin -> Authenticated pid
      ProjectMembers.PEdit -> Editor pid
      ProjectMembers.PView -> Viewer pid
  where
    token = stripBearer bearerToken
    oauthLike = oauthTokenPrefix `T.isPrefixOf` token


-- | The member sessions behind a login or OAuth token, and the project the token is held to: none for
-- a login, or for a grant of all the member's projects, which may also hold accounts added to it since.
bearerSessions :: (DB es, Effectful.Reader.Static.Reader AuthContext :> es) => Text -> MaybeT (Eff es) (NonEmpty Projects.PersistentSession, Maybe Projects.ProjectId)
bearerSessions token = do
  (sessId, added, pinned) <-
    if oauthTokenPrefix `T.isPrefixOf` token
      then
        MaybeT
          $ EHasql.interpOne
            [HI.sql| SELECT session_id, ARRAY(SELECT a.session_id FROM users.oauth_grant_accounts a WHERE a.grant_id = g.id), project_id
                                           FROM users.oauth_grants g WHERE access_hash = #{tokenDigest token} AND access_expires_at > now() AND (project_id IS NOT NULL OR all_projects) |]
      else hoistMaybe $ (,V.empty,Nothing) <$> UUID.fromText token
  cfg <- lift $ asks @AuthContext (.config)
  let live sid = do
        sess <- MaybeT $ standaloneSession cfg $ Projects.PersistentSessionId sid
        -- The demo guest's session ids are public; on the demo it is the read-only 'DemoReader'.
        guard $ not $ Projects.isDemoGuest sess.user.getUser
        pure sess
  own <- live sessId
  others <- lift $ mapMaybeM (runMaybeT . live) $ V.toList added
  pure (own :| others, pinned)


-- | Whether an OAuth token leaves each request to choose its project: 'bearerProjects' lists which.
choosesProject :: DB es => Text -> Eff es Bool
choosesProject bearerToken = maybe False HI.getOneColumn <$> EHasql.interpOne [HI.sql| SELECT all_projects FROM users.oauth_grants WHERE access_hash = #{tokenDigest $ stripBearer bearerToken} |]


bearerProjects :: (DB es, Effectful.Reader.Static.Reader AuthContext :> es) => Text -> Eff es [ProjectInfo]
bearerProjects bearerToken = foldMap (ordNubOn (.id) . foldMap projectInfos . fst) <$> runMaybeT (bearerSessions $ stripBearer bearerToken)


projectInfos :: Projects.PersistentSession -> [ProjectInfo]
projectInfos sess = [ProjectInfo p.id.toText p.title | p <- V.toList sess.projects.getProjects]


-- | OAuth codes and tokens are stored as SHA-256 digests, so a database read cannot replay them.
tokenDigest :: Text -> ByteString
tokenDigest = BA.convert . Crypto.hashWith Crypto.SHA256 . encodeUtf8 @Text @ByteString


mcpScope :: Text
mcpScope = "mcp"


-- | Access tokens carry this prefix, which keeps them out of the API-key path and its metrics.
oauthTokenPrefix :: Text
oauthTokenPrefix = "mso_"


-- | The MCP endpoint's canonical URL (RFC 8707 resource) and its RFC 9728 metadata, on the host
-- the client called: clients refuse a resource on another origin than the one they connected to,
-- and the app's sibling hosts (api.monoscope.tech beside app.monoscope.tech) serve the same
-- endpoint. Any other Host gets the configured one.
--
-- >>> map (mcpResource "https://app.monoscope.tech/") [Nothing, Just "api.monoscope.tech", Just "evil.test", Just "evil.test/.monoscope.tech"]
-- ["https://app.monoscope.tech/api/v1/mcp","https://api.monoscope.tech/api/v1/mcp","https://app.monoscope.tech/api/v1/mcp","https://app.monoscope.tech/api/v1/mcp"]
-- >>> (mcpResourceMetadata "https://app.monoscope.tech/" (Just "api.monoscope.tech"), mcpResource "http://localhost:8080/" (Just "evil.test"))
-- ("https://api.monoscope.tech/.well-known/oauth-protected-resource/api/v1/mcp","http://localhost:8080/api/v1/mcp")
mcpResource, mcpResourceMetadata :: Text -> Maybe Text -> Text
mcpResource = onAppHost mcpPath
mcpResourceMetadata = onAppHost ("/.well-known/oauth-protected-resource" <> mcpPath)


mcpPath :: Text
mcpPath = "/api/v1/mcp"


onAppHost :: Text -> Text -> Maybe Text -> Text
onAppHost path hostUrl hostM = fst (T.breakOn "://" hostUrl) <> "://" <> fromMaybe home (mfilter sibling hostM) <> path
  where
    home = hostOf hostUrl
    parent = T.drop 1 $ T.dropWhile (/= '.') home
    sibling h = T.all (\c -> isAlphaNum c || c `elem` (".-:" :: String)) h && (h == home || "." `T.isInfixOf` parent && ("." <> parent) `T.isSuffixOf` h)


-- | Whether a URL is @path@ on one of this app's hosts: an OAuth @resource@ naming the MCP
-- endpoint, or (with an empty path) a browser @Origin@.
--
-- >>> map (isAppUrl mcpPath "https://app.monoscope.tech/") ["https://api.monoscope.tech/api/v1/mcp", "https://app.monoscope.tech/api/v1/mcp", "https://evil.test/api/v1/mcp", "https://api.monoscope.tech/api/v1/events"]
-- [True,True,False,False]
-- >>> map (isAppUrl "" "https://app.monoscope.tech/") ["https://api.monoscope.tech", "https://app.monoscope.tech.evil.test", "null"]
-- [True,False,False]
isAppUrl :: Text -> Text -> Text -> Bool
isAppUrl path hostUrl u = u == onAppHost path hostUrl (Just $ hostOf u)


-- | MCP clients start OAuth discovery from this challenge (RFC 9728). No @scope@: the metadata
-- lists it, and directory reviewers (Grok/Cursor) reject a challenge that carries more.
mcpChallenge :: Text -> Request -> (HeaderName, ByteString)
mcpChallenge hostUrl req = ("WWW-Authenticate", encodeUtf8 $ "Bearer resource_metadata=\"" <> mcpResourceMetadata hostUrl (decodeUtf8 <$> requestHeaderHost req) <> "\"")


hostOf :: Text -> Text
hostOf = T.takeWhile (/= '/') . T.drop 3 . snd . T.breakOn "://"


apiKeyAuthHandler :: Logger -> AuthContext -> ApiKeyAuthContext
apiKeyAuthHandler logger env = mkAuthHandler \req -> do
  let mcp = decodeUtf8 (rawPathInfo req) `elem` ([mcpPath, mcpPath <> "/"] :: [Text])
      -- An OAuth token's audience is the MCP endpoint alone (RFC 8707); anywhere else it is no credential.
      mbAuth = mfilter (\a -> mcp || not (oauthTokenPrefix `T.isPrefixOf` stripBearer a)) $ L.lookup hAuthorization (requestHeaders req) <&> decodeUtf8
      mbHeaderPid = Projects.projectIdFromText . decodeUtf8 =<< L.lookup "X-Project-Id" (requestHeaders req)
      runEffs :: Eff '[Log, EHasql.Hasql, Effectful.Reader.Static.Reader AuthContext, IOE] a -> Handler a
      runEffs act =
        liftIO
          $ act
          & Logging.runLog (show env.config.environment) logger env.config.logLevel
          & EHasql.runHasqlPool env.hasqlPool
          & Effectful.Reader.Static.runReader env
          & runEff
      challenge e
        | mcp && errHTTPCode e == 401 = e{errHeaders = mcpChallenge env.config.hostUrl req : errHeaders e}
        | otherwise = e
  authed <- join <$> traverse (runEffs . (`resolveApiPrincipal` mbHeaderPid)) mbAuth
  principal <- case (mbHeaderPid, authed) of
    -- Demo project: world-readable, mirrors the web UI bypass in `sessionByID`.
    (Just pid, _) | pid == Projects.demoProjectId, ((.projectId) <$> authed) /= Just pid -> pure $ DemoReader pid
    (_, Just resolved) -> pure resolved
    -- A lapsed login session says why and how to recover; anything else stays generic.
    _ -> do
      -- Why a client's credential was refused, without the credential: scheme, token shape, length.
      whenJust (guard mcp *> mbAuth) \a -> runEffs $ Log.logInfo "mcp: credential refused" $ AE.object ["scheme" AE..= T.takeWhile (/= ' ') a, "oauth_token" AE..= (oauthTokenPrefix `T.isPrefixOf` stripBearer a), "length" AE..= T.length a]
      T.throwError . challenge . refusal =<< case UUID.fromText . stripBearer =<< mbAuth of
        Nothing -> pure $ maybe MissingAuthorization (const InvalidCredentials) mbAuth
        Just sid ->
          runEffs (Projects.sessionLapse $ Projects.PersistentSessionId sid) <&> \case
            Nothing -> InvalidCredentials
            Just Projects.SessionIdle -> SessionExpired
            Just Projects.SessionUserInactive -> AccountDeactivated
  maybe (pure principal) (T.throwError . refusal) (principalRefusal principal req)


-- | Why @principal@ may not make this request, if it may not. A session token carries its
-- member's role, which every handler ignores (a viewer could PATCH themselves to admin), and
-- every handler sees only the project id (an anonymous demo caller could mint keys). So the
-- demo reader and a viewer only read, search and speak MCP, whose tool calls each meet this
-- check again in 'Web.MCP.runTool', and only an admin writes members, API keys, teams or
-- the project. An API key is a project credential, not an administrator, so it may not
-- administer those either.
-- Matched by path segment, since MCP calls arrive without the @/api/v1@ prefix, and on
-- 'rawPathInfo': at Servant's auth check routing has already consumed 'pathInfo'.
--
-- >>> import Network.Wai (defaultRequest)
-- >>> let req m p = defaultRequest{requestMethod = m, rawPathInfo = p}
-- >>> map (principalRefusal (Editor Projects.demoProjectId)) [req "PATCH" "/members/x", req "POST" "/api/v1/api_keys", req "GET" "/members", req "POST" "/projects/x"]
-- [Just InsufficientRole,Just InsufficientRole,Nothing,Nothing]
-- >>> map (principalRefusal (Viewer Projects.demoProjectId)) [req "GET" "/api/v1/api_keys", req "GET" "/api_keys/x", req "GET" "/api/v1/events", req "GET" "/api_keys/", req "GET" "/api/v1/api%5Fkeys"]
-- [Just InsufficientRole,Just InsufficientRole,Nothing,Just InsufficientRole,Just InsufficientRole]
--
-- A 'ScopeFull' key writes but never reads keys: a legacy token is one deployment-wide keystream
-- XOR its key id, so a listed id is that key's token. 'ScopeRead' may only read (like a viewer, so
-- it also cannot enumerate keys); 'ScopeIngest' may only POST session-replay to @rrweb@ — a
-- browser-published SDK key that leaks can neither read telemetry nor write anything else.
-- (Telemetry ingest — OTLP @\/v1\/traces@ etc. — is a separate route that never reaches here.)
--
-- >>> map (principalRefusal (APIKey Projects.demoProjectId ScopeFull)) [req "GET" "/api/v1/events", req "POST" "/api/v1/events/query", req "POST" "/api/v1/monitors", req "POST" "/api/v1/rrweb", req "POST" "/api/v1/api_keys", req "GET" "/api/v1/api_keys"]
-- [Nothing,Nothing,Nothing,Nothing,Just InsufficientRole,Just InsufficientRole]
-- >>> map (principalRefusal (APIKey Projects.demoProjectId ScopeRead)) [req "GET" "/api/v1/events", req "POST" "/api/v1/events/query", req "POST" "/api/v1/monitors", req "POST" "/api/v1/rrweb", req "GET" "/api/v1/api_keys"]
-- [Nothing,Nothing,Just InsufficientRole,Just InsufficientRole,Just InsufficientRole]
-- >>> map (principalRefusal (APIKey Projects.demoProjectId ScopeIngest)) [req "GET" "/api/v1/events", req "POST" "/api/v1/events/query", req "POST" "/api/v1/rrweb", req "POST" "/api/v1/monitors"]
-- [Just InsufficientRole,Just InsufficientRole,Nothing,Just InsufficientRole]
principalRefusal :: ApiPrincipal -> Request -> Maybe ApiError
principalRefusal principal req = case principal of
  Authenticated _ -> Nothing
  APIKey _ ScopeFull -> InsufficientRole <$ guard (write && adminTarget || target == Just "api_keys")
  APIKey _ ScopeRead -> InsufficientRole <$ guard (not readOnly || target == Just "api_keys")
  APIKey _ ScopeIngest -> InsufficientRole <$ guard (target /= Just "rrweb")
  Editor _ -> InsufficientRole <$ guard (write && adminTarget)
  Viewer _ -> InsufficientRole <$ guard (not readOnly || target == Just "api_keys")
  DemoReader _ -> DemoReadOnly <$ guard (not readOnly || target == Just "api_keys")
  where
    target = viaNonEmpty head unprefixed
    adminTarget = any (`elem` ["members", "api_keys", "teams", "project"]) target
    write = requestMethod req `notElem` [methodGet, methodHead]
    readOnly = not write || requestMethod req == methodPost && any (`BS.isSuffixOf` rawPathInfo req) ["/events/query", "/mcp"]
    unprefixed = case decodePathSegments (rawPathInfo req) of "api" : "v1" : rest -> rest; ps -> ps


-- | A POST behind 'authHandler', whose cross-site check means no other site can sign a visitor
-- out. Clearing the cookie alone left the session row valid forever: a copied cookie or a CLI
-- token kept working after logout. The shared demo guest session is never deleted.
logoutH :: ATAuthCtx (Headers '[Header "Location" Text, Header "Set-Cookie" SetCookie] NoContent)
logoutH = do
  deleteSession . (.sessionId) =<< Projects.getSession
  envCfg <- asks @AuthContext (.config)
  let redirectTo = envCfg.auth0Domain <> "/v2/logout?client_id=" <> envCfg.auth0ClientId <> "&returnTo=" <> envCfg.auth0LogoutRedirect
  pure $ addHeader redirectTo $ addHeader Projects.emptySessionCookie NoContent


-- | What @GET /logout@ (old links, bookmarks) shows: a GET must not sign anyone out, since any site can make a browser send one.
logoutConfirmPage :: Html ()
logoutConfirmPage = plainPage_ "Sign out" do
  h1_ [class_ "text-xl font-semibold text-textStrong"] "Sign out of Monoscope?"
  div_ [class_ "mt-6 grid grid-cols-2 gap-3"] do
    a_ [href_ "/", class_ "btn btn-ghost ring-1 ring-strokeWeak"] "Cancel"
    signOutButton_ [class_ "btn btn-primary w-full"] "Sign out"


-- | The bare centred page the auth flows show outside the app shell.
plainPage_ :: Monad m => Text -> HtmlT m () -> HtmlT m ()
plainPage_ title body = html_ [lang_ "en"] do
  head_ do
    title_ $ toHtml $ "Monoscope - " <> title
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    link_ [rel_ "stylesheet", href_ (assetUrl "/public/assets/css/tailwind.min.css")]
    -- These pages have no session to read a theme from, so the OS preference picks it before the first paint.
    script_ "document.documentElement.dataset.theme = matchMedia('(prefers-color-scheme: dark)').matches ? 'dark' : 'light'"
  body_ [class_ "min-h-screen bg-bgBase text-textStrong antialiased"] do
    main_ [class_ "mx-auto flex w-full max-w-md flex-col items-center px-4 py-12 sm:py-20"] do
      a_ [href_ "/", class_ "mb-8"] $ toHtmlRaw $ renderText $ brandLogo_ "h-6"
      div_ [class_ "w-full rounded-2xl bg-bgRaised p-6 shadow-sm ring-1 ring-strokeWeak sm:p-8"] body


-- | The CLI's logout: it holds its session as a bearer, not a cookie, so 'logoutH' never saw it.
deviceLogoutH :: Maybe Text -> ATBaseCtx NoContent
deviceLogoutH authM = NoContent <$ whenJust (Projects.PersistentSessionId <$> (UUID.fromText . stripBearer =<< authM)) deleteSession


-- | The account behind a CLI login and its projects. An OAuth token is no credential here: its audience is the MCP endpoint.
deviceAccountH :: Maybe Text -> ATBaseCtx Wire.AccountInfo
deviceAccountH authM =
  runMaybeT (hoistMaybe (mfilter (not . T.isPrefixOf oauthTokenPrefix) (stripBearer <$> authM)) >>= bearerSessions) >>= \case
    Just (sess :| _, _) -> pure Wire.AccountInfo{email = CI.original sess.user.getUser.email, projects = projectInfos sess}
    Nothing -> throwError err401


deleteSession :: DB es => Projects.PersistentSessionId -> Eff es ()
deleteSession sid = unless (sid == demoGuestSessionId) $ EHasql.interpExecute_ [HI.sql| DELETE FROM users.persistent_sessions WHERE id = #{sid.getPersistentSessionId} |]


-- | Persist the user-selected language as a long-lived cookie, then bounce
-- back to wherever they came from. Accessible without auth (the language
-- switcher in the public auth pages must work pre-login).
setLanguageH :: Text -> Maybe Text -> ATBaseCtx (Headers '[Header "Location" Text, Header "Set-Cookie" SetCookie] NoContent)
setLanguageH langText redirectToM = pure $ addHeader (safeRedirect redirectToM) $ addHeader (I18n.languageSetCookieBS $ I18n.parseLanguage langText) NoContent


loginRedirectH :: Maybe Text -> ATBaseCtx (Headers '[Header "Location" Text, Header "Set-Cookie" SetCookie] NoContent)
loginRedirectH redirectToM = do
  envCfg <- asks @AuthContext (.config)
  when envCfg.basicAuthEnabled $ throwError basicAuthChallenge
  pure $ addHeader ("/login?redirect_to=" <> toUriStr (safeRedirect redirectToM)) $ addHeader emptySessionCookie NoContent


loginH
  :: Maybe Text
  -> Maybe Text -- screen_hint: "signup" opens Auth0's sign-up tab
  -> Maybe Text -- login_hint: pre-fills the email field
  -> Maybe Text -- connection: an Auth0 connection ("github", "google-oauth2") skips its chooser for that provider
  -> Maybe Text -- prompt: "login" asks again instead of reusing the browser's Auth0 session, to switch accounts
  -> ATBaseCtx (Headers '[Header "Location" Text, Header "Set-Cookie" SetCookie, Header "Set-Cookie" SetCookie] NoContent)
loginH redirectToM screenHintM loginHintM connectionM promptM = do
  envCfg <- asks @AuthContext (.config)
  when envCfg.basicAuthEnabled $ throwError basicAuthChallenge
  stateVar <- UUID.toText <$> genUUID
  let escapedUri = escapedQueryPartial $ envCfg.auth0Callback <> "?redirect_to=" <> toUriStr (safeRedirect redirectToM)
      hintParam name = maybe "" (\v -> "&" <> name <> "=" <> decodeUtf8 (urlEncode True $ encodeUtf8 v))
      redirectTo = envCfg.auth0Domain <> "/authorize?response_type=code&client_id=" <> envCfg.auth0ClientId <> "&redirect_uri=" <> escapedUri <> "&state=" <> stateVar <> "&scope=openid profile email" <> hintParam "screen_hint" screenHintM <> hintParam "login_hint" loginHintM <> hintParam "connection" connectionM <> hintParam "prompt" promptM
  pure $ addHeader redirectTo $ addHeader emptySessionCookie $ addHeader (oauthStateCookie loginStateCookie stateVar) NoContent


data AuthMode = LogIn | SignUp
  deriving stock (Eq, Show)


-- | The public log-in / sign-up page, where visitors arrive from the website. Each button ends in
-- 'loginH': social ones name their Auth0 connection, email continues on Auth0's password step.
data AuthPage = AuthPage {mode :: AuthMode, redirectTo :: Text, email :: Maybe Text, failed :: Bool}
  deriving stock (Show)


-- | @screen_hint=signup@ (invite emails, "Start for free") opens sign-up; @login_hint@ pre-fills the email.
loginPageH :: Maybe Text -> Maybe Text -> Maybe Text -> Bool -> Maybe ByteString -> ATBaseCtx (PageCtx AuthPage)
loginPageH redirectToM screenHintM loginHintM failed cookieM = do
  envCfg <- asks @AuthContext (.config)
  when envCfg.basicAuthEnabled $ throwError basicAuthChallenge
  let mode = bool LogIn SignUp (screenHintM == Just "signup")
      -- The website is light, so first visits are too; a returning user keeps the theme they picked.
      theme = bool "light" "dark" (L.lookup "theme" (foldMap parseCookies cookieM) == Just "dark")
  pure $ PageCtx def{pageTitle = bool "Log in" "Sign up" (mode == SignUp) <> " — Monoscope", config = envCfg, guestTheme = Just theme} AuthPage{mode, redirectTo = safeRedirect redirectToM, email = loginHintM, failed}


instance ToHtml AuthPage where
  toHtmlRaw = toHtml
  toHtml p = toHtml @(Html ()) $ div_ [class_ "flex min-h-screen gap-4 bg-bgBase p-4 text-textStrong"] do
    let signup = p.mode == SignUp
        switchUrl = "/login?" <> decodeUtf8 (renderSimpleQuery False (("redirect_to", encodeUtf8 p.redirectTo) : [("screen_hint", "signup") | not signup]))
        provider conn cls icon label = a_ [href_ $ "/login/start?" <> decodeUtf8 (renderSimpleQuery False (("redirect_to", encodeUtf8 p.redirectTo) : ("connection", conn) : [("screen_hint", "signup") | signup])), term "hx-preload" "false", class_ $ "btn h-11 w-full gap-2.5 text-sm font-medium " <> cls] $ icon >> label
    main_ [class_ "flex min-w-0 flex-1 flex-col px-4 py-6 sm:px-8"] do
      header_ [class_ "flex flex-wrap items-center justify-between gap-4 text-sm text-textWeak"] do
        a_ [href_ "https://monoscopehq.com", Aria.label_ "Monoscope home"] $ brandLogo_ "h-7"
        p_ $ bool ("New to Monoscope? " >> a_ [href_ switchUrl, class_ "font-medium text-textBrand hover:underline"] "Start for free") ("Already have an account? " >> a_ [href_ switchUrl, class_ "font-medium text-textBrand hover:underline"] "Log in") signup
      div_ [class_ "flex flex-1 items-center justify-center py-10"] $ div_ [class_ "flex w-full max-w-sm flex-col gap-6"] do
        div_ [class_ "flex flex-col gap-2"] do
          h1_ [class_ "text-3xl font-medium tracking-tight"] $ bool "Welcome back" "Start free. See your first trace in minutes." signup
          p_ [class_ "text-base text-textWeak"] $ bool "Log in to see what happened in production while you were away." "Free up to 10k events a day. No credit card." signup
        when p.failed $ div_ [role_ "alert", class_ "flex items-center gap-2 rounded-lg border border-strokeError-weak bg-fillError-weak px-3 py-2 text-sm text-textError"] do
          faSprite_ "circle-exclamation" "solid" "size-4 shrink-0"
          "We couldn't finish signing you in. Please try again."
        div_ [class_ "flex flex-col gap-2.5"] do
          provider "github" "border-0 bg-textStrong text-bgBase hover:opacity-90" (faSprite_ "github" "solid" "size-4.5") $ bool "Continue with GitHub" "Sign up with GitHub" signup
          provider "google-oauth2" "border-strokeStrong bg-bgRaised text-textStrong hover:bg-fillHover" googleIcon_ $ bool "Continue with Google" "Sign up with Google" signup
        div_ [class_ "flex items-center gap-3 text-xs uppercase tracking-wider text-textWeak before:h-px before:flex-1 before:bg-strokeWeak after:h-px after:flex-1 after:bg-strokeWeak"] "or with email"
        form_ [action_ "/login/start", method_ "get", class_ "flex flex-col gap-4"] do
          input_ [type_ "hidden", name_ "redirect_to", value_ p.redirectTo]
          when signup $ input_ [type_ "hidden", name_ "screen_hint", value_ "signup"]
          label_ [class_ "flex flex-col gap-1.5 text-sm font-medium"] do
            "Work email"
            input_ ([type_ "email", name_ "login_hint", required_ "", autocomplete_ "email", placeholder_ "you@company.com", class_ "input h-11 w-full text-base font-normal"] <> foldMap (pure . value_) p.email)
          button_ [type_ "submit", class_ "btn btn-primary h-11 w-full gap-2 text-sm font-medium"] do
            bool "Continue with email" "Create free account" signup
            faSprite_ "arrow-right" "regular" "size-3.5"
          when signup $ p_ [class_ "text-center text-xs text-textWeak"] do
            "By signing up you agree to the "
            a_ [href_ "https://monoscopehq.com/terms-and-conditions/", class_ "text-textBrand hover:underline"] "Terms"
            " and "
            a_ [href_ "https://monoscopehq.com/privacy-policy/", class_ "text-textBrand hover:underline"] "Privacy Policy"
            "."
        a_ [href_ "https://www.trustpilot.com/review/apitoolkit.io", class_ "flex items-center justify-center gap-2 text-sm text-textWeak hover:text-textStrong"] do
          faSprite_ "star" "solid" "size-3.5 text-[#00B67A]"
          "Rated 4.5 out of 5 on Trustpilot"
      footer_ [class_ "flex flex-wrap items-center justify-between gap-3 text-xs text-textWeak"] do
        a_ [href_ "https://github.com/monoscope-tech/monoscope", class_ "hover:text-textStrong"] "Prefer to self-host? It's open source ↗"
        div_ [class_ "flex gap-4"] $ forM_ ([("Terms", "https://monoscopehq.com/terms-and-conditions/"), ("Privacy", "https://monoscopehq.com/privacy-policy/"), ("Status", "https://status.monoscope.tech/")] :: [(Html (), Text)]) \(t, u) -> a_ [href_ u, class_ "hover:text-textStrong"] t
    -- The website's hero art, so arriving from monoscopehq.com doesn't land on a blank page.
    aside_ [class_ "relative hidden min-h-[40rem] flex-[1.15] flex-col justify-between overflow-hidden rounded-box p-10 text-white lg:flex"] do
      img_ [src_ (assetUrl "/public/assets/auth/sky-morning.webp"), alt_ "", class_ "absolute inset-0 size-full object-cover object-[65%_40%] dark:hidden"]
      img_ [src_ (assetUrl "/public/assets/auth/sky-night.webp"), alt_ "", class_ "absolute inset-0 hidden size-full object-cover object-[70%_50%] dark:block"]
      div_ [class_ "absolute inset-0 bg-linear-to-b from-[#0e2a6e]/40 via-transparent to-[#000626]/50"] ""
      h2_ [class_ "relative max-w-lg text-5xl font-medium tracking-tight [text-shadow:0_2px_24px_rgb(0_20_80/0.35)]"]
        $ bool ("Know what happened." >> br_ [] >> span_ [class_ "text-white/80"] "Fix it. Prove it.") "Catch failures before your customers report them." signup
      div_ [class_ "relative flex max-w-md flex-col gap-3"] do
        let card = div_ [class_ "flex flex-col gap-3 rounded-xl border border-strokeWeak bg-bgRaised p-4 text-textStrong shadow-sm"]
        if signup
          then do
            card $ forM_ perks \(t, d) -> div_ [class_ "flex gap-3"] do
              faSprite_ "circle-check" "solid" "mt-0.5 size-4 shrink-0 text-textBrand"
              div_ $ p_ [class_ "text-sm font-medium"] t >> p_ [class_ "text-xs text-textWeak"] d
            div_ [class_ "grid grid-cols-2 gap-3"] $ forM_ ([("20x", "faster MTTR at Blockradar"), ("780+", "OpenTelemetry integrations")] :: [(Html (), Html ())]) \(n, l) ->
              div_ [class_ "rounded-xl bg-black/40 px-4 py-3"] $ p_ [class_ "text-2xl font-medium"] n >> p_ [class_ "text-xs text-white/85"] l
          else do
            card do
              div_ [class_ "flex flex-wrap items-center gap-2 text-xs"] do
                span_ [class_ "rounded bg-fillError-weak px-1.5 py-0.5 font-semibold text-textError"] "CRITICAL"
                span_ [class_ "font-mono text-textWeak"] "checkout · POST /get-quote"
              p_ [class_ "text-sm font-medium"] "Shipping quote failure in checkout service"
              p_ [class_ "flex gap-2 rounded-lg bg-fillBrand-weak px-3 py-2 text-xs text-textStrong"] do
                faSprite_ "sparkles" "regular" "mt-0.5 size-3.5 shrink-0 text-textBrand"
                span_ $ strong_ "AI SRE " >> "found the root cause and opened a fix PR, with the failing request attached."
            figure_ [class_ "rounded-xl bg-black/40 p-4"] do
              blockquote_ [class_ "text-sm"] "“It integrated effortlessly with my application and provided valuable API insights.”"
              figcaption_ [class_ "mt-2 text-xs text-white/85"] "Odohi David · CTO, Grovepay"
    where
      perks :: [(Html (), Html ())]
      perks =
        [ ("Logs, traces, metrics and session replay", "Every request and response, unsampled, in one place.")
        , ("An AI SRE on call from day one", "Finds the cause and opens a fix PR with the failing request as evidence.")
        , ("Two-minute setup", "Let your coding agent instrument the project, or point any OTel exporter at us.")
        , ("Cloud or self-hosted", "Open source, with the option to keep data in your own S3 bucket.")
        ]
      googleIcon_ = toHtmlRaw @Text "<svg aria-hidden=\"true\" class=\"size-4.5\" viewBox=\"0 0 48 48\"><path fill=\"#FFC107\" d=\"M43.6 20.5H42V20H24v8h11.3C33.7 32.7 29.2 36 24 36c-6.6 0-12-5.4-12-12s5.4-12 12-12c3.1 0 5.8 1.2 7.9 3.1l5.7-5.7C34 6.1 29.3 4 24 4 12.9 4 4 12.9 4 24s8.9 20 20 20 20-8.9 20-20c0-1.3-.1-2.4-.4-3.5z\"/><path fill=\"#FF3D00\" d=\"M6.3 14.7l6.6 4.8C14.7 15.1 19 12 24 12c3.1 0 5.8 1.2 7.9 3.1l5.7-5.7C34 6.1 29.3 4 24 4 16.3 4 9.7 8.3 6.3 14.7z\"/><path fill=\"#4CAF50\" d=\"M24 44c5.2 0 9.9-2 13.4-5.2l-6.2-5.2C29.2 35.1 26.7 36 24 36c-5.2 0-9.6-3.3-11.3-7.9l-6.5 5C9.5 39.6 16.2 44 24 44z\"/><path fill=\"#1976D2\" d=\"M43.6 20.5H42V20H24v8h11.3c-.8 2.2-2.2 4.2-4.1 5.6l6.2 5.2C37 39.2 44 34 44 24c0-1.3-.1-2.4-.4-3.5z\"/></svg>"


-- | The browser that starts a login carries its @state@ back to 'authCallbackH'. Unchecked, any
-- valid code was accepted from any browser: a link to the callback with the attacker's own
-- code silently signed the victim into the attacker's account (login CSRF). Expired once redeemed.
oauthStateCookie :: ByteString -> Text -> SetCookie
oauthStateCookie name st = defaultSetCookie{setCookieName = name, setCookieValue = encodeUtf8 st, setCookiePath = Just "/", setCookieHttpOnly = True, setCookieSecure = True, setCookieSameSite = Just sameSiteLax, setCookieMaxAge = Just 600}


oauthStateMatches :: ByteString -> Maybe Text -> Maybe ByteString -> Bool
oauthStateMatches name stateM cookieM = or $ liftA2 constEqText stateM (decodeUtf8 <$> L.lookup name (maybe [] parseCookies cookieM))


loginStateCookie :: ByteString
loginStateCookie = "monoscope_oauth_state"


-- authCallbackH will accept a request with code and state, and use that code to queery auth- for an auth token, and then for user info
-- it then uses this user info to check if we already have that user in our db. And if we have that user in the db,
-- would simply create a new session. If we dont have the user (by that email), then create the user and still create a session with that user.
authCallbackH
  :: Maybe Text
  -> Maybe Text -- state variable from auth0
  -> Maybe Text
  -> Maybe ByteString -- Cookie
  -> Maybe ByteString -- User-Agent
  -> Maybe ByteString -- CF-IPCountry
  -> ATBaseCtx (Headers '[Header "Location" Text, Header "Set-Cookie" SetCookie, Header "Set-Cookie" SetCookie, Header "Set-Cookie" SetCookie] (Html ()))
authCallbackH codeM stateM redirectToM cookieM userAgentM countryM = do
  envCfg <- ask @AuthContext
  when envCfg.config.basicAuthEnabled $ throwError basicAuthChallenge
  pool <- asks pool
  resp <- runExceptT do
    code <- hoistEither $ note "invalid code " codeM
    unless (oauthStateMatches loginStateCookie stateM cookieM)
      $ hoistEither (Left ("oauth state does not match this browser's login" :: Text))
    r <-
      ExceptT
        $ tryHttp
        $ W.post
          (toString $ envCfg.config.auth0Domain <> "/oauth/token")
          ( [ "grant_type" := ("authorization_code" :: String)
            , "client_id" := envCfg.config.auth0ClientId
            , "client_secret" := envCfg.config.auth0Secret
            , "code" := code
            , "redirect_uri" := envCfg.config.auth0Callback
            ]
              :: [FormParam]
          )
    accessToken <- hoistEither $ note "invalid access_token in response" $ r L.^? responseBody . key "access_token" . _String
    let opts = defaults & header "Authorization" L..~ ["Bearer " <> encodeUtf8 @Text @ByteString accessToken]
    resp <- ExceptT $ tryHttp $ W.getWith opts (toString $ envCfg.config.auth0Domain <> "/userinfo")
    let field k = fromMaybe "" $ resp L.^? responseBody . key k . _String
    -- Accounts are keyed by email, so an IdP login whose email is not proven verified could
    -- claim whoever holds that address (sudo users and invites included), or create the account
    -- its real owner later signs into while the creator keeps a session.
    let verified = resp L.^? responseBody . key "email_verified"
    unless (verified == Just (AE.Bool True) || isNothing verified && envCfg.config.auth0TrustMissingEmailVerified)
      $ hoistEither (Left ("unverified email" :: Text))
    lift do
      (sessId, signin) <- authorizeUserAndPersist (hostedKitKey envCfg.config) Nothing (field "given_name") (field "family_name") (field "picture") (field "email")
      (sessId,) <$> case signin of
        Existing _ -> pure Nothing
        Created uid -> AdConversions.recordSignup uid $ catMaybes [(hCookie,) <$> cookieM, (hUserAgent,) <$> userAgentM, ("CF-IPCountry",) <$> countryM]
  case resp of
    Left err -> Logging.logAttention "unable to process auth callback page" err >> throwError err302{errHeaders = [("Location", "/login?auth0_callback_failure")]}
    Right (persistentSessId, signupCookieM) -> pure $ addHeader (safeRedirect redirectToM) $ addHeader (oauthStateCookie loginStateCookie ""){setCookieMaxAge = Just 0} $ addHeader (craftSessionCookie persistentSessId True) $ maybe noHeader addHeader signupCookieM do
      html_ do
        head_ $ meta_ [httpEquiv_ "refresh", content_ "1;url=/"]
        body_ $ a_ [href_ $ safeRedirect redirectToM] "Continue to Monoscope"


-- | The user behind an email address, created on first sight.
--
-- Split out of 'authorizeUserAndPersist' so the demo guest can resolve its user without also
-- minting a session row — the whole point of 'demoGuestSession' is that it does not.
userIdForEmail :: (DB es, Time :> es, UUIDEff :> es) => Bool -> Text -> Text -> Text -> Text -> Eff es Signin
userIdForEmail sudo firstName lastName picture email =
  Projects.userByEmail email >>= \case
    Just user -> pure $ Existing user.id
    Nothing -> do
      user <- Projects.createUser firstName lastName picture email
      -- Basic-auth users are admins of their own deployment. Only the basic-auth channel says
      -- so: an IdP sign-up as x@basic-auth.local used to be minted sudo from the email text.
      -- The annotation disambiguates 'isSudo', which 'Projects.PersistentSession' also has.
      let userWithSudo :: Projects.User
          userWithSudo = if sudo then user{Projects.isSudo = True} else user
      Projects.insertUser userWithSudo
      pure $ Created userWithSudo.id


data Signin = Existing {userId :: Projects.UserId} | Created {userId :: Projects.UserId}


authorizeUserAndPersist :: (DB es, HTTP :> es, Time :> es, UUIDEff :> es) => Maybe Text -> Maybe ByteString -> Text -> Text -> Text -> Text -> Eff es (Projects.PersistentSessionId, Signin)
authorizeUserAndPersist convertkitApiKeyM credential firstName lastName picture email = do
  signin <- userIdForEmail (isJust credential) firstName lastName picture email
  persistentSessId <- Projects.newSession credential signin.userId
  _ <- whenJust convertkitApiKeyM \ckKey -> addConvertKitUser ckKey email firstName lastName
  pure (persistentSessId, signin)


htmlServerError :: EnvConfig -> Int -> ServerError
htmlServerError envCfg code = ServerError{errHTTPCode = code, errBody = errorPageHtml envCfg code, errReasonPhrase = "", errHeaders = [("Content-Type", "text/html")]}


-- | Servant's own rejections (no route, unparseable capture/query/body): the 'ApiProblem'
-- envelope under @/api/v1@, the HTML error page elsewhere. Gated on @rawPathInfo@: routing has
-- already consumed @pathInfo@.
servantRejection :: EnvConfig -> ApiError -> Request -> ServerError
servantRejection envCfg e req
  | "/api/v1/" `BS.isPrefixOf` (rawPathInfo req <> "/") = err
  | otherwise = htmlServerError envCfg err.errHTTPCode
  where
    err = refusal e


errorPageHtml :: EnvConfig -> Int -> LByteString
errorPageHtml envCfg code = renderBS $ bodyWrapper def{pageTitle = title <> " — Monoscope", config = envCfg} do
  div_ [class_ "flex flex-col items-center justify-center min-h-[60vh] text-center gap-4 px-4"] do
    h1_ [class_ "text-7xl font-bold text-textWeak"] $ toHtml (show @Text code)
    h2_ [class_ "text-2xl font-semibold"] $ toHtml title
    p_ [class_ "text-textWeak max-w-md"] $ toHtml desc
    div_ [class_ "flex gap-3 mt-4"] do
      button_ [class_ "btn", onclick_ "history.back()"] "Go Back"
      a_ [href_ "/", class_ "btn btn-primary"] "Home"
  where
    (title, desc) :: (Text, Text) = case code of
      400 -> ("Bad Request", "The request could not be understood. Please check and try again.")
      401 -> ("Unauthorized", "You need to be logged in to access this page.")
      403 -> ("Forbidden", "You don't have permission to access this resource.")
      404 -> ("Not Found", "The page you're looking for doesn't exist or has been moved.")
      500 -> ("Internal Server Error", "Something went wrong on our end. Please try again later.")
      502 -> ("Bad Gateway", "We're having trouble connecting. Please try again shortly.")
      503 -> ("Service Unavailable", "We're temporarily offline for maintenance. Please try again soon.")
      c -> ("Error " <> show c, "An unexpected error occurred.")


data ClientMetadata = ClientMetadata
  { projectId :: Projects.ProjectId
  , topicId :: Text
  , pubsubProjectId :: Text
  , pubsubPushServiceAccount :: AE.Value
  }
  deriving stock (Generic, Show)
  deriving (ToJSON) via DAE.Snake ClientMetadata


-- Not instrumented: SDK clients poll this, some without a key, and the plugin's span would record
-- every 401 as an error (~1.9k an hour on prod); the request's server span still carries the status.
clientMetadataH :: Maybe Text -> NotInstrumented (ATBaseCtx ClientMetadata)
clientMetadataH Nothing = throwError err401
clientMetadataH (Just authTextB64) = do
  appCtx <- ask @AuthContext
  -- Resolved exactly like ingest: the stored key_prefix, live key and project, and a scope that may ingest.
  pid <- ProjectApiKeys.getProjectIdByApiKey (stripBearer authTextB64) >>= maybe (throwError err401) pure
  serviceAccountJson <-
    maybe (Logging.logAttention "clientMetadata: failed to decode service account from env" () >> throwError Servant.err500) pure
      $ AE.decodeStrict (B64.decodeBase64Lenient $ encodeUtf8 appCtx.config.monoscopePusherServiceAccountB64)
  pure
    $ ClientMetadata
      { projectId = pid
      , pubsubProjectId = "past-3"
      , topicId = fromMaybe "" $ listToMaybe appCtx.config.requestPubsubTopics
      , pubsubPushServiceAccount = serviceAccountJson
      }


-- | Device Authorization Flow (CLI login). Records who asked (client IP, user agent) so the
-- approver can tell their own terminal's request from a code someone else sent them.
deviceCodeH :: Maybe Text -> Maybe Text -> ATBaseCtx DeviceCodeResponse
deviceCodeH requesterIp userAgent = do
  envCfg <- asks @AuthContext (.config)
  deviceCode <- UUID.toText <$> genUUID
  (w1, w2, w3, w4) <- UUID.toWords <$> genUUID
  rowId <- genUUID
  now <- currentTime
  let expiresAt = addUTCTime 300 now
      userCode = deviceUserCode (w1, w2, w3, w4)
      -- No code in the link: whoever approves types the code their own terminal shows.
      verificationUri = hostPath envCfg.hostUrl "device"
  void
    $ EHasql.interpExecute
      [HI.sql| INSERT INTO users.device_auth_codes (id, device_code, user_code, expires_at, created_at, requester_ip, requester_agent)
               VALUES (#{rowId}, #{deviceCode}, #{userCode}, #{expiresAt}, #{now}, #{T.take 64 <$> requesterIp}, #{T.take 200 <$> userAgent}) |]
  pure DeviceCodeResponse{expiresIn = 300, ..}


-- | A code that adds whoever approves it at @/device@ to an all-projects MCP grant, and where to type it.
accountCode :: (DB es, UUIDEff :> es) => EnvConfig -> Text -> Eff es (Text, Text)
accountCode cfg bearerToken = do
  userCode <- deviceUserCode . UUID.toWords <$> genUUID
  (rowId, deviceCode) <- (,) <$> genUUID <*> (UUID.toText <$> genUUID)
  EHasql.interpExecute_
    [HI.sql| INSERT INTO users.device_auth_codes (id, device_code, user_code, expires_at, grant_id)
             SELECT #{rowId}, #{deviceCode}, #{userCode}, now() + interval '15 minutes', id FROM users.oauth_grants WHERE access_hash = #{tokenDigest $ stripBearer bearerToken} AND all_projects |]
  pure (userCode, hostPath cfg.hostUrl "device")


-- | Eight independent characters (40 bits) from a v4 UUID's random bits. The old code derived
-- its last two characters from the first four, leaving 2^20 codes that any logged-in user
-- could enumerate to bind someone else's waiting CLI to their own account.
--
-- >>> T.length (deviceUserCode (0, 0, 0, 0))
-- 8
-- >>> deviceUserCode (1, 0x00210000, 3, 0x001f0000)
-- "BAABDAA9"
deviceUserCode :: (Word32, Word32, Word32, Word32) -> Text
deviceUserCode (w1, w2, w3, w4) = toText [chars V.! fromIntegral ((w `shiftR` s) .&. 31) | w <- [w1, w2, w3, w4], s <- [0, 16]]
  where
    chars = V.fromList ("ABCDEFGHJKLMNPQRSTUVWXYZ23456789" :: [Char])


deviceTokenH :: Maybe Text -> ATBaseCtx DeviceTokenResponse
deviceTokenH mCode = do
  let errResp = pure . DeviceTokenResponse Nothing Nothing . Just
  case mCode of
    Nothing -> errResp "missing device_code"
    Just dCode -> do
      -- Single-use: atomically delete the approved row so two concurrent polls can't both redeem it.
      consumed <-
        EHasql.interp
          [HI.sql| DELETE FROM users.device_auth_codes
                   WHERE device_code = #{dCode} AND session_id IS NOT NULL AND expires_at > now()
                   RETURNING session_id |]
      case (consumed :: [Maybe UUID.UUID]) of
        (Just sessUuid : _) -> do
          mbSess <- Projects.getPersistentSession (Projects.PersistentSessionId sessUuid)
          pure $ DeviceTokenResponse (Just $ UUID.toText sessUuid) (projectInfos <$> mbSess) Nothing
        -- No approved row consumed: distinguish pending / expired / invalid (or already used).
        _ -> do
          rows <-
            EHasql.interp
              [HI.sql| SELECT session_id, expires_at FROM users.device_auth_codes WHERE device_code = #{dCode} |]
          now <- currentTime
          case rows of
            [] -> errResp "invalid_device_code"
            ((mbSessId, expiresAt) : _)
              | now > expiresAt -> errResp "expired_token"
              | Nothing <- (mbSessId :: Maybe UUID.UUID) -> errResp "authorization_pending"
              | otherwise -> errResp "invalid_device_code"


data DeviceCodeForm = DeviceCodeForm {code :: Text, confirm :: Maybe Bool}
  deriving stock (Generic)
  deriving anyclass (FromForm)


-- | Who asks for an approval: a CLI (address, program, time), or an MCP connection adding an account (client, owner's email).
data ApprovalRequester = FromCLI (Maybe Text) (Maybe Text) (Maybe UTCTime) | FromConnection Text Text


-- | Take the signed-in account back out of someone's MCP connection; its other accounts stay.
deviceUnlinkH :: UUID.UUID -> ATAuthCtx (RespHeaders (Html ()))
deviceUnlinkH grantId = do
  sess <- Projects.getSession
  unlinkAccount sess.user.id grantId
  deviceApproveH Nothing


unlinkAccount :: DB es => Projects.UserId -> UUID.UUID -> Eff es ()
unlinkAccount uid grantId =
  EHasql.interpExecute_ [HI.sql| DELETE FROM users.persistent_sessions WHERE user_id = #{uid} AND id IN (SELECT session_id FROM users.oauth_grant_accounts WHERE grant_id = #{grantId}) |]


-- | GET asks for the code; only the POST approves. A GET that approved let any link bind an
-- attacker's CLI device code to whoever clicked it, and a link carrying the code still made
-- approval one click, so the approver now types the code their own terminal shows. The first
-- POST only shows who requested the code; the approver confirms with a second.
deviceApproveH :: Maybe DeviceCodeForm -> ATAuthCtx (RespHeaders (Html ()))
deviceApproveH formM = do
  sess <- Projects.getSession
  result <- runExceptT $ forM formM \form -> do
    let userCode = T.toUpper $ T.strip form.code
        gone = hoistEither $ Left "Invalid, expired, or already used code."
    -- The shared demo guest is anyone on the internet; a session minted from it is no one's.
    when (Projects.isDemoGuest sess.user) $ hoistEither $ Left "Sign in to approve this."
    -- Check before minting: each failed guess used to leave a live, orphaned session row.
    pending <-
      lift
        $ EHasql.interpOne @(Maybe Text, Maybe Text, Maybe UTCTime, Maybe UUID.UUID, Maybe Text, Maybe Text, Maybe Projects.UserId)
          [HI.sql| SELECT d.requester_ip, d.requester_agent, d.created_at, d.grant_id, c.client_name, u.email::text, u.id FROM users.device_auth_codes d
                   LEFT JOIN users.oauth_grants g ON g.id = d.grant_id LEFT JOIN users.oauth_clients c ON c.client_id = g.client_id
                   LEFT JOIN users.persistent_sessions ps ON ps.id = g.session_id LEFT JOIN users.users u ON u.id = ps.user_id
                   WHERE d.user_code = #{userCode} AND d.session_id IS NULL AND d.expires_at > now() |]
    (ip, agent, createdAt, grantM, clientM, ownerM, ownerId) <- maybe gone pure pending
    let requester = case (,) <$> clientM <*> ownerM of
          Just (client, owner) -> FromConnection client owner
          Nothing -> FromCLI ip agent createdAt
    -- The likeliest slip: the browser is still signed in to the account the connection already has.
    when (ownerId == Just sess.user.id) $ hoistEither $ Left $ "This connection already has " <> CI.original sess.user.email <> ". Switch to the account you want to add, then enter the code again."
    if form.confirm /= Just True
      then pure $ Just (userCode, requester)
      else do
        credential <- lift $ asks @AuthContext $ basicCredential . (.config)
        persistentSessId <- lift $ Projects.newSession credential sess.user.id
        let sessUuid = persistentSessId.getPersistentSessionId
        updated <-
          lift
            $ EHasql.interpExecute
              [HI.sql| UPDATE users.device_auth_codes SET session_id = #{sessUuid}
                WHERE user_code = #{userCode} AND session_id IS NULL AND expires_at > now() |]
        when (updated == 0) gone
        whenJust grantM \grantId -> lift do
          -- Adding an account again replaces its session.
          unlinkAccount sess.user.id grantId
          EHasql.interpExecute_ [HI.sql| INSERT INTO users.oauth_grant_accounts (session_id, grant_id) VALUES (#{sessUuid}, #{grantId}) |]
        pure Nothing
  cfg <- asks @AuthContext (.config)
  linked :: [(UUID.UUID, Text, Text, UTCTime)] <-
    EHasql.interp
      [HI.sql| SELECT g.id, c.client_name, u.email::text, mine.created_at FROM users.oauth_grant_accounts a
               JOIN users.persistent_sessions mine ON mine.id = a.session_id JOIN users.oauth_grants g ON g.id = a.grant_id
               JOIN users.oauth_clients c ON c.client_id = g.client_id JOIN users.persistent_sessions ps ON ps.id = g.session_id JOIN users.users u ON u.id = ps.user_id
               WHERE mine.user_id = #{sess.user.id} ORDER BY mine.created_at DESC |]
  addRespHeaders $ plainPage_ "Device Authorization" do
    let email = span_ [class_ "font-medium text-textStrong"] $ toHtml $ CI.original sess.user.email
        switchAccount = unless cfg.basicAuthEnabled $ a_ [href_ "/login/start?redirect_to=/device&prompt=login", class_ "link mt-4 inline-block text-sm"] "Use a different account"
        caution body = div_ [class_ "mt-5 flex items-start gap-2 rounded-lg bg-fillWarning/10 p-3 text-sm text-textWarning", role_ "note"] do
          faSprite_ "triangle-exclamation" "solid" "mt-0.5 size-4 shrink-0"
          span_ body
    h1_ [class_ "text-xl font-semibold text-textStrong"] "Connect to Monoscope"
    case result of
      Left err -> p_ [class_ "mt-2 text-sm text-textError"] (toHtml err) >> switchAccount
      Right (Just Nothing) -> p_ [class_ "mt-2 text-sm text-textSuccess"] "Approved. You can close this tab. Accounts added to an assistant can be removed under Linked assistants in your user menu."
      Right (Just (Just (userCode, requester))) -> do
        let details (rows :: [(Html (), Maybe Text)]) = dl_ [class_ "mt-5 grid grid-cols-[auto_1fr] gap-x-4 gap-y-1.5 rounded-xl p-4 text-sm ring-1 ring-strokeWeak"] $ forM_ rows \(k, v) ->
              dt_ [class_ "text-textWeak"] k >> dd_ [class_ "break-all text-textStrong"] (toHtml $ fromMaybe "unknown" v)
        case requester of
          FromCLI ip agent createdAt -> do
            p_ [class_ "mt-2 text-sm text-textWeak"] $ "Sign the Monoscope CLI in as " <> email <> "?"
            details [("Requested from", ip), ("Program", agent), ("Requested at", toText . formatTime defaultTimeLocale "%F %T UTC" <$> createdAt)]
            caution $ "Approve only if you just ran " <> code_ [class_ "font-mono"] "monoscope auth login" <> " from this device and location. Anyone you approve gets access to your account."
          FromConnection client owner -> do
            p_ [class_ "mt-2 text-sm text-textWeak"] $ "Let this AI assistant also use every project of " <> email <> ", with your role in each?"
            details [("Assistant", Just client), ("Connected by", Just owner)]
            caution "Approve only if that account is yours and you just asked this assistant to add another. Whoever uses it gets your access."
        form_ [method_ "POST", action_ "/device", class_ "mt-6"] do
          input_ [type_ "hidden", name_ "code", value_ userCode]
          input_ [type_ "hidden", name_ "confirm", value_ "true"]
          button_ [type_ "submit", class_ "btn btn-primary w-full"] "Approve"
        a_ [href_ "/", class_ "btn btn-ghost mt-2 w-full"] "Cancel"
        switchAccount
      Right Nothing -> do
        p_ [class_ "mt-2 text-sm text-textWeak"] $ "Signed in as " <> email <> "."
        switchAccount
        caution "Only continue if you just ran monoscope auth login, or asked your AI assistant to add this account. Anyone with this code gets access to your account."
        form_ [method_ "POST", action_ "/device", class_ "mt-6"] do
          label_ [class_ "block text-sm font-medium text-textStrong"] do
            "Code from your terminal or assistant"
            input_ [name_ "code", required_ "", autocomplete_ "off", class_ "input mt-2 w-full text-center font-mono text-lg uppercase tracking-[0.2em]"]
          button_ [type_ "submit", class_ "btn btn-primary mt-4 w-full"] "Continue"
        section_ [class_ "mt-8 border-t border-strokeWeak pt-6"] do
          h2_ [class_ "text-sm font-semibold text-textStrong"] "Linked assistants"
          p_ [class_ "mt-1 text-sm text-textWeak"] if null linked then "This account has not been added to anyone's AI assistant." else "You added this account to these connections. Removing one ends its access to your projects at once."
          unless (null linked) $ ul_ [class_ "mt-3 divide-y divide-strokeWeak rounded-xl ring-1 ring-strokeWeak"] $ forM_ linked \(grantId, client, owner, since) ->
            li_ [class_ "flex items-center gap-3 px-3 py-2.5"] do
              div_ [class_ "min-w-0 flex-1 text-sm"] do
                p_ [class_ "truncate font-medium text-textStrong"] $ toHtml client
                p_ [class_ "break-words text-xs text-textWeak"] $ toHtml $ "Connected by " <> owner <> ", added " <> toText (formatTime defaultTimeLocale "%-d %b %Y" since)
              form_ [method_ "POST", action_ $ "/device/connections/" <> UUID.toText grantId <> "/remove"]
                $ button_ [type_ "submit", class_ "btn btn-sm btn-ghost text-textError", Aria.label_ $ "Remove " <> client <> ", connected by " <> owner] "Remove"
