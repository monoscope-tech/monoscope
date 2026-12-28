module Web.AuthSpec (spec) where

import BackgroundJobs qualified
import BackgroundJobs.Types (BgJobs (AdConversion), Conversion (..))
import Data.Aeson qualified as AE
import Data.Base64.Types qualified as B64T
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.Cache qualified as Cache
import Data.Effectful.Hasql qualified as Hasql
import Data.IP qualified as IP
import Data.List qualified as L
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, getCurrentTime, nominalDay)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUIDV4
import Effectful.Error.Static (catchError)
import Hasql.Interpolate qualified as HI
import Ki qualified
import Log qualified as LogBase
import Log.Backend.LogList qualified as LogList
import Log.Data (LogMessage (..))
import Lucid qualified
import Models.Apis.Issues qualified as Issues
import Models.Projects.ApiKeyScope (ApiKeyScope (..), KeyUse (..))
import Models.Projects.ProjectApiKeys qualified as ProjectApiKeys
import Models.Projects.ProjectMembers qualified as PM
import Models.Projects.Projects qualified as Projects
import Network.HTTP.Types (Method, Query, RequestHeaders, hAuthorization, hCacheControl, hContentType, hCookie, status200, statusCode)
import Network.HTTP.Types.Header (hVary)
import Network.Socket (SockAddr (..), tupleToHostAddress)
import Network.Wai qualified as Wai
import Network.Wai.Test qualified as WT
import Pages.AIThreads qualified as AIThreads
import Pages.BodyWrapper qualified as BodyWrapper
import Pages.CodeContext qualified as CodeContext
import Pages.GitSync qualified as GitSyncP
import Pages.Home qualified as Home
import Pages.LLM qualified as LLM
import Pages.Onboarding qualified as Onboarding
import Pages.Projects qualified as ProjectsP
import Pages.Settings qualified as Settings
import Pkg.AdConversions qualified as AdConversions
import Pkg.Decisions qualified as Decisions
import Pkg.DeriveUtils (mkHasqlPool)
import Pkg.TestUtils
import Servant.API (Header, Headers, ResponseHeader (..), getHeaders, getResponse, lookupResponseHeader)
import Servant.Server (ServerError (..))
import Servant.Server qualified as Servant
import Servant.Server.Experimental.Auth (unAuthHandler)
import System.Clock (Clock (Monotonic), TimeSpec (..), getTime)
import System.Config (AuthContext (hasqlPool))
import System.Config qualified as Config
import System.Server qualified as Server
import System.Types (ATBaseCtx, ApiPrincipal (..), Done (..))
import Web.ApiTypes (ApiProblem (..), ApiProblemBody (..), ProblemCode (..))
import Web.Auth qualified as Auth
import Web.Cookie (SetCookie, parseSetCookie, setCookieMaxAge, setCookieName, setCookieValue)
import Web.FormUrlEncoded (urlDecodeAsForm)
import Web.I18n qualified as I18n
import Web.OAuth qualified as OAuth


spec :: Spec
spec = around withTestResources do
  it "sign-in: unauthenticated challenges, one demo-guest session, basic-auth reuse and scope, Auth0 hints, device approval, API-key metadata" \tr -> do
    let sessionFor url challenge = runTestEffect tr.trPool tr.trATCtx.hasqlPool tr.trLogger tr.trTracerProvider $ Auth.sessionByID Nothing "requestID" False "light" I18n.En Nothing Nothing (Just url) challenge
        sessionRows email = dbOne @_ @Int tr [sql| SELECT count(*)::int FROM users.persistent_sessions ps JOIN users.users u ON u.id = ps.user_id WHERE u.email = ? |] (Only (email :: Text))
        base :: ATBaseCtx a -> IO (Either ServerError a)
        base = Servant.runHandler . effToServantHandlerTest tr.trTestClock tr.trUUIDRef tr.trATCtx tr.trLogger tr.trTracerProvider
    -- A fetch/XHR follows a 302 transparently, so redirecting it to the login page hands
    -- JavaScript a 200 HTML document and every `res.json()` throws: one alert an hour for 133 days.
    Left json <- sessionFor "/chart_data?pid=p&since=1H" Auth.ChallengeJson
    (errHTTPCode json, L.lookup "Content-Type" json.errHeaders) `shouldBe` (401, Just "application/json")
    -- htmx navigates on HX-Redirect; a 302 makes it swap the login page into the asking fragment.
    Left hx <- sessionFor "/chart_data?pid=p&since=1H" Auth.ChallengeHtmx
    (errHTTPCode hx, isJust $ L.lookup "HX-Redirect" hx.errHeaders, L.lookup "Location" hx.errHeaders) `shouldBe` (401, True, Nothing)
    -- The original URL is one query *value*: unescaped, everything after its first `&` was lost.
    Left nav <- sessionFor "/chart_data?pid=p&since=1H" Auth.ChallengeRedirect
    errHTTPCode nav `shouldBe` 302
    decodeUtf8 @Text (fromMaybe "" $ L.lookup "Location" nav.errHeaders) `shouldSatisfy` T.isInfixOf "redirect_to=%2Fchart_data%3Fpid%3Dp%26since%3D1H"

    -- Anonymous demo requests share one guest session; minting one per request reached
    -- 2,569,021 rows (91% of users.persistent_sessions) in prod.
    replicateM_ 3 $ isRight <$> sessionFor "/p/00000000-0000-0000-0000-000000000000/log_explorer" Auth.ChallengeRedirect >>= (`shouldBe` True)
    sessionRows "hello@monoscope.tech" `shouldReturn` 1

    -- Browsers resend `Authorization: Basic` every request; the session cookie must be reused, not re-minted.
    let basicCtx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.basicAuthEnabled = True, Config.basicAuthUsername = "tester", Config.basicAuthPassword = "s3cret"}}
        basic :: RequestHeaders -> Query -> IO (Either ServerError (Headers '[Header "Set-Cookie" SetCookie] Projects.Session))
        basic hdrs qs = Servant.runHandler $ unAuthHandler (Auth.authHandler tr.trLogger basicCtx) Wai.defaultRequest{Wai.requestHeaders = (hAuthorization, "Basic dGVzdGVyOnMzY3JldA==") : hdrs, Wai.queryString = qs}
    Right r1 <- basic [] []
    let cookie = [(hCookie, "monoscope_session=" <> UUID.toASCIIBytes (getResponse r1).sessionId.getPersistentSessionId)]
    replicateM_ 2 $ isRight <$> basic cookie [] >>= (`shouldBe` True)
    sessionRows "tester@basic-auth.local" `shouldReturn` 1
    -- Namespaced URL parameters are the global telemetry scope.
    Right scoped <- basic [] [("service", Just "checkout"), ("service", Just "catalog"), ("service_scope", Just "frontend-proxy"), ("environment", Just "production")]
    ((getResponse scoped).service, (getResponse scoped).environment) `shouldBe` (Just "frontend-proxy", Just "production")

    -- Invite emails link to /login?screen_hint=signup&login_hint=<email>: the page opens on sign-up
    -- with the email filled in, and its buttons carry the hints on to Auth0 through /login/start.
    page <- toBaseServantResponse tr (Auth.loginPageH (Just "/p/some-project") (Just "signup") (Just "invitee@example.com") False Nothing)
    (page.content.mode, page.content.email) `shouldBe` (Auth.SignUp, Just "invitee@example.com")
    toStrict (Lucid.renderText $ Lucid.toHtml page.content) `shouldContainAll` ["value=\"invitee@example.com\"", "/login/start?redirect_to=%2Fp%2Fsome-project&amp;connection=github&amp;screen_hint=signup"]
    -- Without hints neither parameter is sent; a connection skips Auth0's chooser for that provider.
    let authorizeUrl hint email conn =
          toBaseServantResponse tr (Auth.loginH (Just "/p/some-project") hint email conn Nothing) >>= \h -> case lookupResponseHeader @"Location" h of
            Header location -> pure location
            _ -> fail "loginH sent no Location"
    authorizeUrl (Just "signup") (Just "invitee@example.com") (Just "github") >>= (`shouldContainAll` ["/authorize?", "&screen_hint=signup", "&login_hint=invitee%40example.com", "&connection=github"])
    plain <- authorizeUrl Nothing Nothing Nothing
    (T.isInfixOf "/authorize?" plain, T.isInfixOf "screen_hint" plain, T.isInfixOf "login_hint" plain, T.isInfixOf "connection" plain) `shouldBe` (True, False, False, False)

    -- GET /device?action=approve approved, so any link could bind an attacker's CLI code to the clicker.
    code <- T.toUpper . T.take 8 . UUID.toText <$> UUIDV4.nextRandom
    let bound = dbOne @_ @Bool tr [sql| SELECT session_id IS NOT NULL FROM users.device_auth_codes WHERE user_code = ? |] (Only code)
    dbExec tr [sql| INSERT INTO users.device_auth_codes (id, device_code, user_code, expires_at) VALUES (gen_random_uuid(), gen_random_uuid()::text, ?, now() + interval '5 minutes') |] (Only code)
    prompt <- call tr $ Auth.deviceApproveH Nothing
    renderT prompt `shouldSatisfy` T.isInfixOf "method=\"POST\""
    bound `shouldReturn` False
    -- A code from before requester context was recorded still renders, then approves on confirm.
    legacy <- call tr $ Auth.deviceApproveH (Just $ Auth.DeviceCodeForm code Nothing)
    renderT legacy `shouldContainAll` ["Requested from", "unknown", "name=\"confirm\""]
    bound `shouldReturn` False
    _ <- testServant tr $ Auth.deviceApproveH (Just $ Auth.DeviceCodeForm code (Just True))
    bound `shouldReturn` True
    -- devicePrefilledCode_oneClickApproval: the CLI's link carried its code, so a phishing link
    -- approved in one click; the approver now types the code shown in their own terminal.
    -- deviceApproval_showsRequester: typing a phished code gave no hint the request was a stranger's,
    -- so the code records the requesting IP and agent, shown (escaped) before the approver confirms.
    issuedResp <- WT.runSession (WT.request (WT.setPath Wai.defaultRequest{Wai.requestMethod = "POST", Wai.remoteHost = SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)), Wai.requestHeaders = [("X-Real-IP", "203.0.113.9"), ("User-Agent", "monoscope-cli/<b>1</b>")]} "/api/device/code")) (Server.mkServer tr.trLogger tr.trATCtx tr.trTracerProvider)
    issued <- either fail pure $ AE.eitherDecode @Auth.DeviceCodeResponse issuedResp.simpleBody
    issued.userCode `shouldNotSatisfy` (`T.isInfixOf` issued.verificationUri)
    shown <- renderT <$> call tr (Auth.deviceApproveH (Just $ Auth.DeviceCodeForm (T.toLower issued.userCode) Nothing))
    shown `shouldContainAll` ["203.0.113.9", "monoscope-cli/&lt;b&gt;1&lt;/b&gt;", "monoscope auth login", "value=\"" <> issued.userCode <> "\""]
    shown `shouldNotSatisfy` T.isInfixOf "<b>1</b>"
    dbOne @_ @Bool tr [sql| SELECT session_id IS NULL FROM users.device_auth_codes WHERE user_code = ? |] (Only issued.userCode) `shouldReturn` True
    -- deviceRequester_spoofedRealIp_showsPeer: a client-sent X-Real-IP was shown as the requester, so a
    -- phisher could display the victim's own IP. Only a configured proxy (TRUSTED_PROXY_CIDRS) is believed:
    -- device/requester-ip-from-client-x-real-ip, any internal peer (a Docker bridge, a VPN) used to be.
    for_ @[] [((198, 51, 100, 1), "198.51.100.1" :: Text), ((172, 17, 0, 1), "172.17.0.1")] \(peer, peerText) -> do
      spoofResp <- WT.runSession (WT.request (WT.setPath Wai.defaultRequest{Wai.requestMethod = "POST", Wai.remoteHost = SockAddrInet 0 (tupleToHostAddress peer), Wai.requestHeaders = [("X-Real-IP", "203.0.113.77")]} "/api/device/code")) (Server.mkServer tr.trLogger tr.trATCtx tr.trTracerProvider)
      spoofed <- either fail pure $ AE.eitherDecode @Auth.DeviceCodeResponse spoofResp.simpleBody
      spoofShown <- renderT <$> call tr (Auth.deviceApproveH (Just $ Auth.DeviceCodeForm spoofed.userCode Nothing))
      (T.isInfixOf peerText spoofShown, T.isInfixOf "203.0.113.77" spoofShown) `shouldBe` (True, False)

    -- Device token is single-use: an approved code redeems once, a replay is refused, and a
    -- pending (unapproved) poll must not consume the row.
    dcode <- UUID.toText <$> UUIDV4.nextRandom
    ucode <- T.toUpper . T.take 8 . UUID.toText <$> UUIDV4.nextRandom
    dbExec tr [sql| INSERT INTO users.device_auth_codes (id, device_code, user_code, expires_at) VALUES (gen_random_uuid(), ?, ?, now() + interval '5 minutes') |] (dcode, ucode)
    _ <- testServant tr $ Auth.deviceApproveH (Just $ Auth.DeviceCodeForm ucode (Just True))
    Right firstExchange <- base $ Auth.deviceTokenH (Just dcode)
    firstExchange.sessionId `shouldSatisfy` isJust
    Right replay <- base $ Auth.deviceTokenH (Just dcode)
    replay.err `shouldBe` Just "invalid_device_code"
    pcode <- UUID.toText <$> UUIDV4.nextRandom
    dbExec tr [sql| INSERT INTO users.device_auth_codes (id, device_code, user_code, expires_at) VALUES (gen_random_uuid(), ?, gen_random_uuid()::text, now() + interval '5 minutes') |] (Only pcode)
    Right pending <- base $ Auth.deviceTokenH (Just pcode)
    pending.err `shouldBe` Just "authorization_pending"
    dbOne @_ @Bool tr [sql| SELECT EXISTS(SELECT 1 FROM users.device_auth_codes WHERE device_code = ?) |] (Only pcode) `shouldReturn` True

    -- SDK client metadata: a live project's key gets its pubsub config; a bad or wrong-length
    -- (unpadded base64) key, or a key whose project was deleted, is a 401.
    key <- createTestAPIKey tr testPid "metadata"
    Right meta <- base $ Auth.clientMetadataH (Just key)
    (meta.projectId, meta.topicId, meta.pubsubProjectId) `shouldBe` (testPid, "monoscope-prod-default", "past-3")
    -- backward compatibility: a stored token minted in the former AES-CTR format still authenticates by key_prefix.
    legacyUuid <- UUIDV4.nextRandom
    let legacyFormat u = B64T.extractBase64 $ B64.encodeBase64 $ ProjectApiKeys.encryptAPIKey (encodeUtf8 tr.trATCtx.config.apiKeyEncryptionSecretKey) (encodeUtf8 $ UUID.toText u)
        legacyTok = legacyFormat legacyUuid
    dbExec tr [sql| INSERT INTO projects.project_api_keys (id, project_id, title, key_prefix) VALUES (?, ?, 'legacy-ctr', ?) |] (legacyUuid, testPid, legacyTok)
    Right legacyMeta <- base $ Auth.clientMetadataH (Just legacyTok)
    legacyMeta.projectId `shouldBe` testPid
    victim <- createTestProject tr "deleted"
    deletedKey <- createTestAPIKey tr victim "metadata"
    dbExec tr [sql| UPDATE projects.projects SET deleted_at = now(), active = false WHERE id = ? |] (Only victim)
    for_ [Just "invalid-api-key", Just (T.drop 1 key), Just deletedKey, Nothing] \k -> base (Auth.clientMetadataH k) >>= (`shouldBe` Just 401) . leftToMaybe . first errHTTPCode
    -- clientMetadata_readKeyOrForgedToken_isRefused: a read-only key collected the publisher credential, and
    -- the old fixed-IV encryption of any key's id was accepted as that key without matching key_prefix.
    keyId <- dbOne @_ @UUID.UUID tr [sql| SELECT id FROM projects.project_api_keys WHERE key_prefix = ? |] (Only key)
    readKey <-
      toServantResponse tr (Settings.apiPostH testPid (Settings.GenerateAPIKeyForm "metadata-read" Nothing (Just ScopeRead))) <&> snd >>= \case
        Done (Settings.ApiPost _ _ (Just (_, k))) -> pure k
        _ -> fail "read key not created"
    for_ [Just readKey, Just (legacyFormat keyId)] \k -> base (Auth.clientMetadataH k) >>= (`shouldBe` Just 401) . leftToMaybe . first errHTTPCode

  it "roles: demo and viewer bearers only read, editors cannot administer, cross-site basic-auth writes and logged-out sessions are refused" \tr -> do
    let sid = UUID.toASCIIBytes (getResponse tr.trSessAndHeader).sessionId.getPersistentSessionId
        -- Servant runs the auth check at the routed leaf, where pathInfo is already consumed.
        api hs m p = Servant.runHandler $ unAuthHandler (Auth.apiKeyAuthHandler tr.trLogger tr.trATCtx) (WT.setPath Wai.defaultRequest p){Wai.requestMethod = m, Wai.requestHeaders = hs, Wai.pathInfo = []}
        outcome = fmap (bimap errHTTPCode \case Authenticated _ -> rw; APIKey{} -> rw; Editor _ -> ed; Viewer _ -> vw; DemoReader _ -> ro)
        rw, ed, vw, ro :: Text
        (rw, ed, vw, ro) = ("rw", "ed", "vw", "ro")
        asMember = api [(hAuthorization, "Bearer " <> sid), ("X-Project-Id", encodeUtf8 testPid.toText)]
        demo = api [("X-Project-Id", encodeUtf8 Projects.demoProjectId.toText)]
    -- The demo project's world-readable bypass also took writes, e.g. minting its API keys.
    -- Key ids are listed too: a token is a fixed-IV encryption of its id, so an id is the key.
    traverse outcome [demo "GET" "/api/v1/events", demo "POST" "/api/v1/events/query", demo "POST" "/api/v1/api_keys", demo "GET" "/api/v1/api_keys"] `shouldReturn` ([Right ro, Right ro, Left 401, Left 401] :: [Either Int Text])
    -- A session token ignored the member's role: a viewer could PATCH themselves to admin.
    let probes = [asMember "GET" "/api/v1/members", asMember "PATCH" "/api/v1/members/self", asMember "POST" "/api/v1/api_keys", asMember "POST" "/api/v1/monitors", asMember "GET" "/api/v1/api_keys"]
    for_ [(PM.PView, [Right vw, Left 403, Left 403, Left 403, Left 403] :: [Either Int Text]), (PM.PEdit, [Right ed, Left 403, Left 403, Right ed, Right ed]), (PM.PAdmin, replicate 5 (Right rw))] \(role, want) ->
      setRole tr testPid role >> (traverse outcome probes `shouldReturn` want)

    -- Basic auth rides every request, so a cross-site form could write as the operator.
    let basicCtx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.basicAuthEnabled = True, Config.basicAuthUsername = "tester", Config.basicAuthPassword = "s3cret"}}
        basic m site = fmap (leftToMaybe . first errHTTPCode) . Servant.runHandler $ unAuthHandler (Auth.authHandler tr.trLogger basicCtx) Wai.defaultRequest{Wai.requestMethod = m, Wai.requestHeaders = [(hAuthorization, "Basic dGVzdGVyOnMzY3JldA=="), ("Sec-Fetch-Site", site)]}
    traverse (uncurry basic) ([("POST", "cross-site"), ("GET", "cross-site"), ("POST", "same-origin")] :: [(ByteString, ByteString)]) `shouldReturn` [Just 403, Nothing, Nothing]

    -- cliLogout_bearerSession_isRevoked: the CLI holds no cookie, so its logout deleted only a local file.
    cliSid <- UUIDV4.nextRandom
    runQueryEffect tr $ Projects.insertSession (Projects.PersistentSessionId cliSid) (getResponse tr.trSessAndHeader).user.id (Projects.SessionData mempty)
    let cliAlive = dbOne @_ @Bool tr [sql| SELECT EXISTS (SELECT 1 FROM users.persistent_sessions WHERE id = ?) |] (Only cliSid)
    cliAlive `shouldReturn` True
    void $ toBaseServantResponse tr $ Auth.deviceLogoutH (Just $ "Bearer " <> UUID.toText cliSid)
    cliAlive `shouldReturn` False

  -- apiKeyCache_liveEntry_expiresWithin30s: a revocation clears only the revoking process's cache, so every
  -- other process kept accepting the key for the full five-minute TTL.
  it "apiKeyResolution_deactivatedProjectIsWarning" \tr -> do
    pid <- createTestProject tr "inactive-api-key-log"
    key <- createTestAPIKey tr pid "inactive"
    dbExec tr [sql| UPDATE projects.projects SET deleted_at = now(), active = false WHERE id = ? |] (Only pid)
    messages <- LogList.newLogList
    let logged = tr{trATCtx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.logLevel = LogBase.LogTrace}}}
    (_, resolved) <- LogList.withLogListLogger messages \logger ->
      runTestBackgroundWithNotifications frozenTime logger logged.trATCtx (ProjectApiKeys.resolveApiKey UsedForApi key)
    resolved `shouldBe` Nothing
    entries <- LogList.getLogList messages
    let domains = [m.lmDomain | m <- entries, m.lmMessage == "api key rejected: project is deactivated or deleted"]
    unless (domains == [["warn"]]) $ expectationFailure "apiKeyResolution_deactivatedProjectIsWarning: expected warn domain"

  it "apiKeyCache_liveEntry_expiresWithin30s" \tr -> do
    key <- createTestAPIKey tr testPid "cache-ttl"
    Cache.delete tr.trATCtx.projectKeyCache key
    void $ runQueryEffect tr $ ProjectApiKeys.resolveApiKey UsedForApi key
    now <- getTime Monotonic
    entries <- Cache.toList tr.trATCtx.projectKeyCache
    [subtract now <$> expiry | (k, Just _, expiry) <- entries, k == key] `shouldSatisfy` \ttls -> not (null ttls) && all (maybe False (<= TimeSpec 30 0)) ttls

  -- apiKey_malformed_isRefusedBeforeLookup: every presented string, garbage included, cost a key
  -- lookup and a cache entry that was never purged, so distinct junk keys grew the cache without bound.
  it "apiKey_malformed_isRefusedBeforeLookup_andMissesStayBounded" \tr -> do
    deadPool <- mkHasqlPool 1 "host=127.0.0.1 port=1 connect_timeout=1"
    cache <- Cache.newCache Nothing
    let resolve pool ks = runQueryEffect tr{trATCtx = tr.trATCtx{Config.projectKeyCache = cache, hasqlPool = pool}} $ traverse (ProjectApiKeys.resolveApiKey UsedForApi) ks
        wellFormed = T.take 48 . (<> T.replicate 48 "k") . T.filter (/= '-') . UUID.toText <$> UUIDV4.nextRandom
    resolve deadPool ["", "invalid-key", T.replicate 4096 "k", UUID.toText UUID.nil, "v1:" <> T.replicate 48 "k"] `shouldReturn` replicate 5 Nothing
    Cache.size cache `shouldReturn` 0
    -- The dead pool is reached only by a key that could exist.
    (resolve deadPool . pure =<< wellFormed) `shouldThrow` anyException
    for_ [1 .. ProjectApiKeys.maxCachedKeys] \(i :: Int) -> Cache.insert cache (show i) Nothing
    unknown <- replicateM 50 wellFormed
    resolve tr.trATCtx.hasqlPool unknown `shouldReturn` (Nothing <$ unknown)
    Cache.size cache `shouldReturn` ProjectApiKeys.maxCachedKeys
    -- Expired entries make room again.
    Cache.purge cache
    for_ [1 .. ProjectApiKeys.maxCachedKeys] \(i :: Int) -> Cache.insert' cache (Just 0) (show i) Nothing
    resolve tr.trATCtx.hasqlPool (take 1 unknown) `shouldReturn` [Nothing]
    Cache.size cache `shouldReturn` 1

  -- apiKeyRevocation_reachesOtherProcesses: a revocation cleared only the revoking process's cache,
  -- so every other process kept accepting the key until its entry expired.
  it "apiKeyRevocation_reachesOtherProcesses" \tr -> do
    pid <- createTestProject tr "key-revocation"
    key <- createTestAPIKey tr pid "revoke-me"
    other <- Cache.newCache Nothing
    let resolveInOther = fmap fst <$> runQueryEffect tr{trATCtx = tr.trATCtx{Config.projectKeyCache = other}} (ProjectApiKeys.resolveApiKey UsedForApi key)
    Cache.insert other "before-listening" Nothing
    Ki.scoped \scope -> do
      void $ Ki.fork scope $ ProjectApiKeys.listenKeyInvalidations tr.trConnStr other
      -- It empties the cache once listening, since announcements made before then are lost.
      eventually (Cache.size other) (== 0) `shouldReturn` 0
      resolveInOther `shouldReturn` Just pid
      Just k <- find ((== key) . (.keyPrefix)) <$> runQueryEffect tr (ProjectApiKeys.projectApiKeysByProjectId pid)
      runQueryEffect tr (ProjectApiKeys.revokeApiKey k.id) `shouldReturn` 1
      eventually (Cache.lookup other key) isNothing `shouldReturn` Nothing
      resolveInOther `shouldReturn` Nothing

  -- 2026-11 audit: a key bearer authenticated as the unrestricted `Authenticated` principal, so an
  -- editor who read the ingestion key could add members, mint keys and patch the project.
  it "apiKey_principalIsNotAnAdminSession" \tr -> do
    key <- createTestAPIKey tr testPid "ingest"
    let apiKey m p =
          Servant.runHandler
            $ unAuthHandler (Auth.apiKeyAuthHandler tr.trLogger tr.trATCtx) (WT.setPath Wai.defaultRequest p){Wai.requestMethod = m, Wai.requestHeaders = [(hAuthorization, "Bearer " <> encodeUtf8 key)], Wai.pathInfo = []}
        refused = leftToMaybe . first errHTTPCode
    traverse
      (\x -> uncurry apiKey x <&> refused)
      ( [ ("GET", "/api/v1/events")
        , ("POST", "/api/v1/events/query")
        , ("GET", "/api/v1/monitors")
        , ("POST", "/api/v1/monitors")
        , ("GET", "/api/v1/api_keys")
        , ("POST", "/api/v1/api_keys")
        , ("PATCH", "/api/v1/members/self")
        , ("PATCH", "/api/v1/project")
        ]
          :: [(Method, BS.ByteString)]
      )
      `shouldReturn` [Nothing, Nothing, Nothing, Nothing, Just 403, Just 403, Just 403, Just 403]
    -- legacyCtrKey_cannotDeriveSiblingBearer: a legacy token is one deployment-wide keystream XOR its
    -- key's id, so a legacy full key that could list key ids could compute every sibling's token.
    legacyId <- UUIDV4.nextRandom
    let legacyTok = B64T.extractBase64 $ B64.encodeBase64 $ ProjectApiKeys.encryptAPIKey (encodeUtf8 tr.trATCtx.config.apiKeyEncryptionSecretKey) (encodeUtf8 $ UUID.toText legacyId)
    dbExec tr [sql| INSERT INTO projects.project_api_keys (id, project_id, title, key_prefix) VALUES (?, ?, 'legacy-ctr', ?) |] (legacyId, testPid, legacyTok)
    traverse (fmap refused . Servant.runHandler . unAuthHandler (Auth.apiKeyAuthHandler tr.trLogger tr.trATCtx)) [(WT.setPath Wai.defaultRequest p){Wai.requestHeaders = [(hAuthorization, "Bearer " <> encodeUtf8 legacyTok)], Wai.pathInfo = []} | p <- ["/api/v1/events", "/api/v1/api_keys"]]
      `shouldReturn` [Nothing, Just 403]

  -- 2026-12 audit: a browser-published SDK key was full-access, so a leaked key could read all
  -- telemetry and mint more keys. A ScopeIngest key may only POST session-replay (rrweb); a
  -- ScopeRead key may only read (and still never enumerate keys).
  it "apiKey_scopeIsEnforced" \tr -> do
    let mint scope name = runQueryEffect tr do
          u <- liftIO UUIDV4.nextRandom
          token <- ProjectApiKeys.encodeApiKeyB64 tr.trATCtx.config.apiKeyEncryptionSecretKey u
          ProjectApiKeys.insertProjectApiKey =<< ProjectApiKeys.newProjectApiKeys testPid u name scope token
          pure token
        probe key m p =
          Servant.runHandler
            $ unAuthHandler (Auth.apiKeyAuthHandler tr.trLogger tr.trATCtx) (WT.setPath Wai.defaultRequest p){Wai.requestMethod = m, Wai.requestHeaders = [(hAuthorization, "Bearer " <> encodeUtf8 key)], Wai.pathInfo = []}
        refused k xs = traverse (\(m, p) -> probe k m p <&> (leftToMaybe . first errHTTPCode)) (xs :: [(Method, BS.ByteString)])
    ingestK <- mint ProjectApiKeys.ScopeIngest "ingest-only"
    readK <- mint ProjectApiKeys.ScopeRead "read-only"
    refused ingestK [("POST", "/api/v1/rrweb"), ("GET", "/api/v1/events"), ("POST", "/api/v1/events/query"), ("POST", "/api/v1/monitors")]
      `shouldReturn` [Nothing, Just 403, Just 403, Just 403]
    refused readK [("GET", "/api/v1/events"), ("POST", "/api/v1/events/query"), ("POST", "/api/v1/monitors"), ("GET", "/api/v1/api_keys")]
      `shouldReturn` [Nothing, Nothing, Just 403, Just 403]
    -- The browser SDK key is on every page, /login included: only the ingest key may reach it.
    fullK <- mint ProjectApiKeys.ScopeFull "full"
    for_ [(ingestK, True), (readK, False), (fullK, False), ("not-a-key", False)] \(k, served) -> do
      key <- runQueryEffect tr $ ProjectApiKeys.browserTelemetryKey k
      let html = toStrict $ Lucid.renderText $ BodyWrapper.bodyWrapper (def :: BodyWrapper.BWConfig){BodyWrapper.config = (def :: Config.EnvConfig){Config.environment = Config.Prod, Config.enableBrowserMonitoring = True, Config.telemetryApiKey = key}} mempty
      (T.isInfixOf k html, T.isInfixOf "new Monoscope(" html) `shouldBe` (served, served)

  -- apiKeyAuth_sessionDeletedMidRequest_isNotFullKey: a session bearer resolved as a full-key placeholder,
  -- and the role was read again; a session deleted between the reads made a viewer a full API key.
  it "apiKeyAuth_sessionDeletedMidRequest_isNotFullKey" \tr -> do
    setRole tr testPid PM.PView
    let bearer = "Bearer " <> UUID.toText (getResponse tr.trSessAndHeader).sessionId.getPersistentSessionId
        resolve = runQueryEffect tr $ Auth.resolveApiPrincipal bearer (Just testPid)
    resolve `shouldReturn` Just (Viewer testPid)
    void $ toBaseServantResponse tr $ Auth.deviceLogoutH (Just bearer)
    resolve `shouldReturn` Nothing

  -- demoGuestSeededAdmin: migration 0001 seeds the guest identity as the demo project's admin, so
  -- every anonymous visitor (and its public session id as a bearer) passed PEdit/PAdmin gates.
  it "demoGuestSeededAdmin_cappedAtEdit: the anonymous demo guest edits the demo sandbox but cannot mint keys, invite, change plan or set notification targets" \tr -> do
    Right guest <- runTestEffect tr.trPool tr.trATCtx.hasqlPool tr.trLogger tr.trTracerProvider $ Auth.sessionByID Nothing "requestID" False "light" I18n.En Nothing Nothing (Just "/p/00000000-0000-0000-0000-000000000000/") Auth.ChallengeRedirect
    let demoPid = Projects.demoProjectId
        asGuest = tr{trSessAndHeader = guest}
    runQueryEffect tr (PM.getSessionPermission demoPid (getResponse guest).user.id) `shouldReturn` Just PM.PEdit
    traverse (httpStatus asGuest) [void $ Settings.apiPostH demoPid (Settings.GenerateAPIKeyForm "guest" Nothing Nothing), void $ ProjectsP.manageMembersPostH demoPid Nothing (ProjectsP.ManageMembersForm ["x@example.test"] [PM.PAdmin]), void $ ProjectsP.pricingUpdateH demoPid (ProjectsP.PricingUpdateForm Nothing Nothing Nothing), void $ Onboarding.phoneEmailPostH demoPid (Onboarding.NotifChannelForm "+15550100" ["x@example.test"])] `shouldReturn` [403, 403, 403, 403]
    httpStatus asGuest (void $ Home.homeGetH demoPid) `shouldReturn` 200
    -- The demo's GitHub credential is the operator's installation: the guest neither lists, connects nor unlinks through it.
    traverse (httpStatus asGuest) [void $ CodeContext.repositoryConnectGetH demoPid Nothing, void $ GitSyncP.gitSyncSettingsDeleteH demoPid] `shouldReturn` [403, 403]
    -- demoGuest_cannotSpendOperatorLLMOrGitCredential: auto-instrument acts through that credential; signals judge on the operator's LLM key.
    traverse (httpStatus asGuest) [void $ Onboarding.onboardingStartInstrumentPostH demoPid (Onboarding.StartInstrumentForm "acme/api" Nothing Nothing Nothing), void $ Onboarding.onboardingServiceRootsGetH demoPid (Just "acme/api"), void $ LLM.llmSignalPostH demoPid (LLM.SignalForm Decisions.KindJudge "Guest signal" "Anything"), void $ LLM.llmSignalRunPostH demoPid, void $ LLM.llmSignalDeleteH demoPid (UUIDId UUID.nil)] `shouldReturn` [403, 403, 403, 403, 403]
    -- demoGuest_refusal_offersSignUp: a bare 403 left the button the guest pressed doing nothing at all.
    refused <- runAuthHandler asGuest $ catchError @Servant.ServerError ([] <$ LLM.llmSignalRunPostH demoPid) (\_ err -> pure err.errHeaders)
    L.lookup "HX-Reswap" refused `shouldBe` Just "none"
    foldMap decodeUtf8 (L.lookup "HX-Trigger" refused) `shouldSatisfy` (\h -> all (`T.isInfixOf` h) ["triggerToast", "Sign up", "/login?screen_hint=signup"])
    -- Chat stays open to the guest: its turn is admitted and runs, read-only.
    call asGuest (AIThreads.startThreadPostHWithTools Nothing demoPid $ fromRightShow $ urlDecodeAsForm "query=What+failed%3F&mode=chat") >>= (`shouldSatisfy` isRight)
    runId <- dbOne tr [sql| SELECT id FROM apis.ai_routine_runs WHERE project_id = ? AND requested_by = ? |] (demoPid, (getResponse guest).user.id)
    run <- runQueryEffect tr (Issues.runContextFor demoPid (Issues.ConversationClaim runId)) >>= maybe (fail "guest run missing") pure
    fmap (.policy) <$> runQueryEffect tr (Issues.runContextAuthority run) `shouldReturn` Just Issues.Observe
    let guestBearer (m, p) = Servant.runHandler $ unAuthHandler (Auth.apiKeyAuthHandler tr.trLogger tr.trATCtx) (WT.setPath Wai.defaultRequest p){Wai.requestMethod = m, Wai.requestHeaders = [(hAuthorization, "Bearer " <> UUID.toASCIIBytes Auth.demoGuestSessionId.getPersistentSessionId), ("X-Project-Id", encodeUtf8 demoPid.toText)]}
    -- demoGuest_publicSessionIdBearer_isDemoReader: the guest's published session id as a bearer was an
    -- Editor, which fetched the demo's ingestion key and saved widget SQL; it now reads like any anonymous demo caller.
    traverse (fmap (bimap errHTTPCode \case DemoReader _ -> True; _ -> False) . guestBearer) [("GET", "/api/v1/events"), ("GET", "/api/v1/ingestion-key"), ("POST", "/api/v1/api_keys"), ("PUT", "/api/v1/dashboards/" <> UUID.toASCIIBytes UUID.nil <> "/widgets"), ("POST", "/api/v1/dashboards")] `shouldReturn` ([Right True, Right True, Left 401, Left 401, Left 401] :: [Either Int Bool])
    -- demoGuest_apiKeysPage_hidesKeyValues: the guest's edit role revealed the demo's full keys.
    demoKey <- createTestAPIKey tr demoPid "demo-full"
    keysPage <- call asGuest (Settings.apiGetH demoPid)
    (renderT keysPage `shouldNotSatisfy` T.isInfixOf demoKey) >> (renderT keysPage `shouldSatisfy` T.isInfixOf (T.take 8 demoKey))
    -- demoGuest_deviceApproval_mintsNoSession: approving a CLI code gave the guest a private session
    -- that the demo checks keyed on the shared session id never recognised.
    gcode <- T.toUpper . T.take 8 . UUID.toText <$> UUIDV4.nextRandom
    dbExec tr [sql| INSERT INTO users.device_auth_codes (id, device_code, user_code, expires_at) VALUES (gen_random_uuid(), gen_random_uuid()::text, ?, now() + interval '5 minutes') |] (Only gcode)
    _ <- testServant asGuest $ Auth.deviceApproveH (Just $ Auth.DeviceCodeForm gcode (Just True))
    dbOne @_ @Bool tr [sql| SELECT session_id IS NULL FROM users.device_auth_codes WHERE user_code = ? |] (Only gcode) `shouldReturn` True
    otherSid <- Projects.PersistentSessionId <$> UUIDV4.nextRandom
    runQueryEffect tr $ Projects.insertSession otherSid (getResponse guest).user.id (Projects.SessionData mempty)
    Right otherGuest <- runTestEffect tr.trPool tr.trATCtx.hasqlPool tr.trLogger tr.trTracerProvider $ Auth.sessionByID (Just otherSid) "requestID" False "light" I18n.En Nothing Nothing Nothing Auth.ChallengeRedirect
    httpStatus tr{trSessAndHeader = otherGuest} (void $ CodeContext.memoryGetH demoPid Nothing) `shouldReturn` 404

  -- demoGuestSession_outlivesSessionTtl: the fixed guest row aged out under the 30-day session TTL, and
  -- its re-insert was a no-op on the same id, so every anonymous demo request went to login.
  it "demoGuestSession_outlivesSessionTtl: an aged-out demo guest session is renewed, not refused" \tr -> do
    let guest = runTestEffect tr.trPool tr.trATCtx.hasqlPool tr.trLogger tr.trTracerProvider $ Auth.sessionByID Nothing "requestID" False "light" I18n.En Nothing Nothing (Just "/p/00000000-0000-0000-0000-000000000000/") Auth.ChallengeRedirect
    Right _ <- guest
    dbExec tr "UPDATE users.persistent_sessions SET created_at = created_at - interval '31 days', updated_at = updated_at - interval '31 days' WHERE id = ?" (Only Auth.demoGuestSessionId.getPersistentSessionId)
    isRight <$> guest `shouldReturn` True

  -- 2026-11 audit: session pages carried no cache policy, so an edge caching by extension could
  -- store a member's page fetched as /p/<pid>/repositories/services/x.css and serve it to anyone.
  it "privatePages_assetLikePath_carryNoStore: pages default to private, no-store; static assets keep their own policy" \tr -> do
    let cookie = (hCookie, "monoscope_session=" <> UUID.toASCIIBytes (getResponse tr.trSessAndHeader).sessionId.getPersistentSessionId)
        fetch path = WT.runSession (WT.request (WT.setPath Wai.defaultRequest path){Wai.requestHeaders = [cookie]}) (Server.mkServer tr.trLogger tr.trATCtx tr.trTracerProvider)
        policy r = (statusCode r.simpleStatus, L.lookup hCacheControl r.simpleHeaders, L.lookup hVary r.simpleHeaders)
    policy <$> fetch ("/p/" <> encodeUtf8 testPid.toText <> "/repositories/services/x.css") `shouldReturn` (200, Just "private, no-store", Just "Cookie, Authorization")
    (\(_, cache, _) -> cache /= Just "private, no-store") . policy <$> fetch "/public/favicon.ico" `shouldReturn` True
    -- rootFavicon_served: Claude's connector UI and directories read the MCP host's /favicon.ico, which 404'd.
    (\r -> (statusCode r.simpleStatus, L.lookup hContentType r.simpleHeaders)) <$> fetch "/favicon.ico" `shouldReturn` (200, Just "image/x-icon")
    -- OpenAI's domain check wants the bare token, not JSON.
    (.simpleBody) <$> fetch "/.well-known/openai-apps-challenge" `shouldReturn` "49mlVnPMYwKsEcxuOwtzl45y8PmjecCPXADugpJsgE0"
    -- pages_refuseCrossSiteFraming: no page set a framing policy, so another site could overlay a
    -- signed-in (or basic-auth) page and steer clicks. Public share and status pages stay embeddable.
    let framing r = (L.lookup "Content-Security-Policy" r.simpleHeaders, L.lookup "X-Frame-Options" r.simpleHeaders)
    framing <$> fetch ("/p/" <> encodeUtf8 testPid.toText <> "/settings") `shouldReturn` (Just "frame-ancestors 'self'", Just "SAMEORIGIN")
    framing <$> fetch "/status/no-such-page" `shouldReturn` (Nothing, Nothing)

  -- 2026-12-09 pentest finding 5: the log explorer's rows GET wrote query history and the onboarding
  -- step, and GET /logout signed out, so a link on any site could do both through the Lax cookie.
  -- Writes from another site passed too unless Basic auth was on.
  it "crossSiteRequests_cannotChangeState_getWritesNothing_logoutNeedsSameOriginPost" \tr -> do
    let sid = UUID.toASCIIBytes (getResponse tr.trSessAndHeader).sessionId.getPersistentSessionId
        send method path hs = statusCode . (.simpleStatus) <$> WT.runSession (WT.srequest (WT.SRequest (WT.setPath Wai.defaultRequest{Wai.requestMethod = method, Wai.requestHeaders = (hCookie, "monoscope_session=" <> sid) : ("Host", "app.test") : hs} path) "query=method%3D%3D%22csrf-probe%22")) (Server.mkServer tr.trLogger tr.trATCtx tr.trTracerProvider)
        explorer = "/p/" <> encodeUtf8 testPid.toText <> "/log_explorer/"
        recorded = dbQuery @_ @(Int, Bool) tr [sql| SELECT (SELECT count(*)::int FROM projects.query_library WHERE project_id = p.id AND query_type = 'history' AND query_text LIKE '%csrf-probe%'), 'explored_logs' = ANY(p.onboarding_steps_completed) FROM projects.projects p WHERE p.id = ? |] (Only testPid)
        record hs = send "POST" (explorer <> "history") ((hContentType, "application/x-www-form-urlencoded") : hs)
        alive = dbOne @_ @Bool tr [sql| SELECT EXISTS (SELECT 1 FROM users.persistent_sessions WHERE id = ?::uuid) |] (Only $ decodeUtf8 @Text sid)
    dbExec tr [sql| UPDATE projects.projects SET onboarding_steps_completed = array_remove(onboarding_steps_completed, 'explored_logs') WHERE id = ? |] (Only testPid)
    void $ send "GET" (explorer <> "data?query=method%3D%3D%22csrf-probe%22&since=1H") [("Sec-Fetch-Site", "cross-site")]
    recorded `shouldReturn` [(0, False)]
    -- Refused by Sec-Fetch-Site, or by Origin from a browser too old to send it.
    traverse @[] record [[("Sec-Fetch-Site", "cross-site")], [("Origin", "https://evil.test")], [("Origin", "null")]] `shouldReturn` [403, 403, 403]
    recorded `shouldReturn` [(0, False)]
    -- What the log list posts once its rows arrive; a bearer is never attached ambiently.
    traverse @[] record [[("Sec-Fetch-Site", "same-origin")], [("Origin", "https://app.test")], [("Sec-Fetch-Site", "cross-site"), (hAuthorization, "Bearer " <> sid)]] `shouldReturn` [204, 204, 204]
    recorded `shouldReturn` [(1, True)]
    -- Logout only cleared the cookie: the session row, and so a copied cookie or CLI token, lived on.
    sequence [send "GET" "/logout" [], send "POST" "/logout" [("Sec-Fetch-Site", "cross-site")]] `shouldReturn` [200, 403]
    alive `shouldReturn` True
    send "POST" "/logout" [("Sec-Fetch-Site", "same-origin")] `shouldReturn` 303
    alive `shouldReturn` False

  -- clickFillReadonlyPolicy_reachesUncataloguedUiMutations / humanReviewGateControls_lackHumanOnlyMarker:
  -- the dock's click and fill reached unconfirmed hx-post changes (monitor bulk delete, PagerDuty, the
  -- review Approve button, the routine policy) through the member's session. Requests the tab marks as
  -- the assistant's may only read.
  it "agentDrivenRequest_mutatingRoute_isRefused" \tr -> do
    let cookie = (hCookie, "monoscope_session=" <> UUID.toASCIIBytes (getResponse tr.trSessAndHeader).sessionId.getPersistentSessionId)
        send method agent path = statusCode . (.simpleStatus) <$> WT.runSession (WT.request (WT.setPath Wai.defaultRequest $ "/p/" <> encodeUtf8 testPid.toText <> path){Wai.requestMethod = method, Wai.requestHeaders = cookie : [("X-Monoscope-Agent", "1") | agent]}) (Server.mkServer tr.trLogger tr.trATCtx tr.trTracerProvider)
        anyId = UUID.toASCIIBytes UUID.nil
    traverse (send "POST" True) ["/monitors/alerts/bulk_action/delete", "/settings/integrations/pagerduty", "/settings/integrations/pagerduty/disconnect", "/ai/operations/" <> anyId <> "/review", "/ai/" <> anyId <> "/routine/policy"]
      `shouldReturn` [403, 403, 403, 403, 403]
    sequence [send "GET" True "/settings", send "POST" False "/settings/integrations/pagerduty/disconnect"] `shouldReturn` [200, 200]

  -- GHSA-hh3g-7gg6-hpc4: with ENVIRONMENT=DEV (the compose default) anyone could run the report agent on
  -- the operator's LLM key; the fence trusted HOST_URL and waved the demo project through. Only the TCP peer counts.
  it "devRoutes_nonLoopbackPeer_isRefused" \tr -> do
    let fetch ctx peer path = statusCode . (.simpleStatus) <$> WT.runSession (WT.request (WT.setPath Wai.defaultRequest{Wai.remoteHost = IP.toSockAddr (peer, 0), Wai.requestHeaders = [("X-Real-IP", "127.0.0.1")]} path)) (Server.mkServer tr.trLogger ctx tr.trTracerProvider)
        paths = ["/dev/emails", "/dev/emails/project-invite", "/dev/reports/" <> encodeUtf8 Projects.demoProjectId.toText, "/dev/reports/" <> encodeUtf8 testPid.toText]
        prod = tr.trATCtx{Config.config = tr.trATCtx.config{Config.environment = Config.Prod}}
    for_ ((prod, "127.0.0.1") : map (tr.trATCtx,) ["172.18.0.1", "203.0.113.9", "::ffff:203.0.113.9"]) \(ctx, peer) ->
      traverse (fetch ctx peer) paths `shouldReturn` (404 <$ paths)
    traverse (\peer -> fetch tr.trATCtx peer "/dev/emails/project-invite") ["127.0.0.1", "::1", "::ffff:127.0.0.1"] `shouldReturn` [200, 200, 200]

  it "auth0 callback: a refused code exchange sends the user back to login, not a 500 page" \tr -> do
    -- Prod 2026-11-20 (24c4fdfc): Auth0 answered 403 invalid_grant and wreq's exception escaped the handler.
    let ctx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.auth0Domain = "https://auth0-denied.test"}}
    toBaseServantResponse tr{trATCtx = ctx} (Auth.authCallbackH (Just "code") (Just "st-1") Nothing (Just "monoscope_oauth_state=st-1") Nothing Nothing)
      `shouldThrow` \(e :: SomeException) -> "auth0_callback_failure" `T.isInfixOf` show e

  -- auth0Callback_missingEmailVerified_cannotClaimAccount: accounts are keyed by email, and a userinfo
  -- without email_verified (or with it as the string "false") signed in as whoever holds that address.
  it "auth0Callback_missingEmailVerified_cannotClaimAccount" \tr -> do
    let ctx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.auth0Domain = "https://auth0.test"}}
        victim = (getResponse tr.trSessAndHeader).user.id
        sessions = dbOne @_ @Int tr [sql| SELECT count(*)::int FROM users.persistent_sessions WHERE user_id = ? |] (Only victim)
    email <- dbOne @_ @Text tr [sql| SELECT email::text FROM users.users WHERE id = ? |] (Only victim)
    before <- sessions
    for_ [AE.object ["email" AE..= email], AE.object ["email" AE..= email, "email_verified" AE..= ("false" :: Text)]] \info -> do
      let idp _ url = pure $ AE.encode info <$ guard ("/userinfo" `T.isSuffixOf` toText url)
      toBaseServantResponse tr{trATCtx = ctx} (withHTTPResponses idp $ Auth.authCallbackH (Just "code") (Just "st-1") Nothing (Just "monoscope_oauth_state=st-1") Nothing Nothing)
        `shouldThrow` \(e :: SomeException) -> "auth0_callback_failure" `T.isInfixOf` show e
    sessions `shouldReturn` before

  -- authCallback_basicAuthEnabled_refusesSession: on a basic-auth deployment the Auth0 callback still minted
  -- a session, and any live cookie session got past the wall without credentials.
  -- basicAuth_passwordRotated_oldSessionRefused: so a session minted under a leaked password (or the public
  -- demo guest's) kept working after the operator rotated it.
  it "basicAuth_currentCredentialsOnEveryRequest" \tr -> do
    let basicCtx pw = tr.trATCtx{Config.config = tr.trATCtx.config{Config.basicAuthEnabled = True, Config.basicAuthUsername = "tester", Config.basicAuthPassword = pw, Config.auth0Domain = "https://auth0.test"}}
        creds pw = (hAuthorization, "Basic " <> encodeUtf8 (B64T.extractBase64 $ B64.encodeBase64 ("tester:" <> pw)))
        cookie sid = (hCookie, "monoscope_session=" <> UUID.toASCIIBytes sid)
        basic pw hdrs = Servant.runHandler $ unAuthHandler (Auth.authHandler tr.trLogger (basicCtx pw)) Wai.defaultRequest{Wai.requestHeaders = hdrs}
        user = (getResponse tr.trSessAndHeader).user
        sessions = dbOne @_ @Int tr [sql| SELECT count(*)::int FROM users.persistent_sessions WHERE user_id = ? |] (Only user.id)
        idp _ _ = pure $ Just $ AE.encode $ AE.object ["access_token" AE..= ("t" :: Text), "email" AE..= user.email, "email_verified" AE..= True]
    other <- createTestProject tr "Behind basic auth"
    before <- sessions
    callback <- Servant.runHandler $ effToServantHandlerTest tr.trTestClock tr.trUUIDRef (basicCtx "p1") tr.trLogger tr.trTracerProvider $ withHTTPResponses idp $ Auth.authCallbackH (Just "code") (Just "st-1") Nothing (Just "monoscope_oauth_state=st-1") Nothing Nothing
    errHTTPCode <$> leftToMaybe callback `shouldBe` Just 401
    sessions `shouldReturn` before
    Right minted <- basic "p1" [creds "p1"]
    void $ runTestEffect tr.trPool tr.trATCtx.hasqlPool tr.trLogger tr.trTracerProvider $ Auth.sessionByID Nothing "r" False "light" I18n.En Nothing Nothing (Just "/p/00000000-0000-0000-0000-000000000000/") Auth.ChallengeRedirect
    let old = (getResponse minted).sessionId.getPersistentSessionId
        member = (getResponse tr.trSessAndHeader).sessionId.getPersistentSessionId
    traverse (fmap (leftToMaybe . first errHTTPCode) . basic "p2") [[cookie old], [cookie old, creds "p1"], [cookie Auth.demoGuestSessionId.getPersistentSessionId], [cookie member]]
      `shouldReturn` replicate 4 (Just 401)
    isRight <$> basic "p2" [cookie old, creds "p2"] `shouldReturn` True
    -- basicAuth_passwordRotated_bearerStillWorks: the API and MCP doors resolve a session token without the wall,
    -- so a CLI login or an MCP grant minted under the old password outlived it.
    Right current <- basic "p2" [cookie old, creds "p2"]
    let sidOf = (.sessionId.getPersistentSessionId) . getResponse
        api ctx sid = Servant.runHandler (unAuthHandler (Auth.apiKeyAuthHandler tr.trLogger ctx) (WT.setPath Wai.defaultRequest{Wai.requestHeaders = [(hAuthorization, "Bearer " <> UUID.toASCIIBytes sid), ("X-Project-Id", encodeUtf8 other.toText)]} "/api/v1/monitors")) <&> bimap errHTTPCode (.projectId)
        refresh ctx = Servant.runHandler (effToServantHandlerTest tr.trTestClock tr.trUUIDRef ctx tr.trLogger tr.trTracerProvider $ OAuth.tokenH $ fromRightShow $ urlDecodeAsForm $ encodeUtf8 $ "grant_type=refresh_token&refresh_token=" <> refreshToken <> "&client_id=" <> UUID.toText client) <&> bimap errHTTPCode (const ())
        (client, refreshToken) = (UUID.fromWords 1 2 3 4, "msr_" <> T.replicate 64 "a")
    dbExec tr [sql| INSERT INTO projects.project_members (project_id, user_id, permission) SELECT ?, user_id, 'admin' FROM users.persistent_sessions WHERE id = ? |] (other, old)
    dbExec tr [sql| INSERT INTO users.oauth_clients (client_id, client_name, redirect_uris) VALUES (?, 'c', '{}') |] (Only client)
    dbExec tr [sql| INSERT INTO users.oauth_grants (id, client_id, session_id, project_id, redirect_uri, code_challenge, code_expires_at, refresh_hash) VALUES (gen_random_uuid(), ?, ?, ?, '', '', now(), sha256(?::bytea)) |] (client, old, other, refreshToken)
    api (basicCtx "p1") old `shouldReturn` Right other
    sidOf current `shouldNotBe` old
    api (basicCtx "p2") old `shouldReturn` Left 401
    api (basicCtx "p2") (sidOf current) `shouldReturn` Right other
    refresh (basicCtx "p2") `shouldReturn` Left 400
    refresh (basicCtx "p1") `shouldReturn` Right ()
    -- Without basic auth there is no such credential to match.
    api tr.trATCtx old `shouldReturn` Right other

  -- legacyCtr_keyIdYieldsToken: a legacy token is one deployment-wide keystream XOR its key's id, and ids
  -- are in URLs and markup, so one legacy token plus any listed id forged that key's bearer.
  it "legacyCtr_keyIdYieldsToken_isRekeyed" \tr -> do
    let secret = encodeUtf8 tr.trATCtx.config.apiKeyEncryptionSecretKey
        legacyFormat u = B64T.extractBase64 $ B64.encodeBase64 $ ProjectApiKeys.encryptAPIKey secret (encodeUtf8 $ UUID.toText u)
    legacyId <- UUIDV4.nextRandom
    let token = legacyFormat legacyId
        listedId = dbOne @_ @UUID.UUID tr [sql| SELECT id FROM projects.project_api_keys WHERE key_prefix = ? |] (Only token)
    dbExec tr [sql| INSERT INTO projects.project_api_keys (id, project_id, title, key_prefix) VALUES (?, ?, 'legacy-ctr', ?) |] (legacyId, testPid, token)
    runQueryEffect tr (ProjectApiKeys.retireLegacyCtr secret) `shouldReturn` (1, 0, 0)
    rekeyed <- listedId
    legacyFormat rekeyed `shouldNotBe` token
    (.projectId) <$> toBaseServantResponse tr (Auth.clientMetadataH (Just token)) `shouldReturn` testPid
    runQueryEffect tr (ProjectApiKeys.retireLegacyCtr secret) `shouldReturn` (0, 0, 0)
    listedId `shouldReturn` rekeyed

  it "ad attribution: a consenting landing becomes one signup conversion, tags wait for consent, a first ingest is reported once" \tr -> do
    let adCtx = tr.trATCtx{Config.config = tr.trATCtx.config{Config.auth0Domain = "https://auth0.test", Config.metaCapiAccessToken = Just "capi-token", Config.metaCapiPixelId = Just "123", Config.redditConversionsToken = Just "rdt-token", Config.redditPixelId = Just "t2_px"}}
        -- Dequeue the ad conversion jobs and run them as the worker would, recording what they send.
        sendQueued = do
          jobs <- runQueryEffect tr $ Hasql.interp [HI.sql| DELETE FROM background_jobs WHERE payload->>'tag' = 'AdConversion' RETURNING payload |]
          let convs = [c | HI.OneColumn (HI.AsJsonb (AdConversion c)) <- jobs]
          (,convs) . fst <$> runTestBgRecordingHTTP (UTCTime (fromGregorian 2026 10 30) 0) tr (traverse_ (AdConversions.sendConversion adCtx) convs)
        bodiesTo url = map (decodeUtf8 @Text . snd) . filter (T.isInfixOf url . fst)
        land hs path = WT.runSession (WT.request (WT.setPath Wai.defaultRequest path){Wai.requestHeaders = hs}) (AdConversions.attributionMiddleware \_ respond -> respond $ Wai.responseLBS status200 [] "")
        setCookies hs = [parseSetCookie v | ("Set-Cookie", v) <- hs]
        granted = [(hCookie, "ms_consent=granted")]
        -- Fresh ids: the static test supply restarts at ...0001, the template user's id.
        callbackWith st cookie = replicateM 4 UUIDV4.nextRandom >>= writeIORef tr.trUUIDRef >> setCookies . getHeaders <$> toBaseServantResponse tr{trATCtx = adCtx} (Auth.authCallbackH (Just "code") st Nothing (Just $ cookie <> "; monoscope_oauth_state=st-1") (Just "UA") Nothing)
        callback = callbackWith (Just "st-1")
    land granted "/p/x" >>= (`shouldBe` []) . setCookies . WT.simpleHeaders
    land [("CF-IPCountry", "DE")] "/?gclid=G1" >>= (`shouldBe` []) . setCookies . WT.simpleHeaders
    [stash] <- setCookies . WT.simpleHeaders <$> land granted "/?gclid=G1&utm_source=google&fbclid=F1&rdt_cid=R1&page=2"
    let cookie = "ms_consent=granted; _fbp=fb.1.1.2; monoscope_attribution=" <> setCookieValue stash
    -- Regression (login CSRF): a callback whose state was not issued to this browser signs no one in.
    for_ [Nothing, Just ("st-other" :: Text)] \st -> (callbackWith st cookie `shouldThrow` anyException)
    -- unverifiedEmail_createsNoAccount: an explicitly unverified sign-up minted the account its real owner later logged into.
    let unverified _ url = pure $ "{\"email\":\"unverified@example.com\",\"email_verified\":false}" <$ guard ("/userinfo" `T.isSuffixOf` toText url)
    toBaseServantResponse tr{trATCtx = adCtx} (withHTTPResponses unverified $ Auth.authCallbackH (Just "code") (Just "st-1") Nothing (Just "monoscope_oauth_state=st-1") Nothing Nothing) `shouldThrow` anyException
    runQueryEffect tr (Projects.userByEmail "unverified@example.com") >>= (`shouldSatisfy` isNothing)
    [clearedState, _, signup] <- callback cookie
    (setCookieName clearedState, setCookieMaxAge clearedState) `shouldBe` ("monoscope_oauth_state", Just 0)
    Just (uid :: Projects.UserId) <- runQueryEffect tr $ Hasql.interpOne [HI.sql| SELECT id FROM users.users WHERE email = 'callback@example.com' |]
    (setCookieName signup, setCookieValue signup) `shouldBe` ("monoscope_signup", encodeUtf8 uid.toText)
    runQueryEffect tr (Hasql.interpOne [HI.sql| SELECT attribution->>'gclid' FROM users.users WHERE id = #{uid} |]) >>= (`shouldBe` Just (Just "G1" :: Maybe Text))
    (reqs, convs) <- sendQueued
    let emailSha = "a7872ac5ff5e2cb54645209916a065fd4c5fe5f7196bad0042dc037cc9bd1633"
    convs `shouldBe` [Signup uid]
    [meta] <- pure $ bodiesTo "graph.facebook.com/v21.0/123/events" reqs
    meta `shouldContainAll` ["\"signup-" <> uid.toText <> "\"", "CompleteRegistration", "\"event_source_url\"", "\"client_user_agent\":\"UA\"", "\"fbp\":\"fb.1.1.2\"", "000.F1\"", emailSha]
    [reddit] <- pure $ bodiesTo "ads-api.reddit.com/api/v3/pixels/t2_px/conversion_events" reqs
    reddit `shouldContainAll` ["\"SIGN_UP\"", "\"click_id\":\"R1\"", "\"signup-" <> uid.toText <> "\"", emailSha]
    (meta <> reddit) `shouldNotSatisfy` T.isInfixOf "callback@example.com"
    -- A returning sign-in, or a new one without consent, records and queues nothing.
    callback cookie >>= (`shouldBe` 2) . length
    runQueryEffect tr (AdConversions.recordSignup uid [("CF-IPCountry", "DE")]) >>= (`shouldSatisfy` isNothing)
    sendQueued >>= (`shouldBe` ([], []))

    -- Every ad and analytics tag loads behind the browser consent check.
    let cfg = tr.trATCtx.config{Config.googleAdsConversionId = Just "AW-1", Config.facebookPixelId1 = Just "fb1", Config.googleTagManagerId = Just "GTM-1", Config.linkedInPartnerId = Just "li1", Config.postHogApiKey = Just "ph1"}
        html = toStrict $ Lucid.renderText $ BodyWrapper.externalHeadScripts_ cfg
    html `shouldNotSatisfy` T.isInfixOf "<noscript"
    html `shouldNotSatisfy` T.isInfixOf "src=\""
    length (filter (T.isPrefixOf "if (window.msConsent)") $ T.splitOn "<script>" html) `shouldBe` 6

    -- The hourly job reports a recent project's first ingest once, credited to its consenting creator.
    now <- getCurrentTime
    Just (owner :: Projects.UserId) <- runQueryEffect tr $ Hasql.interpOne [HI.sql| SELECT user_id FROM projects.project_members WHERE project_id = #{testPid} ORDER BY created_at, id LIMIT 1 |]
    runQueryEffect tr $ Hasql.interpExecute_ [HI.sql| UPDATE users.users SET attribution = jsonb_build_object('gclid', 'G2', 'clicked_at', extract(epoch FROM now())::bigint::text) WHERE id = #{owner} |]
    apiKey <- createTestAPIKey tr testPid "ad-activation"
    ingestTrace tr apiKey "ad-activation" (addUTCTime (-600) now)
    flushTelemetry tr
    let hourly createdAt = do
          runQueryEffect tr $ Hasql.interpExecute_ [HI.sql| UPDATE projects.projects SET created_at = #{createdAt} WHERE id = #{testPid} |]
          runTestBg now tr $ BackgroundJobs.runHourlyJob now 0
          second (map (T.isInfixOf ("\"activated-" <> testPid.toText <> "\"") . decodeUtf8 . snd)) . swap <$> sendQueued
    hourly (addUTCTime (-(31 * nominalDay)) now) >>= (`shouldBe` ([], []))
    hourly now >>= (`shouldBe` ([Activated testPid], [True]))
    hourly now >>= (`shouldBe` ([], []))
    offline <- runQueryEffect tr $ Hasql.interp [HI.sql| SELECT order_id, gclid, right(conversion_time, 5) FROM users.google_ads_offline_conversions WHERE gclid = 'G2' ORDER BY order_id |]
    offline `shouldBe` ([("activated-" <> testPid.toText, "G2", "+0000"), ("signup-" <> owner.toText, "G2", "+0000")] :: [(Text, Text, Text)])

  -- sessionExpiry_isIdleNotAbsolute_andSaysHowToFix: sessions expired 30 days after creation however
  -- often they were used, and a CLI/MCP bearer that lapsed got the same 401 as a garbage key.
  it "sessionExpiry_isIdleNotAbsolute_andSaysHowToFix: sessions lapse after 30 idle days, and a lapsed bearer is told why" \tr -> do
    pid <- createTestProject tr "session-expiry"
    uid <- dbOne @_ @UUID.UUID tr [sql| SELECT user_id FROM projects.project_members WHERE project_id = ? LIMIT 1 |] (Only pid)
    sid <- dbOne @_ @UUID.UUID tr [sql| INSERT INTO users.persistent_sessions (id, user_id, session_data) VALUES (gen_random_uuid(), ?, '{}') RETURNING id |] (Only uid)
    let stored = runQueryEffect tr $ Projects.getPersistentSession (Projects.PersistentSessionId sid)
        age created used = dbExec tr [sql| UPDATE users.persistent_sessions SET created_at = now() - ?::interval, updated_at = now() - ?::interval WHERE id = ? |] (created :: Text, used :: Text, sid)
        lastUse = dbOne @_ @Bool tr [sql| SELECT updated_at > now() - interval '1 minute' FROM users.persistent_sessions WHERE id = ? |] (Only sid)
        bearer tok (m, p) = fmap (first \e -> (errHTTPCode e, AE.decode @ApiProblemBody e.errBody <&> \(ApiProblemBody b) -> (b.code, b.message))) . Servant.runHandler $ unAuthHandler (Auth.apiKeyAuthHandler tr.trLogger tr.trATCtx) (WT.setPath Wai.defaultRequest p){Wai.requestMethod = m, Wai.requestHeaders = [(hAuthorization, "Bearer " <> tok), ("X-Project-Id", encodeUtf8 pid.toText)]}
        refusedWith tok = traverse (fmap leftToMaybe . bearer tok) [("GET", "/api/v1/events"), ("POST", "/api/v1/mcp")]
        expired = "Your Monoscope login has expired (sessions expire after 30 days of inactivity). Run `monoscope auth login` to sign in again, or use a project API key for long-running agents and MCP clients."
    -- created 40 days ago but used yesterday → still valid, and the use is recorded
    age "40 days" "1 day"
    stored >>= (`shouldSatisfy` isJust)
    lastUse `shouldReturn` True
    -- used half an hour ago → resolves without another write
    age "40 days" "30 minutes"
    stored >>= (`shouldSatisfy` isJust)
    lastUse `shouldReturn` False
    isRight <$> bearer (UUID.toASCIIBytes sid) ("GET", "/api/v1/events") `shouldReturn` True
    -- idle 31 days → refused, and the bearer (REST and MCP alike) is told how to recover
    age "40 days" "31 days"
    stored >>= (`shouldSatisfy` isNothing)
    refusedWith (UUID.toASCIIBytes sid) `shouldReturn` replicate 2 (Just (401, Just (PSessionExpired, expired)))
    -- a deactivated user's live session → refused with its own reason
    age "1 day" "1 minute"
    dbExec tr [sql| UPDATE users.users SET active = false WHERE id = ? |] (Only uid)
    stored >>= (`shouldSatisfy` isNothing)
    refusedWith (UUID.toASCIIBytes sid) `shouldReturn` replicate 2 (Just (401, Just (PAccountDeactivated, "This account is deactivated; ask a project admin to restore access.")))
    dbExec tr [sql| UPDATE users.users SET active = true WHERE id = ? |] (Only uid)
    stored >>= (`shouldSatisfy` isJust)
    -- an unknown session id or garbage key keeps the generic answer
    unknown <- UUID.toASCIIBytes <$> UUIDV4.nextRandom
    traverse (fmap leftToMaybe . (`bearer` ("GET", "/api/v1/events"))) [unknown, "not-a-key"] `shouldReturn` replicate 2 (Just (401, Just (PUnauthorized, "Invalid API key, session, or project access")))
