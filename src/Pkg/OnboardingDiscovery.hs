-- | Smart endpoint discovery for onboarding uptime checks.
-- Normalizes a user-supplied domain or URL, safely probes common health/app
-- paths in parallel, and ranks the best endpoints with LLM assistance
-- (falling back deterministically when no LLM is configured).
module Pkg.OnboardingDiscovery (
  ProbeResult (..),
  inferWorkDomain,
  suggestProjectName,
  normalizeTargetUrl,
  candidateUrls,
  probeCandidateUrls,
  discoverEndpoints,
  rankEndpoints,
  maxSuggestions,
  healthPath,
  extractUrlsFromText,
) where

import Control.Lens ((.~), (?~), (^.), (^?))
import Data.Aeson qualified as AE
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum)
import Data.Effectful.LLM qualified as LLM
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Effectful (Eff, IOE, (:>))
import Effectful.Log (Log)
import Effectful.Time (Time)
import GHC.Clock (getMonotonicTime)
import Models.Projects.OnboardingInstrument (SuggestedUrl (..))
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.ServiceGraph (registrableDomain)
import Network.HTTP.Client qualified as HC
import Network.HTTP.Types.Header (hContentType)
import Network.URI (URI (..), URIAuth (..), parseURI)
import Network.Wreq qualified as Wreq
import Pkg.Decisions qualified as Decisions
import Pkg.DeriveUtils (DB)
import Relude
import System.Config qualified as Config
import UnliftIO.Async (forConcurrently)
import UnliftIO.Exception (tryAny)
import UnliftIO.Timeout (timeout)
import Utils (safeScrapeUrl)


-- $setup
-- >>> import Relude
-- >>> import Models.Projects.OnboardingInstrument (SuggestedUrl (..))


data ProbeResult = ProbeResult
  { url :: Text
  , path :: Text
  , status :: Maybe Int
  , latencyMs :: Maybe Int
  , contentType :: Text
  , bodySnippet :: Text
  , err :: Maybe Text
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | A new project's name: the company in a work email, else a generic one.
--
-- >>> map suggestProjectName ["jane@acme.io", "dev@app.acme.com", "ops@shop.example.co.uk", "tony@gmail.com"]
-- ["Acme","Acme","Example","My Project"]
suggestProjectName :: Text -> Text
suggestProjectName = maybe "My Project" (T.toTitle . T.takeWhile (/= '.')) . (registrableDomain <=< inferWorkDomain)


-- | Extract a work/company domain from a user's email address, ignoring consumer providers.
--
-- >>> inferWorkDomain "jane@acme.io"
-- Just "acme.io"
-- >>> inferWorkDomain "tony@gmail.com"
-- Nothing
-- >>> inferWorkDomain "dev@app.acme.com"
-- Just "app.acme.com"
-- >>> inferWorkDomain "not-an-email"
-- Nothing
inferWorkDomain :: Text -> Maybe Text
inferWorkDomain email = case T.splitOn "@" (T.toLower $ T.strip email) of
  [_, dom]
    | not (T.null dom)
    , "." `T.isInfixOf` dom
    , dom `notElem` consumerDomains
    , safeScrapeUrl ("https://" <> dom) ->
        Just dom
  _ -> Nothing
  where
    consumerDomains :: [Text]
    consumerDomains =
      [ "gmail.com"
      , "googlemail.com"
      , "yahoo.com"
      , "yahoo.co.uk"
      , "outlook.com"
      , "hotmail.com"
      , "live.com"
      , "msn.com"
      , "icloud.com"
      , "me.com"
      , "mac.com"
      , "proton.me"
      , "protonmail.com"
      , "pm.me"
      , "aol.com"
      , "fastmail.com"
      , "hey.com"
      , "mail.com"
      , "zoho.com"
      , "yandex.com"
      , "gmx.com"
      , "example.com"
      ]


-- | Normalize a user-entered domain or URL into an https/http URL and verify SSRF safety.
--
-- >>> normalizeTargetUrl "acme.com"
-- Just "https://acme.com"
-- >>> normalizeTargetUrl "  https://api.acme.com/health  "
-- Just "https://api.acme.com/health"
-- >>> normalizeTargetUrl "http://127.0.0.1:8080/health"
-- Nothing
-- >>> normalizeTargetUrl ""
-- Nothing
normalizeTargetUrl :: Text -> Maybe Text
normalizeTargetUrl raw =
  let trimmed = T.strip raw
      withScheme
        | T.null trimmed = ""
        | "http://" `T.isPrefixOf` trimmed || "https://" `T.isPrefixOf` trimmed = trimmed
        | otherwise = "https://" <> trimmed
   in guarded safeScrapeUrl withScheme


-- | Build a bounded, deduplicated list of candidate endpoints on the same origin.
--
-- >>> take 4 (candidateUrls "https://api.acme.com/v1")
-- ["https://api.acme.com/v1","https://api.acme.com/","https://api.acme.com/health","https://api.acme.com/healthz"]
-- >>> take 3 (candidateUrls "https://acme.com")
-- ["https://acme.com/","https://acme.com/health","https://acme.com/healthz"]
candidateUrls :: Text -> [Text]
candidateUrls baseUrl = case parseURI (toString baseUrl) of
  Nothing -> [baseUrl]
  Just uri -> case uriAuthority uri of
    Nothing -> [baseUrl]
    Just auth ->
      let host = toText (uriRegName auth)
          scheme = toText (uriScheme uri)
          port = toText (uriPort auth)
          origin = scheme <> "//" <> host <> port
          canonicalBase = if null (uriPath uri) then origin <> "/" else baseUrl
          paths = ["/", "/health", "/healthz", "/ready", "/status", "/api/health", "/ping"]
          -- When given a bare root domain (e.g. acme.com), also probe common app/api/status subdomains
          isBareRoot = null (uriPort auth) && (null (uriPath uri) || uriPath uri == "/") && length (T.splitOn "." host) == 2
          subdomainProbes =
            if isBareRoot
              then
                filter
                  safeScrapeUrl
                  [ "https://app." <> host <> "/"
                  , "https://api." <> host <> "/"
                  , "https://api." <> host <> "/health"
                  , "https://status." <> host <> "/"
                  ]
              else []
       in ordNub $ canonicalBase : map (origin <>) paths <> subdomainProbes


-- | Probe candidate URLs concurrently with a tight 4s timeout per request.
-- Takes the caller's manager so the resolved-address guard applies: 'Utils.safeScrapeUrl'
-- vets only the literal host, while 'System.Config.newProbeManagers' wraps the connections
-- of the manager handed in here.
probeCandidateUrls :: IOE :> es => HC.Manager -> Text -> Eff es [ProbeResult]
probeCandidateUrls manager normalizedUrl = liftIO do
  let urls = candidateUrls normalizedUrl
  forConcurrently urls (probeOne manager)


probeOne :: HC.Manager -> Text -> IO ProbeResult
probeOne manager targetUrl = do
  let path = maybe "/" (toText . (\p -> if null p then "/" else p) . uriPath) $ parseURI (toString targetUrl)
      opts = Wreq.defaults & Wreq.manager .~ Right manager & Wreq.checkResponse ?~ (\_ _ -> pass) & Wreq.redirects .~ 3
  t0 <- getMonotonicTime
  res <- timeout 4_000_000 $ tryAny $ Wreq.getWith opts (toString targetUrl)
  t1 <- getMonotonicTime
  let ms = max 1 $ round ((t1 - t0) * 1000)
  pure case res of
    Nothing -> ProbeResult targetUrl path Nothing Nothing "" "" (Just "Request timed out after 4s")
    Just (Left err) -> ProbeResult targetUrl path Nothing Nothing "" "" (Just $ friendlyHttpError err)
    Just (Right resp) ->
      let code = resp ^. Wreq.responseStatus . Wreq.statusCode
          ct = decodeUtf8 $ fromMaybe "" $ resp ^? Wreq.responseHeader hContentType
          body = T.take 260 $ decodeUtf8 (LBS.take 512 $ resp ^. Wreq.responseBody)
       in ProbeResult targetUrl path (Just code) (Just ms) ct body Nothing


friendlyHttpError :: SomeException -> Text
friendlyHttpError ex = case fromException ex of
  Just (HC.HttpExceptionRequest _ content) -> case content of
    HC.ResponseTimeout -> "Timed out waiting for response"
    HC.ConnectionTimeout -> "Connection timed out"
    HC.ConnectionFailure _ -> "Could not connect (DNS or host unreachable)"
    HC.InternalException _ -> "TLS or connection error"
    _ -> "Request failed"
  _ -> "Could not reach endpoint"


-- | Probe candidate endpoints and rank them, asking a decision model which responses are health checks.
-- Without an answer, a health-looking path that replies with JSON or plain text counts as one.
discoverEndpoints :: (DB es, IOE :> es, LLM.LLM :> es, Log :> es, Time :> es) => Config.EnvConfig -> Projects.ProjectId -> HC.Manager -> Text -> Eff es ([ProbeResult], [SuggestedUrl])
discoverEndpoints config pid manager normalizedUrl = do
  probes <- probeCandidateUrls manager normalizedUrl
  let reachable = filter (isJust . (.status)) probes
      described p = "URL: " <> p.url <> "\nStatus: " <> maybe "" show p.status <> "\nContent-Type: " <> p.contentType <> "\nBody: " <> p.bodySnippet
  health <- Decisions.decideOr "Onboarding health check failed; ranking by path" Nothing config pid Projects.UsageInteractive (AE.String "HTTP probe results for a service being set up for uptime monitoring.") (Just <$> Decisions.healthChecks [(p.url, described p) | p <- reachable])
  let isHealth p = maybe (healthPath p) ((== Just Decisions.Yes) . Map.lookup p.url) health
  pure (probes, rankEndpoints isHealth normalizedUrl reachable)


-- | A health-looking path that replies with JSON or plain text.
healthPath :: ProbeResult -> Bool
healthPath p = any (`T.isInfixOf` T.toLower p.path) ["health", "ready", "status", "ping", "live"] && any (`T.isInfixOf` T.toLower p.contentType) ["json", "text/plain"]


maxSuggestions :: Int
maxSuggestions = 4


-- | Ranks health checks first, then the entered URL, skipping SPA catch-all duplicates of the root page.
--
-- >>> let p u pt st ct body = ProbeResult u pt (Just st) (Just 45) ct body Nothing
-- >>> map (.url) $ rankEndpoints healthPath "https://api.acme.com" [p "https://api.acme.com" "/" 200 "text/html" "<html>app</html>", p "https://api.acme.com/health" "/health" 200 "application/json" "{\"ok\":true}", p "https://api.acme.com/ping" "/ping" 404 "text/plain" "not found"]
-- ["https://api.acme.com/health","https://api.acme.com"]
rankEndpoints :: (ProbeResult -> Bool) -> Text -> [ProbeResult] -> [SuggestedUrl]
rankEndpoints isHealth entered probes =
  let okProbes = filter (\p -> maybe False (\c -> c >= 200 && c < 400) p.status) probes
      rootHtml = find (\p -> p.path == "/" && "text/html" `T.isInfixOf` T.toLower p.contentType) okProbes
      isSpaDup p =
        p.path
          /= "/"
          && "text/html"
          `T.isInfixOf` T.toLower p.contentType
          && maybe False (\r -> not (T.null r.bodySnippet) && T.take 80 r.bodySnippet == T.take 80 p.bodySnippet) rootHtml
      distinct = filter (not . isSpaDup) okProbes
      score p =
        ( if
            | isHealth p -> 0 :: Int
            | p.url == entered -> 1
            | p.path == "/" -> 2
            | otherwise -> 3
        , fromMaybe 9999 p.latencyMs
        )
      ordered = take maxSuggestions $ sortOn score distinct
      host = maybe "Service" (toText . uriRegName) (parseURI (toString entered) >>= uriAuthority)
   in zipWith (toSuggestion host) [0 :: Int ..] ordered
  where
    toSuggestion fallbackHost idx p =
      let pHost = maybe fallbackHost (toText . uriRegName) (parseURI (toString p.url) >>= uriAuthority)
          (label, reason)
            | isHealth p = (pHost <> " health", "Health check endpoint")
            | p.path == "/" = (pHost, if "app." `T.isPrefixOf` pHost then "Web app" else if "api." `T.isPrefixOf` pHost then "API endpoint" else if "status." `T.isPrefixOf` pHost then "Status page" else "Primary site")
            | otherwise = (pHost <> " " <> p.path, "Reachable endpoint")
       in SuggestedUrl
            { url = p.url
            , name = label
            , reason = reason
            , expectedStatus = fromMaybe 200 p.status
            , statusCode = p.status
            , latencyMs = p.latencyMs
            , recommended = idx < 2
            }


-- | Extract public https:// URLs from repository docs/configs for suggested uptime checks.
--
-- >>> extractUrlsFromText "See https://api.acme.com/health and http://localhost:3000/test or https://github.com/acme/repo"
-- ["https://api.acme.com/health"]
extractUrlsFromText :: Text -> [Text]
extractUrlsFromText txt =
  ordNub
    $ filter (\u -> safeScrapeUrl u && not (isNoiseHost u))
    $ mapMaybe cleanToken (words txt)
  where
    cleanToken w =
      let stripped = T.dropAround (`elem` ("\"'()[]<>`,;*" :: String)) w
       in if "https://" `T.isPrefixOf` stripped
            then Just $ T.dropWhileEnd (\c -> not (isAlphaNum c) && c /= '/') stripped
            else Nothing
    isNoiseHost u =
      any
        (`T.isInfixOf` T.toLower u)
        [ "github.com"
        , "githubusercontent.com"
        , "npmjs.com"
        , "pypi.org"
        , "shields.io"
        , "badge."
        , "example.com"
        , "w3.org"
        , "schema.org"
        , "mozilla.org"
        , "opentelemetry.io"
        , "monoscopehq.com"
        , "localhost"
        ]
