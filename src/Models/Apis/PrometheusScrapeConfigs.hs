module Models.Apis.PrometheusScrapeConfigs (
  PrometheusScrapeConfig (..),
  PrometheusScrapeConfigId,
  insertConfig,
  updateConfig,
  UptimeSpec (..),
  insertUptime,
  ensureUptime,
  checkLimitBreach,
  checkLimitMessage,
  overdueConfigs,
  updateUptime,
  HttpMethod (..),
  methodName,
  RequestHeaders (..),
  parseHeaders,
  renderHeaders,
  mask,
  unmask,
  maskHeaders,
  unmaskHeaders,
  movesMaskedSecret,
  configsByProjectId,
  CheckKind (..),
  recordUptime,
  getConfig,
  getConfigByProject,
  deleteConfig,
  setEnabled,
  toggleEnabled,
  claimDueConfigs,
  markScraped,
  ingestScrapedBody,
  sampleToMetricRecord,
  prometheusScrapeOpts,
  safeScrapeUrl,
) where

import Control.Lens ((.~))
import Data.Aeson qualified as AE
import Data.Aeson.Key qualified as AEK
import Data.Aeson.KeyMap qualified as AEKM
import Data.Char (isAlphaNum)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Sleep (Sleep)
import Data.List (lookup, partition)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Vector qualified as V
import Effectful (Eff, IOE, type (:>))
import Effectful.Concurrent (Concurrent)
import Effectful.Exception (throwIO)
import Effectful.Labeled (Labeled)
import Effectful.Log (Log)
import Effectful.Reader.Static qualified as Eff
import Effectful.Time (Time)
import Hasql.Interpolate qualified as HI
import Models.Ids qualified as Projects
import Models.Projects.ProjectMembers (TeamId)
import Models.Projects.Projects (PlanLimits (..), projectLimits)
import Models.Telemetry.Telemetry qualified as Telemetry
import Network.HTTP.Client (Manager)
import Network.Wreq (defaults, header)
import Network.Wreq qualified as Wreq
import Pkg.DeriveUtils (UUIDId, WrappedEnumSC (..), fairClaimSql, liveProjectSql, unUUIDId)
import Pkg.Prometheus qualified as Prom
import ProcessMessage (fetchIngestCaches, sampleMetrics)
import Relude
import System.Config (AuthContext (..))
import System.Logging qualified as Log
import System.Types (DB)
import Utils (safeScrapeUrl, sameOrigin)
import Web.HttpApiData (FromHttpApiData, ToHttpApiData, toUrlPiece)


type PrometheusScrapeConfigId = UUIDId "prometheus_scrape_config"


-- | What a target is polled for: Prometheus metrics to ingest, or an uptime check whose
-- response status is compared to @expectedStatus@.
data CheckKind = CKPrometheus | CKUptime
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving anyclass (NFData)
  deriving (HI.DecodeValue, HI.EncodeValue) via WrappedEnumSC 'Nothing "CK" CheckKind


data PrometheusScrapeConfig = PrometheusScrapeConfig
  { id :: PrometheusScrapeConfigId
  , projectId :: Projects.ProjectId
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  , name :: Text
  , url :: Text
  , scrapeIntervalSeconds :: Int
  , authHeader :: Maybe Text
  , extraLabels :: AE.Value
  , enabled :: Bool
  , lastScrapedAt :: Maybe UTCTime
  , lastStatus :: Maybe Text
  , kind :: CheckKind
  , expectedStatus :: Maybe Int
  , consecutiveFailures :: Int
  , regions :: V.Vector Text
  , httpMethod :: HttpMethod
  , requestHeaders :: RequestHeaders
  , requestBody :: Maybe Text
  , responseContains :: Maybe Text
  , teams :: V.Vector TeamId
  }
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow, NFData)


data HttpMethod = MGet | MHead | MPost | MPut | MPatch | MDelete
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving anyclass (NFData)
  deriving (FromHttpApiData, HI.DecodeValue, HI.EncodeValue, ToHttpApiData) via WrappedEnumSC 'Nothing "M" HttpMethod


-- | >>> map methodName [minBound .. maxBound]
-- ["GET","HEAD","POST","PUT","PATCH","DELETE"]
methodName :: HttpMethod -> Text
methodName = T.toUpper . toUrlPiece


-- | Extra request headers, in the order they are sent.
newtype RequestHeaders = RequestHeaders [(Text, Text)]
  deriving stock (Eq, Generic, Show)
  deriving newtype (AE.FromJSON, AE.ToJSON, Monoid, NFData, Semigroup)
  deriving (HI.DecodeValue, HI.EncodeValue) via HI.AsJsonb RequestHeaders


-- | One @Name: value@ per line; blank lines are skipped.
--
-- >>> parseHeaders "X-Token: abc\n\nAccept:  text/html "
-- Right (RequestHeaders [("X-Token","abc"),("Accept","text/html")])
-- >>> parseHeaders "no colon here"
-- Left "no colon here"
-- >>> parseHeaders "Bad Name: x"
-- Left "Bad Name: x"
-- >>> parseHeaders . renderHeaders =<< parseHeaders "A: 1\nB: 2"
-- Right (RequestHeaders [("A","1"),("B","2")])
parseHeaders :: Text -> Either Text RequestHeaders
parseHeaders = fmap RequestHeaders . traverse header' . filter (not . T.null) . map T.strip . lines
  where
    header' l = case T.breakOn ":" l of
      (n, v) | not (T.null v), not (T.null n), T.all token n -> Right (n, T.strip $ T.drop 1 v)
      _ -> Left l
    token c = isAlphaNum c || c `elem` ("!#$%&'*+-.^_`|~" :: String)


renderHeaders :: RequestHeaders -> Text
renderHeaders (RequestHeaders hs) = unlines [n <> ": " <> v | (n, v) <- hs]


-- | Header values often carry tokens, so pages show them masked; a submitted line still
-- masked keeps the value stored under its name.
--
-- >>> let stored = RequestHeaders [("Authorization", "Bearer s3cret"), ("X-Env", "prod")]
-- >>> unmaskHeaders stored <$> parseHeaders (renderHeaders (maskHeaders stored) <> "Accept: */*")
-- Right (RequestHeaders [("Authorization","Bearer s3cret"),("X-Env","prod"),("Accept","*/*")])
-- >>> unmaskHeaders stored (RequestHeaders [("X-Env", "staging")])
-- RequestHeaders [("X-Env","staging")]
maskHeaders :: RequestHeaders -> RequestHeaders
maskHeaders (RequestHeaders hs) = RequestHeaders [(n, mask) | (n, _) <- hs]


unmaskHeaders :: RequestHeaders -> RequestHeaders -> RequestHeaders
unmaskHeaders (RequestHeaders stored) (RequestHeaders hs) = RequestHeaders [(n, fromMaybe v (unmask (lookup n stored) v)) | (n, v) <- hs]


-- | What a page shows in place of a stored secret.
mask :: Text
mask = "••••••"


-- | A submitted secret: the 'mask' sent back keeps the stored one.
--
-- >>> (unmask (Just "s3cret") mask, unmask (Just "s3cret") "new", unmask Nothing mask)
-- (Just "s3cret",Just "new",Nothing)
unmask :: Maybe Text -> Text -> Maybe Text
unmask stored v = if v == mask then stored else Just v


-- | Sending back a 'mask' keeps a secret the editor never saw, so only for the origin it was saved
-- for: retargeted, it would carry another member's credential to a host of the editor's choosing.
movesMaskedSecret :: PrometheusScrapeConfig -> Text -> [Text] -> Bool
movesMaskedSecret stored url submitted = mask `elem` submitted && not (sameOrigin stored.url url)


-- | A validated uptime check: what to request, and what counts as up.
data UptimeSpec = UptimeSpec
  { name :: Text
  , url :: Text
  , interval :: Int
  , expected :: Int
  , regions :: [Text]
  , method :: HttpMethod
  , headers :: RequestHeaders
  , body :: Maybe Text
  , contains :: Maybe Text
  , teams :: [TeamId]
  }


selectCols :: HI.Sql
selectCols = [HI.sql|id, project_id, created_at, updated_at, name, url, scrape_interval_seconds, auth_header, extra_labels, enabled, last_scraped_at, last_status, kind, expected_status::bigint, consecutive_failures::bigint, regions, http_method, request_headers, request_body, response_contains, teams|]


selectFrom :: HI.Sql
selectFrom = [HI.sql|SELECT |] <> selectCols <> [HI.sql| FROM apis.prometheus_scrape_configs |]


insertConfig :: DB es => Projects.ProjectId -> CheckKind -> Text -> Text -> Int -> Maybe Text -> AE.Value -> Maybe Int -> Eff es Int64
insertConfig pid kind name url interval authHeader extraLabels expected =
  Hasql.interpExecute
    [HI.sql|INSERT INTO apis.prometheus_scrape_configs (project_id, kind, name, url, scrape_interval_seconds, auth_header, extra_labels, expected_status)
            VALUES (#{pid}, #{kind}, #{name}, #{url}, #{interval}, #{authHeader}, #{extraLabels}, #{expected})|]


-- | Edit a target in place (preserves id + scrape history). Scoped by project_id.
updateConfig :: DB es => Projects.ProjectId -> PrometheusScrapeConfigId -> Text -> Text -> Int -> Maybe Text -> AE.Value -> Eff es Int64
updateConfig pid cid name url interval authHeader extraLabels =
  Hasql.interpExecute
    [HI.sql|UPDATE apis.prometheus_scrape_configs
            SET name = #{name}, url = #{url}, scrape_interval_seconds = #{interval}, auth_header = #{authHeader}, extra_labels = #{extraLabels}
            WHERE id = #{cid} AND project_id = #{pid} AND kind = 'prometheus'|]


-- | Inserts nothing (0 rows) once the project holds @cap@ checks.
insertUptime :: DB es => Int -> Projects.ProjectId -> UptimeSpec -> Eff es Int64
insertUptime cap pid u = Hasql.interpExecute $ insertUptimeSql cap pid u


ensureUptime :: DB es => Int -> Projects.ProjectId -> UptimeSpec -> Eff es ()
ensureUptime cap pid u = Hasql.interpExecute_ $ insertUptimeSql cap pid u <> [HI.sql| AND NOT EXISTS (SELECT 1 FROM apis.prometheus_scrape_configs WHERE project_id = #{pid} AND kind = 'uptime' AND url = #{u.url}) ON CONFLICT (project_id, name) DO NOTHING |]


insertUptimeSql :: Int -> Projects.ProjectId -> UptimeSpec -> HI.Sql
insertUptimeSql cap pid u =
  [HI.sql|INSERT INTO apis.prometheus_scrape_configs (project_id, kind, extra_labels, |]
    <> uptimeCols
    <> [HI.sql|) SELECT #{pid}, 'uptime', '{}', |]
    <> uptimeVals u
    <> [HI.sql| WHERE (^{countSql pid CKUptime}) < #{cap}|]


countSql :: Projects.ProjectId -> CheckKind -> HI.Sql
countSql pid kind = [HI.sql|SELECT count(*) FROM apis.prometheus_scrape_configs WHERE project_id = #{pid} AND kind = #{kind}|]


-- | The plan's number of checks of this kind, once the project holds that many.
checkLimitBreach :: DB es => Projects.ProjectId -> CheckKind -> Eff es (Maybe Int)
checkLimitBreach pid kind = do
  cap <- (.checksPerKind) <$> projectLimits pid
  n <- fromMaybe 0 <$> Hasql.interpOne (countSql pid kind)
  pure $ cap <$ guard (n >= cap)


checkLimitMessage :: CheckKind -> Int -> Text
checkLimitMessage kind n = "This plan allows " <> show n <> " " <> (case kind of CKUptime -> "uptime checks"; CKPrometheus -> "Prometheus targets") <> " per project"


-- | Edit an uptime check in place; history is keyed by id, so it carries over.
updateUptime :: DB es => Projects.ProjectId -> PrometheusScrapeConfigId -> UptimeSpec -> Eff es Int64
updateUptime pid cid u = Hasql.interpExecute ([HI.sql|UPDATE apis.prometheus_scrape_configs SET (updated_at, |] <> uptimeCols <> [HI.sql|) = (now(), |] <> uptimeVals u <> [HI.sql|) WHERE id = #{cid} AND project_id = #{pid} AND kind = 'uptime'|])


uptimeCols :: HI.Sql
uptimeCols = [HI.sql|name, url, scrape_interval_seconds, expected_status, regions, http_method, request_headers, request_body, response_contains, teams|]


uptimeVals :: UptimeSpec -> HI.Sql
uptimeVals u = [HI.sql|#{u.name}, #{u.url}, #{u.interval}, #{u.expected}, #{u.regions}, #{u.method}, #{u.headers}, #{u.body}, #{u.contains}, #{u.teams}::uuid[]|]


configsByProjectId :: DB es => Projects.ProjectId -> CheckKind -> Eff es (V.Vector PrometheusScrapeConfig)
configsByProjectId pid kind = V.fromList <$> Hasql.interp (selectFrom <> [HI.sql|WHERE project_id = #{pid} AND kind = #{kind} ORDER BY created_at DESC|])


-- | Record an uptime probe and return the failure streak (before, after) it moved.
recordUptime :: DB es => PrometheusScrapeConfigId -> Bool -> Text -> Eff es (Int, Int)
recordUptime cid ok status =
  fromMaybe (0, 0)
    <$> Hasql.interpOne
      [HI.sql|WITH prev AS (SELECT consecutive_failures FROM apis.prometheus_scrape_configs WHERE id = #{cid} FOR UPDATE)
              UPDATE apis.prometheus_scrape_configs c
              SET last_scraped_at = now(), last_status = #{status},
                  consecutive_failures = CASE WHEN #{ok} THEN 0 ELSE c.consecutive_failures + 1 END
              FROM prev WHERE c.id = #{cid}
              RETURNING prev.consecutive_failures::bigint, c.consecutive_failures::bigint|]


-- | Unscoped lookup — only for trusted internal callers that already hold a claimed id
-- (the background scrape worker). Request handlers must use 'getConfigByProject'.
getConfig :: DB es => PrometheusScrapeConfigId -> Eff es (Maybe PrometheusScrapeConfig)
getConfig cid = Hasql.interpOne (selectFrom <> [HI.sql|WHERE id = #{cid}|])


-- | Project-scoped lookup for request handlers, so a foreign id can never load another
-- project's row (and its auth token) into the request context. Both kinds of check share the
-- table and the id type, so a handler names the kind it serves here and in the writes below.
getConfigByProject :: DB es => Projects.ProjectId -> CheckKind -> PrometheusScrapeConfigId -> Eff es (Maybe PrometheusScrapeConfig)
getConfigByProject pid kind cid = Hasql.interpOne (selectFrom <> [HI.sql|WHERE id = #{cid} AND project_id = #{pid} AND kind = #{kind}|])


deleteConfig :: DB es => Projects.ProjectId -> CheckKind -> PrometheusScrapeConfigId -> Eff es Int64
deleteConfig pid kind cid = Hasql.interpExecute [HI.sql|DELETE FROM apis.prometheus_scrape_configs WHERE id = #{cid} AND project_id = #{pid} AND kind = #{kind}|]


setEnabled :: DB es => Projects.ProjectId -> PrometheusScrapeConfigId -> Bool -> Eff es Int64
setEnabled pid cid en = Hasql.interpExecute [HI.sql|UPDATE apis.prometheus_scrape_configs SET enabled = #{en} WHERE id = #{cid} AND project_id = #{pid}|]


-- | Flip enabled atomically in one statement — two concurrent toggles can't read the
-- same value and cancel out (the read-modify-write race a getConfig+setEnabled would have).
toggleEnabled :: DB es => Projects.ProjectId -> CheckKind -> PrometheusScrapeConfigId -> Eff es Int64
toggleEnabled pid kind cid = Hasql.interpExecute [HI.sql|UPDATE apis.prometheus_scrape_configs SET enabled = NOT enabled WHERE id = #{cid} AND project_id = #{pid} AND kind = #{kind}|]


-- | Atomically claim up to @limit@ enabled targets whose interval has elapsed (or that
-- were never scraped), advancing @last_scraped_at@ to now() in the SAME statement. The
-- @FOR UPDATE SKIP LOCKED@ subquery makes this safe to run from any number of monoscope
-- nodes/pods concurrently: each due row is handed to exactly one caller, and the lease
-- (the @last_scraped_at@ bump) keeps the next dispatcher tick from re-picking it before
-- its interval elapses — so a crashed worker just retries on the next interval rather than
-- being hammered. Only targets this node's @region@ serves: Prometheus targets and region-less checks anywhere,
-- a check naming regions only where one of them runs. The lease is still one per target.
claimDueConfigs :: DB es => Text -> Int -> Eff es [PrometheusScrapeConfig]
claimDueConfigs region limit =
  Hasql.interp
    ( [HI.sql|UPDATE apis.prometheus_scrape_configs SET last_scraped_at = now()
              WHERE id IN (^{fairClaimSql "apis.prometheus_scrape_configs" "last_scraped_at" (dueSql region <> notInHand) limit})
              RETURNING |]
        <> selectCols
    )
  where
    -- A lease lasts one interval, so a batch still in hand past it would be leased and queued again.
    -- No batch runs two minutes: one locked that long belongs to a worker that stopped.
    notInHand =
      [HI.sql| AND t.project_id::text <> ALL (ARRAY(
                 SELECT payload->'contents'->>0 FROM background_jobs WHERE (status IN ('queued', 'retry') OR status = 'locked' AND locked_at > now() - interval '2 minutes') AND payload->>'tag' = 'PrometheusScrapeProject'))|]


-- | How many targets of each project a claim left behind, still due.
overdueConfigs :: DB es => Text -> Eff es [(Projects.ProjectId, Int64)]
overdueConfigs region = Hasql.interp [HI.sql|SELECT project_id, count(*) FROM apis.prometheus_scrape_configs t WHERE ^{dueSql region} GROUP BY project_id|]


-- | A deleted project's checks kept probing its URLs (with stored auth headers) and alerting.
dueSql :: Text -> HI.Sql
dueSql region =
  [HI.sql|t.enabled AND ^{liveProjectSql "t.project_id"} AND (t.regions = '{}' OR #{region} = ANY(t.regions))
          AND (t.last_scraped_at IS NULL OR t.last_scraped_at < now() - make_interval(secs => t.scrape_interval_seconds))|]


-- | Record a scrape outcome. Uses the DB clock for @last_scraped_at@ (not a host
-- @UTCTime@) so a host/DB clock skew can't rewind the lease set by 'claimDueConfigs'
-- and cause the target to be re-claimed before its interval elapses.
markScraped :: DB es => PrometheusScrapeConfigId -> Text -> Eff es Int64
markScraped cid status =
  Hasql.interpExecute [HI.sql|UPDATE apis.prometheus_scrape_configs SET last_scraped_at = now(), last_status = #{status} WHERE id = #{cid}|]


-- | Parse an exposition-format body and ingest its (finite) samples as metrics.
-- Non-finite values (NaN/±Inf) are dropped — Aeson can't encode them — but never
-- silently: the dropped count is logged. A capped project's samples are paced like its OTLP
-- metrics ('sampleMetrics'). Returns the number of samples ingested.
ingestScrapedBody :: (Concurrent :> es, DB es, Eff.Reader AuthContext :> es, IOE :> es, Labeled "timefusion" Hasql.Hasql :> es, Log :> es, Sleep :> es, Time :> es) => PrometheusScrapeConfig -> UTCTime -> LByteString -> Eff es Int
ingestScrapedBody cfg now body = do
  appCtx :: AuthContext <- Eff.ask
  let (finite, nonFinite) = partition Prom.isFiniteSample (Prom.parsePrometheus (decodeUtf8 body))
  unless (null nonFinite) $ Log.logInfo "Prometheus scrape dropped non-finite samples" (AE.object ["config_id" AE..= cfg.id.toText, "dropped" AE..= length nonFinite])
  caches <- fetchIngestCaches [cfg.projectId]
  records <- sampleMetrics appCtx.ingestBudget caches $ V.fromList (sampleToMetricRecord cfg now <$> finite)
  Telemetry.bulkInsertOtelMetrics appCtx.metricCatalogBuffer appCtx.timefusionWrite.pgTypes records >>= \case
    Left failure -> throwIO failure
    Right () -> pure (V.length records)


-- | Map one Prometheus sample to a metric row. Counters become monotonic sums;
-- everything else (gauges, histogram/summary component series) becomes a gauge.
-- The config name is the @service.name@ so scraped series group per target.
sampleToMetricRecord :: PrometheusScrapeConfig -> UTCTime -> Prom.Sample -> Telemetry.MetricRecord
sampleToMetricRecord cfg now s =
  Telemetry.MetricRecord
    { projectId = unUUIDId cfg.projectId
    , metricName = s.name
    , metricType = mtype
    , metricUnit = ""
    , metricDescription = s.help
    , metricTime = maybe now (posixSecondsToUTCTime . (/ 1000) . fromIntegral) s.timestampMs
    , timestamp = now
    , startTimestamp = Nothing
    , attributes = attrs
    , resource = AE.object ["service.name" AE..= svc]
    , resourceSchemaUrl = ""
    , instrumentationScope = AE.object []
    , scopeSchemaUrl = ""
    , droppedAttributesCount = 0
    , metricValue = mval
    , metricMetadata = AE.object []
    , exemplars = AE.Null
    , flags = 0
    , aggregationTemporality = Telemetry.ATCumulative <$ guard isCounter
    , isMonotonic = True <$ guard isCounter
    , messageSizeBytes = 0
    }
  where
    svc = if T.null cfg.name then "prometheus" else cfg.name
    -- Only TYPE counter maps to MTSum. Histogram/summary _count/_sum sub-series are
    -- cumulative-monotonic too but stay gauges (their family TYPE isn't counter), so a
    -- downstream rate() keying off aggregationTemporality treats them as instantaneous.
    isCounter = s.sampleType == Prom.Counter
    gs = Telemetry.GaugeSum (Just s.value) Nothing
    (mtype, mval) = bool (Telemetry.MTGauge, Telemetry.GaugeValue gs) (Telemetry.MTSum, Telemetry.SumValue gs) isCounter
    labelMap = AEKM.fromList [(AEK.fromText k, AE.String v) | (k, v) <- s.labels]
    -- KeyMap (<>) is left-biased, so the scraped per-sample labels (specific) must come
    -- first to win over the config's static extraLabels (general context) on key collisions.
    attrs =
      AE.Object $ labelMap <> case cfg.extraLabels of
        AE.Object o -> o
        _ -> mempty


-- | wreq Options for a scrape: hard 10s response timeout (a dead/slow endpoint must never wedge
-- a worker), no redirect following, and an optional Authorization header. Shared by the background
-- worker and the settings Test button so the two never drift on timeout or header wiring.
prometheusScrapeOpts :: Manager -> Maybe Text -> Wreq.Options
prometheusScrapeOpts mgr authHeader =
  defaults
    & Wreq.manager
    .~ Right mgr
      -- Don't follow redirects: http-client (unlike browsers) re-sends Authorization across a
      -- cross-host 3xx, so a target answering 302 -> attacker could exfiltrate the bearer token.
      & Wreq.redirects
    .~ 0
      & maybe Relude.id (\h -> header "Authorization" .~ [encodeUtf8 h]) authHeader
