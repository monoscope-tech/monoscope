{-# LANGUAGE StrictData #-}

-- processMessages uses @pure $!@ to force the (ackId, raw, span) tuple to
-- WHNF immediately, preventing thunk accumulation across forM. hlint flags
-- it as "Redundant $!" but it's load-bearing here.
{- HLINT ignore "Redundant $!" -}

module ProcessMessage (
  processMessages,
  requestEventIds,
  processSpanToEntities,
  stampHashesAtIngest,
  extractObservation,
  RequestMessage (..),
  Referer (..),
  valueToFormatStr,
  valueToFields,
  ensureUrlParams,
  ensureUrlParamsWith,
  dynSegmentLabel,
  isUrlIdLikeWith,
  classifyUrlPathWith,
  PathClassifier (..),
  mkPathClassifier,
  mkBatchPathClassifiers,
  emptyPathClassifier,
  dedupFields,
  isUrlIdLike,
  tokenIsGenerated,
  isBracedPlaceholder,
  isRoutePlaceholder,
  normalizeHttpRoute,
  routeIsAuthoritative,
  percentDecodeLenient,
  matchCanonicalPath,
  pathMatchesTemplate,
  parseCanonicalPaths,
  CanonicalPathIndex,
  classifyUrlPath,
  tokenizeUrlPath,
  urlPathFromRawUrl,
  overFreeTierQuota,
  sampleSpans,
  sampleMetrics,
  writeIsolating,
  fetchProjectCache,
  fetchIngestCaches,
)
where

import Control.Lens ((.~), (^?))
import Control.Monad.ST (ST, runST)
import Data.Aeson qualified as AE
import Data.Aeson.Extra (lodashMerge)
import Data.Aeson.Key qualified as AEK
import Data.Aeson.KeyMap qualified as AEKM
import Data.Aeson.Lens (key, _Bool, _Number, _Object, _String)
import Data.Aeson.Types qualified as AE
import Data.ByteString qualified as BS
import Data.Cache qualified as Cache
import Data.Char (digitToInt, isAlpha, isAlphaNum, isDigit, isHexDigit)
import Data.Default (def)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Sleep (Sleep)
import Data.Effectful.UUID qualified as UUID
import Data.Generics.Product.Fields (field)
import Data.HashMap.Strict qualified as HM
import Data.HashSet qualified as HashSet
import Data.HashTable.Class qualified as HTC
import Data.HashTable.ST.Cuckoo qualified as HT
import Data.List qualified as L
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (addUTCTime, zonedTimeToUTC)
import Data.Time.LocalTime (ZonedTime)
import Data.Vector qualified as V
import Deriving.Aeson qualified as DAE
import Deriving.Aeson.Stock qualified as DAE
import Effectful
import Effectful.Labeled (Labeled (..))
import Effectful.Log (Log)
import Effectful.Reader.Static qualified as Eff
import Effectful.Time (Time, currentTime)
import Models.Apis.Endpoints qualified as Endpoints
import Models.Apis.ErrorPatterns qualified as ErrorPatterns
import Models.Apis.LogQueries qualified as LogQueries
import Models.Projects.ProjectApiKeys qualified as ProjectApiKeys
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.DeterministicId qualified as DeterministicId
import Models.Telemetry.ServiceGraph qualified as ServiceGraph
import Models.Telemetry.Telemetry (Context (trace_state), OtelLogsAndSpans (..), generateSummary, hostFromRawUrl, ingestionRedactionPaths, redactJSON)
import Models.Telemetry.Telemetry qualified as Telemetry
import Network.URI (parseURI, uriAuthority, uriRegName)
import OpenTelemetry.Attributes qualified as OA
import Pkg.DeriveUtils (AesonText (..), UUIDId (..), unAesonTextMaybe)
import Pkg.IngestBudget qualified as IngestBudget
import Pkg.Metrics qualified as Metrics
import Pkg.SchemaLearning qualified as SchemaLearning
import Relude hiding (ask)
import Relude.Extra.Tuple (fmapToFst, toSnd, traverseToSnd)
import System.Clock (TimeSpec (..))
import System.Config (AuthContext (..), EnvConfig (..))
import System.Logging qualified as Log
import System.Tracing (Tracing, batchSpanAttrs, withSpan_)
import System.Types (DB)
import Text.RE.TDFA (RE, re, reRegex)
import Text.Regex.TDFA qualified as TDFA
import Utils (b64ToJson, jsonToMap, nestedJsonFromDotNotation, replaceAllFormats, toXXHash)


processMessages
  :: (DB es, Eff.Reader AuthContext :> es, IOE :> es, Labeled "timefusion" Hasql.Hasql :> es, Log :> es, Sleep :> es, Time :> es, Tracing :> es)
  => [(Text, ByteString, Maybe Text)]
  -- ^ (ack id, body, the message's @x-api-key@ attribute)
  -> HM.HashMap Text Text
  -> Eff es (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))
processMessages [] _ = pure (Right ([], []))
processMessages msgs attrs =
  withSpan_ "pubsub.process_messages" (batchSpanAttrs (length msgs) attrs) do
    appCtx <- Eff.ask @AuthContext
    (rAckIds, poison, mWrite) <- Metrics.timed Metrics.ingestDecodeHist [] do
      let decoded =
            [ (ackId, msg, apiKey, AE.eitherDecodeStrict (BS.filter (/= 0) msg))
            | (ackId, msg, apiKey) <- msgs
            ]
          rMsgs = [(ackId, msg, apiKey, m) | (ackId, msg, apiKey, Right m) <- decoded]
          poison = [(ackId, msg, toText err) | (ackId, msg, _, Left err) <- decoded]
      forM_ poison \(ackId, msg, err) ->
        Log.logAttention "Error parsing json msgs" (AE.object ["AckId" AE..= ackId, "Error" AE..= err, "OriginalMsg" AE..= decodeUtf8 @Text msg])
      if null rMsgs
        then pure ([], poison, Nothing)
        else do
          -- The body names the project, so only live projects take it: unknown, deleted and
          -- deactivated ids are dropped here rather than written as a tenant of their own.
          projects <- HM.fromList . fmapToFst (.id) <$> mapMaybeM Projects.activeProjectById (ordNub $ (\(_, _, _, m) -> UUIDId m.projectId) <$> rMsgs)
          Metrics.count Metrics.inactiveProjectDropped (length [() | (_, _, _, m) <- rMsgs, not $ HM.member (UUIDId m.projectId) projects]) []
          -- ...and only with that project's key when the message carries one, or when the project requires one.
          keyPids <- HM.fromList . V.toList <$> ProjectApiKeys.projectIdsByProjectApiKeys (V.fromList [k | (_, _, Just k, _) <- rMsgs])
          let live = [(ackId, raw, apiKey, pid, m) | (ackId, raw, apiKey, m) <- rMsgs, let pid = UUIDId m.projectId, HM.member pid projects]
              keyOf k pid = HM.lookup k keyPids == Just pid
              requiresKey pid = any (.requireBoundPubsub) (HM.lookup pid projects)
              mismatched = [pid | (_, _, Just k, pid, _) <- live, not (keyOf k pid)]
              (refused, unbound) = L.partition requiresKey [pid | (_, _, Nothing, pid, _) <- live]
              accepted = [(ackId, raw, pid, m) | (ackId, raw, apiKey, pid, m) <- live, maybe (not $ requiresKey pid) (`keyOf` pid) apiKey]
          Metrics.count Metrics.pubsubCredentialMismatch (length mismatched) []
          for_ [(False, unbound), (True, refused)] \(r, ps) -> Metrics.count Metrics.pubsubUnbound (length ps) [("refused", OA.toAttribute r)]
          unless (null mismatched && null refused)
            $ Log.logAttention "Pub/Sub messages dropped: missing or foreign API key" (AE.object ["mismatched_projects" AE..= ordNub mismatched, "unbound_refused_projects" AE..= ordNub refused])
          projectCaches <- fetchIngestCaches (ordNub [pid | (_, _, pid, _) <- accepted])

          -- Track (ackId, raw) alongside each emitted span so we can map any
          -- per-row write poison back to the source message for DLQ routing.
          let paired = [(ackId, raw, convertRequestMessageToSpan m (fromIntegral (BS.length raw)) (requestEventIds m)) | (ackId, raw, _, m) <- accepted]

          pure (map (\(a, _, _, _) -> a) rMsgs, poison, Just (projectCaches, V.fromList paired))

    case mWrite of
      Nothing -> pure $ Right (rAckIds, poison)
      Just (projectCaches, paired) -> Metrics.timed Metrics.ingestWriteHist [] do
        rows <- stampHashesAtIngest projectCaches <$> sampleSpans appCtx.ingestBudget projectCaches (V.map (\(_, _, s) -> s) paired)
        let write = Telemetry.insertAndHandOff appCtx.timefusionWrite appCtx.extractionWorker projectCaches
        writeIsolating "pubsub" (rAckIds, poison) (write rows) [(ackId, raw, write $ V.filter ((== s.id) . (.id)) rows) | (ackId, raw, s) <- V.toList paired]


-- | Write a batch with @whole@, one insert across tenants. When the store refuses it, a row of one message
-- would send every co-tenant's to the DLQ with it, so each message is written alone and only the refused
-- ones join @poison@. @acks@ covers every message of the batch, written or not.
writeIsolating :: Log :> es => Text -> ([Text], [Telemetry.PoisonMsg]) -> Eff es (Either Telemetry.WriteFailure ()) -> [(Text, ByteString, Eff es (Either Telemetry.WriteFailure ()))] -> Eff es (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))
writeIsolating label (acks, poison) whole alone =
  whole >>= \case
    Left wf | length alone > 1 && Hasql.isStatementRefusal wf -> do
      Log.logAttention "ingest: store refused the batch; writing its messages one at a time" (AE.object ["label" AE..= label, "messages" AE..= length alone, "error" AE..= show @Text wf])
      refused <- catMaybes <$> forM alone \(ackId, raw, write) -> either (Just . (ackId,raw,) . Telemetry.writeFailureSummary) (const Nothing) <$> write
      let refusedIds = HashSet.fromList [ackId | (ackId, _, _) <- refused]
      pure $ Right (filter (not . (`HashSet.member` refusedIds)) acks, poison <> refused)
    result -> pure $ result $> (acks, poison)


-- | A capped project at the hard cap of its daily budget ('IngestBudget.hardCap') by the hourly
-- meter: the OTLP edge rejects its exports outright. Sampling also checks its own counters.
overFreeTierQuota :: Projects.ProjectCache -> Bool
overFreeTierQuota cache = any ((cache.row.dailyUsage >=) . IngestBudget.hardCap) cache.dailyLimit


-- | Keep a capped project's share of the batch ("Pkg.IngestBudget") and record what it saw; records
-- of uncapped or unknown projects pass through. Records sharing a key share a verdict: a key
-- with any error in the batch is judged at the error rate, so a trace stays whole within a
-- batch (one split across batches can be judged at two rates, and the last room before
-- 'IngestBudget.hardCap' can split one). A sampled record is stamped with its weight (1/p), so
-- what it stands for can be counted back up.
sampleCapped
  :: (DB es, IOE :> es, Time :> es)
  => IngestBudget.IngestBudget
  -> (r -> Text)
  -> (r -> Bool)
  -> (r -> Text)
  -> (Double -> r -> r)
  -> HM.HashMap Projects.ProjectId Projects.ProjectCache
  -> V.Vector r
  -> Eff es (V.Vector r)
sampleCapped ingest projectOf isError keyOf stamp caches records
  | HM.null capped = pure records
  | otherwise = do
      now <- currentTime
      (judged, total) <- IngestBudget.samplingAlone ingest (HashSet.map (.unwrap) $ HM.keysSet capped) $ Projects.sampleUnderLock now (V.fromList $ HM.keys capped) \tallies ->
        let pools pid = (HM.findWithDefault def (pid, False) tallies, HM.findWithDefault def (pid, True) tallies)
            -- Keyed by the id's text, which records carry, so uncapped records cost one lookup.
            rateOf = HM.fromList [(pid.toText, (pid, IngestBudget.rates now budget cache.row.dailyUsage (pools pid))) | (pid, (cache, budget)) <- HM.toList capped]
            errorKeys = HashSet.fromList [keyOf r | r <- V.toList records, HM.member (projectOf r) rateOf, isError r]
            judge left r = case HM.lookup (projectOf r) rateOf of
              Nothing -> (left, (Just r, Nothing))
              Just (pid, (pEvents, pErrors)) ->
                let p = bool pEvents (max pEvents pErrors) (HashSet.member (keyOf r) errorKeys)
                    keep = IngestBudget.keeps p (keyOf r) && HM.findWithDefault 0 pid left > 0
                 in (bool left (HM.adjust (subtract 1) pid left) keep, (bool r (stamp (1 / p) r) (p < 1) <$ guard keep, Just ((pid, isError r), Projects.SampleCounts 1 (Sum (fromEnum keep)))))
            verdicts = snd $ mapAccumL judge (HM.mapWithKey (\pid (cache, budget) -> IngestBudget.room budget cache.row.dailyUsage (pools pid)) capped) records
            counts = HM.fromListWith (<>) (mapMaybe snd $ V.toList verdicts)
         in ((verdicts, fold counts), HM.toList counts)
      Metrics.count Metrics.freeTierSampledOut (getSum $ total.seen - total.kept) []
      pure $ V.mapMaybe fst judged
  where
    capped = HM.mapMaybe (\c -> (c,) <$> c.dailyLimit) caches


-- | 'sampleCapped' for spans and logs: a trace is kept or dropped whole, and a kept record
-- carries @monoscope.sample_weight@.
sampleSpans :: (DB es, IOE :> es, Time :> es) => IngestBudget.IngestBudget -> HM.HashMap Projects.ProjectId Projects.ProjectCache -> V.Vector Telemetry.OtelLogsAndSpans -> Eff es (V.Vector Telemetry.OtelLogsAndSpans)
sampleSpans ingest =
  sampleCapped
    ingest
    (.project_id)
    Telemetry.isErrorRecord
    (\r -> fromMaybe r.id (Telemetry.traceIdOf r))
    (\w r -> r & field @"attributes" .~ Just (AesonText $ Map.insertWith (flip lodashMerge) "monoscope" (AE.object ["sample_weight" AE..= w]) (maybeToMonoid $ unAesonTextMaybe r.attributes)))


-- | 'sampleCapped' for metrics: a series is kept or dropped whole, so no kept series has holes.
-- Points carry no weight; a series stands for itself. Metrics share the events pool with
-- non-error logs and spans.
sampleMetrics :: (DB es, IOE :> es, Time :> es) => IngestBudget.IngestBudget -> HM.HashMap Projects.ProjectId Projects.ProjectCache -> V.Vector Telemetry.MetricRecord -> Eff es (V.Vector Telemetry.MetricRecord)
sampleMetrics ingest = sampleCapped ingest (UUID.toText . (.projectId)) (const False) Telemetry.metricSeriesId (\_ r -> r)


-- | Project cache lookup, memoized in the shared cache. A capped entry expires after 5 minutes
-- rather than 30, so a customer who upgrades stops being sampled promptly on every pod.
fetchProjectCache :: (DB es, Eff.Reader AuthContext :> es, IOE :> es, Time :> es) => Projects.ProjectId -> Eff es Projects.ProjectCache
fetchProjectCache pid = do
  appCtx <- Eff.ask @AuthContext
  whenNothingM (liftIO $ Cache.lookup appCtx.projectCache pid) do
    c <- Projects.projectCacheById appCtx.config.enableFreetier pid
    c <$ liftIO (bool (Cache.insert appCtx.projectCache) (Cache.insert' appCtx.projectCache (Just $ TimeSpec 300 0)) (isJust c.dailyLimit) pid c)


-- | The caches an ingest batch converts against. Every ingest path drops a capped project's
-- slice of the batch, so the drop is counted here.
fetchIngestCaches :: (DB es, Eff.Reader AuthContext :> es, IOE :> es, Time :> es) => [Projects.ProjectId] -> Eff es (HM.HashMap Projects.ProjectId Projects.ProjectCache)
fetchIngestCaches pids = do
  caches <- HM.fromList <$> forM pids (traverseToSnd fetchProjectCache)
  caches <$ Metrics.count Metrics.freeTierBatchesDropped (length (HM.filter overFreeTierQuota caches)) []


-- | Shared HTTP-key derivation. Used by both 'processSpanToEntities' (which
-- writes 'apis.endpoints') and 'extractObservation' (which feeds the
-- schema-learning catalog) so the endpoint hash and url-path canonicalisation
-- match byte-for-byte. Drift here is the root cause of "UNKNOWN /"
-- new-endpoint notifications: when these two functions disagree on the
-- canonical path, the schema-learning anomaly's @target_hash@ never matches
-- @apis.endpoints.hash@ and the join in 'ApiChanges.getAnomaliesVM' returns
-- NULL for method/path.
data HttpKey = HttpKey
  { method :: !Text
  , host :: !Text
  , urlPath :: !Text
  -- ^ canonical path: SDK-normalised, dyn-param-rewritten, canonical-template-matched.
  , statusCode :: !Int
  , isHttpSpan :: !Bool
  , pathSource :: !PathSource
  }


-- | Where 'HttpKey.urlPath' came from, which decides whether anything downstream
-- is allowed to second-guess it.
data PathSource
  = -- | Inferred from a concrete URL by the id heuristics. A guess, and
    -- discovery may merge it into something better.
    DerivedFromUrl
  | -- | A template the framework's router matched the request against. Not a
    -- guess, so it becomes its own canonical row — see 'Endpoints.frameworkCanonicalHashes'.
    DeclaredByRouter
  deriving stock (Eq, Show)


httpKeyOf :: PathClassifier -> Telemetry.OtelLogsAndSpans -> HttpKey
httpKeyOf canonicalTemplates otelSpan =
  let !attributes = maybeToMonoid (unAesonTextMaybe otelSpan.attributes)
      !attrValue = AE.Object $ AEKM.fromMapText attributes
      !suppliedMethod = ((attrValue ^? key "http" . key "request" . key "method" . _String) <|> (attrValue ^? key "http" . key "method" . _String)) >>= guarded (not . T.null)
      !spanNameParts = maybe [] words otelSpan.name
      !namedMethod = case spanNameParts of
        verb : _ | verb `elem` (["GET", "HEAD", "POST", "PUT", "DELETE", "CONNECT", "OPTIONS", "TRACE", "PATCH", "QUERY"] :: [Text]) -> Just verb
        _ -> Nothing
      !namedPath = case spanNameParts of
        _ : path : _ | "/" `T.isPrefixOf` path -> Just path
        _ -> Nothing
      -- Express middleware and browser documentFetch can carry HTTP attributes,
      -- but their internal spans are not requests.
      -- An empty @http.route@ means the router matched nothing (Django writes
      -- one for every unrouted request), so it is absence, not a route.
      !suppliedRoute = attrValue ^? key "http" . key "route" . _String >>= guarded (not . T.null)
      !isHttpSpan = otelSpan.kind `notElem` map Just ["internal", "log"] && (isJust (suppliedMethod <|> namedMethod) || (otelSpan.kind `elem` map Just ["client", "server"] && (isJust suppliedRoute || isJust (attrValue ^? key "http" . key "response" . key "status_code") || isJust (attrValue ^? key "url" . key "path" . _String))))
      !method = T.toUpper $ fromMaybe "_OTHER" $ suppliedMethod <|> namedMethod
      !routeInferred = attrValue ^? key "monoscope" . key "endpoint" . key "route_inferred" . _Bool == Just True
      !routeAttr = normalizeHttpRoute <$> (guard (otelSpan.kind /= Just "client" && not routeInferred) *> suppliedRoute)
      !inferredRoute = guard routeInferred *> (attrValue ^? key "http" . key "route" . _String)
      !clientTemplate = normalizeHttpRoute <$> (attrValue ^? key "url" . key "template" . _String >>= guarded (not . T.null))
      -- The route we are willing to take as authority — carrying both the
      -- decision and the value, so neither can be read without the other.
      !authoritative = routeAttr >>= guarded routeIsAuthoritative
      !routePath = fromMaybe "/" $ (if otelSpan.kind == Just "client" then clientTemplate <|> inferredRoute else routeAttr <|> inferredRoute) <|> (attrValue ^? key "url" . key "path" . _String) <|> namedPath
      !statusCode =
        fromMaybe 200
          $ ( (attrValue ^? key "http" . key "response" . key "status_code" . _String >>= readMaybe @Int . toString)
                <|> (truncate <$> attrValue ^? key "http" . key "response" . key "status_code" . _Number)
            )
          >>= guarded (\c -> c >= 100 && c < 600)
      -- server.address first: it is the canonical semconv key, it is what ingest
      -- normalises every legacy host attribute onto, and it is the only one host
      -- resolution reads. The deprecated keys stay as fallbacks for rows written
      -- before the migration. Empties are skipped so an SDK span that sent no host
      -- still picks up the url-derived server.address instead of hashing on "".
      --
      -- Failing all of those, a span's own service.name, matching what ingest wrote
      -- into server.address before #631; dropping it re-keyed every endpoint of SDKs
      -- that send no host. A client span's server is remote, so never its service.
      !host =
        fromMaybe ""
          $ asum
          $ [ attrValue ^? p . _String >>= guarded (not . T.null)
            | p <- [key "server" . key "address", key "net" . key "host" . key "name", key "http" . key "host"]
            ]
          <> [guard (otelSpan.kind `notElem` map Just ["client", "log"]) *> Telemetry.spanServiceName otelSpan]
      !sdkTypeStr =
        fromMaybe "unknown"
          $ (attrValue ^? key "monoscope" . key "sdk_type" . _String)
          <|> (attrValue ^? key "apitoolkit" . key "sdk_type" . _String)
      !sdkType = fromMaybe LogQueries.SDKUnknown $ readMaybe $ toString sdkTypeStr
      !urlPath' = LogQueries.normalizeUrlPath sdkType statusCode method routePath
      !(!urlPathDyn, !_pathParamsDyn, !hasDyn) = ensureUrlParamsWith canonicalTemplates.idPrefixes urlPath'
      -- A path with its own captured params still has to be matched against the
      -- project's templates. It labels them by type (@/users/{uuid}/posts@) while
      -- discovery writes @{param}@, so without this the two spell the same route
      -- as two hashes: ingest mints the typed one, discovery merges it into the
      -- template, cleanup deletes it, and the next span mints it again — a
      -- mint/merge/delete loop, one new-endpoint notification per cycle.
      -- 'pathMatchesTemplate' treats either spelling as a wildcard, so once a
      -- template exists ingest settles on it.
      !candidate = bool urlPath' urlPathDyn hasDyn
      hashFor = Endpoints.hashEndpoint otelSpan.project_id host method
      known p = HashSet.member (hashFor p) canonicalTemplates.knownHashes
      -- An authoritative route skips the id heuristics — there is nothing left to
      -- infer, and inferring anyway would let a literal segment that merely looks
      -- generated (@\/v1\/{id}\/SHO3KOOWWN@) be collapsed out of a route the
      -- router just told us about.
      --
      -- Adopting the framework's parameter names renames every endpoint of every
      -- project already sending routes — 13 of them, 1,540 rows — and a rename is
      -- a new hash, so each would re-mint and re-notify. So the named form only
      -- wins where the project has nothing already: an existing row under either
      -- spelling keeps its hash, and only genuinely new routes arrive named.
      !urlPath = case authoritative of
        Nothing -> fromMaybe candidate $ matchCanonicalPath canonicalTemplates.templates method host candidate
        Just route
          | known route -> route
          | Just t <- matchCanonicalPath canonicalTemplates.templates method host route -> t
          | flattened <- classifyUrlPathWith canonicalTemplates.idPrefixes route, known flattened -> flattened
          | otherwise -> route
   in HttpKey{method, host, urlPath, statusCode, isHttpSpan, pathSource = bool DerivedFromUrl DeclaredByRouter (authoritative == Just urlPath)}


-- | Extract entities for hash-stamping. Returns
-- @(mkEndpoint, hashes, normalizedPath, frameworkHash)@ —
-- the endpoint is returned as a function of its row id so hash-only callers
-- ('stampHashesAtIngest') never have to conjure a placeholder UUID;
-- the normalized path (@Just@ for HTTP spans) is stamped onto the OTel and
-- Monoscope endpoint route fields; the URL path retains its original meaning.
-- Schema learning flows
-- through 'extractObservation' instead; this only does endpoint discovery.
--
-- @frameworkHash@ is set only for a /new/ endpoint whose path came from
-- @http.route@; 'frameworkCanonicalHashes' turns those into self-canonical rows.
--
-- The owning 'ProjectId' is threaded in already-parsed (the batch is grouped by project
-- upstream), so we never re-parse the untyped @otelSpan.project_id@ here — that parse used
-- to be a partial @fromJust@ that crashed the whole ingestion batch on one malformed id.
processSpanToEntities :: PathClassifier -> Projects.ProjectId -> Telemetry.OtelLogsAndSpans -> (UUID.UUID -> Maybe Endpoints.Endpoint, V.Vector Text, Maybe Text, Maybe Text)
processSpanToEntities canonicalTemplates projectId otelSpan =
  let !attributes = maybeToMonoid (unAesonTextMaybe otelSpan.attributes)
      HttpKey{method, host, urlPath, statusCode, isHttpSpan, pathSource} = httpKeyOf canonicalTemplates otelSpan

      -- Resolve service and environment from OTel resource attrs, falling back to span
      -- attributes for SDKs that put them there.
      !resourceMap = unAesonTextMaybe otelSpan.resource
      lookupAttr k = Telemetry.atMapText k resourceMap <|> Telemetry.atMapText k (Just attributes)
      !serviceName = lookupAttr "service.name"
      !environment = asum $ lookupAttr <$> ["deployment.environment.name", "deployment.environment", "service.namespace", "k8s.namespace.name"]

      -- Generate endpoint hash - this uniquely identifies an API endpoint.
      !endpointHash = Endpoints.hashEndpoint projectId.toText host method urlPath

      -- knownHashes is the same set, built once per batch. The vector scan this replaces
      -- ran per span, over a catalog that reaches 7k entries on a busy project.
      !isNewEndpoint = isHttpSpan && not (HashSet.member endpointHash canonicalTemplates.knownHashes) && statusCode /= 404 && not (otelSpan.kind == Just "client" && isThirdPartyBrowserCall (Telemetry.atMapText "page.url" (Just attributes)) host)

      endpoint dumpId =
        if not isNewEndpoint
          then Nothing
          else
            Just
              $ Endpoints.Endpoint
                { createdAt = otelSpan.timestamp
                , updatedAt = otelSpan.timestamp
                , id = UUIDId dumpId
                , projectId
                , urlPath
                , urlParams = AE.emptyObject
                , method
                , host
                , hash = endpointHash
                , outgoing = otelSpan.kind == Just "client"
                , description = ""
                , serviceName
                , environment
                }
   in -- One stamped hash per span (the endpoint hash) — field/shape hashes moved to
      -- the schema-learning catalog.
      ( endpoint
      , V.singleton endpointHash
      , if isHttpSpan then Just urlPath else Nothing
      , guard (pathSource == DeclaredByRouter && isNewEndpoint) $> endpointHash
      )


-- | A browser request to a site other than the page's own — consent banners, ad pixels, CDNs —
-- calls a third party's API, not the project's: 116 of a week's 268 "new endpoint" issues on
-- Monoscope's own RUM were cookielaw, reddit and bing hosts. Sites compare by registrable
-- domain, so an app calling its own api.* subdomain still discovers endpoints.
--
-- >>> isThirdPartyBrowserCall (Just "https://app.monoscope.tech/p/1?x=2") "cdn.cookielaw.org"
-- True
-- >>> map (isThirdPartyBrowserCall (Just "https://app.monoscope.tech/x")) ["api.monoscope.tech", "app.monoscope.tech:443", "monoscope.tech"]
-- [False,False,False]
-- >>> map (isThirdPartyBrowserCall (Just "http://shop.example.co.uk/")) ["api.example.co.uk", "other.co.uk"]
-- [False,True]
-- >>> isThirdPartyBrowserCall Nothing "cdn.cookielaw.org"
-- False
isThirdPartyBrowserCall :: Maybe Text -> Text -> Bool
isThirdPartyBrowserCall pageUrl host = maybe False ((/= site host) . site) pageHost
  where
    pageHost = toText . uriRegName <$> (uriAuthority =<< parseURI . toString =<< pageUrl)
    site h = let d = T.toLower (T.takeWhile (/= ':') h) in fromMaybe d (ServiceGraph.registrableDomain d)


-- | Stamp each record's hashes (endpoint identity + error fingerprints) before the
-- insert. The extraction worker re-derives the identical set (same pure functions,
-- same project-cache snapshot handed off with the batch) and skips its hash-merge
-- UPDATE for covered rows — on TimeFusion's merge-on-read store that UPDATE minted
-- a duplicate version of every ingested row, doubling every scan until compaction.
-- Rows whose project cache is absent pass through unstamped; the worker's UPDATE
-- path still covers them.
stampHashesAtIngest :: HM.HashMap Projects.ProjectId Projects.ProjectCache -> V.Vector Telemetry.OtelLogsAndSpans -> V.Vector Telemetry.OtelLogsAndSpans
stampHashesAtIngest caches spans = V.map stamp spans
  where
    stamp r = fromMaybe r do
      pid <- Projects.projectIdFromText r.project_id
      pjc <- HM.lookup pid caches
      let classifier = HM.lookupDefault (mkPathClassifier pjc) pid templatesByPid
          (_, spanHashes, normalizedPath, _) = processSpanToEntities classifier pid r
          HttpKey{method = canonicalMethod, host = canonicalHost, pathSource} = httpKeyOf classifier r
          errHashes = V.map ((LogQueries.errHashPrefix <>) . (.hash)) (Telemetry.getAllATErrors (V.singleton r))
          attrs = AEKM.fromMapText $ maybeToMonoid $ unAesonTextMaybe r.attributes
          originalMethod = AE.Object attrs ^? key "http" . key "request" . key "method" . _String
          hasOriginalMethod = isJust $ AE.Object attrs ^? key "http" . key "request" . key "method_original" . _String
          normalizedAttrs =
            normalizedPath
              >>= ( \path ->
                      AesonText
                        <$> jsonToMap
                          ( AE.Object attrs
                              `lodashMerge` nestedJsonFromDotNotation
                                ( [ ("monoscope.endpoint.route", AE.String path)
                                  , ("monoscope.endpoint.route_inferred", AE.Bool $ pathSource == DerivedFromUrl)
                                  , ("http.request.method", AE.String canonicalMethod)
                                  , ("http.route", AE.String path)
                                  ]
                                    <> [("server.address", AE.String canonicalHost) | not (T.null canonicalHost)]
                                    <> [("http.request.method_original", AE.String method) | Just method <- [originalMethod], method /= canonicalMethod, not hasOriginalMethod]
                                )
                          )
                  )
      pure r{hashes = Just $ spanHashes <> errHashes, attributes = normalizedAttrs <|> r.attributes}
    templatesByPid = mkBatchPathClassifiers caches spans


-- | Build a 'SchemaLearning.ObservationInput' for the schema-learning catalog.
-- Covers HTTP and non-HTTP spans uniformly; the keying tuple distinguishes
-- them. Walks @attributes ∪ resource ∪ body ∪ events@ with redaction
-- applied so PII never enters the catalog.
extractObservation
  :: PathClassifier
  -> OtelLogsAndSpans
  -> SchemaLearning.ObservationInput
extractObservation canonicalTemplates otelSpan =
  let !projectIdText = otelSpan.project_id
      !attrMap = maybeToMonoid (unAesonTextMaybe otelSpan.attributes)
      !resMap = maybeToMonoid (unAesonTextMaybe otelSpan.resource)
      !attrValue = AE.Object $ AEKM.fromMapText attrMap
      -- The shared storage boundary applies the baseline redaction policy;
      -- catalogue learning mirrors it so a secret cannot become a facet.
      !redacted = redactJSON ingestionRedactionPaths

      -- Shared HTTP-key derivation with 'processSpanToEntities'. Must stay
      -- byte-identical or the schema-learning AKEndpoint target_hash won't
      -- match apis.endpoints.hash and the notification join goes NULL → "UNKNOWN /".
      HttpKey{method, host, urlPath = canonicalPath, statusCode, isHttpSpan} = httpKeyOf canonicalTemplates otelSpan

      !service = Telemetry.atMapText "service.name" (Just resMap) <|> Telemetry.atMapText "service.name" (Just attrMap)
      !spanName = otelSpan.name
      !spanKind = otelSpan.kind

      -- HTTP spans key on the endpoint hash; everything else on service|name|kind.
      !(keyKind, keyHash) =
        if isHttpSpan
          then (SchemaLearning.HttpEndpoint, Endpoints.hashEndpoint projectIdText host method canonicalPath)
          else (SchemaLearning.SpanIdentity, toXXHash $ T.intercalate "|" (projectIdText : map (fromMaybe "") [service, spanName, spanKind]))
      !scope =
        SchemaLearning.Scope
          { SchemaLearning.service = service
          , SchemaLearning.spanName = spanName
          , SchemaLearning.kind = spanKind
          , SchemaLearning.host = guard isHttpSpan >> guarded (not . T.null) host
          , SchemaLearning.method = method <$ guard isHttpSpan
          , SchemaLearning.urlPath = canonicalPath <$ guard isHttpSpan
          , SchemaLearning.statusCodes = if isHttpSpan && statusCode > 0 then V.singleton statusCode else V.empty
          }

      -- Walk every section of the span. For HTTP we keep the legacy
      -- categorisation (header/body/etc.); for non-HTTP we tag attributes
      -- and resource bag fields with FCAttribute / FCResource.
      !bodyValue = fromMaybe AE.Null (unAesonTextMaybe otelSpan.body)
      !eventsValue = fromMaybe AE.Null (unAesonTextMaybe otelSpan.events)

      -- Top-level flat columns: level/kind/name/status_code/status_message
      -- and the severity sub-record. Emitted bare so the facet adapter
      -- doesn't prefix them with @attributes.@ / @resource.@.
      !topLevelValue =
        AE.Object
          $ AEKM.fromList
          $ catMaybes
            [ ("name",) . AE.String <$> otelSpan.name
            , ("kind",) . AE.String <$> otelSpan.kind
            , ("level",) . AE.String <$> otelSpan.level
            , ("status_code",) . AE.String <$> otelSpan.status_code
            , ("status_message",) . AE.String <$> otelSpan.status_message
            , ("severity",) . AE.toJSON <$> otelSpan.severity
            ]

      -- OTel attribute + resource bags use flat dotted keys
      -- (e.g. @{"http.request.method": "GET"}@). 'valueToFields' walks
      -- object keys as single segments and runs 'normalizeKey' on each —
      -- which matches @http.request.method@ against the @{hostname}@
      -- regex and collapses it. Nest the bag by dots first so the walker
      -- sees @http → request → method@ and normalises segment-wise.
      nestObject v = case v of
        AE.Object km ->
          nestedJsonFromDotNotation
            [(AEK.toText k, val) | (k, val) <- AEKM.toList km]
        other -> other
      -- Lazy walk thunk — only forced inside the sample gate.
      -- HTTP branch *adds* specialised sub-walks; it does not replace the
      -- common attribute/resource walk (dropping the latter on HTTP spans
      -- was the bug behind empty facets — http.request.method etc. live
      -- in the top attribute bag, not in any sub-bucket).
      walkThunk () =
        let commonWalk =
              [ tagWalk SchemaLearning.FCAttribute (valueToFields $ redacted $ nestObject attrValue)
              , tagWalk SchemaLearning.FCResource (valueToFields $ redacted $ nestObject (AE.Object $ AEKM.fromMapText resMap))
              , tagWalk SchemaLearning.FCEvent (valueToFields $ redacted eventsValue)
              , tagWalk SchemaLearning.FCTopLevel (valueToFields topLevelValue)
              ]
            orEmpty = fromMaybe AE.emptyObject
            bodyPart k = fromMaybe AE.Null $ bodyValue ^? key k
         in mconcat
              $ commonWalk
              <> if isHttpSpan
                then
                  [ tagWalk SchemaLearning.FCPathParam (valueToFields $ redacted $ orEmpty $ attrValue ^? key "http" . key "request" . key "path_params")
                  , tagWalk SchemaLearning.FCQueryParam (valueToFields $ redacted $ orEmpty $ attrValue ^? key "http" . key "request" . key "query_params")
                  , tagWalk SchemaLearning.FCRequestHeader (valueToFields $ redacted $ orEmpty $ extractHeadersV "http.request.headers" attrValue)
                  , tagWalk SchemaLearning.FCResponseHeader (valueToFields $ redacted $ orEmpty $ extractHeadersV "http.response.headers" attrValue)
                  , tagWalk SchemaLearning.FCRequestBody (valueToFields $ redacted $ bodyPart "request_body")
                  , tagWalk SchemaLearning.FCResponseBody (valueToFields $ redacted $ bodyPart "response_body")
                  ]
                else [tagWalk SchemaLearning.FCRequestBody (valueToFields $ redacted bodyValue)]
   in SchemaLearning.ObservationInput{keyKind, keyHash, scope, walk = walkThunk, timestamp = otelSpan.timestamp}
  where
    extractHeadersV :: Text -> AE.Value -> Maybe AE.Value
    extractHeadersV prefix obj = do
      keyMap <- obj ^? _Object
      let headerPairs = mapMaybe (\(k, v) -> (,v) . AEK.fromText <$> T.stripPrefix (prefix <> ".") (AEK.toText k)) (AEKM.toList keyMap)
      AE.Object . AEKM.fromList <$> guarded (not . null) headerPairs

    -- Pair each value with its format hint and tag the whole walk with a
    -- field category. Format hint computation here is what costs us the
    -- regex sweep — only invoked on the slow-path full walk.
    tagWalk
      :: SchemaLearning.FieldCategoryEnum
      -> V.Vector (Text, V.Vector AE.Value)
      -> [(Text, V.Vector (AE.Value, Maybe Text), SchemaLearning.FieldCategoryEnum)]
    tagWalk cat fields0 = [(path, V.map (toSnd \case AE.String s -> valueToFormatStr s; _ -> Nothing) vs, cat) | (path, vs) <- V.toList fields0]


convertRequestMessageToSpan :: RequestMessage -> Int64 -> (UUID.UUID, Text) -> Telemetry.OtelLogsAndSpans
convertRequestMessageToSpan rm msgSize (spanId, trId) =
  let
    !parentId = rm.parentId >>= guarded (not . T.null) . UUID.toText

    otelSpan =
      Telemetry.OtelLogsAndSpans
        { id = UUID.toText spanId
        , project_id = UUID.toText rm.projectId
        , timestamp = zonedTimeToUTC rm.timestamp
        , parent_id = parentId
        , context = Just $ Telemetry.Context{trace_id = Just trId, span_id = Just $ UUID.toText spanId, trace_state = Nothing, trace_flags = Nothing, is_remote = Nothing}
        , name = Just "monoscope.http"
        , start_time = zonedTimeToUTC rm.timestamp
        , end_time = Just $ addUTCTime (realToFrac (fromIntegral rm.duration / 1000000000)) (zonedTimeToUTC rm.timestamp)
        , kind = Just $ bool "server" "client" $ T.isSuffixOf "Outgoing" $ show rm.sdkType
        , level = Nothing
        , body = Just $ AesonText $ AE.object ["request_body" AE..= b64ToJson rm.requestBody, "response_body" AE..= b64ToJson rm.responseBody]
        , severity = Nothing
        , status_message = Just $ bool "OK" "Error" (rm.statusCode >= 400)
        , status_code = Just $ show rm.statusCode
        , hashes = Just []
        , observed_timestamp = Just $ zonedTimeToUTC rm.timestamp
        , attributes = fmap AesonText $ jsonToMap $ createSpanAttributes rm
        , events = Just $ AesonText $ AE.Array V.empty
        , links = Just ""
        , resource =
            fmap AesonText
              $ jsonToMap
              $ nestedJsonFromDotNotation
                [ ("service.name", AE.String $ fromMaybe "unknown" rm.host)
                , ("service.version", AE.String $ fromMaybe "" rm.serviceVersion)
                , ("telemetry.sdk.language", AE.String "apitoolkit")
                , ("telemetry.sdk.name", AE.String $ show rm.sdkType)
                ]
        , duration = Just $ fromIntegral rm.duration
        , summary = V.empty -- Will be populated below
        , date = zonedTimeToUTC rm.timestamp
        , errors = Nothing
        , message_size_bytes = msgSize
        }
   in
    otelSpan{summary = generateSummary otelSpan}


createSpanAttributes :: RequestMessage -> AE.Value
createSpanAttributes rm =
  nestedJsonFromDotNotation
    ( [ ("net.host.name", AE.String $ fromMaybe "" rm.host)
      , ("server.address", AE.String serverAddress)
      , ("http.method", AE.String rm.method)
      , ("http.request.method", AE.String rm.method)
      , ("http.request.path_params", rm.pathParams)
      , ("http.request.query_params", rm.queryParams)
      , ("http.request.path", AE.String rawPath)
      , ("http.response.status_code", AE.Number $ fromIntegral rm.statusCode)
      , ("http.status_code", AE.Number $ fromIntegral rm.statusCode)
      , ("http.url", AE.String rm.rawUrl)
      , ("url.path", AE.String rawPath)
      , ("url.full", AE.String rm.rawUrl)
      , ("monoscope.msg_id", AE.String $ maybe "" UUID.toText rm.msgId)
      , ("monoscope.parent_id", AE.String $ maybe "" UUID.toText rm.parentId)
      , ("monoscope.sdk_type", AE.String $ show rm.sdkType)
      , ("monoscope.errors", AE.String $ maybe "[]" (decodeUtf8 . AE.encode) rm.errors)
      ]
        <> [("http.route", AE.String route) | Just route <- [rm.urlPath], routeIsAuthoritative (normalizeHttpRoute route)]
    )
    `lodashMerge` refererObj
    `lodashMerge` headersObj
    `lodashMerge` tagsObj
  where
    -- Stable semconv name for what the SDK sends as host (net.host.name is deprecated).
    -- Host resolution reads that column and nothing else, so it is populated here rather
    -- than reconstructed at query time; rawUrl keeps hostless spans attributable.
    serverAddress = fromMaybe (hostFromRawUrl rm.rawUrl) (rm.host >>= guarded (not . T.null))
    rawPath = urlPathFromRawUrl rm.rawUrl

    tagsObj = maybe (AE.object []) (\tags -> nestedJsonFromDotNotation [("monoscope.tags", AE.Array $ V.fromList $ map AE.String tags)]) rm.tags

    refererObj = maybe (AE.object []) (\r -> nestedJsonFromDotNotation [("http.request.headers.referer", AE.String $ case r of Referer t -> t; Referers ts -> T.intercalate "," ts)]) rm.referer

    headersObj =
      let extractHeaders prefix = maybe (AE.object []) (nestedJsonFromDotNotation . map (first ((prefix <>) . AEK.toText)) . AEKM.toList) . (^? _Object)
       in extractHeaders "http.request.headers." rm.requestHeaders `lodashMerge` extractHeaders "http.response.headers." rm.responseHeaders


-- | The path of an absolute or relative URL, without query or fragment; empty means @/@.
--
-- >>> map urlPathFromRawUrl ["https://api.x/orders/42?expand=true", "https://api.x", "/a/b#frag", ""]
-- ["/orders/42","/","/a/b","/"]
urlPathFromRawUrl :: Text -> Text
urlPathFromRawUrl url = fromMaybe "/" $ guarded (not . T.null) $ T.takeWhile (\c -> c /= '?' && c /= '#') path
  where
    path = case T.breakOn "://" url of
      (_, rest) | not (T.null rest) -> T.dropWhile (/= '/') (T.drop 3 rest)
      _ -> url


-- $setup
-- >>> import Relude
-- >>> import Data.Vector qualified as V
-- >>> import Data.Aeson.QQ (aesonQQ)
-- >>> import Data.Aeson
-- >>> import Data.Aeson qualified as AE
-- >>> import Utils (replaceAllFormats)
-- >>> :set -XOverloadedStrings
-- >>> :set -XQuasiQuotes


-- | RequestMessage represents a message for a single request pulled from pubsub.
data RequestMessage = RequestMessage
  { duration :: Int -- in nanoseconds
  , host :: Maybe Text
  , method :: Text
  , pathParams :: AE.Value --- key value map of the params to their values in the original urlpath.
  , projectId :: UUID.UUID
  , protoMajor :: Int
  , protoMinor :: Int
  , queryParams :: AE.Value -- key value map of a key to a list of text values map[string][]string
  , rawUrl :: Text -- raw request uri: path?query combination
  , referer :: Maybe Referer
  , requestBody :: Text
  , requestHeaders :: AE.Value -- key value map of a key to a list of text values map[string][]string
  , responseBody :: Text
  , responseHeaders :: AE.Value -- key value map of a key to a list of text values map[string][]string
  , sdkType :: LogQueries.SDKTypes -- convension should be <language>-<router library> eg: go-gin, go-builtin, js-express
  , statusCode :: Int
  , urlPath :: Maybe Text -- became Maybe to support express, which sometimes doesn't send urlPath for root.
  , timestamp :: ZonedTime
  , msgId :: Maybe UUID.UUID -- This becomes the span id.
  , parentId :: Maybe UUID.UUID
  , serviceVersion :: Maybe Text -- allow users track deployments and versions (tags, commits, etc)
  , errors :: Maybe [LogQueries.ATError]
  , tags :: Maybe [Text]
  }
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake RequestMessage


-- | Stable IDs for the legacy SDK event path. Pub/Sub and DLQ retries decode
-- the same semantic request and therefore derive the same IDs. Prefer the
-- SDK's event id when present, so retry-time enrichment drift cannot re-id the
-- event. Older SDK payloads without it fall back to the full semantic request;
-- consequently two byte-distinct deliveries that decode to exactly the same
-- request (including project and timestamp) are intentionally indistinguishable.
-- Canonical JSON makes object-key order irrelevant; separate namespaces prevent
-- a trace ID from aliasing its span ID for the same request.
requestEventIds :: RequestMessage -> (UUID.UUID, Text)
requestEventIds request =
  ( DeterministicId.eventUuid DeterministicId.LegacyRequestSpanId identityValue
  , UUID.toText $ DeterministicId.eventUuid DeterministicId.LegacyRequestTraceId identityValue
  )
  where
    identityValue =
      maybe (AE.toJSON request) (\msgId -> AE.object ["project_id" AE..= request.projectId, "msg_id" AE..= msgId]) request.msgId


-- | The SDK's referer: a bare string or an array of strings, untagged on the wire.
--
-- >>> (AE.decode "\"https://a\"" :: Maybe Referer, AE.decode "[\"a\",\"b\"]" :: Maybe Referer, AE.decode "1" :: Maybe Referer)
-- (Just (Referer "https://a"),Just (Referers ["a","b"]),Nothing)
-- >>> AE.encode ([Referer "a", Referers ["a", "b"]] :: [Referer])
-- "[\"a\",[\"a\",\"b\"]]"
data Referer = Referer Text | Referers [Text]
  deriving stock (Generic, Show)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.CustomJSON '[DAE.SumUntaggedValue] Referer


-- | Paths to every primitive value in a JSON value, with the values found at each
-- (@{"menu":[{"id":1}]}@ gives @.menu[*].id@).
--
-- Redaction happens at the shared storage boundary in
-- 'Telemetry.insertAndHandOff', before this projection produces searchable fields.
-- Keeping this pure projection policy-free prevents a raw value reaching a derived
-- field through one ingestion transport but not another.
valueToFields :: AE.Value -> V.Vector (Text, V.Vector AE.Value)
valueToFields value = dedupFields $ removeBlacklistedFields $ V.fromList $ valueToFields' value "" []
  where
    valueToFields' :: AE.Value -> Text -> [(Text, AE.Value)] -> [(Text, AE.Value)]
    valueToFields' (AE.Object v) !prefix !acc =
      HM.foldlWithKey' folder acc (AEKM.toHashMapText v)
      where
        folder !akkL k val =
          let !newPrefix = if T.null prefix then normalizeKey k else prefix <> "." <> normalizeKey k
           in valueToFields' val newPrefix akkL
    valueToFields' (AE.Array v) !prefix !acc =
      V.foldl' folder acc v
      where
        folder !akkL val = valueToFields' val (prefix <> "[*]") akkL
    valueToFields' v !prefix !acc = (prefix, v) : acc

    normalizeKey :: Text -> Text
    normalizeKey k =
      let formatted = replaceAllFormats k
       in if formatted == k
            then fromMaybe k (valueToFormatStr k)
            else formatted


-- | Merge all fields in the vector of tuples by the first item in the tuple.
--
-- >>> dedupFields (V.fromList [(".menu[*]", AE.String "xyz"),(".menu[*]", AE.String "abc")])
-- [(".menu[*]",[String "abc",String "xyz"])]
--
-- >>> dedupFields (V.fromList [(".menu.[*]", AE.String "xyz"),(".menu.[*]", AE.String "abc"),(".menu.[*]", AE.Number 123)])
-- [(".menu.[*]",[Number 123.0,String "abc",String "xyz"])]
--
-- >>> dedupFields (V.fromList [(".menu.[*].a", AE.String "xyz"),(".menu.[*].b", AE.String "abc"),(".menu.[*].a", AE.Number 123)])
-- [(".menu.[*].b",[String "abc"]),(".menu.[*].a",[Number 123.0,String "xyz"])]
dedupFields :: V.Vector (Text, AE.Value) -> V.Vector (Text, V.Vector AE.Value)
dedupFields fields = runST $ do
  hashTable <- HT.newSized (V.length fields) :: ST s (HT.HashTable s Text [AE.Value])
  forM_ fields $ \(k, v) -> do
    existing <- HT.lookup hashTable k
    HT.insert hashTable k (v : fromMaybe [] existing)
  pairs <- HTC.toList hashTable
  pure $! V.fromList [(k, V.fromList vs) | (k, vs) <- pairs]


-- | Redact values under credential-looking keys.
--
-- >>> removeBlacklistedFields [(".menu.password",String "xyz"),(".authorization",String "abc")]
-- [(".menu.password",String "[REDACTED]"),(".authorization",String "[REDACTED]")]
--
-- >>> removeBlacklistedFields [(".menu.password",Null),(".regular",String "abc")]
-- [(".menu.password",String "[REDACTED]"),(".regular",String "abc")]
removeBlacklistedFields :: V.Vector (Text, AE.Value) -> V.Vector (Text, AE.Value)
removeBlacklistedFields = V.map \(k, val) ->
  (k, bool val (AE.String "[REDACTED]") $ any (`T.isSuffixOf` T.toLower k) ["password", "authorization", "cookie"])


-- | Format patterns for 'valueToFormatStr'. Order matters: more specific patterns first.
commonFormatPatterns :: [(RE, Text)]
commonFormatPatterns =
  [ -- UUIDs and hashes (most specific hex patterns first)
    ([re|^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$|], "{uuid}")
  , ([re|^[0-9a-fA-F]{24}$|], "{uuid}") -- Keep as uuid for backward compatibility
  , ([re|^[a-fA-F0-9]{64}$|], "{sha256}")
  , ([re|^[a-fA-F0-9]{40}$|], "{sha1}")
  , ([re|^[a-fA-F0-9]{32}$|], "{md5}")
  , -- Financial (moved up before hex_id to catch credit cards first)
    ([re|^4[0-9]{15}$|], "{credit_card}") -- Visa 16 digits
  , ([re|^4[0-9]{12}$|], "{credit_card}") -- Visa 13 digits
  , ([re|^5[1-5][0-9]{14}$|], "{credit_card}") -- Mastercard
  , ([re|^3[47][0-9]{13}$|], "{credit_card}") -- Amex
  , ([re|^[0-9A-Fa-f]{14,20}$|], "{hex_id}") -- Match hex-like IDs that aren't UUIDs
  -- Authentication & encoding
  , ([re|^eyJ[A-Za-z0-9_-]+\.[A-Za-z0-9_-]+\.[A-Za-z0-9_-]+$|], "{jwt}")
  , -- IBAN (moved before base64)
    ([re|^[A-Z]{2}[0-9]{2}[A-Za-z0-9]{4}[0-9]{7}[A-Za-z0-9]{0,16}$|], "{iban}")
  , ([re|^[A-Za-z0-9+/]{20,}={0,2}$|], "{base64}")
  , -- Date patterns (before file paths to avoid conflicts)
    ([re|^(Mon|Tue|Wed|Thu|Fri|Sat|Sun), [0-9]{1,2} (Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec) [0-9]{4} [0-9]{2}:[0-9]{2}:[0-9]{2} [+\-][0-9]{4}$|], "{rfc2822}")
  , ([re|^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}(\.[0-9]+)?(Z|[+\-][0-9]{2}:[0-9]{2})?$|], "{YYYY-MM-DDThh:mm:ss.sTZD}") -- ISO 8601
  , ([re|^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$|], "{YYYY-MM-DD HH:MM:SS}") -- MySQL datetime
  , ([re|^[0-9]{2}/[0-9]{2}/[0-9]{4} [0-9]{2}:[0-9]{2}:[0-9]{2}$|], "{MM/DD/YYYY HH:MM:SS}") -- US datetime
  , ([re|^[0-9]{2}-[0-9]{2}-[0-9]{4} [0-9]{2}:[0-9]{2}:[0-9]{2}$|], "{MM-DD-YYYY HH:MM:SS}")
  , ([re|^[0-9]{2}\.[0-9]{2}\.[0-9]{4} [0-9]{2}:[0-9]{2}:[0-9]{2}$|], "{DD.MM.YYYY HH:MM:SS}") -- European datetime
  , ([re|^[0-9]{4}/[0-9]{2}/[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$|], "{YYYY/MM/DD HH:MM:SS}") -- Japanese datetime
  , ([re|^(0[1-9]|[12][0-9]|3[01])[/](0[1-9]|1[012])[/](19|20)[0-9][0-9]$|], "{dd/mm/yyyy}") -- European date
  , ([re|^(0[1-9]|[12][0-9]|3[01])-(0[1-9]|1[012])-(19|20)[0-9][0-9]$|], "{dd-mm-yyyy}")
  , ([re|^(0[1-9]|[12][0-9]|3[01])\.(0[1-9]|1[012])\.(19|20)[0-9][0-9]$|], "{dd.mm.yyyy}")
  , ([re|^(0[1-9]|1[012])[/](0[1-9]|[12][0-9]|3[01])[/](19|20)[0-9][0-9]$|], "{mm/dd/yyyy}") -- US date
  , ([re|^(0[1-9]|1[012])-(0[1-9]|[12][0-9]|3[01])-(19|20)[0-9][0-9]$|], "{mm-dd-yyyy}")
  , ([re|^(0[1-9]|1[012])\.(0[1-9]|[12][0-9]|3[01])\.(19|20)[0-9][0-9]$|], "{mm.dd.yyyy}")
  , ([re|^[0-9]{4}-[0-9]{2}-[0-9]{2}$|], "{YYYY-MM-DD}") -- ISO date
  , ([re|^[0-9]{4}/[0-9]{2}/[0-9]{2}$|], "{YYYY/MM/DD}") -- Japanese date
  , ([re|^[0-9]{8}$|], "{YYYYMMDD}") -- Compact date
  , ([re|^(Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec) [0-9]{1,2}, [0-9]{4}$|], "{Mon DD, YYYY}") -- Long month
  , ([re|^[0-9]{1,2}-(Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec)-[0-9]{4}$|], "{DD-Mon-YYYY}") -- Oracle date
  -- Time patterns
  , ([re|^[0-9]{2}:[0-9]{2}:[0-9]{2}\.[0-9]{3}$|], "{HH:MM:SS.mmm}") -- Time with milliseconds
  , ([re|^[0-9]{2}:[0-9]{2}:[0-9]{2}$|], "{HH:MM:SS}") -- Time only
  , ([re|^[0-9]{1,2}:[0-9]{2} (AM|PM|am|pm)$|], "{H:MM AM/PM}") -- 12-hour time
  -- Personal identifiers
  , ([re|^[0-9]{3}-[0-9]{2}-[0-9]{4}$|], "{ssn}")
  , ([re|^\+1 \([0-9]{3}\) [0-9]{3}-[0-9]{4}$|], "{phone}")
  , -- Network patterns
    ([re|^((25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)\.){3}(25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)/([0-9]|[12][0-9]|3[0-2])$|], "{cidr}")
  , ([re|^((25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)\.){3}(25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)$|], "{ipv4}")
  , ([re|^[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\.[A-Za-z]{2,}$|], "{email}")
  , ([re|^https?://[^\s]+$|], "{url}")
  , ([re|^([0-9A-Fa-f]{1,4}:){7}[0-9A-Fa-f]{1,4}$|], "{ipv6}")
  , ([re|^([0-9A-Fa-f]{2}[:-]){5}[0-9A-Fa-f]{2}$|], "{mac}")
  , ([re|^:[0-9]{1,5}$|], "{port}")
  , ([re|^[A-Za-z0-9][A-Za-z0-9.-]*\.[A-Za-z]{2,}$|], "{hostname}")
  , -- File paths (after dates to avoid conflicts)
    ([re|^[A-Za-z]:\\\\.*$|], "{file_path}") -- Windows path with double backslash
  , ([re|^[A-Za-z]:\\.*$|], "{file_path}") -- Windows path with single backslash
  , ([re|^/[A-Za-z0-9._/-]+$|], "{file_path}") -- Unix path
  , -- Timestamps
    ([re|^1[0-9]{12}$|], "{epoch_ms}")
  , ([re|^1[0-9]{9}$|], "{epoch_s}")
  , -- Process/thread identifiers
    ([re|^pid[:=]?[0-9]+$|], "{pid}")
  , ([re|^tid[:=]?[0-9]+$|], "{tid}")
  , ([re|^Thread-[0-9]+$|], "{thread}")
  , ([re|^session_[A-Za-z0-9\-]{8,}$|], "{session_id}")
  , -- Numbers (last, as they're most general)
    ([re|^[1-5][0-9]{2}$|], "{http_status}")
  , ([re|^0x[0-9A-Fa-f]+$|], "{hex}")
  , ([re|^[+-]?[0-9]+\.[0-9]+$|], "{float}")
  , ([re|^[0-9]+$|], "{integer}")
  ]


-- | The generic mask for a value's format (@{uuid}@, @{YYYY-MM-DD}@, …), if any.
--
-- >>> map valueToFormatStr ["22/02/2022", "20-02-2022", "22.02.2022", "2023-10-14", "2023/10/14", "20231014"]
-- [Just "{dd/mm/yyyy}",Just "{dd-mm-yyyy}",Just "{dd.mm.yyyy}",Just "{YYYY-MM-DD}",Just "{YYYY/MM/DD}",Just "{YYYYMMDD}"]
-- >>> map valueToFormatStr ["Oct 14, 2023", "14-Oct-2023", "2023-10-14T10:29:38.64522Z", "2023-10-14 10:29:38"]
-- [Just "{Mon DD, YYYY}",Just "{DD-Mon-YYYY}",Just "{YYYY-MM-DDThh:mm:ss.sTZD}",Just "{YYYY-MM-DD HH:MM:SS}"]
-- >>> map valueToFormatStr ["15:30:45", "15:30:45.123", "3:30 PM", "Mon, 14 Oct 2023 10:30:00 +0000"]
-- [Just "{HH:MM:SS}",Just "{HH:MM:SS.mmm}",Just "{H:MM AM/PM}",Just "{rfc2822}"]
-- >>> map valueToFormatStr ["c73bcdcc-2669-4bf6-81d3-e4ae73fb11fd", "507f1f77bcf86cd799439011", "00000000-0000-0000-0000-000000000000", "FFFFFFFF-FFFF-FFFF-FFFF-FFFFFFFFFFFF", "g073bcdcc-2669-4bf6-81d3-e4ae73fb11fd"]
-- [Just "{uuid}",Just "{uuid}",Just "{uuid}",Just "{uuid}",Nothing]
-- >>> map valueToFormatStr ["e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855", "356a192b7913b04c54574d18c28d46e6395428ab", "5d41402abc4b2a76b9719d911017c592"]
-- [Just "{sha256}",Just "{sha1}",Just "{md5}"]
-- >>> map valueToFormatStr ["123", "200", "404", "500", "999", "0", "-42", "+123", "123.456", "-3.14159", "+1.23", "0xDEADBEEF"]
-- [Just "{http_status}",Just "{http_status}",Just "{http_status}",Just "{http_status}",Just "{integer}",Just "{integer}",Nothing,Nothing,Just "{float}",Just "{float}",Just "{float}",Just "{hex}"]
-- >>> map valueToFormatStr ["1634567890", "1634567890123", "2234567890", "1e10", "NaN", "Infinity"]
-- [Just "{epoch_s}",Just "{epoch_ms}",Just "{integer}",Nothing,Nothing,Nothing]
-- >>> map valueToFormatStr ["192.168.1.1", "0.0.0.0", "255.255.255.255", "256.1.1.1", "1.1.1.1.1", "192.168.1.0/24", "192.168.0.1/33", "2001:0db8:85a3:0000:0000:8a2e:0370:7334", "::1", "00:1B:44:11:3A:B7"]
-- [Just "{ipv4}",Just "{ipv4}",Just "{ipv4}",Nothing,Nothing,Just "{cidr}",Nothing,Just "{ipv6}",Nothing,Just "{mac}"]
-- >>> map valueToFormatStr [":8080", "user+tag@example.com", "@example.com", "https://example.com", "http://localhost:3000", "api.example.com"]
-- [Just "{port}",Just "{email}",Nothing,Just "{url}",Nothing,Just "{hostname}"]
-- >>> map valueToFormatStr ["eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9.eyJzdWIiOiIxMjM0NTY3ODkwIiwibmFtZSI6IkpvaG4gRG9lIiwiaWF0IjoxNTE2MjM5MDIyfQ.SflKxwRJSMeKKF2QT4fwpMeJf36POk6yJV_adQssw5c", "dGVzdCBiYXNlNjQgZW5jb2Rpbmc="]
-- [Just "{jwt}",Just "{base64}"]
-- >>> map valueToFormatStr ["/usr/local/bin/script.sh", "C:\\Program Files\\test.exe", "/path with spaces/", "pid:12345", "tid:67890", "Thread-42", "session_abc123def456"]
-- [Just "{file_path}",Just "{file_path}",Nothing,Just "{pid}",Just "{tid}",Just "{thread}",Just "{session_id}"]
-- >>> map valueToFormatStr ["4111111111111111", "1111111111111111", "GB82WEST12345698765432", "123-45-6789", "+1 (555) 123-4567", "plain text", ""]
-- [Just "{credit_card}",Just "{hex_id}",Just "{iban}",Just "{ssn}",Just "{phone}",Nothing,Nothing]
-- >>> map valueToFormatStr ["00/00/0000", "32/13/2023", "29/02/2020", "12345678"]
-- [Nothing,Nothing,Just "{dd/mm/yyyy}",Just "{YYYYMMDD}"]
valueToFormatStr :: Text -> Maybe Text
valueToFormatStr val = snd <$> find (\(regex, _) -> TDFA.matchTest (reRegex regex) chars) commonFormatPatterns
  where
    -- Share the input across patterns instead of unpacking Text for every match.
    chars = toString val


-- | Detect dynamic URL segments and replace them with named parameters.
--
-- >>> let (url, _, hasDyn) = ensureUrlParams "/users/550e8400-e29b-41d4-a716-446655440000/posts" in (url, hasDyn)
-- ("/users/{uuid}/posts",True)
--
-- >>> let (url, _, hasDyn) = ensureUrlParams "/api/v1/items" in (url, hasDyn)
-- ("/api/v1/items",False)
--
-- >>> let (url, _, hasDyn) = ensureUrlParams "/users/12345/orders/67890" in (url, hasDyn)
-- ("/users/{number}/orders/{number_1}",True)
--
-- >>> let (url, _, hasDyn) = ensureUrlParams "/events/2023-01-15/report" in (url, hasDyn)
-- ("/events/{date}/report",True)
--
-- >>> let (url, _, hasDyn) = ensureUrlParams "" in (url, hasDyn)
-- ("",False)
--
-- Segments that are already a template (@{uuid}@, @{param}@) pass through
-- verbatim, which is what makes the function idempotent: re-running it over a
-- stored template — as the discovery job does on every pass — must not relabel
-- or re-suffix anything.
--
-- >>> let (url, _, hasDyn) = ensureUrlParams "/users/{uuid}/posts" in (url, hasDyn)
-- ("/users/{uuid}/posts",True)
--
-- >>> let (url, _, _) = ensureUrlParams "/users/12345/orders/67890" in ensureUrlParams url
-- ("/users/{number}/orders/{number_1}",Object (fromList []),True)
ensureUrlParams :: Text -> (Text, AE.Value, Bool)
ensureUrlParams = ensureUrlParamsWith []


-- | 'ensureUrlParams' with the project's learned id prefixes in scope.
ensureUrlParamsWith :: [Text] -> Text -> (Text, AE.Value, Bool)
ensureUrlParamsWith _ "" = ("", AE.object [], False)
ensureUrlParamsWith learned url = (T.intercalate "/" segs, pathParams, any isBracedPlaceholder segs)
  where
    (segsR, prsR) = foldl' step ([], []) (T.splitOn "/" url)
    step (sAcc, pAcc) x
      | isBracedPlaceholder x = (x : sAcc, pAcc)
      | otherwise = case dynSegmentLabelWith learned x of
          Nothing -> (x : sAcc, pAcc)
          Just lbl -> let s = newSegment sAcc lbl in (s : sAcc, (s, x) : pAcc)
    segs = reverse segsR
    -- Built from the replaced segments only. Zipping the rendered @{…}@ segments
    -- against the captured values would misalign the moment a path carried a
    -- pass-through placeholder, silently naming a param after its neighbour.
    pathParams = AE.object [AEK.fromText (T.dropEnd 1 $ T.drop 1 k) AE..= v | (k, v) <- reverse prsR]
    -- Render a @{label}@ segment, suffixing @_n@ when the label already occurs.
    newSegment sAcc lbl =
      let pfx = "{" <> lbl
          pos = length $ filter (T.isPrefixOf pfx) sAcc
       in if pos > 0 then pfx <> "_" <> show pos <> "}" else pfx <> "}"


-- | Is this segment already a rendered template segment, e.g. @{uuid}@?
--
-- >>> map isBracedPlaceholder ["{uuid}", "{param}", "{}", "users", "{unclosed"]
-- [True,True,False,False,False]
isBracedPlaceholder :: Text -> Bool
isBracedPlaceholder t = T.length t > 2 && T.isPrefixOf "{" t && T.isSuffixOf "}" t


-- | Rewrite a framework's @http.route@ into the template form the rest of this
-- module speaks: leading slash, no regex anchors, one @{name}@ per parameter.
--
-- @http.route@ is the only place a template arrives as /fact/ rather than
-- inference — the router matched the request against it. We were already
-- preferring it over @url.path@ and then feeding it, unparsed, to machinery that
-- expects a URL. Every framework spells a route differently, so what reached the
-- product was the framework's own syntax. On prod that is 1,540 endpoints
-- carrying @:name@ across 13 projects, 673 ending in a regex @$@, and 162
-- truncated mid-pattern — Django's @(?P\<pk\>[^\/.]+)@ contains a @?@, and
-- 'LogQueries.normalizeUrlPath' strips a URL's query string at the first one:
--
-- >>> normalizeHttpRoute "api/v1/wallets/(?P<pk>[^/.]+)/initiate_bank_transfer/$"
-- "/api/v1/wallets/{pk}/initiate_bank_transfer/"
--
-- >>> normalizeHttpRoute "^api/v1/exchange_rates/get_exchange_rate/$"
-- "/api/v1/exchange_rates/get_exchange_rate/"
--
-- The named-group rewrite runs before any @\/@ split on purpose: the character
-- class @[^\/.]@ contains a slash, so splitting first shreds the pattern — which
-- is how @api\/v1\/wallets\/(@ came to be an endpoint.
--
-- Every other router syntax we see, normalising to the same shape:
--
-- >>> map normalizeHttpRoute ["/v1/rates/:id/history", "/users/:userId?", "/a/{id}/b"]
-- ["/v1/rates/{id}/history","/users/{userId}","/a/{id}/b"]
--
-- >>> map normalizeHttpRoute ["/o/{id:int}/x", "/l/{user?}", "/g/{rest...}", "/n/{*slug}"]
-- ["/o/{id}/x","/l/{user}","/g/{rest}","/n/{slug}"]
--
-- >>> map normalizeHttpRoute ["/f/<int:page>", "/f/<name>", "/f/<path:sub>"]
-- ["/f/{page}","/f/{name}","/f/{sub}"]
--
-- A concrete path is left alone. Older SDKs supplied a concrete @http.route@;
-- it carries no template, so the id heuristics still get their turn at it:
--
-- >>> map normalizeHttpRoute ["/users/123/posts", "/ns:resource:123", ""]
-- ["/users/123/posts","/ns:resource:123",""]
--
-- Only a whole segment counts as a parameter, so a colon inside one is data:
-- @ns:resource@ above is an id, not a route named @resource@.
--
-- No @?@ survives, which is what lets the result keep flowing through
-- 'LogQueries.normalizeUrlPath' (whose query-strip would otherwise truncate it)
-- without that function having to learn the difference:
--
-- >>> T.any (== '?') $ normalizeHttpRoute "api/(?P<a>[^/.]+)/x/{b?}/:c?"
-- False
normalizeHttpRoute :: Text -> Text
normalizeHttpRoute route
  | T.null route = route
  | otherwise = leadingSlash $ T.intercalate "/" $ map routeSegment $ T.splitOn "/" anchorless
  where
    anchorless = T.dropWhileEnd (== '$') $ T.dropWhile (== '^') $ namedGroups route
    leadingSlash p = if T.isPrefixOf "/" p then p else "/" <> p
    -- Django writes its parameters as Python named capture groups.
    namedGroups t = case T.breakOn "(?P<" t of
      (before, rest)
        | T.null rest -> before
        | (name, rest') <- T.breakOn ">" (T.drop 4 rest)
        , (_, rest'') <- T.breakOn ")" (T.drop 1 rest')
        , not (T.null rest')
        , not (T.null rest'') ->
            before <> "{" <> name <> "}" <> namedGroups (T.drop 1 rest'')
        -- Unbalanced: hand the rest back verbatim rather than invent a parameter.
        | otherwise -> t
    routeSegment s = case T.uncons s of
      -- Express, Gin, Rails, Fastify.
      Just (':', name) | isIdentifier (T.dropWhileEnd (== '?') name) -> brace name
      -- Flask/Werkzeug, optionally with a converter (@\<int:page\>@).
      Just ('<', _) | T.isSuffixOf ">" s, T.length s > 2 -> brace $ snd $ T.breakOnEnd ":" $ T.init $ T.drop 1 s
      -- ASP.NET, Laravel, Spring, Go 1.22 — already braced, but decorated.
      Just ('{', _) | T.isSuffixOf "}" s, T.length s > 2 -> brace $ T.init $ T.drop 1 s
      _ -> s
    -- Strip the decorations every router hangs off a parameter name: optional
    -- markers, catch-all stars, Go's ellipsis, and type constraints or defaults.
    brace name = "{" <> T.takeWhile (\c -> c /= ':' && c /= '=') (T.dropWhileEnd (== '.') $ T.dropWhileEnd (== '?') $ T.dropWhile (== '*') name) <> "}"
    isIdentifier n = not (T.null n) && T.all (\c -> isAlphaNum c || c == '_' || c == '-') n


-- | Did the framework hand us a template we can trust over our own guessing?
--
-- Both halves matter. A route with no parameter is just a path and tells us
-- nothing our heuristics would not have concluded anyway; a route with no
-- literal segment is a catch-all (@\/{path}@, an SPA fallback, a proxy mount),
-- and promoting one to a canonical template would let it swallow every path of
-- its length in the project.
--
-- >>> map routeIsAuthoritative ["/users/{id}", "/a/{x}/b/{y}"]
-- [True,True]
--
-- >>> map routeIsAuthoritative ["/users/list", "/{path}", "/{a}/{b}", ""]
-- [False,False,False,False]
routeIsAuthoritative :: Text -> Bool
routeIsAuthoritative p = any isBracedPlaceholder segs && any (\s -> not (T.null s) && not (isBracedPlaceholder s)) segs
  where
    segs = T.splitOn "/" p


-- | A path segment written by a web framework's router rather than a client,
-- in any of the four syntaxes SDKs report: @:id@, @{id}@, @\<id\>@, @[id]@.
--
-- >>> map isRoutePlaceholder [":id", "{orderId}", "<slug>", "[id]", "users", ":", "{}"]
-- [True,True,True,True,False,False,False]
isRoutePlaceholder :: Text -> Bool
isRoutePlaceholder t = case T.uncons t of
  Just (':', rest) -> not (T.null rest)
  Just ('{', _) -> closedBy '}'
  Just ('<', _) -> closedBy '>'
  Just ('[', _) -> closedBy ']'
  _ -> False
  where
    closedBy c = T.length t > 2 && T.last t == c


-- | Percent-decode a segment, leaving malformed escapes untouched.
--
-- Used for classification only — 'ensureUrlParams' stores the original text for
-- any segment it keeps, so a segment carrying @%2F@ can never decode into a
-- slash and change a path's segment count.
--
-- >>> map percentDecodeLenient ["auth0%7Cabc", "%7Bid%7D", "plain", "100%", "%zz", "a%2Fb"]
-- ["auth0|abc","{id}","plain","100%","%zz","a/b"]
percentDecodeLenient :: Text -> Text
percentDecodeLenient t
  | not (T.elem '%' t) = t
  | otherwise = go t
  where
    go s =
      let (before, rest) = T.break (== '%') s
       in if T.null rest
            then before
            else case toString (T.take 3 rest) of
              ['%', a, b] | isHexDigit a, isHexDigit b -> before <> one (chr $ digitToInt a * 16 + digitToInt b) <> go (T.drop 3 rest)
              _ -> before <> "%" <> go (T.drop 1 rest)


-- | The parameter name a URL segment collapses to, or 'Nothing' if it is static.
--
-- Classification happens on the percent-decoded segment so encoded ids
-- (@auth0%7C…@) and encoded router placeholders (@%7Bid%7D@) resolve the same
-- as their plain forms.
--
-- >>> map dynSegmentLabel ["auth0%7Cabc123def456", "%7Bid%7D", ":orderId", "users"]
-- [Just "param",Just "param",Just "param",Nothing]
dynSegmentLabel :: Text -> Maybe Text
dynSegmentLabel = dynSegmentLabelWith []


-- | 'dynSegmentLabel' with the project's learned id prefixes in scope.
dynSegmentLabelWith :: [Text] -> Text -> Maybe Text
dynSegmentLabelWith learned x0
  | isRoutePlaceholder x = Just "param"
  | otherwise = case valueToFormatStr x of
      Nothing -> "param" <$ guard (isUrlIdLikeWith learned x)
      Just v -> Just $ fromMaybe "param" $ L.lookup v formatStrLabels
  where
    x = percentDecodeLenient x0


-- | A 'valueToFormatStr' hint → the coarser label 'dynSegmentLabelWith' stamps into the path.
formatStrLabels :: [(Text, Text)]
formatStrLabels =
  [ (fmt, label)
  | (label, fmts) <-
      [ ("uuid", ["{uuid}"])
      , ("date", ["{mm/dd/yyyy}", "{mm-dd-yyyy}", "{mm.dd.yyyy}", "{dd/mm/yyyy}", "{dd-mm-yyyy}", "{dd.mm.yyyy}", "{YYYY-MM-DD}", "{YYYY/MM/DD}", "{YYYYMMDD}", "{YYYY-MM-DDThh:mm:ss.sTZD}"])
      , ("ip_address", ["{ip}", "{ipv6}"])
      , ("number", ["{integer}", "{float}", "{hex}"])
      ]
  , fmt <- fmts
  ]


-- | Detect ID-like URL segments that 'valueToFormatStr' misses.
--
-- Works on tokens, not on the whole segment: the segment is split on every
-- non-alphanumeric character and is dynamic when /any/ token is machine-generated.
-- One rule then covers prefixed ids (@SB-91673E0634FB@, @WALLET_3D16EFF38182@),
-- ids embedded in filenames, and whatever shape the next customer invents —
-- rather than one regex per id format, which is what let a customer's entire
-- primary-key format through as static and minted 18k endpoints for one API.
--
-- >>> map isUrlIdLike ["auth0|69a4b387381d604d626299ec", "google-oauth2|123456789"]
-- [True,True]
--
-- >>> map isUrlIdLike ["type:value", "ns:resource:123"]
-- [True,True]
--
-- >>> map isUrlIdLike ["users", "api", "v2", "profile", "health-check"]
-- [False,False,False,False,False]
--
-- >>> map isUrlIdLike ["aG9sYS1tdW5kb0jb21v3", "dXNlci1wcm9maWxlLWR2dGE1"]
-- [True,True]
--
-- >>> isUrlIdLike "abc123def456ghi789jkl"
-- True
--
-- >>> map isUrlIdLike ["", "a", "v1", ":leading-colon"]
-- [False,False,False,False]
--
-- >>> map isUrlIdLike ["best-restaurants-2025-guide", "GetUserProfileData"]
-- [False,False]
--
-- >>> map isUrlIdLike ["0PUK6V6EV0", "HQTGWGPNH4", "xk7f3m9p", "abc123def456"]
-- [True,True,True,True]
--
-- >>> map isUrlIdLike ["V2", "API", "S3", "route53"]
-- [False,False,False,False]
--
-- Prefixed and delimited ids — the shapes the whole-segment rules used to miss,
-- because a @-@ or @_@ made the segment non-alphanumeric:
--
-- >>> map isUrlIdLike ["SB-91673E0634FB", "WALLET_3D16EFF38182", "27ad70cdce4a", "JOD4VFEC"]
-- [True,True,True,True]
--
-- >>> isUrlIdLike "539f2ca8-7b83-49e0-a0d7-b6c923067b12_photo.jpg"
-- True
--
-- The rejections matter as much as the acceptances: these are route words that
-- an over-eager length rule collapses, merging real endpoints into one.
--
-- >>> map isUrlIdLike ["transactions", "subscriptions", "notifications", "beneficiaries"]
-- [False,False,False,False]
--
-- >>> map isUrlIdLike ["deactivate_user", "verify_reset_pin_otp", "reset-password", "2023-07"]
-- [False,False,False,False]
--
-- A multi-select rendered into the path is a parameter, however readable each
-- of its values is on its own:
--
-- >>> map isUrlIdLike ["aramex,chowdeck,dhl-nigeria", "gigl", "STD-DELIVERY"]
-- [True,False,False]
isUrlIdLike :: Text -> Bool
isUrlIdLike = isUrlIdLikeWith []


-- | 'isUrlIdLike', plus the id prefixes this particular project has been proven
-- to use.
--
-- A learned prefix is only admitted after it has been checked against every
-- segment the project routes on, so matching one is strong evidence on its own —
-- stronger than any of the shape heuristics, which have to generalise across
-- every customer at once. The length guard stops a prefix from swallowing a
-- segment that is only barely longer than the prefix itself.
--
-- >>> isUrlIdLikeWith ["cus_"] "cus_QpeOrF3HMRjazD"
-- True
--
-- >>> isUrlIdLikeWith ["cus_"] "customers"
-- False
--
-- And the reason a learned rule is worth having at all: without it the generic
-- heuristics miss this one. It has vowels, barely alternates, is not hex, and is
-- not shouty — every shape rule declines it.
--
-- >>> isUrlIdLikeWith [] "cus_QpeOrF3HMRjazD"
-- False
isUrlIdLikeWith :: [Text] -> Text -> Bool
isUrlIdLikeWith learned seg
  | T.null seg = False
  | any matchesLearned learned = True
  | T.elem '|' seg = True -- compound IDs: auth0|abc, google-oauth2|123
  | not (T.isPrefixOf ":" seg) && T.elem ':' seg = True -- namespaced: type:value
  -- A comma-joined segment is a multi-value parameter, not a route: every
  -- combination the caller picks would otherwise become its own endpoint.
  -- One courier-selection route accounted for 128 of a customer's 551 paths.
  | length (filter (not . T.null) (T.splitOn "," seg)) >= 2 = True
  | otherwise = any tokenIsGenerated $ T.split (not . isAlphaNum) seg
  where
    matchesLearned p = T.isPrefixOf p seg && T.length seg >= T.length p + 4


-- | Is one alphanumeric token machine-generated rather than a word a human typed?
--
-- >>> map tokenIsGenerated ["91673E0634FB", "27ad70cdce4a", "JOD4VFEC", "HQTGWGPNH4"]
-- [True,True,True,True]
--
-- >>> map tokenIsGenerated ["transactions", "restaurants", "WALLET", "deadbeef", "2025"]
-- [False,False,False,False,False]
--
-- A short prefix on a long digit run — tracking numbers, order references — has
-- neither the alternation nor the missing vowels the other rules look for:
--
-- >>> map tokenIsGenerated ["KWI026306565847", "14FI12032648", "GAVD17082604"]
-- [True,True,True]
--
-- >>> map tokenIsGenerated ["SHO3KOOWWN", "BUMEHU37XD", "INS2UWNWIZ", "STDDELIVERY"]
-- [True,True,True,False]
tokenIsGenerated :: Text -> Bool
tokenIsGenerated t
  | len < 6 = False
  -- Hex needs a digit, else English hex-words ("deadbeef", "facade") classify as ids.
  | T.all isHexDigit t = len >= 16 || (len >= 8 && T.any isDigit t)
  -- An unbroken run of six or more digits is a counter, serial or packed
  -- timestamp. A slug's year ("best-restaurants-2025-guide") is four.
  | longestDigitRun >= 6 = True
  -- Shouty alphanumeric carrying a digit: the SKU/reference house style
  -- (@SHO3KOOWWN@, @BUMEHU37XD@). Routes are written in lower case, so the
  -- casing is doing real work here — without it these read as ordinary words
  -- to every other rule, since they have vowels and barely alternate.
  | len >= 8 && T.all isAlphaNum t && T.toUpper t == t && T.any isDigit t = True
  -- No vowel among the letters: consonant soup no human named a route after.
  | T.any isAlpha t && not (T.any (`T.elem` "aeiouAEIOU") t) = True
  -- Frequent digit/letter alternation. Words have runs; generated ids interleave.
  | otherwise = classSwitches * 4 >= len
  where
    len = T.length t
    digits = map isDigit (toString t)
    longestDigitRun = snd $ foldl' (\(run, best) d -> let r = if d then run + 1 else 0 in (r, max best r)) (0 :: Int, 0 :: Int) digits
    classSwitches = length $ filter (uncurry (/=)) $ zip digits (drop 1 digits)


-- | Check if a concrete URL path matches a pre-split template.
--
-- Any @{…}@ segment is a wildcard, not just @{param}@: ingest labels captured
-- params @{uuid}@/@{number}@/@{date}@ while the discovery job writes @{param}@,
-- and a concrete path has to match whichever of the two minted its template.
--
-- >>> pathMatchesTemplate (T.splitOn "/" "/api/v2/users/john_doe/profile") (T.splitOn "/" "/api/v2/users/{param}/profile")
-- True
--
-- >>> pathMatchesTemplate (T.splitOn "/" "/api/v2/users/john_doe") (T.splitOn "/" "/api/v2/posts/{param}")
-- False
--
-- >>> pathMatchesTemplate (T.splitOn "/" "/api/v2/users") (T.splitOn "/" "/api/v2/users/{param}")
-- False
-- >>> pathMatchesTemplate (T.splitOn "/" "/users/550e8400-e29b-41d4-a716-446655440000") (T.splitOn "/" "/users/{uuid}")
-- True
pathMatchesTemplate :: [Text] -> [Text] -> Bool
pathMatchesTemplate ps ts = length ps == length ts && and (zipWith (\p t -> isBracedPlaceholder t || p == t) ps ts)


-- | Canonical templates for matching at ingest, keyed by (method, host, segment count).
type CanonicalPathIndex = HM.HashMap (Text, Text, Int) [([Text], Text)]


-- | Everything a project contributes to classifying one of its paths: the
-- templates it has already settled on, and the id prefixes it has been observed
-- to use. Threaded together because every site that needs one needs the other.
data PathClassifier = PathClassifier
  { templates :: CanonicalPathIndex
  , idPrefixes :: [Text]
  , knownHashes :: HashSet.HashSet Text
  -- ^ Endpoint hashes the project already has. A set rather than the cache's
  -- vector because this is consulted per span, twice, on the ingest path.
  }


-- | A classifier that knows nothing about any project: no templates, no learned
-- prefixes, so only the generic rules apply.
emptyPathClassifier :: PathClassifier
emptyPathClassifier = PathClassifier{templates = HM.empty, idPrefixes = [], knownHashes = HashSet.empty}


-- | Build the per-project classification context. Once per batch, not per span.
mkPathClassifier :: Projects.ProjectCache -> PathClassifier
mkPathClassifier pjc =
  PathClassifier
    { templates = parseCanonicalPaths pjc.row.canonicalPaths
    , idPrefixes = V.toList pjc.row.idRulePrefixes
    , knownHashes = HashSet.fromList $ V.toList pjc.row.endpointHashes
    }


-- | Share router declarations before classifying any span in a batch. A span
-- without http.route must get the same identity as its routed sibling, even
-- when this is the first batch for that endpoint. Derive declarations against
-- the original cache so input order cannot change the canonical choice.
mkBatchPathClassifiers :: HM.HashMap Projects.ProjectId Projects.ProjectCache -> V.Vector Telemetry.OtelLogsAndSpans -> HM.HashMap Projects.ProjectId PathClassifier
mkBatchPathClassifiers caches spans = HM.map sortTemplates $ V.foldl' addDeclared bases spans
  where
    bases = HM.map mkPathClassifier caches
    sortTemplates classifier = classifier{templates = sortCanonicalPaths classifier.templates}
    addDeclared classifiers sp = fromMaybe classifiers do
      pid <- Projects.projectIdFromText sp.project_id
      original <- HM.lookup pid bases
      let HttpKey{method, host, urlPath, isHttpSpan, pathSource} = httpKeyOf original sp
      guard $ isHttpSpan && pathSource == DeclaredByRouter
      let segs = T.splitOn "/" urlPath
          add classifier = classifier{templates = HM.insertWith (<>) (method, host, length segs) [(segs, urlPath)] classifier.templates}
      pure $ HM.adjust add pid classifiers


-- | Number of literal (non-wildcard) segments — a template's specificity.
templateLiterals :: [Text] -> Int
templateLiterals = length . filter (not . isBracedPlaceholder)


-- | The canonical template a request path belongs to, or 'Nothing'.
--
-- Most-specific-wins, the same rule an HTTP router uses: @\/users\/search@ beats
-- @\/users\/{param}@, so a literal route can never be swallowed by a wildcard
-- one that happens to be enumerated first. Two templates of /equal/ specificity
-- both matching is genuine ambiguity, and answers 'Nothing' — an extra endpoint
-- row is recoverable, a wrong merge deletes the endpoint's issues.
--
-- >>> let idx = parseCanonicalPaths (V.fromList ["GET|api.x|/users/{param}/posts", "GET|api.x|/users/search/posts"])
-- >>> matchCanonicalPath idx "GET" "api.x" "/users/search/posts"
-- Just "/users/search/posts"
--
-- A path ingest already labelled by type resolves onto the same template, so the
-- two spellings of one route settle on one endpoint hash instead of trading it:
--
-- >>> matchCanonicalPath idx "GET" "api.x" "/users/{uuid}/posts"
-- Just "/users/{param}/posts"
--
-- >>> matchCanonicalPath idx "GET" "api.x" "/orders/1/posts"
-- Nothing
matchCanonicalPath :: CanonicalPathIndex -> Text -> Text -> Text -> Maybe Text
matchCanonicalPath idx reqMethod reqHost reqPath =
  case filter (pathMatchesTemplate reqSegs . fst) $ HM.findWithDefault [] (reqMethod, reqHost, length reqSegs) idx of
    (a : b : _) | templateLiterals (fst a) == templateLiterals (fst b) -> Nothing
    (a : _) -> Just $ snd a
    [] -> Nothing
  where
    !reqSegs = T.splitOn "/" reqPath


-- | Parse pipe-delimited canonical path entries ("method|host|template") into a
-- matcher index. Call once per 'Projects.ProjectCache', not per span.
--
-- Keyed by segment count as well as (method, host): post-collapse a project
-- carries one to two thousand templates, and a per-span linear scan over all of
-- them is the cost this whole change would otherwise move onto the hot path.
-- Within a bucket, most-literal-first, then lexically — so the winner does not
-- depend on the order Postgres aggregated the rows in.
parseCanonicalPaths :: V.Vector Text -> CanonicalPathIndex
parseCanonicalPaths = sortCanonicalPaths . V.foldl' step HM.empty
  where
    step m t = case T.splitOn "|" t of
      [method, host, p] -> let segs = T.splitOn "/" p in HM.insertWith (<>) (method, host, length segs) [(segs, p)] m
      _ -> m


sortCanonicalPaths :: CanonicalPathIndex -> CanonicalPathIndex
sortCanonicalPaths = HM.map (sortOn (\(segs, p) -> (negate $ templateLiterals segs, p)) . ordNub)


-- | Re-derive a stored path's template with the current classifier.
--
-- The discovery job's grouping key, and its backfill mechanism: every time the
-- classifier learns a new id shape, re-running this over old rows collapses
-- them, so a missed format is a self-healing condition rather than a permanent
-- table of one-row endpoints. Emits a single @{param}@ label for every dynamic
-- segment — grouping wants paths that differ only in /which kind/ of id they
-- carry to land together, which the typed labels 'ensureUrlParams' stores
-- would split apart.
--
-- >>> classifyUrlPath "/v1/shipments/tracking/SB-91673E0634FB"
-- "/v1/shipments/tracking/{param}"
--
-- >>> classifyUrlPath "/api/v1/customers/auth0%7C6a5ebc849d77a9a4717b0980/devices"
-- "/api/v1/customers/{param}/devices"
--
-- Idempotent, so the job can group a template and a concrete path together:
--
-- >>> map classifyUrlPath ["/users/{uuid}/posts", "/users/{param}/posts", "/orders/:id"]
-- ["/users/{param}/posts","/users/{param}/posts","/orders/{param}"]
classifyUrlPath :: Text -> Text
classifyUrlPath = classifyUrlPathWith []


-- | 'classifyUrlPath' with the project's learned id prefixes in scope.
classifyUrlPathWith :: [Text] -> Text -> Text
classifyUrlPathWith learned = T.intercalate "/" . map seg . T.splitOn "/"
  where
    seg s = if isBracedPlaceholder s || isJust (dynSegmentLabelWith learned s) then "{param}" else s


-- | Tokenize URL path for Drain: split by "/" and pre-normalize with valueToFormatStr/isUrlIdLike.
--
-- Typed ids get their format label; ids that match no known shape collapse to @\<*\>@;
-- static segments survive untouched (the property the endpoint-grouping job depends on).
--
-- >>> V.toList $ tokenizeUrlPath "/api/v1/users/200"
-- ["","api","v1","users","{http_status}"]
--
-- >>> viaNonEmpty last $ V.toList $ tokenizeUrlPath "/api/v1/users/550e8400-e29b-41d4-a716-446655440000"
-- Just "{uuid}"
--
-- >>> V.toList $ tokenizeUrlPath "/api/v2/users/auth0|69a7015edae92e991cd72d91"
-- ["","api","v2","users","<*>"]
--
-- >>> V.toList $ tokenizeUrlPath "/api/v1/health"
-- ["","api","v1","health"]
tokenizeUrlPath :: Text -> V.Vector Text
tokenizeUrlPath = V.fromList . map normalize . T.splitOn "/"
  where
    normalize seg = fromMaybe (bool seg "<*>" $ isUrlIdLike seg) (valueToFormatStr seg)
