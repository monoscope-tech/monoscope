{-# LANGUAGE StrictData #-}

module Models.Telemetry.Telemetry (
  otelRecordByProjectAndId,
  methodStyle,
  getSpanRecordsByTraceId,
  convertOtelLogsAndSpansToSpanRecord,
  getUsageTotals,
  SpanRecord (..),
  getAllATErrors,
  adjacentHashEvent,
  EventStep (..),
  PerfCandidate (..),
  HttpComparison (..),
  httpComparisons,
  selectPerfCandidates,
  Opportunity (..),
  improvementOpportunities,
  traceEnvironment,
  traceServices,
  productionRevision,
  observedRevisions,
  normalizedQuery,
  queryExecutionNs,
  failedResend,
  repeatedOperation,
  spanAndRootNames,
  selectClickSpans,
  selectNamedRecords,
  traceErrorHash,
  bursts,
  isErrorRecord,
  traceIdOf,
  Trace (..),
  SeverityLevel (..),
  parseSeverity,
  SpanStatus (..),
  SpanKind (..),
  AggregationTemporality (..),
  MetricType (..),
  MetricRecord (..),
  MetricCatalogBuffer,
  newMetricCatalogBuffer,
  flushMetricCatalog,
  reconcileMetricCatalog,
  ExponentialHistogram (..),
  GaugeSum (..),
  Histogram (..),
  MetricValue (..),
  MetricDataPoint (..),
  MetricChartListData (..),
  Summary (..),
  EHBucket (..),
  Quantile (..),
  OtelLogsAndSpans (..),
  Severity (..),
  Context (..),
  getDataPointsData,
  DataPointLoad (..),
  SpanMatch (..),
  sdkSpanNames,
  sdkSpanStoredName,
  spanRecordInTrace,
  getTraceDetails,
  getTraceDetailsForView,
  defaultTraceSpanPage,
  getEndpointTraceId,
  getMetricData,
  MetricExemplar (..),
  ExemplarPoint (..),
  ExemplarScope (..),
  exemplarPoints,
  metricExemplars,
  bulkInsertOtelMetrics,
  mintMetricIds,
  metricSeriesId,
  bulkInsertOtelLogsAndSpansTF,
  TfWrite (..),
  insertAndHandOff,
  redactJSON,
  redactOtelSpan,
  ingestionRedactionPaths,
  WriteFailure,
  writeFailureSummary,
  writeFailureDlqHeaders,
  writeBatchIdentity,
  PoisonMsg,
  deadIdentityReason,
  deadIdentityReasonFor,
  BulkInsertResult (..),
  SilentUnderPersistError (..),
  unaccountedRows,
  retryHasqlWrite,
  tfWriteBudgetMicros,
  readBudgetMicros,
  handOffBatches,
  mintOtelLogIds,
  getMetricChartListData,
  getMetricCatalogPage,
  getMetricCatalogResponse,
  getMetricGroups,
  MetricCatalogPage (..),
  MetricCatalogMode (..),
  MetricCatalogResponse (..),
  getMetricServiceNames,
  getMetricNames,
  projectsWithRecentMetrics,
  metricServiceNameFromResource,
  SpanEvent (..),
  atMapText,
  atMapInt,
  getNestedValue,
  genAIMarker,
  genAIFinishMarker,
  spanServiceName,
  spanAttr,
  mkSystemLog,
  insertSystemLog,
  generateSummary,
  hostFromRawUrl,
  identityFields,
  rowIdentity,
  otelSpanColsSql,
  roundUTCToMicros,
  dayWindows,
  BulkCol (..),
  unnestInsert,
  column,
  castColumn,
  tsColumn,
)
where

import Control.Monad.Extra (firstJustM)
import Data.Aeson qualified as AE
import Data.Aeson.Key qualified as AEK
import Data.Aeson.KeyMap qualified as KEM
import Data.Aeson.Types qualified as AET
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum)
import Data.Default (Default (..))
import Data.Effectful.Hasql (Hasql, retryTransientLoop)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.Sleep (Sleep, monotonicMicros)
import Data.HashMap.Strict qualified as HM
import Data.List.Extra (chunksOf, lookup)
import Data.List.NonEmpty qualified as NE
import Data.Map qualified as Map
import Data.OpenApi (ToSchema)
import Data.Ord (clamp)
import Data.Scientific qualified as Sci
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Display (Display, display)
import Data.Time (UTCTime (..), fromGregorian)
import Data.Time.Clock (NominalDiffTime, addUTCTime, diffTimeToPicoseconds, diffUTCTime, nominalDay, picosecondsToDiffTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.UUID qualified as UUID
import Data.UUID.Quasi (uuid)
import Data.UUID.V5 qualified as UUIDv5
import Data.Vector qualified as V
import Database.PostgreSQL.Simple.FromField (FromField (..))
import Database.PostgreSQL.Simple.FromRow
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Database.PostgreSQL.Simple.ToField (ToField)
import Database.PostgreSQL.Simple.ToRow
import Deriving.Aeson.Stock qualified as DAE
import Effectful
import Effectful.Concurrent (Concurrent)
import Effectful.Concurrent.STM qualified as STM
import Effectful.Exception (throwIO, trySync)
import Effectful.Labeled (Labeled, labeled)
import Effectful.Log (Log)
import Effectful.Log qualified as LogContext
import Effectful.Time qualified as Time
import Hasql.Decoders qualified as D
import Hasql.DynamicStatements.Snippet (Snippet, encoderAndParam, toPreparableStatement)
import Hasql.Encoders qualified as E
import Hasql.Interpolate qualified as HI
import Hasql.Session qualified as HSession
import Hasql.Statement (Statement)
import Models.Apis.ErrorPatterns qualified as ErrorPatterns
import Models.Projects.Projects qualified as Projects
import Pkg.DeriveUtils (AesonText (..), DB, UUIDId (..), WrappedEnum (..), WrappedEnumSC (..), idFromText, unAesonTextMaybe)
import Pkg.ErrorFingerprint qualified as EF
import Pkg.ExtractionWorker qualified as EW
import Pkg.GenAI qualified as GenAI
import Pkg.Metrics qualified as Metrics
import Relude hiding (ask)
import Relude.Extra.Bifunctor (bimapF)
import Relude.Extra.Foldable1 (maximum1, minimum1)
import System.Logging qualified as Log
import Utils (classifyUserAgent, encodeText, extractMessageFromLog, formatBytes, getDurationNSMS, jsonToMap, lookupValueText, nonEmptyT, retentionHorizon, scrubNulText, storableJson, tokenFlow)
import Web.HttpApiData (FromHttpApiData (..), ToHttpApiData (..))
import "cryptonite" Crypto.Hash qualified as Crypto


-- $setup
-- >>> import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
-- >>> import Data.Vector qualified as V


-- Helper function to get nested value from a map using dot notation
getNestedValue :: [Text] -> Map Text AE.Value -> Maybe AE.Value
getNestedValue [] _ = Nothing
getNestedValue [k] m = Map.lookup k m
getNestedValue ks@(k : rest) m =
  Map.lookup (T.intercalate "." ks) m <|> (getNestedValue rest =<< jsonToMap =<< Map.lookup k m)


-- | Render a JSON leaf as Text (strings scrubbed of NULs, numbers shown).
--
-- Integral numbers render as plain digits. @show \@Scientific@ would emit
-- @formatScientific Generic@, which appends @.0@ and flips to exponent form
-- above 7 digits — so a numeric @user.id@ of 806885555 landed in
-- @attributes___user___id@ as @8.06885555e8@, breaking both the UI label and
-- any @attributes.user.id == "806885555"@ filter against the column.
-- Non-integral (and out-of-Int64) values keep the old rendering.
--
-- Exercised through the exported 'atMapText', the path the flattened columns take.
--
-- >>> import "monoscope" Models.Telemetry.Telemetry qualified as T
-- >>> import Data.Aeson qualified as AE
-- >>> import Data.Map qualified as Map
-- >>> let at v = T.atMapText "user.id" (Just (Map.singleton "user.id" v))
-- >>> map at [AE.Number 806885555, AE.Number 7950488, AE.Number 0, AE.Number (-42)]
-- [Just "806885555",Just "7950488",Just "0",Just "-42"]
-- >>> map at [AE.Number 1.5, AE.Number 1e100, AE.String "abc", AE.Null]
-- [Just "1.5",Just "1.0e100",Just "abc",Nothing]
valText :: AE.Value -> Maybe Text
valText = \case
  AE.String t -> Just $ scrubNulText t
  AE.Number n -> Just $ maybe (show n) show (Sci.toBoundedInteger n :: Maybe Int64)
  _ -> Nothing


-- | Strings only, verbatim. Use where the extracted value feeds a stable
-- identity (error-pattern hashes) that 'valText'\'s wider acceptance would shift.
asTextRaw :: AE.Value -> Maybe Text
asTextRaw = \case
  AE.String t -> Just t
  _ -> Nothing


-- | Look up a top-level key of a JSON object and render its leaf as Text.
scopeField :: Text -> AE.Value -> Maybe Text
scopeField k v = valText =<< Map.lookup k =<< jsonToMap v


-- Lens-like access helpers for Map Text AE.Value fields
atMapText :: Text -> Maybe (Map Text AE.Value) -> Maybe Text
atMapText key maybeMap = valText =<< getNestedValue (T.split (== '.') key) =<< maybeMap


atMapInt :: Text -> Maybe (Map Text AE.Value) -> Maybe Int
atMapInt key maybeMap =
  (getNestedValue (T.split (== '.') key) =<< maybeMap) >>= \case
    AE.Number n -> Just $ round n
    AE.String t -> readMaybe $ toString t
    _ -> Nothing


spanServiceName :: OtelLogsAndSpans -> Maybe Text
spanServiceName = resourceServiceName . unAesonTextMaybe . (.resource)


spanAttr :: Text -> OtelLogsAndSpans -> Maybe Text
spanAttr k = atMapText k . unAesonTextMaybe . (.attributes)


-- | 'atMapText' already tries the flat @"service.name"@ key before descending.
resourceServiceName :: Maybe (Map Text AE.Value) -> Maybe Text
resourceServiceName = atMapText "service.name"


data SeverityLevel = SLTrace | SLDebug | SLInfo | SLWarn | SLError | SLFatal
  deriving (Bounded, Enum, Eq, Generic, Ord, Read, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON, Display, FromField, HI.DecodeValue, HI.EncodeValue, ToField) via WrappedEnumSC 'Nothing "SL" SeverityLevel


-- | Severity text, any case and SDK spelling, as (canonical text, level).
--
-- @attention@ is log-base's top level, which Monoscope's own server logs at; unmapped, those
-- lines landed with no severity and never reached the issue pipeline.
--
-- >>> map parseSeverity ["warning", "CRITICAL", "Error", "verbose", "attention"]
-- [Just ("WARN",SLWarn),Just ("FATAL",SLFatal),Just ("ERROR",SLError),Nothing,Just ("ERROR",SLError)]
parseSeverity :: Text -> Maybe (Text, SeverityLevel)
parseSeverity = (`Map.lookup` table) . T.toUpper
  where
    base = Map.fromList [(t, (t, sl)) | sl <- universe, let t = T.toUpper (display sl)]
    table = base <> Map.mapMaybe (`Map.lookup` base) (Map.fromList [("WARNING", "WARN" :: Text), ("INFORMATION", "INFO"), ("CRITICAL", "FATAL"), ("ATTENTION", "ERROR")])


data SpanStatus = SSOk | SSError | SSUnset
  deriving (Eq, Generic, Read, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON, Display, FromField, FromHttpApiData, HI.DecodeValue, HI.EncodeValue, ToField) via WrappedEnumSC 'Nothing "SS" SpanStatus


data SpanKind = SKInternal | SKServer | SKClient | SKProducer | SKConsumer | SKUnspecified
  deriving (Eq, Generic, Read, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON, Display, FromField, FromHttpApiData, HI.DecodeValue, HI.EncodeValue, ToField) via WrappedEnumSC 'Nothing "SK" SpanKind


-- | @kind@ and @status_code@ are stored as plain text and carry values with no
-- constructor (ingest writes @"log"@ for log records). Decoding those columns as the
-- enums directly would make 'refineText' abort the whole query, so the columns stay
-- 'Text' on the row types and are parsed totally here — via the enums' derived
-- 'WrappedEnumSC' decoder, which normalises case and re-adds the constructor prefix,
-- so both @"internal"@ and @"ERROR"@ land on their constructor.
parseStoredEnum :: FromHttpApiData a => Maybe Text -> Maybe a
parseStoredEnum = (>>= rightToMaybe . parseUrlPiece)


data Trace = Trace
  { traceId :: Text
  , traceStartTime :: UTCTime
  , traceEndTime :: UTCTime
  , traceDurationNs :: Integer
  , totalSpans :: Int
  , serviceNames :: Maybe (V.Vector Text)
  }
  deriving (Generic, Show)
  deriving anyclass (FromRow, NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake Trace


-- JSONB/text (de)coding for Map Text Value reuses the generic AesonText codec in DeriveUtils.
deriving via AesonText (Map Text AE.Value) instance FromField (Map Text AE.Value)


deriving via AesonText (Map Text AE.Value) instance ToField (Map Text AE.Value)


data SpanRecord = SpanRecord
  { uSpanId :: Text
  , projectId :: UUID.UUID
  , timestamp :: UTCTime
  , traceId :: Text
  , spanId :: Text
  , parentSpanId :: Maybe Text
  , traceState :: Maybe Text
  , spanName :: Text
  , startTime :: UTCTime
  , endTime :: Maybe UTCTime
  , kind :: Maybe SpanKind
  , status :: Maybe SpanStatus
  , statusMessage :: Maybe Text
  , attributes :: Maybe (Map Text AE.Value)
  , events :: AE.Value
  , links :: Maybe Text
  , resource :: Maybe (Map Text AE.Value)
  , instrumentationScope :: AE.Value
  , spanDurationNs :: Integer
  }
  deriving (Generic, Show)
  deriving anyclass (FromRow, NFData, ToRow)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake SpanRecord


convertOtelLogsAndSpansToSpanRecord :: OtelLogsAndSpans -> Maybe SpanRecord
convertOtelLogsAndSpansToSpanRecord lgSp = do
  tId <- lgSp.context >>= (.trace_id)
  sId <- lgSp.context >>= (.span_id)
  pId <- UUID.fromText lgSp.project_id
  sName <- lgSp.name
  pure
    SpanRecord
      { uSpanId = lgSp.id
      , projectId = pId
      , timestamp = lgSp.timestamp
      , traceId = tId
      , spanId = sId
      , parentSpanId = lgSp.parent_id
      , traceState = lgSp.context >>= (.trace_state)
      , spanName = sName
      , startTime = lgSp.start_time
      , endTime = lgSp.end_time
      , kind = parseStoredEnum lgSp.kind
      , status = parseStoredEnum lgSp.status_code
      , statusMessage = lgSp.status_message
      , attributes = unAesonTextMaybe lgSp.attributes
      , events = fromMaybe AE.Null (unAesonTextMaybe lgSp.events)
      , links = lgSp.links
      , resource = unAesonTextMaybe lgSp.resource
      , instrumentationScope = AE.Null
      , spanDurationNs = maybe 0 fromIntegral lgSp.duration
      }


data SpanEvent = SpanEvent
  { eventName :: Text
  , eventTime :: UTCTime
  , eventAttributes :: AE.Value
  , eventDroppedAttributesCount :: Int
  }
  deriving (Generic, Show)
  deriving anyclass (FromRow, NFData, ToRow)
  deriving (FromField, ToField) via Aeson SpanEvent
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake SpanEvent


data MetricRecord = MetricRecord
  { id :: Maybe UUID.UUID
  , projectId :: UUID.UUID
  , metricName :: Text
  , metricType :: MetricType
  , metricUnit :: Text
  , metricDescription :: Text
  , metricTime :: UTCTime
  , timestamp :: UTCTime
  , startTimestamp :: Maybe UTCTime
  , attributes :: AE.Value
  , resource :: AE.Value
  , resourceSchemaUrl :: Text
  , instrumentationScope :: AE.Value
  , scopeSchemaUrl :: Text
  , droppedAttributesCount :: Int
  , metricValue :: MetricValue
  , metricMetadata :: AE.Value
  , exemplars :: AE.Value
  , flags :: Int
  , aggregationTemporality :: Maybe AggregationTemporality
  , isMonotonic :: Maybe Bool
  , messageSizeBytes :: Int64
  }
  deriving (Generic, Show)
  deriving anyclass (FromRow, NFData, ToRow)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake MetricRecord


-- | Bounded, descriptor-deduplicated catalog work. Raw metric persistence is
-- independent of this best-effort UI index.
newtype MetricCatalogBuffer = MetricCatalogBuffer (STM.TVar (Map.Map Text MetricRecord))


newMetricCatalogBuffer :: IO MetricCatalogBuffer
newMetricCatalogBuffer = MetricCatalogBuffer <$> newTVarIO mempty


-- | Return a flush batch only when the bounded buffer reaches its threshold.
enqueueMetricCatalog :: Concurrent :> es => MetricCatalogBuffer -> V.Vector MetricRecord -> Eff es (Maybe (V.Vector MetricRecord))
enqueueMetricCatalog (MetricCatalogBuffer ref) rows = STM.atomically do
  STM.modifyTVar' ref $ \pending -> V.foldl' (\m r -> Map.insert (metricCatalogKey r) r m) pending rows
  pending <- STM.readTVar ref
  if Map.size pending < 256
    then pure Nothing
    else Just . V.fromList . Map.elems <$> STM.swapTVar ref mempty
  where
    metricCatalogKey r = T.intercalate "\x1f" [UUID.toText r.projectId, r.metricName, show r.metricType, r.metricUnit, metricServiceNameFromResource r.metricName r.resource, fromMaybe "" $ scopeField "name" r.instrumentationScope]


flushMetricCatalog :: (Concurrent :> es, DB es) => MetricCatalogBuffer -> Eff es ()
flushMetricCatalog (MetricCatalogBuffer ref) = upsertMetricMetadata . V.fromList . Map.elems =<< STM.atomically (STM.swapTVar ref mempty)


-- | Rebuild recent catalog descriptors from durable raw points. This heals a
-- process crash or a failed buffered flush without replaying telemetry. The points live in
-- TimeFusion, the catalog in Postgres; projects deleted since keep points but get no row.
reconcileMetricCatalog :: (DB es, Labeled "timefusion" Hasql :> es) => Eff es ()
reconcileMetricCatalog = do
  seen :: [CatalogSeen] <-
    Hasql.withHasqlTimefusion
      $ Hasql.interp
        [HI.sql|SELECT project_id::text, metric_name, metric_type, metric_unit, MAX(metric_description),
  COALESCE(resource___service___name, 'unknown'), COALESCE(scope_name, ''), MAX(scope_version),
  MIN(ingested_at), MAX(ingested_at), MIN(timestamp), MAX(timestamp)
FROM otel_metrics
WHERE timestamp >= now() - interval '2 hours' AND ingested_at >= now() - interval '2 hours'
GROUP BY project_id, metric_name, metric_type, metric_unit, COALESCE(resource___service___name, 'unknown'), COALESCE(scope_name, '')|]
  -- 12 binds a row: chunks keep a busy catalog under Postgres's 65,535-parameter limit.
  forM_ (chunksOf 2000 seen) \rows ->
    Hasql.interpExecute_
      $ [HI.sql|INSERT INTO otel_metrics_meta (
  project_id, metric_name, metric_type, metric_unit, metric_description,
  service_name, scope_name, scope_version,
  first_seen_at, last_seen_at, first_timestamp, last_timestamp
)
SELECT v.* FROM (VALUES |]
      <> mconcat (intersperse [HI.sql|,|] [[HI.sql|(#{r.projectId}::uuid, #{r.name}, #{r.kind}, #{r.unit}, #{r.description}, #{r.service}, #{r.scope}, #{r.scopeVersion}, #{r.firstSeen}::timestamptz, #{r.lastSeen}::timestamptz, #{r.firstTs}::timestamptz, #{r.lastTs}::timestamptz)|] | r <- rows])
      <> [HI.sql|) v (project_id, metric_name, metric_type, metric_unit, metric_description, service_name, scope_name, scope_version, first_seen_at, last_seen_at, first_timestamp, last_timestamp)
WHERE EXISTS (SELECT 1 FROM projects.projects p WHERE p.id = v.project_id)
ORDER BY v.project_id, v.metric_name, v.metric_type, v.metric_unit, v.service_name, v.scope_name
ON CONFLICT (project_id, metric_name, metric_type, metric_unit, service_name, scope_name) DO UPDATE SET
  metric_description = EXCLUDED.metric_description,
  scope_version = EXCLUDED.scope_version,
  last_seen_at = GREATEST(otel_metrics_meta.last_seen_at, EXCLUDED.last_seen_at),
  first_timestamp = LEAST(otel_metrics_meta.first_timestamp, EXCLUDED.first_timestamp),
  last_timestamp = GREATEST(otel_metrics_meta.last_timestamp, EXCLUDED.last_timestamp)|]


data CatalogSeen = CatalogSeen
  { projectId :: Text
  , name :: Text
  , kind :: Text
  , unit :: Text
  , description :: Maybe Text
  , service :: Text
  , scope :: Text
  , scopeVersion :: Maybe Text
  , firstSeen :: UTCTime
  , lastSeen :: UTCTime
  , firstTs :: UTCTime
  , lastTs :: UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


data MetricValue
  = GaugeValue GaugeSum
  | SumValue GaugeSum
  | HistogramValue Histogram
  | SummaryValue Summary
  | ExponentialHistogramValue ExponentialHistogram
  deriving (Generic, Show)
  deriving anyclass (NFData)
  deriving (FromField, ToField) via Aeson MetricValue
  deriving (HI.DecodeValue, HI.EncodeValue) via Aeson MetricValue
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake MetricValue


data GaugeSum = GaugeSum
  { valueDouble :: Maybe Double
  , valueInt :: Maybe Int64
  }
  deriving (Generic, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake GaugeSum


data Histogram = Histogram
  { sum :: Maybe Double
  , count :: Int64
  , bucketCounts :: V.Vector Int64
  , explicitBounds :: V.Vector Double
  , pointMin :: Maybe Double
  , pointMax :: Maybe Double
  }
  deriving (Generic, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake Histogram


data ExponentialHistogram = ExponentialHistogram
  { sum :: Maybe Double
  , count :: Int64
  , pointMin :: Maybe Double
  , pointMax :: Maybe Double
  , zeroCount :: Int64
  , scale :: Int
  , pointNegative :: Maybe EHBucket
  , pointPositive :: Maybe EHBucket
  , zeroThreshold :: Double
  }
  deriving (Generic, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake ExponentialHistogram


data EHBucket = EHBucket
  { bucketOffset :: Int
  , bucketCounts :: V.Vector Int64
  }
  deriving (Generic, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake EHBucket


data Summary = Summary
  { sum :: Double
  , count :: Int64
  , quantiles :: V.Vector Quantile
  }
  deriving (Generic, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake Summary


data Quantile = Quantile
  { quantile :: Double
  , value :: Double
  }
  deriving (Generic, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake Quantile


data NativeMetricColumns = NativeMetricColumns
  { nValue :: Maybe Double
  , nValueDouble :: Maybe Double
  , nValueInt :: Maybe Int64
  , nSum :: Maybe Double
  , nCount :: Maybe Int64
  , nBucketCounts :: Maybe AE.Value
  , nExplicitBounds :: Maybe AE.Value
  , nPointMin :: Maybe Double
  , nPointMax :: Maybe Double
  , nExpHistScale :: Maybe Int
  , nExpHistZeroCount :: Maybe Int64
  , nExpHistZeroThreshold :: Maybe Double
  , nExpHistPosOffset :: Maybe Int
  , nExpHistPosBuckets :: Maybe AE.Value
  , nExpHistNegOffset :: Maybe Int
  , nExpHistNegBuckets :: Maybe AE.Value
  , nQuantiles :: Maybe AE.Value
  }
  deriving (Generic)
  deriving anyclass (Default, ToRow)


metricValueToNative :: MetricValue -> NativeMetricColumns
metricValueToNative = \case
  GaugeValue g -> scalar g
  SumValue g -> scalar g
  HistogramValue h -> def{nSum = h.sum, nCount = Just h.count, nBucketCounts = Just $ AE.toJSON h.bucketCounts, nExplicitBounds = Just $ AE.toJSON h.explicitBounds, nPointMin = h.pointMin, nPointMax = h.pointMax}
  SummaryValue s -> def{nSum = Just s.sum, nCount = Just s.count, nQuantiles = Just $ AE.toJSON s.quantiles}
  ExponentialHistogramValue e ->
    def
      { nSum = e.sum
      , nCount = Just e.count
      , nPointMin = e.pointMin
      , nPointMax = e.pointMax
      , nExpHistScale = Just e.scale
      , nExpHistZeroCount = Just e.zeroCount
      , nExpHistZeroThreshold = Just e.zeroThreshold
      , nExpHistPosOffset = (.bucketOffset) <$> e.pointPositive
      , nExpHistPosBuckets = AE.toJSON . (.bucketCounts) <$> e.pointPositive
      , nExpHistNegOffset = (.bucketOffset) <$> e.pointNegative
      , nExpHistNegBuckets = AE.toJSON . (.bucketCounts) <$> e.pointNegative
      }
  where
    scalar GaugeSum{valueDouble, valueInt} =
      def
        { nValue = valueDouble <|> (fromIntegral <$> valueInt)
        , nValueDouble = valueDouble
        , nValueInt = valueInt
        }


data MetricType = MTGauge | MTSum | MTHistogram | MTExponentialHistogram | MTSummary
  deriving (Eq, Generic, Ord, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON, NFData)
  deriving (FromField, ToField) via WrappedEnum "MT" MetricType
  deriving (HI.DecodeValue, HI.EncodeValue) via WrappedEnum "MT" MetricType


data AggregationTemporality = ATUnspecified | ATDelta | ATCumulative
  deriving (Bounded, Enum, Eq, Generic, Read, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake AggregationTemporality
  deriving (FromField, HI.DecodeValue, HI.EncodeValue, ToField) via WrappedEnum "AT" AggregationTemporality


data MetricDataPoint = MetricDataPoint
  { metricName :: Text
  , metricType :: Text
  , metricUnit :: Text
  , metricDescription :: Text
  , dataPointsCount :: Maybe Int
  , serviceNames :: V.Vector Text
  , metricLabels :: V.Vector Text
  }
  deriving (Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData, ToRow)


metricAttributePaths :: Text -> AE.Value -> [Text]
metricAttributePaths prefix = \case
  AE.Object obj -> KEM.foldMapWithKey (\key -> metricAttributePaths (prefix <> "." <> AEK.toText key)) obj
  _ -> [prefix]


data MetricChartListData = MetricChartListData
  { metricName :: Text
  , metricType :: Text
  , metricUnit :: Text
  , metricDescription :: Text
  , lastSeen :: UTCTime
  , metricLabels :: V.Vector Text
  }
  deriving (Generic, Show)
  deriving anyclass (AE.ToJSON, FromRow, HI.DecodeRow, NFData, ToRow, ToSchema)


-- | Aggregate 'Trace' for a non-empty span batch; accessor parameters keep the
-- full-record and overlay-projection paths on one implementation.
mkTrace :: Text -> (a -> UTCTime) -> (a -> Maybe UTCTime) -> (a -> Maybe Text) -> NonEmpty a -> Trace
mkTrace trId startOf endOf svcOf ne =
  let start = minimum1 $ startOf <$> ne
      end = maximum1 $ (\r -> fromMaybe (startOf r) (endOf r)) <$> ne
      services = V.fromList $ ordNub $ mapMaybe svcOf (toList ne)
      duration = floor $ diffUTCTime end start * 1000000000
   in Trace trId start end duration (length ne) (guarded (not . V.null) services)


-- | Fetch a trace's spans once and return both the aggregate 'Trace' and the
-- spans, so callers rendering the waterfall don't re-query the same trace.
getTraceDetails :: (Labeled "timefusion" Hasql :> es, Log :> es) => Projects.ProjectId -> Text -> Maybe UTCTime -> UTCTime -> Eff es (Maybe (Trace, [OtelLogsAndSpans]))
getTraceDetails pid trId tme now = do
  spans <- getSpanRecordsByTraceId pid trId tme now Nothing
  pure $ viaNonEmpty (\ne -> (mkTrace trId (.start_time) (.end_time) spanServiceName ne, toList ne)) spans


-- | Trace-overlay fetch that excludes raw log payloads and other detail-only
-- fields. Span details still use full-record lookups when explicitly opened.
-- The aggregate covers ALL rows (nameless rows still bound the trace time range
-- and services); only the waterfall conversion filters rows missing required ids.
--
-- @limitM@ pages the fetch; the returned 'Bool' says whether the trace continues
-- past this page, so the caller can offer the next one. The 'Trace' aggregate
-- (span count, duration, services) describes the page, not the whole trace —
-- it is what the header reports, and the header reports what is on screen.
getTraceDetailsForView :: (Labeled "timefusion" Hasql :> es, Log :> es) => Projects.ProjectId -> Text -> Maybe UTCTime -> UTCTime -> Maybe Int -> Eff es (Maybe (Trace, V.Vector SpanRecord, Bool))
getTraceDetailsForView pid trId tme now limitM = do
  (rows, hasMore) <- getTraceRowsWith selectTraceSpanRows (.spanId) (.parentSpanId) pid trId tme now limitM
  pure $ viaNonEmpty (\ne -> (mkTrace trId (.startTime) (.endTime) (resourceServiceName . unAesonTextMaybe . (.resource)) ne, V.mapMaybe (traceSpanRecord trId) (V.fromList (toList ne)), hasMore)) rows


-- | Random-access lookup of a single row by exact (timestamp, id). The caller always
-- has the precise stored timestamp (it originates from a prior query result), so we match
-- @timestamp = ts@ rather than a window — both PG and TF store microsecond precision, which
-- round-trips losslessly through the UTCTime↔Hasql encoder. Exact equality also lets the
-- planner hit the (timestamp, id) ordering instead of scanning a ±window range.
-- The store is chosen here rather than by each caller: telemetry lives in
-- TimeFusion, and a caller that forgot to wrap this read looked the row up in a
-- Postgres table that is empty in production (share links and the events API
-- both 404'd on rows that exist).
otelRecordByProjectAndId :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> UTCTime -> UUID.UUID -> Eff es (Maybe OtelLogsAndSpans)
otelRecordByProjectAndId pid createdAt rdId =
  Hasql.withHasqlTimefusion
    $ Hasql.interpOne
    $ [HI.sql|SELECT |]
    <> otelSpanColsSql
    <> [HI.sql| FROM otel_logs_and_spans where timestamp = #{createdAt} and project_id=#{pid.toText} and id=#{rdId} LIMIT 1|]


-- | Full column list for SELECT against otel_logs_and_spans, in the field
-- order 'OtelLogsAndSpans' expects. Centralised so the trace/log lookups
-- can't drift out of sync.
otelSpanColsSql :: HI.Sql
otelSpanColsSql =
  -- NB: no COALESCE(hashes, '{}'). The 500 that ruled it out is fixed (TF
  -- @monoscope_query_shapes.slt@ §14), but the Maybe on 'hashes' already absorbs
  -- NULL from legacy PG rows, so adding it back would buy nothing.
  --
  -- 'date' fills the partition column position. On PG it's TIMESTAMPTZ, but on
  -- TF it's the Date32 Hive partition key, and DataFusion's date::timestamptz
  -- drops the tz → wire OID 1114 (timestamp) ≠ the UTCTime decoder's 1184
  -- (timestamptz), crashing every TF-routed lookup at this column. Since 'date'
  -- equals 'timestamp' on write and the decoded value is never read, project
  -- the already-tz-aware 'timestamp' here so both stores agree on 1184.
  [HI.sql|project_id, id::text, timestamp, observed_timestamp, context, level, severity, body, attributes, resource,
          hashes, kind, status_code, status_message, COALESCE(start_time, timestamp), end_time, events, links, duration, name, parent_id, summary, timestamp AS date, errors, COALESCE(message_size_bytes, 0)|]


-- | Shared SELECT prefix for span fetchers: given columns, project + timestamp window.
-- The caller appends its own trailing clause, including the leading @AND@ for any extra
-- predicate (so an empty @predSql@ still yields valid SQL).
selectSpansWhere :: HI.Sql -> Text -> UTCTime -> UTCTime -> HI.Sql -> HI.Sql
selectSpansWhere cols pidTxt lo hi predSql =
  [HI.sql|SELECT |]
    <> cols
    <> [HI.sql| FROM otel_logs_and_spans WHERE project_id=#{pidTxt} AND timestamp BETWEEN #{lo} AND #{hi} |]
    <> predSql


selectOtelSpans :: Text -> UTCTime -> UTCTime -> HI.Sql -> HI.Sql
selectOtelSpans = selectSpansWhere otelSpanColsSql


data TraceSpanRow = TraceSpanRow
  { projectIdText :: Text
  , recordId :: Text
  , timestamp :: UTCTime
  , spanId :: Maybe Text
  , parentSpanId :: Maybe Text
  , spanName :: Maybe Text
  , startTime :: UTCTime
  , endTime :: Maybe UTCTime
  , spanKind :: Maybe Text
  , statusCode :: Maybe Text
  , statusMessage :: Maybe Text
  , attributes :: Maybe (AesonText (Map Text AE.Value))
  , events :: Maybe (AesonText AE.Value)
  , resource :: Maybe (AesonText (Map Text AE.Value))
  , duration :: Maybe Int64
  }
  deriving (Generic)
  deriving anyclass (HI.DecodeRow)


-- | The trace id is passed in rather than selected per-row: every row already
-- matched @context___trace_id = trId@ in the WHERE clause.
traceSpanRecord :: Text -> TraceSpanRow -> Maybe SpanRecord
traceSpanRecord trId row = do
  projectId <- UUID.fromText row.projectIdText
  spanIdTxt <- row.spanId
  spanNameTxt <- row.spanName
  pure
    SpanRecord
      { uSpanId = row.recordId
      , projectId
      , timestamp = row.timestamp
      , traceId = trId
      , spanId = spanIdTxt
      , parentSpanId = row.parentSpanId
      , traceState = Nothing
      , spanName = spanNameTxt
      , startTime = row.startTime
      , endTime = row.endTime
      , kind = parseStoredEnum row.spanKind
      , status = parseStoredEnum row.statusCode
      , statusMessage = row.statusMessage
      , attributes = unAesonTextMaybe row.attributes
      , events = fromMaybe AE.Null $ unAesonTextMaybe row.events
      , links = Nothing
      , resource = unAesonTextMaybe row.resource
      , instrumentationScope = AE.Null
      , spanDurationNs = maybe 0 fromIntegral row.duration
      }


selectTraceSpanRows :: Text -> UTCTime -> UTCTime -> HI.Sql -> HI.Sql
selectTraceSpanRows =
  selectSpansWhere
    [HI.sql|project_id, id::text, timestamp, context___span_id, parent_id, name,
            COALESCE(start_time, timestamp), end_time, kind, status_code, status_message, attributes, events, resource, duration|]


-- | How many spans a trace view loads per request when the caller doesn't say.
-- A 1300-span trace is 4.4MB of JSON and ~8s of browser parse; a page of this
-- size renders in a fraction of that, and the viewer asks for more if the answer
-- isn't in it.
defaultTraceSpanPage :: Int
defaultTraceSpanPage = 300


-- | Shared trace fetch: the first @limit@ spans by start time, in a tight window
-- around the reference time (3d lookback when none is given). Returns the page
-- plus whether the trace has more beyond it — one extra row is requested to tell
-- those apart without a second count.
--
-- Missing parents are chased via 'resolveTraceOrphans' against a ±24h window
-- only when the page IS the whole trace: on a truncated page most "missing"
-- parents are simply spans this page didn't reach, and chasing them would fetch
-- exactly the rows the limit exists to avoid. The waterfall already renders
-- unreachable parents as synthetic roots.
--
-- Parameterized by SELECT builder and id accessors so the full-record and
-- overlay-projection row types share one implementation.
getTraceRowsWith :: (HI.DecodeRow a, Labeled "timefusion" Hasql :> es, Log :> es) => (Text -> UTCTime -> UTCTime -> HI.Sql -> HI.Sql) -> (a -> Maybe Text) -> (a -> Maybe Text) -> Projects.ProjectId -> Text -> Maybe UTCTime -> UTCTime -> Maybe Int -> Eff es ([a], Bool)
getTraceRowsWith select spanIdOf parentIdOf pid trId tme now limitM = Hasql.withHasqlTimefusion do
  let baseT = fromMaybe now tme
      (start, end) = case tme of
        Nothing -> (addUTCTime (-(3 * 24 * 3600)) now, now)
        Just ts -> (addUTCTime (-300) ts, addUTCTime 300 ts)
      (wideStart, wideEnd) = (addUTCTime (-86400) baseT, addUTCTime 86400 baseT)
      limit = min 5000 $ max 50 $ fromMaybe defaultTraceSpanPage limitM
      resolveHop ids = Hasql.interp $ select pid.toText wideStart wideEnd [HI.sql| AND context___trace_id=#{trId} AND context___span_id = ANY(#{ids})|]
  probe <- Hasql.interp $ select pid.toText start end [HI.sql| AND context___trace_id=#{trId} ORDER BY start_time ASC LIMIT #{limit + 1}|]
  let hasMore = length probe > limit
      initial = take limit probe
  if hasMore
    then pure (initial, True)
    else (,False) <$> resolveTraceOrphans pid trId resolveHop spanIdOf parentIdOf initial


-- | A database-span pattern worth a performance issue, as found in one trace.
data PerfCandidate = PerfCandidate
  { traceId :: Text
  , parentId :: Maybe Text
  , query :: Text
  , operationKey :: Text
  , occurrences :: Int
  , durationNs :: Int64
  , at :: UTCTime
  , service :: Maybe Text
  , dbSystem :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


data HttpComparison = HttpComparison
  { service :: Text
  , method :: Text
  , route :: Text
  , previousRequests :: Double
  , requests :: Double
  , previousFailures :: Double
  , failures :: Double
  , previousP95 :: Double
  , p95 :: Double
  }
  deriving stock (Generic)
  deriving anyclass (HI.DecodeRow)


-- Compare adjacent hours by route template. Never group by a raw URL.
httpComparisons :: DB es => Projects.ProjectId -> UTCTime -> Eff es [HttpComparison]
httpComparisons pid now = do
  let cutoff = addUTCTime (-3600) now
  Hasql.interp
    [HI.sql| SELECT coalesce(resource___service___name, ''), coalesce(attributes___http___request___method, ''), coalesce(attributes___http___route, ''),
                    count(*) FILTER (WHERE timestamp < #{cutoff})::double precision,
                    count(*) FILTER (WHERE timestamp >= #{cutoff})::double precision,
                    count(*) FILTER (WHERE timestamp < #{cutoff} AND attributes___http___response___status_code >= 500)::double precision,
                    count(*) FILTER (WHERE timestamp >= #{cutoff} AND attributes___http___response___status_code >= 500)::double precision,
                    (approx_percentile_cont(duration, 0.95) FILTER (WHERE timestamp < #{cutoff}) / 1e6)::double precision,
                    (approx_percentile_cont(duration, 0.95) FILTER (WHERE timestamp >= #{cutoff}) / 1e6)::double precision
             FROM otel_logs_and_spans
             WHERE project_id = #{pid.toText} AND timestamp >= #{addUTCTime (-7200) now} AND timestamp < #{now}
               AND kind = 'server' AND attributes___http___response___status_code BETWEEN 100 AND 599 AND duration IS NOT NULL
             GROUP BY 1, 2, 3
             HAVING count(*) FILTER (WHERE timestamp < #{cutoff}) >= 50 AND count(*) FILTER (WHERE timestamp >= #{cutoff}) >= 50
             ORDER BY count(*) DESC LIMIT 500 |]


-- | N+1 candidates: the same query run at least 5 times under one parent span in one
-- trace, costing 50ms or more together. Slow candidates: single queries over 1s.
-- Both read database spans (@db.query.text@) in @[from, to)@ and return the costliest.
selectPerfCandidates :: DB es => Projects.ProjectId -> UTCTime -> UTCTime -> Eff es ([PerfCandidate], [PerfCandidate])
selectPerfCandidates pid from to =
  (,)
    <$> Hasql.interp
      [HI.sql| SELECT context___trace_id, parent_id, ^{normalizedQuery}, md5(^{normalizedQuery}),
                      count(*)::bigint, sum(exec_ns)::bigint, min(timestamp), resource___service___name, max(attributes___db___system___name)
               ^{dbSpans} AND parent_id IS NOT NULL
               GROUP BY context___trace_id, parent_id, ^{normalizedQuery}, resource___service___name
               HAVING count(*) >= 5 AND sum(exec_ns) >= 50000000
               ORDER BY sum(exec_ns) DESC LIMIT 50 |]
    <*> Hasql.interp
      [HI.sql| SELECT context___trace_id, parent_id, ^{normalizedQuery}, md5(^{normalizedQuery}),
                      1::bigint, exec_ns, timestamp, resource___service___name, attributes___db___system___name
               ^{dbSpans} AND exec_ns > 1000000000
               ORDER BY exec_ns DESC LIMIT 50 |]
  where
    -- exec_ns: a DB span's own time, less what it queued for a pool connection, never below 0.
    -- A cheap lookup stuck behind a busy pool is a capacity problem, not a slow query (#803).
    dbSpans =
      [HI.sql| FROM (SELECT context___trace_id, parent_id, attributes___db___query___summary, attributes___db___query___text, timestamp, resource___service___name, attributes___db___system___name,
                            CASE WHEN own_ns > 0 THEN own_ns ELSE 0 END AS exec_ns
                     FROM (SELECT *, ^{queryExecutionNs} AS own_ns
                           FROM otel_logs_and_spans
                           WHERE project_id = #{pid.toText} AND timestamp >= #{from} AND timestamp < #{to} AND attributes___db___query___text IS NOT NULL AND context___trace_id IS NOT NULL) own) spans
               WHERE TRUE |]


-- Literals out, so `WHERE id = 1` and `WHERE id = 2` group as one query. Both engines
-- (Postgres, DataFusion) accept this regexp_replace form.
normalizedQuery :: HI.Sql
normalizedQuery = [HI.sql|regexp_replace(regexp_replace(COALESCE(attributes___db___query___summary, attributes___db___query___text), '''[^'']*''', '?', 'g'), '[0-9]+', '?', 'g')|]


queryExecutionNs :: HI.Sql
queryExecutionNs = [HI.sql|duration - COALESCE((attributes->'db'->'client'->'connection'->>'wait_time')::float * 1e9, 0)::bigint|]


-- | Repeated work is a lead. Its summed span time can overlap, so it is
-- unsuitable for estimating CPU costs or predicting latency savings.
traceEnvironment :: HI.Sql
traceEnvironment = [HI.sql|lower(coalesce(nullif(resource___deployment___environment___name, ''), resource->'deployment'->'environment'->>'name', resource->'deployment'->>'environment'))|]


traceServices :: Text -> HI.Sql
traceServices service = case T.stripPrefix "srv-captain--" service of
  Just app | not (T.null app) -> [HI.sql|resource___service___name IN (#{service}, #{app})|]
  _ -> [HI.sql|resource___service___name = #{service}|]


productionRevision :: HI.Sql
productionRevision =
  [HI.sql|lower(coalesce(nullif(resource->'vcs'->'ref'->'head'->>'revision',''), nullif(resource->'vcs'->'repository'->'ref'->>'revision',''),
                        nullif(resource->'git'->'commit'->>'sha',''), nullif(resource___service___version,'')))|]


-- A trace counts once, and only if all its mapped revision labels agree.
observedRevisions :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> NonEmpty (Maybe Text) -> UTCTime -> UTCTime -> Eff es [(Text, Int64)]
observedRevisions pid services from to =
  Hasql.boundTimefusion 10000
    $ Hasql.interpTimefusion
      [HI.sql|SELECT version, count(*)::bigint FROM (
        SELECT min(^{productionRevision}) AS version, max(timestamp) AS seen
        FROM otel_logs_and_spans
        WHERE project_id = #{pid.toText} AND timestamp BETWEEN #{from} AND #{to}
          AND ^{traceEnvironment} IN ('prod','production') AND (^{scope})
          AND context___trace_id <> '' AND context___trace_id <> '00000000000000000000000000000000'
        GROUP BY context___trace_id HAVING min(^{productionRevision}) = max(^{productionRevision})
      ) WHERE length(version) IN (40,64) GROUP BY version ORDER BY max(seen) DESC LIMIT 5|]
  where
    scope = foldl' (\a b -> [HI.sql|^{a} OR ^{b}|]) [HI.sql|FALSE|] $ maybe [HI.sql|TRUE|] traceServices <$> services


failedResend :: HI.Sql
failedResend =
  [HI.sql|kind = 'client' AND attributes___http___request___resend_count >= 2
    AND (attributes___http___response___status_code BETWEEN 500 AND 599 OR attributes___http___response___status_code = 429
      OR (attributes___http___response___status_code IS NULL AND status_code = 'ERROR'))|]


repeatedOperation :: HI.Sql
repeatedOperation = [HI.sql|parent_id <> '' AND count(*) >= 5 AND sum(ns) >= 50000000|]


data Opportunity = Opportunity
  { signal :: Text
  , service :: Text
  , operationKey :: Text
  , route :: Maybe Text
  , traces :: Int64
  , users :: Maybe Int64
  , userTraces :: Int64
  , spans :: Int64
  , pricedCalls :: Int64
  , costUsd :: Maybe Double
  , maxCalls :: Int64
  , p95Ms :: Double
  , totalMs :: Double
  , elapsedP95Ms :: Maybe Double
  , overlapTraces :: Int64
  , exampleTrace :: Maybe Text
  , observedAt :: UTCTime
  , production :: Bool
  }
  deriving stock (Generic)
  deriving anyclass (AE.ToJSON, HI.DecodeRow)


-- Group by normalized operations, but send only route templates and opaque
-- keys to the routine. It can inspect an example inside the project's tools.
improvementOpportunities :: DB es => Projects.ProjectId -> UTCTime -> UTCTime -> Eff es [Opportunity]
improvementOpportunities pid from to =
  Hasql.interp
    [HI.sql|WITH spans AS (
       SELECT resource___service___name AS service, context___trace_id AS tid, parent_id, timestamp, start_time, end_time, duration,
         coalesce(^{traceEnvironment} IN ('prod','production'),false) AS prod, nullif(attributes___user___id,'') AS uid,
         CASE WHEN attributes___db___query___text <> '' THEN 'db'
              WHEN kind = 'server' AND attributes___http___route <> '' THEN 'route'
              WHEN ^{failedResend} THEN 'retry'
              WHEN kind = 'internal' AND parent_id <> '' AND name <> '' THEN 'work' END AS category,
         CASE WHEN attributes___db___query___text <> '' THEN ^{normalizedQuery}
              WHEN kind = 'server' THEN concat(coalesce(attributes___http___request___method, ''), ' ', attributes___http___route)
              ELSE name END AS op,
         CASE WHEN attributes___gen_ai___operation___name = ANY(#{V.fromList GenAI.inferenceOps}::text[])
           THEN concat('model:',attributes___gen_ai___operation___name,':',attributes___gen_ai___request___model) END AS model,
         attributes___gen_ai___usage___cost AS cost,
         CASE WHEN attributes___db___query___text <> '' THEN ^{queryExecutionNs} ELSE duration END AS ns,
         attributes___http___request___resend_count AS resend
       FROM otel_logs_and_spans
       WHERE project_id = #{pid.toText} AND timestamp >= #{from} AND timestamp < #{to} AND duration > 0
         AND resource___service___name <> '' AND context___trace_id <> '' AND context___trace_id <> '00000000000000000000000000000000'
         AND coalesce(^{traceEnvironment}, 'production') IN ('prod','production')
     ), attributed AS (
       SELECT *, CASE WHEN min(uid) OVER per_trace = max(uid) OVER per_trace THEN min(uid) OVER per_trace END AS actor,
         unnest(CASE WHEN model IS NULL THEN ARRAY[category] ELSE ARRAY[category,'inference'] END) AS source
       FROM spans WINDOW per_trace AS (PARTITION BY service, tid)
     ), classified AS (
       SELECT *, CASE WHEN source='inference' THEN model ELSE op END AS operation,
         CASE WHEN source='inference' AND cost >= 0 THEN cost END AS usd FROM attributed
     ), observations AS (
       SELECT service, tid, max(actor) AS uid, operation, max(timestamp) AS observed, bool_and(prod) AS prod,
         CASE WHEN source='db' AND ^{repeatedOperation} THEN 'n_plus_one'
              WHEN source='db' AND max(ns) >= 1000000000 THEN 'slow_query'
              WHEN source='route' THEN 'slow_endpoint'
              WHEN source='retry' THEN 'excessive_retries'
              WHEN source='inference' THEN 'inference_cost'
              WHEN source='work' AND ^{repeatedOperation} THEN 'repeated_work' END AS signal,
         CASE WHEN source='retry' THEN max(resend)+1 ELSE count(*) END AS calls,
         count(*) AS spans, count(usd) AS priced, sum(usd) AS spend,
         sum(ns) / 1e6 AS ms, sum(duration) / 1e6 AS span_ms,
         CASE WHEN count(start_time) = count(*) AND count(end_time) = count(*) AND bool_and(end_time > start_time)
           THEN round((date_part('epoch', max(end_time)) - date_part('epoch', min(start_time))) * 1000, 3) END AS elapsed_ms
       FROM classified WHERE source IS NOT NULL AND operation <> '' AND ns > 0
       GROUP BY service, tid, parent_id, operation, source
     ) SELECT signal, CASE WHEN regexp_like(service,'^[a-zA-Z0-9._-]{1,120}$') THEN service ELSE md5(service) END,
              md5(operation), CASE WHEN signal='slow_endpoint' AND regexp_like(operation,'^[A-Z]+ /[a-zA-Z0-9/._:{}*-]{0,160}$') THEN operation END,
              count(DISTINCT tid)::bigint, nullif(count(DISTINCT uid),0)::bigint, count(DISTINCT tid) FILTER (WHERE uid IS NOT NULL)::bigint,
              sum(spans)::bigint, sum(priced)::bigint, sum(spend)::double precision, max(calls)::bigint,
              approx_percentile_cont(ms,0.95)::double precision, sum(ms)::double precision,
              approx_percentile_cont(elapsed_ms,0.95)::double precision, count(DISTINCT tid) FILTER (WHERE span_ms > elapsed_ms + 1)::bigint,
              first_value(CASE WHEN regexp_like(tid,'^[a-f0-9]{32}$') THEN tid END ORDER BY observed DESC, tid DESC),
              max(observed), bool_and(prod) AND regexp_like(service,'^[a-zA-Z0-9._-]{1,120}$')
       FROM observations WHERE signal IS NOT NULL GROUP BY signal, service, operation
       HAVING count(DISTINCT tid) >= 3 AND (signal <> 'slow_endpoint' OR
          (count(DISTINCT tid) FILTER (WHERE ms >= 500) >= 3 AND approx_percentile_cont(ms,0.95) >= 500))
          AND (signal <> 'inference_cost' OR (count(DISTINCT tid) FILTER (WHERE priced > 0) >= 3 AND sum(spend) > 0))
       ORDER BY (row_number() OVER (PARTITION BY signal ORDER BY CASE WHEN signal='inference_cost' THEN sum(spend) ELSE sum(ms) END DESC, service, operation) = 1) DESC,
         sum(ms) DESC, service, operation LIMIT 12|]


-- | Name of a span in a trace, and the trace's root span name, near @at@.
spanAndRootNames :: DB es => Projects.ProjectId -> Text -> Maybe Text -> UTCTime -> Eff es (Maybe Text, Maybe Text)
spanAndRootNames pid tid spanIdM at = do
  rows <-
    Hasql.interp @[(Maybe Text, Maybe Text, Maybe Text)]
      [HI.sql| SELECT context___span_id, parent_id, name FROM otel_logs_and_spans
               WHERE project_id = #{pid.toText} AND context___trace_id = #{tid}
                 AND timestamp BETWEEN #{addUTCTime (-300) at} AND #{addUTCTime 300 at}
                 AND (context___span_id = #{spanIdM} OR parent_id IS NULL OR parent_id = '') LIMIT 20 |]
  pure
    ( asum [n | isJust spanIdM, (sid, _, n) <- rows, sid == spanIdM]
    , asum [n | (_, par, n) <- rows, maybe True T.null par]
    )


-- | The browser SDK's click and dead-click spans (carrying @session.id@) in @[from, to)@.
selectClickSpans :: DB es => Projects.ProjectId -> UTCTime -> UTCTime -> Eff es [OtelLogsAndSpans]
selectClickSpans pid from to =
  Hasql.interp $ selectOtelSpans pid.toText from to [HI.sql| AND name IN ('click', 'dead_click') AND attributes___session___id IS NOT NULL ORDER BY timestamp LIMIT 20000 |]


-- | The newest 5000 spans or logs with this name in @[from, to)@, optionally one cron monitor's (@monitor.slug@).
-- The slug filters before the cap: filtered after it, a busy project's other check-ins hide a monitor's run.
selectNamedRecords :: DB es => Projects.ProjectId -> Text -> Maybe Text -> UTCTime -> UTCTime -> Eff es [OtelLogsAndSpans]
selectNamedRecords pid name slug from to =
  Hasql.interp
    $ selectOtelSpans pid.toText from to
    $ [HI.sql| AND name = #{name} |]
    <> foldMap (\s -> [HI.sql| AND attributes->'monitor'->>'slug' = #{s} |]) slug
    <> [HI.sql| ORDER BY timestamp DESC LIMIT 5000 |]


-- | The first error hash (@err:…@) carried by any record of this trace within an hour of @at@.
traceErrorHash :: DB es => Projects.ProjectId -> Text -> UTCTime -> Eff es (Maybe Text)
traceErrorHash pid tid at =
  Hasql.interpOne
    [HI.sql| SELECT h FROM (SELECT unnest(hashes) AS h FROM otel_logs_and_spans
               WHERE project_id = #{pid.toText} AND context___trace_id = #{tid} AND timestamp BETWEEN #{addUTCTime (-3600) at} AND #{addUTCTime 3600 at}) t
             WHERE h LIKE 'err:%' LIMIT 1 |]


-- | The largest burst per key: at least @minCount@ events within @window@ seconds, each
-- still carrying its record. Rage clicks are bursts of clicks on one element in one session.
--
-- >>> import Data.Time (UTCTime (..), fromGregorian)
-- >>> let t s = UTCTime (fromGregorian 2026 1 1) s
-- >>> map (fmap length) $ bursts (\t -> t) 3 2 [("save", t 0), ("save", t 0.5), ("save", t 1.2), ("save", t 9), ("nav", t 0), ("nav", t 5)]
-- [("save",3)]
bursts :: Ord k => (a -> UTCTime) -> Int -> NominalDiffTime -> [(k, a)] -> [(k, NonEmpty a)]
bursts at minCount window evs =
  [ (k, best)
  | (k, xs) <- Map.toList $ Map.fromListWith (flip (<>)) [(k, [x]) | (k, x) <- evs]
  , Just best <- [listToMaybe $ sortOn (Down . length) [w | w <- windows (sortOn at xs), length w >= minCount]]
  ]
  where
    windows xs = [s :| takeWhile (\x -> diffUTCTime (at x) (at s) <= window) rest | (s : rest) <- tails xs]


-- | Which event to open from @from@: the nearest older or newer one, or the richest of the day before
-- (Sentry's "Recommended": a replay session, then a user, then a URL, newest first).
data EventStep = Older | Newer | Recommended
  deriving stock (Eq, Read, Show)
  deriving (FromHttpApiData, ToHttpApiData) via WrappedEnumSC 'Nothing "" EventStep


-- | The traced event carrying @hashKey@ nearest to @from@ in one direction, within a
-- day of it: the hash test is an unindexed array scan, so the window bounds its cost.
adjacentHashEvent :: DB es => Projects.ProjectId -> Text -> EventStep -> UTCTime -> Eff es (Maybe (Text, UTCTime))
adjacentHashEvent pid hashKey step from = case step of
  Recommended -> nearest lo hi
  Older -> viaBuckets
  Newer -> viaBuckets
  where
    -- With no other event in the window the plain lookup read the whole day raw (57 s on
    -- shipbubble). Look beside @from@ first; failing that, ask which 30-minute buckets hold the
    -- hash (served by TimeFusion's per-hash rollup, ~0.4 s) and read only those, falling back
    -- to the full window if every bucket asked for comes back empty.
    viaBuckets =
      nearest nearLo nearHi >>= \case
        Just found -> pure (Just found)
        Nothing -> do
          -- `count(*)` is what lets TimeFusion answer this from its hashes_30m rollup.
          buckets :: V.Vector (Int, Int) <-
            Hasql.interp
              [HI.sql| SELECT extract(epoch from time_bucket('30 minutes', timestamp))::bigint, count(*)::bigint FROM otel_logs_and_spans
                       WHERE project_id = #{pid.toText} AND timestamp BETWEEN #{lo} AND #{hi} AND #{hashKey} = ANY(hashes)
                       GROUP BY 1 ORDER BY 1 ^{direction} LIMIT #{bucketsAsked} |]
          let bucket (start, _) = let s = posixSecondsToUTCTime (fromIntegral start) in nearest (max lo s) (min hi (addUTCTime bucketWidth s))
          found <- firstJustM bucket (V.toList buckets)
          if isNothing found && V.length buckets == bucketsAsked then nearest lo hi else pure found
    nearest a b =
      Hasql.interpOne
        [HI.sql| SELECT context___trace_id, timestamp FROM otel_logs_and_spans
                 WHERE project_id = #{pid.toText} AND timestamp BETWEEN #{a} AND #{b} AND timestamp <> #{from}
                   AND #{hashKey} = ANY(hashes) AND context___trace_id IS NOT NULL AND context___trace_id <> ''
                 ORDER BY ^{order} LIMIT 1 |]
    bucketsAsked = 6 :: Int
    bucketWidth = 1800 :: NominalDiffTime
    (nearLo, nearHi, direction) = case step of
      Older -> (max lo (addUTCTime (negate bucketWidth) from), from, [HI.sql| DESC |])
      Newer -> (from, min hi (addUTCTime bucketWidth from), [HI.sql| ASC |])
      Recommended -> (lo, hi, [HI.sql| DESC |])
    -- Each window lies on one side of @from@, so the nearest event is simply the newest
    -- older one or the oldest newer one: a plain timestamp order lets TimeFusion stop at
    -- the first match instead of reading every hash hit of the day (1.5-1.9 s -> 0.15 s).
    (lo, hi, order) = case step of
      Older -> (addUTCTime (-86400) from, from, [HI.sql| timestamp DESC |])
      Newer -> (from, addUTCTime 86400 from, [HI.sql| timestamp ASC |])
      Recommended ->
        ( addUTCTime (-86400) from
        , from
        , [HI.sql| (CASE WHEN attributes___session___id <> '' THEN 4 ELSE 0 END) + (CASE WHEN attributes___user___id <> '' OR attributes___user___email <> '' THEN 2 ELSE 0 END)
                 + (CASE WHEN attributes___url___full <> '' OR attributes___url___path <> '' THEN 1 ELSE 0 END) DESC, timestamp DESC |]
        )


-- | First/recent trace_id for a (project, method, url_path) within two hours of @anchor@ (the
-- issue's creation for First, its last update for Recent). The anchor keeps it a narrow TF
-- scan: a 7-day method + route search read ~6 GB per branch per issue page (#1046). Tie-broken
-- by id for stable nav; one branch per url-path source so neither ORs across columns.
getEndpointTraceId :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> Text -> Text -> Bool -> UTCTime -> Eff es (Maybe (Text, UTCTime))
getEndpointTraceId pid method urlPath isFirst anchor =
  Hasql.withHasqlTimefusion
    $ Hasql.interpOne
    $ [HI.sql| SELECT context___trace_id, start_time FROM ( |]
    <> branch [HI.sql| attributes___url___path = #{urlPath} |]
    <> [HI.sql| UNION ALL |]
    <> branch [HI.sql| attributes___http___route = #{urlPath} |]
    <> [HI.sql| ) c |]
    <> orderSql
    <> [HI.sql| LIMIT 1 |]
  where
    (lo, hi) = (addUTCTime (-3600) anchor, addUTCTime 3600 anchor)
    orderSql = bool [HI.sql| ORDER BY start_time DESC, id DESC |] [HI.sql| ORDER BY start_time ASC, id ASC |] isFirst
    branch pathPred =
      [HI.sql| (SELECT context___trace_id, start_time, id FROM otel_logs_and_spans
                WHERE project_id = #{pid.toText}
                  AND timestamp BETWEEN #{lo} AND #{hi}
                  AND attributes___http___request___method = #{method}
                  AND |]
        <> pathPred
        -- <> '' also filters NULLs; trace-less rows store '' (not NULL) for trace_id.
        <> [HI.sql| AND context___trace_id <> '' |]
        <> orderSql
        <> [HI.sql| LIMIT 1) |]


-- | Up to this many extra round-trips to chase chains of late-ingested parents.
maxOrphanResolverHops :: Int
maxOrphanResolverHops = 3


resolveTraceOrphans :: Log :> es => Projects.ProjectId -> Text -> ([Text] -> Eff es [a]) -> (a -> Maybe Text) -> (a -> Maybe Text) -> [a] -> Eff es [a]
resolveTraceOrphans pid trId fetch spanIdOf parentIdOf initial = do
  -- Parent_ids referenced by some span in the batch but not present (and not empty).
  let missing rs = let present = S.fromList $ mapMaybe spanIdOf rs in ordNub [p | r <- rs, Just p <- [parentIdOf r], not (T.null p), not (S.member p present)]
      go !acc !hop !ids
        | hop >= maxOrphanResolverHops || null ids = pure acc
        | otherwise = do
            extras <- fetch ids
            if null extras
              then pure acc
              else let acc' = acc <> extras in go acc' (hop + 1) (missing acc')
  resolved <- go initial 0 (missing initial)
  -- Info, not attention: a producer that never exports the parent (an uninstrumented upstream,
  -- the OTel demo's load generator) misses it on every view, and the waterfall already shows it.
  whenNotNull (missing resolved) \stillMissing ->
    Log.logInfo "TRACE_ORPHAN_PARENTS_UNRESOLVED"
      $ AE.object
        [ "project_id" AE..= pid.toText
        , "trace_id" AE..= trId
        , "missing_count" AE..= length stillMissing
        , "missing_sample" AE..= NE.take 5 stillMissing
        ]
  pure resolved


-- | Full-record spans for a trace, paged like 'getTraceDetailsForView'. Callers
-- here look up one span (detail panel, waterfall keyboard nav) rather than
-- drawing the whole trace, so they should pass a limit generous enough to
-- contain the span they are searching for — a render-sized page would silently
-- anchor them on the first span instead.
getSpanRecordsByTraceId :: (Labeled "timefusion" Hasql :> es, Log :> es) => Projects.ProjectId -> Text -> Maybe UTCTime -> UTCTime -> Maybe Int -> Eff es [OtelLogsAndSpans]
getSpanRecordsByTraceId pid trId tme now limitM =
  fst <$> getTraceRowsWith selectOtelSpans (\r -> r.context >>= (.span_id)) (.parent_id) pid trId tme now limitM


-- | How 'spanRecordInTrace' picks its span within the trace.
data SpanMatch = SpanByName Text | SpanBySpanId Text


-- | Canonical stored name for the SDK payload span; ingestion (OtlpServer)
-- renames every wire name in 'sdkSpanNames' to it, so store-side matches may
-- use this name alone.
sdkSpanStoredName :: Text
sdkSpanStoredName = "monoscope.http"


-- | Names the SDK payload span arrives under.
sdkSpanNames :: [Text]
sdkSpanNames = ["apitoolkit-http-span", sdkSpanStoredName]


-- | Earliest span in a trace matching by name or span id, bounded to a timestamp
-- window so both stores partition-prune instead of scanning the trace's history.
spanRecordInTrace :: DB es => Projects.ProjectId -> Text -> (UTCTime, UTCTime) -> SpanMatch -> Eff es (Maybe OtelLogsAndSpans)
spanRecordInTrace pid trId (lo, hi) match =
  Hasql.interpOne
    $ selectOtelSpans pid.toText lo hi
    $ [HI.sql| AND context___trace_id = #{trId} |]
    <> ( case match of
           SpanByName n -> [HI.sql| AND name = #{n} |]
           SpanBySpanId s -> [HI.sql| AND context___span_id = #{s} |]
       )
    <> [HI.sql| ORDER BY start_time ASC LIMIT 1 |]


-- | Metric catalogue, optionally with a datapoint count per metric.
--
-- 'CatalogOnly' is what a page load wants: the catalogue comes from @otel_metrics_meta@ and
-- touches no datapoint rows at all, so the table renders immediately and 'dataPointsCount'
-- stays 'Nothing' until the counts endpoint fills it in.
--
-- 'CatalogWithCounts' carries a **required** window, not @(Maybe, Maybe)@. It used to be
-- optional and the filter was only emitted when the upper bound was present, so a caller
-- with no time parameters — which is exactly what @/metrics?tab=datapoints@ was, since
-- the old @Utils.parseTime@ returned @(Nothing, Nothing)@ when given none — silently ran
-- @SELECT metric_name, COUNT(*) FROM otel_metrics WHERE project_id = ?@ across the project's
-- entire history. On the demo project (~2.4M metric rows per hour) that never returned: the
-- page hung until TimeFusion cancelled it with @57014 statement timeout@. Unbounded
-- aggregates are also what has OOM-killed TimeFusion before, so the type still refuses one.
data DataPointLoad = CatalogOnly | CatalogWithCounts (UTCTime, UTCTime)


getDataPointsData :: (DB es, Labeled "timefusion" Hasql :> es) => DataPointLoad -> Projects.ProjectId -> Eff es [MetricDataPoint]
getDataPointsData load pid = do
  catalog <-
    Hasql.interp
      [HI.sql| SELECT metric_name, MAX(metric_type), MAX(metric_unit), MAX(metric_description),
      NULL::bigint, ARRAY_AGG(DISTINCT service_name), '{}'::text[]
    FROM otel_metrics_meta WHERE project_id = #{unUUIDId pid}
    GROUP BY metric_name |]
  case load of
    CatalogOnly -> pure catalog
    CatalogWithCounts (from, to) -> do
      counts :: V.Vector (Text, Int) <-
        Hasql.withHasqlTimefusion
          $ Hasql.interp [HI.sql| SELECT metric_name, COUNT(*)::bigint FROM otel_metrics WHERE project_id = #{pid.toText} AND timestamp BETWEEN #{from} AND #{to} GROUP BY metric_name |]
      let countByName = Map.fromList $ V.toList counts
      pure $ fmap (\m -> m{dataPointsCount = Just $ Map.findWithDefault 0 m.metricName countByName}) catalog


getMetricData :: DB es => Projects.ProjectId -> Text -> Eff es (Maybe MetricDataPoint)
getMetricData pid metricName =
  Hasql.interpOne
    [HI.sql| SELECT metric_name, MAX(metric_type), MAX(metric_unit), MAX(metric_description),
      NULL::bigint, ARRAY_AGG(DISTINCT service_name),
      COALESCE(ARRAY_AGG(DISTINCT label) FILTER (WHERE label IS NOT NULL), '{}'::text[])
    FROM otel_metrics_meta
    LEFT JOIN LATERAL unnest(metric_labels) AS label ON TRUE
    WHERE project_id = #{unUUIDId pid} AND metric_name = #{metricName}
    GROUP BY metric_name |]


-- | One OTLP exemplar as ingestion stores it: the trace/span it was recorded in,
-- its own timestamp, and the measured value. Trace and span ids are lowercase hex
-- (OtlpServer hex-encodes them), so they compare directly against
-- @context___trace_id@ / @context___span_id@ on the spans table.
data ExemplarPoint = ExemplarPoint
  { traceId :: Text
  , spanId :: Text
  , timestamp :: UTCTime
  , value :: Double
  }
  deriving (Eq, Generic, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake ExemplarPoint


-- | An exemplar plus the metric series it came from.
data MetricExemplar = MetricExemplar
  { metricName :: Text
  , serviceName :: Text
  , metricUnit :: Text
  , point :: ExemplarPoint
  }
  deriving (Eq, Generic, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake MetricExemplar


-- | Decode a row's @exemplars@ column, dropping entries that name no trace — they
-- link to nothing, so they are not exemplars as far as the product is concerned.
--
-- >>> let j t = fromMaybe AE.Null (AE.decodeStrict (encodeUtf8 (t :: Text)))
-- >>> exemplarPoints (j "[{\"trace_id\":\"ab\",\"span_id\":\"cd\",\"timestamp\":\"2026-08-25T11:39:45.5Z\",\"value\":2.5}]")
-- [ExemplarPoint {traceId = "ab", spanId = "cd", timestamp = 2026-08-25 11:39:45.5 UTC, value = 2.5}]
-- >>> exemplarPoints (j "[{\"trace_id\":\"\",\"span_id\":\"\",\"timestamp\":\"2026-08-25T11:39:45Z\",\"value\":1}]")
-- []
-- >>> exemplarPoints (j "[]") <> exemplarPoints AE.Null <> exemplarPoints (j "\"nonsense\"")
-- []
exemplarPoints :: AE.Value -> [ExemplarPoint]
exemplarPoints v = filter (not . T.null . (.traceId)) $ fromMaybe [] (AET.parseMaybe AE.parseJSON v)


-- | Which exemplars 'metricExemplars' looks for: the ones recorded inside a given
-- trace, or the ones a given metric carries.
data ExemplarScope = ExemplarsOfTrace Text | ExemplarsOfMetric Text


-- | Exemplars in @(lo, hi)@, bounded and capped on both sides of the parse.
--
-- Two things the shape has to respect. @exemplars@ reports as jsonb over
-- TimeFusion's pgwire even under a @::text@ cast, so it is selected bare and
-- decoded as a JSON value; the @::text@ casts stay in the predicate, where both
-- stores agree. And an exemplar's own timestamp is not its row's — a cumulative
-- histogram re-exports a weeks-old exemplar for every bucket it has not hit since
-- — so the window is applied again to the parsed points, not just to @timestamp@.
metricExemplars :: Labeled "timefusion" Hasql :> es => Projects.ProjectId -> ExemplarScope -> (UTCTime, UTCTime) -> Int -> Eff es [MetricExemplar]
metricExemplars pid scope (lo, hi) limit = do
  rows :: V.Vector (Text, Maybe Text, Text, AE.Value) <-
    Hasql.withHasqlTimefusion
      $ Hasql.interp
      $ [HI.sql| SELECT metric_name, resource___service___name, metric_unit, exemplars
                 FROM otel_metrics
                 WHERE project_id = #{pid.toText} AND timestamp BETWEEN #{lo} AND #{hi} |]
      <> ( case scope of
             ExemplarsOfTrace trId -> [HI.sql| AND exemplars::text LIKE #{"%" <> trId <> "%"} |]
             ExemplarsOfMetric name -> [HI.sql| AND metric_name = #{name} AND length(exemplars::text) > 2 |]
         )
      <> [HI.sql| ORDER BY timestamp DESC LIMIT #{limit} |]
  pure
    $ take limit
    $ sortOn (Down . (.value) . (.point))
    $ ordNubOn
      ((.traceId) . (.point))
      [ MetricExemplar{metricName, serviceName = fromMaybe "" serviceName, metricUnit, point}
      | (metricName, serviceName, metricUnit, exemplars) <- V.toList rows
      , point <- exemplarPoints exemplars
      , point.timestamp >= lo && point.timestamp <= hi
      , case scope of ExemplarsOfTrace trId -> point.traceId == trId; ExemplarsOfMetric _ -> True
      ]


-- | The predicate for rows of @tbl@ RECEIVED in @(s, e]@. Usage is metered on
-- `ingested_at` because `timestamp` is the sender's: a back-dated row would fall
-- outside every window. Rows stored before TimeFusion stamped the column fall
-- back to `timestamp`, as does a store that lacks the column, so this is safe to
-- deploy first. Rows dated before the window's 'retentionHorizon' are not billed:
-- retention deletes them anyway, and the bound is what lets TimeFusion prune date partitions
-- (unbounded, a count read a project's whole history and timed out ~40 times an hour).
receivedIn :: Labeled "timefusion" Hasql :> es => HI.Sql -> Eff es (UTCTime -> UTCTime -> HI.Sql)
receivedIn tbl = do
  stamped <- isRight <$> trySync (Hasql.withHasqlTimefusion $ void $ Hasql.interpOne @(HI.OneColumn (Maybe UTCTime)) [HI.sql| SELECT ingested_at FROM ^{tbl} LIMIT 0 |])
  pure \s e ->
    let retained = [HI.sql| AND timestamp > #{retentionHorizon s}|]
     in case receiptFilter stamped s of
          ByReceipt -> [HI.sql| ingested_at > #{s} AND ingested_at <= #{e}|] <> retained
          ByReceiptOrLegacyTimestamp -> [HI.sql| ((ingested_at > #{s} AND ingested_at <= #{e}) OR (ingested_at IS NULL AND timestamp > #{s} AND timestamp <= #{e}))|] <> retained
          ByTimestamp -> [HI.sql| timestamp > #{s} AND timestamp <= #{e}|]


data ReceiptFilter = ByReceipt | ByReceiptOrLegacyTimestamp | ByTimestamp
  deriving stock (Eq, Show)


-- | TimeFusion stamps @ingested_at@ on every row it has received since 2026-12-05 (TF #509 rolled
-- out 12-04), so only windows that start earlier can hold unstamped rows. The legacy fallback
-- costs ~36x: one day of the busiest project took 21.5s with it and 0.6s without (warm cache),
-- and a cold day hit TimeFusion's statement timeout and failed the usage report.
--
-- >>> let t d = UTCTime (fromGregorian 2026 12 d) 0
-- >>> [receiptFilter True (t 5), receiptFilter True (addUTCTime (-1) (t 5)), receiptFilter False (t 6)] :: [ReceiptFilter]
-- [ByReceipt,ByReceiptOrLegacyTimestamp,ByTimestamp]
receiptFilter :: Bool -> UTCTime -> ReceiptFilter
receiptFilter stamped windowStart
  | not stamped = ByTimestamp
  | windowStart >= UTCTime (fromGregorian 2026 12 5) 0 = ByReceipt
  | otherwise = ByReceiptOrLegacyTimestamp


-- | Split @(start, end]@ into contiguous slices of at most one day.
--
-- A whole billing cycle in one aggregate exceeds TimeFusion's 60s statement
-- timeout for high-volume projects (DSI-APP writes ~33M metric rows a day), and
-- a timeout there fails the entire usage report. Per-day slices sum to exactly
-- the same total because the bounds are half-open and contiguous.
--
-- >>> let t d h = UTCTime (fromGregorian 2026 8 d) (secondsToDiffTime (h * 3600))
-- >>> dayWindows (t 1 0) (t 1 0)
-- []
-- >>> dayWindows (t 2 0) (t 1 0)
-- []
-- >>> dayWindows (t 1 0) (t 2 6) == [(t 1 0, t 2 0), (t 2 0, t 2 6)]
-- True
--
-- The slices tile the window with no gap and no overlap, so nothing is counted
-- twice and nothing is skipped:
--
-- >>> let ws = dayWindows (t 1 0) (t 4 7)
-- >>> (fmap fst (viaNonEmpty head ws), fmap snd (viaNonEmpty last ws)) == (Just (t 1 0), Just (t 4 7))
-- True
-- >>> and (zipWith (\(_, e) (s, _) -> e == s) ws (drop 1 ws))
-- True
dayWindows :: UTCTime -> UTCTime -> [(UTCTime, UTCTime)]
dayWindows start end
  | start >= end = []
  | otherwise = (start, next) : dayWindows next end
  where
    next = min end (addUTCTime nominalDay start)


-- | Billable totals for a project over @(wStart, wEnd]@ — one per metered
-- dimension. Single helper so ReportUsage stays a 1-call site instead of
-- juggling a query per meter.
getUsageTotals :: (DB es, Labeled "timefusion" Hasql :> es) => Projects.ProjectId -> UTCTime -> UTCTime -> Eff es Projects.UsageTotals
getUsageTotals pid wStart wEnd = do
  -- Both halves follow the read flag. The events query used to be hardcoded to
  -- Postgres while only metrics was routed, which was survivable until
  -- telemetry moved to TimeFusion and left `otel_logs_and_spans` empty here.
  -- After that it counted zero events for every project on every run — and
  -- events are what the plans charge for, so usage reported as nothing while
  -- `usage_last_reported` advanced regardless.
  --
  -- `wEnd` is the same instant the caller records as the window end. Without it
  -- the count ran to query time, so rows landing between the two were billed in
  -- this window and again in the next one, which starts at `wEnd`.
  let tally tbl = do
        received <- receivedIn tbl
        bimapF getSum getSum $ flip foldMapM (dayWindows wStart wEnd) \(s, e) ->
          bimap Sum Sum . fromMaybe (0, 0) <$> Hasql.withHasqlTimefusion (Hasql.interpOne [HI.sql| SELECT count(*)::bigint, COALESCE(SUM(message_size_bytes),0)::bigint FROM ^{tbl} WHERE project_id=#{pid.toText} AND ^{received s e}|])
  (eC, eB) <- tally [HI.sql|otel_logs_and_spans|]
  (mC, mB) <- tally [HI.sql|otel_metrics|]
  -- Replays are Postgres-only — projects.replay_sessions is the session index;
  -- rrweb payloads live in S3/R2 and never reach TimeFusion. `created_at` is
  -- written once, on a session's first chunk, and never mutated, so a window's
  -- count cannot change after we have billed it (`last_event_at` would).
  -- Same half-open window as above, so a session is billed exactly once.
  rC <-
    fromMaybe 0
      <$> Hasql.interpOne
        [HI.sql| SELECT count(*)::bigint FROM projects.replay_sessions WHERE project_id = #{pid} AND created_at > #{wStart} AND created_at <= #{wEnd} |]
  ai <- Projects.getAIUsageTotals pid wStart wEnd
  pure Projects.UsageTotals{events = eC, eventBytes = eB, metrics = mC, metricBytes = mB, replays = rC, aiInputTokens = ai.inputTokens, aiOutputTokens = ai.outputTokens, aiCostMicrousd = ai.costMicrousd}


-- | The catalogue aggregate: one row per metric name with its de-duplicated label union.
--
-- Label de-duplication happens BEFORE aggregation. Unnesting inside the grouped query fans
-- every meta row out by its label count (43k rows × ~17 labels ≈ 730k) and pushes all of it
-- through one DISTINCT aggregate; de-duplicating @(metric_name, label)@ pairs first hashes
-- the same result out of a fraction of the work. Measured on the demo project: 640ms → 274ms
-- for byte-identical output.
--
-- Shared by the full-catalogue read and the paged read so the two can never disagree about
-- what a metric's labels are.
metricCatalogAggSql :: Projects.ProjectId -> Maybe Text -> Maybe Text -> HI.Sql
metricCatalogAggSql pid sourceM prefixM =
  [HI.sql|
      WITH pairs AS (
        SELECT DISTINCT metric_name, label
        FROM otel_metrics_meta LEFT JOIN LATERAL unnest(metric_labels) AS label ON TRUE
        WHERE project_id = #{unUUIDId pid} |]
    <> filters
    <> [HI.sql| ),
      labels AS (
        SELECT metric_name, COALESCE(ARRAY_AGG(label ORDER BY label) FILTER (WHERE label IS NOT NULL), '{}'::text[]) labs
        FROM pairs GROUP BY metric_name
      ),
      meta AS (
        SELECT metric_name, MAX(metric_type) AS metric_type, MAX(metric_unit) AS metric_unit,
               MAX(metric_description) AS metric_description, MAX(last_seen_at) AS last_seen
        FROM otel_metrics_meta WHERE project_id = #{unUUIDId pid} |]
    <> filters
    <> [HI.sql| GROUP BY metric_name
      ),
      catalog AS (
        SELECT m.metric_name, m.metric_type, m.metric_unit, m.metric_description, m.last_seen, labels.labs
        FROM meta m JOIN labels USING (metric_name)
      ) |]
  where
    selected = mfilter (`notElem` ["", "all"])
    filters =
      maybe mempty (\source -> [HI.sql| AND service_name = #{source}|]) (selected sourceM)
        <> maybe mempty (\prefix -> let pat = prefix <> "%" in [HI.sql| AND metric_name LIKE #{pat}|]) (selected prefixM)


-- | The whole catalogue. Only the metric-details drawer needs this: it scores every metric
-- against the one being viewed to pick six related ones, so it genuinely can't be paged.
getMetricChartListData :: DB es => Projects.ProjectId -> Maybe Text -> Maybe Text -> Eff es [MetricChartListData]
getMetricChartListData pid sourceM prefixM =
  Hasql.interp $ metricCatalogAggSql pid sourceM prefixM <> [HI.sql| SELECT * FROM catalog ORDER BY metric_name |]


-- | One activity-filtered page, optionally with the full inactive tail for the
-- overview, and both the active and selected totals in a single catalogue pass.
--
-- The overview page renders 20 active metrics but used to read the entire catalogue to do
-- it, then paginate in memory; on a project with 406 metrics that was the dominant cost of
-- the slowest page in the app.
data MetricCatalogPage = MetricCatalogPage
  { active :: V.Vector MetricChartListData
  , inactive :: V.Vector MetricChartListData
  , activeTotal :: Int
  , pageTotal :: Int
  }


data MetricCatalogMode = ActivePage | ActivePageWithInactive | InactivePage
  deriving stock (Eq)


data MetricCatalogResponse = MetricCatalogResponse
  { metrics :: V.Vector MetricChartListData
  , total :: Int
  , active :: Bool
  , hasMore :: Bool
  , activeSince :: UTCTime
  , service :: Maybe Text
  , search :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON, ToSchema)


getMetricCatalogResponse :: DB es => Projects.ProjectId -> Maybe Text -> Maybe Text -> UTCTime -> Int -> Int -> Bool -> Eff es MetricCatalogResponse
getMetricCatalogResponse pid service search now requestedLimit requestedOffset active = do
  let limit = clamp (1, 100) requestedLimit
      offset = max 0 requestedOffset
      cutoff = addUTCTime (-(7 * 24 * 3600)) now
      selectedService = mfilter (`notElem` ["", "all"]) service
      selectedSearch = mfilter (not . T.null) (T.strip <$> search)
      pageAt = getMetricCatalogPage pid selectedService Nothing selectedSearch cutoff
      selected page = if active then page.active else page.inactive
      mode = if active then ActivePage else InactivePage
  page <- pageAt limit offset mode
  total <-
    if offset > 0 && V.null (selected page)
      then (.pageTotal) <$> pageAt 1 0 mode
      else pure page.pageTotal
  pure $ MetricCatalogResponse (selected page) total active (offset + V.length (selected page) < total) cutoff selectedService selectedSearch


-- | One catalogue entry with its activity and totals carried on every row.
data MetricCatalogRow = MetricCatalogRow
  { metricName :: Text
  , metricType :: Text
  , metricUnit :: Text
  , metricDescription :: Text
  , lastSeen :: UTCTime
  , metricLabels :: V.Vector Text
  , isActive :: Bool
  , activeTotal :: Int64
  , pageTotal :: Int64
  }
  deriving (Generic)
  deriving anyclass (HI.DecodeRow)


-- The overview's first page includes its inactive tail; API pages stay bounded.
getMetricCatalogPage :: DB es => Projects.ProjectId -> Maybe Text -> Maybe Text -> Maybe Text -> UTCTime -> Int -> Int -> MetricCatalogMode -> Eff es MetricCatalogPage
getMetricCatalogPage pid sourceM prefixM queryM cutoff limit offset mode = do
  let pageActive = mode /= InactivePage
      withInactive = mode == ActivePageWithInactive
  -- Select names before expanding labels. Scroll requests only aggregate labels for
  -- their own page, rather than every metric in the project.
  rows <-
    Hasql.interp
      $ [HI.sql| WITH scoped AS NOT MATERIALIZED (
      SELECT * FROM otel_metrics_meta WHERE project_id = #{unUUIDId pid} |]
      <> maybe mempty (\source -> [HI.sql| AND service_name = #{source}|]) (selected sourceM)
      <> maybe mempty (\prefix -> [HI.sql| AND starts_with(metric_name, #{prefix})|]) (selected prefixM)
      <> maybe mempty (\query -> [HI.sql| AND strpos(lower(metric_name), lower(#{query})) > 0 |]) (nonEmptyT $ T.strip <$> queryM)
      <> [HI.sql| ), meta AS (
      SELECT metric_name, MAX(metric_type) AS metric_type, MAX(metric_unit) AS metric_unit,
        MAX(metric_description) AS metric_description, MAX(last_seen_at) AS last_seen
      FROM scoped GROUP BY metric_name
    ), act AS (SELECT * FROM meta WHERE last_seen >= #{cutoff}),
    selected_page AS (SELECT * FROM meta WHERE (last_seen >= #{cutoff}) = #{pageActive}),
    page AS (SELECT * FROM selected_page ORDER BY metric_name LIMIT #{limit} OFFSET #{offset}),
    labels AS (
      SELECT metric_name, ARRAY_AGG(DISTINCT label ORDER BY label) FILTER (WHERE label IS NOT NULL) AS labs
      FROM scoped JOIN (SELECT metric_name FROM page UNION ALL SELECT metric_name FROM meta WHERE #{withInactive} AND last_seen < #{cutoff}) selected USING (metric_name)
      LEFT JOIN LATERAL unnest(metric_labels) AS label ON TRUE GROUP BY metric_name
    )
    SELECT page.metric_name, metric_type, metric_unit, metric_description, last_seen,
      COALESCE(labs, '{}'::text[]), #{pageActive}, (SELECT COUNT(*)::int8 FROM act), (SELECT COUNT(*)::int8 FROM selected_page)
    FROM page LEFT JOIN labels USING (metric_name)
    UNION ALL
    SELECT metric_name, metric_type, metric_unit, metric_description, last_seen,
      COALESCE(labs, '{}'::text[]), FALSE, (SELECT COUNT(*)::int8 FROM act), (SELECT COUNT(*)::int8 FROM selected_page)
    FROM meta LEFT JOIN labels USING (metric_name) WHERE #{withInactive} AND last_seen < #{cutoff}
    ORDER BY 7 DESC, 1 |]
  let metric (r :: MetricCatalogRow) = MetricChartListData r.metricName r.metricType r.metricUnit r.metricDescription r.lastSeen r.metricLabels
  pure
    MetricCatalogPage
      { active = V.fromList $ metric <$> filter (.isActive) rows
      , inactive = V.fromList $ metric <$> filter (not . (.isActive)) rows
      , activeTotal = maybe 0 (fromIntegral . (.activeTotal)) $ viaNonEmpty head rows
      , pageTotal = maybe 0 (fromIntegral . (.pageTotal)) $ viaNonEmpty head rows
      }
  where
    selected = mfilter (`notElem` ["", "all"])


-- Groups come from the catalog, independently of the currently displayed page.
getMetricGroups :: DB es => Projects.ProjectId -> Eff es [Text]
getMetricGroups pid =
  Hasql.interp
    [HI.sql|
  SELECT DISTINCT COALESCE(substring(metric_name from '^[^._]+[._]'), metric_name) AS prefix
  FROM otel_metrics_meta WHERE project_id = #{unUUIDId pid} ORDER BY prefix |]


-- | Service names for the metric-source picker, filtered and capped server-side. A project
-- can easily have thousands of services (2.3k on the demo project); rendering them all into
-- a @<select>@ was ~117KB of HTML nobody scrolls through.
getMetricServiceNames :: DB es => Projects.ProjectId -> Maybe Text -> Int -> Eff es [Text]
getMetricServiceNames pid searchM limit =
  Hasql.interp
    $ [HI.sql| SELECT DISTINCT service_name FROM otel_metrics_meta WHERE project_id = #{unUUIDId pid}|]
    <> maybe mempty (\q -> let pat = "%" <> q <> "%" in [HI.sql| AND service_name ILIKE #{pat}|]) (nonEmptyT searchM)
    <> [HI.sql| ORDER BY service_name LIMIT #{limit}|]


getMetricNames :: DB es => Projects.ProjectId -> Eff es [Text]
getMetricNames pid =
  Hasql.interp [HI.sql| SELECT DISTINCT metric_name FROM otel_metrics_meta WHERE project_id = #{unUUIDId pid}|]


projectsWithRecentMetrics :: DB es => UTCTime -> Eff es [Projects.ProjectId]
projectsWithRecentMetrics since =
  Hasql.interp [HI.sql| SELECT DISTINCT project_id FROM otel_metrics_meta WHERE last_seen_at >= #{since}|]


-- | Extract the service name for a metric from OTLP resource attributes (nested or flat
-- @service.name@, @container.name@, @compose_service@), grouping @system.*@ under @SYSTEM@.
--
-- >>> let ex n r = metricServiceNameFromResource n (AE.object r)
-- >>> [ex "vaults3_requests_total" ["service" AE..= AE.object ["name" AE..= ("vaults3" :: Text)]], ex "http.server.duration" ["service.name" AE..= ("api" :: Text)], ex "container.cpu.utilization" ["container" AE..= AE.object ["name" AE..= ("frigate" :: Text)]], ex "container.memory.usage" ["compose_service" AE..= ("backend" :: Text)], ex "system.cpu.time" [], ex "custom.metric" []] :: [Text]
-- ["vaults3","api","frigate","backend","SYSTEM","unknown"]
metricServiceNameFromResource :: Text -> AE.Value -> Text
metricServiceNameFromResource metricName resource =
  fromMaybe "unknown"
    $ resourceServiceName (jsonToMap resource)
    <|> atMapText "container.name" (jsonToMap resource)
    <|> lookupValueText resource "compose_service"
    <|> if "system." `T.isPrefixOf` metricName then Just "SYSTEM" else Nothing


-- | Fixed namespace for the content-derived (v5) row ids below. Arbitrary but
-- stable — changing it re-ids every row, so don't.
otelIdNamespace :: UUID.UUID
otelIdNamespace = [uuid|6f1a7c30-9b2d-5e84-8a3f-0c1d2e3f4a5b|]


-- | Content-derived UUID (v5) for a row's `id`. Reprocessing a dead-letter
-- message re-parses the original payload and re-derives the SAME id it would
-- have had on first ingest, so TF's @(id, timestamp)@ dedup (flush + read-side
-- row_number) collapses the replay instead of appending a fresh random row —
-- the source of the 06-19 duplicate pile-up. Random v4 (the old behaviour)
-- defeated that dedup because every replay produced a new id.
--
-- Identity: spans key on the OTel-unique @(project_id, trace_id, span_id)@,
-- matching TF's "same span id at the same timestamp collapses retries" intent
-- regardless of attribute drift; logs (no span_id) key on stable content
-- @(project_id, body, name, severity, attributes, resource)@ so distinct logs
-- that merely share a timestamp stay separate while true repeats collapse.
-- Deliberately excludes @timestamp@ (it is the *other* dedup key, so it
-- distinguishes same-content/different-time events) and the parse-time fallback
-- fields (@observed_timestamp@/@start_time@ → currentTime) which aren't stable
-- across reprocessing.
deterministicOtelId :: OtelLogsAndSpans -> Text
deterministicOtelId r = UUID.toText $ UUIDv5.generateNamed otelIdNamespace $ intercalate [0x1f] (map BS.unpack keyParts)
  where
    -- JSON-encode every part (incl. project_id/name) so the 0x1f delimiter can
    -- never appear inside a part (Aeson escapes it). Raw encodeUtf8 would let two
    -- distinct records collide on the same key via separator injection.
    enc :: AE.ToJSON a => Maybe a -> BS.ByteString
    enc = maybe "" (toStrict . AE.encode)
    keyParts = case r.context >>= (.span_id) of
      Just sid
        | not (T.null sid) ->
            [enc (Just r.project_id), enc (r.context >>= (.trace_id)), enc (Just sid)]
      _ ->
        [ enc (Just r.project_id)
        , enc (unAesonTextMaybe r.body)
        , enc r.name
        , enc r.severity
        , enc (unAesonTextMaybe r.attributes)
        , enc (unAesonTextMaybe r.resource)
        ]


-- | Assign every row a deterministic, content-derived `id` (see
-- 'deterministicOtelId'). Pure and idempotent: same input record ⇒ same id, so
-- the dead-letter replay path lands ids that dedup against the original ingest.
-- Call once at the ingestion call site BEFORE 'bulkInsertOtelLogsAndSpansTF' so
-- the caller's vector ids match what lands in the DB (the extraction-worker
-- hand-off relies on this).
mintOtelLogIds :: V.Vector OtelLogsAndSpans -> V.Vector OtelLogsAndSpans
mintOtelLogIds = V.map \r -> (r :: OtelLogsAndSpans){id = deterministicOtelId r}


-- | TimeFusion refused, timed out on, or silently under-persisted a batch. Any
-- failure must reach the DLQ via 'Pkg.Queue' — never silent-ack.
type WriteFailure = SomeException


-- | A message that couldn't be parsed/converted. Callers MUST publish these to
-- the DLQ before committing source-topic offsets so the bytes are preserved
-- for manual investigation (never silent-drop).
type PoisonMsg =
  (Text, ByteString, Text)
  -- ^ @(ackId, rawBytes, errorReason)@


-- | Reason prefix for a payload whose every API key is unknown, revoked, or on a deleted
-- project per a fresh database read. The one poison 'Pkg.Queue.retryDestination' drops
-- (counted and logged) instead of parking once the retry tiers are exhausted.
deadIdentityReason :: Text
deadIdentityReason = "unknown api key"


-- | The reason for a payload whose @keys@ are all dead. Each key is cut to a prefix: the reason
-- rides in Kafka headers and logs, and a dead key may be a live one mistyped.
--
-- >>> deadIdentityReasonFor ["xqBPL8UdPn4znIIa0qZs", "k1"]
-- "unknown api key: xqBPL8Ud\8230, k1\8230"
deadIdentityReasonFor :: [Text] -> Text
deadIdentityReasonFor keys = deadIdentityReason <> ": " <> T.intercalate ", " [T.take 8 k <> "…" | k <- keys]


-- | Rows inserted by a single-side ('bulkInsertOtelLogsAndSpans') bulk write.
-- A whole batch either lands or throws (no per-row isolation), so this is just
-- a count; the dual-write cross-check ('unaccountedRows') compares it against
-- the submitted total to catch a store that acked but silently under-persisted.
newtype BulkInsertResult = BulkInsertResult {rowsInserted :: Int64}
  deriving (Monoid, Semigroup) via Sum Int64


-- | A store accepted a bulk write without raising an error, yet persisted
-- fewer rows than were submitted and returned no per-row poison to isolate the
-- gap — the "accept-but-drop" class: TimeFusion's PGWire @TuplesOk@ wire-tag
-- swallow, or any backend that silently discards. A reported success is NOT
-- proof the rows landed; surfacing this as a 'WriteFailure' forces the batch to
-- the DLQ instead of a silent ack. @lostRows@ vanished out of @submittedRows@.
data SilentUnderPersistError = SilentUnderPersistError
  { store :: !Text
  , lostRows :: !Int
  , submittedRows :: !Int
  }
  deriving stock (Show)
  deriving anyclass (Exception)


-- | Rows a store reported success for but didn't actually persist: submitted
-- minus 'rowsInserted'. A positive result means the store acked yet silently
-- dropped that many rows — the gap that bypasses every DLQ safety net.
--
-- >>> unaccountedRows 3 (BulkInsertResult 3)
-- 0
-- >>> unaccountedRows 3 (BulkInsertResult 0)
-- 3
-- >>> unaccountedRows 5 (BulkInsertResult 2)
-- 3
unaccountedRows :: Int -> BulkInsertResult -> Int
unaccountedRows submitted bir = max 0 (submitted - fromIntegral bir.rowsInserted)


writeFailureSummary :: WriteFailure -> Text
writeFailureSummary _ = "tf-failed"


-- | DLQ headers a replay reads; the batch is rewritten whole.
writeFailureDlqHeaders :: WriteFailure -> HM.HashMap Text Text
writeFailureDlqHeaders wf = one ("monoscope-write-failure", writeFailureSummary wf)


-- | UUID v5 with a byte-string name. The uuid package's list API unpacks and
-- repacks the entire name; metric series names can contain large JSON values.
-- SHA1 supplies 20 bytes; UUID v5 uses the first 16, with its version and variant.
--
-- >>> import Data.UUID.V5 qualified as V5
-- >>> import Data.ByteString qualified as BS
-- >>> map (\s -> generateNamedV5 V5.namespaceDNS s == V5.generateNamed V5.namespaceDNS (BS.unpack s)) ["", "www.widgets.com", "a\NULb"]
-- [True,True,True]
generateNamedV5 :: UUID.UUID -> ByteString -> UUID.UUID
generateNamedV5 namespace name =
  UUID.fromWords
    (wordAt 0)
    ((wordAt 4 .&. 0xffff0fff) .|. 0x5000)
    ((wordAt 8 .&. 0x3fffffff) .|. 0x80000000)
    (wordAt 12)
  where
    digest = BA.convert (Crypto.hash (toStrict (UUID.toByteString namespace) <> name) :: Crypto.Digest Crypto.SHA1)
    wordAt offset = BS.foldl' (\word byte -> shiftL word 8 .|. fromIntegral byte) 0 (BS.take 4 $ BS.drop offset digest)


-- | Correlate the multiset of submitted logical row keys. This is not a payload
-- digest, idempotency key, or Delta publication receipt. The existing row IDs
-- and microsecond timestamp conversion remain authoritative.
--
-- >>> let t = UTCTime (fromGregorian 2026 10 21) 0; a = ("project", t, "a"); b = ("project", t, "b")
-- >>> let batch table = writeBatchIdentity table . V.fromList
-- >>> [batch "logs" [a,b] == batch "logs" [b,a], batch "logs" [a,a] /= batch "logs" [a], batch "logs" [a] /= batch "metrics" [a], batch "logs" [a] /= batch "logs" [("other",t,"a")], batch "logs" [a] /= batch "logs" [("project",t,"b")]] :: [Bool]
-- [True,True,True,True,True]
-- >>> [batch "logs" [a] /= batch "logs" [("project",addUTCTime 1 t,"a")], batch "logs" [a] == batch "logs" [("project",addUTCTime 0.0000001 t,"a")]] :: [Bool]
-- [True,True]
writeBatchIdentity :: Text -> V.Vector (Text, UTCTime, Text) -> UUID.UUID
writeBatchIdentity table keys =
  generateNamedV5 otelIdNamespace
    $ toStrict
    $ AE.encode ("write-batch-v1" :: Text, table, sort [(project, roundUTCToMicros time, rowId) | (project, time, rowId) <- V.toList keys])


withWriteBatch :: Log :> es => Text -> V.Vector (Text, UTCTime, Text) -> Eff es a -> Eff es a
withWriteBatch table keys =
  LogContext.localData ["write.batch_id" AE..= writeBatchIdentity table keys, "write.table" AE..= table, "record_count" AE..= V.length keys]


-- | Write-retry deadline (µs). Slow failures (30s pool-acquisition timeouts) stop
-- too, so a batch stays under 'Pkg.Queue.stallTicks'; it outlasts a whole deploy
-- (45s on 2026-10-13, which dead-lettered a 41.3s budget) 4x.
tfWriteBudgetMicros :: Int
tfWriteBudgetMicros = 180_000_000


-- | Retry a Hasql write within @budgetMicros@ on transient errors with exponential
-- backoff (100ms → 5s cap). Non-transient errors return
-- 'Left' immediately. TimeFusion's PGWire "TuplesOk" wire-mismatch is treated
-- as success (rows landed; only the wire tag is wrong) — retrying would
-- duplicate rows. PG never produces "TuplesOk" so the swallow is a no-op there.
--
-- Generic over PG vs TF: both call sites are symmetric. Programmer-bug
-- exceptions (non-Hasql) propagate as Left without retry.
retryHasqlWrite
  :: (IOE :> es, Log :> es, Monoid a, Sleep :> es)
  => Int
  -- ^ retry deadline (µs) from the first attempt
  -> Text
  -- ^ store label for log lines ("pg" / "tf")
  -> Eff es a
  -- ^ write action; throws on transient failure (will retry)
  -> Eff es (Either SomeException a)
retryHasqlWrite budgetMicros store act =
  retryTransientLoop budgetMicros "retryHasqlWrite: transient error, retrying" "store" store
    $ trySync act
    >>= \case
      Right a -> pure a
      Left e
        | "TuplesOk" `T.isInfixOf` show e -> do
            -- PGWire status tag is wrong; the rows MAY have landed. We can't
            -- tell from here, so we return a 0-row success rather than retry
            -- (which would duplicate any rows that did land). This deliberately
            -- loses the row count — the dual-write cross-check ('unaccountedRows'
            -- in 'bulkInsertOtelLogsAndSpansTF') is what verifies persistence and
            -- DLQs the batch if these rows are actually missing. Logged at
            -- attention (not trace) because a silent swallow here was the root of
            -- the 2026-06-12 TF gap where PG had the data and TF did not.
            Log.logAttention "retryHasqlWrite: TuplesOk wire-mismatch — 0-row success, persistence verified by cross-check" $ AE.object ["store" AE..= store]
            pure mempty
        | otherwise -> throwIO e


-- | Read-side retry deadline (µs), ~5 fast attempts. Far below the write
-- budgets: a read blip blocking the consumer for a whole write budget would stall
-- the partition, and the DLQ is a fine backstop for a read that won't recover.
readBudgetMicros :: Int
readBudgetMicros = 2_000_000


-- | Write to TimeFusion. Returns 'Left WriteFailure' when the write exhausts its
-- transient-retry budget or acks but silently under-persists ('unaccountedRows');
-- the whole batch is then DLQ'd as a unit. There is no per-row isolation: after
-- upfront NUL-scrubbing + id validation a single-row failure can't occur, and if
-- one ever did it's a systemic bug to surface loudly, not silently drop one row for.
bulkInsertOtelLogsAndSpansTF
  :: (IOE :> es, Labeled "timefusion" Hasql :> es, Log :> es, Sleep :> es, Time.Time :> es)
  => TfWrite
  -> V.Vector OtelLogsAndSpans
  -> Eff es (Either WriteFailure ())
bulkInsertOtelLogsAndSpansTF tf records = do
  now <- Time.currentTime
  withWriteBatch "otel_logs_and_spans" ((\r -> (r.project_id, r.timestamp, r.id)) <$> records)
    $ fst
    <$> persist (V.length records) (labeled @"timefusion" @Hasql $ bulkInsertOtelLogsAndSpans tf.pgTypes (now <$ guard tf.stampsReceipt) records)


-- | How rows are written to TimeFusion. @pgTypes@: cast id/JSON to native
-- uuid/jsonb (a Postgres-backed TF); prod's real TimeFusion takes bare text →
-- Variant. @stampsReceipt@: the store has @otel_logs_and_spans.ingested_at@, so
-- writes carry the receive time usage is metered on (TimeFusion fills it when
-- absent, on its own clock).
data TfWrite = TfWrite {pgTypes :: Bool, stampsReceipt :: Bool}


-- | Run a TimeFusion write and cross-check persistence: a store that reported
-- success but persisted fewer rows than submitted silently dropped data
-- ('unaccountedRows'). That converts to a 'WriteFailure' so Pkg.Queue DLQs the
-- batch instead of acking it; without this a TuplesOk-swallow / accept-but-drop
-- reads as a clean success and the rows are lost with no trace (the 2026-06-12
-- gap). The Bool reports whether the batch fully persisted (for best-effort
-- follow-on work like the metrics catalog).
persist :: (IOE :> es, Log :> es, Sleep :> es) => Int -> Eff es BulkInsertResult -> Eff es (Either WriteFailure (), Bool)
persist submitted write = do
  started <- monotonicMicros
  retryHasqlWrite tfWriteBudgetMicros "tf" write >>= \case
    Left e -> Log.logAttention "TF_WRITE_FAILED" (AE.object ["record_count" AE..= submitted, "error" AE..= show @Text e]) $> (Left e, False)
    Right bir
      | lost <- unaccountedRows submitted bir
      , lost > 0 -> do
          Log.logAttention "WRITE_UNDERPERSIST_DETECTED" $ AE.object ["record_count" AE..= submitted, "tf_lost" AE..= lost]
          pure (Left $ toException $ SilentUnderPersistError "tf" lost submitted, False)
      | otherwise -> do
          elapsed <- subtract started <$> monotonicMicros
          Log.logInfo "telemetry.write_acknowledged" (AE.object ["elapsed_us" AE..= elapsed])
          pure (Right (), True)


-- | Persist `records` to TimeFusion and hand each per-project sub-batch to the
-- in-process extraction worker. Every ingestion call site (Pub/Sub, Kafka, OTLP
-- gRPC) routes through this helper so the eager-track derivation pipeline kicks
-- off as soon as the rows land in storage.
insertAndHandOff
  :: (IOE :> es, Labeled "timefusion" Hasql :> es, Log :> es, Sleep :> es, Time.Time :> es)
  => TfWrite
  -> EW.WorkerState OtelLogsAndSpans
  -- ^ NB: returns 'Left WriteFailure' if the write failed. Hand-off to the
  -- extraction worker only happens on success; a failed batch goes to DLQ.
  -> HM.HashMap Projects.ProjectId Projects.ProjectCache
  -> V.Vector OtelLogsAndSpans
  -> Eff es (Either WriteFailure ())
insertAndHandOff tf worker caches records
  | V.null records = pure (Right ())
  | otherwise = do
      let cleanRecords = V.map redactOtelSpan records
      res <- bulkInsertOtelLogsAndSpansTF tf cleanRecords
      when (isRight res) $ handOffBatches worker caches cleanRecords
      pure res


-- | Redact a JSON value using dotted paths. Leading dots are accepted because SDK
-- configuration historically used both spellings.
redactJSON :: V.Vector Text -> AE.Value -> AE.Value
redactJSON paths0 = go [fromMaybe path (T.stripPrefix "." path) | path <- V.toList paths0]
  where
    go [] = Relude.id
    go paths = \case
      AE.Object fields -> AE.Object $ KEM.mapWithKey (\key -> go $ mapMaybe (matchKey $ AEK.toText key) paths) fields
      AE.Array values
        | "" `elem` paths -> AE.Array $ V.map (go [""]) values
        | null childPaths -> AE.Array values
        | otherwise -> AE.Array $ V.map (go childPaths) values
        where
          childPaths = mapMaybe (\path -> T.stripPrefix "[]." path <|> T.stripPrefix "[]" path) paths
      AE.String{} | "" `elem` paths -> AE.String "[REDACTED]"
      AE.Number{} | "" `elem` paths -> AE.String "[REDACTED]"
      value -> value

    matchKey key path =
      T.stripPrefix key path >>= \rest -> case T.uncons rest of
        Nothing -> Just ""
        Just ('.', rest') -> Just rest'
        _ -> Nothing


-- | The last trust boundary before a record is stored or handed to derived-data
-- workers. Keep this here, rather than in a transport decoder, because OTLP,
-- Pub/Sub, and recovery all share 'insertAndHandOff'.
redactOtelSpan :: OtelLogsAndSpans -> OtelLogsAndSpans
redactOtelSpan otelSpan = redacted{summary = generateSummary redacted}
  where
    redacted = otelSpan{attributes = redactMap <$> otelSpan.attributes, resource = redactMap <$> otelSpan.resource, body = redactValue <$> otelSpan.body, events = redactValue <$> otelSpan.events}
    redactMap (AesonText fields) =
      AesonText $ fromMaybe fields $ jsonToMap $ redactJSON ingestionRedactionPaths $ AE.Object $ KEM.fromMapText fields
    redactValue (AesonText value) = AesonText $ redactJSON ingestionRedactionPaths value


ingestionRedactionPaths :: V.Vector Text
ingestionRedactionPaths = V.fromList [".password", ".set-cookie", ".authorization", ".cookie", ".http.request.headers.authorization", ".http.request.headers.cookie", ".http.response.headers.set-cookie"]


-- | Group `records` by `project_id`, build one `ExtractionBatch` per group, and
-- submit via STM. Rows whose `project_id` is unparseable or whose project cache
-- is absent are skipped — the safety-net picks them up on the next tick via
-- `processed_at IS NULL`; an unparseable id is logged at attention level.
handOffBatches
  :: (IOE :> es, Log :> es)
  => EW.WorkerState OtelLogsAndSpans
  -> HM.HashMap Projects.ProjectId Projects.ProjectCache
  -> V.Vector OtelLogsAndSpans
  -> Eff es ()
handOffBatches worker caches records = do
  let groups :: HM.HashMap Text (NonEmpty OtelLogsAndSpans)
      groups = V.foldr' (\r -> HM.insertWith (<>) r.project_id (r :| [])) HM.empty records
  forM_ (HM.toList groups) \(pidText, rowsNE) ->
    case idFromText pidText of
      Nothing -> Log.logAttention "handOffBatches: unparseable project_id" (AE.object ["project_id" AE..= pidText])
      Just pid -> case HM.lookup pid caches of
        Nothing -> pass -- safety-net picks these up via processed_at IS NULL
        Just cache -> do
          let rows = V.fromList (toList rowsNE)
              spanIds = V.map (\r -> fromMaybe "" (r.context >>= (.span_id))) rows
              traceIds = V.map (\r -> fromMaybe "" (r.context >>= (.trace_id))) rows
              timestamps = (.timestamp) <$> rowsNE
              batch =
                EW.ExtractionBatch
                  { projectId = pid
                  , projectCache = cache
                  , spans = rows
                  , spanIds
                  , traceIds
                  , batchMinTs = minimum1 timestamps
                  , batchMaxTs = maximum1 timestamps
                  }
          ok <- atomically (EW.submitBatch worker batch)
          -- A refused batch is written and queryable but never enriched, so nothing downstream
          -- looks wrong — the counter is the only place it surfaces.
          unless ok do
            Metrics.count Metrics.extractionBatchesDropped 1 []
            atomicModifyIORef' worker.droppedBatches \n -> (n + 1, ())


-- | Bulk-insert the whole batch in ONE column-oriented statement:
-- @INSERT ... SELECT ... FROM unnest($1::t[], ...)@ — one array param per
-- column (89 params, NOT rows×cols), so planning is O(cols) and the statement
-- text is identical for every batch → TF/PG plan-cache hits. No row-count
-- chunking (unnest sidesteps libpq's 65 535-param ceiling) and no per-row
-- bisection: a failed batch throws, 'retryHasqlWrite' turns it into a
-- WriteFailure and the whole batch goes to the DLQ (TF dedup on (id, timestamp)
-- absorbs any retry duplicates). The SAME statement runs on TimeFusion and
-- TimescaleDB — id + JSON columns travel as @text[]@ (TF's pgwire rejects
-- uuid[]/jsonb[]; TS assignment-casts text→uuid/jsonb, TF's VariantInsertRewriter
-- coerces text→Variant), and the array columns (hashes, summary) travel
-- 0x1F-joined and are rebuilt with @string_to_array(_, chr(31))@.
-- @usePgTypes@: 'True' for PostgreSQL/TimescaleDB (cast id/JSON to
-- uuid/jsonb), 'False' for TimeFusion (bare text→Variant). See 'insertUnnestStmt'.
bulkInsertOtelLogsAndSpans :: (DB es, Log :> es) => Bool -> Maybe UTCTime -> V.Vector OtelLogsAndSpans -> Eff es BulkInsertResult
bulkInsertOtelLogsAndSpans usePgTypes receipt records
  | V.null records = pure mempty
  | otherwise = do
      rows <- V.mapM mkOtelRow records
      n <- Hasql.use $ HSession.statement () (insertUnnestStmt usePgTypes receipt rows)
      pure (BulkInsertResult n)


-- | The single INSERT…SELECT…unnest statement, built from 'otelColumns'.
-- Column i's batch values become the i-th unnest array (aliased @cI@); the
-- SELECT projects @ocSelect@ over that alias (identity for most columns,
-- @string_to_array@ for the text[] ones).
-- @usePgTypes@: PostgreSQL/TimescaleDB has no text→uuid/jsonb assignment
-- cast, so id + JSON columns are cast explicitly (@::uuid@/@::jsonb@) in the
-- SELECT — pass 'True'. TimeFusion rejects those OIDs and instead coerces bare
-- text→Variant (VariantInsertRewriter) — pass 'False'. The array bind params are
-- identical either way; only these columns' SELECT projection differs.
insertUnnestStmt :: Bool -> Maybe UTCTime -> V.Vector OtelRow -> Statement () Int64
insertUnnestStmt usePgTypes receipt = unnestInsert "otel_logs_and_spans" (otelColumns <> [tsColumn "ingested_at" (const receipt) | isJust receipt]) " ON CONFLICT DO NOTHING" usePgTypes


-- | The single INSERT…SELECT…unnest statement for a table, built from its
-- column list. ONE statement text regardless of batch size — which is the whole
-- point: a VALUES list with a tuple per row makes every distinct batch size a
-- distinct statement, hence a distinct prepared statement and a distinct cached
-- plan. `insertOtelMetrics` used to do exactly that (`chunksOf 350`, so every
-- ragged tail minted a new shape) and each of those plans held ~350 × 68 bind
-- params, every one of them wrapped in a CAST by TimeFusion's insert coercion.
-- Prod 2026-08-14: TF's plan cache sat at 43% and pgwire's per-connection
-- prepared-statement store (unbounded in COUNT) held the rest.
--
-- @pgSuffix@ is appended on PostgreSQL only (e.g. @ON CONFLICT … DO NOTHING@);
-- TimeFusion has no upsert.
unnestInsert :: Text -> [BulkCol r] -> Text -> Bool -> V.Vector r -> Statement () Int64
unnestInsert table cols pgSuffix usePgTypes rows =
  toPreparableStatement
    ( fromString ("INSERT INTO " <> toString table <> " (" <> toString names <> ") SELECT " <> toString selects <> " FROM unnest(")
        <> mconcat (intersperse (fromString ", ") [c.bind rows | c <- cols])
        <> fromString (") AS u(" <> toString aliases <> ")" <> toString (if usePgTypes then pgSuffix else ""))
    )
    D.rowsAffected
  where
    idxd = zip [1 :: Int ..] cols
    names = T.intercalate ", " [c.name | c <- cols]
    aliases = T.intercalate ", " ["c" <> show i | (i, _) <- idxd]
    selects = T.intercalate ", " [c.selectExpr usePgTypes ("u.c" <> show i) | (i, c) <- idxd]


-- | A bulk-insert column: SQL name, its whole-batch array bind param, and how
-- it's projected out of the unnest alias in the SELECT. The 'Bool' is
-- @usePgTypes@ (see 'insertUnnestStmt'): 'True' casts to native uuid/jsonb
-- (Postgres), 'False' leaves bare text (TimeFusion).
data BulkCol r = BulkCol
  { name :: Text
  , bind :: V.Vector r -> Snippet
  , selectExpr :: Bool -> Text -> Text
  }


type OtelCol = BulkCol OtelRow


type MetricCol = BulkCol MetricRow


-- | SQL element type emitted as a @$N::<ty>[]@ cast on every unnest bind
-- param. TimeFusion (datafusion-postgres) plans the statement at pgwire Parse
-- time WITHOUT the client-declared param OIDs, so an uncast @unnest($N)@
-- argument types as Null and the whole INSERT fails with "unnest() does not
-- support null yet". Timestamps and dates travel as text — TF's pgwire can't
-- decode @_timestamptz@/@_date@ bind params — and are cast back in the SELECT
-- ('tsColumn' / the date column).
class HI.EncodeValue a => UnnestElem a where
  elemSqlType :: Text


instance UnnestElem Text where elemSqlType = "text"


instance UnnestElem Int32 where elemSqlType = "int4"


instance UnnestElem Int64 where elemSqlType = "int8"


instance UnnestElem Bool where elemSqlType = "bool"


instance UnnestElem Double where elemSqlType = "float8"


instance UnnestElem MetricType where elemSqlType = "text"


instance UnnestElem AggregationTemporality where elemSqlType = "text"


instance UnnestElem UUID.UUID where elemSqlType = "uuid"


-- | The single column combinator. hasql-interpolate's @EncodeValue (Vector a)@
-- instance derives the whole postgres-array encoder for ANY encodable element
-- type, so there are no hand-written encoders or per-type helpers. NULL
-- elements are allowed (@EncodeField (Maybe a)@); the SELECT projects the
-- column as-is on both engines. The bind param carries an explicit array cast
-- (see 'UnnestElem').
column :: forall a r. UnnestElem a => Text -> (r -> Maybe a) -> BulkCol r
column nm proj =
  BulkCol nm (\rows -> encoderAndParam (E.nonNullable HI.encodeValue) (V.map proj rows) <> fromString (toString ("::" <> elemSqlType @a <> "[]"))) (const Relude.id)


-- | Round a 'UTCTime' to microsecond resolution. Timestamps travel to both
-- engines as ISO-8601 text (see 'tsColumn'); Postgres/TimescaleDB *rounds*
-- excess fractional digits on @::timestamptz@ while DataFusion/TimeFusion
-- *truncates*, so an un-rounded sub-µs value lands exactly 1µs apart across
-- engines. Quantizing here keeps the wire text ≤6 fractional digits so both
-- parse an identical value (parity plan: end_time sub-µs divergence).
--
-- >>> import "monoscope" Opentelemetry.OtlpServer (nanosecondsToUTC)
-- >>> let wire ns = toText . iso8601Show . roundUTCToMicros . nanosecondsToUTC $ (1768424574000000000 + ns)
-- >>> (wire 427542900, wire 427542400)
-- ("2026-01-14T21:02:54.427543Z","2026-01-14T21:02:54.427542Z")
-- >>> all (\r -> T.length (T.drop 1 (snd (T.breakOn "." (T.dropEnd 1 (wire r))))) <= 6) [427542900, 427542400, 1, 999999999, 500]
-- True
roundUTCToMicros :: UTCTime -> UTCTime
roundUTCToMicros (UTCTime day dt) = UTCTime day (picosecondsToDiffTime us)
  where
    us = ((diffTimeToPicoseconds dt + 500000) `div` 1000000) * 1000000


-- | Timestamp column: microsecond-quantized then bound as ISO-8601 text (see
-- 'UnnestElem' / 'roundUTCToMicros') and cast back to timestamptz in the SELECT
-- on both engines. Clamped to the nanosecond range TimeFusion stores, which one
-- row past it fails the whole batch's insert for every tenant in it.
tsColumn :: Text -> (r -> Maybe UTCTime) -> BulkCol r
tsColumn nm proj = (column nm (fmap (toText . iso8601Show . roundUTCToMicros . clamp (UTCTime (fromGregorian 1677 9 22) 0, UTCTime (fromGregorian 2262 4 11) 0)) . proj)){selectExpr = \_ a -> a <> "::timestamptz"}


-- | Text column that PostgreSQL must cast to a native type with no text→T
-- assignment cast (@uuid@); TimeFusion takes the bare text (Utf8).
castColumn :: Text -> Text -> (r -> Maybe Text) -> BulkCol r
castColumn nm pgType proj = (column nm proj){selectExpr = \usePgTypes a -> if usePgTypes then a <> "::" <> pgType else a}


-- | text[] column rebuilt with @string_to_array(_, chr(31))@ (hashes, summary):
-- elements are 0x1F-joined (0x1F stripped from each first) so commas inside an
-- element are safe. Identical on TimeFusion and TimescaleDB.
splitColumn :: Text -> (r -> V.Vector Text) -> BulkCol r
splitColumn nm proj = (column nm (Just . joinUnit . proj)){selectExpr = \_ a -> "string_to_array(" <> a <> ", chr(31))"}
  where
    joinUnit = T.intercalate "\x1f" . fmap (T.filter (/= '\x1f')) . V.toList


-- | Date column: sent as ISO-8601 text and cast back on both engines (TF's
-- pgwire cannot decode a @_date@ bind param — see 'UnnestElem').
dateColumn :: Text -> (r -> Maybe Text) -> BulkCol r
dateColumn nm proj = (column nm proj){selectExpr = \_ a -> a <> "::date"}


-- | Typed numeric array column (@bigint[]@ / @double precision[]@) rebuilt from
-- 0x1F-joined text, exactly like 'splitColumn' but with an element cast. The
-- per-row VALUES form already emitted @string_to_array(_, chr(31))::T[]@ on both
-- engines, so this only moves the same expression behind a bind param.
--
-- An EMPTY array becomes NULL rather than @{""}@, which is what the literal form
-- produced and which no numeric cast accepts. Histogram points always carry
-- buckets, so this was latent rather than live.
numArrayColumn :: Text -> Text -> (r -> Maybe AE.Value) -> BulkCol r
numArrayColumn nm elemTy proj = (column nm (joined . proj)){selectExpr = \_ a -> "string_to_array(" <> a <> ", chr(31))::" <> elemTy <> "[]"}
  where
    joined = \case
      Just (AE.Array xs) | not (V.null xs) -> Just (T.intercalate "\x1f" (encodeText <$> V.toList xs))
      _ -> Nothing


-- | 'numArrayColumn' over the quantile objects, which fan out into two parallel
-- @double precision[]@ columns: the quantile keys, then their values.
quantileColumn :: Text -> Bool -> (r -> Maybe AE.Value) -> BulkCol r
quantileColumn nm wantQuantiles proj = numArrayColumn nm "double precision" (fmap pick . proj)
  where
    key = if wantQuantiles then "quantile" else "value"
    pick = \case
      AE.Array xs -> AE.Array (V.mapMaybe (\case AE.Object o -> KEM.lookup key o; _ -> Nothing) xs)
      v -> v


-- | JSON/Variant column: value JSON-encoded to text and sent as text[]. On
-- PostgreSQL/TimescaleDB it's cast @::jsonb@ in the SELECT (no text→jsonb
-- assignment cast); on TimeFusion the bare text coerces to Variant (the
-- VariantInsertRewriter fires on the SELECT projection).
jsonColumn :: Text -> (r -> Maybe AE.Value) -> BulkCol r
jsonColumn nm proj = castColumn nm "jsonb" (fmap (encodeText . storableJson) . proj)


-- | Thrown when an OtelLogsAndSpans row reaches the bulk insert path with an
-- unparseable id. Callers must mint UUIDs upfront — failing loud here prevents
-- silently writing rows under a sentinel UUID.
newtype InvalidOtelRowIdException = InvalidOtelRowIdException Text
  deriving stock (Show)
  deriving anyclass (Exception)


-- | Per-row prep: attribute/resource maps decoded once (avoids re-parsing JSON
-- ~50× per row) plus the parsed is_remote bool. Built by 'mkOtelRow', which
-- also validates the id is a UUID (fail loud rather than write a sentinel).
data OtelRow = OtelRow
  { row :: OtelLogsAndSpans
  , attrs :: Maybe (Map.Map Text AE.Value)
  , resource :: Maybe (Map.Map Text AE.Value)
  , isRemote :: Maybe Bool
  }


-- | Single source of truth for the otel_logs_and_spans bulk insert AND the
-- read-path field order ('OtelLogsAndSpans' FromRow / 'otelSpanColsSql' must
-- match this list). Each 'OtelCol' knows its own array encoder + SELECT
-- projection; 'insertUnnestStmt' derives the whole statement from this list.
otelColumns :: [OtelCol]
otelColumns =
  let attrText nm key = column nm (\r -> atMapText key r.attrs)
      attrInt nm key = column nm (\r -> fromIntegral @Int @Int32 <$> atMapInt key r.attrs)
      attrBigInt nm key = column nm (\r -> fromIntegral @Int @Int64 <$> atMapInt key r.attrs)
      attrJson nm path f = column nm (\r -> f <$> (r.attrs >>= getNestedValue path))
      jsonText = decodeUtf8 @Text . AE.encode
      resourceText nm key = column nm (\r -> atMapText key r.resource)
      textField nm g = column nm (\r -> scrubNulText <$> g r.row)
      contextText nm f = column nm (\r -> scrubNulText <$> (r.row.context >>= f))
      jsonField nm g = jsonColumn nm (\r -> g r.row)
   in [ tsColumn "timestamp" (\r -> Just r.row.timestamp)
      , tsColumn "observed_timestamp" (\r -> r.row.observed_timestamp)
      , castColumn "id" "uuid" (\r -> Just r.row.id)
      , textField "parent_id" (.parent_id)
      , splitColumn "hashes" (\r -> fromMaybe V.empty r.row.hashes)
      , textField "name" (fmap (T.take 500) . (.name))
      , textField "kind" (.kind)
      , textField "status_code" (\r -> r.status_code <|> r.level)
      , textField "status_message" (.status_message)
      , textField "level" (.level)
      , jsonField "severity" (fmap AE.toJSON . (.severity))
      , column "severity___severity_text" (\r -> display <$> (r.row.severity >>= (.severity_text)))
      , column "severity___severity_number" (\r -> fromIntegral @Int @Int32 . (.severity_number) <$> r.row.severity)
      , jsonField "body" (unAesonTextMaybe . (.body))
      , column "duration" (\r -> r.row.duration)
      , tsColumn "start_time" (\r -> Just r.row.start_time)
      , tsColumn "end_time" (\r -> r.row.end_time)
      , jsonField "context" (fmap AE.toJSON . (.context))
      , contextText "context___trace_id" (.trace_id)
      , contextText "context___span_id" (.span_id)
      , contextText "context___trace_state" (.trace_state)
      , contextText "context___trace_flags" (.trace_flags)
      , column "context___is_remote" (\r -> r.isRemote)
      , jsonField "events" (unAesonTextMaybe . (.events))
      , textField "links" (.links)
      , jsonColumn "attributes" (\r -> AE.Object . KEM.fromMapText <$> r.attrs)
      , attrText "attributes___client___address" "client.address"
      , attrInt "attributes___client___port" "client.port"
      , attrText "attributes___server___address" "server.address"
      , attrInt "attributes___server___port" "server.port"
      , attrText "attributes___network___local__address" "network.local.address"
      , attrInt "attributes___network___local__port" "network.local.port"
      , attrText "attributes___network___peer___address" "network.peer.address"
      , attrInt "attributes___network___peer__port" "network.peer.port"
      , attrText "attributes___network___protocol___name" "network.protocol.name"
      , attrText "attributes___network___protocol___version" "network.protocol.version"
      , attrText "attributes___network___transport" "network.transport"
      , attrText "attributes___network___type" "network.type"
      , attrInt "attributes___code___number" "code.number"
      , attrText "attributes___code___file___path" "code.file.path"
      , attrText "attributes___code___function___name" "code.function.name"
      , attrInt "attributes___code___line___number" "code.line.number"
      , attrText "attributes___code___stacktrace" "code.stacktrace"
      , attrText "attributes___log__record___original" "log.record.original"
      , attrText "attributes___log__record___uid" "log.record.uid"
      , attrText "attributes___error___type" "error.type"
      , attrText "attributes___exception___type" "exception.type"
      , attrText "attributes___exception___message" "exception.message"
      , attrText "attributes___exception___stacktrace" "exception.stacktrace"
      , attrText "attributes___url___fragment" "url.fragment"
      , attrText "attributes___url___full" "url.full"
      , attrText "attributes___url___path" "url.path"
      , attrText "attributes___url___query" "url.query"
      , attrText "attributes___url___scheme" "url.scheme"
      , attrText "attributes___user_agent___original" "user_agent.original"
      , attrText "attributes___http___request___method" "http.request.method"
      , attrText "attributes___http___request___method_original" "http.request.method_original"
      , -- The route the framework's router matched. Promoted for the same reason
        -- url.path is: it is what endpoints are grouped on, so every query
        -- touching it was paying a JSON extraction out of `attributes`.
        -- otel_metrics has carried this column all along; the spans table was the
        -- outlier. Storage was widened first (timefusion `migrate-columns`,
        -- 2026-09-02) — writing a column TF's schema lacks fails the INSERT, and
        -- migration 0141 is the Postgres half, since one statement serves both legs.
        attrText "attributes___http___route" "http.route"
      , -- Stamped at ingest by OtlpServer.placeRecords; geomap widgets group on it. TF storage was
        -- widened first (2026-11-08) and TF #450 declares it; 0272 is the Postgres half.
        attrText "attributes___geo___country___iso_code" "geo.country.iso_code"
      , -- OpenTelemetry GenAI identity and usage, normalised from every SDK dialect by Pkg.GenAI. TF
        -- storage was widened first (2026-11-16) and TF #457 declares them; 0286 is the Postgres half.
        attrText "attributes___gen_ai___operation___name" "gen_ai.operation.name"
      , attrText "attributes___gen_ai___request___model" "gen_ai.request.model"
      , attrText "attributes___gen_ai___conversation___id" "gen_ai.conversation.id"
      , attrText "attributes___gen_ai___agent___name" "gen_ai.agent.name"
      , attrText "attributes___gen_ai___tool___name" "gen_ai.tool.name"
      , attrBigInt "attributes___gen_ai___usage___input_tokens" "gen_ai.usage.input_tokens"
      , attrBigInt "attributes___gen_ai___usage___output_tokens" "gen_ai.usage.output_tokens"
      , column "attributes___gen_ai___usage___cost" (\r -> r.attrs >>= getNestedValue ["gen_ai", "usage", "cost"] >>= GenAI.num)
      , -- The LLM pages' text fields, as the LLM pages read them: arguments as written (an object as
        -- JSON, capped), finish reasons as JSON text. TF storage widened 2026-11-22; 0303 is the Postgres half.
        attrText "attributes___gen_ai___input___preview" "gen_ai.input.preview"
      , attrJson "attributes___gen_ai___tool___call___arguments" ["gen_ai", "tool", "call", "arguments"] (T.take 300 . \case AE.String t -> t; v -> jsonText v)
      , attrJson "attributes___gen_ai___response___finish_reasons" ["gen_ai", "response", "finish_reasons"] jsonText
      , attrInt "attributes___http___response___status_code" "http.response.status_code"
      , attrInt "attributes___http___request___resend_count" "http.request.resend_count"
      , attrBigInt "attributes___http___request___body___size" "http.request.body.size"
      , attrText "attributes___session___id" "session.id"
      , attrText "attributes___session___previous___id" "session.previous.id"
      , attrText "attributes___db___system___name" "db.system.name"
      , attrText "attributes___db___collection___name" "db.collection.name"
      , attrText "attributes___db___namespace" "db.namespace"
      , attrText "attributes___db___operation___name" "db.operation.name"
      , attrText "attributes___db___response___status_code" "db.response.status_code"
      , attrInt "attributes___db___operation___batch___size" "db.operation.batch.size"
      , attrText "attributes___db___query___summary" "db.query.summary"
      , attrText "attributes___db___query___text" "db.query.text"
      , attrText "attributes___user___id" "user.id"
      , attrText "attributes___user___email" "user.email"
      , attrText "attributes___user___full_name" "user.full_name"
      , attrText "attributes___user___name" "user.name"
      , attrText "attributes___user___hash" "user.hash"
      , jsonColumn "resource" (\r -> AE.Object . KEM.fromMapText <$> r.resource)
      , resourceText "resource___service___name" "service.name"
      , resourceText "resource___service___version" "service.version"
      , resourceText "resource___service___instance___id" "service.instance.id"
      , resourceText "resource___service___namespace" "service.namespace"
      , -- The dimension the app-wide environment selector scopes by. Promoted rather than
        -- read out of the `resource` Variant because "prod only" has to be a column
        -- predicate on every telemetry query, not a blob probe. otel_metrics has carried the
        -- same column since migration 0108.
        resourceText "resource___deployment___environment___name" "deployment.environment.name"
      , resourceText "resource___telemetry___sdk___language" "telemetry.sdk.language"
      , resourceText "resource___telemetry___sdk___name" "telemetry.sdk.name"
      , resourceText "resource___telemetry___sdk___version" "telemetry.sdk.version"
      , resourceText "resource___user_agent___original" "user_agent.original"
      , column "project_id" (\r -> Just (scrubNulText r.row.project_id))
      , splitColumn "summary" (\r -> r.row.summary)
      , -- Partition column: bound as ISO text and cast @::date@ in the SELECT. TF's
        -- `date` is a Date32 Hive key (its pgwire can't decode _date/_timestamptz bind
        -- params, hence text — see 'UnnestElem'); PG's `date` is TIMESTAMPTZ and
        -- coerces the date to midnight, but that value is never read (see otelSpanColsSql).
        dateColumn "date" (\r -> Just (toText (iso8601Show (utctDay r.row.date))))
      , column "message_size_bytes" (\r -> Just r.row.message_size_bytes)
      , jsonField "errors" (unAesonTextMaybe . (.errors))
      ]


-- | Per-row prep: decode the attribute/resource maps once (avoids re-parsing
-- JSON ~50× per row), parse is_remote, and validate the id is a UUID (TS's id
-- column is uuid — fail loud rather than write under a sentinel). An
-- unparseable is_remote is logged, not fatal.
mkOtelRow :: Log :> es => OtelLogsAndSpans -> Eff es OtelRow
mkOtelRow e = do
  when (isNothing (UUID.fromText e.id)) $ throwIO (InvalidOtelRowIdException e.id)
  isRemote <- case e.context >>= (.is_remote) of
    Nothing -> pure Nothing
    Just t
      | Just b <- lookup (T.toLower t) [("true", True), ("t", True), ("1", True), ("false", False), ("f", False), ("0", False)] -> pure (Just b)
      | otherwise ->
          Nothing
            <$ Log.logAttention
              "OTEL_UNPARSEABLE_IS_REMOTE"
              (AE.object ["error_id" AE..= ("OTEL_UNPARSEABLE_IS_REMOTE" :: Text), "value" AE..= t, "trace_id" AE..= (e.context >>= (.trace_id))])
  pure OtelRow{row = e, attrs = unAesonTextMaybe e.attributes, resource = unAesonTextMaybe e.resource, isRemote}


data Severity = Severity
  { severity_text :: Maybe SeverityLevel
  , severity_number :: Int
  }
  deriving (Generic, Show)
  deriving anyclass (FromRow, NFData, ToRow)
  deriving (FromField, ToField) via AesonText Severity
  deriving (HI.DecodeValue, HI.EncodeValue) via AesonText Severity
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake Severity


data Context = Context
  { trace_id :: Maybe Text
  , span_id :: Maybe Text
  , trace_state :: Maybe Text
  , trace_flags :: Maybe Text
  , is_remote :: Maybe Text
  }
  deriving (Generic, Show)
  deriving anyclass (FromRow, NFData, ToRow)
  deriving (FromField, ToField) via AesonText Context
  deriving (HI.DecodeValue, HI.EncodeValue) via AesonText Context
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake Context


-- | Field order matches 'otelSpanColsSql' (and the INSERT path in 'otelColumns')
-- so FromRow / DecodeRow can be derived generically. Reorder both in lockstep.
--
-- Field count is pinned via doctest so any add/remove fails CI unless
-- 'otelSpanColsSql' + 'otelColumns' are touched in the same change:
--
-- (A promoted @resource___*@\/@attributes___*@ column bumps this count without adding a
-- record field: those are write-side projections of the @resource@\/@attributes@ blobs and
-- are queried by KQL, never read back through 'otelSpanColsSql'.)
--
-- >>> length otelColumns
-- 103
data OtelLogsAndSpans = OtelLogsAndSpans
  { project_id :: Text
  , id :: Text -- UUID
  , timestamp :: UTCTime
  , observed_timestamp :: Maybe UTCTime
  , context :: Maybe Context
  , level :: Maybe Text
  , severity :: Maybe Severity
  , body :: Maybe (AesonText AE.Value)
  , attributes :: Maybe (AesonText (Map Text AE.Value))
  , resource :: Maybe (AesonText (Map Text AE.Value))
  , hashes :: Maybe (V.Vector Text)
  , kind :: Maybe Text
  , status_code :: Maybe Text
  , status_message :: Maybe Text
  , start_time :: UTCTime
  , end_time :: Maybe UTCTime
  , events :: Maybe (AesonText AE.Value)
  , links :: Maybe Text
  , duration :: Maybe Int64
  , name :: Maybe Text
  , parent_id :: Maybe Text
  , summary :: V.Vector Text
  , date :: UTCTime
  , errors :: Maybe (AesonText AE.Value)
  , message_size_bytes :: Int64
  }
  deriving (Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake OtelLogsAndSpans


-- | Extract error events from OpenTelemetry span events
-- Following OpenTelemetry semantic conventions for exceptions:
-- https://opentelemetry.io/docs/reference/specification/trace/semantic_conventions/exceptions/
getErrorEvents :: OtelLogsAndSpans -> V.Vector AE.Value
getErrorEvents OtelLogsAndSpans{events = Just (AesonText (AE.Array arr))} =
  V.filter isErrorEvent arr
  where
    isErrorEvent v =
      maybe False (\n -> "exception" `T.isInfixOf` n || "error" `T.isInfixOf` n)
        $ asTextRaw
        =<< Map.lookup "event_name"
        =<< jsonToMap v
getErrorEvents _ = []


traceIdOf :: OtelLogsAndSpans -> Maybe Text
traceIdOf r = nonEmptyT (r.context >>= (.trace_id))


-- | 'Pkg.Parser.Expr.isErrorSql' over a decoded row. Any record the UI flags as an error
-- also feeds the Issues pipeline — frontend @console.error@ logs and server spans marked
-- ERROR without a recorded exception event.
isErrorRecord :: OtelLogsAndSpans -> Bool
isErrorRecord s =
  any ((`elem` ["error", "fatal"]) . T.toLower) s.level
    || any ((>= 17) . (.severity_number)) s.severity
    || s.status_code
    == Just "ERROR"
    || isJust (Map.lookup "type" =<< jsonToMap =<< Map.lookup "exception" =<< unAesonTextMaybe s.attributes)


-- | Extract all runtime errors from a collection of spans/logs.
-- Prefers OTel @exception.*@ events; falls back to record-level extraction for
-- error-severity records that lack an exception event (e.g. OTLP log records,
-- which always have @events = Nothing@). Expected control flow is dropped whichever
-- producer marked it, including the auto-instrument plugin that bypasses 'runTracing'. So is a
-- user's query the database refused for what it says ('Hasql.interpUser'): the request answered
-- 4xx, and the statement's span is the only part that failed (prod issue 649bcf4c).
getAllATErrors :: V.Vector OtelLogsAndSpans -> V.Vector ErrorPatterns.ATError
getAllATErrors = V.filter (\e -> not $ EF.isExpectedControlFlow e.errorType e.message) . V.concatMap extractErrorsFromSpan . V.filter (not . userQueryRejected)
  where
    extractErrorsFromSpan spanObj =
      let fromEvents = V.mapMaybe (extractATError spanObj) (getErrorEvents spanObj)
       in if V.null fromEvents && isErrorRecord spanObj
            then maybe V.empty V.singleton (extractATErrorFromRecord spanObj)
            else fromEvents
    userQueryRejected s =
      let attrs = unAesonTextMaybe s.attributes
       in atMapText (fst Hasql.userQueryOrigin) attrs
            == Just (snd Hasql.userQueryOrigin)
            && Hasql.isQueryRejection (fold $ atMapText "db.response.status_code" attrs) (fold s.status_message)


-- | Extract error details from an OpenTelemetry exception event.
-- Follows OTel semantic conventions: @event_attributes.exception.{type,message,stacktrace}@.
extractATError :: OtelLogsAndSpans -> AE.Value -> Maybe ErrorPatterns.ATError
extractATError spanObj (AE.Object o) = do
  AE.Object attrs' <- KEM.lookup "event_attributes" o
  AE.Object attrs <- KEM.lookup "exception" attrs'
  -- Strings-only, no NUL-scrub: these feed computeErrorHashes, so widening the
  -- accepted values (or scrubbing) would re-key existing error patterns.
  let getTextOrEmpty k = fromMaybe "" $ asTextRaw =<< KEM.lookup k attrs
  pure $ atErrorFrom spanObj ErrorPatterns.CMExceptionEvent (handledOf =<< KEM.lookup "escaped" attrs) (getTextOrEmpty "type") (getTextOrEmpty "message") (getTextOrEmpty "stacktrace")
extractATError _ _ = Nothing


-- | @exception.escaped@ is deprecated but still OTel's only handled/unhandled signal.
--
-- >>> map handledOf [AE.Bool False, AE.String "true", AE.Null]
-- [Just True,Just False,Nothing]
handledOf :: AE.Value -> Maybe Bool
handledOf = fmap not . \case AE.Bool b -> Just b; AE.String t -> readMaybe (toString $ T.toTitle t); _ -> Nothing


-- | Fallback extractor for error-severity records with no exception event.
-- Reads OTel @attributes.exception.{type,message,stacktrace}@ (nested by
-- 'nestedJsonFromDotNotation'). Browser SDK variants (@attributes.error.*@) are
-- copied into @exception.*@ at ingest by 'migrateHttpSemanticConventions', so
-- only the canonical namespace needs to be checked here. Message falls back to
-- body (log records) / @status_message@ (spans). Returns Nothing when there is no stack
-- and the message says nothing (a dropped connection reports @": "@, prod issue 15efe6c1).
extractATErrorFromRecord :: OtelLogsAndSpans -> Maybe ErrorPatterns.ATError
extractATErrorFromRecord spanObj =
  let attrs = unAesonTextMaybe spanObj.attributes
      excVal k = Map.lookup k =<< jsonToMap =<< Map.lookup "exception" =<< attrs
      excAttr = asTextRaw <=< excVal
      bodyTxt = asTextRaw =<< unAesonTextMaybe spanObj.body
      typ = fromMaybe "Error" (nonEmptyT (excAttr "type"))
      msg = fromMaybe "" $ excAttr "message" <|> bodyTxt <|> spanObj.status_message
      stack = fromMaybe "" (excAttr "stacktrace")
   in atErrorFrom spanObj (bool ErrorPatterns.CMSpanStatus ErrorPatterns.CMLogRecord (isJust spanObj.severity || spanObj.kind == Just "log")) (handledOf =<< excVal "escaped") typ msg stack <$ guard (T.any isAlphaNum msg || not (T.null stack))


-- | Build an 'ErrorPatterns.ATError' from a span/log plus the extracted
-- @(errorType, message, stackTrace)@ triple. Hash-driven dedup groups similar errors.
atErrorFrom :: OtelLogsAndSpans -> ErrorPatterns.CaptureMechanism -> Maybe Bool -> Text -> Text -> Text -> ErrorPatterns.ATError
atErrorFrom spanObj mechanism handled rawTyp msg stack =
  let typ = EF.normalizeExceptionType rawTyp
      attrs = unAesonTextMaybe spanObj.attributes
      resc = unAesonTextMaybe spanObj.resource
      -- Attributes arrive both flat ("client.address") and nested by ingest's dot-notation
      -- expansion ({client: {address}}), so each key is tried both ways.
      getSpanAttr k = (attrs >>= Map.lookup k >>= valText) <|> atMapText k attrs
      getUserAttrM k v = valText =<< Map.lookup k =<< jsonToMap =<< Map.lookup v =<< resc
      getIdentityAttrM k namespaces = asum [getSpanAttr (namespace <> "." <> k) <|> getUserAttrM k namespace | namespace <- namespaces]
      method = getSpanAttr "http.request.method"
      urlPath = getSpanAttr "http.route" <|> getSpanAttr "http.target"
      -- TODO: parse telemetry.sdk.name to SDKTypes
      tech = asTextRaw =<< Map.lookup "language" =<< jsonToMap =<< Map.lookup "sdk" =<< jsonToMap =<< Map.lookup "telemetry" =<< resc
      serviceName = resourceServiceName resc
      -- An unrecognised/absent SDK language parses to the generic frame parser,
      -- which is what the old empty-string default selected too.
      rt = EF.parseRuntime $ fromMaybe "" tech
      -- Span attribute first, resource second: browser SDKs put user_agent/geo on the
      -- span, mobile SDKs put os/device on the resource.
      attr k = getSpanAttr k <|> atMapText k resc
      withVersion n v = n <&> \n' -> maybe n' (\v' -> n' <> " " <> v') v
      ua = attr "user_agent.original"
      (uaBrowser, uaOs, uaDevice) = maybe (Nothing, Nothing, Nothing) ((\(b, o, d) -> (known b, known o, Just d)) . classifyUserAgent) ua
      known v = v <$ guard (v /= "Other")
      hashes = EF.computeErrorHashes spanObj.project_id serviceName spanObj.name rt typ msg stack
   in ErrorPatterns.ATError
        { projectId = UUIDId <$> UUID.fromText spanObj.project_id
        , when = spanObj.timestamp
        , errorType = typ
        , rootErrorType = typ
        , message = msg
        , rootErrorMessage = msg
        , stackTrace = stack
        , hash = hashes.narrow
        , parentHash = Just hashes.broad
        , shapeHash = Just hashes.shape
        , isFramework = Just $ EF.isFrameworkTransportError typ (EF.normalizeMessage msg)
        , technology = Nothing
        , serviceName = serviceName
        , requestMethod = method
        , requestPath = urlPath
        , spanId = spanObj.context >>= (.span_id)
        , traceId = spanObj.context >>= (.trace_id)
        , runtime = tech
        , parentSpanId = spanObj.parent_id
        , endpointHash = Nothing
        , environment = attr "deployment.environment.name" <|> attr "deployment.environment"
        , userId = getIdentityAttrM "id" ["user", "enduser"]
        , userEmail = getIdentityAttrM "email" ["user", "enduser"]
        , userName = getIdentityAttrM "name" ["user", "enduser"]
        , userIp = getSpanAttr "client.address"
        , sessionId = getUserAttrM "id" "session"
        , tenantName = getSpanAttr "tenant.name" <|> getIdentityAttrM "name" ["tenant", "organization"]
        , release = attr "service.version"
        , tenantId = getIdentityAttrM "id" ["tenant", "organization"]
        , handled
        , mechanism = Just mechanism
        , level = spanObj.level <|> (display <$> (spanObj.severity >>= (.severity_text))) <|> ("error" <$ guard (spanObj.status_code == Just "ERROR"))
        , userAgent = ua
        , synthetic = attr "user_agent.synthetic.type"
        , browser = withVersion (attr "user_agent.name") (attr "user_agent.version") <|> uaBrowser
        , os = withVersion (attr "os.name" <|> attr "user_agent.os.name") (attr "os.version" <|> attr "user_agent.os.version") <|> uaOs
        , device = attr "device.model.name" <|> attr "device.model.identifier" <|> uaDevice
        , geoCountry = attr "geo.country.iso_code"
        , geoRegion = attr "geo.region.name" <|> attr "geo.region.iso_code"
        , geoCity = attr "geo.locality.name"
        , threadId = attr "thread.id"
        , threadName = attr "thread.name"
        , urlFull = attr "url.full"
        , urlQuery = attr "url.query"
        , requestHeaders =
            -- `http.request.header.<name>` (semconv, string[] values) or the legacy `.headers`.
            mfilter (not . Map.null)
              . fmap (Map.mapMaybe \case AE.Array vs -> nonEmptyT $ Just $ T.intercalate ", " $ mapMaybe valText $ V.toList vs; v -> valText v)
              $ asum [jsonToMap =<< getNestedValue (T.splitOn "." k) =<< attrs | k <- ["http.request.header", "http.request.headers"]]
        , attachments =
            mfilter (not . null) $ Just [u | k <- ["attachment.url", "screenshot.url"], v <- maybeToList (getNestedValue (T.splitOn "." k) =<< attrs), u <- case v of AE.Array vs -> mapMaybe valText (V.toList vs); _ -> maybeToList (valText v), any (`T.isPrefixOf` u) ["https://", "http://"]]
        }


mkSystemLog
  :: Projects.ProjectId
  -> Text -- event name (e.g., "monitor.alert.triggered")
  -> SeverityLevel
  -> Text -- body message (human-readable)
  -> Map Text AE.Value -- attributes
  -> Maybe Int64 -- optional duration in nanoseconds
  -> UTCTime
  -> OtelLogsAndSpans
mkSystemLog (UUIDId pid) eventName sev bodyMsg attrs duration ts =
  let
    -- OTel severity numbers: TRACE=1, and each level spans 4.
    sevNum = 1 + 4 * fromEnum sev
    levelText = T.toUpper (display sev)
    resource = Map.fromList [("service.name", AE.String "SYSTEM")]
   in
    OtelLogsAndSpans
      { id = ""
      , project_id = UUID.toText pid
      , timestamp = ts
      , parent_id = Nothing
      , observed_timestamp = Just ts
      , hashes = Just V.empty
      , name = Just eventName
      , kind = Just "log"
      , status_code = Nothing
      , status_message = Nothing
      , level = Just levelText
      , severity = Just Severity{severity_text = Just sev, severity_number = sevNum}
      , body = Just $ AesonText $ AE.String bodyMsg
      , duration = duration
      , start_time = ts
      , end_time = Nothing
      , context = Just Context{trace_id = Nothing, span_id = Nothing, trace_state = Nothing, trace_flags = Nothing, is_remote = Nothing}
      , events = Nothing
      , links = Nothing
      , attributes = if Map.null attrs then Nothing else Just (AesonText attrs)
      , resource = Just (AesonText resource)
      , summary = V.empty -- Generated by caller via generateSummary
      , date = ts
      , errors = Nothing
      , message_size_bytes = 0
      }


insertSystemLog
  :: (IOE :> es, Labeled "timefusion" Hasql :> es, Log :> es, Sleep :> es, Time.Time :> es)
  => TfWrite
  -> OtelLogsAndSpans
  -> Eff es ()
insertSystemLog tf otelLog = do
  let minted = mintOtelLogIds (V.singleton otelLog)
  -- System logs are best-effort. The inner write logs its own failure via
  -- logAttention; surface a higher-level "system log dropped" so an incident
  -- triager investigating the original event can see that its trail was lost.
  whenLeftM_ (bulkInsertOtelLogsAndSpansTF tf minted) \wf ->
    Log.logAttention "SYSTEM_LOG_DROPPED" (AE.object ["reason" AE..= writeFailureSummary wf])


-- | Generate summary array for an OtelLogsAndSpans record
-- Format: "field;style⇒value" where:
--   - field is optional (can be empty for plain text)
--   - style can be: info-strong, info-weak, error-strong, error-weak,
--                   warning-strong, warning-weak, success-strong, success-weak, neutral
--   - special styles: "right" for right-aligned items
--   - plain text has no semicolon separator
generateSummary :: OtelLogsAndSpans -> V.Vector T.Text
generateSummary otel =
  case otel.kind of
    Just "log" -> V.fromList [genAIMarker | isJust (atMapText "gen_ai.operation.name" $ unAesonTextMaybe otel.attributes)] <> generateLogSummary otel
    _ -> generateSpanSummary otel


-- | The summary element every GenAI span and log carries. Lists filter on it because a
-- summary-array match is ~20x cheaper on TimeFusion than reading the attributes blob.
genAIMarker :: T.Text
genAIMarker = tag "kind" "neutral" "ai"


-- | The summary element of a reply that stopped early, so lists can count truncations in SQL.
genAIFinishMarker :: GenAI.Abnormal -> T.Text
genAIFinishMarker = tag "gen_ai.response.finish_reasons" "badge-warning" . show


-- | Who a telemetry row is *about*: the session it belonged to, the user it was served for,
-- and the tenant it was scoped to. One list, shared by the log-item detail panel and the
-- \"User & Session\" facet group, so a field that is displayable is also filterable.
--
-- OpenTelemetry standardises @session.*@, @user.*@ and @enduser.*@. It has no tenant
-- convention at all, so the tenant keys here are ones we choose to recognise — which is
-- exactly why they belong in one list rather than being spelled out per call site.
identityFields :: [(T.Text, T.Text)]
identityFields =
  [ ("session.id", "Session ID")
  , ("session.previous.id", "Previous Session ID")
  , ("user.id", "User ID")
  , ("user.email", "User Email")
  , ("user.name", "Username")
  , ("user.full_name", "Full Name")
  , ("user.hash", "User Hash")
  , ("enduser.id", "End-user ID")
  , ("enduser.role", "End-user Role")
  , ("enduser.scope", "End-user Scope")
  , ("tenant.id", "Tenant ID")
  , ("tenant.name", "Tenant")
  , ("organization.id", "Organization ID")
  , ("org.id", "Org ID")
  , ("account.id", "Account ID")
  , ("workspace.id", "Workspace ID")
  , ("customer.id", "Customer ID")
  ]


-- | The identity fields an attribute map actually carries, as @(key, label, value)@ in
-- 'identityFields' order.
--
-- >>> let flat ps = Just (Map.fromList [(k, AE.String v) | (k, v) <- ps])
-- >>> rowIdentity (flat [("user.email","a@b.c"), ("http.route","/x"), ("tenant.id","acme")])
-- [("user.email","User Email","a@b.c"),("tenant.id","Tenant ID","acme")]
--
-- Nested spelling resolves too, since 'atMapText' descends. A blank value counts as
-- absent — an SDK that stamps @user.id: ""@ on every anonymous request would otherwise
-- fill the panel with empty rows:
--
-- >>> rowIdentity (Just (Map.fromList [("user", AE.object ["id" AE..= ("u1" :: T.Text), "email" AE..= ("" :: T.Text)])]))
-- [("user.id","User ID","u1")]
--
-- >>> rowIdentity Nothing
-- []
rowIdentity :: Maybe (Map T.Text AE.Value) -> [(T.Text, T.Text, T.Text)]
rowIdentity attrsM =
  [ (k, label, v)
  | (k, label) <- identityFields
  , v <- maybeToList $ nonEmptyT (atMapText k attrsM)
  ]


-- Shared summary-element helpers (used by both log and span summarizers).
tag :: T.Text -> T.Text -> T.Text -> T.Text
tag n s v = n <> ";" <> s <> "⇒" <> v


-- | Compact identity elements shared by log and span rows. The renderer folds
-- the user fields into one pill (email, then name, then id).
--
-- >>> identitySummary (Just (Map.fromList [("session.id", AE.String "s1"), ("user.email", AE.String "a@b.c")]))
-- ["session;right-badge-neutral\8658s1","user email;right-badge-neutral\8658a@b.c"]
identitySummary :: Maybe (Map T.Text AE.Value) -> [T.Text]
identitySummary attrsM =
  catMaybes
    [ tag "session" "right-badge-neutral" <$> atMapText "session.id" attrsM
    , tag "user email" "right-badge-neutral" <$> atMapText "user.email" attrsM
    , tag "user name" "right-badge-neutral" <$> (atMapText "user.full_name" attrsM <|> atMapText "user.name" attrsM)
    , tag "user id" "right-badge-neutral" <$> atMapText "user.id" attrsM
    ]


encTrunc :: AE.ToJSON a => Int -> a -> T.Text
encTrunc n x = let t = encodeText x in if T.length t > n then T.take (n - 3) t <> "..." else t


generateLogSummary :: OtelLogsAndSpans -> V.Vector T.Text
generateLogSummary otel =
  let
    attrsM = unAesonTextMaybe otel.attributes
    bodyV = unAesonTextMaybe otel.body
    resM = unAesonTextMaybe otel.resource
    isRawDataLog = isNothing otel.body && isNothing otel.severity && maybe True Map.null attrsM

    severityBadge = \case
      SLTrace -> ("badge-neutral", "TRACE")
      SLDebug -> ("badge-neutral", "DEBUG")
      SLInfo -> ("badge-info", "INFO")
      SLWarn -> ("badge-warning", "WARN")
      SLError -> ("badge-error", "ERROR")
      SLFatal -> ("badge-fatal", "FATAL")

    -- Always emits a single element; falls back to "{}" when resource is missing/empty.
    resourceFallback =
      tag "resource" "text-textWeak"
        $ maybe "{}" (encTrunc 500) (mfilter (not . Map.null) resM)

    rawDataLogElements =
      catMaybes
        [ tag "trace_state" "neutral" <$> (otel.context >>= nonEmptyT . (.trace_state))
        , tag "trace_id" "right-badge-neutral" . T.take 16 <$> traceIdOf otel
        , Just resourceFallback
        ]

    -- Body: raw string passes through verbatim; objects prefer extractMessageFromLog
    -- then fall back to encoded JSON; primitives use `show` truncated to 200; Null drops.
    bodyElt =
      bodyV >>= \case
        AE.String t -> Just t
        AE.Object obj -> Just $ fromMaybe (encodeText obj) (extractMessageFromLog (AE.Object obj))
        AE.Null -> Nothing
        v -> Just $ T.take 200 (show v)

    normalLogElements =
      catMaybes
        [ uncurry (tag "severity_text") . severityBadge <$> (otel.severity >>= (.severity_text))
        , bodyElt
        , tag "attributes" "text-textWeak" . encTrunc 500 <$> mfilter (not . Map.null) attrsM
        ]
        <> identitySummary attrsM
   in
    V.fromList $ if isRawDataLog || null normalLogElements then rawDataLogElements else normalLogElements


-- | Classify a browser/frontend span by name into a product-level display category.
-- Returns (human label, badge style class) or Nothing if not a frontend span.
-- Covers page loads, documents, resources, navigations, user actions, long tasks,
-- web vitals. Errors flow through the existing ERROR status path. HTTP fetch/xhr
-- spans ("HTTP GET" etc.) fall through to the generic HTTP path since they have
-- http.request.method / http.response.status_code attributes the existing code handles.
--
-- >>> classifyFrontendSpan "documentLoad"
-- Just ("page load","badge-info")
-- >>> classifyFrontendSpan "resourceFetch"
-- Just ("resource","badge-neutral")
-- >>> classifyFrontendSpan "web-vital.lcp"
-- Just ("vital lcp","badge-vital")
-- >>> classifyFrontendSpan "HTTP GET"
-- Nothing
-- >>> classifyFrontendSpan "random-span"
-- Nothing
classifyFrontendSpan :: T.Text -> Maybe (T.Text, T.Text)
classifyFrontendSpan = \case
  "documentLoad" -> Just ("page load", "badge-info")
  "documentFetch" -> Just ("document", "badge-info")
  "resourceFetch" -> Just ("resource", "badge-neutral")
  "resource" -> Just ("resource", "badge-neutral")
  "navigation" -> Just ("navigation", "badge-info")
  "route.change" -> Just ("navigation", "badge-info")
  "click" -> Just ("click", "badge-action")
  "submit" -> Just ("submit", "badge-action")
  "keydown" -> Just ("keydown", "badge-action")
  "keyup" -> Just ("keyup", "badge-action")
  "longtask" -> Just ("long task", "badge-warning")
  n | Just v <- T.stripPrefix "web-vital." n -> Just ("vital " <> v, "badge-vital")
  _ -> Nothing


-- | Drop scheme+host from a full URL for compact display. Fragments are stripped.
-- Returns the original input when the URL is malformed (has no path).
--
-- >>> shortenUrl "https://example.com/api/orders?id=1#x"
-- "/api/orders?id=1"
-- >>> shortenUrl "http://host/path"
-- "/path"
-- >>> shortenUrl "/already/path"
-- "/already/path"
-- >>> shortenUrl "https://example.com"
-- "example.com"
shortenUrl :: T.Text -> T.Text
shortenUrl full =
  let stripped = fromMaybe full $ T.stripPrefix "https://" full <|> T.stripPrefix "http://" full
      path = T.dropWhile (/= '/') stripped
      chosen = if T.null path then stripped else path
   in T.takeWhile (/= '#') chosen


-- | Extract basename (last path segment, no query/fragment) from a URL.
-- Falls back to the host/path prefix when the URL ends with '/' (no filename).
--
-- >>> urlBasename "https://cdn.example.com/assets/app.js?v=1"
-- "app.js"
-- >>> urlBasename "/img/logo.png"
-- "logo.png"
-- >>> urlBasename "https://example.com/"
-- "example.com"
-- >>> urlBasename ""
-- ""
urlBasename :: T.Text -> T.Text
urlBasename url =
  let stripped = fromMaybe url $ T.stripPrefix "https://" url <|> T.stripPrefix "http://" url
      path = T.takeWhile (\c -> c /= '?' && c /= '#') stripped
      trimmed = T.dropWhileEnd (== '/') path
      seg = snd (T.breakOnEnd "/" trimmed)
   in if T.null seg then trimmed else seg


-- | The authority of an absolute URL, minus any port. Relative URLs have no authority,
-- so they yield @""@ rather than being mistaken for a host.
--
-- >>> hostFromRawUrl "https://api.test.com/v1/users?page=1"
-- "api.test.com"
--
-- The port is not part of the host, and neither is a trailing path:
-- >>> hostFromRawUrl "http://api.test.com:8443/v1"
-- "api.test.com"
-- >>> hostFromRawUrl "https://api.test.com"
-- "api.test.com"
--
-- No scheme means no authority to extract -- a path must never be read as a host:
-- >>> hostFromRawUrl "/api/v1/users"
-- ""
-- >>> hostFromRawUrl ""
-- ""
hostFromRawUrl :: Text -> Text
hostFromRawUrl url = case T.breakOn "://" url of
  (_, rest) | not (T.null rest) -> T.takeWhile (\c -> c /= '/' && c /= ':') (T.drop 3 rest)
  _ -> ""


generateSpanSummary :: OtelLogsAndSpans -> V.Vector T.Text
generateSpanSummary otel =
  let
    attrsM = unAesonTextMaybe otel.attributes
    resM = unAesonTextMaybe otel.resource
    spanNameT = fromMaybe "" otel.name
    frontendCat = classifyFrontendSpan spanNameT
    urlFull = atMapText "url.full" attrsM
    urlPathOrFull = atMapText "url.path" attrsM <|> shortenUrl <$> urlFull
    httpRoute = atMapText "http.route" attrsM
    dbSys = atMapText "db.system.name" attrsM <|> atMapText "db.system" attrsM
    rpcMethod = atMapText "rpc.method" attrsM
    httpStatus = atMapInt "http.response.status_code" attrsM
    httpMethod = atMapText "http.request.method" attrsM
    hasHttp = isJust httpMethod || isJust httpStatus
    genAIOp = atMapText "gen_ai.operation.name" attrsM
    tokens = (,) <$> atMapInt "gen_ai.usage.input_tokens" attrsM <*> atMapInt "gen_ai.usage.output_tokens" attrsM
    abnormalFinish =
      attrsM >>= getNestedValue ["gen_ai", "response", "finish_reasons"] >>= AET.parseMaybe AE.parseJSON >>= \(GenAI.FinishReasons rs) -> asum (map GenAI.abnormalFinish rs)

    durMs d = toText (getDurationNSMS (fromIntegral d))
    statusCodeStyle code
      | code < 200 = "badge-neutral"
      | code < 300 = "badge-2xx"
      | code < 400 = "badge-3xx"
      | code < 500 = "badge-4xx"
      | otherwise = "badge-5xx"
    -- ERROR badge is dropped when http status >=400 already conveys it.
    errorStatus style = case (otel.status_code, httpStatus) of
      (Just "ERROR", Just s) | s >= 400 -> Nothing
      (Just "ERROR", _) -> Just $ tag "status" style "ERROR"
      _ -> Nothing
    dbBadge = \case
      "postgresql" -> tag "db.system" "right-badge-postgres" "postgres"
      "mysql" -> tag "db.system" "right-badge-mysql" "mysql"
      "redis" -> tag "db.system" "right-badge-redis" "redis"
      "mongodb" -> tag "db.system" "right-badge-mongo" "mongodb"
      "elasticsearch" -> tag "db.system" "right-badge-elastic" "elastic"
      s -> tag "db.system" "right-badge-neutral" s

    isEmptySpan = (isNothing otel.name || otel.name == Just "") && maybe True Map.null attrsM

    resourceFallbackElements =
      catMaybes
        [ tag "process" "neutral" <$> (nonEmptyT (atMapText "process.executable.name" resM) <|> ("PID " <>) . show <$> atMapInt "process.pid" resM)
        , tag "service" "neutral" <$> atMapText "service.name" resM
        , tag "resource" "text-textWeak" . encTrunc 300 <$> mfilter (not . Map.null) (Map.filterWithKey (\k _ -> k /= "process") <$> resM)
        , tag "trace_id" "right-badge-neutral" . T.take 16 <$> traceIdOf otel
        , tag "duration" "right-badge-neutral" . durMs <$> otel.duration
        ]

    -- Accessible labels before raw selectors.
    clickLabelKeys = ["target.aria_label", "aria.label", "target.text_content", "text_content", "target.element", "target_element", "target.tag_name", "target.xpath", "event_type"]
    -- Frontend-derived label (suppressed via `frontendCat *>` when span isn't classified frontend).
    frontendLabel =
      frontendCat *> case spanNameT of
        n | n `elem` ["documentLoad", "documentFetch", "navigation", "route.change"] -> tag "url" "text-textStrong" <$> urlPathOrFull
        n | n `elem` ["resourceFetch", "resource"] -> tag "resource" "text-textStrong" . urlBasename <$> (urlFull <|> urlPathOrFull)
        n | n `elem` ["click", "submit", "keydown", "keyup"] -> tag "target" "text-textStrong" <$> asum (map (`atMapText` attrsM) clickLabelKeys)
        "longtask" -> tag "blocked" "text-textStrong" . ("main thread " <>) . durMs <$> otel.duration
        n | "web-vital." `T.isPrefixOf` n -> (\v -> tag "value" "text-textStrong" (v <> "ms")) <$> atMapText "value" attrsM
        _ -> Nothing

    -- Original arm order preserved: request_type wins before database/internal.
    requestType = case (otel.kind, hasHttp, atMapText "component" attrsM) of
      (Just "server", True, _) -> Just "incoming"
      (Just "client", True, _) -> Just "outgoing"
      (_, True, Just comp) | "proxy" `T.isInfixOf` comp -> Just "incoming"
      (_, True, _) -> Just "outgoing"
      (Just "server", _, _) | isJust rpcMethod -> Just "incoming"
      (Just "client", _, _) | isJust rpcMethod -> Just "outgoing"
      _ -> Nothing
    kindElt = case frontendCat of
      Just (cat, style) -> Just $ tag "kind" style cat
      Nothing ->
        tag "request_type" "neutral"
          <$> requestType
          <|> tag "kind" "neutral" "database"
          <$ guard (isJust dbSys)
          <|> genAIMarker
          <$ genAIOp
          <|> tag "kind" "neutral" "internal"
          <$ guard (otel.kind == Just "internal")

    routeOrUrl = case (httpRoute, urlPathOrFull, frontendLabel) of
      (_, _, Just _) -> Nothing
      (Just route, _, _) -> Just $ tag "route" "neutral" route
      (_, Just url, _) -> Just $ tag "url" "neutral" url
      _ -> Nothing

    spanNameFallback = do
      n <- otel.name
      guard $ isNothing httpRoute && isNothing urlPathOrFull && isNothing frontendLabel
      pure $ tag "span_name" "neutral" n

    normalElements =
      catMaybes
        [ kindElt
        , frontendLabel
        , (\c -> tag "status_code" (statusCodeStyle c) (show c)) <$> httpStatus
        , (\m -> tag "method" (methodStyle m) m) <$> httpMethod
        , tag "host" "neutral" <$> (guard (requestType == Just "outgoing") *> asum (map nonEmptyT [atMapText "server.address" attrsM, hostFromRawUrl <$> urlFull]))
        , routeOrUrl
        , tag "db.system" "neutral" <$> dbSys
        , tag "db.query.text" "text-textStrong" . T.take 200 <$> (dbSys *> (atMapText "db.query.text" attrsM <|> atMapText "db.statement" attrsM))
        , tag "rpc.method" "neutral" <$> rpcMethod
        , tag "rpc.service" "neutral" <$> atMapText "rpc.service" attrsM
        , spanNameFallback
        , errorStatus "badge-error"
        , genAIFinishMarker <$> abnormalFinish
        , tag "attributes" "text-textWeak" . encTrunc 500 <$> mfilter (not . Map.null) attrsM
        , errorStatus "right-badge-error"
        , dbBadge <$> dbSys
        , (atMapInt "http.response.body.size" attrsM <|> atMapInt "http.response_content_length" attrsM) >>= \n -> guard (n > 0) $> tag "size" "right-badge-neutral" (formatBytes n)
        , tag "protocol" "right-badge-neutral" "http" <$ guard hasHttp
        , tag "protocol" "right-badge-neutral" "rpc" <$ rpcMethod
        , tag "gen_ai.usage" "right-badge-neutral" <$> (tokens >>= \(i, o) -> tokenFlow (Just $ fromIntegral i) (Just $ fromIntegral o))
        , tag "gen_ai.usage.cost" "right-badge-neutral" . GenAI.formatUsd <$> (attrsM >>= getNestedValue ["gen_ai", "usage", "cost"] >>= GenAI.num)
        , tag "duration" "right-badge-neutral" . durMs <$> otel.duration
        ]
        <> identitySummary attrsM
   in
    V.fromList (if isEmptySpan then resourceFallbackElements else normalElements)


methodStyle :: T.Text -> T.Text
methodStyle = \case
  "GET" -> "badge-GET"
  "POST" -> "badge-POST"
  "PUT" -> "badge-PUT"
  "DELETE" -> "badge-DELETE"
  "PATCH" -> "badge-PATCH"
  _ -> "badge-neutral"


-- | Deterministic point ids make retry and DLQ replay safe on both stores.
-- The series hash intentionally excludes timestamps; the point id includes them.
metricIdNamespace :: UUID.UUID
metricIdNamespace = [uuid|5a5e99db-2f4d-58c6-9f8a-b9db1f6139aa|]


-- | v5 id over 0x1F-joined key parts, in 'metricIdNamespace'.
metricUuid :: [Text] -> UUID.UUID
metricUuid = generateNamedV5 metricIdNamespace . encodeUtf8 . T.intercalate "\x1f"


metricSeriesId :: MetricRecord -> Text
metricSeriesId MetricRecord{projectId, metricName, metricType, metricUnit, resource, attributes, instrumentationScope} =
  UUID.toText
    $ metricUuid
      [ "series"
      , UUID.toText projectId
      , metricName
      , show metricType
      , metricUnit
      , encodeText resource
      , encodeText attributes
      , encodeText instrumentationScope
      ]


metricId :: MetricRecord -> UUID.UUID
metricId r@MetricRecord{metricTime, startTimestamp, metricValue} =
  metricUuid
    [ "point"
    , metricSeriesId r
    , toText $ iso8601Show metricTime
    , maybe "" (toText . iso8601Show) startTimestamp
    , encodeText $ AE.toJSON metricValue
    ]


mintMetricIds :: V.Vector MetricRecord -> V.Vector MetricRecord
mintMetricIds = V.map $ \r -> r{id = Just $ fromMaybe (metricId r) r.id}


-- | Write raw metrics to TimeFusion, as 'bulkInsertOtelLogsAndSpansTF' does logs and
-- spans. The caller mints ids before calling this function; it is repeated
-- defensively here so ad-hoc producers cannot write random ids.
bulkInsertOtelMetrics
  :: (Concurrent :> es, Hasql :> es, IOE :> es, Labeled "timefusion" Hasql :> es, Log :> es, Sleep :> es)
  => MetricCatalogBuffer
  -> Bool
  -> V.Vector MetricRecord
  -> Eff es (Either WriteFailure ())
bulkInsertOtelMetrics catalogBuffer tfPgTypes records0 = do
  let records = mintMetricIds records0
  (result, rawPersisted) <-
    if V.null records
      then pure (Right (), False)
      else
        withWriteBatch "otel_metrics" ((\r -> (UUID.toText r.projectId, r.metricTime, UUID.toText $ fromMaybe (metricId r) r.id)) <$> records)
          $ persist (V.length records) (labeled @"timefusion" @Hasql $ insertOtelMetrics tfPgTypes records)
  -- Raw storage is authoritative. Catalog work is buffered and only a full
  -- threshold batch is flushed on the ingestion path.
  when rawPersisted $ whenJustM (enqueueMetricCatalog catalogBuffer records) \batch ->
    whenLeftM_ (trySync $ upsertMetricMetadata batch) \e ->
      Log.logAttention "OTEL_METRICS_META_WRITE_FAILED" (AE.object ["record_count" AE..= V.length batch, "error" AE..= show @Text e])
  pure result


-- | Per-row prep for the metrics bulk insert, mirroring 'OtelRow': the
-- attribute/resource maps and the native value columns are derived ONCE instead
-- of once per column projection (there are 67 of them).
data MetricRow = MetricRow
  { rec :: MetricRecord
  , attrs :: Maybe (Map.Map Text AE.Value)
  , resourceMap :: Maybe (Map.Map Text AE.Value)
  , native :: NativeMetricColumns
  }


-- | Single source of truth for the otel_metrics bulk insert. One 'BulkCol' per
-- column, in table order; 'unnestInsert' derives the whole statement from it.
metricColumns :: [MetricCol]
metricColumns =
  let fld nm g = column nm (\r -> g r.rec)
      resourceText nm key = column nm (\r -> atMapText key r.resourceMap)
      attrText nm key = column nm (\r -> atMapText key r.attrs)
      attrInt nm key = column nm (\r -> fromIntegral @Int @Int32 <$> atMapInt key r.attrs)
      nat nm g = column nm (\r -> g r.native)
      i32 nm g = column nm (\r -> fromIntegral @Int @Int32 <$> g r.native)
      nums nm ty g = numArrayColumn nm ty (\r -> g r.native)
   in [ fld "project_id" (Just . UUID.toText . (.projectId))
      , tsColumn "timestamp" (Just . (.metricTime) . (.rec))
      , dateColumn "date" (Just . toText . iso8601Show . utctDay . (.metricTime) . (.rec))
      , tsColumn "start_timestamp" ((.startTimestamp) . (.rec))
      , tsColumn "ingested_at" (Just . (.timestamp) . (.rec))
      , castColumn "id" "uuid" (\r -> Just (UUID.toText (fromMaybe (metricId r.rec) r.rec.id)))
      , fld "series_id" (Just . metricSeriesId)
      , fld "metric_name" (Just . (.metricName))
      , fld "metric_description" (Just . (.metricDescription))
      , fld "metric_unit" (Just . (.metricUnit))
      , fld "metric_type" (Just . (.metricType))
      , fld "aggregation_temporality" (.aggregationTemporality)
      , fld "is_monotonic" (.isMonotonic)
      , fld "flags" (Just . fromIntegral @Int @Int64 . (.flags))
      , jsonColumn "resource" (Just . (.resource) . (.rec))
      , fld "resource_schema_url" (Just . (.resourceSchemaUrl))
      , fld "scope_name" (\m -> scopeField "name" m.instrumentationScope)
      , fld "scope_version" (\m -> scopeField "version" m.instrumentationScope)
      , fld "scope_schema_url" (Just . (.scopeSchemaUrl))
      , jsonColumn "attributes" (Just . (.attributes) . (.rec))
      , fld "dropped_attributes_count" (Just . fromIntegral @Int @Int64 . (.droppedAttributesCount))
      , jsonColumn "exemplars" (Just . (.exemplars) . (.rec))
      , column "resource___service___name" (\r -> Just (metricServiceNameFromResource r.rec.metricName r.rec.resource))
      , resourceText "resource___service___namespace" "service.namespace"
      , resourceText "resource___service___instance___id" "service.instance.id"
      , resourceText "resource___service___version" "service.version"
      , resourceText "resource___deployment___environment___name" "deployment.environment.name"
      , resourceText "resource___host___name" "host.name"
      , resourceText "resource___container___name" "container.name"
      , resourceText "resource___k8s___cluster___name" "k8s.cluster.name"
      , resourceText "resource___k8s___namespace___name" "k8s.namespace.name"
      , resourceText "resource___k8s___pod___name" "k8s.pod.name"
      , resourceText "resource___k8s___container___name" "k8s.container.name"
      , resourceText "resource___cloud___provider" "cloud.provider"
      , resourceText "resource___cloud___region" "cloud.region"
      , resourceText "resource___cloud___availability___zone" "cloud.availability_zone"
      , attrText "attributes___http___request___method" "http.request.method"
      , attrText "attributes___http___route" "http.route"
      , attrInt "attributes___http___response___status_code" "http.response.status_code"
      , attrText "attributes___error___type" "error.type"
      , attrText "attributes___rpc___service" "rpc.service"
      , attrText "attributes___rpc___method" "rpc.method"
      , attrInt "attributes___rpc___grpc___status_code" "rpc.grpc.status_code"
      , attrText "attributes___db___system___name" "db.system.name"
      , attrText "attributes___db___operation___name" "db.operation.name"
      , attrText "attributes___messaging___system" "messaging.system"
      , attrText "attributes___messaging___operation" "messaging.operation"
      , attrText "attributes___messaging___destination___name" "messaging.destination.name"
      , nat "value" (.nValue)
      , nat "value_double" (.nValueDouble)
      , nat "value_int" (.nValueInt)
      , nat "distribution_count" (.nCount)
      , nat "distribution_sum" (.nSum)
      , nat "distribution_min" (.nPointMin)
      , nat "distribution_max" (.nPointMax)
      , nums "hist_bucket_counts" "bigint" (.nBucketCounts)
      , nums "hist_explicit_bounds" "double precision" (.nExplicitBounds)
      , i32 "exp_hist_scale" (.nExpHistScale)
      , nat "exp_hist_zero_count" (.nExpHistZeroCount)
      , nat "exp_hist_zero_threshold" (.nExpHistZeroThreshold)
      , i32 "exp_hist_pos_offset" (.nExpHistPosOffset)
      , nums "exp_hist_pos_buckets" "bigint" (.nExpHistPosBuckets)
      , i32 "exp_hist_neg_offset" (.nExpHistNegOffset)
      , nums "exp_hist_neg_buckets" "bigint" (.nExpHistNegBuckets)
      , quantileColumn "summary_quantiles" True (\r -> r.native.nQuantiles)
      , quantileColumn "summary_values" False (\r -> r.native.nQuantiles)
      , fld "message_size_bytes" (Just . (.messageSizeBytes))
      ]


-- | Insert metrics into a single store as ONE statement whose text does not
-- depend on the batch size. See 'unnestInsert' for why that matters.
-- Reports the SUBMITTED count, not @rowsAffected@, and that is load-bearing:
-- the PG leg carries @ON CONFLICT (project_id, timestamp, id) DO NOTHING@, so a
-- replayed export legitimately affects ZERO rows while losing nothing — the
-- conflicting row is already durable. 'unaccountedRows' cannot tell a skipped
-- duplicate from a dropped row, so feeding it @rowsAffected@ makes every replay
-- look like silent under-persistence: it raises 'SilentUnderPersistError', which
-- becomes @Left WriteFailure@, which the gRPC handler reports as
-- @"OTLP write failed: pg-failed"@ and the batch goes to the DLQ.
--
-- The VALUES implementation this replaced used @interpExecute_@ and hard-coded
-- @V.length records@ for exactly this reason, with the same comment ("a chunk
-- either lands whole or throws"); switching to a statement that returns
-- @rowsAffected@ silently changed that contract.
--
-- 'bulkInsertOtelLogsAndSpans' is deliberately NOT changed: it has no
-- @ON CONFLICT@, so affected and submitted are the same number there.
--
-- The statement still throws on a real failure, so a genuinely lost batch is
-- caught by the exception path rather than by row accounting.
insertOtelMetrics :: DB es => Bool -> V.Vector MetricRecord -> Eff es BulkInsertResult
insertOtelMetrics usePgTypes records
  | V.null records = pure mempty
  | otherwise = do
      _affected <- Hasql.use $ HSession.statement () (unnestInsert "otel_metrics" metricColumns " ON CONFLICT (project_id, timestamp, id) DO NOTHING" usePgTypes (V.map (\r -> MetricRow r (jsonToMap r.attributes) (jsonToMap r.resource) (metricValueToNative r.metricValue)) records))
      pure (BulkInsertResult (fromIntegral (V.length records)))


-- | Catalog rows are one per metric descriptor, never one per data point.
-- Callers batch this after raw persistence; it intentionally uses the ordinary
-- Hasql interpreter because the catalog is TimescaleDB-only.
-- Rows go in conflict-key order, as in 'reconcileMetricCatalog', so concurrent upserts lock alike (40P01).
upsertMetricMetadata :: DB es => V.Vector MetricRecord -> Eff es ()
upsertMetricMetadata records = unless (V.null records) do
  let rows = ordNub $ V.toList $ V.map catalogRow records
  Hasql.interpExecute_
    $ [HI.sql|INSERT INTO otel_metrics_meta (
      project_id, metric_name, metric_type, metric_unit, metric_description,
      service_name, scope_name, scope_version, metric_labels,
      first_seen_at, last_seen_at, first_timestamp, last_timestamp
    ) SELECT * FROM (VALUES |]
    <> mconcat (intersperse [HI.sql|,|] (catalogSql <$> rows))
    <> [HI.sql|) v ORDER BY 1, 2, 3, 4, 6, 7 ON CONFLICT (project_id, metric_name, metric_type, metric_unit, service_name, scope_name) DO UPDATE SET
        metric_description = EXCLUDED.metric_description,
        scope_version = EXCLUDED.scope_version,
        metric_labels = ARRAY(SELECT DISTINCT unnest(otel_metrics_meta.metric_labels || EXCLUDED.metric_labels)),
        last_seen_at = GREATEST(otel_metrics_meta.last_seen_at, EXCLUDED.last_seen_at),
        first_timestamp = LEAST(otel_metrics_meta.first_timestamp, EXCLUDED.first_timestamp),
        last_timestamp = GREATEST(otel_metrics_meta.last_timestamp, EXCLUDED.last_timestamp)|]
  where
    catalogRow r@MetricRecord{projectId, metricName, metricType, metricUnit, metricDescription, metricTime, timestamp, instrumentationScope} =
      let scope = scopeField "name" instrumentationScope
          scopeVersion = scopeField "version" instrumentationScope
          labels = V.fromList $ ordNub $ metricAttributePaths "attributes" r.attributes <> metricAttributePaths "resource" r.resource
       in (projectId, metricName, metricType, metricUnit, metricDescription, metricServiceNameFromResource metricName r.resource, fromMaybe "" scope, scopeVersion, labels, timestamp, metricTime)
    catalogSql (pid, name, typ, unit, desc, service, scope, scopeVersion, labels, seen, pointTime) =
      [HI.sql|(#{pid}, #{name}, #{typ}, #{unit}, #{desc}, #{service}, #{scope}, #{scopeVersion}, #{labels}::text[], #{seen}, #{seen}, #{pointTime}, #{pointTime})|]
