{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE NoFieldSelectors #-}

module Pages.Charts.Charts (queryMetrics, queryProjectMetrics, queryMetricsStream, queryMetricsWithCacheUsing, ChartStream, streamQuery_, StreamDesynced (..), MetricsData (..), MetricsStats (..), DataType (..), convertTimestampsToMs) where

import Control.Concurrent (threadWaitRead)
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as E
import Control.Exception.Annotated (checkpoint, try)
import Control.Monad (foldM)
import Control.Retry qualified as Retry
import Data.Aeson qualified as AE
import Data.Annotation (toAnnotation)
import Data.ByteString qualified as BS
import Data.Default
import Data.Effectful.Hasql (SqlSource (..), runHasqlPool)
import Data.List (lookup)
import Data.Map.Strict qualified as M
import Data.Pool (Pool, destroyAllResources, withResource)
import Data.Scientific (Scientific)
import Data.Text qualified as T
import Data.Text.Display (display)
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Tuple.Extra (fst3, snd3, thd3)
import Data.Vector qualified as V
import Data.Vector.Algorithms.Intro qualified as VA
import Database.PostgreSQL.LibPQ qualified as PQ
import Database.PostgreSQL.Simple (Connection, FromRow, SomePostgreSqlException, SqlError (..), execute, query_)
import Database.PostgreSQL.Simple.FromField (FromField (..), ResultError (..), typeOid)
import Database.PostgreSQL.Simple.FromRow (fromRow)
import Database.PostgreSQL.Simple.Internal qualified as PGI
import Database.PostgreSQL.Simple.Ok (ManyErrors (..), Ok (..))
import Database.PostgreSQL.Simple.Transaction (IsolationLevel (ReadCommitted), ReadWriteMode (ReadOnly), TransactionMode (..), withTransactionMode)
import Database.PostgreSQL.Simple.TypeInfo.Static (numeric, timestamptz, typoid)
import Database.PostgreSQL.Simple.Types (Only (..), Query (Query), fromOnly)
import Effectful (Eff, IOE, runEff, (:>))
import Effectful.Error.Static (Error, throwError)
import Effectful.Labeled (runLabeled)
import Effectful.Log (Log)
import Effectful.Reader.Static qualified
import Effectful.Time qualified as Time
import GHC.Clock (getMonotonicTimeNSec)
import Models.Apis.Cohorts qualified as Cohorts
import Models.Apis.LogQueries qualified as LogQueries
import Models.Ids qualified as Projects
import OpenTelemetry.Attributes qualified as OA
import Pages.Charts.Types (DataType (..), MetricsData (..), MetricsStats (..))
import Pkg.Components.TimePicker qualified as Components
import Pkg.DeriveUtils (DB, pgSpan)
import Pkg.Metrics qualified as Metrics
import Pkg.Parser (BinDensity, QueryComponents (finalColumns, finalSummarizeQuery, whereClause), RangeEnd (..), ResultShape (..), SqlQueryCfg (..), TemplateLang (..), analysisShapes, applyScopedQuery, buildDateRange, defSqlQueryCfg, fillQueryTemplate, listToColNames, mkScopedQuery, pSource, queryASTToComponents, resultShape, scopedWhere, variablePresets, variablePresetsKQL)
import Pkg.Parser.Expr (Subject (..))
import Pkg.Parser.Stats (AggFunction (..), BinFunction (..), ByClauseItem (..), Section (..), Sources (..), SummarizeByClause (..), parseQueryDiagnosed, primaryAlertAggs, queryErrorText, rowFiltersOnly)
import Pkg.QueryCache qualified as QC
import Relude hiding (Sum)
import Servant qualified
import Servant.Server (ServerError (errBody), err400)
import Servant.Types.SourceT (SourceT (..), StepT (..))
import System.Config (AuthContext (..), withDemoSlot, withDemoSlotEff)
import System.IO.Error (ioeGetLocation)
import System.Logging qualified as Log
import System.Tracing (Tracing, withSpan_)
import System.Types (Mime)
import Text.Megaparsec (parseMaybe)
import UnliftIO.Async (withAsync)
import UnliftIO.Async qualified
import UnliftIO.Exception (catch, throwIO, tryAny)
import Utils qualified


pivot' :: V.Vector (Int, Text, Double) -> (V.Vector Text, V.Vector (V.Vector (Maybe Double)), Double, Double, MetricsStats)
pivot' rows
  | V.null rows = (V.empty, V.empty, 0.0, 0.0, def)
  | otherwise =
      let headers = V.uniq . V.map snd3 . V.modify (VA.sortBy (comparing snd3)) $ rows
          grouped =
            V.groupBy (\a b -> fst3 a == fst3 b)
              $ V.modify (VA.sortBy (comparing fst3)) rows
          dataset = V.fromList $ map (transform headers) grouped
          s = QC.summarizeSeries dataset
       in (headers, dataset, s.rowsCount, s.rowsPerMin, s.stats)


transform :: V.Vector Text -> V.Vector (Int, Text, Double) -> V.Vector (Maybe Double)
transform fields tuples =
  V.cons (Just timestamp) (V.map (\field -> thd3 <$> V.find ((== field) . snd3) tuples) fields)
  where
    timestamp = fromIntegral $ maybe 0 fst3 (tuples V.!? 0)


type M = Maybe


-- | Select the storage semantics used by both SQL generation and execution.
-- Keeping this decision in one helper prevents PostgreSQL queries from being
-- generated with TimeFusion-only functions while still targeting the PG pool.
--
-- Telemetry lives in TimeFusion; only an explicit 'SqlPostgres' reads Postgres.
--
-- >>> map usesTimefusionBackend [Nothing, Just SqlPostgres, Just SqlTimefusion]
-- [True,False,True]
usesTimefusionBackend :: Maybe SqlSource -> Bool
usesTimefusionBackend = maybe True (== SqlTimefusion)


queryMetrics :: (DB es, Effectful.Error.Static.Error ServerError :> es, Effectful.Reader.Static.Reader AuthContext :> es, IOE :> es, Log :> es, Time.Time :> es, Tracing :> es) => M SqlSource -> M DataType -> M Projects.ProjectId -> M Text -> M Text -> M Text -> M Text -> M Text -> M Text -> M BinDensity -> [(Text, Maybe Text)] -> Eff es MetricsData
queryMetrics dbSource respDataType pidM queryM querySQLM sinceM fromM toM sourceM binDensityM allParams = do
  pid <- requireProject pidM
  queryProjectMetrics dbSource respDataType pid queryM querySQLM sinceM fromM toM sourceM binDensityM allParams


-- | The chart JSON endpoints' one refusal; its 400 body is a wire contract.
requireProject :: Error ServerError :> es => M Projects.ProjectId -> Eff es Projects.ProjectId
requireProject = maybe (throwError err400{errBody = "project_id is required"}) pure


queryProjectMetrics :: (DB es, Effectful.Reader.Static.Reader AuthContext :> es, IOE :> es, Log :> es, Time.Time :> es, Tracing :> es) => M SqlSource -> M DataType -> Projects.ProjectId -> M Text -> M Text -> M Text -> M Text -> M Text -> M Text -> M BinDensity -> [(Text, Maybe Text)] -> Eff es MetricsData
queryProjectMetrics dbSource (maybeToMonoid -> respDataType) pid queryM querySQLM sinceM fromM toM sourceM binDensityM allParams = do
  authCtx <- Effectful.Reader.Static.ask @AuthContext
  now <- Time.currentTime
  let ChartQuery{config = cfg@SqlQueryCfg{dateRange = (fromD, toD), source}, ..} = prepareChartQuery respDataType pid now (Components.TimePicker sinceM fromM toM) sourceM binDensityM queryM querySQLM allParams
  resolved <- liftIO $ resolveCohorts authCtx pid now parsed
  case (resolved, sql) of
    (Left err, _) -> pure (emptyMetricsFor now fromD toD){error = Just err}
    (Right queryAST, Just template) -> do
      let tbl = display (fromMaybe SSpans source)
          sqlQuery = fillQueryTemplate SqlTemplate mapping template
      convertTimestampsToMs
        <$> withChartSpan
          tbl
          (chartSpanAttrs tbl sqlQuery respDataType pid.toText <> [("monoscope.kql.query", OA.toAttribute query), ("monoscope.kql.mode", OA.toAttribute ("sql" :: Text))])
          sqlQuery
          (emptyMetricsFor now fromD toD)
          (runRawQuery authCtx dbSource respDataType cfg queryAST query template mapping liveRange Nothing)
    (Right queryAST, Nothing) ->
      let actualDataType = decoderFor respDataType queryAST
       in nameCategories cfg queryAST
            . convertTimestampsToMs
            . coerceBinnedScalar respDataType actualDataType
            <$> queryMetricsWithCache authCtx dbSource actualDataType pid source queryAST cfg query now liveRange


data ChartQuery = ChartQuery
  { config :: !SqlQueryCfg
  , mapping :: !(M.Map Text Text)
  , query :: !Text
  , sql :: !(Maybe Text)
  , parsed :: !(Either Text [Section])
  , liveRange :: !Bool
  }


resolveCohorts :: AuthContext -> Projects.ProjectId -> UTCTime -> Either Text [Section] -> IO (Either Text [Section])
resolveCohorts ctx pid now = either (pure . Left) (runEff . Effectful.Reader.Static.runReader ctx . runHasqlPool ctx.hasqlPool . runLabeled @"timefusion" (runHasqlPool ctx.hasqlTimefusionPool) . withDemoSlotEff pid . Cohorts.resolve pid now)


-- | A grouped result names its columns, so a chart can label its categories and series.
nameCategories :: SqlQueryCfg -> [Section] -> MetricsData -> MetricsData
nameCategories cfg ast md
  | resultShape ast `elem` (Categories : Row : analysisShapes) = md{headers = V.fromList $ listToColNames (snd $ queryASTToComponents cfg ast).finalColumns}
  | otherwise = md


-- | Shared preparation; scope errors precede KQL diagnostics on both transports.
-- Chart routes supply the authenticated environment and service.
prepareChartQuery :: DataType -> Projects.ProjectId -> UTCTime -> Components.TimePicker -> Maybe Text -> Maybe BinDensity -> Maybe Text -> Maybe Text -> [(Text, Maybe Text)] -> ChartQuery
prepareChartQuery requested pid now timePicker sourceM densityM queryM querySQLM allParams = ChartQuery{..}
  where
    (fromD, toD, currentRange) = Components.parseTimeRange now timePicker
    density = fromMaybe def densityM
    source = parseMaybe pSource =<< Utils.nonEmptyT sourceM
    scope = mkScopedQuery pid (fromD, toD) (Utils.nonEmptyT $ join $ lookup "environment" allParams) (Utils.nonEmptyT $ join $ lookup "service" allParams)
    config = (applyScopedQuery scope $ defSqlQueryCfg pid now source Nothing){binDensity = density}
    mapping = variablePresets density pid.toText fromD toD allParams now
    mappingKQL = variablePresetsKQL density pid.toText fromD toD allParams now
    query = maybeToMonoid $ Utils.nonEmptyT queryM
    sql = Utils.nonEmptyT querySQLM
    kql = fillQueryTemplate KqlTemplate mappingKQL query
    parsed = maybe kqlParsed Left (sql >>= rawSqlScopeError config.environment config.service . fillQueryTemplate SqlTemplate mapping)
    -- Rendering nested KQL functions costs depth times length, and /widget inflates up to 1 MiB.
    kqlParsed
      | T.compareLength kql 65536 == GT = Left $ "Query is " <> show (T.length kql) <> " characters; the limit is 65536."
      | otherwise = do
          ast <- first queryErrorText $ parseQueryDiagnosed source kql
          if isNothing sql then validateNumericChart requested ast else Right ast
    liveRange = maybe False (T.null . snd) currentRange


-- | Both JSON and streaming raw SQL use exactly the same bounds and cache key.
-- Only the leader emits partial rows; followers receive the complete shared result.
runRawQuery :: (DB es, IOE :> es) => AuthContext -> Maybe SqlSource -> DataType -> SqlQueryCfg -> [Section] -> Text -> Text -> M.Map Text Text -> Bool -> Maybe (MetricsData -> IO ()) -> Eff es MetricsData
runRawQuery authCtx dbSource decoder cfg ast kql template mapping liveRange progress = do
  let endpoint = Utils.nonEmptyT $ M.lookup "var-endpointHash" mapping
      bounds = case (endpoint, liveRange, cfg.dateRange) of
        (Just _, True, (Just rangeFrom, Just rangeTo)) ->
          let end = QC.bucketStart "15 seconds" rangeTo
           in (Just $ addUTCTime (diffUTCTime rangeFrom rangeTo) end, Just end)
        _ -> cfg.dateRange
      cacheCfg = cfg{dateRange = bounds}
      (_, components) = queryASTToComponents cacheCfg ast
      (from, to) = bounds
      canonical =
        M.fromList [("query_ast_filters", scopedWhere cacheCfg (buildDateRange cacheCfg) (fromMaybe "TRUE" components.whereClause))]
          <> variablePresets cfg.binDensity cfg.pid.toText from to (M.toList (Just <$> mapping)) cfg.currentTime
          <> mapping
  -- The template names tenant tables; scoping makes each the project's slice before it runs.
  let postgres = not $ usesTimefusionBackend dbSource
  case LogQueries.scopeUserSql postgres cfg.pid (fillQueryTemplate SqlTemplate canonical template) of
    Left err -> pure (emptyMetricsFor cfg.currentTime from to){error = Just err}
    Right scoped -> do
      -- User SQL on Postgres returns at most 100k rows, which the decoders hold in memory at once.
      let sql = bool scoped ("SELECT * FROM (" <> scoped <> ") capped LIMIT 100000") postgres
      let fetch = liftIO $ fetchMetricsDataWithProgress ("30s" <$ guard postgres) progress decoder sql cfg.currentTime from to authCtx cfg.pid dbSource >>= either throwIO pure
      case (endpoint, from, to) of
        (Just endpointHash, Just start, Just end) ->
          QC.cachedRawQuery
            authCtx.rawQueryFlights
            cfg.currentTime
            QC.RawCacheKey
              { projectId = cfg.pid
              , endpointHash
              , from = start
              , to = end
              , environment = cfg.environment
              , service = cfg.service
              , sqlQuery = sql
              , kqlQuery = kql
              , rollupInterval = M.findWithDefault "" "rollup_interval" canonical
              , backend = bool SqlPostgres SqlTimefusion $ usesTimefusionBackend dbSource
              , decoder
              }
            fetch
        _ -> fetch


-- | A raw template cannot be safely amended at an arbitrary position. When the
-- authenticated route selected an environment, make scope an explicit template
-- contract instead of silently showing every environment. The generated AST
-- predicate also includes project and time constraints.
rawSqlScopeError :: Maybe Text -> Maybe Text -> Text -> Maybe Text
rawSqlScopeError environment service template
  | isNothing environment && isNothing service = Nothing
  | "{{query_ast_filters}}" `T.isInfixOf` template = Nothing
  | isJust environment && isNothing service = Just "This raw SQL widget must include {{query_ast_filters}} to respect the selected environment."
  | isNothing environment && isJust service = Just "This raw SQL widget must include {{query_ast_filters}} to respect the selected service."
  | otherwise = Just "This raw SQL widget must include {{query_ast_filters}} to respect the selected environment and service."


-- | Compile both complete and streamed KQL chart queries. The scalar JSON
-- decoder needs a JSON column, not the native SQL type of the aggregate.
--
-- >>> import Pkg.Parser (fixedUTCTime, parseQueryToAST)
-- >>> let q = parseQueryToAST "summarize count()"; cfg = defSqlQueryCfg def fixedUTCTime Nothing Nothing
-- >>> (T.isPrefixOf "SELECT to_jsonb(value)" . kqlChartSQL DTJson cfg) <$> q
-- Right True
-- >>> (T.isPrefixOf "SELECT count(" . kqlChartSQL DTFloat cfg) <$> q
-- Right True
kqlChartSQL :: DataType -> SqlQueryCfg -> [Section] -> Text
kqlChartSQL decoder cfg ast
  | decoder == DTJson && resultShape ast == Scalar = "SELECT to_jsonb(value) FROM (" <> statement <> ") AS scalar_result(value)"
  | otherwise = statement
  where
    statement = maybeToMonoid (snd $ queryASTToComponents cfg ast).finalSummarizeQuery


-- | Numeric chart decoders cannot plot explicitly text-valued measures. Field-
-- dependent types are still checked by the backend, as with a single measure.
validateNumericChart :: DataType -> [Section] -> Either Text [Section]
validateNumericChart requested ast
  | decoderFor requested ast == DTMetric
  , resultShape ast == TimeSeries
  , any returnsText visible =
      Left "Time-series measures must be numeric. Remove the text measure or use an unbinned table query."
  | otherwise = Right ast
  where
    aggs = concat [metrics | SummarizeCommand metrics _ <- ast]
    visible = bool (take 1 aggs) aggs (primaryAlertAggs aggs == aggs)
    returnsText = \case
      ToString{}; Strcat{} -> True
      Count{}; CountIf{}; DCount{}; P50{}; P75{}; P90{}; P95{}; P99{}; P100{}; Percentile{}; Percentiles{}; Sum{}; Avg{}; Min{}; Max{}; Median{}; Stdev{}; Range{} -> False
      Series{}; Coalesce{}; Iff{}; Case{}; Round{}; ToFloat{}; ToInt{}; Plain{}; ArithExpr{} -> False


-- | Pick the result decoder when the caller didn't. @DTMetric@ pivots on a
-- leading timestamp column, so it only fits a query binned by time; used on
-- anything else it fails with a column-type error rather than returning data.
-- The browser always sends an explicit @data_type@; API and CLI callers
-- (@monoscope chart@, @metrics query --assert@) generally don't, so infer it
-- from the query shape:
--
--   * one aggregate, no @by@        → one scalar          → 'DTFloat'
--   * several aggregates, no @by@   → one row of columns  → 'DTText'
--   * @summarize … by bin(...)@     → a timeseries        → 'DTMetric'
--   * anything else (@by <field>@,
--     or no summarize at all)       → label/value rows    → 'DTText'
--
-- A scalar request for a binned query is the one exception to the explicit
-- type rule. Stat widgets can carry the same binned KQL as a chart; decoding
-- that three-column result as one float fails before the widget can select its
-- latest value. Decode the actual series shape, then 'coerceBinnedScalar'
-- extracts the newest point for the scalar response.
decoderFor :: DataType -> [Section] -> DataType
decoderFor requested queryAST = case (requested, resultShape queryAST) of
  (DTFloat, TimeSeries) -> DTMetric
  (DTMetric, Scalar) -> DTFloat
  (DTMetric, TimeSeries) -> DTMetric
  (DTMetric, Events) -> DTText
  (DTMetric, Categories) -> DTText
  (DTMetric, Row) -> DTText
  (_, s) | s `elem` analysisShapes -> DTText
  (r, _) -> r


-- | Return the newest value when a scalar widget supplied binned KQL.
-- The metric decoder pivots rows to @[timestamp, series…]@ and sorts them by
-- timestamp ascending, so the last cell in the last row is the newest
-- aggregate value.
--
-- >>> let md = def{dataset = V.fromList [V.fromList [Just 10, Just 7], V.fromList [Just 20, Just 42]]}
-- >>> (coerceBinnedScalar DTFloat DTMetric md).dataFloat
-- Just 42.0
-- >>> (coerceBinnedScalar DTMetric DTMetric md).dataFloat
-- Nothing
coerceBinnedScalar :: DataType -> DataType -> MetricsData -> MetricsData
coerceBinnedScalar requested actual md
  | requested == DTFloat && actual == DTMetric = md{dataFloat = latestMetricValue}
  | otherwise = md
  where
    latestMetricValue = do
      guard $ not (V.null md.dataset)
      let row = V.last md.dataset
      guard $ not (V.null row)
      row V.! (V.length row - 1)


-- | Execute query with caching support for timeseries queries
queryMetricsWithCache
  :: (DB es, IOE :> es, Log :> es, Time.Time :> es, Tracing :> es)
  => AuthContext
  -> Maybe SqlSource
  -> DataType
  -> Projects.ProjectId
  -> Maybe Sources
  -> [Section]
  -> SqlQueryCfg
  -> Text
  -> UTCTime
  -> Bool
  -> Eff es MetricsData
queryMetricsWithCache authCtx dbSource respDataType pid source queryAST sqlQueryCfg originalQuery now live =
  queryMetricsWithCacheUsing executeQueryWith Nothing respDataType pid source queryAST sqlQueryCfg originalQuery now live
  where
    executeQueryWith cfg ast _ = do
      let sqlQuery = kqlChartSQL respDataType cfg ast
          tbl = display (fromMaybe SSpans source)
      withChartSpan
        tbl
        ( chartSpanAttrs tbl sqlQuery respDataType pid.toText
            <> [("monoscope.kql.query", OA.toAttribute originalQuery), ("monoscope.kql.mode", OA.toAttribute ("kql" :: Text))]
        )
        sqlQuery
        (emptyMetricsFor now fromD toD)
        (runFetchMetrics respDataType sqlQuery now fromD toD authCtx pid dbSource)
    (fromD, toD) = sqlQueryCfg.dateRange


-- | Shared cache policy for complete and streaming responses. Only successful
-- complete queries advance the cache watermark; progress is never persisted.
queryMetricsWithCacheUsing
  :: (DB es, IOE :> es, Time.Time :> es)
  => (SqlQueryCfg -> [Section] -> Maybe (MetricsData -> IO ()) -> Eff es MetricsData)
  -> Maybe (MetricsData -> IO ())
  -> DataType
  -> Projects.ProjectId
  -> Maybe Sources
  -> [Section]
  -> SqlQueryCfg
  -> Text
  -> UTCTime
  -> Bool
  -> Eff es MetricsData
queryMetricsWithCacheUsing fetch progress respDataType pid source queryAST sqlQueryCfg originalQuery now live
  | respDataType /= DTMetric = executeQueryWith sqlQueryCfg queryAST
  | resultShape queryAST /= TimeSeries = executeQueryWith sqlQueryCfg queryAST
  | otherwise = do
      let cacheKey = QC.generateCacheKey pid source queryAST sqlQueryCfg
          (fromD, toD) = sqlQueryCfg.dateRange
      -- A live range slides on every refresh. Starting it on a bucket boundary keeps
      -- its first bucket whole, so a refresh never re-reads a sub-bucket sliver. It is the
      -- picker's word, not @toD@: a @since@ window resolves its end to @now@.
      let reqFrom = (if live then QC.bucketStart cacheKey.binInterval else id) $ fromMaybe (addUTCTime (-86400) now) fromD
      let reqTo = fromMaybe now toD
      let missCfg = if live then sqlQueryCfg{dateRange = (Just reqFrom, toD)} else sqlQueryCfg
      cacheResult <- QC.lookupCache cacheKey (reqFrom, reqTo)
      case cacheResult of
        QC.CacheHit entry -> do
          recordCacheOutcome "hit"
          let trimmed = trimCached cacheKey entry.cachedData reqFrom reqTo
              fixed = QC.rewriteBinAutoToFixed cacheKey.binInterval queryAST
              refresh value lower upper endMode = do
                fresh <- fetch sqlQueryCfg{dateRange = (Just lower, Just upper), rangeEnd = endMode} fixed Nothing
                pure $ if isJust fresh.error then fresh else QC.replaceTimeseriesRange value fresh (QC.bucketStart cacheKey.binInterval lower) (case endMode of ExclusiveEnd -> upper; InclusiveEnd -> QC.nextBucketStart cacheKey.binInterval upper)
          -- Reuse complete interior buckets when zooming into cached history;
          -- only the changed boundary buckets require new computation.
          leading <-
            if reqFrom /= entry.cachedFrom && reqFrom /= QC.bucketStart cacheKey.binInterval reqFrom
              then refresh trimmed reqFrom (min reqTo $ QC.nextBucketStart cacheKey.binInterval reqFrom) (if reqTo <= QC.nextBucketStart cacheKey.binInterval reqFrom then InclusiveEnd else ExclusiveEnd)
              else pure trimmed
          result <-
            if isNothing leading.error && reqTo /= entry.cachedTo
              then refresh leading (max reqFrom $ QC.bucketStart cacheKey.binInterval reqTo) reqTo InclusiveEnd
              else pure leading
          pure $ trimCached cacheKey result reqFrom reqTo
        QC.PartialHit entry -> do
          recordCacheOutcome "partial"
          -- Re-read a trailing overlap, not just [cachedTo, reqTo]: a bin read
          -- once and never revisited freezes a bad read into the chart forever.
          let deltaFromTime = max reqFrom $ QC.bucketStart cacheKey.binInterval $ addUTCTime (negate $ fromIntegral $ QC.deltaOverlapSeconds cacheKey.binInterval) entry.cachedTo
          let deltaSqlCfg = sqlQueryCfg{dateRange = (Just deltaFromTime, Just reqTo)}
          -- Rewrite bin_auto to fixed interval for delta fetch to match cached data
          let deltaAST = QC.rewriteBinAutoToFixed cacheKey.binInterval queryAST
          liftIO $ forM_ progress $ \emit -> emit $ trimCached cacheKey entry.cachedData reqFrom reqTo
          -- A sliding window also changes its first, incomplete bucket. Re-read
          -- it rather than retaining values that have fallen outside the range.
          base <-
            if reqFrom > entry.cachedFrom && QC.bucketStart cacheKey.binInterval reqFrom /= reqFrom && QC.nextBucketStart cacheKey.binInterval reqFrom <= deltaFromTime
              then do
                let firstEnd = QC.nextBucketStart cacheKey.binInterval reqFrom
                leading <- fetch sqlQueryCfg{dateRange = (Just reqFrom, Just $ min firstEnd reqTo), rangeEnd = ExclusiveEnd} deltaAST Nothing
                pure $ if isJust leading.error then leading else QC.replaceTimeseriesRange entry.cachedData leading (QC.bucketStart cacheKey.binInterval reqFrom) firstEnd
              else pure entry.cachedData
          if isJust base.error
            then pure base
            else do
              let emitMerged value = forM_ progress $ \emit -> emit $ trimCached cacheKey (QC.mergeTimeseriesData base value) reqFrom reqTo
              deltaData <- fetch deltaSqlCfg deltaAST (Just emitMerged)
              if isJust deltaData.error
                then pure deltaData
                else do
                  let merged = QC.replaceTimeseriesRange base deltaData (QC.bucketStart cacheKey.binInterval deltaFromTime) (addUTCTime 1 reqTo)
                  let slidingWindowStart = reqFrom
                  let trimmed = QC.trimOldData slidingWindowStart merged
                  -- Only advance the watermark when the delta actually succeeded. A failed
                  -- fetch (timeout, TF planning error, dropped conn) is swallowed into an
                  -- empty MetricsData by 'withChartSpan'; advancing cached_to past it would
                  -- orphan the [cachedTo, reqTo] window forever (no later delta revisits it).
                  whenNothing_ deltaData.error
                    $ QC.updateCache cacheKey (slidingWindowStart, reqTo) trimmed originalQuery
                  let result = trimCached cacheKey trimmed reqFrom reqTo
                  refetchUnlessAdequate (slidingWindowStart <= reqFrom) trimmed result
        QC.CacheMiss -> recordCacheOutcome "miss" *> fetchAndCache missCfg cacheKey (reqFrom, reqTo)
        QC.CacheBypassed _ -> recordCacheOutcome "bypassed" *> fetchAndCache missCfg cacheKey (reqFrom, reqTo)
  where
    recordCacheOutcome outcome = Metrics.bump Metrics.dashboardQueryCacheOutcomes [("outcome", OA.toAttribute (outcome :: Text))]
    trimCached key value a b = (QC.trimToRange value (QC.bucketStart key.binInterval a) b){from = Just $ floor $ utcTimeToPOSIXSeconds a}
    fetchAndCache cfg cacheKey range = do
      result <- executeQueryWith cfg queryAST
      when (isNothing result.error) $ QC.updateCache cacheKey range result originalQuery
      pure result
    executeQueryWith cfg ast = fetch cfg ast progress
    refetchUnlessAdequate coversRange cached result
      | coversRange || not (V.null result.dataset) || V.null cached.dataset = pure result
      | otherwise = executeQueryWith sqlQueryCfg queryAST


-- | Run fetchMetricsData; rethrow on failure so the surrounding 'withSpan_'
-- marks the span 'Error' via its 'withException' handler (System/Tracing.hs).
-- The outer 'withChartSpan' catches and produces a user-visible error payload.
runFetchMetrics
  :: IOE :> es
  => DataType -> Text -> UTCTime -> Maybe UTCTime -> Maybe UTCTime -> AuthContext -> Projects.ProjectId -> Maybe SqlSource -> Eff es MetricsData
runFetchMetrics respDataType sqlQuery now fromD toD authCtx pid dbSource = liftIO do
  fetchMetricsData respDataType sqlQuery now fromD toD authCtx pid dbSource >>= either throwIO pure


-- | Six attributes every chart span carries. Each call-site appends its own
-- mode-specific (sql vs kql) extras.
chartSpanAttrs :: Text -> Text -> DataType -> Text -> [(Text, OA.Attribute)]
chartSpanAttrs tbl sqlQuery respDataType pidText =
  [ ("db.system.name", OA.toAttribute ("postgresql" :: Text))
  , ("db.operation.name", OA.toAttribute ("SELECT" :: Text))
  , ("db.collection.name", OA.toAttribute tbl)
  , ("db.query.text", OA.toAttribute sqlQuery)
  , ("monoscope.kql.data_type", OA.toAttribute (show @Text respDataType))
  , ("monoscope.project.id", OA.toAttribute pidText)
  ]


-- | Build the empty-result 'MetricsData' the catch handler returns on failure.
-- Pre-computed at the call site so 'withChartSpan' doesn't need now/fromD/toD.
emptyMetricsFor :: UTCTime -> Maybe UTCTime -> Maybe UTCTime -> MetricsData
emptyMetricsFor now fromD toD =
  def
    { from = Just $ round . utcTimeToPOSIXSeconds $ fromMaybe (addUTCTime (-86400) now) fromD
    , to = Just $ round . utcTimeToPOSIXSeconds $ fromMaybe now toD
    }


-- | Wrap a chart-data fetch with its OTEL span and turn any SQL failure into
-- an error-tagged empty 'MetricsData' so the dashboard keeps rendering. The
-- exception is rethrown through 'withSpan_' first, so the span gets
-- 'Error' status + 'exception.*' attributes from
-- @System.Tracing.withException@ before we catch it here.
withChartSpan
  :: (IOE :> es, Log :> es, Tracing :> es)
  => Text
  -> [(Text, OA.Attribute)]
  -> Text
  -> MetricsData
  -> Eff es MetricsData
  -> Eff es MetricsData
withChartSpan tbl attrs sqlQuery fallback action =
  Metrics.timed
    Metrics.dashboardQueryDuration
    [("backend", OA.toAttribute ("chart" :: Text))]
    (withSpan_ ("SELECT " <> tbl) attrs action)
    `catch` \(e :: SomePostgreSqlException) -> do
      -- sanitizeBackendError covers both Postgres ("column \"x\" does not exist") and
      -- TimeFusion's wrapped form; the raw error stays on the span + log line.
      let userMsg = Utils.sanitizeBackendError . toText $ displayException e
      -- Unlabelled on purpose — project id and the sanitised error text are both unbounded, and
      -- both are already on the span and the log line below. See 'Metrics.widgetSqlErrors'.
      Metrics.count Metrics.widgetSqlErrors 1 []
      Log.logAttention
        "widget SQL execution failed; rendering error overlay"
        (AE.object ["error" AE..= show @Text e, "sql" AE..= unwords (words sqlQuery), "error_message" AE..= userMsg])
      pure fallback{error = Just userMsg}


fetchMetricsData :: DataType -> Text -> UTCTime -> Maybe UTCTime -> Maybe UTCTime -> AuthContext -> Projects.ProjectId -> Maybe SqlSource -> IO (Either SomePostgreSqlException MetricsData)
fetchMetricsData = fetchMetricsDataWithProgress Nothing Nothing


-- | Is this failure TimeFusion's shared query pool being momentarily full,
-- rather than anything wrong with the query?
--
-- TF's query memory pool is process-wide and its sort-merge reservations are
-- unspillable, so a dashboard that fires every widget at once can exhaust it
-- and whichever widget allocates next loses (2026-09-10, Overview/Infra tab).
-- The same SQL succeeds on its own seconds later.
--
-- >>> isPoolExhaustion "Resources exhausted: Additional allocation failed for ExternalSorter[4]"
-- True
-- >>> isPoolExhaustion "Not enough memory to continue external sort. Consider increasing ..."
-- True
-- >>> isPoolExhaustion "column \"nope\" does not exist"
-- False
isPoolExhaustion :: Text -> Bool
isPoolExhaustion msg = any (`T.isInfixOf` msg) ["Resources exhausted", "Not enough memory to continue external sort"]


-- | Retry a widget query while it fails with 'isPoolExhaustion': the siblings
-- holding the pool are themselves short-lived, so waiting is the whole fix.
-- Backs off 200/400 ms with up to 100 ms of jitter (from the monotonic clock,
-- so no RNG dependency) — the widgets of one dashboard render arrive together
-- and must not retry in lockstep.
retryOnPoolExhaustion :: IO (Either SomePostgreSqlException a) -> IO (Either SomePostgreSqlException a)
retryOnPoolExhaustion act = Retry.retrying (Retry.fullJitterBackoff 200_000 <> Retry.limitRetries 2) (const $ pure . either (isPoolExhaustion . toText . displayException) (const False)) (const act)


metricsPool :: AuthContext -> Maybe SqlSource -> Pool Connection
metricsPool authCtx dbSource = bool authCtx.pool authCtx.timefusionPgPool $ usesTimefusionBackend dbSource


fetchMetricsDataWithProgress :: Maybe Text -> Maybe (MetricsData -> IO ()) -> DataType -> Text -> UTCTime -> Maybe UTCTime -> Maybe UTCTime -> AuthContext -> Projects.ProjectId -> Maybe SqlSource -> IO (Either SomePostgreSqlException MetricsData)
fetchMetricsDataWithProgress deadline progress respDataType sqlQuery now fromD toD authCtx pid dbSource =
  -- A connection that died idle, or a stream out of step with its query, fails at once; drop the
  -- idle connections and retry once. Queries still checked out and the query cache are unaffected.
  attempt >>= \case
    Left err | isChartConnectionError err -> destroyAllResources pool >> attempt
    result -> pure result
  where
    pool = metricsPool authCtx dbSource
    baseMetricsData = emptyMetricsFor now fromD toD
    -- @deadline@ marks user SQL on the shared Postgres pool: it runs read-only, so a SELECT calling
    -- setval cannot move a sequence every tenant shares, and is cut off, so one statement cannot
    -- hold a connection they share (TimeFusion takes no session settings).
    withConn :: (Connection -> IO a) -> IO a
    withConn act = withDemoSlot authCtx pid $ withResource pool \conn -> case deadline of
      Nothing -> act conn
      Just d -> withTransactionMode (TransactionMode ReadCommitted ReadOnly) conn $ execute conn "SET LOCAL statement_timeout = ?" (Only d) *> act conn
    runQ :: FromRow r => IO [r]
    runQ = withConn \conn -> let q = Query (encodeUtf8 sqlQuery) in pgSpan conn q (query_ conn q)
    attempt = retryOnPoolExhaustion $ try @SomePostgreSqlException $ checkpoint (toAnnotation (respDataType, sqlQuery)) $ E.handleJust libpqConnectionLoss E.throwIO $ case respDataType of
      DTFloat -> do
        chartData <- runQ :: IO [Only (Maybe ChartNumber)]
        pure
          baseMetricsData
            { dataFloat = coerce (listToMaybe chartData >>= fromOnly)
            , rowsCount = 1
            }
      DTMetric -> do
        -- Rows arrive as 'BucketEpoch' so a hand-written bucket column may be a timestamptz;
        -- coerce back to the epoch Int the pivot works in.
        -- A NULL aggregate (a bucket with no non-null input, e.g. sum over spans without that
        -- attribute) is a gap in the series, not a reason to fail the widget.
        let metrics :: V.Vector (BucketEpoch, Text, Maybe ChartNumber) -> MetricsData
            metrics (coerce . V.mapMaybe (\(t, k, v) -> (t,k,) <$> v) -> rows) =
              let (hdrs, groupedData, rowsCount, rpm, stats) = pivot' rows
               in baseMetricsData{dataset = groupedData, headers = V.cons "timestamp" hdrs, rowsCount, rowsPerMin = Just rpm, stats = Just stats}
        -- Always streamed, so an abandoned read cancels its SQL; @progress@ only reports.
        rowsRef <- newIORef []
        lastEmit <- newIORef 0
        withConn \conn -> streamQuery_ conn (Query $ encodeUtf8 sqlQuery) \row -> do
          modifyIORef' rowsRef (row :)
          forM_ progress \emit -> do
            tick <- getMonotonicTimeNSec
            previous <- readIORef lastEmit
            when (previous == 0 || tick - previous >= 100000000) do
              readIORef rowsRef >>= emit . metrics . V.fromList . reverse
              writeIORef lastEmit tick
        metrics . V.fromList . reverse <$> readIORef rowsRef
      DTText -> do
        -- Decoded through 'AnyText', not 'Text': a raw-SQL widget selects whatever its author
        -- wrote, and demanding `text` for every column failed the *whole* widget on one
        -- uncast value. Explicitly annotated because 'runQ' is polymorphic in the row type.
        rows <- runQ :: IO [V.Vector AnyText]
        let chartData = coerce (V.fromList rows) :: V.Vector (V.Vector Text)
        pure baseMetricsData{dataText = chartData, rowsCount = fromIntegral $ V.length chartData}
      DTJson -> do
        chartData <- V.fromList . map (V.map (fromMaybe AE.Null)) <$> (runQ :: IO [V.Vector (Maybe AE.Value)])
        pure baseMetricsData{dataJSON = chartData, rowsCount = fromIntegral $ V.length chartData}


-- | Any column, as the text Postgres already sent for it.
--
-- The @DTText@ path feeds tables, trace tables and stat labels — every consumer only ever
-- prints these. Decoding them as 'Text' meant @FromField Text@ rejected any other column
-- type, so a single uncast column failed the entire widget with
-- @Incompatible {errSQLType = "int4", errHaskellType = "Text"}@ and the user got an error
-- overlay instead of their data. Widget SQL is author-written, so requiring a @::text@ cast
-- on every column was a trap rather than a contract.
--
-- Sound because postgresql-simple requests results in **text format**: the bytes handed to
-- 'fromField' are already the rendering @::text@ would have produced. Decoded leniently —
-- a decode error here would just trade one whole-widget failure for another — and NULL
-- becomes @""@, which previously threw 'UnexpectedNull' and killed the widget too.
newtype AnyText = AnyText Text


instance FromField AnyText where
  fromField _ = pure . AnyText . maybe "" (decodeUtf8With lenientDecode)


-- | The metric decoder's leading bucket column, as epoch seconds.
--
-- 'pivot'' plots against a number, and the KQL builder always emits one
-- (@extract(epoch from …)::integer@). Widget SQL is author-written, though, and the obvious
-- way to bucket by hand is @time_bucket('1m', timestamp) AS timestamp@ — a timestamptz, which
-- failed the whole widget with
-- @Incompatible {errSQLType = "timestamptz", errSQLField = "timestamp", errHaskellType = "Int"}@
-- instead of drawing the series. Same reasoning as 'AnyText': a cast the author cannot see
-- demanded of them is a trap, not a contract.
--
-- Deliberately only these two shapes. A first column that is neither a number nor a timestamp
-- still fails, because there is nothing to plot a series against.
newtype BucketEpoch = BucketEpoch Int


instance FromField BucketEpoch where
  fromField f v
    | typeOid f == typoid timestamptz = BucketEpoch . round . utcTimeToPOSIXSeconds <$> fromField f v
    | otherwise = BucketEpoch <$> fromField f v


newtype ChartNumber = ChartNumber Double


instance FromField ChartNumber where
  fromField f v
    | typeOid f == typoid numeric = ChartNumber . realToFrac <$> fromField @Scientific f v
    | otherwise = ChartNumber <$> fromField f v


-- | Convert timestamps in MetricsData from seconds to milliseconds for ECharts
convertTimestampsToMs :: MetricsData -> MetricsData
convertTimestampsToMs md = md{dataset = V.map convertRow md.dataset, from = (* 1000) <$> md.from, to = (* 1000) <$> md.to, rowsPerMin = rate}
  where
    -- Normalize at the shared wire boundary: cache/chunk helpers may count
    -- aggregate cells, but the displayed rate represents their total value over
    -- the requested interval, including empty time before/after occupied bins.
    rate = md.rowsPerMin *> liftA2 (\start end -> if end > start then md.rowsCount * 60 / fromIntegral (end - start) else 0) md.from md.to
    convertRow row = case V.uncons row of
      Just (Just ts, rest) -> V.cons (Just $ ts * 1000) rest
      _ -> row


-- | libpq reports a connection lost mid-stream as a bare 'IOException' located at @libpq@, which
-- slipped past 'try' as a 500 on every TimeFusion deploy (27/day). As an SQLSTATE-less 'SqlError'
-- it takes the reconnect-and-retry path, and otherwise renders as a widget error.
--
-- >>> import System.IO.Error (ioeSetLocation, userError)
-- >>> sqlState <$> libpqConnectionLoss (ioeSetLocation (userError "failed (server closed the connection unexpectedly)") "libpq")
-- Just ""
-- >>> sqlState <$> libpqConnectionLoss (userError "libpq: elsewhere")
-- Nothing
libpqConnectionLoss :: E.IOException -> Maybe SqlError
libpqConnectionLoss e = SqlError "" PQ.FatalError (encodeUtf8 $ displayException e) "" "" <$ guard (ioeGetLocation e == "libpq")


-- Only generated SELECTs use this retry classification. Empty SQLSTATE is
-- libpq's connection-loss result; server planning and conversion errors retain
-- their own types/codes and are not retried.
isChartConnectionError :: SomePostgreSqlException -> Bool
isChartConnectionError err = case fromException @SqlError (toException err) of
  Just failure -> BS.null failure.sqlState || "08" `BS.isPrefixOf` failure.sqlState || failure.sqlState `elem` ["57P01", "57P02", "57P03"]
  Nothing -> isJust $ fromException @StreamDesynced (toException err)


-- | A streamed row wider than its decoder: the connection is out of step with the query it was
-- sent (seen on dev, cause unproven), so the read is retried on a fresh one. It names what arrived.
data StreamDesynced = StreamDesynced {expected :: Int, columns :: [Text]}
  deriving stock (Eq, Show)


instance Exception StreamDesynced where
  toException = PGI.postgresqlExceptionToException
  fromException = PGI.postgresqlExceptionFromException


-- | Receive one libpq result at a time, keeping the existing typed row decoders.
-- The caller owns the connection exclusively for the duration of the stream.
-- On abandonment, cancel the server query and let withResource discard the connection.
streamQuery_ :: FromRow row => Connection -> Query -> (row -> IO ()) -> IO ()
streamQuery_ conn q@(Query sql) emit = pgSpan conn q $ run `E.onException` cancel
  where
    cancel = PGI.withConnection conn \handle -> do
      token <- PQ.getCancel handle
      forM_ token PQ.cancel
    run = do
      PGI.withConnection conn \handle -> do
        sent <- PQ.sendQuery handle sql
        unless sent $ PGI.throwLibPQError handle "Could not send chart query"
        enabled <- PQ.setSingleRowMode handle
        unless enabled $ PGI.throwLibPQError handle "Could not enable streaming results"
      loop
    next = PGI.withConnection conn await
    await handle = do
      consumed <- PQ.consumeInput handle
      unless consumed $ PGI.throwLibPQError handle "Could not read chart results"
      busy <- PQ.isBusy handle
      if busy
        then do
          fd <- PQ.socket handle >>= maybe (PGI.throwLibPQError handle "Chart connection closed") pure
          threadWaitRead fd
          await handle
        else PQ.getResult handle
    loop =
      next >>= \case
        Nothing -> pass
        Just result -> do
          status <- PQ.resultStatus result
          case status of
            PQ.SingleTuple -> do
              columns <- PQ.nfields result
              decoded <- PGI.runConversion (runStateT (runReaderT (PGI.unRP fromRow) (PGI.Row 0 result)) 0) conn
              case decoded of
                Ok (value, consumed) | consumed == columns -> emit value
                Ok (_, PQ.Col consumed) -> throwIO . StreamDesynced (fromIntegral consumed) . map (maybe "?" decodeUtf8) =<< traverse (PQ.fname result) [0 .. columns - 1]
                Errors [] -> throwIO $ ConversionFailed "" Nothing "" "" "Chart row decoder failed without an error"
                Errors [err] -> throwIO err
                Errors errors -> throwIO $ PGI.SomePostgreSqlException $ ManyErrors errors
            PQ.TuplesOk -> pass
            _ -> PGI.throwResultError "chart stream" result status
          loop


-- | A separate framed endpoint preserves the existing complete JSON contract.
-- Only IO values escape the handler. The producer exists only while the response
-- is consumed, and the bounded queue propagates browser backpressure to libpq.
queryMetricsStream :: (Effectful.Reader.Static.Reader AuthContext :> es, Error ServerError :> es, Time.Time :> es) => M SqlSource -> M DataType -> M Projects.ProjectId -> M Text -> M Text -> M Text -> M Text -> M Text -> M Text -> M BinDensity -> [(Text, Maybe Text)] -> Eff es (Servant.Headers '[Servant.Header "Cache-Control" Text, Servant.Header "X-Accel-Buffering" Text] (Servant.SourceIO AE.Value))
queryMetricsStream dbSource dataTypeM pidM queryM querySQLM sinceM fromM toM sourceM densityM allParams = do
  authCtx <- Effectful.Reader.Static.ask @AuthContext
  now <- Time.currentTime
  pid <- requireProject pidM
  let requested = maybeToMonoid dataTypeM
      ChartQuery{config = cfg@SqlQueryCfg{dateRange = (fromD, toD), source}, ..} = prepareChartQuery requested pid now (Components.TimePicker sinceM fromM toM) sourceM densityM queryM querySQLM allParams
      run emit =
        resolveCohorts authCtx pid now parsed >>= \case
          Left message -> pure $ Left message
          Right ast -> do
            let actual = if isJust sql then requested else decoderFor requested ast
                convert = nameCategories cfg ast . convertTimestampsToMs . coerceBinnedScalar requested actual
            let fetch cfg' ast' progress = do
                  let (start, end) = cfg'.dateRange
                      key = QC.generateCacheKey pid source ast' cfg'
                      fixed = QC.rewriteBinAutoToFixed key.binInterval ast'
                      readMetrics callback statement lower upper = liftIO $ fetchMetricsDataWithProgress Nothing callback actual statement now lower upper authCtx pid dbSource
                      runChunk chunkCfg = do
                        let (chunkFrom, chunkTo) = chunkCfg.dateRange
                        result <- readMetrics Nothing (kqlChartSQL actual chunkCfg fixed) chunkFrom chunkTo
                        either throwIO pure result
                  case (actual, chunkableChart ast', start, end) of
                    (DTMetric, True, Just a, Just b) | QC.chunkIntervalSupported key.binInterval && b > addUTCTime 86400 a -> do
                      result <-
                        foldM
                          ( \acc (lower, upper, endMode) -> do
                              chunk <- runChunk cfg'{dateRange = (Just lower, Just upper), rangeEnd = endMode}
                              let merged = (QC.mergeTimeseriesData acc chunk){from = acc.from, to = acc.to}
                              liftIO $ forM_ progress ($ merged)
                              pure merged
                          )
                          (emptyMetricsFor now start end)
                          (QC.chartChunks key.binInterval (a, b))
                      pure result{from = floor . utcTimeToPOSIXSeconds <$> Just a, to = floor . utcTimeToPOSIXSeconds <$> Just b}
                    -- One aggregate query sends its rows in one burst once grouping finishes; framing
                    -- that burst as partials only redraws the chart. The chunked path has real progress.
                    _ -> do
                      result <- readMetrics Nothing (kqlChartSQL actual cfg' ast') start end
                      either throwIO pure result
            result <- tryAny $ case sql of
              Just template ->
                runEff
                  $ runHasqlPool authCtx.hasqlPool
                  $ runRawQuery authCtx dbSource actual cfg ast query template mapping liveRange (Just $ emit . convert)
              Nothing ->
                runEff
                  $ Time.runTime
                  $ runHasqlPool authCtx.hasqlPool
                  $ queryMetricsWithCacheUsing fetch (Just $ emit . convert) actual pid source ast cfg query now liveRange
            pure $ first (Utils.sanitizeBackendError . toText . displayException) $ convert <$> result
      frame kind value = AE.object ["type" AE..= (kind :: Text), "data" AE..= value]
      body = SourceT \consume -> do
        queue <- STM.newTBQueueIO 2
        latest <- STM.newTVarIO $ frame "partial" $ convertTimestampsToMs $ emptyMetricsFor now fromD toD
        let write item = STM.atomically do
              forM_ item $ STM.writeTVar latest
              STM.writeTBQueue queue item
            producer = do
              result <- run (write . Just . frame "partial") `E.catch` \(e :: E.IOException) -> pure (Left $ Utils.sanitizeBackendError $ toText $ displayException e)
              write $ Just $ case result of
                Left message -> AE.object ["type" AE..= ("error" :: Text), "error" AE..= message]
                Right value -> frame "complete" value
              write Nothing
            step = Effect do
              -- Keep slow queries active through proxies and notice disconnected
              -- readers promptly, so their scoped producer cancels the SQL.
              elapsed <- STM.registerDelay 5000000
              item <-
                STM.atomically
                  $ (Left <$> STM.readTBQueue queue)
                  `STM.orElse` do
                    STM.readTVar elapsed >>= STM.check
                    Right <$> STM.readTVar latest
              pure $ case item of
                Left Nothing -> Stop
                Left (Just value) -> Yield value step
                Right value -> Yield value step
        withAsync producer \worker -> do
          -- A producer failure must wake a waiting consumer rather than hang.
          UnliftIO.Async.link worker
          consume step
  pure $ Servant.addHeader "no-store, no-transform" $ Servant.addHeader "no" body


-- | Splitting is valid only when each output group belongs to one timestamp
-- bucket. Global sorts, limits, computed time keys and post-aggregate operations
-- retain the single-query path.
chunkableChart :: [Section] -> Bool
chunkableChart sections = case reverse sections of
  SummarizeCommand _ (Just (SummarizeByClause items)) : preceding ->
    length [() | ByBinFunc _ <- items]
      == 1
      && any
        ( \case
            ByBinFunc (BinAuto (Subject "timestamp" _ [])) -> True
            ByBinFunc (Bin (Subject "timestamp" _ []) _) -> True
            _ -> False
        )
        items
      && rowFiltersOnly preceding
  _ -> False


-- | NewlineFraming separates each JSON message on the wire.
data ChartStream
  deriving (Servant.Accept) via Mime "application/x-ndjson"


instance Servant.MimeRender ChartStream AE.Value where
  mimeRender _ = AE.encode
