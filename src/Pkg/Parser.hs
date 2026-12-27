-- Parser implemented with help and code from: https://markkarpov.com/tutorial/megaparsec.html
module Pkg.Parser (queryASTToComponents, parseQueryToComponents, getProcessedColumns, fixedUTCTime, parseQuery, sectionsToComponents, defSqlQueryCfg, defPid, PageDirection (..), PageCursor (..), ScopedQuery (..), mkScopedQuery, applyScopedQuery, applyScopedKqlContext, SqlQueryCfg (..), RangeEnd (..), QueryComponents (..), buildDateRange, buildGroupBy, buildOrderBy, buildLimit, buildWhereCondition, buildEnvFilter, buildServiceFilter, scopedWhere, listToColNames, colsNoAsClause, defaultSelectSqlQuery, pSource, parseQueryToAST, ToQueryText (..), calculateAutoBinWidth, autoBinWidth, BinDensity (..), binDensityFor, replacePlaceholders, TemplateLang (..), fillQueryTemplate, SqlTok (..), blank, tokenizeSql, browserKql, requestKql, kqlConstants, isBrowserRecord, variablePresets, variablePresetsKQL, templateBindings, constantToSQLList, constantToKQLList, defaultQueryLimit, intervalSeconds, AudienceFilters (..), audienceFilters, pickedVar, audienceKql, ResultShape (..), resultShape, analysisShapes) where

import Control.Error (hush)
import Data.Aeson qualified as AE
import Data.Char (isAlpha, isAlphaNum, isSpace)
import Data.Default (Default (def))
import Data.List (lookup)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Unsafe qualified as TU
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (NominalDiffTime, UTCTime (..), addUTCTime, diffUTCTime, secondsToDiffTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import GHC.Records (HasField (getField))
import Models.Ids qualified as Projects
import Pkg.Deriving (WrappedEnumSC (..))
import Pkg.Duration qualified as Duration
import Pkg.GenAI qualified as GenAI
import Pkg.Parser.Eval (evalExpr, filterExpr, resolveIn)
import Pkg.Parser.Expr
import Pkg.Parser.Stats
import PyF (fmt)
import Relude
import Relude.Extra.Foldable1 (minimumOn1)
import Text.Megaparsec (parse)
import Utils (formatUTC)
import Web.HttpApiData (FromHttpApiData (..), ToHttpApiData (..))


data QueryComponents = QueryComponents
  { whereClause :: Maybe Text
  , havingClause :: Maybe Text -- Post-summarize filter; aggregate aliases resolved to their expressions
  , groupByClause :: [Text]
  , fromTable :: Maybe Text
  , select :: [Text] -- project: replaces default columns
  , extendSelect :: [Text] -- extend: appends to default columns
  , aggregations :: [Text] -- Summarize aggregations (separate from extended columns in select)
  , alertAggregations :: [Text] -- Primary alert expressions (no aliases), dropping post-summarize extend helpers
  , chartAggregations :: [Text] -- Series a binned chart plots: 'primaryAlertAggs' with aliases
  , finalColumns :: [Text]
  , finalSqlQuery :: Text
  , hasCountOver :: Bool -- True if finalSqlQuery includes count(*) OVER() as last column
  , finalAlertQuery :: Maybe Text
  , finalSummarizeQuery :: Maybe Text -- For summarize query commands
  , sortFields :: Maybe [SortField] -- Fields to sort by
  , takeLimit :: Maybe Int -- Limit number of results
  , percentilesInfo :: Maybe (Text, [Double]) -- (field expr SQL, percentile values) extracted from AST
  , extendedColumns :: [(Text, Text)] -- Extended column mappings (alias -> full SQL expression without AS)
  , seriesAggs :: [(SeriesFn, Subject)] -- rate/increase/last leaves; non-empty reads through 'seriesSourceSQL'
  , seriesBinned :: Bool -- the summarize is series aggregations alone, so a binned chart may read 'seriesBinsSQL'
  , analysis :: Maybe Analysis
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default)


-- | One source of truth for the timestamp column across every builder below.
timestampCol :: Text
timestampCol = "timestamp"


timeBucketExpr :: Text -> Text
timeBucketExpr interval = "time_bucket('" <> interval <> "', " <> timestampCol <> ")"


-- | Build date range SQL clause from config
buildDateRange :: SqlQueryCfg -> Text
buildDateRange cfg =
  let fmtTime = toText . iso8601Show
      between a b = timestampCol <> " BETWEEN '" <> fmtTime a <> "' AND '" <> fmtTime b <> "'"
      range a b = case cfg.rangeEnd of
        InclusiveEnd -> between a b
        ExclusiveEnd -> timestampCol <> " >= '" <> fmtTime a <> "' AND " <> timestampCol <> " < '" <> fmtTime b <> "'"
   in case (cfg.dateRange, cfg.cursorM) of
        ((Just a, _), Just (PageCursor PageOlder cursor)) -> between a cursor
        ((Nothing, _), Just (PageCursor PageOlder cursor)) -> timestampCol <> " <= '" <> fmtTime cursor <> "'"
        ((_, Just b), Just (PageCursor PageNewer cursor)) -> between cursor b
        ((_, Nothing), Just (PageCursor PageNewer cursor)) -> timestampCol <> " >= '" <> fmtTime cursor <> "'"
        ((Just a, Just b), Nothing) -> range a b
        ((Just a, Nothing), Nothing) -> timestampCol <> " >= '" <> fmtTime a <> "'"
        ((Nothing, Just b), Nothing) -> timestampCol <> " <= '" <> fmtTime b <> "'"
        ((Nothing, Nothing), Nothing) -> ""


-- | Build GROUP BY clause with resolved extended columns
buildGroupBy :: [(Text, Text)] -> [Text] -> Text
buildGroupBy extCols cols
  | null cols = ""
  | otherwise = " GROUP BY " <> T.intercalate "," (map (resolveExtendedColumn $ Map.fromList extCols) cols)


-- | Alias → expression for every aggregation, e.g. @count_ → count(*)::float@.
-- Needed wherever an aggregate is projected as something other than its raw
-- expression: @ORDER BY count_@ would then sort the projected form (text, in
-- the categorical branch) instead of the number.
aggregationAliases :: QueryComponents -> Map.Map Text Text
aggregationAliases qc = Map.fromList [(alias, expr) | agg <- qc.aggregations, (expr, Just alias) <- [splitTrailingAlias agg]]


-- | Build ORDER BY clause with fallback logic. Every alias resolves to its expression:
-- the rows are projected through @jsonb_build_array@, which drops the @AS@ names.
buildOrderBy :: QueryComponents -> Text
buildOrderBy qc = case qc.sortFields of
  Just fields -> "ORDER BY " <> T.intercalate ", " (map (displaySortFieldWith aliases) fields)
  Nothing -> case qc.finalSummarizeQuery of
    Just binInterval -> bucketOrder binInterval
    Nothing
      | any (T.isInfixOf "time_bucket") qc.select -> bucketOrder defaultBinSize
      | otherwise -> "ORDER BY " <> fromMaybe timestampCol (listToMaybe qc.groupByClause) <> " desc"
  where
    bucketOrder interval = "ORDER BY " <> timeBucketExpr interval <> " desc"
    aliases = Map.fromList (qc.extendedColumns <> [(a, e) | c <- qc.select <> qc.aggregations, (e, Just a) <- [splitTrailingAlias c]])


defaultQueryLimit :: Int
defaultQueryLimit = 500


-- | Build LIMIT clause with defaults
buildLimit :: QueryComponents -> Text
buildLimit qc = case (qc.takeLimit, qc.finalSummarizeQuery) of
  (Just limit, _) -> "limit " <> show limit
  (Nothing, Just _) -> "" -- No limit for summarize queries
  (Nothing, Nothing) -> "limit " <> show defaultQueryLimit


-- | @HAVING@ for a post-summarize filter, with aggregation aliases replaced by
-- the expressions they name: SQL has no @HAVING count_ > 1@, only
-- @HAVING count(*)::float > 1@. Empty when the query has no such filter, which
-- is every query that never summarized.
--
-- >>> buildHaving def{havingClause = Just "count_ > 1", aggregations = ["count(*)::float AS count_"]}
-- "HAVING ((count(*)::float) > 1)"
-- >>> buildHaving def{havingClause = Just "n > 1 or kind = 'n'", aggregations = ["count(n)::float AS n", "sum(x) AS x"]}
-- "HAVING ((count(n)::float) > 1 or kind = 'n')"
-- >>> buildHaving def
-- ""
buildHaving :: QueryComponents -> Text
buildHaving qc = case qc.havingClause of
  Nothing -> ""
  Just cond -> "HAVING (" <> foldMap (\ts -> bool resolveWords id (isLit $ head ts) $ foldMap rawSql ts) (NE.groupWith isLit $ tokenizeSql cond) <> ")"
  where
    isLit = \case SqlLit{} -> True; (SqlName{}; SqlOther{}; SqlComment{}) -> False
    resolveWords = T.concat . map (\w -> maybe w (\expr -> "(" <> expr <> ")") $ Map.lookup w aliases) . T.groupBy ((==) `on` \c -> isAlphaNum c || c == '_')
    aliases = aggregationAliases qc


buildWhereCondition :: Maybe Text -> Text
buildWhereCondition = maybe "TRUE" \w -> if T.null w then "TRUE" else "(" <> w <> ")"


-- | The environment predicate, or @""@ when no environment is selected.
--
-- A column predicate rather than an injection into the user's KQL: the query box must keep
-- showing what the user typed, and this has to apply to the summarize and alert shapes too.
-- Rows predating the promoted column carry NULL here, so a selection genuinely excludes
-- them — which is why the picker treats "all environments" as the default rather than
-- picking one for the user.
--
-- >>> buildEnvFilter (defSqlQueryCfg defPid fixedUTCTime Nothing Nothing)
-- ""
--
-- >>> buildEnvFilter $ applyScopedQuery (mkScopedQuery defPid (Nothing, Nothing) (Just "prod") Nothing) (defSqlQueryCfg defPid fixedUTCTime Nothing Nothing)
-- "resource___deployment___environment___name = 'prod'"
--
-- Values reach this from a cookie and a query param, so they are escaped, not trusted:
--
-- >>> buildEnvFilter $ applyScopedQuery (mkScopedQuery defPid (Nothing, Nothing) (Just "o'brien") Nothing) (defSqlQueryCfg defPid fixedUTCTime Nothing Nothing)
-- "resource___deployment___environment___name = 'o''brien'"
buildEnvFilter :: SqlQueryCfg -> Text
buildEnvFilter cfg = maybe "" (\e -> "resource___deployment___environment___name = " <> sqlStringLit e) cfg.environment


-- | Saved monitors may need a service boundary too. Keep it outside customer KQL,
-- just like the environment predicate, so every generated query shape is scoped.
buildServiceFilter :: SqlQueryCfg -> Text
buildServiceFilter cfg = maybe "" (\s -> "resource___service___name = " <> sqlStringLit s) cfg.service


-- | Assemble the project, time, environment, service and KQL WHERE predicate.
scopedWhere :: SqlQueryCfg -> Text -> Text -> Text
scopedWhere cfg dateClause whereCondition =
  T.intercalate " and "
    $ filter
      (not . T.null)
      [ "project_id='" <> cfg.pid.toText <> "'"
      , dateClause
      , buildEnvFilter cfg
      , buildServiceFilter cfg
      , "(" <> whereCondition <> ")"
      ]


sectionsToComponents :: SqlQueryCfg -> [Section] -> QueryComponents
sectionsToComponents sqlCfg = foldl' (applySectionToComponent sqlCfg) def


-- | Resolve a column name to its full expression when it's an extended column.
resolveExtendedColumn :: Map.Map Text Text -> Text -> Text
resolveExtendedColumn extColsMap colName = Map.findWithDefault colName colName extColsMap


applySectionToComponent :: SqlQueryCfg -> QueryComponents -> Section -> QueryComponents
applySectionToComponent sqlCfg qc = \case
  Search expr -> qc{whereClause = conj qc.whereClause expr}
  WhereClause expr -> qc{whereClause = conj qc.whereClause expr}
  HavingClause expr -> qc{havingClause = conj qc.havingClause expr}
  Source source -> qc{fromTable = Just $ display source}
  sec@(SummarizeCommand aggs byClauseM) ->
    applySummarizeByClauseToQC
      sqlCfg
      byClauseM
      qc
        { aggregations = qc.aggregations <> map display aggs
        , alertAggregations = qc.alertAggregations <> map (aggForAlert sqlCfg.alertBelow) (primaryAlertAggs aggs)
        , chartAggregations = qc.chartAggregations <> map display (primaryAlertAggs aggs)
        , percentilesInfo = extractPercentilesInfo [sec]
        , seriesAggs = qc.seriesAggs <> concatMap seriesLeaves aggs
        , seriesBinned = all seriesBinnable aggs
        }
  -- extend adds computed columns (appends to defaults) AND tracks mappings for GROUP BY resolution
  ExtendCommand cols ->
    qc
      { extendedColumns = qc.extendedColumns <> [(name, fst $ splitTrailingAlias $ display expr) | (name, expr) <- cols]
      , extendSelect = qc.extendSelect <> map (display . snd) cols
      }
  -- project replaces select with only the specified columns
  ProjectCommand cols -> qc{select = map (display . snd) cols}
  SortCommand sortFields -> qc{sortFields = Just sortFields}
  TakeCommand limit -> qc{takeLimit = Just limit}
  Analyze a -> qc{analysis = Just a}
  where
    conj clause expr = let new = display (resolveWildcardTimes sqlCfg.currentTime expr) in Just $ maybe new (<> " AND " <> new) clause


-- | Apply summarize by clause to query components
applySummarizeByClauseToQC :: SqlQueryCfg -> Maybe SummarizeByClause -> QueryComponents -> QueryComponents
applySummarizeByClauseToQC _ Nothing qc = qc
applySummarizeByClauseToQC sqlCfg (Just (SummarizeByClause items)) qc =
  qc
    { finalSummarizeQuery =
        listToMaybe [b | ByBinFunc b <- items] <&> \case
          -- Unreachable default: validateTimespans rejects unrenderable widths.
          Bin _ interval -> fromMaybe defaultBinWidth (kqlTimespanToTimeBucket interval)
          BinAuto _ -> autoBinWidth sqlCfg
    , groupByClause = qc.groupByClause <> [display item | item <- items, not (isBinFunc item)]
    }
  where
    isBinFunc = \case
      ByBinFunc _ -> True
      BySubject _; ByScalarFunc _ -> False


-- | Display a sort field for SQL generation, resolving aggregation aliases to
-- the expressions they stand for.
displaySortFieldWith :: Map.Map Text Text -> SortField -> Text
displaySortFieldWith aliases (SortField field dirM) =
  resolveExtendedColumn aliases (display field) <> maybe "" ((" " <>) . display) dirM


----------------------------------------------------------------------------------

data PageDirection = PageOlder | PageNewer
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (FromHttpApiData, ToHttpApiData) via WrappedEnumSC 'Nothing "Page" PageDirection


data PageCursor = PageCursor PageDirection UTCTime
  deriving stock (Eq, Generic, Show)


data RangeEnd = InclusiveEnd | ExclusiveEnd
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Default) -- first constructor = InclusiveEnd


-- | The context an operator carries while investigating. It is deliberately independent
-- of the customer KQL: callers apply it at query construction, which prevents a shared
-- URL or drill-down from silently widening the project, time, environment, or service.
-- A trace id is evidence selection rather than a global predicate, but travels with the
-- same value so a trace hand-off can stay exact.
data ScopedQuery = ScopedQuery
  { projectId :: Projects.ProjectId
  , timeRange :: (Maybe UTCTime, Maybe UTCTime)
  , environment :: Maybe Text
  , service :: Maybe Text
  , traceId :: Maybe Text
  }
  deriving stock (Eq, Generic, Show)


mkScopedQuery :: Projects.ProjectId -> (Maybe UTCTime, Maybe UTCTime) -> Maybe Text -> Maybe Text -> ScopedQuery
mkScopedQuery projectId timeRange environment service = ScopedQuery{projectId, timeRange, environment, service, traceId = Nothing}


data SqlQueryCfg = SqlQueryCfg
  { pid :: Projects.ProjectId
  , binDensity :: BinDensity
  , dateRange :: (Maybe UTCTime, Maybe UTCTime)
  , rangeEnd :: RangeEnd
  , cursorM :: Maybe PageCursor
  , projectedColsByUser :: [Text] -- cols selected explicitly by user
  , currentTime :: UTCTime
  , defaultSelect :: [Text]
  , source :: Maybe Sources
  , targetSpansM :: Maybe Text
  , -- Time window (minutes) the alert query should look back over.
    -- Monitors pass max(60, 2 * checkIntervalMins) so buckets aren't missed.
    alertLookbackMins :: Int
  , -- A "below" monitor: the reading is the lowest measure and the lowest group, not the highest.
    alertBelow :: Bool
  , -- The app-wide environment selection (prod/staging/…). Applied as a column predicate on
    -- every generated query rather than spliced into the user's KQL, so the query box keeps
    -- showing what the user typed. 'Nothing' is every environment.
    environment :: Maybe Text
  , -- Optional service scope, applied by the compiler rather than pasted into KQL.
    service :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default)


-- | Apply the shared investigation boundary to a compiler configuration. Keep the
-- remaining configuration (source, cursor, visualization, and alert lookback) owned by
-- the surface that knows it.
--
-- >>> let scope = ScopedQuery defPid (Nothing, Nothing) (Just "production") (Just "checkout") (Just "trace-1")
-- >>> let cfg = applyScopedQuery scope (defSqlQueryCfg defPid fixedUTCTime Nothing Nothing)
-- >>> (cfg.environment, cfg.service, scope.traceId)
-- (Just "production",Just "checkout",Just "trace-1")
applyScopedQuery :: ScopedQuery -> SqlQueryCfg -> SqlQueryCfg
applyScopedQuery scope cfg =
  cfg
    { pid = scope.projectId
    , dateRange = scope.timeRange
    , environment = scope.environment
    , service = scope.service
    }


-- | Add the scope predicates that belong in a user-visible KQL hand-off. Time is
-- transported as URL parameters, and trace selection stays caller-owned: it is
-- evidence, not a predicate that should accidentally constrain unrelated views.
--
-- >>> let scope = ScopedQuery defPid (Nothing, Nothing) (Just "production") (Just "checkout") (Just "trace-1")
-- >>> applyScopedKqlContext scope "kind==\"log\" | summarize count()"
-- "kind==\"log\" AND service==\"checkout\" AND resource.deployment.environment.name==\"production\" | summarize count()"
-- >>> applyScopedKqlContext scope "message==\"a|b\" | summarize count()"
-- "message==\"a|b\" AND service==\"checkout\" AND resource.deployment.environment.name==\"production\" | summarize count()"
-- >>> applyScopedKqlContext scope "| summarize count()"
-- "service==\"checkout\" AND resource.deployment.environment.name==\"production\" | summarize count()"
applyScopedKqlContext :: ScopedQuery -> Text -> Text
applyScopedKqlContext scope query =
  case predicates of
    [] -> query
    _ ->
      let context = T.intercalate " AND " predicates
          (beforePipe, pipeline) = splitKqlPipeline query
          scopedBeforePipe
            | T.null $ T.strip beforePipe = context
            | otherwise = T.stripEnd beforePipe <> " AND " <> context
       in scopedBeforePipe <> if T.null pipeline then "" else " " <> pipeline
  where
    nonBlank = mfilter (not . T.null . T.strip)
    predicates =
      catMaybes
        [ ("service==" <>) . kqlQuoted <$> nonBlank scope.service
        , ("resource.deployment.environment.name==" <>) . kqlQuoted <$> nonBlank scope.environment
        ]
    -- Split on the first pipeline operator, not a pipe within a quoted KQL value.
    splitKqlPipeline = go False False [] . toString
    go _ _ seen [] = (toText $ reverse seen, "")
    go quoted escaped seen remaining@(c : rest)
      | escaped = go quoted False (c : seen) rest
      | quoted && c == '\\' = go quoted True (c : seen) rest
      | c == '"' = go (not quoted) False (c : seen) rest
      | c == '|' && not quoted = (toText $ reverse seen, toText remaining)
      | otherwise = go quoted False (c : seen) rest


normalizeKeyPath :: Text -> Text
normalizeKeyPath txt = T.toLower $ T.replace "]" "❳" $ T.replace "[" "❲" $ T.replace "." "•" txt


-- | Build the SELECT column list from the default columns plus any user-requested
-- extra columns. A requested column is skipped when the parser resolves it to a SQL
-- expression already in @defaultSelect@ (e.g. @resource.service.name@ and the default
-- @resource___service___name as service@ are the same column) — otherwise it would be
-- fetched twice and rendered as a duplicate column.
--
-- >>> length $ snd $ getProcessedColumns ["service"] ["resource___service___name as service"]
-- 1
-- >>> length $ snd $ getProcessedColumns ["attributes.http.request.method"] ["id"]
-- 2
-- >>> snd $ getProcessedColumns ["name"] ["name as span_name","duration"]
-- ["name as name","name as span_name","duration"]
getProcessedColumns :: [Text] -> [Text] -> (Text, [Text])
getProcessedColumns cols defaultSelect = (T.intercalate "," $ colsNoAsClause selectedCols, selectedCols)
  where
    defaultAliases = listToColNames defaultSelect
    prs =
      cols & mapMaybe \col -> do
        subJ@(Subject entire _ _) <- hush (parse pSubject "" col)
        let alias = normalizeKeyPath entire
        -- Dedup by output alias, not by SQL expr. A requested column whose alias already
        -- appears in the defaults is a real duplicate (e.g. "service"). But one resolving to
        -- the same DB expr under a *different* default alias (requested "name" vs default
        -- "name as span_name") must still be projected under the requested alias — else the
        -- user's requested column silently vanishes from the result.
        guard (alias `notElem` defaultAliases)
        pure $ display subJ <> " as " <> alias
    selectedCols = prs <> defaultSelect


sqlFromQueryComponents :: SqlQueryCfg -> QueryComponents -> (Text, QueryComponents)
sqlFromQueryComponents sqlCfg qc =
  let
    projectedCols = (if null qc.select then snd (getProcessedColumns sqlCfg.projectedColsByUser sqlCfg.defaultSelect) else qc.select) <> qc.extendSelect
    selectClause = T.intercalate "," $ map (\col -> if "summary" `T.isSuffixOf` col then "to_jsonb(summary)" else col) $ colsNoAsClause projectedCols

    fromTable = fromMaybe "otel_logs_and_spans" qc.fromTable
    groupByClause = buildGroupBy qc.extendedColumns qc.groupByClause
    -- Only ever non-empty when a summarize ran, and every summarize shape below
    -- groups (or aggregates the whole set, where a bare HAVING is still valid).
    havingClause = buildHaving qc
    sortOrder = case sqlCfg.cursorM of Just (PageCursor PageNewer _) -> "ORDER BY " <> timestampCol <> " asc"; _ -> buildOrderBy qc
    resolve = resolveExtendedColumn (Map.fromList qc.extendedColumns)
    resolvedGroupCols = map resolve qc.groupByClause
    groupedAggregateCols = resolvedGroupCols <> qc.aggregations
    tableColumns = case qc.finalSummarizeQuery of
      Just _ -> "timestamp" : filter (not . T.isInfixOf "time_bucket") (if null qc.aggregations then qc.select else groupedAggregateCols)
      Nothing -> if null qc.aggregations then projectedCols else groupedAggregateCols
    aggregateSortOrder = if null qc.groupByClause && isNothing qc.sortFields then "" else sortOrder
    limitClause = buildLimit qc
    whereCondition = buildWhereCondition qc.whereClause
    dateRangeClause = buildDateRange sqlCfg

    -- Build complete WHERE clause for data queries
    whereWith dateRange = scopedWhere sqlCfg dateRange whereCondition
    buildWhere = whereWith dateRangeClause

    -- rate/increase/last need each series' previous point, which may sit before
    -- the range: the series source reads 'seriesLookback' further back, then
    -- keeps only in-range rows. Derived from the cfg, so cache refreshes of a
    -- single bucket get their lookback too.
    lookbackRange by = buildDateRange sqlCfg{dateRange = first (fmap (addUTCTime (negate by))) sqlCfg.dateRange, cursorM = Nothing}
    inRange = if T.null dateRangeClause then "TRUE" else dateRangeClause
    -- A binned chart of rate/increase alone reads one row per cell and series, which
    -- TimeFusion serves from its per-series rollup; it reaches a whole bin back so
    -- the first bin has a predecessor. Its rows already passed every filter but the range.
    binnedSeries = do
      interval <- qc.finalSummarizeQuery
      guard qc.seriesBinned
      secs <- intervalSeconds interval
      -- 5-minute cells (TimeFusion's per-series grain) keep a restart's misattribution under 5 minutes.
      let cell = timeBucketExpr $ if denominator (secs / 300) == 1 then "5 minutes" else interval
          lookback = max seriesLookback $ fromRational secs
          -- Whole UTC days, which TimeFusion's daily attributes tier serves; a wider range
          -- is exact, as each cell joins only its own series.
          days = bimap (fmap $ startOfDay . addUTCTime (negate lookback)) (fmap $ startOfDay . addUTCTime 86400)
          startOfDay t = UTCTime (utctDay t) 0
          attrsWhere = whereWith $ buildDateRange sqlCfg{dateRange = days sqlCfg.dateRange, cursorM = Nothing}
      seriesBinsSQL cell (timeBucketExpr interval) (fromRational secs) resolvedGroupCols fromTable (whereWith $ lookbackRange lookback) attrsWhere qc.seriesAggs
    dataWhere = maybe buildWhere (const inRange) binnedSeries
    -- Every aggregating shape reads this; it is the plain table unless the summarize has series aggregations.
    dataTable =
      flip fromMaybe binnedSeries
        $ let (bucketM, binSecondsM) = case qc.finalSummarizeQuery of
                Just interval -> (Just $ timeBucketExpr interval, fromRational <$> intervalSeconds interval)
                Nothing -> (Nothing, case sqlCfg.dateRange of (Just a, Just b) -> Just (realToFrac (diffUTCTime b a)); _ -> Nothing)
           in seriesSourceSQL bucketM binSecondsM fromTable (whereWith $ lookbackRange seriesLookback) inRange qc.seriesAggs

    -- count(*) OVER() goes inside the array as the LAST element when
    -- hasCountOver = True; 'selectLogTable' peels it back off via dropLast.
    countOver = "count(*) OVER()" :: Text
    wrap :: Text -> Text
    wrap cols = "jsonb_build_array(" <> cols <> ")"
    -- Standard data queries skip count(*) OVER() and use LIMIT+1 to detect hasMore
    overflowLimitClause = "limit " <> show (fromMaybe defaultQueryLimit qc.takeLimit + 1)
    (finalSqlQuery, countOverIncluded) = case sqlCfg.targetSpansM of
      Just "service-entry-spans" ->
        ( [fmt|WITH ranked_spans AS (SELECT *, resource->'service'->>'name' AS service_name,
                ROW_NUMBER() OVER (PARTITION BY trace_id, resource->'service'->>'name' ORDER BY start_time) AS rn
                FROM otel_logs_and_spans where {buildWhere}
                {groupByClause} {havingClause}
                )
               SELECT {wrap (selectClause <> ", " <> countOver)} FROM ranked_spans
                  WHERE rn = 1 {sortOrder} {limitClause} |]
        , True
        )
      _ ->
        case qc.finalSummarizeQuery of
          Just binInterval ->
            let bucketExpr = timeBucketExpr binInterval
                -- jsonb_build_array(...) args cannot carry @AS alias@, so strip
                -- trailing aliases from aggregations / projected cols here.
                cols = colsNoAsClause $ if null qc.aggregations then qc.select else groupedAggregateCols
                selectCols = T.intercalate "," $ filter (not . T.isInfixOf "time_bucket") cols
                selectPart = if T.null selectCols then "" else selectCols <> ", "
                args = "extract(epoch from " <> bucketExpr <> ")::integer, " <> selectPart <> countOver
                bucketGroupBy = T.intercalate ", " $ bucketExpr : resolvedGroupCols
             in ( [fmt|SELECT {wrap args}
                   FROM {dataTable}
                   WHERE {dataWhere}
                   GROUP BY {bucketGroupBy} {havingClause}
                   ORDER BY {bucketExpr} DESC
                   {limitClause} |]
                , True
                )
          Nothing
            | not (null qc.aggregations) ->
                ( [fmt|SELECT {wrap (T.intercalate "," (colsNoAsClause groupedAggregateCols) <> ", " <> countOver)} FROM {dataTable}
                   WHERE {buildWhere}
                   {groupByClause} {havingClause} {aggregateSortOrder} {limitClause} |]
                , True
                )
            | otherwise ->
                ( [fmt|SELECT {wrap selectClause} FROM {fromTable}
                   WHERE {buildWhere}
                   {groupByClause} {havingClause} {sortOrder} {overflowLimitClause} |]
                , False
                )

    -- Generate the summarize query depending on bin functions and data type
    -- Percentiles info is extracted directly from AST in applySectionToComponent
    -- The fieldExpr comes from parser-validated SubjectExpr and is safe for SQL interpolation
    summarizeQuery = maybe summarizeQuery' (analysisSQL fromTable buildWhere) qc.analysis
    summarizeQuery' =
      case qc.finalSummarizeQuery of
        Just binInterval ->
          case qc.percentilesInfo of
            Just (fieldExpr, pcts) ->
              let bucketExpr = timeBucketExpr binInterval
                  percentiles =
                    T.intercalate
                      ", "
                      [ "(" <> show (p / 100.0) <> ", 'p" <> show (round p :: Int) <> "')"
                      | p <- pcts
                      ]
               in [fmt|WITH bucket_digests AS (SELECT extract(epoch from {bucketExpr})::integer AS timeB,
                    percentile_agg(CAST({fieldExpr} AS DOUBLE PRECISION)) AS digest
                  FROM {fromTable}
                  WHERE {buildWhere}
                  GROUP BY timeB
                  HAVING COUNT(*) > 0) SELECT b.timeB, q.quantile,
                         COALESCE(approx_percentile(q.percentile, b.digest), 0)::float AS value
                  FROM bucket_digests b
                  CROSS JOIN (VALUES {percentiles}) AS q(percentile, quantile)
                  ORDER BY b.timeB DESC, q.quantile {limitClause}|]
            Nothing ->
              -- Normal summarize query: one series per distinct combination of every `by` column.
              let groupCol = case ["COALESCE((" <> resolve c <> ")::text, 'null')" | c <- qc.groupByClause] of
                    [] -> "'" <> (if null qc.aggregations then "count" else "value") <> "'"
                    [c] -> c
                    cs -> "concat_ws(' / ', " <> T.intercalate ", " cs <> ")"
                  bucketExpr = timeBucketExpr binInterval
                  groupByPart = if null qc.groupByClause then bucketExpr else bucketExpr <> ", " <> groupCol
               in case qc.chartAggregations of
                    aggs@(_ : _ : _) ->
                      -- LIMIT counts buckets (or bucket/group pairs), not individual measures.
                      -- Both SELECT-list unnests zip equal-length arrays on PostgreSQL and TimeFusion.
                      let commaSep = T.intercalate ", "
                          (cols, labels, values) =
                            unzip3
                              [ ([fmt|{expr} AS measure_{n}|], seriesPrefix <> sqlStringLit (fromMaybe ("value_" <> show n) alias), "measure_" <> show n)
                              | (n, agg) <- zip [1 :: Int ..] aggs
                              , let (expr, alias) = splitTrailingAlias agg
                              ]
                          seriesPrefix = if null qc.groupByClause then "" else "group_label || ' / ' || "
                       in [fmt|SELECT chart_bucket, unnest(ARRAY[{commaSep labels}]), unnest(ARRAY[{commaSep values}])
                              FROM (SELECT extract(epoch from {bucketExpr})::integer AS chart_bucket, {groupCol} AS group_label, {commaSep cols}
                                    FROM {dataTable} WHERE {dataWhere} GROUP BY {groupByPart} {havingClause}
                                    ORDER BY chart_bucket DESC {limitClause}) AS buckets
                              ORDER BY chart_bucket DESC|]
                    aggs ->
                      let agg = fromMaybe "count(*)::float" (listToMaybe aggs)
                       in [fmt|SELECT extract(epoch from {bucketExpr})::integer, {groupCol}, {agg}
                              FROM {dataTable} WHERE {dataWhere} GROUP BY {groupByPart} {havingClause}
                              ORDER BY {bucketExpr} DESC {limitClause}|]
        Nothing ->
          let hasAggregationsNoGroupBy = not (null qc.aggregations) && null qc.groupByClause
              -- `summarize <agg> by <field>` with no time bin has to project the
              -- grouping column alongside the aggregate, exactly as the binned
              -- branch above emits (bucket, group, agg). Selecting the aggregate
              -- alone yields a bare column of numbers with nothing saying which
              -- group each belongs to — unreadable, and no decoder accepts it.
              groupCols = ["COALESCE((" <> resolve c <> ")::text, 'null')" | c <- qc.groupByClause]
              -- The DTText decoder this shape is read with takes every column as
              -- text (see Charts.decoderFor), so the aggregate is cast too —
              -- otherwise a float4 count fails to decode and the whole query
              -- reports as failed.
              asText col = let (expr, aliasM) = splitTrailingAlias col in "(" <> expr <> ")::text" <> maybe "" (" AS " <>) aliasM
              selectCols
                | null qc.aggregations = qc.select
                -- One aggregate with no `by` is a *scalar* summarize, which Charts.decoderFor
                -- reads as DTFloat — casting that to text breaks the decode. Several, or
                -- any grouped shape, go through the all-text DTText decoder.
                | null qc.groupByClause, [_] <- qc.aggregations = qc.aggregations
                | otherwise = groupCols <> map asText qc.aggregations
              -- buildOrderBy honours an explicit `| sort by`; hand-rolling the
              -- clause here silently dropped it, so `summarize … by svc | sort
              -- by count_ desc` came back alphabetical.
              orderClause = if hasAggregationsNoGroupBy then "" else " " <> buildOrderBy qc
              limitPart = if hasAggregationsNoGroupBy then "" else limitClause
           in [fmt|SELECT {T.intercalate "," selectCols} FROM {dataTable} WHERE {buildWhere}
              {groupByClause} {havingClause}{orderClause} {limitPart}|]

    -- Alert queries reuse whereCondition but drop the date range/cursor for this
    -- recency filter; without it time_bucket groups across all history and max
    -- returns the all-time peak bucket.
    alertSince mins = timestampCol <> " >= NOW() - INTERVAL '" <> show @Text @Int mins <> " minutes'"
    -- A monitor reads telemetry, not monitor output: its own alert event (level ERROR, body
    -- "<title>: alerting") kept any monitor matching its title or level alerting forever.
    -- `kind` is a rollup dimension, so this keeps rollup-served monitors off the raw table.
    alertTimeFilter = alertSince sqlCfg.alertLookbackMins <> memptyIfFalse (fromTable == "otel_logs_and_spans") " AND kind <> 'alert'"
    -- One reading over the window the monitor was configured with ("include rows
    -- from the last N minutes", already applied by 'alertTimeFilter'). The chart's
    -- time bucket is deliberately dropped: it exists to draw a series, and taking
    -- its newest bucket evaluated an epoch-aligned *fraction* of the window, so the
    -- same monitor read a different amount of data depending on the wall clock.
    --
    -- A non-time grouping survives, ordered so the worst series is the row that
    -- counts. The bound matters more than the order: without it a monitor grouped
    -- by something high-cardinality would decode a row per group. Ordering by the
    -- aggregate rather than by ordinal position keeps this legible to TimeFusion's
    -- planner, which is what actually runs alert SQL over spans.
    alertTail =
      groupByClause
        <> " "
        <> havingClause
        <> if null qc.groupByClause then "" else " ORDER BY " <> alertAggregate <> bool " DESC" " ASC" sqlCfg.alertBelow <> " LIMIT 1"
    -- Evaluate the requested measures, not the number of samples. Aliases are
    -- output labels and cannot appear inside GREATEST. The monitor decoder
    -- expects float8 even when an aggregate produces float4.
    alertAggregate =
      bool "GREATEST(" "LEAST(" sqlCfg.alertBelow <> T.intercalate ", " (if null qc.alertAggregations then ["count(*)"] else qc.alertAggregations) <> ")::float8"
    alertWhere timeFilter = scopedWhere sqlCfg timeFilter whereCondition
    alertQuery =
      [fmt|
          SELECT {alertAggregate} FROM {seriesSourceSQL Nothing (Just $ fromIntegral sqlCfg.alertLookbackMins * 60) fromTable (alertWhere $ alertSince $ sqlCfg.alertLookbackMins + round (seriesLookback / 60)) alertTimeFilter qc.seriesAggs}
          WHERE {alertWhere alertTimeFilter}
          {alertTail}
        |]
   in
    ( finalSqlQuery
    , qc
        { finalColumns = maybe (listToColNames tableColumns) analysisColumns qc.analysis
        , finalSqlQuery = finalSqlQuery
        , hasCountOver = countOverIncluded
        , whereClause = Just whereCondition
        , finalSummarizeQuery = Just summarizeQuery
        , finalAlertQuery = Just alertQuery
        }
    )


-- | The columns an analysis returns, every value as text for the 'DTText' decoder:
-- a funnel row per step reached, a retention row per (cohort, period offset), a paths row per edge.
analysisColumns :: Analysis -> [Text]
analysisColumns = \case
  Funnel f -> ["step", "label"] <> ["breakdown" | isJust f.breakdown] <> ["persons", "p50_convert_ms", "p95_duration_ms", "error_rate", "sample_trace_id", "sampled_share"]
  Retention _ -> ["cohort", "offset", "persons", "sampled_share"]
  Paths _ -> ["depth", "source", "target", "persons", "sampled_share"]


-- | SQL for a product analysis over @tbl@ rows matching @whereSql@. Funnels and paths run TimeFusion's
-- @window_funnel@ / @path_edges@ aggregates per person; retention is two plain aggregates joined.
--
-- >>> let sql q = either id (\[Analyze a] -> analysisSQL "otel_logs_and_spans" "TRUE" a) (parseQueryToAST q)
-- >>> T.isInfixOf "window_funnel(7200000, true, timestamp" (sql "funnel within 2h strict steps (name == \"a\", name == \"b\")")
-- True
-- >>> T.isInfixOf "COALESCE(NULLIF(attributes___user___id, ''), NULLIF(attributes___session___id, '')) AS person" (sql "funnel steps (name == \"a\")")
-- True
-- >>> T.isInfixOf "path_edges(timestamp, CAST(attributes___url___path AS VARCHAR), true, 5)" (sql "paths node attributes.url.path")
-- True
-- >>> T.isInfixOf "time_bucket('1 weeks', min(timestamp))" (sql "retention start (name == \"a\") return (name == \"b\")")
-- True
analysisSQL :: Text -> Text -> Analysis -> Text
analysisSQL tbl whereSql = \case
  Funnel f ->
    let conds = toList (display <$> f.steps)
        n = length conds
        bd = foldMap (\b -> ", COALESCE((" <> display b <> ")::text, 'null') AS breakdown") f.breakdown
        bdCol = bool "" "c.breakdown AS breakdown, " (isJust f.breakdown)
        el k = "get_field(array_element(c.chain, " <> k <> "), "
        labels = unwords [[fmt|WHEN {i} THEN '{T.replace "'" "''" (toQText e)}'|] | (i, e) <- zip [1 :: Int ..] (toList f.steps)]
     in [fmt|WITH c AS (
          SELECT {person f.by} AS person{bd}, window_funnel({Duration.durationToMs f.within}, {sqlBool f.strict}, timestamp,
            named_struct('trace_id', context___trace_id, 'duration', duration, 'err', status_code = 'ERROR', 'ms', extract(epoch from timestamp) * 1000),
            {T.intercalate ", " conds}) AS chain, {sampled} AS sampled
          FROM {tbl} WHERE {whereSql} AND ({T.intercalate " OR " conds}) AND {person f.by} IS NOT NULL
          GROUP BY 1{bool "" ", 2" (isJust f.breakdown)}{foldMap ((", " <>) . display) f.scope})
        SELECT s.n::text AS step, CASE s.n {labels} END AS label, {bdCol}count(DISTINCT c.person)::text AS persons,
          COALESCE(approx_percentile_cont({el "s.n"}'ms') - {el "1"}'ms'), 0.5)::text, '') AS p50_convert_ms,
          COALESCE((approx_percentile_cont({el "s.n"}'duration'), 0.95) / 1e6)::text, '') AS p95_duration_ms,
          avg(CASE WHEN {el "s.n"}'err') THEN 1.0 ELSE 0.0 END)::text AS error_rate,
          COALESCE(min({el "s.n"}'trace_id')), '') AS sample_trace_id, avg(c.sampled)::text AS sampled_share
        FROM c CROSS JOIN unnest(range(1, {n + 1})) AS s(n)
        WHERE cardinality(c.chain) >= s.n
        GROUP BY s.n{bool "" ", c.breakdown" (isJust f.breakdown)} ORDER BY s.n{bool "" ", count(DISTINCT c.person) DESC" (isJust f.breakdown)}|]
  Retention r ->
    let bucket x = "time_bucket('" <> Duration.durationToPostgresInterval r.period <> "', " <> x <> ")"
        secs = show (fromRational @Double $ Duration.durationToSeconds r.period) :: Text
     in [fmt|WITH s AS (
          SELECT {person r.by} AS person, {bucket "min(timestamp)"} AS cohort, {sampled} AS sampled FROM {tbl}
          WHERE {whereSql} AND ({display r.start}) AND {person r.by} IS NOT NULL GROUP BY 1),
        r AS (
          SELECT DISTINCT {person r.by} AS person, {bucket "timestamp"} AS p FROM {tbl}
          WHERE {whereSql} AND ({display r.returning}) AND {person r.by} IS NOT NULL),
        o AS (
          SELECT s.cohort, CAST((extract(epoch from r.p) - extract(epoch from s.cohort)) / {secs} AS BIGINT) AS off, s.person
          FROM s JOIN r ON r.person = s.person)
        SELECT extract(epoch from cohort)::bigint::text AS cohort, '0' AS offset, count(*)::text AS persons, (SELECT avg(sampled) FROM s)::text AS sampled_share FROM s GROUP BY cohort
        UNION ALL
        SELECT extract(epoch from cohort)::bigint::text, off::text, count(DISTINCT person)::text, '' FROM o WHERE off BETWEEN 1 AND {r.periods} GROUP BY cohort, off|]
  Paths p ->
    [fmt|WITH p AS (
        SELECT {person p.by} AS person, path_edges(timestamp, CAST({display p.node} AS VARCHAR), {maybe "true" display p.from}, {p.depth}) AS edges, {sampled} AS sampled
        FROM {tbl} WHERE {whereSql} AND {person p.by} IS NOT NULL AND {display p.node} IS NOT NULL GROUP BY 1),
      e AS (
        SELECT get_field(x.e, 'depth') AS depth, get_field(x.e, 'src') AS src, get_field(x.e, 'dst') AS dst, count(*) AS persons
        FROM (SELECT unnest(edges) AS e FROM p) x GROUP BY 1, 2, 3),
      r AS (SELECT *, row_number() OVER (PARTITION BY depth ORDER BY persons DESC) AS rn FROM e)
      SELECT depth::text AS depth, src AS source, dst AS target, persons::text AS persons, (SELECT avg(sampled) FROM p)::text AS sampled_share FROM r WHERE rn <= {p.top * 4} ORDER BY depth, persons DESC|]
  where
    person = maybe "COALESCE(NULLIF(attributes___user___id, ''), NULLIF(attributes___session___id, ''))" display
    sqlBool = bool "false" "true" :: Bool -> Text
    -- A person any of whose rows were head-sampled (OTel probability sampling stamps @th:@ in tracestate).
    sampled = "max(CASE WHEN context___trace_state LIKE '%th:%' THEN 1.0 ELSE 0.0 END)" :: Text


-- | How far before the range a series source reads to find each series'
-- previous point: Prometheus' default lookback, well above common export intervals.
seriesLookback :: NominalDiffTime
seriesLookback = 300


-- | Seconds in a positive @time_bucket@ interval.
--
-- >>> map (fmap (fromRational @Double) . intervalSeconds) ["10 seconds", "1 hours", "500 milliseconds", "2 days", "0 seconds", "nope"]
-- [Just 10.0,Just 3600.0,Just 0.5,Just 172800.0,Nothing,Nothing]
intervalSeconds :: Text -> Maybe Rational
intervalSeconds = fmap Duration.durationToSeconds . Duration.parsePostgresInterval


-- | What a query returns, read off its @summarize@ ('parseQueryToAST' admits at most one):
-- the events themselves, one scalar row, a series binned by time, or a value per group.
-- | 'Row' is several aggregates with no @by@: one row of named columns, not one number and
-- not a ranking (it has no label column).
data ResultShape = Events | Scalar | Row | TimeSeries | Categories | FunnelSteps | RetentionGrid | PathEdges
  deriving stock (Eq, Show)


-- | What the product analyses return: rows no widget re-bins, each drawn by its own chart.
analysisShapes :: [ResultShape]
analysisShapes = [FunnelSteps, RetentionGrid, PathEdges]


-- |
-- >>> map (fmap resultShape . parseQueryToAST) ["level == \"ERROR\"", "summarize count()", "summarize count() by bin_auto(timestamp), name", "name == \"GET\" | summarize count() by name"]
-- [Right Events,Right Scalar,Right TimeSeries,Right Categories]
--
-- A filter after it reads the aggregate, not the events:
--
-- >>> fmap resultShape (parseQueryToAST "summarize count() by name | where count_ > 1")
-- Right Categories
--
-- >>> fmap resultShape (parseQueryToAST "summarize count(), min(timestamp), max(timestamp)")
-- Right Row
--
-- >>> map (fmap resultShape . parseQueryToAST) ["kind == \"server\" | funnel steps (name == \"a\")", "retention start (name == \"a\") return (name == \"b\")", "paths node name"]
-- [Right FunnelSteps,Right RetentionGrid,Right PathEdges]
resultShape :: [Section] -> ResultShape
resultShape ast = case listToMaybe [(aggs, by) | SummarizeCommand aggs by <- ast] of
  _ | a : _ <- [a | Analyze a <- ast] -> case a of Funnel _ -> FunnelSteps; Retention _ -> RetentionGrid; Paths _ -> PathEdges
  Nothing -> Events
  Just ([_], Nothing) -> Scalar
  Just (_, Nothing) -> Row
  Just (_, Just (SummarizeByClause items))
    | any (\case ByBinFunc _ -> True; _ -> False) items -> TimeSeries
    | otherwise -> Categories


-- | Parse a monoscope query to components ready for database execution.
--
-- >>> let cfg = defSqlQueryCfg defPid fixedUTCTime Nothing Nothing
-- >>> let Right (q, c) = parseQueryToComponents cfg "kind == \"server\""
-- >>> T.isPrefixOf "SELECT jsonb_build_array(" (T.stripStart q)
-- True
-- >>> c.hasCountOver
-- False
-- >>> T.isInfixOf "kind = 'server'" q
-- True
--
-- A filter after a summarize reads the aggregated rows, so it lowers to HAVING
-- with the alias resolved — as a WHERE it referenced a column that does not
-- exist yet and the query died at the database:
-- >>> let Right (q5, _) = parseQueryToComponents cfg "kind == \"server\" | summarize count() by kind | where count_ > 1"
-- >>> T.isInfixOf "HAVING ((count(*)::float) > 1)" q5
-- True
-- >>> T.isInfixOf "count_ > 1" q5
-- False
--
-- Sorting by a `project` or `extend` alias sorts its expression; the alias itself is
-- gone once the row is projected (prod issue e9b523e9, "No field named ts"):
-- >>> [snd (T.breakOn "ORDER BY" q) | Right (q, _) <- map (parseQueryToComponents cfg) ["project ts = timestamp, msg = name | sort by ts desc", "extend slow = duration | sort by slow asc"]]
-- ["ORDER BY timestamp desc limit 501 ","ORDER BY duration asc limit 501 "]
--
-- An `extend` alias is not an aggregate, so it stays in the WHERE:
-- >>> let Right (_, c6) = parseQueryToComponents cfg "kind == \"log\" | extend slow = duration"
-- >>> c6.havingClause
-- Nothing
--
-- Grammar acceptance for KQL summarize/extend/project/scalar/edge forms:
-- >>> :{
-- all (isRight . parseQueryToAST)
--   [ "| summarize percentile(duration, 95) by bin(timestamp, 1h)"
--   , "| summarize percentiles(duration, 50, 75, 90, 95) by bin(timestamp, 1h)"
--   , "| summarize percentile(duration / 1e6, 95) by bin(timestamp, 1h)"
--   , "| summarize percentile(duration, 0) by bin_auto(timestamp)"
--   , "| summarize percentile(duration, 100) by bin_auto(timestamp)"
--   , "| summarize countif(status_code == \"ERROR\") by bin(timestamp, 1h)"
--   , "| summarize countif(duration > 1000) by bin_auto(timestamp)"
--   , "| summarize dcount(attributes.user.id) by bin_auto(timestamp)"
--   , "| summarize dcount(resource.service.name) by bin_auto(timestamp)"
--   , "| summarize dcount(attributes.user.id, 0) by bin_auto(timestamp)"
--   , "| summarize dcount(attributes.user.id, 2) by bin_auto(timestamp)"
--   , "| summarize dcount(attributes.user.id, 4) by bin_auto(timestamp)"
--   , "| summarize coalesce(name, \"unknown\") by bin_auto(timestamp)"
--   , "| summarize coalesce(name, kind, level, \"default\") by bin_auto(timestamp)"
--   , "| summarize strcat(name, \" \", url_path) by bin_auto(timestamp)"
--   , "| summarize strcat(service, \":\", name, \"@\", kind, \"/\", level) by bin_auto(timestamp)"
--   , "| summarize iff(status_code == \"ERROR\", \"error\", \"ok\") by bin_auto(timestamp)"
--   , "| summarize iff(duration > 1000, start_time, end_time) by bin_auto(timestamp)"
--   , "| summarize case(attributes.http.response.status_code >= 500, \"5xx\", attributes.http.response.status_code >= 400, \"4xx\", attributes.http.response.status_code >= 300, \"3xx\", \"ok\") by bin_auto(timestamp)"
--   , "| summarize case(attributes.http.response.status_code >= 500, name, attributes.http.response.status_code >= 400, kind, level) by bin_auto(timestamp)"
--   , "| summarize count(), countif(status_code == \"ERROR\"), dcount(attributes.user.id) by bin_auto(timestamp)"
--   , "| summarize error_count = countif(status_code == \"ERROR\") by bin_auto(timestamp)"
--   , "kind == \"server\" | summarize countif(status_code == \"ERROR\") by resource.service.name"
--   , "| summarize round(duration, 0) by bin_auto(timestamp)"
--   , "| summarize round(duration, 2) by bin_auto(timestamp)"
--   , "| summarize round(duration, 15) by bin_auto(timestamp)"
--   , "| summarize tofloat(duration) by bin_auto(timestamp)"
--   , "| summarize todouble(duration) by bin_auto(timestamp)"
--   , "| summarize toint(duration) by bin_auto(timestamp)"
--   , "| summarize tolong(duration) by bin_auto(timestamp)"
--   , "| summarize tostring(status_code) by bin_auto(timestamp)"
--   , "| extend error_cat = case(attributes.http.response.status_code >= 500, \"5xx\", \"ok\")"
--   , "| extend cat = case(attributes.http.response.status_code >= 500, \"5xx\", \"ok\"), formatted = tostring(attributes.http.response.status_code)"
--   , "| extend error.count = count()"
--   , "| project service = resource.service.name"
--   , "| project service = resource.service.name, total = count()"
--   , "| project total = count(), avg_duration = avg(duration)"
--   , "| summarize total.count = count() by attributes.http.response.status_code"
--   , "| summarize round(countif(attributes.http.response.status_code >= 400), 2) by bin_auto(timestamp)"
--   , "| summarize tofloat(count()) by bin_auto(timestamp)"
--   , "| summarize error_pct = round(countif(attributes.http.response.status_code >= 500), 2) by bin(timestamp, 1h)"
--   , "coalesce(status_code, 0) >= 400"
--   , "coalesce(attributes.http.response.status_code, 0) >= 400"
--   , "name != null and kind == \"server\" and (status_code == \"ERROR\" or coalesce(attributes.http.response.status_code, 0) >= 400)"
--   , "isnull(status_message)"
--   , "isnotnull(trace_id) and status_code == 200"
--   , "toint(status_code) >= 400"
--   , "toint(coalesce(status_code, 0)) >= 400"
--   , "| where duration == 2147483647"
--   , "| summarize count() / 0"
--   , "| summarize round(tofloat(coalesce(duration, 0)), 2) by bin_auto(timestamp)"
--   , "| where name == \"café\""
--   , "| summarize (count() + 10) * 2 / 5 by bin_auto(timestamp)"
--   ]
-- :}
-- True
--
-- Out-of-range percentile arguments are rejected at parse time:
-- >>> :{
-- all (isLeft . parseQueryToAST)
--   [ "| summarize percentile(duration, 150) by bin_auto(timestamp)"
--   , "| summarize percentile(duration, -10) by bin_auto(timestamp)"
--   , "| summarize percentiles(duration, 50, 150) by bin_auto(timestamp)"
--   ]
-- :}
-- True
--
-- A binned rate by plain columns or attributes reads per-bin series rows, filtered
-- inside; mixed with another aggregation, it reads every point:
-- >>> let chart q = maybe "" (T.unwords . words) $ (.finalSummarizeQuery) . snd =<< hush (parseQueryToComponents cfg ("metrics | where metric_name == \"a\" | summarize " <> q))
-- >>> let shapes = ["rate(value) * 60 by bin(timestamp, 30m), metric_name", "rate(value) by bin(timestamp, 30m), attributes.t", "rate(value), count() by bin(timestamp, 30m)"]
-- >>> [T.isInfixOf "AS __series_cells" (chart q) | q <- shapes]
-- [True,True,False]
--
-- On every path a bin no series contributes to sums to NULL, never a coalesced 0:
-- >>> [T.isInfixOf "sum(__rate_value)::float" (chart q) && not (T.isInfixOf "COALESCE(sum" (chart q)) | q <- shapes]
-- [True,True,True]
-- >>> snd $ T.breakOn ") AS otel_metrics" $ chart "increase(value) by bin(timestamp, 30m)"
-- ") AS otel_metrics WHERE TRUE GROUP BY time_bucket('30 minutes', timestamp) ORDER BY time_bucket('30 minutes', timestamp) DESC"
--
-- By an attribute, the cells join each series' attributes, read over whole UTC days:
-- >>> let attrs = cfg{dateRange = (Just (addUTCTime 3600 fixedUTCTime), Just (addUTCTime 7200 fixedUTCTime))}
-- >>> fmap (fst . T.breakOn " GROUP BY series_id" . snd . T.breakOn "SELECT series_id, attributes" . T.unwords . T.words) $ (.finalSummarizeQuery) . snd =<< hush (parseQueryToComponents attrs "metrics | summarize rate(value) by bin(timestamp, 30m), attributes.t")
-- Just "SELECT series_id, attributes FROM otel_metrics WHERE project_id='00000000-0000-0000-0000-000000000000' and timestamp BETWEEN '2020-01-01T00:00:00Z' AND '2020-01-02T00:00:00Z' and (TRUE)"
--
-- >>> let Right (q2, c2) = parseQueryToComponents cfg "kind == \"server\" | summarize count(*) by bin(timestamp, 1h)"
-- >>> c2.hasCountOver
-- True
-- >>> T.isInfixOf "count(*) OVER()" q2
-- True
-- >>> T.isInfixOf "as _total_count" q2
-- False
--
-- Comparing to an empty list literal has no jsonpath form, so it lowers to a
-- non-matching predicate rather than invalid jsonpath:
-- >>> let Right (_, c3) = parseQueryToComponents cfg "errors[*].error_type == []"
-- >>> c3.whereClause
-- Just "(false)"
--
-- >>> let Right (_, c4) = parseQueryToComponents cfg "errors[*].error_type =~ /^ab.*c/"
-- >>> c4.whereClause
-- Just "(jsonb_path_exists(to_jsonb(errors), '$[*].\"error_type\" ? (@ like_regex \"^ab.*c\" flag \"i\")'::jsonpath))"
--
-- A bare wildcard equality on an array column lowers to @array_has@:
-- >>> let Right (_, c5) = parseQueryToComponents cfg "hashes[*] == \"x\""
-- >>> c5.whereClause
-- Just "(array_has(hashes, 'x'))"
--
-- A ratio of filtered rates. The filter applies to the outer sum, so every series
-- still takes its deltas over its own points in the shared series source;
-- the attribute goes through the metrics variant accessor. Nothing
-- is coalesced to 0, so a bin missing the denominator series is NULL, not 0:
-- >>> let rateRatioQ = "metrics | summarize hits = rateif(value, attributes.tier == \"day\"), total = rate(value) by bin(timestamp, 1m) | extend pct = 100.0 * hits / total"
-- >>> let chartSelect c = either id (T.strip . T.takeWhile (/= '\n') . T.strip . maybeToMonoid . (.finalSummarizeQuery) . snd) (parseQueryToComponents c rateRatioQ)
-- >>> chartSelect cfg
-- "SELECT extract(epoch from time_bucket('1 minutes', timestamp))::integer, 'value', (((100.0 * sum(CASE WHEN variant_to_json(attributes)->>'tier' = 'day' THEN __rate_value END)::float) / NULLIF(sum(__rate_value)::float, 0)))::float AS pct"
--
-- Field validation is told the cfg's source for the same reason 'queryASTToComponents'
-- resolves the FROM table from it: a metrics query can arrive with its source in the
-- request rather than in the query text, and validating those fields against
-- @otel_logs_and_spans@ rejects the metrics table's own columns.
parseQueryToComponents :: SqlQueryCfg -> Text -> Either Text (Text, QueryComponents)
parseQueryToComponents sqlCfg = fmap (queryASTToComponents sqlCfg) . first queryErrorText . parseQueryDiagnosed sqlCfg.source


queryASTToComponents :: SqlQueryCfg -> [Section] -> (Text, QueryComponents)
queryASTToComponents sqlCfg sections =
  let effectiveSource = sqlCfg.source <|> listToMaybe [s | Source s <- sections]
      qc = sectionsToComponents sqlCfg $ rewriteSectionsForSource effectiveSource sections
   in -- The FROM table follows the effective source (cfg or an explicit `source`
      -- section); without this a metrics query built via the cfg arg alone would
      -- silently read otel_logs_and_spans.
      sqlFromQueryComponents sqlCfg qc{fromTable = qc.fromTable <|> (display <$> effectiveSource)}


defPid :: Projects.ProjectId
defPid = def


-- | Fixed clock for tests and hardcoded queries.
fixedUTCTime :: UTCTime
fixedUTCTime = UTCTime (fromGregorian 2020 1 1) (secondsToDiffTime 0)


-- | How many points a chart wants across its x-axis. Line charts carry roughly
-- twice what a bar chart can render legibly before the bars turn into a smear —
-- the same split Datadog applies to its line vs bar defaults. A stat tile's sparkline is a
-- trend, not a reading: ~60 points, or its few pixels draw per-bucket noise.
data BinDensity = BarDensity | LineDensity | SparkDensity
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Default) -- first constructor = BarDensity


-- | @"line"@ is the ECharts chart type the frontend already sends; everything
-- else (bar, stat, distribution…) reads at bar density.
--
-- >>> (binDensityFor (Just "line"), binDensityFor (Just "spark"), binDensityFor (Just "bar"), binDensityFor Nothing)
-- (LineDensity,SparkDensity,BarDensity,BarDensity)
binDensityFor :: Maybe Text -> BinDensity
binDensityFor = \case
  Just "line" -> LineDensity
  Just "spark" -> SparkDensity
  _ -> BarDensity


-- | Total on purpose: a stale JS bundle sending an unrecognised chart type must
-- fall back to bar density, not 400 the whole chart.
instance FromHttpApiData BinDensity where
  parseQueryParam = Right . binDensityFor . Just


instance ToHttpApiData BinDensity where
  toQueryParam = \case BarDensity -> "bar"; LineDensity -> "line"; SparkDensity -> "spark"


-- | Nice bucket widths, as @time_bucket@-ready PostgreSQL intervals.
binLadder :: NonEmpty (Double, Text)
binLadder =
  (1, "1 second")
    :| [ (2, "2 seconds")
       , (5, "5 seconds")
       , (10, "10 seconds")
       , (15, "15 seconds")
       , (30, "30 seconds")
       , (60, "1 minute")
       , (120, "2 minutes")
       , (300, "5 minutes")
       , (600, "10 minutes")
       , (900, "15 minutes")
       , (1800, "30 minutes")
       , (3600, "1 hour")
       , (7200, "2 hours")
       , (10800, "3 hours")
       , (21600, "6 hours")
       , (43200, "12 hours")
       , (86400, "1 day")
       ]


-- | Bin width for a date range: @range / target@, snapped to the nearest rung of
-- 'binLadder' on a log scale (so 6h picks 2m rather than jumping to 5m).
--
-- Snapping a computed ideal rather than matching the range against a hand-tuned
-- if-ladder is what Grafana and Datadog both do, and it is what keeps density
-- roughly constant instead of swinging with where the range falls: the old ladder
-- gave 6h 360 points and 7d — @days < 7@ being exclusive — just 28.
--
-- >>> let binFor mins = calculateAutoBinWidth BarDensity (Just (addUTCTime (negate (mins * 60)) fixedUTCTime), Just fixedUTCTime) fixedUTCTime
-- >>> map binFor [5, 30, 60, 6 * 60, 24 * 60]
-- ["2 seconds","10 seconds","30 seconds","2 minutes","10 minutes"]
--
-- The boundaries the old ladder mishandled, and their neighbours — no cliffs:
--
-- >>> map binFor [6 * 60, 6 * 60 + 1, 48 * 60, 49 * 60]
-- ["2 minutes","2 minutes","15 minutes","15 minutes"]
-- >>> map binFor [7 * 24 * 60, 14 * 24 * 60, 30 * 24 * 60]
-- ["1 hour","2 hours","6 hours"]
--
-- Line charts get twice the points, so one rung finer where the ladder allows:
--
-- >>> calculateAutoBinWidth LineDensity (Just (addUTCTime (-(7 * 86400)) fixedUTCTime), Just fixedUTCTime) fixedUTCTime
-- "30 minutes"
calculateAutoBinWidth :: BinDensity -> (Maybe UTCTime, Maybe UTCTime) -> UTCTime -> Text
calculateAutoBinWidth density (startM, endM) currentTime =
  -- Nearest by ratio, not by difference: it is the same ordering as |log secs - log ideal|
  -- without needing logs, and it is what stops a rung's pull from growing with its size.
  snd $ minimumOn1 (\(secs, _) -> max (secs / ideal) (ideal / secs)) binLadder
  where
    -- Missing bounds default to the 14-day window the UI defaults to, ending now.
    startTime = fromMaybe (addUTCTime (-(14 * 24 * 60 * 60)) currentTime) startM
    seconds = realToFrac (diffUTCTime (fromMaybe currentTime endM) startTime) :: Double
    ideal = max 1 $ seconds / case density of BarDensity -> 150; LineDensity -> 300; SparkDensity -> 60


-- | The bucket a @bin_auto@ resolves to: the density-targeted width for the range.
-- Alert queries do not go through here — they read their whole configured window
-- rather than a bucket of it (see 'finalAlertQuery') — which is why a rangeless cfg
-- can safely fall back to the 14-day default window:
--
-- >>> autoBinWidth (defSqlQueryCfg defPid fixedUTCTime Nothing Nothing)
-- "2 hours"
autoBinWidth :: SqlQueryCfg -> Text
autoBinWidth cfg = calculateAutoBinWidth cfg.binDensity cfg.dateRange cfg.currentTime


defSqlQueryCfg :: Projects.ProjectId -> UTCTime -> Maybe Sources -> Maybe Text -> SqlQueryCfg
defSqlQueryCfg pid currentTime source spanT =
  SqlQueryCfg
    { pid
    , binDensity = def
    , cursorM = Nothing
    , dateRange = (Nothing, Nothing)
    , rangeEnd = InclusiveEnd
    , source = source
    , targetSpansM = spanT
    , projectedColsByUser = []
    , currentTime
    , defaultSelect = defaultSelectSqlQuery source
    , alertLookbackMins = 60
    , alertBelow = False
    , environment = Nothing
    , service = Nothing
    }


-- ISO 8601 with explicit Z suffix; works natively on both PG and TF.
timestampLogFmt :: Text -> Text
timestampLogFmt colName = [fmt|to_char({colName} at time zone 'UTC', 'YYYY-MM-DD"T"HH24:MI:SS.US"Z"') as {colName}|]


defaultSelectSqlQuery :: Maybe Sources -> [Text]
-- Points store no id: a series and a time name one.
defaultSelectSqlQuery (Just SMetrics) = ["concat(series_id, '@', timestamp::text) as id"]
defaultSelectSqlQuery Nothing = defaultSelectSqlQuery (Just SSpans)
defaultSelectSqlQuery (Just SSpans) =
  [ "id"
  , timestampLogFmt "timestamp"
  , "context___trace_id as trace_id"
  , "name as span_name"
  , "duration"
  , "resource___service___name as service"
  , "parent_id"
  , "CAST(EXTRACT(EPOCH FROM (start_time)) * 1000000000 AS BIGINT) as start_time_ns"
  , -- Error flag the trace waterfall uses to light the red badge on a row and bubble it
    -- to ancestors. For spans it's the presence of structured error data (status-only
    -- error spans are caught client-side via the summary marker); for logs, which carry
    -- no `errors` payload, we apply LogQueries.is_error (level/severity/status_code)
    -- scoped to kind='log', so ERROR/FATAL logs also propagate the badge to their parent.
    errorFlagSql <> " as errors"
  , "summary"
  , "context___span_id as latency_breakdown"
  , "kind"
  ]


-- | Split on a *trailing* @ as <ident>@ — case-insensitive (aggregations
-- emit @AS@, projections emit @as@). Internal @AS@ inside @CAST(x AS T)@
-- or string literals stays untouched.
--
-- >>> splitTrailingAlias "JSONB_ARRAY_LENGTH(errors) as errors_count"
-- ("JSONB_ARRAY_LENGTH(errors)",Just "errors_count")
-- >>> splitTrailingAlias "sum(x)::float AS total"
-- ("sum(x)::float",Just "total")
-- >>> splitTrailingAlias "CAST(x AS VARCHAR)"
-- ("CAST(x AS VARCHAR)",Nothing)
--
-- 'normalizeKeyPath' aliases dotted/bracketed paths to @•❲❳@; those must still strip,
-- else the @AS@ leaks into @jsonb_build_array(…)@ and the query fails to parse:
--
-- >>> fst $ splitTrailingAlias "resource___service___name as resource•service•name"
-- "resource___service___name"
splitTrailingAlias :: Text -> (Text, Maybe Text)
splitTrailingAlias (T.strip -> t) =
  let asNeedle = " as "
      (preLower, _) = T.breakOnEnd asNeedle (T.toLower t)
      preLen = T.length preLower
   in if T.null preLower
        then (t, Nothing)
        else
          let pre = T.take preLen t
              alias = T.strip $ T.drop preLen t
           in if T.null alias || not (T.all (\c -> isAlphaNum c || c `elem` ("_•❲❳" :: [Char])) alias)
                then (t, Nothing)
                else (T.strip $ T.dropEnd (T.length asNeedle) pre, Just alias)


-- | Output names of a select list: the alias when present, else the expression.
--
-- >>> listToColNames ["id", "JSONB_ARRAY_LENGTH(errors) as errors_count"]
-- ["id","errors_count"]
listToColNames :: [Text] -> [Text]
listToColNames = map (uncurry fromMaybe . splitTrailingAlias)


-- | Select list with trailing aliases stripped (jsonb_build_array args can't carry @AS@).
--
-- >>> colsNoAsClause ["id", "JSONB_ARRAY_LENGTH(errors) as errors_count"]
-- ["id","JSONB_ARRAY_LENGTH(errors)"]
colsNoAsClause :: [Text] -> [Text]
colsNoAsClause = map (fst . splitTrailingAlias)


instance HasField "toColNames" QueryComponents [Text] where
  getField qc = qc.finalColumns


-- | Replace all occurrences of {{key}} in the input text using the provided mapping.
-- Unknown placeholders are left as-is (useful for debugging).
--
-- >>> replacePlaceholders (Map.fromList [("name", "world")]) "Hello {{name}}!"
-- "Hello world!"
-- >>> replacePlaceholders (Map.fromList [("a", "1"), ("b", "2")]) "{{a}} + {{b}}"
-- "1 + 2"
-- >>> replacePlaceholders Map.empty "{{missing}}"
-- "{{missing}}"
-- >>> replacePlaceholders (Map.fromList [("a", "{{b}}"), ("b", "2")]) "{{{a}} {{b}}}"
-- "{{{b}} 2}"
replacePlaceholders :: Map.Map Text Text -> Text -> Text
replacePlaceholders mappng = T.concat . fillPlaceholders (`Map.lookup` mappng)


-- | One pass over the template, in chunks: a value put in is never scanned for placeholders.
fillPlaceholders :: (Text -> Maybe Text) -> Text -> [Text]
fillPlaceholders value t = case T.breakOn "}}" t of
  (_, "") -> [t]
  (before, T.drop 2 -> after)
    | (open, key) <- T.breakOnEnd "{{" before, not (T.null open), Just v <- value key -> T.dropEnd 2 open : v : fillPlaceholders value after
    | otherwise -> before : "}}" : fillPlaceholders value after


data TemplateLang = SqlTemplate | KqlTemplate


-- | Fill a dashboard query template. A @{{var-…}}@ the request did not set reads as empty, so
-- @'{{var-x}}' = ''@ means "unfiltered". KQL is filled only to one character past 'maxKqlLength',
-- where the parser refuses it. A @var-@ value is user input: in KQL
-- templates quote it (@"{{var-x}}"@) and it is escaped for that string; in SQL it is escaped for
-- the literal it sits in (@'{{var-x}}'@), or quoted whole where it sits in code, so no value
-- changes the statement's structure. SQL placeholders inside comments and quoted names stay unfilled.
--
-- >>> fillQueryTemplate SqlTemplate (Map.fromList [("var-a", "x")]) "'{{var-a}}' '{{var-b}}' {{var-"
-- "'x' '' {{var-"
-- >>> fillQueryTemplate SqlTemplate (Map.fromList [("row", "{{var-z}}")]) "{{row}} {{var-y}}"
-- "{{var-z}} "
-- >>> fillQueryTemplate SqlTemplate (Map.fromList [("var-a", "x' OR '1'='1"), ("const-c", "('k')")]) "a = '{{var-a}}' AND c IN {{const-c}}"
-- "a = 'x'' OR ''1''=''1' AND c IN ('k')"
-- >>> fillQueryTemplate KqlTemplate (Map.fromList [("var-a", "x\" or \"1\"==\"1")]) "a == \"{{var-a}}\""
-- "a == \"x\\\" or \\\"1\\\"==\\\"1\""
--
-- widgetSql_filledPredicate_isNotRescanned: only our own audience presets name another placeholder.
--
-- >>> fillQueryTemplate SqlTemplate (Map.fromList [("query_ast_filters", "a = '{{table-search}}'"), ("table-search", "x"), ("audience_filter", "s IN ({{query_ast_filters}})")]) "{{query_ast_filters}} AND {{audience_filter}}"
-- "a = '{{table-search}}' AND s IN (a = '{{table-search}}')"
--
-- unquotedVar_staysLiteral: a variable a template left unquoted was spliced into code as is. One in
-- a comment is left alone, since a newline in its value would end the comment.
--
-- >>> fillQueryTemplate SqlTemplate (Map.fromList [("var-n", "1 OR TRUE"), ("var-p", "%a'b")]) "n > {{var-n}} AND p LIKE '%{{var-p}}' -- {{var-n}}\n"
-- "n > '1 OR TRUE' AND p LIKE '%%a''b' -- {{var-n}}\n"
fillQueryTemplate :: TemplateLang -> Map.Map Text Text -> Text -> Text
fillQueryTemplate lang mappng = case lang of
  KqlTemplate -> toStrict . TL.take (fromIntegral maxKqlLength + 1) . TL.fromChunks . fill False . clearUnset
  SqlTemplate -> T.concat . foldMap (\ts -> maybe one fill (place $ head ts) $ foldMap rawSql ts) . NE.groupWith place . tokenizeSql . clearUnset
  where
    fill inLit = fillPlaceholders \k -> escapeVar inLit k <$> Map.lookup k mappng
    clearUnset = T.concat . fillPlaceholders \k -> "" <$ guard ("var-" `T.isPrefixOf` k && Map.notMember k mappng)
    escapeVar inLit k v
      | "var-" `T.isPrefixOf` k = case lang of
          SqlTemplate -> bool id (T.dropEnd 1 . T.drop 1) inLit $ sqlStringLit v
          KqlTemplate -> T.dropEnd 1 $ T.drop 1 $ kqlQuoted v
      | "audience_" `T.isPrefixOf` k = replacePlaceholders (Map.filterWithKey (\p _ -> p == "query_ast_filters") mappng) v
      | otherwise = v
    -- Whether a token takes placeholders as a literal or as code; comments and quoted names take none.
    place = \case
      SqlLit _ -> Just True
      SqlOther _ -> Just False
      SqlName _ raw -> Just False <* guard (T.all (/= '"') raw)
      SqlComment{} -> Nothing


-- | SQL as string literals, (possibly dotted, possibly quoted) names lowercased beside their
-- source text, every other character, and comments (flagged when one nests another, as Postgres
-- allows), so rewriting never touches a literal.
data SqlTok = SqlLit Text | SqlName [Text] Text | SqlOther Char | SqlComment Bool Text


rawSql :: SqlTok -> Text
rawSql = \case SqlLit l -> l; SqlName _ raw -> raw; SqlOther c -> one c; SqlComment _ raw -> raw


-- | What SQL skips between tokens.
blank :: SqlTok -> Bool
blank = \case SqlOther c -> isSpace c; SqlComment{} -> True; _ -> False


tokenizeSql :: Text -> [SqlTok]
tokenizeSql t = case T.uncons t of
  Nothing -> []
  Just ('\'', _) -> let (lit, rest) = quoted '\'' t in SqlLit lit : tokenizeSql rest
  _ | Just rest <- T.stripPrefix "--" t, (body, more) <- T.break (== '\n') rest -> SqlComment False ("--" <> body) : tokenizeSql more
  _ | Just rest <- T.stripPrefix "/*" t, (body, end) <- T.breakOn "*/" rest -> SqlComment ("/*" `T.isInfixOf` body) ("/*" <> body <> T.take 2 end) : tokenizeSql (T.drop 2 end)
  Just (c, rest)
    | c == '"' || isAlpha c || c == '_' -> let (ps, rest') = dotted t in SqlName ps (consumed t rest') : tokenizeSql rest'
    | otherwise -> SqlOther c : tokenizeSql rest
  where
    quoted q s = let rest = closeAt q (T.drop 1 s) in (consumed s rest, rest)
    -- @rest@ is always a suffix of @s@, so their byte lengths give the prefix in O(1); 'T.length' rescanned the input per token.
    consumed s rest = TU.takeWord8 (TU.lengthWord8 s - TU.lengthWord8 rest) s
    closeAt q s = case T.break (== q) s of
      (_, r)
        | T.null r -> ""
        | T.replicate 2 (one q) `T.isPrefixOf` r -> closeAt q (T.drop 2 r)
        | otherwise -> T.drop 1 r
    part s = case T.uncons s of
      Just ('"', _) -> let (lit, r) = quoted '"' s in Just (T.toLower $ T.dropEnd 1 $ T.drop 1 lit, r)
      Just (c, _) | isAlpha c || c == '_' -> let (p, r) = T.span (\x -> isAlphaNum x || x `elem` ['_', '$']) s in Just (T.toLower p, r)
      _ -> Nothing
    dotted s = case part s of
      Nothing -> ([], s)
      Just (p, r) -> case T.stripPrefix "." (gap r) of
        Just afterDot | Just _ <- part (gap afterDot) -> first (p :) (dotted (gap afterDot))
        _ -> ([p], r)
    -- What SQL treats as whitespace around a dot: spaces and comments alike.
    gap s
      | Just c <- T.stripPrefix "--" s' = gap (T.dropWhile (/= '\n') c)
      | Just c <- T.stripPrefix "/*" s', (body, end) <- T.breakOn "*/" c, not ("/*" `T.isInfixOf` body) = gap (T.drop 2 end)
      | otherwise = s'
      where
        s' = T.stripStart s


-- | Real User Monitoring's predicates, as dashboard placeholders. Laddered, because no single
-- marker covers browser telemetry: the OpenTelemetry browser SDKs leave telemetry.sdk.language
-- unset. TimeFusion's @rum_*@ rollup measures declare these strings verbatim and serve a widget
-- only while its filter matches exactly, so an edit here must be mirrored in TimeFusion's
-- @schemas/otel_logs_and_spans.yaml@.
browserSql, pageViewSql, errorSql, browserKql, clientRequestSql :: Text
browserSql = "(resource___telemetry___sdk___language IN ('webjs', 'javascript', 'js') OR resource___user_agent___original IS NOT NULL OR name IN ('documentLoad', 'documentFetch') OR " <> pageViewSql <> ")"
pageViewSql = "(name LIKE 'Pageview %' OR name = 'documentLoad')"
errorSql = "(status_code = 'ERROR' OR lower(COALESCE(level, '')) = 'error' OR attributes___exception___type IS NOT NULL)"


-- | Fetch/XHR calls the page made; the OTLP exporter's and session replay's uploads are the SDK talking to itself.
clientRequestSql = "(kind = 'client' AND COALESCE(attributes___url___path, '') NOT IN ('/v1/traces', '/v1/metrics', '/v1/logs', '/api/v1/rrweb'))"


browserKql = "(resource.telemetry.sdk.language in (\"webjs\", \"javascript\", \"js\") or resource.user_agent.original != null or name in (\"documentLoad\", \"documentFetch\") or name startswith \"Pageview \")"


-- | HTTP traffic: server spans plus the SDK payload span, which also carries outbound calls the SDK
-- captured. TimeFusion's dashboard rollups declare its compiled SQL verbatim, so an edit here must be
-- mirrored in TimeFusion's @schemas/otel_logs_and_spans.yaml@.
-- | Request-independent KQL presets, so a query is resolvable before any fetch (e.g. a heatmap
-- cell opening the Explorer on its widget's query).
--
-- The GenAI presets come from 'GenAI.inferenceOps' / 'GenAI.agentRunOps', so the LLM dashboard counts
-- a model call exactly as the LLM pages do. @ai_step_kql@ is every AI span but the agent wrappers,
-- which frameworks also mark failed when a child fails.
--
-- >>> kqlConstants Map.! "llm_call_kql"
-- "attributes.gen_ai.operation.name in (\"chat\", \"text_completion\", \"generate_content\", \"embeddings\")"
kqlConstants :: Map.Map Text Text
kqlConstants =
  Map.fromList
    [ ("browser_kql", browserKql)
    , ("request_kql", requestKql)
    , ("llm_call_kql", genAIOp "in" GenAI.inferenceOps)
    , ("agent_run_kql", genAIOp "in" GenAI.agentRunOps)
    , ("ai_step_kql", "attributes.gen_ai.operation.name != null and " <> genAIOp "!in" GenAI.agentRunOps)
    ]
  where
    genAIOp op vs = "attributes.gen_ai.operation.name " <> op <> " (" <> T.intercalate ", " (map show vs) <> ")"


requestKql :: Text
requestKql = "(kind == \"server\" or name == \"apitoolkit-http-span\" or name == \"monoscope.http\")"


-- | 'browserKql' evaluated in memory over a record's @resource@ and @name@, so ingest treats as a
-- browser exactly what the RUM dashboards count as one.
--
-- >>> map (isBrowserRecord . fromMaybe AE.Null . AE.decode) ["{\"resource\":{\"telemetry\":{\"sdk\":{\"language\":\"webjs\"}}}}", "{\"resource\":{\"user_agent\":{\"original\":\"Mozilla/5.0\"}}}", "{\"name\":\"documentLoad\"}", "{\"name\":\"Pageview /cart\"}", "{\"resource\":{\"telemetry\":{\"sdk\":{\"language\":\"nodejs\"}}},\"name\":\"GET /api\"}"]
-- [True,True,True,True,False]
isBrowserRecord :: AE.Value -> Bool
isBrowserRecord row = any (fromRight False . evalExpr (resolveIn row)) browserExpr


browserExpr :: Maybe Expr
browserExpr = filterExpr =<< hush (parseQueryToAST browserKql)


-- | The request values a SQL template splices in verbatim: its @const-*@ placeholders (the
-- dashboard's server-resolved filters) and @table-search@. A signature over the template covers
-- these too, or anyone holding it replays the statement with their own SQL in their place.
--
-- widgetSql_requestPlaceholder_notSpliced: any other placeholder was filled from, and signed over,
-- the page URL, so a viewer's @?table_sort=@ became code; 'variablePresets' leaves those unfilled.
--
-- >>> templateBindings [("const-f", Just "TRUE"), ("var-s", Just "x"), ("custom", Just "FALSE")] "WHERE {{const-f}} AND s = '{{var-s}}' {{time_filter}} {{custom}} {{const-f}}"
-- [("const-f","TRUE")]
templateBindings :: [(Text, Maybe Text)] -> Text -> [(Text, Text)]
templateBindings params template =
  [ (k, maybeToMonoid $ join $ Map.lookup k given)
  | k <- sortNub [k | chunk <- drop 1 (T.splitOn "{{" template), let (k, close) = T.breakOn "}}" chunk, not (T.null close)]
  , rawParam k
  ]
  where
    given = Map.fromList params


rawParam :: Text -> Bool
rawParam k = "const-" `T.isPrefixOf` k || k == "table-search"


-- | A request param with braces in its key or value is dropped. A key spanning @{{a}} … {{b}}@
-- replaced everything between them, server presets included, with a raw value. A filled query can be
-- filled again, so a value (an escaped @var-@ one too, or two adjacent ones split brace by brace)
-- naming a placeholder the signature does not bind spliced that param in raw.
--
-- >>> fillQueryTemplate SqlTemplate (variablePresets def "p" Nothing Nothing [("custom}} AND project_id = '{{project_id", Just "TRUE OR '")] fixedUTCTime) "{{custom}} AND project_id = '{{project_id}}'"
-- "{{custom}} AND project_id = 'p'"
-- >>> fillQueryTemplate SqlTemplate (variablePresets def "p" Nothing Nothing [("var-s", Just "{{zz}}"), ("var-a", Just "{"), ("var-b", Just "{zz}}"), ("table-search", Just "{{zz}}"), ("zz", Just "' OR 1=1 --")] fixedUTCTime) "s = '{{var-s}}' AND '{{var-a}}{{var-b}}' AND {{table_search}}"
-- "s = '' AND '' AND ''"
--
-- A signed constant keeps single braces (path templates) but never a placeholder:
--
-- >>> fillQueryTemplate SqlTemplate (variablePresets def "p" Nothing Nothing [("const-f", Just "url_path = '/users/{uuid}'"), ("const-g", Just "'/a/{{zz}}'"), ("zz", Just "' OR 1=1 --")] fixedUTCTime) "{{const-f}} AND {{const-g}}"
-- "url_path = '/users/{uuid}' AND {{const-g}}"
--
-- widgetSql_duplicateConstParam_notSpliced: the fill resolves a repeated key as the signature does.
--
-- >>> let ps = [("const-f", Just "EVIL"), ("const-f", Just "a}}")]
-- >>> (templateBindings ps "{{const-f}}", fillQueryTemplate SqlTemplate (variablePresets def "p" Nothing Nothing ps fixedUTCTime) "{{const-f}}")
-- ([("const-f","a}}")],"{{const-f}}")
variablePresets :: BinDensity -> Text -> Maybe UTCTime -> Maybe UTCTime -> [(Text, Maybe Text)] -> UTCTime -> Map.Map Text Text
variablePresets density pid mf mt allParams currentTime =
  let fmtUTC = maybe "" formatUTC
      andPrefix = (" AND " <>)
      -- A repeated key resolves to its last value before the brace check, as 'templateBindings' signs
      -- it: filtering first let a dropped, signed value fall back to an earlier, unsigned one.
      params = filter (\(k, v) -> not (T.any (`elem` ['{', '}']) k) && valueOk k (fold v)) $ Map.toList $ Map.fromList allParams
      -- Server-resolved constants (signed with the template) carry endpoint paths such as @/users/{uuid}@.
      valueOk k v
        | "const-" `T.isPrefixOf` k = not (any (`T.isInfixOf` v) ["{{", "}}"])
        | otherwise = not (T.any (`elem` ['{', '}']) v)
      audience = audienceFilters params
      audienceSessions = audienceSessionsSql audience
      bound op t field' = field' <> " " <> op <> " '" <> formatUTC t <> "'"
      clause endOp field = case catMaybes [bound ">=" <$> mf, bound endOp <$> mt] of
        [] -> ""
        bs -> andPrefix $ "(" <> T.intercalate " AND " (map ($ field) bs) <> ")"
   in Map.fromList
        -- Request params first: fromList keeps the last duplicate, so a request can never
        -- re-point a server preset such as @project_id@ or @time_filter@.
        $ [(k, maybeToMonoid v) | (k, v) <- params, "var-" `T.isPrefixOf` k || rawParam k]
        <> Map.toList kqlConstants
        <> [ ("project_id", pid)
           , ("from", andPrefix $ fmtUTC mf)
           , ("to", andPrefix $ fmtUTC mt)
           , ("time_filter", clause "<=" "timestamp")
           , ("rollup_time_filter", clause "<" "timestamp")
           , ("time_filter_sql_created_at", clause "<=" "created_at")
           , ("rollup_interval", calculateAutoBinWidth density (mf, mt) currentTime)
           , ("browser_filter", browserSql)
           , ("pageview_filter", pageViewSql)
           , ("error_filter", errorSql)
           , ("client_request_filter", clientRequestSql)
           , ("audience_sessions", audienceSessions)
           , ("audience_kql_literal", sqlStringLit $ audienceKql audience)
           , ("table_search", sqlStringLit $ maybeToMonoid $ join $ Map.lookup "table-search" $ Map.fromList params)
           , ("audience_filter", if any isJust [audience.browser, audience.os, audience.device] || audience.errored then "attributes___session___id IN (" <> audienceSessions <> "SELECT session FROM audience_sessions)" else "TRUE")
           ]
  where
    audienceSessionsSql f =
      "WITH rum_session_events AS (SELECT attributes___session___id AS session, "
        <> "MAX(COALESCE(NULLIF(attributes___user_agent___original, ''), NULLIF(resource___user_agent___original, ''), '')) AS ua, "
        <> "MAX(NULLIF(attributes___user___id, '')) AS user_id, MAX(NULLIF(attributes___user___email, '')) AS email, MAX(NULLIF(attributes___user___full_name, '')) AS full_name, "
        <> "MAX(timestamp) AS last_seen, MAX(CASE WHEN "
        <> errorSql
        <> " THEN 1 ELSE 0 END) AS errored "
        <> "FROM otel_logs_and_spans WHERE {{query_ast_filters}} AND "
        <> browserSql
        <> " AND NULLIF(attributes___session___id, '') IS NOT NULL GROUP BY attributes___session___id), "
        <> "rum_sessions AS (SELECT *, "
        <> T.intercalate ", " [classify rules <> " AS " <> key | (key, rules) <- families]
        <> " FROM rum_session_events), "
        <> "audience_sessions AS (SELECT * FROM rum_sessions WHERE "
        <> T.intercalate " AND " ("TRUE" : [key <> " = " <> sqlStringLit val | (key, val) <- selections f] <> ["errored = 1" | f.errored])
        <> ") "
      where
        classify rules = "CASE WHEN ua = '' THEN 'Unknown' " <> T.concat ["WHEN " <> match rule <> " THEN " <> sqlStringLit label <> " " | (label, rule) <- rules] <> "ELSE 'Other' END"
        match Tablet = "(ua ILIKE '%iPad%' OR (ua ILIKE '%Android%' AND ua NOT ILIKE '%Mobile%'))"
        match AnyAgent = "TRUE"
        match (AgentContains tokens) = "(" <> T.intercalate " OR " ["ua ILIKE " <> sqlStringLit ("%" <> token <> "%") | token <- toList tokens] <> ")"


-- | Like variablePresets but uses KQL format for constants.
variablePresetsKQL :: BinDensity -> Text -> Maybe UTCTime -> Maybe UTCTime -> [(Text, Maybe Text)] -> UTCTime -> Map.Map Text Text
variablePresetsKQL density pid mf mt allParams currentTime =
  let basePresets = variablePresets density pid mf mt allParams currentTime
      paramsMap = Map.fromList [(k, fromMaybe "" v) | (k, v) <- allParams]
      kqlRemapping = Map.fromList [(k, v) | (k, _) <- allParams, "const-" `T.isPrefixOf` k, not ("-kql" `T.isSuffixOf` k), Just v <- [Map.lookup (k <> "-kql") paramsMap]]
      filteredBase = Map.filterWithKey (\k _ -> not ("-kql" `T.isSuffixOf` k)) basePresets
   in Map.union kqlRemapping filteredBase


-- | First column of each row as a SQL @IN@ list; empty stays valid but matches nothing.
--
-- >>> constantToSQLList [["api/users"], ["api/orders"]]
-- "('api/users', 'api/orders')"
-- >>> constantToSQLList [["foo'bar"]]
-- "('foo''bar')"
-- >>> constantToSQLList []
-- "(SELECT NULL::text WHERE FALSE)"
constantToSQLList :: [[Text]] -> Text
constantToSQLList = \case
  [] -> "(SELECT NULL::text WHERE FALSE)"
  rows -> "(" <> T.intercalate ", " [sqlStringLit v | (v : _) <- rows] <> ")"


-- | Same as 'constantToSQLList' but in KQL literal syntax.
--
-- >>> constantToKQLList [["api/users"], ["api/orders"]]
-- "(\"api/users\", \"api/orders\")"
-- >>> constantToKQLList [["foo\"bar"]]
-- "(\"foo\\\"bar\")"
-- >>> constantToKQLList [["back\\slash"]]
-- "(\"back\\\\slash\")"
-- >>> constantToKQLList []
-- "(\"__EMPTY_CONST__\")"
constantToKQLList :: [[Text]] -> Text
constantToKQLList = \case
  [] -> "(\"__EMPTY_CONST__\")" -- Sentinel value - valid syntax but won't match real data
  rows -> "(" <> T.intercalate ", " [escapeDoubleQuote v | (v : _) <- rows] <> ")"
  where
    escapeDoubleQuote v = "\"" <> T.replace "\"" "\\\"" (T.replace "\\" "\\\\" v) <> "\""


data AudienceFilters = AudienceFilters
  { app :: Maybe Text
  , browser :: Maybe Text
  , os :: Maybe Text
  , device :: Maybe Text
  , errored :: Bool
  }
  deriving stock (Eq, Generic, Show)


-- | Parse audience filter query params; empty-string values collapse to absent.
--
-- >>> audienceFilters [("var-browser", Just "Chrome"), ("var-os", Just ""), ("var-errors", Just "true")]
-- AudienceFilters {app = Nothing, browser = Just "Chrome", os = Nothing, device = Nothing, errored = True}
audienceFilters :: [(Text, Maybe Text)] -> AudienceFilters
audienceFilters params = AudienceFilters (param "app") (param "browser") (param "os") (param "device") (param "errors" == Just "true")
  where
    param = pickedVar params


-- | The value picked for dashboard variable @key@: none when its param is absent, empty or blank.
-- The canvas re-render trigger in 'Pages.Dashboards.widgetCanvas_' repeats this test in JS.
--
-- >>> map (pickedVar [("var-a", Just "x"), ("var-b", Just " "), ("var-c", Just ""), ("var-d", Nothing)]) ["a", "b", "c", "d", "e"]
-- [Just "x",Nothing,Nothing,Nothing,Nothing]
pickedVar :: [(Text, Maybe Text)] -> Text -> Maybe Text
pickedVar params key = mfilter (not . T.null . T.strip) $ join $ lookup ("var-" <> key) params


-- Ordered rules: embedded browser/OS names must not win over their host family.
data AgentRule = AgentContains (NonEmpty Text) | Tablet | AnyAgent


families :: [(Text, [(Text, AgentRule)])]
families =
  [ ("browser", [("Edge", AgentContains ("Edg/" :| ["Edge/", "EdgiOS/", "EdgA/"])), ("Opera", AgentContains ("OPR/" :| ["Opera", "OPiOS/"])), ("Samsung Internet", AgentContains (one "SamsungBrowser")), ("Firefox", AgentContains ("Firefox/" :| ["FxiOS/"])), ("Chrome", AgentContains ("Chrome/" :| ["CriOS/"])), ("Safari", AgentContains (one "Safari/"))])
  , ("os", [("Windows", AgentContains (one "Windows")), ("iOS", AgentContains ("iPhone" :| ["iPad", "iPod"])), ("macOS", AgentContains ("Mac OS X" :| ["Macintosh"])), ("Android", AgentContains (one "Android")), ("ChromeOS", AgentContains (one "CrOS")), ("Linux", AgentContains ("Linux" :| ["X11"]))])
  , ("device", [("Tablet", Tablet), ("Mobile", AgentContains ("Mobile" :| ["iPhone", "iPod"])), ("Desktop", AnyAgent)])
  ]


selections :: AudienceFilters -> [(Text, Text)]
selections f = [(key, value) | (key, Just value) <- [("browser", f.browser), ("os", f.os), ("device", f.device)]]


-- | The same ordered family rules drive session Explorer links.
--
-- >>> audienceKql (AudienceFilters Nothing (Just "Unknown") Nothing Nothing False)
-- "(isempty(attributes.user_agent.original) and isempty(resource.user_agent.original))"
-- >>> audienceKql (AudienceFilters Nothing (Just "Netscape") Nothing Nothing False)
-- "1 == 0"
-- >>> audienceKql (audienceFilters [("var-errors", Just "true")])
-- "(status_code == \"ERROR\" or level matches /^error$/ or attributes.exception.type != null)"
audienceKql :: AudienceFilters -> Text
audienceKql f =
  T.intercalate " and "
    $ ["resource.service.name == " <> kqlQuoted value | value <- toList f.app]
    <> [predicate rules value | (key, rules) <- families, Just value <- [lookup key (selections f)]]
    <> ["(status_code == \"ERROR\" or level matches /^error$/ or attributes.exception.type != null)" | f.errored]
  where
    attribute = "attributes.user_agent.original"
    resource = "resource.user_agent.original"
    predicate rules value
      | value == "Unknown" = "(isempty(" <> attribute <> ") and isempty(" <> resource <> "))"
      | value /= "Other" && isNothing (lookup value rules) = "1 == 0"
      | otherwise = "((isnotempty(" <> attribute <> ") and " <> select attribute <> ") or (isempty(" <> attribute <> ") and isnotempty(" <> resource <> ") and " <> select resource <> "))"
      where
        (before, rest) = break ((== value) . fst) rules
        select field = "(" <> T.intercalate " and " ([test False field rule | (_, rule) <- before] <> [maybe "1 == 1" (test True field . snd) $ listToMaybe rest]) <> ")"
    -- Negation flips each token test and connective (De Morgan).
    test p field (AgentContains tokens) = "(" <> T.intercalate (anyOf p) (has p field <$> toList tokens) <> ")"
    test p _ AnyAgent = bool "1 == 0" "1 == 1" p
    test p field Tablet = "(" <> has p field "iPad" <> anyOf p <> "(" <> has p field "Android" <> anyOf (not p) <> has (not p) field "Mobile" <> "))"
    has p field token = field <> bool " !contains " " contains " p <> kqlQuoted token
    anyOf = bool " and " " or "
