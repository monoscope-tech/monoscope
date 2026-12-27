{-# LANGUAGE OrPatterns #-}

module Pkg.Parser.Stats (
  -- Types
  AggFunction (..),
  SeriesFn (..),
  ArithOp (..),
  ScalarExpr (..),
  Section (..),
  Analysis (..),
  FunnelSpec (..),
  RetentionSpec (..),
  PathsSpec (..),
  Timespan,
  rowFiltersOnly,
  SummarizeByClause (..),
  ByClauseItem (..),
  BinFunction (..),
  SortField (..),
  SortDir (..),
  Sources (..),
  SubjectExpr (..),
  -- Section parsers
  pSummarizeSection,
  pSortSection,
  pTakeSection,
  pExtendSection,
  pProjectSection,
  parseQuery,
  parseQueryToAST,
  transformAST,
  pSource,
  -- Aggregation parsers
  aggFunctionParser,
  namedAggregation,
  pBinFunction,
  pSummarizeByClause,
  pSortField,
  -- KQL function parsers
  pCountIf,
  pDCount,
  pCount,
  pCoalesce,
  pStrcat,
  pIff,
  pCase,
  pRound,
  pToFloat,
  pToInt,
  pToString,
  pPercentileSingle,
  pPercentilesMulti,
  pSubjectExpr,
  pScalarExpr,
  pScalarExprNested,
  -- Utilities
  defaultBinSize,
  extractPercentilesInfo,
  subjectExprToSQL,
  rewriteSectionsForSource,
  collectSubjects,
  traverseAst,
  parseQueryDiagnosed,
  QueryError (..),
  queryErrorText,
  definedNames,
  maxKqlLength,
  seriesLeaves,
  seriesSourceSQL,
  seriesBinsSQL,
  seriesBinnable,
  primaryAlertAggs,
  aggForAlert,
) where

import Control.Lens (Traversal', allOf, foldMapOf, notNullOf, over, set, view)
import Control.Monad.Combinators.Expr (Operator (..), makeExprParser)
import Control.Monad.Combinators.NonEmpty qualified as NE
import Data.Aeson qualified as AE
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.Generics.Product (typed)
import Data.List (lookup, partition)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Builder.Linear (fromText, runBuilder)
import Data.Text.Display (Display, display, displayBuilder, displayPrec)
import Pkg.Deriving (WrappedEnumSC (..))
import Pkg.Duration qualified as Duration
import Pkg.Parser.Expr (CmpOp (..), Expr (..), FieldKey (..), Parser, Subject (..), ToQueryText (..), Values (..), arrayColumns, defaultBinWidth, flattenedMetricsAttributes, knownFieldRoot, kqlTimespanToTimeBucket, metricsFieldUniverse, otelFieldUniverse, pExpr, pSubject, pValues, searchExpr, suggestFieldRoot, unsupportedTimespan)
import Relude hiding (GT, LT, Last, Sum, many, some)
import Text.Megaparsec
import Text.Megaparsec.Char (alphaNumChar, char, digitChar, hspace, space, string)
import Text.Megaparsec.Char.Lexer qualified as L


-- $setup
-- >>> import Text.Megaparsec (parse)
-- >>> import Pkg.Parser.Expr (FieldKey(..))
-- >>> import Pkg.Parser.Expr (ToQueryText(..))
-- >>> import Data.Text (Text)
-- >>> import Pkg.Parser.Stats
-- >>> :set -XOverloadedStrings


-- Default bin size for auto binning if not otherwise specified
defaultBinSize :: Text
defaultBinSize = "5 minutes"


-- | Comma separator with trailing space - common parser pattern
comma :: Parser ()
comma = void $ string "," *> space


-- | Helper to avoid repeating <*> pure Nothing for alias-less aggregations
withoutAlias :: Parser (Maybe Text -> a) -> Parser a
withoutAlias p = p <*> pure Nothing


-- | Simple arithmetic expression for percentile functions
-- Supports: field, field / number, field * number
data SubjectExpr = SubjectExpr Subject (Maybe (Text, Double))
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | Display a SubjectExpr as SQL
subjectExprToSQL :: SubjectExpr -> Text
subjectExprToSQL (SubjectExpr sub Nothing) = display sub
subjectExprToSQL (SubjectExpr sub (Just (op, val))) = "(" <> display sub <> " " <> op <> " " <> show val <> ")"


instance ToQueryText SubjectExpr where
  toQText (SubjectExpr sub Nothing) = toQText sub
  toQText (SubjectExpr sub (Just (op, val))) = toQText sub <> " " <> op <> " " <> show val


-- | Arithmetic operators for scalar expressions
data ArithOp = Mul | Div | Add | Sub
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | Scalar expression that can be a value, aggregation, or arithmetic combination
-- Enables: round(countif(...) * 100.0 / count(), 2)
data ScalarExpr = SVal Values | SAgg AggFunction | SArith ScalarExpr ArithOp ScalarExpr
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


arithOpText :: ArithOp -> Text
arithOpText = \case Mul -> " * "; Div -> " / "; Add -> " + "; Sub -> " - "


-- | Both renderers build once: appending strict 'Text' down a left-nested chain of N terms
-- (@count() + count() + …@) copied its prefix at every level, O(N²).
instance Display ScalarExpr where
  displayPrec p (SVal v) = displayPrec p v
  displayPrec _ (SAgg agg) = displayBuilder $ aggToSqlNoAlias agg
  displayPrec _ (SArith l Div r) = "(" <> displayPrec 0 l <> " / NULLIF(" <> displayPrec 0 r <> ", 0))"
  displayPrec _ (SArith l op r) = "(" <> displayPrec 0 l <> fromText (arithOpText op) <> displayPrec 0 r <> ")"


instance ToQueryText ScalarExpr where
  toQText = runBuilder . go
    where
      go = \case
        SVal v -> fromText (toQText v)
        SAgg agg -> fromText (toQText agg)
        SArith l op r -> go l <> fromText (arithOpText op) <> go r


-- | SQL pattern for simple aggregations: fn((subject)::float)
simpleAggSQL :: Text -> Subject -> Text
simpleAggSQL fn sub = fn <> "((" <> display sub <> ")::float)"


-- | Sketch-based distinct count, valid on both backends.
--
-- KQL's @dcount@ is approximate BY DEFINITION -- that is what its accuracy
-- argument is for -- so exact @COUNT(DISTINCT ...)@ was never the right lowering.
-- It is also the expensive one: it holds every distinct value, per group, for
-- the whole scan. Measured against prod TimeFusion 2026-08-13, grouped by hour
-- over 24h, the exact form took 23.9s and the sketch 15.9s; the gap widens with
-- cardinality and the memory ceiling stops moving at all.
--
-- @approx_count_distinct@ builds the sketch and @distinct_count@ reads the
-- number out of it, on BOTH backends. The sketch/accessor split is not
-- cosmetic: Timescale Toolkit's @approx_count_distinct@ returns a @hyperloglog@,
-- so @approx_count_distinct(x)::float@ is a type error there. Same shape as
-- 'percentileSQL' below.
dcountSQL :: Text -> Text
dcountSQL sub = "distinct_count(approx_count_distinct(" <> sub <> "))::float"


-- | Timescale Toolkit-compatible bounded percentile aggregate.
percentileSQL :: Double -> Text -> Text
percentileSQL pct sub = "COALESCE(approx_percentile(" <> show pct <> ", percentile_agg(CAST(" <> sub <> " AS DOUBLE PRECISION))), 0)::float"


-- | Convert AggFunction to SQL without the AS alias (for use inside other expressions)
aggToSqlNoAlias :: AggFunction -> Text
aggToSqlNoAlias (Count sub _) = "count(" <> display sub <> ")::float"
aggToSqlNoAlias (CountIf cond _) = "COUNT(*) FILTER (WHERE " <> display cond <> ")::float"
aggToSqlNoAlias (DCount sub _ _) = dcountSQL (display sub)
aggToSqlNoAlias (Sum sub _) = simpleAggSQL "sum" sub
aggToSqlNoAlias (Avg sub _) = simpleAggSQL "avg" sub
aggToSqlNoAlias (Min sub _) = simpleAggSQL "min" sub
aggToSqlNoAlias (Max sub _) = simpleAggSQL "max" sub
aggToSqlNoAlias (Median sub _) = simpleAggSQL "median" sub
aggToSqlNoAlias (Stdev sub _) = simpleAggSQL "stdev" sub
aggToSqlNoAlias (Range sub _) = "(max((" <> display sub <> ")::float) - min((" <> display sub <> ")::float))"
-- A CASE, not FILTER (WHERE …): TimeFusion fails to plan a FILTER over a variant @->>@.
-- No COALESCE: a bin no series contributes to is no data, not a measured 0.
aggToSqlNoAlias (Series fn sub predM _) = "sum(" <> maybe id (\p c -> "CASE WHEN " <> display p <> " THEN " <> c <> " END") predM (seriesCol fn sub) <> ")::float"
aggToSqlNoAlias (P50 sub _) = percentileSQL 0.50 (display sub)
aggToSqlNoAlias (P75 sub _) = percentileSQL 0.75 (display sub)
aggToSqlNoAlias (P90 sub _) = percentileSQL 0.90 (display sub)
aggToSqlNoAlias (P95 sub _) = percentileSQL 0.95 (display sub)
aggToSqlNoAlias (P99 sub _) = percentileSQL 0.99 (display sub)
aggToSqlNoAlias (P100 sub _) = percentileSQL 1 (display sub)
aggToSqlNoAlias (Percentile subExpr pct _) = percentileSQL (pct / 100.0) (subjectExprToSQL subExpr)
aggToSqlNoAlias (Percentiles subExpr pcts _) = percentileSQL (fromMaybe 50.0 (listToMaybe pcts) / 100.0) (subjectExprToSQL subExpr)
aggToSqlNoAlias (Coalesce exprs _) = "COALESCE(" <> T.intercalate ", " (map display exprs) <> ")"
aggToSqlNoAlias (Strcat exprs _) = "CONCAT(" <> T.intercalate ", " (map display exprs) <> ")"
aggToSqlNoAlias (Iff cond thenVal elseVal _) = "CASE WHEN " <> display cond <> " THEN " <> display thenVal <> " ELSE " <> display elseVal <> " END"
aggToSqlNoAlias (Case pairs defaultVal _) = "CASE " <> foldMap (\(c, v) -> "WHEN " <> display c <> " THEN " <> display v <> " ") pairs <> "ELSE " <> display defaultVal <> " END"
aggToSqlNoAlias (Round val decimals _) = "ROUND((" <> display val <> ")::numeric, " <> display decimals <> ")::float"
aggToSqlNoAlias (ToFloat val _) = "(" <> display val <> ")::float"
aggToSqlNoAlias (ToInt val _) = "(" <> display val <> ")::integer"
aggToSqlNoAlias (ToString val _) = "(" <> display val <> ")::text"
aggToSqlNoAlias (Plain sub _) = display sub
aggToSqlNoAlias (ArithExpr expr _) = "(" <> display expr <> ")::float"


-- | SQL expression for an aggregate inside a monitor alert query (no alias).
-- Multi-quantile @percentiles(x, p1, ..., pk)@ evaluates the extreme quantile
-- in the alert's trigger direction (max for above-threshold, min for below)
-- instead of silently collapsing to the first quantile.
--
-- >>> let p = Percentiles (SubjectExpr (Subject "duration" "duration" []) Nothing) [50, 95, 99] Nothing
-- >>> (aggForAlert False p == percentileSQL 0.99 "duration", aggForAlert True p == percentileSQL 0.5 "duration")
-- (True,True)
aggForAlert :: Bool -> AggFunction -> Text
aggForAlert alertBelow = \case
  Percentiles subExpr (p : ps) _ ->
    percentileSQL (foldl' (bool max min alertBelow) p ps / 100.0) (subjectExprToSQL subExpr)
  agg -> aggToSqlNoAlias agg


-- | Primary measures for a monitor alert query: drops raw helper aggregates
-- that were inlined into a post-summarize @extend@ (e.g. @hits@ and @total@
-- when @extend hit_pct = 100.0 * hits / total@ is present), so @GREATEST(...)@
-- evaluates @hit_pct@ rather than raw counts against a percentage threshold.
--
-- >>> let Right secs = parseQueryToAST "metrics | summarize hits = count(), total = sum(value) | extend hit_pct = 100.0 * hits / total"
-- >>> [map aggName (primaryAlertAggs aggs) | SummarizeCommand aggs _ <- secs]
-- [["hit_pct"]]
-- >>> let Right secs2 = parseQueryToAST "metrics | summarize hits = count(), total = sum(value) | extend hit_pct = round(100.0 * hits / total, 2)"
-- >>> [map aggName (primaryAlertAggs aggs) | SummarizeCommand aggs _ <- secs2]
-- [["hit_pct"]]
primaryAlertAggs :: [AggFunction] -> [AggFunction]
primaryAlertAggs aggs = case filter (\a -> aggToSqlNoAlias a `S.notMember` helpers) aggs of
  [] -> aggs
  ps -> ps
  where
    helpers = S.fromList [aggToSqlNoAlias h | a <- aggs, h <- inlinedSubAggs a]
    inlinedSubAggs = foldMapOf aggScalars go
    go = \case
      SAgg a -> a : inlinedSubAggs a
      SArith l _ r -> go l <> go r
      SVal _ -> []


data AggFunction
  = Count Subject (Maybe Text) -- Optional field and alias
  | CountIf Expr (Maybe Text) -- Count with condition (KQL countif)
  | DCount Subject (Maybe Int) (Maybe Text) -- Distinct count with optional accuracy (0-4)
  | P50 Subject (Maybe Text)
  | P75 Subject (Maybe Text)
  | P90 Subject (Maybe Text)
  | P95 Subject (Maybe Text)
  | P99 Subject (Maybe Text)
  | P100 Subject (Maybe Text)
  | Percentile SubjectExpr Double (Maybe Text) -- subject expr, single percentile value, optional alias
  | Percentiles SubjectExpr [Double] (Maybe Text) -- subject expr, percentile values, optional alias
  | Sum Subject (Maybe Text)
  | Avg Subject (Maybe Text)
  | Min Subject (Maybe Text)
  | Max Subject (Maybe Text)
  | Median Subject (Maybe Text)
  | Stdev Subject (Maybe Text)
  | Range Subject (Maybe Text)
  | -- | Counter-aware per-series aggregations over the metrics table; see 'seriesSourceSQL'.
    -- The predicate (@rateif@/@increaseif@/@lastif@) picks which series are summed.
    Series SeriesFn Subject (Maybe Expr) (Maybe Text)
  | -- Scalar functions that can be used in aggregations (Microsoft KQL compatible)
    Coalesce [Values] (Maybe Text) -- coalesce(expr1, expr2, ...) - variadic, returns first non-null
  | Strcat [Values] (Maybe Text) -- strcat(expr1, expr2, ...) - concatenate any scalar expressions
  | Iff Expr Values Values (Maybe Text) -- iff(condition, then_expr, else_expr)
  | Case [(Expr, Values)] Values (Maybe Text) -- case(pred1, val1, pred2, val2, ..., else)
  | -- Type casting and formatting functions (Microsoft KQL compatible)
    Round ScalarExpr Values (Maybe Text) -- round(value, decimals) - value can be nested agg
  | ToFloat ScalarExpr (Maybe Text) -- tofloat(value) - convert to float
  | ToInt ScalarExpr (Maybe Text) -- toint(value) - convert to integer
  | ToString ScalarExpr (Maybe Text) -- tostring(value) - convert to text
  | Plain Subject (Maybe Text)
  | ArithExpr ScalarExpr (Maybe Text) -- Arithmetic on aggregations: count() / 5.0
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data SeriesFn = Rate | Increase | Last
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON, Display) via WrappedEnumSC 'Nothing "" SeriesFn


-- | Column of the series subquery that carries one point's contribution to a
-- 'Series' aggregation; the outer query only ever sums it.
seriesCol :: SeriesFn -> Subject -> Text
seriesCol fn (Subject entire _ _) = "__" <> display fn <> "_" <> T.toLower (T.map (\c -> if isAlphaNum c then c else '_') entire)


-- | Every 'Series' aggregation inside an aggregation, including under arithmetic.
seriesLeaves :: AggFunction -> [(SeriesFn, Subject)]
seriesLeaves = \case
  Series fn s _ _ -> [(fn, s)]
  a -> foldMapOf aggScalars scalar a
  where
    scalar = \case
      SAgg a -> seriesLeaves a
      SArith a _ b -> scalar a <> scalar b
      SVal _ -> []


-- | The scalar expressions an aggregation wraps (round/tofloat/toint/tostring and
-- arithmetic). Exhaustive, so a new wrapping constructor cannot be missed.
aggScalars :: Traversal' AggFunction ScalarExpr
aggScalars f = \case
  Round e d t -> (\e' -> Round e' d t) <$> f e
  ToFloat e t -> (`ToFloat` t) <$> f e
  ToInt e t -> (`ToInt` t) <$> f e
  ToString e t -> (`ToString` t) <$> f e
  ArithExpr e t -> (`ArithExpr` t) <$> f e
  a@Series{} -> pure a
  a@Count{} -> pure a
  a@CountIf{} -> pure a
  a@DCount{} -> pure a
  a@P50{} -> pure a
  a@P75{} -> pure a
  a@P90{} -> pure a
  a@P95{} -> pure a
  a@P99{} -> pure a
  a@P100{} -> pure a
  a@Percentile{} -> pure a
  a@Percentiles{} -> pure a
  a@Sum{} -> pure a
  a@Avg{} -> pure a
  a@Min{} -> pure a
  a@Max{} -> pure a
  a@Median{} -> pure a
  a@Stdev{} -> pure a
  a@Range{} -> pure a
  a@Coalesce{} -> pure a
  a@Strcat{} -> pure a
  a@Iff{} -> pure a
  a@Case{} -> pure a
  a@Plain{} -> pure a


-- | Whether an aggregation is unfiltered series aggregations alone, under
-- arithmetic with numbers: 'seriesBinsSQL' rows are bins, so nothing else (an
-- @…if@ predicate included) may read them.
seriesBinnable :: AggFunction -> Bool
seriesBinnable = \case
  Series _ _ predM _ -> isNothing predM
  a -> notNullOf aggScalars a && allOf aggScalars scalar a
  where
    scalar = \case
      SAgg a -> seriesBinnable a
      SArith a _ b -> scalar a && scalar b
      SVal (Num _) -> True
      SVal _ -> False


-- | The FROM source a summarize with 'Series' aggregations reads instead of the
-- metrics table. It keeps every row and adds, per leaf, a column whose plain
-- @sum@ over any grouping is the per-series answer summed across series:
--
-- * @increase@: the point's increment over the previous point of its series
--   (@series_id@, ordered by time) — a drop is a counter reset, so the new value
--   is the increment; DELTA points are their own increment.
-- * @rate@: that increment divided by the series' time base in the bin,
--   @GREATEST(bin seconds, sum of point gaps)@. The gap sum keeps a bin narrower
--   than the export interval at the true rate (not a multiple of it); the bin
--   width keeps a series that covers only part of a bin (a restart) from
--   overstating it.
-- * @last@: the series' newest value in the bin.
--
-- The previous point comes from @innerWhere@, which reaches back before the
-- range, so a bin's first point still has a predecessor; @inRange@ then drops
-- those lookback rows before the per-bin windows are taken.
--
-- >>> let Right a = parse aggFunctionParser "" "rate(value)"
-- >>> seriesSourceSQL (Just "time_bucket('10 seconds', timestamp)") (Just 10) "otel_metrics" "w" "r" (seriesLeaves a)
-- "(SELECT *, (CASE WHEN aggregation_temporality = 'DELTA' THEN value WHEN __prev_rate_value IS NULL THEN NULL WHEN value < __prev_rate_value THEN value ELSE value - __prev_rate_value END) / GREATEST(10.0, SUM(CAST(extract(epoch from timestamp) AS DOUBLE PRECISION) - CASE WHEN aggregation_temporality = 'DELTA' THEN COALESCE(CAST(extract(epoch from start_timestamp) AS DOUBLE PRECISION), __prev_ts) ELSE __prev_ts END) OVER (PARTITION BY series_id, time_bucket('10 seconds', timestamp))) AS __rate_value FROM (SELECT *, LAG(CAST(extract(epoch from timestamp) AS DOUBLE PRECISION)) OVER (PARTITION BY series_id ORDER BY timestamp) AS __prev_ts, LAG(value) OVER (PARTITION BY series_id ORDER BY timestamp) AS __prev_rate_value FROM otel_metrics WHERE w) AS __series_points WHERE r) AS otel_metrics"
seriesSourceSQL :: Maybe Text -> Maybe Double -> Text -> Text -> Text -> [(SeriesFn, Subject)] -> Text
seriesSourceSQL _ _ table _ _ [] = table
seriesSourceSQL bucketM binSecondsM table innerWhere inRange (ordNub -> leaves) =
  "(SELECT *, " <> T.intercalate ", " (map contribution leaves) <> " FROM (SELECT " <> T.intercalate ", " ("*" : lags) <> " FROM " <> table <> " WHERE " <> innerWhere <> ") AS __series_points WHERE " <> inRange <> ") AS " <> table
  where
    lags = [lagTs | Rate `elem` map fst leaves] <> map lag (ordNub [s | (fn, s) <- leaves, fn /= Last])
    series = "PARTITION BY series_id ORDER BY timestamp"
    part = "PARTITION BY series_id" <> foldMap (", " <>) bucketM
    lagTs = "LAG(" <> epochSecs "timestamp" <> ") OVER (" <> series <> ") AS __prev_ts"
    prev s = "__prev" <> T.drop 1 (seriesCol Rate s)
    lag s = "LAG(" <> display s <> ") OVER (" <> series <> ") AS " <> prev s
    inc s = let v = display s in counterIncrease v v v (prev s)
    gap = epochSecs "timestamp" <> " - CASE WHEN " <> isDelta <> " THEN COALESCE(" <> epochSecs "start_timestamp" <> ", __prev_ts) ELSE __prev_ts END"
    timeBase = "SUM(" <> gap <> ") OVER (" <> part <> ")"
    contribution (fn, s) =
      ( case fn of
          Increase -> inc s
          Rate -> "(" <> inc s <> ") / " <> maybe ("NULLIF(" <> timeBase <> ", 0)") (\b -> "GREATEST(" <> show b <> ", " <> timeBase <> ")") binSecondsM
          Last -> "CASE WHEN ROW_NUMBER() OVER (" <> part <> " ORDER BY timestamp DESC) = 1 THEN " <> display s <> " END"
      )
        <> " AS "
        <> seriesCol fn s


-- | 'seriesSourceSQL' for binned rate/increase alone, reading one row per series
-- and @cell@ (a bucket dividing the bin) instead of every point, so TimeFusion
-- answers its inner aggregate from its per-series rollup. A cell's increase is its
-- @max@ less the previous cell's @max@ (a monotonic counter's max is its last
-- value, or its peak before a reset); a first value below that previous max means
-- the counter reset before the cell, so the whole max is the increase. Totals
-- equal the per-point answer; increments a series makes after a reset in the same
-- cell land in the next cell, and a series that resets twice within one cell
-- loses the middle run. Gaps between the cells' newest points telescope to the
-- per-point time base. A plain @by@ column is grouped per cell; a series'
-- attributes never change (@series_id@ hashes them), so a @by@ over them joins each
-- series' attributes to its cells, read with @attrsWhere@ (TimeFusion's daily
-- attributes tier serves that lookup). 'Nothing' for any other @by@ column, or for
-- @last@, which a max cannot answer.
--
-- >>> let Right a = parse aggFunctionParser "" "rate(value)"
-- >>> seriesBinsSQL "time_bucket('5 minutes', timestamp)" "time_bucket('30 minutes', timestamp)" 1800 ["metric_name"] "otel_metrics" "w" "aw" (seriesLeaves a)
-- Just "(SELECT *, (CASE WHEN aggregation_temporality = 'DELTA' THEN __sum_value WHEN __prev_value IS NULL THEN NULL WHEN __first_value < __prev_value THEN __max_value ELSE __max_value - __prev_value END) / GREATEST(1800.0, SUM(CAST(extract(epoch from timestamp) AS DOUBLE PRECISION) - CAST(extract(epoch from __prev_ts) AS DOUBLE PRECISION)) OVER (PARTITION BY series_id, time_bucket('30 minutes', timestamp))) AS __rate_value FROM (SELECT *, __last_ts AS timestamp, LAG(__last_ts) OVER (PARTITION BY series_id ORDER BY __last_ts) AS __prev_ts, LAG(__max_value) OVER (PARTITION BY series_id ORDER BY __last_ts) AS __prev_value FROM (SELECT series_id, aggregation_temporality, metric_name, max(timestamp) AS __last_ts, max(value) AS __max_value, first_value(value ORDER BY timestamp) AS __first_value, sum(value) AS __sum_value FROM otel_metrics WHERE w GROUP BY time_bucket('5 minutes', timestamp), series_id, aggregation_temporality, metric_name) AS __series_cells) AS __series_points) AS otel_metrics"
-- >>> snd . T.breakOn "AS __series_cells" <$> seriesBinsSQL "c" "b" 60 ["attributes->'k8s'->>'pod'", "metric_name"] "otel_metrics" "w" "aw" (seriesLeaves a)
-- Just "AS __series_cells JOIN (SELECT series_id, first_value(attributes) AS attributes FROM (SELECT series_id, attributes FROM otel_metrics WHERE aw GROUP BY series_id, attributes) AS __attrs GROUP BY series_id) AS __series_attrs USING (series_id)) AS __series_points) AS otel_metrics"
-- >>> [isJust $ seriesBinsSQL "c" "b" 60 [col] "otel_metrics" "w" "aw" (seriesLeaves a) | col <- ["variant_to_json(attributes)->>'t'", "resource->>'t'", "COALESCE(attributes->>'t', 'x')"]]
-- [True,False,False]
seriesBinsSQL :: Text -> Text -> Double -> [Text] -> Text -> Text -> Text -> [(SeriesFn, Subject)] -> Maybe Text
seriesBinsSQL cell bucket binSeconds groupCols table innerWhere attrsWhere (ordNub -> leaves) = do
  guard $ not (null leaves) && all (T.all (\c -> isAlphaNum c || c == '_')) plainCols
  contributions <- traverse contribution leaves
  pure $ "(SELECT *, " <> T.intercalate ", " contributions <> " FROM (SELECT *, __last_ts AS timestamp, " <> T.intercalate ", " lags <> " FROM (SELECT " <> T.intercalate ", " (keys <> ["max(timestamp) AS __last_ts"] <> concatMap states subjects) <> " FROM " <> table <> " WHERE " <> innerWhere <> " GROUP BY " <> T.intercalate ", " (cell : keys) <> ") AS __series_cells" <> memptyIfTrue (null attrCols) attrsJoin <> ") AS __series_points) AS " <> table
  where
    subjects = ordNub (map snd leaves)
    (attrCols, plainCols) = partition attributePath groupCols
    keys = ordNub $ ["series_id", "aggregation_temporality"] <> plainCols
    -- Grouped by attributes first: TimeFusion's tier holds them as a dimension.
    attrsJoin = " JOIN (SELECT series_id, " <> "first_value(attributes)" <> " AS attributes FROM (SELECT series_id, attributes FROM " <> table <> " WHERE " <> attrsWhere <> " GROUP BY series_id, attributes) AS __attrs GROUP BY series_id) AS __series_attrs USING (series_id)"
    col = seriesStateCol
    firstOf v = "first_value(" <> v <> " ORDER BY timestamp)"
    states s = let v = display s in ["max(" <> v <> ") AS " <> col "max" s, firstOf v <> " AS " <> col "first" s, "sum(" <> v <> ") AS " <> col "sum" s]
    lagOf c = "LAG(" <> c <> ") OVER (PARTITION BY series_id ORDER BY __last_ts)"
    lags = (lagOf "__last_ts" <> " AS __prev_ts") : [lagOf (col "max" s) <> " AS " <> col "prev" s | s <- subjects]
    inc s = counterIncrease (col "sum" s) (col "first" s) (col "max" s) (col "prev" s)
    timeBase = "SUM(" <> epochSecs "timestamp" <> " - " <> epochSecs "__prev_ts" <> ") OVER (PARTITION BY series_id, " <> bucket <> ")"
    contribution (fn, s) =
      (<> (" AS " <> seriesCol fn s)) <$> case fn of
        Increase -> Just (inc s)
        Rate -> Just $ "(" <> inc s <> ") / GREATEST(" <> show binSeconds <> ", " <> timeBase <> ")"
        Last -> Nothing


-- | Whether a @by@ column reads nothing but a series' attributes, e.g.
-- @attributes->'k8s'->>'pod'@ or TimeFusion's @variant_to_json(attributes)->>'t'@.
attributePath :: Text -> Bool
attributePath c = any steps $ asum [T.stripPrefix p c | p <- ["variant_to_json(attributes)", "attributes"]]
  where
    steps r = case T.stripPrefix "->>'" r <|> T.stripPrefix "->'" r of
      Just (T.breakOn "'" -> (_, T.uncons -> Just (_, rest))) -> T.null rest || steps rest
      _ -> False


-- | A per-series state column of the series subqueries, e.g. @__prev_value@.
seriesStateCol :: Text -> Subject -> Text
seriesStateCol tag s = "__" <> tag <> T.drop 6 (seriesCol Rate s)


epochSecs :: Text -> Text
epochSecs c = "CAST(extract(epoch from " <> c <> ") AS DOUBLE PRECISION)"


isDelta :: Text
isDelta = "aggregation_temporality = 'DELTA'"


-- | A counter's increment to @cur@ from the series' previous reading @prev@: a
-- @lead@ (first) reading below @prev@ is a reset, so @cur@ counts whole; DELTA points
-- carry their own increment @delta@.
counterIncrease :: Text -> Text -> Text -> Text -> Text
counterIncrease delta lead cur prev =
  "CASE WHEN " <> isDelta <> " THEN " <> delta <> " WHEN " <> prev <> " IS NULL THEN NULL WHEN " <> lead <> " < " <> prev <> " THEN " <> cur <> " ELSE " <> cur <> " - " <> prev <> " END"


data BinFunction
  = Bin Subject Text
  | BinAuto Subject -- uses defaultBinSize
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | Items that can appear in a summarize by clause
data ByClauseItem
  = BySubject Subject -- Simple field like status_code
  | ByBinFunc BinFunction -- bin_auto(timestamp) or bin(timestamp, 60)
  | ByScalarFunc AggFunction -- Scalar expressions like coalesce(tostring(x), "default")
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


newtype SummarizeByClause = SummarizeByClause [ByClauseItem]
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Sources = SSpans | SMetrics
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | TimeFusion lowerings. Metrics: JSON columns are variants, so wrap them in
-- @variant_to_json@ before the JSON-path operators. Any source: a bare-wildcard equality on
-- a native array column ('arrayColumns') becomes @array_has@, ~2.3x faster than the jsonpath
-- form. Equality only — @!=@ / @in@ / regex quantify differently over the elements.
--
-- >>> let tf = fmap (rewriteSectionsForSource Nothing) . parseQueryToAST
-- >>> tf "hashes[*] == \"x\""
-- Right [Search (ArrayHas "hashes" "x")]
--
-- Anything else — other operators, a nested path, a non-array column, a non-string value — is untouched:
--
-- >>> all (\q -> isRight (parseQueryToAST q) && tf q == parseQueryToAST q) ["hashes[*] != \"x\"", "hashes[*] in (\"x\")", "hashes[*].k == \"x\"", "events[*] == \"x\"", "hashes[*] == 1"]
-- True
--
-- A metrics subject with no flattened column of its own on @otel_metrics@ reads the JSON
-- column: it used to borrow the spans column name (@attributes___db___namespace@), which
-- @otel_metrics@ does not have.
--
-- >>> let metrics = fmap (rewriteSectionsForSource (Just SMetrics)) . parseQueryToAST
-- >>> map (fmap (fmap display . (\case [Search (Cmp _ s _)] -> Just s; _ -> Nothing)) . metrics) ["attributes.db.namespace == \"x\"", "attributes.db.system.name == \"x\"", "resource.host.name == \"x\""]
-- [Right (Just "variant_to_json(attributes)->'db'->>'namespace'"),Right (Just "attributes___db___system___name"),Right (Just "resource___host___name")]
rewriteSectionsForSource :: Maybe Sources -> [Section] -> [Section]
rewriteSectionsForSource src = runIdentity . traverseAst (Identity . subject) (const pass) arrays
  where
    arrays = \case
      Cmp Eq (Subject _ col [ArrayWildcard ""]) (Str v) | S.member col arrayColumns -> ArrayHas col v
      e -> e
    subject = case src of
      Just SMetrics -> \case
        s@(Subject entire root keys)
          | entire `S.member` flattenedMetricsAttributes -> Subject entire (T.replace "." "___" entire) []
          | root `elem` ["attributes", "resource"] -> Subject entire ("variant_to_json(" <> root <> ")") keys
          | otherwise -> s
      Just SSpans -> id
      Nothing -> id


-- | Effectful walk over every Subject reachable from a Section list, visiting each Values node
-- with @visit@ and applying a pure bottom-up Expr rewrite to each rebuilt predicate;
-- 'rewriteSectionsForSource' (rewrite) and 'collectSubjects' (gather) are both derived from this single traversal. Hand-rolled because generic-lens 'types' overflows
-- GHC's reduction depth on this AST (Values/Expr mutual recursion). Any new
-- Subject-bearing constructor needs its case added here.
traverseAst :: forall m. Applicative m => (Subject -> m Subject) -> (Values -> m ()) -> (Expr -> Expr) -> [Section] -> m [Section]
traverseAst f visit g = traverse goSec
  where
    goSec = \case
      Search e -> Search <$> goE e
      WhereClause e -> WhereClause <$> goE e
      HavingClause e -> HavingClause <$> goE e
      SummarizeCommand aggs by -> SummarizeCommand <$> traverse goAgg aggs <*> traverse goBy by
      ExtendCommand kvs -> ExtendCommand <$> traverse (traverse goAgg) kvs
      ProjectCommand kvs -> ProjectCommand <$> traverse (traverse goAgg) kvs
      SortCommand fs -> SortCommand <$> traverse (\(SortField s d) -> flip SortField d <$> f s) fs
      s@TakeCommand{} -> pure s
      s@Source{} -> pure s
      Analyze a ->
        Analyze <$> case a of
          Funnel x -> (\b ss sc bd -> Funnel x{by = b, steps = ss, scope = sc, breakdown = bd}) <$> traverse f x.by <*> traverse goE x.steps <*> traverse f x.scope <*> traverse f x.breakdown
          Retention x -> (\b s0 r -> Retention x{by = b, start = s0, returning = r}) <$> traverse f x.by <*> goE x.start <*> goE x.returning
          Paths x -> (\b n fr -> Paths x{by = b, node = n, from = fr}) <$> traverse f x.by <*> f x.node <*> traverse goE x.from
    sv :: (Subject -> Values -> a) -> Subject -> Values -> m a
    sv c s v = c <$> f s <*> goV v
    st :: (Subject -> t -> a) -> Subject -> t -> m a
    st c s t = flip c t <$> f s
    goE =
      fmap g . \case
        Cmp op s v -> sv (Cmp op) s v
        Match op s v -> sv (Match op) s v
        Regex mode s t -> st (Regex mode) s t
        Paren e -> Paren <$> goE e
        And a b -> And <$> goE a <*> goE b
        Or a b -> Or <$> goE a <*> goE b
        ValCmp op a b -> ValCmp op <$> goV a <*> goV b
        BoolFunc v -> BoolFunc <$> goV v
        e@ArrayHas{} -> pure e
        -- Its columns are checked like any subject; the node stays, since it renders its own SQL.
        FreeText t -> FreeText t <$ goE (searchExpr t)
    goV x = (visit x *>) $ case x of
      Field s -> Field <$> f s
      List vs -> List <$> traverse goV vs
      ScalarFunc n args -> ScalarFunc n <$> traverse goV args
      _ -> pure x
    goSE (SubjectExpr s p) = flip SubjectExpr p <$> f s
    goScalar = \case
      SVal v -> SVal <$> goV v
      SAgg a -> SAgg <$> goAgg a
      SArith a o b -> SArith <$> goScalar a <*> pure o <*> goScalar b
    goAgg = \case
      Count s t -> st Count s t
      CountIf e t -> flip CountIf t <$> goE e
      DCount s a t -> (\s' -> DCount s' a t) <$> f s
      P50 s t -> st P50 s t
      P75 s t -> st P75 s t
      P90 s t -> st P90 s t
      P95 s t -> st P95 s t
      P99 s t -> st P99 s t
      P100 s t -> st P100 s t
      Percentile se d t -> (\se' -> Percentile se' d t) <$> goSE se
      Percentiles se ds t -> (\se' -> Percentiles se' ds t) <$> goSE se
      Sum s t -> st Sum s t
      Avg s t -> st Avg s t
      Min s t -> st Min s t
      Max s t -> st Max s t
      Median s t -> st Median s t
      Stdev s t -> st Stdev s t
      Range s t -> st Range s t
      Series fn s p t -> (\s' p' -> Series fn s' p' t) <$> f s <*> traverse goE p
      Coalesce vs t -> flip Coalesce t <$> traverse goV vs
      Strcat vs t -> flip Strcat t <$> traverse goV vs
      Iff e a b t -> (\e' a' b' -> Iff e' a' b' t) <$> goE e <*> goV a <*> goV b
      Case ps el t -> (\ps' el' -> Case ps' el' t) <$> traverse (\(e, v) -> (,) <$> goE e <*> goV v) ps <*> goV el
      Round se v t -> (\se' v' -> Round se' v' t) <$> goScalar se <*> goV v
      ToFloat se t -> flip ToFloat t <$> goScalar se
      ToInt se t -> flip ToInt t <$> goScalar se
      ToString se t -> flip ToString t <$> goScalar se
      Plain s t -> st Plain s t
      ArithExpr se t -> flip ArithExpr t <$> goScalar se
    goBy (SummarizeByClause items) = SummarizeByClause <$> traverse goItem items
    goItem = \case
      BySubject s -> BySubject <$> f s
      ByBinFunc (Bin s t) -> ByBinFunc . flip Bin t <$> f s
      ByBinFunc (BinAuto s) -> ByBinFunc . BinAuto <$> f s
      ByScalarFunc a -> ByScalarFunc <$> goAgg a


-- | Every Subject a Section list references, in traversal order.
--
-- >>> fmap collectSubjects (parseQueryToAST "name==\"a\" | summarize count(*) by kind")
-- Right [Subject "name" "name" [],Subject "*" "*" [],Subject "kind" "kind" []]
collectSubjects :: [Section] -> [Subject]
collectSubjects = getConst . traverseAst (\s -> Const [s]) (const pass) id


-- | Parse a numeric value (float or int) for percentile values
pNumericValue :: Parser Double
pNumericValue = try L.float <|> (fromIntegral <$> (L.decimal :: Parser Int))


-- | Parse a subject expression: field, field / number, field * number
-- >>> parse pSubjectExpr "" "duration"
-- Right (SubjectExpr (Subject "duration" "duration" []) Nothing)
-- >>> parse pSubjectExpr "" "duration / 1e6"
-- Right (SubjectExpr (Subject "duration" "duration" []) (Just ("/",1000000.0)))
pSubjectExpr :: Parser SubjectExpr
pSubjectExpr = SubjectExpr <$> pSubject <*> optional ((,) <$> (space *> (string "/" <|> string "*") <* space) <*> pNumericValue)


-- | Parse percentile(expr, percentile) - single percentile (Microsoft KQL syntax)
-- >>> parse pPercentileSingle "" "percentile(duration, 95)"
-- Right (Percentile (SubjectExpr (Subject "duration" "duration" []) Nothing) 95.0 Nothing)
-- >>> parse pPercentileSingle "" "percentile(duration / 1e6, 95)"
-- Right (Percentile (SubjectExpr (Subject "duration" "duration" []) (Just ("/",1000000.0))) 95.0 Nothing)
-- >>> parse pPercentileSingle "" "percentile(duration, 150)"
-- Left ...
pPercentileSingle :: Parser AggFunction
pPercentileSingle = do
  subExpr <- string "percentile(" *> pSubjectExpr <* comma
  pct <- pNumericValue <* string ")"
  when (pct < 0 || pct > 100) $ fail "percentile value must be between 0 and 100"
  pure $ Percentile subExpr pct Nothing


-- | Parse percentiles(expr, p1, p2, ...) - multiple percentiles (Microsoft KQL syntax)
-- >>> parse pPercentilesMulti "" "percentiles(duration, 50, 75, 90, 95)"
-- Right (Percentiles (SubjectExpr (Subject "duration" "duration" []) Nothing) [50.0,75.0,90.0,95.0] Nothing)
-- >>> parse pPercentilesMulti "" "percentiles(duration / 1e6, 50, 75, 90, 95)"
-- Right (Percentiles (SubjectExpr (Subject "duration" "duration" []) (Just ("/",1000000.0))) [50.0,75.0,90.0,95.0] Nothing)
-- >>> parse pPercentilesMulti "" "percentiles(duration, 50, 150)"
-- Left ...
pPercentilesMulti :: Parser AggFunction
pPercentilesMulti = do
  subExpr <- string "percentiles(" *> pSubjectExpr <* comma
  pcts <- pNumericValue `sepBy1` comma <* string ")"
  when (any (\p -> p < 0 || p > 100) pcts) $ fail "percentile value must be between 0 and 100"
  pure $ Percentiles subExpr pcts Nothing


-- | Parse countif(predicate) - count with a filter condition
-- Microsoft KQL: countif(predicate)
-- >>> parse pCountIf "" "countif(status_code == \"ERROR\")"
-- Right (CountIf (Cmp Eq (Subject "status_code" "status_code" []) (Str "ERROR")) Nothing)
pCountIf :: Parser AggFunction
pCountIf = withoutAlias $ CountIf <$> (string "countif(" *> pExpr <* string ")")


-- | @rateif@/@increaseif@/@lastif(field, predicate)@: the series aggregation over
-- only the series the predicate selects (Kusto's @sumif@ shape).
-- >>> parse (pSeriesIf Rate) "" "rateif(value, metric_name == \"hits\")"
-- Right (Series Rate (Subject "value" "value" []) (Just (Cmp Eq (Subject "metric_name" "metric_name" []) (Str "hits"))) Nothing)
pSeriesIf :: SeriesFn -> Parser AggFunction
pSeriesIf fn = withoutAlias $ Series fn <$> (string (display fn <> "if(") *> pSubject <* comma) <*> (Just <$> pExpr <* string ")")


-- | Parse dcount(expr [, accuracy]) - distinct count with optional accuracy
-- Microsoft KQL: dcount(expr [, accuracy]) where accuracy is 0-4
-- >>> parse pDCount "" "dcount(user_id)"
-- Right (DCount (Subject "user_id" "user_id" []) Nothing Nothing)
-- >>> parse pDCount "" "dcount(user_id, 2)"
-- Right (DCount (Subject "user_id" "user_id" []) (Just 2) Nothing)
-- >>> parse pDCount "" "dcount(user_id, 5)"
-- Left ...
pDCount :: Parser AggFunction
pDCount = do
  sub <- string "dcount(" *> pSubject
  accM <- optional (comma *> (L.decimal :: Parser Int)) <* string ")"
  whenJust accM \acc -> when (acc < 0 || acc > 4) $ fail "dcount accuracy must be 0-4 per KQL spec"
  pure $ DCount sub accM Nothing


-- | Parse a scalar expression (field reference or literal value)
-- Used by iff, case, coalesce, strcat for flexible value parsing
-- Field references are wrapped in Field constructor to output as column names (not quoted strings)
-- Note: try is needed because pValues has a catch-all that may consume delimiters before failing
pScalarExpr :: Parser Values
pScalarExpr = try pValues <|> (Field <$> pSubject)


-- | Base aggregation parsers shared between aggFunctionParser and pScalarExprNested
-- Excludes type-casting functions (round/tofloat/toint/tostring) to allow nesting
baseAggParsers :: [Parser AggFunction]
baseAggParsers =
  [ pSimpleAgg "sum" Sum
  , pPercentilesMulti -- percentiles commits to enforce range validation (0-100)
  , pPercentileSingle -- percentile commits to enforce range validation (0-100)
  , pSimpleAgg "p50" P50
  , pSimpleAgg "p75" P75
  , pSimpleAgg "p90" P90
  , pSimpleAgg "p95" P95
  , pSimpleAgg "p99" P99
  , pSimpleAgg "p100" P100
  , try pCountIf -- countif must come before count
  , pDCount -- dcount commits to enforce accuracy validation (0-4)
  , try pCount
  , pCoalesce -- coalesce commits to enforce minimum 2 arguments validation
  , try pStrcat
  , try pIff
  , try pCase
  , pSimpleAgg "avg" Avg
  , pSimpleAgg "min" Min
  , pSimpleAgg "max" Max
  , pSimpleAgg "median" Median
  , pSimpleAgg "stdev" Stdev
  , pSimpleAgg "range" Range
  ]
    <> concat [[pSimpleAgg (display fn) (\s -> Series fn s Nothing), pSeriesIf fn] | fn <- universe]


-- | Left-associative * / (tighter) then + - operator table, parameterised by the
-- whitespace parser allowed around operators.
arithTable :: Parser () -> [[Operator Parser ScalarExpr]]
arithTable sp = [[infixL '*' Mul, infixL '/' Div], [infixL '+' Add, infixL '-' Sub]]
  where
    infixL c op = InfixL $ try ((`SArith` op) <$ (sp *> char c <* sp))


-- | Parse a nested scalar expression with arithmetic support
-- Precedence: * / binds tighter than + -
-- Enables: round(countif(status >= 400) * 100.0 / count(), 2)
--
-- >>> parse pScalarExprNested "" "countif(status >= 400) * 100.0 / count()"
-- Right (SArith (SArith (SAgg (CountIf (Cmp GTEq (Subject "status" "status" []) (Num "400")) Nothing)) Mul (SVal (Num "100.0"))) Div (SAgg (Count (Subject "*" "*" []) Nothing)))
pScalarExprNested :: Parser ScalarExpr
pScalarExprNested = makeExprParser pFactor (arithTable space)
  where
    -- No try on choice baseAggParsers: validation errors propagate after consuming function input
    pFactor =
      between (char '(' <* space) (space *> char ')') pScalarExprNested
        <|> (SAgg <$> choice baseAggParsers)
        <|> (SVal <$> pScalarExpr)


-- | Parse coalesce(expr1, expr2, ...) - return first non-null (variadic, 2-64 args)
-- Microsoft KQL: coalesce(arg, arg_2, [arg_3,...])
-- >>> parse pCoalesce "" "coalesce(method, \"unknown\")"
-- Right (Coalesce [Field (Subject "method" "method" []),Str "unknown"] Nothing)
-- >>> parse pCoalesce "" "coalesce(x)"
-- Left ...
pCoalesce :: Parser AggFunction
pCoalesce = do
  args <- string "coalesce(" *> pScalarExpr `sepBy1` comma <* string ")"
  when (length args < 2) $ fail "coalesce requires at least 2 arguments"
  pure $ Coalesce args Nothing


-- | Parse strcat(expr1, expr2, ...) - string concatenation (1-64 args)
-- Microsoft KQL: strcat(argument1, argument2 [, argument3 ... ])
-- >>> parse pStrcat "" "strcat(method, \" \", url_path)"
-- Right (Strcat [Field (Subject "method" "method" []),Str " ",Field (Subject "url_path" "url_path" [])] Nothing)
pStrcat :: Parser AggFunction
pStrcat = withoutAlias $ Strcat <$> (string "strcat(" *> pScalarExpr `sepBy1` comma <* string ")")


-- | Parse iff(condition, then_expr, else_expr) - conditional expression
-- Microsoft KQL: iff(if, then, else)
-- >>> parse pIff "" "iff(status_code == \"ERROR\", \"error\", \"ok\")"
-- Right (Iff (Cmp Eq (Subject "status_code" "status_code" []) (Str "ERROR")) (Str "error") (Str "ok") Nothing)
pIff :: Parser AggFunction
pIff =
  withoutAlias
    $ Iff
    <$> (string "iff(" *> pExpr)
    <*> (comma *> pScalarExpr)
    <*> (comma *> pScalarExpr <* string ")")


-- | Parse case(pred1, val1, [pred2, val2, ...] else) - multi-branch conditional
-- Microsoft KQL: case(predicate_1, then_1, [predicate_2, then_2, ...] else)
-- >>> parse pCase "" "case(status >= 500, \"5xx\", status >= 400, \"4xx\", \"ok\")"
-- Right (Case [(Cmp GTEq (Subject "status" "status" []) (Num "500"),Str "5xx"),(Cmp GTEq (Subject "status" "status" []) (Num "400"),Str "4xx")] (Str "ok") Nothing)
pCase :: Parser AggFunction
pCase =
  withoutAlias
    $ Case
    <$> (string "case(" *> many (try $ (,) <$> pExpr <*> (comma *> pScalarExpr <* comma)))
    <*> (pScalarExpr <* string ")")


-- | Parse round(value, decimals) - round to N decimal places
-- Microsoft KQL: round(value [, decimals])
-- Supports nested aggregations: round(countif(...), 2)
-- >>> parse pRound "" "round(3.14159, 2)"
-- Right (Round (SVal (Num "3.14159")) (Num "2") Nothing)
-- >>> parse pRound "" "round(countif(status_code == \"ERROR\"), 2)"
-- Right (Round (SAgg (CountIf (Cmp Eq (Subject "status_code" "status_code" []) (Str "ERROR")) Nothing)) (Num "2") Nothing)
pRound :: Parser AggFunction
pRound = withoutAlias $ do
  val <- string "round(" *> pScalarExprNested <* comma
  decimals <- pScalarExpr
  case decimals of
    Num n
      | Just d <- readMaybe @Int (toString n) -> when (d < 0 || d > 15) $ fail "round() decimals must be 0-15 per PostgreSQL limit"
      | otherwise -> fail "round() decimals must be a valid integer"
    _ -> fail "round() decimals must be numeric"
  Round val decimals <$ string ")"


-- | Helper for type casting parsers with keyword aliases
-- Supports nested aggregations: tofloat(count()), toint(sum(field))
pTypeCast :: [Text] -> (ScalarExpr -> Maybe Text -> AggFunction) -> Parser AggFunction
pTypeCast keywords ctor = withoutAlias $ ctor <$> (asum (map (\k -> string (k <> "(")) keywords) *> pScalarExprNested <* string ")")


-- | Parse tofloat(value) / todouble(value) - convert to float
-- Supports nested aggregations: tofloat(count())
-- >>> parse pToFloat "" "tofloat(count_)"
-- Right (ToFloat (SVal (Field (Subject "count_" "count_" []))) Nothing)
-- >>> parse pToFloat "" "tofloat(count())"
-- Right (ToFloat (SAgg (Count (Subject "*" "*" []) Nothing)) Nothing)
pToFloat :: Parser AggFunction
pToFloat = pTypeCast ["tofloat", "todouble"] ToFloat


-- | Parse toint(value) / tolong(value) - convert to integer
-- Supports nested aggregations: toint(sum(field))
-- >>> parse pToInt "" "toint(duration)"
-- Right (ToInt (SVal (Field (Subject "duration" "duration" []))) Nothing)
pToInt :: Parser AggFunction
pToInt = pTypeCast ["toint", "tolong"] ToInt


-- | Parse tostring(value) - convert to text
-- >>> parse pToString "" "tostring(status_code)"
-- Right (ToString (SVal (Field (Subject "status_code" "status_code" []))) Nothing)
pToString :: Parser AggFunction
pToString = pTypeCast ["tostring"] ToString


-- | Helper for simple function(subject) parsers
pSimpleAgg :: Text -> (Subject -> Maybe Text -> AggFunction) -> Parser AggFunction
pSimpleAgg name ctor = withoutAlias $ ctor <$> (string (name <> "(") *> pSubject <* string ")")


-- | Parse count() or count(field) - handles both empty parens and field reference
pCount :: Parser AggFunction
pCount =
  withoutAlias
    $ Count
    <$> (string "count(" *> ((pSubject <* string ")") <|> (Subject "*" "*" [] <$ string ")")))


-- | Handles different aggregation functions and their optional aliases.
--
-- >>> parse aggFunctionParser "" "count(field)"
-- Right (Count (Subject "field" "field" []) Nothing)
--
-- >>> parse aggFunctionParser "" "count()"
-- Right (Count (Subject "*" "*" []) Nothing)
--
-- >>> parse aggFunctionParser "" "sum(field)"
-- Right (Sum (Subject "field" "field" []) Nothing)
--
-- >>> parse aggFunctionParser "" "avg(field)"
-- Right (Avg (Subject "field" "field" []) Nothing)
--
-- >>> parse aggFunctionParser "" "min(field)"
-- Right (Min (Subject "field" "field" []) Nothing)
--
-- >>> parse aggFunctionParser "" "max(field)"
-- Right (Max (Subject "field" "field" []) Nothing)
--
-- >>> parse aggFunctionParser "" "median(field)"
-- Right (Median (Subject "field" "field" []) Nothing)
--
-- >>> parse aggFunctionParser "" "stdev(field)"
-- Right (Stdev (Subject "field" "field" []) Nothing)
--
-- >>> parse aggFunctionParser "" "range(field)"
-- Right (Range (Subject "field" "field" []) Nothing)
--
-- >>> parse aggFunctionParser "" "p50(field)"
-- Right (P50 (Subject "field" "field" []) Nothing)
--
-- >>> parse aggFunctionParser "" "customFunc(field)"
-- Right (Plain (Subject "customFunc" "customFunc" []) Nothing)
aggFunctionParser :: Parser AggFunction
aggFunctionParser =
  choice @[]
    $ baseAggParsers
    ++ [ pRound -- round commits to enforce numeric decimals validation
       , try pToFloat
       , try pToInt
       , try pToString
       , try pLogBin
       , withoutAlias $ Plain <$> pSubject
       ]


-- | A heatmap bucket, usable wherever a computed column is: @extend b = log_bin(duration)@ or
-- @summarize count() by bin_auto(timestamp), log_bin(duration)@.
--
-- >>> display <$> parse pLogBin "" "log_bin(duration)"
-- Right "(power(10, floor(log10(greatest((duration)::float, 1)) * 4) / 4))::float AS arith_"
-- >>> toQText <$> parse pLogBin "" "log_bin(duration)"
-- Right "log_bin(duration)"
pLogBin :: Parser AggFunction
pLogBin = withoutAlias $ ArithExpr . SVal <$> (lookAhead (string "log_bin(") *> pValues)


-- | Convert AggFunction to KQL syntax (NOT SQL - use Display for SQL)
instance ToQueryText AggFunction where
  toQText (Count (Subject "*" _ _) _) = "count()"
  toQText (Count sub _) = "count(" <> toQText sub <> ")"
  toQText (CountIf cond _) = "countif(" <> toQText cond <> ")"
  toQText (DCount sub Nothing _) = "dcount(" <> toQText sub <> ")"
  toQText (DCount sub (Just acc) _) = "dcount(" <> toQText sub <> ", " <> show acc <> ")"
  toQText (P50 sub _) = "p50(" <> toQText sub <> ")"
  toQText (P75 sub _) = "p75(" <> toQText sub <> ")"
  toQText (P90 sub _) = "p90(" <> toQText sub <> ")"
  toQText (P95 sub _) = "p95(" <> toQText sub <> ")"
  toQText (P99 sub _) = "p99(" <> toQText sub <> ")"
  toQText (P100 sub _) = "p100(" <> toQText sub <> ")"
  toQText (Percentile subExpr pct _) = "percentile(" <> toQText subExpr <> ", " <> show pct <> ")"
  toQText (Percentiles subExpr pcts _) = "percentiles(" <> toQText subExpr <> ", " <> T.intercalate ", " (map show pcts) <> ")"
  toQText (Sum sub _) = "sum(" <> toQText sub <> ")"
  toQText (Avg sub _) = "avg(" <> toQText sub <> ")"
  toQText (Min sub _) = "min(" <> toQText sub <> ")"
  toQText (Max sub _) = "max(" <> toQText sub <> ")"
  toQText (Median sub _) = "median(" <> toQText sub <> ")"
  toQText (Stdev sub _) = "stdev(" <> toQText sub <> ")"
  toQText (Range sub _) = "range(" <> toQText sub <> ")"
  toQText (Series fn sub predM _) = display fn <> maybe "(" (const "if(") predM <> toQText sub <> foldMap ((", " <>) . toQText) predM <> ")"
  toQText (Coalesce exprs _) = "coalesce(" <> T.intercalate ", " (map toQText exprs) <> ")"
  toQText (Strcat exprs _) = "strcat(" <> T.intercalate ", " (map toQText exprs) <> ")"
  toQText (Iff cond thenVal elseVal _) = "iff(" <> toQText cond <> ", " <> toQText thenVal <> ", " <> toQText elseVal <> ")"
  toQText (Case pairs defVal _) = "case(" <> T.intercalate ", " (concatMap (\(c, v) -> [toQText c, toQText v]) pairs) <> ", " <> toQText defVal <> ")"
  toQText (Round val decimals _) = "round(" <> toQText val <> ", " <> toQText decimals <> ")"
  toQText (ToFloat val _) = "tofloat(" <> toQText val <> ")"
  toQText (ToInt val _) = "toint(" <> toQText val <> ")"
  toQText (ToString val _) = "tostring(" <> toQText val <> ")"
  toQText (Plain sub _) = toQText sub
  toQText (ArithExpr expr _) = toQText expr


instance ToQueryText [AggFunction] where
  toQText xs = T.intercalate ", " $ map toQText xs


-- | Sanitize field name for use as SQL alias (replace dots with underscores)
sanitizeAlias :: Text -> Text
sanitizeAlias = T.replace "." "_"


-- | Get default alias for aggregation (e.g., count_, sum_field)
defaultAlias :: AggFunction -> Text
defaultAlias = \case
  Count (Subject n _ _) _ -> "count_" <> if n == "*" then "" else sanitizeAlias n
  CountIf{} -> "countif_"
  DCount (Subject n _ _) _ _ -> "dcount_" <> sanitizeAlias n
  P50 (Subject n _ _) _ -> "p50_" <> sanitizeAlias n
  P75 (Subject n _ _) _ -> "p75_" <> sanitizeAlias n
  P90 (Subject n _ _) _ -> "p90_" <> sanitizeAlias n
  P95 (Subject n _ _) _ -> "p95_" <> sanitizeAlias n
  P99 (Subject n _ _) _ -> "p99_" <> sanitizeAlias n
  P100 (Subject n _ _) _ -> "p100_" <> sanitizeAlias n
  Percentile (SubjectExpr (Subject n _ _) _) pct _ -> "percentile_" <> sanitizeAlias n <> "_" <> sanitizeAlias (show pct)
  Percentiles (SubjectExpr (Subject n _ _) _) _ _ -> "percentiles_" <> sanitizeAlias n
  Sum (Subject n _ _) _ -> "sum_" <> sanitizeAlias n
  Avg (Subject n _ _) _ -> "avg_" <> sanitizeAlias n
  Min (Subject n _ _) _ -> "min_" <> sanitizeAlias n
  Max (Subject n _ _) _ -> "max_" <> sanitizeAlias n
  Median (Subject n _ _) _ -> "median_" <> sanitizeAlias n
  Stdev (Subject n _ _) _ -> "stdev_" <> sanitizeAlias n
  Range (Subject n _ _) _ -> "range_" <> sanitizeAlias n
  Series fn (Subject n _ _) predM _ -> display fn <> maybe "" (const "if") predM <> "_" <> sanitizeAlias n
  Coalesce{} -> "coalesce_"
  Strcat{} -> "strcat_"
  Iff{} -> "iff_"
  Case{} -> "case_"
  Round{} -> "round_"
  ToFloat{} -> "tofloat_"
  ToInt{} -> "toint_"
  ToString{} -> "tostring_"
  Plain (Subject n _ _) _ -> sanitizeAlias n
  ArithExpr{} -> "arith_"


-- | Display with alias: SQL AS (explicit or default)
instance Display AggFunction where
  displayPrec _ agg = displayBuilder $ aggToSqlNoAlias agg <> " AS " <> fromMaybe (defaultAlias agg) (view (typed @(Maybe Text)) agg)


instance ToQueryText Section where
  toQText (Source source) = toQText source
  toQText (Search expr) = toQText expr
  toQText (WhereClause expr) = "where " <> toQText expr
  -- Round-trips as the `where` the user wrote; its position after the summarize
  -- is what made it a HAVING and is preserved by ordering.
  toQText (HavingClause expr) = "where " <> toQText expr
  toQText (SummarizeCommand funcs byClauseM) =
    "summarize "
      <> T.intercalate "," [foldMap (<> " = ") (view (typed @(Maybe Text)) f) <> toQText f | f <- funcs]
      <> foldMap ((" " <>) . toQText) byClauseM
  toQText (ExtendCommand cols) =
    "extend " <> T.intercalate ", " [name <> " = " <> toQText expr | (name, expr) <- cols]
  toQText (ProjectCommand cols) =
    "project " <> T.intercalate ", " [name <> " = " <> toQText expr | (name, expr) <- cols]
  toQText (SortCommand fields) = "sort by " <> T.intercalate ", " (map toQText fields)
  toQText (TakeCommand limit) = "take " <> show limit
  toQText (Analyze a) = toQText a


instance ToQueryText Analysis where
  toQText = \case
    Funnel f -> "funnel" <> by f.by <> " within " <> timespan f.within <> bool "" " strict" f.strict <> kw "scope" f.scope <> " steps (" <> T.intercalate ", " (toList $ toQText <$> f.steps) <> ")" <> kw "breakdown" f.breakdown
    Retention r -> "retention" <> by r.by <> " start (" <> toQText r.start <> ") return (" <> toQText r.returning <> ") period " <> timespan r.period <> " count " <> show r.periods
    Paths p -> "paths" <> by p.by <> " node " <> toQText p.node <> foldMap (\e -> " from (" <> toQText e <> ")") p.from <> " depth " <> show p.depth <> " top " <> show p.top
    where
      kw k = foldMap (((" " <> k <> " ") <>) . toQText)
      by = kw "by"
      timespan (n, u) = show n <> Duration.unitSuffix u


-- | Sort direction; encodes to "asc"/"desc".
data SortDir = Asc | Desc
  deriving stock (Eq, Generic, Read, Show)
  deriving (AE.FromJSON, AE.ToJSON, Display) via WrappedEnumSC 'Nothing "" SortDir


data SortField = SortField Subject (Maybe SortDir) -- field and optional direction
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


data Section
  = Search Expr
  | WhereClause Expr -- New constructor for where clause after pipe
  | SummarizeCommand [AggFunction] (Maybe SummarizeByClause)
  | ExtendCommand [(Text, AggFunction)] -- extend col = expr, col2 = expr2 (add computed columns)
  | ProjectCommand [(Text, AggFunction)] -- project col = expr, col2 = expr2 (select specific columns)
  | SortCommand [SortField] -- sort by multiple fields
  | TakeCommand Int -- limit/take number of results
  | Source Sources
  | -- | A filter written after a @summarize@. It reads the aggregated result, so
    -- it lowers to @HAVING@ — as a @WHERE@ it would run before the aggregation
    -- exists and reference a column the database has never heard of.
    HavingClause Expr
  | -- | A product analysis over the filtered rows; it replaces any @summarize@.
    Analyze Analysis
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | Product analytics counted per person: an explicit @by@, else the user, falling back to the session.
data Analysis = Funnel FunnelSpec | Retention RetentionSpec | Paths PathsSpec
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


type Timespan = (Int, Duration.DurationUnit)


-- | Ordered steps reached within @within@ of the first; @scope@ makes every step share a trace or session.
data FunnelSpec = FunnelSpec {by :: Maybe Subject, within :: Timespan, strict :: Bool, scope :: Maybe Subject, steps :: NonEmpty Expr, breakdown :: Maybe Subject}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | Of the people who did @start@, how many did @returning@ in each later @period@, by cohort.
data RetentionSpec = RetentionSpec {by :: Maybe Subject, start :: Expr, returning :: Expr, period :: Timespan, periods :: Int}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | The sequence of @node@ values each person moves through, from the first row matching @from@.
data PathsSpec = PathsSpec {by :: Maybe Subject, node :: Subject, from :: Maybe Expr, depth :: Int, top :: Int}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | These sections select rows without changing their shape, order or cardinality
-- beyond filtering. They may precede independently queried time buckets.
--
-- >>> map (fmap rowFiltersOnly . parseQueryToAST) ["", "\"error\" | where kind == 'log'", "summarize count()", "sort by timestamp asc", "take 1"]
-- [Right True,Right True,Right False,Right False,Right False]
rowFiltersOnly :: [Section] -> Bool
rowFiltersOnly = all \case
  Search _ -> True
  WhereClause _ -> True
  Source _ -> True
  SummarizeCommand _ _ -> False
  ExtendCommand _ -> False
  ProjectCommand _ -> False
  SortCommand _ -> False
  TakeCommand _ -> False
  HavingClause _ -> False
  Analyze _ -> False


-- | Parse a bin function call like 'bin(timestamp, 60)' or 'bin_auto(timestamp)'
--
-- >>> parse pBinFunction "" "bin(timestamp, 60)"
-- Right (Bin (Subject "timestamp" "timestamp" []) "60")
--
-- >>> parse pBinFunction "" "bin_auto(timestamp)"
-- Right (BinAuto (Subject "timestamp" "timestamp" []))
pBinFunction :: Parser BinFunction
pBinFunction =
  -- interval supports time duration units (30m, 1h, …) or plain numbers (seconds)
  try (Bin <$> (string "bin(" *> pSubject <* string "," <* space) <*> (toText <$> some (alphaNumChar <|> char '.') <* string ")"))
    <|> (BinAuto <$> (string "bin_auto(" *> pSubject <* string ")"))


instance ToQueryText BinFunction where
  toQText (Bin subj interval) = "bin(" <> toQText subj <> ", " <> interval <> ")"
  toQText (BinAuto subj) = "bin_auto(" <> toQText subj <> ")"


instance Display BinFunction where
  -- 'validateTimespans' rejects a width this cannot render, so the fallback is
  -- unreachable for any query that reached SQL generation. It stays a named
  -- constant rather than a bare literal so a future caller that skips
  -- validation degrades to the documented default instead of a silent one.
  displayPrec _prec (Bin subj interval) =
    displayBuilder $ "time_bucket('" <> fromMaybe defaultBinWidth (kqlTimespanToTimeBucket interval) <> "', " <> display subj <> ")"
  -- No "as bin_timestamp" here: it causes syntax errors in GROUP BY
  displayPrec _prec (BinAuto subj) = displayBuilder $ "time_bucket('" <> defaultBinSize <> "', " <> display subj <> ")"


instance Display ByClauseItem where
  displayPrec p (BySubject s) = displayPrec p s
  displayPrec p (ByBinFunc b) = displayPrec p b
  displayPrec _ (ByScalarFunc f) = displayBuilder $ aggToSqlNoAlias f


-- | Parse a summarize by clause which can contain fields, bin functions, and scalar expressions
--
-- >>> parse pSummarizeByClause "" "by attributes.client, bin(timestamp, 60)"
-- Right (SummarizeByClause [BySubject (Subject "attributes.client" "attributes" [FieldKey "client"]),ByBinFunc (Bin (Subject "timestamp" "timestamp" []) "60")])
--
-- >>> parse pSummarizeByClause "" "by Computer, bin_auto(timestamp)"
-- Right (SummarizeByClause [BySubject (Subject "Computer" "Computer" []),ByBinFunc (BinAuto (Subject "timestamp" "timestamp" []))])
--
-- >>> parse pSummarizeByClause "" "by bin_auto(timestamp)"
-- Right (SummarizeByClause [ByBinFunc (BinAuto (Subject "timestamp" "timestamp" []))])
--
-- >>> parse pSummarizeByClause "" "by bin_auto(timestamp), coalesce(tostring(status), \"unknown\")"
-- Right (SummarizeByClause [ByBinFunc (BinAuto (Subject "timestamp" "timestamp" [])),ByScalarFunc (Coalesce [ScalarFunc "tostring" [Field (Subject "status" "status" [])],Str "unknown"] Nothing)])
pSummarizeByClause :: Parser SummarizeByClause
pSummarizeByClause = SummarizeByClause <$> (string "by" *> space *> pByClauseItem `sepBy` comma)
  where
    -- Order matters: bin functions, then actual scalar functions (with parens), then plain subjects
    pByClauseItem = choice @[] [try (ByBinFunc <$> pBinFunction), try (ByScalarFunc <$> pScalarFuncOnly), BySubject <$> pSubject]
    -- Scalar-only parsers for by clause (not aggregations like sum/count/avg)
    pScalarFuncOnly = choice @[] [try pCoalesce, try pStrcat, try pIff, try pCase, try pRound, try pToFloat, try pToInt, try pToString, try pLogBin]


instance ToQueryText SummarizeByClause where
  toQText (SummarizeByClause items) = "by " <> T.intercalate ", " (map toQText items)


instance ToQueryText ByClauseItem where
  toQText (BySubject s) = toQText s
  toQText (ByBinFunc b) = toQText b
  toQText (ByScalarFunc f) = toQText f


-- | Parse a sort field that can include an optional direction
--
-- >>> parse pSortField "" "parent_id asc"
-- Right (SortField (Subject "parent_id" "parent_id" []) (Just Asc))
--
-- >>> parse pSortField "" "timestamp"
-- Right (SortField (Subject "timestamp" "timestamp" []) Nothing)
pSortField :: Parser SortField
pSortField = SortField <$> pSubject <*> optional (try (space *> ((Asc <$ string "asc") <|> (Desc <$ string "desc"))))


instance ToQueryText SortField where
  toQText (SortField field Nothing) = toQText field
  toQText (SortField field (Just dir)) = toQText field <> " " <> display dir


-- | Parser for 'sort by' command (also supports 'order by' synonym)
--
-- >>> parse pSortSection "" "sort by parent_id asc, timestamp desc"
-- Right (SortCommand [SortField (Subject "parent_id" "parent_id" []) (Just Asc),SortField (Subject "timestamp" "timestamp" []) (Just Desc)])
--
-- >>> parse pSortSection "" "order by parent_id asc"
-- Right (SortCommand [SortField (Subject "parent_id" "parent_id" []) (Just Asc)])
pSortSection :: Parser Section
pSortSection = SortCommand <$> ((string "sort by" <|> string "order by") *> space *> sepBy pSortField comma)


-- | Parser for 'take' command (also supports 'limit' synonym)
--
-- >>> parse pTakeSection "" "take 1000"
-- Right (TakeCommand 1000)
--
-- >>> parse pTakeSection "" "limit 500"
-- Right (TakeCommand 500)
pTakeSection :: Parser Section
pTakeSection = TakeCommand <$> ((string "take" <|> string "limit") *> space *> L.decimal)


-- | Parse 'name = expression' pattern, returns (name, aliased expression)
-- Used by extend/project commands and named aggregations in summarize
-- Allows dots in names which are sanitized to underscores for valid SQL aliases
-- NOTE: try is only on the prefix "name =" so validation errors propagate
pNamedExpr :: Parser (Text, AggFunction)
pNamedExpr = do
  name <- try $ toText <$> some (alphaNumChar <|> oneOf ("_." :: String)) <* space <* string "=" <* space
  let sanitized = sanitizeAlias name
  -- generic-lens sets the Maybe Text alias field of whichever constructor is parsed
  (sanitized,) . set (typed @(Maybe Text)) (Just sanitized) <$> pAggArith


-- | Helper for column-assignment commands (extend/project)
pColumnCommand :: Text -> ([(Text, AggFunction)] -> Section) -> Parser Section
pColumnCommand keyword ctor = string keyword *> space *> (ctor <$> pNamedExpr `sepBy1` comma)


-- | Parser for 'extend' command - add computed columns
-- Microsoft KQL: extend ColumnName = Expression [, ...]
--
-- >>> parse pExtendSection "" "extend error_cat = case(status >= 500, \"5xx\", \"ok\")"
-- Right (ExtendCommand [("error_cat",Case [(Cmp GTEq (Subject "status" "status" []) (Num "500"),Str "5xx")] (Str "ok") (Just "error_cat"))])
pExtendSection :: Parser Section
pExtendSection = pColumnCommand "extend" ExtendCommand


-- | Parser for 'project' command - select specific columns
-- Microsoft KQL: project [ColumnName =] Expression [, ...]; a bare column keeps its own name.
--
-- >>> parse pProjectSection "" "project service = resource.service.name, count = count()"
-- Right (ProjectCommand [("service",Plain (Subject "resource.service.name" "resource" [FieldKey "service",FieldKey "name"]) (Just "service")),("count",Count (Subject "*" "*" []) (Just "count"))])
-- >>> parse pProjectSection "" "project timestamp, resource.service.name"
-- Right (ProjectCommand [("timestamp",Plain (Subject "timestamp" "timestamp" []) (Just "timestamp")),("resource_service_name",Plain (Subject "resource.service.name" "resource" [FieldKey "service",FieldKey "name"]) (Just "resource_service_name"))])
pProjectSection :: Parser Section
pProjectSection = string "project" *> space *> (ProjectCommand <$> (pNamedExpr <|> bare) `sepBy1` comma)
  where
    bare = do
      name <- sanitizeAlias . toText <$> lookAhead (some (alphaNumChar <|> oneOf ("_." :: String)))
      (name,) . set (typed @(Maybe Text)) (Just name) <$> pAggArith


-- | Parse a named aggregation like 'TotalCount = count()'
--
-- >>> parse namedAggregation "" "TotalCount=count()"
-- Right (Count (Subject "*" "*" []) (Just "TotalCount"))
--
-- >>> parse namedAggregation "" "error_count = countif(status_code == \"ERROR\")"
-- Right (CountIf (Cmp Eq (Subject "status_code" "status_code" []) (Str "ERROR")) (Just "error_count"))
namedAggregation :: Parser AggFunction
namedAggregation = snd <$> pNamedExpr


-- | Parse the summarize command.
--
-- Syntax: summarize [<name>=]<agg>"("<field>")" ["," ...] [<by-clause>]
-- for example ... | summarize sum_bytes=sum(bytes) by bin_auto(timestamp)
--
-- >>> parse pSummarizeSection "" "summarize sum(attributes.client) by attributes.client, bin(timestamp, 60)"
-- Right (SummarizeCommand [Sum (Subject "attributes.client" "attributes" [FieldKey "client"]) Nothing] (Just (SummarizeByClause [BySubject (Subject "attributes.client" "attributes" [FieldKey "client"]),ByBinFunc (Bin (Subject "timestamp" "timestamp" []) "60")])))
--
-- >>> parse pSummarizeSection "" "summarize TotalCount=count() by Computer"
-- Right (SummarizeCommand [Count (Subject "*" "*" []) (Just "TotalCount")] (Just (SummarizeByClause [BySubject (Subject "Computer" "Computer" [])])))
--
-- >>> parse pSummarizeSection "" "summarize count(*) by bin_auto(timestamp)"
-- Right (SummarizeCommand [Count (Subject "*" "*" []) Nothing] (Just (SummarizeByClause [ByBinFunc (BinAuto (Subject "timestamp" "timestamp" []))])))
--
-- >>> parse pSummarizeSection "" "summarize count() / 5.0 by bin_auto(timestamp)"
-- Right (SummarizeCommand [ArithExpr (SArith (SAgg (Count (Subject "*" "*" []) Nothing)) Div (SVal (Num "5.0"))) Nothing] (Just (SummarizeByClause [ByBinFunc (BinAuto (Subject "timestamp" "timestamp" []))])))
--
-- >>> parse pSummarizeSection "" "summarize count() * 100 / sum(total) by status"
-- Right (SummarizeCommand [ArithExpr (SArith (SArith (SAgg (Count (Subject "*" "*" []) Nothing)) Mul (SVal (Num "100"))) Div (SAgg (Sum (Subject "total" "total" []) Nothing))) Nothing] (Just (SummarizeByClause [BySubject (Subject "status" "status" [])])))
--
-- Operator precedence test: * binds tighter than +
-- count() + 5 * 10 should parse as count() + (5 * 10), not (count() + 5) * 10
-- >>> parse pSummarizeSection "" "summarize count() + 5 * 10 by status"
-- Right (SummarizeCommand [ArithExpr (SArith (SAgg (Count (Subject "*" "*" []) Nothing)) Add (SArith (SVal (Num "5")) Mul (SVal (Num "10")))) Nothing] (Just (SummarizeByClause [BySubject (Subject "status" "status" [])])))
--
-- Regression test: percentiles with by clause (requires try in arithmetic operators)
-- >>> parse pSummarizeSection "" "summarize percentiles(duration, 50, 75, 90, 95, 99) by bin_auto(timestamp)"
-- Right (SummarizeCommand [Percentiles (SubjectExpr (Subject "duration" "duration" []) Nothing) [50.0,75.0,90.0,95.0,99.0] Nothing] (Just (SummarizeByClause [ByBinFunc (BinAuto (Subject "timestamp" "timestamp" []))])))
--
-- >>> parse pSummarizeSection "" "summarize count()"
-- Right (SummarizeCommand [Count (Subject "*" "*" []) Nothing] Nothing)
pSummarizeSection :: Parser Section
pSummarizeSection = do
  _ <- string "summarize"
  space
  -- namedAggregation has try only on prefix "name =" so validation errors propagate
  funcs <- sepBy (namedAggregation <|> pAggArith) (char ',' <* space)
  SummarizeCommand funcs <$> optional (try (space *> pSummarizeByClause))


-- | An aggregation, or arithmetic over aggregations and numbers.
--
-- >>> parse pAggArith "" "100.0 * hits / total"
-- Right (ArithExpr (SArith (SArith (SVal (Num "100.0")) Mul (SAgg (Plain (Subject "hits" "hits" []) Nothing))) Div (SAgg (Plain (Subject "total" "total" []) Nothing))) Nothing)
pAggArith :: Parser AggFunction
pAggArith =
  pArith <&> \case
    SAgg agg -> agg
    expr -> ArithExpr expr Nothing
  where
    pArith = makeExprParser pArithTerm (arithTable hspace)
    -- try on pNumericOnly is fine; aggFunctionParser parsers use try on prefix only
    -- so validation errors propagate after consuming function input
    pArithTerm = choice @[] [SVal <$> try pNumericOnly, SAgg <$> aggFunctionParser, char '(' *> pArith <* char ')']
    pNumericOnly = Num . toText <$> ((<>) <$> some digitChar <*> option "" (try ((:) <$> char '.' <*> some digitChar)))


-- | @funnel@, @retention@ and @paths@: options in a fixed order, each optional unless shown bare.
--
-- >>> toQText <$> parse pAnalyzeSection "" "funnel by user.id within 2h strict steps (name == \"a\", name == \"b\")"
-- Right "funnel by user.id within 2h strict steps (name == \"a\", name == \"b\")"
-- >>> toQText <$> parse pAnalyzeSection "" "funnel steps (name == \"a\") breakdown country"
-- Right "funnel within 1d steps (name == \"a\") breakdown country"
-- >>> toQText <$> parse pAnalyzeSection "" "retention start (name == \"signup\") return (kind == \"server\")"
-- Right "retention start (name == \"signup\") return (kind == \"server\") period 1w count 8"
-- >>> toQText <$> parse pAnalyzeSection "" "paths by session.id node url.path from (url.path == \"/\") depth 3"
-- Right "paths by session.id node url.path from (url.path == \"/\") depth 3 top 10"
--
-- Bounds the SQL relies on are rejected at parse time:
--
-- >>> map (isLeft . parse pAnalyzeSection "") ["paths node url.path depth 50", "retention start (a == 1) return (a == 1) count 0", "funnel within 3x steps (a == 1)", "funnel steps ()"]
-- [True,True,True,True]
pAnalyzeSection :: Parser Section
pAnalyzeSection = Analyze <$> choice @[] [funnel, retention, paths]
  where
    word k = try (string k <* notFollowedBy (alphaNumChar <|> char '_')) <* space
    opt k p = optional (word k *> p <* space)
    by = opt "by" pSubject
    parens = between (char '(' <* space) (space *> char ')' <* space)
    bounded name lo hi d k = opt k L.decimal >>= \n -> let v = fromMaybe d n in v <$ unless (v >= lo && v <= hi) (fail $ toString name <> " must be between " <> show lo <> " and " <> show hi)
    timespan d k = opt k (toText <$> some alphaNumChar) >>= maybe (pure d) \t -> maybe (fail $ "invalid timespan " <> toString t) pure (Duration.parseDuration Duration.CaseSensitive Duration.kqlUnits t)
    funnel = word "funnel" *> fmap Funnel (FunnelSpec <$> by <*> timespan (1, Duration.Day) "within" <*> (isJust <$> optional (word "strict")) <*> opt "scope" pSubject <*> (word "steps" *> parens (NE.sepBy1 pExpr comma) >>= maxSteps) <*> opt "breakdown" pSubject)
    maxSteps s = s <$ when (length s > 32) (fail "a funnel takes at most 32 steps")
    retention = word "retention" *> fmap Retention (RetentionSpec <$> by <*> (word "start" *> parens pExpr) <*> (word "return" *> parens pExpr) <*> timespan (1, Duration.Week) "period" <*> bounded "count" 1 52 8 "count")
    paths = word "paths" *> fmap Paths (PathsSpec <$> by <*> (word "node" *> pSubject <* space) <*> opt "from" (parens pExpr) <*> bounded "depth" 1 20 5 "depth" <*> bounded "top" 1 50 10 "top")


-- | Parser for where clause section
pWhereSection :: Parser Section
pWhereSection = WhereClause <$> (string "where" *> space *> pExpr)


pSection :: Parser Section
pSection =
  space
    *> choice @[]
      [ pSummarizeSection
      , pSortSection
      , pTakeSection
      , try pExtendSection
      , try pProjectSection
      , pAnalyzeSection
      , try pWhereSection -- Try to parse 'where' clause first
      , try (Source <$> pSource) -- Try source before bare expressions
      , Search <$> (notFollowedBy reservedKeyword *> pExpr) -- Fall back to bare expression for backward compatibility
      ]
  where
    reservedKeyword = choice @[] $ map (\k -> string k *> space) ["project", "extend", "summarize", "sort", "take", "where", "funnel", "retention", "paths"]


-- find what source to use when processing a query. By default, the requests source is used
--
-- >>> parse pSource "" "spans"
-- Right SSpans
--
-- >>> parse pSource "" "metrics"
-- Right SMetrics
--
pSource :: Parser Sources
pSource =
  choice @[]
    [ SSpans <$ (string "spans" <|> string "otlp_logs_and_spans")
    , SMetrics <$ (string "metrics" <|> string "telemetry.metrics")
    ]


instance ToQueryText Sources where
  toQText SSpans = "spans"
  toQText SMetrics = "metrics"


instance Display Sources where
  displayPrec _prec SSpans = "otel_logs_and_spans"
  displayPrec _prec SMetrics = "otel_metrics"


-- | Parse a full query: an optional leading pipe, then pipe-separated sections.
--
-- >>> parse parseQuery "" "| summarize count(*) by bin_auto(timestamp)"
-- Right [SummarizeCommand [Count (Subject "*" "*" []) Nothing] (Just (SummarizeByClause [ByBinFunc (BinAuto (Subject "timestamp" "timestamp" []))]))]
parseQuery :: Parser [Section]
parseQuery = do
  _ <- optional (space *> char '|' <* space)
  sections <- sepBy pSection (space *> char '|' <* space)
  space *> eof
  pure $ transformAST sections


-- | Replace references to named aggregations with the aggregations themselves.
--
-- >>> let Right hits = parse namedAggregation "" "hits = count()"
-- >>> let Right e = parse pAggArith "" "100 * hits / total"
-- >>> toQText (inlineAggNames [("hits", hits)] e)
-- "100 * count() / total"
inlineAggNames :: [(Text, AggFunction)] -> AggFunction -> AggFunction
inlineAggNames named = \case
  Plain (Subject n _ []) t | Just a <- lookup n named -> set (typed @(Maybe Text)) t a
  a -> over aggScalars scalar a
  where
    scalar = \case
      SAgg a -> SAgg (inlineAggNames named a)
      SVal (Field (Subject n _ [])) | Just a <- lookup n named -> SAgg a
      SArith l o r -> SArith (scalar l) o (scalar r)
      v -> v


-- | Transform AST to normalize and optimize the query structure.
-- Combines consecutive WHERE/Search clauses and reorders sections to canonical order.
--
-- >>> transformAST [Search (Cmp Eq (Subject "a" "a" []) (Str "1")), Search (Cmp Eq (Subject "b" "b" []) (Str "2"))]
-- [Search (And (Cmp Eq (Subject "a" "a" []) (Str "1")) (Cmp Eq (Subject "b" "b" []) (Str "2")))]
--
-- >>> transformAST [WhereClause (Cmp Eq (Subject "a" "a" []) (Str "1")), WhereClause (Cmp Eq (Subject "b" "b" []) (Str "2"))]
-- [WhereClause (And (Cmp Eq (Subject "a" "a" []) (Str "1")) (Cmp Eq (Subject "b" "b" []) (Str "2")))]
--
-- A post-summarize filter is a HAVING only when it names an aggregate output.
-- On a raw column it becomes a WHERE, hoisted above the summarize — emitting
-- @HAVING metric_name = ?@ for a column that is neither grouped nor aggregated
-- is invalid SQL and TimeFusion rejected the whole query:
--
-- >>> let secs q = either (const []) id (parseQueryToAST q)
-- >>> [c | HavingClause c <- secs "metrics | summarize count(*) by bin_auto(timestamp) | where metric_name == \"x\""]
-- []
-- >>> [() | WhereClause _ <- secs "metrics | summarize count(*) by bin_auto(timestamp) | where metric_name == \"x\""]
-- [()]
--
-- An aggregate alias still lands in HAVING, and a mixed filter splits:
--
-- >>> [() | HavingClause _ <- secs "| summarize count() by kind | where count_ > 5"]
-- [()]
-- >>> [(length [() | WhereClause _ <- s], length [() | HavingClause _ <- s]) | let s = secs "| summarize count() by kind | where name == \"a\" and count_ > 5"]
-- [(1,1)]
transformAST :: [Section] -> [Section]
transformAST = reorderSections . combineWheres . markPostSummarizeFilters . foldPostSummarizeExtends . map uniqueAggNames
  where
    -- Every countif defaults to `countif_` (and two count()s to `count_`); a
    -- repeated name projects one column twice, which DataFusion refuses to plan.
    -- Names the user chose are reserved first and never change; only defaults take a suffix.
    uniqueAggNames = \case
      SummarizeCommand aggs by -> SummarizeCommand (snd $ mapAccumL rename (S.fromList $ mapMaybe (view (typed @(Maybe Text))) aggs, mempty) aggs) by
      s -> s
    -- Taken names stay taken, so each default name resumes at the suffix after its last one.
    rename (taken, next) a = case view (typed @(Maybe Text)) a of
      Just _ -> ((taken, next), a)
      Nothing ->
        let n = defaultAlias a
            (i, fresh) = fromMaybe (0, n) $ find ((`S.notMember` taken) . snd) [(k, if k == 0 then n else n <> show k) | k <- [M.findWithDefault (0 :: Int) n next ..]]
         in ((S.insert fresh taken, M.insert n (i + 1) next), if i == 0 then a else set (typed @(Maybe Text)) (Just fresh) a)
    -- An extend after a summarize computes from its aggregates, so it becomes part
    -- of that summarize with the names it reads inlined — first, because a
    -- time-series chart draws the first aggregation. Left as an extend,
    -- reorderSections would hoist it above the summarize, where those names do
    -- not exist.
    foldPostSummarizeExtends secs = case break (\case SummarizeCommand{} -> True; _ -> False) secs of
      (pre, SummarizeCommand aggs by : post) ->
        let inline named (n, e) = let e' = set (typed @(Maybe Text)) (Just n) (inlineAggNames named e) in ((n, e') : named, e')
            computed = snd $ mapAccumL inline [(aggName a, a) | a <- aggs] [c | ExtendCommand cs <- post, c <- cs]
         in pre <> (SummarizeCommand (computed <> aggs) by : filter (\case ExtendCommand{} -> False; _ -> True) post)
      _ -> secs

    -- Position is meaningful only until reorderSections runs, so the after-a-
    -- summarize filters are re-tagged first and keep their meaning thereafter.
    --
    -- Only a filter that names one of the summarize's own outputs can be a
    -- HAVING. A post-summarize filter on a RAW column became
    -- @HAVING metric_name = ?@ — a column that is neither grouped nor
    -- aggregated, which the backend rejects outright. Filtering such a column
    -- before the aggregate is the same answer and is always valid SQL, so those
    -- conjuncts become a WhereClause that 'reorderSections' hoists above the
    -- summarize. Conjuncts are split first because a query mixes the two:
    -- @… | where metric_name == "x" and count_ > 5@.
    markPostSummarizeFilters = go Nothing
      where
        go _ [] = []
        go outs (s : rest) = case s of
          SummarizeCommand{} -> s : go (Just (definedNames [s])) rest
          Search e | Just o <- outs -> split o e <> go outs rest
          WhereClause e | Just o <- outs -> split o e <> go outs rest
          _ -> s : go outs rest
        -- An Or spanning both kinds stays a HavingClause: it cannot be
        -- evaluated in either place alone, and it is rare enough not to earn
        -- rejection machinery.
        split :: [Text] -> Expr -> [Section]
        split outs e =
          let namesOutput c = or [r `elem` outs | Subject _ r _ <- collectSubjects [WhereClause c]]
              (having, wheres) = partitionEithers [if namesOutput c then Left c else Right c | c <- conjuncts e]
           in [HavingClause c | c <- having] <> [WhereClause c | c <- wheres]
        conjuncts (And a b) = conjuncts a <> conjuncts b
        conjuncts e = [e]

    -- Combine consecutive Search or WhereClause sections into single And expressions
    combineWheres :: [Section] -> [Section]
    combineWheres [] = []
    combineWheres (Search e1 : Search e2 : rest) = combineWheres (Search (And e1 e2) : rest)
    combineWheres (WhereClause e1 : WhereClause e2 : rest) = combineWheres (WhereClause (And e1 e2) : rest)
    combineWheres (HavingClause e1 : HavingClause e2 : rest) = combineWheres (HavingClause (And e1 e2) : rest)
    combineWheres (x : rest) = x : combineWheres rest

    -- Canonical order (respects state dependencies), stable within each group:
    -- Source -> filters -> extends -> summarize -> project -> sort -> take
    reorderSections :: [Section] -> [Section]
    reorderSections = sortOn \case
      Source{} -> 0 :: Int
      Search{} -> 1
      WhereClause{} -> 2
      ExtendCommand{} -> 3
      SummarizeCommand{} -> 4
      HavingClause{} -> 5
      ProjectCommand{} -> 6
      SortCommand{} -> 7
      TakeCommand{} -> 8
      Analyze{} -> 4


instance ToQueryText [Section] where
  toQText secs = T.intercalate " | " $ map toQText secs


-- | Extract percentiles info from a list of sections
-- Returns (subjectExpr as SQL, percentiles) if a Percentile(s) aggregation is found
extractPercentilesInfo :: [Section] -> Maybe (Text, [Double])
extractPercentilesInfo secs = listToMaybe $ mapMaybe pcts [agg | SummarizeCommand aggs _ <- secs, agg <- aggs]
  where
    pcts = \case
      Percentile subExpr pct _ -> Just (subjectExprToSQL subExpr, [pct])
      Percentiles subExpr ps _ -> Just (subjectExprToSQL subExpr, ps)
      _ -> Nothing


-- | Parse a KQL query into its section AST, surfacing megaparsec's pretty error
-- as @Text@. Lives here rather than in "Pkg.Parser" so the CLI can validate
-- queries client-side without pulling in the DB-bound half of the parser.
--
-- >>> isRight (parseQueryToAST "severity.severity_text==\"error\"")
-- True
-- >>> isLeft (parseQueryToAST "severity.severity_text ==")
-- True
-- >>> parseQueryToAST "attribute contains \"x\""
-- Left "Unknown field \"attribute\". Did you mean \"attributes\"?"
-- >>> parseQueryToAST "attributes contains ddd"
-- Left "Syntax error at column 12: unexpected 'c', expecting '|' or white space"
--
-- Serializing a normalized multi-stage AST preserves its meaning, including
-- quoted strings and extended fields used by aggregations and grouping.
--
-- >>> let roundTrip :: Text -> Bool; roundTrip q = case parseQueryToAST q of Left _ -> False; Right ast -> parseQueryToAST (toQText ast) == Right ast
-- >>> roundTrip "metrics | where metric_name == \"cpu\" | extend label = tostring(metric_name) | summarize peak = max(value) by label"
-- True
-- >>> roundTrip "metrics | where metric_name == 'cpu \"peak\"' | extend half = value / 2 | summarize max(half) by metric_name | sort by metric_name"
-- True
-- >>> roundTrip "metrics | where metric_name == 'cpu' | extend label = tostring(metric_name) | summarize avg(value) by label | take 5"
-- True
parseQueryToAST :: Text -> Either Text [Section]
parseQueryToAST = first queryErrorText . parseQueryDiagnosed Nothing


-- | A 'QueryError' as one line of text, for surfaces with no room for a separate hint.
queryErrorText :: QueryError -> Text
queryErrorText e = e.message <> foldMap (". " <>) e.hint


-- | A rejected query, positioned. The editor underlines @width@ characters from
-- @column@ (1-based), so the same check that gates execution also draws the
-- squiggle — there is no second, approximate implementation in the browser.
data QueryError = QueryError {message :: Text, column :: Int, width :: Int, hint :: Maybe Text}
  deriving stock (Eq, Generic, Show)
  deriving anyclass (AE.FromJSON, AE.ToJSON)


-- | The most KQL one query may hold, in characters.
maxKqlLength :: Int
maxKqlLength = 65536


-- | 'parseQueryToAST' with the failure position kept.
--
-- The first argument is the source the /caller/ has already decided on — the
-- @source=metrics@ the Metrics page requests. A metrics query reads a different
-- table, so its fields must not be checked against @otel_logs_and_spans@; the query
-- text says so when it opens with @metrics |@, but when the source arrives out of
-- band there is nothing in the text to notice, and @metric_name@ (a real column
-- there, absent here) came back as @Unknown field \"metric_name\"@:
--
-- >>> isRight (parseQueryDiagnosed (Just SMetrics) "| where metric_name == \"k8s.container.cpu_request\"")
-- True
-- >>> isLeft (parseQueryDiagnosed Nothing "| where metric_name == \"k8s.container.cpu_request\"")
-- True
--
-- The exemption runs both ways: a metrics query naming a spans-only column is
-- rejected here rather than shipped to TimeFusion, which answers a whole-query
-- @No field named level@ and renders the widget empty (issue 74c3a90c,
-- 2026-08-30). @metric_value@ is the same bug under a different column.
--
-- >>> first (.message) $ parseQueryDiagnosed (Just SMetrics) "level == \"ERROR\" | summarize count(*) by bin_auto(timestamp)"
-- Left "Unknown field \"level\""
-- >>> first queryErrorText $ parseQueryDiagnosed Nothing "deadlock"
-- Left "Unknown field \"deadlock\". To search text, quote it: \"deadlock\""
-- >>> first (.message) $ parseQueryDiagnosed (Just SMetrics) "| summarize count(*) by coalesce(status_code, \"unknown\")"
-- Left "Unknown field \"status_code\""
--
-- Metrics columns still parse, including the flattened resource dimensions
-- charts group by:
--
-- >>> isRight (parseQueryDiagnosed (Just SMetrics) "| summarize avg(value) by bin_auto(timestamp), resource___service___name")
-- True
--
-- A @bin()@ width we cannot bucket by is rejected, positioned at the width
-- itself. It used to become five minutes in silence, so a chart asked for
-- 30-second buckets and drew 5-minute ones:
--
-- >>> parseQueryDiagnosed Nothing "| summarize count(*) by bin(timestamp, 1mo)"
-- Left (QueryError {message = "Unsupported bin() width \"1mo\". Use a KQL unit: ms, s, m, h, d, w (e.g. 30s, 10m, 1h). Calendar months and years have no fixed width.", column = 40, width = 3, hint = Nothing})
--
-- The KQL spellings keep working, and are now the only ones accepted:
--
-- >>> isRight (parseQueryDiagnosed Nothing "| summarize count(*) by bin(timestamp, 30s)")
-- True
-- >>> isLeft (parseQueryDiagnosed Nothing "| summarize count(*) by bin(timestamp, 30sec)")
-- True
--
-- A second summarize is rejected at its own token; the compiler would merge both into one level:
--
-- >>> parseQueryDiagnosed Nothing "summarize max(duration) by bin(timestamp, 1m) | summarize min(max_duration)"
-- Left (QueryError {message = "A query can have only one summarize", column = 49, width = 9, hint = Just "Put every aggregation in one summarize, e.g. summarize max(duration), min(duration) by bin_auto(timestamp)"})
-- >>> isLeft (parseQueryDiagnosed Nothing "| summarize O'Neil=count() by bin_auto(timestamp)")
-- True
--
-- >>> parseQueryDiagnosed Nothing "attribute contains \"x\""
-- Left (QueryError {message = "Unknown field \"attribute\"", column = 1, width = 9, hint = Just "Did you mean \"attributes\"?"})
-- >>> (.column) <$> either Just (const Nothing) (parseQueryDiagnosed Nothing "kind == \"a\" and attribut contains \"x\"")
-- Just 17
parseQueryDiagnosed :: Maybe Sources -> Text -> Either QueryError [Section]
parseQueryDiagnosed srcM raw@(T.strip -> q) = do
  let tooLarge what = Left QueryError{message = what <> " is too large; the limit is " <> show maxKqlLength <> " characters", column = 1, width = 1, hint = Nothing}
  when (T.compareLength raw maxKqlLength > EQ) $ tooLarge "The query"
  ast <- first (renderParseError q) (parse parseQuery "" q)
  -- An extend that reads another inlines it, so a short chain can stand for a tree no later pass
  -- could finish walking. Written out in full, a query has fewer fields and values than characters.
  let spend = get >>= \left -> guard (left > 0) *> put (left - 1)
      value = \case Field{} -> pass; _ -> spend
  when (isNothing $ execStateT (traverseAst (<$ spend) value id [s | s@SummarizeCommand{} <- ast]) maxKqlLength) $ tooLarge "The query, with its extends expanded,"
  -- Point at the offending token; T.breakOn finds its first occurrence, which
  -- is where a reader looks even if the name repeats later.
  let at (tok, msg, hint) = let before = fst (T.breakOn tok q) in QueryError{message = msg, column = T.length before + 1, width = T.length tok, hint}
      noHint (tok, msg) = (tok, msg, Nothing)
  let sourced = maybe ast ((: ast) . Source) srcM
  -- One SQL level aggregates once, so a second summarize can't read the first one's output.
  whenJust (guard (length [() | SummarizeCommand{} <- ast] > 1) *> (fst <$> T.breakOnAll "summarize" q !!? 1)) \before ->
    Left QueryError{message = "A query can have only one summarize", column = T.length before + 1, width = 9, hint = Just "Put every aggregation in one summarize, e.g. summarize max(duration), min(duration) by bin_auto(timestamp)"}
  first at $ maybeToLeft ast (unknownField sourced <|> noHint <$> (badTimespan ast <|> seriesOffMetrics sourced))


-- | @rate@/@increase@/@last@ follow a metric series (@series_id@), which only the
-- metrics table has; on spans they would fail at the database instead.
--
-- >>> first (.message) $ parseQueryDiagnosed Nothing "| summarize rate(duration) by bin_auto(timestamp)"
-- Left "rate() reads metric series; start the query with `metrics |`"
-- >>> isRight $ parseQueryDiagnosed (Just SMetrics) "| summarize rate(value) * 60, last(value) by bin_auto(timestamp), metric_name"
-- True
seriesOffMetrics :: [Section] -> Maybe (Text, Text)
seriesOffMetrics sections = do
  guard $ Source SMetrics `notElem` sections
  fn <- listToMaybe [fn | SummarizeCommand aggs _ <- sections, agg <- aggs, (fn, _) <- seriesLeaves agg]
  pure (display fn <> "(", display fn <> "() reads metric series; start the query with `metrics |`")


-- | The first @bin()@ width we cannot bucket by, as @(token, message)@.
--
-- Without this the width silently became five minutes, so
-- @summarize count(*) by bin(timestamp, 30sec)@ drew 5-minute buckets and said
-- nothing — the chart answered a different question than the one asked.
badTimespan :: [Section] -> Maybe (Text, Text)
badTimespan sections = listToMaybe [(t, msg) | SummarizeCommand _ by <- sections, Bin _ t <- binsOf by, Just msg <- [unsupportedTimespan t]]
  where
    binsOf by = [b | SummarizeByClause items <- maybeToList by, ByBinFunc b <- items]


-- | One-line rendering of a megaparsec failure. 'errorBundlePretty' draws a
-- multi-line caret diagram, which is unreadable in a toast, a chart overlay or
-- the strip under the query box — the places these errors surface. Keeping the
-- position and the unexpected/expecting pair says the same thing in one line.
renderParseError :: Text -> ParseErrorBundle Text Void -> QueryError
renderParseError q bundle =
  QueryError
    { message = "Syntax error at column " <> show col <> ": " <> fromMaybe detail missingValue
    , column = col
    , -- Underline from the failure to the end of the offending token, or one
      -- character when it sits at the very end of the input.
      width = max 1 (T.length (T.takeWhile (not . isSpace) (T.drop (col - 1) q)))
    , hint = Nothing
    }
  where
    (err :| _, _) = attachSourcePos errorOffset (bundleErrors bundle) (bundlePosState bundle)
    col = unPos (sourceColumn (snd err))
    detail = T.intercalate ", " . filter (not . T.null) . lines . toText . parseErrorTextPretty $ fst err
    missingValue = do
      op <- find (`T.isSuffixOf` q) ["==", "!=", ">=", "<=", ">", "<"]
      guard $ isRight $ parse parseQuery "" (q <> " 0")
      pure $ "Add a value after " <> op <> ", for example \"ERROR\" or 500."


-- | Reject bare identifiers that name no column, so a typo surfaces as a
-- pointed message at parse time instead of a raw @No field named …@ from
-- Postgres/TimeFusion after the query has been built and shipped.
--
-- A query's own aggregation/extend/project outputs are exempt: they are real
-- names downstream, and 'transformAST' hoists a post-summarize @where@ above the
-- summarize, so position can't distinguish them from columns. Metrics queries
-- read a different table entirely and are checked against its columns.
--
-- >>> isRight (parseQueryToAST "level == \"ERROR\" | summarize count() by kind | where count_ > 1")
-- True
-- >>> isRight (parseQueryToAST "kind == \"log\" | extend slow = duration | where slow > 5")
-- True
-- >>> parseQueryToAST "summarize count() by attribut"
-- Left "Unknown field \"attribut\". Did you mean \"attributes\"?"
--
-- @project x = x@ passes @x@ through rather than defining it, so @x@ must still be a
-- column; exempting it shipped @No field named span_id@ to TimeFusion:
--
-- >>> map (first (.message) . parseQueryDiagnosed Nothing) ["| project span_id = span_id", "message contains \"x\" | project message = message"]
-- [Left "Unknown field \"span_id\"",Left "Unknown field \"message\""]
-- >>> isRight (parseQueryToAST "| project body = body, trace_id = trace_id | take 5")
-- True
-- >>> isRight (parseQueryToAST "| extend slow = duration | project slow = slow")
-- True
--
-- A numeric argument is a literal, not a field:
-- >>> isRight (parseQueryToAST "summarize countif(coalesce(attributes.http.response.status_code, 0) >= 500)")
-- True
--
-- @*@ names every field only inside @count(*)@; in a filter it reached TimeFusion as a column, @*::text ~* …@,
-- which it cannot parse (an agent's MCP search, 2026-12-22):
-- >>> first (.message) $ parseQueryDiagnosed Nothing "* has \"Brand context is too large\""
-- Left "\"*\" is not a field"
-- >>> isRight (parseQueryDiagnosed Nothing "\"Brand context is too large\" | summarize count(*)")
-- True
--
-- Returns the identifier (so callers can locate it in the query), the message and a hint.
unknownField :: [Section] -> Maybe (Text, Text, Maybe Text)
unknownField sections = listToMaybe (starFilter <> mapMaybe check (collectSubjects sections))
  where
    starFilter = [("*", "\"*\" is not a field", Just "To search all text, write the value alone, e.g. \"timeout\"") | any (\(Subject _ root _) -> root == "*") (collectSubjects (filter (isJust . sectionExpr) sections))]
    -- Metrics read a different table, so they are checked against a different
    -- column set — not skipped. Skipping is what shipped `level == …` to
    -- TimeFusion as an unplannable `No field named level` (2026-08-30).
    fieldUniverse
      | Source SMetrics `elem` sections = metricsFieldUniverse
      | otherwise = otelFieldUniverse
    -- A number written as a scalar argument (`coalesce(status_code, 0)`) parses
    -- as a subject but names no field; it reaches SQL as the literal it is.
    isNumericLiteral t = not (T.null t) && T.all (\c -> isDigit c || c == '.') t
    dropPassThrough = \case
      ProjectCommand kvs -> ProjectCommand (filter (not . passThrough) kvs)
      ExtendCommand kvs -> ExtendCommand (filter (not . passThrough) kvs)
      s -> s
    passThrough (name, agg) = case agg of Plain (Subject entire _ _) _ -> name == entire; _ -> False
    check (Subject entire root _)
      | isNumericLiteral root || knownFieldRoot fieldUniverse root || root `elem` definedNames (map dropPassThrough sections) = Nothing
      | otherwise = Just (entire, "Unknown field \"" <> entire <> "\"", ((\s -> "Did you mean \"" <> s <> "\"?") <$> suggestFieldRoot fieldUniverse root) <|> ("To search text, quote it: \"" <> entire <> "\"" <$ guard (entire `elem` bareWords)))
    -- Words typed on their own (parsed as `isnotempty(word)`), where free text was likely meant.
    bareWords = concatMap (foldMap bare . sectionExpr) sections
    sectionExpr = \case
      Search e -> Just e
      WhereClause e -> Just e
      HavingClause e -> Just e
      SummarizeCommand{} -> Nothing
      ExtendCommand{} -> Nothing
      ProjectCommand{} -> Nothing
      SortCommand{} -> Nothing
      TakeCommand{} -> Nothing
      Source{} -> Nothing
      Analyze{} -> Nothing
    bare = \case
      Paren e -> bare e
      And a b -> bare a <> bare b
      Or a b -> bare a <> bare b
      BoolFunc (ScalarFunc "isnotempty" [Field (Subject entire _ _)]) -> [entire]
      (Cmp{}; Match{}; Regex{}; ValCmp{}; BoolFunc{}; FreeText{}; ArrayHas{}) -> []


-- | Result-column names a query introduces: explicit @extend@/@project@ keys
-- plus every aggregation's alias (or 'defaultAlias' when it has none).
--
-- >>> definedNames <$> parseQueryToAST "summarize count(), slow = avg(duration) by kind"
-- Right ["count_","slow"]
-- >>> definedNames <$> parseQueryToAST "summarize countif(duration > 2000000000), countif(duration > 10000000000), count(), count() by kind"
-- Right ["countif_","countif_1","count_","count_1"]
-- >>> definedNames <$> parseQueryToAST "summarize countif(duration > 2000000000), countif(duration > 10000000000), countif_1 = count()"
-- Right ["countif_","countif_2","countif_1"]
definedNames :: [Section] -> [Text]
definedNames sections =
  [ n
  | s <- sections
  , n <- case s of
      SummarizeCommand aggs _ -> map aggName aggs
      ExtendCommand kvs -> map fst kvs
      ProjectCommand kvs -> map fst kvs
      _ -> []
  ]


-- | The column name an aggregation produces: its alias, else 'defaultAlias'.
aggName :: AggFunction -> Text
aggName agg = fromMaybe (defaultAlias agg) (view (typed @(Maybe Text)) agg)
