module Models.Apis.LogQueries (
  percentile,
  errHashPrefix,
  patHashPrefix,
  cursorEpsilon,
  nudgeCursorBy,
  SDKTypes (..),
  sdkTypeNamed,
  ATError (..),
  PatternRow (..),
  SessionRow (..),
  SessionSummary (..),
  normalizeUrlPath,
  SqlSource (..),
  scopeUserSql,
  SecuredSql (..),
  selectLogTable,
  executeSecuredQuery,
  validateSqlQuery,
  hasProjectIdFilter,
  LogEndpoint (..),
  LogDataQuery (..),
  BrowserParams (..),
  ExplorerUrl (..),
  fetchLogPatterns,
  fetchSessions,
  comparePeriods,
  reportComparison,
  PeriodCounts (..),
  PeriodSort (..),
  SessionSort (..),
  SessionsRead (..),
  sessionSortLabel,
  ExpandKind (..),
  fetchEventExamples,
  selectChildSpansAndLogs,
  sessionUserDisplay,
  templateToLike,
  bucketWidthSecs,
  bucketRange,
  densifyBuckets,
  aggregatePageSize,
  sessionTagId,
)
where

import Control.Exception.Annotated (checkpoint, try)
import Data.Aeson qualified as AE
import Data.Annotation (toAnnotation)
import Data.Char (isDigit)
import Data.Default
import Data.Effectful.Hasql (Hasql, SecuredSql (..), SqlSource (..))
import Data.Effectful.Hasql qualified as Hasql
import Data.HashMap.Strict qualified as HM
import Data.List (elemIndex)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Display (Display, display)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Database.PostgreSQL.Simple.FromField (FromField)
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Database.PostgreSQL.Simple.ToField (ToField)
import Deriving.Aeson qualified as DAE
import Deriving.Aeson.Stock qualified as DAE
import Effectful
import Effectful.Concurrent (Concurrent)
import Effectful.Concurrent.Async (pooledForConcurrentlyN)
import Effectful.Labeled (Labeled)
import Effectful.Log (Log)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Hasql.Transaction qualified as Tx
import Hasql.Transaction.Sessions qualified as TxS
import Models.Apis.Cohorts qualified as Cohorts
import Models.Apis.LogPatterns qualified as LogPatterns
import Models.Ids qualified as Projects
import Models.Projects.Projects (demoProjectId)
import OpenTelemetry.Attributes qualified as OA
import Pkg.DeriveUtils (DB, WrappedEnumSC (..), WrappedEnumShow (..), rawSql)
import Pkg.Drain qualified as Drain
import Pkg.Parser hiding (scopedWhere)
import Pkg.Parser.Expr (flattenedOtelAttributes, isErrorSql, transformFlattenedAttribute)
import Pkg.Parser.Stats (Section (TakeCommand), Sources (..))
import Relude hiding (many, some)
import Relude.Extra.Foldable1 (maximum1, minimum1)
import System.Logging qualified as Log
import System.Tracing (Tracing, carryCtx, concurrentlyWithCtx, withSpan_)
import Utils (listToIndexHashMap, lookupVecNonEmptyText, replaceAllFormats, truncateHour)
import Web.FormUrlEncoded (FromForm)
import Web.HttpApiData (FromHttpApiData (..))


data SDKTypes
  = GoGin
  | GoBuiltIn
  | GoGorillaMux
  | GoFiber
  | GoDefault
  | GoOutgoing
  | PhpLaravel
  | PhpSymfony
  | JsExpress
  | JsNest
  | JsFastify
  | JsAdonis
  | JsNext
  | JavaSpringBoot
  | JsAxiosOutgoing
  | JsOutgoing
  | DotNet
  | PythonFastApi
  | PythonFlask
  | PythonDjango
  | PythonOutgoing
  | PhpSlim
  | GuzzleOutgoing
  | ElixirPhoenix
  | PythonPyramid
  | DotNetOutgoing
  | TestkitOutgoing
  | JavaSpring
  | JavaApacheOutgoing
  | JavaVertx
  | SDKUnknown
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake SDKTypes
  deriving (FromField, ToField) via WrappedEnumShow SDKTypes


-- | The inverse of 'show', as a table: every ingested record is looked up, and the derived 'Read'
-- parser allocated over 100 KB for each.
--
-- >>> (all (\t -> sdkTypeNamed (show t) == Just t) universe, sdkTypeNamed "unknown")
-- (True,Nothing)
sdkTypeNamed :: Text -> Maybe SDKTypes
sdkTypeNamed = inverseMap show


-- normalize URLPatg based off the SDKTypes. Should allow us have custom logic to parse and transform url paths into a form we are happy with, per library
-- >>> normalizeUrlPath GoGin 200 "GET" "https://monoscope.tech/abc/:bla?q=abc"
-- "https://monoscope.tech/abc/:bla"
-- >>> normalizeUrlPath GoGin 200 "GET" "/abc/:bla?q=abc"
-- "/abc/:bla"
--
-- >>> normalizeUrlPath GoGin 404 "GET" "https://monoscope.tech/abc/:bla?q=abc"
-- ""
--
-- >>> normalizeUrlPath JsExpress 200 "OPTIONS" "https://monoscope.tech/abc/:bla?q=abc"
-- ""
-- >>> normalizeUrlPath JsExpress 200 "PATCH" "https://monoscope.tech/abc/:bla?q=abc"
-- "https://monoscope.tech/abc/:bla"
--
normalizeUrlPath :: SDKTypes -> Int -> Text -> Text -> Text
-- NOTE: Temporary workaround due to storing complex paths in the urlPath, which should be unaccepted, and messes with our logic
normalizeUrlPath JsExpress _ "OPTIONS" _ = ""
normalizeUrlPath _ 404 _ _ = ""
normalizeUrlPath _ _ _ urlPath = T.takeWhile (/= '?') urlPath


data ATError = ATError
  { projectId :: Maybe Projects.ProjectId
  , when :: UTCTime
  , errorType :: Text
  , rootErrorType :: Text
  , message :: Text
  , rootErrorMessage :: Text
  , stackTrace :: Text
  , hash :: Maybe Text
  , technology :: Maybe SDKTypes
  , requestMethod :: Maybe Text
  , requestPath :: Maybe Text
  , spanId :: Maybe Text
  , traceId :: Maybe Text
  , serviceName :: Maybe Text
  , stack :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default, NFData)
  deriving (FromField, ToField) via Aeson ATError
  deriving (AE.FromJSON, AE.ToJSON) via DAE.Snake ATError


-- | The page predicate is inclusive (@timestamp <= cursor@, see "Pkg.Parser"), so a
-- cursor must be nudged off the boundary or the last row of a page repeats as the
-- first row of the next. One microsecond is the smallest step that achieves that;
-- anything larger silently *skips* every row in the gap. The load-more path used
-- @-0.001@ (a millisecond) and so could drop up to 999us of rows between pages —
-- easy to hit, since a busy project writes thousands of rows per millisecond.
cursorEpsilon :: NominalDiffTime
cursorEpsilon = 0.000001


-- | Shift an ISO-8601 cursor by @delta@; 'Nothing' if it doesn't parse.
--
-- >>> nudgeCursorBy cursorEpsilon "2026-05-08T10:00:00.000000Z"
-- Just "2026-05-08T10:00:00.000001Z"
-- >>> nudgeCursorBy (negate cursorEpsilon) "2026-05-08T10:00:00.000001Z"
-- Just "2026-05-08T10:00:00Z"
-- >>> nudgeCursorBy cursorEpsilon "not a timestamp"
-- Nothing
nudgeCursorBy :: NominalDiffTime -> Text -> Maybe Text
nudgeCursorBy delta = fmap (toText . iso8601Show . addUTCTime delta) . iso8601ParseM @Maybe @UTCTime . toString


-- | Which log-explorer data endpoint a URL targets. 'Data' serves logs/spans;
-- 'Sessions'/'Patterns' serve their respective aggregate views. The URL segment
-- is derived from the constructor name via 'WrappedEnumSC' (snake_case), so it
-- can't drift from the constructor.
data LogEndpoint = Data | Sessions | Patterns
  deriving stock (Eq, Show)
  deriving (Display) via WrappedEnumSC 'Nothing "" LogEndpoint


-- | Log-row data endpoint parameters. The log-list web component fetches the endpoint; the
-- shell (apiLogH) renders only chrome.
data LogDataQuery = LogDataQuery
  { query :: Maybe Text
  , cols :: Maybe Text
  , cursor :: Maybe UTCTime
  , direction :: Maybe PageDirection
  , since :: Maybe Text
  , from :: Maybe Text
  , to :: Maybe Text
  , source :: Maybe Text
  , targetSpans :: Maybe Text
  , sort :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (Default, FromForm)


-- | What the log-list component reads back off a data URL to re-fetch in the same scope;
-- the data handlers take environment and service from the session instead.
data BrowserParams = BrowserParams {json :: Maybe Bool, layout, environment, serviceScope :: Maybe Text}
  deriving stock (Generic, Show)
  deriving anyclass (Default)


-- | A log-explorer data URL's parameters. 'recent' polls for rows newer than 'cursor'.
-- Environment and service scope keep generated URLs in the page request's telemetry scope.
data ExplorerUrl = ExplorerUrl
  { query, cols, cursor, since, from, to, layout, source, environment, serviceScope :: Maybe Text
  , recent :: Bool
  }
  deriving stock (Generic)
  deriving anyclass (Default)


-- | Execute a user-provided SQL query with mandatory project_id filtering.
-- The projection is opaque (user/AI-supplied), so we keep the `sub.*` wrapper.
-- Works on both backends: TF expands `sub.*` via its WildcardFnArgExpander
-- analyzer rule; PG dispatches it to the `jsonb_build_array(record)` PL/pgSQL
-- overload installed by migration 0099. Both produce the same wire shape
-- (one jsonb array per row, in projection order).
-- SECURITY: validates the query for dangerous patterns and verifies a
-- project_id filter is present (the caller substitutes {{project_id}}).
-- The source is parsed at the dashboard/tool boundary instead of inferred from SQL
-- text: telemetry reads TimeFusion, and only 'SqlPostgres' reads Postgres.
executeSecuredQuery :: (DB es, Labeled "timefusion" Hasql :> es) => Projects.ProjectId -> SecuredSql -> Int -> Eff es (Either Text (V.Vector (V.Vector AE.Value)))
executeSecuredQuery pid (SecuredSql source userQuery) limit
  | not (validateSqlQuery userQuery) = pure $ Left "Query contains disallowed operations"
  | not (hasProjectIdFilter userQuery pid) = pure $ Left "Query must filter by project_id"
  | otherwise = case scopeUserSql (source == SqlPostgres) pid userQuery of
      Left err -> pure $ Left err
      Right scoped -> do
        let wrapped = rawSql ("SELECT jsonb_build_array(sub.*) FROM (" <> scoped <> ") sub") <> [HI.sql| LIMIT #{limit}|]
            -- On the shared Postgres pool the statement gets the same 30s deadline as chart SQL.
            run
              | source == SqlTimefusion = Hasql.withHasqlTimefusion (Hasql.interpUser wrapped)
              | otherwise = Hasql.labeledSession "user_sql" (one (OA.toAttribute <$> Hasql.userQueryOrigin)) (TxS.transaction TxS.ReadCommitted TxS.Read (Tx.sql "SET LOCAL statement_timeout = '30s'" *> Hasql.queryTx wrapped))
        resultE <- try @Hasql.HasqlException $ jsonArrayRows <$> run
        pure $ first (\e -> "Query execution failed: " <> toText (displayException e)) resultE


-- | Tables user SQL may read. Each is replaced by the project's slice of itself before the
-- statement runs, so no predicate the statement writes can widen what it reads.
tenantTables :: [Text]
tenantTables = ["otel_logs_and_spans", "otel_metrics", "apis.endpoints", "apis.endpoint_dependency_edges", "apis.error_hourly_stats", "apis.log_pattern_hourly_stats", "apis.prometheus_scrape_configs", "apis.check_results", "projects.replay_sessions"]


-- | Scope a user statement to its project at every tenant table it reads: a CTE filtering the
-- table by @project_id@ goes ahead of the statement's own (spliced into its WITH, so its
-- ORDER BY still holds). A bare name is shadowed by a CTE of the same name, which both
-- Postgres and DataFusion resolve ahead of the table, in subqueries too; a qualified name is
-- renamed to its CTE. String literals are left alone and comments are dropped, so neither
-- can hide a name; a literal where a table name goes is refused. Refused rather than run: WITH RECURSIVE, names with three or more parts, any other schema-qualified name (a prefix
-- reaches past the shadow) and public tables that are not tenant data. On Postgres the CTE is
-- NOT MATERIALIZED: one read twice would otherwise be materialized as a full-project scan
-- instead of inlining the statement's own time filter into each read.
--
-- >>> import Data.UUID qualified as UUID
-- >>> import Pkg.DeriveUtils (UUIDId (..))
-- >>> let pid = UUIDId UUID.nil
-- >>> scopeUserSql False pid "SELECT name FROM otel_logs_and_spans WHERE name <> 'apis.endpoints' ORDER BY 1"
-- Right "WITH otel_logs_and_spans AS (SELECT * FROM otel_logs_and_spans WHERE project_id = '00000000-0000-0000-0000-000000000000') SELECT name FROM otel_logs_and_spans WHERE name <> 'apis.endpoints' ORDER BY 1"
-- >>> scopeUserSql False pid "with x as (select host from apis . endpoints e) select e.host from x e"
-- Right "with tenant_apis_endpoints AS (SELECT * FROM apis.endpoints WHERE project_id = '00000000-0000-0000-0000-000000000000'), x as (select host from tenant_apis_endpoints e) select e.host from x e"
-- >>> scopeUserSql True pid "SELECT 1 FROM apis.endpoints"
-- Right "WITH tenant_apis_endpoints AS NOT MATERIALIZED (SELECT * FROM apis.endpoints WHERE project_id = '00000000-0000-0000-0000-000000000000') SELECT 1 FROM tenant_apis_endpoints"
--
-- Telemetry lives only in TimeFusion (0313 dropped it from Postgres). The CTE then shadowed
-- a missing table, which Postgres reported as 42P01 on the CTE itself:
--
-- >>> scopeUserSql True pid "SELECT 1 FROM otel_metrics"
-- Left "otel_metrics lives in TimeFusion, not Postgres"
-- >>> scopeUserSql False pid "SELECT 1 -- FROM users.users\nFROM otel_metrics /* x */"
-- Right "WITH otel_metrics AS (SELECT * FROM otel_metrics WHERE project_id = '00000000-0000-0000-0000-000000000000') SELECT 1  \nFROM otel_metrics  "
-- >>> map (isLeft . scopeUserSql False pid) (["SELECT * FROM users.users", "SELECT * FROM \"public\".otel_logs_and_spans", "SELECT * FROM datafusion.public.otel_logs_and_spans", "SELECT * FROM background_jobs", "WITH RECURSIVE r AS (SELECT 1) SELECT * FROM r", "SELECT 1 FROM users/**/.users"] :: [Text])
-- [True,True,True,True,True,True]
--
-- What the tokenizer cannot model is refused too, since each was a way out of the scoping:
-- a second statement (chart SQL runs over the simple protocol, which executes it unscoped),
-- E'' / U&'' strings and dollar quoting (mis-lexed, so code passed as a literal), and
-- functions that run SQL text or reach the server (query_to_xml('select … from users.users')).
--
-- >>> map (isLeft . scopeUserSql False pid) (["SELECT 1 FROM otel_metrics; SELECT * FROM otel_logs_and_spans", "SELECT E'\\'' FROM otel_metrics", "SELECT U&'a' FROM otel_metrics", "SELECT $$x$$ FROM otel_metrics", "SELECT query_to_xml('select 1', true, true, '') FROM otel_metrics", "SELECT pg_read_file('/etc/passwd') FROM otel_metrics", "SELECT dblink('x', 'y')"] :: [Text])
-- [True,True,True,True,True,True,True]
-- >>> isRight (scopeUserSql False pid "SELECT 'it''s; fine' AS e FROM otel_metrics;")
-- True
--
-- sqlScope_stringLiteralTableName_isRefused: DataFusion reads a quoted string wherever a name goes,
-- so @FROM 'otel_logs_and_spans'@ read the table past its shadow. A literal anywhere else is a value.
--
-- >>> map (isLeft . scopeUserSql False pid) (["SELECT 1 FROM 'otel_logs_and_spans'", "SELECT 1 FROM otel_metrics m, 'otel_logs_and_spans'", "SELECT 1 FROM otel_metrics JOIN ('otel_logs_and_spans') ON TRUE", "SELECT 1 FROM public.'otel_logs_and_spans'", "SELECT 1 FROM (SELECT 2 FROM 'otel_metrics') s"] :: [Text])
-- [True,True,True,True,True]
-- >>> map (isRight . scopeUserSql False pid) (["SELECT 'a', 'b' FROM otel_metrics WHERE name IN ('a', 'b')", "SELECT substring(m.name FROM 'x') FROM otel_metrics m JOIN otel_logs_and_spans s ON s.name = 'y'", "SELECT 1 FROM otel_metrics CROSS JOIN (VALUES ('p50', 0.5), ('p75', 0.75)) AS q(n, p)"] :: [Text])
-- [True,True,True]
--
-- A quoted keyword, or one after AS, is an alias and keeps the FROM list open; VALUES is a
-- clause only straight after a parenthesis:
--
-- >>> map (isLeft . scopeUserSql False pid) (["SELECT 1 FROM otel_metrics \"where\", 'otel_logs_and_spans'", "SELECT 1 FROM otel_metrics \"select\", 'otel_logs_and_spans'", "SELECT 1 FROM otel_metrics m, otel_logs_and_spans \"Group\", 'otel_metrics'", "SELECT 1 FROM otel_metrics AS where, 'otel_logs_and_spans'", "SELECT 1 FROM otel_metrics values, 'otel_logs_and_spans'", "SELECT 1 FROM (SELECT 1) \"order\" JOIN otel_metrics ON TRUE, 'otel_logs_and_spans'"] :: [Text])
-- [True,True,True,True,True,True]
-- >>> map (isRight . scopeUserSql False pid) (["SELECT \"where\".name, 'x' FROM otel_metrics \"where\" WHERE \"where\".name = 'y' ORDER BY 1", "SELECT \"order\", 'a' FROM otel_metrics GROUP BY 1, 2"] :: [Text])
-- [True,True]
--
-- Sleeping only holds a connection every tenant shares.
--
-- >>> isLeft (scopeUserSql False pid "SELECT 1 FROM pg_sleep(600)")
-- True
--
-- evalFunction_refused: the schema ships @eval(text)@, which runs its argument as SQL, so any table
-- named inside that literal was read unscoped.
--
-- >>> isLeft (scopeUserSql True pid "SELECT eval('select count(*)::int from apis.endpoints') FROM otel_metrics")
-- True
--
-- Postgres nests block comments, so one holding @/*@ ran on past where this lexer ended it, and a
-- quote read here as opening a literal was code there. Tablefunc's crosstab/connectby, text
-- search's ts_stat/ts_rewrite and TimescaleDB's job and chunk functions run SQL text from a
-- literal or change the database.
--
-- >>> map (isLeft . scopeUserSql False pid) (["SELECT 1 /* /* */ ' */ FROM users.users --'", "SELECT * FROM crosstab('select 1 from users.users') AS t(a int)", "SELECT * FROM crosstab3('select 1')", "SELECT * FROM connectby('users.users', 'id', 'p', '1', 0)", "SELECT ts_stat('select 1')", "SELECT ts_rewrite('a', 'select 1')", "SELECT drop_chunks('otel_metrics', now())", "SELECT add_retention_policy('x', interval '1d')", "SELECT remove_compression_policy('x')", "SELECT compress_chunk('x')", "SELECT decompress_chunk('x')", "SELECT set_chunk_time_interval('x', interval '1d')", "SELECT alter_job(1, scheduled => false)", "SELECT delete_job(1)", "SELECT run_job(1)", "SELECT add_job('f', '1h')"] :: [Text])
-- [True,True,True,True,True,True,True,True,True,True,True,True,True,True,True,True]
-- >>> isRight (scopeUserSql False pid "SELECT set_name, add_count, ts_start FROM otel_metrics /* a */")
-- True
--
-- TimeFusion's own catalog and functions serve every tenant: its stats name other projects,
-- and its profiler switch is process-wide.
--
-- >>> map (isLeft . scopeUserSql False pid) (["SELECT * FROM timefusion_stats", "SELECT timefusion_heap_profile(true)"] :: [Text])
-- [True,True]
--
-- A TimeFusion raw query goes to the simple protocol unwrapped, so a bare admin verb would
-- hit the shared store's control plane. Only SELECT/WITH leads, and a WITH-prefixed DML is
-- refused; GROUP BY ROLLUP stays legal because only a leading ROLLUP is rejected.
--
-- >>> map (isLeft . scopeUserSql False pid) (["HANDOFF", "FLUSH", "EXPIRE PROJECT 'p' OLDER THAN 30 DAYS", "VACUUM otel_metrics RETAIN 0 HOURS", "OPTIMIZE otel_metrics", "FLAG SET x off", "ROLLUP PAUSE", "DELTA HISTORY otel_metrics", "SET statement_timeout = 0", "CREATE EXTERNAL TABLE t STORED AS PARQUET LOCATION '/etc'", "COPY otel_metrics TO '/tmp/x'", "WITH x AS (SELECT 1) DELETE FROM otel_metrics WHERE project_id = x"] :: [Text])
-- [True,True,True,True,True,True,True,True,True,True,True,True]
--
-- Mixed case, SELECT … INTO, and EXPLAIN ANALYZE DELETE (which runs the delete) are refused;
-- a quoted identifier named like a verb is conservatively refused too (telemetry never needs it):
--
-- >>> map (isLeft . scopeUserSql False pid) (["hAnDoFf", "SELECT a INTO t FROM otel_metrics", "EXPLAIN ANALYZE DELETE FROM otel_metrics", "SELECT \"update\" FROM otel_metrics"] :: [Text])
-- [True,True,True,True]
-- >>> isRight (scopeUserSql False pid "SELECT count(*) FROM otel_metrics GROUP BY ROLLUP (name)")
-- True
scopeUserSql :: Bool -> Projects.ProjectId -> Text -> Either Text Text
scopeUserSql postgres pid sql = do
  let toks = dropTrailingSemicolon $ tokenizeSql sql
      names = [ps | SqlName ps _ <- toks]
      singleNames = [n | SqlName [n] _ <- toks]
  Relude.when (any isSemicolon toks) $ Left "Only one statement is allowed"
  Relude.when (any (\case SqlComment nested _ -> nested; _ -> False) toks) $ Left "Nested comments are not supported"
  Relude.when (or $ zipWith unlexable toks (drop 1 toks)) $ Left "E'', U&'' and dollar-quoted strings are not supported"
  Relude.when (["with", "recursive"] `elem` zipWith (<>) names (drop 1 names)) $ Left "Recursive queries are not supported"
  let code = filter (not . blank) toks
  Relude.when (literalTable (one (False, False)) Nothing $ zip (zipWith keyword (Nothing : map Just code) code) code) $ Left "A table name cannot be a string literal"
  -- Read-only: must lead with SELECT/WITH (so a bare admin verb or DDL on the unwrapped
  -- TimeFusion simple-protocol path is refused), and no data-modifying verb anywhere (catches
  -- WITH x AS (…) DELETE and SELECT … INTO). Leading-only rejection keeps GROUP BY ROLLUP legal.
  whenJust (guard (maybe True (`notElem` ["select", "with"]) (listToMaybe singleNames)) $> "not a SELECT" <|> find (`elem` ["insert", "update", "delete", "merge", "into"]) singleNames) \v ->
    Left $ "Only read-only SELECT queries are allowed (" <> v <> ")"
  whenJust (find disallowed names) \ps -> Left $ T.intercalate "." ps <> " is not available to queries"
  let used = filter (\t -> any ((== t) . T.intercalate ".") names) tenantTables
  whenJust (guard postgres *> find (`elem` ["otel_logs_and_spans", "otel_metrics"]) used) \t -> Left $ t <> " lives in TimeFusion, not Postgres"
  let cte t = alias t <> bool " AS (" " AS NOT MATERIALIZED (" postgres <> "SELECT * FROM " <> t <> " WHERE project_id = '" <> pid.toText <> "')"
      render = foldMap \case
        SqlLit l -> l
        SqlOther c -> one c
        SqlComment{} -> " "
        SqlName ps raw -> let t = T.intercalate "." ps in if length ps > 1 && t `elem` tenantTables then alias t else raw
      (lead, rest) = break isName toks
      isName = \case SqlName{} -> True; _ -> False
      ctes = T.intercalate ", " (cte <$> used)
  pure
    $ if
      | null used -> render toks
      | (SqlName ["with"] w : more) <- rest -> render lead <> w <> " " <> ctes <> "," <> render more
      | otherwise -> "WITH " <> ctes <> " " <> render toks
  where
    isSemicolon = \case SqlOther ';' -> True; _ -> False
    dropTrailingSemicolon ts = case dropWhile blank (reverse ts) of SqlOther ';' : rest -> reverse rest; _ -> ts
    unlexable a b = case (a, b) of
      (SqlName ["e"] _, SqlLit _); (SqlName ["u"] _, SqlOther '&'); (SqlOther '$', _) -> True
      _ -> False
    bare = \case SqlName [k] raw | T.all (/= '"') raw -> Just k; _ -> Nothing
    -- A quoted word, or any word straight after AS, is a name: as a keyword, the alias in
    -- @FROM t "where", 'x'@ ended the FROM list and let @'x'@ through as a value.
    keyword prev t = bare t <* guard ((bare =<< prev) /= Just "as")
    -- Scopes nest by parenthesis as (opened by a SELECT, inside a FROM list).
    literalTable scopes@((query, inFrom) :| outer) prev = \case
      [] -> False
      t@(k, tok) : rest ->
        let lead = case prev of
              Just (Just p, _) -> (p == "from" && query) || p `elem` ["join", "lateral", "only", "table"]
              Just (_, SqlOther c) -> c == '.' || (c `elem` [',', '('] && inFrom)
              _ -> False
            next s = literalTable s (Just t) rest
         in case (k, tok) of
              (_, SqlLit _) -> lead || next scopes
              (_, SqlOther '(') -> next ((False, lead) :| toList scopes)
              (_, SqlOther ')') -> next (fromMaybe scopes (nonEmpty outer))
              (Just "select", _) -> next ((True, False) :| outer)
              (Just w, _)
                | w `elem` ["from", "join"] -> next ((query, query || w == "join") :| outer)
                | w `elem` ["where", "group", "having", "order", "limit", "offset", "window", "union", "intersect", "except", "qualify", "fetch"] -> next ((query, False) :| outer)
                -- VALUES is no reserved word, so elsewhere it can be a table alias.
                | w == "values", Just (_, SqlOther '(') <- prev -> next ((query, False) :| outer)
              _ -> next scopes
    alias t = bool t ("tenant_" <> T.replace "." "_" t) ("." `T.isInfixOf` t)
    schemas = ["apis", "monitors", "projects", "telemetry", "tests", "users", "public", "information_schema"]
    disallowed = \case
      [n] ->
        n
          `elem` ["eval", "background_jobs", "background_jobs_long", "otel_metrics_meta", "query_cache", "rum_panel_cache", "schema_migrations", "current_setting", "set_config", "connectby", "ts_stat", "ts_rewrite", "drop_chunks", "compress_chunk", "decompress_chunk", "alter_job", "delete_job", "run_job", "add_job", "add_dimension", "create_hypertable", "move_chunk", "reorder_chunk", "refresh_continuous_aggregate", "set_chunk_time_interval", "set_integer_now_func", "set_number_partitions", "set_adaptive_chunking"]
          || ("otel_" `T.isPrefixOf` n && n `notElem` tenantTables)
          || any (`T.isPrefixOf` n) ["pg_", "lo_", "dblink", "query_to_xml", "table_to_xml", "schema_to_xml", "database_to_xml", "cursor_to_xml", "crosstab", "timescaledb_", "_timescaledb", "timefusion_"]
          || (any (`T.isPrefixOf` n) ["add_", "remove_"] && "_policy" `T.isSuffixOf` n)
      [q, n] -> (q `elem` schemas || any (`T.isPrefixOf` q) ["pg_", "_timescaledb", "timescaledb", "timefusion"]) && (q <> "." <> n) `notElem` tenantTables
      _ -> True


-- | Each query path projects a single jsonb-array column per row (via
-- inlined @jsonb_build_array(...)@); this decodes that wire shape into
-- the positional 'V.Vector AE.Value' rows callers index into.
jsonArrayRows :: [AE.Value] -> V.Vector (V.Vector AE.Value)
jsonArrayRows rows = V.fromList [arr | AE.Array arr <- rows]


-- | Whether the statement's own code compares @project_id@ with this project's id.
--
-- >>> import Data.UUID qualified as UUID
-- >>> import Pkg.DeriveUtils (UUIDId (..))
-- >>> let pid = UUIDId UUID.nil; nil = "'00000000-0000-0000-0000-000000000000'"
-- >>> map (`hasProjectIdFilter` pid) ["SELECT 1 FROM t WHERE project_id=" <> nil, "SELECT 1 FROM t e WHERE e.project_id = " <> nil <> " AND x"]
-- [True,True]
--
-- projectIdFilter_inLiteralOrComment_doesNotCount: a substring check counted the id wherever the
-- text held it, in a comment or a quoted column name too.
--
-- >>> map (`hasProjectIdFilter` pid) ["SELECT 1 FROM t -- project_id=" <> nil, "SELECT 1 AS \"project_id=" <> nil <> "\" FROM t", "SELECT 'project_id = ''00000000-0000-0000-0000-000000000000''' FROM t"]
-- [False,False,False]
hasProjectIdFilter :: Text -> Projects.ProjectId -> Bool
hasProjectIdFilter query pid = any isFilter $ tails $ filter (not . blank) $ tokenizeSql query
  where
    isFilter = \case
      SqlName ps _ : SqlOther '=' : SqlLit l : _ -> viaNonEmpty last ps == Just "project_id" && l == "'" <> pid.toText <> "'"
      _ -> False


-- | Validate SQL query: must be a SELECT and must not contain any statement
-- terminator, comment marker, DDL/DML keyword, or catalog reference.
validateSqlQuery :: Text -> Bool
validateSqlQuery query = "select" `T.isInfixOf` q && not (any (`T.isInfixOf` q) forbidden)
  where
    q = T.toLower query
    forbidden = ["insert ", "update ", "delete ", "drop ", "truncate ", "alter ", "create ", "grant ", "revoke ", "copy ", "execute ", "explain ", "set ", "; ", "--", "/*", "*/", "information_schema", "pg_catalog", "pg_"] :: [Text]


selectLogTable :: (DB es, IOE :> es, Labeled "timefusion" Hasql :> es, Log :> es, Time.Time :> es, Tracing :> es) => Projects.ProjectId -> [Section] -> Text -> Maybe PageCursor -> (Maybe UTCTime, Maybe UTCTime) -> [Text] -> Maybe Sources -> Maybe Text -> Maybe Text -> Maybe Text -> Eff es (Either Text (V.Vector (V.Vector AE.Value), [Text], Int))
selectLogTable pid typedAST queryText cursorM dateRange projectedColsByUser source targetSpansM environment service = do
  now <- Time.currentTime
  Cohorts.resolve pid now typedAST >>= fmap join . traverse \resolved -> do
    -- The public demo, read anonymously, returns at most a page whatever its KQL asks for.
    let queryAST = if pid == demoProjectId then resolved <> [TakeCommand $ foldr min defaultQueryLimit [n | TakeCommand n <- resolved]] else resolved
        scope = mkScopedQuery pid dateRange environment service
        cfg = (applyScopedQuery scope $ defSqlQueryCfg pid now source targetSpansM){cursorM, projectedColsByUser}
        (q, queryComponents) = queryASTToComponents cfg queryAST
        canonicalOrder = case cursorM of Just (PageCursor PageNewer _) -> V.reverse; _ -> identity

    Log.logTrace
      "Query Debug Info"
      ( AE.object
          [ "original_query_input" AE..= queryText
          , "parsed_query_ast" AE..= show queryAST
          , "generated_sql_query" AE..= q
          , "project_id" AE..= pid
          , "source" AE..= source
          , "target_spans" AE..= fromMaybe "" targetSpansM
          , "time_range_from" AE..= fmap (toText . iso8601Show) (fst dateRange)
          , "time_range_to" AE..= fmap (toText . iso8601Show) (snd dateRange)
          , "current_time_used_for_defaults" AE..= toText (iso8601Show now)
          ]
      )

    let tbl = display (fromMaybe SSpans source)
    result <-
      withSpan_
        ("SELECT " <> tbl)
        [ ("db.system.name", OA.toAttribute ("postgresql" :: Text))
        , ("db.operation.name", OA.toAttribute ("SELECT" :: Text))
        , ("db.collection.name", OA.toAttribute (tbl :: Text))
        , ("db.query.text", OA.toAttribute q)
        , ("monoscope.kql.query", OA.toAttribute queryText)
        , ("monoscope.project.id", OA.toAttribute pid.toText)
        , ("monoscope.kql.source", OA.toAttribute (maybe "" (toText . show) source :: Text))
        , ("monoscope.kql.target_spans", OA.toAttribute (fromMaybe "" targetSpansM))
        ]
        $ try @SomeException
        $ Hasql.retryTransientEff Hasql.readBudgetMicros "log-explorer.data"
        $ checkpoint (toAnnotation ("selectLogTable", q))
        $ Hasql.withHasqlTimefusion (jsonArrayRows <$> Hasql.interpUser (rawSql q))
    let paged :: Either Text (V.Vector (V.Vector AE.Value), [Text], Int)
        paged = case result of
          Left e -> Left $ Hasql.failureMessage e
          Right logItemsV
            | queryComponents.hasCountOver ->
                let count = fromMaybe 0 do
                      firstRow <- logItemsV V.!? 0
                      AE.Number n <- firstRow V.!? (V.length firstRow - 1)
                      pure $ round n
                 in Right (canonicalOrder $ V.map (\v -> V.take (V.length v - 1) v) logItemsV, queryComponents.toColNames, count)
            -- No count(*) OVER(): the overflow row detects hasMore, signalled by
            -- returning count > rows length.
            | otherwise ->
                let limit = fromMaybe defaultQueryLimit queryComponents.takeLimit
                    hasOverflow = V.length logItemsV > limit
                    page = if hasOverflow then V.take limit logItemsV else logItemsV
                    rows = canonicalOrder page
                 in Right (rows, queryComponents.toColNames, V.length rows + bool 0 1 hasOverflow)
    forM paged \(rows, cols, count) -> (,cols,count) <$> gateReplayTags pid cols rows


-- | Drop the @session;@ summary tag from rows whose session has no screen
-- recording. That tag is what renders the Replay button in the log list, but
-- 'Telemetry.generateSummary' stamps it at ingest time — before a recording can
-- exist, and for every SDK that sets @session.id@ whether it records or not. The
-- truth lives in @projects.replay_sessions@ (Postgres, never telemetry), so it
-- is only knowable here, at read time. Without this every browser span offers a
-- Replay that opens an empty player.
--
-- The detail panel is unaffected: it regenerates the summary from the row and
-- already skips @session;@ (see 'Utils.summaryForDetailView').
gateReplayTags :: DB es => Projects.ProjectId -> [Text] -> V.Vector (V.Vector AE.Value) -> Eff es (V.Vector (V.Vector AE.Value))
gateReplayTags pid colNames rows = case elemIndex "summary" (listToColNames colNames) of
  Nothing -> pure rows
  Just i -> case ordNub [sid | r <- V.toList rows, Just (AE.Array els) <- [r V.!? i], AE.String s <- V.toList els, Just sid <- [sessionTagId s]] of
    [] -> pure rows
    sids -> do
      ok <- replayedSessionIds pid sids
      let keep (AE.String s) = maybe True (`S.member` ok) (sessionTagId s)
          keep _ = True
          prune (AE.Array els) = AE.Array (V.filter keep els)
          prune v = v
      pure $ V.map (V.imap \j c -> if j == i then prune c else c) rows


-- | Which of @sids@ have a screen recording (a @projects.replay_sessions@
-- row). Shared by 'gateReplayTags' and 'fetchSessions'. Keyed on the parsed
-- UUID, not its text: an SDK emitting an uppercase id round-trips through
-- UUID.toText as lowercase and would never match itself.
replayedSessionIds :: DB es => Projects.ProjectId -> [UUID.UUID] -> Eff es (S.Set UUID.UUID)
replayedSessionIds _ [] = pure S.empty
replayedSessionIds pid sids = S.fromList <$> Hasql.interp [HI.sql| SELECT session_id FROM projects.replay_sessions WHERE project_id = #{pid} AND session_id = ANY(#{sids}::uuid[]) |]


-- | The id in a @session;\<style\>⇒\<id\>@ summary element, when it is a UUID.
-- Sessions derived from a user id\/email (backend SDKs without @setSession@) are
-- not UUIDs and can never have a recording, so they parse as 'Nothing' and the
-- tag is left alone.
--
-- >>> sessionTagId "session;right-badge-neutral⇒fb42636e-ef32-43ac-a2f8-89904e87ba0f"
-- Just fb42636e-ef32-43ac-a2f8-89904e87ba0f
--
-- >>> sessionTagId "session;right-badge-neutral⇒anon@example.com"
-- Nothing
--
-- >>> sessionTagId "user id;right-badge-neutral⇒fb42636e-ef32-43ac-a2f8-89904e87ba0f"
-- Nothing
sessionTagId :: Text -> Maybe UUID.UUID
sessionTagId el
  | "session;" `T.isPrefixOf` el = UUID.fromText $ T.drop 1 $ T.dropWhile (/= '⇒') el
  | otherwise = Nothing


-- | Return spans that are transitive descendants of @seedSpanIds@ within
-- @traceIds@. Strategy: one cheap index scan on @(project_id, trace_id)@ to
-- pull all candidate spans in those traces, then walk
-- @parent_id → context___span_id@ in memory to keep only true descendants.
--
-- Why not a recursive CTE in SQL: @otel_logs_and_spans@ is a huge
-- partitioned table; a CTE would issue one indexed probe per tree level,
-- whereas the bounded scan here is a single pass and the result set is
-- already capped at 2000 rows so the in-memory walk is negligible.
--
-- The store is chosen here rather than by the caller, for the same reason as
-- 'Telemetry.otelRecordByProjectAndId': telemetry lives in TimeFusion, and an
-- unrouted read silently resolves against a Postgres table that is empty in
-- production — the trace tree would just render no children.
selectChildSpansAndLogs :: (Labeled "timefusion" Hasql :> es, Time.Time :> es) => Projects.ProjectId -> [Text] -> V.Vector Text -> V.Vector Text -> (Maybe UTCTime, Maybe UTCTime) -> V.Vector Text -> Eff es [V.Vector AE.Value]
-- Skipping the SQL round-trip on an empty seed set matters: 'keepDescendantsOf'
-- would also return [] but we'd pay for the query first.
selectChildSpansAndLogs _ _ _ seedSpanIds _ _ | V.null seedSpanIds = pure []
selectChildSpansAndLogs pid projectedColsByUser traceIds seedSpanIds dateRange excludedSpanIds = do
  now <- Time.currentTime
  let qConfig = defSqlQueryCfg pid now (Just SSpans) Nothing
      (r, colNames) = getProcessedColumns projectedColsByUser qConfig.defaultSelect
      traceIdsList = V.toList traceIds
      excludedList = V.toList excludedSpanIds
      dateRangeSql = case dateRange of
        (Nothing, Just b) -> [HI.sql| AND timestamp BETWEEN #{b} AND #{now} |]
        (Just a, Just b) -> let a' = addUTCTime (-30) a; b' = addUTCTime 30 b in [HI.sql| AND timestamp BETWEEN #{a'} AND #{b'} |]
        _ -> mempty
  rawRows :: [AE.Value] <-
    Hasql.withHasqlTimefusion
      $ Hasql.interp
      $ rawSql ("SELECT jsonb_build_array(" <> r <> ") FROM otel_logs_and_spans WHERE project_id=")
      <> [HI.sql|#{pid.toText}::text|]
      <> dateRangeSql
      <> [HI.sql| AND context___trace_id=ANY(#{traceIdsList}) AND parent_id IS NOT NULL AND id::text != ALL(#{excludedList}) ORDER BY timestamp DESC LIMIT 2000|]
  -- 'colNames' from getProcessedColumns retains "<expr> as <alias>" entries;
  -- strip to bare aliases so the index map matches what callers / 'lookupVecTextByKey'
  -- look up (e.g. "latency_breakdown", "parent_id").
  pure $ keepDescendantsOf (listToIndexHashMap (listToColNames colNames)) seedSpanIds $ jsonArrayRows rawRows


-- | Keep only rows that are transitive descendants of any @seedSpanIds@
-- entry, walking @parent_id → context___span_id@ (the latter aliased as
-- @latency_breakdown@ in projected results). Trims the broad SQL fetch in
-- 'selectChildSpansAndLogs' to actual sub-trees rooted at the matched spans
-- — never sibling/parent/uncle spans that share a trace_id but failed the
-- predicate.
--
-- Seed rows themselves are NOT included in the output; callers already hold
-- them (in 'requestVecs') and we only return strict descendants.
keepDescendantsOf :: HM.HashMap Text Int -> V.Vector Text -> V.Vector (V.Vector AE.Value) -> [V.Vector AE.Value]
keepDescendantsOf colIdxMap seedSpanIds rows =
  let sid r = lookupVecNonEmptyText r colIdxMap "latency_breakdown"
      childrenByParent :: HM.HashMap Text [V.Vector AE.Value]
      childrenByParent = HM.fromListWith (<>) [(p, [r]) | r <- V.toList rows, Just p <- [lookupVecNonEmptyText r colIdxMap "parent_id"]]
      seeds = V.toList seedSpanIds
      go _ [] acc = reverse acc
      go visited (s : rest) acc =
        let newKids = filter (maybe False (`S.notMember` visited) . sid) $ HM.findWithDefault [] s childrenByParent
            newSids = mapMaybe sid newKids
         in go (foldr S.insert visited newSids) (newSids <> rest) (newKids <> acc)
   in go (S.fromList seeds) seeds []


-- | @hashes@ carries the pattern's own hash plus any merged member hashes
-- (@toXXHash@ of the drain template). These map to the @pat:\<hash\>@ tags the
-- ingestion drain-flush appends to each row's @hashes@ column, so the inline
-- expand can fetch example events by tag match rather than a lossy summary
-- ILIKE. Only populated for the persisted @summary@ patterns (the only source
-- field that tags rows today); empty otherwise.
data PatternRow = PatternRow {logPattern :: Text, count :: Int64, level :: Maybe Text, service :: Maybe Text, volume :: [Int], mergedCount :: Int, isError :: Bool, hashes :: [Text]}


-- | Display name for a session row: prefers email, then name, then user ID.
--
-- >>> sessionUserDisplay (Just "alice@example.com") (Just "Alice") (Just "u1")
-- "alice@example.com"
-- >>> sessionUserDisplay Nothing Nothing (Just "u1")
-- "u1"
-- >>> sessionUserDisplay Nothing Nothing Nothing
-- "\8212"
sessionUserDisplay :: Maybe Text -> Maybe Text -> Maybe Text -> Text
sessionUserDisplay email name uid = fromMaybe "\8212" $ email <|> name <|> uid


-- | One aggregated session row for the Sessions visualization.
--
-- @landingUrl@, @userAgent@, and @firstError@ are first-observed-by-timestamp
-- values taken from the raw events in the session. They're what turns a row
-- from "some session by some user" into something a support engineer can
-- recognize at a glance (where did they land, what are they on, what broke).
data SessionRow = SessionRow
  { sessionId :: Text
  , userId :: Maybe Text
  , userEmail :: Maybe Text
  , userName :: Maybe Text
  , eventCount :: Int64
  , errorCount :: Int64
  , firstSeen :: UTCTime
  , lastSeen :: UTCTime
  , durationNs :: Int64
  , services :: V.Vector Text
  , landingUrl :: Maybe Text
  , userAgent :: Maybe Text
  , firstError :: Maybe Text
  , hasReplay :: Bool
  -- ^ Whether a screen recording exists for this session (a
  -- @projects.replay_sessions@ row). The Replay action is hidden without one.
  }
  deriving stock (Generic, Show)


-- | The first page carries the header (summary tiles + service count); load-more pages
-- and live polls merge rows into a list that already has one.
data SessionsRead = WithHeader | RowsOnly
  deriving stock (Eq, Show)


-- | One session of the Sessions viz, as the grouped scan returns it.
data SessionAggRow = SessionAggRow
  { sessionId :: Text
  , userId :: Maybe Text
  , userEmail :: Maybe Text
  , userName :: Maybe Text
  , eventCount :: Int64
  , errorCount :: Int64
  , firstSeen :: UTCTime
  , lastSeen :: UTCTime
  , services :: Maybe (V.Vector Text)
  }
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | One session seen from two pieces of a window: what a single read of both would have returned.
instance Semigroup SessionAggRow where
  a <> b =
    SessionAggRow
      { sessionId = a.sessionId
      , userId = max a.userId b.userId
      , userEmail = max a.userEmail b.userEmail
      , userName = max a.userName b.userName
      , eventCount = a.eventCount + b.eventCount
      , errorCount = a.errorCount + b.errorCount
      , firstSeen = min a.firstSeen b.firstSeen
      , lastSeen = max a.lastSeen b.lastSeen
      , services = V.fromList . ordNub . V.toList <$> a.services <> b.services
      }


-- | A window cut into pieces, newest first: three hours each for the last twelve, which are the slowest to
-- read, then the rest of that day, then two days each. Each piece is its lower bound and an exclusive upper
-- bound, which the newest leaves out as it ends where the window does. An open window is one piece.
--
-- >>> import Data.Time (UTCTime (..))
-- >>> let hour n = addUTCTime (n * 3600) (UTCTime (toEnum 60000) 0)
-- >>> sessionPieces (Just $ hour 0, Just $ hour 5) == [(Just $ hour 2, Nothing), (Just $ hour 0, Just $ hour 2)]
-- True
-- >>> map (length . sessionPieces . bimap (fmap hour) (fmap hour)) [(Just 0, Just 3), (Just 0, Just 24), (Just 0, Just 720), (Just 0, Just 0), (Nothing, Just 9), (Just 0, Nothing)]
-- [1,5,20,1,1,1]
-- >>> let pieces = sessionPieces (Just $ hour 0, Just $ hour 200) in map snd (drop 1 pieces) == map fst (take (length pieces - 1) pieces) && (fst <$> viaNonEmpty last pieces) == Just (Just $ hour 0)
-- True
sessionPieces :: (Maybe UTCTime, Maybe UTCTime) -> [(Maybe UTCTime, Maybe UTCTime)]
sessionPieces = \case
  (Just from, Just to) ->
    let cuts = map Just $ takeWhile (> from) $ map (\h -> addUTCTime (negate $ h * 3600) to) $ [3, 6, 9, 12] <> iterate (+ 48) 24
     in zip (cuts <> [Just from]) (Nothing : cuts)
  (from, _) -> [(from, Nothing)]


-- | The rows of a query over each of 'sessionPieces', newest piece first, four read at a time.
readInPieces
  :: (Concurrent :> es, HI.DecodeRow a, IOE :> es, Labeled "timefusion" Hasql :> es)
  => (Maybe UTCTime, Maybe UTCTime) -> ((Maybe UTCTime, Maybe UTCTime) -> HI.Sql) -> Eff es [a]
readInPieces range toSql = do
  carry <- carryCtx
  fold <$> pooledForConcurrentlyN 4 (sessionPieces range) (carry . Hasql.withHasqlTimefusion . Hasql.interp . toSql)


-- | Build a WHERE body always scoped to the project, ANDed with the user
-- filters and the date-range clause. `QueryComponents.whereClause` carries only
-- user-supplied filters (see `Pkg.Parser.sqlFromQueryComponents` where
-- `project_id` is attached separately via `buildWhere`), so any caller that
-- embeds `whereClause` into its own SQL must scope it here — otherwise a
-- non-empty user filter silently bypasses project isolation.
--
-- >>> scopedWhere "p1" Nothing "" ""
-- "project_id='p1'"
-- >>> scopedWhere "p1" (Just "") "" ""
-- "project_id='p1'"
-- >>> scopedWhere "p1" (Just "level='error'") "timestamp > now()" ""
-- "project_id='p1' AND (level='error') AND timestamp > now()"
--
-- The environment predicate is a scope like the project and the date range, so it joins them
-- rather than the user's clause — a query the reader typed must stay recognisable in the SQL:
--
-- >>> scopedWhere "p1" (Just "level='error'") "" "env = 'prod'"
-- "project_id='p1' AND (level='error') AND env = 'prod'"
scopedWhere :: Text -> Maybe Text -> Text -> Text -> Text
scopedWhere pidTxt mUser dateClause envClause =
  T.intercalate " AND " $ ("project_id='" <> pidTxt <> "'") : filter (not . T.null) [foldMap (\w -> if T.null w then "" else "(" <> w <> ")") mUser, dateClause, envClause]


-- | Parse @queryAST@ against a fresh 'defSqlQueryCfg' and build its scoped WHERE
-- clause in one step. Shared by 'fetchLogPatterns', 'fetchSessions', and
-- 'fetchEventExamples', which all otherwise repeat this three-line dance.
scopedQueryWhere :: UTCTime -> Maybe Sources -> ScopedQuery -> [Section] -> Text
scopedQueryWhere now source scope queryAST =
  let sqlCfg = applyScopedQuery scope $ defSqlQueryCfg scope.projectId now source Nothing
      (_, qc) = queryASTToComponents sqlCfg queryAST
   in scopedWhere scope.projectId.toText qc.whereClause (buildDateRange sqlCfg) $ T.intercalate " AND " $ filter (not . T.null) [buildEnvFilter sqlCfg, buildServiceFilter sqlCfg]


-- | One row of the precomputed patterns query in 'fetchLogPatterns' (persisted
-- @apis.log_patterns@, LEFT JOINed against its merged members).
data PrecomputedPattern = PrecomputedPattern
  { logPattern :: Text
  , totalCount :: Int64
  , logLevel :: Maybe Text
  , serviceName :: Maybe Text
  , patternHash :: Text
  , mergedCount :: Int
  , totalPatterns :: Int
  , isError :: Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


fetchLogPatterns
  :: (DB es, Labeled "timefusion" Hasql :> es, Log :> es, Time.Time :> es)
  => Projects.ProjectId
  -> [Section]
  -> (Maybe UTCTime, Maybe UTCTime)
  -> Maybe Sources
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Int
  -> Eff es (Int, [PatternRow])
fetchLogPatterns pid queryAST dateRange sourceM targetM environment service skip = do
  now <- Time.currentTime
  let scope = mkScopedQuery pid dateRange environment service
      fullWhere = scopedQueryWhere now sourceM scope queryAST
      target = fromMaybe "summary" targetM
  Log.logTrace "fetchLogPatterns: start"
    $ AE.object
      ["project_id" AE..= pid, "target" AE..= target, "skip" AE..= skip, "date_range" AE..= show dateRange]
  let (dateFrom, dateTo) = dateRange
  precomputed :: [PrecomputedPattern] <-
    if target `elem` map fst LogPatterns.knownPatternFields
      then Hasql.interp [HI.sql|SELECT lp.log_pattern, (lp.occurrence_count + COALESCE(m.member_count, 0))::BIGINT as total_count, lp.log_level, lp.service_name, lp.pattern_hash, COALESCE(m.member_cnt, 0)::BIGINT as merged_count, COUNT(*) OVER()::BIGINT as total_patterns, (lp.is_error OR COALESCE(m.member_err, FALSE)) as is_error FROM apis.log_patterns lp LEFT JOIN LATERAL (SELECT SUM(occurrence_count) as member_count, COUNT(*)::BIGINT as member_cnt, bool_or(is_error) as member_err FROM apis.log_patterns WHERE canonical_id = lp.id) m ON TRUE WHERE lp.project_id = #{pid} AND lp.source_field = #{target} AND lp.canonical_id IS NULL AND (#{dateFrom} IS NULL OR lp.last_seen_at >= #{dateFrom}) AND (#{dateTo} IS NULL OR lp.last_seen_at <= #{dateTo}) ORDER BY total_count DESC OFFSET #{skip} LIMIT #{aggregatePageSize}|]
      else pure []
  if not (null precomputed)
    then do
      Log.logTrace "fetchLogPatterns: using precomputed" $ AE.object ["count" AE..= length precomputed]
      let totalPatterns = maybe 0 (.totalPatterns) $ listToMaybe precomputed
          hashes = V.fromList $ map (.patternHash) precomputed
          hourlyFrom = fromMaybe (addUTCTime (-(24 * 3600)) now) dateFrom
          hourlyTo = fromMaybe now dateTo
      -- Fetch member hashes for merged patterns so their hourly stats are included
      memberHashMap :: HM.HashMap Text [Text] <- HM.fromListWith (++) . map (second pure) <$> Hasql.interp [HI.sql|SELECT c.pattern_hash, m.pattern_hash FROM apis.log_patterns m JOIN apis.log_patterns c ON m.canonical_id = c.id WHERE c.project_id = #{pid} AND c.source_field = #{target} AND c.pattern_hash = ANY(#{hashes})|]
      -- A canonical pattern's stats are its own plus every merged member's.
      let withMembers h = h : HM.findWithDefault [] h memberHashMap
          allHashes = V.fromList $ concatMap withMembers $ V.toList hashes
      hourlyRows :: [(Text, UTCTime, Int)] <- Hasql.interp [HI.sql|SELECT pattern_hash, hour_bucket, event_count::BIGINT FROM apis.log_pattern_hourly_stats WHERE project_id = #{pid} AND source_field = #{target} AND pattern_hash = ANY(#{allHashes}) AND hour_bucket >= #{hourlyFrom} AND hour_bucket <= #{hourlyTo} ORDER BY pattern_hash, hour_bucket|]
      let volumeMap = HM.fromListWith (++) [(h, [(t, c)]) | (h, t, c) <- hourlyRows]
          lookupVolume h = buildHourlyBuckets now $ concatMap (\mh -> HM.findWithDefault [] mh volumeMap) (withMembers h)
      -- The stored occurrence_count is all-time cumulative; the displayed count
      -- must reflect the selected range, so derive it from the in-range hourly
      -- buckets (sum of volume) and re-sort the page to keep the column monotonic.
      -- Only summary patterns tag their rows with pat:<hash>, so only they can be
      -- expanded by tag match; other source fields carry no hashes (empty).
      let patHashes h = if target == "summary" then withMembers h else []
          mkRow p = let vol = lookupVolume p.patternHash in PatternRow{logPattern = p.logPattern, count = fromIntegral (sum vol), level = p.logLevel, service = p.serviceName, volume = vol, mergedCount = p.mergedCount, isError = p.isError, hashes = patHashes p.patternHash}
      pure (totalPatterns, sortOn (Down . (.count)) $ map mkRow precomputed)
    else do
      Log.logTrace "fetchLogPatterns: falling back to on-the-fly query" $ AE.object ["full_where" AE..= fullWhere]
      let bucketW = bucketWidthSecs dateRange now
          bucketCol = "floor(extract(epoch from timestamp) / " <> show bucketW <> ")::BIGINT"
      rawResults :: [(Text, Int, Int, Maybe Text, Maybe Text)] <- flip foldMap (groupFieldSql target) \field ->
        Hasql.withHasqlTimefusion $ Hasql.interp $ [HI.sql|SELECT |] <> field <> rawSql (", " <> bucketCol <> " as bi, count(*)::BIGINT as cnt, concat(level,'') as lvl, concat(resource___service___name,'') as svc FROM otel_logs_and_spans WHERE " <> fullWhere <> " AND ") <> field <> [HI.sql| IS NOT NULL GROUP BY 1, 2, 4, 5 ORDER BY cnt DESC LIMIT 20000|]
      Log.logTrace "fetchLogPatterns: on-the-fly query done" $ AE.object ["raw_results" AE..= length rawResults]
      -- Level and service arrive per (pattern, bucket, level, service) group rather than
      -- as a SQL `mode()`: DataFusion has no such aggregate, so TimeFusion — which is what
      -- prod reads — cannot plan the query at all. Tallying the counts here keeps the modal
      -- value exact, and unlike the previous `<|>` it stays exact once drain merges several
      -- patterns into one template.
      let agg (c1, l1, s1, b1) (c2, l2, s2, b2) = (c1 + c2, HM.unionWith (+) l1 l2, HM.unionWith (+) s1 s2, b1 ++ b2)
          -- concat() maps NULL to '', so an absent level must not be tallied as one.
          tally n = foldMap (\v -> one (v, n)) . mfilter (not . T.null)
          -- Ties break on the value so a pattern's level doesn't flicker between renders.
          modal = fmap fst . listToMaybe . sortOn (\(v, c) -> (Down c, v)) . HM.toList
          merged = mergeByTemplate now agg [(val, (cnt, tally cnt lvl, tally cnt svc, [(bi, cnt)])) | (val, bi, cnt, lvl, svc) <- rawResults]
          sorted = take aggregatePageSize $ drop skip $ sortOn (Down . (\(c, _, _, _) -> c) . snd) $ HM.toList merged
          range = bucketRange [bi | (_, (_, _, _, bs)) <- sorted, (bi, _) <- bs]
      Log.logTrace "fetchLogPatterns: normalization done" $ AE.object ["patterns" AE..= HM.size merged]
      pure (HM.size merged, [PatternRow{logPattern = pat, count = fromIntegral cnt, level = modal lvls, service = modal svcs, volume = densifyBuckets range bs, mergedCount = 0, isError = maybe False ((== "error") . T.toLower) (modal lvls), hashes = []} | (pat, (cnt, lvls, svcs, bs)) <- sorted])


-- | The text a KQL field groups by. Column names come only from whitelists; a path binds each segment
-- as its own parameter, since TimeFusion reads a text[] parameter (`#>> $1`) as NULL.
groupFieldSql :: Text -> Maybe HI.Sql
groupFieldSql f
  | f == "message" = column "LEFT(COALESCE(NULLIF(attributes___exception___message, ''), NULLIF(status_message, ''), NULLIF(body::text, ''), name), 300)"
  | f == "url_path" = column "attributes___url___path"
  | f == "exception" = column "attributes___exception___message"
  | f == "summary" = column "array_to_string(summary, chr(30))"
  | f `S.member` flattenedOtelAttributes = column $ transformFlattenedAttribute f
  | f `elem` (["body", "level", "kind", "name", "status_code", "status_message"] :: [Text]) = column f
  | Just rest <- T.stripPrefix "attributes." f, Just parts <- nonEmpty (T.splitOn "." rest), not (T.null rest) = Just $ [HI.sql|attributes|] <> foldMap (\p -> [HI.sql|->#{p}|]) (init parts) <> [HI.sql|->>#{last parts}|]
  | otherwise = Nothing
  where
    column c = Just $ rawSql $ "(" <> c <> ")::text"


-- | Fold rows whose texts differ only in ids and numbers into one template each.
mergeByTemplate :: UTCTime -> (a -> a -> a) -> [(Text, a)] -> HM.HashMap Text a
mergeByTemplate now agg rows = HM.fromListWith agg [(dr.templateStr, foldl' agg x xs) | dr <- V.toList $ Drain.getAllLogGroups tree, x : xs <- [mapMaybe (`HM.lookup` grouped) $ V.toList dr.logIds]]
  where
    grouped = HM.fromListWith agg [(replaceAllFormats val, row) | (val, row) <- rows, not (T.null val)]
    tree = Drain.buildDrainTree Drain.tokenizeForDrain id (const Nothing) Drain.emptyDrainTree (V.fromList $ HM.keys grouped) now


-- | A report compares its period with the one before, so its queries and charts span both.
--
-- >>> import Data.Time (UTCTime (..), fromGregorian)
-- >>> reportComparison (UTCTime (fromGregorian 2026 11 9) 0, UTCTime (fromGregorian 2026 11 16) 0)
-- (2026-11-02 00:00:00 UTC,2026-11-16 00:00:00 UTC)
reportComparison :: (UTCTime, UTCTime) -> (UTCTime, UTCTime)
reportComparison (from, to) = (addUTCTime (diffUTCTime from to) from, to)


-- | One group's activity in a period and in the equally long one before it.
data PeriodCounts = PeriodCounts
  { group :: Text
  , previous :: Int64
  , current :: Int64
  , previousErrors :: Int64
  , currentErrors :: Int64
  , previousP95Ms :: Maybe Double
  , currentP95Ms :: Maybe Double
  , services :: Maybe (V.Vector Text)
  }
  deriving stock (Generic, Show)
  deriving (AE.ToJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.CamelToSnake], DAE.OmitNothingFields] PeriodCounts


-- | Percentiles of two groups do not combine, so a merged group has none.
instance Semigroup PeriodCounts where
  a <> b =
    PeriodCounts
      { group = a.group
      , previous = a.previous + b.previous
      , current = a.current + b.current
      , previousErrors = a.previousErrors + b.previousErrors
      , currentErrors = a.currentErrors + b.currentErrors
      , previousP95Ms = Nothing
      , currentP95Ms = Nothing
      , services = V.fromList . ordNub . V.toList <$> a.services <> b.services
      }


data PeriodSort = SortVolume | SortErrorCount | SortChange
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  deriving (Display, FromHttpApiData) via WrappedEnumSC 'Nothing "Sort" PeriodSort


-- | Events per value of a field (or per message template) in a period and the one before it, with the
-- events of each period in total. Both periods are counted in one pass over raw events, so a zero is
-- a real zero: the hourly pattern stats keep only 'LogPatterns.hourlyStatsRetentionHours'. Groups past
-- the row cap rank last by the sort asked for; the totals still count them. 'Nothing' when the field is unknown.
comparePeriods
  :: (Labeled "timefusion" Hasql :> es, Time.Time :> es)
  => Projects.ProjectId -> [Section] -> (UTCTime, UTCTime) -> Text -> PeriodSort -> Eff es (Maybe ((Int64, Int64), [PeriodCounts]))
comparePeriods pid queryAST (from, to) by ordering = forM (groupFieldSql by) \field -> do
  now <- Time.currentTime
  let window = bimap Just Just $ reportComparison (from, to)
      isCurrent = [HI.sql|timestamp >= #{from}|]
      isPrevious = [HI.sql|timestamp < #{from}|]
      countOf condition = [HI.sql|COUNT(*) FILTER (WHERE |] <> condition <> [HI.sql|)|]
      count' condition = [HI.sql|, |] <> countOf condition <> [HI.sql|::BIGINT|]
      errors period = count' $ period <> [HI.sql| AND |] <> rawSql isErrorSql
      p95 period = [HI.sql|, (approx_percentile_cont(duration, 0.95) FILTER (WHERE |] <> period <> [HI.sql|))::float8 / 1e6|]
      -- Ranked as asked before the cap too, or a rare new error is cut as noise.
      rankSql = case ordering of
        SortVolume -> mempty
        SortErrorCount -> countOf (rawSql isErrorSql) <> [HI.sql| DESC,|]
        SortChange -> [HI.sql|ABS(|] <> countOf isCurrent <> [HI.sql| - |] <> countOf isPrevious <> [HI.sql|) DESC,|]
      total period = [HI.sql|, (SUM(|] <> countOf period <> [HI.sql|) OVER ())::BIGINT|]
  rows <-
    Hasql.withHasqlTimefusion
      $ Hasql.interp
      $ [HI.sql|SELECT COALESCE(|]
      <> field
      <> [HI.sql|, '(none)')|]
      <> foldMap count' [isPrevious, isCurrent]
      <> foldMap errors [isPrevious, isCurrent]
      <> foldMap p95 [isPrevious, isCurrent]
      <> [HI.sql|, ARRAY_AGG(DISTINCT resource___service___name) FILTER (WHERE resource___service___name IS NOT NULL)|]
      <> foldMap total [isPrevious, isCurrent]
      <> rawSql (" FROM otel_logs_and_spans WHERE " <> scopedQueryWhere now (Just SSpans) (mkScopedQuery pid window Nothing Nothing) queryAST)
      <> [HI.sql| GROUP BY 1 ORDER BY |]
      <> rankSql
      <> [HI.sql| COUNT(*) DESC LIMIT 5000|]
  let counted = [PeriodCounts (T.dropAround (== '"') value) before after beforeErrors afterErrors beforeP95 afterP95 services | (value, before, after, beforeErrors, afterErrors, beforeP95, afterP95, services, _, _) <- rows]
      rank c = case ordering of SortVolume -> max c.previous c.current; SortErrorCount -> max c.previousErrors c.currentErrors; SortChange -> abs $ c.current - c.previous
      groups = if by == "message" then [c{group = template} :: PeriodCounts | (template, c) <- HM.toList $ mergeByTemplate now (<>) [(c.group, c) | c <- counted]] else counted
  pure (fromMaybe (0, 0) $ listToMaybe [(before, after) | (_, _, _, _, _, _, _, _, before, after) <- rows], [c{group = T.take 160 c.group} :: PeriodCounts | c <- sortOn (Down . rank) groups])


-- | Session identity for the Sessions viz, shared by 'fetchSessions' and the
-- row-expand filter in 'fetchEventExamples' so a listed session is always
-- expandable. Backend SDKs without @setSession@ (e.g. legacy apitoolkit-express)
-- never emit @session.id@, so we fall back to user identity: those projects get
-- one derived session per user per selected window instead of an empty tab.
sessionKeyExpr :: Text
sessionKeyExpr = "COALESCE(NULLIF(attributes___session___id, ''), NULLIF(attributes___user___id, ''), NULLIF(attributes___user___email, ''))"


-- | The browser filter, parsed once per process rather than per sessions request.
browserAst :: Either Text [Section]
browserAst = parseQueryToAST browserKql


-- | Ordering for the Sessions viz. The wire spellings are exactly the values the sort
-- dropdown in "Pkg.Components.LogQueryBox" emits and what shared URLs carry.
--
-- This was 'Text' matched in a @case@ whose fall-through defaulted to @last_seen@, so a
-- sixth option added to the dropdown would have silently sorted by last-seen instead —
-- the same failure 'Endpoints.EndpointSort' was introduced to kill, in its sibling
-- module. An exhaustive @case@ in 'fetchSessions' makes that mismatch a compile error.
--
-- >>> map (\s -> parseUrlPiece s :: Either Text SessionSort) ["last_seen", "first_seen", "duration", "errors", "events"]
-- [Right SortLastSeen,Right SortFirstSeen,Right SortDuration,Right SortErrors,Right SortEvents]
--
-- Anything else is rejected rather than quietly reinterpreted:
--
-- >>> parseUrlPiece "alphabetical" :: Either Text SessionSort
-- Left "Invalid value: alphabetical"
--
-- 'display' renders the same wire value back:
--
-- >>> map display [minBound .. maxBound :: SessionSort] :: [Text]
-- ["last_seen","first_seen","duration","errors","events"]
data SessionSort = SortLastSeen | SortFirstSeen | SortDuration | SortErrors | SortEvents
  deriving stock (Bounded, Enum, Eq, Generic, Read, Show)
  -- ToJSON is for the trace line below: it logs the *parsed* ordering, so an
  -- unrecognised sort_by shows as null — which is the signal that the fallback fired.
  deriving (AE.ToJSON, Display, FromHttpApiData) via WrappedEnumSC 'Nothing "Sort" SessionSort


-- | The dropdown's visible label.
--
-- >>> map sessionSortLabel [minBound .. maxBound]
-- ["Last seen","First seen","Duration","Errors","Events"]
sessionSortLabel :: SessionSort -> Text
sessionSortLabel ordering = T.toUpper (T.take 1 label) <> T.drop 1 label
  where
    label = T.replace "_" " " $ display ordering


fetchSessions :: (Concurrent :> es, DB es, IOE :> es, Labeled "timefusion" Hasql :> es, Log :> es, Time.Time :> es) => Projects.ProjectId -> [Section] -> (Maybe UTCTime, Maybe UTCTime) -> Maybe Text -> Maybe Text -> Maybe SessionSort -> Int -> SessionsRead -> Eff es (Maybe SessionSummary, Int, [SessionRow])
fetchSessions pid queryAST dateRange environment service sortByM skip readKind = do
  now <- Time.currentTime
  let whereIn range = rawSql $ scopedQueryWhere now (Just SSpans) (mkScopedQuery pid range environment service) queryAST
      keySql = rawSql sessionKeyExpr
      bucketW = bucketWidthSecs dateRange now
      ordering = fromMaybe SortLastSeen sortByM
  Log.logTrace "fetchSessions: start"
    $ AE.object ["project_id" AE..= pid, "skip" AE..= skip, "date_range" AE..= show dateRange, "sort_by" AE..= sortByM]
  -- A raw scan of the window keyed by 'sessionKeyExpr' (an expression, so no rollup can
  -- serve it). Each session's services ride along for ~5% of the scan, which is cheaper than
  -- the separate full-window service scan the header used to fork beside it.
  -- FILTER, not ARRAY_REMOVE(…, NULL): TimeFusion returns an empty array for the latter.
  -- Read in pieces: over twice as fast as one read, for a day or for 30.
  let readTotals = readInPieces dateRange \(from, before) ->
        [HI.sql|SELECT |]
          <> keySql
          <> [HI.sql| AS session_id,
              MAX(attributes___user___id), MAX(attributes___user___email),
              MAX(COALESCE(NULLIF(attributes___user___full_name, ''), NULLIF(attributes___user___name, ''))),
              COUNT(*)::BIGINT,
              COUNT(*) FILTER (WHERE |]
          <> rawSql isErrorSql
          <> [HI.sql|)::BIGINT,
              MIN(timestamp), MAX(GREATEST(timestamp, COALESCE(end_time, timestamp))),
              ARRAY_AGG(DISTINCT resource___service___name) FILTER (WHERE resource___service___name IS NOT NULL)
            FROM otel_logs_and_spans
            WHERE |]
          <> whereIn (from, before <|> snd dateRange)
          <> foldMap (\t -> [HI.sql| AND timestamp < #{t}|]) before
          <> [HI.sql| AND |]
          <> keySql
          <> [HI.sql| IS NOT NULL
            GROUP BY 1|]
  -- A recording whose spans never arrived is still a session a reader can replay. It carries no
  -- attributes, so only an unscoped list that is unfiltered or exactly browser-scoped holds it.
  let fromT = fromMaybe (addUTCTime (-3600) now) (fst dateRange)
      toT = fromMaybe now (snd dateRange)
      readRecordings =
        if isNothing environment && isNothing service && (null queryAST || Right queryAST == browserAst)
          then
            Hasql.interp
              [HI.sql| SELECT session_id::text, user_id, user_email, user_name, 0::bigint, 0::bigint, created_at, last_event_at, NULL::text[]
                FROM projects.replay_sessions
                WHERE project_id = #{pid} AND last_event_at >= #{fromT} AND created_at <= #{toT}
                  AND (event_file_count > 0 OR cardinality(file_keys) > 0 OR cardinality(shard_keys) > 0) |]
          else pure []
  (totals, recordings) <- concurrentlyWithCtx readTotals readRecordings
  let telemetry = HM.elems $ HM.fromListWith (<>) [(row.sessionId, row) | row <- totals]
  let telemetryIds = S.fromList $ map (.sessionId) telemetry
      sessions = telemetry <> filter ((`S.notMember` telemetryIds) . (.sessionId)) recordings
  Log.logTrace "fetchSessions: query done" $ AE.object ["rows" AE..= length sessions]
  let durationNs r = round (diffUTCTime r.lastSeen r.firstSeen * 1e9) :: Int64
      ordered = sortOn (Down . case ordering of SortLastSeen -> Left . (.lastSeen); SortFirstSeen -> Left . (.firstSeen); SortDuration -> Right . durationNs; SortErrors -> Right . (.errorCount); SortEvents -> Right . (.eventCount)) sessions
      page = take aggregatePageSize $ drop skip ordered
      pageIds = map (.sessionId) page
  -- First-observed context for the page only, bounded to the page's own span: a session's rows
  -- all lie inside it. Ordered first-values for every session in the window cost ~65% more scan.
  -- Errors are read apart: few rows match, and testing for them in the first query doubled its cost.
  (context :: [(Text, Maybe Text, Maybe Text)], firstErrors :: [(Text, Maybe Text)]) <-
    case nonEmpty page of
      Nothing -> pure ([], [])
      Just rows ->
        let pageSpan@(_, until) = (Just $ minimum1 $ fmap (.firstSeen) rows, Just $ maximum1 $ fmap (.lastSeen) rows)
            onPage (from, before) columns extra =
              [HI.sql|SELECT |]
                <> keySql
                <> columns
                <> [HI.sql| FROM otel_logs_and_spans WHERE |]
                <> whereIn dateRange
                <> [HI.sql| AND timestamp >= #{from} AND |]
                <> maybe [HI.sql|timestamp <= #{until}|] (\t -> [HI.sql|timestamp < #{t}|]) before
                <> [HI.sql| AND |]
                <> keySql
                <> [HI.sql| = ANY(#{pageIds}::text[])|]
                <> extra
                <> [HI.sql| GROUP BY 1|]
         in concurrentlyWithCtx
              ( readInPieces pageSpan \piece ->
                  onPage
                    piece
                    [HI.sql|,
                      FIRST_VALUE(attributes___url___path ORDER BY timestamp) FILTER (WHERE attributes___url___path <> ''),
                      FIRST_VALUE(attributes___user_agent___original ORDER BY timestamp) FILTER (WHERE attributes___user_agent___original <> '')|]
                    mempty
              )
              ( Hasql.withHasqlTimefusion
                  $ Hasql.interp
                  $ onPage
                    (fst pageSpan, Nothing)
                    [HI.sql|, FIRST_VALUE(COALESCE(NULLIF(status_message, ''), NULLIF(body::text, '')) ORDER BY timestamp)
                      FILTER (WHERE COALESCE(NULLIF(status_message, ''), NULLIF(body::text, '')) IS NOT NULL)|]
                    ([HI.sql| AND |] <> rawSql isErrorSql)
              )
  -- Pieces come newest first, so a session's older piece is the later one and wins.
  let contextById = HM.fromListWith (\(landing, agent) (landing', agent') -> (landing <|> landing', agent <|> agent')) [(sid, (landing, agent)) | (sid, landing, agent) <- context]
  -- Which of this page's sessions actually have a screen recording. Lives in
  -- Postgres (projects.replay_sessions), never in telemetry, so it's a second
  -- lookup over the page's ids only. Non-UUID session keys (sessions derived
  -- from user id/email) can never have a recording, so they're not even asked for.
  replayed <- replayedSessionIds pid (mapMaybe UUID.fromText pageIds)
  unless (HM.size contextById == length (filter ((`S.member` telemetryIds) . (.sessionId)) page))
    $ Log.logAttention "fetchSessions: page rows without context"
    $ AE.object ["project_id" AE..= pid, "page" AE..= length page, "context" AE..= HM.size contextById]
  let errorById = HM.fromList firstErrors
      durations = V.fromList $ Relude.sort $ map durationNs sessions
      events = V.fromList $ Relude.sort $ map (.eventCount) sessions
      -- Densify the header's over-time buckets across the full picker range so
      -- empty periods render as blanks.
      epochBucket t = floor (utcTimeToPOSIXSeconds t) `div` bucketW
      pMin = epochBucket fromT
      pMax = max pMin (epochBucket toT)
      buckets errored = densifyBuckets (pMin, pMax) [(epochBucket r.firstSeen, 1) | r <- sessions, (r.errorCount > 0) == errored]
      summary =
        guard (readKind == WithHeader)
          $> SessionSummary
            { totalSessions = fromIntegral $ length sessions
            , erroredSessions = fromIntegral $ length $ filter ((> 0) . (.errorCount)) sessions
            , uniqueUsers = fromIntegral $ length $ ordNub $ mapMaybe (\r -> r.userId <|> r.userEmail) sessions
            , uniqueServices = fromIntegral $ length $ ordNub $ concatMap toList $ mapMaybe (.services) sessions
            , medianDurationNs = percentile 0.5 durations
            , p95DurationNs = percentile 0.95 durations
            , medianEvents = percentile 0.5 events
            , totalEvents = sum $ map (.eventCount) sessions
            , bucketWidthSec = bucketW
            , bucketStartEpoch = pMin * bucketW
            , clean = buckets False
            , errored = buckets True
            }
      toRow r@SessionAggRow{..} =
        let (landingUrl, userAgent) = fromMaybe (Nothing, Nothing) $ HM.lookup sessionId contextById
            firstError = join $ HM.lookup sessionId errorById
         in SessionRow{durationNs = durationNs r, services = fold services, hasReplay = maybe False (`S.member` replayed) (UUID.fromText sessionId), ..}
  pure (summary, length sessions, map toRow page)


-- | PERCENTILE_CONT over an ascending vector, as the sessions header always reported it.
--
-- >>> percentile 0.5 (V.fromList [10, 20, 30, 40])
-- 25
-- >>> (percentile 0.95 (V.fromList [1 .. 100]), percentile 0.5 (V.fromList [7]), percentile 0.5 V.empty)
-- (95,7,0)
percentile :: Double -> V.Vector Int64 -> Int64
percentile q sorted
  | V.null sorted = 0
  | otherwise =
      let pos = q * fromIntegral (V.length sorted - 1)
          lo = floor pos
          lower = fromIntegral $ sorted V.! lo
          upper = fromIntegral $ sorted V.! min (V.length sorted - 1) (lo + 1)
       in round $ lower + (pos - fromIntegral lo) * (upper - lower)


-- | Session-level aggregates for the Sessions viz header, computed from the same
-- scan as the table so the two reconcile.
-- @clean@ and @errored@ are parallel arrays: bucket @i@ starts at
-- @bucketStartEpoch + i*bucketWidthSec@. Both are empty when there are no
-- sessions in range.
data SessionSummary = SessionSummary
  { totalSessions :: Int64
  , erroredSessions :: Int64
  , uniqueUsers :: Int64
  , uniqueServices :: Int64
  , medianDurationNs :: Int64
  , p95DurationNs :: Int64
  , medianEvents :: Int64
  , totalEvents :: Int64
  , bucketWidthSec :: Int
  , bucketStartEpoch :: Int
  , clean :: [Int]
  , errored :: [Int]
  }
  deriving stock (Generic, Show)
  deriving (AE.ToJSON) via DAE.CustomJSON '[DAE.FieldLabelModifier '[DAE.CamelToSnake], DAE.OmitNothingFields] SessionSummary


-- | Which aggregate group to expand in the inline detail view.
data ExpandKind = ExpandSession Text | ExpandPattern Text


-- | Fetch example events belonging to a session or matching a pattern, used by
-- the inline expand in the Sessions and Patterns visualizations. Returns rows
-- projected with the same default-select columns as logs mode so the web
-- component can render them with the existing logs-mode row template.
fetchEventExamples
  :: (Labeled "timefusion" Hasql :> es, Log :> es, Time.Time :> es)
  => Projects.ProjectId
  -> [Section]
  -> (Maybe UTCTime, Maybe UTCTime)
  -> ExpandKind
  -> Int
  -- ^ skip
  -> Int
  -- ^ limit
  -> Eff es (V.Vector (V.Vector AE.Value), [Text])
fetchEventExamples pid queryAST dateRange expandKind skip limitN = do
  now <- Time.currentTime
  let scope = mkScopedQuery pid dateRange Nothing Nothing
      fullWhereSql = rawSql $ scopedQueryWhere now (Just SSpans) scope queryAST
      expandFilter = case expandKind of
        ExpandSession sid -> [HI.sql| AND |] <> rawSql sessionKeyExpr <> [HI.sql| = #{sid}|]
        -- Prefer tag match: the key is a comma-joined list of pat:<hash> tags
        -- (see PatternRow.hashes) which the drain-flush stamps onto each row's
        -- `hashes` column. Fall back to a summary ILIKE only for on-the-fly
        -- patterns that carry no hash (non-summary source fields).
        ExpandPattern key -> case patternKeyHashes key of
          Just hs -> [HI.sql| AND hashes && #{toList hs}::text[]|]
          Nothing -> [HI.sql| AND array_to_string(summary, chr(30)) ILIKE #{templateToLike key}|]
      cols = defaultSelectSqlQuery (Just SSpans)
      -- Mirror selectLogTable's summary column handling: wrap TEXT[] as JSON for row output.
      selectClause = T.intercalate ", " $ map (\c -> if "summary" `T.isSuffixOf` c then "to_json(summary)" else c) $ colsNoAsClause cols
      -- Sessions: fetch one root event per trace via DISTINCT ON so [+N] expansion
      -- covers all traces.  Patterns/other: fetch raw events as before.
      --
      -- The projection is built *inside* the DISTINCT ON subquery (not by wrapping
      -- `SELECT * … ` and projecting outside): TimeFusion/DataFusion hits an internal
      -- "physical input schema should be the same as … logical" error when the raw
      -- `errors` parquet-variant column crosses a subquery boundary. Consuming it in an
      -- expression here means only `arr` (jsonb) + `ts` (timestamp) escape the subquery.
      q = case expandKind of
        ExpandSession _ ->
          rawSql ("SELECT arr FROM (SELECT DISTINCT ON (context___trace_id) jsonb_build_array(" <> selectClause <> ") AS arr, timestamp AS ts FROM otel_logs_and_spans WHERE ")
            <> fullWhereSql
            <> expandFilter
            <> [HI.sql| ORDER BY context___trace_id, parent_id ASC NULLS FIRST, timestamp ASC) sub ORDER BY ts ASC OFFSET #{skip}::BIGINT LIMIT #{limitN}::BIGINT|]
        ExpandPattern _ ->
          rawSql ("SELECT jsonb_build_array(" <> selectClause <> ") FROM otel_logs_and_spans WHERE ")
            <> fullWhereSql
            <> expandFilter
            <> [HI.sql| ORDER BY timestamp ASC OFFSET #{skip}::BIGINT LIMIT #{limitN}::BIGINT|]
  Log.logTrace "fetchEventExamples: query" $ AE.object ["project_id" AE..= pid]
  rawRows :: [AE.Value] <-
    Hasql.withHasqlTimefusion
      $ checkpoint (toAnnotation ("fetchEventExamples" :: Text, pid))
      $ Hasql.interp q
  pure (jsonArrayRows rawRows, listToColNames cols)


-- | Page size for patterns and sessions aggregations. The JSON encoder
-- checks @>= aggregatePageSize@ to set the @hasMore@ flag.
aggregatePageSize :: Int
aggregatePageSize = 100


-- | Prefixes of the span @hashes@ entries linking a span to its error pattern or log
-- pattern; 'Models.Apis.Issues.hashPrefix' is defined from these.
errHashPrefix, patHashPrefix :: Text
errHashPrefix = "err:"
patHashPrefix = "pat:"


-- | Interpret an expand key as pattern @pat:\<hash\>@ tags. The frontend sends the
-- comma-joined 'PatternRow.hashes' (8-char lowercase-hex 'toXXHash' values) as the
-- key; a hash-shaped key means tag match, anything else (a summary template from an
-- on-the-fly, untagged pattern) falls back to ILIKE. Detection is structural since
-- templates always contain non-hex chars (spaces, @\8658@, @<*>@, …).
--
-- >>> patternKeyHashes "3ee107fa"
-- Just ("pat:3ee107fa" :| [])
-- >>> patternKeyHashes "3ee107fa,93529fe9"
-- Just ("pat:3ee107fa" :| ["pat:93529fe9"])
-- >>> patternKeyHashes "kind;neutral\8658internal <*>"
-- Nothing
-- >>> patternKeyHashes ""
-- Nothing
patternKeyHashes :: Text -> Maybe (NonEmpty Text)
patternKeyHashes key =
  let parts = T.splitOn "," key
      isHash t = T.length t == 8 && T.all (\c -> isDigit c || (c >= 'a' && c <= 'f')) t
   in if all isHash parts then nonEmpty (map (patHashPrefix <>) parts) else Nothing


-- | Convert a Drain template to a SQL LIKE pattern: @\<*\>@ becomes @%@,
-- existing @%@ and @_@ are backslash-escaped.
--
-- >>> templateToLike "GET /api/<*>/users_list"
-- "GET /api/%/users\\_list"
-- >>> templateToLike "100% <*>"
-- "100\\% %"
templateToLike :: Text -> Text
templateToLike = T.replace "<*>" "%" . T.replace "_" "\\_" . T.replace "%" "\\%"


-- | Pick a bucket width in seconds targeting ~20 buckets across the given
-- date range, with a 1 second floor. Shared by sparkline producers.
--
-- >>> import Data.Time (UTCTime(..))
-- >>> import Data.Time.Calendar (fromGregorian)
-- >>> let t0 = UTCTime (fromGregorian 2026 1 1) 0
-- >>> let t1 = UTCTime (fromGregorian 2026 1 1) 3600
-- >>> bucketWidthSecs (Just t0, Just t1) t0
-- 180
-- >>> bucketWidthSecs (Nothing, Nothing) t0
-- 180
bucketWidthSecs :: (Maybe UTCTime, Maybe UTCTime) -> UTCTime -> Int
bucketWidthSecs (from, to) n =
  let start = fromMaybe (addUTCTime (-3600) n) from
      rangeSecs = max 60 $ round $ diffUTCTime (fromMaybe n to) start :: Int
   in max 1 $ rangeSecs `div` 20


-- | Global (min,max) bucket index across all rows. (0,0) when no buckets.
--
-- >>> bucketRange []
-- (0,0)
-- >>> bucketRange [3, 1, 5]
-- (1,5)
bucketRange :: [Int] -> (Int, Int)
bucketRange = fromMaybe (0, 0) . viaNonEmpty (\ne -> (minimum1 ne, maximum1 ne))


-- | Densify one row's sparse (bucket, count) pairs into a fixed-length
-- array covering the given global range, summing duplicate buckets.
--
-- >>> densifyBuckets (0, 4) [(0, 2), (2, 3), (4, 1)]
-- [2,0,3,0,1]
-- >>> densifyBuckets (0, 0) []
-- [0]
-- >>> densifyBuckets (1, 3) [(2, 5), (2, 3)]
-- [0,8,0]
densifyBuckets :: (Int, Int) -> [(Int, Int)] -> [Int]
densifyBuckets (minB, maxB) bs =
  let bMap = HM.fromListWith (+) bs
   in [HM.findWithDefault 0 i bMap | i <- [minB .. maxB]]


-- | Build a fixed 24-slot hourly bucket array from sparse (UTCTime, Int) pairs.
buildHourlyBuckets :: UTCTime -> [(UTCTime, Int)] -> [Int]
buildHourlyBuckets now pairs = densifyBuckets (0, 23) [(idx, c) | (t, c) <- pairs, let idx = hourIndex t, idx >= 0, idx < 24]
  where
    startHour = addUTCTime (-(23 * 3600)) $ truncateHour now
    hourIndex t = floor (diffUTCTime (truncateHour t) startHour / 3600) :: Int
