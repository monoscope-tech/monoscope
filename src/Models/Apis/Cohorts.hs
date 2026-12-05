module Models.Apis.Cohorts (Cohort (..), builtinCohorts, isBuiltinName, cohortsByProject, upsertCohort, deleteCohort, memberCap, membersSql, cohortRefs, substituteCohorts, resolve) where

import Control.Exception.Safe (tryAny)
import Control.Monad.Trans.Except (except, throwE)
import Data.Effectful.Hasql (Hasql)
import Data.Effectful.Hasql qualified as Hasql
import Data.Map.Strict qualified as Map
import Data.Time (Day (..), UTCTime (..), addUTCTime)
import Data.UUID qualified as UUID
import Effectful (Eff, (:>))
import Effectful.Labeled (Labeled)
import Hasql.Interpolate qualified as HI
import Models.Ids qualified as Projects
import Pkg.DeriveUtils (DB, rawSql)
import Pkg.Parser (QueryComponents (..), SqlQueryCfg (..), buildDateRange, defSqlQueryCfg, parseQueryToComponents, scopedWhere)
import Pkg.Parser.Expr (CmpOp (Eq), Expr (..), MatchOp (..), Values (..))
import Pkg.Parser.Stats (Section, traverseAst)
import PyF (fmt)
import Relude


data Cohort = Cohort {id :: UUID.UUID, name :: Text, query :: Text, lookbackDays :: Int, createdAt :: UTCTime}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


-- | Cohorts every project has, defined over fields any OpenTelemetry app sends, with what each is for.
-- They are not stored: a better definition reaches every project at once. Their names are reserved.
-- (@id@ and @createdAt@ are placeholders; built-ins are never looked up by id.)
--
-- >>> map ((.name) . fst) builtinCohorts
-- ["active-7d","active-30d","hit-errors","slow-requests"]
builtinCohorts :: [(Cohort, Text)]
builtinCohorts =
  [ (builtin "active-7d" "isnotempty(attributes.user.id)" 7, "Everyone active in the last 7 days")
  , (builtin "active-30d" "isnotempty(attributes.user.id)" 30, "Everyone active in the last 30 days")
  , (builtin "hit-errors" "status_code == \"ERROR\"" 7, "People who hit an error in the last 7 days")
  , (builtin "slow-requests" "duration > 2000000000" 7, "People who waited over 2 seconds on a request in the last 7 days")
  ]
  where
    builtin n q d = Cohort{id = UUID.nil, name = n, query = q, lookbackDays = d, createdAt = UTCTime (ModifiedJulianDay 0) 0}


isBuiltinName :: Text -> Bool
isBuiltinName n = any ((== n) . (.name) . fst) builtinCohorts


cohortsByProject :: DB es => Projects.ProjectId -> Eff es [Cohort]
cohortsByProject pid = Hasql.interp [HI.sql| SELECT id, name, query, lookback_days::bigint, created_at FROM apis.cohorts WHERE project_id = #{pid} ORDER BY name |]


upsertCohort :: DB es => Projects.ProjectId -> Text -> Text -> Int -> Eff es Int64
upsertCohort pid name query lookback =
  Hasql.interpExecute
    [HI.sql| INSERT INTO apis.cohorts (project_id, name, query, lookback_days) VALUES (#{pid}, #{name}, #{query}, #{lookback})
                               ON CONFLICT (project_id, name) DO UPDATE SET query = EXCLUDED.query, lookback_days = EXCLUDED.lookback_days |]


deleteCohort :: DB es => Projects.ProjectId -> UUID.UUID -> Eff es Int64
deleteCohort pid cid = Hasql.interpExecute [HI.sql| DELETE FROM apis.cohorts WHERE project_id = #{pid} AND id = #{cid} |]


-- | A cohort larger than this is cut to it, and the query that used it says so.
memberCap :: Int
memberCap = 10000


-- | The people in a cohort: distinct user ids with an event matching its query in its lookback window.
-- One more than 'memberCap' is read, so a cut cohort can be told apart from one that fits.
membersSql :: Projects.ProjectId -> UTCTime -> Cohort -> Either Text Text
membersSql pid now c = do
  let cfg = (defSqlQueryCfg pid now Nothing Nothing){dateRange = (Just $ addUTCTime (negate $ 86400 * fromIntegral c.lookbackDays) now, Just now)}
  (_, qc) <- parseQueryToComponents cfg c.query
  pure [fmt|SELECT DISTINCT attributes___user___id FROM otel_logs_and_spans WHERE {scopedWhere cfg (buildDateRange cfg) (fromMaybe "TRUE" qc.whereClause)} AND attributes___user___id IS NOT NULL LIMIT {memberCap + 1}|]


pattern CohortRef :: Text -> Values
pattern CohortRef n = ScalarFunc "cohort" [Str n]


-- | Names of the cohorts a query mentions, wherever @cohort("name")@ appears.
--
-- >>> import Pkg.Parser (parseQueryToAST)
-- >>> cohortRefs <$> parseQueryToAST "attributes.user.id in cohort(\"trial\") and name == \"x\" | summarize count()"
-- Right ["trial"]
-- >>> cohortRefs <$> parseQueryToAST "attributes.user.id == cohort(\"t\")"
-- Right ["t"]
cohortRefs :: [Section] -> [Text]
cohortRefs = ordNub . getConst . traverseAst pure (\case CohortRef n -> Const [n]; _ -> pass) identity


-- | Replace each @cohort("name")@ with its members. An empty cohort contains no one, so @in@ it
-- matches nothing and @!in@ it matches everything (a bare @NOT IN (null)@ would match nothing).
--
-- >>> import Pkg.Parser (parseQueryToAST)
-- >>> let q = parseQueryToAST
-- >>> (substituteCohorts (fromList [("trial", ["u1", "u2"])]) <$> q "attributes.user.id in cohort(\"trial\") or attributes.user.id in cohort(\"gone\")") == q "attributes.user.id in (\"u1\", \"u2\") or attributes.user.id in (null)"
-- True
-- >>> (substituteCohorts mempty <$> q "attributes.user.id !in cohort(\"gone\")") == q "true == true"
-- True
substituteCohorts :: Map.Map Text [Text] -> [Section] -> [Section]
substituteCohorts members =
  runIdentity . traverseAst pure (const pass) \case
    Match op s (CohortRef n) | op `elem` [In, NotIn] -> case (op, Map.findWithDefault [] n members) of
      (NotIn, []) -> ValCmp Eq (Boolean True) (Boolean True)
      (_, []) -> Match op s (List [Null])
      (_, ms) -> Match op s (List $ Str <$> ms)
    e -> e


-- | Expand each @cohort("name")@ in a query to the people in it, read from TimeFusion. An unknown
-- cohort, one whose query fails, one over 'memberCap' people, or a @cohort()@ outside @in@/@!in@
-- is an error the caller shows, never a silent cut. Charts, the explorer and 'selectLogTable'
-- call this; paths that can't read telemetry refuse any 'cohortRefs' instead.
resolve :: (DB es, Labeled "timefusion" Hasql :> es) => Projects.ProjectId -> UTCTime -> [Section] -> Eff es (Either Text [Section])
resolve pid now ast = case cohortRefs ast of
  [] -> pure $ Right ast
  refs -> do
    -- Built-ins first, so a built-in name always means the built-in.
    known <- (map fst builtinCohorts <>) <$> cohortsByProject pid
    runExceptT do
      out <-
        (`substituteCohorts` ast) . Map.fromList <$> forM refs \n -> do
          let named msg = msg <> " \"" <> n <> "\""
          c <- maybe (throwE $ named "Unknown cohort") pure $ find ((== n) . (.name)) known
          q <- except $ membersSql pid now c
          ids <- either (const $ throwE $ named "Could not read cohort") (pure . map HI.getOneColumn) =<< lift (tryAny $ Hasql.withHasqlTimefusion $ Hasql.interpUser (rawSql q))
          when (length ids > memberCap) $ throwE $ named ("More than " <> show memberCap <> " people are in cohort")
          pure (n, ids)
      whenJust (listToMaybe $ cohortRefs out) \n -> throwE $ "Use cohort(\"" <> n <> "\") after in or !in"
      pure out
