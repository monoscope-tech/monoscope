module Models.Apis.Cohorts (Cohort (..), cohortsByProject, upsertCohort, deleteCohort, memberCap, membersSql, cohortRefs, substituteCohorts) where

import Data.Effectful.Hasql qualified as Hasql
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime)
import Data.UUID qualified as UUID
import Effectful (Eff)
import Hasql.Interpolate qualified as HI
import Models.Ids qualified as Projects
import Pkg.DeriveUtils (DB)
import Pkg.Parser (QueryComponents (..), SqlQueryCfg (..), ToQueryText (..), buildDateRange, defSqlQueryCfg, parseQueryToComponents, scopedWhere)
import Pkg.Parser.Expr (Expr (..), MatchOp (..), Values (..))
import Pkg.Parser.Stats (Section, traverseAst)
import PyF (fmt)
import Relude


data Cohort = Cohort {id :: UUID.UUID, name :: Text, query :: Text, lookbackDays :: Int, createdAt :: UTCTime}
  deriving stock (Generic, Show)
  deriving anyclass (HI.DecodeRow)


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


-- | Names of the cohorts a query uses as @x in cohort("name")@.
--
-- >>> import Pkg.Parser (parseQueryToAST)
-- >>> cohortRefs <$> parseQueryToAST "attributes.user.id in cohort(\"trial\") and name == \"x\" | summarize count()"
-- Right ["trial"]
cohortRefs :: [Section] -> [Text]
cohortRefs = ordNub . map (fst . T.breakOn "\")" . T.drop 8 . snd) . T.breakOnAll "cohort(\"" . toQText


-- | Replace each @cohort("name")@ with its members; one with none matches nothing.
--
-- >>> import Pkg.Parser (parseQueryToAST)
-- >>> let q = parseQueryToAST
-- >>> (substituteCohorts (fromList [("trial", ["u1", "u2"])]) <$> q "attributes.user.id in cohort(\"trial\") or attributes.user.id !in cohort(\"gone\")") == q "attributes.user.id in (\"u1\", \"u2\") or attributes.user.id !in (null)"
-- True
substituteCohorts :: Map.Map Text [Text] -> [Section] -> [Section]
substituteCohorts members =
  runIdentity . traverseAst pure \case
    Match op s (ScalarFunc "cohort" [Str n]) | op `elem` [In, NotIn] -> Match op s $ List $ case Map.findWithDefault [] n members of [] -> [Null]; ms -> Str <$> ms
    e -> e
