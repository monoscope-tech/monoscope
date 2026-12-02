module Models.Apis.Cohorts (Cohort (..), cohortsByProject, upsertCohort, deleteCohort, memberCap, membersSql, cohortRefs, substituteCohorts, resolve) where

import Control.Exception.Safe (tryAny)
import Control.Monad.Trans.Except (except, throwE)
import Data.Effectful.Hasql (runHasqlPool)
import Data.Effectful.Hasql qualified as Hasql
import Data.Map.Strict qualified as Map
import Data.Pool (withResource)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime)
import Data.UUID qualified as UUID
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Types (Query (..))
import Effectful (Eff, runEff)
import Hasql.Interpolate qualified as HI
import Models.Ids qualified as Projects
import Pkg.DeriveUtils (DB)
import Pkg.Parser (QueryComponents (..), SqlQueryCfg (..), ToQueryText (..), buildDateRange, defSqlQueryCfg, parseQueryToComponents, scopedWhere)
import Pkg.Parser.Expr (CmpOp (Eq), Expr (..), MatchOp (..), Values (..))
import Pkg.Parser.Stats (Section, traverseAst)
import PyF (fmt)
import Relude
import System.Config (AuthContext (..))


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
  runIdentity . traverseAst pure \case
    Match op s (ScalarFunc "cohort" [Str n]) | op `elem` [In, NotIn] -> case (op, Map.findWithDefault [] n members) of
      (NotIn, []) -> ValCmp Eq (Boolean True) (Boolean True)
      (_, []) -> Match op s (List [Null])
      (_, ms) -> Match op s (List $ Str <$> ms)
    e -> e


-- | Expand each @cohort("name")@ in a query to the people in it, read from TimeFusion. An unknown
-- cohort, one whose query fails, or one over 'memberCap' people is an error the caller shows,
-- never a silent cut. Every path that runs user KQL calls this before building SQL.
resolve :: AuthContext -> Projects.ProjectId -> UTCTime -> [Section] -> IO (Either Text [Section])
resolve ctx pid now ast = case cohortRefs ast of
  [] -> pure $ Right ast
  refs -> do
    saved <- runEff $ runHasqlPool ctx.hasqlPool $ cohortsByProject pid
    runExceptT $ (`substituteCohorts` ast) . Map.fromList <$> forM refs \n -> do
      let named msg = msg <> " \"" <> n <> "\""
      c <- maybe (throwE $ named "Unknown cohort") pure $ find ((== n) . (.name)) saved
      q <- except $ membersSql pid now c
      ids <- either (const $ throwE $ named "Could not read cohort") (pure . map PG.fromOnly) =<< liftIO (tryAny $ withResource ctx.timefusionPgPool \conn -> PG.query_ conn (Query $ encodeUtf8 q))
      when (length ids > memberCap) $ throwE $ named ("More than " <> show memberCap <> " people are in cohort")
      pure (n, ids)
