module Main (main) where

import Data.List (lookup)
import Pkg.TestUtils (clearFixedProjects)
import Relude
import Spec qualified
import Test.Hspec.Runner (Config (..), defaultConfig, hspecWith)


-- Process-level sharding for the integration suite.
--
-- In-process hspec `parallel` deadlocks here: `withTestResources` builds a per-example
-- connection pool (resource-pool) whose background collector MVar gets orphaned when
-- hspec tears down `around` resources concurrently. So instead of one process with
-- parallel examples, `make test-shards` runs N OS processes — each its own RTS (own
-- pools, logger, globals; nothing shared) — and each runs a disjoint shard SEQUENTIALLY.
--
-- Sharding is keyed on the OUTERMOST describe group, so every example of a spec lands
-- in the same shard. That is required for the state-sharing specs (aroundAll / ordered
-- flows): splitting their examples across processes would break them.
--
-- SHARD_INDEX / SHARD_TOTAL drive it; absent (or TOTAL<=1) ⇒ run the whole suite, so
-- `cabal test`, `make test`, and the live-test-dev watcher are unchanged.
main :: IO ()
main = do
  idx <- (readMaybe =<<) <$> lookupEnv "SHARD_INDEX"
  tot <- (readMaybe =<<) <$> lookupEnv "SHARD_TOTAL"
  let cfg = case (idx, tot) of
        (Just i, Just n) | n > 1 -> defaultConfig{configFilterPredicate = Just (inShard i n)}
        _ -> defaultConfig
  clearFixedProjects
  hspecWith cfg Spec.spec
  where
    -- Every example of a group lands in one shard, except the groups split into parts: their
    -- examples are isolated (`around`, never `aroundAll`), so they hash by description.
    inShard :: Int -> Int -> ([String], String) -> Bool
    inShard i n (groups, desc) = i == fromMaybe (hashStr name `mod` n) (lookup (name, hashStr desc `mod` parts) plan)
      where
        name = concat (take 1 groups)
        parts = maybe 1 snd (lookup name measured)
        plan = snd $ foldl' place (replicate n 0, []) $ sortWith (Down . snd) [((g, p), secs `div` k) | (g, (secs, k)) <- measured, p <- [0 .. k - 1]]
        -- Heaviest first, each onto the least loaded shard.
        place (loads, placed) (part, secs) =
          let shard = maybe 0 snd $ viaNonEmpty head $ sort $ zip loads [0 ..]
           in ([if j == shard then l + secs else l | (j, l) <- zip [0 ..] loads], (part, shard) : placed)
    hashStr = foldl' (\a c -> a * 31 + ord c) 7
    -- (seconds, parts) for the slow groups, from the timestamps in CI's build-shard-*.log. A group missing
    -- here still runs, in the shard its name hashes to.
    measured :: [(String, (Int, Int))]
    measured =
      [ ("Pages.Bots", (372, 4))
      , ("Pages.ImpactReviews", (299, 3))
      , ("Opentelemetry.Ingestion", (96, 1))
      , ("Pages.CodeContext", (83, 1))
      , ("Monitoring", (59, 1))
      , ("Billing", (57, 1))
      , ("Pages.DashboardWidgets", (49, 1))
      , ("Pages.LogExplorer.Log", (41, 1))
      , ("Replay", (38, 1))
      , ("Pages.Uptime", (36, 1))
      , ("Web.DemoGuest", (34, 1))
      , ("CLI.CLI", (31, 1))
      , ("Pages.Infrastructure", (29, 1))
      , ("Endpoints", (27, 1))
      , ("BackgroundJobs", (25, 1))
      , ("Pages.Issues", (22, 1))
      ]
