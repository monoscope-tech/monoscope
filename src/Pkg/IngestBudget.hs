module Pkg.IngestBudget (IngestBudget, newIngestBudget, ingestByteLimit, withIngestBytes, reserveDecode, releaseDecode, samplingAlone, Tally (..), hardCap, room, rates, pace, keeps) where

import Control.Concurrent.QSemN qualified as Q
import Control.Concurrent.STM (check, stateTVar)
import Data.Default (Default)
import Data.Digest.XXHash (xxHash)
import Data.Fixed (mod')
import Data.HashSet qualified as HS
import Data.Time (UTCTime (..))
import Data.UUID (UUID)
import Relude
import UnliftIO (MonadUnliftIO)
import UnliftIO.Exception (bracket_)


-- | Shared by every ingest path in an application context: it bounds the raw bytes being expanded
-- into decoded telemetry at the same time. Kafka consumers wait for their share ('withIngestBytes');
-- direct OTLP exports, decoded before their key is checked, are refused past a second, separate
-- 'ingestByteLimit' ('reserveDecode') for the exporter to retry, since protobuf inflates a run of
-- empty repeated messages ~100x. The set names the projects being sampled ('samplingAlone').
data IngestBudget = IngestBudget Q.QSemN (TVar Int) (TVar (HS.HashSet UUID))


ingestByteLimit :: Int
ingestByteLimit = 64 * 1024 * 1024


newIngestBudget :: IO IngestBudget
newIngestBudget = IngestBudget <$> Q.newQSemN ingestByteLimit <*> newTVarIO ingestByteLimit <*> newTVarIO mempty


-- | QSemN serves waiters in FIFO order. A record larger than the budget reserves
-- the whole budget and runs alone: rejecting or waiting for impossible capacity
-- would strand a valid Kafka record. Cancellation releases acquired capacity.
withIngestBytes :: MonadUnliftIO m => IngestBudget -> Natural -> m a -> m a
withIngestBytes (IngestBudget sem _ _) bytes =
  let reservation = fromIntegral $ min (fromIntegral ingestByteLimit) (max 1 bytes)
   in bracket_ (liftIO $ Q.waitQSemN sem reservation) (liftIO $ Q.signalQSemN sem reservation)


-- | Reserve @n@ more bytes of the direct exports' decode budget, or nothing when they don't fit.
reserveDecode :: IngestBudget -> Int -> IO Bool
reserveDecode (IngestBudget _ free _) n = atomically $ stateTVar free \f -> if n <= f then (True, f - n) else (False, f)


releaseDecode :: IngestBudget -> Int -> IO ()
releaseDecode (IngestBudget _ free _) n = atomically $ modifyTVar' free (+ n)


-- | Run @act@ while no other batch in this process samples any of @projects@. They take turns in the database
-- anyway, but a batch waiting there holds a pooled connection, and one busy project's could hold them all.
samplingAlone :: MonadUnliftIO m => IngestBudget -> HS.HashSet UUID -> m a -> m a
samplingAlone (IngestBudget _ _ sampling) projects =
  bracket_
    (atomically $ readTVar sampling >>= \busy -> check (HS.null $ HS.intersection busy projects) >> writeTVar sampling (busy <> projects))
    (atomically $ modifyTVar' sampling (`HS.difference` projects))


-- Free-tier sampling: spread a capped project's daily event budget across the UTC day
-- instead of keeping everything until the cap and nothing after it.
--
-- Pacing is ad-budget pacing: each pool keeps with probability (budget left) / (traffic
-- still expected today). Decisions hash a stable key (trace id, record id, metric series),
-- so every record sharing a key gets the same answer and a kept trace stays whole. Pacing is
-- approximate, but a project's batches are judged one at a time against 'room', so 'hardCap' holds.

-- | One pool's counters for a capped project, read from @projects.ingest_sampling@.
-- @seen@ counts before sampling, so yesterday's hours are a usable forecast of today's.
data Tally = Tally
  { keptToday :: Int
  , seenYesterdayAhead :: Int
  -- ^ yesterday's seen events from this hour of day onward
  , seenLastHour :: Int
  , seenThisHour :: Int
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Default)


-- $setup
-- >>> import Data.Time (fromGregorian)
-- >>> let noon = UTCTime (fromGregorian 2026 10 25) 43200


-- | Hard stop: past this many kept events in a day nothing more is kept, whatever the forecast.
--
-- >>> hardCap 10000
-- 12000
hardCap :: Int -> Int
hardCap budget = budget + budget `div` 5


-- | Keep probabilities (events, errors) for a project with a daily @budget@, from the hourly
-- usage meter and its two pools' tallies. A fifth of the budget is reserved for errors, so a
-- noisy success path can't crowd them out; at the hard cap by either count nothing is kept.
--
-- >>> rates noon 10000 0 (Tally 0 16000 0 0, Tally 0 0 0 0)
-- (0.5,1.0)
-- >>> rates noon 10000 0 (Tally 10000 0 0 0, Tally 2000 0 0 0)
-- (0.0,0.0)
-- >>> rates noon 10000 0 (Tally 10000 0 0 0, Tally 1999 0 0 0) -- one short of the cap
-- (0.0,1.0)
-- >>> rates noon 10000 12000 (Tally 0 0 0 0, Tally 0 0 0 0) -- the meter alone reached it
-- (0.0,0.0)
-- >>> rates noon 10000 0 (Tally 0 16000 0 0, Tally 2000 9000 0 0) -- error reserve spent
-- (0.5,0.0)
rates :: UTCTime -> Int -> Int -> (Tally, Tally) -> (Double, Double)
rates now budget metered pools@(events, errors)
  | room budget metered pools == 0 = (0, 0)
  | otherwise = (pace now (budget - reserve) events, pace now reserve errors)
  where
    reserve = budget `div` 5


-- | Events still keepable today before 'hardCap', by the hourly meter or the two pools' tallies.
--
-- >>> room 10000 0 (Tally 9000 0 0 0, Tally 2900 0 0 0)
-- 100
-- >>> room 10000 12500 (Tally 0 0 0 0, Tally 0 0 0 0)
-- 0
room :: Int -> Int -> (Tally, Tally) -> Int
room budget metered (events, errors) = max 0 (hardCap budget - max metered (events.keptToday + errors.keptToday))


-- | Keep probability for one pool: budget left over traffic still expected before 00:00 UTC.
-- The forecast is yesterday's traffic from this hour on, falling back to the recent hourly
-- rate; with no history at all, everything is kept until counters exist.
--
-- >>> pace noon 8000 (Tally 0 0 0 0)
-- 1.0
-- >>> pace noon 8000 (Tally 4000 40000 0 0) -- half the budget left, 10x that still coming
-- 0.1
-- >>> pace noon 8000 (Tally 4000 0 3600 0) -- no yesterday: 3600/h for the 12h left
-- 9.259259259259259e-2
-- >>> pace noon 8000 (Tally 8000 40000 0 0) -- spent
-- 0.0
pace :: UTCTime -> Int -> Tally -> Double
pace now budget t
  | left <= 0 = 0
  | forecast <= 0 = 1
  | otherwise = min 1 (fromIntegral left / forecast)
  where
    left = budget - t.keptToday
    secondOfDay = realToFrac (utctDayTime now) :: Double
    perSecond
      | t.seenLastHour > 0 = fromIntegral t.seenLastHour / 3600
      | otherwise = fromIntegral t.seenThisHour / max 60 (secondOfDay `mod'` 3600)
    forecast = if t.seenYesterdayAhead > 0 then fromIntegral t.seenYesterdayAhead else perSecond * (86400 - secondOfDay)


-- | Consistent keep decision: the key's hash, scaled to [0,1), against the probability.
-- Raising @p@ only adds keys, so a trace kept at a lower rate is kept at every higher one.
--
-- >>> keeps 1 "trace-a" && not (keeps 0 "trace-a")
-- True
-- >>> let n = length (filter (keeps 0.25 . show) [1 .. 10000 :: Int]) in n > 2300 && n < 2700
-- True
keeps :: Double -> Text -> Bool
keeps p key = fromIntegral (xxHash (encodeUtf8 key)) < p * (fromIntegral (maxBound :: Word32) + 1)
