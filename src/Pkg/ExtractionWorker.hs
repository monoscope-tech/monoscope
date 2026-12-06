-- | Sharded extraction worker: hash-routes project batches to single-writer
-- shard fibers for eager derivation + drain-track pattern tagging.
module Pkg.ExtractionWorker (
  WorkerState (..),
  WorkerPhase (..),
  ShardState (..),
  WorkQueue,
  enqueueWork,
  withNextWork,
  workQueueDrained,
  ExtractionBatch (..),
  ServiceBuffer (..),
  BufferedSpan (..),
  ServiceDrainTree (..),
  DrainFlushTask (..),
  CircuitBreaker,
  CircuitResult (..),
  newCircuitBreaker,
  runCircuitBreaker,
  initWorkerState,
  runRehydrationWorker,
  submitBatch,
  hashProjectId,
  runShardWorker,
  appendBufferedSpans,
  collectAgedFlushes,
  enforceBufferBound,
  evictStaleTrees,
  forceFlushAllBuffers,
  allQueuesDrained,
) where

import Control.Concurrent.STM (orElse, stateTVar)
import Control.Concurrent.STM qualified as STM
import Control.Concurrent.STM.TBQueue (TBQueue, isEmptyTBQueue, newTBQueueIO, readTBQueue, writeTBQueue)
import Data.HashMap.Strict qualified as HM
import Data.HashSet qualified as HashSet
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Effectful (Eff, IOE, type (:>))
import Effectful.Time qualified as Time
import Models.Projects.Projects qualified as Projects
import Pkg.Drain qualified as Drain
import Pkg.SchemaLearning qualified as SchemaLearning
import Relude
import System.Tracing (NotInstrumented)
import UnliftIO (bracket, mask, onException, tryAny)


-- | Simple STM circuit breaker for best-effort writes (e.g. TimeFusion).
-- Opens after 5 consecutive failures; stays open 60s then half-opens.
data CircuitState = CircuitClosed !Natural | CircuitOpen !UTCTime | CircuitHalfOpen


-- The generation invalidates writes admitted before a trip or completed probe.
newtype CircuitBreaker = CircuitBreaker (TVar (Natural, CircuitState))


data CircuitResult a = CircuitSkipped | CircuitSucceeded a | CircuitFailed !SomeException | CircuitTripped !SomeException


data CircuitCompletion = CircuitSuccess | CircuitFailure | CircuitCancelled


newCircuitBreaker :: IO CircuitBreaker
newCircuitBreaker = CircuitBreaker <$> newTVarIO (0, CircuitClosed 0)


-- | Admit one recovery probe after cooldown. Settle at completion time, including
-- cancellation, and ignore completions from an obsolete generation.
runCircuitBreaker :: (IOE :> es, Time.Time :> es) => CircuitBreaker -> Eff es a -> NotInstrumented (Eff es (CircuitResult a))
runCircuitBreaker (CircuitBreaker cb) action = mask \restore -> do
  now <- Time.currentTime
  admitted <- liftIO $ atomically do
    (generation, phase) <- readTVar cb
    case phase of
      CircuitClosed _ -> pure $ Just generation
      CircuitOpen openedAt
        | diffUTCTime now openedAt >= 60 -> writeTVar cb (generation, CircuitHalfOpen) $> Just generation
        | otherwise -> pure Nothing
      CircuitHalfOpen -> pure Nothing
  case admitted of
    Nothing -> pure CircuitSkipped
    Just generation ->
      ( do
          result <- tryAny (restore action)
          tripped <- complete generation (either (const CircuitFailure) (const CircuitSuccess) result)
          pure $ case result of
            Right value -> CircuitSucceeded value
            Left err -> if tripped then CircuitTripped err else CircuitFailed err
      )
        `onException` void (complete generation CircuitCancelled)
  where
    complete ticket completion = do
      now <- Time.currentTime
      liftIO $ atomically $ stateTVar cb \current@(generation, phase) ->
        let unchanged = (False, current)
            opened = (True, (generation + 1, CircuitOpen now))
         in if ticket /= generation
              then unchanged
              else case phase of
                CircuitClosed failures -> case completion of
                  CircuitSuccess -> (False, (generation, CircuitClosed 0))
                  CircuitFailure
                    | failures >= 4 -> opened
                    | otherwise -> (False, (generation, CircuitClosed (failures + 1)))
                  CircuitCancelled -> unchanged
                CircuitOpen _ -> unchanged
                CircuitHalfOpen -> case completion of
                  CircuitSuccess -> (False, (generation + 1, CircuitClosed 0))
                  CircuitFailure -> opened
                  CircuitCancelled -> opened


-- | Intake opens after startup and closes before draining.
data WorkerPhase = Starting | Accepting | Draining
  deriving stock (Eq, Show)


-- | Top-level worker handle owned by `AuthContext`. Parameterized on the span
-- row type; see `ExtractionBatch` for the cycle-avoidance rationale.
data WorkerState s = WorkerState
  { shards :: !(V.Vector (ShardState s))
  , lifecycle :: !(TVar WorkerPhase)
  , droppedBatches :: !(IORef Int)
  , droppedFlushTasks :: !(IORef Int)
  }


-- | Dequeuing acquires the single writer until its callback finishes. An item naming a project
-- ('keyOf') is refused once that project holds @share@ queued items, so one tenant filling a
-- shard cannot refuse the tenants hashed beside it.
data WorkQueue a = WorkQueue
  { queue :: !(TBQueue a)
  , available :: !(STM.TMVar ())
  , keyOf :: a -> Maybe Projects.ProjectId
  , share :: !Int
  , held :: !(TVar (HashMap Projects.ProjectId Int))
  }


-- | Half the capacity per project.
newWorkQueue :: (a -> Maybe Projects.ProjectId) -> Natural -> IO (WorkQueue a)
newWorkQueue keyOf capacity = WorkQueue <$> newTBQueueIO capacity <*> STM.newTMVarIO () <*> pure keyOf <*> pure (max 1 (fromIntegral capacity `div` 2)) <*> newTVarIO HM.empty


enqueueWork :: WorkQueue a -> a -> STM Bool
enqueueWork q item = do
  full <- maybe (pure False) (\pid -> (>= q.share) . HM.findWithDefault 0 pid <$> readTVar q.held) (q.keyOf item)
  if full then pure False else (True <$ writeWork q item) `orElse` pure False


writeWork :: WorkQueue a -> a -> STM ()
writeWork q item = writeTBQueue q.queue item >> whenJust (q.keyOf item) \pid -> modifyTVar' q.held (HM.insertWith (+) pid 1)


withNextWork :: WorkQueue a -> (a -> IO b) -> NotInstrumented (IO b)
withNextWork q =
  bracket
    (atomically $ STM.takeTMVar q.available >> readTBQueue q.queue >>= \item -> item <$ whenJust (q.keyOf item) (modifyTVar' q.held . HM.update (\n -> n - 1 <$ guard (n > 1))))
    (const $ atomically $ STM.putTMVar q.available ())


workQueueDrained :: WorkQueue a -> STM Bool
workQueueDrained q = (&&) <$> isEmptyTBQueue q.queue <*> (not <$> STM.isEmptyTMVar q.available)


data ShardState s = ShardState
  { ingressQ :: !(WorkQueue (ExtractionBatch s))
  , drainFlushQ :: !(WorkQueue DrainFlushTask)
  , rehydrationQ :: !(WorkQueue (IO ()))
  , drainBuffers :: !(IORef (HashMap (Projects.ProjectId, Text) ServiceBuffer))
  , drainTrees :: !(IORef (HashMap (Projects.ProjectId, Text) ServiceDrainTree))
  , pendingRehydrations :: !(IORef (HashSet (Projects.ProjectId, Text)))
  , schemaState :: !(IORef SchemaLearning.SchemaShardState)
  -- ^ Schema-learning catalog state, owned by this shard. Single-writer
  -- (the shard fiber); the flush worker swaps the dirty subset via
  -- 'atomicModifyIORef''.
  }


-- | In-memory hand-off payload. Parameterized on span type `s` to avoid
-- circular imports with Models.Telemetry.
data ExtractionBatch s = ExtractionBatch
  { projectId :: !Projects.ProjectId
  , projectCache :: !Projects.ProjectCache
  , spans :: !(V.Vector s)
  , spanIds :: !(V.Vector Text)
  , traceIds :: !(V.Vector Text)
  , batchMinTs :: !UTCTime
  , batchMaxTs :: !UTCTime
  }


data ServiceBuffer = ServiceBuffer
  { pendingSpans :: ![BufferedSpan]
  , oldestAt :: !UTCTime
  , spanCount :: !Int
  }


data BufferedSpan = BufferedSpan
  { eventId :: !Text -- Telemetry row UUID, present even on logs without span context
  , spanCtxId :: !Text
  , traceId :: !Text
  , timestamp :: !UTCTime
  , summary :: !Text
  , isError :: !Bool
  }


data ServiceDrainTree = ServiceDrainTree
  { tree :: !Drain.DrainTree
  , lastSeededAt :: !UTCTime
  , maxPatternSeenAt :: !(Maybe UTCTime)
  }


data DrainFlushTask = DrainFlushTask
  { projectId :: !Projects.ProjectId
  , serviceName :: !Text
  , spans :: ![BufferedSpan]
  , flushedAt :: !UTCTime
  }


-- | Build an idle `WorkerState` with `numShards` empty shards.
initWorkerState :: Int -> Int -> IO (WorkerState s)
initWorkerState numShards queueCapacity = do
  shards <-
    V.replicateM (max 1 numShards) do
      ingressQ <- newWorkQueue (Just . (.projectId)) (fromIntegral (max 1 queueCapacity))
      drainFlushQ <- newWorkQueue (Just . (.projectId)) 32
      rehydrationQ <- newWorkQueue (const Nothing) 8
      drainBuffers <- newIORef HM.empty
      drainTrees <- newIORef HM.empty
      pendingRehydrations <- newIORef HashSet.empty
      schemaState <- newIORef SchemaLearning.emptySchemaShardState
      pure ShardState{ingressQ, drainFlushQ, rehydrationQ, drainBuffers, drainTrees, pendingRehydrations, schemaState}
  lifecycle <- newTVarIO Starting
  droppedBatches <- newIORef 0
  droppedFlushTasks <- newIORef 0
  pure WorkerState{shards, lifecycle, droppedBatches, droppedFlushTasks}


-- | Non-blocking hand-off. Returns False if disabled, full, or the project holds its share; nothing retries a refused batch.
submitBatch :: WorkerState s -> ExtractionBatch s -> STM Bool
submitBatch st batch = do
  phase <- readTVar st.lifecycle
  if phase /= Accepting || V.null st.shards
    then pure False
    else do
      let shardIx = hashProjectId batch.projectId `mod` V.length st.shards
          shard = V.unsafeIndex st.shards shardIx
      enqueueWork shard.ingressQ batch


-- | Stable XOR hash of ProjectId UUID bytes for shard routing. Must stay
-- stable across deploys (single-writer invariant).
hashProjectId :: Projects.ProjectId -> Int
hashProjectId pid =
  let (w1, w2, w3, w4) = UUID.toWords pid.unwrap
   in fromIntegral (w1 `xor` w2 `xor` w3 `xor` w4)


-- | Shard fiber body: consume batches, trap per-batch exceptions (safety-net
-- retries failed rows). Processor callback injected to avoid import cycle.
runShardWorker
  :: (Text -> IO ())
  -- ^ logger for per-batch failures (caller injects its effect runner here)
  -> (ExtractionBatch s -> ShardState s -> IO ())
  -- ^ eager-track processor — receives the batch and its owning shard
  -> ShardState s
  -> NotInstrumented (IO ())
runShardWorker logWarn processor shard = forever $ withNextWork shard.ingressQ \batch -> do
  tryAny (processor batch shard) >>= \case
    Right () -> pass
    Left e -> logWarn $ "extraction-worker batch failed: " <> show e


-- | Dedicated rehydration worker per shard: drains rehydrationQ sequentially.
runRehydrationWorker :: (Text -> IO ()) -> ShardState s -> NotInstrumented (IO ())
runRehydrationWorker logWarn shard = forever $ withNextWork shard.rehydrationQ \job -> do
  tryAny job >>= \case
    Right () -> pass
    Left e -> logWarn $ "rehydration job failed: " <> show e


-- | Append spans into per-(project, service) drain buffers; evict + enqueue
-- any buffer crossing `flushBatchSize`.
appendBufferedSpans
  :: ShardState s
  -> Projects.ProjectId
  -> Int
  -- ^ flushBatchSize — evict + enqueue buffers crossing this span count.
  -> UTCTime
  -> IORef Int
  -- ^ droppedFlushTasks counter to bump on queue-full
  -> [(Text, BufferedSpan)]
  -- ^ per-span (serviceName, BufferedSpan) — summary must already be `T.copy`'d.
  -> NotInstrumented (IO ())
appendBufferedSpans shard pid flushBatchSize now droppedCounter incoming = do
  toFlush <- atomicModifyIORef' shard.drainBuffers \buffers0 ->
    let (buffers1, flushAcc) = foldl' stepInsert (buffers0, []) incoming
        stepInsert (!bufs, !acc) (svcName, bs) =
          let key = (pid, svcName)
              merged = case HM.lookup key bufs of
                Nothing -> ServiceBuffer{pendingSpans = [bs], oldestAt = bs.timestamp, spanCount = 1}
                Just sb ->
                  sb
                    { pendingSpans = bs : sb.pendingSpans
                    , oldestAt = min sb.oldestAt bs.timestamp
                    , spanCount = sb.spanCount + 1
                    }
           in if merged.spanCount >= flushBatchSize
                then (HM.delete key bufs, (svcName, merged) : acc)
                else (HM.insert key merged bufs, acc)
     in (buffers1, flushAcc)
  for_ toFlush \(svcName, sb) -> do
    ok <- enqueueFlush (enqueueWork shard.drainFlushQ) pid svcName sb now
    unless ok $ atomicModifyIORef' droppedCounter \n -> (n + 1, ())


-- | Evict every buffer matching `p` across all shards into their drainFlushQ.
flushBuffersWhere :: WorkerState s -> (WorkQueue DrainFlushTask -> DrainFlushTask -> STM Bool) -> (ServiceBuffer -> Bool) -> UTCTime -> IO ()
flushBuffersWhere st admit p now =
  V.forM_ st.shards \shard -> do
    evicted <- atomicModifyIORef' shard.drainBuffers \bufs ->
      let hit = HM.filter p bufs in (HM.difference bufs hit, hit)
    for_ (HM.toList evicted) \((pid, svcName), sb) -> do
      ok <- enqueueFlush (admit shard.drainFlushQ) pid svcName sb now
      unless ok $ atomicModifyIORef' st.droppedFlushTasks \n -> (n + 1, ())


-- | Evict buffers older than `maxAgeSecs` into drainFlushQ.
collectAgedFlushes :: WorkerState s -> Int -> UTCTime -> IO ()
collectAgedFlushes st maxAgeSecs now =
  flushBuffersWhere st enqueueWork (\sb -> diffUTCTime now sb.oldestAt >= fromIntegral @Int @NominalDiffTime maxAgeSecs) now


-- | Force-flush largest buffers until total spans are under `maxSpans`.
enforceBufferBound :: WorkerState s -> Int -> UTCTime -> IO ()
enforceBufferBound st maxSpans now = go
  where
    go = do
      candidates <-
        concat <$> V.forM st.shards \shard -> do
          bufs <- readIORef shard.drainBuffers
          pure [(shard, k, sb) | (k, sb) <- HM.toList bufs]
      let totalSpans = sum [sb.spanCount | (_, _, sb) <- candidates]
      when (totalSpans > maxSpans)
        $ for_ (viaNonEmpty Relude.last $ sortOn (\(_, _, sb) -> sb.spanCount) candidates) \(shard, (pid, svcName), _) -> do
          evicted <- atomicModifyIORef' shard.drainBuffers \bufs ->
            let key = (pid, svcName)
             in case HM.lookup key bufs of
                  Nothing -> (bufs, Nothing)
                  Just sb -> (HM.delete key bufs, Just sb)
          for_ evicted \sb -> do
            ok <- enqueueFlush (enqueueWork shard.drainFlushQ) pid svcName sb now
            if ok
              then go
              else do
                -- Put buffer back since the flush queue is full.
                atomicModifyIORef' shard.drainBuffers \bufs -> (HM.insert (pid, svcName) sb bufs, ())
                atomicModifyIORef' st.droppedFlushTasks \n -> (n + 1, ())


-- | LRU eviction: remove drainTrees entries stale > 1 hour or exceeding cap.
evictStaleTrees :: WorkerState s -> Int -> UTCTime -> IO ()
evictStaleTrees st maxTrees now = do
  V.forM_ st.shards \shard ->
    atomicModifyIORef' shard.drainTrees \m ->
      let oneHour = 3600 :: NominalDiffTime
          fresh = HM.filter (\sdt -> diffUTCTime now sdt.lastSeededAt < oneHour) m
       in if HM.size fresh <= maxTrees
            then (fresh, ())
            else
              -- Still over cap after time-based eviction: drop oldest entries.
              let sorted = sortOn ((.lastSeededAt) . snd) (HM.toList fresh)
                  kept = HM.fromList $ drop (HM.size fresh - maxTrees) sorted
               in (kept, ())


-- | Force-flush every drain buffer across all shards into their drainFlushQ.
-- Used during graceful shutdown so buffered spans get pattern-tagged before exit.
forceFlushAllBuffers :: WorkerState s -> UTCTime -> IO ()
forceFlushAllBuffers st = flushBuffersWhere st (\queue task -> True <$ writeWork queue task) (const True)


-- | Enqueue a buffer with the caller's backpressure policy.
enqueueFlush :: (DrainFlushTask -> STM Bool) -> Projects.ProjectId -> Text -> ServiceBuffer -> UTCTime -> NotInstrumented (IO Bool)
enqueueFlush send pid svcName sb now = atomically $ send DrainFlushTask{projectId = pid, serviceName = svcName, spans = reverse sb.pendingSpans, flushedAt = now}


-- | Every queue is empty and every claimed callback has finished.
allQueuesDrained :: WorkerState s -> STM Bool
allQueuesDrained st =
  V.and
    <$> V.forM st.shards \shard -> do
      andM [workQueueDrained shard.ingressQ, workQueueDrained shard.drainFlushQ, workQueueDrained shard.rehydrationQ]
