module Pkg.Queue (
  pubsubService,
  pubsubBatchAcks,
  BatchAcks (..),
  kafkaService,
  KafkaRole (..),
  consumerGroupFor,
  DeadLetters (..),
  retried,
  decoupledLoop,
  pollKafkaBatch,
  parseKafkaFetchQueues,
  watchPartitions,
  ConsumerEff,
  publishRawToKafka,
  publishToDeadLetterQueue,
  getOrInitKafkaProducer,
  kafkaSaslExtraProps,
  runSharedProducer,
  runKafkaProducerWith,
  runParkingReplayWith,
  singlePoll,
  closeSharedKafkaProducer,
  -- exposed for unit tests: the pure consumer logic
  chunksByBytes,
  PartProgress (..),
  completeOffsets,
  retryTiers,
  parkingTopicFor,
  RetryRoute (..),
  retryDestination,
  stallTicks,
) where

import Control.Concurrent.STM (swapTVar)
import Control.Exception.Annotated (checkpoint)
import Control.Lens ((^?), _Just)
import Control.Lens qualified as L
import Control.Monad.Trans.Resource (runResourceT)
import Data.Aeson qualified as AE
import Data.Aeson.KeyMap qualified as AKM
import Data.Aeson.Types qualified as AET
import Data.Annotation (toAnnotation)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy.Base64 qualified as LB64
import Data.Effectful.Hasql qualified as Hasql
import Data.Generics.Product (field)
import Data.HashMap.Strict qualified as HM
import Data.List.Extra (lookup)
import Data.Map.Strict qualified as Map
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Lazy.Encoding qualified as LT
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
import Effectful
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError, tryError)
import Effectful.Ki qualified as Ki
import Effectful.Log (Log)
import Effectful.Time qualified as Time
import Gogol qualified as Google
import Gogol.Auth.ApplicationDefault qualified as Google
import Gogol.Data.Base64 (_Base64)
import Gogol.PubSub qualified as PubSub
import Kafka.Consumer qualified as K
import Kafka.Effectful qualified as KE
import Kafka.Effectful.Consumer.Effect qualified as KEC
import Kafka.Effectful.Producer.Effect qualified as KEP
import Kafka.Metadata qualified as KM
import Kafka.Producer qualified as KP
import Log (LogLevel (..), Logger, runLogT)
import Log qualified as LogBase
import Models.Telemetry.Telemetry qualified as Telemetry
import OpenTelemetry.Attributes qualified as OA
import OpenTelemetry.Instrumentation.Kafka qualified as OKafka
import OpenTelemetry.Trace (TracerProvider)
import Pkg.IngestBudget qualified as IngestBudget
import Relude
import Relude.Extra.Foldable1 (minimum1)
import System.Config
import System.IO.Unsafe (unsafePerformIO)
import System.Logging (logWarn)
import System.Tracing (MessagingOp (Process), MessagingSystem (..), NotInstrumented, SpanKind (Consumer), SpanStatus (..), addEvent, batchSpanAttrs, messagingAttrs, setStatus, withSpanKind)
import System.Types (ATBackgroundCtx, ATBackgroundEffects, runBackground)
import UnliftIO (throwIO)
import UnliftIO.Concurrent (threadDelay)
import UnliftIO.Exception (handleAny, mask, onException, tryAny)
import UnliftIO.MVar (modifyMVar, withMVar)
import UnliftIO.STM (newTBQueueIO, readTBQueue, writeTBQueue)


-- | The SASL/SCRAM connection props shared by every Kafka client (consumer,
-- shared producer, parking-redrive). One source of truth so a mechanism or
-- credential change can't drift between clients.
kafkaSaslExtraProps :: EnvConfig -> [(Text, Text)]
kafkaSaslExtraProps cfg =
  [ ("security.protocol", "sasl_plaintext")
  , ("sasl.mechanism", "SCRAM-SHA-256")
  , ("sasl.username", cfg.kafkaUsername)
  , ("sasl.password", cfg.kafkaPassword)
  ]


-- Process-wide cached Kafka producer. librdkafka producers are heavyweight
-- (TCP, SASL handshake, idempotence PID acquisition) and leak resources if
-- created per message. We initialize one lazily and reuse for the lifetime
-- of the process; a failed init leaves Nothing, so it is retried next call.
sharedKafkaProducer :: MVar (Maybe KP.KafkaProducer)
sharedKafkaProducer = unsafePerformIO (newMVar Nothing)
{-# NOINLINE sharedKafkaProducer #-}


getOrInitKafkaProducer :: EnvConfig -> NotInstrumented (IO KP.KafkaProducer)
getOrInitKafkaProducer envCfg =
  -- Fast path: once initialized, every produce hits a lock-free readMVar rather
  -- than serializing on modifyMVar (librdkafka's produceMessage is already
  -- thread-safe + non-blocking; the global lock would be pure contention).
  readMVar sharedKafkaProducer >>= \case
    Just p -> pure p
    Nothing -> modifyMVar sharedKafkaProducer $ \case
      Just p -> pure (Just p, p)
      Nothing -> do
        -- librdkafka builds a producer with no brokers and then silently drops what it enqueues.
        when (all T.null envCfg.kafkaBrokers) $ throwIO (K.KafkaBadSpecification "no Kafka brokers configured")
        p <- either throwIO pure =<< KP.newProducer (kafkaProducerProps envCfg)
        pure (Just p, p)
  where
    -- librdkafka producer settings. linger.ms/batch.size are tuned aggressively
    -- because the producer is now reused process-wide (see sharedKafkaProducer);
    -- larger batches amortize SASL/TCP/idempotence overhead across many messages.
    kafkaProducerProps :: EnvConfig -> KP.ProducerProperties
    kafkaProducerProps cfg =
      KP.brokersList (map K.BrokerAddress cfg.kafkaBrokers)
        <> foldMap (uncurry KP.extraProp) (kafkaSaslExtraProps cfg)
        <> KP.extraProp "acks" "all"
        <> KP.extraProp "retries" "2147483647"
        <> KP.extraProp "max.in.flight.requests.per.connection" "5"
        <> KP.extraProp "enable.idempotence" "true"
        <> KP.extraProp "compression.type" "snappy"
        <> KP.extraProp "batch.size" "1048576" -- 1 MiB batches (was 16 KiB)
        <> KP.extraProp "linger.ms" "50" -- wait up to 50ms to coalesce (was 5ms)
        <> KP.extraProp "queue.buffering.max.messages" "1000000"
        <> KP.extraProp "queue.buffering.max.kbytes" "1048576" -- 1 GiB librdkafka queue cap
        <> KP.extraProp "request.timeout.ms" "30000"
        <> KP.extraProp "delivery.timeout.ms" "120000"
        -- Must track the broker's kafka_batch_max_bytes / topic max.message.bytes
        -- (120 MiB). DLQ re-publishes re-stamp headers onto messages already near
        -- the original cap; a tighter limit rejects the enqueue (MsgSizeTooLarge,
        -- a librdkafka-local per-message check) and wedges the partition.
        <> KP.extraProp "message.max.bytes" "125829120" -- 120 MiB (matches broker cap; 20 MiB header headroom over the 100 MiB replay payload cap)
        <> KP.extraProp "receive.message.max.bytes" "167772160" -- 160 MiB socket buffer (> message.max.bytes)
        <> KP.logLevel KP.KafkaLogInfo


-- | Flush any in-flight librdkafka batches and release the cached producer.
-- Safe to call multiple times. Intended for graceful shutdown.
closeSharedKafkaProducer :: IO ()
closeSharedKafkaProducer = modifyMVar sharedKafkaProducer $ \case
  Nothing -> pure (Nothing, ())
  Just p -> do
    -- 30s flush window covers delivery.timeout.ms worst-case for queued batches
    _ <- tryAny $ KP.flushProducer p
    _ <- tryAny $ KP.closeProducer p
    pure (Nothing, ())


-- | Interpret kafka-effectful against the process-wide cached producer.
-- Produces throw enqueue errors; flushing waits for this scope's delivery
-- reports and throws delivery errors before callers advance offsets or acks.
runSharedKafkaProducer :: (Error K.KafkaError :> es, IOE :> es) => AuthContext -> Eff (KE.KafkaProducer ': es) a -> Eff es a
runSharedKafkaProducer appCtx = runKafkaProducerWith (getOrInitKafkaProducer appCtx.config)


-- | Borrow a producer lazily; the caller owns its lifetime. Flush waits for
-- this scope's delivery reports and preserves failures across repeated flushes.
runKafkaProducerWith :: (Error K.KafkaError :> es, IOE :> es) => IO KP.KafkaProducer -> Eff (KE.KafkaProducer ': es) a -> Eff es a
runKafkaProducerWith getProducer action = do
  receipts <- newTVarIO []
  flushing <- newMVar ()
  let flush = withMVar flushing \_ -> mask \restore -> do
        pending <- atomically $ swapTVar receipts []
        let retain = atomically $ modifyTVar' receipts (pending <>)
        failure <-
          restore
            ( do
                producer <- getProducer
                KP.flushProducer producer
                reports <- atomically $ traverse readTMVar pending
                pure $ asum $ reports <&> \case
                  KP.DeliverySuccess{} -> Nothing
                  KP.DeliveryFailure _ err -> Just err
                  KP.NoMessageError err -> Just err
            )
            `onException` retain
        when (isJust failure) retain
        pure failure
  interpret
    ( \_ -> \case
        KEP.ProduceMessage rec -> do
          receipt <- newEmptyTMVarIO
          queued <- liftIO $ getProducer >>= \producer -> OKafka.produceMessage' producer rec (atomically . void . tryPutTMVar receipt)
          case queued of
            Left (KP.ImmediateError err) -> throwError err
            Right () -> atomically $ modifyTVar' receipts (receipt :)
        KEP.FlushProducer -> whenJustM (liftIO flush) throwError
        KEP.AskProducerHandle -> liftIO getProducer
        -- Keep unsupported operations explicit so dependency additions fail compilation.
        KEP.ProduceMessage' _ _ -> unsupported "ProduceMessage'"
        KEP.ProduceMessageSync _ -> unsupported "ProduceMessageSync"
        KEP.ProduceMessageBatch _ -> unsupported "ProduceMessageBatch"
        KEP.InitTransactions _ -> unsupported "InitTransactions"
        KEP.BeginTransaction -> unsupported "BeginTransaction"
        KEP.CommitTransaction _ -> unsupported "CommitTransaction"
        KEP.AbortTransaction _ -> unsupported "AbortTransaction"
        KEP.SendOffsetsToTransaction{} -> unsupported "SendOffsetsToTransaction"
    )
    action
  where
    unsupported :: Text -> a
    unsupported op = error $ "runSharedKafkaProducer: " <> op <> " is not interpreted by the shared producer"


-- | Re-drive parking messages with a fresh retry budget. The caller supplies
-- connection properties and owns the producer's lifetime.
runParkingReplayWith :: (Error K.KafkaError :> es, IOE :> es) => IO KP.KafkaProducer -> K.ConsumerProperties -> Text -> Int -> Eff es Int
runParkingReplayWith getProducer props dlq cap =
  runKafkaProducerWith getProducer $ KE.runKafkaConsumer (props <> singlePoll) (K.topics [K.TopicName $ parkingTopicFor dlq] <> K.offsetReset K.Earliest) do
    -- Delivery reports, not an empty producer queue, authorize advancing offsets.
    let commit = KE.flushProducer >> KE.commitAllOffsets K.OffsetCommit
        dropHdrs = ["monoscope-attempt-count", "monoscope-next-due-at", "monoscope-poison-reason"]
        -- An empty poll before the group assigns a partition says nothing about the topic: a slow
        -- rebalance once ended the replay having moved nothing. Waiting for an assignment has its own bound.
        go n misses unassigned
          | n >= cap || misses >= 3 || unassigned >= 12 = pure n
          | otherwise =
              KE.pollMessage (K.Timeout 5000) >>= \case
                Nothing -> KE.assignment >>= \assigned -> if null assigned then go n misses (unassigned + 1) else go n (misses + 1) unassigned
                Just rec -> do
                  let headers = filter ((`notElem` dropHdrs) . fst) $ K.headersToList rec.crHeaders
                  KE.produceMessage $ KP.ProducerRecord (K.TopicName dlq) KP.UnassignedPartition rec.crKey rec.crValue (K.headersFromList headers)
                  when (n `mod` 200 == 199) commit
                  go (n + 1) 0 unassigned
    moved <- go 0 0 0
    when (moved > 0) commit
    pure moved


-- | For a consumer that only ever polls. The default mode pauses a partition right after assigning it, to
-- move it to another queue; when that crosses librdkafka starting the fetch, the start is dropped and the
-- partition never delivers (7 of 800 joins against the mock broker, 0 of 800 in this mode). Goes last: the
-- rightmost properties decide the mode, and every other property carries the default.
singlePoll :: K.ConsumerProperties
singlePoll = K.callbackPollMode K.CallbackPollModeSync


-- | One-shot producer for callers not already in a producer scope (web
-- handlers): runs the action against the shared producer and surfaces failure as
-- @Left@ text. Wraps the producer + error interpreters so callers need no Kafka
-- imports. 'tryAny' is essential: producer init throws an IO 'K.KafkaError'
-- (e.g. "sasl.username and sasl.password must be set" when Kafka is unconfigured,
-- or a broker that's down) which 'runErrorNoCallStack' does NOT catch — without
-- this the handler crashes instead of degrading to a "warning" for the client.
runSharedProducer :: IOE :> es => AuthContext -> Eff (KE.KafkaProducer ': Error K.KafkaError ': es) a -> Eff es (Either Text a)
runSharedProducer appCtx act =
  tryAny (runErrorNoCallStack @K.KafkaError (runSharedKafkaProducer appCtx act)) <&> \case
    Left e -> Left (toText (show e)) -- init/enqueue threw (unconfigured/unreachable Kafka)
    Right r -> first (toText . show) r -- enqueue surfaced KafkaError via the Error effect


-- | Shared batch-processing span for both ingest paths: a Consumer span over the fn invocation
-- with batch.started/completed/write_failed events and Ok/Error status. The attribute list carries
-- what differs between pubsub and kafka.
runBatchSpan
  :: Text
  -> MessagingSystem
  -> Text
  -> Int
  -> HM.HashMap Text Text
  -> [(Text, OA.Attribute)]
  -> ATBackgroundCtx (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))
  -> ATBackgroundCtx (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))
runBatchSpan spanName system topic n headers attrs run = withSpanKind Consumer spanName (batchSpanAttrs n headers <> messagingAttrs system topic Process <> attrs) \sp -> do
  addEvent sp "batch.started" []
  res <- run
  res <$ case res of
    Right (ids, poison) -> do
      addEvent sp "batch.completed" [("processed_count", OA.toAttribute (length ids)), ("poison_count", OA.toAttribute (length poison))]
      setStatus sp Ok
    Left wf -> do
      let !summary = Telemetry.writeFailureSummary wf
      addEvent sp "batch.write_failed" [("write_failure", OA.toAttribute summary)]
      setStatus sp (Error summary)


-- pubsubService connects to the pubsub service and listens for  messages,
-- then it calls the processMessage function to process the messages, and
-- acknoleges the list message in one request.
pubsubService :: Log.Logger -> AuthContext -> TracerProvider -> [Text] -> ([(Text, ByteString, Maybe Text)] -> HM.HashMap Text Text -> ATBackgroundCtx (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))) -> IO ()
pubsubService appLogger appCtx tp topics fn = checkpoint "pubsubService" do
  let envConfig = appCtx.config
  creds <- case envConfig.googleServiceAccountB64 of
    "" -> Google.getApplicationDefault appCtx.httpManager
    sa -> pure $ either (error . toText) id $ Google.fromJSONCredentials $ either error id $ LB64.decodeBase64Untyped (LT.encodeUtf8 sa)
  env <- Google.newEnvWith creds (\_ _ -> pass) appCtx.httpManager <&> (Google.envScopes L..~ pubSubScope)

  let pullReq = PubSub.newPullRequest & field @"maxMessages" L.?~ fromIntegral envConfig.messagesPerPubsubPullBatch

  forever
    $ runResourceT
    $ for_ topics \topic -> do
      result <- tryAny $ checkpoint (toAnnotation $ "pubsubTopic loop: " <> topic) do
        let subscription = "projects/past-3/subscriptions/" <> topic <> "-sub"
        pullResp <- Google.send env $ PubSub.newPubSubProjectsSubscriptionsPull pullReq subscription
        let messages = fromMaybe [] (pullResp L.^. field @"receivedMessages")
        let !(unreadable, validMsgs) = readablePubsubMessages messages
        -- Never acknowledged, so Pub/Sub redelivers them: say so instead of dropping them silently.
        unless (null unreadable)
          . liftIO
          . runLogT "pubsub-service" appLogger LogAttention
          $ LogBase.logAttention
            "pubsubService: skipped messages with no ackId or data"
            (AE.object ["topic" AE..= topic, "skipped" AE..= length unreadable, "received" AE..= length messages, "message_ids" AE..= mapMaybe (^? field @"message" . _Just . field @"messageId" . _Just) unreadable])
        let msgAttrs = HM.delete pubsubKeyAttr . maybeToMonoid $ messages ^? L.folded . field @"message" . _Just . field @"attributes" . _Just . field @"additional"

        msgIds <-
          tryAny
            ( liftIO
                $ runBackground appLogger appCtx tp
                $ runBatchSpan
                  "pubsub.process_batch"
                  GcpPubsub
                  topic
                  (length validMsgs)
                  msgAttrs
                  [("messaging.destination.subscription.name", OA.toAttribute subscription)]
                  (fn validMsgs msgAttrs)
            )
            >>= \batchRes ->
              liftIO
                $ fromRight []
                <$> runBackground appLogger appCtx tp (runErrorNoCallStack @K.KafkaError (runSharedKafkaProducer appCtx (pubsubBatchAcks (retried appCtx.config.kafkaDeadLetterTopic) topic [(a, b) | (a, b, _) <- validMsgs] msgAttrs batchRes)))

        unless (null msgIds)
          $ void
          $ Google.send env
          $ PubSub.newPubSubProjectsSubscriptionsAcknowledge (PubSub.newAcknowledgeRequest & field @"ackIds" L..~ Just msgIds) subscription
      whenLeft_ result
        $ liftIO
        . runLogT "pubsub-service" appLogger LogAttention
        . LogBase.logAttention "pubsubService: outer loop exception"
        . show
  where
    pubSubScope :: Proxy '["https://www.googleapis.com/auth/pubsub"]
    pubSubScope = Proxy


-- | Split a pull into the messages the pipeline can read and those it cannot: no ackId or no data.
-- A readable message carries its 'pubsubKeyAttr' attribute, the API key it was published with.
--
-- >>> import Gogol.Data.Base64 (Base64 (..))
-- >>> let msg ack body = PubSub.newReceivedMessage & field @"ackId" L..~ ack & field @"message" L..~ Just (PubSub.newPubsubMessage & field @"data'" L..~ (Base64 <$> body))
-- >>> let keyed = msg (Just "a2") (Just "{}") & field @"message" . _Just . field @"attributes" L..~ Just (PubSub.newPubsubMessage_Attributes $ one (pubsubKeyAttr, "k2"))
-- >>> bimap length (map \(a, _, k) -> (a, k)) $ readablePubsubMessages [msg (Just "a1") (Just "{}"), keyed, msg Nothing (Just "{}"), msg (Just "a3") Nothing]
-- (2,[("a1",Nothing),("a2",Just "k2")])
readablePubsubMessages :: [PubSub.ReceivedMessage] -> ([PubSub.ReceivedMessage], [(Text, ByteString, Maybe Text)])
readablePubsubMessages = partitionWith \msg ->
  maybeToRight msg $ (,,msg ^? field @"message" . _Just . field @"attributes" . _Just . field @"additional" . L.ix pubsubKeyAttr) <$> msg.ackId <*> msg ^? field @"message" . _Just . field @"data'" . _Just . _Base64


-- | The Pub/Sub message attribute carrying the publisher's API key. Kept out of batch attributes,
-- which reach span attributes and DLQ headers.
pubsubKeyAttr :: Text
pubsubKeyAttr = "x-api-key"


-- | Publish a value to a Kafka topic verbatim, with the given headers. The
-- bytes are written exactly as given — structured-data callers must encode
-- themselves (e.g. 'AE.encode'); binary callers (the DLQ) pass the original
-- message bytes so the consumer decodes them unchanged.
publishRawToKafka :: KE.KafkaProducer :> es => Text -> ByteString -> HM.HashMap Text Text -> Eff es ()
publishRawToKafka topicName messageData attributes =
  KE.produceMessage
    KP.ProducerRecord
      { prTopic = K.TopicName topicName
      , prPartition = KP.UnassignedPartition
      , prKey = Nothing
      , prValue = Just messageData
      , prHeaders = KP.headersFromList $ map (bimap (BC.pack . toString) (BC.pack . toString)) $ HM.toList attributes
      }


-- | Which consumer loop this is. 'KafkaDlqReplay' consumes a family of retry
-- topics under its own consumer group ('consumerGroupFor'). Failures there
-- republish to the DLQ tail with a bumped @monoscope-attempt-count@ header and
-- commit, so every message retries in a loop and none is ever dropped; a
-- growing DLQ with rising attempt counts is the signal for an engineer to
-- inspect and prune manually.
data KafkaRole = KafkaPrimary | KafkaDlqReplay


-- | A replay consumer's group is named by its label: in a shared group the broker would rebalance
-- one consumer's partitions onto another.
--
-- >>> map (uncurry $ consumerGroupFor "g") [(KafkaPrimary, "ingest"), (KafkaPrimary, "replay"), (KafkaDlqReplay, "dlq"), (KafkaDlqReplay, "replay_retry")]
-- ["g","g","g_dlq","g_replay_retry"]
consumerGroupFor :: Text -> KafkaRole -> Text -> Text
consumerGroupFor base role label = case role of
  KafkaPrimary -> base
  KafkaDlqReplay -> base <> "_" <> label


-- | Where a consumer's failed messages go: up the 'retryTiers' of @tierBase@, except those whose error
-- reason @quarantine@ gives a topic for, which stay there unread.
data DeadLetters = DeadLetters {tierBase :: Text, quarantine :: Text -> Maybe Text}


-- | Every failure is retried.
retried :: Text -> DeadLetters
retried tierBase = DeadLetters{tierBase, quarantine = const Nothing}


-- | Greedy split of an offset-ordered group into sub-chunks whose serialized
-- payloads sum to ~targetBytes. Always emits at least one element per chunk, so
-- a single over-target record becomes its own chunk (no infinite loop, no
-- dropped record). Strict byte accumulator — no thunk buildup over a large batch.
--
-- >>> map (toList . fmap fst) $ chunksByBytes 10 snd [('a',6),('b',5),('c',3),('d',20),('e',1)]
-- ["a","bc","d","e"]
-- >>> chunksByBytes 10 id ([] :: [Int])
-- []
chunksByBytes :: Int -> (a -> Int) -> [a] -> [NonEmpty a]
chunksByBytes target size = go [] 0
  where
    go acc _ [] = maybeToList (nonEmpty (reverse acc))
    go acc !n (x : xs)
      | n + size x > target, Just chunk <- nonEmpty (reverse acc) = chunk : go [x] (size x) xs
      | otherwise = go (x : acc) (n + size x) xs


-- | Divide the shared processing budget among the configured workers. Under
-- backlog, full chunks can run concurrently without multiplying decoded input
-- by the number of consumers. A larger indivisible record still runs alone.
--
-- >>> kafkaChunkTargetBytes 4
-- 16777216
-- >>> kafkaChunkTargetBytes 0
-- 67108864
kafkaChunkTargetBytes :: Int -> Int
kafkaChunkTargetBytes concurrency = max 1 (IngestBudget.ingestByteLimit `div` max 1 concurrency)


-- | Secondary count bound for tiny per-partition chunks. Byte admission is
-- controlled independently by the poller's high-water pause.
workQueueBound :: Natural
workQueueBound = 64


-- | Consecutive 1s committer ticks with zero commits and unchanged, non-zero
-- in-flight bytes before the consumer is declared wedged. 5 min is well past
-- any legitimate batch: a backlog-drain batch is slow but still moves
-- inflight_bytes as sub-chunks complete, so a value frozen to the byte for
-- this long means a worker is parked, not busy.
stallTicks :: Int
stallTicks = 300


data RetryRoute = RetryTier Text Int | Parking Text
  deriving stock (Eq, Show)


-- | Escalating retry tiers derived from the base DLQ topic. Tier 0 is the base
-- topic itself (first failures still land where ops already watch), then backoff
-- topics with growing min-delays (seconds). Ops must provision the -retry-*
-- and -parking topics. Attempts past the last tier are terminal: they go to the
-- parking topic and are never auto-replayed (DLQ stays a forensic archive).
retryTiers :: Text -> [(Text, Int)]
retryTiers base = [(base, 5), (base <> "-retry-60s", 60), (base <> "-retry-600s", 600)]


parkingTopicFor :: Text -> Text
parkingTopicFor base = base <> "-parking"


-- | Destination for a message that has now failed @attempt@ times (1-based): the matching
-- tier, or once the tiers are exhausted the parking topic.
--
-- >>> map (retryDestination (retryTiers "dlq") (parkingTopicFor "dlq")) [1, 2, 3, 4, 99]
-- [RetryTier "dlq" 5,RetryTier "dlq-retry-60s" 60,RetryTier "dlq-retry-600s" 600,Parking "dlq-parking",Parking "dlq-parking"]
retryDestination :: [(Text, Int)] -> Text -> Int -> RetryRoute
retryDestination tiers park attempt = maybe (Parking park) (uncurry RetryTier) (tiers !!? (attempt - 1))


-- | Per-partition commit progress for the decoupled committer. @base@ is the
-- next offset to commit (every offset below it is durable); @ahead@ holds
-- completed offsets ≥ @base@ not yet contiguous (a gap sits at @base@).
-- Self-pruning: offsets leave @ahead@ as @base@ walks over them, so one stalled
-- offset can't make the set grow without bound.
data PartProgress = PartProgress {base :: !Int64, ahead :: !(Set Int64)}
  deriving stock (Eq, Show)


type PartKey = (Text, K.PartitionId)


partitionAt :: (PartKey, Int64) -> K.TopicPartition
partitionAt ((t, p), o) = K.TopicPartition (K.TopicName t) p (K.PartitionOffset o)


-- | One unit of decoupled-consumer work: partition key, the header-bearing
-- record (carries DLQ ce-type/headers), the chunk's payloads, its offsets, and
-- its byte size (for the inflight/backpressure accounting).
data WorkItem = WorkItem
  { tpKey :: !PartKey
  , header :: !(K.ConsumerRecord (Maybe ByteString) (Maybe ByteString))
  , payloads :: !(NonEmpty (Text, ByteString))
  , offsets :: !(NonEmpty Int64)
  , bytes :: !Int
  }


-- | Record completed offsets, advancing @base@ across the now-contiguous run.
-- Offsets below @base@ (already committed — e.g. a redelivered duplicate) drop
-- out. Strict throughout (foldl' + Set): no thunk accretion over a long run.
--
-- >>> (completeOffsets [10,11,12] (PartProgress 10 mempty)).base
-- 13
-- >>> let p = completeOffsets [12,11] (PartProgress 10 mempty)
-- >>> (p.base, S.toList p.ahead)
-- (10,[11,12])
-- >>> (completeOffsets [10] p).base
-- 13
--
-- Already-committed (redelivered) offsets below base drop out; a permanent gap
-- pins base; and the pending set self-prunes as base walks over it:
--
-- >>> (completeOffsets [8,9,10] (PartProgress 10 mempty)).base
-- 11
-- >>> (foldr completeOffsets (PartProgress 10 mempty) [[10],[11],[12],[14],[15]]).base
-- 13
-- >>> S.null (completeOffsets [10,11,12] (PartProgress 10 mempty)).ahead
-- True
completeOffsets :: [Int64] -> PartProgress -> PartProgress
completeOffsets offs (PartProgress base0 ahead0) = advance base0 (foldl' ins ahead0 offs)
  where
    ins s o = if o >= base0 then S.insert o s else s
    advance b s = case S.minView s of
      Just (m, s') | m == b -> advance (b + 1) s'
      _ -> PartProgress b s


-- | Pure committer step: for each partition whose watermark advanced past the
-- last committed offset, emit a commit at the new base and carry it forward. The
-- committed map dedupes — an unchanged partition isn't re-committed each tick.
--
-- >>> let tr = Map.fromList [(("t", K.PartitionId 0), PartProgress 5 mempty), (("t", K.PartitionId 1), PartProgress 0 mempty)]
-- >>> [(t, o) | K.TopicPartition (K.TopicName t) _ (K.PartitionOffset o) <- fst (committableCommits tr mempty)]
-- [("t",5)]
committableCommits :: Map PartKey PartProgress -> Map PartKey Int64 -> ([K.TopicPartition], Map PartKey Int64)
committableCommits tracker committed = (map partitionAt advanced, Map.fromList advanced <> committed)
  where
    -- b > 0 skips untouched partitions (base starts at 0 = nothing completed yet);
    -- b > last-committed skips partitions whose watermark hasn't moved since.
    advanced = [(tp, b) | (tp, PartProgress b _) <- Map.toList tracker, b > 0, b > Map.findWithDefault (-1) tp committed]


kafkaService :: Log.Logger -> AuthContext -> TracerProvider -> KafkaRole -> Text -> DeadLetters -> [Text] -> Int -> ([(Text, ByteString)] -> HM.HashMap Text Text -> ATBackgroundCtx (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))) -> IO ()
kafkaService appLogger appCtx tp role label dlq kafkaTopics batchSize fn = checkpoint "kafkaService" do
  -- client.id: a human-readable label (which consumer this is) plus a short
  -- nonce to keep the two identical in-process ingest consumers distinct.
  -- This is the CLIENT-ID `rpk group describe` shows; the broker appends its
  -- own UUID to form the member.id.
  nonce <- T.take 6 . UUID.toText <$> UUID.nextRandom
  let clientId = "mono-" <> label <> "-" <> nonce
      consumerSub = K.topics (map K.TopicName kafkaTopics) <> K.offsetReset K.Earliest

  -- Single LogT context for the whole service; client_id (and other static
  -- consumer metadata) is attached via localData so every log entry below
  -- carries it without per-call duplication.
  runLogT "kafka-service" appLogger LogInfo
    $ LogBase.localData
      [ "client_id" AE..= clientId
      , "group_id" AE..= groupId
      ]
      do
        LogBase.logInfo "Starting Kafka consumer service" (AE.object ["topics" AE..= kafkaTopics, "brokers" AE..= appCtx.config.kafkaBrokers])
        -- KE.runKafkaConsumer owns connect/close and interprets the KafkaConsumer
        -- effect; the loop runs in ATBackgroundCtx extended with that effect so it
        -- can still call `fn` directly (via inject). A broker error surfaces as a
        -- Left from runErrorNoCallStack and is rethrown to the supervisor.
        liftIO
          $ either throwIO pure
          =<< runBackground appLogger appCtx tp (runErrorNoCallStack @K.KafkaError (runSharedKafkaProducer appCtx (KE.runKafkaConsumer (consumerProps appCtx.config clientId) consumerSub (watched clientId (decoupledLoop appCtx role batchSize clientId dlq fn)))))
  where
    groupId = consumerGroupFor appCtx.config.kafkaGroupId role label

    -- DLQ replay holds a partition back on purpose until its next record is due.
    watched clientId loop = case role of
      KafkaDlqReplay -> loop
      KafkaPrimary -> Ki.scoped \scope -> do
        Ki.fork_ scope $ watchPartitions 60_000_000 clientId \t p -> do
          consumer <- KEC.askConsumerHandle
          either throwIO (\w -> pure (w.woLowWatermark, w.woHighWatermark)) =<< KM.partitionWatermarkOffsets consumer (K.Timeout 5000) t p
        loop

    consumerProps :: EnvConfig -> Text -> K.ConsumerProperties
    consumerProps cfg clientId =
      K.brokersList (map K.BrokerAddress cfg.kafkaBrokers)
        <> K.groupId (K.ConsumerGroupId groupId)
        <> K.clientId (K.ClientId clientId)
        <> foldMap (uncurry K.extraProp) (kafkaSaslExtraProps cfg)
        -- Native fetch queues are outside the application byte budget and GHC heap.
        <> K.extraProp "statistics.interval.ms" "30000"
        <> K.setCallback (K.statsCallback (logKafkaFetchQueues appLogger clientId))
        <> K.extraProp "session.timeout.ms" "45000"
        <> K.extraProp "heartbeat.interval.ms" "3000"
        -- 30 min: backlog-drain batches can legitimately process for >5 min
        -- (each message holds many spans). Eviction mid-batch is what this
        -- guards against — dead-process detection is session.timeout.ms.
        -- 2026-07-06: 300s evictions + static membership orphaned the whole
        -- group twice (0 members, ingest down) until a process restart.
        <> K.extraProp "max.poll.interval.ms" "1800000"
        -- Let the broker coalesce a fetch up to 64 KiB (or 250ms, whichever first)
        -- before responding, instead of returning on the first 1 KiB available.
        -- Fatter fetches fill each poll batch → larger per-partition groups →
        -- fewer, bigger bulk INSERTs (amortizes the dominant per-batch DB
        -- round-trip cost). 250ms stays well under session/poll timeouts.
        <> K.extraProp "fetch.min.bytes" "65536"
        <> K.extraProp "fetch.wait.max.ms" "250"
        -- Fetch ceiling must match broker 120 MiB max.message.bytes, else an oversized-but-valid
        -- record (e.g. a header-restamped DLQ re-publish) wedges the partition with MSG_SIZE_TOO_LARGE.
        <> K.extraProp "max.partition.fetch.bytes" "125829120" -- 120 MiB (librdkafka default 1 MiB)
        <> K.extraProp "fetch.max.bytes" "125829120" -- 120 MiB total per fetch (default 50 MiB)
        <> K.extraProp "receive.message.max.bytes" "167772160" -- 160 MiB socket buffer (> fetch.max.bytes)
        -- Bound the NATIVE prefetch queue, which lives outside both the ingest
        -- byte budget and the GHC heap. The pause/resume backpressure below
        -- watches `inflightVar` (application bytes) and so cannot see it: on
        -- 2026-09-11 a consumer held 5.25 GB of fetch queue while inflight sat
        -- at 151 MB, well under the 256 MiB high-water mark — its container
        -- carried ~3.4 GiB more RSS than its peers.
        --
        -- Defaults do not hold it. `queued.min.messages` is 100000 PER
        -- topic+partition, which at the ~105 KiB records this topic carries is
        -- an intent to buffer gigabytes per partition, and the byte cap
        -- (`queued.max.messages.kbytes`, 64 MB) is documented as "may be
        -- overshot by fetch.message.max.bytes" — for which
        -- `max.partition.fetch.bytes` above is an alias, i.e. 120 MiB of
        -- overshoot per partition. Both knobs are therefore set explicitly
        -- rather than inherited.
        --
        -- The three ceilings above are deliberately NOT lowered: fbf0e2fef
        -- (#442) raised them after an observed MSG_SIZE_TOO_LARGE re-seek wedge
        -- on an oversized-but-valid DLQ re-publish, so shrinking them to bound
        -- memory would trade this failure for that one.
        <> K.extraProp "queued.max.messages.kbytes" "131072" -- 128 MiB
        <> K.extraProp "queued.min.messages" "10000" -- default 100000, per partition
        <> K.extraProp "partition.assignment.strategy" "cooperative-sticky"
        -- NO group.instance.id (static membership): a fenced/evicted static
        -- member never rejoins in-process — the group sat at 0 members while
        -- the supervised thread looked alive. Dynamic members just rejoin.
        <> K.logLevel K.KafkaLogInfo


-- | Aggregate only queue sizes, without logging topic names or broker metadata.
-- A malformed sample is reported separately instead of being mistaken for zero.
logKafkaFetchQueues :: Logger -> Text -> ByteString -> IO ()
logKafkaFetchQueues logger clientId raw = runLogT "kafka-service" logger LogInfo
  $ case parseKafkaFetchQueues raw of
    Left _ -> LogBase.logAttention "kafka.consumer.native_metrics_invalid" (AE.object ["client_id" AE..= clientId])
    Right (sampleTime, queueBytes, queueMessages, partitions) ->
      LogBase.logInfo "kafka.consumer.native_metrics"
        $ AE.object
          [ "client_id" AE..= clientId
          , "sample_time" AE..= sampleTime
          , "fetch_queue_bytes" AE..= queueBytes
          , "fetch_queue_messages" AE..= queueMessages
          , "partitions" AE..= partitions
          ]


-- | Decode a native sample into timestamp, byte count, message count, and partition count.
--
-- >>> parseKafkaFetchQueues "{\"time\":42,\"topics\":{\"first\":{\"partitions\":{\"0\":{\"fetchq_size\":1048576,\"fetchq_cnt\":2},\"1\":{\"fetchq_size\":7,\"fetchq_cnt\":1}}},\"second\":{\"partitions\":{\"3\":{\"fetchq_size\":9,\"fetchq_cnt\":4}}}},\"brokers\":{\"private-host\":{}}}"
-- Right (42,1048592,7,3)
-- >>> parseKafkaFetchQueues "{\"time\":43,\"topics\":{}}"
-- Right (43,0,0,0)
-- >>> all (isLeft . parseKafkaFetchQueues) ["not json", "{\"time\":42}", "{\"time\":42,\"topics\":{\"t\":{\"partitions\":{\"0\":{\"fetchq_size\":7}}}}}", "{\"time\":42,\"topics\":{\"t\":{\"partitions\":{\"0\":{\"fetchq_size\":-1,\"fetchq_cnt\":2}}}}}"]
-- True
parseKafkaFetchQueues :: ByteString -> Either String (Int64, Natural, Natural, Int)
parseKafkaFetchQueues raw = do
  (sampleTime, queues) <- AE.eitherDecodeStrict' raw >>= AET.parseEither parseFetchQueues
  pure (sampleTime, sum (fst <$> queues), sum (snd <$> queues), length queues)
  where
    parseFetchQueues :: AE.Value -> AET.Parser (Int64, [(Natural, Natural)])
    parseFetchQueues = AE.withObject "Kafka statistics" \obj -> do
      sampleTime <- obj AE..: "time"
      topics <- obj AE..: "topics"
      queues <- forM (AKM.elems topics) $ AE.withObject "Kafka topic statistics" \topic -> do
        partitions <- topic AE..: "partitions"
        forM (AKM.elems partitions) $ AE.withObject "Kafka partition statistics" \partition ->
          (,) <$> partition AE..: "fetchq_size" <*> partition AE..: "fetchq_cnt"
      pure (sampleTime, concat queues)


-- | The consumer loop's effect stack: ATBackgroundCtx plus the kafka-effectful
-- KafkaConsumer effect (poll/commit/pause/resume/assignment) and the Error
-- channel its interpreter throws into. Production runs it under
-- 'KE.runKafkaConsumer'; tests swap in an in-memory interpreter (the whole point
-- of going through the effect).
type ConsumerEff = Eff (KE.KafkaConsumer ': KE.KafkaProducer ': Error K.KafkaError ': ATBackgroundEffects)


-- | Stop fetching when either count or bytes reach their limit. A count-only
-- bulk poll can materialize hundreds of MiB before the poller's backpressure
-- check gets another turn. One record may cross the byte limit; it must remain
-- in this batch because polling already advanced its partition position.
pollKafkaBatch :: Int -> ConsumerEff [Either K.KafkaError (K.ConsumerRecord (Maybe ByteString) (Maybe ByteString))]
pollKafkaBatch batchSize = go (max 1 batchSize) 0 [] (K.Timeout 100)
  where
    go !remaining !bytes acc pollTimeout
      | remaining == 0 || bytes >= IngestBudget.ingestByteLimit = pure (reverse acc)
      | otherwise = do
          result <- tryError @K.KafkaError $ KE.pollMessage pollTimeout
          case result of
            Right Nothing -> pure (reverse acc)
            Left (_, err) -> go (remaining - 1) bytes (Left err : acc) (K.Timeout 0)
            Right (Just record) -> go (remaining - 1) (bytes + consumerRecordBytes record) (Right record : acc) (K.Timeout 0)


consumerRecordBytes :: K.ConsumerRecord (Maybe ByteString) (Maybe ByteString) -> Int
consumerRecordBytes record =
  maybe 0 BC.length record.crValue
    + maybe 0 BC.length record.crKey
    + sum [BC.length key + BC.length value | (key, value) <- K.headersToList record.crHeaders]


-- | Backpressure hysteresis on in-flight application bytes: pause at four ingest budgets, resume
-- at one; 'Nothing' keeps the current state.
--
-- >>> import Pkg.IngestBudget qualified as IngestBudget
-- >>> let mb n = n * IngestBudget.ingestByteLimit
-- >>> map (uncurry pauseStep) [(mb 4, False), (mb 2, True), (mb 1, True), (mb 4, True)]
-- [Just True,Nothing,Just False,Nothing]
pauseStep :: Int -> Bool -> Maybe Bool
pauseStep inflight paused
  | not paused && inflight >= 4 * IngestBudget.ingestByteLimit = Just True
  | paused && inflight <= IngestBudget.ingestByteLimit = Just False
  | otherwise = Nothing


-- | One committer tick of the wedge detector over (last in-flight bytes, consecutive stalled
-- ticks). A worker parked in an uninterruptible libpq call (2026-07-04, twice on 2026-09-11)
-- commits nothing while in-flight bytes stay frozen and starves the other consumer's
-- 'IngestBudget' share; nothing paged, so the loop alerts once this reaches 'stallTicks'.
--
-- >>> scanl (\s i -> stallStep False i s) (0, 0) [7, 7, 7, 8, 0, 0]
-- [(0,0),(7,0),(7,1),(7,2),(8,0),(0,0),(0,0)]
-- >>> stallStep True 7 (7, 5)
-- (7,0)
stallStep :: Bool -> Int -> (Int, Int) -> (Int, Int)
stallStep committed inflight (prev, n) = (inflight, if not committed && inflight > 0 && inflight == prev then n + 1 else 0)


-- | A held partition: its (position, committed offset), the records waiting past them, and for how
-- many samples in a row records waited while neither moved.
data PartitionWatch = PartitionWatch {progress :: (Maybe Int64, Maybe Int64), lag :: Int64, silentFor :: Int}
  deriving stock (Eq, Show)


-- | One sample, given the partition's (lowest, end) offsets on the broker. Records that expired unread are not waiting.
--
-- >>> let run = map (\w -> (w.lag, w.silentFor)) . drop 1 . scanl (\w (at, ends) -> watchStep at ends (Just w)) (PartitionWatch (Nothing, Nothing) 0 0)
-- >>> run [((Just 5, Just 5), (0, 5)), ((Just 5, Just 5), (0, 9)), ((Just 5, Just 5), (0, 9)), ((Just 9, Just 5), (0, 12)), ((Just 9, Just 9), (0, 12))]
-- [(0,0),(4,1),(4,2),(3,0),(3,0)]
-- >>> run [((Nothing, Just 3), (9, 9)), ((Nothing, Just 3), (9, 9)), ((Nothing, Nothing), (2, 9)), ((Nothing, Nothing), (2, 9))]
-- [(0,0),(0,0),(7,0),(7,1)]
watchStep :: (Maybe Int64, Maybe Int64) -> (Int64, Int64) -> Maybe PartitionWatch -> PartitionWatch
watchStep progress@(position, committed) (low, end) prev = PartitionWatch{progress, lag, silentFor}
  where
    lag = max 0 $ end - max low (fromMaybe low (position <|> committed))
    silentFor = maybe 0 (\w -> if lag > 0 && w.progress == progress then w.silentFor + 1 else 0) prev


-- | Every @interval@ microseconds, log where each held partition stands, and alert on one whose records
-- wait while it does not move. 'stallStep' cannot see that: a silent partition puts nothing in flight. The
-- end offset is asked of the broker, since librdkafka's statistics only learn it from the fetches a silent partition stopped making.
watchPartitions :: Int -> Text -> (K.TopicName -> K.PartitionId -> ConsumerEff (K.Offset, K.Offset)) -> ConsumerEff Void
watchPartitions interval clientId bounds = flip fix (0, mempty) \next (failures, seen) -> do
  threadDelay interval
  let failed :: Show e => e -> ConsumerEff (Int, Map PartKey PartitionWatch)
      failed e = (failures + 1, seen) <$ lookupFailed (failures + 1) (show e)
  -- A failed sample must not end the consumer it watches. 'handleAny' misses the Error effect, which throws asynchronously.
  next =<< handleAny failed (either (failed . snd) (pure . (0,)) =<< tryError @K.KafkaError (sample seen))
  where
    -- The monitor pages on partition_watch_failed, so a lone failure, as a shutdown causes, goes by another name.
    lookupFailed :: Int -> Text -> ConsumerEff ()
    lookupFailed n e = (if n `mod` failedSamples == 0 then LogBase.logAttention "kafka.consumer.partition_watch_failed" else logWarn "kafka.consumer.partition_watch_retry") $ AE.object ["client_id" AE..= clientId, "error" AE..= e, "failed_samples" AE..= n]
    offsetsOf tps = Map.fromList [((t.unTopicName, p), o) | K.TopicPartition t p (K.PartitionOffset o) <- tps]
    sample :: Map PartKey PartitionWatch -> ConsumerEff (Map PartKey PartitionWatch)
    sample seen = do
      held <- KE.assignment <&> \m -> [(t, p) | (t, ps) <- Map.toList m, p <- ps]
      if null held
        then pure mempty
        else do
          positions <- offsetsOf <$> KE.position held
          committed <- offsetsOf <$> KE.committed (K.Timeout 5000) held
          Map.fromList <$> forM held \(t, p) -> do
            (K.Offset low, K.Offset end) <- bounds t p
            let key = (t.unTopicName, p)
                w = watchStep (Map.lookup key positions, Map.lookup key committed) (low, end) (Map.lookup key seen)
                fields = AE.object ["client_id" AE..= clientId, "topic" AE..= t.unTopicName, "partition" AE..= p.unPartitionId, "position" AE..= fst w.progress, "committed" AE..= snd w.progress, "end" AE..= end, "lag" AE..= w.lag, "silent_samples" AE..= w.silentFor]
            LogBase.logInfo "kafka.consumer.partition" fields
            -- Repeats while it lasts.
            when (w.silentFor >= silentSamples && w.silentFor `mod` silentSamples == 0) $ LogBase.logAttention "kafka.consumer.partition_silent" fields
            pure (key, w)


-- | Samples a partition may sit still with records waiting: five minutes at production's one a minute.
silentSamples :: Int
silentSamples = 5


-- | Lookups that must fail in a row before silent partitions count as unseen: three minutes at production's one a minute.
failedSamples :: Int
failedSamples = 3


-- | The Kafka consumer loop (primary ingest + DLQ replay) over 'KE.KafkaConsumer'. Ki threads
-- share one effect env: workers drain a bounded queue of sub-chunks; the poll thread never
-- blocks on the DB and pauses partitions while in-flight bytes are high so processing can't
-- stall heartbeats into a rebalance; a 1s committer commits each partition's contiguous
-- completed prefix. Decisions are pure ('subChunksFor', 'completeOffsets',
-- 'committableCommits', 'pauseStep', 'stallStep'); only poll/commit/seek/pause touch Kafka.
decoupledLoop
  :: AuthContext
  -> KafkaRole
  -> Int
  -> Text
  -> DeadLetters
  -> ([(Text, ByteString)] -> HM.HashMap Text Text -> ATBackgroundCtx (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg])))
  -> ConsumerEff ()
decoupledLoop appCtx role batchSize clientId dlq fn = do
  workQ <- newTBQueueIO workQueueBound
  trackerVar <- newTVarIO (Map.empty :: Map PartKey PartProgress)
  inflightVar <- newTVarIO (0 :: Int)
  -- Lowest offset per partition a worker couldn't ack (transient failure). The poll position
  -- has already passed it and librdkafka never redelivers uncommitted offsets in-session, so
  -- the base would pin forever (the 2026-06-25 DLQ commit-starvation wedge): the poll thread
  -- seeks back here and re-seeds the tracker. Backward only, so the worst case is redelivery.
  reseekVar <- newTVarIO (Map.empty :: Map PartKey Int64)
  let assigned = KE.assignment <&> \m -> [(t, p) | (t, ps) <- Map.toList m, p <- ps]
      worker = forever do
        w <- atomically (readTBQueue workQ)
        IngestBudget.withIngestBytes appCtx.ingestBudget (fromIntegral w.bytes) do
          let topic = fst w.tpKey
              attrs = attrsFor topic w.header
              payloads = toList w.payloads
          result <-
            tryAny
              $ inject
              $ runBatchSpan
                "kafka.process_batch"
                Kafka
                topic
                (length payloads)
                attrs
                [("messaging.client.id", OA.toAttribute clientId)]
                (fn payloads attrs)
          completion <- routeBatchOutcome dlq "kafka-service" topic payloads attrs result
          let acknowledged = S.fromList completion.ackIds
          atomically do
            -- A partial acknowledgement holds the whole chunk for replay.
            if any ((`S.notMember` acknowledged) . fst) payloads
              then modifyTVar' reseekVar (Map.insertWith min w.tpKey (minimum1 w.offsets))
              else modifyTVar' trackerVar (Map.adjust (completeOffsets (toList w.offsets)) w.tpKey)
            modifyTVar' inflightVar (subtract w.bytes)
      committer = flip fix (mempty, (0, 0)) \next (committed, stall) -> do
        threadDelay 1_000_000
        -- Prune revoked partitions so state can't grow over the consumer's lifetime, but not
        -- while the assignment reads empty mid-rebalance (that would wipe live work).
        live <- assigned <&> \asg -> S.fromList [(t.unTopicName, p) | (t, p) <- asg]
        let prune :: Map PartKey a -> Map PartKey a
            prune = if S.null live then id else (`Map.restrictKeys` live)
        (commits, committed', tracked, inflight) <- atomically do
          (cs, c') <- (`committableCommits` committed) <$> readTVar trackerVar
          modifyTVar' trackerVar prune
          modifyTVar' reseekVar prune
          (cs,prune c',,) . Map.size <$> readTVar trackerVar <*> readTVar inflightVar
        -- Flush before commit: DLQ/replay publishes are async, so drain the producer before
        -- committing their source offsets, or a SIGKILL between enqueue and delivery loses the
        -- poison copy. Instant when the buffer is empty; under broker trouble it stalls commits,
        -- never processing. Commits are async too, so `committed` is optimistic: a lost commit
        -- means redelivery (idempotent downstream), never loss.
        unless (null commits) do
          KE.flushProducer
          KE.commitPartitionsOffsets K.OffsetCommitAsync commits
        let stall'@(_, stalledFor) = stallStep (not (null commits)) inflight stall
        unless (null commits && inflight == 0)
          $ LogBase.logInfo "kafka.consumer.metrics"
          $ AE.object ["client_id" AE..= clientId, "committed_partitions" AE..= length commits, "tracked_partitions" AE..= tracked, "inflight_bytes" AE..= inflight]
        -- Re-warn every period so a persisting wedge keeps paging.
        when (stalledFor >= stallTicks && stalledFor `mod` stallTicks == 0)
          $ LogBase.logAttention "kafka.consumer.stalled"
          $ AE.object ["client_id" AE..= clientId, "stalled_seconds" AE..= stalledFor, "inflight_bytes" AE..= inflight, "tracked_partitions" AE..= tracked]
        next (committed', stall')
      pollOnce paused = do
        reseeks <- atomically $ swapTVar reseekVar Map.empty
        unless (Map.null reseeks) do
          KE.seekPartitions (map partitionAt (Map.toList reseeks)) (K.Timeout 5000)
          atomically $ modifyTVar' trackerVar \tk -> Map.map (`PartProgress` mempty) reseeks <> tk -- left-biased: reseek bases override
          LogBase.logInfo "kafka.consumer.reseek" $ AE.object ["client_id" AE..= clientId, "partitions" AE..= Map.size reseeks]
        paused' <-
          readTVarIO inflightVar <&> (`pauseStep` paused) >>= \case
            Nothing -> pure paused
            Just p -> p <$ (assigned >>= \ps -> unless (null ps) ((if p then KE.pausePartitions else KE.resumePartitions) ps))
        -- Heartbeats/rebalances run on kafka-client's callback thread, so they continue while paused.
        batch <- if paused' then threadDelay 100_000 $> [] else pollKafkaBatch batchSize
        let (pollErrs, rs) = partitionEithers batch
        unless (null pollErrs) $ LogBase.logAttention "Kafka poll returned errors" (AE.object ["error_count" AE..= length pollErrs, "errors" AE..= map show pollErrs])
        nowEpoch <- floor . utcTimeToPOSIXSeconds <$> Time.currentTime
        let byTP = Map.fromListWith (<>) [((r.crTopic.unTopicName, r.crPartition), r :| []) | r <- rs]
            -- A chunk decodes under one ce-type.
            dlqGroupKey r = ceTypeFor dlq.tierBase r.crTopic.unTopicName (consumerRecordHeadersToHashMap r)
            subChunks = subChunksFor (kafkaChunkTargetBytes appCtx.config.kafkaGroupConcurrency) role dlqGroupKey nowEpoch byTP
        for_ subChunks \work ->
          atomically do
            -- Keep a tracked partition's watermark; seed a fresh (or pruned-after-rebalance) one at this chunk.
            modifyTVar' trackerVar (Map.insertWith (const id) work.tpKey (PartProgress (minimum1 work.offsets) mempty))
            modifyTVar' inflightVar (+ work.bytes)
            writeTBQueue workQ work
        case role of
          KafkaPrimary -> pass
          KafkaDlqReplay -> do
            -- Seek back to each partition's first not-yet-due record (see 'notDueHold').
            let holds = [partitionAt (tp, o) | (tp, recs) <- Map.toList byTP, Just o <- [notDueHold nowEpoch recs]]
            unless (null holds) $ KE.seekPartitions holds (K.Timeout 5000)
            -- Records present but none due: back off instead of re-polling at 10Hz.
            when (null subChunks && not (null rs)) (threadDelay 5_000_000)
        pure paused'
  Ki.scoped \scope -> do
    replicateM_ (max 1 appCtx.config.kafkaGroupConcurrency) (Ki.fork_ scope worker)
    Ki.fork_ scope committer
    fix (\loop paused -> pollOnce paused >>= loop) False
  where
    attrsFor :: Text -> K.ConsumerRecord (Maybe ByteString) (Maybe ByteString) -> HM.HashMap Text Text
    attrsFor topic r =
      let h = HM.insertWith (\_ old -> old) "original-topic" topic (consumerRecordHeadersToHashMap r)
       in HM.insert "ce-type" (ceTypeFor dlq.tierBase topic h) h

    consumerRecordHeadersToHashMap :: K.ConsumerRecord (Maybe ByteString) (Maybe ByteString) -> HashMap Text Text
    consumerRecordHeadersToHashMap record = HM.fromList $ map (bimap decodeUtf8 decodeUtf8) (K.headersToList record.crHeaders)


-- | Resolve a chunk's ce-type. DLQ, retry-tier and parking messages carry
-- ce-type in headers (PubSub path) or derive it from original-topic (Kafka
-- path) — hence the prefix match: the old @== deadLetterTopic@ guard sent
-- retry-tier topics to 'topicToCeType', which blanked the header on the first
-- tier hop and turned every once-failed message into permanent
-- \"unsupported ce-type\" poison (the 2026-07-06 100k-message parking lot).
-- An empty header value counts as missing for the same reason: those blanked
-- headers must fall back to original-topic on re-drive.
--
-- >>> ceTypeFor "dlq" "otlp_spans" mempty
-- "org.opentelemetry.otlp.traces.v1"
-- >>> ceTypeFor "dlq" "dlq" (HM.fromList [("ce-type", "org.opentelemetry.otlp.logs.v1")])
-- "org.opentelemetry.otlp.logs.v1"
-- >>> ceTypeFor "dlq" "dlq-retry-60s" (HM.fromList [("original-topic", "otlp_logs")])
-- "org.opentelemetry.otlp.logs.v1"
-- >>> ceTypeFor "dlq" "dlq" (HM.fromList [("ce-type", ""), ("original-topic", "otlp_spans")])
-- "org.opentelemetry.otlp.traces.v1"
ceTypeFor :: Text -> Text -> HM.HashMap Text Text -> Text
ceTypeFor deadLetterTopic topic headers
  | deadLetterTopic `T.isPrefixOf` topic = fromMaybe (maybe "" topicToCeType (HM.lookup "original-topic" headers)) (mfilter (not . T.null) (HM.lookup "ce-type" headers))
  | otherwise = topicToCeType topic


-- | A retry-tier message is due once now ≥ its stamped due epoch. Missing /
-- unparseable header ⇒ due (process rather than strand it).
isDue :: Int -> K.ConsumerRecord (Maybe ByteString) (Maybe ByteString) -> Bool
isDue now r = maybe True (now >=) (readMaybe . BC.unpack =<< lookup "monoscope-next-due-at" (K.headersToList r.crHeaders))


-- | Offset of a partition's first not-yet-due record (offset order). The poll
-- thread must seek back to it: librdkafka never redelivers uncommitted offsets
-- in-session, so once the poll position passes a skipped record it is stranded
-- until a rebalance — and a later due chunk seeds the commit base past it,
-- making the skip durable on commit. That silent commit-over lost ~1.9M DLQ
-- messages during the 2026-07-09 TF outage (fresh tier publishes are polled
-- within seconds while their due-at is +5s/+60s/+600s, so under sustained
-- failure nearly every record was skipped, then committed-over).
--
-- >>> let r off due = K.ConsumerRecord (K.TopicName "dlq") (K.PartitionId 0) (K.Offset off) K.NoTimestamp (K.headersFromList [("monoscope-next-due-at", BC.pack (show (due::Int)))]) Nothing (Just "x") :: K.ConsumerRecord (Maybe ByteString) (Maybe ByteString)
-- >>> notDueHold 10 (r 0 5 :| [r 1 9, r 2 99])
-- Just 2
-- >>> notDueHold 10 (r 0 5 :| [r 1 9])
-- Nothing
notDueHold :: Int -> NonEmpty (K.ConsumerRecord (Maybe ByteString) (Maybe ByteString)) -> Maybe Int64
notDueHold nowEpoch recs = K.unOffset . (.crOffset) <$> find (not . isDue nowEpoch) (sortOn (.crOffset) (toList recs))


topicToCeType :: Text -> Text
topicToCeType = \case
  "otlp_spans" -> "org.opentelemetry.otlp.traces.v1"
  "otlp_logs" -> "org.opentelemetry.otlp.logs.v1"
  "otlp_metrics" -> "org.opentelemetry.otlp.metrics.v1"
  _ -> ""


-- | Turn one poll's records into work items (tpKey, header-record, payloads,
-- offsets, bytes). Primary: byte-sized chunks per partition under the
-- partition-head's headers. DLQ replay: one chunk per *due* record under its own
-- headers — retry tiers interleave source topics with different ce-types, and
-- offset = failure-time = due-time order, so due records are a prefix;
-- the poll thread seeks back to the first not-yet-due offset ('notDueHold')
-- so those records are re-fetched once due (duplicates over loss).
--
-- DLQ replay byte-chunks the offset-ordered due prefix too, but grouped by
-- ce-type first: 'processList' decodes a whole chunk under one ce-type, and
-- retry tiers interleave source topics, so each chunk must be single-ce-type.
-- The watermark tracks offsets individually, so grouping non-contiguous offsets
-- is safe (a chunk's offsets just complete together). At now=10, due=5/9 fire
-- and batch into one chunk, due=99 holds:
--
-- >>> let r off due = K.ConsumerRecord (K.TopicName "dlq") (K.PartitionId 0) (K.Offset off) K.NoTimestamp (K.headersFromList [("monoscope-next-due-at", BC.pack (show (due::Int)))]) Nothing (Just "x") :: K.ConsumerRecord (Maybe ByteString) (Maybe ByteString)
-- >>> let m = Map.fromList [(("dlq", K.PartitionId 0), r 0 5 :| [r 1 9, r 2 99])]
-- >>> [toList w.offsets | w <- subChunksFor (kafkaChunkTargetBytes 4) KafkaDlqReplay (const "x") 10 m]
-- [[0,1]]
subChunksFor
  :: Ord k
  => Int
  -> KafkaRole
  -> (K.ConsumerRecord (Maybe ByteString) (Maybe ByteString) -> k)
  -> Int
  -> Map PartKey (NonEmpty (K.ConsumerRecord (Maybe ByteString) (Maybe ByteString)))
  -> [WorkItem]
subChunksFor chunkTarget role dlqGroupKey nowEpoch byTP =
  [ WorkItem tpKey hdr (message <$> chunk) (K.unOffset . (.crOffset) <$> chunk) (sum (consumerRecordBytes <$> chunk))
  | (tpKey, recs) <- Map.toList byTP
  , let sorted = sortOn (.crOffset) (toList recs)
  , grp <- case role of
      KafkaPrimary -> [sorted]
      KafkaDlqReplay -> sortOn (.crOffset) <$> Map.elems (Map.fromListWith (<>) [(dlqGroupKey r, [r]) | r <- takeWhile (isDue nowEpoch) sorted])
  , chunk <- chunksByBytes chunkTarget consumerRecordBytes grp
  , -- DLQ chunks are per-ce-type slices of interleaved source topics, so they carry their own head's headers
  let hdr = case role of
        KafkaPrimary -> head recs
        KafkaDlqReplay -> head chunk
  ]
  where
    -- The pipeline returns per-message acknowledgements, not topic names.
    message record =
      let K.PartitionId partition = record.crPartition
          ackId = T.intercalate ":" [record.crTopic.unTopicName, show partition, show (K.unOffset record.crOffset)]
       in (ackId, fromMaybe "" record.crValue)


-- | A DB write is ready; an enqueued DLQ copy still needs delivery before its source can
-- be acknowledged.
data BatchAcks = AckReady {ackIds :: [Text]} | AckBuffered {ackIds :: [Text]}


-- | Publish failed messages to the dead-letter queue. Their source
-- acknowledgements still depend on Kafka delivery.
--
-- The Kafka committer flushes before advancing source offsets. Pub/Sub resolves
-- buffered acknowledgements with a flush before sending its source acknowledgement.
--
-- Partial-failure semantics: if N-1 messages publish and the last fails, this
-- throws and the caller holds the whole batch's offsets. On the next
-- poll librdkafka redelivers all N messages and the N-1 already-DLQ'd ones
-- get DLQ'd again, duplicating in DLQ. The trade — duplicate DLQ entries
-- vs. losing poison data — favors duplicates: DLQ is rare and replay tooling
-- can dedupe by 'original-ack-id'.
publishToDeadLetterQueue :: (KE.KafkaProducer :> es, Time.Time :> es) => DeadLetters -> [Telemetry.PoisonMsg] -> HM.HashMap Text Text -> Eff es ()
publishToDeadLetterQueue dlq messages attributes = do
  let tiers = retryTiers dlq.tierBase
      park = parkingTopicFor dlq.tierBase
  currentTime <- Time.currentTime
  let nowEpoch = floor (utcTimeToPOSIXSeconds currentTime) :: Int
  -- Throws K.KafkaError on the first enqueue failure (via the producer
  -- interpreter); the caller catches it and refuses to advance offsets.
  forM_ messages \(origTopicOrAckId, msgData, errorReason) -> do
    -- dlqHeaders bumps monoscope-attempt-count; route by the *new* count to the
    -- matching retry tier (or parking once exhausted) and stamp the per-message
    -- due time so the replay consumer enforces the tier's backoff.
    let baseAttrs = dlqHeaders errorReason (toText $ show currentTime) origTopicOrAckId attributes
        attempt = fromMaybe 1 (readMaybe . toString =<< HM.lookup "monoscope-attempt-count" baseAttrs)
        -- Raw message bytes verbatim — NEVER JSON-encoded, which would
        -- JSON-string-encode the binary protobuf into an undecodable, re-escaping blob.
        publish t = publishRawToKafka t msgData
    case (dlq.quarantine errorReason, retryDestination tiers park attempt) of
      (Just t, _) -> publish t baseAttrs
      (Nothing, RetryTier t delay) -> publish t (HM.insert "monoscope-next-due-at" (show (nowEpoch + delay)) baseAttrs)
      (Nothing, Parking t) -> publish t baseAttrs
  where
    -- \| Headers stamped on every DLQ publish. Left-biased '<>' keeps first-failure
    -- forensics (original-topic, original-ack-id, failed-at) intact across
    -- DLQ-replay requeues, while attempt-count, error-reason and last-failed-at
    -- refresh on every pass — an engineer inspecting a growing DLQ sees how often
    -- and why each message keeps failing.
    --
    -- >>> let requeued = dlqHeaders "tf down" "t1" "otlp_logs" mempty
    -- >>> let again = dlqHeaders "pg down" "t2" "monoscope-dlq" requeued
    -- >>> (HM.lookup "monoscope-attempt-count" again, HM.lookup "error-reason" again, HM.lookup "last-failed-at" again)
    -- (Just "2",Just "pg down",Just "t2")
    -- >>> (HM.lookup "original-topic" again, HM.lookup "failed-at" again)
    -- (Just "otlp_logs",Just "t1")
    dlqHeaders :: Text -> Text -> Text -> HM.HashMap Text Text -> HM.HashMap Text Text
    dlqHeaders reason failedAt origTopicOrAckId priorHeaders =
      HM.fromList
        [ ("monoscope-attempt-count", show (1 + fromMaybe 0 (readMaybe . toString =<< HM.lookup "monoscope-attempt-count" priorHeaders) :: Int))
        , ("error-reason", reason)
        , ("last-failed-at", failedAt)
        ]
        <> priorHeaders
        <> HM.fromList
          [ ("original-topic", origTopicOrAckId)
          , ("original-ack-id", origTopicOrAckId)
          , ("failed-at", failedAt)
          ]


-- | Source acknowledgements selected by the Pub/Sub batch path.
pubsubBatchAcks
  :: (Error K.KafkaError :> es, KE.KafkaProducer :> es, Log :> es, Time.Time :> es)
  => DeadLetters
  -> Text
  -> [(Text, ByteString)]
  -> HM.HashMap Text Text
  -> Either SomeException (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))
  -> Eff es [Text]
pubsubBatchAcks dlq topic messages attrs outcome =
  routeBatchOutcome dlq "pubsub-service" topic messages attrs outcome >>= \case
    AckReady ids -> pure ids
    AckBuffered ids -> ids <$ KE.flushProducer


-- | Decide which source-topic acks to commit given a batch's outcome.
-- An empty ready result holds all source records for redelivery.
--
-- Semantics:
--   * Right (writeAcks, []) — happy path; commit writeAcks.
--   * Right (writeAcks, poison) — DLQ poison first; commit writeAcks ++ poisonAckIds
--     only if DLQ accepted. On DLQ failure, commit nothing → broker redelivers.
--   * Left WriteFailure — bounded retries exhausted inside retryHasqlWrite.
--     DLQ the whole batch with side-tracking headers; commit only if DLQ accepted.
--   * Left SomeException (non-write) — Hasql-transient: no commit, broker redelivers.
--     Otherwise: DLQ the whole batch as opaque poison; commit only if DLQ accepted.
routeBatchOutcome
  :: (Error K.KafkaError :> es, KE.KafkaProducer :> es, Log :> es, Time.Time :> es)
  => DeadLetters
  -> Text
  -- ^ service name for log context ("pubsub-service" / "kafka-service")
  -> Text
  -- ^ topic for log context
  -> [(Text, ByteString)]
  -- ^ original validMsgs (used when we have to DLQ the whole batch)
  -> HM.HashMap Text Text
  -- ^ base attrs (ce-type etc.)
  -> Either SomeException (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))
  -> Eff es BatchAcks
routeBatchOutcome dlq svc topic validMsgs attrs = \case
  Right (Right (writeAcks, [])) -> pure $ AckReady writeAcks
  Right (Right (writeAcks, poison)) -> do
    let firstReason = maybe "" (\(_, _, r) -> r) (listToMaybe poison)
    LogBase.logAttention "routeBatchOutcome: poison messages → DLQ"
      $ AE.object ["service" AE..= svc, "topic" AE..= topic, "poison_count" AE..= length poison, "write_acks" AE..= length writeAcks]
    dlqThen poison (attrs <> one ("monoscope-poison-reason", firstReason)) (writeAcks <> [ackId | (ackId, _, _) <- poison])
  Right (Left wf) -> do
    let summary = Telemetry.writeFailureSummary wf
    LogBase.logAttention "routeBatchOutcome: write failure → DLQ"
      $ AE.object ["service" AE..= svc, "topic" AE..= topic, "write_failure" AE..= summary, "message_count" AE..= length validMsgs]
    dlqThen (withReason summary validMsgs) (attrs <> Telemetry.writeFailureDlqHeaders wf) (map fst validMsgs)
  Left e -> do
    let errText = toText (show e)
    LogBase.logAttention "routeBatchOutcome: non-write exception"
      $ AE.object ["service" AE..= svc, "topic" AE..= topic, "error" AE..= errText, "message_count" AE..= length validMsgs]
    if Hasql.isTransientException e
      then pure $ AckReady []
      else dlqThen (withReason errText validMsgs) attrs (map fst validMsgs)
  where
    -- DLQ publish throws KafkaError on enqueue failure; on failure commit nothing
    -- → broker redelivers (writes repeated on retry; need idempotency downstream).
    dlqThen msgs dlqAttrs acks =
      tryError @K.KafkaError (publishToDeadLetterQueue dlq msgs dlqAttrs) <&> either (const $ AckReady []) (const $ AckBuffered acks)
    withReason reason = map \(ackId, raw) -> (ackId, raw, reason)
