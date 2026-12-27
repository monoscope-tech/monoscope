module Pages.Replay (SessionMeta (..), sessionMetadata, replayPostH, ReplayPost (..), processReplayEvents, replayDeadLetters, replaySessionGetH, fetchReplaySession, ReplaySessionResp (..), RawJson (..), compressAndMergeReplaySessions, mergeReplaySession, expireOldReplayData, replayObjectPrefix, migratedReplayKey, concatRawJsonArrays, sessionFileKeys, splitReplayPayload, ReplayPayload (..), firstEventTimestampRaw, claimMergeLease, releaseMergeLease, ReplayManifest (..), ReplaySegment (..), replaySessionManifestGetH, replaySessionShardGetH, buildReplayManifest, fetchReplayShard, projectMinioConn) where

import BackgroundJobs.Types qualified as Jobs
import Codec.Compression.GZip qualified as GZip
import Conduit (runConduit)
import Control.Exception (throwIO, try)
import Data.Aeson qualified as AE
import Data.Aeson.Encoding qualified as AEE
import Data.Aeson.Key qualified as AEKey
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Parser qualified as AEP
import Data.Aeson.Types qualified as AET
import Data.Attoparsec.ByteString qualified as AB
import Data.Attoparsec.ByteString.Char8 qualified as AC
import Data.Attoparsec.ByteString.Lazy qualified as ABL
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.Conduit ((.|))
import Data.Conduit.Combinators qualified as CC
import Data.Effectful.Hasql qualified as Hasql
import Data.HashMap.Strict qualified as HM
import Data.List (partition)
import Data.OpenApi (ToSchema)
import Data.Pool (Pool, withResource)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Database.PostgreSQL.Simple (Connection)
import Effectful (Eff, IOE, type (:>))
import Effectful.Log (Log)
import Effectful.Reader.Static qualified
import Effectful.Time (Time)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Models.Projects.Projects qualified as Projects
import Models.Telemetry.Telemetry qualified as Telemetry
import Network.HTTP.Client (Manager)
import Network.Minio (MinioErr (..), ServiceErr (..))
import Network.Minio qualified as Minio
import OpenTelemetry.Attributes qualified as OA
import Pkg.Metrics qualified as Metrics
import Pkg.Minio qualified as Storage
import Pkg.Queue (DeadLetters (..), chunksByBytes, publishRawToKafka, runSharedProducer)
import ProcessMessage (fetchProjectCache, overFreeTierQuota)
import Relude
import Relude.Extra.Bifunctor (bimapF)
import Relude.Extra.Tuple (traverseToFst, traverseToSnd)
import System.Config (AuthContext (config, httpManager, jobsPool, tenantManager), EnvConfig (..))
import System.Logging qualified as Log
import System.Types (ATAuthCtx, ATBackgroundCtx, ATBaseCtx, DB, RespHeaders, addRespHeaders)
import UnliftIO.Exception (finally, tryAny, withException)


data ReplayPost = ReplayPost
  { events :: AE.Value
  , sessionId :: UUID.UUID
  , timestamp :: UTCTime
  , userId :: Maybe Text
  , userEmail :: Maybe Text
  , userName :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToSchema)


-- | Hand-written because the wire format has two shapes and deriving can only express one.
--
-- The browser SDK sends @user@ (and @tenant@) as nested objects, while this endpoint was
-- written expecting flat @userId@ / @userEmail@ / @userName@. Nothing ever errored — the flat
-- keys were simply absent, so all three decoded as 'Nothing' on every single upload and every
-- recording in the product showed no user. A silent mismatch, invisible precisely because both
-- sides were individually valid.
--
-- Flat is read first and wins: only older SDK builds send it, they never send the nested form,
-- and they are already deployed, so dropping it would break them. @name@ then @full_name@,
-- because 'MonoscopeUser' carries both and callers use either.
--
-- @tenant@ is accepted and ignored — @projects.replay_sessions@ has no column to put it in, so
-- persisting it needs a migration and somewhere in the UI to show it.
instance AE.FromJSON ReplayPost where
  parseJSON = AE.withObject "ReplayPost" \o -> do
    events <- o AE..: "events"
    sessionId <- o AE..: "sessionId"
    timestamp <- o AE..: "timestamp"
    user <- o AE..:? "user"
    let nested k = user >>= KM.lookup k >>= \case AE.String s -> Just s; _ -> Nothing
    userId <- (<|> nested "id") <$> o AE..:? "userId"
    userEmail <- (<|> nested "email") <$> o AE..:? "userEmail"
    userName <- (\flat -> flat <|> nested "name" <|> nested "full_name") <$> o AE..:? "userName"
    pure ReplayPost{..}


-- | A project past its free-tier hard cap is answered 200 "rejected" (like the OTLP partial
-- success) so the SDK doesn't retry into a burst at 00:00 UTC.
replayPostH :: Projects.ProjectId -> ReplayPost -> ATBaseCtx AE.Value
replayPostH pid body = do
  ctx <- Effectful.Reader.Static.ask @AuthContext
  cache <- fetchProjectCache pid
  now <- Time.currentTime
  let payload = toStrict $ AE.encode $ AE.object ["events" AE..= body.events, "sessionId" AE..= body.sessionId, "projectId" AE..= pid, "timestamp" AE..= body.timestamp, "userId" AE..= body.userId, "userEmail" AE..= body.userEmail, "userName" AE..= body.userName]
  refusal <-
    if
      | overFreeTierQuota cache -> pure $ Just Projects.freeTierExceededMessage
      | isJust cache.dailyLimit -> bool (Just Projects.freeTierReplayExceededMessage) Nothing <$> Projects.admitFreeTierReplay now pid (fromIntegral $ BS.length payload)
      | otherwise -> pure Nothing
  pubResult <- case ctx.config.rrwebTopics of
    _ | Just msg <- refusal -> Left ("rejected", msg) <$ Metrics.bump Metrics.freeTierBatchesDropped [("signal", OA.toAttribute ("replay" :: Text))]
    [] -> pure $ Left ("warning", "No rrweb pubsub topics configured")
    (topicName : _) -> first (("warning",) . ("Failed to publish replay event: " <>)) <$> runSharedProducer ctx (publishRawToKafka topicName payload (HM.fromList [("eventType", "replay")]))
  pure $ AE.object $ ["sessionId" AE..= body.sessionId] <> case pubResult of
    Left (status, errMsg) -> ["status" AE..= (status :: Text), "message" AE..= errMsg]
    Right () -> ["status" AE..= ("ok" :: Text)]


-- | Replay events are multi-MB rrweb session payloads; the kafka batch sees
-- 100s at a time. Without bounds, a single batch can pin 10+ GB after JSON
-- decode. These caps target average-case heap behaviour:
--
-- * `maxReplayMessageBytes` — hard ceiling per kafka message, before any
--   decode. Anything larger is from a buggy / non-chunking SDK and is dropped
--   with a metric instead of allocating a multi-MB Value.
-- * `replayBatchByteBudget` — soft ceiling for total bytes processed in one
--   `processReplayEvents` call. We chunk the message list and run each chunk
--   strictly, letting GC reclaim between chunks.
-- 100 MiB so full session-replay payloads land (2026-07-10: the old 10 MiB cap
-- parked a steady drip of 10–41 MB rrweb blobs as replay:oversize_message
-- poison). Kept below the 120 MiB broker/transport cap so a >100 MiB payload is
-- dropped here (cheap metric) rather than wedging a partition.
maxReplayMessageBytes :: Int
maxReplayMessageBytes = 100 * 1024 * 1024


replayBatchByteBudget :: Int
replayBatchByteBudget = 64 * 1024 * 1024


-- | Strip the JSON-encoded null escape sequence (`\u0000`) directly on a
-- ByteString. Avoids the three-pass decodeUtf8/replace/encodeUtf8 round-trip
-- that allocated 3× the message size per event. Single linear scan via
-- `BS.breakSubstring`; for the common case (no nulls) the scan yields one
-- chunk and the input is returned unchanged, with sharing intact.
--
-- >>> stripJsonNullEscapes "ab"
-- "ab"
-- >>> stripJsonNullEscapes "ab\\u0000cd"
-- "abcd"
-- >>> stripJsonNullEscapes "\\u0000\\u0000end"
-- "end"
-- >>> stripJsonNullEscapes "no\\u0000tabs\\u0000here"
-- "notabshere"
stripJsonNullEscapes :: BS.ByteString -> BS.ByteString
stripJsonNullEscapes bs0 = case go bs0 of
  [only] -> only
  chunks -> BS.concat chunks
  where
    needle = "\\u0000"
    go bs = case BS.breakSubstring needle bs of
      (pre, rest) | BS.null rest -> [pre]
      (pre, rest) -> pre : go (BS.drop 6 rest)


-- | Lightweight metadata extracted from a published replay message, plus the
-- raw JSON bytes for the events array. We deliberately do NOT parse `events`
-- into an `AE.Value` — for typical sessions that's 90%+ of the heap cost.
data ReplayPayload = ReplayPayload
  { sessionId :: !UUID.UUID
  , projectId :: !Projects.ProjectId
  , timestamp :: !UTCTime
  , userId :: !(Maybe Text)
  , userEmail :: !(Maybe Text)
  , userName :: !(Maybe Text)
  , eventsBytes :: !BS.ByteString
  , eventsEmpty :: !Bool
  }


data ReplayMeta = ReplayMeta
  { sessionId :: UUID.UUID
  , projectId :: Projects.ProjectId
  , timestamp :: UTCTime
  , userId :: Maybe Text
  , userEmail :: Maybe Text
  , userName :: Maybe Text
  }
  deriving stock (Generic)
  deriving anyclass (AE.FromJSON)


-- | Walk a published replay JSON object byte-by-byte, capturing the raw byte
-- range of `events` and aeson-decoding the small remaining metadata fields.
-- This is the load-bearing optimisation: an SDK session with thousands of
-- DOM-mutation events parses in O(bytes) here vs. O(bytes × ADT-overhead) for
-- a full `AE.eitherDecode`, since we never realize `events` as `Value`.
--
-- >>> let go = fmap (\p -> (p.eventsBytes, p.eventsEmpty)) . splitReplayPayload
-- >>> go "{\"sessionId\":\"00000000-0000-0000-0000-000000000001\",\"projectId\":\"00000000-0000-0000-0000-000000000002\",\"timestamp\":\"2026-01-01T00:00:00Z\",\"events\":[1,2]}"
-- Right ("[1,2]",False)
-- >>> go "{\"events\":[ ],\"sessionId\":\"00000000-0000-0000-0000-000000000001\",\"projectId\":\"00000000-0000-0000-0000-000000000002\",\"timestamp\":\"2026-01-01T00:00:00Z\"}"
-- Right ("[ ]",True)
-- >>> isLeft (splitReplayPayload "{\"sessionId\":\"x\"}")
-- True
splitReplayPayload :: BS.ByteString -> Either String ReplayPayload
splitReplayPayload = AB.parseOnly $ do
  AC.skipSpace
  _ <- AC.char '{'
  AC.skipSpace
  -- Empty object is invalid: must contain `events` plus metadata.
  AC.peekChar' >>= \case
    '}' -> fail "empty object"
    _ -> go KM.empty Nothing
  where
    go !meta !mEv = do
      AC.skipSpace
      k <- AEP.jstring
      AC.skipSpace
      _ <- AC.char ':'
      AC.skipSpace
      (meta', mEv') <-
        if k == "events"
          then do
            (raw, _) <- AC.match skipJsonValue
            pure (meta, Just raw)
          else do
            v <- AEP.json'
            pure (KM.insert (AEKey.fromText k) v meta, mEv)
      AC.skipSpace
      AC.anyChar >>= \case
        ',' -> go meta' mEv'
        '}' -> finalize meta' mEv'
        c -> fail $ "expected , or } in object, got " <> [c]
    finalize meta = maybe (fail "missing events field") \raw ->
      case AE.fromJSON (AE.Object meta) of
        AE.Error e -> fail e
        AE.Success ReplayMeta{..} ->
          pure ReplayPayload{eventsBytes = raw, eventsEmpty = isEmptyJsonArray (fromStrict raw), ..}


-- | True if a JSON array byte-slice contains zero elements, regardless of
-- whitespace padding. Cheap two-sided whitespace-trim; we don't need to parse.
--
-- >>> isEmptyJsonArray "[]"
-- True
-- >>> isEmptyJsonArray "[ \t\n]"
-- True
-- >>> isEmptyJsonArray "[1]"
-- False
-- >>> isEmptyJsonArray ""
-- True
isEmptyJsonArray :: BL.ByteString -> Bool
isEmptyJsonArray raw = case BL.uncons (BL.dropWhile isWs raw) of
  Nothing -> True
  Just (0x5b, t) -> case BL.uncons (BL.dropWhile isWs t) of
    Just (0x5d, rest) -> BL.all isWs rest
    _ -> False
  _ -> False
  where
    isWs c = c == 0x20 || c == 0x09 || c == 0x0a || c == 0x0d


-- | Skip one JSON value without allocating it; bracket/quote-aware so we
-- don't get confused by `]` or `,` inside strings or nested arrays. Used with
-- `AC.match` to capture the raw bytes of the events array. The primitive
-- branch (numbers/bool/null) consumes until a structural char so the caller
-- can match a following `,`/`}`/`]` without backtracking.
--
-- >>> AB.parseOnly (fst <$> AC.match skipJsonValue) "[1,2,3] tail"
-- Right "[1,2,3]"
-- >>> AB.parseOnly (fst <$> AC.match skipJsonValue) "{\"a\":[1,{\"b\":2}],\"c\":\"]]}\"}"
-- Right "{\"a\":[1,{\"b\":2}],\"c\":\"]]}\"}"
-- >>> AB.parseOnly (fst <$> AC.match skipJsonValue) "\"escaped \\\"quote\\\" inside\""
-- Right "\"escaped \\\"quote\\\" inside\""
-- >>> AB.parseOnly (fst <$> AC.match skipJsonValue) "[\"\",{\"x\":\"\"},\"a\"] tail"
-- Right "[\"\",{\"x\":\"\"},\"a\"]"
skipJsonValue :: AC.Parser ()
skipJsonValue = do
  AC.skipSpace
  c <- AC.peekChar'
  case c of
    '{' -> skipBracketed '{' '}'
    '[' -> skipBracketed '[' ']'
    '"' -> AC.anyChar *> skipStringBody
    _ -> void $ AC.takeWhile1 (AC.notInClass ",}] \t\n\r")


skipBracketed :: Char -> Char -> AC.Parser ()
skipBracketed open close = AC.anyChar *> loop (1 :: Int)
  where
    loop 0 = pass
    loop n = do
      AB.skipWhile (\b -> b /= o && b /= c && b /= q)
      AC.anyChar >>= \case
        ch | ch == open -> loop (n + 1)
        ch | ch == close -> loop (n - 1)
        -- Opening `"` already consumed; jump straight into the body so
        -- empty strings (`""`) terminate immediately instead of swallowing
        -- the closing `"` as if it were content.
        '"' -> skipStringBody *> loop n
        _ -> loop n
    o = fromIntegral (fromEnum open)
    c = fromIntegral (fromEnum close)
    q = fromIntegral (fromEnum '"')


-- | Skip a JSON string's body, assuming the opening `"` has already been
-- consumed. Returns once the closing `"` is read.
--
-- >>> AB.parseOnly (skipStringBody *> AC.takeByteString) "\",rest"
-- Right ",rest"
-- >>> AB.parseOnly (skipStringBody *> AC.takeByteString) "abc\",rest"
-- Right ",rest"
-- >>> AB.parseOnly (skipStringBody *> AC.takeByteString) "a\\\"b\",rest"
-- Right ",rest"
skipStringBody :: AC.Parser ()
skipStringBody = do
  AB.skipWhile (\b -> b /= 0x22 && b /= 0x5c)
  AC.anyChar >>= \case
    '"' -> pass
    '\\' -> AC.anyChar *> skipStringBody
    _ -> skipStringBody


-- | Process a kafka batch of published replay messages. Sub-chunks the batch
-- by total byte size so a single call cannot pin more than
-- `replayBatchByteBudget` bytes; each chunk is processed with strict
-- per-message handoff so finished messages are GC-eligible immediately.
-- Drop counts feed `OtlpServer.bumpErrorCounter` so they roll up in the same
-- minute-cadence summary as wire/UTF-8 parse errors — no per-event log spam.
-- Replay doesn't dual-write so it can't surface a 'Telemetry.WriteFailure'.
-- Oversize + decode-failed messages are returned as 'PoisonMsg' so Pkg.Queue
-- can DLQ their raw bytes before committing offsets (no silent drop), as are those
-- a project's own bucket did not take ('replayDeadLetters' tells them apart). When our
-- bucket fails a message is in neither list, so the batch is delivered again.
processReplayEvents :: [(Text, ByteString)] -> HashMap Text Text -> ATBackgroundCtx (Either Telemetry.WriteFailure ([Text], [Telemetry.PoisonMsg]))
processReplayEvents [] _ = pure (Right ([], []))
processReplayEvents msgs _attrs = do
  ctx <- Effectful.Reader.Static.ask @AuthContext
  let (oversized, valid) = partition (\(_, b) -> BS.length b > maxReplayMessageBytes) msgs
      oversizePoison = [(ackId, body, replayOversized) | (ackId, body) <- oversized]
  replicateM_ (length oversized) $ Metrics.bumpErrorCounter replayOversized
  (acks, poison) <- evaluatingStateT mempty $ foldMapM (handleChunk ctx) (chunksByBytes replayBatchByteBudget (BS.length . snd) valid)
  let deadLetters = oversizePoison <> poison
  -- A held message replays its whole chunk, which would dead-letter the others again on every pass.
  pure $ Right (acks, if length acks + length deadLetters < length msgs then [] else deadLetters)
  where
    -- Returns @(acks, poison)@ for one chunk so the caller can DLQ poison and
    -- ack only the successfully-saved + DLQ'd ackIds.
    handleChunk ctx = foldMapM \(!ackId, !body) ->
      case splitReplayPayload (stripJsonNullEscapes body) of
        Left err -> do
          Metrics.bumpErrorCounter replayUndecodable
          pure ([], [(ackId, body, replayUndecodable <> ": " <> toText err)])
        Right payload -> do
          failed <- gets $ HM.lookup payload.projectId
          lift (saveReplayMinio ctx failed payload) >>= \case
            Nothing -> pure ([ackId], [])
            Just failure -> do
              modify' $ HM.insert payload.projectId failure
              pure ([], [(ackId, body, "replay:storage_failed") | failure == OwnBucketFailed])


replayOversized, replayUndecodable :: Text
replayOversized = "replay:oversize_message"
replayUndecodable = "replay:decode_error"


-- | Replays that were not stored are retried under 'processReplayEvents' itself; those no retry can mend are quarantined.
replayDeadLetters :: EnvConfig -> DeadLetters
replayDeadLetters cfg = DeadLetters{tierBase = cfg.rrwebRetryTopic, quarantine = \reason -> cfg.rrwebDeadLetterTopic <$ guard (any (`T.isPrefixOf` reason) [replayOversized, replayUndecodable])}


-- | True if the Minio error represents a missing object (safe to treat as empty).
--
-- >>> isNoSuchKey (MErrService NoSuchKey)
-- True
-- >>> isNoSuchKey (MErrService (ServiceErr "Other" "x"))
-- False
isNoSuchKey :: MinioErr -> Bool
isNoSuchKey (MErrService NoSuchKey) = True
isNoSuchKey _ = False


sessionLogCtx :: Projects.ProjectId -> UUID.UUID -> HashMap Text Text
sessionLogCtx pid sid = HM.fromList [("session_id", UUID.toText sid), ("project_id", pid.toText)]


-- | Enqueue a BgJobs job. The payload is hand-rolled to mirror the derived
-- Generic ToJSON shape because BackgroundJobs imports this module, so we can't
-- import its job sum type here.
enqueueBgJob :: IOE :> es => Pool Connection -> Text -> [AE.Value] -> Eff es ()
enqueueBgJob pool tag contents =
  liftIO $ withResource pool \c -> Jobs.enqueueJob c "background_jobs" (AE.object ["tag" AE..= tag, "contents" AE..= contents])


markMerged :: DB es => Projects.ProjectId -> UUID.UUID -> UTCTime -> Eff es ()
markMerged pid sid now =
  Hasql.interpExecute_ [HI.sql| UPDATE projects.replay_sessions SET merged = TRUE, updated_at = #{now} WHERE session_id = #{sid} AND project_id = #{pid} |]


-- | Atomically claim the per-session merge lease. Returns True iff this worker
-- now owns it (lease was unheld or older than the 15-minute stale window — the
-- latter reclaims a lease left behind by a worker that died mid-merge). A merge
-- pass on a large session holds multi-GB heap for ~a minute; the lease caps
-- concurrency to one per session so duplicate/queued jobs claim-and-skip instead
-- of piling on and melting the replica (2026-07-13 incident).
-- Invariant: the 15-minute stale window must exceed the worst-case single merge
-- pass, else a slow merge gets double-claimed. maxFilesPerMerge bounds each pass
-- to keep it well under that.
claimMergeLease :: DB es => Projects.ProjectId -> UUID.UUID -> Eff es Bool
claimMergeLease pid sid = do
  rows :: [UUID.UUID] <-
    Hasql.interp
      [HI.sql|
        UPDATE projects.replay_sessions SET merge_started_at = now()
        WHERE session_id = #{sid} AND project_id = #{pid}
          AND (merge_started_at IS NULL OR merge_started_at < now() - interval '15 minutes')
        RETURNING session_id
      |]
  pure $ not (null rows)


-- | Release the merge lease so the next queued job for this session can proceed.
releaseMergeLease :: DB es => Projects.ProjectId -> UUID.UUID -> Eff es ()
releaseMergeLease pid sid =
  Hasql.interpExecute_ [HI.sql| UPDATE projects.replay_sessions SET merge_started_at = NULL WHERE session_id = #{sid} AND project_id = #{pid} |]


data MergeError
  = MergeDecodeFailed [(Text, String)]
  | MergeFetchFailed MinioErr
  | MergePutFailed MinioErr
  deriving stock (Show)
  deriving anyclass (Exception)


-- | Stream one object to raw (optionally gzip-decompressed) bytes. Shared
-- transport primitive for both the viewer decode path and the byte-level merge
-- path so fetch/decompress behaviour can't drift between them. A project's own
-- bucket is tenant-operated, so reading or inflating past @limit@ stops and fails
-- instead of filling the heap.
fetchRawObject :: Int64 -> Minio.Bucket -> Minio.Object -> Bool -> Minio.Minio BL.ByteString
fetchRawObject limit bucket objKey gzipped = do
  src <- Minio.getObject bucket objKey Minio.defaultGetObjectOptions
  bs <- runConduit $ Minio.gorObjectStream src .| CC.takeE (fromIntegral limit + 1) .| CC.sinkLazy
  let out = if gzipped then BL.take (limit + 1) (GZip.decompress bs) else bs
  if BL.length out > limit then liftIO $ throwIO $ MergeDecodeFailed [(objKey, "past " <> show limit <> " bytes")] else pure out


-- | The largest object a merge seals: one shard budget plus one message.
replayObjectBytes :: Int64
replayObjectBytes = shardSealBytes + fromIntegral maxReplayMessageBytes


-- | Fetch one S3 object as raw decompressed bytes plus the first event's
-- timestamp (used to sort files before merging at the byte level). Unlike the
-- viewer path we do NOT decode the whole array — the decoded `AE.Array` was the
-- single largest heap term during a merge (~515MB in prod census). We only need
-- the first event's timestamp for sorting; `firstEventTimestampRaw` parses that
-- prefix and leaves the rest as raw bytes bound for the output.
fetchRawForMerge :: Int64 -> Minio.Bucket -> Minio.Object -> Bool -> Minio.Minio (Either String (Double, BL.ByteString))
fetchRawForMerge limit bucket objKey gzipped =
  traverseToFst firstEventTimestampRaw <$> fetchRawObject limit bucket objKey gzipped


-- | Read the first event's `timestamp` from a raw JSON-array blob WITHOUT
-- decoding the whole array. Validates the array envelope cheaply (opening `[`,
-- closing `]` — the exact shape `concatRawJsonArrays` relies on when it strips
-- brackets) then parses only the first element via lazy attoparsec, reusing
-- `eventTimestamp` so timestamp semantics match the viewer path (default 0
-- on absent field / empty array). A corrupt tail after a valid first event is
-- tolerated — the merge produces these files itself; envelope failures still
-- surface as `Left` and drive `MergeDecodeFailed`.
--
-- >>> firstEventTimestampRaw "[]"
-- Right 0.0
-- >>> firstEventTimestampRaw "[{\"timestamp\":1500},{\"timestamp\":2}]"
-- Right 1500.0
-- >>> firstEventTimestampRaw "[{\"type\":3}]"
-- Right 0.0
-- >>> firstEventTimestampRaw "[{\"timestamp\":5},!!!garbage!!!]"
-- Right 5.0
-- >>> isLeft (firstEventTimestampRaw "{\"x\":1}")
-- True
-- >>> isLeft (firstEventTimestampRaw "[{\"timestamp\":1}")
-- True
firstEventTimestampRaw :: BL.ByteString -> Either String Double
firstEventTimestampRaw raw
  | BL.null raw = Left "empty replay blob"
  | BL.last raw /= 0x5d = Left "replay array envelope: missing closing ]"
  | otherwise = maybe 0 eventTimestamp <$> ABL.eitherResult (ABL.parse prefix raw)
  where
    prefix = do
      AC.skipSpace
      _ <- AC.char '['
      AC.skipSpace
      AC.peekChar' >>= \case
        ']' -> pure Nothing
        _ -> Just <$> AEP.json'


-- | Concatenate pre-sorted raw JSON array byte strings into one flat JSON array
-- by stripping outer brackets and joining with commas. No re-encoding of events.
--
-- >>> concatRawJsonArrays []
-- "[]"
-- >>> concatRawJsonArrays ["[1,2]","[3,4]"]
-- "[1,2,3,4]"
-- >>> concatRawJsonArrays ["[]","[1]","[]"]
-- "[1]"
concatRawJsonArrays :: [BL.ByteString] -> BL.ByteString
concatRawJsonArrays bss = case mapMaybe trim bss of
  [] -> "[]"
  inner -> "[" <> BL.intercalate "," inner <> "]"
  where
    trim b
      | BL.length b > 2 = Just $ BL.take (BL.length b - 2) (BL.drop 1 b)
      | otherwise = Nothing


-- | Resolve per-project or default S3 credentials into a transport, connection and bucket. A
-- project's own bucket names a tenant-chosen endpoint, so it goes through 'tenantManager'.
projectMinioConn :: AuthContext -> Projects.Project -> (Manager, Minio.ConnectInfo, Minio.Bucket)
projectMinioConn ctx p =
  let envCfg = ctx.config
      (manager, (acc, sec, region, bucket, endpoint)) =
        maybe
          (ctx.httpManager, (envCfg.s3AccessKey, envCfg.s3SecretKey, envCfg.s3Region, envCfg.s3Bucket, envCfg.s3Endpoint))
          (\x -> (ctx.tenantManager, (x.accessKey, x.secretKey, x.region, x.bucket, x.endpointUrl)))
          p.s3Bucket
      creds = Minio.CredentialValue (fromString $ toString acc) (fromString $ toString sec) Nothing
      info = if T.null endpoint then Minio.awsCI else fromString $ toString endpoint
      conn = Minio.setCreds creds (Minio.setRegion region info)
   in (manager, conn, bucket)


-- | Root segment owning every replay object, so a bucket listing separates
-- replay data from anything else we store alongside it.
replayObjectRoot :: Text
replayObjectRoot = "rrweb/"


-- | Stable, UTC, lexicographically sortable replay namespace. ISO dates are
-- deliberately used instead of DD-MM-YYYY so an object-store listing is also
-- chronological.
replayObjectPrefix :: Projects.ProjectId -> UTCTime -> UUID.UUID -> Text
replayObjectPrefix pid at sid =
  replayObjectRoot <> pid.toText <> "/" <> toText (formatTime defaultTimeLocale "%Y-%m-%d" at) <> "/" <> UUID.toText sid <> "/"


-- | Move any old replay key into the structured namespace while retaining its
-- filename. Already-migrated keys are returned unchanged, making migration
-- retries idempotent. Covers both legacy shapes: the flat @<session>/…@ keys and
-- the interim @<project>/rrweb/…@ ones that predate the shared root segment.
migratedReplayKey :: Projects.ProjectId -> UTCTime -> UUID.UUID -> Text -> Text
migratedReplayKey pid at sid oldKey
  | replayObjectRoot `T.isPrefixOf` oldKey = oldKey
  | otherwise = replayObjectPrefix pid at sid <> T.takeWhileEnd (/= '/') oldKey


-- | Does object key @k@ belong to session @sid@ of project @pid@? Guards the
-- shard endpoint so a crafted key can't read another session's (or another
-- bucket's) objects. Legacy flat keys ('legacyReplayKey') carry no project segment,
-- so they are never accepted here.
--
-- >>> map (replayKeyScoped "p1" "s1") ["rrweb/p1/2026-05-08/s1/shard-000001-10.json.gz", "p1/rrweb/2026-05-08/s1/shard-000001-10.json.gz"]
-- [True,True]
-- >>> map (replayKeyScoped "p1" "s1") ["rrweb/p1/2026-05-08/s2/shard-000001-10.json.gz", "rrweb/p2/2026-05-08/s1/shard-000001-10.json.gz", "rrweb/p1/s1", "s1/merged.json.gz", "s1.json"]
-- [False,False,False,False,False]
-- >>> map (replayKeyScoped "p1" "s1") ["rrweb/p1/s1/../../p2/d/s2/x.json", "rrweb/p1/d/s1/./x.json", "rrweb/p1/d/s1//x.json"]
-- [False,False,False]
replayKeyScoped :: Text -> Text -> Text -> Bool
replayKeyScoped pid sid k = plainKey k && any (`T.isPrefixOf` k) [replayObjectRoot <> pid <> "/", pid <> "/rrweb/"] && ("/" <> sid <> "/") `T.isInfixOf` k


-- | Prefix checks hold only for keys a store can't resolve elsewhere: no empty, @.@ or @..@ segment.
plainKey :: Text -> Bool
plainKey = all (`notElem` ["", ".", ".."]) . T.splitOn "/"


-- | The pre-namespace flat shapes. The URL's session id is no tenant binding in a shared bucket,
-- so they are served only for a session the route project has a row for.
--
-- >>> map (legacyReplayKey "s1") ["s1/merged.json.gz", "s1.json", "s11/x.json", "rrweb/p1/s1", "s1/../p2/s2.json"]
-- [True,True,False,False,False]
legacyReplayKey :: Text -> Text -> Bool
legacyReplayKey sid k = plainKey k && ((sid <> "/") `T.isPrefixOf` k || k == sid <> ".json")


-- | One batch of per-key object fetches, split by how each one ended. Every read path in
-- this module classifies its results the same way, so they share this rather than each
-- re-deriving the same four comprehensions (and each deciding for itself what NoSuchKey
-- means).
data FetchSplit a = FetchSplit
  { ok :: [a]
  , decodeErrs :: [(Text, String)]
  , transportErrs :: [(Text, String)]
  , missing :: [Text]
  -- ^ NoSuchKey. Never a transport failure here: it means a concurrent merge already
  -- sealed and removed the source.
  }


classifyFetches :: [(Text, Either MinioErr (Either String a))] -> FetchSplit a
classifyFetches rs =
  FetchSplit
    { ok = [a | (_, Right (Right a)) <- rs]
    , decodeErrs = [(k, e) | (k, Right (Left e)) <- rs]
    , transportErrs = [(k, displayException e) | (k, Left e) <- rs, not (isNoSuchKey e)]
    , missing = [k | (k, Left e) <- rs, isNoSuchKey e]
    }


-- | Fetch every tracked key individually, tolerating per-key failures (NoSuchKey is
-- silently skipped as a concurrent-merge artifact; transport and decode errors are
-- logged and the key is dropped). Returns merged arrays plus a partial-failure flag
-- that is `True` if any key was lost to a non-NoSuchKey error.
fetchIndividualsRaw
  :: (IOE :> es, Log :> es)
  => (Bool -> Text -> IO (Either Minio.MinioErr (Either String (Double, BL.ByteString))))
  -> [Text]
  -> HashMap Text Text
  -> Eff es ([(Double, BL.ByteString)], Bool, Int)
fetchIndividualsRaw fetch fileKeys logCtx = do
  split <- classifyFetches <$> liftIO (forM fileKeys (traverseToSnd (fetch False)))
  unless (null split.decodeErrs)
    $ Log.logAttention "Decode errors while reading replay event files" (HM.insert "errors" (toText $ show split.decodeErrs) logCtx)
  unless (null split.transportErrs)
    $ Log.logAttention "Transport errors while reading replay event files" (HM.insert "errors" (toText $ show split.transportErrs) logCtx)
  -- Tracked keys pointing at missing objects is silent data loss: the DB said
  -- the file exists, S3 disagrees. Always surface, even if some siblings survived.
  unless (null split.missing)
    $ Log.logAttention
      "Tracked replay file_keys missing from S3"
      (HM.insert "missing_keys" (toText $ show split.missing) $ HM.insert "missing_count" (show $ length split.missing) logCtx)
  pure (split.ok, not (null split.decodeErrs && null split.transportErrs), length split.missing)


-- | Fetch events for a session. Returns `Left` with a user-facing message on
-- unrecoverable failure, `Right` on success (including empty or partial results).
getSessionEvents :: (DB es, IOE :> es, Log :> es) => Manager -> Minio.ConnectInfo -> Projects.ProjectId -> Minio.Bucket -> UUID.UUID -> Eff es (Either Text (BL.ByteString, Bool))
getSessionEvents manager conn pid bucket sessionId = do
  -- Every object read below shares one 256 MiB budget: a tenant endpoint can serve each tracked key near the cap.
  budget <- newIORef (256 * 1024 * 1024)
  let fetch gzipped k = do
        r <- readIORef budget >>= \left -> Storage.runMinio manager conn (fetchRawForMerge (min replayObjectBytes left) bucket k gzipped)
        r <$ for_ r (traverse_ (modifyIORef' budget . subtract . BL.length . snd))
      sessionStr = UUID.toText sessionId
      logCtx = HM.fromList [("session", sessionStr), ("projectId", pid.toText)]
      transientMsg = "Storage is temporarily unreachable. Retry in a moment — your recording is safe." :: Text
      notFoundErr = "No recorded events found for this session. The SDK may not have uploaded any events, or storage retention has expired. Session ID is below — share with support if this is unexpected." :: Text
      corruptedErr = Left "This session’s history is corrupted and can’t be replayed. Contact support with the session ID so we can investigate."
      noEvents reason = do
        Log.logAttention "No replay events found anywhere for session" (HM.insert "reason" reason logCtx)
        pure $ Left notFoundErr
      legacyFailed e = Left transientMsg <$ Log.logAttention "Failed to load legacy replay blob" (HM.insert "error" e logCtx)
      -- Ancient single-object sessions (pre file_keys migration): fetch raw.
      legacy reason = do
        Log.logInfo "Falling back to legacy replay blob" (HM.insert "reason" reason logCtx)
        liftIO (fetch False (sessionStr <> ".json")) >>= \case
          Left err
            | isNoSuchKey err -> noEvents "legacy_blob_missing"
            | otherwise -> legacyFailed (toText $ displayException err)
          Right (Left e) -> legacyFailed (toText e)
          Right (Right (_, raw))
            | isEmptyJsonArray raw -> noEvents "legacy_blob_missing"
            | otherwise -> pure $ Right (raw, False)
  -- Shards (incl. the legacy monolith, registered as a shard) and the unmerged
  -- individual tail both come from the DB — never from listing S3 (minio-hs can't
  -- list R2). Fetch each key by getObject, gzip-decoding by suffix.
  tracked <- sessionKeys pid sessionId
  let (shardKeys, fileKeys) = fold tracked
  shards <- classifyFetches <$> liftIO (forM shardKeys \sk -> traverseToSnd (fetch (".gz" `T.isSuffixOf` sk)) sk)
  -- A corrupt shard is surfaced (not silently dropped); a transient fetch failure
  -- flags the recording partial, same contract as a missing individual file.
  let shardCorrupt = not (null shards.decodeErrs) -- data-integrity event
  unless (null shards.decodeErrs) $ Log.logAttention "Corrupt replay shard" (HM.insert "errors" (toText $ show shards.decodeErrs) logCtx)
  unless (null shards.transportErrs) $ Log.logAttention "Transient shard fetch failure; serving partial recording" (HM.insert "errors" (toText $ show shards.transportErrs) logCtx)
  (individuals, indivPartial, missingCount) <-
    if null fileKeys then pure ([], False, 0) else fetchIndividualsRaw fetch fileKeys logCtx
  let partial = indivPartial || not (null shards.transportErrs)
      -- Individuals collapse (sorted by first event) into one blob, ordered against
      -- the shards by first event. concatRawJsonArrays drops empty arrays.
      indivBlob = concatRawJsonArrays $ map snd $ sortWith fst individuals
      indivEntry = [(fromRight 0 (firstEventTimestampRaw indivBlob), indivBlob) | not (null individuals)]
      combined = concatRawJsonArrays $ map snd $ sortWith fst (shards.ok <> indivEntry)
  if
    | shardCorrupt -> pure corruptedErr
    | combined /= "[]" -> pure $ Right (combined, partial)
    | null fileKeys && null shardKeys -> if isJust tracked then legacy "pre_migration_session" else noEvents "no_session_row"
    | partial -> pure $ Left transientMsg
    | otherwise -> do
        Log.logAttention
          "Replay session resolved empty despite tracked keys"
          (HM.insert "file_keys_count" (show $ length fileKeys) $ HM.insert "shard_keys_count" (show $ length shardKeys) $ HM.insert "missing_count" (show missingCount) logCtx)
        pure $ Left notFoundErr


-- | Tracked object keys for a session as @(sealed shards, unmerged tail)@: Nothing if the
-- project has no row for it (new session, or another project's), both empty if the columns
-- are NULL. Always read from Postgres, never listed from S3 (minio-hs can't list R2); each
-- shard key embeds its first-event ts so readers order shards without opening a blob.
sessionKeys :: DB es => Projects.ProjectId -> UUID.UUID -> Eff es (Maybe ([Text], [Text]))
sessionKeys pid sessionId = do
  rows :: [(V.Vector Text, V.Vector Text)] <-
    Hasql.interp [HI.sql| SELECT COALESCE(shard_keys, '{}'::text[]), COALESCE(file_keys, '{}'::text[]) FROM projects.replay_sessions WHERE session_id = #{sessionId} AND project_id = #{pid} LIMIT 1 |]
  pure $ bimapF V.toList V.toList (listToMaybe rows)


sessionFileKeys :: DB es => Projects.ProjectId -> UUID.UUID -> Eff es [Text]
sessionFileKeys pid = fmap (foldMap snd) . sessionKeys pid


-- | Identity + timing metadata for a session, surfaced in the player header.
data SessionMeta = SessionMeta
  { userId :: Maybe Text
  , userEmail :: Maybe Text
  , userName :: Maybe Text
  , lastEventAt :: UTCTime
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON, HI.DecodeRow)


-- | Never fatal: a lookup failure logs and yields Nothing so the player still
-- renders without identity.
sessionMetadata :: (DB es, IOE :> es, Log :> es) => Projects.ProjectId -> UUID.UUID -> HashMap Text Text -> Eff es (Maybe SessionMeta)
sessionMetadata pid sessionId logCtx = do
  r <- tryAny do
    rows :: [SessionMeta] <-
      Hasql.interp [HI.sql| SELECT user_id, user_email, user_name, last_event_at FROM projects.replay_sessions WHERE session_id = #{sessionId} AND project_id = #{pid} LIMIT 1 |]
    pure $ listToMaybe rows
  either (\err -> Nothing <$ Log.logAttention "sessionMetadata lookup failed; continuing without identity" (Log.withError err logCtx)) pure r


-- | One event's `timestamp` field (0 if absent / not an object). Sorts files by
-- their first event before concatenation, keeping "default 0" in one place.
eventTimestamp :: AE.Value -> Double
eventTimestamp = fromMaybe 0 . AET.parseMaybe (AE.withObject "event" (AE..: "timestamp"))


-- | Raw JSON bytes spliced verbatim into an enclosing object's encoding. Lets the
-- read path return a (potentially 100MB) events array without ever re-parsing it
-- into an `AE.Array` or re-encoding it. `toEncoding` is the hot path aeson `encode`
-- and servant use; `toJSON` is a decode fallback that should never be hit serving.
newtype RawJson = RawJson BL.ByteString
  deriving stock (Show)


instance AE.ToJSON RawJson where
  toEncoding (RawJson bs) = AEE.unsafeToEncoding (BB.lazyByteString bs)
  toJSON (RawJson bs) = fromMaybe AE.Null (AE.decode bs)


-- | Player-API payload: the events array as raw bytes plus the envelope fields the
-- viewer expects. Typed (not opaque `AE.Value`) so handlers/tests inspect it
-- structurally; the `ToJSON` splices `events` raw and matches the legacy shape.
data ReplaySessionResp = ReplaySessionResp
  { events :: RawJson
  , partial :: Maybe Bool
  , errorMsg :: Maybe Text
  , meta :: Maybe SessionMeta
  }
  deriving stock (Generic, Show)


instance AE.ToJSON ReplaySessionResp where
  toEncoding r =
    AE.pairs
      $ AEE.pair "events" (AE.toEncoding r.events)
      <> foldMap ("partial" AE..=) r.partial
      <> foldMap ("error" AE..=) r.errorMsg
      <> foldMap metaSeries r.meta
    where
      metaSeries m = "userId" AE..= m.userId <> "userEmail" AE..= m.userEmail <> "userName" AE..= m.userName <> "lastEventAt" AE..= m.lastEventAt
  toJSON = fromMaybe AE.Null . AE.decode . AE.encode


mergeFileCountThreshold :: Int
mergeFileCountThreshold = 14


-- | Cap on file_keys processed per merge invocation. Sessions with backlog
-- merge in multiple passes; subsequent passes are picked up by the threshold
-- trigger or the periodic cron. Bounds heap per merge to ~25 raw blobs +
-- existing merged.json.gz + concat + gzip output.
maxFilesPerMerge :: Int
maxFilesPerMerge = 25


-- | Whose bucket did not take a replay.
data StorageFailure = OwnBucketFailed | OurBucketFailed
  deriving stock (Eq)


-- | Upload the events for one replay message. Takes the events sub-tree as
-- raw JSON bytes (already validated as a JSON value by the splitter) and
-- streams them straight into MinIO with no AE.encode round-trip. @failed@ is how the
-- project's storage already failed in this batch: it is not tried again, as a stalled
-- endpoint holds the worker, shared by every project, for its whole timeout.
saveReplayMinio :: (DB es, IOE :> es, Log :> es, Time :> es) => AuthContext -> Maybe StorageFailure -> ReplayPayload -> Eff es (Maybe StorageFailure)
saveReplayMinio ctx failed payload =
  Projects.projectById payload.projectId >>= \case
    Nothing -> pure Nothing
    Just p
      | payload.eventsEmpty -> pure Nothing
      | isJust failed -> pure failed
      | otherwise -> do
          now <- Time.currentTime
          let session = UUID.toText payload.sessionId
              (manager, conn, bucket) = projectMinioConn ctx p
              timeStr = toText $ formatTime defaultTimeLocale "%Y%m%dT%H%M%S%q" now
              objKeyText = replayObjectPrefix payload.projectId now payload.sessionId <> timeStr <> ".json"
              body = payload.eventsBytes
          liftIO (Storage.runMinio manager conn $ Minio.putObject bucket objKeyText (CC.sourceLazy (fromStrict body)) (Just $ fromIntegral $ BS.length body) Minio.defaultPutObjectOptions) >>= \case
            Right _ -> do
              let ReplayPayload{sessionId, projectId, userId, userEmail, userName} = payload
              -- The object is durable BEFORE anything records its key, so a failure
              -- here orphans it: the message is retried under a new key (the name
              -- embeds `now`) and this one is referenced by nothing, unreachable to
              -- readers that resolve objects only via file_keys/shard_keys. Naming
              -- the key in the log is what makes it recoverable afterwards —
              -- scripts/local/replay-repair-untracked.sh takes exactly this input.
              -- Re-thrown, so the nack/retry path is unchanged (never silent-ack).
              countRows :: [Int] <-
                Hasql.interp
                  [HI.sql|
                INSERT INTO projects.replay_sessions (session_id, project_id, last_event_at, event_file_count, file_keys, user_id, user_email, user_name)
                VALUES (#{sessionId}, #{projectId}, #{now}, 1, ARRAY[#{objKeyText}]::text[], #{userId}, #{userEmail}, #{userName})
                ON CONFLICT (session_id) DO UPDATE SET
                  last_event_at = #{now}, merged = FALSE,
                  event_file_count = projects.replay_sessions.event_file_count + 1,
                  file_keys = array_append(projects.replay_sessions.file_keys, #{objKeyText}),
                  user_id = COALESCE(EXCLUDED.user_id, projects.replay_sessions.user_id),
                  user_email = COALESCE(EXCLUDED.user_email, projects.replay_sessions.user_email),
                  user_name = COALESCE(EXCLUDED.user_name, projects.replay_sessions.user_name),
                  updated_at = #{now}
                -- session_id is unique on its own: without this another project (or the
                -- anonymous demo reader) appended its events and identity to a victim's session.
                WHERE projects.replay_sessions.project_id = EXCLUDED.project_id
                RETURNING event_file_count
              |]
                  `withException` \(e :: SomeException) ->
                    Log.logAttention
                      "Replay object saved but recording its key failed; object is orphaned"
                      (HM.fromList [("session", session), ("projectId", payload.projectId.toText), ("orphaned_key", objKeyText), ("error", toText (displayException e))])
              when (null countRows)
                $ Log.logAttention "Replay session id belongs to another project; events not recorded" (HM.fromList [("session", session), ("projectId", payload.projectId.toText), ("orphaned_key", objKeyText)])
              let fileCount = fromMaybe 0 (listToMaybe countRows)
              -- Enqueue at exact multiples of the threshold so a busy session
              -- with N events past 14/28/42/... fires at most one merge per
              -- threshold-window, rather than one per save (which under high
              -- event rates piled up dozens of duplicate merges per session).
              when (fileCount >= mergeFileCountThreshold && fileCount `mod` mergeFileCountThreshold == 0)
                $ enqueueBgJob ctx.jobsPool "MergeReplaySession" [AE.toJSON payload.projectId, AE.toJSON payload.sessionId]
              pure Nothing
            Left err -> do
              (if Storage.isTransientError err then Log.logWarn else Log.logAttention)
                "Failed to save replay events to MinIO"
                (Log.withError err $ HM.fromList [("session", session), ("projectId", payload.projectId.toText)])
              -- Ours failing would dead-letter every project's replays.
              pure $ Just $ bool OurBucketFailed OwnBucketFailed $ isJust p.s3Bucket


replaySessionGetH :: Projects.ProjectId -> UUID.UUID -> ATAuthCtx (RespHeaders ReplaySessionResp)
replaySessionGetH pid sessionId = do
  (_, p) <- Projects.sessionAndProject pid
  addRespHeaders =<< fetchReplaySession p sessionId


-- | Auth-free replay payload fetch: pulls events from S3 + metadata from DB,
-- returning the same JSON envelope the auth handler returns. Callers handle
-- their own authorization (project membership, share-link validity, etc.)
-- before invoking this. Events stay as raw bytes end-to-end — never decoded into
-- an `AE.Array` — and are spliced verbatim into the response by `RawJson`.
fetchReplaySession
  :: (DB es, Effectful.Reader.Static.Reader AuthContext :> es, IOE :> es, Log :> es)
  => Projects.Project -> UUID.UUID -> Eff es ReplaySessionResp
fetchReplaySession p sessionId = do
  ctx <- Effectful.Reader.Static.ask @AuthContext
  let pid = p.id
      (manager, conn, bucket) = projectMinioConn ctx p
      sessionStr = UUID.toText sessionId
      summaryCtx = HM.fromList [("session", sessionStr), ("projectId", pid.toText)]
  meta <- sessionMetadata pid sessionId summaryCtx
  let emptyResp userMsg = ReplaySessionResp{events = RawJson "[]", partial = Nothing, errorMsg = Just userMsg, meta}
  tryAny (getSessionEvents manager conn pid bucket sessionId) >>= \case
    Right (Right (replayEvents, partial)) -> do
      Log.logInfo
        "Replay session served"
        (summaryCtx <> HM.fromList [("event_bytes", show $ BL.length replayEvents), ("partial", show partial), ("outcome", "ok")])
      pure ReplaySessionResp{events = RawJson replayEvents, partial = Just partial, errorMsg = Nothing, meta}
    Right (Left userMsg) -> do
      Log.logInfo "Replay session served (user-facing error)" (summaryCtx <> HM.fromList [("outcome", "user_error"), ("user_msg", userMsg)])
      pure $ emptyResp userMsg
    Left err -> do
      Log.logAttention "Unexpected exception fetching replay session" (Log.withError err summaryCtx)
      pure $ emptyResp "We couldn’t load this session right now. Check your connection and retry — if it keeps failing, copy the session ID and share it with support."


-- | One fetchable segment of a session's recording, oldest→newest. `key` is the
-- storage object key (always session-scoped); the shard endpoint validates that
-- scoping before streaming, and decides compression from the key's own suffix — the
-- client never has to know. `firstTs` (first event's ms-epoch timestamp) is what puts
-- the segments in playback order.
data ReplaySegment = ReplaySegment
  { key :: Text
  , firstTs :: Double
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | Progressive-player manifest: the ordered segment list plus session identity.
-- The player fetches this once, plays segment 0 immediately, and lazy-loads the
-- rest via the shard endpoint as playback advances or on seek — bounding both
-- server and browser memory regardless of session length.
data ReplayManifest = ReplayManifest
  { segments :: [ReplaySegment]
  , meta :: Maybe SessionMeta
  , errorMsg :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (AE.ToJSON)


-- | Build the progressive manifest, oldest→newest: shards (incl. the legacy
-- monolith, registered as a shard) then the unmerged individual tail. Pure DB
-- reads — never lists or opens S3 (minio-hs can't list R2), so it's cheap
-- regardless of session size and correct on R2.
buildReplayManifest :: (DB es, IOE :> es, Log :> es) => Projects.Project -> UUID.UUID -> Eff es ReplayManifest
buildReplayManifest p sessionId = do
  let pid = p.id
      summaryCtx = HM.fromList [("session", UUID.toText sessionId), ("projectId", pid.toText)]
  meta <- sessionMetadata pid sessionId summaryCtx
  (shardKeys, tailKeys) <- fold <$> sessionKeys pid sessionId
  -- Order shards by embedded first-event ts (the legacy monolith key doesn't
  -- parse → 0 → sorts first, which is correct: it's the oldest). gzip by suffix.
  let shardSegs = sortOn (.firstTs) [ReplaySegment{key = k, firstTs = fromIntegral (maybe 0 snd (parseShardKey k))} | k <- shardKeys]
      tailTs = maybe 0 (.firstTs) (viaNonEmpty last shardSegs) -- keep the unmerged tail sorting after all shards
      tailSegs = [ReplaySegment{key = k, firstTs = tailTs} | k <- tailKeys]
      segs = shardSegs <> tailSegs
  pure ReplayManifest{segments = segs, meta, errorMsg = if null segs then Just "No recorded events found for this session." else Nothing}


replaySessionManifestGetH :: Projects.ProjectId -> UUID.UUID -> ATAuthCtx (RespHeaders ReplayManifest)
replaySessionManifestGetH pid sessionId = do
  (_, p) <- Projects.sessionAndProject pid
  addRespHeaders =<< buildReplayManifest p sessionId


-- | Stream one manifest segment's events as a raw JSON array. Validates the key
-- is scoped to this session's prefix so a crafted key can't read another
-- session's (or another bucket's) objects.
fetchReplayShard
  :: (DB es, Effectful.Reader.Static.Reader AuthContext :> es, IOE :> es, Log :> es)
  => Projects.Project -> UUID.UUID -> Maybe Text -> Eff es RawJson
fetchReplayShard p sessionId mkey = do
  ctx <- Effectful.Reader.Static.ask @AuthContext
  let (manager, conn, bucket) = projectMinioConn ctx p
      sid = UUID.toText sessionId
  scoped <- case mkey of
    Just k | replayKeyScoped p.id.toText sid k -> pure $ Just k
    Just k | legacyReplayKey sid k -> (k <$) <$> sessionKeys p.id sessionId
    _ -> pure Nothing
  case scoped of
    Just k -> do
      liftIO (Storage.runMinio manager conn $ fetchRawObject replayObjectBytes bucket k (".gz" `T.isSuffixOf` k)) >>= \case
        Right raw -> pure $ RawJson raw
        -- NoSuchKey = a concurrent seal/merge already removed this source; tolerate
        -- as empty (the sealed shard carries its events). Any other error
        -- (transport/auth) is transient — re-throw so the shard endpoint 500s and
        -- the player shows a retryable error, instead of masking it as "[]" which
        -- the client mislabels as "too few events / recording never started".
        Left err | isNoSuchKey err -> RawJson "[]" <$ Log.logInfo "Replay shard already sealed/removed; serving empty" (HM.fromList [("key", k)])
        Left err -> Log.logAttention "Replay shard fetch failed" (Log.withError err (HM.fromList [("key", k)])) >> liftIO (throwIO err)
    _ -> pure $ RawJson "[]"


replaySessionShardGetH :: Projects.ProjectId -> UUID.UUID -> Maybe Text -> ATAuthCtx (RespHeaders RawJson)
replaySessionShardGetH pid sessionId mkey = do
  (_, p) <- Projects.sessionAndProject pid
  addRespHeaders =<< fetchReplayShard p sessionId mkey


-- | Merge a specific replay session's S3 event files (triggered when file count exceeds threshold)
mergeReplaySession :: Projects.ProjectId -> UUID.UUID -> ATBackgroundCtx ()
mergeReplaySession pid sessionId = mergeOneSessionByKeys pid sessionId (Just "(file count threshold)") $ const pass


-- | Find inactive sessions and compress & merge their S3 event files
compressAndMergeReplaySessions :: ATBackgroundCtx ()
compressAndMergeReplaySessions = do
  now <- Time.currentTime
  sessions :: [(UUID.UUID, Projects.ProjectId)] <-
    Hasql.interp
      [HI.sql|
    SELECT session_id, project_id FROM projects.replay_sessions
    WHERE merged = FALSE AND last_event_at < #{now}::timestamptz - interval '30 minutes'
    LIMIT 100
  |]

  Log.logInfo "Starting replay session merge job" ("sessions_count", length sessions)

  forM_ sessions $ \(sessionId, projectId) -> do
    r <- tryAny $ mergeOneSessionByKeys projectId sessionId Nothing $ \_ -> markMerged projectId sessionId now
    whenLeft_ r $ \err ->
      Log.logAttention "Replay session merge threw; continuing batch" (Log.withError err (sessionLogCtx projectId sessionId))


-- | Look up a project + its S3 settings + tracked file keys and seal them into
-- gzip shards. Runs the extra DB finalization step after the S3 merge succeeds.
mergeOneSessionByKeys
  :: Projects.ProjectId
  -> UUID.UUID
  -> Maybe Text
  -> (UTCTime -> ATBackgroundCtx ())
  -> ATBackgroundCtx ()
mergeOneSessionByKeys pid sessionId logSuffix afterMerge =
  Projects.projectById pid >>= \case
    Nothing -> do
      -- Orphaned row (project gone). Flip merged=TRUE so we stop re-picking it every run.
      Log.logAttention "Project not found for replay session merge; marking merged" logCtx
      Time.currentTime >>= markMerged pid sessionId
    Just p ->
      claimMergeLease pid sessionId >>= \case
        False -> Log.logInfo "Replay merge already in progress for session; skipping duplicate" logCtx
        True -> mergeUnderLease p `finally` releaseMergeLease pid sessionId
  where
    logCtx = sessionLogCtx pid sessionId
    mergeUnderLease p = do
      ctx <- Effectful.Reader.Static.ask @AuthContext
      let (manager, s3Conn, bucket) = projectMinioConn ctx p
      (existingShards, allFileKeys) <- fold <$> sessionKeys pid sessionId
      let fileKeys = take maxFilesPerMerge allFileKeys
      if null fileKeys
        then do
          -- No tracked files: reset counter so the threshold path doesn't re-trigger
          -- on a stale value, then finalize.
          --
          -- Both guarded on the row STILL being empty. `sessionKeys` read a
          -- snapshot; an ingest append landing between then and now would
          -- otherwise be finalized away — marked merged with a file nobody will
          -- merge, and the cron selects merged = FALSE, so nothing revisits it.
          -- Observed live: three sessions stranded this way within a minute of
          -- appending to them.
          now' <- Time.currentTime
          changed <-
            Hasql.interpExecute
              [HI.sql|
                UPDATE projects.replay_sessions SET event_file_count = 0, updated_at = #{now'}
                WHERE session_id = #{sessionId} AND project_id = #{pid}
                  AND COALESCE(cardinality(file_keys), 0) = 0
              |]
          if changed == 0
            then Log.logInfo "Replay session gained files mid-merge; leaving it for the next pass" ("session_id", UUID.toText sessionId)
            else do
              afterMerge now'
              Log.logInfo "Replay session merge skipped (no tracked file keys)" ("session_id", UUID.toText sessionId)
        else do
          -- Next append index from the DB shard count (no S3 listing).
          let startIdx = 1 + foldl' max 0 (mapMaybe (fmap fst . parseShardKey) existingShards)
          nowForKey <- Time.currentTime
          let shardPrefix = replayObjectPrefix pid nowForKey sessionId
          liftIO (try @MergeError $ mergeOneSession manager s3Conn bucket shardPrefix startIdx fileKeys) >>= \case
            Left merr -> do
              let ctxWithErr = Log.withError merr logCtx
              case merr of
                -- Fatal: corrupt data will never succeed. Mark merged so we stop
                -- retrying forever and paging on-call.
                MergeDecodeFailed _ -> do
                  Log.logAttention "Replay session merge aborted due to corrupt data; marking merged to stop retries" ctxWithErr
                  Time.currentTime >>= markMerged pid sessionId
                -- Transient: leave row untouched so next batch retries.
                MergeFetchFailed _ -> Log.logAttention "Replay session merge transient fetch failure; will retry" ctxWithErr
                MergePutFailed _ -> Log.logAttention "Replay session merge transient put failure; will retry" ctxWithErr
            Right sealedKeys -> do
              now' <- Time.currentTime
              -- Atomically: append the sealed shard keys and drop only the file_keys
              -- we merged (concurrent `array_append` writers may have added more since
              -- the snapshot). Recording shard keys here — not by listing S3 — is what
              -- makes the read path find them on R2.
              let vFileKeys = V.fromList fileKeys
                  vShardKeys = V.fromList sealedKeys
              rowsAffected <-
                Hasql.interpExecute
                  [HI.sql|
                    UPDATE projects.replay_sessions SET
                      shard_keys = array_cat(COALESCE(shard_keys, '{}'::text[]), #{vShardKeys}::text[]),
                      file_keys = COALESCE(
                        (SELECT array_agg(k) FROM unnest(file_keys) AS k WHERE k <> ALL(#{vFileKeys}::text[])),
                        '{}'::text[]
                      ),
                      event_file_count = COALESCE(
                        (SELECT count(*) FROM unnest(file_keys) AS k WHERE k <> ALL(#{vFileKeys}::text[]))::bigint,
                        0
                      ),
                      updated_at = #{now'}
                    WHERE session_id = #{sessionId} AND project_id = #{pid}
                  |]
              if rowsAffected == 0
                then Log.logAttention "Post-merge UPDATE affected 0 rows; row vanished, skipping afterMerge" logCtx
                else do
                  -- Finalize only once nothing is left. On the cron path
                  -- `afterMerge` is what sets `merged`, and the cron selects
                  -- `merged = FALSE` — so marking it while files remain strands
                  -- them: the re-enqueue below becomes the only way back, and if
                  -- that is lost (this pass still holds the lease, a worker
                  -- restarts) nothing revisits the session. Found in production
                  -- as 183 sessions holding 9,999 files, the worst 798.
                  let drained = length allFileKeys <= maxFilesPerMerge
                  when drained $ afterMerge now'
                  Log.logInfo (maybe "Merged replay session" ("Merged replay session " <>) logSuffix) ("session_id", UUID.toText sessionId)
                  -- We capped the merge at `maxFilesPerMerge`; re-enqueue while
                  -- there's backlog so a session that fell behind drains in
                  -- bounded-heap chunks instead of waiting for the 30-min cron.
                  unless drained
                    $ enqueueBgJob ctx.jobsPool "MergeReplaySession" [AE.toJSON pid, AE.toJSON sessionId]


-- | Uncompressed-bytes budget per sealed shard. A merge accumulates raw event
-- files up to this size, seals them into one gzip shard, releases the buffer, and
-- continues — so peak heap per merge is ~one shard, not the whole session.
-- This is the O(n²)→O(n) fix: shards are append-only and immutable, so a growing
-- session never re-reads/rewrites its accumulated history (the 2026-07-13 incident
-- had a 528 MB merged blob re-decompressed on every 25-file pass).
shardSealBytes :: Int64
shardSealBytes = 12 * 1024 * 1024


-- | Object key for a sealed shard: `<prefix>/shard-<idx>-<firstTsMs>.json.gz`. The
-- index is a collision-free append id (next = max existing + 1), NOT an ordering
-- key — read/manifest order shards by the embedded first-event timestamp, parsed
-- from the key without opening any blob.
--
-- >>> shardKeyFor "rrweb/project/2026-05-08/session/" 7 1700000000000
-- "rrweb/project/2026-05-08/session/shard-000007-1700000000000.json.gz"
-- >>> parseShardKey (shardKeyFor "rrweb/project/2026-05-08/session/" 7 1700000000000)
-- Just (7,1700000000000)
shardKeyFor :: Text -> Int -> Integer -> Minio.Object
shardKeyFor prefix idx firstTsMs =
  prefix <> "shard-" <> T.justifyRight 6 '0' (show idx) <> "-" <> show firstTsMs <> ".json.gz"


-- | Parse a shard object key into (index, firstTsMs). `<sid>/shard-<idx>-<ts>.json.gz`;
-- splits only the filename so the `-`/`/` in the session UUID prefix never reaches it.
--
-- >>> parseShardKey "abc/shard-000007-1700000000000.json.gz"
-- Just (7,1700000000000)
-- >>> parseShardKey "abc/shard-7.json.gz"
-- Nothing
-- >>> parseShardKey "abc/shard-00-00-1.json.gz"
-- Nothing
-- >>> parseShardKey "abc/notashard.json.gz"
-- Nothing
parseShardKey :: Text -> Maybe (Int, Integer)
parseShardKey key = do
  name <- T.stripSuffix ".json.gz" (T.takeWhileEnd (/= '/') key)
  rest <- T.stripPrefix "shard-" name
  case T.splitOn "-" rest of
    [idxT, tsT] -> (,) <$> readMaybe (toString idxT) <*> readMaybe (toString tsT)
    _ -> Nothing


-- | Seal the tracked event files into append-only, byte-bounded gzip shards and
-- return the sealed shard keys (which the caller records in the DB — we never
-- list S3, since minio-hs can't list R2). Streams the files one at a time,
-- buffering raw bytes up to the budget then sealing, so peak heap per merge is
-- ~one shard — the O(n²)→O(n) fix vs. the old monolith. Each shard's put and its
-- sources' deletion happen in one `runMinio` round. Aborts (throwIO MergeError)
-- on any decode/transport failure so history is never dropped; NoSuchKey is
-- tolerated (a source already removed by a crashed prior run). `startIdx` is the
-- next append index (from the DB shard count) so shard keys stay unique.
mergeOneSession :: Manager -> Minio.ConnectInfo -> Minio.Bucket -> Text -> Int -> [Text] -> IO [Text]
mergeOneSession manager conn bucket keyPrefix startIdx fileKeys = reverse <$> go startIdx (sort fileKeys) [] 0 []
  where
    -- buf :: [(firstTs, raw, sourceKey)] for the current shard; sealed :: sealed keys (newest first)
    go idx [] buf _ sealed = seal idx buf sealed
    go idx (k : ks) buf !bufBytes sealed =
      Storage.runMinio manager conn (fetchRawForMerge replayObjectBytes bucket k False) >>= \case
        Left me | isNoSuchKey me -> go idx ks buf bufBytes sealed
        Left me -> throwIO (MergeFetchFailed me)
        Right (Left de) -> throwIO (MergeDecodeFailed [(k, de)])
        Right (Right (ts, raw)) ->
          let buf' = (ts, raw, k) : buf
              b' = bufBytes + BL.length raw
           in if b' >= shardSealBytes
                then seal idx buf' sealed >>= \s -> go (idx + 1) ks [] 0 s
                else go idx ks buf' b' sealed
    seal _ [] sealed = pure sealed
    seal idx buf sealed = do
      let sorted = sortWith (\(ts, _, _) -> ts) buf
          firstTs = maybe 0 (\(ts, _, _) -> ts) (viaNonEmpty head sorted)
          !merged = concatRawJsonArrays [raw | (_, raw, _) <- sorted]
          !compressed = GZip.compress merged
          shardKey = shardKeyFor keyPrefix idx (round (firstTs :: Double))
      putRes <- Storage.runMinio manager conn $ do
        Minio.putObject bucket shardKey (CC.sourceLazy compressed) (Just (BL.length compressed)) Minio.defaultPutObjectOptions
        forM_ [k | (_, _, k) <- sorted] (Minio.removeObject bucket)
      whenLeft_ putRes (throwIO . MergePutFailed)
      pure (shardKey : sealed)


-- | Advertised retention window for default-storage replay data.
replayRetentionDays :: Int
replayRetentionDays = 30


-- | Max sessions handled per `ExpireReplayData` job run. Bounds job runtime;
-- when the cap is hit, the job re-enqueues itself to drain the backlog.
expireReplayBatchSize :: Int
expireReplayBatchSize = 200


-- | Delete R2 objects + tracking rows for replay sessions older than
-- `replayRetentionDays`, scoped to projects using our default S3 bucket.
-- BYO-bucket projects (projects.s3_bucket IS NOT NULL) are excluded entirely —
-- their data lives in the customer's bucket and retention is their concern.
expireOldReplayData :: ATBackgroundCtx ()
expireOldReplayData = do
  ctx <- Effectful.Reader.Static.ask @AuthContext
  now <- Time.currentTime
  let cutoff = addUTCTime (negate $ fromIntegral replayRetentionDays * 86400) now
      batchLimit = fromIntegral expireReplayBatchSize :: Int64
  rows :: [(UUID.UUID, Projects.ProjectId, V.Vector Text, V.Vector Text)] <-
    Hasql.interp
      [HI.sql|
        SELECT rs.session_id, rs.project_id, COALESCE(rs.file_keys, '{}'::text[]), COALESCE(rs.shard_keys, '{}'::text[])
        FROM projects.replay_sessions rs
        JOIN projects.projects p ON p.id = rs.project_id
        WHERE rs.last_event_at < #{cutoff}
          AND p.s3_bucket IS NULL
        ORDER BY rs.last_event_at
        LIMIT #{batchLimit}
      |]
  Log.logInfo "Expiring old replay sessions" ("count", length rows)
  forM_ rows $ \(sid, pid, fileKeys, shardKeys) -> do
    whenJustM (Projects.projectById pid) \p -> do
      let (manager, conn, bucket) = projectMinioConn ctx p
          -- shard_keys covers sealed shards + the legacy monolith; the merged key is kept
          -- as a belt-and-suspenders for any session not yet reflected in shard_keys.
          keyObjs = (UUID.toText sid <> "/merged.json.gz") : V.toList shardKeys <> V.toList fileKeys
          logCtx = sessionLogCtx pid sid
      -- Separate `runMinio` per key so one transport error doesn't abort siblings;
      -- mirrors the `fetchIndividuals` pattern elsewhere in this module.
      perKey <- liftIO $ forM keyObjs $ \o ->
        (o,) <$> Storage.runMinio manager conn (Minio.removeObject bucket o)
      let fatal = [(o, e) | (o, Left e) <- perKey, not (isNoSuchKey e)]
      if null fatal
        then do
          Hasql.interpExecute_
            [HI.sql| DELETE FROM projects.replay_sessions WHERE session_id = #{sid} AND project_id = #{pid} |]
          Log.logInfo "Expired replay session" logCtx
        else
          Log.logAttention
            "Replay expire: S3 delete failed, leaving row for retry"
            (HM.insert "errors" (toText $ show $ map (bimap (show :: Minio.Object -> Text) (toText . displayException)) fatal) logCtx)
  when (length rows >= expireReplayBatchSize) $ enqueueBgJob ctx.jobsPool "ExpireReplayData" []
