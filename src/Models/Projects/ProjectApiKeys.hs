module Models.Projects.ProjectApiKeys (
  ApiKeyScope (..),
  ProjectApiKey (..),
  ProjectApiKeyId,
  pattern ProjectApiKeyId,
  encryptAPIKey,
  encodeApiKeyB64,
  getProjectIdByApiKey,
  resolveApiKey,
  browserTelemetryKey,
  wellFormedApiKey,
  maxCachedKeys,
  listenKeyInvalidations,
  activateApiKey,
  restrictToIngest,
  decryptAPIKey,
  retireLegacyCtr,
  SecretError (..),
  encryptSecret,
  decryptSecret,
  newProjectApiKeys,
  insertProjectApiKey,
  projectApiKeysByProjectId,
  projectIdsByProjectApiKeys,
  deadApiKeys,
  revokeApiKey,
  getProjectApiKey,
)
where

import Control.Exception (throwIO)
import Control.Exception.Safe qualified as Safe
import Data.Base64.Types qualified as B64T
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Cache qualified as Cache
import Data.Char (isAlphaNum, isAscii)
import Data.Effectful.Hasql qualified as Hasql
import Data.Effectful.UUID qualified as UUIDEff
import Data.HashMap.Strict qualified as HM
import Data.List qualified as L
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Database.PostgreSQL.Entity.Types (CamelToSnake, Entity, FieldModifiers, GenericEntity (..), PrimaryKey, Schema, TableName)
import Database.PostgreSQL.Simple (FromRow, ToRow)
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Notification qualified as PG
import Database.PostgreSQL.Simple.Types (Query (..))
import Effectful (Eff, IOE, type (:>))
import Effectful.Exception (trySync)
import Effectful.Log (Log)
import Effectful.Reader.Static qualified as Effectful
import Effectful.Time (Time)
import Effectful.Time qualified as Time
import Hasql.Interpolate qualified as HI
import Hasql.Session qualified as Session
import Hasql.Statement (Statement)
import Models.Ids qualified as Projects
import Models.Projects.ApiKeyScope (ApiKeyScope (..), KeyUse (..), announceKeys, keyInvalidationChannel)
import OpenTelemetry.Instrumentation.Hasql qualified as OHasql
import Pkg.DeriveUtils (UUIDId (..), selectFrom)
import Pkg.Metrics qualified as Metrics
import Relude hiding (ask, id)
import Relude.Extra.Tuple (traverseToSnd)
import System.Clock (TimeSpec (..))
import System.Config qualified as Config
import System.Logging qualified as Log
import System.Types (DB)
import "base64" Data.ByteString.Base64 qualified as B64
import "cryptonite" Crypto.Cipher.AES (AES256)
import "cryptonite" Crypto.Cipher.Types qualified as Cipher
import "cryptonite" Crypto.Error (eitherCryptoError, throwCryptoError)


type ProjectApiKeyId = UUIDId "project_api_key"


pattern ProjectApiKeyId :: UUID.UUID -> ProjectApiKeyId
pattern ProjectApiKeyId u = UUIDId u


{-# COMPLETE ProjectApiKeyId #-}


data ProjectApiKey = ProjectApiKey
  { id :: ProjectApiKeyId
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  , deletedAt :: Maybe UTCTime
  , active :: Bool
  , projectId :: Projects.ProjectId
  , title :: Text
  , keyPrefix :: Text
  , keyScope :: ApiKeyScope
  , lastIngestAt :: Maybe UTCTime
  , lastApiAt :: Maybe UTCTime
  , usageSince :: UTCTime
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromRow, HI.DecodeRow, NFData, ToRow)
  deriving (Entity) via (GenericEntity '[Schema "projects", TableName "project_api_keys", PrimaryKey "id", FieldModifiers '[CamelToSnake]] ProjectApiKey)


newProjectApiKeys :: Time :> es => Projects.ProjectId -> UUID.UUID -> Text -> ApiKeyScope -> Text -> Eff es ProjectApiKey
newProjectApiKeys projectId projectKeyUUID title keyScope keyPrefix = do
  createdAt <- Time.currentTime
  pure ProjectApiKey{id = ProjectApiKeyId projectKeyUUID, updatedAt = createdAt, deletedAt = Nothing, active = True, lastIngestAt = Nothing, lastApiAt = Nothing, usageSince = createdAt, ..}


insertProjectApiKey :: DB es => ProjectApiKey -> Eff es ()
insertProjectApiKey ProjectApiKey{..} =
  Hasql.interpExecute_
    [HI.sql| INSERT INTO projects.project_api_keys (id, created_at, updated_at, deleted_at, active, project_id, title, key_prefix, key_scope, usage_since)
           VALUES (#{id}, #{createdAt}, #{updatedAt}, #{deletedAt}, #{active}, #{projectId}, #{title}, #{keyPrefix}, #{keyScope}, #{usageSince}) |]


projectApiKeysByProjectId :: DB es => Projects.ProjectId -> Eff es [ProjectApiKey]
projectApiKeysByProjectId projectId =
  Hasql.interp
    (selectFrom @ProjectApiKey <> [HI.sql| WHERE project_id = #{projectId} |])


revokeApiKey :: (DB es, Time :> es) => ProjectApiKeyId -> Eff es Int64
revokeApiKey kid = do
  now <- Time.currentTime
  Hasql.interpScalar $ announceKeys [HI.sql| k AS (UPDATE projects.project_api_keys SET deleted_at = #{now}, active = false WHERE id = #{kid} RETURNING key_prefix) |]


-- | Narrows a full key to ingest only; any other key is left alone.
restrictToIngest :: DB es => ProjectApiKeyId -> Eff es Int64
restrictToIngest kid =
  Hasql.interpScalar
    $ announceKeys [HI.sql| k AS (UPDATE projects.project_api_keys SET key_scope = #{ScopeIngest} WHERE id = #{kid} AND key_scope = #{ScopeFull} AND active RETURNING key_prefix) |]


activateApiKey :: DB es => ProjectApiKeyId -> Eff es Int64
activateApiKey kid =
  Hasql.interpScalar
    $ announceKeys [HI.sql| k AS (UPDATE projects.project_api_keys SET deleted_at = null, active = true WHERE id = #{kid} RETURNING key_prefix) |]


getProjectApiKey :: DB es => ProjectApiKeyId -> Eff es (Maybe ProjectApiKey)
getProjectApiKey kid = Hasql.interp (selectFrom @ProjectApiKey <> [HI.sql| WHERE id = #{kid} AND active = true |])


-- | Cache-backed lookup. DB-level failures (connection refused, pool exhausted, …)
-- throw 'Hasql.HasqlException' so the caller (ultimately 'Pkg.Queue') routes the batch
-- to the DLQ; a clean @Nothing@ stays the legitimate "key not in DB" signal.
--
-- A live key whose /project/ is switched off is a different thing from a key we
-- don't know, and it is the one that needs a human: "Engine/API Prod" ingested
-- nothing for 17 days behind this @Nothing@ while its subscription kept billing.
-- The log is emitted on the cache miss, so a rejected key costs one line per key
-- per TTL rather than one per request.
--
-- A resolved key's use is stamped at most hourly per process ('Config.keyUseStamps'), so ingest
-- pays one in-memory lookup per request; a failed stamp is logged and never fails the request.
resolveApiKey :: (Effectful.Reader Config.AuthContext :> es, IOE :> es, Log :> es) => KeyUse -> Text -> Eff es (Maybe (Projects.ProjectId, ApiKeyScope))
resolveApiKey use key = HM.lookup key <$> resolveApiKeys use [key]


-- | @key@ if it may be served to browsers, else empty. 'Config.telemetryApiKey' is spliced into every
-- page, signed in or not, so only a live 'ScopeIngest' key qualifies: a full or read key, an unknown
-- key, or a failed lookup turns browser monitoring off (2026-12: a full key was served on /login).
browserTelemetryKey :: (Effectful.Reader Config.AuthContext :> es, IOE :> es, Log :> es) => Text -> Eff es Text
browserTelemetryKey "" = pure ""
browserTelemetryKey key =
  trySync (resolveApiKey UsedToIngest key) >>= \case
    Right (Just (_, ScopeIngest)) -> pure key
    r -> "" <$ Log.logAttention "TELEMETRY_API_KEY is not an ingest-only key: browser monitoring is off" ("resolved", either show (maybe "unknown key" (show . snd)) r :: Text)


-- | 'resolveApiKey' for many keys at once: every cache miss is read in one query, so a batch naming
-- thousands of distinct keys costs one round trip, not one per key.
resolveApiKeys :: (Effectful.Reader Config.AuthContext :> es, IOE :> es, Log :> es) => KeyUse -> [Text] -> Eff es (HM.HashMap Text (Projects.ProjectId, ApiKeyScope))
resolveApiKeys use keys = do
  appCtx <- Effectful.ask @Config.AuthContext
  let (wellFormed, malformed) = L.partition wellFormedApiKey (hashNub keys)
      cache = appCtx.projectKeyCache
  Metrics.count Metrics.apiKeyMalformedRefused (length malformed) []
  cached <- liftIO $ traverse (traverseToSnd (Cache.lookup cache)) wellFormed
  let misses = [k | (k, Nothing) <- cached]
  rows :: [(Text, Projects.ProjectId, ApiKeyScope, Bool)] <-
    if null misses
      then pure []
      else
        liftIO
          $ OHasql.use
            appCtx.hasqlPool
            ( Session.statement
                ()
                ( HI.interp
                    True
                    [HI.sql|
      SELECT k.key_prefix, k.project_id, k.key_scope, (p.active AND p.deleted_at IS NULL)
        FROM projects.project_api_keys k
        JOIN projects.projects p ON p.id = k.project_id
       WHERE k.key_prefix = ANY(#{V.fromList misses}) AND k.active = TRUE AND k.deleted_at IS NULL
    |]
                )
            )
          >>= either (throwIO . Hasql.HasqlException) pure
  for_ [pid | (_, pid, _, False) <- rows] \pid -> Log.logAttention "api key rejected: project is deactivated or deleted" ("project_id", pid.toText)
  let live = HM.fromList [(k, (pid, scope)) | (k, pid, scope, True) <- rows]
      unknown = filter (not . (`HM.member` live)) misses
  -- Other processes' changes arrive via 'listenKeyInvalidations'; the TTL covers a lost listener.
  -- Misses are bounded: only real keys can make a live entry, anyone can make a miss.
  liftIO do
    for_ (HM.toList live) \(k, r) -> Cache.insert' cache (Just $ TimeSpec 30 0) k (Just r)
    unless (null unknown) do
      -- 'Cache.size' walks the map, so it is read once per batch, not once per unknown key.
      whenM ((>= maxCachedKeys) <$> Cache.size cache) $ Cache.purgeExpired cache
      (kept, refused) <- (`splitAt` unknown) . (maxCachedKeys -) <$> Cache.size cache
      for_ kept \k -> Cache.insert cache k Nothing
      Metrics.count Metrics.apiKeyMissNotCached (length refused) []
  let resolved = HM.fromList [(k, r) | (k, Just (Just r)) <- cached] <> live
  unstamped <- liftIO $ filterM (fmap isNothing . Cache.lookup appCtx.keyUseStamps . (use,)) (HM.keys resolved)
  unless (null unstamped) do
    liftIO $ for_ unstamped \k -> Cache.insert appCtx.keyUseStamps (use, k) ()
    let ks = V.fromList unstamped
        stamp = case use of
          UsedToIngest -> [HI.sql| UPDATE projects.project_api_keys SET last_ingest_at = app_now() WHERE key_prefix = ANY(#{ks}) |]
          UsedForApi -> [HI.sql| UPDATE projects.project_api_keys SET last_api_at = app_now() WHERE key_prefix = ANY(#{ks}) |]
    stamped <- liftIO $ OHasql.use appCtx.hasqlPool (Session.statement () (HI.interp True stamp :: Statement () HI.RowsAffected))
    whenLeft_ stamped $ Log.logAttention "api key use was not recorded" . show @Text
  pure resolved


-- | An unknown key is cached only while 'Config.projectKeyCache' holds fewer entries than this.
maxCachedKeys :: Int
maxCachedKeys = 10_000


-- | Whether @key@ has the shape of a token 'encodeApiKeyB64' mints (@v1:@ and 92 base64 characters)
-- or minted before it (48, standard or URL-safe base64).
-- Anything else cannot match a @key_prefix@, so it is refused before it costs a lookup or a cache entry.
--
-- >>> map wellFormedApiKey ["z6YeJcRJNH0zy9JOg6ZsQzxM9GHBHdSeu+7ugOpZ9jtR94qV", "l_VeJcRJNH0zy9JOg6ZsQzxM9GHBHdSeu-7ugOpZ9jtR94qV", "", "invalid-key", "v1:AAAA", T.replicate 47 "a", T.replicate 49 "a", "00000000-0000-0000-0000-000000000000", "v1:" <> T.replicate 48 "a", T.replicate 48 "."]
-- [True,True,False,False,False,False,False,False,False,False]
wellFormedApiKey :: Text -> Bool
wellFormedApiKey key = T.length b64 == (if versioned then 92 else 48) && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ['+', '/', '=', '-', '_'])) b64
  where
    (versioned, b64) = maybe (False, key) (True,) $ T.stripPrefix secretVersion key


-- | Drop from @cache@ every key another process announced ('announceKeys'), until the connection
-- fails; the caller restarts it. Announcements sent while disconnected are lost, so each
-- (re)connect starts from an empty cache.
listenKeyInvalidations :: ByteString -> Cache.Cache Text v -> IO ()
listenKeyInvalidations connStr cache =
  Safe.handleAny (\e -> Metrics.bump Metrics.apiKeyInvalidationListenerFailed [] >> Safe.throwIO e)
    $ Safe.bracket (PG.connectPostgreSQL connStr) PG.close \conn -> do
      void $ PG.execute_ conn $ Query $ "LISTEN " <> encodeUtf8 keyInvalidationChannel
      Cache.purge cache
      forever $ Cache.delete cache . decodeUtf8 . PG.notificationData =<< PG.getNotification conn


-- | Project-only resolution for the telemetry-ingest paths (OTLP, Pub/Sub, Kafka), which
-- never reach 'Web.Auth.principalRefusal'. A 'ScopeRead' key must not ingest, so it is
-- filtered here; 'ScopeIngest'/'ScopeFull' ingest as before.
getProjectIdByApiKey :: (Effectful.Reader Config.AuthContext :> es, IOE :> es, Log :> es) => Text -> Eff es (Maybe Projects.ProjectId)
getProjectIdByApiKey = fmap (fmap fst . mfilter ((/= ScopeRead) . snd)) . resolveApiKey UsedToIngest


projectIdsByProjectApiKeys :: (Effectful.Reader Config.AuthContext :> es, IOE :> es, Log :> es) => V.Vector Text -> Eff es (V.Vector (Text, Projects.ProjectId))
projectIdsByProjectApiKeys projectKeys = do
  resolved <- resolveApiKeys UsedToIngest (V.toList projectKeys)
  pure $ V.mapMaybe (\k -> (k,) . fst <$> mfilter ((/= ScopeRead) . snd) (HM.lookup k resolved)) projectKeys


-- | The keys that can never ingest: absent, revoked, read-only, or on a deleted or inactive
-- project. Reads the database directly; 'projectKeyCache' holds negative entries, so a
-- cached miss cannot tell a dead key from one that has since been created.
deadApiKeys :: DB es => [Text] -> Eff es [Text]
deadApiKeys keys =
  map HI.getOneColumn
    <$> Hasql.interp
      [HI.sql|
      SELECT u.key_prefix FROM unnest(#{V.fromList keys}::text[]) AS u(key_prefix)
       WHERE NOT EXISTS (
         SELECT 1 FROM projects.project_api_keys k JOIN projects.projects p ON p.id = k.project_id
          WHERE k.key_prefix = u.key_prefix AND k.key_scope <> #{ScopeRead} AND k.active AND k.deleted_at IS NULL AND p.active AND p.deleted_at IS NULL) |]


-- | AES256-CTR; symmetric, so 'decryptAPIKey' is the same function.
encryptAPIKey :: ByteString -> ByteString -> ByteString
encryptAPIKey key = Cipher.ctrCombine ctx Cipher.nullIV
  where
    ctx :: AES256
    ctx = throwCryptoError $ Cipher.cipherInit key


-- | @decryptAPIKey secretKey ciphertext@ — inverse of 'encryptAPIKey'.
decryptAPIKey :: ByteString -> ByteString -> ByteString
decryptAPIKey = encryptAPIKey


-- | Retire the pre-v1 AES-256-CTR null-IV ciphertexts. They all shared one keystream, which any
-- legacy key's (id, token) pair gave away. A key whose token is still its id's encryption gets a
-- fresh id (the token its holders use keeps matching @key_prefix@), and each git PAT is re-sealed
-- with 'encryptSecret'. Idempotent; yields (keys re-identified, PATs re-sealed, PATs left unreadable).
retireLegacyCtr :: (DB es, UUIDEff.UUIDEff :> es) => ByteString -> Eff es (Int, Int, Int)
retireLegacyCtr secret = do
  keys :: [(UUID.UUID, Text)] <- Hasql.interp [HI.sql| SELECT id, key_prefix FROM projects.project_api_keys WHERE key_prefix NOT LIKE 'v1:%' |]
  let derived = V.fromList [kid | (kid, tok) <- keys, legacyPlain tok == Just (UUID.toASCIIBytes kid)]
  unless (V.null derived) $ Hasql.interpExecute_ [HI.sql| UPDATE projects.project_api_keys SET id = gen_random_uuid() WHERE id = ANY(#{derived}) |]
  pats <- forM [[HI.sql|projects.git_credentials|], [HI.sql|projects.git_sync|]] \table -> do
    rows :: [(UUID.UUID, Text)] <- Hasql.interp [HI.sql| SELECT id, access_token FROM ^{table} WHERE access_token NOT LIKE 'v1:%' |]
    (,length rows) . sum <$> forM rows \(rid, old) -> flip (maybe $ pure 0) (legacyPlain old) \plain ->
      whenRightM 0 (encryptSecret secret plain) \sealed -> Hasql.interpExecute [HI.sql| UPDATE ^{table} SET access_token = #{sealed} WHERE id = #{rid} AND access_token = #{old} |]
  let sealed = fromIntegral $ sum (map fst pats)
  pure (V.length derived, sealed, sum (map snd pats) - sealed)
  where
    legacyPlain = fmap (decryptAPIKey secret) . rightToMaybe . B64.decodeBase64Untyped . encodeUtf8


data SecretError = EmptySecret | InvalidSecretKey | InvalidSecretEnvelope | SecretAuthenticationFailed
  deriving stock (Eq, Generic, Show)
  deriving anyclass (Exception)


-- | Authenticated storage for provider tokens, with one fresh nonce per secret.
--
-- >>> let key = BS.replicate 32 7
-- >>> sealed <- seal key "provider-token"
-- >>> (sealed >>= decryptSecret key) == Right "provider-token"
-- True
-- >>> seal key ""
-- Left EmptySecret
-- >>> seal "short" "provider-token"
-- Left InvalidSecretKey
-- >>> sealed >>= decryptSecret (BS.replicate 32 8)
-- Left SecretAuthenticationFailed
-- >>> decryptSecret key "v1:AAAA"
-- Left InvalidSecretEnvelope
encryptSecret :: UUIDEff.UUIDEff :> es => ByteString -> ByteString -> Eff es (Either SecretError Text)
encryptSecret key plaintext = do
  nonce <- UUIDEff.genUUID
  pure do
    when (BS.null plaintext) $ Left EmptySecret
    let iv = toStrict $ UUID.toByteString nonce
    cipher <- secretCipher key iv
    let (tag, ciphertext) = Cipher.aeadSimpleEncrypt cipher (encodeUtf8 secretVersion :: ByteString) plaintext 16
    pure $ secretVersion <> B64T.extractBase64 (B64.encodeBase64 $ iv <> BA.convert tag <> ciphertext)


decryptSecret :: ByteString -> Text -> Either SecretError ByteString
decryptSecret key encoded = do
  body <- maybeToRight InvalidSecretEnvelope $ T.stripPrefix secretVersion encoded
  payload <- first (const InvalidSecretEnvelope) $ B64.decodeBase64Untyped $ encodeUtf8 body
  unless (BS.length payload > 32) $ Left InvalidSecretEnvelope
  let (iv, rest) = BS.splitAt 16 payload
      (tag, ciphertext) = BS.splitAt 16 rest
  cipher <- secretCipher key iv
  maybeToRight SecretAuthenticationFailed $ Cipher.aeadSimpleDecrypt cipher (encodeUtf8 secretVersion :: ByteString) ciphertext (Cipher.AuthTag $ BA.convert tag)


secretVersion :: Text
secretVersion = "v1:"


secretCipher :: ByteString -> ByteString -> Either SecretError (Cipher.AEAD AES256)
secretCipher key iv = do
  cipher <- first (const InvalidSecretKey) $ eitherCryptoError $ Cipher.cipherInit key
  first (const InvalidSecretEnvelope) $ eitherCryptoError $ Cipher.aeadInit Cipher.AEAD_GCM cipher iv


-- $setup
-- >>> :set -XOverloadedStrings
-- >>> import Data.ByteString qualified as BS
-- >>> import Data.Text (Text)
-- >>> import Data.UUID qualified as UUID
-- >>> import Data.Effectful.UUID qualified as UUIDEff
-- >>> import Effectful qualified as Eff
-- >>> let seal :: BS.ByteString -> BS.ByteString -> IO (Either SecretError Text); seal key = Eff.runEff . UUIDEff.runStaticUUID [UUID.nil] . encryptSecret key


-- | Encrypt a random UUID with the project's secret via authenticated AES-256-GCM (one fresh
-- nonce per key), @v1:@-prefixed — the one-shot token shown to the user and stored in
-- @key_prefix@. Unlike the former AES-CTR-with-null-IV, the token can't be derived from a known
-- key id, so a leaked id no longer yields the bearer. Legacy (unprefixed) tokens keep working:
-- lookup is a @key_prefix@ string match (format-agnostic), never a decryption of the token.
--
-- >>> import Effectful qualified as Eff
-- >>> import Data.Effectful.UUID qualified as UUIDEff
-- >>> import Data.UUID qualified as UUID
-- >>> let key = decodeUtf8 (BS.replicate 32 7) :: Text; u = UUID.nil
-- >>> tok <- Eff.runEff . UUIDEff.runStaticUUID [UUID.nil] $ encodeApiKeyB64 key u
-- >>> (decryptSecret (encodeUtf8 key) tok >>= maybeToRight InvalidSecretEnvelope . UUID.fromASCIIBytes) == Right u
-- True
-- >>> wellFormedApiKey tok
-- True
encodeApiKeyB64 :: UUIDEff.UUIDEff :> es => Text -> UUID.UUID -> Eff es Text
encodeApiKeyB64 secret keyUUID =
  either (error . ("encodeApiKeyB64: " <>) . show) identity <$> encryptSecret (encodeUtf8 secret) (encodeUtf8 $ UUID.toText keyUUID)
