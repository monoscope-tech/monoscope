{-# LANGUAGE NoFieldSelectors #-}

-- | Effectful effect for hasql database sessions.
module Data.Effectful.Hasql (
  Hasql (..),
  HasqlException (..),
  SqlSource (..),
  SecuredSql (..),
  isTransientHasqlError,
  isTransientException,
  isQueryCanceledException,
  failureMessage,
  isStatementRefusal,
  transientBackoffMicros,
  readBudgetMicros,
  retryTransientLoop,
  retryTransientEff,
  isDeadlockError,
  isLockTimeout,
  isUniqueViolation,
  runHasqlPool,
  slotTimefusion,
  boundTimefusion,
  use,
  statement,
  transaction,
  labeledSession,
  labeledTransaction,
  interp,
  interpUser,
  userQueryOrigin,
  isQueryRejection,
  interpTimefusion,
  interpOne,
  interpScalar,
  interpOneJson,
  interpOneOrThrow,
  interpOneJsonOrThrow,
  interpExecute,
  interpExecute_,
  queryTx,
  oneTx,
  executeTx,
  withHasqlTimefusion,

  -- * Test clock
  TestClock,
  newTestClock,
  advanceTime,
  setTestTime,
  getTestTime,
  runMutableTime,
  runHasqlPoolSynced,
) where

import Control.Concurrent.QSem (QSem, signalQSem, waitQSem)
import Control.Exception (ErrorCall (..), bracket_)
import Control.Exception.Annotated qualified as Ann
import Control.Monad.Except (catchError, throwError)
import Data.Aeson qualified as AE
import Data.Aeson.Key qualified as AEK
import Data.Effectful.Sleep (Sleep, monotonicMicros, runSleep, sleepMicros)
import Data.HashMap.Strict qualified as HM
import Data.Text qualified as T
import Data.Text.Display (Display)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, defaultTimeLocale, formatTime)
import Database.PostgreSQL.Simple.Newtypes (Aeson (..))
import Deriving.Aeson qualified as DAE
import Deriving.Aeson.Stock qualified as DAE
import Effectful
import Effectful.Dispatch.Dynamic (interpose, interpret, send)
import Effectful.Exception qualified as EE
import Effectful.Labeled (Labeled (..), labeled)
import Effectful.Log (Log)
import Effectful.Time (Time (..))
import GHC.Clock (getMonotonicTime)
import Hasql.Errors (IsError (..), ServerError (..), SessionError (..), StatementError (..), toDetailedText)
import Hasql.Interpolate qualified as HI
import Hasql.Pool (UsageError (..))
import Hasql.Session (Session)
import Hasql.Session qualified as Session
import Hasql.Statement (Statement)
import Hasql.Transaction qualified as Tx
import Hasql.Transaction.Sessions qualified as TxS
import Language.Haskell.TH.Syntax qualified as THS
import OpenTelemetry.Attributes (Attribute, toAttribute)
import OpenTelemetry.Context qualified as Ctx
import OpenTelemetry.Context.ThreadLocal qualified as CtxTL
import OpenTelemetry.Instrumentation.Hasql (TracedPool)
import OpenTelemetry.Instrumentation.Hasql qualified as OHasql
import OpenTelemetry.Trace.Core qualified as Trace
import Pkg.Deriving (WrappedEnumSC (..))
import Relude
import System.Logging qualified as Log
import Text.Show (showString, showsPrec)
import UnliftIO qualified
import Web.HttpApiData (FromHttpApiData, ToHttpApiData (..))


-- | Which store a statement runs on. One spelling serves the JSON tag, the @db_source@
-- query parameter and dashboard YAML.
--
-- >>> import Data.Text.Display (display)
-- >>> map display [SqlPostgres, SqlTimefusion]
-- ["postgres","timefusion"]
data SqlSource = SqlPostgres | SqlTimefusion
  deriving stock (Eq, Generic, Ord, Read, Show, THS.Lift)
  deriving anyclass (NFData)
  deriving (AE.FromJSON, AE.ToJSON, Display, FromHttpApiData, ToHttpApiData) via WrappedEnumSC 'Nothing "Sql" SqlSource


data SecuredSql = SecuredSql
  { source :: SqlSource
  , statement :: Text
  }
  deriving stock (Eq, Generic, Show, THS.Lift)
  deriving anyclass (NFData)
  deriving (AE.ToJSON) via DAE.Snake SecuredSql


-- | Also reads the bare-string SQL that dashboards exported to Git before 0119 gave it a source,
-- routed as that migration did: TimeFusion, but Postgres for the endpoint variables reading
-- @apis.endpoints@. Without it every such repository failed its import on every sync.
--
-- >>> map (AE.decode @SecuredSql) ["\"SELECT 1\"", "\"SELECT host FROM apis.endpoints\"", "{\"source\":\"postgres\",\"statement\":\"SELECT 2\"}"]
-- [Just (SecuredSql {source = SqlTimefusion, statement = "SELECT 1"}),Just (SecuredSql {source = SqlPostgres, statement = "SELECT host FROM apis.endpoints"}),Just (SecuredSql {source = SqlPostgres, statement = "SELECT 2"})]
instance AE.FromJSON SecuredSql where
  parseJSON = \case
    AE.String sql -> pure $ SecuredSql (bool SqlTimefusion SqlPostgres ("apis.endpoints" `T.isInfixOf` sql)) sql
    v -> coerce <$> AE.parseJSON @(DAE.Snake SecuredSql) v


data Hasql :: Effect where
  UseSession :: Session a -> Hasql m (Either UsageError a)
  -- | Run a single Statement so the instrumentation wrapper can attach
  -- db.statement / db.operation.name (plus the given attributes) to the span.
  UseStatement :: HM.HashMap Text Attribute -> params -> Statement params a -> Hasql m (Either UsageError a)
  -- | Run an opaque Session under a caller-chosen span name + extra attributes.
  -- Use for transactions and multi-statement scripts where SQL can't be auto-extracted.
  UseLabeledSession :: Text -> HM.HashMap Text Attribute -> Session a -> Hasql m (Either UsageError a)


type instance DispatchOf Hasql = 'Dynamic


newtype HasqlException = HasqlException UsageError


-- Parameter values can contain an entire ingestion batch. Keep the typed error
-- for classification, but render its SQL template and diagnostics without them.
instance Show HasqlException where
  showsPrec _ = showString . displayException


instance Exception HasqlException where
  displayException (HasqlException ue) = case ue of
    AcquisitionTimeoutUsageError -> "Hasql: pool acquisition timeout"
    ConnectionUsageError e -> "Hasql connection error: " <> toString (toDetailedText e)
    SessionUsageError (StatementSessionError total index template _ prepared err) ->
      "Hasql statement error (statement "
        <> show (index + 1)
        <> "/"
        <> show total
        <> ", prepared="
        <> show prepared
        <> "):\n"
        <> toString template
        <> "\n"
        <> toString (toDetailedText err)
    SessionUsageError e -> "Hasql session error: " <> toString (toDetailedText e)


-- | True for transient infra failures (acquisition timeout, dropped connection,
-- or a database temporarily refusing work during startup/deployment).
-- ConnectionUsageError is *always* transient: the server never saw the row, so
-- it can't be a data/poison fault — hasql's IsError.isTransient returns False
-- for the free-form @OtherConnectionError@ bucket (e.g. "the database system
-- is starting up"), which previously caused the bisector to log
-- POISON_ROW_DROPPED and silently drop logs when TF/PG was restarting.
--
-- >>> isTransientUsageError AcquisitionTimeoutUsageError
-- True
--
-- >>> let tfPoolExhausted msg = SessionUsageError (ScriptSessionError "q" (ServerError "XX000" msg Nothing Nothing Nothing))
-- >>> isTransientUsageError (tfPoolExhausted "Resources exhausted: Additional allocation failed for ExternalSorter[0]")
-- True
-- >>> isTransientUsageError (tfPoolExhausted "Arrow error: invalid UTF-8")
-- False
--
-- A driver error is hasql giving up on a connection mid-statement (cleanup after an
-- interruption failed when TF restarted under it). As with a reset connection, a retry is the
-- recovery; a replayed ingest batch is deduplicated by TF:
--
-- >>> isTransientUsageError (SessionUsageError (DriverSessionError "Failed to clean up after interruption"))
-- True
isTransientUsageError :: UsageError -> Bool
isTransientUsageError = \case
  AcquisitionTimeoutUsageError; ConnectionUsageError _; SessionUsageError DriverSessionError{} -> True
  SessionUsageError e -> isTransient e || emptySqlState e
  where
    -- A real PG/TimescaleDB execution error always carries a 5-char SQLSTATE.
    -- An empty code is what pgdog / datafusion-postgres emit when a backend
    -- connection is reset or a statement can't be routed mid-flight — an infra
    -- fault wearing a server-error costume. hasql buckets every
    -- StatementSessionError as non-transient, so without this the dual-write
    -- retry treats the reset as poison and dead-letters writable data (the
    -- 2026-06-21 DLQ flood). Same incident class as ConnectionUsageError above.
    emptySqlState = \case
      StatementSessionError _ _ _ _ _ (ServerStatementError err) -> transientServerError err
      ScriptSessionError _ err -> transientServerError err
      _ -> False
    -- An empty code is infra (see above). SQLSTATE 57P03 is PostgreSQL's
    -- cannot-connect-now response and is emitted by TimeFusion while its early
    -- listener owns the port. During graceful replacement the ready process
    -- returns the same retry contract as an XX000 ApiError with a distinctive
    -- message. Both are bounded deployment states, so writes must wait for the
    -- replacement rather than going directly to the DLQ.
    --
    -- TimeFusion's momentary query-pool
    -- exhaustion arrives as XX000 with a distinctive message: the pool is
    -- shared process-wide and its sort reservations are unspillable, so a
    -- burst of concurrent widgets can starve one query that succeeds seconds
    -- later — the siblings holding the pool are themselves short-lived, which
    -- is what makes waiting the whole fix (same predicate as the chart path's
    -- retryOnPoolExhaustion; here it reaches the log explorer's
    -- retryTransientEff site).
    transientServerError (ServerError code message _ _ _) =
      code
        == ""
        || code
        == "57P03"
        || ( code
               == "XX000"
               && any
                 (`T.isInfixOf` message)
                 [ "Resources exhausted"
                 , "Not enough memory to continue external sort"
                 , "TimeFusion is draining for deployment; retry on the replacement"
                 ]
           )


isTransientHasqlError :: HasqlException -> Bool
isTransientHasqlError (HasqlException ue) = isTransientUsageError ue


-- | Exported so callers stop repeating @maybe False isTransientHasqlError . fromException@.
--
-- Matches @AnnotatedException HasqlException@: every retry site sits outside a
-- 'Ann.checkpoint', so a plain 'fromException' returns Nothing and the retry never fires.
-- The instance's second clause matches a bare 'HasqlException', so this covers both.
--
-- >>> isTransientException (toException (HasqlException AcquisitionTimeoutUsageError))
-- True
--
-- >>> isTransientException (toException (Ann.AnnotatedException [] (HasqlException AcquisitionTimeoutUsageError)))
-- True
isTransientException :: SomeException -> Bool
isTransientException = maybe False (isTransientHasqlError . Ann.exception) . fromException @(Ann.AnnotatedException HasqlException)


-- | The server refused the statement with an error code that is not transient: rerunning the same
-- rows fails the same way, so a batch is worth splitting to find them. A lost connection is not one.
isStatementRefusal :: SomeException -> Bool
isStatementRefusal e = not (isTransientException e) && any (isJust . serverErrorCode . Ann.exception) (fromException @(Ann.AnnotatedException HasqlException) e)


-- | PostgreSQL query cancellation (SQLSTATE 57014). The bounded TimeFusion
-- evidence scan normally reaches this through its server-side statement timeout,
-- so the optional sweep should defer instead of retrying the enclosing job.
-- Matches both bare and tracing-annotated 'HasqlException' values.
--
-- >>> let timeout = HasqlException (SessionUsageError (ScriptSessionError "select 1" (ServerError "57014" "statement timeout" Nothing Nothing Nothing)))
-- >>> isQueryCanceledException (toException timeout)
-- True
-- >>> isQueryCanceledException (toException (Ann.AnnotatedException [] timeout))
-- True
isQueryCanceledException :: SomeException -> Bool
isQueryCanceledException = maybe False ((== Just "57014") . serverErrorCode . Ann.exception) . fromException @(Ann.AnnotatedException HasqlException)


-- | The server's refusal of a failed statement, if the error carries one — the nested walk
-- shared by the by-code predicates below (Nothing for connection/acquisition faults).
serverError :: HasqlException -> Maybe ServerError
serverError (HasqlException ue) = case ue of
  SessionUsageError (StatementSessionError _ _ _ _ _ (ServerStatementError err)) -> Just err
  SessionUsageError (ScriptSessionError _ err) -> Just err
  _ -> Nothing


serverErrorCode :: HasqlException -> Maybe Text
serverErrorCode = fmap (\(ServerError code _ _ _ _) -> code) . serverError


-- | Why a read failed, in words a caller can act on: the server's message, else the exception
-- without its annotations, whose display opens with "! AnnotatedException !".
--
-- >>> let refused = HasqlException (SessionUsageError (ScriptSessionError "select 1" (ServerError "57014" "canceling statement\ndue to statement timeout" Nothing Nothing Nothing)))
-- >>> failureMessage (toException (Ann.AnnotatedException [] refused))
-- "canceling statement due to statement timeout"
-- >>> failureMessage (toException (Ann.AnnotatedException [] (ErrorCall "boom")))
-- "boom"
failureMessage :: SomeException -> Text
failureMessage e = maybe (toText $ displayException inner) (\(ServerError _ msg _ _ _) -> unwords (words msg)) (serverError =<< fromException inner)
  where
    inner = maybe e Ann.exception (fromException @(Ann.AnnotatedException SomeException) e)


-- | Deadlock detected (SQLSTATE 40P01) — safe to retry the whole transaction.
isDeadlockError :: HasqlException -> Bool
isDeadlockError = (== Just "40P01") . serverErrorCode


-- | Statement canceled by lock_timeout (SQLSTATE 55P03) — an expected, self-healing
-- skip for opportunistic writers gated behind SET LOCAL lock_timeout (e.g. session-backfill),
-- not a page-worthy fault. Callers treat it like a no-op, not an error.
isLockTimeout :: HasqlException -> Bool
isLockTimeout = (== Just "55P03") . serverErrorCode


-- | Unique-constraint violation (SQLSTATE 23505) — lets a handler turn a losing
-- concurrent insert into a friendly message instead of a raw 500.
isUniqueViolation :: HasqlException -> Bool
isUniqueViolation = (== Just "23505") . serverErrorCode


-- | Each DB span also carries @db.client.connection.wait_time@ (seconds): the span wraps the
-- pool checkout, so a 20 ms lookup that waited 1.5 s for a connection read as a 1.5 s slow
-- query (#803) with nothing to tell the two apart.
runHasqlPool :: IOE :> es => TracedPool -> Eff (Hasql ': es) a -> Eff es a
runHasqlPool pool = interpret \_ -> liftIO . onPool pool


-- | Every TimeFusion statement of @act@ holds a permit of @slots@ while it runs on @pool@. It runs
-- here rather than passing on to an enclosing handler, so a nested call never takes a second permit.
-- | Every TimeFusion statement in @act@ gets a deadline TimeFusion enforces, so a caller that gives up (an MCP tool call)
-- stops the query too instead of leaving it running to TimeFusion's 90s cap. TimeFusion has no RESET; @0@ restores its
-- default, on failure as well, so the pooled connection carries nothing to its next user.
boundTimefusion :: Labeled "timefusion" Hasql :> es => Int -> Eff es a -> Eff es a
boundTimefusion millis = interpose @(Labeled "timefusion" Hasql) \_ (Labeled op) -> send $ Labeled @"timefusion" $ case op of
  UseSession s -> UseSession (bounded s)
  UseLabeledSession name attrs s -> UseLabeledSession name attrs (bounded s)
  UseStatement attrs params st -> UseLabeledSession "bounded statement" attrs (bounded $ Session.statement params st)
  where
    restore = Session.script "SET statement_timeout = 0"
    bounded :: Session a -> Session a
    bounded s = Session.script ("SET statement_timeout = " <> show millis) *> catchError (s <* restore) (\e -> restore *> throwError e)


slotTimefusion :: (IOE :> es, Labeled "timefusion" Hasql :> es) => QSem -> TracedPool -> Eff es a -> Eff es a
slotTimefusion slots pool = interpose @(Labeled "timefusion" Hasql) \_ (Labeled op) -> liftIO $ bracket_ (waitQSem slots) (signalQSem slots) (onPool pool op)


onPool :: TracedPool -> Hasql m a -> IO a
onPool pool = \case
  UseSession s -> waited \pre -> OHasql.use pool (pre *> s)
  UseStatement xs p st -> waited \pre -> uncurry (OHasql.useSession pool) ((<> xs) <$> statementSpan pool st) (pre *> Session.statement p st)
  UseLabeledSession n xs s -> waited \pre -> OHasql.useSession pool n xs (pre *> s)
  where
    waited run = do
      start <- getMonotonicTime
      run $ liftIO do
        acquired <- getMonotonicTime
        traverse_ (\sp -> Trace.addAttribute sp "db.client.connection.wait_time" (acquired - start)) . Ctx.lookupSpan =<< CtxTL.getContext


-- | The span name and attributes 'OHasql.useStatement' gives a statement.
statementSpan :: TracedPool -> Statement p a -> (Text, HM.HashMap Text Attribute)
statementSpan pool st = (fromMaybe "hasql.statement" op <> foldMap (" " <>) (OHasql.saDbName (OHasql.poolAttrs pool)), HM.fromList $ ("db.statement", toAttribute sql) : [("db.operation.name", toAttribute o) | Just o <- [op]])
  where
    sql = OHasql.extractStatementSql st
    op = OHasql.extractOperationName sql


-- | Run a `Session`, throwing `HasqlException` on `UsageError`. Mirrors
-- `Hasql.Pool.use` — opaque sessions get the generic `hasql.session <db>` span.
use :: Hasql :> es => Session a -> Eff es a
use s = send (UseSession s) >>= throwUsage


statement :: Hasql :> es => params -> Statement params a -> Eff es a
statement p st = send (UseStatement mempty p st) >>= throwUsage


-- | Run a `hasql-interpolate` `Sql` value as a prepared statement.
interp :: (HI.DecodeResult a, Hasql :> es) => HI.Sql -> Eff es a
interp s = statement () (HI.interp True s)


-- | 'interp' for SQL a user wrote: the log explorer's KQL and secured user SQL. Its span is
-- tagged with 'userQueryOrigin', so a statement refused for what it says files no runtime issue.
-- Chart widgets run on postgresql-simple and are not tagged.
interpUser :: (HI.DecodeResult a, Hasql :> es) => HI.Sql -> Eff es a
interpUser s = send (UseStatement (one (toAttribute <$> userQueryOrigin)) () (HI.interp True s)) >>= throwUsage


throwUsage :: Either UsageError a -> Eff es a
throwUsage = either (EE.throwIO . HasqlException) pure


userQueryOrigin :: (Text, Text)
userQueryOrigin = ("monoscope.query.origin", "user")


-- | A statement the database refused for what it says rather than because it failed: SQLSTATE
-- classes 22 (data) and 42 (syntax or access), and the planner and cast errors TimeFusion
-- reports as XX000. On a user's query that is their mistake, answered with a 4xx.
--
-- >>> map (uncurry isQueryRejection) [("XX000", "XX000: Arrow error: Cast error: Cannot cast string 'x' to value of Float32 type"), ("42703", "column \"ur\" does not exist"), ("22P02", "invalid input syntax for type double precision")]
-- [True,True,True]
-- >>> map (uncurry isQueryRejection) [("XX000", "Resources exhausted: too many concurrent heavy queries"), ("57014", "canceling statement due to statement timeout"), ("", ": ")]
-- [False,False,False]
isQueryRejection :: Text -> Text -> Bool
isQueryRejection code msg =
  (T.take 2 code `elem` ["22", "42"])
    || (code == "XX000" && any (`T.isInfixOf` msg) ["Arrow error: Cast error", "Schema error", "Error during planning", "SQL error"])


-- | Unprepared: TimeFusion plans named prepared statements before seeing parameters, missing
-- partition pruning and cache admission.
interpTimefusion :: (HI.DecodeResult a, Labeled "timefusion" Hasql :> es) => HI.Sql -> Eff es a
interpTimefusion = withHasqlTimefusion . statement () . HI.interp False


-- | Run a query expecting at most one row.
interpOne :: (HI.DecodeRow a, Hasql :> es) => HI.Sql -> Eff es (Maybe a)
interpOne s = listToMaybe <$> interp s


-- | A statement that always yields exactly one value, e.g. @SELECT count(*)@.
interpScalar :: (HI.DecodeField a, Hasql :> es) => HI.Sql -> Eff es a
interpScalar = fmap (HI.getOneColumn . HI.getOneRow) . interp


-- | Decode a single JSON column, dropping both wrappers the call sites repeat.
-- The decoder comes from @Pkg.DeriveUtils@'s @Aeson@ instance, so the constraint
-- is stated rather than imported — this module stays free of that dependency.
interpOneJson :: (HI.DecodeRow (HI.OneColumn (Aeson a)), Hasql :> es) => HI.Sql -> Eff es (Maybe a)
interpOneJson s = fmap (\(HI.OneColumn (Aeson value)) -> value) <$> interpOne s


-- | Demand a row the caller cannot proceed without. @what@ names the read or
-- write, so the failure says which statement returned nothing.
orThrow :: Text -> Eff es (Maybe a) -> Eff es a
orThrow what = (>>= maybe (EE.throwIO $ ErrorCall $ toString what <> " returned no row") pure)


interpOneOrThrow :: (HI.DecodeRow a, Hasql :> es) => Text -> HI.Sql -> Eff es a
interpOneOrThrow what = orThrow what . interpOne


interpOneJsonOrThrow :: (HI.DecodeRow (HI.OneColumn (Aeson a)), Hasql :> es) => Text -> HI.Sql -> Eff es a
interpOneJsonOrThrow what = orThrow what . interpOneJson


-- | Run a query inside a transaction. The 'interp' family, for 'Tx.Transaction'.
queryTx :: HI.DecodeResult a => HI.Sql -> Tx.Transaction a
queryTx = Tx.statement () . HI.interp True


-- | Run a transactional query expecting exactly one row.
oneTx :: HI.DecodeRow a => HI.Sql -> Tx.Transaction a
oneTx = fmap HI.getOneRow . queryTx


-- | Run a transactional INSERT/UPDATE/DELETE, discarding the row count.
executeTx :: HI.Sql -> Tx.Transaction ()
executeTx s = void (queryTx s :: Tx.Transaction HI.RowsAffected)


-- | Run an INSERT/UPDATE/DELETE and return the number of rows affected.
interpExecute :: Hasql :> es => HI.Sql -> Eff es Int64
interpExecute s = HI.getRowsAffected <$> interp s


-- | Run an INSERT/UPDATE/DELETE, discarding the row count.
interpExecute_ :: Hasql :> es => HI.Sql -> Eff es ()
interpExecute_ s = void $ interpExecute s


-- | Abort any write transaction left @idle in transaction@ for >60s, releasing
-- every lock it holds. @statement_timeout@ does NOT cover this state — a txn
-- whose last statement finished but never COMMITted (client/pooler orphaned it)
-- holds its locks indefinitely and wedges the whole table (outage 2026-07-06,
-- where a stalled backfill blocked every enrichment writer). Only writes take
-- row/table locks, so read-only txns are left untouched. Runs on the main PG
-- pool only; TF writes never use 'transaction'.
guardWriteTx :: TxS.Mode -> Tx.Transaction a -> Tx.Transaction a
guardWriteTx TxS.Write tx = Tx.sql "SET LOCAL idle_in_transaction_session_timeout = '60s'" >> tx
guardWriteTx TxS.Read tx = tx


transaction :: Hasql :> es => TxS.IsolationLevel -> TxS.Mode -> Tx.Transaction a -> Eff es a
transaction iso mode tx = use (TxS.transaction iso mode (guardWriteTx mode tx))


-- | Like 'session' but carries a caller-chosen span name + extra attributes.
labeledSession :: Hasql :> es => Text -> HM.HashMap Text Attribute -> Session a -> Eff es a
labeledSession name attrs s =
  send (UseLabeledSession name attrs s) >>= either (EE.throwIO . HasqlException) pure


-- | Like 'transaction' but tags the span with a name describing the unit of work.
labeledTransaction
  :: Hasql :> es
  => Text -> TxS.IsolationLevel -> TxS.Mode -> Tx.Transaction a -> Eff es a
labeledTransaction name iso mode tx = labeledSession name mempty (TxS.transaction iso mode (guardWriteTx mode tx))


withHasqlTimefusion :: Labeled "timefusion" Hasql :> es => Eff (Hasql ': es) a -> Eff es a
withHasqlTimefusion = labeled @"timefusion" @Hasql


-- | Exponential backoff schedule shared by the write ('retryHasqlWrite') and
-- read ('retryTransientEff') retry loops: 100ms, 200ms, 400ms … capped at 5s.
-- The exponent is capped before multiplying: past attempt ~47 the product overflows
-- 'Int' and would sleep a negative (zero) delay.
--
-- >>> map transientBackoffMicros [1, 2, 7, 48, 100]
-- [100000,200000,5000000,5000000,5000000]
transientBackoffMicros :: Int -> Int
transientBackoffMicros attempt = min 5000000 (100000 * 2 ^ min 6 (attempt - 1))


-- | Read-side retry deadline, long enough to cover a brief database restart while
-- keeping a failed read well below the ingestion write budgets.
readBudgetMicros :: Int
readBudgetMicros = 2_000_000


-- | Retry @act@ on transient Hasql errors with exponential backoff
-- ('transientBackoffMicros') until the next backoff would end more than
-- @budgetMicros@ after the first attempt — a deadline, so slow failures are
-- bounded too, not just the sleeps between them. Yields the last exception once
-- the budget is spent or the error is non-transient. @msg@/@key@/@label@ shape
-- the retry log line so the write and read wrappers keep distinct log identities.
retryTransientLoop :: (IOE :> es, Log :> es, Sleep :> es) => Int -> Text -> Text -> Text -> Eff es a -> Eff es (Either SomeException a)
retryTransientLoop budgetMicros msg key label act = do
  start <- monotonicMicros
  let go attempt =
        UnliftIO.tryAny act >>= \case
          Right a -> pure (Right a)
          Left e -> do
            elapsed <- subtract start <$> monotonicMicros
            let delayMicros = transientBackoffMicros attempt
                context = AE.object [AEK.fromText key AE..= label, "attempt" AE..= attempt, "elapsed_us" AE..= elapsed, "budget_us" AE..= budgetMicros, "backoff_us" AE..= delayMicros, "error" AE..= show @Text e]
            -- A retry is expected while TimeFusion or a pooler restarts; only an error that outlasts the budget needs a person.
            if
              | not (isTransientException e) -> pure (Left e)
              | elapsed + delayMicros <= budgetMicros -> Log.logWarn msg context >> sleepMicros delayMicros >> go (attempt + 1)
              | otherwise -> Left e <$ Log.logAttention "Transient database error outlasted its retry budget" context
  go 1


-- | Retry a read action on transient Hasql errors (dropped connection, empty
-- SQLSTATE from a pgdog/pgwire reset — see 'Data.Effectful.Hasql.isTransientUsageError')
-- with the same 100ms→5s backoff as 'retryHasqlWrite'. Rethrows the final
-- exception when the budget is exhausted or the error is non-transient, so the
-- caller's existing catch still routes the batch to the DLQ as the last resort.
-- Guards the per-batch project-id / cache lookups that previously dead-lettered
-- a whole batch on a single connection blip (the 2026-06-21 DLQ flood).
retryTransientEff :: (IOE :> es, Log :> es) => Int -> Text -> Eff es a -> Eff es a
retryTransientEff budgetMicros op act =
  either UnliftIO.throwIO pure =<< runSleep (retryTransientLoop budgetMicros "retryTransientEff: transient read error, retrying" "op" op (raise act))


-- Mutable test clock for unified time testing.
--
-- Provides a controllable, advanceable clock backed by an 'IORef UTCTime'.
-- In tests, use 'runMutableTime' instead of 'runFrozenTime' to get a clock
-- that can be fast-forwarded with 'advanceTime'.
--
-- The companion migration 0094_app_now_function.sql defines a PostgreSQL
-- @app_now()@ that reads the @app.current_time@ GUC. 'runHasqlPoolSynced' pushes
-- the clock into that GUC before every Session, so triggers and stored
-- procedures see the same clock as the Haskell effect. 'Pkg.TestUtils' wires it
-- for all test DB access, which is why time-sensitive SQL in specs already
-- observes 'advanceTime'.

newtype TestClock = TestClock (IORef UTCTime)


newTestClock :: UTCTime -> IO TestClock
newTestClock t = TestClock <$> newIORef t


advanceTime :: TestClock -> NominalDiffTime -> IO ()
advanceTime (TestClock ref) dt = modifyIORef' ref (addUTCTime dt)


setTestTime :: TestClock -> UTCTime -> IO ()
setTestTime (TestClock ref) = writeIORef ref


getTestTime :: TestClock -> IO UTCTime
getTestTime (TestClock ref) = readIORef ref


-- | 'MonotonicTime' stays on the real clock; only 'CurrentTime' is controllable.
runMutableTime :: IOE :> es => TestClock -> Eff (Time ': es) a -> Eff es a
runMutableTime clock = interpret $ \_ -> \case
  CurrentTime -> liftIO $ getTestTime clock
  MonotonicTime -> liftIO getMonotonicTime


-- | Hasql twin of 'runHasqlPool' that pushes the test clock into the
-- @app.current_time@ GUC before each Session. Use in tests that exercise
-- triggers / stored procedures going through @app_now()@. The setting is
-- session-scoped (@is_local=false@) so it survives the auto-commit boundary
-- between the @SET@ and the user's Session, but every call re-sets it so
-- the pool may freely rotate connections without contaminating tests.
runHasqlPoolSynced :: forall es a. IOE :> es => TestClock -> TracedPool -> Eff (Hasql ': es) a -> Eff es a
runHasqlPoolSynced clock pool = interpret \_ -> \case
  UseSession s -> withClock $ \pre -> OHasql.use pool (pre *> s)
  UseStatement _ p st -> withClock $ \pre -> OHasql.use pool (pre *> Session.statement p st)
  UseLabeledSession n xs s -> withClock $ \pre -> OHasql.useSession pool n xs (pre *> s)
  where
    withClock :: forall r. (Session.Session () -> IO r) -> Eff es r
    withClock run = liftIO $ do
      t <- getTestTime clock
      let timeStr = formatTime defaultTimeLocale "%F %T%Q+00" t
          setStmt = "SELECT set_config('app.current_time', '" <> toText timeStr <> "', false)"
      run (Session.script setStmt)
