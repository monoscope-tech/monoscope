-- | Shared OpenTelemetry metric instruments.
--
-- Instruments are spec-safe to cache once and reuse globally, so we hold
-- them as top-level 'unsafePerformIO' thunks rather than threading a
-- 'Meter' through 'AuthContext'. The global 'MeterProvider' is initialised
-- in 'Start.startApp' before any of these are forced; before init they
-- silently no-op via the SDK's 'noopMeterProvider'.
module Pkg.Metrics (
  ingestDecodeHist,
  ingestWriteHist,
  gitApiErrors,
  gitWebhookRejections,
  reviewFailures,
  proofOutcomes,
  reviewClaims,
  gitSyncHist,
  workspacePrepareHist,
  reviewFirstRecordingHist,
  reviewLearning,
  reviewQueueWaitHist,
  checkRestoreHist,
  bump,
  recordMs,
  timed,
  count,

  -- * Live Tail
  liveTailEvaluated,
  liveTailMatched,
  liveTailSkipped,
  liveTailFilterErrors,
  liveTailPublishFailed,
  liveTailOversized,
  liveTailRelayDropped,
  liveTailBrowserDropped,
  liveTailCacheLoaded,
  liveTailCacheRejected,
  liveTailDecodeFailed,

  -- * Ingest and extraction
  ingestBatchesProcessed,
  ingestSpansProcessed,
  extractionBatchesDropped,
  freeTierBatchesDropped,
  otlpOversizeRejected,
  otlpDecodeBusyRejected,
  freeTierSampledOut,
  unkeyedProjectRefused,
  anonymousResourceDropped,
  inactiveProjectDropped,
  pubsubCredentialMismatch,
  pubsubUnbound,
  deadIdentityDropped,
  apiKeyMalformedRefused,
  apiKeyMissNotCached,
  apiKeysOverRequestLimit,
  apiKeyInvalidationListenerFailed,
  mcpOAuthGrants,
  mcpRelayCalls,
  drainFlushesCompleted,
  drainFlushesDropped,
  drainSpansFlushed,
  drainPatternsPersisted,

  -- * Dashboards
  widgetSqlErrors,
  dashboardShellDuration,
  dashboardWidgetDuration,
  dashboardQueryDuration,
  dashboardQueryCacheOutcomes,
  dashboardResponseBytes,
  dashboardTimeToSettled,
  dashboardSettlementBudgetExceeded,
  dashboardLegacyTraceSchemas,
  endpointCacheDuration,
  endpointCacheResultBytes,
  endpointCacheBackendQueries,
  endpointCacheAvoidedQueries,
  endpointCacheErrors,
  endpointCacheOversized,

  -- * Payload-free drop/skip counters
  wireTypeErrorsRef,
  bumpErrorCounter,
) where

import Data.Aeson qualified as AE
import Data.HashMap.Strict qualified as HM
import Effectful (Eff, IOE, (:>))
import Effectful.Exception (bracket)
import GHC.Clock (getMonotonicTime)
import OpenTelemetry.Attributes (Attribute, Attributes, emptyAttributes, unsafeAttributesFromListIgnoringLimits)
import OpenTelemetry.Metric.Core (
  AdvisoryParameters (..),
  Counter (..),
  Histogram (..),
  Meter (..),
  defaultAdvisoryParameters,
  getGlobalMeterProvider,
  getMeter,
 )
import Relude
import System.IO.Unsafe (unsafePerformIO)


monoscopeMeter :: Meter
monoscopeMeter = unsafePerformIO $ getGlobalMeterProvider >>= flip getMeter "monoscope"
{-# NOINLINE monoscopeMeter #-}


-- | Declare a monotonic counter. Every instrument below pairs this with its own @NOINLINE@,
-- which is what makes the caching safe — the instrument must be created once, not once per
-- call site.
mkCounter :: Text -> Maybe Text -> Counter Int64
mkCounter name unit = unsafePerformIO $ meterCreateCounterInt64 monoscopeMeter name unit Nothing defaultAdvisoryParameters
{-# NOINLINE mkCounter #-}


mkHist :: Text -> Maybe Text -> Histogram
mkHist name unit = unsafePerformIO $ meterCreateHistogram monoscopeMeter name unit Nothing defaultAdvisoryParameters
{-# NOINLINE mkHist #-}


-- | Add to a counter, taking the increment as an 'Int' because that is what the call sites
-- already hold (lengths, 'Sum' totals).
--
-- Zero is a no-op on purpose. Most call sites fold a batch and add whatever came out, and a
-- great many batches produce nothing at all — recording those would create a time series for
-- every attribute combination that has never actually happened, which is cost without signal.
count :: MonadIO m => Counter Int64 -> Int -> [(Text, Attribute)] -> m ()
count c n attrs = when (n /= 0) $ liftIO $ counterAdd c (fromIntegral n) (toAttrs attrs)


-- | Wall-time spent decoding/redacting/building span vectors in
-- 'ProcessMessage.processMessages', per batch.
ingestDecodeHist :: Histogram
ingestDecodeHist =
  unsafePerformIO
    $ meterCreateHistogram monoscopeMeter "monoscope.ingest.decode.duration" (Just "ms") Nothing defaultAdvisoryParameters
{-# NOINLINE ingestDecodeHist #-}


-- | Wall-time spent in the PG + TF dual write
-- ('Telemetry.insertAndHandOff'), per batch.
ingestWriteHist :: Histogram
ingestWriteHist =
  unsafePerformIO
    $ meterCreateHistogram monoscopeMeter "monoscope.ingest.write.duration" (Just "ms") Nothing defaultAdvisoryParameters
{-# NOINLINE ingestWriteHist #-}


-- | Failed calls to a git host's REST API, by @host@ and @operation@.
--
-- Both dimensions are closed sets (four hosts, six operations), which is the whole reason
-- they are metric labels: the thing you actually want when a sync stops working is "GitLab
-- tree reads started failing at 03:10", and that is an aggregate. The error *text* is
-- unbounded and stays on the log line, never here.
gitApiErrors :: Counter Int64
gitApiErrors =
  unsafePerformIO
    $ meterCreateCounterInt64 monoscopeMeter "monoscope.git.api.errors" Nothing (Just "Failed git host API calls") defaultAdvisoryParameters
{-# NOINLINE gitApiErrors #-}


-- | Webhook deliveries refused, by @host@ and @reason@.
--
-- A rising count here is either a misconfigured secret or someone probing the endpoint, and
-- the two are told apart by the reason label — which is a fixed vocabulary, not the message.
gitWebhookRejections :: Counter Int64
gitWebhookRejections =
  unsafePerformIO
    $ meterCreateCounterInt64 monoscopeMeter "monoscope.git.webhook.rejected" Nothing (Just "Webhook deliveries that failed verification") defaultAdvisoryParameters
{-# NOINLINE gitWebhookRejections #-}


-- | Production impact reviews that failed, by @cause@ ('Pkg.ImpactReview.failureCause', a fixed
-- vocabulary). The cause text stays on the "Production impact review failed" log line; this answers
-- "why do reviews fail" without scanning days of logs.
reviewFailures :: Counter Int64
reviewFailures =
  unsafePerformIO
    $ meterCreateCounterInt64 monoscopeMeter "monoscope.review.failures" Nothing (Just "Production impact reviews that failed, by cause") defaultAdvisoryParameters
{-# NOINLINE reviewFailures #-}


-- | Recorded proofs by @fault@ (ours, agent_error, pull_request) and @browser@: the share that is
-- @ours@ is how often Monoscope's environment, not the pull request, decided a proof.
proofOutcomes :: Counter Int64
proofOutcomes =
  unsafePerformIO
    $ meterCreateCounterInt64 monoscopeMeter "monoscope.impact_review.proof.outcome" Nothing (Just "Recorded impact-review proofs, by who owns the outcome") defaultAdvisoryParameters
{-# NOINLINE proofOutcomes #-}


-- | Claims in finished impact reviews, by @status@ (matches, differs, blocked, skipped, unverified) and
-- @project_id@: proven (matches and differs) against blocked is a repository's proof health.
reviewClaims :: Counter Int64
reviewClaims =
  unsafePerformIO
    $ meterCreateCounterInt64 monoscopeMeter "monoscope.impact_review.claims" Nothing (Just "Claims in finished impact reviews, by status and project") defaultAdvisoryParameters
{-# NOINLINE reviewClaims #-}


-- | Wall-time of one dashboard sync pull, by @host@.
gitSyncHist :: Histogram
gitSyncHist =
  unsafePerformIO
    $ meterCreateHistogram monoscopeMeter "monoscope.git.sync.duration" (Just "ms") Nothing defaultAdvisoryParameters
{-# NOINLINE gitSyncHist #-}


-- | Wall-time of one review workspace build job, by @outcome@: cached, restored, warm, cold,
-- cold_after_warm or failed. Its count by outcome is how often reviews start warm.
workspacePrepareHist :: Histogram
workspacePrepareHist =
  unsafePerformIO
    $ meterCreateHistogram monoscopeMeter "monoscope.impact_review.workspace.prepare.duration" (Just "ms") Nothing defaultAdvisoryParameters
{-# NOINLINE workspacePrepareHist #-}


-- | Seconds from a review's start to its first recorded proof, by @project_id@: how fast proofs begin.
reviewFirstRecordingHist :: Histogram
reviewFirstRecordingHist =
  unsafePerformIO
    $ meterCreateHistogram monoscopeMeter "monoscope.impact_review.first_recording.duration" (Just "s") Nothing defaultAdvisoryParameters
{-# NOINLINE reviewFirstRecordingHist #-}


-- | Seconds a review waited for admission (creation to its first agent attempt), by @project_id@.
reviewQueueWaitHist :: Histogram
reviewQueueWaitHist =
  unsafePerformIO
    $ meterCreateHistogram monoscopeMeter "monoscope.impact_review.queue_wait.duration" (Just "s") Nothing defaultAdvisoryParameters
{-# NOINLINE reviewQueueWaitHist #-}


-- | What a finished review reused or taught, by @kind@ (carried_claim, reused_script, guide_edit) and @project_id@.
reviewLearning :: Counter Int64
reviewLearning =
  unsafePerformIO
    $ meterCreateCounterInt64 monoscopeMeter "monoscope.impact_review.learning" Nothing (Just "Claims carried, scripts reused and proof-guide edits in finished impact reviews") defaultAdvisoryParameters
{-# NOINLINE reviewLearning #-}


-- | Wall-time of copying a prepared checkpoint for one check side, by @side@: what resuming in place would save.
checkRestoreHist :: Histogram
checkRestoreHist =
  unsafePerformIO
    $ meterCreateHistogram monoscopeMeter "monoscope.impact_review.check.restore.duration" (Just "ms") Nothing defaultAdvisoryParameters
{-# NOINLINE checkRestoreHist #-}


-- | Add one to a counter. Attributes must be bounded-cardinality; see 'gitApiErrors'.
bump :: MonadIO m => Counter Int64 -> [(Text, Attribute)] -> m ()
bump c attrs = liftIO $ counterAdd c 1 (toAttrs attrs)


recordMs :: MonadIO m => Histogram -> Double -> [(Text, Attribute)] -> m ()
recordMs h v attrs = liftIO $ histogramRecord h v (toAttrs attrs)


-- | Time an action and record its wall-time (ms) on @hist@. Uses
-- 'bracket' so the measurement fires on both success and exception —
-- useful when you want failures represented in the distribution (e.g.
-- DB write latency where a timeout is still latency). Pass @[]@ for
-- no attributes.
timed :: IOE :> es => Histogram -> [(Text, Attribute)] -> Eff es a -> Eff es a
timed hist attrs act =
  bracket
    (liftIO getMonotonicTime)
    (\t0 -> liftIO getMonotonicTime >>= \t1 -> recordMs hist ((t1 - t0) * 1000) attrs)
    (const act)


toAttrs :: [(Text, Attribute)] -> Attributes
toAttrs [] = emptyAttributes
toAttrs xs = unsafeAttributesFromListIgnoringLimits xs
{-# INLINE toAttrs #-}


-- ---------------------------------------------------------------------------------------
-- Live Tail
-- ---------------------------------------------------------------------------------------

-- $livetail
--
-- All of these carry at most a @transport@ attribute (@kafka@ or @relay@) — two values, and
-- constant for the lifetime of a process. Deliberately __no__ project, user, service, query or
-- subscription id: those are unbounded, and a metric labelled with one is a cardinality
-- incident rather than a diagnostic. That context belongs on spans and logs, which already
-- carry it.
--
-- The pairs are what make these readable. @evaluated@ without @matched@ cannot distinguish a
-- filter that matches nothing from a tail nobody opened; @matched@ without @publishFailed@ and
-- @oversized@ cannot tell "delivered" from "dropped on the way out". Each of the three drop
-- counters exists because that drop is otherwise indistinguishable, to the person watching an
-- empty tail, from "nothing is happening".


-- | Records offered to at least one subscription's filter.
liveTailEvaluated :: Counter Int64
liveTailEvaluated = mkCounter "monoscope.live_tail.records.evaluated" Nothing
{-# NOINLINE liveTailEvaluated #-}


-- | Record/subscription pairs that matched and were handed to the transport.
liveTailMatched :: Counter Int64
liveTailMatched = mkCounter "monoscope.live_tail.records.matched" Nothing
{-# NOINLINE liveTailMatched #-}


-- | Records a batch never evaluated because it hit the per-batch evaluation budget.
liveTailSkipped :: Counter Int64
liveTailSkipped = mkCounter "monoscope.live_tail.records.skipped" Nothing
{-# NOINLINE liveTailSkipped #-}


-- | Filters that could not be decided on a record. Treated as non-matches, so a rising line
-- here means users are quietly seeing less than they asked for.
liveTailFilterErrors :: Counter Int64
liveTailFilterErrors = mkCounter "monoscope.live_tail.filter.errors" Nothing
{-# NOINLINE liveTailFilterErrors #-}


-- | Matched rows the transport refused.
liveTailPublishFailed :: Counter Int64
liveTailPublishFailed = mkCounter "monoscope.live_tail.publish.failed" Nothing
{-# NOINLINE liveTailPublishFailed #-}


-- | Matched rows dropped for exceeding the envelope size cap.
liveTailOversized :: Counter Int64
liveTailOversized = mkCounter "monoscope.live_tail.rows.oversized" Nothing
{-# NOINLINE liveTailOversized #-}


-- | Rows the relay write buffer discarded under load.
liveTailRelayDropped :: Counter Int64
liveTailRelayDropped = mkCounter "monoscope.live_tail.relay.dropped" Nothing
{-# NOINLINE liveTailRelayDropped #-}


-- | Rows dropped because a browser could not keep up. The number the UI shows the user.
liveTailBrowserDropped :: Counter Int64
liveTailBrowserDropped = mkCounter "monoscope.live_tail.browser.dropped" Nothing
{-# NOINLINE liveTailBrowserDropped #-}


-- | Active subscriptions seen by one cache refresh. A histogram rather than a counter because
-- the question is "how many tails are open right now", and sitting at the cap is the signal.
liveTailCacheLoaded :: Histogram
liveTailCacheLoaded = mkHist "monoscope.live_tail.cache.loaded" Nothing
{-# NOINLINE liveTailCacheLoaded #-}


-- | Subscriptions dropped from a refresh because their stored filter no longer compiles.
liveTailCacheRejected :: Counter Int64
liveTailCacheRejected = mkCounter "monoscope.live_tail.cache.rejected" Nothing
{-# NOINLINE liveTailCacheRejected #-}


-- | Side-topic messages that did not decode, by @reason@ (@skew@ or @undecodable@) — the one
-- attribute here that is not @transport@, and bounded to those two values. A skew that never
-- settles is a rolling deploy that never finished.
liveTailDecodeFailed :: Counter Int64
liveTailDecodeFailed = mkCounter "monoscope.live_tail.consumer.decode_failed" Nothing
{-# NOINLINE liveTailDecodeFailed #-}


-- ---------------------------------------------------------------------------------------
-- Ingest and extraction
-- ---------------------------------------------------------------------------------------

-- | Eager-track batches completed by the extraction worker.
ingestBatchesProcessed :: Counter Int64
ingestBatchesProcessed = mkCounter "monoscope.extraction.batches.processed" Nothing
{-# NOINLINE ingestBatchesProcessed #-}


-- | Spans carried by those batches.
ingestSpansProcessed :: Counter Int64
ingestSpansProcessed = mkCounter "monoscope.extraction.spans.processed" Nothing
{-# NOINLINE ingestSpansProcessed #-}


-- | Batches the extraction worker refused because its queue was full. These spans are written
-- and queryable but never get patterns or enrichment, which is silent by nature.
extractionBatchesDropped :: Counter Int64
extractionBatchesDropped = mkCounter "monoscope.extraction.batches.dropped" Nothing
{-# NOINLINE extractionBatchesDropped #-}


-- | Per-project slices of telemetry batches not ingested (or rejected at the OTLP edge) because
-- the project is past the hard ceiling of its free-tier daily budget.
freeTierBatchesDropped :: Counter Int64
freeTierBatchesDropped = mkCounter "monoscope.ingest.free_tier.batches_dropped" Nothing
{-# NOINLINE freeTierBatchesDropped #-}


-- | OTLP exports refused for exceeding 'Opentelemetry.OtlpServer.maxOtlpBytes' as sent or as
-- inflated, by @transport@ (grpc, http).
otlpOversizeRejected :: Counter Int64
otlpOversizeRejected = mkCounter "monoscope.ingest.otlp.oversize_rejected" Nothing
{-# NOINLINE otlpOversizeRejected #-}


-- | Direct OTLP exports refused because the bytes decoding at once were at 'IngestBudget.ingestByteLimit', or
-- (gRPC) because the export was not fully received in time.
otlpDecodeBusyRejected :: Counter Int64
otlpDecodeBusyRejected = mkCounter "monoscope.ingest.otlp.decode_busy_rejected" Nothing
{-# NOINLINE otlpDecodeBusyRejected #-}


-- | Records dropped by free-tier sampling ("Pkg.IngestBudget").
freeTierSampledOut :: Counter Int64
freeTierSampledOut = mkCounter "monoscope.ingest.free_tier.sampled_out" Nothing
{-# NOINLINE freeTierSampledOut #-}


-- | Kafka messages whose @at-project-id@ named a project without an API key and outside
-- OTLP_KEYLESS_PROJECT_IDS; their rows for that project are dropped.
unkeyedProjectRefused :: Counter Int64
unkeyedProjectRefused = mkCounter "monoscope.ingest.unkeyed_project.refused" Nothing
{-# NOINLINE unkeyedProjectRefused #-}


-- | OTLP resources carrying neither an API key nor a project id; dropped, as nothing says whose they are.
anonymousResourceDropped :: Counter Int64
anonymousResourceDropped = mkCounter "monoscope.ingest.anonymous_resource.dropped" Nothing
{-# NOINLINE anonymousResourceDropped #-}


-- | Pub/Sub messages whose body named a project that is unknown, deleted or deactivated.
inactiveProjectDropped :: Counter Int64
inactiveProjectDropped = mkCounter "monoscope.ingest.inactive_project.dropped" Nothing
{-# NOINLINE inactiveProjectDropped #-}


-- | Pub/Sub messages dropped because their x-api-key attribute does not resolve to the project their body names.
pubsubCredentialMismatch :: Counter Int64
pubsubCredentialMismatch = mkCounter "monoscope.ingest.pubsub.credential_mismatch" Nothing
{-# NOINLINE pubsubCredentialMismatch #-}


-- | Pub/Sub messages with no x-api-key attribute; @refused@ marks those whose project requires one.
pubsubUnbound :: Counter Int64
pubsubUnbound = mkCounter "monoscope.ingest.pubsub.unbound" Nothing
{-# NOINLINE pubsubUnbound #-}


-- | OTLP messages whose every API key is unknown, revoked, or on a deleted project per a fresh
-- database read; acked without being stored.
deadIdentityDropped :: Counter Int64
deadIdentityDropped = mkCounter "monoscope.ingest.dead_identity.dropped" Nothing
{-# NOINLINE deadIdentityDropped #-}


-- | Presented API keys refused for not having the shape of any issued key, before any lookup.
apiKeyMalformedRefused :: Counter Int64
apiKeyMalformedRefused = mkCounter "monoscope.api_key.malformed.refused" Nothing
{-# NOINLINE apiKeyMalformedRefused #-}


-- | Unknown keys not negatively cached because the key cache was at its cap.
apiKeyMissNotCached :: Counter Int64
apiKeyMissNotCached = mkCounter "monoscope.api_key.cache.miss_not_cached" Nothing
{-# NOINLINE apiKeyMissNotCached #-}


-- | OTLP exports refused for carrying more distinct API keys than one request may resolve.
apiKeysOverRequestLimit :: Counter Int64
apiKeysOverRequestLimit = mkCounter "monoscope.ingest.api_keys.over_request_limit" Nothing
{-# NOINLINE apiKeysOverRequestLimit #-}


-- | MCP OAuth grants members allowed, by @kind@: @project@ (a cloud project) or @relay@ (a self-hosted instance).
mcpOAuthGrants :: Counter Int64
mcpOAuthGrants = mkCounter "monoscope.mcp.oauth.grants" Nothing
{-# NOINLINE mcpOAuthGrants #-}


-- | MCP calls relayed to a self-hosted instance, by @outcome@: @relayed@, @unreachable@, @key_refused@ or @unsealable@.
mcpRelayCalls :: Counter Int64
mcpRelayCalls = mkCounter "monoscope.mcp.relay.calls" Nothing
{-# NOINLINE mcpRelayCalls #-}


-- | The API key invalidation listener lost its connection; until it reconnects, other
-- processes' revocations reach this one only when cached entries expire.
apiKeyInvalidationListenerFailed :: Counter Int64
apiKeyInvalidationListenerFailed = mkCounter "monoscope.api_key.invalidation_listener.failed" Nothing
{-# NOINLINE apiKeyInvalidationListenerFailed #-}


drainFlushesCompleted :: Counter Int64
drainFlushesCompleted = mkCounter "monoscope.drain.flushes.completed" Nothing
{-# NOINLINE drainFlushesCompleted #-}


-- | Buffers refused by a full drain queue; their spans stay stored without a pattern.
drainFlushesDropped :: Counter Int64
drainFlushesDropped = mkCounter "monoscope.drain.flushes.dropped" Nothing
{-# NOINLINE drainFlushesDropped #-}


drainSpansFlushed :: Counter Int64
drainSpansFlushed = mkCounter "monoscope.drain.spans.flushed" Nothing
{-# NOINLINE drainSpansFlushed #-}


drainPatternsPersisted :: Counter Int64
drainPatternsPersisted = mkCounter "monoscope.drain.patterns.persisted" Nothing
{-# NOINLINE drainPatternsPersisted #-}


-- ---------------------------------------------------------------------------------------
-- Dashboards
-- ---------------------------------------------------------------------------------------

-- | Dashboard widget queries that failed and rendered an error overlay.
--
-- Unlabelled, which departs from the @TODO@ this replaces: it proposed
-- @widget_sql_error{project_id, error_class=userMsg}@, and both of those labels are unbounded
-- — @project_id@ by definition, and @userMsg@ because it is a sanitised database error
-- carrying column and table names. Either would multiply the series count by the number of
-- distinct failures. The rate is what alerts; the message is already on the span and the log
-- line, which is where high-cardinality context belongs.
widgetSqlErrors :: Counter Int64
widgetSqlErrors = mkCounter "monoscope.dashboard.widget.sql_errors" Nothing
{-# NOINLINE widgetSqlErrors #-}


-- | Saved dashboard schemas that still contain a retired @type: traces@ widget
-- after migrations. Recorded once per starting replica; any non-zero increase
-- means a schema shape escaped the recursive migration and needs inspection.
dashboardLegacyTraceSchemas :: Counter Int64
dashboardLegacyTraceSchemas = mkCounter "monoscope.dashboard.legacy_trace_schemas" Nothing
{-# NOINLINE dashboardLegacyTraceSchemas #-}


-- Dashboard dimensions are deliberately closed vocabularies. Dashboard and project ids
-- belong on the trace, never on a metric time series.
dashboardShellDuration, dashboardWidgetDuration, dashboardQueryDuration, dashboardResponseBytes, dashboardTimeToSettled :: Histogram
dashboardShellDuration = mkHist "monoscope.dashboard.shell.duration" (Just "ms")
dashboardWidgetDuration = mkHist "monoscope.dashboard.widget.duration" (Just "ms")
dashboardQueryDuration = mkHist "monoscope.dashboard.query.duration" (Just "ms")
dashboardResponseBytes = mkHist "monoscope.dashboard.response.size" (Just "By")
dashboardTimeToSettled = mkHist "monoscope.dashboard.time_to_settled" (Just "ms")
{-# NOINLINE dashboardShellDuration #-}
{-# NOINLINE dashboardWidgetDuration #-}
{-# NOINLINE dashboardQueryDuration #-}
{-# NOINLINE dashboardResponseBytes #-}
{-# NOINLINE dashboardTimeToSettled #-}


dashboardQueryCacheOutcomes :: Counter Int64
dashboardQueryCacheOutcomes = mkCounter "monoscope.dashboard.query.cache_outcomes" Nothing
{-# NOINLINE dashboardQueryCacheOutcomes #-}


-- | One sample above the user-facing dashboard budget. The @navigation@ label is
-- either @initial@ or @tab@, keeping a single alert target low-cardinality.
dashboardSettlementBudgetExceeded :: Counter Int64
dashboardSettlementBudgetExceeded = mkCounter "monoscope.dashboard.time_to_settled.budget_exceeded" Nothing
{-# NOINLINE dashboardSettlementBudgetExceeded #-}


-- | Endpoint SQL cache instruments use only backend/outcome/operation labels.
endpointCacheDuration, endpointCacheResultBytes :: Histogram
endpointCacheDuration = mkHist "monoscope.dashboard.endpoint_cache.duration" (Just "ms")
endpointCacheResultBytes =
  unsafePerformIO
    $ meterCreateHistogram
      monoscopeMeter
      "monoscope.dashboard.endpoint_cache.result_size"
      (Just "By")
      Nothing
      defaultAdvisoryParameters{advisoryExplicitBucketBoundaries = Just [1024, 4096, 16384, 65536, 262144, 524288, 1048576, 4194304, 16777216]}
{-# NOINLINE endpointCacheDuration #-}
{-# NOINLINE endpointCacheResultBytes #-}


endpointCacheBackendQueries, endpointCacheAvoidedQueries, endpointCacheErrors, endpointCacheOversized :: Counter Int64
endpointCacheBackendQueries = mkCounter "monoscope.dashboard.endpoint_cache.backend_queries" Nothing
endpointCacheAvoidedQueries = mkCounter "monoscope.dashboard.endpoint_cache.avoided_queries" Nothing
endpointCacheErrors = mkCounter "monoscope.dashboard.endpoint_cache.errors" Nothing
endpointCacheOversized = mkCounter "monoscope.dashboard.endpoint_cache.oversized" Nothing
{-# NOINLINE endpointCacheBackendQueries #-}
{-# NOINLINE endpointCacheAvoidedQueries #-}
{-# NOINLINE endpointCacheErrors #-}
{-# NOINLINE endpointCacheOversized #-}


-- | Process-wide counter for cheap, payload-free drop/skip metrics. Shared
-- between the OTLP wire-error path (Opentelemetry.OtlpServer) and other
-- producers (e.g. Pages.Replay). The periodic logger in OtlpServer flushes
-- this same IORef once a minute; callers from any module can `bumpErrorCounter`
-- without taking a dependency on OtlpServer's transitive imports.
wireTypeErrorsRef :: IORef (HM.HashMap Text (Int, AE.Value), Int)
{-# NOINLINE wireTypeErrorsRef #-}
wireTypeErrorsRef = unsafePerformIO $ newIORef (HM.empty, 0)


-- | Increment a counter without recording an example payload — for cases
-- where holding the bytes would defeat the purpose (oversized message
-- dropped to free heap, attacker-influenced parse failure, etc.).
bumpErrorCounter :: MonadIO m => Text -> m ()
bumpErrorCounter !key = liftIO $ atomicModifyIORef' wireTypeErrorsRef $ \(m, dropped) ->
  if HM.size m >= 100 && not (HM.member key m)
    then ((m, dropped + 1), ())
    else
      let inc Nothing = Just (1, AE.Null)
          inc (Just (c, ex)) = let !c' = c + 1 in Just (c', ex)
       in ((HM.alter inc key m, dropped), ())
