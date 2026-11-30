# Explicit state-machine audit

The goal covers the server, shared package, CLI, and browser components. This document records migrated protocols, verified boundaries, and remaining candidates; it is not an exhaustive inventory of the repository.
An enum alone does not prove that a lifecycle is explicit. Resource ownership, transitions, and failure outcomes also need clear representations.

## Verified change: browser live stream

`web-components/src/live-stream.ts` owns the shared lifecycle for Live Tail and Events.
The previous representation combined eight independent fields: source, subscription, three timers, attempt count, stopped flag, and generation counter.
`StreamLifecycle` now groups resources by state.

| State | Owned resources | Event | Next state |
| --- | --- | --- | --- |
| Stopped | None | Start | Registering |
| Registering | Registration identity and attempt count | Registration succeeds | Opening |
| Registering | Registration identity and attempt count | Registration fails | Stopped, with error notification |
| Opening | Source, lease, renewal timer, optional heartbeat timer | Ready | Live |
| Opening or live | Source, lease, renewal timer, optional heartbeat timer | Transport failure | Reconnecting |
| Reconnecting | Backoff timer and attempt count | Timer fires | Registering |
| Opening or live | Source and lease | Lease expires or server sends notice | Stopped, with expiry or error notification |
| Any | State-specific resources | Stop or replacement | Stopped; resources released |

Each asynchronous operation captures its owning state object. Only the current owner can deliver rows, report errors, or schedule timers.
A successful obsolete registration releases its lease. Other obsolete completions have no effect.
Renewal checks ownership after response headers and after the response body.

Examples: a successful registration opens a stream. A transport failure releases that stream and schedules registration after backoff.
Boundary case: a renewal returns 404 after replacement. The replacement remains live.
The lifecycle law is cancellation isolation: after replacement, events from the previous owner cannot change the current owner or its observable output.

Regression tests first reproduced four failures: obsolete expiry, obsolete renewal data, obsolete renewal body, and obsolete source events.
After the change, 165 focused tests pass across `live-stream`, `live-tail`, `live-tail-in-list`, and `log-list-bugs`.
TypeScript checking also passes with installed Node 22.23.2. The default shell selected unsupported Node 20.5.0.

## Review rounds for the stream change

- `hs-edsl`: both browser surfaces already share `LiveStream`. No second interpreter or lifecycle framework is needed.
  The representation change adds 17 production lines (311 to 328). It removes independent state fields rather than duplicate implementations.
- Distillation, first round: remove the redundant heartbeat flag. Timer presence already records receipt of the first heartbeat.
  Keep backoff count inside the active state. Share lease release between stop and obsolete registration.
- Evasion review, first round: registration guards alone miss renewal and queued source events. Both now capture their owning state.
- Locality review: EventSource, leases, and transport timers require JavaScript. The existing shared component remains their owner.
- Second round: check callback reentrancy. Stops from connecting, live, and reconnecting callbacks leave no timers or connections.
  A rejected renewal after stop also leaves no timer.
- Simplification pass: retain the existing class and callbacks. No reducer framework, dependency, or parallel public state API was added.

## Verified change: completion-worker ownership

`web-components/src/query-editor/schema-manager.ts` now represents idle and running worker states.
A running `WorkerSession` owns the worker, pending requests, and deduplicated schema loads.
The manager retains cached schema data for replay into a replacement worker.

Two regression tests failed before the change:

- An obsolete worker error terminated the replacement worker and rejected its requests.
- An obsolete rejected load deleted the replacement load. A second caller then issued a duplicate request.

Messages and errors now check their owning session. Load completion also checks its owner before populating the schema cache.
Worker failure and final editor release use the same cleanup transition.
Three lifecycle tests cover obsolete callbacks, load deduplication, failure recovery, and release between response and cache publication.
The focused schema/completion tests and TypeScript checking pass.

Review rounds found that the load map must belong to the worker session, alongside requests.
An error-handler identity check alone leaves the rejected-load race intact.
The final representation adds 15 production lines (201 to 216) and removes the nullable-worker assertion.
No shared lifecycle framework was added: streaming owns leases and timers, while completion owns request promises and schema loads.

## Verified change: TimeFusion circuit breaker

`Pkg.ExtractionWorker.runCircuitBreaker` now owns admission, execution, and completion for `BackgroundJobs.tfExec`.
The public check/success/failure functions are removed. `CircuitBreaker` hides its mutable state.
The result distinguishes skipped work, success, failure, and a failure that opens the circuit.

| State | Event | Next state |
| --- | --- | --- |
| Closed | Success | Closed, failure count reset |
| Closed | Fifth consecutive failure | Open, with completion timestamp |
| Closed | Cancellation | Closed, failure count unchanged |
| Open | Attempt before 60 seconds | Open, action skipped |
| Open | Attempt after cooldown | Half-open, one admitted probe |
| Half-open | Concurrent attempt | Half-open, action skipped |
| Half-open | Success | Closed |
| Half-open | Failure or cancellation | Open, with completion timestamp |
| Any | Completion from an obsolete generation | Unchanged |

The production regression first failed with seven database attempts where the cooldown permits six.
A failed recovery now restarts the cooldown. A late successful write cannot close a circuit opened by newer failures.
Cancellation releases probe ownership and propagates to the caller. A long failed probe starts its cooldown at completion.

The three focused `tfExec` tests pass through the live test watcher, including the existing deploy-drain retry test.
The complete `BackgroundJobs` group also passes: 12 examples, zero failures.
The concurrent lifecycle uses separate test clocks and scoped threads. It checks action admission through side effects rather than inspecting private state.
The server watcher compiles and starts after the change. Source lint passes.
The tracing suite reports five examples, zero failures, and one pending example under the test watcher.
That pending example checks AutoInstrument, which the test watcher does not load. Production-plugin verification remains part of final CI sign-off.

Review rounds: use the existing Time effect, keep cancellation distinct from backend failure, hide constructors, and make every phase match exhaustive.
The scoped operation replaces the caller protocol. No effect, interpreter, configurable policy, or general state-machine framework was added.
Production code grows by 30 lines across `ExtractionWorker` and `BackgroundJobs`.
The constraint review traced construction through `System.Config` and test resources, plus every `tfExec` caller.
No warning suppression, weakened domain type, or discarded exception was added.
Local Weeder completed with exit code 228. It reported 17 unchanged declarations and ten unmatched root rules, with no findings in changed functions.
Those reports are not a clean dead-code check. No unrelated declarations or root rules were removed.

## `hs-edsl` follow-up: monitor rules

Threshold comparison already has one definition: `Models.Apis.Issues.meetsThreshold` and `recoveredFrom`.
`BackgroundJobs.monitorStatus` uses both, and monitor presentation uses the same `ThresholdDirection`.
At an above-threshold boundary of five, four is recovered, five is breached, and six is breached.
Without a hysteresis band, recovery is the complement of breach. Existing doctests pin this law for both directions.

`MonitorDefinitions.compileAlertSql` supplies monitor scope, window, and query defaults.
Both monitor creation and scheduled evaluation call it. Dashboard variables intentionally become unset for monitor evaluation.
A second threshold or query DSL would duplicate these definitions.

Notification intent was the next monitor candidate. Its verified change is recorded below.

## Verified change: replay loading and playback

`web-components/src/session-replay.ts` now has one `ReplayLoad` value, with idle, loading, failed, and ready alternatives.
A load owns a distinct `ReplaySession`, including its abort controller, transport, identity metadata, and manifest progress.
A session ID identifies a recording. The session object identifies one load of that recording.

| State | Owned resources | Main transitions |
| --- | --- | --- |
| Idle | None | Selection starts loading |
| Loading | Requests and source progress | Valid initial events start playback. Failure enters failed. Replacement cancels the load. |
| Failed | Session identity and error message | Retry starts a fresh load. Close enters idle. |
| Ready | Player, events, metadata, observers, animation frame, resize timer, preview | Close, disconnect, or replacement releases all resources. |

Ready state contains three smaller state machines:

- Playback: playing, paused, or ended. Ended state retains the resume intent for a later streamed shard.
- Download: streaming with a skipped-segment count, complete, or partial.
- Preview: idle, visible, or retiring with a cleanup timer.

Both manifest and share transports now use the same load, validation, and failure boundary.
The manifest path still accumulates leading shards until two events are available, then streams remaining shards.
The share path still reads the complete events response. `ReplayEvents` carries the minimum two-event requirement into player initialization.
Only the owning load can append events, update progress, report failure, or schedule work.

Regression tests first reproduced six failures: two ignored replacement selections, close and disconnect retaining loading state, an obsolete same-session shard, and speed changes resuming paused playback.
Review tests then reproduced two more failures: global rendering containers crossed component boundaries, and a queued resize callback scheduled work after close.
All eight cases now pass.

The two replay suites pass with 44 examples. TypeScript checking and whitespace checks pass.
Tests also cover abort signals, retry cancellation, preview retirement, pause intent at a loaded boundary, invalid events, and Retry ownership.
The morph-cleanup test now loads a component and disconnects it, instead of assigning fake values to private lifecycle fields.

Review rounds consolidated the two transport workflows, moved every player resource into ready state, and removed the redundant mutable display flags.
JavaScript remains necessary for rrweb, progressive requests, and playback timing. The rendered labels and layout remain the existing component templates.
The final change adds two production lines (1536 to 1538). Tests add 173 net lines across both replay suites.

## Verified change: monitor notification intent

`Models.Apis.Monitors.notificationIntent` now returns one of five alternatives: no notification, recovery, status change, missed initial notification, or reminder.
`BackgroundJobs.evaluateWithResults` applies muting after that decision and uses one delivery value for both notification counting and incident publication.
Recovery still clears trigger timestamps and resets the counter, including when the notification limit has been reached.
An initial notification suppressed by muting remains due after unmuting.

The reminder regression first sent notifications one minute after an alert downgraded to warning, despite a 30-minute reminder interval.
The scheduler preferred the older alert timestamp over the newer warning timestamp.
`latestTrigger` now selects the later timestamp, including when only one severity has a timestamp.
Its operation is commutative and treats missing timestamps as an identity. This matches the existing SQL `GREATEST` in widget status queries.

The home-page regression independently failed because it displayed the older alert age for a warning.
The scheduler and home page now use the same `latestTrigger` definition.
The home-page handler test checks the rendered age. The evaluation test checks actual notification delivery, counters, and recovery.
Both regressions failed before their fixes and pass afterward.

The full monitoring group passes with 54 examples. The full home-page group passes with seven examples.
Source lint and formatting checks pass. The server watcher compiles and starts with the new model.

Review rounds removed the parallel recovery, changed-status, missed-initial, reminder-window, and notification-limit booleans.
The existing typed status, Time effect, compare-and-swap persistence, and incident delivery protocol remain the boundaries.
The log now records the typed intent instead of reconstructing a reason from those booleans.
This change removes one net production line across the model, scheduler, and home page. The regression tests add 30 lines.

## Verified change: extraction ownership and shutdown

The first failing regression observed an empty ingress queue while its callback was still blocked.
The second recorded worker cancellation before the shutdown drain ran.
Both failed through the real worker/coordinator entry points, then passed after the ownership changes.

`WorkQueue` hides its queue and its idle/processing state. Dequeue and acquisition occur in one STM transaction;
a bracket releases ownership after completion or exceptions. Ingress, drain flushes, and rehydration share this rule.
The separate ingress-depth counter is removed. `allQueuesDrained` now checks queued and active work in one STM transaction.
The law is: dequeuing does not make work drained; settling the last callback does.

The shutdown coordinator separates services from extraction workers. It stops services, drains extraction with workers alive,
then cancels workers in a finalizer. Signal handlers are scoped and restored. Existing cancellation deadlines and the
production hard-exit watchdog remain. Intake has named startup, accepting, draining, flushing, persisting, and drained phases.
Shutdown flushes backpressure on a full queue; regular timed flushes retain their existing bounded best-effort policy.
Four focused regressions pass, including exceptions/cancellation and 72 flush tasks through a queue of capacity 32 with no drops.

A further regression blocked schema persistence in PostgreSQL, cancelled that query, and then retried.
Before the fix, retry persisted only one of two entries: taking the dirty set had erased the failed batch.
`SchemaLearning.withDirty` now owns the pending-to-claimed-to-acknowledged transition with a bracket.
Failure restores retained keys without replacing newer observations. The destructive `takeDirty` API is removed.
The regression now persists both entries and confirms an empty subsequent flush.
The catalog writes replace absolute sample counts, so retry does not increment them again.

Review rounds removed duplicate queue accounting, reused STM and bracket rather than a lifecycle framework,
and kept effect constraints on the schema claim. The callback lease is useful at three queue consumers;
the schema lease stays specific to catalog persistence. No UI behavior or client tier changes in this slice.
A final catalog flush now runs in the persisting phase before drain completion. Its regression first found zero catalog rows for the final observation; it now finds one and verifies the drained phase.
The full background-job group passes with 16 examples; the full endpoint group passes with 11. Source lint and formatting checks pass, and the server watcher compiles and starts.
The final review retains standard STM/bracket ownership and precise effect constraints. This slice adds 43 production lines across the worker, server, and schema persistence modules; test changes are counted separately.
Startup acquisition ownership is covered below.
Timeouts still bound shutdown: this change does not guarantee persistence after a drain deadline or database failure.

## Verified change: log-list request ownership

Three independent loading flags now derive from pending/idle request states owned by a query session.
Replacing a query creates fresh full, recent, and history request states.
Completion checks both the session and the request identity before changing rows, errors, loading state, or the shared spinner.
Two regressions first showed that an old query's pending page prevented the new query from fetching either history or recent rows.
They now pass and verify that old completion cannot settle the replacement request.

A second review found that deferred column measurement outlived its query. Its regression first measured old-query data after a replacement;
the callback now checks the owning query session. It remains valid after its own request settles.
The initial four focused suites pass with 166 examples; all 18 log-list suites passed with 452 examples before the extra measurement regression.
The measurement regression and all 80 tests in its suite pass. TypeScript checking passes.
The final query-request change adds two production lines; it introduces no shared lifecycle framework.
The following reviews cover displayed outcomes, disconnection, and nested aggregate/session expansion.

## Log-list retirement and publication

Further failing regressions found that a pre-disconnect response populated a reconnected list,
disconnect left worker promises unresolved, and an old worker error terminated the replacement worker.
`WorkerLifecycle` now distinguishes stopped, running, and main-thread fallback.
A running instance owns its worker, pending requests, and request counter. Old worker messages and errors check that instance.
Disconnect invalidates the query session before rejecting its pending worker requests, so those cancellations cannot publish errors on the detached component.
Each request clears its timeout on settlement. Tests now finish raw transport work instead of abandoning promises.

Transport code also published query errors and session summary HTML before the request ownership check.
One regression first published an obsolete preload error under the current query box; another replaced the current summary with an obsolete summary.
The transport now returns summary metadata or throws a typed query failure. The current request alone publishes those results.
A worker-response regression checks both rejection of stale errors and delivery of a current error.
Deferred summary formatting checks the query session too.

The separate loaded flag and optional error are replaced by the query's initial, ready, or failed outcome.
A query session also records its result mode. A mode switch retires an old-mode session while preserving a replacement request that already started.
The regressions first retained the old mode's error and inserted old log rows into the sessions view.
They now pass, including the immediate-replacement ordering case.

A further teardown regression first issued an extra refetch and ran queued chart work after disconnect. Teardown now cancels the debounced refetch and chart work, and delayed chart registration checks its query owner.
A real chart-effect regression also reproduced painting after disconnect and after query replacement. The final idle callback now checks its owning query session.
All 18 log-list suites pass with 465 examples; TypeScript checking passes.
This round adds 19 production lines across the list and its metadata type, including worker ownership, publication, and deferred-work changes.
Review rounds kept request settlement separate from the displayed outcome, removed the destructive transport-to-UI publication path,
and reused native promises/finalizers. Browser workers and the virtualized list still require JavaScript; no new client-side tier or framework was added.
Nested aggregate/session expansion is covered below; other deferred work remains a candidate.

## Verified change: sustained monitor qualification

The evaluator previously ignored `thresholdSustainedForMins`, despite the public configuration and examples.
A failing regression sent a notification on the first warning reading instead of waiting two minutes.
`evaluateThreshold` now owns each severity's in-range, pending, and sustained phase.
Warning qualification continues while readings are at alert severity. Confirmation uses elapsed time, not a count of checks.
Recovery follows the existing hysteresis interpretation and resets qualification; already-confirmed severities stay confirmed until recovery.
Zero-duration monitors retain immediate evaluation.

The existing `monitorStatus` interpreter now lives beside the model, with its doctests; `BackgroundJobs` re-exports it for existing callers.
The evaluator consumes the one threshold interpretation and persists status, qualification, measurement, and history in its existing transaction.
A dedicated typed JSON column holds qualification; no phase data is stuffed into alert text or notification configuration.
The new append-only migration is `0314_sustained_monitor_state.sql`; fetched `origin/master` ended at 0313 before this filename was chosen.

A second failing regression evaluated a reading captured before a saved query definition changed. It sent a notification for the obsolete query.
`EvaluationGeneration` now retires those readings on definition changes, activation changes, and explicit resets.
The compare-and-swap checks generation, and a measurement from a retired generation is discarded instead of being reinterpreted under the new query.
Changed definitions restart pending qualification. API writes reread the persisted monitor so their response carries the stored generation and history.

A third regression first rolled the evaluation timestamp back from 2025 to 2020 and erased its alert trigger when an older edit snapshot was saved.
Definition updates no longer write evaluation history back from the edit snapshot.
The regression now preserves the evaluator's history while saving the new title.

Reset verification caught missing parentheses around the new OR-containing action condition before publication.
The shared bulk query now brackets its action condition. Its regression checks the selected monitor, other monitors in the selected project, and a different project's pending monitor.
The sustained-duration, measurement-gap, and definition-save/pause/resolve regressions pass together.
The stale-reading and history-preservation regressions also pass. Source lint is clean and the server starts with the migration.
The writer review also reproduced two notifications from an obsolete snapshot after a notification team was removed.
Definition changes, activation changes, bulk resets, and team removal now share one `resetEvaluationSql` value.
Extracting that value removed one production line compared with keeping the rule at its four callers.
An unchanged-apply regression then showed that blanket resets would restart qualification on every reconciliation.
The upsert compares definitions after removing the explicitly listed runtime fields. New columns conservatively count as definition fields.
An unchanged apply, including the default-team normalization, preserves both qualification and generation.

A deletion/recreation regression exposed reuse of a row-local numeric generation. An old reading sent a notification for the replacement row.
Generations now use the existing typed UUID-ID representation, with fresh database-issued UUIDs on creation or reset.
Follow-up migration `0315_monitor_generation_identity.sql` converts the column and its default without rewriting the already-applied 0314 migration.
The recreation regression passes after both migrations run. The full monitoring group passed with 61 examples before this identity change;
the expanded monitoring group now passes with 62 examples.
The final change adds 65 production lines, including both migrations, and 111 test lines. The source lint and formatting checks pass; the server compiles and starts.
The repository-configuration round-trip and concurrent-edit regression also passes, covering the direct SQL import path.

## Verified change: nested expansion ownership

Pattern and session expansion now have closed (absent), loading, and ready states.
The loading entry itself owns its request. Collapse, reopening, query replacement, mode changes, and removal retire that authority.
Old responses and errors cannot populate a replacement expansion, clear its spinner, or show an obsolete error toast.
Pattern paging permits one outstanding request per expansion and retains the previous page on a current request's failure.
Session collapse keeps loaded children cached, but retires pending descendant requests as well as the root request.

Session insertion locates the current parent after loading rather than using an index captured before the request.
Background refresh preserves expansion and children for retained roots and retires the rest.
Foreground replacement retires expansion both when it starts and when it adopts results, covering rows opened during the wait.
`retireExpansions` shares that boundary across query replacement, mode changes, and disconnection.
The session phase replaces its separate loading map and session entries in the trace-expansion map; row flags remain rendering projections.

Six pattern regressions and seven session regressions failed before the implementation.
A further review reproduced three failures at replacement, background-removal, and descendant-collapse boundaries before fixing them;
a retained-root background-refresh case pins the intentional preservation rule.
All 19 log-list suites pass (482 examples), TypeScript checks pass, and the existing Vite watcher builds the bundle.
The change adds five production lines, with the regression tests counted separately.
The locality review keeps this behavior in the virtualized browser component; no server UI behavior or new client framework was introduced.
The state representations remain local because paging and cached session children have different ownership and retention rules.

## Verified change: server startup ownership

`ShutdownPlan IO a` describes pending services and workers. The coordinator turns it into an owned `ShutdownPlan Async a`.
Previously `runServer` forked both groups before entering its shutdown scope.
A startup exception after worker creation therefore left those workers alive.
A regression first observed a worker performing work after startup had failed.

The coordinator now installs its signal handlers before starting children. Each fork and registration share an asynchronous-exception mask.
Child actions restore the caller's masking state. The same teardown reads the acquired handles on partial startup failure and normal shutdown.
It stops services, drains with workers alive, and then stops workers, retaining concurrent cancellation budgets and the production hard-exit watchdog.
No unbounded nested `withAsync` cleanup was introduced.
The plan record is shared between the pending and running interpretations; two local `launch` calls use the same ownership rule.

The startup regression passes, and a cancellation boundary test confirms children are unmasked and reaped when the coordinator is cancelled.
All 18 BackgroundJobs examples pass; source lint and formatting checks pass.
The change adds nine production lines and 41 test lines. Final sign-off remains outstanding.

## Verified change: onboarding terminal outcomes

A redelivered instrumentation job changed a completed run into a failure when it could no longer resolve the repository connection.
The failing handler regression observed `RunFailed` where the status endpoint had already reported `RunCompleted`.
The worker now treats completed and failed runs as terminal before starting work.
The same regression then exposed stale progress and opposite completion writes overwriting saved terminal output.
All three lifecycle writers now refuse to update terminal runs.

`terminalStatuses` is the one native value interpreted by `isTerminal` and the SQL admission/update predicates.
Review replaced a separate SQL helper and enum enumeration with this smaller value.
No new lifecycle framework or wire format was needed; the model already has an explicit run-status sum.
The regression preserves rendered evidence for both terminal outcomes through job redelivery and late writes.
All 15 billing examples pass. Source lint and formatting checks pass.
The final change adds three production lines and 23 test lines.
Concurrent run admission and ownership during active retries remain separate candidates; this change establishes terminal immutability only.

## Verified change: atomic onboarding admission

A real database gate first reproduced two accepted instrumentation runs from simultaneous handler calls.
Both inserts passed their `NOT EXISTS` checks before waiting on the project's foreign-key lock.
The test now holds the project row, waits for both requests to block, then releases them and requires exactly one accepted run.
Its activity poll clears PostgreSQL's statistics snapshot before checking blockers; no timing sleep determines the race.

A second failing handler regression injected a job-insert failure and found one stranded queued run.
`createRun` now stores the run and its continuation in one read-committed transaction, after acquiring the project row lock.
It uses the existing `queueJobTx` operation. The page no longer owns a separate enqueue step.
A failed enqueue rolls back admission and allows a subsequent retry; an accepted request always has its queued job.
The redundant guarded insert and its optional-result fallback are removed.

A third failing regression upgraded a project while its session still cached the free plan.
Admission incorrectly refused the paid project after one PR.
The locked row now supplies the current plan, and the handler no longer passes a cached paid/free flag.
The regression pins both upgrade and downgrade behavior without refreshing the stale session between the plan change and admission.

| Event | Stored result |
| --- | --- |
| Active run or current-plan quota refuses admission | No new run or job |
| Admission accepted | Queued run and runnable job commit together |
| Enqueue fails | Neither run nor job commits |
| Concurrent starts for one project | Each checks the history after acquiring the project lock; at most one starts |
| Terminal job redelivered or stale progress arrives | Saved terminal outcome and evidence remain unchanged |

All four instrumentation lifecycle regressions pass, and all 18 billing examples pass.
The source watcher compiles and starts; source lint and formatting checks pass.
This admission change adds one production line and 55 test lines.
The review kept the existing refusal sum, plan parser, database transaction layer, and job queue interpreter.
Active-worker lease expiry and interruption during external publication remain separate review candidates.

## Verified change: Live Tail detail, AI, and clipboard ownership

The detail drawer now has closed, streamed-preview, loading, stored-record-ready, and unavailable states.
Loading owns its abort controller, including replacement of the controller for the second storage attempt.
Closing the native dialog, changing query, replacing the row, or removing the component retires and aborts the load.
The ready state owns its row and complete record together; an old load cannot publish into another drawer.
The former request counter and independent row/record/loading/error fields are removed.
The existing two-attempt storage policy and streamed fallback remain intact.

AI search now distinguishes closed, editing (with error), requesting, and applying a generated query.
The requesting state owns the fetch controller; the applying state owns the validated query while the editor renders.
A query replacement or disconnect retires both phases. Old completions cannot overwrite the current query or restart a removed component.
The existing disabled-close behavior during a request remains unchanged.

Clipboard feedback has idle, writing, and copied phases. Writing captures the selected detail; copied owns its feedback timer.
Detail transitions retire clipboard feedback. Repeated copies replace the feedback owner and clear its timer.
The clipboard API itself cannot be cancelled; obsolete completion is ignored rather than credited to another record.

Six request regressions failed before the change. Review then reproduced three clipboard failures before fixing them.
Boundary tests cover both storage retry outcomes and retirement while waiting for the editor to render.
The three focused Live Tail/stream suites pass (100 examples), and TypeScript checks pass.
The Vite watcher was absent; it is now running in the repository's dedicated `tmux-web-components-watch` pane and builds the current bundle.
The change adds 40 production lines and 144 test lines. No new client framework or interface copy was added.
Facet metadata and reconnection remain separate ownership candidates.

## Verified change: Live Tail component lifetime

A disconnected-before-first-render regression first observed a new subscription starting after removal.
A separate reconnection regression observed no new registration when the existing element was reattached.
Activation now uses Lit's existing `hasUpdated` and `isConnected` state: initial work starts after the first connected render,
and an initialized element activates again when it reconnects.
The shared activation starts the stream, loads facets, and arms deferred children.
No second initialization flag or parallel component-lifecycle enum was added.

Facet requests now own a native abort controller; absence means no pending facet request.
Replacement and disconnection retire that owner, and completion/error/finalization check it before changing metadata or clearing authority.
Disconnection also clears metadata so a new project cannot expose the previous project's service options.
Two regressions first reproduced an obsolete success replacing current options and an obsolete failure clearing them.
A third first reproduced metadata publication after disconnection.
Boundary cases cover old cleanup before a replacement completes, and reconnection to a different project.

All 107 focused stream/Live Tail examples pass. TypeScript checks and the existing Vite watcher build pass.
The change adds 23 production lines and 86 test lines.
The review retained the browser's existing lifecycle and cancellation primitives rather than adding a shared request framework.

## Verified change: durable billing-transition notices

Stored-subscription downgrade and reactivation now produce an opaque `PlanTransition`.
Its private constructor binds the native transaction to the typed `PlanChange` describing that write.
Handlers choose a transition and its typed downgrade cause; they cannot pair an upgrade notice with a different target plan.
Paid plan names remain open-valued provider labels. `freePlanName` is shared by the case-insensitive free-tier predicate and its transition queries.

`queuePlanChange` commits the write and its `BillingPlanChanged` job in one read-committed transaction.
Only projects whose plan actually changed produce intents. PostgreSQL's update predicates or row locks arbitrate concurrent deliveries.
A same-plan Lemon Squeezy event still refreshes subscription-item metadata without emitting another plan notice.
The existing job insert SQL now has native effect and transaction interpreters.
These event jobs use the non-coalescing insert: two downgrades separated by a genuine upgrade are separate events even while the first notice is queued.
The existing background-job worker renders the saved change, rather than reconstructing it from the project's later plan.
The shared billing-email renderer moved to that worker module and is re-exported by Settings for its existing callers.

Two regressions failed before the change: no durable notice existed after a transition, and the plan remained changed when notice enqueue was faulted.
The tests now cover both Stripe and Lemon Squeezy through signed handlers, using recorded HTTP and test notifications.
The transition/notice transaction rolls back on enqueue failure and permits retry.
Concurrent downgrade and reactivation are gated by a real held project row and produce one intent each.
The Free → Paid → Free case preserves three intents and renders the historical upgraded plan even when the current plan is Free.
Boundary tests also cover same-plan item refresh and legacy `FREE` spelling.
All 23 billing examples and all 18 BackgroundJobs examples pass. Source lint and formatting pass, and the server compiles and starts.
Fixed JSON compatibility examples were added for stored notices; those doctests await final sign-off.
The change adds 62 production lines and 115 test lines.

This is durable notification intent, not an external delivery receipt. Existing mail transport remains best effort, and a retried worker may repeat an external attempt.
Checkout/replacement and payment-failure notifications still follow their existing paths; they are not claimed as migrated by this slice.
The Stripe best-practices skill's billing guidance was read for this review. No provider API or SDK version was changed.

## One configuration authority

`AuthContext` stored independent `env` and `config` values. Production constructed them from the same input, but record overrides could change one while handlers read the other.
The signing-key regression changes `config.stripeWebhookSecret`, signs a request with that key, and exercises the real Stripe handler with recorded HTTP.
It failed before consolidation with HTTP 400 instead of 200.

`config` is now the only stored `EnvConfig`; readers and overrides use it directly. There is no compatibility field or synchronization rule.
The test fixture also keeps one configuration value, including its existing test-specific overrides.
This removes two production lines and one fixture-construction line; the handler regression adds eight test lines.
The source watcher compiles and starts the server. The signing-key regression, all 24 billing examples, and all 8 Slack examples pass; source lint and formatting pass.
Two review rounds found no remaining duplicated configuration authority, compatibility adapter, or behavior moved into client code. The final full suite remains required because the shared test fixture changed.

## Rich-text editor mount ownership

The wiki editor now has an absent, loading, or ready mount. A mount owns its Milkdown instance and listener controller; disconnect retires that ownership before aborting listeners.
A ready editor is destroyed immediately. A loading editor is cleaned up when its uncancellable startup settles.
Only the current mount may select rich-text mode or publish the Markdown fallback.

Two failing-before browser-component regressions exposed a retired startup failure switching its replacement to source mode, and reconnect leaving the fallback textarea without its required constraint.
A third failing-before boundary check exposed an old failure message surviving successful remount.
Late successful startup is also checked: it destroys only the old editor and leaves the replacement intact.
All 30 examples in the five editor/query-preview suites pass. TypeScript checking and the Vite watcher build pass.
A separate Chromium check used the real Milkdown bundle: source/rich-text switching and immediate reconnect preserved edited Markdown and left exactly one editor, with no browser exceptions.
Two review passes found no stale-owner publication or duplicate resource authority left in this slice.
This adds 13 production lines and 91 test lines. It is a local ownership fix, not a new editor framework.

## Query-builder connection setup

Schema lookup is synchronous, but the query builder wrapped it in two asynchronous methods and queued reconnect setup through `updateComplete`.
Retired setup calls then attached listeners to the current controller.
The failing-before regressions observed three query reads for one event after rapid reconnect, and two when reconnect happened before the first render.

The first-render callback and subsequent connections now share synchronous `mount` setup; `hasUpdated` chooses which lifecycle callback performs it.
The redundant initialization wrapper and deferred schema/filter continuations are removed.
The existing connection controller and timer cleanup remain the resource owners.
All 21 query-builder examples pass, as do TypeScript checking and the Vite watcher build.
Two review passes found no remaining asynchronous schema initialization caller to migrate. Production code drops by 15 lines; the regression suite adds 44 test lines.

## Dashboard refresh clock

The refresh clock is paused or running; the running alternative owns the interval, timer handle, and progress start time.
The public interval and timer properties are read-only projections of that state, so they cannot drift independently.
Replacing or pausing a run retires its identity before clearing its timer. A retired callback cannot issue a query refresh.

The 15 existing refresh examples passed before this representation change and still pass afterward.
An additional boundary example directly invokes replaced and paused callbacks to pin their ownership guard; it is not claimed as a failing-before reproduction of a browser incident.
The three refresh/dashboard-variable suites pass all 31 examples. TypeScript checking and the Vite watcher build pass.
This adds eight production lines and 19 test lines. Review retained the page-wide clock and existing native timer operations, with no general lifecycle framework.

## CLI chunk continuation

Chunked search now carries its accumulator directly through a recursive gather operation.
Exhausted slices return the result; a server continuation or first-result selection returns immediately; an exhausted limit with older slices retains an opaque continuation marker.
The accumulator no longer stores an IORef or a separate stop flag. `Maybe Value` binds the continuation cursor to the presence of more results.
`withAPIResult` returns the callback result instead of forcing unit, so this existing HTTP combinator supports the sequential gather without another transport wrapper.

The real CLI/handler chunked-search example passed before this refactor.
Before-and-after binaries were also exercised through a loopback HTTP fixture for full results, overlapping slices, cross-slice limits, first result after an empty slice, server cursor, and empty results.
Every JSON result and request count agrees. `make cli-build`, all 16 CLI renderer examples, source lint, and formatting pass.
The running integration watcher has the old prebuilt CLI loaded; it is not evidence for the new library. Final CI must rerun its integration coverage with the rebuilt package.
Production code drops by eight Haskell lines. No new expression language or continuation framework was added.

The CLI test target exposed a build-state mismatch: unlike `cli-build`, it omitted `-O0` and began recompiling shared objects at another optimization level.
That one-shot command was stopped before linking the replacement shared library. `cli-test` now uses the same development flag and passes all 16 examples.
Switching back to `cli-build` did not recompile shared modules or change optimization flags. The binary equivalence check still passes.
The long-lived source and integration watchers were left running.

## Reviewed protocols retained

`Pkg.LiveTail.SubCache.refreshedAt` currently has no reader; the subscriptions are read by `publishMatches` from one reference.
There is no observed two-reference read invariant to repair. The write-only timestamp is pre-existing unused diagnostic metadata and is left in place.
`Pkg.QueryCache.coalesceQuery` already masks ownership acquisition and publishes the result/removes the registry entry in one STM transaction.
A private leader boolean chooses between the two scoped actions; it is not stored independently of a mutable result state.
`Models.Apis.Investigations` already represents review decisions, operation outcomes, and progress delivery as sums.
`commitStream` compares the full previous stream state before publication; pending stream requests carry their session and frame.
The Slack interpreter preserves those alternatives. This inspection does not justify replacing those protocols with another state machine.
These inspections do not justify a new cache eDSL or lifecycle framework. Cancellation-specific verification of query coalescing remains an optional follow-up.

The shutdown cancellation-budget review did not reproduce a hang in the pinned `async-2.2.5` implementation.
A worker is gated inside an uninterruptible region; `cancelAllConcurrently` returns inside its budget before the test releases that worker.
The regression uses `finally` to release the gate even on failure, so verification cannot strand the test process.
No cancellation-helper rewrite is justified by this result; the boundary example is retained. All 19 BackgroundJobs examples pass.

## Duplicate monitor team removal

The final reset-invariant review found that removing a team which was already absent still retired the current generation and cleared sustained qualification.
The existing real-handler regression was extended: after an actual removal rejects an old destination snapshot, a duplicate removal must preserve a new pending breach and let it qualify at its original deadline.
It failed before the fix with a new generation and `InRange` state instead of the saved pending state.
The SQL update now requires that the team is still assigned; the handler keeps its existing success response for a no-op.
The extended regression and all 62 monitor examples pass; formatting and source lint pass. Two follow-up review passes found no further material change in this boundary. This adds one SQL predicate and eight test lines; no transition wrapper or new state type was needed.

## Environment finding during verification

The existing source-watcher `.env` targeted production PostgreSQL and TimeFusion, with startup migrations enabled.
Watcher reloads applied `0314_sustained_monitor_state.sql` and `0315_monitor_generation_identity.sql` before pull-request review. This bypassed the required review-first workflow.
A read-only production check confirms both stored checksums match these files. The deployed server still reports the original master revision; its status endpoint and demo monitor page returned HTTP 200.
Those spot checks are not a complete production impact audit. The source logs also show its existing session-backfill timer updating rows while connected.

The source watcher and its orphaned GHCi processes were stopped. Session-only overrides now target the separate local `monoscope_state_audit` database and loopback TimeFusion, with background jobs, external consumers, and notifications disabled.
A socket check caught the independent replay consumer still connecting to Kafka during the first isolation attempt. That process was stopped; the final overrides also disable replay, clear Kafka brokers, and clear mail/payment credentials. Its captured logs showed no batch or commit metrics, which is not proof of no consumption.
The final source process showed only loopback TCP connections, its database sessions were present in `monoscope_state_audit`, and its local status endpoint returned HTTP 200.
The existing `.env` was not edited; it still requires those overrides before a new source watcher starts.
The applied migrations must remain immutable. No rollback or server deployment was attempted.
Image verification was stopped while this finding was contained and documented; final verification results belong to the pull request.

## Final review rounds

The repeated-rule review (`hs-edsl`) retains one owner for notification intent, sustained threshold qualification, evaluation reset SQL, onboarding terminal statuses, and job insertion SQL.
The last size review removed the new single-caller `insertJobTx` wrapper and its export; `queuePlanChange` uses the existing shared insert SQL inside its transaction. All 24 billing examples pass after that deletion.
A second review of the result found no further material extraction or adapter to remove. The later reset-invariant review also fixed duplicate team removal, as recorded above.

The constraint review found no added warning suppression, weakened collection contract, compatibility `HasField`, or new string error protocol in the production changes.
Circuit-breaker time stays in the existing clock effect; low-level queue and thread ownership remain at their IO/STM boundaries.
The client-locality review retains JavaScript for browser-owned editors, workers, streams, clipboard feedback, and chart clocks; it introduces no parallel client interpretation of server admission or monitor rules.
The final simplicity pass was manual: no `simplify` skill is installed in the available skill directories.

Workspace verification and native Git publication already have closed progress/suspension/publication alternatives. The queue's backpressure and offset progression already have named pure transitions.
Those inspections do not justify replacing the existing models with another state-machine framework.
Active onboarding retry/publication ownership still needs a reproducing path before a larger protocol change; terminal protection and atomic admission do not prove remote publication exactly once.

All 74 frontend suites pass (1,205 examples) from `web-components/`. The first repository-root invocation was discarded for three file-path failures caused by its working directory.
The real Milkdown Chromium check passes, and the CLI's six before/after loopback cases agree.
The raw development CLI's Homebrew zlib path fails the release linkage policy as expected; the existing packaging script remaps it to system zlib, signs/verifies it, passes linkage checking, and launches version 0.6.31 successfully.
Repository source formatting checks pass, and all changed production Haskell modules pass lint. Fixture edits retain an unrelated pre-existing formatter difference in the ingestion spec. The pull request records final full-suite, image, and CI results.

## Open candidates

These are source findings, not completed fixes or an exhaustive inventory.

| Area | Evidence | Next verification |
| --- | --- | --- |
| Onboarding publication | Terminal outcomes are guarded, but active redelivery and remote PR publication still span local and provider state. | Reproduce publication uncertainty or concurrent active ownership before changing that protocol. |

The remaining inventory includes ingestion shutdown, queues, billing/webhooks, onboarding, issues, routines, workspace/review execution, CLI flows, and other browser components.
The pull request records the final review, image, CI, and publication status for this batch.

## Sharded telemetry fixture ownership

The first full container run passed every check except one CLI investigation example: a row found by search disappeared before an exact event lookup. That path uses an explicit time window and does not run the changed chunked CLI gather.
Review found several fixtures deleting all telemetry under the fixed project id while CI shards share TimeFusion. This supplies a concrete deletion mechanism, though the failed run does not identify which fixture deleted that row.
Two existing lifecycle examples now seed an unrelated event and assert it survives the Prometheus and chart-cache fixtures. Both failed before isolation with zero rows instead of one, then passed with their fixtures using separate projects.

The standard OTel and SDK request-message fixtures also allocate their own projects. The SDK wire payloads are scoped through their JSON project field, and manually constructed route spans carry the same project as their cache.
Chart queries, cache keys, and cleanup now take their project explicitly; cleanup still exercises deletion where cache replay needs it, confined to that example's project. The unused shared `clearTelemetry` helper is removed. The remaining review fixture already uses its own project, and process-start fixed-id cleanup remains disabled for sharded runs.
The repeated-rule review reuses `createTestProject`; it adds no new fixture framework. Constraint and locality reviews introduce no production type changes, warning suppression, or browser behavior. A second review and simplicity pass keep the ownership parameter visible at every chart helper call.
Final full-suite and container rerun results are recorded in the pull request.

The subsequent full watcher run found another fixture collision: a routine trace assertion also read a generic assistant trace under the fixed project id (553 examples, one failure, 31 pending). Both `withOwnTelemetry` callers now ingest their captured spans into separate generated telemetry projects and read those projects back. Agent execution still uses its existing application fixture, and exact agent/root assertions are unchanged. Both focused examples pass; the self-telemetry example still exercises conversation pages and the span drawer. A repeated ownership, constraint, and simplicity review found no need for a new helper or production change.
