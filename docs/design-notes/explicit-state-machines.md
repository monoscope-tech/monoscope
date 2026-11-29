# Explicit state-machine audit

The goal covers the server, shared package, CLI, and browser components. This audit is in progress.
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

## Extraction ownership and shutdown (verification in progress)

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
The startup window between acquiring raw asynchronous services and installing shutdown coordination remains an open candidate.
Timeouts still bound shutdown: this change does not guarantee persistence after a drain deadline or database failure.

## Log-list request ownership (verification in progress)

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
The following review covers displayed outcome and disconnection. Nested aggregate/session expansion remains open within this component.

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
Nested aggregate/session expansion and other deferred work remain candidates.

## Open candidates

These are source findings, not completed fixes or an exhaustive inventory.

| Area | Evidence | Next verification |
| --- | --- | --- |
| Log-list nested expansion | Top-level requests, worker retirement, and displayed outcomes now have explicit owners. Aggregate and session expansion still combine loading flags and mutable maps. | Check collapse/reopen, query replacement, and delayed expansion responses. |
| Ingest subscription cache | `Pkg.LiveTail.SubCache` stores subscriptions and refresh timestamp in separate references. | Inspect all readers and refresh ownership before deciding whether one snapshot type is required. |
| Query coalescing | `QueryFlights` uses map membership, a leader boolean, and a result variable. Publication and removal already occur in one STM transaction. | Check cancellation tests and decide whether a leader/follower sum improves the existing protocol. |
| Server startup ownership | `runServer` acquires native asynchronous services before installing its shutdown coordinator. | Check partial acquisition and cancellation during startup without weakening bounded shutdown. |
| Sustained monitor thresholds | `thresholdSustainedForMins` is stored, patched, and described to users. No evaluator reference appeared in the domain search. | Trace the promised behavior and reproduce it before deciding how pending threshold states belong in the monitor model. |

The remaining inventory includes ingestion shutdown, queues, billing/webhooks, onboarding, issues, routines, workspace/review execution, CLI flows, and other browser components.
Final review loops, image verification, local CI sign-off, and the pull request remain outstanding. No sign-off or publication has run.
