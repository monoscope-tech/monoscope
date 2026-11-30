# Lifecycle ownership

These changes replace independent flags and resources with named states or scoped operations.
They cover the protocols below, not every lifecycle in the repository.
Implementation history and verification results belong to [PR #1154](https://github.com/monoscope-tech/monoscope/pull/1154).
The production-watcher incident is recorded separately in [the incident note](../incidents/2026-11-30-production-watcher.md).

## Browser lifetimes

| Owner | States or owned work | Boundary |
| --- | --- | --- |
| `LiveStream` | Stopped, registering, opening, live, reconnecting | A transport failure releases its source and lease before scheduling another registration. |
| Schema manager | Idle or a worker session | The session owns its worker, requests, and schema loads; an old failure cannot terminate a replacement. |
| Service map | A render owns layout, listeners, theme subscription and resize observer | Retirement rejects late layouts and stale handles; each layout captures the graph it may publish. |
| Replay load | Idle, loading, failed, ready | A load owns transport, manifest progress, and playback resources; a recording ID does not identify a load. |
| Replay playback | Playing, paused, ended | An ended stream retains resume intent; changing speed cannot resume paused playback. |
| Log-list query | Initial, ready, failed; idle or pending requests | Replacing a query retires its requests and displayed outcome together. |
| Log-list worker | Stopped, running, main-thread fallback | A running worker owns request IDs, promises, and timeouts. |
| Nested expansion | Pending request or displayed expansion | Collapse, removal, and query replacement retire that expansion's work. |
| Live Tail | Mounted lifetime with owned facets, detail, AI, and clipboard work | Disconnect/reconnect cannot reuse pending work from the previous mount. |
| Wiki editor | Loading or ready mount | The mount owns the editor and controller; obsolete startup cleanup cannot clear a replacement. |
| YAML editor | Disconnected, waiting for render, scheduled, ready | Each connection owns its frame, editor, observer and latest import; reconnect preserves edits. |
| Assistant browser call | Started, result ready, acknowledged per tab | Saved answers can be resent; interrupted actions remain uncertain. Endpoint and element identity carry the checkpoint revision. |
| Query builder | Synchronous connection setup, asynchronous schema refresh | Each connection installs one listener, including reconnect before first render. |
| Dashboard refresh | Paused or running clock | A running clock owns its interval and progress timer; retired callbacks cannot tick it. |

The shared browser law is **cancellation isolation**: after replacement, previous work cannot publish into the current lifetime.
Every asynchronous continuation checks its captured owner, including response-body reads and deferred rendering.
An obsolete registration that acquired a lease must release it, even though it cannot publish.
Teardown releases resources and invalidates ownership before rejecting promises, so cancellation cannot publish a current error.
Transport returns data or a typed failure; the current UI owner decides whether to display it.

Source: [live-stream](../../web-components/src/live-stream.ts), [log-list](../../web-components/src/log-list.ts),
[replay](../../web-components/src/session-replay.ts), [Live Tail](../../web-components/src/live-tail.ts),
[schema manager](../../web-components/src/query-editor/schema-manager.ts), [wiki editor](../../web-components/src/wiki-editor.ts),
[YAML editor](../../web-components/src/yaml-editor.ts), [query builder](../../web-components/src/query-editor/query-builder.ts), [refresh clock](../../web-components/src/main.ts).

The [service map](../../web-components/src/service-map.ts) registers its abort owner before awaiting layout and keeps fit within the same guarded operation.

[Browser calls](../../web-components/src/ai-browser-call.ts) retain delivery independently of DOM replacement.
Control references belong to one snapshot; the [checkpoint handler](../../src/Models/Apis/Investigations.hs) accepts only its captured revision.

## Server work and shutdown

| Protocol | States or ownership | Rule |
| --- | --- | --- |
| Work queue | Idle or processing, plus queued items | Dequeue and acquisition share one STM transaction; callback settlement releases the claim. |
| Durable job claim | Selected identity, then locked job | A row-locking CTE fixes one identity before the status update, including resource-aware polling. |
| Extraction worker | Starting, accepting, draining | Queued and active work are checked atomically. Shutdown then flushes and persists in order; only its explicit flush waits for queue space. |
| Dirty schema batch | Pending, claimed, acknowledged | A bracket restores failed claims without replacing newer observations. |
| Shutdown plan | Pending service actions or acquired `Async` handles | Masked acquisition registers every child, including partial startup; children retain the caller's masking state. |

Shutdown stops services, drains extraction while its workers remain alive, then cancels workers in a finalizer.
The final schema flush belongs to persistence before drain completion.
Regular timed flushes retain bounded best-effort admission; shutdown flushes wait for queue capacity.
Existing cancellation deadlines and the production hard-exit watchdog remain bounds, not persistence guarantees.

The TimeFusion circuit breaker owns admission through completion in `runCircuitBreaker`:

| State | Event | Next state |
| --- | --- | --- |
| Closed | Success | Closed, failure count reset |
| Closed | Fifth consecutive failure | Open, timestamped at completion |
| Closed | Cancellation | Closed, failure count unchanged |
| Open | Before cooldown | Open; action skipped |
| Open | After cooldown | Half-open, one admitted probe |
| Half-open | Concurrent attempt | Half-open; action skipped |
| Half-open | Success | Closed |
| Half-open | Failure or cancellation | Open, timestamped at completion |
| Any | Completion from an obsolete generation | Unchanged |

Source: [extraction worker](../../src/Pkg/ExtractionWorker.hs), [shutdown](../../src/System/Server.hs),
[schema learning](../../src/Pkg/SchemaLearning.hs), [catalog persistence](../../src/Models/Apis/SchemaCatalog.hs),
[durable job claims](https://github.com/tonyalaribe/odd-jobs/blob/abbe2b866c107c847733fd21edce7426f226cc2c/src/OddJobs/Job/Query.hs).

## Durable transitions

| Protocol | Representation | Invariant |
| --- | --- | --- |
| Sustained monitor threshold | In-range, pending, sustained per severity | Elapsed time qualifies a continuous breach; warning qualification continues through alert severity. |
| Monitor definition | Persisted `EvaluationGeneration` | Definition/reset changes retire old readings, including change-away-and-back; unchanged applies preserve qualification. |
| Monitor reset | Shared reset SQL | Definition changes, activation, and resolve reset qualification consistently; duplicate removal of an absent team does not. |
| Notification intent | One typed decision | Threshold interpretation, recovery, reminder timing, and destination intent have one owner. |
| Onboarding admission | Project lock and transactional run/job insertion | Current plan and active run are checked under the lock; an unqueued run cannot commit. |
| Onboarding outcome | Preparation, queued publication, guarded terminal outcomes | The verified patch and publish job commit together; preparation redelivery cannot replace them. Completion preserves the saved preview and verification time; exhausted worker attempts fail only their owning stage. |
| Billing change | Opaque plan transition with transactional notice intent | Repeated provider events do not enqueue another transition; historical notices retain their original plan change. |

Monitor threshold comparison already has one definition; query defaults and scope already use `compileAlertSql`.
Future monitor columns conservatively count as definition fields unless explicitly classified as runtime in the upsert.
Runtime evaluation history is not written back from an edit snapshot.
Notice intent is durable; external mail transport remains best effort, and retries can repeat an external attempt.

Source: [monitors](../../src/Models/Apis/Monitors.hs), [monitor compilation](../../src/Models/Apis/MonitorDefinitions.hs),
[onboarding admission](../../src/Models/Projects/OnboardingInstrument.hs), [billing](../../src/Models/Projects/Projects.hs).

## Other ownership boundaries

`AuthContext.config` is the sole configuration authority; the duplicate environment copy is removed.
CLI chunked search follows sequential control flow and returns explicit completion/continuation, preserving wire cursors.
Telemetry fixtures allocate their own projects; chart reads, cache keys, and destructive cleanup share that project explicitly.
Captured assistant/routine telemetry also has a separate project. Sharded tests must not delete shared fixed-project telemetry.

Existing workspace verification, native Git publication, and queue-offset protocols already have named transitions.
They were retained instead of introducing another framework. Onboarding now separates preparation and publication:
terminal protection, atomic admission and a durable publish job do not establish remote publication exactly once.
The instrumentation publisher distinguishes absent branch, existing branch, and published PR.
It recovers an owned PR before writing; an existing branch must carry the run marker and match
the planned files at its captured revision before PR creation. Ownership includes the full run UUID,
marker, repository, head and target branch. A separate publication job owns the verified patch,
so retries publish the original files. The shared `RunStage` classifier assigns preparation, publication, or no owner to each persisted status.
Progress, worker failure handling, and SQL status filters use that definition; failures also compare the captured phase.
Remaining candidates include deliveries across queue-lock expiry and recovery when a final-failure callback is lost.
The queue poll regression reproduces the former multiple-claim failure and checks one acquisition per poll.
