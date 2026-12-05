# Lifecycle ownership

This branch makes ownership and transitions explicit with domain outcomes or scoped operations. It does not convert every lifecycle in the repository. Verification and implementation history belong to [PR #1154](https://github.com/monoscope-tech/monoscope/pull/1154).

| Boundary | Invariant |
| --- | --- |
| Browser lifetimes | Retired work cannot publish into a replacement. Teardown invalidates ownership before rejecting promises; an obsolete registration still releases any lease it acquired. |
| Replay | A recording ID does not identify a load. End-of-stream retains resume intent, and changing speed preserves pause. |
| Assistant browser calls | A checkpoint revision identifies the operation. Answers remain available for retry until acknowledged; an interrupted action remains uncertain. Execution ownership is per tab. |
| Lazy SSE bodies | Returning a body acquires no connection. Consumption brackets acquisition and teardown, including exceptional exits. |
| Work queues | Dequeue and acquisition are atomic. Empty queues do not prove drainage while callbacks still own work. |
| Guest images | Resolution preserves builds used by pending creation and retained checkpoints. Maintenance preserves unregistered images and includes their bytes in its budget. |
| Development server cleanup | [Restart cleanup](../../Makefile) captures this checkout's original listeners before signalling. Clients, other checkouts, and replacement listeners do not inherit its cleanup ownership. |
| Shutdown | Partial startup retains acquired children. Drain, flush and persist while workers remain alive, then cancel them. Deadlines bound shutdown; they do not guarantee persistence. |
| Circuit breaker | Admission spans completion. Recovery admits one probe; completions from an obsolete generation cannot alter the current circuit. |
| Review claims | Work carries its acquisition token. Completed and superseded reviews use a separate finalization claim. A replaced worker cannot release its successor or overwrite its progress. An expired owner can still record failure and clean up; delayed usage remains attributable to its original attempt. |
| Event requests | Recovery retains one request and its unstarted approvals. Pause and cancel retain an explicit stop on its root; resume cannot reopen it. Explicit restart creates a new root and closes earlier requests, including failed attempts, without rewriting their history. Attempt completion and request closure share one finalizer. |
| Schema persistence | A failed dirty claim is restored without overwriting newer observations. |
| Monitor evaluation | Continuous breaches qualify independently by severity. Definition/reset changes invalidate old evaluations; unchanged applies preserve qualification and runtime history. |
| Onboarding | Admission and its job commit together. Publication owns the verified patch; redelivery cannot replace it or overwrite a retired stage's outcome. |
| Billing | The plan write and its notice intent commit together. Repeated events do not add another transition; distinct historical transitions retain their original plan changes. |

Browser implementations: [streams](../../web-components/src/live-stream.ts), [log lists](../../web-components/src/log-list.ts), [replay](../../web-components/src/session-replay.ts), [Live Tail](../../web-components/src/live-tail.ts), [schema manager](../../web-components/src/query-editor/schema-manager.ts), [wiki editor](../../web-components/src/wiki-editor.ts), [YAML editor](../../web-components/src/yaml-editor.ts), [service map](../../web-components/src/service-map.ts), [query builder](../../web-components/src/query-editor/query-builder.ts), and [refresh clock](../../web-components/src/main.ts).

[Browser-call delivery](../../web-components/src/ai-browser-call.ts) survives DOM replacement; the [checkpoint handler](../../src/Models/Apis/Investigations.hs) checks the captured revision. [SSE acquisition](../../src/Pages/LogExplorer/LiveTail.hs) belongs inside the response body's consumer.

Server implementations: [queue and circuit ownership](../../src/Pkg/ExtractionWorker.hs), [startup and shutdown](../../src/System/Server.hs), [dirty claims](../../src/Pkg/SchemaLearning.hs), [review claims](../../src/Models/Projects/ImpactReviews.hs), [routine contexts](../../src/Models/Apis/Issues.hs), [catalog persistence](../../src/Models/Apis/SchemaCatalog.hs), [monitors](../../src/Models/Apis/Monitors.hs), [monitor compilation](../../src/Models/Apis/MonitorDefinitions.hs), [onboarding](../../src/Models/Projects/OnboardingInstrument.hs), and [billing](../../src/Models/Projects/Projects.hs).

The [durable job claim](https://github.com/tonyalaribe/odd-jobs/blob/abbe2b866c107c847733fd21edce7426f226cc2c/src/OddJobs/Job/Query.hs) fixes one row identity before its status update, including resource-aware polling. [CLI chunked search](../../cli/CLI/Commands.hs) uses sequential control flow and an explicit completion/continuation outcome, preserving wire cursors.

`AuthContext.config` is the single configuration authority. Telemetry fixtures and captured agent spans have separate projects; queries, cache keys and cleanup must use the same project. Sharded tests must not delete shared fixed-project telemetry.

Limits remain explicit: regular flushes use bounded best-effort admission, while shutdown flushes wait for capacity. Mail intent is durable, but delivery remains best effort and retries may repeat an external attempt. Onboarding recovers an owned branch or PR using the full run identity, marker and verified files; this does not establish remote publication exactly once.

Existing workspace verification, native Git publication and queue-offset protocols retain their own transitions. Deliveries across queue-lock expiry and recovery after a lost final-failure callback remain review candidates. The production impact audit also remains outstanding; see the [incident note](../incidents/2026-11-30-production-watcher.md).
