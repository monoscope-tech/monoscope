# Self-hosted Pi/Gondolin adapter

Monoscope runs Pi on the host and repository tools inside a local Gondolin microVM. Model APIs may be hosted; checkouts, sandboxes, evidence and orchestration run on our infrastructure.

The pinned libraries are `@earendil-works/pi-coding-agent` 1.4.0 and `@earendil-works/gondolin` 0.14.0. The [workflow and recovery guide](../docs/agent-operations.md#workflow-and-recovery) describes Haskell ownership and the adapter boundary.

## Setup

Use Node 22.19 or newer, Git, the current Monoscope CLI and a supported local hypervisor. Linux needs hardware virtualization. Image export also needs Docker or Podman, `cpio`, `lz4` and `e2fsprogs`.

Guest builds select Docker, then Podman if Docker is unavailable. Set `IMPACT_REVIEW_CONTAINER_ENGINE=docker` or `podman` to choose explicitly; building and asset export use that same engine.

```sh
npm ci --ignore-scripts
npm run build:guest
```

Built guests initialize loopback names in `/etc/hosts`, so offline tools can resolve `localhost`. Rebuild guest assets to apply this to existing images; checkpoint identity includes the guest build ID.

Build the native CLI with `make cli-build`. Set `IMPACT_REVIEW_NATIVE_CLI` if `monoscope` is not on PATH. The optional Monoscope compiler image and prepared-cache/S3 operations are documented in the [operations reference](../docs/agent-operations.md).

The optional Linux `impact-worker` image packages the native CLI and SDK runtime. See [the operator setup](../docs/agent-operations.md) for KVM, guest images and persistent storage.

## Runtime boundary

`pi-host.mjs` is a child of the Haskell CodeReview interpreter. Set `IMPACT_REVIEW_AGENT` to its absolute path and select an immutable guest image with `IMPACT_REVIEW_GUEST_IMAGE`. Haskell supplies role, prompts, tool schemas, pinned revisions, checkout metadata, private receipt paths and callbacks. Telemetry/wiki tools pass through the existing protocol and are authorized by Haskell. Candidate Git commits, bundles, admission records and fix-phase receipts are created natively. Haskell journals and acknowledges each phase before the SDK can advance. The child cannot clone or fetch application source as a fallback.

Haskell owns the fix state machine: admission, reproduction, source unlocking, candidate capture, verification and submission. The shared Haskell guest session owns the VM and executes SDK file and shell operations. The Node process forwards model tool calls to that session. Shell and mutation tools run as UID 1000. Reads use the same guest session, including image bytes and read-only skill mounts. Only the private host protocol can request arbitrary supervisor commands.

`run_regression` and `reproduce_issue` accept `testFiles: [{path, content}]` with complete new or changed regular files. Haskell generates their Git diff against the pinned base, preserving existing executable modes. Supply 1–100 unique repository-relative paths and at most 256 KiB of combined UTF-8 content; the generated patch has the same byte limit. Symlinks, directories, traversal and unchanged entries are rejected. Legacy patch inputs remain supported, but cannot accompany `testFiles`. Admission, frozen-test fingerprints and verification still apply.

The child runs only Pi: the model session, metering and skill discovery. Its `runPi` core is shared with the research runners, which supply VM-backed tools. Pi's read/bash/edit/write calls reach Haskell as `Guest` operations and run as UID 1000 with a reset environment. Role tools (regressions, reproduction, candidate capture, verification, telemetry, wiki) are Haskell handlers. Haskell also supplies the role's prompt, tool schemas, built-in tools and submission envelope, and records phases, checks and VM allocation. The child cannot clone, fetch or start a VM.

Haskell prepares admission patches through the private VM command bridge before model work. Artifact limits, patch application, file-count bounds and workspace locking remain native policy. Admission and independent review are read-only. Fixing requires host-admitted reproduction before source edits. Haskell supplies the peer’s candidate identity and exact evidence-file manifest from verified artifacts. The common SDK runner copies those bytes into the read-only VM and submits its decision through host validation. Peer review does not reopen artifacts or clone a second mirror.

The provider wrapper waits for Haskell's durable Call acknowledgement before invoking `ModelRuntime.streamSimple`. Completed usage, including compaction responses, is correlated with that start. Keep this fail-closed boundary during migration: exceptions from Pi's `before_provider_request` hook are caught by Pi and do not by themselves prevent a request.

Stderr is diagnostic only. Stdout is the acknowledged JSON-lines protocol. The child must preserve cancellation, VM cleanup, bounded output, receipt delivery and final host acceptance.

## Verification

Use the repository's long-lived Haskell test watcher:

```sh
printf '%s\n' '--match "Production impact reviews" --seed 478291220' > ../.test-args
```

The suite uses real local VMs and a deterministic loopback provider. Guest/profile/MinIO prerequisites are described in the operations reference; pending cases are not successful validation.

The guest's proof kit has its own suite: `cd proof-kit && npm ci && npx playwright install chromium && npm test`. Canary repositories for each stack live in `canaries/` (`canaries/run.sh`).

### Comparing prepared workspaces

In a disposable Linux worker container with KVM, a private reflink-capable XFS volume at `/tmp` and the browser guest mounted read-only at `/guest`, run this from the worker directory without project credentials.

```sh
XDG_CACHE_HOME=/tmp PROOF_CACHE_DRIVES=1 node canaries/benchmark.mjs 5
```

Each round builds a fresh Go repository, changes one commit, then restores head and base independently. The harness verifies the two revision and executable pairs, checks an 80-table PostgreSQL fixture through SQL and tests isolation after truncation. It fails if the first restored database misses the guest overlay. A subsequent start in the same VM must use a fresh copy. The first clone uses up to 512 MiB of private writable memory per VM. Custom template roots and guests without OverlayFS keep the copy path.

Compare `buildMs` separately from `startMs`. The latter includes bridge startup. The profile breaks down checkpoint validation, cache attachment, overlay creation and VM boot. Disk sizes count allocated blocks and can include shared extents. A zero copy count measures the restore operation alone. For interpreted apps, the listener digest identifies the interpreter. Verify application behaviour on both revisions before relying on a proof.

For a paired preboot run, append `--preboot` and allow 8 GiB for the container. Each pair gets two disposable VMs. The first pair starts on demand. Subsequent pairs get three seconds of lead time. `waitMs` runs from the simulated request until the first successful mount check, including any remaining boot time. Compare the slower side of each pair. The lead time is synthetic.

On a Linux x86-64 KVM worker, run the same benchmark with `--standby` and 16 GiB. Both 6 GiB guests pause for eight seconds. `parkMs` measures the migration to a suspended process and `waitMs` includes wake, guest clock synchronization and the first successful mount check. The same guest keeps its boot identity. The backing file is unlinked before boot and never shared with another proof. When slots, hardware or time are unavailable, checks use the ordinary verifier path.

To isolate lazy RAM restore on Linux x86-64, run `timeout 120 node canaries/ram.mjs` in a fresh container with networking disabled and no tenant volumes. QEMU pauses a shell in the release initramfs before mounting any disks. Each restore uses its own writable XFS reflink and verifies the original shell state before modifying it. `readyMs` includes cloning, QEMU startup and a serial round trip. This excludes the proof agent, network and workspace. Never attach credentials or tenant data to these clones. They share the original kernel identity and random state.

The Haskell comparison runner is `monoscope-server evaluate-impact [MODE] CASE.json RESULT.json`. Select `bounded-patch` or `checkout-harness` to run one mode; omit the selector to run both. Run it from the matching Monoscope source checkout, with `IMPACT_REVIEW_AGENT`, `IMPACT_REVIEW_USAGE_DIR`, `IMPACT_REVIEW_CACHE_DIR` and the guest/model configuration above. It uses the production CodeReview interpreter for the selected modes. Results use `native-impact-evaluation/v1`, record source/skill hashes and durable call/usage receipts, and reject an existing output file. The private rubric stays outside model input. Provider failures remain failed comparisons with unknown costs where usage is missing.

The command belongs to the server binary because it reuses server validation and effects; the public `monoscope` CLI stays DB-free. The native source-review comparison is `monoscope-server evaluate-source CASE.json RESULT.json`; insert `bounded-patch` or `checkout-harness` before the paths to run one mode. Its case has `projectId`, local `repository`, `base`, `head`, `provider`, `model`, and `pullRequest: {repo, pr_number, title, body}`. It returns a private `native-source-evaluation/v1` report with the original source-finding fields and measured receipts. This replaces the unpublished `reviewbench.mjs`/`RB_*` launcher; it is not the official ReviewBench submission envelope. Source mode has no telemetry or wiki tools and protects its checkout before inference. Production impact findings retain their existing evidence requirements. Historical comparison records remain in Git history; the [workflow and recovery guide](../docs/agent-operations.md#workflow-and-recovery) describes current behavior.
