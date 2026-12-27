# Native agent operations

Use the [adapter README](../impact-review-worker/README.md) for SDK/guest setup and the acknowledged process protocol.
Build the public CLI with `make cli-build`.
Current workspace commands use the shared Haskell implementation; prototype JavaScript launchers are removed.

## Workflow and recovery

Haskell owns admission, repository identity, candidate verification, independent review and publication.
The Node adapter owns the Pi model session, metering and tool forwarding.
Repository tools run as UID 1000 inside the Haskell-owned guest.
Model tools cannot use the private supervisor protocol or start another VM.
The public CLI depends only on the DB-free shared package.

PR reviews bind the project, repository, base/head revisions, service and telemetry window.
Findings distinguish source evidence from production evidence.
Source-only evaluations have no telemetry or wiki tools.
The comparison runner keeps its scoring rubric outside model input.
Every interpreter applies the caller's response validator before accepting a result.
Failed calls and unknown costs remain explicit.

A fix follows these steps:

1. Admit a bounded reproduction against the pinned revision.
2. Reproduce the issue before source edits become available.
3. Freeze the admitted tests and retain their identities.
4. Capture the candidate commit and artifacts through native host operations.
5. Verify the exact candidate and regression artifacts.
6. Run independent review in a distinct attempt bound to that candidate.
7. Retain the explanation, media and package before publication.

`VerifiedFix`, `ReviewedFix` and `ExplainedFix` are opaque proofs.
Admission requires a nonblank bounded rationale.
The host checks both the proposed edit and the canonical staged diff for disabled tests, removed assertions, lost error reports and swallowed errors.
The independent reviewer explains the repair and the preserved checks, then cites a control in the exact retained regression.
The host checks the citation against added code. The reviewer judges whether the control exercises the right case.
Host verification checks paths, sizes, digests and artifact identities.
A model's claim that a command succeeded does not establish success.
Wiki writes and publication use shared operation records and current application authority.
Issue jobs retain their original requester, administrator ceiling and shared run.
Slack activation grants no code-publication or deployment authority.

A session checkpoint pairs the SDK transcript, VM snapshot, budgets and workflow phase.
The worker saves its manifest before pruning old snapshots.
Missing or conflicting retained state stops execution before another inference call.
Recovery preserves the original run and attempt identities.
Completed replay verifies the retained result without another inference call.
Uncheckpointed host loss can fail closed instead of resuming transient edits.
Uncertain external actions require operation-specific reconciliation.
An operation claim does not establish universal exactly-once effects.

The SDK closes before guest release, including suspension before checkout.
Close acknowledgement, input EOF and process exit share the existing cleanup deadline.
The process-group finalizer terminates remaining children and retains cleanup failures.
Run evidence, media and protected downloads stay inside the conversation inspector.
Wiki revisions retain the actual writing attempt and shared run.
Usage distinguishes model calls, missing receipts, verifier checks, workspace allocations and retained media.
Cost estimates remain separate from customer charges.

## GitHub App registration

Connecting a repository installs the configured App. All installations inherit its event subscriptions. Changing the installation URL cannot request additional webhook events.

For a new self-hosted registration, run `python3 scripts/github-app.py https://monoscope.example YOUR_ORG` with the public Monoscope URL. Omit the organization for a personal registration. Open the printed [prefilled GitHub form](https://docs.github.com/en/apps/sharing-github-apps/registering-a-github-app-using-url-parameters), choose a unique name and set a webhook secret in GitHub. Set the App slug, ID, webhook secret, private key and OAuth credentials from this registration in the corresponding variables in `.env.example`. Keep secrets out of registration URLs.

For an existing registration, edit **Permissions & events** and save changes. Keep push and PR events, including review summaries, inline comments and review threads. Resolving or reopening a thread does not request another fix. Verify a public App with `gh api apps/monoscope-bot --jq '{events,permissions}'` using its actual slug.

Enable [Deployments read access](https://docs.github.com/en/rest/deployments/deployments#list-deployments) to follow merged fixes through GitHub deployments. [Existing installations need to accept permission changes](https://docs.github.com/en/apps/maintaining-github-apps/modifying-a-github-app-registration). If a release bypasses GitHub Deployments, set `deployment.environment.name` to `production` and report the full commit SHA in `service.version` or `vcs.ref.head.revision` on live traffic. A merge alone never establishes recovery.

## Pull request triggers and proof

Monoscope reviews **Drafts and ready pull requests** by default. Automatic draft reviews require proof or an explanation of what blocked it. Marking a draft ready at the same commit does not queue a second review. Repositories can still select **Ready pull requests** or **Only when asked**.
In every mode, a repository writer can ask for a review or proof in the conversation, in a submitted review or on a line of code. Use `@monoscope review`, `@Monoscope prove it` or `@monoscope-bot please verify this`. Add a focus after the command. Monoscope checks the author’s current repository permissions, including when GitHub labels an organization admin as a contributor. It posts the queued commit in the conversation before workspace preparation finishes and adds 👀 to the requesting comment. A request on a queued revision updates the queued work. A new comment during a review requests a follow-up run even if it repeats the same words. If several arrive while the review runs, the latest one supplies the focus.

Automatic runs skip changes limited to documentation or tests. An explicit proof request asks for a recording or an explanation of what blocked it.

For a Monoscope fix, describe the change and include `@monoscope update`. Direct requests such as `@monoscope simplify this` and suggestions such as `@monoscope this could be simpler` also work. An unrecognized message starting with the bot’s handle gets command examples and queues no work. Monoscope takes the entire comment and file location as untrusted input. Auto Fix must still be authorized. The worker revises the fix from its original base and repeats regression testing, independent review and artifact verification. It replaces the bot commit on the same branch with a Git lease pinned to the previous verified commit. Pushing your own changes prevents that replacement.

Subscribe the GitHub App to `pull_request`, `issue_comment`, `pull_request_review` and `pull_request_review_comment`. Keep `pull_requests: write` for replies and `contents: write` for fix publication. A review can have an empty summary and still contain inline requests. Check both event types in the App’s recent deliveries when investigating a missed mention.

**Update generated drafts** is off by default. With this setting and an active autonomous autofix routine, the hourly sweep can use one free slot to repair failed GitHub Actions checks or reapply a draft to a newer target after a day without changes. This requires Checks read access. Only the names of failed checks are passed to the agent. CI logs stay in GitHub.

Only an open draft with its original marker, branch and verified commit qualifies. Each generated fix or requested revision permits one automatic attempt. A later reviewer request can start a new round. The agent must reproduce and independently verify the change, leaving workflows and actions intact. Publication checks the setting, current draft and base again before a leased push.

`record_proof {claim, command}` replays one bash command under asciinema in fresh verifier VMs, on the base and the head.
A passing, paired recording cited by a matching claim on another PR in this repository can have a regression ID. Inspect the suggested command and use `record_proof {claim, regression, setup}` with that ID and the current fixture. The host checks eligibility again, requires the original Git blob for a frozen test, and runs both revisions afresh. The stored setup and verdict are excluded. A changed or missing test requires a new recording with an explicit command.

**Project reach.** Besides `query_telemetry` (logs, spans and metrics), review agents have `list_issues` and `list_monitors`, read-only and scoped to the review's mapped services, and `fetch_url` for public documentation. The host fetches the page (public `https://` only, the scrape-target SSRF guard, no redirects, 512 KB), so the guest never reaches the web for it.

**Network.** Every guest (agent, proof, workspace build) can read package registries and reach nothing else: `sandbox.mjs` allows GET and HEAD to Debian apt, npm, PyPI, crates.io and rustup, the Go proxy, Hackage, Stackage snapshots and ghcup, Maven and RubyGems, sets a fixed User-Agent, and blocks internal ranges. Guest commands run as uid 1000, so a missing toolchain comes from a user-space installer (ghcup, rustup, npm, `pip --user`, `go install`) in a proof's setup, and a workspace build caches it in the checkpoint. GitHub reads (and git's upload-pack) are an accepted risk so git-pinned dependencies build, although a repository's traffic insights list visited paths, which pull request code could use to exfiltrate source.
The host decodes each cast from the check log, renders a GIF with `agg` and an MP4 with `ffmpeg`, and stores them in `projects.pr_review_proofs`.
Signed links at `/p/<project>/reviews/<review>/proofs/<file>` serve the media, so GitHub's image proxy can show the GIF without a session.
A UI proof's browser recording is drawn inside a browser window, titled and addressed from the `page.tsv` the proof writes, and its preview is an animated WebP cut from that framed video.
`plan_proofs {claims}` lists the claims before they are recorded. The review comment then updates in place as each goes from pending to running to recorded (`projects.pr_review_runs.proof_progress`), and the finished review replaces that comment. Progress updates are best effort and skipped when publication is not allowed.
One recording can prove several planned claims (`record_proof`'s `covers`), so a review can check up to twelve. Anything a recording shows broken that the PR does not claim to change is reported as a "New issue found while testing" callout. The footer asks “Accurate?” and its signed Yes and No links record `pr_review_runs.rating`.
For a browser command with no setup, the worker can reuse a browser-ready setup from the same project and repository. It skips this fallback on forks, setup-only runs, a failed setup or an unavailable comparison, and when files under `.monoscope/` changed. An explicit setup takes precedence.

Workspace preparation looks for independent services up to two directories below the root. Node projects use the lockfile’s package manager. Python services with uv and Rust services with Cargo use locked dependencies. Go modules compile tests without running test cases. The prepared build is a cache. Each proof still has to build the checked-out revision and start the services it needs.
`make ship` retags the worker image and leaves the restart to a transient unit on the worker host, which waits until no review or workspace build is running (at most 50 minutes), so a deploy never kills a review.
A claim graded `matches` or `differs` must cite a recorded proof key. The model cannot claim a recording that does not exist.
The guest image needs `asciinema`, and a writable `/dev/shm` (mounted by `guest-init.sh`). The worker image needs `agg` and `ffmpeg`.

**Clips.** The comment's preview of each side is an eight-second clip, not the whole recording. `record_proof` takes an optional `highlight`: text the command prints when the claimed behaviour shows. The clip starts a second before that output, or covers the recording's end when it never prints. Earlier output replays at once, so the clip opens on the full screen. A row under the terminal is a timeline of the whole recording, with the clip's section in blue and a dot at the current moment. The preview links to the full video.

Repositories can add `.monoscope/PROOF.md`: free-form guidance on when to prove changes and how to start the app offline.
The agent reads it from the base revision, so a pull request cannot rewrite its own rules.
[Fast proofs, by stack](proof-strategies.md) covers how to make a proof start in seconds.
Monoscope skills (`investigate`, `kql-reference`) can be mounted for the agent through `IMPACT_REVIEW_SKILLS`.

### Proof decisions and replay

With `TYPESAFE_API_KEY` configured and `PROOF_DECISION_PERCENT` enabled, the review host asks Jev independent questions about the same review step. It can rank prior checks and evidence, suggest claims to record together, and give Pi recovery hints after an inconclusive proof. When there is a confident script match, Pi receives up to three prior scripts up front and can request others by passing their `scriptKeys` to `plan_proofs`. These keys select prior commands for inspection only. They cannot be cited as proof.

The host uses failure terms from a fixed vocabulary and screenshot labels. It does not send proof output, images, commands or setup scripts to these new checks. The existing browser setup check still evaluates the setup script itself. Forks and source-only reviews skip the new decisions. The project AI allowance applies. A missing key, an exhausted allowance, an unreadable answer or a 750 ms timeout leaves the existing order and evidence rules in place.

Start with `PROOF_DECISION_PERCENT=0` to collect scores without applying them. Shadow requests still incur usage. Values 1–100 apply guidance to that percentage of PR threads or investigation conversations, selected by the last word of their UUID. Others make no pilot calls. Unset to disable.

On a repeated `run_query` with identical arguments and results, a durable investigation can suggest a different read from the tools already offered. Only tool names and counts go to Jev. The next model checkpoint keeps the hint while the tool receipt keeps the original response.

The private review outbox stores scores and usage under `sessions/<root>/decisions/`. Each filename identifies the model setting, review scope, facts and questions by digest. A resumed step reuses its receipt, including a timeout. A crash before the write can still incur another request. Pin `TYPESAFE_MODEL` to a version when comparing runs. The default alias can change between requests. The configured decision price defaults to zero, so verify pricing before comparing spend.

GitHub leads with the proof outcome and merge risk. “Also checked” counts the remaining claims, including mismatches and unfinished checks. Expand the unchecked group for the reasons. A screenshot pair can move earlier without losing either side, chapters or other media. The saved review retains the presentation choices for redraw. The grades, evidence keys, attempt limits and permission checks remain authoritative.

With evidence sharing enabled, the comment can show one cited measurement. Jev ranks columns against the finding in the existing presentation batch. The renderer calculates ratios from named conditional counts and totals, ranks named conditional counts, or shows a changing time series. A single sampled span can show its duration without exposing the trace ID or body. Truncated results and out-of-window buckets cannot establish exposure. Service traffic alone does not establish how many requests reach the changed code.

For a rollout, compare similar repositories and change sizes. Track time to first recording, inconclusive attempts, Pi calls, project AI spend and verified claims per review. Check the `Proof decision` logs for phase, outcome, replay, latency and usage. Inspect any drop in verified coverage or increase in missing caveats before expanding a rollout.

## Sharing one host fairly

Reviews, proofs and workspace builds can share a host with ingestion and the web server.

- **Host slots:** every VM takes a lock-file slot under `IMPACT_REVIEW_VM_SLOT_DIR` (default `/tmp/monoscope-vm-slots`), shared by every process on the node. There are three pools, so nested VMs cannot deadlock: agents (a quarter of the cores), verifiers (2) and builds (1). `IMPACT_REVIEW_VM_SLOTS=agents,verifiers,builds` overrides the defaults. Under k3s, each node counts its own slots.
- A 12 GiB build takes two slots. On the 64 GiB production worker, set `IMPACT_REVIEW_VM_SLOTS=6,4,3` in `/etc/monoscope/impact-worker.env` and let the worker restart when idle. One large build and one standard build can run together, leaving four verifier slots. Compare `sandbox.prepare.slot_wait_ms` and `sandbox.prepare.checkout_ms` with the restore, script and checkpoint phases in the same cache event. The end-to-end `sandbox.prepare.duration_ms` also includes the initial fetch and worker overhead.
- **Admission in the queue** `claimRun` normally admits two reviews per project across nodes. An explicit GitHub review or proof request can run as a third review if at least one agent slot remains free on the node. Each lease records its node. Claims take turns under an advisory lock, so concurrent workers cannot overshoot. The rest wait in the job queue and retry every 15 s, so waiting never spends a review's 45-minute budget. A busy agent slot fails within 45 s; a check waits up to five minutes for a verifier slot, because a check that never ran still costs a proof attempt.
- **Preboot.** On hosts with at least four verifier slots, a paired proof plan, a successful exploratory check or a requested retry can start two fresh standard VMs. The last two slots hold a pair for up to 180 seconds when both VMs are suspended or 45 seconds otherwise. Waiting pairs yield to other verifiers. Each pair serves at most one matching comparison. Use `sandbox.ready_ms` for the wait after a prebooted check was requested. Report advance work (`sandbox.preboot_ms`) and wake time (`sandbox.wake_ms`) separately.
- **Check size:** check VMs are 4 vCPU and 6 GiB until one of a repository's checks runs out of memory (the guest's `oom_kill` count, since build tools report a killed compiler in their own exit codes). Its checks then run at 12 GiB from the next review (`projects.pr_review_environments.vm_shape`) and hold two verifier slots, acquired together. CPUs stay at 4 so warm workspaces serve both sizes.
- **QEMU seccomp:** the worker image puts a `qemu-system-*` wrapper first on `PATH` that adds `-sandbox on` with obsolete, elevateprivileges, spawn and resourcecontrol denied.
- **CPU priority:** sandbox bridges, their VMs, `agg` and `ffmpeg` run under `nice -n 19` (plus `ionice -c2 -n7` where it exists), so ingestion and web requests preempt a guest's compile.
- **Charged attempts:** every `record_proof` attempt counts against the budget of three, failed ones included. It also spends the query budget. The count survives a resumed session, and stored proofs are capped per attempt.

## Warm workspaces

Every queued review also queues `PrepareReviewWorkspace` in `background_jobs_long`. The runner allows eight concurrent jobs with a 61-minute timeout. When a build for the same project and repository is in progress, the next request releases its runner and retries after 30 seconds. A queued review build is skipped once no current PR needs its base. The main queue's 10-minute timeout is also its stale-lock threshold, so it cannot hold builds. The job makes the workspace checkpoint at the pull request's base available, outside any review's budget. A review waits while its base's build is queued or running, so its proofs run in the prepared workspace; a failed build releases it to run cold.

- **One build per base:** a run records its pull request's base when it is queued. A review queues a build only when none is waiting for the same project, repository and base, and the build needs no GitHub fetch beyond a token.
- **Local checkpoints.** The worker looks for a verified checkpoint before checkout. With `PROOF_CACHE_DRIVES=1`, it leases the read-only disk and boots an overlay. A head delta depends on that lease. On Linux, preparation can reflink a verified QEMU checkpoint backed by the current raw guest image. The worker checks the private clone and trims the old metadata trailer before boot. This avoids copying guest changes during the next checkpoint. A relocated checkpoint whose root path needs repair gets a private clone. Explicit checkpoint archiving and pinned restores remain available.
- **Outcome:** the job logs how the checkpoint arrived: cached, restored, or built cold, warm, or cold after a failed warm start. The last is logged for attention, with the warm start's error, and a build also notes why a configured restore did not supply the checkpoint. Every job records its wall-time on `monoscope.impact_review.workspace.prepare.duration`, by `outcome` (`cached`, `restored`, `warm`, `cold`, `cold_after_warm`, `failed`), so its count by outcome is the warm-start rate.
- **Fresh nodes.** On a repository disk miss the worker tries the project's lockfile-keyed zstd archive for up to 25 seconds. Maintenance compresses trimmed, immutable disks in the background after a lockfile change or a new promotion at least a day after the last backup. Each disk is split into 64 MiB Zstandard frames. Maintenance uploads missing or aging frames within that project and repository, then replaces the lockfile index. The maintenance report records compressed bytes uploaded and reused. Recovery fetches each distinct frame once, checks its length and SHA-256, and decompresses in order with a 16 or 32 GiB file limit matching the index. Older single-file archives remain readable. Workers without cache drives use the previous checkpoint archive and lineage pointer.
- **Guest upgrades.** An image change still uses a fresh root disk. If the repository ignores `target/` or `dist-newstyle/`, the build links it to the private cache for the installed compiler versions. On a Cargo checkout the worker restores source modification times only for identical Git blobs at the same path and mode. It always runs the preparation recipe and checks the tracked source.
- **Warm starts.** A new base uses the newest retained checkpoint with the same repository, image, script and dependencies. With cache drives enabled, a default branch build only accepts another trusted build. When only the script changes, a completed trusted build can seed the new recipe if no matching checkpoint survives. The verifier checks out tracked files as their owner so it can leave cached artifacts untouched. Private builds keep a separate unfinished disk. In the VM, `.git` is replaced with the host's checkout of the new base, because the build script could write the old one. Gitignored output (`target/`, `dist-newstyle/`, `node_modules/`) is kept, and the preparation script reruns, compiling incrementally. The result is stored under the exact key, and the same source fingerprint checks apply. If a warm start fails, the host retries cold once within the same time budget.
- **Cache isolation.** Scratch and cache directories must share a reflink-enabled filesystem. Each VM writes a private disk. A 12 GiB VM gets a 32 GiB sparse disk from its first build. Standard VMs start at 16 GiB and grow their private copy to 32 GiB once 12 GiB is allocated. Only the guest resizes a cloned filesystem. A checkpoint keeps its own read-only `cache.ext4` beside `baseline.qcow2` so reviews and interrupted builds resume with the dependencies they compiled against. Only a clean preparation at the authenticated remote HEAD can replace the project and repository's disk, under a lock and only if the previous generation still matches. Fourteen days of inactivity, the configured storage budget, or less than 20% free space trigger oldest-first eviction. Leased generations stay pinned.
- **Guest data.** The public disk comes from a fresh image with public packages only. Guest mounts merge those files and the Cabal seed with private writes. Keep credentials and real data out of builds and fixture scripts. Use [PostgreSQL templates](../impact-review-worker/proof-kit/README.md#proof-service) for migrations and synthetic data.
- **Monitoring.** Check the Sandbox cache and Sandbox restore events for hit source, promotion, allocated bytes, restore time and bytes copied. Preparations with a cache drive log separate restore, script and checkpoint times in milliseconds. Maintenance reports host utilization as `diskUsedPercent`. PostgreSQL starts emit template hits and readiness time on stderr.
- **Locking:** a build no longer holds the project lock while compiling. Only publication is locked, and a build that loses the race is discarded.

## GitHub proof checks

Grant the GitHub App [write access to checks](https://docs.github.com/en/rest/checks/runs#create-a-check-run). In the repository's review settings, choose **GitHub proof check**. It starts off. Only reviews allowed to publish without approval can start a check.

- **Fail on contradicted claims** reports inconclusive claims as neutral.
- **Require every claim to be proven** requests recordings and fails on missing, inconclusive or contradictory evidence. Automatic reviews of just docs or tests conclude neutral.

To enforce the result, require **Monoscope Proof** from the app in the [branch rules](https://docs.github.com/en/repositories/configuring-branches-and-merges-in-your-repository/managing-protected-branches/about-protected-branches). GitHub accepts neutral results. If reviews run only on request, a reviewer must request one before a required check appears. Remove the requirement before disabling the check.

## Proof helpers

Both revisions receive the same Bash functions during setup and recording. Start dependencies in setup and verify an observable result in the recording.

- Feed `proof-user editor` into a repository fixture or local registration flow. It emits a name, role and synthetic email address. Add a positive index (`proof-user editor 2`) for a repeatable, distinct UUID, username and email. It grants no permissions.
- Launch a service or queue consumer with `proof-start jobs ./worker`. Output and the PID stay in `/tmp/proof/jobs.log` and `/tmp/proof/jobs.pid` in that VM.
- Use `proof-await test -s result.json` for a read-only readiness or completion condition, then assert the result. A condition has 60 seconds to succeed. For finite workers, `proof-start --job send ./worker --once` and `proof-await --job send` also carry the exit code across the setup and recording shells. A file left by a failed job cannot establish success.
- For a timing claim, assert the result in `command` and pass `"benchmark": ["./benchmark", "fixture"]` to `record_proof`. The workload runs as a separate process in `/workspace`. It must read repeatable inputs and print the same nonempty result (at most 4 KiB) on every invocation. Build and seed in setup. After two warm-ups the host measures 15 executions per revision, including process and guest command overhead. It reports both medians only when outputs match and the intervals from the fourth to the twelfth sorted samples are disjoint. A head-only deployment replay cannot remeasure the difference.

## Proof recipes

`record_proof` takes an optional `setup` script. It runs before the recording and is not recorded: build and start the app, migrate, seed, and wait for it. The proof fails if the setup moves the commit or changes a tracked file, so the recording always shows the revision under review. When a proof's head recording succeeds, the host stores that setup as the repository's recipe (`projects.pr_review_proof_recipes`). The next review's prompt carries it verbatim, and the agent passes it back unchanged. Each proof logs whether its setup was reused, changed or absent, which measures how deterministic proofs are.

Setups use the guest's [proof kit](../impact-review-worker/proof-kit/README.md), the same for every repository: `proof-service start postgres` and other services installed on demand through mise, `proof-stub` for Auth0, WorkOS, Stripe and Firebase, and `proof-browser` for UI proofs and for `proof-browser smoke`, which checks each saved login in a real browser.

## Prepare a project workspace

Use a private request containing `projectId`, a credential-free `repository` and its exact `base` revision.
Keep the trusted preparation script outside customer checkouts.
Dependencies come from the pinned guest image, an explicit host-owned archive, or the package registries guests can read; preparation has no network credentials.

```sh
monoscope workspace prepare \
  --request /private/baseline.json --checkout /private/checkout \
  --script /private/prepare-project.sh --image /private/guest \
  --cache /private/agent-cache --bridge /path/to/impact-review-worker/sandbox.mjs
```

Set `IMPACT_REVIEW_PREPARE_SCRIPT` and `IMPACT_REVIEW_CACHE_DIR` to those same inputs on the worker. The worker image sets both: `impact-review-worker/prepare.sh` builds every repository the same way, Monoscope's included: the toolchains it pins through mise, every lockfile's packages, cabal, Cargo, Go and Python, so a stack it cannot build simply starts cold. Workspace builds and checks run in 4-CPU, 6 GB VMs, so the worker image sets `IMPACT_REVIEW_VM_SLOTS=4,2,1` (about 22 GB of VMs) and its container gets 32 GB.
For explicit dependencies, add `--dependencies /private/dependencies.tar` and set `IMPACT_REVIEW_DEPENDENCY_ARCHIVE`.
A configured archive requires a matching prepared workspace; a miss stops before inference.
Checkpoint identity binds the project, repository, base, image, script and dependency bytes.
The loader checks the disk digest and uses a private copy-on-write overlay.
Running processes and watchers do not survive disk-only checkpoints.

## Native checkpoint archive and restore

`monoscope workspace archive` and `monoscope workspace restore` use the existing Haskell MinIO SDK. Supply the same `--request`, `--cache`, `--image`, `--bridge`, `--script` and optional `--dependencies` arguments as workspace preparation, plus `--remote /etc/monoscope/workspace-store.json`. This is an operator interface; the agent receives no storage credentials or remote-storage tool. Existing jobs do not automatically archive or restore a cache miss yet.

The private JSON configuration requires `endpoint`, `bucket`, `region`, `accessKey`, `secretKey`, and `maxBytes`. Use an explicit endpoint on your servers and an existing private bucket. `maxBytes` limits one checkpoint's logical size; it is not a total disk quota. For example:

```json
{
  "endpoint": "https://minio.internal:9000",
  "bucket": "monoscope-private",
  "region": "us-east-1",
  "accessKey": "REPLACE_WITH_HOST_CREDENTIAL",
  "secretKey": "REPLACE_WITH_HOST_SECRET",
  "maxBytes": 536870912
}
```

Keep this file outside repositories with mode `0600`. Endpoint user info, query strings and fragments are rejected; TLS verification remains enabled. The CLI reads bounded regular files and never sends this configuration to Gondolin. It does not create a bucket or select a managed endpoint.

Objects use `agent-workspaces/v1/PROJECT/IDENTITY/`. The identity includes repository, pinned base and image build, preparation-script digest, and optional dependency archive digest/size. Archive verifies the local entry, streams the disk to `DISK_SHA256.qcow2`, checks the stored size, then publishes the digest-associated `DISK_SHA256.json` manifest followed by `manifest.json`. A request with `expectedCheckpoint` restores through its digest manifest, independently of the latest pointer. The disk hash is not an S3 ETag.

Restore verifies bounded metadata and the exact identity before downloading. It enforces both the configured size limit and declared byte count, checks SHA-256, inspects the checkpoint's image ID, and normalizes the manifest's image directory to the current host. It publishes a synced local directory only after these checks pass. Failure removes temporary restore files. A valid local hit avoids remote transfer; a corrupt local entry fails closed. The pinned base image must already be available on the destination host. No guest RAM, process or watcher state is restored.

Transfers retain private project-scoped records in `CACHE/PROJECT/transfers/`. Each records identity, direction, start time, and started/completed/failed outcome. Completion includes checkpoint bytes/digest and elapsed time; failed or interrupted transfers have unknown transferred bytes. All are explicitly unpriced. These records are not yet ingested into customer usage summaries and do not establish storage byte-time, total network traffic or charges. SIGKILL can leave a started record and temporary files; orphan reconciliation and automatic cleanup remain pending. Remote blob/multipart retention is also not configured by this command.

## Native checkpoint eviction

Run `monoscope workspace prune --request /private/prune.json --cache /srv/monoscope/cache --remote /etc/monoscope/workspace-store.json`. The request is `{"projectId":"PROJECT_UUID","maxBytes":536870912}`; zero is allowed when all idle archived entries should be considered. This is an explicit operator command, not an automatic job scheduler or an agent tool.

The budget covers that project's `workspaces/` and `leases/` trees. Counts come from native `du -sk`, using allocated KiB converted to bytes and deduplicating hard links across those trees. Filesystem compression/cloning can affect reported allocation. This does not measure total server free space, Git mirrors, shared toolchain images, journals or billable storage byte-time. The remote configuration's `maxBytes` remains a separate per-checkpoint transfer limit.

The pruner visits entries by `last-used.json`; successful native lookups refresh this separate marker. Legacy entries without a marker use manifest creation time. Manifest and disk fingerprints stay unchanged. Before eviction, Haskell checks the owned directory's names, manifest identity, directory key and disk digest. The matching per-digest S3 manifest must have the same identity, hash and size, and a bounded streamed read must hash to that digest. A same-size corrupted remote object cannot authorize local deletion. Invalid, unarchived or unavailable entries remain local.

Live immutable lease references pin their canonical entry. Lookup, lease acquisition, lease cleanup, archive, restore and prune share a project lock, so eviction cannot race a new reference. The lock is released while the borrower uses its lease; pruning holds it during remote verification. That verification can delay cache operations for this project. Other projects have independent locks. Safe entries retire through a private temporary directory before removal; ordinary exceptions clean it up.

The JSON report includes `beforeBytes`, `afterBytes`, `leaseBytes`, `targetBytes`, typed entry outcomes and unrecognized names. If retained entries or lease allocation leave the cache above target, the command prints the report and exits unsuccessfully. It does not claim the budget was met or delete active/unverified state to force it. Unknown names, directory symlinks, unexpected entry contents, other projects, Git mirrors and toolchain images are preserved.

Restore and eviction stages hold a native file lock beside their journal for their entire lifetime, including cleanup. Maintenance reports a locked stage as pinned; process exit releases that ownership. Stages without a regular lock sidecar remain local because their ownership is unverified. Persistent `.json.lock` files are metadata, not journals.

Private journals in `CACHE/PROJECT/prunes/` retain started, running and finished states, the partial/final report and elapsed time. Elapsed time includes the initial inventory; a journal starts before scanning entries. A stopped run can leave an incomplete journal. Resource costs remain unpriced, and these maintenance records are not yet customer usage or charges. SIGKILL can also leave `.prepare-*`, `.restore-*`, `.evict-*` or lease directories. They remain visible in allocated usage; safe orphan reconciliation, remote retention and automatic admission control remain unfinished. Host maintenance below automates verified archive and eviction.

### Automatic host cache maintenance

Set `IMPACT_REVIEW_WORKSPACE_MAINTENANCE` to a local JSON configuration file:

```json
{"cacheDir":"/var/lib/monoscope/cache","remote":"/var/lib/monoscope/workspace-remote.json","maxBytes":128849018880}
```

`remote` is the same file `IMPACT_REVIEW_WORKSPACE_REMOTE` names: `{"endpoint","bucket","region","accessKey","secretKey","maxBytes"}`, where `maxBytes` caps one checkpoint upload, not the bucket. Keep both files in the worker's data volume, owned by its `monoscope` user and mode 0600. The server starts a local maintenance fiber only when this setting exists. Each configured application instance, including consumer-only instances, checks its own configured cache on startup and every five minutes after a pass ends. A cache-root file lock serializes instances sharing that directory. This uses the existing Haskell workspace effect; no JavaScript service or managed scheduler is involved. Run the same pass manually with `monoscope workspace maintain --config /etc/monoscope/workspace-maintenance.json`.

The host budget measures allocated bytes across the entire cache root with native `du -sk`, including Gondolin's own `gondolin/` cache of guest images. Resolution never evicts another build. Maintenance protects the configured current and previous guest images and any image referenced by a retained workspace. Other images expire after three idle days. When over budget, maintenance rechecks and removes the oldest idle imports over a day old before pruning workspaces. It visits the largest projects first, in per-project LRU order. Active immutable lease links remain pinned. A missing or invalid remote copy causes a valid idle checkpoint to be uploaded through the existing transfer journal. The pruner streams and verifies the stored SHA-256 before removing the local checkpoint. Existing valid remote copies avoid another upload. Restore keeps the existing disk-checkpoint contract; running processes and RAM are not restored.

Unknown entries, invalid checkpoints, unavailable archives and active leases remain local. Their bytes still count toward the host budget. Unknown project directories are reported and preserved. Maintenance returns the final allocation, per-project reports and failures; the CLI exits unsuccessfully and the server logs attention when the budget is unmet or a project pass fails. Passes under budget avoid creating per-project prune journals or transferring checkpoints.

This is a periodic reclamation budget, not an allocation quota: active workloads can grow between passes. Maintenance never deletes from object storage; a bucket lifecycle rule bounds it (production expires `agent-workspaces/` after 30 days). An expired checkpoint costs a cold build on nodes without it, and a pass that prunes re-uploads it first. SIGKILL lease/VM orphan reconciliation remains separate work. Transfer and prune records retain explicit unpriced status; customer billing ingestion and storage byte-time pricing remain unfinished.

### Recover interrupted checkpoint staging

New restore and eviction operations write a private project-scoped record under `stages/` before creating scratch data. The record binds a UUID directory to its operation, identity, phase and timestamps. Recovery runs before budget eviction, including when the cache is under budget, and skips projects whose native lock is busy.

Only registered restore and eviction directories are eligible. Recovery preserves unknown names, symlinks, hard links, invalid metadata and mismatched project identities. Partial downloads can be discarded after the native writer releases the project lock. Completed staged checkpoints and interrupted evictions require a fresh streamed SHA-256 check of the archived bytes before deletion. A durable reclaiming phase supports retry after a crash during deletion. Records retain unpriced status.

Unregistered legacy scratch directories, preparation directories and leases remain protected. This does not recover orphaned VMs or establish allocation admission. Gondolin 0.13.0's installed `vm/core.js` stops the VM before materializing a checkpoint; the restore bridge only reads checkpoint metadata. Preparation and lease recovery still need their own lifetime proof.

## Optional Linux agent image

`Dockerfile` has an `impact-worker` target for an agent-enabled server. The default `production` target retains the ordinary server runtime. The worker adds the native CLI, Node 24, locked Pi/Gondolin modules, bundled skills, QEMU, Git, FFmpeg, Graphviz and a checksum-verified GitHub CLI 2.103.0 with attachment support. Research runners, build commands, host `node_modules`, guest images and local research artifacts are excluded from that runtime.

GitHub builds production images; this Mac builds the worker image on top of them, with OrbStack and Rosetta
AMD64 emulation. Use the local `orbstack` Docker context and `monoscope-local-amd64` builder, and inspect
their endpoints first; the socket must be local. Do not use an SSH builder or a production server.
The [local CI reference](local-ci.md) defines builder setup and final signoff.

The optional worker target can be built locally after implementation and focused verification:

```sh
DOCKER_CONTEXT=orbstack docker buildx build --builder monoscope-local-amd64 \
  --platform linux/amd64 --target impact-worker --load \
  -t monoscope-impact-worker:local .
```

This command builds a local image; it does not authorize deployment.
Production deployment requires a merged, verified commit and separate authorization.

The CLI wrapper clears the server's `GHCRTS` before executing the separate binary. Image builds run the CLI as `monoscope` with the server's `GHCRTS` still set, import the actual adapter modules, check bundled skill paths, and check GitHub attachment support. These are packaging checks; upload authorization still depends on a suitable credential and the native publication gates.

On a Linux host, grant only the KVM device and its numeric group, mount an explicit immutable guest directory read-only, and retain the private data volume:

```sh
docker run --rm --device /dev/kvm --group-add "$(stat -c %g /dev/kvm)" \
  --env-file /secure/worker.env -e CONSUMER_ONLY=False \
  -e IMPACT_REVIEW_GUEST_IMAGE=/guest \
  --mount type=bind,src=/srv/monoscope/guest,dst=/guest,readonly \
  --mount type=bind,src=/srv/monoscope/guest.prev,dst=/guest.prev,readonly \
  --mount type=volume,src=monoscope-agent-data,dst=/var/lib/monoscope \
  monoscope-impact-worker:local
```

The environment file supplies the existing application database, storage and model configuration. Credentials remain runtime inputs. The image's private cache and receipt defaults are `/var/lib/monoscope/cache` and `/var/lib/monoscope/usage`; Gondolin's cache shares that data volume. Bind mounts must permit the image's `monoscope` user to write these directories. Configure host maintenance separately with the existing maintenance JSON; unregistered SDK/image cache data remains protected and can leave the soft budget unmet.

### Production worker deploys

Production runs the worker as the `monoscope-impact-worker` systemd unit on the KVM host, from `ghcr.io/monoscope-tech/monoscope-impact-worker:current`. CapRover never rolls it, so the host follows production itself:

- Once GitHub has pushed a master commit's production image, `make image-follow` (under launchd on the Mac) produces the worker image for that tree, as do `make deploy-image` and `make ship`, tagged `tree-<tree>`. `release.sh worker` fingerprints only what the worker runs (`WORKER_PATHS`: Haskell sources, CLI, proto, cabal files, `Dockerfile`, `impact-review-worker/`, and the base images). A merge that changes none of those, such as a frontend, test, doc or CI change, is retagged onto the existing image in seconds instead of rebuilt.
- `monoscope-worker-follow.timer` runs `scripts/ci/worker-follow.sh` every 2 minutes. It reads the source tree of the image CapRover runs and pulls that tree's worker image. If the image's `io.monoscope.worker-inputs` differs from the running worker's, it swaps `:current` and restarts once no review is running, waiting at most 50 minutes. Equal inputs mean no restart. A deploy through CI therefore reaches the worker without CI having any access to the host.
- `make worker-follow-install` installs or updates the timer (once per host). `make deploy-worker` builds the worker image for `HEAD` and runs the follower immediately.

Run regular server mode because `CONSUMER_ONLY=True` skips odd-jobs. Dedicated job routing remains a follow-up. The runtime receives no Docker socket. Guest creation is a trusted operator build step; repository agents use the offline VM and approved tools.

**Refreshing the guest.** Run `DOCKER_CONTEXT=orbstack MONOSCOPE_BUILDER=monoscope-local-amd64 make deploy-worker` on the Mac. When the fingerprint in `/srv/monoscope/guest.inputs` changes, the local amd64 builder produces the guest and public package disk from the merged tree. The worker receives completed assets. Its `monoscope-guest-rebuild` unit runs canaries before swapping the guest, retains `guest.prev`, and restarts after active work drains. Check `journalctl -u monoscope-guest-rebuild` and the live guest build ID.

Current verification and limits are recorded in the [consolidated review](reviews/2026-11-01-agent-cross-module-review.md). Building this target does not deploy it.
