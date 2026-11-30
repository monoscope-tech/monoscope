# Production-backed source watcher during lifecycle refactoring

On 2026-11-29/30, the development source watcher used an existing `.env` targeting production PostgreSQL and TimeFusion.
Startup migrations were enabled. Codex did not check the database target before adding migrations; watcher reloads applied them before PR review.
This bypassed the repository's required review-first workflow.

## Confirmed effects

- `0314_sustained_monitor_state.sql` applied at 2026-11-29 23:22:15.253967 UTC.
- `0315_monitor_generation_identity.sql` applied at 2026-11-29 23:50:53.818774 UTC.
- Read-only production metadata checks confirmed that both stored checksums match the repository files. These applied files must remain immutable.
- Retained source-watcher scrollback contains 174 positive session-backfill reports, totaling 95,683 reported affected rows, between 2026-11-29 22:10:52 and 2026-11-30 01:43:55 UTC.
  This is a sum of reported counts, not unique rows or a complete activity history.
- The inspected backfill SQL fills missing session/user attributes from the same project and trace in a lagged 2–17 minute window.
  It preserves existing non-null values through `COALESCE`. This does not establish the full extent of production activity.

At the read-only spot check, the deployed server reported master revision `1ebe0557a66fba3076210c518421cb46ad7d5558`.
Its status endpoint and demo monitor page returned HTTP 200. These checks are not a complete impact audit.
No rollback or server deployment was attempted.

## Containment

The source watcher and its orphaned GHCi processes were stopped.
Session overrides now use the separate local `monoscope_state_audit` database and loopback TimeFusion.
External consumers, background jobs, and notifications are disabled; Kafka brokers and mail/payment credentials are cleared.
The final process's database sessions and TCP connections were checked against local PostgreSQL and TimeFusion.

A first isolation attempt retained the independent replay consumer, which is controlled separately from the main Kafka consumer.
That process was stopped too, and replay was disabled. Captured logs showed no batch/commit metrics; this is not proof that it consumed nothing.

The original `.env` was not edited and still targets production.
Before restarting this worktree's source watcher, apply `.local/state-machine-source-env.sh` **inside its tmux pane**.
Exporting overrides in another shell does not change an existing pane's environment.

## Evidence and remaining work

The original worktree retains private, mode-0600 evidence in `.local/state-machine-source-scrollback.log` and `.local/state-machine-source-backfill-evidence.json`.
These contain local production evidence and are not committed. All 174 counters were associated with backfill headers, including one wrapped header.
The absence of other retained message categories does not rule out other effects; a full production impact audit remains outstanding.
The incident is also disclosed in [PR #1154](https://github.com/monoscope-tech/monoscope/pull/1154).
