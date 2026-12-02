# Production-backed development watcher

During lifecycle refactoring, Codex missed that the existing development watcher targeted production with startup migrations enabled.
Watcher reloads applied `0314_sustained_monitor_state.sql` and `0315_monitor_generation_identity.sql` before PR review.
The existing backfill timer also wrote telemetry while connected. This bypassed the repository's review-first workflow.

The watcher and its orphaned processes were stopped. Its replacement uses isolated local PostgreSQL and TimeFusion,
with external consumers and notifications disabled. A later connection check found self-telemetry still exporting remotely;
the watcher was stopped again and its SDK exporters disabled with loopback endpoint overrides. Delivery scope is unverified.
An independent replay consumer was also stopped during containment.
The original environment file still needs explicit local overrides before a watcher restarts.
Overrides must be applied inside the watcher's tmux pane; exporting them in another shell does not change that pane.

Read-only checks confirmed the applied migration checksums match the repository. Both files must remain immutable.
No rollback or server deployment was attempted. Spot checks do not establish the full impact; that audit remains outstanding.
Detailed operational evidence is retained locally rather than in this public note.
The change and containment are disclosed in [PR #1154](https://github.com/monoscope-tech/monoscope/pull/1154).
