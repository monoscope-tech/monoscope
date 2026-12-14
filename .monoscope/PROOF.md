# Proving changes in this repository

Reviews run in a VM that can read package registries and nothing else. Prove UI changes in the
real app, and CLI and script behaviour in the terminal.

## When not to prove

Record nothing when the diff shows the whole change: docs and the README, comments, formatting,
`.github/` workflows, `docker-compose.yml` and other deployment config the VM never runs. A recording
that only prints the changed lines proves nothing. A change to tests is not skipped: re-run the specs it
changes (see Haskell changes), on base and head, so the recording shows them run.

## Choosing the evidence

Prove a claim with the fewest pieces of evidence that settle it, each the kind a reviewer would
pick for that change:

| Change | Evidence |
| --- | --- |
| A flow of user actions (open, click, submit, see the result) | Browser recording with chapters, plus a still of the deciding state on each side |
| A static visual (label, icon, badge, menu entry, modal field) | Stills only, no video, cropped to the part that changed |
| Layout or responsive behaviour | One still per width, plus a printed dump of the measured boxes (`boundingBox()` of each column or card) |
| An HTTP endpoint, redirect, auth or header | `run 'curl -si …'` steps, a `# comment` on each saying what it sends |
| Stored data or a migration | `run "psql \"$DATABASE_URL\" -c 'select …'"` before and after, on rows that existed before the change |
| A background job, worker or engine | A scenario script printing `== 1. case` headings and each resulting state |
| Telemetry | The emitted span or log, printed with only the attributes the claim is about |

A terminal proof that only prints (colours are fine; no progress bars or full-screen tools) is shown
as a still card of everything it printed, base above head, so print what proves the claim and little
else. `run 'cmd'` prints the command, its output and its exit status as the card shows them; print a
heading first saying which side and what it shows (`echo 'After: reused code on /auth_callback'`).
Redact secrets (`sed 's/session=[^;]*/session=<redacted>/'`).

When the app or a third-party service cannot run in the VM, prove what can be proved against a stub or
a direct call, and list each stand-in in the review's substitutions: mocked for a service you replaced
("WorkOS: sessions inserted directly"), not run for a part you could not start. A claim the VM could not
run at all is blocked, one you chose not to test is skipped, each with the reason.

## Haskell changes

This repository takes the same path as every other: the prepared workspace ran `prepare.sh`, which
installed Node 22 from `.nvmrc`, ran `npm ci` (and `npm run build` in `web-components/`), `make css`,
and `cabal build all` with tests, so `dist-newstyle` holds the base's build and one focused test
recompiles only what changed. A cold build takes over an hour; if `dist-newstyle` is missing, mark
the claim unverified and say which test would prove it.

Prove a pure behaviour with the doctest or unit test the pull request adds, as the command (no setup):
`run "cabal test unit-tests --test-options='--match \"splitReplayPayload\" --fail-on=empty'"`;
`--fail-on=empty` makes the base, which lacks the new test, fail.

Integration tests and the running server need TimescaleDB with `timescaledb_toolkit` (migration 0001)
and TimeFusion; `proof-service start postgres@16+timescaledb` and `proof-service start timefusion` provide
both (TimeFusion brings its own MinIO). The harness finds that Postgres through `DB_HOST` and `DB_PORT`
only, never `DATABASE_URL`; the setup below writes both, with `TIMEFUSION_PG_TEST_URL`, to
`/tmp/proof/test.env`, so an integration test runs as
`run ". /tmp/proof/test.env && cabal test integration-tests --test-options='--match \"BillingSpec\"'"`.

## UI changes

Setup (unrecorded; it writes only under /tmp and the agent's home):

```bash
db=$(proof-service start postgres@16+timescaledb)
tf=$(proof-service start timefusion)
psql "$db" -c 'create database monoscope'
mkdir -p /tmp/proof
hostport=${db#*@}; hostport=${hostport%%/*}
printf 'export USE_EXTERNAL_DB=true DB_HOST=%s DB_PORT=%s TIMEFUSION_PG_TEST_URL=%s\n' "${hostport%:*}" "${hostport#*:}" "$tf" > /tmp/proof/test.env
server=$(cabal list-bin exe:monoscope-server | tail -n 1)
(DATABASE_URL="${db%/postgres}/monoscope" TIMEFUSION_PG_URL="$tf" PORT=8080 ENVIRONMENT=DEV \
  MIGRATE_AND_INITIALIZE_ON_START=True SHOW_DEMO_PROJECT=True ENABLE_BACKGROUND_JOBS=False ENABLE_KAFKA_SERVICE=False \
  ENABLE_PUBSUB_SERVICE=False ENABLE_OTLP_GRPC_SERVICE=False API_KEY_ENCRYPTION_SECRET_KEY=monoscope123456monoscope12345678 \
  "$server" > /tmp/monoscope.log 2>&1 &)
curl -sf -o /dev/null --retry 300 --retry-delay 1 --retry-connrefused http://127.0.0.1:8080/ping
mkdir -p /tmp/proof/sessions && echo http://127.0.0.1:8080 > /tmp/proof/app-url
```

`cabal build exe:monoscope-server` first when the change touches `src/`; it starts from the
workspace's build. For roles, insert a user and a `users.persistent_sessions` row the way the
integration tests' helpers do and write the cookie line to `/tmp/proof/sessions/<role>`; the demo
project at `/p/00000000-0000-0000-0000-000000000000/` needs no login. Finish with `proof-browser smoke`.

Command: write the proof script to /tmp with a quoted heredoc, so nothing in it needs escaping, and
run it with `proof-browser`. It records the whole window at 1280x800 and `deviceScaleFactor` 2, and
writes the stills, video, chapters and page title the review shows; see
`impact-review-worker/proof-kit/README.md` for what it writes and its exit codes.

```bash
cat > /tmp/proof.mjs <<'JS'
export default async ({ page, shot, chapter, check }) => {
  await page.goto('/p/00000000-0000-0000-0000-000000000000/log_explorer');
  chapter('Open Live Tail');
  await page.getByRole('link', { name: 'Live Tail' }).click();
  await page.waitForTimeout(2000);
  await shot('Live Tail toolbar', page.getByRole('button', { name: 'Clear' }).locator('..'));
  const clear = await page.getByRole('button', { name: 'Clear' }).boundingBox();
  const pause = await page.getByRole('button', { name: /Pause|Resume/ }).boundingBox();
  check('Clear sits on the toolbar row', Math.abs(clear.y - pause.y) <= 4);
};
JS
proof-browser run /tmp/proof.mjs          # --as admin to sign in first
```

Locate controls by role and assert on what the user sees, so the base fails and the head passes. A
thrown error prints the page's ARIA snapshot, so the next attempt sees the controls the page has.
Fields inside a collapsed section, tab or modal are hidden until you open it, and the sidebar repeats
many links, so scope a locator to its region (`page.getByRole('main').getByRole('link', …)`).

Pace the recording like a demo: hold about two seconds on each state worth seeing, and chapter only
the steps a user would take. Aim for 10 to 30 seconds. The comment's preview plays about six seconds
from the last chapter, so make the last chapter the step whose result proves the claim.

Name stills for what they frame (`Survey menu`), never for the outcome you expect, and take each with
the same locator on both sides: the comment pairs base and head stills by name. Frame the component
that changed with enough around it to place it: for a label, its toolbar or form row; for a menu item,
the open menu. `shot` refuses a frame under 240 CSS pixels wide.

For a state the app cannot produce, `web-components/bench/` mounts one component on synthetic data
without the server (`cd web-components && npx vite --config bench/live-tail.vite.config.ts --port
3098`, then that URL in `/tmp/proof/app-url`). It has no sidebar, so subtract the app's sidebar from
`--width` to match a window width.
