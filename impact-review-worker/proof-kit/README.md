# Proof kit

Installed in the review guest at `/opt/proof-kit`, with `proof-browser`, `proof-service` and
`proof-stub` linked into `/usr/local/bin`. It runs on its own Node and `node_modules`, so nothing
resolves from the checkout under review. Guest commands run with a reset environment; the kit sets
what it needs itself (its Chromium lives at `/opt/proof-kit/browsers`).

## proof-browser

```sh
proof-browser run proof.mjs [--as admin] [--width 1280] [--console-panel]
proof-browser smoke
```

`run` imports `proof.mjs`, whose default export receives the kit and imports nothing:

```js
export default async ({ page, as, shot, chapter, check }) => {
  await as('member');                         // also: --as member
  chapter('Open the survey menu');
  await page.getByRole('button', { name: 'Survey' }).click();
  await shot('Survey menu', page.getByRole('menu'));
  check('menu offers End survey', await page.getByRole('menuitem', { name: 'End survey' }).isVisible());
};
```

- Headless Chromium, `--font-render-hinting=none`, `deviceScaleFactor` 2, viewport `width`x800,
  `baseURL` from `/tmp/proof/app-url`, 5 s action timeout, a dot that follows the pointer, and always
  a video.
- `as(role)` reads `/tmp/proof/sessions/<role>`: one `Cookie: a=1; b=2` or `Authorization: Bearer …`
  line, a bare `name=value` cookie, or Playwright state saved after signing in with
  `page.context().storageState({ path, indexedDB: true })`. It restores cookies and the app origin's
  localStorage and IndexedDB. Switching roles resets the previous role's storage, including sessionStorage.
  Header lines apply to the app's origin only.
  An unreadable file exits 12, so a broken login never renders the app signed out as the PR's fault.
- `shot(name, locator)` writes `<name>.png` (`locator.screenshot()`); a frame under 240 CSS px wide
  is not written and counts as a failed check.
- `chapter(text)` marks a step at the current second of the video.
- `check(name, ok)` prints `PASS`/`FAIL name`. A thrown error prints the page's ARIA snapshot and
  counts as a failure.
- `claim(name, async () => …)` runs one claim of several in a recording: it starts a chapter, turns a
  thrown error into a failed check, prints `CLAIM_PASS`/`CLAIM_FAIL name`, and lets the next claim run.
- `waitIdle({ timeout })` waits for network idle and for no `.htmx-request`, `.htmx-settling`,
  `.htmx-swapping` or `[aria-busy="true"]` for 200 ms; `false` when it timed out. Call it before
  asserting on lazily loaded content.
- `consoleErrors()`, `clearConsoleErrors()` and `expectNoConsoleErrors(name)` read the page's
  `console.error` and uncaught errors, which a run also lists at its end. `--console-panel` shows them
  in a panel at the bottom right of the video.

## Media contract

Written to `$PROOF_MEDIA` (default `/tmp/monoscope-proof-media`), which the host's `proof.sh` reads:

| File | Content |
| --- | --- |
| `<name>.png` | Stills; the host keeps the first four (glob order), each up to 2 MiB |
| `walkthrough.webm` | The video, saved when the context closes (host limit 12 MiB) |
| `chapters.tsv` | `seconds<TAB>step` per chapter, from the start of the video (host keeps 12) |
| `page.tsv` | `title<TAB>url` of the last page, URL without its scheme, for the browser frame |

Exit codes, decided after every still and the video are saved: `0` every check passed, `1` a check
failed or the script threw, `10` Chromium did not launch, `11` `/tmp/proof/app-url` is missing, not
answering or answering 5xx, `12` a session file is missing or the app answered 401 or landed on a login page.

`smoke` opens the app URL as each role in `/tmp/proof/sessions`, saves `/tmp/proof/smoke/<role>.png`
(outside `$PROOF_MEDIA`, so a setup's smoke never becomes a proof still) and ends with one line:
`proof-browser-smoke: ok admin,member` or `proof-browser-smoke: failed <code> <reason>`, with the exit
codes above. No sessions is `12`.

`PROOF_DIR` (default `/tmp/proof`) moves the app URL and sessions, for tests.

## proof-service

Preparation calls `proof-service warm postgres` for detected PostgreSQL projects. It caches
an empty, initialized cluster so ordinary starts can skip initdb. For repeatable Postgres fixtures, derive a key from the tracked migrations, seed and dependency locks.
A miss starts an empty database. After seeding, snapshot stops Postgres and stores a clean template.
Each new boot starts a private copy. Use only synthetic data. External tablespaces and WAL are unsupported.

```bash
key=$(git ls-tree -r HEAD -- migrations seed.sql package-lock.json | sha256sum | cut -d' ' -f1)
db=$(proof-service start postgres@16 --template "$key")
if [ "$(psql "$db" -XAtc "select to_regclass('fixture_ready') is null")" = t ]; then
  DATABASE_URL="$db" ./migrate
  psql "$db" -v ON_ERROR_STOP=1 -f seed.sql -c 'create table fixture_ready ()'
  proof-service snapshot postgres@16 --template "$key" >/dev/null
  db=$(proof-service start postgres@16 --template "$key")
fi
```

```sh
DATABASE_URL=$(proof-service start postgres)      # postgres://postgres@127.0.0.1:PORT/postgres
proof-service start postgres@17
proof-service start postgres+timescaledb             # TimescaleDB and its toolkit, preloaded
AWS_ENDPOINT_URL=$(proof-service bucket fixtures)    # http://127.0.0.1:PORT without credentials
proof-service start timefusion                       # postgres://postgres:postgres@127.0.0.1:PORT/postgres
```

`postgres+timescaledb` selects PostgreSQL 16, the major version with pinned extension builds.
When SQL migrations create TimescaleDB, the proof runner puts that build on `PATH` before
setup so tests can start PostgreSQL themselves. Setup can still override `PATH`. The add-on unpacks a prebuilt overlay of the same install from the `proof-extensions`
release (built by `extensions/build.sh`). `timefusion` installs the binary each TimeFusion deploy
publishes, and starts its own MinIO with a `timefusion` bucket. Use `proof-service bucket NAME` in
each test script to create or reuse a local bucket. Configure the client with the printed
endpoint, the guest's MinIO credentials below, region `us-east-1` and path-style addressing.

Installs through mise, starts on a free port with durability off, waits until the port accepts and
prints the URL; a second call prints the running service's URL. Run it as the agent account. Data
lives under `$TMPDIR/proof-services/<name>`, mise's installs under `~/.local/share/mise`, which a
workspace checkpoint keeps, so a service started during preparation is installed for every proof.

| Service | mise tool | URL |
| --- | --- | --- |
| `postgres` (18) | `github:theseus-rs/postgresql-binaries`; trust auth, socket in `/tmp`, fsync off | `postgres://postgres@127.0.0.1:PORT/postgres` |
| `mysql` (8) | `conda:mysql-server`; insecure root, no binlog | `mysql://root@127.0.0.1:PORT/mysql` |
| `redis` (8) | `conda:redis-server`; no persistence | `redis://127.0.0.1:PORT` |
| `minio` | `conda:minio-server`; minioadmin/minioadmin | `http://minioadmin:minioadmin@127.0.0.1:PORT` |
| `mongodb` (8) | `conda:mongodb` | `mongodb://127.0.0.1:PORT` |

Redpanda is unavailable because there is no standalone broker on GitHub or conda-forge.

## proof-stub

```sh
set -a; eval "$(proof-stub auth0)"; set +a
```

Starts a fake on a free port in the background and prints `KEY=value` lines, ending with `PROOF_STUB_PID` (kill it to stop the fake). The test user is
`proof-user`, `proof@example.com`, "Proof User".

- `auth0`: OIDC discovery, `/authorize` (redirects back with `code=proof-code`), `/oauth/token`,
  `/userinfo`, JWKS; RS256 tokens. Env: `AUTH0_DOMAIN`, `AUTH0_ISSUER_BASE_URL`, client id/secret.
- `workos`: `/user_management/authorize`, `/user_management/authenticate` (user + RS256 access token),
  `/sso/jwks/<client>`, `/user_management/users/<id>`. Env: `WORKOS_API_HOSTNAME`/`_PORT`/`_HTTPS`,
  `WORKOS_API_URL`, `WORKOS_API_ROOT`, `WORKOS_BASE_URL`, keys; SDKs that take the host only in code need it passed there.
- `stripe`: any `/v1/...`: a list for collection GETs, otherwise an object with a fresh id, the posted
  fields and a plausible status (`payment_intent` succeeded with a `client_secret`, checkout session
  open with a `url`). Env: `STRIPE_API_BASE`, `STRIPE_HOST`/`_PORT`/`_PROTOCOL`, test keys.
- `firebase`: Auth emulator subset, `accounts:signIn*`/`signUp`, `accounts:lookup`, token refresh,
  with unsigned tokens the Admin SDK accepts in emulator mode. Env: `FIREBASE_AUTH_EMULATOR_HOST`,
  `GCLOUD_PROJECT`.

## Tests

```sh
npm ci && npx playwright install chromium && npm test
```
