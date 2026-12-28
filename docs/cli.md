# Monoscope CLI

The `monoscope` CLI provides terminal access to your observability platform — search logs and traces, query metrics, manage monitors and dashboards, triage issues, and more.

## Installation

```bash
curl https://monoscopehq.com/install.sh | sh
```

Detects your platform (Linux/macOS, x86_64/arm64), downloads the latest release, verifies the SHA256 checksum, and installs `monoscope` to `~/.local/bin`. If `cosign` is installed, it also verifies that the checksums were signed by this repository's release workflow for that tag, and asks GitHub's API whether the signed commit is on master; without `cosign` neither is checked.

**No prerequisites.** The CLI is one binary. It does not need `libpq`, `librdkafka`, `protobuf` or Homebrew — it links only libraries every Linux distro and macOS already ship (libc, zlib, ncurses). This is enforced on every release build by `scripts/check-cli-linkage.sh`, not just intended.

**Specific version:**

```bash
curl https://monoscopehq.com/install.sh | sh -s v1.2.3
```

**Custom install directory:**

```bash
curl https://monoscopehq.com/install.sh | MONOSCOPE_INSTALL_DIR=/usr/local/bin sh
```

**Upgrade to latest** (re-running the install script upgrades automatically if a newer version exists):

```bash
curl https://monoscopehq.com/install.sh | sh
```

If the installed version is already current, the script exits with "already up to date". To force reinstall the same version, pass `--force`:

```bash
curl https://monoscopehq.com/install.sh | sh -s -- --force
```

## Authentication

**Browser-based login** (interactive — opens browser automatically):

```bash
monoscope auth login
```

Run it once per account to use projects from several logins. `-p`, `MONOSCOPE_PROJECT` and the
`project` setting take a project's name or UUID, and the login that has the project is used:

```bash
monoscope projects list                  # every project, with its account
monoscope -p checkout-prod issues list
monoscope projects use checkout-prod     # set the default
```

**Token login** (non-interactive / CI):

```bash
monoscope auth login --token <your-api-key>
```

**Check auth state:**

```bash
monoscope auth status
```

**Log out:**

```bash
monoscope auth logout EMAIL   # end one account's login
monoscope auth logout         # end every login
```

## Configuration

### Environment variables

| Variable | Description |
|---|---|
| `MONOSCOPE_API_KEY` | API key — takes precedence over stored token |
| `MONOSCOPE_PROJECT` | Default project, by name or UUID |
| `MONOSCOPE_API_URL` | API base URL (default: `https://api.monoscope.tech`) |
| `MONOSCOPE_FORCE_COLOR` | Set to `1` to keep colored table output when stdout is piped (otherwise auto-detect switches to JSON) |
| `MONOSCOPE_DEBUG` | Set to `1` to print every outgoing request to stderr (same as `--debug`) |

### Config files

Config is resolved in this order (later values win):

1. `~/.config/monoscope/config.yaml` — global config
2. `.monoscope.yaml` — project-local config (searched up from cwd)
3. Environment variables

**Interactive setup wizard:**

```bash
monoscope config init
```

**Set/get individual values:**

```bash
monoscope config set project <name-or-uuid>
monoscope config set api_url https://your-instance.example.com
monoscope config get            # show all
monoscope config get project    # show one value
```

Valid config keys: `api_url`, `project`, `api_key`. API keys are redacted in
command output. `config init` requires an interactive terminal; use `config set`
and `auth login --token` in scripts.

## Global flags

Every command accepts these flags:

| Flag | Description |
|---|---|
| `--project/-p <name-or-uuid>` | Override the project for this invocation |
| `--json` | Emit JSON (forced anyway when stdout is piped) |
| `--yaml` | Emit YAML |
| `--table` | Force pretty-printed table (overrides pipe → JSON auto-detect) |
| `--debug` | Print every outgoing request URL to stderr |

When more than one output flag is set, precedence is `--json` > `--yaml` > `--table`.

## Output modes

- `table` — default when stdout is a TTY. Unicode box-drawing renderer
  with severity colouring, terminal-width truncation, and a pagination cue under
  list output. Set `MONOSCOPE_FORCE_COLOR=1` to keep colours when piping.
- `json` — default when stdout is a pipe. Pretty-printed JSON envelope, stable
  shape for `jq` and agent consumption.
- `yaml` — config-friendly. Round-trips cleanly through `apply` for monitors and
  dashboards.

Event-shaped commands (`events`/`logs`/`traces` `search` and `tail`) additionally
take `--format/-f` to pick the terminal shape:

| `--format` | Shape |
|---|---|
| `line` (default) | One event per line: time, severity, service, duration, message, trace id. What you want when scanning a stream. |
| `table` | The bordered column table. Better when the columns matter more than the flow — aggregate queries fall back to it automatically. |
| `logfmt` | `key=value` pairs. Greppable, and what most log shippers expect. |

`--format` is ignored under `--json`/`--yaml`, where the envelope is the output.

---

## Status

One screen answering "is anything wrong right now" — throughput and error rate
over the window, the busiest services, open issues, and any monitor currently
alerting. Four requests instead of four commands:

```bash
monoscope status              # last hour
monoscope status --since 24h
monoscope status --json       # {since, events, errors, open_issues, alerting_monitors}
```

A panel whose query fails says so inline rather than rendering as an empty
chart — an unavailable panel and a quiet one are not the same thing.

## Open in the browser

```bash
monoscope open trace a1b2c3d4                    # the trace waterfall in the UI
monoscope open issue <issue-id>
monoscope open dashboard <dashboard-id>
monoscope open logs 'severity.severity_text=="error"' --since 6h
monoscope open monitors
monoscope open project --print                   # print the link, don't launch
```

The host is read from the server (`/api/v1/me`), not guessed from the API URL,
so self-hosted deployments and split API/UI hostnames both work. `--print`
gives you a link to paste into an incident channel.

---

## Logs & Traces

Logs and traces share the same event storage. `logs` and `traces` are aliases for `events` with a kind filter pre-applied.

### Search

The positional `QUERY` argument is **KQL** (the same query language used in the web UI). Equality uses `==` with double-quoted strings; combine with `and`/`or`/parens. **Bare strings (no KQL operators) are auto-rewritten to `body has "X" or summary has "X"`**, so `monoscope logs search POISON_ROW_DROPPED` just works.

```bash
# Bare-string full-text search (rewritten to body has "..." or summary has "...")
monoscope logs search POISON_ROW_DROPPED --since 24h

# All events from a service in the last hour (default --since=1H, matching the UI)
monoscope logs search --service checkout-api

# Only error-level logs in the last 30 minutes (--level normalises to upper-case)
monoscope logs search --level error --since 30m --limit 50

# Free-text search inside the log body
monoscope logs search 'body contains "payment failed"' --since 1h

# Filter by attribute (any field from `monoscope schema`)
monoscope events search 'attributes.http.response.status_code >= 500' --since 1h

# Absolute time range
monoscope traces search --service auth \
  --from 2026-04-01T00:00:00Z --to 2026-04-02T00:00:00Z
```

Options:

| Flag | Description |
|---|---|
| `QUERY` | KQL search query (positional). Run `monoscope schema` to see available fields. |
| `--since <duration>` | Relative lookback (default: `1H`). Examples: `10s`, `30m`, `2h`, `7d` |
| `--from <timestamp>` | Start time (ISO 8601) — pairs with `--to`, overrides `--since` |
| `--to <timestamp>` | End time (ISO 8601) |
| `--kind log\|trace` | Filter by event kind (mapped to the `source` query param) |
| `--service <name>` | Shorthand for `resource.service.name=="<name>"`. **Repeatable** — `--service a --service b` expands to `in (a, b)` |
| `--level <level>` | Shorthand for `severity.severity_text=="<level>"` (converted to lowercase) |
| `--limit/-n <N>` | Max results to return; must be positive |
| `--fields <f1,f2>` | Comma-separated columns to keep in JSON / table output |
| `--cursor <value>` | Pagination: pass the `cursor` field from a previous response |
| `--first` | Return only the first matching event (the JSON envelope still carries `count`/`has_more`) |
| `--id-only` | Print just the first event's `id` to stdout — natural input for `events get`/`share-link`. Implies `--first` |
| `--with-children` | Also return descendants of each matched span (default: predicate hits only) |
| `--chunk-hours <H>` | Hours per internal fetch slice for wide `--since` windows (default `1`; `0` = single request) |

The JSON output envelope is stable: `{events: [...], count, has_more, cursor}`. Use `cursor` to drive pagination loops, `count` for the total matching, and `has_more` to terminate. Windows wider than `--chunk-hours` are fetched in slices internally (sidestepping gateway timeouts on multi-day queries) and merged client-side — the output is always that single envelope, with events deduplicated at slice boundaries and `--limit` applied across the whole window.

### Get a single event or trace

```bash
# Single event by id (default --since=24H)
monoscope events get <event-id>

# Project a specific field out of the event JSON (repeatable, no jq needed)
monoscope events get <event-id> --field body --field summary

# Common case: just the message text
monoscope events get <event-id> --show-body

# All spans of a trace
monoscope traces get <trace-id> --tree
```

`--tree` draws a waterfall: one row per span, indented by depth, with a bar
showing where that span sat inside the trace's total duration and the duration
printed on the right. Error spans are red. It answers "what actually took the
time", which a flat list of spans can't:

```
span                                          0 → 412ms          duration
GET /api/checkout                             ████████████████   412ms
 grpc CartService/GetCart                     ██                 41ms
 grpc PaymentService/Charge                     ███████████      288ms
  SELECT payments                                     ████       121ms
```

Under `--json` you get the raw span rows instead.

Options for `events get`:

| Flag | Description |
|---|---|
| `--tree` | Draw the trace as a waterfall (pass a trace id) |
| `--at <timestamp>` | ISO-8601 hint for a fast point-in-time lookup (skips the 90d range scan) |
| `--field <name>` | Project a single field out of the JSON. **Repeatable** |
| `--show-body` | Shorthand for `--field body --field summary` |

### Live tail

Follow the event stream, `tail -f` style:

```bash
monoscope logs tail                                  # follow everything
monoscope logs tail --service api --level error      # narrow it down
monoscope logs tail --grep timeout                   # message/span/service substring
monoscope logs tail --since 15m                      # print recent history first, then follow
monoscope logs tail --interval 10s                   # back off on a quiet project
monoscope logs tail --format logfmt | grep -v health # pipe it somewhere
```

Each poll asks for a window wider than the interval and drops ids already
printed, so a row that lands in the store a moment after its timestamp still
appears exactly once. Default cadence is 2s.

### Context window

Show events in a window centered on a specific ISO-8601 timestamp.
`--window 10m` includes five minutes before and five minutes after `--at`:

```bash
monoscope events context --at 2026-04-15T12:34:56Z --service api --window 10m

# Per-trace summary alongside raw events (recommended for incident triage)
monoscope events context --at 2026-04-15T12:34:56Z --window 10m --summary
```

With `--summary`, the JSON envelope is augmented with a `traces` array:

```json
{
  "events": [...],
  "count": 42,
  "has_more": false,
  "traces": [
    { "trace_id": "abc...", "services": ["checkout", "payments"], "span_count": 12, "error_count": 1 }
  ]
}
```

---

## Metrics

The `metrics` endpoint runs **KQL** queries against the same store as the web UI.
Use `summarize` for aggregations and `by` for grouping.

### Discover

`monoscope metrics list --service checkout --limit 20 --offset 0` lists metric
names and metadata seen in the selected project during the last seven days.
Use `--inactive` for older metrics, `--search` to filter names, and `--json`
to inspect `total`, `active`, `hasMore`, and `activeSince`.

### Query

```bash
# Event count grouped by service (last 1H, default)
monoscope metrics query 'summarize count() by resource.service.name'

# p99 latency per service over the last 30 minutes
monoscope metrics query 'summarize percentile(duration, 99) by resource.service.name' --since 30m

# Assertion (CI-friendly: exits non-zero if the numeric result fails the condition)
monoscope metrics query 'summarize count()' --since 30m --assert '< 1000'
```

Options: `--since` (default `1H`), `--from`, `--to`, `--assert <condition>`.
`--assert` requires a numeric scalar, usually from `summarize` without `by`;
a grouped or empty result exits non-zero because the condition cannot be evaluated.

### Chart

`monoscope chart` draws any KQL query as a real chart in the terminal — braille
line plots for time-binned queries, bars for categorical ones. `metrics chart`
is an alias that goes through the same renderer.

```bash
# Time-binned queries draw a line chart with y-axis ticks and time labels
monoscope chart 'summarize count(*) by bin_auto(timestamp)' --since 6h

# One line per group, with a legend
monoscope chart 'summarize count(*) by bin_auto(timestamp), status_code' --since 1h

# Categorical results draw bars, biggest first
monoscope chart 'summarize count(*) by resource.service.name' --type bar

# A single number, with a sparkline of how it got there
monoscope chart 'summarize p95(duration)' --type stat --since 24h

# Refresh in place
monoscope chart 'summarize count(*) by bin_auto(timestamp)' --watch 30s

# Metrics: counters as a per-second rate (per series, restart-safe), gauges as their newest value
monoscope chart 'metrics | where metric_name == "http.server.requests" | summarize rate(value) by bin_auto(timestamp), resource.service.name' --source metrics
monoscope chart 'metrics | where metric_name == "process.memory.usage" | summarize last(value) by bin_auto(timestamp)' --source metrics
# Ratio of two filtered counters, in percent
monoscope chart 'metrics | where metric_name in ("cache.hits", "cache.misses") | summarize 100.0 * rateif(value, metric_name == "cache.hits") / rate(value) by bin_auto(timestamp)' --source metrics
```

For counters use `rate(value)` or `increase(value)`, not `sum(value)` or `range(value)`;
see [KQL reference](kql-reference.md#metric-series-functions-metrics-source-only).

| Flag | Description |
|---|---|
| `--type line\|bar\|stat\|table` | Chart form. Inferred from the result when omitted: a leading timestamp column means `line`, otherwise `bar` |
| `--since/--from/--to` | Time range (default `1h`) |
| `--source spans\|metrics` | Which store to query (default: spans) |
| `--height N` | Plot height in rows (default 14) |
| `--watch INTERVAL` | Clear and redraw every INTERVAL |

Width comes from the terminal; piping fixes it at 100 columns and drops ANSI so
redirected output is reproducible.

---

## Services

```bash
monoscope services list                  # services active in last 24h
monoscope services list --since 7d
```

---

## Monitors

```bash
monoscope monitors list
monoscope monitors get <id>

# Create / update from file (YAML or JSON)
monoscope monitors create monitor.yaml
monoscope monitors update <id> monitor.yaml   # full replace (PUT)
monoscope monitors patch <id> patch.yaml      # partial update (PATCH)

# Apply a file or directory (idempotent upsert keyed by name)
monoscope monitors apply monitors/

# Lifecycle
monoscope monitors mute <id> --for 30         # mute for 30 minutes
monoscope monitors unmute <id>
monoscope monitors resolve <id>
monoscope monitors toggle-active <id>
monoscope monitors delete <id>

# Bulk actions: delete, activate, deactivate, mute, unmute, resolve
monoscope monitors bulk mute --ids id1,id2,id3 --duration 60
monoscope monitors bulk resolve --ids id1,id2
```

Monitor files group related configuration under three keys:

- `condition`: query, unit, thresholds, comparison direction, and recovery thresholds.
- `evaluation`: check interval, lookback window, and sustained threshold duration, all in minutes.
- `notify`: alert text, recipients, repeat interval, and notification limit.

```yaml
title: High error rate
severity: critical
active: true

condition:
  query: >-
    severity.severity_text == "error"
  alert_threshold: 10
  trigger_less_than: false

evaluation:
  check_interval_mins: 5
  time_window_mins: 15
  threshold_sustained_for_mins: 2

notify:
  subject: Error rate elevated
  message: Check the error logs.
  email_all: true
```

The required fields are `title`, `condition.query`, `condition.alert_threshold`,
`condition.trigger_less_than`, `evaluation.check_interval_mins`, and
`evaluation.time_window_mins`. All other fields are optional.
Keep `severity`, `active`, `environment`, `service`, and `visualization_type` at the top level.
Put `unit` inside `condition`.

Without `notify`, alerts go to the monitor's teams, or to @everyone when it has none.
Addresses in `emails` are mailed instead of the teams' addresses, or as well as them
with `email_all: true`. Omitted recipient lists default to empty. The other defaults
match the flat configuration:
`severity: error`, `active: true`, `visualization_type: timeseries`,
`threshold_sustained_for_mins: 0`, `email_all: false`, the title as the subject,
and an empty message. Recovery thresholds and notification repeat limits are unset.

`create`, `update`, `apply`, and repository sync accept both nested and existing flat files.
A nested file rejects unknown fields and fields placed in the wrong group.
`patch` continues to use flat fields.

To export a monitor in the nested format, run:

```bash
monoscope monitors yaml <id> > monitor.yaml
monoscope monitors apply monitor.yaml
```

Exports omit unset optional fields, empty recipient lists, and the default
`visualization_type: timeseries`. See [example monitors](examples/monitors/).

---

## Dashboards

```bash
monoscope dashboards list
monoscope dashboards get <id>

monoscope dashboards create dashboard.yaml
monoscope dashboards update <id> dashboard.yaml
monoscope dashboards patch <id> patch.yaml
monoscope dashboards delete <id>

monoscope dashboards star <id>
monoscope dashboards unstar <id>
monoscope dashboards duplicate <id>

# Dump as YAML (for editing and re-applying)
monoscope dashboards yaml <id> > dashboard.yaml

# Idempotent upsert from file or directory
monoscope dashboards apply dashboards/

# Bulk: delete
monoscope dashboards bulk delete --ids id1,id2

# Widget operations
monoscope dashboards widget upsert <dashboard-id> widget.yaml
monoscope dashboards widget delete <dashboard-id> <widget-id>
monoscope dashboards widget reorder <dashboard-id> --tab overview positions.json
```

`positions.json` shape:

```json
{
  "widget-id-1": { "x": 0, "y": 0, "w": 6, "h": 4 },
  "widget-id-2": { "x": 6, "y": 0, "w": 6, "h": 4 }
}
```

### Render a dashboard in the terminal

`dashboards render` draws the whole dashboard — every widget, in its grid
position — without a browser. The server resolves the dashboard's constants,
variables and every widget query in one request, so what you see matches the web
UI: widgets that sit side by side there sit side by side here, group widgets
nest their sub-grid, and each widget uses its own renderer (line chart, bars,
stat tile, table).

```bash
# The whole dashboard, sized to your terminal
monoscope dashboards render <id>

# A different window, refreshed in place — a wall display for an incident
monoscope dashboards render <id> --since 24h --watch 1m

# One widget, full width. Matches on widget id or on its slugified title
monoscope dashboards render <id> --widget p95-latency

# A specific tab, with a dashboard variable bound
monoscope dashboards render <id> --tab errors --var service=checkout

# The resolved data instead of the drawing (also the default when piped)
monoscope dashboards render <id> --json | jq '.widgets[] | {title, value}'
```

| Flag | Description |
|---|---|
| `--tab <slug>` | Tab to render (default: the first one). `--json` output lists the available tabs |
| `--widget <id-or-title>` | Render one widget, full width |
| `--var key=value` | Bind a dashboard variable. **Repeatable** |
| `--since/--from/--to` | Time range (default `1h`) |
| `--watch INTERVAL` | Clear and redraw every INTERVAL |

Under `--json` each widget carries `w_type`, `unit`, `layout`, `headers`,
`rows` (numeric), `text_rows`, `stats`, `value` and any query `error` — which is
the form to reason over programmatically rather than parsing the drawing.

---

## API Keys

```bash
monoscope api-keys list
monoscope api-keys get <id>
monoscope api-keys create "my-key-name"     # prints plaintext key once
monoscope api-keys activate <id>
monoscope api-keys deactivate <id>          # soft disable
monoscope api-keys delete <id>              # permanent removal
```

**Rotating a key:**

```bash
monoscope api-keys create "ops-2026-05" --json | jq -r .key > ~/.monoscope-key-new
export MONOSCOPE_API_KEY=$(cat ~/.monoscope-key-new)
monoscope api-keys deactivate <old-key-id>
```

---

## Issues

Issues are the user-facing representation of detected problems.

```bash
monoscope issues list                              # open issues by default
monoscope issues list --status acknowledged        # open | acknowledged | archived | all
monoscope issues list --type runtime_exception     # filter by issue type
monoscope issues list --service checkout-api       # filter by service
monoscope issues get <id>
monoscope issues ack <id>                          # pause notifications until it regresses
monoscope issues ack <id> --for 240                # ...or for 240 minutes, then back to the Inbox
monoscope issues unack <id>
monoscope issues archive <id>
monoscope issues unarchive <id>

# Bulk: acknowledge, unack, archive, unarchive
monoscope issues bulk acknowledge --ids id1,id2,id3
monoscope issues bulk acknowledge --ids id1,id2 --for 1440
```

**Lifecycle.** An issue is in exactly one of three states:

| State | What it means | Notifications |
| --- | --- | --- |
| Open (Inbox) | Needs triage. | Yes |
| Acknowledged | Someone owns it, for the window you chose. Returns to the Inbox when the window ends or the issue regresses. | Paused |
| Archived | Not actionable. Stays hidden until you unarchive it. | Never |

Acknowledging is the only way to silence an issue: there is no separate mute.

---

## Pull request reviews

Ask Monoscope to review a GitHub pull request now, whatever the repository's review trigger is. The result is posted on the pull request.

```bash
monoscope reviews request https://github.com/acme/checkout/pull/42
monoscope reviews request acme/checkout#42
```

The repository must be connected to the project, and your role or API key must allow writes. Only open pull requests can be reviewed. The command prints `queued`, or `already_queued` when a review of that commit is waiting or running, and exits without waiting for the result. Asking again after a review finishes reviews the same commit again.

---

## Test an AI agent with a dataset

Ask your agent every question in an LLM dataset and record the answers as an experiment, which you can compare with earlier runs under **LLM & Agents**. The agent can be written in any language: give its URL, or a command that runs it.

```bash
# POST {"input": question}; the answer is the response's "output", or its whole body
monoscope llm-datasets run "support-questions" --name "prompt v2" --judge --url http://localhost:3000/chat

# The question on stdin, the answer on stdout
monoscope llm-datasets run "support-questions" --name "prompt v2" --judge -- ./ask-agent

# In CI: your own check, and a failing job when fewer than 90% pass
monoscope llm-datasets run "support-questions" --name "$GIT_SHA" --check ./check.sh --fail-under 90 -- ./ask-agent
```

| Flag | What it does |
| --- | --- |
| `--judge` | A model compares each answer with the expected one. It uses the project's AI allowance and needs a role or key that can write. Cases without an expected answer are not checked. |
| `--check COMMAND` | A shell command gets `{"input", "output", "expected_output"}` as JSON on stdin. Exit 0 passes and 1 fails; what it prints is the reason. Any other exit leaves the case unchecked. |
| `--fail-under PERCENT` | Exit 1 when fewer answers pass, or when any case crashed or was not checked. |
| `--timeout SECONDS` | How long to wait for each answer (default 120). |

Without `--judge` or `--check`, the answers are recorded but not checked. If the agent returns an error, that case is recorded as crashed and the run goes on.

Sign in with `monoscope auth login` as a member who can edit, or use a Full access API key: the command reads the dataset and sends the results.

Each question carries its case's trace context: a `traceparent` header for a URL, `TRACEPARENT` for a command. An agent that continues that trace has its model calls and their cost shown with the case.

---

## API Catalog (Endpoints)

```bash
monoscope endpoints list
monoscope endpoints list --search '/v1/' --per-page 100
monoscope endpoints list --outgoing             # only outgoing calls
monoscope endpoints get <id>
```

---

## Log Patterns

```bash
monoscope log-patterns list --per-page 50
monoscope log-patterns get <id>
monoscope log-patterns ack <id>

# Bulk: ack, ignore
monoscope log-patterns bulk ack --ids 1,2,3
monoscope log-patterns bulk ignore --ids 4,5
```

---

## Teams

```bash
monoscope teams list
monoscope teams get <id>
monoscope teams create team.yaml       # { name, handle, description, notify_emails, slack_channels }
monoscope teams update <id> team.yaml  # full replace (PUT)
monoscope teams patch <id> patch.yaml  # partial update (PATCH)
monoscope teams delete <id>
monoscope teams bulk delete --ids id1,id2
```

The `everyone` handle is reserved — the built-in everyone team cannot be updated or deleted.

---

## Members

```bash
monoscope members list
monoscope members get <user-id>

# Add by email (creates a stub user if unknown) or by existing user ID
monoscope members add --email teammate@example.com --permission view
monoscope members add --user-id <uuid> --permission edit

# Permissions: view | edit | admin
monoscope members patch <user-id> admin

monoscope members remove <user-id>
```

---

## Project

```bash
monoscope me                          # show current project identity
monoscope project get
monoscope project patch patch.yaml    # PATCH any subset of: title, description, time_zone,
                                      # daily_notif, weekly_notif, endpoint_alerts, error_alerts
```

---

## Share Links

Create a 48-hour share link for a stored event:

```bash
monoscope share-link create \
  --event-id <uuid> \
  --created-at 2026-04-15T00:00:00Z \
  --type log    # request | log | span
```

Returns `{ id, url }`.

---

## Schema

Fetch the telemetry field schema for the current project. The full payload
is large; use `--search`/`--limit` so an LLM agent doesn't have to load
hundreds of field names into context to answer a single question.

```bash
monoscope schema                            # all fields
monoscope schema --search service           # only fields whose name contains "service"
monoscope schema --search http --limit 20   # http-related fields, capped at 20
monoscope schema --json | jq '.fields | keys[]'   # bare field names
```

The response shape is `{fields: { <field_name>: { field_type, description, ... }, ... }, ...}`.
Note `fields` is an object keyed by field name, **not** an array — `jq '.fields[]'` works,
`jq '.fields[0]'` does not.

---

## Facets

`facets` returns precomputed top-N values per field — the platform tracks
this for every faceted column (service name, severity, HTTP method, status
code, etc.) so an agent can answer "what's actually in this project?"
without paying for an aggregation query each time.

```bash
# Dump every faceted field with its top values
monoscope facets

# Drill into a single field
monoscope facets resource.service.name
monoscope facets severity.severity_text --top 5

# Widen the lookback (default 24h)
monoscope facets --since 7d

# Pipe into a search
SVC=$(monoscope facets resource.service.name --top 1 \
        | jq -r '.["resource.service.name"][0].value')
monoscope events search '' --service "$SVC" --since 1h
```

Response shape:

```json
{
  "resource.service.name": [
    { "value": "checkout-api", "count": 1284 },
    { "value": "payments",     "count":  812 },
    ...
  ],
  "severity.severity_text": [...],
  "attributes.http.response.status_code": [...]
}
```

Each field's value list is sorted by `count` descending. With `--top N`,
the CLI trims each field's list to N entries (server returns the full
top-N already, the flag is a client-side cap when you want fewer).

When facets haven't been generated yet (new project, or the background
job hasn't run), the response is `{}` — not 404. Agents can rely on the
shape regardless.

---

## Auth status (machine-readable)

`auth status` emits structured output whenever stdout isn't a TTY, or with an
explicit `--json` / `--yaml`:

```bash
monoscope --json auth status
# {
#   "authenticated": true,
#   "method": "token",          # "token" | "env" | null
#   "api_url": "https://api.monoscope.tech",
#   "project": "00000000-..."
# }
```

In non-interactive mode `auth login` (without `--token`) refuses to start the
interactive device-code flow and exits non-zero — pass `--token <key>` from
your secret store instead. `CI=1` and `CLAUDE_CODE=1` are still honoured as
auto-detect hints for non-interactivity.

---

## Resilience & error handling

- **Gateway errors** (`502`/`503`/`504`, Cloudflare HTML) are collapsed into a
  single-line message with a hint to narrow `--since`; the CLI retries GET
  requests up to twice with jittered backoff before giving up.
- **Structured errors on stderr in non-table mode** — `printError` emits
  `{"code": "error", "message": "..."}` as NDJSON on stderr; optional
  `field` and `suggestion` keys are omitted when absent. ANSI is suppressed
  automatically whenever stdout isn't a TTY (override with `MONOSCOPE_FORCE_COLOR=1`).
- **`--debug`** sets an `X-Debug: 1` header so the server includes the raw SQL
  / Hasql exception text under `error.details`. Combine with `MONOSCOPE_DEBUG=1`
  for outgoing-request tracing.

---

## Shell Completions

```bash
monoscope completion bash >> ~/.bashrc
monoscope completion zsh  >> ~/.zshrc
monoscope completion fish >> ~/.config/fish/completions/monoscope.fish
```

Unknown shells exit non-zero with a clear error rather than silently
emitting a bash script.

---

## JSON output shape

In agent / pipe mode the CLI emits stable, documented JSON. For event-shaped commands (`events search`, `logs search`, `traces search`, `events get`, `events context`) the response is:

```json
{
  "events": [{ "id": "...", "timestamp": "...", "service": "...", "summary": "...", "trace_id": "...", "kind": "...", ... }],
  "count": 501,
  "has_more": true,
  "cursor": "2026-05-02T17:34:00.053333Z"
}
```

Each event is a flat object — no `colIdxMap` / `logsData` indirection. Use `--fields a,b,c` to project a subset.

For `services list`:

```json
{ "services": [{ "name": "checkout-api", "events": 1284 }], "count": 12 }
```

For every other list command (`monitors list`, `dashboards list`, `api-keys list`, `teams list`, `members list`, `issues list`, `endpoints list`, `log-patterns list`) the CLI normalises to a single shape:

```json
{
  "data": [...],
  "pagination": {
    "has_more": false,
    "total": 42,           // null if the server doesn't report total_count
    "cursor": null,
    "page": 0,             // null if the server uses cursor-only pagination
    "per_page": 20
  }
}
```

This normalisation happens client-side — the underlying API still returns its native shape (some endpoints emit a `Paged` envelope `{items, page, per_page, total_count, has_more}`, others a bare array). `jq '.data[] | .id'` works for every list command, regardless of which the server returned.

For `dashboards render` (see [Render a dashboard in the terminal](#render-a-dashboard-in-the-terminal)):

```json
{
  "title": "Overview",
  "tab": "Overview",
  "tabs": ["Overview", "Service", "Logs"],
  "since": "1h",
  "from": 1754438400000,
  "to": 1754442000000,
  "widgets": [
    {
      "id": "p95",
      "title": "P95 Latency",
      "w_type": "timeseries",
      "unit": "ms",
      "layout": { "x": 0, "y": 0, "w": 6, "h": 4 },
      "headers": ["timestamp", "p95"],
      "rows": [[1754438400000, 118.4]],
      "text_rows": [],
      "stats": { "min": 12.0, "max": 340.1, "mean": 118.4, "sum": 0, "count": 60, "mode": 0, "max_group_sum": 0 },
      "value": null,
      "error": null,
      "children": []
    }
  ]
}
```

`rows` is numeric (charts), `text_rows` is the string form (tables and log
widgets); `value` carries the scalar for stat widgets and `children` the
sub-grid of a group widget. A widget whose query failed reports `error` and
empty rows rather than being dropped, so a partially broken dashboard is still
legible.

> **Migration note:** the previous shapes (`{items, total_count, ...}` for issues/endpoints/log-patterns; bare arrays for monitors/dashboards/api-keys/teams/members) are no longer emitted. Pipelines that read `.items` should switch to `.data`. The `events search` envelope (`{events, count, has_more, cursor}`) is unchanged — those commands remain on their event-specific shape because they expose `--cursor`/`--first`/`--id-only`.

## Agentic incident workflow

A typical incident investigation, all in JSON, suitable for piping into `jq` or feeding to an LLM agent:

```bash
# 1. What's on fire? List open issues, sorted by recency.
monoscope issues list --status open --json | jq '.data[] | {id,title,service,severity}'

# 2. Which services are active? (and which are quiet)
monoscope services list --json | jq '.services'

# 3. Drill in: errors from the suspect service in the last 30 minutes
monoscope logs search --service checkout-api --level error --since 30m --json \
  | jq '.events[] | {timestamp, summary, trace_id}'

# 4. Pick a trace and find the span that actually took the time
monoscope traces get <trace-id> --tree \
  | jq -r '.events[] | [.duration, .service, .span_name] | @tsv' | sort -rn | head

# 5. Find similar errors via log patterns
monoscope log-patterns list --per-page 20 --json \
  | jq '.data[] | select(.state=="open") | {id, occurrence_count, service_name}'

# 6. Check a specific symptom: which endpoints serve 5xx?
monoscope events search 'attributes.http.response.status_code >= 500' --since 1h --json \
  | jq -r '.events[] | "\(.timestamp) \(.service) \(.summary)"'

# 7. Cross-check against what the team already watches: every widget on a
#    dashboard, resolved in one request
monoscope dashboards render <dashboard-id> --since 1h \
  | jq -r '.widgets[] | select(.error) | "BROKEN \(.title): \(.error)"'

# 8. Acknowledge, and keep moving
monoscope issues ack <issue-id>
```

Every command honours `--debug` (or `MONOSCOPE_DEBUG=1`) to print the outgoing request URL — invaluable when an agent gets a 4xx and needs to inspect what it actually sent. Server validation errors (e.g. invalid KQL) are forwarded verbatim from the response body, including line/column markers for parse failures.

## CI / Automation

Export these in CI environments:

```bash
export MONOSCOPE_API_KEY=<your-api-key>
export MONOSCOPE_PROJECT=<project-uuid>
```

JSON is the default when stdout is not a TTY or `CI` is set. Use `jq` for scripting:

```bash
# Error-rate gate in CI (count of error-level events in the last 30 min)
monoscope metrics query 'where severity.severity_text=="error" | summarize count()' --since 30m --assert '< 100'

# Get open issue count
monoscope issues list --status open --json | jq '.data | length'

# Apply all monitors from a directory (idempotent)
monoscope monitors apply .monoscope/monitors/
```

---

## Testing & regression coverage

The CLI ships with four layers of tests; pick the one that matches the change you're making.

### 1. Renderer unit tests (no server, no terminal)

`cli/test/Main.hs` (`make cli-test`) covers the pure renderers — `CLI.Chart`,
`CLI.Dashboard`, `CLI.LogView`. Everything they touch is `data in → [Text] out`,
so the assertions are on exactly what a user sees: that a chart fits its width
budget, that an empty or flat series says so instead of drawing a broken grid,
that ANSI-coloured text still pads to the right visible width, that side-by-side
widgets land on the same terminal row. This suite needs no database and runs in
milliseconds — put any new rendering logic here.

### 2. Doctests for pure helpers

`cli/CLI/Validate.hs` carries doctests for `validateDurationFor`,
`validateKind`, and `normalizeKind`. The root doctest suite includes `cli/CLI`.
Add a doctest for any new pure helper — they are the cheapest regression
guard you have.

### 3. Binary smoke tests (no server)

`test/integration/CLI/CLISpec.hs` runs `monoscope <command> --help` for every
subcommand and asserts exit code 0 and that the usage line names that command.
This catches optparse parser construction errors before they reach a user.
**Add an entry to the `leaves`/`groups` table when you add a new `command "..."`
in `cli/CLI/Main.hs`** — the test catches copy-paste typos in metavar / parser
wiring instantly.

### 4. End-to-end against a real server

The "binary against a live server" example in `test/integration/CLI/CLISpec.hs`
runs the actual `monoscope` binary against an HTTP server. This is what catches wire-format regressions
(KQL operator changes, JSON envelope drift, missing query params, broken
auth headers) — the bug class that motivated the audit.

By default the suite starts an isolated local HTTP server, creates a project API
key, and exercises the binary against the test database. No external key is
required. `MONOSCOPE_BIN` selects the executable:

```bash
make cli-build
TEST_MATCH=CLI make live-test-dev
```

To exercise an external server, set `MONOSCOPE_API_KEY` and optionally
`MONOSCOPE_API_URL` and `MONOSCOPE_PROJECT`. With an explicit key, the URL
defaults to `https://api.monoscope.tech` and the project to the public demo UUID.
The external-server run reports pending when that server rejects `monoscope me`.
The default local-server run fails on these errors.

Each audit finding (KQL operator, kind→source mapping, error-body surfacing,
list envelope, agent-mode JSON, validation messages, etc.) is a row in one of its
tables — adding a new feature? Add the regression row alongside.

### When you add a new CLI feature

1. Add the parser entry in `cli/CLI/Main.hs` (the binary smoke test catches
   wiring errors automatically).
2. Implement in `cli/CLI/Commands.hs` or `cli/CLI/Resource.hs`; pure helpers go
   in `cli/CLI/Validate.hs` (with doctests) and rendering in `cli/CLI/Chart.hs`
   / `CLI/LogView.hs` / `CLI/Dashboard.hs` (with a case in `cli/test/Main.hs`).
3. Add a row to the live-server tables in `test/integration/CLI/CLISpec.hs`
   that asserts the wire-level behaviour — the JSON envelope shape, the exit
   code, the error message.
4. Run the e2e suite locally before merging if the change touches the
   request URL, the query params, or the response shape.
5. Keep the new code free of DB imports. `monoscope-cli` depends only on
   `monoscope-shared`, never `lib:monoscope`; `scripts/check-cli-linkage.sh`
   fails the release build if a stray import puts libpq back in the binary.
