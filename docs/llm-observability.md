# LLM & agent observability

Monoscope's AI view: conversations, agent runs, tool calls, tokens and cost, from
any OpenTelemetry producer, beside the HTTP/DB spans of the same trace.

## Principles

1. **OTel first, every dialect accepted.** We store the GenAI semantic conventions
   (`gen_ai.*`, semconv-genai 1.42-dev). Every other dialect in the wild (OpenInference,
   OpenLLMetry/Traceloop, Vercel AI SDK `ai.*`, Langfuse, Logfire, Claude Code) is
   normalised onto those keys **once, at ingest**, so every surface — explorer, KQL,
   dashboards, monitors, alerts, the AI assistant — reads one vocabulary. Raw keys are
   kept (additive, as `migrateHttpSemanticConventions` already does for HTTP/DB).
2. **Cost is an attribute, not a report.** `gen_ai.usage.cost` (USD) is stamped on every
   priced span at ingest, with `gen_ai.usage.cost_source` = `reported` | `estimated`.
   A producer-reported cost wins. That makes `summarize sum(attributes.gen_ai.usage.cost)`
   work in every existing surface with no new query path.
3. **Reuse the product.** Traces, the span drawer, Table, dashboards and the AI dock are
   extended, not forked. The AI page is a list + detail over the same spans.
4. **Rules before models.** Deterministic, free built-in evals (tool errors, truncation,
   refusals, loops, context pressure, retry storms) run on every conversation; LLM
   analysis is one click away through the existing assistant.

## Ingest normalisation (`Pkg.GenAI`, pure, doctested)

Hooked into `OtlpServer.keyValueToJSON`, so spans, span events and log records (Claude
Code exports `claude_code.api_request` as a *log*) all pass through it. A key-prefix
guard keeps the non-AI hot path to one scan.

| Canonical | Accepted sources (first wins) |
|---|---|
| `gen_ai.operation.name` | `openinference.span.kind`, `traceloop.span.kind` + `llm.request.type`, Vercel `ai.operationId`, `langfuse.observation.type` (`generation`, `embedding`) |
| `gen_ai.provider.name` | `gen_ai.system`, `llm.provider`, `llm.system`, `ai.model.provider` |
| `gen_ai.request.model` / `response.model` | `llm.model_name`, `llm.request.model_name`, `ai.model.id`, `ai.response.model`, Claude Code `model` |
| `gen_ai.usage.input_tokens` | `gen_ai.usage.prompt_tokens`, `llm.token_count.prompt`, `ai.usage.promptTokens`/`inputTokens`, `input_tokens` |
| `gen_ai.usage.output_tokens` | `gen_ai.usage.completion_tokens`, `llm.token_count.completion`, `ai.usage.completionTokens`/`outputTokens`, `output_tokens` |
| `gen_ai.usage.cache_read.input_tokens` | `gen_ai.usage.cache_read_input_tokens`, `llm.token_count.prompt_details.cache_read`, `cache_read_tokens` |
| `gen_ai.usage.cache_write.input_tokens` | `gen_ai.usage.cache_creation.input_tokens`, `gen_ai.usage.cache_creation_input_tokens`, `llm.token_count.prompt_details.cache_write`, `cache_creation_tokens` |
| `gen_ai.usage.reasoning.output_tokens` | `gen_ai.usage.reasoning_tokens`, `llm.token_count.completion_details.reasoning` |
| `gen_ai.usage.cost` (+ `cost_source`) | `llm.cost.total`, `gen_ai.cost.total_tokens`, `cost_usd`; else estimated |
| `gen_ai.input.messages` / `output.messages` | JSON strings parsed to arrays; OpenInference `llm.{input,output}_messages.N.message.*`, OpenLLMetry `gen_ai.{prompt,completion}.N.*`, Vercel `ai.prompt.messages`/`ai.response.text`, `input.value`/`output.value` |
| `gen_ai.conversation.id` | `session.id`, `langfuse.session.id`, `traceloop.association.properties.session_id`, `ai.telemetry.metadata.sessionId` |
| `gen_ai.agent.name` | `agent.name`, `traceloop.workflow.name`, `ai.telemetry.functionId` |
| `gen_ai.tool.name` / `call.id` / `call.arguments` / `call.result` | `tool.name`, `ai.toolCall.{name,id,args,result}`, `tool_name`, `tool_use_id` |
| `gen_ai.response.finish_reasons` | `llm.finish_reason`, `ai.response.finishReason`, `gen_ai.completion.0.finish_reason`, `stop_reason` |

Indexed message keys are folded into one messages array and dropped (otherwise the
dot-nesting stores them as `{"0":{…}}` objects nobody can query).

### Pricing

`static/model_prices.json`: a trimmed, generated copy of LiteLLM's MIT price table
(`scripts/update-model-prices.sh`), embedded at compile time. Lookup normalises the model id
(lowercase, no provider path, Bedrock region/vendor prefix or `-v1:0` revision, no `@` pin),
then tries the id without a date suffix, the longest known family prefix, and the nearest dated
release of a bare alias. Cost:

```
cached   = cache_read + cache_write
uncached = input − cached   if input ≥ cached   (GenAI conventions: input includes the cache)
         = input            otherwise          (Anthropic-native: input excludes it)
cost     = (uncached·in + cache_read·read + cache_write·write + output·out) / 1e6, ≥ 0
```

Claude Code's counts are exclusive by definition and are made inclusive at ingest. Only
inference operations (`chat`, `text_completion`, `generate_content`, `embeddings`) are priced:
agent spans may carry aggregate usage, and pricing them would count every call twice.
Dashboards that sum *tokens* must filter on those operations for the same reason.

Unknown models carry tokens but no cost; the UI says "unpriced" rather than `$0`.

## Surfaces

### Everywhere spans already render
- **Summary pills** (`generateSpanSummary`): model, `1.2k→340 tok`, `$0.0042`, tool name,
  finish reason when abnormal. The log explorer, live tail and waterfall pick these up.
- **Span drawer → "Conversation" tab** for any gen_ai span: messages as a transcript
  (system collapsed, tool calls with arguments, tool results), usage/cost header.
- **Trace header:** total LLM cost and tokens when the trace has gen_ai spans.

### LLM & Agents page (`/p/:pid/llm`, `/llm/conversations/:key`, `/llm/dashboard`)
- **Overview:** the first widgets of `llm-observability.yaml` (model calls, cost, error rate,
  tokens), rendered by the shared `Widget`, so the page and the dashboard cannot disagree.
- **Four tabs**, one per thing people work on: *Conversations*, *Evals*, *Datasets*, *Prompts*. A view
  that is another way to see one of them is a switch inside it (`tabOf`): *By topic* groups
  conversations by opening message (`Pkg.Drain`), and *Experiments* lists every run of the datasets.
  *LLM calls* and *Dashboard* are buttons that leave the page; the first is the Log Explorer with
  `attributes.gen_ai.operation.name != null`, so calls get every Explorer feature for free.
- **Promoted columns.** `gen_ai.operation.name`, `request.model`, `conversation.id`,
  `agent.name`, `tool.name`, `usage.input_tokens`, `usage.output_tokens` and `usage.cost` are
  written at ingest to `attributes___gen_ai___*` columns on both stores (TimeFusion storage
  widened 2026-11-16; Postgres migration 0286). KQL resolves `attributes.gen_ai.*` to the
  column automatically, so they filter and aggregate like any first-class field. Rows ingested
  before the promotion only have the `attributes` blob.
- **Totals** are aggregated in SQL per conversation key (GROUP BY over the window), not over a
  capped span sample.
- **Conversations table** (shared `Table`): title (first user message), agent, models,
  turns, tool calls, tokens, cost, flags, duration, last seen. Grouping key is
  `gen_ai.conversation.id`, falling back to the trace id; a trace adopts the id any of its
  spans carries (frameworks put it only on the root agent span). Facets: agent, model, flag.
- **Conversation detail:**
  - *Transcript*: each new message once (LLM inputs repeat the history; we diff), with
    per-step model, latency, tokens, cost chips, tool calls inline with their results.
  - *KPI tiles*: cost (and unpriced calls), tokens in/out/cached, model calls with average
    latency, tool calls and failures, errors, wall and active time.
  - *Timeline* (default): the AI spans as a waterfall nested under their parent span, on the
    conversation's own time axis, coloured by kind (agent, model call, tool; errors red), with
    tokens, cost and the running total per step; each row opens the span drawer.
  - *Cost by model* and *Tools* cards beside it; "Open trace" goes to the full trace, whose
    header links back with "View conversation".
  - *Evals*: what flagged the conversation and why, every other result, and the Good and Bad buttons.
  - *Ask AI*: opens the assistant dock seeded with this conversation.
- **Dashboard** (`llm-observability.yaml`, read-only template): cost by model, tokens by
  type, calls and p95 latency by model, error rate, top tools and tool errors, cost by agent,
  most expensive conversations.
- **Setup** (zero state): one-paste snippets for OTel GenAI (Python/Node/Go/Java/.NET),
  OpenLLMetry, OpenInference, Vercel AI SDK, Pydantic AI/Logfire, LangChain/LangGraph,
  OpenAI Agents SDK, CrewAI, Mastra, Google ADK, Strands, Agno, Bedrock/Azure/Vertex,
  Claude Code CLI, Claude Console push, MCP, plain OTLP/HTTP.

### Evals (`Pages.LLMEvals`, `Pages.LLM.evaluateSignals`)
An eval is a named question asked of every conversation. Whoever answers it, the answer is one
`Evaluation`, read by one table, one flag on the conversation and one card on its page:

| Source | Asked by | Results kept in |
|---|---|---|
| Built-in | a rule over the conversation's spans (table below) | nowhere: computed on read |
| Model | a decision model, about a description the team wrote (`apis.llm_signals`) | `gen_ai.evaluation.result` events, and `apis.llm_signal_matches` so nothing is checked twice |
| Code | the customer's own evaluator | `gen_ai.evaluation.result` events |
| People | Good or Bad on the conversation page | `gen_ai.evaluation.result` events |

A result passes, fails, is a number or a label, or is an error of the eval itself. Only a failure
**flags** its conversation: whether a higher number is better depends on the eval. The flag is the
eval's name when it names a problem ("User frustration") and "<name> failed" when it names a
requirement. A row on the Evals tab opens the conversations it flagged, or its raw results in the
Explorer when it flags none (numbers, labels, traces outside any conversation).

**Model evals** flag a conversation when their description *happens* (`kind = 'signal'`) or *is not
true* (`kind = 'judge'`). `EvaluateLLMSignals pid` runs on creation, on "Run now" and hourly. It scans
the day once, fetches the spans of conversations not yet checked, and sends one request per
conversation with every pending eval's question, for up to 20 conversations per eval: the opening
request, every turn's messages and failed tools. 70% or more is yes, 30% or less is no, and between
is unsettled, which flags nothing. The model gives a probability, not an explanation, so that is the
reason shown. A conversation is checked once.

**Trying a draft.** The form asks its draft of the 10 newest conversations a run would check
(`trySignal`) and lists what it would flag. Nothing is kept: no verdict, no event. These calls are
metered as `signal_trial`, up to 100 an hour per project, since a paid plan has no other limit.

**Editing.** Only the description can change. Alerts and stored results know an eval by its name, and
a stored "yes" means the opposite for the two kinds. The new wording applies to conversations checked
from then on.

Because it is checked once, a conversation waits until it has been quiet for 10 minutes. An "is not
true" eval skips one without a captured reply unless its last call failed. Results are events dated
when given, so monitors see them: `pass` or `fail`, whichever way the eval asks,
with the way in `monoscope.eval.kind` (`signal`, or `judge` when absent). The hourly run includes
projects with an eval even when they are idle. The LLM page reads "Happens" results from their stored
verdicts, not their events, so they use none of its cap on events; deleting one removes its flags.

**Alerts.** Conversations filtered by a flag name the eval and offer "Create alert": the Explorer's
monitor form with `Evals.failedQuery` as its query, already named and set to fire on any result.
Rules that no query over single events can find (truncated, filtered, looping, context) offer none.

Nothing sent as an event is stored outside the telemetry store, so it is queried and alerted on like
any log: `name == "gen_ai.evaluation.result"`.

| Attribute | Meaning |
|---|---|
| `gen_ai.evaluation.name` | the evaluator |
| `gen_ai.evaluation.score.label` | `pass`/`fail` (also passed, true, correct and their opposites) is a verdict; anything else a category |
| `gen_ai.evaluation.score.value` | a number, averaged when there is no pass or fail label |
| `gen_ai.evaluation.explanation` | shown as the reason |
| `error.type` | the evaluator itself failed; never counted as a failed score |
| `gen_ai.evaluation.target` | what was checked; results are grouped by evaluator and target |

A result belongs to the conversation it names (`gen_ai.conversation.id`), else to the one its trace is
part of; a parent span id puts it on that timeline step. Rating again replaces your earlier rating. A
page reads the window's newest 5,000 events.

### Experiments
A run is one span with `gen_ai.operation.name = experiment` and a child span per case carrying
`case_name`, `inputs`, `expected_output`, `output` and the `assertions`, `scores` and `labels` maps:
the shape evaluation SDKs export, and what the scripts on a dataset page send (Python, TypeScript, or a prompt that has a coding
assistant write one in any other language). The detail page compares a run with the previous
one of its dataset, or any other you pick, with regressions first. Only pass/fail results and crashes
decide whether a case regressed; a number shows its difference, since higher is not always better.
Crashed cases are counted separately because SDKs leave them out of the pass rate.

### Datasets and prompts (`Pages.LLMLibrary`)
These are kept in Postgres (`Models.Apis.LLMLibrary`), not the telemetry store, so no retention or
time range applies.

A **dataset** holds up to 1,000 test cases. "Save as test case" on a conversation fills in its last
question and answer, to correct before saving; saving the same input again replaces the expected
answer. `GET /api/v1/llm_datasets/{name}` returns its cases to run.
Runs are matched by dataset name, so a dataset that lives only in code is listed from its runs of the
last 30 days (`selectDatasetRows`). On a run, a case saved from a conversation links back to it.

A **prompt** is a template with numbered versions that never change. The first goes live by itself;
later ones when someone presses Make live. `GET /api/v1/llm_prompts/{name}` returns the live version,
or `?version=3`. Filling in `{{variables}}` is the application's job. A version's calls, latency, cost
and failures come from inference spans carrying `gen_ai.prompt.name` and `gen_ai.prompt.version`
(Langfuse's `langfuse.observation.prompt.*` is read as the same).

Reading either needs an API key with `read` or `full` scope; an `ingest` key is refused. Both are MCP
tools and CLI commands too: `monoscope llm-datasets`, `monoscope llm-prompts`.

### Built-in evals
| Eval | Flags when |
|---|---|
| Tool error | `execute_tool` span with error status |
| Truncated | finish reason `length` / `max_tokens` |
| Refusal / filtered | finish reason `content_filter` / `refusal`, Claude Code `api_refusal` |
| Loop | same tool + arguments ≥ 3 times in a conversation |
| Context pressure | input tokens ≥ 80 % of the model's context window |
| LLM error | inference span with error status |

## Dogfooding

Monoscope's own assistant is an agent: the copilot dock, issue analysis, Slack
investigations, routines and the log-pattern judges all call `Data.Effectful.LLM`.
- `runLLMReal` calls the OpenAI client directly and wraps each
  call in a `chat {model}` span with the canonical attributes and real token usage.
- The agent loop opens `invoke_agent monoscope-assistant` (with `gen_ai.conversation.id`)
  and an `execute_tool {name}` span per tool call.
- `projects.ai_usage` is billed from the provider's reported usage (`ELLM.Reply.usage`); the
  bytes/4 estimate remains only for golden replays that carry none.
- Our self-telemetry project therefore shows every assistant conversation, its cost and its
  tools — the first customer of the feature.

### Report quality
A routine run on a shipped prompt carries `gen_ai.prompt.name` and `.version` on its `invoke_agent` span, so
versions compare by latency and failures in the Explorer. A run on a prompt someone rewrote carries neither.
Each report also records two evals, targeted at `weekly-report v9` and the like:
- **Report numbers verified** fails when a finding's numbers match no tool result. Such findings are dropped
  before delivery. An answer that is not a report at all is an error of the eval.
- **Report findings** counts what was kept.

They hold counts only, never a finding's text, which quotes the customer's telemetry.

To try a changed prompt before shipping it, run it over the "Weekly report" dataset of our self-telemetry project.
`Pkg.ReportExperiment` answers as the report agent: a case's input is a made-up project's telemetry, ingested into a new
test project, and the output is what its team would be sent. The model, tools and stores are real. In the test watcher:
```bash
printf '%s\n' '--match "__none__"' 'Pkg.ReportExperiment.serve 8096' > .test-args
monoscope llm-datasets run "Weekly report" --name "v10 draft" --judge --timeout 400 --url http://localhost:8096
```
Each line of an input is a kind of event with its count in the week before and in the report's week: a request when it has a
`path`, else a log. Never copy a customer's telemetry into a case.

### Content capture
Our own spans record prompts and completions only when
`OTEL_INSTRUMENTATION_GENAI_CAPTURE_CONTENT` is `SPAN_ONLY`/`SPAN_AND_EVENT` (the GenAI
conventions' switch). Production leaves it off — our prompts carry customers' telemetry — so
the self-telemetry project shows tokens, cost, models and tools there, and transcripts in dev.

## Tests
- Doctests: dialect normalisation per dialect, model-id normalisation, cost formula,
  provided-cost precedence, transcript diffing.
- Integration (`Opentelemetry.GenAISpec`): ingest one conversation mixing dialects through the
  real OTLP path; assert normalised attributes and cost on the stored rows, the conversations
  list, topics, the LLM-calls Explorer query, a described eval answered by a stubbed
  model, the trace's cost totals, Claude Code sessions, and billing from reported usage.
- Dogfood: run the assistant against golden LLM responses with an in-memory span exporter,
  replay its spans through ingest, and assert the AI page shows the conversation.

## Follow-ups (not in this change)
- Once rows from before 2026-11-16 age out of retention, move `selectUnits`, `selectCalls` and
  `conversationScope` from the `kind;neutral⇒ai` summary marker and attribute-blob reads to the
  promoted columns. Until then a window crossing that date counts older conversations in the
  table but not in the overview widgets or LLM calls, which read the columns.
- Send every model eval's results as events, so any of them can alert.
- Read Langfuse's experiment attributes (`langfuse.experiment.*`) as experiments too.
- Resolve `gen_ai.*_ref` content URIs.
- Normalise per dialect in a pre-pass (detector + alias table + fixups) so new dialects do not
  touch the shared derivation; stamp an `inference` marker so KQL filters stop listing operations.
- Interpret `LLM` above `Tracing` so inference spans use the `Tracing` effect, and share one
  TLS client across calls.
