# Proposal: scoped API keys (ingest-only vs read/full)

Status: **draft — needs decision.** From the 2026-12 security review.

## Problem
`projects.project_api_keys` has no scope column, and `principalRefusal` (`src/Web/Auth.hs`)
treats every `APIKey` principal like an Editor: it can read all telemetry and create/modify
monitors and dashboards. The browser SDK (`monoscope-web`) requires embedding this same key in
public page JS, so anyone who views a customer site's source gets a full-tenant API credential.

## Proposed change
1. Migration: add `scope apis.api_key_scope NOT NULL DEFAULT 'full'` to `project_api_keys`
   (enum `ingest | read | full`). Existing keys default to `full` (no behaviour change).
2. `apiKeyAuthHandler` resolves the scope alongside the project; carry it on the `APIKey` principal.
3. `principalRefusal` enforces it: `ingest` → only OTLP/rrweb ingest routes; `read` → GET + read
   POSTs (`events/query`, `metricsQuery`, `facets`); `full` → today's behaviour.
4. Key-creation UI/API gains a scope selector; the SDK docs recommend an `ingest` key.

## Decisions needed
- **Default for existing keys:** `full` (compatibility) confirmed? Or migrate SDK-published keys to `ingest`?
- **Scope set:** is `ingest | read | full` the right granularity, or also a `dashboards` writer scope?
- **Enforcement coupling:** should `scope` interact with member role, or be orthogonal?

## Risk / rollout
Backward-compatible if existing keys default to `full`. The win comes from customers minting
`ingest` keys for the browser; consider a follow-up that warns when a `full` key is used from a
browser `Origin`.
