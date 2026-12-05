-- Scope API keys so a browser-published key need not be a full-tenant credential.
-- 'full' is today's behaviour (read all telemetry + write monitors/dashboards); 'read' may only
-- read; 'ingest' may only ingest. Existing keys default to 'full' — no behaviour change.
ALTER TABLE projects.project_api_keys ADD COLUMN IF NOT EXISTS key_scope text NOT NULL DEFAULT 'full';
