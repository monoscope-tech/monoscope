-- When each key last ingested and last called the API, so a full key that only ingests can be
-- narrowed. usage_since is when recording began for the key: now for existing keys.
BEGIN;
ALTER TABLE projects.project_api_keys
  ADD COLUMN last_ingest_at TIMESTAMPTZ,
  ADD COLUMN last_api_at TIMESTAMPTZ,
  ADD COLUMN usage_since TIMESTAMPTZ NOT NULL DEFAULT now();
COMMIT;
