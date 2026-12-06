-- Saved cohorts: a named KQL filter whose matching people (attributes.user.id) over the last
-- lookback_days can filter any query as `attributes.user.id in cohort("name")`.
CREATE TABLE IF NOT EXISTS apis.cohorts (
  id UUID PRIMARY KEY DEFAULT gen_random_uuid(),
  project_id UUID NOT NULL REFERENCES projects.projects(id) ON DELETE CASCADE,
  name TEXT NOT NULL,
  query TEXT NOT NULL,
  lookback_days INT NOT NULL DEFAULT 30 CHECK (lookback_days BETWEEN 1 AND 365),
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  UNIQUE (project_id, name)
);
