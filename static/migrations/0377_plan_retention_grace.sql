-- Since when a project has been kept to its plan's retention, NULL while it is not. Its telemetry expires only after
-- 30 days of that (Projects.thirtyDayRetentionProjects), so a lapsed payment or a removed bucket deletes nothing at once.
ALTER TABLE projects.projects ADD COLUMN IF NOT EXISTS retention_limited_since TIMESTAMPTZ;

-- The only definition of who is limited. Plans are listed rather than excluded, so an unlimited, self-hosted or
-- unrecognised plan keeps its data. The public demo and our own past3 project are opted in by id.
CREATE OR REPLACE FUNCTION projects.track_retention_limit() RETURNS trigger AS $$
BEGIN
  NEW.retention_limited_since := CASE
    WHEN NEW.s3_bucket IS NULL
      AND (lower(NEW.payment_plan) IN ('free', 'onboarding', 'graduatedpricing', 'bring nothing')
           OR NEW.id IN ('00000000-0000-0000-0000-000000000000', '87576849-4941-49d3-a15d-680fef88a1a8'))
    THEN COALESCE(NEW.retention_limited_since, app_now()) END;
  RETURN NEW;
END $$ LANGUAGE plpgsql;

DROP TRIGGER IF EXISTS retention_limited ON projects.projects;
CREATE TRIGGER retention_limited BEFORE INSERT OR UPDATE ON projects.projects
  FOR EACH ROW EXECUTE FUNCTION projects.track_retention_limit();

-- Projects already limited get no new grace; the trigger clears the rest. Their updated_at orders the project list.
ALTER TABLE projects.projects DISABLE TRIGGER set_updated_at;
UPDATE projects.projects SET retention_limited_since = 'epoch';
ALTER TABLE projects.projects ENABLE TRIGGER set_updated_at;
