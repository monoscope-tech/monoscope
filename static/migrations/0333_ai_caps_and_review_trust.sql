-- A seat that ever held admin keeps sharing its unpaid projects' AI allowance, so demoting oneself
-- on a spent project cannot open a fresh one.
ALTER TABLE projects.project_members ADD COLUMN IF NOT EXISTS administered BOOLEAN NOT NULL DEFAULT FALSE;
UPDATE projects.project_members SET administered = TRUE WHERE permission = 'admin' AND NOT administered;

CREATE OR REPLACE FUNCTION projects.project_members_administered() RETURNS trigger AS $$
BEGIN
  NEW.administered := NEW.permission = 'admin' OR (TG_OP = 'UPDATE' AND OLD.administered);
  RETURN NEW;
END $$ LANGUAGE plpgsql;

DROP TRIGGER IF EXISTS project_members_administered ON projects.project_members;
CREATE TRIGGER project_members_administered BEFORE INSERT OR UPDATE ON projects.project_members
  FOR EACH ROW EXECUTE FUNCTION projects.project_members_administered();

-- A Stripe trial bills nothing yet, so its project keeps the unpaid AI cap until this passes.
ALTER TABLE projects.projects ADD COLUMN IF NOT EXISTS trial_ends_at TIMESTAMPTZ;

-- GitHub App logins (`name[bot]`) whose pull request comments may steer a repository's reviews.
ALTER TABLE projects.pr_review_settings ADD COLUMN IF NOT EXISTS trusted_bots TEXT[] NOT NULL DEFAULT '{}';
