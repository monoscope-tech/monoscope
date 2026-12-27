CREATE TABLE projects.issue_fix_matches (
  issue_id uuid PRIMARY KEY REFERENCES apis.issues(id) ON DELETE CASCADE,
  run_id uuid NOT NULL REFERENCES projects.issue_fix_publications(run_id) ON DELETE CASCADE,
  head text NOT NULL,
  matched_at timestamptz NOT NULL DEFAULT app_now()
);
