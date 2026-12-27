ALTER TABLE projects.pr_review_runs
  DROP CONSTRAINT pr_review_runs_revision_check,
  ADD CONSTRAINT pr_review_runs_revision_check CHECK (revision ~ '^([0-9a-f]{40}|[0-9a-f]{64})$');
