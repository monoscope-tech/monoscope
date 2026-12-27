-- The active setup task shares the review's row, but has its own cooldown.
ALTER TABLE projects.pr_review_runs
  ADD COLUMN review_request jsonb,
  ADD COLUMN setup_finished_at timestamptz;

UPDATE projects.pr_review_runs
SET review_request = request
WHERE request->>'command' IN ('review', 'prove') AND result IS NOT NULL;

UPDATE projects.pr_review_runs
SET setup_finished_at = finished_at
WHERE request->>'command' = 'setup' AND finished_at IS NOT NULL;
