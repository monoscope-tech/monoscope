CREATE TABLE projects.issue_fix_publications (
  run_id uuid PRIMARY KEY REFERENCES projects.issue_fix_jobs(run_id) ON DELETE CASCADE,
  number integer NOT NULL CHECK (number > 0),
  recorded_at timestamptz NOT NULL DEFAULT app_now(),
  changed_head text,
  checked_at timestamptz,
  sampled_at timestamptz,
  recurred_at timestamptz,
  outcome jsonb,
  check_failed boolean NOT NULL DEFAULT false,
  check_after timestamptz DEFAULT app_now()
);

-- Older fixes have a timeline link or a feedback target. Require a reviewed
-- revision in the same project and repository and one unambiguous PR.
INSERT INTO projects.issue_fix_publications (run_id, number)
SELECT j.run_id, min(t.number)
FROM projects.issue_fix_jobs j
JOIN projects.issue_fix_runs f ON f.id = j.run_id
JOIN projects.pr_review_threads t ON t.project_id = f.project_id
  AND t.owner = lower(f.setup->>'owner') AND t.repo = lower(f.setup->>'repo')
JOIN projects.pr_review_runs r ON r.thread_id = t.id AND r.revision = j.result->>'head'
WHERE j.result IS NOT NULL AND j.finished_at IS NOT NULL
  AND (t.number::text = f.setup#>>'{feedback,number}' OR EXISTS (
    SELECT 1 FROM apis.issue_activity_log a WHERE a.issue_id = f.issue_id AND a.event = 'linked'
      AND lower(a.metadata->>'url') = 'https://github.com/' || t.owner || '/' || t.repo || '/pull/' || t.number::text
      AND a.metadata->>'title' = 'Draft fix PR #' || t.number::text))
GROUP BY j.run_id HAVING min(t.number) = max(t.number);
