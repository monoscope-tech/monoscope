CREATE VIEW projects.generated_pr_outcomes AS
WITH ranked AS (
  SELECT DISTINCT ON (f.project_id, lower(f.setup->>'owner'), lower(f.setup->>'repo'), p.number)
    f.project_id, a.run_id IS NOT NULL AS accessible, p.checked_at, p.check_failed, p.changed_head, p.check_after,
    p.outcome->>'tag' AS state, p.outcome#>>'{contents,1,tag}' AS deployment,
    p.outcome#>>'{contents,1,contents,2,tag}' AS recovery, p.recurred_at
  FROM projects.issue_fix_publications p
  JOIN projects.issue_fix_runs f ON f.id = p.run_id
  JOIN projects.issue_fix_jobs j ON j.run_id = p.run_id
  LEFT JOIN projects.issue_fix_run_access a ON a.run_id = p.run_id AND a.user_id = j.requested_by
  ORDER BY f.project_id, lower(f.setup->>'owner'), lower(f.setup->>'repo'), p.number,
    accessible DESC, p.recorded_at DESC, j.finished_at DESC, p.run_id
)
SELECT project_id, count(*) AS total,
  count(*) FILTER (WHERE NOT accessible) AS inaccessible,
  count(*) FILTER (WHERE accessible AND checked_at IS NOT NULL AND NOT check_failed) AS checked,
  count(*) FILTER (WHERE accessible AND (check_failed OR check_after < now() - interval '90 minutes')) AS overdue,
  count(*) FILTER (WHERE accessible AND changed_head IS NOT NULL) AS revised,
  count(*) FILTER (WHERE accessible AND state IN ('DraftPR', 'ReadyPR')) AS opened,
  count(*) FILTER (WHERE accessible AND state = 'ClosedPR') AS closed,
  count(*) FILTER (WHERE accessible AND state = 'MergedPR') AS merged,
  count(*) FILTER (WHERE accessible AND deployment = 'Deployed') AS deployed,
  count(*) FILTER (WHERE accessible AND recovery = 'Quiet' AND recurred_at IS NULL) AS quiet,
  count(*) FILTER (WHERE accessible AND recovery = 'Measured') AS measured,
  count(*) FILTER (WHERE accessible AND recurred_at IS NOT NULL) AS recurred
FROM ranked
GROUP BY project_id;

DO $$
BEGIN
  IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'otel_monitor') THEN
    GRANT SELECT ON projects.generated_pr_outcomes TO otel_monitor;
  END IF;
END $$;
