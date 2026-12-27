-- Keep archived issues separate from removed mappings. Only count past outcomes for PRs outside current access.
CREATE OR REPLACE VIEW projects.generated_pr_outcomes AS
WITH ranked AS (
  SELECT DISTINCT ON (f.project_id, lower(f.setup->>'owner'), lower(f.setup->>'repo'), p.number)
    f.project_id, a.run_id IS NOT NULL AS accessible, p.checked_at, p.check_failed, p.changed_head, p.check_after,
    p.outcome->>'tag' AS state, p.outcome#>>'{contents,1,tag}' AS deployment,
    p.outcome#>>'{contents,1,contents,2,tag}' AS recovery, p.recurred_at,
    i.archived_at IS NOT NULL AS archived, m.id IS NULL AS unmapped
  FROM projects.issue_fix_publications p
  JOIN projects.issue_fix_runs f ON f.id = p.run_id
  JOIN projects.issue_fix_jobs j ON j.run_id = p.run_id
  LEFT JOIN apis.issues i ON i.id = f.issue_id AND i.project_id = f.project_id
  LEFT JOIN projects.code_mappings m ON m.id = (f.setup->>'mappingId')::uuid AND m.project_id = f.project_id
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
  count(*) FILTER (WHERE accessible AND recurred_at IS NOT NULL) AS recurred,
  count(*) FILTER (WHERE NOT accessible AND archived) AS archived,
  count(*) FILTER (WHERE NOT accessible AND NOT archived AND unmapped) AS unmapped,
  count(*) FILTER (WHERE NOT accessible AND state IS NOT NULL) AS prior_outcome
FROM ranked
GROUP BY project_id;
