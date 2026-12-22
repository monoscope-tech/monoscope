CREATE VIEW projects.agent_coverage AS
WITH proofs AS (
  SELECT t.project_id, c.*
  FROM projects.pr_review_runs r
  JOIN projects.pr_review_threads t ON t.id = r.thread_id
  CROSS JOIN LATERAL (
    SELECT count(*) AS claims, count(*) FILTER (WHERE claim->>'status' IN ('matches', 'differs')) AS verified,
      count(*) FILTER (WHERE claim->>'status' = 'blocked') AS blocked, count(*) FILTER (WHERE claim->>'status' = 'unverified') AS unverified
    FROM jsonb_array_elements(CASE WHEN jsonb_typeof(r.result->'claims') = 'array' THEN r.result->'claims' END) claim
  ) c
  WHERE r.created_at >= app_now() - interval '7 days' AND r.state = 'completed'
    AND coalesce(r.review_request, r.request)->>'command' = 'prove'
), matches AS (
  SELECT f.project_id, count(*) AS deferred FROM projects.issue_fix_matches m
  JOIN projects.issue_fix_runs f ON f.id = m.run_id
  WHERE m.matched_at >= app_now() - interval '7 days' GROUP BY f.project_id
)
SELECT p.id AS project_id, count(q.project_id) AS proofs, count(*) FILTER (WHERE verified > 0) AS conclusive,
  count(*) FILTER (WHERE verified > 0 AND verified = claims) AS complete,
  coalesce(sum(claims), 0)::bigint AS claims, coalesce(sum(verified), 0)::bigint AS verified,
  coalesce(sum(blocked), 0)::bigint AS blocked, coalesce(sum(unverified), 0)::bigint AS unverified,
  coalesce(m.deferred, 0) AS deferred
FROM projects.projects p
LEFT JOIN proofs q ON q.project_id = p.id
LEFT JOIN matches m ON m.project_id = p.id
WHERE p.deleted_at IS NULL
GROUP BY p.id, m.deferred;

DO $$
BEGIN
  IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'otel_monitor') THEN
    GRANT SELECT ON projects.agent_coverage TO otel_monitor;
  END IF;
END $$;
