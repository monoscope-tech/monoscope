-- Rate the runtime errors already filed as critical, once, by the same rule as Issues.raiseErrorSeverity.
-- Apart from 0369, so its table lock is not held while this reads the stats.
WITH stats AS (
  SELECT error_id, sum(event_count) AS events, count(*) FILTER (WHERE event_count > 0) AS hours
  FROM apis.error_hourly_stats GROUP BY error_id
), impact AS (
  SELECT i.id, max(e.users_count) AS users, coalesce(sum(s.events), 0) AS events, coalesce(max(s.hours), 0) AS hours
  FROM apis.issues i
  JOIN LATERAL (
    SELECT id, users_count FROM apis.error_patterns WHERE project_id = i.project_id AND hash = i.target_hash
    UNION
    SELECT id, users_count FROM apis.error_patterns WHERE i.is_framework AND project_id = i.project_id AND parent_hash = i.target_hash
  ) e ON TRUE
  LEFT JOIN stats s ON s.error_id = e.id
  WHERE i.issue_type = 'runtime_exception' AND i.severity = 'critical'
  GROUP BY i.id
), rated AS (
  SELECT id, CASE WHEN users >= 5 OR events >= 1000 OR (users >= 1 AND events >= 100) THEN 'critical'
                  WHEN users >= 1 OR events >= 20 OR hours >= 6 THEN 'warning' ELSE 'info' END AS severity
  FROM impact
)
UPDATE apis.issues i SET severity = r.severity, critical = FALSE
FROM rated r WHERE i.id = r.id AND r.severity <> 'critical';
