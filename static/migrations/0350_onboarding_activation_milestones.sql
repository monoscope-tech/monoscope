ALTER TABLE projects.activation_milestones DROP CONSTRAINT activation_milestones_milestone_check;
ALTER TABLE projects.activation_milestones ADD CONSTRAINT activation_milestones_milestone_check
  CHECK (milestone IN ('ingest_verified', 'dashboard_created', 'monitor_created', 'notification_test_sent',
                       'github_linked', 'prompt_copied', 'setup_pr_requested', 'app_traffic', 'returned_next_day',
                       'setup_reached', 'mcp_connected'));

DROP VIEW projects.activation_funnel;
CREATE VIEW projects.activation_funnel AS
WITH funnel AS (
  SELECT p.id AS project_id, p.created_at,
         min(m.occurred_at) FILTER (WHERE milestone = 'setup_reached') AS setup_reached_at,
         min(m.occurred_at) FILTER (WHERE milestone = 'github_linked') AS github_linked_at,
         min(m.occurred_at) FILTER (WHERE milestone = 'prompt_copied') AS prompt_copied_at,
         min(m.occurred_at) FILTER (WHERE milestone = 'setup_pr_requested') AS setup_pr_requested_at,
         min(m.occurred_at) FILTER (WHERE milestone = 'app_traffic') AS first_traffic_at,
         min(m.occurred_at) FILTER (WHERE milestone = 'mcp_connected') AS mcp_connected_at,
         min(m.occurred_at) FILTER (WHERE milestone = 'returned_next_day') AS returned_next_day_at
  FROM projects.projects p LEFT JOIN projects.activation_milestones m ON m.project_id = p.id
  GROUP BY p.id, p.created_at
)
SELECT *, CASE WHEN github_linked_at IS NOT NULL AND first_traffic_at IS NOT NULL
               THEN greatest(github_linked_at, first_traffic_at) END AS activated_at,
       coalesce(github_linked_at < created_at + interval '7 days'
            AND first_traffic_at < created_at + interval '7 days', false) AS activated_in_seven_days
FROM funnel;
