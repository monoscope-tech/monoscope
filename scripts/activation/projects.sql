SELECT p.id, p.title, p.created_at, p.payment_plan, f.prompt_copied_at, f.setup_pr_requested_at,
       f.first_traffic_at, f.github_linked_at, f.returned_next_day_at, f.activated_in_seven_days,
       coalesce(g.installed, false) AS installed, coalesce(g.linked, false) AS linked,
       setup.status, setup.pr_url IS NOT NULL AS ready, setup.updated_at AS setup_changed,
       EXISTS (SELECT FROM projects.project_api_keys k WHERE k.project_id=p.id AND last_ingest_at IS NOT NULL)
       OR EXISTS (SELECT FROM apis.daily_usage d WHERE d.project_id=p.id AND total_requests + total_metrics > 0) AS usage,
       CASE WHEN m.permission='admin' AND u.active AND NOT u.is_sudo AND u.deleted_at IS NULL
            AND lower(p.payment_plan) IN ('free','onboarding')
            AND NOT EXISTS (SELECT FROM projects.project_members other JOIN projects.projects op ON op.id=other.project_id
                            WHERE other.user_id=u.id AND other.project_id<>p.id AND other.active AND other.deleted_at IS NULL
                              AND op.active AND op.deleted_at IS NULL AND op.id<>'00000000-0000-0000-0000-000000000000')
            THEN lower(u.email) END AS recipient
FROM projects.projects p
JOIN projects.activation_funnel f ON f.project_id=p.id
LEFT JOIN LATERAL (
    SELECT user_id, permission FROM projects.project_members WHERE project_id=p.id
      AND active AND deleted_at IS NULL ORDER BY created_at,id LIMIT 1
) m ON true
LEFT JOIN users.users u ON u.id=m.user_id
LEFT JOIN LATERAL (
    SELECT true AS installed, bool_or(r.id IS NOT NULL) AS linked
    FROM projects.git_credentials c LEFT JOIN projects.repositories r ON r.credential_id=c.id AND r.project_id=p.id
    WHERE c.project_id=p.id AND c.installation_id IS NOT NULL HAVING count(*)>0
) g ON true
LEFT JOIN LATERAL (
    SELECT s.status,s.pr_url,s.updated_at FROM projects.onboarding_instrument_runs s
    JOIN projects.repositories r ON r.id=s.repository_id AND r.project_id=p.id
    WHERE s.project_id=p.id ORDER BY s.created_at DESC LIMIT 1
) setup ON true
WHERE p.active AND p.deleted_at IS NULL AND p.id<>'00000000-0000-0000-0000-000000000000'
  AND p.created_at >= now()-interval '30 days'
ORDER BY p.created_at DESC
