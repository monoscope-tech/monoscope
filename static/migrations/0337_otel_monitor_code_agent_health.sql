-- The internal collector's sqlquery/reviews receiver reports, per project with a connected repository,
-- whether reviews and autofix are set up and what they did. Read-only, and only the columns it reads.
DO $$
BEGIN
  IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'otel_monitor') THEN
    GRANT SELECT (id, title, deleted_at) ON projects.projects TO otel_monitor;
    GRANT SELECT (project_id, owner, repo, credential_id) ON projects.repositories TO otel_monitor;
    GRANT SELECT (project_id, owner, repo) ON projects.code_mappings TO otel_monitor;
    GRANT SELECT (project_id, active, template_key) ON apis.ai_routines TO otel_monitor;
    GRANT SELECT (id, project_id, created_at) ON projects.issue_fix_runs TO otel_monitor;
    GRANT SELECT (run_id, result, failure, blocked, finished_at) ON projects.issue_fix_jobs TO otel_monitor;
    GRANT SELECT (id, project_id) ON apis.issues TO otel_monitor;
    GRANT SELECT (issue_id, event, metadata, created_at) ON apis.issue_activity_log TO otel_monitor;
  END IF;
END $$;
