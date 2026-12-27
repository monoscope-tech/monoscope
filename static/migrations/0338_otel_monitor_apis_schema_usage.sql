-- 0337's column grants on apis tables need schema USAGE too; without it the collector's code-agent query fails
-- with "permission denied for schema apis" (applied by hand in prod 2026-12-12).
DO $$
BEGIN
  IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'otel_monitor') THEN
    GRANT USAGE ON SCHEMA apis TO otel_monitor;
  END IF;
END $$;
