-- Trying a draft eval on recent conversations is metered apart from saved evals' runs, to limit tries per hour.
BEGIN;
ALTER TABLE projects.ai_usage DROP CONSTRAINT ai_usage_source;
ALTER TABLE projects.ai_usage ADD CONSTRAINT ai_usage_source
  CHECK (source IN ('interactive', 'routine', 'slack_investigation', 'conversation_title', 'mcp', 'signal', 'signal_trial', 'background'));
COMMIT;
