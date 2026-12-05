-- Background pattern/group review LLM calls are metered (unpriced) against the AI cap as 'background'.
BEGIN;
ALTER TABLE projects.ai_usage DROP CONSTRAINT ai_usage_source;
ALTER TABLE projects.ai_usage ADD CONSTRAINT ai_usage_source
  CHECK (source IN ('interactive', 'routine', 'slack_investigation', 'conversation_title', 'mcp', 'signal', 'background'));
COMMIT;
