-- #1173 metered MCP analyze_issue and the signal judge as sources 'mcp' and 'signal', which this
-- check refused, so both failed after their LLM call.
BEGIN;
ALTER TABLE projects.ai_usage DROP CONSTRAINT ai_usage_source;
ALTER TABLE projects.ai_usage ADD CONSTRAINT ai_usage_source
  CHECK (source IN ('interactive', 'routine', 'slack_investigation', 'conversation_title', 'mcp', 'signal'));
COMMIT;
