-- A relay grant sends its MCP calls to the member's self-hosted instance instead of a cloud project.
-- relay_key is that instance's API key, sealed with API_KEY_ENCRYPTION_SECRET_KEY; it goes with the
-- grant row, so revoking the grant (or deleting its session) deletes the key.
ALTER TABLE users.oauth_grants
  ALTER COLUMN project_id DROP NOT NULL,
  ADD COLUMN IF NOT EXISTS relay_url TEXT,
  ADD COLUMN IF NOT EXISTS relay_key TEXT,
  ADD CONSTRAINT oauth_grants_target_check CHECK (num_nonnulls(project_id, relay_url) = 1 AND (relay_url IS NULL) = (relay_key IS NULL));
