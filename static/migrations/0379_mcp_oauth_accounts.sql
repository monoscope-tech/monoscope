-- An MCP connection may reach every project of its member, each call naming one, and other Monoscope accounts
-- the member signs in to. Such a grant is marked rather than inferred from a missing project; grants made
-- before keep the one project consented to.
BEGIN;
ALTER TABLE users.oauth_grants
  ADD COLUMN IF NOT EXISTS all_projects BOOLEAN NOT NULL DEFAULT false,
  DROP CONSTRAINT IF EXISTS oauth_grants_target_check,
  ADD CONSTRAINT oauth_grants_target_check CHECK (num_nonnulls(project_id, relay_url) + all_projects::int = 1 AND (relay_url IS NULL) = (relay_key IS NULL));

-- The accounts added to a grant after consent, each as a session its owner approved at /device.
CREATE TABLE IF NOT EXISTS users.oauth_grant_accounts (
  session_id UUID PRIMARY KEY REFERENCES users.persistent_sessions (id) ON DELETE CASCADE,
  grant_id UUID NOT NULL REFERENCES users.oauth_grants (id) ON DELETE CASCADE
);
CREATE INDEX IF NOT EXISTS oauth_grant_accounts_grant_id_idx ON users.oauth_grant_accounts (grant_id);

-- However a grant ends, the sessions minted for it end too.
CREATE OR REPLACE FUNCTION users.end_oauth_grant_account_session() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  DELETE FROM users.persistent_sessions WHERE id = OLD.session_id;
  RETURN NULL;
END $$;
CREATE OR REPLACE TRIGGER oauth_grant_accounts_end_session AFTER DELETE ON users.oauth_grant_accounts
  FOR EACH ROW EXECUTE FUNCTION users.end_oauth_grant_account_session();

-- A code that adds an account to this grant, rather than signing a CLI in.
ALTER TABLE users.device_auth_codes
  ADD COLUMN IF NOT EXISTS grant_id UUID REFERENCES users.oauth_grants (id) ON DELETE CASCADE;
COMMIT;
