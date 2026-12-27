-- OAuth 2.1 for remote MCP clients (Claude, ChatGPT, Cursor, ...). A client registers itself
-- (RFC 7591); a member's consent mints a persistent session pinned to one project, so revocation,
-- idle expiry and the member's role are the session's. Codes and tokens are stored as SHA-256 digests.
BEGIN;
CREATE TABLE IF NOT EXISTS users.oauth_clients (
  client_id UUID PRIMARY KEY,
  client_name TEXT NOT NULL,
  redirect_uris TEXT[] NOT NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
CREATE TABLE IF NOT EXISTS users.oauth_grants (
  id UUID PRIMARY KEY,
  client_id UUID NOT NULL REFERENCES users.oauth_clients (client_id) ON DELETE CASCADE,
  session_id UUID NOT NULL REFERENCES users.persistent_sessions (id) ON DELETE CASCADE,
  project_id UUID NOT NULL REFERENCES projects.projects (id) ON DELETE CASCADE,
  redirect_uri TEXT NOT NULL,
  code_challenge TEXT NOT NULL,
  code_hash BYTEA UNIQUE,
  code_expires_at TIMESTAMPTZ NOT NULL,
  access_hash BYTEA UNIQUE,
  access_expires_at TIMESTAMPTZ,
  refresh_hash BYTEA UNIQUE,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
CREATE INDEX IF NOT EXISTS oauth_grants_session_id_idx ON users.oauth_grants (session_id);
CREATE INDEX IF NOT EXISTS oauth_grants_client_id_idx ON users.oauth_grants (client_id);
CREATE INDEX IF NOT EXISTS oauth_grants_project_id_idx ON users.oauth_grants (project_id);
CREATE INDEX IF NOT EXISTS oauth_grants_unredeemed_idx ON users.oauth_grants (code_expires_at) WHERE access_hash IS NULL;
COMMIT;
