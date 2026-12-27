-- A keyed digest of the basic-auth credentials a session was minted under; NULL without basic auth. Changing
-- the credentials ends the CLI logins and MCP connections made with the old ones.
ALTER TABLE users.persistent_sessions ADD COLUMN IF NOT EXISTS basic_credential BYTEA;
