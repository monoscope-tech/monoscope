-- What an MCP grant remembers of its last token rotation: the spent refresh token and the salt that turns it
-- into its successors, so a client that lost the answer can ask again for a minute; and the part all its
-- refresh tokens share, so one spent earlier is recognized and ends the grant.
ALTER TABLE users.oauth_grants
  ADD COLUMN IF NOT EXISTS refresh_family BYTEA,
  ADD COLUMN IF NOT EXISTS spent_refresh_hash BYTEA,
  ADD COLUMN IF NOT EXISTS rotation_salt TEXT,
  ADD COLUMN IF NOT EXISTS rotated_at TIMESTAMPTZ;
