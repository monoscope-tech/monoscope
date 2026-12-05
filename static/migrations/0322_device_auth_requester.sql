-- Who asked for a CLI device code, shown to the approver. Rows (and these columns) are deleted
-- when the code is redeemed or expires.
BEGIN;
ALTER TABLE users.device_auth_codes
  ADD COLUMN requester_ip TEXT,
  ADD COLUMN requester_agent TEXT;
COMMIT;
