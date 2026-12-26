-- Runtime errors were all filed as critical. They are now rated by impact, which only raises a rating and
-- never touches one a person set.
ALTER TABLE apis.issues ADD COLUMN IF NOT EXISTS severity_set_by_user BOOLEAN NOT NULL DEFAULT FALSE;
