-- Whether an episode's email said the monitor was alerting, not only warning. A repeat that is worse
-- than what was mailed in the last 24 hours is mailed too.
ALTER TABLE apis.incident_episodes ADD COLUMN IF NOT EXISTS mailed_alerting BOOLEAN NOT NULL DEFAULT FALSE;
