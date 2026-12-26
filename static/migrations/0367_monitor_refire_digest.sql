-- When a monitor episode's firing was emailed. The monitor's next firing within 24 hours of it is
-- listed in the daily digest instead of mailed again.
ALTER TABLE apis.incident_episodes ADD COLUMN IF NOT EXISTS mailed_at TIMESTAMPTZ;
