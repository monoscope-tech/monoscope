-- Message content in Slack receipts is redacted after the retention window; routing fields stay.
ALTER TABLE apis.slack_events ADD COLUMN IF NOT EXISTS redacted_at TIMESTAMPTZ;
CREATE INDEX IF NOT EXISTS slack_events_unredacted ON apis.slack_events (received_at) WHERE redacted_at IS NULL;
