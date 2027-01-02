-- Set on a company's shared Slack Connect channel: later projects founded from this work-email
-- domain join it, and only addresses on the domain are invited.
ALTER TABLE projects.slack_connect_channels ADD COLUMN IF NOT EXISTS company_domain TEXT;
CREATE INDEX IF NOT EXISTS idx_slack_connect_channels_company ON projects.slack_connect_channels (company_domain, created_at) WHERE company_domain IS NOT NULL;
