-- When a project last accepted a Pub/Sub message without its API key. Projects that predate 0327
-- start their 30-day quiet window now; the hourly job then requires the key of any that stay quiet.
CREATE TABLE IF NOT EXISTS projects.pubsub_unkeyed (
  project_id UUID PRIMARY KEY REFERENCES projects.projects (id) ON DELETE CASCADE,
  seen_at TIMESTAMPTZ NOT NULL
);
INSERT INTO projects.pubsub_unkeyed (project_id, seen_at)
SELECT id, now() FROM projects.projects WHERE NOT require_bound_pubsub ON CONFLICT DO NOTHING;

-- The project a WhatsApp number answers for, chosen by a Twilio-signed "link <project id>" from that number.
CREATE TABLE IF NOT EXISTS projects.whatsapp_links (
  phone_number TEXT PRIMARY KEY,
  project_id UUID NOT NULL REFERENCES projects.projects (id) ON DELETE CASCADE,
  linked_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
