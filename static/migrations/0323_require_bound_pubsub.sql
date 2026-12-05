-- Legacy SDKs publish request logs to Pub/Sub and name the project in the message body.
-- When set, a message for this project is accepted only if it carries an API key of
-- the project as its x-api-key attribute.
ALTER TABLE projects.projects
  ADD COLUMN IF NOT EXISTS require_bound_pubsub BOOLEAN NOT NULL DEFAULT FALSE;
