-- New projects take Pub/Sub request logs only when the message carries one of their API keys;
-- existing projects keep their setting, since their legacy SDKs may publish without one.
ALTER TABLE projects.projects ALTER COLUMN require_bound_pubsub SET DEFAULT TRUE;

-- A capped project's session-replay bytes for its current UTC day: replays never count toward its event cap.
CREATE TABLE IF NOT EXISTS projects.replay_free_usage (
  project_id UUID PRIMARY KEY REFERENCES projects.projects (id) ON DELETE CASCADE,
  day DATE NOT NULL,
  bytes BIGINT NOT NULL
);
