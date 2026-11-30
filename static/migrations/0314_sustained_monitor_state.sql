-- Qualification belongs to a saved definition, not an in-flight old query.
ALTER TABLE monitors.query_monitors
  ADD COLUMN sustained_state jsonb NOT NULL DEFAULT '{"warning":{"tag":"InRange"},"alert":{"tag":"InRange"}}',
  ADD COLUMN evaluation_generation bigint NOT NULL DEFAULT 0;
