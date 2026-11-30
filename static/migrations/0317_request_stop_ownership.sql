ALTER TABLE apis.ai_routine_runs
  ADD COLUMN request_stopped_at timestamptz
    CHECK (root_run_id = id OR request_stopped_at IS NULL);
