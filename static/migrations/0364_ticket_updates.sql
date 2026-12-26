-- Queue an update to an issue's ticket whenever its activity log grows. A trigger, since other
-- triggers write there too. The payload is BgJobs' UpdateTicket; an integration test pins the
-- encoding. Automatic events wait ten minutes, so a flapping issue posts only where it settled.
CREATE FUNCTION apis.queue_ticket_update() RETURNS TRIGGER AS $$
BEGIN
  INSERT INTO background_jobs (run_at, status, payload)
  SELECT app_now() + CASE WHEN NEW.created_by IS NULL THEN interval '10 minutes' ELSE interval '0' END,
    'queued', jsonb_build_object('tag', 'UpdateTicket', 'contents', NEW.id)
  FROM apis.issue_tickets WHERE issue_id = NEW.issue_id AND url IS NOT NULL;
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER trg_queue_ticket_update
  AFTER INSERT ON apis.issue_activity_log
  FOR EACH ROW WHEN (NEW.event <> 'viewed')
  EXECUTE FUNCTION apis.queue_ticket_update();
