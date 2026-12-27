-- When telemetry first reported each version of a service. A version with an earlier one before
-- it is a deployment; a service's first is only where recording began.
CREATE TABLE apis.deployments (
  project_id    uuid NOT NULL REFERENCES projects.projects(id) ON DELETE CASCADE,
  service       text NOT NULL,
  environment   text NOT NULL, -- '' when the service does not report one
  version       text NOT NULL,
  first_seen_at timestamptz NOT NULL,
  PRIMARY KEY (project_id, service, environment, version)
);
CREATE INDEX deployments_recent ON apis.deployments (project_id, first_seen_at DESC);
