-- The tracker a project's tickets are opened in: a Linear team or a connected GitHub repository.
CREATE TABLE projects.issue_trackers (
  project_id     uuid PRIMARY KEY REFERENCES projects.projects(id) ON DELETE CASCADE,
  label          text NOT NULL,
  linear_team_id uuid,
  linear_key     text, -- sealed, like projects.git_credentials.access_token
  repository_id  uuid REFERENCES projects.repositories(id) ON DELETE CASCADE,
  created_at     timestamptz NOT NULL DEFAULT now(),
  CHECK (num_nonnulls(linear_team_id, linear_key) = 2 AND repository_id IS NULL
      OR num_nonnulls(linear_team_id, linear_key) = 0 AND repository_id IS NOT NULL)
);

-- One ticket per issue. The row is claimed before the tracker is called, so a retry or a
-- second click cannot open another; url is null until the tracker answers.
CREATE TABLE apis.issue_tickets (
  issue_id    uuid PRIMARY KEY REFERENCES apis.issues(id) ON DELETE CASCADE,
  opened_in   uuid NOT NULL, -- the tracker's linear_team_id or repository_id, which may change after
  external_id text,
  url         text,
  claimed_at  timestamptz NOT NULL,
  CHECK ((external_id IS NULL) = (url IS NULL))
);
