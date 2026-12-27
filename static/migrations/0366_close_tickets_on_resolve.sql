-- Whether a ticket closes with its issue. Off unless a project asks: some teams close tickets after their own checks.
ALTER TABLE projects.issue_trackers ADD COLUMN close_on_resolve boolean NOT NULL DEFAULT FALSE;
