-- The @everyone team is created by a trigger in the statement that adds a project's first member, which
-- cannot see the row to add that member's email to. Since 0287 every new project therefore started with
-- no alert recipients. The trigger now fills them in itself.
CREATE OR REPLACE FUNCTION projects.ensure_everyone_team() RETURNS trigger AS $$
BEGIN
  INSERT INTO projects.teams (project_id, created_by, name, description, handle, is_everyone, members, notify_emails, slack_channels, discord_channels, phone_numbers, pagerduty_services)
  VALUES (NEW.project_id, NEW.user_id, 'Everyone', 'All project members and configured integrations', 'everyone', TRUE,
          '{}'::uuid[], ARRAY(SELECT lower(email::text) FROM users.users WHERE id = NEW.user_id), '{}'::text[], '{}'::text[], '{}'::text[], '{}'::text[])
  ON CONFLICT DO NOTHING;
  RETURN NEW;
END $$ LANGUAGE plpgsql;

-- Older teams that someone edited down to nobody stay as they are.
UPDATE projects.teams t
SET notify_emails = m.emails
FROM (
  SELECT pm.project_id, array_agg(DISTINCT lower(u.email::text)) AS emails
  FROM projects.project_members pm JOIN users.users u ON u.id = pm.user_id
  WHERE pm.active AND pm.deleted_at IS NULL
  GROUP BY pm.project_id
) m
WHERE m.project_id = t.project_id AND t.is_everyone AND t.deleted_at IS NULL AND t.notify_emails = '{}'
  AND (t.updated_at = t.created_at OR t.created_at >= '2026-11-15');
