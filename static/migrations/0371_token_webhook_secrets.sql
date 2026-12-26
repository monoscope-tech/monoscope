-- App deliveries are verified with the deployment's configured secret. A repository connected with a
-- token has its own secret, so one stored with the App's value gets a new one.
UPDATE projects.git_sync t
SET webhook_secret = gen_random_uuid()::text, updated_at = now()
WHERE t.installation_id IS NULL
  AND EXISTS (SELECT 1 FROM projects.git_sync app WHERE app.installation_id IS NOT NULL AND app.webhook_secret = t.webhook_secret);
