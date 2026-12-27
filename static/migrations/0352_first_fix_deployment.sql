BEGIN;
ALTER TABLE projects.issue_fix_publications ADD COLUMN first_deployed_at timestamptz;

UPDATE projects.issue_fix_publications
SET first_deployed_at = (outcome #>> '{contents,1,contents,1}')::timestamptz
WHERE outcome #>> '{contents,1,tag}' = 'Deployed';
COMMIT;
