BEGIN;
ALTER TABLE projects.issue_fix_publications ADD COLUMN first_quiet jsonb;

UPDATE projects.issue_fix_publications
SET first_quiet = jsonb_build_object(
  'observedAt', sampled_at,
  'revision', outcome #> '{contents,1,contents,0}',
  'traces', outcome #> '{contents,1,contents,2,contents}')
WHERE outcome #>> '{contents,1,contents,2,tag}' = 'Quiet' AND sampled_at IS NOT NULL;
COMMIT;
