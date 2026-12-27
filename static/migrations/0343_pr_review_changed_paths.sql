-- The files each review's pull request changed, so a later review of the repository finds the proofs that passed
-- on pull requests touching the same directories.
ALTER TABLE projects.pr_review_runs ADD COLUMN IF NOT EXISTS changed_paths text[] NOT NULL DEFAULT '{}';
