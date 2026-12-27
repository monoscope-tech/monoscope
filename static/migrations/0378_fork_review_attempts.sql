-- An attempt at a review of a pull request from a fork that no member asked for. Those share a daily allowance on every plan.
ALTER TABLE projects.pr_review_attempts ADD COLUMN IF NOT EXISTS unasked_fork BOOLEAN NOT NULL DEFAULT FALSE;
