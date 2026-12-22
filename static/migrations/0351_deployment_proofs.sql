BEGIN;
ALTER TABLE projects.pr_review_settings ADD COLUMN recheck_proofs boolean NOT NULL DEFAULT false;
ALTER TABLE projects.pr_review_proofs
  ADD COLUMN recheck_at timestamptz,
  ADD COLUMN recheck_id uuid REFERENCES projects.pr_review_checks (id) ON DELETE SET NULL,
  ADD COLUMN recheck_traces bigint CHECK (recheck_traces > 0),
  ADD COLUMN recheck_fault text CHECK (recheck_fault IN ('ours','agent_error','pull_request'));
CREATE UNIQUE INDEX pr_review_proofs_recheck ON projects.pr_review_proofs (recheck_id) WHERE recheck_id IS NOT NULL;
COMMIT;
