ALTER TABLE projects.pr_review_settings ADD COLUMN proof_check text NOT NULL DEFAULT 'off'
  CHECK (proof_check IN ('off', 'report', 'required'));
