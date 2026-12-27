ALTER TABLE projects.pr_review_threads
  ADD COLUMN merge_commit text,
  ADD COLUMN merge_branch text,
  ADD COLUMN merged_at timestamptz,
  ADD CHECK ((merge_commit IS NULL) = (merged_at IS NULL));

CREATE INDEX pr_review_branch_heads ON projects.pr_review_threads
  (owner, repo, project_id, merge_branch, merged_at DESC, number DESC)
  INCLUDE (merge_commit) WHERE merged_at IS NOT NULL;
