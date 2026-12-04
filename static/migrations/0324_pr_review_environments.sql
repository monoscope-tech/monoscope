-- A repository's proof environment. Its check VM size starts standard (6 GiB) and moves to large
-- (12 GiB) when one of its checks runs out of memory.
CREATE TABLE IF NOT EXISTS projects.pr_review_environments (
  project_id UUID NOT NULL REFERENCES projects.projects(id) ON DELETE CASCADE,
  owner TEXT NOT NULL,
  repo TEXT NOT NULL,
  vm_shape TEXT NOT NULL DEFAULT 'standard' CHECK (vm_shape IN ('standard', 'large')),
  -- Test-mode KEY=value credentials proofs export to their setup, encrypted with the API key secret.
  test_credentials TEXT,
  PRIMARY KEY (project_id, owner, repo)
);

-- Who owns each proof's outcome (ours, agent_error, pull_request); NULL for proofs recorded before.
ALTER TABLE projects.pr_review_proofs ADD COLUMN IF NOT EXISTS fault TEXT CHECK (fault IN ('ours', 'agent_error', 'pull_request'));

