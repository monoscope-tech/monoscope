-- The last setup that reached the browser, and the worker build that verified it: a setup that breaks later
-- (a new worker image, a rule change) falls back to it instead of losing it, and a new worker build
-- re-verifies every repository's setup before its next pull request.
ALTER TABLE projects.pr_review_proof_recipes
  ADD COLUMN IF NOT EXISTS good_setup text,
  ADD COLUMN IF NOT EXISTS good_worker text,
  ADD COLUMN IF NOT EXISTS good_at timestamptz,
  ADD COLUMN IF NOT EXISTS rechecked_worker text;
