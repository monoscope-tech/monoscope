-- Only recover a lost link from a successful publication of this exact result.
WITH origins AS (
  SELECT DISTINCT t.project_id, split_part(r.review_url, '/p/', 1) AS origin
  FROM projects.pr_review_runs r JOIN projects.pr_review_threads t ON t.id = r.thread_id
  WHERE r.review_url ~ '^https://[a-zA-Z0-9.-]+/p/'
), receipts AS (
  SELECT r.id, o.proposal #>> '{call,contents,contents,body}' AS body,
    h.origin || '/p/' || a.project_id || '/ai/runs/' || coalesce(a.root_run_id, a.id) AS url
  FROM projects.pr_review_runs r JOIN projects.pr_review_threads t ON t.id = r.thread_id
  JOIN origins h ON h.project_id = t.project_id
  JOIN apis.ai_routine_runs a ON a.project_id = t.project_id AND a.findings = r.result
    AND a.source = jsonb_build_object('tag','TriggeredRun','contents',jsonb_build_object('tag','PullRequestReview','contents',r.id))
  JOIN apis.ai_agent_operations o ON o.project_id = a.project_id AND o.run_id = a.id
  WHERE r.state = 'completed' AND r.review_url IS NULL AND a.finished_at < r.setup_finished_at
    AND a.status IN ('succeeded','no_findings') AND o.proposal #>> '{call,tag}' = 'NativeCall'
    AND o.proposal #>> '{call,contents,tag}' = 'PublishPullRequestComment'
    AND o.proposal #>> '{call,contents,contents,reviewId}' = r.id::text
    AND o.outcome->>'tag' = 'OperationReturned' AND o.outcome #>> '{contents,rawData,Right}' = r.progress_comment_id::text
), exact AS (
  SELECT id, min(url) AS url FROM receipts WHERE strpos(body, '(' || url || ')') > 0
  GROUP BY id HAVING count(DISTINCT url) = 1
)
UPDATE projects.pr_review_runs r SET review_url = exact.url FROM exact WHERE r.id = exact.id;
