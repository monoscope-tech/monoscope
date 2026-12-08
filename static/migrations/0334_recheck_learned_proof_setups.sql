-- Browser-ready setups learned before the setup check (and before its build-the-revision rule) were
-- never checked: Talstack's ran the base's leftover binary on the head and inserted session rows.
-- One stage down, the next proof that reaches the browser with each setup puts it through the check.
UPDATE projects.pr_review_proof_recipes SET stage = 3 WHERE stage = 4;
