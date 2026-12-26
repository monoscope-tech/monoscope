-- A judge is a described behaviour whose verdicts are pass/fail scores instead of flags.
ALTER TABLE apis.llm_signals ADD COLUMN IF NOT EXISTS kind TEXT NOT NULL DEFAULT 'signal' CHECK (kind IN ('signal', 'judge'));
