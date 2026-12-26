-- Test cases saved from production conversations, exported to an evaluation framework.
CREATE TABLE IF NOT EXISTS apis.llm_datasets (
  id UUID PRIMARY KEY DEFAULT gen_random_uuid(),
  project_id UUID NOT NULL REFERENCES projects.projects (id) ON DELETE CASCADE,
  name TEXT NOT NULL CHECK (length(name) BETWEEN 1 AND 80),
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  UNIQUE (project_id, name)
);

CREATE TABLE IF NOT EXISTS apis.llm_dataset_cases (
  id UUID PRIMARY KEY DEFAULT gen_random_uuid(),
  dataset_id UUID NOT NULL REFERENCES apis.llm_datasets (id) ON DELETE CASCADE,
  input TEXT NOT NULL CHECK (length(input) BETWEEN 1 AND 100000),
  expected TEXT CHECK (length(expected) <= 100000),
  conversation_key TEXT,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
-- One case per input: saving it again corrects the expected answer.
CREATE UNIQUE INDEX IF NOT EXISTS llm_dataset_cases_input_idx ON apis.llm_dataset_cases (dataset_id, md5(input));

-- Prompt templates with immutable versions; live_version is the one applications fetch.
CREATE TABLE IF NOT EXISTS apis.llm_prompts (
  id UUID PRIMARY KEY DEFAULT gen_random_uuid(),
  project_id UUID NOT NULL REFERENCES projects.projects (id) ON DELETE CASCADE,
  name TEXT NOT NULL CHECK (length(name) BETWEEN 1 AND 80),
  latest_version INT NOT NULL DEFAULT 1,
  live_version INT NOT NULL DEFAULT 1,
  UNIQUE (project_id, name)
);

CREATE TABLE IF NOT EXISTS apis.llm_prompt_versions (
  prompt_id UUID NOT NULL REFERENCES apis.llm_prompts (id) ON DELETE CASCADE,
  version INT NOT NULL,
  template TEXT NOT NULL CHECK (length(template) BETWEEN 1 AND 100000),
  note TEXT CHECK (length(note) <= 500),
  created_by UUID REFERENCES users.users (id) ON DELETE SET NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  PRIMARY KEY (prompt_id, version)
);
