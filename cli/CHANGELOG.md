# Changelog

## 0.6.35

- `monoscope auth login` adds an account instead of replacing the last one. `monoscope auth logout EMAIL` ends one; `auth logout` still ends all.

- `-p`, `MONOSCOPE_PROJECT` and the `project` setting take a project's name as well as its UUID, and the login that has the project is used.

- `monoscope projects list` shows the projects of every account; `monoscope projects use NAME` sets the default.

## 0.6.34

- `llm-datasets run` asks your agent a dataset's questions and records the answers as an experiment. The agent is a URL or a command, so it can be written in any language. `--judge` has a model check each answer, `--check COMMAND` uses your own check, and `--fail-under PERCENT` fails a CI job.

## 0.6.31

- Breaking: `metrics query --assert` now exits with failure when the query does not return a numeric scalar. Previously it printed a warning and exited successfully. Use `summarize` without a `by` clause for assertion queries.

- Credential files are restricted to `0600` before writing, and the config directory is restricted to `0700`, including existing files and directories. Config init masks token entry.

- The CLI reports its release version, and the installer recognizes an already installed release without downloading it again.
