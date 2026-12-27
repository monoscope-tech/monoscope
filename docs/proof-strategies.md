# Fast proofs, by stack

A proof records the merge base and the pull request in two VMs, at the same time, with the same
script. Every second of setup is paid twice and on every review, so the target is a proof that starts
in seconds. The review budget is 30 minutes, but a proof that needs minutes leaves less of it for the
investigation, and costs CPU on a shared host.

Every repository, Monoscope's included, takes the same path: one stack-neutral guest image, a warm
workspace built by the same `prepare.sh`, and services and browsers from the same proof kit. Nothing
in the guest knows a repository, so what works for Monoscope works for a customer, and the reverse.

1. **Start from a warm workspace.** The base's build output survives in a checkpoint, so the head
   compiles only the diff.
2. **Install on demand, once.** Toolchains a repository pins and the services its setup starts
   install through mise into the agent's home; a checkpoint keeps them.
3. **Run what the workspace built.** A setup starts the binary the prepared build made, never a
   build-and-run command, with databases at durability off.

The repository can say how through `.monoscope/PROOF.md`, read from the base revision. The host keeps
the setup that got furthest and then the fastest, and offers it to the next review.

## The levers

| Lever | Where it lives | What it saves |
| :-- | :-- | :-- |
| Guest image | `impact-review-worker/Dockerfile.browser`, `build-guest.mjs` | Toolchains, native libraries, Chromium, a seed cabal store |
| Warm workspace checkpoint | `impact-review-worker/prepare.sh`, `IMPACT_REVIEW_CACHE_DIR` | The base build, pinned toolchains, `node_modules`, `.venv` |
| Proof kit | `impact-review-worker/proof-kit` (`proof-browser`, `proof-service`, `proof-stub`) | Browser, database and third-party plumbing per setup |
| Stored recipe | `projects.pr_review_proof_recipes` | The agent working out setup again |
| Narrow target | `PROOF.md` | Building and starting more than the claim needs |

A guest image is pinned by build id: a checkpoint built on one image is never reused on another, so
rebuild images on a schedule, not per pull request.

## Per stack

`prepare.sh` installs what the repository pins (`.tool-versions`, `mise.toml`, `.nvmrc`,
`.python-version`, `.ruby-version`) with `mise install`. A setup runs with a reset environment, so it
reaches those versions with `eval "$(mise env -s bash)"` or `mise exec -- …`.

### TypeScript and JavaScript

Every `package.json` with a lockfile, at the root and two levels down, installs with the package
manager its lockfile names (pnpm and yarn through corepack) and runs its `build` script. Prefer a
production build plus a static server or the real backend over a dev server: no dependency
pre-bundling on first load, and the recording shows what users get.

### Haskell

The guest carries GHC 9.14.2 and 9.12.2, each with a seeded cabal store of compiled Hackage packages;
anything else builds from Hackage once and stays in the checkpoint. Plain `ghc` is 9.12.2, so a repository
that wants 9.14.2 names it in `with-compiler`; `cabal` then runs the version that built that store. `prepare.sh` builds `make css`, `assets` or `frontend` first
when the Makefile has them (Template Haskell often embeds their output), then `cabal build all` with
tests, its configuration in `cabal.project.local` so later plain `cabal build` and `cabal test` reuse
it. A proof that edits one module recompiles that module and relinks.

### Rust

The checkpoint warms `cargo test --no-run --locked` or the equivalent nextest build. Use the repository's
runner in `/workspace`, for example `cargo nextest run --locked --lib <name>` for a library case or
`--test <suite> <name>` for an integration case. Keep the existing target directory and flags.
To run a local service with the test features, use `cargo build --locked --tests --bin <name>` and
launch the resulting binary. Building a binary alone can change Cargo's feature selection and
recompile dependencies. For claims about a production build, use its exact features and profile.

### Go

Go is fast enough to build cold, but `GOCACHE` and `GOMODCACHE` stay in the checkpoint anyway; build
only what the claim needs (`go build ./cmd/<name>`).

### Python

`uv sync`, `poetry install` or a `.venv` from requirements; native packages (psycopg2, lxml, Pillow)
build against the guest's libraries. Python needs no build, so a proof is the start time of the app.

## Databases and services

`proof-service start postgres` (or `mysql`, `redis`, `minio`, `mongodb`) prints a URL for a server on
a free port with durability off; run the app's own migrations against it in setup. Load sample data
through the product's own API when it has derived state; use SQL only for plain tables. Seed relative
to `now()`, so time-windowed views have data. `proof-stub auth0|workos|stripe|firebase` stands in for
a third party; list it in the review's substitutions.

## Writing PROOF.md

Keep it to the recipe the agent can copy:

- one setup command, unrecorded, that leaves the app ready and returns;
- the URL or command that shows the change, and how to assert it so the base fails;
- what the setup cannot prove, so the agent reports it as unverified instead of failing a proof.

See [Monoscope's own](../.monoscope/PROOF.md).
