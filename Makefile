# Single source of truth for GHC version: cabal.project's `with-compiler: ghc-X.Y.Z`.
# Dockerfile.haskell, Dockerfile.deps and ci/compose.yml must be kept in sync manually.
GHC_VERSION := $(shell awk '/^with-compiler:[[:space:]]*ghc-/ {sub(/^ghc-/, "", $$2); print $$2}' cabal.project)
GHC := ghc-$(GHC_VERSION)
ARCH := $(shell uname -m | sed 's/arm64/aarch64/' | tr '[:upper:]' '[:lower:]')
OS := $(shell uname -s | sed 's/Darwin/osx/' | tr '[:upper:]' '[:lower:]')
OS_ARCH := $(ARCH)-$(OS)

# Detect number of CPU cores (works on macOS and Linux)
NCPUS := $(shell sysctl -n hw.ncpu 2>/dev/null || nproc 2>/dev/null || echo 4)

# App port the live-reload server binds (matches System.Config default; override
# to match a custom PORT in your .env).
PORT ?= 8080

# Built bundles whose content is baked into the page at COMPILE time via
# hashAssetFile/viteAssetFile's TH splice (see BodyWrapper). They're addDependentFile
# deps, so having ghcid watch them makes a JS/CSS-only rebuild trigger a :reload: GHC
# re-runs the splice, the emitted filename/?v= cache-buster updates, and the browser
# fetches the freshly-built bundle instead of a stale cached copy. Without this, a JS
# change never bumps the hash (ghcid only watches .hs) so the old bundle keeps serving.
RELOAD_ASSETS := --reload=static/public/assets/web-components/dist/manifest.json \
                 --reload=static/public/assets/web-components/dist/css/index.css \
                 --reload=static/public/assets/css/tailwind.min.css \
                 --reload=static/public/assets/svgs/fa-sprites/regular.svg \
                 --reload=static/public/assets/svgs/fa-sprites/solid.svg
RELOAD_ENV := --reload=.env

css-start:
	./node_modules/.bin/tailwindcss -i ./static/public/assets/css/tailwind.css -o ./static/public/assets/css/tailwind.min.css --watch 2>&1 | tee css.log
post-css:
	./node_modules/.bin/tailwindcss -i ./static/public/assets/css/tailwind.css -o ./static/public/assets/css/tailwind.min.css
# Conventional targets built by the proof guest before Cabal.
.PHONY: assets
css: post-css
assets: build-chart-cli

kill-web-components-watch:
	@PIDS=$$(pgrep -f '$(CURDIR)/web-components/node_modules/.bin/[v]ite build --watch' 2>/dev/null || true); \
	for PID in $$PIDS; do \
		PGID=$$(ps -o pgid= -p $$PID 2>/dev/null | tr -d ' '); \
		[ -n "$$PGID" ] && echo "Stopping stale web-components watcher process group $$PGID" && kill -TERM -$$PGID 2>/dev/null || true; \
	done; \
	[ -z "$$PIDS" ] || sleep 1

web-components-watch: kill-web-components-watch
	cd web-components && npm run watch 2>&1 | tee ../web-components.log
run:
	cabal run

# CYPRESS_RECORD_KEY comes from .env (Cypress reads it natively)
cypress:
	set -a && . ./.env && npx cypress run --record

# Stop only this checkout's listeners. Snapshot their identities before signalling:
# clients and a replacement server on the same port belong to different lifetimes.
kill-live-reload:
	@SELF=$$(ps -o pgid= -p $$$$ | tr -d ' '); \
	[ -n "$$SELF" ] || exit 1; \
	PIDS=$$(lsof -ntiTCP:$(PORT) -sTCP:LISTEN 2>/dev/null); \
	owned() { \
		PGID=$$(ps -o pgid= -p "$$1" 2>/dev/null | tr -d ' '); \
		[ -n "$$PGID" ] && [ "$$PGID" != "$$SELF" ] && \
		[ "$$(lsof -a -p "$$1" -d cwd -Fn 2>/dev/null | sed -n 's/^n//p')" = "$(CURDIR)" ]; \
	}; \
	listening() { lsof -a -p "$$1" -ntiTCP:$(PORT) -sTCP:LISTEN >/dev/null 2>&1; }; \
	TARGETS=$$(for PID in $$PIDS; do \
		if ! owned "$$PID"; then \
			listening "$$PID" || continue; \
			echo "Refusing port $(PORT) listener $$PID: it is not a separate server job in $(CURDIR)" >&2; exit 1; \
		fi; \
		STARTED=$$(ps -o lstart= -p "$$PID" 2>/dev/null | xargs); \
		if [ -z "$$STARTED" ]; then \
			listening "$$PID" || continue; \
			echo "Refusing port $(PORT) listener $$PID: its start time is unavailable" >&2; exit 1; \
		fi; \
		printf '%s %s %s\n' "$$PID" "$$PGID" "$$STARTED"; \
	done) || exit 1; \
	if [ -n "$$TARGETS" ]; then \
		for SIGNAL in TERM KILL; do \
			printf '%s\n' "$$TARGETS" | while read -r PID GROUP STARTED; do \
				if owned "$$PID" && [ "$$PGID" = "$$GROUP" ] && \
					[ "$$(ps -o lstart= -p "$$PID" 2>/dev/null | xargs)" = "$$STARTED" ] && \
					listening "$$PID"; then \
					echo "Stopping $(CURDIR) listener $$PID ($$SIGNAL)"; \
					kill -$$SIGNAL -$$GROUP 2>/dev/null || true; \
				fi; \
			done; \
			[ "$$SIGNAL" != TERM ] || sleep 1; \
		done; \
	else \
		echo "No original listeners remain on :$(PORT)"; \
	fi

# ghcid gives up for good ("No files loaded, nothing to wait for") when a branch switch
# changes the module graph under it, so both watchers restart it and say so in the log.
# Each ghcid restart orphans its old GHCi (5-50 GB, sometimes still holding :8080), so
# reap before every start and after every load. -M caps a runaway session's heap.
REAP_GHCI = scripts/reap-ghci.sh
GHCI_RTS = -M16g
GHCID_RESTART = echo "── ghcid exited at $$(date +%T) (a branch switch or cabal change usually does this); restarting"; sleep 2

live-reload: kill-live-reload
	@GHCI_MAX=$${GHCI_MAX:-6} $(REAP_GHCI)
	@trap 'exit 130' INT TERM; while :; do \
	  $(REAP_GHCI); \
	  ghcid --command 'cabal repl monoscope:lib:monoscope monoscope-shared:lib:monoscope-shared --no-semaphore --ghc-options="-j$(NCPUS) -O0 -Wno-error=unused-imports -Wno-error=unused-top-binds" --repl-options="+RTS $(GHCI_RTS) -RTS" --with-compiler=$(GHC)' --test ':! $(REAP_GHCI)' --test ':run Start.startApp' $(RELOAD_ASSETS) $(RELOAD_ENV) --warnings; \
	  $(GHCID_RESTART); \
	done

# The CLI is its own package with no libpq/librdkafka/grpc linkage — see
# cli/monoscope-cli.cabal. Build it on its own; it does not need the server
# library, the frontend assets or a database.
# NB: -O0 here must match live-reload and live-test-dev. monoscope-shared is
# shared with those ghcid sessions; building it at a different optimisation level
# swaps the dylib under GHCi and the next reload dies with "symbol not found in
# flat namespace".
cli-build:
	cabal build monoscope-cli:exe:monoscope --ghc-options="-O0"

# Keep release objects separate from the shared library loaded by ghcid.
cli-release-build:
	@case "$$(uname -s)" in \
	  Darwin) dead_code="-optl-Wl,-dead_strip" ;; \
	  *) dead_code="-split-sections -optl-Wl,--gc-sections" ;; \
	esac; \
	release_opts="-O2 $$dead_code +RTS -A64m -n2m -RTS"; \
	cabal build monoscope-cli:exe:monoscope -j --builddir=dist-newstyle/cli-release --write-ghc-environment-files=never --ghc-options="$$release_opts" && \
	BIN=$$(./scripts/cli-bin.sh --builddir=dist-newstyle/cli-release --write-ghc-environment-files=never --ghc-options="$$release_opts") && \
	./scripts/package-cli.sh "$$BIN" ./monoscope

cli-test:
	cabal test monoscope-cli:cli-tests --ghc-options="-O0" --test-show-details=direct

live-reload-cli:
	ghcid --command 'cabal repl exe:monoscope --no-semaphore --ghc-options="-O0 -Wno-error=unused-imports -Wno-error=unused-top-binds" --with-compiler=$(GHC)' $(RELOAD_ENV) --warnings 2>&1 | tee build-cli.log

live-test-reload:
	ghcid --command 'cabal repl lib:monoscope test/unit/Main.hs --no-semaphore --ghc-options=-Wno-error=unused-imports --with-compiler=$(GHC)' --test ':run main' $(RELOAD_ENV) --warnings

live-test-reload-unit:
	ghcid --test 'cabal test monoscope:unit-tests --test-show-details=streaming' $(RELOAD_ENV)

live-test-reload-all:
	ghcid --test 'cabal test monoscope:tests --test-show-details=streaming' $(RELOAD_ENV)

# Integration tests with lib+test in ONE GHCi target (Jade's "cabal test-dev" trick).
# `:reload` crosses src/<->test/ boundaries — no relink between iterations.
# `-osuf dyn_o -hisuf dyn_hi` reuses the .dyn_o artifacts cabal already wrote, so
# the cold load is fast. `-fobject-code` is the reliability half: without it GHCi
# recompiles CHANGED modules to bytecode while unchanged ones stay object code,
# and a bytecode module referencing an object module's constructor info-table
# (`..._con_info`) fails macOS flat-namespace resolution in dynLoadObjs — the
# intermittent "symbol not found in flat namespace" relink flake. Forcing every
# recompile to object code keeps the whole session single-mode, so it can't mix.
# Keep GHCi suffix flags out of Cabal dependency hashes.
# Filter with: TEST_MATCH=Monitoring make live-test-dev
# (hspec-discover node names drop the module's "Spec" suffix)
# NB: GHCi's :main only strips quotes at token start, so `--match="X"` would
# pass the quote chars to hspec and silently match nothing — keep the space form.
TEST_MATCH ?=
# Hspec args live in .test-args, read on every run: refocus a running watcher with
# `echo '--match LiveTail' > .test-args` instead of restarting it. TEST_MATCH seeds the file.
# The impact-review specs launch the worker's Node host; CI installs its packages, and a fresh
# checkout has an empty node_modules, so those specs failed only locally. Reinstalls on a lock change.
IMPACT_WORKER_DEPS := impact-review-worker/node_modules/.package-lock.json
$(IMPACT_WORKER_DEPS): impact-review-worker/package-lock.json
	cd impact-review-worker && npm ci --ignore-scripts --no-audit

# Reads and writes go through a real TimeFusion, as in CI.
live-test-dev: build-chart-cli $(IMPACT_WORKER_DEPS) timefusion-start
	@GHCI_MAX=$${GHCI_MAX:-6} $(REAP_GHCI)
	@$(if $(TEST_MATCH),echo '--match "$(TEST_MATCH)"' > .test-args,touch .test-args)
	@echo "live-test-dev: hspec args from .test-args: [$$(cat .test-args)] (empty = whole suite)" | tee build-test-dev.log
	@trap 'exit 130' INT TERM; while :; do \
	  $(REAP_GHCI); \
	  USE_EXTERNAL_DB=true LOG_LEVEL=attention TIMEFUSION_PG_TEST_URL=$(TIMEFUSION_PG_TEST_URL) \
	  ghcid --command 'cabal repl monoscope:test:test-dev -fdevtest --no-semaphore --ghc-options="-j$(NCPUS) -O0 -Wno-error=unused-imports" --repl-options="-fobject-code -osuf dyn_o -hisuf dyn_hi +RTS -T $(GHCI_RTS) -RTS" --with-compiler=$(GHC)' \
		--test ':! $(REAP_GHCI)' --test ':cmd Prelude.fmap (":main " Prelude.++) (Prelude.readFile ".test-args")' --reload=.test-args $(RELOAD_ENV) --warnings 2>&1; \
	  $(GHCID_RESTART); \
	done | tee -a build-test-dev.log

hot-reload:
	livereload -f reload.trigger static/public/ & \
	ghcid --command 'cabal repl --no-semaphore --ghc-options=-Wno-error=unused-imports' --test ':run Start.startApp' --test ':! (sleep 1 && touch static/public/reload.trigger)' $(RELOAD_ENV) --warnings

watch:
	# https://github.com/MercuryTechnologies/ghciwatch/issues/143
	# GHCI currently doesnt support non-terminating test actions like webservers.
	# So it should be used only for checking compile time and generating static-ls actions
	# And for repeatedly running tests on code changes
	# ghciwatch --test-ghci Start.startApp --error-file errors.err  --before-startup-shell hpack --clear  --watch
	ghciwatch --error-file errors.err  --before-startup-shell hpack --clear  --watch


live-test-reload-cabal:
	ghcid --test 'cabal test --test-show-details=streaming' $(RELOAD_ENV)

# `make test` = the fast default: PROCESS-level sharded integration suite. In-process
# hspec `parallel` deadlocks on the per-test resource-pool lifecycle (see
# test/integration/Main.hs), so we run SHARDS copies of the test binary concurrently —
# each its own RTS running a disjoint shard SEQUENTIALLY (no shared state to race).
# Fast by default; no env/params to remember.
test: test-shards

# Build once, then run SHARDS shard processes concurrently. Each shard keeps ~1 test DB
# live, so SHARDS * ~9 connections must stay under Postgres max_connections — 6 is safe
# on a stock (100) server; bump SHARDS with the tmpfs DB (`make timescaledb-docker-tmp`,
# max_connections=200). Per-shard output: build-shard-<i>.log.
SHARDS ?= 6
test-shards: $(IMPACT_WORKER_DEPS)
	cabal build integration-tests --ghc-options="-O0 +RTS -A64m -RTS"
	@bin=$$(cabal list-bin integration-tests); echo "sharding $(SHARDS)x: $$bin"; \
	rm -f build-shard-*.log; \
	for i in $$(seq 0 $$(( $(SHARDS) - 1 ))); do \
	  ( start=$$(date +%s); SHARD_INDEX=$$i SHARD_TOTAL=$(SHARDS) USE_EXTERNAL_DB=true LOG_LEVEL=attention \
	    $$bin --color > build-shard-$$i.log 2>&1; echo "[shard-time] $$(( $$(date +%s) - start ))s" >> build-shard-$$i.log ) & \
	done; wait; \
	echo "=== per-shard (wall-clock | result) — wide spreads ⇒ rebalance ==="; \
	for i in $$(seq 0 $$(( $(SHARDS) - 1 ))); do \
	  printf "shard %s: %-6s | %s\n" "$$i" "$$(sed -n 's/.*\[shard-time\] //p' build-shard-$$i.log | tail -1)" "$$(grep -hE 'examples?, [0-9]+ failures?' build-shard-$$i.log | tail -1)"; \
	done; \
	green=$$(grep -lE "examples?, 0 failures" build-shard-*.log | wc -l | tr -d ' '); \
	if [ "$$green" -ne $(SHARDS) ] || grep -qE "[1-9][0-9]* failures?|error:|Interrupted" build-shard-*.log; then \
	  echo "SHARDED RUN FAILED ($$green/$(SHARDS) shards green) — failing shard output:"; \
	  for f in build-shard-*.log; do grep -qE "examples?, 0 failures" "$$f" || { echo "### $$f"; grep -E "✘| [0-9]+\) |error:|but got|expected|Interrupted" "$$f" | head -20; }; done; exit 1; \
	else echo "ALL SHARDS GREEN ($$green/$(SHARDS))"; fi

test-unit:
	cabal test unit-tests -j --ghc-options="-O0"  --test-show-details=direct --test-options='--color --jobs=$(NCPUS)'

# doctest loads the libraries from the inplace package db, so they must be built first (as CI does).
test-doctests:
	cabal build monoscope:lib:monoscope monoscope-shared:lib:monoscope-shared monoscope-cli:lib:monoscope-cli monoscope-proto:lib:monoscope-proto -f-devtest -j --ghc-options="-O0"
	cabal test doctests -f-devtest -j --ghc-options="-O0" --test-show-details=direct

# USE_EXTERNAL_DB=true is load-bearing on every target below that touches the DB: it selects
# the TimescaleDB container. Drop it and the harness boots tmp-postgres from the homebrew
# postgres on PATH, which has no timescaledb_toolkit — migration 0001 fails and EVERY example
# dies in setup with SomePostgreSqlException, looking for all the world like a broken change.
test-integration: $(IMPACT_WORKER_DEPS)
	LOG_LEVEL=attention USE_EXTERNAL_DB=true cabal test integration-tests -j --ghc-options="-O0" --test-show-details=direct --test-options='--color --jobs=$(NCPUS)'

# TimeFusion bring-up for integration tests: origin/master of the timefusion repo, built in its own
# detached worktree, so a WIP branch checked out in TIMEFUSION_DIR never becomes the test server.
TIMEFUSION_DIR ?= ../timefusion
TIMEFUSION_BUILD ?= $(abspath $(TIMEFUSION_DIR)-test)
TIMEFUSION_PG_TEST_URL ?= postgresql://postgres:postgres@127.0.0.1:12345/postgres

# TimeFusion configured as CI's container (pullrequest.yml): only its settings, plus .env.minio's
# MinIO credentials. Its own table prefix pairs with the worktree's own data dir: a WAL publishing
# into another data dir's tables fails. A no-op once one answers on :12345. TZ=UTC as in CI: it
# reads bound timestamp parameters in the host's zone, which shifts every Hasql time window here.
timefusion-start:
	@nc -z 127.0.0.1 12345 2>/dev/null && { echo "TimeFusion already up on :12345"; git -C $(TIMEFUSION_DIR) fetch -q origin master; \
	  [ "$$(git -C $(TIMEFUSION_BUILD) rev-parse HEAD)" = "$$(git -C $(TIMEFUSION_DIR) rev-parse origin/master)" ] || \
	    echo "⚠ it runs $$(git -C $(TIMEFUSION_BUILD) log --oneline -1), behind origin/master: make timefusion-stop timefusion-start"; } || { \
	  git -C $(TIMEFUSION_DIR) fetch -q origin master && \
	  { [ -d $(TIMEFUSION_BUILD) ] || git -C $(TIMEFUSION_DIR) worktree add -q --detach $(TIMEFUSION_BUILD) origin/master; } && \
	  git -C $(TIMEFUSION_BUILD) checkout -q --detach origin/master && echo "TimeFusion $$(git -C $(TIMEFUSION_BUILD) log --oneline -1)" && \
	  $(MAKE) -C $(TIMEFUSION_BUILD) minio-start && cd $(TIMEFUSION_BUILD) && cargo build --release > /tmp/timefusion.log 2>&1 && \
	  { set -a; eval "$$(grep '^AWS_' .env.minio)"; set +a; \
	    PGWIRE_PORT=12345 PGWIRE_USER=postgres PGWIRE_PASSWORD=postgres TIMEFUSION_ALLOW_INSECURE_AUTH=true \
	    TIMEFUSION_TABLE_PREFIX=monoscope-tests TIMEFUSION_DATA_DIR=./data/monoscope-tests \
	    TIMEFUSION_BUFFER_FLUSH_IMMEDIATELY=true TIMEFUSION_FOYER_DISABLED=true TIMEFUSION_BUFFER_MAX_MEMORY_MB=512 OTEL_TRACES_EXPORTER=none \
	    TZ=UTC nohup ./target/release/timefusion >> /tmp/timefusion.log 2>&1 & echo $$! > /tmp/timefusion.pid; } && \
	  for i in $$(seq 1 900); do nc -z 127.0.0.1 12345 2>/dev/null && { echo "TimeFusion up on :12345"; exit 0; }; sleep 1; done; \
	  tail -50 /tmp/timefusion.log; exit 1; }

timefusion-stop:
	$(MAKE) -C $(TIMEFUSION_BUILD) tf-stop

# Whether a local TimeFusion answers on the PGWire port the TF watcher and tests use.
timefusion-status:
	@nc -z 127.0.0.1 12345 && echo "TimeFusion up on :12345" || (echo "TimeFusion is not running — make timefusion-start"; exit 1)

# Run integration tests against a real TimeFusion (started + stopped automatically).
test-integration-tf: timefusion-start
	@rc=0; \
	TIMEFUSION_PG_TEST_URL=$(TIMEFUSION_PG_TEST_URL) LOG_LEVEL=attention USE_EXTERNAL_DB=true \
		cabal test integration-tests -j --ghc-options="-O0" --test-show-details=direct --test-options='--color --jobs=$(NCPUS)' || rc=$$?; \
	$(MAKE) timefusion-stop; \
	exit $$rc

test-collector-tier1:
	./test/collector/run.sh

test-collector-drift:
	./test/collector/check-drift.sh

bench-collector-tier1:
	./test/collector/bench.sh

live-test-unit:
	ghcid --test 'cabal test monoscope:unit-tests --test-show-details=streaming' $(RELOAD_ENV)

live-reload-doctests:
	ghcid --command 'cabal repl lib:monoscope --no-semaphore --ghc-options=-Wno-error=unused-imports --with-compiler=$(GHC)' --test ':! cabal test monoscope:doctests --ghc-options="-O0" --test-show-details=streaming' $(RELOAD_ENV)

# One pinned fourmolu for laptops and the fourmolu workflow: a different version
# reformats nearly every file, so the bot rewrote signed-off trees and the
# prebuilt deploy image (keyed on the tree) never matched.
FOURMOLU_VERSION := 0.19.0.0
FOURMOLU := .ci/fourmolu-$(FOURMOLU_VERSION)
HS_FILES = $$(find ./src/ ./shared/ ./cli/ -name '*.hs')

$(FOURMOLU):
	@mkdir -p $(@D)
	curl -fsSL https://github.com/fourmolu/fourmolu/releases/download/v$(FOURMOLU_VERSION)/fourmolu-$(FOURMOLU_VERSION)-$(OS)-$(shell uname -m) -o $@.tmp
	chmod +x $@.tmp && mv $@.tmp $@

fmt: $(FOURMOLU)
	$(FOURMOLU) --mode inplace $(HS_FILES)

fmt-check: $(FOURMOLU)
	@$(FOURMOLU) --mode check $(HS_FILES) >/dev/null 2>&1 || { echo "── not fourmolu-formatted: run \`make fmt\` and commit (CI would rewrite the tree)"; exit 1; }

# CI regenerates monoscope.cabal itself, so a stale committed copy only breaks local
# builds (a migration missing from extra-source-files, a module ghcid can't see).
hpack-check:
	@committed=$$(grep -v '^-- ' monoscope.cabal); generated=$$(hpack - | grep -v '^-- '); [ "$$committed" = "$$generated" ] || { echo "── monoscope.cabal is stale: run \`hpack\` and commit"; exit 1; }

fix-imports:
	fix-imports $$(find ./src -name '*.hs') <$$(find ./src -name '*.hs')

lint:
	hlint src

fix-lint:
	hlint src/ --refactor --refactor-options="--inplace"

# Add a FontAwesome icon to the sprite sheet.
# Usage: make fa-add ICON=arrow-right STYLE=solid
#        make fa-add ICON=circle-check STYLE=regular
fa-add:
	@test -n "$(ICON)" || (echo "usage: make fa-add ICON=icon-name STYLE=solid|regular"; exit 1)
	python3 scripts/fa-add.py $(ICON) $${STYLE:-regular}

gen-proto:
	cd proto && protoc --plugin=protoc-gen-haskell=`which proto-lens-protoc` \
    --haskell_out=. \
    --proto_path=. \
    $$(find opentelemetry -name '*.proto')

# Sync proto/opentelemetry/ from upstream open-telemetry/opentelemetry-proto.
# Defaults to the latest release tag; override with `make sync-otel-proto OTEL_PROTO_REF=main`.
# Only the `opentelemetry/` tree is copied; nothing else from upstream lands here.
sync-otel-proto:
	@set -euo pipefail; \
	REF=$${OTEL_PROTO_REF:-$$(git ls-remote --tags --refs https://github.com/open-telemetry/opentelemetry-proto.git \
		| awk -F/ '{print $$NF}' | grep -E '^v[0-9]+\.[0-9]+\.[0-9]+$$' | sort -V | tail -1)}; \
	echo "syncing opentelemetry-proto @ $$REF"; \
	TMP=$$(mktemp -d); trap "rm -rf $$TMP" EXIT; \
	git -C $$TMP clone --depth=1 --branch=$$REF https://github.com/open-telemetry/opentelemetry-proto.git src >/dev/null 2>&1; \
	rm -rf proto/opentelemetry; \
	mkdir -p proto/opentelemetry; \
	cp -R $$TMP/src/opentelemetry/. proto/opentelemetry/; \
	echo "$$REF" > proto/opentelemetry/.version; \
	echo "wrote proto/opentelemetry/.version=$$REF — run 'make gen-proto && hpack' next"

# Convenience alias — Haskell bindings are regenerated automatically by
# proto-lens-setup at cabal build time, so syncing the .proto files is enough.
update-otel-proto: sync-otel-proto

timescaledb-docker:
	docker run -it --rm --name=monoscope -p 5432:5432/tcp -e POSTGRES_PASSWORD=postgres -e POSTGRES_DB=monoscope -v $$HOME/pg-data:/home/postgres/pgdata \
		docker.io/timescale/timescaledb-ha:pg16-all -c shared_preload_libraries='pg_stat_statements,timescaledb'

timescaledb-docker-tmp:
	docker run -it --rm --name=monoscope -p 5432:5432/tcp \
		-e POSTGRES_PASSWORD=postgres -e POSTGRES_DB=monoscope \
		-e TZ=UTC \
		--mount type=tmpfs,destination=/home/postgres/pgdata,tmpfs-size=2G \
		--user root \
		--entrypoint /bin/bash \
		docker.io/timescale/timescaledb-ha:pg16-all \
		-c "chown -R postgres:postgres /home/postgres/pgdata && \
		    exec gosu postgres docker-entrypoint.sh postgres \
		    -c shared_preload_libraries='pg_stat_statements,timescaledb' \
		    -c max_connections=200"

# Local MinIO for replay/S3 integration tests. Requires the `minio` binary
# (`brew install minio/stable/minio` on macOS, or
# `curl -O https://dl.min.io/server/minio/release/linux-amd64/minio && chmod +x minio`).
# Data dir is gitignored under .local/. Tests probe MINIO_ENDPOINT (default
# http://127.0.0.1:9000) and pendingWith if it's not reachable.
minio-local:
	@mkdir -p .local/minio-data
	@echo "Starting MinIO at http://127.0.0.1:9000 (console http://127.0.0.1:9001)"
	@echo "  access key: minioadmin"
	@echo "  secret key: minioadmin"
	MINIO_ROOT_USER=minioadmin MINIO_ROOT_PASSWORD=minioadmin \
	  minio server .local/minio-data --address ":9000" --console-address ":9001"

show-os-arch:
	@echo "OS and Architecture: $(OS_ARCH)"

show-ghc-version:
	@echo "GHC Version: $(GHC_VERSION)"


CHART_CLI_PATH ?= $(CURDIR)/chart-cli
build-chart-cli:
	cd web-components && $(if $(shell command -v bun),bun,npx --yes bun@1.4.5) build --compile src/chart-cli.ts --outfile "$(CHART_CLI_PATH)"

build-chart-cli-linux:
	cd web-components && bun build --compile --target=bun-linux-x64 src/chart-cli.ts --outfile ../chart-cli

# Every watcher and dependency runs in one `services` window, one pane per
# worktree+job, tracked by a session option so an agent in any window reuses
# the pane instead of opening another. Panes run a shell and the job is typed
# in, so the C-c on reuse stops the job without closing the pane.
TMUX_WT := $(notdir $(CURDIR))
define tmux_pane
	@KEY=@$(1)-$(TMUX_WT); PANE=$$(tmux show-option -qv $$KEY 2>/dev/null); \
	alive() { [ -n "$$PANE" ] && tmux list-panes -a -F '#{pane_id}' | grep -qx "$$PANE"; }; \
	if alive; then tmux send-keys -t "$$PANE" C-c; sleep 0.5; fi; \
	if alive; then \
		echo "Reusing pane $$PANE for $(TMUX_WT):$(1)"; \
	elif [ -n "$$TMUX" ]; then \
		if tmux list-windows -F '#{window_name}' | grep -qx services; then \
			PANE=$$(tmux split-window -d -t :services -c "$(CURDIR)" -P -F '#{pane_id}'); \
		else \
			PANE=$$(tmux new-window -d -n services -c "$(CURDIR)" -P -F '#{pane_id}'); \
			tmux set-option -w -t :services pane-border-status top; \
			tmux set-option -w -t :services pane-border-format ' #{@job} '; \
		fi; \
		tmux set-option -p -t "$$PANE" @job "$(TMUX_WT):$(1)"; tmux select-layout -t :services tiled; \
		tmux set-option $$KEY "$$PANE"; \
		echo "Started $(TMUX_WT):$(1) in pane $$PANE (window services)"; \
	else \
		echo "Not in tmux — running in foreground"; $(2); exit; \
	fi; \
	tmux send-keys -t "$$PANE" '$(2)' Enter
endef

# Pin the build pane to the current one instead (`make tmux-unpin` to clear).
tmux-pin-here:
	@tmux set-option @build-$(TMUX_WT) "$$TMUX_PANE" && echo "Pinned build pane to $$TMUX_PANE"

tmux-unpin:
	@tmux set-option -u @build-$(TMUX_WT) && echo "Unpinned build pane"

tmux-live-reload:
	$(call tmux_pane,build,make live-reload 2>&1 | tee build.log)

tmux-live-reload-cli:
	$(call tmux_pane,build,make live-reload-cli 2>&1 | tee build-cli.log)

# The Vite watcher gets its own pane, not the build pane, whose reuse C-c's
# live-reload. Worth supervising: when this dies the server keeps serving the
# last-built bundle, so server-side changes appear and client-side ones silently do not.
tmux-web-components-watch:
	$(call tmux_pane,wc,make web-components-watch)

# Start once and leave running: every reload after the first recompiles only what changed.
# Refocus it by editing .test-args (see live-test-dev) — never by restarting, which reloads
# all ~220 modules.
tmux-live-test-dev:
	$(call tmux_pane,test,make live-test-dev)

tmux-minio-local:
	$(call tmux_pane,minio,make minio-local)

e2e-install:
	@test -x e2e/node_modules/.bin/playwright || (cd e2e && npm install && npx playwright install chromium)

# These go through scripts/e2e.sh, which starts a throwaway server on 8081 against
# monoscope_e2e. Do not "simplify" them back to a bare `npx playwright test`: that talks
# to whatever holds the port, and `make live-reload` holds 8080 against the PRODUCTION
# database. See e2e/README.md.
test-e2e: e2e-install
	scripts/e2e.sh

test-e2e-real: e2e-install
	E2E_REAL_PROVIDERS=true scripts/e2e.sh

test-e2e-ui: e2e-install
	scripts/e2e.sh --ui

# ---------------------------------------------------------------------------
# A worktree that reuses this checkout's build state instead of rebuilding it.
#
# Dependencies are already shared system-wide through ~/.cabal/store — but only
# while every checkout resolves to the same store keys. A `package *` stanza in
# cabal.project.local feeds its ghc-options into EVERY dependency's hash and
# forks a private copy of the whole dependency set, so keep dev flags scoped to
# the named local packages (see cabal.project.local).
#
# What is left is per-worktree: dist-newstyle/src (~450MB of source-repository-package
# git checkouts — cabal has no global VCS cache, so each worktree re-clones them)
# and node_modules. On APFS `cp -c` clones both, near-instantly and at no disk
# cost until the copies diverge.
#
# dist-newstyle/build is deliberately NOT seeded: cabal's build config records
# the absolute project root, so a clone at a new path always reconfigures and
# GHC recompiles every module anyway (measured — a seeded worktree recompiled
# monoscope-shared from scratch). The three local packages are the one thing a
# worktree genuinely has to build.
#
#   make worktree NAME=my-feature [WORKTREE_DIR=/path/to/checkout]
WORKTREE_DIR ?= $(abspath ..)/monoscope-$(NAME)

worktree:
	@test -n "$(NAME)" || { echo "usage: make worktree NAME=<branch> [WORKTREE_DIR=path]"; exit 1; }
	git worktree add -b "$(NAME)" "$(WORKTREE_DIR)"
	@mkdir -p "$(WORKTREE_DIR)/dist-newstyle"
	@for d in dist-newstyle/src node_modules web-components/node_modules e2e/node_modules; do \
		[ -d "$$d" ] || continue; \
		printf 'seeding %s ... ' "$$d"; \
		cp -Rc "$$d" "$(WORKTREE_DIR)/$$d" 2>/dev/null \
			|| { rm -rf "$(WORKTREE_DIR)/$$d"; cp -R "$$d" "$(WORKTREE_DIR)/$$d"; }; \
		echo done; \
	done
	@for f in .env cabal.project.local; do [ -f "$$f" ] && cp "$$f" "$(WORKTREE_DIR)/$$f" || true; done
	@echo "worktree ready: $(WORKTREE_DIR)"

.PHONY: worktree

# ---------------------------------------------------------------------------
# Local CI. Runs the same checks GitHub Actions runs, in the same images, and
# publishes a signed-by-push attestation so CI skips whatever you already proved.
# Restrict to some of them with CHECKS: `make ci CHECKS="doctests unit-tests"`.
# See docs/local-ci.md.
CHECKS ?=

ci:
	./scripts/ci/ci.sh local $(CHECKS)

# Run local checks, publish passing results, then show what GitHub still needs.
# A committed, clean tree also gets its deploy image, built alongside the checks so
# `make ship` only has to deploy it.
ci-signoff: fmt-check hpack-check
	@result=0; image_pid=''; mkdir -p .ci; \
	if [ -z "$$(git status --porcelain)" ]; then \
	  CI_IMAGE_PARENT=$$PPID ./scripts/ci/ci.sh image > .ci/image.log 2>&1 & image_pid=$$!; \
	else echo "── uncommitted changes: skipping the deploy image (commit and rerun to build it)"; fi; \
	./scripts/ci/ci.sh local $(CHECKS) || result=$$?; \
	if [ -n "$$image_pid" ]; then wait $$image_pid && tail -n 1 .ci/image.log || { result=1; tail -n 30 .ci/image.log; }; fi; \
	./scripts/ci/ci.sh gate || exit $$?; \
	exit $$result

# What CI would do with the tree as it stands right now, without doing any of it.
ci-status:
	./scripts/ci/ci.sh gate $(CHECKS)

ci-shell:
	./scripts/ci/ci.sh shell

# Sign off, wait for this tree's image, and merge PR=<n> only while master is still its base.
land:
	@test -n "$(PR)" || { echo "usage: make land PR=<number>"; exit 1; }
	./scripts/land.sh $(PR)

ci-down:
	./scripts/ci/ci.sh down

# Also deletes the cached cabal store and dist-newstyle volumes — the next
# `make ci` will be a cold build.
ci-clean:
	./scripts/ci/ci.sh clean

ci-selftest:
	./scripts/ci/ci.sh selftest

# Build and push the production image for HEAD locally, so CI's build-image
# job can resolve the completed registry artifact. Requires a clean
# tree (the image must match the SHA it is tagged with) and `docker login ghcr.io`.
# Generate linux/amd64 locally through OrbStack/Rosetta; missing or remote
# builders are rejected. Set DOCKER_CONTEXT and MONOSCOPE_BUILDER explicitly.
deploy-image:
	./scripts/ci/ci.sh image $(SHA)

# Builds the image for master's head, and only that one, so deploys never wait on a missing
# image; a newer head cancels an older build. Leave it running in a pane (tmux-image-follow).
image-follow:
	DOCKER_CONTEXT=$${DOCKER_CONTEXT:-orbstack} MONOSCOPE_BUILDER=$${MONOSCOPE_BUILDER:-monoscope-local-amd64} scripts/ci/image-follow.sh

# Keep image-follow running permanently under launchd (survives reboots and closed panes).
image-follow-install:
	./scripts/ci/ci.sh image-follow-install

image-follow-uninstall:
	./scripts/ci/ci.sh image-follow-uninstall

tmux-image-follow:
	$(call tmux_pane,image-follow,make image-follow)

# Deploy an already merged master locally: checks → image → CapRover. CI then has
# nothing left to do but confirm it, because every check is attested and the
# image and the deploy are already done.
#
#   make ship                    # everything
#   make ship CHECKS="build doctests unit-tests cli-tests"
ship: fmt-check
	./scripts/ci/ci.sh ship $(CHECKS)

# Deploy the current master image; rollback requires an explicit target.
deploy-app:
	./scripts/ci/ci.sh deploy $(SHA)

rollback-app:
	./scripts/ci/ci.sh deploy-rollback $(SHA)

deploy-status:
	./scripts/ci/ci.sh deploy-status

deploy-worker:
	./scripts/ci/ci.sh deploy-worker

# Restart the proof worker (e.g. after editing /etc/monoscope/impact-worker.env) once no review is
# running, the way worker-follow does; a bare `systemctl restart` kills the reviews in flight.
worker-restart:
	./scripts/ci/ci.sh worker-restart

# Install the worker host's timer that follows every production deploy (CI's included) onto the
# proof worker, restarting it only when the worker's inputs changed. Once per host.
worker-follow-install:
	./scripts/ci/ci.sh worker-follow-install

# Converge broker-side config (retention, segment roll) for topics monoscope owns.
kafka-topics:
	./scripts/kafka-topics.sh

# One-time local OrbStack builder setup; BUILD_HOST/SSH builders are rejected.
#   DOCKER_CONTEXT=orbstack MONOSCOPE_BUILDER=monoscope-local-amd64 make builder-setup
builder-setup:
	./scripts/ci/ci.sh builder setup

builder-status:
	./scripts/ci/ci.sh builder status

# Build TimeFusion for THIS machine's architecture. The published image is amd64
# only and segfaults under emulation on Apple Silicon, which is the single reason
# `integration-tests` could not run locally. Once built, `make ci`/`make ship`
# find it on their own. TF_REPO points at your timefusion checkout.
#
# Built from a REF, piped through `git archive`, never from the checkout's
# working tree: that tree routinely holds someone's half-finished work, and an
# image built from it produces integration failures that look like your bug and
# are not. origin/master is what publishes the amd64 image CI uses, so it is the
# ref that makes a local result mean the same thing as a CI result.
TF_REPO ?= ../timefusion
TF_REF ?= origin/master
# TimeFusion's Dockerfile optimizes production's amd64 build for x86-64-v3.
# That CPU is invalid for an arm64 target (and makes `ring` compile without
# NEON), so use the portable Graviton/Neoverse baseline for native Apple
# Silicon integration images.  Callers can still override this for a known
# deployment target.
HOST_ARCH := $(shell test "$$(sysctl -n hw.optional.arm64 2>/dev/null || echo 0)" = 1 && echo arm64 || uname -m)
TF_TARGET_CPU ?= $(shell test "$(HOST_ARCH)" = arm64 && echo neoverse-n1 || echo x86-64-v3)
tf-image:
	git -C $(TF_REPO) fetch -q origin
	@echo "building timefusion:local-$(HOST_ARCH) ($(TF_TARGET_CPU)) from $(TF_REF) ($$(git -C $(TF_REPO) rev-parse --short $(TF_REF)))"
	git -C $(TF_REPO) archive --format=tar $(TF_REF) \
		| docker build --platform linux/$(shell echo $(HOST_ARCH) | sed 's/x86_64/amd64/') \
			--build-arg TARGET_CPU=$(TF_TARGET_CPU) \
			--label org.opencontainers.image.revision=$$(git -C $(TF_REPO) rev-parse $(TF_REF)) \
			-t timefusion:local-$(HOST_ARCH) -

builder-rm:
	./scripts/ci/ci.sh builder rm

.PHONY: ci ci-signoff ci-status ci-shell land ci-down ci-clean ci-selftest deploy-image image-follow image-follow-install image-follow-uninstall tmux-image-follow ship kafka-topics deploy-app rollback-app deploy-status deploy-worker worker-restart worker-follow-install builder-setup builder-status builder-rm tf-image

.PHONY: all test fmt fmt-check hpack-check lint fix-lint live-reload kill-live-reload live-reload-cli live-reload-doctests live-test-dev tmux-live-test-dev build-chart-cli build-chart-cli-linux tmux-live-reload tmux-live-reload-cli tmux-pin-here tmux-unpin tmux-web-components-watch tmux-minio-local kill-web-components-watch web-components-watch e2e-install test-e2e test-e2e-real test-e2e-ui gen-proto sync-otel-proto update-otel-proto minio-local timefusion-start timefusion-stop test-integration-tf
