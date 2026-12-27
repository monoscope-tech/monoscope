#!/usr/bin/env bash
# Portable CI runner + attestation cache.
#
# One definition of "CI" (ci/checks.tsv) that both GitHub Actions and a developer
# laptop execute. A successful run publishes an ATTESTATION — a git ref naming the
# check, a content fingerprint of everything the check depends on, the platform,
# and the capabilities the environment actually had. The gate in the workflow
# looks those refs up and skips any check already proven for the exact tree it is
# about to test, whoever proved it.
#
#   scripts/ci/ci.sh fingerprint [check...]   print check -> fingerprint
#   scripts/ci/ci.sh caps                     capabilities this environment provides
#   scripts/ci/ci.sh gate [check...]          decide skip/run per check (writes $GITHUB_OUTPUT)
#   scripts/ci/ci.sh run [check...]           run checks here, attest each success
#   scripts/ci/ci.sh attest <check>           publish an attestation by hand
#   scripts/ci/ci.sh local [check...]         run the whole thing in CI's own containers
#   scripts/ci/ci.sh shell                    a shell inside the local CI container
#   scripts/ci/ci.sh down                     stop the local CI containers (keeps build caches)
#   scripts/ci/ci.sh clean                    …and delete the cached build volumes
#   scripts/ci/ci.sh image [sha]              build+push the deploy image for a commit (linux/amd64)
#   scripts/ci/ci.sh image-who <sha>          who built the deploy image for a commit
#   scripts/ci/ci.sh gc [days]                delete attestations older than N days (default 30)
#   scripts/ci/ci.sh selftest                 exercise this script's own logic
#
# Bash 3.2 compatible (macOS ships it): no associative arrays, no mapfile.
set -euo pipefail

NS=refs/ci-attest/v1
# CI_ROOT because `ci.sh local` runs this script from a COPY at /tmp (so that editing it
# mid-run is safe). Deriving the root from the script's own path then resolves to `/`, and
# every check dies with "unknown check" before doing any work.
ROOT=${CI_ROOT:-$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)}
REMOTE=${CI_ATTEST_REMOTE:-origin}
# Bump to invalidate every attestation at once (e.g. after fixing a fingerprint bug).
EPOCH=1
# Capabilities this environment provides; set once per run by cmd_run, inherited by `body`
# (resetting it here unset TIMEFUSION_PG_TEST_URL for every integration run).
CAPS=${CAPS:-}

cd "$ROOT"

# Container CI jobs run as root over a checkout owned by another uid, and git then
# refuses every command in it with "detected dubious ownership" (exit 128). Only
# touches the global config when git is already unusable here, which is the same
# thing anyone would have to do by hand.
git rev-parse --git-dir >/dev/null 2>&1 || git config --global --add safe.directory "$ROOT"

die() { echo "ci: $*" >&2; exit 1; }
note() { echo "── $*" >&2; }

sha256() { if command -v sha256sum >/dev/null 2>&1; then sha256sum | cut -d' ' -f1; else shasum -a 256 | cut -d' ' -f1; fi; }

# ---------------------------------------------------------------- path sets

# Everything the Haskell build and its test suites read. Deliberately wide: the
# frontend bundles are in here because BodyWrapper TH-splices their content hash
# into rendered pages, so a bundle change is a Haskell-visible change. The three
# static/ dirs are TH-embedded outright — dashboard templates by DashboardTemplates,
# translations by Web.I18n, icon sprites by Utils — so editing one recompiles.
# monoscope.cabal is NOT an input: repo-lint holds it to package.yaml + hpack-includes (both listed),
# and a differing hpack version rewrites its header.
PATHSET_hs='app src shared cli test config proto static/migrations static/public/dashboards static/i18n static/public/assets/svgs/fa-sprites package.yaml cabal.project cabal.project.freeze hpack-includes shared/monoscope-shared.cabal cli/monoscope-cli.cabal'
PATHSET_fe='web-components/src web-components/test web-components/package.json web-components/package-lock.json web-components/vite.config.mjs web-components/tsconfig.json web-components/vitest.config.ts web-components/index.html package.json package-lock.json config/tailwind.config.js static/public/assets/css/tailwind.css'
# What the frontend checks read outside web-components: the hyperscript guard parses every
# [__|…|] and interpolated attributes in src/, tailwind scans src/**/*.hs, two specs load the vendored htmx builds.
# Without these a Haskell-only change reuses a stale pass and those guards never run.
PATHSET_uisrc='src static/public/assets/deps static/public/assets/js/thirdparty'
# The CLI package links only monoscope-shared, so its tests cannot observe src/.
PATHSET_cli='cli shared cabal.project cabal.project.freeze'
# Prepended to every check: changing what a check DOES, or the environment it
# runs in, must invalidate it. Named precisely rather than as `.github/workflows`
# — an edit to the Claude review or CLI release workflow says nothing about the
# test suite, and invalidating a 40-minute suite over it would train people to
# distrust the cache.
PATHSET_meta='Makefile Dockerfile.haskell Dockerfile.deps ci/checks.tsv ci/compose.yml scripts/ci .github/workflows/pullrequest.yml .github/workflows/haskell.yml .github/workflows/deps-image.yml .github/workflows/production-image.yml .github/workflows/verified-deps.yml'

pathset() { eval "printf '%s' \"\${PATHSET_$1:-}\""; }

expand_inputs() {
  local out='' tok
  for tok in $1; do
    case "$tok" in
      @*) out="$out $(pathset "${tok#@}")" ;;
      *) out="$out $tok" ;;
    esac
  done
  printf '%s' "$out"
}

# ---------------------------------------------------------------- checks file

checks_all() { grep -v '^#' ci/checks.tsv | grep -v '^[[:space:]]*$' | cut -f1; }

check_field() { # <name> <1-based field>
  local line
  line=$(grep -v '^#' ci/checks.tsv | awk -F'\t' -v n="$1" '$1==n' | head -1)
  [ -n "$line" ] || die "unknown check '$1' (have: $(checks_all | tr '\n' ' '))"
  printf '%s' "$line" | cut -f"$2"
}

check_requires() { check_field "$1" 2; }
check_inputs() { check_field "$1" 3; }

# ---------------------------------------------------------------- fingerprint

# A tree object for the WORKING tree (tracked edits + new non-ignored files), not
# for HEAD. So a fingerprint taken on a dirty checkout still matches the commit
# that later records exactly that content — you can attest before you commit.
WORKTREE_TREE=''
worktree_tree() {
  if [ -z "$WORKTREE_TREE" ]; then
    local idx
    idx=$(mktemp -t ci-index.XXXXXX)
    GIT_INDEX_FILE=$idx git read-tree HEAD
    GIT_INDEX_FILE=$idx git add -A .
    WORKTREE_TREE=$(GIT_INDEX_FILE=$idx git write-tree)
    rm -f "$idx"
  fi
  printf '%s' "$WORKTREE_TREE"
}

# Fingerprints are PINNED once per run. Steps mutate the tree as they go — hpack
# rewrites monoscope.cabal, `npm ci` can touch a lockfile, the lint job refactors
# src/ in place — and recomputing afterwards would attest a fingerprint the gate
# never looked up, so nothing would ever be reused.
pin_fingerprints() { # <check...>
  local c destination=${CI_FINGERPRINTS_PATH:-.ci/fingerprints.tsv}
  mkdir -p "$(dirname "$destination")"
  : > "$destination"
  for c in "$@"; do printf '%s\t%s\n' "$c" "$(fingerprint "$c")" >> "$destination"; done
  export CI_FINGERPRINTS="$destination"
}

fingerprint() { # <check>
  local paths tree pinned
  if [ -n "${CI_FINGERPRINTS:-}" ] && [ -f "${CI_FINGERPRINTS}" ]; then
    pinned=$(awk -F'\t' -v n="$1" '$1==n{print $2}' "$CI_FINGERPRINTS")
    [ -n "$pinned" ] && { printf '%s' "$pinned"; return 0; }
  fi
  tree=$(worktree_tree)
  paths=$(expand_inputs "$PATHSET_meta $(check_inputs "$1")")
  # ls-tree lists blob SHAs, so this hashes content without reading a single file.
  # Missing pathspecs are silently empty, which is what we want for optional files.
  { printf 'monoscope-ci\t%s\t%s\t%s\n' "$EPOCH" "$1" "$(check_requires "$1")"
    # shellcheck disable=SC2086
    git ls-tree -r --full-tree "$tree" -- $paths | sort
  } | sha256
}

# A concurrent edit or a tool rewriting an input makes the pinned result unprovable.
inputs_unchanged() {
  [ "$(fingerprint "$1")" = "$(unset CI_FINGERPRINTS; WORKTREE_TREE=''; fingerprint "$1")" ]
}

# ---------------------------------------------------------------- capabilities

probe_tcp() { # host port
  (exec 3<>"/dev/tcp/$1/$2") 2>/dev/null && exec 3<&- 2>/dev/null || return 1
}

# Split a postgres URL into host/port for probing without needing psql.
url_hostport() { # url -> "host port"
  local rest=${1#*://}
  rest=${rest#*@}
  rest=${rest%%/*}
  case "$rest" in *:*) printf '%s %s' "${rest%%:*}" "${rest##*:}" ;;
                  *) printf '%s 5432' "$rest" ;; esac
}

detect_caps() {
  local caps=''
  command -v cabal >/dev/null 2>&1 && caps="$caps ghc"
  command -v node >/dev/null 2>&1 && caps="$caps node"
  command -v make >/dev/null 2>&1 && caps="$caps make"
  command -v lsof >/dev/null 2>&1 && caps="$caps lsof"
  command -v ps >/dev/null 2>&1 && caps="$caps ps"
  command -v bun >/dev/null 2>&1 && caps="$caps bun"
  command -v python3 >/dev/null 2>&1 && caps="$caps python3"
  command -v psql >/dev/null 2>&1 && command -v createdb >/dev/null 2>&1 && command -v dropdb >/dev/null 2>&1 && caps="$caps pg-cli"
  command -v docker >/dev/null 2>&1 && docker info >/dev/null 2>&1 && docker buildx version >/dev/null 2>&1 && caps="$caps docker"
  command -v hlint >/dev/null 2>&1 && caps="$caps hlint"
  command -v actionlint >/dev/null 2>&1 && caps="$caps actionlint"
  command -v hpack >/dev/null 2>&1 && caps="$caps hpack"
  probe_tcp "${DB_HOST:-localhost}" "${DB_PORT:-5432}" && caps="$caps pg"
  # shellcheck disable=SC2086
  [ -n "${MINIO_ENDPOINT:-}" ] && probe_tcp $(url_hostport "$MINIO_ENDPOINT") && caps="$caps minio"
  # tf-real is claimed only for a reachable TimeFusion. The suite's
  # Postgres-as-TF fallback is a different thing and must not earn the capability.
  # shellcheck disable=SC2086
  [ -n "${TIMEFUSION_PG_TEST_URL:-}" ] && probe_tcp $(url_hostport "$TIMEFUSION_PG_TEST_URL") && caps="$caps tf-real"
  printf '%s' "$(echo "$caps" | tr ' ' '\n' | grep -v '^$' | sort -u | tr '\n' ' ' | sed 's/ $//')"
}

# provides ⊇ requires
caps_satisfy() { # "<provides>" "<requires>"
  local r
  for r in $2; do
    case " $1 " in *" $r "*) ;; *) return 1 ;; esac
  done
  return 0
}

platform_tag() { printf '%s-%s' "$(uname -s | tr '[:upper:]' '[:lower:]')" "$(uname -m | sed 's/arm64/aarch64/;s/x86_64/amd64/')"; }

# ---------------------------------------------------------------- attestations

# refs/ci-attest/v1/<check>/<fingerprint>/<platform>/<caps.joined>/<yyyymmdd>
# Everything the gate needs is in the ref NAME, so deciding costs one ls-remote
# and zero object fetches.
attest_ref() { # <check> <fingerprint> <caps> [platform]
  printf '%s/%s/%s/%s/%s/%s' "$NS" "$1" "$2" "${4:-$(platform_tag)}" "$(echo "$3" | tr ' ' '.')" "$(date -u +%Y%m%d)"
}

REMOTE_REFS_CACHE=''
remote_refs() {
  if [ -z "$REMOTE_REFS_CACHE" ]; then
    REMOTE_REFS_CACHE=$(mktemp -t ci-refs.XXXXXX)
    trap 'rm -f "$REMOTE_REFS_CACHE"' EXIT
    if [ "${CI_ATTEST_DISABLED:-}" = "true" ]; then
      note "CI_ATTEST_DISABLED=true — ignoring all attestations"
    elif [ -n "${CI_REMOTE_REFS_FILE:-}" ]; then
      cp "$CI_REMOTE_REFS_FILE" "$REMOTE_REFS_CACHE"
    else
      git ls-remote "$REMOTE" "$NS/*" 2>/dev/null | cut -f2 > "$REMOTE_REFS_CACHE" || true
    fi
  fi
  cat "$REMOTE_REFS_CACHE"
}

# Echo the matching ref if this check is already proven for this fingerprint by
# an environment good enough for it, else nothing.
find_attestation() { # <check>
  local fp req ref caps
  fp=$(fingerprint "$1")
  req=$(check_requires "$1")
  for ref in $(remote_refs | grep "^$NS/$1/$fp/" || true); do
    caps=$(printf '%s' "$ref" | cut -d/ -f7 | tr '.' ' ')
    if caps_satisfy "$caps" "$req"; then printf '%s' "$ref"; return 0; fi
  done
  return 1
}

record_result() { # <check> — attest now, or stage for a caller that has push access
  local fp caps
  fp=$(fingerprint "$1")
  caps=${CAPS:-$(detect_caps)}
  if [ -n "${CI_ATTEST_OUT:-}" ]; then
    mkdir -p "$(dirname "$CI_ATTEST_OUT")"
    printf '%s\t%s\t%s\t%s\n' "$1" "$fp" "$caps" "$(platform_tag)" >> "$CI_ATTEST_OUT"
    note "recorded $1 for publishing"
  else
    publish_attestation "$1" "$fp" "$caps" "$(platform_tag)"
  fi
}

# Publish the results staged by a run that could not push (the local CI container
# has no credentials — origin is ssh and the image has no keys).
cmd_publish() { # [file]
  local f c fp caps plat spec
  local -a refspecs=()
  f=${1:-${CI_ATTEST_OUT:-.ci/attest.tsv}}
  [ -s "$f" ] || { note "nothing to publish ($f)"; return 0; }
  while IFS=$'\t' read -r c fp caps plat; do
    if [ -n "$c" ]; then
      if spec=$(attestation_refspec "$c" "$fp" "$caps" "$plat"); then
        if remote_refs | grep -Fx "${spec#*:}" >/dev/null; then
          note "already attested ${spec#*:}"
        else
          refspecs+=("$spec")
        fi
      else
        note "could not prepare attestation for $c — result is still valid, just not cached"
      fi
    fi
  done < "$f"
  rm -f "$f"
  [ "${#refspecs[@]}" -gt 0 ] || return 0
  if git push -q "$REMOTE" "${refspecs[@]}" 2>/dev/null; then
    for spec in "${refspecs[@]}"; do note "attested ${spec#*:}"; done
  else
    note "could not publish attestations (no push access to $REMOTE?) — results are still valid, just not cached"
  fi
}

attestation_refspec() { # <check> [fingerprint] [caps] [platform]
  local fp caps plat ref tree commit runner_id
  fp=${2:-$(fingerprint "$1")}
  caps=${3:-$(detect_caps)}
  plat=${4:-$(platform_tag)}
  ref=$(attest_ref "$1" "$fp" "$caps" "$plat")
  # Who proved it, so a ref traces back to a run or a machine. NOT
  # ${X:+a$X}${X:-b} — the :- arm yields $X itself when set, which emitted the
  # run id twice and made the link unusable.
  if [ -n "${GITHUB_RUN_ID:-}" ]; then runner_id="github-run-$GITHUB_RUN_ID"; else runner_id="$(whoami)@$(hostname)"; fi
  tree=$(git mktree </dev/null)
  commit=$(GIT_AUTHOR_NAME=${GIT_AUTHOR_NAME:-ci-attest} GIT_AUTHOR_EMAIL=${GIT_AUTHOR_EMAIL:-ci@monoscope.tech} \
           GIT_COMMITTER_NAME=${GIT_COMMITTER_NAME:-ci-attest} GIT_COMMITTER_EMAIL=${GIT_COMMITTER_EMAIL:-ci@monoscope.tech} \
           git commit-tree "$tree" -m "check=$1
fingerprint=$fp
caps=$caps
platform=$plat
commit=$(git rev-parse HEAD)
runner=$runner_id")
  printf '%s:%s' "$commit" "$ref"
}

publish_attestation() { # <check> [fingerprint] [caps] [platform]
  local f
  f=$(mktemp -t ci-attest.XXXXXX)
  printf '%s\t%s\t%s\t%s\n' "$1" "${2:-$(fingerprint "$1")}" "${3:-$(detect_caps)}" "${4:-$(platform_tag)}" > "$f"
  cmd_publish "$f"
}

# ---------------------------------------------------------------- check bodies

# ONE options string for every cabal invocation. cabal's build plan hash includes
# these, so `build` and the test checks disagreeing means each test step recompiles
# all ~184 modules that `build` just compiled. That is most of the waste in this
# job, and it is also a memory cliff: without -A64m GHC uses its default
# allocation area, and on a 4-vCPU runner the recompile OOMs and dies with no
# error at all — the failure mode that blocked the deploy of b052d6cf4.
#
# CABAL_OPTS stays ONE argument and must keep its quotes at every call site: the
# RTS words after -O0 are part of the --ghc-options value, and splitting them hands
# cabal `+RTS` as a target.
CI_CORES=$(nproc 2>/dev/null || sysctl -n hw.ncpu 2>/dev/null || echo 4)
CABAL_OPTS="--ghc-options=-O0 -j$CI_CORES +RTS -A64m -n2m -RTS"

# Flags, which cabal wants as their own argv entries — hence a second variable
# rather than more words in CABAL_OPTS (`-f` would swallow the whole string).
# Like the options above this is part of the plan hash, so it goes on EVERY cabal
# invocation or the steps invalidate each other.
#
# `build-type: Custom` makes `cabal test <suite>` build EVERY suite in the
# package, so keep test-dev off explicitly. Otherwise doctests also build src/
# plus every integration spec, 210 modules — before running one doctest.
# (Verified: a minimal Custom package builds its 'slow' suite when asked only for
# 'fast'; adding the flag stops it.)
CABAL_FLAGS='-f-devtest'

# npm can trip over its own download cache (EEXIST on rename) or the network; once more finds the cache filled.
npm_ci() { npm ci "$@" || { echo "── npm ci failed; trying once more" >&2; npm ci "$@"; }; }

npm_ci_if_stale() { # <dir> <npm-ci-args...>
  local dir=$1; shift
  if [ "${CI_ROOT:-}" = /build ] && [ -f "$dir/package-lock.json" ]; then
    local sha stamp="$dir/node_modules/.monoscope-lock-sha"
    sha=$(sha256 < "$dir/package-lock.json")
    if [ -d "$dir/node_modules" ] && [ "$(cat "$stamp" 2>/dev/null || true)" = "$sha" ]; then
      return 0
    fi
    (cd "$dir" && npm_ci "$@") && printf '%s\n' "$sha" > "$stamp"
  else
    (cd "$dir" && npm_ci "$@")
  fi
}

prepare_browser() {
  [ "${CI_BROWSER_PREPARED:-}" != true ] || return 0
  npm_ci_if_stale e2e --prefer-offline --no-audit
  # The deps image installs browsers under root's HOME, but GitHub's container runs with
  # HOME=/github/home, where Playwright looked and found none. Pin the path; install then
  # downloads only a version the image lacks.
  if [ -z "${PLAYWRIGHT_BROWSERS_PATH:-}" ] && [ -d /root/.cache/ms-playwright ]; then export PLAYWRIGHT_BROWSERS_PATH=/root/.cache/ms-playwright; fi
  (cd e2e && \
    { [ -e /usr/local/share/monoscope-playwright-deps ] || npx playwright install-deps chromium; } && \
    npx playwright install chromium)
  export CI_BROWSER_PREPARED=true
}

prepare_web_deps() {
  [ "${CI_WEB_DEPS_PREPARED:-}" != true ] || return 0
  npm_ci_if_stale web-components --prefer-offline --no-audit
  export CI_WEB_DEPS_PREPARED=true
}

prepare_frontend() {
  [ "${CI_FRONTEND_PREPARED:-}" != true ] || return 0
  run_body frontend
  export CI_FRONTEND_PREPARED=true
}

release_tests() { node --test scripts/ci/release-test.mjs scripts/disk-guard/disk-guard.test.mjs scripts/kill-live-reload-test.mjs scripts/reap-ghci-test.mjs; }

run_body() { # <check>
  # Prune stale Proto.* generated files left in shared dist-newstyle from before the monoscope-proto
  # split. Every cabal-using check needs it, not just build: an attested build is skipped, and
  # weeder/e2e then failed on the restored cache with missing-home-modules.
  [ ! -d dist-newstyle ] || find dist-newstyle -path '*/monoscope-0.1.0.0/*/Proto' -type d -exec rm -rf {} + 2>/dev/null || true
  case "$1" in
    frontend)
      mkdir -p static/public/assets/css static/public/assets/web-components/dist/js static/public/assets/web-components/dist/css
      npm_ci_if_stale . --prefer-offline --no-audit
      npx tailwindcss -i ./static/public/assets/css/tailwind.css -o ./static/public/assets/css/tailwind.min.css --minify
      prepare_web_deps
      (cd web-components && NODE_ENV=production npx vite build --mode production --sourcemap false)
      ;;
    build)
      cabal build all unit-tests monoscope-cli:cli-tests integration-tests doctests -j $CABAL_FLAGS "$CABAL_OPTS"
      ;;
    # doctest shells out to GHC with `-package` for each local library.  A fresh
    # runner can legitimately reuse the separate build attestation, but then
    # those libraries are absent from its package database.  Build them here so
    # this check remains independently reproducible when build is skipped.
    doctests)
      if [ -n "${CI_DOCTESTS_BIN:-}" ]; then "$CI_DOCTESTS_BIN"; else
        cabal build monoscope:lib:monoscope monoscope-shared:lib:monoscope-shared monoscope-cli:lib:monoscope-cli monoscope-proto:lib:monoscope-proto -j $CABAL_FLAGS "$CABAL_OPTS"
        cabal test doctests -j $CABAL_FLAGS "$CABAL_OPTS" --test-show-details=direct
      fi
      ;;
    unit-tests) if [ -n "${CI_UNIT_BIN:-}" ]; then "$CI_UNIT_BIN"; else cabal test unit-tests -j $CABAL_FLAGS "$CABAL_OPTS" --test-show-details=direct; fi ;;
    cli-tests)  if [ -n "${CI_CLI_BIN:-}" ]; then "$CI_CLI_BIN"; else cabal test monoscope-cli:cli-tests -j $CABAL_FLAGS "$CABAL_OPTS" --test-show-details=direct; fi ;;
    weeder)
      # dist-newstyle is shared with other branches' checkouts, so it can hold .hie files for
      # modules this tree lacks (reported dead) and lack them for modules it has (GHC can
      # recompile a module without rewriting its .hie, hiding every reference it makes).
      cabal build integration-tests unit-tests -j $CABAL_FLAGS "$CABAL_OPTS"
      # Only this compiler's output: weeder refuses .hie files another GHC version left behind.
      local dist; dist=$(echo dist-newstyle/build/*/"ghc-$(ghc --numeric-version)")
      rebuilt=$(python3 -c '
import os, re, subprocess, sys
srcs = {re.sub(r"\.hs$", "", re.sub(r"^(src|shared/src|cli/exe|cli/test|cli|test/[a-z]+|app)/", "", p))
        for p in subprocess.check_output(["git", "ls-files", "*.hs"], text=True).splitlines()}
missing = 0
for root, _, files in os.walk(sys.argv[1]):
    for fn in files:
        if not fn.endswith(".o"): continue
        o = os.path.join(root, fn)
        idx = o.find("-tmp/")
        b = o[:idx + 4] if idx != -1 else (o[:o.rfind("/build/")] + "/build" if "/build/" in o else None)
        if not b: continue
        m = o[len(b) + 1:-2]
        hie_dir = os.path.join(b, "extra-compilation-artifacts", "hie")
        if os.path.isdir(hie_dir) and not os.path.exists(os.path.join(hie_dir, m + ".hie")) and m in srcs:
            cache_stamp = os.path.join(b.split("/build")[0], "cache", "build")
            for p in [cache_stamp, *(os.path.join(b, m + ext) for ext in (".o", ".hi", ".dyn_o", ".dyn_hi"))]:
                if os.path.exists(p): os.remove(p)
            missing += 1
print(missing)
' "$dist")
      [ "$rebuilt" -eq 0 ] || cabal build integration-tests unit-tests -j $CABAL_FLAGS "$CABAL_OPTS"
      command -v weeder >/dev/null 2>&1 || cabal install weeder --install-method=copy --installdir=/usr/local/bin --overwrite-policy=always
      python3 -c '
import os, re, subprocess, sys
srcs = {re.sub(r"\.hs$", "", re.sub(r"^(src|shared/src|cli/exe|cli/test|cli|test/[a-z]+|app)/", "", p))
        for p in subprocess.check_output(["git", "ls-files", "*.hs"], text=True).splitlines()}
for root, _, files in os.walk(sys.argv[1]):
    for fn in files:
        if not fn.endswith(".hie"): continue
        f = os.path.join(root, fn)
        m = f[:-4]
        for sep in ("/build/", "/hie/", "-tmp/"):
            if sep in m: m = m.split(sep)[-1]
        if m not in srcs: os.remove(f)
' "$dist"
      weeder --config weeder.toml --hie-directory "$dist"
      ;;
    release-tests) release_tests ;;
    hlint)   hlint -j src/ shared/src cli ;;
    repo-lint) actionlint -shellcheck= -pyflakes= && make -s hpack-check && bash -n scripts/disk-guard/*.sh && { ! command -v shellcheck >/dev/null || shellcheck scripts/disk-guard/*.sh; } ;;
    ui-tests) prepare_web_deps; (cd web-components && npm test) ;;
    # Drives the real server in a real browser. scripts/e2e.sh starts that server itself on
    # 8081 against a throwaway database, so this only has to supply the binary and chromium.
    e2e)
      # Also prepare assets for standalone `body e2e`, which bypasses cmd_run.
      prepare_frontend
      # cabal judges freshness by content, so the binary it just called up to date is current even
      # though a fresh checkout leaves every source newer by mtime, which e2e.sh's guard (meant for
      # local runs) refused, failing a deploy whose build was attested.
      local bin=${E2E_SERVER_BIN:-}
      # Same flags as the build, last line only: see the build check's list-bin calls.
      [ -n "$bin" ] || { cabal build monoscope-server -j $CABAL_FLAGS "$CABAL_OPTS" && bin=$(cabal list-bin monoscope-server $CABAL_FLAGS | tail -n 1); }
      prepare_browser
      E2E_SERVER_BIN=$bin scripts/e2e.sh
      ;;
    # Provisioned SDK guests run through the Haskell suite; its inputs include the worker.
    integration-tests)
      test -x scripts/package-cli.sh
      PGHOST=${DB_HOST:-localhost} PGPORT=${DB_PORT:-5432} PGUSER=postgres PGPASSWORD=postgres PGDATABASE=postgres PYTHONDONTWRITEBYTECODE=1 python3 scripts/baseline-agent-migrations-test.py
      run_integration
      ;;
    *) die "no body for check '$1'" ;;
  esac
}

# Shard N reads its own TimeFusion (timefusionN) where the stack runs one, else the shared one.
shard_tf_url() { # "<shard>"
  local own=${TIMEFUSION_PG_TEST_URL/@timefusion:/@timefusion$1:}
  # shellcheck disable=SC2046
  if [ "$1" -gt 0 ] && probe_tcp $(url_hostport "$own"); then echo "$own"; else echo "$TIMEFUSION_PG_TEST_URL"; fi
}

# Process-sharded: N copies of the binary, each its own RTS running a disjoint
# shard sequentially. In-process hspec `parallel` deadlocks on the per-test
# resource-pool lifecycle (see test/integration/Main.hs). Keep shards * ~9 conns
# under the server's max_connections.
run_integration() {
  local shards bin i crash_so shard_rc=0
  local -a shard_pids=()
  shards=${CI_SHARDS:-4}
  # Without a reachable TimeFusion the URL must go, or every example dies dialling
  # a dead host instead of taking TestUtils' Postgres-as-TimeFusion fallback. Only
  # reached under CI_ALLOW_DEGRADED — cmd_run refuses this check otherwise.
  case " ${CAPS:-} " in *" tf-real "*) ;; *) unset TIMEFUSION_PG_TEST_URL ;; esac
  export USE_EXTERNAL_DB=true LOG_LEVEL=${LOG_LEVEL:-warn} HOST_URL=http://localhost:8080/
  cabal build monoscope-cli:exe:monoscope -j $CABAL_FLAGS "$CABAL_OPTS"
  MONOSCOPE_BIN=$(scripts/cli-bin.sh $CABAL_FLAGS "$CABAL_OPTS")
  export MONOSCOPE_BIN
  [ -x "$MONOSCOPE_BIN" ] || die "CLI binary was not built at $MONOSCOPE_BIN"
  # Baked into monoscope-deps; this only covers an older deps image, and must not hang on a stalled mirror.
  if ! command -v ffmpeg >/dev/null || ! command -v dot >/dev/null; then
    timeout 600 sh -c 'apt-get -o Acquire::Retries=3 -o Acquire::http::Timeout=30 update && apt-get -o Acquire::Retries=3 -o Acquire::http::Timeout=30 install -y --no-install-recommends ffmpeg graphviz' \
      || die "could not install ffmpeg/graphviz (stalled package mirror?)"
  fi
  npm_ci_if_stale impact-review-worker --ignore-scripts --no-audit
  (cd impact-review-worker && npm test)
  prepare_web_deps
  prepare_browser
  # The proof kit runs in review guests; its suite drives a real Chromium at the kit's own Playwright version.
  npm_ci_if_stale impact-review-worker/proof-kit --no-audit
  (cd impact-review-worker/proof-kit && npx playwright install chromium && npm test)
  # The checkout is bind-mounted from the host: building to ./chart-cli here would
  # replace the developer's native binary with a Linux one and break their PNG tests.
  export CHART_CLI_PATH=/tmp/ci-chart-cli
  make assets
  [ -x "$CHART_CLI_PATH" ] || die "No chart renderer at $CHART_CLI_PATH"
  [ -n "${CI_INTEGRATION_BIN:-}" ] || cabal build integration-tests -j $CABAL_FLAGS "$CABAL_OPTS"
  # Same flags as the build above: list-bin resolves against a plan, and a
  # different one points at a path the build never wrote.
  bin=${CI_INTEGRATION_BIN:-$(cabal list-bin integration-tests $CABAL_FLAGS | tail -n 1)}
  rm -f build-shard-*.log
  # Evidence for the rare abort at shutdown; a shard runs without it when it does not compile.
  crash_so=/tmp/crash-backtrace.so
  gcc -shared -fPIC -O1 -o "$crash_so" scripts/ci/crash-backtrace.c || crash_so=''
  for i in $(seq 0 $((shards - 1))); do
    ( rc=0 start=$(date +%s)
      [ -z "${TIMEFUSION_PG_TEST_URL:-}" ] || TIMEFUSION_PG_TEST_URL=$(shard_tf_url "$i")
      echo "shard $i: TimeFusion ${TIMEFUSION_PG_TEST_URL##*@}"
      SHARD_INDEX=$i SHARD_TOTAL=$shards timeout 40m env ${crash_so:+"LD_PRELOAD=$crash_so"} "$bin" +RTS -N1 -RTS --color > "build-shard-$i.log" 2>&1 || rc=$?
      # Static functions have no dynamic symbol, so name the binary's own frames from their addresses.
      [ "$rc" -le 128 ] || sed -n "s|^$bin.*\[\(0x[0-9a-f]*\)\]\$|\1|p" "build-shard-$i.log" | addr2line -apfe "$bin" >> "build-shard-$i.log" || true
      echo "[shard-time] $(( $(date +%s) - start ))s" >> "build-shard-$i.log"
      echo "[shard-exit] $rc" >> "build-shard-$i.log"
      exit "$rc" ) &
    shard_pids+=("$!")
  done
  for i in "${shard_pids[@]}"; do wait "$i" || shard_rc=1; done
  check_integration_shards "$shards" "$shard_rc"
}

check_integration_shards() {
  local shards=$1 shard_rc=$2 i green f rc
  echo "=== per-shard (wall-clock | result) — wide spreads ⇒ rebalance ==="
  for i in $(seq 0 $((shards - 1))); do
    printf "shard %s: %-6s | %s\n" "$i" "$(sed -n 's/.*\[shard-time\] //p' "build-shard-$i.log" | tail -1)" \
      "$(grep -hE 'examples?, [0-9]+ failures?' "build-shard-$i.log" | tail -1)"
  done
  green=$(grep -lE "examples?, 0 failures" build-shard-*.log | wc -l | tr -d ' ')
  # Require a clean summary and successful process exits. Test names and
  # application diagnostics are not verdicts.
  if [ "$shard_rc" -ne 0 ] || [ "$green" -ne "$shards" ]; then
    echo "SHARDED RUN FAILED ($green/$shards green):"
    for f in build-shard-*.log; do
      rc=$(sed -n 's/^\[shard-exit\] //p' "$f" | tail -1)
      # A shard can print a clean summary and still die on the way out (one segfaulted
      # at shutdown on 2026-10-29); skipping it on "0 failures" hid the only evidence.
      grep -qE "examples?, 0 failures" "$f" && [ "${rc:-0}" -eq 0 ] && continue
      echo "### $f (exit ${rc:-?}$( [ "${rc:-0}" -gt 128 ] && echo ", signal $(( rc - 128 ))"))"
      # The whole Failures section, not a fixed tail: hspec spends ~8 lines per
      # failure, so `tail -40` hides every failure after the first.
      sed -n '/^Failures:/,$p' "$f"
      grep -q '^Failures:' "$f" || tail -60 "$f"
    done
    return 1
  fi
  echo "ALL SHARDS GREEN"
}

# ---------------------------------------------------------------- subcommands

selected_checks() { if [ "$#" -gt 0 ]; then printf '%s\n' "$@"; else checks_all; fi; }

cmd_fingerprint() { local c; for c in $(selected_checks "$@"); do printf '%s\t%s\n' "$c" "$(fingerprint "$c")"; done; }

cmd_gate() {
  local c ref out skip_all=true summary
  out=${GITHUB_OUTPUT:-/dev/null}
  summary=${GITHUB_STEP_SUMMARY:-/dev/null}
  # shellcheck disable=SC2046
  pin_fingerprints $(selected_checks "$@")
  # Hand the pinned values to the jobs that will do the work, so they attest the
  # exact fingerprints this gate just looked up.
  { echo 'fingerprints<<CI_FP_EOF'; cat .ci/fingerprints.tsv; echo CI_FP_EOF; } >> "$out"
  echo "| check | decision | attestation |" >> "$summary"
  echo "|---|---|---|" >> "$summary"
  remote_refs >/dev/null # find_attestation runs in a subshell; seed its shared cache here.
  for c in $(selected_checks "$@"); do
    if ref=$(find_attestation "$c"); then
      echo "$(printf '%s' "skip_$c" | tr '-' '_')=true" >> "$out"
      printf 'skip  %-18s %s\n' "$c" "$ref"
      echo "| \`$c\` | ⏭ skipped | \`$ref\` |" >> "$summary"
    else
      echo "$(printf '%s' "skip_$c" | tr '-' '_')=false" >> "$out"
      printf 'run   %-18s (fingerprint %s)\n' "$c" "$(fingerprint "$c")"
      echo "| \`$c\` | ▶ running | none for \`$(fingerprint "$c")\` |" >> "$summary"
      skip_all=false
    fi
  done
  echo "skip_all=$skip_all" >> "$out"
}

# One run reports every failure; only these leave nothing for the rest to run against.
stops_sweep() { case "$1" in frontend|build) ;; *) return 1 ;; esac; }

# Background lanes live in $BG_DIR as <check>.{pid,log,result}.
start_background() { # <check>
  # npm ci removes node_modules: finish installs before any parallel consumer.
  case "$1" in
    integration-tests) prepare_web_deps; prepare_browser ;;
    e2e) prepare_browser ;;
  esac
  CI_ATTEST_OUT="$BG_DIR/$1.result" "$0" run "$1" > "$BG_DIR/$1.log" 2>&1 &
  echo $! > "$BG_DIR/$1.pid"
}
collect_background() { # <check>
  local status=0
  wait "$(cat "$BG_DIR/$1.pid")" || status=1
  [ "$status" -ne 0 ] || [ ! -s "$BG_DIR/$1.result" ] || cat "$BG_DIR/$1.result" >> "$CI_ATTEST_OUT"
  cat "$BG_DIR/$1.log"
  return "$status"
}

cmd_run() {
  local c req ref bin i rc=0 unrunnable='' degraded='' bg=''
  local checks
  BG_DIR=$(mktemp -d -t ci-bg.XXXXXX)
  checks=$(selected_checks "$@")
  CAPS=$(detect_caps)
  note "capabilities: ${CAPS:-none}"
  # shellcheck disable=SC2046
  [ -n "${CI_FINGERPRINTS:-}" ] || pin_fingerprints $checks
  [ "${CI_FORCE:-}" = "true" ] || remote_refs >/dev/null
  for c in $checks; do
    # Already running in a background lane; collected after the sweep, so the checks
    # listed after it (weeder, ui-tests) don't wait on it.
    case " $bg " in *" $c "*) continue ;; esac
    if [ "$c" = integration-tests ] && [ "${CI_LOCAL_ASYNC_SERVICES:-}" = true ]; then
      for i in $(seq 1 60); do
        CAPS=$(detect_caps)
        caps_satisfy "$CAPS" "$(check_requires integration-tests)" && break
        sleep 2
      done
    fi
    req=$(check_requires "$c")
    # A missing capability is never a silent pass — this run can say nothing about
    # that check. CI_ALLOW_DEGRADED still runs it for the feedback (e.g. the suite
    # against the Postgres-as-TimeFusion fallback) but refuses to attest it, so a
    # weaker environment can never satisfy CI on a stronger one's behalf. Either
    # way the rest of the sweep continues and the exit code stays honest.
    if ! caps_satisfy "$CAPS" "$req"; then
      if [ "${CI_ALLOW_DEGRADED:-}" != "true" ]; then
        note "CANNOT RUN $c here — needs [$req], have [$CAPS]"
        unrunnable="$unrunnable $c"; rc=1
        continue
      fi
      note "running $c DEGRADED — needs [$req], have [$CAPS]; result will not be attested"
      degraded="$degraded $c"
    elif [ "${CI_FORCE:-}" != "true" ] && ref=$(find_attestation "$c"); then
      note "$c already proven ($ref) — skipping (CI_FORCE=true to override)"
      continue
    fi
    # Attestations prove inputs, but do not materialize generated files in this checkout.
    # Prepare once before builds and parallel lanes so their assets and embedded hashes agree.
    case "$c" in
      build|doctests|unit-tests|integration-tests|weeder|e2e) prepare_frontend ;;
    esac
    # If build was skipped, still overlap the two suites when both need to run.
    if [ "$c" = integration-tests ] && [ -n "${CI_ATTEST_OUT:-}" ] \
       && case " $bg " in *" e2e "*) false ;; *) true ;; esac \
       && case " $(echo "$checks" | tr '\n' ' ') " in *" integration-tests "*" e2e "*) true ;; *) false ;; esac; then
      start_background e2e; bg="$bg e2e"
    fi
    note "running $c"
    local started=$SECONDS
    if CAPS="$CAPS" "$0" body "$c"; then
      note "passed $c in $((SECONDS - started))s"
      [ "$c" != frontend ] || export CI_FRONTEND_PREPARED=true
      if [ "$c" = build ] && [ -n "${CI_ATTEST_OUT:-}" ]; then
        # The path is the last line: cabal's first sync of a source-repository-package prints
        # git's "HEAD is now at …" to stdout ahead of it.
        CI_UNIT_BIN=$(cabal list-bin unit-tests $CABAL_FLAGS | tail -n 1)
        CI_CLI_BIN=$(cabal list-bin monoscope-cli:cli-tests $CABAL_FLAGS | tail -n 1)
        CI_INTEGRATION_BIN=$(cabal list-bin integration-tests $CABAL_FLAGS | tail -n 1)
        CI_DOCTESTS_BIN=$(cabal list-bin doctests $CABAL_FLAGS | tail -n 1)
        E2E_SERVER_BIN=$(cabal list-bin monoscope-server $CABAL_FLAGS | tail -n 1)
        export CI_UNIT_BIN CI_CLI_BIN CI_INTEGRATION_BIN CI_DOCTESTS_BIN E2E_SERVER_BIN
        for bin in "$CI_UNIT_BIN" "$CI_CLI_BIN" "$CI_INTEGRATION_BIN" "$CI_DOCTESTS_BIN" "$E2E_SERVER_BIN"; do
          [ -x "$bin" ] || die "build did not produce $bin"
        done
      fi
      if ! inputs_unchanged "$c"; then
        note "PASSED $c, but inputs changed during the run — NOT attested; rerun required"
        rc=1
        continue
      fi
      # A green check stays green even if we cannot record it. Publishing touches
      # the network and the object store; neither is part of what the check proved.
      case " $degraded " in *" $c "*) ;; *) [ "${CI_NO_ATTEST:-}" = "true" ] \
        || record_result "$c" || note "could not record $c — it still passed, just isn't cached" ;; esac
      # Build produced every binary; overlap the long suites. They run prebuilt
      # binaries, never cabal, so they can't race the foreground's cabal calls.
      if [ "$c" = build ] && [ -n "${CI_ATTEST_OUT:-}" ]; then
        for i in doctests integration-tests e2e; do
          case " $(echo "$checks" | tr '\n' ' ') " in *" $i "*) start_background "$i"; bg="$bg $i" ;; esac
        done
      fi
    else
      rc=1
      note "FAILED $c"
      ! stops_sweep "$c" || break
    fi
  done
  for c in $bg; do collect_background "$c" || rc=1; done
  [ -z "$unrunnable" ] || note "not run here (CI will still have to):$unrunnable"
  [ -z "$degraded" ] || note "run degraded, NOT attested (CI will still run these):$degraded"
  return $rc
}

cmd_attest() { [ "$#" -ge 1 ] || die "attest needs a check name"; publish_attestation "$1"; }

cmd_gc() {
  local days cutoff ref d deleted=0
  days=${1:-30}
  cutoff=$(date -u -d "-$days days" +%Y%m%d 2>/dev/null || date -u -v-"$days"d +%Y%m%d)
  # Batched: one push per 200 refs, not one per ref — a year's worth of daily runs
  # is thousands of refs and a round trip each would take longer than the CI it saves.
  local batch=''
  for ref in $(remote_refs); do
    d=${ref##*/}
    case "$d" in [0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9]) ;; *) continue ;; esac
    [ "$d" -lt "$cutoff" ] || continue
    batch="$batch :${ref}"
    deleted=$((deleted + 1))
    if [ "$((deleted % 200))" -eq 0 ]; then
      # shellcheck disable=SC2086
      git push -q "$REMOTE" $batch; batch=''
    fi
  done
  # shellcheck disable=SC2086
  [ -z "$batch" ] || git push -q "$REMOTE" $batch
  note "deleted $deleted attestation(s) older than $days days"
}

# ---------------------------------------------------------------- local docker

COMPOSE_FILE=ci/compose.yml
TF_SERVICES=(timefusion timefusion1 timefusion2 timefusion3)
COMPOSE_PROJECT="monoscope-ci-$(printf '%s' "$ROOT" | sha256 | cut -c1-12)"
# dist-newstyle is incremental against whichever tree last wrote it, so interleaved sessions on
# different branches undid each other's builds. A branch hashes to one of three dist volumes (the
# first is the original): its next sign-off starts warm, and disk stays bounded at three sets.
DIST_VOLUMES=(monoscope-ci_dist monoscope-ci_dist-1 monoscope-ci_dist-2)
export MONOSCOPE_CI_DIST_VOLUME=${DIST_VOLUMES[$(( $( (git rev-parse --abbrev-ref HEAD 2>/dev/null || echo HEAD) | cksum | cut -d' ' -f1) % 3 ))]}
# Docker seeds only an empty volume from the image, so each GHC gets its own store volume.
export MONOSCOPE_CI_CABAL_VOLUME=monoscope-ci_cabal-$(sed -n 's/^with-compiler: *//p' cabal.project)
SHARED_VOLUMES=("$MONOSCOPE_CI_CABAL_VOLUME" monoscope-ci_npm "$MONOSCOPE_CI_DIST_VOLUME" monoscope-ci_playwright)
# The runner holds the checkout and .git read-write, so it runs the deps image master signed, by digest:
# the latest tag is one any GH_TOKEN holder can move.
runner_image() { MONOSCOPE_CI_DEPS_IMAGE=$(scripts/ci/release.sh deps-image) && export MONOSCOPE_CI_DEPS_IMAGE; }
compose() {
  local v; for v in "${SHARED_VOLUMES[@]}"; do docker volume create "$v" >/dev/null; done
  docker compose -f "$COMPOSE_FILE" --project-name "$COMPOSE_PROJECT" "$@"
}

# Every checkout and sign-off clone gets its own stack, and a deleted one's is
# unreachable by `down`. Sweep stacks whose compose file is gone.
prune_orphan_stacks() {
  docker compose ls -a --format json | jq -r '.[] | select(.Name | startswith("monoscope-ci-")) | "\(.Name)\t\(.ConfigFiles | split(",")[0])"' |
    while IFS=$'\t' read -r name file; do
      [ -e "$file" ] || { note "removing CI stack $name: $file is gone"; docker compose -p "$name" down --remove-orphans >/dev/null; }
    done
}

# Wait for a host check started in the background and replay its output.
collect_host() { [ -n "$1" ] || return 0; local r=0; wait "$1" || r=$?; cat "$2"; rm -f "$2"; return "$r"; }

cmd_local() {
  # The dependency image has no HLint; the host tool is also how CI runs it.
  local c host_rc=0 host_hlint=false host_pid='' host_log='' host_fp='' release_pid='' release_log=''
  local -a container_checks=()
  for c in $(selected_checks "$@"); do
    if [ "$c" = release-tests ] && command -v node >/dev/null 2>&1; then
      # Host-only and independent of the containers: overlap it with service startup.
      release_log=$(mktemp -t ci-release-log.XXXXXX)
      CI_FINGERPRINTS_PATH=$(mktemp -t ci-release-fp.XXXXXX) "$0" run release-tests > "$release_log" 2>&1 &
      release_pid=$!
    elif [ "$c" = hlint ] && command -v hlint >/dev/null 2>&1; then
      host_hlint=true
    elif [ "$c" = repo-lint ] && caps_satisfy "$(detect_caps)" "$(check_requires repo-lint)"; then
      # Seconds long, and the dependency image has neither tool.
      CI_FINGERPRINTS_PATH=$(mktemp -t ci-repo-lint-fp.XXXXXX) "$0" run repo-lint || host_rc=$?
    else
      container_checks+=("$c")
    fi
  done
  if [ "${#container_checks[@]}" -eq 0 ]; then
    [ "$host_hlint" = false ] || "$0" run hlint || host_rc=$?
    collect_host "$release_pid" "$release_log" || host_rc=$?
    return "$host_rc"
  fi
  if [ "${CI_FORCE:-}" != "true" ]; then
    remote_refs >/dev/null
    local -a pending=()
    for c in "${container_checks[@]}"; do
      find_attestation "$c" >/dev/null || pending+=("$c")
    done
    if [ "${#pending[@]}" -eq 0 ]; then
      [ "$host_hlint" = false ] || "$0" run hlint || host_rc=$?
      collect_host "$release_pid" "$release_log" || host_rc=$?
      note "all selected checks are already attested — skipping local containers"
      return "$host_rc"
    fi
    container_checks=("${pending[@]}")
  fi
  if [ "$host_hlint" = true ]; then
    host_log=$(mktemp -t ci-hlint-log.XXXXXX)
    host_fp=$(mktemp -t ci-hlint-fp.XXXXXX)
    CI_FINGERPRINTS_PATH="$host_fp" "$0" run hlint > "$host_log" 2>&1 &
    host_pid=$!
  fi
  # Serialize container runs: they oversubscribe the host, and every checkout shares the
  # cabal store and dist (`shell` takes no lock, so a hand build there can race a run).
  # Host checks and fully attested selections never queue behind another session.
  if [ "${CI_LOCAL_LOCKED:-}" != true ]; then
    local rc=0
    locked ci env CI_LOCAL_LOCKED=true "$0" local "${container_checks[@]}" || rc=$?
    collect_host "$host_pid" "$host_log" || host_rc=$?
    rm -f "$host_fp"
    collect_host "$release_pid" "$release_log" || host_rc=$?
    [ "$host_rc" -eq 0 ] || return "$host_rc"
    return "$rc"
  fi
  prune_orphan_stacks || true
  set -- "${container_checks[@]}"
  command -v docker >/dev/null 2>&1 || die "docker is required for \`ci.sh local\`"
  docker compose version >/dev/null 2>&1 || die "docker compose v2 is required"
  runner_image
  # Postgres and MinIO are deliberately cache-free integration fixtures (Postgres
  # is tmpfs-backed).  Keeping their *containers* after a run made a second local
  # integration invocation inherit the first run's deterministic test IDs and
  # report duplicate rows as product failures.  Recreate only these services when
  # the integration suite is selected; named Cabal/node volumes remain untouched.
  # e2e seeds telemetry through TimeFusion too, so it needs TF as much as the integration suite.
  local needs_integration=false needs_tf=false check
  [ "$#" -eq 0 ] && needs_integration=true
  for check in "$@"; do
    [ "$check" = integration-tests ] && needs_integration=true
    [ "$check" = e2e ] && needs_tf=true
  done
  if [ "$needs_integration" = true ]; then
    needs_tf=true
    note "resetting ephemeral integration services"
    compose rm -sf postgres minio "${TF_SERVICES[@]}" >/dev/null 2>&1 || true
  fi
  if [ "$needs_tf" = true ]; then
    # Pick up a native arm64 TimeFusion image (even under a Rosetta x86_64 shell).
    local host_arm64=false
    [ "$(uname -m)" = arm64 ] || [ "$(sysctl -n hw.optional.arm64 2>/dev/null || echo 0)" = 1 ] && host_arm64=true
    [ -n "${MONOSCOPE_CI_TF_IMAGE:-}" ] || [ "$host_arm64" = false ] || use_native_tf
    # compose never re-pulls a tag it already has: the published :latest stayed at its first pull (12-13), and
    # every sign-off tested master's 12-26 metric-point change against it (21 specs "tf-failed").
    [ -n "${MONOSCOPE_CI_TF_IMAGE:-}" ] || compose pull -q timefusion || note "WARNING: could not refresh the published TimeFusion image; using the local copy"
    note "starting Postgres and TimeFusion…"
    compose up -d postgres "${TF_SERVICES[@]}" || note "TimeFusion did not start — integration-tests will report missing capabilities"
  fi
  if [ -n "$host_pid" ]; then
    wait "$host_pid" || host_rc=$?
    cat "$host_log"
    rm -f "$host_log" "$host_fp"
  fi
  rm -f .ci/attest.tsv
  local rc=0
  local -a git_mount=() refs_mount=()
  if [ -f .git ]; then
    local git_common
    git_common=$(git rev-parse --path-format=absolute --git-common-dir)
    git_mount=(-v "$git_common:$git_common")
  fi
  # The runner has no SSH keys, so hand it the host's read-only attestation list.
  [ -z "$REMOTE_REFS_CACHE" ] || refs_mount=(-v "$REMOTE_REFS_CACHE:/tmp/ci-remote-refs:ro" -e CI_REMOTE_REFS_FILE=/tmp/ci-remote-refs)
  # --rm so a failed run leaves nothing behind; the caches live in named volumes.
  # Forward the run's knobs; `compose run` only passes what it is told to.
  # Run from a COPY inside the container, not from the bind mount. bash reads a
  # script incrementally by file offset, so editing scripts/ci/ci.sh while a run
  # is in flight makes the running shell resume at a stale offset and die with
  # "syntax error near unexpected token". A `make ci` lasts tens of minutes —
  # long enough that editing it meanwhile is a normal thing to do, not a mistake.
  compose run --rm ${git_mount[@]+"${git_mount[@]}"} ${refs_mount[@]+"${refs_mount[@]}"} \
    -e CI_ROOT=/build \
    -e "CI_ALLOW_DEGRADED=${CI_ALLOW_DEGRADED:-}" -e "CI_FORCE=${CI_FORCE:-}" \
    -e "CI_NO_ATTEST=${CI_NO_ATTEST:-}" -e "CI_LOCAL_ASYNC_SERVICES=$needs_integration" \
    -e "E2E_WORKERS=${E2E_WORKERS:-6}" \
    runner sh -c 'cp scripts/ci/ci.sh /tmp/ci-run.sh && exec bash /tmp/ci-run.sh run "$@"' ci-run "$@" || rc=$?
  # Publish whatever passed even if a later check failed — a green check is green.
  cmd_publish .ci/attest.tsv
  collect_host "$release_pid" "$release_log" || host_rc=$?
  # A retry starts with `make ci-down`, which takes the services' logs with it; keep them first.
  if [ "$rc" -ne 0 ]; then
    compose logs --no-color --timestamps --tail 2000 postgres minio "${TF_SERVICES[@]}" > .ci/services-failed.log 2>&1 || true
    note "local CI failed (exit $rc); service logs saved to .ci/services-failed.log; services left up for debugging — \`make ci-down\` to clean up"
  fi
  [ "$host_rc" -eq 0 ] || return "$host_rc"
  return "$rc"
}

cmd_shell() {
  runner_image
  compose up -d --wait postgres minio
  compose up -d --wait timefusion 2>/dev/null || note "TimeFusion did not start; the shell has no tf-real"
  compose run --rm runner bash
}
# Volumes survive `down` on purpose: they hold the cabal store and dist-newstyle,
# and losing them means the next `make ci` is a cold build. `clean` is the nuke.
cmd_down() { compose down --remove-orphans && prune_orphan_stacks; }
cmd_clean() { compose down -v --remove-orphans && docker volume rm -f "${SHARED_VOLUMES[@]}" "${DIST_VOLUMES[@]}"; }

# ---------------------------------------------------------------- deploy image

# Image content is keyed by tree and pinned base digests; commit tags are aliases.
# What an attestation does add is provenance: an image is the artifact that runs
# in production, and unlike a fingerprint it can't be re-derived from source
# (a Haskell build isn't bit-reproducible), so "who built what's running" has to
# be recorded at build time or it is unanswerable.
IMAGE=${MONOSCOPE_IMAGE:-ghcr.io/monoscope-tech/monoscope}

# Production image generation stays on this Mac's OrbStack builder. release.sh
# checks its endpoint and rejects missing builders rather than falling back.
BUILDER=${MONOSCOPE_BUILDER-monoscope-local-amd64}

# A TimeFusion image built for this machine's own architecture. `make tf-image`
# produces it; cmd_local picks it up on its own.
TF_LOCAL_IMAGE=${MONOSCOPE_TF_LOCAL_IMAGE:-timefusion:local-arm64}
TF_REMOTE=${MONOSCOPE_TF_REMOTE:-https://github.com/monoscope-tech/timefusion}

# Use the native image, first rebuilding it when older than TimeFusion master (a stale build tests
# against last week's TF). The published image runs emulated, too slow for the suite's TF writes.
use_native_tf() {
  local built want
  tf_rev() { docker image inspect -f '{{index .Config.Labels "org.opencontainers.image.revision"}}' "$TF_LOCAL_IMAGE" 2>/dev/null || true; }
  want=$(timeout 15 git ls-remote "$TF_REMOTE" refs/heads/master 2>/dev/null | cut -f1 || true)
  built=$(tf_rev)
  if [ -n "$want" ] && [ "$built" != "$want" ]; then
    note "$TF_LOCAL_IMAGE is from ${built:-no build}, TimeFusion master is ${want:0:9}: rebuilding it (make tf-image)"
    [ -d "${TF_REPO:-../timefusion}" ] && make -s tf-image >&2 || true
    built=$(tf_rev)
  fi
  if [ -n "$built" ] && { [ -z "$want" ] || [ "$built" = "$want" ]; }; then
    export MONOSCOPE_CI_TF_IMAGE="$TF_LOCAL_IMAGE" MONOSCOPE_CI_TF_PLATFORM=linux/arm64
    note "using locally built $TF_LOCAL_IMAGE (native arm64)"
  else
    note "!!!!!!!! WARNING: no current $TF_LOCAL_IMAGE (\`make tf-image\` builds it from the TimeFusion checkout at TF_REPO, default ../timefusion)"
    note "!!!!!!!! using the EMULATED amd64 TimeFusion image: expect integration-tests to fail with 'OTLP write failed: tf-failed'"
  fi
}

image_exists() { docker manifest inspect "$IMAGE:$1" >/dev/null 2>&1; }

# Run argv holding the host-wide <name> lock, waiting (and saying so) while another run holds it.
# The descriptor is inherited, so the lock lasts until argv exits.
locked() { # <name> <argv...>
  python3 -c '
import fcntl, os, sys
with open(sys.argv[1], "w") as lock:
    try: fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except BlockingIOError:
        print(f"ci: waiting for another {sys.argv[2]} run", file=sys.stderr)
        fcntl.flock(lock, fcntl.LOCK_EX)
    os.set_inheritable(lock.fileno(), True)
    os.execvp(sys.argv[3], sys.argv[3:])
' "${TMPDIR:-/tmp}/monoscope-$1-$(id -u).lock" "$1" "${@:2}"
}

# GitHub builds every master commit's image; this is the by-hand route for `make ship` or a GitHub outage.
cmd_image() { # [sha] — build and push the production image for a commit
  # One build at a time: concurrent builds split the emulated builder (four ran at 346s/module),
  # and a build queued behind one of the same tree reuses the image it pushed.
  [ "${CI_IMAGE_LOCKED:-}" = true ] || { locked image env CI_IMAGE_LOCKED=true "$0" image "$@"; return; }
  local sha
  sha=${1:-HEAD}
  sha=$(git rev-parse "$sha^{commit}")
  builder_keeps_cache_mounts || note "WARNING: builder '$BUILDER' evicts the worker CLI's compile cache; run \`make builder-setup\`"
  # Deploys wait for this image, so a migration that cannot apply to production stops here, before merge.
  scripts/ci/migration-rehearsal.sh "$sha" || die "$sha has a migration that fails on production's schema"
  MONOSCOPE_BUILDER=$BUILDER scripts/ci/release.sh build "$sha"
  publish_attestation image "$sha" docker linux-amd64
  # Every server image gets its worker image, so the host's worker-follow can follow a deploy that
  # went through CI. Usually a retag: it rebuilds only when the worker's inputs changed.
  MONOSCOPE_BUILDER=$BUILDER scripts/ci/release.sh worker "$sha" \
    || note "WARNING: no worker image for $sha — the proof worker stays on its build until \`make deploy-worker\`"
}

# Keep image-follow running under launchd, so every deploy gets its proof worker image whether or not
# anyone has a pane open. It runs master's copy of the script from its own clone.
FOLLOW_AGENT=tech.monoscope.image-follow
cmd_image_follow_install() {
  local dir=${IMAGE_FOLLOW_DIR:-$HOME/.cache/monoscope-image-follow} plist=$HOME/Library/LaunchAgents/$FOLLOW_AGENT.plist
  [ "$(uname -s)" = Darwin ] || die "image-follow runs on the Mac that builds images"
  [ -d "$dir/.git" ] || { git clone -q --no-hardlinks --local "$(git rev-parse --show-toplevel)" "$dir" && git -C "$dir" remote set-url origin "$(git remote get-url origin)"; }
  mkdir -p "$(dirname "$plist")" "$HOME/Library/Logs"
  cat > "$plist" <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
  <key>Label</key><string>$FOLLOW_AGENT</string>
  <key>ProgramArguments</key><array><string>/bin/bash</string><string>-c</string>
    <string>cd "$dir" &amp;&amp; git fetch -q origin master &amp;&amp; exec bash &lt;(git show origin/master:scripts/ci/image-follow.sh)</string></array>
  <key>EnvironmentVariables</key><dict>
    <key>PATH</key><string>$PATH</string>
    <key>DOCKER_CONTEXT</key><string>orbstack</string>
    <key>MONOSCOPE_BUILDER</key><string>$BUILDER</string>
  </dict>
  <key>RunAtLoad</key><true/>
  <key>KeepAlive</key><true/>
  <key>ThrottleInterval</key><integer>60</integer>
  <key>StandardOutPath</key><string>$HOME/Library/Logs/monoscope-image-follow.log</string>
  <key>StandardErrorPath</key><string>$HOME/Library/Logs/monoscope-image-follow.log</string>
</dict></plist>
PLIST
  launchctl bootout "gui/$(id -u)/$FOLLOW_AGENT" 2>/dev/null || true
  launchctl bootstrap "gui/$(id -u)" "$plist"
  note "image-follow runs under launchd ($FOLLOW_AGENT); log: ~/Library/Logs/monoscope-image-follow.log"
}

cmd_image_follow_uninstall() {
  launchctl bootout "gui/$(id -u)/$FOLLOW_AGENT" 2>/dev/null || true
  rm -f "$HOME/Library/LaunchAgents/$FOLLOW_AGENT.plist"
  note "image-follow agent removed"
}

# True when the builder runs scripts/ci/buildkitd.toml's GC: a rule for cache mounts alone.
# Captured, not piped into `grep -q`: under pipefail its early exit SIGPIPEs buildx and reads as false.
builder_keeps_cache_mounts() {
  local policy
  policy=$(docker buildx inspect "$BUILDER" 2>/dev/null) && grep -qE '^ *Filters: +type==exec\.cachemount$' <<<"$policy"
}

# Local AMD64 emulation through OrbStack/Rosetta; never allocate an SSH builder.
cmd_builder() { # setup | rm | status
  case "${1:-status}" in
    setup)
      [ -z "${BUILD_HOST:-}" ] || die "BUILD_HOST is prohibited; image builders must stay on this Mac"
      MONOSCOPE_BUILDER=$BUILDER scripts/ci/release.sh local-context
      # A builder made before scripts/ci/buildkitd.toml keeps BuildKit's default GC, which evicts
      # the multi-GB compile cache mount after every build; the policy is fixed at creation.
      if docker buildx inspect "$BUILDER" >/dev/null 2>&1 && ! builder_keeps_cache_mounts; then
        note "recreating '$BUILDER': its GC policy evicts the compile cache"
        docker buildx rm "$BUILDER" >/dev/null
      fi
      if ! docker buildx inspect "$BUILDER" >/dev/null 2>&1; then
        docker buildx create --name "$BUILDER" --driver docker-container --buildkitd-config scripts/ci/buildkitd.toml \
          --platform linux/amd64 --driver-opt env.BUILDKIT_STEP_LOG_MAX_SIZE=-1 orbstack >/dev/null
      fi
      MONOSCOPE_BUILDER=$BUILDER scripts/ci/release.sh local-builder
      docker buildx inspect --bootstrap "$BUILDER" >/dev/null
      note "builder '$BUILDER' ready on this Mac's OrbStack context"
      ;;
    rm)     docker buildx rm "$BUILDER" >/dev/null 2>&1 && note "removed '$BUILDER'" || note "no builder '$BUILDER'" ;;
    status) docker buildx inspect "$BUILDER" 2>/dev/null | grep -E '^(Name|Status|Platforms|Endpoint):' || note "no builder '$BUILDER' — \`make builder-setup\`" ;;
    *)      die "usage: ci.sh builder [setup|rm|status]" ;;
  esac
}

# ---------------------------------------------------------------- deploy
#
# Deploying is one HTTP call telling CapRover which image to run, so there is no
# reason it had to live only inside a GitHub job. Doing it here is what closes
# the loop: checks, image and deploy all happen on the machine that has the
# code, and CI becomes a verifier rather than the critical path.
#
# Credentials are env-only (.env is read for them, and .env is gitignored). A
# per-app deploy token, not the admin password: it deploys this one app and can
# be rotated without touching anything else.
caprover_env() {
  if [ -z "${CAPROVER_URL:-}" ] && [ -f .env ]; then
    set -a
    # shellcheck disable=SC1091
    . ./.env
    set +a
  fi
  [ -n "${CAPROVER_URL:-}" ]    || die "CAPROVER_URL is unset (see docs/local-ci.md)"
  [ -n "${CAPROVER_APP:-}" ]    || die "CAPROVER_APP is unset (see docs/local-ci.md)"
  [ -n "${CAPROVER_APP_TOKEN:-}" ] || die "CAPROVER_APP_TOKEN is unset (see docs/local-ci.md)"
  # The dashboard API sits behind Cloudflare Access; only the app-token deploy path bypasses it.
  access_headers=()
  [ -z "${CF_ACCESS_CLIENT_ID:-}" ] || access_headers=(-H "CF-Access-Client-Id: $CF_ACCESS_CLIENT_ID" -H "CF-Access-Client-Secret: ${CF_ACCESS_CLIENT_SECRET:-}")
}

cmd_deploy() { # [sha] [rollback] — rollback must be explicitly requested
  local sha body code digest
  sha=${1:-HEAD}
  git cat-file -e "$sha^{commit}" 2>/dev/null || die "unknown commit $sha"
  sha=$(git rev-parse "$sha^{commit}")
  caprover_env
  # Never deploy an image that is not in the registry: CapRover would accept the
  # request and then fail to pull, taking the app down rather than leaving the
  # previous version running.
  image_exists "$sha" || die "$IMAGE:$sha is not in the registry — run \`make deploy-image\` first"
  # Refuse to deploy a commit origin has never seen. What runs in production has
  # to be a commit someone else can check out; otherwise a rollback has nothing
  # to roll back to and provenance is a local-only claim.
  git fetch -q "$REMOTE" 2>/dev/null || true
  git merge-base --is-ancestor "$sha" "$REMOTE/master" 2>/dev/null \
    || die "$sha is not on $REMOTE/master — push it before deploying"
  # A rollback is a promotion too: only a digest the builder signed for $sha's tree deploys.
  digest=$(scripts/ci/release.sh verified "$sha")
  if [ "${2:-}" != rollback ]; then
    scripts/ci/release.sh latest "$sha" "$digest"
    scripts/ci/release.sh current-master "$sha"
  fi
  note "deploying $IMAGE@$digest ($sha) to $CAPROVER_APP"
  body=$(printf '{"captainDefinitionContent":"{\\"schemaVersion\\":2,\\"imageName\\":\\"%s@%s\\"}","gitHash":"%s"}' "$IMAGE" "$digest" "$sha")
  code=$(curl -sS -o /tmp/caprover-deploy.$$ -w '%{http_code}' -X POST \
    "$CAPROVER_URL/api/v2/user/apps/appData/$CAPROVER_APP?detached=1" \
    -H 'Content-Type: application/json' -H 'x-namespace: captain' \
    -H "x-captain-app-token: $CAPROVER_APP_TOKEN" -d "$body")
  # CapRover answers 200 with a status field even when it refuses, so the body
  # decides, not the HTTP code.
  if [ "$code" = 200 ] && grep -Eq '"status":10(0|1)' /tmp/caprover-deploy.$$; then
    rm -f /tmp/caprover-deploy.$$
    publish_attestation deploy "$sha" caprover "$CAPROVER_APP"
    note "deploy accepted. CapRover is pulling the image."
    cmd_rollout "$digest"
  else
    note "CapRover refused the deploy (http $code): $(cat /tmp/caprover-deploy.$$)"
    rm -f /tmp/caprover-deploy.$$
    return 1
  fi
}

# Reading what is deployed needs an admin session; the per-app deploy token can
# only deploy. That asymmetry is the right way round — the credential that sits
# in every developer's .env is the one that cannot enumerate the server — so
# status is the optional extra here, not deploy.
cmd_deploy_status() { # what the app is running right now
  local token
  caprover_env
  [ -n "${CAPROVER_PASSWORD:-}" ] || { note "CAPROVER_PASSWORD unset — deploy works without it, status needs it"; return 0; }
  # Without a Cloudflare Access service token the login gets Access's HTML sign-in page, not JSON.
  token=$(curl -sS -X POST "$CAPROVER_URL/api/v2/login" ${access_headers[@]+"${access_headers[@]}"} -H 'Content-Type: application/json' \
    -H 'x-namespace: captain' -d "{\"password\":\"$CAPROVER_PASSWORD\"}" \
    | python3 -c 'import json,sys
try: print(json.load(sys.stdin).get("data",{}).get("token",""))
except ValueError: pass')
  [ -n "$token" ] || [ -n "${CF_ACCESS_CLIENT_ID:-}" ] || { note "could not log in to $CAPROVER_URL for status: Cloudflare Access needs CF_ACCESS_CLIENT_ID/CF_ACCESS_CLIENT_SECRET (a service token) in .env"; return 0; }
  [ -n "$token" ] || { note "could not log in to $CAPROVER_URL for status"; return 0; }
  curl -sS "$CAPROVER_URL/api/v2/user/apps/appDefinitions" ${access_headers[@]+"${access_headers[@]}"} \
    -H 'x-namespace: captain' -H "x-captain-auth: $token" \
    | python3 -c "
import json,sys
for a in json.load(sys.stdin).get('data',{}).get('appDefinitions',[]):
    if a['appName']==sys.argv[1]:
        v={x['version']:x for x in a.get('versions',[])}.get(a.get('deployedVersion'),{})
        print('deployed: version', a.get('deployedVersion'), '|', v.get('deployedImageName','?'))
" "$CAPROVER_APP"
}

# Has this commit already been deployed from someone's machine? The gate asks so
# CI does not restart production a second time with the identical image.
cmd_deployed() { # <sha> — exit 0 if a deploy attestation exists
  local sha
  sha=$(git rev-parse "${1:-HEAD}^{commit}" 2>/dev/null) || sha=$1
  remote_refs | grep -q "^$NS/deploy/$sha/" || return 1
}

cmd_image_who() { # <sha> — immutable image labels preserve the original PR build
  local ref="$IMAGE:$1"
  case "$1" in sha256:*) ref="$IMAGE@$1" ;; esac
  docker buildx imagetools inspect "$ref" --format '{{json .Image}}' \
    | node -e 'const labels = JSON.parse(require("node:fs").readFileSync(0, "utf8")).config?.Labels ?? {}; for (const [name, key] of [["built by", "io.monoscope.builder"], ["built revision", "org.opencontainers.image.revision"], ["source tree", "io.monoscope.source-tree"], ["build inputs", "io.monoscope.build-inputs"]]) console.log(name + ":", labels[key] ?? "unknown");'
}

# CapRover's deploy returns once the update is queued. A release that fails at startup leaves Swarm
# paused on the previous build with the deploy reported green (#1141: a migration crash-looped for 40
# minutes unnoticed), so a deploy is done only when production serves the image's own revision.
cmd_rollout() { # <image digest> [timeout seconds] — exit 0 once production serves that image
  local want got timeout=${2:-${ROLLOUT_TIMEOUT:-900}} url=${PROD_STATUS_URL:-https://app.monoscope.tech/status}
  want=$(cmd_image_who "$1" | sed -n 's/^built revision: //p')
  [ -n "$want" ] && [ "$want" != unknown ] || die "no revision label on $1"
  local deadline=$((SECONDS + timeout))
  while :; do
    got=$(curl -fsS --max-time 10 "$url" 2>/dev/null | python3 -c 'import json,sys; print(json.load(sys.stdin).get("git_hash",""))' 2>/dev/null || true)
    [ "$got" = "$want" ] && { note "production serves $want"; return 0; }
    [ "$SECONDS" -lt "$deadline" ] || die "production still serves ${got:-nothing} after ${timeout}s, not $want: the release did not go live (Swarm pauses an update whose tasks exit; read the app's logs)"
    sleep "${ROLLOUT_POLL:-15}"
  done
}

# The proof worker is a plain container on the KVM host (Swarm cannot pass /dev/kvm), so CapRover never
# rolls it. It runs every background job, so it must run the server build production runs: the host's
# worker-follow timer pulls it after any deploy. This makes sure the image exists and follows now.
cmd_deploy_worker() { # [sha]
  local sha
  sha=$(git rev-parse "${1:-HEAD}^{commit}")
  caprover_env
  [ -n "${IMPACT_WORKER_HOST:-}" ] || { note "IMPACT_WORKER_HOST unset — proof worker not redeployed"; return 0; }
  MONOSCOPE_BUILDER=$BUILDER scripts/ci/release.sh worker "$sha"
  # The host's copy follows this checkout's, so a change to how workers are gated reaches the next deploy.
  git show "$sha:scripts/ci/worker-follow.sh" | ssh -o BatchMode=yes "$IMPACT_WORKER_HOST" sudo bash -c "'cat > /usr/local/bin/monoscope-worker-follow.new && chmod 755 /usr/local/bin/monoscope-worker-follow.new && mv /usr/local/bin/monoscope-worker-follow.new /usr/local/bin/monoscope-worker-follow'"
  ssh -o BatchMode=yes "$IMPACT_WORKER_HOST" sudo /usr/local/bin/monoscope-worker-follow now
  refresh_guest "$sha"
}

# The proof guest bakes the toolchains, proof kit and browsers these files define; a stale one fails
# proofs on missing tools (cargo-nextest in Nov 2026). Build locally from $sha. The worker runs
# canaries, keeps one previous guest, then restarts once idle. Checkpoints
# are keyed by guest build, so the next workspace build after a swap is cold. The cabal files decide
# the dependency image whose store seeds the guest's; package.yaml, not monoscope.cabal, since the
# generated file also changes with every new module and migration.
GUEST_INPUTS='package.yaml hpack-includes cabal.project cabal.project.freeze shared/monoscope-shared.cabal cli/monoscope-cli.cabal proto/monoscope-proto.cabal impact-review-worker/Dockerfile.browser impact-review-worker/build-guest.mjs impact-review-worker/guest-init.sh impact-review-worker/guest-init.mjs impact-review-worker/package-lock.json impact-review-worker/proof-kit'
refresh_guest() { # <sha>
  local inputs deps
  # shellcheck disable=SC2086
  inputs=$(git ls-tree -r "$1" -- $GUEST_INPUTS | sha256 | cut -c1-16)
  [ "$(ssh -o BatchMode=yes "$IMPACT_WORKER_HOST" cat /srv/monoscope/guest.inputs 2>/dev/null)" != "$inputs" ] || return 0
  MONOSCOPE_BUILDER=$BUILDER scripts/ci/release.sh local-builder || return 1
  deps=$(scripts/ci/release.sh deps-image) || return 1
  local stage
  stage=$(mktemp -d) || return 1
  (
    trap 'rm -rf "$stage"' EXIT
    git archive "$1" -- impact-review-worker | tar xf - -C "$stage" || exit 1
    cd "$stage/impact-review-worker" || exit 1
    npm ci --ignore-scripts --no-audit --no-fund || exit 1
    DOCKER_DEFAULT_PLATFORM=linux/amd64 MONOSCOPE_BUILDER=$BUILDER IMPACT_REVIEW_DEPS_IMAGE=$deps IMPACT_REVIEW_CONTAINER_ENGINE=docker \
      node build-guest.mjs browser "$stage/assets" || exit 1
    COPYFILE_DISABLE=1 tar -C "$stage/assets" -cf - . | gzip -1 | ssh -o BatchMode=yes "$IMPACT_WORKER_HOST" \
      "sudo bash -ec 'mkdir -p /srv/monoscope/guest.$inputs && tar -xSzf - -C /srv/monoscope/guest.$inputs'"
  ) || return 1
  ssh -o BatchMode=yes "$IMPACT_WORKER_HOST" sudo bash -s "$inputs" <<'REMOTE'
set -eu
systemctl is-active -q monoscope-guest-rebuild && { echo "guest installation already running"; exit 1; }
cat > /srv/monoscope/guest-rebuild.sh <<'SCRIPT'
set -eu
rm -rf /srv/monoscope/guest.next
mv "/srv/monoscope/guest.$INPUTS" /srv/monoscope/guest.next
chown -R root:root /srv/monoscope/guest.next && chmod 755 /srv/monoscope/guest.next && chmod 644 /srv/monoscope/guest.next/*
# A new guest replaces the running one only after the canaries prove it with the running worker.
mkdir -p /var/lib/monoscope
if ! /usr/local/bin/monoscope-worker-follow canaries ghcr.io/monoscope-tech/monoscope-impact-worker:current /srv/monoscope/guest.next > /var/lib/monoscope/guest-canaries.log 2>&1; then
  /usr/local/bin/monoscope-worker-follow report "Proof guest canaries failed: the worker keeps its current guest" /var/lib/monoscope/guest-canaries.log
  echo "guest canaries failed; keeping the current guest (/var/lib/monoscope/guest-canaries.log)"; exit 1
fi
rm -rf /srv/monoscope/guest.prev && mv /srv/monoscope/guest /srv/monoscope/guest.prev && mv /srv/monoscope/guest.next /srv/monoscope/guest
echo "$INPUTS" > /srv/monoscope/guest.inputs
# The worker bind-mounts the old directory until it restarts.
/usr/local/bin/monoscope-worker-follow restart
SCRIPT
systemd-run --quiet --collect --unit monoscope-guest-rebuild --setenv=HOME=/root --setenv=INPUTS="$1" bash /srv/monoscope/guest-rebuild.sh
echo "guest installation started (journalctl -u monoscope-guest-rebuild)"
REMOTE
}

# Install the host side of the proof worker's deploys: worker-follow.sh on a 2-minute timer.
cmd_worker_follow_install() {
  caprover_env
  [ -n "${IMPACT_WORKER_HOST:-}" ] || die "IMPACT_WORKER_HOST is unset"
  [ -f scripts/ci/cosign.pub ] || die "scripts/ci/cosign.pub is missing; worker-follow only runs builder-signed images (docs/local-ci.md)"
  ssh -o BatchMode=yes "$IMPACT_WORKER_HOST" sudo bash -c "'cat > /usr/local/bin/monoscope-worker-follow.new && chmod 755 /usr/local/bin/monoscope-worker-follow.new && mv /usr/local/bin/monoscope-worker-follow.new /usr/local/bin/monoscope-worker-follow'" < scripts/ci/worker-follow.sh
  ssh -o BatchMode=yes "$IMPACT_WORKER_HOST" sudo bash -c "'mkdir -p /etc/monoscope && cat > /etc/monoscope/cosign.pub'" < scripts/ci/cosign.pub
  ssh -o BatchMode=yes "$IMPACT_WORKER_HOST" sudo bash -s <<'REMOTE'
set -e
printf '[Unit]\nDescription=Keep the proof worker on the build production runs\nAfter=docker.service\n\n[Service]\nType=oneshot\nExecStart=/usr/local/bin/monoscope-worker-follow\n' > /etc/systemd/system/monoscope-worker-follow.service
printf '[Unit]\nDescription=Follow production deploys onto the proof worker\n\n[Timer]\nOnBootSec=2min\nOnUnitActiveSec=2min\n\n[Install]\nWantedBy=timers.target\n' > /etc/systemd/system/monoscope-worker-follow.timer
systemctl daemon-reload
systemctl enable --now monoscope-worker-follow.timer
REMOTE
  note "worker-follow installed on $IMPACT_WORKER_HOST"
}


# ---------------------------------------------------------------- ship
#
# Check and deploy an already merged revision; publishing changes remains PR-only.
cmd_ship() {
  local sha rc=0
  [ -z "$(git status --porcelain)" ] || die "working tree is dirty — commit or stash first"
  [ "$(git rev-parse --abbrev-ref HEAD)" = master ] || [ -n "${SHIP_ANY_BRANCH:-}" ] \
    || die "not on master (deploying another branch needs SHIP_ANY_BRANCH=1)"
  git fetch -q "$REMOTE" 2>/dev/null || true
  git merge-base --is-ancestor "$REMOTE/master" HEAD 2>/dev/null \
    || die "$REMOTE/master has commits you do not have — rebase before shipping"
  sha=$(git rev-parse HEAD)
  scripts/ci/release.sh current-master "$sha"
  # Pin BEFORE the checks run, for the same reason the gate does: the run
  # rewrites the tree as it goes (hpack regenerates the cabal file, `npm ci`
  # touches lockfiles), so a fingerprint computed afterwards would not be the one
  # anything attested, and every check would look unproven.
  # shellcheck disable=SC2046
  pin_fingerprints $(selected_checks "$@")

  note "ship: 1/3 checks (and production image in parallel)"
  local ship_image_pid='' ship_image_log='.ci/ship-image.log'
  mkdir -p .ci
  if ! image_exists "$sha"; then
    cmd_image "$sha" > "$ship_image_log" 2>&1 &
    ship_image_pid=$!
  fi
  cmd_local "$@" || rc=$?
  # weeder and hlint are not on the deploy path (they gate pull requests, not
  # this), so a failure there must not block a ship the same way a failed test
  # does. Anything on the deploy path failing is fatal.
  if [ "$rc" -ne 0 ]; then
    local blocking=''
    # The checks just published refs; the cached listing predates them.
    rm -f "$REMOTE_REFS_CACHE"
    REMOTE_REFS_CACHE=''
    remote_refs >/dev/null
    for c in build doctests unit-tests cli-tests integration-tests e2e release-tests; do
      find_attestation "$c" >/dev/null 2>&1 || blocking="$blocking $c"
    done
    if [ -n "$blocking" ]; then
      [ -z "$ship_image_pid" ] || { kill "$ship_image_pid" 2>/dev/null || true; wait "$ship_image_pid" 2>/dev/null || true; }
      die "not shipping: unproven deploy-path checks:$blocking"
    fi
    note "checks reported a failure, but every deploy-path check is proven — continuing"
  fi

  note "ship: 2/3 image"
  if [ -n "$ship_image_pid" ]; then
    wait "$ship_image_pid" || { tail -n 40 "$ship_image_log" >&2; die "production image build failed"; }
    tail -n 3 "$ship_image_log"
  elif image_exists "$sha"; then
    # Published before the checks started, or while they ran (GitHub builds every master commit).
    note "image for $sha is already published — skipping the build"
  else
    cmd_image "$sha"
  fi

  note "ship: 3/3 deploy"
  cmd_deploy "$sha"
  cmd_deploy_status
  cmd_deploy_worker "$sha" || note "WARNING: deployed, but the proof worker still runs the previous build — \`make deploy-worker\`"
  # Best-effort: broker config is not a verdict on this commit, so it never fails a ship —
  # but a silent miss leaves live_tail keeping rows for days, so say it where it is seen.
  scripts/kafka-topics.sh || {
    printf '\n%s\n' "!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!" >&2
    note "WARNING: deployed, but kafka-topics FAILED — broker topic config was NOT applied."
    note "Run \`make kafka-topics\` by hand before walking away."
    printf '%s\n\n' "!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!" >&2
  }
}

# ---------------------------------------------------------------- selftest

assert() { # <desc> <expected> <actual>
  if [ "$2" = "$3" ]; then echo "ok   $1"; else echo "FAIL $1: expected [$2] got [$3]"; SELFTEST_RC=1; fi
}

cmd_selftest() {
  SELFTEST_RC=0
  release_tests || SELFTEST_RC=1
  local body_rc=0 BG_DIR shard_case
  CI_UNIT_BIN=false "$0" body unit-tests >/dev/null 2>&1 || body_rc=$?
  assert "body stops at first failure" 1 "$body_rc"
  assert "built unit binary runs without Cabal" ok "$(CI_UNIT_BIN=$(command -v true) "$0" body unit-tests && echo ok)"
  BG_DIR=$(mktemp -d -t ci-selftest-bg.XXXXXX)
  : > "$BG_DIR/failing.log"
  (exit 1) &
  echo $! > "$BG_DIR/failing.pid"
  body_rc=0
  collect_background failing || body_rc=$?
  assert "background failure propagates" 1 "$body_rc"
  assert "background diagnostics retained" yes "$([ -f "$BG_DIR/failing.log" ] && echo yes || echo no)"
  rm -rf "$BG_DIR"
  BG_DIR=$(mktemp -d -t ci-selftest-shards.XXXXXX)
  printf 'checkout_RebuildsInterruptedCache [passed]\n1 example, 0 failures\n[shard-exit] 0\n' > "$BG_DIR/build-shard-0.log"
  body_rc=0
  (cd "$BG_DIR"; check_integration_shards 1 0 >/dev/null) || body_rc=$?
  assert "passing Interrupted test name cannot fail shard gate" 0 "$body_rc"
  for shard_case in failure interrupted shutdown; do
    case "$shard_case" in
      failure) printf '1 example, 1 failure\n[shard-exit] 1\n' ;;
      interrupted) printf 'Interrupted.\n[shard-exit] 130\n' ;;
      shutdown) printf '1 example, 0 failures\n[shard-exit] 139\n' ;;
    esac > "$BG_DIR/build-shard-0.log"
    body_rc=0
    (cd "$BG_DIR"; check_integration_shards 1 1 >/dev/null) || body_rc=$?
    assert "shard $shard_case still fails" 1 "$body_rc"
  done
  rm -rf "$BG_DIR"
  BG_DIR=$(mktemp -d -t ci-selftest-browser.XXXXXX)
  printf '#!/bin/sh\necho install >> "%s/calls"\n' "$BG_DIR" > "$BG_DIR/npm"
  printf '#!/bin/sh\nexit 0\n' > "$BG_DIR/npx"
  chmod +x "$BG_DIR/npm" "$BG_DIR/npx"
  (
    export PATH="$BG_DIR:$PATH"
    unset CI_BROWSER_PREPARED CI_WEB_DEPS_PREPARED
    prepare_browser
    prepare_web_deps
    prepare_browser & browser_one=$!
    prepare_web_deps & browser_two=$!
    wait "$browser_one" "$browser_two"
  )
  assert "parallel lanes install each dependency tree once" 2 "$(wc -l < "$BG_DIR/calls" | tr -d ' ')"
  rm -rf "$BG_DIR"
  # kafka-topics.sh under macOS /bin/bash 3.2 with no SASL user: an empty array under
  # `set -u` killed it silently (2026-10-20). A stub rpk records what it was asked to do.
  # Only bash < 4.4 reproduces the bug, so on Linux CI this checks the happy path alone.
  BG_DIR=$(mktemp -d -t ci-selftest-rpk.XXXXXX)
  printf '#!/bin/sh\necho "$*" >> "%s/calls"\n' "$BG_DIR" > "$BG_DIR/rpk" && chmod +x "$BG_DIR/rpk"
  assert "kafka-topics runs without SASL creds" ok "$(env -i PATH="$BG_DIR:$PATH" HOME="$HOME" KAFKA_BROKERS=stub:1 /bin/bash scripts/kafka-topics.sh >/dev/null 2>&1 && echo ok)"
  assert "kafka-topics converges live_tail" yes "$(grep -q 'alter-config live_tail' "$BG_DIR/calls" 2>/dev/null && echo yes || echo no)"
  rm -rf "$BG_DIR"
  # A stale native TimeFusion image is rebuilt, not swapped for the emulated one (2026-12-26:
  # every shard failed "OTLP write failed: tf-failed"); stubs stand in for docker, git and make.
  BG_DIR=$(mktemp -d -t ci-selftest-tf.XXXXXX)
  printf '#!/bin/sh\ncat "%s/rev"\n' "$BG_DIR" > "$BG_DIR/docker"
  printf '#!/bin/sh\nprintf "new\\trefs/heads/master\\n"\n' > "$BG_DIR/git"
  printf '#!/bin/sh\n[ -z "$TF_FAIL" ] && echo new > "%s/rev"\n' "$BG_DIR" > "$BG_DIR/make"
  chmod +x "$BG_DIR/docker" "$BG_DIR/git" "$BG_DIR/make"
  echo old > "$BG_DIR/rev"
  assert "stale native TF image is rebuilt and used" "$TF_LOCAL_IMAGE" "$(PATH="$BG_DIR:$PATH"; unset MONOSCOPE_CI_TF_IMAGE; use_native_tf 2>/dev/null; echo "${MONOSCOPE_CI_TF_IMAGE:-}")"
  assert "unbuildable native TF image falls back loudly" "|1" \
    "$(PATH="$BG_DIR:$PATH"; export TF_FAIL=1; unset MONOSCOPE_CI_TF_IMAGE; echo old > "$BG_DIR/rev"; use_native_tf 2> "$BG_DIR/err"; echo "${MONOSCOPE_CI_TF_IMAGE:-}|$(grep -c EMULATED "$BG_DIR/err")")"
  rm -rf "$BG_DIR"
  assert "a failed build stops the sweep" yes "$(stops_sweep build && echo yes || echo no)"
  assert "other failures continue it" no "$(stops_sweep weeder && echo yes || echo no)"

  assert "caps superset"      ok "$(caps_satisfy 'ghc pg minio tf-real' 'ghc pg' && echo ok)"
  assert "caps exact"         ok "$(caps_satisfy 'ghc' 'ghc' && echo ok)"
  assert "caps missing one"   no "$(caps_satisfy 'ghc pg minio' 'ghc pg minio tf-real' || echo no)"
  assert "caps empty require" ok "$(caps_satisfy '' '' && echo ok)"
  # 'tf' must not satisfy 'tf-real': substring matches would silently accept the
  # Postgres-as-TimeFusion fallback for a check that needs the real service.
  assert "caps no substring"  no "$(caps_satisfy 'ghc tf' 'tf-real' || echo no)"

  assert "url host:port"  'db 5433' "$(url_hostport postgresql://u:p@db:5433/x)"
  assert "url default pt" 'db 5432' "$(url_hostport postgresql://u:p@db/x)"
  assert "url no creds"   'h 9000'  "$(url_hostport http://h:9000)"

  assert "inputs expand" " src .hlint.yaml" "$(expand_inputs 'src .hlint.yaml')"
  assert "pathset expand nonempty" yes "$([ -n "$(expand_inputs '@hs')" ] && echo yes)"

  # Every check in the TSV must have a body and a fingerprint.
  local c seen=''
  for c in $(checks_all); do
    grep -q "^    $c)" "$0" || { echo "FAIL $c has no run_body case"; SELFTEST_RC=1; }
    seen="$seen $(fingerprint "$c")"
  done
  assert "fingerprints distinct" "$(echo $seen | tr ' ' '\n' | wc -l | tr -d ' ')" \
                                 "$(echo $seen | tr ' ' '\n' | sort -u | wc -l | tr -d ' ')"
  assert "fingerprint stable" "$(fingerprint hlint)" "$(WORKTREE_TREE=''; fingerprint hlint)"

  local cached_ref
  cached_ref=$(mktemp -t ci-selftest-refs.XXXXXX)
  attest_ref frontend "$(fingerprint frontend)" node > "$cached_ref"
  # Under a held lock, so an attested selection that queued would print "waiting".
  assert "cached local skips containers and the lock" skipped \
    "$(python3 -c 'import fcntl, subprocess, sys
with open(sys.argv[1], "w") as lock:
    try: fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except BlockingIOError: pass
    subprocess.run(sys.argv[2:], timeout=120)' "${TMPDIR:-/tmp}/monoscope-ci-$(id -u).lock" \
      env CI_REMOTE_REFS_FILE="$cached_ref" "$0" local frontend 2>&1 | tr '\n' ' ' | sed -n '/waiting for another/!s/.*all selected checks are already attested.*/skipped/p')"
  rm -f "$cached_ref"

  # A change under a check's inputs must move its fingerprint; one outside must not.
  # Probe with NEW files only — never edit-and-restore a tracked file, which would
  # discard whatever the developer has uncommitted in it.
  local before after probe
  probe=.ci-selftest-probe-$$
  before=$(fingerprint hlint)
  : > "src/$probe"; WORKTREE_TREE=''; after=$(fingerprint hlint); rm -f "src/$probe"
  assert "input change moves fp" changed "$([ "$before" != "$after" ] && echo changed)"

  WORKTREE_TREE=''
  : > "web-components/src/$probe"; WORKTREE_TREE=''; after=$(fingerprint hlint); rm -f "web-components/src/$probe"
  assert "unrelated change keeps fp" same "$([ "$before" = "$after" ] && echo same)"

  WORKTREE_TREE=''
  before=$(fingerprint ui-tests)
  : > "static/public/assets/js/thirdparty/$probe"; WORKTREE_TREE=''; after=$(fingerprint ui-tests); rm -f "static/public/assets/js/thirdparty/$probe"
  assert "vendored parser change moves UI fp" changed "$([ "$before" != "$after" ] && echo changed)"

  WORKTREE_TREE=''
  before=$(fingerprint integration-tests)
  : > "scripts/baseline-agent-migrations-$probe.py"; WORKTREE_TREE=''; after=$(fingerprint integration-tests); rm -f "scripts/baseline-agent-migrations-$probe.py"
  assert "baseline adoption change moves integration fp" changed "$([ "$before" != "$after" ] && echo changed)"

  : > "web-components/$probe.bun-build"; WORKTREE_TREE=''
  after=$(git ls-tree "$(worktree_tree)" -- "web-components/$probe.bun-build")
  rm -f "web-components/$probe.bun-build"
  assert "Bun build artifact excluded from source snapshot" "" "$after"

  # The two ways this job silently loses ~35 minutes. Both are one-line edits
  # elsewhere in the repo that nothing else would catch.
  #
  # 1. test-dev must stay gated. `build-type: Custom` makes cabal build EVERY
  #    test suite in the package when asked for one, so an ungated test-dev puts
  #    src/ + every integration spec (210 modules) in front of the doctests.
  assert "test-dev is flag-gated" yes \
    "$(grep -q 'flag(devtest)' monoscope.cabal && echo yes)"
  assert "ordinary builds skip the duplicate GHCi test target" False \
    "$(awk '/^flag devtest$/ {f=1} f && /default:/ {print $2; exit}' monoscope.cabal)"
  assert "the live test watcher enables test-dev" yes \
    "$(grep -q 'repl monoscope:test:test-dev -fdevtest' Makefile && echo yes)"
  assert "cabal flags pass -f-devtest" yes \
    "$(printf '%s' "$CABAL_FLAGS" | grep -q -- '-f-devtest' && echo yes)"
  # 2. The deps image must pre-build BOTH ways. `profiling: True` is part of a
  #    dependency's store hash, so a prof-only image leaves `cabal build all`
  #    with an empty store and all ~434 deps recompile in-job.
  assert "deps image builds both ways" 2 \
    "$(grep -c 'cabal build --only-dependencies all' Dockerfile.deps)"

  # A typo in an input path is invisible — git silently matches nothing — and
  # silently narrows what the check depends on, which is how an untested change
  # ships. Every declared path must exist.
  local p missing=''
  for p in $(expand_inputs "$PATHSET_meta $(for c in $(checks_all); do check_inputs "$c"; echo; done | tr '\n' ' ')" | tr ' ' '\n' | sort -u); do
    [ -e "$p" ] || missing="$missing $p"
  done
  assert "every declared input path exists" "" "$missing"

  # Pinning is what survives a step that rewrites the tree mid-run.
  WORKTREE_TREE=''
  before=$(fingerprint hlint)
  local CI_FINGERPRINTS_PATH
  CI_FINGERPRINTS_PATH=$(mktemp -t ci-selftest-fingerprints.XXXXXX)
  pin_fingerprints hlint
  assert "unchanged inputs can be attested" yes "$(inputs_unchanged hlint && echo yes)"
  : > "src/$probe"; WORKTREE_TREE=''; after=$(fingerprint hlint)
  assert "changed inputs cannot be attested" no "$(inputs_unchanged hlint && echo yes || echo no)"
  rm -f "src/$probe"
  unset CI_FINGERPRINTS; rm -f "$CI_FINGERPRINTS_PATH"
  assert "pinned fp survives tree change" "$before" "$after"

  assert "ref roundtrip caps" 'ghc pg' \
    "$(printf '%s' "$(attest_ref x deadbeef 'ghc pg')" | cut -d/ -f7 | tr '.' ' ')"
  assert "ref roundtrip check" x "$(printf '%s' "$(attest_ref x deadbeef 'ghc')" | cut -d/ -f4)"
  assert "ref roundtrip fp" deadbeef "$(printf '%s' "$(attest_ref x deadbeef 'ghc')" | cut -d/ -f5)"

  # deploy/image records reuse the attestation ref shape, so `deployed` can
  # answer from ref names alone — same one-ls-remote property as the checks.
  assert "deploy ref sha"  deadbeef "$(printf '%s' "$(attest_ref deploy deadbeef caprover monoscope)" | cut -d/ -f5)"
  assert "deploy ref app"  monoscope "$(printf '%s' "$(attest_ref deploy deadbeef caprover monoscope)" | cut -d/ -f6)"
  assert "deploy ref check" deploy "$(printf '%s' "$(attest_ref deploy deadbeef caprover monoscope)" | cut -d/ -f4)"

  # Every subcommand the Makefile and the workflows invoke must exist. A rename
  # here is otherwise found by a failing deploy, at the worst possible moment.
  local sub
  for sub in ship deploy deploy-rollback deploy-status deployed image image-who rollout builder; do
    assert "dispatch has $sub" yes "$(grep -qE "^  $sub\)|^  $sub\b" "$0" && echo yes)"
  done

  [ "$SELFTEST_RC" -eq 0 ] && echo "selftest: all good"
  return $SELFTEST_RC
}

# ----------------------------------------------------------------------------

cmd=${1:-help}; shift || true
case "$cmd" in
  fingerprint) cmd_fingerprint "$@" ;;
  caps)        detect_caps; echo ;;
  gate)        cmd_gate "$@" ;;
  run)         cmd_run "$@" ;;
  body)        run_body "$@" ;;
  attest)      cmd_attest "$@" ;;
  publish)     cmd_publish "$@" ;;
  local)       cmd_local "$@" ;;
  shell)       cmd_shell ;;
  down)        cmd_down ;;
  clean)       cmd_clean ;;
  image)       cmd_image "$@" ;;
  image-who)   cmd_image_who "$@" ;;
  rollout)     cmd_rollout "$@" ;;
  deploy)      cmd_deploy "$@" ;;
  deploy-rollback) cmd_deploy "${1:?rollback needs a SHA}" rollback ;;
  deploy-status) cmd_deploy_status ;;
  deploy-worker) cmd_deploy_worker "$@" ;;
  worker-restart) caprover_env; [ -n "${IMPACT_WORKER_HOST:-}" ] || die "IMPACT_WORKER_HOST is unset"; ssh -o BatchMode=yes "$IMPACT_WORKER_HOST" sudo bash -s restart < scripts/ci/worker-follow.sh ;;
  worker-follow-install) cmd_worker_follow_install ;;
  image-follow-install) cmd_image_follow_install ;;
  image-follow-uninstall) cmd_image_follow_uninstall ;;
  deployed)    cmd_deployed "$@" ;;
  ship)        cmd_ship "$@" ;;
  builder)     cmd_builder "$@" ;;
  gc)          cmd_gc "$@" ;;
  selftest)    cmd_selftest ;;
  checks)      checks_all ;;
  *)           sed -n '2,30p' "$0" | sed 's/^# \{0,1\}//' ;;
esac
