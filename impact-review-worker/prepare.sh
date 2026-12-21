#!/bin/bash
# Warms a repository's build at a review's or fix's base in the guest, for whatever stack it uses, the
# same way for every repository. Dependencies come from the package registries the sandbox allows;
# build output stays in the checkout's ignored directories (dist-newstyle/, target/, node_modules/,
# .venv/) and toolchains in the agent's home, and tests are built too, so a fix's regression test and
# the review's proofs compile only the change. A stack whose tools are missing or whose build fails is
# skipped: that base just starts cold.
set -u
export CARGO_HOME=$HOME/.cargo COREPACK_ENABLE_DOWNLOAD_PROMPT=0
try() {
  echo "== $*"
  "$@" || { echo "!! $1 failed; work at this base starts cold"; if [ -d /run/proof-cache ]; then touch /run/proof-cache/failed; fi; }
}
has() { command -v "$1" >/dev/null; }

# dist-newstyle and target live on the private disk saved alongside this checkpoint.
if [ -d /run/proof-cache ]; then
  for output in dist-newstyle target; do
    if [ ! -e "$output" ] && [ ! -L "$output" ] && git -c safe.directory='*' check-ignore -q "$output"; then
      ln -s "/run/proof-build/$output" "$output"
    fi
  done
fi

# Toolchain versions the repository pins; later steps run on them.
for pin in .tool-versions mise.toml .mise.toml .config/mise.toml .nvmrc .node-version .python-version .ruby-version .go-version .java-version; do
  [ -f "$pin" ] && has mise && { try mise install && eval "$(mise env -s bash)"; break; }
done

# Only reuse standalone registry installs. Workspaces, local dependencies and lifecycle
# hooks can depend on source outside the lockfile. Always rerun the application's build.
npm_key() {
  [ ! -f .npmrc ] && [ ! -f npm-shrinkwrap.json ] && [ ! -f binding.gyp ] || return 1
  node -e '
    const read = require("node:fs").readFileSync;
    const pkg = JSON.parse(read("package.json")), lock = JSON.parse(read("package-lock.json"));
    if (!lock.packages || pkg.workspaces || ["preinstall", "install", "postinstall", "prepublish", "preprepare", "prepare", "postprepare"].some(k => pkg.scripts?.[k])
        || Object.values(lock.packages).some(p => p.link || p.resolved?.startsWith("file:"))) process.exit(1);
    const hash = require("node:crypto").createHash("sha256");
    for (const file of ["package.json", "package-lock.json", "node_modules/.package-lock.json"])
      hash.update(read(file));
    console.log(hash.update(JSON.stringify([process.version, process.argv[1], process.env.NODE_ENV])).digest("hex"));
  ' "$(npm --version)"
}

npm_install() {
  local stamp=node_modules/.monoscope-install key
  if [ -f "$stamp" ] && key=$(npm_key 2>/dev/null) && [ "$key" = "$(cat "$stamp")" ] &&
      npm ls --all --offline >/dev/null 2>&1; then return; fi
  rm -f "$stamp"
  echo "== npm ci"
  npm ci --prefer-offline --no-audit --no-fund || return 1
  if [ -f node_modules/.package-lock.json ] && key=$(npm_key 2>/dev/null); then echo "$key" > "$stamp"; fi
}

# Every package.json at the root and up to two levels down, installed with the package manager its lockfile
# names (pnpm and yarn through corepack, at the version packageManager pins; pnpm over yarn over npm). A nested
# package.json without a lockfile is a workspace member its root already installed.
while IFS= read -r dir; do
  (
    cd "$dir" || exit
    if [ -f pnpm-lock.yaml ]; then try pnpm install --frozen-lockfile; run=(pnpm run)
    elif [ -f yarn.lock ]; then
      if [ -f .yarnrc.yml ]; then try yarn install --immutable; else try yarn install --frozen-lockfile; fi; run=(yarn run)
    elif [ -f package-lock.json ]; then try npm_install; run=(npm run)
    elif [ "$dir" = . ] && has npm; then try npm install; run=(npm run)
    else exit
    fi
    grep -q '"build":' package.json && try "${run[@]}" build
  )
done < <(find . -maxdepth 3 \( -name node_modules -o -name vendor -o -name .venv \) -prune -o -name package.json -exec dirname {} \; | sort)

if { [ -f cabal.project ] || compgen -G '*.cabal' >/dev/null; } && has cabal; then
  # Template Haskell often embeds built assets (Talstack hashes its Tailwind output), so build them first.
  for target in css assets frontend; do [ -f Makefile ] && grep -q "^$target:" Makefile && try make "$target"; done
  # The configuration lives in cabal.project.local, not on the command line, so any later plain
  # `cabal build`/`cabal test` here (the agent's checks) reuses this build instead of reconfiguring;
  # written only where the repository ignores it, so the tracked tree stays as reviewed. No
  # .ghc.environment file: writing it needs /workspace itself, which the fix's lock keeps read-only.
  # jobs/semaphore are pinned: their CPU-count defaults reach GHC's flags, and the agent's VM has fewer
  # CPUs than this one, so every package read as "configuration changed" and rebuilt from scratch.
  flags=(--enable-tests --ghc-options=-O0)
  config=$'tests: True\noptimization: False\nwrite-ghc-environment-files: never\njobs: 2\nsemaphore: False'
  if [ ! -e cabal.project.local ] && [ ! -L cabal.project.local ] && git -c safe.directory='*' check-ignore -q cabal.project.local; then
    printf '%s\n' "$config" > cabal.project.local
  fi
  # The head and resumed builds inherit the base's file. Extra flags here would invalidate it.
  if [ -f cabal.project.local ] && printf '%s\n' "$config" | cmp -s - cabal.project.local; then flags=(); fi
  # Refreshing an unpinned index can replace the guest's prebuilt dependencies.
  build=(cabal build all ${flags[@]+"${flags[@]}"})
  # Only reuse an update for a single fixed Hackage timestamp and a complete plan.
  stamp=$HOME/.monoscope-cabal-index
  index=$(grep -Eih '^[[:space:]]*(index-state|import)[[:space:]]*:' cabal.project{,.local,.freeze} 2>/dev/null)
  pin='^index-state:[[:blank:]]+(hackage\.haskell\.org[[:blank:]]+)?[0-9-]+T[0-9:]+Z$'
  if [[ -n $index && ( ! $index =~ $pin || ! -f $stamp || $index != "$(cat "$stamp")" ) ]] ||
      ! plan=$("${build[@]}" --dry-run 2>&1) || [[ $plan == *"requires download"* ]]; then
    refresh_index() {
      rm -f "$stamp"
      cabal update && printf '%s\n' "$index" > "$stamp"
    }
    try refresh_index
  fi
  try "${build[@]}"
elif [ -f stack.yaml ] && has stack; then try stack build --test --no-run-tests --fast
fi

# Independent services in a monorepo. A workspace member without its own lock uses its parent's cache.
warm_service() {
  if [ -f Cargo.toml ] && { [ "$1" = . ] || [ -f Cargo.lock ]; } && has cargo; then
    # nextest also needs Cargo metadata for dependencies outside the build target.
    if [ -f .config/nextest.toml ] && has cargo-nextest; then
      try cargo nextest run --no-run --locked
    else
      try cargo test --no-run --locked
    fi
  fi
  [ -f go.mod ] && has go && try go test -run '^$' ./...

  if [ -f uv.lock ] && has uv; then try uv sync --locked --all-extras
  elif [ -f poetry.lock ] && has poetry; then try poetry install --no-interaction
  elif { [ "$1" = . ] || [ -f requirements.txt ]; } && has python3 && { [ -f requirements.txt ] || [ -f pyproject.toml ] || [ -f setup.py ]; }; then
    try python3 -m venv .venv
    [ -f requirements.txt ] && try .venv/bin/pip install -r requirements.txt
    [ -f requirements-dev.txt ] && try .venv/bin/pip install -r requirements-dev.txt
    { [ -f pyproject.toml ] || [ -f setup.py ]; } && try .venv/bin/pip install -e .
  fi

  if [ -f pom.xml ]; then
    if [ -x ./mvnw ]; then try ./mvnw -q -B test-compile; elif has mvn; then try mvn -q -B test-compile; fi
  elif { [ -f build.gradle ] || [ -f build.gradle.kts ]; }; then
    if [ -x ./gradlew ]; then try ./gradlew --no-daemon testClasses; elif has gradle; then try gradle --no-daemon testClasses; fi
  fi

  [ -f Gemfile ] && has bundle && try bundle install
}

# The services the repository's manifests name, installed into the checkpoint now so every proof's
# `proof-service start` starts them instead of downloading them again on each side.
manifests=$(find . -maxdepth 3 \( -name node_modules -o -name vendor -o -name .venv -o -name target -o -name .git \) -prune -o -type f \
  \( -name 'docker-compose*.y*ml' -o -name 'compose*.y*ml' -o -name '.env*' -o -name '*.cabal' -o -name package.json -o -name 'requirements*.txt' \
  -o -name pyproject.toml -o -name Cargo.toml -o -name go.mod -o -name Gemfile \) -print)
if [ -n "$manifests" ] && has proof-service; then
  for service in 'postgres:postgres|libpq|psycopg|hasql' 'mysql:mysql' 'redis:redis' 'mongodb:mongo' 'minio:minio'; do
    action=bin
    if [ "${service%%:*}" = postgres ] && [ -f /opt/proof-kit/seed.sh ]; then action=warm; fi
    printf '%s\n' "$manifests" | tr '\n' '\0' | xargs -0 grep -qiE "${service#*:}" 2>/dev/null && try proof-service "$action" "${service%%:*}"
  done
fi

warm_service .
while IFS= read -r dir; do
  (cd "$dir" && warm_service "$dir")
done < <(find . -maxdepth 3 \( -name vendor -o -name node_modules -o -name .venv -o -name target -o -name .git \) -prune -o \
  \( -name go.mod -o -name Cargo.lock -o -name uv.lock -o -name poetry.lock -o -name requirements.txt -o -name gradlew -o -name pom.xml -o -name Gemfile \) \
  -exec dirname {} \; | sort -u | grep -v '^\.$')
if [ -d /run/proof-cache ] && [ ! -e /run/proof-cache/failed ]; then touch /run/proof-cache/clean; fi
exit 0
