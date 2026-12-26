#!/usr/bin/env bash
# Registry artifacts are keyed by source tree and immutable amd64 base images.
set -euo pipefail
IMAGE=${MONOSCOPE_IMAGE:-ghcr.io/monoscope-tech/monoscope}
REMOTE=${CI_ATTEST_REMOTE:-origin}

die() { echo "release: $*" >&2; exit 1; }
output() { [ -z "${GITHUB_OUTPUT:-}" ] || printf '%s=%s\n' "$1" "$2" >> "$GITHUB_OUTPUT"; }
sha256() { if command -v sha256sum >/dev/null 2>&1; then sha256sum | cut -d' ' -f1; else shasum -a 256 | cut -d' ' -f1; fi; }
registry_digest() {
  docker buildx imagetools inspect "$1" --format '{{.Manifest.Digest}}'
}
# Tags are mutable and labels are whatever the pusher wrote, so promotion trusts only a digest signed,
# naming the source tree it was built from, by the Mac builder's cosign key or keylessly by a master run
# of this repository. A reusable workflow's certificate names the called file and ref, which any branch
# can call @master; only the workflow-repository/ref claims name the calling run.
PUBKEY=${COSIGN_PUBLIC_KEY:-scripts/ci/cosign.pub}
need_cosign() {
  command -v cosign >/dev/null || die "cosign is not installed; images are signed and verified with it (docs/local-ci.md)"
  [ -f "$PUBKEY" ] || die "$PUBKEY is missing; commit the builder's cosign public key before promoting images (docs/local-ci.md)"
}
verify() { # image digest [tree] [workflow] [annotation] — any builder signature when tree is omitted
  need_cosign
  cosign verify --key "$PUBKEY" ${3:+-a "io.monoscope.source-tree=$3"} ${5:+-a "$5"} "$1@$2" >/dev/null 2>&1 ||
    cosign verify --certificate-oidc-issuer https://token.actions.githubusercontent.com \
      --certificate-identity "https://github.com/monoscope-tech/monoscope/.github/workflows/${4:-production-image}.yml@refs/heads/master" \
      --certificate-github-workflow-repository monoscope-tech/monoscope --certificate-github-workflow-ref refs/heads/master \
      ${3:+-a "io.monoscope.source-tree=$3"} ${5:+-a "$5"} "$1@$2" >/dev/null ||
    { echo "release: $1@$2 carries no builder signature${3:+ for tree $3}" >&2; return 1; }
}
# What a --metadata-file says was pushed: buildx build writes the digest, imagetools create the descriptor.
pushed_digest() {
  node -p 'const m = JSON.parse(require("node:fs").readFileSync(process.argv[1], "utf8")); m["containerimage.digest"] ?? m["containerimage.descriptor"].digest' "$1"
}
DEPS=ghcr.io/monoscope-tech/monoscope-deps
# Every build base and CI container: an explicit operator pin, else monoscope-deps:latest only if master's
# deps-image run signed it.
deps_image() {
  local digest
  if [ -n "${MONOSCOPE_DEPS_IMAGE:-}" ]; then
    [[ "$MONOSCOPE_DEPS_IMAGE" =~ ^ghcr\.io/monoscope-tech/monoscope-deps@sha256:[a-f0-9]{64}$ ]] || die "MONOSCOPE_DEPS_IMAGE must name an immutable monoscope-deps digest"
    echo "$MONOSCOPE_DEPS_IMAGE"
    return
  fi
  digest=$(registry_digest "$DEPS:latest") && verify "$DEPS" "$digest" "" deps-image && echo "$DEPS@$digest"
}
# Everything at HEAD that decides what Dockerfile.deps installs. The layer cache
# alone cannot spare a rebuild: it shares 10GB with every open PR's build cache and is evicted first.
deps_inputs() {
  local f
  { echo monoscope-deps-v1
    git ls-files -s -- Dockerfile.deps scripts/ci/dep-manifests.awk 'cabal.project*' proto/Setup.hs proto/opentelemetry \
      package.json package-lock.json web-components/package.json web-components/package-lock.json \
      e2e/package.json e2e/package-lock.json LICENSE static/public/assets/deps/world-110m.json \
      'web-components/src/chart-*.ts' web-components/src/{analytics,colorMapping,geomap,stat-value}.ts
    git ls-files -- '*.cabal' | while read -r f; do echo "$f"; awk -f scripts/ci/dep-manifests.awk "$f"; done; } | sha256
}
# Whether master's deps-image run already built :latest from these inputs.
deps_current() {
  local digest
  digest=$(registry_digest "$DEPS:latest") && verify "$DEPS" "$digest" "" deps-image "io.monoscope.deps-inputs=$(deps_inputs)"
}
# deps-image.yml's index over the digests its own arch builds pushed; their tags stay writable until this signs.
deps_manifest() { # sha amd64-digest arm64-digest
  local metadata digest
  [[ "$2 $3" =~ ^sha256:[a-f0-9]{64}\ sha256:[a-f0-9]{64}$ ]] || die "deps-manifest needs both arch build digests"
  metadata=$(mktemp -t monoscope-deps.XXXXXX)
  trap 'rm -f "$metadata"' EXIT
  docker buildx imagetools create --metadata-file "$metadata" -t "$DEPS:$1" "$DEPS@$2" "$DEPS@$3"
  digest=$(pushed_digest "$metadata")
  sign "$DEPS" "$digest" "$(git rev-parse "$1^{tree}")" -a "io.monoscope.deps-inputs=$(deps_inputs)"
  # Only once signed: a build that read :latest before its signature failed a0c81d4d6's deploy.
  docker buildx imagetools create --prefer-index=false -t "$DEPS:latest" "$DEPS@$digest"
  rm -f "$metadata"
  trap - EXIT
}
COSIGN_KEY=${COSIGN_KEY:-$HOME/.config/monoscope/cosign.key}
export COSIGN_PASSWORD=${COSIGN_PASSWORD-} # the builder key has no password and launchd builds have no TTY to prompt on
need_signing_key() {
  need_cosign
  [ -n "${GITHUB_ACTIONS:-}" ] || case "$COSIGN_KEY" in env://*) ;; *) [ -f "$COSIGN_KEY" ] || die "no cosign signing key at $COSIGN_KEY (set COSIGN_KEY; docs/local-ci.md)" ;; esac
}
sign() { # image digest tree; keyless on GitHub Actions, where the job's OIDC token is the identity
  [ -n "${GITHUB_ACTIONS:-}" ] || set -- "$@" --key "$COSIGN_KEY"
  cosign sign --yes "${@:4}" -a "io.monoscope.source-tree=$3" "$1@$2" >&2
}
# The digest (given, or behind the commit or tree tag) the builder signed for the commit's tree.
verified_digest() { # sha [digest]
  local tree digest
  tree=$(git rev-parse "$1^{tree}")
  for digest in ${2:-$(registry_digest "$IMAGE:$1" 2>/dev/null) $(registry_digest "$IMAGE:tree-$tree" 2>/dev/null)}; do
    verify "$IMAGE" "$digest" "$tree" && { echo "$digest"; return; }
  done
  die "refusing to promote $1: no image signed by the builder for tree $tree"
}
# Trees of master's commits after $1, newest first; fails unless $1 is on master. A plain fetch
# stops at $1 even in CI's depth-1 checkout; --depth here would make a developer's clone shallow.
newer_trees() {
  git fetch -q "$REMOTE" master 2>/dev/null && git merge-base --is-ancestor "$1" FETCH_HEAD || return 1
  git log --format=%T "$1..FETCH_HEAD"
}
# The image this tree already has, if any. Returns 1 when it must be built, or 2 when a newer master
# commit has an image, since that commit's run deploys. Never hand off to a newer push without one:
# the commit being built was then superseded before its image landed, every time.
find_image() { # sha tree
  local trees t
  registry_digest "$IMAGE:$1" 2>/dev/null || registry_digest "$IMAGE:tree-$2" 2>/dev/null && return
  if [ "${GITHUB_REF:-}" = refs/heads/master ] && trees=$(newer_trees "$1"); then
    for t in $trees; do
      registry_digest "$IMAGE:tree-$t" >/dev/null 2>&1 || continue
      echo "release: $1 is superseded by a newer master commit with an image; its run deploys" >&2
      return 2
    done
  fi
  return 1
}

# Production only moves forward along master: $1 must be on it, and :latest (promoted by every
# deploy but a rollback) must not already be a newer commit. An older commit may still deploy
# while newer ones wait for their image; commits sharing $1's tree are the same image.
current_master() {
  local trees latest own t
  trees=$(newer_trees "$1") || die "cannot verify $1 is on master"
  latest=$(registry_digest "$IMAGE:latest") || die "cannot read $IMAGE:latest"
  own=$(git rev-parse "$1^{tree}")
  for t in $trees; do
    [ "$t" = "$own" ] || [ "$(registry_digest "$IMAGE:tree-$t" 2>/dev/null)" != "$latest" ] || die "$1 is stale; latest is already newer tree $t"
  done
}

require_local_context() {
  local endpoint
  [ -z "${GITHUB_ACTIONS:-}" ] || die "this image is built on the Mac"
  [ "$(uname -s)" = Darwin ] || die "production image generation requires the Mac's local OrbStack builder"
  [ "${DOCKER_CONTEXT:-}" = orbstack ] || die "set DOCKER_CONTEXT=orbstack for local image generation"
  [ "${MONOSCOPE_BUILDER:-}" = monoscope-local-amd64 ] || die "set MONOSCOPE_BUILDER=monoscope-local-amd64; remote builders and fallback builds are prohibited"
  endpoint=$(docker context inspect orbstack --format '{{.Endpoints.docker.Host}}') || die "cannot inspect the local OrbStack context"
  case "$endpoint" in unix:///*) ;; *) die "the OrbStack context must use a local Unix socket" ;; esac
}

require_local_builder() {
  local endpoints
  require_local_context
  endpoints=$(docker buildx inspect "$MONOSCOPE_BUILDER" | awk '$1 == "Endpoint:" {print $2}') || die "local builder is unavailable; follow docs/local-ci.md"
  [ "$endpoints" = orbstack ] || die "the local builder must have exactly one node using the orbstack endpoint"
}

result() { output digest "$digest"; output fingerprint "$fingerprint"; printf '%s@%s\n' "$IMAGE" "$digest"; }
# CI's lookup of an existing image, retagged for the commit, into the caller's digest; empty when there is none.
resolve() { # sha tree
  local found=0 fingerprint
  digest=$(find_image "$1" "$2") || found=$?
  [ "$found" != 2 ] || die "not building $1: a newer master commit's image deploys instead"
  [ "$found" = 0 ] || { digest=; return 0; }
  fingerprint=$(docker buildx imagetools inspect "$IMAGE@$digest" --format '{{json .Image}}' | node -e '
    let input = "";
    process.stdin.on("data", chunk => input += chunk);
    process.stdin.on("end", () => {
      const image = JSON.parse(input), labels = image.config?.Labels ?? {};
      if (image.os !== "linux" || image.architecture !== "amd64") throw Error("image platform must be linux/amd64");
      if (labels["io.monoscope.source-tree"] !== process.argv[1]) throw Error("image source tree does not match checkout");
      const fingerprint = labels["io.monoscope.build-inputs"];
      if (!/^[a-f0-9]{64}$/.test(fingerprint ?? "")) throw Error("image build provenance is missing");
      console.log(fingerprint);
    });
  ' "$2") || die "cannot verify production image"
  verify "$IMAGE" "$digest" "$2" || die "refusing unsigned production image $IMAGE@$digest"
  docker buildx imagetools create --prefer-index=false -t "$IMAGE:$1" "$IMAGE@$digest"
  result
}

# This build's dist-newstyle for the next one. A cache is executable input, and any GH_TOKEN holder can write
# the tag, so builds take only a digest that master's image workflow (or the Mac's key) signed.
COMPILE_CACHE=$IMAGE-compile-cache
compile_cache() { # that digest, or nothing: compile everything
  local digest
  if digest=$(registry_digest "$COMPILE_CACHE:latest" 2>/dev/null) && verify "$COMPILE_CACHE" "$digest"; then echo "$COMPILE_CACHE@$digest"
  else echo "release: no signed compile cache; compiling everything" >&2; fi
}
publish_compile_cache() { # the image build's own flags; its layers are reused, so this only exports
  local cache
  git archive "$sha" | docker buildx build "$@" --target compile-cache-out \
    --output "type=image,name=$COMPILE_CACHE:$sha,push=true,compression=zstd" - &&
    cache=$(pushed_digest "$metadata") && sign "$COMPILE_CACHE" "$cache" "$tree" &&
    docker buildx imagetools create --prefer-index=false -t "$COMPILE_CACHE:latest" "$COMPILE_CACHE@$cache"
}

build() {
  local sha tree deps runtime fingerprint digest='' metadata cache
  sha=$(git rev-parse "${1:-HEAD}^{commit}")
  [ "$sha" = "$(git rev-parse HEAD)" ] || die "requested revision does not match checkout"
  [ -z "$(git status --porcelain)" ] || die "working tree is dirty"
  tree=$(git rev-parse 'HEAD^{tree}')
  if [ -n "${GITHUB_ACTIONS:-}" ]; then
    resolve "$sha" "$tree"
    [ -z "$digest" ] || return 0
  fi
  deps=$(deps_image)
  runtime="debian@$(registry_digest debian:12-slim)"
  fingerprint=$(printf 'monoscope-image-v1\nlinux/amd64\n%s\n%s\n%s\n' "$tree" "$deps" "$runtime" | sha256)
  need_signing_key
  if digest=$(registry_digest "$IMAGE:inputs-$fingerprint") && verify "$IMAGE" "$digest" "$tree"; then
    echo "Reusing $IMAGE@$digest for tree $tree" >&2
    # Alias the merge SHA without modifying the image's build revision/provenance.
    docker buildx imagetools create --prefer-index=false -t "$IMAGE:$sha" -t "$IMAGE:tree-$tree" "$IMAGE@$digest"
  else
    # No build imports a registry layer cache: any GH_TOKEN holder, PR code included, can write one.
    set --
    if [ -n "${GITHUB_ACTIONS:-}" ]; then
      echo "release: no image for $sha; building on the runner" >&2
    else
      require_local_builder
      set -- --builder "$MONOSCOPE_BUILDER"
    fi
    metadata=$(mktemp -t monoscope-image.XXXXXX)
    trap 'rm -f "$metadata"' EXIT
    cache=$(compile_cache)
    set -- "$@" ${cache:+--build-context "compile-cache=docker-image://$cache"} --platform linux/amd64 -f Dockerfile --build-arg "DEPS_IMAGE=$deps" --metadata-file "$metadata" --provenance=false
    git archive "$sha" | docker buildx build "$@" --build-arg "RUNTIME_IMAGE=$runtime" \
      --build-arg "GIT_HASH=$sha" --build-arg "GIT_COMMIT_DATE=$(git show -s --format=%cI HEAD)" \
      --label "org.opencontainers.image.revision=$sha" \
      --label "org.opencontainers.image.source=https://github.com/monoscope-tech/monoscope" \
      --label "io.monoscope.builder=${GITHUB_ACTOR:-$(git config user.name)}" \
      --label "io.monoscope.source-tree=$tree" --label "io.monoscope.build-inputs=$fingerprint" \
      --push -t "$IMAGE:inputs-$fingerprint" -t "$IMAGE:$sha" -t "$IMAGE:tree-$tree" -
    digest=$(pushed_digest "$metadata")
    sign "$IMAGE" "$digest" "$tree"
    # Losing the cache only costs the next build time, so it never fails this one.
    [ -z "${GITHUB_ACTIONS:-}" ] || publish_compile_cache "$@" || echo "::warning::the compile cache was not published" >&2
    rm -f "$metadata"
    trap - EXIT
  fi
  result
}

# Builds every stage a deploy ships (the worker image contains the server) and publishes nothing.
check() {
  local deps cache
  deps=$(deps_image)
  cache=$(compile_cache)
  git archive HEAD | docker buildx build ${cache:+--build-context "compile-cache=docker-image://$cache"} --platform linux/amd64 -f Dockerfile \
    --build-arg "DEPS_IMAGE=$deps" --target impact-worker --output type=cacheonly -
}

# What the proof worker runs: the server's code and the worker's own layers. The frontend, static
# assets, tests, docs and CI scripts are not in it, so a merge touching only those reuses the last
# worker image, and the host (worker-follow.sh) sees the same inputs and does not restart it.
WORKER=$IMAGE-impact-worker
WORKER_PATHS=(src shared cli proto app package.yaml hpack-includes monoscope.cabal cabal.project cabal.project.freeze Dockerfile impact-review-worker scripts/cli-bin.sh scripts/package-cli.sh scripts/check-cli-linkage.sh)
worker_inputs() { # sha deps runtime
  { printf 'monoscope-worker-v1\n%s\n%s\n' "$2" "$3"
    for p in "${WORKER_PATHS[@]}"; do printf '%s %s\n' "$p" "$(git rev-parse -q --verify "$1:$p" || echo absent)"; done; } | sha256
}

# The proof worker takes the server build from the production image by digest, so only its own layers
# build, and only when its inputs changed; otherwise this tree is tagged onto the existing image.
worker() {
  local sha tree deps runtime fingerprint digest server metadata
  sha=$(git rev-parse "$1^{commit}")
  tree=$(git rev-parse "$sha^{tree}")
  need_signing_key
  deps=$(deps_image)
  runtime="debian@$(registry_digest debian:12-slim)"
  fingerprint=$(worker_inputs "$sha" "$deps" "$runtime")
  # Workers are only built on the Mac, and the key binds the inputs the mutable tag claims.
  if digest=$(registry_digest "$WORKER:inputs-$fingerprint" 2>/dev/null) &&
    cosign verify --key "$PUBKEY" -a "io.monoscope.worker-inputs=$fingerprint" "$WORKER@$digest" >/dev/null 2>&1; then
    echo "Reusing $WORKER@$digest: no worker inputs changed" >&2
    docker buildx imagetools create --prefer-index=false -t "$WORKER:$sha" -t "$WORKER:tree-$tree" "$WORKER@$digest"
  else
    require_local_builder
    server=$(verified_digest "$sha")
    metadata=$(mktemp -t monoscope-worker.XXXXXX)
    trap 'rm -f "$metadata"' EXIT
    git archive "$sha" | docker buildx build --builder "$MONOSCOPE_BUILDER" --platform linux/amd64 -f Dockerfile --target impact-worker \
      --build-context "server=docker-image://$IMAGE@$server" \
      --build-arg "DEPS_IMAGE=$deps" --build-arg "RUNTIME_IMAGE=$runtime" --build-arg "GIT_HASH=$sha" \
      --label "org.opencontainers.image.revision=$sha" --label "io.monoscope.source-tree=$tree" --label "io.monoscope.worker-inputs=$fingerprint" \
      --metadata-file "$metadata" --provenance=false --push -t "$WORKER:inputs-$fingerprint" -t "$WORKER:$sha" -t "$WORKER:tree-$tree" -
    digest=$(pushed_digest "$metadata")
    rm -f "$metadata"
    trap - EXIT
  fi
  # Signed for this tree even when reused: worker-follow accepts only a worker signed for production's tree.
  sign "$WORKER" "$digest" "$tree" -a "io.monoscope.worker-inputs=$fingerprint"
}

case "${1:-}" in
  build) shift; build "$@" ;;
  check) check ;;
  worker) worker "$2" ;;
  deps-image) deps=$(deps_image); output image "$deps"; echo "$deps" ;;
  deps-current) deps_current ;;
  deps-manifest) deps_manifest "$2" "${3:-}" "${4:-}" ;;
  worker-inputs) worker_inputs "$(git rev-parse "$2^{commit}")" "${3:-deps}" "${4:-runtime}" ;;
  local-context) require_local_context ;;
  local-builder) require_local_builder ;;
  current-master) current_master "$2" ;;
  on-master) newer_trees "$(git rev-parse "$2^{commit}")" >/dev/null || die "$2 is not on master" ;;
  verified) verified_digest "$2" "${3:-}" ;;
  latest)
    current_master "$2"
    digest=$(verified_digest "$2" "$3")
    docker buildx imagetools create --prefer-index=false -t "$IMAGE:latest" "$IMAGE@$digest"
    ;;
  *) die "usage: release.sh build [sha] | check | worker sha | deps-image | deps-current | deps-manifest sha amd64-digest arm64-digest | local-context | local-builder | current-master sha | on-master sha | verified sha [digest] | latest sha digest" ;;
esac
