# Single build stage using pre-built deps image
# Contains: GHC, Node.js, bun, all npm/cabal deps pre-installed, chart-cli pre-built
# A signed digest from release.sh deps-image; the latest tag is writable by any GH_TOKEN holder.
ARG DEPS_IMAGE
ARG RUNTIME_IMAGE=debian:12-slim
FROM ${DEPS_IMAGE} AS dependencies
# The last master build's dist-newstyle: release.sh passes the signed one as this build context. Empty means a cold build.
FROM scratch AS compile-cache
FROM dependencies AS builder
SHELL ["/bin/bash", "-o", "pipefail", "-c"]

# Install system dependencies if not using deps image (no-ops in <0.1s on monoscope-deps)
RUN dpkg -s librdkafka-dev libgrpc-dev libpq-dev libsnappy-dev liblz4-dev libzstd-dev libldap2-dev libsasl2-dev libssl-dev >/dev/null 2>&1 || ( \
  apt-get update && apt-get install -y --no-install-recommends \
    curl ca-certificates lsb-release gnupg \
    libssl-dev librdkafka-dev libsnappy-dev libgrpc-dev \
    libpq-dev libldap2-dev libsasl2-dev liblz4-dev libzstd-dev \
    pkg-config git unzip \
  && rm -rf /var/lib/apt/lists/* \
  )

# Install protoc if not present
RUN which protoc || ( \
  PROTOC_VERSION=29.3 && \
  ARCH=$(dpkg --print-architecture | sed 's/arm64/aarch_64/;s/amd64/x86_64/') && \
  curl -fsSLo /tmp/protoc.zip "https://github.com/protocolbuffers/protobuf/releases/download/v${PROTOC_VERSION}/protoc-${PROTOC_VERSION}-linux-${ARCH}.zip" && \
  unzip -q /tmp/protoc.zip -d /usr/local && \
  rm /tmp/protoc.zip \
  )

# Install postgresql-client if not present
RUN which psql || ( \
  curl -fsSL https://www.postgresql.org/media/keys/ACCC4CF8.asc | gpg --dearmor -o /usr/share/keyrings/postgresql-keyring.gpg && \
  echo "deb [signed-by=/usr/share/keyrings/postgresql-keyring.gpg] http://apt.postgresql.org/pub/repos/apt $(lsb_release -cs)-pgdg main" > /etc/apt/sources.list.d/pgdg.list && \
  apt-get update && apt-get install -y --no-install-recommends postgresql-client-16 \
  )

RUN rm -rf /var/lib/apt/lists/* || true

WORKDIR /build

COPY *.cabal cabal.project* LICENSE README.md auto-instrument-config.toml ./

COPY shared ./shared
COPY cli ./cli
COPY proto ./proto

# Production profiling (Haskell counterpart of timefusion's --features profiling):
# prof-way build with LATE cost centres on monoscope code only — deps are built
# prof-way but with no cost centres, so runtime overhead stays on our
# code. Enables +RTS -p CPU samples and -hc heap censuses (see GHCRTS below).
# The server links only profiled objects; the vanilla pass exists only to run Template Haskell
# splices, so it builds at -O0 (package.yaml's ghc-prof-options restores -O1 for the profiled pass).
# AutoInstrument rules out -fexternal-interpreter, which would drop the vanilla pass entirely.
# -fno-write-ide-info skips .hie generation in production (weeder runs in native CI), cutting
# compile time, disk I/O, and persistent dist cache size across both vanilla and prof passes.
ARG ENABLE_PROF=true
RUN if [ "$ENABLE_PROF" = "true" ]; then \
      printf 'package *\n  profiling: True\n  profiling-detail: none\npackage monoscope\n  profiling-detail: late\n  optimization: False\n  ghc-options: -fno-write-ide-info\npackage monoscope-shared\n  ghc-options: -fno-write-ide-info\npackage monoscope-proto\n  ghc-options: -fno-write-ide-info\n' >> cabal.project.local; \
    else \
      printf 'package monoscope\n  ghc-options: -fno-write-ide-info\npackage monoscope-shared\n  ghc-options: -fno-write-ide-info\npackage monoscope-proto\n  ghc-options: -fno-write-ide-info\n' >> cabal.project.local; \
    fi

# The dependency image is a cache, not the authority for npm versions. Install
# from this checkout's lockfiles in a separately cached layer so new frontend
# dependencies are available without waiting for that image to be rebuilt.
COPY package.json package-lock.json ./
COPY web-components/package.json web-components/package-lock.json ./web-components/
RUN --mount=type=cache,target=/root/.npm \
    npm ci --prefer-offline --no-audit && \
    npm ci --prefix web-components --prefer-offline --no-audit

# Copy source code
COPY package.yaml ./
COPY src ./src
COPY test ./test
COPY app ./app

# Rendering a page enters thousands of small functions, and a cost centre on each costs about a fifth
# of the response time even with the profiler stopped, so the modules that build HTML carry none; their
# cost shows under the caller. The pragma joins line 1 to keep the line numbers our spans report.
RUN if [ "$ENABLE_PROF" = "true" ]; then \
      grep -rlE '^import (qualified )?Lucid' src | grep -vE '^src/(BackgroundJobs|System/Types)\.hs$' | \
        xargs sed -i '1s/^/{-# OPTIONS_GHC -fno-prof-late #-} /'; \
    fi

# Build frontend assets and the PNG renderer from this checkout. The renderer
# in the dependency image is only a cache and may predate chart source changes.
# Pkg.DeriveUtils reads Vite's manifest through Template Haskell. Its object
# can survive in the persistent dist-newstyle cache even though Vite emitted a
# new entry hash, producing HTML that requests a chunk absent from the image.
# Generate a Haskell module whose source content includes the entry filename.
# GHC tracks ordinary imported modules reliably across the persistent cache.
COPY config ./config
COPY static ./static
COPY web-components ./web-components
RUN npx tailwindcss -i ./static/public/assets/css/tailwind.css -o ./static/public/assets/css/tailwind.min.css --minify
WORKDIR /build/web-components
RUN bun build --compile src/chart-cli.ts --outfile /usr/local/bin/chart-cli && \
  NODE_ENV=production npx vite build --mode production --sourcemap false
WORKDIR /build
RUN entry="$(node -p "require('./static/public/assets/web-components/dist/manifest.json')['index.html'].file")" && \
  printf 'module Pkg.AssetManifestFingerprint (assetManifestFingerprint) where\n\nimport Relude (String)\n\nassetManifestFingerprint :: String\nassetManifestFingerprint = "%s"\n' "$entry" \
    > src/Pkg/AssetManifestFingerprint.hs

# Build Haskell executable (dist-newstyle persisted via BuildKit cache mount).
# The binary is located with `cabal list-bin`, not `find … | head -1`: dist-newstyle is a
# persistent cache mount, so find's arbitrary ordering can pick a binary left by an earlier
# build — one compiled against a different static/ tree, which then serves pages referencing
# Vite chunks that aren't in the image (silent 404s for every web component).
# list-bin's stdout is the path, but source-repository-package sync chatter from the
# git SUBPROCESS lands on stdout too and -v0 cannot silence it (it broke the cp twice
# on 2026-09-08) — so keep only the line that is the binary path.
# BodyWrapper holds the viteAssetFile splice that embeds the entry path; its cached
# object can survive with a stale entry (2026-09-08 incident), so evict it and let the
# splice re-read the manifest this build just wrote. One module recompile is noise here.
# DashboardTemplates embeds a directory, and GHC tracks only the files it held when last compiled, not new ones.
# Copying the compile cache keeps the /build/dist-newstyle path and mtimes, so cabal's incremental state holds.
RUN --mount=type=cache,from=dependencies,source=/root/.cabal/store,target=/root/.cabal/store \
    --mount=type=bind,from=compile-cache,target=/compile-cache \
    mkdir -p /build/dist-newstyle && cp -a /compile-cache/. /build/dist-newstyle/ && \
    (command -v hpack >/dev/null && hpack || echo "hpack not installed, using committed monoscope.cabal") && \
    find /build/dist-newstyle \( -name 'BodyWrapper.*' -o -name 'DashboardTemplates.*' \) -delete && \
    find /build/dist-newstyle -path '*/monoscope-0.1.0.0/*/Proto' -type d -exec rm -rf {} + && \
    { cabal build exe:monoscope-server -f-devtest -j --semaphore --ghc-options="+RTS -A128m -n4m -V0 -RTS" || \
      (cabal update && cabal build exe:monoscope-server -f-devtest -j --semaphore --ghc-options="+RTS -A128m -n4m -V0 -RTS"); } && \
    mkdir -p /build/dist && \
    cp "$(cabal list-bin -v0 -f-devtest exe:monoscope-server | grep -a '/monoscope-server$' | tail -n1)" /build/dist/ && \
    entry="$(node -p "require('./static/public/assets/web-components/dist/manifest.json')['index.html'].file")" && \
    { test -f "static/public/assets/web-components/dist/$entry" || \
      { echo "manifest entry $entry does not exist in dist" >&2; exit 1; }; } && \
    { grep -aFq "/public/assets/web-components/dist/$entry" /build/dist/monoscope-server || \
      { echo "server binary was compiled against a different Vite manifest entry" >&2; \
        echo "manifest entry: $entry" >&2; \
        echo "binary embeds:" >&2; \
        grep -aoE '/public/assets/web-components/dist/[^"]{1,80}\.js' /build/dist/monoscope-server | sort -u >&2; \
        exit 1; }; }

FROM scratch AS compile-cache-out
COPY --from=builder /build/dist-newstyle /

# Native CLI objects use their own cache, separate from the profiled server.
# Strip the root package (`.`) from cabal.project so root monoscope.cabal edits
# (e.g. new SQL migrations) never invalidate the CLI layer cache.
FROM dependencies AS impact-cli
WORKDIR /build
COPY cabal.project cabal.project.freeze ./
COPY shared ./shared
COPY cli ./cli
COPY scripts/cli-bin.sh scripts/package-cli.sh scripts/check-cli-linkage.sh ./scripts/
RUN --mount=type=cache,from=dependencies,source=/root/.cabal/store,target=/root/.cabal/store \
    --mount=type=cache,id=monoscope-impact-cli-dist-v2,target=/build/dist-newstyle,sharing=locked \
    sed '/^packages:/s/ \./ /; /^[[:space:]]*proto\/$/d' cabal.project > cabal.project.cli && \
    cabal build --project-file=cabal.project.cli monoscope-cli:exe:monoscope -j --semaphore --ghc-options="-O2 -split-sections -optl-Wl,--gc-sections +RTS -A128m -n4m -V0 -RTS" && \
    scripts/package-cli.sh "$(scripts/cli-bin.sh --project-file=cabal.project.cli --ghc-options="-O2 -split-sections -optl-Wl,--gc-sections +RTS -A128m -n4m -V0 -RTS")" /build/monoscope

FROM node:24-bookworm-slim AS impact-sdk
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
WORKDIR /opt/monoscope/impact-review-worker
COPY impact-review-worker/package.json impact-review-worker/package-lock.json ./
RUN npm ci --omit=dev --ignore-scripts --no-audit --no-fund
COPY impact-review-worker/pi-host.mjs impact-review-worker/jsonl.mjs impact-review-worker/review.mjs impact-review-worker/workspace.mjs impact-review-worker/sandbox.mjs impact-review-worker/standby.mjs impact-review-worker/cache-disk.mjs impact-review-worker/egress.mjs impact-review-worker/prepare.sh ./
COPY impact-review-worker/skills ./skills
COPY impact-review-worker/canaries ./canaries
RUN node --input-type=module -e "await import('./review.mjs'); await import('./pi-host.mjs')" && \
    node --check pi-host.mjs && node --check sandbox.mjs && node --check standby.mjs && \
    test -f skills/superpowers/systematic-debugging/SKILL.md && \
    test -f skills/superpowers/test-driven-development/SKILL.md
ARG GH_VERSION=2.103.0
WORKDIR /tmp
RUN apt-get update && apt-get install -y --no-install-recommends curl ca-certificates && \
    arch="$(dpkg --print-architecture)" && \
    archive="gh_${GH_VERSION}_linux_${arch}.tar.gz" && \
    curl -fsSLO "https://github.com/cli/cli/releases/download/v${GH_VERSION}/${archive}" && \
    curl -fsSLo checksums.txt "https://github.com/cli/cli/releases/download/v${GH_VERSION}/gh_${GH_VERSION}_checksums.txt" && \
    grep " ${archive}$" checksums.txt | sha256sum -c - && \
    tar -xzf "$archive" --strip-components=2 -C /usr/local/bin "gh_${GH_VERSION}_linux_${arch}/bin/gh" && \
    gh pr edit --help | grep -- --attach >/dev/null

# Debian 12's librdkafka 2.0.2 can skip messages when a batch consumer pauses and resumes (fixed in 2.1.0).
# Same soname, so only the runtime changes: the server still compiles against Debian's headers.
FROM scratch AS librdkafka-amd64
ADD --checksum=sha256:2e2c435925de858698bb1b93bac8b08b4a5ba086053439f51265b8f72045e1cd https://packages.confluent.io/clients/deb/pool/main/libr/librdkafka/librdkafka1_2.16.0-1.cflt~deb12_amd64.deb /librdkafka1.deb
FROM scratch AS librdkafka-arm64
ADD --checksum=sha256:221f86c4b3d139a4b3c0eb28d35525e56a46687d99e58b42b0eb643fcd10b1b4 https://packages.confluent.io/clients/deb/pool/main/libr/librdkafka/librdkafka1_2.16.0-1.cflt~deb12_arm64.deb /librdkafka1.deb
# hadolint ignore=DL3006
FROM librdkafka-${TARGETARCH} AS librdkafka

# Default server runtime; VM dependencies are only in the optional target below.
FROM ${RUNTIME_IMAGE} AS runtime
SHELL ["/bin/bash", "-o", "pipefail", "-c"]

# Install runtime dependencies
# Graphics libs needed for @napi-rs/canvas in chart-cli
RUN --mount=from=librdkafka,target=/pkg apt-get update && apt-get install -y --no-install-recommends \
  ca-certificates \
  libgmp10 \
  /pkg/librdkafka1.deb \
  libpq5 \
  libsnappy1v5 \
  liblz4-1 \
  libzstd1 \
  libsasl2-2 \
  libldap-2.5-0 \
  libcairo2 \
  libpango-1.0-0 \
  libpangocairo-1.0-0 \
  libjpeg62-turbo \
  libgif7 \
  fontconfig \
  fonts-dejavu-core \
  && rm -rf /var/lib/apt/lists/*

# Create non-root user
RUN useradd -m -U -u 1000 -s /bin/false monoscope

WORKDIR /opt/monoscope

# --chown on COPY, not a later `chown -R`, which would duplicate every file into another layer.
RUN mkdir -p profiles && chown monoscope:monoscope . profiles

USER 1000:1000

EXPOSE 8080

# Production profiling (binary is built prof-way with late cost centres):
# heap census every 60s (-hc -i60) and CPU cost-centre samples (-p, duty-cycled
# 60s/15min by the cpu-profiler fiber in System.Server) stream to the eventlog,
# flushed every 30s so the samples leading up to an OOM kill survive. -l-a
# disables all other event classes to keep the file small.
# Starts DISABLED: enable after deployment with `docker kill -s USR2 <ctr>`
# (same signal toggles it back off, no restart). Mount ./profiles as a volume
# to keep artifacts across redeploys. Analyze off-host: eventlog2html (heap),
# hs-speedscope (CPU); a .prof is written on clean exit.
ENV GHCRTS="-p -poprofiles/monoscope -l-a --eventlog-flush-interval=30 -hc -i60"

# Liveness of the web listener itself (not just the process): a wedged warp
# accept-loop leaves the container "running" but refusing connections, so Swarm
# keeps routing 1/N of VIP traffic to a black-hole. Probe over bash /dev/tcp —
# the image has no curl/wget. ${PORT:-8080} matches prod (PORT=80) and the
# exposed default.
#
# /ping, NOT /status: this probe's failure action is "kill the container", so it
# must test liveness only. /status runs `select version()`, which makes every
# replica's liveness depend on one shared Postgres — a single DB hiccup fails all
# three probes at once and Swarm kills the whole service. /ping is a pure handler,
# so it still proves the accept loop and handler threads are alive (the thing this
# probe exists to catch) without coupling liveness to a dependency. Dependency
# health belongs in the InfraHealthCheck job, which alerts instead of killing.
HEALTHCHECK --interval=15s --timeout=5s --start-period=90s --retries=3 \
  CMD ["bash","-c","exec 3<>/dev/tcp/127.0.0.1/${PORT:-8080}; printf 'GET /ping HTTP/1.0\\r\\nHost: localhost\\r\\n\\r\\n' >&3; head -1 <&3 | grep -q '200 OK'"]

# Timestamped eventlog per boot: a fixed -ol path would be truncated by the
# restart right after an OOM kill, destroying exactly the samples we want.
# Prune to the newest 5 so a crash-loop can't fill the volume (cf. timefusion's
# prune_old). Command-line RTS opts take precedence over GHCRTS.
ENTRYPOINT ["bash","-c","ls -t profiles/monoscope-*.eventlog 2>/dev/null | tail -n +6 | xargs -r rm -f; exec ./monoscope-server +RTS -olprofiles/monoscope-$(date +%s).eventlog -RTS \"$@\"","--"]

FROM runtime AS server
# Declared in final stages (after impact-tools) so per-commit GIT_HASH never invalidates impact-tools' apt/SDK layers.
ARG GIT_HASH=dev
ARG GIT_COMMIT_DATE=dev
ENV GIT_HASH=$GIT_HASH
ENV GIT_COMMIT_DATE=$GIT_COMMIT_DATE
COPY --from=builder --chown=monoscope:monoscope --chmod=755 /build/dist/monoscope-server /usr/local/bin/chart-cli ./
COPY --from=builder --chown=monoscope:monoscope /build/static ./static

# agg renders proof recordings (asciinema casts) into GIF previews; pinned by checksum. The gnu builds
# need glibc 2.38 and the bookworm runtime has 2.36, so amd64 takes the static musl build. One stage
# per arch, so a build fetches only its own: the unused arm64 download once failed an amd64 build.
FROM scratch AS agg-amd64
ADD --checksum=sha256:ddcbf6ca044c8ac3a434dcb9ee89fb9e3be87209982b7c2adb55f782e8f0f390 --chmod=755 https://github.com/asciinema/agg/releases/download/v1.9.0/agg-x86_64-unknown-linux-musl /agg
FROM scratch AS agg-arm64
ADD --checksum=sha256:2b4be407b97e00e1c313a41d154ced8fa3d02c560c8f47a0db4950a2576444c9 --chmod=755 https://github.com/asciinema/agg/releases/download/v1.9.0/agg-aarch64-unknown-linux-gnu /agg
# hadolint ignore=DL3006
FROM agg-${TARGETARCH} AS agg

FROM runtime AS impact-tools
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
ARG TARGETARCH
USER 0
COPY --from=agg /agg /usr/local/bin/agg
COPY --chmod=755 impact-review-worker/qemu-seccomp.sh /usr/local/libexec/qemu-seccomp/wrapper
RUN case "$(dpkg --print-architecture)" in \
      amd64) qemu='qemu-system-x86' ;; \
      arm64) qemu='qemu-system-arm' ;; \
      *) exit 1 ;; \
    esac && \
    apt-get update && apt-get install -y --no-install-recommends \
      "$qemu" qemu-utils e2fsprogs zstd git ffmpeg graphviz libstdc++6 && \
    rm -rf /var/lib/apt/lists/* && \
    qemu="qemu-system-$(uname -m)" && mkdir -p /usr/local/libexec/qemu-seccomp && \
    ln -s wrapper "/usr/local/libexec/qemu-seccomp/$qemu" && \
    mkdir -p /var/lib/monoscope/cache /var/lib/monoscope/usage && \
    chown -R monoscope:monoscope /var/lib/monoscope && \
    chmod 0700 /var/lib/monoscope /var/lib/monoscope/cache /var/lib/monoscope/usage
COPY --from=impact-cli --chmod=755 /build/monoscope /usr/local/libexec/monoscope
RUN printf '#!/bin/sh\nunset GHCRTS\nexec /usr/local/libexec/monoscope "$@"\n' > /usr/local/bin/monoscope && \
    chmod 0755 /usr/local/bin/monoscope
COPY --from=impact-sdk --chmod=755 /usr/local/bin/node /usr/local/bin/gh /usr/local/bin/
COPY --from=impact-sdk /opt/monoscope/impact-review-worker ./impact-review-worker
# Gondolin runs QEMU by its bare name, so the wrapper first on PATH confines every guest's QEMU with seccomp:
# guests run pull request code, and QEMU needs no forks, privilege changes or obsolete syscalls (its devices are sockets).
ENV PROOF_CACHE_DRIVES=1 \
    IMPACT_REVIEW_AGENT=/opt/monoscope/impact-review-worker/pi-host.mjs \
    IMPACT_REVIEW_NATIVE_CLI=/usr/local/bin/monoscope \
    IMPACT_REVIEW_CACHE_DIR=/var/lib/monoscope/cache \
    IMPACT_REVIEW_PREPARE_SCRIPT=/opt/monoscope/impact-review-worker/prepare.sh \
    IMPACT_REVIEW_VM_SLOTS=4,2,1 \
    IMPACT_REVIEW_USAGE_DIR=/var/lib/monoscope/usage \
    XDG_CACHE_HOME=/var/lib/monoscope/cache \
    PATH=/usr/local/libexec/qemu-seccomp:$PATH
USER 1000:1000
RUN monoscope --version && node --version && gh pr edit --help | grep -- --attach >/dev/null && bash -n /opt/monoscope/impact-review-worker/prepare.sh \
  && [ "$(command -v "qemu-system-$(uname -m)")" = "/usr/local/libexec/qemu-seccomp/qemu-system-$(uname -m)" ]

FROM impact-tools AS impact-worker
ARG GIT_HASH=dev
ARG GIT_COMMIT_DATE=dev
ENV GIT_HASH=$GIT_HASH
ENV GIT_COMMIT_DATE=$GIT_COMMIT_DATE
COPY --from=server --chown=monoscope:monoscope /opt/monoscope /opt/monoscope

FROM server AS production
