#!/bin/bash
# Builds TimescaleDB and its toolkit against the relocatable Postgres that proof-service installs
# (theseus-rs/postgresql-binaries) and packs them as an overlay of that install: lib/ and share/extension/.
# usage: build.sh <postgres version, e.g. 16.16.0> <arch, x86_64|aarch64> <out dir>
set -euo pipefail
pg=$1 arch=$2
mkdir -p "$3" && out=$(cd "$3" && pwd)
timescaledb=2.22.1 toolkit=1.21.0
work=$(mktemp -d) root=$work/postgresql-$pg-$arch-unknown-linux-gnu
curl -fsSL "https://github.com/theseus-rs/postgresql-binaries/releases/download/$pg/postgresql-$pg-$arch-unknown-linux-gnu.tar.gz" | tar -xz -C "$work"
pg_config=$root/bin/pg_config
before=$(cd "$root" && find lib share/extension -type f | sort)

git clone -q --depth 1 --branch "$timescaledb" https://github.com/timescale/timescaledb "$work/timescaledb"
(cd "$work/timescaledb" && ./bootstrap -DPG_CONFIG="$pg_config" -DREGRESS_CHECKS=OFF -DTAP_CHECKS=OFF -DWARNINGS_AS_ERRORS=OFF -DENABLE_DEBUG_UTILS=OFF >/dev/null && make -C build -j"$(nproc)" install >/dev/null)

git clone -q --depth 1 --branch "$toolkit" https://github.com/timescale/timescaledb-toolkit "$work/toolkit"
pgrx=$(grep -m1 -E '^pgrx = ' "$work/toolkit/extension/Cargo.toml" | grep -oE '[0-9]+\.[0-9]+\.[0-9]+')
cargo install --locked cargo-pgrx --version "=$pgrx" >/dev/null
major=${pg%%.*}
cargo pgrx init "--pg$major=$pg_config" >/dev/null
(cd "$work/toolkit/extension" && cargo pgrx install --release --pg-config "$pg_config" >/dev/null)
(cd "$work/toolkit" && cargo run --manifest-path tools/post-install/Cargo.toml -- "$pg_config" >/dev/null)

(cd "$root" && comm -13 <(echo "$before") <(find lib share/extension -type f | sort) | tar -czf "$out/postgresql-$major-timescaledb-$arch-unknown-linux-gnu.tar.gz" -T -)
rm -rf "$work"
