#!/bin/bash
# Runs only in a fresh browser image. No repository, user home or registry credentials are mounted.
set -eu
install -d -o 1000 -g 1000 /seed
setpriv --reuid=1000 --regid=1000 --clear-groups --reset-env /bin/bash -eu <<'PUBLIC'
export PATH=/usr/local/bin:$PATH
cd "$HOME"
for spec in postgres@16+timescaledb postgres redis minio; do
  proof-service bin "$spec" || echo "Cold fallback for $spec" >&2
done
GOTOOLCHAIN=local GOPROXY=off go build fmt || echo 'Cold fallback for Go' >&2
npm cache add --ignore-scripts react@19.2.0 || echo 'Cold fallback for npm' >&2
uv pip install --target /tmp/seed requests==2.32.5 || echo 'Cold fallback for uv' >&2
for path in .local/share/mise/installs .npm/_cacache .cache/uv .cache/go-build; do
  if [ -d "$path" ]; then cp -a --parents "$path" /seed; fi
done
PUBLIC
size=$(du -sm /seed | cut -f1)
mkfs.ext4 -q -F -m 0 -d /seed -L proof-public /export/shared-store.ext4 "$((size + size / 5 + 128))M"
chmod 0444 /export/shared-store.ext4
