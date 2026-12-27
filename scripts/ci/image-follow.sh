#!/usr/bin/env bash
# Build the proof worker image for master's newest commit whose production image GitHub has pushed.
# Workers are signed with this Mac's key and take the server from that image, so nothing here compiles
# it, and most ticks only retag. Runs from its own clean clone; `make image-follow-install` keeps it
# running under launchd.
set -euo pipefail
dir=${IMAGE_FOLLOW_DIR:-$HOME/.cache/monoscope-image-follow}
interval=${IMAGE_FOLLOW_INTERVAL:-60}
upstream=$(git remote get-url origin)

if [ ! -d "$dir/.git" ]; then
  git clone -q --no-hardlinks --local "$(git rev-parse --show-toplevel)" "$dir"
  git -C "$dir" remote set-url origin "$upstream"
fi
cd "$dir"

done_sha=''
while :; do
  if git fetch -q origin master; then # offline: try again next tick
    for sha in $(git log --format=%H -n 20 FETCH_HEAD); do
      [ "$sha" != "$done_sha" ] || break
      # Only a builder-signed image counts: a tag alone could be planted by anyone who can push.
      scripts/ci/release.sh verified "$sha" >/dev/null 2>&1 || continue
      git checkout -q --detach "$sha" && git clean -qfdx
      echo "image-follow: worker image for $sha"
      if caffeinate -i -s scripts/ci/release.sh worker "$sha"; then done_sha=$sha; else echo "image-follow: worker image for $sha failed; retrying"; fi
      break
    done
  fi
  sleep "$interval"
done
