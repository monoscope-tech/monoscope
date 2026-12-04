#!/bin/bash
# Proves each canary repository reaches "browser ready" the way a review does: prepare.sh at the base,
# the canary's setup, then `proof-browser smoke`; the pull request (pr.patch) must apply on top.
#   run.sh <guest-image-dir> [canary…]  in a guest VM, through `monoscope workspace prepare`
#   run.sh --host [canary…]             here, which needs the guest's tools (mise, proof-*) on PATH
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
if [ "${1:-}" = --host ]; then guest=; else guest=$(cd "${1:?usage: run.sh <guest-image-dir>|--host [canary…]}" && pwd); fi
shift
[ $# -gt 0 ] || set -- $(cd "$here" && ls -d */ | tr -d /)
work=$(mktemp -d)
port=3000 failed=0
for canary in "$@"; do
  repo=$work/$canary
  cp -R "$here/$canary/repo" "$repo"
  git -C "$repo" init -q && git -C "$repo" add -A && git -C "$repo" -c user.name=canary -c user.email=canary@localhost commit -qm base
  git -C "$repo" apply --check "$here/$canary/pr.patch"
  # One script, as the workspace build runs it: prepare in a subshell (it ends with `exit 0`), then setup.
  { echo '('; cat "$here/../prepare.sh"; echo ')'; cat "$here/lib.sh" "$here/$canary/setup.sh"; echo 'proof-browser smoke'; } > "$work/$canary.sh"
  started=$SECONDS
  if [ -z "$guest" ]; then
    # Each canary gets its own services, as each gets its own VM.
    (cd "$repo" && PORT=$port PROOF_SERVICES=$work/$canary-services bash "$work/$canary.sh") > "$work/$canary.log" 2>&1 && ok=1 || ok=
  else
    printf '{"projectId":"%s","repository":"%s","base":"%s"}\n' "$(node -p 'crypto.randomUUID()')" "$repo" "$(git -C "$repo" rev-parse HEAD)" > "$work/$canary.json"
    "${IMPACT_REVIEW_NATIVE_CLI:-monoscope}" workspace prepare --request "$work/$canary.json" --checkout "$repo" --script "$work/$canary.sh" \
      --image "$guest" --cache "$work/cache" --bridge "$here/../sandbox.mjs" > "$work/$canary.log" 2>&1 && ok=1 || ok=
  fi
  if [ -n "$ok" ]; then echo "ok     $canary ($((SECONDS - started)) s): $(grep -h '^proof-browser-smoke:' "$work/$canary.log" | tail -n 1)"
  else echo "FAILED $canary ($((SECONDS - started)) s), log $work/$canary.log:"; tail -n 25 "$work/$canary.log" | sed 's/^/  /'; failed=1; fi
  port=$((port + 10))
done
exit $failed
