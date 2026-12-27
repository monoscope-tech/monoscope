#!/bin/bash
# Proves each canary repository end to end the way a review does: prepare.sh at the base, the canary's setup,
# `proof-browser smoke` and a heading check on the base; then the pull request (pr.patch, which renames the
# "Orders" heading "Recent orders") applied, the setup run again on its own port, and the same checks on the head.
#   run.sh <guest-image-dir> [canary…]  in a guest VM, through `monoscope workspace prepare`
#   run.sh --host [canary…]             here, which needs the guest's tools (mise, proof-*) on PATH
# CANARY_CACHE keeps workspace builds between runs (worker-follow.sh gates every new worker image on them).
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
  cp "$here/$canary/pr.patch" "$repo/.canary-pr.patch"
  git -C "$repo" add -A && git -C "$repo" -c user.name=canary -c user.email=canary@localhost commit -qm patch
  # One script, as the workspace build runs it: prepare in a subshell (it ends with `exit 0`), then each side's
  # setup and checks in their own. The head runs the setup again, as a proof's head VM does, so a setup that
  # starts a stale build shows the base's heading and fails.
  heading() { printf "cat > /tmp/canary-heading.mjs <<'JS'\nexport default async ({ page, check }) => { check('heading reads %s', (await page.locator('h1').textContent()).trim() === '%s'); };\nJS\nproof-browser run /tmp/canary-heading.mjs --as admin\n" "$1" "$1"; }
  { echo '('; cat "$here/../prepare.sh"; echo ')'; echo '('; cat "$here/lib.sh" "$here/$canary/setup.sh"; echo 'proof-browser smoke'; heading Orders; echo ') || exit 1'
    echo 'git apply .canary-pr.patch'; echo 'export PORT=$(( ${PORT:-3000} + 5 ))'
    echo '('; cat "$here/lib.sh" "$here/$canary/setup.sh"; echo 'proof-browser smoke'; heading 'Recent orders'; echo ') || exit 1'
    # Workspace prepare refuses a script that leaves tracked files changed.
    echo 'git apply -R .canary-pr.patch'; } > "$work/$canary.sh"
  started=$SECONDS
  # A second attempt: node-next-pnpm once failed cold for a reason prepare's discarded output hid; the breaks this
  # gate exists for (registry.yarnpkg.com blocked in guests, 2026-12-09) fail every time.
  for attempt in 1 2; do
  if [ -z "$guest" ]; then
    # Each canary gets its own services, as each gets its own VM.
    (cd "$repo" && PORT=$port PROOF_SERVICES=$work/$canary-services bash "$work/$canary.sh") > "$work/$canary.log" 2>&1 && ok=1 || ok=
  else
    project=$(node -p 'crypto.randomUUID()')
    cache=${CANARY_CACHE:-$work/cache}
    printf '{"projectId":"%s","repository":"%s","base":"%s"}\n' "$project" "$repo" "$(git -C "$repo" rev-parse HEAD)" > "$work/$canary.json"
    "${IMPACT_REVIEW_NATIVE_CLI:-monoscope}" workspace prepare --request "$work/$canary.json" --checkout "$repo" --script "$work/$canary.sh" \
      --image "$guest" --cache "$cache" --bridge "$here/../sandbox.mjs" > "$work/$canary.log" 2>&1 && ok=1 || ok=
    if [ -n "$ok" ] && [ "${PROOF_CACHE_DRIVES:-}" = 1 ] && ! compgen -G "$cache/$project/workspaces/*/cache.ext4" >/dev/null; then
      echo "missing private checkpoint cache" >> "$work/$canary.log"
      ok=
    fi
  fi
  [ -z "$ok" ] || break
  done
  if [ -n "$ok" ]; then echo "ok     $canary ($((SECONDS - started)) s): $(grep -h '^proof-browser-smoke:' "$work/$canary.log" | tail -n 1)"
  else echo "FAILED $canary ($((SECONDS - started)) s), log $work/$canary.log:"; tail -n 25 "$work/$canary.log" | sed 's/^/  /'; failed=1; fi
  port=$((port + 10))
done
exit $failed
