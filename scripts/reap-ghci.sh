#!/usr/bin/env bash
# Kill GHCi sessions orphaned by a stopped or restarted ghcid. ghcid stops `cabal repl`
# but not its `setup repl` -> `ghc --interactive` children, which reparent to launchd and
# keep 5-50 GB each until the Mac runs out of memory. A watched session always has a
# live parent, so anything here with ppid 1 is dead weight.
# Scope: sessions whose cwd is under $1 (default: the directory holding this checkout,
# so sibling worktrees are covered). DRY_RUN=1 only lists.
set -u
root=${1:-$(cd "$(dirname "$0")/../.." && pwd)}
tree() { local c; for c in $(pgrep -P "$1"); do tree "$c"; done; echo "$1"; }
# A GHCi that cabal starts keeps its flags in a response file (`ghc-9.x … @…/ghciNNNN-0.rsp`), off its command line.
ghci() {
  local a; [[ ${1%% *} == *ghc-[0-9]* ]] || return 1
  [[ $1 == *--interactive* ]] && return 0
  for a in $1; do [[ $a == @* ]] && grep -qx -- --interactive "${a#@}" 2>/dev/null && return 0; done
  return 1
}
victims=()
while read -r pid; do
  cmd=$(ps -o command= -p "$pid")
  [[ ${cmd%% *} != *ghc-[0-9]* ]] || ghci "$cmd" || continue
  cwd=$(lsof -a -p "$pid" -d cwd -Fn 2>/dev/null | sed -n 's/^n//p')
  case $cwd in "$root"/*) ;; *) continue ;; esac
  pids=$(tree "$pid" | tr '\n' ' ')
  echo "reap-ghci: orphaned $(ps -o command= -p "$pid" | cut -c1-70)… in $cwd: $pids"
  victims+=($pids)
done < <(ps -axo pid=,ppid=,command= | awk '$2 == 1 && (/ghc-[0-9.]+ / || /\/setup\/setup .* repl / || /^ *[0-9]+ +1 +cabal repl/) { print $1 }')
if [ ${#victims[@]} -gt 0 ] && [ -z "${DRY_RUN:-}" ]; then
  kill "${victims[@]}" 2>/dev/null; sleep 1; kill -9 "${victims[@]}" 2>/dev/null
fi
# GHCI_MAX (set when a watcher starts, not in its restart loop): refuse once that many GHCi
# sessions are live. Each holds 5-15 GB; on 2026-11-10 nine filled swap and hung Docker.
[ "${GHCI_MAX:-0}" -gt 0 ] || exit 0
live=$(for p in $(pgrep -f 'ghc-[0-9.]+ '); do ghci "$(ps -o command= -p "$p")" && echo "$p"; done)
n=$(printf '%s' "$live" | grep -c .)
[ "$n" -lt "$GHCI_MAX" ] && exit 0
echo "reap-ghci: $n GHCi sessions are already running (GHCI_MAX=$GHCI_MAX). Stop an idle watcher first, or raise GHCI_MAX:" >&2
for p in $live; do lsof -a -p "$p" -d cwd -Fn 2>/dev/null | sed -n 's/^n//p'; done | sort | uniq -c >&2
exit 1
