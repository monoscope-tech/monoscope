# Frozen proof check. The host prepends `set -- BASE64_COMMAND BASE64_SETUP`. The setup runs first,
# unrecorded, and must leave the commit and tracked files as they were, so the recording shows the
# revision under review; the command is recorded with asciinema, and the cast returns base64-encoded
# between markers in this check's own log. A UI proof also writes screenshots (*.png, named by what
# they show), one video (*.webm or *.mp4), optional chapters.tsv (seconds<TAB>label) and page.tsv
# (title<TAB>url, for the browser frame) to $PROOF_MEDIA; those return the same way.
set -u
export HOME="${HOME:-/tmp}" TERM=xterm-256color LANG=C.UTF-8 LC_ALL=C.UTF-8 PROOF_MEDIA=/tmp/monoscope-proof-media
mkdir -p "$PROOF_MEDIA"
rm -f /tmp/monoscope-setup.env /tmp/monoscope-proof.cast /tmp/monoscope-proof.status
# Setups send app and database output to /tmp/proof/*.log; the VM is discarded, so their tails are the only error left.
app_logs() { for f in $(ls -tr /tmp/proof/*.log 2>/dev/null); do printf '\n--- %s\n' "$f"; tail -c 1200 "$f"; done; }
emit() { printf '\n::monoscope-%s::%s\n' "$1" "$2"; base64 < "$3" | tr -d '\n'; printf '\n::monoscope-%s-end::\n' "$1"; }
# The two revisions receive the same helpers in setup and in the recorded shell.
cat > /tmp/monoscope-proof-lib.sh <<'SH'
proof-user() {
  [[ ${1:-} =~ ^[a-z][a-z0-9_-]{0,30}$ ]] || return 2
  if (( $# > 1 )); then
    [[ $# == 2 && $2 =~ ^[1-9][0-9]{0,5}$ ]] || return 2
    python3 -IS - "$@" <<'PY'
import json, sys, uuid
role, index = sys.argv[1:]
email = f'{role}+{index}@example.invalid'
print(json.dumps(dict(id=str(uuid.uuid5(uuid.NAMESPACE_URL, 'mailto:' + email)), name=f'Test {role} {index}', username=f'{role}_{index}', role=role, email=email)))
PY
    return
  fi
  printf '{"name":"Test %s","role":"%s","email":"%s@example.invalid"}\n' "$1" "$1" "$1"
}
proof-start() {
  local job=
  if [ "${1:-}" = --job ]; then job=1; shift; fi
  [[ ${1:-} =~ ^[a-z][a-z0-9_-]{0,30}$ && $# -ge 2 ]] || return 2
  local name=$1
  shift
  mkdir -p /tmp/proof
  if [ -n "$job" ]; then
    local status=/tmp/proof/$name.exit
    mkdir "$status.running" || return 2
    rm -f "$status"
    ( rc=0; "$@" || rc=$?; echo "$rc" > "$status"; rmdir "$status.running" ) </dev/null >"/tmp/proof/$name.log" 2>&1 &
  else
    "$@" </dev/null >"/tmp/proof/$name.log" 2>&1 &
  fi
  printf '%s\n' "$!" >"/tmp/proof/$name.pid"
}
proof-await() {
  (( $# > 0 )) || return 2
  if [ "$1" = --job ]; then
    [[ $# == 2 && $2 =~ ^[a-z][a-z0-9_-]{0,30}$ ]] || return 2
    local status=/tmp/proof/$2.exit rc
    [[ -d "$status.running" || -f "$status" ]] || return 2
    proof-await test ! -d "$status.running" || return 1
    read -r rc < "$status" && [[ $rc =~ ^[0-9]{1,3}$ && $rc -le 255 ]] || return 1
    return "$rc"
  fi
  python3 - "$@" <<'PY'
import subprocess, sys, time
deadline = time.monotonic() + 60
try:
    while subprocess.run(sys.argv[1:], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=max(0, deadline - time.monotonic())).returncode:
        time.sleep(0.2)
except OSError:
    sys.exit('FAIL readiness command unavailable')
except subprocess.TimeoutExpired:
    sys.exit('FAIL condition did not pass within 60 seconds')
PY
}
SH
command -v asciinema >/dev/null || exit 127
# In-process test harnesses such as tmp-postgres launch initdb and postgres from PATH.
if command -v proof-service >/dev/null && git -c safe.directory='*' grep -qiE '^[[:space:]]*create[[:space:]]+extension[[:space:]]+(if[[:space:]]+not[[:space:]]+exists[[:space:]]+)?"?timescaledb(_toolkit)?([^a-z_]|$)' -- '*.sql'; then
  if bin=$(proof-service bin postgres@16+timescaledb); then export PATH="$bin:$PATH"; fi
fi
# Node searches up from the fixture. Only the disposable verifier owns /tmp.
link_modules() {
  if [ "$0" = /run/monoscope-regression.sh ] && [ -d node_modules ] && [ ! -e "$1" ] && [ ! -L "$1" ]; then
    mkdir -p "${1%/*}" && ln -s "$PWD/node_modules" "$1"
  fi
}
if [ -n "${2:-}" ]; then
  link_modules /tmp/node_modules
  printf %s "$2" | base64 -d > /tmp/monoscope-setup.sh
  source_state() { git -c safe.directory='*' rev-parse HEAD 2>&1; git -c safe.directory='*' status --porcelain --untracked-files=no 2>&1; }
  before=$(source_state)
  SECONDS=0
  started=$(date +%s%3N)
  # The command runs in another shell, so what the setup exports (a database's port, a toolchain's PATH) is saved for it.
  cat > /tmp/monoscope-setup-run.sh <<'SH'
trap 'export -p | grep -Ev "^declare -x (PWD|OLDPWD|SHLVL|_)=" > /tmp/monoscope-setup.env' EXIT
. /tmp/monoscope-proof-lib.sh
. /tmp/monoscope-setup.sh
SH
  # A side that times out is cut off mid-setup with nothing printed, so setup reports progress while it runs.
  bash -eo pipefail /tmp/monoscope-setup-run.sh > /tmp/monoscope-setup.log 2>&1 &
  setup=$!
  (while sleep 60 </dev/null >/dev/null 2>&1; do echo "monoscope-setup-heartbeat: $SECONDS $(tail -n 1 /tmp/monoscope-setup.log | cut -c 1-200)"; done) &
  heartbeat=$!
  trap 'kill "$heartbeat" "$setup" 2>/dev/null; tail -c 1500 /tmp/monoscope-setup.log; app_logs; exit 143' TERM INT HUP
  wait "$setup"
  setup_status=$?
  { kill "$heartbeat" && wait "$heartbeat"; } 2>/dev/null
  trap - TERM INT HUP
  if [ "$setup_status" != 0 ]; then
    tail -c 1500 /tmp/monoscope-setup.log
    app_logs
    echo "monoscope-setup-reached: 0 $SECONDS"
    echo "monoscope-proof-failed: setup exited nonzero"
    exit 1
  fi
  # Only forward typed measurements. Guest setup logs can contain credentials.
  if [[ $started =~ ^[0-9]+$ ]]; then echo "monoscope-setup-ms: $(( $(date +%s%3N) - started ))"; fi
  sed -nE 's/^\{"sandbox\.pg_template\.hit":(true|false),"sandbox\.pg_template\.ready_ms":([0-9]+)\}$/monoscope-pg: [\1,\2]/p' /tmp/monoscope-setup.log | tail -1
  # How far the setup got, for the host to keep the best one: 1 ran, 2 the app at /tmp/proof/app-url
  # answers below 500, 3 it answers and /tmp/proof/sessions holds a login per role (file name = role).
  took=$SECONDS stage=1 roles=
  url=$(head -n 1 /tmp/proof/app-url 2>/dev/null)
  read -r code port < <([ -n "$url" ] && curl -s -o /dev/null -w '%{http_code} %{remote_port}\n' --max-time 10 "$url")
  if [ "${code:-000}" -ge 500 ]; then echo "monoscope-setup-app: $url answered HTTP $code"; app_logs; fi
  if [ "${code:-000}" != 000 ] && [ "$code" -lt 500 ]; then
    # Diagnostic only. For interpreted apps the listening process identifies the runtime.
    if [[ $port =~ ^[0-9]{1,5}$ && -r /proc/net/tcp ]]; then
      inode=$(awk -v port="$(printf ':%04X' "$port")" '$4 == "0A" && $2 ~ port "$" {print $10; exit}' /proc/net/tcp /proc/net/tcp6 2>/dev/null)
      if [[ $inode =~ ^[1-9][0-9]*$ ]]; then
        fd=$(find /proc/[0-9]*/fd -lname "socket:\[$inode\]" -print -quit 2>/dev/null)
        if [ -n "$fd" ]; then timeout 5 sha256sum "${fd%/fd/*}/exe" 2>/dev/null | awk '{print "monoscope-listener: " $1}'; fi
      fi
    fi
    stage=2
    roles=$(find /tmp/proof/sessions -maxdepth 1 -type f -size +0 -printf '%f,' 2>/dev/null)
    [ -n "$roles" ] && stage=3
  fi
  echo "monoscope-setup-reached: $stage $took ${roles%,}"
  if [ "$(source_state)" != "$before" ]; then
    echo "monoscope-proof-failed: setup changed the commit or tracked files; seed data and start services without editing source"
    exit 1
  fi
fi
# Setup can install dependencies or supply a closer package's own link.
link_modules /tmp/node_modules
link_modules /tmp/proof/node_modules
printf %s "$1" | base64 -d > /tmp/monoscope-proof.sh
# `run 'curl -si …'` shows a step like a reviewer's terminal screenshot: the command, its output, its exit status.
cat >> /tmp/monoscope-proof-lib.sh <<'SH'
run() { printf '\033[36m$ %s\033[0m\n' "$1"; local status=0; eval "$1" > /tmp/monoscope-run.out 2>&1 || status=$?; cat /tmp/monoscope-run.out; [ -z "$(tail -c 1 /tmp/monoscope-run.out)" ] || echo; printf '\033[90mexit %s\033[0m\n' "$status"; return "$status"; }
SH
(if [ -f /tmp/monoscope-setup.env ]; then . /tmp/monoscope-setup.env; fi
asciinema rec --quiet --overwrite --cols 110 --rows 32 --idle-time-limit 2 \
  --command 'BASH_ENV=/tmp/monoscope-proof-lib.sh bash /tmp/monoscope-proof.sh; echo $? > /tmp/monoscope-proof.status' \
  /tmp/monoscope-proof.cast </dev/null >/dev/null 2>/tmp/monoscope-proof.err || cat /tmp/monoscope-proof.err)
status=$(cat /tmp/monoscope-proof.status 2>/dev/null || echo 125)
cast=/tmp/monoscope-proof.cast
if [ -s "$cast" ]; then
  # Keep whole asciinema events at the end of verbose builds, where the test result appears.
  if [ "$(wc -c < "$cast")" -gt 524288 ]; then
    {
      head -c 8192 "$cast" | head -n 1
      printf '%s\n' '[0,"o","[Earlier output omitted]\r\n"]'
      tail -c 131072 "$cast" | sed '1d'
    } > "$cast.tail"
    cast="$cast.tail"
  fi
  [ "$(wc -c < "$cast")" -le 524288 ] && emit cast "" "$cast"
fi
shots=0
for shot in "$PROOF_MEDIA"/*.png; do
  [ -f "$shot" ] && [ "$shots" -lt 4 ] && [ "$(stat -c %s "$shot")" -le 2097152 ] || continue
  shots=$((shots + 1))
  emit shot "$(basename "$shot" .png | tr -c 'A-Za-z0-9 _.-' ' ' | cut -c1-80)" "$shot"
done
video=$(ls "$PROOF_MEDIA"/*.webm "$PROOF_MEDIA"/*.mp4 2>/dev/null | head -n 1)
[ -n "$video" ] && [ "$(stat -c %s "$video")" -le 12582912 ] && emit video "${video##*.}" "$video"
[ -s "$PROOF_MEDIA/chapters.tsv" ] && [ "$(stat -c %s "$PROOF_MEDIA/chapters.tsv")" -le 4096 ] && emit chapters "" "$PROOF_MEDIA/chapters.tsv"
[ -s "$PROOF_MEDIA/page.tsv" ] && [ "$(stat -c %s "$PROOF_MEDIA/page.tsv")" -le 2048 ] && emit page "" "$PROOF_MEDIA/page.tsv"
[ "$status" = 0 ] || echo "monoscope-proof-failed: exit $status"
exit "$status"
