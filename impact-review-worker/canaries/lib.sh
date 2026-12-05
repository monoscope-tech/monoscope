# Prepended to every canary's setup.sh: the one login each canary checks (cookie sid=proof-admin, Ada).
set -euo pipefail
seed="create table if not exists sessions (id varchar(64) primary key, name text not null); delete from sessions; insert into sessions values ('proof-admin', 'Ada');"
# serve PORT COMMAND…: starts the app, waits for its login page, and writes the app URL and session.
serve() {
  local port=$1; shift
  ("$@" > /tmp/canary-app.log 2>&1 &)
  curl -sf -o /dev/null --retry 180 --retry-delay 1 --retry-all-errors "http://127.0.0.1:$port/login" || { tail -n 30 /tmp/canary-app.log; exit 1; }
  mkdir -p /tmp/proof/sessions
  echo "http://127.0.0.1:$port" > /tmp/proof/app-url
  echo 'Cookie: sid=proof-admin' > /tmp/proof/sessions/admin
}
