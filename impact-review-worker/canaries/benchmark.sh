#!/bin/bash
set -euo pipefail
cd "$HOME"
export GOTOOLCHAIN=local
if [ "$1" = cold ]; then
  mkdir fixture
  cd fixture
  git init -q
  git config user.email test@example.org
  git config user.name test
  echo 'package main; import "fmt"; func main(){fmt.Println("base")}' > main.go
  git add main.go
  git commit -qm base
  db=$(proof-service start postgres)
  for n in {1..80}; do echo "create table fixture$n (id int primary key); insert into fixture$n select generate_series(1,1000);"; done | psql "$db" -Xq -v ON_ERROR_STOP=1
  proof-service snapshot postgres --template fixture >/dev/null
else
  cd fixture
fi
if [ "$1" = change ]; then
  sed -i s/base/head/ main.go
  git commit -qam head
fi
before=$(date +%s%3N)
go build -o app main.go
build=$(( $(date +%s%3N) - before ))
case "$1" in
  head|change) test "$(./app)" = head ;;
  cold|base) test "$(./app)" = base ;;
esac
sql=null
if [ "$1" = base ] || [ "$1" = head ]; then
  before=$(date +%s%3N)
  db=$(proof-service start postgres --template fixture)
  test "$(psql "$db" -XAt -c 'select count(*) from fixture80')" = 1000
  sql=$(( $(date +%s%3N) - before ))
  test -L /tmp/proof-services/postgres/data
  psql "$db" -Xq -v ON_ERROR_STOP=1 -c 'truncate fixture80'
  proof-service snapshot postgres --template mutated >/dev/null
  db=$(proof-service start postgres --template fixture)
  test "$(psql "$db" -XAt -c 'select count(*) from fixture80')" = 1000
fi
printf '{"revision":"%s","binary":"%s","buildMs":%d,"sqlReadyMs":%s}\n' "$(git rev-parse HEAD)" "$(sha256sum app | cut -d' ' -f1)" "$build" "$sql"
