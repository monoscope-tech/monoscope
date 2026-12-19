# Worker upgrades run this canary against the preceding guest before the new guest arrives.
if [ -e /opt/proof-kit/seed.sh ]; then
  key=$(printf %s "$seed" | sha256sum | cut -d' ' -f1)
  db=$(proof-service start postgres --template "$key")
  if [ "$(psql "$db" -XAtc "select to_regclass('sessions') is null")" = t ]; then
    psql "$db" -v ON_ERROR_STOP=1 -c "$seed"
    proof-service snapshot postgres --template "$key" >/dev/null
    db=$(proof-service start postgres --template "$key")
  fi
  [ "$(psql "$db" -XAtc 'select name from sessions')" = Ada ]
else
  db=$(proof-service start postgres)
  psql "$db" -v ON_ERROR_STOP=1 -c "$seed"
fi
go build -o /tmp/canary .
serve "${PORT:-3000}" env DATABASE_URL="$db" PORT="${PORT:-3000}" /tmp/canary
