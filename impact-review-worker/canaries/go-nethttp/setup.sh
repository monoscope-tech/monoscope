db=$(proof-service start postgres)
psql "$db" -c "$seed"
go build -o /tmp/canary .
serve "${PORT:-3000}" env DATABASE_URL="$db" PORT="${PORT:-3000}" /tmp/canary
