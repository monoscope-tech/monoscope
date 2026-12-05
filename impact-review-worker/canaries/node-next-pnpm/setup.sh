db=$(proof-service start postgres)
psql "$db" -c "$seed"
pnpm run build
serve "${PORT:-3000}" env DATABASE_URL="$db" pnpm start --port "${PORT:-3000}"
