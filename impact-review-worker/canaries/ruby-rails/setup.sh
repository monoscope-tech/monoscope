eval "$(mise env -s bash)"
db=$(proof-service start postgres)
psql "$db" -c "$seed"
serve "${PORT:-3000}" env DATABASE_URL="$db" bundle exec puma -b "tcp://127.0.0.1:${PORT:-3000}" config.ru
