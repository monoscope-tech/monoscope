db=$(proof-service start postgres)
psql "$db" -c "$seed"
cargo build --locked
serve "${PORT:-3000}" env DATABASE_URL="$db" PORT="${PORT:-3000}" target/debug/canary
