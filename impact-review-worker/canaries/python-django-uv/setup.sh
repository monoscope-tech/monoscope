db=$(proof-service start postgres)
DATABASE_URL="$db" uv run python manage.py migrate
psql "$db" -c "$seed"
serve "${PORT:-3000}" env DATABASE_URL="$db" uv run python manage.py runserver "127.0.0.1:${PORT:-3000}" --noreload
