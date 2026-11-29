#!/usr/bin/env bash
# Rehearse the migrations production has not applied against a schema-only copy of production. Fresh
# databases only ever hold what the migrations built; production also holds what it grew (#1141: 0313's
# DROP VIEW met a materialized view there and the release crash-looped). Only reads production.
#
#   scripts/ci/migration-rehearsal.sh [rev]   # exit 0: nothing pending, or every pending migration applies
#
# Production is read over ssh, in its Postgres container: PROD_DB_SSH or ~/.config/monoscope/prod-db-ssh names
# the host (e.g. captain); with neither it skips. Never through PgDog: its one pool is transaction-mode,
# so pg_dump's session-level set_config (search_path '', restrict_nonsystem_relation_kind) stays on a backend
# the app then reuses ("function app_now() does not exist", 2026-11-29).
set -euo pipefail
cd "$(git rev-parse --show-toplevel)"
rev=${1:-HEAD} # read from git, so any revision rehearses without touching the working tree
host=${PROD_DB_SSH:-$(cat "$HOME/.config/monoscope/prod-db-ssh" 2>/dev/null || true)}
[ -n "$host" ] || { echo "── migration rehearsal skipped: no production database host" >&2; exit 0; }
image=timescale/timescaledb:${REHEARSAL_TIMESCALE_TAG:-2.25.1-pg18} # prod's Postgres and TimescaleDB
prod() { ssh -o BatchMode=yes -o ConnectTimeout=10 "$host" "docker exec -e PGOPTIONS='-c default_transaction_read_only=on' \$(docker ps -qf name=srv-captain--timescaledb) $1 -U postgres -d monoscope-prod-eu-pg ${*:2}"; }

applied=$(prod psql -Atc "'SELECT filename FROM schema_migrations'" 2>/dev/null) \
  || { echo "── migration rehearsal skipped: could not read production's applied migrations" >&2; exit 0; }
pending=$(comm -23 <(git ls-tree --name-only "$rev" static/migrations/ | sed 's#.*/##' | grep '\.sql$' | sort) <(sort <<<"$applied"))
[ -n "$pending" ] || { echo "── migration rehearsal: production has every migration" >&2; exit 0; }

name=monoscope-rehearsal-$$
docker run -d --rm --name "$name" -e POSTGRES_PASSWORD=rehearsal "$image" >/dev/null
trap 'docker rm -f "$name" >/dev/null 2>&1' EXIT
until docker exec "$name" psql -U postgres -qAtc 'SELECT 1' >/dev/null 2>&1 && sleep 2 && docker exec "$name" psql -U postgres -qAtc 'SELECT 1' >/dev/null 2>&1; do sleep 1; done
docker exec "$name" psql -U postgres -qc 'CREATE DATABASE rehearsal'
# Internal TimescaleDB objects restore imperfectly from a schema-only dump; the objects migrations touch
# (tables, views, materialized views, functions) restore as production has them.
# A dump that fails (the network, not the migration) skips the rehearsal rather than failing every build.
prod pg_dump --schema-only --no-owner --no-privileges 2>/dev/null | docker exec -i "$name" sh -c 'cat > /tmp/schema.sql' && docker exec "$name" test -s /tmp/schema.sql \
  || { echo "── migration rehearsal skipped: could not dump production's schema" >&2; exit 0; }
docker exec "$name" sh -c "{ echo 'SELECT timescaledb_pre_restore();'; cat /tmp/schema.sql; echo 'SELECT timescaledb_post_restore();'; } | psql -U postgres -d rehearsal -q" >/dev/null 2>&1 || true

echo "── rehearsing $(wc -l <<<"$pending" | tr -d ' ') pending migration(s) on a copy of production's schema" >&2
for f in $pending; do echo "\\echo $f"; git show "$rev:static/migrations/$f"; echo; done \
  | docker exec -i "$name" psql -U postgres -d rehearsal -q -v ON_ERROR_STOP=1 --single-transaction \
  || { echo "ci: a pending migration fails on production's schema (above); it would crash-loop the release" >&2; exit 1; }
echo "── migration rehearsal passed" >&2
