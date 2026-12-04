db=$(proof-service start mysql)
node -e "require('mysql2/promise').createConnection({ uri: process.argv[1], multipleStatements: true }).then(c => c.query('create database if not exists canary; use canary; ' + process.argv[2]).then(() => c.end()))" "$db" "$seed"
(DATABASE_URL="${db%/mysql}/canary" PORT=$((${PORT:-3000} + 1)) node apps/admin/server.js > /tmp/canary-admin.log 2>&1 &)
serve "${PORT:-3000}" env DATABASE_URL="${db%/mysql}/canary" PORT="${PORT:-3000}" node apps/web/server.js
