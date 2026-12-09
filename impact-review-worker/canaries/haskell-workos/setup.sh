# Talstack's path: build the revision under review, start it against the WorkOS stub, and sign in through the
# app in a browser, keeping the session Playwright saves (a storageState, not a cookie line).
set -a; eval "$(proof-stub workos)"; set +a
cabal build exe:canary
port=${PORT:-3000}
(PORT=$port "$(cabal list-bin exe:canary)" > /tmp/canary-app.log 2>&1 &)
curl -s -o /dev/null --retry 180 --retry-delay 1 --retry-all-errors "http://127.0.0.1:$port/login" || { tail -n 30 /tmp/canary-app.log; exit 1; }
mkdir -p /tmp/proof/sessions
echo "http://127.0.0.1:$port" > /tmp/proof/app-url
cat > /tmp/proof/sign-in.mjs <<'JS'
export default async ({ page, check }) => {
  await page.goto('/login');
  check('signed in through WorkOS', (await page.title()) === 'Canary');
  await page.context().storageState({ path: '/tmp/proof/sessions/admin' });
};
JS
proof-browser run /tmp/proof/sign-in.mjs
