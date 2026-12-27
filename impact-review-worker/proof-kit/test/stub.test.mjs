import { test } from 'node:test';
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { createPublicKey, verify } from 'node:crypto';
import { fileURLToPath } from 'node:url';
import { freePort } from '../service.mjs';
import { providers, serve } from '../stub.mjs';

async function stub(name, action) {
  const port = await freePort(), server = await serve(name, port), base = `http://127.0.0.1:${port}`;
  const call = async (path, init) => { const res = await fetch(base + path, { redirect: 'manual', ...init }); return { status: res.status, location: res.headers.get('location'), body: res.status === 200 ? await res.json() : undefined }; };
  try { await action(call, base); } finally { server.close(); }
}
const claims = token => JSON.parse(Buffer.from(token.split('.')[1], 'base64url').toString());
const signedBy = (token, jwk) => { const [h, p, s] = token.split('.'); return verify('RSA-SHA256', Buffer.from(`${h}.${p}`), createPublicKey({ key: jwk, format: 'jwk' }), Buffer.from(s, 'base64url')); };

test('auth0 serves OIDC discovery, a code redirect and tokens its JWKS verifies', () => stub('auth0', async (call, base) => {
  const discovery = (await call('/.well-known/openid-configuration')).body;
  assert.equal(discovery.token_endpoint, `${base}/oauth/token`);
  assert.equal((await call('/authorize?redirect_uri=http://app/cb&state=s1')).location, 'http://app/cb?code=proof-code&state=s1');
  const { id_token } = (await call('/oauth/token', { method: 'POST', body: 'grant_type=authorization_code&code=proof-code' })).body;
  assert.equal(claims(id_token).email, 'proof@example.com');
  assert.ok(signedBy(id_token, (await call('/.well-known/jwks.json')).body.keys[0]));
  assert.equal((await call('/userinfo')).body.sub, 'proof-user');
}));

test('workos authenticates the code into a user and a verifiable access token', () => stub('workos', async (call) => {
  assert.match((await call('/user_management/authorize?redirect_uri=http://app/cb')).location, /code=proof-code/);
  const auth = (await call('/user_management/authenticate', { method: 'POST', headers: { 'content-type': 'application/json' }, body: '{"code":"proof-code"}' })).body;
  assert.equal(auth.user.email, 'proof@example.com');
  assert.ok(signedBy(auth.access_token, (await call('/sso/jwks/client_proof')).body.keys[0]));
  assert.equal((await call('/user_management/authorize')).status, 400);
}));

// Talstack #721: its login redirects to WORKOS_API_ROOT + /user_management/authorize. The stub set every WorkOS
// variable but that one, so the redirect landed on the app's own 404 and no proof could ever sign in.
test('workos points every common base-URL variable at the stub', () => {
  const env = providers.workos.env('http://127.0.0.1:4000');
  for (const key of ['WORKOS_API_ROOT', 'WORKOS_API_URL', 'WORKOS_BASE_URL']) assert.equal(env[key], 'http://127.0.0.1:4000', key);
});

test('stripe answers any /v1 call with a plausible object or list', () => stub('stripe', async (call) => {
  const customer = (await call('/v1/customers', { method: 'POST', body: 'email=a@b.c' })).body;
  assert.match(customer.id, /^cus_proof/);
  assert.deepEqual([customer.object, customer.email], ['customer', 'a@b.c']);
  assert.equal((await call(`/v1/customers/${customer.id}`)).body.id, customer.id);
  assert.match((await call('/v1/payment_intents', { method: 'POST' })).body.client_secret, /^pi_proof.*_secret_proof$/);
  const session = (await call('/v1/checkout/sessions', { method: 'POST' })).body;
  assert.deepEqual([session.object, session.status], ['checkout.session', 'open']);
  assert.deepEqual((await call('/v1/customers')).body.data, []);
  assert.equal((await call('/v2/anything')).status, 404);
}));

test('firebase signs in with emulator-style unsigned tokens and looks the user up', () => stub('firebase', async (call) => {
  const signIn = (await call('/identitytoolkit.googleapis.com/v1/accounts:signInWithPassword?key=x', { method: 'POST', headers: { 'content-type': 'application/json' }, body: '{}' })).body;
  assert.equal(claims(signIn.idToken).aud, 'demo-proof');
  assert.ok(signIn.idToken.endsWith('.'));
  assert.equal((await call('/identitytoolkit.googleapis.com/v1/projects/demo-proof/accounts:lookup', { method: 'POST' })).body.users[0].email, 'proof@example.com');
}));

test('the CLI starts the stub in the background and prints its env', async () => {
  const out = execFileSync(process.execPath, [fileURLToPath(new URL('../stub.mjs', import.meta.url)), 'stripe'], { encoding: 'utf8' });
  const env = Object.fromEntries(out.trim().split('\n').map(line => line.split(/=(.*)/s).slice(0, 2)));
  try { assert.equal((await (await fetch(`${env.STRIPE_API_BASE}/v1/customers`)).json()).object, 'list'); }
  finally { process.kill(Number(env.PROOF_STUB_PID)); }
});
