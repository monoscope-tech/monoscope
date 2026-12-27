#!/usr/bin/env node
// proof-stub <auth0|workos|stripe|firebase>: starts a local fake in the background and prints the
// KEY=value lines that point an app at it (`set -a; eval "$(proof-stub auth0)"; set +a`). Contract: README.md.
import { spawn } from 'node:child_process';
import { createSign, generateKeyPairSync, randomUUID } from 'node:crypto';
import { realpathSync } from 'node:fs';
import { createServer } from 'node:http';
import { fileURLToPath } from 'node:url';
import { freePort, waitFor } from './service.mjs';

export const user = { sub: 'proof-user', email: 'proof@example.com', name: 'Proof User' };
const b64 = value => Buffer.from(typeof value === 'string' ? value : JSON.stringify(value)).toString('base64url');
// Generated on first use: the parent process only prints variables and never signs.
let keys;
const keyPair = () => keys ??= generateKeyPairSync('rsa', { modulusLength: 2048 });
const jwk = () => ({ ...keyPair().publicKey.export({ format: 'jwk' }), kid: 'proof', alg: 'RS256', use: 'sig' });
const jwt = (claims, alg = 'RS256') => {
  const now = Math.floor(Date.now() / 1000), body = `${b64({ alg, typ: 'JWT', ...(alg === 'none' ? {} : { kid: 'proof' }) })}.${b64({ iat: now, exp: now + 3600, ...claims })}`;
  return `${body}.${alg === 'none' ? '' : createSign('RSA-SHA256').update(body).sign(keyPair().privateKey, 'base64url')}`;
};
const redirect = (query) => {
  const to = new URL(query.get('redirect_uri'));
  to.searchParams.set('code', 'proof-code');
  if (query.get('state')) to.searchParams.set('state', query.get('state'));
  return { status: 302, location: to.href };
};

// Each provider answers (method, path, query, base) with a JSON body, or { status, location } for a redirect.
export const providers = {
  auth0: {
    env: base => ({ AUTH0_DOMAIN: base.replace(/^https?:\/\//, ''), AUTH0_ISSUER_BASE_URL: base, AUTH0_BASE_URL: 'http://127.0.0.1:3000', AUTH0_CLIENT_ID: 'proof-client', AUTH0_CLIENT_SECRET: 'proof-secret', AUTH0_SECRET: 'proof-secret-at-least-32-characters-long' }),
    handle: (method, path, query, base) => {
      return {
        '/.well-known/openid-configuration': { issuer: `${base}/`, authorization_endpoint: `${base}/authorize`, token_endpoint: `${base}/oauth/token`, userinfo_endpoint: `${base}/userinfo`, jwks_uri: `${base}/.well-known/jwks.json`, end_session_endpoint: `${base}/v2/logout`, id_token_signing_alg_values_supported: ['RS256'], response_types_supported: ['code'], subject_types_supported: ['public'] },
        '/.well-known/jwks.json': () => ({ keys: [jwk()] }),
        '/authorize': () => redirect(query),
        '/oauth/token': () => ({ access_token: jwt({ iss: `${base}/`, aud: 'proof-client', sub: user.sub }), id_token: jwt({ iss: `${base}/`, aud: 'proof-client', ...user }), token_type: 'Bearer', expires_in: 3600 }),
        '/userinfo': user,
        '/v2/logout': () => ({ status: 302, location: query.get('returnTo') ?? '/' }),
      }[path];
    },
  },
  workos: {
    env: base => { const { hostname, port } = new URL(base); return { WORKOS_API_HOSTNAME: hostname, WORKOS_API_PORT: port, WORKOS_API_HTTPS: 'false', WORKOS_API_URL: base, WORKOS_API_ROOT: base, WORKOS_BASE_URL: base, WORKOS_API_KEY: 'sk_test_proof', WORKOS_CLIENT_ID: 'client_proof', WORKOS_COOKIE_PASSWORD: 'proof-cookie-password-at-least-32-chars' }; },
    handle: (method, path, query, base) => {
      const workosUser = { object: 'user', id: 'user_proof', email: user.email, first_name: 'Proof', last_name: 'User', email_verified: true };
      if (path === '/user_management/authorize' || path === '/sso/authorize') return redirect(query);
      if (path === '/user_management/authenticate') return { user: workosUser, organization_id: null, access_token: jwt({ iss: base, sub: workosUser.id, sid: 'session_proof' }), refresh_token: 'proof-refresh' };
      if (path.startsWith('/sso/jwks/')) return { keys: [jwk()] };
      if (path.startsWith('/user_management/users/')) return workosUser;
    },
  },
  stripe: {
    env: base => { const { hostname, port } = new URL(base); return { STRIPE_SECRET_KEY: 'sk_test_proof', STRIPE_PUBLISHABLE_KEY: 'pk_test_proof', STRIPE_API_BASE: base, STRIPE_HOST: hostname, STRIPE_PORT: port, STRIPE_PROTOCOL: 'http' }; },
    handle: (method, path, query, base, form) => {
      const [, version, ...parts] = path.split('/');
      if (version !== 'v1') return;
      const kinds = { customers: ['cus', 'customer'], payment_intents: ['pi', 'payment_intent'], checkout: ['cs', 'checkout.session'], subscriptions: ['sub', 'subscription'], prices: ['price', 'price'], products: ['prod', 'product'] };
      const [prefix, object] = kinds[parts[0]] ?? [parts[0].replace(/s$/, ''), parts[0].replace(/s$/, '')];
      const listing = method === 'GET' && parts.length === (parts[0] === 'checkout' ? 2 : 1);
      if (listing) return { object: 'list', data: [], has_more: false, url: path };
      const id = parts.at(-1)?.startsWith(`${prefix}_`) ? parts.at(-1) : `${prefix}_proof${randomUUID().slice(0, 8)}`;
      return { id, object, livemode: false, created: Math.floor(Date.now() / 1000), status: { payment_intent: 'succeeded', 'checkout.session': 'open', subscription: 'active' }[object], ...(object === 'payment_intent' ? { client_secret: `${id}_secret_proof` } : {}), ...(object === 'checkout.session' ? { url: `${base}/checkout/${id}` } : {}), ...form };
    },
  },
  firebase: {
    env: base => ({ FIREBASE_AUTH_EMULATOR_HOST: base.replace(/^https?:\/\//, ''), GCLOUD_PROJECT: 'demo-proof', FIREBASE_PROJECT_ID: 'demo-proof' }),
    // The Admin SDK accepts unsigned tokens while FIREBASE_AUTH_EMULATOR_HOST is set, as with the real emulator.
    handle: (method, path) => {
      const account = { localId: user.sub, email: user.email, displayName: user.name, emailVerified: true };
      const idToken = jwt({ iss: 'https://securetoken.google.com/demo-proof', aud: 'demo-proof', sub: user.sub, user_id: user.sub, email: user.email, auth_time: Math.floor(Date.now() / 1000), firebase: { sign_in_provider: 'password', identities: {} } }, 'none');
      if (/accounts:(signIn|signUp)/.test(path)) return { kind: 'identitytoolkit#VerifyPasswordResponse', idToken, refreshToken: 'proof-refresh', expiresIn: '3600', registered: true, ...account };
      if (/accounts:lookup/.test(path)) return { kind: 'identitytoolkit#GetAccountInfoResponse', users: [account] };
      if (path.endsWith('/token')) return { id_token: idToken, refresh_token: 'proof-refresh', expires_in: '3600', token_type: 'Bearer', user_id: user.sub };
    },
  },
};

export const serve = (name, port) => new Promise(resolve => {
  const base = `http://127.0.0.1:${port}`, provider = providers[name];
  const server = createServer(async (req, res) => {
    let raw = '';
    for await (const chunk of req) raw += chunk;
    const { pathname, searchParams } = new URL(req.url, base);
    let reply;
    try {
      const form = /json/.test(req.headers['content-type'] ?? '') ? JSON.parse(raw || '{}') : Object.fromEntries(new URLSearchParams(raw));
      reply = provider.handle(req.method, pathname, searchParams, base, form);
      if (typeof reply === 'function') reply = reply();
    } catch (error) { return res.writeHead(400, { 'content-type': 'application/json' }).end(JSON.stringify({ error: { message: error.message } })); }
    if (reply?.location) return res.writeHead(reply.status, { location: reply.location }).end();
    res.writeHead(reply ? 200 : 404, { 'content-type': 'application/json' }).end(JSON.stringify(reply ?? { error: { message: `proof-stub ${name} does not fake ${req.method} ${pathname}` } }));
  });
  server.listen(port, '127.0.0.1', () => resolve(server));
});

if (realpathSync(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const [name, port] = process.argv.slice(2);
  if (!providers[name]) { console.error(`usage: proof-stub <${Object.keys(providers).join('|')}>`); process.exit(2); }
  if (port) await serve(name, Number(port));
  else {
    const free = await freePort();
    const child = spawn(process.execPath, [fileURLToPath(import.meta.url), name, String(free)], { detached: true, stdio: 'ignore' });
    child.unref();
    if (!await waitFor(free, { timeoutMs: 10000 })) { console.error(`proof-stub: ${name} did not start`); process.exit(1); }
    for (const [key, value] of Object.entries({ ...providers[name].env(`http://127.0.0.1:${free}`), PROOF_STUB_PID: child.pid })) console.log(`${key}=${value}`);
  }
}
