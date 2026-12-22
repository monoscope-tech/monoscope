import { test, before, after } from 'node:test';
import assert from 'node:assert/strict';
import { execFile } from 'node:child_process';
import { createServer } from 'node:http';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = fileURLToPath(new URL('../browser.mjs', import.meta.url));
const page = `<title>Board</title><main><div id="card" style="width:400px;height:80px">Hello</div><span id="tiny">x</span></main>`;
const app = createServer((req, res) => {
  const signedIn = /sid=good/.test(req.headers.cookie ?? '') || req.headers.authorization === 'Bearer good';
  if (req.url === '/login') return res.end('<title>Login</title><form>Sign in</form>');
  if (req.url === '/noisy') return res.setHeader('content-type', 'text/html').end(`<title>Noisy</title><script>console.error("'#cycleDropdown' is null")</script>
    <main><div id="lazy" class="htmx-request" style="width:400px">Loading</div></main>
    <script>setTimeout(() => { lazy.classList.remove('htmx-request'); lazy.innerHTML = '<p id="late">Learning analytics</p>'; }, 400)</script>`);
  if (!signedIn && req.url === '/') return res.writeHead(302, { location: '/login' }).end();
  if (!signedIn && req.url === '/gated') return res.writeHead(404, { 'content-type': 'text/html' }).end('<title>Not found</title><p>Looks like this page took a wrong turn.</p>');
  res.setHeader('content-type', 'text/html').end(page);
});
let url;
before(() => new Promise(done => app.listen(0, '127.0.0.1', () => { url = `http://127.0.0.1:${app.address().port}/`; done(); })));
after(() => app.close());

// Runs the CLI against fresh proof and media directories; `sessions` maps role to file contents.
async function proof(args, { script, sessions = {}, appUrl = url } = {}) {
  const root = mkdtempSync(join(tmpdir(), 'proof-browser-')), dir = join(root, 'proof'), media = join(root, 'media');
  mkdirSync(join(dir, 'sessions'), { recursive: true });
  if (appUrl) writeFileSync(join(dir, 'app-url'), appUrl + '\n');
  for (const [role, line] of Object.entries(sessions)) writeFileSync(join(dir, 'sessions', role), line + '\n');
  if (script) writeFileSync(join(root, 'proof.mjs'), script);
  const result = await new Promise(done => execFile(process.execPath, [cli, ...args.map(a => a === 'SCRIPT' ? join(root, 'proof.mjs') : a)],
    { env: { ...process.env, PROOF_DIR: dir, PROOF_MEDIA: media }, timeout: 60000 }, (error, stdout) => done({ code: error?.code ?? 0, stdout })));
  const files = existsSync(media) ? readdirSync(media).sort() : [];
  const read = (name) => readFileSync(join(media, name), 'utf8');
  return { ...result, files, read, dir, cleanup: () => rmSync(root, { recursive: true, force: true }) };
}

test('a passing proof saves the still, video, chapters and page', async () => {
  const r = await proof(['run', 'SCRIPT', '--as', 'admin'], { sessions: { admin: 'Cookie: sid=good' }, script: `export default async ({ page, shot, chapter, check }) => {
    chapter('Open the board');
    await shot('Card', page.locator('#card'));
    check('greets the user', await page.locator('#card').textContent() === 'Hello');
  };` });
  assert.equal(r.code, 0, r.stdout);
  assert.deepEqual(r.files, ['Card.png', 'chapters.tsv', 'page.tsv', 'walkthrough.webm']);
  assert.match(r.read('chapters.tsv'), /^\d+\.\d\tOpen the board\n$/);
  assert.equal(r.read('page.tsv'), `Board\t${url.replace('http://', '')}\n`);
  assert.match(r.stdout, /PASS greets the user/);
  r.cleanup();
});

test('a failed check exits 1 after saving every still', async () => {
  const r = await proof(['run', 'SCRIPT'], { sessions: { member: 'Authorization: Bearer good' }, script: `export default async ({ page, as, shot, check }) => {
    await as('member');
    check('shows a menu', false);
    await shot('Card', page.locator('#card'));
  };` });
  assert.equal(r.code, 1, r.stdout);
  assert.ok(r.files.includes('Card.png') && r.files.includes('walkthrough.webm'));
  r.cleanup();
});

test('a still narrower than 240 CSS px is refused and fails the proof', async () => {
  const r = await proof(['run', 'SCRIPT', '--as', 'admin'], { sessions: { admin: 'sid=good' }, script: `export default async ({ page, shot }) => { await shot('Tiny', page.locator('#tiny')); };` });
  assert.equal(r.code, 1, r.stdout);
  assert.ok(!r.files.includes('Tiny.png'));
  assert.match(r.stdout, /at least 240/);
  r.cleanup();
});

test('an unreachable or missing app exits 11', async () => {
  for (const appUrl of ['http://127.0.0.1:1/', null]) {
    const r = await proof(['run', 'SCRIPT'], { appUrl, script: 'export default async () => {};' });
    assert.equal(r.code, 11, r.stdout);
    assert.match(r.stdout, /^monoscope-environment-failed: 11 /m);
    r.cleanup();
  }
});

test('a missing or rejected session exits 12', async () => {
  for (const sessions of [{}, { admin: 'Cookie: sid=expired' }]) {
    const r = await proof(['run', 'SCRIPT', '--as', 'admin'], { sessions, script: 'export default async () => {};' });
    assert.equal(r.code, 12, r.stdout);
    assert.match(r.stdout, /^monoscope-environment-failed: 12 /m);
    r.cleanup();
  }
});

// Talstack, 2026-12-08: a setup that signed in through the app saved Playwright's storageState, which was
// sent as one garbage cookie, so every page rendered signed out and the proof blamed the pull request.
test('a storageState session signs in, and an unreadable one exits 12', async () => {
  const state = JSON.stringify({ cookies: [{ name: 'sid', value: 'good', domain: '127.0.0.1', path: '/', expires: -1, httpOnly: true, secure: false, sameSite: 'Lax' }], origins: [] }, null, 2);
  const ok = await proof(['run', 'SCRIPT', '--as', 'admin'], { sessions: { admin: state }, script: `export default async ({ page, check }) => { check('signed in', await page.title() === 'Board'); };` });
  assert.equal(ok.code, 0, ok.stdout);
  ok.cleanup();
  for (const admin of [state.replace('127.0.0.1', 'other.invalid'), '{"origins":[]}', '{"origins":[{"origin":"https://other.invalid","localStorage":[{"name":"id","value":"private"}]}]}']) {
    const bad = await proof(['run', 'SCRIPT', '--as', 'admin'], { appUrl: `${url}account`, sessions: { admin }, script: 'export default async () => {};' });
    assert.equal(bad.code, 12, bad.stdout);
    assert.match(bad.stdout, /^monoscope-environment-failed: 12 .*admin/m);
    assert.doesNotMatch(bad.stdout, /private/);
    bad.cleanup();
  }
});

test('a localStorage login survives a fresh page and cannot carry over to another role', async () => {
  const local = JSON.stringify({ cookies: [{ name: 'id', value: 'private', domain: 'other.invalid', path: '/' }], origins: [
    { origin: new URL(url).origin, localStorage: [{ name: 'member', value: 'Ada' }] },
    { origin: 'https://other.invalid', localStorage: [{ name: 'member', value: 'Eve' }] },
  ] });
  const result = await proof(['run', 'SCRIPT', '--as', 'member'], {
    appUrl: `${url}account`, sessions: { member: local, admin: 'sid=good' },
    script: `export default async ({ page, as, check }) => {
      await page.reload();
      const state = await page.context().storageState();
      check('app only', state.origins.length === 1 && state.cookies.length === 0);
      check('member', await page.evaluate(() => localStorage.member === 'Ada'));
      await page.evaluate(() => {
        sessionStorage.name = 'old';
        return new Promise((resolve, reject) => {
          const req = indexedDB.open('member');
          req.onsuccess = () => { req.result.close(); resolve(); };
          req.onerror = () => reject(req.error);
        });
      });
      await page.goto('about:blank');
      await as('admin');
      check('admin only', await page.evaluate(async () =>
        !localStorage.member && !sessionStorage.name && !(await indexedDB.databases()).length && document.cookie === 'sid=good'));
      await page.evaluate(() => { sessionStorage.name = 'new'; });
      await page.reload();
      check('keeps new session', await page.evaluate(() => sessionStorage.name === 'new'));
    };`
  });
  assert.equal(result.code, 0, result.stdout);
  result.cleanup();
});

// Talstack's app answers a signed-out visitor with a 404 page, not a redirect: a session it does not accept
// must still read as a rejected login, never as the app rendering a page.
test('a session that lands on an error page exits 12', async () => {
  const r = await proof(['run', 'SCRIPT', '--as', 'admin'], { appUrl: `${url}gated`, sessions: { admin: 'Cookie: sid=expired' }, script: 'export default async () => {};' });
  assert.equal(r.code, 12, r.stdout);
  assert.match(r.stdout, /^monoscope-environment-failed: 12 .*\(404\)/m);
  r.cleanup();
});

test('smoke saves a still per role and reports the first rejected login', async () => {
  const ok = await proof(['smoke'], { sessions: { admin: 'Cookie: sid=good', member: 'Authorization: Bearer good' } });
  assert.equal(ok.code, 0, ok.stdout);
  assert.match(ok.stdout, /^proof-browser-smoke: ok admin,member$/m);
  assert.deepEqual(readdirSync(join(ok.dir, 'smoke')).sort(), ['admin.png', 'member.png']);
  ok.cleanup();
  const bad = await proof(['smoke'], { sessions: { admin: 'Cookie: sid=good', member: 'Cookie: sid=bad' } });
  assert.equal(bad.code, 12, bad.stdout);
  assert.match(bad.stdout, /^proof-browser-smoke: failed 12 member's session was rejected/m);
  bad.cleanup();
});

test('a warming app gets another probe before recording', async t => {
  let probes = 0;
  const warming = createServer((req, res) => {
    if (++probes === 1) return req.socket.destroy();
    res.setHeader('content-type', 'text/html').end(page);
  });
  await new Promise(done => warming.listen(0, '127.0.0.1', done));
  t.after(() => warming.close());
  const r = await proof(['run', 'SCRIPT'], {
    appUrl: `http://127.0.0.1:${warming.address().port}/`,
    script: "export default async ({ page, check }) => { await page.goto('/'); check('loaded', await page.title() === 'Board'); };",
  });
  t.after(r.cleanup);
  assert.equal(r.code, 0, r.stdout);
});

// Talstack #808: the app answered 500 on both revisions and the recording blamed the pull request.
test('an app answering 500 is retried, and one that stays broken exits 11', async t => {
  let probes = 0;
  const broken = createServer((req, res) => (++probes < 3 || req.url === '/down' ? res.writeHead(500).end('boom') : res.setHeader('content-type', 'text/html').end(page)));
  await new Promise(done => broken.listen(0, '127.0.0.1', done));
  t.after(() => broken.close());
  const base = `http://127.0.0.1:${broken.address().port}`;
  const recovered = await proof(['run', 'SCRIPT'], { appUrl: `${base}/`, script: 'export default async () => {};' });
  t.after(recovered.cleanup);
  assert.equal(recovered.code, 0, recovered.stdout);
  const down = await proof(['run', 'SCRIPT'], { appUrl: `${base}/down`, script: 'export default async () => {};' });
  t.after(down.cleanup);
  assert.equal(down.code, 11, down.stdout);
  assert.match(down.stdout, /^monoscope-environment-failed: 11 .*returned HTTP 500/m);
});

// Talstack #810 bundled four claims in one recording and one failing chart check sank the rest; #836 fixed a console error.
test('claims run independently, wait for htmx to settle and see console errors', async () => {
  const r = await proof(['run', 'SCRIPT', '--as', 'admin', '--console-panel'], { sessions: { admin: 'Cookie: sid=good' }, script: `export default async ({ page, claim, check, waitIdle, expectNoConsoleErrors }) => {
    await page.goto('/noisy');
    await claim('Console stays clean', async () => expectNoConsoleErrors('no console errors'));
    await claim('Analytics card loads', async () => {
      check('settled', await waitIdle({ timeout: 2000 }));
      check('card shown', await page.locator('#late').isVisible());
      check('panel shows the error', await page.getByText("'#cycleDropdown' is null").count() === 1);
    });
    await claim('Export button exists', async () => { throw new Error('no Export button'); });
  };` });
  assert.equal(r.code, 1, r.stdout);
  assert.match(r.stdout, /^FAIL no console errors: '#cycleDropdown' is null$/m);
  assert.match(r.stdout, /^CLAIM_FAIL Console stays clean$/m);
  assert.match(r.stdout, /^CLAIM_PASS Analytics card loads$/m);
  assert.match(r.stdout, /^CLAIM_FAIL Export button exists$/m);
  assert.match(r.stdout, /^console errors \(1\):/m);
  assert.match(r.read('chapters.tsv'), /Console stays clean\n.*Analytics card loads\n.*Export button exists\n$/);
  r.cleanup();
});
