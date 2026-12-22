#!/usr/bin/env node
// proof-browser run <script.mjs> [--as <role>] [--width <px>] [--console-panel] | proof-browser smoke. Contract: README.md.
import { existsSync, mkdirSync, readFileSync, readdirSync, renameSync, rmSync, statSync, writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';
import { setTimeout as sleep } from 'node:timers/promises';
import { parseArgs } from 'node:util';

// Guest commands run with a reset environment, so the kit finds its own browsers.
if (existsSync('/opt/proof-kit/browsers')) process.env.PLAYWRIGHT_BROWSERS_PATH ??= '/opt/proof-kit/browsers';
const { chromium } = await import('playwright');

const proofDir = process.env.PROOF_DIR ?? '/tmp/proof', media = process.env.PROOF_MEDIA ?? '/tmp/monoscope-proof-media';
const loginPath = /(^|\/)(log-?in|sign-?in|sign_in|users\/sign_in)(\/|\.|$)/i;
class Fatal extends Error { constructor(code, message) { super(message); this.code = code; } }
// The host reads this marker, not the exit code, to tell Monoscope's environment from the pull request.
const environmentFailed = (error) => `monoscope-environment-failed: ${error.code} ${error.message.split('\n')[0]}`;

async function appUrl() {
  let url;
  try { url = readFileSync(join(proofDir, 'app-url'), 'utf8').split('\n')[0].trim(); } catch {}
  if (!url) throw new Fatal(11, `no app URL in ${proofDir}/app-url`);
  const deadline = AbortSignal.timeout(10000);
  let status;
  for (let delay = 100; ; delay = Math.min(delay * 2, 1000)) {
    try {
      const response = await fetch(url, { redirect: 'manual', signal: deadline });
      await response.body?.cancel();
      // A 500 is an app that started broken (Talstack #808), not one answering: recording it shows nothing.
      if (response.status < 500) return url;
      status = response.status;
    } catch (error) {
      if (!['ECONNREFUSED', 'ECONNRESET', 'UND_ERR_SOCKET'].includes(error.cause?.code)) break;
    }
    if (deadline.aborted) break;
    await sleep(delay, undefined, { signal: deadline }).catch(() => {});
  }
  throw new Fatal(11, status ? `${url} returned HTTP ${status}` : `${url} is not answering`);
}

async function launch() {
  try { return await chromium.launch({ args: ['--font-render-hinting=none'] }); }
  catch (error) { throw new Fatal(10, `Chromium did not launch: ${error.message.split('\n')[0]}`); }
}

// A session file holds one `Cookie: …` or `Authorization: …` line, a bare `name=value` cookie, or the
// storageState JSON a Playwright sign-in saves. Anything else is refused, never sent as a cookie.
async function signIn(page, url, role) {
  let text;
  try { text = readFileSync(join(proofDir, 'sessions', role), 'utf8').trim(); } catch {}
  if (!text) throw new Fatal(12, `no session for ${role} in ${proofDir}/sessions`);
  const unreadable = () => new Fatal(12, `${role}'s session file is not a Cookie or Authorization line, name=value cookies, or a storageState with local login data`);
  const context = page.context(), { origin, hostname } = new URL(url);
  await context.unrouteAll();
  if (page.url() !== 'about:blank') await page.goto('about:blank');
  if (text.startsWith('{')) {
    try {
      const { cookies: saved = [], origins = [] } = JSON.parse(text);
      const cookies = saved.filter(cookie => cookie.url ? new URL(cookie.url).origin === origin
        : cookie.domain === hostname || (cookie.domain?.startsWith('.') && ('.' + hostname).endsWith(cookie.domain)));
      const local = origins.filter(entry => entry.origin === origin);
      if (!cookies.length && !local.some(entry => entry.localStorage?.length || entry.indexedDB?.length)) throw unreadable();
      await context.setStorageState({ cookies, origins: local });
    } catch { throw unreadable(); }
  } else {
    await context.setStorageState({ cookies: [], origins: [] });
    const [, name, value] = /^(cookie|authorization):\s*(.*)$/i.exec(text.split('\n')[0]) ?? [, 'cookie', text.split('\n')[0]];
    if (name.toLowerCase() === 'cookie') {
      const pairs = value.split(';').map(pair => pair.trim()).filter(Boolean);
      if (!pairs.length || pairs.some(pair => pair.indexOf('=') < 1)) throw unreadable();
      await context.addCookies(pairs.map(pair => ({ name: pair.slice(0, pair.indexOf('=')), value: pair.slice(pair.indexOf('=') + 1), url: origin })));
    } else await context.route(target => target.origin === origin, route => route.continue({ headers: { ...route.request().headers(), authorization: value } }));
  }
  // Playwright restores localStorage and IndexedDB, but sessionStorage belongs to this tab.
  const reset = await page.addInitScript(app => { if (location.origin === app) sessionStorage.clear(); }, origin);
  const response = await page.goto(url).finally(() => reset.dispose());
  // An app that answers a signed-out visitor with an error page instead of a login redirect (Talstack's 404) shows the
  // same thing: the session was not accepted.
  if ((response?.status() ?? 0) >= 400 || loginPath.test(new URL(page.url()).pathname)) throw new Fatal(12, `${role}'s session was rejected: landed on ${page.url()} (${response?.status()})`);
}

// Fatal codes win; otherwise 1 when any check failed. Every still and the video are saved first.
const outcome = (failure, failed) => failure ? (failure instanceof Fatal ? failure.code : 1) : failed ? 1 : 0;

async function run(script, { as, width, 'console-panel': consolePanel }) {
  const results = [], chapters = [], consoleErrors = [];
  const check = (name, ok) => { results.push(!!ok); console.log(`${ok ? 'PASS' : 'FAIL'} ${name}`); return !!ok; };
  let browser, context, page, failure;
  try {
    const url = await appUrl();
    browser = await launch();
    const viewport = { width: Number(width), height: 800 };
    mkdirSync(join(media, '.video'), { recursive: true });
    context = await browser.newContext({ baseURL: url, viewport, deviceScaleFactor: 2, recordVideo: { dir: join(media, '.video'), size: viewport } });
    context.setDefaultTimeout(5000);
    context.setDefaultNavigationTimeout(20000);
    // A dot where the pointer is, so the video shows each click.
    await context.addInitScript(() => addEventListener('DOMContentLoaded', () => {
      const dot = document.documentElement.appendChild(document.createElement('div'));
      dot.style.cssText = 'position:fixed;z-index:2147483647;left:-40px;width:16px;height:16px;margin:-8px 0 0 -8px;border-radius:50%;background:#2f6fedaa;border:2px solid #fff;pointer-events:none;transition:scale .1s';
      addEventListener('mousemove', (e) => { dot.style.left = e.clientX + 'px'; dot.style.top = e.clientY + 'px'; }, true);
      addEventListener('mousedown', () => { dot.style.scale = '.6'; }, true);
      addEventListener('mouseup', () => { dot.style.scale = ''; }, true);
    }));
    // Console errors in the video, as a reviewer with devtools open would see them (Talstack #836).
    if (consolePanel) await context.addInitScript(() => {
      const lines = [], error = console.error.bind(console);
      let panel;
      const fmt = (a) => { try { return a instanceof Error ? a.message : typeof a === 'object' && a ? JSON.stringify(a) : String(a); } catch { return '[unprintable]'; } };
      const render = () => { if (panel) panel.textContent = lines.length ? lines.join('\n') : 'Console: no errors'; };
      const show = (text) => { lines.push(text); render(); };
      console.error = (...args) => { show(args.map(fmt).join(' ')); error(...args); };
      addEventListener('error', (e) => show(e.message));
      addEventListener('unhandledrejection', (e) => show(String(e.reason)));
      addEventListener('DOMContentLoaded', () => {
        panel = document.documentElement.appendChild(document.createElement('pre'));
        panel.style.cssText = 'position:fixed;z-index:2147483646;right:8px;bottom:8px;max-width:45vw;max-height:30vh;overflow:hidden;margin:0;padding:6px 8px;font:11px/1.4 monospace;white-space:pre-wrap;color:#ffb4ab;background:#1e1e1ee6;border-radius:6px;pointer-events:none';
        render();
      });
    });
    page = await context.newPage();
    page.on('console', (message) => { if (message.type() === 'error') consoleErrors.push(message.text()); });
    page.on('pageerror', (error) => consoleErrors.push(error.message));
    const started = Date.now();
    const kit = {
      page,
      as: (role) => signIn(page, url, role),
      chapter: (text) => { chapters.push(`${((Date.now() - started) / 1000).toFixed(1)}\t${text}`); console.log(`== ${text}`); },
      check,
      consoleErrors: () => [...consoleErrors],
      clearConsoleErrors: () => { consoleErrors.length = 0; },
      expectNoConsoleErrors: (name) => check(`${name}${consoleErrors.length ? `: ${consoleErrors.join(' | ')}` : ''}`, !consoleErrors.length),
      // Lazy htmx cards and fetches settle before an assertion reads them (Talstack #810 reported loading cards as differs).
      waitIdle: async ({ timeout = 10000 } = {}) => {
        const deadline = Date.now() + timeout;
        // An SSE or long-poll page never goes network-idle, so cap that wait and always leave room for the DOM quiet window.
        await page.waitForLoadState('networkidle', { timeout: Math.min(Math.max(timeout - 500, 0), 3000) }).catch(() => {});
        for (let quiet = Date.now(); Date.now() < deadline; await sleep(50)) {
          if (await page.locator('.htmx-request, .htmx-settling, .htmx-swapping, [aria-busy="true"]').count()) quiet = Date.now();
          else if (Date.now() - quiet >= 200) return true;
        }
        return false;
      },
      // One claim of several in a recording: its failure is reported and the next claim still runs.
      claim: async (name, body) => {
        const before = results.length;
        kit.chapter(name);
        try { await body(); }
        catch (error) {
          if (error instanceof Fatal) throw error;
          check(`${name}: ${error.message.split('\n')[0]}`, false);
          console.log(await page.locator('body').ariaSnapshot().catch(() => ''));
        }
        const ok = !results.slice(before).includes(false);
        console.log(`${ok ? 'CLAIM_PASS' : 'CLAIM_FAIL'} ${name}`);
        return ok;
      },
      shot: async (name, locator) => {
        const box = await locator.boundingBox();
        if (!box || box.width < 240) return check(`${name}: frame is ${box ? Math.round(box.width) : 0} CSS px wide; screenshot a container at least 240 wide`, false);
        await locator.screenshot({ path: join(media, `${name.replace(/[^A-Za-z0-9 _.-]/g, ' ')}.png`) });
        return true;
      },
    };
    if (as) await kit.as(as);
    await (await import(pathToFileURL(resolve(script)).href)).default(kit);
  } catch (error) {
    failure = error;
    console.log(error instanceof Fatal ? environmentFailed(error) : `FAIL ${error.message}`);
    if (!(error instanceof Fatal) && page) console.log(await page.locator('body').ariaSnapshot().catch(() => ''));
  } finally {
    if (consoleErrors.length) console.log(`console errors (${consoleErrors.length}):\n${consoleErrors.slice(0, 10).map(e => `  ${e.split('\n')[0]}`).join('\n')}`);
    if (page) writeFileSync(join(media, 'page.tsv'), `${await page.title().catch(() => '')}\t${page.url().replace(/^https?:\/\//, '')}\n`);
    await context?.close();
    const video = await page?.video()?.path().catch(() => undefined);
    if (video && existsSync(video) && statSync(video).size) renameSync(video, join(media, 'walkthrough.webm'));
    rmSync(join(media, '.video'), { recursive: true, force: true });
    if (chapters.length) writeFileSync(join(media, 'chapters.tsv'), chapters.join('\n') + '\n');
    await browser?.close();
  }
  return outcome(failure, results.includes(false));
}

// Opens the app as each role with a session file and saves <role>.png to $PROOF_DIR/smoke.
async function smoke() {
  const out = join(proofDir, 'smoke'), passed = [];
  let browser, failure;
  try {
    const url = await appUrl();
    browser = await launch();
    const roles = (() => { try { return readdirSync(join(proofDir, 'sessions')).filter(role => !role.startsWith('.') && statSync(join(proofDir, 'sessions', role)).size); } catch { return []; } })();
    if (!roles.length) throw new Fatal(12, `no sessions in ${proofDir}/sessions`);
    mkdirSync(out, { recursive: true });
    for (const role of roles) {
      const context = await browser.newContext({ viewport: { width: 1280, height: 800 }, deviceScaleFactor: 2 }), page = await context.newPage();
      try { await signIn(page, url, role); passed.push(role); }
      catch (error) { failure ??= error; console.log(error.message); }
      finally { await page.screenshot({ path: join(out, `${role}.png`) }).catch(() => {}); await context.close(); }
    }
  } catch (error) { failure = error; console.log(error.message); }
  finally { await browser?.close(); }
  const code = outcome(failure, false);
  if (failure instanceof Fatal) console.log(environmentFailed(failure));
  console.log(code ? `proof-browser-smoke: failed ${code} ${failure.message.split('\n')[0]}` : `proof-browser-smoke: ok ${passed.join(',')}`);
  return code;
}

const { positionals: [command, script], values } = parseArgs({ allowPositionals: true, options: { as: { type: 'string' }, width: { type: 'string', default: '1280' }, 'console-panel': { type: 'boolean' } } });
if (command === 'run' && script) process.exit(await run(script, values));
else if (command === 'smoke') process.exit(await smoke());
else { console.error('usage: proof-browser run <script.mjs> [--as <role>] [--width <px>] [--console-panel] | proof-browser smoke'); process.exit(2); }
