import { readFileSync } from 'node:fs';
import { join } from 'node:path';
import { afterEach, beforeAll, expect, test, vi } from 'vitest';

// The shipped htmx, so a request it would shape differently fails here.
const htmxSource = readFileSync(join(__dirname, '../../static/public/assets/deps/htmx/htmx-4.0.0.min.js'), 'utf8');
const P = '/p/11111111-1111-1111-1111-111111111111';
const page = (body: string) => `<nav id="main-sidenav">${body}</nav><main id="main-content">${body}</main>`;
const settle = () => new Promise((r) => setTimeout(r, 30));
let htmx: any;

beforeAll(async () => {
  Object.defineProperty(document, 'adoptedStyleSheets', { value: [], writable: true, configurable: true });
  CSSStyleSheet.prototype.replaceSync = () => {};
  const evaluate = XPathExpression.prototype.evaluate;
  XPathExpression.prototype.evaluate = function (node, type = 0, result = null) { return evaluate.call(this, node, type, result); };
  htmx = new Function(`${htmxSource}; return htmx;`)();
  (window as any).htmx = htmx;
  await import('../src/page-navigation');
});
afterEach(() => vi.unstubAllGlobals());

const mount = (links: string) => {
  history.replaceState({}, '', P + '/issues');
  document.body.innerHTML = page('old').replace('<main id="main-content">', `<main id="main-content">${links}`);
  htmx.process(document.body);
};
const answer = (delay: (url: string) => number = () => 0) => {
  const fetch = vi.fn((url: string, { signal }: RequestInit) => new Promise<Response>((resolve, reject) => {
    signal?.addEventListener('abort', () => reject(new DOMException('aborted', 'AbortError')));
    setTimeout(() => resolve(new Response(page(url))), delay(url));
  }));
  vi.stubGlobal('fetch', fetch);
  return fetch;
};

test('a plain link swaps when it stays in the project; any other keeps its own behaviour', async () => {
  const fetch = answer();
  const cases: [string, boolean][] = [
    [`<a id="x" href="${P}/monitors">`, true],
    [`<a id="x" href="/p/22222222-2222-2222-2222-222222222222/">`, false],
    ['<a id="x" href="/logout">', false],
    ['<a id="x" href="https://example.com/x">', false],
    [`<a id="x" download href="${P}/a.csv">`, false],
    [`<a id="x" target="_blank" href="${P}/monitors">`, false],
    [`<a id="x" href="${P}/issues#top">`, false],
    ['<a id="x">', false],
  ];
  for (const [link, swaps] of cases) {
    fetch.mockClear();
    mount(`${link}go</a>`);
    // Decided by the time the event reaches window; stop there so jsdom never navigates.
    let handled = false;
    window.addEventListener('click', (e) => { handled = e.defaultPrevented; e.preventDefault(); }, { once: true });
    document.getElementById('x')!.click();
    await settle();
    expect([link, handled, fetch.mock.calls.length]).toEqual([link, swaps, swaps ? 1 : 0]);
  }
});

test('a link inside an element with its own request opens the link, not that request', async () => {
  const fetch = answer();
  mount(`<div hx-get="${P}/widget" hx-trigger="never" hx-vals='{"w":1}'><a id="x" href="${P}/monitors">go</a></div>`);
  document.getElementById('x')!.click();
  await settle();
  expect(fetch.mock.calls.map(([url]) => url)).toEqual([P + '/monitors']);
  expect((fetch.mock.calls[0][1].headers as Record<string, string>)['HX-Request']).toBe('true');
});

test('the address bar shows where a redirect ended, and keeps the anchor asked for', async () => {
  vi.stubGlobal('fetch', async () => Object.defineProperty(new Response(page('new')), 'url', { value: location.origin + P + '/dashboards/1/tab/overview' }));
  mount(`<a id="x" href="${P}/rum#errors">go</a>`);
  document.getElementById('x')!.click();
  await settle();
  expect(location.pathname + location.hash).toBe(P + '/dashboards/1/tab/overview#errors');
});

test('a state written by a filter sync keeps the mark htmx restores by', () => {
  history.replaceState({ filter: 1 }, '', P + '/issues?since=1H');
  expect(history.state).toEqual({ htmx: true, filter: 1 });
});

test.each([[15, 1], [1, 15]])('the latest of two links wins, whichever answers last (%i, %i)', async (slow, fast) => {
  mount(`<a id="slow" href="${P}/slow">s</a><a id="fast" href="${P}/fast">f</a>`);
  answer((url) => (url.endsWith('slow') ? slow : fast));
  document.getElementById('slow')!.click();
  document.getElementById('fast')!.click();
  const text = () => document.getElementById('main-content')!.textContent;
  // A busy machine can take longer than one settle to swap; the page must then stay.
  await vi.waitFor(() => expect(text()).toBe(P + '/fast'));
  await settle();
  expect(text()).toBe(P + '/fast');
});

test('an element that renders itself is rendered again when its page is swapped for the same page', async () => {
  class Rendered extends HTMLElement {
    renderRoot = this;
    connectedCallback() { this.textContent = `for ${location.search}`; }
  }
  customElements.define('x-rendered', Rendered);
  vi.stubGlobal('fetch', async () => new Response(page('<x-rendered></x-rendered>')));
  mount(`<x-rendered></x-rendered><a id="x" href="${P}/issues?env=b">go</a>`);
  document.getElementById('x')!.click();
  await settle();
  expect(document.querySelector('#main-content x-rendered')!.textContent).toBe('for ?env=b');
});
