import { readFileSync } from 'node:fs';
import { join } from 'node:path';
import { beforeAll, beforeEach, expect, test, vi } from 'vitest';

// The shipped htmx: it decides whether a redirecting answer's toast is seen before the page goes.
const htmxSource = readFileSync(join(__dirname, '../../static/public/assets/deps/htmx/htmx-4.0.0.min.js'), 'utf8');
const toast = [['success', 'Project deleted', 'It is gone']];
let htmx: any;

beforeAll(async () => {
  Object.defineProperty(document, 'adoptedStyleSheets', { value: [], writable: true, configurable: true });
  CSSStyleSheet.prototype.replaceSync = () => {};
  const evaluate = XPathExpression.prototype.evaluate;
  XPathExpression.prototype.evaluate = function (node, type = 0, result = null) { return evaluate.call(this, node, type, result); };
  htmx = new Function(`${htmxSource}; return htmx;`)();
  await import('../src/redirect-toasts');
});
beforeEach(() => sessionStorage.clear());

// What the page a click leads to shows: the toasts fired as it loads.
const shownOnNextPage = async (headers: Record<string, string>) => {
  htmx._loc = { href: '' };
  vi.stubGlobal('fetch', async () => new Response('', { headers: { 'Content-Type': 'text/html', ...headers } }));
  document.body.innerHTML = '<button hx-post="/x" hx-swap="none">go</button>';
  htmx.process(document.body);
  const finished = new Promise((r) => document.addEventListener('htmx:finally:request', r, { once: true }));
  document.querySelector('button')!.click();
  await finished;
  const shown: unknown[] = [];
  const collect = (e: Event) => shown.push((e as CustomEvent).detail.value);
  document.body.addEventListener('triggerToast', collect);
  document.dispatchEvent(new Event('DOMContentLoaded'));
  document.dispatchEvent(new Event('DOMContentLoaded'));
  document.body.removeEventListener('triggerToast', collect);
  return shown;
};
const trigger = { 'HX-Trigger': JSON.stringify({ triggerToast: { value: toast } }) };

test.each([
  ['a redirect within the app: once, on the page it opens', { ...trigger, 'HX-Redirect': '/p/1/monitors' }, [toast]],
  ['no redirect: this page showed it', trigger, []],
  ['a redirect to another site: nothing waits for the next visit', { ...trigger, 'HX-Redirect': 'https://checkout.example/' }, []],
  ['a redirect whose trigger is a bare event name', { 'HX-Redirect': '/', 'HX-Trigger': 'closeModal' }, []],
  ['a redirect with no toast', { 'HX-Redirect': '/', 'HX-Trigger': '{}' }, []],
])('%s', async (_name, headers, expected) => {
  expect(await shownOnNextPage(headers as Record<string, string>)).toEqual(expected);
});
