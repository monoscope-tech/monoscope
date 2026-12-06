import { afterEach, beforeEach, expect, test, vi } from 'vitest';
import { snapshot } from '../src/ai-browser-call';

const mount = (call: string, answer = '/answer', ref = 'r1') => {
  const element = document.createElement('ai-browser-call');
  Object.assign(element.dataset, { call, answer, tool: 'click', args: JSON.stringify({ ref }) });
  document.body.append(element);
  return element;
};
const result = (post: unknown[]) => (post[1] as RequestInit).body as URLSearchParams;
let clicks = 0;

beforeEach(() => {
  vi.useFakeTimers();
  sessionStorage.clear();
  clicks = 0;
  document.body.innerHTML = '<button data-ai-ref="r1">Run</button>';
  document.querySelector('button')!.onclick = () => { clicks++; };
  vi.stubGlobal('fetch', vi.fn(async () => new Response(null, { status: 204 })));
});
afterEach(() => {
  document.body.replaceChildren();
  vi.useRealTimers();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});

test.each([503, 408, 429, 'network'] as const)('a failed answer POST retries the saved result without clicking again (%s)', async failure => {
  if (failure === 'network') vi.mocked(fetch).mockRejectedValueOnce(new TypeError('Connection lost'));
  else vi.mocked(fetch).mockResolvedValueOnce(new Response(null, { status: failure }));
  mount(`retry-answer-${failure}`);
  await vi.advanceTimersByTimeAsync(1600);
  expect(clicks).toBe(1);
  expect(fetch).toHaveBeenCalledTimes(2);
  expect(result(vi.mocked(fetch).mock.calls[1]).get('result')).toBe(result(vi.mocked(fetch).mock.calls[0]).get('result'));
});

test.each([false, true])('answer retry respects the server delay (HTTP date: %s)', async date => {
  const retryAfter = date ? new Date(Date.now() + 3000).toUTCString() : '3';
  vi.mocked(fetch).mockResolvedValueOnce(new Response(null, { status: 503, headers: { 'Retry-After': retryAfter } }));
  mount(`server-delay-${date}`);
  await vi.advanceTimersByTimeAsync(1600);
  expect(fetch).toHaveBeenCalledOnce();
  await vi.advanceTimersByTimeAsync(3000);
  expect(fetch).toHaveBeenCalledTimes(2);
  expect(clicks).toBe(1);
});

test.each([false, true])('an unacknowledged answer is retained for redelivery (login redirect: %s)', async redirected => {
  vi.mocked(fetch).mockResolvedValueOnce(Object.defineProperty(new Response(null, { status: redirected ? 200 : 403 }), 'redirected', { value: redirected }));
  const element = mount(`saved-answer-${redirected}`);
  await vi.advanceTimersByTimeAsync(500);
  const saved = result(vi.mocked(fetch).mock.calls[0]).get('result');
  element.remove();
  mount(`saved-answer-${redirected}`);
  await vi.advanceTimersByTimeAsync(1500);
  expect(clicks).toBe(1);
  expect(fetch).toHaveBeenCalledTimes(2);
  expect(result(vi.mocked(fetch).mock.calls[1]).get('result')).toBe(saved);
});

test.each([false, true])('an interrupted call reports uncertainty without another click (legacy marker: %s)', async legacy => {
  const call = `interrupted-${legacy}`;
  sessionStorage.setItem(legacy ? `ai-browser-call:${call}` : `ai-browser-call:${JSON.stringify(['/answer', call])}`, legacy ? '' : JSON.stringify({ kind: 'started' }));
  mount(call);
  await vi.advanceTimersByTimeAsync(500);
  expect(clicks).toBe(0);
  expect(fetch).toHaveBeenCalledOnce();
  expect(result(vi.mocked(fetch).mock.calls[0]).get('result')).toContain('may have completed');
});

test('call identifiers are scoped to their answer endpoint', async () => {
  mount('same-provider-id', '/run-one/answer');
  mount('same-provider-id', '/run-two/answer');
  await vi.advanceTimersByTimeAsync(500);
  expect(clicks).toBe(2);
  expect(fetch).toHaveBeenCalledTimes(2);
});

test('duplicate mounts share execution and acknowledged redelivery does nothing', async () => {
  mount('duplicate');
  mount('duplicate');
  await vi.advanceTimersByTimeAsync(500);
  mount('duplicate');
  await vi.advanceTimersByTimeAsync(500);
  expect(clicks).toBe(1);
  expect(fetch).toHaveBeenCalledOnce();
});

test.each(['getItem', 'setItem', 'corrupt'] as const)('unavailable storage prevents an unrecorded click (%s)', async failure => {
  const call = `blocked-storage-${failure}`;
  if (failure === 'corrupt') sessionStorage.setItem(`ai-browser-call:${JSON.stringify(['/answer', call])}`, JSON.stringify({ kind: 'ready', result: null }));
  else vi.spyOn(Storage.prototype, failure).mockImplementation(() => { throw new DOMException('Storage blocked', 'SecurityError'); });
  mount(call);
  await vi.advanceTimersByTimeAsync(500);
  expect(clicks).toBe(0);
  expect(result(vi.mocked(fetch).mock.calls[0]).get('result')).toContain('storage');
});

test('a click that synchronously remounts its own call retains one execution and answer', async () => {
  document.querySelector('button')!.onclick = () => { clicks++; mount('reentrant'); };
  mount('reentrant');
  await vi.advanceTimersByTimeAsync(500);
  expect(clicks).toBe(1);
  expect(fetch).toHaveBeenCalledOnce();
  expect(result(vi.mocked(fetch).mock.calls[0]).get('result')).toContain('Clicked');
});

test('a stale page reference cannot click a replacement control', async () => {
  vi.spyOn(Element.prototype, 'getClientRects').mockReturnValue({ length: 1 } as DOMRectList);
  snapshot();
  const ref = document.querySelector('button')!.dataset.aiRef!;
  document.querySelector('button')!.remove();
  const replacement = document.createElement('button');
  replacement.textContent = 'Replacement';
  replacement.onclick = () => { clicks++; };
  document.body.prepend(replacement);
  snapshot();
  mount('stale-reference', '/answer', ref);
  await vi.advanceTimersByTimeAsync(500);
  expect(clicks).toBe(0);
  expect(result(vi.mocked(fetch).mock.calls[0]).get('result')).toContain('No control');
});

test('clickFillReadonlyPolicy_destructiveControls_getNoRef', async () => {
  vi.spyOn(Element.prototype, 'getClientRects').mockReturnValue({ length: 1 } as DOMRectList);
  vi.stubGlobal('confirm', () => { throw new Error('a native confirm() must not be the only guard'); });
  document.body.innerHTML = `<dialog open>
    <button hx-delete="/p/1/repositories/1">Remove repository</button>
    <button data-hx-delete="/p/1/code_mappings/1">Unlink</button>
    <button data-human-confirm data-hx-post="/p/1/uptime/1/delete">Delete check</button>
    <form hx-delete="/p/1/s3"><button>Remove bucket</button></form>
    <button>Cancel</button>
  </dialog>`;
  const page = snapshot();
  expect([...document.querySelectorAll<HTMLElement>('[data-ai-ref]')].map(el => el.textContent)).toEqual(['Cancel']);
  for (const control of ['Remove repository', 'Unlink', 'Delete check', 'Remove bucket']) expect(page).not.toContain(control);
});

test('clickFillReadonlyPolicy_reachesUncataloguedUiMutations: changes and human reviews get no ref', () => {
  vi.spyOn(Element.prototype, 'getClientRects').mockReturnValue({ length: 1 } as DOMRectList);
  document.body.innerHTML = `<form id="bulk"><input type="checkbox" name="itemId" value="1">
      <button class="btn-disabled" data-hx-post="/p/1/monitors/alerts/bulk_action/delete" data-hx-include="#bulk">Delete</button></form>
    <button data-hx-post="/p/1/settings/integrations/pagerduty/disconnect">Disconnect</button>
    <form data-hx-post="/p/1/settings/integrations/pagerduty"><input name="integration_key"><button type="submit">Connect</button><button type="button">Help</button></form>
    <form data-human-confirm data-hx-post="/p/1/ai/operations/1/review"><button name="decision" value="approved">Approve action</button></form>
    <form data-human-confirm data-hx-post="/p/1/ai/1/routine/policy"><select name="policy"><option>autonomous</option></select><button>Save policy</button></form>`;
  snapshot();
  expect([...document.querySelectorAll<HTMLElement>('[data-ai-ref]')].map(el => el.getAttribute('name') ?? el.textContent)).toEqual(['itemId', 'integration_key', 'Help']);
});

test('agentDrivenRequest_mutatingRoute_isRefused: requests after an assistant action carry the marker until the person acts', async () => {
  const config = () => {
    const detail = { ctx: { request: { headers: {} as Record<string, string> } } };
    document.body.dispatchEvent(new CustomEvent('htmx:config:request', { bubbles: true, detail }));
    return detail.ctx.request.headers['X-Monoscope-Agent'];
  };
  let during: string | undefined;
  document.querySelector('button')!.onclick = () => { clicks++; during = config(); };
  mount('marked');
  await vi.advanceTimersByTimeAsync(500);
  expect([clicks, during, config()]).toEqual([1, '1', '1']);
  // A page script cannot pose as the person.
  document.body.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true }));
  expect(config()).toBe('1');
  // The model learns the site refused the change.
  document.querySelector('button')!.dataset.aiRef = 'r1';
  document.querySelector('button')!.onclick = () => document.body.dispatchEvent(new CustomEvent('htmx:after:request', { bubbles: true, detail: { ctx: { request: { headers: { 'X-Monoscope-Agent': '1' } }, response: { status: 403 } } } }));
  mount('refused');
  await vi.advanceTimersByTimeAsync(500);
  expect(result(vi.mocked(fetch).mock.calls[1]).get('result')).toContain('refused the change');
});
