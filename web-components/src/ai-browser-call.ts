// <ai-browser-call data-tool data-args data-call data-answer>: a call the AI assistant made against
// this tab. Execution is owned per tab; its answer is retained until the server acknowledges it.
// The answer is plain text the model reads, so the page is described as one control per line.

const CONTROLS = 'a[href], button, input:not([type=hidden]), select, textarea, summary, [role=button], [role=tab], [role=menuitem], [role=option], [role=checkbox], [role=switch]';
// The assistant's own chrome is not part of the page it is asked about.
const OUTSIDE = '#ai-dock, #cmd-palette-backdrop';
// Deletions and confirmations a person must give stay theirs: such controls get no ref to click or fill.
const HUMAN_ONLY = '[hx-delete], [data-hx-delete], [data-human-confirm]';
// The server refuses changes from the assistant's requests (agentChangesRefused), so what would send one gets no ref.
const CHANGES = ['post', 'put', 'patch'].map(verb => `[hx-${verb}], [data-hx-${verb}]`).join(', ');
const LIMIT = 8000;

// Requests the tab sends between an assistant action and the person's next own input are the assistant's.
let assistantActed = false;
let refused = false;
document.addEventListener('htmx:config:request', e => {
  if (assistantActed) (e as CustomEvent).detail.ctx.request.headers['X-Monoscope-Agent'] = '1';
});
document.addEventListener('htmx:after:request', e => {
  const { request, response } = (e as CustomEvent).detail.ctx;
  if (request.headers['X-Monoscope-Agent'] && response?.status === 403) refused = true;
});
for (const type of ['pointerdown', 'keydown']) document.addEventListener(type, e => { if (e.isTrusted) assistantActed = false; }, true);

const visible = (el: Element) => !el.closest(OUTSIDE) && el.getClientRects().length > 0;
const label = (el: HTMLElement) =>
  (el.getAttribute('aria-label') || el.innerText || el.getAttribute('placeholder') || el.title || el.getAttribute('name') || '')
    .replace(/\s+/g, ' ')
    .trim()
    .slice(0, 80);

export function snapshot(): string {
  document.querySelectorAll('[data-ai-ref]').forEach(el => el.removeAttribute('data-ai-ref'));
  const lines = [`URL: ${location.pathname}${location.search}`, `Title: ${document.title}`];
  document.querySelectorAll<HTMLElement>('h1, h2, h3').forEach(h => visible(h) && label(h) && lines.push(`${h.tagName.toLowerCase()} ${label(h)}`));
  document.querySelectorAll<HTMLElement>(CONTROLS).forEach(el => {
    const submit = el as HTMLButtonElement;
    if (!visible(el) || submit.disabled || el.closest(HUMAN_ONLY) || el.matches(CHANGES) || (submit.type === 'submit' && submit.form?.matches(CHANGES))) return;
    const ref = `r${crypto.getRandomValues(new Uint32Array(4)).join('-')}`;
    el.dataset.aiRef = ref;
    const input = el instanceof HTMLInputElement || el instanceof HTMLTextAreaElement || el instanceof HTMLSelectElement ? el : null;
    const kind = el.getAttribute('role') || (el instanceof HTMLInputElement ? `input ${el.type}` : el.tagName.toLowerCase());
    const state =
      el instanceof HTMLInputElement && ['checkbox', 'radio'].includes(el.type) ? (el.checked ? ' checked' : ' unchecked')
      : input?.value ? ` value="${input.value.slice(0, 60)}"`
      : '';
    const href = el instanceof HTMLAnchorElement ? ` -> ${el.getAttribute('href')}` : '';
    lines.push(`[${ref}] ${kind} "${label(el)}"${state}${href}`);
  });
  const text = lines.join('\n');
  return text.length > LIMIT ? `${text.slice(0, LIMIT)}\n(truncated)` : text;
}

const sleep = (ms: number) => new Promise(resolve => setTimeout(resolve, ms));

// An action may start htmx requests; answer once none is in flight, within five seconds.
async function settle() {
  const end = Date.now() + 5000;
  await sleep(300);
  while (document.querySelector('.htmx-request') && Date.now() < end) await sleep(100);
  await sleep(150);
}

function target(ref: string): HTMLElement {
  const el = document.querySelector<HTMLElement>(`[data-ai-ref="${CSS.escape(ref)}"]`);
  if (!el) throw new Error(`No control ${ref} on the page now; call read_page again.`);
  return el;
}

async function act(ref: string, done: string, run: (el: HTMLInputElement) => void) {
  const el = target(ref) as HTMLInputElement;
  assistantActed = true;
  refused = false;
  run(el);
  await settle();
  return `${done} ${ref}.${refused ? " The site refused the change it started: changes need the person's own click, or a project tool." : ''}\n\n${snapshot()}`;
}

const tools: Record<string, (args: Record<string, string>) => Promise<string>> = {
  read_page: async () => snapshot(),
  click: ({ ref }) => act(ref, 'Clicked', el => el.click()),
  fill: ({ ref, value }) =>
    act(ref, 'Filled', el => {
      // The prototype's setter, so frameworks that track the value see the change.
      Object.getOwnPropertyDescriptor(Object.getPrototypeOf(el), 'value')?.set?.call(el, value);
      el.dispatchEvent(new Event('input', { bubbles: true }));
      el.dispatchEvent(new Event('change', { bubbles: true }));
    }),
};

type SavedCall = { kind: 'started' } | { kind: 'ready'; result: string } | { kind: 'answered' };
type CallState = SavedCall | { kind: 'unseen' } | { kind: 'unavailable' };

const loadCall = (key: string, call: string): CallState => {
  try {
    const raw = sessionStorage.getItem(key);
    if (raw === null) return { kind: sessionStorage.getItem(`ai-browser-call:${call}`) === null ? 'unseen' : 'started' };
    const value: unknown = JSON.parse(raw);
    if (value !== null && typeof value === 'object' && 'kind' in value) {
      if (value.kind === 'started' || value.kind === 'answered') return { kind: value.kind };
      if (value.kind === 'ready' && 'result' in value && typeof value.result === 'string') return { kind: 'ready', result: value.result };
    }
  } catch { /* Unknown persisted state must never authorize another click. */ }
  return { kind: 'unavailable' };
};

const saveCall = (key: string, state: SavedCall): boolean => {
  try {
    sessionStorage.setItem(key, JSON.stringify(state));
    return true;
  } catch { return false; }
};

async function runCall(key: string, call: string, answer: string, tool: string, args: string) {
  const state = loadCall(key, call);
  const storageError = 'Error: Session storage is unavailable. The browser action was not repeated.';
  let result: string;
  switch (state.kind) {
    case 'answered': return;
    case 'ready': result = state.result; break;
    case 'started': result = 'Error: The page reloaded before the browser action returned its answer. It may have completed. Read the page again before another action.'; break;
    case 'unavailable': result = storageError; break;
    case 'unseen':
      if (!saveCall(key, { kind: 'started' })) { result = storageError; break; }
      try {
        const run = tools[tool];
        if (!run) throw new Error(`Unknown browser tool ${tool}`);
        result = await run(JSON.parse(args));
      } catch (e) {
        result = `Error: ${e instanceof Error ? e.message : String(e)}`;
      }
      break;
    default: return state satisfies never;
  }
  saveCall(key, { kind: 'ready', result });
  for (;;) {
    let delay = 1000;
    try {
      const response = await fetch(answer, { method: 'POST', body: new URLSearchParams({ call, result }), signal: AbortSignal.timeout(10_000) });
      if (response.redirected) return;
      if (response.ok) { saveCall(key, { kind: 'answered' }); return; }
      if (response.status < 500 && response.status !== 408 && response.status !== 429) return;
      const retryAfter = response.headers.get('Retry-After');
      if (retryAfter !== null) {
        const seconds = Number(retryAfter);
        const requested = Number.isFinite(seconds) ? seconds * 1000 : Date.parse(retryAfter) - Date.now();
        if (Number.isFinite(requested)) delay = Math.max(1000, Math.min(2_147_483_647, requested));
      }
    } catch { /* Keep the result until the answer endpoint acknowledges it. */ }
    await sleep(delay);
  }
}

// A click can replace its own element. The call owns execution and delivery across those mounts.
const activeCalls = new Map<string, Promise<void>>();

class AiBrowserCall extends HTMLElement {
  connectedCallback() {
    const { tool = '', args = '{}', call = '', answer = '' } = this.dataset;
    if (!call || !answer) return;
    const key = `ai-browser-call:${JSON.stringify([answer, call])}`;
    if (!activeCalls.has(key)) {
      const task = Promise.resolve().then(() => runCall(key, call, answer, tool, args)).finally(() => activeCalls.delete(key));
      activeCalls.set(key, task);
    }
  }
}

if (!customElements.get('ai-browser-call')) customElements.define('ai-browser-call', AiBrowserCall);
