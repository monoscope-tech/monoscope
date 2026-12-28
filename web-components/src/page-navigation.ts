// Page-to-page navigation inside one document. Links swap three regions (navTabAttrs in
// Utils.hs, or the click listener below); Back and Forward do the same, because htmx's own restore rebuilds the whole
// <body>: the sidebar blinks and the assistant dock and its running session are thrown away.

const main = () => document.getElementById('main-content');

// htmx restores only entries it marked. Code that syncs a filter into the URL writes its own
// state, and Back onto such an entry then changed the URL under the previous page's content.
for (const method of ['pushState', 'replaceState'] as const) {
  const write = history[method].bind(history);
  history[method] = (state, title, url) => write({ htmx: true, ...state }, title, url);
}

// #main-content outlives the page in it, so its scroll offset is ours to reset and restore.
const scrollTops = new Map<string, number>();
const entryKey = () => (window as any).navigation?.currentEntry?.key as string | undefined;
// htmx restores a page once the address bar already names it, so the page being left is noted here.
let leaving = '';
(window as any).navigation?.addEventListener('navigate', () => {
  leaving = location.href;
  const key = entryKey();
  if (key) scrollTops.set(key, main()?.scrollTop ?? 0);
});

const PAGE = {
  target: '#main-content',
  select: '#main-content',
  selectOOB: '#main-sidenav:outerMorph,#main-navbar:outerMorph',
  swap: 'outerMorph',
};
const isPageSwap = (ctx: any) => ctx?.select === PAGE.select && ctx.request.method === 'GET';
const shellProject = () => (document.getElementById('main-sidenav') ? location.pathname.match(/^\/p\/[^/]+/)?.[0] : undefined);
const inShell = (url: URL) => {
  const project = shellProject();
  return Boolean(project && main() && url.origin === location.origin && (url.pathname + '/').startsWith(project + '/'));
};

// The latest navigation wins: a slow page must not replace the one asked for after it.
let abortCurrent: (() => void) | undefined;
const swapPage = (path: string, extra: object, headers: Record<string, string>, anchor = '') => {
  abortCurrent?.(); // htmx queues requests made from script behind each other
  const aborter = new AbortController();
  return (window as any).htmx
    .ajax('GET', path, { ...PAGE, ...extra, request: { headers: { Accept: 'text/html', ...headers }, mode: 'same-origin', anchor, signal: aborter.signal, abort: () => aborter.abort() } })
    .then(() => !aborter.signal.aborted) as Promise<boolean>;
};

/** Follow `url` from script the way a link would. */
export const visit = (url: string | URL) => {
  const next = new URL(url, location.href);
  if (!inShell(next)) return location.assign(next);
  // push 'true' records where the server's redirects ended, which a path given here would not.
  void swapPage(next.pathname + next.search, { push: 'true', swap: 'outerMorph scroll:top' }, { 'HX-Request': 'true', 'HX-Boosted': 'true' }, next.hash.slice(1));
};

document.addEventListener('htmx:before:history:restore', (e) => {
  if (!inShell(new URL(location.href))) return;
  e.preventDefault();
  void swapPage((e as CustomEvent).detail.path, {}, { 'HX-History-Restore-Request': 'true', 'HX-Current-URL': leaving || location.href }).then((current) => {
    if (current) main()?.scrollTo({ top: scrollTops.get(entryKey() ?? '') ?? 0 });
  });
});

// Every plain link to a page of this project swaps that page in, so it needs no attributes to avoid
// a reload. Listening here rather than boosting from <body> keeps the body's hover preload off long
// lists of links, and runs after a link's own handlers have changed or stopped the click. A click htmx
// takes is stopped by then; its data-htmx-powered mark says less, as hx-live alone earns a link that.
document.addEventListener('click', (e) => {
  if (e.defaultPrevented || e.button || e.metaKey || e.ctrlKey || e.shiftKey || e.altKey) return;
  const link = (e.target as Element | null)?.closest?.<HTMLAnchorElement>('a[href]');
  if (!link || link.hasAttribute('download') || (link.target && link.target !== '_self')) return;
  if (!URL.canParse(link.href)) return;
  const url = new URL(link.href);
  if (!inShell(url) || (url.hash && url.pathname + url.search === location.pathname + location.search)) return;
  e.preventDefault();
  visit(url);
});

// `deferred` asks for a view without its skeleton; it says how to answer, not where the reader is.
document.addEventListener('htmx:before:history:update', (e) => {
  const { history } = (e as CustomEvent).detail;
  const url = new URL(history.path, location.href);
  if (!url.searchParams.has('deferred')) return;
  url.searchParams.delete('deferred');
  history.path = url.pathname + url.search + url.hash;
});

(window as any).htmx?.registerExtension('page-navigation', {
  // Marks only the browser sets, which a morph would strip: the one hyperscript finds what to clean up
  // by, and the user's choice of table columns.
  init: () => (window as any).htmx.config.morphIgnore.push('data-hyperscript-powered', 'data-forced'),
  htmx_before_request(_elt: Element, { ctx }: any) {
    if (!isPageSwap(ctx)) return;
    abortCurrent?.();
    abortCurrent = ctx.request.abort;
  },
  // An element that renders its own children reads the page's query as it connects. Morphed onto the
  // next page's empty copy it would stay connected and end up blank, so let that copy connect instead.
  htmx_before_swap(_elt: Element, { ctx }: any) {
    // A ticked or unticked box likewise ignores the next page's `checked`: Explorer's details panel stayed docked
    // under every page opened from it, as a blank screen below the content.
    if (isPageSwap(ctx)) main()?.querySelectorAll('*').forEach((el) => ((el as any).renderRoot === el || el.id === 'details-drawer-mode') && el.remove());
  },
  // An error page, a download, text or a page with another shell cannot be swapped in; go there instead.
  htmx_after_request(_elt: Element, { ctx }: any) {
    if (!isPageSwap(ctx) || ctx.response.headers.get('HX-Redirect')) return;
    const html = /^text\/html\s*(;|$)/i.test(ctx.response.headers.get('Content-Type') ?? '');
    if (html && ctx.response.status < 400 && ctx.text.includes('id="main-sidenav"')) return;
    location.assign(ctx.response.raw.url || ctx.request.action);
    return false;
  },
  htmx_error(_elt: Element, { ctx, error }: any) {
    if (isPageSwap(ctx) && error?.name !== 'AbortError' && ctx.status.startsWith('error')) location.assign(ctx.request.action);
  },
});
