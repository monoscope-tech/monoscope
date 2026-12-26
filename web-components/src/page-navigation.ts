// Page-to-page navigation inside one document. Links swap three regions (navTabAttrs in
// Utils.hs); Back and Forward do the same here, because htmx's own restore rebuilds the whole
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
(window as any).navigation?.addEventListener('navigate', () => {
  const key = entryKey();
  if (key) scrollTops.set(key, main()?.scrollTop ?? 0);
});

let restoring: AbortController | undefined;
document.addEventListener('htmx:before:history:restore', (e) => {
  if (!main() || !document.getElementById('main-sidenav')) return;
  e.preventDefault();
  restoring?.abort();
  restoring = new AbortController();
  const { signal } = restoring;
  void (window as any).htmx
    .ajax('GET', (e as CustomEvent).detail.path, {
      target: '#main-content',
      select: '#main-content',
      selectOOB: '#main-sidenav:outerMorph,#main-navbar:outerMorph',
      swap: 'outerMorph',
      request: { headers: { 'HX-History-Restore-Request': 'true' }, signal },
    })
    .then(() => {
      if (!signal.aborted) main()?.scrollTo({ top: scrollTops.get(entryKey() ?? '') ?? 0 });
    });
});
document.addEventListener('htmx:before:request', (e) => {
  // A link followed while a restore is in flight wins; the late page must not replace it.
  if ((e as CustomEvent).detail.ctx.request.headers['HX-Boosted']) restoring?.abort();
});
