// Dashboard GridStack lifecycle, layout-shift telemetry, widget adoption, and widget editor chrome.
// Imported eagerly from index.ts so server-rendered dashboard pages invoke thin 1-line initializers.

const w = window as any;

const dashboardGrids = new Map<HTMLElement, () => void>();
const retireGrid = (el: HTMLElement) => {
  for (const gridEl of [el, ...el.querySelectorAll<HTMLElement>('.grid-stack')].reverse()) {
    const dispose = dashboardGrids.get(gridEl);
    dashboardGrids.delete(gridEl);
    dispose?.();
  }
};
const retireRemovedGrids = () => [...dashboardGrids.keys()].filter((el) => !el.isConnected).forEach(retireGrid);

// Before the swap, not after: a morph moves a tile whose id both pages use into the new grid, and
// the old one, while it lives, writes the tile's old position back. A grid that stays is retired too:
// the morph strips the classes and sizes GridStack gave it, so it has to start again.
const retireSwappedGrids = (event: Event) => {
  for (const { target, swapSpec } of (event as CustomEvent).detail?.tasks ?? []) {
    if (!(target instanceof Element) || !/^(inner|outer)/.test(swapSpec?.style ?? '')) continue;
    [...dashboardGrids.keys()].filter((el) => target.contains(el)).forEach(retireGrid);
  }
};

function compactGrid(grid: any, el: Element | null): void {
  if (!el) return;
  const items = Array.from(el.querySelectorAll<HTMLElement & { gridstackNode?: any }>(':scope > .grid-stack-item')).sort(
    (a, b) => (a.gridstackNode?.y || 0) - (b.gridstackNode?.y || 0),
  );
  const rows: Record<number, Array<HTMLElement & { gridstackNode?: any }>> = {};
  items.forEach(item => {
    const y = item.gridstackNode?.y || 0;
    (rows[y] = rows[y] || []).push(item);
  });
  let nextY = 0;
  let needsUpdate = false;
  const updates: Array<{ item: HTMLElement; y: number }> = [];
  Object.keys(rows)
    .map(Number)
    .sort((a, b) => a - b)
    .forEach(y => {
      rows[y].forEach(item => {
        if (item.gridstackNode?.y !== nextY) {
          updates.push({ item, y: nextY });
          needsUpdate = true;
        }
      });
      nextY += Math.max(...rows[y].map(item => item.gridstackNode?.h || 1));
    });
  if (needsUpdate) {
    grid.batchUpdate();
    updates.forEach(({ item, y }) => grid.update(item, { y }));
    grid.batchUpdate(false);
  }
}

function hookDashboardDocumentOnce(): void {
  if (w.__dashboardDocHooked) return;
  w.__dashboardDocHooked = true;
  document.addEventListener('widget-remove-requested', (e: Event) => {
    const detail = (e as CustomEvent).detail;
    const widgetEl = document.getElementById(`${detail.widgetId}_widgetEl`);
    const gridEl = widgetEl?.closest<HTMLElement & { gridstack?: any }>('.grid-stack');
    if (widgetEl && gridEl?.gridstack) gridEl.gridstack.removeWidget(widgetEl, true);
  });

  document.addEventListener('change', (e: Event) => {
    const target = e.target as HTMLInputElement | null;
    if (!target?.classList?.contains('wgt-collapse')) return;
    const parentWidget = target.closest<HTMLElement>('.grid-stack-item');
    const grid = (parentWidget?.closest('.grid-stack') as any)?.gridstack;
    if (!parentWidget || !grid) return;
    requestAnimationFrame(() => {
      if (!parentWidget.isConnected || grid.el?.gridstack !== grid) return;
      const isCollapsed = target.checked;
      parentWidget.dataset.collapseAction = 'true';
      if (isCollapsed) {
        grid.update(parentWidget, { h: 1 });
      } else {
        const nestedInstance = (parentWidget.querySelector('.nested-grid') as any)?.gridstack;
        const items: any[] = nestedInstance?.getGridItems() || [];
        const maxRow = Math.max(1, ...items.map(item => (item.gridstackNode?.y || 0) + (item.gridstackNode?.h || 1)));
        grid.update(parentWidget, { h: 1 + maxRow });
      }
      compactGrid(grid, grid.el);
    });
  });
}

export function initDashboardPage(gridStackReady: Promise<unknown>, fullLoad: boolean): void {
  hookDashboardDocumentOnce();
  gridStackReady.then(() => {
    const GridStack = w.GridStack;
    const request = fullLoad
      ? null
      : (performance.getEntriesByType('resource') as PerformanceResourceTiming[])
          .filter(e => e.initiatorType === 'fetch' && e.name.includes('/dashboards/') && !e.name.includes('/settled'))
          .at(-1);
    let dashboardStartedAt = request?.startTime ?? performance.now();
    let dashboardSettledSent = false;

    function reportDashboardSettled(navigation: string, responseBytes: number): void {
      if (dashboardSettledSent) return;
      const page = document.getElementById('dashboardPage');
      const url = page?.dataset.settledUrl;
      const durationMs = Math.round(performance.now() - dashboardStartedAt);
      if (!url || durationMs > 600000) return;
      dashboardSettledSent = true;
      const body = JSON.stringify({
        navigation,
        duration_ms: durationMs,
        response_bytes: Math.max(0, Math.round(responseBytes || 0)),
      });
      fetch(url, { method: 'POST', credentials: 'same-origin', keepalive: true, headers: { 'Content-Type': 'application/json' }, body }).catch(() => {});
    }

    w.interpolateVarTemplates = w.interpolateVarTemplates || (() => {});
    GridStack.renderCB = (el: HTMLElement, widget: any) => {
      el.innerHTML = widget.content;
      Array.from(el.querySelectorAll('script')).forEach(oldScript => {
        const newScript = document.createElement('script');
        Array.from(oldScript.attributes).forEach(attr => newScript.setAttribute(attr.name, attr.value));
        if (oldScript.textContent) newScript.textContent = oldScript.textContent;
        oldScript.parentNode?.replaceChild(newScript, oldScript);
      });
    };

    w.adoptDashboardWidget = (html: string, existingEl?: HTMLElement & { gridstackNode?: any }) => {
      const template = document.createElement('template');
      template.innerHTML = html.trim();
      const widgetEl = template.content.querySelector('.grid-stack-item');
      const grid = w.gridStackInstance;
      if (!(widgetEl instanceof HTMLElement) || !grid) return null;
      const position = existingEl?.gridstackNode
        ? (({ x, y, w: width, h }) => ({ x, y, w: width, h }))(existingEl.gridstackNode)
        : null;
      if (existingEl) grid.removeWidget(existingEl, true, false);
      grid.el.appendChild(widgetEl);
      grid.makeWidget(widgetEl);
      if (position) grid.update(widgetEl, position);
      w.htmx?.process(widgetEl);
      w.evalScriptsFromContent?.(widgetEl);
      return widgetEl;
    };

    function initializeGrids(): void {
      retireRemovedGrids();
      document.querySelectorAll<HTMLElement & { _userInteracted?: boolean }>('.grid-stack').forEach(gridEl => {
        if (gridEl.classList.contains('grid-stack-initialized')) return;
        const nested = gridEl.classList.contains('nested-grid');
        const parentWidget = nested ? gridEl.closest<HTMLElement & { gridstackNode?: any }>('.grid-stack-item') : null;
        const collapseInput = parentWidget?.querySelector<HTMLInputElement>('.wgt-collapse');
        if (parentWidget) parentWidget.dataset.originalH = parentWidget.getAttribute('gs-h') || '0';
        try {
          const grid = GridStack.init(
            {
              column: 12,
              acceptWidgets: nested,
              cellHeight: '5rem',
              margin: '1rem 0.5rem',
              handleClass: nested ? 'nested-grid-stack-handle' : 'grid-stack-handle',
              styleInHead: true,
              float: false,
              animate: false,
              columnOpts: {
                columnMax: 12,
                breakpointForWindow: false,
                breakpoints: gridEl.dataset.minWidth ? [{ w: Number(gridEl.dataset.minWidth), c: 1 }] : [{ w: nested ? 600 : 800, c: 6 }, { w: 400, c: 1 }],
                layout: 'list',
              },
            },
            gridEl,
          );
          const controller = new AbortController();
          const signal = controller.signal;
          const current = () => !signal.aborted && gridEl.isConnected;
          let lastCol = grid.getColumn();
          if (lastCol === 6) grid.compact();
          const readOnly = !!gridEl.closest('[data-read-only]');
          if (lastCol !== 12 || readOnly) grid.setStatic(true);

          function autoFitGroupToChildren(): void {
            const node = parentWidget?.gridstackNode;
            const parentGrid = (parentWidget?.closest('.grid-stack') as any)?.gridstack;
            if (!current() || !node || !parentWidget || !parentGrid || collapseInput?.checked) return;
            const items: any[] = grid.getGridItems();
            const maxRow = Math.max(1, ...items.map(item => (item.gridstackNode?.y || 0) + (item.gridstackNode?.h || 1)));
            const requiredHeight = 1 + maxRow;
            const yamlHeight = parseInt(parentWidget.dataset.originalH || '', 10) || requiredHeight;
            const targetHeight = node.w === 12 ? requiredHeight : Math.max(yamlHeight, requiredHeight);
            if (node.h !== targetHeight) parentGrid.update(parentWidget, { h: targetHeight });
          }

          grid.on('resizecontent', () => {
            if (!current()) return;
            const col = grid.getColumn();
            if (col !== lastCol) {
              lastCol = col;
              if (col === 6) grid.compact();
              grid.setStatic(col !== 12 || readOnly);
              if (nested) autoFitGroupToChildren();
            }
          });
          grid.on('dragstart resizestart', () => { gridEl._userInteracted = true; });
          let save: ReturnType<typeof setTimeout> | undefined;
          grid.on('added removed change', (event: Event) => {
            if (event.type === 'removed') retireRemovedGrids();
            if (!current()) return;
            if (nested) autoFitGroupToChildren();
            if (event.type === 'removed') gridEl._userInteracted = true;
            if (event.type === 'added') return;
            clearTimeout(save);
            save = setTimeout(() => {
              if (!current() || grid.getColumn() !== 12 || gridEl.offsetParent === null) return;
              const collapsingWidget = nested ? gridEl.closest<HTMLElement>('[data-collapse-action]') : gridEl.querySelector<HTMLElement>('[data-collapse-action]');
              if (collapsingWidget) {
                delete collapsingWidget.dataset.collapseAction;
                return;
              }
              if (gridEl._userInteracted) w.htmx?.trigger(document.body, 'widget-order-changed');
            }, 500);
          });
          gridEl.classList.add('grid-stack-initialized');
          // Before the first paint: a frame later, everything below the group would visibly move.
          if (nested) autoFitGroupToChildren();
          let frame = requestAnimationFrame(() => {
            if (!current()) return;
            frame = requestAnimationFrame(() => { if (current()) grid.setAnimation(true); });
          });
          dashboardGrids.set(gridEl, () => {
            controller.abort();
            clearTimeout(save);
            cancelAnimationFrame(frame);
            grid.destroy(false);
            gridEl.classList.remove('grid-stack-initialized');
            delete gridEl._userInteracted;
            if (w.gridStackInstance === grid) delete w.gridStackInstance;
          });
          if (!nested) w.gridStackInstance = grid;
        } finally {
          if (!nested) w.interpolateVarTemplates();
        }
      });
    }

    initializeGrids();
    const loaded = (request ?? performance.getEntriesByType('navigation')[0]) as PerformanceResourceTiming | PerformanceNavigationTiming | undefined;
    requestAnimationFrame(() =>
      requestAnimationFrame(() => reportDashboardSettled(fullLoad ? 'initial' : 'link', loaded?.transferSize || loaded?.encodedBodySize || 0)),
    );

    if (!w.__dashboardLayoutShifts && typeof PerformanceObserver !== 'undefined' && PerformanceObserver.supportedEntryTypes?.includes('layout-shift')) {
      w.__dashboardLayoutShifts = [];
      new PerformanceObserver(list => {
        for (const entry of list.getEntries() as any[]) {
          if (entry.hadRecentInput) continue;
          const page = document.getElementById('dashboardPage');
          const sample = {
            value: entry.value,
            dashboardId: page?.dataset.dashboardId || 'unknown',
            widgetCount: Number(page?.dataset.widgetCount || 0),
            gridRelated: entry.sources?.some((source: any) => source.node?.closest?.('.grid-stack')) || false,
            chartRelated: entry.sources?.some((source: any) => source.node?.closest?.('[data-chart-widget]')) || false,
          };
          w.__dashboardLayoutShifts.push(sample);
          window.dispatchEvent(new CustomEvent('dashboard-layout-shift', { detail: sample }));
        }
      }).observe({ type: 'layout-shift', buffered: true });
    }

    w.initializeGrids = initializeGrids;
    if (!w.__dashboardSwapHooked) {
      w.__dashboardSwapHooked = true;
      document.addEventListener('htmx:before:swap', retireSwappedGrids);
      ['htmx:after:swap', 'htmx:after:settle'].forEach(name => {
        document.addEventListener(name, (event: Event) => {
          retireRemovedGrids();
          const el = event.target;
          if (!(el instanceof Element) || !(el.matches('.grid-stack') || el.querySelector('.grid-stack'))) return;
          w.initializeGrids();
          w.interpolateVarTemplates();
        });
      });
      document.addEventListener('htmx:before:request', (event: Event) => {
        const trigger = (event as CustomEvent).detail?.elt;
        if (!(trigger instanceof Element) || !trigger.closest('#dashboard-tabs-container')) return;
        dashboardStartedAt = performance.now();
        dashboardSettledSent = false;
      });
      document.addEventListener('htmx:after:settle', (event: Event) => {
        const target = (event as CustomEvent).detail?.target;
        if (!(target instanceof Element) || target.id !== 'dashboard-tabs-content') return;
        const resource = (performance.getEntriesByType('resource') as PerformanceResourceTiming[])
          .filter(entry => entry.name.includes('/dashboards/') && entry.name.includes('/tab/'))
          .at(-1);
        const bytes = resource?.transferSize || resource?.encodedBodySize || 0;
        w.initializeGrids();
        requestAnimationFrame(() => requestAnimationFrame(() => reportDashboardSettled('tab', bytes)));
      });
    }
  });
}

class WidgetEditor extends HTMLElement {
  private lifecycle?: AbortController;

  connectedCallback() {
    this.lifecycle?.abort();
    const pane = this.closest<HTMLElement>('[role="dialog"]');
    const header = this.querySelector<HTMLElement>('.widget-editor-header');
    if (!pane || !header) return;
    this.lifecycle = new AbortController();
    const { signal } = this.lifecycle;
    const update = () => { if (!signal.aborted) this.classList.toggle('is-compact', pane.scrollTop > 0); };
    const resize = () => { if (!signal.aborted) this.style.setProperty('--widget-header-height', `${header.offsetHeight}px`); };
    pane.addEventListener('scroll', update, { signal });
    const observer = new ResizeObserver(resize);
    observer.observe(header);
    signal.addEventListener('abort', () => observer.disconnect(), { once: true });
    const initialHeight = window.visualViewport?.height;
    window.visualViewport?.addEventListener(
      'resize',
      () => {
        if (!initialHeight || !window.visualViewport) return;
        const keyboardOpen = initialHeight - window.visualViewport.height > 140;
        this.classList.toggle('keyboard-open', keyboardOpen);
        pane.style.height = keyboardOpen ? `${window.visualViewport.height}px` : '';
      },
      { signal },
    );
    this.addEventListener('change', (e: Event) => {
      if ((e.target as Element)?.matches('.page-drawer-tab-edit, .page-drawer-tab-monitors')) requestAnimationFrame(update);
    }, { signal });
    resize();
    update();
  }

  disconnectedCallback() {
    this.lifecycle?.abort();
  }
}
customElements.define('widget-editor', WidgetEditor);

function mountDashboard(fullLoad: boolean): void {
  const page = document.getElementById('dashboardPage');
  if (page && !page.dataset.dashboardInit) {
    page.dataset.dashboardInit = '1';
    initDashboardPage(w.loadDeps('GridStack'), fullLoad);
  }
}

if (document.readyState === 'loading') {
  document.addEventListener('DOMContentLoaded', () => mountDashboard(true), { once: true });
} else {
  mountDashboard(true);
}
document.addEventListener('htmx:after:settle', () => mountDashboard(false));
