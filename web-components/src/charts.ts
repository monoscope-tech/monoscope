import { getContrastTextColor, resolveColor } from './colorMapping';
import debounce from 'lodash/debounce';
import { scaleDuration } from './stat-value';
import { registerChartDisposer } from './chart-lifecycle';
import { exclusiveSegments } from './trace-timing';

const getTimeBounds = (spans: { start: number; value: number }[]): { minStart: number; range: number } => {
  let minStart = Infinity, maxEnd = -Infinity;
  for (const item of spans) {
    minStart = Math.min(minStart, item.start);
    maxEnd = Math.max(maxEnd, item.start + item.value);
  }
  return { minStart, range: maxEnd - minStart || 1 };
};

const SCROLL_BAR_WIDTH = 7;
const FLAME_PAD_LEFT = 4;
const RESIZE_EVENTS = ['resize', 'toggle-sidebar', 'loglist-resize'];

function setupTimeCursor(opts: {
  container: HTMLElement; indicator: HTMLElement; timeLabel: HTMLElement; ruler: HTMLElement;
  maxDuration: number; signal: AbortSignal; padLeft?: number; resizeEvents?: string[];
  indicatorLeft?: (x: number) => number; boundingEl?: HTMLElement;
}): void {
  const { container, indicator, timeLabel, ruler, padLeft = 0 } = opts;
  const boundingEl = opts.boundingEl ?? container;
  const events = opts.resizeEvents ?? RESIZE_EVENTS;
  const getLeft = opts.indicatorLeft ?? ((x: number) => x);
  let cachedLeft: number | null = null;
  let cachedWidth: number | null = null;
  const updateCache = () => {
    if (!container || !ruler) return;
    cachedLeft = boundingEl.getBoundingClientRect().x;
    cachedWidth = ruler.offsetWidth - SCROLL_BAR_WIDTH;
  };
  updateCache();

  let pending: number | undefined;
  const onMove = (e: MouseEvent) => {
    if (!cachedWidth || cachedWidth < 0) updateCache();
    if (cachedLeft === null || !cachedWidth || cachedWidth < 0) return;
    const x = e.clientX - cachedLeft;
    const w = cachedWidth;
    if (pending !== undefined) return;
    pending = requestAnimationFrame(() => {
      pending = undefined;
      if (x < padLeft + 1 || x > w + padLeft) {
        indicator.style.display = 'none';
      } else {
        indicator.style.display = 'block';
        indicator.style.left = `${getLeft(x)}px`;
        const [f, u] = formatDuration((opts.maxDuration * (x - padLeft)) / w);
        timeLabel.textContent = `${f}${u}`;
      }
    });
  };
  const onLeave = () => {
    if (pending !== undefined) cancelAnimationFrame(pending);
    pending = undefined;
    indicator.style.display = 'none';
  };

  opts.signal.addEventListener('abort', onLeave, { once: true });
  events.forEach((e) => window.addEventListener(e, updateCache, { signal: opts.signal }));
  container.addEventListener('mousemove', onMove, { signal: opts.signal });
  container.addEventListener('mouseleave', onLeave, { signal: opts.signal });
}

// Error overlay: left-edge inset-shadow + 45° diagonal stripe (two non-color
// signals so color-blind users aren't left out). Callers add a separate flex
// glyph so it doesn't overlap the span label.
const getErrorOverlay = () =>
  elt('span', {
    class: 'absolute inset-0 pointer-events-none rounded-sm',
    style: `box-shadow: inset 2px 0 0 var(--color-fillError-strong);background-image: repeating-linear-gradient(-45deg, color-mix(in oklch, var(--color-fillError-strong) 22%, transparent) 0 2px, transparent 2px 7px);`,
  });

const getErrorGlyph = () =>
  elt(
    'span',
    {
      class:
        'shrink-0 ml-1 w-3.5 h-3.5 rounded-sm bg-fillError-strong text-textInverse-strong text-2xs font-bold flex items-center justify-center leading-none relative',
      'aria-hidden': 'true',
    },
    '!'
  );

type FlameGraphItem = {
  spanId: string;
  value: number;
  start: number;
  parentId: string;
  name: string;
  label?: string;
  serviceName: string;
  hasErrors: boolean;
  children: FlameGraphItem[];
};

type ItemsWithStyle = Pick<FlameGraphItem, 'name' | 'hasErrors' | 'spanId'> & {
  label: string;
  serviceName: string;
  itemStyle: { color: string };
  value: [number, number, number, string, number];
};

// Abort controllers keyed by renderAt to clean up listeners on re-init
function acquireSignal(containerId: string): AbortSignal {
  const ac = new AbortController();
  registerChartDisposer(containerId, () => ac.abort());
  return ac.signal;
}

function flameGraphChart(data: FlameGraphItem[], renderAt: string, colorsMap: Record<string, string>) {
  const signal = acquireSignal('flame-graph-container-' + renderAt);
  const filterJson = (json: FlameGraphItem | FlameGraphItem[], id: string | null = null): FlameGraphItem[] => {
    if (id == null) {
      if (Array.isArray(json)) return json;
      return [json];
    }
    if (Array.isArray(json)) {
      for (const item of json) {
        const data = filterJson(item, id);
        if (data.length > 0) {
          return data;
        }
      }
    } else {
      const recur = (item: FlameGraphItem, id: string) => {
        if (item.name === id) {
          return [item];
        }
        for (const child of item.children) {
          const temp = recur(child, id);
          if (temp && temp.length > 0) {
            const temp2 = temp[0];
            item.children = [temp2];
            item.value = temp2.value; // change the parents' values
            item.start = temp2.start;
            return [item];
          }
        }
        return [];
      };
      return recur(json, id) || json;
    }
    return [];
  };
  // Trace-wide bounds from the FLAT span list mirror the waterfall view — a
  // non-first root would otherwise snap to 0 and desync timeline from waterfall.
  const traceBounds = getTimeBounds(data);

  const recursionJson = (jsonObj: FlameGraphItem[], baseMinStart: number, baseRange: number) => {
    const data: ItemsWithStyle[] = [];
    const recur = (item: FlameGraphItem, level = 0) => {
      const color = resolveColor(item.serviceName, colorsMap);
      data.push({
        name: item.name,
        label: item.label || item.name,
        serviceName: item.serviceName,
        hasErrors: item.hasErrors,
        spanId: item.spanId,
        value: [level, item.start - baseMinStart, item.value, item.name, (item.value / baseRange) * 100],
        itemStyle: { color },
      });
      for (const child of item.children || []) {
        recur(child, level + 1);
      }
    };
    jsonObj.forEach((item) => recur(item));
    return data;
  };

  const fData = buildHierarchy(data);
  const flameContainer = document.querySelector('#a' + renderAt) as HTMLElement;
  const traceTabs = document.getElementById('trace-tabs');
  const resetBtn = document.getElementById('reset-zoom-btn');

  const renderItem = (item: ItemsWithStyle, container: HTMLElement, rootVal: number, containerWidth: number) => {
    const [level, xStart, xEnd] = item.value;
    const drawWidth = containerWidth - FLAME_PAD_LEFT;
    const startPix = Math.max(FLAME_PAD_LEFT, FLAME_PAD_LEFT + (drawWidth * xStart) / rootVal);
    const width = Math.max((drawWidth * xEnd) / rootVal, 3);
    const height = 20;
    const yStart = height * level + (level + 1) * 3;

    const [t, u] = formatDuration(item.value[2]);
    const pct = item.value[4];
    const div = elt('div', {
      class: 'absolute hover:z-999 flex rounded-sm items-center span-filterble cursor-pointer gap-1 flex-nowrap overflow-hidden hover:border hover:border-black',
      id: item.spanId,
      style: `background-color: ${item.itemStyle.color};`,
      onclick: (e: any) => {
        e.stopPropagation();
        // Highlight selected span
        document.querySelectorAll('.timeline-selected').forEach((el) => {
          el.classList.remove('ring-2', 'ring-strokeBrand-strong', 'timeline-selected');
        });
        (e.currentTarget as HTMLElement).classList.add('ring-2', 'ring-strokeBrand-strong', 'timeline-selected');
        const data = filterJson(structuredClone(fData), item.name);
        flameGraph(data, renderAt, true);
        if (traceTabs) traceTabs.dataset.flameZoomed = 'true';
        window.htmx.trigger('#trigger-span-' + item.spanId, 'click');
      },
      'data-tippy-content': `${item.serviceName ? item.serviceName + ' · ' : ''}${item.label} — ${t} ${u} (${pct.toFixed(1)}%)${item.hasErrors ? ' · error' : ''}`,
    });
    div.style.left = `${startPix}px`;
    div.style.top = `${yStart}px`;
    div.style.width = `${width}px`;
    div.style.height = `${height}px`;
    if (item.hasErrors) {
      div.setAttribute('aria-label', `${item.name} errored`);
      div.appendChild(getErrorOverlay());
    }
    const textColor = getContrastTextColor(item.itemStyle.color);
    // Errored + wide-enough bars get a real flex-child glyph that flows before
    // the label (no overlap with the span name).
    if (item.hasErrors && width >= 24) div.appendChild(getErrorGlyph());
    const text = elt('span', { class: 'ml-1 min-w-0 truncate mr-4 text-xs relative', style: `color: ${textColor}` }, item.label);
    const tim = elt('span', { class: 'text-xs shrink-0 ml-auto mr-1 tabular-nums relative', style: `color: ${textColor}` }, `${t} ${u}`);
    div.appendChild(text);
    div.appendChild(tim);
    container.appendChild(div);
  };

  let maxDuration = 0;
  // `zoomed` re-anchors on the filtered subtree (click-to-filter) so it fills
  // the viewport; otherwise use the trace-wide anchor so offsets match waterfall.
  function flameGraph(stackTrace: FlameGraphItem[], target: string, zoomed = false) {
    if (!flameContainer) return;
    flameContainer.innerHTML = '';
    const { minStart, range } = zoomed ? getTimeBounds(stackTrace) : traceBounds;
    maxDuration = range;
    generateTimeIntervals(range, 'time-container-' + target, FLAME_PAD_LEFT);

    const containerWidth = flameContainer.offsetWidth - SCROLL_BAR_WIDTH;
    const rendered = recursionJson(stackTrace, minStart, range);
    rendered.sort((a, b) => b.value[2] - a.value[2]);
    rendered.forEach((item) => renderItem(item, flameContainer, range, containerWidth));
  }

  flameGraph(fData, renderAt);

  // Reset zoom button
  if (resetBtn) {
    resetBtn.addEventListener('click', () => {
      flameGraph(fData, renderAt);
      delete traceTabs?.dataset.flameZoomed;
    }, { signal });
  }

  const flameGraphContainer = document.querySelector('#flame-graph-container-' + renderAt) as HTMLElement;
  const lineContainer = document.querySelector('#time-bar-indicator-' + renderAt) as HTMLElement;
  const timeElement = document.querySelector('#line-time-' + renderAt) as HTMLElement;
  const timeContainer = document.querySelector('#time-container-' + renderAt) as HTMLElement;

  const redraw = () => { if (!signal.aborted) flameGraph(fData, renderAt); };
  const debouncedRedraw = debounce(redraw, 100);
  signal.addEventListener('abort', debouncedRedraw.cancel, { once: true });
  RESIZE_EVENTS.forEach((e) => window.addEventListener(e, debouncedRedraw, { signal }));

  // Re-render when the tab radio reveals this panel and sends tab-visible
  const flameTab = flameGraphContainer.closest('.a-tab-content');
  if (flameTab) {
    flameTab.addEventListener('tab-visible', () => requestAnimationFrame(redraw), { signal });
  }

  setupTimeCursor({ container: flameGraphContainer, indicator: lineContainer, timeLabel: timeElement, ruler: timeContainer, maxDuration, signal, padLeft: FLAME_PAD_LEFT + 4 });
}

window.flameGraphChart = flameGraphChart;

/**
 * Parent→child tree from a flat span list.
 *
 * `parentId` comes from instrumentation, so the shapes here are only as well-formed as
 * the SDK that emitted them: a span can name itself as its parent, or two spans can name
 * each other. Previously any such span was attached as some node's child and never
 * reached from a root, so it simply did not appear on the flamegraph — the trace looked
 * complete and was quietly missing spans, which is the worst way to lose data on a screen
 * someone is debugging from.
 *
 * Attaching breadth-first from the roots makes reachability explicit: a self-parent has no
 * real parent so it starts at the root, nothing is attached twice, and whatever remains
 * unreachable is surfaced at the root rather than dropped. It also bounds the recursion the
 * renderer then does over `children`.
 */
export function buildHierarchy(spans: FlameGraphItem[]): FlameGraphItem[] {
  const spanMap = new Map<string, FlameGraphItem>();
  const roots: FlameGraphItem[] = [];
  for (const span of structuredClone(spans)) {
    span.children = [];
    spanMap.set(span.spanId, span);
  }
  // Index candidate children by parent once. Walking every span per visited node instead
  // would be quadratic, and a whole trace is exactly what this renders.
  const byParent = new Map<string, FlameGraphItem[]>();
  for (const span of spanMap.values()) {
    // A self-parent has no real parent, so it belongs in the root set.
    const parentId = span.parentId && span.parentId !== span.spanId ? span.parentId : null;
    const parent = parentId ? spanMap.get(parentId) : null;
    if (!parent) {
      roots.push(span);
      continue;
    }
    // Push into the existing array rather than rebuilding it: one trace can fan out to
    // thousands of siblings, and copying per child is quadratic all over again.
    const siblings = byParent.get(parentId!);
    if (siblings) siblings.push(span);
    else byParent.set(parentId!, [span]);
  }
  // Attach breadth-first from the roots, so a span is linked once and a cycle can never
  // close back onto an ancestor. A cursor, not shift(), which is O(n) per dequeue.
  const attached = new Set(roots.map((r) => r.spanId));
  const queue = [...roots];
  for (let i = 0; i < queue.length; i++) {
    const node = queue[i];
    for (const child of byParent.get(node.spanId) ?? []) {
      if (attached.has(child.spanId)) continue;
      attached.add(child.spanId);
      node.children.push(child);
      queue.push(child);
    }
  }
  // Whatever is left is inside a cycle with no root: surface it rather than dropping
  // those spans off the chart entirely.
  for (const span of spanMap.values()) if (!attached.has(span.spanId)) roots.push(span);
  return roots;
}

// Leave room for each ruler label at the current panel width.
const timeIntervalCount = (width: number) => Math.max(1, Math.min(9, Math.floor(width / 64)));

function generateTimeIntervals(duration: number, target: string, padLeft = 0) {
  const container = document.querySelector('#' + target) as HTMLElement;
  if (!container) return;
  const drawWidth = Math.max(0, container.offsetWidth - SCROLL_BAR_WIDTH - padLeft);
  const count = timeIntervalCount(drawWidth);
  const intervalWidth = drawWidth / count;

  // Clear container after reading width
  container.innerHTML = '';
  const intervals = [];
  for (let i = 0; i <= count; i++) {
    const t = Math.floor((i * duration) / count);
    let [time, unit] = formatDuration(t);
    if (t === 0) { time = '0'; unit = ''; }
    const anchor = i === 0 ? 0 : i === count ? -100 : -50;
    intervals.push(`
              <div class="absolute bottom-0 text-textStrong border-left overflow-x-visible" style="width: ${intervalWidth}px; left: ${
      padLeft + i * intervalWidth
    }px;">
               <div class="relative" style="height:10px">
                <div class="bg-fillPress"  style="width:1px; height:10px;"></div>
                <span class="absolute left-0 text-xs whitespace-nowrap" style="top:-13px;transform:translateX(${anchor}%)">${time} ${unit}</span>
               </div>
              </div>
      `);
  }
  container.innerHTML = intervals.join('');
}

// The waterfall's own rounding: whole numbers from 10 up, and the micro sign (U+00B5).
export function formatDuration(ns: number): string[] {
  const [v, unit] = scaleDuration(ns);
  if (unit === 'ns') return [v.toFixed(1), unit];
  return [unit === 'h' || unit === 'm' ? String(Number(v.toFixed(1))) : v >= 10 ? Math.round(v).toString() : v.toFixed(1), unit === 'μs' ? 'µs' : unit];
}

function elt(type: string, props: Record<string, any>, ...children: (HTMLElement | string)[]) {
  let dom = document.createElement(type);
  if (props) {
    for (let prop in props) {
      if (prop === 'class') {
        dom.className = props[prop];
      } else if (prop.startsWith('on') && typeof props[prop] === 'function') {
        const eventName = prop.substring(2).toLowerCase();
        dom.addEventListener(eventName, props[prop]);
      } else {
        dom.setAttribute(prop, props[prop]);
      }
    }
  }
  for (let child of children) {
    if (typeof child != 'string') dom.appendChild(child);
    else dom.appendChild(document.createTextNode(child));
  }
  return dom;
}

function renderTraceTiming(container: Element, barEls: NodeListOf<HTMLElement>, signal: AbortSignal) {
  const waterfall = container.parentElement;
  if (!waterfall) return;
  const spans = [...barEls].flatMap(bar => {
    const row = bar.closest<HTMLElement>('.waterfall-row[role="button"]');
    if (!row || !/^-?\d+$/.test(bar.dataset.start ?? '')) return [];
    const duration = Number(bar.dataset.duration);
    if (!(duration > 0) || !Number.isFinite(duration)) return [];
    let depth = 0;
    for (let parent = row.parentElement?.parentElement; parent && parent !== container; parent = parent.parentElement) {
      if (parent.classList.contains('waterfall-children')) depth++;
    }
    return [{ bar, row, start: BigInt(bar.dataset.start!), duration, depth }];
  });
  if (!spans.length) return;

  // Subtract an epoch anchor before converting to numbers so short spans retain nanosecond precision.
  const origin = spans[0].start;
  const intervals = spans.map((span, index) => ({
    startNs: Number(span.start - origin), duration: span.duration, depth: span.depth, label: String(index), color: '',
  }));
  const startNs = Math.min(...intervals.map(span => span.startNs));
  const endNs = Math.max(...intervals.map(span => span.startNs + span.duration));
  const totals = spans.map(() => 0);
  for (const segment of exclusiveSegments({ startNs, duration: endNs - startNs }, intervals)) totals[Number(segment.label)] += segment.ns;
  const ranked = spans.map((span, index) => ({ ...span, ns: totals[index] }))
    .filter(span => span.ns > 0).sort((a, b) => b.ns - a.ns).slice(0, 3);
  if (!ranked.length) return;

  const summary = elt('section', { class: 'mb-2 rounded-lg border border-strokeWeak p-2', 'data-trace-timing': '' },
    elt('h4', { class: 'text-sm font-medium text-textStrong' }, 'Where time went'),
    elt('p', { class: 'text-xs text-textWeak mb-2' }, 'Estimated wall time across loaded spans. Overlap is assigned once to the deepest active span.'),
    elt('div', { class: 'grid grid-cols-1 @md/trace:grid-cols-3 gap-1.5' }, ...ranked.map(({ bar, row, ns }) => {
      const duration = formatDuration(ns).join(' ');
      const label = `${bar.dataset.service || 'Unknown service'} · ${bar.dataset.spanName || 'Span'}`;
      return elt('button', {
        type: 'button', class: 'btn btn-sm btn-ghost flex justify-between gap-2 min-w-0', title: label,
        onclick: () => {
          const search = container.closest('#trace_span_container')?.querySelector<HTMLInputElement>('#search-input');
          if (search && row.closest('.span-filterble.hidden')) {
            search.value = '';
            search.dispatchEvent(new Event('input', { bubbles: true }));
          }
          for (let ancestor = row.parentElement?.parentElement; ancestor && ancestor !== container; ancestor = ancestor.parentElement) {
            if (ancestor.dataset.collapsed === 'true') ancestor.querySelector<HTMLButtonElement>(':scope > .waterfall-row .waterfall-toggle')?.click();
          }
          row.focus({ preventScroll: true });
          row.scrollIntoView({ block: 'nearest' });
          row.click();
        },
      }, elt('span', { class: 'truncate min-w-0' }, label), elt('span', { class: 'shrink-0 tabular-nums' }, duration));
    })));
  waterfall.before(summary);
  signal.addEventListener('abort', () => summary.remove(), { once: true });
}

function waterFallGraphChart(renderAt: string, serviceColors: Record<string, string>) {
  const container = document.querySelector('#waterfall-rows-' + renderAt);
  if (!container) return;

  const signal = acquireSignal('waterfall-container-' + renderAt);

  // Parse bar data once from DOM attributes, pre-compute colors
  const barEls = container.querySelectorAll<HTMLElement>('[id^="waterfall-bar-"]');
  renderTraceTiming(container, barEls, signal);
  const barData: { el: HTMLElement; start: number; duration: number; color: string; textColor: string; label: string; hasErrors: boolean; spanName: string; service: string }[] = [];
  let min = Infinity, max = -Infinity;
  barEls.forEach((el) => {
    const start = Number(el.dataset.start);
    const duration = Number(el.dataset.duration);
    const service = el.dataset.service || '';
    const color = resolveColor(service, serviceColors);
    const [t, u] = formatDuration(duration);
    min = Math.min(min, start);
    max = Math.max(max, start + duration);
    barData.push({ el, start, duration, color, textColor: getContrastTextColor(color), label: `${t} ${u}`, hasErrors: el.dataset.hasErrors === 'true', spanName: el.dataset.spanName || '', service });
  });
  const maxDuration = Number.isFinite(max - min) && max > min ? max - min : 1;

  // Faint vertical gridlines behind the bars, aligned exactly to the top ruler
  // ticks, so a span's position in time is readable even deep in the tree.
  const rows = container as HTMLElement;
  const renderGridlines = () => {
    const firstWidth = barData[0]?.el.clientWidth;
    const ruler = document.querySelector('#waterfall-time-container-' + renderAt) as HTMLElement;
    if (!firstWidth || !ruler) return;
    rows.style.position = 'relative';
    rows.style.zIndex = '0';
    rows.querySelector('.wf-grid')?.remove();
    const leftCol = ruler.getBoundingClientRect().left - rows.getBoundingClientRect().left;
    const drawWidth = Math.max(0, ruler.offsetWidth - SCROLL_BAR_WIDTH);
    const count = timeIntervalCount(drawWidth);
    const grid = elt('div', { class: 'wf-grid absolute inset-0 pointer-events-none', style: 'z-index:-1' });
    for (let i = 0; i <= count; i++) {
      grid.appendChild(elt('div', { class: 'absolute top-0 bottom-0 w-px', style: `left:${leftCol + (drawWidth * i) / count}px;background-color:var(--color-fillPress);` }));
    }
    rows.appendChild(grid);
  };

  const renderBars = () => {
    const firstWidth = barData[0]?.el.clientWidth;
    if (!firstWidth) return;
    for (const { el, start, duration, color, textColor, label, hasErrors, spanName, service } of barData) {
      const offset = start - min;
      const leftPx = Math.max(0, (firstWidth * offset) / maxDuration);
      const widthPx = Math.max((firstWidth * duration) / maxDuration, 2);
      const pct = (duration / maxDuration) * 100;

      el.innerHTML = '';
      const tip = `${service} · ${spanName} — ${label} (${pct.toFixed(1)}%)${hasErrors ? ' · error' : ''}`;
      const bar = elt('div', {
        class: 'absolute top-1 bottom-1 rounded-sm flex items-center overflow-hidden',
        style: `left:${leftPx}px;width:${widthPx}px;background-color:${color};`,
        'data-tippy-content': tip,
      });
      if (hasErrors) {
        bar.setAttribute('aria-label', `${spanName} errored`);
        bar.appendChild(getErrorOverlay());
      }
      el.appendChild(bar);

      // Duration label: keep it readable regardless of bar width. If the bar is
      // wide enough, render inside (contrast color, right-aligned). Otherwise
      // render OUTSIDE the bar — to its right, or flipped to the left when that
      // would overflow the track — so tiny spans never hide their duration.
      const labelW = label.length * 6.5 + 8;
      const fitsInside = widthPx >= labelW + 6;
      if (fitsInside) {
        bar.appendChild(elt('span', { class: 'text-xs shrink-0 mr-1 ml-auto tabular-nums relative', style: `color:${textColor}` }, label));
      } else {
        const rightEdge = leftPx + widthPx;
        const flipLeft = rightEdge + 4 + labelW > firstWidth;
        const lx = flipLeft ? Math.max(0, leftPx - labelW - 4) : rightEdge + 4;
        el.appendChild(elt('span', {
          class: 'absolute top-1/2 -translate-y-1/2 text-xs tabular-nums text-textWeak whitespace-nowrap pointer-events-auto',
          style: `left:${lx}px;`,
          'data-tippy-content': tip,
        }, label));
      }
    }
  };

  const fullRender = () => {
    if (signal.aborted) return;
    generateTimeIntervals(maxDuration, 'waterfall-time-container-' + renderAt);
    renderGridlines();
    renderBars();
  };

  fullRender();

  // Re-render when the tab radio reveals this panel and sends tab-visible
  const waterfallTab = (container as HTMLElement).closest('.a-tab-content');
  if (waterfallTab) {
    waterfallTab.addEventListener('tab-visible', () => requestAnimationFrame(fullRender), { signal });
  }

  const debouncedRender = debounce(fullRender, 150);
  signal.addEventListener('abort', debouncedRender.cancel, { once: true });
  [...RESIZE_EVENTS, 'waterfallResize'].forEach((e) => window.addEventListener(e, debouncedRender, { signal }));

  // The cursor shares the render owner with the bars and ruler.
  const wfContainer = document.querySelector('#waterfall-container-' + renderAt) as HTMLElement;
  const wfIndicator = document.querySelector('#wf-time-indicator-' + renderAt) as HTMLElement;
  const wfTimeLabel = document.querySelector('#wf-time-label-' + renderAt) as HTMLElement;
  const wfTimeRuler = document.querySelector('#waterfall-time-container-' + renderAt) as HTMLElement;
  if (wfContainer && wfIndicator && wfTimeLabel && wfTimeRuler) {
    setupTimeCursor({
      container: wfContainer, indicator: wfIndicator, timeLabel: wfTimeLabel, ruler: wfTimeRuler,
      maxDuration, signal, boundingEl: wfTimeRuler, resizeEvents: [...RESIZE_EVENTS, 'waterfallResize'],
      indicatorLeft: (x) => wfTimeRuler.offsetLeft + x,
    });
  }
}

window.waterFallGraphChart = waterFallGraphChart;
