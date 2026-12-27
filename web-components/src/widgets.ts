'use strict';
import { visit } from './page-navigation';
import { chartDisposers, chartDataPrefetch, type ChartPrefetch, type ChartDataResponse, type ChartRow, type ChartCell } from './chart-lifecycle';
export { registerChartDisposer } from './chart-lifecycle';
import { asShown, logFailure, ShownFailure } from './fetch-failures';
import { getSeriesColor, invalidateLogLevelColors, isDarkTheme, otherBucketLabel, toHexColor } from './colorMapping';
import { shouldReloadForStaleChunk } from './stale-chunk-reload';
import { formatNumber, formatBytes, convertToNanoseconds, formatDuration, durationAxisFormatter, DURATION_UNITS, statScalar, formatStatValue } from './stat-value';
import { echartsUrls } from './assets';
import { copyParams, getDashboardConstants, parseChartZoom } from './time-range-utils';
import { legendLayout } from './chart-legend';
import { dayBarsOptions } from './day-bars';
import { reviveFunctions } from './chart-functions';
import { geomapOptions, registerWorld } from './geomap';
import { analysisFilters, analysisNodeField, analysisTop, flowPathFrom, funnelOptions, nextFlowsQuery, retentionOptions, sankeyOptions } from './analytics';
import debounce from 'lodash/debounce';
import escape from 'lodash/escape';
const INITIAL_FETCH_INTERVAL = 5000;
const $ = (id: string) => document.getElementById(id);

// Per-chart request sequencer. A chart can have several /chart_data fetches in
// flight at once (5s refresh + intersection observer + time-range change), and
// they can resolve out of order. beginChartFetch bumps the chart's sequence and
// returns an isStale() predicate that becomes true once a *newer* fetch starts,
// so a slow/failed response can be discarded instead of clobbering a newer
// success — otherwise the error overlay reappears over freshly rendered bars.
// Keyed by chartId and never evicted; fine because chart IDs are stable for the
// page's lifetime (a fixed dashboard layout), not generated per render.
const chartFetchSeq: Record<string, number> = {};

export const beginChartFetch = (chartId: string): (() => boolean) => {
  const seq = (chartFetchSeq[chartId] = (chartFetchSeq[chartId] || 0) + 1);
  return () => chartFetchSeq[chartId] !== seq;
};

const CHART_PREFETCH_PX = 150;

type VerticalRect = Pick<DOMRect, 'top' | 'bottom'>;

export const isNearChartViewport = ({ top, bottom }: VerticalRect, viewportHeight: number) =>
  top < viewportHeight + CHART_PREFETCH_PX && bottom > -CHART_PREFETCH_PX;

// Fixed ECharts insets consume too much of a short, wide widget; the legend then claims its own rows.
export const chartLayoutForSize = (options: any, width: number, height: number, format?: (v: number) => string): any => {
  const compact = height > 0 && height <= 240 && width >= height * 4;
  const sized = !compact ? options : {
    ...options,
    grid: { ...options.grid, top: Math.min(options.grid.top, 4), bottom: Math.min(options.grid.bottom, 4) },
    legend: options.legend?.bottom !== undefined ? { ...options.legend, bottom: 0, padding: [0, 4, 0, 4] } : options.legend,
    xAxis: { ...options.xAxis, axisLabel: { ...options.xAxis.axisLabel, margin: 4 } },
  };
  const laid = legendLayout(sized, width, height, format);
  // A heatmap's 1px cell gap separates cells only while they are big enough to read; on a short
  // panel 35 rows of 3px cells became stripes, so small cells butt together.
  const rows = laid.yAxis?.data?.length, cols = laid.xAxis?.data?.length;
  if (laid.series?.[0]?.type !== 'heatmap' || !rows || !cols || !height) return laid;
  const gap = Math.min(height / rows, width / cols) >= 6 ? 1 : 0;
  return { ...laid, series: laid.series.map((s: any) => ({ ...s, itemStyle: { ...s.itemStyle, borderWidth: gap } })) };
};

/** A query failure already sanitized by the chart endpoint. */
export class ChartQueryError extends ShownFailure {}

/** A stream always ends with complete or error; EOF alone is not success. */
export async function readChartResponse<T>(response: Response, partial: (data: T) => void): Promise<T> {
  if (!response.headers?.get('content-type')?.includes('application/x-ndjson')) return response.json().catch(() => asShown(new Error(`Unreadable chart response (HTTP ${response.status})`)));
  if (!response.body) throw new Error('Chart response has no body');
  const reader = response.body.getReader();
  const decoder = new TextDecoder();
  let pending = '';
  try {
    for (;;) {
      const { value, done } = await reader.read();
      pending += decoder.decode(value, { stream: !done });
      const lines = pending.split('\n');
      pending = lines.pop()!;
      if (done && pending.trim()) lines.push(pending);
      for (const line of lines) {
        if (!line.trim()) continue;
        const frame = JSON.parse(line);
        if (frame.type === 'error') throw new ChartQueryError(typeof frame.error === 'string' ? frame.error : 'Chart query failed');
        if ((frame.type === 'partial' || frame.type === 'complete') && frame.data && typeof frame.data === 'object') {
          if (frame.type === 'complete') {
            return frame.data;
          }
          partial(frame.data);
        } else throw new Error('Invalid chart stream frame');
      }
      if (done) throw new Error('Chart response ended before completion');
      // Bound malformed responses that never delimit a frame.
      if (pending.length > 32 * 1024 * 1024) throw new Error('Chart stream frame is too large');
    }
  } finally {
    // Releases the server query on errors and after the terminal frame.
    await reader.cancel().catch(() => {});
    reader.releaseLock();
  }
}

// --- ECharts loads only once a chart enters the viewport ---
let echartsLoad: Promise<void> | undefined;

const loadScript = (src: string) => new Promise<void>((resolve, reject) => {
  const script = document.createElement('script');
  script.src = src;
  script.onload = () => resolve();
  script.onerror = () => reject(new Error(`Failed to load ${src}`));
  document.head.append(script);
});

const ensureECharts = () => {
  if (window.echarts) return Promise.resolve();
  if (!echartsLoad) {
    const assets = echartsUrls();
    // A failed load is forgotten so the next chart retries it, and is a ShownFailure: the script
    // tag failing (a dropped connection, a page tearing down) is not a bug to file.
    echartsLoad = loadScript(assets.echarts).then(() => loadScript(assets.theme)).catch((e) => {
      echartsLoad = undefined;
      return asShown(e);
    });
  }
  return echartsLoad;
};

// --- Concurrency limiter for response bodies (max 4 in flight) ---
const MAX_CONCURRENT_FETCHES = 4;
let activeFetches = 0;
const fetchQueue: Array<{ run: () => void; el: Element | null }> = [];

// The first job whose chart is on screen, else the oldest: a long scroll must not leave the
// charts in view waiting behind loads queued for the ones already scrolled past.
export const nextQueued = <T extends { el: Element | null }>(queue: T[], isOffscreen = (el: Element) => offscreen.has(el)): T | undefined =>
  queue.splice(Math.max(0, queue.findIndex(({ el }) => !el || !isOffscreen(el))), 1)[0];

const limitedFetch = <T>(url: string, consume: (response: Response) => Promise<T>, signal?: AbortSignal, el: Element | null = null): Promise<T> => {
  return new Promise((resolve, reject) => {
    const run = () => {
      if (signal?.aborted) {
        reject(signal.reason);
        nextQueued(fetchQueue)?.run();
        return;
      }
      activeFetches++;
      // Accept marks this as a data request, so an expired session answers 401 JSON
      // instead of 302-ing to the login page — which fetch follows transparently,
      // handing us 200 HTML that res.json() then chokes on. See Web.Auth.challengeFor.
      fetch(url, { signal, headers: { Accept: 'application/x-ndjson, application/json' } }).then(consume).then(resolve, reject).finally(() => {
        activeFetches--;
        nextQueued(fetchQueue)?.run();
      });
    };
    if (activeFetches < MAX_CONCURRENT_FETCHES) run();
    else fetchQueue.push({ run, el });
  });
};

// --- Staggered chart initialization ---
// One ECharts instance is created per animation frame so visible charts stay responsive.
const initQueue: Array<{ fn: () => void; el: HTMLElement | null }> = [];
let initScheduled = false;

const processInitQueue = () => {
  if (initQueue.length > 0) {
    const item = initQueue.shift()!;
    if (item.el) visibilityObserver.unobserve(item.el);
    // 1 chart per frame. One that throws must not stop the queue: it outlives boosted navigation, so
    // every chart on every later page stayed blank until a reload.
    try { item.fn(); } catch (e) { logFailure('chart failed to start:', e); }
  }
  if (initQueue.length > 0) {
    requestAnimationFrame(processInitQueue);
  } else {
    initScheduled = false;
  }
};

const ensureScheduled = () => {
  if (!initScheduled && initQueue.length > 0) {
    initScheduled = true;
    requestAnimationFrame(processInitQueue);
  }
};

// Observe queued chart containers - when one scrolls into view, move it to front
const visibilityObserver = new IntersectionObserver((entries) => {
  for (const entry of entries) {
    if (!entry.isIntersecting) continue;
    const idx = initQueue.findIndex(item => item.el === entry.target);
    if (idx > 0) {
      const [item] = initQueue.splice(idx, 1);
      initQueue.unshift(item);
    }
    visibilityObserver.unobserve(entry.target);
  }
});

// Initializers waiting for the viewport or the chart library.
const pendingInits = new Map<HTMLElement, () => void>();
const deferredInitObserver = new IntersectionObserver((entries) => {
  for (const entry of entries) {
    if (!entry.isIntersecting) continue;
    pendingInits.get(entry.target as HTMLElement)?.();
    deferredInitObserver.unobserve(entry.target);
  }
}, { rootMargin: '150px' });

const discardChartInit = (el: HTMLElement) => {
  pendingInits.delete(el);
  deferredInitObserver.unobserve(el);
  visibilityObserver.unobserve(el);
  const host = el.closest<HTMLElement>('[data-chart-config]');
  if (host) chartConfigurations.delete(host);
};

const scrollSettled = debounce(() => document.documentElement.removeAttribute('data-scrolling'), 150);
// Wheel and touch, not scroll: a programmatic scroll (a drawer opening) must not swallow the next hover.
for (const type of ['wheel', 'touchmove']) document.addEventListener(type, () => {
  if (!document.documentElement.hasAttribute('data-scrolling')) document.documentElement.setAttribute('data-scrolling', '');
  scrollSettled();
}, { passive: true });

// Charts not yet seen on screen, each with the load or refresh waiting for it. Kept by an
// observer so a refresh tick or a fetch dequeue over hundreds of charts reads no layout.
const offscreen = new WeakMap<Element, (() => void) | null>();
const offscreenObserver = new IntersectionObserver((entries) => {
  for (const { target, isIntersecting } of entries) {
    if (!isIntersecting) { if (!offscreen.has(target)) offscreen.set(target, null); continue; }
    const refresh = offscreen.get(target);
    offscreen.delete(target);
    refresh?.();
  }
}, { rootMargin: `${CHART_PREFETCH_PX}px` });

const queueChartInit = (fn: () => void, chartId?: string) => {
  const el = chartId ? document.getElementById(chartId) : null;
  if (!el) {
    initQueue.push({ fn, el: null });
    ensureScheduled();
    return;
  }
  const load = () => void ensureECharts().then(() => {
    if (pendingInits.get(el) !== load || !el.isConnected) return;
    pendingInits.delete(el);
    initQueue.push({ fn, el });
    visibilityObserver.observe(el);
    ensureScheduled();
  }, error => {
    if (pendingInits.get(el) !== load) return;
    discardChartInit(el);
    logFailure('charts could not load:', error);
  });
  pendingInits.set(el, load);
  // Keep a small look-ahead window without instantiating the whole metric grid.
  if (isNearChartViewport(el.getBoundingClientRect(), window.innerHeight)) load();
  else deferredInitObserver.observe(el);
};

// --- Shared ResizeObserver for all charts ---
// Sizes as the ResizeObserver last reported them. Reading clientWidth while other charts write
// the DOM forced a layout of the whole page per draw: seconds of main thread on a page of charts.
const chartSizes = new WeakMap<Element, { width: number; height: number }>();
const sizeOf = (el: HTMLElement | null) => (el && chartSizes.get(el)) ?? { width: el?.clientWidth ?? 0, height: el?.clientHeight ?? 0 };
const sharedResizeObserver = new ResizeObserver((entries) => {
  for (const entry of entries) {
    const el = entry.target as HTMLElement;
    chartSizes.set(el, { width: Math.round(entry.contentRect.width), height: Math.round(entry.contentRect.height) });
    if (el.id) queueChartResize(el.id);
  }
});

// --- Shared MutationObserver for theme changes ---
type ThemeCallback = (isDark: boolean, styles: Record<string, string>) => void;
const themeCallbacks: Set<ThemeCallback> = new Set();
let themeChangeScheduled = false;

const sharedThemeObserver = new MutationObserver((mutations) => {
  if (themeCallbacks.size === 0) return;
  const themeChanged = mutations.some((m) => m.type === 'attributes' && m.attributeName === 'data-theme');
  if (!themeChanged || themeChangeScheduled) return;
  themeChangeScheduled = true;
  requestAnimationFrame(() => {
    const isDarkMode = isDarkTheme();
    const computedStyle = getComputedStyle(document.body);
    const styles = {
      textColor: computedStyle.getPropertyValue('--color-textWeak').trim(),
      tooltipBg: computedStyle.getPropertyValue('--color-bgRaised').trim(),
      tooltipTextColor: computedStyle.getPropertyValue('--color-textStrong').trim(),
      tooltipBorderColor: computedStyle.getPropertyValue('--color-borderWeak').trim(),
    };
    themeCallbacks.forEach(cb => cb(isDarkMode, styles));
    themeChangeScheduled = false;
  });
});
sharedThemeObserver.observe(document.body, { attributes: true, attributeFilter: ['data-theme'] });

// Subscribe to the shared theme observer from other modules; returns an unsubscribe.
export const subscribeChartTheme = (cb: ThemeCallback): (() => void) => {
  themeCallbacks.add(cb);
  return () => { themeCallbacks.delete(cb); };
};

export { toHexColor as toEChartsColor } from './colorMapping';

// Read chart-related CSS tokens from the design system. Cached per theme: getComputedStyle
// interleaved with echarts' DOM writes forced a full-page style recalc on every series of
// every render (~1/3 of the log explorer's chart startup). Reading the key forces nothing.
let chartStylesCache: { key: string; styles: ReturnType<typeof readChartStyles> } | undefined;
export const getChartStyles = () => {
  const key = `${document.body.getAttribute('data-theme')}:${matchMedia('(prefers-color-scheme: dark)').matches}`;
  if (chartStylesCache?.key !== key) chartStylesCache = { key, styles: readChartStyles() };
  return chartStylesCache.styles;
};
const readChartStyles = () => {
  const cs = getComputedStyle(document.body);
  const get = (prop: string) => toHexColor(cs.getPropertyValue(prop).trim());
  return {
    textColor: get('--color-textWeak'),
    tooltipBg: get('--color-bgRaised'),
    tooltipTextColor: get('--color-textStrong'),
    // --color-borderWeak has never existed; the token is strokeWeak. The empty string
    // this returned made echarts fall back to its own palette, which is why bordered chart
    // marks came out in rotating chart colours instead of the neutral stroke.
    tooltipBorderColor: get('--color-strokeWeak'),
    chartBg: get('--color-chartBg'),
    chartMask: get('--color-chartMask'),
    errorColor: get('--color-textError'),
    warningColor: get('--color-textWarning'),
    successColor: get('--color-fillSuccess-strong'),
    strokeStrong: get('--color-strokeStrong'),
    brandColor: get('--color-fillBrand-strong'),
    // Shading for a subject's own interval on a wider chart (highlightBand).
    // The weak brand fill is already the token for "this region, not a value",
    // and carries its own alpha in both themes.
    highlightBandColor: get('--color-fillBrand-weak'),
  };
};

// A failed widget states so on one line at the top of its own card — the banner
// Widget.hs renders — rather than painting the message over the chart it is
// describing, which left both unreadable. Whatever the chart last drew stays
// visible underneath, which is usually the context you want while reading why
// the refresh failed. Only the legitimately-empty range keeps a centred overlay.
export const showChartError = (chartId: string, message: string, retry?: () => Promise<void>, stale = false) => {
  hideNoDataOverlay(chartId);
  const banner = $(`${chartId}_error`);
  banner?.toggleAttribute('data-stale', stale);
  // A stat tile's stale chip shows only its icon and Retry; the message rides on hover.
  if (stale) banner?.setAttribute('data-tippy-content', message);
  else banner?.removeAttribute('data-tippy-content');
  const msg = $(`${chartId}_errorMsg`);
  if (!msg) return;
  msg.textContent = message;
  msg.title = message;
  const button = $(`${chartId}_retry`) as HTMLButtonElement | null;
  if (button) {
    button.hidden = !retry;
    button.onclick = retry ? async () => {
      button.disabled = true;
      try { await retry(); } finally { button.disabled = false; }
    } : null;
  }
  $(`${chartId}_bordered`)?.setAttribute('data-widget-state', 'error');
};

const hideChartError = (chartId: string) => {
  const b = $(`${chartId}_bordered`);
  if (b?.dataset.widgetState === 'error') delete b.dataset.widgetState;
};
export const showNoDataOverlay = (chartId: string) => $(`${chartId}_bordered`)?.setAttribute('data-widget-state', 'empty');
export const hideNoDataOverlay = (chartId: string) => {
  const b = $(`${chartId}_bordered`);
  if (b?.dataset.widgetState === 'empty') delete b.dataset.widgetState;
};

// Loader + spotlight border move together, and both writes are deferred to a frame so a
// fetch never forces layout in the middle of a scroll.
const setChartLoading = (chartId: string, on: boolean, isStale: () => boolean) =>
  requestAnimationFrame(() => {
    if (isStale()) return;
    $(`${chartId}_loader`)?.classList.toggle('hidden', !on);
    $(`${chartId}_bordered`)?.classList.toggle('spotlight-border', on);
  });

// The parts of an echarts option that follow the theme rather than the data. Applied on
// construction and again on every theme change, so the two can't drift apart. Returns the
// styles it read, since both callers need more of them.
const applyChartTheme = (opt: Record<string, any>) => {
  const styles = getChartStyles();
  if (styles.textColor) {
    opt.legend = opt.legend || {};
    opt.legend.textStyle = { ...opt.legend.textStyle, color: styles.textColor };
    // Set outright: the theme echarts was created with supplies these otherwise, and keeps them after
    // a theme switch. Legend names are rich text, which takes only the global colour.
    opt.textStyle = { ...opt.textStyle, color: styles.textColor };
    for (const axis of [opt.xAxis, opt.yAxis].flat()) if (axis) axis.axisLabel = { ...axis.axisLabel, color: styles.textColor };
  }
  opt.tooltip = {
    ...opt.tooltip,
    backgroundColor: styles.tooltipBg,
    textStyle: { ...opt.tooltip?.textStyle, color: styles.tooltipTextColor },
    borderColor: styles.tooltipBorderColor,
    borderWidth: 1,
  };
  opt.backgroundColor = 'transparent';
  return styles;
};

// A grouped `summarize` arrives as text rows (a label, then its values) with no time column. Analysis
// rows carry text past the first column (a path's source/target, a funnel step's label), which stays
// text, as Widget.toWidgetDataset leaves it for the server-rendered first paint.
const cell = (v: ChartCell): ChartCell => (typeof v === 'string' && v.trim() !== '' && Number.isFinite(Number(v)) ? Number(v) : v);
export const chartRows = (data: ChartDataResponse): ChartRow[] =>
  data.dataset?.length ? data.dataset : (data.data_text ?? []).map(([label, ...values]) => [label, ...values.map(cell)]);

const MAX_VISIBLE_SERIES = 8;

// A heatmap reads `summarize count() by bin_auto(timestamp), log_bin(x)[, iff(status_code == "ERROR", "error", "ok")]`:
// time across, buckets up the side in value order, the count as shade. Cells holding errors are drawn
// in the error colour, as Dash0 does, so "are the slow requests the failing ones?" is one glance.
export const heatmapOptions = (opt: any, source: ChartRow[], unit: string, styles: { brandColor: string; textColor: string; errorColor: string; tooltipBg: string }) => {
  const [header = [], ...rows] = source;
  const cols = header.slice(1).map((h, i) => { const [v, status] = String(h).split(' / '); return { v: Number(v), err: status === 'error', col: i + 1 }; }).filter((c) => Number.isFinite(c.v));
  const present = [...new Set(cols.map((c) => c.v))].sort((x, y) => x - y);
  // log_bin's quarter-decade ladder keeps its empty steps, so equal heights mean equal ratios.
  const step = (v: number) => Math.round(Math.log10(v) * 4);
  const onLadder = present.length > 1 && present.every((v) => v > 0 && Math.abs(Math.log10(v) * 4 - step(v)) < 1e-6);
  const buckets = onLadder ? Array.from({ length: step(present.at(-1)!) - step(present[0]) + 1 }, (_, i) => 10 ** ((step(present[0]) + i) / 4)) : present;
  const colsOf = (v: number) => cols.filter((c) => (onLadder ? step(c.v) === step(v) : c.v === v));
  const label = (v: number) => (DURATION_UNITS.has(unit) ? formatDuration(convertToNanoseconds(v, unit)).replace('.0', '') : formatNumber(v));
  const sorted = [...rows].sort((r1, r2) => Number(r1[0]) - Number(r2[0]));
  const times = sorted.map((r) => Number(r[0]));
  // [x, y, count, errors, shade, from, to, low, high]: shaded by log count so one slow request stays visible
  // beside a thousand fast ones; the cell's own time and value bounds ride along for a click to filter by.
  const binMs = times.length > 1 ? Math.min(...times.slice(1).map((t, i) => t - times[i])) : 0;
  const cells = sorted.flatMap((r, x) => buckets.flatMap((v, y) => {
    const sum = (cs: typeof cols) => cs.reduce((acc, c) => acc + (Number(r[c.col]) || 0), 0);
    const n = sum(colsOf(v)), e = sum(colsOf(v).filter((c) => c.err));
    const high = buckets[y + 1] ?? (onLadder ? v * 10 ** 0.25 : Infinity);
    return n > 0 ? [[x, y, n, e, Math.log10((e || n) + 1), times[x], times[x] + binMs, v, high]] : [];
  }));
  const multiDay = times.length > 1 && times.at(-1)! - times[0] > 86_400_000;
  const time = (t: number, full = false) => window.echarts.time.format(t, full || multiDay ? '{MM}-{dd} {HH}:{mm}' : '{HH}:{mm}', false);
  const axis = { axisTick: { show: false }, axisLine: { show: false }, splitLine: { show: false } };
  // Errors in red over the brand-blue mass, as Dash0 separates them; a 1px gap keeps each cell legible.
  // Ramps are solid mixes into the card surface (bgRaised, which the tooltip shares), not alpha:
  // the count scale, drawn off the plot, then shows the same faint end the cells do.
  const layer = (name: string, data: number[][], seriesIndex: number, color: string, floor: number) => {
    const max = Math.max(1, ...data.map((d) => d[4]));
    return {
      visual: { show: false, seriesIndex, dimension: 4, min: Math.log10(2), max, inRange: { color: [window.echarts.color.lerp(floor, [styles.tooltipBg, color]), color] } },
      series: { name, type: 'heatmap', data, cursor: 'pointer', itemStyle: { color, borderColor: styles.tooltipBg, borderWidth: 1 }, emphasis: { itemStyle: { borderColor: styles.textColor, borderWidth: 1 } } },
    };
  };
  const errorCells = cells.filter((c) => c[3]), okCells = cells.filter((c) => !c[3]);
  // A lone error is still the signal: the error ramp starts nearly saturated.
  const layers = [layer('OK', okCells, 0, styles.brandColor, 0.3), layer('Errors', errorCells, 1, styles.errorColor, 0.75)];
  const maxCount = Math.max(1, ...cells.map((c) => c[2]));
  // The count scale reads in counts though the shade is log-scaled, as Dash0's "# of spans 0 ▭ max".
  const scale = { ...layers[0].visual, show: true, orient: 'horizontal', top: 0, right: 0, itemWidth: 8, itemHeight: 64, calculable: false, text: [`${formatNumber(maxCount)} (max)`, 'count: 1'], textGap: 6, textStyle: { color: styles.textColor, fontSize: 10 } };
  return {
    ...opt,
    dataset: undefined,
    // Click "OK" to hide it and leave only the failing cells.
    legend: { ...opt.legend, show: true, top: 0, data: errorCells.length ? ['Errors', 'OK'] : ['OK'], icon: 'rect', itemWidth: 8, itemHeight: 8, textStyle: { ...opt.legend?.textStyle, color: styles.textColor } },
    xAxis: { ...axis, type: 'category', data: times, axisLabel: { color: styles.textColor, hideOverlap: true, formatter: (t: string) => time(Number(t)) } },
    yAxis: { ...axis, type: 'category', data: buckets.map(label), axisLabel: { color: styles.textColor, hideOverlap: true } },
    visualMap: [scale, layers[1].visual],
    tooltip: {
      ...opt.tooltip,
      trigger: 'item',
      formatter: ({ value: [x, y, n, e] }: { value: number[] }) =>
        `${time(times[x], true)}<br/>${label(buckets[y])}${buckets[y + 1] ? ` – ${label(buckets[y + 1])}` : '+'}: <b>${formatNumber(n)}</b>${e ? `, <b>${formatNumber(e)} error${e === 1 ? '' : 's'}</b>` : ''}<br/><span style="opacity:.7">Click to see ${e ? 'all or only the errors' : 'these requests'}</span>`,
    },
    series: layers.map((l) => l.series),
  };
};

// Country shapes, fetched only once a geomap is on the page. A failed fetch is forgotten so the next
// render retries it.
let worldMapLoad: Promise<void> | null = null;
const ensureWorldMap = () =>
  (worldMapLoad ??= fetch(echartsUrls().worldMap)
    .then((r) => r.json().catch(asShown))
    .then((geo) => registerWorld(window.echarts, geo))
    .catch((e) => { worldMapLoad = null; throw e; }));

// A clicked heatmap cell as the events behind it: its time bin and value bucket, and only the errors when
// the cell is red. The Explorer narrows its own query and range; elsewhere the Explorer opens on them.
export const heatmapCellQuery = (query: string, errors: boolean, [, , , , , from, to, low, high]: number[]) => {
  const field = query.match(/log_bin\(\s*([\w.]+)\s*\)/)?.[1] ?? 'duration';
  const filter = [`${field} >= ${Math.ceil(low)}`, Number.isFinite(high) && `${field} < ${Math.ceil(high)}`, errors && 'status_code == "ERROR"'].filter(Boolean).join(' and ');
  return { filter, from: new Date(from).toISOString(), to: new Date(to > from ? to : from + 1).toISOString() };
};

// The y ceiling of the series still shown: hiding p95 in the legend rescales to what is left
// instead of leaving the rest pressed against the floor. Lines peak per point, stacked bars per row.
export const visibleMax = (source: ChartRow[], line: boolean, selected?: Record<string, boolean>) => {
  const [header = [], ...rows] = source;
  const cols = header.slice(1).flatMap((h, i) => (selected?.[String(h)] === false ? [] : [i + 1]));
  const peaks = rows.map((r) => { const vs = cols.map((c) => Number(r[c])).filter(Number.isFinite); return line ? Math.max(...vs) : vs.reduce((a, b) => a + b, 0); });
  const max = Math.max(...peaks.filter(Number.isFinite));
  return Number.isFinite(max) && max > 0 ? max : undefined;
};

// Sets the ceiling, and a duration axis's labels in the one unit that ceiling reads in.
const fitYAxis = (opt: any, unit: string, max: number | undefined) => {
  opt.yAxis = { ...opt.yAxis, max };
  if (DURATION_UNITS.has(unit) && max) {
    // The server's formatter still decides which ticks are labelled (max-only axes blank the rest).
    const base = baseYFormatters.get(opt) ?? opt.yAxis.axisLabel?.formatter;
    baseYFormatters.set(opt, base);
    const fmt = durationAxisFormatter(convertToNanoseconds(max, unit));
    opt.yAxis.axisLabel = { ...opt.yAxis.axisLabel, formatter: (v: number, i: number) => (typeof base === 'function' && base(v, i) === '' ? '' : fmt(convertToNanoseconds(v, unit))) };
  }
};

// Keep dense charts legible without changing their totals: rank series by peak value,
// retain the leaders, and fold the rest into one explicitly labelled series.
// `combine` folds the tail: a sum for counts, the max for latencies (a sum of p95s means nothing).
export const collapseLongTail = (data: ChartRow[], combine: (values: number[]) => number = (vs) => vs.reduce((a, b) => a + b, 0)): ChartRow[] => {
  if (!Array.isArray(data) || !Array.isArray(data[0])) return data;
  const [headers, ...rows] = data;
  const names = headers.slice(1) as string[];
  if (names.length <= MAX_VISIBLE_SERIES) return data;

  const ranked = names
    .map((name: string, index: number) => ({
      name,
      index,
      peak: Math.max(...rows.map((row) => (Number.isFinite(row?.[index + 1]) ? (row[index + 1] as number) : -Infinity))),
    }))
    .sort((a, b) => b.peak - a.peak || a.index - b.index);
  const visible = ranked.slice(0, MAX_VISIBLE_SERIES);
  const hidden = ranked.slice(MAX_VISIBLE_SERIES);

  return [
    [headers[0], ...visible.map((series) => series.name), otherBucketLabel(hidden.length)],
    ...rows.map((row) => {
      if (!Array.isArray(row)) return row;
      const hiddenValues = hidden.map((series) => row[series.index + 1]).filter(Number.isFinite) as number[];
      return [row[0], ...visible.map((series) => row[series.index + 1]), hiddenValues.length ? combine(hiddenValues) : null];
    }),
  ];
};

export const createSeriesConfig = (widgetData: WidGetData, name: string, i: number, total = 2) => {
  // A thresholded stat (e.g. Error Rate) is treated as a caution metric — color
  // it red so the signal isn't an arbitrary hash color, rather than leaving it to
  // getSeriesColor's hash. Assumes higher = worse; revisit (explicit intent field)
  // if a "good when high" or latency-SLO stat ever needs a non-red threshold.
  // Otherwise generic stat columns use the brand color; named series use their mapping.
  const isErrorStat = widgetData.widgetType === 'timeseries_stat' && widgetData.alertThreshold != null;
  // A lone aggregate column has no identity to encode, whatever the widget type.
  // getSeriesColor hashes the series *name*, which is what gives a service a stable
  // colour everywhere — but hashing the literal string "count(*)" yields an arbitrary
  // hue that reads as signal when it carries none. It rendered healthy checkout
  // throughput in the same red as an error-volume chart, on a page whose first design
  // principle is "colour is signal, not decoration". Grouped series are named by their
  // group value (service, status, ...) and still hash, which is the case the hash is for.
  const isGenericAggregate = name === 'value' || name.startsWith('count') || !name;
  // The page can say what a bare aggregate means when its name cannot (error volume vs
  // healthy throughput are both "count(*)"). Explicit intent, never a hash.
  const isErrorSeries = isGenericAggregate && widgetData.seriesIntent === 'error';
  const styles = getChartStyles(); // one getComputedStyle read per series, not three
  // An unreadable theme token reads as '' (a browser that drops Tailwind's @layer theme), which
  // modifyAlpha turns into undefined: addColorStop then threw on every animation frame.
  const paletteColor = (isErrorStat || isErrorSeries ? styles.errorColor : isGenericAggregate ? styles.brandColor : getSeriesColor(name, undefined, total === 1 ? styles.brandColor : undefined)) || getSeriesColor(name);

  const gradientColor = (opacity: number) => new window.echarts.graphic.LinearGradient(0, 0, 0, 1, [
    { offset: 0, color: window.echarts.color.modifyAlpha(paletteColor, opacity) },
    { offset: 1, color: window.echarts.color.modifyAlpha(paletteColor, 0) },
  ]);

  const backgroundStyle = { color: styles.chartBg };

  const inventorySeriesOpacity = widgetData.chartId?.startsWith('containers-') && i > 0 ? 0.72 : 1;
  const seriesOpt: any = {
    type: widgetData.chartType,
    name,
    stack: widgetData.chartType === 'line' ? undefined : widgetData.yAxisLabel || 'units',
    showSymbol: false,
    showBackground: true,
    backgroundStyle,
    barMaxWidth: '10',
    barMinHeight: '1',
    encode: { x: 0, y: i + 1 },
    // Hovering a legend entry fades the rest, which is how a band in a stack is found. The plot itself is
    // silent: fading every other line under the cursor hid the very values the axis tooltip lists.
    emphasis: { focus: 'series' },
    silent: true,
    itemStyle: { color: paletteColor, opacity: inventorySeriesOpacity },
  };

  // For line charts, also set lineStyle color
  if (widgetData.chartType === 'line') {
    const inventoryLineType = widgetData.chartId?.startsWith('containers-') ? ['solid', 'dashed', 'dotted'][i % 3] : 'solid';
    seriesOpt.lineStyle = { color: paletteColor, opacity: inventorySeriesOpacity, width: inventorySeriesOpacity === 1 ? 2.25 : 1.5, type: inventoryLineType };
    if (i === 0) seriesOpt.areaStyle = { color: gradientColor(0.24) };
    // For line charts in dark mode, override the symbol to avoid white centers
    if (isDarkTheme()) {
      seriesOpt.symbol = 'circle'; // Use filled circle instead of empty circle
      seriesOpt.symbolSize = 4;
    }
  }

  if (widgetData.widgetType == 'timeseries_stat') {
    seriesOpt.itemStyle = { color: gradientColor(1) };
    seriesOpt.areaStyle = { color: gradientColor(1) };
  }

  return seriesOpt;
};

export const updateChartConfiguration = (widgetData: WidGetData, opt: any, data: any) => {
  if (!data) return opt;

  if (widgetData.chartType === 'heatmap') return heatmapOptions(opt, data, widgetData.unit || 'ns', getChartStyles());
  if (widgetData.chartType === 'daybars') return dayBarsOptions(opt, data, getChartStyles());
  if (widgetData.chartType === 'map') return geomapOptions(window.echarts, opt, data, widgetData.unit ?? '', getChartStyles());
  if (widgetData.chartType === 'funnel') return funnelOptions(opt, data, getChartStyles());
  if (widgetData.chartType === 'retention') return retentionOptions(window.echarts, opt, data, getChartStyles());
  if (widgetData.chartType === 'sankey') return sankeyOptions(opt, data, getChartStyles(), analysisTop(widgetData.query ?? ''));
  const source = collapseLongTail(data, widgetData.summarizeBy && widgetData.summarizeBy !== 'sum' ? (vs) => Math.max(...vs) : undefined);
  opt.dataset = { ...opt.dataset, source };
  // Counts must not get fractional ticks (0.2, 0.6) when the peak is small.
  if (opt.yAxis && !Array.isArray(opt.yAxis) && opt.yAxis.type !== 'log')
    opt.yAxis.minInterval = source.slice(1).every((r: ChartCell[]) => r.slice(1).every((v) => v == null || Number.isInteger(v))) ? 1 : undefined;

  // Avoid unnecessary updates if data structure hasn't changed
  const cols = source[0]?.slice(1);
  const currentLegendData = opt.legend?.data;

  // Only update if legend data has actually changed
  if (JSON.stringify(cols) !== JSON.stringify(currentLegendData)) {
    opt.series = cols?.map((n: ChartCell, i: number) => createSeriesConfig(widgetData, String(n ?? ''), i, cols.length));
    opt.legend.data = cols;
  }

  opt.series?.forEach((series: any, i: number) => {
    if (series.type === 'line') {
      const points = source.flatMap((row: ChartRow, index: number) => (index > 0 && Number.isFinite(row[i + 1]) ? [index] : []));
      const gaps = points.slice(1).map((p, k) => p - points[k]).sort((a, b) => a - b);
      series.showSymbol = points.length === 1;
      // A metric scraped every 60s into 30s bins is null every other bin, and a line with no two
      // adjacent points draws nothing. Bridge the nulls when that is the series' own cadence.
      series.connectNulls = gaps.length > 0 && gaps[gaps.length >> 1] > 1;
    }
  });

  // Merge threshold markLines into first series to avoid a second setOption call
  const thresholds: Record<string, number> = {};
  if (widgetData.alertThreshold != null && Number.isFinite(widgetData.alertThreshold)) thresholds.alert = widgetData.alertThreshold;
  if (widgetData.warningThreshold != null && Number.isFinite(widgetData.warningThreshold)) thresholds.warning = widgetData.warningThreshold;
  if (Object.keys(thresholds).length > 0 && opt.series?.length) {
    // A stat tile's sparkline is too short to carry labels; the dashed lines and colours still say it.
    opt.series[0].markLine = { silent: true, symbol: 'none', data: createThresholdMarkLines(thresholds, widgetData.unit ?? '', widgetData.widgetType !== 'timeseries_stat') };
    // ECharts excludes markLines from automatic extents. Include thresholds in
    // the data-derived bounds, including streamed updates, with room for labels.
    // A sparkline doesn't: stretched to 5% its 0.02% series flattened under two dashed lines, and
    // ECharts clips an out-of-range markLine, so a threshold appears once the data nears it.
    const values = Object.values(thresholds);
    const bounds = ({ min, max }: { min: number; max: number }) => {
      // ECharts passes ±Infinity extents for an empty dataset; NaN bounds break the axis.
      const low = Math.min(0, Number.isFinite(min) ? min : 0, ...values);
      const high = Math.max(Number.isFinite(max) ? max : 0, ...values);
      const padding = (high - low || 1) * 0.05;
      return { min: low < 0 ? low - padding : 0, max: high + padding };
    };
    if (widgetData.widgetType !== 'timeseries_stat' && opt.yAxis.type !== 'log') {
      opt.yAxis.min = (data: { min: number; max: number }) => bounds(data).min;
      opt.yAxis.max = (data: { min: number; max: number }) => bounds(data).max;
    }
  }

  // The highlight band and release markers ride in the option itself: a data response replaces the whole option (notMerge).
  const marks = (widgetData.markers ?? []).map(m => ({ xAxis: new Date(m.at).getTime(), name: m.label })).filter(d => Number.isFinite(d.xAxis));
  opt.series = [...(opt.series ?? []).filter((s: any) => s.id !== '__markers' && s.id !== '__highlight'), ...highlightBand(widgetData)];
  if (marks.length) {
    const markLine = { silent: true, symbol: 'none', lineStyle: { color: getChartStyles().strokeStrong, type: 'dotted', width: 1 }, label: { formatter: '{b}', position: 'insideEndTop', fontSize: 10 }, data: marks };
    opt.series.push({ id: '__markers', type: 'line', data: [], silent: true, animation: false, markLine });
  }

  return opt;
};

// Fill a timeseries_stat's big number from the chart-data fetch: the
// representative scalar for its unit, or a no-data dash (stats null / empty
// range) so the loading spinner always resolves rather than spinning under an
// error overlay. Eager stat widgets keep their server-rendered value (no fetch).
const NO_DATA_VALUE = '—';
const setStatValue = (widgetData: WidGetData, stats: ChartDataResponse['stats'], from?: number, to?: number) => {
  const value = $(`${widgetData.chartId}Value`);
  if (!value) return;
  if (widgetData.hideValue) {
    value.textContent = '';
    value.classList.add('hidden');
    return;
  }
  if (stats == null) {
    // Fetch error: clear the spinner, but leave the chart's error overlay as the
    // sole failure signal rather than revealing a redundant "—" badge above it.
    value.textContent = '';
    return;
  }
  // textContent (not innerHTML): values are plain text, and the max/min prefix is a literal "<"/">".
  if ((stats.count ?? 0) > 0) {
    // A heatmap's unit labels its buckets; its cells, and so its headline, are counts.
    const formatted = widgetData.chartType === 'heatmap' ? formatNumber(Number(stats.sum)) : formatStatValue(statScalar(stats, widgetData.summarizeBy, from, to), widgetData.headlineUnit ?? widgetData.unit ?? '', widgetData.decimals);
    value.textContent = widgetData.summarizeByPrefix ? `${widgetData.summarizeByPrefix} ${formatted}` : formatted;
  } else {
    // No error rows is zero errors, not missing data.
    value.textContent = widgetData.seriesIntent === 'error' ? formatStatValue(0, widgetData.headlineUnit ?? widgetData.unit ?? '', widgetData.decimals) : NO_DATA_VALUE;
  }
  value.classList.remove('hidden');
};

// The /chart_data URL for a widget. Shared by the initial prefetch and every later
// refetch, so the two can't drift — the prefetch is only honoured when the URL it was
// issued against still matches (see takePrefetched).
export const chartDataUrl = ({
  chartId,
  query,
  querySQL,
  rollupSQL,
  rollupFrom,
  sqlSig,
  pid,
  chartType,
  binDensity,
  dbSource,
  timeFrom,
  timeTo,
  dashboardId,
  widgetType,
  scope,
}: Pick<WidGetData, 'chartId' | 'query' | 'querySQL' | 'rollupSQL' | 'rollupFrom' | 'sqlSig' | 'pid' | 'chartType' | 'binDensity' | 'dbSource' | 'timeFrom' | 'timeTo' | 'dashboardId' | 'widgetType' | 'scope'>): string => {
  const params = new URLSearchParams(window.location.search);
  params.set('pid', pid);
  if (dashboardId) params.set('dashboard_id', dashboardId);
  // A chart pinned to a scope (a monitor's preview) reads it in place of the viewer's selection.
  if (scope) params.set('pinned_scope', JSON.stringify(scope));
  // A widget carrying its own window is about that window, not the page's. `since`
  // has to go with them: the server prefers it over from/to, so leaving it behind
  // would silently widen the request back to the page range.
  if (timeFrom && timeTo) {
    params.delete('since');
    params.set('from', timeFrom);
    params.set('to', timeTo);
  } else if (!['since', 'from', 'to'].some((key) => params.get(key))) {
    // Infrastructure pages resolve an absent range to their local default server-side.
    // Carry that same default into /chart_data instead of falling back to its one-hour range.
    const defaultWindow = document.querySelector<HTMLElement>('[data-default-window]')?.dataset.defaultWindow;
    if (defaultWindow) params.set('since', defaultWindow);
  }
  // Lets the server size bin_auto buckets for how this widget renders (Widget.widgetBinDensity).
  if (binDensity ?? chartType) params.set('chart_type', binDensity ?? chartType);
  // SQL widgets can explicitly target Postgres. Leaving this out makes the
  // server select TimeFusion by default, where application rollup tables do
  // not exist.
  if (dbSource) params.set('db_source', dbSource);

  // The swapped panel's resolved constants supersede values carried by older links.
  const constants = getDashboardConstants(document.getElementById(chartId));
  Object.entries(constants).forEach(([key, value]) => {
    params.set(key, value as string);
  });

  // The page's query filters the widget's own; the server shapes the pair for the widget type
  // (Widget.chartQuery), binning a time chart and leaving a grouped summarize categorical.
  params.set('query', [params.get('query'), query].filter((q) => q && q !== 'null').join(' | '));
  if (widgetType) params.set('widget_type', widgetType);

  if (querySQL && querySQL !== 'null') params.set('query_sql', querySQL);
  if (rollupSQL && rollupFrom) {
    params.set('rollup_sql', rollupSQL);
    params.set('rollup_from', rollupFrom);
  }
  // The server's signature over the SQL above: without it only an editor may run SQL.
  if (sqlSig) params.set('sql_sig', sqlSig);

  return `/chart_data?${params}`;
};

// A widget whose data the server computed and embedded has no project to query. Fetching for one
// asks /chart_data for a default `count(*)` against `pid=null`, which answers 401, and a
// 401 on a chart fetch reloads the page: the 15s live tick was rebuilding the entire page
// — skeletons and all — instead of updating data in place.
const canFetchData = (widgetData: WidGetData) => !!widgetData.pid && widgetData.pid !== 'null';

// A widget's first request used to wait on echarts loading, the stagger queue, chart
// construction and an IntersectionObserver — on the log explorer that put it ~2.8s into
// the page. Nothing about the request depends on any of that, so it starts as soon as this
// module evaluates and the chart picks up the in-flight promise when it's ready.
const streamUrl = (url: string) => url.replace('/chart_data?', '/chart_data/stream?');
class ChartSessionError extends ShownFailure {}
// /chart_data intermittently answers 401 while the page's session is fine (server-side
// lookup, cause unknown); reloading on each one looped the page every ~2s. One re-fetch
// after a second confirms it, shared by every chart that hit it at the same time.
let sessionCheck: Promise<boolean> | undefined;
const sessionExpired = (url: string) => (sessionCheck ??= new Promise((resolve) => setTimeout(resolve, 1000))
  .then(() => fetch(url, { headers: { Accept: 'application/json' } }).then((res) => res.status === 401, () => false))
  .finally(() => { sessionCheck = undefined; }));

const checkChartResponse = async (res: Response) => {
  if (res.status === 401) {
    if (await sessionExpired(res.url) && shouldReloadForStaleChunk(Date.now(), sessionStorage, 60_000, 'monoscope:session-reload')) window.location.reload();
    throw new ChartSessionError('Session expired. Retry reloads the page.');
  }
  if (!res.ok) throw new ShownFailure(`widget request failed: ${res.status} ${res.statusText}`);
  return res;
};

export const prefetchChartData = (widgetData: WidGetData) => {
  const { chartId } = widgetData;
  if (!chartId || !canFetchData(widgetData) || chartDataPrefetch.has(chartId)) return;
  // Same viewport gate as queueChartInit. Off-screen widgets deliberately don't fetch
  // until scrolled to, so prefetching every one would turn a 40-widget dashboard into
  // 40 requests on load. Absent element (not yet in the DOM) counts as near.
  const el = $(chartId);
  if (el && !isNearChartViewport(el.getBoundingClientRect(), window.innerHeight)) return;
  const url = chartDataUrl(widgetData);
  // A failed prefetch resolves to null so the consumer falls back to a live fetch and
  // surfaces the real error, rather than inheriting a rejection nobody is awaiting yet.
  const entry: ChartPrefetch = { url, response: Promise.resolve(null), controller: new AbortController() };
  entry.response = limitedFetch(streamUrl(url), res => checkChartResponse(res).then(res => readChartResponse<ChartDataResponse>(res, data => {
    entry.latest = data;
    entry.partial?.(data);
  })), entry.controller.signal, el).catch(() => null);
  chartDataPrefetch.set(chartId, entry);
};

// Single-use, and only for the URL it was issued against: if the query changed between
// prefetch and first render, the stale body must not be adopted.
const takePrefetched = async (chartId: string, url: string, partial: (data: ChartDataResponse) => void, signal: AbortSignal): Promise<ChartDataResponse | null> => {
  const entry = chartDataPrefetch.get(chartId);
  if (!entry) return null;
  chartDataPrefetch.delete(chartId);
  if (entry.url !== url) { entry.controller.abort(); return null; }
  const abort = () => entry.controller.abort();
  signal.addEventListener('abort', abort, { once: true });
  entry.partial = partial;
  if (entry.latest) partial(entry.latest);
  try { return await entry.response; }
  finally { signal.removeEventListener('abort', abort); }
};

// `showLoader` is false for a refresh nobody asked for. A timer tick that swaps the loader in
// over a chart that is already drawn reads as the page breaking, several times a minute, and it
// tells the reader nothing they need — the previous rendering stays correct right up until the
// new data replaces it. Loaders belong to the initial load and to explicit user actions.
const chartRefreshState = new WeakMap<object, { url: string; hasData: boolean; failures: number; retryAt: number }>();
const BACKGROUND_FAILURE_THRESHOLD = 3;
// A failing query (a TimeFusion timeout costs 90s each) must not be re-issued on every live tick.
const BACKOFF_BASE_MS = 15_000;
const BACKOFF_MAX_MS = 600_000;
const chartRequests = new WeakMap<object, AbortController>();
const BUSY_DELAY_MS = 250;
const PARTIAL_DRAW_DELAY_MS = 300;

// Every response snapshot uses the same scale, dimensions and series mapping.
// A stream's partial frames often repeat the final answer exactly; each full rebuild costs
// ~100ms of main thread at 4x CPU, so an unchanged snapshot is not redrawn.
const drawnResponse = new WeakMap<object, string>();
const baseYFormatters = new WeakMap<object, unknown>();
// The layout each chart last drew, so a resize redraws only when its insets or legend change.
const drawnLayouts = new WeakMap<object, string>();
const drawnSeriesCounts = new WeakMap<object, number>();
// Legend toggles, which a replacing redraw would otherwise reset on every live tick.
const legendSelections = new WeakMap<object, Record<string, boolean>>();
export const drawSized = (chart: any, el: HTMLElement | null, options: any, unit = '', notMerge = false, onlyIfChanged = false) => {
  // A null source is the server's "fetch me": there is nothing to draw until the data lands.
  if (options.dataset && options.dataset.source == null) return;
  const { width, height } = sizeOf(el);
  const layout = chartLayoutForSize(options, width, height, (v) => formatStatValue(v, unit));
  const key = JSON.stringify([layout.grid, layout.legend, layout.xAxis?.axisLabel]);
  if (onlyIfChanged && drawnLayouts.get(chart) === key) return;
  drawnLayouts.set(chart, key);
  // After a redraw echarts shows an open tooltip again from its old data, which throws for a series that has gone.
  const seriesCount = layout.series?.length ?? 0;
  if (seriesCount < (drawnSeriesCounts.get(chart) ?? 0)) chart.dispatchAction({ type: 'hideTip' });
  drawnSeriesCounts.set(chart, seriesCount);
  const selected = legendSelections.get(chart);
  chart.setOption(withTooltipOnHover(chart, el, selected && layout.legend ? { ...layout, legend: { ...layout.legend, selected } } : layout), { lazyUpdate: true, ...(notMerge && { replaceMerge: REPLACED_ON_REDRAW }) });
  zoomArmers.get(chart)?.();
};
// Dragging across a time chart sets the page's time range. It arms under a mouse only: a touch drag
// scrolls the page. A redraw drops the drag cursor, so it re-arms. The log explorer wires its own.
const zoomArmers = new WeakMap<object, () => void>();
const enableDragZoom = (chart: any, el: HTMLElement, isTimeChart: () => boolean, signal: AbortSignal) => {
  if ($('log_explorer_form') || !document.querySelector('[id$="-currentRange"]')) return;
  let hovered = false;
  const arm = () => {
    if (!hovered || !isTimeChart() || chart.isDisposed()) return;
    chart.setOption({ toolbox: { feature: { dataZoom: { yAxisIndex: 'none', icon: { zoom: 'none', back: 'none' }, brushStyle: { color: getChartStyles().brandColor, opacity: 0.2, borderWidth: 0 } } } } });
    chart.dispatchAction({ type: 'takeGlobalCursor', key: 'dataZoomSelect', dataZoomSelectActive: true });
  };
  zoomArmers.set(chart, arm);
  el.addEventListener('pointerenter', (e) => { hovered = e.pointerType === 'mouse'; arm(); }, { signal });
  el.addEventListener('pointerleave', () => (hovered = false), { signal });
  chart.on('datazoom', ({ batch }: { batch?: { startValue: string; endValue: string }[] }) => {
    const range = parseChartZoom(batch);
    if (!range) return;
    window.updateTimePicker(range);
    window.dispatchQueryUpdate();
  });
};
// A chart builds its tooltip on first hover. Built up front, each chart scrolled past measured the
// page once for it (1.8s over eight screens of metrics), and most are never hovered.
const heldTooltips = new WeakMap<object, unknown>();
const liveTooltips = new WeakSet<object>();
// Past about 15 series a tooltip outgrows the screen (80 are 1,950px), so it scrolls and takes the pointer.
// Shorter ones stay click-through: one under the cursor would swallow a click or a drag to zoom.
const fitTooltip = (option: any) => {
  const tall = option.series?.length > 15;
  return { ...option.tooltip, enterable: tall, confine: tall, extraCssText: tall ? 'max-height: min(24rem, 60vh); overflow-y: auto; overscroll-behavior: contain' : '' };
};
const withTooltipOnHover = (chart: any, el: HTMLElement | null, drawn: any) => {
  if (!drawn.tooltip) return drawn;
  const option = { ...drawn, tooltip: fitTooltip(drawn) };
  if (!el || liveTooltips.has(chart)) return option;
  if (!heldTooltips.has(chart)) el.addEventListener('pointerenter', () => {
    liveTooltips.add(chart);
    if (!chart.isDisposed()) chart.setOption({ tooltip: heldTooltips.get(chart) });
  }, { once: true });
  heldTooltips.set(chart, option.tooltip);
  const { tooltip: _, ...rest } = option;
  return rest;
};
// A redraw replaces every component a chart declares except the tooltip: rebuilding that each draw
// re-measured the page (four forced layouts a draw, 3s scrolling the metrics page). Undeclared types go.
const REPLACED_ON_REDRAW = ['series', 'dataset', 'grid', 'xAxis', 'yAxis', 'polar', 'radiusAxis', 'angleAxis', 'singleAxis', 'parallel', 'parallelAxis',
  'geo', 'calendar', 'legend', 'title', 'dataZoom', 'visualMap', 'toolbox', 'brush', 'timeline', 'graphic', 'axisPointer'];
const applyChartResponse = (chart: any, opt: any, widgetData: WidGetData, data: ChartDataResponse) => {
  const el = $(widgetData.chartId);
  const { width, height } = sizeOf(el);
  const rows = chartRows(data);
  const key = JSON.stringify([width, height, data.from, data.to, data.headers, data.stats, rows]);
  if (drawnResponse.get(chart) === key) return;
  drawnResponse.set(chart, key);
  const headers = data.headers?.map(h => h === 'timestamp' || h === 'created_at'
    ? h : h.substring(0, 75) + (h.length > 75 ? '...' : ''));
  if (opt.xAxis?.type !== 'category') opt.xAxis = { ...opt.xAxis, min: data.from, max: data.to };
  opt.dataset.source = [headers || [], ...rows];
  // A partial frame carries no stats yet; its axis stays automatic until the complete one lands.
  fitYAxis(opt, widgetData.unit ?? '', data.stats == null ? undefined : visibleMax(opt.dataset.source, widgetData.chartType === 'line', legendSelections.get(chart)));
  drawSized(chart, el, updateChartConfiguration(widgetData, opt, opt.dataset.source), widgetData.unit, true);
};

const updateChartData = async (chart: any, opt: any, shouldFetch: boolean, widgetData: WidGetData, lifetimeSignal: AbortSignal, showLoader = true) => {
  if (!shouldFetch || !canFetchData(widgetData) || lifetimeSignal.aborted) return;
  const { chartId } = widgetData;
  const url = chartDataUrl(widgetData);
  let state = chartRefreshState.get(chart);
  const drawn = !!state;
  if (!state || state.url !== url) {
    state = { url, hasData: false, failures: 0, retryAt: 0 };
    chartRefreshState.set(chart, state);
  }
  // A timer must not replace an unfinished stream with a blocking refresh, nor retry before the backoff.
  if (!showLoader && (chartRequests.has(chart) || Date.now() < state.retryAt)) return;
  chartRequests.get(chart)?.abort();
  const request = new AbortController();
  chartRequests.set(chart, request);
  const signal = request.signal;
  const abort = () => request.abort();
  lifetimeSignal.addEventListener('abort', abort, { once: true });

  const superseded = beginChartFetch(chartId);
  const isStale = () => lifetimeSignal.aborted || signal.aborted || superseded();
  let receivedPartial = false;
  const subtitle = $(`${chartId}Subtitle`);
  const retry = () => updateChartData(chart, opt, true, widgetData, lifetimeSignal);
  const reportFailure = (message: string, action = retry) => {
    state.failures++;
    state.retryAt = Date.now() + Math.min(BACKOFF_MAX_MS, BACKOFF_BASE_MS * 2 ** (state.failures - 1));
    chart.hideLoading();
    if (!showLoader && state.hasData) {
      if (state.failures >= BACKGROUND_FAILURE_THRESHOLD) {
        showChartError(chartId, 'Updates delayed. Showing last successful data.', action, true);
      }
      return;
    }
    if (receivedPartial) {
      message = `Incomplete results. ${message}`;
      if (subtitle) subtitle.textContent = 'Incomplete results';
    } else if (showLoader && subtitle) subtitle.textContent = '';
    showChartError(chartId, message, action);
    if (!state.hasData) setStatValue(widgetData, null);
  };
  let busy = false;
  let busyTimer: ReturnType<typeof setTimeout> | undefined;
  const labelBusy = () => {
    if (busy && subtitle) subtitle.textContent = receivedPartial ? 'Loading partial results…' : 'Loading…';
  };
  const showBusy = () => {
    if (isStale()) return;
    busy = true;
    labelBusy();
    setChartLoading(chartId, true, isStale);
  };
  // Batch DOM updates before fetch. The stat value rendered by the server (or the previous
  // fetch) stays up until the response replaces it; blanking it read as the tile breaking.
  if (showLoader) {
    hideChartError(chartId);
    $(chartId)?.removeAttribute('data-chart-partial');
    $(chartId)?.setAttribute('aria-busy', 'true');
    // A quick answer replaces a drawn chart directly: a spinner and label for a few frames read as a flicker.
    if (drawn) busyTimer = setTimeout(showBusy, BUSY_DELAY_MS);
    else showBusy();
  }

  // The first partial draws at once; later ones only when the final answer is slow. Each is
  // a full ~100ms rebuild at 4x CPU, and a fast stream would otherwise draw three times.
  let partialTimer: ReturnType<typeof setTimeout> | undefined;
  try {
    const drawPartial = (data: ChartDataResponse) => {
      if (isStale()) return;
      labelBusy();
      if (chartRows(data).length) {
        chart.hideLoading();
        hideNoDataOverlay(chartId);
      }
      applyChartResponse(chart, opt, widgetData, data);
      // Keep incomplete totals out of stat tiles. The loading state distinguishes
      // a partial chart from an empty or complete result.
      const element = $(chartId);
      element?.setAttribute('aria-busy', 'true');
      element?.setAttribute('data-chart-partial', 'true');
    };
    const partial = (data: ChartDataResponse) => {
      if (isStale() || !showLoader) return;
      const first = !receivedPartial;
      receivedPartial = !!chartRows(data).length;
      clearTimeout(partialTimer);
      if (first) drawPartial(data);
      else partialTimer = setTimeout(() => drawPartial(data), PARTIAL_DRAW_DELAY_MS);
    };
    const data: ChartDataResponse =
      (await takePrefetched(chartId, url, partial, signal)) ??
      (await limitedFetch(showLoader ? streamUrl(url) : url, res => checkChartResponse(res).then(res => readChartResponse<ChartDataResponse>(res, partial)), signal, $(chartId)));
    clearTimeout(partialTimer);
    const { from, to, rows_per_min, stats, error } = data;
    const dataset = chartRows(data);
    if (isStale()) return; // a newer fetch already won; don't overwrite its state
    if (error) {
      // Server-reported SQL failure: the error banner, not the "no data" overlay,
      // so the user can distinguish a broken widget from an empty range.
      reportFailure(error);
      return;
    }
    // A rate of a summed latency or percentage ("88.3M/min" over p99s) means nothing: only counts get one.
    if (subtitle) subtitle.textContent = rows_per_min == null || widgetData.summarizeBy !== 'sum' ? '' : `${formatStatValue(rows_per_min, '')}/min`;

    // Representative scalar for the unit (rate/mean/…), not a blind sum of
    // per-bin values — see statScalar. from/to are ms, needed for rate. count<1
    // (empty range) renders the no-data dash, matching the chart overlay below.
    setStatValue(widgetData, stats, from, to);

    chart.hideLoading();
    hideChartError(chartId); // this refresh succeeded; clear the previous failure
    if (!dataset || dataset.length === 0) {
      showNoDataOverlay(chartId);
    } else {
      hideNoDataOverlay(chartId);
    }
    applyChartResponse(chart, opt, widgetData, data);
    $(chartId)?.removeAttribute('data-chart-partial');
    $(chartId)?.setAttribute('aria-busy', 'false');
    state.hasData = !!dataset?.length;
    state.failures = 0;
    state.retryAt = 0;
    if ((window as any).barChart) {
      (window as any).barChart.dispatchAction({
        type: 'takeGlobalCursor',
        key: 'dataZoomSelect',
        dataZoomSelectActive: true,
      });
    }
    window.dispatchEvent(new CustomEvent('chart-updated', { detail: { chartId, total: sumTimeseriesValues(dataset) } }));
  } catch (e) {
    clearTimeout(partialTimer);
    if (isStale()) return;
    logFailure('Failed to fetch new data:', e);
    if (e instanceof ChartSessionError) reportFailure(e.message, async () => window.location.reload());
    else reportFailure(e instanceof ChartQueryError ? e.message : "Couldn't load this chart. Retry to fetch it again.");
  } finally {
    clearTimeout(busyTimer);
    lifetimeSignal.removeEventListener('abort', abort);
    if (chartRequests.get(chart) === request) chartRequests.delete(chart);
    if (!isStale()) {
      setChartLoading(chartId, false, isStale);
      $(chartId)?.setAttribute('aria-busy', 'false');
    }
  }
};

// A chart-data timeseries is [timestamp, seriesA, seriesB, ...]. Summing every
// numeric series cell gives the event total already fetched for the chart,
// without issuing a second count query from Log Explorer.
export const sumTimeseriesValues = (dataset: unknown): number | null => {
  if (!Array.isArray(dataset)) return null;
  let total = 0;
  for (const row of dataset) {
    if (!Array.isArray(row)) continue;
    for (const value of row.slice(1)) {
      if (typeof value === 'number' && Number.isFinite(value)) total += value;
    }
  }
  return total;
};

declare global {
  interface Window {
    formatNumber: (num: number | null | undefined) => string;
    formatBytes: (num: number | null | undefined) => string;
    convertToNanoseconds: (value: number, unit: string) => number;
    formatDuration: (ns: number) => string;
  }
}

type WidGetData = {
  chartType: string;
  binDensity?: string;
  decimals?: number | null;
  opt: Record<string, any>;
  chartId: string;
  query: string;
  sql: string;
  querySQL: string;
  rollupSQL?: string | null;
  rollupFrom?: string | null;
  sqlSig?: string | null;
  dbSource?: string | null;
  theme: string;
  yAxisLabel: string;
  pid: string;
  summarizeBy: string;
  summarizeByPrefix: string;
  widgetType: string;
  queryAST: string;
  legendPosition?: string;
  unit?: string;
  headlineUnit?: string;
  alertThreshold?: number | null;
  seriesIntent?: string | null;
  warningThreshold?: number | null;
  hideValue?: boolean;
  // Pins the widget's own query window instead of inheriting the page's, and shades
  // the subject's extent inside it. Both are ISO-8601; absent on ordinary widgets.
  timeFrom?: string | null;
  timeTo?: string | null;
  highlightFrom?: string | null;
  highlightTo?: string | null;
  // Labelled instants (e.g. releases) drawn as vertical lines; `at` is ISO-8601.
  markers?: { label: string; at: string }[] | null;
  dashboardId?: string | null;
  scope?: { environment?: string | null; service?: string | null } | null;
};

/**
 * Shade the subject's own interval on a chart whose window is wider than it.
 *
 * This is the detail every vendor surveyed treats as the point of showing the chart
 * at all: a span's metrics are only meaningful once you can see whether the span sat
 * inside the spike or merely near it. The band is drawn on a throwaway series rather
 * than on series[0] so it survives a data refresh replacing the real series, and it
 * is non-interactive so it never steals a tooltip from the data.
 */
const highlightBand = ({ highlightFrom, highlightTo, timeFrom, timeTo }: WidGetData): object[] => {
  if (!highlightFrom || !highlightTo) return [];
  const from = new Date(highlightFrom).getTime();
  const to = new Date(highlightTo).getTime();
  if (!Number.isFinite(from) || !Number.isFinite(to)) return [];

  // Most spans are milliseconds inside a window of minutes, where a band drawn to
  // scale is narrower than a pixel — an overlay nobody can see is the same as no
  // overlay. Below that threshold say *where* rather than *how long*: a line marks
  // the instant honestly, whereas widening the band to be visible would overstate
  // the duration, which is the one thing the reader is here to judge.
  const windowMs =
    timeFrom && timeTo ? new Date(timeTo).getTime() - new Date(timeFrom).getTime() : NaN;
  const tooNarrow = Number.isFinite(windowMs) && windowMs > 0 && (to - from) / windowMs < 0.01;
  const styles = getChartStyles();
  const color = styles.highlightBandColor || 'rgba(99,102,241,0.12)';
  const mark = tooNarrow
    ? {
        markLine: {
          silent: true,
          symbol: 'none',
          lineStyle: { color: styles.brandColor, type: 'dashed', width: 1 },
          label: { show: false },
          data: [{ xAxis: from }],
        },
      }
    : {
        markArea: {
          silent: true,
          itemStyle: { color },
          data: [[{ xAxis: from }, { xAxis: to }]],
        },
      };
  return [{ id: '__highlight', type: 'line', data: [], silent: true, animation: false, ...mark }];
};

type Exemplar = { trace_id: string; timestamp: string; value: number; metric_name: string; url: string };

/**
 * Grafana's exemplar diamonds: one marker per representative trace, drawn over the
 * series at (the exemplar's own timestamp, its value). Clicking one opens the trace
 * it was recorded in.
 *
 * The exemplar timestamp is deliberately not the metric row's — a cumulative
 * histogram re-exports a weeks-old exemplar for every bucket it has not hit since —
 * so a marker can legitimately land outside the fetched series. The server already
 * filters to the requested window; anything left is real.
 */
export const attachExemplars = async (chart: any, url: string, signal: AbortSignal) => {
  const qs = new URLSearchParams();
  copyParams(new URLSearchParams(location.search), qs);
  const res = await fetch(qs.size ? `${url}?${qs}` : url, { headers: { Accept: 'application/json' }, signal });
  if (!res.ok) return;
  const exemplars: Exemplar[] = await res.json();
  if (!exemplars.length || chart.isDisposed()) return;

  const series = (chart.getOption()?.series ?? []).slice();
  series.push({
    type: 'scatter',
    name: 'Exemplars',
    symbol: 'diamond',
    symbolSize: 9,
    z: 10,
    itemStyle: { color: getChartStyles().brandColor, borderColor: '#fff', borderWidth: 1 },
    data: exemplars.map((e) => [new Date(e.timestamp).getTime(), e.value, e]),
    tooltip: {
      formatter: (p: { data: [number, number, Exemplar] }) =>
        `<b>${escape(p.data[2].metric_name)}</b><br/>${escape(String(p.data[2].value))}<br/><span style="font-family:monospace">${escape(p.data[2].trace_id)}</span><br/>Click to open the trace`,
    },
  });
  chart.setOption({ series }, false);
  chart.on('click', (p: { seriesName?: string; data?: [number, number, Exemplar] }) =>
    p.seriesName === 'Exemplars' && p.data?.[2]?.url ? visit(p.data[2].url) : undefined
  );
};

const chartUpdaters = new Map<string, (widgetData: WidGetData) => void>();
const chartLayoutUpdaters = new Map<string, () => void>();
for (const event of ['htmx:after:swap', 'htmx:after:settle']) document.addEventListener(event, () => scheduleChartWidgets());

// Global resize queue to batch chart resize operations
const resizeQueue = new Set<string>();
let resizeFrameScheduled = false;

const processResizeQueue = () => {
  if (resizeQueue.size === 0) {
    resizeFrameScheduled = false;
    return;
  }

  // Process all queued resizes in a single frame
  resizeQueue.forEach((chartId) => {
    const chartEl = $(chartId);
    if (chartEl) {
      // A page may observe an element without ever loading echarts — the service map is DOM,
      // not canvas — and a missing global must not throw for every other chart in the queue.
      const chart = window.echarts?.getInstanceByDom(chartEl);
      if (chart && !chart.isDisposed()) {
        chartLayoutUpdaters.get(chartId)?.();
        chart.resize();
      }
    }
  });

  resizeQueue.clear();
  resizeFrameScheduled = false;
};

const queueChartResize = (chartId: string) => {
  resizeQueue.add(chartId);

  if (!resizeFrameScheduled) {
    resizeFrameScheduled = true;
    requestAnimationFrame(processResizeQueue);
  }
};

// A funnel widget whose query is not a `funnel` analysis predates the analysis renderer: it stays a bar chart.
const asLegacyFunnel = (w: WidGetData): WidGetData => (w.chartType === 'funnel' && !/\|\s*funnel\b|^\s*funnel\b/.test(w.query ?? '') ? { ...w, chartType: 'bar' } : w);

export const chartWidget = (raw: WidGetData) => {
  let widgetData = asLegacyFunnel(raw);
  const { chartType, chartId } = widgetData,
    chartEl = $(chartId),
    liveStreamCheckbox = $('streamLiveData') as HTMLInputElement;
  const settling = chartEl?.closest('.htmx-settling');
  if (settling) {
    settling.addEventListener('htmx:after:settle', () => chartWidget(widgetData), { once: true });
    return;
  }
  // A re-rendered widget whose chart element survived (morph swap) keeps its instance,
  // listeners and observers; only the option changes. A replaced element has no instance.
  if (chartType === 'map' && !window.echarts.getMap('world')) return void ensureWorldMap().then(() => chartWidget(widgetData), (e) => logFailure('world map failed to load', e));
  const existingChart = window.echarts.getInstanceByDom(chartEl);
  const update = chartUpdaters.get(chartId);
  if (existingChart && !existingChart.isDisposed() && update) return update(widgetData);

  let intervalId: NodeJS.Timeout | null = null;
  const controller = new AbortController();
  let { opt } = widgetData;

  chartDisposers.get(chartId)?.();
  existingChart?.dispose();

  const isDarkMode = isDarkTheme();
  const theme = isDarkMode ? 'dark' : widgetData.theme || 'default';
  const chart = window.echarts.init(chartEl, theme);
  chart.group = 'default';
  // A heatmap's, map's or day strip's drawn option is built from the data, not the server shell: a resize rebuilds it whole.
  const builtFromData = ['heatmap', 'map', 'daybars', 'funnel', 'retention', 'sankey'].includes(chartType);
  chartLayoutUpdaters.set(chartId, () =>
    builtFromData
      ? drawSized(chart, chartEl, updateChartConfiguration(widgetData, opt, opt.dataset.source), widgetData.unit, true)
      : drawSized(chart, chartEl, opt, widgetData.unit, false, true));
  // Shift-click isolates a series; shift-clicking the isolated one brings every series back.
  let shiftClick = false;
  chartEl?.addEventListener('pointerdown', (e) => (shiftClick = e.shiftKey), { capture: true, signal: controller.signal });
  if (widgetData.chartType === 'heatmap')
    chart.on('click', ({ seriesName, value, event }: { seriesName: string; value: number[]; event?: { event?: MouseEvent } }) => {
      // A cell opens its events; one holding errors first asks whether to open all of them or only the errors.
      const menu = document.getElementById(`${widgetData.chartId}_cell_menu`);
      const click = event?.event;
      if (seriesName !== 'Errors' || !menu || !click) return openCell(false);
      menu.querySelector('[data-cell-count]')!.textContent = formatNumber(value[2]);
      menu.querySelector('[data-cell-errors]')!.textContent = formatNumber(value[3]);
      menu.style.cssText = `position:fixed;inset:auto;left:${Math.min(click.clientX, window.innerWidth - 208)}px;top:${click.clientY + 8}px`;
      menu.onclick = (e) => {
        const view = (e.target as Element).closest<HTMLElement>('[data-cell-view]')?.dataset.cellView;
        if (!view) return;
        menu.hidePopover();
        openCell(view === 'errors');
      };
      chart.dispatchAction({ type: 'hideTip' });
      menu.showPopover();
      menu.querySelector<HTMLElement>('[data-cell-view]')?.focus();

      function openCell(errors: boolean) {
        const { filter, from, to } = heatmapCellQuery(widgetData.query ?? '', errors, value);
        const editor = document.getElementById('filterElement') as any;
        if (!editor?.handleAddQuery) {
          // A dashboard query still carries its variables; the page URL holds their values.
          const vars = new URLSearchParams(window.location.search);
          const events = (widgetData.query ?? '').split('|')[0].trim().replace(/\{\{var-([\w-]+)\}\}/g, (_, k) => vars.get(`var-${k}`) ?? '');
          visit(`/p/${widgetData.pid}/log_explorer?${new URLSearchParams({ query: [events, filter].filter(Boolean).join(' and '), from, to })}`);
          return;
      }
      const url = new URL(window.location.href);
      url.searchParams.set('from', from);
      url.searchParams.set('to', to);
      url.searchParams.delete('since');
      window.history.replaceState({}, '', url);
      window.updateTimePicker?.({ from, to }, { skipSetParams: true });
      // The heatmap view hides the list it is filtering, so the click lands on the events themselves.
      if ((document.getElementById('viz-heatmap') as HTMLInputElement | null)?.checked) document.getElementById('viz-logs')?.click();
      editor.handleAddQuery(filter);
      }
    });
  // A funnel step or flow node offers the events behind it, and the same path in the other view:
  // where a step's people went next, or a funnel along a node's busiest onward path.
  if (chartType === 'funnel' || chartType === 'sankey')
    chart.on('click', (p: any) => {
      const query = widgetData.query ?? '';
      const field = analysisNodeField(query);
      const name = String(p.name ?? '');
      const value = chartType === 'funnel' ? p.data?.label : p.dataType === 'node' && field ? name.slice(name.indexOf('|') + 1) : undefined;
      if (!value || value === '$exit' || value === 'Other') return;
      // A dashboard query still carries its variables; the page URL holds their values.
      const vars = new URLSearchParams(window.location.search);
      const filled = query.replace(/\{\{var-([\w-]+)\}\}/g, (_, k) => vars.get(`var-${k}`) ?? '');
      const explore = (q: string, viz?: string) => {
        const params = new URLSearchParams();
        copyParams(vars, params);
        params.set('query', q);
        if (viz) params.set('viz_type', viz);
        visit(`/p/${widgetData.pid}/log_explorer?${params}`);
      };
      // The server renders the menu only where there is a second action (a sankey needs a funnel tab).
      const menu = document.getElementById(`${widgetData.chartId}_path_menu`);
      const otherItem = menu?.querySelector<HTMLElement>('[data-path-action=other]');
      const actions: Record<string, () => void> = {
        events: () => explore([analysisFilters(filled), chartType === 'funnel' ? value : `${field} == ${JSON.stringify(value)}`].filter(Boolean).join(' | ')),
        other: chartType === 'funnel'
          ? () => explore(nextFlowsQuery(filled, value), 'sankey')
          : () => {
              // The funnel tab the server named, in the page's time range.
              const url = new URL(otherItem?.dataset.href ?? '', window.location.href);
              url.search = window.location.search;
              const path = flowPathFrom(opt.dataset.source, Number(name.split('|')[0]), value);
              // A path shorter than the funnel leaves the rest unset, to be picked, not a stale step.
              [1, 2, 3].forEach((i) => (path[i - 1] ? url.searchParams.set(`var-step${i}`, path[i - 1]) : url.searchParams.delete(`var-step${i}`)));
              visit(url.href);
            },
      };
      const click = p.event?.event as MouseEvent | undefined;
      if (!menu || !click) return actions.events();
      menu.style.cssText = `position:fixed;inset:auto;left:${Math.min(click.clientX, window.innerWidth - 216)}px;top:${click.clientY + 8}px`;
      menu.onclick = (e) => {
        const action = (e.target as Element).closest<HTMLElement>('[data-path-action]')?.dataset.pathAction;
        if (!action) return;
        menu.hidePopover();
        actions[action]?.();
      };
      chart.dispatchAction({ type: 'hideTip' });
      menu.showPopover();
      menu.querySelector<HTMLElement>('[data-path-action]')?.focus();
    });
  chart.on('legendselectchanged', ({ name, selected }: { name: string; selected: Record<string, boolean> }) => {
    if (shiftClick) {
      const names = Object.keys(selected), prev = legendSelections.get(chart);
      const isolated = prev?.[name] !== false && names.every((n) => n === name || prev?.[n] === false);
      selected = Object.fromEntries(names.map((n) => [n, isolated || n === name]));
      chart.setOption({ legend: { selected } });
    }
    legendSelections.set(chart, selected);
    if (typeof opt.yAxis?.max === 'function' || !['line', 'bar'].includes(widgetData.chartType)) return;
    fitYAxis(opt, widgetData.unit ?? '', visibleMax(opt.dataset.source, widgetData.chartType === 'line', selected));
    chart.setOption({ yAxis: { max: opt.yAxis.max, axisLabel: opt.yAxis.axisLabel } });
  });

  (window as any)[`${chartType}Chart`] = chart;

  const render = (notMerge = false) => {
    const styles = applyChartTheme(opt);
    if (opt.series?.[0]?.backgroundStyle) {
      opt.series[0].backgroundStyle = { color: styles.chartBg };
    }
    // A heatmap or map replaces both axes, which a merge would keep from the server's time-series shell.
    drawSized(chart, chartEl, updateChartConfiguration(widgetData, opt, opt.dataset.source), widgetData.unit, notMerge || builtFromData);
    drawnResponse.delete(chart);
    chartRefreshState.set(chart, { url: chartDataUrl(widgetData), hasData: (opt.dataset.source?.length ?? 0) > 1, failures: 0, retryAt: 0 });
  };
  if (chartEl) enableDragZoom(chart, chartEl, () => opt.xAxis?.type === 'time', controller.signal);
  render();
  (chartEl as any).applyThresholds = (thresholds: Record<string, number>) => applyThresholds(chart, thresholds, widgetData.unit ?? '');
  chartUpdaters.set(chartId, (next) => {
    widgetData = asLegacyFunnel(next);
    opt = next.opt;
    // A changed query replaces the drawn data (and any fetch still in flight for the old one);
    // an unchanged lazy widget keeps its drawing and refreshes quietly.
    const urlChanged = chartRefreshState.get(chart)?.url !== chartDataUrl(widgetData);
    if (opt.dataset.source || urlChanged) render(true);
    if (!opt.dataset.source) updateChartData(chart, opt, true, widgetData, controller.signal, urlChanged);
    attach();
  });

  // Opt-in per chart: the Lucid container declares data-exemplars-url next to the
  // chart it decorates (see Pages.Telemetry.metricDetailChart).
  const exemplarUrl = chartEl?.closest('[data-exemplars-url]')?.getAttribute('data-exemplars-url');
  const attach = () => exemplarUrl && attachExemplars(chart, exemplarUrl, controller.signal).catch(() => {});
  attach();

  // Use shared ResizeObserver instead of per-widget
  if (chartEl) sharedResizeObserver.observe(chartEl);

  liveStreamCheckbox?.addEventListener('change', () => {
    if (liveStreamCheckbox.checked) {
      intervalId = setInterval(() => updateChartData(chart, opt, true, widgetData, controller.signal, false), INITIAL_FETCH_INTERVAL);
    } else if (intervalId) {
      clearInterval(intervalId);
      intervalId = null;
    }
  }, { signal: controller.signal });

  // A chart refreshes its own data and nothing else. It used to also call
  // `logListTable.refetchLogs()`, which made every chart on the page order a full replacement of
  // the log list: two charts, two replacements per event, each one throwing away the reader's
  // rows and their scroll position. The list listens for these same events itself and knows
  // which ones deserve an incremental newer-cursor fetch rather than a replacement — that
  // decision belongs to it, not to whatever charts happen to be mounted beside it.
  ['submit', 'add-query'].forEach((event) => {
    const selector = event === 'submit' ? '#log_explorer_form' : '#filterElement';
    document.querySelector(selector)?.addEventListener(event, () => {
      updateChartData(chart, opt, true, widgetData, controller.signal);
    }, { signal: controller.signal });
  });

  if (chartEl) {
    // A chart without data loads once it is first on screen.
    if (!opt.dataset.source) offscreen.set(chartEl, () => updateChartData(chart, opt, true, widgetData, controller.signal));
    offscreenObserver.observe(chartEl);
  }
  window.addEventListener('update-query', (e: Event) => {
    const detail = (e as CustomEvent<{ ast?: string; source?: string }>).detail;
    if (detail?.ast) widgetData.queryAST = detail.ast;
    const background = detail?.source === 'auto-refresh';
    if (chartEl && offscreen.has(chartEl)) {
      if (background) return void offscreen.set(chartEl, offscreen.get(chartEl) ?? (() => updateChartData(chart, opt, true, widgetData, controller.signal, false)));
      offscreen.set(chartEl, null); // a user's change loads it now
    }
    updateChartData(chart, opt, true, widgetData, controller.signal, !background);
  }, { signal: controller.signal });

  // Register with shared theme observer instead of per-widget MutationObserver
  const onThemeChange: ThemeCallback = (_isDark, _cbStyles) => {
    invalidateLogLevelColors();
    const freshStyles = applyChartTheme(opt);
    opt.series?.forEach((s: any) => {
      if (s.backgroundStyle) s.backgroundStyle = { color: freshStyles.chartBg };
      if (widgetData.widgetType !== 'timeseries_stat') {
        const color = getSeriesColor(s.name || '');
        s.itemStyle = { ...s.itemStyle, color };
        if (s.type === 'line') s.lineStyle = { ...s.lineStyle, color };
      }
    });
    if (builtFromData) drawSized(chart, chartEl, updateChartConfiguration(widgetData, opt, opt.dataset.source), widgetData.unit, true);
    else drawSized(chart, chartEl, opt, widgetData.unit);
  };
  themeCallbacks.add(onThemeChange);

  chartDisposers.set(chartId, () => {
    if (intervalId) clearInterval(intervalId);
    controller.abort();
    if (chartEl) { offscreenObserver.unobserve(chartEl); offscreen.delete(chartEl); sharedResizeObserver.unobserve(chartEl); }
    themeCallbacks.delete(onThemeChange);
    if (!chart.isDisposed()) chart.dispose();
    if ((window as any)[`${chartType}Chart`] === chart) delete (window as any)[`${chartType}Chart`];
    chartDisposers.delete(chartId);
    chartUpdaters.delete(chartId);
    chartLayoutUpdaters.delete(chartId);
  });
};

/**
 * Number/duration formatting now lives in ./stat-value (pure + unit-tested);
 * re-export onto window for the inline chart formatters that reference them.
 */
window.formatNumber = formatNumber;
window.convertToNanoseconds = convertToNanoseconds;
window.formatDuration = formatDuration;
window.formatBytes = formatBytes;

// Recursively build the widget order from a grid container.
// It looks for direct children with the class "grid-stack-item" and
// expects their ids to end with "_widgetEl". If an item contains a nested grid
// (an element with class "nested-grid"), its order is built recursively.
function buildWidgetOrder(container: HTMLElement) {
  // Use :scope to select only direct children.
  const items = container.querySelectorAll(':scope > .grid-stack-item') as NodeListOf<HTMLElement & { gridstackNode: Record<string, any> }>;
  const order: Record<string, any> = {};

  // Batch read all layout properties first
  const itemsData: Array<{ el: HTMLElement; id: string; node: any; nestedGrid: HTMLElement | null }> = [];

  items.forEach((el) => {
    if (!el.id || !el.id.endsWith('_widgetEl')) return;
    // GridStack attaches gridstackNode when it adopts an element, which is a frame or two
    // after HTMX puts it in the DOM. Reading a position off a not-yet-adopted item threw,
    // and the throw aborted the whole walk — so the user's drag was silently never saved.
    // It has no position to report yet; the next save picks it up.
    if (!el.gridstackNode) return;
    const widgetId = el.id.slice(0, -'_widgetEl'.length);
    const nestedGrid = el.querySelector('.nested-grid') as HTMLElement | null;

    itemsData.push({
      el,
      id: widgetId,
      node: el.gridstackNode,
      nestedGrid,
    });
  });

  // Now process the collected data without further DOM reads
  itemsData.forEach(({ id, node, nestedGrid }) => {
    const reorderItem: any = {
      x: node.x,
      y: node.y,
      w: node.w,
      h: node.h,
    };

    if (nestedGrid) {
      const childOrder = buildWidgetOrder(nestedGrid);
      if (Object.keys(childOrder).length > 0) {
        reorderItem.children = childOrder;
      }
    }
    order[id] = reorderItem;
  });

  return order;
}

function getActiveGrid(): HTMLElement | null {
  return document.querySelector('.grid-stack:not(.hidden)') || document.querySelector('.grid-stack');
}

(window as any).buildWidgetOrder = buildWidgetOrder;
(window as any).getActiveGrid = getActiveGrid;

// Walks only the option's own JSON shape. `tooltip.appendTo` is a DOM element on dashboards, and
// htmx's `_htmx` expando points back at it: descending into it overflowed the stack.
export function bindFunctionsToObjects(rootObj: any, obj: any) {
  if (!obj || typeof obj !== 'object') return;

  Object.keys(obj).forEach((key) => {
    const value = obj[key];
    if (typeof value === 'function') {
      obj[key] = value.bind(rootObj);
    } else if (Array.isArray(value) || (value && Object.getPrototypeOf(value) === Object.prototype)) {
      bindFunctionsToObjects(rootObj, value);
    }
  });

  return obj;
}

// Create threshold markLines for ECharts (reads semantic colors from CSS tokens).
// `unit` is the widget's, so a threshold prints the way its axis does — "Alert: 1.8s"
// against an axis of seconds, not the raw 1800 the label used to carry.
const createThresholdMarkLines = (thresholds: Record<string, number>, unit = '', labelled = true) => {
  const styles = getChartStyles();
  const thresholdStyles: Record<string, { color: string; label: string }> = {
    alert: { color: styles.errorColor, label: 'Alert' },
    warning: { color: styles.warningColor, label: 'Warning' },
  };
  return Object.entries(thresholds)
    .filter(([_, value]) => !isNaN(value))
    .map(([type, value]) => {
      const color = thresholdStyles[type]?.color || styles.textColor;
      return {
        yAxis: value,
        name: type,
        label: {
          show: labelled,
          // Formatted here rather than left to echarts' `{c}`: that prints the raw number,
          // which read "Alert: 1800" under an axis labelled "1.8s".
          formatter: `${thresholdStyles[type]?.label || type}: ${formatStatValue(value, unit)}`,
          // Below the line rather than above it. The axis headroom around a threshold is 5%
          // of the range (see updateChartConfiguration) — less than a line of text — so the
          // topmost threshold's label was drawn half outside the grid and clipped.
          position: 'insideEndBottom',
          // Left unstyled, the label inherited echarts' mark defaults: white, stroked in the
          // mark colour, which over a dashed line of that same colour reads as doubled text.
          // Say the colour, kill the stroke, and sit it on a chip of the chart background so
          // it stays readable where the series crosses it.
          color,
          fontSize: 10,
          fontWeight: 600,
          textBorderWidth: 0,
          textShadowBlur: 0,
          // The raised-surface token, not the chart's translucent overlay: the label has to
          // stay readable where the series itself passes under it.
          backgroundColor: styles.tooltipBg,
          padding: [2, 4],
          borderRadius: 3,
        },
        lineStyle: { color, width: 2, type: 'dashed' },
      };
    });
};

// Apply thresholds to a chart
const applyThresholds = (chart: any, thresholds: Record<string, number>, unit = '') => {
  const option = chart?.getOption();
  if (!option?.series?.length) return;

  chart.setOption({
    series: option.series.map((s: any) => ({
      ...s,
      markLine: { silent: true, symbol: 'none', data: createThresholdMarkLines(thresholds, unit) },
    })),
  });
};

const chartConfigurations = new WeakMap<HTMLElement, { signature: string; element: HTMLElement | null }>();
function initializeChartWidgets() {
  const retireDisconnected = (el: HTMLElement | null) => {
    if (!el || el.isConnected) return false;
    discardChartInit(el);
    return true;
  };
  for (const el of pendingInits.keys()) retireDisconnected(el);
  for (let i = initQueue.length - 1; i >= 0; i--) {
    if (retireDisconnected(initQueue[i].el)) initQueue.splice(i, 1);
  }

  const queued = new Set(initQueue.map(item => item.el));
  const pageParams = new URLSearchParams(location.search);
  // Opening, resizing or closing log details leaves the widgets' data unchanged.
  for (const key of ['target_event', 'details_width', 'showTrace']) pageParams.delete(key);
  const params = pageParams.toString();
  // Unchanged hosts are dropped before anything reads layout: a page of hundreds of charts
  // otherwise re-measured every one of them on each of the dozens of events a swap fires.
  [...document.querySelectorAll<HTMLElement>('[data-chart-config]')].flatMap(host => {
    const signature = host.dataset.chartConfig! + params + JSON.stringify(getDashboardConstants(host));
    const cached = chartConfigurations.get(host);
    const el = cached?.element;
    const owned = el?.isConnected && host.contains(el) && (pendingInits.has(el) || queued.has(el) || chartDisposers.has(el.id));
    return cached?.signature === signature && owned ? [] : [{ host, signature }];
  }).sort((a, b) => b.host.clientHeight - a.host.clientHeight).forEach(({ host, signature }) => {
    const config = JSON.parse(host.dataset.chartConfig!);
    const configuration = { signature, element: $(config.chartId) };
    chartConfigurations.set(host, configuration);
    const opt = reviveFunctions(JSON.parse(config.echartOpt));
    const widgetData = { ...config, opt };
    if (!opt.dataset.source) prefetchChartData(widgetData);
    queueChartInit(() => {
      if (!host.isConnected || chartConfigurations.get(host) !== configuration) return;
      opt.tooltip.appendTo = host.closest('.dashboard-grid-wrapper') || 'body';
      bindFunctionsToObjects(opt, opt);
      chartWidget(widgetData);
    }, config.chartId);
  });
}
// One scan per burst: a single swap fires htmx:after:process once per processed element.
let scan: Promise<void> | undefined;
const scheduleChartWidgets = () => void (scan ??= Promise.resolve().then(() => { scan = undefined; initializeChartWidgets(); }));
initializeChartWidgets();
document.addEventListener('htmx:after:process', scheduleChartWidgets);
