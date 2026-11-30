import type { StatAggregates } from './stat-value';

/** One cell of a chart dataset row: the bin timestamp, then one value per series. */
export type ChartCell = string | number | null;
export type ChartRow = ChartCell[];

/** The /chart_data response body. */
export type ChartDataResponse = {
  from?: number;
  to?: number;
  headers?: string[];
  dataset?: ChartRow[];
  data_text?: string[][];
  rows_per_min?: number;
  stats?: (Partial<StatAggregates> & { max_group_sum?: number }) | null;
  error?: string;
};

export type ChartPrefetch = { url: string; response: Promise<ChartDataResponse | null>; controller: AbortController; latest?: ChartDataResponse; partial?: (data: ChartDataResponse) => void };
export const chartDataPrefetch = new Map<string, ChartPrefetch>();

export const chartDisposers = new Map<string, () => void>();
const DISPOSABLE_CHARTS = '[data-chart-widget], [data-service-map], [id^="flame-graph-container-"], [id^="waterfall-container-"]';

const disposeChart = (chartId: string) => {
  chartDataPrefetch.get(chartId)?.controller.abort();
  chartDataPrefetch.delete(chartId);
  const dispose = chartDisposers.get(chartId);
  if (!dispose) return;
  chartDisposers.delete(chartId);
  dispose();
};

// Registers (and takes over) teardown for a chart container id. Any previously
// registered disposer for the id runs first, so re-rendering is idempotent.
export const registerChartDisposer = (chartId: string, dispose: () => void) => {
  chartDisposers.get(chartId)?.();
  chartDisposers.set(chartId, dispose);
};

const disposeChartsIn = (root: Element) => {
  const charts = root.matches(DISPOSABLE_CHARTS) ? [root] : [...root.querySelectorAll(DISPOSABLE_CHARTS)];
  charts.forEach((chart) => disposeChart((chart as HTMLElement).id));
};

// Use the actual swap tasks, including OOB targets. The compatibility shim sets
// detail.target to the source link, which need not contain the outgoing charts.
document.addEventListener('htmx:before:swap', (event) => {
  const e = event as CustomEvent<{
    tasks?: Array<{ target?: unknown; swapSpec?: { style?: string } }>;
    target?: unknown;
    ctx?: { target?: unknown };
  }>;
  const tasks = e.detail?.tasks ?? [{ target: e.detail?.ctx?.target ?? e.detail?.target ?? e.target }];
  for (const task of tasks) {
    if (['none', 'beforebegin', 'afterbegin', 'beforeend', 'afterend'].includes(task.swapSpec?.style ?? '')) continue;
    const target = typeof task.target === 'string' ? document.querySelector(task.target) : task.target;
    if (!(target instanceof Element)) continue;
    // A morph keeps the chart element (hx-morph-skip in the server markup); chartWidget then updates it in place.
    if (!/morph/i.test(task.swapSpec?.style ?? '')) disposeChartsIn(target);
  }
});

// Morph navigation can replace the target without exposing it in before:swap, and a morph
// keeps live charts whose element then leaves with the fragment. Sweep only registrations
// whose container is now gone; same-id replacements are taken over by chartWidget. Both
// events: an outerMorph settles without ever firing after:swap.
for (const event of ['htmx:after:swap', 'htmx:after:settle']) document.addEventListener(event, () => {
  [...new Set([...chartDisposers.keys(), ...chartDataPrefetch.keys()])].forEach((chartId) => {
    if (!document.getElementById(chartId)?.matches(DISPOSABLE_CHARTS)) disposeChart(chartId);
  });
});
