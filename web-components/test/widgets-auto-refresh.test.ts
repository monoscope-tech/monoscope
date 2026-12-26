import { afterEach, describe, expect, test, vi } from 'vitest';
import { chartWidget, prefetchChartData } from '../src/widgets';
import { graphic, color } from 'echarts';

const frame = () => new Promise<void>((resolve) => requestAnimationFrame(() => resolve()));
const chartData = { from: 0, to: 1, headers: ['timestamp'], dataset: [[0]], rows_per_min: 0, stats: { count: 1, max: 1, max_group_sum: 1 } };

const chart = () => ({
  group: '',
  setOption: vi.fn(),
  hideLoading: vi.fn(),
  showLoading: vi.fn(),
  dispatchAction: vi.fn(),
  isDisposed: () => false,
  dispose: vi.fn(),
  resize: vi.fn(),
  getModel: vi.fn(),
  getOption: vi.fn(() => ({ series: [] })),
  on: vi.fn(),
  off: vi.fn(),
});

const widget = (chartId: string) => ({
  chartType: 'bar',
  opt: { dataset: {}, series: [], legend: {}, yAxis: {} },
  chartId,
  query: '',
  sql: '',
  querySQL: '',
  theme: 'default',
  yAxisLabel: '',
  pid: 'p',
  summarizeBy: 'sum',
  summarizeByPrefix: '',
  widgetType: 'timeseries',
  queryAST: '',
});

describe('Log Explorer chart auto-refresh', () => {
  const originalFetch = globalThis.fetch;

  afterEach(() => {
    vi.restoreAllMocks();
    vi.useRealTimers();
    globalThis.fetch = originalFetch;
    delete (window as any).echarts;
    delete (window as any).logListTable;
    document.body.innerHTML = '';
    document.dispatchEvent(new CustomEvent('htmx:after:swap'));
    history.replaceState({}, '', '/');
  });

  test.each(['', 'metrics | summarize max(value) by bin_auto(timestamp)'])('pageFilter_preservesTheBaseAggregation: %s', async query => {
    (window as any).echarts = { getInstanceByDom: () => null, init: () => chart() };
    document.body.innerHTML = '<div id="filtered" data-chart-widget></div>';
    const filter = 'metric_name == "summarize x"';
    history.replaceState({}, '', '/?query=' + encodeURIComponent(filter));
    globalThis.fetch = vi.fn(async () => new Response(JSON.stringify(chartData), { headers: { 'Content-Type': 'application/json' } })) as any;
    chartWidget({ ...widget('filtered'), query });
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalledTimes(1));
    const sent = new URL(String(vi.mocked(fetch).mock.calls[0][0]), location.origin);
    // The server adds the default aggregation for the widget type (Widget.chartQuery).
    expect(sent.searchParams.get('query')).toBe([filter, query].filter(Boolean).join(' | '));
  });

  // The data response replaces the whole option but the tooltip, so layout and markers must be reapplied.
  test('release markers and compact spacing survive the data response', async () => {
    const instance = chart();
    (window as any).echarts = { getInstanceByDom: () => null, init: () => instance };
    document.body.innerHTML = '<div id="marker-series" data-chart-widget></div>';
    Object.defineProperties(document.getElementById('marker-series'), {
      clientWidth: { value: 1000 }, clientHeight: { value: 180 },
    });
    globalThis.fetch = vi.fn(async () => new Response(JSON.stringify({
      ...chartData, headers: ['timestamp', 'GET', 'POST'], dataset: [[0, 1, 2]],
    }), { headers: { 'Content-Type': 'application/json' } })) as any;
    const config = widget('marker-series');
    chartWidget({ ...config, opt: { ...config.opt, grid: { top: 8, bottom: 36 }, legend: { show: true, bottom: 2 }, xAxis: { axisLabel: { margin: 8 } } }, markers: [{ label: '1.0', at: '2026-09-25T10:00:00Z' }, { label: 'bad', at: 'nope' }] });
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(instance.hideLoading).toHaveBeenCalled());
    const [option, merge] = instance.setOption.mock.calls.at(-1)!;
    expect(merge.replaceMerge).toContain('series');
    const markers = option.series.filter((s: any) => s.id === '__markers');
    expect(markers).toHaveLength(1);
    expect(markers[0].markLine.data).toEqual([{ xAxis: Date.parse('2026-09-25T10:00:00Z'), name: '1.0' }]);
    expect(option.series[0].id).not.toBe('__markers');
    expect(option.grid.bottom).toBe(20); // one legend row; 8 drew the axis labels over it
    expect(option.xAxis.axisLabel.margin).toBe(4);
  });

  test.each([
    { thresholds: { alertThreshold: 5 }, lower: 0, upper: 5 },
    { thresholds: { warningThreshold: -5 }, lower: -5, upper: 1 },
    { thresholds: { alertThreshold: 0 }, lower: 0, upper: 1 },
  ])('keeps $thresholds visible outside the series range', async ({ thresholds, lower, upper }) => {
    const instance = chart();
    (window as any).echarts = { getInstanceByDom: () => null, init: () => instance };
    document.body.innerHTML = '<div id="threshold-series" data-chart-widget></div>';
    globalThis.fetch = vi.fn(async () => new Response(JSON.stringify({
      ...chartData, headers: ['timestamp', 'count'], dataset: [[0, 1]],
    }), { headers: { 'Content-Type': 'application/json' } })) as any;
    chartWidget({ ...widget('threshold-series'), ...thresholds });
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(instance.hideLoading).toHaveBeenCalled());
    const option = instance.setOption.mock.calls.at(-1)![0];
    const extent = { min: 0, max: 1 };
    expect(option.yAxis.max(extent)).toBeGreaterThan(upper);
    expect(option.yAxis.min(extent)).toBeLessThanOrEqual(lower);
    expect(option.series[0].markLine.data.map((line: any) => line.yAxis)).toEqual(Object.values(thresholds));
    // Under the line: the axis headroom around a threshold is 5% of the range, less than a
    // line of text, so a label above the topmost threshold is clipped by the grid.
    expect(option.series[0].markLine.data[0].label.position).toBe('insideEndBottom');
    expect(option.series[0].markLine.data[0].label.textBorderWidth).toBe(0);
    // An empty dataset makes ECharts pass ±Infinity extents; bounds must stay finite
    // or the axis (and everything drawn against it) breaks.
    const empty = { min: Infinity, max: -Infinity };
    expect(Number.isFinite(option.yAxis.min(empty))).toBe(true);
    expect(Number.isFinite(option.yAxis.max(empty))).toBe(true);
  });

  // Query Latency Percentiles headlined a sum of p99s and "88.3M/min"; zero error rows read as "—".
  test.each([
    { answer: 40, busy: false },
    { answer: 500, busy: true },
  ])('a drawn chart asked again shows it is busy only when the answer is slow ($answer ms)', async ({ answer, busy }) => {
    const instance = chart();
    (window as any).echarts = { getInstanceByDom: () => null, init: () => instance, graphic, color };
    document.body.innerHTML = '<span id="askSubtitle"></span><i id="ask_loader" class="hidden"></i><div id="ask" data-chart-widget></div>';
    let wait = 0;
    globalThis.fetch = vi.fn(async () => {
      await new Promise((r) => setTimeout(r, wait));
      return new Response(JSON.stringify({ ...chartData, rows_per_min: 7 }), { headers: { 'Content-Type': 'application/json' } });
    }) as any;
    chartWidget(widget('ask'));
    (globalThis as any).triggerIntersection();
    const subtitle = document.getElementById('askSubtitle')!, loader = document.getElementById('ask_loader')!;
    await vi.waitFor(() => expect(subtitle.textContent).toBe('7/min'));
    await frame();
    wait = answer;
    const seen = new Set<string>();
    const note = () => seen.add(`${subtitle.textContent} ${loader.classList.contains('hidden')}`);
    const observer = new MutationObserver(note);
    observer.observe(document.body, { subtree: true, childList: true, characterData: true, attributes: true });
    window.dispatchEvent(new CustomEvent('update-query'));
    await new Promise((r) => setTimeout(r, answer + 150));
    note();
    observer.disconnect();
    expect(globalThis.fetch).toHaveBeenCalledTimes(2);
    expect([...seen].some((state) => state !== '7/min true')).toBe(busy);
    expect(`${subtitle.textContent} ${loader.classList.contains('hidden')}`).toBe('7/min true');
  });

  test.each([
    { extra: { unit: 'ns', summarizeBy: 'max' }, dataset: [[0, 5]], subtitle: '' },
    { extra: { unit: 'errors', seriesIntent: 'error' }, dataset: [], value: '0 errors' },
  ])('$extra: no rate on a non-additive series; no error rows reads as zero', async ({ extra, dataset, subtitle, value }) => {
    const instance = chart();
    (window as any).echarts = { getInstanceByDom: () => null, init: () => instance, graphic, color };
    document.body.innerHTML = '<span id="kindSubtitle">stale</span><span id="kindValue"></span><div id="kind" data-chart-widget></div>';
    globalThis.fetch = vi.fn(async () => new Response(JSON.stringify({
      ...chartData, headers: ['timestamp', 'value'], dataset, rows_per_min: 42, stats: dataset.length ? chartData.stats : { count: 0 },
    }), { headers: { 'Content-Type': 'application/json' } })) as any;
    chartWidget({ ...widget('kind'), ...extra });
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(instance.hideLoading).toHaveBeenCalled());
    if (subtitle !== undefined) expect(document.getElementById('kindSubtitle')!.textContent).toBe(subtitle);
    if (value !== undefined) await vi.waitFor(() => expect(document.getElementById('kindValue')!.textContent).toBe(value));
  });

  // Error Rate's sparkline sat flat at 0.02% under dashed 2% and 5% lines stretched across it.
  test('a sparkline keeps its own scale and shows a threshold only once the data nears it', async () => {
    const instance = chart();
    (window as any).echarts = { getInstanceByDom: () => null, init: () => instance, graphic, color };
    document.body.innerHTML = '<div id="threshold-spark" data-chart-widget></div>';
    globalThis.fetch = vi.fn(async () => new Response(JSON.stringify({
      ...chartData, headers: ['timestamp', 'value'], dataset: [[0, 0.02]], stats: { count: 1, max: 0.02, max_group_sum: 0.02 },
    }), { headers: { 'Content-Type': 'application/json' } })) as any;
    chartWidget({ ...widget('threshold-spark'), widgetType: 'timeseries_stat', chartType: 'line', alertThreshold: 5 });
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(instance.hideLoading).toHaveBeenCalled());
    const option = instance.setOption.mock.calls.at(-1)![0];
    expect(option.yAxis.max).toBe(0.02);
    expect(option.series[0].markLine.data.map((line: any) => line.yAxis)).toEqual([5]);
  });

  // The label used to print echarts' raw `{c}`, so a millisecond widget read "Alert: 1800"
  // under an axis labelled "1.8s". It formats through the same helper the axis does.
  test('a threshold label reads in the widget’s unit, like its axis', async () => {
    const instance = chart();
    (window as any).echarts = { getInstanceByDom: () => null, init: () => instance };
    document.body.innerHTML = '<div id="ms-thresholds" data-chart-widget></div>';
    globalThis.fetch = vi.fn(async () => new Response(JSON.stringify({
      ...chartData, headers: ['timestamp', 'p75'], dataset: [[0, 1]],
    }), { headers: { 'Content-Type': 'application/json' } })) as any;
    chartWidget({ ...widget('ms-thresholds'), unit: 'ms', alertThreshold: 1800, warningThreshold: 800 });
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(instance.hideLoading).toHaveBeenCalled());

    const labels = instance.setOption.mock.calls.at(-1)![0].series[0].markLine.data.map((line: any) => line.label.formatter);
    expect(labels).toEqual(['Alert: 1.8s', 'Warning: 800.0ms']);
  });

  test('holds fetch slots until streaming bodies finish', async () => {
    const bodies: ReadableStreamDefaultController<Uint8Array>[] = [];
    document.body.innerHTML = Array.from({ length: 5 }, (_, i) => `<div id="prefetch-${i}" data-chart-widget></div>`).join('');
    globalThis.fetch = vi.fn(async () => new Response(new ReadableStream<Uint8Array>({ start(body) { bodies.push(body); } }),
      { headers: { 'Content-Type': 'application/x-ndjson' } })) as any;
    for (let i = 0; i < 5; i++) prefetchChartData(widget(`prefetch-${i}`));
    await vi.waitFor(() => expect(bodies).toHaveLength(4));
    await frame();
    expect(globalThis.fetch).toHaveBeenCalledTimes(4);
    const complete = new TextEncoder().encode(JSON.stringify({ type: 'complete', data: chartData }) + '\n');
    bodies[0].enqueue(complete);
    await vi.waitFor(() => expect(bodies).toHaveLength(5));
    for (const body of bodies.slice(1)) body.enqueue(complete);
  });

  test('shows a lone line observation through null gaps until the same series fills', async () => {
    const instance = chart();
    (window as any).echarts = { getInstanceByDom: () => null, init: () => instance, graphic, color };
    document.body.innerHTML = '<div id="sparse-lines" data-chart-widget></div>';
    let body!: ReadableStreamDefaultController<Uint8Array>;
    globalThis.fetch = vi.fn(async () => new Response(new ReadableStream<Uint8Array>({ start(controller) { body = controller; } }),
      { headers: { 'Content-Type': 'application/x-ndjson' } })) as any;
    chartWidget({ ...widget('sparse-lines'), chartType: 'line' });
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalledTimes(1));
    const data = { ...chartData, headers: ['timestamp', 'dense', 'lone', 'empty'], dataset: [[0, 1, null, null], [1, 2, 0, null], [2, 3, null, null]] };
    body.enqueue(new TextEncoder().encode(JSON.stringify({ type: 'partial', data }) + '\n'));
    await vi.waitFor(() => expect(instance.setOption.mock.calls.at(-1)![0].series.map((series: any) => series.showSymbol)).toEqual([false, true, false]));
    body.enqueue(new TextEncoder().encode(JSON.stringify({ type: 'complete', data: { ...data, dataset: [...data.dataset, [3, 4, 5, null]] } }) + '\n'));
    await vi.waitFor(() => expect(instance.setOption.mock.calls.at(-1)![0].series.map((series: any) => series.showSymbol)).toEqual([false, false, false]));
  });

  test('renders partial points before completion and finalizes statistics afterward', async () => {
    const instance = chart();
    (window as any).echarts = { getInstanceByDom: () => null, init: () => instance };
    document.body.innerHTML = '<div id="volume" data-chart-widget></div><div id="volumeValue"></div>';
    let body!: ReadableStreamDefaultController<Uint8Array>;
    globalThis.fetch = vi.fn(async () => new Response(new ReadableStream<Uint8Array>({ start(controller) { body = controller; } }),
      { headers: { 'Content-Type': 'application/x-ndjson' } })) as any;
    chartWidget(widget('volume'));
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalledTimes(1));
    const send = (type: string, data = chartData) => body.enqueue(new TextEncoder().encode(JSON.stringify({ type, data }) + '\n'));
    send('partial', { ...chartData, dataset: [] });
    await vi.waitFor(() => expect(document.getElementById('volume')!.getAttribute('data-chart-partial')).toBe('true'));
    expect(instance.showLoading).not.toHaveBeenCalled();
    window.dispatchEvent(new CustomEvent('update-query', { detail: { source: 'auto-refresh' } }));
    await frame();
    expect(globalThis.fetch).toHaveBeenCalledTimes(1);
    send('partial');
    await vi.waitFor(() => expect(document.getElementById('volume')!.getAttribute('data-chart-partial')).toBe('true'));
    expect(instance.setOption).toHaveBeenCalled();
    expect(document.getElementById('volume')!.getAttribute('aria-busy')).toBe('true');
    send('complete');
    await vi.waitFor(() => expect(document.getElementById('volume')!.getAttribute('aria-busy')).toBe('false'));
    expect(document.getElementById('volume')!.hasAttribute('data-chart-partial')).toBe(false);
  });

  test.each(['bar', 'line'])('uses current %s bounds for partials and clears stale status through failure and retry', async (chartType) => {
    const instance = chart();
    // Capture options at each render: the widget mutates its option object later.
    const rendered: any[] = [];
    instance.setOption.mockImplementation(option => rendered.push({
      max: option.yAxis?.max, source: JSON.parse(JSON.stringify(option.dataset.source ?? [])),
      xAxis: { ...option.xAxis }, series: option.series.map((s: any) => ({ name: s.name, encode: s.encode })),
    }));
    (window as any).echarts = { graphic, color, getInstanceByDom: () => null, init: () => instance };
    document.body.innerHTML = '<div id="volume" data-chart-widget></div><div id="volumeValue"></div><div id="volumeSubtitle"></div>' +
      '<div id="volume_error" class="hidden"><span id="volume_errorMsg"></span><button id="volume_retry">Retry</button></div>';
    vi.spyOn(console, 'error').mockImplementation(() => {});
    const bodies: ReadableStreamDefaultController<Uint8Array>[] = [];
    globalThis.fetch = vi.fn(async () => new Response(new ReadableStream<Uint8Array>({ start(c) { bodies.push(c); } }),
      { headers: { 'Content-Type': 'application/x-ndjson' } })) as any;
    chartWidget({ ...widget('volume'), chartType });
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(bodies).toHaveLength(1));
    const send = (type: string, data: any) => bodies.at(-1)!.enqueue(new TextEncoder().encode(JSON.stringify({ type, data }) + '\n'));
    send('complete', { ...chartData, stats: { ...chartData.stats, max: 10600, max_group_sum: 10600 } });
    await vi.waitFor(() => expect(document.getElementById('volume')!.getAttribute('aria-busy')).toBe('false'));
    window.dispatchEvent(new CustomEvent('update-query'));
    await vi.waitFor(() => expect(bodies).toHaveLength(2));
    const data = { ...chartData, from: 0, to: 2592000000, rows_per_min: 2400,
      headers: ['timestamp', 'ERROR', 'UNSET'], dataset: [[0, 200000, 1000000]],
      stats: { count: 2, sum: 1200000, max: 1000000, max_group_sum: 1200000 } };
    send('partial', data);
    await vi.waitFor(() => expect(rendered.at(-1).max).toBe(chartType === 'bar' ? 1200000 : 1000000));
    await vi.waitFor(() => expect(document.getElementById('volumeSubtitle')!.textContent).toBe('Loading partial results…'));
    expect(document.getElementById('volume')!.getAttribute('aria-busy')).toBe('true');
    // EOF must leave visible evidence explicitly incomplete, never success.
    bodies.at(-1)!.close();
    await vi.waitFor(() => expect(document.getElementById('volume_errorMsg')!.textContent).toContain('Incomplete results'));
    expect(document.getElementById('volume')!.getAttribute('aria-busy')).toBe('false');
    expect(document.getElementById('volumeSubtitle')!.textContent).toBe('Incomplete results');
    document.getElementById('volume_retry')!.click();
    await vi.waitFor(() => expect(bodies).toHaveLength(3));
    expect(document.getElementById('volume_error')!.classList.contains('hidden')).toBe(true);
    send('partial', { ...data, stats: undefined });
    await vi.waitFor(() => expect(rendered.at(-1).max).toBeUndefined());
    send('partial', data);
    await vi.waitFor(() => expect(rendered.at(-1).max).toBe(chartType === 'bar' ? 1200000 : 1000000));
    const partial = rendered.at(-1);
    send('complete', data);
    await vi.waitFor(() => expect(document.getElementById('volume')!.getAttribute('aria-busy')).toBe('false'));
    expect(rendered.at(-1)).toEqual(partial);
    expect(document.getElementById('volumeSubtitle')!.textContent).toContain('/min');
    expect(document.getElementById('volume')!.hasAttribute('data-chart-partial')).toBe(false);
  });

  test('counts failures per widget and does not hide a failure for a changed query', async () => {
    const instances = new Map<string, ReturnType<typeof chart>>();
    (window as any).echarts = { getInstanceByDom: () => null, init: (el: HTMLElement) => {
      const instance = chart(); instances.set(el.id, instance); return instance;
    } };
    document.body.innerHTML = ['volume', 'latency'].map(id =>
      `<div id="${id}" data-chart-widget></div><div id="${id}_error" class="hidden"><span id="${id}_errorMsg"></span></div>`).join('');
    globalThis.fetch = vi.fn(async (url: string) => ({ ok: true, json: async () =>
      new URL(url, location.origin).searchParams.get('pid') === 'volume' ? { error: 'query failed' } : chartData
    })) as any;
    for (const id of ['volume', 'latency']) {
      const config = widget(id);
      (config.opt.dataset as any).source = [['timestamp', 'count'], [0, 1]];
      chartWidget({ ...config, pid: id });
    }
    const tick = async (n: number) => {
      vi.setSystemTime(Date.now() + 600_000); // past any backoff: this test is about the banner threshold
      window.dispatchEvent(new CustomEvent('update-query', { detail: { source: 'auto-refresh' } }));
      await vi.waitFor(() => {
        for (const instance of instances.values()) expect(instance.hideLoading).toHaveBeenCalledTimes(n);
      });
    };
    await tick(1);
    await tick(2);
    expect(document.getElementById('volume_error')!.classList.contains('hidden')).toBe(true);
    await tick(3);
    expect(document.getElementById('volume_errorMsg')!.textContent).toContain('last successful data');
    // Data is still on screen: a warning (a corner chip on stat tiles), not the failure banner.
    expect(document.getElementById('volume_error')!.hasAttribute('data-stale')).toBe(true);
    expect(document.getElementById('latency_error')!.classList.contains('hidden')).toBe(true);
    history.replaceState({}, '', '/?query=level%20%3D%3D');
    await tick(4);
    expect(document.getElementById('volume_errorMsg')!.textContent).toBe('query failed');
  });

  test.each(['network', 'query'])('%s failures keep data quiet until the third consecutive background failure', async (failure) => {
    const instance = chart();
    (window as any).echarts = { getInstanceByDom: () => null, init: () => instance };
    document.body.innerHTML = '<div id="volume" data-chart-widget></div><div id="volumeValue"></div><div id="volume_bordered"></div>' +
      '<div id="volume_error" class="hidden"><span id="volume_errorMsg"></span><button id="volume_retry">Retry</button></div>';
    vi.spyOn(console, 'error').mockImplementation(() => {});
    let fail = false;
    globalThis.fetch = vi.fn(async () => {
      if (fail && failure === 'network') throw new Error('offline');
      return { ok: true, json: async () => fail ? { error: 'Query execution failed' } : chartData };
    }) as any;
    chartWidget(widget('volume'));
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(instance.hideLoading).toHaveBeenCalledTimes(1));
    const value = document.getElementById('volumeValue')!.textContent;
    const banner = document.getElementById('volume_error')!;
    const failed = () => document.getElementById('volume_bordered')!.dataset.widgetState === 'error';
    let completed = 1;
    const refresh = async (background = true) => {
      vi.setSystemTime(Date.now() + 600_000);
      window.dispatchEvent(new CustomEvent('update-query', { detail: { source: background ? 'auto-refresh' : 'user' } }));
      completed++;
      await vi.waitFor(() => expect(instance.hideLoading).toHaveBeenCalledTimes(completed));
    };
    fail = true;
    await refresh();
    await refresh();
    expect(failed()).toBe(false);
    expect(document.getElementById('volumeValue')!.textContent).toBe(value);
    fail = false;
    await refresh(); // recovery resets the count
    fail = true;
    await refresh();
    await refresh();
    expect(failed()).toBe(false);
    await refresh();
    expect(failed()).toBe(true);
    expect(document.getElementById('volume_errorMsg')!.textContent).toContain('last successful data');
    // Data is still on screen: a warning (a corner chip on stat tiles), not the failure banner.
    expect(banner.hasAttribute('data-stale')).toBe(true);
    expect(document.getElementById('volumeValue')!.textContent).toBe(value);
    fail = false;
    await refresh();
    expect(failed()).toBe(false);
    fail = true;
    await refresh(false); // an explicit request reports failure immediately
    expect(failed()).toBe(true);
  });

  // The metrics explorer froze on scroll: every 15s tick refetched all ~100 mounted charts through the
  // 4-slot fetch queue, so a card scrolled into view waited behind refreshes of cards nobody could see.
  test('autoRefresh_skipsOffscreenCharts_refreshesThemOnReturn', async () => {
    (window as any).echarts = { getInstanceByDom: () => null, init: () => chart() };
    document.body.innerHTML = '<div id="seen" data-chart-widget></div><div id="away" data-chart-widget></div>';
    globalThis.fetch = vi.fn(async (url: string) => ({ ok: true, json: async () => ({ ...chartData, pid: new URL(url, location.origin).searchParams.get('pid') }) })) as any;
    for (const id of ['seen', 'away']) {
      const config = widget(id);
      (config.opt.dataset as any).source = [['timestamp', 'count'], [0, 1]];
      chartWidget({ ...config, pid: id });
    }
    const away = document.getElementById('away')!;
    const fetched = () => vi.mocked(fetch).mock.calls.map(([url]) => new URL(String(url), location.origin).searchParams.get('pid'));
    (globalThis as any).triggerIntersection(away, false);
    window.dispatchEvent(new CustomEvent('update-query', { detail: { source: 'auto-refresh' } }));
    await vi.waitFor(() => expect(fetched()).toEqual(['seen']));
    window.dispatchEvent(new CustomEvent('update-query', { detail: { source: 'auto-refresh' } }));
    await frame();
    (globalThis as any).triggerIntersection(away, true);
    await vi.waitFor(() => expect(fetched().filter(pid => pid === 'away')).toHaveLength(1)); // two missed ticks, one refresh
    window.dispatchEvent(new CustomEvent('update-query', { detail: { source: 'user' } }));
    await vi.waitFor(() => expect(fetched().filter(pid => pid === 'away')).toHaveLength(2));
    (globalThis as any).triggerIntersection(away, false);
    window.dispatchEvent(new CustomEvent('update-query', { detail: { source: 'user' } }));
    await vi.waitFor(() => expect(fetched().filter(pid => pid === 'away')).toHaveLength(3)); // a user's change reaches every chart
  });

  // An issue chart whose query hits TimeFusion's 90s timeout was re-issued on every 15s tick.
  test('backs off a failing chart per tick, doubling to a 10 minute cap, until a user action or success resets it', async () => {
    vi.useFakeTimers();
    const instance = chart();
    (window as any).echarts = { getInstanceByDom: () => null, init: () => instance };
    document.body.innerHTML = '<div id="volume" data-chart-widget></div><div id="volume_error" class="hidden"><span id="volume_errorMsg"></span></div>';
    vi.spyOn(console, 'error').mockImplementation(() => {});
    let fail = false;
    globalThis.fetch = vi.fn(async () => ({ ok: true, json: async () => fail ? { error: 'Query execution failed' } : chartData })) as any;
    chartWidget(widget('volume'));
    (globalThis as any).triggerIntersection();
    const flush = () => vi.advanceTimersByTimeAsync(0);
    const tick = async (source = 'auto-refresh') => {
      window.dispatchEvent(new CustomEvent('update-query', { detail: { source } }));
      await flush();
    };
    await flush();
    expect(globalThis.fetch).toHaveBeenCalledTimes(1);
    fail = true;
    let fetches = 1;
    for (const wait of [15, 30, 60, 120, 240, 480, 600, 600]) {
      await tick();
      expect(globalThis.fetch).toHaveBeenCalledTimes(++fetches);
      await vi.advanceTimersByTimeAsync(wait * 1000 - 1);
      await tick();
      expect(globalThis.fetch).toHaveBeenCalledTimes(fetches);
      await vi.advanceTimersByTimeAsync(1);
    }
    await tick('user');
    expect(globalThis.fetch).toHaveBeenCalledTimes(++fetches);
    await tick();
    expect(globalThis.fetch).toHaveBeenCalledTimes(fetches);
    fail = false;
    await tick('user');
    await tick();
    expect(globalThis.fetch).toHaveBeenCalledTimes(fetches += 2);
    fail = true;
    await tick();
    await vi.advanceTimersByTimeAsync(15_000);
    await tick();
    expect(globalThis.fetch).toHaveBeenCalledTimes(fetches += 2);
  });

  test('refreshes each chart once without flashing or refetching the list', async () => {
    const charts = new Map<string, ReturnType<typeof chart>>();
    (window as any).echarts = {
      getInstanceByDom: () => null,
      init: (el: HTMLElement) => {
        const instance = chart();
        charts.set(el.id, instance);
        return instance;
      },
    };
    document.body.innerHTML = ['volume', 'latency']
      .map((id) => `<div id="${id}" data-chart-widget></div><div id="${id}_loader" class="hidden"></div><div id="${id}_bordered"></div>`)
      .join('');

    const responses: Array<(data: typeof chartData) => void> = [];
    // `ok` is not optional dressing: a real Response always carries it, and updateChartData
    // now refuses to parse a non-2xx body, so a mock without it fails every fetch.
    globalThis.fetch = vi.fn(async () => ({ ok: true, status: 200, json: () => new Promise<typeof chartData>((resolve) => responses.push(resolve)) })) as any;
    chartWidget(widget('volume'));
    chartWidget(widget('latency'));
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(responses).toHaveLength(2));
    responses.splice(0).forEach((resolve) => resolve(chartData));
    await frame();
    await frame();

    const refetchList = vi.fn();
    (window as any).logListTable = { refetchLogs: refetchList };
    window.dispatchEvent(new CustomEvent('update-query', { detail: { source: 'auto-refresh' } }));
    await vi.waitFor(() => expect(responses).toHaveLength(2));
    await frame();

    expect(globalThis.fetch).toHaveBeenCalledTimes(4);
    expect(refetchList).not.toHaveBeenCalled();
    expect(document.querySelector('#volume_loader')?.classList.contains('hidden')).toBe(true);
    expect(document.querySelector('#latency_loader')?.classList.contains('hidden')).toBe(true);
    expect(charts.get('volume')?.setOption).toHaveBeenCalled();
    expect(charts.get('latency')?.setOption).toHaveBeenCalled();

    responses.splice(0).forEach((resolve) => resolve(chartData));
    await frame();
  });

  // RUM's Web Vitals trends are computed server-side and embedded, so they carry no project
  // and no query. Refetching one asked /chart_data for a default count(*) against `pid=null`,
  // which answers 401 — and a 401 on a chart fetch reloads the page, so every live tick tore
  // the whole page down to its skeletons instead of updating data in place.
  test('a widget with no project of its own never fetches, on load or on a live tick', async () => {
    (window as any).echarts = { getInstanceByDom: () => null, init: () => chart() };
    document.body.innerHTML = '<div id="embedded" data-chart-widget></div><div id="embedded_bordered"></div>';
    globalThis.fetch = vi.fn(async () => ({ ok: true, status: 200, json: async () => chartData })) as any;

    chartWidget({ ...widget('embedded'), pid: null, opt: { dataset: { source: [['timestamp', 'P75'], [0, 1]] }, series: [], legend: {}, yAxis: {} } });
    (globalThis as any).triggerIntersection();
    window.dispatchEvent(new CustomEvent('update-query', { detail: { source: 'auto-refresh' } }));
    await frame();
    await frame();

    expect(globalThis.fetch).not.toHaveBeenCalled();
  });

  test('shows the loader when the time picker refreshes a chart', async () => {
    (window as any).echarts = { getInstanceByDom: () => null, init: () => chart() };
    document.body.innerHTML = '<div id="volume" data-chart-widget></div><div id="volume_loader" class="hidden"></div><div id="volume_bordered"></div>';

    const responses: Array<(data: typeof chartData) => void> = [];
    globalThis.fetch = vi.fn(async () => ({ ok: true, status: 200, json: () => new Promise<typeof chartData>((resolve) => responses.push(resolve)) })) as any;
    chartWidget(widget('volume'));
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(responses).toHaveLength(1));
    responses.splice(0).forEach((resolve) => resolve(chartData));
    await frame();
    await frame();

    // TimePicker.hs emits an unadorned update-query event after its form submits.
    window.dispatchEvent(new CustomEvent('update-query'));
    await vi.waitFor(() => expect(responses).toHaveLength(1));
    await vi.waitFor(() => expect(document.querySelector('#volume_loader')?.classList.contains('hidden')).toBe(false));

    responses.splice(0).forEach((resolve) => resolve(chartData));
    await frame();
    expect(document.querySelector('#volume_loader')?.classList.contains('hidden')).toBe(true);
  });

  // Regression guard for the critical "SyntaxError: Failed to fetch new data: The string did
  // not match the expected pattern." — Safari's wording for JSON.parse on a non-JSON body.
  // updateChartData parsed every response regardless of status, so an HTML error page (or a
  // 404 from a route that moved in a deploy) surfaced as an opaque parse failure with no
  // status on it, and that is what reached the issue list.
  test('a non-2xx widget response is reported with its status, not as a parse error', async () => {
    (window as any).echarts = { getInstanceByDom: () => null, init: () => chart() };
    document.body.innerHTML =
      '<div id="volume" data-chart-widget></div><div id="volume_loader" class="hidden"></div>' +
      '<div id="volume_bordered"></div><div id="volume_error" class="hidden"><div id="volume_errorMsg"></div><button id="volume_retry" hidden>Retry</button></div>';

    const logged: string[] = [];
    // Warned, not console.error'd: the chart banner shows it and the server records its own 502.
    const errors = vi.spyOn(console, 'error').mockImplementation(() => {});
    const spy = vi.spyOn(console, 'warn').mockImplementation((...args: unknown[]) => {
      logged.push(args.map(String).join(' '));
    });
    // A gateway returning HTML: `ok` is false and json() rejects exactly the way Safari's does.
    globalThis.fetch = vi.fn(async () => ({
      ok: false,
      status: 502,
      statusText: 'Bad Gateway',
      json: () => Promise.reject(new SyntaxError('The string did not match the expected pattern.')),
    })) as any;

    chartWidget(widget('volume'));
    (globalThis as any).triggerIntersection();
    await vi.waitFor(() => expect(logged.length).toBeGreaterThan(0));
    expect(errors).not.toHaveBeenCalled();
    spy.mockRestore();
    errors.mockRestore();

    const retry = document.getElementById('volume_retry') as HTMLButtonElement;
    expect(retry.hidden).toBe(false);
    expect(document.getElementById('volume_bordered')?.dataset.widgetState).toBe('error');
    const refetchList = vi.fn();
    (window as any).logListTable = { refetchLogs: refetchList };
    const response = Promise.withResolvers<typeof chartData>();
    globalThis.fetch = vi.fn(async () => ({ ok: true, json: () => response.promise })) as any;
    retry.click();
    retry.click();
    expect(retry.disabled).toBe(true);
    await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalledTimes(1));
    response.resolve(chartData);
    await vi.waitFor(() => expect(retry.disabled).toBe(false));
    expect(document.getElementById('volume_error')?.classList.contains('hidden')).toBe(true);
    expect(refetchList).not.toHaveBeenCalled();

    const all = logged.join(' ');
    expect(all).toContain('502');
    expect(all).not.toContain('did not match the expected pattern');
  });
});
