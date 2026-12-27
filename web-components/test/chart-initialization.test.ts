import { describe, expect, test, vi } from 'vitest';
import * as echarts from 'echarts';
import { chartLayoutForSize, drawSized, isNearChartViewport, nextQueued, registerChartDisposer } from '../src/widgets';

test('disposes a chart removed by an HTMX morph navigation', () => {
  const chart = document.createElement('div');
  chart.id = 'detached-chart';
  chart.dataset.chartWidget = '';
  document.body.append(chart);
  let disposals = 0;
  registerChartDisposer(chart.id, () => disposals++);

  chart.remove();
  document.dispatchEvent(new CustomEvent('htmx:after:swap'));

  expect(disposals).toBe(1);
});

describe('isNearChartViewport', () => {
  test('does not initialize charts beyond the small prefetch boundary', () => {
    expect(isNearChartViewport({ top: 1_250, bottom: 1_450 }, 1_000)).toBe(false);
  });

  test('keeps charts just below the viewport ready for scrolling', () => {
    expect(isNearChartViewport({ top: 1_149, bottom: 1_349 }, 1_000)).toBe(true);
  });

  // Scrolling past a page queued its charts' loads ahead of the ones now on screen.
  test('nextQueued_servesOnscreenChartsBeforeOlderOffscreenOnes', () => {
    const [above, below, onscreen] = [{}, {}, {}].map((el) => ({ el: el as Element }));
    const isOffscreen = (el: Element) => el !== onscreen.el;
    const queue = [above, below, onscreen, { el: null }];
    expect(nextQueued(queue, isOffscreen)).toBe(onscreen);
    expect(nextQueued([above, below], isOffscreen)).toBe(above); // nothing on screen: oldest first
    expect(nextQueued([], isOffscreen)).toBeUndefined();
  });
});

// The screenshot that prompted this: a 1000x170 "Requests by Endpoint" widget drew its 23:00 tick
// on top of a scrolling legend. Every entry must render, below the axis labels, never over them.
describe('legend layout', () => {
  const names = ['POST /api/cart', 'GET /api/recommendations', 'GET /api/data', 'GET /api/cart', 'POST /ofrep/v1/evaluate/flags/loadGeneratorTraffic',
    'POST /oteldemo.CartService/GetCart', 'GET /api/products', 'POST /api/checkout', 'Other (2)'];
  const draw = (legend: object, width: number, height: number) => {
    const options = {
      grid: { left: '0%', right: 16, top: 8, bottom: 36, containLabel: true },
      legend: { show: true, bottom: 2, itemWidth: 9, itemHeight: 9, itemGap: 9, padding: [3, 6, 3, 6], textStyle: { fontSize: 12 }, data: names, ...legend },
      xAxis: { type: 'time', axisLabel: { margin: 8 } }, yAxis: { type: 'value' },
      dataset: { source: [['t', ...names], ...[0, 1, 2].map((i) => [i * 60_000, ...names.map((_, j) => 10 * i + j)])] },
      series: names.map((name, i) => ({ name, type: 'bar', stack: 's', encode: { x: 0, y: i + 1 } })),
    };
    const layout = chartLayoutForSize(options, width, height);
    const chart = echarts.init(null, undefined, { renderer: 'svg', ssr: true, width, height });
    chart.setOption(layout);
    const rect = (type: string) => {
      const view = (chart as any).getViewOfComponentModel((chart as any).getModel().getComponent(type));
      const r = view.group.getBoundingRect().clone();
      r.applyTransform(view.group.getLocalTransform());
      return r;
    };
    const result = { layout, legend: rect('legend'), axis: rect('xAxis'), svg: chart.renderToSVGString() };
    chart.dispose();
    return result;
  };

  test.each([[1000, 170], [1000, 300], [420, 300]])('wraps below the axis labels at %ix%i', (width, height) => {
    const { layout, legend, axis, svg } = draw({}, width, height);
    expect(layout.legend.type).toBe('plain');
    expect(legend.y).toBeGreaterThanOrEqual(axis.y + axis.height);
    expect(legend.y + legend.height).toBeLessThanOrEqual(height);
    expect(svg).toContain('Other (2)');
  });

  test('right puts a name/total table beside the plot, and falls back to wrapping when too short', () => {
    const { layout, legend, axis, svg } = draw({ orient: 'vertical', bottom: undefined }, 1000, 300);
    expect(legend.x).toBeGreaterThanOrEqual(axis.x + axis.width);
    expect(layout.grid.right).toBeGreaterThan(200);
    expect(svg).toContain('>45<'); // POST /api/cart: 0 + 10 + 20 + ... summed over the three bins
    const short = draw({ orient: 'vertical', bottom: undefined }, 1000, 120);
    expect(short.layout.legend.orient).toBe('horizontal');
    expect(short.legend.y).toBeGreaterThanOrEqual(short.axis.y + short.axis.height);
  });
});

// Regression 2026-11-14: a resize redrew a chart whose data had not landed (the server shell's null
// source means "fetch me"), and echarts threw "Bind must be called on a function".
test('redrawing a chart before its data lands leaves it as it is', () => {
  const chart = echarts.init(null, undefined, { renderer: 'svg', ssr: true, width: 400, height: 200 });
  const shell = { xAxis: { type: 'time' }, yAxis: { type: 'value' }, dataset: { source: null }, series: [{ type: 'line', encode: { x: 0, y: 1 } }] };
  expect(() => drawSized(chart, null, shell)).not.toThrow();
  chart.dispose();
});

// Scrolling the metrics page spent 3.7s in forced layouts: every redraw rebuilt every chart's tooltip,
// and a tooltip appended to the body measures the page when built.
test('drawSized_buildsTheTooltipOnHoverAndKeepsItAcrossRedraws', () => {
  const el = document.createElement('div');
  document.body.append(el);
  Object.defineProperties(el, { clientWidth: { value: 400 }, clientHeight: { value: 200 } });
  const chart = echarts.init(el);
  const option = (extra: object) => ({ tooltip: { trigger: 'axis', appendTo: 'body' }, xAxis: { type: 'time' }, yAxis: { type: 'value' },
    dataset: { source: [['t', 'v'], [0, 1]] }, series: [{ type: 'line', encode: { x: 0, y: 1 } }], ...extra });
  const tooltips = () => [...document.body.children].filter((c: any) => c.domBelongToZr);
  drawSized(chart, el, option({ legend: { show: true } }), '', true);
  expect(tooltips()).toHaveLength(0); // built on first hover, not for every chart scrolled past
  el.dispatchEvent(new Event('pointerenter'));
  const tooltip = tooltips()[0];
  drawSized(chart, el, option({}), '', true);
  expect(tooltip?.isConnected).toBe(true);
  expect((chart.getOption() as any).legend ?? []).toHaveLength(0); // a dropped component still goes
  chart.dispose();
});

// Zooming RUM threw "reading 'getDataParams'": echarts re-showed the open tooltip for a series the new range had lost.
test('drawSized_closesAnOpenTooltipWhenASeriesGoes', async () => {
  const el = document.createElement('div');
  Object.defineProperties(el, { clientWidth: { value: 400 }, clientHeight: { value: 200 } });
  const chart = echarts.init(el);
  const actions = vi.spyOn(chart, 'dispatchAction');
  const draw = (count: number) => drawSized(chart, el, { tooltip: { trigger: 'axis' }, xAxis: { type: 'time' }, yAxis: { type: 'value' },
    dataset: { source: [['t', 'a', 'b'], [0, 1, 2]] }, series: Array.from({ length: count }, (_, i) => ({ type: 'bar', encode: { x: 0, y: i + 1 } })) }, '', true);
  const closed = () => actions.mock.calls.filter(([action]) => (action as any).type === 'hideTip').length;
  draw(2);
  draw(2);
  expect(closed()).toBe(0); // a live refresh keeps the tooltip being read
  draw(1);
  expect(closed()).toBe(1);
  chart.dispose();
});

// 80 series drew a 1,950px tooltip with its first rows above the screen and no way to scroll to them.
test('drawSized_scrollsATallTooltipAndLeavesShortOnesClickThrough', () => {
  const el = document.createElement('div');
  Object.defineProperties(el, { clientWidth: { value: 400 }, clientHeight: { value: 200 } });
  const chart = echarts.init(el);
  const draw = (count: number) => drawSized(chart, el, { tooltip: { trigger: 'axis' }, xAxis: { type: 'time' }, yAxis: { type: 'value' },
    dataset: { source: [['t', 'v'], [0, 1]] }, series: Array.from({ length: count }, () => ({ type: 'line', encode: { x: 0, y: 1 } })) }, '', true);
  const tooltip = () => { const { enterable, confine, extraCssText } = (chart.getOption() as any).tooltip[0]; return [enterable, confine, /overflow-y: auto/.test(extraCssText)]; };
  draw(80);
  el.dispatchEvent(new Event('pointerenter'));
  expect(tooltip()).toEqual([true, true, true]);
  draw(3); // the same chart, redrawn with fewer series
  expect(tooltip()).toEqual([false, false, false]);
  draw(80);
  expect(tooltip()).toEqual([true, true, true]);
  chart.dispose();
});

// Painting inside setOption makes the browser lay out the page mid-task (the canvas reads its font),
// once per chart; three charts refreshing together held one frame for 120ms.
test('drawSized_leavesPaintingToTheNextFrame', () => {
  const el = document.createElement('div');
  Object.defineProperties(el, { clientWidth: { value: 400 }, clientHeight: { value: 200 } });
  const chart = echarts.init(el);
  const flush = vi.spyOn(chart.getZr(), 'flush');
  const option = { xAxis: { type: 'time' }, yAxis: { type: 'value' }, dataset: { source: [['t', 'v'], [0, 1]] }, series: [{ type: 'line', encode: { x: 0, y: 1 } }] };
  drawSized(chart, el, option);
  drawSized(chart, el, option, '', true);
  expect(flush).not.toHaveBeenCalled();
  expect((chart.getOption() as any).series).toHaveLength(1); // readers still see the new data at once
  chart.dispose();
});
