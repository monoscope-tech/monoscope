import { afterEach, expect, test, vi } from 'vitest';

afterEach(() => {
  document.body.replaceChildren();
  document.dispatchEvent(new CustomEvent('htmx:after:settle'));
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

test('navigation releases visible queued and offscreen deferred charts before rendering; remount queues them again', async () => {
  const observers: { targets: Set<Element> }[] = [];
  vi.stubGlobal('IntersectionObserver', class {
    targets = new Set<Element>();
    constructor(_callback: IntersectionObserverCallback) { observers.push(this); }
    observe(el: Element) { this.targets.add(el); }
    unobserve(el: Element) { this.targets.delete(el); }
    disconnect() { this.targets.clear(); }
  });
  const frames: FrameRequestCallback[] = [];
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => frames.push(callback));
  const init = vi.fn();
  await import('../src/widgets');
  for (const stage of ['loading', 'queued', 'offscreen']) {
    const top = stage === 'offscreen' ? 10000 : 0;
    const host = document.createElement('div');
    const el = document.createElement('div');
    el.id = `queued-${stage}`;
    el.dataset.chartWidget = '';
    host.dataset.chartConfig = JSON.stringify({ chartId: el.id, chartType: 'line', widgetType: 'timeseries', echartOpt: JSON.stringify({ tooltip: {}, dataset: { source: [['timestamp', 'v'], [0, 1]] }, series: [] }) });
    host.append(el);
    vi.spyOn(el, 'getBoundingClientRect').mockReturnValue({ top, bottom: top + 100 } as DOMRect);
    document.body.append(host);
    document.dispatchEvent(new CustomEvent('htmx:after:process'));
    if (stage === 'loading') {
      await vi.waitFor(() => expect(document.querySelector('script[src*="echarts.min.js"]')).not.toBeNull());
      document.querySelector('script[src*="echarts.min.js"]')!.dispatchEvent(new Event('error'));
      await new Promise(resolve => setTimeout(resolve, 0));
      document.dispatchEvent(new CustomEvent('htmx:after:process'));
      await vi.waitFor(() => expect(document.querySelectorAll('script[src*="echarts.min.js"]')).toHaveLength(2));
    } else await vi.waitFor(() => expect(observers.some(observer => observer.targets.has(el))).toBe(true));
    host.remove();
    document.dispatchEvent(new CustomEvent('htmx:after:settle'));
    await Promise.resolve();
    if (stage === 'loading') {
      vi.stubGlobal('echarts', { init });
      [...document.querySelectorAll<HTMLScriptElement>('script[src*="echarts.min.js"]')].at(-1)!.dispatchEvent(new Event('load'));
      await vi.waitFor(() => expect(document.querySelector('script[src*="roma-echarts.js"]')).not.toBeNull());
      document.querySelector<HTMLScriptElement>('script[src*="roma-echarts.js"]')!.dispatchEvent(new Event('load'));
      await new Promise(resolve => setTimeout(resolve, 0));
    }
    expect.soft(observers.every(observer => !observer.targets.has(el))).toBe(true);
    frames.splice(0).forEach(callback => callback(0));
    expect(init).not.toHaveBeenCalled();
    document.body.append(host);
    document.dispatchEvent(new CustomEvent('htmx:after:process'));
    await vi.waitFor(() => expect(observers.some(observer => observer.targets.has(el))).toBe(true));
    host.remove();
    document.dispatchEvent(new CustomEvent('htmx:after:settle'));
    await Promise.resolve();
    frames.splice(0).forEach(callback => callback(0));
  }
});

// Demo Overview, 2026-12-26: a chart that threw while starting left the queue marked as running, and
// boosted navigation kept it so: every chart on every later page stayed blank until a reload.
test('a chart that throws while starting does not stop the ones after it', async () => {
  vi.stubGlobal('IntersectionObserver', class { observe() {} unobserve() {} disconnect() {} });
  const frames: FrameRequestCallback[] = [];
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => frames.push(callback));
  vi.spyOn(console, 'error').mockImplementation(() => {});
  const started: string[] = [];
  vi.stubGlobal('echarts', { getInstanceByDom: () => undefined, init: (el: HTMLElement) => { started.push(el.id); throw new Error('bad option'); } });
  await import('../src/widgets');
  const add = async (id: string) => {
    document.body.insertAdjacentHTML('beforeend', `<div class="host"><div id="${id}" data-chart-widget></div></div>`);
    (document.body.lastElementChild as HTMLElement).dataset.chartConfig = JSON.stringify({ chartId: id, chartType: 'line', widgetType: 'timeseries', echartOpt: JSON.stringify({ tooltip: {}, dataset: { source: [['timestamp', 'v']] }, series: [] }) });
    document.dispatchEvent(new CustomEvent('htmx:after:process'));
    await new Promise((done) => setTimeout(done, 0));
  };
  await add('bad');
  await add('next');
  while (frames.length) try { frames.shift()!(0); } catch { /* the browser reports it and carries on */ }
  await add('later-page');
  while (frames.length) try { frames.shift()!(0); } catch { /* as above */ }
  expect([...new Set(started)]).toEqual(['bad', 'next', 'later-page']);
});
