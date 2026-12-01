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
