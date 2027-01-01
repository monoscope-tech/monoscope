import { afterEach, expect, test, vi } from 'vitest';
import '../src/charts';

afterEach(() => {
  vi.useRealTimers();
  vi.restoreAllMocks();
  document.body.replaceChildren();
});

test('ranks trace time without counting parallel or nested spans twice and focuses a contributor', () => {
  const span = (id: string, start: number, duration: number, children = '', synthetic = false) => `
    <div class="span-filterble" data-collapsed="false">
      <div id="trigger-span-${id}" class="waterfall-row" ${synthetic ? '' : 'role="button" tabindex="0"'}>
        <button class="waterfall-toggle" aria-expanded="true"></button>
        <div id="waterfall-bar-${id}" data-start="${BigInt('1798761600000000000') + BigInt(start)}" data-duration="${duration}" data-span-name="${id}" data-service="checkout"></div>
      </div><div class="waterfall-children">${children}</div>
    </div>`;
  document.body.innerHTML = `<section id="trace_span_container"><div class="a-tab-content">
    <div id="waterfall-container-timing"><div id="waterfall-rows-timing">${span('root', 0, 100_000_000,
      span('database', 10_000_000, 50_000_000, span('query', 20_000_000, 30_000_000)) +
      span('parallel', 30_000_000, 60_000_000))}${span('missing', 100_000_000, 10_000_000, '', true)}</div></div>
  </div></section>`;
  const root = document.getElementById('trigger-span-root')!;
  const query = document.getElementById('trigger-span-query')!;
  const selected = vi.fn();
  query.scrollIntoView = vi.fn();
  query.addEventListener('click', selected);
  const wrapper = root.parentElement!;
  wrapper.dataset.collapsed = 'true';
  const toggle = root.querySelector('button')!;
  toggle.setAttribute('aria-expanded', 'false');
  toggle.addEventListener('click', () => { wrapper.dataset.collapsed = 'false'; });

  window.waterFallGraphChart('timing', {});
  const summary = document.querySelector('[data-trace-timing]')!;
  expect(summary.textContent).toContain('Where time went');
  const contributors = [...summary.querySelectorAll<HTMLButtonElement>('button')];
  expect(contributors.map(b => b.textContent)).toEqual([
    'checkout · query30 ms', 'checkout · parallel30 ms', 'checkout · root20 ms',
  ]);
  contributors[0].click();
  expect(wrapper.dataset.collapsed).toBe('false');
  expect(document.activeElement).toBe(query);
  expect(query.scrollIntoView).toHaveBeenCalledWith({ block: 'nearest' });
  expect(selected).toHaveBeenCalledOnce();
  window.waterFallGraphChart('timing', {});
  expect(document.querySelectorAll('[data-trace-timing]')).toHaveLength(1);
});

test.each(['flame', 'waterfall'])('%s cursor frames stop on leave, replacement and fragment teardown', (kind) => {
  vi.useFakeTimers();
  document.body.innerHTML = `<section class="a-tab-content">
    <div id="flame-graph-container-cursor"><div id="acursor"></div>
      <div id="time-container-cursor"></div><div id="time-bar-indicator-cursor" style="display:none"><span id="line-time-cursor"></span></div></div>
    <div id="waterfall-container-cursor"><div id="waterfall-rows-cursor"><div id="waterfall-bar-root" data-start="0" data-duration="1000000"></div></div>
      <div id="waterfall-time-container-cursor"></div><div id="wf-time-indicator-cursor" style="display:none"><span id="wf-time-label-cursor"></span></div></div></section>`;
  vi.spyOn(HTMLElement.prototype, 'offsetWidth', 'get').mockReturnValue(400);
  let duration = 1_000_000;
  const render = kind === 'flame'
    ? () => window.flameGraphChart([{ spanId: 'root', name: 'root', start: 0, value: duration, serviceName: 'svc', children: [] }], 'cursor', {})
    : () => window.waterFallGraphChart('cursor', {});
  const container = document.getElementById(kind === 'flame' ? 'flame-graph-container-cursor' : 'waterfall-container-cursor')!;
  const indicator = document.getElementById(kind === 'flame' ? 'time-bar-indicator-cursor' : 'wf-time-indicator-cursor')!;
  const ruler = document.getElementById(kind === 'flame' ? 'time-container-cursor' : 'waterfall-time-container-cursor')!;
  const move = () => container.dispatchEvent(new MouseEvent('mousemove', { clientX: 50 }));
  const leave = () => container.dispatchEvent(new MouseEvent('mouseleave'));
  render();
  move();
  vi.advanceTimersToNextFrame();
  expect(indicator.style.display).toBe('block');
  move();
  leave();
  vi.advanceTimersToNextFrame();
  expect.soft(indicator.style.display).toBe('none');
  leave();
  move();
  render();
  vi.advanceTimersToNextFrame();
  expect.soft(indicator.style.display).toBe('none');
  move();
  vi.advanceTimersToNextFrame();
  expect(indicator.style.display).toBe('block');

  window.dispatchEvent(new Event('resize'));
  container.closest('.a-tab-content')!.dispatchEvent(new Event('tab-visible'));
  duration = 2_000_000;
  document.getElementById('waterfall-bar-root')!.dataset.duration = String(duration);
  render();
  const currentRuler = ruler.textContent;
  vi.advanceTimersByTime(200);
  expect.soft(ruler.textContent).toBe(currentRuler);

  move();
  document.dispatchEvent(new CustomEvent('htmx:before:swap', { detail: { target: container } }));
  vi.advanceTimersToNextFrame();
  expect.soft(indicator.style.display).toBe('none');
  move();
  vi.advanceTimersToNextFrame();
  expect(indicator.style.display).toBe('none');
});
