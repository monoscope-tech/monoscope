import { afterEach, expect, test, vi } from 'vitest';
import '../src/charts';

afterEach(() => {
  vi.useRealTimers();
  vi.restoreAllMocks();
  document.body.replaceChildren();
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
