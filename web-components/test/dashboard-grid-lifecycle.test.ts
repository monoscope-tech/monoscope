import { afterEach, expect, test, vi } from 'vitest';

afterEach(() => {
  document.body.replaceChildren();
  document.dispatchEvent(new CustomEvent('htmx:after:settle'));
  vi.useRealTimers();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

test('dashboard removal retires root and nested grid work; remount acquires fresh grids', async () => {
  vi.useFakeTimers();
  vi.stubGlobal('performance', { now: () => 0, getEntriesByType: () => [] });
  const frames = new Map<number, FrameRequestCallback>();
  let nextFrame = 0;
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => { frames.set(++nextFrame, callback); return nextFrame; });
  vi.stubGlobal('cancelAnimationFrame', (id: number) => frames.delete(id));
  const grids: any[] = [];
  const destroyed: Element[] = [];
  (window as any).GridStack = { init: vi.fn((_options, el) => {
    const handlers = new Map<string, ((event: Event) => void)[]>();
    const grid = {
      el, handlers, column: 12, getColumn: () => grid.column, getGridItems: () => [], compact: vi.fn(), setStatic: vi.fn(),
      setAnimation: vi.fn(), update: vi.fn(), batchUpdate: vi.fn(),
      on: (events: string, callback: (event: Event) => void) => events.split(' ').forEach(event => handlers.set(event, [...(handlers.get(event) ?? []), callback])),
      destroy: vi.fn(() => { destroyed.push(el); delete el.gridstack; }),
    };
    el.gridstack = grid;
    grids.push(grid);
    return grid;
  }) };
  const { initDashboardPage } = await import('../src/dashboard-page');
  document.body.innerHTML = '<div id="dashboardPage" data-dashboard-init="1"><div class="grid-stack"><div class="grid-stack-item" gs-h="4"><input class="wgt-collapse" type="checkbox"><div class="grid-stack nested-grid"></div></div></div></div>';
  const page = document.getElementById('dashboardPage')!;
  (page.querySelector('.grid-stack-item') as any).gridstackNode = { x: 0, y: 0, w: 12, h: 4 };
  initDashboardPage(Promise.resolve(), true);
  await Promise.resolve();
  expect(grids).toHaveLength(2);
  grids.forEach(grid => {
    grid.column = 6;
    grid.handlers.get('resizecontent')?.forEach((callback: (event: Event) => void) => callback(new Event('resizecontent')));
    expect.soft(grid.setStatic).toHaveBeenLastCalledWith(true);
    grid.column = 12;
    grid.handlers.get('resizecontent')?.forEach((callback: (event: Event) => void) => callback(new Event('resizecontent')));
    expect.soft(grid.setStatic).toHaveBeenLastCalledWith(false);
    grid.el._userInteracted = true;
    grid.handlers.get('change').forEach((callback: (event: Event) => void) => callback(new Event('change')));
  });
  expect(vi.getTimerCount()).toBe(2);
  grids.forEach(grid => grid.update.mockClear());
  const collapse = page.querySelector<HTMLInputElement>('.wgt-collapse')!;
  collapse.checked = true;
  collapse.dispatchEvent(new Event('change', { bubbles: true }));
  const lateFrames = [...frames.values()];
  page.remove();
  document.dispatchEvent(new CustomEvent('htmx:after:settle'));
  grids.forEach(grid => expect.soft(grid.destroy).toHaveBeenCalledOnce());
  expect.soft(vi.getTimerCount()).toBe(0);
  expect.soft(destroyed).toEqual([grids[1].el, grids[0].el]);
  while (frames.size) {
    const batch = [...frames.values()]; frames.clear();
    batch.forEach(callback => callback(0));
  }
  grids.forEach(grid => {
    expect.soft(grid.setAnimation).not.toHaveBeenCalled();
    expect.soft(grid.update).not.toHaveBeenCalled();
  });
  document.body.append(page);
  page.dispatchEvent(new CustomEvent('htmx:after:settle', { bubbles: true }));
  expect(grids).toHaveLength(4);
  lateFrames.forEach(callback => callback(0));
  grids.slice(0, 2).forEach(grid => expect(grid.update).not.toHaveBeenCalled());
  grids[3].el.remove();
  grids[2].handlers.get('removed').forEach((callback: (event: Event) => void) => callback(new Event('removed')));
  expect(grids[3].destroy).toHaveBeenCalledOnce();
  expect(grids[2].destroy).not.toHaveBeenCalled();
});
