import { afterEach, expect, test, vi } from 'vitest';

afterEach(() => {
  document.body.replaceChildren();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

test('widget editor removal retires viewport and resize observers; remount acquires a new owner', async () => {
  const viewport = Object.assign(new EventTarget(), { height: 800 });
  vi.stubGlobal('visualViewport', viewport);
  const observers: { disconnect: ReturnType<typeof vi.fn> }[] = [];
  vi.stubGlobal('ResizeObserver', class {
    disconnect = vi.fn();
    observe = vi.fn();
    constructor() { observers.push(this); }
  });
  await import('../src/dashboard-page');
  document.body.innerHTML = '<div role="dialog"><widget-editor class="widget-editor"><div class="widget-editor-header"></div><input class="page-drawer-tab-edit"></widget-editor></div>';
  document.dispatchEvent(new CustomEvent('htmx:after:settle'));
  const pane = document.querySelector<HTMLElement>('[role="dialog"]')!;
  const editor = pane.querySelector<HTMLElement>('.widget-editor')!;
  const resizeViewport = (height: number) => { viewport.height = height; viewport.dispatchEvent(new Event('resize')); };
  resizeViewport(600);
  expect(pane.style.height).toBe('600px');
  pane.remove();
  const retiredHeight = pane.style.height;
  resizeViewport(500);
  expect.soft(pane.style.height).toBe(retiredHeight);
  expect.soft(observers[0].disconnect).toHaveBeenCalledOnce();

  viewport.height = 800;
  document.body.append(pane);
  document.dispatchEvent(new CustomEvent('htmx:after:settle'));
  resizeViewport(600);
  expect(editor.classList.contains('keyboard-open')).toBe(true);
  expect(pane.style.height).toBe('600px');
  expect(observers).toHaveLength(2);
  pane.remove();
  expect(observers[1].disconnect).toHaveBeenCalledOnce();
});
