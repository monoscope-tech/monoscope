// This file will be executed before running tests
import { afterAll, vi } from 'vitest';

// A file that opts into `@vitest-environment node` (chart-render draws on a real canvas) has no DOM to shim.
if (typeof window !== 'undefined') {
  // main.ts runs at import time and calls these globals; stub them so any component
  // (e.g. log-list → widgets → main) is importable in jsdom without throwing.
  // main.ts registers an htmx extension at import time; without registerExtension any
  // test that imports it dies before a single case runs.
  (window as any).htmx = { defineExtension: vi.fn(), registerExtension: vi.fn(), ajax: vi.fn(), process: vi.fn() };
  (window as any).interpolateVarTemplates = vi.fn();

  // jsdom in this setup ships no working localStorage, and component constructors read it
  // (SessionReplay restores its panel width there), so a bare `new Component()` throws before
  // a single case runs. Shim it once here rather than per test file.
  if (typeof (globalThis as any).localStorage?.getItem !== 'function') {
    const store = new Map<string, string>();
    const shim = {
      getItem: (k: string) => store.get(k) ?? null,
      setItem: (k: string, v: string) => void store.set(k, String(v)),
      removeItem: (k: string) => void store.delete(k),
      clear: () => store.clear(),
      key: (i: number) => [...store.keys()][i] ?? null,
      get length() { return store.size; },
    };
    (globalThis as any).localStorage = shim;
    try {
      Object.defineProperty(window, 'localStorage', { value: shim, configurable: true });
    } catch {
      /* window.localStorage may be read-only; the globalThis shim suffices */
    }
  }

  // Mock document.queryCommandSupported and execCommand for Monaco Editor clipboard support
  document.queryCommandSupported = vi.fn(() => false);
  document.execCommand = vi.fn(() => false);

  // Mock CSS.escape for Monaco Editor's CSS class name generation
  (globalThis as any).CSS = {
    escape: (str: string) => str.replace(/[!"#$%&'()*+,.\/:;<=>?@[\\\]^`{|}~]/g, '\\$&')
  };

  // Mock window.matchMedia for Monaco theme detection (must be set early, before Monaco loads)
  Object.defineProperty(window, 'matchMedia', {
    writable: true,
    value: vi.fn().mockImplementation((query: string) => ({
      matches: false,
      media: query,
      onchange: null,
      addListener: vi.fn(),
      removeListener: vi.fn(),
      addEventListener: vi.fn(),
      removeEventListener: vi.fn(),
      dispatchEvent: vi.fn(),
    })),
  });

  // Mock ResizeObserver for Monaco editor size detection
  (global as any).ResizeObserver = class ResizeObserver {
    constructor(callback: ResizeObserverCallback) {
      // Mock implementation
    }
    observe() {}
    unobserve() {}
    disconnect() {}
  };

  // Controllable IntersectionObserver. jsdom/happy-dom compute no layout, so NO
  // library (not even the W3C polyfill) can fire these from real visibility — they
  // just never trigger. Instead we expose a spec-shaped mock whose callbacks tests
  // fire explicitly via triggerIntersection(), exercising the real observer-driven
  // code paths (e.g. log-list load-more). For true layout-driven observers, run the
  // test under @vitest/browser (real Chromium).
  const ioInstances = new Set<any>();
  (global as any).IntersectionObserver = class IntersectionObserver {
    callback: IntersectionObserverCallback;
    elements = new Set<Element>();
    root = null; rootMargin = ''; thresholds = [];
    constructor(cb: IntersectionObserverCallback) { this.callback = cb; ioInstances.add(this); }
    observe(el: Element) { this.elements.add(el); }
    unobserve(el: Element) { this.elements.delete(el); }
    disconnect() { this.elements.clear(); ioInstances.delete(this); }
    takeRecords() { return []; }
  };
  // Fire an intersection for observers watching `el` (or all observed elements).
  (globalThis as any).triggerIntersection = (el?: Element, isIntersecting = true) => {
    for (const o of ioInstances) {
      const targets = el ? [...o.elements].filter((e) => e === el) : [...o.elements];
      if (targets.length) o.callback(targets.map((t) => ({ isIntersecting, target: t, intersectionRatio: isIntersecting ? 1 : 0 })) as any, o);
    }
  };

  // Mock Worker for Monaco Editor since we don't need actual workers in tests
  globalThis.Worker = class Worker {
    constructor(url: string | URL) {}
    postMessage() {}
    terminate() {}
    addEventListener() {}
    removeEventListener() {}
    onmessage = null;
    onerror = null;
    onmessageerror = null;
  } as any;

  // Setup Monaco environment for tests
  globalThis.MonacoEnvironment = {
    getWorker: function () {
      return new Worker('');
    }
  };

  // Canvas 2D context is provided realistically by `vitest-canvas-mock` (first
  // entry in setupFiles), so no hand-rolled getContext stub is needed here.

  // Disconnect whatever a file left mounted, so components clear their own timers before jsdom
  // is torn down; a LogList's chart poll otherwise fires against a missing `window`.
  afterAll(() => document.body.replaceChildren());
}
