import { describe, test, expect, vi, beforeEach, afterEach } from 'vitest';

// jsdom in this setup doesn't provide localStorage; the SessionReplay constructor
// reads it for the console-panel width. Provide a minimal in-memory shim before
// any element is constructed.
if (typeof (globalThis as any).localStorage?.getItem !== 'function') {
  const store: Record<string, string> = {};
  const shim = {
    getItem: (k: string) => (k in store ? store[k] : null),
    setItem: (k: string, v: string) => {
      store[k] = String(v);
    },
    removeItem: (k: string) => {
      delete store[k];
    },
    clear: () => {
      for (const k of Object.keys(store)) delete store[k];
    },
    key: () => null,
    length: 0,
  };
  (globalThis as any).localStorage = shim;
  try {
    Object.defineProperty(window, 'localStorage', { value: shim, configurable: true });
  } catch {
    /* window.localStorage may be read-only; globalThis shim suffices */
  }
}

// Capture Replayer instances so we can assert the initial (shard-1) events and
// the events streamed in later via addEvent. A fake keeps rrweb's DOM/canvas
// machinery out of jsdom while exercising the real progressive-load orchestration.
const replayers: any[] = [];
vi.mock('@rrweb/replay', () => {
  class FakeReplayer {
    added: any[] = [];
    destroyed = false;
    position = 0;
    constructor(
      public initial: any[],
      public opts: any
    ) {
      replayers.push(this);
    }
    addEvent(e: any) {
      this.added.push(e);
    }
    getMetaData() {
      // totalTime grows with the events fed so far, so appendEvents can detect
      // that more content arrived past the previously-loaded end.
      const n = this.initial.length + this.added.length;
      return { startTime: 0, endTime: n * 1000, totalTime: n * 1000 };
    }
    getCurrentTime() {
      return this.position;
    }
    play(time = 0) { this.position = time; }
    pause(time?: number) { if (time !== undefined) this.position = time; }
    destroy() { this.destroyed = true; }
    setConfig() {}
    get iframe() {
      return document.createElement('iframe');
    }
    get wrapper() {
      return document.createElement('div');
    }
  }
  return { Replayer: FakeReplayer };
});

import '../src/session-replay'; // registers <session-replay>

const ev = (t: number) => ({ type: 3, timestamp: t, data: {} });

async function until(pred: () => boolean, ms = 3000) {
  const start = Date.now();
  while (!pred()) {
    if (Date.now() - start > ms) throw new Error('condition timed out');
    await new Promise((r) => setTimeout(r, 5));
  }
}

async function mountPlayer(props: Record<string, any> = {}): Promise<any> {
  const el: any = document.createElement('session-replay');
  Object.assign(el, { projectId: 'proj-1', ...props });
  document.body.appendChild(el);
  await el.updateComplete;
  return el;
}

describe('session-replay progressive shard loading', () => {
  let calls: string[];
  beforeEach(() => {
    replayers.length = 0;
    calls = [];
  });
  afterEach(() => {
    document.body.innerHTML = '';
    vi.useRealTimers();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
  });

  test.each([
    [390, null, 0],
    [390, '600', 0],
    [960, null, 300],
    [960, '500', 500],
  ])('preserves replay width at %ipx with saved console width %s', async (width, saved, expected) => {
    if (saved === null) localStorage.removeItem('replay-activity-width');
    else localStorage.setItem('replay-activity-width', saved);
    try {
      const el = await mountPlayer({ fullWidth: 'true', consoleOpen: 'true', getBoundingClientRect: () => ({ width }) });
      await el.updateComplete;
      expect(el.querySelector('#replay-activity-bar').style.width).toBe(`${expected}px`);
      expect(el.containerWidth).toBe(width - expected);
      const toggle = el.querySelector('button[title="Toggle the console panel (errors, warnings, logs)"]');
      expect(toggle.getAttribute('aria-pressed')).toBe(String(expected > 0));
      toggle.click();
      await el.updateComplete;
      expect(toggle.getAttribute('aria-pressed')).toBe(String(expected === 0));
    } finally {
      localStorage.removeItem('replay-activity-width');
    }
  });

  // 390px RUM workspace: the toolbar wrapped "Speed 1×"/"Skip idle" onto two lines and a
  // fixed 550px frame letterboxed a 1117x927 recording. Inline embeds fit the frame to the
  // recording's aspect and collapse toolbar labels to compact icon targets.
  test.each([
    [390, true, 324],
    [1440, false, window.innerHeight - 228], // viewport-clamped, not letterboxed
  ])('at %ipx fullWidth compact=%s frame height %i', async (width, compact, frameH) => {
    const el = await mountPlayer({ fullWidth: 'true', getBoundingClientRect: () => ({ width }) });
    await el.updateComplete;
    const skip = el.querySelector('button[aria-label="Skip idle"]');
    expect(skip.textContent.includes('Skip idle')).toBe(!compact);
    expect(skip.classList.contains('min-w-9')).toBe(compact);
    expect(el.querySelector('#playerWrapper').style.height).toBe(`${frameH}px`);
  });

  test('makes the floating log-explorer player draggable when loaded after DOMContentLoaded', async () => {
    const wrapper = document.createElement('div');
    wrapper.id = 'sessionPlayerWrapper';
    const el: any = document.createElement('session-replay');
    Object.assign(el, { projectId: 'proj-1', containerId: wrapper.id });
    wrapper.appendChild(el);
    document.body.appendChild(wrapper);
    await el.updateComplete;

    const header = wrapper.querySelector<HTMLElement>('.playerHeader')!;
    header.dispatchEvent(new MouseEvent('mousedown', { bubbles: true, clientX: 100, clientY: 100 }));
    document.dispatchEvent(new MouseEvent('mousemove', { clientX: 160, clientY: 140 }));
    document.dispatchEvent(new MouseEvent('mouseup'));

    expect(wrapper.style.left).toBe('60px');
    expect(wrapper.style.top).toBe('40px');
  });

  test('fetches manifest, plays shard 1 immediately, then streams the rest in order via addEvent', async () => {
    const manifest = {
      meta: { userEmail: 'u@example.com', userName: null, userId: null },
      errorMsg: null,
      segments: [
        { key: 'sess-1/shard-000001-10', firstTs: 10 },
        { key: 'sess-1/shard-000002-20', firstTs: 20 },
        { key: 'sess-1/shard-000003-30', firstTs: 30 },
      ],
    };
    const routes: Record<string, any> = {
      '/manifest': manifest,
      'shard-000001': [ev(10), ev(11)],
      'shard-000002': [ev(20), ev(21)],
      'shard-000003': [ev(30)],
    };
    (global as any).fetch = vi.fn(async (url: string) => {
      calls.push(url);
      const k = Object.keys(routes).find((r) => url.includes(r));
      return k ? { ok: true, status: 200, json: async () => routes[k] } : { ok: false, status: 404, json: async () => ({}) };
    });

    const el = await mountPlayer();
    el.fetchNewSessionData('sess-1');
    await until(() => replayers[0]?.added.length === 3);

    // Manifest is requested first; then the three shards, strictly in order.
    expect(calls[0]).toContain('/p/proj-1/replay_session/sess-1/manifest');
    const shardCalls = calls.filter((u) => u.includes('/shard?key=')).map((u) => decodeURIComponent(u));
    expect(shardCalls.length).toBe(3);
    expect(shardCalls[0]).toContain('shard-000001');
    expect(shardCalls[1]).toContain('shard-000002');
    expect(shardCalls[2]).toContain('shard-000003');

    // Playback started on shard 1's two events; the remaining 3 events streamed in.
    expect(replayers.length).toBe(1);
    expect(replayers[0].initial.length).toBe(2);
    expect(replayers[0].added.length).toBe(3);

    // Identity surfaced from the manifest meta.
    expect(el.userEmail).toBe('u@example.com');
  });

  test('accumulates leading shards until it has ≥2 events before starting playback', async () => {
    const manifest = {
      meta: null,
      errorMsg: null,
      segments: [
        { key: 's2/shard-000001-1', firstTs: 1 },
        { key: 's2/shard-000002-2', firstTs: 2 },
      ],
    };
    const routes: Record<string, any> = {
      '/manifest': manifest,
      'shard-000001': [ev(1)], // only one event — not enough to start yet
      'shard-000002': [ev(2)],
    };
    (global as any).fetch = vi.fn(async (url: string) => {
      calls.push(url);
      const k = Object.keys(routes).find((r) => url.includes(r));
      return k ? { ok: true, status: 200, json: async () => routes[k] } : { ok: false, status: 404, json: async () => ({}) };
    });

    const el = await mountPlayer();
    el.fetchNewSessionData('s2');
    await until(() => replayers.length === 1);

    // Both shards were pulled up front to reach the 2-event minimum; the player
    // started with both events and nothing was left to stream.
    expect(replayers[0].initial.length).toBe(2);
    expect(replayers[0].added.length).toBe(0);
    expect(calls.filter(url => url.includes('/shard?key='))).toHaveLength(2);
  });

  test.each([false, true])('a later shard clears the loaded boundary and preserves pause=%s', async paused => {
    const manifest = {
      meta: null,
      errorMsg: null,
      segments: [{ key: 's/shard-1', firstTs: 1 }],
    };
    (global as any).fetch = vi.fn(async (url: string) => {
      const body = url.includes('/manifest') ? manifest : [ev(1), ev(2)];
      return { ok: true, status: 200, json: async () => body };
    });
    const el = await mountPlayer();
    el.fetchNewSessionData('s');
    await until(() => replayers.length === 1);

    // Simulate playback having hit the end of the initially-loaded shard.
    el.goTo(el.metaData.totalTime, paused);
    const playSpy = vi.spyOn(el, 'play');
    // A later shard arrives (as prefetch would deliver it).
    await el.appendEvents([ev(50), ev(51)]);

    expect(el.finished).toBe(false); // no longer "ended" — more content exists
    expect(playSpy).toHaveBeenCalledTimes(paused ? 0 : 1);
    expect(el.paused).toBe(paused);
  });

  test('a failing shard is skipped after retries; the rest still load and partialLoad is flagged', async () => {
    const manifest = {
      meta: null,
      errorMsg: null,
      segments: [
        { key: 's3/shard-1', firstTs: 1 },
        { key: 's3/shard-2', firstTs: 2 },
        { key: 's3/shard-3', firstTs: 3 },
      ],
    };
    (global as any).fetch = vi.fn(async (url: string) => {
      if (url.includes('/manifest')) return { ok: true, status: 200, json: async () => manifest };
      if (url.includes('shard-2')) return { ok: false, status: 500, json: async () => ({}) }; // always fails
      if (url.includes('shard-1')) return { ok: true, status: 200, json: async () => [ev(1), ev(2)] };
      return { ok: true, status: 200, json: async () => [ev(3)] }; // shard-3
    });
    const el = await mountPlayer();
    el.fetchNewSessionData('s3');
    await until(() => replayers[0]?.added.some((event: any) => event.timestamp === 3), 6000);

    expect(el.partialLoad).toBe(true); // the failure was surfaced, not silently swallowed
    // shard-3 still loaded despite shard-2 failing — the tail wasn't truncated.
    expect(replayers[0].added.some((e: any) => e.timestamp === 3)).toBe(true);
  });

  test('surfaces a manifest errorMsg and never starts a player', async () => {
    (global as any).fetch = vi.fn(async (url: string) =>
      url.includes('/manifest')
        ? { ok: true, status: 200, json: async () => ({ segments: [], meta: null, errorMsg: 'No recorded events found for this session.' }) }
        : { ok: false, status: 404, json: async () => ({}) }
    );
    const el = await mountPlayer();
    el.fetchNewSessionData('sess-x');
    await until(() => el.loadError === 'No recorded events found for this session.');
    expect(replayers.length).toBe(0);
  });

  test('share context (sessionUrl set) uses the full-events endpoint, not the manifest', async () => {
    (global as any).fetch = vi.fn(async (url: string) => {
      calls.push(url);
      return { ok: true, status: 200, json: async () => ({ events: [ev(1), ev(2), ev(3)], userEmail: 'shared@x' }) };
    });
    const el = await mountPlayer({ sessionUrl: '/share/r/abc/replay_session/sess-9' });
    el.fetchNewSessionData('sess-9');
    await until(() => replayers.length === 1);

    expect(calls.every((u) => !u.includes('/manifest'))).toBe(true);
    expect(calls[0]).toContain('/share/r/abc/replay_session/sess-9');
    expect(replayers[0].initial.length).toBe(3);
    expect(el.userEmail).toBe('shared@x');
  });

  test.each(['manifest', 'share'])('%s: selecting another session during loading replaces the pending load', async mode => {
    let reply!: (body: unknown) => void;
    let requests = 0;
    globalThis.fetch = vi.fn(async () => ({ ok: true, status: 200,
      json: () => ++requests === 1 ? new Promise(resolve => { reply = resolve; })
        : Promise.resolve(mode === 'share' ? { events: [ev(20), ev(21)], userEmail: 'new@example.com' }
          : { segments: [], errorMsg: 'new recording unavailable', meta: { userEmail: 'new@example.com' } }),
    })) as any;
    const el = await mountPlayer(mode === 'share' ? { sessionUrl: '/shared/session' } : {});
    el.fetchNewSessionData('old');
    await until(() => !!reply);
    el.fetchNewSessionData('new');
    expect(el.currentSessionId).toBe('new');
    expect((globalThis.fetch as any).mock.calls[0][1].signal.aborted).toBe(true);
    await until(() => !el.isLoading);
    reply(mode === 'share' ? { events: [ev(1), ev(2)], userEmail: 'old@example.com' }
      : { segments: [], errorMsg: 'obsolete error', meta: { userEmail: 'old@example.com' } });
    await new Promise(resolve => setTimeout(resolve, 0));
    expect(el.userEmail).toBe('new@example.com');
    expect(el.loadError).not.toBe('obsolete error');
    expect(replayers).toHaveLength(mode === 'share' ? 1 : 0);
  });

  test.each(['close', 'disconnect'])('%s invalidates a pending replay and allows the same session to load again', async stop => {
    let reply!: (body: unknown) => void;
    let requests = 0;
    globalThis.fetch = vi.fn(async () => ({ ok: true, status: 200,
      json: () => ++requests === 1 ? new Promise(resolve => { reply = resolve; })
        : Promise.resolve({ events: [ev(20), ev(21)], userEmail: 'new@example.com' }),
    })) as any;
    const el = await mountPlayer({ sessionUrl: '/shared/session', containerId: 'replay-host' });
    el.fetchNewSessionData('same');
    await until(() => !!reply);
    if (stop === 'close') el.closePlayerWindow();
    else el.remove();
    expect(el.isLoading).toBe(false);
    expect((globalThis.fetch as any).mock.calls[0][1].signal.aborted).toBe(true);
    if (stop === 'disconnect') document.body.appendChild(el);
    el.fetchNewSessionData('same');
    await until(() => replayers.length === 1);
    reply({ events: [ev(1), ev(2)], userEmail: 'obsolete@example.com' });
    await new Promise(resolve => setTimeout(resolve, 0));
    expect(replayers).toHaveLength(1);
    expect(el.userEmail).toBe('new@example.com');
  });

  test('reloading the same session rejects the old streamed shard and its progress update', async () => {
    let reply!: (response: unknown) => void;
    let tails = 0;
    globalThis.fetch = vi.fn(async (url: string) => {
      if (url.includes('/manifest')) return { ok: true, json: async () => ({ segments: [{ key: 'initial' }, { key: 'tail' }] }) };
      if (url.includes('initial')) return { ok: true, json: async () => [ev(1), ev(2)] };
      if (++tails === 1) return new Promise(resolve => { reply = resolve; });
      return { ok: true, json: async () => [ev(20)] };
    }) as any;
    const el = await mountPlayer();
    el.fetchNewSessionData('same');
    await until(() => !!reply);
    const old = replayers[0];
    el.fetchNewSessionData('same');
    await until(() => replayers.length === 2 && el.loadState.session.source.loaded === 2);
    reply({ ok: true, json: async () => [ev(999)] });
    await new Promise(resolve => setTimeout(resolve, 0));
    expect(old.destroyed).toBe(true);
    old.opts.plugins[0].handler({ type: 6, timestamp: 999, data: { plugin: 'rrweb/console@1' } });
    expect(el.currentEventTime).not.toBe(999);
    expect(replayers[1].added.map((event: any) => event.timestamp)).toEqual([20]);
    expect(el.loadState.session.source.loaded).toBe(2);
  });

  test('changing playback speed preserves a user pause', async () => {
    globalThis.fetch = vi.fn(async () => ({ ok: true, json: async () => ({ events: [ev(1), ev(2)] }) })) as any;
    const el = await mountPlayer({ sessionUrl: '/shared/session' });
    el.fetchNewSessionData('s');
    await until(() => replayers.length === 1);
    await el.updateComplete;
    el.querySelector('button[aria-label="Pause"]').click();
    await el.updateComplete;
    const play = vi.spyOn(replayers[0], 'play');
    el.playSpeed = 2;
    await el.updateComplete;
    expect(play).not.toHaveBeenCalled();
    expect(el.querySelector('button[aria-label="Play"]')).not.toBeNull();
  });

  test('disconnect after a morph removed the main player still releases its preview and key listener', async () => {
    globalThis.fetch = vi.fn(async () => ({ ok: true, json: async () => ({ events: [ev(1), ev(2)] }) })) as any;
    const el = await mountPlayer({ sessionUrl: '/shared/session' });
    el.fetchNewSessionData('s');
    await until(() => replayers.length === 1);
    el.handleTrickPlay(new MouseEvent('mouseover', { clientX: 20 }));
    vi.spyOn(replayers[0], 'destroy').mockImplementation(() => { throw new DOMException('not a child', 'NotFoundError'); });
    const destroyPreview = vi.spyOn(replayers[1], 'destroy');
    const removed = vi.spyOn(document, 'removeEventListener');
    el.remove();
    expect(destroyPreview).toHaveBeenCalledOnce();
    expect(removed).toHaveBeenCalledWith('keydown', expect.any(Function));
  });

  test('closing during shard retry cancels the delay and prevents another request', async () => {
    vi.useFakeTimers();
    let resize!: ResizeObserverCallback;
    vi.stubGlobal('ResizeObserver', class {
      constructor(callback: ResizeObserverCallback) { resize = callback; }
      observe() {}
      disconnect() {}
    });
    globalThis.fetch = vi.fn(async (url: string) => {
      if (url.includes('/manifest')) return { ok: true, json: async () => ({ segments: [{ key: 'initial' }, { key: 'tail' }] }) };
      if (url.includes('initial')) return { ok: true, json: async () => [ev(1), ev(2)] };
      throw new Error('offline');
    }) as any;
    const el = await mountPlayer({ containerId: 'replay-host' });
    el.fetchNewSessionData('s');
    await vi.advanceTimersByTimeAsync(0);
    expect(globalThis.fetch).toHaveBeenCalledTimes(3);
    el.closePlayerWindow();
    expect(vi.getTimerCount()).toBe(0);
    resize([{ contentRect: { width: 400, height: 400 } }] as ResizeObserverEntry[], {} as ResizeObserver);
    expect(vi.getTimerCount()).toBe(0);
    await vi.advanceTimersByTimeAsync(1000);
    expect(globalThis.fetch).toHaveBeenCalledTimes(3);
    expect(el.loadError).toBeNull();
  });

  test('preview timers belong to their player and cannot destroy a replacement preview', async () => {
    vi.useFakeTimers();
    globalThis.fetch = vi.fn(async () => ({ ok: true, json: async () => ({ events: [ev(1), ev(2)] }) })) as any;
    const el = await mountPlayer({ sessionUrl: '/shared/session' });
    el.fetchNewSessionData('s');
    await vi.advanceTimersByTimeAsync(0);
    const hover = () => el.handleTrickPlay(new MouseEvent('mouseover', { clientX: 20 }));
    hover();
    const preview = replayers[1];
    el.retirePreview();
    hover();
    expect(replayers).toHaveLength(2);
    await vi.advanceTimersByTimeAsync(1001);
    expect(preview.destroyed).toBe(false);
    el.retirePreview();
    el.fetchNewSessionData('s');
    await vi.advanceTimersByTimeAsync(0);
    expect(preview.destroyed).toBe(true);
    hover();
    const replacement = replayers[3];
    await vi.advanceTimersByTimeAsync(1001);
    expect(replacement.destroyed).toBe(false);
    el.remove();
    expect(replayers.every(player => player.destroyed)).toBe(true);
    expect(vi.getTimerCount()).toBe(0);
  });

  test('each replay owns its rendering container', async () => {
    globalThis.fetch = vi.fn(async () => ({ ok: true, json: async () => ({ events: [ev(1), ev(2)] }) })) as any;
    const first = await mountPlayer({ sessionUrl: '/first', fullWidth: 'true', getBoundingClientRect: () => ({ width: 400 }) });
    const second = await mountPlayer({ sessionUrl: '/second', fullWidth: 'true', getBoundingClientRect: () => ({ width: 800 }) });
    first.fetchNewSessionData('first');
    second.fetchNewSessionData('second');
    await until(() => replayers.length === 2);
    expect(replayers[0].opts.root).toBe(first.querySelector('#playerWrapper'));
    expect(replayers[1].opts.root).toBe(second.querySelector('#playerWrapper'));
    expect(first.querySelector('.player-frame').style.width).toBe(`${first.containerWidth}px`);
    expect(second.querySelector('.player-frame').style.width).toBe(`${second.containerWidth}px`);
  });

  test.each([{}, [], [ev(1)]])('invalid events %j fail the load and Retry starts a fresh owner', async events => {
    let requests = 0;
    globalThis.fetch = vi.fn(async () => ({ ok: true, json: async () => ({
      events: ++requests === 1 ? events : [ev(1), ev(2)], userEmail: 'viewer@example.com',
    }) })) as any;
    const el = await mountPlayer({ sessionUrl: '/shared/session' });
    el.fetchNewSessionData('s');
    await until(() => !!el.loadError);
    await el.updateComplete;
    expect(el.isLoading).toBe(false);
    expect(el.querySelector('[role="alert"]')).not.toBeNull();
    expect(el.userEmail).toBe('viewer@example.com');
    expect(replayers).toHaveLength(0);
    const previous = (globalThis.fetch as any).mock.calls[0][1].signal;
    expect(previous.aborted).toBe(true);
    el.querySelector('button[title="Retry loading this session"]').click();
    await until(() => replayers.length === 1);
    await el.updateComplete;
    expect((globalThis.fetch as any).mock.calls[1][1].signal).not.toBe(previous);
    expect(el.querySelector('[role="alert"]')).toBeNull();
    expect(el.querySelector('button[aria-label="Pause"]')).not.toBeNull();
  });
});
