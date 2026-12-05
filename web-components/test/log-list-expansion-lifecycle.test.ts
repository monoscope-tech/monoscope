import { afterEach, describe, expect, test, vi } from 'vitest';
import { deferredTransport, logPage, mountList, row } from './log-list-harness';

const pendingFetches = () => {
  const requests: { resolve: (payload: any) => void; reject: (error: Error) => void }[] = [];
  vi.stubGlobal('fetch', vi.fn(() => new Promise((resolve, reject) => {
    requests.push({ resolve: (payload) => resolve({ ok: true, status: 200, json: async () => payload }), reject });
  })));
  return requests;
};
const payload = (id: string) => ({ rows: [[id]], cols: ['id'], colIdxMap: { id: 0 }, queryResultCount: 1, hasMore: true });
const patterns = async () => {
  const el = await mountList({ mode: 'patterns' } as any);
  (el as any).colIdxMap = { pattern_hash: 0 };
  return { el, parent: row('pattern', ['hash']) };
};
afterEach(() => { vi.unstubAllGlobals(); vi.restoreAllMocks(); });

describe('pattern expansion ownership', () => {
  test.each(['success', 'failure'] as const)('a closed request cannot settle a reopened row (%s)', async (outcome) => {
    const { el, parent } = await patterns();
    const requests = pendingFetches();
    const toast = vi.spyOn(el as any, 'showErrorToast');
    vi.spyOn(console, 'warn').mockImplementation(() => {});
    const old = el.toggleAggregateRow(parent);
    await el.toggleAggregateRow(parent);
    const current = el.toggleAggregateRow(parent);
    if (outcome === 'success') requests[0].resolve(payload('obsolete'));
    else requests[0].reject(new Error('obsolete failure'));
    await old;
    expect((el as any).expandedAggregates.hash.rows).toEqual([]);
    expect(toast).not.toHaveBeenCalled();
    requests[1].resolve(payload('current'));
    await current;
    expect((el as any).expandedAggregates.hash.rows.map((r: any[]) => r[0])).toEqual(['current']);
  });

  test('paging has one pending request per expansion', async () => {
    const { el, parent } = await patterns();
    const requests = pendingFetches();
    const opening = el.toggleAggregateRow(parent);
    requests[0].resolve(payload('first'));
    await opening;
    const page = (el as any).fetchAggregateChildren('hash', 1);
    const duplicate = (el as any).fetchAggregateChildren('hash', 1);
    expect(requests).toHaveLength(2);
    requests[1].resolve(payload('second'));
    await Promise.all([page, duplicate]);
    expect((el as any).expandedAggregates.hash.rows.map((r: any[]) => r[0])).toEqual(['first', 'second']);
  });

  test.each(['query', 'mode', 'disconnect'] as const)('retiring the result set retires expansions (%s)', async (retire) => {
    const { el, parent } = await patterns();
    const requests = pendingFetches();
    const opening = el.toggleAggregateRow(parent);
    const tx = deferredTransport();
    el.transport = tx as any;
    let replacement: Promise<void> | undefined;
    if (retire === 'query') replacement = el.fetchData('new-query', true);
    else if (retire === 'mode') { el.mode = 'sessions'; await el.updateComplete; }
    else el.remove();
    requests[0].resolve(payload('obsolete'));
    await opening;
    expect((el as any).expandedAggregates).toEqual({});
    if (replacement) { tx.settle(0, []); await replacement; }
  });
});

const sessions = async () => {
  const el = await mountList({ mode: 'sessions' } as any);
  (el as any).spanListTree = [{ ...row('session'), children: 2 }, row('other')];
  (el as any).updateVisibleItems();
  return el;
};
const sessionPayload = (id: string) => {
  const page = logPage([id]);
  return { rows: page.logsData, colIdxMap: page.colIdxMap, traces: page.traces };
};
const sessionIds = (el: any) => el.spanListTree.map((r: any) => r.id);

describe('session expansion ownership', () => {
  test.each(['success', 'failure'] as const)('a closed request cannot settle a reopened session (%s)', async (outcome) => {
    const el: any = await sessions();
    const requests = pendingFetches();
    const toast = vi.spyOn(el, 'showErrorToast');
    vi.spyOn(console, 'warn').mockImplementation(() => {});
    const old = el.expandSessionTrace('session');
    await el.expandSessionTrace('session');
    const current = el.expandSessionTrace('session');
    if (outcome === 'success') requests[0].resolve(sessionPayload('obsolete'));
    else requests[0].reject(new Error('obsolete failure'));
    await old;
    expect(sessionIds(el)).toEqual(['session', 'other']);
    expect(el.sessionExpansions.session?.kind).toBe('loading');
    expect(toast).not.toHaveBeenCalled();
    requests[1].resolve(sessionPayload('current'));
    await current;
    expect(sessionIds(el)).toEqual(['session', 'current', 'other']);
    expect(el.sessionExpansions.session?.kind).toBe('ready');
  });

  test('collapsing during a fetch keeps late children out of the visible tree', async () => {
    const el: any = await sessions();
    const requests = pendingFetches();
    const opening = el.expandSessionTrace('session');
    await el.expandSessionTrace('session');
    requests[0].resolve(sessionPayload('obsolete'));
    await opening;
    expect(sessionIds(el)).toEqual(['session', 'other']);
    expect(el.spanListTree[0].expanded).toBe(false);
  });

  test('children follow their parent when rows arrive during the request', async () => {
    const el: any = await sessions();
    const requests = pendingFetches();
    const opening = el.expandSessionTrace('session');
    el.spanListTree.unshift(row('new-session'));
    requests[0].resolve(sessionPayload('child'));
    await opening;
    expect(sessionIds(el)).toEqual(['new-session', 'session', 'child', 'other']);
  });

  test.each(['query', 'mode', 'disconnect'] as const)('retiring the result set retires session requests (%s)', async (retire) => {
    const el: any = await sessions();
    const requests = pendingFetches();
    const opening = el.expandSessionTrace('session');
    const tx = deferredTransport();
    el.transport = tx;
    let replacement: Promise<void> | undefined;
    if (retire === 'query') replacement = el.fetchData('new-query', true);
    else if (retire === 'mode') { el.mode = 'logs'; await el.updateComplete; }
    else el.remove();
    requests[0].resolve(sessionPayload('obsolete'));
    await opening;
    expect(sessionIds(el)).not.toContain('obsolete');
    expect(el.sessionExpansions.session?.kind).toBeUndefined();
    if (replacement) { tx.settle(0, []); await replacement; }
  });
});

describe('expansion boundaries during refresh', () => {
  test('a successful replacement retires expansions opened on the outgoing rows', async () => {
    const el: any = await sessions();
    const tx = deferredTransport();
    el.transport = tx;
    const replacement = el.fetchData('new-query', true);
    const requests = pendingFetches();
    const opening = el.expandSessionTrace('session');
    tx.settle(0, [row('session')]);
    await replacement;
    requests[0].resolve(sessionPayload('obsolete'));
    await opening;
    expect(sessionIds(el)).toEqual(['session']);
  });

  test.each([true, false])('background refresh preserves only expansions whose roots remain (%s)', async (retained) => {
    const el: any = await sessions();
    const requests = pendingFetches();
    const opening = el.expandSessionTrace('session');
    const tx = deferredTransport();
    el.transport = tx;
    const refresh = el.fetchData('refresh', true, false, false, false, 'auto-refresh');
    tx.settle(0, retained ? [row('other'), row('session')] : []);
    await refresh;
    requests[0].resolve(sessionPayload('child'));
    await opening;
    expect(sessionIds(el)).toEqual(retained ? ['other', 'session', 'child'] : []);
    expect(el.sessionExpansions.session?.kind).toBe(retained ? 'ready' : undefined);
    if (retained) expect(el.spanListTree[1]).toMatchObject({ expanded: true, children: 1 });
  });

  test('collapsing a session retires pending descendant expansions too', async () => {
    const el: any = await sessions();
    const requests = pendingFetches();
    const opening = el.expandSessionTrace('session');
    requests[0].resolve(sessionPayload('child'));
    await opening;
    const nested = el.expandSessionTrace('child');
    await el.expandSessionTrace('session');
    requests[1].resolve(sessionPayload('grandchild'));
    await nested;
    expect(sessionIds(el)).not.toContain('grandchild');
    expect(el.sessionExpansions.child).toBeUndefined();
  });
});
