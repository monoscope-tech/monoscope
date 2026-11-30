import { afterEach, expect, test, vi } from 'vitest';
import type { Request } from '../src/query-editor/completion-worker';

afterEach(() => vi.unstubAllGlobals());

test('an obsolete failed schema load cannot retire its replacement; a current failure can be retried', async () => {
  const old = Promise.withResolvers<Response>();
  const current = Promise.withResolvers<void>();
  const schema = { fields: { current: { type: 'string' } } };
  const fetch = vi.fn().mockReturnValueOnce(old.promise).mockImplementation(() => current.promise.then(() => Response.json(schema)));
  const posted = vi.fn();
  vi.stubGlobal('fetch', fetch);
  vi.stubGlobal('postMessage', posted);
  vi.stubGlobal('onmessage', null);
  await import('../src/query-editor/completion-worker');
  const send = (data: Request) => window.onmessage!(new MessageEvent('message', { data }));
  const key = 'project:spans';
  send({ op: 'load', id: 1, key, url: '/obsolete' });
  send({ op: 'schema', id: 2, key, data: { fields: {} } });
  send({ op: 'load', id: 3, key, url: '/current' });
  old.reject(new Error('obsolete request failed'));
  await vi.waitFor(() => expect(posted).toHaveBeenCalledWith({ id: 1, error: 'Error: obsolete request failed' }));
  send({ op: 'load', id: 4, key, url: '/current' });
  current.resolve();
  await vi.waitFor(() => {
    for (const id of [3, 4]) expect(posted).toHaveBeenCalledWith({ id, value: schema });
  });
  expect(fetch).toHaveBeenCalledTimes(2);

  send({ op: 'schema', id: 5, key, data: { fields: {} } });
  const failed = Promise.withResolvers<Response>();
  fetch.mockReturnValueOnce(failed.promise);
  send({ op: 'load', id: 6, key, url: '/current' });
  failed.reject(new Error('current request failed'));
  await vi.waitFor(() => expect(posted).toHaveBeenCalledWith({ id: 6, error: 'Error: current request failed' }));
  send({ op: 'load', id: 7, key, url: '/current' });
  await vi.waitFor(() => expect(posted).toHaveBeenCalledWith({ id: 7, value: schema }));
  expect(fetch).toHaveBeenCalledTimes(4);
});
