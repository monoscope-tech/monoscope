import { afterEach, beforeEach, expect, test, vi } from 'vitest';

const { workers, FakeWorker } = vi.hoisted(() => {
  const workers: FakeWorker[] = [];
  class FakeWorker {
    messages: { id: number; op: string }[] = [];
    terminated = false;
    onmessage?: (event: { data: { id: number; value: unknown } }) => void;
    onerror?: () => void;
    constructor() { workers.push(this); }
    postMessage(message: { id: number; op: string }) { this.messages.push(message); }
    terminate() { this.terminated = true; }
    reply(value: unknown) { this.onmessage?.({ data: { id: this.messages.at(-1)!.id, value } }); }
  }
  return { workers, FakeWorker };
});
vi.mock('../src/query-editor/completion-worker?worker', () => ({ default: FakeWorker }));
import { SchemaManager } from '../src/query-editor/schema-manager';

beforeEach(() => { workers.length = 0; vi.stubGlobal('Worker', FakeWorker); });
afterEach(() => vi.unstubAllGlobals());

test('an obsolete completion worker error cannot reject replacement requests', async () => {
  const manager = new SchemaManager();
  manager.acquire(1);
  const oldResult = manager.resolveValues('spans', 'service');
  const rejected = expect(oldResult).rejects.toThrow('Editor disconnected');
  const old = workers[0];
  manager.release(1);
  await rejected;
  manager.acquire(2);
  const currentResult = manager.resolveValues('spans', 'service');
  const current = workers[1];
  const outcome = currentResult.catch(error => error);
  old.onerror?.();
  expect(current.terminated).toBe(false);
  current.reply(['current-service']);
  expect(await outcome).toEqual(['current-service']);
  manager.release(2);
});

test('a released schema load cannot delete a replacement load from the coalescer', async () => {
  const manager = new SchemaManager();
  manager.acquire(1);
  const obsolete = manager.load('spans', '/schema', 'project');
  const rejected = expect(obsolete).rejects.toThrow('Editor disconnected');
  manager.release(1);
  manager.acquire(2);
  const current = manager.load('spans', '/schema', 'project');
  await rejected;
  const duplicate = manager.load('spans', '/schema', 'project');
  expect(workers[1].messages.filter(m => m.op === 'load')).toHaveLength(1);
  workers[1].reply({ fields: { service: { type: 'string' } } });
  await Promise.all([current, duplicate]);
  expect(manager.getSchemaData('spans', 'project')?.fields).toHaveProperty('service');
  manager.release(2);
});

test('a failed worker can reload schema, while a released successful load cannot populate the cache', async () => {
  const manager = new SchemaManager();
  manager.acquire(1);
  const failed = manager.load('spans', '/schema', 'project');
  const rejected = expect(failed).rejects.toThrow('Completion worker failed');
  workers[0].onerror?.();
  await rejected;
  const retry = manager.load('spans', '/schema', 'project');
  workers[1].reply({ fields: { obsolete: { type: 'string' } } });
  manager.release(1);
  await retry;
  expect(manager.getSchemaData('spans', 'project')).toBeUndefined();
  manager.acquire(2);
  const current = manager.load('spans', '/schema', 'project');
  workers[2].reply({ fields: { current: { type: 'string' } } });
  await current;
  expect(manager.getSchemaData('spans', 'project')?.fields).toHaveProperty('current');
  manager.release(2);
});
