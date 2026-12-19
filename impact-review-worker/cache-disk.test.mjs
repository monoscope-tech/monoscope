import assert from 'node:assert/strict';
import { test } from 'node:test';
import { mkdtemp, open, readFile, rm, stat, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { cloneDisk, publishDisk } from './cache-disk.mjs';

test('overlapping cache users see private generations and a stale writer cannot replace the winner', async t => {
  const root = await mkdtemp(join(tmpdir(), 'disk-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const file = join(root, 'cache.ext4');
  await writeFile(file, 'original', { mode: 0o400 });
  const a = await cloneDisk(file, join(root, 'a')).catch(error => {
    if (!['ENOSYS', 'ENOTSUP', 'EXDEV'].includes(error.code)) throw error;
  });
  if (!a) return t.skip('requires reflinks');
  const b = await cloneDisk(file, join(root, 'b'));
  await writeFile(a.path, 'new');
  // A private checkpoint can resume its own output before any trusted generation is promoted.
  const saved = join(root, 'checkpoint');
  assert.equal(await publishDisk({ path: a.path, base: saved, retain: true }), true);
  const resumed = await cloneDisk(file, join(root, 'resumed'), saved);
  assert.equal(await readFile(resumed.path, 'utf8'), 'new');
  assert.equal(await readFile(file, 'utf8'), 'original');
  assert.equal(await readFile(b.path, 'utf8'), 'original');
  assert.equal(await publishDisk(a), true);
  assert.equal(await publishDisk(b), false);
  assert.equal(await readFile(file, 'utf8'), 'new');
  assert.equal((await stat(file)).mode & 0o777, 0o400);
});

test('a new sparse disk has a hard virtual limit and an ext4 filesystem', async t => {
  const root = await mkdtemp(join(tmpdir(), 'disk-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const disk = await cloneDisk(join(root, 'cache.ext4'), join(root, 'run')).catch(error => {
    if (error.code !== 'ENOENT') throw error;
  });
  if (!disk) return t.skip('requires mkfs.ext4');
  const fd = await open(disk.path);
  try {
    const info = await fd.stat();
    assert.equal(info.size, 16 * 1024 ** 3);
    assert.ok(info.blocks * 512 < 256 * 1024 ** 2);
    const { buffer } = await fd.read(Buffer.alloc(2), 0, 2, 1080);
    assert.equal(buffer.readUInt16LE(), 0xef53);
  } finally { await fd.close(); }
});

test('publication crosses separate scratch and repository bind mounts', async t => {
  if (!process.env.PROOF_CACHE_TEST_DIR) return t.skip('requires a second mount on the same reflink filesystem');
  const root = await mkdtemp(join(process.env.PROOF_CACHE_TEST_DIR, 'repo-'));
  const temp = await mkdtemp(join(tmpdir(), 'scratch-'));
  t.after(() => Promise.all([root, temp].map(path => rm(path, { recursive: true, force: true }))));
  const base = join(root, 'disk'), path = join(temp, 'disk');
  await writeFile(path, 'clean');
  assert.equal(await publishDisk({ base, path }), true);
  assert.equal(await readFile(base, 'utf8'), 'clean');
});
