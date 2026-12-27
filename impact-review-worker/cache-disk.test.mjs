import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { test } from 'node:test';
import { chmod, mkdtemp, open, readFile, rm, stat, utimes, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { cloneCheckpoint, cloneDisk, publishDisk } from './cache-disk.mjs';

async function privateClone(t, base, path, options) {
  try { return await cloneDisk(base, path, options); }
  catch (error) {
    if (process.env.PROOF_CACHE_TEST_DIR || !['ENOSYS', 'ENOTSUP', 'EXDEV'].includes(error.code)) throw error;
    t.skip('requires reflinks');
  }
}

test('overlapping cache users see private generations and a stale writer cannot replace the winner', async t => {
  const root = await mkdtemp(join(tmpdir(), 'disk-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const file = join(root, 'cache.ext4');
  await writeFile(file, 'original', { mode: 0o400 });
  await utimes(file, 1000, 1000);
  const a = await privateClone(t, file, join(root, 'a'));
  if (!a) return;
  const b = await cloneDisk(file, join(root, 'b'));
  assert.equal((await stat(file)).mtimeMs, 1000000);
  await writeFile(a.path, 'new');
  // A private checkpoint can resume its own output before any trusted generation is promoted.
  const saved = join(root, 'checkpoint');
  assert.equal(await publishDisk({ path: a.path, base: saved, retain: true }), true);
  const resumed = await cloneDisk(file, join(root, 'resumed'), { source: saved });
  assert.equal(await readFile(resumed.path, 'utf8'), 'new');
  assert.equal(await readFile(file, 'utf8'), 'original');
  assert.equal(await readFile(b.path, 'utf8'), 'original');
  assert.equal(await publishDisk(a), true);
  assert.equal(await publishDisk(b), false);
  assert.equal(await readFile(file, 'utf8'), 'new');
  assert.equal((await stat(file)).mode & 0o777, 0o400);
});

test('a writable preparation clone keeps guest data and drops the old checkpoint trailer', async t => {
  try { execFileSync('qemu-img', ['--version']); }
  catch (error) { if (error.code === 'ENOENT') return t.skip('requires qemu-img'); throw error; }
  const { VmCheckpoint } = await import('@earendil-works/gondolin');
  const root = await mkdtemp(join(tmpdir(), 'checkpoint-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const base = join(root, 'base'), copy = join(root, 'private');
  execFileSync('qemu-img', ['create', '-q', '-f', 'qcow2', base, '8M']);
  execFileSync('qemu-io', ['-f', 'qcow2', '-c', 'write -P 42 0 4k', base]);
  const image = await readFile(base);
  VmCheckpoint.writeTrailer(base, { version: 1, guestAssetBuildId: 'original' });
  await chmod(base, 0o444);
  const original = await readFile(base);
  const cloned = await cloneCheckpoint(base, copy);
  if (!cloned && !process.env.PROOF_CACHE_TEST_DIR && process.platform !== 'darwin') return t.skip('requires reflinks');
  assert.equal(cloned, true);
  assert.deepEqual(await readFile(copy), image);
  execFileSync('qemu-io', ['-f', 'qcow2', '-c', 'write -P 7 0 4k', copy]);
  assert.deepEqual(await readFile(base), original);
  assert.equal((await stat(base)).mode & 0o777, 0o444);
});

for (const size of [16, 32]) test(`a new ${size} GiB cache disk is sparse and formatted as ext4`, async t => {
  const root = await mkdtemp(join(tmpdir(), 'disk-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const disk = await cloneDisk(join(root, 'cache.ext4'), join(root, 'run'), { large: size === 32 }).catch(error => {
    if (error.code !== 'ENOENT') throw error;
  });
  if (!disk) return t.skip('requires mkfs.ext4');
  const fd = await open(disk.path);
  try {
    const info = await fd.stat();
    assert.equal(info.size, size * 1024 ** 3);
    assert.equal(disk.grow, false);
    assert.ok(info.blocks * 512 < 256 * 1024 ** 2);
    const { buffer } = await fd.read(Buffer.alloc(2), 0, 2, 1080);
    assert.equal(buffer.readUInt16LE(), 0xef53);
  } finally { await fd.close(); }
  if (size === 16) {
    await chmod(disk.path, 0o400);
    const copy = await privateClone(t, disk.path, join(root, 'large'), { large: true });
    if (!copy) return;
    assert.equal(copy.grow, true);
    assert.equal((await stat(copy.path)).size, 32 * 1024 ** 3);
    assert.equal((await stat(disk.path)).size, 16 * 1024 ** 3);
  }
});

test('a grown checkpoint can be cloned again without exceeding its limit', async t => {
  const root = await mkdtemp(join(tmpdir(), 'grown-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const base = join(root, 'cache.ext4'), limit = 32 * 1024 ** 3;
  const file = await open(base, 'wx', 0o400);
  try {
    await file.truncate(limit + 1);
    await assert.rejects(cloneDisk(base, join(root, 'too-big')), /Invalid cache base/);
    await file.truncate(limit);
  } finally { await file.close(); }
  const copy = await privateClone(t, base, join(root, 'private'));
  if (!copy) return;
  assert.equal((await stat(copy.path)).size, limit);
  assert.equal(copy.grow, false);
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
