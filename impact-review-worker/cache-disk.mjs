import { execFile } from 'node:child_process';
import { constants } from 'node:fs';
import { chmod, copyFile, lstat, mkdtemp, open, rename, rm, truncate, utimes } from 'node:fs/promises';
import { dirname, join } from 'node:path';
import { promisify } from 'node:util';

const exec = promisify(execFile);
const capacity = 16 * 1024 ** 3, limit = 2 * capacity;

async function generation(base) {
  const info = await lstat(base, { bigint: true }).catch(error => {
    if (error.code !== 'ENOENT') throw error;
  });
  if (!info) return;
  if (!info.isFile() || (info.mode & 0o222n) || (info.size > capacity && info.size !== BigInt(limit))) throw new Error('Invalid cache base');
  return info;
}

// The scratch and cache mounts share one reflink-enabled XFS volume. Never fall back to a full copy.
async function reflink(source, path) {
  if (process.platform === 'darwin') await exec('cp', ['-c', source, path]);
  else await copyFile(source, path, constants.COPYFILE_EXCL | constants.COPYFILE_FICLONE_FORCE);
}

// Only for verified, raw-backed preparation ancestors. Strip the old SDK
// trailer from the private disk before QEMU writes and the SDK appends a new one.
export async function cloneCheckpoint(source, path) {
  try { await reflink(source, path); }
  catch (error) {
    if (['EXDEV', 'ENOSYS', 'ENOTSUP', 'EINVAL'].includes(error.code)) return false;
    throw error;
  }
  const { stdout } = await exec('qemu-img', ['check', '-f', 'qcow2', '--output=json', path]);
  const end = JSON.parse(stdout)['image-end-offset'];
  if (!Number.isSafeInteger(end) || end <= 0 || end >= (await lstat(path)).size) return false;
  await chmod(path, 0o600);
  await truncate(path, end);
  return true;
}

export async function cloneDisk(base, path, { source, sticky, large } = {}) {
  const prior = await generation(base);
  const origin = source ? await generation(source) : prior;
  if (source && !origin) throw new Error('Missing checkpoint cache');
  // Expanding the private clone keeps compiled dependencies while making room for the next link.
  const grow = origin?.size === BigInt(capacity) && (large || origin.blocks * 512n >= BigInt(3 * capacity / 4));
  if (origin) {
    await reflink(source ?? base, path);
    await chmod(path, 0o600);
    if (grow) await truncate(path, limit);
    // Checkpoint mtimes are part of their immutable lease. Only the sticky volume ages by mtime.
    if (sticky && !source) await utimes(base, new Date(), new Date());
  } else {
    const file = await open(path, 'wx', 0o600);
    try { await file.truncate(large ? limit : capacity); } finally { await file.close(); }
    // The exclusive create and truncate guarantee zeroes without allocating the journal.
    await exec('mkfs.ext4', ['-q', '-F', '-m', '0', '-E', 'assume_storage_prezeroed=1', '-L', 'proof-cache', path]);
  }
  return { base, path, inode: prior?.ino, hit: !!origin, grow };
}

// Called under the repository lock only after QEMU exits. A sibling may have published while we built.
export async function publishDisk({ base, path, inode, retain }) {
  if ((await generation(base))?.ino !== inode) return false;
  await chmod(path, 0o400);
  const fd = await open(path);
  try { await fd.sync(); } finally { await fd.close(); }
  if (!retain) {
    try { await rename(path, base); return true; }
    catch (error) { if (error.code !== 'EXDEV') throw error; }
  }
  // Separate bind mounts reject rename. A prepared disk also stays available for trusted promotion.
  const stage = await mkdtemp(join(dirname(base), '.publish-'));
  try {
    const file = join(stage, 'disk');
    await reflink(path, file);
    await rename(file, base);
  } finally { await rm(stage, { recursive: true, force: true }); }
  return true;
}
