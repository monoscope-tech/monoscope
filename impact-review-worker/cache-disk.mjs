import { execFile } from 'node:child_process';
import { constants } from 'node:fs';
import { chmod, copyFile, lstat, mkdtemp, open, rename, rm, utimes } from 'node:fs/promises';
import { dirname, join } from 'node:path';
import { promisify } from 'node:util';

const exec = promisify(execFile);
const capacity = 16 * 1024 ** 3;
async function generation(base) {
  const info = await lstat(base, { bigint: true }).catch(error => {
    if (error.code !== 'ENOENT') throw error;
  });
  if (!info) return;
  if (!info.isFile() || (info.mode & 0o222n) || info.size > capacity) throw new Error('Invalid cache base');
  return info.ino;
}

// The scratch and cache mounts share one reflink-enabled XFS volume. Never fall back to copying 16 GiB.
async function reflink(source, path) {
  if (process.platform === 'darwin') await exec('cp', ['-c', source, path]);
  else await copyFile(source, path, constants.COPYFILE_EXCL | constants.COPYFILE_FICLONE_FORCE);
}

export async function cloneDisk(base, path, source) {
  const inode = await generation(base);
  if (source && await generation(source) === undefined) throw new Error('Missing checkpoint cache');
  if (source || inode !== undefined) {
    await reflink(source ?? base, path);
    await chmod(path, 0o600);
    await utimes(source ?? base, new Date(), new Date());
  } else {
    const file = await open(path, 'wx', 0o600);
    try { await file.truncate(capacity); } finally { await file.close(); }
    await exec('mkfs.ext4', ['-q', '-F', '-m', '0', '-L', 'proof-cache', path]);
  }
  return { base, path, inode, hit: !!source || inode !== undefined };
}

// Called under the repository lock only after QEMU exits. A sibling may have published while we built.
export async function publishDisk({ base, path, inode, retain }) {
  if (await generation(base) !== inode) return false;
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
