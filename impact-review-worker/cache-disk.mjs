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
export async function cloneDisk(base, path) {
  const inode = await generation(base);
  if (inode !== undefined) {
    if (process.platform === 'darwin') await exec('cp', ['-c', base, path]);
    else await copyFile(base, path, constants.COPYFILE_EXCL | constants.COPYFILE_FICLONE_FORCE);
    await chmod(path, 0o600);
    await utimes(base, new Date(), new Date());
  } else {
    const file = await open(path, 'wx', 0o600);
    try { await file.truncate(capacity); } finally { await file.close(); }
    await exec('mkfs.ext4', ['-q', '-F', '-m', '0', '-L', 'proof-cache', path]);
  }
  return { base, path, inode };
}

// Called under the repository lock only after QEMU exits. A sibling may have published while we built.
export async function publishDisk({ base, path, inode }) {
  if (await generation(base) !== inode) return false;
  await chmod(path, 0o400);
  const fd = await open(path);
  try { await fd.sync(); } finally { await fd.close(); }
  try { await rename(path, base); }
  catch (error) {
    if (error.code !== 'EXDEV') throw error;
    // The two XFS bind mounts allow reflinks but reject rename across mount points.
    const stage = await mkdtemp(join(dirname(base), '.publish-'));
    try {
      const file = join(stage, 'disk');
      await copyFile(path, file, constants.COPYFILE_EXCL | constants.COPYFILE_FICLONE_FORCE);
      await rename(file, base);
    } finally { await rm(stage, { recursive: true, force: true }); }
  }
  return true;
}
