#!/usr/bin/env node
// SDK bridge only. Haskell selects commands, paths, resources and cache publication;
// image resolution preserves builds used by pending creation and retained checkpoints.
import { cloneCheckpoint, cloneDisk, publishDisk } from './cache-disk.mjs';
import { jsonLines } from './jsonl.mjs';
import { park, wake } from './standby.mjs';
import { documentCache } from './egress.mjs';
import { homedir } from 'node:os';
import { execFileSync } from 'node:child_process';
import { chmodSync, closeSync, constants, copyFileSync, existsSync, openSync, readSync, mkdtempSync, readFileSync, realpathSync, rmSync, statSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, dirname, join } from 'node:path';
import { open } from 'node:fs/promises';
import { DEFAULT_GUEST_TMPFS, RealFSProvider, ReadonlyProvider, VM, VmCheckpoint, createHttpHooks, importImageFromDirectory, resolveImageSelector } from '@earendil-works/gondolin';
// Guests run pull request code, so they reach only package registries and GitHub, only to read: GET
// and HEAD with a fixed User-Agent, plus git's upload-pack POST so git dependencies fetch. GitHub is an
// accepted risk (2026-11-19): a repository's traffic insights list the paths its visitors fetched, so
// that code could exfiltrate source through crafted URLs; without it no git-pinned dependency builds.
// mise installs services and toolchains on demand: its version index, GitHub release assets (where
// release downloads redirect), Sigstore's trust root to verify their attestations, and conda-forge.
// Yarn classic lockfiles resolve every package from registry.yarnpkg.com, and corepack fetches yarn 1 there.
const allowedHosts = ['deb.debian.org', 'security.debian.org', 'registry.npmjs.org', 'pypi.org', 'files.pythonhosted.org', 'index.crates.io', 'static.crates.io', 'static.rust-lang.org', 'proxy.golang.org', 'sum.golang.org', 'hackage.haskell.org', 'www.stackage.org', 'downloads.haskell.org', 'get-ghcup.haskell.org', 'nodejs.org', 'repo.maven.apache.org', 'repo1.maven.org', 'rubygems.org', 'index.rubygems.org', 'raw.githubusercontent.com', 'github.com', 'codeload.github.com', 'objects.githubusercontent.com', 'release-assets.githubusercontent.com', 'mise-versions.jdx.dev', 'tuf-repo-cdn.sigstore.dev', 'conda.anaconda.org', 'repo.yarnpkg.com', 'registry.yarnpkg.com'];
// ghcup's release metadata is the only GitHub content a guest may read.
const readOnly = (request) => {
  const { host, pathname } = new URL(request.url);
  const read = ['GET', 'HEAD'].includes(request.method) || (request.method === 'POST' && host === 'github.com' && pathname.endsWith('/git-upload-pack'));
  return read && (host !== 'raw.githubusercontent.com' || pathname.startsWith('/haskell/ghcup-metadata/'));
};
// A hook's own fetch skips the proxy's host check, so the document cache applies it first.
const documents = documentCache(join(process.env.XDG_CACHE_HOME ?? join(homedir(), '.cache'), 'monoscope-egress'),
  (request) => allowedHosts.includes(new URL(request.url).hostname) && readOnly(request));
const { httpHooks } = createHttpHooks({
  allowedHosts,
  isRequestAllowed: readOnly,
  // The proxy decodes gzip and br for the guest but passes zstd through without its content-encoding
  // header, so a client offering zstd (mise) reads compressed bytes as JSON.
  onRequest: async (request) => {
    const headers = new Headers(request.headers);
    headers.set('user-agent', 'monoscope-sandbox');
    headers.set('accept-encoding', 'gzip, br');
    const rewritten = new Request(request, { headers });
    return (await documents(rewritten)) ?? rewritten;
  },
});
// A private head can move between leases of this same parent.
const headParent = '../baseline.qcow2';
// Only the host selects ancestors. Never walk a chain supplied by an archive.
function backing(path, image, parent) {
  if (realpathSync(path) !== path) throw new Error('Non-canonical disk');
  // Reject the external data file feature before qemu-img can open it (qcow2 v3, incompatible bit 2).
  const fd = openSync(path, constants.O_RDONLY | constants.O_NOFOLLOW), header = Buffer.alloc(80);
  try {
    if (readSync(fd, header) !== 80 || header.readUInt32BE(0) !== 0x514649fb || header.readUInt32BE(4) !== 3 || (header[79] & 4)) throw new Error('Invalid qcow2');
  } finally { closeSync(fd); }
  const data = VmCheckpoint.load(path).toJSON();
  if (data.guestAssetBuildId !== image.buildId) throw new Error('Wrong guest build');
  const info = JSON.parse(execFileSync('qemu-img', ['info', '-f', 'qcow2', '--output=json', path]));
  const file = info['backing-filename'], format = info['backing-filename-format'];
  if (parent && format === 'qcow2' && (file === parent || (file === headParent && join(dirname(path), file) === parent))) {
    if (backing(parent, image).relocated) throw new Error('Moved head parent');
    return { data, thin: true };
  }
  const root = join(image.dir, 'rootfs.ext4');
  if (format !== 'raw' || realpathSync(root) !== root) throw new Error('Invalid root');
  if (file === root) return { data };
  // Only accept the standard object path for this build on a former host. Never open it.
  if (!file?.startsWith('/') || file.split('/').includes('..') || !file.endsWith(`/objects/${image.buildId}/rootfs.ext4`)) throw new Error('Invalid backing');
  return { data, relocated: true };
}

let vm, delta, temporary, resolved, cache, clean, preparing, standby;
delete process.env.PROOF_STANDBY_DIR;
delete process.env.PROOF_STANDBY_MB;
delete process.env.PROOF_CACHE_DISK;
async function attach({ memoryMiB }, base, source) {
  if (process.env.PROOF_CACHE_DRIVES !== '1' || cache) return;
  try {
    cache = await cloneDisk(base, join(dirname(scratch()), 'cache.ext4'), { source, sticky: !!preparing, large: memoryMiB === 12288 });
    process.env.PROOF_CACHE_DISK = cache.path.replaceAll(',', ',,');
  } catch (error) {
    console.error('cache disk unavailable', error.code);
  }
}
function scratch() {
  temporary ??= mkdtempSync(join(tmpdir(), 'proof-disk-'));
  return join(temporary, 'resume.qcow2');
}
const controller = new AbortController();
const abort = () => { controller.abort(); void vm?.close().catch(() => {}); process.stdin.destroy(); };
for (const signal of ['SIGTERM', 'SIGINT']) process.once(signal, abort);
process.stdin.once('end', abort);
process.stdout.once('error', abort);
try {
  for await (const line of jsonLines(process.stdin, 16 * 1024 * 1024)) {
    const { tag, contents } = JSON.parse(line);
    let result = [];
    try {
      if (standby === 'parked' && tag !== 'Wake' && tag !== 'Close') throw new Error('Guest parked');
      switch (tag) {
        case 'Preboot':
          if (standby || vm || preparing) throw new Error('Invalid standby');
          result = process.platform === 'linux' && process.arch === 'x64' && process.env.PROOF_CACHE_DRIVES === '1' &&
            existsSync('/dev/kvm') && existsSync('/usr/local/libexec/qemu-seccomp/wrapper');
          standby = result ? 'armed' : 'disabled';
          break;
        case 'Park':
          if (standby !== 'armed' || !vm) throw new Error('Invalid park');
          await park(temporary, controller.signal);
          standby = 'parked';
          break;
        case 'Wake':
          if (standby !== 'parked') throw new Error('Invalid wake');
          await wake(temporary, vm, controller.signal);
          standby = 'used';
          break;
        case 'Resolve': {
          const selected = resolveImageSelector(contents);
          const image = selected.source === 'path' ? importImageFromDirectory(selected.assetDir) : selected;
          resolved = { dir: image.assetDir, buildId: image.buildId };
          result = { assetDir: image.assetDir, buildId: image.buildId }; break;
        }
        case 'AttachCache':
          if (vm || standby || preparing) throw new Error('Already running');
          preparing = contents;
          break;
        case 'PublishCache':
          result = !!clean && await publishDisk(cache).catch(() => false);
          break;
        case 'BuildHead':
        case 'ResumeHead':
        case 'Resume':
        case 'Create': {
          const started = performance.now();
          let profile, overlayStart;
          const snapshot = tag === 'Create' ? undefined : contents[1];
          const config = snapshot ? contents[0] : contents;
          if (vm || config.isolation !== 'registry_cow') throw new Error('Invalid sandbox transition');
          if (standby === 'armed') {
            if (tag === 'BuildHead' || config.memoryMiB !== 6144) throw new Error('Invalid standby shape');
            process.env.PROOF_STANDBY_DIR = dirname(scratch());
            process.env.PROOF_STANDBY_MB = String(config.memoryMiB);
          }
          if (preparing) await attach(config, ...preparing);
          const options = { sessionLabel: 'monoscope-native-workspace', cpus: config.cpus, memory: `${config.memoryMiB}M`,
            sandbox: { imagePath: config.imagePath, netEnabled: true,
              ...(process.arch === 'x64' && { append: 'console=ttyS0 initramfs_async=1 quiet' }) }, httpHooks, rootfs: { mode: 'cow', size: '64G' },
            tmpfs: Object.fromEntries(Object.entries(DEFAULT_GUEST_TMPFS).filter(([path]) => path !== '/root')),
            vfs: { mounts: Object.fromEntries(Object.entries(config.mounts).map(([guest, host]) => [guest, new ReadonlyProvider(new RealFSProvider(host))])) } };
          if (!snapshot) vm = await VM.create(options);
          else {
            const dir = config.imagePath, { buildId } = JSON.parse(readFileSync(join(dir, 'manifest.json')));
            const { data, thin, relocated } = backing(snapshot, { dir, buildId }, tag === 'ResumeHead' && contents[2]);
            const validated = performance.now();
            const diskBase = join(dirname(snapshot), 'cache.ext4');
            if (existsSync(diskBase)) await attach(config, diskBase);
            overlayStart = performance.now();
            if (tag !== 'BuildHead') {
              result = 0;
              profile = { backingMs: validated - started, cacheMs: overlayStart - validated, cacheAttached: !!cache,
                checkpointBytes: statSync(snapshot).blocks * 512 };
            }
            const fromDisk = disk => {
              Object.assign(options.sandbox, { rootDiskPath: disk, rootDiskFormat: 'qcow2', rootDiskReadOnly: false });
              return VM.create(options);
            };
            if (relocated) {
              try { copyFileSync(snapshot, scratch(), constants.COPYFILE_FICLONE_FORCE); }
              catch (error) {
                if (!['EXDEV', 'ENOSYS', 'ENOTSUP', 'EINVAL'].includes(error.code)) throw error;
                copyFileSync(snapshot, scratch());
                if (tag !== 'BuildHead') result = statSync(snapshot).size;
              }
              chmodSync(scratch(), 0o600);
              vm = await VmCheckpoint.load(scratch()).resume(options);
            } else if (thin || tag === 'BuildHead') {
              const disk = thin ? scratch() : contents[2];
              const base = !thin && join(dirname(disk), headParent) === snapshot ? headParent : snapshot;
              execFileSync('qemu-img', ['create', '-q', '-f', 'qcow2', '-F', 'qcow2', '-b', base, disk]);
              if (!thin) delta = { disk, data };
              vm = await fromDisk(disk);
            } else if (preparing && tag === 'Resume' && process.platform === 'linux' && data.createdWithVmm === 'qemu' &&
                       data.compatibleVmm?.includes('qemu') && await cloneCheckpoint(snapshot, scratch())) {
              vm = await fromDisk(scratch());
            } else vm = await VmCheckpoint.load(snapshot).resume(options);
          }
          controller.signal.throwIfAborted();
          const boot = performance.now();
          await vm.start();
          if (cache?.grow) {
            const resize = "grep -qs '^/dev/vdb /cache ext4 ' /proc/mounts && exec /usr/sbin/resize2fs /dev/vdb";
            if ((await vm.exec(['/bin/sh', '-c', resize], {signal: controller.signal})).exitCode !== 0) throw new Error('Cannot expand guest cache');
          }
          if (profile) result = { copied: result, profile: { ...profile, overlayMs: boot - overlayStart, bootMs: performance.now() - boot } };
          break;
        }
        case 'GetIdentity': result = vm.id; break;
        case 'ExecuteLogged': {
          const { command, path, limitBytes, overflow } = contents;
          const log = await open(path, constants.O_WRONLY | constants.O_NOFOLLOW | constants.O_NONBLOCK);
          try {
            if (!(await log.stat()).isFile()) throw new Error('Invalid log');
            const execution = vm.exec(command.argv, { cwd: command.cwd ?? undefined, signal: controller.signal, stdout: 'pipe', stderr: 'pipe' });
            void execution.catch(() => {});
            let bytes = 0, limited = false;
            for await (const chunk of execution.output()) {
              if (bytes + chunk.data.length > limitBytes && overflow !== 'discard_output') { limited = true; await vm.close(); break; }
              const kept = chunk.data.subarray(0, limitBytes - bytes);
              if (kept.length) { await log.writeFile(kept); bytes += kept.length; }
            }
            if (limited) result = { tag: 'LogLimit' };
            else result = { tag: 'Exited', contents: (await execution).exitCode };
          } finally { try { if (overflow !== 'discard_output') await log.sync(); } finally { await log.close(); } }
          break;
        }
        case 'Execute': {
          const execution = vm.exec(contents.argv, { cwd: contents.cwd ?? undefined, signal: controller.signal, stdout: contents.quiet ? 'ignore' : 'pipe', stderr: contents.quiet ? 'ignore' : 'pipe' });
          const chunks = [], errors = []; let bytes = 0;
          if (!contents.quiet) for await (const chunk of execution.output()) {
            bytes += chunk.data.length;
            if (bytes > 512 * 1024) throw new Error('Sandbox output limit');
            (chunk.stream === 'stdout' ? chunks : errors).push(chunk.data);
          }
          // stderr says why a step failed; callers parse stdout alone.
          result = { exitCode: (await execution).exitCode, stdout: Buffer.concat(chunks).toString('utf8'), stderr: Buffer.concat(errors).toString('utf8').slice(-4096) }; break;
        }
        case 'CopyFile': {
          const file = await open(contents.source, constants.O_RDONLY | constants.O_NOFOLLOW | constants.O_NONBLOCK);
          try { if (!(await file.stat()).isFile()) throw new Error('Invalid source'); await vm.fs.writeFile(contents.destination, file.createReadStream({ autoClose: false }), { signal: controller.signal }); }
          finally { await file.close(); }
          break;
        }
        case 'InspectCheckpoint': result = backing(contents, resolved).data; break;
        case 'Checkpoint':
          if (cache && preparing) {
            clean = (await vm.exec(['/bin/sh', '-c', 'mountpoint -q /cache && test -f /run/proof-cache/clean && fstrim /cache && sync'])).exitCode === 0;
          }
          if (!delta) {
            result = (await vm.checkpoint(contents)).toJSON();
            if (cache) {
              result.cacheBytes = statSync(cache.path).blocks * 512;
              result.cacheHit = cache.hit;
            }
          } else {
            if (contents !== delta.disk || (await vm.exec(['/bin/sh', '-c', 'sync && sync'])).exitCode !== 0) throw new Error('Cannot flush head');
            await vm.close();
            result = { ...delta.data, createdAt: new Date().toISOString(), name: 'head', diskFile: basename(contents) };
            VmCheckpoint.writeTrailer(contents, result);
          }
          if (cache && !await publishDisk({ path: cache.path, retain: !!preparing, base: join(dirname(contents), 'cache.ext4') })) {
            throw new Error('Checkpoint cache already exists');
          }
          break;
        case 'Close': await vm?.close(); break;
        default: throw new Error('Unknown SDK command');
      }
      process.stdout.write(JSON.stringify({ Right: result }) + '\n');
      if (tag === 'Close') break;
    } catch {
      if (controller.signal.aborted) break;
      process.stdout.write(JSON.stringify({ Left: 'Sandbox operation failed' }) + '\n');
      if (tag !== 'Resolve' || vm) break;
    }
  }
} finally {
  process.stdin.destroy();
  try { await vm?.close(); } finally { if (temporary) rmSync(temporary, { recursive: true, force: true }); }
}
