// Inside the KVM worker image, on a private XFS /tmp. No customer repository or credentials.
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { chmodSync, mkdirSync, mkdtempSync, readFileSync, rmSync, statSync } from 'node:fs';
import { createInterface } from 'node:readline';
import { setTimeout as delay } from 'node:timers/promises';
import { fileURLToPath } from 'node:url';

const config = { imagePath: '/guest', cpus: 2, memoryMiB: 3072, isolation: 'registry_cow', mounts: {} };
const fixture = readFileSync(new URL('./benchmark.sh', import.meta.url), 'utf8');
const rounds = Number(process.argv[2] ?? 5);
assert(Number.isInteger(rounds) && rounds > 0 && rounds <= 10);

const standby = process.argv[3] === '--standby';
const preboot = standby || process.argv[3] === '--preboot';

async function measure(dir, side, {rotate, request} = {}) {
  const env = rotate ? {...process.env, XDG_CACHE_HOME: dir + '/new-ca'} : process.env;
  const bridge = spawn(process.execPath, [fileURLToPath(new URL('../sandbox.mjs', import.meta.url))], {env, stdio: ['pipe', 'pipe', 'inherit']});
  const replies = createInterface({input: bridge.stdout})[Symbol.asyncIterator]();
  async function rpc(tag, contents = []) {
    bridge.stdin.write(JSON.stringify({tag, contents}) + '\n');
    const reply = JSON.parse((await replies.next()).value);
    assert(!reply.Left, tag + ': ' + reply.Left);
    return reply.Right;
  }
  async function run(argv) {
    const result = await rpc('Execute', {argv, cwd: '/', quiet: false});
    assert.equal(result.exitCode, 0, result.stderr);
    return result.stdout.trim();
  }
  try {
    const base = dir + '/baseline.qcow2', head = dir + '/head/head.qcow2';
    const start = performance.now();
    const cold = side === 'cold';
    if (cold) await rpc('AttachCache', [dir + '/sticky.ext4', null]);
    const suspend = standby && request;
    if (suspend) assert.equal(await rpc('Preboot'), true);
    const resume = await rpc(...{
      cold: ['Create', config], change: ['BuildHead', [config, base, head]],
      head: ['ResumeHead', [config, head, base]], base: ['Resume', [config, base]],
    }[side]);
    const startMs = performance.now() - start;
    let boot, parkMs;
    if (suspend) {
      boot = await run(['/bin/cat', '/proc/sys/kernel/random/boot_id']);
      const startPark = performance.now();
      await rpc('Park');
      parkMs = performance.now() - startPark;
      await delay(8000);
    }
    const requested = suspend ? performance.now() : await request;
    if (suspend) await rpc('Wake');
    await run(['/bin/bash', '-c', 'mountpoint -q /cache && mountpoint -q /shared-cache']);
    const waitMs = request && performance.now() - requested;
    if (suspend) {
      assert.equal(await run(['/bin/cat', '/proc/sys/kernel/random/boot_id']), boot);
      const age = Date.now() / 1000 - Number(await run(['/bin/date', '+%s']));
      assert(Math.abs(age) < 2, 'guest clock stale after wake');
    }
    if (process.arch === 'x64') {
      const rtc = Number(await run(['/bin/cat', '/sys/class/rtc/rtc0/since_epoch']));
      assert(Math.abs(Date.now() / 1000 - rtc) < 5, 'microvm clock unavailable or stale');
    }
    const bundle = '/etc/ssl/certs/ca-certificates.crt';
    await run(['/usr/bin/openssl', 'verify', '-no-CApath', '-no-CAstore', '-CAfile', bundle, '/etc/gondolin/mitm/ca.crt']);
    const bundleTime = await run(['/usr/bin/stat', '-c', '%y', bundle]);
    const output = await run(['/usr/bin/setpriv', '--reuid=1000', '--regid=1000', '--clear-groups', '--no-new-privs', '--reset-env', '--', '/bin/bash', '-c', fixture, 'bench', side]);
    if (cold || side === 'change') {
      const disk = cold ? base : head;
      await run(['/usr/bin/touch', '/run/proof-cache/clean']);
      await rpc('Checkpoint', disk);
      chmodSync(disk, 0o400);
    } else {
      assert.equal(resume.copied, 0);
      assert(resume.profile.cacheAttached);
    }
    const result = JSON.parse(output);
    if (!rotate) console.log(JSON.stringify({side, ...result, startMs, parkMs, waitMs, profile: resume.profile, diskBytes: statSync(dir + '/cache.ext4').blocks * 512}));
    await rpc('Close');
    return [result.revision, result.binary, bundleTime];
  } finally { bridge.stdin.end(); }
}

for (let i = 0; i < rounds; i++) {
  const dir = mkdtempSync('/tmp/proof-bench-');
  try {
    mkdirSync(dir + '/head');
    const base = await measure(dir, 'cold');
    const head = await measure(dir, 'change');
    assert.equal(base[2], head[2], 'unchanged CA bundle rebuilt');
    assert.notEqual(base[0], head[0]);
    assert.notEqual(base[1], head[1]);
    if (preboot) {
      const request = i ? delay(3000).then(() => performance.now()) : Promise.resolve(performance.now());
      const pair = await Promise.allSettled(['head', 'base'].map(side => measure(dir, side, {request})));
      for (const result of pair) if (result.status === 'rejected') throw result.reason;
      assert.deepEqual(pair.map(result => result.value), [head, base]);
    } else {
      assert.deepEqual(await measure(dir, 'head'), head);
      assert.deepEqual(await measure(dir, 'base'), base);
    }
    if (!i) {
      const rotated = await measure(dir, 'base', {rotate: true});
      assert.deepEqual(rotated.slice(0, 2), base.slice(0, 2));
      assert.notEqual(rotated[2], base[2], 'rotated CA did not refresh trust');
    }
  } finally { rmSync(dir, {recursive: true}); }
}
