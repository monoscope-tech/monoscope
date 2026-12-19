// Inside the KVM worker image, on a private XFS /tmp. No customer repository or credentials.
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { chmodSync, mkdirSync, mkdtempSync, readFileSync, rmSync, statSync } from 'node:fs';
import { createInterface } from 'node:readline';
import { fileURLToPath } from 'node:url';

const config = { imagePath: '/guest', cpus: 2, memoryMiB: 3072, isolation: 'registry_cow', mounts: {} };
const fixture = readFileSync(new URL('./benchmark.sh', import.meta.url), 'utf8');
const rounds = Number(process.argv[2] ?? 5);
assert(Number.isInteger(rounds) && rounds > 0 && rounds <= 10);

async function measure(dir, side) {
  const bridge = spawn(process.execPath, [fileURLToPath(new URL('../sandbox.mjs', import.meta.url))], {stdio: ['pipe', 'pipe', 'inherit']});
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
    const resume = await rpc(...{
      cold: ['Create', config], change: ['BuildHead', [config, base, head]],
      head: ['ResumeHead', [config, head, base]], base: ['Resume', [config, base]],
    }[side]);
    const startMs = performance.now() - start;
    await run(['/bin/bash', '-c', 'mountpoint -q /cache && mountpoint -q /shared-cache']);
    if (process.arch === 'x64') {
      const rtc = Number(await run(['/bin/cat', '/sys/class/rtc/rtc0/since_epoch']));
      assert(Math.abs(Date.now() / 1000 - rtc) < 5, 'microvm clock unavailable or stale');
    }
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
    console.log(JSON.stringify({side, ...result, startMs, profile: resume.profile, diskBytes: statSync(dir + '/cache.ext4').blocks * 512}));
    await rpc('Close');
    return [result.revision, result.binary];
  } finally { bridge.stdin.end(); }
}

for (let i = 0; i < rounds; i++) {
  const dir = mkdtempSync('/tmp/proof-bench-');
  try {
    mkdirSync(dir + '/head');
    const base = await measure(dir, 'cold');
    const head = await measure(dir, 'change');
    assert.notEqual(base[0], head[0]);
    assert.notEqual(base[1], head[1]);
    assert.deepEqual(await measure(dir, 'head'), head);
    assert.deepEqual(await measure(dir, 'base'), base);
  } finally { rmSync(dir, {recursive: true}); }
}
