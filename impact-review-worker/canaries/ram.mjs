// Disposable, offline KVM canary. Never resume this cloned kernel with credentials or a tenant disk.
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { once } from 'node:events';
import { constants, copyFileSync, mkdtempSync, readFileSync, rmSync, statSync } from 'node:fs';
import { connect, createServer } from 'node:net';
import { createInterface } from 'node:readline';
import { setTimeout as delay } from 'node:timers/promises';

process.umask(0o077);
const dir = mkdtempSync('/tmp/proof-ram-');
const state = [];
async function boot(id) {
  const started = performance.now();
  const elapsed = () => performance.now() - started;
  const ram = dir + '/ram' + id;
  if (id) copyFileSync(dir + '/ram0', ram, constants.COPYFILE_FICLONE_FORCE);
  const cloneMs = elapsed();
  const vm = spawn('qemu-system-x86_64', [
    '-nodefaults', '-no-reboot', '-display', 'none', '-nic', 'none',
    '-machine', 'microvm,rtc=on,isa-serial=on,auto-kernel-cmdline=on,memory-backend=mem',
    '-object', 'memory-backend-file,id=mem,mem-path=' + ram + ',size=3G,share=on',
    '-m', '3G', '-cpu', 'host', '-accel', 'kvm', '-smp', '2',
    '-kernel', '/guest/vmlinuz-virt', '-initrd', '/guest/initramfs.cpio.lz4',
    '-append', 'console=ttyS0 quiet rdinit=/bin/sh',
    '-chardev', 'socket,id=console,fd=3', '-serial', 'chardev:console', '-qmp', 'stdio',
    ...(id ? ['-incoming', 'defer'] : []),
  ], {stdio: ['pipe', 'pipe', 'inherit', 'pipe']});
  const exit = once(vm, 'exit');
  const serial = vm.stdio[3];
  let output = '';
  serial.on('data', data => { output += data; });
  const lines = createInterface({input: vm.stdout})[Symbol.asyncIterator]();
  async function qmp(execute, args) {
    if (execute) vm.stdin.write(JSON.stringify({execute, arguments: args}) + '\n');
    for (;;) {
      const line = await lines.next();
      assert(!line.done, 'QEMU closed QMP');
      const msg = JSON.parse(line.value);
      assert(!msg.error, JSON.stringify(msg.error));
      if (!msg.event) return msg.return;
    }
  }
  async function until(ready) {
    while (!await ready()) {
      assert(vm.exitCode === null && elapsed() < 15000, 'guest unavailable');
      await delay(2);
    }
  }
  const socket = dir + '/state' + id;
  const server = createServer();
  const timer = setTimeout(() => vm.kill('SIGKILL'), 20000);
  try {
    await qmp();
    await qmp('qmp_capabilities');
    await qmp('migrate-set-capabilities', {capabilities: [{capability: 'x-ignore-shared', state: true}]});
    if (!id) {
      await until(() => output.includes('# '));
      serial.write('x=clean; echo READY-$x; while read id; do echo CLONE-$x; x=dirty$id; echo WRITE-$x; done\n');
      await until(() => output.includes('READY-clean'));
      await qmp('stop');
      server.listen(socket);
      await once(server, 'listening');
      const stream = once(server, 'connection');
      await qmp('migrate', {uri: 'unix:' + socket});
      const [source] = await stream;
      for await (const chunk of source) state.push(chunk);
      assert.equal((await qmp('query-migrate')).status, 'completed');
      console.log(JSON.stringify({stateBytes: Buffer.concat(state).length, allocatedBytes: statSync(ram).blocks * 512}));
    } else {
      await qmp('migrate-incoming', {uri: 'unix:' + socket});
      connect(socket).end(Buffer.concat(state));
      await until(async () => (await qmp('query-status')).status === 'paused');
      const loadedMs = elapsed();
      await qmp('cont');
      serial.write(id + '\n');
      await until(() => output.includes('WRITE-dirty' + id));
      assert(output.includes('CLONE-clean'));
      const readyMs = elapsed();
      const rssKiB = Number(readFileSync('/proc/' + vm.pid + '/status', 'utf8').match(/VmRSS:\s+(\d+)/)[1]);
      console.log(JSON.stringify({id, cloneMs, loadedMs, readyMs, rssKiB}));
    }
  } finally {
    server.close();
    vm.kill('SIGKILL');
    await exit;
    clearTimeout(timer);
    if (id) rmSync(ram, {force:true});
  }
}
try {
  for (let id = 0; id <= 5; id++) await boot(id);
} finally { rmSync(dir, {recursive:true, force:true}); }
