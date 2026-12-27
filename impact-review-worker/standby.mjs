// A single-use verifier migrates to the same devices and RAM file. No second VM inherits its kernel or RNG.
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { writeFile } from 'node:fs/promises';
import { connect, createServer } from 'node:net';
import { addAbortSignal } from 'node:stream';
import { finished } from 'node:stream/promises';
import { setTimeout as delay } from 'node:timers/promises';
import { jsonLines } from './jsonl.mjs';

async function until(signal, condition) {
  while (!await condition()) await delay(2, undefined, {signal});
}

// A Unix socket path appears at bind(), before the replacement QEMU listens.
// Retry only the connection. A command may have taken effect if its reply was lost.
async function monitor(path, signal) {
  for (;;) {
    const socket = connect({path, signal});
    try {
      await once(socket, 'connect');
      return socket;
    } catch (error) {
      socket.destroy();
      if (error.code !== 'ENOENT' && error.code !== 'ECONNREFUSED') throw error;
      await delay(2, undefined, {signal});
    }
  }
}

async function control(dir, signal, use) {
  const socket = await monitor(dir + '/qmp', signal);
  const replies = jsonLines(socket, 1048576);
  async function qmp(execute, args) {
    if (execute) socket.write(JSON.stringify({execute, arguments: args}) + '\n');
    for (;;) {
      const {value, done} = await replies.next();
      if (done) throw new Error('QMP disconnected');
      const message = JSON.parse(value);
      if (message.error) throw new Error('QMP rejected ' + execute);
      if (!message.event) return message.return;
    }
  }
  try {
    await qmp();
    await qmp('qmp_capabilities');
    return await use(qmp);
  } finally { socket.destroy(); }
}

export async function park(dir, abort) {
  const signal = AbortSignal.any([abort, AbortSignal.timeout(6000)]);
  const shared = {capabilities: [{capability: 'x-ignore-shared', state: true}]};
  const socket = dir + '/state';
  const server = createServer();
  const parts = [];
  try {
    server.listen(socket);
    await once(server, 'listening', {signal});
    await control(dir, signal, async qmp => {
      await qmp('migrate-set-capabilities', shared);
      await qmp('stop');
      const [[stream]] = await Promise.all([once(server, 'connection', {signal}), qmp('migrate', {uri: 'unix:' + socket})]);
      let bytes = 0;
      for await (const part of addAbortSignal(signal, stream)) {
        bytes += part.length;
        if (bytes > 4194304) throw new Error('Oversized device state');
        parts.push(part);
      }
      if ((await qmp('query-migrate')).status !== 'completed') throw new Error('Incomplete guest state');
      await writeFile(dir + '/park', '', {flag: 'wx'});
      await qmp('quit');
    });
  } finally { server.close(); }
  await until(signal, () => existsSync(dir + '/suspended'));
  await control(dir, signal, async qmp => {
    await qmp('migrate-set-capabilities', shared);
    const path = dir + '/restore';
    await qmp('migrate-incoming', {uri: 'unix:' + path});
    const stream = connect({path, signal});
    stream.resume();
    await finished(stream.end(Buffer.concat(parts)), {signal});
    await until(signal, async () => (await qmp('query-status')).status === 'paused');
  });
}

export async function wake(dir, vm, abort) {
  const signal = AbortSignal.any([abort, AbortSignal.timeout(3000)]);
  await control(dir, signal, qmp => qmp('cont'));
  // KVM's wall clock stops while parked, even when the emulated RTC keeps running.
  const result = await vm.exec(['/bin/date', '-u', '-s', '@' + (Date.now() / 1000).toFixed(3), '+%s'], {signal});
  if (result.exitCode !== 0) throw new Error('Guest clock did not resume');
}
