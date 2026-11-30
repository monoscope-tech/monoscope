#!/usr/bin/env node
import assert from 'node:assert/strict';
import { spawn, execFile } from 'node:child_process';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { mkdtempSync, mkdirSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { afterEach, beforeEach, test } from 'node:test';
import { fileURLToPath } from 'node:url';
import { promisify } from 'node:util';

const repo = fileURLToPath(new URL('../', import.meta.url));
const run = promisify(execFile);
let foreign, actors;
beforeEach(() => { foreign = mkdtempSync(join(tmpdir(), 'monoscope-port-owner-')); actors = []; });
afterEach(async () => {
  for (const actor of actors) { actor.child.kill('SIGKILL'); await actor.exited; }
  rmSync(foreign, { recursive: true, force: true });
});
const fixture = (cwd, config = {}) => {
  const child = spawn(process.execPath, ['--input-type=module', '-e', `
    import net from 'node:net';
    import { spawn } from 'node:child_process';
    const config = JSON.parse(process.argv[1]);
    process.on('message', message => {
      if (message.cleanupPort) {
        const make = spawn('make', ['--no-print-directory', '-s', 'kill-live-reload', 'PORT=' + message.cleanupPort]);
        make.once('exit', code => process.send({ code }));
      } else process.send('alive');
    });
    if (config.stubborn) process.on('SIGTERM', () => {});
    if (config.client) {
      const socket = net.createConnection({ port: config.port, host: '127.0.0.1' });
      socket.on('error', () => {});
      socket.once('connect', () => process.send({ port: config.port }));
      setInterval(() => {}, 1000);
    } else {
      const server = net.createServer(socket => socket.on('error', () => {}));
      const listen = () => server.listen(config.port ?? 0, '127.0.0.1');
      server.on('error', error => { if (config.retry && error.code === 'EADDRINUSE') setTimeout(listen, 10); else throw error; });
      server.once('listening', () => process.send({ port: server.address().port }));
      listen();
    }
  `, JSON.stringify(config)], { cwd, detached: true, stdio: ['ignore', 'ignore', 'pipe', 'ipc'] });
  const actor = { child, ready: once(child, 'message').then(([message]) => message.port), exited: once(child, 'exit') };
  actors.push(actor);
  return actor;
};
const checkPort = async port => {
  const listed = await run('lsof', [`-ntiTCP:${port}`]);
  assert.ok(listed.stdout.trim().split(/\s+/).every(pid => actors.some(actor => actor.child.pid === Number(pid))), 'refuse a fixture port with unrelated processes');
};
const cleanup = async (port, env = process.env) => {
  await checkPort(port);
  return run('make', ['--no-print-directory', '-s', 'kill-live-reload', `PORT=${port}`], { cwd: repo, env })
    .then(result => ({ ...result, code: 0 }), error => error);
};
const alive = async actor => {
  if (actor.child.exitCode !== null || actor.child.signalCode !== null) return false;
  const reply = once(actor.child, 'message').then(([message]) => message === 'alive', () => false);
  actor.child.send('ping', () => {});
  return Promise.race([reply, actor.exited.then(() => false), delay(1000, false, { ref: false })]);
};

test('a listener in another checkout is refused without terminating it', { timeout: 10000 }, async () => {
  const server = fixture(foreign);
  const result = await cleanup(await server.ready);
  assert.notEqual(result.code, 0, result.stdout);
  assert.equal(await alive(server), true);
});

test('stopping this checkout listener leaves its independent client alive', { timeout: 10000 }, async () => {
  const server = fixture(repo), port = await server.ready;
  const client = fixture(foreign, { port, client: true });
  await client.ready;
  assert.equal((await cleanup(port)).code, 0);
  await server.exited;
  assert.equal(await alive(client), true);
});

test('a replacement listener is not adopted during shutdown escalation', { timeout: 10000 }, async () => {
  const server = fixture(repo), port = await server.ready;
  const replacement = fixture(foreign, { port, retry: true });
  const bin = join(foreign, 'bin'), ready = join(foreign, 'replacement-ready');
  mkdirSync(bin);
  writeFileSync(join(bin, 'sleep'), `#!${process.execPath}
    const fs = require('node:fs'), until = Date.now() + 5000;
    while (!fs.existsSync(${JSON.stringify(ready)})) {
      if (Date.now() > until) process.exit(1);
      Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 10);
    }
  `, { mode: 0o700 });
  const stopping = cleanup(port, { ...process.env, PATH: `${bin}:${process.env.PATH}` });
  await replacement.ready;
  writeFileSync(ready, 'ready');
  assert.equal((await stopping).code, 0);
  assert.equal(await alive(replacement), true);
});

test('a stubborn owned listener is still terminated', { timeout: 10000 }, async () => {
  const server = fixture(repo, { stubborn: true });
  assert.equal((await cleanup(await server.ready)).code, 0);
  await server.exited;
  assert.equal(await alive(server), false);
});

test('cleanup refuses its own process group', { timeout: 10000 }, async () => {
  const server = fixture(repo), port = await server.ready;
  await checkPort(port);
  const response = Promise.race([once(server.child, 'message').then(([message]) => message), server.exited.then(() => null)]);
  server.child.send({ cleanupPort: port });
  const result = await response;
  assert.ok(result, 'cleanup killed its own caller');
  assert.notEqual(result.code, 0);
  assert.equal(await alive(server), true);
});

test('a listener that exits during ownership inspection is already stopped', { timeout: 10000 }, async () => {
  const server = fixture(repo), port = await server.ready;
  const bin = join(foreign, 'bin');
  mkdirSync(bin);
  const lsof = (await run('sh', ['-c', 'command -v lsof'])).stdout.trim();
  writeFileSync(join(bin, 'lsof'), `#!${process.execPath}
    const { spawnSync } = require('node:child_process'), args = process.argv.slice(2);
    if (args.includes('cwd') && args[args.indexOf('-p') + 1] === ${JSON.stringify(String(server.child.pid))}) {
      try { process.kill(${server.child.pid}, 'SIGTERM'); } catch {}
      const until = Date.now() + 1000;
      while (Date.now() < until) {
        try { process.kill(${server.child.pid}, 0); } catch { break; }
        Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 10);
      }
    }
    process.exit(spawnSync(${JSON.stringify(lsof)}, args, { stdio: 'inherit' }).status ?? 1);
  `, { mode: 0o700 });
  assert.equal((await cleanup(port, { ...process.env, PATH: `${bin}:${process.env.PATH}` })).code, 0);
  await server.exited;
});

test('a live listener with unavailable identity metadata is refused', { timeout: 10000 }, async () => {
  for (const unavailable of ['lstart=', 'pgid=']) {
    const server = fixture(repo), port = await server.ready;
    const bin = join(foreign, unavailable);
    mkdirSync(bin);
    const ps = (await run('sh', ['-c', 'command -v ps'])).stdout.trim();
    writeFileSync(join(bin, 'ps'), `#!${process.execPath}
      const args = process.argv.slice(2);
      if (args.includes(${JSON.stringify(unavailable)}) && (${JSON.stringify(unavailable)} === 'lstart=' || args[args.indexOf('-p') + 1] !== ${JSON.stringify(String(server.child.pid))})) process.exit(1);
      process.exit(require('node:child_process').spawnSync(${JSON.stringify(ps)}, args, { stdio: 'inherit' }).status ?? 1);
    `, { mode: 0o700 });
    assert.notEqual((await cleanup(port, { ...process.env, PATH: `${bin}:${process.env.PATH}` })).code, 0);
    assert.equal(await alive(server), true);
  }
});
