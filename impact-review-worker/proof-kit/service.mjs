#!/usr/bin/env node
// proof-service start <name>[@version]: installs a service with mise, starts it with durability off on a
// free port, waits until it accepts connections and prints its URL. A second call prints the running URL.
import { execFileSync, spawn } from 'node:child_process';
import { existsSync, mkdirSync, openSync, readFileSync, realpathSync, rmSync, writeFileSync } from 'node:fs';
import { createConnection, createServer } from 'node:net';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const host = '127.0.0.1';
// Each tool is a standalone build mise installs from GitHub releases or conda-forge, never compiled.
export const services = {
  postgres: { tool: 'github:theseus-rs/postgresql-binaries', version: '18',
    init: (bin, data) => [[`${bin}/initdb`, '-D', data, '-U', 'postgres', '-A', 'trust', '--no-sync']],
    run: (bin, data, port) => [`${bin}/postgres`, '-D', data, '-p', port, '-k', '/tmp', '-c', `listen_addresses=${host}`, '-c', 'fsync=off', '-c', 'synchronous_commit=off', '-c', 'full_page_writes=off'],
    url: port => `postgres://postgres@${host}:${port}/postgres` },
  mysql: { tool: 'conda:mysql-server', version: '8',
    init: (bin, data) => [[`${bin}/mysqld`, '--initialize-insecure', `--datadir=${data}`]],
    run: (bin, data, port) => [`${bin}/mysqld`, `--datadir=${data}`, `--port=${port}`, `--bind-address=${host}`, `--socket=/tmp/mysql-${port}.sock`, '--mysqlx=OFF', '--skip-log-bin', '--innodb-flush-log-at-trx-commit=0', '--innodb-doublewrite=0', '--sync-binlog=0'],
    url: port => `mysql://root@${host}:${port}/mysql` },
  redis: { tool: 'conda:redis-server', version: '8',
    run: (bin, data, port) => [`${bin}/redis-server`, '--port', port, '--bind', host, '--dir', data, '--save', '', '--appendonly', 'no'],
    url: port => `redis://${host}:${port}` },
  minio: { tool: 'conda:minio-server', version: 'latest',
    run: (bin, data, port) => [`${bin}/minio`, 'server', data, '--quiet', '--address', `${host}:${port}`, '--console-address', `${host}:0`],
    env: { MINIO_ROOT_USER: 'minioadmin', MINIO_ROOT_PASSWORD: 'minioadmin' },
    url: port => `http://minioadmin:minioadmin@${host}:${port}` },
  mongodb: { tool: 'conda:mongodb', version: '8',
    run: (bin, data, port) => [`${bin}/mongod`, '--dbpath', data, '--port', port, '--bind_ip', host, '--quiet'],
    url: port => `mongodb://${host}:${port}` },
};

export function parse(spec = '') {
  const [name, version] = spec.split('@');
  const service = services[name];
  if (!service) throw new Error(`unknown service ${JSON.stringify(name)}; known: ${Object.keys(services).join(', ')}`);
  return { name, service, version: version || service.version };
}

export const freePort = () => new Promise((resolve, reject) => {
  const server = createServer().once('error', reject).listen(0, host, () => { const { port } = server.address(); server.close(() => resolve(port)); });
});

export const accepts = port => new Promise(resolve => {
  const socket = createConnection({ host, port }, () => { socket.destroy(); resolve(true); }).once('error', () => resolve(false));
});

export async function waitFor(port, { timeoutMs = 60000, alive = () => true } = {}) {
  for (const deadline = Date.now() + timeoutMs; Date.now() < deadline && alive();) {
    if (await accepts(port)) return true;
    await new Promise(resolve => setTimeout(resolve, 200));
  }
  return false;
}

const bootId = () => { try { return readFileSync('/proc/sys/kernel/random/boot_id', 'utf8').trim(); } catch { return ''; } };
const running = pid => { try { process.kill(pid, 0); return true; } catch { return false; } };

export async function start(spec, { root = process.env.PROOF_SERVICES ?? join(tmpdir(), 'proof-services'), mise = process.env.PROOF_MISE ?? 'mise' } = {}) {
  const { name, service, version } = parse(spec);
  const dir = join(root, name), state = join(dir, 'state.json');
  // A workspace checkpoint keeps the state file but not the process, so a state from another boot is stale.
  if (existsSync(state)) {
    const last = JSON.parse(readFileSync(state, 'utf8'));
    if (last.boot === bootId() && running(last.pid) && await accepts(last.port)) return last.url;
  }
  const env = { ...process.env, MISE_YES: '1', ...service.env };
  // An installed tool (cached in the workspace checkpoint) needs no install, which may consult the remote index.
  const where = () => execFileSync(mise, ['where', `${service.tool}@${version}`], { env, encoding: 'utf8', stdio: ['ignore', 'pipe', 'ignore'] }).trim();
  let prefix;
  try { prefix = where(); } catch { execFileSync(mise, ['install', `${service.tool}@${version}`], { env, stdio: ['ignore', 'ignore', 'inherit'] }); prefix = where(); }
  const bin = join(prefix, 'bin');
  const data = join(dir, 'data'), log = join(dir, 'log');
  rmSync(dir, { recursive: true, force: true });
  mkdirSync(data, { recursive: true });
  const out = openSync(log, 'a');
  for (const [command, ...args] of service.init?.(bin, data) ?? []) execFileSync(command, args, { env, stdio: ['ignore', out, out] });
  const port = await freePort();
  const [command, ...args] = service.run(bin, data, String(port));
  const child = spawn(command, args, { env, detached: true, stdio: ['ignore', out, out] });
  child.unref();
  if (!await waitFor(port, { alive: () => child.exitCode === null && !child.signalCode })) {
    child.kill();
    throw new Error(`${name} did not start; last log lines:\n${readFileSync(log, 'utf8').split('\n').slice(-20).join('\n')}`);
  }
  const url = service.url(port);
  writeFileSync(state, JSON.stringify({ url, port, pid: child.pid, boot: bootId() }));
  return url;
}

if (realpathSync(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const [command, spec] = process.argv.slice(2);
  if (command !== 'start' || !spec) {
    console.error(`usage: proof-service start <${Object.keys(services).join('|')}>[@version]`);
    process.exit(2);
  }
  if (process.getuid?.() === 0) { console.error('proof-service: run as the agent account, not root'); process.exit(2); }
  try { console.log(await start(spec)); }
  catch (error) { console.error(`proof-service: ${error.message}`); process.exit(1); }
}
