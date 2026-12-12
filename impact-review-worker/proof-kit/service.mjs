#!/usr/bin/env node
// proof-service start <name>[@version]: installs a service with mise, starts it with durability off on a
// free port, waits until it accepts connections and prints its URL. A second call prints the running URL.
import { execFileSync, spawn } from 'node:child_process';
import { createHash, createHmac } from 'node:crypto';
import { existsSync, mkdirSync, openSync, readFileSync, realpathSync, rmSync, writeFileSync } from 'node:fs';
import { createConnection, createServer } from 'node:net';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const host = '127.0.0.1';
const arch = { x64: 'x86_64', arm64: 'aarch64' }[process.arch];
// Prebuilt overlays of a service's own install (monoscope-tech/monoscope, impact-review-worker/proof-kit/extensions),
// pinned by sha256 to what a master run of proof-extensions.yml published (6234ab5); later runs print their release
// tag and sums to pin. Anyone with contents:write can replace a release asset, so a replaced one fails closed.
const overlays = 'https://github.com/monoscope-tech/monoscope/releases/download/proof-extensions';
export const overlayDigests = {
  'postgresql-16-timescaledb-aarch64-unknown-linux-gnu.tar.gz': '1195328e954ee7644f97c12109e97040dd2aad6756f7b1704cffbce5f43ac938',
  'postgresql-16-timescaledb-x86_64-unknown-linux-gnu.tar.gz': '93de9cbcd6331970ff2a42f78d7a6421ee9c0333a4f3a507fe98fb295382a2d8',
};

// Unpacks a release tarball over a service's install once; mise owns the prefix, so it stays cached with it.
export async function overlay(prefix, asset, marker) {
  if (existsSync(join(prefix, marker))) return;
  const pinned = overlayDigests[asset];
  if (!pinned) throw new Error(`${asset}: not pinned in overlayDigests`);
  const response = await fetch(`${overlays}/${asset}`);
  if (!response.ok) throw new Error(`${asset}: HTTP ${response.status}`);
  const bytes = Buffer.from(await response.arrayBuffer()), digest = createHash('sha256').update(bytes).digest('hex');
  if (digest !== pinned) throw new Error(`${asset}: sha256 ${digest} is not the pinned ${pinned}`);
  execFileSync('tar', ['-xz', '-C', prefix], { input: bytes });
}

// S3 CreateBucket, SigV4-signed: TimeFusion needs its bucket to exist and MinIO ships no client here.
export async function createBucket(endpoint, bucket, now = new Date()) {
  const { origin, host: authority, username, password } = new URL(endpoint), region = 'us-east-1';
  const stamp = now.toISOString().replace(/[:-]|\.\d{3}/g, ''), day = stamp.slice(0, 8), empty = createHash('sha256').update('').digest('hex');
  const canonical = `PUT\n/${bucket}\n\nhost:${authority}\nx-amz-content-sha256:${empty}\nx-amz-date:${stamp}\n\nhost;x-amz-content-sha256;x-amz-date\n${empty}`;
  const scope = `${day}/${region}/s3/aws4_request`, hmac = (key, text) => createHmac('sha256', key).update(text).digest();
  const key = ['s3', 'aws4_request'].reduce(hmac, hmac(hmac(`AWS4${password}`, day), region));
  const signature = createHmac('sha256', key).update(`AWS4-HMAC-SHA256\n${stamp}\n${scope}\n${createHash('sha256').update(canonical).digest('hex')}`).digest('hex');
  const response = await fetch(`${origin}/${bucket}`, { method: 'PUT', headers: { 'x-amz-date': stamp, 'x-amz-content-sha256': empty, authorization: `AWS4-HMAC-SHA256 Credential=${username}/${scope}, SignedHeaders=host;x-amz-content-sha256;x-amz-date, Signature=${signature}` } });
  if (!response.ok && response.status !== 409) throw new Error(`creating bucket ${bucket}: HTTP ${response.status} ${await response.text()}`);
}

// Each tool is a standalone build mise installs from GitHub releases or conda-forge, never compiled. An add-on
// (`postgres@16+timescaledb`) overlays more of the same, and `env` may start what a service itself needs.
export const services = {
  postgres: { tool: 'github:theseus-rs/postgresql-binaries', version: '18',
    init: (bin, data) => [[`${bin}/initdb`, '-D', data, '-U', 'postgres', '-A', 'trust', '--no-sync']],
    run: (bin, data, port) => [`${bin}/postgres`, '-D', data, '-p', port, '-k', '/tmp', '-c', `listen_addresses=${host}`, '-c', 'fsync=off', '-c', 'synchronous_commit=off', '-c', 'full_page_writes=off'],
    addons: { timescaledb: { install: (prefix, version) => overlay(prefix, `postgresql-${version.split('.')[0]}-timescaledb-${arch}-unknown-linux-gnu.tar.gz`, 'share/extension/timescaledb.control'), args: ['-c', 'shared_preload_libraries=timescaledb'] } },
    url: port => `postgres://postgres@${host}:${port}/postgres` },
  // Our own release, published by TimeFusion's deploy: mise's 24-hour wait for new releases guards third-party tools.
  timefusion: { tool: 'github:monoscope-tech/timefusion', version: 'latest', mise: { MISE_MINIMUM_RELEASE_AGE: '0' },
    env: async ({ prefix, data, port }) => {
      const s3 = new URL(await start('minio'));
      await createBucket(s3, 'timefusion');
      return { PGWIRE_PORT: port, PGWIRE_USER: 'postgres', PGWIRE_PASSWORD: 'postgres', TIMEFUSION_ALLOW_INSECURE_AUTH: 'true', TIMEFUSION_DATA_DIR: data, LD_LIBRARY_PATH: join(prefix, 'lib'),
        AWS_ENDPOINT_URL: s3.origin, AWS_S3_ENDPOINT: s3.origin, AWS_ACCESS_KEY_ID: s3.username, AWS_SECRET_ACCESS_KEY: s3.password, AWS_REGION: 'us-east-1', AWS_ALLOW_HTTP: 'true', AWS_SDK_LOAD_CONFIG: 'false', AWS_S3_BUCKET: 'timefusion',
        TIMEFUSION_BUFFER_FLUSH_IMMEDIATELY: 'true', TIMEFUSION_FOYER_DISABLED: 'true', TIMEFUSION_BUFFER_MAX_MEMORY_MB: '512', OTEL_TRACES_EXPORTER: 'none' };
    },
    run: bin => [`${bin}/timefusion`],
    url: port => `postgres://postgres:postgres@${host}:${port}/postgres` },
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
  const [head, ...names] = spec.split('+'), [name, version] = head.split('@');
  const service = services[name];
  if (!service) throw new Error(`unknown service ${JSON.stringify(name)}; known: ${Object.keys(services).join(', ')}`);
  const addons = names.map(addon => service.addons?.[addon] ?? (() => { throw new Error(`${name} has no add-on ${JSON.stringify(addon)}`); })());
  return { name, key: [name, ...names].join('+'), service, version: version || service.version, addons };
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

const defaults = { root: process.env.PROOF_SERVICES ?? join(tmpdir(), 'proof-services'), mise: process.env.PROOF_MISE ?? 'mise' };

// Installs a service's tool (and add-ons) through mise once; an installed tool, cached in the workspace
// checkpoint, needs no install, which may consult the remote index.
async function install(spec, mise) {
  const parsed = parse(spec), { service, version, addons } = parsed;
  const env = { ...process.env, MISE_YES: '1', ...service.mise };
  const where = () => execFileSync(mise, ['where', `${service.tool}@${version}`], { env, encoding: 'utf8', stdio: ['ignore', 'pipe', 'ignore'] }).trim();
  let prefix;
  try { prefix = where(); } catch { execFileSync(mise, ['install', `${service.tool}@${version}`], { env, stdio: ['ignore', 'ignore', 'inherit'] }); prefix = where(); }
  for (const addon of addons) await addon.install(prefix, version);
  return { ...parsed, env, prefix };
}

export const binaries = async (spec, { mise = defaults.mise } = {}) => join((await install(spec, mise)).prefix, 'bin');

export async function start(spec, { root = defaults.root, mise = defaults.mise } = {}) {
  const { key } = parse(spec);
  const dir = join(root, key), state = join(dir, 'state.json');
  // A workspace checkpoint keeps the state file but not the process, so a state from another boot is stale.
  if (existsSync(state)) {
    const last = JSON.parse(readFileSync(state, 'utf8'));
    if (last.boot === bootId() && running(last.pid) && await accepts(last.port)) return last.url;
  }
  const { name, service, addons, env, prefix } = await install(spec, mise);
  const bin = join(prefix, 'bin');
  const data = join(dir, 'data'), log = join(dir, 'log');
  rmSync(dir, { recursive: true, force: true });
  mkdirSync(data, { recursive: true });
  const out = openSync(log, 'a'), port = await freePort();
  const runEnv = { ...env, ...(typeof service.env === 'function' ? await service.env({ prefix, data, port: String(port) }) : service.env) };
  for (const [command, ...args] of service.init?.(bin, data) ?? []) execFileSync(command, args, { env: runEnv, stdio: ['ignore', out, out] });
  const [command, ...args] = [...service.run(bin, data, String(port)), ...addons.flatMap(addon => addon.args ?? [])];
  const child = spawn(command, args, { env: runEnv, detached: true, stdio: ['ignore', out, out] });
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
  const [command, spec] = process.argv.slice(2), run = { start, bin: binaries }[command];
  if (!run || !spec) {
    console.error(`usage: proof-service start|bin <${Object.keys(services).join('|')}>[@version][+addon], e.g. postgres@16+timescaledb; bin prints the binaries' directory without starting it`);
    process.exit(2);
  }
  if (process.getuid?.() === 0) { console.error('proof-service: run as the agent account, not root'); process.exit(2); }
  try { console.log(await run(spec)); }
  catch (error) { console.error(`proof-service: ${error.message}`); process.exit(1); }
}
