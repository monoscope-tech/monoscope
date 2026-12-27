import { test } from 'node:test';
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { chmodSync, existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { accepts, binaries, createBucket, freePort, overlay, overlayDigests, parse, start, waitFor } from '../service.mjs';

test('parse takes add-ons, keyed apart from the plain service', () => {
  assert.deepEqual([parse('postgres@16+timescaledb').key, parse('postgres@16+timescaledb').version, parse('postgres@16+timescaledb').addons.length], ['postgres+timescaledb', '16', 1]);
  assert.deepEqual(parse('postgres+timescaledb'), parse('postgres@16+timescaledb'));
  assert.equal(parse('postgres+timescaledb').spec, 'postgres@16+timescaledb');
  assert.throws(() => parse('postgres@18+timescaledb'), /requires postgres@16/);
  assert.throws(() => parse('redis+timescaledb'), /redis has no add-on "timescaledb"/);
});

// A signature only proves itself against a real S3: MinIO on :9000 (`make timefusion-start`), skipped without it.
test('createBucket signs a CreateBucket MinIO accepts, and is idempotent', { skip: !await accepts(9000) && 'no MinIO on :9000' }, async () => {
  const bucket = `proof-kit-${Date.now()}`;
  await createBucket('http://minioadmin:minioadmin@127.0.0.1:9000', bucket);
  await createBucket('http://minioadmin:minioadmin@127.0.0.1:9000', bucket);
  await assert.rejects(createBucket('http://minioadmin:wrong@127.0.0.1:9000', `${bucket}-x`), /HTTP 403/);
});

test('parse takes name@version and rejects unknown services', () => {
  assert.equal(parse('postgres').version, '18');
  assert.deepEqual([parse('postgres@17').name, parse('postgres@17').version], ['postgres', '17']);
  assert.equal(parse('redis').service.tool, 'conda:redis-server');
  assert.throws(() => parse('redpanda'), /unknown service "redpanda"; known: postgres, timefusion, mysql, redis, minio, mongodb/);
});

test('waitFor gives up when nothing listens or the process died', async () => {
  const port = await freePort();
  assert.equal(await waitFor(port, { timeoutMs: 300 }), false);
  let probes = 0;
  assert.equal(await waitFor(port, { timeoutMs: 150, alive: () => ++probes < 2 }), false);
  assert.equal(probes, 2);
  const started = Date.now();
  assert.equal(await waitFor(port, { alive: () => false }), false);
  assert.ok(Date.now() - started < 100);
});

// A fake mise whose "redis" is a TCP listener, so start's install, readiness and reuse run for real.
test('start installs through mise only when missing, waits for the port and reuses the running service', async () => {
  const root = mkdtempSync(join(tmpdir(), 'proof-service-')), tool = join(root, 'tool');
  mkdirSync(join(tool, 'bin'), { recursive: true });
  writeFileSync(join(tool, 'bin', 'redis-server'), `#!${process.execPath}
require('node:net').createServer(s => s.end()).listen(Number(process.argv[3]), '127.0.0.1');`);
  writeFileSync(join(root, 'mise'), `#!/bin/sh
echo "$@" >> ${root}/calls
[ "$1" = install ] && touch ${root}/installed
[ "$1" = where ] && { [ -e ${root}/installed ] || exit 1; echo ${tool}; }
exit 0`);
  for (const file of [join(tool, 'bin', 'redis-server'), join(root, 'mise')]) chmodSync(file, 0o755);
  const options = { root: join(root, 'services'), mise: join(root, 'mise') };
  try {
    const url = await start('redis@7', options);
    assert.match(url, /^redis:\/\/127\.0\.0\.1:\d+$/);
    assert.equal(await start('redis@7', options), url);
    // A listening socket alone cannot confirm a restored PostgreSQL cluster has finished startup.
    assert.equal(await waitFor(Number(new URL(url).port), { ready: parse('postgres').service.ready, timeoutMs: 200 }), false);
    assert.deepEqual(readFileSync(join(root, 'calls'), 'utf8').trim().split('\n'), ['where conda:redis-server@7', 'install conda:redis-server@7', 'where conda:redis-server@7']);
    // Fix checks run in-process test setups (tmp-postgres needs initdb on PATH): bin installs without starting.
    assert.equal(await binaries('redis@7', options), join(tool, 'bin'));
  } finally {
    const { pid } = JSON.parse(readFileSync(join(root, 'services', 'redis', 'state.json'), 'utf8'));
    process.kill(pid);
    rmSync(root, { recursive: true, force: true });
  }
});

test('the CLI prints usage for a bad command', () => {
  assert.throws(() => execFileSync(process.execPath, [new URL('../service.mjs', import.meta.url).pathname, 'stop'], { stdio: 'pipe' }), /usage: proof-service start\|bin/);
});

// A release asset can be replaced by anyone with contents:write; its bytes are native code postgres preloads.
test('overlay extracts only the bytes pinned for its asset', async () => {
  const root = mkdtempSync(join(tmpdir(), 'proof-overlay-')), source = join(root, 'source'), prefix = join(root, 'prefix'), marker = 'share/extension/timescaledb.control';
  mkdirSync(join(source, 'share', 'extension'), { recursive: true });
  mkdirSync(prefix);
  writeFileSync(join(source, marker), 'replaced');
  const tarball = execFileSync('tar', ['-cz', '-C', source, '.']), realFetch = globalThis.fetch;
  globalThis.fetch = async () => new Response(tarball);
  try {
    await assert.rejects(overlay(prefix, 'postgresql-16-timescaledb-x86_64-unknown-linux-gnu.tar.gz', marker), /sha256/);
    await assert.rejects(overlay(prefix, 'unpinned.tar.gz', marker), /not pinned/);
    assert.equal(existsSync(join(prefix, marker)), false);
    overlayDigests['pinned.tar.gz'] = createHash('sha256').update(tarball).digest('hex');
    await overlay(prefix, 'pinned.tar.gz', marker);
    assert.equal(readFileSync(join(prefix, marker), 'utf8'), 'replaced');
  } finally {
    globalThis.fetch = realFetch;
    delete overlayDigests['pinned.tar.gz'];
    rmSync(root, { recursive: true, force: true });
  }
});

function localService(prefix) {
  const root = mkdtempSync(join(tmpdir(), 'proof-service-')), mise = join(root, 'mise');
  writeFileSync(mise, `#!/bin/sh\necho "${prefix}"\n`, { mode: 0o755 });
  const service = (...args) => execFileSync(process.execPath, [new URL('../service.mjs', import.meta.url).pathname, ...args], {
    env: { ...process.env, PROOF_SERVICES: root, PROOF_MISE: mise, PROOF_PG_TEMPLATES: join(root, 'templates') }, encoding: 'utf8', stdio: 'pipe',
  }).trim();
  return { root, service };
}

test('bucket starts local MinIO once and creates the requested bucket without returning credentials', async t => {
  let bin;
  try { bin = execFileSync('which', ['minio'], { encoding: 'utf8' }).trim(); } catch { return t.skip('requires local MinIO'); }
  if (process.getuid?.() === 0) return t.skip('requires unprivileged user');
  const { root, service } = localService(join(bin, '../..'));
  const state = join(root, 'minio/state.json');
  try {
    const url = service('bucket', 'fixture-logs');
    assert.match(url, /^http:\/\/127\.0\.0\.1:\d+$/);
    assert.ok(existsSync(join(root, 'minio/data/fixture-logs')));
    assert.equal(service('bucket', 'fixture-logs'), url);
    assert.equal(service('bucket', 'second.bucket'), url);
    assert.ok(existsSync(join(root, 'minio/data/second.bucket')));
    for (const bad of ['../test', 'bad..name', '127.0.0.1', '--help', 'ABC']) assert.throws(() => service('bucket', bad), /invalid bucket/);
    assert.throws(() => service('bucket', 'logs', '--template', 'v1'), /usage/);
    writeFileSync(state, JSON.stringify({ ...JSON.parse(readFileSync(state)), url: 'http://example.invalid:8000' }));
    assert.throws(() => service('bucket', 'logs'), /invalid MinIO endpoint/);
  } finally {
    if (existsSync(state)) {
      const { pid, port } = JSON.parse(readFileSync(state));
      process.kill(pid);
      assert.ok(await waitFor(port, { ready: async p => !await accepts(p), timeoutMs: 5000 }));
    }
    rmSync(root, { recursive: true, force: true, maxRetries: 5 });
  }
});

test('postgres templates retain seeds across boots and isolate writes and migration keys', async t => {
  let bin;
  try { bin = execFileSync('pg_config', ['--bindir'], { encoding: 'utf8' }).trim(); } catch { return t.skip('requires local PostgreSQL'); }
  if (!existsSync(join(bin, 'initdb')) || process.getuid?.() === 0) return t.skip('requires unprivileged initdb');
  const { root, service } = localService(join(bin, '..'));
  const sql = (url, query) => execFileSync(join(bin, 'psql'), [url, '-XAtc', query], { encoding: 'utf8' }).trim();
  const stop = () => execFileSync(join(bin, 'pg_ctl'), ['-D', join(root, 'postgres/data'), 'stop', '-m', 'fast'], { stdio: 'pipe' });
  try {
    const warm = service('warm', 'postgres');
    assert.ok(existsSync(join(warm, 'PG_VERSION')));
    const db = service('start', 'postgres');
    sql(db, 'create table seeds as select 42 as id');
    service('snapshot', 'postgres', '--template', 'v1');
    const clone = () => service('start', 'postgres', '--template', 'v1');
    const first = clone();
    assert.equal(sql(first, 'select id from seeds'), '42');
    sql(first, 'delete from seeds');
    stop();
    assert.equal(sql(clone(), 'select id from seeds'), '42');
    stop();
    const changed = service('start', 'postgres', '--template', 'v2');
    assert.equal(sql(changed, "select to_regclass('seeds') is null"), 't');
  } finally {
    if (existsSync(join(root, 'postgres/data/postmaster.pid'))) stop();
    rmSync(root, { recursive: true, force: true });
  }
});
