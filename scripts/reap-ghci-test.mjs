#!/usr/bin/env node
import assert from 'node:assert/strict';
import { execFile } from 'node:child_process';
import { mkdirSync, mkdtempSync, realpathSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { test } from 'node:test';
import { setTimeout as delay } from 'node:timers/promises';
import { promisify } from 'node:util';

const run = promisify(execFile);
const script = new URL('./reap-ghci.sh', import.meta.url).pathname;
const poll = async (f) => { for (let i = 0; i < 50; i++) { const v = await f(); if (v) return v; await delay(100); } };

// An orphan named @argv0@ (its shell exits at once, so it is reparented to pid 1, as after ghcid stops) with @args@.
const orphan = async (pids, cwd, argv0, args) => {
  await run('bash', ['-c', `cd "$1" && (exec -a "$2" "$3" -e 'setTimeout(() => {}, 60000)' -- $4 >/dev/null 2>&1 &)`, '_', cwd, argv0, process.execPath, args]);
  const pid = await poll(async () => (await run('pgrep', ['-f', `^${argv0} `]).catch(() => ({ stdout: '' }))).stdout.trim());
  assert.ok(pid, `${argv0} did not start`);
  pids.push(pid);
  assert.equal(await poll(async () => (await run('ps', ['-o', 'ppid=', '-p', pid])).stdout.trim() === '1' || undefined), true, `${argv0} was not reparented to pid 1`);
  return pid;
};

// reapGhci_flagsInResponseFile_isReaped: cabal starts GHCi with its flags in `@…/ghciNNNN-0.rsp`, so matching
// `--interactive` on the command line missed a 33 GB orphan that filled swap and hung Docker (2026-12-18).
test('an orphaned GHCi whose flags sit in a response file is reaped; a watcher naming ghc in its arguments is not', async () => {
  const root = realpathSync(mkdtempSync(join(tmpdir(), 'reap-ghci-')));
  const cwd = join(root, 'checkout');
  mkdirSync(cwd);
  writeFileSync(join(root, 'ghci1-0.rsp'), '-package-env=-\n--interactive\n');
  const pids = [];
  try {
    const ghci = await orphan(pids, cwd, `${root}/ghc-9.12.2`, `@${root}/ghci1-0.rsp`);
    const watcher = await orphan(pids, cwd, `${root}/ghcid`, '--with-compiler=ghc-9.12.2');
    const { stdout } = await run('bash', [script, root], { env: { ...process.env, DRY_RUN: '1' } });
    assert.match(stdout, new RegExp(`in ${cwd}: ${ghci} `));
    assert.doesNotMatch(stdout, new RegExp(`: ${watcher} `));
  } finally {
    for (const pid of pids) await run('kill', [pid]).catch(() => {});
    rmSync(root, { recursive: true, force: true });
  }
});
