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

// reapGhci_flagsInResponseFile_isReaped: cabal starts GHCi with its flags in `@…/ghciNNNN-0.rsp`, so matching
// `--interactive` on the command line missed a 33 GB orphan that filled swap and hung Docker (2026-12-18).
test('an orphaned GHCi whose flags sit in a response file is reaped', async () => {
  const root = realpathSync(mkdtempSync(join(tmpdir(), 'reap-ghci-')));
  const cwd = join(root, 'checkout');
  mkdirSync(cwd);
  writeFileSync(join(root, 'ghci1-0.rsp'), '-package-env=-\n--interactive\n');
  // The shell exits at once, so its backgrounded child is reparented to pid 1: an orphan, as after ghcid stops.
  const { stdout } = await run('bash', ['-c', `cd "$1" && (exec -a "$2/ghc-9.12.2" "$3" -e 'setTimeout(() => {}, 60000)' "@$2/ghci1-0.rsp" >/dev/null 2>&1 &) ; sleep 0.2; pgrep -f "^$2/ghc-9.12.2"`, '_', cwd, root, process.execPath]);
  const pid = stdout.trim();
  try {
    for (let i = 0; i < 50; i++) {
      const { stdout: ppid } = await run('ps', ['-o', 'ppid=', '-p', pid]);
      if (ppid.trim() === '1') break;
      await delay(100);
    }
    const { stdout: reaped } = await run('bash', [script, root], { env: { ...process.env, DRY_RUN: '1' } });
    assert.match(reaped, new RegExp(`in ${cwd}: ${pid} `));
  } finally {
    await run('kill', [pid]).catch(() => {});
    rmSync(root, { recursive: true, force: true });
  }
});
