import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { resolve } from 'node:path';
import { build } from 'vite';
import { describe, expect, test } from 'vitest';

const pkg = JSON.parse(readFileSync('package.json', 'utf8'));
const config = readFileSync('vite.config.mjs', 'utf8');
const makefile = readFileSync('../Makefile', 'utf8');

describe('Vite build output', () => {
  test('watch builds retain old hashed chunks until the server reloads its manifest', () => {
    expect(pkg.scripts.watch).toContain('--mode development');
    expect(config).toMatch(/emptyOutDir:\s*mode !== 'development'/);
  });

  test('starting the watcher stops stale watchers from this checkout', () => {
    expect(makefile).toMatch(/^web-components-watch:\s+kill-web-components-watch$/m);
  });

  test('the manifest embedded by GHC has stable key order across worker builds', async () => {
    const root = mkdtempSync(resolve(tmpdir(), 'vite-workers-'));
    try {
      writeFileSync(resolve(root, 'a.js'), 'self.postMessage("ready")');
      writeFileSync(resolve(root, 'index.js'), 'new Worker(new URL("./a.js", import.meta.url), { type: "module" })');
      const builds = await build({
        root, configFile: resolve(__dirname, '../vite.config.mjs'), logLevel: 'error',
        build: { write: false, sourcemap: false, rolldownOptions: { input: resolve(root, 'index.js') } },
      });
      const asset = [builds].flat().flatMap(b => 'output' in b ? b.output : []).find(a => a.fileName === 'manifest.json');
      if (asset?.type !== 'asset') throw new Error('Missing Vite manifest');
      const entries = Object.keys(JSON.parse(Buffer.from(asset.source).toString()));
      expect(entries).toHaveLength(2);
      expect(entries).toEqual([...entries].sort());
    } finally {
      rmSync(root, { recursive: true, force: true });
    }
  });
});
