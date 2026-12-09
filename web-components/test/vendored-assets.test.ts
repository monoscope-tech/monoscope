import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { expect, test } from 'vitest';

// Vendored copies under static/ are invisible to lockfile scanners, so a stale one ships unnoticed
// (echarts 6.0.0 was served while package.json declared ^6.1.0, inside CVE-2026-45249's range).
const parse = (v: string) => v.split('.').map(Number);
const atLeast = (a: number[], b: number[]) => a[0] === b[0] && (a[1] > b[1] || (a[1] === b[1] && a[2] >= b[2]));

test('vendored echarts satisfies the version package.json declares', () => {
  const declared = JSON.parse(readFileSync(resolve(__dirname, '../package.json'), 'utf8')).dependencies.echarts as string;
  const vendored = readFileSync(resolve(__dirname, '../../static/public/assets/deps/echarts/echarts.min.js'), 'utf8').match(/version:"(\d+\.\d+\.\d+)"/)?.[1];
  expect(vendored, 'no version string in the vendored echarts.min.js').toBeDefined();
  expect(atLeast(parse(vendored!), parse(declared.replace(/^[\^~]/, '')))).toBe(true);
});
