#!/usr/bin/env bun
// CLI wrapper: reads ECharts options from stdin, outputs PNG to stdout.
// Usage: echo '{"echarts": {...}}' | bun run chart-cli.ts
// No import.meta.main guard: the deployed binary is `bun build --compile` output, and a skipped main would serve empty PNGs.
import { renderPng } from "./chart-render";

const chunks: Buffer[] = [];
for await (const chunk of Bun.stdin.stream()) chunks.push(Buffer.from(chunk));
await Bun.write(Bun.stdout, renderPng(JSON.parse(Buffer.concat(chunks).toString("utf-8"))));
