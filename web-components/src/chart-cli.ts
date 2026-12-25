#!/usr/bin/env bun
// CLI wrapper: reads ECharts options from stdin, outputs PNG to stdout
// Colors are now set server-side in Haskell (Utils.getSeriesColorHex)
// Usage: echo '{"echarts": {...}}' | bun run chart-cli.ts

import { createCanvas } from "@napi-rs/canvas";
import * as echarts from "echarts";
import { preparePngOptions, type PngProfile, type PngMode } from "./chart-png-options";
import { reviveFunctions } from "./chart-functions";
import { geomapOptions, registerWorld } from "./geomap";
import { funnelOptions, retentionOptions, sankeyOptions } from "./analytics";
import { formatNumber, formatBytes, convertToNanoseconds, formatDuration } from "./stat-value";
import world from "../../static/public/assets/deps/world-110m.json";

export interface RenderInput {
  echarts: any;
  width?: number;
  height?: number;
  theme?: string;
  darkMode?: boolean;
  profile?: PngProfile;
  mode?: PngMode;
}

// Charts drawn in layers (progressive/large series, zlevel) ask zrender for more canvases; without this it
// builds them from a DOM that is not here and the render dies, a 500 on /widget.png.
echarts.setPlatformAPI({ createCanvas: () => createCanvas(1, 1) as any });

// Global formatters for ECharts callbacks (referenced in Haskell-generated formatter strings)
Object.assign(globalThis, { formatNumber, formatBytes, convertToNanoseconds, formatDuration });


export function renderPng(input: RenderInput): Buffer {
  const { echarts: options, width = 900, height = 300, theme = "default", darkMode = false, profile = "standard", mode = "chart" } = input;

  if (process.env.DEBUG_CHART) console.error("INPUT:", JSON.stringify(input, null, 2));

  const canvas = createCanvas(Math.min(Math.max(width, 100), 2000), Math.min(Math.max(height, 100), 2000));
  const chart = echarts.init(canvas as any, darkMode ? "dark" : theme);

  let finalOptions = mode === "table" ? options : reviveFunctions(options);
  finalOptions.animation = false;
  preparePngOptions(finalOptions, canvas.width, canvas.height, darkMode, profile, mode);
  // The page's theme tokens, as hex: there is no stylesheet to read them from here.
  const styles = darkMode
    ? { brandColor: "#4f86f7", textColor: "#cbd5e1", tooltipBg: "#111827", tooltipBorderColor: "#2a2f3a", errorColor: "#f87171", strokeStrong: "#64748b" }
    : { brandColor: "#0d64ff", textColor: "#334155", tooltipBg: "#ffffff", tooltipBorderColor: "#d3d6e4", errorColor: "#dc2626", strokeStrong: "#94a3b8" };
  const kind = finalOptions.series?.[0]?.type, source = finalOptions.dataset?.source ?? [];
  if (kind === "map") {
    registerWorld(echarts, world);
    finalOptions = { ...geomapOptions(echarts, finalOptions, source, "", styles), tooltip: { show: false } };
  } else if (["funnel", "retention", "sankey"].includes(kind)) {
    // An analysis returns `persons`; a funnel widget over a plain `summarize` predates them and stays bars.
    if (!(source[0] ?? []).includes("persons")) finalOptions.series.forEach((s: any) => (s.type = "bar"));
    else finalOptions = { ...(kind === "funnel" ? funnelOptions(finalOptions, source, styles) : kind === "retention" ? retentionOptions(echarts, finalOptions, source, styles) : sankeyOptions(finalOptions, source, styles)), tooltip: { show: false } };
  }

  if (process.env.DEBUG_CHART) console.error("FINAL OPTIONS:", JSON.stringify(finalOptions, (_, value) => typeof value === "function" ? value.toString() : value, 2));

  chart.setOption(finalOptions);
  try { return canvas.toBuffer("image/png"); } finally { chart.dispose(); }
}

async function main() {
  const chunks: Buffer[] = [];
  for await (const chunk of Bun.stdin.stream()) chunks.push(Buffer.from(chunk));
  await Bun.write(Bun.stdout, renderPng(JSON.parse(Buffer.concat(chunks).toString("utf-8"))));
}

if (import.meta.main) main().catch((e) => { console.error(e); process.exit(1); });
