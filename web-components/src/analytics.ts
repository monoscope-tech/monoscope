import escape from 'lodash/escape';
import { formatDuration, formatNumber } from './stat-value';

// Product analytics charts. Each reads the text rows its KQL operator returns (Parser.analysisColumns):
//   funnel    → step, label, [breakdown], persons, p50_convert_ms, p95_duration_ms, error_rate, sample_trace_id
//   retention → cohort (epoch s), offset, persons; offset 0 is the cohort's size
//   paths     → depth, source, target, persons; a target of `$exit` is where people left
export type AnalyticsStyles = { brandColor: string; textColor: string; tooltipBg: string; tooltipBorderColor: string; errorColor: string; strokeStrong: string };

type Source = unknown[][];
const columns = (source: Source) => {
  const header = (source[0] ?? []).map(String);
  return { rows: source.slice(1), at: (name: string) => header.indexOf(name) };
};
const pct = (n: number, of: number) => (of > 0 ? (n * 100) / of : 0);
const pctText = (p: number) => `${p >= 10 || p === 0 ? Math.round(p) : p.toFixed(1)}%`;
// Person counts on head-sampled data undercount by an unknown amount; the chart says so in words.
const sampledBadge = (source: Source, styles: AnalyticsStyles) => {
  const { rows, at } = columns(source);
  const share = Math.max(0, ...rows.map((r) => Number(r[at('sampled_share')]) || 0));
  return share > 0.01 ? [{ type: 'text', right: 4, top: 2, z: 10, style: { text: `≈ Approximate: ${pctText(share * 100)} of people have sampled traces`, fill: styles.textColor, fontSize: 10 } }] : [];
};
const blank = (opt: any, source: Source, styles: AnalyticsStyles) => ({ ...opt, dataset: undefined, legend: { show: false }, xAxis: { show: false }, yAxis: { show: false }, graphic: sampledBadge(source, styles) });

// Stepped bars, one series per breakdown value (the five largest at step 1). A step with errors says so in
// its label as well as its colour, so it never rests on colour alone.
export const funnelOptions = (opt: any, source: Source, styles: AnalyticsStyles) => {
  const { rows, at } = columns(source);
  const bd = at('breakdown');
  const steps = [...new Map(rows.map((r) => [Number(r[0]), String(r[1])])).entries()].sort(([a], [b]) => a - b);
  const groupOf = (r: unknown[]) => (bd < 0 ? '' : String(r[bd]));
  const firsts = new Map(rows.filter((r) => Number(r[0]) === 1).map((r) => [groupOf(r), Number(r[at('persons')])]));
  const groups = [...firsts.entries()].sort(([, a], [, b]) => b - a).slice(0, 5).map(([g]) => g);
  const series = groups.map((g) => {
    let prev = firsts.get(g) ?? 0;
    const data = steps.map(([s, label]) => {
      const r = rows.find((x) => Number(x[0]) === s && groupOf(x) === g);
      const n = r ? Number(r[at('persons')]) : 0;
      const d = { value: n, label, ofFirst: pct(n, firsts.get(g) ?? 0), ofPrev: pct(n, prev), p50: Number(r?.[at('p50_convert_ms')]), p95: Number(r?.[at('p95_duration_ms')]), err: Number(r?.[at('error_rate')]) || 0, trace: r?.[at('sample_trace_id')] };
      prev = n;
      // A breakdown's series keep their palette colours so the legend reads; one series is brand blue.
      return { ...d, itemStyle: { color: d.err > 0.05 ? styles.errorColor : groups.length > 1 ? undefined : styles.brandColor, borderRadius: [3, 3, 0, 0] } };
    });
    return {
      type: 'bar', name: g || 'All', data, barMaxWidth: 56, barCategoryGap: '30%', showBackground: true, backgroundStyle: { color: styles.tooltipBorderColor, opacity: 0.35 },
      label: { show: true, position: 'top', color: styles.textColor, fontSize: 11, formatter: ({ data: d }: any) => `${pctText(d.ofFirst)}${d.err > 0 ? `  ⚠ ${pctText(d.err * 100)} err` : ''}` },
    };
  });
  const tip = ({ data: d, seriesName }: any) =>
    [`<b>${escape(d.label)}</b>${groups.length > 1 ? ` · ${escape(seriesName)}` : ''}`, `${formatNumber(d.value)} people · ${pctText(d.ofFirst)} of step 1 · ${pctText(d.ofPrev)} of previous`,
      Number.isFinite(d.p50) && d.p50 > 0 ? `Median time to reach: ${formatDuration(d.p50 * 1e6)}` : '', Number.isFinite(d.p95) ? `p95 duration: ${formatDuration(d.p95 * 1e6)}` : '',
      `Error rate: ${pctText(d.err * 100)}`].filter(Boolean).join('<br/>');
  return {
    ...blank(opt, source, styles),
    legend: { show: groups.length > 1, bottom: 0, textStyle: { color: styles.textColor } },
    grid: { left: 8, right: 8, top: 24, bottom: groups.length > 1 ? 44 : 24, containLabel: true },
    // `url.path == "/signup"` reads as `/signup` on the axis; the tooltip keeps the whole condition.
    xAxis: { type: 'category', data: steps.map(([s, l]) => `${s}. ${/^[\w.]+\s*==\s*"(.*)"$/.exec(l)?.[1] ?? l}`), axisTick: { show: false }, axisLabel: { color: styles.textColor, fontSize: 11, width: 140, overflow: 'truncate', interval: 0 } },
    yAxis: { type: 'value', show: true, splitLine: { lineStyle: { color: styles.tooltipBorderColor, type: 'dashed' } }, axisLabel: { color: styles.textColor, formatter: (v: number) => formatNumber(v) } },
    tooltip: { ...opt.tooltip, trigger: 'item', formatter: tip },
    series,
  };
};

// Cohort grid: a row per cohort, a column per period after it. Periods that have not happened yet stay blank, not 0%.
export const retentionOptions = (ec: any, opt: any, source: Source, styles: AnalyticsStyles) => {
  const { rows } = columns(source);
  const cohorts = [...new Set(rows.map((r) => Number(r[0])))].sort((a, b) => a - b);
  const size = new Map(rows.filter((r) => Number(r[1]) === 0).map((r) => [Number(r[0]), Number(r[2])]));
  const offsets = Math.max(0, ...rows.map((r) => Number(r[1])));
  const shade = (p: number) => ec.color.lerp(0.12 + 0.68 * (p / 100), [styles.tooltipBg, styles.brandColor]);
  const data = rows.map(([c, o, n]) => {
    const p = pct(Number(n), size.get(Number(c)) ?? 0);
    return { value: [Number(o), cohorts.indexOf(Number(c)), p], n: Number(n), size: size.get(Number(c)) ?? 0 };
  });
  const day = (s: number) => ec.time.format(s * 1000, '{MMM} {d}', false);
  return {
    ...blank(opt, source, styles),
    grid: { left: 8, right: 8, top: 24, bottom: 8, containLabel: true },
    xAxis: { type: 'category', position: 'top', data: Array.from({ length: offsets + 1 }, (_, i) => (i === 0 ? 'Start' : `+${i}`)), axisTick: { show: false }, axisLine: { show: false }, axisLabel: { color: styles.textColor } },
    yAxis: { type: 'category', inverse: true, data: cohorts.map((c) => `${day(c)} · ${formatNumber(size.get(c) ?? 0)}`), axisTick: { show: false }, axisLine: { show: false }, axisLabel: { color: styles.textColor } },
    tooltip: { ...opt.tooltip, trigger: 'item', formatter: ({ data: d }: any) => `${day(cohorts[d.value[1]])} cohort, ${d.value[0] === 0 ? 'start' : `period +${d.value[0]}`}<br/><b>${pctText(d.value[2])}</b> · ${formatNumber(d.n)} of ${formatNumber(d.size)}` },
    // Cells are drawn, not a heatmap series: those need a visualMap and do not render in chart-cli's canvas.
    series: [{
      type: 'custom', data, encode: { x: 0, y: 1 },
      renderItem: (_: unknown, api: any) => {
        const [x, y] = api.coord([api.value(0), api.value(1)]), [w, h] = api.size([1, 1]), p = api.value(2);
        return { type: 'group', children: [
          { type: 'rect', shape: { x: x - w / 2 + 2, y: y - h / 2 + 2, width: w - 4, height: h - 4, r: 4 }, style: { fill: shade(p) } },
          { type: 'text', style: { text: pctText(p), x, y, align: 'center', verticalAlign: 'middle', fill: p > 55 ? '#ffffff' : styles.textColor, fontSize: 11 } },
        ] };
      },
    }],
  };
};

// Paths as a Sankey: a node per (step, value), the `top` busiest per step kept and the rest folded into "Other".
export const sankeyOptions = (opt: any, source: Source, styles: AnalyticsStyles, top = 10) => {
  const { rows } = columns(source);
  const edges = rows.map(([d, s, t, n]) => ({ depth: Number(d), src: String(s), dst: String(t), n: Number(n) }));
  const weight = new Map<string, number>();
  const add = (k: string, n: number) => weight.set(k, (weight.get(k) ?? 0) + n);
  edges.forEach((e) => { if (e.depth === 1) add(`0|${e.src}`, e.n); add(`${e.depth}|${e.dst}`, e.n); });
  const keep = new Set([...weight.entries()].sort(([, a], [, b]) => b - a).filter(([k], _, all) => all.filter(([j]) => j.split('|')[0] === k.split('|')[0]).findIndex(([j]) => j === k) < top).map(([k]) => k));
  const id = (level: number, v: string) => (v === '$exit' ? `${level}|$exit` : keep.has(`${level}|${v}`) ? `${level}|${v}` : `${level}|Other`);
  const links = new Map<string, number>();
  edges.forEach((e) => {
    const k = `${id(e.depth - 1, e.src)}→${id(e.depth, e.dst)}`;
    links.set(k, (links.get(k) ?? 0) + e.n);
  });
  const total = edges.filter((e) => e.depth === 1).reduce((a, e) => a + e.n, 0);
  const nodes = [...new Set([...links.keys()].flatMap((k) => k.split('→')))];
  const name = (k: string) => k.slice(k.indexOf('|') + 1);
  return {
    ...blank(opt, source, styles),
    tooltip: { ...opt.tooltip, trigger: 'item', formatter: (p: any) => p.dataType === 'edge' ? `${escape(name(p.data.source))} → ${escape(name(p.data.target))}<br/><b>${formatNumber(p.data.value)}</b> · ${pctText(pct(p.data.value, total))}` : `${escape(name(p.name))}<br/><b>${formatNumber(p.value)}</b> · ${pctText(pct(p.value, total))}` },
    series: [{
      type: 'sankey', left: 8, right: 120, top: 8, bottom: 8, nodeAlign: 'left', nodeGap: 10, draggable: false, emphasis: { focus: 'adjacency' },
      data: nodes.map((k) => ({ name: k, itemStyle: { color: name(k) === '$exit' || name(k) === 'Other' ? styles.strokeStrong : styles.brandColor, borderWidth: 0 } })),
      links: [...links].map(([k, value]) => ({ source: k.split('→')[0], target: k.split('→')[1], value })),
      lineStyle: { color: 'gradient', opacity: 0.25, curveness: 0.5 },
      label: { color: styles.textColor, fontSize: 11, formatter: (p: any) => `${name(p.name) === '$exit' ? 'Exit' : name(p.name)}  ${pctText(pct(p.value, total))}` },
    }],
  };
};

// The filters before a query's analysis, so a click can open the events behind a step, cell or node.
export const analysisFilters = (query: string) => (/^\s*(funnel|retention|paths)\b/.test(query) ? '' : query.split(/\|\s*(?=(funnel|retention|paths)\b)/)[0].trim());

// A flow node's busiest onward path, as funnel steps: the node, then the commonest next page while one
// exists that the path hasn't visited. `level` is the node's column (0 for the first page).
export const flowPathFrom = (source: Source, level: number, node: string, steps = 3): string[] => {
  const { rows } = columns(source);
  const path = [node];
  for (let depth = level + 1; path.length < steps; depth++) {
    const from = path[path.length - 1];
    const next = rows
      .filter((r) => Number(r[0]) === depth && String(r[1]) === from && String(r[2]) !== '$exit' && !path.includes(String(r[2])))
      .sort((a, b) => Number(b[3]) - Number(a[3]))[0];
    if (!next) break;
    path.push(String(next[2]));
  }
  return path;
};

// Where people went after a funnel step: flows from it, counted by the funnel's person, over the field the step names.
export const nextFlowsQuery = (query: string, step: string) => {
  const by = /\bfunnel\b.*?\bby\s+([\w.]+)/.exec(query)?.[1];
  const field = /^([\w.]+)\s*==/.exec(step)?.[1] ?? 'attributes.url.path';
  return [analysisFilters(query), `paths${by ? ` by ${by}` : ''} node ${field} from (${step}) depth 3`].filter(Boolean).join(' | ');
};
export const analysisNodeField = (query: string) => /\bpaths\b.*?\bnode\s+([\w.]+)/.exec(query)?.[1];
export const analysisTop = (query: string) => Number(/\bpaths\b.*?\btop\s+(\d+)/.exec(query)?.[1] ?? 10);
