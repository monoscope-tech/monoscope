// Pure helpers for a timeseries_stat widget's big number and for chart number
// formatting. Kept side-effect free so they can be unit-tested directly and
// reused by widgets.ts. The big number is computed entirely client-side; the
// SummarizeBy tags ('rate'/'mean'/…) match the Haskell enum in
// src/Pkg/Components/Widget.hs that the dashboard YAML's summarize_by parses to.

/** Format numbers with magnitude suffixes for chart/stat display. */
export const formatNumber = (n: number | null | undefined): string => {
  if (n == null || !Number.isFinite(n)) return 'N/A'; // guard first: NaN/Infinity must not reach the DOM. Loose type matches untyped JS callers.
  const abs = Math.abs(n);
  if (abs >= 1_000_000_000) return `${(n / 1_000_000_000).toFixed(1)}B`;
  if (abs >= 1_000_000) return `${(n / 1_000_000).toFixed(1)}M`;
  if (abs >= 1_000) return `${(n / 1_000).toFixed(1)}K`;
  if (!Number.isInteger(n)) {
    if (abs >= 100) return Math.round(n).toString();
    if (abs >= 10) return parseFloat(n.toFixed(1)).toString();
    // Two significant digits below 0.1, so an axis stepping by 0.005 does not repeat a label.
    return parseFloat(abs < 0.1 ? n.toPrecision(2) : n.toFixed(2)).toString();
  }
  return n.toString();
};

/**
 * Format a byte count in binary units, matching `Pages.Containers.formatBytes` so a chart axis
 * and the table beneath it agree.
 *
 * Without this a memory chart's axis ran through formatNumber and read "1.0B" for a gigabyte —
 * B for "billion", directly under a table reading "1 GiB" for the same value, on a widget that
 * had declared its unit as bytes.
 */
export const formatBytes = (n: number | null | undefined): string => {
  if (n == null || !Number.isFinite(n)) return 'N/A';
  const units = ['B', 'KiB', 'MiB', 'GiB', 'TiB', 'PiB'];
  let v = n;
  let i = 0;
  while (Math.abs(v) >= 1024 && i < units.length - 1) {
    v /= 1024;
    i += 1;
  }
  // One decimal, but never a bare ".0" — "1 GiB", not "1.0 GiB".
  return `${parseFloat(v.toFixed(1))} ${units[i]}`;
};

/** Unit strings that mean "a count of bytes": OTel's `By` plus the spelling our widgets use. */
export const BYTE_UNITS = new Set(['By', 'by', 'bytes', 'byte', 'B']);

/** Convert a value in a time unit (h, m, s, ms, μs/us, ns) to nanoseconds. */
export const convertToNanoseconds = (value: number, unit: string): number => {
  const f: Record<string, number> = { h: 3_600_000_000_000, m: 60_000_000_000, s: 1_000_000_000, ms: 1_000_000, μs: 1_000, us: 1_000, ns: 1 };
  return value * (f[unit] || 1);
};

// Descending [threshold-ns, suffix] steps; first step whose threshold ns clears wins.
const DURATION_STEPS: [number, string][] = [
  [3_600_000_000_000, 'h'],
  [60_000_000_000, 'm'],
  [1_000_000_000, 's'],
  [1_000_000, 'ms'],
  [1_000, 'μs'],
];

/** A nanosecond duration in its largest unit that is at least 1, as [value, unit]. */
export const scaleDuration = (ns: number): [number, string] => {
  const step = DURATION_STEPS.find(([t]) => ns >= t);
  return step ? [ns / step[0], step[1]] : [ns, 'ns'];
};

/** Format a nanosecond duration into a human-readable unit (matches Utils.hs). */
export const formatDuration = (ns: number): string => {
  if (ns == null || !Number.isFinite(ns)) return 'N/A'; // guard first, mirroring formatNumber, so NaN/Infinity never renders as "NaNns"
  const [v, unit] = scaleDuration(ns);
  return `${v.toFixed(unit === 'ns' ? 0 : 1)}${unit}`;
};

/** Axis ticks in the one unit the axis maximum reads in ("2.5m … 0.5m, 0"), not one unit per tick. */
export const durationAxisFormatter = (maxNs: number) => {
  const step = DURATION_STEPS.find(([t]) => maxNs >= t) ?? [1, 'ns'];
  return (ns: number) => (ns === 0 ? '0' : `${parseFloat((ns / step[0]).toFixed(1))}${step[1]}`);
};

// Units that format as a duration. NB: 'm' here is minutes, not meters.
export const DURATION_UNITS = new Set(['ns', 'μs', 'us', 'ms', 's', 'm', 'h']);

export type StatAggregates = { min: number; max: number; sum: number; count: number; mean: number; last: number };

/**
 * Pick the representative scalar for a timeseries_stat's big number. Summing
 * per-bin values only makes sense for additive counts; rates/percentages/
 * latencies must be averaged ('mean') or rate-derived ('rate', events/min over
 * the window), never summed. `from`/`to` are in ms.
 */
export const statScalar = (stats: Partial<StatAggregates>, summarizeBy: string, from?: number, to?: number): number => {
  switch (summarizeBy) {
    case 'rate': {
      const minutes = from != null && to != null && to > from ? (to - from) / 60000 : 0;
      return minutes > 0 ? Number(stats.sum) / minutes : NaN; // degenerate window → N/A, not a wrong-unit raw sum
    }
    case 'mean': return Number(stats.mean);
    case 'max': return Number(stats.max);
    case 'min': return Number(stats.min);
    case 'count': return Number(stats.count);
    case 'last': return Number(stats.last); // newest bin, for gauges (bytes, queue depth)
    default: return Number(stats.sum);
  }
};

/** Currency symbols lead their amount: "$0.06", not "0.06 $". */
const CURRENCY_UNITS = new Set(['$', '€', '£']);

/** Format a stat scalar for display, with its unit (duration-aware). */
export const formatStatValue = (value: number, unit: string, decimals?: number | null): string => {
  if (value == null || !Number.isFinite(value)) return 'N/A';
  if (DURATION_UNITS.has(unit)) return formatDuration(convertToNanoseconds(value, unit));
  if (BYTE_UNITS.has(unit)) return formatBytes(value);
  const prefix = CURRENCY_UNITS.has(unit) ? unit : '';
  const suffix = prefix ? '' : (({ '': '', '1': '', '{}': '', By: ' bytes' } as Record<string, string>)[unit] ?? ` ${unit}`);
  if (decimals != null) return `${prefix}${value.toLocaleString('en-US', { minimumFractionDigits: decimals, maximumFractionDigits: decimals })}${suffix}`;
  if (value === 1 && /^[a-z]{2,}s$/i.test(unit)) return `1 ${unit.slice(0, -1)}`;
  // Stats keep two decimals, as the server's formatStatValue does. A non-zero value below that (a rare error rate) must not read as 0.
  return value > 0 && value < 0.01 ? `<${prefix}0.01${suffix}` : `${prefix}${formatNumber(parseFloat(value.toFixed(2)))}${suffix}`;
};
