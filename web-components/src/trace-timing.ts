export type LatencySegment = { leftPct: number; widthPct: number; color: string; label: string; ns: number };

export type Descendant = { startNs: number; duration: number; label: string; color: string; depth?: number };

/**
 * Where a row's time actually went, attributed exclusively.
 *
 * `latencySegments` paints each descendant in its own right, so nested spans overlap and the
 * same nanosecond is claimed by every ancestor of the span that spent it. For a summary that
 * is wrong twice over: the colours stack (the deepest, most specific span is painted under its
 * parents rather than over them) and the totals sum past the row. Here each instant belongs to
 * exactly one span: the deepest one covering it. Concurrent spans at the same depth are
 * attributed to the earliest starting span. Uncovered time is left to the caller's track.
 * Segments are disjoint, ordered, and merged across equal neighbours so their durations
 * can be summed without exceeding the window. This estimates elapsed-time attribution.
 */
export function exclusiveSegments(row: { startNs: number; duration: number }, descendants: Descendant[]): LatencySegment[] {
  if (!(row.duration > 0)) return [];
  const rowEnd = row.startNs + row.duration;
  const spans = descendants
    .map((d) => ({ from: Math.max(row.startNs, d.startNs), to: Math.min(rowEnd, d.startNs + Math.max(0, d.duration)), d }))
    .filter((s) => s.to > s.from)
    .sort((a, b) => a.from - b.from);
  if (!spans.length) return [];

  const bounds = [...new Set(spans.flatMap((s) => [s.from, s.to]))].sort((a, b) => a - b);
  const parts: { from: number; to: number; label: string; color: string }[] = [];
  let next = 0;
  let active: typeof spans = [];
  for (let i = 0; i < bounds.length - 1; i++) {
    const [from, to] = [bounds[i], bounds[i + 1]];
    while (next < spans.length && spans[next].from <= from) active.push(spans[next++]);
    active = active.filter((s) => s.to > from);
    let win: (typeof spans)[number] | undefined;
    for (const s of active) if (!win || (s.d.depth ?? 1) > (win.d.depth ?? 1)) win = s;
    if (!win) continue;
    const prev = parts[parts.length - 1];
    if (prev && prev.to === from && prev.label === win.d.label && prev.color === win.d.color) prev.to = to;
    else parts.push({ from, to, label: win.d.label, color: win.d.color });
  }
  return parts.map((p) => ({
    leftPct: ((p.from - row.startNs) / row.duration) * 100,
    widthPct: ((p.to - p.from) / row.duration) * 100,
    color: p.color,
    label: p.label,
    ns: p.to - p.from,
  }));
}
