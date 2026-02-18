import React from 'react';
import type { NarrativeScenePatch, NarrativeTimelineNode } from '@/types/bundle';

type NodeView = {
  seq: number;
  event: string;
  text: string;
  node_id: string;
  series_path: string;
  source_line: number | null;
  position: { x: number; y: number; z: number };
};

const EVENT_COLORS: Record<string, string> = {
  paragraph: '#6070c0',
  insight: '#c8a951',
  revelation: '#c44a2a',
  covenant: '#3d9e6e',
  verse: '#9060c0',
  question: '#c87820',
  warning: '#c04030',
  healing: '#40a070',
  vision: '#5090c8',
  closing: '#888098',
  character: '#606080',
  series_start: '#7a6330',
  series_end: '#7a6330',
  preamble: '#7a6330',
};

function evColor(ev: string) {
  return EVENT_COLORS[ev] || '#707090';
}

function shortSha(s: string) {
  if (!s) return '—';
  if (s.length < 20) return s;
  return `${s.slice(0, 13)}…${s.slice(-8)}`;
}

function stableHash32(str: string) {
  let h = 0x811c9dc5;
  for (let i = 0; i < str.length; i++) {
    h ^= str.charCodeAt(i);
    h = Math.imul(h, 0x01000193);
  }
  return h >>> 0;
}

function mulberry32(seed: number) {
  let a = seed >>> 0;
  return () => {
    a |= 0;
    a = (a + 0x6d2b79f5) | 0;
    let t = Math.imul(a ^ (a >>> 15), 1 | a);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

function joinNodes(timeline: NarrativeTimelineNode[], scene: NarrativeScenePatch | null): NodeView[] {
  const idx = new Map<string, { x: number; y: number; z: number }>();
  const ents = scene?.entities ?? [];
  for (const e of ents) {
    if (!e?.id) continue;
    const pos = e.position ?? {};
    if (typeof pos.x === 'number' && typeof pos.z === 'number') {
      idx.set(e.id, {
        x: pos.x,
        y: typeof pos.y === 'number' ? pos.y : 0.5,
        z: pos.z,
      });
    }
  }

  const out: NodeView[] = [];
  for (const row of timeline) {
    const nodeId = row.node_id || `canon:${row.series_path}#L${row.source_line ?? 0}`;
    const pos = idx.get(nodeId);
    let position: { x: number; y: number; z: number };
    if (pos) {
      position = pos;
    } else {
      const rng = mulberry32(stableHash32(nodeId));
      position = { x: rng(), y: rng(), z: rng() };
    }
    out.push({
      seq: Number(row.seq) || 0,
      event: String(row.event || 'unknown'),
      text: String(row.text || ''),
      node_id: nodeId,
      series_path: String(row.series_path || 'unknown'),
      source_line: typeof row.source_line === 'number' ? row.source_line : null,
      position,
    });
  }
  out.sort((a, b) => a.seq - b.seq);
  return out;
}

function CanvasPlot({ nodes, onSelect }: { nodes: NodeView[]; onSelect: (n: NodeView) => void }) {
  const canvasRef = React.useRef<HTMLCanvasElement | null>(null);
  const [zoom, setZoom] = React.useState(1);
  const [pan, setPan] = React.useState({ x: 0, y: 0 });
  const dragRef = React.useRef<{ dragging: boolean; x: number; y: number }>({ dragging: false, x: 0, y: 0 });

  const draw = React.useCallback(() => {
    const canvas = canvasRef.current;
    if (!canvas) return;
    const ctx = canvas.getContext('2d');
    if (!ctx) return;

    const rect = canvas.getBoundingClientRect();
    const dpr = window.devicePixelRatio || 1;
    canvas.width = Math.max(1, Math.floor(rect.width * dpr));
    canvas.height = Math.max(1, Math.floor(rect.height * dpr));
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);

    ctx.clearRect(0, 0, rect.width, rect.height);

    // Grid
    ctx.strokeStyle = 'rgba(200,169,81,0.06)';
    ctx.lineWidth = 1;
    for (let i = 0; i <= 10; i++) {
      const x = (i / 10) * rect.width;
      const y = (i / 10) * rect.height;
      ctx.beginPath(); ctx.moveTo(x, 0); ctx.lineTo(x, rect.height); ctx.stroke();
      ctx.beginPath(); ctx.moveTo(0, y); ctx.lineTo(rect.width, y); ctx.stroke();
    }

    function worldToScreen(nx: number, nz: number): [number, number] {
      const margin = 40;
      const w = rect.width - margin * 2;
      const h = rect.height - margin * 2;
      return [
        margin + nx * w * zoom + pan.x,
        margin + nz * h * zoom + pan.y,
      ];
    }

    // Edges between adjacent seq
    const ordered = [...nodes].sort((a, b) => a.seq - b.seq);
    ctx.strokeStyle = 'rgba(200,169,81,0.10)';
    ctx.lineWidth = 0.6;
    for (let i = 1; i < ordered.length; i++) {
      const a = ordered[i - 1];
      const b = ordered[i];
      const [ax, ay] = worldToScreen(a.position.x, a.position.z);
      const [bx, by] = worldToScreen(b.position.x, b.position.z);
      ctx.beginPath(); ctx.moveTo(ax, ay); ctx.lineTo(bx, by); ctx.stroke();
    }

    // Nodes
    for (const n of nodes) {
      const [x, y] = worldToScreen(n.position.x, n.position.z);
      const col = evColor(n.event);
      const r = n.event === 'covenant' ? 7 : (n.event === 'revelation' || n.event === 'insight') ? 6 : 4;

      // Glow
      const grd = ctx.createRadialGradient(x, y, 0, x, y, r * 3);
      grd.addColorStop(0, `${col}44`);
      grd.addColorStop(1, `${col}00`);
      ctx.fillStyle = grd;
      ctx.beginPath(); ctx.arc(x, y, r * 3, 0, Math.PI * 2); ctx.fill();

      ctx.fillStyle = `${col}cc`;
      ctx.strokeStyle = col;
      ctx.lineWidth = 1;
      ctx.beginPath(); ctx.arc(x, y, r, 0, Math.PI * 2); ctx.fill(); ctx.stroke();
    }
  }, [nodes, pan.x, pan.y, zoom]);

  React.useEffect(() => {
    draw();
    const onResize = () => draw();
    window.addEventListener('resize', onResize);
    return () => window.removeEventListener('resize', onResize);
  }, [draw]);

  function findNodeAt(mx: number, my: number): NodeView | null {
    const canvas = canvasRef.current;
    if (!canvas) return null;
    const rect = canvas.getBoundingClientRect();

    const margin = 40;
    const w = rect.width - margin * 2;
    const h = rect.height - margin * 2;
    const worldToScreen = (nx: number, nz: number): [number, number] => [
      margin + nx * w * zoom + pan.x,
      margin + nz * h * zoom + pan.y,
    ];

    for (const n of nodes) {
      const [x, y] = worldToScreen(n.position.x, n.position.z);
      if (Math.hypot(mx - x, my - y) < 10) return n;
    }
    return null;
  }

  return (
    <div className="rounded-lg border border-gray-700 bg-gray-950/30 overflow-hidden">
      <canvas
        ref={canvasRef}
        className="w-full h-[360px] block cursor-grab"
        onMouseDown={(e) => {
          const rect = (e.target as HTMLCanvasElement).getBoundingClientRect();
          dragRef.current = { dragging: true, x: e.clientX - rect.left, y: e.clientY - rect.top };
        }}
        onMouseUp={() => {
          dragRef.current.dragging = false;
        }}
        onMouseLeave={() => {
          dragRef.current.dragging = false;
        }}
        onMouseMove={(e) => {
          const canvas = canvasRef.current;
          if (!canvas) return;
          const rect = canvas.getBoundingClientRect();
          const mx = e.clientX - rect.left;
          const my = e.clientY - rect.top;
          if (dragRef.current.dragging) {
            setPan((p) => ({ x: p.x + (mx - dragRef.current.x), y: p.y + (my - dragRef.current.y) }));
            dragRef.current.x = mx;
            dragRef.current.y = my;
            return;
          }
          const hit = findNodeAt(mx, my);
          (e.currentTarget as HTMLCanvasElement).style.cursor = hit ? 'pointer' : 'grab';
        }}
        onClick={(e) => {
          const canvas = canvasRef.current;
          if (!canvas) return;
          const rect = canvas.getBoundingClientRect();
          const mx = e.clientX - rect.left;
          const my = e.clientY - rect.top;
          const hit = findNodeAt(mx, my);
          if (hit) onSelect(hit);
        }}
        onWheel={(e) => {
          e.preventDefault();
          const factor = e.deltaY > 0 ? 0.9 : 1.1;
          setZoom((z) => Math.max(0.3, Math.min(5, z * factor)));
        }}
      />
    </div>
  );
}

export default function NarrativeViewer({
  timeline,
  scenePatch,
  bundleRunId,
}: {
  timeline: NarrativeTimelineNode[] | null;
  scenePatch: NarrativeScenePatch | null;
  bundleRunId?: string | null;
}) {
  if (!timeline) {
    return <div className="text-sm text-gray-400">No narrative artifacts in this bundle (`narrative.timeline.ndjson` missing).</div>;
  }

  const nodes = joinNodes(timeline, scenePatch);
  const [selected, setSelected] = React.useState<NodeView | null>(nodes[0] ?? null);

  const seriesCounts = React.useMemo(() => {
    const m = new Map<string, number>();
    for (const n of nodes) m.set(n.series_path, (m.get(n.series_path) || 0) + 1);
    return m;
  }, [nodes]);

  const covenantCount = nodes.filter((n) => n.event === 'covenant').length;

  return (
    <div className="space-y-4">
      <div className="flex flex-wrap items-center gap-3">
        <div className="text-sm font-semibold text-gray-100">Narrative</div>
        <div className="text-xs text-gray-400">nodes: {nodes.length}</div>
        <div className="text-xs text-gray-400">series: {seriesCounts.size}</div>
        <div className="text-xs text-gray-400">covenants: {covenantCount}</div>
        <div className="text-xs text-gray-500">run: {bundleRunId ? shortSha(bundleRunId) : '—'}</div>
      </div>

      <CanvasPlot nodes={nodes} onSelect={setSelected} />

      <div className="grid grid-cols-1 lg:grid-cols-2 gap-4">
        <div className="rounded-lg border border-gray-700 bg-gray-950/20 p-3 max-h-[360px] overflow-auto">
          <div className="text-xs font-semibold text-gray-200 mb-2">Timeline</div>
          <div className="space-y-1">
            {nodes.slice(0, 1200).map((n) => {
              const active = selected?.node_id === n.node_id;
              return (
                <button
                  key={n.node_id}
                  type="button"
                  className={`w-full text-left px-2 py-2 rounded-md border ${
                    active ? 'border-indigo-400/60 bg-indigo-500/10' : 'border-gray-800 bg-gray-900/10 hover:bg-gray-900/30'
                  }`}
                  onClick={() => setSelected(n)}
                >
                  <div className="flex items-center gap-2">
                    <div className="text-[11px] text-gray-500 w-10 text-right">{n.seq}</div>
                    <div
                      className="text-[10px] uppercase tracking-wider px-1.5 py-0.5 rounded"
                      style={{ background: `${evColor(n.event)}22`, color: evColor(n.event) }}
                    >
                      {n.event}
                    </div>
                    <div className="text-xs text-gray-300 truncate">{n.text || n.node_id}</div>
                  </div>
                  <div className="text-[11px] text-gray-500 mt-1 truncate">{n.series_path}{n.source_line ? ` · L${n.source_line}` : ''}</div>
                </button>
              );
            })}
          </div>
        </div>

        <div className="rounded-lg border border-gray-700 bg-gray-950/20 p-3">
          <div className="text-xs font-semibold text-gray-200 mb-2">Selected Node</div>
          {!selected ? (
            <div className="text-sm text-gray-400">None</div>
          ) : (
            <div className="space-y-2">
              <div className="flex items-center gap-2">
                <div
                  className="text-[10px] uppercase tracking-wider px-1.5 py-0.5 rounded"
                  style={{ background: `${evColor(selected.event)}22`, color: evColor(selected.event) }}
                >
                  {selected.event}
                </div>
                <div className="text-xs text-gray-400">seq {selected.seq}</div>
              </div>
              <div className="text-sm text-gray-100 leading-relaxed italic">{selected.text || '(no text)'}</div>
              <div className="text-xs text-gray-500">
                {selected.series_path}{selected.source_line ? ` · line ${selected.source_line}` : ''}
              </div>
              <div className="text-xs text-gray-500 break-all">{selected.node_id}</div>
            </div>
          )}
        </div>
      </div>
    </div>
  );
}

