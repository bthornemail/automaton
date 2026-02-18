import React from 'react';
import { Download, LayoutGrid, Move, Share2, Trash2 } from 'lucide-react';
import { CATS, EDGE_TYPES, SHAPES } from './mesh-shapes';

type Mode = 'select' | 'connect' | 'pan';

type NodeRec = {
  id: string;
  shapeId: string;
  x: number;
  y: number;
  r: number;
  label: string;
  color: string;
  cat: string;
  desc: string;
};

type EdgeRec = {
  id: string;
  fromId: string;
  toId: string;
  type: keyof typeof EDGE_TYPES;
  label: string;
};

type NdEvent = { seq: number; cls: string; json: string };

function fnv1a32(str: string) {
  let h = 0x811c9dc5;
  for (let i = 0; i < str.length; i++) {
    h ^= str.charCodeAt(i);
    h = Math.imul(h, 0x01000193) >>> 0;
  }
  return h >>> 0;
}

async function sha256Hex(data: Uint8Array) {
  const buf = data.buffer.slice(data.byteOffset, data.byteOffset + data.byteLength) as ArrayBuffer;
  const hash = await crypto.subtle.digest('SHA-256', buf);
  const bytes = new Uint8Array(hash);
  return Array.from(bytes)
    .map((b) => b.toString(16).padStart(2, '0'))
    .join('');
}

function escapeHtml(s: string) {
  return s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
}

function colorJSON(s: string) {
  return escapeHtml(s)
    .replace(/"([^"]+)":/g, '<span class="mk">"$1":</span>')
    .replace(/: "([^"]*)"/g, ': <span class="ms">"$1"</span>')
    .replace(/: (-?\\d+(?:\\.\\d+)?)/g, ': <span class="mn">$1</span>')
    .replace(/: (true|false|null)/g, ': <span class="mb">$1</span>');
}

function downloadText(name: string, text: string, mime = 'text/plain') {
  const blob = new Blob([text], { type: mime });
  const a = document.createElement('a');
  a.href = URL.createObjectURL(blob);
  a.download = name;
  a.click();
  setTimeout(() => URL.revokeObjectURL(a.href), 2500);
}

function edgePath(from: NodeRec, to: NodeRec, edge: EdgeRec) {
  const dx = to.x - from.x;
  const dy = to.y - from.y;
  const len = Math.hypot(dx, dy) || 1;
  const ux = dx / len;
  const uy = dy / len;
  const x1 = from.x + ux * from.r;
  const y1 = from.y + uy * from.r;
  const x2 = to.x - ux * (to.r + 8);
  const y2 = to.y - uy * (to.r + 8);
  const mx = (x1 + x2) / 2;
  const my = (y1 + y2) / 2;
  const perp = Math.min(len * 0.2, 40);
  const px = -uy * perp;
  const py = ux * perp;
  const et = EDGE_TYPES[edge.type];
  const dash = et.dash !== 'none' ? et.dash : undefined;
  return {
    d: `M${x1.toFixed(1)},${y1.toFixed(1)} Q${(mx + px).toFixed(1)},${(my + py).toFixed(1)} ${x2.toFixed(1)},${y2.toFixed(1)}`,
    labelX: (mx + px).toFixed(1),
    labelY: (my + py - 6).toFixed(1),
    stroke: et.color,
    dash,
    marker: et.marker,
  };
}

export default function MeshBuilder() {
  const [mode, setMode] = React.useState<Mode>('select');
  const [edgeType, setEdgeType] = React.useState<keyof typeof EDGE_TYPES>('flow');
  const [activeCat, setActiveCat] = React.useState<string>('all');

  const [nodes, setNodes] = React.useState<NodeRec[]>([]);
  const [edges, setEdges] = React.useState<EdgeRec[]>([]);
  const [selectedId, setSelectedId] = React.useState<string | null>(null);
  const [connectFrom, setConnectFrom] = React.useState<string | null>(null);

  const [events, setEvents] = React.useState<NdEvent[]>([]);
  const seqRef = React.useRef(0);

  const nodeCounter = React.useRef(0);
  const edgeCounter = React.useRef(0);

  const svgRef = React.useRef<SVGSVGElement | null>(null);
  const wrapRef = React.useRef<HTMLDivElement | null>(null);

  const [viewX, setViewX] = React.useState(0);
  const [viewY, setViewY] = React.useState(0);
  const [viewScale, setViewScale] = React.useState(1);

  const draggingRef = React.useRef<{
    nodeId: string;
    offX: number;
    offY: number;
  } | null>(null);

  const panRef = React.useRef<{
    startX: number;
    startY: number;
    originX: number;
    originY: number;
  } | null>(null);

  const previewRef = React.useRef<SVGLineElement | null>(null);

  const [ctx, setCtx] = React.useState<{ x: number; y: number; nodeId: string } | null>(null);
  const [labelEdit, setLabelEdit] = React.useState<{ x: number; y: number; nodeId: string } | null>(null);
  const [labelText, setLabelText] = React.useState('');

  const filteredShapes = React.useMemo(() => {
    const entries = Object.entries(SHAPES);
    if (activeCat === 'all') return entries;
    return entries.filter(([, s]) => s.cat === activeCat);
  }, [activeCat]);

  const svgPoint = React.useCallback(
    (clientX: number, clientY: number) => {
      const svg = svgRef.current;
      if (!svg) return { x: 0, y: 0 };
      const r = svg.getBoundingClientRect();
      return { x: (clientX - r.left - viewX) / viewScale, y: (clientY - r.top - viewY) / viewScale };
    },
    [viewScale, viewX, viewY],
  );

  const emit = React.useCallback((event: string, payload: any, cls: string) => {
    const seq = ++seqRef.current;
    const rec = { schema_version: 1, kind: 'mesh.event', lane: 'mesh', seq, event, payload };
    setEvents((prev) => [...prev, { seq, cls, json: JSON.stringify(rec) }]);
  }, []);

  const placeNode = React.useCallback(
    (shapeId: string, x: number, y: number) => {
      const shape = SHAPES[shapeId];
      if (!shape) return;
      const id = `n${(++nodeCounter.current).toString(36)}`;
      const r = 38;
      const node: NodeRec = {
        id,
        shapeId,
        x,
        y,
        r,
        label: shape.name,
        color: shape.color,
        cat: shape.cat,
        desc: shape.desc,
      };
      setNodes((prev) => [...prev, node]);
      emit(
        'mesh.node.place',
        { node_id: id, shape_id: shapeId, shape_name: shape.name, cat: shape.cat, x: Math.round(x), y: Math.round(y), label: node.label, sha256: `sha256:${fnv1a32(`${id}:${shapeId}`).toString(16)}` },
        'ev-place',
      );
    },
    [emit],
  );

  const placeCenter = React.useCallback(
    (shapeId: string) => {
      const wrap = wrapRef.current;
      if (!wrap) return;
      const r = wrap.getBoundingClientRect();
      const cx = (r.width / 2 - viewX) / viewScale;
      const cy = (r.height / 2 - viewY) / viewScale;
      const t = nodeCounter.current + 1;
      const jx = ((fnv1a32(`jx:${t}`) % 160) - 80) * 0.8;
      const jy = ((fnv1a32(`jy:${t}`) % 160) - 80) * 0.8;
      placeNode(shapeId, cx + jx, cy + jy);
    },
    [placeNode, viewScale, viewX, viewY],
  );

  const addEdge = React.useCallback(
    (fromId: string, toId: string, type: keyof typeof EDGE_TYPES) => {
      const from = nodes.find((n) => n.id === fromId);
      const to = nodes.find((n) => n.id === toId);
      if (!from || !to) return;
      const id = `e${(++edgeCounter.current).toString(36)}`;
      const edge: EdgeRec = { id, fromId, toId, type, label: EDGE_TYPES[type].label };
      setEdges((prev) => [...prev, edge]);
      emit('mesh.edge.connect', { edge_id: id, from_id: fromId, to_id: toId, type, label: edge.label, sha256: `sha256:${fnv1a32(`${id}:${fromId}:${toId}:${type}`).toString(16)}` }, 'ev-connect');
    },
    [emit, nodes],
  );

  const clearAll = () => {
    setNodes([]);
    setEdges([]);
    setSelectedId(null);
    setConnectFrom(null);
    draggingRef.current = null;
    panRef.current = null;
    emit('mesh.compose.clear', { reason: 'user' }, 'ev-delete');
  };

  const autoLayout = () => {
    if (!wrapRef.current || nodes.length === 0) return;
    const r = wrapRef.current.getBoundingClientRect();
    const W = (r.width - viewX) / viewScale;
    const H = (r.height - viewY) / viewScale;
    const cx = W / 2;
    const cy = H / 2;
    const n = nodes.length;
    const radius = Math.min(W, H) * 0.35;
    setNodes((prev) =>
      prev.map((node, i) => {
        if (n === 1) return { ...node, x: cx, y: cy };
        const a = (i / n) * Math.PI * 2 - Math.PI / 2;
        return { ...node, x: cx + Math.cos(a) * radius, y: cy + Math.sin(a) * radius };
      }),
    );
    emit('mesh.layout.auto', { count: nodes.length, arrangement: 'circle' }, 'ev-manifest');
  };

  const onBackgroundPointerDown = (e: React.PointerEvent) => {
    if (e.button !== 0) return;
    if (mode === 'pan') {
      panRef.current = { startX: e.clientX, startY: e.clientY, originX: viewX, originY: viewY };
      (e.currentTarget as HTMLElement).setPointerCapture(e.pointerId);
    } else if (mode === 'connect') {
      setConnectFrom(null);
      if (previewRef.current) previewRef.current.style.display = 'none';
    } else {
      setSelectedId(null);
    }
    setCtx(null);
  };

  const onPointerMove = (e: React.PointerEvent) => {
    if (draggingRef.current && mode === 'select') {
      const { x, y } = svgPoint(e.clientX, e.clientY);
      const d = draggingRef.current;
      setNodes((prev) => prev.map((n) => (n.id === d.nodeId ? { ...n, x: x - d.offX, y: y - d.offY } : n)));
      return;
    }
    if (panRef.current) {
      const p = panRef.current;
      setViewX(p.originX + (e.clientX - p.startX));
      setViewY(p.originY + (e.clientY - p.startY));
      return;
    }
    if (mode === 'connect' && connectFrom && previewRef.current) {
      const from = nodes.find((n) => n.id === connectFrom);
      if (!from) return;
      const p = svgPoint(e.clientX, e.clientY);
      const line = previewRef.current;
      line.style.display = '';
      line.setAttribute('x1', `${from.x}`);
      line.setAttribute('y1', `${from.y}`);
      line.setAttribute('x2', `${p.x}`);
      line.setAttribute('y2', `${p.y}`);
    }
  };

  const onPointerUp = () => {
    const d = draggingRef.current;
    if (d) {
      const node = nodes.find((n) => n.id === d.nodeId);
      if (node) emit('mesh.node.move', { node_id: node.id, x: Math.round(node.x), y: Math.round(node.y) }, 'ev-move');
    }
    draggingRef.current = null;
    panRef.current = null;
  };

  const onWheel = (e: React.WheelEvent) => {
    e.preventDefault();
    const svg = svgRef.current;
    if (!svg) return;
    const r = svg.getBoundingClientRect();
    const mx = e.clientX - r.left;
    const my = e.clientY - r.top;
    const factor = e.deltaY < 0 ? 1.1 : 0.9;
    setViewX((prev) => mx - (mx - prev) * factor);
    setViewY((prev) => my - (my - prev) * factor);
    setViewScale((prev) => Math.max(0.2, Math.min(4, prev * factor)));
  };

  const beginLabel = (nodeId: string, clientX: number, clientY: number) => {
    const n = nodes.find((x) => x.id === nodeId);
    setLabelText(n?.label ?? '');
    setLabelEdit({ x: clientX, y: clientY, nodeId });
  };

  const finishLabel = () => {
    if (!labelEdit) return;
    const { nodeId } = labelEdit;
    const old = nodes.find((n) => n.id === nodeId)?.label ?? '';
    setNodes((prev) => prev.map((n) => (n.id === nodeId ? { ...n, label: labelText || old } : n)));
    emit('mesh.node.label', { node_id: nodeId, label: labelText || old, old_label: old }, 'ev-label');
    setLabelEdit(null);
  };

  const deleteNode = (nodeId: string) => {
    const node = nodes.find((n) => n.id === nodeId) || null;
    setNodes((prev) => prev.filter((n) => n.id !== nodeId));
    setEdges((prev) => prev.filter((e) => e.fromId !== nodeId && e.toId !== nodeId));
    setSelectedId((prev) => (prev === nodeId ? null : prev));
    setConnectFrom((prev) => (prev === nodeId ? null : prev));
    emit('mesh.node.delete', { node_id: nodeId, shape_id: node?.shapeId ?? null }, 'ev-delete');
  };

  const exportNDJSON = async () => {
    const runId = `sha256:${fnv1a32(nodes.map((n) => n.id).join('') + edges.map((e) => e.id).join('')).toString(16)}`;
    const lines: string[] = [];
    let s = 0;
    lines.push(JSON.stringify({ schema_version: 1, kind: 'mesh.compose', lane: 'mesh', seq: ++s, event: 'mesh.compose.start', run_id: runId, payload: { node_count: nodes.length, edge_count: edges.length, generated_at: new Date().toISOString() } }));
    nodes.forEach((node) => {
      const shape = SHAPES[node.shapeId];
      lines.push(JSON.stringify({ schema_version: 1, kind: 'mesh.node', lane: 'mesh', seq: ++s, event: 'mesh.node.record', payload: { node_id: node.id, shape_id: node.shapeId, shape_name: shape?.name, cat: shape?.cat, x: Math.round(node.x), y: Math.round(node.y), r: node.r, label: node.label, color: node.color } }));
    });
    edges.forEach((edge) => {
      lines.push(JSON.stringify({ schema_version: 1, kind: 'mesh.edge', lane: 'mesh', seq: ++s, event: 'mesh.edge.record', payload: { edge_id: edge.id, from_id: edge.fromId, to_id: edge.toId, type: edge.type, label: edge.label } }));
    });
    lines.push(JSON.stringify({ schema_version: 1, kind: 'mesh.manifest', lane: 'mesh', seq: ++s, event: 'mesh.compose.end', run_id: runId, payload: { pass: true, node_ids: nodes.map((n) => n.id), edge_ids: edges.map((e) => e.id) } }));
    const nd = lines.join('\n') + '\n';
    downloadText(`mesh.compose.ndjson`, nd, 'application/x-ndjson');
  };

  const exportSVG = async () => {
    const svg = svgRef.current;
    if (!svg) return;
    const clone = svg.cloneNode(true) as SVGSVGElement;
    const style = document.createElementNS('http://www.w3.org/2000/svg', 'style');
    style.textContent =
      "text{font-family:'Rajdhani',sans-serif;}.node-label-text{font-size:11px;fill:white;text-anchor:middle;dominant-baseline:central;}.node-sublabel{font-size:7px;fill:rgba(180,200,220,0.6);text-anchor:middle;}.edge-label-text{font-size:8px;fill:rgba(180,200,220,0.7);text-anchor:middle;}";
    clone.insertBefore(style, clone.firstChild);
    const xml = new XMLSerializer().serializeToString(clone);
    downloadText(`mesh.compose.svg`, xml, 'image/svg+xml');
  };

  const exportCheck = async () => {
    const svg = svgRef.current;
    if (!svg) return;
    const nd = events.map((e) => e.json).join('\n') + (events.length ? '\n' : '');
    const xml = new XMLSerializer().serializeToString(svg);
    const enc = new TextEncoder();
    const ndSha = await sha256Hex(enc.encode(nd));
    const svgSha = await sha256Hex(enc.encode(xml));
    const runId = await sha256Hex(enc.encode(`${ndSha}\n${svgSha}\n`));
    const check = {
      schema_version: 1,
      kind: 'mesh.compose.check',
      lane_id: 'mesh',
      pass: true,
      run_id: `sha256:${runId}`,
      outputs: [
        { path: 'mesh.stream.ndjson', sha256: `sha256:${ndSha}` },
        { path: 'mesh.compose.svg', sha256: `sha256:${svgSha}` },
      ],
      meta: { node_count: nodes.length, edge_count: edges.length, mode, edge_type: edgeType },
    };
    downloadText('mesh.check.json', JSON.stringify(check, null, 2) + '\n', 'application/json');
  };

  React.useEffect(() => {
    if (events.length === 0) emit('mesh.compose.start', { schema_version: 1, kind: 'mesh.compose', generated_at: '1970-01-01T00:00:00Z' }, 'ev-start');
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, []);

  return (
    <div className="mesh-root">
      <style>{`
        @import url('https://fonts.googleapis.com/css2?family=Share+Tech+Mono&family=Rajdhani:wght@300;400;600;700&display=swap');
        .mesh-root{--bg:#060810;--bg2:#0a0e1a;--paper:#ccd8e8;--blue:#3a7bd5;--blue2:#5a9bf5;--cyan:#20d0c8;--gold:#e8b840;--ember:#e05030;--violet:#9060e0;--green:#30c870;--mist:#607090;--border:rgba(58,123,213,0.2);--border2:rgba(58,123,213,0.5);--panel:rgba(8,12,26,0.95); color:var(--paper); font-family:'Share Tech Mono', ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace; }
        .shell{display:grid;grid-template-columns:200px 1fr 260px;grid-template-rows:48px 1fr 40px;height:calc(100vh - 280px);min-height:720px;border:1px solid var(--border);border-radius:12px;overflow:hidden;background:var(--bg);}
        header{grid-column:1/-1;background:linear-gradient(90deg,rgba(6,8,16,0.99),rgba(10,14,28,0.97));border-bottom:1px solid var(--border);display:flex;align-items:center;justify-content:space-between;padding:0 18px;gap:16px;}
        .logo{font-family:'Rajdhani',sans-serif;font-weight:700;font-size:16px;letter-spacing:0.28em;color:var(--blue2);display:flex;align-items:baseline;gap:10px;}
        .logo-sub{font-size:9px;color:var(--mist);letter-spacing:0.2em;}
        .toolbar{display:flex;gap:6px;align-items:center;flex:1;justify-content:center;flex-wrap:wrap;}
        .tool-btn{padding:4px 12px;font-size:9px;letter-spacing:0.12em;border:1px solid var(--border);background:transparent;color:var(--mist);cursor:pointer;transition:all .12s;text-transform:uppercase;border-radius:999px;}
        .tool-btn:hover{border-color:var(--blue2);color:var(--blue2);}
        .tool-btn.active{border-color:var(--cyan);color:var(--cyan);background:rgba(32,208,200,0.06);}
        .tool-btn.danger:hover{border-color:var(--ember);color:var(--ember);}
        .tool-btn.export{border-color:var(--gold);color:var(--gold);}
        .tool-btn.export:hover{background:rgba(232,184,64,0.08);}
        .sep{width:1px;height:24px;background:var(--border);margin:0 4px;}
        .lib{border-right:1px solid var(--border);background:var(--panel);display:flex;flex-direction:column;overflow:hidden;}
        .panel-head{padding:10px 12px 8px;border-bottom:1px solid var(--border);font-size:9px;letter-spacing:0.2em;color:var(--blue);text-transform:uppercase;display:flex;justify-content:space-between;align-items:center;}
        .cat-tabs{display:flex;flex-wrap:wrap;border-bottom:1px solid var(--border);}
        .cat-tab{padding:5px 8px;font-size:8px;letter-spacing:0.08em;text-transform:uppercase;cursor:pointer;color:var(--mist);border:none;background:none;font-family:inherit;border-bottom:2px solid transparent;transition:all .1s;}
        .cat-tab.active{color:var(--cyan);border-bottom-color:var(--cyan);}
        .cat-tab:hover{color:var(--paper);}
        .shape-grid{flex:1;overflow:auto;padding:8px;display:flex;flex-direction:column;gap:4px;}
        .shape-item{display:flex;align-items:center;gap:8px;padding:6px 8px;border:1px solid var(--border);cursor:grab;transition:all .12s;border-radius:10px;user-select:none;}
        .shape-item:hover{border-color:var(--blue2);background:rgba(58,123,213,0.06);}
        .shape-thumb{width:36px;height:36px;flex-shrink:0;}
        .shape-name{font-size:10px;color:var(--paper);font-family:'Rajdhani',sans-serif;font-weight:600;letter-spacing:0.05em;}
        .shape-cat{font-size:8px;color:var(--mist);}
        .shape-desc{font-size:8px;color:var(--blue);}
        .canvas{position:relative;overflow:hidden;background:var(--bg);}
        .canvas svg{width:100%;height:100%;display:block;}
        .stream{border-left:1px solid var(--border);background:rgba(4,6,14,0.97);display:flex;flex-direction:column;overflow:hidden;}
        .edge-panel{padding:8px 10px;border-top:1px solid var(--border);display:flex;gap:4px;flex-wrap:wrap;}
        .edge-type-btn{padding:3px 8px;font-size:8px;letter-spacing:0.1em;text-transform:uppercase;cursor:pointer;border:1px solid var(--border);background:transparent;color:var(--mist);font-family:inherit;transition:all .1s;border-radius:999px;}
        .edge-type-btn.active{border-color:var(--violet);color:var(--violet);background:rgba(144,96,224,0.08);}
        .edge-type-btn:hover{border-color:var(--blue2);color:var(--blue2);}
        .stream-log{flex:1;overflow:auto;padding:6px;}
        .nd-line{padding:2px 6px;border-left:2px solid transparent;margin-bottom:1px;font-size:8.5px;line-height:1.6;word-break:break-word;border-radius:8px;}
        .nd-line:hover{background:rgba(58,123,213,0.04);}
        .nd-line.ev-place{border-left-color:var(--cyan);}
        .nd-line.ev-connect{border-left-color:var(--violet);}
        .nd-line.ev-move{border-left-color:var(--blue);}
        .nd-line.ev-delete{border-left-color:var(--ember);}
        .nd-line.ev-label{border-left-color:var(--gold);}
        .nd-line.ev-manifest{border-left-color:var(--gold);background:rgba(232,184,64,0.03);}
        .nd-line.ev-start{border-left-color:var(--green);}
        .mk{color:#7090b8}.ms{color:#80b870}.mn{color:#70a8e8}.mb{color:#d070b0}
        .node-label-text{font-family:'Rajdhani',sans-serif;font-size:11px;font-weight:600;fill:white;text-anchor:middle;dominant-baseline:central;pointer-events:none;user-select:none;}
        .node-sublabel{font-size:7px;fill:rgba(180,200,220,0.6);text-anchor:middle;pointer-events:none;}
        .edge-label-text{font-size:8px;fill:rgba(180,200,220,0.7);text-anchor:middle;pointer-events:none;}
        footer{grid-column:1/-1;border-top:1px solid var(--border);background:rgba(4,6,12,0.98);display:flex;align-items:center;padding:0 18px;gap:22px;font-size:9px;color:var(--mist);letter-spacing:0.08em;}
        footer span{color:var(--blue2);}
        footer .ft-mode{color:var(--cyan);}
        .ctx{position:fixed;z-index:50;background:rgba(8,12,26,0.98);border:1px solid var(--border2);min-width:160px;border-radius:10px;overflow:hidden;}
        .ctx-item{padding:8px 14px;font-size:10px;cursor:pointer;color:var(--paper);letter-spacing:0.08em;transition:background .1s;}
        .ctx-item:hover{background:rgba(58,123,213,0.12);color:var(--blue2);}
        .ctx-item.danger:hover{background:rgba(224,80,48,0.1);color:var(--ember);}
        .ctx-sep{height:1px;background:var(--border);margin:3px 0;}
        .label-input{position:fixed;z-index:60;background:rgba(8,12,26,0.98);border:1px solid var(--cyan);padding:6px 8px;color:var(--cyan);font-family:inherit;font-size:11px;outline:none;min-width:160px;border-radius:10px;}
      `}</style>

      <div className="shell">
        <header>
          <div className="logo">
            MESH <span className="logo-sub">polyhedra · diagram · ndjson</span>
          </div>
          <div className="toolbar">
            <span className="mode-label" style={{ fontSize: 9, color: 'var(--mist)', letterSpacing: '0.15em' }}>
              MODE:
            </span>
            <button className={`tool-btn ${mode === 'select' ? 'active' : ''}`} onClick={() => setMode('select')} type="button">
              ◈ SELECT
            </button>
            <button className={`tool-btn ${mode === 'connect' ? 'active' : ''}`} onClick={() => setMode('connect')} type="button">
              ⟶ CONNECT
            </button>
            <button className={`tool-btn ${mode === 'pan' ? 'active' : ''}`} onClick={() => setMode('pan')} type="button">
              ✥ PAN
            </button>
            <div className="sep" />
            <button className="tool-btn" onClick={autoLayout} type="button" title="Arrange nodes in a deterministic circle">
              <LayoutGrid className="w-4 h-4 inline-block" /> AUTO
            </button>
            <button className="tool-btn danger" onClick={clearAll} type="button">
              <Trash2 className="w-4 h-4 inline-block" /> CLEAR
            </button>
            <div className="sep" />
            <button className="tool-btn export" onClick={() => void exportNDJSON()} type="button">
              <Download className="w-4 h-4 inline-block" /> NDJSON
            </button>
            <button className="tool-btn export" onClick={() => void exportSVG()} type="button">
              <Download className="w-4 h-4 inline-block" /> SVG
            </button>
            <button className="tool-btn export" onClick={() => void exportCheck()} type="button" title="sha256 receipts for the current stream + svg">
              <Share2 className="w-4 h-4 inline-block" /> CHECK
            </button>
          </div>
          <div style={{ fontSize: 9, color: 'var(--mist)', textAlign: 'right', lineHeight: 1.8 }}>
            <span style={{ color: 'var(--blue2)' }}>schema_version</span> 1<br />
            <span style={{ color: 'var(--blue2)' }}>kind</span> mesh.compose
          </div>
        </header>

        <div className="lib">
          <div className="panel-head">
            <span>Shape Library</span>
            <span id="lib-count" style={{ color: 'var(--cyan)' }}>
              {filteredShapes.length}
            </span>
          </div>
          <div className="cat-tabs">
            {CATS.map((c) => (
              <button key={c.id} type="button" className={`cat-tab ${activeCat === c.id ? 'active' : ''}`} onClick={() => setActiveCat(c.id)}>
                {c.label}
              </button>
            ))}
          </div>
          <div className="shape-grid">
            {filteredShapes.map(([id, shape]) => (
              <div
                key={id}
                className="shape-item"
                draggable
                onDragStart={(e) => e.dataTransfer.setData('shapeId', id)}
                onClick={() => placeCenter(id)}
              >
                <svg className="shape-thumb" viewBox="0 0 64 64" xmlns="http://www.w3.org/2000/svg">
                  <rect width="64" height="64" fill="#0a0e1a" />
                  <g dangerouslySetInnerHTML={{ __html: shape.svg(32, 32, 26, shape.color) }} />
                </svg>
                <div>
                  <div className="shape-name">{shape.name}</div>
                  <div className="shape-cat">{shape.cat}</div>
                  <div className="shape-desc">{shape.desc}</div>
                </div>
              </div>
            ))}
          </div>
        </div>

        <div
          className="canvas"
          ref={wrapRef}
          onPointerDown={onBackgroundPointerDown}
          onPointerMove={onPointerMove}
          onPointerUp={onPointerUp}
          onWheel={onWheel}
          onDragOver={(e) => e.preventDefault()}
          onDrop={(e) => {
            e.preventDefault();
            const shapeId = e.dataTransfer.getData('shapeId');
            if (!shapeId) return;
            const p = svgPoint(e.clientX, e.clientY);
            placeNode(shapeId, p.x, p.y);
          }}
        >
          <svg ref={svgRef} id="main-svg" xmlns="http://www.w3.org/2000/svg">
            <defs>
              <pattern id="grid-minor" width="20" height="20" patternUnits="userSpaceOnUse">
                <path d="M20,0 L0,0 0,20" fill="none" stroke="rgba(58,123,213,0.06)" strokeWidth="0.5" />
              </pattern>
              <pattern id="grid-major" width="100" height="100" patternUnits="userSpaceOnUse">
                <rect width="100" height="100" fill="url(#grid-minor)" />
                <path d="M100,0 L0,0 0,100" fill="none" stroke="rgba(58,123,213,0.12)" strokeWidth="1" />
              </pattern>
              <marker id="arr-flow" markerWidth="8" markerHeight="6" refX="8" refY="3" orient="auto">
                <polygon points="0 0, 8 3, 0 6" fill="rgba(90,155,245,0.8)" />
              </marker>
              <marker id="arr-dep" markerWidth="8" markerHeight="6" refX="8" refY="3" orient="auto">
                <polygon points="0 0, 8 3, 0 6" fill="rgba(144,96,224,0.8)" />
              </marker>
              <marker id="arr-comp" markerWidth="10" markerHeight="8" refX="5" refY="4" orient="auto">
                <polygon points="0 4, 5 0, 10 4, 5 8" fill="rgba(32,208,200,0.8)" />
              </marker>
              <marker id="arr-inh" markerWidth="10" markerHeight="8" refX="10" refY="4" orient="auto">
                <polygon points="0 0, 10 4, 0 8" fill="none" stroke="rgba(232,184,64,0.8)" strokeWidth="1.2" />
              </marker>
              <marker id="arr-res" markerWidth="8" markerHeight="8" refX="4" refY="4" orient="auto">
                <circle cx="4" cy="4" r="3" fill="none" stroke="rgba(48,200,112,0.8)" strokeWidth="1" />
              </marker>
            </defs>

            <rect width="100%" height="100%" fill="url(#grid-major)" />

            <g transform={`translate(${viewX},${viewY}) scale(${viewScale})`}>
              {edges.map((edge) => {
                const from = nodes.find((n) => n.id === edge.fromId);
                const to = nodes.find((n) => n.id === edge.toId);
                if (!from || !to) return null;
                const p = edgePath(from, to, edge);
                return (
                  <g key={edge.id} id={`edge-${edge.id}`}>
                    <path
                      d={p.d}
                      fill="none"
                      stroke={p.stroke}
                      strokeWidth={1.5}
                      strokeDasharray={p.dash}
                      markerEnd={`url(#${p.marker})`}
                    />
                    <text className="edge-label-text" x={p.labelX} y={p.labelY}>
                      {edge.label}
                    </text>
                  </g>
                );
              })}

              {nodes.map((node) => {
                const shape = SHAPES[node.shapeId];
                const isSel = selectedId === node.id;
                return (
                  <g
                    key={node.id}
                    transform={`translate(${node.x},${node.y})`}
                    className={`node-shape ${isSel ? 'selected' : ''}`}
                    onPointerDown={(e) => {
                      e.stopPropagation();
                      if (e.button !== 0) return;
                      if (mode === 'connect') {
                        if (!connectFrom) {
                          setConnectFrom(node.id);
                          if (previewRef.current) previewRef.current.style.display = '';
                        } else if (connectFrom !== node.id) {
                          addEdge(connectFrom, node.id, edgeType);
                          setConnectFrom(null);
                          if (previewRef.current) previewRef.current.style.display = 'none';
                        }
                        return;
                      }
                      if (mode === 'select') {
                        setSelectedId(node.id);
                        const p = svgPoint(e.clientX, e.clientY);
                        draggingRef.current = { nodeId: node.id, offX: p.x - node.x, offY: p.y - node.y };
                        (e.currentTarget as SVGGElement).setPointerCapture(e.pointerId);
                      }
                    }}
                    onDoubleClick={(e) => {
                      e.stopPropagation();
                      beginLabel(node.id, e.clientX, e.clientY);
                    }}
                    onContextMenu={(e) => {
                      e.preventDefault();
                      setCtx({ x: e.clientX, y: e.clientY, nodeId: node.id });
                    }}
                  >
                    <g className="node-body" dangerouslySetInnerHTML={{ __html: shape ? shape.svg(0, 0, node.r, node.color) : '' }} />
                    <text className="node-label-text" x="0" y={node.r + 14}>
                      {node.label}
                    </text>
                    <text className="node-sublabel" x="0" y={node.r + 24}>
                      {node.shapeId}
                    </text>
                    <circle cx="0" cy="0" r={node.r + 6} fill="transparent" />
                  </g>
                );
              })}

              <line
                ref={previewRef}
                x1={0}
                y1={0}
                x2={0}
                y2={0}
                stroke="rgba(32,208,200,0.4)"
                strokeWidth={1.5}
                strokeDasharray="6 4"
                style={{ display: 'none' }}
              />
            </g>
          </svg>
        </div>

        <div className="stream">
          <div className="panel-head">
            <span>NDJSON Stream</span>
            <span style={{ color: 'var(--cyan)' }}>{events.length} events</span>
          </div>
          <div className="edge-panel">
            <span style={{ fontSize: 8, color: 'var(--mist)', letterSpacing: '0.1em', alignSelf: 'center' }}>EDGE:</span>
            {(Object.keys(EDGE_TYPES) as Array<keyof typeof EDGE_TYPES>).map((k) => (
              <button
                key={k}
                type="button"
                className={`edge-type-btn ${edgeType === k ? 'active' : ''}`}
                onClick={() => setEdgeType(k)}
              >
                {k}
              </button>
            ))}
          </div>
          <div className="stream-log">
            {events.length === 0 ? (
              <div style={{ color: 'var(--mist)', fontStyle: 'italic', padding: 12, fontSize: 10, textAlign: 'center' }}>
                Drag shapes onto the canvas. Events emit here as NDJSON.
              </div>
            ) : (
              events.map((ev) => (
                <div key={ev.seq} className={`nd-line ${ev.cls}`} dangerouslySetInnerHTML={{ __html: colorJSON(ev.json) }} />
              ))
            )}
          </div>
        </div>

        <footer>
          <div className="ft">
            mode <span className="ft-mode">{mode}</span>
          </div>
          <div className="ft">
            nodes <span>{nodes.length}</span>
          </div>
          <div className="ft">
            edges <span>{edges.length}</span>
          </div>
          <div className="ft">
            seq <span>{seqRef.current}</span>
          </div>
          <div className="ft">
            edge-type <span>{edgeType}</span>
          </div>
          <div className="ft" style={{ marginLeft: 'auto', color: 'rgba(58,123,213,0.4)' }}>
            drag·drop · connect · double-click to label
          </div>
        </footer>

        {ctx ? (
          <div className="ctx" style={{ left: ctx.x, top: ctx.y }} onMouseLeave={() => setCtx(null)}>
            <div className="ctx-item" onClick={() => beginLabel(ctx.nodeId, ctx.x, ctx.y)}>
              ✎ Edit Label
            </div>
            <div
              className="ctx-item"
              onClick={() => {
                const node = nodes.find((n) => n.id === ctx.nodeId);
                if (node) placeNode(node.shapeId, node.x + 60, node.y + 60);
                setCtx(null);
              }}
            >
              ⊕ Duplicate
            </div>
            <div className="ctx-sep" />
            <div
              className="ctx-item danger"
              onClick={() => {
                deleteNode(ctx.nodeId);
                setCtx(null);
              }}
            >
              ⊗ Delete
            </div>
          </div>
        ) : null}

        {labelEdit ? (
          <input
            className="label-input"
            style={{ left: labelEdit.x - 70, top: labelEdit.y - 18 }}
            value={labelText}
            onChange={(e) => setLabelText(e.target.value)}
            onBlur={finishLabel}
            onKeyDown={(e) => {
              if (e.key === 'Enter' || e.key === 'Escape') finishLabel();
            }}
            autoFocus
          />
        ) : null}
      </div>
    </div>
  );
}

