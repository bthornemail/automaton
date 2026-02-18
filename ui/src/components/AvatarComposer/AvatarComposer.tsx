import React from 'react';
import { Download, Shuffle, Trash2 } from 'lucide-react';
import { ALL_PARTS, CATEGORIES, PALETTES, PART_MAP, type PaletteId, sortPartsByZ } from './avatar-parts';

type NdjsonLine = { cls: string; json: string };

function fnv1a32(str: string) {
  let h = 0x811c9dc5;
  for (let i = 0; i < str.length; i++) {
    h ^= str.charCodeAt(i);
    h = Math.imul(h, 0x01000193) >>> 0;
  }
  return h >>> 0;
}

function digestFaux(str: string) {
  // UI-only stable digest; real sha256 is computed on export for check file.
  return `fnv32:${fnv1a32(str).toString(16).padStart(8, '0')}`;
}

async function sha256Hex(data: Uint8Array) {
  // TS lib.dom types can be picky about Uint8Array<ArrayBufferLike>; pass a concrete ArrayBuffer slice.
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

function colorizeJSON(line: string) {
  return escapeHtml(line)
    .replace(/"([^"]+)":/g, '<span class="ac-key">"$1":</span>')
    .replace(/: "([^"]*)"/g, ': <span class="ac-str">"$1"</span>')
    .replace(/: (-?\\d+(?:\\.\\d+)?)/g, ': <span class="ac-num">$1</span>')
    .replace(/: (true|false|null)/g, ': <span class="ac-kw">$1</span>');
}

function catClass(cat: string) {
  return (
    {
      head: 'ac-body-part',
      background: 'ac-body-part',
      body: 'ac-body-part',
      eyes: 'ac-face-part',
      mouth: 'ac-face-part',
      aura: 'ac-aura-part',
      markings: 'ac-mark-part',
      accessories: 'ac-face-part',
    } as Record<string, string>
  )[cat] ?? 'ac-manifest-part';
}

function serializeSvg(stageSvg: SVGSVGElement) {
  const xml = new XMLSerializer().serializeToString(stageSvg);
  return xml.includes('xmlns=') ? xml : xml.replace('<svg', '<svg xmlns="http://www.w3.org/2000/svg"');
}

function downloadText(name: string, text: string, mime = 'text/plain') {
  const blob = new Blob([text], { type: mime });
  const a = document.createElement('a');
  a.href = URL.createObjectURL(blob);
  a.download = name;
  a.click();
  setTimeout(() => URL.revokeObjectURL(a.href), 2500);
}

export default function AvatarComposer() {
  const [activeCat, setActiveCat] = React.useState<'all' | (typeof CATEGORIES)[number]['id']>('all');
  const [activePalette, setActivePalette] = React.useState<PaletteId>('gold');
  const [selectedParts, setSelectedParts] = React.useState<Set<string>>(() => new Set());
  const [seqCounter, setSeqCounter] = React.useState(0);
  const [lines, setLines] = React.useState<NdjsonLine[]>([]);
  const stageRef = React.useRef<SVGSVGElement | null>(null);

  const seed = React.useMemo(() => {
    const ids = Array.from(selectedParts).sort();
    return `${activePalette}::${ids.join('|')}`;
  }, [activePalette, selectedParts]);

  const sorted = React.useMemo(() => sortPartsByZ(Array.from(selectedParts)), [selectedParts]);

  const stageInner = React.useMemo(() => {
    const pal = PALETTES[activePalette];
    return sorted.map((p) => `<g data-part="${p.id}">${p.svgFn(pal, `${seed}::${p.id}`)}</g>`).join('');
  }, [activePalette, seed, sorted]);

  const filteredParts = React.useMemo(() => {
    if (activeCat === 'all') return ALL_PARTS;
    return ALL_PARTS.filter((p) => p.category === activeCat);
  }, [activeCat]);

  const rebuildStream = React.useCallback(() => {
    if (selectedParts.size === 0) {
      setLines([]);
      setSeqCounter(0);
      return;
    }

    const pal = PALETTES[activePalette];
    const ids = Array.from(selectedParts).sort();
    const runId = `sha256:${digestFaux(JSON.stringify(ids) + activePalette)}`; // informational

    const next: NdjsonLine[] = [];
    let seq = 0;

    seq++;
    next.push({
      cls: `ac-ndjson-line ac-manifest-part ac-new`,
      json: JSON.stringify({
        schema_version: 1,
        kind: 'avatar.compose',
        lane: 'avatar',
        seq,
        event: 'avatar.compose.start',
        run_id: runId,
        payload: { palette: activePalette, part_count: selectedParts.size, generated_at: '1970-01-01T00:00:00Z' },
      }),
    });

    sorted.forEach((part) => {
      seq++;
      next.push({
        cls: `ac-ndjson-line ${catClass(part.category)} ac-new`,
        json: JSON.stringify({
          schema_version: 1,
          kind: 'avatar.part',
          lane: 'avatar',
          seq,
          event: 'avatar.part.add',
          payload: {
            part_id: part.id,
            category: part.category,
            name: part.name,
            tags: part.tags,
            z_index: part.zIndex,
            palette: activePalette,
            palette_fill: pal.fill,
            palette_stroke: pal.stroke,
            svg_source: 'inline',
            digest: digestFaux(`${part.id}::${activePalette}`),
          },
        }),
      });
    });

    seq++;
    next.push({
      cls: `ac-ndjson-line ac-manifest-part ac-new`,
      json: JSON.stringify({
        schema_version: 1,
        kind: 'avatar.manifest',
        lane: 'avatar',
        seq,
        event: 'avatar.compose.end',
        payload: {
          pass: true,
          part_ids: sorted.map((p) => p.id),
          palette: activePalette,
          z_order: sorted.map((p) => p.zIndex),
          digest: digestFaux(sorted.map((p) => `${p.id}:${activePalette}`).join('|')),
        },
      }),
    });

    setLines(next);
    setSeqCounter(seq);
  }, [activePalette, selectedParts, sorted]);

  React.useEffect(() => {
    rebuildStream();
  }, [rebuildStream]);

  const togglePart = (id: string) => {
    const part = PART_MAP[id];
    if (!part) return;
    setSelectedParts((prev) => {
      const next = new Set(prev);
      const was = next.has(id);
      const singleCats = new Set(['head', 'background', 'body']);
      if (singleCats.has(part.category) && !was) {
        for (const p of ALL_PARTS) if (p.category === part.category) next.delete(p.id);
      }
      if (was) next.delete(id);
      else next.add(id);
      return next;
    });
  };

  const clearAvatar = () => setSelectedParts(new Set());

  const randomize = () => {
    const keys = Object.keys(PALETTES) as PaletteId[];
    const pick = <T,>(arr: T[], salt: string) => arr[fnv1a32(`${Date.now()}::${salt}`) % arr.length];
    const pal = pick(keys, 'palette');

    const req: Array<(typeof ALL_PARTS)[number]['category']> = ['background', 'head', 'eyes', 'mouth'];
    const opt: Array<(typeof ALL_PARTS)[number]['category']> = ['aura', 'body', 'markings', 'accessories'];
    const next = new Set<string>();
    const chooseCat = (cat: (typeof ALL_PARTS)[number]['category'], salt: string) => {
      const available = ALL_PARTS.filter((p) => p.category === cat);
      if (!available.length) return;
      next.add(pick(available, salt).id);
    };
    req.forEach((c) => chooseCat(c, `req:${c}`));
    opt.forEach((c) => {
      const r = (fnv1a32(`${Date.now()}::opt:${c}`) % 1000) / 1000;
      if (r > 0.4) chooseCat(c, `opt:${c}`);
    });

    setActivePalette(pal);
    setSelectedParts(next);
  };

  const exportBundle = async () => {
    if (selectedParts.size === 0) return;
    const stage = stageRef.current;
    if (!stage) return;

    const pal = PALETTES[activePalette];
    const ids = Array.from(selectedParts).sort();
    const uiRunId = `sha256:${digestFaux(JSON.stringify(ids) + activePalette)}`;

    const ndjsonLines: string[] = [];
    let seq = 0;
    ndjsonLines.push(
      JSON.stringify({
        schema_version: 1,
        kind: 'avatar.compose',
        lane: 'avatar',
        seq: ++seq,
        event: 'avatar.compose.start',
        run_id: uiRunId,
        payload: { palette: activePalette, part_count: selectedParts.size, generated_at: new Date().toISOString() },
      }),
    );
    for (const part of sorted) {
      ndjsonLines.push(
        JSON.stringify({
          schema_version: 1,
          kind: 'avatar.part',
          lane: 'avatar',
          seq: ++seq,
          event: 'avatar.part.add',
          payload: {
            part_id: part.id,
            category: part.category,
            name: part.name,
            tags: part.tags,
            z_index: part.zIndex,
            palette: activePalette,
            palette_fill: pal.fill,
            palette_stroke: pal.stroke,
            svg_source: 'inline',
          },
        }),
      );
    }
    ndjsonLines.push(
      JSON.stringify({
        schema_version: 1,
        kind: 'avatar.manifest',
        lane: 'avatar',
        seq: ++seq,
        event: 'avatar.compose.end',
        payload: { pass: true, part_ids: sorted.map((p) => p.id), palette: activePalette, z_order: sorted.map((p) => p.zIndex) },
      }),
    );

    const ndjsonText = ndjsonLines.join('\n') + '\n';
    const svgText = serializeSvg(stage);

    const enc = new TextEncoder();
    const ndjsonSha = await sha256Hex(enc.encode(ndjsonText));
    const svgSha = await sha256Hex(enc.encode(svgText));
    const checkRunId = await sha256Hex(enc.encode(`${ndjsonSha}\n${svgSha}\n${activePalette}`));

    const check = {
      schema_version: 1,
      kind: 'avatar.compose.check',
      lane_id: 'avatar',
      pass: true,
      run_id: `sha256:${checkRunId}`,
      inputs: [],
      outputs: [
        { path: 'avatar.compose.ndjson', sha256: `sha256:${ndjsonSha}` },
        { path: 'avatar.svg', sha256: `sha256:${svgSha}` },
      ],
      meta: { palette: activePalette, part_ids: sorted.map((p) => p.id), part_count: sorted.length, ui_run_id: uiRunId },
    };

    downloadText('avatar.compose.ndjson', ndjsonText, 'application/x-ndjson');
    downloadText('avatar.svg', svgText, 'image/svg+xml');
    downloadText('avatar.check.json', JSON.stringify(check, null, 2) + '\n', 'application/json');
  };

  return (
    <div className="ac-root">
      <style>
        {`
          @import url('https://fonts.googleapis.com/css2?family=Syne+Mono&family=Cormorant+Garamond:ital,wght@0,300;0,600;1,300;1,600&family=Syne:wght@400;700;800&display=swap');
          .ac-root { --ink:#080810; --paper:#f0ead8; --gold:#d4a843; --gold2:#f0c860; --gold-dim:#6a5220; --ember:#c03828; --cyan:#30c8c0; --mist:#8090a8; --panel-bg:rgba(12,12,24,0.92); --border:rgba(212,168,67,0.2); font-family:'Syne Mono', ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace; color:var(--paper); }
          .ac-shell { display:grid; grid-template-columns: 240px 1fr 280px; grid-template-rows: 52px 1fr 44px; height: calc(100vh - 280px); min-height: 680px; border:1px solid var(--border); border-radius: 12px; overflow:hidden; background: var(--ink); }
          .ac-header { grid-column: 1/-1; display:flex; align-items:center; justify-content:space-between; padding:0 18px; border-bottom:1px solid var(--border); background: linear-gradient(to right, rgba(8,6,4,0.98), rgba(12,10,24,0.98)); }
          .ac-logo { font-family:'Syne', ui-sans-serif, system-ui; font-weight:800; font-size: 13px; letter-spacing: 0.28em; color: var(--gold); display:flex; align-items:baseline; gap:10px; }
          .ac-logo-sub { font-family:'Syne Mono', monospace; font-size:9px; color:var(--mist); letter-spacing:0.2em; }
          .ac-btn { display:inline-flex; align-items:center; gap:8px; padding:6px 12px; border:1px solid var(--border); background:transparent; color:var(--mist); font-size:10px; letter-spacing:0.12em; text-transform:uppercase; border-radius:999px; cursor:pointer; transition: all 120ms; }
          .ac-btn:hover { border-color: var(--gold); color: var(--gold); }
          .ac-btn.ac-primary { border-color: var(--gold); color: var(--gold); }
          .ac-btn.ac-primary:hover { background: rgba(212,168,67,0.10); }
          .ac-left { border-right:1px solid var(--border); background: rgba(8,8,16,0.80); display:flex; flex-direction:column; overflow:hidden; }
          .ac-right { border-left:1px solid var(--border); background: rgba(4,4,12,0.90); display:flex; flex-direction:column; overflow:hidden; }
          .ac-panel-head { padding:12px 12px 8px; border-bottom:1px solid var(--border); font-size:9px; letter-spacing:0.25em; color: var(--gold-dim); text-transform:uppercase; display:flex; justify-content:space-between; }
          .ac-tabs { display:flex; border-bottom:1px solid var(--border); overflow:auto; }
          .ac-tab { padding:7px 10px; font-size:9px; letter-spacing:0.1em; text-transform:uppercase; color:var(--mist); border-bottom:2px solid transparent; background:none; border-top:none;border-left:none;border-right:none; cursor:pointer; }
          .ac-tab:hover { color: var(--paper); }
          .ac-tab.ac-active { color: var(--gold); border-bottom-color: var(--gold); }
          .ac-pal-row { display:flex; gap:6px; flex-wrap:wrap; padding:8px 10px 6px; border-bottom:1px solid var(--border); }
          .ac-pal-swatch { width:18px; height:18px; border-radius:999px; cursor:pointer; border:2px solid transparent; }
          .ac-pal-swatch:hover { transform: scale(1.15); }
          .ac-pal-swatch.ac-active { border-color: var(--gold); }
          .ac-grid { flex:1; overflow:auto; padding:10px; display:grid; grid-template-columns: 1fr 1fr; gap: 6px; }
          .ac-card { border:1px solid var(--border); border-radius: 8px; padding: 6px; background: rgba(255,255,255,0.02); cursor:pointer; transition: all 120ms; display:flex; flex-direction:column; align-items:center; gap:4px; }
          .ac-card:hover { border-color: var(--gold); background: rgba(212,168,67,0.04); }
          .ac-card.ac-selected { border-color: var(--gold); background: rgba(212,168,67,0.08); box-shadow: 0 0 12px rgba(212,168,67,0.15); }
          .ac-card svg { width: 78px; height: 78px; }
          .ac-card .ac-name { font-size: 9px; color: var(--mist); text-align:center; }
          .ac-card .ac-meta { font-size: 8px; color: var(--gold-dim); }
          .ac-stage { position:relative; display:flex; flex-direction:column; align-items:center; justify-content:center; background:
            radial-gradient(ellipse 60% 70% at 50% 50%, rgba(30,20,60,0.50) 0%, transparent 70%),
            repeating-linear-gradient(0deg, transparent, transparent 39px, rgba(212,168,67,0.03) 40px),
            repeating-linear-gradient(90deg, transparent, transparent 39px, rgba(212,168,67,0.03) 40px); }
          .ac-stage-label { position:absolute; top:14px; left:50%; transform: translateX(-50%); font-size:9px; letter-spacing:0.28em; color: var(--gold-dim); text-transform: uppercase; }
          .ac-stage svg { width: 340px; height: 340px; filter: drop-shadow(0 0 40px rgba(212,168,67,0.12)); }
          .ac-ticker { position:absolute; bottom: 14px; left:50%; transform: translateX(-50%); font-size: 9px; color: var(--cyan); max-width: 520px; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; font-style: italic; }
          .ac-crosshair { position:absolute; inset:0; pointer-events:none; opacity: 0.12; }
          .ac-crosshair:before, .ac-crosshair:after { content:''; position:absolute; background: var(--gold); }
          .ac-crosshair:before { top:50%; left:0; right:0; height:1px; }
          .ac-crosshair:after { left:50%; top:0; bottom:0; width:1px; }
          .ac-log { flex:1; overflow:auto; padding: 8px; font-size: 9.5px; line-height: 1.7; }
          .ac-ndjson-line { padding: 3px 6px; border-left: 2px solid transparent; margin-bottom: 2px; border-radius: 6px; word-break: break-word; }
          .ac-ndjson-line:hover { background: rgba(212,168,67,0.04); }
          .ac-manifest-part { border-left-color: var(--gold-dim); }
          .ac-body-part { border-left-color: #6070c0; }
          .ac-face-part { border-left-color: var(--cyan); }
          .ac-aura-part { border-left-color: #c060a0; }
          .ac-mark-part { border-left-color: var(--ember); }
          .ac-new { animation: acFlash 400ms ease-out; }
          @keyframes acFlash { from { background: rgba(212,168,67,0.15);} to { background: transparent; } }
          .ac-empty { color: var(--mist); font-style: italic; text-align: center; padding: 24px; font-size: 12px; font-family: 'Cormorant Garamond', serif; }
          .ac-key { color: var(--gold-dim); }
          .ac-str { color: #90b890; }
          .ac-num { color: #80a8d0; }
          .ac-kw { color: #c080a0; }
          .ac-footer { grid-column: 1/-1; display:flex; align-items:center; justify-content:space-between; padding: 0 16px; border-top:1px solid var(--border); background: rgba(4,4,8,0.95); font-size: 9px; color: var(--mist); letter-spacing: 0.1em; }
          .ac-footer strong { color: var(--gold); font-weight: 700; }
        `}
      </style>

      <div className="ac-shell">
        <div className="ac-header">
          <div className="ac-logo">
            AVATAR <span className="ac-logo-sub">ndjson · svg · composer</span>
          </div>
          <div className="flex items-center gap-2">
            <button type="button" className="ac-btn" onClick={randomize}>
              <Shuffle className="w-4 h-4" /> Randomize
            </button>
            <button type="button" className="ac-btn" onClick={clearAvatar}>
              <Trash2 className="w-4 h-4" /> Clear
            </button>
            <button type="button" className="ac-btn ac-primary" onClick={() => void exportBundle()} disabled={selectedParts.size === 0}>
              <Download className="w-4 h-4" /> Export
            </button>
          </div>
        </div>

        <div className="ac-left">
          <div className="ac-panel-head">
            <span>Part Library</span>
            <span style={{ color: 'var(--gold)' }}>{filteredParts.length} parts</span>
          </div>
          <div className="ac-tabs">
            {CATEGORIES.map((c) => (
              <button key={c.id} type="button" className={`ac-tab ${activeCat === c.id ? 'ac-active' : ''}`} onClick={() => setActiveCat(c.id)}>
                {c.label}
              </button>
            ))}
          </div>
          <div className="px-3 pt-2 text-[9px] tracking-[0.25em] uppercase" style={{ color: 'var(--gold-dim)' }}>
            Palette
          </div>
          <div className="ac-pal-row">
            {(Object.keys(PALETTES) as PaletteId[]).map((k) => (
              <div
                key={k}
                className={`ac-pal-swatch ${k === activePalette ? 'ac-active' : ''}`}
                style={{ background: PALETTES[k].fill }}
                title={k}
                onClick={() => setActivePalette(k)}
              />
            ))}
          </div>
          <div className="ac-grid">
            {filteredParts.map((p) => {
              const pal = PALETTES[activePalette];
              const isSelected = selectedParts.has(p.id);
              return (
                <div key={p.id} className={`ac-card ${isSelected ? 'ac-selected' : ''}`} onClick={() => togglePart(p.id)}>
                  <svg viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">
                    <rect width="200" height="200" fill="#0a0a18" />
                    <g dangerouslySetInnerHTML={{ __html: p.svgFn(pal, `${seed}::preview::${p.id}`) }} />
                  </svg>
                  <div className="ac-name">{p.name}</div>
                  <div className="ac-meta">{p.category}</div>
                </div>
              );
            })}
          </div>
        </div>

        <div className="ac-stage">
          <div className="ac-stage-label">Compose · click parts to toggle</div>
          <div className="ac-crosshair" />
          <svg ref={stageRef} viewBox="0 0 200 200" xmlns="http://www.w3.org/2000/svg">
            <defs>
              <radialGradient id="aura-grd" cx="50%" cy="50%" r="50%">
                <stop offset="0%" stopColor="#d4a843" stopOpacity="0.15" />
                <stop offset="100%" stopColor="#d4a843" stopOpacity="0" />
              </radialGradient>
              <filter id="glow">
                <feGaussianBlur stdDeviation="2.5" result="blur" />
                <feMerge>
                  <feMergeNode in="blur" />
                  <feMergeNode in="SourceGraphic" />
                </feMerge>
              </filter>
              <filter id="glow-strong">
                <feGaussianBlur stdDeviation="4" result="blur" />
                <feMerge>
                  <feMergeNode in="blur" />
                  <feMergeNode in="SourceGraphic" />
                </feMerge>
              </filter>
            </defs>
            <g dangerouslySetInnerHTML={{ __html: stageInner }} />
          </svg>
          <div className="ac-ticker">
            {selectedParts.size === 0 ? '← select parts from the library to compose an avatar' : `composing: ${Array.from(selectedParts).join(' · ')}`}
          </div>
        </div>

        <div className="ac-right">
          <div className="ac-panel-head">
            <span>NDJSON Stream</span>
            <span style={{ color: 'var(--gold)' }}>{lines.length} lines</span>
          </div>
          <div className="ac-log">
            {lines.length === 0 ? (
              <div className="ac-empty">Stream is empty. Compose an avatar to generate the NDJSON record.</div>
            ) : (
              lines.map((l, i) => (
                <div key={i} className={l.cls} dangerouslySetInnerHTML={{ __html: colorizeJSON(l.json) }} />
              ))
            )}
          </div>
        </div>

        <div className="ac-footer">
          <div>
            schema_version <strong>1</strong>
          </div>
          <div>
            kind <strong>avatar.compose</strong>
          </div>
          <div>
            lane <strong>avatar</strong>
          </div>
          <div>
            parts <strong>{selectedParts.size}</strong>
          </div>
          <div>
            seq <strong>{seqCounter}</strong>
          </div>
          <div style={{ color: 'var(--gold-dim)' }}>svg · ndjson · pure elements</div>
        </div>
      </div>
    </div>
  );
}
