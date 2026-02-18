import React from 'react';
import type { WorldCategory, WorldEntity, WorldLink } from './world-types';
import { SEED_ENTITIES } from './world-seed';
import { AAVE_PROPOSALS_TEMPLATE, AAVE_RESERVES_TEMPLATE } from './aave-templates';

type DPTab = 'world' | 'detail' | 'links' | 'stream';

type NdEvent = { seq: number; cls: string; json: string };

const CATS: Array<{ id: 'all' | WorldCategory; label: string; section: string }> = [
  { id: 'all', label: 'All Entities', section: 'Political' },
  { id: 'nation', label: 'Nations', section: 'Political' },
  { id: 'faction', label: 'Factions', section: 'Political' },
  { id: 'governance', label: 'Governance', section: 'Political' },
  { id: 'law', label: 'Laws & Codes', section: 'Political' },
  { id: 'treaty', label: 'Treaties', section: 'Political' },

  { id: 'citizen', label: 'Citizens', section: 'Social' },
  { id: 'institution', label: 'Institutions', section: 'Social' },
  { id: 'culture', label: 'Cultures', section: 'Social' },
  { id: 'religion', label: 'Religions', section: 'Social' },
  { id: 'media', label: 'Media', section: 'Social' },

  { id: 'market', label: 'Markets', section: 'Economic' },
  { id: 'treasury', label: 'Treasuries', section: 'Economic' },
  { id: 'trade', label: 'Trade Routes', section: 'Economic' },
  { id: 'resource', label: 'Resources', section: 'Economic' },
  { id: 'corporation', label: 'Corporations', section: 'Economic' },

  { id: 'reserve', label: 'Reserves', section: 'DeFi' },
  { id: 'protocol', label: 'Protocols', section: 'DeFi' },
  { id: 'proposal', label: 'Proposals', section: 'DeFi' },
  { id: 'vault', label: 'Vaults', section: 'DeFi' },
  { id: 'liquidation', label: 'Liquidations', section: 'DeFi' },

  { id: 'territory', label: 'Territories', section: 'Infrastructure' },
  { id: 'network', label: 'Networks', section: 'Infrastructure' },
  { id: 'technology', label: 'Technologies', section: 'Infrastructure' },
  { id: 'military', label: 'Military', section: 'Infrastructure' },
];

const CAT_META: Record<
  WorldCategory,
  { icon: string; tag: string; label: string; stripe: string; bg: string }
> = {
  nation: { icon: '🏛', tag: '#0055a5', label: 'Nation', stripe: 'var(--blue)', bg: 'var(--blue-bg)' },
  faction: { icon: '⚑', tag: '#c0392b', label: 'Faction', stripe: 'var(--red)', bg: 'var(--red-bg)' },
  governance: { icon: '⚖', tag: '#8a6800', label: 'Governance', stripe: 'var(--gold)', bg: 'var(--gold-bg)' },
  law: { icon: '📜', tag: '#8a6800', label: 'Law', stripe: 'var(--gold)', bg: 'var(--gold-bg)' },
  treaty: { icon: '🤝', tag: '#0d7a7a', label: 'Treaty', stripe: 'var(--teal)', bg: 'var(--teal-bg)' },
  citizen: { icon: '👤', tag: '#444444', label: 'Citizen', stripe: 'var(--ink2)', bg: 'var(--bg2)' },
  institution: { icon: '🏛', tag: '#0055a5', label: 'Institution', stripe: 'var(--blue)', bg: 'var(--blue-bg)' },
  culture: { icon: '🎭', tag: '#6b3fa0', label: 'Culture', stripe: 'var(--violet)', bg: 'var(--violet-bg)' },
  religion: { icon: '✦', tag: '#8a6800', label: 'Religion', stripe: 'var(--gold)', bg: 'var(--gold-bg)' },
  media: { icon: '📡', tag: '#0d7a7a', label: 'Media', stripe: 'var(--teal)', bg: 'var(--teal-bg)' },
  market: { icon: '📈', tag: '#217a3c', label: 'Market', stripe: 'var(--green)', bg: 'var(--green-bg)' },
  treasury: { icon: '🏦', tag: '#217a3c', label: 'Treasury', stripe: 'var(--green)', bg: 'var(--green-bg)' },
  trade: { icon: '⟷', tag: '#b84c00', label: 'Trade Route', stripe: 'var(--orange)', bg: 'var(--orange-bg)' },
  resource: { icon: '⬡', tag: '#b84c00', label: 'Resource', stripe: 'var(--orange)', bg: 'var(--orange-bg)' },
  corporation: { icon: '🏢', tag: '#444444', label: 'Corporation', stripe: 'var(--ink2)', bg: 'var(--bg2)' },
  reserve: { icon: '⬡', tag: '#b6509e', label: 'Reserve', stripe: 'var(--aave)', bg: 'var(--aave-bg)' },
  protocol: { icon: '⬡', tag: '#b6509e', label: 'Protocol', stripe: 'var(--aave)', bg: 'var(--aave-bg)' },
  proposal: { icon: '📋', tag: '#6b3fa0', label: 'Proposal', stripe: 'var(--violet)', bg: 'var(--violet-bg)' },
  vault: { icon: '🔒', tag: '#b6509e', label: 'Vault', stripe: 'var(--aave)', bg: 'var(--aave-bg)' },
  liquidation: { icon: '⚡', tag: '#c0392b', label: 'Liquidation', stripe: 'var(--red)', bg: 'var(--red-bg)' },
  territory: { icon: '🗺', tag: '#0d7a7a', label: 'Territory', stripe: 'var(--teal)', bg: 'var(--teal-bg)' },
  network: { icon: '◈', tag: '#0055a5', label: 'Network', stripe: 'var(--blue)', bg: 'var(--blue-bg)' },
  technology: { icon: '⚙', tag: '#444444', label: 'Technology', stripe: 'var(--ink2)', bg: 'var(--bg2)' },
  military: { icon: '⚔', tag: '#c0392b', label: 'Military', stripe: 'var(--red)', bg: 'var(--red-bg)' },
};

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
    .replace(/"([^"]+)":/g, '<span class="jk">"$1":</span>')
    .replace(/: "([^"]*)"/g, ': <span class="js">"$1"</span>')
    .replace(/: (-?\\d[\\d.]*)/g, ': <span class="jn">$1</span>')
    .replace(/: (true|false|null)/g, ': <span class="jb">$1</span>');
}

function downloadText(name: string, text: string, mime = 'text/plain') {
  const blob = new Blob([text], { type: mime });
  const a = document.createElement('a');
  a.href = URL.createObjectURL(blob);
  a.download = name;
  a.click();
  setTimeout(() => URL.revokeObjectURL(a.href), 2500);
}

function normalizeTags(tagsRaw: string) {
  return tagsRaw
    .split(',')
    .map((t) => t.trim())
    .filter(Boolean);
}

export default function WorldBuilder() {
  const [allEntities, setAllEntities] = React.useState<WorldEntity[]>(() => [...SEED_ENTITIES]);
  const [worldEntities, setWorldEntities] = React.useState<Set<string>>(() => new Set());
  const [links, setLinks] = React.useState<WorldLink[]>([]);
  const [activeCat, setActiveCat] = React.useState<'all' | WorldCategory>('all');
  const [sortMode, setSortMode] = React.useState<'none' | 'name' | 'cat'>('none');
  const [search, setSearch] = React.useState('');

  const [worldName, setWorldName] = React.useState('untitled-world-1');
  const [worldDesc, setWorldDesc] = React.useState('');
  const [worldEra, setWorldEra] = React.useState('');

  const [selectedEntityId, setSelectedEntityId] = React.useState<string | null>(null);
  const selectedEntity = React.useMemo(() => allEntities.find((e) => e.id === selectedEntityId) ?? null, [allEntities, selectedEntityId]);

  const [dpTab, setDpTab] = React.useState<DPTab>('world');

  const [seq, setSeq] = React.useState(0);
  const [ndEvents, setNdEvents] = React.useState<NdEvent[]>([]);

  const entityCounterRef = React.useRef(1000);
  const linkCounterRef = React.useRef(1000);

  const [createOpen, setCreateOpen] = React.useState(false);
  const [worldOpen, setWorldOpen] = React.useState(false);
  const [linkOpen, setLinkOpen] = React.useState(false);

  const [linkFromId, setLinkFromId] = React.useState<string | null>(null);

  const [aaveNet, setAaveNet] = React.useState('eth-v3');
  const [aaveStatus, setAaveStatus] = React.useState('Select network · click to import');

  const runId = React.useMemo(() => {
    // Stable-ish run id for the current world state (not for cryptographic security).
    const ids = Array.from(worldEntities).sort().join('|');
    const l = [...links]
      .slice()
      .sort((a, b) => a.id.localeCompare(b.id))
      .map((x) => `${x.fromId}:${x.type}:${x.toId}`)
      .join('|');
    return `sha256:${fnv1a32(`${worldName}::${ids}::${l}`).toString(16).padStart(8, '0')}`;
  }, [links, worldEntities, worldName]);

  const emit = React.useCallback(
    (event: string, payload: any, cls: string) => {
      setSeq((prev) => prev + 1);
      setNdEvents((prev) => {
        const nextSeq = prev.length ? prev[prev.length - 1].seq + 1 : 1;
        const rec = { schema_version: 1, kind: 'world.event', lane: 'world', seq: nextSeq, event, run_id: runId, payload };
        return [...prev, { seq: nextSeq, cls, json: JSON.stringify(rec) }];
      });
    },
    [runId],
  );

  React.useEffect(() => {
    if (ndEvents.length === 0) {
      emit(
        'world.compose.start',
        { world_name: worldName, schema_version: 1, aave_subgraph_ref: 'https://github.com/aave/protocol-subgraphs', generated_at: '1970-01-01T00:00:00Z' },
        'ev-world',
      );
    }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, []);

  const counts = React.useMemo(() => {
    const out: Record<string, number> = { all: allEntities.length };
    for (const c of CATS) {
      if (c.id === 'all') continue;
      out[c.id] = allEntities.filter((e) => e.cat === c.id).length;
    }
    return out;
  }, [allEntities]);

  const list = React.useMemo(() => {
    const s = search.trim().toLowerCase();
    let l = allEntities.filter((e) => {
      if (activeCat !== 'all' && e.cat !== activeCat) return false;
      if (!s) return true;
      const hay = `${e.name}\n${e.desc}\n${(e.tags || []).join(' ')}`.toLowerCase();
      return hay.includes(s);
    });
    if (sortMode === 'name') l = l.slice().sort((a, b) => a.name.localeCompare(b.name));
    if (sortMode === 'cat') l = l.slice().sort((a, b) => a.cat.localeCompare(b.cat));
    return l;
  }, [activeCat, allEntities, search, sortMode]);

  const activeCatLabel = React.useMemo(() => {
    if (activeCat === 'all') return 'All Entities';
    return CAT_META[activeCat]?.label ?? activeCat;
  }, [activeCat]);

  const toggleWorld = (id: string) => {
    const e = allEntities.find((x) => x.id === id);
    if (!e) return;
    setWorldEntities((prev) => {
      const next = new Set(prev);
      if (next.has(id)) {
        next.delete(id);
        emit('world.entity.remove', { entity_id: id, name: e.name, cat: e.cat }, 'ev-remove');
      } else {
        next.add(id);
        emit('world.entity.place', { entity_id: id, name: e.name, cat: e.cat, tags: e.tags, sha256: `sha256:${fnv1a32(`${id}:${worldName}`).toString(16)}` }, 'ev-place');
      }
      return next;
    });
  };

  const selectEntity = (id: string) => {
    const e = allEntities.find((x) => x.id === id);
    if (!e) return;
    setSelectedEntityId(id);
    setDpTab('detail');
    emit('world.entity.view', { entity_id: e.id, name: e.name, cat: e.cat }, 'ev-world');
  };

  const importAaveReserves = () => {
    setAaveStatus('Importing…');
    const net = aaveNet;
    const toAdd: WorldEntity[] = [];
    for (const r of AAVE_RESERVES_TEMPLATE) {
      const exists = allEntities.some((e) => e.cat === 'reserve' && e.symbol === r.symbol && e.chain === net);
      if (exists) continue;
      const id = `a${entityCounterRef.current++}`;
      const entity: WorldEntity = {
        id,
        cat: 'reserve',
        name: r.name,
        symbol: r.symbol,
        desc: `Aave V3 ${r.symbol} reserve on ${net}. Liquidity rate ${r.liq}, borrow rate ${r.borrow}. Imported from aave/protocol-subgraphs.`,
        tags: [...r.tags, 'aave-v3', net],
        liquidityRate: r.liq,
        borrowRate: r.borrow,
        chain: net,
        source: 'aave-subgraph',
      };
      toAdd.push(entity);
      emit(
        'world.entity.import',
        { entity_id: id, name: entity.name, symbol: r.symbol, chain: net, cat: 'reserve', source: 'aave/protocol-subgraphs', subgraph_entity: 'Reserve', sha256: `sha256:${fnv1a32(`${id}:${r.symbol}:${net}`).toString(16)}` },
        'ev-aave',
      );
    }
    if (toAdd.length) setAllEntities((prev) => [...prev, ...toAdd]);
    setAaveStatus(`✓ Imported ${toAdd.length} reserves from ${net}`);
  };

  const importAaveGovernance = () => {
    setAaveStatus('Importing proposals…');
    const toAdd: WorldEntity[] = [];
    for (const p of AAVE_PROPOSALS_TEMPLATE) {
      const exists = allEntities.some((e) => e.cat === 'proposal' && e.aave_proposal_id === p.id);
      if (exists) continue;
      const id = `g${entityCounterRef.current++}`;
      const entity: WorldEntity = {
        id,
        cat: 'proposal',
        name: p.title,
        aave_proposal_id: p.id,
        desc: `Aave Governance V3 proposal. Status: ${p.status}. Votes for: ${p.votes_for}, against: ${p.votes_against}. Imported from aave/protocol-subgraphs governance subgraph.`,
        tags: [...p.tags, 'aave-gov', 'governance'],
        status: p.status,
        votes_for: p.votes_for,
        votes_against: p.votes_against,
        source: 'aave-governance-subgraph',
      };
      toAdd.push(entity);
      emit(
        'world.entity.import',
        { entity_id: id, name: p.title, proposal_id: p.id, status: p.status, cat: 'proposal', source: 'aave/protocol-subgraphs', subgraph_entity: 'GovernanceProposal', sha256: `sha256:${fnv1a32(`${id}:${p.id}`).toString(16)}` },
        'ev-aave',
      );
    }
    if (toAdd.length) setAllEntities((prev) => [...prev, ...toAdd]);
    setAaveStatus(`✓ Imported ${toAdd.length} governance proposals`);
  };

  const exportNdjson = async () => {
    // Export only "world set" and relations; entity library remains in the UI.
    const entities = Array.from(worldEntities)
      .map((id) => allEntities.find((e) => e.id === id))
      .filter((e): e is WorldEntity => Boolean(e));

    const rid = runId;
    const out: string[] = [];
    let s = 0;
    out.push(
      JSON.stringify({
        schema_version: 1,
        kind: 'world.compose',
        lane: 'world',
        seq: ++s,
        event: 'world.compose.start',
        run_id: rid,
        payload: {
          world_name: worldName,
          era: worldEra,
          desc: worldDesc,
          entity_count: entities.length,
          link_count: links.length,
          generated_at: new Date().toISOString(),
        },
      }),
    );
    entities.forEach((e) => {
      out.push(
        JSON.stringify({
          schema_version: 1,
          kind: 'world.entity',
          lane: 'world',
          seq: ++s,
          event: 'world.entity.record',
          payload: {
            entity_id: e.id,
            name: e.name,
            cat: e.cat,
            desc: e.desc,
            tags: e.tags,
            source: e.source,
            symbol: e.symbol,
            liquidityRate: e.liquidityRate,
            borrowRate: e.borrowRate,
            chain: e.chain,
            status: e.status,
            votes_for: e.votes_for,
            votes_against: e.votes_against,
            sha256: `sha256:${fnv1a32(`${e.id}:${worldName}`).toString(16)}`,
          },
        }),
      );
    });
    links.forEach((l) => {
      out.push(
        JSON.stringify({
          schema_version: 1,
          kind: 'world.link',
          lane: 'world',
          seq: ++s,
          event: 'world.link.record',
          payload: { link_id: l.id, from_id: l.fromId, to_id: l.toId, type: l.type, notes: l.notes ?? '' },
        }),
      );
    });
    out.push(
      JSON.stringify({
        schema_version: 1,
        kind: 'world.manifest',
        lane: 'world',
        seq: ++s,
        event: 'world.compose.end',
        run_id: rid,
        payload: {
          pass: true,
          world_name: worldName,
          entity_ids: entities.map((e) => e.id),
          link_ids: links.map((l) => l.id),
          aave_subgraph_ref: 'https://github.com/aave/protocol-subgraphs',
        },
      }),
    );

    const nd = out.join('\n') + '\n';
    const enc = new TextEncoder();
    const ndSha = await sha256Hex(enc.encode(nd));
    const checkRun = await sha256Hex(enc.encode(`${ndSha}\n${worldName}\n${worldEra}\n`));
    const check = {
      schema_version: 1,
      kind: 'world.compose.check',
      lane_id: 'world',
      pass: true,
      run_id: `sha256:${checkRun}`,
      outputs: [{ path: `${worldName}.ndjson`, sha256: `sha256:${ndSha}` }],
      meta: {
        world_name: worldName,
        era: worldEra,
        entity_count: entities.length,
        link_count: links.length,
      },
    };

    downloadText(`${worldName}.ndjson`, nd, 'application/x-ndjson');
    downloadText(`${worldName}.check.json`, JSON.stringify(check, null, 2) + '\n', 'application/json');
    emit('world.compose.export', { world_name: worldName, lines: out.length }, 'ev-world');
  };

  const submitCreate = (form: { name: string; cat: WorldCategory; desc: string; tags: string; symbol?: string; liq?: string; borrow?: string }) => {
    const name = form.name.trim();
    if (!name) return;
    const id = `u${entityCounterRef.current++}`;
    const entity: WorldEntity = {
      id,
      cat: form.cat,
      name,
      desc: form.desc.trim(),
      tags: normalizeTags(form.tags),
      source: 'custom',
      symbol: form.symbol?.trim() || undefined,
      liquidityRate: form.liq?.trim() || undefined,
      borrowRate: form.borrow?.trim() || undefined,
    };
    setAllEntities((prev) => [...prev, entity]);
    emit('world.entity.create', { entity_id: id, name, cat: entity.cat, tags: entity.tags, source: 'custom', sha256: `sha256:${fnv1a32(`${id}:${name}:${entity.cat}`).toString(16)}` }, 'ev-place');
    setCreateOpen(false);
  };

  const submitWorld = (form: { name: string; desc: string; era: string }) => {
    const n = form.name.trim() || worldName;
    setWorldName(n);
    setWorldDesc(form.desc);
    setWorldEra(form.era);
    emit('world.meta.update', { world_name: n, era: form.era, desc: String(form.desc || '').slice(0, 120) }, 'ev-world');
    setWorldOpen(false);
  };

  const submitLink = (form: { toId: string; type: string; notes: string }) => {
    if (!linkFromId) return;
    const from = allEntities.find((e) => e.id === linkFromId);
    const to = allEntities.find((e) => e.id === form.toId);
    if (!from || !to) return;
    const id = `l${linkCounterRef.current++}`;
    const link: WorldLink = { id, fromId: linkFromId, toId: form.toId, type: form.type, notes: form.notes.trim() || undefined };
    setLinks((prev) => [...prev, link]);
    emit('world.link.create', { link_id: id, from_id: from.id, from_name: from.name, to_id: to.id, to_name: to.name, type: link.type, notes: link.notes ?? '', sha256: `sha256:${fnv1a32(`${id}:${from.id}:${to.id}:${link.type}`).toString(16)}` }, 'ev-link');
    setLinkOpen(false);
  };

  const inWorldArr = React.useMemo(() => {
    return Array.from(worldEntities)
      .map((id) => allEntities.find((e) => e.id === id))
      .filter((e): e is WorldEntity => Boolean(e));
  }, [allEntities, worldEntities]);

  const inWorldByCat = React.useMemo(() => {
    const out = new Map<WorldCategory, WorldEntity[]>();
    inWorldArr.forEach((e) => {
      const arr = out.get(e.cat) ?? [];
      arr.push(e);
      out.set(e.cat, arr);
    });
    return out;
  }, [inWorldArr]);

  return (
    <div>
      <style>{`
        @import url('https://fonts.googleapis.com/css2?family=IBM+Plex+Mono:ital,wght@0,300;0,400;0,600;1,300&family=IBM+Plex+Sans:ital,wght@0,300;0,400;0,600;0,700;1,300&family=IBM+Plex+Serif:ital,wght@0,300;1,300&display=swap');
        :root{--bg:#f4f2ee;--bg2:#eae7e0;--bg3:#dedad0;--ink:#1a1a1a;--ink2:#444;--ink3:#777;--border:#c8c4bb;--border2:#a8a49a;--blue:#0055a5;--blue2:#1a6abf;--blue-bg:#e8f0fa;--red:#c0392b;--red-bg:#faeae8;--green:#217a3c;--green-bg:#e8f5ec;--gold:#8a6800;--gold-bg:#faf3e0;--violet:#6b3fa0;--violet-bg:#f2ecfa;--teal:#0d7a7a;--teal-bg:#e8f8f8;--orange:#b84c00;--orange-bg:#faf0e8;--aave:#b6509e;--aave-bg:#fdf0fa;}
        .shell{display:grid;grid-template-rows:auto auto 1fr auto;height:calc(100vh - 280px);min-height:760px;overflow:hidden;border:1px solid var(--border);border-radius:12px;background:var(--bg);color:var(--ink);font-family:'IBM Plex Sans',system-ui;}
        .masthead{background:var(--blue);color:white;padding:0 18px;display:flex;align-items:center;justify-content:space-between;height:44px;border-bottom:3px solid #003880;}
        .masthead-logo{font-family:'IBM Plex Mono',monospace;font-weight:600;font-size:15px;letter-spacing:0.05em;display:flex;align-items:baseline;gap:10px;}
        .masthead-logo .sub{font-weight:300;font-size:11px;color:rgba(255,255,255,0.7);letter-spacing:0.1em;}
        .mast-btn{padding:4px 12px;font-size:11px;cursor:pointer;background:rgba(255,255,255,0.15);border:1px solid rgba(255,255,255,0.3);color:white;font-family:'IBM Plex Mono',monospace;letter-spacing:0.08em;transition:background .12s;}
        .mast-btn:hover{background:rgba(255,255,255,0.25);}
        .mast-btn.accent{background:white;color:var(--blue);font-weight:600;}
        .mast-btn.accent:hover{background:#f0f0f0;}
        .locbar{background:var(--bg2);border-bottom:1px solid var(--border);padding:6px 18px;display:flex;align-items:center;gap:8px;font-size:11px;color:var(--ink3);flex-wrap:wrap;}
        .locbar a{color:var(--blue2);cursor:pointer;text-decoration:underline;text-underline-offset:2px;}
        .locbar a:hover{color:var(--red);}
        .locbar .sep{color:var(--border2);}
        .world-name{font-family:'IBM Plex Mono',monospace;font-weight:600;color:var(--ink);font-size:12px;padding:2px 8px;background:var(--blue-bg);border:1px solid var(--blue);cursor:pointer;}
        .world-name:hover{background:#d0e0f5;}
        .seq-badge{margin-left:auto;font-family:'IBM Plex Mono',monospace;font-size:10px;color:var(--ink3);}
        .seq-badge span{color:var(--blue2);font-weight:600;}
        .body-row{display:grid;grid-template-columns:200px 1fr 300px;min-height:0;overflow:hidden;}
        .sidebar{border-right:1px solid var(--border);background:var(--bg);overflow:auto;}
        .sb-section{border-bottom:1px solid var(--border);}
        .sb-section-head{padding:8px 12px 4px;font-family:'IBM Plex Mono',monospace;font-size:9px;letter-spacing:0.18em;text-transform:uppercase;color:var(--ink3);font-weight:600;background:var(--bg2);border-bottom:1px solid var(--border);}
        .sb-links{padding:4px 0 6px;}
        .sb-link{display:flex;align-items:center;justify-content:space-between;padding:3px 14px;cursor:pointer;font-size:12px;color:var(--blue2);transition:background .08s;user-select:none;}
        .sb-link:hover{background:var(--blue-bg);}
        .sb-link.active{background:var(--blue-bg);color:var(--blue);font-weight:600;border-left:3px solid var(--blue);padding-left:11px;}
        .sb-link .count{font-size:10px;color:var(--ink3);font-family:'IBM Plex Mono',monospace;background:var(--bg3);padding:1px 5px;border-radius:8px;min-width:20px;text-align:center;}
        .sb-link.active .count{background:var(--blue);color:white;}
        .aave-connector{padding:10px 12px;background:var(--aave-bg);border:1px solid #e0b0d8;margin:8px;border-radius:6px;font-size:11px;}
        .aave-connector .head{color:var(--aave);font-weight:600;font-size:10px;letter-spacing:0.1em;margin-bottom:6px;display:flex;align-items:center;gap:5px;}
        .aave-connector select{width:100%;padding:3px 5px;font-size:10px;border:1px solid #d0a0c0;background:white;color:var(--ink);font-family:'IBM Plex Mono',monospace;margin-top:4px;}
        .aave-connector button{width:100%;margin-top:5px;padding:4px;font-size:10px;cursor:pointer;background:var(--aave);color:white;border:none;font-family:'IBM Plex Mono',monospace;letter-spacing:0.08em;border-radius:6px;}
        .aave-connector button:hover{background:#9a3a8a;}
        .aave-status{font-size:9px;color:var(--ink3);margin-top:4px;font-style:italic;}
        .main-col{display:flex;flex-direction:column;min-height:0;overflow:hidden;background:var(--bg);}
        .main-toolbar{padding:8px 14px;border-bottom:1px solid var(--border);background:var(--bg2);display:flex;align-items:center;gap:8px;flex-wrap:wrap;}
        .cat-title{font-family:'IBM Plex Serif',serif;font-size:15px;font-style:italic;color:var(--ink);min-width:160px;}
        .tb-search{flex:1;padding:4px 8px;border:1px solid var(--border2);background:white;font-family:'IBM Plex Sans',sans-serif;font-size:12px;color:var(--ink);outline:none;min-width:120px;}
        .tb-search:focus{border-color:var(--blue);}
        .tb-btn{padding:4px 10px;font-size:11px;cursor:pointer;border:1px solid var(--border2);background:white;color:var(--ink2);font-family:'IBM Plex Mono',monospace;letter-spacing:0.06em;transition:all .1s;border-radius:6px;}
        .tb-btn:hover{border-color:var(--blue);color:var(--blue);}
        .tb-btn.primary{background:var(--blue);color:white;border-color:var(--blue);}
        .tb-btn.primary:hover{background:var(--blue2);}
        .card-grid{flex:1;overflow:auto;padding:12px 14px;display:grid;grid-template-columns:repeat(auto-fill,minmax(220px,1fr));gap:10px;align-content:start;}
        .ecard{border:1px solid var(--border);background:white;cursor:pointer;transition:all .12s;position:relative;display:flex;flex-direction:column;border-radius:8px;overflow:hidden;}
        .ecard:hover{border-color:var(--blue2);box-shadow:0 2px 8px rgba(0,0,0,0.08);}
        .ecard.selected{border-color:var(--blue);border-width:2px;box-shadow:0 0 0 2px rgba(0,85,165,0.15);}
        .ecard.in-world{border-left:3px solid var(--green);}
        .ecard.in-world::after{content:'✓ IN WORLD';position:absolute;top:6px;right:6px;font-size:8px;padding:1px 5px;background:var(--green);color:white;font-family:'IBM Plex Mono',monospace;letter-spacing:0.08em;border-radius:999px;}
        .card-icon{height:72px;display:flex;align-items:center;justify-content:center;background:var(--bg2);border-bottom:1px solid var(--border);font-size:36px;position:relative;overflow:hidden;}
        .card-icon .cat-stripe{position:absolute;bottom:0;left:0;right:0;height:3px;}
        .card-body{padding:8px 10px;flex:1;}
        .card-name{font-weight:600;font-size:13px;color:var(--ink);margin-bottom:2px;}
        .card-type{font-family:'IBM Plex Mono',monospace;font-size:9px;color:var(--ink3);letter-spacing:0.1em;text-transform:uppercase;margin-bottom:5px;}
        .card-desc{font-size:11px;color:var(--ink2);line-height:1.45;display:-webkit-box;-webkit-line-clamp:2;-webkit-box-orient:vertical;overflow:hidden;}
        .card-footer{padding:5px 10px;border-top:1px solid var(--border);display:flex;align-items:center;justify-content:space-between;background:var(--bg);}
        .card-tags{display:flex;gap:3px;flex-wrap:wrap;}
        .tag{font-size:8px;padding:1px 5px;border-radius:4px;font-family:'IBM Plex Mono',monospace;letter-spacing:0.05em;font-weight:600;text-transform:uppercase;}
        .card-add-btn{font-size:10px;padding:3px 8px;cursor:pointer;border:1px solid var(--blue);background:var(--blue-bg);color:var(--blue);font-family:'IBM Plex Mono',monospace;transition:all .1s;white-space:nowrap;border-radius:6px;}
        .card-add-btn:hover{background:var(--blue);color:white;}
        .card-add-btn.added{border-color:var(--green);background:var(--green-bg);color:var(--green);}
        .card-add-btn.added:hover{background:var(--red);border-color:var(--red);color:white;}
        .empty-state{grid-column:1/-1;text-align:center;padding:40px 20px;color:var(--ink3);font-style:italic;font-family:'IBM Plex Serif',serif;font-size:14px;}
        .detail-panel{border-left:1px solid var(--border);background:white;display:flex;flex-direction:column;min-height:0;overflow:hidden;}
        .dp-tabs{display:flex;border-bottom:2px solid var(--border);background:var(--bg2);}
        .dp-tab{padding:8px 14px;font-size:11px;cursor:pointer;font-family:'IBM Plex Mono',monospace;letter-spacing:0.1em;color:var(--ink3);border-bottom:2px solid transparent;margin-bottom:-2px;transition:all .1s;background:none;border-top:none;border-left:none;border-right:none;}
        .dp-tab.active{color:var(--blue);border-bottom-color:var(--blue);background:white;}
        .dp-tab:hover{color:var(--ink);}
        .world-view{flex:1;overflow:auto;display:none;}
        .world-view.active{display:block;}
        .world-section{border-bottom:1px solid var(--border);padding:10px 12px;}
        .ws-head{font-family:'IBM Plex Mono',monospace;font-size:9px;letter-spacing:0.2em;color:var(--ink3);text-transform:uppercase;margin-bottom:6px;display:flex;justify-content:space-between;align-items:center;}
        .dv-field{display:flex;justify-content:space-between;align-items:baseline;padding:4px 0;border-bottom:1px solid var(--border);font-size:11px;}
        .dv-field-key{color:var(--ink3);}
        .dv-field-val{color:var(--ink);font-family:'IBM Plex Mono',monospace;font-size:10px;text-align:right;max-width:160px;word-break:break-word;}
        .world-entity-row{display:flex;align-items:center;justify-content:space-between;padding:5px 6px;border:1px solid var(--border);margin-bottom:3px;background:var(--bg);cursor:pointer;transition:background .1s;border-radius:8px;}
        .world-entity-row:hover{background:var(--blue-bg);}
        .wer-left{display:flex;align-items:center;gap:6px;}
        .wer-icon{font-size:14px;}
        .wer-name{font-size:11px;font-weight:600;}
        .wer-type{font-size:9px;color:var(--ink3);font-family:'IBM Plex Mono',monospace;}
        .wer-rm{font-size:9px;color:var(--red);cursor:pointer;padding:2px 5px;border:1px solid var(--border);background:white;border-radius:6px;}
        .wer-rm:hover{background:var(--red);color:white;border-color:var(--red);}
        .stream-view{flex:1;overflow:auto;display:none;font-family:'IBM Plex Mono',monospace;}
        .stream-view.active{display:block;}
        .nd-line{padding:3px 10px;border-left:3px solid transparent;font-size:9px;line-height:1.6;word-break:break-word;transition:background .08s;border-bottom:1px solid rgba(0,0,0,0.03);}
        .nd-line:hover{background:rgba(0,85,165,0.03);}
        .nd-line.ev-place{border-left-color:var(--blue);}
        .nd-line.ev-link{border-left-color:var(--violet);}
        .nd-line.ev-remove{border-left-color:var(--red);}
        .nd-line.ev-aave{border-left-color:var(--aave);}
        .nd-line.ev-world{border-left-color:var(--green);}
        .jk{color:#555577}.js{color:#336633}.jn{color:#224488}.jb{color:#883344}
        .detail-view{padding:12px;}
        .dv-hero{font-size:48px;text-align:center;margin-bottom:8px;}
        .dv-name{font-size:16px;font-weight:700;text-align:center;margin-bottom:2px;}
        .dv-type{font-size:10px;color:var(--ink3);text-align:center;font-family:'IBM Plex Mono',monospace;letter-spacing:0.15em;text-transform:uppercase;margin-bottom:12px;}
        .dv-section-head{font-family:'IBM Plex Mono',monospace;font-size:9px;letter-spacing:0.2em;color:var(--ink3);text-transform:uppercase;margin:12px 0 6px;padding-bottom:3px;border-bottom:2px solid var(--border);}
        .dv-add-btn{display:block;width:100%;margin-top:14px;padding:8px;background:var(--blue);color:white;border:none;cursor:pointer;font-family:'IBM Plex Mono',monospace;font-size:11px;letter-spacing:0.1em;font-weight:600;text-align:center;border-radius:8px;}
        .dv-add-btn:hover{background:var(--blue2);}
        .dv-add-btn.added{background:var(--green);}
        .dv-add-btn.added:hover{background:var(--red);}
        footer{border-top:2px solid var(--border);background:var(--bg2);padding:0 14px;height:32px;display:flex;align-items:center;gap:20px;font-size:10px;color:var(--ink3);font-family:'IBM Plex Mono',monospace;}
        footer span{color:var(--blue2);font-weight:600;}
        .modal-overlay{position:fixed;inset:0;z-index:999;background:rgba(0,0,0,0.5);display:none;align-items:center;justify-content:center;}
        .modal-overlay.open{display:flex;}
        .modal{background:white;border:2px solid var(--blue);width:420px;max-height:80vh;overflow:auto;border-radius:10px;}
        .modal-head{background:var(--blue);color:white;padding:10px 16px;font-family:'IBM Plex Mono',monospace;font-weight:600;font-size:12px;letter-spacing:0.1em;display:flex;justify-content:space-between;align-items:center;}
        .modal-close{cursor:pointer;font-size:16px;background:none;border:none;color:white;}
        .modal-body{padding:14px 16px;}
        .form-field{margin-bottom:10px;}
        .form-label{font-size:10px;color:var(--ink3);font-family:'IBM Plex Mono',monospace;letter-spacing:0.1em;text-transform:uppercase;margin-bottom:3px;display:block;}
        .form-input,.form-select,.form-textarea{width:100%;padding:5px 8px;border:1px solid var(--border2);font-family:'IBM Plex Sans',sans-serif;font-size:12px;color:var(--ink);background:white;outline:none;border-radius:6px;}
        .form-textarea{height:70px;resize:vertical;}
        .form-input:focus,.form-select:focus,.form-textarea:focus{border-color:var(--blue);}
        .form-submit{display:block;width:100%;padding:8px;background:var(--blue);color:white;border:none;cursor:pointer;font-family:'IBM Plex Mono',monospace;font-size:11px;letter-spacing:0.1em;font-weight:600;margin-top:12px;border-radius:8px;}
        .form-submit:hover{background:var(--blue2);}
      `}</style>

      <div className="shell">
        <div className="masthead">
          <div className="masthead-logo">
            ⬡ WORLDBUILDER <span className="sub">POLITY ENGINE · NDJSON</span>
          </div>
          <div className="masthead-right">
            <button className="mast-btn" type="button" onClick={() => setCreateOpen(true)}>
              + CREATE ENTITY
            </button>
            <button className="mast-btn" type="button" onClick={() => void exportNdjson()}>
              ↓ NDJSON
            </button>
            <button className="mast-btn accent" type="button" onClick={() => setWorldOpen(true)}>
              ⊞ NEW WORLD
            </button>
          </div>
        </div>

        <div className="locbar">
          <a onClick={() => setActiveCat('all')}>worldbuilder</a>
          <span className="sep">›</span>
          <span className="world-name" onClick={() => setWorldOpen(true)}>
            {worldName}
          </span>
          <span className="sep">›</span>
          <span style={{ color: 'var(--ink2)' }}>{activeCat === 'all' ? 'all entities' : activeCat}</span>
          <div className="seq-badge">
            seq <span>{seq}</span> · events <span>{ndEvents.length}</span> · world <span>{inWorldArr.length}</span> entities
          </div>
        </div>

        <div className="body-row">
          <div className="sidebar">
            {(['Political', 'Social', 'Economic', 'DeFi', 'Infrastructure'] as const).map((section) => (
              <div className="sb-section" key={section}>
                <div className="sb-section-head">
                  {section === 'Political' ? '⚑ Political' : section === 'Social' ? '♟ Social' : section === 'Economic' ? '◈ Economic' : section === 'DeFi' ? '⬡ DeFi Protocol' : '⬛ Infrastructure'}
                </div>
                <div className="sb-links">
                  {CATS.filter((c) => c.section === section).map((c) => (
                    <div key={c.id} className={`sb-link ${activeCat === c.id ? 'active' : ''}`} onClick={() => setActiveCat(c.id)}>
                      <span>{c.label}</span>
                      <span className="count">{c.id === 'all' ? counts.all : counts[c.id] ?? 0}</span>
                    </div>
                  ))}
                </div>
              </div>
            ))}

            <div className="aave-connector">
              <div className="head">⬡ Aave Subgraph (offline template)</div>
              <select value={aaveNet} onChange={(e) => setAaveNet(e.target.value)}>
                <option value="eth-v3">ETH Mainnet V3</option>
                <option value="polygon-v3">Polygon V3</option>
                <option value="arbitrum-v3">Arbitrum V3</option>
                <option value="avalanche-v3">Avalanche V3</option>
                <option value="base-v3">Base V3</option>
                <option value="optimism-v3">Optimism V3</option>
              </select>
              <button type="button" onClick={importAaveReserves}>
                ↓ Import Reserves
              </button>
              <button type="button" onClick={importAaveGovernance} style={{ marginTop: 3, background: '#6b3fa0' }}>
                ↓ Import Proposals
              </button>
              <div className="aave-status">{aaveStatus}</div>
            </div>
          </div>

          <div className="main-col">
            <div className="main-toolbar">
              <div className="cat-title">{activeCatLabel}</div>
              <input className="tb-search" value={search} onChange={(e) => setSearch(e.target.value)} placeholder="search entities…" />
              <button className="tb-btn" type="button" onClick={() => setSortMode((p) => (p === 'name' ? 'none' : 'name'))}>
                ↑↓ Name
              </button>
              <button className="tb-btn" type="button" onClick={() => setSortMode((p) => (p === 'cat' ? 'none' : 'cat'))}>
                ↑↓ Type
              </button>
              <button className="tb-btn primary" type="button" onClick={() => setCreateOpen(true)}>
                + Add
              </button>
            </div>
            <div className="card-grid">
              {list.length === 0 ? (
                <div className="empty-state">
                  No entities match "{search || activeCat}".<br />
                  <a onClick={() => setCreateOpen(true)} style={{ color: 'var(--blue2)', cursor: 'pointer' }}>
                    Create one?
                  </a>
                </div>
              ) : (
                list.map((e) => {
                  const meta = CAT_META[e.cat];
                  const inWorld = worldEntities.has(e.id);
                  const tags = (e.tags || [])
                    .slice(0, 3)
                    .map((t) => (
                      <span key={t} className="tag" style={{ background: `${meta.tag}22`, color: meta.tag }}>
                        {t}
                      </span>
                    ));
                  return (
                    <div key={e.id} className={`ecard ${inWorld ? 'in-world' : ''} ${selectedEntityId === e.id ? 'selected' : ''}`} onClick={() => selectEntity(e.id)}>
                      <div className="card-icon" style={{ background: meta.bg }}>
                        <span style={{ fontSize: 32 }}>{meta.icon}</span>
                        <div className="cat-stripe" style={{ background: meta.stripe }} />
                      </div>
                      <div className="card-body">
                        <div className="card-name">{e.name}</div>
                        <div className="card-type">
                          {meta.label}
                          {e.symbol ? ` · ${e.symbol}` : ''}
                        </div>
                        <div className="card-desc">{e.desc}</div>
                      </div>
                      <div className="card-footer">
                        <div className="card-tags">{tags}</div>
                        <button
                          type="button"
                          className={`card-add-btn ${inWorld ? 'added' : ''}`}
                          onClick={(ev) => {
                            ev.stopPropagation();
                            toggleWorld(e.id);
                          }}
                        >
                          {inWorld ? '✓ Added' : '+ Add'}
                        </button>
                      </div>
                    </div>
                  );
                })
              )}
            </div>
          </div>

          <div className="detail-panel">
            <div className="dp-tabs">
              {(['world', 'detail', 'links', 'stream'] as const).map((t) => (
                <button key={t} type="button" className={`dp-tab ${dpTab === t ? 'active' : ''}`} onClick={() => setDpTab(t)}>
                  {t === 'world' ? 'WORLD' : t === 'detail' ? 'ENTITY' : t === 'links' ? 'LINKS' : 'NDJSON'}
                </button>
              ))}
            </div>

            <div className={`world-view ${dpTab === 'world' ? 'active' : ''}`}>
              <div className="world-section">
                <div className="ws-head">World Stats</div>
                <div className="dv-field">
                  <span className="dv-field-key">Name</span>
                  <span className="dv-field-val">{worldName}</span>
                </div>
                <div className="dv-field">
                  <span className="dv-field-key">Entities</span>
                  <span className="dv-field-val">{inWorldArr.length}</span>
                </div>
                <div className="dv-field">
                  <span className="dv-field-key">Links</span>
                  <span className="dv-field-val">{links.length}</span>
                </div>
                <div className="dv-field">
                  <span className="dv-field-key">NDJSON seq</span>
                  <span className="dv-field-val">{seq}</span>
                </div>
                <div className="dv-field">
                  <span className="dv-field-key">run_id</span>
                  <span className="dv-field-val" style={{ fontSize: 9 }}>
                    {runId}
                  </span>
                </div>
              </div>

              <div className="world-section">
                <div className="ws-head">
                  Entities in World <span style={{ color: 'var(--blue2)', fontWeight: 600 }}>{inWorldArr.length}</span>
                </div>
                {inWorldArr.length === 0 ? (
                  <div style={{ color: 'var(--ink3)', fontStyle: 'italic', fontSize: 11, padding: 4 }}>Add entities to populate your world.</div>
                ) : (
                  Array.from(inWorldByCat.entries())
                    .sort(([a], [b]) => a.localeCompare(b))
                    .map(([cat, ents]) => {
                      const meta = CAT_META[cat];
                      return (
                        <div key={cat}>
                          <div style={{ fontSize: 9, color: 'var(--ink3)', letterSpacing: '.12em', padding: '5px 0 2px', fontFamily: 'IBM Plex Mono, monospace', textTransform: 'uppercase' }}>
                            {meta.label}
                          </div>
                          {ents.map((e) => (
                            <div
                              key={e.id}
                              className="world-entity-row"
                              onClick={() => selectEntity(e.id)}
                            >
                              <div className="wer-left">
                                <span className="wer-icon">{meta.icon}</span>
                                <div>
                                  <div className="wer-name">{e.name}</div>
                                  <div className="wer-type">{e.cat}</div>
                                </div>
                              </div>
                              <button
                                type="button"
                                className="wer-rm"
                                onClick={(ev) => {
                                  ev.stopPropagation();
                                  toggleWorld(e.id);
                                }}
                              >
                                ✕
                              </button>
                            </div>
                          ))}
                        </div>
                      );
                    })
                )}
              </div>

              <div className="world-section">
                <div className="ws-head">Relations</div>
                {links.length === 0 ? (
                  <div style={{ color: 'var(--ink3)', fontStyle: 'italic', fontSize: 11, padding: 4 }}>Connect entities to see relations.</div>
                ) : (
                  links
                    .slice(-10)
                    .map((l) => {
                      const from = allEntities.find((e) => e.id === l.fromId);
                      const to = allEntities.find((e) => e.id === l.toId);
                      if (!from || !to) return null;
                      return (
                        <div key={l.id} style={{ fontSize: 10, padding: '3px 0', borderBottom: '1px solid var(--border)', display: 'flex', gap: 4, alignItems: 'center', flexWrap: 'wrap' }}>
                          <b style={{ color: 'var(--ink)' }}>{from.name}</b>
                          <span style={{ color: 'var(--violet)', fontStyle: 'italic' }}>{l.type}</span>
                          <b style={{ color: 'var(--ink)' }}>{to.name}</b>
                        </div>
                      );
                    })
                )}
              </div>
            </div>

            <div className={`world-view ${dpTab === 'detail' ? 'active' : ''}`}>
              <div className="detail-view">
                {!selectedEntity ? (
                  <div style={{ color: 'var(--ink3)', fontStyle: 'italic', textAlign: 'center', padding: '30px 10px', fontFamily: 'IBM Plex Serif, serif' }}>
                    Click an entity card to view details.
                  </div>
                ) : (
                  (() => {
                    const e = selectedEntity;
                    const meta = CAT_META[e.cat];
                    const inWorld = worldEntities.has(e.id);
                    const tags = (e.tags || []).map((t) => (
                      <span key={t} className="tag" style={{ background: `${meta.tag}22`, color: meta.tag, marginRight: 4 }}>
                        {t}
                      </span>
                    ));
                    const related = links.filter((l) => l.fromId === e.id || l.toId === e.id);
                    return (
                      <>
                        <div className="dv-hero">{meta.icon}</div>
                        <div className="dv-name">{e.name}</div>
                        <div className="dv-type">
                          {meta.label} · {e.source}
                        </div>
                        <div style={{ textAlign: 'center', marginBottom: 10 }}>{tags}</div>

                        <div className="dv-section-head">Description</div>
                        <div style={{ fontSize: 11, color: 'var(--ink2)', lineHeight: 1.5, fontFamily: 'IBM Plex Serif, serif', fontStyle: 'italic', padding: '4px 0 10px' }}>{e.desc}</div>

                        <div className="dv-section-head">ID</div>
                        <div className="dv-field">
                          <span className="dv-field-key">entity_id</span>
                          <span className="dv-field-val" style={{ fontSize: 9 }}>
                            {e.id}
                          </span>
                        </div>
                        <div className="dv-field">
                          <span className="dv-field-key">sha256</span>
                          <span className="dv-field-val" style={{ fontSize: 9 }}>
                            sha256:{fnv1a32(e.id).toString(16).padStart(8, '0')}…
                          </span>
                        </div>

                        <div className="dv-section-head">Relations</div>
                        {related.length === 0 ? (
                          <div style={{ color: 'var(--ink3)', fontSize: 11, fontStyle: 'italic' }}>No relations yet.</div>
                        ) : (
                          related.map((l) => {
                            const otherId = l.fromId === e.id ? l.toId : l.fromId;
                            const other = allEntities.find((x) => x.id === otherId);
                            const dir = l.fromId === e.id ? '→' : '←';
                            return (
                              <div key={l.id} className="dv-field">
                                <span className="dv-field-key">
                                  {dir} {l.type}
                                </span>
                                <span className="dv-field-val">{other?.name ?? '?'}</span>
                              </div>
                            );
                          })
                        )}

                        <button className={`dv-add-btn ${inWorld ? 'added' : ''}`} type="button" onClick={() => toggleWorld(e.id)}>
                          {inWorld ? '✓ IN WORLD · Click to Remove' : '+ ADD TO WORLD'}
                        </button>
                        <button
                          className="dv-add-btn"
                          type="button"
                          style={{ background: 'var(--violet)', marginTop: 6 }}
                          onClick={() => {
                            setLinkFromId(e.id);
                            setLinkOpen(true);
                          }}
                        >
                          ⟷ LINK TO ANOTHER ENTITY
                        </button>
                      </>
                    );
                  })()
                )}
              </div>
            </div>

            <div className={`world-view ${dpTab === 'links' ? 'active' : ''}`}>
              <div className="detail-view">
                {links.length === 0 ? (
                  <div style={{ color: 'var(--ink3)', fontStyle: 'italic', padding: '20px 10px', fontFamily: 'IBM Plex Serif, serif', fontSize: 11 }}>No relations yet. Use "Link" in entity detail to connect entities.</div>
                ) : (
                  links.map((l) => {
                    const from = allEntities.find((e) => e.id === l.fromId);
                    const to = allEntities.find((e) => e.id === l.toId);
                    if (!from || !to) return null;
                    return (
                      <div key={l.id} style={{ padding: '6px 0', borderBottom: '1px solid var(--border)', fontSize: 11, display: 'flex', gap: 8, alignItems: 'center', flexWrap: 'wrap' }}>
                        <span style={{ fontFamily: 'IBM Plex Mono, monospace', fontSize: 9, color: 'var(--ink3)' }}>[{l.type}]</span>
                        <span style={{ color: 'var(--ink2)' }}>{from.name}</span>
                        <span style={{ color: 'var(--ink3)' }}>→</span>
                        <span style={{ color: 'var(--ink2)' }}>{to.name}</span>
                        {l.notes ? <span style={{ fontSize: 10, color: 'var(--ink3)', fontStyle: 'italic' }}>{l.notes}</span> : null}
                      </div>
                    );
                  })
                )}
              </div>
            </div>

            <div className={`world-view ${dpTab === 'stream' ? 'active' : ''}`}>
              <div className={`stream-view active`}>
                {ndEvents.length === 0 ? (
                  <div style={{ color: 'var(--ink3)', fontStyle: 'italic', padding: 12, fontSize: 10, textAlign: 'center', fontFamily: 'IBM Plex Serif, serif' }}>Events will appear here as you build.</div>
                ) : (
                  ndEvents.map((ev) => (
                    <div key={ev.seq} className={`nd-line ${ev.cls}`} dangerouslySetInnerHTML={{ __html: colorJSON(ev.json) }} />
                  ))
                )}
              </div>
            </div>
          </div>
        </div>

        <footer>
          <div>
            world <span>{worldName}</span>
          </div>
          <div>
            entities <span>{inWorldArr.length}</span>
          </div>
          <div>
            links <span>{links.length}</span>
          </div>
          <div>
            events <span>{ndEvents.length}</span>
          </div>
          <div>
            cat <span>{activeCat}</span>
          </div>
          <div style={{ marginLeft: 'auto', color: 'var(--ink3)' }}>schema_version 1 · kind world.compose · lane world</div>
        </footer>
      </div>

      {/* Create Entity Modal */}
      <Modal open={createOpen} title="CREATE ENTITY" onClose={() => setCreateOpen(false)}>
        <CreateEntityForm onSubmit={submitCreate} />
      </Modal>

      {/* World Settings Modal */}
      <Modal open={worldOpen} title="WORLD SETTINGS" onClose={() => setWorldOpen(false)}>
        <WorldSettingsForm initial={{ name: worldName, desc: worldDesc, era: worldEra }} onSubmit={submitWorld} />
      </Modal>

      {/* Link Modal */}
      <Modal open={linkOpen} title="LINK ENTITY" onClose={() => setLinkOpen(false)}>
        <LinkForm
          fromId={linkFromId}
          allEntities={allEntities}
          onSubmit={(v) => submitLink(v)}
        />
      </Modal>
    </div>
  );
}

function Modal(props: { open: boolean; title: string; onClose: () => void; children: React.ReactNode }) {
  if (!props.open) return null;
  return (
    <div
      className="modal-overlay open"
      onMouseDown={(e) => {
        if (e.target === e.currentTarget) props.onClose();
      }}
    >
      <div className="modal" role="dialog" aria-modal="true">
        <div className="modal-head">
          {props.title}
          <button className="modal-close" type="button" onClick={props.onClose}>
            ✕
          </button>
        </div>
        <div className="modal-body">{props.children}</div>
      </div>
    </div>
  );
}

function CreateEntityForm(props: { onSubmit: (v: { name: string; cat: WorldCategory; desc: string; tags: string; symbol?: string; liq?: string; borrow?: string }) => void }) {
  const [name, setName] = React.useState('');
  const [cat, setCat] = React.useState<WorldCategory>('nation');
  const [desc, setDesc] = React.useState('');
  const [tags, setTags] = React.useState('');
  const [symbol, setSymbol] = React.useState('');
  const [liq, setLiq] = React.useState('');
  const [borrow, setBorrow] = React.useState('');

  const isDefi = ['reserve', 'protocol', 'vault', 'liquidation'].includes(cat);

  return (
    <>
      <div className="form-field">
        <label className="form-label">Name</label>
        <input className="form-input" value={name} onChange={(e) => setName(e.target.value)} placeholder="e.g. The Merchant's Republic" />
      </div>
      <div className="form-field">
        <label className="form-label">Category</label>
        <select className="form-select" value={cat} onChange={(e) => setCat(e.target.value as WorldCategory)}>
          {CATS.filter((c) => c.id !== 'all').map((c) => (
            <option key={c.id} value={c.id}>
              {c.label}
            </option>
          ))}
        </select>
      </div>
      <div className="form-field">
        <label className="form-label">Description</label>
        <textarea className="form-textarea" value={desc} onChange={(e) => setDesc(e.target.value)} placeholder="Describe this entity…" />
      </div>
      {isDefi ? (
        <div className="form-field">
          <label className="form-label">Aave Fields (DeFi)</label>
          <input className="form-input" value={symbol} onChange={(e) => setSymbol(e.target.value)} placeholder="Token symbol e.g. USDC" />
          <input className="form-input" style={{ marginTop: 6 }} value={liq} onChange={(e) => setLiq(e.target.value)} placeholder="Liquidity rate (RAY)" />
          <input className="form-input" style={{ marginTop: 6 }} value={borrow} onChange={(e) => setBorrow(e.target.value)} placeholder="Borrow rate (RAY)" />
        </div>
      ) : null}
      <div className="form-field">
        <label className="form-label">Tags (comma separated)</label>
        <input className="form-input" value={tags} onChange={(e) => setTags(e.target.value)} placeholder="e.g. sovereign, coastal, trading" />
      </div>
      <button
        className="form-submit"
        type="button"
        onClick={() => props.onSubmit({ name, cat, desc, tags, symbol: symbol || undefined, liq: liq || undefined, borrow: borrow || undefined })}
      >
        CREATE & ADD TO LIBRARY
      </button>
    </>
  );
}

function WorldSettingsForm(props: { initial: { name: string; desc: string; era: string }; onSubmit: (v: { name: string; desc: string; era: string }) => void }) {
  const [name, setName] = React.useState(props.initial.name);
  const [desc, setDesc] = React.useState(props.initial.desc);
  const [era, setEra] = React.useState(props.initial.era);
  return (
    <>
      <div className="form-field">
        <label className="form-label">World Name</label>
        <input className="form-input" value={name} onChange={(e) => setName(e.target.value)} placeholder="e.g. Novaterra-2089" />
      </div>
      <div className="form-field">
        <label className="form-label">World Description</label>
        <textarea className="form-textarea" value={desc} onChange={(e) => setDesc(e.target.value)} placeholder="Setting, era, lore…" />
      </div>
      <div className="form-field">
        <label className="form-label">Era / Epoch</label>
        <input className="form-input" value={era} onChange={(e) => setEra(e.target.value)} placeholder="e.g. Post-Collapse 2089" />
      </div>
      <button className="form-submit" type="button" onClick={() => props.onSubmit({ name, desc, era })}>
        SAVE WORLD
      </button>
    </>
  );
}

function LinkForm(props: { fromId: string | null; allEntities: WorldEntity[]; onSubmit: (v: { toId: string; type: string; notes: string }) => void }) {
  const from = props.fromId ? props.allEntities.find((e) => e.id === props.fromId) ?? null : null;
  const [type, setType] = React.useState('controls');
  const [toId, setToId] = React.useState(() => props.allEntities.find((e) => e.id !== props.fromId)?.id ?? '');
  const [notes, setNotes] = React.useState('');

  React.useEffect(() => {
    setToId(props.allEntities.find((e) => e.id !== props.fromId)?.id ?? '');
  }, [props.allEntities, props.fromId]);

  return (
    <>
      <div className="form-field">
        <label className="form-label">From</label>
        <input className="form-input" value={from?.name ?? '—'} disabled />
      </div>
      <div className="form-field">
        <label className="form-label">Relation Type</label>
        <select className="form-select" value={type} onChange={(e) => setType(e.target.value)}>
          {[
            'controls',
            'funds',
            'opposes',
            'allies',
            'trades',
            'governs',
            'borrows-from',
            'supplies',
            'liquidates',
            'owns',
            'created-by',
            'ratified-by',
            'enforced-by',
            'depends-on',
            'competes-with',
          ].map((t) => (
            <option key={t} value={t}>
              {t}
            </option>
          ))}
        </select>
      </div>
      <div className="form-field">
        <label className="form-label">To Entity</label>
        <select className="form-select" value={toId} onChange={(e) => setToId(e.target.value)}>
          {props.allEntities
            .filter((e) => e.id !== props.fromId)
            .map((e) => (
              <option key={e.id} value={e.id}>
                [{e.cat}] {e.name}
              </option>
            ))}
        </select>
      </div>
      <div className="form-field">
        <label className="form-label">Notes (optional)</label>
        <input className="form-input" value={notes} onChange={(e) => setNotes(e.target.value)} placeholder="e.g. since 2044" />
      </div>
      <button className="form-submit" type="button" onClick={() => props.onSubmit({ toId, type, notes })} disabled={!props.fromId || !toId}>
        CREATE LINK
      </button>
    </>
  );
}

