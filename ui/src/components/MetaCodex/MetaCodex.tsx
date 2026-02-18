import React from 'react';
import type { EmbedDef, FieldDef, FieldType, PatchDef, ResolvedField, TemplateDef, TemplateKind } from './meta-types';
import { SEED_TEMPLATES } from './seed';

type ComposerMode = 'define' | 'compose' | 'instance';
type PreviewTab = 'schema' | 'instance' | 'lineage' | 'resolved';
type StreamFilter = 'all' | 'define' | 'compose' | 'inherit' | 'embed' | 'field' | 'instance' | 'compile' | 'patch';

type StreamEvent = { seq: number; evtype: StreamFilter; cls: string; json: string };

const FIELD_TYPES: FieldType[] = ['string', 'number', 'boolean', 'enum', 'array', 'object', 'ref', 'template', 'sha256', 'timestamp', 'url', 'ndjson'];

const TYPE_COLORS: Record<FieldType, string> = {
  string: 'var(--t-string)',
  number: 'var(--t-number)',
  boolean: 'var(--t-bool)',
  enum: 'var(--t-enum)',
  ref: 'var(--t-ref)',
  array: 'var(--t-array)',
  object: 'var(--t-object)',
  template: 'var(--t-template)',
  sha256: 'var(--amber)',
  timestamp: 'var(--blue)',
  url: 'var(--cyan)',
  ndjson: 'var(--amber2)',
};

const KIND_GROUPS: Array<{ kind: string; label: string; badge: string }> = [
  { kind: 'template.meta', label: '◈ META', badge: 'badge-core' },
  { kind: 'template.core', label: '■ CORE', badge: 'badge-core' },
  { kind: 'template.derived', label: '↳ DERIVED', badge: 'badge-derived' },
  { kind: 'template.composed', label: '⊕ COMPOSED', badge: 'badge-composed' },
  { kind: 'template.instance', label: '• INSTANCE', badge: 'badge-instance' },
  { kind: 'template.patch', label: '⊘ PATCH', badge: 'badge-derived' },
  { kind: 'other', label: '⬡ DOMAIN', badge: 'badge-instance' },
];

function fnv1a32(str: string) {
  let h = 0x811c9dc5;
  for (let i = 0; i < str.length; i++) {
    h ^= str.charCodeAt(i);
    h = Math.imul(h, 0x01000193) >>> 0;
  }
  return h >>> 0;
}

function shaFaux(obj: any) {
  // UI-only "sha256:" label; for receipts we compute real sha256 of export.
  return `sha256:${fnv1a32(JSON.stringify(obj)).toString(16).padStart(8, '0')}`;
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
  return s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');
}

function colorJSON(s: string) {
  return escapeHtml(s)
    .replace(/"([^"]+)":/g, '<span class="sk">"$1":</span>')
    .replace(/: "([^"]*)"/g, ': <span class="ss">"$1"</span>')
    .replace(/: (-?[\\d.]+)/g, ': <span class="sn">$1</span>')
    .replace(/: (true|false|null)/g, ': <span class="sb">$1</span>');
}

function downloadText(name: string, text: string, mime = 'text/plain') {
  const blob = new Blob([text], { type: mime });
  const a = document.createElement('a');
  a.href = URL.createObjectURL(blob);
  a.download = name;
  a.click();
  setTimeout(() => URL.revokeObjectURL(a.href), 2500);
}

function kindGroup(kind: string) {
  const known = ['template.meta', 'template.core', 'template.derived', 'template.composed', 'template.instance', 'template.patch'];
  return known.includes(kind) ? kind : 'other';
}

function makeId(prefix: string, n: number) {
  return `${prefix}${n.toString(36)}`;
}

function mkField(id: string, type: FieldType): FieldDef {
  return { id, key: '', type, required: false, default: '', desc: '', enum_values: '' };
}

function mkTemplate(id: string, name: string, kind: TemplateKind): TemplateDef {
  return {
    id,
    name,
    kind,
    fields: [],
    inherits: [],
    embeds: [],
    patches: [],
    compiled: false,
    resolved_fields: [],
    sha256: null,
    source: 'user',
    created_at: new Date().toISOString(),
  };
}

function resolveFields(templates: TemplateDef[], tmpl: TemplateDef, visited: Set<string> = new Set()): ResolvedField[] {
  if (visited.has(tmpl.id)) return [];
  visited.add(tmpl.id);
  const result: ResolvedField[] = [];

  for (const pid of tmpl.inherits || []) {
    const parent = templates.find((t) => t.id === pid);
    if (!parent) continue;
    for (const f of resolveFields(templates, parent, visited)) result.push({ ...f, source: parent.name });
  }

  for (const f of tmpl.fields) result.push({ ...f, source: tmpl.name });

  for (const em of tmpl.embeds || []) {
    const et = templates.find((t) => t.id === em.template_id);
    result.push({
      id: `${em.template_id}_embed`,
      key: em.key,
      type: em.cardinality === 'array' ? 'array' : 'object',
      required: false,
      default: '',
      desc: `Embedded ${et?.name || em.template_id} [${em.cardinality}]`,
      source: `embed:${et?.name || em.template_id}`,
      embed: true,
    });
  }

  return result;
}

function validateTemplate(t: TemplateDef) {
  const keys = t.fields.map((f) => f.key.trim()).filter(Boolean);
  const dupes = keys.filter((k, i) => keys.indexOf(k) !== i);
  if (dupes.length) return `duplicate keys: ${dupes.join(', ')}`;
  const emptyKeys = t.fields.filter((f) => !f.key.trim());
  if (emptyKeys.length) return 'fields with empty keys';
  return null;
}

export default function MetaCodex() {
  const [templates, setTemplates] = React.useState<TemplateDef[]>(() => SEED_TEMPLATES.map((t) => ({ ...t, fields: t.fields.map((f) => ({ ...f })), embeds: [...t.embeds], patches: [...t.patches], inherits: [...t.inherits], resolved_fields: [] })));
  const [activeId, setActiveId] = React.useState<string>('METAMETA');

  const [composerMode, setComposerMode] = React.useState<ComposerMode>('define');
  const [previewTab, setPreviewTab] = React.useState<PreviewTab>('schema');

  const [seq, setSeq] = React.useState(0);
  const [events, setEvents] = React.useState<StreamEvent[]>([]);
  const [streamFilter, setStreamFilter] = React.useState<Set<StreamFilter>>(() => new Set(['all']));

  const [compileStatus, setCompileStatus] = React.useState<{ kind: 'idle' | 'ok' | 'err'; text: string }>({ kind: 'idle', text: '— ready' });

  const counters = React.useRef({ t: 1000, f: 2000 });

  const active = React.useMemo(() => templates.find((t) => t.id === activeId) || null, [templates, activeId]);

  const emit = React.useCallback(
    (event: string, payload: any, cls: string, evtype: StreamFilter) => {
      setSeq((p) => p + 1);
      setEvents((prev) => {
        const nextSeq = prev.length ? prev[prev.length - 1].seq + 1 : 1;
        const rec = {
          schema_version: 1,
          kind: 'template.event',
          lane: 'metacodex',
          seq: nextSeq,
          event,
          payload: { ...payload, template_name: active?.name || '—', template_id: activeId || '—' },
        };
        return [...prev, { seq: nextSeq, evtype, cls, json: JSON.stringify(rec) }];
      });
    },
    [active?.name, activeId],
  );

  React.useEffect(() => {
    if (events.length === 0) emit('metacodex.start', { schema_version: 1, seed_templates: SEED_TEMPLATES.length, generated_at: '1970-01-01T00:00:00Z' }, 'ev-start', 'all');
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, []);

  const totalFields = React.useMemo(() => templates.reduce((s, t) => s + t.fields.length, 0), [templates]);

  const grouped = React.useMemo(() => {
    const groups: Record<string, TemplateDef[]> = {};
    templates.forEach((t) => {
      const g = kindGroup(t.kind);
      if (!groups[g]) groups[g] = [];
      groups[g].push(t);
    });
    Object.values(groups).forEach((arr) => arr.sort((a, b) => a.name.localeCompare(b.name)));
    return groups;
  }, [templates]);

  const visibleEvents = React.useMemo(() => {
    if (streamFilter.has('all')) return events;
    return events.filter((e) => streamFilter.has(e.evtype));
  }, [events, streamFilter]);

  const setTemplate = (id: string, updater: (t: TemplateDef) => void) => {
    setTemplates((prev) =>
      prev.map((t) => {
        if (t.id !== id) return t;
        const next = { ...t, fields: t.fields.map((f) => ({ ...f })), inherits: [...t.inherits], embeds: [...t.embeds], patches: [...t.patches], resolved_fields: [...t.resolved_fields] };
        updater(next);
        return next;
      }),
    );
  };

  const loadTemplate = (id: string) => {
    setActiveId(id);
    const t = templates.find((x) => x.id === id);
    setCompileStatus({ kind: 'idle', text: '— ready' });
    if (t) emit('template.select', { action: 'load', kind: t.kind, field_count: t.fields.length }, 'ev-define', 'define');
  };

  const newTemplate = () => {
    const id = makeId('t', counters.current.t++);
    const t = mkTemplate(id, 'new.template', 'template.core');
    setTemplates((prev) => [...prev, t]);
    setActiveId(id);
    emit('template.define.start', { name: t.name, kind: t.kind }, 'ev-define', 'define');
  };

  const resetAll = () => {
    if (!confirm('Reset to seed templates? All user templates will be lost.')) return;
    setTemplates(SEED_TEMPLATES.map((t) => ({ ...t, fields: t.fields.map((f) => ({ ...f })), inherits: [...t.inherits], embeds: [...t.embeds], patches: [...t.patches], resolved_fields: [] })));
    setActiveId('METAMETA');
    setSeq(0);
    setEvents([]);
    setStreamFilter(new Set(['all']));
    setCompileStatus({ kind: 'idle', text: '— ready' });
  };

  const saveTemplate = () => {
    if (!active) return;
    setTemplate(active.id, (t) => {
      t.sha256 = shaFaux({ name: t.name, fields: t.fields, inherits: t.inherits, embeds: t.embeds });
      t.compiled = false;
    });
    emit('template.define.save', { name: active.name, kind: active.kind, field_count: active.fields.length, sha256: active.sha256 || shaFaux(active) }, 'ev-define', 'define');
    setCompileStatus({ kind: 'ok', text: `saved · ${(active.sha256 || shaFaux(active)).slice(0, 16)}…` });
  };

  const forkTemplate = () => {
    if (!active) return;
    const id = makeId('t', counters.current.t++);
    const forked: TemplateDef = {
      ...JSON.parse(JSON.stringify(active)),
      id,
      name: `${active.name}.fork`,
      kind: 'template.derived',
      source: 'user',
      created_at: new Date().toISOString(),
      compiled: false,
      sha256: null,
      inherits: [active.id],
      fields: [],
      embeds: [],
      patches: [],
      resolved_fields: [],
    };
    setTemplates((prev) => [...prev, forked]);
    setActiveId(id);
    emit('template.fork', { source_id: active.id, source_name: active.name, fork_id: forked.id }, 'ev-compose', 'compose');
  };

  const compile = () => {
    if (!active) {
      setCompileStatus({ kind: 'err', text: '✗ no template selected' });
      return;
    }
    const err = validateTemplate(active);
    if (err) {
      setCompileStatus({ kind: 'err', text: `✗ ${err}` });
      return;
    }
    setTemplates((prev) =>
      prev.map((t) => {
        if (t.id !== active.id) return t;
        const resolved = resolveFields(prev, t);
        const sha = shaFaux({ name: t.name, fields: t.fields, inherits: t.inherits, embeds: t.embeds });
        return { ...t, resolved_fields: resolved, sha256: sha, compiled: true };
      }),
    );
    emit(
      'template.compile',
      {
        field_count: active.fields.length,
        resolved_count: resolveFields(templates, active).length,
        inherit_count: active.inherits.length,
        embed_count: active.embeds.length,
        sha256: active.sha256 || shaFaux(active),
      },
      'ev-compile',
      'compile',
    );
    const resolvedCount = resolveFields(templates, active).length;
    setCompileStatus({ kind: 'ok', text: `✓ compiled · ${resolvedCount} resolved fields · ${(active.sha256 || shaFaux(active)).slice(0, 16)}…` });
  };

  const exportAll = async () => {
    const rid = `sha256:${fnv1a32(`${templates.map((t) => t.id).join('|')}::${seq}`).toString(16).padStart(8, '0')}`;
    const out: string[] = [];
    let s = 0;
    out.push(
      JSON.stringify({
        schema_version: 1,
        kind: 'metacodex.export',
        lane: 'metacodex',
        seq: ++s,
        event: 'metacodex.export.start',
        run_id: rid,
        payload: { template_count: templates.length, generated_at: new Date().toISOString() },
      }),
    );
    out.push(
      JSON.stringify({
        schema_version: 1,
        kind: 'template.meta',
        lane: 'metacodex',
        seq: ++s,
        event: 'template.meta.record',
        payload: { name: 'template.meta', kind: 'template.meta', self_describing: true, note: 'This template describes all other templates in this stream.' },
      }),
    );
    templates.forEach((t) => {
      out.push(
        JSON.stringify({
          schema_version: 1,
          kind: t.kind,
          lane: 'metacodex',
          seq: ++s,
          event: 'template.define.record',
          payload: {
            template_id: t.id,
            name: t.name,
            kind: t.kind,
            fields: t.fields,
            inherits: t.inherits,
            embeds: t.embeds,
            patches: t.patches,
            compiled: t.compiled,
            sha256: t.sha256 || shaFaux(t),
            source: t.source,
            resolved_field_count: t.resolved_fields?.length || 0,
          },
        }),
      );
    });
    out.push(
      JSON.stringify({
        schema_version: 1,
        kind: 'metacodex.export',
        lane: 'metacodex',
        seq: ++s,
        event: 'metacodex.export.end',
        run_id: rid,
        payload: { pass: true, template_ids: templates.map((t) => t.id) },
      }),
    );
    const nd = out.join('\n') + '\n';
    const enc = new TextEncoder();
    const sha = await sha256Hex(enc.encode(nd));
    const checkRunId = await sha256Hex(enc.encode(`${sha}\n${rid}\n`));
    const check = {
      schema_version: 1,
      kind: 'metacodex.export.check',
      lane_id: 'metacodex',
      pass: true,
      run_id: `sha256:${checkRunId}`,
      outputs: [{ path: 'metacodex.ndjson', sha256: `sha256:${sha}` }],
      meta: { template_count: templates.length, event_count: out.length, export_run_id: rid },
    };
    downloadText(`metacodex.ndjson`, nd, 'application/x-ndjson');
    downloadText(`metacodex.check.json`, JSON.stringify(check, null, 2) + '\n', 'application/json');
    emit('metacodex.export', { template_count: templates.length, lines: out.length, run_id: rid }, 'ev-export', 'all');
  };

  const [inheritOpen, setInheritOpen] = React.useState(false);
  const [inheritPick, setInheritPick] = React.useState<Set<string>>(new Set());
  const [inheritMode, setInheritMode] = React.useState<'extend' | 'override' | 'mixin'>('extend');

  const [embedOpen, setEmbedOpen] = React.useState(false);
  const [embedPick, setEmbedPick] = React.useState<string | null>(null);
  const [embedKey, setEmbedKey] = React.useState('');
  const [embedCard, setEmbedCard] = React.useState<EmbedDef['cardinality']>('single');

  const [patchOpen, setPatchOpen] = React.useState(false);
  const [patchPick, setPatchPick] = React.useState<string | null>(null);
  const [patchKey, setPatchKey] = React.useState('');
  const [patchValue, setPatchValue] = React.useState('');
  const [patchReason, setPatchReason] = React.useState('');

  const openInheritModal = () => {
    if (!active) return;
    setInheritPick(new Set(active.inherits));
    setInheritOpen(true);
  };
  const applyInherit = () => {
    if (!active) return;
    const picked = Array.from(inheritPick);
    setTemplate(active.id, (t) => {
      for (const pid of picked) if (!t.inherits.includes(pid)) t.inherits.push(pid);
      t.compiled = false;
    });
    picked.forEach((pid) => {
      const p = templates.find((x) => x.id === pid);
      emit('template.inherit.add', { parent_id: pid, parent_name: p?.name, mode: inheritMode }, 'ev-inherit', 'inherit');
    });
    setInheritOpen(false);
  };

  const openEmbedModal = () => {
    setEmbedPick(null);
    setEmbedKey('');
    setEmbedCard('single');
    setEmbedOpen(true);
  };
  const applyEmbed = () => {
    if (!active || !embedPick) return;
    const et = templates.find((t) => t.id === embedPick);
    const key = embedKey.trim() || et?.name.split('.').pop() || 'embedded';
    setTemplate(active.id, (t) => {
      if (!t.embeds.find((e) => e.template_id === embedPick)) t.embeds.push({ template_id: embedPick, key, cardinality: embedCard });
      t.compiled = false;
    });
    emit('template.embed.add', { embed_id: embedPick, embed_name: et?.name, key, cardinality: embedCard }, 'ev-embed', 'embed');
    setEmbedOpen(false);
  };

  const openPatchModal = () => {
    setPatchPick(null);
    setPatchKey('');
    setPatchValue('');
    setPatchReason('');
    setPatchOpen(true);
  };
  const applyPatch = () => {
    if (!active || !patchPick || !patchKey.trim()) return;
    const target = templates.find((t) => t.id === patchPick);
    const patch: PatchDef = { target_id: patchPick, key: patchKey.trim(), value: patchValue.trim(), reason: patchReason.trim(), sha256: shaFaux({ target_id: patchPick, key: patchKey.trim(), value: patchValue.trim() }) };
    setTemplate(active.id, (t) => {
      t.patches.push(patch);
      t.compiled = false;
    });
    emit('template.patch.apply', { target_id: patchPick, target_name: target?.name, key: patch.key, value: patch.value, reason: patch.reason }, 'ev-patch', 'patch');
    setPatchOpen(false);
  };

  const addField = (type: FieldType) => {
    if (!active) return;
    const fid = makeId('f', counters.current.f++);
    setTemplate(active.id, (t) => {
      t.fields.push(mkField(fid, type));
      t.compiled = false;
    });
    emit('template.field.add', { field_id: fid, type, index: active.fields.length }, 'ev-field', 'field');
  };

  const updateField = (fid: string, patch: Partial<FieldDef>) => {
    if (!active) return;
    setTemplate(active.id, (t) => {
      const f = t.fields.find((x) => x.id === fid);
      if (!f) return;
      Object.assign(f, patch);
      t.compiled = false;
    });
  };

  const removeField = (fid: string) => {
    if (!active) return;
    setTemplate(active.id, (t) => {
      t.fields = t.fields.filter((f) => f.id !== fid);
      t.compiled = false;
    });
    emit('template.field.remove', { field_id: fid }, 'ev-field', 'field');
  };

  const toggleReq = (fid: string) => {
    if (!active) return;
    setTemplate(active.id, (t) => {
      const f = t.fields.find((x) => x.id === fid);
      if (!f) return;
      f.required = !f.required;
      t.compiled = false;
    });
  };

  const removeInherit = (pid: string) => {
    if (!active) return;
    setTemplate(active.id, (t) => {
      t.inherits = t.inherits.filter((x) => x !== pid);
      t.compiled = false;
    });
    emit('template.inherit.remove', { parent_id: pid }, 'ev-inherit', 'inherit');
  };

  const removeEmbed = (tid: string) => {
    if (!active) return;
    setTemplate(active.id, (t) => {
      t.embeds = t.embeds.filter((e) => e.template_id !== tid);
      t.compiled = false;
    });
    emit('template.embed.remove', { embed_id: tid }, 'ev-embed', 'embed');
  };

  const updateEmbed = (tid: string, patch: Partial<EmbedDef>) => {
    if (!active) return;
    setTemplate(active.id, (t) => {
      const em = t.embeds.find((e) => e.template_id === tid);
      if (!em) return;
      Object.assign(em, patch);
      t.compiled = false;
    });
  };

  const setActiveName = (name: string) => {
    if (!active) return;
    setTemplate(active.id, (t) => {
      t.name = name;
      t.compiled = false;
    });
  };

  const setActiveKind = (kind: TemplateKind) => {
    if (!active) return;
    setTemplate(active.id, (t) => {
      t.kind = kind;
      t.compiled = false;
    });
  };

  const [instanceValues, setInstanceValues] = React.useState<Record<string, any>>({});
  React.useEffect(() => {
    setInstanceValues({});
  }, [activeId, previewTab]);

  const emitInstance = () => {
    if (!active || !active.compiled) return;
    const payload: any = {};
    active.resolved_fields.filter((f) => !f.embed).forEach((f) => {
      const v = instanceValues[f.id];
      if (f.type === 'number') payload[f.key] = Number(v || 0);
      else if (f.type === 'boolean') payload[f.key] = Boolean(v);
      else payload[f.key] = v ?? '';
    });
    payload.schema_version = 1;
    payload.kind = active.kind;
    payload.instance_of = active.id;
    payload.sha256 = shaFaux(payload);
    emit('template.instance.emit', payload, 'ev-instance', 'instance');
    setPreviewTab('schema');
  };

  const renderSchema = () => {
    if (!active) return null;
    const kindColor = active.kind.includes('meta') ? 'var(--amber)' : active.kind.includes('derived') ? 'var(--cyan)' : active.kind.includes('composed') ? 'var(--violet)' : 'var(--green)';
    const parents = active.inherits.map((pid) => templates.find((x) => x.id === pid)?.name || pid);
    return (
      <div>
        <div style={{ marginBottom: 10 }}>
          <div style={{ fontFamily: 'Fraunces, serif', fontStyle: 'italic', fontSize: 16, color: 'var(--bright)', marginBottom: 4 }}>{active.name}</div>
          <div style={{ fontSize: 8, color: kindColor as any, letterSpacing: '.2em', textTransform: 'uppercase', marginBottom: 6 }}>{active.kind}</div>
          {parents.length ? (
            <div style={{ fontSize: 8, color: 'var(--dim)', marginBottom: 4 }}>
              inherits: <span style={{ color: 'var(--cyan)' }}>{parents.join(' · ')}</span>
            </div>
          ) : null}
          {active.embeds.length ? (
            <div style={{ fontSize: 8, color: 'var(--dim)' }}>
              embeds:{' '}
              <span style={{ color: 'var(--violet)' }}>
                {active.embeds
                  .map((e) => {
                    const et = templates.find((x) => x.id === e.template_id);
                    return `${et?.name || e.template_id}[${e.cardinality}] as .${e.key}`;
                  })
                  .join(' · ')}
              </span>
            </div>
          ) : null}
        </div>

        {active.fields.length ? (
          <table className="schema-table">
            <thead>
              <tr>
                <th>key</th>
                <th>type</th>
                <th>req</th>
                <th>default</th>
              </tr>
            </thead>
            <tbody>
              {active.fields.map((f) => (
                <tr key={f.id}>
                  <td className="field-name-cell">
                    {f.key || '—'}
                    <span className="field-source">{f.desc || ''}</span>
                  </td>
                  <td>
                    <span className="type-chip" style={{ background: `${TYPE_COLORS[f.type]}22`, color: TYPE_COLORS[f.type] as any }}>
                      {f.type}
                    </span>
                  </td>
                  <td style={{ color: 'var(--dim)' }}>{f.required ? <span style={{ color: 'var(--amber)' }}>✓ req</span> : 'opt'}</td>
                  <td style={{ color: 'var(--mid)' }}>{f.default || ''}</td>
                </tr>
              ))}
            </tbody>
          </table>
        ) : (
          <div style={{ color: 'var(--dim)', fontStyle: 'italic', fontSize: 10 }}>No fields defined yet.</div>
        )}

        <div style={{ marginTop: 10, padding: 6, background: 'var(--void3)', border: '1px solid var(--wire)' }}>
          <div style={{ fontSize: 8, color: 'var(--dim)' }}>sha256</div>
          <div style={{ fontSize: 8, color: 'var(--amber)', wordBreak: 'break-all' }}>{active.sha256 || '— not compiled'}</div>
        </div>
      </div>
    );
  };

  const renderResolved = () => {
    if (!active) return null;
    if (!active.compiled) return <div style={{ color: 'var(--dim)', fontStyle: 'italic', padding: 16, fontSize: 10 }}>Compile first to see resolved schema.</div>;
    return (
      <div>
        <div style={{ marginBottom: 8, fontSize: 9, color: 'var(--dim)' }}>{active.resolved_fields.length} resolved fields (all inheritance merged)</div>
        <table className="schema-table">
          <thead>
            <tr>
              <th>key</th>
              <th>type</th>
              <th>req</th>
              <th>default/src</th>
            </tr>
          </thead>
          <tbody>
            {active.resolved_fields.map((f) => (
              <tr key={`${f.id}:${f.source}`}>
                <td className="field-name-cell">
                  {f.key}
                  <span className="field-source">from: {f.source}</span>
                </td>
                <td>
                  <span className="type-chip" style={{ background: `${TYPE_COLORS[f.type]}22`, color: TYPE_COLORS[f.type] as any }}>
                    {f.type}
                  </span>
                </td>
                <td style={{ color: 'var(--dim)' }}>{f.required ? <span style={{ color: 'var(--amber)' }}>✓</span> : '—'}</td>
                <td style={{ color: f.embed ? 'var(--violet)' : 'var(--dim)', fontSize: 8 }}>{f.embed ? 'embed' : f.default || ''}</td>
              </tr>
            ))}
          </tbody>
        </table>
      </div>
    );
  };

  const renderLineage = () => {
    if (!active) return null;
    const lines: React.ReactNode[] = [];
    const walk = (tmpl: TemplateDef, depth: number) => {
      lines.push(
        <div
          key={`ln:${tmpl.id}:${depth}`}
          className={`ln-node ${depth === 0 ? 'root' : ''}`}
          style={{ paddingLeft: depth * 16 + 8 }}
          onClick={() => loadTemplate(tmpl.id)}
        >
          <span className="ln-arrow">{depth > 0 ? '↳' : ''}</span>
          <span className="ln-name">{tmpl.name}</span>
          <span className="ln-fields">
            [{tmpl.fields.length}f {tmpl.embeds.length}e]
          </span>
        </div>,
      );
      tmpl.inherits.forEach((pid) => {
        const p = templates.find((x) => x.id === pid);
        if (p) walk(p, depth + 1);
      });
      tmpl.embeds.forEach((em) => {
        const et = templates.find((x) => x.id === em.template_id);
        if (!et) return;
        lines.push(
          <div key={`em:${tmpl.id}:${em.template_id}:${depth}`} className="ln-node" style={{ paddingLeft: (depth + 1) * 16 + 8, borderLeftColor: 'var(--violet)' }}>
            <span style={{ color: 'var(--violet)' }}>⊕ {em.key} → </span>
            <span className="ln-name" style={{ color: 'var(--violet)' }}>
              {et.name}
            </span>
            <span className="ln-fields">[{em.cardinality}]</span>
          </div>,
        );
      });
    };
    walk(active, 0);
    const children = templates.filter((x) => x.id !== active.id && x.inherits.includes(active.id));
    if (children.length) {
      lines.push(
        <div key="children-h" style={{ fontSize: 8, color: 'var(--dim)', letterSpacing: '.15em', padding: '8px 8px 3px', textTransform: 'uppercase', borderTop: '1px solid var(--void4)', marginTop: 6 }}>
          Derived from this
        </div>,
      );
      children.forEach((c) =>
        lines.push(
          <div key={`child:${c.id}`} className="ln-node" style={{ borderLeftColor: 'var(--green)' }} onClick={() => loadTemplate(c.id)}>
            <span style={{ color: 'var(--green)' }}>↳</span>
            <span className="ln-name">{c.name}</span>
            <span className="ln-fields">[{c.fields.length}f]</span>
          </div>,
        ),
      );
    }
    return <div className="lineage-tree">{lines}</div>;
  };

  const renderInstance = () => {
    if (!active) return null;
    if (!active.compiled) return <div style={{ color: 'var(--dim)', fontStyle: 'italic', padding: 16, fontSize: 10 }}>Compile template first.</div>;
    const fields = active.resolved_fields.filter((f) => !f.embed);
    return (
      <div>
        <div style={{ fontSize: 9, color: 'var(--dim)', marginBottom: 8 }}>
          Fill instance of <span style={{ color: 'var(--amber)' }}>{active.name}</span>
        </div>
        {fields.map((f) => {
          const typeColor = TYPE_COLORS[f.type];
          const val = instanceValues[f.id];
          const setVal = (v: any) => setInstanceValues((p) => ({ ...p, [f.id]: v }));
          return (
            <div className="inst-field" key={f.id}>
              <div className="inst-label">
                <span style={{ color: typeColor, fontSize: 8 }}>{f.type}</span>
                <span>{f.key}</span>
                {f.required ? <span className="req-star">★</span> : null}
                <span style={{ fontSize: 7, color: 'var(--void4)' }}>from {f.source}</span>
              </div>
              {f.type === 'boolean' ? (
                <input className="inst-checkbox" type="checkbox" checked={Boolean(val)} onChange={(e) => setVal(e.target.checked)} />
              ) : f.type === 'enum' && f.enum_values ? (
                <select className="inst-select" value={String(val ?? f.default ?? '')} onChange={(e) => setVal(e.target.value)}>
                  {f.enum_values
                    .split(',')
                    .map((x) => x.trim())
                    .filter(Boolean)
                    .map((opt) => (
                      <option key={opt} value={opt}>
                        {opt}
                      </option>
                    ))}
                </select>
              ) : f.type === 'string' && !f.default ? (
                <textarea className="inst-textarea" value={String(val ?? '')} onChange={(e) => setVal(e.target.value)} placeholder={f.desc || ''} />
              ) : (
                <input className="inst-input" value={String(val ?? f.default ?? '')} onChange={(e) => setVal(e.target.value)} placeholder={f.desc || ''} />
              )}
            </div>
          );
        })}
        <button className="inst-emit-btn" type="button" onClick={emitInstance}>
          ⬡ EMIT AS NDJSON INSTANCE
        </button>
      </div>
    );
  };

  const setFilter = (ev: StreamFilter) => {
    setStreamFilter((prev) => {
      if (ev === 'all') return new Set(['all']);
      const next = new Set(prev);
      next.delete('all');
      if (next.has(ev)) next.delete(ev);
      else next.add(ev);
      if (!next.size) next.add('all');
      return next;
    });
  };

  const switchPreview = (tab: PreviewTab) => {
    setPreviewTab(tab);
  };

  const setComposer = (m: ComposerMode) => {
    setComposerMode(m);
    if (m === 'instance') setPreviewTab('instance');
    else if (m === 'compose') setPreviewTab('lineage');
    else setPreviewTab('schema');
  };

  const kindsForSelect: TemplateKind[] = [
    'template.core',
    'template.derived',
    'template.composed',
    'template.instance',
    'template.patch',
    'template.meta',
    'world.entity',
    'avatar.part',
    'mesh.node',
    'narrative.node',
    'canon.entry',
    'custom',
  ];

  return (
    <div className="mc-root">
      <style>{`
        @import url('https://fonts.googleapis.com/css2?family=Martian+Mono:wght@300;400;600;800&family=Fraunces:ital,opsz,wght@0,9..144,300;0,9..144,700;1,9..144,300;1,9..144,700&display=swap');
        .mc-root{
          --void:#080808;--void2:#0f0f0f;--void3:#161616;--void4:#1e1e1e;--ash:#2a2a2a;--wire:#383838;--dim:#555;--mid:#888;--paper:#c8c0b0;--bright:#e8e0d0;
          --amber:#e8a020;--amber2:#ffc040;--amber3:#ffe090;--ember:#c83820;--cyan:#20c8c0;--violet:#a060e0;--green:#40c870;--blue:#4080d0;
          --t-string:#40c870;--t-number:#4080d0;--t-bool:#a060e0;--t-enum:#e8a020;--t-ref:#20c8c0;--t-array:#c83820;--t-object:#888;--t-template:#ffc040;
          color:var(--paper);font-family:'Martian Mono',ui-monospace,SFMono-Regular,Menlo,Monaco,Consolas,monospace;
        }
        .shell{display:grid;grid-template-rows:36px 1fr 28px;height:calc(100vh - 280px);min-height:760px;border:1px solid var(--wire);border-radius:12px;overflow:hidden;background:var(--void);}
        header{background:var(--void2);border-bottom:1px solid var(--amber);display:flex;align-items:center;justify-content:space-between;padding:0 16px;position:relative;overflow:hidden;}
        header::after{content:'';position:absolute;bottom:0;left:0;right:0;height:1px;background:linear-gradient(90deg,transparent,var(--amber2),var(--amber3),var(--amber2),transparent);animation:scan 4s linear infinite;}
        @keyframes scan{from{transform:translateX(-100%);}to{transform:translateX(100%);}}
        .logo{font-family:'Fraunces',serif;font-style:italic;font-size:15px;color:var(--amber);letter-spacing:0.05em;display:flex;align-items:center;gap:12px;}
        .logo-mono{font-size:9px;color:var(--dim);letter-spacing:0.2em;font-weight:300;font-family:'Martian Mono',monospace;font-style:normal;}
        .hdr-btns{display:flex;gap:4px;flex-wrap:wrap;}
        .hbtn{padding:3px 10px;font-size:9px;letter-spacing:0.12em;background:transparent;border:1px solid var(--wire);color:var(--mid);font-family:inherit;cursor:pointer;transition:all .1s;}
        .hbtn:hover{border-color:var(--amber);color:var(--amber);}
        .hbtn.gold{border-color:var(--amber);color:var(--amber);}
        .hbtn.gold:hover{background:rgba(232,160,32,0.1);}
        .hbtn.red{border-color:var(--ember);color:var(--ember);}
        .hbtn.red:hover{background:rgba(200,56,32,0.08);}
        .body{display:grid;grid-template-columns:220px 1fr 340px 260px;min-height:0;overflow:hidden;}
        .lib{border-right:1px solid var(--wire);background:var(--void2);display:flex;flex-direction:column;overflow:hidden;}
        .composer{display:flex;flex-direction:column;background:var(--void);min-height:0;overflow:hidden;border-right:1px solid var(--wire);}
        .preview-col{display:flex;flex-direction:column;background:var(--void2);border-right:1px solid var(--wire);min-height:0;overflow:hidden;}
        .stream{background:var(--void);display:flex;flex-direction:column;min-height:0;overflow:hidden;}
        .col-head{padding:8px 10px 6px;border-bottom:1px solid var(--wire);font-size:8px;letter-spacing:0.25em;color:var(--amber);text-transform:uppercase;display:flex;justify-content:space-between;align-items:center;background:var(--void3);}
        .col-head-count{color:var(--dim);font-size:8px;}
        .tmpl-tree{flex:1;overflow:auto;padding:4px 0;}
        .tg-head{padding:4px 10px;font-size:8px;letter-spacing:0.18em;color:var(--dim);text-transform:uppercase;display:flex;align-items:center;justify-content:space-between;cursor:pointer;user-select:none;transition:color .1s;border-left:2px solid transparent;}
        .tg-head:hover{color:var(--paper);}
        .tg-head.open{color:var(--amber);border-left-color:var(--amber);}
        .tg-items{display:none;padding:2px 0 4px 10px;}
        .tg-items.open{display:block;}
        .tmpl-item{padding:5px 8px;cursor:pointer;border:1px solid transparent;margin-bottom:2px;transition:all .08s;border-radius:6px;position:relative;}
        .tmpl-item:hover{border-color:var(--wire);background:var(--void3);}
        .tmpl-item.active{border-color:var(--amber);background:rgba(232,160,32,0.06);}
        .tmpl-item.derived::before{content:'↳';position:absolute;left:-10px;color:var(--dim);font-size:9px;}
        .ti-name{color:var(--bright);font-size:10px;font-weight:600;margin-bottom:1px;}
        .ti-kind{color:var(--dim);font-size:8px;letter-spacing:0.08em;}
        .ti-badge{display:inline-block;font-size:7px;padding:1px 4px;border-radius:4px;margin-left:4px;font-weight:600;letter-spacing:0.06em;}
        .badge-core{background:rgba(232,160,32,0.2);color:var(--amber);}
        .badge-derived{background:rgba(32,200,192,0.15);color:var(--cyan);}
        .badge-composed{background:rgba(160,96,224,0.15);color:var(--violet);}
        .badge-instance{background:rgba(64,200,112,0.15);color:var(--green);}
        .composer-top{border-bottom:1px solid var(--wire);background:var(--void2);padding:8px 12px;display:flex;align-items:center;gap:10px;flex-wrap:wrap;}
        .mode-tabs{display:flex;gap:2px;}
        .mtab{padding:4px 10px;font-size:8px;letter-spacing:0.1em;background:transparent;border:1px solid var(--wire);color:var(--dim);font-family:inherit;cursor:pointer;transition:all .1s;text-transform:uppercase;}
        .mtab.active{border-color:var(--amber);color:var(--amber);background:rgba(232,160,32,0.06);}
        .mtab:hover{color:var(--paper);}
        .composer-name-input{flex:1;padding:3px 8px;background:var(--void3);border:1px solid var(--wire);color:var(--bright);font-family:inherit;font-size:11px;outline:none;min-width:140px;}
        .composer-name-input:focus{border-color:var(--amber);}
        .kind-select{padding:3px 6px;background:var(--void3);border:1px solid var(--wire);color:var(--paper);font-family:inherit;font-size:9px;outline:none;}
        .kind-select:focus{border-color:var(--amber);}
        .field-editor{flex:1;overflow:auto;padding:10px 12px;}
        .inherits-strip{margin-bottom:10px;padding:6px 10px;border:1px solid var(--wire);background:var(--void3);display:flex;align-items:center;gap:8px;flex-wrap:wrap;}
        .inherits-label{font-size:8px;color:var(--dim);letter-spacing:0.15em;}
        .inherit-badge{padding:2px 8px;font-size:9px;background:rgba(32,200,192,0.1);border:1px solid var(--cyan);color:var(--cyan);cursor:pointer;transition:all .1s;}
        .inherit-badge:hover{background:rgba(200,56,32,0.1);border-color:var(--ember);color:var(--ember);}
        .inherit-add{padding:2px 8px;font-size:9px;background:transparent;border:1px dashed var(--wire);color:var(--dim);cursor:pointer;transition:all .1s;}
        .inherit-add:hover{border-color:var(--cyan);color:var(--cyan);}
        .field-section-head{font-size:8px;letter-spacing:0.2em;color:var(--dim);text-transform:uppercase;margin:10px 0 5px;padding-bottom:4px;border-bottom:1px solid var(--void4);display:flex;justify-content:space-between;align-items:center;}
        .field-row{display:grid;grid-template-columns:20px 1fr 90px 80px 80px 24px;gap:4px;align-items:center;padding:4px 0;border-bottom:1px solid var(--void4);}
        .field-drag{color:var(--dim);font-size:10px;cursor:grab;text-align:center;}
        .field-key-input,.field-default-input{padding:3px 6px;background:var(--void3);border:1px solid var(--wire);color:var(--bright);font-family:inherit;font-size:10px;outline:none;width:100%;}
        .field-key-input:focus,.field-default-input:focus{border-color:var(--amber);}
        .field-type-sel{padding:3px 4px;background:var(--void3);border:1px solid var(--wire);color:var(--paper);font-family:inherit;font-size:9px;outline:none;width:100%;}
        .field-type-sel:focus{border-color:var(--amber);}
        .field-req{font-size:8px;padding:2px 4px;cursor:pointer;border:1px solid var(--wire);background:transparent;color:var(--dim);transition:all .1s;text-align:center;font-family:inherit;}
        .field-req.on{border-color:var(--amber);color:var(--amber);background:rgba(232,160,32,0.08);}
        .field-rm{background:transparent;border:none;color:var(--wire);cursor:pointer;font-size:12px;text-align:center;transition:color .1s;}
        .field-rm:hover{color:var(--ember);}
        .add-field-row{display:flex;gap:4px;margin-top:8px;flex-wrap:wrap;}
        .add-field-btn{padding:4px 10px;font-size:9px;letter-spacing:0.1em;background:transparent;border:1px dashed var(--wire);color:var(--dim);cursor:pointer;transition:all .1s;font-family:inherit;}
        .add-field-btn:hover{border-color:var(--amber);color:var(--amber);}
        .embed-row{padding:5px 8px;margin-bottom:4px;border:1px solid var(--wire);background:var(--void3);display:flex;align-items:center;gap:8px;}
        .embed-label{font-size:9px;color:var(--cyan);}
        .embed-as{font-size:9px;color:var(--dim);}
        .embed-key{padding:2px 5px;background:var(--void4);border:1px solid var(--wire);color:var(--bright);font-family:inherit;font-size:9px;outline:none;width:120px;}
        .embed-rm{margin-left:auto;background:none;border:none;color:var(--dim);cursor:pointer;font-size:11px;}
        .embed-rm:hover{color:var(--ember);}
        .compile-bar{border-top:1px solid var(--wire);padding:8px 12px;background:var(--void2);display:flex;gap:6px;align-items:center;flex-wrap:wrap;}
        .compile-btn{padding:5px 16px;font-size:9px;letter-spacing:0.15em;background:var(--amber);color:var(--void);border:none;cursor:pointer;font-family:inherit;font-weight:800;transition:all .12s;text-transform:uppercase;}
        .compile-btn:hover{background:var(--amber2);}
        .compile-status{font-size:9px;color:var(--dim);flex:1;min-width:140px;}
        .compile-status.ok{color:var(--green);}
        .compile-status.err{color:var(--ember);}
        .preview-tabs{display:flex;border-bottom:1px solid var(--wire);}
        .ptab{padding:6px 12px;font-size:8px;letter-spacing:0.12em;background:none;border:none;border-bottom:2px solid transparent;color:var(--dim);cursor:pointer;font-family:inherit;text-transform:uppercase;transition:all .1s;margin-bottom:-1px;}
        .ptab.active{color:var(--amber);border-bottom-color:var(--amber);}
        .ptab:hover{color:var(--paper);}
        .schema-preview,.instance-form,.lineage-view{flex:1;overflow:auto;padding:10px;display:none;font-size:9px;line-height:1.7;}
        .schema-preview.active,.instance-form.active,.lineage-view.active{display:block;}
        .schema-table{width:100%;border-collapse:collapse;font-size:9px;}
        .schema-table th{text-align:left;padding:4px 6px;border-bottom:1px solid var(--wire);color:var(--dim);letter-spacing:0.1em;font-weight:400;text-transform:uppercase;font-size:8px;}
        .schema-table td{padding:3px 6px;border-bottom:1px solid var(--void4);}
        .schema-table tr:hover td{background:var(--void3);}
        .field-name-cell{color:var(--bright);font-weight:600;}
        .field-source{font-size:7px;color:var(--dim);display:block;}
        .type-chip{font-size:8px;padding:1px 5px;border-radius:4px;font-weight:600;}
        .inst-field{margin-bottom:8px;}
        .inst-label{display:flex;align-items:center;gap:5px;font-size:8px;color:var(--dim);letter-spacing:0.1em;margin-bottom:3px;}
        .inst-label .req-star{color:var(--amber);}
        .inst-input,.inst-select,.inst-textarea{width:100%;padding:4px 7px;background:var(--void3);border:1px solid var(--wire);color:var(--bright);font-family:inherit;font-size:10px;outline:none;}
        .inst-input:focus,.inst-select:focus,.inst-textarea:focus{border-color:var(--amber);}
        .inst-textarea{height:60px;resize:vertical;}
        .inst-checkbox{accent-color:var(--amber);}
        .inst-emit-btn{display:block;width:100%;padding:6px;margin-top:12px;background:var(--void3);border:1px solid var(--amber);color:var(--amber);font-family:inherit;font-size:10px;letter-spacing:0.1em;cursor:pointer;transition:all .12s;text-transform:uppercase;}
        .inst-emit-btn:hover{background:rgba(232,160,32,0.1);}
        .lineage-tree{font-size:9px;line-height:1.8;}
        .ln-node{padding:4px 8px;margin:2px 0;border-left:2px solid var(--wire);display:flex;align-items:center;gap:8px;cursor:pointer;transition:border-color .1s;}
        .ln-node:hover{border-left-color:var(--amber);}
        .ln-node.root{border-left-color:var(--amber);font-weight:600;}
        .ln-arrow{color:var(--dim);}
        .ln-name{color:var(--bright);}
        .ln-fields{color:var(--dim);font-size:8px;}
        .stream-filter{padding:5px 8px;border-bottom:1px solid var(--wire);border-top:1px solid var(--wire);display:flex;gap:4px;flex-wrap:wrap;background:var(--void2);}
        .sfilter-btn{padding:2px 6px;font-size:7px;letter-spacing:0.08em;border:1px solid var(--wire);background:transparent;color:var(--dim);cursor:pointer;transition:all .08s;font-family:inherit;}
        .sfilter-btn.on{color:var(--amber);border-color:var(--amber);}
        .stream-log{flex:1;overflow:auto;padding:4px;}
        .nd{padding:2px 6px 2px 8px;border-left:2px solid transparent;font-size:8.5px;line-height:1.65;word-break:break-word;border-bottom:1px solid rgba(255,255,255,0.02);transition:background .08s;cursor:default;}
        .nd:hover{background:rgba(255,255,255,0.02);}
        .nd.ev-define{border-left-color:var(--amber);}
        .nd.ev-compose{border-left-color:var(--cyan);}
        .nd.ev-inherit{border-left-color:var(--violet);}
        .nd.ev-embed{border-left-color:var(--blue);}
        .nd.ev-field{border-left-color:var(--green);}
        .nd.ev-instance{border-left-color:var(--green);}
        .nd.ev-compile{border-left-color:var(--amber2);}
        .nd.ev-patch{border-left-color:var(--ember);}
        .nd.ev-start{border-left-color:var(--mid);}
        .nd.ev-export{border-left-color:var(--amber);}
        .nd-flash{animation:ndflash .3s ease-out;}
        @keyframes ndflash{from{background:rgba(232,160,32,0.08);}to{background:transparent;}}
        .sk{color:#6a6a5a;}.ss{color:#50805a;}.sn{color:#5060a0;}.sb{color:#804060;}
        footer{border-top:1px solid var(--wire);background:var(--void2);display:flex;align-items:center;padding:0 14px;font-size:8px;color:var(--dim);gap:18px;letter-spacing:0.08em;}
        footer span{color:var(--amber);}
        .ft-status{margin-left:auto;color:var(--dim);}
        .modal-bg{display:none;position:fixed;inset:0;z-index:999;background:rgba(0,0,0,0.8);align-items:center;justify-content:center;}
        .modal-bg.open{display:flex;}
        .modal{background:var(--void2);border:1px solid var(--amber);width:400px;max-height:80vh;overflow:auto;}
        .modal-hd{background:var(--amber);color:var(--void);padding:7px 12px;display:flex;justify-content:space-between;font-size:10px;font-weight:800;letter-spacing:0.12em;font-family:inherit;}
        .modal-close{background:none;border:none;cursor:pointer;color:var(--void);font-size:14px;}
        .modal-body{padding:12px;}
        .mform-field{margin-bottom:8px;}
        .mform-label{font-size:8px;color:var(--dim);letter-spacing:0.15em;margin-bottom:3px;display:block;text-transform:uppercase;}
        .mform-input,.mform-select{width:100%;padding:4px 7px;background:var(--void3);border:1px solid var(--wire);color:var(--bright);font-family:inherit;font-size:10px;outline:none;}
        .mform-input:focus,.mform-select:focus{border-color:var(--amber);}
        .mform-submit{display:block;width:100%;padding:6px;margin-top:10px;background:var(--amber);color:var(--void);border:none;cursor:pointer;font-family:inherit;font-size:10px;letter-spacing:0.1em;font-weight:800;}
        .mform-submit:hover{background:var(--amber2);}
        .tmpl-picker{max-height:200px;overflow:auto;border:1px solid var(--wire);background:var(--void3);margin-top:4px;}
        .tp-item{padding:5px 8px;cursor:pointer;border-bottom:1px solid var(--void4);display:flex;align-items:center;justify-content:space-between;transition:background .08s;}
        .tp-item:hover{background:rgba(232,160,32,0.06);}
        .tp-item.selected{background:rgba(232,160,32,0.1);color:var(--amber);}
        .tp-name{font-size:10px;color:var(--bright);}
        .tp-kind{font-size:8px;color:var(--dim);}
      `}</style>

      <div className="shell">
        <header>
          <div className="logo">
            Metacodex <span className="logo-mono">NDJSON TEMPLATE ENGINE · v1</span>
          </div>
          <div className="hdr-btns">
            <button className="hbtn" type="button" onClick={newTemplate}>
              + NEW
            </button>
            <button className="hbtn" type="button" onClick={openInheritModal} disabled={!active}>
              ↳ INHERIT
            </button>
            <button className="hbtn" type="button" onClick={openEmbedModal} disabled={!active}>
              ⊕ EMBED
            </button>
            <button className="hbtn" type="button" onClick={openPatchModal} disabled={!active}>
              ⊘ PATCH
            </button>
            <button className="hbtn gold" type="button" onClick={compile} disabled={!active}>
              ▶ COMPILE
            </button>
            <button className="hbtn gold" type="button" onClick={() => void exportAll()}>
              ↓ EXPORT
            </button>
            <button className="hbtn red" type="button" onClick={resetAll}>
              ⊗ RESET
            </button>
          </div>
        </header>

        <div className="body">
          <div className="lib">
            <div className="col-head">
              Template Library <span className="col-head-count">{templates.length} templates</span>
            </div>
            <div className="tmpl-tree">
              {KIND_GROUPS.map((grp) => {
                const items = grouped[grp.kind] || [];
                if (!items.length) return null;
                const isOpenDefault = grp.kind === 'template.core' || grp.kind === 'template.meta' || items.some((t) => t.id === activeId);
                return <LibraryGroup key={grp.kind} label={grp.label} badge={grp.badge} items={items} activeId={activeId} onSelect={loadTemplate} defaultOpen={isOpenDefault} />;
              })}
            </div>
          </div>

          <div className="composer">
            <div className="composer-top">
              <div className="mode-tabs">
                <button className={`mtab ${composerMode === 'define' ? 'active' : ''}`} type="button" onClick={() => setComposer('define')}>
                  DEFINE
                </button>
                <button className={`mtab ${composerMode === 'compose' ? 'active' : ''}`} type="button" onClick={() => setComposer('compose')}>
                  COMPOSE
                </button>
                <button className={`mtab ${composerMode === 'instance' ? 'active' : ''}`} type="button" onClick={() => setComposer('instance')}>
                  INSTANCE
                </button>
              </div>

              <input
                className="composer-name-input"
                value={active?.name || ''}
                placeholder="template_name…"
                onChange={(e) => setActiveName(e.target.value)}
                disabled={!active}
              />
              <select className="kind-select" value={active?.kind || 'template.core'} onChange={(e) => setActiveKind(e.target.value as TemplateKind)} disabled={!active}>
                {kindsForSelect.map((k) => (
                  <option key={k} value={k}>
                    {k}
                  </option>
                ))}
              </select>
            </div>

            <div className="field-editor">
              <div className="inherits-strip">
                <span className="inherits-label">INHERITS:</span>
                <div style={{ display: 'flex', gap: 6, flexWrap: 'wrap' }}>
                  {(active?.inherits || []).map((pid) => {
                    const p = templates.find((x) => x.id === pid);
                    return (
                      <span key={pid} className="inherit-badge" title="click to remove" onClick={() => removeInherit(pid)}>
                        {p?.name || pid} ✕
                      </span>
                    );
                  })}
                </div>
                <button className="inherit-add" type="button" onClick={openInheritModal} disabled={!active}>
                  + inherit
                </button>
              </div>

              <div className="field-section-head">
                Fields <span style={{ color: 'var(--dim)' }}>{active?.fields.length || 0} fields</span>
              </div>
              {(active?.fields || []).map((f) => (
                <div className="field-row" key={f.id}>
                  <div className="field-drag">⋮⋮</div>
                  <input className="field-key-input" placeholder="key" value={f.key} onChange={(e) => updateField(f.id, { key: e.target.value })} />
                  <select
                    className="field-type-sel"
                    value={f.type}
                    style={{ color: TYPE_COLORS[f.type] as any }}
                    onChange={(e) => updateField(f.id, { type: e.target.value as FieldType })}
                  >
                    {FIELD_TYPES.map((ft) => (
                      <option key={ft} value={ft}>
                        {ft}
                      </option>
                    ))}
                  </select>
                  <input className="field-default-input" placeholder="default" value={f.default} onChange={(e) => updateField(f.id, { default: e.target.value })} />
                  <button className={`field-req ${f.required ? 'on' : ''}`} type="button" onClick={() => toggleReq(f.id)}>
                    REQ{f.required ? '✓' : ''}
                  </button>
                  <button className="field-rm" type="button" onClick={() => removeField(f.id)}>
                    ✕
                  </button>
                </div>
              ))}
              <div className="add-field-row">
                <button className="add-field-btn" type="button" onClick={() => addField('string')} disabled={!active}>
                  + string
                </button>
                <button className="add-field-btn" type="button" onClick={() => addField('number')} disabled={!active}>
                  + number
                </button>
                <button className="add-field-btn" type="button" onClick={() => addField('boolean')} disabled={!active}>
                  + bool
                </button>
                <button className="add-field-btn" type="button" onClick={() => addField('enum')} disabled={!active}>
                  + enum
                </button>
                <button className="add-field-btn" type="button" onClick={() => addField('ref')} disabled={!active}>
                  + ref
                </button>
                <button className="add-field-btn" type="button" onClick={() => addField('template')} disabled={!active}>
                  + template
                </button>
              </div>

              <div className="field-section-head" style={{ marginTop: 14 }}>
                Embedded Templates <span style={{ color: 'var(--dim)' }}>{active?.embeds.length || 0}</span>
              </div>
              {(active?.embeds || []).map((em) => {
                const et = templates.find((x) => x.id === em.template_id);
                return (
                  <div className="embed-row" key={em.template_id}>
                    <span className="embed-label">⊕ {et?.name || em.template_id}</span>
                    <span className="embed-as">as</span>
                    <input className="embed-key" value={em.key} onChange={(e) => updateEmbed(em.template_id, { key: e.target.value })} />
                    <span className="embed-as">[{em.cardinality}]</span>
                    <button className="embed-rm" type="button" onClick={() => removeEmbed(em.template_id)}>
                      ✕
                    </button>
                  </div>
                );
              })}

              {active?.patches?.length ? (
                <>
                  <div className="field-section-head" style={{ marginTop: 14 }}>
                    Patches <span style={{ color: 'var(--dim)' }}>{active.patches.length}</span>
                  </div>
                  {active.patches.map((p, i) => {
                    const target = templates.find((t) => t.id === p.target_id);
                    return (
                      <div key={`${p.sha256 || i}`} style={{ padding: '6px 8px', border: '1px solid var(--wire)', background: 'var(--void3)', marginBottom: 4 }}>
                        <div style={{ fontSize: 9, color: 'var(--ember)' }}>
                          ⊘ {target?.name || p.target_id}.{p.key} = "{p.value}"
                        </div>
                        <div style={{ fontSize: 8, color: 'var(--dim)', marginTop: 3 }}>{p.reason || '—'}</div>
                      </div>
                    );
                  })}
                </>
              ) : null}
            </div>

            <div className="compile-bar">
              <button className="compile-btn" type="button" onClick={compile} disabled={!active}>
                ▶ COMPILE
              </button>
              <div className={`compile-status ${compileStatus.kind === 'ok' ? 'ok' : compileStatus.kind === 'err' ? 'err' : ''}`}>{compileStatus.text}</div>
              <button className="hbtn" type="button" onClick={saveTemplate} style={{ fontSize: 9 }}>
                SAVE
              </button>
              <button className="hbtn" type="button" onClick={forkTemplate} style={{ fontSize: 9 }}>
                FORK
              </button>
            </div>
          </div>

          <div className="preview-col">
            <div className="preview-tabs">
              <button className={`ptab ${previewTab === 'schema' ? 'active' : ''}`} type="button" onClick={() => switchPreview('schema')}>
                SCHEMA
              </button>
              <button className={`ptab ${previewTab === 'instance' ? 'active' : ''}`} type="button" onClick={() => switchPreview('instance')}>
                FILL
              </button>
              <button className={`ptab ${previewTab === 'lineage' ? 'active' : ''}`} type="button" onClick={() => switchPreview('lineage')}>
                LINEAGE
              </button>
              <button className={`ptab ${previewTab === 'resolved' ? 'active' : ''}`} type="button" onClick={() => switchPreview('resolved')}>
                RESOLVED
              </button>
            </div>
            <div className={`schema-preview ${previewTab === 'schema' ? 'active' : ''}`}>{active ? renderSchema() : <EmptyPreview />}</div>
            <div className={`instance-form ${previewTab === 'instance' ? 'active' : ''}`}>{active ? renderInstance() : <EmptyPreview />}</div>
            <div className={`lineage-view ${previewTab === 'lineage' ? 'active' : ''}`}>{active ? renderLineage() : <EmptyPreview />}</div>
            <div className={`schema-preview ${previewTab === 'resolved' ? 'active' : ''}`}>{active ? renderResolved() : <EmptyPreview />}</div>
          </div>

          <div className="stream">
            <div className="col-head">
              NDJSON Stream <span className="col-head-count">{events.length} events</span>
            </div>
            <div className="stream-filter">
              <span style={{ fontSize: 7, color: 'var(--dim)', letterSpacing: '.1em', alignSelf: 'center' }}>FILTER:</span>
              {(['all', 'define', 'compose', 'inherit', 'embed', 'field', 'instance', 'compile', 'patch'] as StreamFilter[]).map((f) => (
                <button key={f} className={`sfilter-btn ${streamFilter.has(f) ? 'on' : ''}`} type="button" onClick={() => setFilter(f)}>
                  {f === 'all' ? 'ALL' : f.slice(0, 4).toUpperCase()}
                </button>
              ))}
            </div>
            <div className="stream-log">
              {visibleEvents.length === 0 ? (
                <div style={{ color: 'var(--dim)', fontStyle: 'italic', padding: 10, fontSize: 9, textAlign: 'center' }}>Events emit here as you build templates.</div>
              ) : (
                visibleEvents.map((e) => (
                  <div key={e.seq} className={`nd ev-${e.evtype} nd-flash`} dangerouslySetInnerHTML={{ __html: colorJSON(e.json) }} />
                ))
              )}
            </div>
          </div>
        </div>

        <footer>
          <div>
            templates <span>{templates.length}</span>
          </div>
          <div>
            fields <span>{totalFields}</span>
          </div>
          <div>
            events <span>{events.length}</span>
          </div>
          <div>
            seq <span>{seq}</span>
          </div>
          <div>
            editing <span>{active?.name || '—'}</span>
          </div>
          <div className="ft-status">schema_version 1 · kind template.meta · lane metacodex</div>
        </footer>
      </div>

      <Modal open={inheritOpen} title="INHERIT FROM TEMPLATE" onClose={() => setInheritOpen(false)}>
        <div className="mform-field">
          <label className="mform-label">Select parent template(s)</label>
          <div className="tmpl-picker">
            {templates
              .filter((t) => t.id !== activeId)
              .map((t) => {
                const selected = inheritPick.has(t.id);
                return (
                  <div
                    key={t.id}
                    className={`tp-item ${selected ? 'selected' : ''}`}
                    onClick={() =>
                      setInheritPick((prev) => {
                        const next = new Set(prev);
                        if (next.has(t.id)) next.delete(t.id);
                        else next.add(t.id);
                        return next;
                      })
                    }
                  >
                    <div>
                      <div className="tp-name">{t.name}</div>
                      <div className="tp-kind">
                        {t.kind} · {t.fields.length}f
                      </div>
                    </div>
                    <span style={{ color: 'var(--amber)', fontSize: 9 }}>{selected ? '✓' : ''}</span>
                  </div>
                );
              })}
          </div>
        </div>
        <div className="mform-field">
          <label className="mform-label">Override mode</label>
          <select className="mform-select" value={inheritMode} onChange={(e) => setInheritMode(e.target.value as any)}>
            <option value="extend">extend — add fields, keep parent</option>
            <option value="override">override — replace conflicting fields</option>
            <option value="mixin">mixin — merge without hierarchy</option>
          </select>
        </div>
        <button className="mform-submit" type="button" onClick={applyInherit}>
          APPLY INHERITANCE
        </button>
      </Modal>

      <Modal open={embedOpen} title="EMBED TEMPLATE" onClose={() => setEmbedOpen(false)}>
        <div className="mform-field">
          <label className="mform-label">Template to embed</label>
          <div className="tmpl-picker">
            {templates
              .filter((t) => t.id !== activeId)
              .map((t) => {
                const selected = embedPick === t.id;
                return (
                  <div
                    key={t.id}
                    className={`tp-item ${selected ? 'selected' : ''}`}
                    onClick={() => {
                      setEmbedPick(t.id);
                      setEmbedKey(t.name.split('.').pop() || '');
                    }}
                  >
                    <div>
                      <div className="tp-name">{t.name}</div>
                      <div className="tp-kind">
                        {t.kind} · {t.fields.length}f
                      </div>
                    </div>
                  </div>
                );
              })}
          </div>
        </div>
        <div className="mform-field">
          <label className="mform-label">As field key</label>
          <input className="mform-input" value={embedKey} onChange={(e) => setEmbedKey(e.target.value)} placeholder="e.g. metadata, payload, author" />
        </div>
        <div className="mform-field">
          <label className="mform-label">Cardinality</label>
          <select className="mform-select" value={embedCard} onChange={(e) => setEmbedCard(e.target.value as any)}>
            <option value="single">single object</option>
            <option value="array">array</option>
            <option value="optional">optional</option>
          </select>
        </div>
        <button className="mform-submit" type="button" onClick={applyEmbed} disabled={!embedPick}>
          EMBED TEMPLATE
        </button>
      </Modal>

      <Modal open={patchOpen} title="PATCH TEMPLATE" onClose={() => setPatchOpen(false)}>
        <div className="mform-field">
          <label className="mform-label">Target template to patch</label>
          <div className="tmpl-picker">
            {templates
              .filter((t) => t.id !== activeId)
              .map((t) => {
                const selected = patchPick === t.id;
                return (
                  <div key={t.id} className={`tp-item ${selected ? 'selected' : ''}`} onClick={() => setPatchPick(t.id)}>
                    <div>
                      <div className="tp-name">{t.name}</div>
                      <div className="tp-kind">{t.kind}</div>
                    </div>
                  </div>
                );
              })}
          </div>
        </div>
        <div className="mform-field">
          <label className="mform-label">Patch key (field to override)</label>
          <input className="mform-input" value={patchKey} onChange={(e) => setPatchKey(e.target.value)} placeholder="field_name" />
        </div>
        <div className="mform-field">
          <label className="mform-label">New value / constraint</label>
          <input className="mform-input" value={patchValue} onChange={(e) => setPatchValue(e.target.value)} placeholder="new_value or constraint" />
        </div>
        <div className="mform-field">
          <label className="mform-label">Patch reason</label>
          <input className="mform-input" value={patchReason} onChange={(e) => setPatchReason(e.target.value)} placeholder="why this patch exists" />
        </div>
        <button className="mform-submit" type="button" onClick={applyPatch} disabled={!patchPick || !patchKey.trim()}>
          APPLY PATCH
        </button>
      </Modal>
    </div>
  );
}

function EmptyPreview() {
  return (
    <div style={{ color: 'var(--dim)', fontStyle: 'italic', textAlign: 'center', padding: 20, fontFamily: 'Fraunces, serif', fontSize: 13 }}>
      Define or select a template to see its schema.
    </div>
  );
}

function LibraryGroup(props: {
  label: string;
  badge: string;
  items: TemplateDef[];
  activeId: string;
  defaultOpen: boolean;
  onSelect: (id: string) => void;
}) {
  const [open, setOpen] = React.useState(props.defaultOpen);
  React.useEffect(() => {
    if (props.items.some((t) => t.id === props.activeId)) setOpen(true);
  }, [props.activeId, props.items]);
  return (
    <div className="tmpl-group">
      <div className={`tg-head ${open ? 'open' : ''}`} onClick={() => setOpen((p) => !p)}>
        <span>{props.label}</span>
        <span style={{ color: 'var(--dim)', fontSize: 8 }}>{props.items.length}</span>
      </div>
      <div className={`tg-items ${open ? 'open' : ''}`}>
        {props.items.map((t) => {
          const fieldC = t.fields.length + (t.embeds?.length || 0) + (t.inherits?.length || 0);
          return (
            <div
              key={t.id}
              className={`tmpl-item ${t.id === props.activeId ? 'active' : ''} ${t.inherits?.length ? 'derived' : ''}`}
              onClick={() => props.onSelect(t.id)}
            >
              <div className="ti-name">
                {t.name}
                <span className={`ti-badge ${props.badge}`}>{t.kind.split('.').pop()}</span>
              </div>
              <div className="ti-kind">
                {fieldC} fields · {t.compiled ? '✓ compiled' : '○ draft'}
              </div>
            </div>
          );
        })}
      </div>
    </div>
  );
}

function Modal(props: { open: boolean; title: string; onClose: () => void; children: React.ReactNode }) {
  if (!props.open) return null;
  return (
    <div
      className="modal-bg open"
      onMouseDown={(e) => {
        if (e.target === e.currentTarget) props.onClose();
      }}
    >
      <div className="modal" role="dialog" aria-modal="true">
        <div className="modal-hd">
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

