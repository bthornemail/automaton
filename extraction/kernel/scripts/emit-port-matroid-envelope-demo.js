#!/usr/bin/env node
'use strict';

// Producer adapter: automaton.jsonl facts -> ULP seam envelopes (NDJSON).
// Intended consumer: `port-matroid-tool append-envelope <data-dir> <events.ndjson>`
//
// Notes:
// - This stays within JSON "safe integer" limits for `eid` so Aeson can decode as Int64.
// - All envelopes are schema-stable: exact key-set and `authority.kind == "direct"`.

const fs = require('fs');
const crypto = require('crypto');
const readline = require('readline');

function parseArgs(argv) {
  const out = {
    input: 'automaton.jsonl',
    limit: Infinity,
    namespace: 'ulp.trace.automaton.v0',
    writer: 'automaton',
    epoch: 1,
    gen: 1,
    ownerMask: 15,
    keys: [
      'type',
      'currentState',
      'dimensionalLevel',
      'x',
      'y',
      'width',
      'height',
      'color',
      'text',
      'selfReference',
    ],
    advancePerLine: 0,
  };

  for (let i = 2; i < argv.length; i++) {
    const a = argv[i];
    const next = () => {
      if (i + 1 >= argv.length) throw new Error(`missing value for ${a}`);
      return argv[++i];
    };
    if (a === '--input') out.input = next();
    else if (a === '--limit') out.limit = Number(next());
    else if (a === '--namespace') out.namespace = next();
    else if (a === '--writer') out.writer = next();
    else if (a === '--epoch') out.epoch = Number(next());
    else if (a === '--gen') out.gen = Number(next());
    else if (a === '--owner-mask') out.ownerMask = Number(next());
    else if (a === '--keys') out.keys = next().split(',').map((s) => s.trim()).filter(Boolean);
    else if (a === '--advance-per-line') out.advancePerLine = Number(next());
    else if (a === '--help') {
      process.stderr.write(
        [
          'usage: emit-port-matroid-envelope-demo.js [opts] > events.ndjson',
          'opts:',
          '  --input <path>              (default: automaton.jsonl)',
          '  --limit <n>                 (default: Infinity)',
          '  --namespace <ns>            (default: ulp.trace.automaton.v0)',
          '  --writer <writer>           (default: automaton)',
          '  --epoch <n>                 (default: 1)',
          '  --gen <n>                   (default: 1)',
          '  --owner-mask <n>            (default: 15)',
          '  --keys <k1,k2,...>          (default: common automaton fields)',
          '  --advance-per-line <delta>  (default: 0)',
        ].join('\n') + '\n'
      );
      process.exit(0);
    } else {
      throw new Error(`unknown arg: ${a}`);
    }
  }
  if (!Number.isFinite(out.limit) || out.limit <= 0) out.limit = Infinity;
  return out;
}

const MAX_SAFE = BigInt(Number.MAX_SAFE_INTEGER); // 2^53-1

function eidFromStringId(id) {
  const h = crypto.createHash('sha256').update(String(id), 'utf8').digest();
  // Use first 8 bytes as unsigned.
  let u = 0n;
  for (let i = 0; i < 8; i++) u = (u << 8n) | BigInt(h[i]);
  // Map into [1, MAX_SAFE] to stay JSON-number-safe.
  const eid = (u % (MAX_SAFE - 1n)) + 1n;
  return Number(eid);
}

function stableStringify(v) {
  if (v === null) return 'null';
  const t = typeof v;
  if (t === 'string') return JSON.stringify(v);
  if (t === 'number' || t === 'boolean') return JSON.stringify(v);
  if (Array.isArray(v)) return '[' + v.map(stableStringify).join(',') + ']';
  if (t === 'object') {
    const ks = Object.keys(v).sort();
    return '{' + ks.map((k) => JSON.stringify(k) + ':' + stableStringify(v[k])).join(',') + '}';
  }
  return JSON.stringify(String(v));
}

function componentValue(v) {
  // Keep human-authored text as-is; everything else becomes stable JSON text.
  if (typeof v === 'string') return v;
  return stableStringify(v);
}

function emitLine(obj) {
  process.stdout.write(JSON.stringify(obj) + '\n');
}

function producerFromNamespace(ns) {
  const parts = String(ns).split('.');
  if (parts.length < 4 || parts[0] !== 'ulp' || parts[1] !== 'trace') return null;
  return parts[2] || null;
}

async function main() {
  const cfg = parseArgs(process.argv);
  const seen = new Set();
  const keyList = [...cfg.keys].sort();
  const producer = producerFromNamespace(cfg.namespace);
  if (!producer) throw new Error(`invalid namespace (expected ulp.trace.<producer>.*.vN): ${cfg.namespace}`);
  const prefix = producer + '__';

  const rl = readline.createInterface({
    input: fs.createReadStream(cfg.input, { encoding: 'utf8' }),
    crlfDelay: Infinity,
  });

  let n = 0;
  for await (const line of rl) {
    if (!line) continue;
    let rec;
    try {
      rec = JSON.parse(line);
    } catch {
      continue;
    }
    if (!rec || typeof rec !== 'object') continue;
    if (!rec.id) continue;

    if (++n > cfg.limit) break;

    if (cfg.advancePerLine > 0) {
      emitLine({
        namespace: cfg.namespace,
        authority: { kind: 'direct', basis: [] },
        meta: { writer: cfg.writer, epoch: cfg.epoch, gen: cfg.gen },
        payload: { op: 'advance_tick', delta: cfg.advancePerLine },
      });
    }

    const eid = eidFromStringId(rec.id);
    if (!seen.has(rec.id)) {
      seen.add(rec.id);
      emitLine({
        namespace: cfg.namespace,
        authority: { kind: 'direct', basis: [] },
        meta: { writer: cfg.writer, epoch: cfg.epoch, gen: cfg.gen },
        payload: { op: 'create_entity', eid, etype: String(rec.type || 'node'), owner_mask: cfg.ownerMask },
      });

      // Always preserve the original string id.
      emitLine({
        namespace: cfg.namespace,
        authority: { kind: 'direct', basis: [] },
        meta: { writer: cfg.writer, epoch: cfg.epoch, gen: cfg.gen },
        payload: { op: 'set_component_string', eid, key: prefix + 'id', value: String(rec.id) },
      });
    }

    // Deterministic component event ordering.
    for (const k of keyList) {
      if (!(k in rec)) continue;
      const v = rec[k];
      if (v === null) {
        emitLine({
          namespace: cfg.namespace,
          authority: { kind: 'direct', basis: [] },
          meta: { writer: cfg.writer, epoch: cfg.epoch, gen: cfg.gen },
          payload: { op: 'remove_component', eid, key: prefix + k },
        });
      } else {
        emitLine({
          namespace: cfg.namespace,
          authority: { kind: 'direct', basis: [] },
          meta: { writer: cfg.writer, epoch: cfg.epoch, gen: cfg.gen },
          payload: { op: 'set_component_string', eid, key: prefix + k, value: componentValue(v) },
        });
      }
    }
  }
}

main().catch((e) => {
  process.stderr.write(String(e && e.stack ? e.stack : e) + '\n');
  process.exit(1);
});
