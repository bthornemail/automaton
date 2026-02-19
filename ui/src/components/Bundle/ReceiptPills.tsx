import type { BundleVerify, LaneVerify } from '@/types/bundle';
import { bundleUrl } from '@/services/bundle-loader';
import type { AutomatonFeatures } from '@/services/domain-config';

function laneLabel(id: string) {
  if (id === 'waveform_render') return 'waveform';
  return id;
}

function dotClass(kind: 'pass' | 'warn' | 'miss') {
  if (kind === 'pass') return 'bg-green-400';
  if (kind === 'warn') return 'bg-yellow-400';
  return 'bg-red-400';
}

function classifyLane(lane: LaneVerify | undefined, required: boolean): { kind: 'pass' | 'warn' | 'miss'; text: string } {
  const attached = !!lane?.attached;
  const verified = !!lane?.verified;
  const pass = !!lane?.pass;
  if (!attached) return { kind: required ? 'miss' : 'miss', text: required ? 'missing' : 'not attached' };
  if (verified && pass) return { kind: 'pass', text: 'verified' };
  if (required) return { kind: 'miss', text: 'failed' };
  return { kind: 'warn', text: 'warn' };
}

type PillItem = {
  id: 'narrative' | 'dashboard' | 'waveform_render' | 'graph' | 'scene' | 'mesh' | 'model';
  lane?: LaneVerify;
  required: boolean;
  open: Array<{ label: string; path: string }>;
};

function openLinks(base: string, links: Array<{ label: string; path: string }>) {
  const b = base || './';
  return (
    <div className="flex items-center gap-1">
      {links.map((l) => (
        <a
          key={l.label}
          className="text-[10px] text-indigo-200 hover:text-indigo-100 underline underline-offset-2"
          href={bundleUrl(b, l.path)}
          target="_blank"
          rel="noreferrer"
          title={l.path}
        >
          {l.label}
        </a>
      ))}
    </div>
  );
}

export default function ReceiptPills({
  bundle,
  base,
  features,
}: {
  bundle: BundleVerify | null;
  base?: string;
  features?: AutomatonFeatures | null;
}) {
  const policy = bundle?.policy ?? {};
  const lanes = bundle?.lanes ?? {};
  const showReceipts = features?.show_receipts !== false;
  const enableModel = features?.enable_model_lane !== false;

  const items: PillItem[] = [
    {
      id: 'narrative',
      lane: lanes.narrative,
      required: !!policy.require_narrative,
      open: [
        { label: 'timeline', path: 'narrative.timeline.ndjson' },
        { label: 'scene', path: 'narrative.scene.patch.json' },
        { label: 'verify', path: 'narrative.verify.json' },
      ],
    },
    {
      id: 'dashboard',
      lane: lanes.dashboard,
      required: !!policy.require_dashboard,
      open: [
        { label: 'svg', path: 'world.dashboard.svg' },
        { label: 'verify', path: 'world.dashboard.verify.json' },
      ],
    },
    {
      id: 'graph',
      lane: lanes.graph,
      required: !!policy.require_graph,
      open: [
        { label: 'json', path: 'world.graph.json' },
        { label: 'verify', path: 'world.graph.verify.json' },
      ],
    },
    {
      id: 'scene',
      lane: lanes.scene,
      required: !!policy.require_scene,
      open: [
        { label: 'json', path: 'world.scene.patch.json' },
        { label: 'verify', path: 'world.scene.patch.verify.json' },
      ],
    },
    {
      id: 'mesh',
      lane: lanes.mesh,
      required: !!policy.require_mesh,
      open: [
        { label: 'ir', path: 'world.mesh.ir.json' },
        { label: 'verify', path: 'world.mesh.ir.verify.json' },
      ],
    },
    {
      id: 'model',
      lane: lanes.model,
      required: !!policy.require_model,
      open: [
        { label: 'glb', path: 'world.model.glb' },
        { label: 'verify', path: 'world.model.glb.verify.json' },
      ],
    },
    {
      id: 'waveform_render',
      lane: lanes.waveform_render,
      required: !!policy.require_waveform_render,
      open: [
        { label: 'svg', path: 'waveform.render.svg' },
        { label: 'verify', path: 'waveform.render.verify.json' },
      ],
    },
  ];

  const filtered = items.filter((it) => {
    if (!enableModel && it.id === 'model') return false;
    return true;
  });

  const hasPolicyRequirements = filtered.some((it) => it.required);
  const requiredOk = filtered
    .filter((it) => it.required)
    .every((it) => classifyLane(it.lane, true).kind === 'pass');
  const healthy = bundle ? (hasPolicyRequirements ? requiredOk : !!bundle.pass) : false;

  if (!showReceipts) return null;

  return (
    <div className="flex flex-wrap gap-2 items-center">
      <div className="text-xs text-gray-400">bundle:</div>
      <div className="text-xs font-semibold text-gray-100">{bundle ? (healthy ? 'PASS' : 'FAIL') : 'NO BUNDLE'}</div>
      <div className="text-xs text-gray-500">|</div>
      {filtered.map((it) => {
        const st = classifyLane(it.lane, it.required);
        return (
          <div
            key={it.id}
            className="flex items-center gap-2 px-2 py-1 rounded-md border border-gray-700 bg-gray-800/60"
            title={[...(it.lane?.failures || []), ...(it.lane?.issues || [])].filter(Boolean).join('\n')}
          >
            <div className={`w-2 h-2 rounded-full ${dotClass(st.kind)}`} />
            <div className="text-[11px] uppercase tracking-wider text-gray-300">{laneLabel(it.id)}</div>
            <div className="text-[11px] text-gray-400">{st.text}</div>
            <div className="text-[10px] text-gray-500">{it.required ? 'req' : 'opt'}</div>
            {base ? <div className="pl-2 border-l border-gray-700">{openLinks(base, it.open)}</div> : null}
          </div>
        );
      })}
    </div>
  );
}
