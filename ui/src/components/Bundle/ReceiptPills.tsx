import type { BundleVerify, LaneVerify } from '@/types/bundle';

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

export default function ReceiptPills({ bundle }: { bundle: BundleVerify | null }) {
  const policy = bundle?.policy ?? {};
  const lanes = bundle?.lanes ?? {};

  const items: Array<{ id: 'narrative' | 'dashboard' | 'waveform_render'; lane?: LaneVerify; required: boolean }> = [
    { id: 'narrative', lane: lanes.narrative, required: !!policy.require_narrative },
    { id: 'dashboard', lane: lanes.dashboard, required: !!policy.require_dashboard },
    { id: 'waveform_render', lane: lanes.waveform_render, required: !!policy.require_waveform_render },
  ];

  return (
    <div className="flex flex-wrap gap-2 items-center">
      <div className="text-xs text-gray-400">bundle:</div>
      <div className="text-xs font-semibold text-gray-100">{bundle?.pass ? 'PASS' : 'UNKNOWN/FAIL'}</div>
      <div className="text-xs text-gray-500">|</div>
      {items.map((it) => {
        const st = classifyLane(it.lane, it.required);
        return (
          <div
            key={it.id}
            className="flex items-center gap-2 px-2 py-1 rounded-md border border-gray-700 bg-gray-800/60"
            title={it.lane?.issues?.join('\n') || ''}
          >
            <div className={`w-2 h-2 rounded-full ${dotClass(st.kind)}`} />
            <div className="text-[11px] uppercase tracking-wider text-gray-300">{laneLabel(it.id)}</div>
            <div className="text-[11px] text-gray-400">{st.text}</div>
            <div className="text-[10px] text-gray-500">{it.required ? 'req' : 'opt'}</div>
          </div>
        );
      })}
    </div>
  );
}

