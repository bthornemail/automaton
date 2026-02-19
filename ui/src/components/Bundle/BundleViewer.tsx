import React from 'react';
import type { BundleVerify, NarrativeScenePatch, NarrativeTimelineNode } from '@/types/bundle';
import ReceiptPills from './ReceiptPills';
import DashboardViewer from './DashboardViewer';
import NarrativeViewer from './NarrativeViewer';
import { useDomainConfig } from '@/contexts/DomainConfigContext';
import {
  getBundleBaseFromLocation,
  loadBundleVerify,
  loadNarrativeScenePatch,
  loadNarrativeTimeline,
  loadWorldDashboardSvgUrl,
  normalizeBundleBase,
} from '@/services/bundle-loader';

const LS_KEY = 'mvk:bundle.base';

function safeLocalGet(key: string) {
  try {
    return localStorage.getItem(key);
  } catch {
    return null;
  }
}

function safeLocalSet(key: string, value: string) {
  try {
    localStorage.setItem(key, value);
  } catch {
    // ignore
  }
}

export default function BundleViewer() {
  const domainCfg = useDomainConfig();
  const initialBase = React.useMemo(() => {
    const fromQuery = getBundleBaseFromLocation();
    const fromStore = normalizeBundleBase(safeLocalGet(LS_KEY));
    // Prefer explicit query param for "view this bundle now".
    if (fromQuery && fromQuery !== './') return fromQuery;
    return fromStore || './';
  }, []);

  const [base, setBase] = React.useState<string>(initialBase);
  const [baseTouched, setBaseTouched] = React.useState(false);
  const [loading, setLoading] = React.useState(false);
  const [error, setError] = React.useState<string | null>(null);

  const [bundleVerify, setBundleVerify] = React.useState<BundleVerify | null>(null);
  const [timeline, setTimeline] = React.useState<NarrativeTimelineNode[] | null>(null);
  const [scenePatch, setScenePatch] = React.useState<NarrativeScenePatch | null>(null);
  const [dashboardSvgUrl, setDashboardSvgUrl] = React.useState<string | null>(null);

  const load = React.useCallback(async (nextBase: string) => {
    const nb = normalizeBundleBase(nextBase);
    setLoading(true);
    setError(null);
    try {
      const [bv, tl, sp, dashUrl] = await Promise.all([
        loadBundleVerify(nb),
        loadNarrativeTimeline(nb),
        loadNarrativeScenePatch(nb),
        loadWorldDashboardSvgUrl(nb),
      ]);
      setBundleVerify(bv);
      setTimeline(tl);
      setScenePatch(sp);
      setDashboardSvgUrl(dashUrl);
    } catch (e: any) {
      setError(String(e?.message || e));
    } finally {
      setLoading(false);
    }
  }, []);

  React.useEffect(() => {
    void load(base);
  }, [base, load]);

  // Apply domain-pinned base if user hasn't explicitly chosen a base and there is no ?base= override.
  React.useEffect(() => {
    const fromQuery = getBundleBaseFromLocation();
    if (fromQuery && fromQuery !== './') return;
    if (baseTouched) return;
    const fromDomain = normalizeBundleBase(domainCfg?.bundle_base);
    if (!fromDomain || fromDomain === './') return;
    setBase(fromDomain);
  }, [baseTouched, domainCfg?.bundle_base]);

  return (
    <div className="space-y-6">
      <div className="flex flex-col gap-3">
        <div className="flex items-center justify-between gap-3 flex-wrap">
          <div className="text-lg font-semibold text-white">Bundle Loader (Spine-Compatible)</div>
          <ReceiptPills bundle={bundleVerify} base={base} features={domainCfg?.features ?? null} />
        </div>

        <div className="flex flex-col md:flex-row gap-3 items-start md:items-end">
          <div className="flex-1 w-full">
            <label className="block text-xs text-gray-400 mb-1">Bundle base URL (use `?base=` for shareable links)</label>
            <input
              className="w-full px-3 py-2 rounded-md bg-gray-950/30 border border-gray-700 text-gray-100 placeholder:text-gray-500"
              value={base}
              onChange={(e) => {
                setBaseTouched(true);
                setBase(e.target.value);
              }}
              placeholder="./ or /audit/results/.../latest/ or https://host/path/"
              spellCheck={false}
            />
          </div>
          <div className="flex gap-2">
            <button
              type="button"
              className="px-3 py-2 rounded-md bg-indigo-600 hover:bg-indigo-500 text-white text-sm disabled:opacity-50"
              onClick={() => {
                safeLocalSet(LS_KEY, base);
                void load(base);
              }}
              disabled={loading}
            >
              {loading ? 'Loading…' : 'Load'}
            </button>
            <button
              type="button"
              className="px-3 py-2 rounded-md bg-gray-800 hover:bg-gray-700 text-gray-200 text-sm"
              onClick={() => {
                const q = new URL(window.location.href);
                q.searchParams.set('base', normalizeBundleBase(base));
                window.history.replaceState({}, '', q.toString());
              }}
              title="Persist base into the URL (?base=) so you can share/bookmark"
            >
              Pin URL
            </button>
          </div>
        </div>

        <div className="text-xs text-gray-500">
          Files expected at base (minimum): `bundle.verify.json`, `world.dashboard.svg`, `narrative.timeline.ndjson`, `narrative.scene.patch.json`.
          Optional lanes: `world.graph.json`, `world.scene.patch.json`, `world.mesh.ir.json`, `world.model.glb`.
        </div>

        {error ? (
          <div className="rounded-md border border-red-600/40 bg-red-950/30 p-3 text-sm text-red-100">
            Load error: {error}
          </div>
        ) : null}
      </div>

      <div className="grid grid-cols-1 xl:grid-cols-2 gap-6">
        <div className="rounded-xl border border-gray-800 bg-gray-900/20 p-4">
          <DashboardViewer svgUrl={dashboardSvgUrl} />
        </div>
        <div className="rounded-xl border border-gray-800 bg-gray-900/20 p-4">
          <NarrativeViewer timeline={timeline} scenePatch={scenePatch} bundleRunId={bundleVerify?.run_id ?? null} />
        </div>
      </div>
    </div>
  );
}
