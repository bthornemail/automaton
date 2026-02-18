import type { BundleVerify, NarrativeScenePatch, NarrativeTimelineNode } from '@/types/bundle';

export type BundleBase = string;

function isProbablyUrl(s: string): boolean {
  return /^https?:\/\//i.test(s) || s.startsWith('/') || s.startsWith('./') || s.startsWith('../');
}

export function normalizeBundleBase(input: string | null | undefined): BundleBase {
  const raw = String(input ?? '').trim();
  if (!raw) return './';
  if (!isProbablyUrl(raw)) return './';
  // Ensure trailing slash semantics.
  return raw.endsWith('/') ? raw : `${raw}/`;
}

export function getBundleBaseFromLocation(): BundleBase {
  try {
    const u = new URL(window.location.href);
    const base = u.searchParams.get('base');
    return normalizeBundleBase(base);
  } catch {
    return './';
  }
}

export function bundleUrl(base: BundleBase, rel: string): string {
  const clean = String(rel).replace(/^\/+/, '');
  // Support absolute http(s) rel too (rare).
  if (/^https?:\/\//i.test(clean)) return clean;
  // base may be absolute or relative; URL() handles both via location.href.
  return new URL(clean, new URL(base, window.location.href)).href;
}

async function fetchJson<T>(url: string): Promise<T> {
  const res = await fetch(url, { credentials: 'same-origin', cache: 'no-store' });
  if (!res.ok) throw new Error(`fetch_failed:${res.status}:${url}`);
  return (await res.json()) as T;
}

async function fetchText(url: string): Promise<string> {
  const res = await fetch(url, { credentials: 'same-origin', cache: 'no-store' });
  if (!res.ok) throw new Error(`fetch_failed:${res.status}:${url}`);
  return await res.text();
}

export async function exists(url: string): Promise<boolean> {
  try {
    const res = await fetch(url, { method: 'GET', credentials: 'same-origin', cache: 'no-store' });
    return res.ok;
  } catch {
    return false;
  }
}

export function parseNdjsonLines<T = any>(text: string): T[] {
  const lines = String(text || '')
    .split('\n')
    .map((s) => s.trim())
    .filter(Boolean);
  const out: T[] = [];
  for (let i = 0; i < lines.length; i++) {
    try {
      out.push(JSON.parse(lines[i]) as T);
    } catch (e: any) {
      throw new Error(`ndjson_parse_error:line=${i + 1}:${String(e?.message || e)}`);
    }
  }
  return out;
}

export async function loadBundleVerify(base: BundleBase): Promise<BundleVerify | null> {
  const url = bundleUrl(base, 'bundle.verify.json');
  if (!(await exists(url))) return null;
  return await fetchJson<BundleVerify>(url);
}

export async function loadNarrativeTimeline(base: BundleBase): Promise<NarrativeTimelineNode[] | null> {
  const url = bundleUrl(base, 'narrative.timeline.ndjson');
  if (!(await exists(url))) return null;
  const txt = await fetchText(url);
  const rows = parseNdjsonLines<NarrativeTimelineNode>(txt);
  return rows.filter((r) => r && (r.kind === 'narrative.node' || r.lane === 'narrative'));
}

export async function loadNarrativeScenePatch(base: BundleBase): Promise<NarrativeScenePatch | null> {
  const url = bundleUrl(base, 'narrative.scene.patch.json');
  if (!(await exists(url))) return null;
  return await fetchJson<NarrativeScenePatch>(url);
}

export async function loadWorldDashboardSvgUrl(base: BundleBase): Promise<string | null> {
  // Prefer the shareable postcard.
  const dash = bundleUrl(base, 'world.dashboard.svg');
  if (await exists(dash)) return dash;
  const floorplan = bundleUrl(base, 'world.floorplan.svg');
  if (await exists(floorplan)) return floorplan;
  return null;
}

