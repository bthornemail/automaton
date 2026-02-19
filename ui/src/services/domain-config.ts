export type DomainRole =
  | 'PROBE_CONSUMER'
  | 'PRIVATE_KEY_PROVIDER'
  | 'EXTENDED_KEY_PROVIDER'
  | 'PUBLIC_KEY_SIGNER'
  | 'DOCS'
  | 'COMMERCE'
  | 'DEV'
  | string;

export type TabId =
  | 'overview'
  | 'analysis'
  | 'ai-portal'
  | 'bundle'
  | 'avatar'
  | 'mesh'
  | 'world'
  | 'metacodex'
  | 'config';

export type AutomatonFeatures = {
  show_receipts?: boolean;
  enable_key_ops?: boolean;
  enable_model_lane?: boolean;
  [k: string]: unknown;
};

export type AutomatonDomainConfig = {
  schema_version: 1;
  domain_role?: DomainRole;
  default_tab?: TabId;
  bundle_base?: string;
  features?: AutomatonFeatures;
  api?: {
    base_url?: string;
    [k: string]: unknown;
  };
  [k: string]: unknown;
};

export function tabFromPathname(pathname: string): TabId | null {
  const p = String(pathname || '').trim().toLowerCase();
  if (p === '/' || p === '') return null;
  const head = p.split('?')[0].split('#')[0].split('/').filter(Boolean)[0] || '';
  const map: Record<string, TabId> = {
    portal: 'bundle',
    bundle: 'bundle',
    world: 'world',
    mesh: 'mesh',
    avatar: 'avatar',
    codex: 'metacodex',
    metacodex: 'metacodex',
    config: 'config',
    ai: 'ai-portal',
  };
  return map[head] || null;
}

export function tabFromQuery(locationHref: string): TabId | null {
  try {
    const u = new URL(locationHref);
    const t = (u.searchParams.get('tab') || '').trim();
    if (!t) return null;
    const allowed: TabId[] = [
      'overview',
      'analysis',
      'ai-portal',
      'bundle',
      'avatar',
      'mesh',
      'world',
      'metacodex',
      'config',
    ];
    return (allowed.includes(t as TabId) ? (t as TabId) : null) as TabId | null;
  } catch {
    return null;
  }
}

export async function loadDomainConfig(): Promise<AutomatonDomainConfig | null> {
  try {
    const res = await fetch('/.well-known/automaton.config.json', { credentials: 'same-origin', cache: 'no-store' });
    if (!res.ok) return null;
    const json = (await res.json()) as any;
    if (!json || typeof json !== 'object') return null;
    if (json.schema_version !== 1) return null;
    return json as AutomatonDomainConfig;
  } catch {
    return null;
  }
}

