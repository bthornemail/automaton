export type PaletteId = keyof typeof PALETTES;

export const PALETTES = {
  gold: { fill: '#d4a843', stroke: '#f0c860', dim: '#7a5a20' },
  ember: { fill: '#c03828', stroke: '#e05040', dim: '#601810' },
  cyan: { fill: '#30c8c0', stroke: '#60e8e0', dim: '#108880' },
  violet: { fill: '#8040c0', stroke: '#b060f0', dim: '#401880' },
  sage: { fill: '#40a060', stroke: '#60c880', dim: '#206030' },
  silver: { fill: '#a0b0c0', stroke: '#d0e0f0', dim: '#506070' },
  rose: { fill: '#c04080', stroke: '#e060a0', dim: '#601040' },
  bone: { fill: '#e8d8b8', stroke: '#f8f0e0', dim: '#a09060' },
} as const;

export type PartCategory =
  | 'background'
  | 'aura'
  | 'head'
  | 'body'
  | 'eyes'
  | 'mouth'
  | 'markings'
  | 'accessories';

export type PartDef = {
  id: string;
  category: PartCategory;
  name: string;
  tags: string[];
  zIndex: number;
  svgFn: (pal: { fill: string; stroke: string; dim: string }, seed: string) => string;
};

function fnv1a32(str: string) {
  let h = 0x811c9dc5;
  for (let i = 0; i < str.length; i++) {
    h ^= str.charCodeAt(i);
    h = Math.imul(h, 0x01000193) >>> 0;
  }
  return h >>> 0;
}

function rand01(seed: string, salt: string) {
  const h = fnv1a32(`${seed}::${salt}`);
  return (h % 1_000_000) / 1_000_000;
}

function P(
  id: string,
  category: PartCategory,
  name: string,
  tags: string[],
  svgFn: (pal: { fill: string; stroke: string; dim: string }, seed: string) => string,
  zIndex: number,
): PartDef {
  return { id, category, name, tags, svgFn, zIndex };
}

export const CATEGORIES: { id: 'all' | PartCategory; label: string }[] = [
  { id: 'all', label: 'ALL' },
  { id: 'background', label: 'BG' },
  { id: 'aura', label: 'AURA' },
  { id: 'head', label: 'HEAD' },
  { id: 'body', label: 'BODY' },
  { id: 'eyes', label: 'EYES' },
  { id: 'mouth', label: 'MOUTH' },
  { id: 'markings', label: 'MARKS' },
  { id: 'accessories', label: 'ACC' },
];

export const ALL_PARTS: PartDef[] = [
  P('bg.void', 'background', 'Void', ['dark', 'empty'], () => `<rect x="0" y="0" width="200" height="200" fill="#030306"/>`, 0),
  P(
    'bg.garden',
    'background',
    'Garden',
    ['fano', 'seed'],
    (pal) => `
      <rect x="0" y="0" width="200" height="200" fill="#040808"/>
      <circle cx="100" cy="100" r="70" fill="none" stroke="${pal.fill}" stroke-width="0.3" stroke-opacity="0.15"/>
      <circle cx="100" cy="100" r="40" fill="none" stroke="${pal.fill}" stroke-width="0.3" stroke-opacity="0.1"/>
      <circle cx="100" cy="60" r="40" fill="none" stroke="${pal.fill}" stroke-width="0.3" stroke-opacity="0.08"/>
      <circle cx="134.6" cy="80" r="40" fill="none" stroke="${pal.fill}" stroke-width="0.3" stroke-opacity="0.08"/>
      <circle cx="134.6" cy="120" r="40" fill="none" stroke="${pal.fill}" stroke-width="0.3" stroke-opacity="0.08"/>
      <circle cx="100" cy="140" r="40" fill="none" stroke="${pal.fill}" stroke-width="0.3" stroke-opacity="0.08"/>
      <circle cx="65.4" cy="120" r="40" fill="none" stroke="${pal.fill}" stroke-width="0.3" stroke-opacity="0.08"/>
      <circle cx="65.4" cy="80" r="40" fill="none" stroke="${pal.fill}" stroke-width="0.3" stroke-opacity="0.08"/>`,
    0,
  ),
  P(
    'aura.particles',
    'aura',
    'Particles',
    ['scattered', 'floating'],
    (pal, seed) => {
      const positions: Array<[number, number]> = [
        [40, 40],
        [160, 38],
        [170, 110],
        [150, 165],
        [50, 168],
        [28, 108],
        [100, 18],
        [60, 75],
        [140, 75],
        [80, 158],
        [120, 158],
        [30, 68],
        [170, 68],
      ];
      return positions
        .map(([x, y], i) => {
          const r = 0.8 + rand01(seed, `r:${i}`) * 2.0;
          const op = 0.12 + rand01(seed, `o:${i}`) * 0.32;
          return `<circle cx="${x}" cy="${y}" r="${r.toFixed(1)}" fill="${pal.fill}" fill-opacity="${op.toFixed(2)}" filter="url(#glow)"/>`;
        })
        .join('');
    },
    1,
  ),
  P(
    'head.circle',
    'head',
    'Circle',
    ['round', 'classic'],
    (pal) => `
      <circle cx="100" cy="90" r="48" fill="${pal.dim}" stroke="${pal.stroke}" stroke-width="1.5"/>
      <circle cx="100" cy="90" r="46" fill="${pal.fill}" fill-opacity="0.08"/>`,
    5,
  ),
  P(
    'eyes.orbs',
    'eyes',
    'Orbs',
    ['classic', 'glowing'],
    (pal) => `
      <circle cx="84" cy="84" r="9" fill="${pal.dim}" stroke="${pal.stroke}" stroke-width="1" filter="url(#glow)"/>
      <circle cx="84" cy="84" r="5" fill="${pal.fill}" fill-opacity="0.9"/>
      <circle cx="116" cy="84" r="9" fill="${pal.dim}" stroke="${pal.stroke}" stroke-width="1" filter="url(#glow)"/>
      <circle cx="116" cy="84" r="5" fill="${pal.fill}" fill-opacity="0.9"/>`,
    20,
  ),
  P('mouth.line', 'mouth', 'Silent', ['minimal', 'closed'], (pal) => `<line x1="88" y1="110" x2="112" y2="110" stroke="${pal.stroke}" stroke-width="1.5" stroke-linecap="round"/>`, 25),
  P(
    'mark.third-eye',
    'markings',
    'Third Eye',
    ['mystical', 'centered'],
    (pal) => `
      <circle cx="100" cy="68" r="5" fill="${pal.fill}" filter="url(#glow-strong)"/>
      <circle cx="100" cy="68" r="2" fill="white" fill-opacity="0.6"/>`,
    30,
  ),
  P(
    'acc.antenna',
    'accessories',
    'Antenna',
    ['signal', 'tech'],
    (pal) => `
      <line x1="100" y1="42" x2="100" y2="18" stroke="${pal.fill}" stroke-width="1.5" stroke-linecap="round" filter="url(#glow)"/>
      <circle cx="100" cy="16" r="3" fill="${pal.fill}" filter="url(#glow-strong)"/>`,
    35,
  ),
];

export const PART_MAP: Record<string, PartDef> = Object.fromEntries(ALL_PARTS.map((p) => [p.id, p]));

export function sortPartsByZ(ids: string[]) {
  return ids
    .map((id) => PART_MAP[id])
    .filter((p): p is PartDef => Boolean(p))
    .sort((a, b) => a.zIndex - b.zIndex);
}

