const TWO_PI = Math.PI * 2;

export type ShapeDef = {
  name: string;
  cat: string;
  verts: number | null;
  faces: number | null;
  color: string;
  desc: string;
  svg: (cx: number, cy: number, r: number, col: string) => string;
};

function polygon(cx: number, cy: number, r: number, n: number, rot = 0) {
  const pts: Array<[number, number]> = [];
  for (let i = 0; i < n; i++) {
    const a = rot + (i / n) * TWO_PI - Math.PI / 2;
    pts.push([cx + Math.cos(a) * r, cy + Math.sin(a) * r]);
  }
  return pts;
}

function pts2str(pts: Array<[number, number]>) {
  return pts.map(([x, y]) => `${x.toFixed(2)},${y.toFixed(2)}`).join(' ');
}

function polyPath(cx: number, cy: number, r: number, n: number, rot = 0) {
  return pts2str(polygon(cx, cy, r, n, rot));
}

export const SHAPES: Record<string, ShapeDef> = {
  'platonic.tetrahedron': {
    name: 'Tetrahedron',
    cat: 'platonic',
    verts: 4,
    faces: 4,
    color: '#3a7bd5',
    desc: 'V4 F4 E6',
    svg: (cx, cy, r, col) => `
      <polygon points="${polyPath(cx, cy, r, 3)}" fill="${col}22" stroke="${col}" stroke-width="1.5"/>
      <line x1="${cx}" y1="${cy - r}" x2="${cx}" y2="${cy + r * 0.33}" stroke="${col}" stroke-width="0.7" stroke-opacity="0.4"/>
      <line x1="${(cx - r * 0.866).toFixed(2)}" y1="${(cy + r * 0.5).toFixed(2)}" x2="${cx}" y2="${(cy + r * 0.33).toFixed(2)}" stroke="${col}" stroke-width="0.7" stroke-opacity="0.4"/>
      <line x1="${(cx + r * 0.866).toFixed(2)}" y1="${(cy + r * 0.5).toFixed(2)}" x2="${cx}" y2="${(cy + r * 0.33).toFixed(2)}" stroke="${col}" stroke-width="0.7" stroke-opacity="0.4"/>
    `,
  },
  'platonic.cube': {
    name: 'Cube',
    cat: 'platonic',
    verts: 8,
    faces: 6,
    color: '#5a9bf5',
    desc: 'V8 F6 E12',
    svg: (cx, cy, r, col) => {
      const s = r * 0.65;
      const ox = s * 0.4;
      const oy = s * 0.35;
      return `
        <rect x="${(cx - s).toFixed(2)}" y="${(cy - s).toFixed(2)}" width="${(s * 2).toFixed(2)}" height="${(s * 2).toFixed(2)}" fill="${col}22" stroke="${col}" stroke-width="1.5"/>
        <polygon points="${(cx - s).toFixed(2)},${(cy - s).toFixed(2)} ${(cx - s + ox).toFixed(2)},${(cy - s - oy).toFixed(2)} ${(cx + s + ox).toFixed(2)},${(cy - s - oy).toFixed(2)} ${(cx + s).toFixed(2)},${(cy - s).toFixed(2)}" fill="${col}11" stroke="${col}" stroke-width="1" stroke-opacity="0.7"/>
        <polygon points="${(cx + s).toFixed(2)},${(cy - s).toFixed(2)} ${(cx + s + ox).toFixed(2)},${(cy - s - oy).toFixed(2)} ${(cx + s + ox).toFixed(2)},${(cy + s - oy).toFixed(2)} ${(cx + s).toFixed(2)},${(cy + s).toFixed(2)}" fill="${col}11" stroke="${col}" stroke-width="1" stroke-opacity="0.7"/>
        <line x1="${(cx + s).toFixed(2)}" y1="${(cy + s).toFixed(2)}" x2="${(cx + s + ox).toFixed(2)}" y2="${(cy + s - oy).toFixed(2)}" stroke="${col}" stroke-width="1" stroke-opacity="0.5"/>
      `;
    },
  },
  'platonic.octahedron': {
    name: 'Octahedron',
    cat: 'platonic',
    verts: 6,
    faces: 8,
    color: '#20d0c8',
    desc: 'V6 F8 E12',
    svg: (cx, cy, r, col) => `
      <polygon points="${cx},${(cy - r).toFixed(2)} ${(cx + r).toFixed(2)},${cy} ${cx},${(cy + r).toFixed(2)} ${(cx - r).toFixed(2)},${cy}" fill="${col}22" stroke="${col}" stroke-width="1.5"/>
      <line x1="${(cx - r).toFixed(2)}" y1="${cy}" x2="${(cx + r).toFixed(2)}" y2="${cy}" stroke="${col}" stroke-width="0.7" stroke-opacity="0.4"/>
      <line x1="${cx}" y1="${(cy - r).toFixed(2)}" x2="${cx}" y2="${(cy + r).toFixed(2)}" stroke="${col}" stroke-width="0.7" stroke-opacity="0.4"/>
    `,
  },
  'topo.torus': {
    name: 'Torus',
    cat: 'topological',
    verts: null,
    faces: null,
    color: '#20d0c8',
    desc: 'genus-1 surface',
    svg: (cx, cy, r, col) => `
      <ellipse cx="${cx}" cy="${cy}" rx="${r}" ry="${(r * 0.42).toFixed(2)}" fill="none" stroke="${col}" stroke-width="1.5"/>
      <ellipse cx="${cx}" cy="${(cy + r * 0.1).toFixed(2)}" rx="${(r * 0.35).toFixed(2)}" ry="${(r * 0.18).toFixed(2)}" fill="${col}10" stroke="${col}" stroke-width="1" stroke-opacity="0.6"/>
      <ellipse cx="${cx}" cy="${cy}" rx="${(r * 0.58).toFixed(2)}" ry="${(r * 0.26).toFixed(2)}" fill="none" stroke="${col}" stroke-width="0.8" stroke-opacity="0.3" stroke-dasharray="4 3"/>
    `,
  },
  'graph.module': {
    name: 'Module',
    cat: 'graph',
    verts: null,
    faces: null,
    color: '#5a9bf5',
    desc: 'UML component',
    svg: (cx, cy, r, col) => {
      const s = r * 0.7;
      return `
        <rect x="${(cx - s).toFixed(2)}" y="${(cy - s).toFixed(2)}" width="${(s * 2).toFixed(2)}" height="${(s * 2).toFixed(2)}" rx="3" fill="${col}18" stroke="${col}" stroke-width="1.5"/>
        <rect x="${(cx - s - s * 0.3).toFixed(2)}" y="${(cy - s * 0.5).toFixed(2)}" width="${(s * 0.3).toFixed(2)}" height="${(s * 0.35).toFixed(2)}" rx="2" fill="${col}40" stroke="${col}" stroke-width="1"/>
        <rect x="${(cx - s - s * 0.3).toFixed(2)}" y="${(cy + s * 0.15).toFixed(2)}" width="${(s * 0.3).toFixed(2)}" height="${(s * 0.35).toFixed(2)}" rx="2" fill="${col}40" stroke="${col}" stroke-width="1"/>
      `;
    },
  },
};

export const CATS = [
  { id: 'all', label: 'ALL' },
  { id: 'platonic', label: 'PLATONIC' },
  { id: 'topological', label: 'TOPO.' },
  { id: 'graph', label: 'GRAPH' },
];

export const EDGE_TYPES: Record<
  string,
  { color: string; dash: string; marker: string; label: string }
> = {
  flow: { color: 'rgba(90,155,245,0.7)', dash: 'none', marker: 'arr-flow', label: 'flow' },
  dependency: { color: 'rgba(144,96,224,0.7)', dash: '6 3', marker: 'arr-dep', label: 'depends' },
  composition: { color: 'rgba(32,208,200,0.7)', dash: 'none', marker: 'arr-comp', label: 'composes' },
  inheritance: { color: 'rgba(232,184,64,0.7)', dash: 'none', marker: 'arr-inh', label: 'extends' },
  resonance: { color: 'rgba(48,200,112,0.7)', dash: '3 3', marker: 'arr-res', label: 'resonates' },
};

