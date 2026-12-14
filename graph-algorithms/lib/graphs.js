// Example graphs and random graph generators for the teaching tools.
// Coordinates are in the unit square; pages scale them to the drawing.
// Generated graphs are drawn without crossing edges, so they stay legible.

// Small seeded generator (mulberry32), so a graph can be shared by its seed.
export function rng(seed) {
  let a = seed >>> 0;
  return function () {
    a = (a + 0x6D2B79F5) >>> 0;
    let t = a;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

export function newSeed() {
  return Math.floor(Math.random() * 1e9);
}

const randInt = (r, lo, hi) => lo + Math.floor(r() * (hi - lo + 1));

// Do segments pq and rs cross at an interior point?
function cross(p, q, r, s) {
  const o = (a, b, c) => Math.sign((b.x - a.x) * (c.y - a.y) - (b.y - a.y) * (c.x - a.x));
  const shared = [p, q].some(a => a === r || a === s);
  if (shared) return false;
  return o(p, q, r) * o(p, q, s) < 0 && o(r, s, p) * o(r, s, q) < 0;
}

// Points spread over a box with a minimum separation.
function scatter(r, count, box, minDist, fixed = []) {
  const pts = fixed.slice();
  let tries = 0;
  while (pts.length < fixed.length + count && tries < 20000) {
    tries++;
    const p = { x: box.x0 + r() * (box.x1 - box.x0), y: box.y0 + r() * (box.y1 - box.y0) };
    const d = tries > 15000 ? minDist * 0.6 : minDist;
    if (pts.every(q => Math.hypot(p.x - q.x, p.y - q.y) >= d)) pts.push(p);
  }
  return pts;
}

// A connected plane graph on the points with (up to) m edges. Short edges
// are preferred, with some randomness; no two edges cross. Returns the
// list of vertex pairs.
function planeEdges(r, pts, m) {
  const n = pts.length;
  const pairs = [];
  for (let i = 0; i < n; i++)
    for (let j = i + 1; j < n; j++) {
      const len = Math.hypot(pts[i].x - pts[j].x, pts[i].y - pts[j].y);
      pairs.push({ u: i, v: j, key: len * (0.75 + 0.5 * r()) });
    }
  pairs.sort((a, b) => a.key - b.key);
  const chosen = [];
  const ok = p => chosen.every(e => !cross(pts[p.u], pts[p.v], pts[e.u], pts[e.v]));
  // First a spanning tree (Kruskal on the perturbed lengths, skipping crossings).
  const comp = [...Array(n).keys()];
  const find = x => (comp[x] === x ? x : (comp[x] = find(comp[x])));
  for (let pass = 0; pass < 2 && chosen.length < n - 1; pass++)
    for (const p of pairs) {
      const a = find(p.u), b = find(p.v);
      if (a !== b && ok(p)) { comp[a] = b; chosen.push(p); p.used = true; }
    }
  // Then more edges, shortest first.
  for (const p of pairs) {
    if (chosen.length >= m) break;
    if (!p.used && ok(p)) { chosen.push(p); p.used = true; }
  }
  return chosen.map(({ u, v }) => [u, v]);
}

export const LIMITS = {
  vertices: [4, 16],
  maxEdges: n => 3 * n - 6,     // a plane triangulation; fewer may fit
};

// Random connected weighted graph for the spanning-tree tool.
export function randomWeightedGraph({ seed, n, m, wmin, wmax }) {
  const r = rng(seed);
  const pts = scatter(r, n, { x0: 0.05, y0: 0.07, x1: 0.95, y1: 0.93 }, 0.75 / Math.sqrt(n));
  const pairs = planeEdges(r, pts, Math.max(n - 1, m));
  const edges = pairs.map(([u, v]) => ({ u, v, w: randInt(r, wmin, wmax) }));
  return { pts, edges };
}

// Random flow network: s at the left, t at the right, edges mostly
// directed left to right (a few the other way, so that cycles occur).
export function randomNetwork({ seed, n, m, cmin, cmax }) {
  const r = rng(seed);
  const s = { x: 0.03, y: 0.5 }, t = { x: 0.97, y: 0.5 };
  const inner = scatter(r, n - 2, { x0: 0.17, y0: 0.06, x1: 0.83, y1: 0.94 }, 0.7 / Math.sqrt(n), [s, t]).slice(2);
  inner.sort((a, b) => a.x - b.x);
  const pts = [s, ...inner, t];
  const pairs = planeEdges(r, pts, Math.max(n - 1, m));
  const last = pts.length - 1;
  const edges = pairs.map(([u, v]) => {
    let [a, b] = pts[u].x <= pts[v].x ? [u, v] : [v, u];
    const touchesEnd = a === 0 || b === 0 || a === last || b === last;
    if (!touchesEnd && r() < 0.15) [a, b] = [b, a];
    return { u: a, v: b, c: randInt(r, cmin, cmax) };
  });
  return { pts, edges, s: 0, t: last };
}

// ---------------------------------------------------------------------
// Fixed examples

// The two networks of the 2014 tool (vertex 1 is the source, the last
// vertex the sink), with their capacities and layout.
function fromMathematica(coords, list, flip = true) {
  const xs = coords.map(p => p[0]), ys = coords.map(p => p[1]);
  const x0 = Math.min(...xs), x1 = Math.max(...xs), y0 = Math.min(...ys), y1 = Math.max(...ys);
  const sx = 0.92 / (x1 - x0), sy = 0.8 / ((y1 - y0) || 1);
  const pts = coords.map(([x, y]) => ({ x: 0.04 + (x - x0) * sx, y: flip ? 0.1 + (y1 - y) * sy : 0.1 + (y - y0) * sy }));
  const edges = list.map(([u, v, c]) => ({ u: u - 1, v: v - 1, c }));
  return { pts, edges, s: 0, t: pts.length - 1 };
}

export const FLOW_EXAMPLES = [
  {
    name: 'Example 1',
    ...fromMathematica(
      [[-1, 0.5], [0, 1], [1, 1], [0, 0], [1, 0], [2, 0.5]],
      [[1, 4, 11], [1, 2, 10], [2, 3, 12], [2, 5, 4], [4, 3, 8], [4, 5, 2], [5, 6, 14], [3, 6, 11]]),
  },
  {
    name: 'Example 2',
    ...fromMathematica(
      [[-0.6354, 0.6025], [1.747, 1.016], [2.433, 0.7246], [1.224, 0.4282], [3.229, 0.1086],
       [2.183, 0.1377], [0.01535, 0.2016], [3.862, 0.6025]],
      [[1, 2, 4], [1, 4, 3], [1, 7, 1], [2, 3, 10], [2, 4, 7], [2, 6, 8], [3, 4, 9], [3, 5, 9],
       [3, 6, 4], [3, 8, 9], [4, 6, 2], [4, 7, 10], [5, 6, 2], [5, 8, 10], [6, 8, 4]]),
  },
];

// A fixed weighted graph for the spanning-tree tool: nine towns and the
// cost of laying cable between neighbours.
export const MST_EXAMPLES = [
  {
    name: 'Example',
    pts: [
      { x: 0.06, y: 0.5 }, { x: 0.26, y: 0.12 }, { x: 0.27, y: 0.86 }, { x: 0.45, y: 0.47 },
      { x: 0.55, y: 0.1 }, { x: 0.62, y: 0.82 }, { x: 0.76, y: 0.42 }, { x: 0.94, y: 0.15 },
      { x: 0.93, y: 0.78 },
    ],
    edges: [
      [0, 1, 4], [0, 2, 8], [1, 2, 11], [1, 3, 8], [1, 4, 7], [2, 3, 7], [2, 5, 1], [3, 4, 2],
      [3, 5, 6], [3, 6, 4], [4, 6, 9], [4, 7, 14], [5, 6, 2], [5, 8, 10], [6, 7, 10], [6, 8, 6],
      [7, 8, 3],
    ].map(([u, v, w]) => ({ u, v, w })),
  },
];
