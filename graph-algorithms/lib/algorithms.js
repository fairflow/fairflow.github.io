// Graph algorithms for the teaching tools: maximum flow / minimum cut
// (Ford–Fulkerson with a choice of augmenting-path rule) and minimum
// spanning trees (Kruskal, Prim). Every function returns the full list of
// states, so a page can step backwards and forwards through the run.
//
// Vertices are 0 .. n-1. Edges are given as arrays of objects:
//   flow networks:  { u, v, c }   directed u -> v with capacity c
//   weighted graphs: { u, v, w }  undirected with weight w
// Edge identity is the index in the array.
//
// A port of the 2014 Mathematica code (Matthew Fairtlough with Janka
// Chlebíková, University of Portsmouth), rewritten for the browser.

// ---------------------------------------------------------------------
// Flows

// Residual arcs of a flow: one forward arc u->v for each edge with spare
// capacity, one backward arc v->u for each edge carrying flow.
export function residualArcs(edges, flow) {
  const arcs = [];
  edges.forEach((e, i) => {
    if (flow[i] < e.c) arcs.push({ from: e.u, to: e.v, edge: i, dir: 1, r: e.c - flow[i] });
    if (flow[i] > 0) arcs.push({ from: e.v, to: e.u, edge: i, dir: -1, r: flow[i] });
  });
  return arcs;
}

// Vertices reachable from s along residual arcs.
export function residualReach(n, edges, flow, s) {
  const arcs = residualArcs(edges, flow);
  const seen = new Array(n).fill(false);
  seen[s] = true;
  const stack = [s];
  while (stack.length) {
    const x = stack.pop();
    for (const a of arcs) if (a.from === x && !seen[a.to]) { seen[a.to] = true; stack.push(a.to); }
  }
  return seen;
}

// Shortest augmenting path (fewest arcs): breadth-first, arcs taken in
// edge order, forward before backward. This is the Edmonds–Karp rule.
function shortestPath(n, arcs, s, t) {
  const prev = new Array(n).fill(null);
  const seen = new Array(n).fill(false);
  seen[s] = true;
  const queue = [s];
  while (queue.length) {
    const x = queue.shift();
    for (const a of arcs) {
      if (a.from !== x || seen[a.to]) continue;
      seen[a.to] = true; prev[a.to] = a; queue.push(a.to);
    }
  }
  return seen[t] ? walkBack(prev, s, t) : null;
}

// Widest augmenting path: the path whose bottleneck is largest (ties go
// to the path with fewer arcs). This is the rule of the 2014 tool, which
// listed every simple s-t path in the residual network and took the one
// with the largest bottleneck; a Dijkstra-style search finds the same
// bottleneck value without listing the paths.
function widestPath(n, arcs, s, t) {
  const width = new Array(n).fill(0);
  const hops = new Array(n).fill(Infinity);
  const prev = new Array(n).fill(null);
  const done = new Array(n).fill(false);
  width[s] = Infinity; hops[s] = 0;
  for (;;) {
    let x = -1;
    for (let i = 0; i < n; i++) {
      if (done[i] || width[i] === 0) continue;
      if (x < 0 || width[i] > width[x] || (width[i] === width[x] && hops[i] < hops[x])) x = i;
    }
    if (x < 0) break;
    done[x] = true;
    if (x === t) break;
    for (const a of arcs) {
      if (a.from !== x || done[a.to]) continue;
      const w = Math.min(width[x], a.r), h = hops[x] + 1;
      if (w > width[a.to] || (w === width[a.to] && h < hops[a.to])) {
        width[a.to] = w; hops[a.to] = h; prev[a.to] = a;
      }
    }
  }
  return width[t] > 0 ? walkBack(prev, s, t) : null;
}

function walkBack(prev, s, t) {
  const path = [];
  for (let x = t; x !== s; x = prev[x].from) path.unshift(prev[x]);
  return path;
}

export const PATH_RULES = {
  widest: { name: 'Widest path (largest bottleneck)', find: widestPath },
  shortest: { name: 'Shortest path (Edmonds–Karp)', find: shortestPath },
};

// Run Ford–Fulkerson from the zero flow. Returns the list of states.
// State k is the flow after k augmentations, with the augmenting path
// that leads to state k+1 (null in the last state), the set of vertices
// reachable from s in the residual network, and the edges leaving that
// set. In the last state that set is the source side of a minimum cut.
export function maxFlowSteps(n, edges, s, t, rule = 'widest', limit = 1000) {
  const find = PATH_RULES[rule].find;
  let flow = edges.map(() => 0);
  const states = [];
  for (let k = 0; k <= limit; k++) {
    const arcs = residualArcs(edges, flow);
    const path = find(n, arcs, s, t);
    const bottleneck = path ? Math.min(...path.map(a => a.r)) : 0;
    const reach = residualReach(n, edges, flow, s);
    const cutEdges = [];
    edges.forEach((e, i) => { if (reach[e.u] && !reach[e.v]) cutEdges.push(i); });
    states.push({ flow: flow.slice(), value: flowValue(edges, flow, s), path, bottleneck, reach, cutEdges });
    if (!path) break;
    flow = flow.slice();
    for (const a of path) flow[a.edge] += a.dir * bottleneck;
  }
  return states;
}

export function flowValue(edges, flow, s) {
  let v = 0;
  edges.forEach((e, i) => { if (e.u === s) v += flow[i]; if (e.v === s) v -= flow[i]; });
  return v;
}

export function cutCapacity(edges, sourceSide) {
  let c = 0;
  edges.forEach(e => { if (sourceSide[e.u] && !sourceSide[e.v]) c += e.c; });
  return c;
}

// Checks used by the tests: capacity constraints and conservation.
export function isFeasibleFlow(n, edges, flow, s, t) {
  const net = new Array(n).fill(0);
  for (let i = 0; i < edges.length; i++) {
    if (flow[i] < 0 || flow[i] > edges[i].c) return false;
    net[edges[i].u] -= flow[i]; net[edges[i].v] += flow[i];
  }
  return net.every((x, v) => v === s || v === t || x === 0);
}

// ---------------------------------------------------------------------
// Spanning trees

// Edges in Kruskal's order: by weight, ties by position in the list.
export function kruskalOrder(edges) {
  return edges.map((e, i) => i).sort((a, b) => edges[a].w - edges[b].w || a - b);
}

// Kruskal. State 0 is before any edge is looked at; state k is after the
// k-th edge in order has been accepted or rejected. Each state carries the
// component of every vertex, so a page can colour the forest.
export function kruskalSteps(n, edges) {
  const order = kruskalOrder(edges);
  const comp = [...Array(n).keys()];
  const find = x => (comp[x] === x ? x : (comp[x] = find(comp[x])));
  const status = edges.map(() => 'waiting');
  const states = [snapshotK(-1, null, status, n, find, 0)];
  let total = 0, accepted = 0;
  for (const i of order) {
    if (accepted === n - 1) break;
    const a = find(edges[i].u), b = find(edges[i].v);
    let verdict;
    if (a === b) verdict = 'rejected';
    else { comp[Math.max(a, b)] = Math.min(a, b); verdict = 'accepted'; total += edges[i].w; accepted++; }
    status[i] = verdict;
    states.push(snapshotK(i, verdict, status, n, find, total));
  }
  return { order, states };
}

function snapshotK(edge, verdict, status, n, find, total) {
  return { edge, verdict, status: status.slice(), component: [...Array(n).keys()].map(find), total };
}

// Prim from a start vertex. State k has the tree after k edges, the
// candidate edges (one end in the tree, one out) and the lightest
// candidate, which is added to reach state k+1 (ties go to the edge
// earlier in the list). The last state has no candidates.
export function primSteps(n, edges, start = 0) {
  const inTree = new Array(n).fill(false);
  inTree[start] = true;
  const tree = [];
  const states = [];
  let total = 0;
  for (;;) {
    const candidates = [];
    edges.forEach((e, i) => { if (inTree[e.u] !== inTree[e.v]) candidates.push(i); });
    let best = null;
    for (const i of candidates) if (best === null || edges[i].w < edges[best].w) best = i;
    states.push({ tree: tree.slice(), inTree: inTree.slice(), candidates, best, total });
    if (best === null) break;
    tree.push(best); total += edges[best].w;
    inTree[edges[best].u] = true; inTree[edges[best].v] = true;
  }
  return states;
}
