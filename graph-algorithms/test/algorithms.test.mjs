// Tests for lib/algorithms.js and lib/graphs.js.  Run: node --test graph-algorithms/test/*.test.mjs
// The max-flow value is checked against the minimum over ALL s-t cuts
// (brute force), and the spanning-tree weight against brute force over all
// spanning trees on small graphs, so neither check trusts the code under test.
import test from 'node:test';
import assert from 'node:assert/strict';
import { maxFlowSteps, isFeasibleFlow, cutCapacity, kruskalSteps, primSteps } from '../lib/algorithms.js';
import { randomNetwork, randomWeightedGraph, FLOW_EXAMPLES, MST_EXAMPLES } from '../lib/graphs.js';

function bruteMinCut(n, edges, s, t) {
  let best = Infinity;
  for (let mask = 0; mask < 1 << n; mask++) {
    if (!(mask >> s & 1) || (mask >> t & 1)) continue;
    const side = [...Array(n).keys()].map(v => !!(mask >> v & 1));
    best = Math.min(best, cutCapacity(edges, side));
  }
  return best;
}

function checkFlow(name, { pts, edges, s, t }, rule) {
  const n = pts.length;
  const states = maxFlowSteps(n, edges, s, t, rule);
  const last = states[states.length - 1];
  for (const st of states) assert.ok(isFeasibleFlow(n, edges, st.flow, s, t), `${name}: infeasible flow`);
  for (let k = 1; k < states.length; k++)
    assert.equal(states[k].value, states[k - 1].value + states[k - 1].bottleneck, `${name}: value step`);
  assert.equal(last.path, null);
  assert.ok(last.reach[s] && !last.reach[t], `${name}: cut separates s and t`);
  const cutCap = cutCapacity(edges, last.reach);
  assert.equal(last.value, cutCap, `${name}: max flow = capacity of the cut found`);
  assert.equal(last.value, bruteMinCut(n, edges, s, t), `${name}: max flow = brute-force min cut`);
  for (const i of last.cutEdges) assert.equal(last.flow[i], edges[i].c, `${name}: cut edges saturated`);
  return last.value;
}

test('the 2014 examples: known maximum flows', () => {
  for (const rule of ['widest', 'shortest']) {
    assert.equal(checkFlow('Example 1', FLOW_EXAMPLES[0], rule), 17);
    assert.equal(checkFlow('Example 2', FLOW_EXAMPLES[1], rule), 6);
  }
});

test('random networks: max flow equals brute-force min cut, both rules', () => {
  for (let seed = 1; seed <= 300; seed++) {
    const n = 4 + (seed % 9);
    const g = randomNetwork({ seed, n, m: n + (seed % (2 * n)), cmin: 1, cmax: 20 });
    const a = checkFlow(`seed ${seed} widest`, g, 'widest');
    const b = checkFlow(`seed ${seed} shortest`, g, 'shortest');
    assert.equal(a, b);
  }
});

function bruteMST(n, edges) {
  let best = Infinity;
  const k = edges.length;
  const rec = (i, chosen, w) => {
    if (chosen.length === n - 1) {
      const comp = [...Array(n).keys()];
      const find = x => (comp[x] === x ? x : (comp[x] = find(comp[x])));
      for (const j of chosen) comp[find(edges[j].u)] = find(edges[j].v);
      if (new Set([...Array(n).keys()].map(find)).size === 1) best = Math.min(best, w);
      return;
    }
    if (i === k || chosen.length + (k - i) < n - 1) return;
    rec(i + 1, [...chosen, i], w + edges[i].w);
    rec(i + 1, chosen, w);
  };
  rec(0, [], 0);
  return best;
}

function checkMST(name, { pts, edges }) {
  const n = pts.length;
  const { states } = kruskalSteps(n, edges);
  const kLast = states[states.length - 1];
  assert.equal(kLast.status.filter(x => x === 'accepted').length, n - 1, `${name}: Kruskal tree size`);
  assert.equal(new Set(kLast.component).size, 1, `${name}: Kruskal connects`);
  for (let start = 0; start < n; start++) {
    const p = primSteps(n, edges, start);
    const pLast = p[p.length - 1];
    assert.equal(pLast.tree.length, n - 1, `${name}: Prim tree size`);
    assert.equal(pLast.total, kLast.total, `${name}: Prim from ${start} = Kruskal`);
  }
  return kLast.total;
}

test('the fixed spanning-tree example', () => {
  const g = MST_EXAMPLES[0];
  assert.equal(checkMST('example', g), bruteMST(g.pts.length, g.edges));
});

test('random graphs: Kruskal = Prim = brute force', () => {
  for (let seed = 1; seed <= 200; seed++) {
    const n = 4 + (seed % 5);
    const g = randomWeightedGraph({ seed, n, m: n + (seed % n), wmin: 1, wmax: 9 });
    const w = checkMST(`seed ${seed}`, g);
    assert.equal(w, bruteMST(n, g.edges), `seed ${seed}: brute force`);
  }
});

test('generated graphs are connected, simple, and reach the requested size when it fits', () => {
  for (let seed = 1; seed <= 100; seed++) {
    const n = 4 + (seed % 13);
    const m = 2 * n - 3; // every point set has a triangulation with at least 2n-3 edges
    const g = randomWeightedGraph({ seed, n, m, wmin: 1, wmax: 9 });
    assert.equal(g.pts.length, n);
    const keys = new Set(g.edges.map(e => [Math.min(e.u, e.v), Math.max(e.u, e.v)].join()));
    assert.equal(keys.size, g.edges.length, 'no repeated edges');
    assert.equal(g.edges.length, m, `seed ${seed}: ${g.edges.length} of ${m} edges`);
  }
});
