import { kruskalSteps, primSteps } from '../lib/algorithms.js';
import { MST_EXAMPLES, randomWeightedGraph, newSeed, LIMITS } from '../lib/graphs.js';
import { makeBoard, makeTabs, makeStepper, stampFooter } from '../lib/draw.js';

const $ = id => document.getElementById(id);
const clone = g => ({ ...g, pts: g.pts.map(p => ({ ...p })), edges: g.edges.map(e => ({ ...e })) });
// Colours for the trees of Kruskal's forest.
const FOREST = ['#1f8a4c', '#2563eb', '#c2410c', '#7c3aed', '#0e7490', '#be185d', '#4d7c0f', '#b45309'];

const graphs = { ex: null, own: null };
const originals = {};
const starts = { ex: 0, own: 0 };
let tab = 'ex', g = null, run = null, k = 0, selected = null;

const board = makeBoard($('board'), {
  title: 'Weighted graph',
  onEdge: i => { selected = i; render(); },
  onNode: v => {
    if ($('algo').value !== 'prim') return;
    starts[tab] = v; compute();
  },
});
const stepper = makeStepper($('stepper').parentElement, step => { k = step; render(); });

const name = v => String(v + 1);
const edgeName = e => `${name(e.u)}–${name(e.v)}`;

function compute(keepStep = false) {
  const n = g.pts.length;
  run = $('algo').value === 'kruskal'
    ? { kind: 'kruskal', ...kruskalSteps(n, g.edges) }
    : { kind: 'prim', states: primSteps(n, g.edges, starts[tab]) };
  stepper.reset(run.states.length - 1, keepStep ? k : 0);
}

function setTab(t) {
  tab = t;
  if (!(t in graphs)) return;
  if (!graphs[t]) {
    if (t === 'own') makeOwn(readHash() || undefined);
    else { originals.ex = clone(MST_EXAMPLES[0]); graphs.ex = clone(MST_EXAMPLES[0]); }
  }
  g = graphs[t];
  selected = null;
  compute();
}

// ----- your graph

function syncSliders() {
  const n = +$('n').value;
  $('m').min = n - 1; $('m').max = LIMITS.maxEdges(n);
  if (+$('wmax').value < +$('wmin').value) $('wmax').value = $('wmin').value;
  for (const id of ['n', 'm', 'wmin', 'wmax']) document.querySelector(`output[for=${id}]`).textContent = $(id).value;
}
function makeOwn(p) {
  if (p) for (const key of ['n', 'm', 'wmin', 'wmax']) $(key).value = p[key];
  syncSliders();
  const q = { n: +$('n').value, m: +$('m').value, wmin: +$('wmin').value, wmax: +$('wmax').value, seed: p?.seed ?? newSeed() };
  const gr = randomWeightedGraph(q);
  originals.own = clone(gr);
  graphs.own = gr;
  starts.own = 0;
  $('ownnote').textContent = gr.edges.length < q.m ? `Only ${gr.edges.length} edges fit without crossings.` : '';
  const hash = `#n=${q.n}&m=${q.m}&wmin=${q.wmin}&wmax=${q.wmax}&seed=${q.seed}`;
  $('share').href = hash;
  history.replaceState(null, '', hash);
}
function readHash() {
  const h = new URLSearchParams(location.hash.slice(1));
  if (!h.has('seed')) return null;
  const p = {};
  for (const key of ['n', 'm', 'wmin', 'wmax', 'seed']) p[key] = +h.get(key);
  return Object.values(p).every(Number.isFinite) ? p : null;
}
for (const id of ['n', 'm', 'wmin', 'wmax']) $(id).addEventListener('input', syncSliders);
$('new').addEventListener('click', () => { makeOwn(); g = graphs.own; selected = null; compute(); });

// ----- controls

$('algo').addEventListener('change', () => compute());
$('weight').addEventListener('change', () => {
  if (selected === null) return;
  g.edges[selected].w = Math.max(0, Math.min(999, Math.round(+$('weight').value || 0)));
  compute(true);
});
$('reset').addEventListener('click', () => {
  g.edges.forEach((e, i) => { e.w = originals[tab].edges[i].w; });
  compute(true);
});

// ----- drawing

function render() {
  const st = run.states[k];
  if (!st) return;
  const n = g.pts.length;
  const last = k === run.states.length - 1;
  let nodes, edges;
  if (run.kind === 'kruskal') {
    const size = {};
    st.component.forEach(c => { size[c] = (size[c] || 0) + 1; });
    const colour = {};
    let next = 0;
    st.component.forEach(c => { if (size[c] > 1 && !(c in colour)) colour[c] = FOREST[next++ % FOREST.length]; });
    nodes = g.pts.map((p, v) => ({ label: name(v), fill: last ? null : colour[st.component[v]], cls: last ? 'in' : '' }));
    edges = g.edges.map((e, i) => {
      let cls = { accepted: 'tree', rejected: 'rej', waiting: '' }[st.status[i]];
      if (i === st.edge) cls = st.verdict === 'accepted' ? 'pick' : 'pickrej';
      return { u: e.u, v: e.v, label: e.w, cls: cls + (i === selected ? ' selected' : '') };
    });
  } else {
    const cand = new Set(st.candidates), tree = new Set(st.tree);
    nodes = g.pts.map((p, v) => ({
      label: name(v),
      cls: (st.inTree[v] ? 'in' : '') + (v === starts[tab] ? ' start' : ''),
      title: v === starts[tab] ? 'start vertex' : 'click to start Prim here',
    }));
    edges = g.edges.map((e, i) => {
      const cls = i === st.best ? 'pick' : tree.has(i) ? 'tree' : cand.has(i) ? 'cand' : '';
      return { u: e.u, v: e.v, label: e.w, cls: cls + (i === selected ? ' selected' : '') };
    });
  }
  board.draw({ pts: g.pts, edges, nodes, directed: false });
  $('total').textContent = `Weight so far ${st.total}`;
  $('status').innerHTML = run.kind === 'kruskal' ? kruskalText(st, last, n) : primText(st, last);
  list(st);
  edgeInfo(st);
  legend();
}

function kruskalText(st, last, n) {
  if (k === 0) return 'The edges are listed by weight, lightest first. Each step looks at the next one.';
  const e = g.edges[st.edge];
  const said = st.verdict === 'accepted'
    ? `<b>${edgeName(e)}</b> (weight ${e.w}) joins two different trees, so it is <b>accepted</b>.`
    : `<b>${edgeName(e)}</b> (weight ${e.w}) has both ends in the same tree: it would close a cycle, so it is <b>rejected</b>.`;
  if (!last) return said;
  return `${said} That makes ${n - 1} edges: a minimum spanning tree of weight <b>${st.total}</b>. ` +
    'The edges not yet looked at are not needed.';
}

function primText(st, last) {
  if (last) return `Every vertex is in the tree: a minimum spanning tree of weight <b>${st.total}</b>.`;
  const e = g.edges[st.best];
  return `The tree has ${st.tree.length} edge${st.tree.length === 1 ? '' : 's'}. ` +
    `${st.candidates.length} candidate edge${st.candidates.length === 1 ? ' leaves' : 's leave'} it (orange). ` +
    `The lightest is <b>${edgeName(e)}</b> (weight ${e.w}); the next step adds it.`;
}

function list(st) {
  const ol = $('list');
  if (run.kind === 'kruskal') {
    $('listhead').textContent = 'Edges by weight';
    ol.innerHTML = run.order.map(i => {
      const e = g.edges[i];
      const cls = [st.status[i], i === st.edge ? 'current' : ''].join(' ');
      return `<li class="${cls}">${edgeName(e)}: ${e.w}</li>`;
    }).join('');
    ol.querySelector('.current')?.scrollIntoView({ block: 'nearest' });
  } else {
    $('listhead').textContent = 'Candidates, lightest first';
    const c = st.candidates.slice().sort((a, b) => g.edges[a].w - g.edges[b].w || a - b);
    ol.innerHTML = c.length
      ? c.map(i => `<li class="${i === st.best ? 'current' : ''}">${edgeName(g.edges[i])}: ${g.edges[i].w}</li>`).join('')
      : '<li class="muted">none: the tree is complete</li>';
  }
}

function edgeInfo(st) {
  if (selected === null) { $('edgeinfo').textContent = 'Click on an edge for more information.'; $('wedit').hidden = true; return; }
  const e = g.edges[selected];
  let text = `<b>${edgeName(e)}</b>, weight ${e.w}. `;
  if (run.kind === 'kruskal') {
    text += {
      accepted: 'Accepted: it joined two trees of the forest.',
      rejected: 'Rejected: its ends were already joined, so it would have closed a cycle.',
      waiting: 'Not looked at yet.',
    }[st.status[selected]];
  } else if (st.tree.includes(selected)) text += 'In the tree.';
  else if (st.inTree[e.u] && st.inTree[e.v]) text += 'Both ends are in the tree, so it can never be added.';
  else if (st.candidates.includes(selected)) text += selected === st.best ? 'The lightest candidate: added next.' : 'A candidate, but not the lightest.';
  else text += 'Neither end is in the tree yet.';
  $('edgeinfo').innerHTML = text;
  $('wedit').hidden = false;
  if (document.activeElement !== $('weight')) $('weight').value = e.w;
}

function legend() {
  const items = run.kind === 'kruskal'
    ? [['', 'not looked at yet'], ['tree', 'accepted'], ['rej', 'rejected (would close a cycle)'], ['pick', 'just accepted'], ['pickrej', 'just rejected']]
    : [['', 'not reachable yet'], ['tree', 'in the tree'], ['cand', 'candidate (one end in the tree)'], ['pick', 'lightest candidate: added next']];
  $('legend').innerHTML = items.map(([cls, text]) =>
    `<svg viewBox="0 0 32 12"><g class="edge ${cls}"><path class="line" d="M2,6 L30,6"/></g></svg><span>${text}</span>`).join('');
}

const selectTab = makeTabs($('tabs'), setTab);
stampFooter();
selectTab(readHash() ? 'own' : 'ex');
