import { maxFlowSteps, residualArcs, cutCapacity } from '../lib/algorithms.js';
import { FLOW_EXAMPLES, randomNetwork, newSeed, LIMITS } from '../lib/graphs.js';
import { makeBoard, makeTabs, makeStepper, stampFooter } from '../lib/draw.js';

const $ = id => document.getElementById(id);
const clone = g => ({ ...g, pts: g.pts.map(p => ({ ...p })), edges: g.edges.map(e => ({ ...e })) });

// One network per tab, each with its own copy that edits change.
const nets = { ex1: null, ex2: null, own: null };
const originals = {};
let tab = 'ex1', net = null, states = [], k = 0, selected = null, ownNote = '';

const board = makeBoard($('board'), {
  title: 'Flow network',
});
const stepper = makeStepper($('stepper').parentElement, step => { k = step; render(); });

function name(v) {
  if (v === net.s) return 's';
  if (v === net.t) return 't';
  return String(v + 1);
}
const arc = e => `${name(e.u)}→${name(e.v)}`;

function run(keepStep = false) {
  states = maxFlowSteps(net.pts.length, net.edges, net.s, net.t, $('rule').value);
  stepper.reset(states.length - 1, keepStep ? k : 0);
}

function setTab(t) {
  tab = t;
  if (!(t in nets)) return;
  if (!nets[t]) {
    if (t === 'own') makeOwn(readHash() || undefined);
    else { const ex = FLOW_EXAMPLES[t === 'ex1' ? 0 : 1]; originals[t] = clone(ex); nets[t] = clone(ex); }
  }
  net = nets[t];
  selected = null;
  run();
}

// ----- your network

function params() {
  return { n: +$('n').value, m: +$('m').value, cmin: +$('cmin').value, cmax: +$('cmax').value };
}
function syncSliders() {
  const n = +$('n').value;
  $('m').min = n - 1; $('m').max = LIMITS.maxEdges(n);
  if (+$('cmax').value < +$('cmin').value) $('cmax').value = $('cmin').value;
  for (const id of ['n', 'm', 'cmin', 'cmax']) document.querySelector(`output[for=${id}]`).textContent = $(id).value;
}
function makeOwn(p) {
  if (p) for (const key of ['n', 'm', 'cmin', 'cmax']) $(key).value = p[key];
  syncSliders();
  const seed = p?.seed ?? newSeed();
  const q = { ...params(), seed };
  const g = randomNetwork(q);
  originals.own = clone(g);
  nets.own = g;
  ownNote = g.edges.length < q.m ? `Only ${g.edges.length} edges fit without crossings.` : '';
  $('ownnote').textContent = ownNote;
  const hash = `#n=${q.n}&m=${q.m}&cmin=${q.cmin}&cmax=${q.cmax}&seed=${seed}`;
  $('share').href = hash;
  history.replaceState(null, '', hash);
}
function readHash() {
  const h = new URLSearchParams(location.hash.slice(1));
  if (!h.has('seed')) return null;
  const p = {};
  for (const key of ['n', 'm', 'cmin', 'cmax', 'seed']) p[key] = +h.get(key);
  return Object.values(p).every(Number.isFinite) ? p : null;
}
for (const id of ['n', 'm', 'cmin', 'cmax']) $(id).addEventListener('input', syncSliders);
$('new').addEventListener('click', () => { makeOwn(); net = nets.own; selected = null; run(); });

// ----- controls

$('rule').addEventListener('change', () => run());
$('residual').addEventListener('change', render);
$('reach').addEventListener('change', render);
$('cap').addEventListener('change', () => {
  if (selected === null) return;
  const c = Math.max(0, Math.min(999, Math.round(+$('cap').value || 0)));
  net.edges[selected].c = c;
  run(true);
});
$('reset').addEventListener('click', () => {
  const o = originals[tab];
  net.edges.forEach((e, i) => { e.c = o.edges[i].c; });
  run(true);
});

// ----- drawing

function render() {
  const st = states[k];
  if (!st) return;
  const last = k === states.length - 1;
  const showSide = last || $('reach').checked;
  const nodes = net.pts.map((p, v) => ({
    label: name(v),
    cls: [v === net.s ? 's' : '', v === net.t ? 't' : '', showSide && st.reach[v] ? 'side' : ''].join(' '),
    title: v === net.s ? 'source s' : v === net.t ? 'sink t' : `vertex ${name(v)}`,
  }));
  const onPath = new Map((st.path || []).map(a => [a.edge, a.dir]));
  let edges;
  if ($('residual').checked) {
    edges = residualArcs(net.edges, st.flow).map(a => {
      const used = onPath.get(a.edge) === a.dir;
      return { u: a.from, v: a.to, label: a.r, cls: `resid ${a.dir < 0 ? 'back' : ''} ${used ? 'onpath' : ''}`, edge: a.edge };
    });
  } else {
    const cut = new Set(last ? st.cutEdges : []);
    edges = net.edges.map((e, i) => {
      const f = st.flow[i];
      let cls = f === e.c && e.c > 0 ? 'full' : f > 0 ? 'flowing' : '';
      if (onPath.has(i)) cls = `onpath ${onPath.get(i) < 0 ? 'back' : ''}`;
      if (cut.has(i)) cls = 'cut';
      if (i === selected) cls += ' selected';
      return { u: e.u, v: e.v, label: `${f}/${e.c}`, cls, edge: i };
    });
  }
  board.draw({ pts: net.pts, edges, nodes, directed: true, labelAt: 0.42 });

  // In the residual view, clicks give arc indices; map back to edges.
  board.svg.querySelectorAll('.edge[data-edge]').forEach(g => {
    g.dataset.edge = edges[+g.dataset.edge].edge;
  });

  $('value').textContent = `Flow value ${st.value}`;
  $('status').innerHTML = statusText(st, last);
  edgeInfo(st);
  legend();
}

function pathText(path) {
  return path.map((a, j) => {
    const e = net.edges[a.edge];
    const step = a.dir > 0 ? `${name(e.u)}→${name(e.v)}` : `${name(e.v)}⇢${name(e.u)}`;
    return j === 0 ? step : step.slice(step.indexOf(a.dir > 0 ? '→' : '⇢'));
  }).join('');
}

function statusText(st, last) {
  if (last) {
    const S = net.pts.map((p, v) => v).filter(v => st.reach[v]).map(name);
    const cap = cutCapacity(net.edges, st.reach);
    const cutList = st.cutEdges.map(i => `${arc(net.edges[i])} (${net.edges[i].c})`).join(', ');
    return `<b>No augmenting path is left, so the flow is maximal.</b> ` +
      `s can still reach {${S.join(', ')}} in the residual network (shaded). ` +
      `The arcs leaving that set are full: ${cutList || 'none'}. ` +
      `Their capacities add up to ${cap}, the value of the flow: a minimum cut.`;
  }
  const back = st.path.filter(a => a.dir < 0).map(a => arc(net.edges[a.edge]));
  return `Augmenting path <b>${pathText(st.path)}</b>, bottleneck <b>${st.bottleneck}</b>. ` +
    `The next step sends ${st.bottleneck} more along it` +
    (back.length ? `, reducing the flow on ${back.join(', ')} (used backwards, dashed).` : '.') +
    (k === 0 ? ' Step 0 is the zero flow.' : '');
}

function edgeInfo(st) {
  const box = $('edgeinfo'), edit = $('capedit');
  if (selected === null || !net.edges[selected]) {
    box.textContent = 'Click on an edge for more information.';
    edit.hidden = true;
    return;
  }
  const e = net.edges[selected], f = st.flow[selected];
  const parts = [`<b>${arc(e)}</b>: flow ${f} of capacity ${e.c}.`];
  if (f < e.c) parts.push(`It can take ${e.c - f} more forwards.`);
  else parts.push('It is full.');
  if (f > 0) parts.push(`Its flow of ${f} can be pushed back (${name(e.v)}⇢${name(e.u)}).`);
  box.innerHTML = parts.join(' ');
  edit.hidden = false;
  if (document.activeElement !== $('cap')) $('cap').value = e.c;
}

function legend() {
  const items = $('residual').checked
    ? [['resid', 'can take more (spare capacity)'], ['resid back', 'can be pushed back (flow on the arc)'], ['onpath', 'augmenting path']]
    : [['', 'no flow'], ['flowing', 'carries flow'], ['full', 'full (flow = capacity)'], ['onpath', 'augmenting path, forwards'], ['onpath back', 'augmenting path, backwards'], ['cut', 'arc of the minimum cut']];
  $('legend').innerHTML = items.map(([cls, text]) =>
    `<svg viewBox="0 0 32 12"><g class="edge ${cls}"><path class="line" d="M2,6 L30,6"/></g></svg><span>${text}</span>`).join('');
}

// Clicking a drawn edge: board passes the drawn index; translate it.
board.svg.addEventListener('click', evt => {
  const g = evt.target.closest?.('.edge[data-edge]');
  if (g) { selected = +g.dataset.edge; render(); }
}, true);

const selectTab = makeTabs($('tabs'), setTab);
stampFooter();
selectTab(readHash() ? 'own' : 'ex1');
