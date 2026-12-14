// SVG drawing for the teaching tools: vertices you can drag, edges you can
// click, labels on edges, arrowheads on directed edges.

const NS = 'http://www.w3.org/2000/svg';
export const W = 1000, H = 600, PAD = 34;
const BASE_R = 19;

function el(name, attrs = {}, parent) {
  const e = document.createElementNS(NS, name);
  for (const [k, v] of Object.entries(attrs)) e.setAttribute(k, v);
  if (parent) parent.appendChild(e);
  return e;
}

export const toScreen = p => ({ x: PAD + p.x * (W - 2 * PAD), y: PAD + p.y * (H - 2 * PAD) });
const toUnit = q => ({
  x: Math.min(1, Math.max(0, (q.x - PAD) / (W - 2 * PAD))),
  y: Math.min(1, Math.max(0, (q.y - PAD) / (H - 2 * PAD))),
});

// Make a board inside `host`. Returns { draw(scene) }.
// A scene is { pts, edges: [{u, v, cls, label, back}], nodes: [{cls, label}],
//   directed, cutPath }  and the callbacks onEdge(i), onMove(i, p), onNode(i).
export function makeBoard(host, { onEdge, onNode, onMove, title } = {}) {
  const svg = el('svg', { viewBox: `0 0 ${W} ${H}`, role: 'img' }, host);
  if (title) el('title', {}, svg).textContent = title;
  const layer = el('g', {}, svg);
  let scene = null, drag = null, moved = false;

  function pointer(evt) {
    const pt = svg.createSVGPoint();
    pt.x = evt.clientX; pt.y = evt.clientY;
    return pt.matrixTransform(svg.getScreenCTM().inverse());
  }
  svg.addEventListener('pointermove', evt => {
    if (drag === null) return;
    moved = true;
    const p = toUnit(pointer(evt));
    scene.pts[drag] = p;
    if (onMove) onMove(drag, p);
    draw(scene);
  });
  const end = () => {
    if (drag !== null && !moved && onNode) onNode(drag);
    drag = null;
  };
  svg.addEventListener('pointerup', end);
  svg.addEventListener('pointerleave', () => { drag = null; });
  window.addEventListener('resize', () => { if (scene) draw(scene); });

  function draw(sc) {
    scene = sc;
    layer.textContent = '';
    // On a narrow screen the drawing is scaled down: enlarge vertices and
    // labels so that they stay readable.
    const k = Math.min(2.2, Math.max(1, 640 / (svg.clientWidth || W)));
    const R = BASE_R * k;
    layer.style.setProperty('--k', k);
    const P = sc.pts.map(toScreen);
    if (sc.cutPath) el('path', { class: 'cutline', d: sc.cutPath(P) }, layer);
    const pairs = new Set(sc.edges.map(e => `${e.u},${e.v}`));
    const labels = [];
    sc.edges.forEach((e, i) => {
      if (e.hidden) return;
      const a = P[e.u], b = P[e.v];
      // Curve an edge whose reverse is also drawn, so the two are apart.
      const bend = sc.directed && pairs.has(`${e.v},${e.u}`) ? 26 : 0;
      const dx = b.x - a.x, dy = b.y - a.y, len = Math.hypot(dx, dy) || 1;
      const nx = -dy / len, ny = dx / len;
      const c = { x: (a.x + b.x) / 2 + nx * bend, y: (a.y + b.y) / 2 + ny * bend };
      // Trim the ends to the circles.
      const dirA = unit(c.x - a.x, c.y - a.y), dirB = unit(b.x - c.x, b.y - c.y);
      const gap = sc.directed ? R + 3 : R;
      const a1 = { x: a.x + dirA.x * R, y: a.y + dirA.y * R };
      const b1 = { x: b.x - dirB.x * gap, y: b.y - dirB.y * gap };
      const d = bend ? `M${a1.x},${a1.y} Q${c.x},${c.y} ${b1.x},${b1.y}` : `M${a1.x},${a1.y} L${b1.x},${b1.y}`;
      const g = el('g', { class: `edge ${e.cls || ''}`, 'data-edge': i }, layer);
      el('path', { class: 'line', d }, g);
      if (sc.directed) {
        const tip = b1, back = 15 * k, half = 7 * k;
        const p1 = { x: tip.x - dirB.x * back + dirB.y * half, y: tip.y - dirB.y * back - dirB.x * half };
        const p2 = { x: tip.x - dirB.x * back - dirB.y * half, y: tip.y - dirB.y * back + dirB.x * half };
        el('path', { class: 'head', d: `M${tip.x},${tip.y} L${p1.x},${p1.y} L${p2.x},${p2.y} Z` }, g);
      }
      const hit = el('path', { class: 'hit', d }, g);
      if (onEdge) hit.addEventListener('click', () => onEdge(i));
      if (e.label !== undefined && e.label !== '') {
        // Label at the middle of the edge (of the curve, for curved ones).
        // labelAt < 0.5 moves labels towards the tail, so that the labels of
        // two crossing arcs do not land on the same point.
        const f = sc.labelAt ?? 0.5, g1 = 1 - f;
        const m = bend
          ? { x: g1 * g1 * a.x + 2 * f * g1 * c.x + f * f * b.x, y: g1 * g1 * a.y + 2 * f * g1 * c.y + f * f * b.y }
          : { x: g1 * a.x + f * b.x, y: g1 * a.y + f * b.y };
        labels.push({ g, m, text: String(e.label) });
      }
    });
    // Labels last, above every line.
    for (const { g, m, text } of labels) {
      const lg = el('g', { class: g.getAttribute('class') }, layer);
      const w = (9 + 7.6 * text.length) * k, h = 22 * k;
      el('rect', { class: 'labbg', x: m.x - w / 2, y: m.y - h / 2, width: w, height: h, rx: 5 }, lg);
      el('text', { class: 'lab', x: m.x, y: m.y + 1 }, lg).textContent = text;
    }
    sc.pts.forEach((p, i) => {
      const node = sc.nodes[i] || {};
      const g = el('g', { class: `node ${node.cls || ''}`, 'data-node': i }, layer);
      const circle = el('circle', { cx: P[i].x, cy: P[i].y, r: R }, g);
      el('text', { x: P[i].x, y: P[i].y + 1 }, g).textContent = node.label ?? String(i + 1);
      if (node.title) el('title', {}, circle).textContent = node.title;
      if (node.fill) { circle.style.fill = node.fill; circle.style.stroke = node.fill; g.classList.add('filled'); }
      circle.addEventListener('pointerdown', evt => {
        drag = i; moved = false;
        svg.setPointerCapture?.(evt.pointerId);
        evt.preventDefault();
      });
    });
  }
  return { draw, svg };
}

function unit(x, y) {
  const l = Math.hypot(x, y) || 1;
  return { x: x / l, y: y / l };
}

// Build-stamp helper: the deploy workflow replaces the placeholder text.
export function stampFooter() {
  const s = document.querySelector('.build-stamp');
  if (s && /BUILD_TIME/.test(s.textContent)) s.textContent = 'local copy, not a deployed build';
}

// Tabs: buttons with data-tab, panels with data-panel.
export function makeTabs(nav, onChange) {
  const buttons = [...nav.querySelectorAll('button[data-tab]')];
  function select(name) {
    for (const b of buttons) b.setAttribute('aria-selected', String(b.dataset.tab === name));
    for (const p of document.querySelectorAll('[data-panel]'))
      p.hidden = !p.dataset.panel.split(' ').includes(name);
    onChange(name);
  }
  for (const b of buttons) b.addEventListener('click', () => select(b.dataset.tab));
  return select;
}

// Stepper: a slider with back/forward/play buttons.
export function makeStepper(root, onStep) {
  const slider = root.querySelector('input[type=range]');
  const out = root.querySelector('output');
  const [first, back, play, fwd, last] = root.querySelectorAll('button');
  let timer = null, max = 0;
  const set = k => {
    k = Math.max(0, Math.min(max, k));
    slider.value = k; out.textContent = `${k} / ${max}`;
    back.disabled = first.disabled = k === 0; fwd.disabled = last.disabled = k === max;
    onStep(k);
  };
  const stop = () => { clearInterval(timer); timer = null; play.textContent = 'Play'; };
  slider.addEventListener('input', () => { stop(); set(+slider.value); });
  first.addEventListener('click', () => { stop(); set(0); });
  back.addEventListener('click', () => { stop(); set(+slider.value - 1); });
  fwd.addEventListener('click', () => { stop(); set(+slider.value + 1); });
  last.addEventListener('click', () => { stop(); set(max); });
  play.addEventListener('click', () => {
    if (timer) return stop();
    if (+slider.value >= max) set(0);
    play.textContent = 'Pause';
    timer = setInterval(() => { if (+slider.value >= max) stop(); else set(+slider.value + 1); }, 1300);
  });
  return {
    reset(newMax, k = 0) { stop(); max = newMax; slider.max = newMax; set(Math.min(k, newMax)); },
    get value() { return +slider.value; },
    stop,
  };
}
