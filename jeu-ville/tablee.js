/* The table of the restaurant (vie.js): a pizza really cut with the finger, two plates where shares are compared, and the bill as the waiter writes it.
 * Angles count in eighths of a turn: a cut is one of the four straight lines through the middle (0 —, 1 \, 2 |, 3 /).
 * pizza({ coupe(r, k) }) → { el, parts(): [[first eighth, how many eighths]…], couper(k), neuve(), servir(c), grosses() } ; coupe tells what a stroke of the finger did: 'coupe', 'deja' (cut already), 'cote' (not through the middle)
 * assiettes({ d, a, b, noms, son }) → { el, couperTout() } : a parts of a pizza cut in d, b parts of one cut in 2 d ; touching a big part cuts it in two
 * addition(titre, lignes, v) → the sheet of paper ; lignes: [[words, price, how to say them, a word in the language of the page]…], the last one is the total */
const NS = 'http://www.w3.org/2000/svg', { sin, cos, hypot, atan2, round, abs, min, PI } = Math;
const el = (n, a, p) => { const e = document.createElementNS(NS, n); for (const k in a) e.setAttribute(k, a[k]); if (p) p.appendChild(e); return e; };
const rad = h => h * PI / 4, pt = (r, h) => (r * cos(rad(h))).toFixed(1) + ' ' + (r * sin(rad(h))).toFixed(1), secteur = (r, a, b) => `M0 0L${pt(r, a)}A${r} ${r} 0 ${b - a > 4 ? 1 : 0} 1 ${pt(r, b)}Z`;
const ASSIETTE = '#fffaf0', ENCRE = '#2b2440', GENS = ['#e2543b', '#3f78cf', '#58a65c', '#f0b429'];
const STYLE = '.note.pizza, .note.assiettes, .note.addition { opacity: 1; } .note.pizza, .note.assiettes { display: block; width: 100%; margin: 0 auto; -webkit-user-select: none; user-select: none; -webkit-touch-callout: none; }'
  + ' .note.pizza { max-width: 300px; max-height: 38vh; touch-action: none; cursor: crosshair; } .pizza .fil { stroke: ' + ENCRE + '; stroke-width: 3; stroke-dasharray: 1 7; stroke-linecap: round; pointer-events: none; }'
  + ' .note.assiettes { max-width: 430px; max-height: 34vh; } .assiettes .part { cursor: pointer; } .assiettes .part:focus-visible { outline: 3px solid #3f78cf; outline-offset: 2px; } .assiettes text { font-size: 21px; font-weight: 800; fill: ' + ENCRE + '; text-anchor: middle; }'
  + ' .addition p { display: flex; justify-content: space-between; align-items: center; gap: 14px; min-height: 38px; margin: 0; border-bottom: 2px dotted #cdb277; font-size: 19px; font-weight: 700; } .addition p i { font-size: 15px; font-weight: 600; color: #4b5878; } .addition p:last-child { border-bottom: 0; border-top: 3px double #8a5a12; font-weight: 800; }';
function style() { if (document.getElementById('styleTablee')) return; const s = document.createElement('style'); s.id = 'styleTablee'; s.textContent = STYLE; document.head.appendChild(s); }
// one eighth of a margherita, between 0 and 1 eighth of a turn: the crust, the tomato, two pieces of mozzarella, a leaf of basil
function huitieme(g, h) {
  const q = el('g', { transform: `rotate(${h * 45})` }, g); el('path', { d: secteur(88, 0, 1), fill: '#d9a05a', stroke: '#d9a05a', 'stroke-width': 1.2, 'stroke-linejoin': 'round' }, q); el('path', { d: secteur(78, 0, 1), fill: '#e2583b', stroke: '#e2583b', 'stroke-width': 1.2, 'stroke-linejoin': 'round' }, q);
  [[55, .36, 9], [30, .6, 6.5]].forEach(([r, a, t]) => el('circle', { cx: (r * cos(rad(a))).toFixed(1), cy: (r * sin(rad(a))).toFixed(1), r: t, fill: '#fff4dc', stroke: '#f0dcae', 'stroke-width': 1.5 }, q));
  el('ellipse', { cx: (64 * cos(rad(.72))).toFixed(1), cy: (64 * sin(rad(.72))).toFixed(1), rx: 7.5, ry: 4, fill: '#4f9d57', transform: `rotate(${h % 2 ? 70 : 20} ${(64 * cos(rad(.72))).toFixed(1)} ${(64 * sin(rad(.72))).toFixed(1)})` }, q); return q;
}
const plat = (p, x = 0, y = 0) => { el('circle', { cx: x, cy: y, r: 104, fill: ASSIETTE, stroke: '#c9d6e6', 'stroke-width': 4 }, p); el('circle', { cx: x, cy: y, r: 95, fill: 'none', stroke: '#e6edf6', 'stroke-width': 2 }, p); };

export function pizza(o = {}) {
  style(); const svg = el('svg', { viewBox: '-110 -110 220 220', class: 'note pizza', role: 'img', 'aria-label': 'Une pizza entière, à couper avec le doigt' }); plat(svg);
  const H = [0, 1, 2, 3, 4, 5, 6, 7].map(h => { const g = el('g', {}, svg); huitieme(g, h); return g; }), traits = el('g', { stroke: ASSIETTE, 'stroke-width': 5, 'stroke-linecap': 'round' }, svg), dessus = el('g', {}, svg), fil = el('line', { class: 'fil', visibility: 'hidden' }, svg), C = new Set(); let fige = false, d0 = null;
  // the parts, going round: where each begins and how many eighths it holds
  const parts = () => { const B = [...C].flatMap(k => [k, k + 4]).sort((a, b) => a - b); return B.length ? B.map((a, i) => [a, (B[(i + 1) % B.length] - a + 8) % 8 || 8]) : [[0, 8]]; };
  function dessiner(ecart = 0) { traits.textContent = ''; dessus.textContent = ''; if (!ecart) C.forEach(k => el('line', { x1: pt(92, k).split(' ')[0], y1: pt(92, k).split(' ')[1], x2: pt(92, k + 4).split(' ')[0], y2: pt(92, k + 4).split(' ')[1] }, traits));
    parts().forEach(([a, n]) => { for (let j = 0; j < n; j++) H[(a + j) % 8].setAttribute('transform', ecart && C.size ? `translate(${pt(ecart, a + n / 2)})` : ''); }); }
  const couper = k => { if (fige || C.has(k)) return false; C.add(k); dessiner(); return true; };
  const ou = e => { const r = svg.getBoundingClientRect(), s = min(r.width, r.height) / 220; return [(e.clientX - r.left - r.width / 2) / s, (e.clientY - r.top - r.height / 2) / s]; };
  // a stroke of the finger is a cut when it is long and goes through the middle ; it then becomes the nearest of the four straight lines
  function trait([x0, y0], [x1, y1]) { const dx = x1 - x0, dy = y1 - y0, l = hypot(dx, dy); if (l < 70) return; const t = -(x0 * dx + y0 * dy) / (l * l); if (abs(x0 * y1 - x1 * y0) / l > 30 || t < .15 || t > .85) return o.coupe && o.coupe('cote'); const k = ((round(atan2(dy, dx) / (PI / 4)) % 4) + 4) % 4; o.coupe && o.coupe(couper(k) ? 'coupe' : 'deja', k); }
  svg.addEventListener('pointerdown', e => { if (fige) return; d0 = ou(e); try { svg.setPointerCapture(e.pointerId); } catch (x) { /* a finger already gone */ } [['x1', 0], ['y1', 1], ['x2', 0], ['y2', 1]].forEach(([a, i]) => fil.setAttribute(a, d0[i])); fil.setAttribute('visibility', 'visible'); e.preventDefault(); });
  svg.addEventListener('pointermove', e => { if (!d0) return; const q = ou(e); fil.setAttribute('x2', q[0]); fil.setAttribute('y2', q[1]); });
  svg.addEventListener('pointerup', e => { if (!d0) return; const a = d0; d0 = null; fil.setAttribute('visibility', 'hidden'); trait(a, ou(e)); });
  svg.addEventListener('pointercancel', () => { d0 = null; fil.setAttribute('visibility', 'hidden'); });
  return { el: svg, parts, couper, neuve() { C.clear(); fige = false; dessiner(); },
    // the biggest parts are ringed, so that one sees which ones are not like the others
    grosses() { dessiner(); const p = parts(), g = Math.max(...p.map(q => q[1])); p.filter(q => q[1] === g).forEach(([a, n]) => el('path', { d: secteur(91, a, a + n), fill: 'none', stroke: ENCRE, 'stroke-width': 3, 'stroke-dasharray': '7 6', 'stroke-linejoin': 'round' }, dessus)); },
    // the parts move apart, and each one carries the face of whoever eats it: c people, served in turn
    servir(c) { fige = true; dessiner(9); parts().forEach(([a, n], i) => { const g = el('g', { transform: `translate(${pt(61, a + n / 2)})` }, dessus); el('circle', { r: 12, fill: GENS[i % c], stroke: ENCRE, 'stroke-width': 2 }, g); el('circle', { cx: -4, cy: -2.5, r: 1.7, fill: ENCRE }, g); el('circle', { cx: 4, cy: -2.5, r: 1.7, fill: ENCRE }, g); el('path', { d: 'M-5 3.5Q0 8.500 5 3.5', fill: 'none', stroke: ENCRE, 'stroke-width': 2, 'stroke-linecap': 'round' }, g); }); } };
}

export function assiettes({ d, a, b, noms, son }) {
  style(); const svg = el('svg', { viewBox: '0 0 440 240', class: 'note assiettes', role: 'group' }), faire = [];
  [[110, d, a, true], [330, 2 * d, b, false]].forEach(([x, D, n, grand], c) => {
    plat(svg, x, 106); const g = el('g', { transform: `translate(${x} 106) rotate(-90)` }, svg), u = 8 / D;      // u eighths in one part ; the first part begins at the top
    el('circle', { r: 88, fill: 'none', stroke: '#c9b79a', 'stroke-width': 2, 'stroke-dasharray': '5 6' }, g); for (let i = 0; i < D; i++) el('line', { x1: 0, y1: 0, x2: pt(88, i * u).split(' ')[0], y2: pt(88, i * u).split(' ')[1], stroke: '#c9b79a', 'stroke-width': 2, 'stroke-dasharray': '5 6' }, g);
    for (let i = 0; i < n; i++) { const p = el('g', grand ? { class: 'part', tabindex: 0, role: 'button', 'aria-label': 'Couper cette part en deux' } : {}, g); for (let j = 0; j < u; j++) huitieme(p, i * u + j); const bord = h => el('line', { x1: 0, y1: 0, x2: pt(90, h).split(' ')[0], y2: pt(90, h).split(' ')[1], stroke: ASSIETTE, 'stroke-width': 4, 'stroke-linecap': 'round' }, p); bord(i * u); bord((i + 1) * u);
      if (grand) { let fait = false; const f = muet => { if (fait) return; fait = true; bord((i + .5) * u); p.removeAttribute('tabindex'); p.removeAttribute('role'); p.removeAttribute('aria-label'); p.style.cursor = 'default'; if (!muet && son) son(); }; faire.push(f); p.addEventListener('click', () => f()); p.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); f(); } }); } }
    const t = el('text', { x, y: 234, translate: 'no' }, svg); t.textContent = noms[c];
  });
  return { el: svg, couperTout() { faire.forEach(f => f(true)); } };
}

export function addition(titre, lignes, v) {
  style(); const d = document.createElement('div'), h = document.createElement('b'); d.className = 'note menu addition'; h.textContent = titre; d.appendChild(h);
  lignes.forEach(([mots, prix, dit, plus]) => { const p = document.createElement('p'), a = document.createElement('span'), e = document.createElement('em'); a.textContent = mots; if (v && dit !== undefined) { a.lang = v; a.setAttribute('translate', 'no'); if (dit) { const i = document.createElement('i'); i.textContent = ' · ' + dit; a.appendChild(i); } } e.textContent = prix; e.setAttribute('translate', 'no'); if (plus) { const g = document.createElement('span'), i = document.createElement('i'); i.textContent = plus; g.append(a, ' ', i); p.append(g, e); } else p.append(a, e); d.appendChild(p); });
  return d;
}
