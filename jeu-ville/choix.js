/* The map where one chooses a city: the true lands, and on each city its famous monument, its flag and its name. One touch and one is there: nothing to read.
 *   carteDuMonde(el, { ici, choisir })   fills el ; choisir(id) is called on a touch. Under the drawing: the short name « court » of villes/ID.js when there is one (a long name would cover its neighbour), else « nom ». The button of the city one is in has no class « pale ».
 *   ouvrirMonde({ ici, choisir, titre })  the same, on the whole screen, with a cross ; returns a function that closes it.
 * The cities come from villes/liste.js ; the lands from villes/terres.js (Natural Earth, public domain), loaded only here. Medallions that would hide each other move apart, and a line shows where each city really is. Where the map is too small for all of them (a phone, many cities), they are drawn smaller (class « serre »): none may cover another, or a child cannot touch it. */
import { VILLES, ids, km } from './villes/liste.js?v=3';
const { min, max, cos, PI, hypot, round } = Math, NS = 'http://www.w3.org/2000/svg', el = (n, c, t) => { const e = document.createElement(n); if (c) e.className = c; if (t) e.textContent = t; return e; };
let terres = null; const lireTerres = () => terres || (terres = import('./villes/terres.js').then(m => m.TERRES).catch(() => []));

export function carteDuMonde(hote, { ici, choisir, survol }) {
  hote.textContent = ''; hote.classList.add('monde'); const L = ids(), fond = document.createElementNS(NS, 'svg'); fond.setAttribute('aria-hidden', 'true'); hote.appendChild(fond);
  const B = L.map(id => { const v = VILLES[id], b = el('button', 'gros ville' + (id === ici ? '' : ' pale')); b.type = 'button'; b.dataset.ville = id; b.setAttribute('aria-label', v.nom + ', ' + v.pays); b.innerHTML = '<svg class="dessin" viewBox="0 0 64 64" aria-hidden="true">' + v.dessin + '</svg><svg class="drapeau" viewBox="' + v.drapeau[0] + '" aria-hidden="true">' + v.drapeau[1] + '</svg>'; b.appendChild(el('span', '', v.court || v.nom)); b.onclick = () => choisir(id); if (survol) { b.onpointerenter = b.onfocus = () => survol(id); } hote.appendChild(b); return b; });
  let T = []; lireTerres().then(t => { T = t; dessiner(); });
  function dessiner() {
    const w = hote.clientWidth, h = hote.clientHeight; if (!w || !h) return; hote.classList.toggle('serre', w * h < L.length * 84 * 92 * 1.45); const C = L.map(id => VILLES[id].centre), la0 = min(...C.map(c => c[0])), la1 = max(...C.map(c => c[0])), lo0 = min(...C.map(c => c[1])), lo1 = max(...C.map(c => c[1])), lam = (la0 + la1) / 2, k = cos(lam * PI / 180);
    const bw = B[0].offsetWidth || 76, bh = B[0].offsetHeight || 92, mx = bw * .75, my = bh * .75;      // the cities fill the middle ; never closer than 24 degrees of longitude across the screen: one must see where one is in the world
    const e = min((w - 2 * mx) / max((lo1 - lo0) * k, 1e-6), (h - 2 * my) / max(la1 - la0, 1e-6), w / (24 * k)), X = lo => w / 2 + (lo - (lo0 + lo1) / 2) * k * e, Y = la => h / 2 - (la - lam) * e;
    let d = ''; for (const r of T) { let dedans = false; const p = []; for (let i = 0; i < r.length; i += 2) { const x = X(r[i] / 10), y = Y(r[i + 1] / 10); if (x > -40 && x < w + 40 && y > -40 && y < h + 40) dedans = true; p.push(round(x * 10) / 10 + ' ' + round(y * 10) / 10); } if (dedans) d += 'M' + p.join('L') + 'Z'; }
    // the medallions: each one wants to stand on its city, none on another
    const P = C.map(c => ({ x: X(c[1]), y: Y(c[0]), ax: X(c[1]), ay: Y(c[0]) })); P.forEach((p, i) => { p.x += (i % 3 - 1) * .5; p.y -= bh * .2; });
    for (let n = 0; n < 480; n++) { for (let i = 0; i < P.length; i++) for (let j = i + 1; j < P.length; j++) { const a = P[i], b = P[j], dx = b.x - a.x, dy = b.y - a.y, ox = bw + 6 - Math.abs(dx), oy = bh + 6 - Math.abs(dy); if (ox > 0 && oy > 0) { const cy = n >= 240 && (min(a.y, b.y) <= bh / 2 + 3 || max(a.y, b.y) >= h - bh / 2 - 3), cx = n >= 240 && (min(a.x, b.x) <= bw / 2 + 3 || max(a.x, b.x) >= w - bw / 2 - 3); if (cy !== cx ? cy : ox / bw < oy / bh) { const s = (dx < 0 ? -1 : 1) * ox / 2; a.x -= s; b.x += s; } else { const s = (dy < 0 ? -1 : 1) * oy / 2; a.y -= s; b.y += s; } } } P.forEach(p => { const r = n < 240 ? .02 : 0; p.x += (p.ax - p.x) * r; p.y += (p.ay - bh * .2 - p.y) * r; p.x = min(w - bw / 2 - 2, max(bw / 2 + 2, p.x)); p.y = min(h - bh / 2 - 2, max(bh / 2 + 2, p.y)); }); }
    // what still overlaps after that (a small map, many cities) takes the nearest free place: no medallion may cover another
    let plein = false; const gene = (p, k) => P.some((q, j) => j < k && Math.abs(q.x - p.x) < bw + 2 && Math.abs(q.y - p.y) < bh + 2);
    P.forEach((p, k) => { if (!gene(p, k)) return; let m = null; for (let y = bh / 2 + 2; y <= h - bh / 2 - 2; y += 6) for (let x = bw / 2 + 2; x <= w - bw / 2 - 2; x += 6) { const d2 = (x - p.x) ** 2 + (y - p.y) ** 2; if ((!m || d2 < m[0]) && !gene({ x, y }, k)) m = [d2, x, y]; } if (m) { p.x = m[1]; p.y = m[2]; } else plein = true; });
    if (plein) { const nc = Math.floor((w - 4) / (bw + 2)), nl = Math.floor((h - 4) / (bh + 2)), pris = new Set();      // no room left that way: a plain grid, each city in the free cell nearest to its true place
      if (nc * nl >= P.length) P.forEach(p => { let m = null; for (let l = 0; l < nl; l++) for (let c = 0; c < nc; c++) { const x = (c + .5) * w / nc, y = (l + .5) * h / nl, d2 = (x - p.ax) ** 2 + (y - p.ay) ** 2; if (!pris.has(l * nc + c) && (!m || d2 < m[0])) m = [d2, x, y, l * nc + c]; } pris.add(m[3]); p.x = m[1]; p.y = m[2]; }); }
    let traits = ''; P.forEach((p, i) => { B[i].style.left = round(p.x - bw / 2) + 'px'; B[i].style.top = round(p.y - bh / 2) + 'px'; if (hypot(p.x - p.ax, p.y - p.ay) > bh * .55) traits += '<path d="M' + round(p.x) + ' ' + round(p.y) + 'L' + round(p.ax) + ' ' + round(p.ay) + '" stroke="#1d2340" stroke-width="2" stroke-dasharray="1 5" stroke-linecap="round"/><circle cx="' + round(p.ax) + '" cy="' + round(p.ay) + '" r="4.5" fill="#e2543b" stroke="#fff" stroke-width="2"/>'; });
    fond.setAttribute('viewBox', '0 0 ' + w + ' ' + h); fond.innerHTML = '<rect width="' + w + '" height="' + h + '" fill="#bfe0f2"/><path d="' + d + '" fill="#e9e2c4" stroke="#e9e2c4" stroke-width="2.4" stroke-linejoin="round"/>' + traits;
  }
  dessiner(); const ro = typeof ResizeObserver === 'function' ? new ResizeObserver(dessiner) : null; if (ro) ro.observe(hote); else addEventListener('resize', dessiner);
  return { dessiner, fin: () => { if (ro) ro.disconnect(); } };
}

// how far, in words a child can hold: « 290 km »
export const loin = (a, b) => { const d = km(a, b); return (d < 100 ? round(d) : round(d / 10) * 10) + ' km'; };

export function ouvrirMonde({ ici, choisir, titre }) {
  let s = document.getElementById('monde'); if (s) s.remove(); s = el('section'); s.id = 'monde'; s.setAttribute('role', 'dialog'); s.setAttribute('aria-modal', 'true'); s.setAttribute('aria-label', titre);
  const tete = el('div', 'tete'), x = el('button', 'croix', '×'), c = el('div'), dit = el('p'); x.type = 'button'; x.setAttribute('aria-label', 'Fermer'); tete.append(el('h2', '', titre), x); dit.setAttribute('aria-live', 'polite'); s.append(tete, c, dit); document.body.appendChild(s);
  const m = carteDuMonde(c, { ici, choisir: id => { fermer(); choisir(id); }, survol: id => { dit.textContent = id === ici ? '' : VILLES[ici].nom + ' → ' + VILLES[id].nom + ' : ' + loin(ici, id); } }), touche = e => { if (e.key === 'Escape') { e.stopPropagation(); fermer(); } }; function fermer() { m.fin(); s.remove(); removeEventListener('keydown', touche, true); } addEventListener('keydown', touche, true); x.onclick = fermer; x.focus(); return fermer;
}

/* Whose maps these are, under the street: each city says it (credit in its file) ; the two first cities keep the line of the page. */
let ligne0 = null;
export function credit(id) { const p = document.querySelector('#credit p'), t = p && p.lastChild; if (!t || t.nodeType !== 3) return; if (ligne0 === null) ligne0 = t.textContent; const c = (VILLES[id] || {}).credit; t.textContent = c ? ', Overture Maps · ' + c : ligne0; }
