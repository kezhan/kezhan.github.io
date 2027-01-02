/* Where one chooses a city: on top, one small map for each part of the world that has cities, true lands and numbered pins ; below, the cities in rows, each with its famous monument, its flag, its name and the number of its pin. One touch and one is there: nothing to read.
 * The number joins the two, as on a real map: one looks for it. Two places less than 30 km apart (Paris, La Défense) share a pin: the same number is the same spot. It holds for thirty cities ; medallions laid on the map itself covered each other from the seventh.
 *   carteDuMonde(el, { ici, choisir })   fills el ; choisir(id) is called on a touch. Under the drawing: the short name « court » of villes/ID.js when there is one, else « nom ». The button of the city one is in has no class « pale ».
 *   ouvrirMonde({ ici, choisir, titre })  the same, on the whole screen, with a cross ; returns a function that closes it.
 * The cities come from villes/liste.js ; the lands from villes/terres.js (Natural Earth, public domain), loaded only here. */
import { VILLES, ids, km } from './villes/liste.js?v=7';
const { min, max, cos, PI, hypot, round } = Math, NS = 'http://www.w3.org/2000/svg', el = (n, c, t) => { const e = document.createElement(n); if (c) e.className = c; if (t) e.textContent = t; return e; };
let terres = null; const lireTerres = () => terres || (terres = import('./villes/terres.js').then(m => m.TERRES).catch(() => []));

const PARTIES = [['Amérique', c => c[1] < -30], ['Afrique', c => c[0] < 35 && c[1] < 45], ['Europe', c => c[1] < 45], ['Asie', () => true]], partie = c => PARTIES.findIndex(q => q[1](c));
// the cities from west to east, one part of the world after the other, and the number of the pin of each
function ranger() {
  const L = ids().map(id => ({ id, c: VILLES[id].centre, p: partie(VILLES[id].centre) })).sort((a, b) => a.p - b.p || a.c[1] - b.c[1]), pins = [];
  L.forEach(v => { let q = pins.find(q => km(q.id, v.id) < 30); if (!q) pins.push(q = { id: v.id, c: v.c, p: v.p, n: pins.length + 1 }); v.pin = q; });
  return { L: L.sort((a, b) => a.pin.n - b.pin.n), pins };
}
export function carteDuMonde(hote, { ici, choisir, survol }) {
  hote.textContent = ''; hote.classList.add('monde'); const { L, pins } = ranger(), cartes = el('div', 'cartes'), rangs = el('div', 'rangs'); hote.append(cartes, rangs); let vise = null;
  const M = [...new Set(pins.map(q => q.p))].map(p => { const d = el('div', 'region'), svg = document.createElementNS(NS, 'svg'); svg.setAttribute('aria-hidden', 'true'); d.append(svg, el('b', '', PARTIES[p][0])); cartes.appendChild(d); return { svg, d, pins: pins.filter(q => q.p === p) }; });
  L.forEach(({ id, pin }) => { const v = VILLES[id], b = el('button', 'gros ville' + (id === ici ? '' : ' pale')); b.type = 'button'; b.dataset.ville = id; b.setAttribute('aria-label', v.nom); b.innerHTML = '<svg class="dessin" viewBox="0 0 64 64" aria-hidden="true">' + v.dessin + '</svg><svg class="drapeau" viewBox="' + v.drapeau[0] + '" aria-hidden="true">' + v.drapeau[1] + '</svg>'; const n = el('i', 'num', pin.n); n.setAttribute('aria-hidden', 'true'); b.append(n, el('span', '', v.court || v.nom)); b.onclick = () => choisir(id);
    b.onpointerenter = b.onfocus = () => { vise = pin; dessiner(); if (survol) survol(id); }; b.onpointerleave = b.onblur = () => { vise = null; dessiner(); }; rangs.appendChild(b); });
  // the same cities on the globe: pull a thread from here to another one (jeu-zoom) ; « La ville », there, comes back to where one was
  const fil = el('a', 'versFil'); fil.href = '../jeu-zoom/?a=terre&de=' + ici + '&fil=1'; fil.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true"><circle cx="12" cy="12" r="9.500" fill="#8fc0dc" stroke="currentColor" stroke-width="2"/><path d="M5 8c3-1 5 0 6 2s-1 3-2 5-3 0-4-3zM14 14c2-1 4 0 4 2l-3 3z" fill="#2f8f5b"/><path d="M7 15C9 8 13 6 17 9" fill="none" stroke="#e2543b" stroke-width="2.600" stroke-linecap="round"/></svg>'; fil.append(el('span', '', 'Tendre un fil sur la Terre')); fil.onclick = () => { try { sessionStorage.setItem('ville-retour', '1'); } catch (e) { /* no way back kept */ } }; hote.append(fil);
  let T = []; lireTerres().then(t => { T = t; dessiner(); }); const moi = (L.find(v => v.id === ici) || {}).pin;
  function dessiner() { M.forEach(m => {
    const w = m.svg.clientWidth, h = m.svg.clientHeight; if (!w || !h) return; const C = m.pins.map(q => q.c), la0 = min(...C.map(c => c[0])), la1 = max(...C.map(c => c[0])), lo0 = min(...C.map(c => c[1])), lo1 = max(...C.map(c => c[1])), lam = (la0 + la1) / 2, k = cos(lam * PI / 180), R = 11;
    const e = min((w - 4 * R) / max((lo1 - lo0) * k, 1e-6), (h - 4 * R) / max(la1 - la0, 1e-6), w / (24 * k)), X = lo => w / 2 + (lo - (lo0 + lo1) / 2) * k * e, Y = la => h / 2 - (la - lam) * e;
    let d = ''; for (const r of T) { let dedans = false; const p = []; for (let i = 0; i < r.length; i += 2) { const x = X(r[i] / 10), y = Y(r[i + 1] / 10); if (x > -40 && x < w + 40 && y > -40 && y < h + 40) dedans = true; p.push(round(x * 10) / 10 + ' ' + round(y * 10) / 10); } if (dedans) d += 'M' + p.join('L') + 'Z'; }
    // two pins that touch move apart a little, no more: a pin stays on its city
    const P = m.pins.map((q, i) => ({ q, x: X(q.c[1]) + i * .01, y: Y(q.c[0]) })); for (let n = 0; n < 30; n++) for (let i = 0; i < P.length; i++) for (let j = i + 1; j < P.length; j++) { const a = P[i], b = P[j], dx = b.x - a.x, dy = b.y - a.y, l = hypot(dx, dy) || .01, o = 2 * R + 1 - l; if (o > 0) { const s = o / 2 / l; a.x -= dx * s; a.y -= dy * s; b.x += dx * s; b.y += dy * s; } } P.sort((a, b) => (a.q === vise) - (b.q === vise));
    // the name of the part of the world goes to the first corner where it hides no pin
    const b = m.svg.parentNode.querySelector('b'); if (b) { const lb = b.offsetWidth, hb = b.offsetHeight, coins = [[0, 1], [1, 1], [0, 0], [1, 0]], couvre = ([dr, bas]) => { const x0 = dr ? w - 6 - lb : 6, y0 = bas ? h - 5 - hb : 5; return P.filter(p => p.x > x0 - R - 2 && p.x < x0 + lb + R + 2 && p.y > y0 - R - 2 && p.y < y0 + hb + R + 2).length; }, c = coins.map((q, i) => [couvre(q), i, q]).sort((a, b) => a[0] - b[0] || a[1] - b[1])[0][2]; b.style.left = c[0] ? 'auto' : '6px'; b.style.right = c[0] ? '6px' : 'auto'; b.style.bottom = c[1] ? '5px' : 'auto'; b.style.top = c[1] ? 'auto' : '5px'; }
    m.svg.setAttribute('viewBox', '0 0 ' + w + ' ' + h); m.svg.innerHTML = '<rect width="' + w + '" height="' + h + '" fill="#bfe0f2"/><path d="' + d + '" fill="#e9e2c4" stroke="#c9bf9a" stroke-width="1" stroke-linejoin="round"/>' + P.map(p => '<g transform="translate(' + round(p.x * 10) / 10 + ' ' + round(p.y * 10) / 10 + ')' + (p.q === vise ? ' scale(1.35)' : '') + '"><circle r="' + R + '" fill="' + (p.q === moi ? '#f0b429' : '#fff') + '" stroke="#1d2340" stroke-width="2.5"/><text y="4.6" text-anchor="middle" font-size="13" font-weight="800" fill="#1d2340">' + p.q.n + '</text></g>').join('');
  }); }
  dessiner(); const ro = typeof ResizeObserver === 'function' ? new ResizeObserver(dessiner) : null; if (ro) ro.observe(cartes); else addEventListener('resize', dessiner);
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
