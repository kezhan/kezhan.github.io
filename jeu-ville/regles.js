/* The rules of the open city, without any drawing: which crossing has traffic lights, a stop or a give-way sign, when a light is green, and what a driver has just done wrong.
 * Tested alone, in both cities, by outils/regles.js. The posts are drawn by decor.js, the words are in lecons.js, conduite.js puts them together.
 *   const C = carrefours(R, S) ; C.arrivees: every way to arrive at a crossing ; couleur(a, t): 'vert' | 'orange' | 'rouge' ; const g = gendarme(C) ; g.pas(dt, t, moi, autos)
 * What is true: the crossings that have lights, the one-way streets and the speed limits come from the map. The map gives almost no stop and give-way sign: those are ours (arrivee.vrai says which). */
import { ligne, ecart, borne } from './code.js?v=2'; import { cote as COTE_RUE } from './cote.js?v=1';
const { min, max, abs, hypot, sin, cos, atan2, round, PI } = Math;
export const VERT = 9, ORANGE = 2.5, TOUS = 1.3, TOUR = 2 * (VERT + ORANGE + TOUS);
export const CONTROLE = { feu: 1, stop: 1, cedez: 1 };

export function carrefours(R, S) {
  const { N, rues, v } = R, D = R.donnees || {}, roule = r => r.l >= 5, pere = new Map(), chef = k => { while (pere.get(k) !== k) k = pere.get(k); return k; };
  for (const k of N.keys()) pere.set(k, k); const cle = p => round(p[0]) + ' ' + round(p[1]);
  rues.forEach(r => { if (roule(r) && r.L < 18) pere.set(chef(cle(r.p[0])), chef(cle(r.p[r.p.length - 1]))); });      // a boulevard with two carriageways is one crossing, not four
  const groupes = new Map(); for (const [k, l] of N) { const c = chef(k); if (!groupes.has(c)) groupes.set(c, { n: [], sorties: [] }); const g = groupes.get(c), p = k.split(' ').map(Number); g.n.push(p); l.forEach(([i, s]) => { const r = rues[i]; if (roule(r) && !(r.L < 18 && chef(cle(r.p[0])) === chef(cle(r.p[r.p.length - 1])))) g.sorties.push([i, s, p]); }); }
  const cote = (a, l) => { const k0 = COTE_RUE.bord(a[2]), kerb = (g, loin) => { for (let e = max(1.6, l * .3); e < loin; e += .3) if (S.case_(a[0] + g * k0[0] * e, a[1] + g * k0[1] * e) !== 2) return e; return 0; };      /* a sign never stands out in the roadway: where the asphalt is wider than the street says, the kerb of the other side, then a kerb further away */
    let g = 1, e = kerb(1, l / 2 + 5); if (!e) { if (e = kerb(-1, l / 2 + 5)) g = -1; else if (!(e = kerb(1, 26))) { if (e = kerb(-1, 26)) g = -1; else e = l / 2 + 5; } } const k = [k0[0] * g, k0[1] * g];
    e += .45; for (let n = 0; n < 14 && S.case_(a[0] + k[0] * e, a[1] + k[1] * e) % 4 === 0; n++) e -= .4; return [a[0] + k[0] * e, a[1] + k[1] * e, a[2]]; }, dedans = p => abs(p[0]) < v.W - 14 && abs(p[1]) < v.H - 14;
  const arrivees = [], entrees = [], limites = [], places = []; let num = 0;
  for (const g of groupes.values()) {
    if (new Set(g.sorties.map(q => q[0])).size < 2 || !g.n.every(dedans)) continue; const x = g.n.reduce((s, p) => s + p[0], 0) / g.n.length, z = g.n.reduce((s, p) => s + p[1], 0) / g.n.length, vrais = (D.feux || []).filter(f => g.n.some(p => hypot(p[0] - f[0], p[1] - f[1]) < 24)), lie = g.sorties.length > 2, c = { x, z, num, feu: vrais.length > 0, arrivees: [] };
    const cap = (i, s) => { const r = rues[i], a = r.li.a(s > 0 ? min(8, r.L / 2) : r.L - min(8, r.L / 2)); return s > 0 ? a[2] : a[2] + PI; };      // the way one looks when leaving
    for (const [i, s] of g.sorties) {
      const r = rues[i], ici = cap(i, s), autres = g.sorties.filter(q => q[0] !== i), travers = autres.filter(q => abs(sin(cap(q[0], q[1]) - ici)) > .5), demi = max(2.5, ...travers.map(q => rues[q[0]].l / 2)); let retrait = min(max(4.5, demi + 2.8), r.L * .45);
      v.zebres.map(q => r.li.proj(q[0], q[1])).filter(m => m.e <= r.l * .5 + 1 && m.s >= 0 && m.s <= r.L).map(m => (s > 0 ? m.s : r.L - m.s) + 2.8).sort((p, q) => p - q).forEach(e => { if (e > retrait - 3 && e < retrait + 9 && e < r.L * .6) retrait = max(retrait, e); });      // always before the crossing, the nearest first
      const vers = (d, k) => { const a = r.li.a(k > 0 ? d : r.L - d); return [a[0], a[1], k > 0 ? a[2] : a[2] + PI]; };
      if (r.L > 14 && lie && !R.permis(i, s)) { const a = vers(min(retrait + 1, r.L / 2), s); entrees.push({ i, s, signe: cote(a, r.l), vrai: true }); }
      if (r.L > 24 && R.permis(i, s) && r.v && lie && autres.some(q => R.permis(q[0], -q[1]) && rues[q[0]].v && rues[q[0]].v !== r.v)) { const a = vers(min(retrait + 5, r.L / 2), s); limites.push({ i, s, v: r.v, signe: cote(a, r.l), vrai: true }); }
      if (r.L < 16 || !R.permis(i, -s)) continue; const m = vers(retrait, s), a = [m[0], m[1], m[2] + PI], pres = l => (l || []).some(f => hypot(f[0] - a[0], f[1] - a[1]) < 13);
      let quoi = '', vrai = false; if (c.feu) { quoi = 'feu'; vrai = true; } else if (lie && pres(D.stops)) { quoi = 'stop'; vrai = true; } else if (lie && pres(D.cedez)) { quoi = 'cedez'; vrai = true; } else if (g.sorties.length > 2 && travers.length > 1 && max(...travers.map(q => rues[q[0]].l)) >= r.l + 2) quoi = (i + num) % 3 ? 'cedez' : 'stop';
      if (!quoi) continue; const o = { i, s: -s, quoi, vrai, L: r.L, ligne: r.L - retrait, x: a[0], z: a[1], cap: a[2], l: r.l, double: !r.s, signe: cote(a, r.l), c, groupe: 0 }; c.arrivees.push(o); arrivees.push(o);
    }
    if (c.feu && c.arrivees.length) { const base = c.arrivees[0].cap; c.arrivees.forEach(a => { a.groupe = abs(sin(a.cap - base)) > .7 ? 1 : 0; }); } if (c.arrivees.length) { places.push(c); num++; }
  }
  const par = new Map(); arrivees.forEach(a => par.set(a.i + ' ' + a.s, a)); return { arrivees, entrees, limites, places, par };
}

/* The colour of a light: one axis, then the other, with a moment when all are red. */
export function couleur(a, t) { const u = phase(a, t); return u < VERT ? 'vert' : u < VERT + ORANGE ? 'orange' : 'rouge'; }

/* The other cars. How many metres they may still drive (99: go), for a car of street i, direction d, at s metres from the first point. */
export function arret(C, i, d, s, t) {
  const a = C.par.get(i + ' ' + d); if (!a) return 99; const r = a.ligne - (d > 0 ? s : a.L - s) - 2.2; if (r < -1.2 || r > 40) return 99; if (a.quoi !== 'feu') return r + 2.2 < 12 ? max(r, 0) + 2 : 99; const c = couleur(a, t); return c === 'vert' || c === 'orange' && r < 7 ? 99 : max(0, r);
}

/* The crossings for people on foot. a, b: where one waits, on each side ; d: the way across, from a to b ; feu: the light of the cars it goes with, or null ; poteaux: where the two posts stand, each facing the other side.
 * A person walks when the cars of that street have the red, and the green ends early enough for everybody to reach the other side. */
export const MARCHE = { debut: VERT + ORANGE + TOUS, fin: TOUR - 5.5 };
export function passages(C, S, zebres) {
  const L = [], bon = (x, z) => { const c = S.case_(x, z); return (c === 1 || c === 3) && S.passe(x, z, undefined, x, z, .2); };
  for (const [x, z, a, l] of zebres) {
    const u = [cos(a), sin(a)], n = [-u[1], u[0]], m = l * 5, bout = (s, k, d0 = .6) => { for (let e = max(1, m - 2.5); e < m + 8.5; e += .25) { const X = x + n[0] * s * e + u[0] * k, Z = z + n[1] * s * e + u[1] * k; if (S.case_(X, Z) !== 2 && bon(X + n[0] * s * d0, Z + n[1] * s * d0)) return [X + n[0] * s * d0, Z + n[1] * s * d0]; } return null; };
    const A = bout(-1, 0), B = bout(1, 0); if (!A || !B) continue; let feu = null, pres = 99, loin = 0;
    for (const q of C.arrivees) { if (q.quoi !== 'feu') continue; const f = [sin(q.cap), cos(q.cap)], X = x - q.x, Z = z - q.z, e = X * f[0] + Z * f[1], w = abs(X * f[1] - Z * f[0]); if (abs(u[0] * f[0] + u[1] * f[1]) > .8 && w < q.l / 2 + 1 && e > 0 && e < 7 && e < pres) { pres = e; feu = q; } }
    if (!feu) for (const c of C.places) { const d = hypot(c.x - x, c.z - z); if (!c.feu || d > 26 || d > pres) continue; const q = c.arrivees.filter(q => abs(u[0] * sin(q.cap) + u[1] * cos(q.cap)) > .7)[0]; if (q) { pres = d; feu = q; } }      // the street leaves the crossroads: its people walk with those of the street in front
    if (feu) loin = (x - feu.c.x) * u[0] + (z - feu.c.z) * u[1] > 0 ? 1 : -1; const poteaux = !feu ? [] : [-1, 1].map(s => { for (const k of [2.35, 2.9, -2.35, -2.9, 1.9, -1.9]) { const p = bout(s, k * loin, .35); if (p && hypot(p[0] - (s < 0 ? A : B)[0], p[1] - (s < 0 ? A : B)[1]) < 4.5) return [p[0], p[1], atan2(-n[0] * s, -n[1] * s)]; } return null; }).filter(Boolean);
    const d = hypot(B[0] - A[0], B[1] - A[1]); L.push({ x, z, a: A, b: B, L: d, d: [(B[0] - A[0]) / d, (B[1] - A[1]) / d], feu, poteaux });
  }
  const sur = (x, z, marge = 0) => { for (const p of L) { const X = x - p.a[0], Z = z - p.a[1]; if (abs(X) > 45 || abs(Z) > 45) continue; const e = X * p.d[0] + Z * p.d[1]; if (e > .45 - marge && e < p.L - .45 + marge && abs(X * p.d[1] - Z * p.d[0]) < 1.9) return p; } return null; };
  return { liste: L, sur };
}
const phase = (a, t) => (t + a.c.num * 5.3 + a.groupe * TOUR / 2) % TOUR;
/* vert: may one start walking ; reste: how many seconds until it changes */
export function bonhomme(p, t) { if (!p.feu) return { vert: true, reste: 99, libre: true }; const u = phase(p.feu, t), vert = u >= MARCHE.debut && u < MARCHE.fin; return { vert, reste: vert ? MARCHE.fin - u : (MARCHE.debut - u + TOUR) % TOUR, depuis: u - MARCHE.debut }; }

/* Who drives in the city is seen by one judge, the same for all. moi: { x, z, cap, v }. autos: [{ x, z, cap, v }].
 * pas() returns { devant: the crossing in front, reste: metres to its line, couleur } and, when the line is crossed wrongly, { faute: 'feu' | 'stop' | 'cedez' } */
export function gendarme(C) {
  const memo = new Map(); let dedans = null, reste = 0; return { pas(dt, t, moi, autos = []) {
    const r = {}; let mieux = 60; reste -= dt; if (reste < 0) dedans = null; for (const a of C.arrivees) {
      const dx = moi.x - a.x, dz = moi.z - a.z; if (abs(dx) > 45 || abs(dz) > 45) { if (memo.size) memo.delete(a); continue; } const f = [sin(a.cap), cos(a.cap)], u = dx * f[0] + dz * f[1] + 1.9, e = (dz * f[0] - dx * f[1]) * COTE_RUE.k, face = cos(moi.cap - a.cap), large = e > (a.double ? -.9 : -a.l / 2 - .8) && e < a.l / 2 + 1.2;
      if (!large || face < .6) { memo.delete(a); continue; } let m = memo.get(a); if (!m) memo.set(a, m = { u, lent: 99 }); if (u < -9) m.lent = 99; else if (u < .7) m.lent = min(m.lent, abs(moi.v)); const c = a.quoi === 'feu' ? couleur(a, t) : '';
      if (a.c !== dedans && u <= .7 && u > -40 && -u < mieux) { mieux = -u; r.devant = a; r.reste = max(0, -u); r.couleur = c; r.arrete = m.lent < .35; }
      if (m.u <= .7 && u > .7 && moi.v > .4 && a.c !== dedans) {      // the front of the car goes over the line. Then one leaves the crossing in peace: its other lines do not count
        r.passe = a; dedans = a.c; reste = 7; if (a.quoi === 'feu' && c === 'rouge') r.faute = 'feu'; if (a.quoi === 'stop' && m.lent >= .35) r.faute = 'stop';
        if (a.quoi === 'cedez' && moi.v > 2.2 && autos.some(q => { const X = a.c.x - q.x, Z = a.c.z - q.z, d = hypot(X, Z); return d < 17 && d > 3 && q.v > 2 && abs(sin(q.cap - a.cap)) > .5 && (X * sin(q.cap) + Z * cos(q.cap)) / d > .6; })) r.faute = 'cedez';
      } m.u = u;
    } return r; } };
}

/* Where the rules count: everywhere, only in the districts around the car stations, or nowhere. */
export const ZONES = ['partout', 'quartiers', 'jamais'], RAYON = 130;
export const compte = (zone, st, x, z) => zone === 'jamais' ? false : zone !== 'quartiers' || st.some(p => hypot(p.x - x, p.z - z) < RAYON);
