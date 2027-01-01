/* The highway code in the open city, without any drawing: the cars and their prices, the real streets as a network, the place of each lesson, what happens there and who is judged how.
 * Tested alone, in both cities, by outils/code.js. The screen is in conduite.js, the words in lecons.js.
 *   const R = reseau(v, donnees) ; sites(R, S) ; stations(R, S) ; itineraire(R, a, b) ; const s = scene('stop', site, 'fr') ; s.pas(dt, moi)
 * moi = { s: metres along the way of the lesson (middle of the car), d: metres beside it, towards the kerb of one's side (to the right where one drives on the right), v: m/s, cl: 'g' | 'd' | '' }
 * The side of the road is asked to cote.js, never written here. */
import { cote as COTE_RUE } from './cote.js?v=1';
const { min, max, abs, hypot, atan2, sin, cos, round, floor, PI, sqrt } = Math;
export const borne = (x, a, b) => min(b, max(a, x)), ecart = (a, b) => atan2(sin(b - a), cos(b - a)), KMH = 3.6;

// ---------- the cars: v the fastest (m/s), a how it starts, f how it brakes, l how it slows when nobody pushes, t how it turns, L half its length, w half its width. prix and gage: points
export const VEHICULES = {
  ecole: { prix: 0, gage: 0, v: 50 / KMH, a: 3.2, f: 7, l: 1.8, t: 1, L: 1.9, w: .85, c: '#f6c21c' },
  petite: { prix: 2, gage: 5, v: 50 / KMH, a: 3.6, f: 7.2, l: 1.8, t: 1.15, L: 1.9, w: .85, c: '#e2543b' },
  electrique: { prix: 3, gage: 5, v: 50 / KMH, a: 5.2, f: 7.2, l: 3.6, t: 1, L: 1.9, w: .85, c: '#2f8fd0' },
  camionnette: { prix: 3, gage: 5, v: 50 / KMH, a: 2.1, f: 5.4, l: 1.3, t: .72, L: 2.3, w: .95, c: '#f3efe4' },
  velo: { prix: 1, gage: 3, v: 20 / KMH, a: 1.8, f: 4, l: .9, t: 1.5, L: .9, w: .3, c: '#3fa66a' }
};
export const freinage = (v, f) => v * v / 2 / f;      // metres to stop: twice as fast, four times as long

/* What a ride costs. libre: the points the child can really spend (null: no player). The first ride is free, whatever the car. Never more than what one has: then the driving-school car, which is free. */
export function tarif(genre, libre, premiere) {
  const c = VEHICULES[genre], gratuit = !c.prix || premiere; if (gratuit) return { prix: 0, gage: 0, ok: libre !== null || !c.prix, manque: 0, premiere: !!(premiere && c.prix) };
  if (libre === null) return { prix: c.prix, gage: c.gage, ok: false, manque: c.prix + c.gage }; const manque = max(0, c.prix + c.gage - libre); return { prix: c.prix, gage: c.gage, ok: !manque, manque, pendant: libre - c.prix - c.gage, apres: libre - c.prix };
}

/* The careful driver's notebook: a mistake is made up for by RATTRAPE metres of good driving, or by the same lesson done well. What is still there on the way back is kept from the deposit, GARDE points at most. */
export const RATTRAPE = 150, GARDE = 3;
export function carnet(depart) {
  const o = { fautes: (depart || []).slice(0, 9), bien: 0, faute(id) { o.fautes.push(id); o.bien = 0; }, roule(m) { if (!o.fautes.length) return false; o.bien += m; if (o.bien < RATTRAPE) return false; o.bien = 0; o.fautes.shift(); return true; }, reussi(id) { const n = o.fautes.length; o.fautes = o.fautes.filter(f => f !== id); return n > o.fautes.length; }, garde: gage => min(gage, GARDE, o.fautes.length) }; return o;
}

// ---------- a way: points, metres along it, metres beside it
export function ligne(p) {
  const d = [0]; for (let i = 1; i < p.length; i++) d.push(d[i - 1] + hypot(p[i][0] - p[i - 1][0], p[i][1] - p[i - 1][1])); const L = d[d.length - 1];
  function a(s) { let k = 1, b = p.length - 1; while (k < b) { const m = (k + b) >> 1; if (d[m] < s) k = m + 1; else b = m; } const q = p[k - 1], r = p[k], t = (s - d[k - 1]) / (d[k] - d[k - 1] || 1); return [q[0] + (r[0] - q[0]) * t, q[1] + (r[1] - q[1]) * t, atan2(r[0] - q[0], r[1] - q[1])]; }      // before the start and after the end: straight on
  function proj(x, z, pres) { let m = null; for (let i = 1; i < p.length; i++) { if (pres !== undefined && (d[i] < pres - 18 || d[i - 1] > pres + 18)) continue; const q = p[i - 1], u = [p[i][0] - q[0], p[i][1] - q[1]], n = hypot(...u) || 1, w = [x - q[0], z - q[1]]; let t = (w[0] * u[0] + w[1] * u[1]) / n; t = borne(t, i === 1 ? -99 : 0, i === p.length - 1 ? 1e4 : n); const e = hypot(w[0] - u[0] / n * t, w[1] - u[1] / n * t); if (!m || e < m.e) m = { s: d[i - 1] + t, d: (w[1] * u[0] - w[0] * u[1]) / n, e }; } return m || proj(x, z); }
  return { p, L, a, proj };
}
const droite = c => COTE_RUE.bord(c);      // the kerb side of somebody who looks towards c: their right hand where one drives on the right, their left hand where one drives on the left
const resserrer = (p, pas) => { const l = ligne(p), n = max(1, round(l.L / pas)), r = []; for (let i = 0; i <= n; i++) { const q = l.a(l.L * i / n); r.push([q[0], q[1]]); } return r; };
// from the middle of the streets to the lane of one's side (cote.js): corners rounded, every two metres. p: [x, z, width of the street]
export function voie(p) {
  const l = ligne(p), larg = s => { let k = 1; while (k < p.length - 1 && s > hyp(p, k)) k++; return p[k][2] || 6; }; const cum = [0]; for (let i = 1; i < p.length; i++) cum.push(cum[i - 1] + hypot(p[i][0] - p[i - 1][0], p[i][1] - p[i - 1][1])); function hyp(_, k) { return cum[k]; }
  let r = []; const n = max(2, round(l.L / 2)); for (let i = 0; i <= n; i++) { const s = l.L * i / n, a = l.a(max(0, s - 3)), b = l.a(min(l.L, s + 3)), c = atan2(b[0] - a[0], b[1] - a[1]), k = droite(c), q = l.a(s), e = min(larg(s) * .24, 2.2); r.push([q[0] + k[0] * e, q[1] + k[1] * e]); }
  for (let t = 0; t < 2; t++) r = r.map((q, i) => i && i < r.length - 1 ? [(r[i - 1][0] + 2 * q[0] + r[i + 1][0]) / 4, (r[i - 1][1] + 2 * q[1] + r[i + 1][1]) / 4] : q); return ligne(r);
}

// ---------- the streets as a network. donnees: villes/ID-code.json, the real speed limits and one-way streets
export function reseau(v, donnees = {}) {
  const N = new Map(), cle = p => round(p[0]) + ' ' + round(p[1]), rues = v.rues.map((r, i) => { const l = ligne(r.p); return { i, n: r.n, l: /souterrain|tunnel/i.test(r.n || '') ? 0 : r.l, p: r.p, L: l.L, li: l, v: (donnees.v || [])[i] || 0, s: (donnees.s || [])[i] || 0 }; });
  rues.forEach(r => [[0, 1], [r.p.length - 1, -1]].forEach(([k, s]) => { const c = cle(r.p[k]); if (!N.has(c)) N.set(c, []); N.get(c).push([r.i, s]); }));      // [street, the direction in which one leaves the crossing]
  const permis = (i, s) => !rues[i].s || rues[i].s === s, bout = (i, s) => { const r = rues[i]; return cle(r.p[s > 0 ? r.p.length - 1 : 0]); }, sorties = (i, s) => (N.get(bout(i, s)) || []).filter(q => q[0] !== i), sens = (i, s) => { const r = rues[i]; return s > 0 ? r.p : r.p.slice().reverse(); };
  const part = (i, s) => { const p = resserrer(sens(i, s), 3), q = p[min(3, p.length - 1)]; return atan2(q[0] - p[0][0], q[1] - p[0][1]); }, arrive = (i, s) => { const p = resserrer(sens(i, s), 3), n = p.length - 1, q = p[max(0, n - 3)]; return atan2(p[n][0] - q[0], p[n][1] - q[1]); };
  // straight on for L metres from the start of street i ; envers: walked backwards, to find where one comes from
  function suivre(i, s, L, o = {}) { let p = [], l = 0, vus = new Set(), rs = []; for (;;) { const r = rues[i]; if (r.l < (o.lmin || 5) || vus.has(i)) break; vus.add(i); rs.push([i, s]); sens(i, s).forEach((q, k) => { if (p.length && !k) return; p.push([q[0], q[1], r.l]); }); l += r.L; if (l >= L) break; const c = arrive(i, s), suite = sorties(i, s).filter(q => (o.envers ? permis(q[0], -q[1]) : permis(...q)) && !vus.has(q[0]) && rues[q[0]].l >= (o.lmin || 5)).map(q => [abs(ecart(c, part(...q))), q]).filter(q => q[0] < (o.dmax || .6)).sort((a, b) => a[0] - b[0])[0]; if (!suite) break; [i, s] = suite[1]; } return { p, L: l, rues: rs }; }
  const couper = (p, a, b) => { const l = ligne(p), r = [[...l.a(a).slice(0, 2), 0]]; let d = 0; p.forEach((q, i) => { if (i) d += hypot(q[0] - p[i - 1][0], q[1] - p[i - 1][1]); if (d > a + .5 && d < b - .5) r.push(q); }); r.push([...l.a(b).slice(0, 2), 0]); d = 0; let k = 1; r.forEach(q => { if (!q[2]) { const m = ligne(p).proj(q[0], q[1]).s; let c = 0; for (k = 1; k < p.length - 1; k++) { c += hypot(p[k][0] - p[k - 1][0], p[k][1] - p[k - 1][1]); if (c >= m) break; } q[2] = p[k][2]; } }); return r; };
  const proche = (x, z, f) => { let m = null; for (const r of rues) { if (typeof f === 'function' && !f(r)) continue; const q = r.li.proj(x, z); if (q.s < -1 || q.s > r.L + 1) { const e = min(hypot(r.p[0][0] - x, r.p[0][1] - z), hypot(r.p[r.p.length - 1][0] - x, r.p[r.p.length - 1][1] - z)); q.e = max(q.e, e); } if (!m || q.e < m.e) m = { r, e: q.e, s: borne(q.s, 0, r.L), d: q.d }; } return m; };
  return { v, rues, N, permis, sorties, sens, part, arrive, suivre, couper, proche, bout, donnees };
}

// can a car go along this lane? never on a bridge or under it, never out of the city, never too steep
function roulable(R, S, l, pente = .13) {
  const { W, H } = R.v; let q = null; for (let s = 0; s <= l.L; s += 1.5) { const a = l.a(s); if (abs(a[0]) > W - 14 || abs(a[1]) > H - 14 || S.haut(a[0], a[1]) - S.terre(a[0], a[1]) > .3) return false; if (q && !S.passe(q[0], q[1], undefined, a[0], a[1], .95, 1)) return false; if (q && s % 9 < 1.5) { const b = l.a(max(0, s - 9)), d = min(s, 9); if (d > 4 && abs(S.terre(a[0], a[1]) - S.terre(b[0], b[1])) / d > pente) return false; } q = a; } return true;
}

/* Where each lesson happens. For each: { voie the lane, ligne where to stop, fin where it is won, signe [x, z, towards], vrai is the sign really there, autre the way of the other one, conflit where both ways meet, nom of the street } */
export function sites(R, S) {
  const { v, rues, N } = R, D = v.depart, r = {}, pris = [], vraisFeux = R.donnees.feux || [], loinFeux = (q, d) => vraisFeux.every(f => hypot(f[0] - q[0], f[1] - q[1]) > d);
  const cote = (l, s, w) => { const a = l.a(s), k = droite(a[2]); let e = 1.6; for (; e < w; e += .3) if (S.case_(a[0] + k[0] * e, a[1] + k[1] * e) !== 2) break; e += .45; return [a[0] + k[0] * e, a[1] + k[1] * e, a[2]]; };
  const poser = (id, l) => { l.forEach(o => { const q = o.voie.a(o.ligne || 0); o.note = hypot(q[0] - D[0], q[1] - D[1]) + (o.malus || 0); }); l.sort((a, b) => a.note - b.note); for (const loin of [55, 25, 0]) for (const o of l) { const q = o.voie.a(o.ligne || 0); if (pris.some(p => hypot(p[0] - q[0], p[1] - q[1]) < loin)) continue; if (!roulable(R, S, o.voie, o.pente) || o.autre && !roulable(R, S, o.autre) || !vide(o)) continue; pris.push(q); o.nom = o.nom || ''; r[id] = o; return; } };
  const vide = o => { const a = o.voie.a(0); return hypot(a[0] - v.portail[0], a[1] - v.portail[1]) > 6; };
  // all the ways to arrive at a crossing: 70 m before, straight on after
  const arrivees = []; rues.forEach(q => [1, -1].forEach(s => { if (!R.permis(q.i, s) || q.l < 6) return; const n = N.get(R.bout(q.i, s)); if (!n || n.length < 3) return; const av = R.suivre(q.i, -s, 72, { envers: true }); if (av.L < 58) return; const avant = R.couper(av.p, 0, min(av.L, 72)).reverse(), c = R.arrive(q.i, s), P = avant[avant.length - 1]; if (hypot(P[0] - D[0], P[1] - D[1]) > 620) return; arrivees.push({ q, s, avant, La: min(av.L, 72), c, P, branches: R.sorties(q.i, s).map(b => ({ b, a: ecart(c, R.part(...b)), peut: R.permis(...b), vient: R.permis(b[0], -b[1]), l: rues[b[0]].l, r: rues[b[0]] })) }); }));
  const devant = (b, L, o) => { const f = R.suivre(b.b[0], b.b[1], L, Object.assign({ dmax: .9 }, o)); return f.L < L * .7 ? null : R.couper(f.p, 0, min(L, f.L)); }, joindre = (a, b) => a.concat(b.slice(1));
  // crossings where somebody comes from the kerb side. a: right is negative (z goes south) ; G turns it so that the kerb side is negative on both sides of the road
  const G = COTE_RUE.k, croix = arrivees.map(A => { const tout = A.branches.filter(b => b.peut && abs(b.a) < .5).sort((a, b) => abs(a.a) - abs(b.a))[0], venue = A.branches.filter(b => b.vient && b.l >= 6 && b.a * G < -.9 && b.a * G > -2.2)[0]; if (!tout || !venue) return null; const f = devant(tout, 42), ar = R.suivre(...venue.b, 46, { envers: true }); if (!f || ar.L < 34) return null; const suite = A.branches.filter(b => b !== venue && b !== tout && b.peut && b.a * G > .7)[0] || tout, g = devant(suite, 30); if (!g) return null;
    const l = voie(joindre(A.avant, f)), au = voie(joindre(R.couper(ar.p, 0, min(ar.L, 46)).reverse(), g)), J = l.proj(A.P[0], A.P[1]).s; let conflit = null; for (let s = 5; s < au.L && conflit === null; s += .5) { const p = au.a(s), k = l.proj(p[0], p[1]); if (k.e < 1.9 && k.s > J - 12) conflit = s; } if (conflit === null || conflit < 22) return null; const li = J - venue.l / 2 - 2; if (li < 40) return null; const mois = l.proj(...au.a(conflit).slice(0, 2)).s; if (mois < li + 1.5) return null;
    return { voie: l, ligne: li, fin: min(l.L - 2, J + venue.l / 2 + 14), autre: au, conflit, nom: A.q.n, P: A.P, signe: cote(l, li - .5, A.q.l), feux: !loinFeux(A.P, 22), l: A.q.l }; }).filter(Boolean);
  // 1. the lights: where a real one stands, if one can drive there
  poser('feu', arrivees.flatMap(A => { const tout = A.branches.filter(b => b.peut && abs(b.a) < .6).sort((a, b) => abs(a.a) - abs(b.a))[0], f = tout && devant(tout, 40); if (!f) return []; const l = voie(joindre(A.avant, f)), F = vraisFeux.map(q => [q, l.proj(...q)]).filter(([, k]) => k.e < 6 && k.s > 42 && k.s < A.La + 2).sort((a, b) => a[1].e - b[1].e)[0]; if (!F) return []; const li = min(F[1].s, l.proj(A.P[0], A.P[1]).s - 4); return [{ voie: l, ligne: li, fin: min(l.L - 2, li + 30), signe: cote(l, li + .3, A.q.l), nom: A.q.n, vrai: true }]; }));
  const calmes = croix.filter(o => !o.feux);
  poser('stop', calmes.map(o => ({ ...o }))); poser('cedez', calmes.map(o => ({ ...o }))); poser('droite', calmes.map(o => ({ ...o, malus: (R.proche(o.P[0], o.P[1]).r.v || 50) > 30 ? 150 : 0 })));
  // 2. one way: a street that is really one way, against us
  poser('sens', arrivees.flatMap(A => { const non = A.branches.filter(b => !b.peut && b.l >= 6 && abs(b.a) < 2).sort((a, b) => abs(a.a) - abs(b.a))[0], oui = A.branches.filter(b => b.peut && b.l >= 6 && abs(b.a) > .6 && abs(b.a) < 2.1 && (!non || abs(ecart(non.a, b.a)) > .7))[0]; if (!non || !oui) return []; const f = devant(oui, 40), g = R.couper(rues[non.b[0]].p.length ? R.sens(...non.b).map(q => [q[0], q[1], non.l]) : [], 0, min(24, non.r.L)); if (!f || non.r.L < 14) return []; const l = voie(joindre(A.avant, f)), J = l.proj(A.P[0], A.P[1]).s, li = J - non.l / 2 - 2, NI = ligne(g.map(q => [q[0], q[1]])), e = NI.a(min(9, NI.L * .5)); return [{ voie: l, ligne: li, fin: min(l.L - 2, J + 26), cl: oui.a < 0 ? 'd' : 'g', interdit: NI, nom: A.q.n, vrai: true, malus: abs(non.a) > .5 ? 200 : 0, signe: cote(NI, min(6, NI.L * .4), non.l), signe2: (k => [k[0], k[1], NI.a(4)[2]])((() => { const a = NI.a(min(6, NI.L * .4)), k = droite(a[2]); let w = 1.6; for (; w < non.l; w += .3) if (S.case_(a[0] - k[0] * w, a[1] - k[1] * w) !== 2) break; w += .45; return [a[0] - k[0] * w, a[1] - k[1] * w]; })()), P: A.P, e }]; }));
  // 3. a real zebra crossing, far from the lights
  const longues = (L, o, T = 1e9) => rues.flatMap(q => [1, -1].filter(s => R.permis(q.i, s) && q.l >= (o.lmin || 6)).map(s => { const f = R.suivre(q.i, s, L, o); return f.L < L ? null : { f, q, l: voie(R.couper(f.p, 0, min(T, f.L))) }; }).filter(Boolean));
  { const L = longues(96, { dmax: .5 }); poser('zebre', v.zebres.filter(z => loinFeux(z, 25) && hypot(z[0] - D[0], z[1] - D[1]) < 520).flatMap(z => L.map(o => { const k = o.l.proj(z[0], z[1]); if (k.e > 3.4 || k.s < 52 || k.s > o.l.L - 24 || abs(sin(z[2] + o.l.a(k.s)[2])) > 2) return null; const b = max(0, k.s - 66), c = R.couper(o.f.p, b, min(o.f.L, b + 100)), l = voie(c), j = l.proj(z[0], z[1]).s; if (j > l.L - 20 || j < 45) return null; return { voie: l, ligne: j - 3.4, fin: min(l.L - 2, j + 16), zebre: [z[0], z[1], l.a(j)[2]], large: z[3] * 10, signe: cote(l, j - 3.2, z[3] * 10), nom: o.q.n, vrai: true }; }).filter(Boolean)).slice(0, 400)); }
  // 4. a calm zone: a real 30 if there is one, best where one comes from 50
  poser('trente', longues(135, { dmax: .5 }, 155).map(o => { const Z = R.proche(...o.l.a(75)).r, avant = R.proche(...o.l.a(15)).r; return { voie: o.l, ligne: 42, fin: 126, signe: cote(o.l, 42, 14), signe2: cote(o.l, 64, 14), nom: Z.n, vrai: Z.v === 30, malus: (Z.v === 30 ? 0 : 900) + (avant.v === 50 ? 0 : 160) }; }));
  // 5. long and straight, to brake ; long, to follow ; wide, to pass a bicycle
  poser('arret', longues(125, { dmax: .2 }, 145).map(o => { let e = 0; const a = o.l.a(0)[2]; for (let s = 5; s < 125; s += 5) e = max(e, abs(ecart(a, o.l.a(s)[2]))); return { voie: o.l, ligne: 45, fin: 122, nom: o.q.n, pente: .06, malus: e > .3 ? 1e4 : e * 400 }; }));
  poser('velo', longues(170, { dmax: .35, lmin: 10 }, 190).map(o => ({ voie: o.l, ligne: 30, fin: 165, nom: o.q.n })));
  poser('distance', longues(230, { dmax: .8 }, 250).map(o => ({ voie: o.l, ligne: 20, fin: 222, nom: o.q.n })));
  return r;
}

/* The stations: beside a street, near a real car park of the map (vrai), five of them, far from each other, one close to where one arrives. A car must be able to drive from each to the first and back ; in a city with a ferry (a deck named « bac »), no car crosses the river: the far bank gets its own stations, near the landing, each tied to the first of its bank. { x, z where one takes it, cap, voie: [x, z, cap] where the car waits, vrai } */
export function stations(R, S) {
  // the first station is the anchor: every other one must be joined to it by car, both ways. When it stands on a bit of street that leads nowhere (La Défense: the start is on the slab, far from any street), another anchor is tried, and the best try is kept
  let mieux = []; const non = []; for (let k = 0; k < 4; k++) { const l = essaiStations(R, S, non); if (l.length > mieux.length) mieux = l; if (mieux.length >= 3 || !l.length) break; non.push(l[0]); } return mieux;
}
function essaiStations(R, S, non) {
  const { v } = R, D = v.depart, l = [], tetes = [], bouts = (v.ponts || []).filter(p => p.n === 'bac').flatMap(p => [p.a, [p.a[0] + p.u[0] * p.l, p.a[1] + p.u[1] * p.l]]), bon = (x, z, vrai) => { const q = R.proche(x, z, r => r.l >= 6 && r.L > 26); if (!q || q.e > 45) return; const c = q.r.s || 1, s0 = borne(q.s, 9, q.r.L - 9); for (const ds of [0, 4, -4, 8, -8]) { const s = s0 + ds; if (s < 7 || s > q.r.L - 7) continue; const a = q.r.li.a(s), cap = a[2] + (c < 0 ? PI : 0), k = droite(cap), e = min(q.r.l * .24, 2.2), P = [a[0] + k[0] * e, a[1] + k[1] * e]; let w = 2; for (; w < 12; w += .4) if (S.case_(a[0] + k[0] * w, a[1] + k[1] * w) !== 2) break; w += 1.3; const X = a[0] + k[0] * w, Z = a[1] + k[1] * w, f = [sin(cap), cos(cap)];
    if (S.case_(X, Z) !== 1 || S.case_(P[0], P[1]) !== 2 || !S.passe(X, Z, undefined, X, Z, .7) || !S.passe(P[0], P[1], undefined, P[0], P[1], .95) || !S.passe(P[0], P[1], undefined, P[0] + f[0] * 5, P[1] + f[1] * 5, .95, 1) || S.haut(P[0], P[1]) - S.terre(P[0], P[1]) > .3 || S.haut(X, Z) - S.terre(X, Z) > .3 || abs(S.terre(X, Z) - S.terre(...P)) > .8 || hypot(X - v.portail[0], Z - v.portail[1]) < 8 || v.lieux.some(o => hypot(o.x + o.nx * 3 - X, o.z + o.nz * 3 - Z) < 7) || abs(X) > v.W - 25 || abs(Z) > v.H - 25) continue; if (!S.route(D, [X, Z], 90000)) continue; const relie = t => [[P, t.voie], [t.voie, P]].every(([a, b]) => itineraire(R, a, b)), seul = l.length && !tetes.some(relie); if (seul && !bouts.length) continue; if (!l.length && non.some(o => hypot(o.x - X, o.z - Z) < 60)) continue; l.push({ x: X, z: Z, cap, voie: [P[0], P[1], cap], vrai, nom: q.r.n || '' }); if (seul || l.length === 1) tetes.push(l[l.length - 1]); return true; } };
  const parcs = (R.donnees.parkings || []).map(p => [...p, hypot(p[0] - D[0], p[1] - D[1])]).sort((a, b) => a[2] - b[2]), loin = (p, d) => l.every(q => hypot(q.x - p[0], q.z - p[1]) > d);
  for (const p of parcs) if (p[2] < 130 && p[2] > 12 && bon(p[0], p[1], true)) break; if (!l.length) for (let d = 20; d < (non.length ? 330 : 200) && !l.length; d += 12) for (let a = 0; a < 6.28 && !l.length; a += .5) bon(D[0] + sin(a) * d, D[1] + cos(a) * d, false);
  for (const p of parcs) if (l.length < 6 && loin(p, 190) && min(p[2], ...bouts.map(q => hypot(q[0] - p[0], q[1] - p[1]))) < 700) bon(p[0], p[1], true); return l;
}

// from a place to another along the streets, one-way streets respected: the lane to follow, or null
export function itineraire(R, a, b) {
  const jour = r => r.l > 0, A = R.proche(a[0], a[1], jour), B = R.proche(b[0], b[1], jour); if (!A || !B) return null; const D = new Map(), De = new Map(), F = []; const met = (k, c, d) => { if (c < (D.has(k) ? D.get(k) : 1e9)) { D.set(k, c); De.set(k, d); F.push([c, k]); } };
  if (A.r === B.r) { const s = B.s > A.s ? 1 : -1; if (R.permis(A.r.i, s)) return voie(R.couper(R.sens(A.r.i, s).map(q => [q[0], q[1], A.r.l]), s > 0 ? A.s : A.r.L - A.s, max((s > 0 ? A.s : A.r.L - A.s) + 3, s > 0 ? B.s : B.r.L - B.s))); }
  [1, -1].forEach(s => { if (R.permis(A.r.i, s)) met(A.r.i + ' ' + s, s > 0 ? A.r.L - A.s : A.s, null); }); let fin = null; const clos = new Set();
  while (F.length) { let k = 0; for (let i = 1; i < F.length; i++) if (F[i][0] < F[k][0]) k = i; const [c, q] = F.splice(k, 1)[0]; if (clos.has(q)) continue; clos.add(q); const [i, s] = q.split(' ').map(Number); if (i === B.r.i && De.get(q) !== null) { fin = q; break; } R.sorties(i, s).forEach(n => { if (R.permis(...n) && R.rues[n[0]].l >= 5) met(n[0] + ' ' + n[1], c + (n[0] === B.r.i ? (n[1] > 0 ? B.s : B.r.L - B.s) : R.rues[n[0]].L), q); }); }
  if (!fin) return null; const L = []; for (let q = fin; q; q = De.get(q)) L.push(q.split(' ').map(Number)); L.reverse(); const p = []; L.forEach(([i, s], k) => { let q = R.sens(i, s).map(w => [w[0], w[1], R.rues[i].l]); if (!k) q = R.couper(q, s > 0 ? A.s : A.r.L - A.s, A.r.L); if (k === L.length - 1) q = R.couper(q, 0, max(3, s > 0 ? B.s : B.r.L - B.s)); q.forEach((w, m) => { if (m || !p.length) p.push(w); }); }); return p.length > 1 ? voie(p) : null;
}

/* The ride of the little ones, who sit beside the driver: a long way through the city, and on it lights and people who cross. { voie, faits: [{ s, quoi: 'feu' | 'pieton' }] } */
export function balade(R, S, ou, alea = Math.random) {
  let m = null; const pres = R.rues.filter(r => r.l >= 6 && R.v && r.L > 15).map(r => [r.li.proj(...ou).e, r]).sort((a, b) => a[0] - b[0]).slice(0, 26); for (const [, r] of pres) for (const s of [1, -1]) { if (!R.permis(r.i, s)) continue; const f = R.suivre(r.i, s, 620, { dmax: 1.75 }); if (f.L < 200 || m && f.L <= m.L) continue; let l = voie(R.couper(f.p, 0, min(f.L, 620))); while (l.L > 200 && !roulable(R, S, l)) l = ligne(l.p.slice(0, floor(l.p.length * .85))); if (l.L > 200 && (!m || l.L > m.L)) m = l; }
  if (!m) return null; const faits = [], Z = R.v.zebres.map(z => [z, m.proj(z[0], z[1])]).filter(([, k]) => k.e < 3.5).map(([z, k]) => ({ s: k.s, z })); let quoi = 'feu'; for (let s = 55; s < m.L - 25 && faits.length < 7; s += 62) { if (quoi === 'pieton') { const z = Z.filter(q => abs(q.s - s) < 26)[0]; faits.push({ s: z ? z.s : s, quoi, zebre: !!z, large: z ? z.z[3] * 10 : 0 }); if (z) s = z.s; } else faits.push({ s, quoi }); quoi = quoi === 'feu' ? 'pieton' : 'feu'; if (faits.length === 3 && alea() < .5) quoi = 'feu'; } return { voie: m, faits };
}

// ---------- what happens in a lesson. pas() answers { dit, faute, gagne } ; the actors are read by the screen: o.feu, o.autre.s, o.pieton.u (0 to 1 across the street), o.devant.s, o.velo.s and o.velo.d
export const COTE = { fr: 1, lu: 1.5, gb: 1.5 };      // metres to leave beside a bicycle in town
export function scene(id, L, pays = 'fr', L2 = 1.9) {
  const o = { id, t: 0, fini: false, feu: '', vus: {} }, ligneOk = m => m.s + L2 <= L.ligne + .9, dire = (r, k) => { if (!o.vus[k]) { o.vus[k] = 1; r.dit = k; } }; let arret = 0, vite = 0, colle = 0, feuT = 0, perdu = 0, avantD = null;
  const autreV = 7.5; if (id === 'stop' || id === 'cedez' || id === 'droite') o.autre = { s: L.conflit - 30, v: 0, part: false }; if (id === 'zebre') o.pieton = { u: -.12, part: false }; if (id === 'feu') o.feu = 'vert'; if (id === 'distance') o.devant = { s: 19, v: 0, attend: 0 }; if (id === 'velo') o.velo = { s: 34, v: 3.6, d: 1.5, double: false };
  o.pas = (dt, m) => {
    const r = {}; if (o.fini) return r; o.t += dt; const front = m.s + L2, reste = L.ligne - front, perds = k => { if (o.fini) return; o.fini = true; r.faute = k; }, tard = m.v > 3 && reste > -1.7 && reste < m.v * m.v / 18 + .3;      // tard: only the strong brake of the instructor can still stop before the line
    if (o.autre) { const a = o.autre; if (!a.part && reste < 9 + m.v * 1.6) a.part = true; if (a.part) { a.v = min(autreV, a.v + 6 * dt); a.s += a.v * dt; } a.passe = a.s > L.conflit + 5.5; a.la = a.part && !a.passe; }
    if (o.pieton) { const p = o.pieton; if (!p.part && reste < 24 + m.v * .8) { p.part = true; dire(r, 'pieton'); } if (p.part && p.u < 1.12) p.u += 1.35 / (L.large + 2) * dt; p.la = p.part && p.u < 1.02; }
    if (o.devant) { const a = o.devant, but = a.attend > 0 ? 0 : a.s > L.fin - 4 ? 9 : a.s - m.s > 42 ? 3 : 8.2; if (!a.fait && a.s > L.fin * .55) { a.fait = 1; a.attend = 3.2; } a.attend = max(0, a.attend - (a.v < .1 ? dt : 0)); if (o.t > 1.2 || m.v > .5) a.v += borne(but - a.v, -5.5 * dt, 2.2 * dt); a.s += a.v * dt; o.ecartM = a.s - m.s - 3.8; o.ecartT = m.v > 1.5 ? o.ecartM / m.v : 9; }
    if (o.velo) { o.velo.s += o.velo.v * dt; }
    if (id === 'feu') {
      if (o.feu === 'vert' && !feuT && reste < 24 + m.v * 1.2) { o.feu = 'orange'; feuT = o.t; dire(r, 'orange'); } else if (o.feu === 'orange' && o.t - feuT > 2.2) { o.feu = 'rouge'; dire(r, 'rouge'); }
      if (o.feu === 'rouge') { if (m.v < .3 && reste < 13 && reste > -1.6) { arret += dt; if (arret > 2.4) { o.feu = 'vert'; o.passe = true; dire(r, 'vert'); } } else if (m.v < .3 && reste >= 13) dire(r, 'avance'); }
      if (!o.passe && (front > L.ligne + 1.7 || tard && o.feu !== 'vert')) perds('feu');
    }
    if (id === 'stop') { if (m.v < .25 && reste < 6.5 && reste > -1.2) { arret += dt; if (arret > .9 && !o.arrete) { o.arrete = true; dire(r, o.autre.passe ? 'libre' : 'regarde'); } } else if (m.v < .25 && reste >= 6.5 && m.s > 14) dire(r, 'avance'); if (front > L.ligne + 1.4 || tard) { if (!o.arrete) perds('stop'); else if (o.autre.la) perds('coupe'); } if (o.arrete && o.autre.passe) dire(r, 'libre'); }
    if (id === 'cedez' || id === 'droite') { if (o.autre.la && reste < 14) dire(r, 'vient'); if ((front > L.ligne + 1.6 || tard) && o.autre.la) perds(id); if (o.autre.passe) dire(r, 'libre'); }
    if (id === 'zebre') { if ((front > L.ligne + 1.6 && m.s - L2 < L.ligne + 5 || tard) && o.pieton.la) perds('zebre'); if (o.pieton.part && !o.pieton.la) dire(r, 'libre'); }
    if (id === 'trente') { if (front > L.ligne - 14) dire(r, 'ralentis'); if (m.s > L.ligne + 3 && m.v * KMH > 33.5) { vite += dt; if (vite > .8) perds('trente'); } else vite = max(0, vite - dt); }
    if (id === 'sens') { if (reste < 30 && m.cl !== L.cl) dire(r, L.cl === 'g' ? 'clignoteG' : 'clignoteD'); if (m.cl === L.cl) o.signale = true; if (m.interdit > 5) perds('sens'); else if (m.s > L.ligne + 11 && abs(m.d) < 5 && !o.signale) perds('clignotant'); }
    if (id === 'distance') { if (o.ecartM < 1.2 + max(0, m.v * m.v - o.devant.v * o.devant.v) / 16) perds('distance'); else if (o.ecartT < 1.15 && m.v > 3) { colle += dt; if (colle > 1.8) perds('distance'); else if (colle > .5) dire(r, 'recule'); } else colle = max(0, colle - dt); if (o.devant.attend > 0) dire(r, 'freine'); }
    if (id === 'velo') { const b = o.velo, g = b.s - m.s, lat = b.d - m.d - .85 - .35; o.lat = lat; if (g > 0 && lat < .4 && g < L2 + 1.4 + max(0, m.v * m.v - b.v * b.v) / 16) perds('velo'); if (abs(g) < L2 + 1) { if (lat < COTE[pays] - .12) perds('velo'); else b.double = true; } if (g < 16 && g > 5) dire(r, 'cycliste'); if (g < -7 && b.double) dire(r, 'bienDouble'); }
    if (!o.fini && avantD !== null && abs(m.d) > 9 && !m.interdit) { perdu += dt; if (perdu > 3) perds('perdu'); } else perdu = 0; avantD = m.d;
    if (!o.fini && m.s > L.fin && abs(m.d) < 6) { o.fini = true; r.gagne = true; } return r;
  }; return o;
}

/* Braking, felt before it is said: once at 25 km/h, once at 50. The same foot, the same brakes. It ends when both skid marks are on the ground. */
export const VITESSES = [25, 50];
export function essaiFrein(L, k, V = VITESSES) {
  const but = V[k] / KMH, o = { t: 0, but, ballon: false, freine: null, long: 0, fini: false, pas(dt, m) { const r = {}; if (o.fini) return r; o.t += dt; if (!o.ballon && m.v > but * .97 && m.s > (k ? 44 : 30)) { o.ballon = o.t; r.ballon = true; } if (o.ballon && !o.freine && m.frein) { o.freine = { s: m.s, v: m.v, t: o.t - o.ballon }; } if (o.freine) { o.long = m.s - o.freine.s; if (m.v < .1) { o.fini = true; r.fini = { reaction: o.freine.t, long: o.long, v: o.freine.v }; } } else if (o.ballon && (o.t - o.ballon > 3 || m.s > L.voie.L - 24)) { r.aide = true; } return r; } }; return o;
}

/* The little one's job. o.demande: what the driver waits for ('rouge', 'vert', 'pieton'), or ''. o.dis(what) answers true (that is it), false (not that), null (nothing to see now). The car always stops by itself: nobody is ever in danger. */
export function copilote(B) {
  const o = { s: 4, v: 0, k: 0, demande: '', feu: 'rouge', u: -.1, bravo: 0, essais: 0, fini: false, trop: 0 }; let vert = 0;
  o.dis = q => { if (!o.demande) return null; if (q !== o.demande) { o.essais++; return false; } o.bravo++; if (q === 'rouge') { o.vu = true; o.demande = ''; vert = 2.6; } else if (q === 'pieton') { o.vu = true; o.demande = ''; } else { o.demande = ''; suivant(); } return true; };
  const suivant = () => { o.k++; o.vu = false; o.feu = 'rouge'; o.u = -.1; o.trop = 0; };
  o.pas = dt => { const r = {}, f = B.faits[o.k], VM = 7.5; if (o.fini) return r; let but = VM; if (f) { const li = f.s - (f.quoi === 'pieton' ? 5.6 : 4), d = li - o.s; if (!o.vu && !o.demande && d < 30 && !(f.quoi === 'feu' && o.feu === 'vert')) { o.demande = f.quoi === 'feu' ? 'rouge' : 'pieton'; r.demande = o.demande; } if (d < 34) but = min(but, sqrt(max(0, 2 * 1.9 * (d - .15)))); if (d < 1) but = 0;
      if (f.quoi === 'feu' && o.vu && o.feu === 'rouge' && o.v < .3 && (vert -= dt) < 0) { o.feu = 'vert'; o.demande = 'vert'; r.demande = 'vert'; }
      if (f.quoi === 'pieton' && (o.vu || d < 9) && o.v < 2) { o.u = min(o.vu ? 1.1 : .42, o.u + dt * .16);      // stands there and waves until the child has seen
         if (o.u >= 1.05 && o.vu) { r.passe = true; suivant(); } } if (o.demande) o.trop += dt; if (o.demande && o.trop > 7) { o.trop = 0; r.rappel = o.demande; } }
    else if (o.s > B.voie.L - 14) but = 0; o.v += borne(but - o.v, -6 * dt, 2 * dt); o.s += o.v * dt; if (!f && o.s > B.voie.L - 15.5 && o.v < .4) { o.fini = true; r.fini = true; } return r; }; return o;
}
