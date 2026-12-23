// Le chemin de l'école — le quartier. Le plan (rues, carrefours, passages piétons), la petite circulation
// (voitures, bus, camions, vélos et piétons qui respectent les feux, les stops et les priorités) et le dessin sur canvas.
// Unités du monde : 10 unités ≈ 1 mètre. On roule à droite ; le sud est en bas de l'écran.
var Monde = (function () {
'use strict';

var W = 2400, H = 1400, T = 28, DV = 32;
var RX = [440, 1040, 1640], RY = [420, 980], DH = [46, 32], VH = [15, 16], VV = 16;
var TAU = Math.PI * 2;
function alea(g) { return function () { g |= 0; g = g + 0x6D2B79F5 | 0; var t = Math.imul(g ^ g >>> 15, 1 | g); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }
var hasard = Math.random;
function pioche(l) { return l[Math.floor(hasard() * l.length)]; }
function borne(x, a, b) { return x < a ? a : x > b ? b : x; }

/* ───────────────────────── le plan : voies, carrefours, passages ───────────────────────── */

var voies = [], carrefours = [], C = [[], [], []], zebras = [], entrees = [], noeuds = [], Z = {};
var DROITE = { E: 'S', S: 'O', O: 'N', N: 'E' };

function route(x0, y0, x1, y1, axe, avenue) {
  var v = { id: voies.length, type: 'route', x0: x0, y0: y0, x1: x1, y1: y1, L: Math.abs(x1 - x0) + Math.abs(y1 - y0), axe: axe, suiv: [], depuis: [], vehs: [], pass: [], car: null, avenue: !!avenue, stop: false, arret: null };
  voies.push(v); return v;
}
function croix(a, b, c) {
  var v = { id: voies.length, type: 'croix', x0: a.x1, y0: a.y1, x1: b.x0, y1: b.y0, axe: a.axe, suiv: [b], depuis: [a], vehs: [], pass: [], car: c, virage: a.axe !== b.axe };
  if (v.virage) { v.cx = a.axe === 'h' ? b.x0 : a.x1; v.cy = a.axe === 'h' ? a.y1 : b.y0; v.L = (Math.abs(v.x1 - v.x0) + Math.abs(v.y1 - v.y0)) * .8; }
  else v.L = Math.abs(v.x1 - v.x0) + Math.abs(v.y1 - v.y0);
  a.suiv.push(v); b.depuis.push(v); c.croix.push(v); voies.push(v); return v;
}
function lieu(v, s, o) {
  o = o || {}; var t = borne(s / v.L, 0, 1);
  if (v.virage) { var u = 1 - t; o.x = u * u * v.x0 + 2 * u * t * v.cx + t * t * v.x1; o.y = u * u * v.y0 + 2 * u * t * v.cy + t * t * v.y1;
    o.a = Math.atan2(2 * u * (v.cy - v.y0) + 2 * t * (v.y1 - v.cy), 2 * u * (v.cx - v.x0) + 2 * t * (v.x1 - v.cx)); }
  else { o.x = v.x0 + (v.x1 - v.x0) * t; o.y = v.y0 + (v.y1 - v.y0) * t; o.a = Math.atan2(v.y1 - v.y0, v.x1 - v.x0); }
  return o;
}
function zebra(x, y, w, h, sens, c) { var z = { x: x, y: y, w: w, h: h, sens: sens, car: c || null, feu: !!(c && c.feu), n: 0, att: 0, joueur: false, pass: [] }; zebras.push(z); return z; }
function passage(z, v, s0) { var p = { z: z, v: v, s0: s0, s1: s0 + 24 }; v.pass.push(p); z.pass.push(p); }
function noeud(x, y) { var n = { x: x, y: y, liens: [] }; noeuds.push(n); return n; }
function lien(a, b, z) { var d = Math.hypot(b.x - a.x, b.y - a.y); a.liens.push({ vers: b, z: z || null, d: d }); b.liens.push({ vers: a, z: z || null, d: d }); }

(function batir() {
  var i, j, k, c;
  for (i = 0; i < 3; i++) for (j = 0; j < 2; j++) {
    c = { i: i, j: j, x: RX[i], y: RY[j], bx: DV, by: DH[j], feu: i === 1, ent: {}, sor: {}, croix: [], zeb: {}, phase: 0, t: (i + j) * 4.3, etat: 'h', reserve: false };
    C[i][j] = c; carrefours.push(c);
  }
  for (j = 0; j < 2; j++) {
    var xs = [-90]; for (i = 0; i < 3; i++) xs.push(RX[i] - DV, RX[i] + DV); xs.push(W + 90);
    var yE = RY[j] + VH[j], yO = RY[j] - VH[j], r;
    for (k = 0; k < 4; k++) { r = route(xs[2 * k], yE, xs[2 * k + 1], yE, 'h', j === 0); if (k < 3) { r.car = C[k][j]; C[k][j].ent.E = r; } if (k > 0) C[k - 1][j].sor.E = r; else entrees.push(r); }
    for (k = 3; k >= 0; k--) { r = route(xs[2 * k + 1], yO, xs[2 * k], yO, 'h', j === 0); if (k > 0) { r.car = C[k - 1][j]; C[k - 1][j].ent.O = r; } if (k < 3) C[k][j].sor.O = r; else entrees.push(r); }
  }
  for (i = 0; i < 3; i++) {
    var ys = [-90, RY[0] - DH[0], RY[0] + DH[0], RY[1] - DH[1], RY[1] + DH[1], H + 90], xS = RX[i] - VV, xN = RX[i] + VV, q;
    for (k = 0; k < 3; k++) { q = route(xS, ys[2 * k], xS, ys[2 * k + 1], 'v'); if (k < 2) { q.car = C[i][k]; C[i][k].ent.S = q; } if (k > 0) C[i][k - 1].sor.S = q; else entrees.push(q); }
    for (k = 2; k >= 0; k--) { q = route(xN, ys[2 * k + 1], xN, ys[2 * k], 'v'); if (k > 0) { q.car = C[i][k - 1]; C[i][k - 1].ent.N = q; } if (k < 2) C[i][k].sor.N = q; else entrees.push(q); }
  }
  carrefours.forEach(function (c) {
    'EOSN'.split('').forEach(function (d) { croix(c.ent[d], c.sor[d], c); croix(c.ent[d], c.sor[DROITE[d]], c); });
    if (!c.feu) c.ent.S.stop = c.ent.N.stop = true;
    var z;
    z = c.zeb.O = zebra(c.x - c.bx - 26, c.y - c.by, 24, 2 * c.by, 'ns', c); passage(z, c.ent.E, c.ent.E.L - 26); passage(z, c.sor.O, 2);
    z = c.zeb.E = zebra(c.x + c.bx + 2, c.y - c.by, 24, 2 * c.by, 'ns', c); passage(z, c.ent.O, c.ent.O.L - 26); passage(z, c.sor.E, 2);
    z = c.zeb.N = zebra(c.x - c.bx, c.y - c.by - 26, 2 * c.bx, 24, 'eo', c); passage(z, c.ent.S, c.ent.S.L - 26); passage(z, c.sor.N, 2);
    z = c.zeb.S = zebra(c.x - c.bx, c.y + c.by + 2, 2 * c.bx, 24, 'eo', c); passage(z, c.ent.N, c.ent.N.L - 26); passage(z, c.sor.S, 2);
    c.coin = { NO: noeud(c.x - c.bx - 14, c.y - c.by - 14), NE: noeud(c.x + c.bx + 14, c.y - c.by - 14), SO: noeud(c.x - c.bx - 14, c.y + c.by + 14), SE: noeud(c.x + c.bx + 14, c.y + c.by + 14) };
    lien(c.coin.NO, c.coin.SO, c.zeb.O); lien(c.coin.NE, c.coin.SE, c.zeb.E); lien(c.coin.NO, c.coin.NE, c.zeb.N); lien(c.coin.SO, c.coin.SE, c.zeb.S);
  });
  // les deux passages piétons sans feu, au milieu de la rue : devant chez Sacha et devant l'école
  function milieu(x, ia) {
    var z = zebra(x - 12, RY[1] - DH[1], 24, 2 * DH[1], 'ns', null), e = C[ia][1].sor.E, o = C[ia + 1][1].sor.O;
    passage(z, e, x - 12 - e.x0); passage(z, o, o.x0 - (x + 12));
    var n = noeud(x, RY[1] - DH[1] - 14), s = noeud(x, RY[1] + DH[1] + 14);
    lien(C[ia][1].coin.NE, n); lien(n, C[ia + 1][1].coin.NO); lien(C[ia][1].coin.SE, s); lien(s, C[ia + 1][1].coin.SO); lien(n, s, z);
    return z;
  }
  Z.sacha = milieu(760, 0); Z.ecole = milieu(1340, 1);
  for (i = 0; i < 2; i++) { lien(C[i][0].coin.NE, C[i + 1][0].coin.NO); lien(C[i][0].coin.SE, C[i + 1][0].coin.SO); }
  for (i = 0; i < 3; i++) { lien(C[i][0].coin.SO, C[i][1].coin.NO); lien(C[i][0].coin.SE, C[i][1].coin.NE); }
  voies.forEach(function (v) { v.pass.sort(function (a, b) { return a.s0 - b.s0; }); });
  C[0][0].sor.E.arret = 800 - C[0][0].sor.E.x0;          // l'arrêt de bus côté sud de l'avenue
  C[2][0].sor.O.arret = C[2][0].sor.O.x0 - 1400;         // et celui côté nord, près de la boulangerie
})();

/* ───────────────────────── les feux ───────────────────────── */

var PHASES = [['h', 8], ['oh', 1.6], ['r', 1.4], ['v', 7.5], ['ov', 1.6], ['r', 1.4]];
function feux(dt) {
  carrefours.forEach(function (c) { if (!c.feu) return; c.t += dt; while (c.t >= PHASES[c.phase][1]) { c.t -= PHASES[c.phase][1]; c.phase = (c.phase + 1) % 6; } c.etat = PHASES[c.phase][0]; });
}
function reste(c) { return PHASES[c.phase][1] - c.t; }
// le bonhomme : vert pendant que les voitures qui coupent le passage sont au rouge, rouge un peu avant la fin
function bonhomme(z) { var c = z.car; if (!c || !c.feu) return true; return c.etat === (z.sens === 'ns' ? 'v' : 'h') && reste(c) > 1.8; }
function occupe(z) { return z.n > 0 || z.att > 0 || z.joueur; }
function zebraDegage(z, dist) {
  for (var a = 0; a < z.pass.length; a++) {
    var p = z.pass[a], l = p.v.vehs, i, x;
    for (i = 0; i < l.length; i++) { x = l[i]; var av = x.s + x.L / 2, ar = x.s - x.L / 2; if (ar < p.s1 && av > p.s0 - dist) { if (av > p.s0 - 3 || x.v > 8) return false; } }
    if (p.s0 < 30) for (var b = 0; b < p.v.depuis.length; b++) { var cx = p.v.depuis[b]; for (i = 0; i < cx.vehs.length; i++) { x = cx.vehs[i]; if (x.v > 8 || x.s + x.L / 2 > cx.L + p.s0 - 3) return false; } }
  }
  return true;
}

/* ───────────────────────── les véhicules ───────────────────────── */

var GENRES = {
  voiture: { L: 44, l: 22, v: 76, n: 11 }, fourgon: { L: 58, l: 24, v: 68, n: 2 }, camion: { L: 82, l: 26, v: 58, n: 2 },
  bus: { L: 98, l: 27, v: 60, n: 2 }, velo: { L: 24, l: 10, v: 42, n: 3 }, moto: { L: 28, l: 11, v: 82, n: 1 }
};
var TEINTES = ['#e2533b', '#f5b93a', '#3d8fd1', '#4fa866', '#8e6bbf', '#f08a4b', '#f2f0ea', '#2f8fa0', '#d96a9a', '#5a6378', '#7cc4c0', '#b84a3a'];
var vehs = [], FREIN = 230, ACCEL = 70, ECART = 9, numero = 0, attenteNaissance = 0;
var corps = [];   // ce que les conducteurs voient devant eux et pour quoi ils s'arrêtent : le joueur, un ballon…

function compter(k) { var n = 0; for (var i = 0; i < vehs.length; i++) if (vehs[i].genre === k) n++; return n; }
function libreAuDebut(r) { for (var i = 0; i < r.vehs.length; i++) if (r.vehs[i].s - r.vehs[i].L / 2 < 80) return false; return true; }
function choisirSuite(v) {
  var e = v.voie, l = e.suiv;
  if (!l.length) { v.suiv = null; return; }
  if (e.type === 'croix') { v.suiv = l[0]; return; }
  var ok = l.filter(function (x) { if (v.genre === 'bus') return !x.virage; if (v.genre === 'velo') return !x.suiv[0].avenue; return true; });
  if (!ok.length) ok = l;
  var droit = ok.filter(function (x) { return !x.virage; })[0];
  v.suiv = droit && (ok.length === 1 || hasard() < .62) ? droit : pioche(ok);
  if (v.destin && e.car) { var f = l.filter(function (x) { return v.destin(x); })[0]; if (f) v.suiv = f; }
}
function naitre(genre, r, s, opts) {
  var G = GENRES[genre];
  if (!r) { var libres = entrees.filter(function (e) { return libreAuDebut(e) && (genre === 'bus' ? e.avenue : genre === 'velo' ? !e.avenue : true); }); if (!libres.length) return null; r = pioche(libres); }
  var v = { id: ++numero, genre: genre, voie: r, s: s || 0, L: G.L, l: G.l, vmax: G.v * (.9 + hasard() * .2), v: G.v * .8, coul: genre === 'bus' ? '#2f9e8f' : genre === 'camion' ? pioche(['#e2533b', '#3d8fd1', '#f5b93a']) : pioche(TEINTES),
    suiv: null, engage: false, marque: false, pause: 0, faits: {}, x: 0, y: 0, a: 0, frein: false, style: Math.floor(hasard() * 6) };
  if (opts) for (var k in opts) v[k] = opts[k];
  r.vehs.push(v); vehs.push(v); choisirSuite(v); lieu(r, v.s, v); return v;
}
function retirer(v) { var l = v.voie.vehs, i = l.indexOf(v); if (i >= 0) l.splice(i, 1); i = vehs.indexOf(v); if (i >= 0) vehs.splice(i, 1); }
function boiteOccupee(c, axe, moi) {
  var i, k, l;
  for (i = 0; i < c.croix.length; i++) { l = c.croix[i].vehs; for (k = 0; k < l.length; k++) if (l[k].axeBoite !== axe) return true; }
  for (var d in c.sor) { l = c.sor[d].vehs; for (k = 0; k < l.length; k++) if (l[k].s - l[k].L / 2 < 2 && l[k].axeBoite && l[k].axeBoite !== axe) return true; }
  for (d in c.ent) { if (c.ent[d].axe === axe) continue; l = c.ent[d].vehs; for (k = 0; k < l.length; k++) if (l[k].engage && l[k] !== moi) return true; }
  return false;
}
function peutEntrer(v, e, d) {
  var c = e.car, cx = v.suiv, dest = cx.suiv[0], i, x;
  if (c.reserve) return false;
  if (c.feu) { if (c.etat !== e.axe) { if (!(c.etat === 'o' + e.axe && d < v.v * v.v / (2 * FREIN) - 2)) return false; } }
  else if (e.stop) {
    if (!v.marque) { if (v.v < 2 && d < 8) v.marque = true; return false; }
    for (var k = 0; k < 2; k++) { var p = k ? c.ent.O : c.ent.E; for (i = 0; i < p.vehs.length; i++) { x = p.vehs[i]; if (p.L - x.s - x.L / 2 < 210 && x.v > 6) return false; } }
  }
  if (boiteOccupee(c, e.axe, v)) return false;
  var besoin = 36 + v.L; for (i = 0; i < cx.vehs.length; i++) besoin += cx.vehs[i].L + ECART;
  for (i = 0; i < dest.vehs.length; i++) if (dest.vehs[i].s - dest.vehs[i].L / 2 < besoin) return false;
  if (dest.pass.length && dest.pass[0].s0 < 30 && occupe(dest.pass[0].z)) return false;
  return true;
}
function avancer(v, dt) {
  var e = v.voie, av = v.s + v.L / 2, lim = 1e9, i, x, m = null, p;
  for (i = 0; i < e.vehs.length; i++) { x = e.vehs[i]; if (x !== v && x.s > v.s && (!m || x.s < m.s)) m = x; }
  if (m) lim = m.s - m.L / 2 - av - ECART;
  else if (v.suiv) { for (i = 0; i < v.suiv.vehs.length; i++) { x = v.suiv.vehs[i]; if (!m || x.s < m.s) m = x; } if (m) lim = e.L - av + m.s - m.L / 2 - ECART; }
  for (i = 0; i < e.pass.length; i++) {
    p = e.pass[i]; if (av >= p.s0 + 2) continue;
    // déjà au ras du passage : on ne s'arrête plus pour ceux qui attendent (eux-mêmes attendent qu'on soit passé), seulement pour ceux qui traversent
    var bloque = p.z.n > 0 || p.z.joueur || (p.z.att > 0 && av < p.s0 - 3);
    if (!bloque && m && m.voie === e) { var ar = m.s - m.L / 2; if (ar >= p.s0 - 2 && ar < p.s1 + v.L + ECART) bloque = true; }
    if (bloque) lim = Math.min(lim, p.s0 - 6 - av);
  }
  if (e.type === 'route' && e.car && !v.engage) {
    var d = e.L - 32 - av;
    if (peutEntrer(v, e, d)) { if (d < 3) { v.engage = true; v.axeBoite = e.axe; } } else lim = Math.min(lim, d);
  }
  if (e.type === 'croix') { p = v.suiv.pass[0]; if (p && p.s0 < 30 && occupe(p.z) && e.L - av + p.s0 > 4) lim = Math.min(lim, e.L - av + p.s0 - 6); }
  if (v.genre === 'bus' && e.arret != null && !v.faits[e.id]) {
    var da = e.arret - av; if (da > -6) { lim = Math.min(lim, da); if (da < 3 && v.v < 3) { v.pause += dt; if (v.pause > 3.6) { v.faits[e.id] = 1; v.pause = 0; } } }
  }
  var ca = Math.cos(v.a), sa = Math.sin(v.a), fx = v.x + ca * v.L / 2, fy = v.y + sa * v.L / 2;
  for (i = 0; i < corps.length; i++) { var o = corps[i], dx = o.x - fx, dy = o.y - fy, lon = dx * ca + dy * sa, lat = Math.abs(dy * ca - dx * sa); if (lon > -6 && lon < 130 && lat < v.l / 2 + o.r + 3) lim = Math.min(lim, lon - o.r - 10); }
  if (v.halte) lim = Math.min(lim, 0);
  var cible = lim <= 0 ? 0 : Math.min(v.vmax * (e.virage ? .55 : 1), Math.sqrt(2 * FREIN * .8 * lim));
  var avant = v.v;
  if (cible < v.v) v.v = Math.max(cible, v.v - FREIN * 1.5 * dt); else v.v = Math.min(cible, v.v + ACCEL * dt);
  v.frein = v.v < avant - .2 || v.v < 2;
  v.s += v.v * dt;
  while (v.s >= v.voie.L) {
    e = v.voie;
    if (!v.suiv) { retirer(v); return; }
    e.vehs.splice(e.vehs.indexOf(v), 1); v.s -= e.L; v.voie = v.suiv; v.voie.vehs.push(v);
    if (v.voie.type === 'route') { v.engage = false; v.marque = false; }
    choisirSuite(v);
  }
  if (v.voie.type === 'route' && v.axeBoite && v.s - v.L / 2 > 4) v.axeBoite = null;
  lieu(v.voie, v.s, v);
}
function peupler(dt) {
  attenteNaissance -= dt; if (attenteNaissance > 0) return;
  attenteNaissance = .5;
  var manque = []; for (var k in GENRES) if (compter(k) < Math.round(GENRES[k].n * densite)) manque.push(k);
  if (manque.length) naitre(pioche(manque));
}
var densite = 1;

/* ───────────────────────── les piétons ───────────────────────── */

var pietons = [];
var HABITS = ['#e2533b', '#3d8fd1', '#f5b93a', '#4fa866', '#8e6bbf', '#f08a4b', '#2f8fa0', '#d96a9a', '#6b7a99'];
var PEAUX = ['#f6d3b3', '#e9b98f', '#c98f62', '#8d5a3b', '#f9dcc4'], CHEVEUX = ['#3a2a20', '#6b4423', '#d9a441', '#1f1b24', '#b5562b', '#c9c9d2'];
function nouveauPieton() {
  var n = pioche(noeuds), l = pioche(n.liens), enfant = hasard() < .3;
  var p = { a: n, lien: l, u: 0, etat: 'marche', vit: 24 + hasard() * 10, dec: (hasard() - .5) * 13, ph: hasard() * 6, x: n.x, y: n.y, dx: 0, dy: 1, bouge: true,
    ech: enfant ? .82 : 1.05 + hasard() * .12, manteau: pioche(HABITS), pantalon: pioche(['#3b4a6b', '#5a4634', '#4b5563', '#2f6b6b']), peau: pioche(PEAUX), cheveux: pioche(CHEVEUX), sac: enfant ? pioche(HABITS) : null, patience: 0 };
  if (l.z) p.u = 0; else p.u = hasard() * l.d;
  pietons.push(p); return p;
}
function pasPieton(p, dt) {
  var l = p.lien, z = l.z;
  if (z && p.etat !== 'traverse') {
    if (p.etat !== 'attend') { p.etat = 'attend'; p.bouge = false; if (!z.feu) z.att++; }
    var ok = z.feu ? (bonhomme(z) && reste(z.car) > l.d / p.vit + 1.9 && zebraDegage(z, 50)) : zebraDegage(z, 120);
    if (!ok) { p.patience += dt; return; }
    if (!z.feu) z.att--; z.n++; p.etat = 'traverse'; p.bouge = true; p.patience = 0;
  }
  p.u += p.vit * (z ? 1.15 : 1) * dt; p.ph += dt * 9;
  var b = l.vers, t = Math.min(1, p.u / l.d), dx = (b.x - p.a.x) / l.d, dy = (b.y - p.a.y) / l.d, de = z ? p.dec * .5 : p.dec;
  p.x = p.a.x + (b.x - p.a.x) * t - dy * de; p.y = p.a.y + (b.y - p.a.y) * t + dx * de; p.dx = dx; p.dy = dy;
  if (p.u >= l.d) {
    if (z) z.n--;
    var choix = b.liens.filter(function (k) { return k.vers !== p.a; }); if (!choix.length) choix = b.liens;
    var trottoirs = choix.filter(function (k) { return !k.z; });
    p.a = b; p.lien = trottoirs.length && hasard() < .55 ? pioche(trottoirs) : pioche(choix); p.u = 0; p.etat = 'marche';
  }
}

/* ───────────────────────── le temps qui passe ───────────────────────── */

var etat = { heure: 0, fige: false, nuit: 0, nuitCible: 0, calme: false };
function pas(dt) {
  if (etat.nuit !== etat.nuitCible) { var dn = dt * .9; etat.nuit = Math.abs(etat.nuitCible - etat.nuit) < dn ? etat.nuitCible : etat.nuit + (etat.nuitCible > etat.nuit ? dn : -dn); }
  if (etat.fige) return;
  etat.heure += dt;
  feux(dt);
  for (var i = vehs.length - 1; i >= 0; i--) avancer(vehs[i], dt);
  for (i = 0; i < pietons.length; i++) pasPieton(pietons[i], dt);
  peupler(dt);
}

/* ───────────────────────── le décor (dessiné une fois, gardé en image) ───────────────────────── */

function teinte(hex, k) {
  var n = parseInt(hex.slice(1), 16), r = n >> 16, g = n >> 8 & 255, b = n & 255;
  if (k < 0) { r *= 1 + k; g *= 1 + k; b *= 1 + k; } else { r += (255 - r) * k; g += (255 - g) * k; b += (255 - b) * k; }
  return 'rgb(' + (r | 0) + ',' + (g | 0) + ',' + (b | 0) + ')';
}
function rr(g, x, y, w, h, r) { r = Math.min(r, w / 2, h / 2); g.beginPath(); g.moveTo(x + r, y); g.arcTo(x + w, y, x + w, y + h, r); g.arcTo(x + w, y + h, x, y + h, r); g.arcTo(x, y + h, x, y, r); g.arcTo(x, y, x + w, y, r); g.closePath(); }
function disque(g, x, y, r) { g.beginPath(); g.arc(x, y, r, 0, TAU); g.fill(); }
function ovale(g, x, y, a, b) { g.beginPath(); g.ellipse(x, y, a, b, 0, 0, TAU); g.fill(); }
var POLICE = '"Baloo 2", "Trebuchet MS", system-ui, sans-serif';

function arbre(g, x, y, r, ton) {
  var v = ton || '#5fae5a';
  g.fillStyle = 'rgba(30,60,40,.2)'; ovale(g, x + r * .35, y + r * .15, r * 1.05, r * .5);
  g.fillStyle = '#8a5a34'; g.fillRect(x - r * .13, y - r * .7, r * .26, r * .8);
  g.fillStyle = teinte(v, -.14); disque(g, x, y - r * 1.05, r);
  g.fillStyle = v; disque(g, x - r * .18, y - r * 1.22, r * .8);
  g.fillStyle = teinte(v, .22); disque(g, x - r * .34, y - r * 1.4, r * .42);
}
function sapin(g, x, y, r) {
  g.fillStyle = 'rgba(30,60,40,.2)'; ovale(g, x + r * .3, y + r * .1, r * .9, r * .4);
  g.fillStyle = '#8a5a34'; g.fillRect(x - r * .1, y - r * .4, r * .2, r * .45);
  for (var k = 0; k < 3; k++) { g.fillStyle = k % 2 ? '#3f9467' : '#358a5e'; g.beginPath(); g.moveTo(x - r * (.85 - k * .2), y - r * (.3 + k * .55)); g.lineTo(x + r * (.85 - k * .2), y - r * (.3 + k * .55)); g.lineTo(x, y - r * (1.25 + k * .55)); g.fill(); }
}
function haie(g, x, y, w, h) { g.fillStyle = '#4f9a58'; rr(g, x, y, w, h, 5); g.fill(); g.fillStyle = '#62b06a'; rr(g, x + 1, y - 3, w - 2, h - 1, 5); g.fill(); }
function fleurs(g, x, y, w, h, al) {
  g.fillStyle = '#7a5a3c'; rr(g, x, y, w, h, 5); g.fill();
  var cs = ['#ff6b8b', '#ffd23f', '#ff9a3c', '#f4f1ff', '#c77dff'];
  for (var k = 0; k < w * h / 28; k++) { g.fillStyle = cs[Math.floor(al() * cs.length)]; disque(g, x + 3 + al() * (w - 6), y + 2 + al() * (h - 4), 2.1); }
}
function banc(g, x, y) { g.fillStyle = 'rgba(30,40,60,.18)'; g.fillRect(x - 11, y + 2, 24, 4); g.fillStyle = '#a8703d'; rr(g, x - 12, y - 5, 24, 5, 2); g.fill(); g.fillStyle = '#c58a50'; rr(g, x - 12, y - 10, 24, 4, 2); g.fill(); }
function lampadaire(g, x, y) { g.strokeStyle = '#4b5568'; g.lineWidth = 2; g.beginPath(); g.moveTo(x, y); g.lineTo(x, y - 24); g.stroke(); g.fillStyle = '#4b5568'; rr(g, x - 5, y - 28, 10, 5, 2); g.fill(); g.fillStyle = '#ffe9a3'; g.fillRect(x - 3.5, y - 24, 7, 1.8); g.fillStyle = 'rgba(30,40,60,.2)'; ovale(g, x, y, 3.5, 1.6); }
function poteau(g, x, y, h) { g.strokeStyle = '#7b8496'; g.lineWidth = 2; g.beginPath(); g.moveTo(x, y); g.lineTo(x, y - h); g.stroke(); g.fillStyle = 'rgba(30,40,60,.2)'; ovale(g, x, y, 3, 1.4); }
function miniPanneau(g, x, y, quoi) {
  poteau(g, x, y, 19); var cy = y - 24;
  if (quoi === 'stop') { g.fillStyle = '#fff'; g.beginPath(); for (var k = 0; k < 8; k++) g.lineTo(x + 8 * Math.cos(TAU * (k + .5) / 8), cy + 8 * Math.sin(TAU * (k + .5) / 8)); g.fill(); g.fillStyle = '#d2232a'; g.beginPath(); for (k = 0; k < 8; k++) g.lineTo(x + 6.8 * Math.cos(TAU * (k + .5) / 8), cy + 6.8 * Math.sin(TAU * (k + .5) / 8)); g.fill(); g.fillStyle = '#fff'; g.font = '800 5px ' + POLICE; g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillText('STOP', x, cy + .4); }
  else if (quoi === 'pieton') { g.fillStyle = '#fff'; rr(g, x - 8, cy - 8, 16, 16, 2); g.fill(); g.fillStyle = '#1456a6'; rr(g, x - 7, cy - 7, 14, 14, 1.5); g.fill(); g.fillStyle = '#fff'; g.beginPath(); g.moveTo(x, cy - 5.5); g.lineTo(x + 5.5, cy + 4.5); g.lineTo(x - 5.5, cy + 4.5); g.fill(); g.fillStyle = '#111'; disque(g, x, cy - 1.2, 1.1); g.fillRect(x - .7, cy, 1.4, 3.4); }
  else if (quoi === 'bus') { g.fillStyle = '#fff'; rr(g, x - 8, cy - 8, 16, 16, 2); g.fill(); g.fillStyle = '#1456a6'; rr(g, x - 7, cy - 7, 14, 14, 1.5); g.fill(); g.fillStyle = '#fff'; rr(g, x - 5, cy - 4, 10, 8, 1.5); g.fill(); g.fillStyle = '#111'; g.fillRect(x - 3.6, cy - 2.6, 7.2, 3); disque(g, x - 2.6, cy + 3.6, 1.1); disque(g, x + 2.6, cy + 3.6, 1.1); }
  else if (quoi === 'ecole') { g.fillStyle = '#d2232a'; g.beginPath(); g.moveTo(x, cy - 10); g.lineTo(x + 10, cy + 7); g.lineTo(x - 10, cy + 7); g.fill(); g.fillStyle = '#fff'; g.beginPath(); g.moveTo(x, cy - 6); g.lineTo(x + 6.6, cy + 5); g.lineTo(x - 6.6, cy + 5); g.fill(); g.fillStyle = '#111'; disque(g, x - 1.4, cy - .4, 1.1); disque(g, x + 2, cy + .6, .9); g.fillRect(x - 2, cy + .8, 1.3, 3); g.fillRect(x + 1.5, cy + 1.6, 1.1, 2.4); }
}
function fenetre(g, x, y, w, h, volet) { if (volet) { g.fillStyle = volet; g.fillRect(x - 3.5, y, 3, h); g.fillRect(x + w + .5, y, 3, h); } g.fillStyle = '#fdf8ec'; g.fillRect(x - 1, y - 1, w + 2, h + 2); g.fillStyle = '#8fc3de'; g.fillRect(x, y, w, h); g.fillStyle = 'rgba(255,255,255,.55)'; g.beginPath(); g.moveTo(x, y + h); g.lineTo(x, y + h * .35); g.lineTo(x + w * .65, y); g.lineTo(x + w, y); g.closePath(); g.fill(); g.fillStyle = '#fdf8ec'; g.fillRect(x + w / 2 - .5, y, 1, h); }
function porte(g, x, y, w, h, c) { g.fillStyle = teinte(c, -.25); rr(g, x - 1.5, y - 1.5, w + 3, h + 1.5, 3); g.fill(); g.fillStyle = c; rr(g, x, y, w, h, 2); g.fill(); g.fillStyle = '#ffe28a'; disque(g, x + w - 3, y + h * .55, 1.2); }
function batiment(g, b, al) {
  var x = b.x, y = b.y, w = b.w, d = b.d, h = b.h, mur = b.mur, toit = b.toit;
  g.fillStyle = 'rgba(40,50,70,.16)'; g.beginPath(); g.moveTo(x + w, y + d); g.lineTo(x + w + h * .32, y + d - h * .16); g.lineTo(x + w + h * .32, y - h * .16 + 6); g.lineTo(x + w, y + 6); g.fill(); g.fillRect(x + 4, y + d, w, 5);
  g.fillStyle = mur; g.fillRect(x, y + d - h, w, h);
  g.fillStyle = teinte(mur, -.12); g.fillRect(x, y + d - 4, w, 4);
  var gy = y + d - h, rang, n, k;
  if (b.plat) {
    for (rang = 0; rang < Math.floor(h / 22); rang++) { n = Math.floor(w / 26); for (k = 0; k < n; k++) fenetre(g, x + (w - n * 26) / 2 + k * 26 + 7, gy + 6 + rang * 21, 12, 12); }
    if (!b.sansPorte) porte(g, x + w / 2 - 7, y + d - 19, 14, 19, b.porte || '#5a6378');
    g.fillStyle = teinte(toit, -.18); g.fillRect(x - 2, y - h - 2, w + 4, d + 2);
    g.fillStyle = toit; g.fillRect(x + 3, y - h + 3, w - 6, d - 8);
    g.fillStyle = teinte(toit, -.1); g.fillRect(x + w * .2, y - h + d * .25, 16, 11); g.fillRect(x + w * .62, y - h + d * .5, 12, 12);
    g.fillStyle = teinte(toit, .25); g.fillRect(x + w * .2, y - h + d * .25, 16, 3);
  } else {
    n = Math.max(1, Math.floor((w - 26) / 30)); var pos = b.sansPorte ? -1 : Math.floor(al() * (n + 1)), pas2 = w / (n + 1 + (b.sansPorte ? 0 : 0));
    for (k = 0; k <= n; k++) { var fx = x + (w / (n + 1)) * (k + .5); if (k === pos) porte(g, fx - 6.5, y + d - 21, 13, 21, b.porte || pioche(['#b84a3a', '#2f6b8f', '#3f7d55', '#8a5a34'])); else fenetre(g, fx - 6, gy + Math.max(6, h - 26), 12, 13, b.volet); }
    if (h > 46) for (k = 0; k <= n; k++) fenetre(g, x + (w / (n + 1)) * (k + .5) - 6, gy + 7, 12, 12, b.volet);
    g.fillStyle = teinte(toit, -.22); g.fillRect(x - 4, y - h - 3, w + 8, d + 4);
    g.fillStyle = teinte(toit, .06); g.fillRect(x - 4, y - h - 3, w + 8, (d + 4) / 2);
    g.fillStyle = toit; g.fillRect(x - 4, y - h - 3 + (d + 4) / 2, w + 8, (d + 4) / 2 - 3);
    g.strokeStyle = 'rgba(0,0,0,.09)'; g.lineWidth = 1; g.beginPath(); for (k = 1; k < 6; k++) { var ty = y - h - 3 + (d + 4) * k / 6; g.moveTo(x - 4, ty); g.lineTo(x + w + 4, ty); } g.stroke();
    g.fillStyle = teinte(toit, .3); g.fillRect(x - 4, y - h - 4 + (d + 4) / 2, w + 8, 2.2);
    g.fillStyle = '#b9694a'; g.fillRect(x + w * .72, y - h - 10 + d * .2, 9, 12); g.fillStyle = '#8f4e36'; g.fillRect(x + w * .72 - 1, y - h - 12 + d * .2, 11, 3.4);
  }
}
function enseigne(g, texte, x, y, w, fond, encre, taille) {
  g.fillStyle = fond; rr(g, x - w / 2, y - 8, w, 15, 4); g.fill();
  g.fillStyle = encre; g.font = '800 ' + (taille || 10.5) + 'px ' + POLICE; g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillText(texte, x, y + .5);
}
function store(g, x, y, w, c1, c2) {
  for (var k = 0; k < w / 8; k++) { g.fillStyle = k % 2 ? c1 : c2; g.beginPath(); g.moveTo(x + k * 8, y); g.lineTo(x + Math.min(w, k * 8 + 8), y); g.lineTo(x + Math.min(w, k * 8 + 8) + 1, y + 11); g.lineTo(x + k * 8 - 1, y + 11); g.fill(); }
  g.fillStyle = 'rgba(30,40,60,.18)'; g.fillRect(x - 1, y + 11, w + 2, 2);
}

var MURS = ['#f7ead0', '#fbe3c2', '#f3d9c9', '#e8eef2', '#fdf1dd', '#f0e2d4', '#e6efe0'], TOITS = ['#d9694f', '#c8553d', '#e07b53', '#8a94a8', '#b9553f', '#6f8fae', '#d98d5a'];
var PARKING = [{ x: 1750, k: 'voiture', c: '#3d8fd1' }, { x: 1804, k: 'voiture', c: '#f5b93a' }, { x: 1864, k: 'fourgon', c: '#f2f0ea' }, { x: 1980, k: 'voiture', c: '#e2533b' }, { x: 2036, k: 'voiture', c: '#4fa866' }];
var lampes = [];
(function () { var x, y;
  for (x = 130; x < W; x += 210) { if (RX.some(function (r) { return Math.abs(r - x) < 80; })) continue; lampes.push([x, RY[0] - DH[0] - 4], [x + 90, RY[0] + DH[0] + T - 2], [x + 40, RY[1] - DH[1] - 4], [x + 130, RY[1] + DH[1] + T - 2]); }
  for (y = 110; y < H; y += 220) { if (RY.some(function (r) { return Math.abs(r - y) < 90; })) continue; RX.forEach(function (r, i) { lampes.push([r - DV - 5, y + i * 30], [r + DV + 5, y + 90 - i * 20]); }); }
})();

function fond(g) {
  var al = alea(11), i, j, k, x, y, c;
  g.fillStyle = '#a9d684'; g.fillRect(-700, -700, W + 1400, H + 1400);
  for (k = 0; k < 420; k++) { g.fillStyle = k % 3 ? 'rgba(255,255,255,.055)' : 'rgba(40,120,60,.07)'; ovale(g, -300 + al() * (W + 600), -300 + al() * (H + 600), 20 + al() * 60, 12 + al() * 30); }
  // trottoirs
  g.fillStyle = '#c9bb9c';
  for (j = 0; j < 2; j++) g.fillRect(-700, RY[j] - DH[j] - T - 1.5, W + 1400, 2 * (DH[j] + T) + 3);
  for (i = 0; i < 3; i++) g.fillRect(RX[i] - DV - T - 1.5, -700, 2 * (DV + T) + 3, H + 1400);
  g.fillRect(1700, 1012, 1400, 53.5);
  g.fillStyle = '#ece2cd';
  for (j = 0; j < 2; j++) g.fillRect(-700, RY[j] - DH[j] - T, W + 1400, 2 * (DH[j] + T));
  for (i = 0; i < 3; i++) g.fillRect(RX[i] - DV - T, -700, 2 * (DV + T), H + 1400);
  g.fillRect(1700, 1012, 1400, 52);
  g.strokeStyle = 'rgba(150,130,100,.22)'; g.lineWidth = 1; g.beginPath();
  for (x = -700; x < W + 700; x += 14) for (j = 0; j < 2; j++) { g.moveTo(x, RY[j] - DH[j] - T); g.lineTo(x, RY[j] - DH[j]); g.moveTo(x, RY[j] + DH[j]); g.lineTo(x, RY[j] + DH[j] + T); }
  for (y = -700; y < H + 700; y += 14) for (i = 0; i < 3; i++) { if (RY.some(function (r, q) { return Math.abs(y - r) < DH[q] + T; })) continue; g.moveTo(RX[i] - DV - T, y); g.lineTo(RX[i] - DV, y); g.moveTo(RX[i] + DV, y); g.lineTo(RX[i] + DV + T, y); }
  g.stroke();
  // chaussée, bordures
  g.fillStyle = '#b9ad93';
  for (j = 0; j < 2; j++) g.fillRect(-700, RY[j] - DH[j] - 2.5, W + 1400, 2 * DH[j] + 5);
  for (i = 0; i < 3; i++) g.fillRect(RX[i] - DV - 2.5, -700, 2 * DV + 5, H + 1400);
  g.beginPath(); g.moveTo(1716, 1010); g.lineTo(2100, 1010); g.lineTo(2086, 1038.5); g.lineTo(1730, 1038.5); g.fill();
  g.fillStyle = '#727a8b';
  for (j = 0; j < 2; j++) g.fillRect(-700, RY[j] - DH[j], W + 1400, 2 * DH[j]);
  for (i = 0; i < 3; i++) g.fillRect(RX[i] - DV, -700, 2 * DV, H + 1400);
  g.fillStyle = '#7b8394'; g.beginPath(); g.moveTo(1719, 1011); g.lineTo(2096, 1011); g.lineTo(2084, 1036); g.lineTo(1731, 1036); g.fill();
  // les coins arrondis
  carrefours.forEach(function (c) { [[-1, -1], [1, -1], [-1, 1], [1, 1]].forEach(function (s) {
    var px = c.x + s[0] * c.bx, py = c.y + s[1] * c.by, R = 11;
    g.fillStyle = '#727a8b'; g.fillRect(Math.min(px, px + s[0] * R), Math.min(py, py + s[1] * R), R, R);
    g.fillStyle = '#ece2cd'; disque(g, px + s[0] * R, py + s[1] * R, R);
    var a0 = Math.atan2(0, -s[0]), a1 = Math.atan2(-s[1], 0); g.strokeStyle = '#b9ad93'; g.lineWidth = 2.5; g.beginPath(); g.arc(px + s[0] * R, py + s[1] * R, R - 1.2, a0, a1, (s[0] * s[1]) > 0); g.stroke();
  }); });
  for (k = 0; k < 900; k++) { g.fillStyle = k % 2 ? 'rgba(255,255,255,.035)' : 'rgba(20,25,40,.05)'; var hor = al() < .5, q = Math.floor(al() * (hor ? 2 : 3)); if (hor) g.fillRect(-300 + al() * (W + 600), RY[q] - DH[q] + al() * 2 * DH[q], 10 + al() * 30, 1.6); else g.fillRect(RX[q] - DV + al() * 2 * DV, -300 + al() * (H + 600), 1.6, 10 + al() * 30); }
  // pistes cyclables de l'avenue
  var bornes = [-700, RX[0] - DV - 30, RX[0] + DV + 30, RX[1] - DV - 30, RX[1] + DV + 30, RX[2] - DV - 30, RX[2] + DV + 30, W + 700];
  for (k = 0; k < 4; k++) [1, -1].forEach(function (s) {
    var xa = bornes[2 * k], xb = bornes[2 * k + 1], yy = RY[0] + s * 37.5;
    g.fillStyle = 'rgba(126,205,160,.5)'; g.fillRect(xa, yy - 7, xb - xa, 14);
    g.strokeStyle = '#f6f2e6'; g.lineWidth = 1.8; g.setLineDash([9, 7]); g.beginPath(); g.moveTo(xa, yy - s * 7.5); g.lineTo(xb, yy - s * 7.5); g.stroke(); g.setLineDash([]);
    for (x = Math.max(xa, 0) + 70; x < Math.min(xb, W) - 40; x += 190) { g.strokeStyle = '#f6f2e6'; g.lineWidth = 1.5; g.beginPath(); g.arc(x - 5, yy + 1.5, 3.2, 0, TAU); g.moveTo(x + 8.2, yy + 1.5); g.arc(x + 5, yy + 1.5, 3.2, 0, TAU); g.moveTo(x - 5, yy + 1.5); g.lineTo(x - 1, yy - 3.5); g.lineTo(x + 3.5, yy - 3.5); g.lineTo(x + 5, yy + 1.5); g.moveTo(x - 1, yy - 3.5); g.lineTo(x + .5, yy + 1.5); g.stroke(); }
  });
  // lignes : axe, lignes d'arrêt
  g.strokeStyle = 'rgba(246,242,230,.9)'; g.lineWidth = 2.4; g.setLineDash([15, 13]); g.beginPath();
  for (j = 0; j < 2; j++) for (k = 0; k < 4; k++) { g.moveTo(bornes[2 * k] + 2, RY[j]); g.lineTo(bornes[2 * k + 1] - 2, RY[j]); }
  var by = [-700, RY[0] - DH[0] - 30, RY[0] + DH[0] + 30, RY[1] - DH[1] - 30, RY[1] + DH[1] + 30, H + 700];
  for (i = 0; i < 3; i++) for (k = 0; k < 3; k++) { g.moveTo(RX[i], by[2 * k] + 2); g.lineTo(RX[i], by[2 * k + 1] - 2); }
  g.stroke(); g.setLineDash([]);
  g.fillStyle = '#f6f2e6';
  carrefours.forEach(function (c) {
    var lh = c.j === 0 ? 30 : c.by;
    if (c.feu) { g.fillRect(c.x - c.bx - 31, c.y + 1, 3, lh - 1); g.fillRect(c.x + c.bx + 28, c.y - lh, 3, lh - 1); }
    g.fillRect(c.x - c.bx, c.y - c.by - 31, c.bx - 1, c.feu ? 3 : 4.5); g.fillRect(c.x + 1, c.y + c.by + 28 - (c.feu ? 0 : 1.5), c.bx - 1, c.feu ? 3 : 4.5);
  });
  // passages piétons
  zebras.forEach(function (z) { var q;
    if (z.sens === 'ns') for (q = z.y + 3; q < z.y + z.h - 5; q += 10.4) g.fillRect(z.x, q, z.w, 5.6);
    else for (q = z.x + 3; q < z.x + z.w - 5; q += 10.4) g.fillRect(q, z.y, 5.6, z.h);
  });
  // arrêts de bus, stationnement
  g.strokeStyle = '#f5c531'; g.lineWidth = 2.2; g.setLineDash([8, 6]);
  g.beginPath(); g.moveTo(690, RY[0] + 29); g.lineTo(806, RY[0] + 29); g.moveTo(1396, RY[0] - 29); g.lineTo(1512, RY[0] - 29); g.stroke(); g.setLineDash([]);
  g.fillStyle = '#f5c531'; g.font = '800 11px ' + POLICE; g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillText('BUS', 748, RY[0] + 16); g.fillText('BUS', 1454, RY[0] - 15);
  g.strokeStyle = 'rgba(246,242,230,.85)'; g.lineWidth = 1.6; g.beginPath(); for (x = 1722; x < 2095; x += 57) { g.moveTo(x, 1013); g.lineTo(x, 1035); } g.stroke();
  // entrées de garage, allées
  g.fillStyle = '#9aa1ae'; g.fillRect(1100, 684, 78, 34); g.fillStyle = '#d8ccb2'; g.fillRect(1072, 684, 28, 34);

  decor(g, al);

  // mobilier de rue
  lampes.forEach(function (l) { lampadaire(g, l[0], l[1]); });
  carrefours.forEach(function (c) { if (c.feu) return; miniPanneau(g, c.x - c.bx - 8, c.y - c.by - 34, 'stop'); miniPanneau(g, c.x + c.bx + 8, c.y + c.by + 36, 'stop'); });
  miniPanneau(g, 742, RY[1] + DH[1] + 8, 'pieton'); miniPanneau(g, 778, RY[1] - DH[1] - 4, 'pieton'); miniPanneau(g, 1322, RY[1] + DH[1] + 8, 'pieton'); miniPanneau(g, 1358, RY[1] - DH[1] - 4, 'pieton');
  miniPanneau(g, 1130, RY[1] + DH[1] + 8, 'ecole'); miniPanneau(g, 1560, RY[1] - DH[1] - 4, 'ecole');
  abribus(g, 760, RY[0] + DH[0] + 23); abribus(g, 1446, RY[0] - DH[0] - 8);
  PARKING.forEach(function (p) { dessinVeh(g, p.k, p.x, 1024, 0, p.c, null, 3); });
}
function abribus(g, x, y) {
  g.fillStyle = 'rgba(30,40,60,.16)'; g.fillRect(x - 24, y - 1, 52, 5);
  g.fillStyle = 'rgba(160,205,225,.75)'; g.fillRect(x - 25, y - 20, 50, 19); g.fillStyle = '#4b5568'; g.fillRect(x - 25, y - 20, 2, 20); g.fillRect(x + 23, y - 20, 2, 20);
  g.fillStyle = '#c58a50'; g.fillRect(x - 17, y - 7, 34, 3); g.fillStyle = '#2f9e8f'; rr(g, x - 28, y - 26, 56, 7, 3); g.fill(); miniPanneau(g, x + 36, y, 'bus');
}
function rangee(g, al, x0, x1, yBas, opts) {
  opts = opts || {}; var x = x0;
  while (x < x1 - 60) {
    var w = Math.min(x1 - x, 78 + Math.floor(al() * 44)), d = 62 + Math.floor(al() * 24), h = opts.h || (al() < .25 ? 54 : 36);
    if (x1 - x - w < 50) w = x1 - x;
    batiment(g, { x: x, y: yBas - d, w: w, d: d, h: h, mur: MURS[Math.floor(al() * MURS.length)], toit: TOITS[Math.floor(al() * TOITS.length)], volet: al() < .6 ? ['#5f8f6b', '#5a7fa8', '#b85c4a', '#8a6a4a'][Math.floor(al() * 4)] : null, sansPorte: opts.sansPorte }, al);
    x += w + 16 + Math.floor(al() * 26);
  }
}
function jardin(g, al, x0, y0, x1, y1, n) {
  for (var k = 0; k < n; k++) { var x = x0 + al() * (x1 - x0), y = y0 + al() * (y1 - y0); if (al() < .22) sapin(g, x, y, 13 + al() * 6); else arbre(g, x, y, 12 + al() * 9, ['#5fae5a', '#6dbb5f', '#4f9f57', '#7cc467', '#e0a84a'][Math.floor(al() * 4.3)]); }
}
function decor(g, al) {
  var k, x;
  // ── rangée du haut (au nord de l'avenue)
  jardin(g, al, 10, 30, 370, 210, 9); rangee(g, al, 14, 372, 330);
  jardin(g, al, 510, 20, 970, 120, 8);
  batiment(g, { x: 520, y: 150, w: 210, d: 92, h: 74, mur: '#f3e3cf', toit: '#aeb6c4', plat: true, porte: '#3f6b8f' }, al);
  batiment(g, { x: 770, y: 246, w: 96, d: 84, h: 44, mur: '#fbe6c8', toit: '#c8553d', sansPorte: true }, al); store(g, 772, 300, 92, '#3f9e7d', '#fdf8ec'); enseigne(g, 'FLEURS', 818, 292, 54, '#3f9e7d', '#fff');
  porte(g, 811, 311, 14, 19, '#3f9e7d'); fleurs(g, 775, 333, 30, 8, al); fleurs(g, 832, 333, 30, 8, al);
  batiment(g, { x: 884, y: 246, w: 86, d: 84, h: 44, mur: '#e8eef2', toit: '#8a94a8', sansPorte: true }, al); store(g, 886, 300, 82, '#5a7fd1', '#fdf8ec'); enseigne(g, 'LIVRES', 927, 292, 50, '#35518f', '#fff'); porte(g, 920, 311, 14, 19, '#35518f');
  // la boulangerie
  jardin(g, al, 1110, 20, 1570, 130, 9);
  batiment(g, { x: 1180, y: 222, w: 150, d: 108, h: 50, mur: '#ffe9c4', toit: '#c8553d', sansPorte: true }, al);
  store(g, 1184, 296, 142, '#e2533b', '#fff6e3'); enseigne(g, 'BOULANGERIE', 1255, 288, 96, '#7a3b22', '#ffe9a8');
  porte(g, 1247, 310, 16, 20, '#7a3b22'); g.fillStyle = '#8fc3de'; g.fillRect(1192, 311, 46, 15); g.fillRect(1272, 311, 46, 15);
  g.fillStyle = '#e0a04a'; for (k = 0; k < 4; k++) { rr(g, 1196 + k * 10, 1 + 313, 7, 11, 3); g.fill(); rr(g, 1276 + k * 10, 314, 7, 11, 3); g.fill(); }
  g.fillStyle = '#fff'; disque(g, 1160, 338, 7); g.fillStyle = '#e2533b'; disque(g, 1160, 338, 3); g.fillStyle = '#c58a50'; g.fillRect(1151, 340, 4, 5); g.fillRect(1165, 340, 4, 5);
  batiment(g, { x: 1470, y: 240, w: 100, d: 90, h: 40, mur: '#f3d9c9', toit: '#6f8fae', volet: '#5a7fa8' }, al); batiment(g, { x: 1108, y: 150, w: 60, d: 60, h: 34, mur: '#fdf1dd', toit: '#d98d5a', sansPorte: true }, al);
  // immeubles
  batiment(g, { x: 1730, y: 120, w: 170, d: 110, h: 86, mur: '#f0e2d4', toit: '#aab3c2', plat: true }, al); batiment(g, { x: 1950, y: 170, w: 150, d: 120, h: 70, mur: '#e8eef2', toit: '#9aa6b8', plat: true, porte: '#b84a3a' }, al);
  batiment(g, { x: 2150, y: 110, w: 190, d: 110, h: 92, mur: '#fbe3c2', toit: '#b3bac6', plat: true }, al); jardin(g, al, 1720, 250, 2390, 335, 10); jardin(g, al, 1720, 10, 2390, 60, 6);
  // ── rangée du milieu
  rangee(g, al, 14, 372, 905); jardin(g, al, 10, 520, 370, 760, 12); rangee(g, al, 20, 360, 640, { sansPorte: true });
  // la placette et la fontaine, la maison de Sacha
  g.fillStyle = '#eadcc0'; rr(g, 520, 510, 440, 150, 26); g.fill(); g.fillStyle = '#d8c7a6'; ovale(g, 740, 590, 52, 34); g.fillStyle = '#8fd0ea'; ovale(g, 740, 588, 44, 27); g.fillStyle = '#c4ecf8'; ovale(g, 734, 583, 20, 10); g.fillStyle = '#b8a888'; disque(g, 740, 584, 7); g.fillStyle = '#e8f8ff'; disque(g, 740, 580, 3.5);
  banc(g, 640, 600); banc(g, 840, 600); banc(g, 740, 648); [[540, 540], [940, 540], [540, 650], [940, 650], [620, 530], [860, 530]].forEach(function (p) { arbre(g, p[0], p[1], 17, '#6dbb5f'); });
  fleurs(g, 570, 610, 40, 12, al); fleurs(g, 880, 610, 40, 12, al);
  rangee(g, al, 512, 690, 905); batiment(g, { x: 705, y: 824, w: 112, d: 81, h: 52, mur: '#fff1cf', toit: '#3f9e8f', volet: '#e2533b', porte: '#e2533b', sansPorte: true }, al);
  porte(g, 753, 884, 15, 21, '#e2533b'); fenetre(g, 722, 884, 13, 13, '#e2533b'); fenetre(g, 787, 884, 13, 13, '#e2533b'); g.fillStyle = '#eadcc0'; g.fillRect(753, 905, 15, 15);
  g.strokeStyle = '#6b4423'; g.lineWidth = 1; g.beginPath(); g.moveTo(800, 905); g.lineTo(803, 880); g.stroke(); g.fillStyle = '#f5b93a'; ovale(g, 803, 873, 6, 7.5); g.fillStyle = '#3d8fd1'; ovale(g, 796, 877, 5, 6.5);
  rangee(g, al, 832, 972, 905); jardin(g, al, 520, 690, 960, 790, 9);
  // l'école
  g.fillStyle = '#d9cdb4'; rr(g, 1176, 520, 392, 392, 14); g.fill();
  g.strokeStyle = '#fff'; g.lineWidth = 1.5; for (k = 0; k < 5; k++) g.strokeRect(1500, 590 + k * 20, 20, 20); g.strokeRect(1490, 570, 40, 20);
  g.strokeStyle = '#f6f2e6'; g.lineWidth = 2; g.beginPath(); g.arc(1290, 640, 40, 0, TAU); g.moveTo(1210, 560); g.lineTo(1370, 560); g.lineTo(1370, 720); g.lineTo(1210, 720); g.closePath(); g.moveTo(1210, 640); g.lineTo(1370, 640); g.stroke();
  [[1200, 540], [1420, 545], [1545, 545], [1448, 690]].forEach(function (p) { arbre(g, p[0], p[1], 18, '#6dbb5f'); }); banc(g, 1420, 600); banc(g, 1420, 660);
  batiment(g, { x: 1196, y: 770, w: 288, d: 130, h: 62, mur: '#ffe7b8', toit: '#d9694f', sansPorte: true, volet: '#3d8fd1' }, al);
  g.fillStyle = '#ffe7b8'; g.fillRect(1310, 824, 60, 24); g.fillStyle = '#d9694f'; g.beginPath(); g.moveTo(1304, 826); g.lineTo(1340, 806); g.lineTo(1376, 826); g.fill();
  enseigne(g, 'ÉCOLE', 1340, 836, 52, '#3d8fd1', '#fff', 11.5); porte(g, 1328, 876, 24, 24, '#3d8fd1');
  g.fillStyle = '#fff'; disque(g, 1340, 853, 6); g.strokeStyle = '#23304a'; g.lineWidth = 1.2; g.beginPath(); g.moveTo(1340, 853); g.lineTo(1340, 849); g.moveTo(1340, 853); g.lineTo(1343, 854); g.stroke();
  g.strokeStyle = '#7b8496'; g.lineWidth = 1.6; g.beginPath(); g.moveTo(1476, 770 - 62); g.lineTo(1476, 770 - 100); g.stroke(); g.fillStyle = '#3558a8'; g.fillRect(1477, 671, 7, 14); g.fillStyle = '#fff'; g.fillRect(1484, 671, 7, 14); g.fillStyle = '#d2232a'; g.fillRect(1491, 671, 7, 14);
  g.fillStyle = '#eadcc0'; g.fillRect(1322, 900, 36, 20);
  g.strokeStyle = '#4f9a78'; g.lineWidth = 2; g.beginPath(); g.moveTo(1178, 912); g.lineTo(1318, 912); g.moveTo(1362, 912); g.lineTo(1566, 912); g.stroke(); g.lineWidth = 1.3; g.beginPath(); for (x = 1180; x < 1566; x += 9) { if (x > 1316 && x < 1364) continue; g.moveTo(x, 916); g.lineTo(x, 905); } g.stroke();
  batiment(g, { x: 1118, y: 590, w: 52, d: 60, h: 34, mur: '#f0e2d4', toit: '#8a94a8', sansPorte: true }, al); arbre(g, 1128, 790, 16); arbre(g, 1126, 880, 15, '#7cc467');
  // la médiathèque et ses voisines
  rangee(g, al, 1712, 2060, 905); jardin(g, al, 1712, 520, 2390, 730, 16); rangee(g, al, 1720, 2380, 640, { sansPorte: true });
  batiment(g, { x: 2090, y: 772, w: 232, d: 128, h: 58, mur: '#dff0f2', toit: '#5f8fae', plat: true, sansPorte: true }, al);
  g.fillStyle = '#9fd4e6'; g.fillRect(2100, 852, 212, 40); g.fillStyle = 'rgba(255,255,255,.5)'; for (k = 0; k < 7; k++) g.fillRect(2104 + k * 30, 852, 9, 40); g.fillStyle = '#35518f'; for (k = 0; k < 8; k++) g.fillRect(2099 + k * 30.3, 852, 2, 40);
  enseigne(g, 'MÉDIATHÈQUE', 2206, 838, 104, '#35518f', '#fff', 11); porte(g, 2194, 876, 24, 24, '#f5b93a'); g.fillStyle = '#eadcc0'; g.fillRect(2190, 900, 32, 20);
  arbre(g, 2350, 880, 16); arbre(g, 2378, 800, 15, '#7cc467');
  // ── rangée du bas
  rangee(g, al, 14, 372, 1180, { sansPorte: true }); jardin(g, al, 10, 1200, 370, 1390, 12);
  g.fillStyle = '#eadcc0'; g.fillRect(608, 1040, 16, 62);
  batiment(g, { x: 560, y: 1100, w: 112, d: 84, h: 50, mur: '#fde6d2', toit: '#3d7fc0', sansPorte: true, volet: '#f5b93a' }, al); haie(g, 520, 1050, 80, 9); haie(g, 632, 1050, 70, 9); fleurs(g, 630, 1066, 30, 9, al);
  g.fillStyle = '#e2533b'; rr(g, 596, 1052, 9, 12, 2); g.fill(); g.fillStyle = '#fff'; g.fillRect(597.5, 1055, 6, 2);
  rangee(g, al, 720, 970, 1180, { sansPorte: true }); jardin(g, al, 510, 1210, 970, 1390, 14); rangee(g, al, 520, 950, 1360, { sansPorte: true });
  parc(g, al);
  // le stade
  g.fillStyle = '#7cc46a'; rr(g, 1990, 1110, 380, 250, 8); g.fill(); for (k = 0; k < 6; k++) { g.fillStyle = k % 2 ? 'rgba(255,255,255,.07)' : 'rgba(0,0,0,.03)'; g.fillRect(1990 + k * 63.3, 1110, 63.3, 250); }
  g.strokeStyle = '#f6f2e6'; g.lineWidth = 2; g.strokeRect(2000, 1120, 360, 230); g.beginPath(); g.moveTo(2180, 1120); g.lineTo(2180, 1350); g.moveTo(2212, 1235); g.arc(2180, 1235, 32, 0, TAU); g.stroke(); g.strokeRect(2000, 1190, 40, 90); g.strokeRect(2320, 1190, 40, 90);
  batiment(g, { x: 1730, y: 1180, w: 200, d: 130, h: 60, mur: '#f3e3cf', toit: '#7f9bb8', plat: true, sansPorte: true }, al); enseigne(g, 'GYMNASE', 1830, 1266, 70, '#e2533b', '#fff'); porte(g, 1818, 1288, 24, 22, '#e2533b');
  [2110, 2170, 2290, 2350].forEach(function (x) { arbre(g, x, 1062, 13, '#6dbb5f'); g.fillStyle = '#b8a888'; }); jardin(g, al, 1720, 1330, 1980, 1395, 5);
}
function parc(g, al) {
  var k;
  g.fillStyle = '#b7e08f'; rr(g, 1104, 1046, 472, 350, 16); g.fill();
  g.strokeStyle = '#efe2c4'; g.lineWidth = 15; g.lineCap = 'round'; g.beginPath(); g.moveTo(1340, 1044); g.quadraticCurveTo(1340, 1150, 1400, 1190); g.quadraticCurveTo(1470, 1230, 1380, 1330); g.lineTo(1340, 1396); g.moveTo(1400, 1190); g.quadraticCurveTo(1300, 1250, 1180, 1250); g.stroke(); g.lineCap = 'butt';
  g.fillStyle = '#c9eaa0'; rr(g, 1140, 1090, 170, 120, 40); g.fill();     // la grande pelouse où l'on joue
  g.fillStyle = '#d8c7a6'; ovale(g, 1482, 1140, 64, 46); g.fillStyle = '#7fcbe8'; ovale(g, 1482, 1138, 56, 39); g.fillStyle = '#b5e6f7'; ovale(g, 1470, 1128, 26, 12);
  g.fillStyle = '#fff'; ovale(g, 1500, 1146, 5, 3.4); disque(g, 1504, 1143, 2.2); g.fillStyle = '#f5b93a'; g.fillRect(1506, 1143, 2.4, 1.2); g.fillStyle = '#6dbb5f'; ovale(g, 1450, 1158, 7, 3.4);
  g.fillStyle = '#f2dfb0'; rr(g, 1150, 1285, 120, 86, 22); g.fill(); g.fillStyle = '#e8cf93'; ovale(g, 1180, 1340, 16, 9);
  g.fillStyle = 'rgba(30,40,60,.16)'; g.fillRect(1216, 1338, 46, 6); g.fillStyle = '#e2533b'; g.fillRect(1240, 1300, 16, 36); g.fillStyle = '#f5b93a'; g.beginPath(); g.moveTo(1240, 1306); g.lineTo(1206, 1340); g.lineTo(1214, 1344); g.lineTo(1240, 1322); g.fill(); g.fillStyle = '#3d8fd1'; g.fillRect(1238, 1294, 20, 8);
  g.strokeStyle = '#5a6378'; g.lineWidth = 2.2; g.beginPath(); g.moveTo(1290, 1340); g.lineTo(1300, 1296); g.lineTo(1352, 1296); g.lineTo(1362, 1340); g.stroke(); g.lineWidth = 1; g.beginPath(); g.moveTo(1314, 1296); g.lineTo(1314, 1322); g.moveTo(1338, 1296); g.lineTo(1338, 1322); g.stroke(); g.fillStyle = '#e2533b'; g.fillRect(1309, 1322, 10, 3); g.fillStyle = '#3d8fd1'; g.fillRect(1333, 1322, 10, 3);
  banc(g, 1420, 1232); banc(g, 1300, 1228); fleurs(g, 1366, 1058, 60, 12, al); fleurs(g, 1254, 1058, 60, 12, al); fleurs(g, 1510, 1290, 44, 14, al);
  [[1124, 1080], [1560, 1080], [1126, 1240], [1556, 1230], [1470, 1330], [1540, 1370], [1120, 1380], [1420, 1380], [1330, 1120], [1560, 1300]].forEach(function (p, i) { if (i % 4 === 3) sapin(g, p[0], p[1], 17); else arbre(g, p[0], p[1], 18 + (i % 3) * 3, i % 2 ? '#6dbb5f' : '#57a85a'); });
  g.strokeStyle = '#3f8f6b'; g.lineWidth = 2; g.beginPath(); g.moveTo(1106, 1046); g.lineTo(1318, 1046); g.moveTo(1362, 1046); g.lineTo(1574, 1046); g.stroke(); g.lineWidth = 1.3; g.beginPath(); for (k = 1108; k < 1574; k += 9) { if (k > 1316 && k < 1364) continue; g.moveTo(k, 1050); g.lineTo(k, 1039); } g.stroke();
  enseigne(g, 'PARC', 1340, 1062, 40, '#3f8f6b', '#fff', 10);
}

/* ───────────────────────── ce qui bouge : véhicules et personnages ───────────────────────── */

function dessinVeh(g, genre, x, y, a, coul, v, style) {
  var G = GENRES[genre], L = G.L, l = G.l, ca = Math.cos(a), sa = Math.sin(a), t = etat.heure;
  g.save(); g.translate(x, y); g.rotate(a); if (v && v.ech) g.scale(v.ech, v.ech);
  var ux = -sa, uy = -ca;                       // « vers le haut de l'écran » dans le repère du véhicule
  function haut(k) { g.translate(ux * k, uy * k); }
  if (genre === 'velo' || genre === 'moto') {
    var m = genre === 'moto';
    g.fillStyle = 'rgba(30,40,60,.22)'; g.save(); g.translate(-ux * 3 + 2, -uy * 3); ovale(g, 0, 0, L * .5, 4); g.restore();
    g.strokeStyle = '#2b3140'; g.lineCap = 'round'; g.lineWidth = m ? 5 : 3; g.beginPath(); g.moveTo(-L / 2, 0); g.lineTo(-L / 2 + 8, 0); g.moveTo(L / 2 - 8, 0); g.lineTo(L / 2, 0); g.stroke();
    g.strokeStyle = coul; g.lineWidth = m ? 6 : 2.4; g.beginPath(); g.moveTo(-L / 2 + 6, 0); g.lineTo(L / 2 - 6, 0); g.stroke();
    g.strokeStyle = '#2b3140'; g.lineWidth = 2; g.beginPath(); g.moveTo(L / 2 - 8, -5.5); g.lineTo(L / 2 - 8, 5.5); g.stroke(); g.lineCap = 'butt';
    haut(4); if (v && v.bras) { g.strokeStyle = v.habit || '#3d8fd1'; g.lineWidth = 3.4; g.lineCap = 'round'; g.beginPath(); g.moveTo(-2, v.bras * 5); g.lineTo(-2, v.bras * 17); g.stroke(); g.lineCap = 'butt'; g.fillStyle = '#f6d3b3'; disque(g, -2, v.bras * 18, 2.2); }
    g.fillStyle = v && v.habit || '#3d8fd1'; ovale(g, -2, 0, 5.4, 7); g.fillStyle = '#f6d3b3'; disque(g, L / 2 - 9, -5, 1.8); disque(g, L / 2 - 9, 5, 1.8);
    haut(3); g.fillStyle = m ? '#2b3140' : (v && v.casque || '#ffd23f'); disque(g, 1, 0, 4.6); g.fillStyle = 'rgba(255,255,255,.4)'; disque(g, 2, -1.4, 1.6);
    g.restore(); return;
  }
  g.fillStyle = 'rgba(30,40,60,.24)'; g.save(); g.translate(-ux * 4 + 2 * ca, -uy * 4 - 2 * sa); rr(g, -L / 2, -l / 2, L, l, 7); g.fill(); g.restore();
  var sombre = teinte(coul, -.28);
  g.fillStyle = '#2b3140'; rr(g, -L / 2 + 1, -l / 2, L - 2, l, 6); g.fill();
  g.fillStyle = sombre; rr(g, -L / 2, -l / 2 + .5, L, l - 1, 6); g.fill();
  haut(2.4);
  if (genre === 'voiture') {
    g.fillStyle = coul; rr(g, -L / 2, -l / 2, L, l, 7); g.fill();
    g.fillStyle = teinte(coul, .18); rr(g, L * .16, -l / 2 + 2, L * .3, l - 4, 5); g.fill();
    haut(2.2);
    g.fillStyle = '#34435e'; rr(g, -L * .34, -l / 2 + 2.2, L * .56, l - 4.4, 5); g.fill();
    g.fillStyle = teinte(coul, .1); rr(g, -L * .22, -l / 2 + 3.4, L * .3, l - 6.8, 3.5); g.fill();
    g.fillStyle = 'rgba(190,225,245,.75)'; g.beginPath(); g.moveTo(L * .1, -l / 2 + 4); g.lineTo(L * .2, -l / 2 + 3.4); g.lineTo(L * .2, l / 2 - 3.4); g.lineTo(L * .1, l / 2 - 4); g.fill();
    haut(-2.2);
  } else if (genre === 'fourgon') {
    g.fillStyle = coul; rr(g, -L / 2, -l / 2, L, l, 5); g.fill(); haut(3);
    g.fillStyle = teinte(coul, .12); rr(g, -L / 2 + 1, -l / 2 + 1, L * .7, l - 2, 3); g.fill();
    g.fillStyle = '#34435e'; rr(g, L * .22, -l / 2 + 2, L * .14, l - 4, 3); g.fill(); g.fillStyle = 'rgba(190,225,245,.7)'; g.fillRect(L * .27, -l / 2 + 3.5, L * .07, l - 7); haut(-3);
  } else if (genre === 'camion') {
    g.fillStyle = '#3a4150'; g.fillRect(L * .2, -4, 8, 8);
    g.fillStyle = coul; rr(g, L * .26, -l / 2 + 1, L * .24, l - 2, 5); g.fill();
    haut(1.6); g.fillStyle = '#34435e'; rr(g, L * .37, -l / 2 + 3, L * .09, l - 6, 2.5); g.fill(); g.fillStyle = teinte(coul, .2); rr(g, L * .27, -l / 2 + 3, L * .1, l - 6, 2.5); g.fill(); haut(-1.6);
    g.fillStyle = '#d5d9e0'; rr(g, -L / 2, -l / 2, L * .72, l, 3); g.fill(); haut(4); g.fillStyle = '#f4f2ec'; rr(g, -L / 2, -l / 2, L * .72, l, 3); g.fill();
    g.strokeStyle = 'rgba(0,0,0,.08)'; g.lineWidth = 1; g.beginPath(); for (var k = 1; k < 5; k++) { g.moveTo(-L / 2 + L * .144 * k, -l / 2); g.lineTo(-L / 2 + L * .144 * k, l / 2); } g.stroke(); haut(-4);
  } else if (genre === 'bus') {
    g.fillStyle = coul; rr(g, -L / 2, -l / 2, L, l, 6); g.fill(); haut(4);
    g.fillStyle = '#f7f5ee'; rr(g, -L / 2 + 1, -l / 2 + 1.5, L - 8, l - 3, 5); g.fill();
    g.fillStyle = coul; g.fillRect(-L / 2 + 6, -1.5, L - 22, 3);
    g.fillStyle = '#c9ced8'; rr(g, -L * .3, -6, 15, 12, 2); g.fill(); rr(g, L * .1, -6, 15, 12, 2); g.fill();
    g.fillStyle = '#34435e'; rr(g, L / 2 - 9, -l / 2 + 2, 6, l - 4, 2.5); g.fill(); g.fillStyle = 'rgba(190,225,245,.7)'; g.fillRect(L / 2 - 7.5, -l / 2 + 3.5, 3, l - 7); haut(-4);
  }
  // phares, feux arrière, clignotant
  var nuit = etat.nuit > .3;
  g.fillStyle = nuit ? '#fff7c2' : '#fff3b0'; disque(g, L / 2 - 1.5, -l / 2 + 4, 2); disque(g, L / 2 - 1.5, l / 2 - 4, 2);
  g.fillStyle = v && v.frein || nuit ? '#ff3b30' : '#b5332b'; g.fillRect(-L / 2 - .5, -l / 2 + 2.5, 2.2, 4); g.fillRect(-L / 2 - .5, l / 2 - 6.5, 2.2, 4);
  if (v && v.suiv && (v.suiv.virage || v.voie.virage) && (v.voie.virage || v.voie.L - v.s < 150) && Math.floor(t * 3) % 2 === 0) { g.fillStyle = '#ffa51f'; disque(g, L / 2 - 2, l / 2 - 1, 2.4); disque(g, -L / 2 + 2, l / 2 - 1, 2.4); }
  if (v && v.recul && Math.floor(t * 3) % 2 === 0) { g.fillStyle = '#fff'; disque(g, -L / 2 + 1, -l / 2 + 8, 2); disque(g, -L / 2 + 1, l / 2 - 8, 2); }
  g.restore();
}

// un personnage debout, les pieds en (x, y)
function perso(g, p) {
  var s = p.ech || 1, x = p.x, y = p.y, m = p.bouge ? Math.sin(p.ph || 0) : 0, saut = p.saut || 0, dx = p.dx || 0, dy = p.dy == null ? 1 : p.dy, dos = dy < -.3, cote = Math.abs(dx) > .5 ? (dx > 0 ? 1 : -1) : 0;
  g.fillStyle = 'rgba(30,40,60,.24)'; ovale(g, x + 1, y + .5, 7 * s, 3 * s);
  if (p.halo) { g.strokeStyle = p.halo; g.lineWidth = 2.5; g.beginPath(); g.ellipse(x, y, 13 * s, 6 * s, 0, 0, TAU); g.stroke(); }
  y -= saut;
  g.fillStyle = p.pantalon || '#3b4a6b';
  rr(g, x - 3.6 * s, y - 7 * s - Math.max(0, m) * 2 * s, 3.1 * s, 7 * s, 1.4 * s); g.fill(); rr(g, x + .5 * s, y - 7 * s - Math.max(0, -m) * 2 * s, 3.1 * s, 7 * s, 1.4 * s); g.fill();
  var by = y - 18.5 * s - Math.abs(m) * .7 * s;
  if (p.sac && !dos && cote) { g.fillStyle = p.sac; rr(g, x - cote * 7.5 * s, by + 1.5 * s, 4.5 * s, 8 * s, 2 * s); g.fill(); }
  g.fillStyle = p.manteau; rr(g, x - 5 * s, by, 10 * s, 13 * s, 4.2 * s); g.fill();
  if (p.gilet) { g.fillStyle = '#e8f227'; rr(g, x - 5 * s, by + 1 * s, 10 * s, 10 * s, 3.5 * s); g.fill(); g.fillStyle = '#dfe6ea'; g.fillRect(x - 5 * s, by + 5 * s, 10 * s, 1.8 * s); g.fillRect(x - 5 * s, by + 8.2 * s, 10 * s, 1.4 * s); }
  if (p.bandes) { g.fillStyle = '#f4f7fa'; g.fillRect(x - 5 * s, by + 6 * s, 10 * s, 1.6 * s); }
  g.fillStyle = teinte(p.manteau.charAt(0) === '#' ? p.manteau : '#888888', -.15); disque(g, x - 5.4 * s, by + 5.5 * s + m * 1.4 * s, 1.9 * s); disque(g, x + 5.4 * s, by + 5.5 * s - m * 1.4 * s, 1.9 * s);
  if (p.sac && dos) { g.fillStyle = p.sac; rr(g, x - 3.6 * s, by + 1.5 * s, 7.2 * s, 9 * s, 2.4 * s); g.fill(); g.fillStyle = 'rgba(255,255,255,.35)'; g.fillRect(x - 2 * s, by + 5.5 * s, 4 * s, 1.2 * s); }
  var hx = x + cote * 1.2 * s + (p.tete || 0) * 1.8 * s, hy = by - 3.4 * s;
  g.fillStyle = p.peau; disque(g, hx, hy, 5 * s);
  g.fillStyle = p.cheveux; g.beginPath(); if (dos) g.arc(hx, hy, 5.1 * s, 0, TAU); else g.arc(hx, hy - .4 * s, 5.1 * s, Math.PI * 1.02, TAU * .995); g.fill();
  if (p.bonnet) { g.fillStyle = p.bonnet; g.beginPath(); g.arc(hx, hy - .6 * s, 5.4 * s, Math.PI, TAU); g.fill(); g.fillRect(hx - 5.6 * s, hy - 1.4 * s, 11.2 * s, 2.2 * s); g.fillStyle = '#fff'; disque(g, hx, hy - 6.4 * s, 2 * s); }
  if (p.casque) { g.fillStyle = p.casque; g.beginPath(); g.arc(hx, hy - .4 * s, 5.8 * s, Math.PI * .95, TAU * 1.01); g.fill(); g.fillStyle = 'rgba(255,255,255,.5)'; g.fillRect(hx - 3 * s, hy - 4.6 * s, 6 * s, 1.1 * s); }
  if (!dos) { var ox = (cote + (p.tete || 0)) * 1.5 * s; g.fillStyle = '#23304a'; disque(g, hx - 1.8 * s + ox, hy + .6 * s, .8 * s); disque(g, hx + 1.8 * s + ox, hy + .6 * s, .8 * s); }
  if (p.kepi) { g.fillStyle = '#23407a'; g.beginPath(); g.arc(hx, hy - 1 * s, 5.4 * s, Math.PI, TAU); g.fill(); g.fillRect(hx - 6.4 * s, hy - 1.8 * s, 12.8 * s, 1.8 * s); g.fillStyle = '#ffd23f'; disque(g, hx, hy - 3.6 * s, 1.1 * s); }
}
function dessinFeu(g, x, y, c, axe) {
  poteau(g, x, y, 20);
  g.fillStyle = '#2b3140'; rr(g, x - 4.5, y - 42, 9, 23, 3); g.fill();
  var e = c.etat, rouge = e !== axe && e !== 'o' + axe, orange = e === 'o' + axe, vert = e === axe;
  g.fillStyle = rouge ? '#ff3b30' : '#5a2a2a'; disque(g, x, y - 37.5, 2.9); g.fillStyle = orange ? '#ffb020' : '#5a4a22'; disque(g, x, y - 30.5, 2.9); g.fillStyle = vert ? '#3ddc6a' : '#1f4a30'; disque(g, x, y - 23.5, 2.9);
  if (rouge || vert || orange) { g.fillStyle = rouge ? 'rgba(255,59,48,.25)' : orange ? 'rgba(255,176,32,.25)' : 'rgba(61,220,106,.25)'; disque(g, x, rouge ? y - 37.5 : orange ? y - 30.5 : y - 23.5, 5.5); }
}
function dessinBonhomme(g, x, y, z) {
  poteau(g, x, y, 12); var v = bonhomme(z);
  g.fillStyle = '#2b3140'; rr(g, x - 4, y - 27, 8, 15.5, 2.5); g.fill();
  g.fillStyle = v ? '#4a2626' : '#ff3b30'; disque(g, x, y - 23, 2.5); g.fillStyle = v ? '#3ddc6a' : '#1f4a30'; disque(g, x, y - 16, 2.5);
  g.fillStyle = v ? 'rgba(61,220,106,.28)' : 'rgba(255,59,48,.28)'; disque(g, x, v ? y - 16 : y - 23, 5);
}

var acteurs = [], calques = [], liste = [];
function parY(a, b) { return a.y - b.y; }
function vie(g, x0, y0, x1, y1) {
  var i, n = 0, o;
  for (i = 0; i < calques.length; i++) calques[i](g);
  function met(y, f, d) { o = liste[n] || (liste[n] = {}); o.y = y; o.f = f; o.d = d; n++; }
  for (i = 0; i < vehs.length; i++) { o = vehs[i]; if (o.x > x0 - 70 && o.x < x1 + 70 && o.y > y0 - 70 && o.y < y1 + 70) met(o.y + (o.genre === 'velo' ? 0 : 6), 0, o); }
  for (i = 0; i < pietons.length; i++) { o = pietons[i]; if (o.x > x0 - 30 && o.x < x1 + 30 && o.y > y0 - 10 && o.y < y1 + 50) met(o.y, 1, o); }
  for (i = 0; i < acteurs.length; i++) { o = acteurs[i]; if (!o.cache) met(o.y + (o.genre && o.genre !== 'velo' ? 6 : 0) + (o.dessus || 0), o.dessin ? 3 : o.genre ? 0 : 1, o); }
  carrefours.forEach(function (c) {
    if (!c.feu || c.x < x0 - 120 || c.x > x1 + 120 || c.y < y0 - 120 || c.y > y1 + 150) return;
    met(c.y + c.by + 8, 2, { c: c, x: c.x - c.bx - 32, y: c.y + c.by + 8, axe: 'h' }); met(c.y - c.by - 4, 2, { c: c, x: c.x + c.bx + 32, y: c.y - c.by - 4, axe: 'h' });
    met(c.y - c.by - 30, 2, { c: c, x: c.x - c.bx - 6, y: c.y - c.by - 30, axe: 'v' }); met(c.y + c.by + 34, 2, { c: c, x: c.x + c.bx + 6, y: c.y + c.by + 34, axe: 'v' });
    for (var d in c.zeb) { var z = c.zeb[d];
      if (z.sens === 'ns') { met(z.y - 5, 4, { z: z, x: z.x + z.w / 2 + (d === 'O' ? 6 : -6), y: z.y - 5 }); met(z.y + z.h + 9, 4, { z: z, x: z.x + z.w / 2 + (d === 'O' ? 6 : -6), y: z.y + z.h + 9 }); }
      else { met(z.y + z.h / 2 + 4, 4, { z: z, x: z.x - 7, y: z.y + z.h / 2 + (d === 'N' ? -2 : 8) }); met(z.y + z.h / 2 + 4, 4, { z: z, x: z.x + z.w + 7, y: z.y + z.h / 2 + (d === 'N' ? -2 : 8) }); }
    }
  });
  liste.length = n; liste.sort(parY);
  for (i = 0; i < n; i++) { o = liste[i]; var d = o.d;
    if (o.f === 0) { var dec = d.genre === 'velo' && !d.sansDecalage ? 8 : 0; dessinVeh(g, d.genre, d.x - Math.sin(d.a) * dec, d.y + Math.cos(d.a) * dec, d.a, d.coul, d, d.style); }
    else if (o.f === 1) perso(g, d); else if (o.f === 2) dessinFeu(g, d.x, d.y, d.c, d.axe); else if (o.f === 4) dessinBonhomme(g, d.x, d.y, d.z); else d.dessin(g, d);
  }
  for (i = 0; i < dessus.length; i++) dessus[i](g);
}
var dessus = [];

/* ───────────────────────── la caméra et les trois calques (fond, vie, nuit) ───────────────────────── */

var cFond, cVie, cNuit, gF, gV, gN, image = null, MARGE = 320, ECH = .8;
var vue = { w: 800, h: 600, dpr: 1 }, cam = { x: W / 2, y: H / 2, z: .5 }, trajet = null, fondSale = true, camBouge = false, netAFaire = 0;

function cuire() {
  image = document.createElement('canvas'); image.width = Math.round((W + 2 * MARGE) * ECH); image.height = Math.round((H + 2 * MARGE) * ECH);
  var g = image.getContext('2d'); g.setTransform(ECH, 0, 0, ECH, MARGE * ECH, MARGE * ECH); fond(g); fondSale = true;
}
function taille(w, h, dpr) {
  vue.w = w; vue.h = h; vue.dpr = dpr;
  [cFond, cVie].forEach(function (c) { c.width = Math.round(w * dpr); c.height = Math.round(h * dpr); });
  cNuit.width = Math.ceil(w / 4); cNuit.height = Math.ceil(h / 4); fondSale = true;
}
function viser(x, y, z, duree) {
  if (etat.calme || !duree) { cam.x = x; cam.y = y; cam.z = z; trajet = null; fondSale = true; camBouge = false; netAFaire = 1; return; }
  trajet = { x0: cam.x, y0: cam.y, z0: cam.z, x1: x, y1: y, z1: z, t: 0, d: duree };
}
function cadrer(r, marges, duree) {
  marges = marges || {}; var h = marges.haut || 0, b = marges.bas || 0, ga = marges.gauche || 0, dr = marges.droite || 0;
  var lw = Math.max(120, vue.w - ga - dr), lh = Math.max(120, vue.h - h - b), z = Math.min(lw / r.w, lh / r.h); z = Math.min(z, marges.zmax || 2.6);
  viser(r.x + r.w / 2 - (ga - dr) / 2 / z, r.y + r.h / 2 - (h - b) / 2 / z, z, duree);
}
function camPas(dt) {
  if (!trajet) return;
  trajet.t += dt / trajet.d; var t = Math.min(1, trajet.t), e = t < .5 ? 2 * t * t : 1 - Math.pow(-2 * t + 2, 2) / 2;
  cam.x = trajet.x0 + (trajet.x1 - trajet.x0) * e; cam.y = trajet.y0 + (trajet.y1 - trajet.y0) * e; cam.z = Math.exp(Math.log(trajet.z0) + (Math.log(trajet.z1) - Math.log(trajet.z0)) * e);
  camBouge = true; fondSale = true;
  if (t >= 1) { trajet = null; camBouge = false; netAFaire = 1; }
}
function versEcran(x, y) { return { x: (x - cam.x) * cam.z + vue.w / 2, y: (y - cam.y) * cam.z + vue.h / 2 }; }
function versMonde(x, y) { return { x: (x - vue.w / 2) / cam.z + cam.x, y: (y - vue.h / 2) / cam.z + cam.y }; }

function dessiner() {
  var z = cam.z * vue.dpr, tx = cFond.width / 2 - cam.x * z, ty = cFond.height / 2 - cam.y * z;
  if (fondSale) {
    gF.setTransform(1, 0, 0, 1, 0, 0); gF.fillStyle = '#a9d684'; gF.fillRect(0, 0, cFond.width, cFond.height);
    gF.setTransform(z, 0, 0, z, tx, ty);
    if (camBouge || !netAFaire) gF.drawImage(image, -MARGE, -MARGE, W + 2 * MARGE, H + 2 * MARGE);
    else { fond(gF); netAFaire = 0; }
    fondSale = false;
    if (netAFaire) fondSale = true;      // l'image nette se dessine au tour suivant, une fois la caméra posée
  }
  gV.setTransform(1, 0, 0, 1, 0, 0); gV.clearRect(0, 0, cVie.width, cVie.height); gV.setTransform(z, 0, 0, z, tx, ty);
  var a = versMonde(0, 0), b = versMonde(vue.w, vue.h);
  vie(gV, a.x, a.y, b.x, b.y);
  if (etat.nuit > 0.01) {
    cNuit.style.display = 'block'; var q = cam.z / 4;
    gN.setTransform(1, 0, 0, 1, 0, 0); gN.globalCompositeOperation = 'source-over'; gN.clearRect(0, 0, cNuit.width, cNuit.height);
    gN.fillStyle = 'rgba(14,20,58,' + (.8 * etat.nuit) + ')'; gN.fillRect(0, 0, cNuit.width, cNuit.height);
    gN.globalCompositeOperation = 'destination-out'; gN.setTransform(q, 0, 0, q, cNuit.width / 2 - cam.x * q, cNuit.height / 2 - cam.y * q);
    var halo = function (x, y, r, f) { if (x < a.x - r || x > b.x + r || y < a.y - r || y > b.y + r) return; var gr = gN.createRadialGradient(x, y, 0, x, y, r); gr.addColorStop(0, 'rgba(0,0,0,' + f + ')'); gr.addColorStop(1, 'rgba(0,0,0,0)'); gN.fillStyle = gr; gN.fillRect(x - r, y - r, 2 * r, 2 * r); };
    lampes.forEach(function (l) { halo(l[0], l[1] - 6, 100, .8); });
    vehs.concat(acteurs.filter(function (o) { return o.genre && o.phares !== false; })).forEach(function (v) { var G = GENRES[v.genre]; if (v.genre === 'velo') { halo(v.x + Math.cos(v.a) * 26, v.y + Math.sin(v.a) * 26, 30, .6); return; } halo(v.x + Math.cos(v.a) * (G.L / 2 + 44), v.y + Math.sin(v.a) * (G.L / 2 + 44), 72, .85); halo(v.x, v.y, 34, .45); });
    lueurs.forEach(function (l) { halo(l.x, l.y, l.r, l.f); });
  } else if (cNuit.style.display !== 'none') cNuit.style.display = 'none';
}
var lueurs = [];

function init(a, b, c) {
  cFond = a; cVie = b; cNuit = c; gF = a.getContext('2d', { alpha: false }); gV = b.getContext('2d'); gN = c.getContext('2d');
  cuire();
  for (var k in GENRES) for (var i = 0; i < GENRES[k].n; i++) { var r = pioche(voies.filter(function (v) { return v.type === 'route' && (k === 'bus' ? v.avenue : k === 'velo' ? !v.avenue : true); })); var s = 40 + hasard() * (r.L - 120); if (r.vehs.every(function (x) { return Math.abs(x.s - s) > 110; })) naitre(k, r, s); }
  for (i = 0; i < 18; i++) nouveauPieton();
  for (i = 0; i < 160; i++) pas(.1);
}
// faire entrer un véhicule au début d'une voie, si la place est libre
function injecter(r, genre, opts) { if (!libreAuDebut(r)) return null; for (var i = 0; i < r.depuis.length; i++) if (r.depuis[i].vehs.length) return null; return naitre(genre || 'voiture', r, 0, opts); }
// les véhicules qui arrivent vers un point : distance le long de leur route, vitesse
function approche(x, y, rayon) {
  var l = [];
  vehs.forEach(function (v) { var ca = Math.cos(v.a), sa = Math.sin(v.a), dx = x - v.x, dy = y - v.y, lon = dx * ca + dy * sa - v.L / 2, lat = Math.abs(dy * ca - dx * sa); if (lon > -v.L && lon < rayon && lat < 17) l.push({ v: v, d: lon, cote: ca > .5 ? 'gauche' : ca < -.5 ? 'droite' : sa > 0 ? 'haut' : 'bas' }); });
  return l;
}

return {
  W: W, H: H, RX: RX, RY: RY, DH: DH, DV: DV, C: C, Z: Z, carrefours: carrefours, zebras: zebras, voies: voies, vehs: vehs, pietons: pietons, acteurs: acteurs, calques: calques, dessus: dessus, corps: corps, lueurs: lueurs, etat: etat, cam: cam, vue: vue, GENRES: GENRES, PARKING: PARKING,
  init: init, taille: taille, pas: function (dt) { camPas(dt); pas(dt); }, dessiner: dessiner, viser: viser, cadrer: cadrer, versEcran: versEcran, versMonde: versMonde, enMouvement: function () { return !!trajet; },
  bonhomme: bonhomme, reste: reste, zebraDegage: zebraDegage, approche: approche, naitre: naitre, injecter: injecter, retirer: retirer, perso: perso, dessinVeh: dessinVeh, recuire: function () { cuire(); netAFaire = 1; },
  densite: function (d) { densite = d; }, rr: rr, disque: disque, ovale: ovale, POLICE: POLICE
};
})();
