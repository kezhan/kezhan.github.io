#!/usr/bin/env node
// node ecriture/verifier.js [--graine=1] [--fois=2] [--langue=de] [--detail] : mesure le juge d'écriture (juge.js), sans navigateur, en trois processus.
// Des milliers de tracés FABRIQUÉS : aucune main d'enfant, et c'est la limite de cette mesure. Ils sont déformés lettre par lettre (taille, pente,
// place, ondulation, rondeurs molles), tremblés, levés ou liés, en script, attaché court, attaché Seyès ou mélangé.
//   justes : doivent être acceptés ('bien' ou 'presque') ; « redemandés » ('doute') n'est pas compté faux, mais ce n'est pas accepté.
//   faux : ne doivent pas être acceptés.
// La grille de passage est en bas (EXIGE). Une autre graine donne d'autres mains : le résultat doit tenir.
'use strict';
var path = require('path'), cp = require('child_process');
global.window = global; ['cursive', 'regard', 'chinois', 'lettres', 'juge'].forEach(function (f) { require(path.join(__dirname, f + '.js')); });
var L = global.LettresEcrites, C = global.Cursive, J = global.Juge, TC = global.TraitsChinois;
function opt(n, d) { var a = process.argv.filter(function (x) { return x.indexOf('--' + n + '=') === 0; })[0]; return a ? a.split('=')[1] : d; }
var GRAINE = +opt('graine', 1), FOIS = +opt('fois', 1), DETAIL = process.argv.indexOf('--detail') >= 0, TOUS = process.argv.indexOf('--tous') >= 0, PART = opt('part', ''), SEULE = opt('langue', '');

var MOTS = {
  fr: 'chat lune vélo école garçon forêt hibou cœur œuf île neige kiwi jupe quatre fenêtre bonjour maïs où zèbre examen Noël façade dragon pomme voiture'.split(' '),
  de: 'Apfel Hund Katze Straße über schön Mädchen Bär Fuß Vogel Zug Jahr Milch Quark weiß Tür König Wurst grün zwölf ich und Schiff'.split(' '),
  lb: 'Kaz Hond Moien Äppel schéin Kanner ginn Kéis Schoul Buch Vëlo Blumm Zuch Häerz wäiss gréng Päerd néng Léift Mëllech'.split(' '),
  en: 'cat dog apple queen fox jump yellow zebra house bird milk hand view box Monday six kite please water green'.split(' '),
  es: 'niño señor árbol mañana café pingüino ratón queso casa jirafa luz kilo azúcar ¿Qué? ¡Hola! boca perro zapato examen león'.split(' ')
};
var VOISINES = { a: 'ou', o: 'ae', n: 'um', u: 'n', b: 'd', d: 'b', c: 'o', e: 'co', m: 'n', p: 'q', q: 'p', h: 'n', l: 'e', g: 'q', r: 'n', i: 'e', s: 'e', t: 'e', v: 'n' };

var s = 1; function graine(n) { s = (n * 2654435761) >>> 0; } function alea() { s = (s + 0x6D2B79F5) >>> 0; var t = s; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }
function entre(a, b) { return a + (b - a) * alea(); } function gauss() { return (alea() + alea() + alea() + alea() - 2) * 1.2; } function un(l) { return l[Math.floor(alea() * l.length)]; }

// une main : chaque lettre reçoit sa petite erreur de taille, de place et de forme ; puis la main entière tremble, penche et change de taille
function main(txt, style, h) {
  h = Object.assign({ jeu: 1, tremble: 3, taille: 1, pente: 0, leve: 0, base: 5 }, h);
  var P = L.pose(txt, style), lieu = h.abime ? h.abime(P, txt, style) : null, tr = [], a = {}, ph = [entre(0, 6.3), entre(0, 6.3), entre(0, 6.3), entre(0, 6.3)], derive = 0;
  if (h.abime && !lieu) return null;
  function lettreA(x) { var m = null, d = 1e9; P.lettres.forEach(function (l) { var e = x < l.x0 ? l.x0 - x : x > l.x1 ? x - l.x1 : 0; if (e < d) { d = e; m = l; } }); return m || { i: 0, x0: 0, x1: 1 }; }
  P.lettres.forEach(function (l, k) { derive += style === 'script' ? gauss() * 9 * h.jeu : 0; a[l.i] = { kx: 1 + gauss() * 0.09 * h.jeu, ky: 1 + gauss() * 0.07 * h.jeu, dx: derive, dy: gauss() * h.base * h.jeu, c: (l.x0 + l.x1) / 2, w: [entre(0, 6.3), entre(0, 6.3)], p: gauss() * 0.05 * h.jeu }; });
  function bouge(p, l) { var q = a[l.i], x = q.c + (p.x - q.c) * q.kx, y = p.y * q.ky, am = 4.5 * h.jeu; return { x: x + q.dx + q.p * -y + am * Math.sin(y / 38 + q.w[0]), y: y + q.dy + am * Math.sin(x / 34 + q.w[1]) }; }
  P.traits.forEach(function (t) {
    var pts = C.regulier(t.pts, 5), cum = 0, o;
    if (t.i !== undefined) { var l = P.lettres.filter(function (x) { return x.i === t.i; })[0]; o = pts.map(function (p) { return bouge(p, l); }); }
    else {                               // le fil d'un mot attaché : on passe en douceur d'une lettre à la suivante
      o = pts.map(function (p, i) { var sx = 0, sy = 0, n = 0; for (var k = -4; k <= 4; k += 2) { var z = pts[Math.max(0, Math.min(pts.length - 1, i + k))], b = bouge(z, lettreA(z.x)); sx += b.x - z.x; sy += b.y - z.y; n++; } return { x: p.x + sx / n, y: p.y + sy / n }; });
    }
    if (t.m) { var mx = gauss() * 8 * h.jeu, my = gauss() * 7 * h.jeu; o = o.map(function (p) { return { x: p.x + mx, y: p.y + my }; }); if (o.length === 1) o = [o[0], { x: o[0].x + entre(-5, 8), y: o[0].y + entre(2, 9) }]; }
    else if (o.length > 4) { for (var r = 0; r < Math.round((h.mou || 0) * 4); r++) o = o.map(function (p, i) { if (!i || i === o.length - 1) return p; return { x: (o[i - 1].x + 2 * p.x + o[i + 1].x) / 4, y: (o[i - 1].y + 2 * p.y + o[i + 1].y) / 4 }; }); }
    o = o.map(function (p, i) { if (i) cum += Math.hypot(p.x - o[i - 1].x, p.y - o[i - 1].y); return { x: p.x + h.tremble * Math.sin(cum / 14 + ph[0]) * 0.6 + h.tremble * Math.sin(cum / 6.5 + ph[1]) * 0.3 + gauss() * h.tremble * 0.12, y: p.y + h.tremble * Math.sin(cum / 12 + ph[2]) * 0.6 + h.tremble * Math.sin(cum / 7 + ph[3]) * 0.3 + gauss() * h.tremble * 0.12 }; });
    if (h.leve && !t.m && o.length > 60 && style !== 'script') { var bouts = [], d = 0; while (d < o.length - 1) { var f = Math.min(o.length, d + Math.round(entre(45, 130))); if (o.length - f < 14) f = o.length; bouts.push(o.slice(d, f)); d = f - 1; } bouts.forEach(function (b) { if (b.length > 1) tr.push(b); }); } else tr.push(o);
  });
  if (h.points) tr = tr.map(function (t) { return t.length < 8 ? t : t.filter(function (_, i) { return i % h.points === 0 || i === t.length - 1; }); });
  function fin(p) { return { x: (p.x - p.y * h.pente) * h.taille, y: p.y * h.taille + (h.dy || 0) }; }
  var r = tr.map(function (t) { return t.map(fin); }); if (lieu) { var la = P.lettres.filter(function (l) { return l.i === lieu.i; })[0]; r.lieu = { i: lieu.i, code: lieu.code, ou: fin(la ? bouge(lieu.ou, la) : lieu.ou) }; } return r;
}
// ---------- abîmer UN endroit connu : le maître doit le nommer, et le montrer là ----------
// où est la lettre de rang i dans les traits du modèle : [{ t: trait, a, b }]
function zone(P, txt, style, i) {
  if (style === 'script') return P.traits.map(function (t, k) { return { t: k, a: 0, b: t.pts.length - 1, i: t.i, m: t.m }; }).filter(function (z) { return z.i === i && !z.m; });
  var r = C.mot(txt), n = P.lettres.map(function (l) { return l.i; }).indexOf(i), l = r.lettres[n]; if (!l || l.n) return []; var brut = r.traits[l.ti].pts, T = P.traits[l.ti].pts, f = style === 'court' ? L.court : function (x) { return x; }, B = f(brut), c = [0], d = [0], k;
  for (k = 1; k < B.length; k++) c[k] = c[k - 1] + Math.hypot(B[k].x - B[k - 1].x, B[k].y - B[k - 1].y); for (k = 1; k < T.length; k++) d[k] = d[k - 1] + Math.hypot(T[k].x - T[k - 1].x, T[k].y - T[k - 1].y);
  function a(j) { var z = 0; while (z < d.length - 1 && d[z] < c[j]) z++; return z; } var e = C.CUR[l.ch], a0 = l.a, m = 1e9; if (e) { var ox = B[l.b].x; for (k = l.a; k <= l.b; k++) { var q = Math.abs(f([{ x: 0, y: e.e[1] }])[0].y - B[k].y) + (k - l.a) * 0.02; void ox; if (q < m - 0.01 && k < l.a + (l.b - l.a) * 0.45) { m = q; a0 = k; } } }
  return [{ t: l.ti, a: a(l.a), b: a(l.b), e: a(a0) }];
}
function boiteZ(P, Z) { return C.boite(Z.map(function (z) { return P.traits[z.t].pts.slice(z.e === undefined ? z.a : z.e, z.b + 1); })); }
function change(P, Z, f) { Z.forEach(function (z) { P.traits[z.t].pts = P.traits[z.t].pts.map(function (p, k) { return k >= z.a && k <= z.b ? f(p, k, z) : p; }); }); }
function pousse(P, Z, i, dx, style) {      // tout ce qui suit la lettre i se décale
  if (style === 'script') P.traits.forEach(function (t) { if (t.i >= i) t.pts = C.decale(t.pts, dx); });
  else { var x = boiteZ(P, Z).x0, z = Z[0]; P.traits.forEach(function (t, k) { if (k === z.t) t.pts = t.pts.map(function (p, j) { var u = Math.max(0, Math.min(1, (j - z.a) / Math.max(1, z.e - z.a))); return { x: p.x + dx * u, y: p.y }; }); else if (k > z.t && t.pts[0].x > x - 10) t.pts = C.decale(t.pts, dx); }); }
  P.lettres.forEach(function (l) { if (l.i >= i) { l.x0 += dx; l.x1 += dx; } });
}
function choix(txt, re, min) { var l = []; txt.split('').forEach(function (c, i) { if (i >= (min || 0) && re.test(c)) l.push(i); }); return l.length ? un(l) : -1; }
function abimeur(re, min, f) { return function (P, txt, style) { var i = choix(txt, re, min); if (i < 0) return null; var Z = zone(P, txt, style, i); if (!Z.length) return null; return f(P, Z, i, boiteZ(P, Z), style, txt); }; }
var MONTE = /[bdfhklß]/, SANS_MARQUE = /[abcdeghklmnopqrsuvwxyz]/;
var ABIME = {
  'rond ouvert': { codes: ['ouvert'], f: abimeur(/[adgqo]/, 0, function (P, Z, i, b, style) {
    var z = Z[0], T = P.traits[z.t].pts, e = z.e || 0, o = T[e], j = -1, m = 1e9, k; for (k = e + 30; k <= z.b; k++) { var d = Math.hypot(T[k].x - o.x, T[k].y - o.y); if (d < m) { m = d; j = k; } if (m < 9 && d > m + 20) break; } if (j < 0 || m > 26) return null; var ou = { x: o.x, y: o.y };
    if (P.traits[z.t].pts.length - 1 - j < 8 && style === 'script') { P.traits[z.t].pts = T.slice(0, j - 11); return { i: i, ou: ou }; }      // le o s'arrête trop tôt
    var dx = 44; P.traits.forEach(function (t, k) { if (k === z.t) t.pts = t.pts.map(function (p, q) { var u = Math.max(0, Math.min(1, (q - (j - 22)) / 18)); return { x: p.x + dx * u, y: p.y }; }); else if (style === 'script' ? t.i >= i && k > z.t : k > z.t && t.pts[0].x > b.x1 - 10) t.pts = C.decale(t.pts, dx); });      // la suite s'écarte du départ
    P.lettres.forEach(function (l) { if (l.i > i) { l.x0 += dx; l.x1 += dx; } else if (l.i === i) l.x1 += dx; }); return { i: i, ou: { x: ou.x + dx / 2, y: ou.y } }; }) },
  'boucle écrasée': { styles: ['lie'], codes: ['maigre'], f: abimeur(/[elbhk]/, 0, function (P, Z, i, b) { var z = Z[0], T = P.traits[z.t].pts, h = b.y0, par = []; function au(y) { var l = []; for (var k = z.a; k <= z.b; k++) if (Math.abs(T[k].y - y) < 4) l.push(T[k].x); return l.length ? [Math.min.apply(0, l), Math.max.apply(0, l)] : null; } var bas = h * 0.38; void par; change(P, Z, function (p, k) { if (p.y > bas || k > z.a + (z.b - z.a) * 0.72) return p; var a = au(p.y); if (!a || a[1] - a[0] < 6) return p; var u = Math.min(1, (bas - p.y) / 25), c = a[0] + 5; return { x: p.x + (c + (p.x - c) * 0.06 - p.x) * u, y: p.y }; }); return { i: i, ou: { x: b.x0 + 12, y: h * 0.6 } }; }) },
  'hampe trop courte': { codes: ['haut', 'autre'], f: abimeur(MONTE, 0, function (P, Z, i, b) { change(P, Z, function (p) { return p.y < -100 ? { x: p.x, y: -100 + (p.y + 100) * 18 / Math.max(20, -100 - b.y0) } : p; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2, y: -118 } }; }) },
  'queue trop courte': { codes: ['jambe', 'autre'], f: abimeur(/[gjpqy]/, 0, function (P, Z, i, b) { if (b.y1 < 60) return null; change(P, Z, function (p) { return p.y > 0 ? { x: p.x, y: p.y * 26 / b.y1 } : p; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2, y: 24 } }; }) },
  'sous la ligne': { styles: ['script', 'court'], min: 3, codes: ['ligne'], f: abimeur(/[acemnorsuvwxz]/, 0, function (P, Z, i, b) { change(P, Z, function (p, k, z) { var u = z.e === undefined ? 1 : Math.min(1, Math.min((k - z.a) / Math.max(1, z.e - z.a), (z.b - k) / 8)); return { x: p.x, y: p.y + 46 * u }; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2, y: 46 } }; }) },
  'qui flotte': { styles: ['script'], min: 3, codes: ['ligne'], f: abimeur(/[acemnorsuvwxz]/, 0, function (P, Z, i, b) { change(P, Z, function (p) { return { x: p.x, y: p.y - 46 }; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2, y: -46 } }; }) },
  'trop haute': { styles: ['script'], min: 3, codes: ['bas', 'taille'], f: abimeur(/[acemnorsuvwxz]/, 0, function (P, Z, i, b) { change(P, Z, function (p) { return { x: p.x, y: p.y * 1.62 }; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2, y: -162 } }; }) },
  'plus petite': { styles: ['script'], min: 4, codes: ['taille'], f: abimeur(/[acemnorsuvwxz]/, 0, function (P, Z, i, b) { var c = (b.x0 + b.x1) / 2; change(P, Z, function (p) { return { x: c + (p.x - c) * 0.5, y: p.y * 0.5 }; }); return { i: i, ou: { x: c, y: -40 } }; }) },
  'penchée autrement': { min: 3, codes: ['pente'], f: abimeur(/[abdhklmnpqu]/, 0, function (P, Z, i, b) { var s = alea() < 0.5 ? 0.62 : -0.62; change(P, Z, function (p, k, z) { var u = z.e === undefined ? 1 : Math.max(0, Math.min(1, (k - z.a) / Math.max(1, z.e - z.a), (z.b - k) / 8)); return { x: p.x - p.y * s * u, y: p.y }; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2 - b.y0 * s * 0.6, y: b.y0 * 0.6 } }; }) },
  'trop loin': { codes: ['loin'], f: abimeur(/[a-zß]/, 1, function (P, Z, i, b, style, txt) { if (!/[a-zà-ÿœß]/i.test(txt[i - 1])) return null; pousse(P, Z, i, 150, style); return { i: i, ou: { x: b.x0 + 75, y: -40 } }; }) },
  'trop serrée': { styles: ['script'], codes: ['serre'], f: abimeur(/[abcdeghklmnopqrsu]/, 1, function (P, Z, i, b, style, txt) { if (!/[abcdeghiklmnopqsuv]/.test(txt[i - 1])) return null; pousse(P, Z, i, -62, style); return { i: i, ou: { x: b.x0 - 50, y: -50 } }; }) },
  'fil coupé': { styles: ['lie', 'court'], min: 4, codes: ['liaison'], f: abimeur(/[eimnrsuvwxyzlbhkt]/, 1, function (P, Z, i, b, style, txt) { if (!/[acdehiklmnortuz]/.test(txt[i - 1])) return null; var z = Z[0], T = P.traits[z.t].pts, m = Math.round((z.a + z.e) / 2), n = 1, x; while (n < 40 && Math.hypot(T[Math.min(T.length - 1, m + n)].x - T[Math.max(0, m - n)].x, T[Math.min(T.length - 1, m + n)].y - T[Math.max(0, m - n)].y) < 54) n++; if (m - n < 4 || m + n > z.b - 6) return null; x = T[m]; P.traits.splice(z.t, 1, { pts: T.slice(0, m - n), m: false }, { pts: T.slice(m + n), m: false }); return { i: i, ou: x }; }) },
  'accent à côté': { codes: ['accent', 'barre'], f: function (P, txt, style) { var i = choix(txt, /[éèêáóíàâ]/); if (i < 0) return null; var l = P.lettres.filter(function (x) { return x.i === i; })[0], x = (l.x0 + l.x1) / 2, m = P.traits.filter(function (t) { return t.m && t.pts.length > 1 && (style === 'script' ? t.i === i : Math.abs(C.boite([t.pts]).x0 - x) < 75); }); if (m.length !== 1 || !/[bcdefghklmnopqrstuvz]/.test(txt[i + 1] || 'l')) return null; var dx = 78, b = C.boite([m[0].pts]); m[0].pts = C.decale(m[0].pts, dx); return { i: i, ou: { x: (b.x0 + b.x1) / 2 + dx, y: (b.y0 + b.y1) / 2 } }; } },
  'rond à l’envers': { styles: ['script'], codes: ['sens'], f: abimeur(/[oadgqce]/, 0, function (P, Z, i, b) { var t = P.traits[Z[0].t]; if (t.pts.length < 26) return null; t.pts = t.pts.slice().reverse(); return { i: i, ou: { x: (b.x0 + b.x1) / 2, y: -50 } }; }) }
};
// un mot mélangé : chaque lettre en script ou en attaché, posées côte à côte
function melange(txt, h) { var ox = 0, o = []; txt.split('').forEach(function (ch) { var st = /[a-zà-ÿ]/.test(ch) && alea() < 0.5 ? 'court' : 'script', t = main(ch, st, h), b = C.boite(t); t.forEach(function (x) { o.push(x.map(function (p) { return { x: p.x - b.x0 + ox, y: p.y }; })); }); ox += b.x1 - b.x0 + entre(14, 34); }); return o; }

var STYLES = ['script', 'court', 'lie'];
var JUSTES = {
  'appliqué': function (m, st) { return main(m, st, { jeu: 0.5, tremble: 2 }); },
  'ordinaire': function (m, st) { return main(m, st, {}); },
  'tremblant': function (m, st) { return main(m, st, { tremble: 7 }); },
  'maladroit': function (m, st) { return main(m, st, { jeu: 1.5, tremble: 5, base: 6 }); },
  'petit (6/10)': function (m, st) { return main(m, st, { taille: 0.6, tremble: 4 }); },
  'grand (14/10)': function (m, st) { return main(m, st, { taille: 1.4 }); },
  'penché à droite': function (m, st) { return main(m, st, { pente: 0.32 }); },
  'penché à gauche': function (m, st) { return main(m, st, { pente: -0.25 }); },
  'rapide, coins mous': function (m, st) { return main(m, st, { points: 4, mou: 1 }); },
  'crayon levé souvent': function (m, st) { return st === 'script' ? null : main(m, st, { leve: 1 }); },
  'script et attaché mêlés': function (m, st) { return st === 'script' ? melange(m, {}) : null; }
};
function envers(t) { return t.slice().reverse(); }
function autreMot(m, l) { var x; do x = un(l); while (x === m || Math.abs(x.length - m.length) > 2 || L.base(x[0]) === L.base(m[0])); return x; }
var FAUX = {
  'tout à l’envers': function (m, st) { return main(m, st, {}).map(function (t) { return t.length > 6 ? envers(t) : t; }); },
  'un rond tourné à l’envers': function (m, st) { if (st !== 'script') return null; var P = L.pose(m, st), k = -1; P.lettres.forEach(function (l) { if (k < 0 && 'oceadgq'.indexOf(l.ch) >= 0) k = l.i; }); if (k < 0) return null; var T = main(m, st, {}), i = 0; return P.traits.map(function (t, j) { return t.i === k && !t.m && t.pts.length > 25 && i++ === 0 ? envers(T[j]) : T[j]; }); },
  'lettre voisine': function (m, st) { var l = []; m.split('').forEach(function (c, i) { if (VOISINES[c]) l.push(i); }); if (!l.length) return null; var i = un(l), v = un(VOISINES[m[i]].split('')); return main(m.slice(0, i) + v + m.slice(i + 1), st, {}); },
  'lettre oubliée': function (m, st) { if (m.length < 3) return null; var i, g = 0; do i = 1 + Math.floor(alea() * (m.length - 1)); while ((/[^a-zà-ÿœß]/.test(m[i]) || m[i] === m[i - 1]) && g++ < 20); return g > 19 ? null : main(m.slice(0, i) + m.slice(i + 1), st, {}); },
  'marque oubliée': function (m, st) { var P = L.pose(m, st), n = P.traits.filter(function (t) { return t.m; }).length, T, k; if (!n || m.normalize('NFD') === m && !/[ij]/.test(m)) return null; T = main(m, st, {}); k = Math.floor(alea() * n); return T.filter(function (_, i) { return !P.traits[i].m || k-- !== 0; }); },
  'mauvais accent': function (m, st) { var E = { 'é': 'èê', 'è': 'éê', 'ê': 'éè', 'á': 'à', 'à': 'á', 'ó': 'ò', 'ñ': 'n', 'ä': 'a', 'ö': 'o', 'ü': 'u', 'ç': 'c', 'í': 'ì', 'ë': 'e' }, i; for (i = 0; i < m.length; i++) if (E[m[i]]) { var v = un(E[m[i]].split('')); if (v === 'ò' || v === 'ì' || !C.CUR[v]) return null; return main(m.slice(0, i) + v + m.slice(i + 1), st, {}); } return null; },
  'autre mot': function (m, st, l) { return main(autreMot(m, l), st, {}); },
  'moitié du mot': function (m, st) { return m.length < 4 ? null : main(m.slice(0, Math.ceil(m.length / 2)), st, {}); },
  'minuscule (3/10)': function (m, st) { return main(m, st, { taille: 0.3, tremble: 2 }); },
  'gribouillis': function (m) { var w = 60 * m.length, n = 2 + Math.floor(alea() * 4), o = [], k; for (k = 0; k < n; k++) { var p = [], i, nb = 5 + Math.floor(alea() * 12); for (i = 0; i < nb; i++) p.push({ x: entre(0, w), y: entre(-190, 60) }); o.push(C.regulier(p, 6)); } return o; },
  'vagues': function (m) { var w = 60 * m.length, p = [], x; for (x = 0; x < w; x += 4) p.push({ x: x, y: -50 + 45 * Math.sin(x / 13) }); return [p]; }
};

function langue(lg) {
  var R = { lg: lg, justes: {}, faux: {}, rates: [], conseils: {}, ms: 0, n: 0 };
  function note(g, nom, v, quoi) { var o = R[g][nom] = R[g][nom] || { oui: 0, doute: 0, non: 0, n: 0 }, a = v.avis === 'bien' || v.avis === 'presque' ? 'oui' : v.avis === 'doute' ? 'doute' : 'non'; o[a]++; o.n++; if (g === 'justes' ? a !== 'oui' : a === 'oui') R.rates.push([g, nom, quoi, v.avis, v.conseil ? v.conseil.texte : '', v.note]); if (g === 'justes' && a === 'oui') R.conseils[v.conseil ? v.conseil.code : 'rien'] = (R.conseils[v.conseil ? v.conseil.code : 'rien'] || 0) + 1; }
  for (var f = 0; f < FOIS; f++) MOTS[lg].forEach(function (m, im) { STYLES.forEach(function (st, is) { [['justes', JUSTES], ['faux', FAUX]].forEach(function (x) { Object.keys(x[1]).forEach(function (nom, k) {
    if (!TOUS && (im + is + k + GRAINE + f) % 3 === 0) return;      // deux styles sur trois, à tour de rôle ; --tous pour tout
    graine(GRAINE * 1e6 + f * 1e5 + im * 997 + is * 131 + k * 17 + (x[0] === 'faux' ? 50021 : 0) + lg.charCodeAt(0) * 7); var t = x[1][nom](m, st, MOTS[lg]); if (!t) return; var d = process.hrtime.bigint(), v = J.mot(t, m, { langue: lg }); d = Number(process.hrtime.bigint() - d) / 1e6; R.ms += d; R.pire = Math.max(R.pire || 0, d); R.n++; note(x[0], nom, v, m + ' (' + st + ')');
  }); }); }); });
  return R;
}
// le chinois : trait par trait, avec le regard de jeu-chinois ; ici le caractère entier
function chinois() {
  var fs = require('fs'), vm = require('vm'); vm.runInThisContext(fs.readFileSync(path.join(__dirname, '..', 'jeu-chinois', 'donnees', 'caracteres.js'), 'utf8'));
  var H = global.HANZI, R = { lg: 'zh', justes: {}, faux: {}, rates: [], conseils: {}, ms: 0, n: 0 }, cs = Object.keys(H);
  function g(c) { return { n: H[c].medians.length, med: H[c].medians.map(function (m) { return m.map(function (p) { return [p[0], 900 - p[1]]; }); }) }; }
  function bruit(U, a, d) { var p = [entre(0, 6), entre(0, 6)], dx = gauss() * d, dy = gauss() * d; return TC.reech(U, 40).map(function (q, i) { return [q[0] + dx + a * Math.sin(i / 3 + p[0]), q[1] + dy + a * Math.sin(i / 3.4 + p[1])]; }); }
  function essai(gr, nom, c, tr) { var x = g(c), ok = tr.length === x.n && tr.every(function (U, i) { return TC.verdict(U, x, i, '7') === 'ok'; }), o = R[gr][nom] = R[gr][nom] || { oui: 0, doute: 0, non: 0, n: 0 }; o[ok ? 'oui' : 'non']++; o.n++; R.n++; if (gr === 'justes' ? !ok : ok) R.rates.push([gr, nom, c]); }
  for (var f = 0; f < 3 * FOIS; f++) cs.forEach(function (c, i) {
    graine(GRAINE * 7e5 + f * 1000 + i); var M = g(c).med;
    essai('justes', 'ordinaire', c, M.map(function (m) { return bruit(m, 9, 18); })); essai('justes', 'tremblant', c, M.map(function (m) { return bruit(m, 17, 18); })); essai('justes', 'décalé', c, M.map(function (m) { return bruit(m, 8, 34); }));
    var k = Math.floor(alea() * M.length); essai('faux', 'un trait à l’envers', c, M.map(function (m, j) { return bruit(j === k ? m.slice().reverse() : m, 8, 14); }));
    if (M.length > 1) { k = Math.floor(alea() * (M.length - 1)); essai('faux', 'deux traits échangés', c, M.map(function (m, j) { return bruit(j === k ? M[k + 1] : j === k + 1 ? M[k] : m, 8, 14); })); essai('faux', 'un trait oublié', c, M.filter(function (_, j) { return j !== k; }).map(function (m) { return bruit(m, 8, 14); })); }
    var a = un(cs); if (a !== c && M.length === g(a).n) essai('faux', 'autre caractère', c, g(a).med.map(function (m) { return bruit(m, 8, 14); }));
  });
  return R;
}
function tout(l) { return l === 'zh' ? chinois() : langue(l); }
if (require.main !== module) { module.exports = { MOTS: MOTS, JUSTES: JUSTES, FAUX: FAUX, STYLES: STYLES, ABIME: ABIME, main: main, graine: graine }; return; }
if (PART) { process.stdout.write(JSON.stringify(PART.split(',').map(tout))); return; }

// ---------- la grille : par langue, ce qu'on exige ----------
var EXIGE = { accepte: 94, faux: 2, refuse: 95 };       // justes acceptés au moins ; justes refusés pour de bon au plus ; mauvais non acceptés au moins (en %)
function pc(a, b) { return b ? (100 * a / b).toFixed(1) : '-'; }
var parts = SEULE ? [SEULE] : ['fr,zh', 'de,en', 'lb,es'], res = [], attente = parts.length, soucis = 0, debut = Date.now();
// d'abord : chaque modèle montré à l'enfant doit être accepté tel quel
Object.keys(MOTS).forEach(function (lg) { MOTS[lg].forEach(function (m) { STYLES.forEach(function (st) { var v = J.mot(L.pose(m, st).traits.map(function (t) { return t.pts; }), m); if (v.avis !== 'bien') { soucis++; console.log('  ✗ le modèle « ' + m + ' » (' + st + ') est jugé ' + v.avis + ' : ' + (v.conseil && v.conseil.texte)); } }); }); });
parts.forEach(function (p) {
  var e = cp.spawn(process.execPath, [__filename, '--part=' + p, '--graine=' + GRAINE, '--fois=' + FOIS], { stdio: ['ignore', 'pipe', 'inherit'] }), s = ''; e.stdout.on('data', function (d) { s += d; });
  e.on('close', function (code) { if (code) { soucis++; console.log('  ✗ mesure interrompue : ' + p); } else res = res.concat(JSON.parse(s)); if (!--attente) bilan(); });
});
function bilan() {
  var ordre = ['fr', 'de', 'lb', 'en', 'es', 'zh']; res.sort(function (a, b) { return ordre.indexOf(a.lg) - ordre.indexOf(b.lg); });
  res.forEach(function (R) {
    ['justes', 'faux'].forEach(function (g) { var t = { oui: 0, doute: 0, non: 0, n: 0 }; Object.keys(R[g]).forEach(function (k) { for (var x in t) t[x] += R[g][k][x]; }); R[g + 'T'] = t; });
    var a = R.justesT, b = R.fauxT, A = 100 * a.oui / a.n, F = 100 * a.non / a.n, B = 100 * (b.n - b.oui) / b.n, ok = A >= EXIGE.accepte && F <= EXIGE.faux && B >= EXIGE.refuse; if (!ok) soucis++;
    console.log((ok ? '✓ ' : '✗ ') + R.lg + ' : justes acceptés ' + A.toFixed(1) + ' %, redemandés ' + pc(a.doute, a.n) + ' %, refusés ' + F.toFixed(1) + ' % (' + a.n + ') ; mauvais arrêtés ' + B.toFixed(1) + ' %, dont redemandés ' + pc(b.doute, b.n) + ' % (' + b.n + ')' + (R.ms ? ' ; ' + (R.ms / R.n).toFixed(0) + ' ms par mot (au pire ' + R.pire.toFixed(0) + ')' : ''));
    if (DETAIL) { ['justes', 'faux'].forEach(function (g) { Object.keys(R[g]).forEach(function (k) { var o = R[g][k]; console.log('     ' + (g === 'faux' ? 'faux  ' : 'juste ') + k + ' : ' + (g === 'faux' ? pc(o.n - o.oui, o.n) + ' % arrêtés' : pc(o.oui, o.n) + ' % acceptés') + ', ' + pc(o.doute, o.n) + ' % redemandés (' + o.n + ')'); }); }); console.log('     conseils sur les justes : ' + JSON.stringify(R.conseils)); R.rates.slice(0, +opt('rates', 14)).forEach(function (x) { console.log('       ' + x.join(' | ')); }); }
  });
  console.log((soucis ? '✗ ' + soucis + ' souci(s)' : 'Tout est en ordre') + ', en ' + Math.round((Date.now() - debut) / 1000) + ' s. Tracés fabriqués par ordinateur : aucune vraie main n’a servi à cette mesure.'); process.exit(soucis ? 1 : 0);
}
