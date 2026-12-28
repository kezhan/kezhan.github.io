#!/usr/bin/env node
// node ecriture/verifier.js [--graine=1] [--fois=2] [--langue=de] [--detail] : mesure le juge d'écriture (juge.js), et le maître (maitre.js), sans navigateur, en quatre processus au plus (une minute et demie).
// Des milliers de tracés FABRIQUÉS : aucune main d'enfant, et c'est la limite de cette mesure. Ils sont déformés lettre par lettre (taille, pente,
// place, ondulation, rondeurs molles), tremblés, levés ou liés, en script, attaché court, attaché Seyès ou mélangé.
//   justes : doivent être acceptés ('bien' ou 'presque') ; « redemandés » ('doute') n'est pas compté faux, mais ce n'est pas accepté.
//   faux : ne doivent pas être acceptés.
// Puis le maître (maitre.js) : sur les mêmes tracés justes, il ne doit presque jamais reprendre ; sur des tracés abîmés à UN endroit connu (ABIME),
//   il doit nommer ce défaut, le montrer là, ne pas en dire un autre, et voir le progrès une fois la lettre refaite. Chinois et calligraphie compris.
// La grille de passage est en bas (EXIGE). Une autre graine donne d'autres mains : le résultat doit tenir.
'use strict';
var path = require('path'), cp = require('child_process');
global.window = global; ['encre', 'cursive', 'regard', 'chinois', 'lettres', 'juge', 'maitre', 'pinceau'].forEach(function (f) { require(path.join(__dirname, f + '.js')); });
var L = global.LettresEcrites, C = global.Cursive, J = global.Juge, TC = global.TraitsChinois, G = global.Maitre, E = global.Encre;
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
function pousse(P, Z, i, dx, style, txt) {      // tout ce qui suit la lettre i se décale
  if (style === 'script') P.traits.forEach(function (t) { if (t.i >= i) t.pts = C.decale(t.pts, dx); });
  else { var x = boiteZ(P, Z).x0, z = Z[0]; P.traits.forEach(function (t, k) { if (k === z.t) t.pts = t.pts.map(function (p, j) { var u = Math.max(0, Math.min(1, (j - z.a) / Math.max(1, z.e - z.a))); return { x: p.x + dx * u, y: p.y }; }); else if (k > z.t && t.pts[0].x > x - (/t/.test(txt[i]) ? 45 : 10)) t.pts = C.decale(t.pts, dx); }); }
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
  'boucle écrasée': { styles: ['lie'], codes: ['maigre'], f: abimeur(/[elbhk]/, 0, function (P, Z, i, b) { var z = Z[0], T = P.traits[z.t].pts, h = b.y0, par = []; function au(y) { var l = []; for (var k = z.a; k <= z.b; k++) if (Math.abs(T[k].y - y) < 4) l.push(T[k].x); return l.length ? [Math.min.apply(0, l), Math.max.apply(0, l)] : null; } var bas = h > -110 ? h * 0.12 : h * 0.38; void par; change(P, Z, function (p, k) { if (p.y > bas || k > z.a + (z.b - z.a) * 0.8) return p; var a = au(p.y); if (!a || a[1] - a[0] < 6) return p; var u = Math.min(1, (bas - p.y) / 25), c = a[0] + 5; return { x: p.x + (c + (p.x - c) * 0.06 - p.x) * u, y: p.y }; }); return { i: i, ou: { x: b.x0 + 12, y: h * 0.6 } }; }) },
  'hampe trop courte': { codes: ['haut', 'autre'], f: abimeur(MONTE, 0, function (P, Z, i, b) { change(P, Z, function (p) { return p.y < -100 ? { x: p.x, y: -100 + (p.y + 100) * 10 / Math.max(20, -100 - b.y0) } : p; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2, y: -110 } }; }) },
  'queue trop courte': { codes: ['jambe', 'autre'], f: abimeur(/[gjpqy]/, 0, function (P, Z, i, b) { if (b.y1 < 60) return null; change(P, Z, function (p) { return p.y > 0 ? { x: p.x, y: p.y * 26 / b.y1 } : p; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2, y: 24 } }; }) },
  'sous la ligne': { styles: ['script', 'court'], min: 3, codes: ['ligne'], f: abimeur(/[acemnorsuvwxz]/, 0, function (P, Z, i, b) { change(P, Z, function (p, k, z) { var u = z.e === undefined ? 1 : Math.min(1, Math.min((k - z.a) / Math.max(1, z.e - z.a), (z.b - k) / 8)); return { x: p.x, y: p.y + 46 * u }; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2, y: 46 } }; }) },
  'qui flotte': { styles: ['script'], min: 3, codes: ['ligne'], f: abimeur(/[acemnorsuvwxz]/, 0, function (P, Z, i, b) { change(P, Z, function (p) { return { x: p.x, y: p.y - 46 }; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2, y: -46 } }; }) },
  'trop haute': { styles: ['script'], min: 3, codes: ['bas', 'taille'], f: abimeur(/[acemnorsuvwxz]/, 0, function (P, Z, i, b) { change(P, Z, function (p) { return { x: p.x, y: p.y * 1.62 }; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2, y: -162 } }; }) },
  'plus petite': { styles: ['script'], min: 4, codes: ['taille'], f: abimeur(/[acemnorsuvwxz]/, 0, function (P, Z, i, b) { var c = (b.x0 + b.x1) / 2; change(P, Z, function (p) { return { x: c + (p.x - c) * 0.5, y: p.y * 0.5 }; }); return { i: i, ou: { x: c, y: -40 } }; }) },
  'penchée autrement': { min: 3, codes: ['pente'], f: abimeur(/[abdhklmnpqu]/, 0, function (P, Z, i, b) { var s = alea() < 0.5 ? 0.62 : -0.62; change(P, Z, function (p, k, z) { var u = z.e === undefined ? 1 : Math.max(0, Math.min(1, (k - z.a) / Math.max(1, z.e - z.a), (z.b - k) / 8)); return { x: p.x - p.y * s * u, y: p.y }; }); return { i: i, ou: { x: (b.x0 + b.x1) / 2 - b.y0 * s * 0.6, y: b.y0 * 0.6 } }; }) },
  'trop loin': { codes: ['loin'], f: abimeur(/[a-zß]/, 1, function (P, Z, i, b, style, txt) { if (!/[a-zà-ÿœß]/i.test(txt[i - 1])) return null; pousse(P, Z, i, 150, style, txt); return { i: i, ou: { x: b.x0 + 75, y: -40 } }; }) },
  'trop serrée': { styles: ['script'], codes: ['serre'], f: abimeur(/[abcdeghklmnopqrsu]/, 1, function (P, Z, i, b, style, txt) { if (!/[abcdeghiklmnopqsuv]/.test(txt[i - 1])) return null; pousse(P, Z, i, -62, style, txt); return { i: i, ou: { x: b.x0 - 50, y: -50 } }; }) },
  'fil coupé': { styles: ['lie', 'court'], min: 4, codes: ['liaison'], f: abimeur(/[eimnrsuvwxyzlbhkt]/, 1, function (P, Z, i, b, style, txt) { if (!/[acdehiklmnortuz]/.test(txt[i - 1])) return null; var z = Z[0], T = P.traits[z.t].pts, m = Math.round((z.a + z.e) / 2), n = 1, x; while (n < 40 && Math.hypot(T[Math.min(T.length - 1, m + n)].x - T[Math.max(0, m - n)].x, T[Math.min(T.length - 1, m + n)].y - T[Math.max(0, m - n)].y) < 54) n++; if (m - n < 4 || m + n > z.b - 6) return null; x = T[m]; var g = 1e9; T.slice(Math.max(0, m - n - 40), m - n).forEach(function (p) { T.slice(m + n, z.b + 1).forEach(function (q) { g = Math.min(g, Math.hypot(p.x - q.x, p.y - q.y)); }); }); if (g < 42) return null;      /* il faut que le trou se voie */ P.traits.splice(z.t, 1, { pts: T.slice(0, m - n), m: false }, { pts: T.slice(m + n), m: false }); return { i: i, ou: x }; }) },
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
  'script et attaché mêlés': function (m, st) { return st === 'script' ? melange(m, {}) : null; },
  'gaucher': function (m, st) { return main(m, st, { pente: -0.2, tremble: 4 }).map(function (t) { var b = C.boite([t]); return b.y1 - b.y0 < 0.25 * (b.x1 - b.x0) && b.x1 - b.x0 < 90 && b.y1 < -60 ? envers(t) : t; }); }      // les barres tirées vers la gauche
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
  R.maitre = { n: 0, reproches: 0, bien: 0, ms: 0, codes: {}, par: {}, quoi: [] };
  function doux(nom, t, m, st, v) {      // un tracé bien fait : le maître ne doit presque jamais rien y trouver à redire
    var o = R.maitre, d = process.hrtime.bigint(), g = G.regarde(t, m, { verdict: v }), p = o.par[nom] = o.par[nom] || [0, 0]; o.ms += Number(process.hrtime.bigint() - d) / 1e6; o.n++; p[1]++; if (g.bien.length) o.bien++;
    if (g.defauts.length) { o.reproches++; p[0]++; d = g.defauts[0]; o.codes[d.code] = (o.codes[d.code] || 0) + 1; o.quoi.push(m + ' (' + st + ') ' + nom + ' : ' + d.texte + ' [' + d.valeur + ']'); }
  }
  for (var f = 0; f < FOIS; f++) MOTS[lg].forEach(function (m, im) { STYLES.forEach(function (st, is) { [['justes', JUSTES], ['faux', FAUX]].forEach(function (x) { Object.keys(x[1]).forEach(function (nom, k) {
    if (!TOUS && (im + is + k + GRAINE + f) % 3 === 0) return;      // deux styles sur trois, à tour de rôle ; --tous pour tout
    graine(GRAINE * 1e6 + f * 1e5 + im * 997 + is * 131 + k * 17 + (x[0] === 'faux' ? 50021 : 0) + lg.charCodeAt(0) * 7); var t = x[1][nom](m, st, MOTS[lg]); if (!t) return; var d = process.hrtime.bigint(), v = J.mot(t, m, { langue: lg, detail: true }); d = Number(process.hrtime.bigint() - d) / 1e6; R.ms += d; R.pire = Math.max(R.pire || 0, d); R.n++; note(x[0], nom, v, m + ' (' + st + ')'); if (x[0] === 'justes') doux(nom, t, m, st, v);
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
// ---------- le maître : on abîme un endroit connu ; il doit le nommer, le montrer là, et voir le progrès quand c'est refait ----------
function maitre(lg) {
  var R = { lg: lg, par: {}, rates: [], refait: { n: 0, vu: 0, faux: 0 } }, MAINS = [{ jeu: 0.5, tremble: 2 }, {}, { taille: 0.7 }, { pente: 0.2 }];
  for (var f = 0; f < FOIS; f++) MOTS[lg].forEach(function (m, i) { STYLES.forEach(function (st, j) { Object.keys(ABIME).forEach(function (nom, k) {
    var A = ABIME[nom]; if ((i + j + k + f) % 2) return;      /* un cas sur deux à chaque tour : --fois=2 les voit tous */ if (A.styles && A.styles.indexOf(st) < 0 || A.min && m.length < A.min) return; graine(GRAINE * 9e5 + f * 1e5 + i * 997 + j * 131 + k * 17 + lg.charCodeAt(0) * 7); var h = MAINS[(i + 2 * j + k + (f >> 1)) % 4], t = main(m, st, Object.assign({ abime: A.f }, h)); if (!t) return;
    var v = J.mot(t, m, { langue: lg, detail: true }), g = G.regarde(t, m, { verdict: v }), o = R.par[nom] = R.par[nom] || { n: 0, nomme: 0, premier: 0, lieu: 0, autre: 0, tait: 0 }; o.n++;
    function bon(d) { return A.codes.indexOf(d.code) >= 0 && d.rang === t.lieu.i; } var w = g.defauts.filter(bon)[0], d0 = g.defauts[0];
    if (w) { o.nomme++; var ou = t.lieu.ou, e = Math.min(G.essais.auTrait(ou, w.trace).d, w.de ? Math.hypot(w.de.x - ou.x, w.de.y - ou.y) : 1e9) / (h.taille || 1); if (e < 45) o.lieu++; else R.rates.push(['mal placé (' + Math.round(e) + ')', nom, m, st, m[t.lieu.i]]); }
    if (d0 && bon(d0)) o.premier++; else if (d0) { o.autre++; R.rates.push(['autre chose', nom, m, st, m[t.lieu.i], d0.texte]); } else { o.tait++; R.rates.push(['rien', nom, m, st, m[t.lieu.i], v.avis]); }
    if (w && i % 2 === 0) {      // refaire juste cet endroit : une bonne lettre doit se voir comme un progrès, la même lettre abîmée jamais
      var deux = /^(loin|serre|liaison)$/.test(w.code), mot = deux ? m.slice(w.rang - 1, w.rang + 1) : m[w.rang], u = main(mot, st, { jeu: 0.4, tremble: 2 }), ap = G.regarde(u, mot, {}); if (ap.sait) { R.refait.n++; if (G.compare(w, g, ap).mieux) R.refait.vu++; } if (G.compare(w, g, { sait: true, mesures: (function () { var z = {}; z[deux ? 1 : 0] = g.mesures[w.rang]; return z; })(), verdict: v }).mieux) R.refait.faux++;
    }
  }); }); });
  return R;
}
// la calligraphie : des pleins et des déliés justes, puis un plein raté (la main n'a pas appuyé) et un délié trop gros
function plumes() {
  var R = { lg: 'plumes', par: {}, rates: [], doux: { n: 0, reproches: 0, bien: 0 } }, mots = ['nuage', 'fleur', 'lune', 'amitié', 'Merci', 'plume', 'hibou', 'dragon', 'zèbre', 'pomme'];
  function encre(t, plume) { return t.map(function (p) { p = C.regulier(p, 5); var o = [p[0].x, p[0].y, 1], e = 1, i; for (i = 1; i < p.length; i++) { var dx = p[i].x - p[i - 1].x, dy = p[i].y - p[i - 1].y; e = E.epaisseur(plume, e, dx, dy, Math.hypot(dx, dy) || 1, 1e4, 0, i * 10); o.push(p[i].x, p[i].y, e); } return o; }); }
  for (var f = 0; f < 3 * FOIS; f++) mots.forEach(function (m, i) { [['pointue', 'lie'], ['large', 'script'], ['plume', 'lie']].forEach(function (x, k) {
    graine(GRAINE * 3e5 + f * 1000 + i * 31 + k); var t = encre(main(m, x[1], { jeu: 0.7, tremble: [2, 3, 5][f % 3] }), x[0]), g = G.calligraphie(t, m, { plume: x[0] }); R.doux.n++; if (g.defauts.length) { R.doux.reproches++; R.rates.push(['conseil à tort', x[0], m, g.defauts[0].texte, g.defauts[0].valeur]); } if (g.bien.length) R.doux.bien++; if (x[0] !== 'pointue') return;
    [['plein raté', 'plein', 1], ['délié trop gros', 'delie', -1]].forEach(function (y) {      // on repeint une descente (ou une montée) d'au moins 70 avec la mauvaise pression
      var u = t.map(function (p) { return p.slice(); }), l = [], q, a; u.forEach(function (p, n) { for (q = 0; q + 45 < p.length; q += 3) { var c = true; for (a = q; a < q + 42; a += 3) if ((p[a + 4] - p[a + 1]) * y[2] < 3.2) c = false; if (c) l.push([n, q]); } }); if (!l.length) return; l = un(l); for (a = l[1]; a < l[1] + 45; a += 3) u[l[0]][a + 2] = y[2] > 0 ? 0.28 : 1.6;
      var ou = { x: u[l[0]][l[1] + 21], y: u[l[0]][l[1] + 22] }, r = G.calligraphie(u, m, { plume: x[0] }), o = R.par[y[0]] = R.par[y[0]] || { n: 0, nomme: 0, premier: 0, lieu: 0, autre: 0, tait: 0 }, w = r.defauts.filter(function (d) { return d.code === y[1]; })[0]; o.n++; if (w) { o.nomme++; if (G.essais.auTrait(ou, w.trace).d < 45) o.lieu++; } if (r.defauts[0] && r.defauts[0].code === y[1]) o.premier++; else if (r.defauts[0]) o.autre++; else o.tait++;
    });
  }); });
  return R;
}
// le chinois : le caractère entier, une fois ses traits acceptés un par un
function maitreChinois() {
  var fs = require('fs'), vm = require('vm'); if (!global.HANZI) vm.runInThisContext(fs.readFileSync(path.join(__dirname, '..', 'jeu-chinois', 'donnees', 'caracteres.js'), 'utf8')); var H = global.HANZI, R = { lg: 'zh', par: {}, rates: [], doux: { n: 0, reproches: 0, bien: 0 } };
  function bruit(U, a, d) { var p = [entre(0, 6), entre(0, 6)], dx = gauss() * d, dy = gauss() * d; return TC.reech(U, 40).map(function (q, i) { return [q[0] + dx + a * Math.sin(i / 3 + p[0]), q[1] + dy + a * Math.sin(i / 3.4 + p[1])]; }); }
  function mets(M, k, x, y) { return M.map(function (m) { return m.map(function (p) { return [512 + (p[0] - 512) * k + x, 512 + (p[1] - 512) * k + y]; }); }); }
  function court(m, k) { var c = [(m[0][0] + m[m.length - 1][0]) / 2, (m[0][1] + m[m.length - 1][1]) / 2]; return m.map(function (p) { return [c[0] + (p[0] - c[0]) * k, c[1] + (p[1] - c[1]) * k]; }); }
  for (var f = 0; f < 4 * FOIS; f++) Object.keys(H).forEach(function (c, ic) {
    graine(GRAINE * 5e5 + f * 1000 + ic); var M = H[c].medians.map(function (m) { return m.map(function (p) { return [p[0], 900 - p[1]]; }); }), g = { n: M.length, med: M }, a = [6, 9, 17, 12][f % 4], d = [10, 18, 18, 30][f % 4];
    var r = G.chinois(mets(M, entre(0.82, 1.1), gauss() * 25, gauss() * 25).map(function (m) { return bruit(m, a, d); }), g); R.doux.n++; if (r.bien.length) R.doux.bien++; if (r.defauts.length) { R.doux.reproches++; R.rates.push(['reproche à tort', c, r.defauts[0].texte, r.defauts[0].valeur]); }
    function essai(nom, codes, k, U) { U = U.map(function (m) { return bruit(m, 7, 9); }); if (codes[0] !== 'zpetit' && codes[0] !== 'zcentre' && !U.every(function (u, i) { return TC.verdict(u, g, i, '4') === 'ok'; })) return;      /* un trait refusé n'arrive jamais jusqu'au maître */ var r = G.chinois(U, g), o = R.par[nom] = R.par[nom] || { n: 0, nomme: 0, premier: 0, lieu: 0, autre: 0, tait: 0 }; o.n++; function bon(x) { return codes.indexOf(x.code) >= 0 && (k < 0 || x.rang === k || x.avec === k); } if (r.defauts.some(bon)) { o.nomme++; o.lieu++; } if (r.defauts[0] && bon(r.defauts[0])) o.premier++; else if (r.defauts[0]) { o.autre++; R.rates.push(['autre chose', nom, c, k, r.defauts[0].texte]); } else o.tait++; }
    essai('trop petit', ['zpetit'], -1, mets(M, 0.52, 0, 0)); essai('dans un coin', ['zcentre'], -1, mets(M, 0.8, un([-170, 170]), 30));
    var l = M.map(function (_, i) { return i; }), L0 = l.filter(function (i) { return TC.longueur(M[i]) > 320 && !G.essais.crochet(TC.reech(M[i], 24)); }), k; if (M.length > 2 && L0.length) { k = un(L0); essai('trait trop court', ['zcourt'], k, M.map(function (m, i) { return i === k ? court(m, 0.47) : m; })); }
    var cr = l.filter(function (i) { return G.essais.crochet(TC.reech(M[i], 24)); }); if (cr.length) { k = un(cr); essai('crochet oublié', ['zcrochet'], k, M.map(function (m, i) { if (i !== k) return m; var h = G.essais.crochet(TC.reech(m, 24)).p, u = TC.reech(m, 40), z = 39, e = 1e9; u.forEach(function (p, n) { if (n > 18 && TC.dist(p, h) < e) { e = TC.dist(p, h); z = n; } }); return u.slice(0, z); })); }
    var pr = []; l.forEach(function (i) { l.forEach(function (j) { if (j <= i) return; var A = M[i], B = M[j], za = A[A.length - 1], zb = B[B.length - 1], u = [za[0] - A[0][0], za[1] - A[0][1]], v = [zb[0] - B[0][0], zb[1] - B[0][1]]; if (Math.abs(u[1]) < 0.2 * Math.abs(u[0]) && Math.abs(v[1]) < 0.2 * Math.abs(v[0]) && u[0] > 200 && v[0] > 200) { var dy = (B[0][1] + zb[1] - A[0][1] - za[1]) / 2, dx = (B[0][0] + zb[0] - A[0][0] - za[0]) / 2; if (dy > 120 && dy < 330 && Math.abs(dx) < 90 && Math.abs(TC.longueur(A) - Math.abs(u[0])) < 60) pr.push([i, j, dy]); } }); });
    if (pr.length) { k = un(pr); essai('deux traits serrés', ['zserre'], k[1], M.map(function (m, i) { return i === k[1] ? m.map(function (p) { return [p[0], p[1] - k[2] * 0.78]; }) : m; })); }
  });
  return R;
}
// le pinceau libre : tout le caractère écrit d'un élan, avec l'épaisseur que l'encre de la case lui donne vraiment (encre.js), au doigt (la vitesse) ou au stylet (la pression)
function pinceau() {
  var fs = require('fs'), vm = require('vm'); ['caracteres.js', 'caracteres-pinceau.js'].forEach(function (f) { vm.runInThisContext(fs.readFileSync(path.join(__dirname, '..', 'jeu-chinois', 'donnees', f), 'utf8')); }); var H = global.HANZI, R = { lg: 'pinceau', par: {}, rates: [], doux: { n: 0, reproches: 0, bien: 0, quoi: [], par: {} }, tait: { n: 0, vu: 0 }, justes: { n: 0, oui: 0 } }, cs = Object.keys(H), GROS = 22.5;
  function geo(c) { return { n: H[c].medians.length, traits: H[c].strokes, med: H[c].medians.map(function (m) { return m.map(function (p) { return [p[0], 900 - p[1]]; }); }) }; }
  function bruit(U, a, d) { var p = [entre(0, 6), entre(0, 6)], dx = gauss() * d, dy = gauss() * d; return TC.reech(U, 40).map(function (q, i) { return [q[0] + dx + a * Math.sin(i / 3 + p[0]), q[1] + dy + a * Math.sin(i / 3.4 + p[1])]; }); }
  function mets(M, k, x, y, ky, tourne) { var c = Math.cos(tourne || 0), s = Math.sin(tourne || 0); return M.map(function (m) { return m.map(function (p) { var a = (p[0] - 512) * k, b = (p[1] - 512) * (ky || k); return [512 + a * c - b * s + x, 512 + a * s + b * c + y]; }); }); }
  // la main : un point toutes les 16 ms ; prof(t) dit la vitesse (doigt, px/ms) ou la pression (stylet) le long du trait ; ecran : pixels par unité
  function peint(U, main, w, change) {
    var ec = main.ecran, tot = TC.longueur(U) * ec, s = 0, o = [], e = 0.5, x = U[0], lg = 0, i, D = [0]; for (i = 1; i < U.length; i++) D.push(D[i - 1] + TC.dist(U[i - 1], U[i]) * ec); function ou(d) { var j = 1; while (j < D.length - 1 && D[j] < d) j++; var f = D[j] > D[j - 1] ? Math.min(1, (d - D[j - 1]) / (D[j] - D[j - 1])) : 0; return [U[j - 1][0] + (U[j][0] - U[j - 1][0]) * f, U[j - 1][1] + (U[j][1] - U[j - 1][1]) * f]; }
    o.push(x[0], x[1], e); while (s < tot) {
      var t = tot ? s / tot : 1, m = main.simple ? 1 : w[Math.min(23, Math.round(t * 23))] / w[24], p = 0, v, k = change ? change(t) : 1; if (main.stylet) { p = Math.max(0.04, Math.min(1, (main.appui * Math.min(1.35, m) * k * (1 + main.jeu * gauss() * 0.3)))); v = 0.25; } else { var cible = main.simple ? 1.05 - 0.28 * Math.sin(Math.PI * t) : Math.max(0.42, Math.min(1.1, 0.98 * Math.min(1.15, 0.45 + 0.55 * m) * k)); v = (1.12 - cible) / 0.42 * (1 + main.jeu * gauss() * 0.3); v = Math.max(0.06, v); }
      s = Math.min(tot, s + Math.max(0.9, v * 16)); var q = ou(s), dx = (q[0] - x[0]) * ec, dy = (q[1] - x[1]) * ec, d = Math.hypot(dx, dy); if (d < 0.8) { if (s >= tot) break; continue; } lg += d; e = E.epaisseur('pinceau', e, dx, dy, d, 16, p, lg); o.push(q[0], q[1], e); x = q;
    } return o;
  }
  function largeurs(g) { return g.med.map(function (m, i) { var w = TC.largeurs(TC.contour(g.traits[i]), m, 24), s = w.slice(6, 18).sort(function (a, b) { return a - b; }); w.push(s[6]); return w; }); }
  for (var f = 0; f < 4 * FOIS; f++) cs.forEach(function (c, ic) {
    graine(GRAINE * 8e5 + f * 1000 + ic); var g = geo(c), M = g.med, W = largeurs(g), n = M.length, main = { stylet: (ic + f) % 2, ecran: un([0.26, 0.34, 0.5, 0.7]), appui: entre(0.42, 0.62), jeu: entre(0.3, 1.4) };
    function ecrit(U, change) { return U.map(function (u, i) { return peint(u, main, W[i], change && change[0] === i ? change[1] : null); }); }
    var a = [6, 9, 17, 12][f % 4], d = [10, 18, 18, 30][f % 4], t = ecrit(mets(M, entre(0.8, 1.1), gauss() * 25, gauss() * 25, 0, gauss() * 0.045).map(function (m) { return bruit(m, a, d); })), r = G.pinceau(t, g, { gros: GROS }), D = R.doux; D.n++; if (r.bien.length) D.bien++;
    if (r.defauts.length) { D.reproches++; D.par[r.defauts[0].code] = (D.par[r.defauts[0].code] || 0) + 1; D.quoi.push([c, main.stylet ? 'stylet' : 'doigt', r.defauts[0].code, r.defauts[0].rang, Math.round(100 * r.defauts[0].valeur) / 100].join(' ')); } if (!r.sait) R.rates.push(['bien fait, pas reconnu', c]); R.justes.n++; if (r.juste) R.justes.oui++;
    // une main qui ne connait rien au pinceau : lente au départ et à l'arrivée, plus vite au milieu, ou toujours la même pression. On ne lui reproche pas de ne pas être un maître
    main.simple = true; t = ecrit(mets(M, entre(0.8, 1.1), gauss() * 25, gauss() * 25).map(function (m) { return bruit(m, a, d); })); r = G.pinceau(t, g, { gros: GROS }); main.simple = false; D.n++; if (r.bien.length) D.bien++; if (r.defauts.length) { D.reproches++; D.quoi.push(['main simple', c, main.stylet ? 'stylet' : 'doigt', r.defauts[0].code, r.defauts[0].rang, Math.round(100 * r.defauts[0].valeur) / 100].join(' ')); }
    // un autre caractère, ou un gribouillis : il se tait
    var z = un(cs); if (z !== c && Math.abs(geo(z).n - n) < 2) { var y = G.pinceau(geo(z).med.map(function (m) { return peint(bruit(m, 8, 14), main, W[0]); }), g, { gros: GROS }); R.tait.n++; if (y.sait) { R.tait.vu++; R.rates.push(['un autre pris pour lui', z + ' pour ' + c]); } }
    function essai(nom, codes, k, U, change, garde) {
      U = garde ? U : U.map(function (m) { return bruit(m, 7, 9); }); var t = ecrit(U, change), ordre = null; if (nom === 'dans le désordre') { ordre = t; t = k.ordre.map(function (i) { return ordre[i]; }); k = k.rang; } if (nom === 'un trait oublié') t.splice(k, 1); var r = G.pinceau(t, g, { gros: GROS }), o = R.par[nom] = R.par[nom] || { n: 0, nomme: 0, premier: 0, lieu: 0, autre: 0, tait: 0 }; o.n++;
      function bon(x) { return codes.indexOf(x.code) >= 0 && (k < 0 || x.rang === k || x.avec === k || x.rang === (k.aussi)); } var w = r.defauts.filter(function (x) { return codes.indexOf(x.code) >= 0; })[0]; if (w) { o.nomme++; if (bon(w)) o.lieu++; else R.rates.push(['au mauvais endroit', nom, c, k, w.rang]); } if (r.defauts[0] && codes.indexOf(r.defauts[0].code) >= 0) o.premier++; else if (r.defauts[0]) { o.autre++; R.rates.push(['autre chose', nom, c, k, r.defauts[0].code, r.defauts[0].rang]); } else { o.tait++; if (TOUS) R.rates.push(['rien', nom, c, k]); }
    }
    var l = M.map(function (_, i) { return i; }), grands = l.filter(function (i) { return TC.longueur(M[i]) > 260; }), k, cr = l.filter(function (i) { return G.essais.crochet(TC.reech(M[i], 24)); });
    function ouvert(i) { return TC.dist(M[i][0], M[i][M[i].length - 1]) > 0.55 * TC.longueur(M[i]); }
    essai('trop petit', ['zpetit'], -1, mets(M, 0.52, 0, 0)); essai('dans un coin', ['zcentre'], -1, mets(M, 0.8, un([-170, 170]), 30));
    var b = G.essais.etendue([].concat.apply([], M).map(function (p) { return { x: p[0], y: p[1] }; })); if (Math.min(b.x1 - b.x0, b.y1 - b.y0) > 420) { essai('tout serré', ['zetroit'], -1, mets(M, 0.52, 0, 0, 0.98)); essai('tout aplati', ['zetroit'], -1, mets(M, 0.98, 0, 0, 0.52)); } if (n > 2 && grands.length > 2) essai('penché', ['zpenche'], -1, mets(M, 0.9, 0, 0, 0, un([-1, 1]) * entre(0.29, 0.36)));
    if (grands.length) { k = un(grands); if (ouvert(k)) essai('un trait à l’envers', ['zsens'], k, M.map(function (m, i) { return i === k ? m.slice().reverse() : m; })); }
    if (n > 2) { k = Math.floor(alea() * (n - 1)); var or = l.slice(); or[k] = k + 1; or[k + 1] = k; essai('dans le désordre', ['zrang'], { ordre: or, rang: k }, M); if (n > 3) { k = un(l.filter(function (i) { return TC.longueur(M[i]) > 160; })); essai('un trait oublié', ['zmanque'], k, M); } }
    var droits = grands.filter(function (i) { return TC.longueur(M[i]) > 320 && cr.indexOf(i) < 0; }); if (n > 2 && droits.length) { k = un(droits); essai('trait trop court', ['zcourt'], k, M.map(function (m, i) { if (i !== k) return m; var q = [(m[0][0] + m[m.length - 1][0]) / 2, (m[0][1] + m[m.length - 1][1]) / 2]; return m.map(function (p) { return [q[0] + (p[0] - q[0]) * 0.47, q[1] + (p[1] - q[1]) * 0.47]; }); })); }
    if (cr.length) { k = un(cr); essai('crochet oublié', ['zcrochet'], k, M.map(function (m, i) { if (i !== k) return m; var h = G.essais.crochet(TC.reech(m, 24)).p, u = TC.reech(m, 40), z = 39, e = 1e9; u.forEach(function (p, n) { if (n > 18 && TC.dist(p, h) < e) { e = TC.dist(p, h); z = n; } }); return u.slice(0, z); })); }
    // l'épaisseur, au stylet (la pression) : une attaque sans poids, un milieu qui maigrit, une fin écrasée là où le modèle file en pointe
    if (main.stylet && grands.length) { function z4(i, a, b) { var s = 0, q; for (q = a; q < b; q++) s += W[i][q]; return s / (b - a) / W[i][24]; } var gx = grands.filter(function (i) { return z4(i, 2, 5) > 0.85 && TC.longueur(M[i]) > 380; }); if (gx.length) { k = un(gx); essai('attaque toute fine', ['zattaque'], k, M, [k, function (t) { return t < 0.24 ? 0.08 : 1; }]); } gx = grands.filter(function (i) { return z4(i, 9, 15) > 0.85 * (z4(i, 3, 6) + z4(i, 18, 21)) / 2 && TC.longueur(M[i]) > 380; }); if (gx.length) { k = un(gx); essai('milieu maigre', ['zcorps'], k, M, [k, function (t) { return t > 0.3 && t < 0.68 ? 0.1 : 1.15; }]); } gx = grands.filter(function (i) { return z4(i, 20, 23) < 0.6 && TC.longueur(M[i]) > 380; }); if (gx.length) { k = un(gx); essai('fin écrasée', ['zpointe'], k, M, [k, function (t) { var m = W[k][Math.min(23, Math.round(t * 23))] / W[k][24]; return t > 0.7 ? 1.9 / m : 1; }]); } }
  });
  return R;
}
function tout(l) { return l === 'm-pinceau' ? pinceau() : l === 'zh' ? chinois() : l === 'm-zh' ? maitreChinois() : l === 'm-plumes' ? plumes() : l.indexOf('m-') === 0 ? maitre(l.slice(2)) : langue(l); }
if (require.main !== module) { module.exports = { MOTS: MOTS, JUSTES: JUSTES, FAUX: FAUX, STYLES: STYLES, ABIME: ABIME, main: main, graine: graine }; return; }
if (PART) { process.stdout.write(JSON.stringify(PART.split(',').map(tout))); return; }

// ---------- la grille : par langue, ce qu'on exige ----------
var EXIGE = { accepte: 94, faux: 2, refuse: 95, reproche: 2, nomme: 80, lieu: 95, autre: 6, bien: 90, refait: 85 };       // justes acceptés au moins ; justes refusés pour de bon au plus ; mauvais non acceptés au moins (en %)
function pc(a, b) { return b ? (100 * a / b).toFixed(1) : '-'; }
// le maître : reproches à tort au plus (sur des tracés bien faits) ; endroit abîmé nommé au moins ; montré au bon endroit au moins (parmi les nommés) ;
// un autre défaut dit à la place, au plus ; quelque chose de réussi trouvé au moins ; progrès vu quand la lettre est bien refaite au moins
var parts = SEULE ? SEULE === 'pinceau' ? ['m-pinceau'] : [SEULE, 'm-' + SEULE] : ['fr', 'de', 'es', 'lb', 'en', 'm-fr', 'm-de', 'm-es', 'm-lb', 'm-en', 'zh', 'm-zh,m-plumes', 'm-pinceau'], res = [], attente = parts.length, soucis = 0, debut = Date.now(), CPUS = Math.min(4, Math.max(2, require('os').cpus().length));
// d'abord : chaque modèle montré à l'enfant doit être accepté tel quel
Object.keys(MOTS).forEach(function (lg) { MOTS[lg].forEach(function (m) { STYLES.forEach(function (st) { var v = J.mot(L.pose(m, st).traits.map(function (t) { return t.pts; }), m); if (v.avis !== 'bien') { soucis++; console.log('  ✗ le modèle « ' + m + ' » (' + st + ') est jugé ' + v.avis + ' : ' + (v.conseil && v.conseil.texte)); } }); }); });
var file = parts.slice(); function suivante() {
  var p = file.shift(); if (!p) return; var e = cp.spawn(process.execPath, [__filename, '--part=' + p, '--graine=' + GRAINE, '--fois=' + FOIS].concat(TOUS ? ['--tous'] : []), { stdio: ['ignore', 'pipe', 'inherit'] }), s = ''; e.stdout.on('data', function (d) { s += d; });
  e.on('close', function (code) { if (code) { soucis++; console.log('  ✗ mesure interrompue : ' + p); } else JSON.parse(s).forEach(function (x) { x.maitreSeul = /^m-/.test(p); res.push(x); }); suivante(); if (!--attente) bilan(); });
} for (var np = 0; np < CPUS; np++) suivante();
function bilan() {
  var ordre = ['fr', 'de', 'lb', 'en', 'es', 'zh', 'pinceau', 'plumes']; res.sort(function (a, b) { return ordre.indexOf(a.lg) - ordre.indexOf(b.lg); });
  res.filter(function (R) { return !R.maitreSeul; }).forEach(function (R) {
    ['justes', 'faux'].forEach(function (g) { var t = { oui: 0, doute: 0, non: 0, n: 0 }; Object.keys(R[g]).forEach(function (k) { for (var x in t) t[x] += R[g][k][x]; }); R[g + 'T'] = t; });
    var a = R.justesT, b = R.fauxT, A = 100 * a.oui / a.n, F = 100 * a.non / a.n, B = 100 * (b.n - b.oui) / b.n, ok = A >= EXIGE.accepte && F <= EXIGE.faux && B >= EXIGE.refuse; if (!ok) soucis++;
    console.log((ok ? '✓ ' : '✗ ') + R.lg + ' : justes acceptés ' + A.toFixed(1) + ' %, redemandés ' + pc(a.doute, a.n) + ' %, refusés ' + F.toFixed(1) + ' % (' + a.n + ') ; mauvais arrêtés ' + B.toFixed(1) + ' %, dont redemandés ' + pc(b.doute, b.n) + ' % (' + b.n + ')' + (R.ms ? ' ; ' + (R.ms / R.n).toFixed(0) + ' ms par mot (au pire ' + R.pire.toFixed(0) + ')' : ''));
    if (DETAIL) { ['justes', 'faux'].forEach(function (g) { Object.keys(R[g]).forEach(function (k) { var o = R[g][k]; console.log('     ' + (g === 'faux' ? 'faux  ' : 'juste ') + k + ' : ' + (g === 'faux' ? pc(o.n - o.oui, o.n) + ' % arrêtés' : pc(o.oui, o.n) + ' % acceptés') + ', ' + pc(o.doute, o.n) + ' % redemandés (' + o.n + ')'); }); }); console.log('     conseils sur les justes : ' + JSON.stringify(R.conseils)); R.rates.slice(0, +opt('rates', 14)).forEach(function (x) { console.log('       ' + x.join(' | ')); }); }
  });
  var X = { n: 0, reproches: 0 }, A = { n: 0, nomme: 0, premier: 0, lieu: 0, autre: 0, tait: 0 }, T = {}, F = { n: 0, vu: 0, faux: 0 }; console.log('— Le maître —');
  res.forEach(function (R) {
    var m = R.maitre || R.doux, bon; if (m) { bon = 100 * m.reproches / m.n <= EXIGE.reproche && 100 * m.bien / m.n >= EXIGE.bien; if (!bon) soucis++; X.n += m.n; X.reproches += m.reproches; console.log((bon ? '✓ ' : '✗ ') + R.lg + ' : sur des tracés bien faits, repris à tort ' + pc(m.reproches, m.n) + ' % (' + m.n + '), quelque chose de réussi trouvé ' + pc(m.bien, m.n) + ' %' + (m.ms ? ' ; ' + (m.ms / m.n).toFixed(1) + ' ms' : '')); if (DETAIL && m.quoi) { console.log('     ' + JSON.stringify(m.par)); m.quoi.slice(0, 12).forEach(function (q) { console.log('       ' + q); }); } }
    if (R.tait) { bon = 100 * R.tait.vu / R.tait.n <= 5 && 100 * R.justes.oui / R.justes.n >= 90; if (!bon) soucis++; console.log((bon ? '✓ ' : '✗ ') + R.lg + ' : un autre caractère écrit à la place, pris pour lui ' + pc(R.tait.vu, R.tait.n) + ' % (' + R.tait.n + ') ; bien écrit, tous ses traits reconnus dans l’ordre ' + pc(R.justes.oui, R.justes.n) + ' %'); }
    if (!R.par) return; var t = { n: 0, nomme: 0, premier: 0, lieu: 0, autre: 0, tait: 0 }; Object.keys(R.par).forEach(function (k) { var z = T[k] = T[k] || { n: 0, nomme: 0, premier: 0, lieu: 0, autre: 0, tait: 0 }; for (var x in t) { t[x] += R.par[k][x]; z[x] += R.par[k][x]; A[x] += R.par[k][x]; } });
    bon = 100 * t.nomme / t.n >= EXIGE.nomme && 100 * t.lieu / t.nomme >= EXIGE.lieu && 100 * t.autre / t.n <= EXIGE.autre; if (R.refait) { F.n += R.refait.n; F.vu += R.refait.vu; F.faux += R.refait.faux; } if (!bon) soucis++;
    console.log((bon ? '✓ ' : '✗ ') + R.lg + ' : endroit abîmé nommé ' + pc(t.nomme, t.n) + ' %, dont au bon endroit ' + pc(t.lieu, t.nomme) + ' % ; autre chose dit à la place ' + pc(t.autre, t.n) + ' % ; se tait ' + pc(t.tait, t.n) + ' % (' + t.n + ')'); if (DETAIL) R.rates.slice(0, +opt('rates', 14)).forEach(function (x) { console.log('       ' + x.join(' | ')); });
  });
  console.log('  par défaut : ' + Object.keys(T).map(function (k) { return k + ' ' + Math.round(100 * T[k].nomme / T[k].n) + ' %'; }).join(', '));
  if (F.n) { var fb = 100 * F.vu / F.n >= EXIGE.refait && !F.faux; if (!fb) soucis++; console.log((fb ? '✓ ' : '✗ ') + 'une lettre bien refaite est vue comme un progrès ' + pc(F.vu, F.n) + ' % (' + F.n + ') ; la même lettre jamais : ' + F.faux); }
  console.log('  en tout : ' + X.n + ' tracés bien faits, ' + pc(X.reproches, X.n) + ' % repris à tort ; ' + A.n + ' tracés abîmés, ' + pc(A.nomme, A.n) + ' % bien nommés, ' + pc(A.autre, A.n) + ' % nommés de travers');
  console.log((soucis ? '✗ ' + soucis + ' souci(s)' : 'Tout est en ordre') + ', en ' + Math.round((Date.now() - debut) / 1000) + ' s. Tracés fabriqués par ordinateur : aucune vraie main n’a servi à cette mesure.'); process.exit(soucis ? 1 : 0);
}
