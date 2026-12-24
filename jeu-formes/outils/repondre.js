// Refait la réponse d'un grand défi à partir de ce que l'enfant voit : le texte et la figure. Rien ne vient de grands.js,
// sauf les dessins des quadrilatères et des solides, dont on mesure ici les côtés, les angles, les faces et les arêtes.
// Sert à verifier.js (toutes les questions) et à outils/ages.js (le robot qui joue).
'use strict';
var X = require('../grands.js');
function nb(v) { return String(Math.round(v * 100) / 100).replace('.', ','); }
function aire(p) { var s = 0; p.forEach(function (a, i) { var b = p[(i + 1) % p.length]; s += a[0] * b[1] - a[1] * b[0]; }); return Math.abs(s) / 2; }
function long(a, b) { return Math.sqrt((a[0] - b[0]) * (a[0] - b[0]) + (a[1] - b[1]) * (a[1] - b[1])); }
function eg(a, b) { return Math.abs(a - b) < 1e-6; }
// les axes : chaque médiatrice de deux sommets et chaque droite par deux sommets, essayée pour de bon par pliage
function axes(p) {
  var l = [], n = p.length, i, j;
  function pli(a, d) {      // la droite par a, de direction d
    var L = d[0] * d[0] + d[1] * d[1]; if (L < 1e-9) return;
    var ok = p.every(function (q) { var t = ((q[0] - a[0]) * d[0] + (q[1] - a[1]) * d[1]) / L, r = [2 * (a[0] + t * d[0]) - q[0], 2 * (a[1] + t * d[1]) - q[1]]; return p.some(function (z) { return long(z, r) < 1e-6; }); });
    var g = (Math.atan2(d[1], d[0]) * 180 / Math.PI + 360) % 180; if (ok && !l.some(function (h) { return Math.abs(h - g) < 1e-4 || Math.abs(Math.abs(h - g) - 180) < 1e-4; })) l.push(g);
  }
  for (i = 0; i < n; i++) for (j = i + 1; j < n; j++) { var a = p[i], b = p[j]; pli([(a[0] + b[0]) / 2, (a[1] + b[1]) / 2], [a[1] - b[1], b[0] - a[0]]); pli(a, [b[0] - a[0], b[1] - a[1]]); }
  return l.length;
}
function traits(p) {        // ce qu'on peut mesurer sur un quadrilatère
  var c = [0, 1, 2, 3].map(function (i) { return long(p[i], p[(i + 1) % 4]); }), v = [0, 1, 2, 3].map(function (i) { var a = p[i], b = p[(i + 1) % 4]; return [b[0] - a[0], b[1] - a[1]]; });
  var droits = [0, 1, 2, 3].filter(function (i) { var a = v[i], b = v[(i + 1) % 4]; return eg(a[0] * b[0] + a[1] * b[1], 0); }).length, par = [0, 1].filter(function (i) { return eg(v[i][0] * v[i + 2][1] - v[i][1] * v[i + 2][0], 0); }).length;
  var d1 = [p[2][0] - p[0][0], p[2][1] - p[0][1]], d2 = [p[3][0] - p[1][0], p[3][1] - p[1][1]];
  return { egaux: c.every(function (x) { return eg(x, c[0]); }), droits: droits, paires: par, dEgales: eg(long(p[0], p[2]), long(p[1], p[3])), dDroit: eg(d1[0] * d2[0] + d1[1] * d2[1], 0), dMilieu: eg(p[0][0] + p[2][0], p[1][0] + p[3][0]) && eg(p[0][1] + p[2][1], p[1][1] + p[3][1]) };
}
function convient(q, t) {   // le quadrilatère mesuré correspond-il à chaque indice du texte ?
  var ok = true; function si(re, x) { if (re.test(q)) ok = ok && x; }
  if (/diagonales/.test(q)) {
    si(/en leur milieu/, t.dMilieu); si(/(et|milieu et) à angle droit/, t.dDroit); si(/mais pas à angle droit/, !t.dDroit); si(/n’ont pas la même longueur/, !t.dEgales); si(/ont la même longueur/, t.dEgales); return ok;
  }
  si(/4 côtés ont la même longueur/, t.egaux); si(/je n’ai pas d’angle droit|ni angle droit/, t.droits === 0); si(/J’ai 4 angles droits/, t.droits === 4); si(/ne sont pas égaux|ni 4 côtés égaux/, !t.egaux); si(/seulement 2 côtés parallèles/, t.paires === 1); si(/deux à deux/, t.paires === 2); return ok;
}
function aretes(F) { var v = {}; F.forEach(function (f) { f.forEach(function (a, i) { var b = f[(i + 1) % f.length], k = Math.min(a, b) + '-' + Math.max(a, b); v[k] = (v[k] || 0) + 1; }); }); return v; }
// plier dans l'espace : chaque case emporte son repère (vers la droite, vers le bas, dehors)
function plier(c) {
  var m = function (v) { return v.map(function (x) { return -x; }); }, F = {}, k = function (p) { return p.join(); }, file = [[c[0], [1, 0, 0], [0, 1, 0], [0, 0, 1]]], x;
  F[k(c[0])] = file[0][3];
  while ((x = file.pop())) { var p = x[0], u = x[1], v = x[2], n = x[3];
    [[[1, 0], m(n), v, u], [[-1, 0], n, v, m(u)], [[0, 1], u, m(n), v], [[0, -1], u, n, m(v)]].forEach(function (y) { var q = [p[0] + y[0][0], p[1] + y[0][1]]; if (c.some(function (z) { return k(z) === k(q); }) && !F[k(q)]) { F[k(q)] = y[3]; file.push([q, y[1], y[2], y[3]]); } }); }
  return c.map(function (p) { return F[k(p)]; });
}
function cube(c) { var v = {}; plier(c).forEach(function (n) { v[n.map(function (x) { return x + 0; }).join()] = 1; }); return Object.keys(v).length === 6; }
function oppose(c, i) { var f = plier(c); return f.findIndex(function (n) { return n.every(function (x, j) { return x + f[i][j] === 0; }); }); }
function tour(d) { var a = 0, j = 0; d.forEach(function (l, y) { l.split('').forEach(function (s, x) { if (s !== '#') return; a++; if (l.charAt(x + 1) === '#') j++; if ((d[y + 1] || '').charAt(x) === '#') j++; }); }); return { aire: a, tour: 4 * a - 2 * j }; }

function reponse(q) {
  var f = q.fig, t = q.q, n = (t.replace(/3,14/g, '').match(/\d+/g) || []).map(Number), a, b, c, l;
  switch (f.t) {
    case 'poly': return nb(axes(f.pts));
    case 'rapporteur': return f.a + '°';
    case 'partage': return (/plat/.test(t) ? 180 : 90) - f.x + '°';
    case 'quads':
      if ((a = /^Un (\S+) est-il (?:aussi|toujours) un (\S+) \?/.exec(t))) { b = { carré: 'carre' }[a[1]] || a[1]; c = { carré: 'carre' }[a[2]] || a[2]; return b === 'carre' ? /^Oui/ : /^Non/; }
      l = f.l.filter(function (k) { return convient(t, traits(X.QUAD[k][1])); }); return l.length === 1 ? X.QUAD[l[0]][0] : 'il y a ' + l.length + ' figures possibles';
    case 'cercle': return nb(f.s === 'rayon' ? 2 * n[0] : f.s === 'diametre' ? n[0] / 2 : f.s === 'carre' ? n[1] / 2 : f.s === 'deux' ? n[0] + n[1] : 3.14 * n[0]) + ' cm';
    case 'cotes':
      if (/côté marqué/.test(t)) return nb(n[0] / f.pts[2][1]) + ' cm';
      if (/périmètre de ce rectangle est/.test(t)) return nb(f.pts[2][0] * (n[0] / 2 - f.pts[2][0])) + ' cm²';
      if (/L’aire du rectangle est/.test(t)) return aire(f.pts) * 2 === n[0] ? nb(n[0] / 2) + ' cm²' : '?';
      return nb(aire(f.pts) - (f.trou ? f.trou[2] * f.trou[3] : 0)) + ' cm²';
    case 'deux': a = tour(f.A); b = tour(f.B); c = /grand périmètre/.test(t) ? 'tour' : 'aire';
      if (/même aire/.test(t) && a.aire !== b.aire || /le même périmètre/.test(t) && a.tour !== b.tour) return 'énoncé faux';
      if ((l = /enlevé (un|des) carreaux? à (.)/.exec(t)) && ((l[2] === 'A' ? a.aire - b.aire : b.aire - a.aire) < (l[1] === 'un' ? 1 : 2) || l[1] === 'un' && Math.abs(a.aire - b.aire) !== 1)) return 'énoncé faux';
      return a[c] > b[c] ? 'A' : a[c] < b[c] ? 'B' : 'Pareil';
    case 'zoom': c = /par 3/.test(t) ? 3 : 2; return c !== f.k ? '?' : /périmètre/.test(t) ? 2 * (f.a * c + f.b * c) + ' cm' : /Par combien/.test(t) ? nb(f.a * c * f.b * c / (f.a * f.b)) : f.a * c * f.b * c + ' cm²';
    case 'plan': return n[1] * n[2] + ' m';
    case 'solide': a = aretes(f.F); if (Object.keys(a).some(function (k) { return a[k] !== 2; }) || f.S.length - Object.keys(a).length + f.F.length !== 2) return 'solide ouvert';
      return String(/faces/.test(t) ? f.F.length : /arêtes/.test(t) ? Object.keys(a).length : f.S.length);
    case 'solides':
      l = f.l.filter(function (k) { var F = X.SOLIDES[k].s.F, S = X.SOLIDES[k].s.S, tri = F.filter(function (x) { return x.length === 3; }).length, car = F.filter(function (x) { if (x.length !== 4) return false; var d = x.map(function (i, j) { var u = S[i], v = S[x[(j + 1) % 4]]; return Math.hypot(u[0] - v[0], u[1] - v[1], u[2] - v[2]); }); return d.every(function (y) { return Math.abs(y - d[0]) < 1e-6; }); }).length;
        if (F.length !== n[0]) return false; if (/toutes carrées/.test(t)) return car === F.length; if (/toutes en triangle/.test(t)) return tri === F.length; if (/1 carré et 4 triangles/.test(t)) return car === 1 && tri === 4; return tri === 2 && F.length - tri === 3; });
      return l.length === 1 ? X.SOLIDES[l[0]].nom : 'il y a ' + l.length + ' solides possibles';
    case 'patrons': l = f.l.map(cube); return l.filter(Boolean).length === 1 ? 'ABC'.charAt(l.indexOf(true)) : 'patrons ' + l;
    case 'patron': if (!cube(f.c)) return 'pas un cube'; a = oppose(f.c, f.v); return /dé/.test(t) ? f.m[f.v] === '?' && f.m[a] ? String(7 - f.m[a]) : '?' : t.indexOf('la face ' + f.m[f.v] + ' ') > 0 ? f.m[a] : '?';
    case 'cubes': return String(f.L * f.l * f.h - f.moins);
    case 'boite': return f.L * f.l * f.h + (/litres/.test(t) ? ' L' : ' cm³');
  }
}
// la place, parmi les choix, de la réponse recalculée ; -1 si elle n'y est pas une seule fois
function place(q) { var r = reponse(q), l = q.choix.map(function (c, i) { return (r instanceof RegExp ? r.test(c.t) : c.t === r) ? i : -1; }).filter(function (i) { return i >= 0; }); return l.length === 1 ? l[0] : -1; }
module.exports = { reponse: reponse, place: place, cube: cube, traits: traits };
