// node verifier.js : contrôle que chaque défi est faisable.
// - silhouettes des 7 ans : la solution enregistrée (solutions.js) utilise exactement les pièces prévues, sans chevauchement,
//   chaque pièce est dans la silhouette dessinée, les aires sont égales (donc la silhouette est couverte exactement) et la figure tient d'un bloc ;
// - figures des 4 ans : les pièces ne se chevauchent pas ;
// - questions : la réponse attendue est recalculée (triangles, aire, périmètre, angles droits, traits sur le quadrillage).
// Sort avec le code 1 si un défi ne passe pas.
'use strict';
var G = require('./geo.js'), F = require('./figures.js'), S = require('./solutions.js'), D = require('./grands.js'), M = require('./mesures.js');
var soucis = 0;
function dit(ok, texte) { if (!ok) soucis++; console.log((ok ? '  ok    ' : '  ECHEC ') + texte); }

console.log('Silhouettes (pièces sans chevauchement qui couvrent exactement la forme)');
Object.keys(F.DESSINS).forEach(function (nom) {
  var d = F.DESSINS[nom], sol = S[nom], prevues = (d.pieces || F.TANGRAM).slice().sort().join(' ');
  if (!sol) return dit(false, nom + ' : pas de solution enregistrée');
  var silhouette = G.morceauxDessin(d.dessin), aireS = G.aireMorceaux(silhouette), pb = [];
  if (sol.map(function (s) { return s[0]; }).sort().join(' ') !== prevues) pb.push('pièces ' + sol.map(function (s) { return s[0]; }).join(''));
  var parts = sol.map(function (s) {
    if (!G.retrouver(G.recentrer(F.FORMES[s[0]].pts), s[1], 2)) pb.push(s[0] + ' déformée');
    return F.morceaux(s[1]);
  });
  var somme = 0;
  parts.forEach(function (p, i) {
    var a = G.aireMorceaux(p); somme += a;
    if (Math.abs(G.aireCommune(p, silhouette) - a) > 1e-6) pb.push('pièce ' + (i + 1) + ' dépasse');
    for (var j = i + 1; j < parts.length; j++) if (G.aireCommune(p, parts[j]) > 1e-6) pb.push('pièces ' + (i + 1) + ' et ' + (j + 1) + ' se chevauchent');
  });
  if (Math.abs(somme - aireS) > 1e-6) pb.push('aire des pièces ' + somme + ' ≠ aire de la silhouette ' + aireS);
  // d'un seul bloc : deux pièces se touchent si elles partagent un bout de côté
  function touche(P, Q) {
    for (var i = 0; i < P.length; i++) for (var j = 0; j < Q.length; j++) {
      var a = P[i], b = P[(i + 1) % P.length], c = Q[j], e = Q[(j + 1) % Q.length], dx = b[0] - a[0], dy = b[1] - a[1], L = dx * dx + dy * dy;
      if (Math.abs(dx * (c[1] - a[1]) - dy * (c[0] - a[0])) > 1e-9 || Math.abs(dx * (e[1] - a[1]) - dy * (e[0] - a[0])) > 1e-9) continue;
      var t1 = ((c[0] - a[0]) * dx + (c[1] - a[1]) * dy) / L, t2 = ((e[0] - a[0]) * dx + (e[1] - a[1]) * dy) / L;
      if (Math.min(1, Math.max(t1, t2)) - Math.max(0, Math.min(t1, t2)) > 1e-6) return true;
    }
    return false;
  }
  var vus = [0], file = [0];
  while (file.length) { var k = file.pop(); sol.forEach(function (s, j) { if (vus.indexOf(j) < 0 && touche(sol[k][1], s[1])) { vus.push(j); file.push(j); } }); }
  if (vus.length !== sol.length) pb.push('figure en plusieurs morceaux');
  dit(!pb.length, nom + ' : ' + sol.length + ' pièces, aire ' + aireS + (pb.length ? ' — ' + pb.join(', ') : ''));
});

console.log('Figures des 4 ans (pièces sans chevauchement)');
Object.keys(F.PETITS).forEach(function (nom) {
  var f = F.PETITS[nom], pb = [], polys = f.pieces.map(function (p) { if (!F.NOMS[p.n]) pb.push('forme inconnue ' + p.n); return [p.c ? G.rond(p.c[0], p.c[1], p.r, 80) : p.p]; });
  polys.forEach(function (p, i) { for (var j = i + 1; j < polys.length; j++) if (G.aireCommune(p, polys[j]) > 1e-3) pb.push('pièces ' + (i + 1) + ' et ' + (j + 1) + ' se chevauchent'); });
  dit(!pb.length && f.pieces.length >= 2 && f.pieces.length <= 6, nom + ' : ' + f.pieces.length + ' pièces' + (pb.length ? ' — ' + pb.join(', ') : ''));
});

// la montée : chaque place de sauvegarde sert une seule fois, le nombre de pièces des 4 ans ne saute pas de plus de deux
// d'un défi au suivant dans une étape, et ce qui dépasse le CE1 est annoncé « Défi » dans la dernière étape
[4, 7].forEach(function (age) {
  dit(D[age].map(function (d) { return d.memo; }).sort(function (a, b) { return a - b; }).every(function (x, i) { return x === i; }), age + ' ans : une place de sauvegarde par défi');
});
D[7].forEach(function (d, i) {
  var dur = (d.etapes || []).some(function (e) { return (e.parmi || [e]).some(function (x) { return x.quoi === 'perimetre'; }); });
  if (dur) dit(i >= 2 * D.PAR_ETAPE[7] && /^Défi/.test(d.titre), 'le périmètre attend la dernière étape (' + (i + 1) + '. ' + d.titre + ')');
});
[4, 7].forEach(function (age) {
  console.log('Défis des ' + age + ' ans');
  dit(D[age].length >= 10 && D[age].length % D.PAR_ETAPE[age] === 0, D[age].length + ' défis, ' + D[age].length / D.PAR_ETAPE[age] + ' étapes');
  var silhouettes = 0;
  D[age].forEach(function (d, i) {
    // toutes les variantes d'une question tirée au sort sont contrôlées
    var plat = function (l) { return l && [].concat.apply([], l.map(function (e) { return e.parmi || [e]; })); }, d0 = d, c;
    d = {}; for (c in d0) d[c] = d0[c]; d.etapes = plat(d0.etapes); d.figures = plat(d0.figures);
    if (!d.retiens) dit(false, (i + 1) + '. pas de phrase à retenir');
    if (age === 4 && d.dire && d.dire.length > 110) dit(false, (i + 1) + '. consigne trop longue à écouter (' + d.dire.length + ' signes)');
    var n = (i + 1) + '. ' + d.type + ' ';
    if (d.type === 'puzzle' || d.type === 'tangram' || d.type === 'pavage') {
      var existe = age === 4 ? !!F.PETITS[d.figure] : !!(F.DESSINS[d.figure] && S[d.figure]);
      if (d.type === 'tangram') silhouettes++;
      dit(existe && (age === 7 || !!d.dire), n + d.figure);
    } else if (d.type === 'compte') {
      dit(d.etapes.every(function (e) { return M.choix(e.pts.length, 3).indexOf(e.pts.length) >= 0; }), n + d.etapes.map(function (e) { return e.pts.length + ' ' + e.quoi; }).join(', '));
    } else if (d.type === 'angles') {
      var nb = d.figures.map(function (p) { return M.droits(p).length; });
      dit(nb.every(function (x) { return x >= 1; }), n + nb.join(', ') + ' angles droits');
      // à l'œil, un angle de 80 ou 98 degrés passe pour droit : les autres angles doivent s'en écarter franchement
      d.figures.forEach(function (p, k) { p.forEach(function (q, s) { var a = M.angle(p, s); if (Math.abs(a - 90) > 1e-6 && Math.abs(a - 90) < 15) dit(false, n + 'figure ' + (k + 1) + ' : angle de ' + Math.round(a) + '°, trop proche de l’angle droit'); }); });
    } else if (d.type === 'mesure') {
      var r = d.etapes.map(function (e) { return e.quoi === 'aire' ? M.aire(e.dessin) : M.bord(e.dessin).length; });
      dit(d.etapes.every(function (e, k) { return r[k] > 0 && (e.quoi === 'aire' || e.dessin.join('').replace(/[#.]/g, '') === '') && r[k] === Math.round(r[k]); }), n + d.etapes.map(function (e, k) { return e.quoi + ' ' + r[k]; }).join(', '));
    } else if (d.type === 'triangles') {
      var t = d.etapes.map(function (e) { return G.triangles(e.segs).length; });
      dit(d.etapes.every(function (e, k) { return e.rep === t[k]; }), n + t.join(', ') + ' triangles (attendu ' + d.etapes.map(function (e) { return e.rep; }).join(', ') + ')');
    } else if (d.type === 'reproduire') {
      dit(d.etapes.every(function (e) {
        return e.segs.every(function (s) { return s.every(function (v, k) { return v === Math.round(v) && v >= 0 && v < e.taille[k % 2]; }) && (s[0] !== s[2] || s[1] !== s[3]); });
      }), n + d.etapes.map(function (e) { return Object.keys(M.pas(e.segs)).length + ' petits traits'; }).join(', '));
    } else dit(false, n + 'type inconnu');
  });
  if (age === 7) dit(silhouettes >= 12, silhouettes + ' tangrams sans contour intérieur');
});
console.log('Le troisième établi (3000 questions de chaque sorte, recalculées à partir du dessin)');
(function () {
  function polys(q, c) { return q.dessin.filter(function (x) { return x[0] === 'poly' && (!c || x[2].indexOf(c) === 0); }).map(function (x) { return x[1]; }); }
  function textes(q) { return q.dessin.filter(function (x) { return x[0] === 'texte'; }).map(function (x) { return x[3]; }); }
  function nb(t) { return parseFloat(String(t).replace(',', '.')); }
  function pres(a, b, e) { return Math.abs(a - b) <= (e || 1e-6); }
  function perim(p) { return p.reduce(function (s, a, i) { var b = p[(i + 1) % p.length]; return s + Math.hypot(a[0] - b[0], a[1] - b[1]); }, 0); }
  // un dé que l'on roule sur le patron : la face posée sur chaque carré (autre façon de plier que celle du jeu)
  function rouler(d) { var pos = {}, c = []; d.forEach(function (l, y) { l.split('').forEach(function (k, x) { if (k === '#') c.push(x + ',' + y); }); });
    (function va(k, D) { pos[k] = D.b; var x = +k.split(',')[0], y = +k.split(',')[1]; [[1, 0, { b: D.e, e: D.t, t: D.o, o: D.b, n: D.n, s: D.s }], [-1, 0, { b: D.o, o: D.t, t: D.e, e: D.b, n: D.n, s: D.s }], [0, 1, { b: D.s, s: D.t, t: D.n, n: D.b, e: D.e, o: D.o }], [0, -1, { b: D.n, n: D.t, t: D.s, s: D.b, e: D.e, o: D.o }]].forEach(function (m) { var z = (x + m[0]) + ',' + (y + m[1]); if (c.indexOf(z) >= 0 && pos[z] === undefined) va(z, m[2]); }); })(c[0], { b: 1, t: 6, n: 2, s: 5, e: 3, o: 4 });
    return c.map(function (k) { return pos[k]; }); }
  function valeurCote(q) { var p = polys(q, 'bois')[0], t = q.dessin.filter(function (x) { return x[0] === 'texte'; }), r = []; t.forEach(function (x) { p.forEach(function (a, i) { var b = p[(i + 1) % p.length], mx = (a[0] + b[0]) / 2, my = (a[1] + b[1]) / 2; r.push([Math.hypot(mx - x[1], my - x[2]), nb(x[3]) / Math.hypot(a[0] - b[0], a[1] - b[1])]); }); }); r.sort(function (a, b) { return a[0] - b[0]; }); return r[0][1]; }      // combien de mètres vaut une unité du dessin : l'étiquette la plus proche d'un côté
  var J = {
    rapporteur: function (q) { var g = q.dessin.filter(function (x) { return x[5] === 'gros'; }), u = [g[0][3] - g[0][1], g[0][4] - g[0][2]], v = [g[1][3] - g[1][1], g[1][4] - g[1][2]]; return Math.acos((u[0] * v[0] + u[1] * v[1]) / Math.hypot(u[0], u[1]) / Math.hypot(v[0], v[1])) * 180 / Math.PI; },
    triangle: function (q) { return M.angle(polys(q)[0], 2); }, polygone: function (q) { var p = polys(q)[0]; return p.reduce(function (s, _, i) { return s + M.angle(p, i); }, 0); }, quadrilatere: function (q) { return Math.round(M.angle(polys(q)[0], 3)); },
    tour: function (q) { return perim(polys(q)[0]) * valeurCote(q); }, tourcoude: function (q) { return perim(polys(q)[0]) * valeurCote(q); }, aire: function (q) { return Math.abs(G.aire(polys(q)[0])) * Math.pow(valeurCote(q), 2); }, airecoude: function (q) { return Math.abs(G.aire(polys(q)[0])) * Math.pow(valeurCote(q), 2); },
    airetriangle: function (q) { return Math.abs(G.aire(polys(q)[0])) * Math.pow(q.donnee[0] / Math.hypot(polys(q)[0][0][0] - polys(q)[0][1][0], polys(q)[0][0][1] - polys(q)[0][1][1]), 2); },
    solide: function (q) { var a = q.dessin.filter(function (x) { return x[0] === 'trait'; }).length, s = q.dessin.filter(function (x) { return x[0] === 'point'; }).length; return { 'arêtes': a, sommets: s, faces: a - s + 2 }[q.donnee[2]]; },
    cubes: function (q) { return q.donnee.reduce(function (s, l) { return s + l.reduce(function (x, y) { return x + y; }, 0); }, 0); }, volume: function (q) { return textes(q).reduce(function (v, t) { return v * nb(t); }, 1); },
    cercle: function (q) { var t = nb(textes(q)[0]), g = q.dessin.filter(function (x) { return x[0] === 'trait'; })[0], rayon = pres(g[3] - g[1], 2.2); return /rayon est/.test(q.question) ? (rayon ? 2 * t : NaN) : /diamètre est/.test(q.question) ? (rayon ? NaN : t / 2) : /tour/.test(q.question) ? (rayon ? NaN : t * 3.14) : (rayon ? t * t * 3.14 : NaN); },
    agrandir: function (q) { var p = polys(q), k = perim(p[1]) / perim(p[0]), t = textes(q); return q.donnee[3] ? nb(t[1]) * k * k : nb(t[0]) * k; },
    pythagore: function (q) { var p = polys(q)[0], t = textes(q); return t[1] === '?' ? Math.sqrt(nb(t[2]) * nb(t[2]) - nb(t[0]) * nb(t[0])) : Math.sqrt(nb(t[0]) * nb(t[0]) + nb(t[1]) * nb(t[1])); }
  };
  dit(D[9].length === 15 && D[9].length === D.ETAPES[9].length * D.PAR_ETAPE[9], '15 défis en 3 étapes de 5'); 
  var plis = D.PATRONS.map(rouler), formes = {}; D.PATRONS.concat(D.FAUX).forEach(function (d) { var l = []; for (var k = 0; k < 8; k++) { d = d[0].split('').map(function (_, x) { return d.map(function (r) { return r[x]; }).join(''); }); if (k % 2) d = d.slice().reverse(); l.push(d.join('/')); } formes[l.sort()[0]] = 1; });
  dit(plis.length === 11 && plis.every(function (f) { return new Set(f).size === 6; }) && D.FAUX.every(function (d) { return d.join('').replace(/\./g, '').length === 6 && new Set(rouler(d)).size < 6; }) && Object.keys(formes).length === 11 + D.FAUX.length, 'les 11 patrons du cube, tous différents, et ' + D.FAUX.length + ' faux patrons');
  D[9].forEach(function (d, i) {
    if (d.type !== 'question') { dit(d.miroir && d.etapes.every(function (e) { return e.segs.every(function (s) { return s.every(function (v, k) { return v >= 0 && v < e.taille[k % 2]; }); }); }), (i + 1) + '. ' + d.titre); return; }
    var mal = '', vues = {}; for (var n = 0; n < 3000 && !mal; n++) {
      var q = D.QUESTIONS[d.id](Math.random), r, bon; vues[JSON.stringify(q.donnee)] = 1;
      if (q.id === 'patronvrai') bon = q.bonne === (new Set(rouler(q.donnee)).size === 6 ? 'oui' : 'non'); else if (q.id === 'patron') { var f = rouler(q.donnee[0]); bon = f[q.donnee[1].indexOf(q.donnee[2])] + f[q.donnee[1].indexOf(+q.bonne)] === 7; } else { r = J[q.id](q); bon = pres(r, nb(q.bonne), q.id === 'quadrilatere' ? 1.01 : 0.006); }
      var pts = [].concat.apply([], polys(q)).concat(q.dessin.filter(function (x) { return x[0] === 'texte'; }).map(function (x) { return [x[1], x[2]]; })), tx = q.dessin.filter(function (x) { return x[0] === 'texte'; });
      if (!bon) mal = 'réponse ' + r; else if (new Set(q.choix).size !== q.choix.length || q.choix.indexOf(q.bonne) < 0 || q.choix.length !== (q.id === 'patronvrai' ? 2 : 4)) mal = 'choix'; else if (pts.some(function (p) { return p[0] < -0.12 || p[0] > 6.12 || p[1] < -0.2 || p[1] > 5.2; })) mal = 'hors du cadre';
      else if (tx.some(function (a, k) { return tx.some(function (b, m) { return m > k && Math.hypot((a[1] - b[1]) / 1.5, a[2] - b[2]) < 0.27; }); })) mal = 'textes qui se touchent';
      else if (/undefined|NaN|'|\.\.\./.test(JSON.stringify([q.question, q.fin, q.astuce, q.etapes.map(function (e) { return e.t; })]))) mal = 'texte'; if (mal) mal += ' ' + JSON.stringify(q).slice(0, 700);
    }
    dit(!mal && d.retiens, (i + 1) + '. ' + d.titre + ' : ' + Object.keys(vues).length + ' questions différentes' + (mal ? ' — ' + mal : ''));
  });
})();

console.log(soucis ? soucis + ' souci(s)' : 'Tout est faisable.');
process.exit(soucis ? 1 : 0);
