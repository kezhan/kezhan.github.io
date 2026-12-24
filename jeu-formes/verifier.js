// node verifier.js : contrôle que chaque défi est faisable.
// - silhouettes des 7 ans : la solution enregistrée (solutions.js) utilise exactement les pièces prévues, sans chevauchement,
//   chaque pièce est dans la silhouette dessinée, les aires sont égales (donc la silhouette est couverte exactement) et la figure tient d'un bloc ;
// - figures des 4 ans : les pièces ne se chevauchent pas ;
// - questions : la réponse attendue est recalculée (triangles, aire, périmètre, angles droits, traits sur le quadrillage).
// Sort avec le code 1 si un défi ne passe pas.
'use strict';
var G = require('./geo.js'), F = require('./figures.js'), S = require('./solutions.js'), D = require('./defis.js'), M = require('./mesures.js');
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
console.log(soucis ? soucis + ' souci(s)' : 'Tout est faisable.');
process.exit(soucis ? 1 : 0);
