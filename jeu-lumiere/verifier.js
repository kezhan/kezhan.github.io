// Vérifie les défis avec le calcul du jeu (lumiere.js et les règles de defis.js) : node jeu-lumiere/verifier.js
//   miroirs : le départ n'est pas gagné, la solution notée gagne et supporte un degré d'erreur, et une recherche de tous les
//             angles (pas de 0,5° ou 1°) montre qu'on ne gagne jamais sans toucher tous les miroirs ;
//   prisme  : même chose en tournant le prisme, et sans prisme la lumière n'atteint pas l'écran ;
//   ombres, Soleil, Lune, matières, jour et nuit : chaque but est atteignable par le geste permis et n'est pas gagné d'avance ;
//   physique : l'angle de réflexion égale l'angle d'incidence, l'ombre du style tombe sur les lignes horaires en toute saison…
//   tirages : chaque défi est un modèle dont D.tirer fait une partie (objet, étoile, heure, question, angles de départ, table
//             retournée…) ; 150 tirages de chacun sont rejoués : faisables, pas gagnés d'avance, textes complets, et variés.
'use strict';
var L = require('./lumiere.js'), D = require('./defis.js');
var erreurs = 0;
var muet = false;                        // pendant les tirages, seuls les problèmes sont écrits
function note(ok, texte) { if (!ok || !muet) console.log((ok ? '  ✓ ' : '  ✗ ') + texte); if (!ok) erreurs++; }
function graine(g) { var s = g * 7919 + 17; return function () { s = (s * 16807) % 2147483647; return s / 2147483647; }; }
function proche(a, b, e) { return Math.abs(a - b) <= (e || 1e-6); }

['4', '7'].forEach(function (age) {
  var liste = D[age];
  console.log('\n— ' + age + ' ans : ' + liste.length + ' défis —');
  note(liste.length >= 10, 'au moins 10 défis');
  function verifie(d, n, complet, plus) {
    var nom = (n + 1) + '. ' + d.titre + ' (' + d.type + ')' + (plus || '');
    if (!d.titre || !d.dire || !d.bravo) note(false, nom + ' : texte manquant');
    if (d.type === 'banc' && !complet) {
      var s0 = D.regles.banc(d, d.solution), loin = d.miroirs.every(function (m, i) { var e = Math.abs(m.a - d.solution[i]) % 180; return Math.min(e, 180 - e) >= 30; }), presque = false, i, dd;
      for (i = 0; i < d.miroirs.length; i++) for (dd = -8; dd <= 8; dd += 0.5) { var aa = d.miroirs.map(function (m) { return m.a; }); aa[i] += dd; if (D.regles.banc(d, aa).gagne) presque = true; }
      note(!D.regles.banc(d).gagne && !presque && loin && s0.gagne && s0.reflets.length === d.miroirs.length, nom + ' : départ ' + JSON.stringify(d.miroirs.map(function (m) { return m.a; })) + ', solution ' + JSON.stringify(d.solution));
    } else if (d.type === 'prisme' && !complet) {
      note(!D.regles.prisme(d, d.prisme.a).gagne && !D.regles.prisme(d, d.prisme.a - 12).gagne && !D.regles.prisme(d, d.prisme.a + 12).gagne && D.regles.prisme(d, d.solution).gagne && d.etapes[1].choix.indexOf(d.etapes[1].question) >= 0 && d.etapes[1].choix.every(function (c) { return c === d.etapes[1].question || d.aides[c]; }),
        nom + ' : départ ' + d.prisme.a + '°, question ' + d.etapes[1].question);
    } else if (d.type === 'banc') {
      var nb = d.miroirs.length, pas = nb > 2 ? 1 : 0.5, N = Math.round(180 / pas), tot = Math.pow(N, nb), g = 0, moins = 0, k, j, a = [], best = null;
      for (k = 0; k < tot; k++) {
        var r = k; for (j = 0; j < nb; j++) { a[j] = (r % N) * pas; r = Math.floor(r / N); }
        var t = D.regles.banc(d, a);
        if (t.gagne) { g++; if (t.miroirs.length < nb || t.reflets.length !== nb) moins++; if (!best || t.ecart < best.e) best = { e: t.ecart, a: a.slice() }; }
      }
      var sol = D.regles.banc(d, d.solution), solide = true;
      for (k = 0; k < Math.pow(3, nb); k++) { r = k; a = d.solution.map(function (v) { var x = v + (r % 3 - 1) * (nb > 2 ? 0.25 : nb > 1 ? 0.4 : 1); r = Math.floor(r / 3); return x; }); if (!D.regles.banc(d, a).gagne) solide = false; }
      note(!D.regles.banc(d).gagne && sol.gagne && sol.reflets.length === nb && solide && g > 0 && moins === 0,
        nom + ' : ' + nb + ' miroir(s), ' + g + ' réglages gagnants sur ' + tot + ', aucun sans tous les miroirs ; solution ' + JSON.stringify(d.solution) + (solide ? ' robuste' : ' FRAGILE') + ' (meilleure trouvée ' + JSON.stringify(best && best.a) + ')');
      sol.reflets.forEach(function (f) {     // la loi : même angle avec la normale avant et après
        var i = Math.acos(f.ex * f.nx + f.ey * f.ny) / L.RAD, rr = Math.acos(f.sx * f.nx + f.sy * f.ny) / L.RAD;
        if (!proche(i, rr, 1e-9) || !proche(i, f.i, 1e-9)) note(false, nom + ' : angle de réflexion différent de l’angle d’incidence');
      });
    } else if (d.type === 'prisme') {
      var bons = [], x;
      for (x = 60; x < 180; x += 0.25) if (D.regles.prisme(d, x).gagne) bons.push(x);   // le prisme est le même tous les 120°
      var milieu = bons[Math.floor(bons.length / 2)], sp = D.regles.prisme(d, d.solution);
      var sans = L.tracerPrisme({ lampe: d.lampe, prisme: { x: -500, y: -500, c: 10, a: 0 }, ecran: d.ecran }, 550).ecran;
      var ys = sp.rayons.map(function (q) { return q.y; }), ordre = ys.every(function (y, i) { return !i || y > ys[i - 1]; });
      note(!D.regles.prisme(d, d.prisme.a).gagne && sp.gagne && D.regles.prisme(d, d.solution - 2).gagne && D.regles.prisme(d, d.solution + 2).gagne && sans < 0 && ordre,
        nom + ' : ' + bons.length + ' angles gagnants sur 480 (de ' + bons[0] + '° à ' + bons[bons.length - 1] + '°, milieu ' + milieu + '°), solution ' + d.solution + '°, étalement ' + sp.etale.toFixed(1) + ', violet plus dévié que rouge : ' + ordre);
    } else if (d.type === 'piece') {
      var etapes = d.etapes || [{}];
      etapes.forEach(function (e, ne) {
        var plage = d.mesure ? D.PIECE.mesure : D.PIECE[d.bouge], v, ok = 0, pos, depart = { lampe: d.lampe, pose: d.pose };
        for (v = plage[0]; v <= plage[1]; v += d.mesure ? d.cm : 1) {
          pos = { lampe: d.bouge === 'lampe' ? v : d.lampe, pose: d.bouge === 'objet' ? v : d.pose };
          if (D.regles.piece(d, ne, pos).gagne) ok++;
        }
        note(ok > 0 && !D.regles.piece(d, ne, depart).gagne, nom + ' étape ' + (ne + 1) + ' : ' + ok + ' position(s) gagnante(s) sur le rail');
      });
    } else if (d.type === 'matiere') {
      if (d.mode === 'choisir') { var gagnants = d.panneaux.filter(function (m) { return D.regles.matiere(m) === d.but; }); note(gagnants.length === 1 && D.regles.matiere(null) === 'net', nom + ' : un seul panneau convient (' + gagnants.join() + ')'); }
      else note(d.objets.every(function (m) { return { net: 'transparent', diffus: 'translucide', ombre: 'opaque' }[D.regles.matiere(m)] === L.MATIERES[m].genre; }) && ['transparent', 'translucide', 'opaque'].every(function (g) { return d.objets.some(function (m) { return L.MATIERES[m].genre === g; }); }), nom + ' : ' + d.objets.length + ' matières, les trois familles présentes');
    } else if (d.type === 'terre') {
      note(!D.regles.terre('nuit', d.depart || 180).gagne && D.regles.terre('jour', d.depart || 180).gagne && D.regles.terre('jour', 180).gagne && !D.regles.terre('nuit', 180).gagne && D.regles.terre('nuit', 0).gagne && !D.regles.terre('jour', 90).gagne && !D.regles.terre('nuit', 90).gagne, nom + ' : jour face au Soleil, nuit à l’opposé, ni l’un ni l’autre à la limite');
    } else if (d.type === 'soleil') {
      d.etapes.forEach(function (e, ne) {
        if (e.question !== undefined) {
          var om = L.ombreStyle(D.SOLEIL.style, D.LAT, L.soleil(e.question, D.LAT, 0));
          note(e.choix.indexOf(e.question) >= 0 && e.choix.length === 3 && e.choix.every(function (c, i) { return c >= 7 && c <= 17 && e.choix.indexOf(c) === i; }) && e.question !== d.etapes[0].but && proche(om.angle, L.ligneHoraire(e.question, D.LAT), 1e-6), nom + ' étape ' + (ne + 1) + ' : à ' + e.question + ' h l’ombre est sur la ligne ' + e.question);
          return;
        }
        var h, ok = [];
        for (h = D.SOLEIL.heures[0]; h <= D.SOLEIL.heures[1]; h += 0.01) if (D.regles.soleil(d, ne, h).gagne) ok.push(h);
        note(ok.length > 5 && !D.regles.soleil(d, ne, ne ? 12 : d.depart).gagne, nom + ' étape ' + (ne + 1) + ' : gagné de ' + ok[0].toFixed(2) + ' h à ' + ok[ok.length - 1].toFixed(2) + ' h (' + ok.length + ' centièmes d’heure)');
      });
    } else if (d.type === 'lune') {
      var e0 = d.depart;
      d.etapes.forEach(function (e, ne) { note(D.regles.lune(e.but, e.but).gagne && !D.regles.lune(e.but, e0).gagne && L.lune(e.but).nom === L.PHASES[e.but / 45], nom + ' étape ' + (ne + 1) + ' : ' + L.lune(e.but).nom + ', ' + Math.round(L.lune(e.but).fraction * 100) + ' % du disque éclairé'); e0 = e.but; });
    } else if (d.type === 'theatre') {
      note(d.choix.indexOf(d.objet) >= 0 && d.choix.every(function (c) { return D.FORMES[c]; }), nom + ' : ' + d.objet + ' parmi ' + d.choix.join(', '));
    } else note(false, nom + ' : type inconnu');
  }
  liste.forEach(function (modele, n) {
    muet = false;
    verifie(modele, n, true);              // le modèle lui-même, avec la recherche de toutes les solutions
    var vus = {}, k, retourne = null, t, restes = 0;
    muet = true;
    for (k = 0; k < 150; k++) {
      t = D.tirer(modele, graine(k + 1 + n * 1000));
      if (/\{\w+\}/.test([t.titre, t.dire, t.bravo].concat(Object.keys(t.aides || {}).map(function (c) { return t.aides[c]; }), (t.etapes || []).map(function (e) { return (e.dire || '') + (e.bravo || ''); })).join(' '))) restes++;
      verifie(t, n, false, ' tirage ' + k);
      if (t.type === 'banc' && !retourne && t.lampe.x !== modele.lampe.x) retourne = t;
      vus[JSON.stringify([t.objet, t.choix, t.etoile, t.miroirs && t.miroirs.map(function (m) { return m.a; }), t.lampe && t.lampe.x, t.panneaux, t.type === 'matiere' && t.objets, t.depart, t.prisme && t.prisme.a, (t.etapes || []).map(function (e) { return [e.but, e.fois, e.question, e.choix]; })])] = 1;
    }
    muet = false;
    if (retourne) verifie(retourne, n, true, ', table retournée');
    note(restes === 0 && Object.keys(vus).length >= 3, (n + 1) + '. ' + modele.titre + ' : 150 tirages rejoués, ' + Object.keys(vus).length + ' parties différentes' + (restes ? ', ' + restes + ' texte(s) incomplet(s)' : ''));
    if (modele.type === 'theatre' || (modele.type === 'matiere' && modele.mode === 'choisir')) {   // la bonne réponse n'est pas toujours à la même place
      var places = [0, 0, 0];
      for (k = 0; k < 150; k++) { t = D.tirer(modele, graine(k + 7 + n * 1000)); if (t.type === 'theatre') places[t.choix.indexOf(t.objet)]++; else places[t.panneaux.map(function (m) { return D.regles.matiere(m) === t.but; }).indexOf(true)]++; }
      note(Math.min.apply(null, places) >= 25, (n + 1) + '. ' + modele.titre + ' : place de la bonne réponse sur 150 tirages : ' + places.join(' / '));
    }
  });
});

console.log('\n— textes et aides —');
Object.keys(D.FORMES).forEach(function (k) {   // l'indice d'une ombre explique sans dire le nom
  var f = D.FORMES[k], mot = f.nom.replace(/^l[ea] |^l’/, ''); if (f.indice) note(f.indice.indexOf(mot) < 0, 'indice ' + mot + ' : ' + f.indice);
});
['4', '7'].forEach(function (age) {
  D[age].forEach(function (d) {
    if (d.type === 'matiere' && d.mode === 'choisir') d.panneaux.forEach(function (m) {
      var bon = d.panneaux.filter(function (x) { return D.regles.matiere(x) === d.but; })[0];
      if (m !== bon) note(!!d.aides[m] && d.aides[m].indexOf(L.MATIERES[bon].nom.replace(/^l[ea] /, '')) < 0, d.titre + ' : l’aide pour ' + m + ' explique sans nommer la réponse');
    });
  });
  var tout = JSON.stringify(D[age]);
  note(/jamais le Soleil/.test(tout) && /jamais (la lumière dans )?les yeux/.test(tout), age + ' ans : on dit de ne jamais regarder le Soleil ni viser les yeux');
  note(!/[a-zà-ÿ]'[a-zà-ÿ]/i.test(D[age].map(function (d) { return d.dire + d.bravo; }).join(' ')), age + ' ans : apostrophes courbes');
});

console.log('\n— physique —');
// ombre : sur le mur, agrandissement = distance lampe-mur / distance lampe-objet
var o = L.ombre({ p: 90, z: 0, y: 30 }, 45, [[[-10, 20], [10, 20], [10, 40], [-10, 40]]]), b = L.etendue(o.mur);
note(proche(o.k, 2) && proche(b.z1 - b.z0, 40) && proche(b.y1 - b.y0, 40), 'ombre : objet à mi-chemin, ombre 2 fois plus grande');
// un objet posé au sol sous la lampe : le bas de l'ombre court sur le sol jusqu'au pied du mur
o = L.ombre({ p: 300, z: 0, y: 50 }, 100, [[[-10, 0], [10, 0], [10, 100], [-10, 100]]]);
var solP = [].concat.apply([], o.sol).map(function (q) { return q[1]; });
note(o.sol.length === 1 && proche(Math.min.apply(null, solP), 0, 1e-6) && proche(Math.max.apply(null, solP), 100, 1e-6) && proche(L.etendue(o.mur).y0, 0, 1e-6), 'ombre : elle part du pied de l’objet, court sur le sol et monte sur le mur');
// Soleil : midi solaire, lever à l'est, coucher à l'ouest
var midi = L.soleil(12, 47, 0);
note(proche(midi.hauteur, 43, 1e-9) && proche(midi.E, 0) && midi.N < 0, 'Soleil : à midi solaire il est plein sud, à 43° de hauteur (latitude 47°, équinoxe)');
note(L.soleil(8, 47, 0).E > 0 && L.soleil(16, 47, 0).E < 0, 'Soleil : à l’est le matin, à l’ouest l’après-midi');
var plusCourte = true, hh; for (hh = 6.7; hh <= 17.3; hh += 0.05) if (L.ombreBaton(1, L.soleil(hh, 47, 0)).longueur < L.ombreBaton(1, midi).longueur - 1e-9) plusCourte = false;
note(plusCourte && L.ombreBaton(1, midi).N > 0, 'bâton : ombre la plus courte à midi solaire, vers le nord');
// cadran : l'ombre du style tombe sur la ligne horaire, été comme hiver
var juste = true; [-23.44, 0, 23.44].forEach(function (dec) { for (hh = 7; hh <= 17; hh++) { var s = L.soleil(hh, 47, dec); if (s.U > 0.05 && !proche(L.ombreStyle(1, 47, s).angle, L.ligneHoraire(hh, 47), 1e-6)) juste = false; } });
note(juste, 'cadran : l’ombre du style polaire suit les lignes horaires aux solstices comme aux équinoxes');
// prisme : indice plus grand pour le violet, loi de Snell vérifiée sur la première face
note(L.indice(410) > L.indice(680) && proche(L.indice(588), 1.7286, 5e-4), 'prisme : indice ' + L.indice(680).toFixed(4) + ' (rouge) à ' + L.indice(410).toFixed(4) + ' (violet)');
var pr = { lampe: { x: 0, y: 300, a: 0 }, prisme: { x: 500, y: 300, c: 200, a: 20 }, ecran: null }, tr = L.tracerPrisme(pr, 550), v = L.sommets(pr.prisme), snell = false;
(function () {
  var p1 = tr.points[1], p2 = tr.points[2], k, e, n, i1, i2;
  for (k = 0; k < 3; k++) { e = [v[(k + 1) % 3][0] - v[k][0], v[(k + 1) % 3][1] - v[k][1]]; if (Math.abs((p1.x - v[k][0]) * e[1] - (p1.y - v[k][1]) * e[0]) < 1e-6) break; }
  n = Math.hypot(e[0], e[1]); i1 = Math.asin(Math.abs(1 * e[0] + 0 * e[1]) / n);
  var d2 = [p2.x - p1.x, p2.y - p1.y], l2 = Math.hypot(d2[0], d2[1]); i2 = Math.asin(Math.abs(d2[0] * e[0] + d2[1] * e[1]) / (n * l2));
  snell = proche(Math.sin(i1), L.indice(550) * Math.sin(i2), 1e-9);
})();
note(snell, 'prisme : sin(i1) = n × sin(i2) à l’entrée dans le verre');
// Lune : fractions éclairées
note(proche(L.lune(0).fraction, 0) && proche(L.lune(90).fraction, 0.5) && proche(L.lune(180).fraction, 1) && L.lune(90).croissante && !L.lune(270).croissante, 'Lune : 0 % à la nouvelle Lune, 50 % aux quartiers, 100 % à la pleine Lune');

console.log(erreurs ? '\n' + erreurs + ' problème(s).' : '\nTout est bon.');
process.exit(erreurs ? 1 : 0);
