#!/usr/bin/env node
// node verifier.js : relit toutes les données du carnaval des rythmes, sans navigateur.
// Chaque mesure a le bon nombre de temps, chaque défi a une solution (et le juge la reconnaît), les frappes
// trop en avance ou trop en retard sont refusées, les réserves sont cohérentes, les dessins existent,
// et les fichiers ne vont rien chercher dehors. Code de sortie 1 au moindre défaut.
'use strict';
var fs = require('fs'), path = require('path');
var R = require('./grands.js');
var defauts = [], comptes = { defis: 0, mesures: 0, graines: 300 };
function faux(ou, quoi) { defauts.push(ou + ' : ' + quoi); }
function ok(cond, ou, quoi) { if (!cond) faux(ou, quoi); return !!cond; }
function demi(x) { return Math.abs(x * 2 - Math.round(x * 2)) < 1e-9; }

/* les figures */
ok(R.IDS.join() === 'n,c,b,s', 'figures', 'quatre figures attendues : noire, deux croches, blanche, soupir');
R.IDS.forEach(function (id) {
  var f = R.FIG[id];
  ok(f && f.id === id && f.nom && f.court && f.dit, 'figure ' + id, 'nom, nom court et syllabe');
  ok(f.temps === (id === 'b' ? 2 : 1), 'figure ' + id, 'durée fausse');
  ok(f.coups.length === f.tenue.length, 'figure ' + id, 'un coup, une tenue');
  f.coups.forEach(function (c, i) { ok(c >= 0 && c < f.temps && demi(c), 'figure ' + id, 'coup hors de la figure'); ok(Math.abs(c + f.tenue[i] - (i + 1 < f.coups.length ? f.coups[i + 1] : f.temps)) < 1e-9, 'figure ' + id, 'les tenues doivent remplir la figure'); });
});
// la série difficile : on refait le compte en douzièmes de temps (une croche : 6, un tiers de temps : 4), sans se servir du jeu
var DOUZE = { d: [6], t: [0, 4, 8], p: [0, 18], x: [0, 4, 8], y: [0, 8], z: [0], w: [0] };
R.IDS9.forEach(function (id) { var f = R.FIG[id]; ok(f.coups.map(function (c) { return Math.round(c * 12); }).join() === DOUZE[id].join() && f.temps === ('pw'.indexOf(id) >= 0 ? 2 : 1), 'figure ' + id, 'coups ou durée faux'); f.coups.forEach(function (c, i) { ok(Math.abs(c + f.tenue[i] - (i + 1 < f.coups.length ? f.coups[i + 1] : f.temps)) < 1e-9, 'figure ' + id, 'les tenues doivent remplir la figure'); }); });
ok(R.RESERVE9.boucle[0].cases.join() === '0,3,6' && R.RESERVE9.boucle[3].cases.every(function (c) { return R.RESERVE9.boucle[0].cases.indexOf(c) < 0; }) && R.RESERVE9.boucle[3].cases.length === 5, 'boucle 3-3-2', 'les maracas remplissent exactement les trous du tambour');
ok(R.FIG.s.coups.length === 0, 'soupir', 'un soupir ne sonne pas');

function mesureJuste(m, temps, ou) {
  comptes.mesures++;
  if (!ok(Array.isArray(m) && m.length > 0, ou, 'mesure vide')) return;
  m.forEach(function (f) { ok(!!R.FIG[f], ou, 'figure inconnue « ' + f + ' »'); });
  ok(R.duree(m) === temps, ou, 'la mesure [' + m + '] dure ' + R.duree(m) + ' temps au lieu de ' + temps);
  var c = R.coups(m); c.forEach(function (x, i) { ok(x.t >= 0 && x.t < temps && (!i || x.t > c[i - 1].t), ou, 'coups en désordre'); });
}

/* les réserves, entrée par entrée */
var P = R.RESERVE;
P.lire.forEach(function (lot, i) { lot.forEach(function (m) { mesureJuste(m, 4, 'réserve lire ' + i); ok(R.coups(m).length >= 1, 'réserve lire ' + i, 'une mesure à frapper doit avoir au moins un coup'); }); ok(lot.length >= 2, 'réserve lire ' + i, 'au moins deux mesures par niveau'); });
[2, 3, 4].forEach(function (n) { P.mesuresLire[n].forEach(function (m) { mesureJuste(m, n, 'réserve mesures à ' + n + ' temps'); }); });
P.completer.forEach(function (lot, i) {
  lot.forEach(function (c) {
    var ou = 'réserve compléter ' + i + ' ' + JSON.stringify(c);
    ok([2, 3, 4].indexOf(c.temps) >= 0, ou, 'mesure à 2, 3 ou 4 temps');
    ok(R.duree(c.avant) + c.trou + R.duree(c.apres) === c.temps, ou, 'avant + trou + après doit faire ' + c.temps + ' temps');
    ok(c.trou >= 1, ou, 'il faut un trou');
    var s = R.solutions(c.trou, c.cartes);
    ok(s.length >= 1, ou, 'aucune solution');
    s.forEach(function (x) { ok(R.duree(x) === c.trou && (!c.cartes || x.length === c.cartes), ou, 'solution fausse [' + x + ']'); mesureJuste(c.avant.concat(x, c.apres), c.temps, ou); });
    if (c.cartes) ok(R.solutions(c.trou, 0).length > s.length, ou, 'la contrainte du nombre de cartes ne sert à rien');
  });
});
P.deuxmains.forEach(function (lot, i) {
  lot.forEach(function (m) {
    var ou = 'réserve deux mains ' + i, tous = m.g.concat(m.d);
    ok(m.g.length && m.d.length, ou, 'chaque main doit jouer');
    tous.forEach(function (t) { ok(t >= 0 && t < 4 && demi(t), ou, 'coup hors de la mesure : ' + t); });
    ok(tous.filter(function (t, k) { return tous.indexOf(t) !== k; }).length === 0, ou, 'deux coups en même temps (impossible à la souris)');
  });
});
P.echo.forEach(function (lot, i) { lot.forEach(function (c) { ok(c[0] === 0 && c.length >= 2 && c.length <= 5 && c.every(function (t, k) { return demi(t) && (!k || t > c[k - 1]); }), 'réserve écho ' + i, 'rythme mal formé [' + c + ']'); }); });
P.longcourt.forEach(function (lot, i) { var cartes = lot.map(function (s) { return s.join(''); }); ok(cartes.every(function (c, k) { return /^[LC]+$/.test(c) && cartes.indexOf(c) === k && c.length === cartes[0].length; }), 'réserve long/court ' + i, 'cartes en double ou de longueurs différentes'); });
P.qui.forEach(function (lot, i) { ok(lot.length >= 2 && lot.every(function (x, k) { return R.INSTR[x] && lot.indexOf(x) === k; }), 'réserve qui ' + i, 'instruments inconnus ou en double'); });
ok(R.RANGS.length === 4 && R.RANGS.every(function (r) { return R.INSTR[r]; }) && R.PAS === 8, 'grille', 'quatre instruments, huit cases');

/* les chars */
ok(R.ACT[4].length === 7 && R.ACT[7].length === 8, 'chars', '7 chars à 4 ans, 8 à 7 ans');
ok(R.ACT[9].length === 9, 'chars', '9 chars dans la série la plus difficile');
var ids = R.ACT[4].concat(R.ACT[7], R.ACT[9]).map(function (a) { return a.id; });
ok(ids.every(function (x, i) { return ids.indexOf(x) === i; }), 'chars', 'identifiants en double');
ok(R.defis(4, 'boucle', 1).length === 0 && R.defis(7, 'rien', 1).length === 0, 'chars', 'un char inconnu ou du mauvais âge ne donne aucun défi');

/* chaque défi de chaque tirage */
var TYPES = ['pulsation', 'echo', 'choix', 'frappe', 'ecrire', 'grille'], vus = {};
function parfait(att, dec) { return att.map(function (a, i) { return { t: a.t + (typeof dec === 'function' ? dec(a, i) : dec || 0), main: a.main }; }); }
function verifierDefi(d, ou, age) {
  comptes.defis++; vus[d.t + (d.genre ? ':' + d.genre : '')] = 1;
  ok(TYPES.indexOf(d.t) >= 0, ou, 'sorte de défi inconnue ' + d.t);
  ok(typeof d.texte === 'string' && d.texte.length > 5 && d.texte.length <= 120 && !/undefined|NaN|null/.test(d.texte), ou, 'consigne absente, trop longue ou abîmée : ' + d.texte);
  ok(typeof d.voix === 'string' && d.voix.length > 5 && !/undefined|NaN|null|[<>]/.test(d.voix), ou, 'voix absente ou abîmée : ' + d.voix);
  var i, j, g;
  if (d.t === 'pulsation') {
    ok(d.bpm >= 56 && d.bpm <= 126, ou, 'tempo déraisonnable ' + d.bpm);
    ok(d.but >= 4 && d.but <= 12 && d.tol > 0.15 && d.tol < 0.5, ou, 'but ou tolérance');
    if (d.cache) ok(d.cache[0] >= 2 && d.cache[1] >= 1 && d.cache[1] <= d.cache[0], ou, 'la musique doit s’entendre au moins autant qu’elle se cache');
    for (i = 0, j = 0; i < d.but; i++) if (R.jugerPulsation(i + (i % 2 ? 0.1 : -0.1), d.tol).ok) j++;      // la solution : une frappe par temps, à 0,1 temps près
    ok(j === d.but, ou, 'des frappes à 0,1 temps près doivent toutes compter');
    ok(!R.jugerPulsation(3.45, d.tol).ok && !R.jugerPulsation(3.55, d.tol).ok, ou, 'une frappe à contretemps doit être refusée');
    ok(R.jugerPulsation(2.45, d.tol).ecart > 0 && R.jugerPulsation(2.55, d.tol).ecart < 0, ou, 'trop tard / trop tôt inversés');
    ok(age === 4 ? d.tol >= 0.3 : d.tol <= 0.3, ou, 'tolérance mal réglée pour ' + age + ' ans');
  } else if (d.t === 'echo') {
    var per = 60 / d.bpm, pile = d.coups.map(function (c) { return 10 + c * per; });
    ok(R.jugerEcho(d.coups, pile, true).ok, ou, 'l’écho parfait doit être accepté');
    ok(R.jugerEcho(d.coups, d.coups.map(function (c) { return 3 + c * per * 1.3 + (c ? 0.03 : 0); }), true).ok, ou, 'l’écho plus lent doit être accepté');
    ok(!R.jugerEcho(d.coups, pile.slice(1), true).ok && !R.jugerEcho(d.coups, pile.slice(1), false).ok, ou, 'un coup en moins doit être refusé');
    ok(!R.jugerEcho(d.coups, pile.concat(99), false).ok, ou, 'un coup en trop doit être refusé');
    var regulier = d.coups.map(function (c, k) { return k; }), inegal = d.coups.some(function (c, k) { return k > 1 && Math.abs((c - d.coups[k - 1]) - (d.coups[1] - d.coups[0])) > 1e-9; });
    if (inegal) ok(!R.jugerEcho(d.coups, regulier, true).ok, ou, 'des coups tout réguliers ne sont pas ce rythme [' + d.coups + ']');
    ok(R.jugerEcho(d.coups, regulier, false).ok, ou, 'après un échec, le bon nombre de coups suffit');
  } else if (d.t === 'choix') {
    ok(d.choix.length >= 2 && d.choix.length <= 4 && d.choix.every(function (c, k) { return d.choix.indexOf(c) === k; }), ou, 'réponses en double ou en mauvais nombre');
    ok(d.choix.indexOf(d.rep) >= 0, ou, 'la bonne réponse « ' + d.rep + ' » n’est pas proposée');
    g = d.genre;
    if (g === 'fortdoux' || g === 'vitelent') ok(!!R.INSTR[d.instr], ou, 'instrument inconnu');
    if (g === 'vitelent') ok(d.rep === 'vite' ? d.bpm >= 140 : d.bpm <= 76, ou, 'tempo qui ne correspond pas à la réponse');
    if (g === 'qui') ok(!!R.INSTR[d.rep], ou, 'instrument inconnu');
    if (g === 'longcourt') ok(d.sons.join('') === d.rep, ou, 'la carte ne montre pas ce qui est joué');
    if (/^fig-/.test(g)) ok(!!R.FIG[d.figure], ou, 'figure inconnue');
    if (g === 'fig-temps') ok(d.rep === String(R.FIG[d.figure].temps), ou, 'durée fausse');
    if (g === 'fig-nom' || g === 'fig-trouver' || g === 'fig-entendre' || g === 'fig-ecrire') ok(d.rep === d.figure && d.choix.length === 4, ou, 'la réponse doit être la figure montrée');
    if (g === 'mes-entendre') ok(d.rep === String(d.temps) && [2, 3, 4, 5].indexOf(d.temps) >= 0 && d.choix.indexOf(String(d.temps)) >= 0, ou, 'nombre de temps');
    if (g === 'bal-entendre') ok((d.rep === '2' || d.rep === '3') && d.choix.length === 2, ou, 'en 2 ou en 3');
    if (g === 'chiffre-lire') { var trois = d.mesure.some(function (f) { return 'xyzw'.indexOf(f) >= 0; }); mesureJuste(d.mesure, trois ? 2 : +d.rep.charAt(0), ou); ok(trois === (d.rep === '6/8') && (!trois || d.mesure.every(function (f) { return 'xyzw'.indexOf(f) >= 0; })), ou, 'le chiffrage ' + d.rep + ' ne va pas avec [' + d.mesure + ']'); }
    if (g === 'mes-lire') { mesureJuste(d.mesure, d.temps, ou); ok(d.rep === String(d.temps), ou, 'la réponse n’est pas la durée de la mesure'); }
  } else if (d.t === 'frappe') {
    if (d.mains) ok(!d.mesure, ou, 'une mesure ou deux mains, pas les deux'); else { mesureJuste(d.mesure, d.temps, ou); ok(!!d.huit === d.mesure.every(function (f) { return 'xyzw'.indexOf(f) >= 0; }) && (!d.huit || d.temps === 2), ou, 'croches par trois : seulement à 6/8'); ok(d.compte ? d.compte === d.temps : d.temps === 4 || d.huit, ou, 'le décompte suit la mesure'); }
    var att = R.attendus(d);
    ok(att.length >= 2 && att.length <= 8, ou, 'entre 2 et 8 coups');
    ok(d.tol >= 0.2 && d.tol < 0.3, ou, 'tolérance : indulgente, mais moins qu’une demi-croche');
    ok(R.jugerFrappes(att, parfait(att), d.tol).ok, ou, 'la mesure jouée pile doit être acceptée');
    ok(R.jugerFrappes(att, parfait(att, 0.13), d.tol).ok && R.jugerFrappes(att, parfait(att, -0.13), d.tol).ok, ou, 'tout un peu en retard ou en avance doit être accepté');
    ok(R.jugerFrappes(att, parfait(att, function (a, k) { return k % 2 ? 0.1 : -0.08; }), d.tol).ok, ou, 'de petites irrégularités doivent être acceptées');
    ok(R.jugerFrappes(att, parfait(att, 0.4), d.tol).ok === false, ou, 'tout très en retard doit être refusé');
    for (i = 0; i < att.length; i++) {
      (function (i) {
        ok(!R.jugerFrappes(att, parfait(att, function (a, k) { return k === i ? 0.48 : 0; }), d.tol).ok, ou, 'le coup ' + (i + 1) + ' très en retard doit être refusé');
        ok(!R.jugerFrappes(att, parfait(att, function (a, k) { return k === i ? -0.48 : 0; }), d.tol).ok, ou, 'le coup ' + (i + 1) + ' très en avance doit être refusé');
        ok(!R.jugerFrappes(att, parfait(att).filter(function (f, k) { return k !== i; }), d.tol).ok, ou, 'le coup ' + (i + 1) + ' oublié doit être refusé');
      })(i);
    }
    ok(!R.jugerFrappes(att, parfait(att).concat({ t: att[att.length - 1].t + 0.5, main: 'd' }), d.tol).ok, ou, 'un coup de trop doit être refusé');
    ok(!R.jugerFrappes(att, [], d.tol).ok, ou, 'ne rien jouer doit être refusé');
    if (d.mains) ok(!R.jugerFrappes(att, att.map(function (a) { return { t: a.t, main: a.main === 'g' ? 'd' : 'g' }; }), d.tol).ok, ou, 'les mains inversées doivent être refusées');
  } else if (d.t === 'ecrire') {
    ok(R.duree(d.avant) + d.trou + R.duree(d.apres) === d.temps, ou, 'avant + trou + après doit remplir la mesure');
    if (d.genre === 'dictee') { mesureJuste(d.mesure, d.temps, ou); ok(d.trou === d.temps && R.solutions(d.trou, 0, d.ids).some(function (s) { return s.join() === d.mesure.join(); }), ou, 'la dictée doit pouvoir s’écrire avec les cartes'); }
    else { R.solutions(d.trou, d.cartes, d.ids).forEach(function (s) { mesureJuste(d.avant.concat(s, d.apres), d.temps, ou); }); ok(R.solutions(d.trou, d.cartes, d.ids).length >= 1 && (!d.cartes || R.solutions(d.trou, 0, d.ids).length > R.solutions(d.trou, d.cartes, d.ids).length), ou, 'aucune façon de compléter'); ok(d.texte.indexOf(d.temps + ' temps') >= 0, ou, 'la consigne doit dire le nombre de temps'); ok(!d.cartes || /carte/.test(d.texte), ou, 'la consigne doit dire le nombre de cartes'); }
  } else if (d.t === 'grille') {
    var vide = R.grilleVide(), sol = R.grilleVide();
    ok(!R.jugerGrille(d, vide).ok, ou, 'une grille vide ne doit pas réussir');
    if (d.regle === 'libre') { ok(!!d.solution, ou, 'il faut un exemple'); Object.keys(d.solution || {}).forEach(function (r) { ok(R.RANGS.indexOf(r) >= 0, ou, 'ligne inconnue'); d.solution[r].forEach(function (c) { sol[r][c] = 1; }); }); sol.tambour[7] = 0; }
    else { ok(R.RANGS.indexOf(d.rang) >= 0 && d.cases.length >= 1 && d.cases.every(function (c) { return c >= 0 && c < R.PAS && c === Math.round(c); }), ou, 'ligne ou cases'); d.cases.forEach(function (c) { sol[d.rang][c] = 1; }); }
    ok(R.jugerGrille(d, sol).ok, ou, 'la solution doit être acceptée');
    if (d.regle !== 'libre') { sol[d.rang][d.cases[0]] = 0; ok(!R.jugerGrille(d, sol).ok, ou, 'une case oubliée doit être refusée'); sol[d.rang][d.cases[0]] = 1; var libre = [0, 1, 2, 3, 4, 5, 6, 7].filter(function (c) { return d.cases.indexOf(c) < 0; })[0]; if (libre != null) { sol[d.rang][libre] = 1; ok(!R.jugerGrille(d, sol).ok, ou, 'une case de trop doit être refusée'); } }
    ok(d.aide && d.aide.length <= 120, ou, 'un coup de pouce');
  }
}
[4, 7, 9].forEach(function (age) {
  R.ACT[age].forEach(function (a) {
    for (var g = 0; g < comptes.graines; g++) {
      var liste = R.defis(age, a.id, g), ou = age + ' ans, ' + a.id + ', graine ' + g;
      ok(liste.length >= 4 && liste.length <= 7, ou, 'entre 4 et 7 défis (ici ' + liste.length + ')');
      ok(JSON.stringify(liste) === JSON.stringify(R.defis(age, a.id, g)), ou, 'la même graine doit donner les mêmes défis');
      liste.forEach(function (d, k) { verifierDefi(d, ou + ', défi ' + (k + 1), age); });
      if (a.id === 'mesures') ok(liste.filter(function (d) { return d.genre === 'mes-entendre'; }).map(function (d) { return d.rep; }).sort().join() === '2,3,4', ou, 'les trois mesures doivent être entendues');
      if (a.id === 'fortdoux' || a.id === 'vitelent') ok(liste.map(function (d) { return d.rep; }).filter(function (x, i, t) { return t.indexOf(x) === i; }).length === 2, ou, 'les deux réponses doivent tomber');
      if (age === 4) liste.forEach(function (d) { ok(d.voix.length >= 12, ou, 'à 4 ans, tout se dit à voix haute'); });
    }
  });
});
['pulsation', 'echo', 'frappe', 'grille', 'ecrire:dictee', 'ecrire:completer', 'choix:fortdoux', 'choix:vitelent', 'choix:qui', 'choix:longcourt', 'choix:fig-nom', 'choix:fig-temps', 'choix:fig-trouver', 'choix:fig-entendre', 'choix:fig-ecrire', 'choix:mes-entendre', 'choix:mes-lire', 'choix:bal-entendre', 'choix:chiffre-lire']
  .forEach(function (t) { ok(vus[t], 'défis', 'aucun défi de la sorte ' + t); });

/* les explications : une pour chaque mauvaise réponse possible, qui ne dit pas seulement « écoute encore » */
[4, 7, 9].forEach(function (age) { R.ACT[age].forEach(function (a) { for (var g = 0; g < 60; g++) R.defis(age, a.id, g).forEach(function (d) {
  if (d.t !== 'choix') return;
  d.choix.forEach(function (c) { if (c === d.rep) return; var e = R.expliquer(d, c); ok(e && e.length >= 40 && e.length <= 150 && !/undefined/.test(e), a.id + ' (' + d.genre + ')', 'explication absente, trop courte ou trop longue après « ' + c + ' » : ' + e); });
  ok(!/dure les|durent l[ae] /.test(d.texte + d.voix), a.id, 'accord du verbe : ' + d.texte);
}); }); });
/* le retard d'un écran tactile et d'un haut-parleur (jusqu'à 0,15 s) est accepté à toutes les vitesses ; taper entre les temps ne l'est pas */
[4, 7, 9].forEach(function (age) { R.ACT[age].forEach(function (a) { R.defis(age, a.id, 1).forEach(function (d) {
  if (d.t !== 'pulsation') return;
  var tol = R.tolerance(d), s = d.bpm / 60;
  ok(R.jugerPulsation(3 + 0.149 * s, tol).ok && R.jugerPulsation(3 - 0.149 * s, tol).ok, a.id + ' à ' + d.bpm, '0,15 s d’écart doit passer');
  ok(!R.jugerPulsation(3.5, tol).ok && tol < 0.4, a.id + ' à ' + d.bpm, 'une frappe entre deux temps doit être refusée');
}); }); });
ok(R.decalage([0.1, 0.1]) === 0 && R.decalage([0.1, 0.1, 0.1]) === 0.1 && R.decalage([0.4, 0.4, 0.4]) === 0.12 && R.decalage([-0.4, -0.4, -0.4]) === -0.12, 'décalage', 'un retard régulier est pardonné, jusqu’à 0,12 temps');

/* les dessins : un par char, par figure, par instrument ; des balises bien fermées */
global.window = {}; require('./dessins.js'); var D = global.window.Dessins;
function equilibre(s, ou) {
  var pile = [], m, re = /<(\/?)([a-zA-Z]+)([^<>]*?)(\/?)>/g;
  while ((m = re.exec(s))) { if (m[4]) continue; if (m[1]) { if (pile.pop() !== m[2]) return faux(ou, 'balise mal fermée </' + m[2] + '>'); } else pile.push(m[2]); }
  ok(pile.length === 0, ou, 'balises restées ouvertes : ' + pile); ok(!/undefined|NaN/.test(s), ou, 'dessin abîmé');
}
ids.forEach(function (id) { var v = D.vignette(id); ok(v.length > 150, 'dessin du char ' + id, 'absent'); equilibre(v, 'dessin du char ' + id); });
R.IDS.concat(R.IDS9).forEach(function (id) { equilibre(D.figure(id), 'figure ' + id); });
R.RANGS.concat('trompette').forEach(function (id) { ok(!!D.instr[id], 'instrument ' + id, 'dessin absent'); equilibre(D.instrument(id), 'instrument ' + id); });
['ours', 'lapin', 'grenouille', 'chat', 'souris'].forEach(function (b) { equilibre(D.bete(b), 'bête ' + b); equilibre(D.char(b), 'char ' + b); });
[D.perroquet(true), D.perroquet(false), D.tete(), D.tortue(), D.metronome(), D.drapeau(), D.motif('LCL')].forEach(function (s, i) { equilibre(s, 'dessin ' + i); });

/* les fichiers : tout est là, rien ne vient d'ailleurs, pas d'emoji */
var ici = __dirname, html = fs.readFileSync(path.join(ici, 'index.html'), 'utf8');
(html.match(/(?:src|href)="([^"#]+)"/g) || []).forEach(function (x) {
  var u = x.replace(/^[a-z]+="|"$/g, '');
  if (/^https:\/\/fonts\.(googleapis|gstatic)\.com/.test(u)) return;
  ok(!/^https?:/.test(u), 'index.html', 'ressource externe : ' + u);
  if (!/^https?:/.test(u) && u !== '../jeux/') ok(fs.existsSync(path.join(ici, u.split('?')[0])), 'index.html', 'fichier absent : ' + u);
});
ok(/href="\.\.\/jeux\/"/.test(html) && /lang="fr"/.test(html) && /cahier\/cahier\.css/.test(html), 'index.html', 'lien retour, langue et police');
['index.html', 'style.css', 'donnees.js', 'grands.js', 'dessins.js', 'jeu.js'].forEach(function (f) {
  var s = fs.readFileSync(path.join(ici, f), 'utf8');
  ok(!/[\u{1F000}-\u{1FAFF}\u{2600}-\u{2604}\u{2606}-\u{27BF}\u{FE0F}]/u.test(s), f, 'un emoji s’est glissé');
  ok(!/<img|url\(\s*["']?https?:|\.(png|gif|webp|mp3|ogg|wav)\b/i.test(s), f, 'image ou son à télécharger');
});
ok(fs.existsSync(path.join(ici, 'apercu.jpg')), 'apercu.jpg', 'absent');

if (defauts.length) { defauts.slice(0, 60).forEach(function (d) { console.log('DÉFAUT ' + d); }); console.log(defauts.length + ' défaut(s).'); process.exit(1); }
console.log('Tout est bon : ' + comptes.defis + ' défis vérifiés (' + comptes.graines + ' tirages par char), ' + comptes.mesures + ' mesures comptées, ' + ids.length + ' chars.');
