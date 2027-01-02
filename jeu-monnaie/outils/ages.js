// Les âges d'essai (3, 5, 6, 7, 8, 9, 12) pour outils-jeux/ages.js : la marche proposée, celles d'à côté, puis toutes ses étapes (à ★, quatre), avec une erreur par étape.
'use strict';
async function ex(J) { return J.eval(function () { return { ex: JeuMonnaie.exercice(), e: JeuMonnaie.etat() }; }); }
async function taper(J, x, v) {
  var t = x.unite === 'v' ? Math.floor(v / 100) + (v % 100 ? ',' + ('0' + v % 100).slice(-2) : '') : String(v);
  for (var c of t) await J.page.locator('.clavier [data-n="' + c + '"]').tap(); await J.controle(x.t + (x.genre || '') + x.etape + ' tape'); await J.page.locator('.clavier [data-n="ok"]').tap();
}
async function repondre(J, x, juste) {
  var s = x.solution, i, v, k;
  if (x.mode === 'bande') await J.page.locator('.num[data-n="' + (juste ? s : s % x.bande + 1) + '"]').tap();
  else if (x.mode === 'choix') await J.page.locator('.carte[data-i="' + (juste ? s : s ? 0 : 1) + '"]').tap();
  else if (x.mode === 'clavier') await taper(J, x, juste ? s : s + 1);
  else if (x.mode === 'tri') for (i = 0; i < s.length; i++) { await J.page.locator('.boite[data-i="' + (juste ? s[i] : 1 - s[i]) + '"]').tap(); await J.pause(300); if (!juste) break; }
  else if (x.t === 'facons') {
    var plein = await J.page.locator('.plateau[data-z="0"] .pris-b').count();
    for (var z = 0; z < (juste ? 2 : 1); z++) { if (z) await J.page.locator('.plateau[data-z="1"] .lab').tap(); if (!z && plein) continue; for (v in s[z]) for (k = 0; k < s[z][v]; k++) { await J.page.locator('.bourse .tas[data-v="' + v + '"]:not(.pris)').first().tap(); await J.pause(120); } }
    await J.pause(200); await J.page.locator('#valider').tap();
  }
  else { if (juste) for (v in s[0]) for (k = 0; k < s[0][v]; k++) { await J.page.locator('.bourse .tas[data-v="' + v + '"]:not(.pris)').first().tap(); await J.pause(120); } await J.pause(200); await J.page.locator('#valider').tap(); }
}
async function etape(J, faute) {
  var nb = (await ex(J)).e.nb, i, o, cles = {};
  for (i = 0; i < nb; i++) {
    await J.attendre(function (i) { var e = JeuMonnaie.etat(); return !document.querySelector('#bravo').hidden || e.ecran === 'jeu' && !e.occupe && e.etoiles === i; }, i, 'exercice ' + (i + 1), 20000); await J.pause(500);
    o = await ex(J); await J.controle(o.e.etape + 1 + ' ' + o.ex.t + (o.ex.genre || '') + i);
    if (faute && i === 2) {
      await repondre(J, o.ex, false); await J.attendre(function () { return !document.querySelector('#aide').hidden; }, null, 'une aide'); await J.pause(500); await J.controle(o.e.etape + 1 + ' ' + o.ex.t + (o.ex.genre || '') + i + ' aide');
      await J.clic('#compris'); await J.pause(500); o = await ex(J); if (o.e.dette) { await repondre(J, o.ex, true); await J.attendre(function () { return !JeuMonnaie.etat().dette && !JeuMonnaie.etat().occupe; }, null, 'la dette payée', 20000); await J.pause(400); o = await ex(J); }
    }
    await repondre(J, o.ex, true);
  }
  await J.attendre(function () { return !document.querySelector('#bravo').hidden; }, null, 'étape réussie', 20000); await J.pause(700);
}
module.exports = {
  pret: function () { return !!window.JeuMonnaie && !!document.querySelector('#heros svg'); },
  partie: async function (J, age) {
    var ATTENDU = { 3: [4, 0, 0], 5: [4, 0, 3], 6: [7, 1], 7: [7, 2], 8: [7, 3], 9: [7, 4], 10: [7, 4], 11: [7, 5], 12: [7, 5] }[age], i, k, m = ATTENDU[1];
    await J.controle('accueil'); await J.clic('.age[data-age="' + ATTENDU[0] + '"]'); await J.pause(700); await J.controle('carte');
    var c = await J.eval(function () { return { m: JeuMonnaie.etat().marche, k: +document.querySelector('.etape.ici').dataset.k, n: document.querySelectorAll('.etape').length, marches: document.querySelectorAll('.marche').length }; }), l = await J.eval(function (m) { return Monnaie.MARCHES[m]; }, m);
    J.note('marche ' + (c.m || '★') + ', étape ' + (l.indexOf(c.k) + 1)); J.verifie(c.m === m && c.k === (m ? l[0] : ATTENDU[2]) && c.n === l.length && c.marches === 6, age + ' ans : carte ' + JSON.stringify(c));
    // un cran plus haut, un cran plus bas, puis retour : tout est ouvert
    for (i of [Math.min(5, m + 1), Math.max(0, m - 1), m]) { await J.clic('.marche[data-m="' + i + '"]'); await J.pause(400); await J.controle('carte ' + i); J.verifie(await J.eval(function () { return JeuMonnaie.etat().marche; }) === i, 'la marche ' + i + ' s’ouvre'); }
    await J.clic('.etape.ici'); if (age === 3) { var o = await ex(J); J.verifie(o.e.nb === 3 && o.ex.bande === 3, 'à 3 ans, trois exercices et trois nombres'); }
    await etape(J, false); await J.controle('bravo'); J.verifie(await J.eval(function () { return Joueurs.force(Joueurs.actif(), 'jeu-monnaie'); }) > age, 'le cran monte avec les réussites');
    if (!m) { for (k = 1; k < 4; k++) { await J.clic('#suite'); await etape(J, true); } return; }
    for (i = 1; i < l.length; i++) { await J.clic('#suite'); await etape(J, true); }
    await J.controle('fin'); await J.clic('#suite'); await J.pause(500);
    J.verifie(m === 5 ? (await ex(J)).e.ecran === 'jeu' : await J.eval(function () { return JeuMonnaie.etat().marche; }) === m + 1, 'après la marche ' + m + ', ' + (m === 5 ? 'on rejoue' : 'la suivante'));
  }
};
