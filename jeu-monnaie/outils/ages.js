// Les cinq âges d'essai pour outils-jeux/ages.js : ce que montre la carte, l'étape de départ en entier, puis (dès 9 ans) le grand marché, avec une erreur par étape.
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
    await J.controle('accueil'); await J.clic('.age[data-age="' + (age <= 5 ? 4 : 7) + '"]'); await J.pause(700); await J.controle('carte');
    var c = await J.eval(function () { return { k: +document.querySelector('.etape.ici').dataset.k, n: document.querySelectorAll('.etape').length, libres: document.querySelectorAll('.etape:not(.ferme)').length, autre: !document.querySelector('#autrePage').hidden }; }), k;
    J.note('départ à l’étape ' + (c.k + 1)); J.verifie(c.k === { 3: 0, 5: 3, 7: 0, 9: 9, 12: 17 }[age] && c.n === 10 && c.autre === age >= 9, age + ' ans : carte ' + JSON.stringify(c));
    if (c.autre) { await J.clic('#autrePage'); await J.pause(500); await J.controle('autre page'); await J.clic('#autrePage'); await J.pause(400); }
    await J.clic('.etape.ici'); if (age === 3) { var o = await ex(J); J.verifie(o.e.nb === 3 && o.ex.bande === 3, 'à 3 ans, trois exercices et trois nombres'); }
    await etape(J, false); await J.controle('bravo'); J.verifie(await J.eval(function () { return Joueurs.force(Joueurs.actif(), 'jeu-monnaie'); }) > age, 'le cran monte avec les réussites');
    if (age === 3) { for (k = 1; k < 4; k++) { await J.clic('#suite'); await etape(J, true); } return; }
    if (age < 9) return;
    await J.eval(function () { var m = JSON.parse(localStorage['jeu-monnaie']); m.fait[7] = Array(20).fill(true); localStorage['jeu-monnaie'] = JSON.stringify(m); }); await J.page.reload(); await J.pause(500);
    await J.clic('.age[data-age="7"]'); await J.pause(400);
    for (k = age === 9 ? 10 : 15; k < (age === 9 ? 15 : 20); k++) { await J.clic(await J.eval(function (k) { return !!document.querySelector('.etape[data-k="' + k + '"]'); }, k) ? '.etape[data-k="' + k + '"]' : '#autrePage'); if ((await ex(J)).e.ecran !== 'jeu') await J.clic('.etape[data-k="' + k + '"]'); await etape(J, true); if (k === 19) await J.controle('fin'); await J.clic('#versCarte'); await J.pause(300); }
    J.verifie(await J.eval(function () { return document.querySelectorAll('.etape').length; }) === 10, 'dix étapes par page');
  }
};
