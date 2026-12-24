// Les cinq âges d'essai pour outils-jeux/ages.js : ce que montre la carte, puis une potion entière, et un exercice de chaque grande potion.
'use strict';
async function repondre(J) {      // répond juste, par des touchers
  var ex = await J.eval(function () { return __tables.etat.ex; }), t = ex.t, i, k;
  async function taper(v) { for (var c of String(v)) await J.clic('.touche[data-k="' + c + '"]'); await J.clic('.touche[data-k="ok"]'); }
  if (t === 'mettre' || t === 'autant') { for (i = 0; i < ex.n; i++) await J.clic('.etagere .ing'); await J.clic('.gros'); }
  else if (t === 'paires') { for (i = 0; i < ex.p; i++) { await J.clic('.tas .chauss[data-m="' + i + '"]'); await J.clic('.tas .chauss[data-m="' + i + '"]:not(.pris)'); } }
  else if (t === 'sauts') for (k of ex.rep) await J.clic('.nenu', k - 1);
  else if (t === 'partage') { for (i = 0; i < ex.total; i++) await J.clic('.donner', i % ex.parts); await J.clic('.gros'); }
  else if (t === 'rect') { await J.clic('.case', (ex.a - 1) * 6 + ex.b - 1); await J.clic('.gros'); }
  else if (t === 'doigts') await J.clic('.doigt', ex.k - 1);
  if (ex.choix) { await J.page.waitForSelector('.nombre'); await J.pause(600); await J.clic('.nombre[data-v="' + ex.rep + '"]'); }
  else if (!/^(mettre|autant|sauts)$/.test(t)) { await J.page.waitForSelector('.touche'); await taper(ex.rep); }
  return ex;
}
module.exports = {
  pret: function () { return !!window.__tables && !!document.querySelector('.age'); },
  partie: async function (J, age) {
    await J.controle('accueil'); await J.clic(age <= 5 ? '.age[data-age="4"]' : '.age[data-age="7"]'); await J.pause(900); await J.controle('carte');
    var c = await J.eval(function () { var o = document.querySelector('.potion.ouvert'), b = o.getBoundingClientRect(); return { n: document.querySelectorAll('.potion').length, i: +o.dataset.i, vu: b.top >= 0 && b.bottom <= innerHeight, libres: document.querySelectorAll('.potion.libre:not(:disabled)').length }; });
    J.note('départ à la potion ' + (c.i + 1) + ' sur ' + c.n); J.verifie(c.i === { 3: 0, 5: 2, 7: 0, 9: 7, 12: 18 }[age] && c.libres === c.i && c.vu && c.n === (age <= 5 ? 10 : age < 9 ? 12 : 20), age + ' ans : départ à la potion ' + (c.i + 1) + ' sur ' + c.n + ', visible : ' + c.vu);
    await J.clic('.potion.ouvert'); var g, n = 0, ex;
    for (;;) {      // la potion de départ, avec une erreur au premier exercice quand on tape au clavier
      g = await J.eval(function () { return __tables.etat.gen; }); if (!n) { await J.pause(900); await J.controle('exercice'); if (age === 3) J.verifie(await J.eval(function () { return __voix.dit.length > 1; }), 'à 3 ans, la consigne est dite'); }
      ex = await repondre(J); n++; await J.attendre(function (g) { return __tables.etat.gen !== g || !document.getElementById('bravo').hidden; }, g, 'exercice suivant'); if (await J.eval(function () { return !document.getElementById('bravo').hidden; })) break; if (n > 12) throw new Error('potion sans fin');
      if (ex.choix && age === 3) J.verifie(ex.choix.length === 2, 'à 3 ans, deux réponses seulement');
    }
    await J.pause(900); await J.controle('bravo'); J.note(n + ' exercices'); if (age === 3) J.verifie(n === 3, 'à 3 ans, trois exercices par potion');
    var cran = await J.eval(function () { return Joueurs.force(Joueurs.actif(), 'jeu-tables'); }); J.verifie(cran > age, 'le cran monte avec les réussites (' + cran + ')');
    await J.clic('#versCarte'); if (age < 5 || age === 7) return;
    for (var i = age === 5 ? 3 : 12; i < c.n; i++) {      // les étapes suivantes : l'exercice, puis l'aide après une erreur
      await J.eval(function (i) { __tables.etape(i); }, i); await J.pause(900); await J.controle('potion ' + (i + 1)); ex = await J.eval(function () { return __tables.etat.ex; });
      if (age > 5) { g = String(ex.rep === 1 ? 2 : ex.rep - 1); for (var k of g) await J.clic('.touche[data-k="' + k + '"]'); await J.clic('.touche[data-k="ok"]'); await J.pause(3000); await J.controle('potion ' + (i + 1) + ' aide'); J.verifie(await J.eval(function () { return !document.getElementById('aide').hidden; }), 'une erreur ouvre l’aide'); await J.attendre(function () { return !__tables.etat.bloque; }, null, 'fin de la pause'); }
      await repondre(J); await J.pause(300); await J.eval(function () { __tables.carte(); });
    }
  }
};
