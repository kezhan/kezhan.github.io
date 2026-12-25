// Les cinq âges d'essai pour outils-jeux/ages.js : l'allée et le stand proposés ; à 9 et 12 ans, les stands de la troisième allée joués jusqu'au bout, avec une erreur voulue.
'use strict';
var etat = function (J) { return J.eval(function () { var e = Hasard.encours, d = e && e.d; return { ecran: document.body.dataset.ecran, k: e ? e.k : -1, type: d && d.type, dit: d && d.dit, bon: d && d.bon, nb: d && d.options ? d.options.length : 0, exp: !!(d && d.exp), c: d && d.c, autre: d && d.couleurs && d.couleurs[1], n: d && d.k, taille: d && d.taille, titre: document.querySelector('#titre').textContent }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-hasard'] || [0, 0])[1]; }); };
var carte = function (J) { return J.eval(function () { var p = document.querySelectorAll('.stand.prochain'); return { serie: +document.body.dataset.serie, i: p.length === 1 ? +p[0].dataset.i : -1, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
async function choisir(J, i) { await J.page.locator('#jeu [data-a="o"][data-i="' + i + '"]').click(); }
async function stand(J, erreur) {
  var avant = await avis(J), e, vues = 0, titre;
  for (var tour = 0; tour < 5; tour++) {
    await J.attendre(function (k) { return document.body.dataset.ecran === 'jeu' && Hasard.encours.k === k; }, tour, 'le défi ' + (tour + 1), 25000);
    e = await etat(J); titre = e.titre; vues++; await J.pause(150); await J.controle(titre + ' ' + (tour + 1));
    if (e.type === 'fabrique') {
      for (var b = 0; b < e.taille; b++) await J.page.locator('[data-a="met"][data-i="' + (b < e.n ? e.c : e.autre) + '"]').click();
      await J.controle(titre + ' plein'); await J.page.locator('[data-a="ok"]').click();
    } else {
      if (erreur && !tour) { await choisir(J, (e.bon + 1) % e.nb); await J.pause(200); J.verifie(await J.eval(function () { return document.querySelector('#texte').className === 'aide'; }), 'une erreur est expliquée'); await J.controle(titre + ' aide'); }
      await choisir(J, e.bon);
      if (e.exp) {
        await J.pause(200); await J.page.locator('[data-a="lot"]').first().click(); await J.attendre(function () { var s = document.querySelector('[data-a="suite"]'); return s && !s.disabled; }, null, 'la fin de l’expérience', 20000);
        await J.controle(titre + ' expérience'); await J.page.locator('[data-a="suite"]').click();
      } else { await J.pause(200); await J.controle(titre + ' bravo'); }
    }
  }
  await J.attendre(function () { return document.body.dataset.ecran === 'fete'; }, null, 'la fête', 25000); await J.pause(300); await J.controle(titre + ' fête');
  J.verifie(await avis(J) - avant === vues, titre + ' : ' + (await avis(J) - avant) + ' avis au moteur pour ' + vues + ' défis');
}
module.exports = {
  pret: function () { return !!window.Hasard && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9;
    await J.controle('accueil'); await J.clic('#age' + porte); await J.pause(400); await J.controle('carte');
    var c = await carte(J); J.verifie(c.serie === voulu, age + ' ans : allée ' + c.serie + ' au lieu de ' + voulu); J.verifie(c.i >= 0, 'un stand et un seul est proposé'); J.verifie(c.facile === (voulu > 4) && !c.difficile, 'les boutons plus facile et plus difficile'); J.note('allée ' + c.serie + ', stand ' + (c.i + 1));
    if (voulu !== 9) { await J.eval(function () { document.querySelector('.stand.prochain').click(); }); await J.pause(400); await J.controle('premier défi'); return; }
    await J.clic('#plusFacile'); await J.pause(300); J.verifie((await carte(J)).serie === 7, 'on redescend'); await J.controle('allée 7'); await J.clic('#plusDifficile'); await J.pause(300); J.verifie((await carte(J)).serie === 9, 'on remonte');
    await J.eval(function () { document.querySelector('.stand.prochain').click(); });
    for (var i = 0; i < 4; i++) { await stand(J, i % 2 === 0); if (i < 3) await J.clic('#suivant'); }
    await J.clic('#versCarte'); await J.pause(300); await J.controle('carte après');
  }
};
