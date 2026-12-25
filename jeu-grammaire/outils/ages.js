// Les cinq âges d'essai pour outils-jeux/ages.js : le programme et le numéro proposés, puis un numéro entier avec une erreur voulue, et la voix de qui ne lit pas encore.
'use strict';
var etat = function (J) { return J.eval(function () { var e = __cirque.etat; return { ecran: document.body.dataset.ecran, serie: e.age, id: e.mission && e.mission.id, n: e.resultats.length, bonne: e.q ? e.q.bonne : -1, nb: e.q ? e.q.options.length : 0, consigne: e.q && e.q.consigne }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-grammaire'] || [0, 0])[1]; }); };
var carte = function (J) { return J.eval(function () { var p = document.querySelectorAll('.affiche.prochaine'); return { serie: __cirque.etat.age, i: p.length === 1 ? +p[0].dataset.i : -1, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
async function jouer(J) {
  var e = await etat(J), nom = 's' + e.serie + ' ' + e.id, avant = await avis(J), faute = true, vues = 0;
  while (e.ecran === 'piste') {
    vues++; await J.pause(420); if (vues < 3 || e.serie === 9) await J.controle(nom + ' ' + vues);
    if (faute) {
      faute = false; await J.page.locator('#reponses button[data-i]').nth((e.bonne + 1) % e.nb).click(); await J.pause(200);
      J.verifie(await J.eval(function () { var a = document.querySelector('#aide'); return !a.hidden && a.textContent.length > 25; }), 'une erreur est expliquée'); await J.controle(nom + ' aide');
      await J.page.locator('#reponses button[data-i]').nth(e.bonne).click(); await J.pause(250); await J.clic('#continuer');
    } else await J.page.locator('#reponses button[data-i]').nth(e.bonne).click();
    await J.attendre(function (n) { return document.body.dataset.ecran === 'bravo' || (__cirque.etat.resultats.length > n && !__cirque.etat.verrou); }, e.n, 'la suite'); e = await etat(J);
  }
  await J.pause(800); await J.controle(nom + ' bravo'); J.verifie(e.ecran === 'bravo' && await J.eval(function () { return document.querySelector('#bravo').className === 'gagne'; }), nom + ' : le numéro est gagné malgré une erreur');
  J.verifie(await avis(J) - avant === vues, nom + ' : ' + (await avis(J) - avant) + ' avis au moteur pour ' + vues + ' questions');
}
module.exports = {
  pret: function () { return !!window.__cirque && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); });
    await J.pause(500); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(500); await J.controle('programme');
    var c = await carte(J), voulu = age < 6 ? 4 : age < 9 ? 7 : 9; J.verifie(c.serie === voulu, age + ' ans : programme ' + c.serie + ' au lieu de ' + voulu); J.verifie(c.i >= 0, 'un numéro et un seul est proposé');
    J.verifie(c.facile === (c.serie > 4) && c.difficile === (c.serie === 4 ? false : c.serie === 7 ? false : false), 'les boutons plus facile et plus difficile sont à leur place');
    await J.clic('.affiche.prochaine'); await J.pause(450); await jouer(J); await J.clic('#versProgramme'); await J.pause(450); await J.controle('programme après');
    if (c.serie === 9) { await J.clic('#plusFacile'); await J.pause(450); J.verifie((await carte(J)).serie === 7 && (await carte(J)).difficile, 'on peut redescendre, et remonter'); await J.controle('programme 7'); await J.clic('#plusDifficile'); await J.pause(450); J.verifie((await carte(J)).serie === 9, 'on remonte'); }
  }
};
