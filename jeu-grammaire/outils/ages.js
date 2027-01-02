// Les cinq âges d'essai pour outils-jeux/ages.js : l'étape et le numéro proposés, puis un numéro entier avec une erreur voulue, les six étapes sous le doigt, et la voix de qui ne lit pas encore.
'use strict';
var gestes = require('./gestes-robot.js');
var etat = function (J) { return J.eval(function () { var e = __cirque.etat; return { ecran: document.body.dataset.ecran, marche: e.marche, id: e.mission && e.mission.id, n: e.resultats.length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-grammaire'] || [0, 0])[1]; }); };
var carte = function (J) { return J.eval(function () { var p = document.querySelectorAll('.affiche.prochaine'), m = document.querySelectorAll('.marche.ici'); return { marche: __cirque.etat.marche, i: p.length === 1 ? +p[0].dataset.i : -1, marches: document.querySelectorAll('.marche').length, ici: m.length === 1 ? +m[0].dataset.m : -1 }; }); };
async function jouer(J) {
  var e = await etat(J), nom = 'étape ' + e.marche + ' ' + e.id, avant = await avis(J), faute = true, vues = 0;
  while (e.ecran === 'piste') {
    vues++; await J.pause(420); if (vues < 3) await J.controle(nom + ' ' + vues);
    if (faute) {
      faute = false; await gestes.rater(J.page, J.pause);
      J.verifie(await J.eval(function () { var a = document.querySelector('#aide'); return !a.hidden && a.textContent.length > 25; }), 'une erreur est expliquée'); await J.controle(nom + ' aide');
      await gestes.reussir(J.page, J.pause); await J.pause(250); await J.clic('#continuer');
    } else await gestes.reussir(J.page, J.pause);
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
    var c = await carte(J), voulu = age < 6 ? 0 : age < 7 ? 1 : age < 8 ? 2 : age < 9 ? 3 : age < 10 ? 4 : 5;
    J.verifie(c.marches === 6 && c.ici === c.marche, 'six étapes, celle où l’on est allumée'); J.verifie(c.marche === voulu, age + ' ans : étape ' + c.marche + ' au lieu de ' + voulu); J.verifie(c.i >= 0, 'un numéro et un seul est proposé');
    await J.clic('.affiche.prochaine'); await J.pause(450); await jouer(J); await J.clic('#versProgramme'); await J.pause(450); await J.controle('programme après');
    for (var m = 0; m < 6; m++) { await J.clic('.marche[data-m="' + m + '"]'); await J.pause(420); J.verifie((await carte(J)).marche === m, 'l’étape ' + m + ' s’ouvre'); await J.controle('étape ' + m); }
  }
};
