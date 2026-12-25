// Les cinq âges d'essai pour outils-jeux/ages.js : la série et l'établi proposés ; à 9 et 12 ans, un défi est joué avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-engrenages'] || [0, 0])[1]; }); };
var carte = function (J) { return J.eval(function () { var p = document.querySelectorAll('.atelier.ici'); return { serie: +document.body.dataset.serie, i: p.length === 1 ? +p[0].dataset.i : -1, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.Defis && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9;
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(600); await J.controle('établis');
    var c = await carte(J); J.verifie(c.serie === voulu, age + ' ans : série ' + c.serie + ' au lieu de ' + voulu); J.verifie(c.i >= 0, 'un établi et un seul est proposé'); J.verifie(c.facile === (voulu > 4) && c.difficile === (voulu === 4), 'les boutons plus facile et plus difficile'); J.note('série ' + c.serie + ', établi ' + (c.i + 1));
    if (voulu === 9) { await J.clic('#plusFacile'); await J.pause(400); J.verifie((await carte(J)).serie === 7, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(400); J.verifie((await carte(J)).serie === 9, 'on remonte'); }
    await J.clic('.atelier.ici'); await J.pause(700); await J.controle('premier défi');
    if (voulu !== 9) return;
    // « Les rapports », où l'on se trompe une fois
    await J.clic('#maison'); await J.pause(400); await J.clic('.atelier[data-i="0"]'); await J.pause(700);
    var avant = await avis(J);
    await J.clic('#commandes [data-cmd="4"]'); await J.attendre(function () { return document.querySelector('#consigne').className === 'dit'; }, null, 'l’explication', 20000); await J.controle('explication');
    await J.clic('#commandes [data-cmd="2"]'); await J.attendre(function () { return !!document.querySelector('#suite'); }, null, 'le bravo', 20000); await J.pause(700); await J.controle('réussi');
    var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 défi');
  }
};
