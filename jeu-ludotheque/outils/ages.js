// Les âges d'essai pour outils-jeux/ages.js : l'étagère ouverte, les paliers ; à 9 et 12 ans, deux problèmes de quatre en ligne résolus au doigt
// (le premier après une erreur voulue), et le début d'une partie contre Reine. Tout le reste, à toutes les tailles : outils/jouer.js.
'use strict';
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden, n: document.querySelectorAll('.boite').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-ludotheque'] || [0, 0])[1]; }); };
var etat = function (J) { return J.eval(function () { return __ludo.etat(); }); };
module.exports = {
  pret: function () { return !!window.__ludo && Problemes.LISTE.quatre.length === 6 && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', tape = async function (s) { var b = await J.page.locator(s).first().boundingBox(); await J.page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); };
    await J.pause(900); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(900); await J.controle('étagère');
    var c = await vu(J), k, e, avant, n;
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4') && c.n === { 4: 5, 7: 9, 9: 6 }[voulu], 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    avant = await avis(J); await J.page.locator('.boite[data-jeu="quatre"]').scrollIntoViewIfNeeded(); await tape('.boite[data-jeu="quatre"]'); await J.pause(700); await tape('#versPb'); await J.pause(300); await J.controle('préparation'); await J.page.locator('#jouer').scrollIntoViewIfNeeded(); await tape('#jouer'); await J.pause(900);
    if ((await etat(J)).demo) { await J.controle('règle'); await tape('#compris'); await J.pause(900); }
    await J.controle('problème 1'); await tape('#plateau [data-c="k0"]'); await J.pause(1600); await J.controle('erreur'); await J.pause(5000); e = await etat(J); J.verifie(e.essais === 1 && !e.bloque && e.s.tour === 0, 'la position revient après l’erreur');
    for (n = 0; n < 2; n++) {
      for (k = 0; k < 4 && !(await J.eval(function () { return !document.querySelector('#voile').hidden; })); k++) {
        var col = await J.eval(function () { var x = __ludo.etat(); return Problemes.bons(x.id, x.s, x.reste)[0].c; }); await tape('#plateau [data-c="k' + col + '"]'); await J.pause(2600);
      }
      J.verifie(await J.eval(function () { return /^Résolu/.test(document.querySelector('#bravoTitre').textContent) && !document.querySelector('#voile').hidden; }), 'problème ' + (n + 1) + ' non résolu'); await J.controle('résolu ' + (n + 1));
      if (!n) { await tape('#refaire'); await J.pause(900); }
    }
    J.verifie(await avis(J) !== avant, 'le problème résolu change le niveau'); J.note('deux problèmes résolus, niveau ' + avant + ' → ' + await avis(J));
    await tape('#versEtagere'); await J.pause(800); await J.controle('étagère après'); await J.page.locator('.boite[data-jeu="dames"]').scrollIntoViewIfNeeded(); await tape('.boite[data-jeu="dames"]'); await J.pause(700); await tape('#modes [data-niveau="3"]'); await J.pause(200); await J.controle('contre Reine');
    await tape('#maison'); await J.pause(700); await J.page.locator('#plusFacile').scrollIntoViewIfNeeded(); await tape('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend : ' + JSON.stringify(c)); await J.page.locator('#plusDifficile').scrollIntoViewIfNeeded(); await tape('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
  }
};
