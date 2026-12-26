// Les âges d'essai pour outils-jeux/ages.js : la série ouverte et les paliers de la liste ; à 9 et 12 ans, la première étape du levier
// (une erreur, puis la bonne force). Toutes les missions : outils/jouer.mjs. À lancer avec --ensemble=1.
'use strict';
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.age, facile: !document.querySelector('.plusFacile').hidden, difficile: !document.querySelector('.plusDifficile').hidden, n: document.querySelectorAll('.mis').length }; }); };
var avis = function (J) { return J.eval(function () { return JSON.stringify(Joueurs.crans(Joueurs.actif().id).g['jeu-3d-chantier'] || 0); }); };
var tape = async function (J, sel) { var b = await J.page.locator(sel).boundingBox(); await J.page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); await J.pause(250); };      // les boutons battent : un clic ordinaire attendrait qu'ils s'arrêtent
var menu = function (J) { return J.attendre(function () { return document.body.dataset.ecran === 'menu'; }, null, 'les missions', 60000); };
module.exports = {
  pret: function () { return document.body.dataset.ecran === 'accueil' && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', c, avant, i;
    await J.pause(500); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await menu(J); await J.pause(900); await J.controle('missions'); c = await vu(J);
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu !== '9') && c.n === 9, 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await J.clic('.plusFacile'); await J.pause(600); J.verifie((await vu(J)).serie === '7', 'on redescend'); await J.clic('.plusDifficile'); await J.pause(600); J.verifie((await vu(J)).serie === '9', 'on remonte');
    await tape(J, '.mis.suivante'); await J.attendre(function () { return document.body.dataset.ecran === 'jeu'; }, null, 'la mission', 60000); await J.pause(900); await J.controle('levier');
    avant = await avis(J); await tape(J, '[data-cmd="action"]'); await J.attendre(function () { return /120/.test(document.getElementById('aide').textContent) && !document.getElementById('aide').hidden; }, null, 'l’explication', 60000); J.verifie(await avis(J) !== avant, 'l’erreur change le niveau'); await J.controle('erreur');
    await J.attendre(function () { return !!document.querySelector('[data-choix="moins"]'); }, null, 'les réglages', 60000); await J.pause(300); for (i = 0; i < 6; i++) await tape(J, '[data-choix="moins"]');
    J.verifie(await J.eval(function () { return document.getElementById('jTexte').textContent.replace(/\D/g, '') === '60'; }), 'six touchers : 60 kg'); await tape(J, '[data-cmd="action"]'); await J.attendre(function () { return document.querySelectorAll('#compteur .plein').length === 1; }, null, 'la réussite', 60000); await J.controle('réussite');
    await J.pause(900); await tape(J, '[data-cmd="action"]'); await J.attendre(function () { return /180/.test(document.getElementById('mTexte').textContent); }, null, 'la deuxième étape', 60000);
    avant = await avis(J); for (i = 0; i < 5; i++) await tape(J, '[data-choix="plus"]'); await tape(J, '[data-cmd="action"]'); await J.attendre(function () { return document.querySelectorAll('#compteur .plein').length === 2; }, null, 'la deuxième réussite', 60000); J.verifie(await avis(J) !== avant, 'la réussite change le niveau');
  }
};
