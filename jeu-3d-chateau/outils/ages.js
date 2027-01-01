// Les âges d'essai pour outils-jeux/ages.js : la marche ouverte et les boutons de la liste ; à 9 ans, le début de la mission « Le plan vu du ciel »
// (une erreur, la bonne réponse, le curseur). Toutes les missions : outils/essai.js. À lancer avec --ensemble=1.
'use strict';
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('.plusFacile').hidden, difficile: !document.querySelector('.plusDifficile').hidden, n: document.querySelectorAll('.mission').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-3d-chateau'] || [0, 0])[1]; }); };
var plan = function (J) { return J.attendre(function () { return document.body.dataset.ecran === 'plan'; }, null, 'les missions', 60000); };
module.exports = {
  pret: function () { return document.body.dataset.ecran === 'accueil' && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 7 ? '6' : age < 8 ? '7' : age < 9 ? '8' : age < 10.5 ? '9' : '11', n = { 4: 9, 6: 4, 7: 4, 8: 5, 9: 5, 11: 5 }[voulu], c, avant;
    await J.pause(500); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await plan(J); await J.pause(900); await J.controle('missions'); c = await vu(J);
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu !== '11') && c.n === n, 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await J.clic('.plusFacile'); await J.pause(300); J.verifie((await vu(J)).serie === '8', 'on redescend'); await J.clic('.plusDifficile'); await J.pause(300); J.verifie((await vu(J)).serie === '9', 'on remonte');
    await J.eval(function () { document.querySelector('.mission:nth-child(2)').scrollIntoView({ block: 'center' }); }); await J.pause(200); var b = await J.page.locator('.mission:nth-child(2)').boundingBox(); await J.page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2);      /* la carte bat : un clic ordinaire attendrait qu'elle s'arrête */ await J.attendre(function () { return !!document.querySelector('.option'); }, null, 'la question', 60000); await J.pause(900); await J.controle('question');
    avant = await avis(J); await J.clic('.option[data-i="0"]'); await J.pause(400); J.verifie(await J.eval(function () { return !document.getElementById('aide').hidden; }), 'l’erreur est expliquée'); J.verifie(await avis(J) !== avant, 'l’erreur change le niveau'); await J.controle('erreur');
    await J.clic('.option[data-i="2"]'); await J.attendre(function () { return !document.getElementById('fiche').hidden; }, null, 'l’explication', 60000); await J.pause(500); await J.controle('explication'); await J.clic('#suite'); await J.attendre(function () { return !!document.querySelector('.mesure'); }, null, 'le curseur', 60000); await J.pause(500); await J.controle('curseur');
    avant = await avis(J); await J.eval(function () { var r = document.querySelector('.mesure input'); r.value = 6.7; r.dispatchEvent(new Event('input')); }); await J.clic('[data-cran="1"]'); await J.clic('.verifier'); await J.attendre(function () { return !document.getElementById('fiche').hidden; }, null, 'la réussite', 60000); J.verifie(await avis(J) !== avant, 'la réussite change le niveau');
  }
};
