// Les âges d'essai pour outils-jeux/ages.js : la série ouverte et les paliers de la liste ; à 9 et 12 ans, le début de la mission « L'ombre de la pyramide »
// (une erreur, le soleil réglé, une question). Toutes les missions : outils/jouer.js --age=9.
'use strict';
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('.plusFacile').hidden, difficile: !document.querySelector('.plusDifficile').hidden, n: document.querySelectorAll('.carte').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-3d-egypte'] || [0, 0])[1]; }); };
var attend = function (J, quoi) { return J.attendre(function (q) { var a = __jeu.etat.attend; return !!a && a[q] !== undefined && !__jeu.vue.vol && !document.getElementById('voile').classList.contains('vu'); }, quoi, quoi, 60000); };
module.exports = {
  pret: function () { return !!window.__jeu && __jeu.etat.ecran === 'accueil' && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', n = { 4: 9, 7: 10, 9: 8 }[voulu], c, avant, i;
    await J.pause(500); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.attendre(function () { return __jeu.etat.ecran === 'plan'; }, null, 'les missions', 60000); await J.pause(400); await J.controle('missions'); c = await vu(J);
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu !== '9') && c.n === n, 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await J.clic('.plusFacile'); await J.pause(300); J.verifie((await vu(J)).serie === '7', 'on redescend'); await J.clic('.plusDifficile'); await J.pause(300); J.verifie((await vu(J)).serie === '9', 'on remonte');
    await J.page.locator('.carte[data-i="5"]').scrollIntoViewIfNeeded(); await J.clic('.carte[data-i="5"]'); await attend(J, 'suite'); await J.pause(500); await J.clic('#suite'); await attend(J, 'regle'); await J.pause(400); await J.controle('soleil');
    avant = await avis(J); await J.clic('#outils .or'); await J.pause(300); J.verifie(await J.eval(function () { return !document.getElementById('aide').hidden; }), 'l’erreur est expliquée'); J.verifie(await avis(J) !== avant, 'l’erreur change le niveau'); await J.controle('erreur');
    for (i = 0; i < 5; i++) await J.clic('[data-cran="1"]'); await J.clic('#outils .or'); await attend(J, 'suite'); await J.pause(500); await J.clic('#suite'); await attend(J, 'choix'); await J.pause(400); await J.controle('question');
    avant = await avis(J); await J.clic('.rep[data-ok]'); await attend(J, 'suite'); J.verifie(await avis(J) !== avant, 'la réussite change le niveau');
  }
};
