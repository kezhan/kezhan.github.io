// Les âges d'essai pour outils-jeux/ages.js : la série ouverte et les paliers du plan ; à 9 et 12 ans, la première mission en entier
// (une erreur, le ruban déroulé, la question de la maquette). Les huit missions : outils/jouer9.js.
'use strict';
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('.plusFacile').hidden, difficile: !document.querySelector('.plusDifficile').hidden, n: document.querySelectorAll('.mission').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-3d-dinos'] || [0, 0])[1]; }); };
module.exports = {
  pret: function () { return !!window.__jeu && __jeu.pret && document.body.dataset.ecran === 'accueil' && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', c, avant, i;
    await J.pause(500); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.attendre(function () { return document.body.dataset.ecran === 'plan'; }, null, 'le plan', 60000); await J.pause(400); await J.controle('plan'); c = await vu(J);
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu !== '9') && c.n === 8, 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await J.clic('.plusFacile'); await J.pause(300); J.verifie((await vu(J)).serie === '7', 'on redescend'); await J.clic('.plusDifficile'); await J.pause(300); J.verifie((await vu(J)).serie === '9', 'on remonte');
    var b = await J.page.locator('.mission.suivante').boundingBox(); await J.page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2);      // elle bat sans arrêt
    await J.attendre(function () { return !!document.getElementById('valide') && !document.getElementById('voile').classList.contains('vu'); }, null, 'le ruban', 60000); await J.pause(500); await J.controle('ruban');
    avant = await avis(J); await J.clic('#valide'); await J.pause(300); J.verifie(await J.eval(function () { return !document.getElementById('aide').hidden; }), 'l’erreur est expliquée'); J.verifie(await avis(J) !== avant, 'l’erreur change le niveau'); await J.controle('erreur');
    for (i = 0; i < 8; i++) await J.clic('#plus'); await J.clic('#valide'); await J.attendre(function () { return !document.getElementById('suite').hidden; }, null, 'la mesure', 60000); await J.clic('#suite');
    await J.attendre(function () { return document.querySelectorAll('.option').length === 3 && !document.getElementById('voile').classList.contains('vu'); }, null, 'la maquette', 60000); await J.pause(400); await J.controle('maquette'); avant = await avis(J);
    await J.eval(function () { [].forEach.call(document.querySelectorAll('.option'), function (b) { if (/^30/.test(b.lastChild.textContent.trim())) b.id = 'bonne'; }); }); await J.clic('#bonne'); await J.attendre(function () { return !document.getElementById('suite').hidden; }, null, 'la réponse', 60000); await J.clic('#suite');
    await J.attendre(function () { return document.body.dataset.ecran === 'plan'; }, null, 'le retour au plan', 60000); J.verifie(await avis(J) !== avant, 'la réussite change le niveau');
    J.verifie(await J.eval(function () { return (JSON.parse(localStorage.getItem('musee-dinos')) || {})[9].join() === '0'; }), 'la mission est gardée');
  }
};
