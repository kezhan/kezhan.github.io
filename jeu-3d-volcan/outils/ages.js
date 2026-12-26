// Les âges d'essai pour outils-jeux/ages.js : la série ouverte et les paliers de la liste ; à 9 et 12 ans, la première mission en entier
// (une erreur, le réglage, la question, la chaîne des causes). Les six missions : outils/jouer9.js.
'use strict';
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('.plusFacile').hidden, difficile: !document.querySelector('.plusDifficile').hidden, n: document.querySelectorAll('.carte').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-3d-volcan'] || [0, 0])[1]; }); };
module.exports = {
  pret: function () { return !!window.__jeu && __jeu.etat.ecran === 'accueil' && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', c, avant, i;
    var suite = function (quoi) { return J.attendre(function () { return !document.getElementById('suite').hidden; }, null, quoi, 60000); };
    await J.pause(700); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.attendre(function () { return __jeu.etat.ecran === 'plan'; }, null, 'la liste', 90000); await J.pause(600); await J.controle('liste'); c = await vu(J);
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu !== '9') && c.n === (voulu === '9' ? 6 : 9), 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await J.clic('.plusFacile'); await J.pause(300); J.verifie((await vu(J)).serie === '7', 'on redescend'); await J.clic('.plusDifficile'); await J.pause(300); J.verifie((await vu(J)).serie === '9', 'on remonte');
    await J.clic('.carte:not([disabled])'); await J.attendre(function () { return !!document.getElementById('reglage') && !document.getElementById('voile').classList.contains('vu'); }, null, 'le réglage', 60000); await J.pause(400); await J.controle('réglage');
    avant = await avis(J); await J.clic('#valide'); await J.pause(300); J.verifie(await J.eval(function () { return !document.getElementById('aide').hidden; }), 'l’erreur est expliquée'); J.verifie(await avis(J) !== avant, 'l’erreur change le niveau'); await J.controle('erreur');
    for (i = 0; i < 10; i++) await J.clic('#plus'); await J.clic('#valide'); await suite('la profondeur'); await J.clic('#suite');
    await J.attendre(function () { return document.querySelectorAll('.rep').length === 3; }, null, 'la question', 60000); avant = await avis(J);
    await J.eval(function () { [].forEach.call(document.querySelectorAll('.rep'), function (b) { if (/^300/.test(b.textContent.trim())) b.id = 'bonne'; }); }); await J.clic('#bonne'); await suite('la bulle'); await J.clic('#suite');
    await J.attendre(function () { return document.querySelectorAll('.chaine .rep').length === 4; }, null, 'les cartes', 60000); J.verifie(await avis(J) !== avant, 'la réussite change le niveau'); await J.pause(300); await J.controle('causes');
    for (i = 0; i < 4; i++) await J.clic('[data-rang="' + i + '"]'); await suite('la chaîne'); await J.pause(300); await J.controle('réussi'); await J.clic('#suite');
    await J.attendre(function () { return __jeu.etat.ecran === 'fin'; }, null, 'la fin', 60000); await J.pause(600); await J.controle('fin');
    J.verifie(await J.eval(function () { return (JSON.parse(localStorage.getItem('jeu-3d-volcan')) || {})[9].join() === '0'; }), 'la mission est gardée');
  }
};
