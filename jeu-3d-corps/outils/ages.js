// Les âges d'essai pour outils-jeux/ages.js : la série ouverte et les paliers de la carte ; à 9 et 12 ans, le pouls compté en entier
// (une erreur, puis la bonne mesure) et la chaîne des causes. Les missions en entier : outils/jouer.js 9 <largeur> <hauteur>.
'use strict';
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('.plusFacile').hidden, difficile: !document.querySelector('.plusDifficile').hidden, n: document.querySelectorAll('.mission').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-3d-corps'] || [0, 0])[1]; }); };
module.exports = {
  pret: function () { return !!window.__jeu && __jeu.etat.ecran === 'accueil' && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', c, avant, i, n;
    var regle = async function (v) { for (i = 0; i < 40; i++) { var x = await J.eval(function () { return +document.getElementById('reglage').value; }); if (x === v) break; await J.clic(x < v ? '#plus' : '#moins'); } await J.clic('#valide'); };
    var curseur = function (quoi) { return J.attendre(function () { return !!document.getElementById('reglage'); }, null, quoi, 90000); };
    await J.pause(700); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.attendre(function () { return __jeu.etat.ecran === 'plan'; }, null, 'la carte', 60000); await J.pause(600); await J.controle('carte'); c = await vu(J);
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu !== '9') && c.n === { 4: 8, 7: 9, 9: 6 }[voulu], 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await J.clic('.plusFacile'); await J.pause(300); J.verifie((await vu(J)).serie === '7', 'on redescend'); await J.clic('.plusDifficile'); await J.pause(300); J.verifie((await vu(J)).serie === '9', 'on remonte');
    c = await J.page.locator('.mission:not([disabled])').first().boundingBox(); await J.page.touchscreen.tap(c.x + c.width / 2, c.y + c.height / 2);      // elle bat sans cesse : on la touche comme un doigt
    await J.attendre(function () { return !!document.getElementById('valide'); }, null, 'le bouton Départ', 60000); await J.pause(500); await J.clic('#valide'); await J.pause(400); await J.controle('chronomètre');
    await curseur('le comptage'); await J.pause(300); await J.controle('comptage'); n = await J.eval(function () { return __jeu.etat.bon[0]; });
    avant = await avis(J); await J.clic('#valide'); await J.pause(300); J.verifie(await J.eval(function () { return !document.getElementById('aide').hidden; }), 'l’erreur est expliquée'); J.verifie(await avis(J) !== avant, 'l’erreur change le niveau');
    await J.clic('#valide'); await curseur('le second comptage'); await regle(n);
    await J.attendre(function () { return !!document.querySelector('#choix .option[data-ok]'); }, null, 'la question par minute', 30000); await J.pause(300); await J.controle('par minute');
    avant = await avis(J); await J.clic('.option[data-ok]'); await curseur('le rythme de la course'); J.verifie(await avis(J) !== avant, 'la réussite change le niveau');
    await J.pause(300); await J.controle('rythme'); await regle(150);
    await J.attendre(function () { return document.querySelectorAll('.carte').length === 4; }, null, 'les cartes', 60000); await J.pause(300); await J.controle('causes');
    for (i = 0; i < 4; i++) await J.clic('.carte[data-rang="' + i + '"]');
    await J.attendre(function () { return !document.getElementById('fait').hidden; }, null, 'la fin', 60000); await J.pause(600); await J.controle('fin');
    J.verifie(await J.eval(function () { return (JSON.parse(localStorage.getItem('voyage-corps')) || {})[9].join() === 'pouls'; }), 'la mission est gardée');
  }
};
