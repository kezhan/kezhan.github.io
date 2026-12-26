// Les âges d'essai pour outils-jeux/ages.js : la série ouverte et les paliers du plan ; à 9 et 12 ans, la chute des trois billes (après une erreur),
// puis l'orbite ronde réglée avec les boutons − et +. Les missions en entier : outils/essai.js 9 <largeur> <hauteur>.
'use strict';
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.getElementById('plusFacile').hidden, difficile: !document.getElementById('plusDifficile').hidden, n: document.querySelectorAll('.mission').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-3d-fusee'] || [0, 0])[1]; }); };
module.exports = {
  pret: function () { return !!window.__jeu && __jeu.ecran === 'accueil' && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', c, avant;
    var plan = function () { return J.attendre(function () { return __jeu.ecran === 'plan'; }, null, 'le plan', 60000); };
    var cible = async function (nom) { await J.attendre(function (n) { return __jeu.etat.cibles.some(function (c) { return c.nom === n; }); }, nom, 'la bille ' + nom, 30000); var p = await J.eval(function (n) { return __jeu.cibles().filter(function (c) { return c.nom === n; })[0].ou; }, nom); await J.page.touchscreen.tap(p.x, p.y); await J.pause(400); };
    await J.pause(700); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await plan(); await J.pause(700); await J.controle('plan'); c = await vu(J);
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu !== '9') && c.n === (voulu === '9' ? 6 : 8), 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await J.clic('#plusFacile'); await J.pause(500); J.verifie((await vu(J)).serie === '7', 'on redescend'); await J.clic('#plusDifficile'); await J.pause(500); J.verifie((await vu(J)).serie === '9', 'on remonte');
    c = await J.page.locator('.mission:not([disabled])').first().boundingBox(); await J.page.touchscreen.tap(c.x + c.width / 2, c.y + c.height / 2);      // elle bat sans cesse : on la touche comme un doigt
    await J.pause(900); avant = await avis(J); await cible('lune'); J.verifie(await J.eval(function () { return !document.getElementById('aide').hidden; }), 'l’erreur est expliquée'); await J.controle('erreur'); J.verifie(await avis(J) !== avant, 'l’erreur change le niveau');
    await cible('terre'); await J.attendre(function () { return !document.getElementById('choix').hidden; }, null, 'la première question', 60000); await J.pause(500); await J.controle('question');
    avant = await avis(J); await J.clic('.option[data-ok="1"]'); await J.pause(500); J.verifie(await avis(J) !== avant, 'la réussite change le niveau');
    // la deuxième mission, ouverte par l'adresse d'essai
    await J.page.goto((await J.eval(function () { return location.href.split('?')[0]; })) + '?age=9&m=2'); await J.attendre(function () { return window.__jeu && __jeu.etat.etape === 'ronde' && !document.getElementById('suite').hidden; }, null, 'la mission 2', 60000); await J.pause(700); await J.controle('réglage');
    for (var i = 0; i < 12; i++) { await J.clic('#plus'); await J.pause(60); } J.verifie(await J.eval(function () { return +document.getElementById('curseur').value; }) === 7.7, 'le bouton + règle à 7,7'); await J.clic('#suite');
    await J.attendre(function () { var a = document.getElementById('aide'); return !a.hidden && a.classList.contains('bien'); }, null, 'l’orbite ronde', 60000); await J.pause(300); await J.controle('orbite');
  }
};
