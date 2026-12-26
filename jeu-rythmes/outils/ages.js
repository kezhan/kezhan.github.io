// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, les paliers ; à 9 et 12 ans, le premier char avec des erreurs voulues.
//   node outils-jeux/ages.js jeu-rythmes --vitesse=1        (les frappes suivent la vraie musique : pas d'accéléré)
// Les vingt-quatre chars en entier : outils/jouer.js.
'use strict';
var robot = require('./jouer.js');
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden, chars: document.querySelectorAll('.char').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-rythmes'] || [0, 0])[1]; }); };
module.exports = {
  requete: 'essai&presse&graine=1',
  pret: function () { return !!window.Carnaval && Rythmes.ACT[9].length === 9 && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    await J.pause(400); await J.controle('accueil'); await J.clic('#age' + porte); await J.pause(500); await J.controle('defile');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await J.clic('#plusFacile'); await J.pause(300); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile && c.chars === 8, 'on redescend'); await J.controle('defile 7');
    await J.clic('#plusDifficile'); await J.pause(300); c = await vu(J); J.verifie(c.serie === '9' && c.chars === 9, 'on remonte');
    var R = robot.Joueur(J.page, true, J.ou), avant = await avis(J), e, n = robot.echecs.length; R.controle = J.controle;
    await R.touche('.char[data-i="0"]');
    for (e = await R.etat(); e.ecran === 'jeu'; e = await R.etat()) await R.defi(age === 9 && e.k === 0);
    robot.echecs.slice(n).forEach(function (t) { J.verifie(false, t); });
    J.verifie(e.ecran === 'fete' && await avis(J) !== avant, 'le char fini change le niveau : ' + avant + ' → ' + await avis(J)); await J.pause(500); await J.controle('fete'); J.note('un char fini, niveau ' + avant + ' → ' + await avis(J));
  }
};
