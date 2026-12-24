// Les cinq âges d'essai pour outils-jeux/ages.js : où commence le voyage, une gare entière jusqu'à la suivante, puis chaque étape de ce voyage avec une erreur et l'aide.
'use strict';
function libre() { return !__train.etat.occupe; }
async function repondre(J) {      // répond juste, par des touchers, sauf pour « compose » qui se fait en plusieurs touchers
  var q = await J.eval(function () { return JSON.parse(JSON.stringify(__train.etat.q)); }), v, i;
  async function pose(sel) { await J.attendre(libre, null, 'le jeu attend une réponse'); await J.clic(sel); }
  if (q.t === 'ordre') for (i = q.poses + 1; i <= q.a; i++) await pose('.piece[data-v="' + i + '"]:not(.partie)');
  else if (q.t === 'manque') for (i of q.trous) await pose('.piece[data-v="' + i + '"]:not(.partie)');
  else if (q.t === 'complete') await pose('.piece[data-v="' + (q.total - q.la) + '"]');
  else if (q.t === 'compose') { for (i = 0; i < Math.floor(q.n / 10); i++) await pose('.piece[data-v="10"]'); for (i = 0; i < q.n % 10; i++) await pose('.piece[data-v="1"]'); await pose('.piece[data-v="0"]'); }
  else { if (q.t === 'charge') { for (i = 0; i < q.a; i++) await pose('.piece[data-v="' + q.b + '"]'); await J.attendre(function () { return document.querySelector('.piece.nombre'); }, null, 'le total'); } await pose('.piece[data-v="' + q.rep + '"]'); }
  return q;
}
module.exports = {
  pret: function () { return !!window.__train && !!document.querySelector('#ligne li'); },
  partie: async function (J, age) {
    await J.controle('accueil'); await J.clic(age <= 5 ? '.age[data-age="4"]' : '.age[data-age="7"]'); await J.attendre(libre, null, 'première question');
    var debut = await J.eval(function () { return __train.etat.debut; }), q, i, n = 0, non;
    J.note('voyage à partir de l’étape ' + (debut + 1)); J.verifie(debut === { 3: 0, 5: 8, 7: 0, 9: 10, 12: 18 }[age], age + ' ans : le voyage commence à l’étape ' + (debut + 1));
    await J.pause(900); await J.controle('question');
    while (await J.eval(function () { return __train.etat.etape; }) === 0) {
      q = await repondre(J); n++; if (age === 3 && q.t !== 'ordre') J.verifie(q.choix.length <= 2, 'à 3 ans, deux réponses');
      await J.attendre(function (n) { return __train.etat.etape === 1 && !__train.etat.occupe || __train.etat.etape === 0 && __train.etat.qi === n && !__train.etat.occupe; }, n, 'la suite du voyage', 30000);
    }
    J.verifie(await J.eval(function () { return Joueurs.force(Joueurs.actif(), 'jeu-train'); }) > age, 'le cran monte avec les réussites'); J.verifie(await J.eval(function () { return __train.etat.debut; }) === debut, 'le voyage en cours ne change pas');
    if (age <= 5) J.verifie((await J.dit()).length > 2, 'la consigne est dite');
    for (i = 1; i < 10; i++) {
      await J.eval(function (i) { __train.aller(i); }, i); await J.attendre(libre, null, 'étape ' + i); q = await J.eval(function () { return JSON.parse(JSON.stringify(__train.etat.q)); }); await J.pause(900); await J.controle('etape' + (debut + i + 1));
      if (age === 3 && q.choix && await J.eval(function () { return Joueurs.difficulte() < 3.5; })) J.verifie(q.choix.length - (q.trous ? q.trous.length : 1) === 1, 'au niveau de 3 ans, une seule mauvaise réponse');
      if (age >= 7 && q.choix && q.t !== 'charge') {
        non = q.choix.filter(function (x) { return x !== q.rep; }); await J.clic('.piece[data-v="' + non[0] + '"]'); await J.attendre(libre, null, 'l’aide'); await J.controle('aide' + (debut + i + 1));
        await J.clic('.piece[data-v="' + non[1] + '"]'); await J.attendre(libre, null, 'l’aide entière'); J.verifie(await J.eval(function (r) { return document.querySelector('.piece.indice') && document.querySelector('.piece.indice').dataset.v; }) === String(q.rep), 'la bonne réponse brille');
      }
      await repondre(J); await J.pause(700); await J.controle('juste' + (debut + i + 1));
    }
    await J.eval(function () { document.getElementById('maison').click(); }); await J.pause(700); await J.controle('reprendre'); await J.clic('#reprendre'); await J.attendre(libre, null, 'le voyage reprend');
    J.verifie(await J.eval(function () { return __train.etat.debut + '/' + __train.etat.etape; }) === debut + '/9', 'le voyage reprend au même endroit');
  }
};
