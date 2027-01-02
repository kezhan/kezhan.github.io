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
    var debut = await J.eval(function () { return __train.etat.v; }), m = debut.m, r0 = debut.rangs[0], q, i, n = 0, non;
    J.note('étape ' + (m || '★') + ', première gare de rang ' + r0); J.verifie(m === (age < 6 ? 0 : age < 7 ? 1 : age < 8 ? 2 : age < 9 ? 3 : age < 10.5 ? 4 : 5) && (m || r0 === (age < 4 ? 0 : age > 4 ? 4 : r0)), age + ' ans : étape ' + m + ', rang ' + r0);
    await J.pause(900); await J.controle('question');
    while (await J.eval(function () { return __train.etat.etape; }) === 0) {
      q = await repondre(J); n++; if (age === 3 && q.t !== 'ordre') J.verifie(q.choix.length <= 2, 'à 3 ans, deux réponses');
      await J.attendre(function (n) { return __train.etat.etape === 1 && !__train.etat.occupe || __train.etat.etape === 0 && __train.etat.qi === n && !__train.etat.occupe; }, n, 'la suite du voyage', 30000);
    }
    J.verifie(await J.eval(function () { return Joueurs.force(Joueurs.actif(), 'jeu-train'); }) > age, 'le cran monte avec les réussites'); J.verifie(await J.eval(function () { return __train.etat.v.rangs.join(); }) === debut.rangs.join(), 'le voyage en cours ne change pas');
    if (m <= 2) J.verifie((await J.dit()).length > 2, 'la consigne est dite');
    for (i = 1; i < 10; i++) {
      await J.eval(function (i) { __train.aller(i); }, i); await J.attendre(libre, null, 'étape ' + i); q = await J.eval(function () { return JSON.parse(JSON.stringify(__train.etat.q)); }); await J.pause(900); await J.controle('etape' + (i + 1));
      if (age === 3 && q.choix && await J.eval(function () { return Joueurs.difficulte() < 3.5; })) J.verifie(q.choix.length - (q.trous ? q.trous.length : 1) === 1, 'au niveau de 3 ans, une seule mauvaise réponse');
      if (m && q.rep !== undefined && q.t !== 'charge') {
        non = q.choix.filter(function (x) { return x !== q.rep; }); await J.clic('.piece[data-v="' + non[0] + '"]'); await J.attendre(libre, null, 'l’aide'); await J.controle('aide' + (i + 1));
        await J.clic('.piece[data-v="' + non[1] + '"]'); await J.attendre(libre, null, 'l’aide entière'); J.verifie(await J.eval(function (r) { return document.querySelector('.piece.indice') && document.querySelector('.piece.indice').dataset.v; }) === String(q.rep), 'la bonne réponse brille');
      }
      await repondre(J); await J.pause(700); await J.controle('juste' + (i + 1));
    }
    await J.eval(function () { document.getElementById('maison').click(); }); await J.pause(700); await J.controle('reprendre'); await J.clic('#reprendre'); await J.attendre(libre, null, 'le voyage reprend');
    J.verifie(await J.eval(function () { return __train.etat.v.m + '/' + __train.etat.v.rangs.join() + '/' + __train.etat.etape; }) === m + '/' + debut.rangs.join() + '/9', 'le voyage reprend au même endroit');
  }
};
