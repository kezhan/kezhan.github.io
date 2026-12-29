// Les âges d'essai pour outils-jeux/ages.js : la question conseillée à cet âge, puis une question entière, avec de vrais gestes :
// « Peut-on penser sans le mot ? » à 3 et 5 ans, « Où s'arrête le bleu ? » à 7 et 9 ans, « Deux langues, deux mondes ? » à 12 ans. Toutes les questions : outils/jouer.js.
'use strict';
var X = require('../questions.js'), G = require('./gestes.js'), HAUT = Math.max.apply(null, X.liste.map(function (q) { return q.niv; }));      // au-delà du niveau le plus haut du jeu, il conseille une question de ce niveau
var etat = function (J) { return J.eval(function () { var e = Philo.etat(); return { id: e.id, k: e.k, n: e.n, i: e.i, e: e.e, fin: e.fin }; }); };
var calme = function (J) { return J.attendre(function () { return !Philo.etat().occupe; }, null, 'la fin du mouvement'); };
async function geste(J, g) {
  var v = g.slice(2), q;
  if (g[0] === 't') { q = await J.eval(function (v) { var r = document.querySelector('#scene [data-g="' + v + '"]').getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height * 0.6]; }, v); await J.page.touchscreen.tap(q[0], q[1]); }
  else if (g[0] === 'b') { q = await J.eval(function (v) { return [].findIndex.call(document.querySelectorAll('#outils button'), function (b) { return b.textContent.replace(/[\u00a0\u202f]/g, ' ').indexOf(v) === 0; }); }, v); if (q < 0) throw new Error('pas de bouton « ' + v + ' »'); await J.clic('#outils button', q); }
  else await J.eval(function (v) { var r = document.querySelector('#outils [data-k="' + v[0] + '"]'); r.value = v[1]; r.dispatchEvent(new Event('input', { bubbles: true })); }, v.split('='));
  await calme(J);
}
module.exports = {
  pret: function () { return !!window.Philo && document.querySelectorAll('.carte').length > 0; },
  partie: async function (J, age) {
    var id = age < 6 ? 'mime' : age < 10 ? 'bleus' : 'decoupe', x = X.liste.filter(function (q) { return q.id === id; })[0], ici, s, q, l, n, j;
    await J.controle('accueil'); ici = await J.eval(function () { return document.querySelector('.carte.ici').dataset.va; }); ici = X.liste.filter(function (q) { return q.id === ici; })[0];
    J.verifie(ici && ici.niv >= Math.min(age - 2, HAUT) && ici.niv <= Math.max(age, 5) + 2, 'question conseillée à ' + age + ' ans : ' + (ici && ici.id + ', niveau ' + ici.niv)); J.note('conseil ' + ici.id);
    await J.clic('.carte[data-va="' + id + '"]');
    for (n = 0; n < 20; n++) {
      s = await etat(J); if (s.fin || s.k >= s.n) break; q = x.etapes[s.i]; await J.controle(id + '-' + (s.k + 1));
      if (q.avis) await J.clic('.parier', s.k ? 1 : 0); else if (q.qui) await J.clic('#outils .un, #outils button'); else if (q.choix) await J.clic('.reponse[data-n="0"]');
      else { l = G.liste(x, s.e, s.i); for (j = 0; j < l.length; j++) await geste(J, l[j]); }
      await J.attendre(function (k) { var e = Philo.etat(); return e.k > k && (!e.verrou || e.k === e.n); }, s.k, 'l’étape ' + (s.k + 2) + ' de ' + id);
    }
    await J.attendre(function () { return Philo.etat().fin && !document.getElementById('feuille').hidden; }, null, 'la question à emporter'); await J.controle(id + '-fin'); J.note(id + ' en entier');
  }
};
