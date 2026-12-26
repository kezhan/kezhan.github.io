// Les cinq âges d'essai pour outils-jeux/ages.js : la série et les missions ouvertes ; à 9 ans, « Zéro et un » est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-internet'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, libres: document.querySelectorAll('.mission:not(:disabled)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  requete: 'graine=2',
  pret: function () { return !!window.Internet && !!Internet.MISSIONS[9] && !!Internet.jeu && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('#age' + porte); await J.pause(700); await J.controle('ville');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.libres + ' missions ouvertes');
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J); await clic('.mission[data-i="0"]'); await J.pause(700);
    for (var t = 0, faute = false; t < 90; t++) {
      var x = await J.eval(function () { return document.body.dataset.ecran === 'fete' ? 'fini' : Internet.jeu.gagnee ? 'suite' : Internet.solution(); });
      if (x === 'fini') break;
      if (x === 'suite') { await J.pause(3000); await clic('#suite'); await J.pause(600); continue; }
      if (!faute && x.faux) { faute = true; await clic(x.faux); await J.pause(1500); await J.controle('aide'); }
      if (x.bon) await clic(x.bon); await J.pause(300);
    }
    await J.pause(1500); await J.controle('mission réussie'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 mission');
  }
};
