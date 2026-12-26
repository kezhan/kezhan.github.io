// Les cinq âges d'essai pour outils-jeux/ages.js : la série et les voyages proposés ; à 9 ans, « Ne rate pas le métro » est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-metro'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, libres: document.querySelectorAll('.mission:not(.ferme)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.Metro && !!Metro.jeu && !!Metro.MISSIONS[9] && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('#age' + porte); await J.pause(700); await J.controle('voyages');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.libres + ' voyages ouverts');
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J); await clic('.mission[data-i="0"]'); await J.pause(700);
    for (var t = 0, faute = false; t < 30; t++) {
      var e = await J.eval(function () { var j = Metro.jeu; return { ecran: document.body.dataset.ecran, fini: j.gagnee, rep: j.d && j.d.val }; });
      if (e.ecran === 'fete') break;
      if (e.fini) { await J.pause(500); await J.controle('défi réussi'); await clic('#suite'); await J.pause(600); continue; }
      if (!faute) { faute = true; await clic('[data-a="chiffre"][data-v="1"]'); await clic('[data-a="valider"]'); await J.pause(700); await J.controle('aide'); }
      for (var k = 0, r = String(e.rep); k < r.length; k++) { await clic('[data-a="chiffre"][data-v="' + r[k] + '"]'); await J.pause(80); }
      await clic('[data-a="valider"]'); await J.pause(500);
    }
    await J.pause(500); await J.controle('voyage réussi'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 voyage');
  }
};
