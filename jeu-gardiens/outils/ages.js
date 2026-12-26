// Les cinq âges d'essai pour outils-jeux/ages.js : la série proposée ; à 9 ans, « Les kilowattheures » est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-gardiens'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, libres: document.querySelectorAll('.mission:not(.fermee)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.MISSIONS && !!MISSIONS[9] && document.documentElement.classList.contains('pret') && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(800); await J.controle('carte');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.libres + ' missions ouvertes');
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J); await clic('.mission[data-id="kwh"]'); await J.pause(700);
    for (var k = 0; k < 3; k++) {
      var r = await J.eval(function () { return document.querySelector('.calcul').dataset.r; });
      if (!k) { await clic('.pave [data-t="1"]'); for (var z = 0; z < 5; z++) await clic('.pave [data-t="0"]'); await clic('.pave [data-t="ok"]'); await J.pause(900); await J.controle('aide'); }
      for (var i = 0; i < r.length; i++) await clic('.pave [data-t="' + r[i] + '"]');
      await clic('.pave [data-t="ok"]'); await J.pause(800); await clic('.gros.suite'); await J.pause(500);
    }
    await J.pause(1500); await J.controle('mission réussie'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 mission');
  }
};
