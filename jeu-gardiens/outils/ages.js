// Les cinq âges d'essai pour outils-jeux/ages.js : l'étape proposée ; à 9 ans, « Les kilowattheures » est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-gardiens'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { m: Gardiens.etat().marche, c: Joueurs.difficulte(), libres: document.querySelectorAll('.mission').length }; }); };
module.exports = {
  pret: function () { return !!window.MISSIONS && !!MISSIONS.ETAPES && document.documentElement.classList.contains('pret') && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); });
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(800); await J.controle('carte');
    var c = await vu(J), voulu = c.c < 6 ? 0 : c.c < 7 ? 1 : c.c < 8 ? 2 : c.c < 9 ? 3 : c.c < 10.5 ? 4 : 5; J.verifie(c.m === voulu, 'étape ' + c.m + ' (attendue ' + voulu + ')'); J.note('étape ' + (c.m || '★') + ' (niveau ' + c.c + '), ' + c.libres + ' missions');
    if (age < 9) return;
    await clic('.marche[data-e="0"]'); await J.pause(700); J.verifie((await vu(J)).m === 0, 'on descend à l’étoile'); await J.controle('étoile'); await clic('.marche[data-e="4"]'); await J.pause(700); J.verifie((await vu(J)).m === 4, 'on remonte à l’étape 4');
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
