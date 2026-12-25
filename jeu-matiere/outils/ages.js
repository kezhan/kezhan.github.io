// Les cinq âges d'essai pour outils-jeux/ages.js : la série et l'expérience proposées ; à 9 ans, « Flotte ou coule ? Calcule ! » est jouée en entier.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-matiere'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { age: __labo.etat().age, libres: document.querySelectorAll('.exp:not(:disabled)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
// la flèche verte bat doucement : Playwright attendrait sans fin qu'elle s'arrête
var suite = function (J) { return J.page.click('#suite', { force: true }); };
module.exports = {
  pret: function () { return !!window.EXPERIENCES && !!EXPERIENCES[9] && !!window.__labo && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9;
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('menu');
    var c = await vu(J); J.verifie(c.age === voulu && c.facile === (voulu !== 4) && c.difficile === (voulu === 4), 'série ' + c.age + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.age + ', ' + c.libres + ' expériences ouvertes');
    if (voulu !== 9) return;
    await J.clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.age === 7 && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).age === 9, 'on remonte');
    if (age > 9) return;
    var avant = await avis(J); await J.clic('.exp[data-i="1"]'); await J.pause(900);
    for (var k = 0; k < 3; k++) {
      await J.controle('prévoir ' + (k + 1)); await J.clic('#choix .choix'); await J.pause(700);
      for (var n = 0; n < 6 && await J.eval(function () { return __labo.etat().phase === 'essayer' && !!__labo.geste()[0]; }); n++) {
        var p = await J.eval(function () { var g = __labo.geste()[0]; return [__labo.ecran(g.de), __labo.ecran(g.a)]; });
        await J.page.mouse.move(p[0][0], p[0][1]); await J.page.mouse.down(); await J.page.mouse.move(p[1][0], p[1][1], { steps: 12 }); await J.page.mouse.up(); await J.pause(500);
      }
      await J.attendre(function () { return __labo.etat().phase === 'expliquer'; }, null, 'l’explication', 15000); await J.pause(600); await J.controle('expliqué ' + (k + 1)); await suite(J); await J.pause(800);
    }
    await J.controle('conclure'); await J.clic('#choix [data-c="0"]'); await J.pause(700); await suite(J); await J.pause(1200); await J.controle('réussi');
    var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 expérience');
  }
};
