// Les cinq âges d'essai pour outils-jeux/ages.js : la série et les missions proposées ; à 9 ans, la première mission (deux recettes) est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-cuisine'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () {
  return { serie: document.body.dataset.serie, libres: document.querySelectorAll('.etape:not(.fermee)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.Chefs && !!Donnees.MISSIONS[9] && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    await J.pause(500); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(800); await J.controle('missions');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.libres + ' missions ouvertes');
    if (voulu !== '9') return;
    await J.clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J); await J.page.click('.etape[data-i="0"]', { force: true }); await J.pause(900);
    for (var n = 0; n < 2; n++) {
      if (!n) { await J.page.click('#valider', { force: true }); await J.pause(700); await J.controle('aide'); }
      var pas = await J.eval(function () { var k = Chefs.etat().k; return k.lignes.map(function (l) { return Math.round((l.q * k.vers / k.de - l.q) / l.pas); }); });
      for (var i = 0; i < pas.length; i++) for (var t = 0; t < Math.abs(pas[i]); t++) await J.page.click('.ligne[data-i="' + i + '"] .' + (pas[i] > 0 ? 'plus' : 'moins'), { force: true });
      await J.page.click('#valider', { force: true }); await J.pause(900); await J.controle('recette ' + (n + 1) + ' réussie'); await J.page.click('#suite', { force: true }); await J.pause(900);
    }
    await J.controle('mission réussie'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 mission');
  }
};
