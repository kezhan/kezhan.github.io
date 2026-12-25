// Les cinq âges d'essai pour outils-jeux/ages.js : la série et les missions proposées ; à 9 ans, « Le baromètre » est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-meteo'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () {
  var b = document.querySelector('#missions button'), t = b && b.getAttribute('aria-label'), s = ['4', '7', '9'].filter(function (a) { return t && t.indexOf(METEO[a][0].titre) >= 0; })[0];
  return { serie: s, libres: document.querySelectorAll('#missions button:not(:disabled)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.METEO && !!METEO[9] && !!document.documentElement.getAttribute('data-palier') && document.body.getAttribute('data-ecran') === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    await J.pause(500); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(800); await J.controle('missions');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.libres + ' missions ouvertes');
    if (voulu !== '9') return;
    await J.clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J), n = await J.eval(function () { return METEO[9][0].manches.length; }); await J.clic('#missions button[data-m="0"]'); await J.pause(900);
    for (var k = 0; k < n; k++) {
      var m = await J.eval(function () { var m = METEO.enCours; return { bon: m.bon, faux: m.options.filter(function (o) { return o !== m.bon; })[0] }; });
      if (!k) { await J.clic('.opt[data-o="' + m.faux + '"]'); await J.pause(800); await J.controle('aide'); }
      await J.clic('.opt[data-o="' + m.bon + '"]'); await J.pause(1000); await J.controle('manche ' + (k + 1) + ' réussie'); await J.page.click('#continuer', { force: true }); await J.pause(900);
    }
    await J.controle('mission réussie'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 mission');
  }
};
