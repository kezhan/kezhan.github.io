// Les cinq âges d'essai pour outils-jeux/ages.js : la série et les missions ouvertes ; à 9 ans, « Racine, feuille ou fruit ? » est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-ferme'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, libres: document.querySelectorAll('.tuile:not(:disabled)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.Ferme && !!Missions[9] && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('missions');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.libres + ' missions ouvertes');
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J); await clic('.tuile[data-i="0"]'); await J.pause(700);
    for (var t = 0, faute = false; t < 60; t++) {
      var e = await J.eval(function () { return Ferme.etat(); });
      if (e.ecran === 'fin') break;
      if (e.attend || e.verrou) { if (await J.page.isVisible('#suite')) await J.page.click('#suite', { force: true, timeout: 1000 }).catch(function () {}); await J.pause(400); continue; }
      if (!faute) { faute = true; await clic('.bac:not([data-v="' + e.bon + '"])'); await J.pause(700); await J.controle('aide'); }
      await clic('.bac[data-v="' + e.bon + '"]'); await J.pause(400);
    }
    await J.pause(700); await J.controle('mission réussie'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 mission');
  }
};
