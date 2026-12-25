// Les cinq âges d'essai pour outils-jeux/ages.js : la série et les missions proposées ; à 9 ans, une mission est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-microscope'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: String(Micro.etat().age), libres: document.querySelectorAll('.tuile:not(:disabled)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.Micro && !!Missions[9] && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    await J.pause(600); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(800); await J.controle('missions');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.libres + ' missions ouvertes');
    if (voulu !== '9') return;
    await J.clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J), e, k; await J.clic('.tuile[data-i="0"]'); await J.pause(700);
    for (k = 0; k < 14; k++) {
      e = await J.eval(function () { return Micro.etat(); }); if (e.ecran === 'fin') break;
      if (!k) { await J.clic('#scene .carte:not([data-v="' + e.bon + '"])'); await J.pause(600); await J.controle('aide'); }
      await J.clic('#scene .carte[data-v="' + e.bon + '"]'); await J.pause(800); await J.controle('manche ' + (k + 1) + ' réussie'); await J.page.click('#suite', { force: true }); await J.pause(700);
    }
    J.verifie((await J.eval(function () { return Micro.etat().ecran; })) === 'fin', 'la mission se termine'); await J.controle('mission réussie'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 mission');
  }
};
