// Les cinq âges d'essai pour outils-jeux/ages.js : la série et les missions proposées ; à 9 ans, « Trois façons de travailler » est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-metiers'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, libres: document.querySelectorAll('.pin:not(.ferme)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.Donnees && !!Donnees[9] && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('ville');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.libres + ' missions ouvertes');
    if (voulu !== '9') return;
    await J.clic('#plusFacile'); await J.pause(600); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(600); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J); await clic('.pin:nth-child(1)'); await J.pause(700);
    for (var t = 0, faute = false; t < 60; t++) {
      var e = await J.eval(function () {
        var s = Metiers.etat(), r = document.querySelector('#reponses'), n = document.querySelectorAll('.rail .place').length;
        return { ecran: s.ecran, type: s.type, fini: s.fini, rep: s.rep, bon: r.dataset.bon, pose: n - document.querySelectorAll('.tas .carte').length, n: n };
      });
      if (e.ecran === 'bravo') break;
      if (e.fini) { await J.controle('étape réussie'); await clic('#suivant'); await J.pause(500); continue; }
      if (e.type === 'tri') { if (!faute) { faute = true; await clic('.bac:not([data-bac="' + e.bon + '"])'); await J.pause(500); await J.controle('aide'); } await clic('.bac[data-bac="' + e.bon + '"]'); }
      else if (e.type === 'ordre') await clic(e.pose < e.n ? '.tas .carte[data-carte="' + e.pose + '"]' : '#verifier');
      else if (e.type === 'calcul') { for (var k = 0, r = String(e.rep); k < r.length; k++) await clic('.touche[data-touche="' + r[k] + '"]'); await clic('.touche.ok'); }
      else await clic('.option[data-bon]');
      await J.pause(350);
    }
    await J.pause(500); await J.controle('mission réussie'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 mission');
  }
};
