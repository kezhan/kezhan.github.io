// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, les paliers ; à 9 et 12 ans, « Accélérer et freiner » en entier,
// au doigt, avec une erreur voulue par défi. Les activités en entier, à toutes les tailles : outils/jouer.js.
'use strict';
var D = require('../dessins.js');
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden, n: document.querySelectorAll('.atelier').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-studio'] || [0, 0])[1]; }); };
var etat = function (J) { return J.eval(function () { var j = __studio.jeu, q = document.querySelector('.quadrille'), b = q && q.getBoundingClientRect(); return { ecran: document.body.dataset.ecran, k: j.k, fini: j.fini, fautes: j.fautes, d: j.d && { sens: j.d.sens, max: j.d.max, bon: j.d.bon, libres: j.d.libres }, v: j.S && j.S.v, b: b && [b.left, b.top, b.width / 160, b.height / 120] }; }); };
module.exports = {
  requete: 'graine=2',
  pret: function () { return !!window.__studio && Studio.ACT[9].length === 8 && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', tape = async function (s) { var b = await J.page.locator(s).first().boundingBox(); await J.page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); };
    await J.pause(400); await J.controle('accueil'); await J.clic('#age' + porte); await J.pause(600); await J.controle('ateliers');
    var c = await vu(J), e, x, i, k, avant; J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await tape('#plusFacile'); await J.pause(300); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile && c.n === 10, 'on redescend'); await tape('#plusDifficile'); await J.pause(300); J.verifie((await vu(J)).serie === '9', 'on remonte');
    await J.eval(function () { __studio.memo.fait[9] = ['calcul', 'expo']; document.querySelector('#plusFacile').click(); document.querySelector('#plusDifficile').click(); }); await J.pause(200);
    avant = await avis(J); await tape('.atelier[data-i="2"]');
    for (k = 0; k < 5; k++) {
      await J.pause(700); e = await etat(J); J.verifie(e.k === k && !!e.d.sens, 'défi ' + (k + 1) + ' attendu');
      if (k < 2) { await tape('#bas [data-a="ok"]'); await J.pause(900); x = await etat(J); J.verifie(x.fautes === k + 1 && !x.fini, 'faute non comptée'); await J.controle('elan faute ' + (k + 1)); e = await etat(J); }
      for (i of e.d.libres) { x = D.endroit(e.d.sens, e.d.max, e.d.bon.length, i, e.d.bon[i]); await J.page.touchscreen.tap(e.b[0] + x[0] * e.b[2], e.b[1] + x[1] * e.b[3]); await J.pause(150); }
      x = await etat(J); J.verifie(JSON.stringify(x.v) === JSON.stringify(e.d.bon), 'au doigt : ' + x.v + ' au lieu de ' + e.d.bon); if (!k) await J.controle('elan place');
      await tape('#bas [data-a="ok"]'); await J.pause(900); J.verifie((await etat(J)).fini, 'défi ' + (k + 1) + ' non réussi'); await tape('#bas [data-a="suite"]');
    }
    await J.pause(900); e = await etat(J); J.verifie(e.ecran === 'fete' && await avis(J) !== avant, 'l\'atelier fini change le niveau : ' + avant + ' → ' + await avis(J)); await J.controle('fete'); J.note('atelier fini, niveau ' + avant + ' → ' + await avis(J));
  }
};
