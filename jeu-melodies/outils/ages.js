// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, les paliers ; à 9 et 12 ans, la dictée avec une erreur voulue par manche.
// Les activités en entier, à toutes les tailles : outils/jouer.js.
'use strict';
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden, n: document.querySelectorAll('.mission').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-melodies'] || [0, 0])[1]; }); };
var etat = function (J) { return J.eval(function () { var j = JeuMelodies.jeu; return { ecran: document.body.dataset.ecran, i: j.i, bloque: j.bloque, erreurs: j.erreurs, d: j.bloque ? null : JeuMelodies.indice() }; }); };
module.exports = {
  requete: 'presse&graine=2',
  pret: function () { return !!window.JeuMelodies && Melodies.ACTIVITES[9].length === 8 && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', tape = async function (s) { var b = await J.page.locator(s).first().boundingBox(); await J.page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); };
    await J.pause(400); await J.controle('accueil'); await J.clic('#age' + porte); await J.pause(600); await J.controle('etabli');
    var c = await vu(J), e, k, faute = -1, avant; J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await tape('#plusFacile'); await J.pause(300); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile && c.n === 8, 'on redescend'); await tape('#plusDifficile'); await J.pause(300); J.verifie((await vu(J)).serie === '9', 'on remonte');
    avant = await avis(J); await J.eval(function () { document.querySelector('.mission[data-i="6"]').scrollIntoView({ block: 'center' }); }); await tape('.mission[data-i="6"]');
    for (k = 0; k < 90; k++) {
      await J.pause(500); e = await etat(J); if (e.ecran !== 'jeu') break; if (e.bloque || !e.d) continue;
      if (e.d.faux && faute !== e.i) { faute = e.i; for (var f of e.d.faux) { await tape(f); await J.pause(250); } await J.pause(900); var x = await etat(J); J.verifie(x.erreurs === e.erreurs + 1 && x.i === e.i, 'dictée fausse non signalée'); await J.controle('dictee faute ' + (e.i + 1)); await J.pause(3500); continue; }
      await tape(e.d.bon[0]);
    }
    J.verifie(e.ecran === 'fete' && await avis(J) !== avant, 'la dictée finie change le niveau : ' + avant + ' → ' + await avis(J)); await J.pause(800); await J.controle('fete'); J.note('dictée finie, niveau ' + avant + ' → ' + await avis(J));
  }
};
