// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, les paliers ; à 9 et 12 ans, « Le point de fuite » en entier,
// au doigt, avec une erreur voulue par dessin. Les huit missions en entier, à toutes les tailles : outils/jouer.js.
'use strict';
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden, n: document.querySelectorAll('.fiche:not(.extra)').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-artistes'] || [0, 0])[1]; }); };
var etat = function (J) { return J.eval(function () { var e = __artistes.etat(), s = document.querySelector('#feuille .scene'), b = s && s.getBoundingClientRect(); return { tour: e.tour, fautes: e.fautes, reussi: e.reussi, d: e.def, b: b && [b.left, b.top, b.width, b.height] }; }); };
module.exports = {
  pret: function () { return !!window.__artistes && ARTISTES_DONNEES.serie('9', 0).length === 8 && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', T = J.page.touchscreen, tape = async function (s) { var b = await J.page.locator(s).first().boundingBox(); await T.tap(b.x + b.width / 2, b.y + b.height / 2); };
    await J.pause(900); await J.controle('accueil'); await J.clic('.badge[data-age="' + porte + '"]'); await J.pause(900); await J.controle('atelier');
    var c = await vu(J), k, e, x, avant, pt, cdp, a, b, i;
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4') && c.n === 8, 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    avant = await avis(J); await tape('.fiche'); await J.pause(700); await J.controle('fiche'); await tape('#feuille .gros.vert');
    cdp = await J.page.context().newCDPSession(J.page);
    for (k = 1; k < 3; k++) {
      await J.pause(900); e = await etat(J); J.verifie(e.d.type === 'regle' && e.d.plan === 'fuite', 'dessin ' + k + ' attendu');
      await tape('#feuille .verifier'); await J.pause(800); x = await etat(J); J.verifie(x.fautes === 1 && x.tour === e.tour, 'faute non comptée'); await J.controle('fuite faute ' + k); e = await etat(J);
      pt = function (p) { return { x: e.b[0] + p[0] / 400 * e.b[2], y: e.b[1] + p[1] / 300 * e.b[3] }; }; a = e.d.depart; b = e.d.bons[0];
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [pt(a)] });
      for (i = 1; i <= 8; i++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [pt([a[0] + (b[0] - a[0]) * i / 8, a[1] + (b[1] - a[1]) * i / 8])] });
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await J.pause(100);
      await tape('#feuille .verifier'); await J.pause(300); J.verifie(await J.eval(function () { return !!document.querySelector('.regleS.trouve'); }), 'point de fuite refusé'); await J.controle('fuite juste ' + k); await J.pause(2600);
    }
    e = await etat(J); J.verifie(e.reussi && await avis(J) !== avant, 'la mission réussie change le niveau : ' + avant + ' → ' + await avis(J)); await J.controle('reussi'); J.note('mission réussie, niveau ' + avant + ' → ' + await avis(J));
    await tape('#maison'); await J.pause(500); await tape('#plusFacile'); await J.pause(400); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await tape('#plusDifficile'); await J.pause(400); J.verifie((await vu(J)).serie === '9', 'on remonte');
  }
};
