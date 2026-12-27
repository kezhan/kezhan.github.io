// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, les paliers ; à 9 et 12 ans, « La maison d'angle » en entier,
// tracée au doigt, avec deux erreurs voulues. Les huit leçons en entier, à toutes les tailles : outils/jouer.js --age=9.
'use strict';
var T = require('../moteur.js');
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden, n: document.querySelectorAll('.lecon:not(.facon)').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-dessin'] || [0, 0])[1]; }); };
var etat = function (J) { return J.eval(function () { var A = __atelier, S = A.S(), f = document.getElementById('vif').getBoundingClientRect(), et = S && S.lecon.etapes[S.e], q = et && (et.q || 'trace'), d = S && S.phase === 'dessin'; return { mode: A.mode(), phase: S && S.phase, e: S && S.e, q: q, essais: S && S.essais, ratees: S && S.ratees, f: [f.left, f.top, f.width / 1000], c: d && (q === 'touche' ? [et.bon(S.J)] : q === 'ombre' ? et.hachures(S.J) : A.restantes().map(function (x) { return x.c.p || [x.c.pt]; })) }; }); };
module.exports = {
  pret: function () { return !!window.__atelier && Lecons[9].length === 14 && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', tape = async function (s) { await J.page.locator(s).first().scrollIntoViewIfNeeded(); var b = await J.page.locator(s).first().boundingBox(); await J.page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); };
    await J.pause(900); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('atelier');
    var c = await vu(J), k, s, x, avant, cdp, p, gen = {};
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu !== '9') && c.n === { 4: 15, 7: 13, 9: 10 }[voulu], 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    cdp = await J.page.context().newCDPSession(J.page);
    var trace = async function (pts, f) {
      var i, m = function (q) { return [{ x: f[0] + q[0] * f[2], y: f[1] + q[1] * f[2] }]; };
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: m(pts[0]) });
      for (i = 1; i < pts.length; i++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: m(pts[i]) });
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await J.pause(120);
    };
    avant = await avis(J); await tape('#lecons .lecon'); await J.pause(500);
    for (k = 0; k < 40; k++) {
      s = await etat(J); if (s.phase !== 'dessin') break;
      if (!gen[s.q] && s.q !== 'ombre') { gen[s.q] = 1; await trace(s.q === 'touche' ? [[500, 760]] : [[300, 700], [380, 620], [300, 560], [420, 520], [320, 480]], s.f); x = await etat(J); J.verifie(x.essais === s.essais + 1 && x.e === s.e, 'erreur non vue à une étape « ' + s.q + ' »'); await J.pause(400); await J.controle('aide ' + s.q); s = await etat(J); }
      p = s.q === 'ombre' ? T.reech(s.c.reduce(function (r, h, i) { return r.concat(i % 2 ? h.slice().reverse() : h); }, []), 24) : s.c[0].length > 1 ? T.reech(s.c[0], 24) : s.c[0].length ? s.c[0] : [s.c[0]];
      if (s.q === 'touche') p = [s.c[0]];
      await trace(p, s.f); if (s.e !== (await etat(J)).e && s.e % 3 === 1) { await J.pause(300); await J.controle('étape ' + (s.e + 2)); }
    }
    s = await etat(J); J.verifie(s.phase === 'couleur' && s.ratees === 2, 'fin du dessin : ' + s.phase + ', étape ' + s.e + ', ' + s.ratees + ' erreurs'); await J.controle('couleurs'); await tape('#vie'); await J.pause(900); s = await etat(J);
    J.verifie(s.mode === 'fin' && await avis(J) !== avant, 'la leçon réussie change le niveau : ' + avant + ' → ' + await avis(J)); await J.controle('fin'); J.note('leçon réussie, niveau ' + avant + ' → ' + await avis(J));
    await J.pause(6000); if (await J.page.locator('#versCarte').isVisible()) await tape('#versCarte'); else await tape('#maison'); await J.pause(500); await J.controle('retour'); await tape('#plusFacile'); await J.pause(400); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await tape('#plusDifficile'); await J.pause(400); J.verifie((await vu(J)).serie === '9', 'on remonte');
  }
};
