// Les cinq âges d'essai pour outils-jeux/ages.js : la série proposée ; à 9 ans, « Le cœur et le souffle en calculs » est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-corps'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { var c = [].slice.call(document.querySelectorAll('.mission')); return { serie: document.body.dataset.serie, prochain: c.findIndex(function (z) { return z.classList.contains('prochaine'); }) + 1, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.JeuCorps && JeuCorps.missions(9).length === 10 && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('carte');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', la flèche montre la mission ' + c.prochain);
    if (voulu !== '9') return;
    await J.clic('#plusFacile'); await J.pause(600); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(600); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J), sonde = function () { return J.eval(function () { return JeuCorps.sonde(); }); }, touche = async function (s, t) { var q = await J.eval(function (p) { return JeuCorps.ecran(p[0], p[1]); }, s.touches[t]); await J.page.mouse.click(q[0], q[1]); await J.pause(60); };
    var ecrire = async function (s, n) { for (var c of String(n)) await touche(s, c); await touche(s, 'ok'); }; await clic('.mission[data-i="8"]'); await J.pause(800);
    for (var k = 0; k < 3; k++) {
      var s = await sonde(); if (!k) { await ecrire(s, s.rep + 1); await J.pause(800); await J.controle('aide'); }
      await ecrire(s, s.rep); await J.pause(600); if (!k) await J.controle('réussi');
      await J.attendre(function (r) { return JeuCorps.etat().bravo || !JeuCorps.sonde().bloque && JeuCorps.sonde().reste < r; }, s.reste, 'la suite');
    }
    await J.pause(900); await J.controle('mission réussie'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 mission');
  }
};
