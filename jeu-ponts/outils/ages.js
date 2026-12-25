// Les cinq âges d'essai pour outils-jeux/ages.js : la série et le chantier proposés ; à 9 et 12 ans, « Le poids mystère » est joué avec une erreur voulue à la question.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-ponts'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: +document.body.dataset.age, i: +(document.querySelector('#pierres .ici') || {}).textContent || 0, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  tolere: /pierres|tourne/i,
  pret: function () { return !!window.__ponts && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9;
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(900); await J.controle('carte');
    var c = await vu(J); J.verifie(c.serie === voulu, age + ' ans : série ' + c.serie + ' au lieu de ' + voulu); J.verifie(c.facile === (voulu > 4) && c.difficile === (voulu === 4), 'les boutons plus facile et plus difficile'); J.note('série ' + c.serie + ', chantier ' + c.i);
    if (voulu !== 9) return;
    await J.clic('#plusFacile'); await J.pause(500); J.verifie((await vu(J)).serie === 7, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(500); J.verifie((await vu(J)).serie === 9, 'on remonte');
    await J.eval(function () { localStorage.setItem('ponts-progres', '{"9":{"faits":[0,1]}}'); }); await J.page.reload(); await J.attendre(module.exports.pret, null, 'le jeu', 9000); await J.clic('.age[data-age="7"]'); await J.pause(600);
    await J.page.evaluate(function () { document.querySelectorAll('#pierres button')[2].click(); }); await J.pause(600); await J.controle('poids mystère');
    var avant = await avis(J);
    for (var i = 0; i < 2; i++) {
      var g = await J.eval(function (i) { var j = __ponts.jeu(), v = __ponts.etat().vue, q = j.poids[i], a = j.vers(j.niv.solution[i] * j.U, 7); return [v.ox + q.x * v.s, v.oy + (q.y + 14) * v.s, v.ox + a[0] * v.s, v.oy + (a[1] + 18) * v.s]; }, i);
      await J.page.mouse.move(g[0], g[1]); await J.page.mouse.down(); await J.page.mouse.move((g[0] + g[2]) / 2, (g[1] + g[3]) / 2, { steps: 4 }); await J.page.mouse.move(g[2], g[3], { steps: 4 }); await J.page.mouse.up(); await J.pause(300);
    }
    await J.clic('#tester'); await J.attendre(function () { return __ponts.etat().phase === 'question'; }, null, 'la question', 30000);
    await J.clic('#reponses button', 0); await J.pause(300); await J.controle('explication'); await J.clic('#reponses button', 1);
    await J.attendre(function () { return __ponts.etat().ecran === 'bravo'; }, null, 'le bravo', 40000); await J.pause(900); await J.controle('bravo');
    var v = await avis(J) - avant; J.verifie(v === 2, v + ' avis au moteur pour un équilibre et une question');
  }
};
