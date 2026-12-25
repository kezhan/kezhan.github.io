// Les cinq âges d'essai pour outils-jeux/ages.js : l'archipel et l'île proposés ; à 9 et 12 ans, une île est jouée jusqu'au trésor, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-tresor'] || [0, 0])[1]; }); };
var carte = function (J) { return J.eval(function () { var t = [].slice.call(document.querySelectorAll('.ileB')); return { serie: +document.body.dataset.serie, n: t.filter(function (b) { return b.classList.contains('prochaine'); }).length, i: t.findIndex(function (b) { return b.classList.contains('prochaine'); }), facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.Tresor && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9;
    await J.controle('accueil'); await J.clic('.badge[data-age="' + porte + '"]'); await J.pause(900); await J.controle('îles');
    var c = await carte(J); J.verifie(c.serie === voulu, age + ' ans : archipel ' + c.serie + ' au lieu de ' + voulu); J.verifie(c.n === 1, 'une île et une seule est proposée'); J.verifie(c.facile === (voulu > 4) && c.difficile === (voulu === 4), 'les boutons plus facile et plus difficile'); J.note('archipel ' + c.serie + ', île ' + (c.i + 1));
    if (voulu === 9) { await J.clic('#plusFacile'); await J.pause(700); J.verifie((await carte(J)).serie === 7, 'on redescend'); await J.controle('archipel 7'); await J.clic('#plusDifficile'); await J.pause(700); J.verifie((await carte(J)).serie === 9, 'on remonte'); }
    await J.eval(function () { document.querySelector('.ileB.prochaine').click(); }); await J.pause(600); await J.controle('première étape');
    if (voulu !== 9) return;
    var avant = await avis(J), q, i = c.i, n = await J.eval(function (i) { return TRESOR_DONNEES.missions[9][i].etapes.length; }, i);
    function repondre(bien) { return J.eval(function (bien) { var d = Tresor.encours.def, c; if (d.choix) document.querySelectorAll('#feuille .reponses button')[bien ? d.reponse : (d.reponse + 1) % d.choix.length].click(); else { c = d.cible.slice(); if (!bien) c[0] = c[0] ? c[0] - 1 : 1; document.querySelector('#feuille .c[data-x="' + c[0] + '"][data-y="' + c[1] + '"]').click(); } }, bien); }
    for (q = 0; q < n; q++) {
      await J.attendre(function (q) { return Tresor.encours.e === q && Tresor.encours.def; }, q, 'l’étape ' + (q + 1), 20000);
      if (q === 1) { await repondre(false); await J.pause(400); await J.controle('explication'); } await repondre(true);
    }
    await J.attendre(function () { return Tresor.encours.trouve; }, null, 'le trésor', 20000); await J.pause(900); await J.controle('trésor');
    var v = await avis(J) - avant; J.verifie(v === n, v + ' avis au moteur pour ' + n + ' étapes');
  }
};
