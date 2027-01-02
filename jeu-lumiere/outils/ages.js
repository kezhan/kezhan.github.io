// Les cinq âges d'essai pour outils-jeux/ages.js : l'étape proposée ; à 9 et 12 ans, on passe aussi par l'étoile ; à 9 ans, « Mélanger des lumières » est joué avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-lumiere'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { var e = Phare.etat(); return { m: e.marche, i: e.num, type: e.type, c: Joueurs.difficulte() }; }); };
module.exports = {
  pret: function () { return !!window.Defis && !!Defis.ETAPES && !!window.Phare && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); });
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('défi proposé');
    var v = await vu(J), voulu = v.c < 6 ? 0 : v.c < 7 ? 1 : v.c < 8 ? 2 : v.c < 9 ? 3 : v.c < 10.5 ? 4 : 5;
    J.verifie(v.m === voulu && v.i === 0, 'étape ' + v.m + ' (attendue ' + voulu + '), défi ' + (v.i + 1)); J.note('étape ' + (v.m || '★') + ' (niveau ' + v.c + ')');
    if (age < 9) return;
    await J.eval(function () { Phare.aller(0, 1); }); await J.pause(600); v = await vu(J); J.verifie(v.m === 0 && v.type === 'chercher', 'on descend à l’étoile'); await J.controle('étoile');
    if (age > 9) return;
    await J.eval(function () { Phare.aller(4, 2); }); await J.pause(700); J.verifie((await vu(J)).type === 'couleurs', 'étape 4, mélanger des lumières');
    var avant = await avis(J);
    for (var k = 0; k < 3; k++) {
      var j = await J.eval(function () { var b = Phare.scene().lire().juste; return { bon: b, faux: [].map.call(document.querySelectorAll('#choix [data-v]'), function (x) { return x.getAttribute('data-v'); }).filter(function (v) { return v !== b; })[0] }; });
      if (!k) { await J.clic('#choix [data-v="' + j.faux + '"]'); await J.pause(600); await J.controle('aide'); await J.clic('#compris'); await J.pause(500); }
      await J.clic('#choix [data-v="' + j.bon + '"]'); await J.pause(700); await J.controle('étape ' + (k + 1) + ' réussie'); if (k < 2) { await J.clic('#suite'); await J.pause(600); }
    }
    var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 défi');
  }
};
