// Les cinq âges d'essai pour outils-jeux/ages.js : l'étape proposée, on descend à l'étoile et on monte à 5 ; à 9 ans, « Combien vont germer ? » est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-potager'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { var c = [].slice.call(document.querySelectorAll('.carre')); return { m: +document.querySelector('.marche.ici').dataset.m, n: document.querySelectorAll('.marche').length, carres: c.length, prochain: c.findIndex(function (z) { return z.classList.contains('prochain'); }) + 1, c: Joueurs.difficulte() }; }); };
module.exports = {
  pret: function () { return !!window.Potager && !!Potager.ETAPES && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); });
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('jardin');
    var v = await vu(J), voulu = v.c < 6 ? 0 : v.c < 7 ? 1 : v.c < 8 ? 2 : v.c < 9 ? 3 : v.c < 10.5 ? 4 : 5;
    J.verifie(v.m === voulu && v.n === 6 && v.prochain === 1, 'étape ' + v.m + ' au lieu de ' + voulu + ', mission ' + v.prochain); J.note('étape ' + (v.m || '★') + ' (niveau ' + v.c + ')');
    await J.clic('.marche[data-m="0"]'); await J.pause(600); v = await vu(J); J.verifie(v.m === 0 && v.carres === 8, 'on descend à l’étoile'); await J.controle('étape étoile');
    await J.clic('.marche[data-m="5"]'); await J.pause(600); J.verifie((await vu(J)).m === 5, 'on monte à l’étape 5'); await J.controle('étape 5');
    if (age !== 9) return;
    var avant = await avis(J), ecrire = async function (n) { for (var c of String(n)) await clic('.touche[data-t="' + c + '"]'); await clic('.touche[data-t="ok"]'); }; await clic('.carre[data-id="p9-germe"]'); await J.pause(800);
    for (var k = 0; k < 3; k++) {
      var rep = +await J.eval(function () { return document.querySelector('.table').dataset.rep; }); if (!k) { await J.controle('problème'); await ecrire(rep + 1); await J.pause(800); await J.controle('aide'); }
      await ecrire(rep); await J.pause(600); if (!k) await J.controle('réussi'); await clic('#calcul-suite'); await J.pause(600);
    }
    await J.pause(900); await J.controle('mission réussie'); var d = await avis(J) - avant; J.verifie(d === 1, d + ' avis au moteur pour 1 mission');
  }
};
