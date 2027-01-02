// Les cinq âges d'essai pour outils-jeux/ages.js : l'étape proposée, on descend à l'étoile et on monte à 5 ; à 9 ans, « Le baromètre » est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-meteo'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { var b = [].slice.call(document.querySelectorAll('#missions button')); return { m: +document.querySelector('.marche.ici').getAttribute('data-e'), n: document.querySelectorAll('.marche').length, missions: b.length, prochain: b.findIndex(function (x) { return x.classList.contains('ici'); }), c: Joueurs.difficulte() }; }); };
module.exports = {
  pret: function () { return !!window.METEO && !!METEO.ETAPES && !!document.documentElement.getAttribute('data-palier') && document.body.getAttribute('data-ecran') === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); });
    await J.pause(500); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(800); await J.controle('missions');
    var v = await vu(J), voulu = v.c < 6 ? 0 : v.c < 7 ? 1 : v.c < 8 ? 2 : v.c < 9 ? 3 : v.c < 10.5 ? 4 : 5;
    J.verifie(v.m === voulu && v.n === 6 && v.missions === 5 && v.prochain === 0, 'étape ' + v.m + ' au lieu de ' + voulu + ', mission ' + v.prochain); J.note('étape ' + (v.m || '★') + ' (niveau ' + v.c + ')');
    await J.clic('.marche[data-e="0"]'); await J.pause(700); J.verifie((await vu(J)).m === 0, 'on descend à l’étoile'); await J.controle('étape étoile');
    await J.clic('.marche[data-e="5"]'); await J.pause(700); J.verifie((await vu(J)).m === 5, 'on monte à l’étape 5'); await J.controle('étape 5');
    if (age !== 9) return;
    await J.clic('.marche[data-e="4"]'); await J.pause(700);
    var avant = await avis(J), n = await J.eval(function () { return METEO[9][0].manches.length; }); await J.clic('#missions button[data-m="0"]'); await J.pause(900);
    for (var k = 0; k < n; k++) {
      var m = await J.eval(function () { var m = METEO.enCours; return { bon: m.bon, faux: m.options.filter(function (o) { return o !== m.bon; })[0] }; });
      if (!k) { await J.clic('.opt[data-o="' + m.faux + '"]'); await J.pause(800); await J.controle('aide'); }
      await J.clic('.opt[data-o="' + m.bon + '"]'); await J.pause(1000); await J.controle('manche ' + (k + 1) + ' réussie'); await J.page.click('#continuer', { force: true }); await J.pause(900);
    }
    await J.controle('mission réussie'); var d = await avis(J) - avant; J.verifie(d === 1, d + ' avis au moteur pour 1 mission');
  }
};
