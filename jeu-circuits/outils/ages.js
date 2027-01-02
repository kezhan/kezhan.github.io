// Les cinq âges d'essai pour outils-jeux/ages.js : l'étape et le défi proposés ; à 9 et 12 ans, « Les deux à la fois » est joué avec une aide demandée.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-circuits'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { texte: document.querySelector('#num').textContent, i: [].findIndex.call(document.querySelectorAll('.lampion'), function (b) { return b.classList.contains('ici'); }), m: +document.querySelector('.marche.ici').dataset.m, n: document.querySelectorAll('.marche').length, c: Joueurs.difficulte() }; }); };
module.exports = {
  pret: function () { return !!window.Defis && !!Defis.ETAPES && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); });
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(400); await J.clic('#compris'); await J.pause(700); await J.controle('défi proposé');
    var v = await vu(J), voulu = v.c < 6 ? 0 : v.c < 7 ? 1 : v.c < 8 ? 2 : v.c < 9 ? 3 : v.c < 10.5 ? 4 : 5;
    J.verifie(v.m === voulu && v.n === 6 && v.i === 0, 'étape ' + v.m + ' au lieu de ' + voulu + ', défi ' + (v.i + 1)); J.note('étape ' + (v.m || '★') + ' (niveau ' + v.c + ')');
    if (age < 9) return;
    await J.clic('.marche[data-m="0"]'); await J.pause(500); await J.controle('étape étoile'); J.verifie((await vu(J)).m === 0, 'on redescend'); await J.clic('.marche[data-m="5"]'); await J.pause(500); J.verifie((await vu(J)).m === 5, 'on remonte');
    var avant = await avis(J); await J.clic('#coup-de-pouce'); await J.pause(400); await J.controle('aide');
    // les deux boutons sur le même chemin : on choisit la pièce puis le trou
    for (var k = 0; k < 2; k++) {
      var q = await J.eval(function (k) { var b = document.querySelector('.piece:not(.partie)[aria-label="un interrupteur"]').getBoundingClientRect(), t = document.querySelectorAll('#plateau .case .touche')[5 + k].getBoundingClientRect(); return [b.x + b.width / 2, b.y + b.height / 2, t.x + t.width / 2, t.y + t.height / 2]; }, k);
      await J.page.mouse.click(q[0], q[1]); await J.pause(200); await J.page.mouse.click(q[2], q[3]); await J.pause(500);
    }
    await J.attendre(function () { return !!document.querySelector('#suite'); }, null, 'le bravo', 20000); await J.pause(500); await J.controle('bravo');
    var d = await avis(J) - avant; J.verifie(d === 1, d + ' avis au moteur pour 1 défi');
  }
};
