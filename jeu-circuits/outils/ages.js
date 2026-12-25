// Les cinq âges d'essai pour outils-jeux/ages.js : la série et le défi proposés ; à 9 et 12 ans, « Les deux à la fois » est joué avec une aide demandée.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-circuits'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { texte: document.querySelector('#num').textContent, i: [].findIndex.call(document.querySelectorAll('.lampion'), function (b) { return b.classList.contains('ici'); }), facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.Defis && !!Defis['9'] && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9;
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(400); await J.clic('#compris'); await J.pause(700); await J.controle('défi proposé');
    var c = await vu(J); J.verifie(c.facile === (voulu > 4) && c.difficile === (voulu === 4), 'série attendue ' + voulu + ' : boutons plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + voulu + ', défi ' + (c.i + 1));
    if (voulu !== 9) return;
    await J.clic('#plusFacile'); await J.pause(500); c = await vu(J); J.verifie(c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(500); J.verifie(!(await vu(J)).difficile, 'on remonte');
    if (age > 9) return;
    await J.eval(function () { localStorage.setItem('circuits-atelier', '{"prise":true,"fait":{"9":1}}'); }); await J.page.reload(); await J.attendre(module.exports.pret, null, 'le jeu', 9000);
    await J.clic('.age[data-age="7"]'); await J.pause(600); J.verifie((await vu(J)).i === 1, 'on reprend au deuxième défi');
    var avant = await avis(J); await J.clic('#coup-de-pouce'); await J.pause(400); await J.controle('aide');
    // les deux boutons sur le même chemin : on choisit la pièce puis le trou
    for (var k = 0; k < 2; k++) {
      var q = await J.eval(function (k) { var b = document.querySelector('.piece:not(.partie)[aria-label="un interrupteur"]').getBoundingClientRect(), t = document.querySelectorAll('#plateau .case .touche')[5 + k].getBoundingClientRect(); return [b.x + b.width / 2, b.y + b.height / 2, t.x + t.width / 2, t.y + t.height / 2]; }, k);
      await J.page.mouse.click(q[0], q[1]); await J.pause(200); await J.page.mouse.click(q[2], q[3]); await J.pause(500);
    }
    await J.attendre(function () { return !!document.querySelector('#suite'); }, null, 'le bravo', 20000); await J.pause(500); await J.controle('bravo');
    var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 défi');
  }
};
