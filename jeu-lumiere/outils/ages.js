// Les cinq âges d'essai pour outils-jeux/ages.js : la série et le défi proposés ; à 9 et 12 ans, « Mélanger des lumières » est joué avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-lumiere'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { age: Phare.etat().age, i: Phare.etat().num, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.Defis && !!Defis['9'] && !!window.Phare && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('défi proposé');
    var c = await vu(J); J.verifie(c.age === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.age + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.age + ', défi ' + (c.i + 1));
    if (voulu !== '9') return;
    await J.clic('#plusFacile'); await J.pause(600); c = await vu(J); J.verifie(c.age === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(600); J.verifie((await vu(J)).age === '9', 'on remonte');
    if (age > 9) return;
    await J.eval(function () { localStorage.setItem('phare-lumiere', '{"fait":{"9":1}}'); }); await J.page.reload(); await J.attendre(module.exports.pret, null, 'le jeu', 9000);
    await J.clic('.age[data-age="7"]'); await J.pause(700); J.verifie((await vu(J)).i === 1, 'on reprend au deuxième défi');
    var avant = await avis(J);
    for (var k = 0; k < 3; k++) {
      var j = await J.eval(function () { var b = Phare.scene().lire().juste; return { bon: b, faux: [].map.call(document.querySelectorAll('#choix [data-v]'), function (x) { return x.getAttribute('data-v'); }).filter(function (v) { return v !== b; })[0] }; });
      if (!k) { await J.clic('#choix [data-v="' + j.faux + '"]'); await J.pause(600); await J.controle('aide'); await J.clic('#compris'); await J.pause(500); }
      await J.clic('#choix [data-v="' + j.bon + '"]'); await J.pause(700); await J.controle('étape ' + (k + 1) + ' réussie'); if (k < 2) { await J.clic('#suite'); await J.pause(600); }
    }
    var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 défi');
  }
};
