// Les cinq âges d'essai pour outils-jeux/ages.js : la série et la mission proposées ; à 9 et 12 ans, un relevé est joué avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-planetes'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: +document.body.dataset.serie, i: MissionPlanetes.etat().mission, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.MissionPlanetes && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9;
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('mission proposée');
    var c = await vu(J); J.verifie(c.serie === voulu, age + ' ans : série ' + c.serie + ' au lieu de ' + voulu); J.verifie(c.facile === (voulu > 4) && c.difficile === (voulu === 4), 'les boutons plus facile et plus difficile'); J.note('série ' + c.serie + ', mission ' + (c.i + 1));
    if (voulu !== 9) return;
    await J.clic('#plusFacile'); await J.pause(500); J.verifie((await vu(J)).serie === 7, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(500); J.verifie((await vu(J)).serie === 9, 'on remonte');
    // « Le poids des mondes », où l'on se trompe une fois : quatre questions, quatre avis
    await J.eval(function () { localStorage.setItem('planetes-progres', '{"9":9}'); }); await J.page.reload(); await J.attendre(module.exports.pret, null, 'le jeu', 9000);
    await J.clic('.age[data-age="7"]'); await J.pause(700); J.verifie((await vu(J)).i === 9, 'on reprend à la dixième mission');
    var avant = await avis(J);
    for (var i = 0; i < 4; i++) {
      var s = await J.eval(function () { return MissionPlanetes.sonde(); });
      if (!i) { await J.clic('#choix [data-v="' + s.faux[0] + '"]'); await J.pause(300); await J.controle('explication'); }
      await J.clic('#choix [data-v="' + s.bonne + '"]');
      await J.attendre(function (i) { var e = MissionPlanetes.etat(), x = MissionPlanetes.sonde(); return e.suivant || x && x.etape > i && !e.occupe; }, i, 'la suite', 20000);
    }
    await J.pause(1200); await J.controle('bravo');
    var v = await avis(J) - avant; J.verifie(v === 4, v + ' avis au moteur pour 4 questions');
  }
};
