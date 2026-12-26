// Les cinq âges d'essai pour outils-jeux/ages.js : la série et les activités ouvertes ; à 9 ans, « Au guichet » est joué en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-poste'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, libres: document.querySelectorAll('.mission:not(:disabled)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.PosteEssai && !!Poste.ACTIVITES[9] && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('#age' + porte); await J.pause(700); await J.controle('bureau');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.libres + ' activités ouvertes');
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J); await clic('.mission[data-i="1"]'); await J.pause(700);
    for (var t = 0, faute = false; t < 80; t++) {
      var x = await J.eval(function () { return PosteEssai.etat().ecran === 'fete' ? 'fini' : PosteEssai.indice(); });
      if (x === 'fini') break;
      if (!x) { await J.pause(400); continue; }
      if (!faute) { faute = true; for (var f of x.faux) await clic(f); await J.pause(700); await J.controle('aide'); }
      for (var b of x.bon) await clic(b);
      await J.pause(300);
    }
    await J.pause(700); await J.controle('activité réussie'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 activité');
  }
};
