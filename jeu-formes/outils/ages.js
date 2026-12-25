// Les cinq âges d'essai pour outils-jeux/ages.js : l'établi et le défi proposés ; à 9 et 12 ans, un défi à questions est joué jusqu'au bout, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-formes'] || [0, 0])[1]; }); };
var carte = function (J) { return J.eval(function () { var p = document.querySelectorAll('#etapes .ici'); return { serie: +document.body.dataset.serie, i: p.length === 1 ? +p[0].dataset.n : -1, ferme: p.length === 1 && p[0].disabled, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.Atelier && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9;
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(600); await J.controle('chemin');
    var c = await carte(J); J.verifie(c.serie === voulu, age + ' ans : établi ' + c.serie + ' au lieu de ' + voulu); J.verifie(c.i >= 0 && !c.ferme, 'un défi et un seul est proposé'); J.verifie(c.facile === (voulu > 4) && c.difficile === (voulu === 4), 'les boutons plus facile et plus difficile'); J.note('établi ' + c.serie + ', défi ' + (c.i + 1));
    if (voulu === 9) { await J.clic('#plusFacile'); await J.pause(600); J.verifie((await carte(J)).serie === 7, 'on redescend'); await J.controle('établi 7'); await J.clic('#plusDifficile'); await J.pause(600); J.verifie((await carte(J)).serie === 9, 'on remonte'); }
    await J.eval(function () { document.querySelector('#etapes .ici').click(); }); await J.pause(700); await J.controle('premier défi');
    if (voulu !== 9) return;
    var avant = await avis(J), q, b, n = await J.eval(function () { return Atelier.etat.defi.etapes.length; });
    for (q = 0; q < n; q++) {
      await J.attendre(function (q) { return Atelier.etat.q === q && !Atelier.etat.bloque; }, q, 'la question ' + (q + 1), 20000);
      b = await J.eval(function () { return Atelier.etat.etape.bonne; }); if (!b) { J.note('défi à tracer : joué par outils/jouer.js'); return; }
      if (q === 1) { await J.eval(function (b) { [].filter.call(document.querySelectorAll('#reponses button'), function (x) { return x.dataset.v !== b; })[0].click(); }, b); await J.pause(300); await J.controle('erreur'); await J.attendre(function () { return !Atelier.etat.bloque; }, null, 'la fin de l’explication', 20000); await J.controle('explication'); }
      await J.eval(function (b) { [].filter.call(document.querySelectorAll('#reponses button'), function (x) { return x.dataset.v === b; })[0].click(); }, b); await J.pause(200);
    }
    await J.attendre(function () { return !document.querySelector('#bravo').hidden; }, null, 'le carton', 20000); await J.pause(400); await J.controle('réussi');
    var v = await avis(J) - avant; J.verifie(v === n, v + ' avis au moteur pour ' + n + ' questions');
  }
};
