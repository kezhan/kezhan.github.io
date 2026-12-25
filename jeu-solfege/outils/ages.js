// Les cinq âges d'essai pour outils-jeux/ages.js : la volière et l'étape proposées ; à 9 et 12 ans, une étape de la troisième volière jouée jusqu'au bout, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-solfege'] || [0, 0])[1]; }); };
var carte = function (J) { return J.eval(function () { var p = document.querySelectorAll('.etape.prochaine'); return { serie: +document.body.dataset.serie, i: p.length === 1 ? +p[0].dataset.i : -1, ferme: p.length === 1 && p[0].disabled, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
var libre = function (J) { return J.attendre(function () { var e = __essai; return !document.querySelector('#bravo').hidden || e.q && !e.verrou && !e.aide && !e.fini && performance.now() > e.calme; }, null, 'la question prête', 25000); };
async function entrer(J) { await J.eval(function () { document.querySelector('.etape.prochaine').click(); }); await J.pause(400); await J.controle('leçon'); await J.eval(function () { document.querySelector('#aideOk').click(); }); await J.pause(200); }
module.exports = {
  requete: 'essai',
  pret: function () { return !!window.__essai && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9;
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(500); await J.controle('chemin');
    var c = await carte(J); J.verifie(c.serie === voulu, age + ' ans : volière ' + c.serie + ' au lieu de ' + voulu); J.verifie(c.i >= 0 && !c.ferme, 'une étape et une seule est proposée'); J.verifie(c.facile === (voulu > 4) && c.difficile === (voulu === 4), 'les boutons plus facile et plus difficile'); J.note('volière ' + c.serie + ', étape ' + (c.i + 1));
    if (voulu !== 9) { await entrer(J); await J.controle('première question'); return; }
    await J.clic('#plusFacile'); await J.pause(500); J.verifie((await carte(J)).serie === 7, 'on redescend'); await J.controle('volière 7'); await J.clic('#plusDifficile'); await J.pause(500); J.verifie((await carte(J)).serie === 9, 'on remonte');
    await entrer(J); var avant = await avis(J), vues = 0, bon, erreur = false;
    for (;;) {
      await libre(J); if (await J.eval(function () { return !document.querySelector('#bravo').hidden; })) break;
      if (vues > 25) { J.verifie(false, 'l’étape ne finit pas'); return; }
      bon = await J.eval(function () { var s = __essai.q.sol; return s.carte === undefined ? null : String(s.carte); });
      if (bon === null) { J.note('étape au clavier ou à l’oreille : jouée par outils/jouer.js'); return; }
      if (vues === 2 && !erreur) {
        erreur = true; await J.eval(function (v) { [].filter.call(document.querySelectorAll('#reponses .carte'), function (b) { return b.dataset.v !== v; })[0].click(); }, bon); await J.pause(400);
        J.verifie(await J.eval(function () { return !document.querySelector('#aide').hidden; }), 'une erreur est expliquée'); await J.controle('aide'); await J.eval(function () { document.querySelector('#aideOk').click(); }); await J.pause(200); await libre(J);
      }
      await J.eval(function (v) { [].filter.call(document.querySelectorAll('#reponses .carte'), function (b) { return b.dataset.v === v; })[0].click(); }, bon); vues++; await J.pause(250);
    }
    await J.controle('bravo'); var n = await avis(J) - avant; J.verifie(n === vues, n + ' avis au moteur pour ' + vues + ' questions');
  }
};
