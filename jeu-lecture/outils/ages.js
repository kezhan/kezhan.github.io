// Les cinq âges d'essai pour outils-jeux/ages.js : l'atelier et la machine proposés ; à 9 et 12 ans, deux machines du troisième atelier jouées jusqu'au bout, avec une erreur voulue.
'use strict';
var etat = function (J) { return J.eval(function () { var F = Fabrique.etat, e = F.exo; return { tour: F.tour || 0, k: e && e.k, bon: e && e.options ? e.options.findIndex(function (o) { return o.ok; }) : -1, nb: e && e.options ? e.options.length : 0, tuiles: e && e.tuiles, solution: e && e.solution, bacs: e && e.cartes && e.cartes.map(function (c) { return c.bac; }) }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-lecture'] || [0, 0])[1]; }); };
var carte = function (J) { return J.eval(function () { var p = document.querySelectorAll('.machine.prochaine'); return { serie: +document.body.dataset.serie, n: p.length === 1 ? +p[0].dataset.etape : -1, ferme: p.length === 1 && p[0].disabled, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
async function machine(J) {
  var avant = await avis(J), tour = -1, vues = 0, e, i;
  await J.eval(function () { document.querySelector('.machine.prochaine').click(); }); await J.pause(700); await J.controle('leçon'); await J.clic('#partir');
  for (;;) {
    await J.attendre(function (t) { var F = Fabrique.etat; return !document.querySelector('#fin').hidden || F.exo && !F.gele && F.tour > t; }, tour, 'la pièce suivante', 30000);
    if (await J.eval(function () { return !document.querySelector('#fin').hidden; })) break;
    e = await etat(J); tour = e.tour; vues++; if (vues > 30) { J.verifie(false, 'la machine ne finit pas'); return; }
    if (e.k === 'choix') {
      if (vues === 2) { await J.page.locator('[data-opt="' + (e.bon + 1) % e.nb + '"]').click(); await J.pause(300); J.verifie(await J.eval(function () { return document.querySelector('#bulle').dataset.ton === 'aide'; }), 'une erreur est expliquée'); await J.controle('aide'); await J.attendre(function () { return !Fabrique.etat.gele; }, null, 'le dégel', 9000); }
      await J.page.locator('[data-opt="' + e.bon + '"]').click();
    } else if (e.k === 'assemble') for (i = 0; i < e.solution.length; i++) await J.page.locator('[data-tuile="' + e.tuiles.indexOf(e.solution[i]) + '"]').click();
    else { for (i = 0; i < e.bacs.length; i++) await J.page.locator('[data-carte="' + i + '"] [data-bac="' + e.bacs[i] + '"]').click(); await J.clic('#ok'); }
  }
  await J.pause(900); await J.controle('fin'); var n = await avis(J) - avant; J.verifie(n >= vues - 2 && n <= vues, n + ' avis au moteur pour ' + vues + ' pièces');
}
module.exports = {
  requete: 'rapide',
  pret: function () { return !!window.Fabrique && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 4 : age < 9 ? 7 : 9;
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(500); await J.controle('plan');
    var c = await carte(J); J.verifie(c.serie === voulu, age + ' ans : atelier ' + c.serie + ' au lieu de ' + voulu); J.verifie(c.n >= 0 && !c.ferme, 'une machine et une seule est proposée'); J.verifie(c.facile === (voulu > 4) && c.difficile === (voulu === 4), 'les boutons plus facile et plus difficile'); J.note('atelier ' + c.serie + ', machine ' + (c.n + 1));
    if (voulu !== 9) { await J.eval(function () { document.querySelector('.machine.prochaine').click(); }); await J.pause(700); await J.clic('#partir'); await J.pause(900); await J.controle('première pièce'); return; }
    await J.clic('#plusFacile'); await J.pause(500); J.verifie((await carte(J)).serie === 7, 'on redescend'); await J.controle('atelier 7'); await J.clic('#plusDifficile'); await J.pause(500); J.verifie((await carte(J)).serie === 9, 'on remonte');
    await machine(J); await J.clic('#versPlan'); await J.pause(700); await J.controle('plan après'); await machine(J);
  }
};
