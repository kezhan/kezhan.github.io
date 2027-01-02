// Les âges d'essai pour outils-jeux/ages.js : la marche et la machine proposées ; on monte et on descend d'une marche ; à partir de 8 ans, deux machines jouées jusqu'au bout, avec une erreur voulue.
'use strict';
var etat = function (J) { return J.eval(function () { var F = Fabrique.etat, e = F.exo; return { tour: F.tour || 0, k: e && e.k, rang: e && e.rang, bon: e && e.options ? e.options.findIndex(function (o) { return o.ok; }) : -1, nb: e && e.options ? e.options.length : 0, tuiles: e && e.tuiles, solution: e && e.solution, bacs: e && e.cartes && e.cartes.map(function (c) { return c.bac; }) }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-lecture'] || [0, 0])[1]; }); };
var carte = function (J) { return J.eval(function () { var p = document.querySelectorAll('.machine.prochaine'), i = document.querySelector('.marche.ici'); return { marche: i ? +i.dataset.m : -1, marches: document.querySelectorAll('.marche').length, n: p.length === 1 ? +p[0].dataset.etape : -1 }; }); };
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
    else if (e.k === 'muette') await J.page.locator('[data-lettre="' + e.rang + '"]').click();
    else { for (i = 0; i < e.bacs.length; i++) await J.page.locator('[data-carte="' + i + '"] [data-bac="' + e.bacs[i] + '"]').click(); await J.clic('#ok'); }
  }
  await J.pause(900); await J.controle('fin'); var n = await avis(J) - avant; J.verifie(n >= vues - 2 && n <= vues, n + ' avis au moteur pour ' + vues + ' pièces');
}
module.exports = {
  requete: 'rapide',
  pret: function () { return !!window.Fabrique && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? 0 : age < 7 ? 1 : age < 8 ? 2 : age < 9 ? 3 : age < 10.5 ? 4 : 5, c;
    await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(500); await J.controle('plan');
    c = await carte(J); J.verifie(c.marche === voulu, age + ' ans : marche ' + c.marche + ' au lieu de ' + voulu); J.verifie(c.n >= 0, 'une machine et une seule est proposée'); J.verifie(c.marches === 6, 'les six marches'); J.note('marche ' + c.marche + ', machine ' + (c.n + 1));
    if (voulu < 3) { await J.eval(function () { document.querySelector('.machine.prochaine').click(); }); await J.pause(700); await J.controle('leçon'); await J.clic('#partir'); await J.pause(900); await J.controle('première pièce'); await J.clic('#maison'); await J.pause(600); }
    else { await machine(J); await J.clic('#versPlan'); await J.pause(700); await J.controle('plan après'); await machine(J); await J.clic('#versPlan'); await J.pause(700); }
    var autre = voulu ? voulu - 1 : 1;      // plus bas (ou plus haut), et retour
    await J.clic('.marche[data-m="' + autre + '"]'); await J.pause(500); J.verifie((await carte(J)).marche === autre, 'on change de marche'); await J.controle('marche ' + autre); await J.clic('.marche[data-m="' + voulu + '"]'); await J.pause(500); J.verifie((await carte(J)).marche === voulu, 'on revient');
  }
};
