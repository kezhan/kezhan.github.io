// Les cinq âges d'essai pour outils-jeux/ages.js : ce que montre la vitrine, puis des recettes jouées en entier (avec des erreurs dès 9 ans).
'use strict';
async function tape(J, sel, n) { for (var i = 0; i < (n == null ? 1 : n); i++) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(40); } }
function etape(J) { return J.eval(function () { var P = Patisserie, x = P.encours; return { e: x.e, cible: P.cible(x.e) }; }); }
async function gestes(J, x, trop) {                 // les gestes justes, ou un cran de travers quand trop vaut 1
  var e = x.e, i, c;
  if (e.type === 'suite') for (i = 0; i < e.ordre.length; i++) { await tape(J, '.etal .ing[data-geste="' + e.ordre[i] + '"]'); await J.attendre(function (n) { return document.querySelectorAll('.suite li.ok').length >= n; }, i + 1, 'ingrédient posé'); }
  else if (e.type === 'pile') await tape(J, '.cmd .plus', e.modele + (e.rel === 'egal' ? 0 : e.rel === 'plus' ? 1 : -1));
  else if (e.type === 'bocal') await tape(J, '.bocal[data-geste="' + ((e.a > e.b) === (e.veut === 'plus') ? 'a' : 'b') + '"]');
  else if (e.type === 'partage') for (i = 0; i < e.n; i++) await tape(J, '.ami[data-cible="' + i % e.amis.length + '"] .tete');
  else if (e.type === 'couper' && e.pourTous) { await tape(J, '.couteau', e.amis.length - 1); for (i = 0; i < e.amis.length; i++) await tape(J, '.ami[data-cible="' + i + '"] .tete'); }
  else if (e.type === 'couper') { if (!e.fixe) await tape(J, '.couteau', e.den - 1); await tape(J, '.ami.moi .tete', (e.fixe || e.den) * e.num / e.den - (trop ? 1 : 0)); }
  else if (e.type === 'verser') await tape(J, '.verser', x.cible / e.pas - (trop ? 1 : 0));
  else if (e.type === 'unites') await tape(J, '.boite button.un', x.cible - (trop ? 1 : 0));
  else for (i = 0, c = x.cible - (trop ? 10 : 0); i < e.cuilleres.length; i++) { await tape(J, '.cu .plus[data-q="' + e.cuilleres[i] + '"]', Math.floor(c / e.cuilleres[i])); c %= e.cuilleres[i]; }
}
async function recette(J, i, faute) {
  await J.eval(function (i) { Patisserie.essai.lancer(i); }, i); await J.pause(400);
  for (var k = 0, n = await J.eval(function () { return document.querySelectorAll('#ou .pts i').length; }), x, nom, cloche; k < n; k++) {
    x = await etape(J); nom = 'r' + (i + 1) + '_' + (k + 1) + x.e.type; await J.controle(nom);
    if (faute) {
      await gestes(J, x, 1); await tape(J, '#pret'); await J.attendre(function () { var a = document.querySelector('#fiche .aide'); return a && !a.hidden; }, null, 'une aide'); await J.pause(900);
      if (k % 2) { await tape(J, '#pret'); await J.pause(900); }
      await J.controle(nom + ' aide');
      await tape(J, { couper: '.ami.moi .tete', verser: '.verser', unites: '.boite button.un', peser: '.cu .plus[data-q="10"]' }[x.e.type]);
    } else await gestes(J, x);
    cloche = await J.eval(function () { return !document.querySelector('#pret').hidden; }); if (cloche) { await J.controle(nom + ' fait'); await tape(J, '#pret'); }
    await J.attendre(function (k) { return document.body.dataset.ecran === 'fete' || document.querySelectorAll('#ou .pts i.ok').length > k; }, k, 'étape réussie (' + nom + ')', 9000); await J.pause(450);
  }
  await J.attendre(function () { return document.getElementById('fete').classList.contains('sorti'); }, null, 'le gâteau sort', 12000);
}
module.exports = {
  pret: function () { return !!window.Patisserie && !!Patisserie.essai && !!document.querySelector('#age7 .dessin svg'); },
  partie: async function (J, age) {
    await J.controle('accueil'); await J.clic(age <= 5 ? '#age4' : '#age7'); await J.pause(600); await J.controle('carte');
    var c = await J.eval(function () { return { i: +document.querySelector('.case.prochain').dataset.i, n: Patisserie.essai.liste().length, vus: document.querySelectorAll('.case').length, autre: !document.querySelector('#autrePage').hidden }; }), i;
    J.note('départ à la recette ' + (c.i + 1) + ' sur ' + c.n); J.verifie(c.i === { 3: 0, 5: 3, 7: 0, 9: 9, 12: 17 }[age] && c.n === (age >= 9 ? 20 : 10) && c.vus === 10 && c.autre === age >= 9, age + ' ans : vitrine ' + JSON.stringify(c));
    if (c.autre) { await J.clic('#autrePage'); await J.pause(400); await J.controle('autre page'); await J.clic('#autrePage'); await J.pause(300); }
    await tape(J, '.case.prochain'); await J.pause(400); await J.controle('premier');
    for (i of { 3: [0, 1, 2, 9], 5: [3], 7: [6], 9: [10, 11, 12, 13, 14], 12: [15, 16, 17, 18, 19] }[age]) await recette(J, i, age >= 9);
    await J.pause(900); await J.controle('fete');
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
  }
};
