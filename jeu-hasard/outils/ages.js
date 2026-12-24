// Les cinq âges d'essai pour outils-jeux/ages.js : le stand proposé, puis des stands joués en entier (une erreur voulue sur deux défis).
'use strict';
var F = require('../donnees.js');
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(60); }
function etat(J) { return J.eval(function () { var e = window.Hasard.encours; return { d: e && e.d, S: e && e.S, k: e ? e.k : -1, petit: e && !!e.petit, age: e && e.age, ecran: document.body.dataset.ecran, cls: document.querySelector('#texte').className, texte: document.querySelector('#texte').textContent }; }); }
async function aide(J, n) { var e = await etat(J); J.verifie(e.cls === 'aide' && e.texte.length > 8, 'Pompon doit aider (' + n + ') : ' + e.texte); await J.controle(n + ' aide'); }
async function libre(J, n) { await J.attendre(function (v) { var S = window.Hasard.encours.S; return S.C.n >= v && !S.occupe; }, n, 'l’expérience se termine'); }
async function defi(J, d, n, erreur) {
  var S = F.resoudre(d), i, k;
  if (d.type === 'tri') for (i = 0; i < d.objets.length; i++) {
    if (!i && erreur) { await tape(J, '#scene [data-g="0"]'); await tape(J, '#scene .boite[data-z="' + (F.boiteDe(d, 0) + 1) % d.boites.length + '"]'); await aide(J, n); }
    await tape(J, '#scene [data-g="' + i + '"]'); await tape(J, '#scene .boite[data-z="' + F.boiteDe(d, i) + '"]');
  }
  if (d.type === 'peche') {
    for (i of F.aPecher(d)) await tape(J, '#scene .canard[data-i="' + i + '"]');
    await J.controle(n + ' panier'); k = F.aPecher(d).length; if (erreur && d.nombres) { await tape(J, '#bas [data-a="n"][data-i="' + d.nombres.filter(function (v) { return v !== k; })[0] + '"]'); await aide(J, n); }
    await tape(J, '#bas [data-a="n"][data-i="' + k + '"]');
  }
  if (d.type === 'tours') { for (i = 0; i < d.objets.length; i++) { await tape(J, '#scene [data-g="' + i + '"]'); await tape(J, '#scene .col[data-z="' + d.objets[i] + '"]'); } await J.controle(n + ' tours'); await tape(J, '#scene .col[data-i="' + d.bon + '"]'); }
  if (d.type === 'suite') for (i of d.trous) await tape(J, '#bas [data-a="opt"][data-i="' + d.options.indexOf(d.motif[i]) + '"]');
  if (d.type === 'graphe') { for (i = 0; i < d.cats.length; i++) if (d.style === 'barres') await tape(J, '#scene [data-a="case"][data-i="' + i + '-' + d.nb[i] + '"]'); else for (k = 0; k < S.h[i]; k++) await tape(J, '#scene [data-a="plus"][data-i="' + i + '"]'); await tape(J, '#bas [data-a="ok"]'); }
  if (d.type === 'fabrique') { if (erreur) { await tape(J, '#bas [data-a="ok"]'); await aide(J, n); } for (i of S.b) await tape(J, '#bas [data-a="met"][data-i="' + i + '"]'); await J.controle(n + ' plein'); await tape(J, '#bas [data-a="ok"]'); }
  if (d.type === 'arbre') for (i of S.fait) { await tape(J, '#scene [data-a="a"][data-i="' + i.split('-')[0] + '"]'); await tape(J, '#scene [data-a="b"][data-i="' + i.split('-')[1] + '"]'); await tape(J, '#bas [data-a="ajoute"]'); }
  if (d.type === 'qcm') {
    if (erreur) { await tape(J, '#jeu [data-a="o"][data-i="' + (d.bon ? 0 : 1) + '"]'); await aide(J, n); if ((await etat(J)).petit) J.verifie(await J.eval(function () { return document.querySelectorAll('.indice').length === 1; }), 'à trois ans, la bonne réponse s’éclaire tout de suite'); }
    await tape(J, '#jeu [data-a="o"][data-i="' + d.bon + '"]');
    if (d.exp) {
      J.verifie((await etat(J)).S.phase === 'exp', 'l’expérience commence (' + n + ')'); await J.controle(n + ' exp');
      k = 0; for (i of d.exp.lots) { k += i; await tape(J, i === 1 ? '#scene .appareil' : '#bas [data-a="lot"][data-i="' + i + '"]'); await libre(J, k); }
      await J.controle(n + ' bilan'); await tape(J, '#bas [data-a="suite"]');
    }
  }
}
async function stand(J, i) {
  await tape(J, '#stands .stand[data-i="' + i + '"]'); var petit = (await etat(J)).petit, nb = petit ? 3 : 5, k, e, n; if (J.age !== 3 || !i) J.verifie(petit === (J.age === 3), 'le niveau de départ suit l’âge');   // ensuite, le niveau suit l'enfant : ses réussites l'emmènent plus loin que trois ans
  for (k = 0; k < nb; k++) {
    await J.pause(500); e = await etat(J); n = 's' + (i + 1) + '.' + (k + 1) + '_' + e.d.type; J.verifie(e.k === k && e.petit === petit, 'défi attendu ' + (k + 1) + ', affiché ' + (e.k + 1)); if (!k) { var pts = await J.eval(function () { return document.querySelectorAll('#pts i').length; }); J.verifie(pts === nb, pts + ' défis au lieu de ' + nb); }
    await J.controle(n); await defi(J, e.d, n, J.age >= 9 || k === 0);
    await J.attendre(function (q) { return document.body.dataset.ecran === 'fete' || window.Hasard.encours.k !== q; }, k, 'la suite du défi ' + n, 20000);
  }
  await J.pause(700); await J.controle('fete' + (i + 1)); await J.clic('#versCarte'); await J.pause(500);
}
module.exports = {
  pret: function () { return !!window.Hasard && !!document.querySelector('#accueil .chef svg'); },
  partie: async function (J, age) {
    await J.controle('accueil'); await J.clic(age <= 5 ? '#age4' : '#age7'); await J.pause(600); await J.controle('stands');
    var c = await J.eval(function () { return { p: [].findIndex.call(document.querySelectorAll('.stand'), function (f) { return f.classList.contains('prochain'); }), premier: document.querySelector('.stand .nom').textContent, autre: !document.querySelector('#autrePage').hidden }; }), i;
    J.verifie(c.p === { 3: 0, 5: 5, 7: 2, 9: 0, 12: 8 }[age] && c.autre === age >= 9 && c.premier === F.ACT[age <= 5 ? 4 : age < 9 ? 7 : 9][0].nom, age + ' ans : ' + JSON.stringify(c)); J.note('stand ' + (c.p + 1));
    if (c.autre) { await J.clic('#autrePage'); await J.pause(500); await J.controle('premiers stands'); J.verifie(await J.eval(function () { return document.querySelector('.stand .nom').textContent; }) === F.ACT[7][0].nom, 'les premiers stands restent là'); await J.clic('#autrePage'); await J.pause(500); }
    for (i of { 3: [0, 1, 2, 3, 4, 5, 6, 7], 5: [5, 6], 7: [2, 3], 9: [0, 1, 2, 3, 4], 12: [8, 9, 5, 6, 7] }[age]) await stand(J, i);
    var m = await J.eval(function () { return JSON.parse(localStorage.getItem('hasard-v1')); }), clef = age <= 5 ? 4 : age < 9 ? 7 : 9; J.verifie(m.fait[clef].length === { 3: 8, 5: 2, 7: 2, 9: 5, 12: 5 }[age], 'réussites gardées : ' + JSON.stringify(m.fait));
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.controle('retour'); J.verifie((await J.eval(function (a) { return document.querySelector(a + ' .ou').textContent; }, age <= 5 ? '#age4' : '#age7')).indexOf(m.fait[clef].length + ' / ') === 0, 'le compte de l’accueil');
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
  }
};
