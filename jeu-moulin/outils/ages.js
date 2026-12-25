// Les cinq âges d'essai pour outils-jeux/ages.js : le sac qui brille, puis des sacs moulus au vrai rythme, avec des erreurs voulues.
'use strict';
var M = require('../donnees.js'), P = require('../petits.js'), G = require('../grands.js');
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(60); }
function etat(J) { return J.eval(function () { var e = window.Moulin.encours; return { i: e ? e.i : -1, n: e && e.n, niv: e && e.niv, act: e && e.act, gagne: e && e.gagne, fautes: e && e.fautes, fin: !document.querySelector('#fin').hidden, q: e && JSON.parse(JSON.stringify(e.q)), texte: document.querySelector('#consigne-txt').textContent.replace(/\u2060/g, '').replace(/\u00a0/g, ' ') }; }); }
async function piece(J, texte) {
  var j = await J.eval(function (t) { var p = [].filter.call(document.querySelectorAll('#pieces .piece:not(.posee)'), function (x) { return x.textContent === t; })[0]; return p ? p.dataset.j : ''; }, texte);
  J.verifie(j !== '', 'la pièce « ' + texte + ' » est là'); await tape(J, '.piece[data-j="' + j + '"]');
}
async function question(J, e, n, erreur) {
  var q = e.q, i, t;
  if (q.t === 'images') {
    if (erreur) {
      await tape(J, '.choix[data-k="' + q.choix.filter(function (k) { return k !== q.bon; })[0] + '"]'); t = (await etat(J)).texte;
      J.verifie(q.genre !== 'petit' || t === [].concat(q.non)[0] && await J.eval(function () { return document.querySelectorAll('.choix.aide').length === 1; }), 'une erreur explique et éclaire la bonne image (' + n + ') : ' + t); await J.controle(n + ' aide'); await J.pause(700);
    }
    await tape(J, '.choix[data-k="' + q.bon + '"]');
  }
  if (q.t === 'chasse') for (i of q.bons) await tape(J, '.choix[data-k="' + i + '"]');
  if (q.t === 'tape') { for (i = 0; i < q.n; i++) await tape(J, '#tambour'); await tape(J, '#valider'); }
  if (q.t === 'qcm') {
    if (erreur) { i = q.choix.findIndex(function (c) { return c !== q.bon; }); await tape(J, '.tuile[data-i="' + i + '"]'); t = (await etat(J)).texte; J.verifie(q.forme !== 'grand' || t === q.pq[q.choix[i]], 'l’erreur est expliquée (' + n + ') : ' + t); await J.controle(n + ' aide'); await J.pause(700); }
    await tape(J, '.tuile[data-i="' + q.choix.indexOf(q.bon) + '"]');
  }
  if (q.t === 'ordre') {
    if (erreur) {
      var faux = q.solution.slice(); if (q.forme === 'morceaux') faux[0] = q.pieces.filter(function (p) { return q.solution.indexOf(p) < 0; })[0]; else faux.reverse();
      for (i of faux) await piece(J, i); await J.attendre(function (v) { return document.querySelector('#consigne-txt').textContent.replace(/\u2060/g, '').replace(/\u00a0/g, ' ') !== v; }, e.texte, 'une aide'); t = (await etat(J)).texte; J.verifie(/vient avant|veut dire|Pas|Presque/.test(t), 'l’erreur est expliquée (' + n + ') : ' + t); await J.controle(n + ' aide');
      await J.attendre(function () { return !document.querySelector('.case.faux'); }, null, 'les cases se vident'); await J.pause(100);
    }
    var vides = await J.eval(function () { return [].map.call(document.querySelectorAll('.case'), function (c) { return !c.classList.contains('verrou'); }); });
    for (i = 0; i < q.solution.length; i++) if (vides[i]) await piece(J, q.solution[i]);
  }
}
async function sac(J, id, niveaux) {
  await tape(J, '.sac[data-id="' + id + '"]');
  for (var niv = 1; niv <= niveaux; niv++) {
    for (var k = 0; k < (J.age === 3 ? 3 : J.age === 5 ? 5 : 6); k++) {
      await J.pause(450); var e = await etat(J), n = id + niv + '.' + (k + 1); J.verifie(e.act === id && e.i === k && e.niv === niv, 'question attendue ' + n + ', reçue ' + e.act + e.niv + '.' + (e.i + 1)); await J.controle(n);
      await question(J, e, n, k % 2 === 0);
      await J.attendre(function (q) { var x = window.Moulin.encours; return !!document.querySelector('#continuer') || !document.querySelector('#fin').hidden || x.i !== q; }, k, 'la suite de ' + n, 25000);
      if (await J.eval(function () { return !!document.querySelector('#continuer'); })) { await J.pause(400); J.verifie(J.age < 9 || (await etat(J)).texte.indexOf(e.q.regle) >= 0, 'la règle est dite (' + n + ')'); await J.controle(n + ' règle'); await tape(J, '#continuer'); }
    }
    await J.attendre(function () { return !document.querySelector('#fin').hidden; }, null, 'la fin du niveau'); await J.pause(1100); await J.controle(id + niv + ' fin'); await J.clic(niv < niveaux ? '#fin-suite' : '#fin-carte');
  }
  await J.pause(400);
}
module.exports = {
  pret: function () { return !!window.Moulin && !!document.querySelector('#vedette svg'); },
  partie: async function (J, age) {
    var clef = { 3: 3, 5: 4, 7: 7, 9: 9, 12: 9 }[age], sacs = age === 3 ? P.sacs : age >= 9 ? G.sacs : M.activites[clef], porte = '.age[data-age="' + (age <= 5 ? 4 : 7) + '"]', s;
    await J.controle('accueil'); await J.clic(porte); await J.pause(600); await J.controle('carte');
    var c = await J.eval(function () { return { p: document.querySelector('.sac.prochain').dataset.id, ids: [].map.call(document.querySelectorAll('.sac'), function (x) { return x.dataset.id; }).join(), autre: !document.querySelector('#autrePage').hidden }; });
    J.verifie(c.p === sacs[{ 3: 0, 5: 3, 7: 2, 9: 0, 12: 7 }[age]].id && c.ids === sacs.map(function (a) { return a.id; }).join() && c.autre === age >= 9, age + ' ans : ' + JSON.stringify(c)); J.note('sac ' + c.p);
    if (c.autre) { await J.clic('#autrePage'); await J.pause(500); await J.controle('premiers sacs'); J.verifie(await J.eval(function () { return document.querySelector('.sac').dataset.id; }) === M.activites[7][0].id, 'les premiers sacs restent là'); await J.clic('#autrePage'); await J.pause(500); }
    var plan = { 3: [['ecoute', 3], ['bruits', 1], ['moud', 1], ['echo', 1], ['tete', 1], ['long', 1]], 5: [['debut', 1], ['son', 1]], 7: [['genre', 1], ['pluriel', 1]], 9: [['dico', 3], ['morceaux', 3], ['homo', 2], ['contraire', 1]], 12: [['voyage', 3], ['presque', 1], ['racine', 3], ['figure', 3], ['nuance', 3]] }[age];
    for (s of plan) await sac(J, s[0], s[1]);
    await J.clic('#btn-etal'); await J.pause(500); await J.controle('étal'); await J.clic('#fermer-etal');
    var m = await J.eval(function () { return JSON.parse(localStorage.getItem('jeu-moulin-v1')); }); plan.forEach(function (x) { J.verifie(m.niv[clef][x[0]] === x[1], 'réussite gardée : ' + x[0] + ' ' + JSON.stringify(m.niv)); });
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic(porte); await J.pause(400); J.verifie(await J.eval(function () { return document.querySelectorAll('.sac-pain').length; }) === plan.length, 'après rechargement, les pains sont là'); await J.controle('retour');
  }
};
