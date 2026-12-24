// Les cinq âges d'essai pour outils-jeux/ages.js : le numéro qui brille, puis des numéros joués au vrai rythme, avec des erreurs voulues.
'use strict';
var D = require('../donnees.js'); require('../petits.js'); require('../grands.js');
function net(t) { return String(t).replace(/\u2060/g, '').replace(/\u00a0/g, ' '); }
function etat(J) {
  return J.eval(function () { var e = window.__cirque.etat, q = e.q; return { ecran: e.ecran, k: e.k, n: e.resultats.length, verrou: e.verrou, id: e.mission && e.mission.id, bonne: q && q.bonne, nb: q && q.options.length, genre: q && q.item.k, aides: q && q.options.map(function (o) { return o.aide || q.aide; }), dire: q && (q.dire || q.consigne), fin: !document.querySelector('#bravo').hidden, aide: document.querySelector('#aide').textContent }; });
}
async function toucher(J, i) { await J.page.locator('#reponses button[data-i="' + i + '"]').tap({ force: true }); await J.pause(80); }
async function numero(J, id, i) {
  await J.page.locator('.affiche[data-i="' + i + '"]').tap(); await J.pause(700);
  var regle = D.REGLES[J.clef], n = 0, e, faute, f, dits;
  while (n < regle.total) {
    e = await etat(J); J.verifie(e.id === id && e.n === n && !e.verrou, 'question ' + (n + 1) + ' de ' + id + ' : ' + JSON.stringify([e.id, e.n, e.verrou]));
    var nom = id + ' ' + (n + 1) + ' ' + e.genre; await J.controle(nom);
    if (J.age === 3) { J.verifie(e.nb === 2, 'deux réponses seulement'); await J.pause(200); dits = [].concat(await J.dit()).map(net).join(' | '); J.verifie(dits.indexOf(net(e.dire).slice(0, 12)) >= 0, 'la question est dite : ' + e.dire + ' / ' + dits.slice(-200)); }
    faute = n === 0;
    if (faute) { f = (e.bonne + 1) % e.nb; await toucher(J, f); var a = net((await etat(J)).aide); J.verifie(a.indexOf(net(e.aides[f])) >= 0 && e.aides[f].length > 15, 'l’erreur est expliquée : ' + a); await J.controle(nom + ' aide'); }
    await toucher(J, e.bonne);
    if (faute) { await J.pause(200); await J.clic('#continuer'); }
    n++;
    await J.attendre(function (n) { var x = window.__cirque.etat; return !document.querySelector('#bravo').hidden || x.k === n + 1 && !x.verrou; }, n, 'la suite de ' + nom, 15000);
    await J.pause(450);
    if ((await etat(J)).fin) break;
  }
  J.verifie((await etat(J)).fin, id + ' se termine'); await J.pause(700); await J.controle(id + ' fin');
  J.verifie(await J.eval(function () { return document.querySelector('#bravo').className === 'gagne'; }), id + ' est réussi'); await J.clic('#versProgramme'); await J.pause(500);
}
module.exports = {
  pret: function () { return !!window.__cirque && !!document.querySelector('#heros svg'); },
  partie: async function (J, age) {
    J.clef = { 3: 3, 5: 4, 7: 7, 9: 9, 12: 9 }[age];
    var liste = D.MISSIONS[J.clef], porte = '.age[data-age="' + (age <= 5 ? 4 : 7) + '"]', c, x;
    await J.pause(400); await J.controle('accueil'); await J.clic(porte); await J.pause(600); await J.controle('programme');
    c = await J.eval(function () { return { i: +document.querySelector('.affiche.prochaine').dataset.i, n: document.querySelectorAll('.affiche').length, ouverts: document.querySelectorAll('.affiche:not(:disabled)').length, autre: !document.querySelector('#autrePage').hidden, titre: document.title }; });
    var attendu = { 3: 0, 5: 2, 7: 0, 9: 0, 12: 8 }[age];
    J.verifie(c.i === attendu && c.n === liste.length && c.ouverts === attendu + 1 && c.autre === age >= 9 && !/ans/.test(c.titre), age + ' ans : ' + JSON.stringify(c)); J.note('numéro ' + liste[c.i].id);
    if (c.autre) { await J.clic('#autrePage'); await J.pause(500); await J.controle('premiers numéros'); J.verifie(await J.eval(function () { return document.querySelectorAll('.affiche').length; }) === D.MISSIONS[7].length, 'les premiers numéros restent là'); await J.clic('#autrePage'); await J.pause(500); }
    var plan = { 3: [0, 1, 2, 3, 4, 5], 5: [2, 3], 7: [0, 1], 9: [0, 1, 2, 3], 12: [8, 9, 10, 11, 4, 5, 6, 7] }[age];
    for (x of plan) await numero(J, liste[x].id, x);
    var m = await J.eval(function () { return JSON.parse(localStorage.getItem('cirque-mots')); });
    plan.forEach(function (i) { J.verifie(m.faits[J.clef][liste[i].id] === 2 || m.faits[J.clef][liste[i].id] === 1, 'réussite gardée : ' + liste[i].id); });
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.pause(400); await J.clic(porte); await J.pause(600);
    J.verifie(await J.eval(function () { return document.querySelectorAll('.affiche.faite').length; }) === plan.length, 'après rechargement, les étoiles sont là'); await J.controle('retour');
  }
};
