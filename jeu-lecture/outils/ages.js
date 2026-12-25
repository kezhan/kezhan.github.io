// Les cinq âges d'essai pour outils-jeux/ages.js : la machine qui bouge, puis des machines jouées au vrai rythme, avec des erreurs voulues.
'use strict';
var L = require('../donnees.js'); require('../petits.js'); require('../grands.js');
function net(t) { return String(t).replace(/\u00a0/g, ' '); }
function etat(J) {
  return J.eval(function () {
    var F = window.Fabrique.etat, e = F.exo; return { age: F.age, n: F.n, tour: F.tour, score: F.score, but: F.but, gele: F.gele, fin: !document.querySelector('#fin').hidden, lecon: !document.querySelector('#lecon').hidden, texte: document.querySelector('#texte').textContent, ton: document.querySelector('#bulle').dataset.ton,
      exo: e && { id: e.id, k: e.k, dit: e.dit, n: e.n, genre: e.genre, solution: e.solution, tuiles: e.tuiles, rang: e.rang, bacs: e.cartes && e.cartes.map(function (c) { return c.bac; }), ok: e.options ? e.options.findIndex(function (o) { return o.ok; }) : -1, nb: e.options ? e.options.length : 0, aides: e.options && e.options.map(function (o) { return o.ok ? '' : window.Lecture.affiche(e.aide(o.v, o)); }) } };
  });
}
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(90); }
function degele(J) { return J.attendre(function () { return !window.Fabrique.etat.gele; }, null, 'le tapis se débloque', 20000); }
async function repondre(J, x) {
  var i;
  if (x.k === 'choix') await tape(J, '.caisse[data-opt="' + x.ok + '"]');
  if (x.k === 'compte') { for (i = 0; i < x.n; i++) await tape(J, '#tambour'); await tape(J, '#ok'); }
  if (x.k === 'assemble') for (i of x.solution) await tape(J, '.caisse[data-tuile="' + x.tuiles.findIndex(function (t, k) { return t === i && x.solution.indexOf(t) >= 0; }) + '"]:not(.partie)');
  if (x.k === 'muette') await tape(J, '.caisse[data-lettre="' + x.rang + '"]');
}
// chaque caisse est entière à l'écran et ne recouvre pas la consigne
async function place(J, nom) {
  var mal = await J.eval(function () {
    var b = document.querySelector('#bulle').getBoundingClientRect();
    return [].filter.call(document.querySelectorAll('.caisse'), function (c) { var r = c.getBoundingClientRect(); return r.top < b.bottom - 1 || r.left < -1 || r.right > innerWidth + 1 || r.bottom > innerHeight + 1; }).length;
  });
  J.verifie(mal === 0, nom + ' : ' + mal + ' caisse(s) hors de leur place');
}
async function machine(J, n) {
  var et = L.ETAPES[J.clef][n], e, x, f, a, dits, coups = 0, nom;
  await tape(J, '.machine[data-etape="' + n + '"]'); await J.pause(700); await J.controle('leçon ' + (n + 1)); await J.clic('#partir');
  while (coups < 20) {
    await degele(J); await J.pause(450); e = await etat(J); x = e.exo; nom = 'm' + (n + 1) + '.' + (coups + 1);
    J.verifie(e.age === J.clef && e.n === n && x, 'la pièce attendue ' + nom); if (coups < 4 || J.age >= 9) await J.controle(nom); await place(J, nom);
    if (J.age === 3) { J.verifie(x.nb === 2, 'deux réponses seulement'); dits = [].concat(await J.dit()).map(net).join(' | '); J.verifie(dits.indexOf(net(x.dit).slice(0, 14)) >= 0, 'la question est dite : ' + x.dit); }
    if (coups === 0 && x.k === 'choix') {
      f = (x.ok + 1) % x.nb; await tape(J, '.caisse[data-opt="' + f + '"]'); a = net((await etat(J)).texte); J.verifie(a === net(x.aides[f]) && a.length > 15, 'l’erreur est expliquée : ' + a); await J.pause(500); await J.controle(nom + ' aide'); await place(J, nom + ' aide'); await degele(J);
    }
    await repondre(J, x); await J.pause(700); await J.controle(nom + ' réussite'); coups++;
    await J.attendre(function (t) { var y = window.Fabrique.etat; return !document.querySelector('#fin').hidden || !document.querySelector('#lecon').hidden || y.tour !== t; }, e.tour, 'la suite de ' + nom, 25000);
    if ((await etat(J)).fin) break;
  }
  J.verifie((await etat(J)).fin, et.titre + ' se termine'); if (J.age === 3) J.verifie(coups === et.but + 1, 'trois pièces, et celle qui était ratée : ' + coups);
  await J.pause(900); await J.controle('fin ' + (n + 1)); await J.clic('#versPlan'); await J.pause(600);
}
module.exports = {
  pret: function () { return !!window.Fabrique && !!document.querySelector('#hRivette svg'); },
  partie: async function (J, age) {
    J.clef = { 3: 3, 5: 4, 7: 7, 9: 9, 12: 9 }[age];
    var liste = L.ETAPES[J.clef], porte = '.age[data-age="' + (age <= 5 ? 4 : 7) + '"]', n, c, m;
    await J.pause(400); await J.controle('accueil'); await J.clic(porte); await J.pause(700); await J.controle('plan');
    c = await J.eval(function () { return { i: +document.querySelector('.machine.prochaine').dataset.etape, n: document.querySelectorAll('.machine').length, ouvertes: document.querySelectorAll('.machine:not(:disabled)').length, autre: !document.querySelector('#autreAge').hidden, haut: document.querySelector('#planSur').textContent }; });
    // attendu, d'après la table des âges : les machines qui s'apprennent au moins un an avant l'âge du joueur sont ouvertes
    var ages = L.AGES[J.clef] || [], attendu = 0; while (attendu < ages.length - 1 && ages[attendu] <= age - 1) attendu++;
    J.verifie(c.i === attendu && c.n === liste.length && c.ouvertes === attendu + 1 && c.autre === age >= 9 && !/ ans/.test(c.haut), age + ' ans : ' + JSON.stringify(c)); J.note('machine ' + (c.i + 1));
    if (c.autre) { await J.clic('#autreAge'); await J.pause(600); await J.controle('premières machines'); J.verifie(await J.eval(function () { return window.Fabrique.etat.age; }) === 7, 'les premières machines restent là'); await J.clic('#autreAge'); await J.pause(600); }
    var plan = { 3: [0, 1, 2, 3, 4, 5], 5: [attendu], 7: [attendu], 9: [0, 1, 2, 3, 4], 12: [9, 10, 5, 6, 7, 8] }[age];
    for (n of plan) await machine(J, n);
    m = await J.eval(function () { return JSON.parse(localStorage.getItem('fabrique-syllabes')); });
    plan.forEach(function (i) { J.verifie(m.fait[J.clef][liste[i].memo] === true, 'réussite gardée : ' + liste[i].titre); });
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.pause(500); await J.clic(porte); await J.pause(700);
    J.verifie(await J.eval(function () { return document.querySelectorAll('.machine.faite').length; }) === plan.length, 'après rechargement, les étoiles sont là'); await J.controle('retour');
  }
};
