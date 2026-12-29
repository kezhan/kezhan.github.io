// Les cinq âges d'essai pour outils-jeux/ages.js : l'étape proposée, puis des étapes jouées au doigt, avec une erreur voulue sur trois.
'use strict';
var M = require('../petits.js'); require('../grands.js');
function etat(J) { return J.eval(function () { return window.JeuFrance.etat(); }); }
async function toucher(J, id) {
  if (await J.eval(function (i) { return !!document.querySelector('#choix button[data-id="' + i + '"]'); }, id)) return J.page.locator('#choix button[data-id="' + id + '"]').tap({ force: true });
  var p = await J.eval(function (i) { return window.JeuFrance.viser(i); }, id); if (!p) throw new Error('ages.js : rien à toucher pour ' + id + ' ' + JSON.stringify(await etat(J))); await J.page.touchscreen.tap(p.x, p.y);
}
// tout ce qu'il faut lire et toucher est entier dans le panneau, sans avoir à le faire défiler
async function entier(J, nom) {
  var l = await J.eval(function () {
    var p = document.querySelector('#panneau').getBoundingClientRect(), r = [];
    [].forEach.call(document.querySelectorAll('#consigne, #figure, #choix button, #aide, #suite, #pret, #vignette'), function (e) { var b = e.getBoundingClientRect(); if (b.width && (b.top < p.top - 1 || b.bottom > p.bottom + 1 || b.left < p.left - 1 || b.right > p.right + 1 || b.bottom > innerHeight)) r.push(e.id || e.textContent); });
    var c = document.querySelector('#consigne').getBoundingClientRect(); if (c.height > 260) r.push('consigne étirée'); var e = document.querySelectorAll('#progres li'); var d = e[e.length - 1], g = document.querySelector('#progres'); if (d && d.offsetTop + d.offsetHeight > g.offsetTop + g.offsetHeight + 1) r.push('étoiles cachées'); return r;
  });
  J.verifie(!l.length, 'coupé (' + nom + ') : ' + l.join(', ')); await J.controle(nom);
}
async function etape(J, m, exacte) {
  await J.page.locator('.tampon[data-i="' + [3, 4, 7, 9].map(function (s) { return M[s].indexOf(m); }).filter(function (i) { return i >= 0; })[0] + '"]').tap(); await J.pause(700);
  if (m.observe) { await entier(J, m.id + ' observe'); await J.clic('#pret'); }
  for (var k = 0, faux = 0; k < 60; k++) {
    await J.attendre(function () { var e = window.JeuFrance.etat(); return e.phase === 'quiz' || e.phase === 'fin'; }, null, m.id + ' : une question', 25000);
    var e = await etat(J); if (e.phase === 'fin') break; await J.pause(420); await entier(J, m.id + ' ' + e.question);
    var q = m.questions.filter(function (x) { return x.id === e.question; })[0], rate = !exacte && k % 3 === 0 && k < 9;
    if (rate) {
      var suite = q.suite || [q.bon]; await toucher(J, e.cibles.filter(function (c) { return suite.indexOf(c) < 0; })[0] || suite[1]); await J.pause(380); faux++;
      J.verifie(await J.eval(function () { return document.querySelector('#aide').textContent; }).then(function (t) { return t.indexOf(q.aide) >= 0; }), 'l’erreur est expliquée (' + m.id + ' ' + q.id + ')'); await entier(J, m.id + ' ' + q.id + ' aide');
    }
    for (var n of q.suite || [q.bon]) { J.verifie((await etat(J)).attendue === n, 'réponse attendue (' + m.id + ' ' + q.id + ')'); await toucher(J, n); await J.pause(340); }
    await J.attendre(function () { return ['lu', 'quiz', 'fin'].indexOf(window.JeuFrance.etat().phase) >= 0; }, null, 'la suite de ' + m.id + ' ' + q.id, 25000);
    if ((await etat(J)).phase === 'lu') { if (!rate) await entier(J, m.id + ' ' + q.id + ' bien'); await J.pause(400); await J.clic('#suite'); }
  }
  await J.pause(900); await J.controle(m.id + ' fin'); J.note(m.id); await J.clic('#bravoCarnet'); await J.pause(400);
}
function crans(J) { return J.eval(function () { var c = JSON.parse(localStorage.getItem('joueurs-crans-essai1') || '{}'); return c['jeu-france'] || [0, 0]; }); }
module.exports = {
  pret: function () { return !!window.JeuFrance; },
  etat: etat, etape: etape,
  partie: async function (J, age) {
    var serie = { 3: 3, 5: 4, 7: 7, 9: 9, 12: 9 }[age], porte = '.age[data-age="' + (age <= 5 ? 4 : 7) + '"]', L = M[serie];
    await J.controle('accueil'); await J.clic(porte); await J.pause(500); await J.controle('carnet');
    var c = await J.eval(function () { return { ici: document.querySelectorAll('.tampon')[0] && [].findIndex.call(document.querySelectorAll('.tampon'), function (b) { return b.classList.contains('ici'); }), n: document.querySelectorAll('.tampon').length, autre: document.querySelector('#autreSerie').hidden ? '' : document.querySelector('#autreSerie').textContent }; });
    J.verifie(c.n === L.length && c.ici === { 3: 0, 5: 3, 7: 0, 9: 0, 12: 8 }[age] && !!c.autre === (age !== 5 && age !== 7), age + ' ans : bon départ ' + JSON.stringify(c)); J.note('étape ' + L[c.ici].id);
    var plan = { 3: ['p1', 'p2', 'p3', 'p4', 'p5', 'p6'], 5: ['a4'], 7: ['b1'], 9: ['c1', 'c2', 'c3', 'c4'], 12: ['c8', 'c9', 'c10', 'c11'] }[age];
    for (var id of plan) await etape(J, L.filter(function (m) { return m.id === id; })[0]);
    var a = await crans(J); J.verifie(a[1] >= plan.length * 3, 'les réponses comptent (' + a + ')');
    // une étape refaite ne compte plus
    await etape(J, L.filter(function (m) { return m.id === plan[0]; })[0], true); await J.pause(9000); var b = await crans(J); J.verifie(b[1] === a[1], 'une étape refaite ne compte pas (' + a + ' puis ' + b + ')');
    var mem = await J.eval(function () { return JSON.parse(localStorage.getItem('france-progres')); }); plan.forEach(function (i) { J.verifie(mem[serie][i] === 1, i + ' est gardée'); });
    if (age === 9) {      // la série d'avant reste là ; puis les étapes sans carte, toutes ouvertes à un niveau de 12
      await J.clic('#autreSerie'); await J.pause(400); await J.controle('série d’avant'); J.verifie(await J.eval(function () { return document.querySelectorAll('.tampon').length; }) === M[7].length, 'les étapes d’avant sont là'); await J.clic('#autreSerie'); await J.pause(400);
      for (var i2 of ['c5', 'c6', 'c7']) await etape(J, L.filter(function (m) { return m.id === i2; })[0]);
    }
    if (age === 5) {      // cinq ans, mais un niveau de dix : les grandes étapes, et tout s'écoute
      await J.eval(function () { var k = 'joueurs-crans-essai1', c = JSON.parse(localStorage.getItem(k)); c['jeu-france'] = [10.4, 30, 0, '7']; localStorage.setItem(k, JSON.stringify(c)); }); await J.vivant();
      await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic('.age[data-age="7"]'); await J.pause(600); await J.controle('carnet niveau 10');
      J.verifie(await J.eval(function () { return !document.querySelector('#redire').hidden; }), 'le carnet s’écoute');
      await J.eval(function () { __voix.dit.length = 0; }); await J.page.locator('.tampon').nth(1).tap(); await J.pause(700); var e = await etat(J), q = M[9][1].questions.filter(function (x) { return x.id === e.question; })[0];
      await J.pause(12000); var dit = (await J.dit()).join(' | '); J.verifie(dit.indexOf(q.t.replace(/[…\u00a0]/g, ' ').slice(0, 20)) >= 0, 'la consigne est dite : ' + dit); if (q.choix) J.verifie(q.choix.every(function (x) { return dit.indexOf(x.mot) >= 0; }), 'les réponses sont dites : ' + dit);
    }
  }
};
