#!/usr/bin/env node
// node jeu-3d-ocean/verifier.js : contrôle les données sans navigateur : animaux, missions réalisables, une seule bonne réponse, textes. Code 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path'), faits = 0, rates = 0;
function ok(v, quoi) { faits++; if (!v) { rates++; console.log('  ✗ ' + quoi); } return v; }
function texte(t, quoi) { ok(typeof t === 'string' && t.trim().length > 1 && !/undefined|NaN|\[object|<[a-z]/.test(t), quoi + ' : texte vide ou abîmé'); }
(async function () {
  var D = await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, 'donnees.js')).toString('base64')), A = D.ANIMAUX, ids = A.map(function (a) { return a.id; });
  ok(new Set(ids).size === ids.length, 'deux animaux ont le même identifiant');
  A.forEach(function (a) {
    ['nom', 'le', 'un', 'taille', 'fait4', 'fait7'].forEach(function (k) { texte(a[k], a.id + '.' + k); });
    ok(a.y < 0 && a.y > D.FOND && Math.abs(a.x) < 90, a.id + ' vit hors de l’océan'); ok(a.fait7.length > a.fait4.length, a.id + ' : le texte des 7 ans est plus court que celui des 4 ans');
  });
  ok(D.ZONES.every(function (z, i) { return i === 0 ? z.de === 0 : z.de === D.ZONES[i - 1].a; }), 'les zones ne se suivent pas');
  D.ZONES.forEach(function (z) { texte(z.nom, z.id); texte(z.dit, z.id); texte(z.dit4, z.id); });
  for (var m = 0; m <= 5000; m += 50) ok(Math.abs(D.profondeur(D.hauteur(m)) - m) < 1, 'profondeur et hauteur ne se répondent pas à ' + m + ' m');
  [4, 7].forEach(function (age) {
    ok(D.MISSIONS[age].length === 8, age + ' ans : huit missions attendues');
    D.MISSIONS[age].forEach(function (m, i) {
      var ou = age + ' ans, mission ' + (i + 1); ['texte', 'dit', 'aide'].forEach(function (k) { texte(m[k], ou + ' ' + k); });
      if (m.zone) ok(D.ZONES.some(function (z) { return z.id === m.zone; }), ou + ' : zone inconnue');
      if (m.type === 'photo') {
        ok(m.cible.length && m.cible.every(function (c) { return ids.indexOf(c) >= 0; }), ou + ' : animal à photographier absent');
        if (m.zone) ok(D.zoneDe(D.profondeur(D.animal(m.cible[0]).y)).id === m.zone, ou + ' : l’animal ne vit pas dans la zone annoncée');
        if (age === 4) ok(m.cible.length === 1, ou + ' : une seule réponse à 4 ans');
        Object.keys(m.autre || {}).forEach(function (k) { ok(ids.indexOf(k) >= 0 && m.cible.indexOf(k) < 0, ou + ' : explication pour ' + k + ', inconnu ou bonne réponse'); texte(m.autre[k], ou + ' autre.' + k); });
      } else if (m.type === 'profondeur') { ok(m.de < m.a && m.a < 5000 && m.a - m.de >= 20, ou + ' : intervalle impossible à tenir'); texte(m.bravo, ou); }
      else if (m.type === 'quiz') {
        ok(m.sous > 0 && m.sous < 4900, ou + ' : profondeur hors d’atteinte'); texte(m.question, ou); texte(m.bravo, ou);
        ok(m.choix.filter(function (c) { return c.ok; }).length === 1, ou + ' : il faut une bonne réponse et une seule'); ok(new Set(m.choix.map(function (c) { return c.t; })).size === m.choix.length && m.choix.length >= 3, ou + ' : réponses en double');
        m.choix.forEach(function (c) { texte(c.t, ou); if (!c.ok) texte(c.aide, ou + ' explication de « ' + c.t + ' »'); });
        if (/température/.test(m.question)) ok(m.choix.filter(function (c) { return parseInt(c.t, 10) === Math.round(D.temperature(m.sous)); }).every(function (c) { return c.ok; }) && parseInt(m.choix.filter(function (c) { return c.ok; })[0].t, 10) === Math.round(D.temperature(m.sous)), ou + ' : la réponse ne correspond pas au thermomètre');
      } else ok(false, ou + ' : sorte de mission inconnue');
    });
  });
  // ---- la série difficile : réponses recalculées ici, sans se servir de donnees9.js
  var N = await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, 'donnees9.js')).toString('base64')), M = N.M9, nb = function (t) { return parseFloat(t.replace(/[^\d,]/g, '').replace(',', '.')); };
  var bonne = function (q) { return q.choix.filter(function (c) { return c.ok; })[0].t; };
  var question = function (q, ou) { texte(q.question, ou); texte(q.bravo, ou); ok(q.choix.length === 3 && q.choix.filter(function (c) { return c.ok; }).length === 1 && new Set(q.choix.map(function (c) { return c.t; })).size === 3, ou + ' : trois réponses distinctes, une bonne'); q.choix.forEach(function (c) { texte(c.t, ou); if (!c.ok) texte(c.aide, ou + ' : explication'); }); };
  ok(M.length === 10, 'série difficile : dix missions'); var bas = 0;
  M.forEach(function (m, i) {
    var ou = 'série difficile, mission ' + (i + 1); ['texte', 'dit', 'aide'].forEach(function (k) { texte(m[k], ou + ' ' + k); }); ok(D.ZONES.some(function (z) { return z.id === m.zone; }), ou + ' : zone');
    var but = m.juste || m.sous; if (but) { ok(but > bas && but < 4900 && D.zoneDe(but).id === m.zone, ou + ' : on descend toujours, dans la zone annoncée'); bas = but; }
    if (m.type === 'photo') { ok(m.cible.every(function (c) { return ids.indexOf(c) >= 0; }), ou); ok(D.zoneDe(D.profondeur(D.animal(m.cible[0]).y)).id === m.zone, ou + ' : zone de l’animal'); texte(m.bravo, ou); Object.keys(m.autre).forEach(function (k) { ok(ids.indexOf(k) >= 0 && m.cible.indexOf(k) < 0, ou); texte(m.autre[k], ou); }); }
    else if (m.type === 'calcul') { ok(m.de < m.juste && m.juste < m.a && D.hauteur(m.de) - D.hauteur(m.a) > 1.6, ou + ' : tolérance trop fine pour un doigt'); texte(m.rappel, ou); texte(m.bravo, ou); for (var p = 1; p < 5000; p += p < 300 ? 1 : 50) if (p < m.de || p > m.a) texte(m.ici(p), ou + ' à ' + p); }
    else if (m.type === 'chaine') { ok(m.cartes.length === 4 && new Set(m.cartes.map(function (c) { return c.t; })).size === 4, ou); texte(m.question, ou); texte(m.bravo, ou); m.cartes.forEach(function (c) { texte(c.t, ou); texte(c.aide, ou); ok(c.t.length < 56, ou + ' : carte trop longue'); }); }
    else if (m.type === 'quiz') question(m, ou);
    else if (m.type === 'sonar') { texte(m.question, ou); texte(m.moins, ou); texte(m.plus, ou); m.durees.forEach(function (s) { ok(1500 % s === 0 && s >= 4 && s % 2 === 0, ou + ' : nombres ronds à ' + s); question(m.suite(s), ou + ' à ' + s); ok(nb(bonne(m.suite(s))) === s * 1500 / 2, ou + ' : profondeur à ' + s); }); }
    else ok(false, ou + ' : sorte inconnue');
  });
  ok(1 + M[1].juste / 10 === 10, 'pression'); ok(Math.pow(.5, M[2].juste / 30) === 1 / 16, 'lumière'); ok(15 - (M[4].juste - 200) / 80 === 10 && D.temperature(M[4].juste) === 10, 'température, et le thermomètre du jeu est d’accord'); ok(nb(bonne(M[5])) === 50 - 2 * 1200 / 80, 'cachalot'); ok(M[6].juste === 50 * 60, 'descente'); ok(nb(bonne(M[9])) === 10900 - 8850, 'fosse');
  ok(['dauphin', 'baleine', 'cachalot'].every(function (k) { return A.some(function (a) { return a.id === k; }); }), 'mammifères'); ok(!/4 ans|7 ans/.test(JSON.stringify(M)), 'aucun âge affiché');
  console.log(faits + ' contrôles, ' + (rates ? rates + ' échec(s)' : 'tout est bon')); process.exit(rates ? 1 : 0);
})();
