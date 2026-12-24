#!/usr/bin/env node
// node jeu-3d-abeilles/verifier.js : contrôle les missions sans navigateur : fleurs, bêtes et rôles demandés présents, une seule bonne réponse par question,
// une explication pour chaque erreur, textes. Code de sortie 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path'), faits = 0, rates = 0;
function ok(v, quoi) { faits++; if (!v) { rates++; console.log('  ✗ ' + quoi); } return v; }
function texte(t, quoi) { ok(typeof t === 'string' && t.trim().length > 1 && !/undefined|NaN|\[object|<[a-z]/.test(t), quoi + ' : texte vide ou abîmé « ' + t + ' »'); }
var NB = { un: 1, une: 1, deux: 2, trois: 3, quatre: 4, cinq: 5, six: 6 };
(async function () {
  var D = await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, 'donnees.js')).toString('base64')), jeu = fs.readFileSync(path.join(__dirname, 'jeu.js'), 'utf8'), monde = fs.readFileSync(path.join(__dirname, 'monde.js'), 'utf8');
  var portraits = eval(jeu.match(/monde\.portraits\((\[[^\]]+\])\)/)[1]), sortes = ['butiner', 'ruche', 'betes', 'polliniser', 'planter', 'proteger', 'roles', 'remplir', 'nourrir', 'cotes', 'cycle', 'miel', 'danse'], ids = Object.keys(D.BETES), roles = Object.keys(D.ROLES), trous = 6;
  Object.keys(D.FLEURS).forEach(function (f) { ['nom', 'de', 'autre', 'un', 'le', 'couleur'].forEach(function (k) { texte(D.FLEURS[f][k], f + '.' + k); }); ok(monde.indexOf(f) > 0, f + ' ne pousse pas dans le pré'); });
  ids.forEach(function (b) { var d = D.BETES[b]; texte(d.nom, b); texte(d.le, b); texte(d.mot, b); ok(d.insecte === (d.pattes === 6), b + ' : un insecte a six pattes'); ok(/n’est pas un insecte/.test(d.mot) === !d.insecte, b + ' : le mot dit le contraire'); ok(monde.indexOf(b) > 0, b + ' n’est pas dans le pré'); });
  function question(q, ou) { texte(q.question, ou); texte(q.bravo, ou); ok(q.choix.filter(function (c) { return c.ok; }).length === 1, ou + ' : il faut une bonne réponse et une seule'); ok(q.choix.length > 1 && new Set(q.choix.map(function (c) { return c.t; })).size === q.choix.length, ou + ' : réponses en double'); q.choix.forEach(function (c) { texte(c.t, ou); if (!c.ok) texte(c.aide, ou + ', explication'); }); }
  [4, 7].forEach(function (age) {
    var L = D.MISSIONS[age]; ok(L.length === 9, age + ' ans : neuf alvéoles'); ok(new Set(L.map(function (m) { return m.id; })).size === L.length, age + ' ans : identifiants en double');
    L.forEach(function (m, i) {
      var ou = age + ' ans, mission ' + (i + 1) + ' (' + m.id + ')'; ['titre', 'texte', 'aide', 'fait'].forEach(function (k) { texte(m[k], ou + '.' + k); }); texte(m.dit || m.demandes && m.demandes[0].dit, ou + ', voix'); ok(sortes.indexOf(m.type) >= 0, ou + ' : sorte inconnue'); ok(portraits.indexOf(m.image) >= 0, ou + ' : image absente, ' + m.image); ok(['pre', 'ruche'].indexOf(m.lieu) >= 0, ou + ' : lieu');
      if (m.lieu === 'pre') ok(jeu.indexOf("'" + age + ':' + m.id + "'") > 0, ou + ' : pas de point de départ dans le pré');
      if (m.n > 1) { var dits = ((m.texte + ' ' + (m.texteSemer || '')).match(/\d+|\b(deux|trois|quatre|cinq|six)\b/gi) || []).map(function (x) { return +x || NB[x.toLowerCase()]; }); ok(dits.indexOf(m.n) >= 0 || /Trois fois/.test(m.texte) && m.n === 3, ou + ' : « ' + m.texte + ' » n’annonce pas ' + m.n); }
      if (m.especes) { m.especes.forEach(function (f) { ok(D.FLEURS[f], ou + ' : fleur inconnue'); if (!m.pollen) ok(D.FLEURS[f].nectar, ou + ' : ' + f + ' n’a pas de nectar'); }); if (age === 4) ok(m.especes.length === 1 && Object.keys(D.FLEURS).filter(function (f) { return D.FLEURS[f].couleur === D.FLEURS[m.especes[0]].couleur; }).length === 1 && m.texte.indexOf(D.FLEURS[m.especes[0]].couleur) > 0 || m.n > 1 && m.texte.indexOf(D.FLEURS[m.especes[0]].couleur + 's') > 0, ou + ' : la couleur demandée'); }
      if (m.type === 'betes') { if (m.bons) ok(ids.filter(function (b) { return D.BETES[b].insecte; }).sort().join() === m.bons.slice().sort().join(), ou + ' : les insectes à trouver'); else m.demandes.forEach(function (d) { ok(D.BETES[d.id], ou); texte(d.texte, ou); texte(d.dit, ou); ok(d.texte.indexOf(D.BETES[d.id].le) > 0, ou + ' : la consigne ne nomme pas ' + d.id); }); }
      if (m.type === 'roles') m.demandes.forEach(function (d) { ok(roles.indexOf(d.role) >= 0, ou); texte(d.texte, ou); texte(d.dit, ou); roles.forEach(function (r) { if (r !== d.role) texte(m.autre[r], ou + ', erreur ' + r); }); });
      if (m.type === 'planter' || m.type === 'proteger') ok(m.n <= trous, ou + ' : plus de fleurs à semer que de trous'); if (m.type === 'cycle') { ok(m.etapes.map(function (e) { return e.etat; }).join() === 'oeuf,larve,nymphe,naissance', ou + ' : l’ordre'); m.etapes.forEach(function (e) { texte(e.nom, ou); texte(e.bravo, ou); }); }
      if (m.type === 'danse') { var v = { 0: /haut/, 90: /droite/, 180: /bas/, 270: /gauche/ }; m.manches.forEach(function (x) { ok(v[x.angle] && v[x.angle].test(x.bravo), ou + ' : direction ' + x.angle); }); }
      if (m.quiz) question(m.quiz, ou); (m.questions || []).forEach(function (q, k) { question(q, ou + ', question ' + (k + 1)); }); if (['polliniser', 'cotes', 'miel'].indexOf(m.type) >= 0) ok(m.quiz, ou + ' : pas de question'); if (m.type === 'miel') texte(m.texteFermer, ou); if (m.retour) texte(m.texteRetour, ou);
    });
  });
  console.log(faits + ' contrôles, ' + (rates ? rates + ' ÉCHEC(S)' : 'tout est bon')); process.exit(rates ? 1 : 0);
})();
