#!/usr/bin/env node
// node jeu-3d-volcan/verifier.js : contrôle les missions sans navigateur : textes, une seule bonne réponse, gestes connus, et tout ce qu'il faut
// toucher ou montrer existe dans le monde (monde.js et modeles/*.glb). Code de sortie 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path'), faits = 0, rates = 0;
function lire(f) { return fs.readFileSync(path.join(__dirname, f), 'utf8'); }
function ok(v, quoi) { faits++; if (!v) { rates++; console.log('  ✗ ' + quoi); } return v; }
function texte(t, quoi) { ok(typeof t === 'string' && t.trim().length > 1 && !/undefined|NaN|\[object|<[a-z]/.test(t), quoi + ' : texte vide ou abîmé'); }
(async function () {
  var D = await import('data:text/javascript;base64,' + Buffer.from(lire('donnees.js')).toString('base64')), monde = lire('monde.js'), jeu = lire('jeu.js'), index = lire('index.html');
  var noms = {}; (monde.match(/'[a-z_]+'/g) || []).forEach(function (x) { noms[x.slice(1, -1)] = 1; }); (monde.match(/\b[a-z_]+(?=\s*:)/g) || []).forEach(function (x) { noms[x] = 1; });
  fs.readdirSync(path.join(__dirname, 'modeles')).filter(function (f) { return /\.glb$/.test(f); }).forEach(function (f) {
    var b = fs.readFileSync(path.join(__dirname, 'modeles', f)); JSON.parse(b.slice(20, 20 + b.readUInt32LE(12)).toString()).nodes.forEach(function (n) { if (n.name) noms[n.name] = 1; });
  });
  var connu = function (n, ou) { ok(noms[n], ou + ' : « ' + n + ' » n’existe pas dans le monde'); }, gestes = [];
  [4, 7].forEach(function (age) {
    ok(D.MISSIONS[age].length === 9 && D.ETAPES[age].length === 3, age + ' ans : neuf missions en trois étapes');
    D.MISSIONS[age].forEach(function (m, i) {
      var ou = age + ' ans, mission ' + (i + 1); texte(m.titre, ou); ok(index.indexOf('id="i-' + m.ico + '"') > 0, ou + ' : dessin ' + m.ico + ' absent'); ok(m.pas.length > 0, ou + ' : vide'); ok(m.pas[0].scene && m.pas[0].scene.vue, ou + ' : pas de décor au départ');
      m.pas.forEach(function (p, n) {
        var o = ou + ', pas ' + (n + 1); texte(p.txt, o); if (p.montre) connu(p.montre, o);
        if (p.t === 'touche') { ok(p.bon.length, o + ' : rien à toucher'); p.bon.forEach(function (b) { connu(b, o); }); texte(p.aide, o); texte(p.oui, o); Object.keys(p.aides || {}).forEach(function (k) { connu(k, o); ok(p.bon.indexOf(k) < 0, o + ' : une aide pour la bonne réponse'); texte(p.aides[k], o); }); }
        else if (p.t === 'choix') {
          ok(p.options.filter(function (x) { return x.ok; }).length === 1, o + ' : il faut une bonne réponse et une seule'); ok(p.options.length > 1 && new Set(p.options.map(function (x) { return x.l; })).size === p.options.length, o + ' : réponses en double');
          p.options.forEach(function (x) { texte(x.l, o); texte(x.ok ? x.oui : x.aide, o + ' « ' + x.l + ' »'); if (x.ico) ok(index.indexOf('id="i-' + x.ico + '"') > 0, o + ' : dessin ' + x.ico + ' absent'); });
        } else if (p.t === 'ordre') { ok(new Set(p.suite).size === p.suite.length && p.suite.length > 2, o + ' : suite'); p.suite.forEach(function (s) { connu(s, o); texte(D.NOMS[s], o + ' nom de ' + s); }); texte(p.aide, o); texte(p.oui, o); }
        else if (p.t === 'action') { gestes.push(p.a); ok(new RegExp('async ' + p.a + '\\(').test(jeu), o + ' : geste ' + p.a + ' inconnu de jeu.js'); if (p.a === 'grandir') ok(p.apres && p.apres.length === 2, o + ' : deux phrases entre les trois coulées'); if (!/deuxLaves|plaques/.test(p.a)) texte(p.oui, o); }
        else ok(p.t === 'dis', o + ' : sorte de pas inconnue');
      });
    });
  });
  ['deuxLaves:fluide,pateuse', 'plaques:ecart,rapproche,coulisse'].forEach(function (x) { var a = x.split(':'); D.MISSIONS[7].forEach(function (m) { m.pas.forEach(function (p) { if (p.a === a[0]) a[1].split(',').forEach(function (k) { texte(p[k], a[0] + '.' + k); }); }); }); });
  console.log(faits + ' contrôles, ' + (rates ? rates + ' échec(s)' : 'tout est bon')); process.exit(rates ? 1 : 0);
})();
