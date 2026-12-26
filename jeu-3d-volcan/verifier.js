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
  // ---- la série difficile : réponses recalculées ici, sans se servir de donnees9.js
  var N = await import('data:text/javascript;base64,' + Buffer.from(lire('donnees9.js')).toString('base64')), M = N.M9, nb = function (t) { return parseFloat(t.replace(/[\s\u202f]/g, '').replace(',', '.').replace(/^À/, '')); };
  var bonne = function (p) { return p.options.filter(function (o) { return o.ok; })[0].l; };
  var choix = function (p, o) { texte(p.txt, o); ok(p.options.filter(function (x) { return x.ok; }).length === 1 && new Set(p.options.map(function (x) { return x.l; })).size === 3, o + ' : trois réponses distinctes, une bonne : ' + p.options.map(function (x) { return x.l; })); p.options.forEach(function (x) { texte(x.ok ? x.oui : x.aide, o + ' « ' + x.l + ' »'); }); };
  ok(M.length === 6 && N.ETAPES9.length === 2, 'série difficile : six missions en deux étapes');
  M.forEach(function (m, i) { var ou = 'série difficile, mission ' + (i + 1); ok(index.indexOf('id="i-' + m.ico + '"') > 0, ou + ' : dessin'); ok(m.pas[0].scene.vue, ou + ' : décor'); m.pas.forEach(function (p, n) {
    var o = ou + ', pas ' + (n + 1); texte(p.txt, o); if (p.montre) connu(p.montre, o);
    if (p.t === 'choix') choix(p, o);
    else if (p.t === 'cartes') { ok(p.cartes.length === 4, o); texte(p.oui, o); p.cartes.forEach(function (x) { texte(x.l, o); texte(x.aide, o); ok(x.l.length <= 58, o + ' : carte trop longue « ' + x.l + ' »'); if (x.montre) connu(x.montre, o); }); }
    else if (p.t === 'regle') { var j = [], v, k; for (k = 0; (v = p.min + k * p.pas) <= p.max; k++) { if (p.juge(v) === 0) j.push(v); else texte((p.juge(v) < 0 ? p.moins : p.plus)(v), o + ' à ' + v); } ok(j.join() === p.bon.join() && p.val !== p.bon[0] && Number.isInteger((p.bon[0] - p.min) / p.pas), o + ' : seul ' + p.bon + ' est accepté (' + j + ')'); texte(p.oui, o); }
    else if (p.t === 'chrono') { texte(p.moins, o); texte(p.plus, o); p.durees.forEach(function (d) { choix(p.question(d), o + ' à ' + d); }); }
    else ok(false, o + ' : sorte de pas inconnue');
  }); });
  var regle = function (m, n) { return M[m].pas[n].bon[0]; }, q = function (m, d) { return nb(bonne(M[m].pas[0].question(d))); };
  ok(regle(0, 0) === 300 * 4, 'pression'); ok(nb(bonne(M[0].pas[1])) === 300, 'bulle'); M[1].pas[0].durees.forEach(function (d) { ok(q(1, d) * d === 6000, 'vitesse de la lave à ' + d); }); ok(regle(1, 1) * 200 === 3000, 'village');
  M[2].pas[0].durees.forEach(function (d) { ok(q(2, d) === d / 3 && d % 3 === 0 && Math.abs(q(2, d) * 1000 / d - 340) < 10, 'son à ' + d); }); ok(regle(2, 1) * 60 === 150, 'cendres'); ok(regle(3, 0) === 15 + 30 + 30 + 30 + 30, 'mine'); ok(nb(bonne(M[3].pas[1])) === 35 / 100 * 10, 'croûte à l’échelle');
  ok(regle(4, 0) * 25 === 2000, 'plaques'); ok(nb(bonne(M[4].pas[1])) === 5 * 1000 / 1000, 'Himalaya'); M[5].pas[0].durees.forEach(function (d) { ok(q(5, d) === 8 * d && Math.abs(1 / (1 / 3.4 - 1 / 5.9) - 8) < .1, 'ondes à ' + d); }); ok(nb(bonne(M[5].pas[1])) === Math.pow(30, 2), 'magnitude'); ok(regle(5, 2) === 350 / 700 * 60, 'tsunami');
  // ---- la lave descend : dans le modèle, v grandit de la mer vers le cratère ; monde.js le retourne, et le dessin avance avec le temps vers les v croissants
  (function () {
    var b = fs.readFileSync(path.join(__dirname, 'modeles/ile.glb')), n = b.readUInt32LE(12), g = JSON.parse(b.slice(20, 20 + n).toString()), d = b.slice(28 + n);
    function val(i, k, c) { var a = g.accessors[i], w = g.bufferViews[a.bufferView], t = { 5126: 4, 5123: 2, 5122: 2 }[a.componentType], l = { VEC2: 2, VEC3: 3 }[a.type], o = (w.byteOffset || 0) + (a.byteOffset || 0) + k * (w.byteStride || l * t) + c * t; return a.componentType === 5126 ? d.readFloatLE(o) : a.componentType === 5123 ? d.readUInt16LE(o) / 65535 : d.readInt16LE(o) / 32767; }
    [1, 2, 3, 4].forEach(function (k) { var p = g.meshes[g.nodes.filter(function (x) { return x.name === 'coulee' + k; })[0].mesh].primitives[0].attributes, haut = [-9, 0], bas = [9, 0]; for (var i = 0; i < g.accessors[p.POSITION].count; i++) { var y = val(p.POSITION, i, 1), v = val(p.TEXCOORD_0, i, 1); if (y > haut[0]) haut = [y, v]; if (y < bas[0]) bas = [y, v]; } ok(haut[1] > 0.9 && bas[1] < 0.1, 'coulée ' + k + ' : v au cratère ' + haut[1] + ', à la mer ' + bas[1]); });
    ok(/vUv = vec2\(uv\.x, 1\. - uv\.y\)/.test(monde) && /p\.y -= t \* vit/.test(monde) && /vUv\.y > niveau/.test(monde), 'la lave doit descendre du cratère vers la mer');
  })();
  ok(!/4 ans|7 ans/.test(lire('donnees9.js')), 'aucun âge affiché');
  console.log(faits + ' contrôles, ' + (rates ? rates + ' échec(s)' : 'tout est bon')); process.exit(rates ? 1 : 0);
})();
