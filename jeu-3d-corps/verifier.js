#!/usr/bin/env node
// node jeu-3d-corps/verifier.js : la série difficile sans navigateur. Réponses recalculées ici sans se servir de donnees9.js. Code 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path'), n = 0, ko = 0;
function ok(v, t) { n++; if (!v) { ko++; console.log('  ✗ ' + t); } }
function charge(f) { return import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, f)).toString('base64')); }
Promise.all([charge('donnees9.js'), charge('donnees.js')]).then(function (d) {
  var M = d[0].M9, X = d[0].MESURES, C = d[1].CIBLES, V = d[1].COUCHES, i, e;
  var nb = function (t) { return parseFloat(t.replace(',', '.')); }, bon = function (e) { return e.options.filter(function (o) { return o.ok; })[0].t; };
  var choix = function (e, ou) { ok(e.options.filter(function (o) { return o.ok; }).length === 1 && e.options.every(function (o) { return o.ok || o.aide; }) && e.oui, ou + ' : une bonne réponse, une aide à chaque erreur'); ok(new Set(e.options.map(function (o) { return o.t; })).size === 3, ou + ' : réponses distinctes ' + e.options.map(function (o) { return o.t; })); };
  ok(M.length === 6 && new Set(M.map(function (m) { return m.id; })).size === 6, 'six missions');
  M.forEach(function (m) { ok(m.fait && m.titre && m.vignette, m.id); m.etapes.forEach(function (e, k) {
    var ou = m.id + ' ' + (k + 1);
    if (e.t === 'choix') choix(e, ou);
    if (e.t === 'ordre') { ok(e.cartes.length === 4 && e.cartes.every(function (c) { return c.t && c.aide && c.t.length <= 52; }) && e.oui, ou + ' : quatre cartes courtes, une aide pour chacune'); e.cartes.forEach(function (c) { if (c.brille) ok(C[c.brille] && C[c.brille].mailles.every(function (x) { return V.organes.indexOf(x) >= 0; }), ou + ' : ' + c.brille + ' est visible'); }); }
    if (e.t === 'regle') {
      var j = [], v; for (v = e.min; v <= e.max; v += e.pas) { if (e.juge(v) === 0) j.push(v); else { var a = (e.juge(v) < 0 ? e.moins : e.plus)(v); ok(a && !/undefined|NaN/.test(a) && a.indexOf(String(v)) >= 0, ou + ' : aide à ' + v); } }
      ok(j.join() === e.bon.join() && j.indexOf(e.val) < 0 && (e.bon[0] - e.val) / e.pas <= 40, ou + ' : seul ' + e.bon + ' est accepté, et le départ n’est pas la réponse');
    }
  }); });
  e = function (id, k) { return M.filter(function (m) { return m.id === id; })[0].etapes[k]; };
  ok(e('pouls', 1).bon[0] === 12000 / 80, 'rythme de la course'); ok(e('souffle', 0).bon[0] === 8 / .5, 'respirations'); ok(nb(bon(e('souffle', 1))) === 21 - 16, 'oxygène gardé');
  ok(e('horloge', 1).bon[0] === 12 + 3 + 5, 'heure du repas'); ok(nb(bon(e('horloge', 2))) === 6 / 1.5, 'longueurs'); ok(e('levier', 0).bon[0] * 5 === 2 * 30, 'levier en équilibre'); ok(nb(bon(e('levier', 1))) === 4 * 30 / 5, 'chemin de la main');
  ok(nb(bon(e('reflexe', 1))) === 1 / 50, 'message nerveux'); ok(e('course', 0).bon[0] === 20 * Math.log2(64), 'bactéries');
  for (i = 0; i < 300; i++) { var t = X.tirage(); if (t < 16 || t > 22) ok(false, 'tirage ' + t); }
  for (i = 16; i <= 22; i++) { choix(X.minute(i), 'pouls ' + i); ok(nb(bon(X.minute(i))) === i * 60 / 15, 'pouls par minute ' + i); }
  for (i = 1; i < 300; i += 7) { var a = [i, i + 3, Math.max(1, i - 2)], q = X.moyenne(a); choix(q, 'temps ' + a); ok(Math.abs(nb(bon(q)) - (a[0] + a[1] + a[2]) / 300) <= .0051, 'moyenne ' + a); }
  ok(!/4 ans|7 ans/.test(fs.readFileSync(path.join(__dirname, 'donnees9.js'), 'utf8')), 'aucun âge affiché');
  console.log(n + ' contrôles. ' + (ko ? ko + ' ÉCHEC(S)' : 'Tout est juste.')); process.exit(ko ? 1 : 0);
}).catch(function (e) { console.error(e); process.exit(1); });
