#!/usr/bin/env node
// node ecriture/outils/lire.js [--graine=1] [--detail] : mesure la lecture d'une réponse (ecriture/lire.js), sans navigateur, en trois processus.
// Comme verifier.js : des tracés FABRIQUÉS, aucune main d'enfant. Ce qu'on exige :
//   une réponse juste n'est presque jamais dite fausse, même mal écrite ; une réponse fausse n'est presque jamais dite juste ; un gribouillis n'est jamais « faux ».
'use strict';
var path = require('path'), cp = require('child_process'), V = require('../verifier.js'); require('../lire.js');
var J = global.Lecture, L = global.LettresEcrites, H = V.JUSTES;
function opt(n, d) { var a = process.argv.filter(function (x) { return x.indexOf('--' + n + '=') === 0; })[0]; return a ? a.split('=')[1] : d; }
var GRAINE = +opt('graine', 1), DETAIL = process.argv.indexOf('--detail') >= 0, PART = opt('part', ''), g = GRAINE * 100003;
var MAINS = ['appliqué', 'ordinaire', 'tremblant', 'maladroit', 'petit (6/10)', 'grand (14/10)', 'penché à droite', 'penché à gauche', 'rapide, coins mous'];
var MOTS = 'chat lune vélo école roi pont loup lapin sapin moulin cadeau fusée maison ruche ours botte bus papi avant sans chez toujours très après longue froides jeux clous nez bijoux chevaux blanches'.split(' ');
// une feuille de mesure : ce qu'on a écrit, ce qu'on attendait, ce qui a été lu
function feuille() { return { n: 0, juste: 0, faux: 0, illisible: 0, rates: [], ms: 0 }; }
function note(R, t, bon, quoi, veut) { var d = Date.now(), r = J.lis(t, bon); R.ms += Date.now() - d; R.n++; R[r.sens === 'rien' ? 'illisible' : r.sens]++; if (veut === 'juste' && r.sens === 'juste') forme(R, t, r, quoi); if (r.sens !== veut) R.rates.push(quoi + ' : ' + r.sens + (r.lu ? ' (' + r.lu + ')' : '')); }
// après une réponse juste, le maître regarde la forme (ecriture.js, formeApres) : sur des tracés bien faits, il ne doit presque jamais y trouver à redire, et jamais toucher à « juste »
function forme(R, t, r, quoi) { var avant = JSON.stringify(r), m = global.Maitre.regarde(t, r.lu, { langue: 'fr' }), d = m.defauts.filter(function (x) { return x.ch && x.trace.length; })[0]; R.formes = (R.formes || 0) + 1; R.repris = (R.repris || 0) + (d ? 1 : 0); R.change = (R.change || 0) + (JSON.stringify(r) !== avant ? 1 : 0); if (d) R.rates.push(quoi + ' : ' + d.texte); }
function ecrit(m, st, h) { V.graine(g++); return H[h](m, st); }
function boite(l) { var x0 = 1e9, x1 = -1e9; l.forEach(function (t) { t.forEach(function (p) { x0 = Math.min(x0, p.x); x1 = Math.max(x1, p.x); }); }); return [x0, x1]; }
function enMiroir(l) { var b = boite(l); return l.map(function (t) { return t.map(function (p) { return { x: b[0] + b[1] - p.x, y: p.y }; }); }); }
function gribouillis(R, bon) { ['gribouillis', 'vagues'].forEach(function (q) { V.graine(g++); note(R, V.FAUX[q](String(bon).length < 3 ? 'abc' : bon), bon, q + ' pour ' + bon, 'illisible'); }); }

var MESURES = {
  nombres: function () {
    var bien = feuille(), mal = feuille(), rien = feuille(), rev = feuille(), l = [], i, k; for (i = 0; i < 100; i++) l.push(String(i)); [105, 230, 317, 468, 500, 777, 999, 640].forEach(function (x) { l.push(String(x)); });
    l.forEach(function (n, i) {
      for (k = 0; k < 3; k++) { var h = MAINS[(i * 3 + k + GRAINE) % MAINS.length]; note(bien, ecrit(n, 'script', h), n, n + ' ' + h, 'juste'); }
      var autres = [String(+n + 1), String(+n + 10), n.split('').reverse().join('').replace(/^0/, ''), String(Math.max(0, +n - 1)), n[0] + (n[1] === '7' ? '1' : '7')]; autres.forEach(function (w) { if (w === n || !w) return; var h = MAINS[Math.abs(g) % MAINS.length]; note(mal, ecrit(w, 'script', h), n, w + ' au lieu de ' + n + ', ' + h, 'faux'); });
      if (i % 4 === 0) gribouillis(rien, n); if (i < 10 && '018'.indexOf(n) < 0) for (k = 0; k < 4; k++) note(rev, enMiroir(ecrit(n, 'script', MAINS[k])), n, n + ' en miroir', 'juste');
    }); return { 'nombres justes': bien, 'nombres faux': mal, 'nombres, gribouillis': rien, 'chiffres en miroir': rev };
  },
  lettres: function () {
    var bien = feuille(), mal = feuille(), rien = feuille(), A = 'abcdefghijklmnopqrstuvwxyz'.split('');
    A.forEach(function (c, i) { ['script', 'court', 'lie'].forEach(function (st, s) { for (var k = 0; k < 2; k++) { var h = MAINS[(i + s * 3 + k * 5 + GRAINE) % MAINS.length]; note(bien, ecrit(c, st, h), c, c + ' ' + st + ' ' + h, 'juste'); } var w = A[(i + 5 + s * 7) % 26]; note(mal, ecrit(w, st, MAINS[(i + s) % MAINS.length]), c, w + ' au lieu de ' + c + ' ' + st, 'faux'); }); note(bien, ecrit(c.toUpperCase(), 'script', 'ordinaire'), c, c.toUpperCase() + ' majuscule', 'juste'); gribouillis(rien, c); });
    return { 'lettres justes': bien, 'lettres fausses': mal, 'lettres, gribouillis': rien };
  },
  mots1: function () { return mots(0); }, mots2: function () { return mots(1); }
};
function mots(moitie) {
    var bien = feuille(), mal = feuille(), rien = feuille(), autre = feuille();
    MOTS.forEach(function (m, i) {
      g = GRAINE * 100003 + i * 100; if (i % 2 !== moitie) return;
      ['script', 'court', 'lie'].forEach(function (st, s) {
        for (var k = 0; k < 2; k++) { var h = MAINS[(i + s * 2 + k * 4 + GRAINE) % MAINS.length]; note(bien, ecrit(m, st, h), m, m + ' ' + st + ' ' + h, 'juste'); }
        var f = J.fautes(m).filter(function (x) { return L.sait(x, st) && Math.abs(x.length - m.length) < 3; }), w = f[(i * 7 + s * 11 + GRAINE) % f.length]; note(mal, ecrit(w, st, MAINS[(i + s) % 3]), m, w + ' au lieu de ' + m + ' ' + st, 'faux');
      }); note(autre, ecrit(MOTS[(i + 9) % MOTS.length], 'script', 'ordinaire'), m, MOTS[(i + 9) % MOTS.length] + ' au lieu de ' + m, 'illisible'); gribouillis(rien, m);
    }); return { 'mots justes': bien, 'mots mal orthographiés': mal, 'un tout autre mot': autre, 'mots, gribouillis': rien };
}
if (PART) { process.stdout.write(JSON.stringify(PART.split(',').map(function (p) { return MESURES[p](); }))); return; }
// au moins (%) ; au plus (%). « faux » sur une réponse juste, c'est une injustice : c'est la ligne la plus stricte.
var EXIGE = { 'nombres justes': { juste: 95, faux: 0.7 }, 'nombres faux': { jusque: 1.5, lus: 85 }, 'chiffres en miroir': { juste: 80, faux: 5 }, 'nombres, gribouillis': { faux: 0, jusque: 0 }, 'lettres justes': { juste: 90, faux: 1 }, 'lettres fausses': { jusque: 3, lus: 60 }, 'lettres, gribouillis': { faux: 0, jusque: 6 }, 'mots justes': { juste: 92, faux: 0.7 }, 'mots mal orthographiés': { jusque: 8, lus: 50 }, 'un tout autre mot': { jusque: 0, faux: 0 }, 'mots, gribouillis': { faux: 0, jusque: 0 } };
var reste = 3, soucis = 0, debut = Date.now(), T = {};
['nombres,lettres', 'mots1', 'mots2'].forEach(function (p) {
  var e = cp.spawn(process.execPath, [__filename, '--part=' + p, '--graine=' + GRAINE], { stdio: ['ignore', 'pipe', 'inherit'] }), s = ''; e.stdout.on('data', function (d) { s += d; });
  e.on('close', function (code) {
    if (code) { soucis++; console.log('✗ mesure interrompue : ' + p); } else JSON.parse(s).forEach(function (o) { Object.keys(o).forEach(function (k) { var a = T[k] = T[k] || feuille(), b = o[k]; Object.keys(b).forEach(function (x) { a[x] = x === 'rates' ? a[x].concat(b[x]) : (a[x] || 0) + b[x]; }); }); });
    if (!--reste) bilan();
  });
});
function bilan() {
  Object.keys(EXIGE).forEach(function (k) {
    var R = T[k] || feuille(), X = EXIGE[k], pc = function (x) { return R.n ? 100 * R[x] / R.n : 0; }, ok = R.n && (X.juste === undefined || pc('juste') >= X.juste) && (X.jusque === undefined || pc('juste') <= X.jusque) && (X.faux === undefined || pc('faux') <= X.faux) && (X.lus === undefined || pc('faux') >= X.lus); if (!ok) soucis++;
    console.log((ok ? '✓ ' : '✗ ') + k + ' (' + R.n + ') : lus justes ' + pc('juste').toFixed(1) + ' %, lus faux ' + pc('faux').toFixed(1) + ' %, à réécrire ' + pc('illisible').toFixed(1) + ' % ; ' + (R.ms / R.n).toFixed(0) + ' ms'); if (DETAIL || !ok) R.rates.slice(0, DETAIL ? 25 : 6).forEach(function (x) { console.log('     ' + x); });
  });
  var F = { n: 0, repris: 0, change: 0 }; Object.keys(T).forEach(function (k) { if (!/miroir/.test(k)) { F.n += T[k].formes || 0; F.repris += T[k].repris || 0; F.change += T[k].change || 0; } }); var fb = F.n && 100 * F.repris / F.n <= 3 && !F.change; if (!fb) soucis++; console.log((fb ? '✓ ' : '✗ ') + 'la forme après une réponse juste (' + F.n + ') : reprise à tort ' + (100 * F.repris / F.n).toFixed(1) + ' % (3 au plus), réponse changée ' + F.change);
  console.log((soucis ? '✗ ' + soucis + ' souci(s)' : 'Tout est en ordre') + ', en ' + Math.round((Date.now() - debut) / 1000) + ' s. Tracés fabriqués : aucune vraie main.'); process.exit(soucis ? 1 : 0);
}
