// node jeu-notes/verifier.js — l'oreille (sur des sons fabriqués), la physique, les recettes et les textes de La note en vrai
'use strict';
var fs = require('fs'), path = require('path'), ici = __dirname, racine = path.join(ici, '..'), fautes = [], n = 0;
function v(ok, quoi) { n++; if (!ok) { fautes.push(quoi); console.log('  ✗ ' + quoi); } }
function pres(a, b, t) { return Math.abs(a - b) <= t; }
global.window = global; (0, eval)(fs.readFileSync(path.join(racine, 'partitions/oreille.js'), 'utf8'));
var N = global.Notes = require('./notes.js'), R = global.RecettesNotes = require('./recettes.js'), E = require('./ecoute.js') || global.Ecoute; if (!E.analyser) E = global.Ecoute;

// 1. les nombres
v(pres(N.hz(69), 440, 1e-9) && pres(N.hz(60), 261.6256, 0.001) && pres(N.hz(72), 523.251, 0.001), 'le la fait 440, le do 261,6 et 523,3');
v(N.nom(60) === 'do' && N.nom(67) === 'sol' && N.nom(69) === 'la' && N.lettre(60) === 'C', 'les noms'); v(N.ecrire(N.hz(60)) === '261,6', 'le do s’écrit 261,6');
v(pres(N.cents(N.hz(61), N.hz(60)), 100, 1e-6) && pres(N.midi(440), 69, 1e-9), 'cent centièmes par demi-ton'); v(pres(N.ecart(N.hz(48) * 1.01, N.hz(60), true), N.cents(1.01, 1), 1e-6), 'à l’octave près');
[[2, 53.5], [4, 47.6], [5, 44.9], [7, 40.0], [12, 30]].forEach(function (q) { v(pres(N.corde(60, q[0]), q[1], 0.06), '60 cm de do : ' + q[1]); }); v(pres(60 * 8 / 9, 53.3, 0.05), 'le huitième neuvième');
v(pres(N.vitesse(0), 331.3, 0.5) && pres(N.vitesse(20), 343.4, 0.5), 'la vitesse du son'); [[60, 32.64], [72, 16.23], [74, 14.44], [76, 12.84]].forEach(function (q) { var L = N.tuyau(N.hz(q[0]), 20, 0.6); v(pres(L, q[1], 0.05), 'le tube de ' + q[0] + ' : ' + L.toFixed(2)); v(pres(N.sonTuyau(L, 20, 0.6), N.hz(q[0]), 0.5), 'aller et retour du tube'); });
v(N.sonTuyau(16.2, 5, 0.6) < N.sonTuyau(16.2, 25, 0.6), 'l’air froid donne plus grave'); v(N.bouteille(0.5, 1.9, 8, 20) > N.bouteille(0.75, 1.9, 8, 20), 'moins d’air, plus aigu'); v(pres(N.regle(10, 12), 7.07, 0.01), 'la règle : 10 puis 7 centimètres, une octave');
v([1, 2, 3, 4, 5, 6, 8].map(function (k) { return N.harmonique(60, k).nom; }).join() === 'do,do,sol,do,mi,sol,do', 'les harmoniques du do');

// 2. les sons de la vraie vie
var src = fs.readFileSync(path.join(racine, 'outils-jeux/sources.md'), 'utf8'), sec = src.split(/^## /m).filter(function (s) { return /^«? ?La note en vrai/.test(s); })[0] || ''; v(sec.length > 1500, 'la section des sources');
v(N.SONS.length >= 14, 'quinze sons'); v(N.SONS.filter(function (s) { return N.sonne(s, 60); }).length >= 3, 'au moins trois sons ressemblent au do'); N.SONS.forEach(function (s) { v(s.de <= s.a && s.ici >= s.de - 0.5 && s.ici <= s.a + 0.5, s.id + ' : ' + s.ici + ' est dans sa plage'); v(s.dit.length === 2, s.id + ' : deux textes'); v(sec.indexOf('(`' + s.id + '`)') > 0, s.id + ' : sa source'); });

// 3. les textes et les recettes
function textes(t, quoi) { (Array.isArray(t) ? t : [t]).forEach(function (x, i) { v(typeof x === 'string' && x.length > 3 && !/undefined|NaN|null/.test(x), quoi + ' : texte ' + x); v(x.length <= (Array.isArray(t) && !i ? 160 : 480), quoi + ' : trop long (' + x.length + ')'); v(!/'| ,| \.(?!\.)|  /.test(x), quoi + ' : typographie « ' + x + ' »'); }); }
N.HISTOIRES.forEach(function (h) { textes(h.dit, h.id); textes(h.q, h.id); textes(h.non, h.id); v(h.choix.length === 3 && new Set(h.choix).size === 3, h.id + ' : trois réponses'); }); N.SONS.forEach(function (s) { textes(s.dit, s.id); });
var MATS = { corde: ['boite', 'ukulele', 'guitare'], bouteille: ['plastique', 'verre'] };
R.forEach(function (r) {
  ['id', 'titre', 'but', 'materiel', 'duree', 'adresse', 'idee', 'loin'].forEach(function (k) { v(r[k], r.id + ' : ' + k); }); v(r.adresse === 'jeu-notes/#' + r.id, r.id + ' : adresse'); v(r.grand === false || r.grand.length > 5, r.id + ' : le grand'); textes(r.idee, r.id); v(r.loin.length < 560, r.id + ' : loin'); r.liens.forEach(function (l) { v(fs.existsSync(path.join(ici, l[0].split(/[#?]/)[0])), r.id + ' : ' + l[0]); });
  (MATS[r.id] || [0]).forEach(function (m) { var e = r.init(), vus = 0; r.etapes.forEach(function (q, i) { if (q.si && !q.si(e)) return; vus++; var ou = r.id + ' ' + m + ' ' + (i + 1); if (q.t !== 'constat') textes(typeof q.dit === 'function' ? q.dit(e) : q.dit, ou); if (q.t === 'choisir') { e[q.k] = m; if (q.apres) q.apres(e); v(q.l.some(function (o) { return o[0] === m; }), ou); } if (q.t === 'devine') v(q.choix.length === 3 && q.bon >= 0 && q.bon < 3, ou); if (q.t === 'constat') { textes(q.q, ou); textes(q.oui, ou); textes(q.non, ou); v(new Set(q.choix).size === 3, ou); }
    if (q.t === 'son') { v(['libre', 'do', 'cible', 'plus', 'moins'].indexOf(q.but) >= 0 && q.garde, ou); var f = q.but === 'cible' ? q.cible(e) : q.but === 'plus' ? e[q.ref] * 1.2 : q.but === 'moins' ? e[q.ref] * 0.8 : q.but === 'do' ? N.hz(60) : r.id === 'verre' ? 900 : 140; v(f > E.MIN && f < E.MAX, ou + ' : ' + f + ' Hz s’entend'); e[q.garde] = f; textes(q.oui(e), ou); if (q.but === 'do' || q.but === 'cible') { textes(q.grave, ou); textes(q.aigu, ou); } if (q.but === 'plus' || q.but === 'moins') textes(q.pareil, ou); } }); v(vus >= 5, r.id + ' : ' + vus + ' étapes'); });
});
for (var f = 80; f < 700; f *= 1.03) { var c = R.prochaine({ f1: f }), d = N.cents(c, f); v(d > 100 && d < 400 && [0, 2, 4, 5, 7, 9, 11].indexOf(((Math.round(N.midi(c)) % 12) + 12) % 12) >= 0, 'le défi après ' + f.toFixed(0) + ' : ' + d.toFixed(0)); }

// 4. l'oreille : une note tenue, avec un départ, une fin et du bruit
var T = 44100, NT = E.taille(T), graine = 7; function hasard() { graine = (graine * 16807) % 2147483647; return graine / 2147483647 * 2 - 1; }
var L = { pur: [1], riche: [1, 0.8, 0.6, 0.5, 0.4, 0.3, 0.2], faible: [0.25, 1, 0.8, 0.5, 0.3], impairs: [1, 0, 0.5, 0, 0.3] };
function joue(notes, bruit, total) { var x = new Float32Array(Math.floor(T * total)), i, k; for (i = 0; i < x.length; i++) x[i] = hasard() * bruit; notes.forEach(function (q) { var a = Math.floor(q.t * T), b = Math.floor((q.t + q.d) * T), w; for (i = a; i < b && i < x.length; i++) { var s = (i - a) / T, env = Math.min(1, s / 0.02) * (q.pince ? Math.exp(-s * q.pince) : Math.min(1, (b - i) / T / 0.04)), y = 0; if (s < 0.015 && q.pince) y += hasard() * 0.4; for (k = 0; k < q.l.length; k++) { w = q.f * (k + 1); if (w < 9000) y += q.l[k] * Math.sin(2 * Math.PI * w * s); } x[i] += 0.12 * env * y; } }); return x; }
function ecoute(x, court) { var S = new E.Suivi(court), l = [], pas = Math.floor(T * 0.04), t; for (t = NT; t <= x.length; t += pas) l.push([t / T, S.pousser(x.subarray(t - NT, t), T, t / T * 1000)]); return l; }
var essais = 0, rate = 0, pire = 0, retard = 0;
[62, 82, 110, 147, 196, 262, 330, 440, 523, 698, 880, 1175, 1568, 1950].forEach(function (f0) { Object.keys(L).forEach(function (k) { [0, 5].forEach(function (pince) {
  var x = joue([{ t: 0.3, d: 1.1, f: f0, l: L[k], pince: pince }], 0.004, 1.5), notes = ecoute(x, !!pince).filter(function (q) { return q[1].etat === 'note'; }), faux = notes.filter(function (q) { return Math.abs(N.cents(q[1].f, f0)) > 25; }); essais++;
  if (!notes.length || faux.length) { rate++; console.log('  ? ' + f0 + ' ' + k + ' pince ' + pince + ' : ' + notes.length + ' notes, ' + faux.length + ' fausses ' + (faux[0] ? faux[0][1].f.toFixed(0) : '')); } else { notes.forEach(function (q) { pire = Math.max(pire, Math.abs(N.cents(q[1].f, f0))); }); retard = Math.max(retard, notes[0][0] - 0.3); } }); }); });
v(rate <= 1, 'l’oreille : ' + rate + ' ratés sur ' + essais);
[0.0005, 0.02, 0.1].forEach(function (b) { v(!ecoute(joue([], b, 2.5)).some(function (q) { return q[1].etat === 'note'; }), 'du bruit seul (' + b + ') n’est pas une note'); });
var gliss = joue([], 0.002, 1.6), ph = 0; for (var i = Math.floor(0.2 * T); i < gliss.length; i++) { ph += 2 * Math.PI * 200 * Math.pow(4, i / T / 1.6) / T; gliss[i] += 0.15 * Math.sin(ph); } v(!ecoute(gliss).some(function (q) { return q[1].etat === 'note'; }), 'une sirène n’est pas une note');
var deux = ecoute(joue([{ t: 0.2, d: 0.8, f: 262, l: L.riche }, { t: 1.2, d: 0.8, f: 294, l: L.riche }], 0.004, 2.2)).filter(function (q) { return q[1].etat === 'note'; }).map(function (q) { return N.nom(q[1].m); }); v(new Set(deux).size === 2 && deux[0] === 'do' && deux[deux.length - 1] === 'ré', 'do puis ré : ' + deux.join(' '));
console.log('oreille : ' + essais + ' sons fabriqués, ' + rate + ' raté(s), pire écart ' + pire.toFixed(1) + ' centièmes, au plus tard ' + (retard * 1000).toFixed(0) + ' ms');

// 5. rien ne s'enregistre, rien ne part
var ec = fs.readFileSync(path.join(ici, 'ecoute.js'), 'utf8'), jeu = fs.readFileSync(path.join(ici, 'jeu.js'), 'utf8'), code = (ec + jeu).replace(/\/\*[\s\S]*?\*\//g, ''); v(!/MediaRecorder|fetch\(|XMLHttp|sendBeacon|WebSocket|RTCPeer/.test(code), 'rien n’est enregistré ni envoyé'); v(!/getUserMedia/.test(jeu), 'le micro ne s’ouvre que par ecoute.js');
console.log(fautes.length ? fautes.length + ' faute(s) sur ' + n : 'La note en vrai : ' + n + ' vérifications, tout est bon.'); process.exit(fautes.length ? 1 : 0);
