#!/usr/bin/env node
/* Do the words of the dormouse (plats.js) say what the numbers (calculs.js) give? node jeu-sommeil/outils/verifier.js */
'use strict';
const K = require('../calculs.js'), fs = require('fs'), path = require('path'); let ko = 0, n = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } }, vaut = (a, b, e, t) => ok(Math.abs(a - b) <= e, t + ' : ' + a + ' au lieu de ' + b);
global.window = {}; eval(fs.readFileSync(path.join(__dirname, '../plats.js'), 'utf8')); const P = {}; window.PLATS.forEach(p => { P[p.id] = p; });
const dit = (id, ...l) => { const t = Object.values(P[id]).flat(2).join(' ').replace(/\u00a0/g, ' '); l.forEach(x => ok(t.includes(x), id + ' : « ' + x + ' » n’est plus dans le texte')); };
/* coffee at 4 pm */
vaut(100 * K.cafe(6), 44, .6, '22 h'); vaut(K.cafe(10), .25, 1e-9, '2 h du matin'); vaut(K.cafe(5), .5, 1e-9, 'une moitié'); dit('cafe', 'Après 6 heures : 44 %', 'Après 10 heures : 25 %', 'moitié en cinq heures');
{ let q = 1; for (let i = 0; i < 6000; i++) q *= 1 - Math.LN2 / 5 / 1000; vaut(q, K.cafe(6), 1e-4, 'refait pas à pas'); }
/* the body clock */
vaut(K.derive(30), 5.4, 1e-9, 'trente jours'); vaut((K.HORLOGE - 24) * 60, 10.8, 1e-9, 'une dizaine de minutes'); dit('grotte', '0,18 × 30 jours = 5,4 heures', '24 heures et une dizaine de minutes', 'Environ cinq heures plus tard');
/* the model night */
{ const D = K.DUREE, S = D - K.total(0); vaut(D, 480, 0, 'huit heures'); vaut(K.total(2) / S, .5, .07, 'léger'); vaut(K.total(1) / S, .25, .02, 'rêves'); vaut(K.total(3) / S, .2, .02, 'profond'); ok(K.total(3, 0, 240) > 5 * K.total(3, 240), 'profond : première moitié'); ok(K.total(1, 240) > 3 * K.total(1, 0, 240), 'rêves : seconde moitié');
  const R = K.NUIT.filter(x => x[1] === 1).map(x => x[0]); ok(R.length === 5, 'cinq cycles'); ok(R.every((x, i) => !i || x > R[i - 1]), 'des rêves de plus en plus longs'); let t = 0, s = 0; for (let m = 0; m < 480; m++) { if (K.profondeur(m) === 3) t++; if (K.profondeur(m) === 1) s++; } vaut(t, K.total(3), 0, 'minute par minute, profond'); vaut(s, K.total(1), 0, 'minute par minute, rêves');
  let m = 0, fin = []; K.NUIT.forEach(x => { m += x[0]; if (x[1] === 1) fin.push(m); }); vaut((fin[4] - 10) / 5, 90, 5, 'un tour dure une heure et demie'); ok(K.total(1, 360) > K.total(1) * .3 && K.total(3, 360) === 0, 'les deux dernières heures : une bonne part des rêves'); dit('escalier', 'recommence cinq fois', 'une moitié de sommeil léger, un quart de rêves, un cinquième'); }
/* naps, debt */
ok(K.sieste(10) > K.sieste(20) && K.sieste(20) > 0 && K.sieste(30) < 0 && K.sieste(60) < 0, 'l’ordre des siestes'); for (const m of [10, 20, 30]) vaut(K.sieste(m - .001), K.sieste(m + .001), .01, 'sans saut à ' + m);
vaut(K.dette(14), 1, 0, 'quatorze nuits'); ok(K.ressenti(14) < .3 && K.ressenti(5) / K.ressenti(14) > .85, 'la fatigue ressentie se couche'); dit('dette', 'quatorze nuits', '7 à 9 heures', '8 à 10');
/* the road */
vaut(K.alcool(17), .5, 1e-9, '17 heures'); vaut(K.alcool(24), 1, 1e-9, '24 heures'); ok(K.alcool(16) === 0, 'rien avant'); vaut(23 - 6, 17, 0, 'de 6 h à 23 h'); vaut(130 / 3.6, 36, .2, 'm/s'); vaut(2 * 130 / 3.6, 72, .3, 'deux secondes'); dit('volant', '72 mètres', '36 mètres par seconde', 'depuis 6 heures', 'à 23 heures');
/* Seattle */
vaut(K.ecole(0), 410, 0, '6 h 50'); vaut(K.ecole(55), 444, 1e-9, '7 h 24'); vaut(8 * 60 + 45 - (7 * 60 + 50), 55, 0, '55 minutes'); ok(K.ecole(55) < 480, 'toujours trop peu'); dit('ados', '7 h 50 à 8 h 45', '55 minutes', '34 minutes', '6 h 50', '7 h 24');
vaut(K.MEMOIRE[0] / K.MEMOIRE[1], 2, .3, 'environ deux fois'); dit('examen', '0,62', '0,28', '31 articles');
/* what must never disappear: the doctor, and the real way out */
dit('dette', 'parles-en à un médecin'); dit('dormir-debout', 'on en parle à un médecin', 'environ 40 minutes par jour en vol', 'plus de onze'); dit('volant', 'on dort quinze minutes', 'on s’arrête dans un endroit sûr'); vaut(.69 * 60, 40, 2, 'la frégate'); vaut(10000 * 4 / 3600, 11, .2, 'les manchots : onze heures');
for (const x of window.PLATS) if (!x.vraiFaux) { ok(x.choix.length === 3 && x.choix[x.juste], x.id + ' : trois paris'); for (const m of ['dit', 'faire', 'vu', 'pourquoi', 'solide', 'sert', 'maison', 'formule']) ok(x[m], x.id + ' : il manque ' + m); } else { ok(x.vraiFaux.length === 8, 'huit phrases'); ok(x.vraiFaux.filter(y => y[1]).length === 4, 'quatre vraies'); }
{ const c = [0, 0, 0]; window.PLATS.forEach(x => { if (!x.vraiFaux) c[x.juste]++; }); ok(Math.max(...c) <= 4, 'les bonnes réponses changent de place : ' + c); }
console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
