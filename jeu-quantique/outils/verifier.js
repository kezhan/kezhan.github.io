#!/usr/bin/env node
/* Les nombres du café quantique : ce que disent les textes (plats.js) est-il ce que calcule la physique (physique.js) ? node jeu-quantique/outils/verifier.js */
'use strict';
const Q = require('../physique.js'), fs = require('fs'), path = require('path'); let ko = 0, n = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } }, pres = (a, b, e, t) => ok(Math.abs(a - b) <= e, t + ' : ' + a);
let g = 7; const h = () => (g = (g * 48271) % 2147483647) / 2147483647;
// les fentes : des bandes nettes sans l'œil, aucune avec
const creux = s => { let hauts = 0; for (let x = -0.8; x < 0.8; x += 0.002) if (Q.deuxFentes(x, s) > Q.deuxFentes(x - 0.002, s) && Q.deuxFentes(x, s) >= Q.deuxFentes(x + 0.002, s)) hauts++; return hauts; }; ok(creux(0) >= 5, 'bandes sans l’œil ' + creux(0)); ok(creux(1) === 1, 'une seule bosse avec l’œil ' + creux(1));
for (const s of [0, .3, .8, 1]) pres(s * s + Q.contraste(s) ** 2, 1, 1e-9, 'S² + N²');
let bon = 0; for (let i = 0; i < 20000; i++) { const x = Q.tire(y => Q.deuxFentes(y, 0), h); if (Math.abs(x) < .06) bon++; } let aire = 0, tout = 0; for (let x = -1; x < 1; x += .0005) { const v = Q.deuxFentes(x, 0); tout += v; if (Math.abs(x) < .06) aire += v; } pres(bon / 20000, aire / tout, .012, 'le tirage suit la vague');
// la fente seule : largeur × tache constante
const demi = a => { let x = 0; while (Q.uneFente(x, a) > .5) x += .0001; return x; }; pres(demi(2) * 2, demi(8) * 8, .003, 'fente × tache'); ok(demi(2) > demi(8) * 3, 'la tache s’élargit');
pres(Q.lunettes([0, 90]), 0, 1e-9, 'verres croisés'); pres(Q.lunettes([0, 45, 90]), 1 / 8, 1e-9, 'un huitième'); for (let a = 0; a <= 90; a++) ok(Q.lunettes([0, a, 90]) <= 1 / 8 + 1e-9, 'le mieux est 45° ' + a);
pres(Q.tunnel(.5) * 1000, 23, 1, '23 sur 1 000'); pres(Q.tunnel(1) * 10000, 1.4, .1, 'un ou deux sur dix mille'); pres(Q.tunnel(.8) / Q.tunnel(.9), 2.8, .1, 'un dixième de nanomètre divise par presque 3');
const c = { tombe: 0, claire: 0, grave: 0 }; for (let i = 0; i < 40000; i++) c[Q.souffle(true, h)]++; pres(c.tombe / 40000, .5, .01, 'retombé'); pres(c.claire / 40000, .25, .01, 'claire'); pres(c.grave / 40000, .25, .01, 'grave'); for (let i = 0; i < 50; i++) ok(Q.souffle(false) === 'claire', 'boîte vide');
let mieux = 0; for (let i = 0; i < 16; i++) mieux = Math.max(mieux, Q.plan([i & 1, i >> 1 & 1], [i >> 2 & 1, i >> 3 & 1])); pres(mieux, .75, 1e-9, 'le meilleur plan'); pres(Q.JUMELLES, .854, .0005, 'les jumelles');
let k = 0; for (let i = 0; i < 40000; i++) if (!Q.signe(true, h)) k++; pres(k / 40000, .25, .01, 'un signe sur quatre'); pres(Q.attrape(20), .997, .0005, '20 signes'); ok(Q.signe(false), 'sans espion, rien d’abîmé');
global.window = {}; eval(fs.readFileSync(path.join(__dirname, '../plats.js'), 'utf8')); for (const p of window.PLATS) if (!p.vraiFaux) { ok(p.choix.length === 3 && p.choix[p.juste], p.id + ' : trois paris'); for (const m of ['dit', 'faire', 'vu', 'pourquoi', 'sert', 'formule']) ok(p[m], p.id + ' : ' + m); } else ok(p.vraiFaux.filter(x => x[1]).length >= 3, 'assez de phrases vraies');
console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
