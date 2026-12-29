#!/usr/bin/env node
/* Do the words of the fox (plats.js) agree with the drawings (scenes.js)? node jeu-persuasion/outils/verifier.js */
'use strict';
const fs = require('fs'), path = require('path'); let ko = 0, n = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } }, lis = f => fs.readFileSync(path.join(__dirname, '..', f), 'utf8');
global.window = {}; eval(lis('plats.js')); eval(lis('scenes.js')); const E = window.SCENES_ETUDES, P = {}, S = window.SCENES; window.PLATS.forEach(p => { P[p.id] = p; });
const dit = (id, ...l) => { const t = Object.values(P[id]).flat().join(' ').replace(/\u00a0/g, ' '); l.forEach(x => ok(t.includes(x), id + ' : « ' + x + ' » n’est plus dans le texte')); };
dit('ancre', 'sur ' + E.ancre[0], 'sur ' + E.ancre[1], E.ancre[2] + ' d’un côté', E.ancre[3] + ' de l’autre'); dit('groupe', E.groupe + ' %', '25 %', '2023'); dit('case', E.case[0] + ' oui', E.case[1] + ' quand', '58 études'); dit('regle', '1960', '20 %'); dit('piece', '2 € 50', '150 articles');
ok((15 - 10) / 2 === 2.5, '2 € 50 par lancer'); E.leurre.forEach(l => ok(l.reduce((a, b) => a + b) === 100, 'la foule du pop-corn')); ok(E.leurre[1][2] > E.leurre[0][2], 'le grand se vend mieux'); dit('leurre', 'foule du dessin est inventée');
let s = S.ancre.etat(), f; S.ancre.leviers(s, { bouton: (t, g) => { f = g; }, bruit() {} }); for (let k = 0; k < 40; k++) { f(); [0, 1].forEach(i => ok(Math.abs(s.l[i].reduce((a, b) => a + b, 0) / 50 - E.ancre[2 + i]) < 1.5, 'moyenne de la salle ' + i)); }
s = S.regle.etat(); global.document = { createElement: () => ({ append() {}, appendChild() {} }) }; S.regle.leviers(s, { boite: { appendChild() {} }, bouton: (t, g) => { f = g; }, bruit() {} }); [[8, 10, 12, 1], [1, 2, 87, 1], [6, 4, 2, 0], [2, 2, 3, 0], [2, 4, 3, 0]].forEach(q => { s.n = q.slice(0, 3); f(); ok(s.l[s.l.length - 1][3] === !!q[3], 'la règle : ' + q); });
for (const x of window.PLATS) if (!x.vraiFaux) { ok(S[x.id], x.id + ' : une scène'); ok(x.choix.length === 3 && x.choix[x.juste], x.id + ' : trois paris'); for (const m of ['dit', 'faire', 'vu', 'pourquoi', 'solide', 'sert', 'maison']) ok(x[m], x.id + ' : ' + m); } else ok(x.vraiFaux.length === 8 && x.vraiFaux.filter(y => y[1]).length >= 3, 'assez de phrases solides');
console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
