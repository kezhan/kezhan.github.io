// node joueurs/verifier-creuser.js : les idées de « Creuser ». Chaque nombre dit à l'enfant est recalculé, chaque pas se gagne avec ses réglages, aucune figure n'est fausse.
'use strict';
const C = require('./creuser.js'), { idees, calculs: S } = require('./creuser-idees.js'), M = require('../jeux/monde.js'), fs = require('fs'), path = require('path'); let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
ok(Object.keys(C.QUESTIONS).join() === Object.keys(idees).join(), 'mêmes jeux des deux côtés'); const jeux = [].concat(...M.ilots.map(i => i.jeux));
Object.keys(idees).forEach(j => {
  const X = idees[j]; ok(X.q === C.QUESTIONS[j], j + ' : même question'); ok(X.pas.length === 4 && X.vrai && jeux.includes(X.suite[0]) && X.suite[1].length < 45, j + ' : quatre pas, un essai en vrai, une suite'); ok(/creuser\.js/.test(fs.readFileSync(path.join(__dirname, '..', j, 'index.html'), 'utf8')), j + ' : sa page charge creuser.js');
  X.pas.forEach((P, i) => {
    const t = j + ' ' + (i + 1); ok(P.t.length < 11 && P.q.length < 180 && P.et.length < 280 && P.r && P.r.length < 80 && P.aide && (i === 3 || P.puis), t + ' : textes ' + P.q.length + ' ' + P.et.length); ok(!/'|\b(4|7) ans\b/.test(P.q + P.et + P.aide + (P.puis || '') + (P.fin || '')), t + ' : apostrophes');
    if (P.choix) ok(P.choix.filter(c => c[1] === P.bon).length === 1 && P.choix.length > 1, t + ' : une seule bonne réponse'); const vus = {}, L = P.reglages || [], tour = (k, e) => { if (k === L.length) { const d = P.dessin(e); ok(!/NaN|undefined|Infinity/.test(d), t + ' : figure ' + JSON.stringify(e)); if (P.lit) ok(P.lit(e), t + ' : phrase'); (P.boutons || []).forEach(b => { if (P.cles && L.length) b.f(e); }); const c = P.trouve && P.trouve(e); if (c) vus[c] = 1; if (P.juste && P.juste(e)) vus.juste = 1; return; } for (let v = L[k].min; v <= L[k].max + 1e-9; v += L[k].pas) { e[L[k].id] = Math.round(v * 100) / 100; L[k].lit(e); tour(k + 1, e); } };
    if (L.length) { tour(0, JSON.parse(JSON.stringify(P.e))); if (P.cles) ok(P.cles.slice().sort().join() === Object.keys(vus).sort().join(), t + ' : tout se trouve, rien de plus : ' + Object.keys(vus)); if (P.juste) ok(vus.juste && !P.juste(P.e), t + ' : se gagne, et pas d’emblée'); L.forEach(g => ok(P.e[g.id] >= g.min && P.e[g.id] <= g.max && Math.abs((P.e[g.id] - g.min) / g.pas - Math.round((P.e[g.id] - g.min) / g.pas)) < 1e-6, t + ' : départ sur un cran')); }
  });
});
// le temps
const d = x => S.diviseurs(x).length; ok(d(60) === 12 && [...Array(59)].every((_, i) => d(i + 1) < 12), '60, premier nombre à 12 partages'); ok(12 / 24 * 10 === 5, 'midi, 5 heures nouvelles');
// la lumière : 108 fois la taille, 374 000 km, et la fourmi voit bien ce que dit l'ombre
ok(Math.round(1 / S.SOLEIL) === 108, '108 fois : ' + 1 / S.SOLEIL); ok(Math.abs(S.LUNE / S.SOLEIL - 374000) < 1500, 'ombre de la Lune : ' + S.LUNE / S.SOLEIL); ok(S.lune(356) > 1.05 && S.lune(406) < .95, 'totale de près, annulaire de loin');
for (let y = -165; y <= 165; y += 5) { let vu = 0; for (let a = -60; a <= 60; a++) { const h = y + (a - y) * 240 / 480; if (Math.abs(h) > 40) vu++; } const z = S.zone({ y }); if (z) ok(z === (vu === 0 ? 'noir' : vu >= 121 ? 'clair' : 'moitie'), 'fourmi à ' + y + ' : ' + z + ', voit ' + vu); }
// les planètes
ok(S.creux(600) <= .052 && S.creux(550) > .052 && S.creux(100) > .2, 'rond vers 600 km'); ok(Math.abs(S.aplati(10.656) - .098) < 1e-9 && Math.abs((60268 - 54364) / 60268 - .098) < .001, 'Saturne'); ok(Math.round(2 * (6378.137 - 6356.752)) === 43 && Math.abs(2 * 6378.137 - 12800) < 50, 'la Terre : 43 km de plus');
// les nombres
ok([2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12].filter(S.tetu).join() === '2,3,5,7,11', 'têtus'); ok(2 * 3 * 5 + 1 === 31 && [2, 3, 5].every(k => 31 % k === 1), '31'); const cinquante = d(50); ok(cinquante === 6 && [2, 3, 4, 5, 6].filter(k => 50 % k).join() === '3,4,6', '50 perles');
// le hasard : la chaîne, les 6 noyés, la cloche
ok([0, 1, 2, 3].map(S.chances).join() === '1296,216,36,6', 'quatre 6'); ok(S.noyes(0).part === 100 && Math.abs(S.noyes(4).part - 100 / 6) < .02 && [0, 1, 2, 3, 4, 5].every(k => Math.abs(S.noyes(k).six - (S.noyes(k).n - 10) / 6 - 10) < 1e-6), 'toujours dix en trop'); { const l = S.colline(12); ok(l.length === 61 && Math.abs(l.reduce((a, b) => a + b) - 1) < 1e-9 && l.indexOf(Math.max(...l)) === 42 - 12 && l[30] * 6 ** 12 > 1e6 && Math.abs(l[0] * 6 ** 12 - 1) < 1e-6, 'douze dés : 42'); ok(S.colline(2).map(p => Math.round(p * 36)).join() === '1,2,3,4,5,6,5,4,3,2,1', 'deux dés'); }
{ const P = idees['jeu-hasard'].pas[0], e = JSON.parse(JSON.stringify(P.e)); ok(!P.juste(e), 'rien au départ'); P.boutons[0].f(e); ok(!P.juste(e) && P.dessin(e), 'un essai ne suffit pas'); P.boutons[1].f(e); ok(P.juste(e) && e.c.every(c => c > 800 && c < 1200) && !/NaN|undefined/.test(P.dessin(e)), '6 000 essais : ' + e.c); }
// les fractions sans fin
{ const un = k => { let m = 2; while (S.harmo(m) < k) m++; return m; }; ok([1, 2, 3, 4].map(un).join() === '4,11,31,83', 'pizzas pleines à ' + [1, 2, 3, 4].map(un)); ok([1, 2, 3, 4, 5, 6].every(k => { const l = S.paquet(k); return l.length === 2 ** k && l[l.length - 1] === 2 * l.length && l.reduce((a, d) => a + 1 / d, 0) > .5; }) && S.paquet(1).join() === '3,4' && 2 ** 10 === 1024, 'chaque paquet dépasse une moitié'); }
console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
