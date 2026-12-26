// node jeu-programme/verifier.js : les programmes sont complets, et chaque question tirée a une seule bonne réponse, recalculée ici d'après la consigne quand c'est possible.
'use strict';
var fs = require('fs'), path = require('path'), n = 0, rates = 0, D = __dirname;
function ok(v, t) { n++; if (!v) { rates++; if (rates < 25) console.log('  ✗ ' + t); } }
global.window = global; require('./exos.js'); fs.readdirSync(path.join(D, 'programmes')).forEach(function (f) { require('./programmes/' + f); });
var X = Exos.X, vus = {}, L = {}, i; for (i = 0; i <= 100; i++) L[Exos.lettres(i)] = i; ok(Object.keys(L).length === 101, 'les nombres en lettres sont tous différents');
[[21, 'vingt-et-un'], [71, 'soixante-et-onze'], [77, 'soixante-dix-sept'], [80, 'quatre-vingts'], [81, 'quatre-vingt-un'], [91, 'quatre-vingt-onze'], [99, 'quatre-vingt-dix-neuf'], [100, 'cent']].forEach(function (x) { ok(Exos.lettres(x[0]) === x[1], x.join(' ')); });
Programmes.forEach(function (p) {
  var ids = {}; ok(/^https:\/\//.test(p.source.url) && p.source.titre, p.id + ' : une source'); p.parties.forEach(function (pa) { pa.lignes.forEach(function (l) {
    ok(l.length === 6 && !ids[l[0]], 'ligne ' + l[0]); ids[l[0]] = 1; ok(X[l[3]], l[0] + ' : exercice ' + l[3]); vus[l[3]] = 1; ok(!l[4] || fs.existsSync(path.join(D, '..', l[4], 'index.html')), l[0] + ' : le jeu ' + l[4] + ' existe'); ok(l[5].length > 25 && l[5].length < 125, l[0] + ' : essai trop court ou trop long (' + l[5].length + ')'); ok(!/'/.test(l[1] + l[2] + l[5]), l[0] + ' : apostrophe droite'); }); });
});
Object.keys(X).forEach(function (x) { ok(vus[x], 'exercice sans ligne : ' + x); });
// un calcul écrit « 32 + 4 » ou « 50 − 6 »
function calcul(t) { t = t.replace(/<[^>]*>/g, ' ').replace(/\u00a0/g, ' '); var m = t.replace(/\s/g, '').split(/([+−])/); return m.reduce(function (s, x, j) { return j % 2 ? s : j ? m[j - 1] === '+' ? s + +x : s - x : +x; }, 0); }
function refaire(id, k, q) {      // la réponse retrouvée à partir de ce que lit l'enfant ; undefined : rien à refaire
  var t = (q.dit + ' ' + (q.vue || '')).replace(/\u00a0/g, ' '), m = q.dit.match(/\d+/g) || [], v = m.map(Number), g = (q.vue || '').replace(/<[^>]*>/g, ' ').replace(/\s+/g, ' ').trim();
  switch (id) {
    case 'pm2': case 'pm10': case 'pmdiz': case 'petit': case 'plus9': case 'deux': case 'casser': return /moins/.test(q.dit) ? v[0] - v[1] : v[0] + v[1];
    case 'complement': return v[1] - v[0]; case 'moitie': return v[0] / 2; case 'doubles': return /double de \d/.test(q.dit) ? v[0] * 2 : v[0] / 2;
    case 'tables': var e = g.split('='), c = function (z) { return z.trim().split('+'); }, tr = e[0].indexOf('?') >= 0 ? 0 : 1, a = c(e[tr]), b = c(e[1 - tr]), s = b.reduce(function (y, z) { return y + +z; }, 0); return a.reduce(function (y, z) { return z.trim() === '?' ? y : y - z; }, s);
    case 'posee': return (q.vue.match(/x="(\d+)" y="(\d+)" font-size="30"[^>]*>(\d)/g) || []).reduce(function (y, z) { var w = /x="(\d+)".*>(\d)$/.exec(z); return y + (w[1] === '66' ? 10 : 1) * w[2]; }, 0);
    case 'suite': var f = g.split(' '), h = f.indexOf('?'), o = f.map(Number), z1 = h > 1 ? [0, 1] : [3, 4]; return o[z1[0]] + (o[z1[1]] - o[z1[0]]) * (h - z1[0]);
    case 'fois': return k > 2 ? v[0] * v[1] : undefined; case 'bourse': return (q.vue.match(/>(\d+)(?:\u00a0€)?<\/text>/g) || []).reduce(function (y, z) { return y + +z.match(/\d+/)[0]; }, 0);
    case 'cent': return q.type !== 'nombre' ? undefined : k === 0 ? 100 : 100 - +(k === 4 ? v[0] : g.match(/\d+/)[0]); case 'droite': case 'aiguilles': return undefined;
    case 'compter': return (q.vue.match(/fill="#(?:f7c552|8fd0f0|2f8fd0)"/g) || []).length; case 'pb1': return [v[0] + v[1], v[0] - v[1], v[0] - v[1], v[0] + v[1], v[0] + v[1] + v[2]][k]; case 'pb2': return [v[0] - v[1] + v[2], v[0] + v[1] + v[2], v[0] - v[1] - v[2]][[0, 1, 2, 0, 1][k]]; case 'pb3': return k < 2 ? v[0] * v[1] : Math.max(v[0], v[1]) / Math.min(v[0], v[1]);
    case 'rendre': return k === 1 ? v[0] + v[1] : k === 3 ? v[1] - v[0] : v[1] - v[0]; case 'face': return k < 2 ? 6 : undefined; case 'devant': var r = 0; for (var j = 1; j < 21; j++) if (t.indexOf(' le ' + Exos.rang(j) + ' dans') >= 0 || t.indexOf(' le ' + Exos.rang(j) + '. ') >= 0) r = j; return k % 3 === 2 ? v[0] + 1 : k % 3 ? v[0] - r : r - 1;
  }
}
Object.keys(X).forEach(function (id) { for (var k = 0; k < 5; k++) { var dits = {}, tirs = 160; for (var t = 0; t < tirs; t++) {
  var q = X[id](k), ou = id + ' k' + k + ' : ', txt = JSON.stringify(q); dits[txt] = 1;
  ok(q.dit && q.dit.length < 230 && q.aide, ou + 'consigne et explication'); ok(!/undefined|NaN|null|\[object/.test(txt), ou + 'texte abîmé ' + (txt.match(/.{30}(undefined|NaN|null|\[object).{10}/) || [''])[0]); ok(!/[^\w=]'[^\w]|\w'\w/.test(q.dit + q.aide), ou + 'apostrophe droite'); ok(!/\b1 (?:barre|cube|case|personne|unité|dizaine|face|billet)s\b/.test((q.dit + q.aide).replace(/\u00a0/g, ' ')), ou + 'pluriel : ' + q.dit + q.aide);
  if (id !== 'cent') (q.dit.match(/\d+/g) || []).forEach(function (x) { ok(+x <= 100, ou + 'nombre au-delà de cent'); });
  if (q.type === 'choix') { var noms = q.options.map(function (o) { return o.t || o.n; }); ok(q.options.length > 1 && q.options.length < 5 && q.options[q.bon], ou + 'choix'); ok(noms.every(function (x, j) { return x && noms.indexOf(x) === j; }), ou + 'deux réponses pareilles ' + noms); }
  else if (q.type === 'nombre') ok(q.bon === Math.round(q.bon) && q.bon >= 0 && q.bon <= 100, ou + 'réponse ' + q.bon);
  else if (q.type === 'touche') { var c = q.vue.match(/data-k="[^"]*"/g); ok(c.length > 1 && c.filter(function (x) { return x === 'data-k="' + q.bon + '"'; }).length === 1, ou + 'une cible et une seule'); }
  else if (q.type === 'ordre') ok(q.bon.slice().sort().join() === q.items.map(function (x, j) { return j; }).join(), ou + 'ordre');
  else if (q.type === 'monnaie') { var m = Exos.moins(q.bon, q.pieces); ok(m && m.reduce(function (a, b) { return a + b; }, 0) === q.bon && m.length < 13 && (!q.max || m.length === q.max), ou + 'somme impossible'); }
  else if (q.type === 'points') { ok(q.juste(q.sol) && q.sol.length === q.n && q.sol.every(function (x) { return x >= 0 && x < q.l * q.h; }), ou + 'la solution est juste'); ok(!q.juste([]) && !q.juste([q.sol[0], q.sol[0]]), ou + 'une fausse solution passe'); }
  else if (q.type === 'robot') { var p = q.depart; q.sol.forEach(function (x) { p = Exos.pas(p, x); }); ok(p[0] === q.but[0] && p[1] === q.but[1] && q.sol.length <= 10 && q.sol.filter(function (x) { return x !== 'a'; }).length <= 2, ou + 'programme'); }
  else if (q.type === 'multi') Object.keys(q.bon).forEach(function (g) { ok(q.options.filter(function (o) { return o.g === g; }).length >= q.bon[g], ou + 'faces'); });
  else if (q.type === 'cubes') ok(Exos.visible(q.modele) && q.modele.some(Boolean), ou + 'modèle'); else if (q.type === 'barres') ok(q.bon.every(function (x) { return x > 0 && x < 9; }), ou + 'barres'); else ok(q.type === 'construire' && q.bon % 1 === 0, ou + 'type ' + q.type);
  if (id === 'ranger') { var suite = q.bon.map(function (x) { return +q.items[x].t; }); ok(suite.every(function (x, j) { return !j || (/décroissant/.test(q.dit) ? x < suite[j - 1] : x > suite[j - 1]); }), ou + suite); }
  if (id === 'sens' && k < 3 || id === 'symboles' && k === 2) ok(q.options.filter(function (o) { return calcul(o.t) === calcul(q.options[q.bon].t); }).length === 1, ou + 'deux bons calculs');
  if (id === 'symboles' && k > 2) { var cote = q.vue.replace(/<[^>]*>/g, '').split('='); ok((calcul(cote[0]) === calcul(cote[1])) === (q.options[q.bon].t === 'vrai'), ou + cote); }
  if (id === 'comparer' && k < 2) { var w = q.dit.match(/\d+/g).map(Number); ok(q.options[q.bon].t === (w[0] < w[1] ? '<' : w[0] > w[1] ? '>' : '='), ou + w); } if (id === 'comparer' && k === 2) { w = q.dit.match(/\d+/g).map(Number); ok(q.options.filter(function (o) { return +o.t > w[0] && +o.t < w[1]; }).length === 1, ou + 'deux nombres conviennent'); }
  var v = refaire(id, k, q); if (v !== undefined) ok((q.type === 'choix' ? +q.options[q.bon].t : q.bon) === v, ou + q.dit + ' donne ' + q.bon + ', recalculé ' + v);
} } });
var js = fs.readFileSync(path.join(D, 'jeu.js'), 'utf8'), html = fs.readFileSync(path.join(D, 'index.html'), 'utf8'); ok(js.indexOf('JR.resultat') < js.indexOf('garder(); } p = '), 'l’avis part avant la sauvegarde'); ok(!/\d+ ans/.test(html + js), 'aucun âge écrit'); Programmes.forEach(function (p) { ok(html.indexOf('programmes/' + p.id + '.js') > 0, p.id + ' est chargé'); });
console.log(n + ' contrôles, ' + (rates ? rates + ' ratés' : 'tout est bon')); process.exit(rates ? 1 : 0);
