// node jeu-langues/verifier.js : les mots, les sons, les règles et des milliers de leçons tirées au sort.
'use strict';
var fs = require('fs'), path = require('path'), D = require('./donnees.js'), L = require('./lecons.js'), M = D.MOTS, n = 0, rate = [], LG = L.TOUTES;
function ok(c, t) { n++; if (!c) rate.push(t); } function la(f) { return fs.existsSync(path.join(__dirname, f)); }
var graine = 7; function h() { graine = (graine * 16807) % 2147483647; return graine / 2147483647; }
// ---- chaque mot : quatre langues, du français, une image, quatre sons
Object.keys(M).forEach(function (id) {
  var m = M[id]; ok(m.e && m.fr, 'incomplet : ' + id); ok(L.duChapitre(id), 'sans chapitre : ' + id);
  LG.forEach(function (l) { ok(m[l], 'pas de ' + l + ' : ' + id); var f = 'audio/' + l + '/' + id + '.mp3'; ok(la(f) && fs.statSync(path.join(__dirname, f)).size > 2000, 'son absent ou vide : ' + f); });
  ok(Array.from(m.zh.replace(/[？]/g, '')).length === m.p.split(' ').length, 'une syllabe par caractère : ' + m.zh); ok(!/[a-z]/.test(m.zh), 'écriture chinoise : ' + m.zh);
  // la règle du n (Eifeler Regel) et les petits mots
  var a = L.article(id, 'lb'), x = L.nu(id, 'lb'); if (a === 'de' || a === 'den') ok((a === 'den') === /^[aeiouäëéöündtzh]/i.test(x), 'règle du n : ' + m.lb);
  if (/^(le |la |l’|les )/.test(m.fr)) { ok(a, 'article luxembourgeois : ' + m.lb); ok(L.article(id, 'de'), 'article allemand : ' + m.de); ok(/^(der|die|das) [A-ZÄÖÜ]/.test(m.de), 'majuscule : ' + m.de); ok(/^[A-ZÄËÉÖÜ]/.test(x), 'majuscule : ' + m.lb); }
  var an = L.article(id, 'en'); if (an) ok((an === 'an') === /^[aeiou]/.test(m.en), 'a ou an : ' + m.en);
  ok(!/'/.test(m.fr), 'apostrophe droite : ' + m.fr);
});
Object.keys(D.PHRASES).forEach(function (id) { var p = D.PHRASES[id]; ok(p.fr && /[.!?]$/.test(p.fr), 'français : ' + id); ok(p.p.split(' ').length === p.zh[0].replace(/[ _。！？]/g, '').length, 'pinyin : ' + p.zh[0]); LG.forEach(function (l) { ok(L.etiquettes(p[l][0]).length >= 3, 'phrase courte ' + id + l); ok(L.phraseJuste(id, l, L.etiquettes(p[l][0])), 'phrase refusée ' + id + l); if (l === 'zh' || p.son && l !== 'lb') ok(la('audio/' + l + '/' + id + '.mp3'), 'son de phrase : ' + l + id); }); });
D.CHAPITRES.forEach(function (c) { LG.forEach(function (l) { ok(c.astuce && c.astuce[l], 'astuce : ' + c.id + ' ' + l); if (c.verbe) ok(c.verbe[l].length === 6, 'verbe ' + c.id + l); }); var t = []; L.parties(c).forEach(function (p) { if (p !== 'Z' && !c.verbe) t = t.concat(L.contenu(c, p)); }); ok(c.verbe || t.join() === (c.genre === 'phrases' ? c.phrases : c.mots).join(), 'mots oubliés entre les leçons : ' + c.id); });
L.TOUTES.map(function (l) { return [L.LANGUES[l].ami, L.FORMES[l]]; }).forEach(function (a) { var F = a[1]; a = a[0]; ok(F[0][0] === 0 && F.every(function (x, i) { return !i || x[0] > F[i - 1][0]; }) && F[F.length - 1][0] < L.LEGENDE, 'évolutions : ' + a); F.map(function (x, i) { return i + 1; }).forEach(function (s) { ['face', 'joie'].forEach(function (p) { ok(la('images/' + a + s + '_' + p + '.webp'), 'image ' + a + s + p); }); }); });
// ---- les vraies phrases de lod.lu : un mot du cours, un son, un sens ; les calculs sont justes
var VR = D.VRAIES; ok(Object.keys(VR).length > 100, 'vraies phrases');
Object.keys(VR).forEach(function (v) {
  var p = VR[v], f = 'audio/lod/' + v + '.mp3', c = /^(\d+) ([+−×÷]) (\d+) = (\d+)$/.exec(p[2]); ok(M[p[0]], 'mot inconnu : ' + v); ok(la(f) && fs.statSync(path.join(__dirname, f)).size > 3000, 'son absent : ' + f); ok(/^[A-ZÄËÉÖÜ]/.test(p[1]) && /[.!?]$/.test(p[1]) && !/'/.test(p[1] + p[2]), 'écriture : ' + p[1]);
  if (/\d/.test(p[2])) ok(c && { '+': +c[1] + +c[3], '−': c[1] - c[3], '×': c[1] * c[3], '÷': c[1] / c[3] }[c[2]] === +c[4], 'calcul : ' + p[2]); else ok(/^[A-ZÀÉÊ].*[.!?]$/.test(p[2]), 'français : ' + p[2]);
});
fs.readdirSync(path.join(__dirname, 'audio/lod')).forEach(function (f) { ok(VR[f.slice(0, -4)], 'son en trop : ' + f); });
// ---- les petites histoires : des phrases qui existent et qui sonnent, des images toutes différentes, une seule bonne réponse
LG.forEach(function (l) { ok(L.histoires(l).length >= 8, 'histoires ' + l); L.histoires(l).forEach(function (H) {
  var P = L.pages(l, H), ou = l + ' ' + H.id; ok(P.length >= 4 && H.q.length >= 3, 'histoire courte ' + ou); ok(new Set(P.map(function (p) { return p.e; })).size === P.length, 'deux images pareilles : ' + ou);
  P.forEach(function (p) { ok(l === 'lb' ? VR[p.id] : D.PHRASES[p.id], 'phrase inconnue ' + ou + p.id); ok(la('audio/' + (l === 'lb' ? 'lod' : l) + '/' + p.id + '.mp3'), 'son ' + ou + p.id); });
  H.q.forEach(function (q) { ok(q.length === 4 && /\?$/.test(q[0]) && new Set(q).size === 4 && q.slice(1).every(function (x) { return / /.test(x); }), 'question ' + ou + q[0]); });
  [3, 5, 7, 9, 12].forEach(function (d) { L.histoire(l, H, d, h).forEach(function (q) { if (!q.choix) return; var c = q.choix.map(function (x) { return x.id || x; }); ok(c.length === (d < 5 ? 2 : 3) && new Set(c).size === c.length && c.indexOf(q.bon) >= 0, 'choix ' + ou + ' ' + c); }); });
}); });
// ---- des leçons de tous les niveaux, avec toutes les boîtes : toujours une seule bonne réponse, jamais deux fois le même son ou la même image
var vus = {};
LG.forEach(function (l) { D.CHAPITRES.forEach(function (c) { L.parties(c).forEach(function (p) { [3, 4.5, 5.5, 6.5, 8, 9.5, 12].forEach(function (d) { [0, 1, 3, 6].forEach(function (b) {
  var mots = {}; if (b) c.mots.forEach(function (x) { mots[x] = [b, 0]; }); var s = L.lecon(l, c, p, d, mots, ['cat', 'red'], h), ou = [l, c.id, p, d, b].join(' '); ok(s.length >= (c.genre === 'phrases' ? 4 : 5) && s.length <= 26, 'leçon de ' + s.length + ' pas : ' + ou);
  s.forEach(function (q) {
    vus[q.t] = 1; if (q.choix) { ok(q.choix.filter(function (x) { return x === q.bon; }).length === 1, 'bonne réponse : ' + ou + q.t); ok(q.choix.length >= 2, 'trop peu de choix : ' + ou + q.t); if (M[q.id] && q.bon === q.id) { ['e', 'nu'].forEach(function (k) { var v = q.choix.map(function (x) { return k === 'e' ? M[x].e : L.nu(x, l).toLowerCase(); }); ok(v.every(function (x, i) { return v.indexOf(x) === i; }), 'deux réponses pareilles : ' + ou + ' ' + v); }); } }
    if (/^vraie/.test(q.t)) { ok(l === 'lb', 'vraie phrase hors du luxembourgeois'); ok(q.t === 'vraieimage' ? d < 6.5 && !L.calcul(q.id) && q.choix.every(function (x) { return x === q.m || VR[q.id][1].toLowerCase().indexOf(L.nu(x, 'lb').toLowerCase()) < 0; }) : q.choix.length === 3 && new Set(q.choix.map(function (x) { return VR[x][2]; })).size === 3, 'vraie phrase : ' + ou + ' ' + q.id + ' ' + q.choix); }
    if (q.t === 'ton') { ok(q.choix.length === 3 && new Set(q.choix).size === 3, 'trois tons : ' + q.choix); ok(l === 'zh' && d >= 7, 'tons seulement en chinois'); }
    if (q.t === 'lettres') { var r = q.tuiles.slice(); ok(q.mot.split('').every(function (x) { var i = r.indexOf(x); if (i < 0) return false; r.splice(i, 1); return true; }), 'lettres : ' + q.mot); }
    if (q.t === 'phrase') ok(q.mots.every(function (x) { return q.tuiles.indexOf(x) >= 0; }), 'étiquettes : ' + ou); if (d < 6) ok(!/lettres|mot|ecoute|ton|traduire|sens|article/.test(q.t), 'à lire pour un petit : ' + ou + q.t);
  });
}); }); }); }); });
['carte', 'image', 'mot', 'ecoute', 'traduire', 'sens', 'article', 'lettres', 'modele', 'phrase', 'tableau', 'verbe', 'parle', 'ton', 'vraie', 'vraieimage'].forEach(function (t) { ok(vus[t], 'jamais posé : ' + t); });
// ---- les boîtes : un mot su s'éloigne, un mot raté revient demain
var m = {}, j = 100, i, dates = []; for (i = 0; i < 6; i++) { L.range(m, 'cat', true, j); dates.push(m.cat[1] - j); j = m.cat[1]; } ok(dates.join() === '1,2,4,8,16,30', 'rythme : ' + dates); L.range(m, 'cat', false, j); ok(m.cat[0] === 5 && m.cat[1] === j + 1, 'un oubli revient demain'); ok(L.dus(m, j).length === 0 && L.dus(m, j + 1).length === 1, 'mots à revoir');
console.log(rate.length ? rate.slice(0, 30).join('\n') + '\n' + rate.length + ' échecs' : 'Tout est bon : ' + n + ' vérifications, ' + Object.keys(M).length + ' mots en quatre langues, ' + Object.keys(D.PHRASES).length + ' phrases.'); process.exit(rate.length ? 1 : 0);
