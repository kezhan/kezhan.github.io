#!/usr/bin/env node
// The texts, the words and the pictures hold together: node jeu-lire-chinois/verifier.js
'use strict';
const A = require('./textes.js'), D = require('./dessins.js'), tons = /[āáǎàēéěèīíǐìōóǒòūúǔùǖǘǚǜ]/, neutres = ['了', '的', '着', '吗', '得']; let n = 0, mal = 0; const ok = (v, t) => { n++; if (!v) { mal++; console.log('  ! ' + t); } };
const ids = new Set(), sert = new Set(), mot = (m, d) => { sert.add(m); ok(A.MOTS[m], d + ' : mot sans pinyin : ' + m); };
for (const t of A.TEXTES) {
  ok(!ids.has(t.id), 'deux fois ' + t.id); ids.add(t.id); ok([1, 2, 3].includes(t.an) && t.fr && t.sais, t.id + ' : complet'); D.scene(t.vignette); ok(!t.poeme || t.qui && t.quiFr && t.lignes.length === 4, t.id + ' : le poème a son auteur et ses quatre vers'); A.mots(t.t).forEach(m => mot(m, t.id));
  ok(t.lignes.length >= 3 && t.lignes.length <= 4, t.id + ' : trois ou quatre lignes'); t.lignes.forEach(l => { ok(l.length === 2 && l[1], t.id + ' : le sens'); A.mots(l[0]).forEach(m => A.PONCT.test(m) || mot(m, t.id)); ok(/[，。！？”]$/.test(l[0]), t.id + ' : la ponctuation'); });
  ok(t.jeux.length >= 4 || t.id === 'x', t.id + ' : au moins quatre jeux');
  for (const g of t.jeux) {
    const d = t.id + ' ' + g[0];
    if (g[0] === 'image') { ok(t.lignes[g[1]] && new Set(g.slice(2)).size === 3, d); g.slice(2).forEach(s => { ok(!/undefined|NaN/.test(D.scene(s)), d + ' : ' + s); }); }
    else if (g[0] === 'trou') { const l = A.mots(t.lignes[g[1]][0]); ok(l.includes(g[2]) && new Set(g.slice(2)).size === 3, d + ' : ' + g[2]); g.slice(2).forEach(m => mot(m, d)); }
    else if (g[0] === 'ordre') { const l = A.mots(t.lignes[g[1]][0]).filter(m => !A.PONCT.test(m)); ok(l.length >= 3 && l.length <= 7, d + ' : ' + l.length + ' mots'); (A.AUSSI[l.join(' ')] || []).forEach(s => ok(s.split(' ').sort().join() === l.slice().sort().join(), d + ' : autre ordre')); }
    else if (g[0] === 'pense') ok(g.length === 6 && g.every(Boolean) && new Set(g.slice(2, 5)).size === 3, d); else ok(false, d + ' inconnu');
  }
}
Object.keys(A.MOTS).forEach(m => { const [p, f] = A.MOTS[m]; ok(sert.has(m), 'mot jamais lu : ' + m); ok(f, m + ' : sens'); ok(tons.test(p) || neutres.includes(m), m + ' : le ton manque : ' + p); ok((p.match(/[āáǎàēéěèīíǐìōóǒòūúǔùǖǘǚǜaeiouü]+/g) || []).length <= m.length * 2, m + ' : ' + p); });
console.log(n + ' contrôles, ' + mal + ' souci'); process.exit(mal ? 1 : 0);
