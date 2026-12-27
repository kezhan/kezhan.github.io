// node jeu-experiences/verifier.js : textes complets, un dessin par étape et par réponse, « avec un grand » là où il le faut, liens justes, SVG bien formé.
'use strict';
const L = require('./donnees.js'), D = require('./dessins.js'), fs = require('fs'), path = require('path'); let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
const svg = (s, t) => { const pile = []; ok(!/undefined|NaN/.test(s), t + ' : valeur manquante'); (s.match(/<\/?[a-z]+[^>]*>/gi) || []).forEach(b => { if (/\/>$/.test(b)) return; const m = b.match(/^<(\/?)([a-z]+)/i); if (m[1]) ok(pile.pop() === m[2], t + ' : balises'); else pile.push(m[2]); }); ok(!pile.length, t + ' : balise ouverte'); };
ok(L.length >= 15 && new Set(L.map(x => x.i)).size === L.length, 'expériences'); ok(L.filter(x => x.d === 'chimie').length >= 3 && L.filter(x => !x.g).length >= 6, 'un peu de chimie, et assez à faire seul');
L.forEach(x => {
  ok(['physique', 'chimie'].includes(x.d) && x.n && x.a && x.q && x.t && x.m.length && x.p.length === 3, x.i + ' : complet'); ok(x.c.length === 3 && new Set(x.c).size === 3 && x.ok >= 0 && x.ok < 3, x.i + ' : réponses');
  ok(D.S[x.i] && D.S[x.i].length === x.e.length && x.e.length >= 3, x.i + ' : étapes'); x.e.forEach((e, k) => { ok(e[0].length < 150, x.i + ' étape longue ' + k); svg(D.etape(x.i, k), x.i + ' étape ' + k); }); [0, 1, 2].forEach(k => svg(D.resultat(x.i, k), x.i + ' résultat ' + k)); ok(new Set([0, 1, 2].map(k => D.resultat(x.i, k))).size === 3, x.i + ' : trois images différentes');
  ok(x.v.length === 2 && x.v.every(v => v[0] && v[2] && v[1] >= 0 && v[1] < 3 && (!v[3] || v[3].length === 3)), x.i + ' : variantes'); ok(fs.existsSync(path.join(__dirname, '..', x.j[0], 'index.html')), x.i + ' : jeu lié');
  const t = JSON.stringify([x.m, x.e]); if (/ballon|chaude|cru|coupe|trou|attache|vinaigre/i.test(t)) ok(x.g, x.i + ' : il faut un grand'); if (/ballon/i.test(JSON.stringify(x.m))) ok(/bouche|bouchon/.test(x.g), x.i + ' : ballon'); if (x.d === 'chimie') ok(/ne goûte pas/.test(x.a), x.i + ' : ne pas goûter'); if (/soleil/i.test(JSON.stringify(x.m))) ok(/Ne regarde jamais le Soleil/.test(x.a), x.i + ' : Soleil');
  ok(!/four\b|bougie|flamme|allumette|javel/i.test(JSON.stringify([x.m, x.e, x.v])), x.i + ' : rien de dangereux');
});
['donnees.js', 'jeu.js', 'index.html'].forEach(f => ok(!/\b[47] ans\b/.test(fs.readFileSync(path.join(__dirname, f), 'utf8')), f + ' : âge')); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
