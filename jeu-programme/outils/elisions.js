#!/usr/bin/env node
// node jeu-programme/outils/elisions.js [--tirages=60] : tire toutes les questions de toutes les classes et cherche, dans ce que l'enfant lit ou entend, une élision oubliée
// (« de arbre », « le ourson »), un mot-nombre mal formé (« vingt-troiième ») ou un mot doublé. Code 1 s'il en reste. Les phrases fausses exprès (chasse à l'erreur) sont dans PERMIS.
'use strict';
const path = require('path'), D = path.join(__dirname, '..'), N = +((process.argv.find(a => a.startsWith('--tirages=')) || '=60').split('=')[1]);
global.window = global; const L = require('../liste.js'); L.exos.forEach(f => require(path.join(D, f + '.js'))); L.programmes.forEach(f => require(path.join(D, 'programmes', f + '.js')));
const X = global.Exos.X, vu = new Map();
// pas d'élision devant un h aspiré, un nombre, « oui », « ouistiti », « y » de yaourt ; « a », « e », « o »… seuls sont des noms de lettres
const ASPIRE = /^(h(?!abi|eur|erb|eure|ier|irond|istoir|iver|omm|onn|ôpit|ôtel|uil|uit(?:re|$)|élic|ippo|armon|aleine|ameçon|orlog|umain|umid|umeur|ériss(?!on))|onz|oui|ouistiti|uhlan|yaourt|yoyo|yeti|yack|ya|yo|un(?= |$)|huit)/i, PERMIS = /^(?:de a|le a|le i|le e|le o|le u|de i|de e|de o|de u|le é|je ou)\b|^est est$|^la iii?e/i;
const FAUTE = /(?<![A-Za-zà-ÿœ’'-])(de|le|la|que|je|ne|se|me|te|jusque|lorsque|puisque) ([aeiouyàâéèêëîïôûùœh][a-zà-ÿœ’-]*)/gi, AUTRES = /troiième|neufième|cinqième|quatreième|(?<![a-zà-ÿ])(de|le|la|les|un|une|et|est) \1(?![a-zà-ÿ’-])/gi;
function voir(o, ou) { if (o == null || typeof o === 'function') return; if (typeof o === 'string') {
  const t = o.replace(/<[^>]*>/g, ' | ').replace(/[\s\u00a0\u202f]+/g, ' '); let m;
  for (const R of [FAUTE, AUTRES]) { R.lastIndex = 0; while ((m = R.exec(t))) { if (PERMIS.test(m[0]) || R === FAUTE && (ASPIRE.test(m[2]) || m[2].length < 2)) continue; const c = ou + '\t' + m[0].toLowerCase(); if (!vu.has(c)) vu.set(c, t.slice(Math.max(0, m.index - 50), m.index + 50)); } }
  return; } if (Array.isArray(o)) return o.forEach(x => voir(x, ou)); if (typeof o === 'object') Object.values(o).forEach(x => voir(x, ou)); }
global.Programmes.forEach(p => p.parties.forEach(pa => pa.lignes.forEach(l => { if (X[l[3]]) for (let k = 0; k < 5; k++) for (let i = 0; i < N; i++) voir(X[l[3]](k), p.id + ' ' + l[3]); })));
for (const [c, t] of vu) console.log(c + '\t… ' + t + ' …'); console.log(vu.size + ' élision(s) ou mot(s) à revoir.'); process.exit(vu.size ? 1 : 0);
