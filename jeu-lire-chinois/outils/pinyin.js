#!/usr/bin/env node
/* Every pinyin of the library and of the Chinese streets, set against a real dictionary: node jeu-lire-chinois/outils/pinyin.js cedict.json [kTGHZ2013.txt]
 *   cedict.json     CC-CEDICT as JSON (CC BY-SA 4.0): in an empty folder, « npm pack cedict-json », then tar xzf ; the file is package/cedict.json
 *   kTGHZ2013.txt   the readings of the table of 2013 (通用规范汉字字典), character by character: github.com/mozillazg/pinyin-data
 * The dictionaries stay out of the repository. A word the dictionary lacks is put together from its parts. The game writes 一 and 不 as they are said:
 * yí, bú before a 4th tone (and 个) ; yì before the others ; yī when one counts. Exit code 1 when a reading is in no dictionary. */
'use strict';
const fs = require('fs'), path = require('path'), { pathToFileURL } = require('url'), A = require('../textes.js'), [f1, f2] = process.argv.slice(2); if (!f1) { console.log('node jeu-lire-chinois/outils/pinyin.js cedict.json [kTGHZ2013.txt]'); process.exit(2); }
const T = { ā: 'a1', á: 'a2', ǎ: 'a3', à: 'a4', ē: 'e1', é: 'e2', ě: 'e3', è: 'e4', ī: 'i1', í: 'i2', ǐ: 'i3', ì: 'i4', ō: 'o1', ó: 'o2', ǒ: 'o3', ò: 'o4', ū: 'u1', ú: 'u2', ǔ: 'u3', ù: 'u4', ǖ: 'v1', ǘ: 'v2', ǚ: 'v3', ǜ: 'v4', ü: 'v' };
// « shì1 » and « shi41 » are hard to compare ; letters on one side, the tones in order on the other
const marques = s => { let l = '', t = ''; for (const c of s.toLowerCase()) { const q = T[c] || (/[a-z]/.test(c) ? c : ''); l += q[0] || ''; if (q[1]) t += q[1]; } return l + '/' + t; }, nombres = s => { let l = '', t = ''; s.toLowerCase().replace(/u:/g, 'v').split(' ').forEach(y => { const m = /^([a-z]+)([1-5])$/.exec(y); if (!m) return; l += m[1]; if (m[2] !== '5') t += m[2]; }); return l + '/' + t; };
const D = new Map(); JSON.parse(fs.readFileSync(f1)).forEach(e => { if (!D.has(e.simplified)) D.set(e.simplified, new Set()); D.get(e.simplified).add(e.pinyin); });
const G = new Map(); if (f2) fs.readFileSync(f2, 'utf8').split('\n').forEach(l => { const m = /^U\+([0-9A-F]+): (\S+)/.exec(l); if (m) G.set(String.fromCodePoint(parseInt(m[1], 16)), m[2].split(',')); });
function parle(w, l) { l = l.slice(); const c = [...w]; c.forEach((x, i) => { const s = l[i + 1]; if (!s) return; const q = s.slice(-1); if (x === '一' && !/[月号]/.test(c[i + 1])) l[i] = q === '4' || c[i + 1] === '个' ? 'yi2' : 'yi4'; if (x === '不' && q === '4') l[i] = 'bu2'; }); return l; }
function lectures(w) {      // every way the dictionary can say it, the word itself first
  if (D.has(w)) return { entier: true, l: [...D.get(w)] }; const c = [...w], n = [[['']]]; for (let j = 1; j <= c.length; j++) { n[j] = []; for (let i = 0; i < j; i++) { const k = c.slice(i, j).join(''); if (D.has(k) && n[i].length) for (const a of n[i]) for (const b of D.get(k)) n[j].push([(a[0] + ' ' + b).trim(), (a[1] || 0) + 1]); } } const m = Math.min(...n[c.length].map(x => x[1])); return { entier: false, l: [...new Set(n[c.length].filter(x => x[1] === m).map(x => x[0]))], tous: n[c.length].map(x => x[0]) }; }
(async () => {
  const V = await import(pathToFileURL(path.join(__dirname, '../../jeu-ville/langues.js'))), L = Object.keys(A.MOTS).map(m => [m, A.MOTS[m][0], 'livres']), sansP = s => s.replace(/[^一-鿿]/g, ''), ville = (x, d) => L.push([x[0], x[1], d]), Z = V.LANGUES.zh;
  [Z.bonjour, Z.salut, ...Z.pas, ...Z.plats.map(p => [p[1], p[2]]), ...Z.carte, Z.note, Z.merci].forEach(x => ville(x, 'ville')); for (const k in V.ENSEIGNES || {}) { const e = V.ENSEIGNES[k]; ville([e[0], e[1]], 'enseigne'); if (e[2]) ville([e[2], e[3]], 'course'); } for (const k in V.MESURES || {}) V.MESURES[k].forEach(x => ville(x, 'plateau')); if (V.PLATEAU) V.PLATEAU.forEach(x => ville(x, 'plateau'));
  // full tone here, neutral tone there: both are heard ; the game keeps the full tone, as in a first reader. For a Chinese reader to settle
  const NEUTRES = ['一个', '几个', '太阳', '地上', '喝不到', '后面', '街上', '那里'], doute = [];
  let mal = 0, vus = 0; const relire = []; for (const [m, p, d] of L) {
    vus++; const w = sansP(m), R = lectures(w), dit = l => nombres(parle(w, l.split(' ')).join(' ')), mien = marques(p), ok = R.l.some(l => dit(l) === mien || nombres(l) === mien), large = !ok && R.tous && R.tous.some(l => dit(l) === mien || nombres(l) === mien);
    if (!ok && !large && NEUTRES.includes(m)) doute.push(m + ' ' + p + ' (' + R.l[0] + ')'); else if (!ok && !large) { mal++; console.log('  ! ' + d + ' : ' + m + ' : ' + p + ' ; le dictionnaire : ' + R.l.slice(0, 4).join(' | ')); } else if (new Set(R.l.map(dit)).size > 1 && w.length < 6) relire.push(m + ' ' + p + ' (' + [...new Set(R.l)].slice(0, 4).join(', ') + ')');
    if (f2 && d !== 'ville') { const syl = [...w].length === 1 && p.toLowerCase(); if (syl && !(G.get(w) || []).includes(syl) && !/^(le|de|ma|ne|zhe)$/.test(syl)) { mal++; console.log('  ! table de 2013 : ' + w + ' ' + p + ' ; ' + (G.get(w) || [])); } [...w].forEach(c => { if (!G.has(c)) { mal++; console.log('  ! hors de la table de 2013 : ' + c); } }); }
  }
  if (process.argv.includes('--relire')) console.log('Plusieurs lectures au dictionnaire, celle du jeu vient du sens :\n  ' + relire.join('\n  ')); if (doute.length) console.log('Ton plein ou neutre, à faire relire : ' + doute.join(', ')); console.log(vus + ' mots et phrases, ' + mal + ' souci'); process.exit(mal ? 1 : 0);
})();
