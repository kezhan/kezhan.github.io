// node jeu-braille/verifier.js : chaque signe contre une table d'ailleurs (outils/table-liblouis.txt) et contre les noms Unicode, la règle des quatre rangées, chaque pas de chaque niveau, les textes, les sources, les liens. Une seconde.
'use strict';
const P = require('./points.js'), L = require('./lecons.js'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'), lu = f => fs.readFileSync(path.join(R, f), 'utf8'); let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };

/* ---------- les signes ---------- */
const table = {}; lu('jeu-braille/outils/table-liblouis.txt').split('\n').filter(l => l && l[0] !== '#').forEach(l => { const [c, p] = l.split(' '); if (c.length === 2) { table[c[1]] = p; ok(c[0].toLowerCase() === c[1], c); } else table[c] = p; });
const lettres = P.RANGS.join(''); ok(lettres.length === 40 && new Set(lettres).size === 40, 'quarante lettres'); 'abcdefghijklmnopqrstuvwxyzàâçéèêëîïôûùüœ'.split('').forEach(c => ok(P.points(c) && P.points(c).join('') === table[c], c + ' : ' + P.points(c) + ' ici, ' + table[c] + ' dans l’autre table')); ok(P.points('-').join('') === table['-'] && P.points('’').join('') === table['’'], 'tiret et apostrophe'); ok(table.majuscule === '46', 'le signe de majuscule : 4 et 6');
Object.keys(table).filter(c => c.length === 1).forEach(c => ok(P.points(c), c + ' : dans l’autre table, pas ici')); ok(new Set(P.tous.map(c => P.cle(P.points(c)))).size === P.tous.length, 'deux signes pareils');
P.RANGS.forEach((r, i) => r.split('').forEach((c, k) => { const d = P.points(c), h = d.filter(p => p !== 3 && p !== 6).join(''), b = d.filter(p => p === 3 || p === 6).join(''); ok(h === P.points(P.RANGS[0][k]).join('') && b === ['', '3', '36', '6'][i], c + ' suit la règle'); }));
ok(P.miroir(P.points('r')).join('') === P.points('w').join('') && P.miroir(P.points('e')).join('') === P.points('i').join(''), 'les miroirs : r et w, e et i'); ok(P.points('é').length === 6, 'é a six points'); ok(P.unicode('braille') === '⠃⠗⠁⠊⠇⠇⠑', 'écrit en Unicode');
const vus = new Set(); for (let i = 0; i < 64; i++) vus.add([1, 2, 3, 4, 5, 6].filter(p => i >> (p - 1) & 1).join('')); ok(vus.size === 64 && 2 * 2 * 2 * 2 * 2 * 2 === 64, 'soixante-quatre dessins');
for (let i = 0; i < 3000; i++) { let t = ''; for (let k = 0; k < 24; k++) t += P.tous[(i * 7 + k * k * 13 + k * i) % P.tous.length]; t = P.propre(t); ok(P.lire(P.unicode(t)) === t, 'aller et retour : ' + t); } [['  ZOÉ ', 'zoé'], ['Jean-Loup', 'jean-loup'], ["l'été", 'l’été'], ['Peña 3', 'pena'], ['<b>', 'b'], [null, ''], ['a  b', 'a b']].forEach(x => ok(P.propre(x[0]) === x[1], 'propre ' + x));

/* ---------- les pas, à tous les niveaux ---------- */
const bulle = (t, x, max) => ok(typeof t === 'string' && t.length > 3 && t.length <= max && /[.!?…]$/.test(t) && !/ {2}|\w'\w|undefined|pauvre|malheureu|triste|handicap/i.test(t), x + ' : « ' + t + ' » (' + String(t).length + ')'), vues = new Set();
ok(L.CHEMINS.length === 6, 'six chemins, six points');
L.CHEMINS.forEach(c => {
  ok(c.nom.length <= 11 && fs.existsSync(path.join(R, 'jeu-braille', c.suite[0].split('#')[0], 'index.html')), c.id + ' : le lien ' + c.suite[0]); bulle(c.dit, c.id, 40); bulle(c.retenir, c.id, 70); let avant = 0;
  for (let v = 3; v <= 14; v++) {
    const l = L.pas(c.id, v); ok(l.length >= avant && l.length >= 2 && l.length <= 9, c.id + ' au niveau ' + v + ' : ' + l.length + ' pas'); avant = l.length;
    l.forEach((x, i) => {
      const o = c.id + ' ' + v + '/' + (i + 1); bulle(x.dit, o, 150); bulle(x.oui, o, 215);
      if (x.t === 'pose') { ok(x.but.length && x.but.every(p => p >= 1 && p <= 6) && (x.modele === 1 || x.aide), o + ' : but et indice'); if (x.c && !x.retourne) ok(P.cle(x.but) === P.cle(P.points(x.c)), o + ' : la lettre ' + x.c); if (x.retourne) ok(P.cle(P.miroir(x.but)) === P.cle(P.points(x.c)), o + ' : à l’envers'); }
      if (x.t === 'choix') { ok(new Set(x.rep.map(r => r[0])).size === 3 && x.rep.length === 3 || x.rep.length === 2, o + ' : les réponses'); if (!x.pari) x.rep.slice(1).forEach(r => bulle(r[1], o + ' ' + r[0], 90)); if (x.vue && x.vue[0] === 'm') { ok(x.vue[1] === x.rep[0][0], o + ' : le mot'); x.rep.forEach(r => ok(P.propre(r[0]) === r[0], o + ' ' + r[0])); if (v <= 5) ok(/^[a-j]+$/.test(x.vue[1]), o + ' : les petits lisent de a à j'); } if (x.vue && x.vue[0] === 'i') vues.add(x.vue[1]); }
      if (x.t === 'doigt') ok(x.rep[0] === x.c && new Set(x.rep.map(q => P.cle(P.points(q)))).size === 3, o + ' : au doigt');
    });
  }
});
// la règle ne se dit qu'après avoir été trouvée : aucune consigne de la règle ne la donne
L.pas('regle', 10).filter(x => x.t === 'pose').forEach(x => ok(!/point (3|6)|points 3/.test(x.dit), 'la consigne donne la réponse : ' + x.dit));
const jeu = lu('jeu-braille/jeu.js'); vues.forEach(i => ok(new RegExp('\\b' + i + ': function').test(jeu), 'image ' + i)); ok(!/main|signe des/.test((/mains: function[^\n]*/.exec(jeu) || [''])[0].replace('mains: function', '')), 'aucun signe des mains n’est dessiné');
const page = lu('jeu-braille/index.html'); [...page.matchAll(/(?:href|src)="(\.\.?\/[^"#?]+|[a-z]+\.(?:js|css))/g)].forEach(m => ok(fs.existsSync(path.join(__dirname, m[1])), 'la page appelle ' + m[1])); ok(!/https?:/.test(page + lu('jeu-braille/style.css') + jeu.replace("'http", '')), 'rien ne vient d’ailleurs');
const src = (lu('outils-jeux/sources.md').split('## Six points pour tout écrire (`jeu-braille`)')[1] || '').split('\n## ')[0]; ['1809', '1829', 'Barbier', '1815', 'liblouis', 'médicament', 'ascenseur', '2005', '114', 'extrait'].forEach(m => ok(src.includes(m), 'sources.md : ' + m));
console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
