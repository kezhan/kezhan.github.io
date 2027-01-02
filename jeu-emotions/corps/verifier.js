// node jeu-emotions/corps/verifier.js : « Mon corps est à moi », relu sur le papier. Une seule réponse juste, tout expliqué, des phrases courtes, les dessins existent,
// aucun mot qui fait peur ou qui accuse, aucune note, et les numéros d'aide tels qu'ils ont été vérifiés (outils-jeux/sources.md).
'use strict';
const fs = require('fs'), path = require('path'), lire = f => fs.readFileSync(path.join(__dirname, f), 'utf8');
global.window = {}; ['../persos.js', '../decors.js', '../deux/enfants.js', '../deux/lieux.js', './histoires.js'].forEach(f => require(f));
const W = global.window, M = W.MonCorps, E = W.Persos.EMO, Q = W.Enfants, O = W.Decors.O, jeu = lire('jeu.js'), fautes = []; let n = 0;
const v = (ok, t) => { n++; if (!ok) fautes.push(t); }, neufs = new Set([...jeu.matchAll(/^ {2}(\w+): |, (\w+): s100\(/gm)].map(m => m[1] || m[2])), dessin = i => !!O[i] || neufs.has(i), vus = new Set();
for (const m of [1, 2, 3]) { v(M[m].length >= 5, 'marche ' + m + ' trop courte');
  for (const h of M[m]) { const ou = m + ' ' + h.id, max = [0, 110, 130, 135][m];
    v(!vus.has(h.id), ou + ' : deux fois'); vus.add(h.id); v(W.Lieux.FOND[h.lieu], ou + ' : lieu'); v(h.t.length <= max && /\?$/.test(h.q), ou + ' : texte ou question');
    v(h.c.length === (m === 1 ? 2 : 3) && h.c.filter(c => c.ok).length === 1, ou + ' : réponses'); v(new Set(h.c.map(c => c.i)).size === h.c.length, ou + ' : deux fois le même dessin');
    h.c.forEach(c => { v(c.r && c.r.length <= 165 && c.t.length <= 75, ou + ' : réponse longue ou sans explication : ' + c.t); v(dessin(c.i), ou + ' : dessin ' + c.i); });
    [h.s].concat(h.c.map(c => c.s).filter(Boolean)).forEach(s => { s.g.forEach(g => { v(Q.QUI[g[0]] && E[g[2]] && (!g[3] || !g[3].pose || Q.BRAS[g[3].pose]), ou + ' : personnage ' + g.slice(0, 3)); }); (s.o || []).forEach(o => v(dessin(o[0]), ou + ' : objet ' + o[0])); });
    const tout = JSON.stringify(h); v(!/méchant|monstre|prédateur|pédo|viol|sexe|sexuel|kidnapp|police|puni|t’est-il arrivé|'/i.test(tout), ou + ' : un mot à revoir'); } }
v(new Set([1, 2, 3].map(m => M[m].map(h => h.c.findIndex(c => c.ok)).join())).size === 3, 'la bonne réponse est toujours à la même place');
['119', '3018', '116 111', '0800 1111'].forEach(x => v(jeu.includes("n: '" + x + "'"), 'numéro ' + x)); v(!/Joueurs\.(resultat|reussir|gagner)/.test(jeu), 'le jeu note'); v((jeu.match(/setItem/g) || []).length === 1, 'autre chose que le son est gardé');
console.log(n + ' vérifications, ' + fautes.length + ' faute(s)'); fautes.forEach(f => console.log('  ' + f)); process.exit(fautes.length ? 1 : 0);
