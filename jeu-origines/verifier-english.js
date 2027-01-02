// node jeu-origines/verifier-english.js : le cours anglais (english.js) : les histoires, leurs liens, leurs objets, leurs gestes joués sans écran, les sources. Quelques secondes.
'use strict';
const fs = require('fs'), path = require('path'); global.window = global; const D = global.Dessins = require('../jeu-musee/dessins.js'); global.Objets = require('./objets.js'); global.Gestes = require('./gestes.js'); const HF = global.Petites = require('./histoires.js'), E = (delete require.cache[require.resolve('./english.js')], require('./english.js')), H = E.H, G = E.G, X = E.X, V = require('./vraies.js'); let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v && ko++ < 60) console.log('✗ ' + t); }, lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), bon = t => typeof t === 'string' && t.length > 0 && !/NaN|undefined|null|Infinity|\[object/.test(t), phrase = (t, x, max) => ok(bon(t) && !/'|  |[«»]| [?!:;]|[àâçèêîôûœ]/.test(t.replace(/é|à Dieu|, à and|Écureuil/g, 'x')) && t.length <= max, x + ' : ' + (t && t.length) + ' « ' + t + ' »');
const JEUX = {}; new Function('window', lu('../ile-des-jeux/jeux.js'))(JEUX); const dossiers = JEUX.ILE_DES_JEUX.jeux.map(j => j.dossier), src = lu('../outils-jeux/sources.md').split(/^## /m).find(t => /^The trunk of little stories/.test(t)) || '';

ok(H.L.length === 24 && new Set(H.L.map(h => h.id)).size === 24, 'vingt-quatre histoires, chacune son id'); { const R = H.RAYONS.flatMap(r => r[2]); ok(R.length === H.L.length && R.every(H.un) && new Set(R).size === R.length, 'chaque histoire est sur une étagère'); H.RAYONS.forEach(r => phrase(r[0], 'étagère', 26)); }
const petits = (lu('jeu.js').match(/ANGLAIS = '([^']+)'/) || [])[1] || ''; H.L.forEach(h => ok(HF.un(h.id) || petits.includes(' ' + h.id + ' '), h.id + ' : jeu.js doit le garder quand la page est en français'));
H.L.forEach(h => {
  const x = h.id; ok(/^[a-z]+$/.test(x) && h.niv >= 3 && h.niv <= 10, x + ' : id et niveau'); phrase(h.nom, x, 24); phrase(h.etonne, x, 150); ok(/\?$/.test(h.etonne), x + ' : une question'); ok(h.paris.length === 3 && new Set(h.paris).size === 3 && h.juste >= 0 && h.juste < 3, x + ' : trois idées'); h.paris.forEach(p => phrase(p, x, 48)); phrase(h.trouve, x, 130); phrase(h.c, x, 230); phrase(h.l, x, 340); ok(h.l.length > h.c.length, x + ' : la longue est plus longue');
  ok(/^(oui|tradition|discute)$/.test(h.sur) && (h.sur === 'oui') === !h.doute, x + ' : ce qui n’est pas sûr se dit'); if (h.doute) phrase(h.doute, x, 190);
  ok(h.encore.length >= 2, x + ' : au moins deux fonds'); h.encore.forEach(e => { ok(/[?!]$/.test(e[0]), x + ' : ' + e[0]); phrase(e[0], x, 100); phrase(e[1], x, 170); phrase(e[2], x, 370); ok(e[2].length > e[1].length, x + ' : la longue est plus longue : ' + e[0]); if (e[3]) ok(/^No!/.test(e[1]) && /^No!/.test(e[2]), x + ' : la légende est démasquée'); });
  h.jeux.forEach(j => ok(dossiers.includes(j), x + ' : le jeu ' + j)); ok(bon(X.un(x)) && X.un(x).length > 200, x + ' : son objet'); ok(typeof G.G[x] === 'function', x + ' : son geste'); ok(src.includes('`' + x + '`'), 'sources : ' + x); ok(H.ESSAIS[x], x + ' : un essai en vrai'); if (V[x]) ok(V[x].en, x + ' : la légende anglaise de son image');
  const l = H.liens(x); ok(l.length >= 2 && l.length <= 7 && l.some(k => !k.jeu) && l.every(k => k.nom), x + ' : ses liens (' + l.length + ')');
});
H.LIENS.forEach(k => { ok(k.length === 3 && H.un(k[0]) && k[0] !== k[1] && (H.un(k[1]) || H.JEUX[k[1]]), 'lien ' + k[0] + ' ' + k[1]); phrase(k[2], 'lien ' + k[0] + ' ' + k[1], 100); }); ok(new Set(H.LIENS.map(k => k.slice(0, 2).sort().join())).size === H.LIENS.length, 'un lien en double');
Object.keys(H.JEUX).forEach(j => ok(dossiers.includes(j) && H.LIENS.some(k => k[1] === j), 'jeu ' + j)); Object.keys(H.ESSAIS).forEach(i => { ok(H.un(i), 'essai ' + i); phrase(H.ESSAIS[i], 'essai ' + i, 200); }); { const vu = new Set(['septembre']); vu.forEach(i => H.liens(i).forEach(k => { if (!k.jeu) vu.add(k.id); })); ok(vu.size === H.L.length, 'histoires isolées : ' + H.L.filter(h => !vu.has(h.id)).map(h => h.id)); }
ok(Object.keys(G.G).every(H.un) && Object.keys(X.O).every(H.un), 'ni geste ni objet orphelin'); ok([0, 1, 2].every(k => { const c = H.L.filter(h => h.juste === k).length; return c >= 5 && c < H.L.length * 0.5; }), 'la bonne idée change de place');

const touches = {};
function etat(id, m, x) {
  const s = m.svg(); ok(bon(s) && s.length > 500, id + x + ' : dessin'); ok((s.match(/<g[ >]/g) || []).length === (s.match(/<\/g>/g) || []).length, id + x + ' : groupes fermés'); (s.match(/font-size="[\d.]+"/g) || []).forEach(f => ok(+f.slice(11, -1) >= 14.4, id + x + ' : trop petit ' + f));
  const z = m.zones(), b = m.boutons(), c = m.curseur(); ok(m.fini || z.length + b.length + (c ? 1 : 0) > 0, id + x + ' : rien à toucher'); ok(new Set(z.concat(b).map(k => k.id)).size === z.length + b.length, id + x + ' : deux touches du même nom'); if (c) { ok(c.min <= c.v && c.v <= c.max, id + x + ' : curseur'); phrase(c.nom, id, 34); phrase(c.dit, id, 60); }
  z.forEach(k => ok(k.nom && k.l >= 60 && k.h >= 60 && k.x - k.l / 2 >= -1 && k.x + k.l / 2 <= 361 && k.y - k.h / 2 >= -1 && k.y + k.h / 2 <= 301, id + x + ' : zone ' + k.id + ' ' + [k.x, k.y, k.l, k.h].map(Math.round))); z.forEach((k, i) => z.slice(i + 1).forEach(j => ok(Math.abs(k.x - j.x) >= (k.l + j.l) / 2 - 1.5 || Math.abs(k.y - j.y) >= (k.h + j.h) / 2 - 1.5, id + x + ' : ' + k.id + ' recouvre ' + j.id)));
  return z.concat(b).map(k => k.id);
}
H.L.forEach(h => {
  for (let g = 1; g <= 40; g++) {
    const A = D.alea(g), m = G.cree(h.id, D.alea(g + 90)); let k = 0; if (g === 1) phrase(m.dit, h.id + ' consigne', 175);
    while (!m.fini && k++ < 400) {
      const l = etat(h.id, m, ' ' + g + '.' + k), c = m.curseur(); let r; if (g === 1) { ok(m.touche('chat') === null, h.id + ' : une touche inconnue'); const s = m.suite(); ok(typeof s === 'object' ? !!c && s.v >= c.min && s.v <= c.max : l.includes(s), h.id + ' : la suite se voit ' + JSON.stringify(s)); }
      if (g % 2) r = G.avance(m); else if (c && (!l.length || A() < 0.5)) { const v = c.min + Math.floor(A() * (c.max - c.min + 1)); m.regle(v, false); ok(!m.fini, h.id + ' : on ne juge pas avant de lâcher'); r = A() < 0.3 ? m.regle(m.suite().v, true) : m.regle(v, true); } else r = m.touche(l[Math.floor(A() * l.length)]);
      if (g % 2) ok(r, h.id + ' : la solution avance'); if (r) { phrase(r.bulle, h.id + ' bulle', 185); ok(/^(goutte|papier|non|juste)$/.test(r.bruit), h.id + ' : bruit ' + r.bruit); if (m.fini) ok(r.bulle.length <= 62 && r.bruit === 'juste', h.id + ' : le mot de la fin est court « ' + r.bulle + ' » ' + r.bulle.length); }
    }
    ok(m.fini, h.id + ' : impossible à finir, partie ' + g); if (m.fini) { etat(h.id, m, ' fin'); ok(m.touche('chat') === null && m.regle(1, true) === null, h.id + ' : finie, plus rien ne bouge'); } if (g % 2) touches[h.id] = Math.max(touches[h.id] || 0, k);
  }
});
ok(Object.values(touches).every(k => k <= 9), 'un geste reste court ' + JSON.stringify(touches));
const code = (lu('english.js') + '\n' + lu('english-words.js')).replace(/^\s*\/[/*].*$/gm, ''); ok(!/fetch\(|XMLHttpRequest|https?:\/\//.test(code) && !/\b(4|7|10) years old\b/.test(code), 'rien ne sort de l’appareil, pas d’âge affiché');
{ const W = require('./english-words.js'); W.L.forEach(h => { const c = W.carte(h), t = c.r[c.j]; ok(c.r.length === 3 && c.etonne === h.etonne && c.vers.endsWith('#' + h.id + (require('./histoires.js').un(h.id) ? '.en' : '')) && !/^(Mr|I|God|English|French|Latin|Greek)\b/.test(t), h.id + ' : la question du défi du jour (la réponse y commence par une minuscule)'); }); }
console.log(n + ' contrôles, ' + ko + ' échec' + (ko > 1 ? 's' : '') + ' ; touchers : ' + JSON.stringify(touches)); process.exit(ko ? 1 : 0);
