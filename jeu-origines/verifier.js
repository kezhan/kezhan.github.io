// node jeu-origines/verifier.js : les histoires, leurs objets, leurs gestes joués sans écran, les vraies images, les sources. Quelques secondes.
'use strict';
const fs = require('fs'), path = require('path'); global.window = global; const D = global.Dessins = require('../jeu-musee/dessins.js'), X = global.Objets = require('./objets.js'), G = require('./gestes.js'), H = require('./histoires.js'), V = require('./vraies.js'), P = require('./portes.js'), I = require('./portes-images.js'), GP = require('./portes-gestes.js'); let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v && ko++ < 40) console.log('✗ ' + t); }, lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), bon = t => typeof t === 'string' && t.length > 0 && !/NaN|undefined|null|Infinity|\[object/.test(t), phrase = (t, x, max) => ok(bon(t) && !/'|  /.test(t) && t.length <= max, x + ' : ' + (t && t.length) + ' « ' + t + ' »');
const JEUX = {}; new Function('window', lu('../ile-des-jeux/jeux.js'))(JEUX); const dossiers = JEUX.ILE_DES_JEUX.jeux.map(j => j.dossier), src = lu('../outils-jeux/sources.md').split(/^## /m).find(t => /^La malle aux petites histoires/.test(t)) || '';

/* ---------- les histoires ---------- */
ok(H.L.length >= 20 && new Set(H.L.map(h => h.id)).size === H.L.length, 'au moins vingt histoires, chacune son id'); ok(H.FAM.length === 6 && H.FAM.every(f => H.L.some(h => h.fam === f[0])), 'six étagères, aucune vide'); ok(H.L.every(h => H.FAM.some(f => f[0] === h.fam)), 'chaque histoire a son étagère');
H.L.forEach(h => {
  const x = h.id; ok(/^[a-z]+$/.test(x) && h.niv >= 3 && h.niv <= 10, x + ' : id et niveau'); phrase(h.nom, x, 24); phrase(h.etonne, x, 150); ok(/\?$/.test(h.etonne), x + ' : l’étonnement est une question'); ok(h.paris.length === 3 && new Set(h.paris).size === 3 && h.juste >= 0 && h.juste < 3, x + ' : trois idées, une bonne'); h.paris.forEach(p => phrase(p, x, 48)); phrase(h.trouve, x, 130); phrase(h.c, x, 230); phrase(h.l, x, 340); ok(h.l.length > h.c.length, x + ' : la longue est plus longue');
  ok(/^(oui|tradition|discute)$/.test(h.sur) && (h.sur === 'oui') === !h.doute, x + ' : ce qui n’est pas sûr se dit'); if (h.doute) phrase(h.doute, x, 190);
  ok(h.encore.length >= 2, x + ' : au moins deux « Et encore derrière ? »'); h.encore.forEach(e => { ok(/\?$/.test(e[0]) || /!$/.test(e[0]), x + ' : ' + e[0]); phrase(e[0], x, 100); phrase(e[1], x, 170); phrase(e[2], x, 370); ok(e[2].length > e[1].length, x + ' : la longue est plus longue : ' + e[0]); ok(e[3] === undefined || e[3] === 1, x + ' : légende'); if (e[3]) ok(/légende|Non|preuve/.test(e[1]) && /légende|Non|preuve/.test(e[2]), x + ' : la légende est démasquée dans les deux longueurs'); });
  ok(h.jeux.length > 0, x + ' : liée à un jeu'); h.jeux.forEach(j => ok(dossiers.includes(j), x + ' : le jeu ' + j)); ok(bon(X.un(x)) && X.un(x).length > 200, x + ' : son objet'); ok(typeof G.G[x] === 'function', x + ' : son geste'); ok(src.includes('`' + x + '`'), 'sources : ' + x);
});
/* les liens et les essais : chaque lien mène quelque part et dit pourquoi, une seule fois ; toutes les histoires se rejoignent */
const titres = Object.fromEntries(JEUX.ILE_DES_JEUX.jeux.map(j => [j.dossier, j.titre.replace(/'/g, '’')]));
H.LIENS.forEach(k => { ok(k.length === 3 && H.un(k[0]) && k[0] !== k[1] && (H.un(k[1]) || H.JEUX[k[1]]), 'lien ' + k[0] + ' ' + k[1]); phrase(k[2], 'lien ' + k[0] + ' ' + k[1], 100); }); ok(new Set(H.LIENS.map(k => k.slice(0, 2).sort().join())).size === H.LIENS.length, 'un lien en double'); Object.keys(H.JEUX).forEach(j => ok(titres[j] === H.JEUX[j] && H.LIENS.some(k => k[1] === j), 'le titre de ' + j + ' : ' + titres[j]));
H.L.forEach(h => { const l = H.liens(h.id); ok(l.length >= 2 && l.length <= 7 && l.some(k => !k.jeu), h.id + ' : reliée à une histoire, deux liens au moins (' + l.length + ')'); }); { const vu = new Set(['septembre']); vu.forEach(i => H.liens(i).forEach(k => { if (!k.jeu) vu.add(k.id); })); ok(vu.size === H.L.length, 'histoires isolées : ' + H.L.filter(h => !vu.has(h.id)).map(h => h.id)); }
Object.keys(H.ESSAIS).forEach(i => { ok(H.un(i), 'essai sans histoire ' + i); phrase(H.ESSAIS[i], 'essai ' + i, 200); }); ok(Object.keys(H.ESSAIS).length >= 12, 'des essais en vrai');
ok(Object.keys(G.G).every(H.un) && Object.keys(X.O).every(H.un), 'ni geste ni objet orphelin'); ok(H.L.filter(h => h.encore.some(e => e[3])).length >= 4, 'des légendes à démasquer'); ok(new Set(H.L.map(h => h.juste)).size === 3 && [0, 1, 2].every(k => H.L.filter(h => h.juste === k).length < H.L.length * 0.6), 'la bonne idée n’est pas toujours à la même place');
{ const s = H.un('septembre'); ok(/Non/.test(s.encore[0][1]) && s.encore[0][3] === 1 && /renommés/.test(s.encore[0][2]) && /début de l’année/.test(s.encore[1][1]), 'septembre : renommés, pas ajoutés ; c’est le début de l’année qui a tout décalé'); }

/* ---------- les gestes : la solution, puis le hasard, puis des touches qui n'existent pas ---------- */
const touches = {};
function etat(id, m, x) {
  const s = m.svg(); ok(bon(s) && s.length > 500, id + x + ' : dessin'); ok((s.match(/<g[ >]/g) || []).length === (s.match(/<\/g>/g) || []).length, id + x + ' : groupes fermés'); ((P.P[id.split('.')[0]] && id.includes('.') ? H.L.reduce((t, h) => t.split(X.un(h.id)).join(''), s) : s).match(/font-size="[\d.]+"/g) || []).forEach(f => ok(+f.slice(11, -1) >= 14.4, id + x + ' : trop petit ' + f));
  const z = m.zones(), b = m.boutons(), c = m.curseur(); ok(m.fini || z.length + b.length + (c ? 1 : 0) > 0, id + x + ' : rien à toucher'); ok(new Set(z.concat(b).map(k => k.id)).size === z.length + b.length, id + x + ' : deux touches du même nom'); if (c) { ok(c.min <= c.v && c.v <= c.max, id + x + ' : curseur'); phrase(c.nom, id, 34); phrase(c.dit, id, 60); }
  z.forEach(k => ok(k.nom && k.l >= 60 && k.h >= 60 && k.x - k.l / 2 >= -1 && k.x + k.l / 2 <= 361 && k.y - k.h / 2 >= -1 && k.y + k.h / 2 <= 301, id + x + ' : zone ' + k.id + ' ' + [k.x, k.y, k.l, k.h].map(Math.round))); z.forEach((k, i) => z.slice(i + 1).forEach(j => ok(Math.abs(k.x - j.x) >= (k.l + j.l) / 2 - 1.5 || Math.abs(k.y - j.y) >= (k.h + j.h) / 2 - 1.5, id + x + ' : ' + k.id + ' recouvre ' + j.id)));
  b.forEach(k => phrase(k.nom, id, 26)); return z.concat(b).map(k => k.id);
}
H.L.forEach(h => {
  for (let g = 1; g <= 40; g++) {
    const A = D.alea(g), m = G.cree(h.id, D.alea(g + 90)); let k = 0; if (g === 1) phrase(m.dit, h.id + ' consigne', 175);
    while (!m.fini && k++ < 400) {
      const l = etat(h.id, m, ' ' + g + '.' + k), c = m.curseur(); let r; if (g === 1) { ok(m.touche('chat') === null, h.id + ' : une touche inconnue'); const s = m.suite(); ok(typeof s === 'object' ? !!c && s.v >= c.min && s.v <= c.max : l.includes(s), h.id + ' : la suite se voit ' + JSON.stringify(s)); }
      if (g % 2) r = G.avance(m); else if (c && (!l.length || A() < 0.5)) { const v = c.min + Math.floor(A() * (c.max - c.min + 1)); m.regle(v, false); ok(!m.fini, h.id + ' : on ne juge pas avant de lâcher'); r = A() < 0.3 ? m.regle(m.suite().v, true) : m.regle(v, true); } else r = m.touche(l[Math.floor(A() * l.length)]);
      if (g % 2) ok(r, h.id + ' : la solution avance'); if (r) { phrase(r.bulle, h.id + ' bulle', 185); ok(/^(goutte|papier|non|juste)$/.test(r.bruit), h.id + ' : bruit ' + r.bruit); if (m.fini) ok(r.bulle.length <= 62 && r.bruit === 'juste', h.id + ' : le mot de la fin est court « ' + r.bulle + ' »'); }
    }
    ok(m.fini, h.id + ' : impossible à finir, partie ' + g); if (m.fini) { etat(h.id, m, ' fin'); ok(m.touche('chat') === null && m.regle(1, true) === null, h.id + ' : finie, plus rien ne bouge'); } if (g % 2) touches[h.id] = Math.max(touches[h.id] || 0, k);
  }
});
ok(Object.values(touches).every(k => k <= 9), 'un geste reste court ' + JSON.stringify(touches));

/* ---------- les quatre portes : les textes, les gestes, les images ---------- */
const ids = Object.keys(P.P), JE = [0, 0, 0]; ok(ids.length >= 17 && ids.every(H.un), 'au moins dix-sept histoires à quatre portes'); ok(ids.filter(i => P.P[i].main === 'mot').length >= 5 && ids.filter(i => P.P[i].main === 'histoire').length >= 5, 'le geste ouvre tantôt le mot, tantôt l’histoire');
ids.forEach(id => {
  const q = P.P[id], x = id + ' porte '; ok(/^(mot|histoire)$/.test(q.main) && !q[q.main], x + 'main'); P.ORDRE.filter(k => k !== q.main).forEach(k => {
    const d = q[k], y = x + k; if (!d) return ok(false, y + ' manque'); phrase(d.q, y, 100); ok(/\?/.test(d.q), y + ' : une question'); phrase(d.c, y, 170); phrase(d.l, y, 290); ok(d.l.length > d.c.length, y + ' : la longue est plus longue'); if (k !== 'moment') { ok(d.r.length === 3 && new Set(d.r).size === 3 && d.j >= 0 && d.j < 3, y + ' : trois idées'); d.r.forEach(r => phrase(r, y, 44)); JE[d.j]++; }
    const c = P.carte(id + '.' + k); ok(c && c.etonne && /\?$/.test(c.etonne) && c.c === d.c && c.vers.endsWith('#' + id + '.' + k) && !/Pose-le/.test(c.etonne), y + ' : la carte du sommaire');
  });
  if (q.mot) { ok(q.mot.pieces.length >= 2 && q.mot.pieces.length <= 3, x + 'deux ou trois étiquettes'); q.mot.pieces.forEach(e => { phrase(e[0], x, 16); phrase(e[1], x, 24); phrase(e[2], x, 26); }); } if (q.histoire) { ok(new Set(q.histoire.ordre).size === 3, x + 'trois moments'); q.histoire.ordre.forEach(e => phrase(e, x, 44)); }
  if (q.moment) { ok(q.moment.an > -3500 && q.moment.an < 2027 && (q.moment.an < 1000 && !/\d{3}/.test(q.moment.dit) || new RegExp(String(Math.abs(q.moment.an))).test(q.moment.dit) || /4 000/.test(q.moment.dit)), x + 'la date dite est la date posée ' + q.moment.an + ' ' + q.moment.dit); } if (q.effet) { phrase(q.effet.avant, x, 27); phrase(q.effet.apres, x, 27); }
  phrase(q.recul[0], x + 'recul', 85); phrase(q.recul[1], x + 'recul', 230); ok(q.recul[1].length > q.recul[0].length, x + 'recul long'); phrase(q.pense, x + 'pense', 120); ok(H.un(q.voisin) && H.liens(id).some(k => k.id === q.voisin), x + 'voisin sans lien ' + q.voisin); ok(I.E[id] && I.E[id].length === 2 && I.E[id].every(f => bon(f()) && f().length > 1500), x + 'ses deux images');
  [[], P.ORDRE.slice(0, 2), P.ORDRE].forEach(l => ok(bon(I.hall(id, l, P.NOMS, P.TONS, l.length === 4)), x + 'salle'));
  P.ORDRE.filter(k => k !== q.main).concat('recul').forEach(k => { for (let g = 1; g <= 12; g++) { const A = D.alea(g), m = GP.cree(id, k, D.alea(g + 7)); let z = 0; if (g === 1) phrase(m.dit, x + k + ' consigne', 150);
    while (!m.fini && z++ < 200) { const l = etat(id + '.' + k, m, ' ' + g + '.' + z), c = m.curseur(); let r; ok(m.touche('chat') === null, x + k + ' : touche inconnue'); if (g % 2) r = G.avance(m); else if (c) { const v = c.min + Math.floor(A() * (c.max - c.min + 1)); m.regle(v, false); ok(!m.fini, x + k + ' : on ne juge pas avant de lâcher'); r = m.regle(v, true); } else r = m.touche(l[Math.floor(A() * l.length)]); if (g % 2) ok(r, x + k + ' : avance'); if (r) { phrase(r.bulle, x + k, 185); ok(/^(goutte|papier|non|juste)$/.test(r.bruit), x + k + ' bruit'); if (m.fini) ok(r.bruit === 'juste' && r.bulle.length <= 90, x + k + ' : fin courte « ' + r.bulle + ' »'); } }
    ok(m.fini && (!(g % 2) || z <= 3), x + k + ' : finie, en peu de touches ' + z); if (m.fini) etat(id + '.' + k, m, ' fin'); } });
}); ok(Object.keys(I.E).every(i => P.P[i]), 'ni image orpheline'); ok(JE.every(k => k >= 7), 'la bonne idée d’une porte n’est pas toujours à la même place ' + JE); ok(P.toutes().length === ids.length * 3 && P.carte('rien.mot') === null && P.carte('piano.mot') === null, 'trois portes écrites par histoire');

/* ---------- les vraies images ---------- */
Object.keys(V).forEach(id => { const v = V[id], f = path.join(__dirname, 'vraies', id + '.webp'); ok(H.un(id), id + ' : une image sans histoire'); ok(v.quoi && v.par && /^(domaine public|CC0|CC BY(-SA)? \d\.\d)$/.test(v.lic) && /^https:\/\/commons\.wikimedia\.org\/wiki\/File:/.test(v.page), id + ' : image signée'); ok(fs.existsSync(f) && fs.statSync(f).size < 160000, id + ' : le fichier'); ok(v.t && v.t[0] >= 240 && v.t[1] > 0, id + ' : la taille'); ok(src.includes(v.page) || src.includes('vraies.js'), id + ' : sources'); });
if (fs.existsSync(path.join(__dirname, 'vraies'))) fs.readdirSync(path.join(__dirname, 'vraies')).forEach(f => ok(V[f.replace('.webp', '')], 'image non signée : ' + f));

/* ---------- la page ---------- */
const code = ['jeu.js', 'gestes.js', 'objets.js', 'histoires.js', 'voix.js', 'portes.js', 'portes-images.js', 'portes-gestes.js'].map(lu).join('\n').replace(/http:\/\/www\.w3\.org\S+/g, ''); ok(!/fetch\(|XMLHttpRequest|sendBeacon|WebSocket|https?:\/\/|<form/.test(code), 'rien ne sort de l’appareil'); ok(/J\.difficulte/.test(lu('jeu.js')) && !/\b\d+ ans\b/.test(lu('jeu.js') + lu('index.html')), 'pas d’âge affiché'); ok(/extraits? de recherche/.test(src), 'sources : dire ce qui a été lu');
console.log(n + ' contrôles, ' + ko + ' échec' + (ko > 1 ? 's' : '') + ' ; touchers par histoire : ' + JSON.stringify(touches)); process.exit(ko ? 1 : 0);
