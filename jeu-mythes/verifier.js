// node jeu-mythes/verifier.js : les textes, les liens, les images, les dessins et le labyrinthe du théâtre des mythes. Une seconde.
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'), lire = f => fs.readFileSync(path.join(R, f), 'utf8'); let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v && ko++ < 30) console.log('✗ ' + t); };
global.window = {}; require('../ile-des-jeux/jeux.js'); const code = lire('ile-des-jeux/jeux.js'), D = require('./pantins.js'), L = require('./recits.js').liste; window.Pantins = D;
for (const f of ['vignettes.js', 'scenes.js']) new Function('window', lire('jeu-mythes/' + f))(window);
const V = window.Vignettes, S = window.Scenes, sources = lire('outils-jeux/sources.md').split('## Le théâtre des mythes')[1] || '';

/* ---------- les textes ---------- */
const propre = (t, ou) => { ok(typeof t === 'string' && t.length > 2, ou + ' : vide'); ok(!/['"]|\.\.\.|undefined|  |[\u{1F000}-\u{1FFFF}\u2600-\u27BF]/u.test(t), ou + ' : signe à revoir « ' + t + ' »'); ok(!/[^ ][?!:;»]/.test(t.replace(/[’a-zé]…[?!]/g, '')), ou + ' : espace avant la ponctuation « ' + t + ' »'); ok(!/\b(\d+) ans\b/.test(t), ou + ' : un âge'); ok(!/\d/.test(t), ou + ' : nombre à écrire en lettres'); };
ok(L.length === 8 && new Set(L.map(r => r.peuple)).size === 8, 'huit récits, huit peuples');
for (const r of L) {
  const t = r.id; ok(D.COULEURS[t] && S[t] && S[t].length === 4 && r.scenes.length === 4, t + ' : quatre scènes'); propre(r.nom, t); propre(r.peuple, t); propre(r.lieu, t); ok(!/^(L’|Les )?(Afri|Amér|Océan|Asi)/.test(r.peuple), t + ' : on nomme un peuple, pas un continent');
  r.scenes.forEach((s, i) => { for (const k of ['nom', 'dit', 'aide', 'fin']) propre(s[k], t + ' ' + (i + 1) + ' ' + k); ok(s.dit.length <= 190 && s.fin.length <= 190 && s.aide.length <= 150, t + ' ' + (i + 1) + ' : trop long pour la bulle'); });
  ok(/^On raconte|raconte que/.test(r.scenes[0].dit), t + ' : commence par « on raconte »'); ok(r.scenes.some(s => /raconte/.test(s.fin)) || /racont/.test(r.sens + r.loin), t + ' : on raconte');
  for (const k of ['sens', 'loin', 'versions']) { propre(r[k], t + ' ' + k); ok(r[k].length < 330, t + ' ' + k + ' : trop long'); }
  ok(r.reste.length === 3 && r.question.r.length === 3 && r.quiz.length === 3, t + ' : trois mots, trois avis, trois questions');
  r.reste.forEach(m => { propre(m.mot, t); propre(m.dit, t + ' ' + m.mot); ok(V.noms.includes(m.img), t + ' : image ' + m.img); ok(m.dit.length < 200, t + ' ' + m.mot + ' : trop long'); });
  propre(r.question.q, t); ok(/\?$/.test(r.question.q), t + ' : une question'); r.question.r.forEach(a => { propre(a[0], t); propre(a[1], t); ok(V.noms.includes(a[2]), t + ' : image ' + a[2]); ok(!/bonne réponse|bravo|faux|tort/i.test(a[1]), t + ' : on ne juge pas un avis'); }); ok(r.question.r.some(a => /\?/.test(a[1])), t + ' : on relance la réflexion');
  r.quiz.forEach(q => { propre(q[0], t); propre(q[1], t); q[2].forEach(x => propre(x, t)); propre(q[3], t); ok(new Set([q[1], ...q[2]]).size === 3, t + ' : trois réponses différentes'); });
  ok(r.liens.length === 2, t); r.liens.forEach(l => { const d = l[0].replace(/^\.\.\/|\/$/g, ''), m = new RegExp("dossier: '" + d + "', titre: \"([^\"]+)\"").exec(code); ok(fs.existsSync(path.join(R, d, 'index.html')), t + ' : lien ' + d); ok(m && m[1].replace(/'/g, '’') === l[1].replace(/'/g, '’'), t + ' : le titre du lien ' + d + ' est « ' + (m && m[1]) + ' »'); });
  ok(sources.includes('### ' + r.nom), t + ' : pas de sources dans outils-jeux/sources.md'); ok(/url\("data:/.test(V.frise(t)), t + ' : frise');
}
const niv = L.map(r => r.niv); ok(Math.min(...niv) <= 4 && Math.max(...niv) >= 6, 'des récits pour commencer, d’autres pour plus tard');

/* ---------- les six marches ---------- */
const X = require('./etapes.js'), court = (t, max, ou) => { ok(typeof t === 'string' && t.length > 2 && t.length <= max, ou + ' : longueur « ' + t + ' »'); ok(!/['"]|\.\.\.|undefined|  /.test(t) && !/[^ ][?!:;»]/.test(t.replace(/[’a-zé]…[?!]/g, '')) && !/\b\d+ ans\b/.test(t), ou + ' : signe à revoir « ' + t + ' »'); };
ok(X.MARCHES.map(m => m[0]).join() === '4,6,7,8,9,11', 'six marches'); for (const [n, fin, m] of [[0, false, 4], [4.9, true, 4], [5.5, false, 4], [5.5, true, 6], [6.5, false, 6], [7.2, false, 7], [8.5, false, 8], [10, false, 9], [10.5, false, 11]]) ok(X.marche0(n, fin) === m, 'première marche, niveau ' + n);
for (const r of L) {
  const e = X.de[r.id], t = r.id, c = e.compte, bon = c.n + (c.plus || 0) - (c.moins || 0), N = (c.q.match(/\d+/g) || []).map(Number), F = /^(.+) = (\d+) /.exec(e.calcul.dit);
  ok(e.petit.length === 4 && e.lis.length === 4 && new Set(e.lis).size === 4, t + ' : quatre scènes'); e.petit.forEach(p => { court(p[0], 56, t); court(p[1], 46, t); ok(!/\d/.test(p.join()), t + ' : pas de nombre pour les petits'); }); e.lis.forEach(x => court(x, 46, t));
  ok(V.noms.includes(c.img) && N[0] === c.n && N[1] === (c.plus || c.moins) && c.choix.length === 3 && c.choix.includes(bon) && new Set(c.choix).size === 3 && c.n + (c.plus || 0) <= 10 && new RegExp('fait ' + bon + '\\.').test(c.dit), t + ' : compter'); court(c.q, 90, t);
  ok(F && Function('return ' + F[1].replace('×', '*').replace('−', '-'))() === e.calcul.bon && +F[2] === e.calcul.bon && !new RegExp('\\b' + e.calcul.bon + '\\b').test(e.calcul.q + e.calcul.aide), t + ' : calcul'); court(e.calcul.q, 110, t); court(e.calcul.aide, 80, t);
  ok(new Set([e.cause.bon, ...e.cause.faux]).size === 3 && /\?$/.test(e.cause.q), t + ' : pourquoi'); [e.cause.q, e.cause.bon, ...e.cause.faux, e.cause.dit].forEach(x => court(x, 95, t)); ok(e.tri.length === 4 && e.tri.filter(x => x[1]).length === 2, t + ' : tri'); e.tri.forEach(x => court(x[0], 60, t));
}

/* ---------- les dessins ---------- */
const net = (s, t) => ok(s.length > 60 && !/NaN|undefined|null|Infinity/.test(s) && (s.match(/<g[ >]/g) || []).length === (s.match(/<\/g>/g) || []).length, 'dessin abîmé : ' + t);
V.noms.forEach(k => net(V.image(k), k)); L.forEach(r => net(V.affiche(r.id), 'affiche ' + r.id)); net(D.defs(), 'defs');

/* ---------- le labyrinthe : toujours un chemin, et toutes les salles se touchent ---------- */
let g = 7; const hasard = () => { g = (g * 1103515245 + 12345) % 2147483648; return g / 2147483648; }; const formes = new Set();
for (let i = 0; i < 400; i++) {
  const Y = S._laby(hasard), depart = (Y.H - 1) * Y.W, vu = { [depart]: 0 }, file = [depart]; formes.add(Y.m.join());
  while (file.length) { const c = file.shift(), x = c % Y.W, y = (c - x) / Y.W; [[0, -1, 1, 4], [1, 0, 2, 8], [0, 1, 4, 1], [-1, 0, 8, 2]].forEach(([dx, dy, a, b]) => { const X = x + dx, Z = y + dy, k = Z * Y.W + X; if (!(Y.m[c] & a)) return; ok(X >= 0 && X < Y.W && Z >= 0 && Z < Y.H && (Y.m[k] & b), 'labyrinthe : une porte donne sur un mur'); if (vu[k] === undefined) { vu[k] = vu[c] + 1; file.push(k); } }); }
  ok(Object.keys(vu).length === Y.W * Y.H, 'labyrinthe : une salle fermée'); const b = vu[Y.but[1] * Y.W + Y.but[0]]; ok(b >= 6, 'labyrinthe trop court : ' + b);
}
ok(formes.size > 300, 'des labyrinthes différents : ' + formes.size);

/* ---------- la page ---------- */
const page = lire('jeu-mythes/index.html'); (page.match(/(?:src|href)="([^"#:]+)"/g) || []).forEach(x => { const f = /"([^"]+)"/.exec(x)[1].split('?')[0]; ok(fs.existsSync(path.join(__dirname, f)), 'fichier absent : ' + f); });
for (const f of ['jeux/apercus/jeu-mythes.jpg', 'jeux/monde/jeu-mythes.webp']) ok(fs.existsSync(path.join(R, f)), 'image absente : ' + f);
console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
