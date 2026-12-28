// node univers/verifier-reseau.js [-v] : le réseau des savoirs est entier. Chaque fil dit pourquoi, dans les deux sens ; aucun bout perdu, aucune étoile seule, tout s'atteint de voisine en voisine,
// jamais plus de sept voisines à la fois ; un fichier de jeu qui manque n'arrête rien ; chaque lien entre deux personnes a sa source. À la fin, le tableau : quelles idées du livre ont un essai à faire en vrai.
'use strict';
const fs = require('fs'), path = require('path'), charger = require('./outils/charger.js'); let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; if (ko < 60) console.log('✗ ' + t); } };
const { G, H, R, X } = charger(), T = X.etoiles, ids = Object.keys(T), une = i => T[i].sorte !== 'domaine', FORMES = ['idee', 'essai', 'histoire', 'gens', 'jeu'], COTES = ['vient', 'sert', 'essai', 'pareil'];
Object.values(G.gens).forEach(g => ok(g.length === 5 && g[3].length < 120 && g[4].length, g[0] + ' : fiche incomplète')); G.suites.forEach(s => { ok(G.gens[s[0]][1] <= G.gens[s[1]][1], s[0] + ' est né après ' + s[1]); ok(/^https:/.test(s[3]) && s[2].length < 110, s[0] + ' → ' + s[1] + ' : source ou phrase'); });
const vu = new Set(['d:0']), file = ['d:0']; while (file.length) X.voisins[file.pop()].forEach(v => { if (!vu.has(v.vers)) { vu.add(v.vers); file.push(v.vers); } });
ids.filter(une).forEach(i => ok(vu.has(i) && X.chemin('j:jeu-calcul', i).length, i + ' : on ne peut pas y aller'));
ids.forEach(i => { if (T[i].image) ok(fs.existsSync(path.join(__dirname, T[i].image)), 'image absente : ' + T[i].image); if (T[i].lien) ok(fs.existsSync(path.join(__dirname, T[i].lien.split(/[#?]/)[0], 'index.html')), 'page absente : ' + T[i].lien); });
G.voyages.forEach(v => { const p = X.chemin(v[1], v[2]); ok(p.length > 3 && p.length < 14, v[0] + ' : ' + p.length + ' étapes'); if (process.argv[2]) console.log(v[0] + ' : ' + p.map(i => T[i].nom).join(' → ')); });

/* ---------- chaque étoile ---------- */
ids.filter(une).forEach(i => {
  const e = T[i]; ok(FORMES.includes(e.forme), i + ' : forme inconnue'); ok(e.nom && e.nom.length < 45, i + ' : nom absent ou trop long'); ok(e.dom >= 0 && e.dom < 10, i + ' : sans famille'); ok(e.dit && e.dit.trim(), i + ' : ne dit rien');
  if (e.texte) ok(e.texte.length === 2 && e.texte[0] && e.texte[1] && e.texte[0].length <= 260 && e.texte[1].length >= e.texte[0].length, i + ' : deux longueurs de texte, ' + e.texte.map(t => t.length));
  const l = X.voisines(i, true); ok(l.length >= 2, i + ' : ' + l.length + ' voisine(s)');
  // ce que l'écran montre : page après page, toutes les voisines y passent, jamais plus de sept, jamais plus de trois par place
  [[5, true], [5, false], [7, true], [7, false]].forEach(([c, p]) => { const tout = new Set(); let pages = 1; for (let t = 0; t < pages; t++) { const a = X.autour(i, c, p, t); pages = a.pages; ok(a.length >= 1 && a.length <= c, i + ' : ' + a.length + ' voisines montrées'); COTES.forEach(k => ok(a.filter(v => v.cote === k).length <= 3, i + ' : trop de monde, côté ' + k)); a.forEach(v => { ok(COTES.includes(v.cote), i + ' : place inconnue ' + v.cote); tout.add(v.id); }); } ok(l.every(v => tout.has(v.id)), i + ' : des voisines ne sont jamais montrées'); });
});
/* ---------- chaque fil ---------- */
const phrase = t => /^[«A-ZÀÂÇÉÈÊÎÔŒ0-9]/.test(t) && /[.!?…»]$/.test(t) && !/'|"| {2}/.test(t) && t.length >= 12 && t.length <= 175;
X.fils.forEach(f => [[f.a, f.b], [f.b, f.a]].forEach(([a, b]) => { if (!une(a) || !une(b)) return; const r = X.raison(a, b); ok(r && phrase(r), a + ' → ' + b + ' : pas de vraie raison « ' + r + ' »'); }));
ok(!X.perdus.length, 'bouts perdus : ' + X.perdus.join(', ')); const paires = {}, phrases = {}, main = H.fils;
main.forEach(f => { const k = [f[0], f[1]].sort().join(' '); ok(!paires[k], 'fil écrit deux fois : ' + k); paires[k] = 1; ok(f[0] !== f[1], 'fil sur soi-même : ' + f[0]); [f[2], f[3]].filter(Boolean).forEach(t => { ok(!phrases[t], 'même phrase pour deux fils : ' + t); phrases[t] = 1; ok(t.length <= 150, 'phrase trop longue (' + t.length + ') : ' + t); ok(!/(ont|a) un (lien|rapport)|se ressemblent\.$|sont liés/i.test(t), 'phrase qui ne dit pas pourquoi : ' + t); }); });
/* ---------- les raisons écrites à la place des phrases toutes faites ---------- */
let ecrites = 0; Object.keys(R).forEach(a => Object.keys(R[a]).forEach(b => { const t = R[a][b], k = [a, b].sort().join(' '), f = X.entre(a, b); ecrites++; ok(!paires[k], 'raison écrite deux fois : ' + k); paires[k] = 1; ok(f && f.ecrit && f.dit === t, 'raison sans fil à elle : ' + k); ok(phrase(t), a + ' → ' + b + ' : phrase vide ou mal écrite « ' + t + ' »'); ok(!phrases[t], 'même phrase pour deux fils : ' + t); phrases[t] = 1; ok(t.length <= 150, 'phrase trop longue (' + t.length + ') : ' + t); ok(!/(ont|a) un (lien|rapport)|se ressemblent\.$|sont liés|s’appuie sur «/i.test(t), 'phrase qui ne dit pas pourquoi : ' + t); if (f && f.avant) ok(f.avant === a, a + ' → ' + b + ' : l’idée d’avant se dit la première'); }));
// les deux dessins se lisent dans le sens de la phrase, d'où qu'on vienne
X.fils.forEach(f => { const ab = X.ordre(f.a, f.b), ba = X.ordre(f.b, f.a); ok(ab[0] === f.a && ab[1] === f.b, f.a + ' → ' + f.b + ' : dessins à l’envers'); ok(f.retour ? ba[0] === f.b && ba[1] === f.a : ba[0] === f.a && ba[1] === f.b, f.b + ' → ' + f.a + ' : dessins à l’envers'); });
// entre deux idées, plus une seule phrase toute faite ; ailleurs, on compte ce qui reste (un jeu ou un essai qui arrive amène les siennes)
// (une phrase toute faite se reconnaît : elle cite le nom d'une de ses deux étoiles ; celle qui oublie sa marque « toute: 1 » échapperait au compte)
X.fils.filter(f => une(f.a) && une(f.b) && !f.main && !f.ecrit && !f.toute).forEach(f => ok(![f.a, f.b].some(i => (f.dit + f.retour).includes('« ' + T[i].nom)), 'phrase toute faite sans sa marque : ' + f.a + ' → ' + f.b));
const reste = {}; X.fils.filter(f => f.toute).forEach(f => { const s = [T[f.a].sorte, T[f.b].sorte]; ok(s[0] !== 'savoir' || s[1] !== 'savoir', 'deux idées sans raison écrite (univers/raisons.js) : ' + f.a + ' → ' + f.b); (reste[s.join('-')] = reste[s.join('-')] || []).push(f.a + ' ' + f.b); });
Object.keys(H.cartes).forEach(c => ok(T['c:' + c] || G.gens[c], 'raison d’une carte inconnue : ' + c));
/* ---------- les portes d'entrée ---------- */
const Q = {}; ok(H.questions.length >= 50, 'questions : ' + H.questions.length); H.questions.forEach(q => { ok(T[q[1]], 'question sans étoile : ' + q); ok(/\?$/.test(q[0]) && q[0].length < 80 && !/'/.test(q[0]), 'question mal écrite : ' + q[0]); ok(!Q[q[0]], 'question en double : ' + q[0]); Q[q[0]] = 1; });
/* ---------- un fichier manque : l'univers marche quand même ---------- */
['histoires', 'defis', 'experiences', 'notes', 'philo', 'regards', 'recits', 'films'].concat([['histoires', 'defis', 'experiences', 'notes', 'philo', 'regards', 'recits', 'films']]).forEach(s => { try { const Y = charger({ sans: [].concat(s) }).X, l = Object.keys(Y.etoiles).filter(i => Y.etoiles[i].sorte !== 'domaine'); ok(l.length < ids.length - 10 && l.length > 300, 'sans ' + s + ' : ' + l.length + ' étoiles'); ok(l.every(i => Y.autour(i, 7, true, 0).every(v => Y.etoiles[v.id])), 'sans ' + s + ' : une voisine manque'); ok(H.questions.filter(q => Y.etoiles[q[1]]).length > 10, 'sans ' + s + ' : plus de question du jour'); } catch (e) { ok(0, 'sans ' + s + ' : ' + e.message); } });
/* ---------- les passages : depuis la fiche d'un jeu, l'étoile juste ---------- */
[['h', 'origines'], ['f', 'defi'], ['x', 'experiences'], ['n', 'notes'], ['p', 'philo'], ['r', 'regards'], ['l', 'recits'], ['v', 'films']].forEach(([k, j]) => ok(fs.readFileSync(path.join(__dirname, '../jeu-' + j + '/jeu.js'), 'utf8').includes('../univers/#' + k + ':'), 'jeu-' + j + ' : plus de lien vers son étoile'));
/* ---------- la théorie et la pratique ---------- */
const idees = ids.filter(i => T[i].sorte === 'savoir'), essais = ids.filter(i => T[i].forme === 'essai'), pres = (i, g) => X.voisines(i, false).filter(v => g(T[v.id])).map(v => v.id), parN = {};
idees.forEach(i => { const o = parN[T[i].notion] = parN[T[i].notion] || { avec: [], sans: [] }; o[pres(i, e => e.forme === 'essai').length ? 'avec' : 'sans'].push(T[i].nom); });
essais.forEach(i => { const e = T[i]; ok(e.livre || e.sorte !== 'defi', i + ' : un défi sans son idée du livre'); });
console.log('\nLes idées du livre qui n’ont pas encore d’essai à faire en vrai (rien à inventer : elles attendent un vrai essai) :'); Object.keys(parN).forEach(k => console.log('  ' + k + ' : ' + parN[k].avec.length + ' avec, ' + parN[k].sans.length + ' sans' + (parN[k].sans.length ? ' (' + parN[k].sans.join(', ') + ')' : '')));
const nus = essais.filter(i => !pres(i, e => e.sorte === 'savoir').length); console.log('Essais : ' + essais.length + ', dont ' + (essais.length - nus.length) + ' reliés à une idée dessinée ; les autres disent leur idée dans leur texte : ' + nus.join(' ') + '\n');
Object.keys(reste).forEach(k => console.log('Reste à écrire, ' + k + ' : ' + reste[k].join(', ')));
console.log(ids.length + ' étoiles, ' + X.fils.length + ' fils (' + (main.length + ecrites) + ' écrits à la main : ' + main.length + ' dans fils.js, ' + ecrites + ' dans raisons.js ; ' + Object.values(reste).reduce((s, l) => s + l.length, 0) + ' phrases toutes faites), ' + H.questions.length + ' questions ; ' + n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
