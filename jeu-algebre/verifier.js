// node jeu-algebre/verifier.js : fabrique et résout des milliers d'énigmes de chaque mission, à toutes les difficultés, avec les gestes que l'enfant a sous la main. Quelques secondes.
'use strict';
const A = require('./algebre.js'), M = require('./missions.js'), fs = require('fs'), path = require('path'); let n = 0, ko = 0; const vus = {};
const ok = (v, t) => { n++; if (!v && ko++ < 25) console.log('✗ ' + t); };
let g = 12345; const hasard = () => { g = (g * 1103515245 + 12345) % 2147483648; return g / 2147483648; };
const juste = (b, X, Y) => A.poids(b.G, X, Y) === A.poids(b.D, X, Y), entiers = b => ['G', 'D'].every(c => ['x', 'y', 'n'].every(l => Number.isInteger(b[c][l]) && (l === 'n' || b[c][l] >= 0)));
// ce que l'écriture dit vraiment : on la relit comme un calcul, sans passer par le reste du programme
const valeur = (t, x, y) => Function('x', 'y', 'return ' + t.replace(/−/g, '-').replace(/×/g, '*').replace(/x²/g, '(x*x)').replace(/(\d)([xy])/g, '$1*$2').replace(/□/g, 'x'))(x, y);
const pareil = (t, X, Y) => { const [a, b] = t.split(' = '); return valeur(a, X, Y) === valeur(b, X, Y); };

const RESOUDRE = {
  case(e, t) { const s = c => c.reduce((a, b) => a + b, 0), G = s(e.G) + (e.ou === 'G' ? e.r : 0), D = s(e.D) + (e.ou === 'D' ? e.r : 0); ok(G === D && e.r >= 1 && e.r <= 10 && Math.max(G, D) <= 20 && e.G.concat(e.D).every(v => v > 0), t); return e.r; },
  balance(e, t) {
    const b = A.copie(e); let i, k = 0; ok(juste(b, e.X) && entiers(b) && !A.trouve(b), t + ' : au départ');
    while ((i = A.indice(b)) && k++ < 8) {
      if (i.op === 'partager') ok(e.partager && i.k >= 2 && i.k <= 5 && A.partageable(b, i.k), t + ' : partage impossible'); else ok(e.panier || e.operer, t + ' : pas d’outil'); if (i.quoi === 'x') ok(e.lettre, t + ' : pas d’outil pour x');
      if (i.op === 'ajouter') ok(e.ballons, t + ' : ballons sans le dire'); A.faire(b, i); ok(juste(b, e.X) && entiers(b), t + ' : après ' + JSON.stringify(i)); ok(pareil(A.ecrire(b), e.X) && pareil(A.ecrire(b, true), e.X), t + ' : écriture ' + A.ecrire(b)); if (!e.ballons) ok(b.G.n >= 0 && b.D.n >= 0, t + ' : sous zéro');
      ok(Math.max(b.G.x, b.D.x) <= 5 && Math.abs(b.G.n) <= 70 && Math.abs(b.D.n) <= 70 && Math.min(b.G.n, b.D.n) >= -40, t + ' : trop chargé ' + A.ecrire(b));
    }
    const r = A.trouve(b); ok(r && r.v === e.X, t + ' : solution'); ok((e.partager ? 1 : 0) || k === 1, t); return e.X;
  },
  systeme(e, t) {
    const s = { A: A.copie(e.A), B: A.copie(e.B) }; let i, k = 0; ok(juste(s.A, e.X, e.Y) && juste(s.B, e.X, e.Y) && !A.fini(s), t + ' : au départ');
    while ((i = A.pas(s)) && k++ < 16) { if (i.op === 'fois') ok(e.fois && i.k <= 3, t + ' : multiplier ' + i.k); if (i.op === 'enleverA') ok(e.enleverA, t); if (i.op === 'partager') ok(i.k <= 5 && A.partageable(s[i.ou], i.k), t + ' : partage ' + i.k); ok(A.fairePas(s, i) !== false, t + ' : geste refusé ' + JSON.stringify(i));
      ['A', 'B'].forEach(p => { ok(juste(s[p], e.X, e.Y) && entiers(s[p]) && pareil(A.ecrire(s[p]), e.X, e.Y), t + ' : ' + p + ' après ' + JSON.stringify(i)); ok(Math.max(s[p].G.x, s[p].G.y) <= 6 && s[p].D.n <= 90, t + ' : trop chargé ' + A.ecrire(s[p])); }); }
    const a = A.trouve(s.A), b = A.trouve(s.B); ok(a && b && a.l !== b.l && [a, b].every(r => r.v === (r.l === 'x' ? e.X : e.Y)), t + ' : solution'); return e.X;
  },
  couper(e, t) { ok(e.k >= 2 && e.k <= 9 && e.n > 11 && e.n < 20, t); for (let c = 1; c < e.n; c++) ok(e.k * c + e.k * (e.n - c) === e.k * e.n, t); return e.k * e.n; },
  developper(e, t) { for (const x of [0, 1, 7, 10]) ok(valeur(e.k + ' * (' + e.m + 'x + ' + e.a + ')', x) === e.k * e.m * x + e.k * e.a, t); ok(e.k >= 2 && e.k <= 5 && e.k * e.a <= 30 && e.k * e.m <= 10, t); return e.k; },
  factoriser(e, t) { ok(A.pgcd(e.p, e.q) === e.r && e.r >= 2 && e.r <= 5 && e.p <= 15 && e.q <= 25, t); return e.r; },
  carre(e, t) { for (const x of [0, 1, 5]) ok((x + e.a) * (x + e.b) === x * x + (e.a + e.b) * x + e.a * e.b, t); ok(e.a <= 6 && e.b <= 6, t); return e.a; },
  decarre(e, t) { const l = []; for (let i = 0; i <= e.s; i++) if (i * (e.s - i) === e.p) l.push(i); ok(l.length >= 1 && l.length <= 2 && l[0] > 0 && l[0] + l[l.length - 1] === (l.length === 2 ? e.s : 2 * l[0]), t); return e.p; },
  regle(e, t) { ok(e.e.length === (e.un ? 1 : 2) && e.e.every(s => s[1] >= 1 && s[1] <= 12), t); [0, 1, 2, 5, 10].forEach(x => { if (!e.un) ok(A.passer(e.e, x) === e.a * x + e.b, t); }); if (e.un) { let m = 0; for (const s of '+×') for (let v = 1; v <= 12; v++) if ([0, 1, 2, 5].every(x => A.passer([[s, v]], x) === A.passer(e.e, x))) m++; ok(m === 1, t + ' : ' + m + ' règles possibles'); } return e.e[0][1]; },
  envers(e, t) { const l = e.e.slice().reverse().map(A.inverse), m = A.passer([l[0]], e.y); ok(Number.isInteger(m) && m > 0 && A.passer(l, e.y) === e.x && e.x > 0 && e.y > 0, t); return e.x; },
  graphe(e, t) { ok(e.a && Math.abs(e.a) <= 3 && [0, 1, 2, 3].every(x => e.a * x + e.b >= -4 && e.a * x + e.b <= 14), t); return e.a; }
};
for (const m of M.liste) {
  ok(A.missions[m.id], 'mission sans énigme : ' + m.id); const moy = [];
  for (const d of [0, 0.2, 0.4, 0.6, 0.8, 1]) { const s = new Set(); for (let i = 0; i < 700; i++) { const e = A.fabriquer(m.id, d, hasard); s.add(e.cle); RESOUDRE[e.type](e, m.id + ' ' + d + ' ' + e.cle); (vus[e.type] = vus[e.type] || 0, vus[e.type]++); } ok(s.size >= 4, m.id + ' à ' + d + ' : seulement ' + s.size + ' énigmes différentes'); moy.push(s.size); }
  ok(moy[5] >= moy[0], m.id + ' : pas plus varié en montant ' + moy); const seen = []; for (let i = 0; i < 4; i++) { const e = A.fabriquer(m.id, 0, hasard, seen); ok(!seen.includes(e.cle), m.id + ' : une énigme revient'); seen.push(e.cle); }
}
/* le poids : elle penche du côté lourd, un peu plus à chaque bille, jamais au-delà de la butée */
ok(A.angle(5, 5) === 0, 'droite'); for (let i = -30; i <= 30; i++) { ok(Math.sign(A.angle(10, 10 + i)) === Math.sign(i) && Math.abs(A.angle(10, 10 + i)) <= 16, 'angle ' + i); if (i && Math.abs(i) < 2) ok(Math.abs(A.angle(0, i)) > 5, 'une seule bille se voit'); }
/* ce que dit la voix */
[['□ + □ + 3 = 11', '2 boîtes plus 3 égale 11'], ['□ + 2 < 8', 'une boîte plus 2 est plus petit que 8'], ['3x − 2 = −5', '3 x moins 2 égale moins 5'], ['3 × (x + 2) = 3x + 6', '3 fois, x plus 2 égale 3 x plus 6'], ['4 + [?] = 7', '4 plus une case vide égale 7'], ['(x + 2) × (x + 3) = x² + 5x + 6', 'x plus 2, fois, x plus 3 égale x au carré plus 5 x plus 6'], ['f(x) = 2x + 1', 'f de x égale 2 x plus 1']].forEach(([a, b]) => ok(A.lire(a) === b, 'voix : ' + a + ' → ' + A.lire(a)));
/* les textes et les liens */
const R = path.join(__dirname, '..'); M.liste.forEach(m => { ['nom', 'idee', 'loin'].forEach(k => ok(m[k] && !/['"]|\s[.,]|undefined/.test(m[k]) && m[k].length < 230, m.id + ' : ' + k)); m.liens.forEach(l => ok(fs.existsSync(path.join(R, l[0].replace('../', '').split('#')[0], 'index.html')), 'lien ' + l[0])); }); ok(new Set(M.liste.map(m => m.id)).size === 23 && Object.keys(A.missions).length === 23, 'vingt-trois missions');
console.log(ko ? ko + ' erreur(s) sur ' + n : 'Tout est bon : ' + n + ' contrôles, ' + Object.values(vus).reduce((a, b) => a + b, 0) + ' énigmes fabriquées et résolues.'); process.exit(ko ? 1 : 0);
