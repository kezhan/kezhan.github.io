// Vérifie chaque défi du jeu, sans navigateur :   node outils/verifier_defis.mjs
//  - défis à choix : la bonne réponse est calculée, elle figure une seule fois parmi les choix ;
//  - compter (4 ans) : aucun cube caché dans la vue de départ ;
//  - recopie et miroir : le modèle est accepté, tourné ou déplacé aussi, une construction voisine est refusée ;
//  - vues : on énumère TOUTES les constructions qui donnent ces vues, chacune est acceptée ; les voisines sont refusées ;
//  - patrons : parmi les 35 hexaminos, le pliage en trouve exactement 11 qui donnent un cube.
import * as D from '../defis.js';
let fautes = 0; const dit = (ok, m) => { if (!ok) { fautes++; console.log('  ✗ ' + m); } };
const voisines = (h, hmax) => { const v = []; h.forEach((r, z) => r.forEach((k, x) => { for (const dk of [-1, 1]) { const n = k + dk; if (n >= 0 && n <= hmax) { const c = h.map(l => l.slice()); c[z][x] = n; v.push(c); } } })); return v; };

for (const age of [4, 7, 9]) for (const d of D.DEFIS[age]) {
  const p = D.plateau(d), h = d.plan ? D.lire(d.plan) : null; let note = '';
  if (h) dit(Math.max(...h.flat()) <= p.hmax, 'trop haut');
  if (['compte', 'caches', 'solide', 'objet', 'ombre', 'patron', 'boite', 'manque', 'peint', 'de'].includes(d.type)) {
    const r = D.reponse(d), liste = d.choix || d.patrons;
    dit(r >= 0, 'pas de bonne réponse parmi les choix');
    if (d.type === 'compte' || d.type === 'caches') { dit(new Set(d.choix).size === d.choix.length, 'choix en double'); note = 'réponse ' + D.total(h); }
    if (d.type === 'compte') { dit(D.caches(h) === 0, 'à 4 ans, un cube à compter est caché (vu de devant-droite)'); dit(Math.max(...d.choix) <= 6, 'nombre sans points sur le bouton'); }
    if (d.type === 'caches') { dit(D.caches(h) >= 1, 'aucun cube caché'); dit(d.choix.includes(D.total(h) - D.caches(h)), 'le piège « cubes visibles » manque'); note += ', dont ' + D.caches(h) + ' cachés'; }
    if (d.type === 'solide') dit(d.choix.filter(s => s === d.cible).length === 1 && d.choix.every(s => D.SOLIDES[s]), 'choix de solides');
    if (d.type === 'objet') dit(d.choix.filter(o => D.OBJETS[o].solide === d.cible).length === 1, 'un seul objet doit avoir la forme');
    if (d.type === 'ombre') { const o = JSON.stringify(D.ombre(d)); dit(d.choix.filter(c => JSON.stringify(c) === o).length === 1, 'une seule bonne ombre'); dit(new Set(d.choix.map(c => JSON.stringify(c))).size === d.choix.length, 'ombres en double'); note = 'ombre ' + o; }
    if (d.type === 'patron') { dit(d.patrons.filter(q => D.plier(q).valide).length === 1, 'un seul patron doit donner un cube'); d.patrons.forEach(q => dit(D.carres(q).length === 6 && D.plier(q).arbre.length === 6, 'patron de 6 carrés d’un seul tenant')); note = 'patron ' + (r + 1); }
    if (d.type === 'boite') { const [a, b, c] = d.boite; let s = 0; for (let x = 0; x < a; x++) for (let z = 0; z < b; z++) for (let y = 0; y < c; y++) s++; dit(d.choix[r] === s, 'volume faux'); dit(new Set(d.choix).size === 4 && d.choix.includes(a + b + c) && d.choix.includes(a * b), 'les pièges (somme, une couche) manquent'); dit(h.length === b && h[0].length === a && Math.max(...h.flat()) === c && D.total(h) < s, 'les cubes déjà posés ne montrent pas les trois mesures'); note = 'volume ' + s; }
    if (d.type === 'manque') { let s = 0; h.forEach(l => l.forEach(v => { s += d.cote - v; })); dit(d.choix[r] === s && d.choix.includes(D.total(h)), 'nombre de cubes manquants, ou piège'); note = 'il manque ' + s; }
    if (d.type === 'peint') { const n = d.cote, m = n - 2, attendu = [m ** 3, 6 * m * m, 12 * m, 8]; attendu.forEach((v, f) => dit(D.peints(n, f) === v, 'cubes à ' + f + ' faces peintes')); dit(attendu.reduce((a, b) => a + b) === n ** 3 && new Set(d.choix).size === 4, 'total des cubes peints'); note = d.faces + ' face(s) peinte(s) : ' + d.choix[r]; }
    if (d.type === 'de') {                  // deux faces opposées : le contrôle repart des arêtes, deux carrés voisins du patron ne sont jamais opposés
      const q = D.plier(d.patron), i = d.signes.indexOf(d.cible), k = D.enFace(q, i); dit(q.valide && new Set(d.signes).size === 6 && d.signes.every(s => D.SIGNES[s]), 'le dé'); dit(D.enFace(q, k) === i && k !== i, 'face opposée');
      q.carres.forEach((a, m) => q.carres.forEach((b, n) => { if (Math.abs(a[0] - b[0]) + Math.abs(a[1] - b[1]) === 1) dit(D.enFace(q, m) !== n, 'deux carrés voisins sont dits opposés'); if (a[1] === b[1] && b[0] - a[0] === 2 && q.carres.some(c => c[1] === a[1] && c[0] === a[0] + 1)) dit(D.enFace(q, m) === n, 'à deux pas sur une ligne : opposés'); }));
      dit(d.choix.length === 4 && !d.choix.includes(d.cible) && d.choix.every(s => d.signes.includes(s)), 'choix du dé'); note = d.cible + ' en face de ' + d.choix[r];
    }
    if (!note) note = 'réponse ' + (r + 1) + ' sur ' + liste.length;
  } else if (d.type === 'copie') {
    const pose = D.vide(p.W, p.D); h.forEach((r, z) => r.forEach((k, x) => { pose[z][x] = k; }));
    let t = pose; for (let i = 0; i < 4; i++) { dit(D.verifier(d, t).ok, 'modèle tourné refusé'); t = D.tourner(t); }
    const coin = D.vide(p.W, p.D); h.forEach((r, z) => r.forEach((k, x) => { coin[p.D - h.length + z][p.W - r.length + x] = k; }));
    dit(D.verifier(d, coin).ok, 'modèle déplacé refusé');
    voisines(pose, p.hmax).forEach(v => dit(!D.verifier(d, v).ok, 'voisine acceptée'));
    const r = D.verifier(d, voisines(pose, p.hmax)[0]); dit(D.memeForme(r.cible, h), 'la différence montrée n’est pas le modèle');
    note = D.total(h) + ' cubes';
  } else if (d.type === 'miroir') {
    const c = D.cibleMiroir(h); dit(D.verifier(d, c).ok, 'reflet refusé');
    c.forEach(r => dit(JSON.stringify(r) === JSON.stringify(r.slice().reverse()), 'pas symétrique'));
    voisines(c, p.hmax).forEach(v => dit(!D.verifier(d, v).ok, 'voisine acceptée'));
    note = D.total(h) + ' cubes à refléter';
  } else if (d.type === 'code') {
    dit(D.verifier(d, h).ok && h.length === p.D && h[0].length === p.W, 'plan refusé'); voisines(h, p.hmax).forEach(v => dit(!D.verifier(d, v).ok, 'voisine acceptée')); dit(!D.verifier(d, D.tourner(h)).ok, 'le plan tourné est accepté'); note = D.total(h) + ' cubes';
  } else if (d.type === 'vues' && d.nombre) {   // le moins, le plus : toutes les constructions possibles sont recomptées
    const v = D.vues(h), sol = D.solutionsDesVues(v, p.hmax, 3e6), t = sol.map(D.total), e = D.extremes(v), but = d.nombre === 'min' ? t.reduce((a, b) => Math.min(a, b)) : t.reduce((a, b) => Math.max(a, b)), bons = sol.filter((s, i) => t[i] === but);
    dit(sol.length < 3e6 && e[d.nombre] === but, 'nombre extrême faux : ' + e[d.nombre] + ' au lieu de ' + but); sol.slice(0, 4000).forEach((s, i) => { const r = D.verifier(d, s); dit(r.memes && r.ok === (t[i] === but) && r.reste === Math.abs(t[i] - but), 'verdict faux'); });
    dit(e.max - e.min >= 4, 'trop peu d’écart entre le moins et le plus'); voisines(bons[0], p.hmax).forEach(w => dit(!D.verifier(d, w).ok, 'voisine acceptée'));
    note = sol.length + ' constructions, ' + d.nombre + ' ' + but + ' cubes (' + bons.length + ' façons)';
  } else if (d.type === 'vues') {
    const v = D.vues(h), sol = D.solutionsDesVues(v, p.hmax);
    dit(sol.length >= 1 && sol.some(s => JSON.stringify(s) === JSON.stringify(h)), 'le plan n’est pas solution');
    sol.forEach(s => dit(D.verifier(d, s).ok, 'solution refusée'));
    const cles = new Set(sol.map(s => JSON.stringify(s)));
    sol.forEach(s => voisines(s, p.hmax).forEach(w => { if (!cles.has(JSON.stringify(w))) dit(!D.verifier(d, w).ok, 'non-solution acceptée'); }));
    note = sol.length + ' construction(s) possibles, de ' + Math.min(...sol.map(D.total)) + ' à ' + Math.max(...sol.map(D.total)) + ' cubes, toutes acceptées';
  }
  dit(D.total(D.batiment(d)) > 0, 'pas de bâtiment');
  console.log(`${age} ans  ${d.id.padEnd(4)} ${d.type.padEnd(7)} ${note}`);
}
// les 35 hexaminos : 11 patrons de cube, pas un de plus
const formes = new Set(), norm = c => { const out = []; let t = c; for (let m = 0; m < 2; m++) { for (let r = 0; r < 4; r++) { const x0 = Math.min(...t.map(p => p[0])), y0 = Math.min(...t.map(p => p[1])); out.push(t.map(p => [p[0] - x0, p[1] - y0]).sort((a, b) => a[0] - b[0] || a[1] - b[1]).join(';')); t = t.map(p => [-p[1], p[0]]); } t = t.map(p => [-p[0], p[1]]); } return out.sort()[0]; };
let niveau = new Map([[norm([[0, 0]]), [[0, 0]]]]);
for (let n = 1; n < 6; n++) { const s = new Map(); for (const c of niveau.values()) for (const p of c) for (const d of [[1, 0], [-1, 0], [0, 1], [0, -1]]) { const q = [p[0] + d[0], p[1] + d[1]]; if (c.some(e => e[0] === q[0] && e[1] === q[1])) continue; const e = c.concat([q]); s.set(norm(e), e); } niveau = s; }
let cubes = 0; for (const c of niveau.values()) { const x0 = Math.min(...c.map(p => p[0])), y0 = Math.min(...c.map(p => p[1])), g = Array.from({ length: 6 }, () => Array(6).fill('.')); c.forEach(p => { g[p[1] - y0][p[0] - x0] = '#'; }); if (D.plier(g.map(l => l.join(''))).valide) cubes++; }
dit(niveau.size === 35 && cubes === 11, `hexaminos ${niveau.size}, patrons de cube ${cubes}`);
console.log(`patrons : ${niveau.size} hexaminos, ${cubes} donnent un cube (attendu : 35 et 11)`);
// chaque défi laisse un fait exact à retenir (dit et affiché à la réussite)
for (const age of [4, 7, 9]) for (const d of D.DEFIS[age]) {
  const f = D.fait(d); dit(typeof f === 'string' && f.length > 20 && /[.!]$/.test(f), `${d.id} : pas de fait à retenir`);
  if (d.type === 'copie') dit(f.includes(['zéro', 'un', 'deux', 'trois', 'quatre', 'cinq', 'six'][D.total(D.lire(d.plan))]), `${d.id} : le fait ne donne pas le bon nombre de cubes`);
  if (d.type === 'caches') { const h = D.lire(d.plan), c = D.caches(h); dit(c > 0 && f.includes(`que ${D.total(h) - c} :`), `${d.id} : le fait ne donne pas le bon nombre de cubes visibles`); }
  if (d.type === 'compte' && /dessous/.test(f)) dit(Math.max(...D.lire(d.plan).flat()) > 1, `${d.id} : pas de cube du dessous`);
}
console.log(fautes ? `\n${fautes} FAUTE(S)` : '\nTous les défis sont bons.'); process.exit(fautes ? 1 : 0);
