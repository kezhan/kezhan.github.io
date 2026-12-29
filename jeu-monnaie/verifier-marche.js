/* node jeu-monnaie/verifier-marche.js : refait autrement tout ce que montre « Le marché » de la petite boutique.
 * Les journées sont rejouées avec une autre écriture (des listes de verres, un par un), le prix posé est trouvé en comptant, comme un enfant avec les étiquettes, puis comparé à celui où mènent les jours. */
'use strict';
const M = require('./marche-regles.js'), fs = require('fs'), path = require('path');
let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('  ✗ ' + t); } };
function jour(limites, prix, k) {      // tous les verres sur une table ; chacun prend le moins cher qu'il accepte
  const table = []; for (let i = 0; i < k; i++) table.push({ s: 0, p: prix[0] }, { s: 1, p: prix[1] }); const ou = [];
  for (const lim of limites) {
    const reste = s => table.filter(v => v.s === s).length, choix = table.filter(v => v.p <= lim).sort((a, b) => a.p - b.p || reste(b.s) - reste(a.s) || a.s - b.s)[0];
    if (choix) { table.splice(table.indexOf(choix), 1); ou.push(choix.s); } else ou.push(lim < prix[0] && lim < prix[1] ? 'cher' : 'vide');
  }
  return { ou, reste: [0, 1].map(s => table.filter(v => v.s === s).length) };
}
for (const niv of [1, 2, 3]) {
  const N = M.MARCHES[niv], P = N.prix, compte = p => { let c = 0; for (const l of N.limites) if (l >= p) c++; return c; };
  ok(P.every((p, i) => !i || p > P[i - 1]) && P.every((p, i) => !i || compte(p) < compte(P[i - 1])), `niveau ${niv} : plus c’est cher, moins il y a d’acheteurs`);
  ok(N.debut.every(p => P.includes(p)) && N.debut[0] > N.debut[1], `niveau ${niv} : au début, le voisin est moins cher`);
  const poses = {};
  for (const [quand, k] of Object.entries(N.verres)) {
    const juste = P.filter(p => compte(p) === 2 * k); ok(juste.length === 1, `niveau ${niv}, ${quand} : un prix, et un seul, met d’accord ${2 * k} acheteurs`); const pj = poses[quand] = juste[0]; ok(M.equilibre(niv, 2 * k) === pj, `niveau ${niv}, ${quand} : le prix posé`);
    let long = 0;
    for (const a of P) for (const b of P) {
      const t = `niveau ${niv}, ${quand}, ${a}/${b}`, d = M.journee(niv, [a, b], k), r = jour(N.limites, [a, b], k);
      ok(d.gens.map(g => g.ou).join() === r.ou.join() && d.reste.join() === r.reste.join(), t + ' : où va chacun'); ok(d.vendus[0] + d.vendus[1] + d.cher + d.vide === N.limites.length && d.vendus.every((v, i) => v + d.reste[i] === k), t + ' : le compte des gens et des verres');
      const veut = [0, 1].map(i => r.reste[i] ? -1 : N.limites.some((l, g) => typeof r.ou[g] === 'string' && l >= [a, b][i]) ? 1 : 0); ok(veut.every((v, i) => v === M.envie(niv, d, i)), t + ' : envie de changer');
      ok(M.pose(niv, d) === (a === pj && b === pj), t + ' : posé seulement au prix juste, des deux côtés');
      // chacun son tour, qui que ce soit qui commence : on arrive toujours au même prix
      for (const premier of [0, 1]) { let q = [a, b], qui = premier, j = 0; for (; j < 40; j++) { const e = M.journee(niv, q, k); if (M.pose(niv, e)) break; if (!M.envie(niv, e, qui)) qui = 1 - qui; q = q.slice(); q[qui] = M.suivant(niv, e, qui); qui = 1 - qui; } ok(j < 14 && q[0] === pj && q[1] === pj, t + ' : le prix ne se pose pas (' + q + ')'); long = Math.max(long, j); }
      // l'enfant ne bouge plus au prix juste : le voisin l'y rejoint seul
      if (a === pj) { let q = [a, b], j = 0; for (; j < 40 && !M.pose(niv, M.journee(niv, q, k)); j++) q = [a, M.suivant(niv, M.journee(niv, q, k), 1)]; ok(q[1] === pj, t + ' : le voisin ne rejoint pas'); }
    }
    console.log(`niveau ${niv}, ${quand} : ${2 * k} verres, le prix se pose à ${(pj / 100).toFixed(2)} € en ${long} soirs au plus`);
  }
  ok(poses.rare > poses.normal, `niveau ${niv} : rare, donc plus cher`); if (poses.plein) ok(poses.plein < poses.normal, `niveau ${niv} : abondant, donc moins cher`);
  if (N.total) ok(P.filter(p => compte(p) === N.total).length === 1 && !Object.values(N.verres).includes(N.total / 2), `niveau ${niv} : la dernière question a une réponse, et ce n’est pas une journée déjà vue`);
  const d1 = M.journee(niv, N.debut, N.verres.normal); ok(d1.vendus[1] > d1.vendus[0] && d1.reste[0] > 0 && !d1.reste[1] && d1.vide > 0, `niveau ${niv} : le premier jour, le moins cher vend tout et l’autre non`);
  const g = M.journee(niv, [poses.normal, poses.normal], N.verres.rare); ok(g.vide === 2 * (N.verres.normal - N.verres.rare), `niveau ${niv} : le matin du gel, ceux qui achetaient repartent sans rien`);
}
// les échanges : on recompte les images avec un ensemble
const nb = m => new Set(m).size;
for (const [id, T] of Object.entries(M.TROCS)) {
  if (id === 'detour') {
    const [r, h] = T.gens, e = M.echange; ok(!T.moi.includes(T.but) && r.main.includes(T.but), 'détour : Renard a ce que l’on cherche'); ok(e(T.moi, r.main, ['soleil'], ['lune']).gainB <= 0, 'détour : Renard refuse d’abord');
    const un = e(T.moi, h.main, ['soleil'], ['etoile']); ok(un.gainB > 0, 'détour : Hibou accepte'); const deux = e(un.a, r.main, ['etoile'], ['lune']); ok(deux.gainB > 0 && deux.a.includes('lune'), 'détour : Renard accepte ensuite'); continue;
  }
  const paires = T.libre ? [...new Set(T.moi)].flatMap(a => [...new Set(T.lui)].map(b => [[a], [b]])) : [[T.donne, T.prend]]; let bons = 0;
  for (const [d, p] of paires) { const r = M.echange(T.moi, T.lui, d, p); ok(r.gainA === nb(r.a) - nb(T.moi) && r.gainB === nb(r.b) - nb(T.lui) && [...r.a, ...r.b].sort().join() === [...T.moi, ...T.lui].sort().join(), id + ' : aucune carte perdue, gains recomptés'); if (r.gainA > 0 && r.gainB > 0) bons++;
    if (id === 'deux') ok(r.gainA === 1 && r.gainB === 1, 'deux : chacun gagne une image'); if (id === 'un') ok(r.gainA < 0 && r.gainB > 0, 'un : bon pour un seul'); if (id === 'inegal') ok(r.gainA === 2 && r.gainB === 1, 'inégal : deux et un'); }
  if (T.libre) ok(bons === 1, 'libre : un seul échange bon pour les deux');
}
[1, 2, 3].forEach(v => ok(M.TOURS[v].every(t => M.TROCS[t]), 'tours ' + v));
// jamais de leçon : ni « le marché a raison », ni « c'est injuste » ; aucun âge à l'écran
const code = ['marche.js', 'marche-regles.js'].map(f => fs.readFileSync(path.join(__dirname, f), 'utf8')).join('\n');
ok(!/marché a (raison|tort)|c’est (injuste|normal de payer)|main invisible|voleur|profiteur/i.test(code), 'on ne dit pas qui a raison'); ok(!/\b\d+[ \u00a0]ans\b/.test(code), 'aucun âge');
[...code.matchAll(/'(\.\.\/[^'#]+)(?:#([^']*))?'/g)].forEach(m => ok(fs.existsSync(path.join(__dirname, m[1])), 'lien mort : ' + m[1])); ok(/id: 'or'/.test(fs.readFileSync(path.join(__dirname, '../jeu-frise/etapes.js'), 'utf8')), '« Trop d’or ! » est toujours dans la frise');
console.log(`Le marché : ${n} contrôles, ${ko} échec(s).`); if (ko) process.exitCode = 1;
