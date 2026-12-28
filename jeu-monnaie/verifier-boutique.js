/* node jeu-monnaie/verifier-boutique.js : refait autrement chaque compte de la petite boutique.
 * Les journées sont rejouées ici avec un autre calcul (on range les clients par limite et on compte, au lieu de les faire passer un par un), les calculs malins sont relus dans leur texte français. */
'use strict';
const B = require('./boutique-regles.js'), fs = require('fs'), path = require('path');
let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('  ✗ ' + t); } };
// un montant écrit en français, rendu en centimes
const lireE = t => { const m = /(\d+)(?:,(\d\d))?/.exec(t); return +m[1] * 100 + (m[2] ? +m[2] : 0); };

for (const niv of [1, 2, 3]) {
  const N = B.NIVEAUX[niv], tri = N.limites.slice().sort((a, b) => b - a); let gagnants = [], qtes = [];
  const attendu = (c, p) => { let veulent = 0; while (veulent < tri.length && tri[veulent] >= p) veulent++; const v = Math.min(veulent, c); return { veulent, v, reste: v * p - c * N.citron - N.frais }; };
  for (const p of N.prix) for (let c = 1; c <= N.max; c++) {
    const j = B.journee(niv, c, p), a = attendu(c, p), ou = `niveau ${niv}, ${c} citrons, ${p} c`;
    ok(j.verres === a.v && j.reste === a.reste && j.entre - j.sort === j.reste, ou + ' : le compte'); ok(j.chers === tri.length - a.veulent && j.sans === Math.max(0, a.veulent - c) && j.perdus === c - a.v, ou + ' : les clients');
    ok(j.clients.length === tri.length && j.clients.filter(q => q === 'achete').length === j.verres, ou + ' : chaque client a sa réponse');
    if (c === N.citronsSur) gagnants.push(a.reste); if (p === N.prixSur) qtes.push(a.reste);
    for (let k = 0; k < N.main; k++) {       // la monnaie : possible avec le tiroir, en neuf pièces au plus
      const d = B.paiement(niv, p, k); if (d === p) { ok(k % 2 === 0, ou + ' : l’appoint'); continue; } let du = d - p, pieces = 0; ok(du > 0 && [200, 500, 1000, 2000].includes(d), ou + ' : il donne ' + d);
      const m = new Array(du / 10 + 1).fill(99); m[0] = 0; for (let i = 1; i < m.length; i++) for (const v of N.pieces) if (v <= i * 10) m[i] = Math.min(m[i], m[i - v / 10] + 1); pieces = m[du / 10]; ok(pieces <= 9, ou + ' : monnaie impossible, ' + du);
    }
  }
  const haut = Math.max(...gagnants), ou = gagnants.indexOf(haut);
  ok(ou > 0 && ou < gagnants.length - 1, `niveau ${niv} : le meilleur prix n’est ni le plus bas ni le plus haut`); ok(gagnants[0] <= 0 && gagnants[gagnants.length - 1] < 0, `niveau ${niv} : trop bas il ne reste rien, trop haut on perd`); ok(gagnants.filter(g => g === haut).length === 1, `niveau ${niv} : un seul meilleur prix`);
  ok(attendu(N.max, N.prix[N.prix.length - 1]).v === 0, `niveau ${niv} : au prix le plus haut, personne n’achète`);
  const q = Math.max(...qtes), iq = qtes.indexOf(q) + 1, opt = niv === 1 ? [2, 3, 4, 5, 6] : niv === 2 ? [2, 4, 6, 8, 10] : [4, 8, 12, 16, 20]; ok(opt.includes(iq) && iq < N.max && iq > 2, `niveau ${niv} : la meilleure quantité (${iq}) est proposée, au milieu`);
  console.log(`niveau ${niv} : meilleur prix ${B.eu(N.prix[ou])} (il reste ${B.eu(haut)}) ; meilleure quantité ${iq} citrons (il reste ${B.eu(q)})`);

  // calculer malin : la réponse, refaite à partir de l'énoncé seul
  B.MALIN[niv].forEach((_, k) => { for (let i = 0; i < 400; i++) {
    const m = B.malin(niv, k), t = m.q.replace(/\u00a0/g, ' '), x = (t.match(/\d+(?:,\d\d)?/g) || []); let r;
    if (m.t === 'fois') { r = 0; for (let a = 0; a < +x[0]; a++) r += lireE(x[1]); }
    else if (m.t === 'double') r = lireE(x[0]) + lireE(x[1]);
    else if (m.t === 'reste' || m.t === 'verifie') r = lireE(x[0]) - lireE(x[1]);
    else if (m.t === 'rendre') r = lireE(x[1]) - lireE(x[0]);
    else if (m.t === 'part') r = lireE(x[1]) / 100 * +x[0];
    ok(r === m.r && r > 0 && Number.isInteger(r), `malin ${niv}.${k} : ${t} → ${m.r}, ici ${r}`); if (niv === 1) ok(r <= 1000 && r % 100 === 0, `malin 1.${k} : hors de la bande`); if (niv === 2) ok(r % 100 === 0 && r < 100000, 'malin 2 : des euros entiers');
    if (m.choix) { ok(new Set(m.choix).size === 3 && m.choix.filter(c => c === r).length === 1, `malin ${niv}.${k} : trois réponses, une bonne`); const U = niv === 2 ? 1000 : 100, pres = Math.round(lireE(x[0]) / U) * U - Math.round(lireE(x[1]) / U) * U, d = m.choix.map(c => Math.abs(c - pres)).sort((a, b) => a - b); ok(Math.abs(r - pres) === d[0] && d[1] > d[0] * 1.4 && d[1] - d[0] >= U / 2.6, `malin ${niv}.${k} : l’arrondi désigne la bonne réponse (${t} : ${m.choix})`); }
    // chaque égalité écrite dans la ruse est vraie
    const s = m.ruse.join(' ').replace(/\u00a0/g, ' ').replace(/ €/g, ''); for (const g of s.matchAll(/((?:\d+(?:[.,]\d+)?)(?: [+−×] \d+(?:[.,]\d+)?)+) = (\d+(?:[.,]\d+)?)/g)) { const c = g[1].replace(/,/g, '.').split(' '); let v = +c[0]; for (let a = 1; a < c.length; a += 2) v = c[a] === '+' ? v + +c[a + 1] : c[a] === '−' ? v - +c[a + 1] : v * +c[a + 1]; ok(Math.abs(v - +g[2].replace(',', '.')) < 1e-9, 'ruse fausse : ' + g[0]); }
    if (/\.\d/.test(s)) ok(false, 'un nombre à point, pas à virgule : ' + s);
  } });

  // mettre de côté : on empile jour après jour
  const b = B.BUTS[niv]; for (const p of b.taux ? b.taux.map(t => b.reste * t / 100) : b.parts) { let g = 0, d = 0; while (g < b.but) { g += p; d++; } ok(d === B.jours(b.but, p) && d <= 30 && p <= b.reste && Number.isInteger(p), `but ${niv} : ${p} c par jour, ${d} jours`); }
  // les pourcentages du soir tombent toujours sur des centimes entiers
  if (niv === 3) for (const p of N.prix) for (let c = 2; c <= N.max; c++) { const r = B.journee(3, c, p).reste; if (r > 0) [10, 20, 50].forEach(t => ok(r * t % 100 === 0, `part ${t} % de ${r}`)); }
  ok(['e', 's', 'r'].every(k => B.CARTES[niv].some(c => c[2] === k)), `carte ${niv} : les trois cases servent`);
}
[[0, '0 €'], [120, '1,20 €'], [105, '1,05 €'], [-600, '−6 €'], [2000, '20 €'], [60, '0,60 €']].forEach(([c, t]) => ok(B.eu(c) === t.replace(' ', '\u00a0'), 'écrire ' + t));

// les histoires : une question avant, une source, une date ; la légende est dite ; chaque adresse est dans sources.md
const src = fs.readFileSync(path.join(__dirname, '../outils-jeux/sources.md'), 'utf8');
B.HISTOIRES.forEach(h => { ok(/\?$/.test(h.q) && h.choix.length >= 2 && h.choix[h.bon] && h.rep && h.plus && h.date, h.id + ' : complète'); ok(/^https:/.test(h.src) && src.includes(h.src), h.id + ' : sa source est dans sources.md'); ok(!h.legende || /légende/i.test(h.rep), h.id + ' : la légende est dite'); });
ok(B.HISTOIRES.filter(h => h.legende).length === 1, 'une légende'); B.ETAPES.forEach(e => ok(B.HISTOIRES.some(h => h.id === e.histoire), e.id + ' : son histoire'));
const code = ['boutique.js', 'boutique-regles.js', 'boutique.html'].map(f => fs.readFileSync(path.join(__dirname, f), 'utf8')).join('\n');
ok(!/[47][ \u00a0]ans\b/.test(code), 'jamais « 4 ans » ni « 7 ans »'); ok(!/il faut d’abord finir/i.test(code), 'rien n’est fermé');
[...code.matchAll(/'(\.\.\/[^'#]+)(?:#[^']*)?'/g)].forEach(m => { const f = path.join(__dirname, m[1]); ok(fs.existsSync(f), 'lien mort : ' + m[1]); });
console.log(`La petite boutique : ${n} contrôles, ${ko} échec(s).`); if (ko) process.exitCode = 1;
