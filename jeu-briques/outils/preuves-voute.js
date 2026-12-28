// La voûte et les deux livres (lois-voute.js) refaits par la statique. verifier.js l'appelle : preuvesVoute(ok).
// Ce qui est prouvé : sans colle, une ligne de poussée passe dans toutes les pierres (théorème de l'arc : cela suffit pour qu'il tienne), seul ou avec le personnage n'importe où dessus ; sans les blocs, TOUTES les lignes possibles poussent les pieds trop fort pour la table ; les deux livres, avec leur épaisseur et leur corps rigide, pour une table glissante comme pour une table qui accroche.
// Ce qui ne l'est pas : la façon dont les pierres roulent en tombant, le frottement de la table de l'enfant.
'use strict';
module.exports = ok => {
  const L = global.LoisVoute, P = L.pierres(), S = P.map(p => { let a = 0, x = 0; p.forEach((q, i) => { const r = p[(i + 1) % p.length], c = q[0] * r[1] - r[0] * q[1]; a += c; x += (q[0] + r[0]) * c; }); return { a: Math.abs(a / 2), x: x / (3 * a) }; });
  const cle = p => p.map(q => q.map(v => v.toFixed(6)).join()).sort().join(' '); ok(P.length === 7 && P.every((p, i) => cle(p.map(q => [-q[0] + 0, q[1]])).replace(/-0\.0+(?=[ ,]|$)/g, '0.000000') === cle(P[6 - i]).replace(/-0\.0+(?=[ ,]|$)/g, '0.000000')), 'sept pierres, pareilles à gauche et à droite');
  ok(P.every(p => p.every(q => q[1] > -1e-9)) && P[0].filter(q => Math.abs(q[1]) < 1e-9).length === 2, 'rien sous la table, deux pieds à plat');
  // les joints : [intérieur, extérieur], le pied gauche d'abord (la table)
  const J = []; for (let i = 0; i <= 7; i++) { const a = -L.A + i * 2 * L.A / 7; J.push([[L.R * Math.sin(a), L.BAS + L.R * Math.cos(a)], [(L.R + L.E) * Math.sin(a), L.BAS + (L.R + L.E) * Math.cos(a)]]); } J[0][1] = [-L.PIED, 0]; J[7][1] = [L.PIED, 0];
  const total = S.reduce((s, p) => s + p.a, 0);
  /* la poussée H, la charge V au pied gauche et son point d'appui x0 donnent toute la ligne ; on les essaie finement. charge : { w, x } posée dessus. FROT : pierre contre pierre */
  function lignes(charge, FROT) {
    const w = charge ? charge.w : 0; let mini = Infinity, n = 0; for (let h = 0.05; h <= 2.5; h += 0.01) { const H = h * total;
      for (let u = 0.02; u < 1; u += 0.04) { const x0 = J[0][0][0] + (J[0][1][0] - J[0][0][0]) * u; for (let v = 0.02; v < 1; v += 0.04) {
        const x7 = J[7][0][0] + (J[7][1][0] - J[7][0][0]) * v, V = (S.reduce((s, p) => s + p.a * (x7 - p.x), 0) + (w ? w * (x7 - charge.x) : 0)) / (x7 - x0); let bon = true, N = V, mx = V * x0;      // N : ce qui reste à porter ; mx : son moment
        for (let i = 1; i < 7 && bon; i++) { N -= S[i - 1].a; mx -= S[i - 1].a * S[i - 1].x; const ici = w && charge.x < (J[i][0][0] + J[i][1][0]) / 2, n1 = N - (ici ? w : 0), m1 = mx - (ici ? w * charge.x : 0);      // sur le joint : point p = a + t (b − a), avec H · y = n1 · x − m1
          const [a, b] = J[i], dx = b[0] - a[0], dy = b[1] - a[1], t = (n1 * a[0] - m1 - H * a[1]) / (H * dy - n1 * dx), l = Math.hypot(dx, dy), normal = Math.abs(H * dy - n1 * dx) / l, long = Math.abs(H * dx + n1 * dy) / l; bon = t > 0.02 && t < 0.98 && long <= FROT * normal; }
        if (bon) { n++; mini = Math.min(mini, H / Math.max(V, total + w - V)); } } } }
    return { n, mini };
  }
  const seul = lignes(null, 0.5); ok(seul.n > 0, 'sans colle, l’arc tient entre ses blocs');
  ok(seul.mini > 0.55, 'sans les blocs, les pieds poussent trop : au moins ' + seul.mini.toFixed(2) + ' fois leur poids'); const large = lignes(null, 5); ok(large.mini > 0.55, 'même si les pierres accrochent très fort entre elles : ' + large.mini.toFixed(2));
  for (const x of [-5, -3.5, -2, 0, 2, 3.5, 5]) ok(lignes({ w: total * 0.06, x }, 0.5).n > 0, 'le personnage dessus, à ' + x);
  // chaque bloc, du même poids que la pierre à taille égale, retient la plus petite poussée avec l'aide du pied, sur une table ordinaire (0,4)
  ok(seul.mini * total / 2 < 0.4 * (L.BLOC[0] * L.BLOC[1] + total / 2), 'les blocs sont assez lourds'); ok(L.dessus(0) > L.BLOC[1] && L.dessus(L.PIED) > 0.5, 'le dessus du pont');
  // les livres : un corps rigide épais de e (en longueurs), au pied rugueux de m ; on cherche s'il existe un appui en haut (force à plat, F) qui l'équilibre
  for (const e of [0, 0.07, 0.8 / 6]) for (const [nom, a] of Object.entries(L.ANGLES)) { const g = Math.cos(a) / 2 - e / 2 * Math.sin(a), F = g / Math.sin(a); for (const m of [0.25, 0.3, 0.4, 0.5, 0.55]) ok((F <= m) === (nom === 'droit') && L.tient(a, false) === (nom === 'droit'), nom + ', épais de ' + e + ', table ' + m + ' : pousse ' + F.toFixed(2)); ok(Math.abs(F - (L.pousse(a) - e / 2)) < 1e-9, 'la poussée d’un livre'); if (nom === 'couche') ok(F <= 0.25 + 0.25 * 3, 'une pile de trois livres retient le pied, même sur une table glissante'); }
  ok(L.tient(L.ANGLES.couche, true) && L.pousse(L.ANGLES.couche) > 3 * L.pousse(L.ANGLES.droit), 'plus couché, plus de poussée'); ok(Math.abs(L.pousse(Math.atan2(1, 1)) - 0.5) < 1e-9 && Math.abs(L.pousse(Math.atan2(1, 2)) - 1) < 1e-9, 'un demi-livre, puis un livre entier');
  return { seul, large };
};
