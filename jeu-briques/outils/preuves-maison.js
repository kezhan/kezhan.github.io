// La petite maison (lois-maison.js, maison.js) refaite autrement. verifier.js l'appelle : preuvesMaison(ok, relire).
// Ce qui est prouvé : les murs à cheval font un seul morceau, les murs alignés quatre ; le carton plié repose sur les briques sans les traverser, plots compris ; une goutte lâchée sur la pente finit dehors ; les longueurs de carton ; la maison refaite avec un sac au hasard tient.
// Ce qui ne l'est pas : le carton qui boit, les petites gouttes qui s'accrochent. Le jeu le demande après l'essai.
'use strict';
module.exports = (ok, relire) => {
  const L = global.LoisMaison, K = global.Briques, pres = (a, b) => Math.abs(a - b) < 1e-9;
  // les morceaux, retrouvés en coloriant les cases : deux cases l'une sur l'autre, ou de la même brique, sont du même morceau
  const combien = l => { const G = {}, lie = l.map((_, i) => i), de = i => lie[i] === i ? i : de(lie[i]); l.forEach((p, i) => K.cases(p).forEach(c => { const b = G[[c, p.y - 3]]; if (b !== undefined) lie[de(b)] = de(i); G[[c, p.y]] = i; })); return new Set(l.map((_, i) => de(i))).size; };
  for (const r of [2, 3]) { const bon = L.murs(r, true); ok(combien(bon) === 1, r + ' rangs à cheval : un morceau'); ok(combien(L.murs(r, false)) === 4, r + ' rangs alignés : quatre tours'); ok(relire(bon.concat(L.pignons(r, 1)), 'la petite maison de ' + r + ' rangs'), 'la petite maison se monte'); ok([0, 1].every(z => [0, 1, 6, 7].every(x => bon.some(p => K.cases(p).some(c => c[0] === x && c[1] === z + 2)))) && ![2, 3, 4, 5].some(x => bon.some(p => K.cases(p).some(c => c[0] === x && c[1] >= 2))), 'ouverte devant, et de la place dedans'); }
  // « chaque brique est à cheval sur deux autres »
  { const l = L.murs(3, true); l.filter(p => p.e === 1).forEach(p => ok(l.filter(q => q.e === 0 && K.dessus(p, q)).length === 2, 'au deuxième rang, à cheval sur deux')); }
  /* le carton : une droite de pente 1,2 k. Rien ne dépasse dessous : ni un coin de brique, ni un plot (0,2 de haut, 0,3 de rayon) */
  for (const k of [1, 2]) {
    const y = d => L.toit(k, d), B = 1.2 * k; ok(pres(y(1), B) && pres(y(2), 0), 'posé sur la brique et sur le bord du mur, ' + k); for (let e = -0.3; e <= 0.3; e += 0.05) { ok(y(0.5 + e) >= B + 0.2 - 1e-9, k + ' : les plots du haut'); }
    ok(y(1.8) >= 0.2 - 1e-9, k + ' : les plots du mur passent dessous'); ok(L.BORD >= 2.5, 'le toit dépasse du mur');
    // une goutte, par petits pas de temps : elle glisse, quitte le bord et tombe ; en plots et en secondes, g = 1226 plots/s²
    const a = Math.atan(1.2 * k); for (const d0 of [0.05, 0.6, 1.4, 2.3]) { let s = 0, w = 0, x = d0, h; const dt = 1e-4; while (x < L.BORD) { w += 1226 * Math.sin(a) * dt; s += w * dt; x = d0 + s * Math.cos(a); } ok(pres(L.bout(k, d0), L.BORD) && pres(L.bout(k, -d0), -L.BORD), 'elle quitte le toit au bord'); h = 3.6 + y(L.BORD); let vx = w * Math.cos(a), vy = -w * Math.sin(a); while (h > 0) { vy -= 1226 * dt; h += vy * dt; x += vx * dt; } ok(x > 2.7, k + ' : elle tombe plus loin que le mur (' + x.toFixed(2) + ')'); }
    ok(pres(L.carton(k), 2 * Math.hypot(L.BORD, 1.2 * k * L.BORD)), 'la longueur du carton');
  }
  ok(L.bout(0, 1) === null && L.toit(0, 0) === L.toit(0, 2.4), 'à plat, aucune pente : elle reste'); ok(L.carton(0) < L.carton(1) && L.carton(1) < L.carton(2), 'plus pointu, plus de carton'); ok(3 * 3 + 4 * 4 === 5 * 5, '3, 4, 5');
  // la maison refaite avec les briques de l'enfant
  let g = 5, oui = 0, change = 0; const h = k => { g = (g * 1103515245 + 12345) % 2147483648; return Math.floor(g / 2147483648 * k); }; for (let i = 0; i < 150; i++) { const sac = {}; K.ORDRE.forEach(t => { const v = h(3) ? h(3 + i % 14) : 0; if (v) sac[t] = v; }); const a = L.avec(K, sac), r = a.rangs; if (a.manque || !Object.keys(sac).length) { ok(a.l.length === (a.manque ? 9 : 13), 'sac vide ou trop petit'); continue; } oui++; if (a.change) change++; const c = K.compte(a.l); ok(Object.keys(c).every(t => c[t] <= (sac[t] || 0)) && relire(a.l, 'maison adaptée'), 'la maison adaptée tient'); const e = a.l.map(p => p.e); ok(e.every((x, j) => !j || x >= e[j - 1]) && Math.max(...e) === r, 'les rangs dans l’ordre'); ok(K.morceaux(a.l.filter(p => p.e < r)).length === 1, 'ses murs, sans les briques jaunes, font un seul morceau'); } ok(oui > 20 && change > 5, oui + ' maisons possibles, ' + change + ' adaptées');
};
