/* Le carrefour : des calculs, sans page (verifier.js le fait tourner tout seul). Vu d'en haut, deux rues qui se croisent en (200, 200) :
 * rue 0, de gauche à droite (y = 215) ; rue 1, de haut en bas (x = 185). s : la distance parcourue par une voiture, le milieu du carrefour est à 200. La ligne d'arrêt est à LIGNE.
 * Un feu : 'v' vert, 'o' orange, 'r' rouge. Les piétons traversent la rue 0 et la rue 1 ensemble quand tout est rouge pour les voitures. */
(function (R) {
  'use strict';
  var LIGNE = 142, SORTIE = 262, V = 62, FREIN = 95, L = 34, ECART = 46;
  function neuf(o) { return { t: 0, feu: ['v', 'r'], voitures: [[], []], pietons: [], passees: [0, 0], peurs: 0, traverses: 0, attente: 0, n: 0, o: o, apres: [0.4, 1.2], coule: 0, peurA: -9, graine: o.graine || 3, vert: -1, fini: 0 }; }
  function h(e) { e.graine = (e.graine * 16807) % 2147483647; return e.graine / 2147483647; }
  function dedans(v) { return v.s > LIGNE + 4 && v.s < SORTIE; }
  function avancer(e, dt) {
    e.t += dt;
    [0, 1].forEach(function (r) {
      e.apres[r] -= dt; var f = e.voitures[r], der = f[f.length - 1]; if (e.apres[r] <= 0 && (!der || der.s > ECART) && f.length < 5) { f.push({ s: -20, v: V, c: Math.floor(h(e) * 6), k: e.n++ }); e.apres[r] = e.o.debit[r] * (0.7 + h(e) * 0.6); }
      var croise = e.voitures[1 - r].some(dedans);
      f.forEach(function (v, i) {
        var but = V, stop = v.v * v.v / (2 * FREIN), devant = f[i - 1]; if (devant && devant.s - v.s < ECART + stop) but = Math.min(but, devant.s - v.s < ECART ? 0 : devant.v);
        if (v.s <= LIGNE) { var reste = LIGNE - v.s, peut = reste >= stop - 1; if (e.feu[r] !== 'v' && peut && reste < stop + 14) but = 0; if (e.feu[r] === 'v' && croise && !e.o.presse && reste < stop + 14 && peut) but = 0; if (e.pietons.some(function (p) { return p.sur; }) && reste < stop + 14 && peut) but = 0; }
        // au milieu, une voiture arrive de l'autre rue : on pile
        if (dedans(v) && v.s < 178 && e.voitures[1 - r].some(function (w) { return dedans(w) && w.s < 232; }) && (r === 1 || e.voitures[1].filter(function (w) { return dedans(w) && w.s < 178; }).length === 0)) { but = 0; if (!v.peur) { v.peur = 1; e.peurs++; e.peurA = e.t; } }
        v.v += Math.max(-FREIN * (v.peur ? 2.4 : 1) * dt, Math.min(55 * dt, but - v.v)); v.v = Math.max(0, v.v); v.s += v.v * dt; if (v.v < 4 && v.s <= LIGNE) e.attente += dt; if (!v.ok && v.s > SORTIE) { v.ok = 1; e.passees[r]++; }
      });
      if (f[0] && f[0].s > 430) f.shift();
    });
    // les piétons
    if (e.o.pietons) { e.coule -= dt; if (e.coule <= 0 && e.pietons.length < 4) { e.pietons.push({ s: 0, k: e.n++, sur: 0, t: 0 }); e.coule = e.o.pietons * (0.7 + h(e) * 0.6); } e.pietons.forEach(function (p) { if (!p.sur && e.feu[0] === 'r' && e.feu[1] === 'r' && e.marche && !e.voitures[0].concat(e.voitures[1]).some(dedans)) p.sur = 1; if (p.sur) p.s += 30 * dt; else p.t += dt; if (p.s > 92 && !p.ok) { p.ok = 1; e.traverses++; } }); e.pietons = e.pietons.filter(function (p) { return p.s <= 100; }); }
    return e;
  }
  // les feux tout seuls : tant de secondes de vert pour chaque rue, 2 s d'orange, 1 s où tout est rouge ; rend les voitures passées et l'attente moyenne
  function cycle(e, a, b) { var T = a + b + 6, t = e.t % T; e.feu = t < a ? ['v', 'r'] : t < a + 2 ? ['o', 'r'] : t < a + 3 ? ['r', 'r'] : t < a + 3 + b ? ['r', 'v'] : t < a + b + 5 ? ['r', 'o'] : ['r', 'r']; }
  function essai(o, a, b, duree) { var e = neuf(o); while (e.t < duree) { cycle(e, a, b); avancer(e, 0.05); } var n = e.passees[0] + e.passees[1]; return { passees: n, attente: e.attente / Math.max(1, e.n), peurs: e.peurs }; }
  R.Feux = { neuf: neuf, avancer: avancer, cycle: cycle, essai: essai, LIGNE: LIGNE }; if (typeof module !== 'undefined' && module.exports) module.exports = R.Feux;
})(typeof window !== 'undefined' ? window : {});
