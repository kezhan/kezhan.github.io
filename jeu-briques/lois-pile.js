/* Les lois de la pile qui penche, sans aucun dessin (pile.js s'en sert ; verifier.js les refait autrement).
 * POSÉES (livres, dominos, briques couchées) : rien ne les accroche. À chaque étage, le milieu du poids de tout ce qui est au-dessus doit rester au-dessus de ce qui porte.
 *   L'unité est la longueur d'un objet. « b » : de combien chaque objet, du bas vers le haut, dépasse du bord de la table (son bout droit ; négatif : il est en retrait).
 * EMBOÎTÉES : les plots tirent autant qu'ils portent, la pile est un seul morceau. Une seule question reste : le milieu du poids de TOUT est-il au-dessus de la partie de la brique du bas posée sur la table ?
 *   L'unité est le plot, une brique en fait 4 ; « q » : le décalage de chaque brique par rapport à celle du bas, en plots entiers. On suppose qu'aucun plot ne lâche. */
(function (monde) {
  'use strict';
  var P = {};
  // la k-ième poussée en partant du haut : 1/2, 1/4, 1/6, 1/8 de longueur
  P.poussee = function (k) { return 1 / (2 * k); };
  P.total = function (n) { var s = 0; for (var k = 1; k <= n; k++) s += P.poussee(k); return s; };
  // la meilleure pile de n objets pareils, un par étage, du bas vers le haut
  P.meilleure = function (n) { var b = [], s = 0; for (var k = n; k >= 1; k--) { s += P.poussee(k); b.push(s); } return b; };
  // combien d'objets pour dépasser de « long » longueurs
  P.combien = function (long) { var n = 0, s = 0; while (s <= long) { n++; s += P.poussee(n); } return n; };
  // des objets de poids différents, du haut vers le bas : la pile dépasse au plus de…
  P.totalPoids = function (m) { var s = 0, t = 0; m.forEach(function (p) { t += p; s += p / t / 2; }); return s; };
  /* L'état d'une pile posée : marge, la plus petite distance entre un milieu de poids et le bord qui le porte (négative : ça tombe) ; joint, l'étage où cela se joue (0 : le bord de la table) ;
   * milieu, où est ce milieu de poids. Un objet peut aussi tomber en arrière, du côté de la table : la marge en tient compte. */
  P.etat = function (b) {
    var r = { marge: 1e9, joint: 0, milieu: 0, sens: 1 }, s = 0, i, m, bord, d, g; for (i = b.length - 1; i >= 0; i--) { s += b[i] - 0.5; m = s / (b.length - i); bord = i ? b[i - 1] : Math.min(0, b[0]); d = bord - m; g = i ? m - (b[i - 1] - 1) : 1e9; if (Math.min(d, g) < r.marge + 1e-9) r = { marge: Math.min(d, g), joint: i, milieu: m, sens: d <= g ? 1 : -1 }; } return r;
  };

  /* ---------- emboîtées ---------- */
  P.LONG = 4;
  // une pile que l'on pousse d'un bloc : recul, où est le milieu de tout, compté depuis le bout droit de la brique du bas ; depasse, jusqu'où va le bout le plus loin quand ce milieu arrive au bord ; tient, si elle reste debout avant même qu'on la pousse
  P.bloc = function (q) { var m = q.reduce(function (a, x) { return a + x; }, 0) / q.length - P.LONG / 2, loin = Math.max.apply(null, q); return { milieu: m, tient: m <= 1e-9 && m >= -P.LONG - 1e-9, depasse: loin - m }; };
  P.accroche = function (q) { return q.every(function (x, i) { return !i || Math.abs(x - q[i - 1]) < P.LONG; }); };      // un plot en commun au moins, d'un étage à l'autre
  P.record = function (n) { var r = { depasse: 0, q: [] }; (function pose(q) { if (q.length === n) { var e = P.bloc(q); if (e.tient && e.depasse > r.depasse + 1e-9) r = { depasse: e.depasse, q: q }; return; } for (var d = 1 - P.LONG; d < P.LONG; d++) pose(q.concat([q[q.length - 1] + d])); })([0]); return r; };
  monde.LoisPile = P;
})(typeof window === 'undefined' ? global : window);
