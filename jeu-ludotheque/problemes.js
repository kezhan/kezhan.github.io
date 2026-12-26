// La ludothèque : les problèmes de l'étagère difficile. Une position prise dans une vraie partie, Soleil joue et gagne en 1, 2 ou 3 coups,
// quoi que réponde l'autre. Un seul premier coup est bon (vérifié par verifier.js, qui recalcule tout). Au Nim, il faut trouver
// combien prendre pour être sûr de gagner. Les positions viennent de outils/chercher-problemes.js.
// Chargé par la page (window.Problemes) et par node.
(function (racine) {
  'use strict';
  var R = typeof module !== 'undefined' && module.exports ? require('./regles.js') : racine.Regles, P = {};
  // n : en combien de coups ; p : la position (« 0 » Soleil, « 1 » Lune ; aux dames, 1 et 2 Soleil, 3 et 4 Lune ; à l'awalé, les trous puis les greniers)
  P.LISTE = {
    quatre: [{ n: 2, p: '.1.00.....1......0......1.................' }, { n: 2, p: '..01.01..10.00..11.1......0...............' }, { n: 2, p: '010001..101.1..000.0..111.1...0......1....' }, { n: 3, p: '..10001...101....00.....11................' }, { n: 3, p: '.10001..101....000....111.................' }, { n: 3, p: '.1010.1...01.0...10.....10.....01.....1...' }],
    dames: [{ n: 2, p: '000000000000020100000000000001000040' }, { n: 2, p: '000000102000000000000020000004000000' }, { n: 2, p: '000200000000040200000000000000002000' }, { n: 3, p: '000004000000000000002000000002004000' }, { n: 3, p: '020000000000010004200000000000004000' }, { n: 3, p: '000200002020000100403000000000000000' }],
    awale: [{ n: 1, p: [2, 2, 1, 4, 2, 5, 1, 0, 1, 1, 1, 1, 20, 7] }, { n: 1, p: [1, 2, 2, 1, 4, 1, 1, 1, 1, 1, 0, 2, 19, 12] }, { n: 2, p: [0, 1, 0, 5, 5, 1, 1, 1, 0, 1, 0, 0, 21, 12] }, { n: 2, p: [1, 0, 5, 0, 4, 1, 0, 0, 0, 2, 2, 1, 22, 10] }, { n: 3, p: [1, 7, 1, 3, 7, 1, 1, 1, 1, 0, 2, 2, 16, 5] }, { n: 3, p: [2, 4, 2, 4, 1, 5, 0, 2, 2, 2, 1, 3, 12, 8] }],
    moulin: [{ n: 2, p: '......0..0.1100010.0....' }, { n: 2, p: '.0..1..0.000.00....1..01' }, { n: 2, p: '1.0..0..00...10.01.01.00' }, { n: 2, p: '....0...00100...01...100' }, { n: 2, p: '1010.....0011.000.0...0.' }, { n: 2, p: '.00....000101010..1....0' }],
    nim: [{ n: 9, p: [10, 3] }, { n: 9, p: [14, 4] }, { n: 9, p: [15, 5] }, { n: 9, p: [19, 3] }, { n: 9, p: [23, 4] }, { n: 9, p: [22, 6] }]
  };
  function lettres(t) { return t.split('').map(function (x) { return x === '.' ? -1 : +x; }); }
  function combien(t, j) { return t.filter(function (x) { return x === j; }).length; }
  P.etat = function (id, k) {
    var q = P.LISTE[id][k], t;
    if (id === 'nim') return { n: q.p[0], depart: q.p[0], max: q.p[1], tour: 0, der: 0, coupsJoues: 0 };
    if (id === 'awale') return { t: q.p.slice(0, 12), gr: q.p.slice(12), total: 48, tour: 0, n: 0, der: null, f: null };
    t = lettres(q.p);
    if (id === 'dames') return { b: t, tour: 0, n: 0, calme: 0, der: null, f: null };
    if (id === 'moulin') return { p: t, main: [0, 0], reste: [combien(t, 0), combien(t, 1)], tour: 0, n: 0, calme: 0, der: null, f: null };
    var h = [0, 0, 0, 0, 0, 0, 0]; t.forEach(function (x, i) { if (x >= 0) h[i % 7]++; });
    return { g: t, h: h, tour: 0, n: combien(t, 0) + combien(t, 1), der: -1, besoin: [4, 4], f: null };
  };
  // Soleil gagne-t-il encore, à coup sûr, en jouant au plus n coups ? (s peut être au tour de l'un ou de l'autre)
  P.gagne = function (id, s, n) {
    if (id === 'nim') return s.n === 0 ? s.tour === 1 : (s.n % (s.max + 1) !== 0) === (s.tour === 0);
    var J = R[id], f = J.fin(s), i, cs;
    if (f) return f.gagnant === 0;
    if (n <= 0) return false;
    cs = J.coups(s);
    if (s.tour === 0) { for (i = 0; i < cs.length; i++) if (P.gagne(id, J.jouer(s, cs[i]), n - 1)) return true; return false; }
    for (i = 0; i < cs.length; i++) if (!P.gagne(id, J.jouer(s, cs[i]), n)) return false;
    return true;
  };
  P.bons = function (id, s, n) { return R[id].coups(s).filter(function (c) { return P.gagne(id, R[id].jouer(s, c), n - 1); }); };
  // la réponse de Lune : celle qui fait échouer le plan s'il y en a une, sinon celle qui résiste le plus longtemps
  P.reponse = function (id, s, n) {
    var J = R[id], cs = J.coups(s), m, bons;
    for (m = 0; m <= n; m++) {
      bons = cs.filter(function (c) { var t = J.jouer(s, c), f = J.fin(t); return f ? f.gagnant !== 0 : !P.gagne(id, t, n - m); });
      if (bons.length) { var tue = bons.filter(function (c) { var f = J.fin(J.jouer(s, c)); return f && f.gagnant === 1; }); return (tue.length ? tue : bons)[0]; }
      if (id === 'nim') return cs[s.n % cs.length];
    }
    return cs[0];
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = P; else racine.Problemes = P;
})(typeof window !== 'undefined' ? window : this);
