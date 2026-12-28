/* Le plan du chemin : où poser chaque idée d'une famille pour que l'œil la suive de haut en bas, du plus simple au plus avancé. Rien que du calcul : la page (carte.js) dessine, verifier-carte.js contrôle.
 * - un étage par niveau d'école ; deux idées du même niveau dont l'une prépare l'autre prennent deux rangées ;
 * - une route par lien direct. Si « a » prépare « b » et « b » prépare « c », la route de « a » à « c » passe déjà par « b » : on ne la double pas ;
 * - une route longue garde un couloir à elle dans les rangées qu'elle traverse, elle ne passe donc jamais sous une idée ; les routes d'une même idée partagent leur couloir.
 * PlanChemin(cases, niveaux, large) rend { l: largeur d'une idée, rangs: [{ niv, objets: [{ id, x }] ou { de, x } (un couloir) }], routes: [{ de, a, x: [une place par rangée traversée] }] } */
(function (racine) {
  'use strict';
  var COULOIR = 20, ECART = 8;
  function liens(cases) {      // [avant, après], sans les raccourcis
    var ici = {}; cases.forEach(function (c) { ici[c.id] = c; });
    function mene(a, b) { return ici[b].avant.some(function (x) { return ici[x] && (x === a || mene(a, x)); }); }
    var l = []; cases.forEach(function (c) { c.avant.forEach(function (a) { if (ici[a] && !c.avant.some(function (b) { return b !== a && ici[b] && mene(a, b); })) l.push([a, c.id]); }); }); return l;
  }
  function permutations(l) { if (l.length < 2) return [l]; var o = []; l.forEach(function (x, i) { permutations(l.slice(0, i).concat(l.slice(i + 1))).forEach(function (r) { o.push([x].concat(r)); }); }); return o; }
  function plan(cases, niveaux, large) {
    var R = {}, rangs = [], L = liens(cases), base = 0;
    niveaux.forEach(function (v) { var l = cases.filter(function (c) { return c.niv === v[0]; }), haut = 0; if (!l.length) return; l.forEach(function (c) { var h = 0; c.avant.forEach(function (a) { if (l.some(function (x) { return x.id === a; })) h = Math.max(h, R[a] - base + 1); }); R[c.id] = base + h; haut = Math.max(haut, h); (rangs[base + h] = rangs[base + h] || { niv: v[0], objets: [] }).objets.push({ id: c.id }); }); base += haut + 1; });
    var fils = [], place = {}; rangs.forEach(function () { fils.push([]); });      // fils[r] : les traits entre la rangée r et la suivante
    function objet(r, cle) { return place[r + ' ' + cle]; }
    rangs.forEach(function (g, r) { g.objets.forEach(function (o) { place[r + ' ' + o.id] = o; }); });
    var routes = L.map(function (k) { var suite = [objet(R[k[0]], k[0])], r, o; for (r = R[k[0]] + 1; r < R[k[1]]; r++) { o = objet(r, '>' + k[0]); if (!o) { o = place[r + ' >' + k[0]] = { de: k[0] }; rangs[r].objets.push(o); } suite.push(o); } suite.push(objet(R[k[1]], k[1])); suite.forEach(function (o, i) { if (i && !fils[R[k[0]] + i - 1].some(function (f) { return f[0] === suite[i - 1] && f[1] === o; })) fils[R[k[0]] + i - 1].push([suite[i - 1], o]); }); return { de: k[0], a: k[1], r: R[k[0]], par: suite }; });
    // l'ordre dans chaque rangée : le moins de croisements possible, puis les routes les plus droites
    function cout(r) { var A = rangs[r].objets, B = rangs[r + 1] && rangs[r + 1].objets, s = 0, f = fils[r]; if (!B) return 0; f.forEach(function (p, i) { var a = A.indexOf(p[0]), b = B.indexOf(p[1]); s += Math.abs(a - (A.length - 1) / 2 - b + (B.length - 1) / 2) * 0.05; for (var j = 0; j < i; j++) if ((A.indexOf(f[j][0]) - a) * (B.indexOf(f[j][1]) - b) < 0) s += 1; }); return s; }
    function total() { return rangs.reduce(function (s, g, r) { return s + cout(r); }, 0); }
    for (var tour = 0, avant = 1e9; tour < 12 && total() < avant - 1e-9; tour++) { avant = total(); rangs.map(function (g, r) { return r; }).concat(rangs.map(function (g, r) { return rangs.length - 1 - r; })).forEach(function (r) { var mieux = rangs[r].objets, c = 1e9; permutations(mieux).forEach(function (p) { rangs[r].objets = p; var k = (r ? cout(r - 1) : 0) + cout(r); if (k < c - 1e-9) { c = k; mieux = p; } }); rangs[r].objets = mieux; }); }
    // la largeur d'une idée : la même partout, pour que la rangée la plus pleine tienne
    var l = large > 700 ? 176 : 138; rangs.forEach(function (g) { var n = g.objets.filter(function (o) { return o.id; }).length, k = g.objets.length - n; l = Math.min(l, Math.floor((large - k * COULOIR - (n + k - 1) * ECART) / n)); });
    function demi(o) { return (o.id ? l : COULOIR) / 2; }
    // poser une rangée au plus près de ce que chacun veut, dans l'ordre et sans se toucher
    function poser(g, veut) { var d = 0, dec = g.objets.map(function (o, i) { if (i) d += demi(g.objets[i - 1]) + ECART + demi(o); return d; }), blocs = []; veut.forEach(function (v, i) { var b = { s: v - dec[i], n: 1 }; while (blocs.length && blocs[blocs.length - 1].s / blocs[blocs.length - 1].n > b.s / b.n) { var q = blocs.pop(); b.s += q.s; b.n += q.n; } blocs.push(b); }); var i = 0, bas = demi(g.objets[0]), haut = large - demi(g.objets[g.objets.length - 1]) - d; blocs.forEach(function (b) { for (var k = 0; k < b.n; k++, i++) g.objets[i].x = Math.max(bas, Math.min(haut, b.s / b.n)) + dec[i]; }); }
    rangs.forEach(function (g) { poser(g, g.objets.map(function () { return large / 2; })); });
    // un chemin qui serpente : chaque rangée penche un peu, d'un côté puis de l'autre
    function penche(r) { return Math.min(0.2 * large, 170) * Math.sin(r * 1.35); }
    for (tour = 0; tour < 30; tour++) rangs.forEach(function (g, r) { poser(g, g.objets.map(function (o) { var s = 0, n = 0; [r - 1, r].forEach(function (k) { (fils[k] || []).forEach(function (f) { var autre = k < r ? f[1] === o && f[0] : f[0] === o && f[1]; if (autre) { s += autre.x - penche(k < r ? r - 1 : r + 1); n++; } }); }); return (n ? 0.7 * s / n + 0.3 * large / 2 : large / 2) + penche(r); })); });
    return { l: l, rangs: rangs, routes: routes.map(function (q) { return { de: q.de, a: q.a, r: q.r, x: q.par.map(function (o) { return o.x; }) }; }) };
  }
  plan.liens = liens; if (typeof module === 'object' && module.exports) module.exports = plan; else racine.PlanChemin = plan;
})(this);
