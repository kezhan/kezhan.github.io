/* Les lois du robot en briques : une rangée de briques est une liste d'ordres, le robot ne fait que ce qui est écrit. Sans dessin : la page (robot.js) et les preuves (outils/preuves-robot.js) s'en servent.
 * Une rangée : A un pas (verte), D un quart de tour à droite (jaune), G à gauche (bleue), Rn … F refaire n fois ce qui est entre la rouge et la blanche, C « si coussin devant, tourne à droite, sinon avance » (orange), J « avance jusqu'au coussin » (grise).
 * Un tapis : { w, h, x, y, d, murs: [[x, y]], but: [x, y] } ; d : 0 haut, 1 droite, 2 bas, 3 gauche. Devant un coussin ou au bord, le robot dit « boum » et ne bouge pas, puis il continue sa liste. */
(function (monde) {
  'use strict';
  var DIRS = [[0, -1], [1, 0], [0, 1], [-1, 0]];
  function fois(b) { return b.charAt(0) === 'R' ? +b.slice(1) : 0; }
  // une rouge a sa blanche, avec au moins un ordre entre les deux ; pas de rouge dans une rouge
  function valide(p) { var o = -1; for (var i = 0; i < p.length; i++) { if (fois(p[i])) { if (o >= 0) return false; o = i; } else if (p[i] === 'F') { if (o < 0 || i === o + 1) return false; o = -1; } } return o < 0; }
  // les ordres un par un, chacun avec le numéro de sa brique et le tour où l'on est
  function deplier(p) { var l = [], i, j, k, n; for (i = 0; i < p.length; i++) { n = fois(p[i]); if (!n) { if (p[i] !== 'F') l.push({ i: i, o: p[i], t: 0, r: -1 }); continue; } for (j = i + 1; p[j] !== 'F'; j++); for (k = 1; k <= n; k++) for (var q = i + 1; q < j; q++) l.push({ i: q, o: p[q], t: k, r: i }); i = j; } return l; }
  function bloque(m, x, y) { return x < 0 || y < 0 || x >= m.w || y >= m.h || (m.murs || []).some(function (c) { return c[0] === x && c[1] === y; }); }
  // tout ce que fait le robot : un pas par geste, avec l'endroit où il est après
  function jouer(m, p) {
    var x = m.x, y = m.y, d = m.d, l = [];
    function pas(e, boum) { l.push({ i: e.i, t: e.t, r: e.r, o: e.o, x: x, y: y, d: d, boum: !!boum }); }
    function avance(e) { var nx = x + DIRS[d][0], ny = y + DIRS[d][1]; if (bloque(m, nx, ny)) return pas(e, true); x = nx; y = ny; pas(e); }
    deplier(p).forEach(function (e) {
      if (e.o === 'A') avance(e); else if (e.o === 'D' || e.o === 'G') { d = (d + (e.o === 'D' ? 1 : 3)) % 4; pas(e); }
      else if (e.o === 'C') { if (bloque(m, x + DIRS[d][0], y + DIRS[d][1])) { d = (d + 1) % 4; pas(e); } else avance(e); }
      else if (e.o === 'J') while (!bloque(m, x + DIRS[d][0], y + DIRS[d][1])) avance(e);
    }); return l;
  }
  function fin(m, p) { var l = jouer(m, p); return l.length ? l[l.length - 1] : { x: m.x, y: m.y, d: m.d }; }
  // les cases traversées, dans l'ordre ; tourner sur place n'y change rien
  function cases(m, p) { var l = [m.x + ',' + m.y]; jouer(m, p).forEach(function (e) { var c = e.x + ',' + e.y; if (c !== l[l.length - 1]) l.push(c); }); return l; }
  function arrive(m, p) { var f = fin(m, p); return !!m.but && f.x === m.but[0] && f.y === m.but[1]; }
  // un tapis juste assez grand pour une rangée libre, celle que l'enfant recopie : jamais de bord sur le chemin
  function tapisPour(p, mini) { var g = 200, m = { w: 2 * g, h: 2 * g, x: g, y: g, d: 0, murs: [] }, xs = [g], ys = [g]; if (valide(p)) jouer(m, p).forEach(function (e) { xs.push(e.x); ys.push(e.y); }); var a = Math.min.apply(null, xs), b = Math.max.apply(null, xs), c = Math.min.apply(null, ys), e = Math.max.apply(null, ys); mini = mini || 4; while (b - a + 1 < mini) { if ((b - a) % 2) a--; else b++; } while (e - c + 1 < mini) c--; return { w: b - a + 1, h: e - c + 1, x: g - a, y: g - c, d: 0, murs: [] }; }

  /* ---------- des rangées au hasard, toutes prouvables ---------- */
  function un(h, l) { return l[Math.floor(h() * l.length)]; }
  function ordres(h, n, avec) { var l = [], o; while (l.length < n) { o = h() < 0.6 ? 'A' : un(h, avec); if (o !== 'A' && l.length && l[l.length - 1] !== 'A') o = 'A'; l.push(o); } return l; }
  function rangee(h, niv, droit) {
    if (droit) return ordres(h, 2 + Math.floor(h() * 2), ['A']); if (niv === 0) return ordres(h, 3 + Math.floor(h() * 2), ['D']).concat(['A']); if (niv === 1) return ordres(h, 4 + Math.floor(h() * 2), ['D', 'G']).concat(['A']);
    return ordres(h, Math.floor(h() * 3), ['D', 'G']).concat(['R' + (2 + Math.floor(h() * 2))], ordres(h, 2 + Math.floor(h() * 2), ['D', 'G']), ['F'], h() < 0.5 ? ['A'] : []);
  }
  function tapis(h, niv) { var w = niv ? 5 : 4, m = { w: w, h: 4, x: 0, y: 0, d: Math.floor(h() * (niv ? 4 : 2)), murs: [] }; m.x = Math.floor(h() * w); m.y = Math.floor(h() * 4); return m; }
  function boums(l) { return l.filter(function (e) { return e.boum; }).length; }
  function tourne(p) { return p.some(function (o) { return o === 'D' || o === 'G'; }); }
  // « où va-t-il s'arrêter ? » genre : droit (que des pas), libre, boum (un coussin sur son chemin : il obéit quand même)
  function devine(niv, genre, h) {
    for (var k = 0; k < 5000; k++) {
      var p = rangee(h, niv, genre === 'droit'), m = tapis(h, niv), l = jouer(m, p), f = l[l.length - 1], c; if (genre !== 'droit' && !tourne(p) || boums(l) || f.x === m.x && f.y === m.y) continue;
      if (genre !== 'boum') return { m: m, p: p }; c = un(h, l); if (c.x === m.x && c.y === m.y) continue; m.murs = [[c.x, c.y]]; var q = fin(m, p), b = boums(jouer(m, p)); if (b && b < 3 && (q.x !== m.x || q.y !== m.y) && jouer(m, p).every(function (e) { return !e.boum || dedans(m, e); })) return { m: m, p: p };
    } return null;
  }
  // le choc est bien contre le coussin, pas contre le bord du tapis
  function dedans(m, e) { var x = e.x + DIRS[e.d][0], y = e.y + DIRS[e.d][1]; return x >= 0 && y >= 0 && x < m.w && y < m.h; }
  function autres(b, niv) { return fois(b) ? ['R2', 'R3', 'R4'].filter(function (x) { return x !== b; }) : b === 'F' ? [] : (niv ? ['A', 'D', 'G'] : ['A', 'D']).filter(function (x) { return x !== b; }); }
  // toutes les façons de réparer une rangée en changeant une seule brique
  function reparations(m, p, niv) { var l = []; p.forEach(function (b, i) { autres(b, niv).forEach(function (o) { var q = p.slice(); q[i] = o; if (arrive(m, q)) l.push([i, o]); }); }); return l; }
  // « une brique se trompe » : une seule brique, une seule couleur la répare
  function bug(niv, h) {
    for (var k = 0; k < 20000; k++) { var s = devine(niv, 'libre', h), i, p, f, r; if (!s) return null; f = fin(s.m, s.p); s.m.but = [f.x, f.y]; i = Math.floor(h() * s.p.length); if (!autres(s.p[i], niv).length) continue; p = s.p.slice(); p[i] = un(h, autres(p[i], niv)); if (arrive(s.m, p) || boums(jouer(s.m, p))) continue; r = reparations(s.m, p, niv); if (r.length === 1) return { m: s.m, p: p, i: r[0][0], o: r[0][1] }; } return null;
  }

  /* ---------- le même chemin avec moins de briques : mini est prouvé par outils/preuves-robot.js, qui essaie toutes les rangées plus courtes ---------- */
  var COURTS = {
    escalier: { m: { w: 4, h: 4, x: 0, y: 3, d: 0, murs: [] }, p: 'ADAGADAGADAG', mini: 6, motif: 4, dit: 'Un escalier : la même marche, trois fois.' },
    carre: { m: { w: 3, h: 3, x: 0, y: 2, d: 0, murs: [] }, p: 'AADAADAADAA', mini: 5, motif: 3, presque: 1, dit: 'Deux pas, un quart de tour… et à la fin, il manque un quart de tour.' },
    marches: { m: { w: 4, h: 4, x: 0, y: 3, d: 0, murs: [] }, p: 'ADAGADAGADA', mini: 6, motif: 4, presque: 1, dit: 'Un escalier, mais la dernière marche n’est pas finie.' },
    creneau: { m: { w: 5, h: 2, x: 0, y: 1, d: 0, murs: [] }, p: 'ADADAGAGADADAGAG', mini: 10, motif: 8, dit: 'Un mur de château, avec ses créneaux.' }
  };
  Object.keys(COURTS).forEach(function (k) { COURTS[k].p = COURTS[k].p.split(''); });
  // deux moteurs, un par roue. g et d : la vitesse de chaque roue (1 en avant, 0 arrêtée, -1 en arrière)
  function moteurs(g, d) { return g === d ? g > 0 ? 'devant' : g ? 'derriere' : 'rien' : g === -d ? 'place' : g > d ? 'droite' : 'gauche'; }

  monde.LoisRobot = { DIRS: DIRS, fois: fois, valide: valide, deplier: deplier, jouer: jouer, fin: fin, cases: cases, arrive: arrive, tapisPour: tapisPour, devine: devine, bug: bug, autres: autres, reparations: reparations, COURTS: COURTS, moteurs: moteurs };
})(typeof window === 'undefined' ? global : window);
