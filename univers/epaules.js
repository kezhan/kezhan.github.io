/* « Debout sur les épaules des géants », dessiné pour de bon : la personne choisie a les pieds sur les épaules de celles de qui elle a appris,
 * qui ont elles-mêmes les pieds sur d'autres ; celles qui sont venues après sont montées sur les siennes.
 * Rien de nouveau n'est affirmé : chaque pied posé est un lien de SUITES (geants.js), avec sa source. Un visage se touche : on va chez cette personne.
 * Epaules.tour(id, T, V, aller) -> un <div> (ou null s'il n'y a personne ni dessous ni dessus). T : les étoiles ; V : leurs voisins ; aller(id) : ouvrir une fiche. */
(function () {
  'use strict';
  var NS = 'http://www.w3.org/2000/svg', L = 338, num = 0;
  function s(nom, a, parent) { var e = document.createElementNS(NS, nom); Object.keys(a || {}).forEach(function (k) { e.setAttribute(k, a[k]); }); if (parent) parent.appendChild(e); return e; }
  function r(x) { return Math.round(x * 10) / 10; }
  // une personne : sa tête sculptée dans un rond, un corps à sa couleur. (x : le milieu ; y : le haut de la tête ; d : la largeur de la tête)
  function epaulesDe(p) { return [[p.x - p.d * 0.58, p.y + p.d * 0.87, p], [p.x + p.d * 0.58, p.y + p.d * 0.87, p]]; }
  function sombre(c, k) { var n = parseInt(c.slice(1), 16); return 'rgb(' + [n >> 16, n >> 8 & 255, n & 255].map(function (v) { return Math.round(v * k); }).join(',') + ')'; }
  function tour(id, T, V, aller, teinte) {
    var avant = function (i) { return (V[i] || []).filter(function (v) { return v.fil.suite && v.fil.de !== i && T[v.vers] && T[v.vers].sorte === 'gens'; }).map(function (v) { return v.vers; }).sort(function (a, b) { return T[a].an - T[b].an; }); };
    var apres = (V[id] || []).filter(function (v) { return v.fil.suite && v.fil.de === id && T[v.vers] && T[v.vers].sorte === 'gens'; }).map(function (v) { return v.vers; }).sort(function (a, b) { return T[a].an - T[b].an; });
    var m1 = avant(id); if (!m1.length && !apres.length) return null;
    var r1 = m1.slice(0, 4), vus = {}, r2 = [], vient = {}, encore = 0; vus[id] = 1; r1.forEach(function (i) { vus[i] = 1; });
    var part = [0, 5, 3, 2, 1][r1.length];      // combien de ses géants on montre sous chacun, pour que le bas reste lisible
    r1.forEach(function (i, k) { var n = 0; avant(i).reverse().forEach(function (j) { if (vus[j]) return; if (n >= part) { encore++; return; } vus[j] = 1; n++; r2.push(j); vient[j] = k; }); });
    var haut = apres.slice(0, 2), dA = 40, dC = 78, d1 = r1.length ? Math.min(52, (L - 8) / r1.length / 1.42) : 0, d2 = r2.length ? Math.min(40, (L - 8) / r2.length / 1.42) : 0, CORPS = 1.38, PIED = 0.35;
    // du sol vers le haut : chaque rang a les pieds à la hauteur des épaules du rang d'en dessous
    var hC = haut.length ? 6 : 4, h2 = r2.length ? (CORPS + PIED) * d2 : 0, h1 = r1.length ? (r2.length ? CORPS * d1 + 3 : (CORPS + PIED) * d1) : 0, hCh = r1.length ? CORPS * dC + 3 : (CORPS + PIED) * dC, H = hC + hCh + h1 + h2 + 8, sol = H - 6;
    var y2 = sol - h2, y1 = y2 - h1, yC = y1 - hCh;
    var rang = function (l, d, y) { var pas = Math.min(d * 1.5, (L - 8) / Math.max(1, l.length)); return l.map(function (i, k) { return { id: i, d: d, x: L / 2 + (k - (l.length - 1) / 2) * pas, y: y }; }); };
    var P = { id: id, d: dC, x: L / 2, y: yC }, P1 = rang(r1, d1, y1), P2 = rang(r2, d2, y2).map(function (q) { var l = r2.filter(function (j) { return vient[j] === vient[q.id]; }); q.x = P1[vient[q.id]].x + (l.indexOf(q.id) - (l.length - 1) / 2) * d2 * 1.42; return q; }).sort(function (a, b) { return a.x - b.x; }), PA = haut.map(function (i, k) { return { id: i, d: dA, x: L / 2 + (haut.length > 1 && !k ? -1 : 1) * dC * 0.74, y: yC + dC * 0.87 - (CORPS + PIED) * dA, cote: haut.length > 1 && !k ? 0 : 1 }; });
    var pas2 = d2 * 1.4, bord = d2 * 0.7 + 2; P2.forEach(function (q, k) { q.x = Math.max(q.x, k ? P2[k - 1].x + pas2 : bord); }); for (var k2 = P2.length - 1; k2 >= 0; k2--) P2[k2].x = Math.min(P2[k2].x, k2 < P2.length - 1 ? P2[k2 + 1].x - pas2 : L - bord);
    var z = document.createElement('div'); z.className = 'epaules';
    var g = s('svg', { viewBox: '0 0 ' + L + ' ' + r(H), role: 'group', 'aria-label': 'Debout sur les épaules des géants' }, z), defs = s('defs', null, g);
    s('rect', { x: 8, y: r(sol), width: L - 16, height: 4, rx: 2, fill: '#ffffff', opacity: 0.18 }, g);
    function jambe(x0, y0, x1, y1, e) {
      var d = 'M' + r(x0) + ' ' + r(y0) + 'C' + r(x0 + (x1 - x0) * 0.75) + ' ' + r(y0 + (y1 - y0) * 0.25) + ' ' + r(x1) + ' ' + r(y0 + (y1 - y0) * 0.45) + ' ' + r(x1) + ' ' + r(y1 - e * 0.45);
      s('path', { d: d, fill: 'none', stroke: '#141940', 'stroke-width': r(e + 3), 'stroke-linecap': 'round' }, g); s('path', { d: d, fill: 'none', stroke: '#dfe5ff', 'stroke-width': r(e), 'stroke-linecap': 'round' }, g);
      s('ellipse', { cx: r(x1 + (x1 >= x0 ? 1 : -1) * e * 0.2), cy: r(y1), rx: r(e * 0.95), ry: r(e * 0.5), fill: '#ffd45c', stroke: '#141940', 'stroke-width': 1.5 }, g);
    }
    // les jambes de p : un pied sur une épaule à gauche, un pied sur une épaule à droite parmi celles de « sous » ; personne dessous : debout, les pieds à « bas »
    function jambes(p, sous, bas) {
      var e = Math.max(4.5, p.d * 0.15), xg = p.x - p.d * 0.17, xd = p.x + p.d * 0.17, y0 = p.y + p.d * CORPS - 3, pts = [];
      (sous || []).forEach(function (q) { pts = pts.concat(epaulesDe(q)); });
      if (!pts.length) { jambe(xg, y0, xg, bas - e * 0.5, e); jambe(xd, y0, xd, bas - e * 0.5, e); return; }
      if (p.cote !== undefined) { var f = pts[p.cote], xf = f[0] - (p.cote ? 1 : -1) * e * 0.9; jambe(xg, y0, xf - e * 0.8, f[1], e); jambe(xd, y0, xf + e * 0.8, f[1], e); return; }
      var pres = function (x, sauf) { return pts.filter(function (q) { return q !== sauf; }).sort(function (a, b) { return Math.abs(a[0] - x) - Math.abs(b[0] - x); })[0]; };
      var ga = pres(p.x - p.d * 0.3), dr = pres(p.x + p.d * 0.3, ga); if (dr[0] < ga[0]) { var w = ga; ga = dr; dr = w; }
      jambe(xg, y0, ga[0], ga[1], e); jambe(xd, y0, dr[0], dr[1], e);
    }
    function corps(p, gros) {
      var e = T[p.id], k = 'ep' + (++num), c = teinte ? teinte(e) : '#ffd45c', d = p.d, x = p.x, y = p.y, b = s('g', { role: 'button', tabindex: 0, 'aria-label': e.nom, 'class': 'qui' }, g);
      s('path', { d: 'M' + r(x - d * 0.66) + ' ' + r(y + d * 0.98) + 'Q' + r(x - d * 0.66) + ' ' + r(y + d * 0.8) + ' ' + r(x - d * 0.3) + ' ' + r(y + d * 0.78) + 'H' + r(x + d * 0.3) + 'Q' + r(x + d * 0.66) + ' ' + r(y + d * 0.8) + ' ' + r(x + d * 0.66) + ' ' + r(y + d * 0.98) + 'Q' + r(x + d * 0.62) + ' ' + r(y + d * 1.22) + ' ' + r(x + d * 0.38) + ' ' + r(y + d * CORPS) + 'H' + r(x - d * 0.38) + 'Q' + r(x - d * 0.62) + ' ' + r(y + d * 1.22) + ' ' + r(x - d * 0.66) + ' ' + r(y + d * 0.98) + 'Z', fill: sombre(c, 0.78), stroke: '#141940', 'stroke-width': 1.5, 'stroke-linejoin': 'round' }, b);
      s('circle', { cx: r(x), cy: r(y + d / 2), r: r(d / 2), fill: '#2a3270' }, b); s('circle', { cx: r(x), cy: r(y + d / 2), r: r(d / 2) }, s('clipPath', { id: k }, defs));
      if (e.image) { var im = s('image', { x: r(x - d * 0.62), y: r(y - d * 0.08), width: r(d * 1.24), height: r(d * 1.24), preserveAspectRatio: 'xMidYMid slice', 'clip-path': 'url(#' + k + ')' }, b); im.setAttribute('href', e.image); }
      s('circle', { cx: r(x), cy: r(y + d / 2), r: r(d / 2), fill: 'none', stroke: gros ? '#ffffff' : c, 'stroke-width': gros ? 4 : 2.5 }, b);
      var t = s('title', null, b); t.textContent = e.nom;
      if (p.id !== id) { b.addEventListener('click', function () { aller(p.id); }); b.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); aller(p.id); } }); } else { b.removeAttribute('role'); b.removeAttribute('tabindex'); b.setAttribute('class', 'moi'); }
    }
    // qui n'a personne de dessiné sous lui, alors qu'un rang existe plus bas, tient sur un socle : ses géants ne sont pas dans ce ciel
    function socle(p, haut, bas) { var l = p.d * 0.9; s('rect', { x: r(p.x - l / 2), y: r(haut), width: r(l), height: r(bas - haut), rx: 5, fill: '#39428f' }, g); s('rect', { x: r(p.x - l / 2 - 4), y: r(haut), width: r(l + 8), height: 7, rx: 3.5, fill: '#5561c0' }, g); if (bas - haut > 26) { var q = s('text', { x: r(p.x), y: r((haut + bas) / 2 + 9), 'text-anchor': 'middle', fill: '#aab4ff', 'font-size': 17, 'font-weight': 800 }, g); q.textContent = '?'; } }
    var sous1 = {}; P1.forEach(function (p) { sous1[p.id] = P2.filter(function (q) { return avant(p.id).indexOf(q.id) >= 0; }); });
    P2.forEach(function (p) { jambes(p, null, sol); corps(p); });
    P1.forEach(function (p) { if (P2.length && !sous1[p.id].length) { var hs = p.y + (CORPS + PIED) * p.d; socle(p, hs, sol); jambes(p, null, hs); } else jambes(p, sous1[p.id], sol); });
    P1.forEach(function (p) { corps(p); });
    jambes(P, P1, sol); corps(P, true); PA.forEach(function (p) { jambes(p, [P], sol); corps(p); });
    if (apres.length > haut.length) { var tx = s('text', { x: L - 8, y: r(yC + 16), 'text-anchor': 'end', fill: '#dfe5ff', 'font-size': 15, 'font-weight': 700 }, g); tx.textContent = '+ ' + (apres.length - haut.length); }
    var dit = []; if (m1.length) dit.push(m1.length > 1 ? 'Sous ses pieds : ' + m1.length + ' personnes venues avant.' : 'Sous ses pieds : une personne venue avant.');
    if (r2.length) dit.push(m1.length > 1 ? 'Elles aussi sont montées sur d’autres.' : 'Elle aussi est montée sur d’autres.');
    if (apres.length) dit.push(apres.length > 1 ? 'Sur ses épaules : ' + apres.length + ' personnes venues après.' : 'Sur ses épaules : une personne venue après.');
    dit.push('Touche un visage.'); var p = document.createElement('p'); p.textContent = dit.join(' '); z.appendChild(p); z.dit = dit.join(' ');
    return z;
  }
  window.Epaules = { tour: tour };
})();
