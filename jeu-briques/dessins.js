/* Les dessins plats : une pièce ou un petit assemblage vu de trois quarts (Dessins.iso), vu de dessus (Dessins.dessus), Plot la petite brique, et les icônes. La 3D que l'on tourne est dans vue.js ; sans elle, iso montre les étapes. */
(function (monde) {
  'use strict';
  var K = monde.Briques, C = { rouge: '#d8352a', jaune: '#f6bd16', bleu: '#1f62c4', vert: '#2f9a48', orange: '#f07f1a', blanc: '#f2efe6', gris: '#8d97a3', marron: '#8a5230', noir: '#2f3440', ciel: '#58b4e8' };
  function teinte(c, k) { return '#' + [1, 3, 5].map(function (i) { var v = parseInt(c.substr(i, 2), 16); v = Math.round(k > 0 ? v + (255 - v) * k : v * (1 + k)); return ('0' + v.toString(16)).slice(-2); }).join(''); }
  function P(x, y, z) { return [(x - z) * 17.3, (x + z) * 10 - y * 8.4]; }
  function poly(l, c, b) { return '<path d="M' + l.map(function (q) { return q[0].toFixed(1) + ' ' + q[1].toFixed(1); }).join('L') + 'z" fill="' + c + '" stroke="' + (b || c) + '" stroke-width=".9" stroke-linejoin="round"/>'; }
  // les faces d'une pièce, chacune une liste de points [x, y, z] ; celles qui tournent le dos à l'œil ne se dessinent pas
  function faces(p) {
    var s = K.taille(p), a = p.x + 0.03, b = p.x + s[0] - 0.03, e = p.z + 0.03, f = p.z + s[1] - 0.03, y = p.y, h = K.haut(p), r = (p.r || 0) % 4;
    if (!K.T[p.t].pente) return [[[a, h, e], [b, h, e], [b, h, f], [a, h, f], 0.16], [[b, y, e], [b, y, f], [b, h, f], [b, h, e], -0.3], [[a, y, f], [a, h, f], [b, h, f], [b, y, f], -0.13]];
    // un toit : décrit avec la pente vers +x, puis tourné
    var m = p.x + 1, q = y + 0.6, cx = p.x + 1, cz = p.z + 1, F = [[[a, h, e], [m, h, e], [m, h, f], [a, h, f], 0.16], [[m, h, e], [b, q, e], [b, q, f], [m, h, f], 0.02], [[b, y, e], [b, y, f], [b, q, f], [b, q, e], -0.3], [[a, y, e], [a, h, e], [a, h, f], [a, y, f], -0.3], [[a, y, f], [a, h, f], [m, h, f], [b, q, f], [b, y, f], -0.13], [[a, y, e], [b, y, e], [b, q, e], [m, h, e], [a, h, e], -0.13]];
    return F.map(function (z) { return z.map(function (v) { if (!Array.isArray(v)) return v; var X = v[0] - cx, Z = v[2] - cz, i; for (i = 0; i < r; i++) { var t = X; X = -Z; Z = t; } return [cx + X, v[1], cz + Z]; }); }).filter(function (z) { var A = P.apply(null, z[0]), B = P.apply(null, z[1]), D = P.apply(null, z[2]); return (B[0] - A[0]) * (D[1] - A[1]) - (B[1] - A[1]) * (D[0] - A[0]) > 0 || false; });
  }
  function une(p) {
    var c = C[p.c] || C.rouge, g = faces(p).map(function (z) { return poly(z.slice(0, -1).map(function (v) { return P(v[0], v[1], v[2]); }), teinte(c, z[z.length - 1]), teinte(c, -0.42)); }).join(''), h = K.haut(p);
    return g + K.plots(p).sort(function (a, b) { return a[0] + a[1] - b[0] - b[1]; }).map(function (q) { var a = P(q[0] + 0.5, h, q[1] + 0.5), b = P(q[0] + 0.5, h + 0.55, q[1] + 0.5); return '<path d="M' + (a[0] - 7.2).toFixed(1) + ' ' + b[1].toFixed(1) + 'V' + a[1].toFixed(1) + 'a7.2 4.2 0 0 0 14.400 0V' + b[1].toFixed(1) + 'z" fill="' + teinte(c, -0.2) + '"/><ellipse cx="' + a[0].toFixed(1) + '" cy="' + b[1].toFixed(1) + '" rx="7.200" ry="4.200" fill="' + teinte(c, 0.26) + '"/>'; }).join('');
  }
  // de l'arrière vers l'avant : a se dessine avant b si a est derrière, à gauche ou dessous
  function ranger(l) {
    var reste = l.slice(), r = []; function avant(a, b) { var s = K.taille(a), t = K.taille(b); return a.x >= b.x + t[0] || a.z >= b.z + t[1] || a.y >= K.haut(b) ? false : a.x + s[0] <= b.x || a.z + s[1] <= b.z || K.haut(a) <= b.y; }
    while (reste.length) { var i = 0; for (var k = 0; k < reste.length; k++) if (!reste.some(function (q, j) { return j !== k && avant(q, reste[k]); })) { i = k; break; } r.push(reste.splice(i, 1)[0]); } return r;
  }
  function cadre(l) { var x = [], y = []; l.forEach(function (p) { var s = K.taille(p); [p.x, p.x + s[0]].forEach(function (a) { [p.z, p.z + s[1]].forEach(function (b) { [p.y, K.haut(p) + 0.6].forEach(function (h) { var q = P(a, h, b); x.push(q[0]); y.push(q[1]); }); }); }); }); var a = Math.min.apply(null, x) - 3, b = Math.min.apply(null, y) - 5; return [a, b, Math.max.apply(null, x) + 3 - a, Math.max.apply(null, y) + 3 - b]; }
  function iso(l, nom, boite) { var b = boite || cadre(l); return '<svg class="iso" viewBox="' + b.map(function (v) { return v.toFixed(1); }).join(' ') + '"' + (nom ? ' role="img" aria-label="' + nom + '"' : ' aria-hidden="true"') + '>' + ranger(l).map(une).join('') + '</svg>'; }
  // une pièce du sac ; toutes à la même échelle, pour les reconnaître à leur taille
  var ECHELLE = cadre([{ t: 'b24', x: 0, z: 0, y: 0, r: 0 }]);
  function piece(t, c, juste) { var p = { t: t, x: 0, z: 0, y: 0, r: K.T[t].pente ? 0 : 0, c: c || COUL[t] }, b = cadre([p]); if (juste) return iso([p]); return iso([p], '', [b[0] + b[2] / 2 - ECHELLE[2] / 2, b[1] + b[3] / 2 - ECHELLE[3] / 2, ECHELLE[2], ECHELLE[3]]); }
  var COUL = { b24: 'rouge', b22: 'jaune', b23: 'orange', b12: 'bleu', b14: 'vert', b11: 'ciel', s22: 'rouge', p24: 'vert', p22: 'jaune', p12: 'bleu', p14: 'orange' };
  // deux briques vues de dessus : celle du bas, puis celle du haut, un peu transparente
  function dessus(l) { var b = K.bornes(l), k = 12; return '<svg class="dessus" viewBox="' + [b[0] * k - 2, b[2] * k - 2, (b[3] - b[0]) * k + 4, (b[5] - b[2]) * k + 4].join(' ') + '" aria-hidden="true">' + l.map(function (p, i) { var s = K.taille(p); return '<rect x="' + (p.x * k + 0.5) + '" y="' + (p.z * k + 0.5) + '" width="' + (s[0] * k - 1) + '" height="' + (s[1] * k - 1) + '" rx="2" fill="' + C[p.c] + '" stroke="#1d2440" stroke-width="1.200"' + (i ? ' fill-opacity=".86"' : '') + '/>' + K.plots(p).map(function (q) { return '<circle cx="' + (q[0] + 0.5) * k + '" cy="' + (q[1] + 0.5) * k + '" r="3" fill="' + teinte(C[p.c], 0.3) + '"/>'; }).join(''); }).join('') + '</svg>'; }

  function plot(h) {      // Plot, la petite brique qui parle
    var bouche = { content: 'M25 41q7 6 14 0', joie: 'M24 39q8 11 16 0z', cherche: 'M28 42h9', oups: 'M27 44q5-5 10 0' }[h] || 'M25 41q7 6 14 0', y = h === 'cherche' ? -1.5 : 0;
    return '<svg viewBox="0 0 64 60"><path d="M12 15h13v8H12zM39 15h13v8H39z" fill="#d3342a"/><ellipse cx="18.500" cy="15" rx="6.500" ry="3" fill="#f4695c"/><ellipse cx="45.500" cy="15" rx="6.500" ry="3" fill="#f4695c"/><rect x="5" y="21" width="54" height="34" rx="6" fill="#e2453a"/><path d="M5 47h54v2a6 6 0 0 1-6 6H11a6 6 0 0 1-6-6z" fill="#b92a21"/><circle cx="23" cy="32" r="5" fill="#fff"/><circle cx="41" cy="32" r="5" fill="#fff"/><circle cx="24" cy="' + (32.5 + y) + '" r="2.600" fill="#1d2440"/><circle cx="42" cy="' + (32.5 + y) + '" r="2.600" fill="#1d2440"/><path d="' + bouche + '" fill="' + (h === 'joie' ? '#7a1410' : 'none') + '" stroke="#7a1410" stroke-width="2.400" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  }
  var I = {
    tourner: '<path d="M4 12a8 8 0 1 0 2.600-5.900M4 4v4.500h4.500"/>', dessus: '<path d="M2.500 12S6 6 12 6s9.500 6 9.500 6-3.500 6-9.500 6-9.500-6-9.500-6z"/><circle cx="12" cy="12" r="2.600"/>', avant: '<path d="M9 5l7 7-7 7"/>', arriere: '<path d="M15 5l-7 7 7 7"/>', annuler: '<path d="M8 5L4 9l4 4M4 9h10a5.500 5.500 0 0 1 0 11h-3"/>', haut: '<path d="M12 20V5M6 11l6-6 6 6"/>', bas: '<path d="M12 4v15M6 13l6 6 6-6"/>', gauche: '<path d="M20 12H5M11 6l-6 6 6 6"/>', droite: '<path d="M4 12h15M13 6l6 6-6 6"/>', oui: '<path d="M4.500 12.500l5 5L20 7"/>', moins: '<path d="M5 12h14"/>', plus: '<path d="M12 5v14M5 12h14"/>', main: '<path d="M8 13V5.500a1.500 1.500 0 0 1 3 0V11m0-1.500a1.500 1.500 0 0 1 3 0V11.500m0-1a1.500 1.500 0 0 1 3 0V12a1.500 1.500 0 0 1 3 0v3.500a6 6 0 0 1-6 6h-1.500a6 6 0 0 1-5-2.700L4.300 14a1.600 1.600 0 0 1 2.600-1.900L8 13.500"/>'
  };
  function icone(n) { return '<svg viewBox="0 0 24 24" class="ic" aria-hidden="true">' + I[n] + '</svg>'; }
  monde.Dessins = { C: C, COUL: COUL, teinte: teinte, iso: iso, piece: piece, dessus: dessus, plot: plot, icone: icone, I: I };
})(typeof window === 'undefined' ? global : window);
