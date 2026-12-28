/* Les dessins de « La balance mystère » : Gramme l'éléphanteau, la balance de laiton, les boîtes, les billes, les ballons, les poids, les rectangles, la machine. Rien que du SVG. */
(function (racine) {
  'use strict';
  var D = { E: '#3b2a4a' }, S = ' stroke="' + D.E + '" stroke-width="2.4" stroke-linejoin="round" stroke-linecap="round"', S2 = ' stroke="' + D.E + '" stroke-width="1.6" stroke-linejoin="round"';
  function r(x, y, w, h, rx, f, o) { return '<rect x="' + x.toFixed(1) + '" y="' + y.toFixed(1) + '" width="' + w.toFixed(1) + '" height="' + h.toFixed(1) + '" rx="' + rx + '" fill="' + f + '"' + (o || '') + '/>'; }
  function c(x, y, q, f, o) { return '<circle cx="' + x.toFixed(1) + '" cy="' + y.toFixed(1) + '" r="' + q + '" fill="' + f + '"' + (o || '') + '/>'; }
  function p(d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }
  function t(x, y, s, q, f, o) { return '<text x="' + x.toFixed(1) + '" y="' + y.toFixed(1) + '" font-size="' + q + '" fill="' + (f || D.E) + '" text-anchor="middle"' + (o || '') + '>' + s + '</text>'; }
  D.r = r; D.c = c; D.p = p; D.t = t; D.S = S; D.S2 = S2;
  function deg(id, a, b, x) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (x ? 1 : 0) + '" y2="' + (x ? 0 : 1) + '">' + [].concat(a).concat(b).map(function (q, i, l) { return '<stop offset="' + i / (l.length - 1) + '" stop-color="' + q + '"/>'; }).join('') + '</linearGradient>'; }
  function boule(id, a, b, d) { return '<radialGradient id="' + id + '" cx=".36" cy=".3" r=".8"><stop offset="0" stop-color="' + a + '"/><stop offset=".45" stop-color="' + b + '"/><stop offset="1" stop-color="' + d + '"/></radialGradient>'; }
  D.defs = function () {
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + deg('lait', ['#fff0b8', '#f4c04a'], '#c98a1c') + deg('laitH', ['#c98a1c', '#ffe9a0'], '#c98a1c', 1) + deg('bois', '#d99a5b', '#a9683a') + deg('mur', '#fff3da', '#ffd9b5') + deg('ciel', '#bfe8ff', '#eefaff') + deg('peau', '#b9c6e6', '#8a99c6') + deg('oreille', '#ffc9d6', '#f39ab4') +
      deg('bx', '#ffb35c', '#f07f2e') + deg('bxh', '#ffd49a', '#ffb35c') + deg('by', '#7cc4ff', '#3f8fe0') + deg('byh', '#c3e5ff', '#7cc4ff') + deg('fer', ['#8b95ad', '#cfd6e6'], '#6b7590', 1) + boule('bille', '#fff', '#ff6f91', '#b81f52') + boule('billef', '#fff', '#58c9a0', '#17805a') + boule('ballon', '#fff', '#a884f5', '#6b41c4') + deg('barre', '#8ee0b8', '#2aa876') + deg('carre', '#ffdf7a', '#f2a900') + deg('grand', '#c0a4ff', '#8a63e6') + deg('mach', '#8fc4ff', '#3f7fd0') + deg('trou', '#4b3560', '#2b1b3c') + '</defs></svg>';
  };

  /* ---------- Gramme l'éléphanteau ---------- */
  D.gramme = function (h) {
    var haut = h === 'bravo', d = h === 'doute', T = haut ? 'M56 73c-2 14-21 18-31 8-7-8-6-19-1-27' : 'M57 74c1 14-1 24-9 28-6 3-12-1-11-6', w = '<path d="' + T + '" fill="none" stroke-linecap="round" ';
    return '<svg viewBox="0 0 120 120" aria-hidden="true"><ellipse cx="62" cy="113" rx="34" ry="5" fill="rgba(59,42,74,.16)"/>' + p('M38 84c0-16 48-16 48 0l3 24c0 4-14 4-14 0v-6H49v6c0 4-14 4-14 0z', 'url(#peau)', S) + p('M70 88c-6 8-14 8-20 0', 'none', ' stroke="#dfe7fb" stroke-width="5" stroke-linecap="round"') +
      '<g class="oreilles">' + p('M40 34C22 16 4 30 8 52c3 18 20 24 32 14z', 'url(#peau)', S) + p('M36 40C24 28 13 36 15 51c2 12 13 15 21 9z', 'url(#oreille)') + p('M80 34c18-18 36-4 32 18-3 18-20 24-32 14z', 'url(#peau)', S) + p('M84 40c12-12 23-4 21 11-2 12-13 15-21 9z', 'url(#oreille)') + '</g>' +
      p('M60 20c18 0 28 13 28 30S76 80 60 80 32 67 32 50s10-30 28-30z', 'url(#peau)', S) + w + 'stroke="' + D.E + '" stroke-width="17"/>' + w + 'stroke="#a3b1d8" stroke-width="12.5"/>' +
      p('M52 21c2-8 6-9 8-3 2-7 7-6 7 2', 'none', S) + (haut ? p('M43 49q5-7 10 0M69 49q5-7 10 0', 'none', S) : c(48, 48, 5.4, D.E) + c(74, 48, 5.4, D.E) + c(50, 46, 1.9, '#fff') + c(76, 46, 1.9, '#fff')) + (d ? p('M42 38l10 3M80 36l-10 3', 'none', S) : '') +
      '<ellipse cx="39" cy="60" rx="5.500" ry="3.600" fill="#f39ab4" opacity=".75"/><ellipse cx="81" cy="60" rx="5.500" ry="3.600" fill="#f39ab4" opacity=".75"/>' + p(haut ? 'M66 64q8 10 13 0z' : d ? 'M68 67q5-3 9 0' : 'M67 65q6 6 11 0', haut ? '#c2385f' : 'none', S) + '</svg>';
  };

  /* ---------- ce qu'on pèse : chaque objet a son milieu en bas en (0, 0) ---------- */
  D.boite = function (l, q, ouverte, dedans, nombre) {      // q : le côté
    var a = l === 'y' ? 'by' : 'bx', n = l === 'y' ? 'y' : l === 'x' ? 'x' : '?', s = '';
    if (ouverte) return r(-q / 2, -q * 0.82, q, q * 0.82, 4, 'url(#trou)', S) + (dedans || '') + p('M' + -q / 2 + ' ' + -q * 0.82 + 'l' + -q * 0.16 + ' ' + -q * 0.24 + 'M' + q / 2 + ' ' + -q * 0.82 + 'l' + q * 0.16 + ' ' + -q * 0.24, 'none', ' stroke="' + (l === 'y' ? '#3f8fe0' : '#f07f2e') + '" stroke-width="5" stroke-linecap="round"') + r(-q / 2, -q * 0.34, q, q * 0.34, 4, 'url(#' + a + ')', S) + t(0, -q * 0.07, nombre, q * 0.32, '#fff', ' stroke="' + D.E + '" stroke-width="3.500" paint-order="stroke" stroke-linejoin="round"');
    s = r(-q / 2, -q * 0.8, q, q * 0.8, 4, 'url(#' + a + ')', S2) + r(-q / 2 - 1.5, -q * 0.95, q + 3, q * 0.27, 4, 'url(#' + a + 'h)', S2) + t(0, -q * 0.16, n, q * 0.56, '#fff', ' stroke="' + D.E + '" stroke-width="3" paint-order="stroke" stroke-linejoin="round"'); return s;
  };
  D.bille = function (x, y, q, fixe) { return c(x, y, q, 'url(#bille' + (fixe ? 'f' : '') + ')', ' stroke="' + D.E + '" stroke-width="1.3"'); };
  D.dix = function (x, y, w, h, fixe, n) { return p('M' + (x - w / 2 + 3) + ' ' + (y - h + 5) + 'h' + (w - 6) + 'l3 ' + (h - 5) + 'h' + -w + 'z', fixe ? 'url(#barre)' : 'url(#fer)', S2) + r(x - 5, y - h, 10, 6, 3, fixe ? '#17805a' : '#6b7590', S2) + t(x, y - h * 0.18, n || 10, h * 0.56, fixe ? '#0c3b29' : D.E); };
  // un tas : { svg, l } ; posé sur la ligne y = 0, centré en x = 0
  D.tas = function (sorte, n, fixe) {
    var s = '', i, k = 0, l, h; if (sorte === 'x' || sorte === 'y') { l = n < 3 ? n : Math.ceil(n / 2); for (i = 0; i < n; i++) { h = Math.floor(i / l); s += '<g transform="translate(' + ((i % l - (Math.min(l, n - h * l) - 1) / 2) * 38).toFixed(1) + ' ' + -h * 37 + ')">' + D.boite(sorte === 'x' ? fixe === 'boite' ? '?' : 'x' : 'y', 33) + '</g>'; } return { svg: s, l: l * 38 }; }
    if (sorte === 'dix') { l = n < 4 ? 1 : n < 7 ? 2 : 3; for (i = 0; i < n; i++) { h = Math.floor(i / l); s += D.dix((i % l - (Math.min(l, n - h * l) - 1) / 2) * 35, -h * 27, 32, 27, fixe); } return { svg: s, l: l * 35 }; }
    if (sorte === 'ballon') {
      var gros = Math.floor((n - 1) / 10), pt = n - gros * 10, q = pt + gros; l = Math.min(4, q); for (i = 0; i < q; i++) { h = Math.floor(i / l); var x = (i % l - (Math.min(l, q - h * l) - 1) / 2) * 19 + (h % 2 ? 4 : 0), y = -52 - h * 23, g = i < gros; s = '<g class="flotte" style="animation-delay:' + -i * 0.4 + 's">' + p('M' + x + ' ' + (y + 11) + 'Q' + (x * 0.8) + ' ' + (y / 2) + ' 0 -3', 'none', ' stroke="' + D.E + '" stroke-width="1"') + '<ellipse cx="' + x + '" cy="' + y + '" rx="' + (g ? 11 : 9) + '" ry="' + (g ? 13 : 11) + '" fill="url(#ballon)" stroke="' + D.E + '" stroke-width="1.300"/>' + (g ? t(x, y + 4, '10', 11, '#fff') : '') + '</g>' + s; }
      return { svg: s + r(-7, -5, 14, 5, 2, '#a9683a', S2), l: Math.max(40, l * 21) };
    }
    for (l = 1; l * (l + 1) / 2 < n; l++); if (l > 4) l = 4; i = 0; for (h = l; i < n; h = Math.max(1, h - 1), k++) for (var j = 0; j < h && i < n; j++, i++) s += D.bille((j - (Math.min(h, n - i + j) - 1) / 2) * 16.6, -8.3 - k * 14.4, 8, fixe); return { svg: s, l: l * 17 };
  };
  /* un plateau chargé, large de 164 : { svg, zones: [{ sorte, x, l }] }. Chaque sorte a sa zone, large d'au moins mini, pour le doigt. */
  D.charger = function (sortes, mini) {
    var L = 164, l = sortes.filter(function (q) { return q.n > 0 || q.svg; }).map(function (q) { var a = q.svg ? q : D.tas(q.sorte, q.n, q.fixe); return { sorte: q.sorte, svg: a.svg, l: a.l, n: q.n }; }), a = 0, b = 1.25, i, k, tot;
    function large(k) { return l.map(function (q) { return Math.max(Math.min(mini, L / l.length), q.l * k + 4); }); } function somme(k) { return large(k).reduce(function (x, y) { return x + y; }, 0); }
    if (somme(b) > L) { for (i = 0; i < 18; i++) { k = (a + b) / 2; if (somme(k) > L) b = k; else a = k; } b = a; } var w = large(b), x; tot = w.reduce(function (u, v) { return u + v; }, 0); x = -tot / 2;
    return l.map(function (q, i) { var z = { sorte: q.sorte, n: q.n, x: x + w[i] / 2, l: w[i], svg: '<g transform="translate(' + (x + w[i] / 2).toFixed(1) + ' 0) scale(' + Math.min(b, (w[i] - 2) / q.l, 1.25).toFixed(3) + ')">' + q.svg + '</g>' }; x += w[i]; return z; });
  };

  /* ---------- la balance ---------- */
  D.fond = function (h, sol) {
    return '<rect x="-600" y="-300" width="1560" height="' + (h + 600) + '" fill="url(#mur)"/>' + '<g opacity=".55">' + [-160, 20, 340, 520].map(function (x) { return p('M' + (x - 34) + ' ' + (sol - 62) + 'v-54a34 34 0 0 1 68 0v54z', 'url(#ciel)', ' stroke="#e9b987" stroke-width="6"') + p('M' + (x - 31) + ' ' + (sol - 65) + 'v-18q16-20 31-6t31-4v28z', '#a5d98b'); }).join('') + '</g>' + '<rect x="-600" y="' + sol + '" width="1560" height="600" fill="url(#bois)"/><rect x="-600" y="' + sol + '" width="1560" height="5" fill="#eebc83"/>';
  };
  // pied et fléau ; ce qui bouge porte une classe : .fleau, .plat-G, .plat-D
  D.balance = function (o) {      // o : { y (pivot), corde, sol, G, D (contenus), nom }
    var y = o.y, L = 92, plat = function (c) { return '<g class="plat plat-' + c + '">' + p('M0 ' + -o.corde + 'L-78 0M0 ' + -o.corde + 'L78 0', 'none', ' stroke="#a8751f" stroke-width="2"') + '<g class="charge-' + c + '">' + o[c] + '</g>' + p('M-84 0h168q-10 13-40 13h-88q-30 0-40-13z', 'url(#lait)', S) + p('M-70 4h100', 'none', ' stroke="#fff6cf" stroke-width="2.400" stroke-linecap="round"') + '</g>'; };
    return '<ellipse cx="180" cy="' + (o.sol + 5) + '" rx="62" ry="7" fill="rgba(59,42,74,.22)"/>' + p('M174 ' + y + 'h12l5 ' + (o.sol - y - 12) + 'h-22z', 'url(#laitH)', S) + p('M132 ' + (o.sol + 4) + 'q4-16 30-17h36q26 1 30 17z', 'url(#lait)', S) + (o.nom ? c(180, o.sol - 30, 12, o.nom === 'A' ? '#e0527e' : '#2aa876', S) + t(180, o.sol - 24.500, o.nom, 16, '#fff') : '') +
      '<g class="cadran">' + p('M160 ' + (y + 30) + 'a34 34 0 0 0 40 0', 'none', ' stroke="#a8751f" stroke-width="3"') + p('M180 ' + (y + 32) + 'v8', 'none', ' stroke="#2c9a55" stroke-width="3.500" stroke-linecap="round"') + '</g>' +
      plat('G') + plat('D') + '<g class="fleau" data-y="' + y + '">' + p('M178 ' + y + 'l2 33 2-33z', '#e0527e', S2) + p('M' + (180 - L) + ' ' + (y - 3) + 'Q134 ' + (y - 13) + ' 180 ' + (y - 9) + 'T' + (180 + L) + ' ' + (y - 3) + 'v6Q226 ' + (y + 4) + ' 180 ' + (y + 8) + 'T' + (180 - L) + ' ' + (y + 3) + 'z', 'url(#lait)', S) + c(180 - L, y, 4.5, '#fff0b8', S2) + c(180 + L, y, 4.5, '#fff0b8', S2) + '</g>' + c(180, y, 9, 'url(#ballon)', S);
  };
  D.incliner = function (g, a, y, corde) {      // a en degrés ; les plateaux restent à plat, au bout du fléau
    var q = a * Math.PI / 180, L = 92, f = g.querySelector('.fleau'); f.setAttribute('transform', 'rotate(' + a.toFixed(2) + ' 180 ' + y + ')');
    g.querySelector('.plat-G').setAttribute('transform', 'translate(' + (180 - L * Math.cos(q)).toFixed(2) + ' ' + (y - L * Math.sin(q) + corde).toFixed(2) + ')'); g.querySelector('.plat-D').setAttribute('transform', 'translate(' + (180 + L * Math.cos(q)).toFixed(2) + ' ' + (y + L * Math.sin(q) + corde).toFixed(2) + ')');
  };

  /* ---------- la machine ---------- */
  D.roue = function (x, y, q, f, cl) { for (var s = '', i = 0; i < 8; i++) s += '<rect x="' + (x - q * 0.2) + '" y="' + (y - q * 1.25) + '" width="' + q * 0.4 + '" height="' + q * 0.5 + '" rx="2" transform="rotate(' + i * 45 + ' ' + x + ' ' + y + ')" fill="' + f + '"' + S2 + '/>'; return '<g class="' + (cl || 'roue') + '" style="transform-origin:' + x + 'px ' + y + 'px">' + s + c(x, y, q, f, S2) + c(x, y, q * 0.36, '#fff3da', S2) + '</g>'; };
  D.jeton = function (x, y, v, cl, f) { return '<g class="' + (cl || '') + '" transform="translate(' + x + ' ' + y + ')">' + c(0, 0, 21, f || '#ffdf7a', S) + t(0, 7.5, String(v).replace('-', '−'), String(v).length > 2 ? 17 : 21) + '</g>'; };

  /* ---------- les images des ateliers et des missions ---------- */
  D.icone = function (id) {
    var a = id.split('-')[0], n = +id.split('-')[1] || 0, B = function (g, d, i) { return p('M40 74h16l-3-40h-10z', 'url(#laitH)', S2) + '<g transform="rotate(' + (i || 0) + ' 48 34)">' + p('M12 32q36-8 72 0v5q-36-4-72 0z', 'url(#lait)', S2) + '</g>' + c(48, 34, 5, 'url(#ballon)', S2) + '<g transform="translate(0 ' + (i ? i * -0.55 : 0) + ')">' + p('M15 36L4 62M15 36L30 62', 'none', S2) + g + p('M1 62h32q-4 7-16 7T1 62z', 'url(#lait)', S2) + '</g><g transform="translate(0 ' + (i ? i * 0.55 : 0) + ')">' + p('M81 36L66 62M81 36L93 62', 'none', S2) + d + p('M63 62h32q-4 7-16 7t-16-7z', 'url(#lait)', S2) + '</g>'; },
      b = function (x, y, q, l) { return '<g transform="translate(' + x + ' ' + y + ')">' + D.boite(l, q) + '</g>'; }, o = function (x, y, f) { return D.bille(x, y, 5, f); }, s = '', i, j;
    if (a === 'trou') s = B(r(8, 42, 18, 19, 4, '#fff', ' stroke="#8a63e6" stroke-width="2.500" stroke-dasharray="4 3"') + t(17, 57, '?', 15, '#6b41c4'), o(73, 57, 1) + o(84, 57, 1) + (n > 1 ? o(78, 48, 1) : '') + (n > 2 ? D.dix(79, 50, 14, 12, 1, ' ') : ''), 0);
    if (a === 'boite') s = B(n === 3 || n === 4 ? b(10, 62, 15, '?') + b(25, 62, 15, '?') + (n === 4 ? o(17, 41) : '') : b(17, 62, 21, '?') + (n === 1 ? o(30, 57) : ''), n === 2 ? D.dix(72, 62, 15, 14, 0, '10') + D.dix(87, 62, 15, 14, 0, '10') : o(73, 57) + o(84, 57) + o(78, 48), 0);
    if (a === 'x') s = B(b(n === 1 ? 17 : 11, 62, n === 1 ? 22 : 17, 'x') + (n === 2 ? b(26, 62, 14, 'x') : '') + (n > 2 ? '<ellipse cx="24" cy="32" rx="6" ry="7.500" fill="url(#ballon)"' + S2 + '/>' + p('M24 40V60', 'none', S2) : ''), n === 2 ? b(79, 62, 20, 'x') : n === 4 ? '<ellipse cx="74" cy="30" rx="6" ry="7.500" fill="url(#ballon)"' + S2 + '/><ellipse cx="86" cy="34" rx="6" ry="7.500" fill="url(#ballon)"' + S2 + '/>' + p('M74 38l5 23M86 42l-6 19', 'none', S2) : o(73, 57) + o(84, 57) + o(78, 48), 0);
    if (a === 'deux') s = '<g transform="translate(1 -4) scale(.62)">' + B(b(17, 62, 24, 'x'), b(79, 62, 24, 'y'), 0) + '</g><g transform="translate(35 34) scale(.62)">' + B(b(9, 62, 17, 'x') + b(26, 62, 17, 'y'), D.dix(79, 62, 24, 20, 0, n > 1 ? n * 5 : 9), 0) + '</g>';
    if (a === 'rect') { if (n === 1) { for (i = 0; i < 4; i++) for (j = 0; j < 7; j++) s += r(9 + j * 11 + (j > 4 ? 6 : 0), 22 + i * 11, 10, 10, 2, j > 4 ? 'url(#carre)' : 'url(#barre)', S2); s += p('M66 10v62', 'none', ' stroke="#e0527e" stroke-width="3" stroke-dasharray="6 4"'); } else if (n < 4) for (i = 0; i < 3; i++) s += r(10, 21 + i * 16, 42, 14, 3, 'url(#barre)', S2) + r(54, 21 + i * 16, 14, 14, 3, 'url(#carre)', S2) + (n === 2 ? r(70, 21 + i * 16, 14, 14, 3, i ? '#fff' : 'url(#carre)', S2 + (i ? ' stroke-dasharray="3 3"' : '')) : ''); else s = r(12, 10, 40, 40, 4, 'url(#grand)', S2) + t(32, 37, 'x²', 20, '#fff') + r(55, 10, 12, 40, 3, 'url(#barre)', S2) + r(69, 10, 12, 40, 3, 'url(#barre)', S2) + r(12, 53, 40, 12, 3, 'url(#barre)', S2) + r(55, 53, 12, 12, 2, n === 5 ? '#fff' : 'url(#carre)', S2) + r(69, 53, 12, 12, 2, n === 5 ? '#fff' : 'url(#carre)', S2); }
    if (a === 'mach') s = n === 4 ? r(8, 8, 80, 62, 8, '#fff', S2) + p('M20 14v48h60', 'none', S2) + p('M20 54L76 18', 'none', ' stroke="#3f8fe0" stroke-width="4"') + o(34, 45) + o(48, 36) + o(62, 27) : p('M12 8h28l-7 14v8H19v-8z', 'url(#lait)', S2) + r(8, 28, 80, 38, 9, 'url(#mach)', S2) + D.roue(28, 47, 10, '#ffdf7a') + (n === 1 ? t(62, 56, '?', 26, '#fff') : D.roue(62, 47, 10, '#ff8a5c')) + (n === 3 ? p('M80 16H54m9-8l-9 8 9 8', 'none', ' stroke="#e0527e" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"') : '');
    return '<svg class="icone" viewBox="0 0 96 78" aria-hidden="true">' + s + '</svg>';
  };
  if (typeof module === 'object' && module.exports) module.exports = D; else racine.Dessins = D;
})(typeof window === 'object' ? window : this);
