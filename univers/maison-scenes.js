/* LES PIÈCES DES MAISONS : ce qu'on fait dans chaque pièce, dessiné ici (rien ne vient d'ailleurs). Une scène a 160 de large et 120 de haut, le sol est à 104.
 * Ce qui dépasse à gauche, à droite ou en haut (x < 0, x > 160, y < 0) ne se voit que dans une pièce plus large ou plus haute : rien d'important là.
 * SCENES_MAISON.de('maths.compter') : un <svg> ; SCENES_MAISON.a(id) : cette pièce a-t-elle sa scène ? */
window.SCENES_MAISON = (function () {
  'use strict';
  var N = '#1d2342';
  function p(d, f, w, s) { return '<path d="' + d + '" fill="' + (f || 'none') + '" stroke="' + (s || N) + '" stroke-width="' + (w == null ? 2 : w) + '" stroke-linejoin="round" stroke-linecap="round"/>'; }
  function a(d, f, o) { return '<path d="' + d + '" fill="' + f + '"' + (o ? ' opacity="' + o + '"' : '') + '/>'; }      // un aplat, sans trait
  function t(d, s, w, o) { return '<path d="' + d + '" fill="none" stroke="' + s + '" stroke-width="' + (w || 2) + '" stroke-linecap="round" stroke-linejoin="round"' + (o ? ' opacity="' + o + '"' : '') + '/>'; }
  function c(x, y, r, f, w) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (w === 0 ? '' : ' stroke="' + N + '" stroke-width="' + (w || 2) + '"') + '/>'; }
  function r(x, y, l, h, f, k, w) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="' + (k || 0) + '" fill="' + f + '"' + (w === 0 ? '' : ' stroke="' + N + '" stroke-width="' + (w || 2) + '"') + '/>'; }
  function g(x, y, z, s, tour) { return '<g transform="translate(' + x + ' ' + y + ') rotate(' + (tour || 0) + ') scale(' + z + ')">' + s + '</g>'; }
  function mot(x, y, s, k, f) { return '<text x="' + x + '" y="' + y + '" font-family="Baloo 2, sans-serif" font-weight="700" font-size="' + k + '" fill="' + f + '" text-anchor="middle">' + s + '</text>'; }
  function fois(n, f) { var s = '', i; for (i = 0; i < n; i++) s += f(i); return s; }

  /* ---------- quelqu'un : les pieds en (x, y), 58 de haut à l'échelle 1 ; g et d : où vont ses mains, depuis ses pieds ---------- */
  var PEAU = { a: '#ffd9b8', b: '#e8b184', c: '#b97a4b', d: '#7d4b2c' };
  function bras(x, h, haut, peau) { var mx = (x + h[0]) / 2 + (x < 0 ? -2 : 2), my = (-30 + h[1]) / 2 + 3, d = 'M' + x + ' -30Q' + mx + ' ' + my + ' ' + h[0] + ' ' + h[1], e = 'M' + x + ' -30Q' + ((x + mx) / 2) + ' ' + ((-30 + my) / 2) + ' ' + ((x + 2 * mx + h[0]) / 4) + ' ' + ((-30 + 2 * my + h[1]) / 4); return t(d, N, 8) + t(d, peau, 4.6) + t(e, haut, 5.4) + c(h[0], h[1], 3.4, peau, 1.6); }
  var CHEVEUX = {
    court: ['', 'M-12 -46Q-14 -60 0 -60 14 -60 12 -46 9 -53 2 -53 -7 -53 -12 -46Z'],
    boucle: ['', 'M-12 -44Q-17 -50 -13 -54 -13 -61 -6 -60 -1 -65 5 -60 13 -61 13 -54 17 -49 12 -44 11 -52 4 -52 -7 -51 -12 -44Z'],
    afro: ['M0 -66Q17 -66 18 -50 18 -38 9 -36H-9Q-18 -38 -18 -50 -17 -66 0 -66Z', 'M-11 -48Q-9 -55 0 -55 9 -55 11 -48 8 -61 0 -61 -8 -61 -11 -48Z'],
    long: ['M-13 -48Q-14 -61 0 -61 14 -61 13 -48L15 -28Q8 -25 0 -26 -8 -25 -15 -28Z', 'M-12 -45Q-13 -60 0 -60 13 -60 12 -45 8 -53 -2 -54 -8 -53 -12 -45Z'],
    couettes: ['M-11 -50Q-24 -54 -22 -40 -20 -33 -14 -38ZM11 -50Q24 -54 22 -40 20 -33 14 -38Z', 'M-12 -45Q-14 -60 0 -60 14 -60 12 -45 8 -53 0 -55 -8 -53 -12 -45Z'],
    chignon: ['M-6 -61A6.500 6.500 0 1 1 6 -61Z', 'M-12 -45Q-14 -60 0 -60 14 -60 12 -45 6 -54 -3 -54 -9 -53 -12 -45Z']
  };
  function qui(x, y, z, o) {
    var P = PEAU[o.peau || 'a'], h = CHEVEUX[o.coupe || 'court'], k = o.chev || '#4a2b1c', v = (o.vers || 0) * 2.4, haut = o.haut || '#e2643b', bas = o.bas || '#3f5fa8';
    return g(x, y, z, (h[0] ? p(h[0], k) : '') + (o.assis ? '' : t('M-4.500 -15V-3M4.500 -15V-3', N, 8.4) + t('M-4.500 -15V-3M4.500 -15V-3', bas, 5) + p('M-9 0Q-9 -5 -4 -5 -1 -5 -1 0ZM1 0Q1 -5 5 -5 9 -5 9 0Z', o.pied || '#fff', 1.6)) +
      (o.robe ? p('M-6 -34H6Q9 -30 12 -9 0 -6 -12 -9 -9 -30 -6 -34Z', haut) : p('M-6 -34H6Q10 -32 9.500 -13H-9.500Q-10 -32 -6 -34Z', haut)) +
      c(0, -46, 12, P) + c(-6 + v, -41.500, 2.2, '#ff8f7a', 0).replace('/>', ' opacity=".55"/>') + c(6 + v, -41.500, 2.2, '#ff8f7a', 0).replace('/>', ' opacity=".55"/>') + c(-4 + v, -46, 1.5, N, 0) + c(4 + v, -46, 1.5, N, 0) + (o.chante ? '<ellipse cx="' + v + '" cy="-40" rx="2.400" ry="3" fill="#a23a4a" stroke="' + N + '" stroke-width="1.200"/>' : t('M' + (-3 + v) + ' -41.500Q' + v + ' -38.500 ' + (3 + v) + ' -41.500', N, 1.5)) + p(h[1], k) + (o.plus || '') +
      (o.g ? bras(-7, o.g, haut, P) : '') + (o.d ? bras(7, o.d, haut, P) : ''));
  }

  /* ---------- des meubles ---------- */
  function table(x, y, l, f) { f = f || '#c98a4e'; return t('M' + (x + 6) + ' ' + y + 'V103M' + (x + l - 6) + ' ' + y + 'V103', N, 7) + t('M' + (x + 6) + ' ' + y + 'V103M' + (x + l - 6) + ' ' + y + 'V103', '#a86f3c', 3.6) + r(x, y - 3, l, 7, f, 3); }
  function plante(x, z) { return g(x, 104, z || 1, p('M0 -14Q-20 -22 -17 -38 -4 -34 0 -14ZM0 -14Q20 -24 16 -42 2 -36 0 -14ZM0 -14Q-6 -36 1 -48 8 -34 0 -14Z', '#4fae6a') + p('M-10 -15H10L7 0H-7Z', '#e2834f')); }
  function fenetre(x, y, l, h) { return r(x, y, l, h, '#bfe6fb', 4, 2.4) + a('M' + (x + 1) + ' ' + (y + h - 1) + 'V' + (y + h * 0.72) + 'Q' + (x + l * 0.35) + ' ' + (y + h * 0.5) + ' ' + (x + l - 1) + ' ' + (y + h * 0.78) + 'V' + (y + h - 1) + 'Z', '#8fd08f') + c(x + l * 0.76, y + h * 0.26, h * 0.11, '#ffd84d', 0) + t('M' + (x + l / 2) + ' ' + (y + 1) + 'V' + (y + h - 1) + 'M' + (x + 1) + ' ' + (y + h / 2) + 'H' + (x + l - 1), '#fff', 3) + r(x, y, l, h, 'none', 4, 2.4) + r(x - 4, y + h - 1, l + 8, 5, '#fff', 2); }
  function livres(x, y, n) { var K = ['#e2643b', '#ffc62e', '#4fae6a', '#3f8fe8', '#8f6be0', '#ff8fb0'], H = [17, 20, 15, 19, 16, 21]; return fois(n, function (i) { return r(x + i * 6.5, y - H[i % 6], 6.5, H[i % 6], K[(i * 5 + n) % 6], 1, 1.6); }); }
  function etagere(x, y, l, s) { return s + r(x, y, l, 4.500, '#c98a4e', 1.5, 1.8); }
  // la pièce vide : un mur, un sol, et ce qu'on voit quand elle est large (une fenêtre, une plante, des livres)
  function piece(mur, motif, sol, s, haut) {
    var m = motif === 'raies' ? fois(34, function (i) { return a('M' + (-260 + i * 20) + ' -260h9V100h-9Z', '#fff', 0.28); }) : motif === 'pois' ? fois(22, function (i) { return fois(14, function (j) { return c(-150 + i * 22 + (j % 2) * 11, -186 + j * 22, 2.2, '#fff', 0); }); }).replace(/\/>/g, ' opacity=".5"/>') : '';
    return '<svg class="ma-scene" viewBox="0 0 160 120" preserveAspectRatio="xMidYMax meet" aria-hidden="true">' + a('M-500 -500H700V110H-500Z', mur) + m + a('M-500 98H700V104H-500Z', '#fff', 0.75) + a('M-500 104H700V400H-500Z', sol) + t('M-500 104H700', N, 1.8) + t('M-500 113H700M-90 104V113M-20 104V113M52 113V122M118 104V113M190 104V113', N, 1, 0.22) + (haut === 0 ? '' : '<g class="bords">' + fenetre(-74, 24, 46, 44) + plante(-88, 1.1) + etagere(180, 48, 58, livres(184, 48, 6)) + plante(208, 1.1) + fenetre(262, 24, 46, 44) + '</g>') + s + '</svg>';
  }

  /* ---------- la maison des maths ---------- */
  function de6(x, y, z, n, f, tour) { var P = { 1: [[0, 0]], 2: [[-4, -4], [4, 4]], 3: [[-4, -4], [0, 0], [4, 4]], 4: [[-4, -4], [4, -4], [-4, 4], [4, 4]], 5: [[-4, -4], [4, -4], [0, 0], [-4, 4], [4, 4]], 6: [[-4, -5], [4, -5], [-4, 0], [4, 0], [-4, 5], [4, 5]] }[n]; return g(x, y, z, r(-9, -9, 18, 18, f, 4) + P.map(function (q) { return c(q[0], q[1], 1.8, f === '#fff' ? N : '#fff', 0); }).join(''), tour); }
  function canard(x, z) { return g(x, 104, z, p('M-10 -8Q-13 -14 -9 -13 -4 -9 1 -12 2 -20 8 -20 14 -20 14 -14L18 -13 14 -11Q14 0 2 0H-3Q-9 -1 -10 -8Z', '#ffd23f', 1.8) + a('M14 -14.500L19 -13 14 -10.500Z', '#ff8a3d') + c(9.5, -15.500, 1.2, N, 0) + t('M-3 -7Q1 -3 5 -7', N, 1.3)); }
  function pomme(x, y, z) { return g(x, y, z || 1, p('M0 -7Q-7 -10 -7 -3 -6 3 0 2 6 3 7 -3 7 -10 0 -7Z', '#e8504a', 1.6) + t('M0 -7Q0 -10 2 -11', N, 1.5)); }
  function boulier() {
    var K = ['#e8504a', '#ffc62e', '#3f8fe8', '#4fae6a'], G = [7, 4, 6, 3];
    return t('M60 104V30M140 104V30', N, 8) + t('M60 104V30M140 104V30', '#c98a4e', 4.4) + r(54, 25, 92, 8, '#c98a4e', 3) + r(54, 92, 92, 8, '#c98a4e', 3) + K.map(function (k, j) { var y = 42 + j * 14; return t('M63 ' + y + 'H137', '#6b7390', 1.8) + fois(10, function (i) { return '<ellipse cx="' + (i < G[j] ? 67 + i * 6 : 133 - (9 - i) * 6) + '" cy="' + y + '" rx="3" ry="5.600" fill="' + k + '" stroke="' + N + '" stroke-width="1.300"/>'; }); }).join('');
  }
  function roue() { var K = ['#e8504a', '#ffc62e', '#4fae6a', '#3f8fe8', '#8f6be0', '#ff9a3d', '#ff8fb0', '#4fb8a0'], s = ''; K.forEach(function (k, i) { var u = i * Math.PI / 4, v = u + Math.PI / 4; s += '<path d="M0 0L' + (27 * Math.sin(u)).toFixed(1) + ' ' + (-27 * Math.cos(u)).toFixed(1) + 'A27 27 0 0 1 ' + (27 * Math.sin(v)).toFixed(1) + ' ' + (-27 * Math.cos(v)).toFixed(1) + 'Z" fill="' + k + '" stroke="' + N + '" stroke-width="1.500"/>'; }); return p('M-5 0L-15 56H15L5 0Z', '#c98a4e') + c(0, 0, 30, '#fff') + s + c(0, 0, 5, '#fff') + p('M-5 -36H5L0 -24Z', '#1d2342', 1); }
  var S = {
    'maths.compter': function () {
      return piece('#ffe0cf', 'raies', '#e9b98c', boulier() + qui(34, 104, 1.12, { peau: 'c', coupe: 'couettes', chev: '#2c1a12', haut: '#3f8fe8', bas: '#2f4f9a', robe: 1, vers: 1, g: [-13, -16], d: [27, -46] }) + canard(82, 0.95) + canard(107, 0.8) + canard(130, 0.8));
    },
    'maths.calculer': function () {
      return piece('#d8f0dc', 'pois', '#dcb184', r(38, 14, 112, 54, '#c98a4e', 4) + r(43, 19, 102, 44, '#2c6b57', 2, 1.4) + mot(94, 37, '3 × 4 = 12', 15, '#fff') + fois(3, function (j) { return '<rect x="' + (52 + j * 30) + '" y="43" width="24" height="15" rx="7" fill="none" stroke="#ffe27a" stroke-width="1.500"/>' + fois(4, function (i) { return c(58 + j * 30 + (i % 2) * 12, 47.500 + Math.floor(i / 2) * 6.500, 2.1, '#fff', 0); }); }) +
        fois(3, function (j) { var x = 72 + j * 30; return pomme(x - 6, 78.5, 0.8) + pomme(x + 6, 78.5, 0.8) + pomme(x - 6, 87.5, 0.8) + pomme(x + 6, 87.5, 0.8) + p('M' + (x - 14) + ' 90H' + (x + 14) + 'L' + (x + 10) + ' 104H' + (x - 10) + 'Z', '#e8b060', 1.8) + t('M' + (x - 12) + ' 94.5H' + (x + 12) + 'M' + (x - 11) + ' 99H' + (x + 11), '#a86f3c', 1.4); }) + qui(27, 104, 1.12, { peau: 'a', coupe: 'boucle', chev: '#c96a2a', haut: '#ffc62e', bas: '#3f5fa8', vers: 1, g: [-13, -17], d: [20, -47], plus: '' }) + t('M50 50L54 46', '#fff', 3));
    },
    'maths.formes': function () {
      return piece('#d5eafc', '', '#d9b48e', t('M80 -90V-12M56 -12H104M56 -12V8M80 -12V-2M104 -12V8', N, 1.8) + c(56, 15, 7.5, '#ffc62e') + p('M80 -2L90 15H70Z', '#8f6be0') + r(97, 8, 14, 14, '#4fae6a', 1.5) +
        p('M60 104V80H84V104ZM108 104V80H132V104Z', '#ffc62e') + p('M84 104V80H108V104H102A6 7 0 0 0 90 104Z', '#3f8fe8') + r(66, 60, 30, 20, '#ff9a3d', 1) + '<ellipse cx="113" cy="78" rx="10" ry="3.600" fill="#8f6be0" stroke="' + N + '" stroke-width="2"/>' + p('M103 78V62H123V78', '#8f6be0') + '<ellipse cx="113" cy="62" rx="10" ry="3.600" fill="#b196f0" stroke="' + N + '" stroke-width="2"/>' + p('M64 60L81 41 98 60Z', '#e8504a') +
        qui(38, 104, 1.12, { peau: 'd', coupe: 'afro', chev: '#1f1410', haut: '#ffffff', bas: '#e2643b', vers: 1, g: [-13, -17], d: [25, -47] }) + c(148, 93, 11, '#4fb8a0') + t('M138 90Q148 96 158 90M148 82Q142 93 148 104', N, 1.4) + p('M4 104L14 86 24 104Z', '#8f6be0'), 0) .replace('</svg>', plante(-30, 1) + g(190, 104, 1, r(-14, -20, 28, 20, '#e8504a', 2) + r(-14, -40, 24, 20, '#ffc62e', 2)) + '</svg>');
    },
    'maths.mesurer': function () {
      var T = fois(9, function (i) { return 'M20 ' + (96 - i * 9) + 'h' + (i % 2 ? 6 : 10); });
      return piece('#fdf0c4', 'raies', '#dcae7c', r(20, 16, 15, 88, '#ffc62e', 2) + t(T, N, 1.7) + qui(50, 104, 1.18, { peau: 'b', coupe: 'long', chev: '#1f1a1c', haut: '#e8504a', bas: '#2f7f6a', g: [-7, -57], d: [14, -17] }) + t('M34 32.500H60', '#e8504a', 2.6) +
        table(82, 84, 74) + t('M119 81V50', N, 6) + t('M119 81V50', '#ffc62e', 2.6) + p('M108 81Q119 73 130 81Z', '#ffc62e') + g(119, 50, 1, t('M-26 0H26', N, 5.5) + t('M-26 0H26', '#ffc62e', 2.2) + c(0, 0, 3, '#e8504a', 1.6), 9) + t('M93 46L85 62M93 46L101 62M145 54L137 70M145 54L153 70', N, 1.3) + pomme(93, 60, 0.95) + p('M83 62H103Q101 69 93 69 85 69 83 62Z', '#dfe6f2', 1.8) + r(140, 59, 10, 11, '#8a94b0', 2, 1.6) + p('M135 70H155Q153 77 145 77 137 77 135 70Z', '#dfe6f2', 1.8) +
        c(119, 22, 14, '#fff', 2.4) + t('M119 11v2M130 22h-2M119 33v-2M108 22h2', N, 1.6) + t('M119 22V14M119 22L125 25', N, 2.2));
    },
    'maths.hasard': function () {
      return piece('#fbdbe4', 'pois', '#cfa27a', g(40, 48, 1.02, roue()) + table(88, 88, 66, '#4fae6a') + de6(104, 76, 0.95, 5, '#e8504a', -8) + p('M124 84Q120 66 131 64H141Q152 66 148 84Z', '#e8f4ff', 1.8) + c(130, 79, 4.200, '#e8504a', 1.4) + c(138, 79, 4.200, '#e8504a', 1.4) + c(143, 72.500, 4.200, '#3f8fe8', 1.4) + c(134, 72, 4.200, '#e8504a', 1.4) + t('M130 64Q136 60 142 64', '#e0a21b', 3) +
        qui(82, 104, 1.12, { peau: 'b', coupe: 'chignon', chev: '#5a2f1c', haut: '#8f6be0', bas: '#8f6be0', robe: 1, vers: 1, g: [-14, -40], d: [18, -44] }) + de6(122, 38, 1.05, 3, '#fff', 18) + t('M104 44Q108 33 113 32M127 22Q136 24 138 32', N, 1.5, 0.55));
    }
  };
  var faits = {};
  return { de: function (id) { return faits[id] || (faits[id] = S[id] ? S[id]() : ''); }, a: function (id) { return !!S[id]; }, tous: S, outils: { p: p, a: a, t: t, c: c, r: r, g: g, mot: mot, fois: fois, qui: qui, table: table, plante: plante, fenetre: fenetre, livres: livres, etagere: etagere, piece: piece, pomme: pomme, de6: de6, N: N } };
})();
