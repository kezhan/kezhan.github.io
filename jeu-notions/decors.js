/* Les décors du chemin : un par sujet, simple et doux, sans contour (les dessins des idées, eux, sont cernés d'encre : on les voit d'abord).
 * Decors[nom] = { ciel, haut (premier étage), bas (dernier étage), fil (la route), scene(): ce qui se tient sur la colline, dans une toile de 1000 sur 150 dont le milieu se voit toujours (150 à 850), sol à 112 ; motif(): une petite chose de 100 sur 100, posée au bord des étages sur grand écran }.
 * Une famille sans décor prend « nombres ». verifier-carte.js contrôle les contrastes et que chaque famille a le sien. */
(function (racine) {
  'use strict';
  function c(x, y, r, f, p) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (p || '') + '/>'; }
  function r(x, y, l, h, f, p) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" fill="' + f + '"' + (p || '') + '/>'; }
  function p(d, f, q) { return '<path d="' + d + '" fill="' + f + '"' + (q || '') + '/>'; }
  function l(d, t, w, q) { return '<path d="' + d + '" fill="none" stroke="' + t + '" stroke-width="' + w + '" stroke-linecap="round" stroke-linejoin="round"' + (q || '') + '/>'; }
  function fois(n, f) { for (var s = '', i = 0; i < n; i++) s += f(i); return s; }
  function n(x) { return Math.round(x * 10) / 10; }
  function vague(x0, x1, y, a, m) { var s = 'M' + x0 + ' ' + y, pas = (x1 - x0) / m / 2; for (var i = 0; i < 2 * m; i++) s += 'q' + n(pas / 2) + ' ' + (i % 2 ? 2 * a : -2 * a) + ' ' + n(pas) + ' 0'; return s; }
  function nuage(x, y, z) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + z + ')" fill="#fff" opacity=".85"><circle cx="0" cy="0" r="15"/><circle cx="20" cy="-7" r="19"/><circle cx="41" cy="0" r="14"/><rect x="-4" y="0" width="48" height="15" rx="7"/></g>'; }
  function arbre(x, y, z, f, t) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + z + ')">' + r(-5, -26, 10, 34, t) + c(0, -46, 27, f) + c(-17, -34, 18, f) + c(17, -34, 18, f) + '</g>'; }
  function cubes(x, y, k, t) { return fois(k, function (i) { return r(x, y - 24 * (i + 1), 22, 22, t[i % t.length], ' rx="4"'); }); }
  function lampe(x, y, f) { return fois(8, function (i) { var a = i * Math.PI / 4; return l('M' + n(x + 27 * Math.cos(a)) + ' ' + n(y + 27 * Math.sin(a)) + 'L' + n(x + 36 * Math.cos(a)) + ' ' + n(y + 36 * Math.sin(a)), f, 4); }) + c(x, y, 19, f) + r(x - 8, y + 16, 16, 12, '#8c93a8', ' rx="3"'); }
  function flamme(x, y, z) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + z + ')">' + p('M0-62C8-44 28-34 24-12C22 4-22 4-24-12C-26-28-10-34 0-62z', '#f4793f') + p('M1-34C5-24 14-20 12-9C10 0-10 0-12-9C-13-18-5-22 1-34z', '#ffd45c') + '</g>'; }
  function flocon(x, y, a, t) { return fois(3, function (i) { var q = i * Math.PI / 3; return l('M' + n(x - a * Math.cos(q)) + ' ' + n(y - a * Math.sin(q)) + 'L' + n(x + a * Math.cos(q)) + ' ' + n(y + a * Math.sin(q)), t, 5); }); }
  function moulin(x, y, z) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + z + ')">' + p('M-4 0L-2-70H2L4 0z', '#f7fbfd') + '<g class="ailes">' + fois(3, function (i) { return '<path d="M0 0Q9-22 0-46Q-6-22 0 0z" fill="#fff" transform="translate(0 -70) rotate(' + (i * 120 + 14) + ')"/>'; }) + '</g>' + c(0, -70, 5, '#e2705b') + '</g>'; }
  function cellule(x, y, a, f, g) { return c(x, y, a, f) + c(x + a * 0.15, y + a * 0.1, a * 0.38, g) + c(x - a * 0.45, y - a * 0.3, a * 0.13, g) + c(x - a * 0.2, y + a * 0.55, a * 0.1, g); }
  function coeur(x, y, a, f) { return p('M' + x + ' ' + (y + a) + 'C' + n(x - a * 1.7) + ' ' + y + ' ' + n(x - a) + ' ' + n(y - a * 1.2) + ' ' + x + ' ' + n(y - a * 0.4) + 'C' + n(x + a) + ' ' + n(y - a * 1.2) + ' ' + n(x + a * 1.7) + ' ' + y + ' ' + x + ' ' + (y + a) + 'z', f); }
  function fleur(x, y, f) { return l('M' + x + ' ' + (y + 30) + 'V' + y, '#5da24f', 4) + fois(5, function (i) { var q = i * Math.PI * 0.4; return c(n(x + 8 * Math.cos(q)), n(y + 8 * Math.sin(q)), 6, f); }) + c(x, y, 5, '#ffd45c'); }
  function note(x, y, f) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="10" ry="8" fill="' + f + '" transform="rotate(-20 ' + x + ' ' + y + ')"/>' + l('M' + (x + 8) + ' ' + (y - 3) + 'V' + (y - 42) + 'q3 10 14 12', f, 4); }

  var D = {
    nombres: { ciel: '#e6edff', haut: '#cddaff', bas: '#39498f', fil: '#4456c4',
      scene: function () { var t = ['#f08a6c', '#ffc93c', '#6bb8e8', '#8fce8a']; return nuage(300, 34, 0.9) + nuage(690, 48, 0.7) + fois(4, function (i) { return cubes(196 + i * 25, 118, i + 1, [t[i]]); }) + fois(4, function (i) { return cubes(715 + i * 25, 120, 4 - i, t.slice(i % 4).concat(t)); }); },
      motif: function () { return fois(6, function (i) { return r(12 + (i > 2 ? i > 4 ? 26 : 13 : 0) + (i > 2 ? i > 4 ? 0 : i - 3 : i) * 26, 66 - (i > 2 ? i > 4 ? 52 : 26 : 0), 23, 23, '#fff', ' rx="4"'); }); } },
    formes: { ciel: '#e3f6f4', haut: '#c6ebe4', bas: '#1f5560', fil: '#1c7f86',
      scene: function () { return nuage(470, 32, 0.8) + p('M170 118L225 30L280 118z', '#f08a6c') + r(296, 62, 56, 56, '#ffc93c', ' rx="4"') + c(400, 86, 32, '#6bb8e8') + l('M560 118H850', '#fff', 14) + fois(15, function (i) { return l('M' + (566 + i * 20) + ' 112v' + (i % 5 ? -7 : -14), '#2f7f86', 3); }) + p('M640 98L700 18L700 98z', '#8fce8a') + p('M776 98C746 98 742 60 776 40C810 60 806 98 776 98z', '#b79be8') + l('M776 32V104', '#fff', 3, ' stroke-dasharray="4 7"'); },
      motif: function () { return p('M10 88L42 28L74 88z', '#fff') + c(74, 30, 20, '#fff'); } },
    forces: { ciel: '#e2f3ff', haut: '#c9e8cf', bas: '#23594b', fil: '#23805c',
      scene: function () { return c(770, 38, 20, '#f3eccb') + c(763, 33, 4, '#ddd3a6') + c(777, 44, 3, '#ddd3a6') + nuage(420, 38, 0.8) + p('M150 118Q250 20 350 118z', '#a7d6b0') + c(293, 54, 19, '#e2705b') + l('M306 26q14 5 19 18M318 14q18 8 25 26', '#fff', 5) + p('M656 118L674 84L692 118z', '#8a6a4a') + l('M610 100L738 68', '#b98a5b', 9) + r(604, 74, 30, 24, '#6bb8e8', ' rx="4"') + c(733, 54, 11, '#ffc93c'); },
      motif: function () { return p('M32 84L50 50L68 84z', '#fff') + l('M8 62L92 38', '#fff', 8) + c(16, 44, 13, '#fff') + r(76, 14, 18, 18, '#fff', ' rx="3"'); } },
    sons: { ciel: '#f2e9ff', haut: '#e2d2fb', bas: '#553685', fil: '#7443bd',
      scene: function () { return fois(3, function (i) { return l(vague(150, 850, 34 + i * 19, 9 + i * 2, 7 - i), ['#cdb5f0', '#f4b6cf', '#a9cdf5'][i], 5); }) + r(214, 78, 74, 40, '#e2705b', ' rx="6"') + '<ellipse cx="251" cy="78" rx="37" ry="11" fill="#fff2d6"/>' + l('M226 60L250 74M284 54L256 75', '#a8713c', 5) + note(700, 92, '#6a45ac') + note(752, 72, '#6a45ac'); },
      motif: function () { return note(26, 80, '#fff') + note(64, 64, '#fff'); } },
    electricite: { ciel: '#e4f0fb', haut: '#ffe9a8', bas: '#7a4d12', fil: '#b86a00',
      scene: function () { return nuage(560, 30, 0.8) + [190, 480, 790].map(function (x) { return r(x - 4, 40, 8, 80, '#a88457') + r(x - 24, 50, 48, 6, '#a88457', ' rx="3"'); }).join('') + l('M168 52Q325 100 458 52M502 52Q640 100 768 52', '#6d6a80', 3) + lampe(324, 66, '#ffc21f') + p('M664 74l-16 26h11l-7 22l24-30h-12l9-18z', '#f4a51f'); },
      motif: function () { return p('M58 6L22 56H46L36 94L80 38H54L68 6z', '#fff'); } },
    lumiere: { ciel: '#fff6df', haut: '#ffe0b3', bas: '#8a3f2a', fil: '#c25616',
      scene: function () { return fois(10, function (i) { var a = i * Math.PI / 9 + Math.PI; return l('M' + n(255 + 48 * Math.cos(a)) + ' ' + n(112 + 48 * Math.sin(a)) + 'L' + n(255 + 72 * Math.cos(a)) + ' ' + n(112 + 72 * Math.sin(a)), '#ffc93c', 6); }) + c(255, 112, 38, '#ffc93c') + l('M330 92L664 70', '#fff', 7) + ['#e2705b', '#f6a63c', '#ffd84d', '#7cc379', '#6bb8e8', '#9b7fd6'].map(function (f, i) { return l('M712 ' + (64 + i * 3) + 'L880 ' + (24 + i * 15), f, 8); }).join('') + p('M690 32L734 112H646z', '#dff1fb') + p('M690 32L734 112H704z', '#bfe0f3'); },
      motif: function () { return c(50, 50, 20, '#fff') + fois(8, function (i) { var a = i * Math.PI / 4; return l('M' + n(50 + 30 * Math.cos(a)) + ' ' + n(50 + 30 * Math.sin(a)) + 'L' + n(50 + 42 * Math.cos(a)) + ' ' + n(50 + 42 * Math.sin(a)), '#fff', 6); }); } },
    chaleur: { ciel: '#e9f4ff', haut: '#ffd6c4', bas: '#8c3327', fil: '#c4402b',
      scene: function () { return p('M130 120L215 34L300 120z', '#c4dcf0') + p('M215 34L240 60L222 56L210 66L196 54z', '#fff') + flocon(330, 44, 13, '#9cc4e6') + flocon(382, 78, 10, '#9cc4e6') + r(488, 22, 20, 74, '#fff', ' rx="10"') + r(494, 52, 8, 42, '#e2543b') + c(498, 98, 16, '#e2543b') + l('M648 114L748 114M660 102L736 118', '#9a6a42', 11) + flamme(698, 108, 1.15) + flamme(664, 110, 0.62) + flamme(733, 110, 0.7); },
      motif: function () { return p('M50 6C60 32 86 44 82 70C78 98 22 98 18 70C15 48 38 38 50 6z', '#fff'); } },
    energie: { ciel: '#e2f6fb', haut: '#bdeae2', bas: '#175459', fil: '#0f7c80',
      scene: function () { return nuage(460, 34, 0.9) + p('M150 120L245 22L340 120z', '#8dbfc4') + p('M245 22L268 46L252 44L240 54L226 42z', '#fff') + l('M262 58Q286 84 330 118', '#4aa8e0', 9) + moulin(600, 118, 0.85) + moulin(690, 118, 1.15) + moulin(780, 118, 0.75); },
      motif: function () { return l('M50 96V44', '#fff', 6) + fois(3, function (i) { return '<path d="M0 0Q12-20 0-40Q-8-20 0 0z" fill="#fff" transform="translate(50 44) rotate(' + (i * 120) + ')"/>'; }); } },
    quanta: { ciel: '#e8e8ff', haut: '#cbcbf6', bas: '#26245c', fil: '#4a45b8',
      scene: function () { return [0, 1, 2, 3].map(function (i) { return l('M' + (206 + i * 30) + ' 118A' + (22 + i * 30) + ' ' + (22 + i * 30) + ' 0 0 0 ' + (206 + i * 30 - 0) + ' ' + (74 - i * 20), '#a6a3ea', 5, ' opacity="' + (1 - i * 0.18) + '"'); }).join('') + r(420, 14, 14, 34, '#7f7bd6') + r(420, 60, 14, 22, '#7f7bd6') + r(420, 94, 14, 28, '#7f7bd6') + [2, 4, 6, 4, 2].map(function (k, i) { return fois(k, function (j) { return c(490 + i * 30 + (j % 2) * 7, 65 + (j - (k - 1) / 2) * 15, 5, ['#ffc93c', '#f08a6c'][j % 2]); }); }).join('') + '<ellipse cx="735" cy="66" rx="60" ry="20" fill="none" stroke="#7f7bd6" stroke-width="4" transform="rotate(28 735 66)"/><ellipse cx="735" cy="66" rx="60" ry="20" fill="none" stroke="#7f7bd6" stroke-width="4" transform="rotate(-28 735 66)"/>' + c(735, 66, 12, '#e2705b') + c(786, 94, 6, '#ffc93c') + c(684, 94, 6, '#ffc93c'); },
      motif: function () { return '<ellipse cx="50" cy="50" rx="44" ry="15" fill="none" stroke="#fff" stroke-width="5" transform="rotate(35 50 50)"/><ellipse cx="50" cy="50" rx="44" ry="15" fill="none" stroke="#fff" stroke-width="5" transform="rotate(-35 50 50)"/>' + c(50, 50, 9, '#fff'); } },
    corps: { ciel: '#ffeef2', haut: '#ffd2dc', bas: '#85304c', fil: '#bf3f63',
      scene: function () { return cellule(210, 62, 36, '#f9b9c8', '#e27f98') + cellule(284, 98, 24, '#fbd0b8', '#ec9a72') + cellule(146, 104, 20, '#e6c4ee', '#b98acb') + l('M330 76H440l14-20l16 44l18-66l18 58l10-16H650', '#e2607e', 5) + coeur(722, 68, 34, '#e2543b') + c(708, 52, 6, '#ffb3a6') + cellule(800, 96, 24, '#f9b9c8', '#e27f98'); },
      motif: function () { return coeur(50, 48, 34, '#fff'); } },
    nature: { ciel: '#e4f5ff', haut: '#cdebb5', bas: '#28592f', fil: '#37802f',
      scene: function () { return c(745, 34, 20, '#ffd45c') + nuage(400, 34, 0.85) + arbre(222, 114, 1.15, '#79bb6b', '#9a7048') + arbre(290, 116, 0.75, '#95cd80', '#9a7048') + arbre(800, 116, 0.95, '#79bb6b', '#9a7048') + fleur(600, 88, '#f08a9c') + fleur(644, 94, '#b79be8') + fleur(686, 86, '#ffa86b') + '<g transform="translate(520 60)">' + '<ellipse cx="-9" cy="-4" rx="11" ry="8" fill="#ffb05c" transform="rotate(35)"/><ellipse cx="9" cy="-4" rx="11" ry="8" fill="#ff9a3d" transform="rotate(-35)"/><rect x="-2" y="-9" width="4" height="20" rx="2" fill="#6d5a48"/></g>'; },
      motif: function () { return p('M50 94C10 80 10 34 50 6C90 34 90 80 50 94z', '#fff'); } },
    signes: { ciel: '#fff4dc', haut: '#ffe2c7', bas: '#7c3f5e', fil: '#a8487a',
      scene: function () { return nuage(420, 34, 0.8) + r(176, 60, 46, 58, '#e2705b', ' rx="5"') + r(228, 42, 40, 76, '#6bb8e8', ' rx="5"') + r(274, 66, 50, 52, '#ffc93c', ' rx="5"') + l('M186 74h26M186 86h18M238 58h20M238 70h20M284 80h30M284 92h20', '#fff', 5) + p('M560 118Q600 92 650 108Q700 92 740 118z', '#fff') + l('M650 108V120M582 104Q610 96 634 106M666 106Q690 96 718 104', '#e6b98f', 4) + p('M716 100L806 22Q826 10 822 34L736 112L710 118z', '#8fce8a') + p('M716 100L736 112L710 118z', '#f6d7a8'); },
      motif: function () { return l('M18 84L42 18L66 84M27 62H57', '#fff', 10) + c(82, 74, 12, '#fff') + l('M94 58V88', '#fff', 8); } }
  };
  // quelle famille habite quel décor
  var CHEZ = { addition: 'nombres', multiplication: 'nombres', algebre: 'nombres', parts: 'nombres', suites: 'nombres', hasard: 'nombres', mesure: 'formes', figures: 'formes', force: 'forces', onde: 'sons', son: 'sons', electricite: 'electricite', lumiere: 'lumiere', chaleur: 'chaleur', energie: 'energie', quanta: 'quanta', cellule: 'corps', nourrir: 'corps', respirer: 'corps', coeur: 'corps', defenses: 'corps', heredite: 'corps', plantes: 'nature', naitre: 'nature', ecosystemes: 'nature', classer: 'nature', evolution: 'nature', ecrire: 'signes', lire: 'signes', musique: 'sons' };
  function mele(a, b, t) { var s = '#', i, x, y; for (i = 1; i < 7; i += 2) { x = parseInt(a.substr(i, 2), 16); y = parseInt(b.substr(i, 2), 16); s += ('0' + Math.round(x + (y - x) * t).toString(16)).slice(-2); } return s; }
  var O = { de: function (id) { return D[CHEZ[id]] || D.nombres; }, liste: D, chez: CHEZ, mele: mele };
  if (typeof module === 'object' && module.exports) module.exports = O; else racine.Decors = O;
})(this);
