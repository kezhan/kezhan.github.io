/* Les dessins du labo de la matière, en SVG : Fiole la petite fiole, les objets, les atomes, les outils, les images des cartes. Rien à télécharger.
 * Les couleurs des atomes sont une convention de chimistes (hydrogène blanc, oxygène rouge, carbone noir, azote bleu) : un atome n'a pas de couleur, et le jeu le dit. */
(function (R) {
  'use strict';
  var D = {}, E = D.E = '#2a2148', S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', S2 = ' stroke="' + E + '" stroke-width="2" stroke-linejoin="round" stroke-linecap="round"';
  D.TONS = ['#e8705a', '#e59a2f', '#d9a514', '#2f9fd0', '#3fae6a', '#7c5fe0', '#d65c9e'];
  function n(v) { return Math.round(v * 10) / 10; } D.n = n;
  var p = D.p = function (d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }, t = D.t = function (d, l, c, o) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + l + '" stroke-linecap="round" stroke-linejoin="round"' + (o || '') + '/>'; },
    c = D.c = function (x, y, r, f, o) { return '<circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + f + '"' + (o || '') + '/>'; }, e = D.e = function (x, y, a, b, f, o) { return '<ellipse cx="' + n(x) + '" cy="' + n(y) + '" rx="' + n(a) + '" ry="' + n(b) + '" fill="' + f + '"' + (o || '') + '/>'; },
    r = D.r = function (x, y, l, h, q, f, o) { return '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(l) + '" height="' + n(h) + '" rx="' + q + '" fill="' + f + '"' + (o || '') + '/>'; }, x = D.x = function (a, b, s, m, o) { return '<text x="' + n(a) + '" y="' + n(b) + '" font-size="' + s + '" text-anchor="middle" fill="' + E + '"' + (o || '') + '>' + m + '</text>'; };
  D.S = S; D.S2 = S2;
  D.pose = function (s, a, b, k, o) { return '<g transform="translate(' + n(a) + ' ' + n(b) + ')' + (k && k !== 1 ? ' scale(' + k + ')' : '') + '"' + (o || '') + '>' + s + '</g>'; };
  D.g = function (id, nom, s, o) { return '<g data-g="' + id + '" role="button" tabindex="0" aria-label="' + nom + '"' + (o || '') + '>' + s + '</g>'; };      // une partie qui se touche : un vrai bouton pour le clavier et le lecteur d'écran
  D.hasard = function (g) { return function () { g = (g * 1664525 + 1013904223) % 4294967296; return g / 4294967296; }; };      // toujours le même dessin pour la même graine
  D.svg = function (b, s, k) { return '<svg viewBox="' + b + '" class="' + (k || '') + '" aria-hidden="true" focusable="false">' + s + '</svg>'; };

  D.defs = function () {
    function lin(id, l, h) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (h ? 1 : 0) + '" y2="' + (h ? 0 : 1) + '">' + arrets(l) + '</linearGradient>'; }
    function arrets(l) { return l.map(function (s, i) { s = Array.isArray(s) ? s : [i / (l.length - 1), s]; return '<stop offset="' + s[0] + '" stop-color="' + s[1] + '"' + (s.length > 2 ? ' stop-opacity="' + s[2] + '"' : '') + '/>'; }).join(''); }
    function rad(id, l, o) { return '<radialGradient id="' + id + '"' + (o || '') + '>' + arrets(l) + '</radialGradient>'; }
    function bord(id, a, b) { return rad(id, [[0, a], [0.6, b], [0.74, b], [1, b, 0]]); }      // les fonds du zoom : pleins au milieu, ils s'effacent au bord
    var haut = ' cx=".36" cy=".3" r=".78"';
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('qFiole', ['#ffb86b', '#f2668a']) + lin('qTable', ['#e9c391', '#c88d56']) + lin('qMur', ['#efe9ff', '#fff3e2']) + lin('qNuit', ['#2c2360', '#4a2d72']) + lin('qBois', ['#e3a765', '#b06f35'], 1) + lin('qMetal', ['#f4f7fb', '#a9b6c8', '#e4eaf2', '#8f9db2'], 1) + lin('qPlast', ['#ff8f7a', '#e0503f'], 1) + lin('qVerre', [[0, '#ffffff', 0.75], [0.3, '#cfeaf5', 0.35], [0.8, '#bfe1f0', 0.4], [1, '#ffffff', 0.7]], 1) + lin('qLimo', ['#fff3a6', '#ffd95e']) + lin('qEau', ['#bfe8f8', '#6fbfe4']) + lin('qOr', ['#ffe98a', '#d99a14']) + lin('qSable', ['#f0d79a', '#d3ad63']) + lin('qGlace', [[0, '#f4fcff', 0.95], [1, '#b7e2f4', 0.85]])
      + [['H', '#ffffff', '#eef0f6', '#b9bfd0'], ['O', '#ff9a86', '#e8402f', '#a81f18'], ['C', '#8b8f9c', '#40434f', '#1c1e27'], ['N', '#9cbcff', '#3f6fe0', '#2344a0'], ['He', '#dffaff', '#8fdcea', '#4aa3b8'], ['Na', '#dcc4ff', '#a06ae0', '#6a37a8'], ['Cl', '#c9f7b4', '#5cc04a', '#2f8327'], ['Au', '#fff0a8', '#f0be35', '#b07c10'], ['P', '#ffb3a4', '#ee5b4c', '#b02a22'], ['Ne', '#e4e8f0', '#a3aec2', '#6c788f'], ['Bille', '#b9d4ff', '#5b8def', '#2f58b4'], ['Rep', '#ffd9a0', '#ff9a2f', '#c4650a'], ['Encre', '#b58cff', '#6a34d6', '#43199a']].map(function (q) { return rad('a' + q[0], [[0, q[1]], [0.55, q[2]], [1, q[3]]], haut); }).join('')
      + rad('qNuage', [[0, '#c9b3ff', 0.95], [0.25, '#a58af5', 0.75], [0.6, '#8f73ea', 0.35], [1, '#8f73ea', 0]]) + rad('qHalo', [[0, '#fff7cf', 0.95], [1, '#fff7cf', 0]]) + rad('qBulle', [[0, '#ffffff', 0.15], [0.75, '#ffffff', 0.35], [1, '#ffffff', 0.95]]) + rad('qGrain', [[0, '#fff'], [1, '#e8dcc4']], haut)
      + bord('zMur', '#fff1d8', '#e3dbff') + bord('zLimo', '#ffeb93', '#f8cf57') + bord('zGlace', '#e2f6ff', '#b3def3') + bord('zGlace2', '#d3f0fd', '#a2d5ef') + bord('zFond', '#2f4f92', '#1f3470') + bord('zMol', '#33457f', '#221f58') + bord('zAto', '#3a2a78', '#251a56') + bord('zIn', '#5a45b0', '#43338f') + bord('zNoy', '#4a2d72', '#2a1848') + '</defs></svg>';
  };

  /* ---------- Fiole, la petite fiole curieuse ---------- */
  D.fiole = function (h) {
    var oeil = h === 'bravo' ? t('M44 74q7 -9 14 0M76 74q7 -9 14 0', 4) : c(51, 73, 7, E) + c(83, 73, 7, E) + c(54, 70, 2.5, '#fff') + c(86, 70, 2.5, '#fff');
    return D.svg('0 0 134 134', e(67, 126, 40, 6, E, ' opacity=".13"') + '<g class="corps">' + t(h === 'bravo' ? 'M26 82Q8 68 12 48M108 82Q126 68 122 48' : 'M24 88Q8 92 10 106M110 88Q126 92 124 106', 6) + p('M54 14V38C30 45 18 62 18 82C18 108 40 124 67 124S116 108 116 82C116 62 104 45 80 38V14Z', '#eef8ff', S) + p('M22 72C34 64 48 78 67 71S100 64 112 72C122 98 98 120 67 120S12 98 22 72Z', 'url(#qFiole)') + '<g class="bulles">' + c(40, 104, 5, '#fff', ' opacity=".6"') + c(94, 100, 4, '#fff', ' opacity=".6"') + c(70, 111, 3.4, '#fff', ' opacity=".6"') + '</g>' + r(48, 5, 38, 12, 6, '#c98b52', S) + t('M36 54Q28 62 27 74', 5, '#fff', ' opacity=".9"') + c(51, 73, 12, '#fff', ' opacity=".55"') + c(83, 73, 12, '#fff', ' opacity=".55"') + oeil + e(38, 87, 6, 4, '#ff8f9f', ' opacity=".8"') + e(96, 87, 6, 4, '#ff8f9f', ' opacity=".8"') + (h === 'bravo' ? p('M57 87H77Q75 101 67 101T57 87Z', '#7b2140', S2) : h === 'ecoute' ? c(67, 92, 4.5, E) : t('M58 89q9 8 18 0', 3.6)) + '</g>', 'fiole');
  };

  /* ---------- les atomes ---------- */
  var RAY = D.RAY = { H: 13, C: 18, N: 17, O: 17 };
  D.atome = function (m, a, b, q, nu) { q = q || RAY[m] || 16; return c(a, b, q, 'url(#a' + m + ')', ' stroke="' + E + '" stroke-width="' + (q > 9 ? 2 : 1.2) + '"') + (nu || q < 10 ? '' : x(a, b + q * 0.36, n(q * 1.05), m, m === 'H' || m === 'He' || m === 'Au' ? '' : ' style="fill:#fff"')); };
  D.lien = function (a, b, a2, b2, k, l) { var d = Math.hypot(a2 - a, b2 - b) || 1, u = -(b2 - b) / d, v = (a2 - a) / d, s = '', i; l = l || 5; for (i = 0; i < k; i++) { var q = (i - (k - 1) / 2) * l * 1.7; s += t('M' + n(a + u * q) + ' ' + n(b + v * q) + 'L' + n(a2 + u * q) + ' ' + n(b2 + v * q), l + 2.4, E) + t('M' + n(a + u * q) + ' ' + n(b + v * q) + 'L' + n(a2 + u * q) + ' ' + n(b2 + v * q), l - 1, '#ffd35c'); } return s; };
  D.molecule = function (m, a, b, k, nu) { return D.pose(m.l.map(function (q) { var i = m.a[q[0]], j = m.a[q[1]]; return D.lien(i[1], i[2], j[1], j[2], q[2]); }).join('') + m.a.map(function (q) { return D.atome(q[0], q[1], q[2], 0, nu); }).join(''), a, b, k); };
  // la même molécule, atomes serrés comme ils le sont vraiment : pour les vues à la loupe
  D.serree = function (nom, a, b, w, k) { var F = { H2O: [['O', 0, 0, 9], ['H', -8, 6, 6], ['H', 8, 6, 6]], N2: [['N', -6, 0, 9], ['N', 6, 0, 9]], O2: [['O', -6, 0, 9], ['O', 6, 0, 9]], CO2: [['O', -11, 0, 9], ['O', 11, 0, 9], ['C', 0, 0, 9]], He: [['He', 0, 0, 9]], Au: [['Au', 0, 0, 13]], Na: [['Na', 0, 0, 8]], Cl: [['Cl', 0, 0, 12]] }[nom]; return '<g transform="translate(' + n(a) + ' ' + n(b) + ') rotate(' + Math.round(w || 0) + ') scale(' + (k || 1) + ')">' + F.map(function (q) { return D.atome(q[0], q[1], q[2], q[3], true); }).join('') + '</g>'; };
  D.sucre = function (a, b, k) { return D.pose(p('M-13 -6L-5 -13L5 -11L9 -2L3 6L-9 5ZM9 -2L17 -7L26 -1L23 9L13 10Z', '#fff', S2) + [[-13, -6], [-5, -13], [5, -11], [3, 6], [-9, 5], [17, -7], [26, -1], [23, 9], [13, 10]].map(function (q, i) { return c(q[0], q[1], 4, i % 3 ? 'url(#aC)' : 'url(#aO)'); }).join(''), a, b, k); };

  /* ---------- les objets à trier : dans un carré de 100, centré sur 0 ---------- */
  function cuillere(f, o) { return '<g transform="rotate(38)">' + p('M-5 -4L-4 46Q0 51 4 46L5 -4C16 -8 19 -22 15 -34C11 -46 -11 -46 -15 -34C-19 -22 -16 -8 -5 -4Z', f, S) + e(0, -25, 9, 13, '#000', ' opacity=".1"') + (o || '') + t('M-8 -34Q-4 -40 2 -40', 3, '#fff', ' opacity=".8"') + '</g>'; }
  var O = {
    cbois: function () { return cuillere('url(#qBois)', t('M-1 2V40M2 8V30', 1.6, '#8a4f1f', ' opacity=".6"')); }, cmetal: function () { return cuillere('url(#qMetal)'); }, cplast: function () { return cuillere('url(#qPlast)'); },
    bille: function () { return c(0, 4, 34, '#dff5ff', S) + p('M-26 -4C-10 -26 14 18 28 -2C22 26 -14 26 -26 -4Z', '#3fae6a', ' opacity=".85"') + p('M-20 12C-4 -6 10 30 22 14C10 34 -10 32 -20 12Z', '#ffb629', ' opacity=".85"') + e(-12, -14, 9, 5, '#fff', ' opacity=".95" transform="rotate(-35 -12 -14)"'); },
    cle: function () { return '<g transform="rotate(-35)">' + p('M-22 -16A17 17 0 1 0 -8 8L30 8V20H38V8H44V-4H-6A17 17 0 0 0 -22 -16ZM-25 -6A7 7 0 1 1 -25 8A7 7 0 1 1 -25 -6Z', 'url(#qMetal)', S + ' fill-rule="evenodd"') + '</g>'; },
    brique: function () { return p('M-36 -6L0 -20L36 -6V20L0 36L-36 20Z', '#e0503f', S) + p('M-36 -6L0 -20L36 -6L0 9Z', '#ff8f7a', S2) + t('M0 9V35', 2) + [[-16, -7], [0, -13], [16, -7], [0, -1]].map(function (q) { return e(q[0], q[1], 8, 4, '#e0503f', S2) + e(q[0], q[1] - 5, 8, 4, '#ffb0a2', S2); }).join(''); },
    pot: function () { return p('M-24 -24H24V26Q24 36 14 36H-14Q-24 36 -24 26Z', '#dff5ff', S + ' opacity=".95"') + t('M-16 -14V22', 4, '#fff', ' opacity=".9"') + r(-28, -36, 56, 14, 5, '#fff', S); },
    buche: function () { return p('M-34 -12H24V20H-34Z', '#a4622d', S) + e(24, 4, 10, 16, '#f0c78c', S) + e(24, 4, 5, 9, 'none', ' stroke="#b98246" stroke-width="2"') + t('M-26 -2H6M-20 10H0', 2.4, '#6e3d17'); },
    ballon: function () { return p('M0 -42C24 -42 32 -22 26 -4C21 10 8 18 0 22C-8 18 -21 10 -26 -4C-32 -22 -24 -42 0 -42Z', '#ff7a94', S) + p('M-5 22H5L7 28H-7Z', '#ff7a94', S2) + t('M0 28C-8 34 8 38 0 46', 2.4) + e(-11, -25, 5, 9, '#fff', ' opacity=".8" transform="rotate(25 -11 -25)"'); },
    lingot: function () { return p('M-38 24L-26 -14H26L38 24Z', 'url(#qOr)', S) + p('M-26 -14L-18 -24H34L26 -14Z', '#fff0a8', S2) + p('M26 -14L34 -24L46 12L38 24Z', '#c88a12', S2) + t('M-20 4H18', 4, '#fff6c9'); },
    air: function () { return t('M-38 -12H10C26 -12 26 -34 10 -34C2 -34 -1 -28 1 -23M-28 4H26C42 4 42 26 26 26C18 26 15 20 17 15M-36 20H-6', 7, '#5fb3d9'); },
    mer: function () { return r(-40, -34, 80, 68, 12, '#d9f2ff', S2) + p('M-38 2Q-28 -10 -18 2T2 2T22 2T38 2V24Q38 32 30 32H-30Q-38 32 -38 24Z', '#3f9fd8') + t('M-34 14Q-24 4 -14 14T6 14T26 14', 3.4, '#fff', ' opacity=".8"') + c(22, -20, 8, '#ffd35c', S2); },
    glacon: function () { return p('M-28 -16L4 -28L32 -14V16L2 32L-28 16Z', 'url(#qGlace)', S) + t('M-28 -16L2 -2L32 -14M2 -2V31', 2.4) + t('M-20 -4V8M-13 0V6', 4, '#fff'); },
    soda: function () { return c(0, 0, 36, '#ffe48a', S2) + [[-12, 10, 13], [12, -4, 16], [-10, -16, 8], [8, 20, 6]].map(function (q) { return c(q[0], q[1], q[2], 'url(#qBulle)', ' stroke="#fff" stroke-width="2"') + e(q[0] - q[2] * 0.35, q[1] - q[2] * 0.4, q[2] * 0.22, q[2] * 0.14, '#fff'); }).join(''); }
  };
  D.objet = function (id, a, b, k) { return D.pose(O[id](), a, b, k); };
  D.NOMS = { cbois: 'une cuillère en bois', cmetal: 'une cuillère en métal', cplast: 'une cuillère en plastique', bille: 'une bille', cle: 'une clé', brique: 'une brique à empiler', pot: 'un bocal vide', buche: 'une bûche', ballon: 'le gaz d’un ballon qui s’envole', lingot: 'de l’or', air: 'de l’air', mer: 'de l’eau de mer', glacon: 'un glaçon', soda: 'les bulles de la limonade' };

  /* ---------- les outils pour trier ---------- */
  var U = {
    aimant: function () { return p('M-26 22V-6C-26 -40 26 -40 26 -6V22H8V-6C8 -18 -8 -18 -8 -6V22Z', '#e2483d', S) + r(-26, 12, 18, 14, 2, '#eef2f8', S2) + r(8, 12, 18, 14, 2, '#eef2f8', S2); },
    eau: function () { return p('M-22 -20H16L22 -28V-20L18 26Q17 32 10 32H-14Q-21 32 -22 26Z', '#e4f6ff', S) + p('M-19 -4H17L15 24Q14 28 9 28H-13Q-18 28 -19 24Z', 'url(#qEau)') + t('M-22 -12C-40 -12 -40 14 -21 14', 4); },
    filtre: function () { return p('M-32 -22H32L6 12V30H-6V12Z', '#fdfdfd', S) + p('M-26 -18H26L4 9H-4Z', '#f3e8d2', S2) + t('M-14 -18L-1 7M14 -18L1 7', 1.6, '#bfae8a'); },
    soleil: function () { var s = '', i; for (i = 0; i < 8; i++) s += '<g transform="rotate(' + i * 45 + ')">' + t('M0 -25V-33', 6, '#ff9a2f') + '</g>'; return s + c(0, 0, 18, '#ffd23f', S) + t('M-6 -7Q-1 -11 4 -9', 3, '#fff'); }
  };
  D.outil = function (id, a, b, k) { return D.pose(U[id](), a, b, k); };

  // un verre d'eau vu de face, haut de 100, centré : fond du liquide au niveau v (0 à 1)
  D.verre = function (v, coul, dans) { var y = 46 - 84 * v; return p('M-42 -50L-34 48Q-33 52 -28 52H28Q33 52 34 48L42 -50Z', 'url(#qVerre)') + (v > 0.02 ? p('M' + n(-34 - (46 - y) * 0.082) + ' ' + n(y) + 'H' + n(34 + (46 - y) * 0.082) + 'L33 46Q32 48 28 48H-28Q-32 48 -33 46Z', coul || 'url(#qEau)', ' opacity=".9"') + e(0, y, 34 + (46 - y) * 0.082, 4, '#fff', ' opacity=".45"') : '') + (dans || '') + p('M-42 -50L-34 48Q-33 52 -28 52H28Q33 52 34 48L42 -50', 'none', S) + t('M-32 -36L-27 30', 4, '#fff', ' opacity=".8"'); };

  /* ---------- les images des cartes, dans un cadre de 100 × 88 ---------- */
  D.icone = function (id) {
    function balles(l, q) { return l.map(function (z) { return c(z[0], z[1], q || 9, 'url(#a' + (z[2] || 'Bille') + ')', S2); }).join(''); }
    var I = {
      matieres: function () { return D.pose(O.cbois(), -28, 2, 0.66) + D.pose(O.cmetal(), -2, 0, 0.66) + D.pose(O.cplast(), 24, 2, 0.66); },
      etats: function () { return balles([[-38, 32], [-20, 32], [-29, 17], [-11, 17], [-2, 32], [18, 30, 'Rep'], [36, 33], [28, 14]]) + balles([[-34, -26], [2, -14], [34, -30, 'Rep']]) + t('M-22 -32l10 -4M12 -22l10 -8', 3, '#e8705a'); },
      encre: function () { return D.pose(D.verre(0.82, '', p('M-4 -34C-20 -20 14 -14 -6 2C-18 14 12 16 4 30C20 14 -2 8 10 -6C20 -20 2 -24 6 -34Z', '#6a34d6', ' opacity=".85"')), 0, 0, 0.8) + p('M0 -44C6 -34 7 -31 0 -28C-7 -31 -6 -34 0 -44Z', '#6a34d6', S2); },
      separer: function () { return D.pose(U.aimant(), -16, -10, 0.8) + balles([[-34, 20], [-24, 28], [2, 22]], 4) + D.pose(U.filtre(), 24, 14, 0.7); },
      sucre: function () { return D.pose(D.verre(0.7), 0, 4, 0.76) + p('M-14 -36L4 -42L18 -34V-18L0 -11L-14 -18Z', '#fff', S) + t('M-14 -36L0 -29L18 -34M0 -29V-12', 2); },
      purs: function () { return c(-23, 0, 23, '#e6f4ff', S) + c(25, 0, 23, '#fff0dc', S) + balles([[-34, -8, 'Au'], [-18, -8, 'Au'], [-26, 6, 'Au'], [-12, 7, 'Au']], 7) + balles([[16, -9, 'O'], [32, -8, 'N'], [24, 6, 'He'], [38, 6, 'Cl']], 6); },
      construire: function () { return D.pose(D.lien(0, -8, -28, 16, 1, 7) + D.lien(0, -8, 28, 16, 1, 7) + D.atome('O', 0, -8, 24) + D.atome('H', -29, 18, 17) + D.atome('H', 29, 18, 17), 0, 0, 1); },
      reaction: function () { return t('M0 40V20M-40 20H40M-18 40H18', 5) + p('M-46 20Q-28 34 -10 20Z', '#ffd35c', S2) + p('M10 20Q28 34 46 20Z', '#ffd35c', S2) + D.serree('O2', -28, 8, 0, 0.9) + D.serree('H2O', 28, 6, 0, 1) + t('M-12 -22H10M4 -29L12 -22L4 -15', 5, '#7c5fe0'); },
      atome: function () { return c(0, 0, 42, 'url(#qNuage)') + balles([[-6, -4, 'P'], [6, -5, 'Ne'], [0, 6, 'P'], [9, 5, 'Ne'], [-9, 6, 'Ne']], 7); },
      tableau: function () { var s = '', i, j; for (i = 0; i < 6; i++) for (j = 0; j < 4; j++) if (j || i === 0 || i === 5) if (j !== 1 || i < 2 || i > 3) s += r(-45 + i * 15.4, -34 + j * 17.5, 13, 15, 3, ['#ff9a86', '#ffc970', '#b9dcf2', '#b9dcf2', '#9fdc9a', '#c9b3ff'][i], ' stroke="' + E + '" stroke-width="1.6"'); return s; },
      trou: function () { return [[-31, '#ffc970', 'Al'], [31, '#9fdc9a', 'P']].map(function (q) { return r(q[0] - 14, -34, 28, 32, 6, q[1], S2); }).join('') + r(-14, -34, 28, 32, 6, '#b9dcf2', S2) + r(17, 4, 28, 32, 6, '#9fdc9a', S2) + r(-14, 4, 28, 32, 6, '#fff', S2 + ' stroke-dasharray="4 5"') + x(0, 28, 24, '?'); },
      equilibrer: function () { return t('M0 38V-16M-20 38H20M-36 -16H36', 5) + p('M-48 8Q-32 24 -16 8Z', '#ffd35c', S2) + p('M16 8Q32 24 48 8Z', '#ffd35c', S2) + t('M-36 -16L-46 8M-32 -16L-18 8M32 -16L18 8M36 -16L46 8', 2) + x(-32, 6, 22, '2') + x(32, 6, 22, '2'); },
      noyau: function () { return balles([[-14, -14, 'P'], [4, -20, 'Ne'], [18, -8, 'P'], [-20, 4, 'Ne'], [20, 10, 'Ne'], [-8, 18, 'P'], [10, 20, 'P'], [-2, 0, 'Ne']], 13); },
      nuage: function () { var h = D.hasard(12), s = c(0, 0, 40, 'url(#qNuage)', ' opacity=".55"'), i; for (i = 0; i < 70; i++) { var w = h() * 6.28, q = -13 * Math.log(1 - h() * 0.95); s += c(Math.cos(w) * q, Math.sin(w) * q, 2.2, '#5b36c4'); } return s; },
      forme: function () { return [[1, 1], [2, 2], [3, 3]].map(function (q, j) { var s = '', i; for (i = 0; i < 2 * q[0] - 1; i++) s += r(-8 + (i - q[0] + 1) * 18, -34 + j * 24, 16, 20, 3, ['#ff9a86', '#9fdc9a', '#b9dcf2'][j], S2) + c(-3.5 + (i - q[0] + 1) * 18, -24 + j * 24, 2.8, E) + c(3.5 + (i - q[0] + 1) * 18, -24 + j * 24, 2.8, E); return s; }).join(''); },
      demivie: function () { var s = '', i; for (i = 0; i < 16; i++) s += c(-30 + (i % 4) * 14, -20 + Math.floor(i / 4) * 14, 6, [0, 3, 5, 6, 8, 11, 13, 14].indexOf(i) < 0 ? 'url(#aP)' : '#e6e0f2', S2); return s + t('M26 -20H46M26 26H46M29 -20C29 0 43 6 43 26M43 -20C43 0 29 6 29 26', 4) + p('M31 26Q36 12 41 26Z', '#ffb629'); }
    };
    return D.svg('-50 -44 100 88', I[id](), 'icone');
  };
  if (typeof module !== 'undefined') module.exports = D; else R.Dessins = D;
})(typeof window === 'undefined' ? this : window);
