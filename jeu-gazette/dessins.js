/* Les dessins de la gazette, en SVG : Plume la pie, la page du journal, les trésors, les bêtes de la mare, la lampe, le village. Les traits de base (D.p, D.c, D.axe, D.enfant, D.de…) viennent de ../jeu-foire/dessins.js.
 * Chaque scène tient dans 360 × 300 ; le bureau continue autour. Un graphique est toujours à l'échelle, sauf quand l'affaire est justement de le démasquer. */
(function (R) {
  'use strict';
  var D = R.Dessins || require('../jeu-foire/dessins.js'), p = D.p, t = D.t, c = D.c, e = D.e, r = D.r, x = D.x, n = D.n, a = D.a, E = D.E, S = D.S, S2 = D.S2, base = D.defs;
  D.TONS = ['#3f9d6b', '#e58a1f', '#d8463c', '#7a5bd0', '#2279b8'];
  var TROIS = D.TROIS = ['#e2453c', '#2f7fd8', '#f4b52a'], ENCRE = D.ENCRE = '#26304f';
  D.defs = function () {
    function lin(id, u, v) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="' + u + '"/><stop offset="1" stop-color="' + v + '"/></linearGradient>'; }
    return base() + '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('gBureau', '#c98a55', '#a86a3c') + lin('gPage', '#fffefa', '#fbf1dc') + lin('gCorps', '#3b4a7d', '#1c2442') + lin('gAile', '#4fb0d8', '#23589f') + lin('gFeutre', '#c9804a', '#8f5228') + lin('gEau', '#8ed6ee', '#4ba6d2')
      + '<radialGradient id="gAllume" cx=".5" cy=".45" r=".6"><stop offset="0" stop-color="#fffbe0"/><stop offset=".55" stop-color="#ffd94d"/><stop offset="1" stop-color="#ff9d2e"/></radialGradient><radialGradient id="gEteint" cx=".4" cy=".35" r=".7"><stop offset="0" stop-color="#8a96b5"/><stop offset="1" stop-color="#4a5676"/></radialGradient></defs></svg>';
  };

  /* ---------- Plume, la pie reporter : elle ramasse tout ce qui brille, et surtout les nombres ---------- */
  D.plume = function (h) {
    var bravo = h === 'bravo', cherche = h === 'cherche';
    function oeil(X) { return bravo ? t('M' + (X - 8) + '-20Q' + X + '-31 ' + (X + 8) + '-20', 4) : e(X, -22, 9.5, 11, '#fff', S2) + c(X + (cherche ? 3 : 1), -22 + (cherche ? -3 : 2), 5.2, E) + c(X + 3, -26, 1.8, '#fff'); }
    return D.svg('-84 -76 168 146', e(0, 66, 46, 5, 'rgba(31,42,77,.2)')
      + p('M18 30L74 58Q82 66 70 66L14 56Z', 'url(#gAile)', S) + t('M34 42L68 61', 3, '#9fdcf0') + t('M-13 56V65M-19 65H-7M13 56V65M7 65H19', 4.5, '#e58a1f')
      + e(0, 26, 35, 35, 'url(#gCorps)', S) + p('M-24 20Q0-6 24 20Q27 56 0 59Q-27 56-24 20Z', '#fff')
      + (bravo ? p('M-30 14Q-70 0-72-34Q-46-22-26 4Z', 'url(#gAile)', S) + p('M30 14Q70 0 72-34Q46-22 26 4Z', 'url(#gAile)', S) + t('M-60-18Q-46-8-34 6M60-18Q46-8 34 6', 3, '#9fdcf0')
        : p('M-32 10Q-54 26-40 52Q-24 44-22 16Z', 'url(#gAile)', S) + a(-8, 38, '<g transform="rotate(-9)">' + r(-17, -13, 32, 27, 3, '#fff7dc', S2) + t('M-11-5H9M-11 1H9M-11 7H2', 2.2, '#8d99bb') + '</g>') + p('M32 10Q56 ' + (cherche ? '0 50-26Q34-18 24 6Z' : '22 42 50Q24 46 20 22Z'), 'url(#gAile)', S) + a(cherche ? 50 : 26, cherche ? -26 : 36, '<g transform="rotate(' + (cherche ? 20 : -38) + ')">' + r(-3.5, -22, 7, 26, 1, D.OR, S2) + p('M-3.500 4L0 13L3.500 4Z', '#ffe0c2', S2) + '</g>'))
      + c(0, -18, 31, 'url(#gCorps)', S) + p('M-26-8Q-22-36 0-26Q22-36 26-8Q18 11 0 12Q-18 11-26-8Z', '#fff') + oeil(-12.500) + oeil(12.500) + e(-23, -7, 5, 3.4, '#ff9d8a', ' opacity=".8"') + e(23, -7, 5, 3.4, '#ff9d8a', ' opacity=".8"')
      + (bravo ? p('M-9-12L0 10L9-12Q0-18-9-12Z', '#8c2430', S2) + p('M-10-12Q0-22 10-12L0-6Z', D.OR, S2) : p('M-9-11Q0-20 9-11L0 5Z', D.OR, S2))
      + '<g transform="rotate(-5 0 -40)">' + e(0, -42, 40, 8, 'url(#gFeutre)', S) + p('M-25-44Q-27-72-10-68Q0-62 10-68Q27-72 25-44Q0-36-25-44Z', 'url(#gFeutre)', S) + p('M-25-50Q0-42 25-50L25-44Q0-36-25-44Z', E) + '<g transform="rotate(14 16 -56)">' + r(9, -68, 15, 21, 2, '#fffdf2', S2) + t('M12.500-62H20.500M12.500-57H20.500', 1.8, '#d8463c') + '</g></g>', 'plume');
  };

  /* ---------- le bureau et la page du journal ---------- */
  function trombone(X, Y, q) { return '<g transform="translate(' + X + ' ' + Y + ') rotate(' + q + ')">' + t('M-4 10V-8a4 4 0 0 1 8 0V8a6 6 0 0 1-12 0V-6', 2.4, '#dfe6f2') + '</g>'; }
  function crayon(X, Y, q, f) { return '<g transform="translate(' + X + ' ' + Y + ') rotate(' + q + ')">' + r(-60, -6, 100, 13, 2, f, S2) + t('M-58 .5H38', 2, '#fff', ' opacity=".5"') + r(-72, -6, 13, 13, 4, '#f49bb0', S2) + p('M40-6L62 .5L40 7Z', '#ffe0c2', S2) + p('M54-2L62 .5L54 3Z', E) + '</g>'; }
  D.fond = function () {
    var i, s = r(-600, -500, 1560, 1700, 0, 'url(#gBureau)'); for (i = -4; i < 13; i++) s += t('M-600 ' + (i * 92 - 20) + 'H960', 2.4, '#8a5230', ' opacity=".5"') + t('M' + (-500 + (i * 373 % 700)) + ' ' + (i * 92 + 20) + 'q60 -9 130 0t120 0M' + (100 + (i * 211 % 500)) + ' ' + (i * 92 + 44) + 'q50 7 110 0', 2, '#e3ac78', ' opacity=".55"');
    return s + a(54, -78, c(3, 5, 40, 'rgba(60,30,10,.25)') + c(0, 0, 38, '#fff', S) + c(0, 0, 29, '#6b3a1c', S2) + e(-6, -7, 12, 6, '#8f5a33') + p('M34-14q24 -4 22 14t-24 14', 'none', S)) + crayon(248, -62, -14, D.OR) + trombone(160, -44, 40) + trombone(-60, 60, 20) + crayon(-120, 190, 74, '#5bb58a') + crayon(470, 110, 98, '#e2453c') + trombone(430, 260, -30)
      + crayon(96, 352, 8, '#4a9be0') + a(286, 366, '<g transform="rotate(-10)">' + r(-42, -30, 88, 66, 5, 'rgba(60,30,10,.25)') + r(-46, -34, 88, 66, 5, '#fff', S2) + r(-40, -28, 76, 46, 2, '#a9dff5') + p('M-40 18Q-20-10 0 6T36-2V18Z', '#7cc35a') + c(20, -14, 7, D.OR) + '</g>') + trombone(196, 380, 70);
  };
  // la page : un bandeau, la zone de travail (y de 40 à 256), et la manchette, qui dit le nombre du moment
  D.page = function (lire, ton) {
    return D.fond() + '<g transform="rotate(1.800 180 150)">' + r(14, 12, 338, 286, 4, '#efe2c4', S2) + '</g>' + r(13, 11, 340, 288, 4, 'rgba(60,30,10,.25)') + r(8, 5, 344, 289, 4, 'url(#gPage)', S2) + p('M8 9a4 4 0 0 1 4-4H348a4 4 0 0 1 4 4V31H8Z', ton || '#d8463c', S2) + x(180, 25, 19, 'La gazette des chiffres', ' fill="#fff"') + t('M22 18H62M298 18H338', 2, '#fff', ' opacity=".7"') + t('M22 23H62M298 23H338', 1.4, '#fff', ' opacity=".7"') + t('M16 36H344', 1.2) + r(16, 262, 328, 26, 4, ENCRE) + x(180, 281, 17, lire, ' fill="#fff"');
  };

  /* ---------- les trésors : trois sortes, trois couleurs ---------- */
  D.tresor = function (X, Y, k, o) {
    var f = o.f || TROIS[o.c], s = o.s === 0 ? p('M0 15Q-20 4-11-11Q-4-15 0-18Q4-15 11-11Q20 4 0 15Z', f, S2) + t('M0 20V-10M0 6L-8-1M0 6L8-1M0-2L-6-8M0-2L6-8', 1.8, 'rgba(255,255,255,.85)')
      : o.s === 1 ? c(0, 0, 16, f, S2) + c(0, 0, 11, 'none', ' stroke="rgba(255,255,255,.7)" stroke-width="2"') + [[-4, -4], [4, -4], [-4, 4], [4, 4]].map(function (q) { return c(q[0], q[1], 2.2, E); }).join('')
        : p('M0 15Q-6 15-7 10Q-20 0-16-8Q-12-17 0-17Q12-17 16-8Q20 0 7 10Q6 15 0 15Z', f, S2) + t('M0 10V-15M-3 10L-10-13M3 10L10-13M-5 9L-15-6M5 9L15-6', 1.7, 'rgba(255,255,255,.85)');
    return a(X, Y, s, k);
  };
  /* ---------- la mare ---------- */
  D.BETES = [
    function () { return p('M-22 6Q-24-6-10-6H4Q2-24 14-24Q26-24 24-12Q22-6 20 0Q18 14 0 14Q-18 14-22 6Z', '#f7c93e', S2) + p('M24-17L36-13L24-9Z', '#ec7a2b', S2) + c(17, -16, 2.6, E) + p('M-10 2Q0-4 8 3Q0 10-10 2Z', '#e2a51e', S2) + t('M-32 15q8-5 16 0t16 0t16 0t16 0', 3, '#fff'); },
    function () { return e(0, 5, 20, 12, '#69b84d', S2) + c(-9, -9, 7, '#69b84d', S2) + c(9, -9, 7, '#69b84d', S2) + c(-9, -10, 3.6, '#fff') + c(9, -10, 3.6, '#fff') + c(-8, -10, 2.2, E) + c(10, -10, 2.2, E) + t('M-9 5Q0 12 9 5', 2.4) + t('M-18 12Q-30 8-26 18H-12M18 12Q30 8 26 18H12', 4, '#4d9a35'); },
    function () { return e(-13, -8, 15, 6, 'rgba(190,232,250,.95)', S2 + ' transform="rotate(24 -13 -8)"') + e(15, -10, 15, 6, 'rgba(190,232,250,.95)', S2 + ' transform="rotate(-24 15 -10)"') + e(-11, 3, 13, 5, 'rgba(222,243,252,.95)', S2 + ' transform="rotate(-12 -11 3)"') + e(13, 2, 13, 5, 'rgba(222,243,252,.95)', S2 + ' transform="rotate(12 13 2)"') + t('M0 0V24', 7) + t('M0 0V24', 3.6, '#e2453c') + c(0, -6, 7, '#e2453c', S2) + c(-3, -9, 2.6, '#fff', S2) + c(3, -9, 2.6, '#fff', S2); }
  ];
  D.bete = function (X, Y, i, k) { return a(X, Y, D.BETES[i](), k || 1); };
  // les bâtons du reporter : quatre debout, le cinquième en travers
  D.batons = function (X, Y, nb) { var s = '', i; for (i = 0; i < nb; i++) { var g = Math.floor(i / 5) * 34, j = i % 5; s += j < 4 ? 'M' + n(X + g + j * 6.5) + ' ' + (Y - 11) + 'v22' : 'M' + n(X + g - 4) + ' ' + (Y + 8) + 'l27 -16'; } return s ? t(s, 3, ENCRE) : ''; };
  D.lampe = function (X, Y, etat) { return a(X, Y, (etat === 'allume' ? c(0, 0, 74, 'rgba(255,217,77,.35)') : '') + p('M-26 40H26L22 62H-22Z', '#8d99bb', S) + t('M-23 48H23', 3) + c(0, 0, 50, 'url(#' + (etat === 'allume' ? 'gAllume' : 'gEteint') + ')', S) + e(-17, -20, 13, 8, '#fff', ' opacity=".55" transform="rotate(-35 -17 -20)"') + (etat === 'allume' ? t('M0-62V-72M44-44L51-51M-44-44L-51-51M62 0H72M-62 0H-72', 6, '#ff9d2e') : etat === 'attend' ? c(-14, 0, 4, '#fff') + c(0, 0, 4, '#fff') + c(14, 0, 4, '#fff') : '')); };
  D.montre = function (X, Y, q, dedans) { return a(X, Y, r(-6, -q - 15, 12, 12, 3, '#8d99bb', S2) + c(0, 0, q + 5, D.OR, S) + c(0, 0, q - 3, '#fff', S2) + dedans); };
  D.jus = function (X, Y, k, f, trait) { var l = ' stroke="' + E + '" stroke-width="' + n((trait || 2.4) / k) + '" stroke-linejoin="round"'; return a(X, Y, r(0, 0, 40, 40, 3, f, l) + r(5, 13, 30, 19, 3, '#fff') + c(20, 22.500, 7, '#ff9d2e', l) + p('M20 16Q24 10 29 12Q27 17 20 16Z', '#69b84d') + r(0, 0, 40, 7, 2, '#fff', l), k); };
  D.soulier = function (X, Y, k, f) { return a(X, Y, p('M-20-14H-4Q0-4 14-2Q24 0 24 8H-20Z', f, S2) + r(-22, 8, 47, 6, 3, '#fff', S2) + t('M-4-9L2-12M1-4L7-7', 2.4, '#fff'), k); };
  D.maison = function (X, Y, k, f) { return a(X, Y, r(-15, -16, 30, 22, 2, '#fff3dc', S2) + p('M-20-14L0-32L20-14Z', f, S2) + r(-4, -8, 9, 14, 1, '#8d4c1c', S2), k); };
  D.livre = function (X, Y, k) { return a(X, Y, p('M0-10Q-12-18-24-13V11Q-12 6 0 13Q12 6 24 11V-13Q12-18 0-10Z', '#fff', S2) + t('M0-10V13M-18-6Q-12-8-5-4M-18 1Q-12-1-5 3M18-6Q12-8 5-4M18 1Q12-1 5 3', 2, '#8d99bb'), k); };

  /* ---------- les images des cartes, 100 × 80 ---------- */
  var B = function (l, X0, w, Y, f) { return l.map(function (h, i) { return r(X0 + i * w, Y - h, w - 4, h, 2, f[i % f.length], S2); }).join('') + t('M' + (X0 - 6) + ' ' + Y + 'H' + (X0 + l.length * w + 2), 2.6); };
  var ICONES = {
    tri: function () { return D.tresor(24, 26, 1.15, { c: 0, s: 0 }) + D.tresor(66, 22, 1.05, { c: 1, s: 1 }) + D.tresor(46, 57, 1.15, { c: 2, s: 2 }) + D.tresor(82, 58, 0.9, { c: 0, s: 1 }); },
    mare: function () { return r(4, 46, 92, 28, 14, 'url(#gEau)', S2) + D.bete(32, 44, 0, 0.95) + D.bete(74, 58, 1, 0.72) + D.bete(76, 20, 2, 0.8); },
    secondes: function () { return D.montre(50, 44, 27, t('M0 0V-15M0 0L10 7', 4) + c(0, 0, 3, '#d8463c')); },
    reflexe: function () { return '<g transform="translate(42 38) scale(.46)">' + D.lampe(0, 0, 'allume') + '</g>' + p('M62 78V56Q62 50 67 50Q71 50 71 55V62L86 65Q91 67 90 72L88 78Z', '#ffe0c2', S2); },
    viser: function () { return t('M8 40H92', 5) + t('M8 30V50M92 30V50', 4) + [42, 49, 55, 62].map(function (X, i) { return c(X, 40 + (i % 2 ? 3 : -3), 4.5, '#e58a1f', S2); }).join('') + p('M50 26l-7-13h14Z', '#d8463c', S2) + t('M38 62H66M38 57V67M66 57V67', 3, '#3f9d6b'); },
    axe: function () { return B([56, 24], 26, 30, 66, [TROIS[0], TROIS[1]]) + p('M12 62l7-6l-7-5l7-6V10', 'none', S2) + p('M4 74q8-8 16 0t16 0t16 0t16 0t16 0t16 0', 'none', ' stroke="#d8463c" stroke-width="3" stroke-dasharray="6 4"'); },
    image: function () { return D.jus(8, 44, 0.75, TROIS[1]) + D.jus(42, 14, 1.4, TROIS[0]); },
    morceau: function () { return t('M6 66L18 46L30 58L44 36L56 48L70 22L82 32L94 10', 4, '#2279b8') + r(15, 32, 20, 36, 3, 'rgba(255,196,69,.35)', S) + t('M24 68V76', 5); },
    des: function () { return D.de(20, 22, 0.75, 6, -10) + t('M10 74H94', 2.6) + t('M10 56H94', 2.4, '#d8463c', ' stroke-dasharray="6 5"') + t('M12 70L19 40L26 66L34 46L43 61L53 53L64 58L78 55L94 56', 3.6, '#7a5bd0'); },
    planche: function () { return t('M8 12L92 22', 3) + [0, 1, 2, 3].map(function (i) { return [0, 1, 2, 3, 4].map(function (j) { return c(16 + j * 16 + (i % 2) * 8, 20 + j * 2 + i * 7, 2, E); }).join(''); }).join('') + B([3, 7, 14, 24, 17], 14, 16, 76, [D.OR]); },
    sondage: function () { return D.maison(26, 36, 0.95, TROIS[0]) + D.maison(70, 32, 0.95, TROIS[1]) + [[18, 1], [38, 4], [58, 7], [78, 2]].map(function (q) { return D.tete(q[0], 60, 8.500, q[1]); }).join('') + p('M40 4h22a4 4 0 0 1 4 4v8a4 4 0 0 1-4 4h-8l-5 7v-7h-9a4 4 0 0 1-4-4V8a4 4 0 0 1 4-4Z', '#fff', S2) + x(51, 17, 14, '?'); },
    chaussures: function () { return D.soulier(28, 48, 1.05, TROIS[0]) + D.livre(72, 40, 0.9) + x(51, 28, 22, '?') + t('M22 70H80', 3, E, ' stroke-dasharray="3 6"'); }
  };
  D.icone = function (id) { return D.svg('0 0 100 80', ICONES[id](), 'icone'); }; D.aIcone = function (id) { return !!ICONES[id]; };
  R.Dessins = D; if (typeof module !== 'undefined') module.exports = D;
})(typeof window !== 'undefined' ? window : globalThis);
