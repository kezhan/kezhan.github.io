// Tous les dessins de « La course des dragons », en SVG tracé à la main : le dragon et ses cinq âges, les œufs, les nids,
// les mains, les dés, les îles volantes et le ciel. Aucune image extérieure.
(function () {
  'use strict';
  var E = '#33224a';   // l'encre
  /* quatre dragons à choisir : corps, ombre, ventre, aile, crête */
  var ROBES = {
    braise: { nom: 'Braise', c: '#f2664b', o: '#cf4636', v: '#ffd9a0', a: '#ffb03a', k: '#ffcf3f' },
    mousse: { nom: 'Mousse', c: '#5cbf6a', o: '#3d9a55', v: '#f4f0b0', a: '#a6df5b', k: '#ff9d4d' },
    azur: { nom: 'Azur', c: '#4aa8e8', o: '#2f82c7', v: '#dff5ff', a: '#7fe0e0', k: '#ffd23f' },
    prune: { nom: 'Prune', c: '#a573e0', o: '#7f4fc0', v: '#ffe0f0', a: '#ff9fce', k: '#7fe0c8' }
  };
  function p(d, f, plus) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (plus ? ' ' + plus : '') + '/>'; }
  function el(x, y, a, b, f, plus) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + f + '"' + (plus ? ' ' + plus : '') + '/>'; }
  var SANS = 'stroke="none"';
  function svg(vb, dedans, classe, plus) {
    return '<svg class="d ' + (classe || '') + '" viewBox="' + vb + '" aria-hidden="true" ' + (plus || '') + '><g stroke="' + E + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round">' + dedans + '</g></svg>';
  }

  /* ───────────── le dragon ───────────── */
  // cinq âges : [taille de la tête, du corps, des ailes, cornes, piquants, longueur de queue]
  var AGES = [null,
    { t: 1.16, c: 0.74, a: 0.5, k: 0, q: 0.72 },
    { t: 1.08, c: 0.86, a: 0.72, k: 1, q: 0.84 },
    { t: 1, c: 0.96, a: 0.95, k: 2, q: 0.95 },
    { t: 0.94, c: 1.05, a: 1.14, k: 3, q: 1.04 },
    { t: 0.92, c: 1.1, a: 1.3, k: 4, q: 1.12 }];
  function autour(x, y, s, d, plus) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')"' + (plus || '') + '>' + d + '</g>'; }
  function aile(r, loin) {
    // l'attache est en 0,0 ; l'aile monte vers l'arrière
    var f = loin ? r.o : r.a, d = 'M0 0C-10-40-34-84-76-108C-80-84-92-68-112-62C-98-48-96-34-104-18C-84-26-70-20-62-4C-50-16-34-12-22 10Z';
    return p(d, f) + p('M-4-4C-22-40-44-78-76-108M-8 0C-42-32-76-50-112-62M-12 4C-46-12-76-18-104-18', 'none', 'stroke-width="4" opacity="' + (loin ? 0.35 : 0.55) + '"')
      + (loin ? '' : p('M-16-34C-32-62-52-84-70-96', 'none', 'stroke="#fff" stroke-width="5" opacity=".55"'));
  }
  function oeil(x, y, s, humeur) {
    if (humeur === 'content') return p('M' + (x - 11 * s) + ' ' + (y + 4) + 'q' + 11 * s + ' ' + -15 * s + ' ' + 22 * s + ' 0', 'none', 'stroke-width="6"');
    return el(x, y, 11.5 * s, 14.5 * s, '#fff', 'stroke-width="4"') + el(x + 2.5, y + 1.5, 7.5 * s, 10 * s, E, SANS) + el(x + 5, y - 4, 3 * s, 3.8 * s, '#fff', SANS) + el(x, y + 6, 1.6 * s, 2 * s, '#fff', SANS);
  }
  function tete(r, g, humeur) {
    // repère : la nuque est en 0,0
    var h = '';
    if (g.k >= 3) h += p('M-14-52C-30-66-34-86-26-100C-14-90-4-76 0-60Z', '#fff3d6') + p('M-27-84l9-3M-24-73l12-4', 'none', 'stroke-width="3" opacity=".5"');
    else if (g.k) h += p('M-12-54C-22-62-26-74-22-84C-12-78-4-70 0-60Z', '#fff3d6');
    h += p('M-26-30C-46-40-60-34-68-22C-56-20-54-12-58-2C-44-10-34-6-24-4Z', r.a);                                   // oreille en nageoire
    h += p('M-34-22C-38-56-8-72 20-66C40-62 50-50 54-38C74-38 88-28 88-14C88 4 66 14 40 14C10 16-30 14-34-22Z', r.c);  // le crâne et le museau
    h += p('M22 13C10 12-6 10-16 4C6 4 40-2 86-12C88 4 66 14 40 14Z', r.v, SANS);
    h += p('M-34-22C-38-56-8-72 20-66C40-62 50-50 54-38C74-38 88-28 88-14C88 4 66 14 40 14C10 16-30 14-34-22Z');
    if (g.k >= 2) h += p('M10-66C6-82 14-96 26-102C28-90 32-78 28-62Z', '#fff3d6');
    h += p('M84-8C70 2 52 2 38-6', 'none', 'stroke-width="4.5"');
    if (humeur === 'content') h += p('M72-2C68 12 54 12 50 0Z', '#d43d51', 'stroke-width="4"');
    h += el(75, -25, 3, 3.6, E, SANS) + el(28, -6, 9, 5.5, '#ff8f8f', SANS + ' opacity=".65"');
    h += p('M-18-44C-10-56 2-60 12-60', 'none', 'stroke="#fff" stroke-width="6" opacity=".45"');
    h += oeil(24, -30, g.t > 1.05 ? 1.16 : 1, humeur);
    return h;
  }
  function dragon(robe, age, humeur, classe) {
    var r = ROBES[robe] || ROBES.braise, g = AGES[Math.max(1, Math.min(5, age))], s = g.c, i, h = '';
    var bx = 150, by = 172;                                              // le centre du corps
    function X(x) { return Math.round((bx + (x - 150) * s) * 10) / 10; } function Y(y) { return Math.round((by + (y - 172) * s) * 10) / 10; }
    var attache = [X(142), Y(140)], nuque = [X(202), Y(118)];
    // l'aile du fond
    h += autour(attache[0] + 16, attache[1] - 2, g.a, '<g class="aile loin">' + aile(r, true) + '</g>');
    // la queue
    h += '<g class="queue" style="transform-origin:' + X(110) + 'px ' + Y(180) + 'px">';
    var q = g.q, tx = X(106), ty = Y(186);
    function T(x, y) { return (tx - x * q).toFixed(1) + ' ' + (ty - y * q).toFixed(1); }
    h += p('M' + T(-20, 26) + 'C' + T(30, 34) + ' ' + T(62, 14) + ' ' + T(76, -8) + 'C' + T(82, -2) + ' ' + T(88, 4) + ' ' + T(92, 8) + 'C' + T(80, 0) + ' ' + T(50, -34) + ' ' + T(-20, -24) + 'Z', r.c);
    if (g.k >= 4) h += p('M' + T(80, -4) + 'C' + T(84, 14) + ' ' + T(78, 34) + ' ' + T(96, 46) + 'C' + T(98, 34) + ' ' + T(104, 32) + ' ' + T(110, 38) + 'C' + T(118, 20) + ' ' + T(108, -2) + ' ' + T(80, -4) + 'Z', r.k);
    else h += p('M' + T(78, -6) + 'C' + T(72, 14) + ' ' + T(82, 26) + ' ' + T(100, 30) + 'C' + T(108, 14) + ' ' + T(100, -2) + ' ' + T(78, -6) + 'Z', r.k);
    h += '</g>';
    // les pattes du fond
    h += p('M' + X(158) + ' ' + Y(204) + 'q4 26 22 24q12-2 4-14l-4-18Z', r.o);
    // les piquants du dos
    var piq = [[106, 158, 15], [124, 142, 17], [182, 124, 17], [193, 108, 15]];
    for (i = 0; i < piq.length; i++) if (g.k >= 1) { var z = piq[i], w = z[2] * (0.6 + g.k * 0.14); h += p('M' + X(z[0]) + ' ' + Y(z[1] + 8) + 'l' + -w * 0.75 + ' ' + -w + 'l' + w * 1.5 + ' ' + w * 0.34 + 'Z', r.k, 'stroke-width="4"'); }
    // le corps et le cou
    var corps = 'M' + X(88) + ' ' + Y(178) + 'C' + X(94) + ' ' + Y(148) + ' ' + X(124) + ' ' + Y(134) + ' ' + X(152) + ' ' + Y(134) + 'C' + X(172) + ' ' + Y(132) + ' ' + X(178) + ' ' + Y(116) + ' ' + X(186) + ' ' + Y(96)
      + 'L' + X(232) + ' ' + Y(108) + 'C' + X(230) + ' ' + Y(136) + ' ' + X(224) + ' ' + Y(160) + ' ' + X(212) + ' ' + Y(182) + 'C' + X(196) + ' ' + Y(210) + ' ' + X(160) + ' ' + Y(220) + ' ' + X(130) + ' ' + Y(214) + 'C' + X(104) + ' ' + Y(208) + ' ' + X(84) + ' ' + Y(196) + ' ' + X(88) + ' ' + Y(178) + 'Z';
    h += p(corps, r.c, SANS);
    h += p('M' + X(232) + ' ' + Y(108) + 'C' + X(230) + ' ' + Y(136) + ' ' + X(224) + ' ' + Y(160) + ' ' + X(212) + ' ' + Y(182) + 'C' + X(196) + ' ' + Y(210) + ' ' + X(160) + ' ' + Y(220) + ' ' + X(130) + ' ' + Y(214) + 'C' + X(160) + ' ' + Y(204) + ' ' + X(200) + ' ' + Y(176) + ' ' + X(206) + ' ' + Y(102) + 'Z', r.v, SANS);
    [[150, 211, 158, 201], [176, 203, 176, 188], [198, 186, 192, 172], [213, 164, 202, 152], [222, 140, 207, 131]].forEach(function (l) { h += p('M' + X(l[0]) + ' ' + Y(l[1]) + 'L' + X(l[2]) + ' ' + Y(l[3]), 'none', 'stroke="' + r.o + '" stroke-width="3.5" opacity=".45"'); });
    h += p(corps);
    // les taches du flanc
    if (g.k >= 2) h += el(X(118), Y(176), 7 * s, 5.5 * s, r.o, SANS + ' opacity=".55"') + el(X(134), Y(190), 5 * s, 4 * s, r.o, SANS + ' opacity=".55"') + el(X(134), Y(164), 4.5 * s, 3.6 * s, r.o, SANS + ' opacity=".55"');
    // la patte arrière et le petit bras
    h += p('M' + X(104) + ' ' + Y(188) + 'C' + X(100) + ' ' + Y(212) + ' ' + X(108) + ' ' + Y(234) + ' ' + X(126) + ' ' + Y(238) + 'C' + X(142) + ' ' + Y(240) + ' ' + X(142) + ' ' + Y(228) + ' ' + X(132) + ' ' + Y(224) + 'C' + X(144) + ' ' + Y(214) + ' ' + X(146) + ' ' + Y(196) + ' ' + X(136) + ' ' + Y(186), r.c);
    h += p('M' + X(120) + ' ' + Y(236) + 'l1 -6M' + X(129) + ' ' + Y(237) + 'l-1 -6', 'none', 'stroke-width="3.5"');
    h += p('M' + X(188) + ' ' + Y(164) + 'C' + X(196) + ' ' + Y(178) + ' ' + X(210) + ' ' + Y(186) + ' ' + X(224) + ' ' + Y(180) + 'C' + X(232) + ' ' + Y(174) + ' ' + X(226) + ' ' + Y(166) + ' ' + X(216) + ' ' + Y(168) + 'C' + X(210) + ' ' + Y(164) + ' ' + X(208) + ' ' + Y(158) + ' ' + X(206) + ' ' + Y(152), r.c);
    // un collier d'or pour le plus grand
    if (g.k === 4) h += p('M' + X(181) + ' ' + Y(112) + 'C' + X(196) + ' ' + Y(126) + ' ' + X(214) + ' ' + Y(130) + ' ' + X(230) + ' ' + Y(126), 'none', 'stroke-width="13"') + p('M' + X(181) + ' ' + Y(112) + 'C' + X(196) + ' ' + Y(126) + ' ' + X(214) + ' ' + Y(130) + ' ' + X(230) + ' ' + Y(126), 'none', 'stroke="#ffd23f" stroke-width="7"') + el(X(214), Y(134), 8, 9, '#7fe0e0', 'stroke-width="4"');
    // la tête, puis l'aile de devant
    h += autour(nuque[0], nuque[1] - 4, g.t, '<g class="tete">' + tete(r, g, humeur) + '</g>');
    h += autour(attache[0], attache[1] + 8, g.a, '<g class="aile pres">' + aile(r, false) + '</g>');
    return svg(g.k > 2 ? '-46 -14 376 268' : '-24 -14 354 268', h, 'dragon age' + age + ' ' + (classe || ''));
  }

  /* ───────────── œufs, perles, boîtes ───────────── */
  var OEUFS = { a: ['#ff8a6b', '#e8604a', '#ffd9a0'], b: ['#58c4e8', '#2f97c9', '#dff5ff'], c: ['#b78bea', '#8a5bcb', '#ffe0f0'], d: ['#ffd23f', '#eaa81c', '#fff6cf'] };
  function oeuf(c) {
    var o = OEUFS[c] || OEUFS.a;
    return svg('0 0 80 96', p('M40 5C60 5 75 36 75 58C75 78 60 91 40 91C20 91 5 78 5 58C5 36 20 5 40 5Z', o[0], SANS) + p('M74 50C78 76 62 91 40 91C28 91 17 87 11 78C34 86 62 80 74 50Z', o[1], SANS)
      + el(28, 60, 8, 7, o[2], SANS) + el(52, 45, 7, 6, o[2], SANS) + el(53, 72, 5, 4.5, o[2], SANS) + el(35, 31, 4.5, 4, o[2], SANS)
      + p('M17 45C20 32 25 22 31 17', 'none', 'stroke="#fff" stroke-width="6" opacity=".75"') + p('M40 5C60 5 75 36 75 58C75 78 60 91 40 91C20 91 5 78 5 58C5 36 20 5 40 5Z'), 'oeuf');
  }
  function perle(c) {
    var o = OEUFS[c] || OEUFS.d;
    return svg('0 0 80 96', '<circle cx="40" cy="48" r="35" fill="' + o[0] + '" stroke="none"/>' + p('M74 42C78 66 62 83 40 83C28 83 17 79 11 70C34 78 62 72 74 42Z', o[1], SANS) + el(28, 34, 9, 6, '#fff', SANS + ' opacity=".8" transform="rotate(-35 28 34)"') + '<circle cx="40" cy="48" r="35" fill="none"/>', 'oeuf perle');
  }
  function boiteDix(c) {   // une boîte pleine : dix œufs bien rangés
    var o = OEUFS[c] || OEUFS.a, h = '<rect x="4" y="4" width="152" height="72" rx="12" fill="#c98b52"/><rect x="4" y="4" width="152" height="60" rx="12" fill="#e5b277"/>', i;
    for (i = 0; i < 10; i++) { var x = 22 + (i % 5) * 29, y = 21 + (i > 4 ? 27 : 0); h += el(x, y, 10, 12, o[0], 'stroke-width="3"') + el(x - 3, y - 4, 2.6, 3.4, '#fff', SANS + ' opacity=".8"'); }
    return svg('0 0 160 80', h, 'boite');
  }
  function oeufQuiEclot(robe) {
    var r = ROBES[robe] || ROBES.braise;
    return svg('0 0 80 96', p('M40 5C60 5 75 36 75 58C75 78 60 91 40 91C20 91 5 78 5 58C5 36 20 5 40 5Z', r.c, SANS) + p('M74 50C78 76 62 91 40 91C28 91 17 87 11 78C34 86 62 80 74 50Z', r.o, SANS)
      + p('M8 46L20 54L30 44L42 56L54 45L64 55L73 47', 'none', 'stroke="' + r.v + '" stroke-width="8"') + el(26, 72, 6, 5, r.a, SANS) + el(48, 74, 7, 6, r.a, SANS) + el(40, 28, 6, 5, r.a, SANS)
      + p('M17 40C20 30 25 22 31 17', 'none', 'stroke="#fff" stroke-width="6" opacity=".7"') + p('M40 5C60 5 75 36 75 58C75 78 60 91 40 91C20 91 5 78 5 58C5 36 20 5 40 5Z'), 'oeuf');
  }
  function nid() {
    var h = p('M8 40C8 92 60 112 150 112C240 112 292 92 292 40C250 62 50 62 8 40Z', '#b87b45'), i;
    h += p('M8 40C50 62 250 62 292 40C290 60 280 76 262 88C200 104 96 104 38 88C20 76 10 60 8 40Z', '#d79a5c', SANS);
    var brins = ['M20 62C70 84 150 88 200 78', 'M60 98C120 74 210 78 270 66', 'M34 78C90 96 170 102 240 92', 'M100 60C160 72 230 70 282 54', 'M14 50C50 70 90 74 130 74'];
    for (i = 0; i < brins.length; i++) h += p(brins[i], 'none', 'stroke="' + (i % 2 ? '#8a5428' : '#f0c184') + '" stroke-width="5"');
    h += p('M4 52L-6 44M14 76L0 80M296 54L306 44M284 80L298 86M250 100L262 108M46 98L36 108', 'none', 'stroke="#8a5428"') + p('M8 40C8 92 60 112 150 112C240 112 292 92 292 40');
    return '<svg class="nid" viewBox="-8 30 316 86" preserveAspectRatio="none" aria-hidden="true"><g stroke="' + E + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round">' + h + '</g></svg>';
  }

  function aileOuverte() {
    return '<svg class="voilure" viewBox="0 0 100 100" preserveAspectRatio="none" aria-hidden="true"><path d="M97 8C70 -2 25 0 3 14C5 40 5 70 2 96C14 80 26 80 35 95C44 80 57 80 66 95C75 80 88 80 97 92Z" fill="#ffd3e6" stroke="' + E + '" stroke-width="4.5" stroke-linejoin="round" vector-effect="non-scaling-stroke"/><path d="M97 8C80 30 72 60 66 95M97 8C66 26 44 56 35 95M97 8C60 14 25 40 2 96" fill="none" stroke="#e79bbf" stroke-width="3.5" vector-effect="non-scaling-stroke"/></svg>';
  }

  /* ───────────── dés et mains ───────────── */
  var POINTS = { 1: [[50, 50]], 2: [[28, 28], [72, 72]], 3: [[26, 26], [50, 50], [74, 74]], 4: [[28, 28], [72, 28], [28, 72], [72, 72]], 5: [[27, 27], [73, 27], [50, 50], [27, 73], [73, 73]], 6: [[29, 24], [71, 24], [29, 50], [71, 50], [29, 76], [71, 76]] };
  function de(n, couleur) {
    var h = '<rect x="5" y="9" width="90" height="88" rx="20" fill="' + E + '" stroke="none"/><rect x="5" y="5" width="90" height="86" rx="20" fill="' + (couleur || '#fffaf0') + '"/>';
    POINTS[n].forEach(function (q) { h += el(q[0], q[1] * 0.94 + 1, 8.6, 8.6, E, SANS); });
    return svg('0 0 100 100', h, 'de');
  }
  // une main gauche (pouce à droite) ou droite (pouce à gauche), vue de la paume, n doigts levés ; le pouce se lève en premier, comme on compte en France
  function main1(n, droite) {
    var peau = '#f6c39a', ombre = '#e3a277', h = '', i;
    var doigts = [[70, 46, 15], [49, 36, 15], [28, 44, 14.5], [9, 58, 13.5]];   // index, majeur, annulaire, auriculaire : x, sommet, largeur
    for (i = 0; i < 4; i++) {
      var d = doigts[i], leve = n > i + 1, y = leve ? d[1] - 26 : 78, w = d[2];
      h += '<rect x="' + d[0] + '" y="' + y + '" width="' + w * 1.35 + '" height="' + (126 - y) + '" rx="' + w * 0.67 + '" fill="' + peau + '"/>';
      if (leve) h += p('M' + (d[0] + 5) + ' ' + (y + 22) + 'h' + (w * 1.35 - 10), 'none', 'stroke="' + ombre + '" stroke-width="3"');
    }
    if (n > 0) h += p('M78 118C92 108 100 92 110 82C118 74 130 82 126 94C120 112 108 134 92 146Z', peau);
    h += p('M9 96C9 90 90 90 90 96C94 120 96 138 84 154C76 164 24 164 16 154C8 140 8 118 9 96Z', peau, SANS) + p('M9 98C8 118 8 140 16 154C24 164 76 164 84 154C90 146 93 138 93 128', 'none');
    if (n < 5) for (i = 0; i < 4; i++) if (n <= i + 1) { var f = doigts[i]; h += '<rect x="' + f[0] + '" y="82" width="' + f[2] * 1.35 + '" height="34" rx="9" fill="' + peau + '" stroke-width="4"/>'; }
    if (n === 0) h += '<rect x="44" y="106" width="50" height="21" rx="10" fill="' + peau + '" stroke-width="4"/>';
    h += p('M22 146C38 152 58 150 72 142', 'none', 'stroke="' + ombre + '" stroke-width="3"') + p('M18 164H82V184H18Z', '#58c4e8');
    return '<g transform="' + (droite ? 'translate(268 0) scale(-1 1)' : 'translate(0 0)') + '">' + h + '</g>';
  }
  function mains(n) {
    if (n <= 5) return svg('-2 2 136 186', main1(n, false), 'main');
    return svg('-2 2 272 186', main1(5, false) + main1(n - 5, true), 'main deux');
  }

  /* ───────────── petits signes ───────────── */
  function etoile(pleine) { return svg('0 0 100 100', p('M50 6L63 36L95 39L71 61L78 93L50 76L22 93L29 61L5 39L37 36Z', pleine === false ? '#d9d3e6' : '#ffd23f') + (pleine === false ? '' : p('M37 42L46 40L51 26', 'none', 'stroke="#fff" stroke-width="6" opacity=".8"')), 'etoile'); }
  function cadenas() { return svg('0 0 100 100', p('M30 48V32C30 6 70 6 70 32V48', 'none', 'stroke-width="9"') + '<rect x="18" y="46" width="64" height="46" rx="11" fill="#d9d3e6"/>' + el(50, 66, 6, 6, E, SANS) + p('M50 68V78', 'none', 'stroke-width="6"')); }

  /* ───────────── îles volantes de la carte ───────────── */
  var HERBES = ['#8fd36a', '#7fd0a8', '#ffc46b', '#c6a5f0', '#ff9fae'];
  function ile(i, icone) {
    var f = HERBES[i % HERBES.length];
    var h = p('M18 78C30 112 52 124 66 150C74 164 88 164 96 150C108 126 134 114 144 78Z', '#b98a5e') + p('M44 88C52 110 62 118 68 134M112 90C106 108 100 112 96 126M80 92V120', 'none', 'stroke="#8a5f3a" stroke-width="5"')
      + p('M8 74C8 58 44 50 80 50C118 50 154 58 154 74C154 90 128 94 118 92C110 104 98 100 92 94C82 102 70 102 64 94C54 102 40 100 38 92C22 92 8 88 8 74Z', f) + el(80, 68, 56, 10, '#fff', SANS + ' opacity=".28"');
    return '<svg class="d ile" viewBox="0 0 162 168" aria-hidden="true"><g stroke="' + E + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round">' + h + '</g><svg x="36" y="0" width="90" height="76" viewBox="0 0 90 76" overflow="visible">' + (ICONES[icone] || '') + '</svg></svg>';
  }
  function niche(x, y, w, h, vb, d) { return '<svg x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" viewBox="' + vb + '" overflow="visible">' + d + '</svg>'; }
  function brut(s) { return s.replace(/^<svg[^>]*>/, '').replace(/<\/svg>$/, ''); }
  function mini(c, x, y, h) { return niche(x, y, h * 80 / 96, h, '0 0 80 96', brut(oeuf(c))); }
  function miniP(c, x, y, h) { return niche(x, y, h * 80 / 96, h, '0 0 80 96', brut(perle(c))); }
  function txt(t, x, y, s, f) { return '<text x="' + x + '" y="' + y + '" font-size="' + s + '" text-anchor="middle" fill="' + (f || '#fffaf0') + '" stroke="' + E + '" stroke-width="7" paint-order="stroke" stroke-linejoin="round" font-family="Baloo 2, sans-serif" font-weight="800">' + t + '</text>'; }
  var ICONES = {
    compter: mini('a', -2, 24, 44) + mini('d', 28, 14, 52) + mini('b', 60, 26, 42),
    coup: niche(12, 4, 66, 66, '0 0 100 100', brut(de(5))),
    plus: mini('a', 0, 18, 52) + txt('+1', 64, 58, 40, '#8fe38a'),
    moins: mini('b', 0, 18, 52) + txt('−1', 64, 58, 40, '#ff9d8a'),
    comparer: mini('a', -6, 32, 38) + mini('c', 30, 32, 38) + mini('c', 60, 32, 38) + mini('c', 45, 2, 38),
    reunir: mini('a', -4, 20, 48) + txt('+', 45, 60, 40) + mini('b', 54, 20, 48),
    partager: miniP('d', 2, 0, 38) + miniP('d', 2, 34, 38) + miniP('d', 56, 0, 38) + miniP('d', 56, 34, 38) + '<path d="M45 0V74" stroke="' + E + '" stroke-width="5" stroke-dasharray="7 9" stroke-linecap="round"/>',
    piste: '<g stroke="' + E + '" stroke-width="5">' + el(6, 62, 15, 9, '#fffaf0') + el(45, 62, 15, 9, '#fffaf0') + el(84, 62, 15, 9, '#ffd23f') + p('M8 46C16 18 34 18 42 44M48 44C56 18 74 18 82 44', 'none', 'stroke-linecap="round"') + '</g>',
    mains: niche(-4, -4, 100, 74, '-2 2 272 186', brut(mains(7))),
    dix: niche(-10, 10, 110, 58, '0 0 160 80', brut(boiteDix('a'))),
    double: mini('c', 4, 20, 50) + mini('c', 44, 20, 50) + txt('×2', 45, 24, 26, '#ffd23f'),
    presque: mini('c', -8, 28, 42) + mini('c', 24, 28, 42) + mini('d', 60, 8, 46),
    passer: txt('8', 14, 60, 42, '#ff9d8a') + txt('+', 42, 56, 32) + txt('5', 70, 60, 42, '#7fd8f5'),
    trois: mini('a', -8, 28, 42) + mini('b', 27, 6, 42) + mini('a', 62, 28, 42),
    reculer: '<g stroke="' + E + '" stroke-width="6" stroke-linecap="round" stroke-linejoin="round" fill="none"><path d="M-8 64H98M4 56V72M46 56V72M88 56V72"/><path d="M86 48C78 14 56 14 48 46M44 46C36 14 14 14 6 46" stroke="#fff"/><path d="M6 46L2 32M6 46L18 38" stroke="#fff"/></g>',
    avancer: '<g stroke="' + E + '" stroke-width="6" stroke-linecap="round" stroke-linejoin="round" fill="none"><path d="M-8 64H98M4 56V72M46 56V72M88 56V72"/><path d="M4 48C12 14 34 14 42 46M46 46C54 14 76 14 84 46" stroke="#ffd23f"/><path d="M84 46L88 32M84 46L72 38" stroke="#ffd23f"/></g>',
    neuf: txt('+9', 45, 60, 54, '#ffd23f'),
    dizaines: niche(-4, -2, 84, 44, '0 0 160 80', brut(boiteDix('b'))) + niche(10, 30, 84, 44, '0 0 160 80', brut(boiteDix('b'))),
    probleme: '<g stroke="' + E + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"><path d="M10 6H70C82 6 82 20 74 20V70H14C4 70 4 56 14 56V14C14 8 12 6 10 6Z" fill="#fffaf0"/><path d="M26 24H60M26 36H62M26 48H50" fill="none" stroke-width="4"/></g>',
    vol: '<g stroke="' + E + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"><path d="M20 72V8" fill="none"/><path d="M20 10C40 0 52 22 80 10V44C52 56 40 34 20 44Z" fill="#ff7a5c"/><path d="M49 13V45" fill="none" stroke="#fffaf0" stroke-width="8"/></g>'
  };

  /* ───────────── le ciel : trois couches qui défilent à des vitesses différentes ───────────── */
  function nuage(x, y, s, o) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')" opacity="' + (o || 1) + '"><path d="M0 40C-34 40-38 6-8 4C-6-26 38-34 52-8C72-24 104-8 98 12C126 12 126 40 100 40Z" fill="#fff"/><path d="M0 40C-24 40-32 24-26 14C-8 34 80 34 118 22C120 34 112 40 100 40Z" fill="#d9c8ef" opacity=".7"/></g>'; }
  function ilot(x, y, s, f, arbre) {
    return '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><path d="M-84 0C-60 40-34 44-16 78C-8 92 8 92 16 78C36 44 62 40 84 0Z" fill="#8d6aa8"/><path d="M-40 14C-26 40-14 46-4 70M34 14C26 32 18 38 12 54" stroke="#6d4d8a" stroke-width="7" fill="none" stroke-linecap="round"/><path d="M-94 -2C-94-20-46-26 0-26S94-20 94-2S60 16 44 12C30 26 6 22-2 14C-18 26-40 22-46 12C-70 18-94 14-94-2Z" fill="' + f + '"/><path d="M-78-6C-60-18-20-20 8-20" stroke="#fff" stroke-width="7" opacity=".45" fill="none" stroke-linecap="round"/>'
      + (arbre === 1 ? '<path d="M-30-20V-62" stroke="#7a4f3a" stroke-width="11" stroke-linecap="round"/><circle cx="-30" cy="-84" r="32" fill="#ff9fae"/><circle cx="-8" cy="-68" r="22" fill="#ff8a9e"/><circle cx="-42" cy="-96" r="10" fill="#ffc4cd"/>'
        : arbre === 2 ? '<path d="M20-20L46-92L72-20Z" fill="#3f8f8a"/><path d="M-10-20L14-70L36-20Z" fill="#4fae9c"/>'
        : arbre === 3 ? '<path d="M-36-20V-74H-20V-64H-8V-74H8V-64H20V-74H36V-20Z" fill="#f3e3f0"/><path d="M-12-20V-38C-12-52 12-52 12-38V-20Z" fill="#7a5a9c"/><path d="M0-74V-108L30-98L0-88" fill="#ff7a5c" stroke="#7a5a9c" stroke-width="4"/>' : '') + '</g>';
  }
  function couche(n) {
    var h = '';
    if (n === 0) {
      h = '<path d="M0 560C120 470 240 520 360 440C470 380 560 500 700 470C840 440 900 360 1040 420C1180 480 1260 420 1400 470C1560 520 1640 400 1800 430C1960 460 2080 380 2200 450C2300 500 2360 520 2400 560V800H0Z" fill="#8f7fd0" opacity=".55"/><path d="M0 640C200 560 380 640 560 580C760 520 900 640 1100 600C1300 560 1500 640 1700 590C1900 550 2150 660 2400 640V800H0Z" fill="#a987d6" opacity=".6"/>';
    } else if (n === 1) {
      h = ilot(330, 400, 0.8, '#9be08a', 2) + ilot(980, 300, 0.62, '#ffd27a', 1) + ilot(1540, 430, 0.9, '#8adfc0', 3) + ilot(2120, 330, 0.7, '#ffb1c0', 1) + nuage(640, 210, 0.9, 0.9) + nuage(1260, 150, 1.1, 0.85) + nuage(1850, 230, 0.8, 0.9) + nuage(90, 160, 0.9, 0.85) + nuage(2240, 110, 0.7, 0.8);
    } else {
      h = '<path d="M0 720C160 660 260 700 420 690C560 680 640 640 800 670C980 700 1080 730 1240 700C1420 660 1560 700 1720 700C1900 700 2020 650 2180 680C2280 700 2340 720 2400 720V800H0Z" fill="#5fbf8f"/><path d="M0 750C220 710 420 770 640 740C880 710 1080 780 1300 750C1540 720 1760 780 2000 750C2180 730 2300 750 2400 750V800H0Z" fill="#3f9f7c"/>';
      [[140, 690], [520, 680], [930, 690], [1380, 684], [1800, 698], [2230, 690]].forEach(function (a, i) { h += '<path d="M' + a[0] + ' ' + (a[1] + 20) + 'v-34" stroke="#6d4a52" stroke-width="9" stroke-linecap="round"/><circle cx="' + a[0] + '" cy="' + (a[1] - 34) + '" r="' + (24 + i % 3 * 5) + '" fill="' + ['#ff9fae', '#ffd27a', '#8adfa0'][i % 3] + '"/><circle cx="' + (a[0] - 8) + '" cy="' + (a[1] - 44) + '" r="8" fill="#fff" opacity=".45"/>'; });
      h += nuage(300, 560, 0.7, 0.55) + nuage(1120, 580, 0.8, 0.5) + nuage(1980, 560, 0.7, 0.55);
    }
    return '<svg viewBox="0 0 2400 800" aria-hidden="true">' + h + '</svg>';
  }
  function couches() { return '<div class="couche c0">' + couche(0) + '</div><div class="couche c1">' + couche(1) + '</div><div class="couche c2">' + couche(2) + '</div>'; }

  var api = { ROBES: ROBES, dragon: dragon, oeuf: oeuf, perle: perle, boiteDix: boiteDix, oeufQuiEclot: oeufQuiEclot, nid: nid, aileOuverte: aileOuverte, de: de, mains: mains, etoile: etoile, cadenas: cadenas, ile: ile, icones: Object.keys(ICONES), ilot: ilot, couches: couches };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else window.Dessins = api;
})();
