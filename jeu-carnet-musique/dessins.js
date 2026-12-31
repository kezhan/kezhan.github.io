/* Les dessins du carnet, en SVG : Tempo le métronome, la chambre de musique, les instruments, la portée, les gestes. Rien à télécharger. */
(function (R) {
  'use strict';
  var M = R.Musique || (typeof require === 'function' ? require('./musique.js') : null), E = '#2d2433';
  function p(d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }
  function t(d, l, c, o) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + l + '" stroke-linecap="round" stroke-linejoin="round"' + (o || '') + '/>'; }
  function c(x, y, r, f, o) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (o || '') + '/>'; }
  function e(x, y, a, b, f, o) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + f + '"' + (o || '') + '/>'; }
  function r(x, y, l, h, q, f, o) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="' + q + '" fill="' + f + '"' + (o || '') + '/>'; }
  function svg(b, s, k) { return '<svg viewBox="' + b + '" class="' + (k || '') + '" aria-hidden="true" focusable="false">' + s + '</svg>'; }

  function defs() {
    function lin(id, a, b, x) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (x ? 1 : 0) + '" y2="' + (x ? 0 : 1) + '"><stop offset="0" stop-color="' + a + '"/><stop offset="1" stop-color="' + b + '"/></linearGradient>'; }
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('mBois', '#e59a4f', '#b9652a') + lin('mBoisF', '#a9571f', '#7c3c14') + lin('mOr', '#ffe08a', '#e2a01f') + lin('mCiel', '#2b3f78', '#f3a27e') + lin('mRouge', '#d9603a', '#9c3417', 1) + lin('mTube', '#f7fbff', '#aebccc') + lin('mNoir', '#5a5468', '#26212f', 1)
      + '<radialGradient id="mLampe"><stop offset="0" stop-color="#ffe9a8" stop-opacity=".85"/><stop offset="1" stop-color="#ffe9a8" stop-opacity="0"/></radialGradient></defs></svg>';
  }

  /* ---------- Tempo ---------- */
  // humeur : content, chante, ecoute, bravo, pense. La tige (class « tige ») tourne autour de (0, -118).
  function tempo(humeur) {
    var h = humeur || 'content', bouche = { content: t('M-15-52Q0-38 15-52', 5), chante: e(0, -46, 10, 12, '#7d2434') + e(0, -40, 6, 5, '#ff8d8d'), ecoute: t('M-8-46Q0-42 8-46', 5), bravo: p('M-18-56Q0-22 18-56Z', '#7d2434') + e(0, -44, 8, 5, '#ff8d8d'), pense: t('M-10-45Q2-52 12-46', 5) }[h];
    var yeux = h === 'bravo' ? t('M-34-76Q-26-88-18-76M18-76Q26-88 34-76', 5.5) : '<g class="yeux">' + [-26, 26].map(function (x) { return e(x, -78, 13, 15, '#fff', ' stroke="' + E + '" stroke-width="3.5"') + c(x + (h === 'pense' ? 5 : 2), -78 + (h === 'pense' ? -6 : 2), 7, E) + c(x + 4, -82, 2.6, '#fff'); }).join('') + '</g>';
    var g = { content: 'M-68-66Q-92-54-88-30', chante: 'M-66-72Q-96-88-100-112', ecoute: 'M-64-76Q-86-92-58-104', bravo: 'M-66-72Q-98-92-98-122', pense: 'M-68-66Q-92-54-88-30' }[h], d = { content: 'M68-66Q92-54 88-30', chante: 'M66-72Q96-88 100-112', ecoute: 'M64-60Q90-50 86-28', bravo: 'M66-72Q98-92 98-122', pense: 'M66-62Q74-34 26-32' }[h];
    return svg('-118 -272 236 284', e(0, 4, 82, 8, 'rgba(30,16,30,.25)')
      + '<g class="tige"><path d="M0-118V-256" stroke="#cfd6e2" stroke-width="7" stroke-linecap="round"/><path d="M0-118V-256" stroke="' + E + '" stroke-width="12" stroke-linecap="round" opacity=".16"/>' + p('M-20-226H20L13-196H-13Z', 'url(#mOr)', ' stroke="' + E + '" stroke-width="4.5" stroke-linejoin="round"') + '</g>'
      + '<g class="corps">' + t(g, 11) + t(g, 5, '#e59a4f') + t(d, 11) + t(d, 5, '#e59a4f')
      + r(-54, -10, 26, 14, 7, '#7c3c14', ' stroke="' + E + '" stroke-width="4"') + r(28, -10, 26, 14, 7, '#7c3c14', ' stroke="' + E + '" stroke-width="4"')
      + p('M-36-148Q-34-156-26-156H26Q34-156 36-148L74-16Q76-4 64-4H-64Q-76-4-74-16Z', 'url(#mBois)', ' stroke="' + E + '" stroke-width="5" stroke-linejoin="round"') + p('M-24-142H24L30-118H-30Z', '#7c3c14') + c(0, -118, 6, 'url(#mOr)', ' stroke="' + E + '" stroke-width="3"')
      + t('M-60-22H60', 3, '#8b4516') + t('M-52-34Q-44-70-34-108M50-30Q44-66 36-98', 2.4, '#c9752f') + yeux + bouche + e(-44, -58, 8, 5, '#f07b5a', ' opacity=".7"') + e(44, -58, 8, 5, '#f07b5a', ' opacity=".7"') + '</g>', 'tempo');
  }

  /* ---------- la chambre de musique ---------- */
  function chambre() {
    var livres = ['#d95f43', '#f0b440', '#4e9aa6', '#f7e9cf', '#7c5aa6', '#5aa66e'].map(function (k, i) { return r(i * 15, -50 - (i * 7) % 16, 12, 50 + (i * 7) % 16, 2, k); }).join('');
    return svg('0 0 900 320', r(0, 0, 900, 320, 0, '#2f6e6a') + Array.from({ length: 19 }, function (x, i) { return r(i * 50 - 10, 0, 22, 320, 0, '#34766f'); }).join('')
      + '<g transform="translate(120 34)">' + r(-12, -12, 214, 194, 14, '#f3dcb4') + r(0, 0, 190, 170, 6, 'url(#mCiel)') + c(142, 44, 17, '#fff3c9') + c(134, 39, 15, '#46518a') + [[28, 30], [62, 54], [88, 22], [40, 76]].map(function (s) { return c(s[0], s[1], 2.4, '#fff3c9', ' class="etoile"'); }).join('') + p('M0 132Q46 96 98 126T190 112V170H0Z', '#35507a') + p('M0 150Q60 124 120 148T190 142V170H0Z', '#263c63') + t('M95 0V170M0 85H190', 7, '#f3dcb4') + '</g>'
      + '<g transform="translate(560 120)">' + r(-20, 0, 210, 12, 4, '#a9571f') + '<g transform="translate(0 0)">' + livres + '</g>' + '<g transform="translate(140 0)">' + p('M-20-32H20L14 0H-14Z', '#d95f43') + t('M0-32Q-4-62-26-72M0-32Q2-70 20-84M0-32Q14-52 34-54', 5, '#4d8f57') + e(-28, -74, 11, 7, '#6bb873') + e(22, -87, 8, 11, '#6bb873') + e(37, -55, 11, 7, '#6bb873') + '</g></g>'
      + c(812, 92, 150, 'url(#mLampe)', ' class="halo"') + t('M812 0V52', 5, '#24413f') + p('M776 92Q780 52 812 52Q844 52 848 92Z', '#f0b440') + e(812, 92, 36, 8, '#fff3c9')
      + r(0, 262, 900, 58, 0, '#b9743c') + r(0, 262, 900, 8, 0, '#d49355') + t('M0 292H900M120 270V292M420 292V320M640 270V292M250 292V320M800 292V320', 2, '#9a5c2c'), 'chambre').replace('<svg ', '<svg preserveAspectRatio="xMidYMax slice" ');
  }

  /* ---------- les instruments, dans un carré de 100 ---------- */
  var S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"';
  function archet(k, coul) {      // violon, alto, violoncelle : la même famille, de plus en plus grand
    return '<g transform="translate(46 96) rotate(' + (k > 1 ? 0 : 14) + ') scale(' + k + ')">' + (k > 1 ? t('M0-4V2', 4) : '') + p('M-15-4Q-21-20-13-27Q-9-31-14-38Q-15-50 0-50Q15-50 14-38Q9-31 13-27Q21-20 15-4Q0 2-15-4Z', coul, S) + r(-3.6, -80, 7.2, 46, 2, '#33242c') + p('M-4-78Q-7-90 1-90Q8-88 4-78Z', '#a9571f', S) + t('M-5-16V-24M5-16V-24', 2) + p('M-5-10H5L3-20H-3Z', '#33242c') + t('M-2-22V-76M2-22V-76', 0.8, '#f7e9cf') + '</g>' + t('M82 92L70 12', 3.4, '#8b4516') + t('M86 90L74 14', 1.6, '#f7e9cf');
  }
  function gratte(k, coul, n) { var i, s = ''; for (i = 0; i < n; i++) s += 'M' + (-2.6 + i * 5.2 / (n - 1)) + '-14V-84'; return '<g transform="translate(50 97) rotate(20) scale(' + k + ')">' + p('M0 0Q-24 0-23-19Q-22-28-15-32Q-20-38-15-47Q-10-54 0-54Q10-54 15-47Q20-38 15-32Q22-28 23-19Q24 0 0 0Z', coul, S) + c(0, -34, 7, '#5a2c12') + r(-4, -84, 8, 46, 1.5, '#5a2c12') + r(-6, -96, 12, 15, 3, '#a9571f', S) + r(-9, -15, 18, 4, 2, '#5a2c12') + t(s, 0.8, '#fff6dc') + '</g>'; }
  var ICONES = {
    piano: r(8, 30, 84, 46, 6, '#33242c') + r(12, 44, 76, 34, 3, '#fff', S) + [1, 2, 3, 4, 5, 6].map(function (i) { return t('M' + (12 + i * 10.86) + ' 44V78', 2); }).join('') + [0, 1, 3, 4, 5].map(function (i) { return r(19.5 + i * 10.86, 44, 6.6, 20, 1.5, E); }).join('') + r(12, 38, 76, 5, 2, '#d95f43'),
    violon: archet(0.92, 'url(#mRouge)'), alto: archet(1, '#b5561f'), violoncelle: archet(1.06, '#8f3d1a'), guitare: gratte(0.98, '#f0b45c', 6), ukulele: gratte(0.8, '#5fb3a1', 4),
    flute: '<g transform="rotate(-24 50 50)">' + r(2, 44, 96, 11, 5, 'url(#mTube)', S) + r(12, 40, 13, 8, 4, '#dfe7f0', S) + [40, 50, 60, 70, 82].map(function (x) { return c(x, 47, 4.4, '#f7fbff', ' stroke="' + E + '" stroke-width="2.2"'); }).join('') + t('M31 43V56', 2.5) + '</g>',
    bec: '<g transform="rotate(28 50 50)">' + p('M44 6H56L59 26H41Z', '#f7e9cf', S) + r(41, 26, 18, 60, 5, '#f7e9cf', S) + p('M40 84H60L62 95H38Z', '#e6cfa3', S) + r(46, 17, 8, 5, 1, E) + [36, 45, 54, 63, 72, 80].map(function (y) { return c(50, y, 2.7, E); }).join('') + '</g>',
    clarinette: '<g transform="rotate(28 50 50)">' + p('M46 2H54L56 18H44Z', '#26212f', S) + r(43, 17, 14, 62, 3, 'url(#mNoir)', S) + p('M42 78H58L67 97H33Z', 'url(#mNoir)', S) + t('M42 30H58M42 54H58M42 78H58', 3, '#dfe7f0') + [37, 45, 62, 70].map(function (y) { return c(50, y, 3.4, '#dfe7f0'); }).join('') + '</g>',
    saxophone: p('M30 12Q46 6 50 18L57 66Q58 77 66 74Q73 71 70 52L63 40H92L85 54Q88 95 62 94Q42 93 40 70L36 24Q32 20 26 22Z', 'url(#mOr)', S) + r(16, 12, 16, 8, 3, E) + [34, 46, 58, 70].map(function (y, i) { return c(46 + i * 2, y, 4, '#fff6dc', ' stroke="' + E + '" stroke-width="2"'); }).join(''),
    trompette: t('M10 44H70', 11) + t('M10 44H70', 6, '#f2b933') + t('M34 44Q22 44 22 56T34 68H58Q70 68 70 56T58 44', 9) + t('M34 44Q22 44 22 56T34 68H58Q70 68 70 56T58 44', 4.5, '#f2b933') + p('M68 38Q82 38 92 24V64Q82 50 68 50Z', 'url(#mOr)', S) + r(4, 38, 7, 12, 3, '#dfe7f0', S) + [38, 47, 56].map(function (x) { return r(x - 3, 32, 6, 36, 2, '#dfe7f0', ' stroke="' + E + '" stroke-width="2"') + c(x, 30, 4, '#fff', ' stroke="' + E + '" stroke-width="2"'); }).join(''),
    batterie: t('M20 14L52 42M82 10L56 42', 5) + t('M20 14L52 42M82 10L56 42', 2, '#f0c37e') + p('M14 46V78Q50 98 86 78V46Z', '#d95f43', S) + t('M14 50L32 86L50 60L68 86L86 50', 3, '#f7e9cf') + e(50, 46, 36, 13, '#fff6e4', S),
    voix: c(46, 54, 32, '#f3c6a0', S) + p('M14 50Q12 18 46 18Q80 18 78 50Q66 40 60 32Q44 44 14 50Z', '#6b3a22', S) + e(46, 70, 9, 10, '#7d2434') + t('M32 54Q36 49 40 54M52 54Q56 49 60 54', 3) + t('M84 40V20L95 16V34', 3) + e(80.500, 41, 4.500, 3.500, E) + e(91.500, 35, 4.500, 3.500, E),
    autre: c(50, 54, 34, '#f0b440', S) + c(50, 54, 25, '#fff6e4', S) + [0, 72, 144, 216, 288].map(function (a) { return '<g transform="rotate(' + a + ' 50 54)">' + r(44, 18, 12, 8, 4, '#dfe7f0', ' stroke="' + E + '" stroke-width="2.5"') + '</g>'; }).join('') + t('M46 64V42L58 39V60', 3.4) + e(42.500, 65, 4.500, 3.500, E) + e(54.500, 61, 4.500, 3.500, E)
  };
  function instrument(id) { return svg('0 0 100 100', ICONES[id] || ICONES.autre, 'instrument'); }

  var SIGNES = {      // les points à travailler et les outils, dans un carré de 48
    notes: e(16, 36, 8, 6, E, ' transform="rotate(-20 16 36)"') + t('M23 33V8L38 14', 4), rythme: t('M12 26L22 12M20 32L34 14M30 36L40 22', 7, '#e0663f') + t('M8 10L4 6M22 6V2M40 10L44 6', 3), son: t('M24 6V14M24 34V42M6 24H14M34 24H42M12 12L17 17M31 31L36 36M36 12L31 17M17 31L12 36', 4, '#e2a01f') + c(24, 24, 6, '#e2a01f'),
    lent: p('M4 38H40Q46 38 45 30L42 24', '', ' stroke="' + E + '" stroke-width="4" stroke-linecap="round"') + c(22, 26, 13, '#f0b440', S) + t('M22 26Q25 20 28 26Q28 34 20 33Q13 31 14 23', 3) + t('M43 24L46 16M40 24L38 16', 3), corps: c(24, 10, 6, '#e0663f', S) + t('M24 18V32M12 22Q24 16 36 22M24 32L16 44M24 32L32 44', 5), suite: t('M4 24H38M28 12L42 24L28 36', 6, '#3f8d86'),
    nuances: t('M6 24L42 8M6 24L42 40', 5, '#7c5aa6'), coeur: p('M24 42Q2 26 6 14Q14 2 24 14Q34 2 42 14Q46 26 24 42Z', '#dc4b55', S), oreille: t('M14 20Q14 6 26 6Q38 8 36 22Q34 30 28 34Q26 44 18 42Q12 40 14 34M20 20Q20 12 27 13Q32 16 28 23Q24 24 24 30', 4), diapason: t('M16 6V20Q16 28 24 28Q32 28 32 20V6M24 28V44', 5, '#4a6fa5'),
    metronome: p('M17 8H31L40 42H8Z', '#e59a4f', S) + t('M24 34L36 10', 4), micro: r(17, 4, 14, 24, 7, '#dc4b55', S) + t('M10 22Q10 34 24 34Q38 34 38 22M24 34V44M16 44H32', 4), cours: r(8, 6, 32, 36, 4, '#fff', S) + t('M15 16H33M15 24H33M15 32H26', 3, '#3f8d86'), question: t('M15 16Q16 6 25 7Q35 9 32 19Q30 24 24 27V32', 6, '#7c5aa6') + c(24, 41, 3.8, '#7c5aa6'),
    soleil: c(24, 24, 10, '#f0b440', S) + t('M24 4V8M24 40V44M4 24H8M40 24H44M10 10L13 13M35 35L38 38M38 10L35 13M13 35L10 38', 4, '#e2a01f'), chanson: t('M14 36V12L36 6V30', 4) + e(9, 37, 6, 5, E) + e(31, 31, 6, 5, E)
  };
  function signe(id) { return svg('0 0 48 48', SIGNES[id] || '', 'signe'); }

  /* ---------- la portée ---------- */
  var CLE = {
    sol: ['M-4.6 20.6C-6 27 3.4 29.4 3.2 22L-.6-33C-2-44.5 6.4-49 7.2-39.6C8-30-1.6-24.6-7.6-15.4C-14.6-4.6-10.2 10.2 1 10.2C10.6 10.2 12.2-4.2 4-7.6C-3.2-10.6-8.6-2.6-4.4 2.2', c(-3.6, 20.4, 2.9, E), 2],
    fa: ['M0 .5C-1.5-7 4-9.6 8-9C14.6-8 15.6-1 14 5C12 13 6 19-3 23.5', c(1.4, 0.6, 3, E) + c(20, -5, 1.7, E) + c(20, 5, 1.7, E), 6],
    ut: ['M3-20V20M8 0C11-1 12-5 12-8C13-4 22-4 21-12C20-21 11-21 10-15M8 0C11 1 12 5 12 8C13 4 22 4 21 12C20 21 11 21 10 15', r(-5, -20, 5, 40, 0, E), 4]
  };
  function alteration(a, x, y, g) { return '<path class="alteration" transform="translate(' + x + ' ' + y + ') scale(' + g / 10 + ')" d="' + (a === '#' ? 'M-2.4-11V12M2.4-12V11M-5.4-3L5.4-6.4M-5.4 6.4L5.4 3' : 'M-3-18V7.4M-3-1.5C1-6 6-4 4.6 0C3.4 3.4-.4 5.6-3 7.4') + '"/>'; }
  // o : cle, notes [{ id, cl, sous }], L largeur, g interligne, haut et bas : marges en interlignes, sansCle
  function portee(o) {
    var g = o.g || 20, L = o.L || 420, yb = ((o.haut || 3) + 4) * g, H = yb + (o.bas || 3) * g, i, s = '', y = function (q) { return yb - q * g / 2; }, k = CLE[o.cle], x0 = o.sansCle ? g : 3.6 * g, n = o.notes.length, pas = (L - x0 - g) / Math.max(1, n);
    for (i = 0; i < 5; i++) s += '<path class="ligne" d="M4 ' + (yb - i * g) + 'H' + (L - 4) + '"/>';
    if (!o.sansCle) s += '<g class="cle" transform="translate(' + 1.5 * g + ' ' + y(k[2]) + ') scale(' + g / 10 + ')"><path d="' + k[0] + '"/>' + k[1] + '</g>';
    o.notes.forEach(function (z, j) {
      var x = x0 + pas * (j + 0.5), a = typeof z.id === 'object' ? z.id : M.note(z.id), q = z.place === undefined ? M.place(a.n, o.cle) : z.place, yy = y(q), h = q < 4, b, sx = x + (h ? 0.56 : -0.56) * g; s += '<g class="note ' + (z.cl || '') + '" data-j="' + j + '">';
      for (b = -2; b >= q; b -= 2) s += '<path class="ligne" d="M' + (x - g) + ' ' + y(b) + 'h' + 2 * g + '"/>'; for (b = 10; b <= q; b += 2) s += '<path class="ligne" d="M' + (x - g) + ' ' + y(b) + 'h' + 2 * g + '"/>';
      if (!z.sansHampe) s += '<path class="hampe" stroke-width="' + 0.14 * g + '" d="M' + sx + ' ' + yy + 'V' + (yy + (h ? -3.2 : 3.2) * g) + '"/>'; s += '<ellipse class="tete" cx="' + x + '" cy="' + yy + '" rx="' + 0.64 * g + '" ry="' + 0.46 * g + '" transform="rotate(-20 ' + x + ' ' + yy + ')"/>';
      if (a && a.alt) s += alteration(a.alt, x - 1.35 * g, yy, g); if (z.sous) s += '<text x="' + x + '" y="' + (H - 0.35 * g) + '" font-size="' + (o.t || 0.95 * g) + '">' + z.sous + '</text>'; s += '</g>';
    });
    return svg('0 0 ' + L + ' ' + H, s, 'portee');
  }
  // les sept jours, posés sur la portée comme sept notes
  // du lundi au dimanche, dans la langue de la page
  function initiales() { var L = typeof window !== 'undefined' && window.Langues; if (!L || !L.active) return ['L', 'M', 'M', 'J', 'V', 'S', 'D']; return [1, 2, 3, 4, 5, 6, 7].map(function (j) { return new Date(2024, 0, j, 12).toLocaleDateString(L.langue, { weekday: 'narrow' }); }); }
  function semaine(faits, aujourdhui) { return portee({ cle: 'sol', sansCle: true, L: 420, g: 13, haut: 1.4, bas: 2.6, t: 17, notes: initiales().map(function (l, i) { return { id: {}, place: i + 1, sous: l, cl: (faits[i] ? 'fait' : 'vide') + (i === aujourdhui ? ' ici' : '') }; }) }); }

  /* ---------- le geste du chef ---------- */
  function point(xy) { return [100 + 66 * xy[0], 92 + 62 * xy[1]]; }
  function geste(n) {
    var l = M.GESTES[n].map(point), s = '', i; for (i = 0; i < n; i++) { var a = l[(i + n - 1) % n], b = l[i], m = [(a[0] + b[0]) / 2 + (b[1] - a[1]) * 0.12, (a[1] + b[1]) / 2 - (b[0] - a[0]) * 0.12]; s += '<path class="trait" d="M' + a.join(' ') + 'Q' + m.join(' ') + ' ' + b.join(' ') + '"/>'; }
    return svg('0 0 200 190', s + l.map(function (q, k) { return '<g class="temps" data-k="' + k + '">' + c(q[0], q[1], 19, '#fff', ' stroke="' + E + '" stroke-width="3"') + '<text x="' + q[0] + '" y="' + (q[1] + 7.5) + '">' + (k + 1) + '</text></g>'; }).join('') + '<g id="main" transform="translate(' + main(n, n - 0.45).join(' ') + ')"><circle r="13" fill="#f0b440" stroke="' + E + '" stroke-width="3"/><path d="M0-7L2.200-2.300L7-2L3.300 1.300L4.500 6L0 3.400L-4.500 6L-3.300 1.300L-7-2L-2.200-2.300Z" fill="#fff"/></g>', 'geste');
  }
  function main(n, temps) {      // la main arrive sur le temps, puis repart en douceur
    var l = M.GESTES[n].map(point), k = Math.floor(temps), f = temps - k, u = f < 0.18 ? 0 : (f - 0.18) / 0.82; u = u * u * (3 - 2 * u); var a = l[((k % n) + n) % n], b = l[(((k + 1) % n) + n) % n], q = 1 - u, m = [(a[0] + b[0]) / 2 + (b[1] - a[1]) * 0.12, (a[1] + b[1]) / 2 - (b[0] - a[0]) * 0.12];
    return [q * q * a[0] + 2 * q * u * m[0] + u * u * b[0], q * q * a[1] + 2 * q * u * m[1] + u * u * b[1]];
  }
  // quatre temps à frapper : noires, deux croches, soupir
  function rythme(l) {
    return svg('0 0 400 110', l.map(function (x, i) { var a = 50 + i * 100, s = '<g class="coup" data-i="' + i + '">' + r(a - 44, 6, 88, 98, 18, '#fff8ea'); if (x === 0) s += '<path transform="translate(' + a + ' 56) scale(2.2)" fill="' + E + '" d="M-2.4-13.6L3.6-5.2C-.2-2.4-.6 1.6 4.2 6.6C-.8 4.8-4.6 7.6-.6 13.4C-7.4 10.4-7.8 3.2-2.6 2.2L-5.4-2.4C-1.4-5.4-.6-8.6-4-12.4Z"/>';
      else if (x === 1) s += e(a - 6, 82, 12, 9, E, ' transform="rotate(-20 ' + (a - 6) + ' 82)"') + t('M' + (a + 4.5) + ' 79V24', 4); else s += e(a - 26, 82, 11, 8, E, ' transform="rotate(-20 ' + (a - 26) + ' 82)"') + e(a + 14, 82, 11, 8, E, ' transform="rotate(-20 ' + (a + 14) + ' 82)"') + t('M' + (a - 16.500) + ' 79V28M' + (a + 23.500) + ' 79V28', 4) + p('M' + (a - 18.500) + ' 24H' + (a + 25.500) + 'V34H' + (a - 18.500) + 'Z', E); return s + '</g>'; }).join(''), 'rythme');
  }
  var D = { defs: defs, tempo: tempo, chambre: chambre, instrument: instrument, signe: signe, portee: portee, semaine: semaine, geste: geste, main: main, rythme: rythme, ICONES: ICONES, SIGNES: SIGNES };
  if (typeof module === 'object' && module.exports) module.exports = D; else R.Dessins = D;
})(this);
