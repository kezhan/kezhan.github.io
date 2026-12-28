/* Les cordes du monde : les dessins, tous en SVG, faits pour ce jeu. D.instrument(id) : l'instrument, debout, vu de face (200 x 260). D.tenue(id) : quelqu'un qui en joue (240 x 280), vu du public : sa main gauche est donc à droite de l'image. */
(function (racine) {
  'use strict';
  var D = {}, I = {};
  function t(d, c, l, f, p) { return '<path d="' + d + '" fill="' + (f || 'none') + '" stroke="' + (c || 'none') + '" stroke-width="' + (l === undefined ? 1 : l) + '" stroke-linecap="round" stroke-linejoin="round"' + (p || '') + '/>'; }
  function r(x, y, l, h, f, c, w, a) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="' + (a || 0) + '" fill="' + f + '"' + (c ? ' stroke="' + c + '" stroke-width="' + (w || 1) + '"' : '') + '/>'; }
  function o(x, y, a, b, f, c, w) { return '<ellipse cx="' + n2(x) + '" cy="' + n2(y) + '" rx="' + a + '" ry="' + b + '" fill="' + f + '"' + (c ? ' stroke="' + c + '" stroke-width="' + (w || 1) + '"' : '') + '/>'; }
  function n2(x) { return Math.round(x * 100) / 100; }
  function g(s, tr) { return '<g transform="' + tr + '">' + s + '</g>'; }
  function fois(n, f) { var s = '', i; for (i = 0; i < n; i++) s += f(i); return s; }
  // une forme symétrique autour de x = 100 : [x, y] pour partir, puis [x, y] pour une droite ou [c1x, c1y, c2x, c2y, x, y] pour une courbe
  function sym(l) {
    var d = 'M' + l[0].join(' '), p = [l[0]], i, q; for (i = 1; i < l.length; i++) { q = l[i]; d += (q.length === 2 ? 'L' : 'C') + q.join(' '); p.push(q.slice(-2)); }
    function m(x) { return 200 - x; } d += 'L' + m(p[p.length - 1][0]) + ' ' + p[p.length - 1][1];
    for (i = l.length - 1; i > 0; i--) { q = l[i]; var av = p[i - 1]; d += q.length === 2 ? 'L' + m(av[0]) + ' ' + av[1] : 'C' + [m(q[2]), q[3], m(q[0]), q[1], m(av[0]), av[1]].join(' '); } return d + 'Z';
  }
  function deg(id, l, rad) { var s = l.map(function (x) { return '<stop offset="' + x[0] + '" stop-color="' + x[1] + '"/>'; }).join(''); return rad ? '<radialGradient id="' + id + '" cx=".4" cy=".4" r=".75">' + s + '</radialGradient>' : '<linearGradient id="' + id + '">' + s + '</linearGradient>'; }
  D.defs = function () {
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>'
      + deg('kViolon', [[0, '#f0a04b'], [0.55, '#c8641f'], [1, '#7d2f0d']], 1) + deg('kCello', [[0, '#e08a3c'], [0.55, '#ad4d17'], [1, '#64230a']], 1) + deg('kEpicea', [[0, '#ffe6b0'], [0.6, '#f1c274'], [1, '#c98a3f']], 1) + deg('kOud', [[0, '#ffdca0'], [0.6, '#e2a558'], [1, '#a8662a']], 1)
      + deg('kBois', [[0, '#5e2f14'], [0.35, '#a5602d'], [0.6, '#8a4a20'], [1, '#4a220d']]) + deg('kNoir', [[0, '#17120f'], [0.4, '#4a4038'], [1, '#120e0c']]) + deg('kOr', [[0, '#9a6a14'], [0.3, '#f6d678'], [0.6, '#d8a636'], [1, '#8a5c10']]) + deg('kPeau', [[0, '#fff8e6'], [0.7, '#eedcb4'], [1, '#c9ad78']], 1)
      + deg('kCalebasse', [[0, '#f3c876'], [0.55, '#cf8d35'], [1, '#7d4814']], 1) + deg('kLaque', [[0, '#a83a26'], [0.55, '#6d1f14'], [1, '#3a0f0a']], 1) + deg('kVert', [[0, '#3f8f7c'], [0.6, '#22604f'], [1, '#123a30']], 1) + deg('kErable', [[0, '#b98146'], [0.4, '#eac48c'], [1, '#a26a33']]) + deg('kBlanc', [[0, '#cfcac0'], [0.4, '#ffffff'], [1, '#bdb6a8']])
      + '<pattern id="kPython" width="9" height="9" patternUnits="userSpaceOnUse" patternTransform="rotate(45)"><rect width="9" height="9" fill="#d9c79a"/><rect x="1" y="1" width="7" height="7" rx="1.500" fill="#6f5a34"/><rect x="2.600" y="2.600" width="3.800" height="3.800" rx="1" fill="#b79c62"/></pattern>'
      + '<radialGradient id="kFond" cx=".5" cy=".42" r=".7"><stop offset="0" stop-color="#fff" stop-opacity=".5"/><stop offset="1" stop-color="#fff" stop-opacity="0"/></radialGradient></defs></svg>';
  };
  /* ---------- l'archet : horizontal, la hausse à droite, long de 150 ---------- */
  function archet(chinois) { return t('M0 ' + (chinois ? 2 : 0) + 'Q75 ' + (chinois ? -9 : 5) + ' 150 0', '#5b2a12', 3) + t('M4 ' + (chinois ? 5 : 6) + 'L140 7', '#fffaf0', 2.4) + t('M0 0L5 7', '#5b2a12', 3) + r(134, 0, 12, 8, '#1c1613', '', 0, 2) + r(147, -2, 6, 4, '#d9dde6', '', 0, 1.5); }
  /* ---------- le violon et le violoncelle ---------- */
  function violon(cello) {
    var f = cello ? 'kCello' : 'kViolon', b = cello ? '#4a1806' : '#5f230a', corps = cello
      ? [[100, 108], [82, 108, 66, 116, 66, 134], [66, 147, 71, 152, 74, 157], [86, 164, 86, 182, 73, 191], [64, 197, 55, 205, 55, 220], [55, 238, 76, 243, 100, 243]]
      : [[100, 118], [83, 118, 71, 126, 71, 141], [71, 152, 76, 157, 79, 161], [89, 168, 89, 184, 78, 191], [70, 197, 62, 204, 62, 217], [62, 234, 80, 240, 100, 240]], s = '', i, h = cello ? 108 : 118;
    if (cello) s += r(98.6, 240, 2.8, 20, '#c9ced8') + '<path d="M98.600 259h2.800l-1.400 4z" fill="#8b93a3"/>';
    s += t(sym(corps), b, 3, 'url(#' + f + ')') + g(t(sym(corps), b, 0.9, 'none', ' opacity=".75"'), 'translate(100 ' + (h + 62) + ') scale(.93) translate(-100 -' + (h + 62) + ')');
    s += '<path d="M' + (h === 118 ? '80 128Q74 135 76 144' : '78 117Q70 125 72 136') + '" stroke="#fff" stroke-width="3" opacity=".4" fill="none" stroke-linecap="round"/>';
    [1, -1].forEach(function (z) { s += g(t('M83 172C80 178 87 186 84 195', '#1d0c04', 2) + o(84, 171, 1.8, 1.8, '#1d0c04') + o(83, 196, 2.2, 2.2, '#1d0c04') + t('M83 184h4', '#1d0c04', 1), z === 1 ? '' : 'translate(200 0) scale(-1 1)'); });
    // le manche, la touche, la tête en volute et ses quatre chevilles
    s += r(95, 40, 10, h - 32, 'url(#kErable)', b, 1) + '<path d="M95.500 46H104.500L107 172H93Z" fill="url(#kNoir)"/>';
    [[-1, 24], [1, 21], [-1, 34], [1, 31]].forEach(function (p) { s += t('M100 ' + p[1] + 'h' + p[0] * 12, '#2a1a12', 2.4) + o(100 + p[0] * 15, p[1], 3.6, 2.6, '#2a1a12'); });
    s += '<path d="M94 46Q93 30 95 18H105Q107 30 106 46Z" fill="url(#kErable)" stroke="' + b + '"/>' + r(97, 20, 6, 22, '#2a140a', '', 0, 2) + o(100, 12, 8, 7.5, 'url(#kErable)', b, 1.4) + t('M100 16a4 4 0 1 1 3.500-5.500', b, 1.6);
    s += r(95, 45, 10, 1.8, '#fff6dd'); s += '<path d="M' + (cello ? '93 206H107L105 236H95Z' : '94 205H106L104 235H96Z') + '" fill="url(#kNoir)"/>' + t('M97 235Q100 241 103 235', '#111', 1.2);
    if (!cello) s += '<path d="M70 226Q74 214 90 219Q97 224 95 234Q80 238 72 234Z" fill="#1d1613"/><path d="M75 225Q82 219 91 223" stroke="#6b5d52" stroke-width="1.500" fill="none"/>';
    s += '<path d="M89 188Q92 182 100 182T111 188L109 190H106L104 187H96L94 190H91Z" fill="#f0d5a0" stroke="#8a5a26" stroke-width=".8"/>';
    for (i = 0; i < 4; i++) s += t('M' + (96.6 + i * 2.27) + ' 46L' + (93.5 + i * 4.4) + ' 183L' + (95.8 + i * 2.8) + ' 208', ['#d8d2c4', '#e8e4da', '#f2f2f2', '#ffffff'][i], (cello ? 1.5 : 1.15) - i * 0.18);
    return s;
  }
  I.violon = function () { return g(violon(false), 'translate(-14 0)') + g(archet(), 'translate(158 252) rotate(-88) scale(1.45 1.2)'); };
  I.violoncelle = function () { return g(violon(true), 'translate(-14 0)') + g(archet(), 'translate(166 250) rotate(-88) scale(1.18 1.2)'); };
  /* ---------- la guitare ---------- */
  function guitare() {
    var c = [[100, 122], [80, 122, 64, 128, 64, 146], [64, 160, 74, 164, 74, 175], [74, 186, 54, 192, 54, 216], [54, 240, 76, 250, 100, 250]], s = t(sym(c), '#6b3413', 3.4, 'url(#kEpicea)') + g(t(sym(c), '#6b3413', 1, 'none', ' opacity=".6"'), 'translate(100 186) scale(.95) translate(-100 -186)'), i, y;
    s += o(100, 170, 17, 17, '#7a3d18') + o(100, 170, 15.6, 15.6, '#f3d79a') + o(100, 170, 14, 14, '#2f6d5f') + o(100, 170, 12.4, 12.4, '#1c0d05');
    s += '<path d="M93 42H107L108.500 160Q100 164 91.500 160Z" fill="#3a1f10"/>' + r(92.6, 40.6, 14.8, 2.4, '#fff6dd');
    for (i = 1; i <= 17; i++) { y = 43 + 176 * (1 - Math.pow(2, -i / 12)); s += t('M' + n2(93 - (y - 43) * 0.012) + ' ' + n2(y) + 'H' + n2(107 + (y - 43) * 0.012), '#dfe3ea', 1); }
    s += '<path d="M90 41L88 9Q94 6 100 9T112 9L110 41Z" fill="#8a4a20" stroke="#4a220d" stroke-width="1.500"/>' + r(93, 14, 4, 22, '#2a140a', '', 0, 2) + r(103, 14, 4, 22, '#2a140a', '', 0, 2);
    [16, 24, 32].forEach(function (z) { s += t('M89 ' + z + 'h-6M111 ' + z + 'h6', '#c9ced8', 1.8) + o(80, z, 3.4, 2.6, '#fff4dc', '#b79c70', 0.8) + o(120, z, 3.4, 2.6, '#fff4dc', '#b79c70', 0.8); });
    s += r(80, 216, 40, 7, '#3a1f10', '', 0, 2) + r(88, 217.4, 24, 2, '#fff6dd');
    for (i = 0; i < 6; i++) s += t('M' + (94.4 + i * 2.24) + ' 42L' + (90.5 + i * 3.8) + ' 218', i < 3 ? '#e0b56a' : '#fffaf0', 1.3 - i * 0.14); return s;
  }
  I.guitare = guitare;
  /* ---------- la harpe de concert : 47 cordes, les do rouges, les fa noirs ---------- */
  I.harpe = function () {
    var s = '', i, x, haut, bas, noms = 0; function cou(x) { var u = (x - 44) / 124; return 40 + 62 * u * u - 36 * Math.sin(Math.PI * u) * (1 - u) + 14 * u; }
    s += '<path d="M40 246Q38 238 52 236L78 238Q88 240 88 250H34Q34 246 40 246Z" fill="url(#kOr)" stroke="#7a4d0c"/>';
    s += '<path d="M168 96Q182 100 180 114L92 243Q84 247 74 240Z" fill="#a8652c" stroke="#5e3210" stroke-width="2"/><path d="M167 98L172 104L82 241L75 239Z" fill="#f3cf8e"/>';
    // 47 cordes, de la plus longue (sol grave, près de la colonne) à la plus courte
    for (i = 0; i < 47; i++) { x = 52 + i * 2.42; haut = cou(x) + 4; bas = 240 - (x - 76) * 1.545; bas = Math.min(240, bas); noms = (i + 4) % 7; if (x > 164) break; s += t('M' + n2(x) + ' ' + n2(haut) + 'V' + n2(bas), noms === 0 ? '#d8262c' : noms === 3 ? '#23243a' : '#fffdf4', n2(1.35 - i * 0.017)); }
    var d = 'M44 ' + n2(cou(44) - 5); for (x = 50; x <= 170; x += 6) d += 'L' + x + ' ' + n2(cou(x) - 5); d += 'Q180 98 172 108L166 ' + n2(cou(166) + 5); for (x = 164; x >= 44; x -= 6) d += 'L' + x + ' ' + n2(cou(x) + 5); s += t(d + 'Z', '#7a4d0c', 1.4, 'url(#kOr)');
    s += fois(24, function (k) { var z = 52 + k * 4.8; return z < 164 ? o(z, cou(z), 1.1, 1.1, '#5b3a08') : ''; });
    s += r(38, 34, 11, 204, 'url(#kOr)', '#7a4d0c', 1.2, 3) + t('M41.500 46V230M45.500 46V230', '#8a5c10', 0.8) + '<path d="M34 34Q35 20 43 16Q52 20 53 34Z" fill="url(#kOr)" stroke="#7a4d0c"/>' + o(43.5, 13, 4, 4, 'url(#kOr)', '#7a4d0c') + r(34, 33, 19, 5, 'url(#kOr)', '#7a4d0c', 1, 2);
    s += fois(4, function (k) { return r(50 + k * 9, 244, 6, 4, '#7c8496', '', 0, 1.5); }); return s;
  };
  /* ---------- le piano à queue, le couvercle levé ---------- */
  I.piano = function () {
    var s = '', i, x; s += '<path d="M62 104L176 18Q196 52 186 96L178 128Z" fill="#241c1a" stroke="#0e0a09" stroke-width="2"/><path d="M72 104L174 30Q188 58 180 92L174 120Z" fill="#46372f"/><path d="M84 100L168 42" stroke="#fff" stroke-width="3" opacity=".12"/>';
    s += '<path d="M20 118L62 100L170 104Q196 110 192 130Q188 146 160 148L40 150Z" fill="#c9962f"/>'; for (i = 0; i < 26; i++) { x = 50 + i * 4.8; s += t('M' + n2(38 + i * 4.4) + ' 146L' + n2(64 + i * 4.6) + ' ' + n2(104 + i * 0.55), i < 7 ? '#c8773a' : '#fff6df', i < 7 ? 1.6 : 0.8); }
    s += '<path d="M66 106Q110 112 176 118" stroke="#7a4d0c" stroke-width="4" fill="none"/>' + t('M150 146L164 62', '#1b1412', 3);
    s += '<path d="M12 146L20 118L62 100M12 146V168Q12 174 20 174H160Q194 172 196 146V128Q192 146 160 150H30Q14 152 12 146Z" fill="#1b1513" stroke="#0a0706" stroke-width="1.500"/><path d="M34 157H158Q184 156 192 142" stroke="#fff" stroke-width="2" opacity=".18" fill="none"/>';
    s += '<path d="M8 146H150V160H8Z" fill="#fffdf6" stroke="#0a0706" stroke-width="1.500"/>'; for (i = 1; i < 21; i++) s += t('M' + n2(8 + i * 6.76) + ' 146V160', '#8f877a', 0.7); for (i = 0; i < 20; i++) if ([2, 6].indexOf(i % 7) < 0) s += r(n2(8 + (i + 1) * 6.76 - 2), 146, 4, 8.6, '#15100e');
    s += '<path d="M4 142H12V166H4ZM148 142H156V166H148Z" fill="#1b1513"/><path d="M4 160H156V167H4Z" fill="#2c2320"/>';
    [[22, 8], [140, 8], [180, -8]].forEach(function (p) { s += '<path d="M' + p[0] + ' ' + (167 + p[1] * 0) + 'h10l-2 62h-6z" fill="#1b1513"/>' + o(p[0] + 5, 232, 4, 4, '#d8a636'); }); s += r(80, 170, 5, 44, '#1b1513') + r(92, 170, 5, 44, '#1b1513') + r(74, 212, 30, 6, '#1b1513', '', 0, 2) + fois(3, function (k) { return r(77 + k * 9, 217, 6, 9, '#d8a636', '', 0, 2); }); return g(s, 'translate(0 8)');
  };
  /* ---------- la kora, vue par celui qui joue ---------- */
  I.kora = function () {
    var s = r(95.5, 6, 9, 246, 'url(#kBois)', '#3a1c0a', 1, 4), i, y; s += o(100, 184, 62, 60, '#7d4814', '#4a260a', 2) + o(100, 183, 56, 54, 'url(#kPeau)', '#a98550', 1);
    s += fois(28, function (k) { var a = k * Math.PI / 14; return o(100 + 59 * Math.cos(a), 183.5 + 57 * Math.sin(a), 1.7, 1.7, '#d8a636', '#7a4d0c', 0.5); }) + o(132, 158, 8.5, 8.5, '#2a160a', '#8a6a3a', 1.6);
    s += r(95.5, 122, 9, 8, 'url(#kBois)', '#3a1c0a') + [-1, 1].map(function (z) { return r(100 + z * 25 - 3.5, 104, 7, 124, 'url(#kBois)', '#3a1c0a', 1, 3.5); }).join('') + r(70, 152, 60, 5, 'url(#kBois)', '#3a1c0a', 0.8, 2);
    for (i = 0; i < 21; i++) { y = 26 + Math.floor(i / 2) * 7.6 + (i % 2) * 3.8; s += r(94.4, n2(y), 11.2, 2.6, '#5b3216', '#2a1408', 0.4, 1); }
    // onze cordes à gauche, dix à droite : du manche aux encoches du chevalet, puis à l'anneau du bas
    for (i = 0; i < 11; i++) { y = 27 + i * 7.6; s += t('M96 ' + n2(y) + 'L88 ' + n2(203 - i * 4.1) + 'L98 244', '#fffdf4', n2(1.5 - i * 0.07)); } for (i = 0; i < 10; i++) { y = 31 + i * 7.6; s += t('M104 ' + n2(y) + 'L112 ' + n2(203 - i * 4.4) + 'L102 244', '#fffdf4', n2(1.4 - i * 0.07)); }
    s += '<path d="M86 160H114L112 208H88Z" fill="none" stroke="#6b3413" stroke-width="3.400" stroke-linejoin="round"/>' + r(84, 206, 32, 5, '#8a4a20', '#3a1c0a', 0.8, 2) + t('M92 246a8 6 0 0 0 16 0', '#8b93a3', 2.6); return s;
  };
  /* ---------- l'oud ---------- */
  function rosace(x, y, a) { return o(x, y, a, a, '#2a1408', '#8a4a20', 1.4) + fois(8, function (k) { var z = k * Math.PI / 4; return t('M' + x + ' ' + y + 'L' + n2(x + a * Math.cos(z)) + ' ' + n2(y + a * Math.sin(z)), '#c98a3f', a * 0.13); }) + o(x, y, a * 0.6, a * 0.6, 'none', '#c98a3f', a * 0.13) + o(x, y, a * 0.26, a * 0.26, '#c98a3f'); }
  function oud() {
    var c = [[93, 96], [90, 112, 50, 134, 44, 184], [40, 224, 68, 250, 100, 250]], s = '<g><path d="M92 47L96 40L150 22Q156 24 154 30L108 48Z" fill="url(#kBois)" stroke="#3a1c0a"/>' + fois(5, function (k) { return t('M' + (108 + k * 10) + ' ' + n2(38 - k * 3.3) + 'l-3-9', '#2a1408', 2) + o(104.6 + k * 10, 27.5 - k * 3.3, 2.8, 2.2, '#2a1408') + t('M' + (113 + k * 8) + ' ' + n2(43 - k * 3) + 'l3 9', '#2a1408', 2) + o(116.4 + k * 8, 53.6 - k * 3, 2.8, 2.2, '#2a1408'); }) + '</g>', i;
    s += t(sym(c), '#5b2f10', 3.4, 'url(#kOud)') + g(t(sym(c), '#5b2f10', 1.6, 'none', ' stroke-dasharray="4 2.500" opacity=".7"'), 'translate(100 184) scale(.955) translate(-100 -184)');
    s += '<path d="M93 46H107L109 132Q100 142 91 132Z" fill="#3a1f10" stroke="#2a1408" stroke-width=".8"/>' + r(92.4, 45, 15.2, 2.4, '#fff6dd'); s += rosace(100, 170, 17) + rosace(72, 196, 7.5) + rosace(128, 196, 7.5);
    s += '<path d="M90 196Q100 188 110 196L106 216H94Z" fill="#7a4520"/>' + r(78, 224, 44, 6.5, '#4a2612', '#2a1408', 0.8, 2);
    s += t('M93.800 46L82 226', '#e0b56a', 1.5); for (i = 0; i < 5; i++) [0, 1.9].forEach(function (e) { s += t('M' + n2(95.6 + i * 2.6 + e * 0.5) + ' 46L' + n2(88 + i * 7.2 + e) + ' 226', i < 2 ? '#e0b56a' : '#fffaf0', 0.95); }); return s;
  }
  I.oud = oud;
  /* ---------- le sitar ---------- */
  function sitar() {
    var s = o(100, 40, 21, 19, 'url(#kCalebasse)', '#5b340c', 2), i, y, c = [[93, 156], [90, 166, 64, 172, 60, 202], [58, 232, 78, 250, 100, 250]];
    s += t(sym(c), '#4a220d', 3, 'url(#kCalebasse)') + '<path d="M92 158Q88 172 70 186Q62 214 74 236Q100 250 126 236Q138 214 130 186Q112 172 108 158Z" fill="#c07a3a" stroke="#5e2f14" stroke-width="1.200"/>' + t('M75 190Q68 214 78 232M125 190Q132 214 122 232', '#fff2d0', 1.4, 'none', ' stroke-dasharray="1.500 3"');
    s += '<path d="M88 16H112L113 168Q100 176 87 168Z" fill="url(#kBois)" stroke="#3a1c0a" stroke-width="1.400"/><path d="M88 18Q92 4 100 4T112 18Z" fill="#8a4a20" stroke="#3a1c0a"/>' + t('M94 14Q100 8 106 14', '#f0d5a0', 1.4);
    [[-1, 22], [-1, 34], [1, 26], [1, 40], [1, 58], [1, 82], [1, 104]].forEach(function (p) { s += t('M' + (100 + p[0] * 12) + ' ' + p[1] + 'h' + p[0] * 8, '#3a1c0a', 2.6) + o(100 + p[0] * 23, p[1], 4, 3.2, '#2a1408'); }); s += fois(11, function (k) { return o(115.5, 66 + k * 8, 1.7, 1.7, '#e8d6b0', '#5e2f14', 0.5); });
    // vingt arcs de métal, posés sur le manche
    for (i = 0; i < 20; i++) { y = 48 + 176 * (1 - Math.pow(2, -(i + 1) / 13)) * 0.98; if (y > 166) y = 166; s += t('M87 ' + n2(y + 1.5) + 'Q100 ' + n2(y - 4) + ' 113 ' + n2(y + 1.5), '#e9edf5', 1.8) + t('M87 ' + n2(y + 2.6) + 'Q100 ' + n2(y - 2.8) + ' 113 ' + n2(y + 2.6), '#6b5b48', 0.6); }
    s += r(82, 206, 36, 7, '#fff6dd', '#b79c70', 1, 2) + r(88, 196, 24, 4, '#f0deb4', '#b79c70', 0.8, 1.5); for (i = 0; i < 11; i++) s += t('M' + n2(92 + i * 1.6) + ' 60L' + n2(90 + i * 2) + ' 197', '#ffd98a', 0.4); for (i = 0; i < 7; i++) s += t('M' + n2(90.5 + i * 3.1) + ' ' + (i < 5 ? 46 : 60 + (i - 5) * 24) + 'L' + n2(86 + i * 4.6) + ' 208L100 246', i < 2 ? '#fff' : i < 4 ? '#e0b56a' : '#fff6df', 0.8); return s;
  }
  I.sitar = sitar;
  /* ---------- l'erhu : l'archet passe entre les deux cordes ---------- */
  function erhu() {
    var s = '<path d="M97 236V22Q97 10 106 8L112 10Q104 14 103 24V236Z" fill="url(#kBois)" stroke="#2a1006" stroke-width="1"/>'; [34, 52].forEach(function (y) { s += t('M104 ' + y + 'H76', '#3a160a', 4) + '<path d="M80 ' + (y - 4) + 'L64 ' + (y - 5) + 'Q60 ' + y + ' 64 ' + (y + 5) + 'L80 ' + (y + 4) + 'Z" fill="url(#kLaque)" stroke="#2a1006"/>'; });
    s += '<path d="M82 200H118L128 220L118 240H82L72 220Z" fill="url(#kLaque)" stroke="#2a1006" stroke-width="2"/><path d="M85 204H115L123 220L115 236H85L77 220Z" fill="url(#kPython)" stroke="#e8d6b0" stroke-width="1.200"/>' + r(78, 240, 44, 6, 'url(#kLaque)', '#2a1006', 1, 2);
    s += t('M98 84Q104 82 108 86', '#d8262c', 2.4) + r(96, 217, 8, 4, '#f0d5a0', '#8a5a26', 0.7, 1); s += t('M90 34L104 85L98.600 218V244', '#d8dce6', 1.2) + t('M90 52L106 85L101.400 218V244', '#fff', 0.9); return s;
  }
  // la baguette passe devant les cordes, les crins entre les deux : ici, derrière la corde de devant
  I.erhu = function () { return erhu() + t('M28 190Q104 170 184 186', '#a5602d', 3.2) + t('M32 194L98.600 192', '#fffaf0', 2.2) + t('M101.400 192L176 191', '#fffaf0', 2.2) + t('M98.600 180V200', '#d8dce6', 1.2) + r(170, 183, 12, 9, '#3a160a', '', 0, 2); };
  /* ---------- le guzheng : couché, vingt et une cordes, un chevalet sous chacune ---------- */
  function guzheng() {
    var s = '<path d="M26 184L18 236M44 186L52 236M22 214H48M156 184L148 236M174 184L182 236M152 214H178" stroke="#4a220d" stroke-width="5" stroke-linecap="round" fill="none"/>', i;
    s += '<path d="M10 176Q100 168 190 176L192 188Q100 194 8 188Z" fill="#3a160a"/><path d="M26 112Q100 96 178 112L191 178Q100 168 9 178Z" fill="url(#kOud)" stroke="#4a220d" stroke-width="2"/><path d="M26 112L9 178L20 177L34 111ZM178 112L191 178L166 176L158 109Z" fill="url(#kLaque)" stroke="#2a1006"/>' + t('M172 124l3 14M176 146l3 16', '#e0b56a', 2);
    for (i = 0; i < 21; i++) { var u = i / 20, xg = 33 - u * 13, xd = 160 + u * 7, y = 113 + u * 61, b = 58 + u * 72 - Math.sin(u * Math.PI) * 6, vert = i % 5 === 3; s += t('M' + n2(xg) + ' ' + n2(y) + 'Q' + n2(b) + ' ' + n2(y - 6) + ' ' + n2(b) + ' ' + n2(y - 5) + 'L' + n2(xd) + ' ' + n2(y), vert ? '#2f9e58' : '#fffdf4', n2(0.8 + u * 0.7)) + '<path d="M' + n2(b - 2.6) + ' ' + n2(y + 0.8) + 'L' + n2(b) + ' ' + n2(y - 5) + 'L' + n2(b + 2.6) + ' ' + n2(y + 0.8) + 'Z" fill="#fff4dc" stroke="#7a4a20" stroke-width=".7"/>'; }
    return s;
  }
  I.guzheng = guzheng;
  /* ---------- le morin khuur ---------- */
  function morin() {
    var s = r(95.5, 44, 9, 116, 'url(#kBois)', '#2a1408', 1); [[-1, 66], [1, 60]].forEach(function (p) { s += '<path d="M' + (100 + p[0] * 4) + ' ' + (p[1] - 3) + 'L' + (100 + p[0] * 34) + ' ' + (p[1] - 6) + 'Q' + (100 + p[0] * 39) + ' ' + p[1] + ' ' + (100 + p[0] * 34) + ' ' + (p[1] + 5) + 'L' + (100 + p[0] * 4) + ' ' + (p[1] + 3) + 'Z" fill="#6b3413" stroke="#2a1408"/>'; });
    // la tête de cheval : l'encolure, la crinière, le chanfrein
    s += '<path d="M94 50Q90 36 96 24Q99 14 104 11L105 3L110 11Q119 15 124 26Q128 33 123 36Q118 38 113 33Q108 34 107 42L106 50Z" fill="url(#kVert)" stroke="#0c2a22" stroke-width="1.500"/><path d="M95 48Q87 38 92 24Q96 12 104 9Q97 20 97 30Q97 40 98 48Z" fill="#1c1410"/><circle cx="112" cy="20" r="1.700" fill="#fff"/><circle cx="112.300" cy="20.200" r="1" fill="#111"/><path d="M121 31q1.500 1 1 2.500" stroke="#0c2a22" stroke-width="1.300" fill="none"/>' + t('M107 30L118 27M108 14L112 33', '#e0b56a', 1.4);
    s += '<path d="M74 156H126L138 242H62Z" fill="url(#kVert)" stroke="#0c2a22" stroke-width="3" stroke-linejoin="round"/><path d="M79 162H121L131 236H69Z" fill="none" stroke="#e0b56a" stroke-width="1.600"/>' + t('M73 226q6-8 12 0q-6 6-12 0M127 226q-6-8-12 0q6 6 12 0', '#e0b56a', 1.3);
    [1, -1].forEach(function (z) { s += g(t('M82 178C78 186 87 196 82 206', '#061a14', 2.4) + o(83, 177, 2, 2, '#061a14') + o(81, 207, 2.2, 2.2, '#061a14'), z === 1 ? '' : 'translate(200 0) scale(-1 1)'); });
    s += '<path d="M90 214L94 206H106L110 214Z" fill="#f0d5a0" stroke="#8a5a26"/>' + r(96, 74, 8, 3, '#fff6dd') + t('M96 66L97.500 76L96.500 207L98 242', '#f7f1e2', 2.4) + t('M104 60L102.500 76L103.500 207L102 242', '#fffdf6', 1.7); return s;
  }
  I.morin = function () { return g(morin(), 'translate(-14 0)') + g(archet(true), 'translate(166 248) rotate(-88) scale(1.3 1.2)'); };
  /* ---------- le berimbau ---------- */
  function berimbau() {
    var s = t('M92 252Q144 130 92 8', '#4a220d', 7.5) + t('M92 252Q144 130 92 8', '#a5602d', 4.5) + t('M93.500 247Q141 130 93.500 13', '#dca467', 1) + t('M92 14L92 246', '#eef2fa', 1.6) + r(88, 10, 8, 5, '#5b3216', '', 0, 2) + r(88, 244, 8, 5, '#5b3216', '', 0, 2) + t('M92 236l14-4', '#d9c79a', 1.4);
    s += o(131, 196, 25, 23, 'url(#kCalebasse)', '#5b340c', 2) + o(148, 196, 8.5, 18, '#3a1c0a', '#e0b56a', 1.6) + t('M92 188L111 192M92 191L111 199', '#fff6dd', 1.6); return s;
  }
  function caxixi(x, y) { return '<path d="M' + (x - 9) + ' ' + (y + 14) + 'Q' + (x - 9) + ' ' + (y - 6) + ' ' + x + ' ' + (y - 12) + 'Q' + (x + 9) + ' ' + (y - 6) + ' ' + (x + 9) + ' ' + (y + 14) + 'Z" fill="#e0b56a" stroke="#7a4d1a" stroke-width="1.300"/>' + t('M' + (x - 8) + ' ' + y + 'h16M' + (x - 9) + ' ' + (y + 6) + 'h18M' + (x - 5) + ' ' + (y - 6) + 'h10', '#8a5a26', 1) + o(x, y + 14, 9, 3, '#8a4a20', '#4a220d', 0.8) + t('M' + (x - 5) + ' ' + (y - 9) + 'q5-12 10 0', '#8a5a26', 2.4); }
  I.berimbau = function () { return berimbau() + t('M34 118L86 168', '#c98a3f', 3.4) + caxixi(40, 140) + '<path d="M66 208q4-9 13-8t10 9q-2 8-12 7t-11-8z" fill="#8b93a3" stroke="#4c5464" stroke-width="1.300"/>' + t('M71 206q4-4 9-3', '#d9dde6', 1.4); };
  D.instrument = function (id) { return '<svg viewBox="0 0 200 264" aria-hidden="true">' + I[id]() + '</svg>'; };

  /* ==================== quelqu'un qui joue ==================== */
  function bras(x, y, hx, hy, sens, manche, peau, l) {      // l'épaule, la main ; le coude se place tout seul
    var a = l || 38, d = Math.min(a * 1.98, Math.hypot(hx - x, hy - y)), m = Math.sqrt(Math.max(0, a * a - d * d / 4)), q = Math.hypot(hx - x, hy - y) || 1, cx = (x + hx) / 2 + sens * m * (hy - y) / q, cy = (y + hy) / 2 - sens * m * (hx - x) / q, k = 0.55, px = cx + (hx - cx) * k, py = cy + (hy - cy) * k;
    return t('M' + n2(x) + ' ' + n2(y) + 'L' + n2(cx) + ' ' + n2(cy) + 'L' + n2(hx) + ' ' + n2(hy), peau, 9.5) + t('M' + n2(x) + ' ' + n2(y) + 'L' + n2(cx) + ' ' + n2(cy) + 'L' + n2(px) + ' ' + n2(py), manche, 14) + o(hx, hy, 6.6, 6.2, peau);
  }
  function tete(x, y, p) {
    var s = '', c = p.cheveux; if (p.coiffe === 'long') s += '<path d="M' + (x - 19) + ' ' + (y - 4) + 'Q' + (x - 24) + ' ' + (y + 28) + ' ' + (x - 13) + ' ' + (y + 30) + 'H' + (x + 13) + 'Q' + (x + 24) + ' ' + (y + 28) + ' ' + (x + 19) + ' ' + (y - 4) + 'Z" fill="' + c + '"/>'; if (p.coiffe === 'chignon') s += o(x, y - 22, 8.5, 7.5, c); if (p.coiffe === 'afro') s += o(x, y - 7, 25, 22, c);
    s += r(x - 6, y + 12, 12, 14, p.peau) + o(x - 17.5, y + 2, 3.4, 4.6, p.peau) + o(x + 17.5, y + 2, 3.4, 4.6, p.peau) + '<path d="M' + (x - 17) + ' ' + (y - 3) + 'Q' + (x - 17) + ' ' + (y - 19) + ' ' + x + ' ' + (y - 19) + 'T' + (x + 17) + ' ' + (y - 3) + 'Q' + (x + 17) + ' ' + (y + 19) + ' ' + x + ' ' + (y + 19) + 'T' + (x - 17) + ' ' + (y - 3) + 'Z" fill="' + p.peau + '"/>';
    if (p.coiffe === 'tresses') s += fois(7, function (k) { return t('M' + (x - 15 + k * 5) + ' ' + (y - 15) + 'Q' + (x - 24 + k * 8) + ' ' + (y - 4) + ' ' + (x + (k < 3.5 ? -20 : 20)) + ' ' + (y + 16 + (k % 3) * 4), k > 1 && k < 5 ? 'none' : c, 4); });
    s += '<path d="M' + (x - 18) + ' ' + (y - 1) + 'Q' + (x - 20) + ' ' + (y - 22) + ' ' + x + ' ' + (y - 22) + 'T' + (x + 18) + ' ' + (y - 1) + 'Q' + (x + 12) + ' ' + (y - 12) + ' ' + (x + (p.raie || -4)) + ' ' + (y - 12) + 'T' + (x - 18) + ' ' + (y - 1) + 'Z" fill="' + c + '"/>'; if (p.barbe) s += '<path d="M' + (x - 14) + ' ' + (y + 6) + 'Q' + (x - 13) + ' ' + (y + 21) + ' ' + x + ' ' + (y + 22) + 'T' + (x + 14) + ' ' + (y + 6) + 'Q' + (x + 8) + ' ' + (y + 8) + ' ' + x + ' ' + (y + 7) + 'T' + (x - 14) + ' ' + (y + 6) + 'Z" fill="' + c + '"/>';
    return s + t('M' + (x - 10) + ' ' + (y + 1) + 'q3 3 6 0M' + (x + 4) + ' ' + (y + 1) + 'q3 3 6 0', '#2b1a14', 1.8) + t('M' + (x - 5) + ' ' + (y + 10) + 'q5 4.500 10 0', p.barbe ? '#fff0e4' : '#8a3a2a', 1.8) + o(x - 11, y + 7, 3, 2, '#e8795c" opacity=".35') + o(x + 11, y + 7, 3, 2, '#e8795c" opacity=".35');
  }
  function torse(p, bas) { return '<path d="M96 88Q120 78 144 88Q152 92 151 104L147 ' + bas + 'H93L89 104Q88 92 96 88Z" fill="' + p.habit + '"/>' + t('M111 84Q120 94 129 84', p.col || '#fff', 3); }
  function chaise(p, ecart) { ecart = ecart || 22; return r(92, 168, 56, 8, '#8a5a32', '', 0, 3) + t('M97 176V262M143 176V262', '#6b4322', 5) + [-1, 1].map(function (z) { return t('M' + (120 + z * 12) + ' 166L' + (120 + z * ecart) + ' 186L' + (120 + z * (ecart + 1)) + ' 254', p.bas, 18) + '<path d="M' + (120 + z * (ecart + 1) - 10) + ' 264q0-12 10-12t10 12z" fill="#2b2140"/>'; }).join(''); }
  function sol(p) { return o(120, 262, 84, 10, '#c2505a') + o(120, 260, 76, 7, '#e8b04a') + t('M104 208L62 244L120 252M136 208L178 244L112 250', p.bas, 20) + o(72, 254, 10, 5, p.peau) + o(168, 254, 10, 5, p.peau); }
  function debout(p) { return t('M110 176L104 252M130 176L138 252', p.bas, 19) + '<path d="M92 266q0-13 12-13t12 13zM126 266q0-13 12-13t12 13z" fill="#2b2140"/>'; }
  function met(s, x, y, a, e, px, py) { return g(s, 'translate(' + x + ' ' + y + ') rotate(' + a + ') scale(' + e + ') translate(' + -px + ' ' + -py + ')'); }
  var P = {
    violon: { peau: '#f0c4a0', cheveux: '#7a4320', coiffe: 'long', habit: '#2f6d8f', bas: '#2b3452' }, violoncelle: { peau: '#8a5636', cheveux: '#1d1412', coiffe: 'court', habit: '#8f2f43', bas: '#33303f' }, guitare: { peau: '#dba677', cheveux: '#241812', coiffe: 'court', habit: '#d9822b', bas: '#38507a', raie: 5 }, harpe: { peau: '#f3cdb0', cheveux: '#b9562a', coiffe: 'chignon', habit: '#3f7d5a', bas: '#3f7d5a' },
    piano: { peau: '#f0c4a0', cheveux: '#c9ccd4', coiffe: 'court', habit: '#3b3f66', bas: '#262a44' }, kora: { peau: '#7a4a2c', cheveux: '#17100d', coiffe: 'tresses', habit: '#e0a030', bas: '#e0a030', col: '#8f3f1f' }, oud: { peau: '#d3a077', cheveux: '#2a1d16', coiffe: 'court', barbe: true, habit: '#e9e2d2', bas: '#5a4a3c', col: '#b9a98c' }, sitar: { peau: '#b57c50', cheveux: '#17100d', coiffe: 'chignon', habit: '#a03a6a', bas: '#7a2a52', col: '#f0c040' },
    erhu: { peau: '#f1cda4', cheveux: '#17120f', coiffe: 'court', habit: '#5b7fb0', bas: '#2c3a58', raie: 4 }, guzheng: { peau: '#f3d2ac', cheveux: '#17120f', coiffe: 'long', habit: '#5fa08c', bas: '#5fa08c' }, morin: { peau: '#dfae7e', cheveux: '#17120f', coiffe: 'court', habit: '#2f5ea0', bas: '#23385e', col: '#e8b84a' }, berimbau: { peau: '#8a5636', cheveux: '#17100d', coiffe: 'afro', habit: '#fbfaf5', bas: '#f1efe6', col: '#2f9e58' }
  };
  function calebasse() { return r(95.5, 6, 9, 250, 'url(#kBois)', '#3a1c0a', 1, 4) + fois(21, function (k) { return r(94.4, 26 + k * 3.9, 11.2, 2.2, '#5b3216', '#2a1408', 0.4, 1); }) + [-1, 1].map(function (z) { return r(100 + z * 25 - 3.5, 104, 7, 40, 'url(#kBois)', '#3a1c0a', 1, 3.5); }).join('') + o(100, 184, 62, 60, 'url(#kCalebasse)', '#4a260a', 2.4) + '<path d="M66 154Q74 138 92 134" stroke="#fff" stroke-width="5" opacity=".35" fill="none" stroke-linecap="round"/>' + fois(20, function (k) { var a = k * Math.PI / 10; return o(100 + 60 * Math.cos(a), 184 + 58 * Math.sin(a), 1.7, 1.7, '#d8a636', '#7a4d0c', 0.5); }); }
  var T = {
    violon: function (p) { return debout(p) + torse(p, 180) + tete(116, 58, p) + met(violon(false), 134, 88, 78, 0.5, 100, 236) + bras(146, 98, 186, 104, -1, p.habit, p.peau, 30) + g(archet(), 'translate(170 46) rotate(128) scale(.8)') + bras(95, 98, 99, 138, 1, p.habit, p.peau, 34); },
    violoncelle: function (p) { return chaise(p, 34) + torse(p, 172) + tete(112, 58, p) + met(violon(true), 122, 262, 7, 0.98, 100, 262) + g(archet(), 'translate(166 196) rotate(188) scale(.72)') + bras(145, 98, 148, 88, 1, p.habit, p.peau, 36) + bras(95, 98, 60, 182, -1, p.habit, p.peau, 47); },
    guitare: function (p) { return chaise(p) + torse(p, 172) + tete(120, 58, p) + met(guitare(), 98, 154, 66, 0.72, 100, 198) + bras(145, 98, 186, 118, -1, p.habit, p.peau, 30) + bras(95, 98, 112, 146, -1, p.habit, p.peau, 40); },
    harpe: function (p) { return g(chaise(p) + torse(p, 172), 'translate(44 0)') + met(I.harpe(), 82, 262, 8, 0.98, 100, 250) + g(tete(120, 58, p), 'translate(44 0)') + bras(189, 98, 118, 118, 1, p.habit, p.peau, 44) + bras(139, 98, 104, 146, 1, p.habit, p.peau, 38); },
    piano: function (p) { return r(24, 184, 54, 9, '#5b2a12', '', 0, 3) + t('M30 192V262M72 192V262', '#3a1c0a', 5) + t('M52 172L98 178L100 250', p.bas, 20) + '<path d="M90 264q0-13 11-13h13q6 5 6 13z" fill="#2b2140"/><path d="M36 100Q52 82 70 98L72 178H38Z" fill="' + p.habit + '"/>' + r(48, 70, 12, 18, p.peau) + '<path d="M38 56Q38 36 57 36Q76 36 76 54L81 62L76 64Q76 78 60 79Q38 78 38 56Z" fill="' + p.peau + '"/><path d="M36 60Q32 32 57 31Q76 31 78 46Q64 44 58 50Q56 62 50 62Q46 74 41 72Q37 68 36 60Z" fill="' + p.cheveux + '"/>' + t('M66 57q3 3 6 0', '#2b1a14', 1.8) + t('M68 70q4 1 6-2', '#8a3a2a', 1.8) + '<path d="M112 142H232V124L226 108Q180 96 168 122L112 128Z" fill="#1b1513"/><path d="M168 122L214 44L236 58L230 116Z" fill="#33281f" stroke="#0e0a09" stroke-width="2"/>' + t('M212 116L218 62', '#1b1412', 3) + r(108, 134, 44, 7, '#fffdf6', '#0a0706', 1.2) + fois(7, function (k) { return r(111 + k * 6, 134, 3, 4.5, '#15100e'); }) + r(104, 141, 130, 24, '#231b18', '', 0, 3) + '<path d="M126 164h11l-2 98h-7zM216 164h11l-2 98h-7z" fill="#1b1513"/>' + t('M150 165V240H138', '#1b1513', 4) + r(128, 240, 14, 4, '#d8a636', '', 0, 2) + bras(54, 104, 120, 130, -1, p.habit, p.peau, 40) + t('M116 128l8 5M121 126l8 6', p.peau, 3.4); },
    kora: function (p) { return chaise(p, 40) + torse(p, 172) + tete(120, 54, p) + bras(146, 98, 156, 140, -1, p.habit, p.peau, 32) + bras(94, 98, 108, 134, 1, p.habit, p.peau, 32) + met(calebasse(), 116, 262, 9, 0.86, 100, 250); },
    oud: function (p) { return chaise(p) + torse(p, 172) + tete(120, 58, p) + met(oud(), 96, 156, 68, 0.72, 100, 200) + bras(145, 98, 182, 121, -1, p.habit, p.peau, 30) + bras(95, 98, 106, 150, -1, p.habit, p.peau, 40) + t('M107 152L121 159', '#fff6dd', 3); },
    sitar: function (p) { return sol(p) + torse(p, 214) + tete(114, 60, p) + met(sitar(), 88, 222, 50, 0.9, 100, 214) + bras(145, 100, 180, 146, -1, p.habit, p.peau, 33) + bras(95, 100, 100, 206, -1, p.habit, p.peau, 58); },
    erhu: function (p) { return chaise(p) + torse(p, 172) + tete(112, 58, p) + met(erhu(), 144, 180, 3, 0.74, 100, 246) + t('M84 154Q130 132 188 148', '#a5602d', 2.8) + t('M86 157L186 152', '#fffaf0', 1.8) + bras(145, 98, 146, 88, 1, p.habit, p.peau, 30) + bras(95, 98, 82, 155, 1, p.habit, p.peau, 36); },
    guzheng: function (p) { return chaise(p) + torse(p, 172) + tete(120, 58, p) + g(met(guzheng(), 120, 176, 0, 1.12, 100, 150), 'translate(240 0) scale(-1 1)') + bras(146, 98, 166, 158, -1, p.habit, p.peau, 38) + bras(94, 98, 72, 160, 1, p.habit, p.peau, 38); },
    morin: function (p) { return chaise(p, 38) + torse(p, 172) + tete(112, 58, p) + met(morin(), 122, 238, 6, 0.86, 100, 242) + g(archet(true), 'translate(178 178) rotate(188) scale(.76)') + bras(145, 98, 142, 108, 1, p.habit, p.peau, 32) + bras(95, 98, 66, 162, -1, p.habit, p.peau, 40); },
    berimbau: function (p) { return debout(p) + torse(p, 180) + tete(120, 58, p) + g(met(berimbau(), 152, 172, 0, 0.88, 128, 196), '') + bras(94, 98, 72, 146, 1, p.habit, p.peau, 34) + t('M72 148L118 124', '#c98a3f', 3.2) + caxixi(66, 164) + bras(146, 98, 130, 166, -1, p.habit, p.peau, 38) + o(121, 158, 5, 4.4, '#8b93a3', '#4c5464', 1); }
  };
  D.tenue = function (id) { return '<svg viewBox="0 0 240 280" role="img" aria-label="Quelqu’un qui en joue">' + o(120, 266, 100, 9, 'rgba(43,33,64,.16)') + T[id](P[id]) + '</svg>'; };
  D.QUI = P;
  racine.CordesDessins = D; if (typeof module === 'object' && module.exports) module.exports = D;
})(typeof window !== 'undefined' ? window : this);
