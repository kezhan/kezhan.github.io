/* Les dessins de La note en vrai, en SVG, faits pour le jeu : Mila la merlette, l'établi de la cuisine, la grande échelle des notes, l'aiguille. Rien à télécharger. */
(function (R) {
  'use strict';
  var N = R.Notes || require('./notes.js'), D = {}, E = D.E = '#23324a', S = D.S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', S2 = ' stroke="' + E + '" stroke-width="2.200" stroke-linejoin="round" stroke-linecap="round"';
  D.TONS = { corde: '#ff8a5b', bouteille: '#3fa9d8', paille: '#ffc23d', regle: '#8a72e0', verre: '#35b593', carte: '#ff8a5b', melange: '#8a72e0', oreille: '#35b593', ecoute: '#3fa9d8', histoires: '#ffc23d' };
  // une couleur par note, la même partout : clavier, échelle, cartes
  D.NOTES = ['#ff6b5e', '#ff8a4f', '#ffa63d', '#ffc02e', '#f3d33a', '#7ecb5f', '#4cc08a', '#36b8b0', '#3fa9d8', '#5a8fe6', '#8a72e0', '#c26bd0'];
  D.couleur = function (m) { return D.NOTES[((Math.round(m) % 12) + 12) % 12]; };
  var p = D.p = function (d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }, t = D.t = function (d, l, c, o) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + l + '" stroke-linecap="round" stroke-linejoin="round"' + (o || '') + '/>'; },
    c = D.c = function (x, y, r, f, o) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (o || '') + '/>'; }, e = D.e = function (x, y, a, b, f, o) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + f + '"' + (o || '') + '/>'; },
    r = D.r = function (x, y, l, h, q, f, o) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="' + q + '" fill="' + f + '"' + (o || '') + '/>'; }, x = D.x = function (a, b, s, m, o) { return '<text x="' + a + '" y="' + b + '" font-size="' + s + '" text-anchor="middle"' + (/fill=/.test(o || '') ? '' : ' fill="' + E + '"') + (o || '') + '>' + m + '</text>'; };
  D.svg = function (b, s, k) { return '<svg viewBox="' + b + '" class="' + (k || '') + '" aria-hidden="true" focusable="false">' + s + '</svg>'; };
  function g(a, s) { return '<g transform="' + a + '">' + s + '</g>'; }
  D.g = g;
  D.defs = function () {
    function lin(id, a, b, h) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (h ? 1 : 0) + '" y2="' + (h ? 0 : 1) + '"><stop offset="0" stop-color="' + a + '"/><stop offset="1" stop-color="' + b + '"/></linearGradient>'; }
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('nBois', '#f0b878', '#cf8644') + lin('nBois2', '#c57a3a', '#95531f') + lin('nMur', '#fff3d9', '#ffe1bd') + lin('nPlume', '#4a5a78', '#2b3852') + lin('nEau', '#8fdcf5', '#3fa9d8') + lin('nVerre', '#ffffff', '#cfeaf2', 1) + lin('nAcier', '#fbfdff', '#b4c4d6', 1) + lin('nCiel', '#bfe8f5', '#eefaf2') + lin('nBec', '#ffc94d', '#f29a2e') + lin('nBoite', '#ffb08a', '#f0764a') + lin('nOr', '#ffe28a', '#efab2a')
      + '<radialGradient id="nHalo"><stop offset="0" stop-color="#fff8d8" stop-opacity=".95"/><stop offset="1" stop-color="#fff8d8" stop-opacity="0"/></radialGradient></defs></svg>';
  };

  /* ---------- Mila, la merlette qui siffle ---------- */
  D.mila = function (h) {
    var bravo = h === 'bravo', ecoute = h === 'ecoute';
    return D.svg('-70 -70 140 140', e(0, 62, 34, 5, 'rgba(35,50,74,.2)') + t('M-12 46V60M-20 62L-12 58L-4 62M14 46V60M6 62L14 58L22 62', 4, '#e08a26') + p('M-36 20Q-62 22-66 40Q-50 40-34 34Z', '#2b3852', S)
      + '<g class="corps">' + p('M-40 12Q-42-46 2-50Q44-48 42 4Q42 48 2 50Q-38 48-40 12Z', 'url(#nPlume)', S) + p('M-16 26Q4 2 30 22Q26 44 4 46Q-14 44-16 26Z', '#7585a6') + t('M-4 28l6 5 6-5M8 38l5 4 5-4', 2, '#5b6b8c')
      + p(bravo ? 'M-34 4Q-66-20-62-42Q-42-36-22-10Z' : 'M-34 0Q-46 22-28 38Q-8 34-10 8Q-20-6-34 0Z', '#35445f', S) + p('M-4-50Q-10-64-2-66Q2-60 4-52M6-50Q8-62 16-60Q14-54 12-49', '#2b3852', S2)
      + (bravo ? t('M2-20Q9-30 16-20', 4, '#ffd75e') : c(10, -20, 11.5, '#ffd75e', S2) + c(10, -20, 8, '#fff') + c(ecoute ? 12 : 11, ecoute ? -23 : -19, 5.2, E) + c(ecoute ? 14 : 13, -23, 1.900, '#fff'))
      + (bravo ? p('M30-20L62-26L34-10Z', 'url(#nBec)', S2) + p('M32-9L56-2L32 0Z', '#e08a26', S2) : p('M31-19Q50-18 60-9Q46-4 31-5Z', 'url(#nBec)', S2) + t('M33-11Q46-11 57-9', 2, '#b86a14')) + e(20, -4, 6, 4, '#ff9d92', ' opacity=".75"') + '</g>' + (bravo ? g('translate(50 -46)', D.croche('#ff6b5e')) + g('translate(28 -60) scale(.7)', D.croche('#3fa9d8')) : ecoute ? t('M-50-30Q-58-20-50-10M-58-38Q-70-20-58-2', 4, '#35b593') : ''), 'mila');
  };
  D.croche = function (k) { return e(-3, 6, 6, 4.500, k, S2 + ' transform="rotate(-18 -3 6)"') + t('M2.500 4V-13Q10-11 11-3', 3); };

  /* ---------- l'établi : une cuisine claire. Il continue hors du cadre, sur un écran haut ou large ---------- */
  D.etabli = function (y) {
    var i, s = r(-600, -600, 1560, 600 + y, 0, 'url(#nMur)'); for (i = -8; i < 20; i++) s += r(i * 48 - 20, y - 48, 45, 45, 5, i % 2 ? '#fff9ea' : '#ffefd2'); return s + r(-600, y, 1560, 18, 0, 'url(#nBois)', S) + r(-600, y + 18, 1560, 700, 0, '#b4692f') + r(-600, y + 18, 1560, 7, 0, '#8f4d1c', ' opacity=".5"');
  };
  D.ONDE = function (x0, x1, y, a, n) { var d = 'M' + x0 + ' ' + y, i; for (i = 1; i <= 28; i++) d += 'L' + (x0 + (x1 - x0) * i / 28).toFixed(1) + ' ' + (y + a * Math.sin(Math.PI * n * i / 28)).toFixed(1); return d; };
  function souffle(X, Y) { return '<g class="souffle">' + t('M' + X + ' ' + Y + 'q14-7 26 0t26 0M' + (X + 4) + ' ' + (Y - 13) + 'q12-6 22 0t22 0', 4, '#7cc7e6') + '</g>'; }
  D.bouche = function (X, Y, k) { return g('translate(' + X + ' ' + Y + ') scale(' + (k || 1) + ')', p('M-66 22L-70 62H-24L-28 26Z', '#f6c79c', S) + p('M-82 50Q-48 40-14 52L-8 76H-92Z', '#35b593', S) + p('M-46-50Q-12-46-8-18Q3-13 0-6Q-2-3-2-3Q8-2 6 4Q8 10 0 11Q0 24-14 28Q-40 36-62 24Q-84 8-80-18Q-74-50-46-50Z', '#f6c79c', S) + p('M-6-26Q-24-24-34-32Q-36-14-46-10Q-46 4-54 14Q-60 24-66 24Q-90 8-86-20Q-78-58-44-57Q-10-56-6-26Z', '#7a4a28', S) + e(-44, 0, 6, 8, '#f6c79c', S2) + p('M-2-3Q8-3 6 4Q8 10-1 11Q-7 4-2-3Z', '#ef8a82', S2) + t('M-24-14Q-19-19-13-14', 3.4) + e(-20, 9, 7, 5, '#f7a59b', ' opacity=".8"')); };
  function cuillere(X, Y, a) { return '<g class="cuillere" style="transform-origin:' + (X + 80) + 'px ' + (Y - 50) + 'px">' + g('translate(' + X + ' ' + Y + ') rotate(' + a + ')', e(0, 0, 17, 12, 'url(#nBois)', S) + r(14, -4.500, 92, 9, 4, 'url(#nBois)', S)) + '</g>'; }
  function cote(x0, x1, y, m) { return t('M' + x0 + ' ' + y + 'H' + x1 + 'M' + x0 + ' ' + (y - 6) + 'V' + (y + 6) + 'M' + x1 + ' ' + (y - 6) + 'V' + (y + 6), 3, '#a3440f') + r((x0 + x1) / 2 - 42, y - 14, 84, 27, 13, '#fffaf0', S2) + x((x0 + x1) / 2, y + 6, 18, m); }

  // la corde : une boîte et deux crayons, ou un manche. frac : la part qui vibre ; long : ce qui est écrit
  D.corde = function (o) {
    var x0 = 62, x1 = 312, xb = x1 - (x1 - x0) * o.frac, boite = o.mat === 'boite', y = boite ? 100 : 98, s = D.etabli(184), marques = (o.marques || []).map(function (q) { var X = x1 - (x1 - x0) * q.frac; return t('M' + X.toFixed(1) + ' ' + (y + 12) + 'V' + (y + 50), 3, q.ici ? '#a3440f' : '#8a5a2a') + c(X, y + 58, 12, q.c, S2) + x(X, y + 62.500, q.nom.length > 3 ? 8.5 : 12.5, q.nom); }).join('');
    if (boite) s += p('M22 112H338L326 186H34Z', 'url(#nBoite)', S) + p('M22 112L44 96H316L338 112Z', '#c4562c', S) + p('M52 110L62 101H298L308 110Z', '#6d2c12');
    else s += (o.mat === 'ukulele' ? p('M196 60Q236 34 268 62Q330 40 342 100Q330 164 268 146Q236 170 196 142Q178 100 196 60Z', 'url(#nBois)', S) : p('M190 52Q232 22 264 56Q336 28 348 100Q336 176 264 150Q232 182 190 150Q172 100 190 52Z', 'url(#nBois)', S)) + c(238, 100, 24, '#5a2c12', S) + p('M8 84H226V116H8Z', 'url(#nBois2)', S) + p('M-20 80H10V120H-20Z', '#7d421a', S) + [0, 1, 2, 3, 4, 5].map(function (i) { return t('M' + (x1 - (x1 - x0) / Math.pow(2, i / 12)).toFixed(1) + ' 85V115', 2.6, '#f6e3c0'); }).join('') + r(304, 84, 12, 34, 4, '#5a2c12', S) + t('M10 90H308M10 106H308M10 112H308', 1.4, '#f6e3c0', ' opacity=".7"');
    s += marques + t('M' + (boite ? 24 : 4) + ' ' + (boite ? 108 : y) + 'L' + x0 + ' ' + y + 'H' + xb.toFixed(1), boite ? 5 : 3.4, boite ? '#8a72e0' : '#e9f0fa', ' opacity=".55"') + (boite ? t('M' + x1 + ' ' + y + 'L336 108', 5, '#8a72e0', ' opacity=".55"') : '')
      + t(D.ONDE(xb, x1, y, 0, 1), boite ? 9 : 6, E, ' class="fil" data-x0="' + xb.toFixed(1) + '" data-x1="' + x1 + '" data-y="' + y + '"') + t(D.ONDE(xb, x1, y, 0, 1), boite ? 5 : 3, boite ? '#8a72e0' : '#fff', ' class="fil" data-x0="' + xb.toFixed(1) + '" data-x1="' + x1 + '" data-y="' + y + '"');
    function crayon(X, k) { return g('translate(' + X.toFixed(1) + ' ' + (y + 8) + ')', p('M-6-28H6V22L0 34L-6 22Z', k, S2) + p('M-6 22H6L0 34Z', '#f6dfbe', S2) + p('M-2 30H2L0 34Z', E) + r(-6, -34, 12, 8, 3, '#ff9d92', S2)); }
    s += boite ? crayon(xb, '#ffc23d') + crayon(x1, '#35b593') : o.frac < 0.995 || o.mat === 'guitare' ? g('translate(' + xb.toFixed(1) + ' ' + (y - 2) + ')', p('M-10 4Q-12-8-9-52H13Q14-8 10 4Q0 10-10 4Z', '#f6c79c', S) + p('M-5 0Q0-8 6 0Q5 6 0 6Q-5 6-5 0Z', '#ffe6d4', S2)) : '';
    return s + (o.ecrit ? cote(xb, x1, boite ? 62 : 38, o.ecrit) : '') + (o.pince ? '<g class="pince">' + g('translate(' + ((xb + x1) / 2).toFixed(0) + ' ' + (y + 2) + ')', p('M-8 6Q-4-4 4 2L30 34Q36 48 22 52L-4 26Q-12 16-8 6Z', '#f6c79c', S) + p('M-6 6Q-3 0 2 3L4 9Q-1 13-6 6Z', '#ffe6d4', S2)) + '</g>' : '');
  };

  // la bouteille ; eau : de 0 à 1 ; geste : souffler ou taper
  D.bouteille = function (o) {
    var y = 206 - 128 * o.eau, forme = 'M132 206Q124 206 124 196V108Q124 92 142 80Q152 72 152 58V40H188V58Q188 72 198 80Q216 92 216 108V196Q216 206 208 206Z', verre = o.mat === 'verre', s = D.etabli(200);
    s += e(170, 206, 62, 7, 'rgba(35,50,74,.22)') + '<clipPath id="nDans"><path d="' + forme + '"/></clipPath>' + p(forme, verre ? '#bfe6cf' : '#eaf7fb', ' opacity=".72"') + '<g clip-path="url(#nDans)">' + (o.eau ? r(110, y, 120, 140, 0, 'url(#nEau)') + '<g class="vaguelette">' + p('M96 ' + y + 'q9-5 18 0t18 0t18 0t18 0t18 0t18 0t18 0t18 0V' + (y + 8) + 'H96Z', '#d5f4fd') + '</g>' : '') + '</g>';
    if (o.geste !== 'tape' && o.air !== false) { var n = Math.max(3, Math.round(13 * (1 - o.eau))), i, X, Y; s += '<g class="air">'; for (i = 0; i < n; i++) { X = 138 + (i * 37) % 64; Y = 98 + ((i * 0.618 + 0.2) % 1) * Math.max(4, y - 110); s += c(X, Y, 4, '#ffb45e', S2 + ' opacity=".9"'); } s += c(170, 66, 4, '#ffb45e', S2) + '</g>'; }
    s += p(forme, 'none', S) + r(148, 34, 44, 9, 4, verre ? '#9fd4b6' : '#d5eaf2', S) + t('M136 116V178', 6, '#fff', ' opacity=".75"') + (verre ? '' : t('M126 132H214M126 176H214', 2, '#a9cbd8'));
    if (o.geste === 'tape') s += '<g class="ding">' + t('M224 128q8 10 0 20M234 120q14 18 0 36M116 128q-8 10 0 20M106 120q-14 18 0 36', 4, '#ff8a5b') + '</g>' + cuillere(234, 150, -14); else s += D.bouche(136, 30, 0.8) + souffle(152, 28);
    if (o.verse) s += '<g class="verse">' + p('M262 60L312 44L322 88Q302 100 280 94Z', '#fff', S) + p('M268 72L317 62L322 88Q302 100 280 94Z', 'url(#nEau)') + '</g>';
    return s + (o.vibre ? r(268, 112, 82, 58, 14, '#fffaf0', S2) + x(309, 135, 14, 'Vibre :') + x(309, 157, 19, o.vibre, ' fill="#a3440f"') : '');
  };

  // les pailles : l [[note, longueur en cm, faite]], ici : celle qu'on fait
  D.pailles = function (o) {
    var k = 8.4, s = D.etabli(206), W = o.l.length; s += r(8, 28, 26, 182, 5, '#ffe28a', S); for (var i = 0; i <= 20; i++) s += t('M34 ' + (204 - i * k).toFixed(1) + 'H' + (i % 5 ? 28 : 21), 1.8) + (i % 5 ? '' : x(15, (208 - i * k).toFixed(1), 10.500, i));
    s += o.l.map(function (q, i) { var X = 78 + i * 58, h = q[1] * k, ici = o.ici === i, w = 10 + (o.large || 6) * 1.1, f = q[2] || ici; return '<g opacity="' + (f || o.ici === undefined ? 1 : 0.35) + '">' + r(X - w / 2, 204 - h, w, h, 3, D.couleur(q[0]), S) + r(X - w / 2 + 3, 208 - h, 3.500, h - 18, 2, '#fff', ' opacity=".6"') + e(X, 204 - h, w / 2, 3.500, '#5a3a20', S2) + p('M' + (X - w / 2 - 3) + ' 194Q' + X + ' 188 ' + (X + w / 2 + 3) + ' 194V207H' + (X - w / 2 - 3) + 'Z', '#5fa64a', S2) + '</g>' + r(X - 25, 204 - h - 48, 50, 38, 11, '#fffaf0', S2 + (ici ? '' : ' opacity=".9"')) + x(X, 204 - h - 32, 14, N.nom(q[0])) + x(X, 204 - h - 16, 14, N.cm(q[1]), ' fill="#a3440f"'); }).join('');
    if (o.outils) s += g('translate(290 150)', t('M-20-40L22 24M20-40L-22 24', 8, '#b4c4d6') + t('M-20-40L22 24M20-40L-22 24', 2, '#fff') + c(-24, 32, 13, 'none', ' stroke="#ff6b5e" stroke-width="8"') + c(24, 32, 13, 'none', ' stroke="#ff6b5e" stroke-width="8"')) + e(304, 206, 30, 14, '#5fa64a', S);
    else if (o.ici !== undefined) s += g('translate(282 92) scale(-1 1)', D.bouche(0, 0, 0.85)) + t('M272 92q-14-7-26 0t-22 0', 4, '#7cc7e6', ' class="souffle"');
    return s;
  };

  D.regle = function (o) {
    var L = o.long * 12.5, X = 150 + L; return p('M-600 118H150V900H-600Z', '#b4692f') + r(-600, 112, 756, 22, 5, 'url(#nBois)', S) + p('M118 134V900M20 134V900', 'none', ' stroke="#8f4d1c" stroke-width="3" opacity=".5"') + [-26, 26].map(function (a) { return t('M150 106Q' + (150 + L * 0.6) + ' ' + (106 + a * 0.25) + ' ' + (X - 2) + ' ' + (106 + a), 9, '#8a72e0', ' opacity=".22" class="fan"'); }).join('')
      + '<g class="lame">' + r(58, 98, 92 + L, 13, 3, '#b9a8f5', S) + Array.from({ length: Math.floor((90 + L) / 12.5) }).map(function (_, i) { return t('M' + (64 + i * 12.5) + ' 100V' + (i % 5 ? 104 : 107), 1.6); }).join('') + '</g>' + p('M20 50Q56 36 90 58L112 82Q118 96 106 100L66 98Q30 98 14 92Z', '#f6c79c', S) + t('M74 84L98 88M66 72L96 76', 2.500) + cote(150, X, 176, N.cm(o.long) + ' cm') + D.g('translate(' + (X - 6) + ' 82)', p('M-7 14Q-10 2-6-26H10Q14 0 8 14Q0 20-7 14Z', '#f6c79c', S) + p('M-3 11Q0 5 5 11Q3 16 0 16Z', '#ffe6d4', S2));
  };
  D.verre = function (o) {
    function un(X, eau, ici) { var y = 200 - 100 * eau, f = 'M' + (X - 38) + ' 88L' + (X - 30) + ' 194Q' + (X - 29) + ' 202 ' + (X - 20) + ' 202H' + (X + 20) + 'Q' + (X + 29) + ' 202 ' + (X + 30) + ' 194L' + (X + 38) + ' 88Z'; return e(X, 204, 42, 6, 'rgba(35,50,74,.2)') + p(f, '#eefafc', ' opacity=".8"') + '<clipPath id="nV' + X + '"><path d="' + f + '"/></clipPath>' + (eau ? '<g clip-path="url(#nV' + X + ')">' + r(X - 50, y, 100, 120, 0, 'url(#nEau)') + e(X, y, 38, 5, '#d5f4fd') + '</g>' : '') + p(f, 'none', S) + e(X, 88, 38, 7, '#fff', S2 + ' opacity=".85"') + t('M' + (X - 24) + ' 108L' + (X - 19) + ' 178', 5, '#fff', ' opacity=".8"') + (ici ? '<g class="ding">' + t('M' + (X - 50) + ' 118q-9 12 0 24M' + (X - 62) + ' 108q-16 22 0 44', 4, '#ff8a5b') + '</g>' : ''); }
    return D.etabli(196) + un(104, 0, false) + un(214, o.eau, true) + cuillere(262, 132, -20) + (o.verse ? '<g class="verse">' + p('M252 20L302 6L312 48Q292 60 270 54Z', '#fff', S) + p('M258 32L307 23L312 48Q292 60 270 54Z', 'url(#nEau)') + '</g>' : '');
  };

  /* ---------- les petites images des sons : 48 × 48, centrées ---------- */
  var IC = {
    chat: function () { return p('M-15-6L-17-20L-6-13H6L17-20L15-6Q19 14 0 16Q-19 14-15-6Z', '#f2a04e', S2) + t('M-9-2Q-6-5-3-2M3-2Q6-5 9-2M-4 7Q0 10 4 7M-10 5H-20M10 5H20', 2) + p('M-2 3H2L0 6Z', '#d8564a'); },
    bateau: function () { return p('M-21 5H21L14 17H-15Z', '#e0573f', S2) + r(-11, -6, 20, 11, 2, '#fff', S2) + r(-4, -18, 8, 12, 2, '#3fa9d8', S2) + t('M8-14q6-4 10 0M9-8q6-2 9 1', 2) + t('M-22 19q6-4 11 0t11 0t11 0t11 0', 2.400, '#3fa9d8'); },
    courant: function () { return r(-15, -9, 30, 26, 4, '#8fa3ba', S2) + t('M-8-9V-18M8-9V-18', 3.400) + t('M-9-3V12M-3-3V12M3-3V12M9-3V12', 1.6) + p('M3-8L-6 6H0L-3 17L8 1H2L6-8Z', '#ffd23f', S2); },
    homme: function () { return p('M-14-4Q-14-20 0-20Q14-20 14-4V4Q14 18 0 18Q-14 18-14 4Z', '#e8b184', S2) + p('M-15-6Q-14-22 0-22Q14-22 15-6Q6-14-6-12Q-12-12-15-6Z', '#5b3a22', S2) + p('M-14 4Q-14 20 0 20Q14 20 14 4Q8 10 0 7Q-8 10-14 4Z', '#5b3a22', S2) + c(-5, -3, 1.900, E) + c(5, -3, 1.900, E) + e(0, 11, 4, 3, '#a33a35'); },
    femme: function () { return p('M-17 16Q-22-22 0-22Q22-22 17 16Q8 18 0 14Q-8 18-17 16Z', '#8a4b2a', S2) + p('M-11-4Q-8-12 4-12Q11-10 11-2V4Q10 15 0 15Q-11 14-11 4Z', '#f6c79c', S2) + c(-4, 0, 1.900, E) + c(5, 0, 1.900, E) + e(0, 8, 3.400, 2.800, '#c8403d'); },
    abeille: function () { return e(-3, -11, 8, 10, '#e4f6fc', S2 + ' transform="rotate(-18 -3 -11)"') + e(8, -11, 7, 9, '#e4f6fc', S2 + ' transform="rotate(18 8 -11)"') + e(0, 4, 17, 11, '#ffc93c', S2) + t('M-5-6V14M3-7V15', 4.500) + c(12, 1, 1.900, E) + t('M14-6q3-6 6-6', 2); },
    vuvuzela: function () { return g('rotate(-28)', p('M-20-3L10-5Q18-7 21-13V13Q18 7 10 5L-20 3Z', '#ff6b5e', S2) + r(-23, -4, 5, 8, 2, '#ffd23f', S2)) + t('M20-20l4-3M23-13h4', 2.400); },
    ukulele: function () { return g('rotate(38)', r(-3, -24, 6, 24, 2, '#95531f', S2) + p('M-8 0Q-3-4 0-3Q3-4 8 0Q9 5 7 7Q14 12 9 18Q0 24-9 18Q-14 12-7 7Q-9 5-8 0Z', 'url(#nBois)', S2) + c(0, 8, 3.600, '#5a2c12') + t('M0-22V16', 1.500, '#fff')); },
    enfant: function () { return p('M-14 0Q-14-18 0-18Q14-18 14 0Q14 16 0 16Q-14 16-14 0Z', '#c98a5a', S2) + p('M-15-1Q-17-20 0-21Q17-20 15-1Q10-10 0-10Q-10-10-15-1Z', '#2d2320', S2) + c(-5, 1, 2, E) + c(5, 1, 2, E) + e(0, 9, 4, 3.400, '#a33a35'); },
    bebe: function () { return c(0, 0, 17, '#f9d3b4', S2) + t('M-10-4L-4-1M10-4L4-1M0-17q4-6 0-8', 2.400) + e(0, 8, 6, 5, '#b13b3b', S2) + p('M-11 2Q-14 8-11 9Q-8 8-11 2ZM11 2Q14 8 11 9Q8 8 11 2Z', '#6fc4ea', S2); },
    telephone: function () { return p('M-17 2H17L20 17H-20Z', '#35b593', S2) + c(0, 9, 5.500, '#fff', S2) + p('M-22-8Q-20-18 0-18Q20-18 22-8Q22-2 15-2Q10-2 10-8H-10Q-10-2-15-2Q-22-2-22-8Z', '#1f8f72', S2); },
    diapason: function () { return t('M-7-20V-4Q-7 4 0 4Q7 4 7-4V-20M0 4V20', 8) + t('M-7-20V-4Q-7 4 0 4Q7 4 7-4V-20M0 4V20', 4, '#ffcf52') + t('M-15-18q-4 6 0 12M15-18q4 6 0 12', 2.200); },
    moustique: function () { return e(-7, -9, 12, 5, '#dff1f7', S2 + ' transform="rotate(-30 -7 -9)"') + e(8, -10, 12, 5, '#dff1f7', S2 + ' transform="rotate(30 8 -10)"') + e(-6, 4, 12, 4.500, '#8a72e0', S2 + ' transform="rotate(18 -6 4)"') + c(8, 0, 6, '#6a55c4', S2) + t('M13 2L22 9M0 7L4 18M-6 8L-8 19M4 5L12 16', 2) + c(10, -1, 1.600, '#fff'); },
    coucou: function () { return p('M-20 14Q-12-14 6-14Q18-14 18-3Q18 12-2 13Z', '#9fb0c4', S2) + p('M-10 12Q2 0 14 6Q8 14-2 13Z', '#fff', S2) + t('M-1 8h8M1 11h6', 1.700) + c(9, -6, 2.200, E) + p('M17-6L25-3L17 0Z', '#ffc23d', S2) + p('M-20 14L-26 20L-14 13Z', '#6f8098', S2); },
    merle: function () { return p('M-18 14Q-14-16 4-16Q18-15 17-1Q16 15-4 15Z', '#2b3852', S2) + c(6, -5, 4, '#ffd75e') + c(6, -5, 2, E) + p('M16-6L27-3L16 1Z', '#f7a531', S2) + p('M-18 14L-27 18L-13 15Z', '#2b3852', S2); }
  };
  D.image = function (id) { return IC[id](); };

  /* ---------- la grande échelle : un demi-ton tous les 36 pixels, l'aiguille reste au milieu ---------- */
  D.PAS = 36; D.BAS = 14; D.HAUT = 111; D.H = 286;
  D.X = function (m) { return (m - D.BAS) * D.PAS; };
  D.echelle = function (but) {
    var s = '', m, X, L = D.X(D.HAUT), rangs = [30, 84, 138], PIANO = [21, 108], Y = 186, i;
    s += r(-900, 0, L + 1800, 166, 0, 'url(#nCiel)') + r(-900, 164, L + 1800, 24, 0, '#fff6df');
    for (m = 24; m <= 108; m += 12) s += r(D.X(m) - 18, 0, 36, 166, 0, '#fff', ' opacity=".5"');
    N.SONS.forEach(function (q) { var a = D.X(N.midi(q.de)), b = Math.min(L + 200, D.X(N.midi(q.a))); s += r(a - 12, rangs[q.rang] - 5, b - a + 24, 10, 5, '#23324a', ' opacity=".13" data-plage="' + q.id + '"'); });
    // ce qu'on compte, en hertz
    [20, 30, 50, 70, 100, 150, 200, 300, 400, 500, 700, 1000, 1500, 2000, 3000, 4000].forEach(function (f) { var q = D.X(N.midi(f)); s += t('M' + q.toFixed(1) + ' 166V173', 2) + x(q.toFixed(1), 185, 12.500, N.ecrire(f, 0) + (f === 100 || f === 1000 ? ' Hz' : '')); });
    // le piano : une touche tous les demi-tons ; les blanches s'élargissent sous les noires
    s += r(-900, Y, L + 1800, 100, 0, '#3a2a22'); var blancs = [], bl = [0, 2, 4, 5, 7, 9, 11];
    for (m = PIANO[0]; m <= PIANO[1]; m++) if (!N.noire(m)) blancs.push(m);
    blancs.forEach(function (m) { var k = m % 12, a = D.X(m) - (N.noire(m - 1) && m > 21 ? 36 : 18), b = D.X(m) + (N.noire(m + 1) && m < 108 ? 36 : 18), n = bl.indexOf(k); s += '<g data-touche="' + m + '">' + r(a + 1, Y, b - a - 2, 96, 5, m === 60 ? '#ffe28a' : '#fffdf6', S2) + c(D.X(m), Y + 78, 12, D.couleur(m), S2) + x(D.X(m), Y + 82.500, 13, N.nom(m)) + (m === 60 ? p('M' + (D.X(m) - 7) + ' ' + (Y + 50) + 'l7 8 7-8Z', '#a3440f') : '') + '</g>'; });
    for (m = 22; m < 108; m++) if (N.noire(m)) s += '<g data-touche="' + m + '">' + r(D.X(m) - 15, Y - 1, 30, 58, 5, '#23324a', S2) + r(D.X(m) - 10, Y + 3, 20, 44, 4, '#42557a') + '</g>';
    N.SONS.forEach(function (q) { X = D.X(N.midi(q.ici)); s += '<g data-son="' + q.id + '" transform="translate(' + X.toFixed(1) + ' ' + rangs[q.rang] + ')">' + c(0, 0, 25, '#fffaf0', S2) + g('scale(.82)', D.image(q.id)) + '</g>'; });
    if (but) s += g('translate(' + D.X(but).toFixed(1) + ' ' + (Y + 22) + ')', '<g class="saute">' + c(0, 0, 13, '#ff6b5e', S2) + p('M0-7L2-2L7-2L3 1.500L4.500 7L0 4L-4.500 7L-3 1.500L-7-2L-2-2Z', '#fff') + '</g>'); return s;
  };

  /* ---------- l'aiguille : -100 à 100 centièmes ; null : rien d'entendu ---------- */
  D.jauge = function (o) {
    var a = o.ecart === null || o.ecart === undefined ? null : Math.max(-1, Math.min(1, o.ecart / 300)), v = a === null ? 0 : (a < 0 ? -1 : 1) * Math.pow(Math.abs(a), 0.55), z = v * 62, tol = Math.pow((o.tol || 35) / 300, 0.55) * 62;
    function arc(d, f, R, k, l) { var A = function (q) { q = (q - 90) * Math.PI / 180; return (110 + R * Math.cos(q)).toFixed(1) + ' ' + (106 + R * Math.sin(q)).toFixed(1); }; return t('M' + A(d) + 'A' + R + ' ' + R + ' 0 0 1 ' + A(f), l, k, ' stroke-linecap="butt"'); }
    return '<svg viewBox="0 0 220 122" aria-hidden="true">' + arc(-66, 66, 86, E, 25) + arc(-65, -tol, 86, '#7cc7e6', 19) + arc(tol, 65, 86, '#ffb08a', 19) + arc(-tol, tol, 86, '#6fd08c', 19) + (o.seule ? '' : t('M16 106V88M10 96L16 88L22 96', 4, '#ff8a5b', ' transform="translate(188 8)"') + t('M16 88V106M10 98L16 106L22 98', 4, '#3fa9d8', ' transform="translate(0 8)"'))
      + g('rotate(' + z.toFixed(1) + ' 110 106)', '<g class="fleche">' + p('M104 106L110 26L116 106Z', a === null ? '#b9c3d0' : Math.abs(o.ecart) <= (o.tol || 35) ? '#2c9a55' : '#ff6b5e', S2) + '</g>') + c(110, 106, 11, '#fffaf0', S) + '</svg>';
  };

  /* ---------- les harmoniques : des tours sur un clavier ---------- */
  D.tours = function (l, seuls) {
    var s = r(-600, -600, 1560, 820, 0, 'url(#nCiel)') + r(-600, 206, 1560, 600, 0, '#ffe9c4') + t('M-600 206H960', 3); return s + [1, 2, 3, 4, 5, 6, 7, 8].map(function (k) {
      var X = 28 + (k - 1) * 43.500, a = l[k - 1] || 0, h = a * 130, q = N.harmonique(60, k), f = D.couleur(q.m); return (a ? r(X - 15, 206 - h, 30, h, 7, f, S) + r(X - 10, 212 - h, 5, Math.max(0, h - 14), 2, '#fff', ' opacity=".5"') + t(D.ONDE(X - 13, X + 13, 190 - h, 5, k), 2.500, E, ' class="petite"') : r(X - 15, 192, 30, 14, 6, '#fff', S2 + ' stroke-dasharray="4 4" opacity=".7"')) + x(X, 224, 14, k === 7 ? 'la ♯' : q.nom) + x(X, 239, 12, N.ecrire(q.f, 0), ' fill="#5b4a33"');
    }).join('') + (seuls ? '' : '');
  };

  /* ---------- un petit clavier : les touches demandées, chacune un vrai bouton ---------- */
  D.piano = function (o) {      // de, a : touches ; allume : { touche: couleur } ; bouton : cliquable
    var b = [], m, W = 44, s = '', X = {}, n = 0; for (m = o.de; m <= o.a; m++) if (!N.noire(m)) { X[m] = n++ * W; b.push(m); } else X[m] = n * W - 13;
    b.forEach(function (m) { s += '<g ' + (o.bouton ? 'role="button" tabindex="0" ' : '') + 'data-note="' + m + '" aria-label="' + N.nom(m) + '">' + r(X[m] + 1, 2, W - 2, 118, 7, o.allume && o.allume[m] ? o.allume[m] : '#fffdf6', S2) + c(X[m] + 22, 98, 14, D.couleur(m), S2) + x(X[m] + 22, 103, 14.500, N.nom(m)) + '</g>'; });
    for (m = o.de; m <= o.a; m++) if (N.noire(m)) s += '<g data-note="' + m + '" aria-label="' + N.nom(m) + '">' + r(X[m], 1, 26, 66, 5, o.allume && o.allume[m] ? o.allume[m] : '#23324a', S2) + '</g>';
    return '<svg class="piano" viewBox="0 0 ' + n * W + ' 122" ' + (o.bouton ? 'role="group" aria-label="Un petit piano"' : 'aria-hidden="true"') + '>' + s + '</svg>';
  };

  /* ---------- les images des cartes de l'accueil et des histoires ---------- */
  D.vue = function (id) {
    var s = { corde: function () { return D.corde({ mat: 'boite', frac: 0.75 }); }, bouteille: function () { return D.bouteille({ mat: 'verre', eau: 0.4 }); }, paille: function () { return D.pailles({ l: [[72, 16.2, 1], [74, 14.4, 1], [76, 12.8, 1]], outils: true }); }, regle: function () { return D.regle({ long: 10 }); }, verre: function () { return D.verre({ eau: 0.5 }); }, melange: function () { return D.tours(N.TIMBRES.piano.l); },
      oreille: function () { return r(0, 0, 360, 240, 0, 'url(#nCiel)') + D.nichoir(80, 160, '#ff8a5b') + D.nichoir(180, 116, '#ffc23d') + D.nichoir(280, 72, '#8a72e0'); }, ecoute: function () { return r(0, 0, 360, 240, 0, '#d9f0f7') + '<svg x="50" y="40" width="260" height="150" viewBox="0 0 220 122">' + D.jauge({ ecart: 0 }).replace(/^<svg[^>]*>|<\/svg>$/g, '') + '</svg>'; },
      histoires: function () { return D.histoire('ut'); } }[id](); return D.svg('0 0 360 240', s);
  };
  D.nichoir = function (X, Y, k) { return t('M' + X + ' ' + (Y + 30) + 'V260', 8, '#a8693a') + r(X - 26, Y - 18, 52, 52, 6, k, S) + p('M' + (X - 36) + ' ' + (Y - 14) + 'L' + X + ' ' + (Y - 46) + 'L' + (X + 36) + ' ' + (Y - 14) + 'Z', '#95531f', S) + c(X, Y + 6, 13, '#3c2412', S); };
  D.histoire = function (id) {
    if (id === 'ut') return r(0, 0, 360, 240, 0, '#f4dfb4') + r(-600, -600, 1560, 1440, 0, '#f4dfb4') + r(14, 12, 332, 216, 10, '#fff7e2', S) + [0, 1, 2, 3, 4, 5].map(function (i) { var q = N.HYMNE[i], Y = 200 - i * 30; return t('M34 ' + (Y + 8) + 'H326', 1.600, '#d2a46a') + '<g data-note="' + (60 + [0, 2, 4, 5, 7, 9][i]) + '" role="button" tabindex="0" lang="la" aria-label="' + q[0] + '">' + r(24 + i * 26, Y - 22, 170, 30, 6, 'transparent') + r(34 + i * 26, Y - 12, 15, 15, 2, D.NOTES[[0, 2, 4, 5, 7, 9][i]], S2) + '<text x="' + (58 + i * 26) + '" y="' + (Y + 2) + '" font-size="19" fill="#5b3a1a"><tspan fill="#b2261c" font-size="23">' + q[0] + '</tspan>' + q[1] + '</text></g>'; }).join('');
    if (id === 'lettres') return r(-600, -600, 1560, 1440, 0, '#d9f0f7') + g('translate(26 34) scale(1)', D.piano({ de: 60, a: 71 }).replace('<svg class="piano"', '<svg width="308" height="122"')) + ['C', 'D', 'E', 'F', 'G', 'A', 'B'].map(function (q, i) { return c(48 + i * 44, 192, 18, D.NOTES[[0, 2, 4, 5, 7, 9, 11][i]], S) + x(48 + i * 44, 200, 22, q); }).join('');
    if (id === 'la440') return r(-600, -600, 1560, 1440, 0, '#ffe9c4') + g('translate(180 118) scale(3.600)', D.image('diapason')) + r(214, 88, 122, 50, 25, '#fffaf0', S) + x(275, 122, 30, '440 Hz', ' fill="#a3440f"') + [48, 92].map(function (q, i) { return c(q, 100 + i * 30, 22, ['#f6c79c', '#c98a5a'][i], S) + c(q - 7, 98 + i * 30, 2.500, E) + c(q + 7, 98 + i * 30, 2.500, E) + t('M' + (q - 7) + ' ' + (108 + i * 30) + 'q7 7 14 0', 3) + p('M' + (q - 32) + ' ' + (170 + i * 30) + 'Q' + (q - 28) + ' ' + (126 + i * 30) + ' ' + q + ' ' + (126 + i * 30) + 'Q' + (q + 28) + ' ' + (126 + i * 30) + ' ' + (q + 32) + ' ' + (170 + i * 30) + 'V260H' + (q - 32) + 'Z', ['#3fa9d8', '#8a72e0'][i], S); }).join('');
    return r(-600, -600, 1560, 1440, 0, '#dfe6fb') + r(-600, 196, 1560, 600, 0, 'url(#nBois)', S) + r(40, 96, 12, 100, 3, '#8fa3ba', S) + r(308, 96, 12, 100, 3, '#8fa3ba', S) + c(46, 92, 17, 'url(#nOr)', S) + c(314, 92, 17, 'url(#nOr)', S) + t('M66 92q11-34 22 0t22 0t22 0t22 0t22 0t22 0t22 0t22 0t22 0t22 0', 5, '#8a72e0') + p('M60 92l12-9-3 8 13-2-14 12 3-8Z', '#ffd23f', S2) + r(110, 140, 140, 40, 14, '#fffaf0', S) + x(180, 168, 24, '1 par seconde', ' textLength="122" lengthAdjust="spacingAndGlyphs"');
  };
  if (typeof module !== 'undefined') module.exports = D; else R.Traits = D;
})(typeof window !== 'undefined' ? window : global);
