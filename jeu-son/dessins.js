/* Les dessins du labo, en SVG : Écho la chauve-souris, les objets qui vibrent, les cercles de notes. Chaque scène tient dans 360 × 220. Rien à télécharger. */
(function (R) {
  'use strict';
  var D = {}, E = D.E = '#2b2140', S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"';
  D.TONS = ['#ff7a59', '#2fb5a5', '#ffc445', '#8f6be0', '#ff6f9f', '#4aa3ff', '#7cc35a', '#f0893a'];
  var p = D.p = function (d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }, t = D.t = function (d, l, c, o) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + l + '" stroke-linecap="round" stroke-linejoin="round"' + (o || '') + '/>'; },
    c = D.c = function (x, y, r, f, o) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (o || '') + '/>'; }, e = D.e = function (x, y, a, b, f, o) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + f + '"' + (o || '') + '/>'; },
    r = D.r = function (x, y, l, h, q, f, o) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="' + q + '" fill="' + f + '"' + (o || '') + '/>'; }, x = D.x = function (a, b, s, m, o) { return '<text x="' + a + '" y="' + b + '" font-size="' + s + '" text-anchor="middle"' + (o || '') + '>' + m + '</text>'; };
  D.svg = function (b, s, k) { return '<svg viewBox="' + b + '" class="' + (k || '') + '" aria-hidden="true" focusable="false">' + s + '</svg>'; };
  // une partie qui se touche : un vrai bouton pour le clavier et le lecteur d'écran
  D.g = function (id, nom, s, o) { return '<g data-g="' + id + '" role="button" tabindex="0" aria-label="' + nom + '"' + (o || '') + '>' + s + '</g>'; };
  D.defs = function () {
    function lin(id, a, b, h) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (h ? 1 : 0) + '" y2="' + (h ? 0 : 1) + '"><stop offset="0" stop-color="' + a + '"/><stop offset="1" stop-color="' + b + '"/></linearGradient>'; }
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('sBois', '#e9a55e', '#c0702f') + lin('sBois2', '#b8672c', '#874519') + lin('sAcier', '#f8fbff', '#a9b7cc', 1) + lin('sOr', '#ffe28a', '#eaa31e') + lin('sPoil', '#8f6be0', '#6243b4') + lin('sAile', '#6243b4', '#43298a') + lin('sRouge', '#ff8b6b', '#dd4c2c')
      + '<radialGradient id="sHalo"><stop offset="0" stop-color="#fff3c4" stop-opacity=".95"/><stop offset="1" stop-color="#fff3c4" stop-opacity="0"/></radialGradient></defs></svg>';
  };

  // l'établi continue hors du cadre : sur un écran haut ou large, la scène n'a pas de vide
  D.table = function (y) { return r(-500, y, 1360, 44, 0, 'url(#sBois)') + r(-500, y + 43, 1360, 700, 0, '#a45a24') + r(-500, y + 40, 1360, 5, 0, '#874519', ' opacity=".55"'); };

  /* ---------- Écho, la petite chauve-souris qui a de grandes oreilles ---------- */
  D.echo = function (h) {
    var bravo = h === 'bravo', ecoute = h === 'ecoute', aile = bravo ? 'M-26 6Q-58-44-74-52Q-70-34-78-24Q-64-22-66-8Q-52-10-48 6Q-36 4-28 22Z' : 'M-26 0Q-54-16-76 0Q-66 8-68 22Q-56 18-52 32Q-42 24-28 34Z';
    return D.svg('-84 -74 168 146', e(0, 64, 34, 5, 'rgba(43,33,64,.22)') + '<g class="aile-g">' + p(aile, 'url(#sAile)', S) + '</g><g class="aile-d" transform="scale(-1 1)">' + p(aile, 'url(#sAile)', S) + '</g>'
      + '<g class="corps">' + p('M-14 56Q-20 66-10 64L-4 56M14 56Q20 66 10 64L4 56', '#43298a', S) + p('M-32-18Q-46-64-26-68Q-8-64-6-34Z', 'url(#sPoil)', S) + p('M32-18Q46-64 26-68Q8-64 6-34Z', 'url(#sPoil)', S) + p('M-26-26Q-34-54-24-58Q-14-54-13-34Z', '#ffb3c7') + p('M26-26Q34-54 24-58Q14-54 13-34Z', '#ffb3c7')
      + e(0, 14, 38, 44, 'url(#sPoil)', S) + e(0, 32, 22, 22, '#cdb8f7') + (bravo ? t('M-24-2Q-16-13-8-2M8-2Q16-13 24-2', 4) : c(-15, -4, 11, '#fff', S) + c(15, -4, 11, '#fff', S) + c(-15 + (ecoute ? 4 : 1), -4 + (ecoute ? -3 : 1), 5.5, E) + c(15 + (ecoute ? 4 : 1), -4 + (ecoute ? -3 : 1), 5.5, E) + c(-12, -8, 2, '#fff') + c(18, -8, 2, '#fff'))
      + e(0, 8, 4, 3, E) + (bravo ? p('M-12 14Q0 32 12 14Z', '#7d2440', S) : ecoute ? e(0, 19, 4, 4, '#7d2440') : t('M-9 15Q0 23 9 15', 3.4)) + (bravo || !ecoute ? p('M-6 17L-4 23L-1 18.500M6 17L4 23L1 18.500', '#fff') : '') + e(-27, 8, 6, 4, '#ff8fb0', ' opacity=".8"') + e(27, 8, 6, 4, '#ff8fb0', ' opacity=".8"') + '</g>', 'echo');
  };

  /* ---------- la règle au bord de la table ---------- */
  D.PX = 14;                                                               // un centimètre de règle, en pixels du dessin
  // la forme d'une lame serrée d'un côté : k va de 0 (la table) à 1 (le bout)
  D.lame = function (cm, a) { var l = cm * D.PX, d = 'M60 112H150', i, k; for (i = 1; i <= 14; i++) { k = i / 14; d += 'L' + (150 + l * k * (1 - Math.abs(a) * 0.0008)).toFixed(1) + ' ' + (112 + a * k * k * (3 - k) / 2).toFixed(1); } return d; };
  D.regle = function (cm) {
    var i, m = ''; for (i = 0; i <= 6; i++) m += 'M' + (66 + i * 14) + ' 107V' + (i % 2 ? 111 : 114);
    var fan = [-30, -18, 18, 30].map(function (a) { return t(D.lame(cm, a * Math.min(1, cm / 9)), 9, '#ffc445', ' opacity=".2"'); }).join('');
    return p('M-500 118H150V900H-500Z', '#9a5220') + r(-500, 116, 654, 20, 6, 'url(#sBois)', S) + t('M10 126H60M84 128H128', 2, '#a75d25') + p('M-98 136V900M22 136V900M118 136V900', 'none', ' stroke="#6d3512" stroke-width="3" opacity=".5"')
      + '<g class="fan">' + fan + '</g>' + D.g('regle', 'La règle', r(60, 84, 90 + cm * D.PX, 56, 0, 'transparent') + t(D.lame(cm, 0), 17, E, ' class="lame"') + t(D.lame(cm, 0), 11, '#ffd75e', ' class="lame"')) + t(m, 2, '#8a5a10')
      + p('M112 78H140V104H112Z', 'url(#sRouge)', S) + r(120, 56, 12, 26, 4, 'url(#sAcier)', S) + t('M112 58H140', 6) + p('M108 100H146V110H108Z', '#dd4c2c', S)
      + t('M150 176H' + (150 + cm * D.PX) + 'M150 170V182M' + (150 + cm * D.PX) + ' 170V182', 3, '#6243b4') + x(Math.max(196, 150 + cm * D.PX / 2), 202, 19, Math.round(cm * 10) / 10 + ' cm', ' fill="#43298a"');
  };

  /* ---------- la corde sur sa caisse ---------- */
  D.ONDE = function (x0, x1, y, a, bosses) { var d = 'M' + x0 + ' ' + y, i, n = 24; for (i = 1; i <= n; i++) d += 'L' + (x0 + (x1 - x0) * i / n).toFixed(1) + ' ' + (y + a * Math.sin(Math.PI * bosses * i / n)).toFixed(1); return d; };
  D.corde = function (o) {
    var l = o.gros ? 7 : 3.4, x0 = o.doigt ? 182 : 66;
    return p('M26 62Q18 60 18 72V166Q18 180 32 180H328Q342 180 342 166V72Q342 60 334 62Q180 78 26 62Z', 'url(#sBois)', S) + p('M30 72Q180 88 330 72', 'none', ' stroke="#ffd9a0" stroke-width="3" opacity=".7"') + e(206, 142, 40, 24, '#5a2c12', S) + e(206, 142, 31, 17, '#3c1a0a')
      + r(60, 92, 9, 36, 3, '#874519', S) + r(294, 92, 9, 36, 3, '#874519', S) + (o.doigt ? t('M66 102H182', l + 1, E) + t('M66 102H182', l - 1, '#d9e2ef') : '')
      + D.g('corde', 'La corde', r(66, 70, 232, 66, 4, 'transparent') + t(D.ONDE(x0, 298, 102, 0, 1), l + 2.6, E, ' class="fil"') + t(D.ONDE(x0, 298, 102, 0, 1), l, o.gros ? '#f1b04a' : '#e9f0fa', ' class="fil"')) + t('M66 102H40M298 102H318', l + 1, E)
      + '<g transform="translate(38 102) rotate(' + o.crans * 24 + ')">' + c(0, 0, 15, 'url(#sOr)', S) + r(-22, -5, 44, 10, 5, 'url(#sOr)', S) + '</g>' + c(320, 102, 8, 'url(#sAcier)', S)
      + (o.doigt ? '<g transform="translate(182 100)">' + p('M-10 2Q-12-10-10-56H12Q14-8 10 2Q0 8-10 2Z', '#f3c6a0', S) + p('M-5-2Q0-10 6-2Q6 3 0 4Q-5 3-5-2Z', '#ffe6d4', ' stroke="' + E + '" stroke-width="2"') + p('M-16-54H18V-74H-16Z', '#4aa3ff', S) + '</g>' : '');
  };

  /* ---------- les boîtes à sons ---------- */
  // l : [{ id, c couleur, su onde déjà entendue (nombre de bosses), rang }] ; choisie : celle qu'on vient d'écouter
  D.boites = function (l, choisie) {
    var n = l.length, w = 340 / n, k = Math.min(1, w / 92); return D.table(176) + r(-500, 174, 1360, 7, 3, '#ffd9a0') + l.map(function (b, i) {
      var X = 10 + w * (i + 0.5), h = b.rang ? 0 : 1; return D.g('b' + b.id, 'Boîte ' + (i + 1), '<g transform="translate(' + X + ' 176) scale(' + k + ')" class="boite">' + (choisie === b.id ? c(0, -52, 58, 'url(#sHalo)') : '') + r(-44, -112, 88, 112, 0, 'transparent') + r(-38, -62, 76, 62, 8, b.c, S) + r(-7, -62, 14, 62, 0, '#fff', ' opacity=".55"') + r(-32, -48, 64, 34, 8, '#173b47', S)
        + (b.su ? t(D.ONDE(-27, 27, -31, 10, b.su), 3, '#8effd8') : x(0, -22, 24, '?', ' fill="#8effd8"')) + '<g class="couvercle" transform="' + (choisie === b.id ? 'translate(0 -12) rotate(-9)' : '') + '">' + r(-43, -76, 86, 18, 6, b.c, S) + p('M0-76Q-26-104-28-84Q-24-74 0-76Q26-104 28-84Q24-74 0-76Z', '#fff', S) + '</g>' + (b.rang ? c(30, -84, 16, '#ffc445', S) + x(30, -77, 20, b.rang) : '') + '</g>', h ? '' : ' class="rangee"'); }).join('');
  };

  /* ---------- la roue dentée qui claque sur une carte ---------- */
  D.DENTS = 20;
  D.roue = function () {
    var i, d = '', a, b, R1 = 72, R2 = 84; for (i = 0; i < 20; i++) { a = i * Math.PI / 10; [[-0.09, R1], [-0.05, R2], [0.05, R2], [0.09, R1]].forEach(function (q, j) { b = a + q[0]; d += (i || j ? 'L' : 'M') + (q[1] * Math.cos(b)).toFixed(1) + ' ' + (q[1] * Math.sin(b)).toFixed(1); }); }
    return D.table(196) + r(-500, 194, 1360, 6, 3, '#ffd9a0') + p('M112 200L140 106H160L188 200Z', 'url(#sBois2)', S) + '<g transform="translate(150 106)">' + c(0, 0, 88, '#ffc445', ' opacity=".0" class="flou"') + '<g class="roue">' + p(d + 'Z', 'url(#sOr)', S) + c(0, 0, 54, '#fff1c2', S) + [0, 72, 144, 216, 288].map(function (g) { return '<g transform="rotate(' + g + ')">' + r(-6, -56, 12, 52, 5, 'url(#sOr)', S) + '</g>'; }).join('') + c(0, -40, 7, '#ff7a59', S) + c(0, 0, 13, '#ff7a59', S) + '</g></g>'
      + p('M262 196V112H278V196Z', 'url(#sBois2)', S) + '<g class="carte">' + p('M226 98L270 92L273 118L229 114Z', '#fff', S) + p('M250 100q-7-7-9 0q0 5 9 11q9-6 9-11q-2-7-9 0Z', '#ff5a5a') + '</g>' + r(256, 88, 28, 30, 6, 'url(#sRouge)', S);
  };

  /* ---------- les diapasons ---------- */
  D.diapason = function (X, y, k, coul, id) { return '<g transform="translate(' + X + ' ' + y + ') scale(' + k + ')" class="dia" data-d="' + id + '">' + '<g class="dents">' + t('M-13-104V-46Q-13-30 0-30Q13-30 13-46V-104', 12) + t('M-13-104V-46Q-13-30 0-30Q13-30 13-46V-104', 6.5, coul || '#cfd9e8') + '</g>' + t('M0-30V0', 11) + t('M0-30V0', 5.5, coul || '#cfd9e8') + '</g>'; };
  D.diapasons = function (las, su, choisi) { return D.table(158) + r(-500, 156, 1360, 6, 3, '#ffd9a0') + las.map(function (l, i) { var X = 38 + i * 71; return D.g('l' + l.hz, 'Le la à ' + l.hz + ' hertz', r(X - 34, 20, 68, 194, 6, 'transparent') + (choisi === l.hz ? e(X, 88, 40, 72, 'url(#sHalo)') : '') + D.diapason(X, 152, 1.02, l.hz === 440 ? '#ffc445' : '', l.hz) + r(X - 24, 146, 48, 20, 5, 'url(#sBois2)', S) + x(X, 184, 19, l.hz, ' fill="#3c1a0a"') + (su[l.hz] ? '<g fill="#5a2c12">' + l.quand.split(', ').map(function (q, j) { return x(X, 198 + 12 * j, 12, q.replace('Musique ', '')); }).join('') + '</g>' : '')); }).join(''); };

  /* ---------- les oreilles ---------- */
  var TETES = {
    elephant: e(-27, -4, 17, 25, '#8fa3bd', S) + e(27, -4, 17, 25, '#8fa3bd', S) + e(-27, -4, 9, 16, '#e6b9c4') + e(27, -4, 9, 16, '#e6b9c4') + c(0, -4, 23, '#a9bbd1', S) + t('M0 4Q-2 26 9 29', 14) + t('M0 4Q-2 26 9 29', 9, '#a9bbd1') + c(-9, -8, 3, E) + c(9, -8, 3, E),
    enfant: c(-24, 0, 7, '#f3c6a0', S) + c(24, 0, 7, '#f3c6a0', S) + c(0, 0, 24, '#f3c6a0', S) + p('M-24-2Q-26-28 0-28Q26-28 24-2Q14-6 10-14Q-4-4-24-2Z', '#5b2f22', S) + c(-8, 3, 3, E) + c(8, 3, 3, E) + t('M-7 11Q0 17 7 11', 3),
    chien: c(0, 0, 23, '#e0a868', S) + p('M-16-18Q-38-20-34 12Q-24 18-18-2ZM16-18Q38-20 34 12Q24 18 18-2Z', '#8a5a2c', S) + e(0, 10, 12, 9, '#fff3e0') + c(-8, -4, 3, E) + c(8, -4, 3, E) + e(0, 5, 5, 4, E) + t('M0 9V13', 2.5),
    chauve: p('M-20-6Q-30-36-16-38Q-5-34-4-18ZM20-6Q30-36 16-38Q5-34 4-18Z', 'url(#sPoil)', S) + p('M-17-12Q-22-30-15-31Q-9-28-8-18ZM17-12Q22-30 15-31Q9-28 8-18Z', '#ffb3c7') + c(0, 2, 22, 'url(#sPoil)', S) + c(-8, 0, 6, '#fff') + c(8, 0, 6, '#fff') + c(-7, 1, 3, E) + c(9, 1, 3, E) + p('M-6 10L-4 16L-1 11M6 10L4 16L1 11', '#fff') + t('M-7 10Q0 14 7 10', 2.5)
  };
  D.oreilles = function (l, f, P) {      // une réglette par animal, et un trait qui passe là où est le son
    var X = function (h) { return 66 + 284 * P.place(h); }; return l.map(function (o, i) { var y = 28 + i * 47, ok = f >= o.de && f <= o.a; return r(4, y - 23, 352, 44, 14, ok ? '#fff6d6' : 'rgba(255,255,255,.45)') + '<g transform="translate(32 ' + (y + 2) + ') scale(.62)" opacity="' + (ok ? 1 : 0.55) + '">' + TETES[o.id] + '</g>' + t('M66 ' + (y + 9) + 'H350', 9, '#e3d3ee') + t('M' + X(o.de) + ' ' + (y + 9) + 'H' + X(o.a), 9, ok ? '#2fb5a5' : '#b9a7cf')
        + '<text x="66" y="' + (y - 5) + '" font-size="14" fill="#43298a">' + o.nom + '</text>' + (ok ? '<text x="350" y="' + (y - 5) + '" font-size="14" text-anchor="end" fill="#137565">J’entends !</text>' : ''); }).join('') + t('M' + X(f) + ' 6V196', 4, '#ff5a3c') + c(X(f), 200, 9, '#ff5a3c', S) + x(X(20) + 4, 216, 12, '20 Hz', ' fill="#43298a"') + x(X(20000), 216, 12, '20 000 Hz', ' fill="#43298a"');
  };

  /* ---------- le haut-parleur ---------- */
  D.hautparleur = function (force, ton) { return D.table(192) + r(-500, 190, 1360, 6, 3, '#ffd9a0') + r(100, 14, 160, 180, 18, '#43298a', S) + r(110, 24, 140, 160, 12, '#6243b4') + c(180, 106, 62, '#2b2140') + '<g class="cone">' + c(180, 106, 54, '#5c5670', S) + c(180, 106, 40, '#77708c') + c(180, 106, 18, ton || '#ffc445', S) + '</g>' + [1, 2, 3, 4, 5].map(function (i) { return i > Math.round(force * 5) ? '' : t('M' + (260 + i * 14) + ' ' + (106 - 14 - i * 9) + 'Q' + (272 + i * 17) + ' 106 ' + (260 + i * 14) + ' ' + (120 + i * 9) + 'M' + (100 - i * 14) + ' ' + (92 - i * 9) + 'Q' + (88 - i * 17) + ' 106 ' + (100 - i * 14) + ' ' + (120 + i * 9), 6, '#ff7a59', ' opacity="' + (1.1 - i * 0.14) + '"'); }).join(''); };

  /* ---------- la corde et ses harmoniques : une bosse, deux bosses, trois bosses… ---------- */
  D.modes = function (mis) { return r(16, 6, 12, 208, 6, 'url(#sBois2)', S) + r(332, 6, 12, 208, 6, 'url(#sBois2)', S) + [1, 2, 3, 4, 5, 6].map(function (n, i) { var y = 23 + i * 35, on = mis.indexOf(n) >= 0, a = on ? 13 : 0; return D.g('h' + n, 'Harmonique ' + n, r(28, y - 17, 304, 35, 0, 'transparent') + t('M28 ' + y + 'H332', 2, '#c9b3a0') + (on ? t(D.ONDE(28, 332, y, a, n), 9, D.TONS[i], ' opacity=".22"') + t(D.ONDE(28, 332, y, -a, n), 9, D.TONS[i], ' opacity=".22"') + t(D.ONDE(28, 332, y, a, n), 4.5, D.TONS[i], ' class="mode" data-n="' + n + '"') : '') + c(22, y, 13, on ? D.TONS[i] : '#fff', S) + x(22, y + 6, 17, n)); }).join(''); };

  /* ---------- d'où viennent les sons à classer ---------- */
  D.source = function (id) {
    return D.table(192) + r(-500, 190, 1360, 6, 3, '#ffd9a0') + c(180, 100, 108, 'url(#sHalo)') + D.g('source', 'Écouter encore', r(90, 6, 180, 184, 10, 'transparent') + ({
      diapason: D.diapason(180, 190, 1.6, '#cfd9e8', 'x'), grave: D.diapason(180, 192, 1.72, '#ffc445', 'x'),
      mer: p('M84 188Q80 150 120 128Q150 74 214 84Q190 92 192 112Q236 104 262 142Q276 160 276 188Z', '#4aa3ff', S) + p('M120 128Q150 74 214 84Q190 92 192 112Q160 100 120 128Z', '#fff', S) + t('M112 168Q132 152 152 168T194 168T238 168', 5, '#cfe8ff') + c(222, 72, 5, '#fff', S) + c(238, 88, 4, '#fff', S),
      corde: '<g transform="translate(176 186)">' + p('M-44-6Q-58-52-34-70Q-24-80-36-94Q-40-126 0-126Q40-126 36-94Q24-80 34-70Q58-52 44-6Q0 8-44-6Z', 'url(#sRouge)', S) + r(-9, -176, 18, 112, 4, '#33242c') + p('M-9-172Q-14-186 1-186Q16-184 9-172Z', '#874519', S) + t('M-14-44V-62M14-44V-62', 4) + p('M-13-28H13L9-52H-9Z', '#33242c') + t('M-5-52V-168M0-52V-168M5-52V-168', 1.4, '#f7e9cf') + '</g>' + t('M262 180L236 30', 7) + t('M262 180L236 30', 3, '#b8672c'),
      clarinette: '<g transform="rotate(32 180 100)">' + p('M172 4H188L192 34H168Z', E) + r(166, 32, 28, 122, 6, '#3a3350', S) + p('M164 150H196L212 188H148Z', '#3a3350', S) + t('M164 56H196M164 104H196M164 150H196', 5, '#dfe7f0') + [68, 84, 116, 132].map(function (y) { return c(180, y, 6, '#dfe7f0', S); }).join('') + '</g>',
      chut: c(180, 100, 72, '#f3c6a0', S) + p('M108 92Q104 24 180 24Q256 24 252 92Q222 74 208 52Q172 86 108 92Z', '#8a4a22', S) + t('M144 96Q152 88 160 96M200 96Q208 88 216 96', 5) + e(180, 134, 9, 10, '#7d2440', S) + p('M172 186V128Q172 118 181 118Q190 118 190 128V186Z', '#f8d3b2', S) + e(130, 120, 11, 7, '#ff8f8f', ' opacity=".6"') + e(230, 120, 11, 7, '#ff8f8f', ' opacity=".6"')
    })[id]);
  };

  /* ---------- deux diapasons, et l'anneau qui gonfle à chaque battement ---------- */
  D.deux = function (a, b) { return D.table(176) + r(-500, 174, 1360, 6, 3, '#ffd9a0') + c(180, 92, 40, 'url(#sHalo)') + c(180, 92, 30, '#ff6f9f', ' class="bat" opacity=".85"' + S) + D.g('deux', 'Écouter les deux', r(30, 10, 300, 164, 8, 'transparent') + D.diapason(86, 172, 1.3, '#4aa3ff', 'a') + D.diapason(274, 172, 1.3, '#ffc445', 'b')) + x(86, 206, 20, a, ' fill="#3c1a0a"') + x(274, 206, 20, b, ' fill="#3c1a0a"'); };

  /* ---------- deux balles qui sautent ---------- */
  D.balles = function (n) { return D.table(180) + r(-500, 178, 1360, 6, 3, '#ffd9a0') + [[104, '#4aa3ff'], [256, '#ff7a59']].map(function (q, i) { return e(q[0], 184, 46, 9, '#874519', ' opacity=".5"') + e(q[0], 182, 44, 8, i ? '#ffc1ae' : '#bfe0ff', S) + '<g class="balle" data-i="' + i + '"><g transform="translate(' + q[0] + ' 156)">' + c(0, 0, 24, q[1], S) + e(-8, -9, 7, 5, '#fff', ' opacity=".7"') + '</g></g>' + x(q[0], 212, 17, i ? n + ' sauts' : '1 saut', ' fill="#3c1a0a"'); }).join('') + '<g class="ensemble" opacity="0">' + p('M180 60l9 20 22 2-17 14 6 22-20-12-20 12 6-22-17-14 22-2Z', '#ffc445', S) + '</g>'; };

  /* ---------- trois coups contre deux ---------- */
  D.horloge = function () { function pts(n, R, k, i) { var s = '', j, a; for (j = 0; j < n; j++) { a = -Math.PI / 2 + j * 2 * Math.PI / n; s += c(180 + R * Math.cos(a), 110 + R * Math.sin(a), 12, k, S + ' class="pt" data-r="' + i + '" data-a="' + j / n + '"'); } return s; } return D.g('horloge', 'Écouter', c(180, 110, 100, '#fff6e2', S) + t('M180 36A74 74 0 1 1 179.900 36', 5, '#ffd1c4') + t('M180 66A44 44 0 1 1 179.900 66', 5, '#c4dfff') + pts(3, 74, '#ff7a59', 0) + pts(2, 44, '#4aa3ff', 1) + '<g class="aig">' + t('M180 110V24', 6, '#6243b4') + '</g>' + c(180, 110, 9, '#6243b4', S)) + '<text x="22" y="40" font-size="40" fill="#dd4c2c">3</text><text x="318" y="40" font-size="40" fill="#2f77c8">2</text>'; };
  // trois paires à comparer : combien de temps avant de retomber ensemble
  D.paires = function (l, choisie) { return l.map(function (q, i) { var y = 40 + i * 72, s = '', j, w = 226, tours = 6; for (j = 0; j <= tours * q.a; j++) s += c(122 + w * j / (tours * q.a), y - 9, 5, '#ff7a59'); for (j = 0; j <= tours * q.b; j++) s += c(122 + w * j / (tours * q.b), y + 11, 5, '#4aa3ff'); for (j = 0; j <= tours / q.tour; j++) s = t('M' + (122 + w * j * q.tour / tours) + ' ' + (y - 9) + 'V' + (y + 11), 5, '#ffc445') + s; return D.g('p' + q.id, q.nom, r(4, y - 32, 352, 64, 16, choisie === q.id ? '#fff1c2' : 'rgba(255,255,255,.7)', S) + x(60, y - 1, 18, q.nom) + x(60, y + 18, 15, q.dit, ' fill="#6243b4"') + s); }).join(''); };

  /* ---------- le cercle des notes : un tour vaut une octave ---------- */
  D.cercle = function (l, o) {      // l : [{ id, cents, nom, c, petit }]
    o = o || {}; var R2 = 82, s = c(180, 110, R2, 'none', ' stroke="#fff" stroke-width="16" opacity=".75"') + c(180, 110, R2, 'none', ' stroke="#d9c2ea" stroke-width="3"'), i, a; for (i = 0; i < 12; i++) { a = i * Math.PI / 6 - Math.PI / 2; s += c(180 + R2 * Math.cos(a), 110 + R2 * Math.sin(a), 3, '#b79bd0'); }
    if (o.fil && l.length > 1) s += t(l.map(function (n, j) { a = n.cents * Math.PI / 600 - Math.PI / 2; return (j ? 'L' : 'M') + (180 + R2 * Math.cos(a)).toFixed(1) + ' ' + (110 + R2 * Math.sin(a)).toFixed(1); }).join(''), 2.5, '#ff7a59', ' opacity=".55"');
    return s + (o.milieu || '') + l.map(function (n) { a = n.cents * Math.PI / 600 - Math.PI / 2; var X = 180 + R2 * Math.cos(a), Y = 110 + R2 * Math.sin(a), q = n.nom.split(' '); return D.g('n' + n.id, n.nom, c(X, Y, o.gros ? 24 : 21, 'transparent') + c(X, Y, o.gros ? 21 : 17, n.c || '#ffc445', S) + (o.vif === n.id ? c(X, Y, 27, 'none', ' stroke="#fff" stroke-width="4"') : '') + x(X, Y + 5, n.nom.length > 5 ? 11 : 15, q.length > 1 && q[1] === 'dièse' ? q[0] + '♯' : n.nom, n.f ? ' fill="' + n.f + '"' : '')); }).join('');
  };
  D.loupe = function () { return '<g transform="translate(180 110)">' + c(0, 0, 50, '#fff', S) + t('M-40 8Q0-8 40 8', 3, '#d9c2ea') + c(-15, 0, 12, '#ffc445', S) + c(17, 1, 12, '#ff7a59', S) + t('M-13-22H15M-13-27V-17M15-27V-17', 3, '#6243b4') + x(0, 34, 14, 'l’écart') + '</g>'; };

  /* ---------- douze marches ---------- */
  D.marches = function (k, ou) {
    var s = '', i, h, base = 200, H = function (v) { return base - (v - 1) * 150; }; for (i = 0; i <= 12; i++) { h = H(Math.pow(k, i)); s += r(8 + i * 26.4, h, 26.4, 224 - h, 3, i === ou ? '#ffc445' : i === 7 ? '#8f6be0' : i % 12 ? '#b9a0ea' : '#ff7a59', S); }
    return t('M4 ' + H(2) + 'H356', 4, '#2fb5a5', ' stroke-dasharray="9 8"') + x(58, H(2) - 8, 15, 'deux fois plus vite', ' fill="#137565" text-anchor="start" style="text-anchor:start" transform="translate(-48 0)"') + D.g('escalier', 'Monter les marches', r(0, 20, 360, 200, 0, 'transparent') + s) + x(21, 217, 14, 'do') + x(8 + 7.5 * 26.4, 217, 14, 'sol', ' fill="#fff"') + x(8 + 12.5 * 26.4, 217, 14, 'do');
  };

  /* ---------- les voix sur le piano ---------- */
  D.voix = function (l, m) {      // de mi grave (40) à do aigu (84) : 27 touches blanches
    var noire = function (n) { return [1, 3, 6, 8, 10].indexOf(n % 12) >= 0; }, w = 352 / 27, X = {}, i, n = 0, bl = '', no = ''; for (i = 40; i <= 84; i++) { if (noire(i)) { X[i] = 4 + n * w; no += r(X[i] - 4, 172, 8, 26, 2, i === m ? '#ff5a3c' : E); } else { X[i] = 4 + (n + 0.5) * w; bl += r(4 + n * w, 172, w, 44, 2, i === m ? '#ff5a3c' : i === 60 ? '#ffe28a' : '#fff', ' stroke="' + E + '" stroke-width="1.6"'); n++; } }
    return l.map(function (v, j) { var y = 8 + j * 26, ok = m >= v.de && m <= v.a; return r(X[v.de] - 5, y, X[v.a] - X[v.de] + 10, 22, 11, ok ? D.TONS[j] : '#e6dcec', ' stroke="' + (ok ? E : '#b9a7cf') + '" stroke-width="2.5"') + x((X[v.de] + X[v.a]) / 2, y + 16, 15, v.nom, ' fill="' + (ok ? E : '#8a7a9c') + '"'); }).join('') + t('M' + X[m] + ' 6V172', 3.5, '#ff5a3c') + bl + no;
  };

  /* ---------- les petites images de l'accueil ---------- */
  D.icone = function (id) {
    var I = {
      regle: r(4, 58, 40, 34, 4, 'url(#sBois2)', S) + t('M20 54H46Q72 54 92 30', 13) + t('M20 54H46Q72 54 92 30', 7, '#ffd75e') + t('M50 56Q74 60 94 76', 6, '#ffd75e', ' opacity=".5"'), corde: r(6, 34, 88, 44, 10, 'url(#sBois)', S) + t(D.ONDE(14, 86, 50, 9, 1), 4) + t(D.ONDE(14, 86, 50, -9, 1), 3, '#fff3dc'), boites: r(8, 48, 38, 38, 5, '#ff6f9f', S) + r(52, 34, 40, 52, 5, '#4aa3ff', S) + r(5, 40, 44, 12, 4, '#ff6f9f', S) + r(49, 25, 46, 12, 4, '#4aa3ff', S) + x(27, 78, 22, '?', ' fill="#fff"') + x(72, 72, 26, '?', ' fill="#fff"'),
      roue: [0, 1, 2, 3, 4, 5, 6, 7].map(function (i) { return '<g transform="rotate(' + i * 45 + ' 50 50)">' + r(43, 6, 14, 18, 3, 'url(#sOr)', S) + '</g>'; }).join('') + c(50, 50, 32, 'url(#sOr)', S) + c(50, 50, 11, '#ff7a59', S), diapason: D.diapason(50, 96, 0.86, '#cfd9e8', 'i') + t('M20 22Q12 36 20 50M80 22Q88 36 80 50', 4, '#ff7a59'), oreilles: '<g transform="translate(50 58) scale(1.35)">' + TETES.elephant + '</g>',
      force: '<g transform="translate(-40 -8) scale(.5)">' + '</g>' + p('M12 38H30L52 18V82L30 62H12Z', '#8f6be0', S) + t('M64 38Q72 50 64 62M76 26Q92 50 76 74', 6, '#ff7a59'), harmoniques: [1, 2, 3].map(function (n, i) { return t(D.ONDE(8, 92, 22 + i * 28, 10, n), 6, D.TONS[i]); }).join(''), familles: t(D.ONDE(8, 92, 20, 9, 4), 5, '#2fb5a5') + t('M8 56L22 42V56L36 42V56L50 42V56L64 42V56L78 42V56L92 42', 5, '#ff7a59') + t('M8 82L14 74L20 90L25 78L33 86L39 72L46 90L54 80L60 88L68 74L76 90L83 78L92 84', 5, '#8f6be0'),
      battements: c(50, 50, 40, '#ffd3e1') + c(50, 50, 27, '#ff9dbd') + c(50, 50, 14, '#ff6f9f', S), octave: c(28, 66, 18, '#4aa3ff', S) + c(72, 34, 18, '#ff7a59', S) + x(28, 72, 17, '1', ' fill="#fff"') + x(72, 40, 17, '2', ' fill="#fff"'), quinte: c(50, 50, 41, '#fff6e2', S) + [0, 120, 240].map(function (a) { return '<g transform="rotate(' + a + ' 50 50)">' + c(50, 16, 8, '#ff7a59', S) + '</g>'; }).join('') + c(50, 33, 7, '#4aa3ff', S) + c(50, 67, 7, '#4aa3ff', S),
      pythagore: t('M56 12A38 38 0 1 0 84 32', 9) + t('M56 12A38 38 0 1 0 84 32', 4, '#d9c2ea') + c(56, 12, 9, '#ffc445', S) + c(80, 26, 9, '#ff7a59', S), douze: [0, 1, 2, 3, 4].map(function (i) { return r(8 + i * 17, 74 - i * 14, 17, 18 + i * 14, 2, i % 2 ? '#b9a0ea' : '#8f6be0', S); }).join(''), monde: c(50, 50, 39, '#4aa3ff', S) + p('M26 26Q44 20 48 34Q40 48 26 46Q18 36 26 26ZM58 50Q80 44 80 58Q70 78 60 72Q50 60 58 50Z', '#7cc35a', S) + t('M44 74V52L62 48V68', 5) + e(40, 75, 6, 5, E) + e(58, 69, 6, 5, E), voix: p('M12 54Q30 34 44 44Q50 48 56 44Q70 34 88 54Q70 80 50 80Q30 80 12 54Z', '#ff6f9f', S) + p('M22 54Q50 62 78 54Q66 68 50 68Q34 68 22 54Z', '#7d2440') + t('M62 14V30M62 14L76 10V26', 4) + e(58, 31, 5, 4, E) + e(72, 27, 5, 4, E)
    }; return D.svg('0 0 100 100', I[id] || '', 'icone');
  };
  D.TETES = TETES;
  if (typeof module !== 'undefined') module.exports = D; else R.Dessins = D;
})(typeof window === 'undefined' ? globalThis : window);
