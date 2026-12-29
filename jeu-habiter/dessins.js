/* Les dessins d'« Une ville est née ici » : Plume la cigogne, le pays vu d'en haut, les maisons, les bateaux. Tout est à nous, en SVG. Chaque scène tient dans 360 × 300 ; le décor continue autour. Rien à télécharger. */
(function (R) {
  'use strict';
  var D = {}, E = D.E = '#2b2a4c';
  function n(v) { return Math.round(v * 10) / 10; }
  function insec(t) { return String(t).replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function S(w) { return ' stroke="' + E + '" stroke-width="' + w + '" stroke-linejoin="round" stroke-linecap="round"'; }
  var S3 = D.S3 = S(3), S2 = D.S2 = S(2.2);
  var p = D.p = function (d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }, t = D.t = function (d, l, c, o) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + l + '" stroke-linecap="round" stroke-linejoin="round"' + (o || '') + '/>'; },
    c = D.c = function (x, y, r, f, o) { return '<circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + f + '"' + (o || '') + '/>'; }, e = D.e = function (x, y, a, b, f, o) { return '<ellipse cx="' + n(x) + '" cy="' + n(y) + '" rx="' + n(a) + '" ry="' + n(b) + '" fill="' + f + '"' + (o || '') + '/>'; },
    r = D.r = function (x, y, l, h, q, f, o) { return '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(l) + '" height="' + n(Math.max(0, h)) + '" rx="' + q + '" fill="' + f + '"' + (o || '') + '/>'; }, x = D.x = function (a, b, s, m, o) { return '<text x="' + n(a) + '" y="' + n(b) + '" font-size="' + s + '" text-anchor="middle"' + (o || ' fill="' + E + '"') + '>' + insec(m) + '</text>'; };
  D.n = n; D.insec = insec;
  D.svg = function (b, s, k) { return '<svg viewBox="' + b + '" class="' + (k || '') + '" aria-hidden="true" focusable="false">' + s + '</svg>'; };
  var a = D.a = function (X, Y, s, k, rot) { return '<g transform="translate(' + n(X) + ' ' + n(Y) + ')' + (rot ? ' rotate(' + n(rot) + ')' : '') + (k && k !== 1 ? ' scale(' + k + ')' : '') + '">' + s + '</g>'; };
  // une partie qui se touche ; une pièce que l'on prend (posée en X, Y) ; un endroit où la poser
  D.g = function (id, nom, s, o) { return '<g data-g="' + id + '" role="button" tabindex="0" aria-label="' + insec(nom) + '"' + (o || '') + '>' + s + '</g>'; };
  D.piece = function (id, nom, X, Y, s, l, h) { l = l || 48; h = h || 48; return '<g data-p="' + id + '" data-x="' + n(X) + '" data-y="' + n(Y) + '" transform="translate(' + n(X) + ' ' + n(Y) + ')" role="button" tabindex="0" aria-label="' + insec(nom) + '"><rect class="prise" x="' + -l / 2 + '" y="' + -h / 2 + '" width="' + l + '" height="' + h + '" rx="12" fill="#fff" fill-opacity="0"/>' + s + '</g>'; };
  D.zone = function (id, nom, X, Y, l, h, s) { return '<g data-z="' + id + '" role="button" tabindex="0" aria-label="' + insec(nom) + '">' + (s || '') + '<rect class="cible" x="' + n(X) + '" y="' + n(Y) + '" width="' + n(l) + '" height="' + n(h) + '" rx="12" fill="#fff" fill-opacity="0"/></g>'; };
  D.couper = function (m, max) { var l = [''], i; m.split(' ').forEach(function (w) { i = l.length - 1; if (/^[?!:;»]/.test(w) || !l[i]) l[i] += (l[i] ? ' ' : '') + w; else if ((l[i] + ' ' + w).length > max) l.push(w); else l[i] += ' ' + w; }); return l; };
  D.ecrit = function (X, Y, s, m, max, o) { var W = R.Langues, l; if (W && W.active) { m = W.t(m); o = (o || ' fill="' + E + '"') + ' translate="no"'; } l = D.couper(m, max); return l.map(function (q, i) { return x(X, Y + s * 0.36 + (i - (l.length - 1) / 2) * s * 1.08, s, q, o); }).join(''); };
  var S1 = D.S1 = S(1.3);
  D.defs = function () {
    function lin(id, l, h) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (h ? 1 : 0) + '" y2="' + (h ? 0 : 1) + '">' + l.map(function (k, i) { return '<stop offset="' + i / (l.length - 1) + '" stop-color="' + k + '"/>'; }).join('') + '</linearGradient>'; }
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('hCiel', ['#7cc8ee', '#d6eefa', '#fdf0d4']) + lin('hHiver', ['#9cc4e4', '#e9f1f7']) + lin('hMer', ['#4fb3d9', '#2a86bd', '#1d5f97']) + lin('hEau', ['#6cc6e6', '#3a9bcd']) + lin('hPre', ['#bfe08c', '#8fc96a', '#6db157']) + lin('hPre2', ['#a5d67a', '#74b85c']) + lin('hLoin', ['#a9cfdc', '#c5dfd0']) + lin('hColline', ['#9fd075', '#5f9f50'])
      + lin('hRocL', ['#d9d6e6', '#a9a6c0', '#8fa68c']) + lin('hRocO', ['#8d8ab0', '#6d6a94', '#6a8672']) + lin('hSable', ['#fbe7b4', '#efcf8e']) + lin('hBle', ['#f8dc82', '#e9bb4e']) + lin('hTerre', ['#cf9a68', '#a8744a']) + lin('hTuile', ['#f08a60', '#d0573c']) + lin('hArdoise', ['#7f93bd', '#566a98']) + lin('hBois', ['#c99360', '#94602f']) + lin('hMur', ['#fffaf0', '#f3dfbb']) + lin('hPierre', ['#f4ead6', '#d2c3a4']) + lin('hPapier', ['#fffdf6', '#fbedcb']) + lin('hSous', ['#b98a5c', '#7e5636'])
      + '<radialGradient id="hHalo"><stop offset="0" stop-color="#fff3b8" stop-opacity=".95"/><stop offset="1" stop-color="#fff3b8" stop-opacity="0"/></radialGradient></defs></svg>';
  };

  /* ---------- Plume, la cigogne qui voit le pays d'en haut ---------- */
  D.plume = function (h) {
    var b = h === 'bravo', q = h === 'cherche';
    function oeil(X) { return b ? t('M' + (X - 5) + '-40q5-8 10 0', 3) : e(X, -41, 5.200, 6.400, '#fff', S2) + c(X + (q ? 1.600 : 0.600), -40 + (q ? -2 : 0), 3.200, E) + c(X + 1.800, -42 + (q ? -1 : 0), 1.200, '#fff'); }
    function aile(g) { return b ? p('M' + g * 24 + ' 6Q' + g * 60 + '-10 ' + g * 62 + '-44Q' + g * 40 + '-34 ' + g * 22 + '-14Z', '#fff', S3) + p('M' + g * 62 + '-44Q' + g * 63 + '-22 ' + g * 48 + '-6L' + g * 44 + '-32Z', '#2b2a4c') : p('M' + g * 26 + '-8Q' + g * 48 + ' 10 ' + g * 36 + ' 44Q' + g * 22 + ' 34 ' + g * 20 + ' 8Z', '#fff', S3) + p('M' + g * 41 + ' 18Q' + g * 43 + ' 32 ' + g * 36 + ' 44Q' + g * 27 + ' 38 ' + g * 24 + ' 27Z', '#2b2a4c'); }
    return D.svg('-72 -84 144 156', e(0, 68, 36, 4, 'rgba(30,20,60,.2)') + t('M-10 46V66M10 46V66M-18 67H-6M6 67H18', 5, '#e8562f') + (b ? aile(-1) + aile(1) : '') + p('M-30 14C-30-10-16-20 0-20S30-10 30 14C30 38 18 52 0 52S-30 38-30 14Z', '#fff', S3) + (b ? '' : aile(-1) + aile(1))
      + t('M-24-6L22 34', 3.200, '#8a5a30') + r(8, 24, 26, 20, 5, '#d98a4a', S2) + p('M8 29Q21 40 34 29V26Q34 24 32 24H10Q8 24 8 26Z', '#c0703a', S2) + c(21, 34, 2, '#ffe28a')
      + p('M-25-40C-27-66-12-74 0-74S27-66 25-40C24-24 12-16 0-16S-24-24-25-40Z', '#fff', S3) + p('M-8-73Q-8-86 0-80Q6-90 9-72Z', '#fff', S2) + oeil(-11) + oeil(11) + e(-17, -30, 4.500, 3, '#f7a99a', ' opacity=".8"') + e(17, -30, 4.500, 3, '#f7a99a', ' opacity=".8"')
      + (b ? p('M-7-34L0-12L7-34Q0-38-7-34Z', '#f0693a', S2) + p('M-4-27L0-6L4-27Z', '#c94a26', S2) : p('M-7-35Q0-40 7-35L' + (q ? 5 : 1) + '-5Z', '#f0693a', S2) + t('M-1-32L' + (q ? 4 : 1) + '-12', 1.500)), 'plume');
  };
  // la même, qui vole au loin
  D.vol = function (X, Y, k) { return a(X, Y, p('M0 0Q-14-14-30-8Q-16-4-6 5Z', '#fff', S1) + p('M-30-8Q-24-12-18-11L-17-4Z', E) + p('M0 0Q8-18 24-18Q16-6 6 5Z', '#fff', S1) + p('M24-18Q17-19 13-15L17-8Z', E) + p('M-10 6Q0-2 16 3L30 5L16 8Q0 12-10 6Z', '#fff', S1) + t('M17 5L31 5.500', 2.400, '#f0693a') + t('M-9 7L-22 11', 1.800, '#e8562f'), k); };

  /* ---------- le ciel, les arbres, les bêtes ---------- */
  D.nuage = function (X, Y, k, o) { return a(X, Y, p('M-34 8C-48 8-46-10-31-8C-28-24-6-26 0-14C10-24 31-16 27-4C43-6 43 8 31 8Z', '#fff', ' opacity="' + (o || 0.85) + '"'), k); };
  D.arbre = function (X, Y, k, f) { return a(X, Y, e(3, 0, 15, 3.500, 'rgba(30,50,40,.2)') + p('M-3 0L-2-18H2L3 0Z', '#8a5a30') + c(0, -31, 16, f || '#5fa94f') + c(-10, -24, 10, f || '#5fa94f') + c(10, -24, 10, f || '#5fa94f') + c(-5, -36, 8, '#fff', ' opacity=".2"'), k); };
  D.sapin = function (X, Y, k, neige) { return a(X, Y, e(2, 0, 11, 3, 'rgba(30,50,40,.2)') + r(-2, -7, 4, 7, 0, '#7a5030') + p('M-13-5L0-24L13-5ZM-10-16L0-34L10-16ZM-7-27L0-43L7-27Z', '#3d8159') + p('M0-43L7-27H1ZM0-34L10-16H2ZM0-24L13-5H2Z', '#2f6b4a') + (neige ? p('M0-43L4-34Q0-31-4-34ZM-9-17L-4-26L-1-20ZM9-17L5-24L3-20Z', '#fff') : ''), k); };
  D.arbres = function (l, f) { return l.map(function (q) { return (q[3] ? D.sapin : D.arbre)(q[0], q[1], q[2], q[3] === 2 ? 1 : f); }).join(''); };
  D.herbes = function (l) { return l.map(function (q) { return t('M' + q[0] + ' ' + q[1] + 'q-1-4-3-6m3 6v-7m0 7q1-4 3-6', 1.300, '#5b9e4c'); }).join(''); };
  D.qui = function (X, Y, k, f, peau, o) { o = o || {}; return a(X, Y, e(0, 0, 8, 2.200, 'rgba(30,40,60,.22)') + t('M-3 0V-8M3 0V-8', 3.200, o.bas || '#4a5680') + p('M-7-8Q-7-22 0-22T7-8Z', f, S1) + c(0, -28, 6.500, peau || '#e8b48c', S1) + p('M-6.500-29Q-6-36 0-36T6.500-29Q3-32-1-31T-6.500-29Z', o.tif || '#5a3a28') + (o.sac ? r(-12, -20, 6, 9, 2, '#c0703a', S1) : ''), k); };

  /* ---------- les montagnes ---------- */
  D.mont = function (X, Y, l, h, neige) {
    var s = p('M' + n(X - l) + ' ' + Y + 'L' + n(X - l * 0.62) + ' ' + n(Y - h * 0.42) + 'L' + n(X - l * 0.42) + ' ' + n(Y - h * 0.52) + 'L' + n(X - l * 0.12) + ' ' + n(Y - h * 0.93) + 'L' + X + ' ' + n(Y - h) + 'L' + n(X - l * 0.05) + ' ' + n(Y - h * 0.55) + 'L' + n(X + l * 0.08) + ' ' + n(Y - h * 0.3) + 'L' + n(X - l * 0.05) + ' ' + Y + 'Z', 'url(#hRocL)')
      + p('M' + X + ' ' + n(Y - h) + 'L' + n(X + l * 0.2) + ' ' + n(Y - h * 0.8) + 'L' + n(X + l * 0.38) + ' ' + n(Y - h * 0.5) + 'L' + n(X + l * 0.62) + ' ' + n(Y - h * 0.34) + 'L' + n(X + l) + ' ' + Y + 'H' + n(X - l * 0.05) + 'L' + n(X + l * 0.08) + ' ' + n(Y - h * 0.3) + 'L' + n(X - l * 0.05) + ' ' + n(Y - h * 0.55) + 'Z', 'url(#hRocO)');
    if (neige) s += p('M' + X + ' ' + n(Y - h) + 'L' + n(X - l * 0.12) + ' ' + n(Y - h * 0.93) + 'L' + n(X - l * 0.32) + ' ' + n(Y - h * 0.66) + 'L' + n(X - l * 0.2) + ' ' + n(Y - h * 0.7) + 'L' + n(X - l * 0.13) + ' ' + n(Y - h * 0.58) + 'L' + n(X - l * 0.04) + ' ' + n(Y - h * 0.68) + 'Z', '#fff') + p('M' + X + ' ' + n(Y - h) + 'L' + n(X + l * 0.2) + ' ' + n(Y - h * 0.8) + 'L' + n(X + l * 0.29) + ' ' + n(Y - h * 0.65) + 'L' + n(X + l * 0.19) + ' ' + n(Y - h * 0.68) + 'L' + n(X + l * 0.1) + ' ' + n(Y - h * 0.57) + 'L' + n(X - l * 0.04) + ' ' + n(Y - h * 0.68) + 'Z', '#cfdcf2');
    return s;
  };

  /* ---------- les maisons, vues de trois quarts : pied en (0, 0), une vingtaine de large ---------- */
  var MURS = ['url(#hMur)', '#f7e3c2', '#fdf1de', '#f3d3b4', '#e9eef5'], TOITS = ['url(#hTuile)', '#c9694a', '#e0814f', 'url(#hArdoise)', '#b85a44'];
  D.case = function (X, Y, k, i, on) {
    i = i || 0; var m = MURS[i % 5], v = on ? '#ffd86b' : '#8fc4dc';
    return a(X, Y, e(4, 0.500, 17, 3.600, 'rgba(30,40,50,.22)') + p('M4 0V-13L17-16V-4Z', '#d8c3a0', S1) + p('M-12 0V-13L-4-23L4-13V0Z', m, S1) + p('M-4-24.500L10-27.500L19-15.500L5.500-11.500Z', TOITS[(i * 3 + 1) % 5], S1) + t('M-13.500-12L-4-24.500L5.500-11.500', 2.600, '#8d4431') + r(-7.500, -12, 5, 5, 1, v, S(0.9)) + r(-1.500, -8, 4, 8, 1, '#8a5a3a', S(0.9)) + r(9, -12.500, 4.500, 4.500, 0.800, v, S(0.9)), k);
  };
  D.tour = function (X, Y, k, i, on) { var s = '', a1, b1; for (a1 = 0; a1 < 4; a1++) for (b1 = 0; b1 < 2; b1++) s += r(-8.500 + b1 * 7, -39 + a1 * 9, 4, 5, 0.600, on || (a1 + b1 + i) % 3 === 0 ? '#ffd86b' : '#8fc4dc', S(0.8)); return a(X, Y, e(4, 0.500, 17, 3.600, 'rgba(30,40,50,.22)') + p('M5 0V-44L16-47V-4Z', '#c9b593', S1) + r(-11, -44, 16, 44, 0.500, MURS[(i || 0) % 5], S1) + p('M-11-44L0-47.500H16L5-44Z', '#a9b4c9', S1) + s, k); };
  D.eglise = function (X, Y, k) { return a(X, Y, e(6, 0.500, 24, 4, 'rgba(30,40,50,.22)') + p('M2 0V-15L26-19V-4Z', '#dccaa6', S1) + p('M-4-15L8-28L30-31L27-18L2-14Z', 'url(#hArdoise)', S1) + r(-12, -32, 14, 32, 0.500, 'url(#hPierre)', S1) + p('M-14-31L-5-52L4-31Z', 'url(#hArdoise)', S1) + p('M-8 0V-8Q-5-12-2-8V0Z', '#7d5136', S1) + c(-5, -23, 3, '#fff', S1) + t('M8-7V-11M15-8V-12', 2.600, '#8fc4dc'), k); };
  D.bourg = function (l, nb, on) { return l.slice(0, nb).map(function (q, i) { return [q, i]; }).sort(function (u, v) { return u[0][1] - v[0][1]; }).map(function (z) { var q = z[0], i = z[1]; return q[3] === 't' ? D.tour(q[0], q[1], q[2], i, on) : q[3] === 'e' ? D.eglise(q[0], q[1], q[2]) : D.case(q[0], q[1], q[2], i, on); }).join(''); };
  D.pont = function (X, Y, k, rot) { return a(X, Y, p('M-34 5V-4Q0-17 34-4V5H25Q24-3 15-3T5 5H-5Q-6-3-15-3T-25 5Z', 'url(#hPierre)', S1) + t('M-34-4Q0-17 34-4', 2.600, '#a48f6a') + t('M-28-2v3M-20-3v2M20-3v2M28-2v3M0-8v6', 1, '#b7a582'), k, rot); };
  D.moulin = function (X, Y, k) { return a(X, Y, D.case(0, 0, 1.100, 2) + c(-15, -4, 9, 'none', ' stroke="#7a5030" stroke-width="3"') + t('M-24-4H-6M-15-13V5M-21.500-10.500L-8.500 2.500M-8.500-10.500L-21.500 2.500', 1.600, '#7a5030'), k); };
  D.tente = function (X, Y, k) { return a(X, Y, e(0, 1, 20, 4, 'rgba(30,40,50,.25)') + p('M-18 0L0-28L18 0Z', '#ffcf5a', S2) + p('M0-28L18 0H4Z', '#e9a93a') + p('M-5 0L0-17L5 0Z', '#6a4a34', S1) + t('M0-28V-40', 2.200, '#7a5030') + p('M1-40L15-35.500L1-31Z', '#e8562f', S1), k); };
  D.bateau = function (X, Y, k, rot, f) { return a(X, Y, p('M-24-4H24L17 9H-17Z', f || '#c8573c', S2) + t('M-20 0H20', 2, '#ffe0c2') + t('M0-4V-40', 2.600, '#7a5030') + p('M3-38Q24-26 22-9H3Z', '#fff8e6', S1) + p('M-3-32Q-17-20-17-9H-3Z', '#fbe0b0', S1), k, rot); };
  D.phare = function (X, Y, k) { return a(X, Y, e(2, 0, 13, 3.500, 'rgba(30,40,50,.22)') + p('M-9 0L-5.500-42H5.500L9 0Z', '#fff', S1) + p('M-8.200-10L-7.300-20H7.300L8.200-10ZM-6.500-30L-5.800-38H5.800L6.500-30Z', '#e0553f') + p('M-9 0L-5.500-42H5.500L9 0Z', 'none', S1) + r(-7, -46, 14, 4, 1, E) + r(-4.500, -55, 9, 9, 1, '#ffe07a', S1) + p('M-7-55L0-62L7-55Z', '#e0553f', S1), k); };
  D.reservoir = function (X, Y, k) { return a(X, Y, e(2, 0, 14, 3.500, 'rgba(30,40,50,.22)') + p('M-6 0L-5-30H5L6 0Z', 'url(#hPierre)', S1) + p('M-5-28Q-20-32-20-46H20Q20-32 5-28Z', 'url(#hPierre)', S1) + r(-21, -50, 42, 5, 2, '#b9a888', S1), k); };
  D.cabine = function (X, Y, k, f) { return a(X, Y, t('M0-24V-14', 2.400) + t('M-5-24H5', 3.400) + r(-13, -14, 26, 21, 6, f || '#e0463f', S2) + r(-9.500, -10, 19, 9, 2.500, '#d3eefa', S1) + t('M0-10v9', 1.200), k); };
  D.car = function (X, Y, k, f, rot) { return a(X, Y, e(0, 1, 26, 3, 'rgba(30,40,50,.25)') + r(-25, -22, 50, 19, 5, f || '#f2b233', S2) + [-20, -9, 2, 13].map(function (q) { return r(q, -18, 8, 8, 1.500, '#d3eefa', S1); }).join('') + c(-14, -2, 5, E) + c(14, -2, 5, E) + c(-14, -2, 2, '#cfd6e4') + c(14, -2, 2, '#cfd6e4'), k, rot); };
  D.vague = function (l, f) { return l.map(function (q) { return t('M' + q[0] + ' ' + q[1] + 'q5-4 10 0t10 0', 1.700, f || '#d5f1fb', ' opacity=".8"'); }).join(''); };

  /* ---------- le pays entier, vu d'en haut ---------- */
  var FLEUVE = [[262, 112, 1.500], [248, 124, 2.500], [252, 136, 3.500], [236, 148, 4.500], [220, 154, 5.500], [214, 166, 6.500], [222, 178, 7.500], [212, 192, 9], [190, 199, 10], [168, 198, 11], [146, 206, 12.500], [122, 214, 15], [96, 216, 20], [70, 218, 30]];
  D.ruban = function (l, plus) {      // un cours d'eau de plus en plus large : les deux rives, lissées
    var g = [], d = [];
    l.forEach(function (q, i) { var u = l[Math.max(0, i - 1)], v = l[Math.min(l.length - 1, i + 1)], dx = v[0] - u[0], dy = v[1] - u[1], m = Math.sqrt(dx * dx + dy * dy) || 1, w = q[2] / 2 + (plus || 0); g.push([q[0] - dy / m * w, q[1] + dx / m * w]); d.unshift([q[0] + dy / m * w, q[1] - dx / m * w]); });
    function lisse(z) { var s = '', i; for (i = 1; i < z.length - 1; i++) s += 'Q' + n(z[i][0]) + ' ' + n(z[i][1]) + ' ' + n((z[i][0] + z[i + 1][0]) / 2) + ' ' + n((z[i][1] + z[i + 1][1]) / 2); i = z.length - 1; return s + 'L' + n(z[i][0]) + ' ' + n(z[i][1]); }
    return 'M' + n(g[0][0]) + ' ' + n(g[0][1]) + lisse(g) + 'L' + n(d[0][0]) + ' ' + n(d[0][1]) + lisse(d) + 'Z';
  };
  // le point à la fraction k d'un trajet, et sa pente
  D.sur = function (l, k) { var i, m, L = [0], T, z; for (i = 1; i < l.length; i++) L.push(L[i - 1] + Math.hypot(l[i][0] - l[i - 1][0], l[i][1] - l[i - 1][1])); T = Math.max(0, Math.min(1, k)) * L[L.length - 1]; for (i = 1; i < l.length - 1 && L[i] < T; i++) { /* on avance */ } m = (T - L[i - 1]) / ((L[i] - L[i - 1]) || 1); z = [l[i - 1][0] + (l[i][0] - l[i - 1][0]) * m, l[i - 1][1] + (l[i][1] - l[i - 1][1]) * m]; z.push(Math.atan2(l[i][1] - l[i - 1][1], l[i][0] - l[i - 1][0])); return z; };
  D.FLEUVE = FLEUVE;
  function champ(d, f, l, k) { return p(d, f) + l.map(function (q) { return t(q, 1.300, k || '#fff', ' opacity=".42"'); }).join(''); }
  D.pays = function (o) {
    o = o || {};
    var s = r(-700, -560, 1760, 720, 0, 'url(#hCiel)') + c(66, 30, 46, 'url(#hHalo)') + c(66, 30, 15, '#ffe27a') + D.nuage(128, 26, 0.700) + D.nuage(8, 58, 0.500) + D.nuage(-110, 20, 1.100) + D.nuage(470, 0, 1.200) + D.nuage(200, -90, 1.300) + D.nuage(-20, -150, 1)
      + p('M-700 96C-300 60-60 92 60 84S180 70 240 80S700 50 1060 90V200H-700Z', 'url(#hLoin)')
      + D.mont(470, 134, 96, 96, 1) + D.mont(600, 140, 90, 70, 1) + D.mont(196, 116, 46, 44, 0) + D.mont(352, 122, 78, 94, 1) + D.mont(232, 122, 56, 72, 1) + D.mont(290, 126, 74, 108, 1)
      + p('M-700 112C-200 96-40 112 60 108S150 116 200 114S300 122 400 118S800 110 1060 124V900H-700Z', 'url(#hPre)')
      + p('M170 128C200 106 230 122 260 116S330 106 372 126S500 120 700 132L700 158C500 150 380 156 320 152S210 154 170 128Z', '#86bf78', ' opacity=".7"')
      + p('M40 138C60 104 140 98 168 138C150 150 70 150 40 138Z', 'url(#hColline)') + p('M66 124C84 108 116 106 134 118', 'none', ' stroke="#fff" stroke-width="4" stroke-opacity=".25" stroke-linecap="round"');
    // la mer, sa plage, ses reflets
    s += p('M-700 150C-300 138-80 150 6 150C40 150 58 166 62 186C66 204 92 208 88 222C84 240 72 246 84 262C98 280 112 290 118 320L160 900H-700Z', 'url(#hSable)') + p('M-700 156C-300 144-80 156 0 156C32 156 48 172 52 190C55 206 78 210 76 222C73 238 60 246 72 264C86 284 98 292 104 324L140 900H-700Z', 'url(#hMer)')
      + p('M-700 156C-300 144-80 156 0 156C32 156 48 172 52 190C55 206 78 210 76 222C73 238 60 246 72 264C86 284 98 292 104 324', 'none', ' stroke="#fff" stroke-width="2.500" stroke-opacity=".75"') + D.vague([[6, 176], [-24, 196], [18, 206], [-8, 232], [26, 252], [40, 284], [0, 276], [-60, 180], [-90, 250], [-130, 210], [50, 330], [-40, 330], [10, 380], [-160, 300]]);
    // la plaine et ses champs
    s += champ('M236 196L300 184L372 196L336 220L262 222Z', 'url(#hBle)', ['M252 214L306 190', 'M274 218L330 191', 'M300 219L352 194']) + champ('M262 226L334 224L320 252L238 252Z', '#a9d86f', ['M256 230L250 250', 'M276 229L272 251', 'M296 228L294 251', 'M316 227L314 250'], '#5f9f50') + champ('M340 222L376 200L520 210L480 256L328 252Z', '#cfe58a', ['M352 226L400 214', 'M346 238L440 224', 'M340 249L470 240']) + champ('M226 258L318 257L306 292L196 292Z', 'url(#hTerre)', ['M222 268L312 267', 'M212 279L309 278'], '#7a4e30') + champ('M326 257L470 262L450 306L314 294Z', 'url(#hBle)', ['M336 262L330 292', 'M362 263L358 296', 'M390 264L386 299'])
      + champ('M186 298L304 298L290 344L150 344Z', '#b9dc7c', ['M196 304L176 340', 'M226 304L214 340', 'M256 304L250 340'], '#6aa955') + champ('M312 300L440 312L420 370L298 350Z', '#a9d86f', ['M330 308L318 346', 'M362 312L352 352'], '#5f9f50');
    // l'eau douce : le fleuve et une rivière qui le rejoint
    var AFF = [[396, 164, 2], [352, 160, 3], [318, 168, 3.500], [290, 164, 4.500], [262, 174, 5], [240, 180, 5.500], [218, 182, 6]];
    s += p(D.ruban(AFF, 1.800), '#e8d9a4') + p(D.ruban(FLEUVE, 2.200), '#e8d9a4') + p(D.ruban(AFF), 'url(#hEau)') + p(D.ruban(FLEUVE), 'url(#hEau)') + t('M206 194Q186 200 166 199T124 215', 1.500, '#e2f6fd', ' opacity=".85" stroke-dasharray="9 8"') + t('M250 134Q236 148 221 156', 1.200, '#e2f6fd', ' opacity=".85" stroke-dasharray="5 6"');
    s += t('M118 136Q150 158 176 184M188 204Q214 232 246 254T312 256M212 172Q250 156 284 134', 3.400, '#f3e4bb') + D.arbres([[176, 134, 0.340, 1], [188, 138, 0.400, 1], [202, 134, 0.360, 1], [316, 136, 0.400, 1], [330, 142, 0.460, 1], [344, 138, 0.400, 1], [302, 142, 0.360, 1], [134, 172, 0.360], [146, 178, 0.420], [120, 178, 0.400], [106, 188, 0.340], [154, 244, 0.440], [142, 252, 0.480], [166, 256, 0.420], [130, 266, 0.460], [150, 272, 0.500], [208, 226, 0.300], [232, 242, 0.320], [386, 190, 0.400], [408, 196, 0.440], [470, 180, 0.500], [560, 200, 0.600], [520, 190, 0.500]]);
    return s + (o.plus || '');
  };

  /* ---------- un paysage vu de face : ciel, collines, sol ---------- */
  D.dehors = function (sol, hiver) {
    sol = sol || 190;
    return r(-700, -560, 1760, 1000, 0, 'url(#' + (hiver ? 'hHiver' : 'hCiel') + ')') + D.nuage(62, 40, 0.800) + D.nuage(-110, 30, 1.200) + D.nuage(460, 60, 1.100) + D.nuage(120, -90, 1.300) + D.nuage(300, -190, 1)
      + p('M-700 ' + (sol - 10) + 'C-400 ' + (sol - 70) + '-200 ' + (sol - 16) + ' 0 ' + (sol - 42) + 'S200 ' + (sol - 54) + ' 360 ' + (sol - 26) + 'S800 ' + (sol - 70) + ' 1060 ' + (sol - 16) + 'V900H-700Z', hiver ? '#d5e3ec' : 'url(#hLoin)') + p('M-700 ' + (sol + 10) + 'C-300 ' + (sol - 26) + '-100 ' + (sol + 10) + ' 120 ' + (sol - 4) + 'S500 ' + (sol - 14) + ' 1060 ' + (sol + 8) + 'V900H-700Z', hiver ? '#f4f8fb' : 'url(#hPre)');
  };
  // de l'herbe vue d'en haut
  D.vert = function () { return r(-700, -560, 1760, 1500, 0, '#a3d277') + p('M-700-100Q0-160 400-40T1060-60V-560H-700Z', '#b4dc88') + p('M-700 420Q100 330 500 400T1060 380V940H-700Z', '#8fc566') + D.herbes([[24, 40], [330, 60], [60, 150], [300, 130], [170, 40], [20, 230], [344, 220], [120, 280], [240, 286], [-60, 90], [-90, 200], [420, 120], [450, 250], [180, -40], [60, -70], [300, -50], [90, 340], [270, 350]]); };
  D.panneau = function (X, Y, l, m, f, k) { return a(X, Y, r(-l / 2, -14, l, 28, 9, f || 'url(#hPapier)', S2) + x(0, 5.500, k || 15, m)); };
  D.fiche = function (l, h, f) { return r(-l / 2 + 2, -h / 2 + 4, l, h, 10, 'rgba(40,25,60,.22)') + r(-l / 2, -h / 2, l, h, 10, f || 'url(#hPapier)', S2); };
  D.coche = function (X, Y, ok, q) { q = q || 11; return c(X, Y, q, ok ? '#2c9a55' : '#d5452f', S2) + (ok ? t('M' + n(X - q * 0.45) + ' ' + n(Y + q * 0.05) + 'l' + n(q * 0.33) + ' ' + n(q * 0.36) + 'l' + n(q * 0.6) + ' ' + n(-q * 0.75), 3, '#fff') : t('M' + n(X - q * 0.38) + ' ' + n(Y - q * 0.38) + 'l' + n(q * 0.76) + ' ' + n(q * 0.76) + 'm0 ' + n(-q * 0.76) + 'l' + n(-q * 0.76) + ' ' + n(q * 0.76), 3, '#fff')); };
  // une petite pancarte de bois avec un nom
  D.nomme = function (l, h, m, k) { return r(-3, h / 2 - 2, 6, 14, 1, '#7a5030', S1) + r(-l / 2 + 2, -h / 2 + 3, l, h, 7, 'rgba(40,25,60,.2)') + r(-l / 2, -h / 2, l, h, 7, '#fff', S2) + r(-l / 2 + 3, -h / 2 + 3, l - 6, h - 6, 5, 'none', ' stroke="#d0453a" stroke-width="2.400"') + x(0, (k || 14) * 0.36, k || 14, m); };
  D.plaque = function (l, h, m, k) { return r(-l / 2 + 2, -h / 2 + 3, l, h, 5, 'rgba(40,25,60,.25)') + r(-l / 2, -h / 2, l, h, 5, '#2c5ea8', S2) + r(-l / 2 + 3, -h / 2 + 3, l - 6, h - 6, 3, 'none', ' stroke="#fff" stroke-width="1.500"') + x(0, (k || 13) * 0.36, k || 13, m, ' fill="#fff"'); };

  /* ---------- les cinq lieux de la carte, posés sur (0, 0) ---------- */
  D.LIEUX = {
    pays: function () { return D.arbre(30, 0, 0.600) + D.arbre(-34, -2, 0.500) + D.tente(-8, 2, 0.900) + D.qui(19, 4, 0.660, '#3f8fd0', '#c98a62', { sac: 1 }); },
    ville: function () { return D.bourg([[-34, -8, 0.800, 't'], [-16, -14, 0.900, 'e'], [14, -12, 0.860, 't'], [34, -6, 0.800, 't'], [-40, 2, 0.800], [-22, 3, 0.800], [0, 0, 0.800], [22, 3, 0.860], [40, 5, 0.760]], 9); },
    mer: function () { return D.phare(-34, 2, 0.900) + D.bourg([[22, -10, 0.800], [40, -4, 0.800], [30, 4, 0.860], [8, -4, 0.760], [46, 8, 0.720]], 5) + D.bateau(-6, 12, 0.620) + D.bateau(-40, 20, 0.420, 0, '#3f8fd0'); },
    campagne: function () { return D.reservoir(36, -4, 0.900) + D.bourg([[-30, -4, 0.800], [-8, -8, 0.900, 'e'], [16, 0, 0.900], [-22, 6, 0.860]], 4) + D.car(8, 14, 0.440, '#f2b233'); },
    montagne: function () { return D.bourg([[-22, -4, 0.820], [2, -10, 0.860, 'e'], [26, -2, 0.820], [-6, 6, 0.860], [18, 8, 0.800]], 5) + D.sapin(-40, 4, 0.700, 1) + D.sapin(44, 6, 0.760, 1); }
  };

  /* ---------- les petits objets, dans un carré de -22 à 22 ---------- */
  var O = D.O = {
    vague: function () { return c(0, 0, 21, '#2f8fc4', S2) + p('M-20 5C-16-12 2-16 10-6C3-8 0-1 6 3C12 7 18 4 20 1A21 21 0 0 1-20 5Z', '#8fdcf2') + t('M-14 12q5-4 10 0t10 0', 2, '#fff'); },
    sommet: function () { return c(0, 0, 21, '#cfe9f6', S2) + '<g transform="translate(0 15) scale(.92)">' + D.mont(0, 0, 18, 28, 1) + '</g>' + c(0, 0, 21, 'none', S2); },
    ble: function () { return c(0, 0, 21, '#fbe08a', S2) + t('M0 16V-8M-8 16Q-8 4-9-3M8 16Q8 4 9-3', 2, '#b07a20') + [[0, -10], [-9, -5], [9, -5]].map(function (q) { return a(q[0], q[1], e(0, -5, 2.400, 4, '#d9921e') + e(-3, 0, 2.400, 4, '#d9921e') + e(3, 0, 2.400, 4, '#d9921e') + e(-3, 6, 2.200, 3.600, '#d9921e') + e(3, 6, 2.200, 3.600, '#d9921e')); }).join(''); },
    fleuve: function () { return c(0, 0, 21, '#9fd57a', S2) + p('M6-20C-10-10 14-4-2 4C-14 10-8 16-12 17L4 20.500C4 12 18 8 12 0C8-6 16-12 11-18Z', 'url(#hEau)', S1); },
    goutte: function () { return p('M0-19C9-6 14 0 14 7A14 14 0 0 1-14 7C-14 0-9-6 0-19Z', '#4fb3df', S2) + p('M-8 6Q-7 14 0 15', 'none', ' stroke="#d9f3fc" stroke-width="3" stroke-linecap="round"'); },
    lit: function () { return r(-20, -2, 40, 12, 3, '#7a93d6', S2) + r(-18, -9, 13, 9, 3, '#fff', S2) + t('M-20-14V16M20 0V16M-20 10H20', 3.200, '#8a5a30'); },
    outil: function () { return r(-20, -8, 40, 24, 4, '#c0703a', S2) + t('M-8-8V-14H8V-8', 3) + t('M-20 2H20', 2) + r(-4, -1, 8, 7, 1.500, '#ffd86b', S1); },
    pas: function () { return D.car(0, 11, 0.800, '#e8622f'); },
    robinet: function () { return p('M-18-8H6Q16-8 16 4H7Q7 1 3 1H-18Z', '#aab6cc', S2) + t('M-5-8V-15M-12-16H2', 4, '#e0463f') + p('M11.500 8Q16 14 11.500 17Q7 14 11.500 8Z', '#4fb3df', S1); },
    ecole: function () { return r(-20, -4, 40, 20, 1, 'url(#hMur)', S2) + p('M-23-4L-14-14H14L23-4Z', 'url(#hArdoise)', S2) + r(-6, -18, 12, 14, 1, 'url(#hMur)', S2) + c(0, -11, 3.500, '#fff', S1) + p('M-4 16V6Q0 2 4 6V16Z', '#e8622f', S1) + r(-15, 2, 6, 6, 1, '#8fc4dc', S1) + r(9, 2, 6, 6, 1, '#8fc4dc', S1); },
    amis: function () { return D.qui(-10, 18, 1, '#e8622f', '#e8b48c') + D.qui(10, 18, 1, '#3f9d7a', '#9a6240', { tif: '#22202e' }); },
    bac: function () { return p('M-22 4H22L16 14H-16Z', '#fff', S2) + r(-12, -6, 24, 10, 2, '#3f8fd0', S2) + [-7, 0, 7].map(function (q) { return c(q, -1, 2, '#fff'); }).join('') + r(2, -15, 7, 9, 1, '#e8622f', S1) + t('M-22 17q5-4 11 0t11 0t11 0t11 0', 2, '#4fb3df'); },
    maree: function () { return c(5, -9, 9, '#ffe9a6', S2) + p('M-21 4Q-14-2-7 4T7 4T21 4V17H-21Z', 'url(#hEau)', S2) + t('M-14-14V-4M-18-8L-14-3L-10-8', 2.800, '#e8562f'); },
    neige: function () { return t('M0-18V18M-16-9L16 9M-16 9L16-9', 3.600, '#5fb0de') + t('M-5-15L0-10L5-15M-5 15L0 10L5 15', 2.600, '#5fb0de') + c(0, 0, 4, '#fff', S1); },
    metro: function () { return p('M-15 12V-10Q-15-17 0-17T15-10V12Q15 15 12 15H-12Q-15 15-15 12Z', '#3f9d7a', S2) + r(-11, -11, 22, 12, 2, '#d3eefa', S1) + c(-8, 8, 2.600, '#ffe07a', S1) + c(8, 8, 2.600, '#ffe07a', S1) + t('M-10 19L-6 15M10 19L6 15', 2.600); },
    abri: function () { return a(-3, 15, D.case(0, 0, 1.250, 0, 1)); },
    croix: function () { return t('M-19 14L19-14M-19-14L19 14', 9, '#e6cf98') + t('M-19 14L19-14M-19-14L19 14', 1.500, '#fff', ' stroke-dasharray="5 5"') + D.qui(-9, 4, 0.600, '#e8622f') + D.qui(9, 15, 0.600, '#3f8fd0'); },
    pont: function () { return p('M-21 6H21V16H-21Z', 'url(#hEau)', S1) + D.pont(0, 5, 0.640); },
    port: function () { return D.bateau(0, 10, 0.720) + t('M-20 17q5-4 10 0t10 0t10 0t10 0', 2, '#2f8fc4'); },
    puits: function () { return e(0, 12, 14, 4.500, '#b9a888', S2) + r(-14, -1, 28, 13, 0, 'url(#hPierre)', S2) + e(0, -1, 14, 4.500, '#3f7fa8', S2) + t('M-12-1V-14M12-1V-14', 2.800, '#7a5030') + p('M-18-12L0-21L18-12Z', 'url(#hTuile)', S2); },
    source: function () { return p('M-20 16C-20-6-8-16 2-14S20 0 20 16Z', '#a9a6c0', S2) + p('M-1-3C4 2 1 6 8 9S12 16 12 16H-4C-4 10-8 4-6-1Z', 'url(#hEau)', S1); },
    soleil: function () { var s = '', i, g; for (i = 0; i < 8; i++) { g = i * Math.PI / 4; s += t('M' + n(Math.cos(g) * 14) + ' ' + n(Math.sin(g) * 14) + 'L' + n(Math.cos(g) * 20) + ' ' + n(Math.sin(g) * 20), 3.200, '#f2a020'); } return s + c(0, 0, 10, '#ffd34d', S2); },
    butte: function () { return p('M-21 12Q-10 12-6 2T10-4T21 12Z', '#7fbf5e', S2) + p('M-21 12H21V18H-21Z', 'url(#hEau)', S1) + D.case(3, -4, 0.800, 0); },
    noms: function () { return a(0, -4, D.nomme(42, 22, 'Pont-', 13)); },
    phareO: function () { return D.phare(0, 18, 0.640); },
    fontaine: function () { return e(0, 12, 17, 6, 'url(#hPierre)', S2) + e(0, 10, 13, 4, '#5fc0e4', S1) + p('M-3 10V-7H3V10Z', 'url(#hPierre)', S1) + t('M0-8Q-2-16-10-10M0-8Q2-16 10-10', 2.600, '#5fc0e4'); }
  };
  D.objet = function (k, X, Y, z) { return a(X, Y, O[k](), z); };
  R.Dessins = D; if (typeof module !== 'undefined' && module.exports) module.exports = D;
})(typeof window !== 'undefined' ? window : globalThis);
