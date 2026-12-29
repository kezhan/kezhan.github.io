/* Les dessins du labo de la Terre, en SVG : Galet, les sept échelles de temps, les sept paysages, la Terre coupée, les sols et les vignettes. Chaque scène tient dans 360 × 300 ; le décor continue autour. Rien à télécharger. */
(function (R) {
  'use strict';
  var D = {}, E = D.E = '#1f2a4d', S = D.S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', S2 = D.S2 = ' stroke="' + E + '" stroke-width="2" stroke-linejoin="round" stroke-linecap="round"';
  D.TONS = ['#5a7bd6', '#e8794f', '#38a9d6', '#5bb062', '#62b9d9', '#c98146', '#7a5fc0'];
  var ROUGE = D.ROUGE = '#dc3b36', BLEU = D.BLEU = '#2f7fd8', OR = D.OR = '#ffc445', VERT = D.VERT = '#2c9a6a', PEAU = '#ffd9b8';
  var p = D.p = function (d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }, t = D.t = function (d, l, c, o) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + l + '" stroke-linecap="round" stroke-linejoin="round"' + (o || '') + '/>'; },
    c = D.c = function (x, y, r, f, o) { return '<circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + f + '"' + (o || '') + '/>'; }, e = D.e = function (x, y, a, b, f, o) { return '<ellipse cx="' + n(x) + '" cy="' + n(y) + '" rx="' + n(a) + '" ry="' + n(b) + '" fill="' + f + '"' + (o || '') + '/>'; },
    r = D.r = function (x, y, l, h, q, f, o) { return '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(Math.max(0, l)) + '" height="' + n(Math.max(0, h)) + '" rx="' + q + '" fill="' + f + '"' + (o || '') + '/>'; }, x = D.x = function (a, b, s, m, o) { return '<text x="' + n(a) + '" y="' + n(b) + '" font-size="' + s + '" text-anchor="middle"' + (o || ' fill="' + E + '"') + '>' + m + '</text>'; };
  function n(v) { return Math.round(v * 10) / 10; }
  D.n = n;
  D.svg = function (b, s, k) { return '<svg viewBox="' + b + '" class="' + (k || '') + '" aria-hidden="true" focusable="false">' + s + '</svg>'; };
  D.g = function (id, nom, s, tire) { return '<g data-g="' + id + '"' + (tire ? ' data-tire="1"' : '') + ' role="button" tabindex="0" aria-label="' + nom + '">' + s + '</g>'; };      // une partie qui se touche, ou qui se tire
  D.a = function (X, Y, s, k, tour) { return '<g transform="translate(' + n(X) + ' ' + n(Y) + ')' + (tour ? ' rotate(' + n(tour) + ')' : '') + (k && k !== 1 ? ' scale(' + k + ')' : '') + '">' + s + '</g>'; };
  D.fleche = function (x0, y0, x1, y1, coul, l) { var L = Math.hypot(x1 - x0, y1 - y0); if (L < 3) return ''; var u = (x1 - x0) / L, v = (y1 - y0) / L, q = Math.min(11, L * 0.6), a = x1 - u * q, b = y1 - v * q; return t('M' + n(x0) + ' ' + n(y0) + 'L' + n(a) + ' ' + n(b), l || 5, coul) + p('M' + n(x1) + ' ' + n(y1) + 'L' + n(a - v * q * 0.7) + ' ' + n(b + u * q * 0.7) + 'L' + n(a + v * q * 0.7) + ' ' + n(b - u * q * 0.7) + 'Z', coul, ' stroke="' + coul + '" stroke-width="2" stroke-linejoin="round"'); };
  // la pastille a la taille du mot : on le traduit donc avant de la mesurer
  function dansLaLangue(m) { var W = R.Langues; return W && W.active ? W.t(String(m)) : String(m); }
  function deja() { return R.Langues && R.Langues.active ? ' translate="no"' : ''; }
  D.mot = function (X, Y, m, o) { o = o || {}; m = dansLaLangue(m); var s = o.s || 14, w = String(m).length * s * 0.56 + 14; return r(X - w / 2, Y - s * 0.95, w, s * 1.4, s * 0.6, o.f || 'rgba(255,250,240,.92)', o.t ? ' stroke="' + E + '" stroke-width="1.6"' : '') + x(X, Y + s * 0.1, s, m, ' fill="' + (o.c || E) + '"' + deja()); };      // un mot sur sa pastille, toujours lisible
  D.ROCHE = '#a86b45'; D.CROUTE = '#b98455'; D.MANTEAU = '#c9603f'; D.MERC = '#2f8fc4';
  var T1 = function (k, l) { return ' stroke="' + k + '" stroke-width="' + (l || 1.6) + '" stroke-linejoin="round" stroke-linecap="round"'; };
  D.T1 = T1;
  D.defs = function () {
    function arrets(l) { return l.map(function (k, i) { return '<stop offset="' + (i / (l.length - 1)).toFixed(2) + '" stop-color="' + k + '"/>'; }).join(''); }
    function lin(id, l, h) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (h ? 1 : 0) + '" y2="' + (h ? 0 : 1) + '">' + arrets(l) + '</linearGradient>'; }
    function rad(id, l, X, Y, q) { return '<radialGradient id="' + id + '" cx="' + (X || 0.35) + '" cy="' + (Y || 0.3) + '" r="' + (q || 0.8) + '">' + arrets(l) + '</radialGradient>'; }
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('tNuit', ['#0c1236', '#1d2660', '#3a3f86']) + lin('tCiel', ['#6ec1f0', '#bfe6f6', '#eef8ec']) + lin('tSoir', ['#ffb98a', '#ffdcae', '#fff1d2']) + lin('tPole', ['#7fc6ee', '#cfeafa', '#f4fbff']) + lin('tOcre', ['#ffcf96', '#ffe5bd', '#fff4da']) + lin('tJeune', ['#241742', '#5b2f6d', '#c65c5c', '#f2a45e'])
      + lin('tMer', ['#58c0e4', '#2a86bd', '#1c5d94']) + lin('tHerbe', ['#97d877', '#57a951']) + lin('tCroute', ['#d3a06c', '#a9713f']) + lin('tFond', ['#7d6a72', '#54474f']) + lin('tManteau', ['#d9764a', '#b84a36', '#8f3030']) + lin('tGlace', ['#fdffff', '#cdeafa', '#9fd0ee']) + lin('tMetal', ['#f6f9fc', '#a9b8cb']) + lin('tBois', ['#efb06a', '#bd6f2c']) + lin('tPapier', ['#fffdf6', '#fff1d6']) + lin('tMagma', ['#ffe27a', '#ff9a3c', '#e2492b']) + lin('tNeige', ['#ffffff', '#dfeaf4']) + lin('tFroid', ['#4aa3ff', '#8fd0f5', '#ffe08a', '#ff9a4d', '#e2492b'], 1)
      + rad('tTerre', ['#9fe2ff', '#3f97dd', '#1c4f9c']) + rad('tNoyau', ['#fffbd8', '#ffdf6b', '#ffb52e'], 0.5, 0.5, 0.6) + rad('tExterne', ['#ffcf4d', '#ff9a30', '#f0702a'], 0.5, 0.5, 0.55) + rad('tManteauR', ['#e88a4e', '#cf5f3d', '#a83c34'], 0.5, 0.5, 0.5) + rad('tSoleil', ['#fff8cf', '#ffd64a', '#ffab2e'], 0.4, 0.4, 0.7) + rad('tLueur', ['rgba(255,240,170,.95)', 'rgba(255,214,110,.35)', 'rgba(255,214,110,0)'], 0.5, 0.5, 0.5) + rad('tGalet', ['#f3f0ea', '#c3bcb6', '#8f8792']) + rad('tGoutte', ['#e2f7ff', '#5cbdf0', '#1f7fc4'])
      + '<clipPath id="tRond"><circle r="43"/></clipPath><clipPath id="tLoupe"><circle r="38"/></clipPath><clipPath id="tCarte"><rect x="8" y="26" width="344" height="180" rx="12"/></clipPath><clipPath id="tBac1"><rect x="20" y="70" width="150" height="178"/></clipPath><clipPath id="tBac2"><rect x="190" y="70" width="150" height="178"/></clipPath></defs></svg>';
  };

  /* ---------- Galet, le caillou roulé par la rivière ---------- */
  D.galet = function (h) {
    var bravo = h === 'bravo', ch = h === 'cherche', y = bravo ? -8 : 0;
    function oeil(X) { return c(X, 2 + y, 11.5, '#fff', S2) + (bravo ? t('M' + (X - 6) + ' ' + (4 + y) + 'Q' + X + ' ' + (-5 + y) + ' ' + (X + 6) + ' ' + (4 + y), 3.4) : c(X + (ch ? 3.5 : 1), (ch ? -2 : 3) + y, 5.4, E) + c(X + (ch ? 5.5 : 3), (ch ? -4.5 : 0) + y, 1.8, '#fff')); }
    var marteau = D.a(bravo ? 58 : 54, bravo ? -30 : 24, t('M0 26V-8', 5, '#b9733a') + p('M-15-16H12L20-10L12-4H-15Z', 'url(#tMetal)', S2), 1, bravo ? 14 : 20);
    return D.svg('-74 -84 148 152', e(0, 60, 50, 6, 'rgba(31,42,77,.2)') + marteau + t('M-18 44v12h-9M18 44v12h9', 6, '#7c7480')
      + p('M-50 ' + (18 + y) + 'Q-56 ' + (-24 + y) + ' -14 ' + (-34 + y) + 'Q34 ' + (-42 + y) + ' 50 ' + (-6 + y) + 'Q60 ' + (30 + y) + ' 24 ' + (46 + y / 2) + 'Q-34 ' + (56 + y / 2) + ' -50 ' + (18 + y) + 'Z', 'url(#tGalet)', S) + t('M-44 ' + (24 + y) + 'Q-10 ' + (40 + y) + ' 50 ' + (22 + y), 3.6, '#fffdf8', ' opacity=".75"') + [[-36, 6], [38, 30], [30, 36], [-26, 38], [40, -2]].map(function (q) { return c(q[0], q[1] + y, 2, '#8a8190', ' opacity=".6"'); }).join('')
      + p('M-38 ' + (-22 + y) + 'Q-34 ' + (-62 + y) + ' 2 ' + (-63 + y) + 'Q38 ' + (-62 + y) + ' 42 ' + (-24 + y) + 'Q2 ' + (-38 + y) + ' -38 ' + (-22 + y) + 'Z', OR, S) + t('M-44 ' + (-18 + y) + 'Q2 ' + (-38 + y) + ' 48 ' + (-20 + y), 6, '#e0981c') + t('M-2 ' + (-62 + y) + 'V' + (-38 + y), 3, '#e0981c') + c(1, -46 + y, 8, '#fffbe0', S2) + t('M-24 ' + (-46 + y) + 'Q-20 ' + (-54 + y) + ' -12 ' + (-56 + y), 3.4, '#fff3b8')
      + oeil(-13) + oeil(15) + e(-29, 16 + y, 5, 3.4, '#ff9d8a', ' opacity=".8"') + e(32, 16 + y, 5, 3.4, '#ff9d8a', ' opacity=".8"')
      + (bravo ? p('M-8 ' + (18 + y) + 'Q1 ' + (35 + y) + ' 11 ' + (18 + y) + 'Z', '#8c2430', S2) : ch ? e(2, 22 + y, 3.6, 4.4, '#8c2430') : t('M-7 ' + (19 + y) + 'Q1 ' + (27 + y) + ' 10 ' + (19 + y), 3)) + (bravo ? t('M-48 ' + (14 + y) + 'Q-66 4 -64-14M50 ' + (10 + y) + 'Q58 4 56 0', 5, '#7c7480') : ''), 'galet');
  };

  /* ---------- les petites choses ---------- */
  function nuage(X, Y, k, o, f) { f = f || '#fff'; return D.a(X, Y, '<g opacity="' + (o || 0.95) + '">' + e(0, 0, 32, 9, f) + e(-13, -7, 14, 10, f) + e(8, -9, 18, 13, f) + '</g>', k); }
  D.nuage = nuage;
  D.soleil = function (X, Y, q) { var s = '', i; for (i = 0; i < 12; i++) s += t('M0 ' + n(-q * 1.25) + 'V' + n(-q * 1.5), q * 0.16, '#ffd64a', ' transform="rotate(' + i * 30 + ')"'); return D.a(X, Y, c(0, 0, q * 2.3, 'url(#tLueur)') + s + c(0, 0, q, 'url(#tSoleil)', S2)); };
  D.arbre = function (X, Y, k) { return D.a(X, Y, p('M-5 0Q-2-18-6-34H6Q3-18 6 0Z', '#8a5a30', S2) + p('M-26-32Q-36-50-20-58Q-14-76 4-72Q26-72 26-54Q36-38 18-30Q-6-22-26-32Z', '#6cbf4c', S2) + t('M-18-46Q-14-62 0-62', 4, '#a4e07e'), k); };
  D.sapin = function (X, Y, k) { return D.a(X, Y, r(-3, -8, 6, 8, 1, '#7a4a22') + p('M0-52L16-28H9L20-8H-20L-9-28H-16Z', '#3f8f5e', S2), k); };
  D.maison = function (X, Y, k, coul) { return D.a(X, Y, r(-20, -24, 40, 24, 1, '#fff3da', S2) + p('M-25-23L0-44L25-23Z', coul || '#e2694a', S2) + r(-5, -14, 10, 14, 1, '#8a5a30', S2) + r(9, -18, 8, 8, 1, '#8fd0f5', S2) + r(-17, -18, 8, 8, 1, '#8fd0f5', S2), k); };
  D.eolienne = function (X, Y, k, tour) { var s = p('M-3 0L-1.6-78H1.6L3 0Z', '#fff', S2), i; for (i = 0; i < 3; i++) s += '<g transform="translate(0 -78) rotate(' + n(i * 120 + (tour || 0)) + ')">' + p('M-1 0Q-6-14 0-40Q4-14 2 0Z', '#fff', S2) + '</g>'; return D.a(X, Y, s + c(0, -78, 4, '#fff', S2), k); };
  D.goutte = function (X, Y, q, visage) { return D.a(X, Y, p('M0-17Q13-2 13 7A13 13 0 0 1-13 7Q-13-2 0-17Z', 'url(#tGoutte)', S2) + e(-5, 6, 2.6, 5, 'rgba(255,255,255,.75)') + (visage === false ? '' : c(-3, 5, 1.7, E) + c(6, 5, 1.7, E) + t('M-1 10q2.500 2.500 5 0', 1.6)), q / 13); };
  D.drapeau = function (X, Y, coul, h) { h = h || 34; return t('M' + n(X) + ' ' + n(Y) + 'v' + (-h), 3) + p('M' + n(X) + ' ' + n(Y - h) + 'l20 6l-20 8Z', coul || ROUGE, S2); };
  D.enfant = function (X, Y, k) { return D.a(X, Y, t('M-4 0V-10M4 0V-10', 4, '#3f63c8') + p('M-8-9L-6-24H6L8-9Z', ROUGE, S2) + c(0, -31, 8, '#d99a6c', S2) + p('M-8-32Q-8-42 0-42Q9-42 8-31Q2-37-8-32Z', '#3a2a2a', S2) + c(-2, -30, 1.1, E) + c(4, -30, 1.1, E), k); };
  D.volcan = function (X, Y, k, actif) { return D.a(X, Y, (actif ? nuage(4, -78, 0.8, 0.9, '#8d8490') + nuage(16, -96, 1, 0.75, '#a9a2ad') : '') + p('M-46 0Q-18-20-11-56Q0-50 11-56Q18-20 46 0Z', '#8c6a5c', S2) + p('M-11-56Q0-50 11-56L15-42Q8-34 4-42Q0-26-5-40Q-9-32-14-43Z', 'url(#tMagma)', S2), k); };
  D.trilobite = function (X, Y, k, tour) { return D.a(X, Y, p('M-9-14Q0-22 9-14Q15-6 10-2V10Q6 20 0 22Q-6 20-10 10V-2Q-15-6-9-14Z', '#8d6b52', S2) + t('M-9 0H9M-9 5H9M-8 10H8M-5 15H5M-3-12V16M3-12V16', 1.6, '#5c4433') + c(-6, -10, 1.8, E) + c(6, -10, 1.8, E), k, tour); };
  D.ammonite = function (X, Y, k, tour) { return D.a(X, Y, c(0, 0, 15, '#d8b48a', S2) + p('M10-11Q24-10 24 4Q18 4 14 5Z', '#d8b48a', S2) + t('M13 2A13 13 0 1 1 6-9A9 9 0 1 0 8 4A6 6 0 1 1 2-5', 2.2, '#8a5f3a') + t('M-13 4l-4 2M-9 11l-3 4M0 14v4M-13-6l-4-2M-6-13l-2-4', 1.6, '#8a5f3a'), k, tour); };
  D.dino = function (X, Y, k) { return D.a(X, Y, p('M-46-10Q-30-14-22-24Q-6-38 12-28Q20-44 22-58Q24-70 38-68Q50-66 48-58L34-54Q32-34 26-18Q22-8 14-8L14 0H6L4-9H-12L-13 0H-21L-22-10Q-34-6-46-10Z', '#79b56a', S2) + c(37, -62, 2, E) + t('M-14-24q4 4 0 8M0-28q4 5 0 10M12-24q3 4 0 8', 3, '#5a944e'), k); };
  D.coquille = function (X, Y, k) { return D.a(X, Y, p('M0 8Q-14 4-13-6Q-6-14 0-13Q8-14 13-6Q14 4 0 8Z', '#fbe3cf', S2) + t('M0 7V-11M-2 6L-8-8M2 6L8-8', 1.4, '#c98f68'), k); };
  D.montre = function (X, Y, q, a, b) { return c(X, Y, q, '#fffaf0', S2) + t('M' + X + ' ' + Y + 'l' + n(q * 0.45 * Math.sin(a)) + ' ' + n(-q * 0.45 * Math.cos(a)) + 'M' + X + ' ' + Y + 'l' + n(q * 0.7 * Math.sin(b)) + ' ' + n(-q * 0.7 * Math.cos(b)), 2.6, ROUGE) + c(X, Y, 2.4, E); };

  /* ---------- la Terre, entière ou coupée ---------- */
  var TERRES = [[-54, -30, -34, -48, -8, -44, 2, -26, -14, -12, -10, 6, -26, 14, -34, -2, -52, -8], [14, -40, 38, -48, 60, -26, 66, 0, 48, 4, 40, -14, 22, -16], [-22, 26, -6, 24, 2, 40, -10, 62, -20, 50], [24, 14, 42, 16, 44, 36, 30, 50, 20, 32]];
  D.terre = function (X, Y, q, tour) { return D.a(X, Y, c(0, 0, q * 1.09, 'rgba(120,200,255,.3)') + c(0, 0, q, 'url(#tTerre)', S2) + '<g transform="rotate(' + n(tour || 0) + ') scale(' + n(q / 7.2) / 10 + ')">' + TERRES.map(function (l) { return poly(l, '#79c86a', T1('#4f9a4c', 2)); }).join('') + '</g>' + e(-q * 0.4, -q * 0.5, q * 0.24, q * 0.14, 'rgba(255,255,255,.4)', ' transform="rotate(-35 ' + n(-q * 0.4) + ' ' + n(-q * 0.5) + ')"')); };
  function poly(l, f, o) { var s = '', i; for (i = 0; i < l.length; i += 2) { var a = l[i], b = l[i + 1], c2 = l[(i + 2) % l.length], d2 = l[(i + 3) % l.length]; s += (i ? 'Q' + a + ' ' + b + ' ' : 'M' + n((l[l.length - 2] + a) / 2) + ' ' + n((l[l.length - 1] + b) / 2) + 'Q' + a + ' ' + b + ' ') + n((a + c2) / 2) + ' ' + n((b + d2) / 2); } return p(s + 'Z', f, o); }
  D.poly = poly;
  // coupée : la moitié droite montre l'intérieur, à l'échelle, sauf la croûte, dessinée bien trop épaisse
  D.coupe = function (X, Y, q) {
    function demi(R, f, o) { return p('M0 ' + n(-R) + 'A' + n(R) + ' ' + n(R) + ' 0 0 1 0 ' + n(R) + 'Z', f, o); }
    return D.a(X, Y, c(0, 0, q * 1.07, 'rgba(120,200,255,.3)') + c(0, 0, q, 'url(#tTerre)', S2) + '<clipPath id="tMoitie' + Math.round(q) + '"><path d="M0 ' + n(-q) + 'A' + n(q) + ' ' + n(q) + ' 0 0 0 0 ' + n(q) + 'Z"/></clipPath><g clip-path="url(#tMoitie' + Math.round(q) + ')"><g transform="scale(' + n(q / 7.2) / 10 + ')">' + poly([-54, -44, -34, -58, -8, -54, 2, -26, -14, -12, -10, 6, -26, 14, -44, -2, -62, -8], '#79c86a', T1('#4f9a4c', 2)) + poly([-30, 24, -6, 20, 2, 40, -10, 64, -26, 50], '#79c86a', T1('#4f9a4c', 2)) + '</g></g>'
      + demi(q, '#b98455', S2) + demi(q * 0.965, 'url(#tManteauR)') + [0.88, 0.78, 0.68].map(function (k, i) { return t('M' + n(q * k * Math.sin(0.5 + i * 0.7)) + ' ' + n(-q * k * Math.cos(0.5 + i * 0.7)) + 'A' + n(q * k) + ' ' + n(q * k) + ' 0 0 1 ' + n(q * k * Math.sin(1.1 + i * 0.7)) + ' ' + n(-q * k * Math.cos(1.1 + i * 0.7)), 2, 'rgba(255,220,170,.4)'); }).join('') + demi(q * 0.545, 'url(#tExterne)', T1(E, 1.6)) + demi(q * 0.196, 'url(#tNoyau)', T1(E, 1.6)) + t('M0 ' + n(-q) + 'V' + n(q), 2));
  };

  /* ---------- les paysages ---------- */
  function collines(Y, h, coul) { var i, s = 'M-600 ' + (Y + 60); for (i = 0; i <= 13; i++) s += (i ? 'Q' + (-660 + i * 120) + ' ' + (Y - h * (i % 3 === 1 ? 1.5 : i % 2 ? 0.6 : 1)) + ' ' : 'L') + (-600 + i * 120) + ' ' + Y; return p(s + 'V700H-600Z', coul); }
  function pics(Y, h, coul, neige) { var i, s = '', X, H; for (i = -4; i < 9; i++) { X = i * 118 + (i * 37 % 30); H = h * (0.65 + (Math.abs(i * 29) % 40) / 90); s += p('M' + (X - 92) + ' ' + Y + 'L' + X + ' ' + n(Y - H) + 'L' + (X + 92) + ' ' + Y + 'Z', coul) + (neige ? p('M' + X + ' ' + n(Y - H) + 'l' + n(92 * 0.32) + ' ' + n(H * 0.32) + 'l-12-5l-9 9l-9-8l-11 9l-8-8l-' + n(92 * 0.32 * 2 - 49) + ' 3Z', 'url(#tNeige)') : ''); } return s; }
  D.pics = pics; D.collines = collines;
  function etoiles(g, nb) { var s = '', i, a = 7 + g; for (i = 0; i < nb; i++) { a = (a * 7919 + 104729) % 1000003; var X = a % 1500 - 570, Y = (a * 31 % 1000003) % 960 - 480; s += c(X, Y, 0.8 + (a % 5) * 0.32, i % 7 ? '#fff' : '#ffe39a', ' opacity="' + (0.45 + (a % 6) / 11).toFixed(2) + '"'); } return s; }
  D.etoiles = etoiles;
  function strates(Y) { var K = ['#e8b77c', '#c98146', '#efcf9c', '#b5673f', '#dba263', '#9b5539', '#e3bb86', '#85493a'], s = '', i, X; for (i = 0; i < 10; i++) { var y = Y + i * 26, d = 'M-600 ' + y; for (X = -600; X < 960; X += 120) d += 'Q' + (X + 60) + ' ' + (y + (i % 2 ? 5 : -5)) + ' ' + (X + 120) + ' ' + y; s += p(d + 'V720H-600Z', K[i % 8]); } return s; }
  D.strates = strates;
  D.ciel = function (g) { return r(-600, -500, 1560, 1460, 0, 'url(#' + g + ')'); };
  D.decors = [
    function () { return D.ciel('tNuit') + etoiles(1, 130); },
    function () { return r(-600, -500, 1560, 760, 0, 'url(#tCiel)') + nuage(90, -60, 1.3) + nuage(300, 30, 0.9) + nuage(-150, -30, 1.3) + collines(214, 40, '#a9d9a0') + collines(238, 22, '#7fc768') + [-250, -120, 40, 330, 450].map(function (X, i) { return D.maison(X, 252, 0.9 + (i % 2) * 0.2, i % 2 ? '#4f86c9' : '#e2694a'); }).join('') + D.arbre(-60, 254, 0.8) + D.arbre(270, 254, 0.8) + r(-600, 250, 1560, 700, 0, 'url(#tHerbe)'); },
    function () { return r(-600, -500, 1560, 740, 0, 'url(#tCiel)') + D.soleil(310, 110, 18) + nuage(120, 100, 1.2) + nuage(-110, 120, 1.4) + nuage(440, 90, 1.1) + pics(222, 80, '#8fa6bf', true) + collines(232, 16, '#8fd07a') + r(-600, 230, 1560, 700, 0, 'url(#tMer)') + t('M-500 246H-420M-60 252H30M200 246H280M470 254H560M60 290H130M300 320H370', 3, '#bfe8f6'); },
    function () { return r(-600, -500, 1560, 760, 0, 'url(#tSoir)') + D.soleil(60, 62, 17) + nuage(250, 100, 1.1, 0.8) + collines(216, 34, '#c4dc93') + D.eolienne(340, 232, 0.9, 20) + D.eolienne(-90, 236, 1.1, 50) + D.eolienne(430, 236, 1.1, 80) + collines(240, 18, '#8fcb70') + D.maison(200, 254, 1) + D.arbre(260, 256, 0.9) + D.arbre(-150, 256, 1.1) + r(-600, 252, 1560, 700, 0, 'url(#tHerbe)'); },
    function () { return r(-600, -500, 1560, 760, 0, 'url(#tPole)') + pics(224, 90, '#a9cfe8', true) + r(-600, 222, 1560, 740, 0, 'url(#tNeige)') + t('M-500 246q60-10 120 0M20 250q60-10 120 0M300 262q60-10 120 0M-100 300q60-10 120 0M180 330q60-10 120 0', 3, '#b9d9ee'); },
    function () { return r(-600, -500, 1560, 700, 0, 'url(#tOcre)') + D.soleil(300, 106, 15) + pics(198, 90, '#d99a68') + strates(180); },
    function () { return r(-600, -500, 1560, 760, 0, 'url(#tJeune)') + etoiles(5, 50).replace(/cy="(\d\d\d)/g, 'cy="-$1') + D.a(310, 120, c(0, 0, 26, '#efe3d2', T1('#8c6a7a')) + c(-8, 6, 5, '#cdbba9') + c(9, -7, 4, '#cdbba9')) + D.volcan(90, 236, 1.1, true) + D.volcan(-160, 240, 1.4, true) + D.volcan(430, 240, 1.3, true) + r(-600, 232, 1560, 700, 0, '#5b3a4c') + t('M-400 262q90 14 160-4M40 268q90 14 160-4M250 300q90 14 160-4', 5, '#ff8a3c'); }
  ];

  /* ---------- une image ronde par échelle de temps ---------- */
  var SIGNES = [
    function () { return D.terre(0, 0, 27, -10) + t('M0-38A38 38 0 0 1 38 0', 4, OR) + p('M38 9l-8-9h16Z', OR, S2); },
    function () { return r(-34, -20, 68, 40, 6, '#fffaf0', S2) + t('M-30 0h14l4-6l4 12l5-28l6 40l5-24l4 10l4-4h12', 3, ROUGE); },
    function () { return D.soleil(12, -12, 13) + nuage(-6, 8, 0.9, 1) + D.goutte(-14, 26, 7, false) + D.goutte(4, 28, 7, false); },
    function () { return D.arbre(-12, 32, 0.8) + D.enfant(18, 32, 0.9); },
    function () { var s = '', i; for (i = 0; i < 6; i++) s += '<g transform="rotate(' + i * 60 + ')">' + t('M0 0V-32M-7-25L0-18L7-25M-5-15L0-10L5-15', 4, '#3f8fc4') + '</g>'; return s; },
    function () { return p('M-40 30L-10-26L8 6L18-10L42 30Z', '#a86b45', S2) + p('M-10-26L2-5L-5-8L-11-2L-20-7Z', '#fff', S2) + t('M-30 18H34', 3, '#efcf9c'); },
    function () { return c(0, 0, 27, '#6b3148', S2) + t('M-20-6q12 8 20-2t18 4M-16 12q14 6 28-4', 4, '#ff9a3c') + c(-6, -15, 4, '#ffcf4d') + D.a(30, -28, p('M0-8l2 6l6 2l-6 2l-2 6l-2-6l-6-2l6-2Z', OR, S2)); }
  ];
  D.visage = function (i) { return c(0, 0, 47, '#fffaf0', S) + '<g clip-path="url(#tRond)">' + c(0, 0, 44, D.TONS[i], ' opacity=".38"') + SIGNES[i]() + '</g>' + c(0, 0, 43, 'none', S2); };
  D.medaillon = function (i, X, Y) { return D.a(X || 29, Y || 29, D.visage(i), 0.52); };
  D.plaque = function (lire) { lire = dansLaLangue(lire); var m = lire.length, w = Math.min(340, m * 8.6 + 30); return r(180 - w / 2, 266, w, 29, 12, '#fffaf0', S2) + x(180, 286.5, 16.5, lire, ' fill="' + E + '"' + deja()); };
  D.cadre = function (i, lire, dedans, decor) { return (decor === undefined ? D.decors[i]() : decor) + dedans + D.medaillon(i) + (lire ? D.plaque(lire) : ''); };

  /* ---------- les vignettes de l'accueil : 100 × 80 ---------- */
  var V = {
    temps: function () { return D.terre(40, 42, 28, -8) + D.montre(76, 26, 17, 1, 3.6); },
    dedans: function () { return D.coupe(50, 40, 34); },
    faille: function () { return p('M4 12H48V72H4Z', '#8fd07a', S2) + p('M52 12H96V72H52Z', '#e6c98a', S2) + t('M4 30H48M52 46H96', 9, '#5b6072') + t('M8 30H46M56 46H94', 1.6, '#ffe58a', ' stroke-dasharray="6 5"') + t('M50 8V76', 4, ROUGE); },
    epicentre: function () { return r(4, 8, 92, 64, 10, '#bfe3a8', S2) + c(34, 32, 20, 'none', T1(BLEU, 3)) + c(66, 32, 18, 'none', T1(VERT, 3)) + c(54, 56, 16, 'none', T1('#8b5fd0', 3)) + D.a(51, 41, p('M0-10l3 7l7 1l-5 5l1 7l-6-4l-6 4l1-7l-5-5l7-1Z', ROUGE, S2)); },
    immeuble: function () { return r(10, 44, 20, 26, 2, '#ffd9a0', S2) + p('M42 70Q44 40 52 18L70 22Q62 44 62 70Z', '#8fc4ee', S2) + r(78, 34, 16, 36, 2, '#c9b3ea', S2) + r(4, 70, 92, 6, 3, '#8a5a30', S2) + t('M50 28l14 3M47 40l15 2M46 52l15 1', 3, '#fff'); },
    goutte: function () { return nuage(66, 24, 0.9, 1) + D.goutte(36, 40, 19) + r(4, 66, 92, 10, 5, 'url(#tMer)', S2); },
    meteo: function () { return r(8, 8, 84, 64, 8, '#fffaf0', S2) + [10, 18, 30, 44, 50, 40, 26, 14, 8].map(function (h, i) { return r(14 + i * 8.2, 66 - h, 7, h, 2, i > 6 ? ROUGE : i > 4 ? '#ffab2e' : BLEU); }).join(''); },
    glace: function () { return r(8, 30, 84, 44, 6, 'url(#tMer)', S2) + p('M28 30L40 10L56 14L64 30L58 60L36 58Z', 'url(#tGlace)', S2) + t('M8 30H28M64 30H92', 3, '#dff5ff'); },
    serre: function () { return D.terre(48, 46, 22) + c(48, 46, 30, 'none', T1('#ff9a4d', 5) + ' opacity=".8"') + D.soleil(88, 14, 8) + t('M34 14q5-6 0-12M48 12q5-6 0-12', 3, ROUGE); },
    gestes: function () { return c(18, 58, 6, '#ffd968', S2) + c(40, 50, 14, '#8fd07a', S2) + c(74, 40, 24, '#8fc4ee', S2) + t('M18 64v12M40 64v12M74 64v12', 2); },
    baignoire: function () { return p('M10 34H90Q90 68 72 70H28Q10 68 10 34Z', '#fff', S2) + p('M14 44H86Q82 64 70 66H30Q18 64 14 44Z', '#a9b0c0') + t('M72 8h14v14', 7, '#8795ac') + t('M72 8h14v14', 3, '#dfe7f0') + t('M86 26v14', 4, '#7f889c') + t('M30 70v7M70 70v7', 4); },
    carotte: function () { return '<g transform="rotate(-24 50 40)">' + r(4, 28, 92, 24, 11, 'url(#tGlace)', S2) + t('M20 30v20M34 30v20M50 30v20M66 30v20M80 30v20', 2, '#6fb4dc') + [[26, 38], [42, 44], [58, 36], [73, 42]].map(function (q) { return c(q[0], q[1], 3, '#fff', T1('#6fb4dc')); }).join('') + '</g>'; },
    plaques: function () { return p('M4 46H40L52 18L62 46H96V72H4Z', '#b98455', S2) + p('M44 36L52 18L59 36L52 32Z', '#fff', S2) + D.fleche(6, 60, 34, 60, OR, 5) + D.fleche(94, 60, 66, 60, OR, 5); },
    roches: function () { return p('M10 34L24 18L42 24L44 42L24 48Z', '#cfa6a0', S2) + c(24, 32, 2.4, '#fff') + c(33, 38, 2.4, E) + p('M56 24H88V46H56Z', '#e8c98a', S2) + t('M58 32H86M58 39H86', 2, '#b98455') + p('M32 56Q50 48 66 58Q70 72 50 74Q30 74 32 56Z', '#8f97ad', S2) + t('M36 62q14-6 28 2M37 68q12-4 26 1', 2.4, '#dfe3ee'); },
    couches: function () { return ['#e8b77c', '#c98146', '#efcf9c', '#9b5539'].map(function (k, i) { return r(10, 10 + i * 16, 80, 16, 0, k, S2); }).join('') + D.ammonite(34, 34, 0.5) + D.trilobite(66, 66, 0.4); },
    dater: function () { var s = r(12, 10, 76, 60, 10, '#fffaf0', S2), i; for (i = 0; i < 15; i++) s += c(24 + (i % 5) * 13, 24 + Math.floor(i / 5) * 16, 5, i % 2 ? '#8795ac' : '#ffab2e', T1(E)); return s; },
    annee: function () { return c(50, 40, 33, '#fffaf0', S) + p('M50 40V11A29 29 0 1 1 29 20Z', '#8f7fd0') + p('M50 40L29 20A29 29 0 0 1 46 11.500Z', '#79c86a') + p('M50 40L46 11.500A29 29 0 0 1 50 11Z', ROUGE) + c(50, 40, 4, E); }
  };
  D.icone = function (id) { return D.svg('0 0 100 80', V[id](), 'icone'); };
  D.VIGNETTES = V;
  if (typeof module === 'object' && module.exports) module.exports = D; else R.Dessins = D;
})(this);
