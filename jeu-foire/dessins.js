/* Les dessins de la foire, en SVG : Domino la coccinelle, les enfants, les stands, les graphiques. Chaque scène tient dans 360 × 300 ; le décor continue autour. Rien à télécharger.
 * Un graphique est toujours à l'échelle : une barre deux fois plus haute compte deux fois plus. */
(function (R) {
  'use strict';
  var D = {}, E = D.E = '#1f2a4d', S = D.S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', S2 = D.S2 = ' stroke="' + E + '" stroke-width="2" stroke-linejoin="round" stroke-linecap="round"';
  D.TONS = ['#ff7a59', '#ffb629', '#7cc35a', '#2fb5a5', '#4aa3ff', '#6f7bf0', '#a56be0', '#e667a8', '#f0564a', '#e98a2b'];
  var ROUGE = D.ROUGE = '#e8463f', BLEU = D.BLEU = '#2f7fd8', OR = D.OR = '#ffc445', VERT = D.VERT = '#2c9a6a', GRIS = '#d9dfec';
  var p = D.p = function (d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }, t = D.t = function (d, l, c, o) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + l + '" stroke-linecap="round" stroke-linejoin="round"' + (o || '') + '/>'; },
    c = D.c = function (x, y, r, f, o) { return '<circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + f + '"' + (o || '') + '/>'; }, e = D.e = function (x, y, a, b, f, o) { return '<ellipse cx="' + n(x) + '" cy="' + n(y) + '" rx="' + n(a) + '" ry="' + n(b) + '" fill="' + f + '"' + (o || '') + '/>'; },
    r = D.r = function (x, y, l, h, q, f, o) { return '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(l) + '" height="' + n(Math.max(0, h)) + '" rx="' + q + '" fill="' + f + '"' + (o || '') + '/>'; }, x = D.x = function (a, b, s, m, o) { return '<text x="' + n(a) + '" y="' + n(b) + '" font-size="' + s + '" text-anchor="middle"' + (o || ' fill="' + E + '"') + '>' + m + '</text>'; };
  function n(v) { return Math.round(v * 10) / 10; }
  D.n = n;
  D.svg = function (b, s, k) { return '<svg viewBox="' + b + '" class="' + (k || '') + '" aria-hidden="true" focusable="false">' + s + '</svg>'; };
  D.g = function (id, nom, s, o) { return '<g data-g="' + id + '" role="button" tabindex="0" aria-label="' + nom + '"' + (o || '') + '>' + s + '</g>'; };      // une partie qui se touche
  D.a = function (X, Y, s, k) { return '<g transform="translate(' + n(X) + ' ' + n(Y) + ')' + (k ? ' scale(' + k + ')' : '') + '">' + s + '</g>'; };
  D.defs = function () {
    function lin(id, a, b, h) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (h ? 1 : 0) + '" y2="' + (h ? 0 : 1) + '"><stop offset="0" stop-color="' + a + '"/><stop offset="1" stop-color="' + b + '"/></linearGradient>'; }
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('fCiel', '#8fd6f2', '#e4f6ee') + lin('fHerbe', '#93d673', '#5cae55') + lin('fBois', '#efb06a', '#c5772f') + lin('fBois2', '#c5772f', '#8d4c1c') + lin('fDos', '#ff6a58', '#d32f33') + lin('fPapier', '#fffdf6', '#fff1d6') + lin('fOr', '#ffe28a', '#f0a81e') + lin('fVerre', '#ffffff', '#bfe3f5', 1)
      + '<radialGradient id="fRouge" cx=".35" cy=".3" r=".8"><stop offset="0" stop-color="#ff9a8a"/><stop offset="1" stop-color="#d9352f"/></radialGradient><radialGradient id="fBleu" cx=".35" cy=".3" r=".8"><stop offset="0" stop-color="#a5d2ff"/><stop offset="1" stop-color="#2a72c8"/></radialGradient><radialGradient id="fJaune" cx=".35" cy=".3" r=".8"><stop offset="0" stop-color="#fff3b8"/><stop offset="1" stop-color="#f0a81e"/></radialGradient></defs></svg>';
  };

  /* ---------- Domino, la coccinelle qui porte des points comme un dé ---------- */
  D.domino = function (h) {
    var bravo = h === 'bravo', cherche = h === 'cherche', aile = bravo ? 28 : 4;
    function oeil(X) { return bravo ? t('M' + (X - 8) + '-22Q' + X + '-33 ' + (X + 8) + '-22', 4) : e(X, -24, 9, 11, '#fff', S2) + c(X + (cherche ? 3 : 1), -23 + (cherche ? -4 : 2), 5, E) + c(X + 3, -27, 1.8, '#fff'); }
    function coque(s) { return '<g transform="scale(' + s + ' 1) rotate(' + -aile + ' 0 -4)">' + p('M0-6Q42-8 44 28Q42 60 0 62Z', 'url(#fDos)', S) + c(22, 12, 6, E) + c(26, 34, 6, E) + c(14, 50, 5, E) + p('M8 0Q26 0 34 14', 'none', ' stroke="#ffb3a6" stroke-width="4" stroke-linecap="round"') + '</g>'; }
    return D.svg('-84 -76 168 146', e(0, 65, 44, 5, 'rgba(31,42,77,.2)') + t('M-20 58V64M20 58V64', 7) + (bravo ? t('M-36 8Q-62-4-64-30M36 8Q62-4 64-30', 7) + c(-64, -32, 6, E) + c(64, -32, 6, E) : t('M-38 14Q-56 22-58 38M38 14Q' + (cherche ? '58 6 56-14' : '56 22 58 38'), 7))
      + (bravo ? p('M0 0Q-40 20-70 54Q-30 62 0 40Q30 62 70 54Q40 20 0 0Z', 'rgba(255,255,255,.75)', S2) : '') + e(0, 28, 34, 34, '#35406b') + coque(-1) + coque(1) + c(0, -24, 32, '#35406b', S) + p('M-27-20Q-27-44 0-42Q27-44 27-20Q26 4 0 5Q-26 4-27-20Z', '#ffe0c2') + t('M-14-54Q-18-66-28-68M14-54Q18-66 28-68', 3.4) + c(-29, -68, 5, ROUGE, S2) + c(29, -68, 5, ROUGE, S2)
      + oeil(-12) + oeil(12) + e(-21, -10, 5, 3.4, '#ff9d8a', ' opacity=".8"') + e(21, -10, 5, 3.4, '#ff9d8a', ' opacity=".8"') + (bravo ? p('M-9-10Q0 6 9-10Z', '#8c2430', S2) : cherche ? e(0, -6, 3.6, 4, '#8c2430') : t('M-7-8Q0-1 7-8', 3)), 'domino');
  };

  /* ---------- le décor : le ciel, la grande roue, les tentes ; puis un stand à rayures et son tableau ---------- */
  function tente(X, Y, k, a) { var i, w = 2.2 / Math.sqrt(k), T = ' stroke="' + E + '" stroke-width="' + n(w) + '" stroke-linejoin="round"', s = p('M-40 0L-34-46L0-74L34-46L40 0Z', '#fff', T); for (i = 0; i < 3; i++) s += p(['M-40 0L-34-46L0-74L-20-46L-24 0Z', 'M-8 0L-7-46L0-74L7-46L8 0Z', 'M40 0L34-46L0-74L20-46L24 0Z'][i], a); return D.a(X, Y, s + t('M-34-46H34', w) + p('M0-74V-90L14-85L0-80', a, T), k); }
  function roue(X, Y, R2) { var i, s = '', q; for (i = 0; i < 10; i++) { q = i * Math.PI / 5; s += t('M0 0L' + n(R2 * Math.cos(q)) + ' ' + n(R2 * Math.sin(q)), 2, '#fff'); } s += c(0, 0, R2, 'none', ' stroke="#fff" stroke-width="5"') + t('M0 0L-26 92M0 0L26 92', 5, '#fff'); for (i = 0; i < 10; i++) { q = i * Math.PI / 5; s += c(R2 * Math.cos(q), R2 * Math.sin(q) + 3, 7, D.TONS[i], ' stroke="#fff" stroke-width="2"'); } return D.a(X, Y, s); }
  function nuage(X, Y, k) { return D.a(X, Y, e(0, 0, 30, 10, '#fff') + e(-12, -7, 14, 10, '#fff') + e(8, -9, 17, 12, '#fff'), k); }
  function fleurs(l) { return l.map(function (q, i) { var k = D.TONS[(i * 3) % 10], j, s = t('M0 0V12M0 9Q6 4 9 5', 2.4, '#3d8b43'); for (j = 0; j < 5; j++) s += c(4 * Math.cos(j * 1.2566), 4 * Math.sin(j * 1.2566), 3, i % 3 ? '#fff' : k); return D.a(q[0], q[1], s + c(0, 0, 2.6, i % 3 ? OR : '#fff')); }).join(''); }
  function fanions(Y, creux) { var i, s = t('M-240 ' + Y + 'Q-120 ' + (Y + creux) + ' 0 ' + Y + 'T240 ' + Y + 'T480 ' + Y + 'T720 ' + Y, 2.4), y; for (i = -5; i < 16; i++) { var X = i * 40 + 20, u = ((X % 240) + 240) % 240 / 240; y = Y + (Math.floor(X / 240) % 2 ? 1 : -1) * 2 * u * (1 - u) * creux; s += p('M' + (X - 11) + ' ' + n(y) + 'h22l-11 18Z', D.TONS[(i + 20) % 10], S2); } return s; }
  // derrière le stand : sur un écran haut, on voit la foire au-dessus et l'herbe au-dessous
  D.fond = function () {
    return r(-600, -500, 1560, 820, 0, 'url(#fCiel)') + c(48, -128, 24, '#fff3b0') + c(48, -128, 17, '#ffd968') + nuage(300, -150, 1.1) + nuage(150, -112, 0.8) + nuage(-70, -60, 1.2) + nuage(440, -50, 1.3) + '<g opacity=".85">' + roue(262, -26, 74) + '</g>' + tente(62, 264, 3.6, BLEU) + tente(360, 264, 3, '#7cc35a') + tente(-120, 264, 2.6, OR) + tente(500, 264, 2.8, '#a56be0') + fanions(-82, 26)
      + r(-600, 262, 1560, 900, 0, 'url(#fHerbe)') + p('M-600 262Q-300 254 0 262T960 262V274H-600Z', '#a9e08a') + e(180, 304, 210, 14, 'rgba(31,74,42,.22)') + p('M110 306H250L330 700H30Z', '#f0dcae') + fleurs([[40, 330], [322, 336], [14, 372], [344, 384], [66, 402], [298, 420], [-40, 330], [410, 330], [-90, 380], [460, 390]]);
  };
  D.stand = function (lire) {
    var i, s = ''; for (i = 0; i < 9; i++) s += p('M' + i * 40 + ' 0H' + (i + 1) * 40 + 'V20a20 14 0 0 1 -40 0Z', i % 2 ? '#fff' : ROUGE, S2);
    return D.fond() + r(8, 10, 8, 280, 3, 'url(#fBois2)', S2) + r(344, 10, 8, 280, 3, 'url(#fBois2)', S2) + r(14, 14, 332, 246, 6, 'url(#fPapier)', S2) + s + p('M-4 0H364V-8H-4Z', '#b52a2f', S2) + D.comptoir(lire);
  };
  D.comptoir = function (lire) { return r(2, 258, 356, 14, 5, 'url(#fBois)', S2) + r(8, 272, 344, 26, 3, 'url(#fBois2)', S2) + (lire ? r(52, 264, 256, 30, 12, '#fffaf0', S2) + x(180, 285, 17, lire) : ''); };

  /* ---------- les enfants : tous inventés, la hauteur du dessin suit la vraie taille ---------- */
  var PEAU = ['#f6cfa8', '#8d5836', '#ffdcc2', '#c98a5b', '#e8b48a', '#6b4027'], CHEV = ['#5b351c', '#20182b', '#e0a43a', '#2d1c18', '#b1502a', '#17131f'], HAUT = ['#ff7a59', '#4aa3ff', '#ffc445', '#7cc35a', '#a56be0', '#2fb5a5', '#e667a8', '#f0564a', '#6f7bf0', '#8fb43a', '#e98a2b'];
  D.enfant = function (X, Y, H, i, o) {
    o = o || {}; var q = Math.min(H * 0.19, o.large || 25), k = PEAU[i % 6], v = CHEV[(i * 5 + 1) % 6], h = HAUT[i % 11], w = q * 0.8, cou = -H + 2 * q - 2, taille = -H * 0.3, co = [p('M' + n(-q) + ' ' + n(-H + q) + 'Q' + n(-q) + ' ' + n(-H) + ' 0 ' + n(-H) + 'Q' + n(q) + ' ' + n(-H) + ' ' + n(q) + ' ' + n(-H + q) + 'Q' + n(q * 0.3) + ' ' + n(-H + q * 0.5) + ' ' + n(-q) + ' ' + n(-H + q) + 'Z', v), p('M' + n(-q * 1.05) + ' ' + n(-H + q * 1.7) + 'V' + n(-H + q) + 'Q' + n(-q) + ' ' + n(-H) + ' 0 ' + n(-H) + 'Q' + n(q) + ' ' + n(-H) + ' ' + n(q * 1.05) + ' ' + n(-H + q) + 'V' + n(-H + q * 1.7) + 'Q' + n(q * 0.9) + ' ' + n(-H + q * 0.6) + ' 0 ' + n(-H + q * 0.6) + 'Q' + n(-q * 0.9) + ' ' + n(-H + q * 0.6) + ' ' + n(-q * 1.05) + ' ' + n(-H + q * 1.7) + 'Z', v)][i % 2];
    return '<g transform="translate(' + n(X) + ' ' + n(Y) + ')"' + (o.cl ? ' class="' + o.cl + '"' : '') + '>' + e(0, 0, w + 4, 4, 'rgba(31,42,77,.2)') + (i % 3 === 1 ? c(-q * 1.02, -H + q * 1.3, q * 0.36, v, S2) + c(q * 1.02, -H + q * 1.3, q * 0.36, v, S2) : '') + t('M' + n(-w * 0.45) + ' ' + n(taille) + 'V-3M' + n(w * 0.45) + ' ' + n(taille) + 'V-3', w * 0.62, E) + t('M' + n(-w * 0.45) + ' ' + n(taille) + 'V-4M' + n(w * 0.45) + ' ' + n(taille) + 'V-4', w * 0.4, '#4a5a8c')
      + t('M' + n(-w * 0.8) + ' ' + n(cou + 7) + (o.leve ? 'L' + n(-w * 1.9) + ' ' + n(cou - 6) : 'L' + n(-w * 1.35) + ' ' + n(taille - 3)) + 'M' + n(w * 0.8) + ' ' + n(cou + 7) + (o.leve ? 'L' + n(w * 1.9) + ' ' + n(cou - 6) : 'L' + n(w * 1.35) + ' ' + n(taille - 3)), q * 0.36, k) + p('M' + n(-w * 0.8) + ' ' + n(cou) + 'H' + n(w * 0.8) + 'L' + n(w) + ' ' + n(taille + 4) + 'H' + n(-w) + 'Z', h, S2) + c(0, -H + q, q, k, S2) + co + c(-q * 0.36, -H + q * 1.12, q * 0.12, E) + c(q * 0.36, -H + q * 1.12, q * 0.12, E) + t('M' + n(-q * 0.28) + ' ' + n(-H + q * 1.46) + 'Q0 ' + n(-H + q * 1.68) + ' ' + n(q * 0.28) + ' ' + n(-H + q * 1.46), q * 0.1) + '</g>';
  };
  D.tete = function (X, Y, q, i) { return D.a(X, Y, c(0, 0, q, PEAU[i % 6], S2) + p('M' + -q + ' 0Q' + -q + ' ' + -q + ' 0 ' + -q + 'Q' + q + ' ' + -q + ' ' + q + ' 0Q' + n(q * 0.4) + ' ' + n(-q * 0.6) + ' ' + -q + ' 0Z', CHEV[(i * 5 + 1) % 6]) + c(-q * 0.35, q * 0.2, q * 0.14, E) + c(q * 0.35, q * 0.2, q * 0.14, E)); };

  /* ---------- les graphiques ---------- */
  D.ech = function (a, b, X0, X1) { return function (v) { return X0 + (v - a) / (b - a) * (X1 - X0); }; };
  D.axe = function (a, b, pas, X0, X1, Y, ecrit) { var s = 'M' + X0 + ' ' + Y + 'H' + X1, m = '', f = D.ech(a, b, X0, X1), v; for (v = a; v <= b + 1e-9; v += pas) { s += 'M' + n(f(v)) + ' ' + Y + 'v6'; if (!ecrit || ecrit(v) !== '') m += x(f(v), Y + 20, 14, ecrit ? ecrit(v) : n(v)); } return t(s, 2.4) + m; };
  // t : les hauteurs ; o : { x0, x1, y, h, max, noms, tons, prevu : la loi, en trait }
  D.barres = function (l, o) {
    var w = (o.x1 - o.x0) / l.length, m = o.max || Math.max.apply(null, l.concat([1])), s = '', d = ''; l.forEach(function (v, i) { var H = o.h * v / m, X = o.x0 + w * i; if (v) s += r(X + (w > 8 ? 2 : 0.4), o.y - H, w - (w > 8 ? 4 : 0.8), H, w > 14 ? 4 : 1, o.tons ? o.tons[i % o.tons.length] : BLEU, w > 8 ? S2 : ''); if (o.noms && o.noms[i] !== '') s += x(X + w / 2, o.y + 17, 15, o.noms[i]); if (o.chiffres && v) s += x(X + w / 2, o.y - H - 5, 13, v); });
    if (o.prevu) { o.prevu.forEach(function (v, i) { var Y = n(o.y - o.h * v / m); d += (i ? 'L' : 'M') + n(o.x0 + w * i) + ' ' + Y + 'H' + n(o.x0 + w * (i + 1)); }); s += t(d, 5, '#fffaf0') + t(d, 3, ROUGE); } return s + t('M' + o.x0 + ' ' + o.y + 'H' + o.x1, 2.6);
  };
  D.fleche = function (X, Y, f, m) { return p('M' + n(X) + ' ' + Y + 'l-8-12h16Z', f, S2) + (m ? x(X, Y - 17, 14, m) : ''); };

  /* ---------- les objets du hasard ---------- */
  var POINTS = [[], [[0, 0]], [[-1, -1], [1, 1]], [[-1, -1], [0, 0], [1, 1]], [[-1, -1], [1, -1], [-1, 1], [1, 1]], [[-1, -1], [1, -1], [0, 0], [-1, 1], [1, 1]], [[-1, -1], [1, -1], [-1, 0], [1, 0], [-1, 1], [1, 1]]];
  D.de = function (X, Y, k, f, a) { return '<g transform="translate(' + n(X) + ' ' + n(Y) + ') rotate(' + (a || 0) + ') scale(' + k + ')">' + r(-20, -17, 40, 40, 9, '#c9b896', S2) + r(-20, -20, 40, 40, 9, '#fffaf0', S2) + POINTS[f].map(function (q) { return c(q[0] * 10, q[1] * 10, 4.2, f === 1 ? ROUGE : E); }).join('') + '</g>'; };
  D.piece = function (X, Y, R2, pile, o) { return '<g transform="translate(' + n(X) + ' ' + n(Y) + ') scale(' + (o && o.plat !== undefined ? n(Math.max(0.12, o.plat)) : 1) + ' 1)">' + c(0, 2, R2, '#b87412', S2) + c(0, 0, R2, 'url(#fOr)', S2) + c(0, 0, R2 * 0.76, 'none', ' stroke="#b87412" stroke-width="' + n(R2 * 0.08) + '"') + (pile ? p('M0-5L1.6-1.6L5.2-1.2L2.600 1.4L3.200 5L0 3.200L-3.200 5L-2.600 1.4L-5.200-1.2L-1.600-1.6Z', '#8a5208', ' transform="scale(' + n(R2 / 10) + ')"') : D.a(0, 0, c(-3, -1.5, 1.2, '#8a5208') + c(3, -1.5, 1.2, '#8a5208') + t('M-3.500 2Q0 5 3.500 2', 1.4, '#8a5208'), n(R2 / 10))) + '</g>'; };      // pile : l'étoile ; face : le visage
  D.bille = function (X, Y, q, f) { return c(X, Y, q, f, ' stroke="' + E + '" stroke-width="' + (q < 5 ? 0.6 : 1.6) + '"'); };
  D.cube = function (X, Y, k, f, l) { l = l || k; return r(X - l / 2, Y - k, l, k, 4, f, S2) + r(X - l / 2 + 4, Y - k + 4, l - 8, 4, 2, '#fff', ' opacity=".5"'); };
  D.rideau = function (X, Y, l, h) { var i, s = r(X, Y, l, h, 4, '#c62f3a', S), k = Math.round(l / 18); for (i = 1; i < k; i++) s += t('M' + n(X + l * i / k) + ' ' + (Y + 6) + 'V' + (Y + h - 4), 3, '#8f1d2b', ' opacity=".6"'); return s + r(X - 6, Y - 8, l + 12, 12, 5, 'url(#fOr)', S2); };
  D.bocal = function (X, Y, contenu) { return D.a(X, Y, p('M-62-118H62V-106Q78-98 78-78V-14Q78 6 58 6H-58Q-78 6-78-14V-78Q-78-98-62-106Z', 'rgba(222,243,252,.85)', S) + contenu + t('M-64-84V-24', 6, '#fff', ' opacity=".8"') + r(-68, -128, 136, 14, 6, 'url(#fBois)', S)); };
  // la roue : part rouge, de 0 à 1 ; cachee : un drap est posé dessus
  D.cadran = function (X, Y, q, part, a, cachee) {
    var A = 2 * Math.PI * part, d = 'M0 0V' + -q + 'A' + q + ' ' + q + ' 0 ' + (part > 0.5 ? 1 : 0) + ' 1 ' + n(q * Math.sin(A)) + ' ' + n(-q * Math.cos(A)) + 'Z';
    return D.a(X, Y, t('M0 0L-24 ' + (q + 26) + 'M0 0L24 ' + (q + 26), 9, '#8d4c1c') + '<g transform="rotate(' + n(a || 0) + ')">' + c(0, 0, q, BLEU, S) + (cachee ? '' : p(d, ROUGE, S2)) + '</g>' + (cachee ? p('M' + -q + '-6Q' + n(-q * 0.8) + ' ' + -q + ' 0 ' + n(-q * 1.06) + 'Q' + n(q * 0.8) + ' ' + -q + ' ' + q + '-6Q' + n(q * 1.1) + ' ' + n(q * 0.8) + ' ' + n(q * 0.9) + ' ' + q + 'Q' + n(q * 0.6) + ' ' + n(q * 0.84) + ' ' + n(q * 0.3) + ' ' + q + 'Q0 ' + n(q * 0.84) + ' ' + n(-q * 0.3) + ' ' + q + 'Q' + n(-q * 0.6) + ' ' + n(q * 0.84) + ' ' + n(-q * 0.9) + ' ' + q + 'Q' + n(-q * 1.1) + ' ' + n(q * 0.8) + ' ' + -q + '-6Z', '#f4eadb', S) + t('M' + n(-q * 0.4) + ' ' + n(-q * 0.7) + 'Q' + n(-q * 0.6) + ' 0 ' + n(-q * 0.5) + ' ' + n(q * 0.6) + 'M' + n(q * 0.4) + ' ' + n(-q * 0.7) + 'Q' + n(q * 0.6) + ' 0 ' + n(q * 0.5) + ' ' + n(q * 0.6), 3, '#d3c4ab') + x(0, n(q * 0.3), n(q * 0.8), '?') : c(0, 0, 8, 'url(#fOr)', S2)) + p('M0 ' + (-q + 8) + 'l-9-20h18Z', OR, S2));
  };
  D.glace = function (X, Y, k) { return D.a(X, Y, p('M-9 0L0 24L9 0Z', '#e6a254', S2) + c(0, -6, 11, '#ffb3c7', S2) + c(-4, -10, 2.4, '#fff'), k); };
  D.soleil = function (X, Y, k) { var i, s = ''; for (i = 0; i < 8; i++) s += 'M' + n(15 * Math.cos(i * Math.PI / 4)) + ' ' + n(15 * Math.sin(i * Math.PI / 4)) + 'L' + n(21 * Math.cos(i * Math.PI / 4)) + ' ' + n(21 * Math.sin(i * Math.PI / 4)); return D.a(X, Y, t(s, 4, '#f0a81e') + c(0, 0, 11, OR, S2), k); };

  /* ---------- les images des cartes, 100 × 80 ---------- */
  var B = function (l, X0, w, Y, f) { return l.map(function (h, i) { return r(X0 + i * w, Y - h, w - 3, h, 2, f || D.TONS[i % 10], S2); }).join('') + t('M' + (X0 - 4) + ' ' + Y + 'H' + (X0 + l.length * w), 2.6); };
  var ICONES = {
    toise: function () { return r(16, 6, 12, 68, 3, 'url(#fBois)', S2) + t('M28 20H34M28 32H34M28 44H34M28 56H34', 2) + r(20, 12, 50, 7, 3, OR, S2) + D.enfant(54, 74, 55, 0); },
    colonnes: function () { return B([12, 26, 44, 30, 10], 14, 15, 70); },
    cubes: function () { return [[24, 4], [50, 2], [76, 3]].map(function (q, j) { var s = '', i; for (i = 0; i < q[1]; i++) s += D.cube(q[0], 74 - i * 17, 18, [ROUGE, BLEU, OR][j]); return s; }).join('') + t('M8 23H92', 2.6, VERT, ' stroke-dasharray="5 5"'); },
    file: function () { return [36, 44, 52, 58, 66].map(function (h, i) { return D.enfant(14 + i * 18, 74, h, i + 1); }).join(''); },
    geant: function () { return D.enfant(18, 76, 34, 0) + D.enfant(36, 76, 37, 1) + D.enfant(72, 78, 76, 4); },
    ecart: function () { return t('M8 32H92M8 66H92', 2.4) + [40, 46, 52, 58].map(function (X, i) { return D.tete(X, 24, 7, i); }).join('') + [14, 38, 62, 86].map(function (X, i) { return D.tete(X, 58, 7, i + 2); }).join(''); },
    poignee: function () { var s = '', i; for (i = 0; i < 22; i++) s += D.bille(-54 + (i * 37 % 108), -8 - Math.floor(i / 6) * 19, 9.5, i % 3 ? 'url(#fBleu)' : 'url(#fRouge)'); return '<g transform="translate(50 74) scale(.56)">' + D.bocal(0, 0, s) + '</g>'; },
    biais: function () { return r(62, 8, 5, 66, 1, '#8d4c1c', S2) + r(44, 8, 30, 20, 3, '#fff', S2) + t('M50 30H68', 4, ROUGE) + D.enfant(24, 76, 60, 3) + D.enfant(48, 76, 44, 7) + D.enfant(84, 76, 36, 2); },
    de: function () { return D.de(34, 46, 1.15, 5, -12) + D.de(73, 36, 0.9, 3, 14); },
    piece: function () { return D.piece(24, 52, 15, 1) + D.piece(52, 36, 15, 1) + D.piece(80, 24, 13, 1) + x(80, 66, 28, '?'); },
    galton: function () { var s = '', i, j; for (i = 0; i < 4; i++) for (j = 0; j <= i; j++) s += c(50 + (j - i / 2) * 17, 12 + i * 11, 2.6, E); return s + D.bille(50, 5, 4.5, 'url(#fJaune)') + B([6, 15, 24, 15, 6], 12, 16, 76); },
    cloche: function () { return p('M8 70Q32 70 40 34Q50-4 60 34Q68 70 92 70Z', OR, S2) + t('M6 70H94', 2.6) + D.de(22, 26, 0.55, 6, -10); },
    cachee: function () { return '<g transform="translate(50 36) scale(.52)">' + D.cadran(0, 0, 58, 0.4, 0, true) + '</g>'; },
    truquee: function () { return D.piece(40, 38, 25, 1) + c(66, 46, 16, 'rgba(190,232,250,.6)', S) + t('M78 58L90 72', 7); },
    glaces: function () { return D.glace(28, 38, 1.3) + D.soleil(72, 32, 1.1) + t('M42 66Q50 72 60 66', 3, E, ' stroke-dasharray="3 5"') + x(50, 60, 20, '?'); },
    droite: function () { return t('M12 6V72H94', 2.6) + [[24, 58], [36, 54], [44, 40], [56, 42], [68, 28], [82, 20]].map(function (q) { return D.bille(q[0], q[1], 5, 'url(#fBleu)'); }).join('') + t('M16 65L92 13', 4, ROUGE); },
    parcoeur: function () { return t('M12 6V72H94', 2.6) + t('M18 60C26 10 30 80 42 44S56 6 64 38S80 70 90 14', 3.4, ROUGE) + [[18, 60], [36, 56], [50, 24], [68, 48], [90, 16]].map(function (q) { return D.bille(q[0], q[1], 5, 'url(#fJaune)'); }).join(''); }
  };
  D.icone = function (id) { return D.svg('0 0 100 80', ICONES[id](), 'icone'); };
  D.enseigne = function () { return D.svg('0 0 360 96', r(0, 0, 360, 96, 0, 'url(#fCiel)') + c(332, 20, 11, '#ffd968') + nuage(118, 22, 0.7) + nuage(250, 16, 0.6) + '<g opacity=".95">' + roue(180, 46, 38) + '</g>' + tente(44, 92, 0.86, ROUGE) + tente(102, 92, 0.62, OR) + tente(316, 92, 0.86, BLEU) + tente(258, 92, 0.62, '#7cc35a') + r(0, 88, 360, 10, 0, 'url(#fHerbe)'), 'enseigne'); };
  R.Dessins = D; if (typeof module !== 'undefined') module.exports = D;
})(typeof window !== 'undefined' ? window : globalThis);
