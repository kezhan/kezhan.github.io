/* Les dessins de « L'eau sans danger » : Ploc la loutre, la carte des eaux, les gens, la main, les objets. Tout est à nous, en SVG. Chaque scène tient dans 360 × 300 ; le décor continue autour. Rien à télécharger. */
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
  D.ecrit = function (X, Y, s, m, max, o) {      // une autre langue : la phrase se traduit entière, avant d'être coupée en lignes (le guetteur ne connaît pas les morceaux)
    var L = typeof window !== 'undefined' && window.Langues; if (L && L.active) { m = L.t(m); o = (o || ' fill="' + E + '"') + ' translate="no"'; } var l = D.couper(m, max); return l.map(function (q, i) { return x(X, Y + s * 0.36 + (i - (l.length - 1) / 2) * s * 1.08, s, q, o); }).join(''); };
  var S1 = D.S1 = S(1.3);
  D.defs = function () {
    function lin(id, l, h) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (h ? 1 : 0) + '" y2="' + (h ? 0 : 1) + '">' + l.map(function (k, i) { return '<stop offset="' + i / (l.length - 1) + '" stop-color="' + k + '"/>'; }).join('') + '</linearGradient>'; }
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('bCiel', ['#79c9f0', '#cfeefb', '#fff2d2']) + lin('bMer', ['#1f6fae', '#2f97c9', '#55c3da', '#9fe3e0']) + lin('bMerV', ['#5cc4e2', '#2c92c8', '#1d6aa5']) + lin('bBassin', ['#8fe3ee', '#45b8dc', '#2590c4']) + lin('bSable', ['#f3d79a', '#fbe9bb', '#f7dca2']) + lin('bPre', ['#c3e48f', '#8dcb6b', '#69b45a']) + lin('bLac', ['#7fd0e0', '#3f9fc6', '#2f7fae'])
      + lin('bMur', ['#fffaf0', '#f6e3c1']) + lin('bCarreau', ['#e6f6f8', '#c9e8ee']) + lin('bBois', ['#d9a26a', '#a86f3d']) + lin('bPapier', ['#fffdf6', '#fbedcb']) + lin('bBouee', ['#ff6a4d', '#d93a2b']) + lin('bGilet', ['#ffa53a', '#ef6a1f']) + lin('bPoil', ['#a8764c', '#7d5233']) + lin('bRoc', ['#c3c0d2', '#8f8ca6'])
      + '<radialGradient id="bHalo"><stop offset="0" stop-color="#fff3b8" stop-opacity=".95"/><stop offset="1" stop-color="#fff3b8" stop-opacity="0"/></radialGradient><radialGradient id="bAir"><stop offset="0" stop-color="#fff" stop-opacity=".9"/><stop offset="1" stop-color="#ffe08a" stop-opacity=".75"/></radialGradient></defs></svg>';
  };

  /* ---------- Ploc, la loutre à la bouée ---------- */
  D.bouee = function (X, Y, R, k) { var s = c(0, 0, R, 'none', ' stroke="' + E + '" stroke-width="' + (R * 0.62) + '"') + c(0, 0, R, 'none', ' stroke="#e9452f" stroke-width="' + (R * 0.44) + '"'), i, A, q = R * 0.22; for (i = 0; i < 4; i++) { A = i * Math.PI / 2 + Math.PI / 4; s += t('M' + n(Math.cos(A - 0.24) * R) + ' ' + n(Math.sin(A - 0.24) * R) + 'A' + R + ' ' + R + ' 0 0 1 ' + n(Math.cos(A + 0.24) * R) + ' ' + n(Math.sin(A + 0.24) * R), n(q * 2), '#fff', ' style="stroke-linecap:butt"'); } return a(X, Y, s, k); };
  D.loutre = function (h) {
    var b = h === 'bravo', q = h === 'cherche', P = 'url(#bPoil)', B = '#ecd0a6';
    function oeil(X) { return b ? t('M' + (X - 4.5) + '-45q4.500-6 9 0', 3) : e(X, -46, 3.400, 4.200, E) + c(X + 1.200, -47.500 + (q ? -0.500 : 0), 1.200, '#fff'); }
    function bras(g) { return b ? D.membre('M' + g * 24 + '-4Q' + g * 42 + '-22 ' + g * 45 + '-44', '#94633f', 13) : q && g > 0 ? D.membre('M24 0Q42-2 30-22', '#94633f', 12) : D.membre('M' + g * 24 + '-2Q' + g * 39 + ' 8 ' + g * 34 + ' 20', '#94633f', 12); }
    return D.svg('-72 -84 144 156', e(0, 68, 38, 4, 'rgba(10,40,60,.22)') + p('M14 46Q54 60 58 26Q61 14 53 16Q46 40 18 32Z', P, S2) + p('M-15 54H-3V68H-21Q-22 58-15 54ZM15 54H3V68H21Q22 58 15 54Z', '#7d5233', S2) + p('M-27 26C-30-4-20-22 0-22S30-4 27 26C27 48 18 60 0 60S-27 48-27 26Z', P, S3) + e(0, 22, 17, 30, B)
      + p('M-39 24C-39 12-20 8 0 8S39 12 39 24S20 42 0 42S-39 36-39 24Z', 'url(#bBouee)', S3) + p('M-31 13.500L-23 11L-20 38.500L-29 36ZM31 13.500L23 11L20 38.500L29 36ZM-6 8H6V42H-6Z', '#fff') + p('M-39 24C-39 12-20 8 0 8S39 12 39 24S20 42 0 42S-39 36-39 24Z', 'none', S3) + t('M-26 15Q-12 11.500-9 11.500', 3, '#fff', ' opacity=".6"') + bras(-1) + bras(1)
      + c(-25, -60, 7, P, S2) + c(25, -60, 7, P, S2) + p('M-31-44C-31-64-18-74 0-74S31-64 31-44C31-28 18-18 0-18S-31-28-31-44Z', P, S3) + e(0, -31, 17, 11.500, B) + oeil(-13.500) + oeil(13.500) + e(0, -38, 6, 4.200, E) + c(-1.800, -39.400, 1.300, '#fff')
      + (b ? p('M-7-30Q0-32 7-30Q6-21 0-21T-7-30Z', '#9c3630', S2) : t('M0-34V-30M-7-29Q-3.500-25 0-30Q3.500-25 7-29', 2.200)) + t('M-19-32L-34-35M-19-28L-33-26M19-32L34-35M19-28L33-26', 1.400, '#5a3a24') + e(-22, -36, 4, 2.600, '#f29a83', ' opacity=".6"') + e(22, -36, 4, 2.600, '#f29a83', ' opacity=".6"'), 'loutre');
  };

  /* ---------- les gens ---------- */
  D.membre = function (d, f, w) { return t(d, w + 3.4) + t(d, w, f); };
  D.PEAUX = ['#f3c6a0', '#c98d62', '#8a5a3c', '#e3ad80'];
  // debout, de face, les pieds en (X, Y), 100 de haut. o : peau, tif, coupe (court, long, boucles, chignon), haut, bas, g et d (bras : bas, haut, signe, tend, tel, hanche), yeux (bas, ferme, cote), nu (jambes et pieds nus)
  D.gens = function (X, Y, k, o) {
    var P = o.peau || D.PEAUX[0], T = o.tif || '#4b3326', H = o.haut || '#3f8fd0', B = o.bas || '#2f4a7a', s = o.ombre === 0 ? '' : e(0, 0, 20, 4, 'rgba(20,40,60,.2)');
    function bras(z, g) { var m = { bas: 'M13-66Q21-54 20-38', haut: 'M13-66Q24-78 24-100', signe: 'M13-66Q30-72 36-94', tend: 'M13-66Q26-64 42-68', tel: 'M13-66Q26-52 9-52', hanche: 'M13-66Q30-54 14-42' }[z || 'bas']; return '<g' + (g < 0 ? ' transform="scale(-1 1)"' : '') + '>' + D.membre(m, P, 6.500) + D.membre(z === 'haut' || z === 'signe' ? 'M13-66L20-74' : z === 'tend' ? 'M13-66L22-65' : 'M13-66L18-58', H, 9) + '</g>'; }
    s += D.membre('M-6-36V-5', P, 8) + D.membre('M6-36V-5', P, 8) + (o.nu ? e(-7, -2, 5.500, 3.200, P, S1) + e(7, -2, 5.500, 3.200, P, S1) : p('M-14 0Q-14-6-6-6H-1V0ZM14 0Q14-6 6-6H1V0Z', '#e9573e', S1));
    s += p('M-13-42H13L14-22H2L0-32L-2-22H-14Z', B, S2) + bras(o.g, -1) + (o.d === 'tel' ? '' : bras(o.d, 1)) + r(-4, -78, 8, 10, 2, P, S1) + p('M-15-66Q-13-72-5-72Q0-68 5-72Q13-72 15-66L13-39H-13Z', H, S2) + (o.raye ? t('M-13-58H13M-13-48H13', 3, '#fff') : '');
    if (o.coupe === 'long') s += p('M-13-88Q-16-62-11-62L11-62Q16-62 13-88Z', T, S2);
    s += e(0, -87, 11, 13, P, S2) + c(-11, -86, 2.400, P, S1) + c(11, -86, 2.400, P, S1);
    s += o.coupe === 'boucles' ? [[-9, -94], [-4, -100], [4, -100], [9, -94], [0, -103]].map(function (q) { return c(q[0], q[1], 5.500, T); }).join('') : p('M-12-88Q-13-103 0-103T12-88Q9-95 2-96Q-7-96-9-93Z', T, S1); if (o.coupe === 'chignon') s += c(0, -106, 5.500, T, S1); if (o.chapeau) s += p('M-19-93Q0-86 19-93Q12-97 11-99Q9-110 0-110T-11-99Q-12-97-19-93Z', o.chapeau, S2);
    var y = o.yeux; s += y === 'ferme' ? t('M-6.500-86q2 2 4 0M2.500-86q2 2 4 0', 1.500) : y === 'bas' ? t('M-6-87.500H-2.500M2.500-87.500H6', 1.500) + c(-4, -85.500, 1.100, E) + c(4, -85.500, 1.100, E) : c(-4 + (y || 0), -87, 1.500, E) + c(4 + (y || 0), -87, 1.500, E);
    s += t(o.rond ? 'M-1.500-80a1.500 1.800 0 1 0 3 0a1.500 1.800 0 1 0-3 0' : 'M-3.500-80.500Q0-77.500 3.500-80.500', 1.500) + e(-7, -82, 2, 1.300, '#ee7f6a', ' opacity=".45"') + e(7, -82, 2, 1.300, '#ee7f6a', ' opacity=".45"');
    if (o.d === 'tel') s += a(3, -57, r(-5, -8, 10, 16, 2, '#2b2a4c', S1) + r(-3.500, -6, 7, 11, 1, '#8fe3ff')) + bras('tel', 1);
    if (o.gilet) s += p('M-16-68Q-9-73-6-72L-3-60V-37H-16ZM16-68Q9-73 6-72L3-60V-37H16Z', 'url(#bGilet)', S2) + t('M-15-50H-4M15-50H4', 2.600, '#fff2b0');
    return a(X, Y, s, k);
  };
  // couché sur le dos, vu d'en haut, la tête en haut. b et j : bras et jambes, de 0 (serrés) à 1 (écartés)
  D.etoile = function (X, Y, k, o, rot) {
    var P = o.peau || D.PEAUX[0], H = o.haut || '#e9573e', A = (18 + 74 * (o.b || 0)) * Math.PI / 180, J = (4 + 26 * (o.j || 0)) * Math.PI / 180, s = '';
    function bout(x0, y0, L, an, g) { return n(g * (x0 + Math.sin(an) * L)) + ' ' + n(y0 + Math.cos(an) * L); }
    s += [-1, 1].map(function (g) { return D.membre('M' + g * 6 + ' 18L' + bout(6, 18, 40, J, g), P, 8.500) + D.membre('M' + g * 12 + '-15L' + bout(12, -15, 34, A, g), P, 7); }).join('');
    s += p('M-14-18Q0-23 14-18L12 8Q14 20 11 24H2L0 19L-2 24H-11Q-14 20-12 8Z', H, S2) + r(-3.500, -26, 7, 8, 2, P) + (o.coupe === 'long' ? p('M-12-36Q-20-52-8-54H8Q20-52 12-36Z', o.tif || '#4b3326', S1) : '') + e(0, -36, 10.500, 12, P, S2) + p('M-11-38Q-11-50 0-50T11-38Q5-44 0-44T-11-38Z', o.tif || '#4b3326', S1) + (o.yeux === 'cote' ? c(-1, -35, 1.400, E) + c(6, -35, 1.400, E) : c(-4, -36, 1.500, E) + c(4, -36, 1.500, E)) + t('M-3.500-30.500Q0-27.500 3.500-30.500', 1.500);
    return a(X, Y, s, k, rot);
  };
  // un nageur au loin : la tête, les épaules, un bras. o.signe : il fait signe
  D.tete = function (X, Y, k, o) { return a(X, Y, (o.signe ? D.membre('M11 0Q22-12 20-30', o.peau, 6) : '') + (o.signe > 1 ? D.membre('M-11 0Q-22-12-20-30', o.peau, 6) : '') + p('M-15 4Q-13-6 0-6T15 4Z', o.haut || '#e9573e', S1) + e(0, -15, 9.500, 11, o.peau, S2) + p('M-10-17Q-10-28 0-28T10-17Q5-22 0-22T-10-17Z', o.tif || '#4b3326', S1) + c(-3.500, -15, 1.400, E) + c(3.500, -15, 1.400, E) + t(o.signe ? 'M-1.500-9a1.500 1.600 0 1 0 3 0a1.500 1.600 0 1 0-3 0' : 'M-3-10Q0-7.500 3-10', 1.400) + t('M-24 5q6-5 12 0t12 0t12 0t12 0', 2.400, '#fff'), k); };

  /* ---------- le ciel, l'eau, les arbres ---------- */
  D.nuage = function (X, Y, k, o) { return a(X, Y, p('M-34 8C-48 8-46-10-31-8C-28-24-6-26 0-14C10-24 31-16 27-4C43-6 43 8 31 8Z', '#fff', ' opacity="' + (o || 0.85) + '"'), k); };
  D.vol = function (X, Y, k) { return a(X, Y, t('M-20-8Q-10-14 0 0Q10-14 20-8', 4, '#fff') + t('M-20-8L-15-11M20-8L15-11', 4, '#6b7690') + e(0, 1, 6, 3, '#fff'), k); };
  D.soleil = function (X, Y) { return c(X, Y, 44, 'url(#bHalo)') + c(X, Y, 18, '#ffdf6e'); };
  D.arbre = function (X, Y, k, f) { return a(X, Y, e(3, 0, 15, 3.500, 'rgba(30,50,40,.2)') + p('M-3 0L-2-18H2L3 0Z', '#8a5a30') + c(0, -31, 16, f || '#5fa94f') + c(-10, -24, 10, f || '#5fa94f') + c(10, -24, 10, f || '#5fa94f') + c(-5, -36, 8, '#fff', ' opacity=".2"'), k); };
  D.sapin = function (X, Y, k) { return a(X, Y, e(2, 0, 11, 3, 'rgba(30,50,40,.2)') + r(-2, -7, 4, 7, 0, '#7a5030') + p('M-13-5L0-24L13-5ZM-10-16L0-34L10-16ZM-7-27L0-43L7-27Z', '#3d8159') + p('M0-43L7-27H1ZM0-34L10-16H2ZM0-24L13-5H2Z', '#2f6b4a'), k); };
  D.pin = function (X, Y, k) { return a(X, Y, e(3, 3, 17, 13, 'rgba(30,50,40,.25)') + c(0, 0, 16, '#4b9460') + c(-4, -4, 9, '#69b077') + c(7, 5, 5, '#3c7f51'), k); };
  D.rides = function (l, f, w) { return l.map(function (q) { return t('M' + q[0] + ' ' + q[1] + 'q' + 6 * (q[2] || 1) + '-5 ' + 12 * (q[2] || 1) + ' 0t' + 12 * (q[2] || 1) + ' 0', w || 2, f || '#fff', ' opacity=".6"'); }).join(''); };
  D.mont = function (X, Y, l, h) { return p('M' + (X - l) + ' ' + Y + 'L' + X + ' ' + (Y - h) + 'L' + (X + l) + ' ' + Y + 'Z', 'url(#bRoc)', S1) + p('M' + X + ' ' + (Y - h) + 'L' + n(X + l * 0.3) + ' ' + n(Y - h * 0.7) + 'L' + n(X + l * 0.08) + ' ' + n(Y - h * 0.62) + 'L' + n(X - l * 0.1) + ' ' + n(Y - h * 0.7) + 'L' + n(X - l * 0.3) + ' ' + n(Y - h * 0.7) + 'Z', '#fff'); };
  D.parasol = function (X, Y, k, f) { var i, s = e(4, 5, 24, 22, 'rgba(90,60,20,.25)') + c(0, 0, 23, '#fff', S2); for (i = 0; i < 4; i++) { var A = i * Math.PI / 2, B = A + Math.PI / 4; s += p('M0 0L' + n(Math.cos(A) * 22) + ' ' + n(Math.sin(A) * 22) + 'A22 22 0 0 1 ' + n(Math.cos(B) * 22) + ' ' + n(Math.sin(B) * 22) + 'Z', f || '#e9573e'); } return a(X, Y, s + c(0, 0, 3, '#fff', S1), k); };
  // les drapeaux depuis 2022 : v, j, r, m (violet), z (rouge et jaune), d (damier noir et blanc). Le mât a son pied en (X, Y)
  D.FLAGS = { v: '#2fae5a', j: '#ffd02e', r: '#e2362b', m: '#8a4bbd' };
  D.drapeau = function (X, Y, k, f, h) {
    var y = -(h || 62), o = 'M0 ' + y + 'q13-6 24 0t22-1v26q-11 5-22 0t-24 0Z', s = e(3, 1, 8, 2.500, 'rgba(30,40,60,.25)') + t('M0 0V' + (y - 3), 4.500) + t('M0 0V' + (y - 3), 2.200, '#f2ead8'), i, j;
    if (f === 'z') s += p(o, '#ffd02e', S2) + p('M0 ' + y + 'q13-6 24 0t22-1v13q-11 5-22 0t-24 0Z', '#e2362b') + p(o, 'none', S2);
    else if (f === 'd') { s += p('M0 ' + y + 'H46V' + (y + 26) + 'H0Z', '#fff', S2); for (i = 0; i < 4; i++) for (j = 0; j < 2; j++) if ((i + j) % 2 === 0) s += r(i * 11.500, y + j * 13, 11.500, 13, 0, '#23233f'); } else s += p(o, D.FLAGS[f], S2);
    return a(X, Y, s + c(0, y - 4, 3, '#ffcf5a', S1), k);
  };
  D.poste = function (X, Y, k) { return a(X, Y, e(0, 2, 34, 5, 'rgba(60,40,20,.25)') + t('M-20 0L-15-40M20 0L15-40M-18-14H18', 5) + t('M-20 0L-15-40M20 0L15-40M-18-14H18', 2.600, '#e8c08a') + r(-23, -70, 46, 34, 4, '#fff', S2) + r(-23, -50, 46, 7, 0, '#e2362b') + r(-23, -43, 46, 6, 0, '#ffd02e') + p('M-29-69L0-86L29-69Z', '#e2362b', S2) + r(-13, -64, 26, 12, 2, '#9fdcf0', S1), k); };
  D.voilier = function (X, Y, k) { return a(X, Y, p('M-26-6H27L18 9H-18Z', '#e9573e', S2) + t('M-22-1H22', 2.200, '#fff') + t('M0-6V-52', 3) + p('M3-50Q24-32 22-11H3Z', '#fff', S2) + p('M-3-46Q-18-28-17-11H-3Z', '#ffd98a', S2) + t('M-32 10q6-4 12 0t12 0t12 0t12 0t12 0', 2.200, '#fff'), k); };
  D.fiche = function (l, h, f) { return r(-l / 2 + 2, -h / 2 + 4, l, h, 10, 'rgba(10,40,60,.25)') + r(-l / 2, -h / 2, l, h, 10, f || 'url(#bPapier)', S2); };
  D.panneau = function (X, Y, l, m, f, k) { return a(X, Y, r(-l / 2, -14, l, 28, 9, f || 'url(#bPapier)', S2) + x(0, 5.500, k || 15, m)); };
  D.coche = function (X, Y, ok, q) { q = q || 11; return c(X, Y, q, ok ? '#2c9a55' : '#d5452f', S2) + (ok ? t('M' + n(X - q * 0.45) + ' ' + n(Y + q * 0.05) + 'l' + n(q * 0.33) + ' ' + n(q * 0.34) + 'l' + n(q * 0.6) + '-' + n(q * 0.7), q * 0.26, '#fff') : t('M' + n(X - q * 0.4) + ' ' + n(Y - q * 0.4) + 'l' + n(q * 0.8) + ' ' + n(q * 0.8) + 'm0-' + n(q * 0.8) + 'l-' + n(q * 0.8) + ' ' + n(q * 0.8), q * 0.26, '#fff')); };
  D.canard = function (X, Y) { return a(X, Y, p('M-12 2Q-10-6 0-5L3-8Q2-17 10-17T17-9L22-7L16-4Q16 8 4 8T-12 2Z', '#ffd02e', S2) + c(11, -11, 1.500, E) + p('M16-10L23-7L16-5Z', '#f0693a', S1)); };
  D.mer = function () { return r(-700, -560, 1760, 1500, 0, '#1f6fae') + r(-700, -40, 1760, 260, 0, 'url(#bMer)'); };

  /* ---------- la main de l'eau : cinq doigts, cinq réflexes ---------- */
  D.DOIGTS = [{ id: 'oeil', nom: 'Un adulte me regarde', court: 'Regarder', ton: '#ffb629', x: 60, y: 142 }, { id: 'demande', nom: 'Je demande avant', court: 'Demander', ton: '#f47c5d', x: 106, y: 56 }, { id: 'endroit', nom: 'Je choisis l’endroit', court: 'Choisir', ton: '#3dae68', x: 178, y: 36 }, { id: 'petit', nom: 'J’entre petit à petit', court: 'Entrer', ton: '#35a6d6', x: 250, y: 52 }, { id: 'appel', nom: 'Un souci : j’appelle', court: 'Appeler', ton: '#9a6bd0', x: 306, y: 112 }];
  // on : pour chaque doigt, 1 s'il est rempli ; ici : le doigt qui attend
  D.main = function (on, ici) {
    var P = '#f0c49c', base = [[124, 186], [142, 150], [178, 146], [212, 150], [234, 172]], s = '', l = D.DOIGTS;
    function doigts(w, f) { return l.map(function (q, i) { return t('M' + base[i][0] + ' ' + base[i][1] + 'L' + q.x + ' ' + q.y, w, f); }).join(''); }
    var paume = 'M118 158Q124 134 180 132T246 152Q254 196 236 226Q210 238 178 238T126 226Q106 196 118 158Z';
    s += doigts(47, E) + p(paume, P, ' stroke="' + E + '" stroke-width="6"') + doigts(41, P) + p(paume, P) + t('M136 184Q176 166 226 180M142 208Q178 192 206 214', 2.600, '#d9a07a');
    return s + l.map(function (q, i) { return c(q.x, q.y, 27, on[i] ? q.ton : '#fff', S2 + (on[i] ? '' : ' fill-opacity=".75"')) + (i === ici ? c(q.x, q.y, 31, 'none', ' stroke="#ff7a1f" stroke-width="5" stroke-dasharray="9 6" class="clin"') : '') + (on[i] ? a(q.x, q.y, D.R[q.id](), 0.86) : x(q.x, q.y + 8, 22, String(i + 1), ' fill="#9aa3b5"')); }).join('');
  };
  // les cinq dessins des réflexes, dans un cercle de 24
  D.R = {
    oeil: function () { return p('M-21 0Q0-19 21 0Q0 19-21 0Z', '#fff', S2) + c(0, 0, 8, '#3f8fd0', S1) + c(0, 0, 3.800, E) + c(2.500, -2.800, 2, '#fff'); },
    demande: function () { return p('M-20-16H20Q23-16 23-13V7Q23 10 20 10H2L-9 20V10H-20Q-23 10-23 7V-13Q-23-16-20-16Z', '#fff', S2) + x(0, 4.500, 21, '?'); },
    endroit: function () { return a(-15, 21, D.drapeau(0, 0, 0.660, 'z', 58)); },
    petit: function () { return p('M-22-12H-8V-1H6V10H22V20H-22Z', '#fff4d8', S2) + p('M-1 10H23V20H-1Z', '#8fe0f4', S1) + e(2, -11, 4.500, 3, '#f0c49c', S1) + t('M9-15l5 5m0 0v-5m0 5h-5', 2.400); },
    appel: function () { return p('M-13-19L-4-20L0-8L-6-4Q-2 5 7 9L11 3L22 8L20 17Q14 22 4 17Q-14 8-19-10Q-19-16-13-19Z', '#fff', S2) + t('M6-18Q17-15 19-3M6-10Q11-8 12-3', 2.600, '#fff') + t('M6-18Q17-15 19-3M6-10Q11-8 12-3', 1.400); }
  };

  /* ---------- au-dessus (vers y = -80) et au-dessous (vers y = 370) de la scène ---------- */
  D.poisson = function (X, Y, k, f) { return a(X, Y, p('M-18 0Q-4-15 16 0Q-4 15-18 0ZM-15 0L-28-9V9Z', f, S1) + c(8, -2, 1.800, E) + t('M-2-7Q2 0-2 7', 1.600, '#fff'), k); };
  D.etoileDeMer = function (X, Y, k, f) { var d = '', i, A, q; for (i = 0; i < 10; i++) { A = -Math.PI / 2 + i * Math.PI / 5; q = i % 2 ? 6 : 15; d += (i ? 'L' : 'M') + n(Math.cos(A) * q) + ' ' + n(Math.sin(A) * q); } return a(X, Y, p(d + 'Z', f, S2) + c(0, 0, 1.500, '#fff') + c(0, -7, 1.300, '#fff') + c(6, -2, 1.300, '#fff') + c(-6, -2, 1.300, '#fff'), k); };
  var tong = function (X, Y, rot, f) { return a(X, Y, el(0, 0, 9, 18, f) + t('M-7 0Q0-14 7 0', 3, '#fff'), 1, rot); }, el = function (X, Y, A, B, f) { return e(X, Y, A, B, f, S2); }, fleur = function (X, Y, f) { return a(X, Y, [0, 1, 2, 3, 4].map(function (i) { return c(Math.cos(i * 1.257) * 5, Math.sin(i * 1.257) * 5, 3.600, f); }).join('') + c(0, 0, 3, '#ffcf5a')); };
  var MARGE = {
    large: function (y) { return D.rides([[40, y - 40, 1.400], [230, y + 6, 1.400], [120, y + 34, 1.400], [300, y - 50, 1.400]], '#bfe6f6', 3) + D.voilier(88, y + 4, 0.800) + D.voilier(286, y - 18, 0.560); },
    fond: function (y) { return D.poisson(80, y - 22, 1, '#ffb03a') + D.poisson(262, y + 4, 1.200, '#ff7f66') + D.poisson(150, y + 34, 0.800, '#ffe27a') + D.rides([[180, y - 34, 1.300], [30, y + 20, 1.300], [310, y + 40, 1.300]], '#bfe6f6', 3); },
    ciel: function (y) { return D.nuage(90, y - 10, 1.100) + D.nuage(290, y + 14, 0.900) + D.vol(190, y - 28, 0.900) + D.vol(232, y - 8, 0.640); },
    sable: function (y) { return D.etoileDeMer(60, y - 12, 1.300, '#ff8f5a') + D.etoileDeMer(318, y + 36, 0.900, '#f2699a') + a(200, y + 10, p('M-40 20V-6H-30V-14H-22V-6H-10V-26H-2V-34H6V-26H14V-6H24V-14H32V-6H40V20Z', '#eec67c', S2) + t('M2-34V-50', 2.400) + p('M2-50L18-45L2-40Z', '#e9573e', S1) + p('M-6 20V8Q2-2 10 8V20Z', '#c99a52', S1), 1) + a(290, y - 22, p('M-14-12H14L10 14H-10Z', '#3f8fd0', S2) + t('M-14-12Q0-32 14-12', 2.600)) + [[110, 30], [130, -26], [150, 44], [250, 48], [30, 40]].map(function (q) { return c(q[0], y + q[1], 2.200, '#d9b56e'); }).join(''); },
    dalles: function (y) { return tong(66, y + 4, 18, '#ff7f66') + tong(90, y - 2, 28, '#ff7f66') + a(196, y + 2, r(-46, -24, 92, 48, 5, '#fff', S2) + [-34, -14, 6, 26].map(function (q) { return r(q, -24, 10, 48, 0, '#3f8fd0'); }).join('') + r(-46, -24, 92, 48, 5, 'none', S2), 1, -8) + D.bouee(304, y + 2, 20); },
    pre: function (y) { return D.pin(54, y - 14, 1.400) + D.pin(312, y + 12, 1.500) + D.pin(276, y - 30, 1) + D.pin(96, y + 30, 1) + fleur(170, y - 16, '#fff') + fleur(206, y + 10, '#ffb3c7') + fleur(148, y + 22, '#fff') + fleur(236, y + 36, '#fff') + fleur(190, y - 44, '#ffb3c7'); },
    etagere: function (y) { return r(52, y + 24, 256, 10, 3, 'url(#bBois)', S2) + t('M84 ' + (y + 34) + 'v12M276 ' + (y + 34) + 'v12', 5) + r(78, y - 14, 24, 38, 6, '#7fcf9a', S2) + r(84, y - 24, 12, 11, 2, '#fff', S2) + r(114, y - 2, 28, 26, 5, '#ffb3c7', S2) + a(196, y + 12, D.canard(0, 0), 1.500) + r(236, y + 8, 50, 16, 4, '#fff', S2) + r(240, y - 6, 44, 14, 4, '#8fd0f0', S2); },
    tapis: function (y) { return a(170, y + 4, e(0, 0, 118, 36, '#5fb7d8', S2) + e(0, 0, 96, 27, '#8fd6ec') + e(0, 0, 66, 17, '#c9eef8')) + a(170, y, D.canard(0, 0), 1.700); },
    table: function (y) { return a(84, y, t('M-34 12L8-6', 6, '#8f8ca6') + e(20, -11, 15, 9, '#c3c0d2', S2), 1) + a(190, y + 6, p('M-13-14H13L10 14H-10Z', '#c99360', S2) + t('M-6-8L-5 8M4-10L4 4', 2, '#94602f')) + a(286, y, r(-32, -22, 64, 44, 5, '#fff', S2) + [-20, 0, 20].map(function (q) { return r(q - 4, -22, 8, 44, 0, '#e9573e'); }).join('') + r(-32, -22, 64, 44, 5, 'none', S2), 1, 8); }
  };
  D.marge = function (l) { return l ? '<g aria-hidden="true">' + MARGE[l[0]](-84) + MARGE[l[1]](372) + '</g>' : ''; };

  /* ---------- la carte des eaux ---------- */
  D.pays = function () {
    var s = r(-700, -560, 1760, 1500, 0, '#9ad075') + r(-700, 0, 1760, 300, 0, 'url(#bPre)') + p('M-700 0H1060V46Q700 60 360 46Q300 60 240 40T110 38T0 48Q-300 60-700 44Z', '#cdeba0') + [[-30, 90, 0.900], [-70, 140, 0.900], [-24, 170, 0.700], [396, 130, 0.900], [430, 80, 0.900], [388, 176, 0.700]].map(function (q) { return D.arbre(q[0], q[1], q[2]); }).join('');
    s += D.mont(222, 62, 34, 46) + D.mont(262, 58, 44, 58) + D.mont(318, 62, 44, 54);
    s += p('M-700 196H0Q60 176 128 190T214 200T290 188T360 196H1060V900H-700Z', '#f7dda0') + p('M-700 236H0Q70 214 138 226T236 224T360 214H1060V900H-700Z', '#9fe3e0') + p('M-700 246H0Q72 226 140 238T238 236T360 226H1060V900H-700Z', '#4bb6d8') + p('M-700 268H0Q90 250 170 264T360 252H1060V900H-700Z', '#2c8cc2');
    s += t('M268 122C240 132 232 146 218 160S204 196 208 232', 13, '#5fbfe0') + t('M268 122C240 132 232 146 218 160S204 196 208 232', 3, '#c8f0f8', ' stroke-dasharray="10 12"') + p('M242 104C240 84 268 76 300 78S352 88 348 108S318 130 290 128S244 124 242 104Z', 'url(#bLac)', ' stroke="#f1dfae" stroke-width="5"') + D.rides([[262, 98], [300, 92], [286, 114]]);
    s += [[18, 64, 0.700], [146, 66, 0.700], [12, 176, 0.720], [128, 168, 0.640], [184, 178, 0.600]].map(function (q) { return D.arbre(q[0], q[1], q[2]); }).join('') + [[232, 84, 0.700], [350, 84, 0.700], [338, 150, 0.720], [306, 164, 0.640], [250, 158, 0.600]].map(function (q) { return D.sapin(q[0], q[1], q[2]); }).join('') + D.rides([[24, 274], [150, 284], [220, 274], [330, 282]]);
    return s;
  };
  D.LIEUX = {
    bain: function () { return e(4, 26, 42, 6, 'rgba(30,50,40,.22)') + r(-36, -12, 72, 38, 3, 'url(#bMur)', S2) + p('M-44-10L0-40L44-10Z', '#e8684a', S2) + r(18, -34, 9, 16, 1, '#c9543b', S1) + r(-28, 2, 13, 24, 2, '#a86f3d', S1) + r(-8, -5, 38, 26, 3, '#dff4f8', S1) + p('M-4 6H26V10Q24 18 17 18H5Q-2 18-4 10Z', '#fff', S1) + c(4, 4, 3.500, '#fff', S1) + c(10, 2, 4.500, '#fff', S1) + c(17, 4, 3.500, '#fff', S1); },
    piscine: function () { return r(-44, -20, 88, 46, 9, '#f4ead2', S2) + r(-36, -13, 72, 32, 6, 'url(#bBassin)', S1) + t('M-34-3H34M-34 8H34', 1.800, '#fff', ' stroke-dasharray="6 5"') + D.bouee(-19, 3, 6.500) + t('M22-20V2M31-20V2M22-13H31M22-6H31', 2.200, '#5a6690'); },
    plage: function () { return D.poste(-22, 14, 0.560) + a(12, 16, D.drapeau(0, 0, 0.560, 'z')) + D.parasol(34, 4, 0.460, '#3f8fd0'); },
    lac: function () { return p('M-34 14H8V20H-34Z', 'url(#bBois)', S1) + t('M-28 20V28M-14 20V28M2 20V28', 3, '#7a5030') + a(24, 10, p('M-18-3H19Q13 9 0 9T-18-3Z', '#4aa66a', S1) + t('M-4-10L8 8', 2.400, '#7a5030')); },
    bateau: function () { return D.voilier(0, 8, 0.900); }
  };

  /* ---------- les objets, dans un carré d'environ 48 ---------- */
  var O = D.O = {
    tel: function () { return r(-12, -21, 24, 42, 5, '#2b2a4c', S2) + r(-9, -15, 18, 28, 2, '#8fe3ff') + c(0, 17, 1.800, '#fff') + t('M-20-12q-4 12 0 24M20-12q4 12 0 24', 2.600, '#ff7a1f'); },
    bouee: function () { return D.bouee(0, 0, 16); },
    caillou: function () { return p('M-20 10Q-22-8-6-15T18-6Q24 8 12 14H-14Z', 'url(#bRoc)', S2) + t('M-8-6Q0-11 7-6', 2.400, '#fff'); },
    ballon: function () { return c(0, 0, 17, '#fff', S2) + p('M0-17Q-13-8-10 14Q-17 8-17 0T0-17ZM0-17Q13-8 10 14Q17 8 17 0T0-17Z', '#e9573e') + p('M0-17Q8-4 4 16.500H-4Q-8-4 0-17Z', '#ffd02e') + c(0, 0, 17, 'none', S2); },
    boule: function () { return c(0, 0, 14, '#f07f4d', S2) + t('M-7-6Q-3-10 2-9', 2.600, '#ffd2b5'); },
    barque: function () { return p('M-26-7H26Q22 11 8 11H-8Q-22 11-26-7Z', '#f07f4d', S2) + e(0, -7, 26, 5, '#d8642f', S2) + t('M-19 0Q-15 6-9 7', 2.400, '#ffd2b5'); },
    goutte: function () { return p('M0-20C10-5 14 0 14 8A14 14 0 0 1-14 8C-14 0-10-5 0-20Z', '#4bb6e6', S2) + t('M-7 8Q-6 14 0 15', 2.600, '#fff'); },
    feuille: function () { return p('M-18 8Q-14-14 18-12Q16 14-8 14Q-14 14-18 8Z', '#f2b233', S2) + t('M-22 13Q-6 4 12-8', 2); },
    badge: function () { return p('M-8-24L0-10L8-24', '#e9573e', S2) + c(0, 4, 19, '#ffcf5a', S2) + a(0, 4, D.R.oeil(), 0.700); },
    serviette: function () { return r(-13, -20, 26, 40, 3, '#fff', S2) + r(-13, -13, 26, 7, 0, '#e9573e') + r(-13, 0, 26, 7, 0, '#e9573e') + r(-13, 12, 26, 5, 0, '#e9573e') + r(-13, -20, 26, 40, 3, 'none', S2); },
    gilet: function (k) { return a(0, 0, p('M-15-19Q-9-23-6-19L-2-6V20H-17Q-19 2-15-19ZM15-19Q9-23 6-19L2-6V20H17Q19 2 15-19Z', 'url(#bGilet)', S2) + t('M-16 4H-3M16 4H3', 3.400, '#fff2b0') + r(-4, 9, 8, 5, 1, '#2b2a4c'), k || 1); },
    main: function () { return a(0, 4, D.main([1, 1, 1, 1, 1], -1), 0.190).replace('translate(0 4)', 'translate(-34 -26)'); },
    flotte: function () { return a(0, 0, D.etoile(0, 0, 0.560, { b: 1, j: 1 })); },
    drapeaux: function () { return D.drapeau(-28, 24, 0.560, 'v') + D.drapeau(-8, 28, 0.560, 'j') + D.drapeau(12, 24, 0.560, 'r'); },
    parasol: function () { return D.parasol(0, 0, 0.900); },
    marches: function () { return a(0, 0, D.R.petit(), 1.150); },
    allo: function () { return c(0, 0, 25, '#9a6bd0', S2) + a(0, 0, D.R.appel(), 0.840); },
    nage: function () { return D.rides([[-28, 14, 1.200], [2, 20, 1]], '#2f97c9', 3) + D.tete(4, 2, 1.050, { peau: D.PEAUX[1], haut: '#3dae68' }); },
    courant: function () { return O.ballon() + t('M-28 14Q-26-14-10-24M-28 14l-5-7m5 7l7-4', 3, '#1f6fae'); },
    bain: function () { return a(0, 2, p('M-28-2H28V4Q26 20 14 20H-14Q-26 20-28 4Z', '#fff', S2) + t('M22-2V-20Q22-25 16-25T10-19', 3) + c(-16, -5, 6, '#e6f8fc', S1) + c(-6, -8, 7, '#e6f8fc', S1) + c(5, -5, 6, '#e6f8fc', S1) + t('M-14 20V25M14 20V25', 3)); }
  };
  D.objet = function (k, X, Y, z) { return a(X, Y, O[k](), z); };
  R.Dessins = D; if (typeof module !== 'undefined' && module.exports) module.exports = D;
})(typeof window !== 'undefined' ? window : globalThis);
