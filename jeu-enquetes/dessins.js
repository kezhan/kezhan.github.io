/* Les dessins du bureau des enquêtes, en SVG : Minerve la chouette, le bureau la nuit, le tableau de liège, les lampes, les animaux. Chaque scène tient dans 360 × 300 ; le décor continue autour. Rien à télécharger. */
(function (R) {
  'use strict';
  var D = {}, E = D.E = '#1d2440', S = D.S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', S2 = D.S2 = ' stroke="' + E + '" stroke-width="2" stroke-linejoin="round" stroke-linecap="round"';
  D.TONS = ['#f2a93b', '#e8684a', '#3fa38c', '#4a8fd6', '#a071cf', '#d8597f', '#7a9a3c'];
  var ROUGE = D.ROUGE = '#e2483d', BLEU = D.BLEU = '#2f7fd8', OR = D.OR = '#ffc445', VERT = D.VERT = '#2c9a6a';
  D.COUL = [ROUGE, BLEU, '#ffc62e', '#35ad62'];
  function n(v) { return Math.round(v * 10) / 10; }
  function insec(t) { return String(t).replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  var p = D.p = function (d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }, t = D.t = function (d, l, c, o) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + l + '" stroke-linecap="round" stroke-linejoin="round"' + (o || '') + '/>'; },
    c = D.c = function (x, y, r, f, o) { return '<circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + f + '"' + (o || '') + '/>'; }, e = D.e = function (x, y, a, b, f, o) { return '<ellipse cx="' + n(x) + '" cy="' + n(y) + '" rx="' + n(a) + '" ry="' + n(b) + '" fill="' + f + '"' + (o || '') + '/>'; },
    r = D.r = function (x, y, l, h, q, f, o) { return '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(l) + '" height="' + n(Math.max(0, h)) + '" rx="' + q + '" fill="' + f + '"' + (o || '') + '/>'; }, x = D.x = function (a, b, s, m, o) { return '<text x="' + n(a) + '" y="' + n(b) + '" font-size="' + s + '" text-anchor="middle"' + (o || ' fill="' + E + '"') + '>' + insec(m) + '</text>'; };
  D.n = n; D.insec = insec;
  D.svg = function (b, s, k) { return '<svg viewBox="' + b + '" class="' + (k || '') + '" aria-hidden="true" focusable="false">' + s + '</svg>'; };
  D.g = function (id, nom, s, o) { return '<g data-g="' + id + '" role="button" tabindex="0" aria-label="' + insec(nom) + '"' + (o || '') + '>' + s + '</g>'; };      // une partie qui se touche
  D.a = function (X, Y, s, k) { return '<g transform="translate(' + n(X) + ' ' + n(Y) + ')' + (k && k !== 1 ? ' scale(' + k + ')' : '') + '">' + s + '</g>'; };
  // un texte sur plusieurs lignes, centré en hauteur sur Y
  D.couper = function (m, max) { var l = [''], i; m.split(' ').forEach(function (w) { i = l.length - 1; if (/^[?!:;»]/.test(w) || !l[i]) l[i] += (l[i] ? ' ' : '') + w; else if ((l[i] + ' ' + w).length > max) l.push(w); else l[i] += ' ' + w; }); return l; };
  D.ecrit = function (X, Y, s, m, max, o) {      // traduite entière, puis coupée en lignes
    var L = typeof window !== 'undefined' && window.Langues; if (L && L.active) { m = L.t(m); o = (o || ' fill="' + E + '"') + ' translate="no"'; } var l = D.couper(m, max); return l.map(function (q, i) { return x(X, Y + s * 0.36 + (i - (l.length - 1) / 2) * s * 1.08, s, q, o); }).join(''); };
  D.defs = function () {
    function lin(id, a, b, h) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (h ? 1 : 0) + '" y2="' + (h ? 0 : 1) + '"><stop offset="0" stop-color="' + a + '"/><stop offset="1" stop-color="' + b + '"/></linearGradient>'; }
    function rad(id, a, b, o) { return '<radialGradient id="' + id + '" cx="' + (o || '.35') + '" cy="' + (o || '.3') + '" r="' + (o ? '.5' : '.8') + '"><stop offset="0" stop-color="' + a + '"/><stop offset="1" stop-color="' + b + '"/></radialGradient>'; }
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('eMur', '#1f5563', '#2f7a80') + lin('eBois', '#c98347', '#96582b') + lin('eBois2', '#8a4f27', '#5f3318') + lin('eLiege', '#e7bd85', '#d3a266') + lin('ePapier', '#fffdf4', '#fdeecb') + lin('eNuit', '#16204a', '#4a5aa0') + lin('eJour', '#8ed4f3', '#e3f6ee') + lin('eOr', '#ffe28a', '#e79f1c') + lin('eHerbe', '#93d673', '#55a24f') + lin('eAcier', '#c6d2e2', '#7e90ab') + lin('ePlume', '#a9713f', '#7a4a26')
      + '<radialGradient id="eHalo"><stop offset="0" stop-color="#ffe9a0" stop-opacity=".75"/><stop offset="1" stop-color="#ffe9a0" stop-opacity="0"/></radialGradient>' + D.COUL.map(function (k, i) { return rad('eL' + i, '#fff', k) + '<radialGradient id="eH' + i + '"><stop offset="0" stop-color="' + k + '" stop-opacity=".6"/><stop offset="1" stop-color="' + k + '" stop-opacity="0"/></radialGradient>'; }).join('')
      + '<pattern id="eGrain" width="26" height="22" patternUnits="userSpaceOnUse"><circle cx="5" cy="6" r="1.5" fill="#b98548"/><circle cx="17" cy="15" r="1.2" fill="#f3d3a4"/><circle cx="21" cy="4" r="1" fill="#b98548"/><circle cx="9" cy="17" r="1" fill="#c6935a"/></pattern><pattern id="eTapis" width="30" height="30" patternUnits="userSpaceOnUse"><path d="M15 4v22M4 15h22" stroke="#fff" stroke-opacity=".05" stroke-width="3" stroke-linecap="round"/></pattern><clipPath id="eCadre"><rect x="20" y="16" width="320" height="230" rx="6"/></clipPath></defs></svg>';
  };

  /* ---------- Minerve, la chouette inspectrice ---------- */
  D.minerve = function (h) {
    var bravo = h === 'bravo', cherche = h === 'cherche';
    function oeil(X) { return c(X, -14, 17, '#fff6df', S2) + (bravo ? t('M' + (X - 9) + '-12Q' + X + '-24 ' + (X + 9) + '-12', 4) : c(X + (cherche ? 4 : 0), -14 + (cherche ? 3 : 0), 9, '#f0a020') + c(X + (cherche ? 4 : 0), -14 + (cherche ? 3 : 0), 6, E) + c(X + (cherche ? 6 : 2.5), -17 + (cherche ? 3 : 0), 2.2, '#fff')); }
    function aile(s, a) { return '<g transform="translate(' + s * 36 + ' 12) rotate(' + s * a + ')">' + p('M' + -s * 4 + '-8Q' + s * 16 + ' 4 ' + s * 6 + ' 42Q' + -s * 8 + ' 38 ' + -s * 8 + ' 6Z', '#7a4a26', S2) + t('M' + s * 4 + ' 12v14', 2, '#5c3417') + '</g>'; }
    return D.svg('-80 -84 160 156', e(0, 66, 42, 5, 'rgba(10,20,40,.28)') + p('M-22 58l-7 8h9l3-6l3 6h8l-6-8ZM22 58l7 8h-9l-3-6l-3 6h-8l6-8Z', '#f0a020', S2) + p('M0-46Q42-46 44 4Q46 62 0 62Q-46 62-44 4Q-42-46 0-46Z', 'url(#ePlume)', S) + p('M0-2Q28-2 28 30Q28 56 0 57Q-28 56-28 30Q-28-2 0-2Z', '#f3dcb4') + t('M-14 18q4 5 8 0M-2 18q4 5 8 0M8 18q4 5 8 0M-8 30q4 5 8 0M3 30q4 5 8 0M-14 42q4 5 8 0M-2 42q4 5 8 0', 2.2, '#c9985c')
      + p('M-36-30Q-42-50-34-58Q-26-48-16-44ZM36-30Q42-50 34-58Q26-48 16-44Z', '#7a4a26', S2) + oeil(-16) + oeil(16) + p('M-6-7H6L0 5Z', '#f0a020', S2) + (bravo ? p('M-4 4Q0 11 4 4Z', '#8c2430') : '')
      // la casquette d'enquêtrice
      + p('M-34-36Q-32-70 0-71Q32-70 34-36Q0-46-34-36Z', '#4f7f8a', S) + t('M-17-41Q-18-60-8-70M17-41Q18-60 8-70M-31-50Q0-60 31-50', 2, '#37616c') + p('M-40-33Q0-52 40-33Q28-26 18-31Q0-37-18-31Q-28-26-40-33Z', '#37616c', S2) + c(0, -72, 4, '#e2483d', S2)
      + aile(-1, bravo ? 118 : 0) + (cherche ? '<g transform="translate(46 6) rotate(-14)">' + t('M0 22V44', 7, '#8a4f27') + c(0, 6, 17, 'rgba(200,236,250,.65)', ' stroke="' + E + '" stroke-width="5"') + t('M-8 2q3-7 9-7', 3, '#fff') + '</g>' + aile(1, -12) : aile(1, bravo ? 118 : 0)), 'minerve');
  };

  /* ---------- le bureau : le mur, la fenêtre sur la nuit, la lampe ; dessous, le meuble ---------- */
  function etoiles(l) { return l.map(function (q) { return p('M' + q[0] + ' ' + (q[1] - q[2]) + 'l' + n(q[2] * 0.3) + ' ' + n(q[2] * 0.7) + 'l' + n(q[2] * 0.7) + ' ' + n(q[2] * 0.3) + 'l' + n(-q[2] * 0.7) + ' ' + n(q[2] * 0.3) + 'l' + n(-q[2] * 0.3) + ' ' + n(q[2] * 0.7) + 'l' + n(-q[2] * 0.3) + ' ' + n(-q[2] * 0.7) + 'l' + n(-q[2] * 0.7) + ' ' + n(-q[2] * 0.3) + 'l' + n(q[2] * 0.7) + ' ' + n(-q[2] * 0.3) + 'Z', '#ffeeb0'); }).join(''); }
  function toits(X, Y, k) { return D.a(X, Y, p('M0 0V-22L14-34L28-22V0ZM34 0V-30H58V0ZM64 0V-18L80-32L96-18V0Z', '#0f1738') + r(8, -16, 6, 8, 1, '#ffd977') + r(40, -24, 5, 7, 1, '#ffd977') + r(49, -14, 5, 7, 1, '#ffd977') + r(76, -14, 7, 8, 1, '#ffd977'), k); }
  D.fenetre = function (X, Y, l, h) { return D.a(X, Y, r(-8, -8, l + 16, h + 16, 8, 'url(#eBois)', S) + '<svg x="0" y="0" width="' + l + '" height="' + h + '" viewBox="0 0 ' + l + ' ' + h + '">' + r(0, 0, l, h, 3, 'url(#eNuit)') + etoiles([[16, 18, 5], [44, 34, 4], [l * 0.52, 16, 4], [l * 0.36, 54, 3], [l - 22, 60, 4]]) + c(l - 34, 28, 15, '#fff2c4') + c(l - 28, 23, 13, '#2a366d') + toits(-6, h, 1) + toits(86, h, 1.1) + toits(196, h, 1) + '</svg>' + t('M' + l / 2 + ' 0V' + h + 'M0 ' + h / 2 + 'H' + l, 5, '#96582b') + r(-14, h + 5, l + 28, 9, 4, 'url(#eBois)', S2)); };
  function livres(X, Y, l) { var s = '', a = X; l.forEach(function (q) { s += r(a, Y - q[1], q[0], q[1], 2, q[2], S2) + t('M' + (a + 3) + ' ' + (Y - q[1] + 8) + 'h' + (q[0] - 6), 2, '#fff', ' opacity=".6"'); a += q[0]; }); return s; }
  D.fond = function () {
    return r(-700, -560, 1760, 860, 0, 'url(#eMur)') + r(-700, -560, 1760, 860, 0, 'url(#eTapis)') + D.fenetre(76, -176, 208, 124) + '<circle cx="-70" cy="60" r="190" fill="url(#eHalo)"/><circle cx="430" cy="60" r="190" fill="url(#eHalo)"/>'
      + r(-240, 120, 214, 10, 3, 'url(#eBois)', S2) + livres(-200, 120, [[18, 56, '#d8597f'], [22, 64, '#f2a93b'], [16, 50, '#4a8fd6'], [24, 60, '#7a9a3c'], [18, 54, '#a071cf']]) + r(386, 120, 214, 10, 3, 'url(#eBois)', S2) + livres(404, 120, [[20, 60, '#3fa38c'], [18, 52, '#e8684a'], [24, 64, '#f2a93b'], [16, 48, '#4a8fd6']])
      + r(-700, 256, 1760, 1000, 0, 'url(#eBois2)') + r(-700, 252, 1760, 14, 0, 'url(#eBois)', S2) + [0, 1, 2, 3].map(function (i) { return [-1, 0, 1, 2, 3].map(function (j) { return D.a(-110 + j * 146, 330 + i * 66, r(0, 0, 136, 56, 6, 'url(#eBois)', S2) + r(38, 10, 60, 18, 3, 'url(#ePapier)', S2) + t('M50 19h36', 2.4, '#a99a7c') + t('M56 38q12 10 24 0', 4, '#ffd36b')); }).join(''); }).join('');
  };
  // le tableau de liège ; dans : ce qu'on y épingle ; lire : l'étiquette de cuivre
  D.tableau = function (dans, lire, vue) { return D.fond() + r(8, 4, 344, 254, 10, 'url(#eBois)', S) + r(20, 16, 320, 230, 6, 'url(#eLiege)', S2) + (vue ? '<g clip-path="url(#eCadre)">' + vue + '</g>' + r(20, 16, 320, 230, 6, 'none', S2) : r(20, 16, 320, 230, 6, 'url(#eGrain)')) + dans + D.etiquette(lire); };
  D.etiquette = function (lire) { return r(46, 260, 268, 32, 9, 'url(#eOr)', S2) + c(56, 276, 2.6, '#8a5208') + c(304, 276, 2.6, '#8a5208') + x(180, 282, 16.5, lire); };
  D.punaise = function (X, Y, k) { return c(X + 1.5, Y + 2.5, 6, 'rgba(40,20,0,.3)') + c(X, Y, 6, k || ROUGE, S2) + c(X - 2, Y - 2, 1.8, '#fff'); };
  D.fiche = function (X, Y, l, h, s, k) { return r(X + 2, Y + 4, l, h, 5, 'rgba(60,30,0,.28)') + r(X, Y, l, h, 5, k || 'url(#ePapier)', S2) + (s || ''); };
  D.note = function (X, Y, l, h, m, max, s, k, o) { return D.fiche(X, Y, l, h, D.ecrit(X + l / 2, Y + h / 2, s || 14, m, max), k) + (o ? '' : D.punaise(X + 8, Y + 4)); };
  D.coche = function (X, Y, ok, q) { q = q || 11; return c(X, Y, q, ok ? '#2c9a55' : '#d5452f', S2) + (ok ? t('M' + n(X - q * 0.45) + ' ' + n(Y + q * 0.05) + 'l' + n(q * 0.33) + ' ' + n(q * 0.36) + 'l' + n(q * 0.6) + ' ' + n(-q * 0.75), 3, '#fff') : t('M' + n(X - q * 0.38) + ' ' + n(Y - q * 0.38) + 'l' + n(q * 0.76) + ' ' + n(q * 0.76) + 'm0 ' + n(-q * 0.76) + 'l' + n(-q * 0.76) + ' ' + n(q * 0.76), 3, '#fff')); };

  /* ---------- les lampes et ce qu'elles commandent ---------- */
  D.lampe = function (X, Y, i, on, k) { return D.a(X, Y, (on ? '<circle cx="0" cy="-6" r="42" fill="url(#eH' + i + ')"/>' : '') + r(-12, 14, 24, 12, 3, 'url(#eAcier)', S2) + p('M-10 14Q-10 6-16 0A22 22 0 1 1 16 0Q10 6 10 14Z', on ? 'url(#eL' + i + ')' : '#e9edf2', S2) + (on ? '' : p('M-10 14Q-10 6-16 0A22 22 0 1 1 16 0Q10 6 10 14Z', D.COUL[i], ' opacity=".28"')) + t('M-5 10L-7-6L0-1L7-6L5 10', 2, on ? '#8a5208' : '#8c97a8') + (on ? t('M-9-18q3-5 8-6', 3, '#fff') : ''), k); };
  D.interrupteur = function (X, Y, i, on) { return D.a(X, Y, r(-24, -13, 48, 26, 13, on ? D.COUL[i] : '#8b97ab', S2) + c(on ? 11 : -11, 0, 10, '#fff', S2)); };
  D.commande = function (X, Y, i, on, L) { return D.g('l' + i, 'Lampe ' + L[i] + ', ' + (on ? 'allumée' : 'éteinte'), r(X - 32, Y - 38, 64, 98, 12, on ? '#fff6dc' : '#dfe5ec', S2) + D.lampe(X, Y, i, on, 0.86) + D.interrupteur(X, Y + 42, i, on)); };
  // le portail : k de 0 (fermé) à 1 (ouvert)
  D.portail = function (X, Y, k, ton) { function battant(s) { var i, q = 1 - 0.72 * k, z = ''; for (i = 0; i < 4; i++) z += t('M' + n(s * (44 - (4 + i * 12) * q)) + ' -4V' + n(-62 - i * 5), 4.4, ton || '#37506e'); return z + t('M' + s * 44 + ' -20H' + n(s * (44 - 42 * q)) + 'M' + s * 44 + ' -50H' + n(s * (44 - 42 * q)), 4.4, ton || '#37506e'); } return D.a(X, Y, p('M-44 0V-70Q0-104 44-70V0Z', k > 0.5 ? '#bfeaa8' : '#8fb7cf') + (k > 0.5 ? c(0, -58, 12, '#ffe07a') + p('M-10 0Q-4-30 0-40Q6-30 16 0Z', '#f3dcae') : '') + battant(-1) + battant(1) + [-1, 1].map(function (s) { return r(s * 52 - 9, -92, 18, 94, 3, '#c9b79a', S2) + c(s * 52, -98, 9, '#e6d7ba', S2); }).join('') + t('M-64 1H64', 4)); };
  D.coffre = function (X, Y, k) { return D.a(X, Y, r(-50, -50, 100, 100, 12, 'url(#eAcier)', S) + (k > 0.5 ? r(-36, -36, 72, 72, 6, '#31405e', S2) + c(-10, 18, 10, 'url(#eOr)', S2) + c(8, 20, 10, 'url(#eOr)', S2) + c(0, 6, 10, 'url(#eOr)', S2) + p('M-36-36L-62-46V44L-36 36Z', '#a9b7ca', S2) : r(-38, -38, 76, 76, 6, '#a9b7ca', S2) + c(0, 0, 20, '#dfe7f1', S2) + t('M0-13V13M-13 0H13', 5, '#5b6b85') + c(0, 0, 5, OR, S2)) + r(-44, 50, 16, 8, 2, E) + r(28, 50, 16, 8, 2, E)); };

  /* ---------- les animaux ---------- */
  var B = { chat: ['#f2a65a', '#fde3c0'], lapin: ['#e9e4f2', '#fff'], souris: ['#a9b3c6', '#e9edf5'], ours: ['#a8703f', '#ecc793'], renard: ['#e8703a', '#fff1df'], tortue: ['#8cc26a', '#d9efb7'] };
  D.NOMS = { chat: 'le chat', lapin: 'le lapin', souris: 'la souris', ours: 'l’ours', renard: 'le renard', tortue: 'la tortue' };
  D.tete = function (X, Y, k, q, o) {      // q : l'échelle (1 = 50 de large)
    o = o || {}; var f = B[k][0], g = B[k][1], s = '';
    if (k === 'chat' || k === 'renard') s += p('M-22-8L-24-32L-6-20ZM22-8L24-32L6-20Z', f, S2) + p('M-19-14L-20-25L-11-18ZM19-14L20-25L11-18Z', '#f7b7a4'); if (k === 'lapin') s += e(-10, -34, 7, 20, f, S2) + e(10, -34, 7, 20, f, S2) + e(-10, -34, 3, 13, '#f7b7c4') + e(10, -34, 3, 13, '#f7b7c4'); if (k === 'souris') s += c(-20, -18, 13, f, S2) + c(20, -18, 13, f, S2) + c(-20, -18, 7, '#f7b7c4') + c(20, -18, 7, '#f7b7c4'); if (k === 'ours') s += c(-19, -18, 9, f, S2) + c(19, -18, 9, f, S2) + c(-19, -18, 4, g) + c(19, -18, 4, g);
    s += e(0, 0, 26, 23, f, S2) + (k === 'renard' ? p('M-25 3Q-14-2-6 8Q0 14 6 8Q14-2 25 3Q20 22 0 22.500Q-20 22-25 3Z', g) : e(0, 9, 13, 10, g)) + (o.dort ? t('M-14-3q5 5 9 0M5-3q5 5 9 0', 2.6) : c(-10, -4, 3.6, E) + c(10, -4, 3.6, E) + c(-9, -5.5, 1.2, '#fff') + c(11, -5.5, 1.2, '#fff')) + (k === 'tortue' ? '' : e(0, 4, 3.6, 2.6, k === 'souris' || k === 'lapin' ? '#ee7f95' : E)) + (o.triste ? t('M-6 14q6-5 12 0', 2.4) : t('M-6 10q6 6 12 0', 2.4)) + (k === 'chat' || k === 'souris' ? t('M-17 5l-13-2M-17 9l-13 3M17 5l13-2M17 9l13 3', 1.6) : '') + e(-18, 5, 4, 2.6, '#ff9d8a', ' opacity=".6"') + e(18, 5, 4, 2.6, '#ff9d8a', ' opacity=".6"');
    return D.a(X, Y, s + (o.chapeau ? D.chapeau(0, k === 'lapin' ? -19 : -18, 1) : ''), q);
  };
  D.chapeau = function (X, Y, k) { return D.a(X, Y, e(0, 0, 24, 6, '#6a3fa0', S2) + p('M-14-1V-20Q0-26 14-20V-1Q0 4-14-1Z', '#7f4fbd', S2) + t('M-13-5Q0 0 13-5', 5, OR), k); };
  D.bete = function (X, Y, k, q, o) { var f = B[k][0]; return D.a(X, Y, e(0, 1, 26, 5, 'rgba(60,30,0,.25)') + p('M-18-2Q-24-40 0-42Q24-40 18-2Q0 4-18-2Z', f, S2) + e(0, -16, 11, 14, B[k][1]) + e(-11, 0, 8, 5, f, S2) + e(11, 0, 8, 5, f, S2) + D.tete(0, -58, k, 1, o), q); };
  // un poisson ou un crabe de la vitrine ; h : avec un chapeau
  var MER = [ROUGE, '#3d8fe6', '#ffc62e'];
  D.mer = function (X, Y, b) {
    var f = MER[b.c]; return D.a(X, Y, b.k ? t('M-15 8l-10 7M-15 3l-12 0M15 8l10 7M15 3l12 0', 3, E) + t('M-16-3Q-26-6-22-16M16-3Q26-6 22-16', 4) + c(-22, -18, 6, f, S2) + c(22, -18, 6, f, S2) + e(0, 3, 18, 13, f, S2) + t('M-6-9v-6M6-9v-6', 2.6) + c(-6, -16, 4, '#fff', S2) + c(6, -16, 4, '#fff', S2) + c(-6, -16, 1.6, E) + c(6, -16, 1.6, E) + t('M-5 7q5 4 10 0', 2) + (b.h ? D.chapeau(0, -21, 0.6) : '')
      : p('M14 0L27-11V11Z', f, S2) + e(-2, 0, 20, 14, f, S2) + p('M-2-13Q6-22 11-10Z', f, S2) + t('M4-7Q9 0 4 7', 2, '#fff', ' opacity=".7"') + c(-11, -3, 4.4, '#fff', S2) + c(-12, -3, 2, E) + t('M-17 5q4 3 7 0', 2) + (b.h ? D.chapeau(-5, -14, 0.6) : ''));
  };
  D.coquille = function (X, Y) { return D.a(X, Y, p('M0 16Q-26 14-24-4Q-20-24 0-24Q20-24 24-4Q26 14 0 16Z', '#f6c9b4', S2) + t('M0 14V-20M-7 14L-14-18M7 14L14-18M-13 12L-22-6M13 12L22-6', 2, '#d58f74')); };

  /* ---------- un habitant de l'île : sa tunique dit ce qu'on suppose (-1 : on ne sait pas, 1 : dit vrai, 0 : ment) ---------- */
  var PEAU = ['#f6cfa8', '#8d5836', '#ffdcc2', '#c98a5b', '#e8b48a', '#6b4027', '#f0c49c', '#a86d42'], CHEV = ['#5b351c', '#20182b', '#e0a43a', '#17131f', '#b1502a', '#3b2a50', '#8a5a2c', '#4a2a16'];
  D.habitant = function (X, Y, i, v) { var h = v < 0 ? '#c3cbd8' : v ? '#5cc07a' : '#e06a56', k = CHEV[i % 8]; return D.a(X, Y, e(0, 0, 26, 5, 'rgba(60,30,0,.25)') + (i % 2 ? c(-19, -52, 8, k, S2) + c(19, -52, 8, k, S2) : '') + p('M-15-34H15L24-2Q0 5-24-2Z', h, S2) + c(0, -48, 19, PEAU[i % 8], S2) + p('M-19-46Q-20-68 0-68Q20-68 19-46Q8-58-19-46Z', k) + c(-7, -46, 2.4, E) + c(7, -46, 2.4, E) + (i % 3 === 0 ? c(-7, -46, 5.6, 'none', S2) + c(7, -46, 5.6, 'none', S2) : '') + t('M-5-38q5 4 10 0', 2.2) + (v < 0 ? x(0, -9, 21, '?') : v ? t('M-8-16l6 6l11-13', 4, '#fff') : t('M-8-21l16 14m0-14l-16 14', 4, '#fff'))); };

  /* ---------- les cartes de la règle ---------- */
  D.motif = function (X, Y, m) {
    var s = { chat: D.tete(0, 4, 'chat', 0.95), lapin: D.tete(0, 10, 'lapin', 0.85), jaune: r(-24, -24, 48, 48, 12, '#ffc62e', S2), bleu: r(-24, -24, 48, 48, 12, '#3d8fe6', S2), lune: c(0, 0, 22, '#fff0b8', S2) + p('M8-20A22 22 0 1 0 20 10A18 18 0 0 1 8-20Z', '#a071cf', S2),
      etoile: p('M0-25L7-8L25-7L11 4L16 22L0 12L-16 22L-11 4L-25-7L-7-8Z', OR, S2) }[m]; if (s) return D.a(X, Y, s);
    if (m === 'n4' || m === 'n7') return x(X, Y + 17, 48, m[1]);
    if (m === 'grand' || m === 'petit') { var g = m === 'grand'; return D.a(X, Y, D.tete(0, g ? -4 : -14, 'lapin', 0.62) + p('M-28 ' + (g ? 4 : 10) + 'q7-6 14 0t14 0t14 0t14 0V26H-28Z', '#4db3e6', S2) + (g ? t('M-20 15q6-5 12 0m6 0q6-5 12 0', 2.4, '#fff') : t('M-14-2v10M14-2v10', 0, 'none'))); }
    if (m === 'bracelet' || m === 'sans') return D.a(X, Y, t('M0 26V4', 17) + t('M0 26V4', 13, '#c98a5b') + t('M-8 2V-15M-2 0V-20M4 0V-18M10 4V-10', 8) + t('M-8 2V-15M-2 0V-20M4 0V-18M10 4V-10', 5, '#c98a5b') + (m === 'bracelet' ? r(-11, 11, 22, 8, 4, ROUGE, S2) : ''));
    var f = m === 'fragile', u = m === 'rrouge' ? ROUGE : m === 'rbleu' ? '#3d8fe6' : 0; return u ? D.a(X, Y, r(-26, -10, 52, 34, 4, '#dcb27a', S2) + r(-5, -10, 10, 34, 0, u, S2) + p('M0-10Q-20-28-20-16Q-18-8 0-10Q20-28 20-16Q18-8 0-10Z', u, S2)) : D.a(X, Y, r(-26, -22, 52, 44, 4, '#dcb27a', S2) + t('M-26-10H26', 2, '#a97a42') + (f ? p('M-9-5H9Q9 7 1 8V14H6V17H-6V14H-1V8Q-9 7-9-5Z', '#fff', S2) : r(-10, -3, 20, 17, 3, '#8b97ab', S2) + t('M-10 5H10', 2)));
  };
  D.carte = function (X, Y, m, mot, o) { var L = typeof window !== 'undefined' && window.Langues, d = L && L.active ? L.t(mot).length : mot.length; return D.a(X, Y, r(-34, -47, 72, 100, 9, 'rgba(60,30,0,.28)') + r(-36, -50, 72, 100, 9, o.pris ? '#fff0b0' : 'url(#ePapier)', ' stroke="' + (o.pris ? '#d98212' : E) + '" stroke-width="' + (o.pris ? 5 : 2) + '"') + D.motif(0, -10, m) + x(0, 40, d > 11 ? 10.8 : d > 10 ? 11.5 : 13.5, mot)); };

  /* ---------- dehors : la cour, le coq, les affiches ---------- */
  D.cour = function (e0) { var i, s = r(20, 16, 320, 160, 0, e0.pluie ? '#8fa6bd' : 'url(#eJour)'); s += r(20, 168, 320, 90, 0, e0.eau ? '#6f8da3' : '#d9c7a4') + t('M20 200H340M20 228H340M90 168L70 246M180 168V246M270 168L290 246', 2, e0.eau ? '#587387' : '#bba782'); if (e0.eau) s += e(120, 214, 46, 10, '#a9d4ec', S2) + e(236, 230, 38, 8, '#a9d4ec', S2) + t('M100 212h20M226 229h14', 2.4, '#fff'); if (e0.pluie) { s += ''; for (i = 0; i < 26; i++) s += t('M' + (34 + (i * 47) % 300) + ' ' + (84 + (i * 29) % 100) + 'l-4 12', 2.6, '#e4f3ff'); } return s; };
  D.nuage = function (X, Y, k, f) { function rond(o, m) { return e(0, 6, 42 - m, 14 - m, f || '#fff', o) + c(-16, -4, 16 - m, f || '#fff', o) + c(10, -8, 20 - m, f || '#fff', o); } return D.a(X, Y, rond(S2, 0) + rond('', 0.9), k); };
  D.arrosoir = function (X, Y, on) { return D.a(X, Y, '<g transform="rotate(' + (on ? 26 : 0) + ')">' + p('M-20-14H20L24 22H-24Z', '#3fa38c', S2) + t('M22 12L46-12', 7) + t('M22 12L46-12', 4, '#3fa38c') + p('M40-20L56-6L48-2L38-12Z', '#3fa38c', S2) + t('M-22-6Q-44 0-24 18', 5) + '</g>' + (on ? t('M48 22l3 14M58 18l4 16M40 26l1 14', 3, '#5bb8ea') : '')); };
  D.coq = function (X, Y, chante) { return D.a(X, Y, t('M-6 24V36M8 24V36', 4, '#f0a020') + p('M-14 10Q-40 10-42-22Q-30-8-24-26Q-14-10-8-14Z', '#3a6fb5', S2) + p('M-22 6Q-20 28 4 28Q26 26 24-4Q24-22 14-30L0-26Q-2-4-22 6Z', '#e8703a', S2) + c(12, -32, 13, '#fff1df', S2) + p('M4-42Q2-56 10-50Q14-60 18-49Q26-54 22-40Z', ROUGE, S2) + (chante ? p('M22-38L40-44L30-31L38-24L22-27Z', '#f0a020', S2) : p('M23-35L37-30L23-26Z', '#f0a020', S2)) + p('M20-24q8 4 3 11q-7 0-5-9', ROUGE, S2) + (chante ? c(14, -35, 2.6, E) + t('M48-52q6 8 2 18M56-60q11 14 4 32', 3, '#fff') : t('M9-34q4 4 8 0', 2.6)) + t('M-4 6q8 8 16 0', 3, '#b04a1f')); };
  D.produit = function (X, Y, m, k) { return D.a(X, Y, { chaussettes: p('M-24-24H-6V2Q-6 8 4 10Q12 14 6 22H-14Q-24 20-24 8Z', '#e8684a', S2) + p('M6-24H24V2Q24 8 34 10Q42 14 36 22H16Q6 20 6 8Z', '#e8684a', S2) + t('M-24-12H-6M-24-4H-6M6-12H24M6-4H24', 4, '#fff'), colle: r(-14, -10, 28, 36, 6, '#fff', S2) + r(-14, 0, 28, 14, 0, '#4a8fd6', S2) + p('M-8-10L-3-28H3L8-10Z', ROUGE, S2), sac: r(-24, -14, 48, 40, 10, '#a071cf', S2) + t('M-12-14Q-12-28 0-28Q12-28 12-14', 5) + r(-14, 4, 28, 16, 4, '#c9a5ec', S2) + c(0, 4, 3, OR, S2), lampe: '<circle r="34" cy="-10" fill="url(#eHalo)"/>' + p('M-22 0L-12-24H12L22 0Z', OR, S2) + t('M0 0V20', 5) + e(0, 23, 16, 5, '#4a8fd6', S2) }[m], k); };
  D.bulle = function (X, Y, l, h, cote, k) { return r(X + 2, Y + 3, l, h, 12, 'rgba(60,30,0,.25)') + r(X, Y, l, h, 12, k || '#fff', S2) + (cote ? p(cote < 0 ? 'M' + (X + 1) + ' ' + (Y + h / 2 - 7) + 'l-11 7l11 7' : 'M' + (X + l - 1) + ' ' + (Y + h / 2 - 7) + 'l11 7l-11 7', k || '#fff', S2) : ''); };
  D.trefle = function (X, Y, k) { return D.a(X, Y, c(0, 0, 14, '#ffe07a', S2) + t('M0-6V2M0 6v.1', 3), k); };

  /* ---------- la preuve ---------- */
  D.domino = function (X, Y, a, h, f) { return '<g transform="translate(' + n(X + 14) + ' ' + Y + ') rotate(' + n(a) + ')">' + r(-14, -h, 14, h, 3, f || '#fffaf0', S2) + t('M-11 ' + -h / 2 + 'h8', 1.6) + c(-7, -h * 0.75, 2.4, E) + c(-7, -h * 0.25, 2.4, E) + '</g>'; };
  D.bille = function (X, Y, q, f) { return c(X, Y, q, f, S2) + c(X - q * 0.3, Y - q * 0.35, q * 0.26, '#fff', ' opacity=".8"'); };
  D.soleil = function (X, Y, k) { var i, s = ''; for (i = 0; i < 8; i++) s += 'M' + n(24 * Math.cos(i * Math.PI / 4)) + ' ' + n(24 * Math.sin(i * Math.PI / 4)) + 'L' + n(33 * Math.cos(i * Math.PI / 4)) + ' ' + n(33 * Math.sin(i * Math.PI / 4)); return D.a(X, Y, t(s, 5, '#f0a81e') + c(0, 0, 18, OR, S2), k); };

  /* ---------- les images des dossiers, 100 × 80 ---------- */
  var ICONES = {
    verite: function () { return D.tete(34, 48, 'chat', 0.95, { chapeau: 1 }) + D.coche(76, 26, 1, 13) + D.coche(76, 58, 0, 13); },
    portail: function () { return D.a(60, 76, D.portail(0, 0, 0), 0.66) + D.lampe(16, 26, 0, 1, 0.5) + D.lampe(16, 58, 1, 0, 0.5); },
    oubien: function () { return D.a(28, 76, D.portail(0, 0, 1, '#2c9a6a'), 0.42) + D.a(74, 76, D.portail(0, 0, 0, '#a071cf'), 0.42) + D.lampe(34, 16, 0, 1, 0.5) + D.lampe(66, 16, 1, 1, 0.5); },
    coffre: function () { return D.coffre(50, 38, 0).replace('translate(50 38)', 'translate(50 40) scale(.62)'); },
    tous: function () { return D.mer(26, 26, { k: 0, c: 0, h: 0 }) + D.mer(72, 26, { k: 0, c: 1, h: 1 }) + D.mer(26, 60, { k: 0, c: 0, h: 0 }) + D.mer(72, 60, { k: 0, c: 0, h: 0 }); },
    pluie: function () { return D.nuage(50, 28, 0.9, '#dbe6f2') + t('M30 48l-3 9M46 50l-3 9M62 48l-3 9M76 46l-3 9', 3, '#4db3e6') + e(50, 71, 34, 6, '#a9d4ec', S2); },
    cartes: function () { return [[20, -8, 'chat'], [50, 0, 'jaune'], [80, 8, 'bleu']].map(function (q) { return '<g transform="translate(' + q[0] + ' 42) rotate(' + q[1] + ') scale(.62)">' + r(-22, -40, 44, 80, 7, 'url(#ePapier)', S) + '<g transform="scale(.76)">' + D.motif(0, 0, q[2]) + '</g></g>'; }).join(''); },
    ile: function () { return e(50, 70, 46, 9, '#4db3e6') + e(50, 66, 38, 8, '#f3dcae', S2) + D.a(32, 66, D.habitant(0, 0, 1, 1), 0.78) + D.a(70, 66, D.habitant(0, 0, 4, 0), 0.78); },
    gardien: function () { return D.a(50, 72, D.habitant(0, 0, 3, -1), 0.8) + p('M20 62L6 50L20 38V46H30V54H20ZM80 62L94 50L80 38V46H70V54H80Z', OR, S2) + x(50, 14, 17, '?'); },
    gateau: function () { var q = [[-1.45, 0.05], [0.05, 1.25], [1.25, 3.05], [3.05, -1.45], [-1.45, 1.25], [0.05, 3.05]]; return c(50, 41, 33, '#ffe3a8', S) + q.map(function (a) { return t('M' + n(50 + 33 * Math.cos(a[0])) + ' ' + n(41 + 33 * Math.sin(a[0])) + 'L' + n(50 + 33 * Math.cos(a[1])) + ' ' + n(41 + 33 * Math.sin(a[1])), 2.4, '#b5532a'); }).join('') + [-1.45, 0.05, 1.25, 3.05].map(function (a) { return c(50 + 33 * Math.cos(a), 41 + 33 * Math.sin(a), 5, ROUGE, S2); }).join(''); },
    paires: function () { return [18, 34, 50].map(function (X) { return D.bille(X, 30, 7, BLEU) + D.bille(X, 50, 7, BLEU); }).join('') + D.bille(70, 30, 8, OR) + D.bille(88, 50, 8, ROUGE) + t('M76 36l6 7', 2.6, E, ' stroke-dasharray="1 5"'); },
    dominos: function () { return t('M4 72H96', 3) + [[6, 64], [24, 58], [42, 40], [60, 14], [78, 0]].map(function (q) { return D.domino(q[0], 71, q[1], 46); }).join(''); },
    carres: function () { var s = '', i, j; for (i = 0; i < 4; i++) for (j = 0; j < 4; j++) s += r(20 + i * 16, 70 - j * 16 - 15, 14, 14, 3, [OR, ROUGE, BLEU, VERT][Math.max(i, j)], S2); return s; },
    coq: function () { return D.soleil(74, 28, 0.8) + D.a(36, 46, D.coq(0, 0, 0), 0.82) + t('M4 76H96', 3, '#55a24f'); },
    pub: function () { return D.fiche(18, 6, 64, 68, D.produit(50, 34, 'chaussettes', 0.72) + t('M28 60H72M36 67H64', 3, '#a99a7c')) + D.punaise(50, 8); },
    debat: function () { return D.tete(22, 56, 'renard', 0.68) + D.tete(78, 56, 'tortue', 0.68) + r(8, 6, 38, 24, 9, '#fff', S2) + r(54, 10, 38, 22, 9, '#ffe9a8', S2) + t('M16 15H38M16 22H30M62 21H84', 3); }
  };
  D.ICONES = ICONES; D.icone = function (id) { return D.svg('0 0 100 80', ICONES[id](), 'icone'); };
  D.enseigne = function () {
    return D.svg('0 0 360 104', r(0, 0, 360, 104, 0, 'url(#eMur)') + r(0, 0, 360, 104, 0, 'url(#eTapis)') + D.a(26, 16, D.fenetre(0, 0, 150, 92), 0.62) + '<circle cx="318" cy="40" r="62" fill="url(#eHalo)"/>'
      + r(144, 8, 118, 74, 6, 'url(#eBois)', S2) + r(151, 15, 104, 60, 3, 'url(#eLiege)', S2) + D.fiche(158, 22, 26, 20, D.tete(171, 34, 'renard', 0.3)) + D.fiche(222, 20, 26, 20, D.tete(235, 32, 'chat', 0.3)) + D.fiche(190, 48, 30, 20, x(205, 64, 17, '?')) + t('M171 24L235 22L205 50L171 24', 2, ROUGE) + c(171, 24, 3, ROUGE, S2) + c(235, 22, 3, ROUGE, S2) + c(205, 50, 3, ROUGE, S2)
      + D.a(318, 90, t('M0 0V-26L-16-46', 5, '#37506e') + p('M-34-40L-14-58L2-38L-22-30Z', OR, S2) + e(0, 0, 18, 4, '#37506e', S2)) + livres(270, 90, [[9, 30, '#d8597f'], [8, 26, '#4a8fd6'], [9, 32, '#7a9a3c']]) + r(0, 90, 360, 16, 0, 'url(#eBois)', S2), 'enseigne');
  };
  R.Dessins = D; if (typeof module !== 'undefined') module.exports = D;
})(typeof window !== 'undefined' ? window : globalThis);
