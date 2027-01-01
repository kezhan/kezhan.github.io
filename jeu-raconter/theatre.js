/* À toi de raconter : le petit théâtre, en SVG. Blabla le toucan, la scène vue de la salle, le public vu de la scène (il écoute, retient son souffle, rit, s'étonne, bâille, applaudit), les six chapeaux.
 * Scènes de 360 × 230, le décor continue autour. Les images des numéros sont dans images.js. */
(function (R) {
  'use strict';
  var T = {}, E = T.E = '#2b2540', S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', S2 = ' stroke="' + E + '" stroke-width="2.2" stroke-linejoin="round" stroke-linecap="round"', IM = function () { return (typeof window === 'undefined' ? global : window).ImagesRaconter; };
  function n(v) { return Math.round(v * 10) / 10; }
  var insec = T.insec = function (t) { return String(t).replace(/ ([?!:;»…])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); };
  function p(d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; } function t(d, l, c, o) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + l + '" stroke-linecap="round" stroke-linejoin="round"' + (o || '') + '/>'; }
  function c(x, y, r, f, o) { return '<circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + f + '"' + (o || '') + '/>'; } function e(x, y, a, b, f, o) { return '<ellipse cx="' + n(x) + '" cy="' + n(y) + '" rx="' + n(a) + '" ry="' + n(b) + '" fill="' + f + '"' + (o || '') + '/>'; }
  function r(x, y, l, h, q, f, o) { return '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(l) + '" height="' + n(h) + '" rx="' + q + '" fill="' + f + '"' + (o || '') + '/>'; } function a(x, y, k, s, cl, q) { return '<g transform="translate(' + n(x) + ' ' + n(y) + ')' + (q ? ' rotate(' + q + ')' : '') + ' scale(' + k + ')"><g' + (cl ? ' class="' + cl + '"' : '') + '>' + s + '</g></g>'; }
  function lin(id, u, v, h) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (h ? 1 : 0) + '" y2="' + (h ? 0 : 1) + '"><stop offset="0" stop-color="' + u + '"/><stop offset="1" stop-color="' + v + '"/></linearGradient>'; }
  T.defs = function () {
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('tRideau', '#e0405a', '#8f1733') + lin('tPli', '#7d1029', '#e0405a', 1) + lin('tFond', '#4a2f7d', '#1f1740') + lin('tBois', '#e0a566', '#a8693a') + lin('tSalle', '#2a1c4e', '#120d2b') + lin('tFauteuil', '#d63a52', '#8c1a32') + lin('tBec', '#ffc23c', '#ff7a2e', 1) + lin('tOr', '#ffe08a', '#e0982a')
      + '<radialGradient id="tHalo"><stop offset="0" stop-color="#fff3c4" stop-opacity=".95"/><stop offset=".6" stop-color="#ffe9a0" stop-opacity=".35"/><stop offset="1" stop-color="#ffe9a0" stop-opacity="0"/></radialGradient></defs></svg>';
  };
  T.svg = function (b, s, k, nom) { return '<svg viewBox="' + b + '" class="' + (k || '') + '"' + (nom ? ' role="img" aria-label="' + insec(nom).replace(/"/g, '') + '"' : ' aria-hidden="true"') + ' focusable="false">' + s + '</svg>'; };
  // une image d'un numéro, seule ou posée dans une scène
  T.image = function (i, k) { var v = IM()[i]; return T.svg(v[0], v[1], 'im ' + (k || '')); };
  T.pose = function (i, x, y, l) { var v = IM()[i]; return '<svg x="' + n(x) + '" y="' + n(y) + '" width="' + n(l) + '" height="' + n(l) + '" viewBox="' + v[0] + '" overflow="visible">' + v[1] + '</svg>'; };

  /* ---------- Blabla, le toucan ---------- */
  // h : content, parle (bec ouvert), chut (aile devant le bec), bravo (ailes levées), pense
  function toucan(h) {
    var ouvert = h === 'parle' || h === 'bravo', aile = h === 'bravo';
    return e(0, 64, 40, 6, 'rgba(10,8,30,.35)') + p('M-10 44Q-30 62-22 74L-4 60Z', '#1f2b4a', S) + t('M-8 50V64M10 50V64M-8 64l-7 3M-8 64l6 4M10 64l-6 3M10 64l8 3', 5) + t('M-8 50V64M10 50V64M-8 64l-7 3M-8 64l6 4M10 64l-6 3M10 64l8 3', 2.6, '#5bb8ea')
      + (aile ? p('M-24 8Q-52-10-56-40-34-34-14-12Z', '#2f3f68', S) : '') + p('M-30 10Q-34-52 6-52 34-50 32-20 36 52 2 54-28 52-30 10Z', '#26345a', S) + p('M-2-30Q24-34 26-10 30 30 8 34-14 30-12 0-12-24-2-30Z', '#fff8e8') + p('M-6 30Q8 40 22 26 18 44 6 44-4 42-6 30Z', '#ff6b6b')
      + p('M4-52Q-4-66-14-62M8-52Q8-68 0-72', 'none', ' stroke="#26345a" stroke-width="6" stroke-linecap="round"')
      + (ouvert ? p('M22-20Q48-6 74 4 54 18 22 6Z', '#ff8a3a', S) + p('M24-14Q44-6 60 4 40 6 24 0Z', '#b52f4d') : '') + p('M20-38Q58-50 80-24 86-12 80-4 60-16 22-14Z', 'url(#tBec)', S) + p('M66-32q14 8 14 26-6-4-10-5 2-12-4-21z', '#2b2540') + t('M34-34q14-4 24-1', 2.6, '#fff3c4') + (ouvert ? '' : p('M22-14Q50-16 78-4 54 8 22 0Z', '#ff8a3a', S))
      + c(10, -28, 11, '#5bb8ea', S2) + (h === 'chut' ? t('M4-28q6 6 12 0', 3) : aile ? t('M4-26q6-8 12 0', 3) : c(10, -28, 7, '#fff') + c(h === 'pense' ? 11 : 12, h === 'pense' ? -31 : -28, 4.4, E) + c(13.5, -30, 1.5, '#fff'))
      + (aile ? p('M-20 8Q-6-4 8-10 8 14-10 26Z', '#35487a', S) : h === 'chut' ? p('M-24 6Q4 18 34 4 44-6 40-20 28-10 14-8-6-6-24 6Z', '#35487a', S) : p('M-28-2Q-8-6 0 10-2 34-20 40-32 24-28-2Z', '#35487a', S) + t('M-20 12q8 2 12 8M-20 22q6 2 9 6', 2.2, '#6f86c0'))
      + p('M-10-6l-12-8v18zM-10-6l12-8v18z', '#ffd34d', S2) + c(-10, -5, 4, '#ff7a2e', S2);
  }
  T.toucan = function (h) { return T.svg('-62 -78 152 152', toucan(h || 'content'), 'toucan ' + (h || '')); };

  /* ---------- la scène, vue de la salle ---------- */
  function rideaux(o) {      // o : ouverts de 0 (fermés) à 1
    var l = 178 - 122 * o, i, s = '', g = ''; for (i = 0; i < 6; i++) { g += r(-60 + i * (l + 60) / 6, -320, (l + 60) / 6, 540, 3, 'url(#tPli)'); } s = g + t('M' + n(l) + ' -320V218', 3);
    return '<g class="rg">' + s + '</g><g class="rd" transform="translate(360 0) scale(-1 1)">' + s + '</g>';
  }
  function fronton() { var i, s = p('M-200-60H560V18Q540 40 520 18T480 18 440 18 400 18 360 18 320 18 280 18 240 18 200 18 160 18 120 18 80 18 40 18 0 18-40 18-80 18-120 18-160 18-200 18Z', 'url(#tRideau)', S); s += t('M-200 20Q-180 42-160 20T-120 20-80 20-40 20 0 20 40 20 80 20 120 20 160 20 200 20 240 20 280 20 320 20 360 20 400 20 440 20 480 20 520 20 560 20', 5, '#ffc93c'); for (i = -4; i < 14; i++) s += c(i * 40, 28, 3, '#ffe08a'); return s; }
  T.scene = function (dedans, o) {
    o = o || {}; return r(-300, -320, 960, 760, 0, '#4a2f7d') + r(-300, 0, 960, 440, 0, 'url(#tFond)') + [[60, 60], [118, 92], [300, 66], [250, 104], [180, 58], [20, 110], [340, 118]].map(function (q) { return c(q[0], q[1], 1.8, '#ffe9a0', ' opacity=".7"'); }).join('') + r(-300, 176, 960, 300, 0, 'url(#tBois)') + t('M-300 176H660', 4) + t('M-300 196H660M-300 220H660', 1.6, '#8a5230') + e(180, 190, 140, 22, 'url(#tHalo)') + p('M150-320L40 200H320L210-320Z', '#fff3c4', ' opacity=".10"') + (dedans || '') + '<g class="rideaux' + (o.leve ? ' leve' : '') + '">' + rideaux(1) + '</g><g class="monte">' + fronton() + '</g>';
  };
  // Blabla à gauche, l'image dont il parle à droite, dans une grande bulle ; plus : petites images déjà passées
  T.numero = function (i, h, vues) {
    return T.scene(a(98, 128, 0.88, toucan(h || 'parle'), h === 'bravo' ? 'saute' : 'parle') + '<g class="surgit">' + p('M188 50H284Q298 50 298 64V148Q298 162 284 162H206L176 178 184 160Q174 158 174 148V64Q174 50 188 50Z', '#fffaf0', S) + T.pose(i, 188, 58, 96) + '</g>' + (vues || []).map(function (v, k) { return '<g opacity=".95">' + c(196 + k * 42, 198, 18, '#fffaf0', S2) + T.pose(v, 183 + k * 42, 185, 26) + '</g>'; }).join(''));
  };

  /* ---------- le public, vu de la scène ---------- */
  // une tête et ses épaules, centrée sur le visage. h : attend, ecoute, retient, rit, sourit, etonne, baille, bravo
  function traits(h, o) {
    var y = o.y || -2, d = o.d || 10, b = o.b || 14, s = '';
    if (h === 'rit' || h === 'bravo') s += t('M' + (-d - 5) + ' ' + (y + 1) + 'q5-8 10 0M' + (d - 5) + ' ' + (y + 1) + 'q5-8 10 0', 2.8); else if (h === 'baille') s += t('M' + (-d - 5) + ' ' + y + 'h10M' + (d - 5) + ' ' + y + 'h10', 2.8); else { var g = h === 'retient' || h === 'etonne' ? 6 : h === 'ecoute' ? 5 : 3.2; s += (g > 4 ? c(-d, y, g, '#fff', S2) + c(d, y, g, '#fff', S2) : '') + c(-d, y, Math.min(3.2, g), E) + c(d, y, Math.min(3.2, g), E); }
    if (h === 'retient') s += c(-d - 7, b - 2, 7.5, o.joue, S2) + c(d + 7, b - 2, 7.5, o.joue, S2) + t('M-3.500 ' + b + 'q3.500-3 7 0', 2.8) + t('M' + (-d - 5) + ' ' + (y - 10) + 'q5-4 9-1M' + (d - 4) + ' ' + (y - 11) + 'q5-3 9 1', 2.4); else s += e(-d - 6, b - 6, 4.500, 3, '#ff8a80', ' opacity=".6"') + e(d + 6, b - 6, 4.500, 3, '#ff8a80', ' opacity=".6"')
      + (h === 'rit' || h === 'bravo' ? p('M-10 ' + (b - 5) + 'H10Q9 ' + (b + 11) + ' 0 ' + (b + 11) + 'T-10 ' + (b - 5) + 'Z', '#a2283a', S2) + e(0, b + 6, 5, 3, '#ff8a80') : h === 'etonne' ? e(0, b + 1, 5, 7, '#a2283a', S2) : h === 'baille' ? e(0, b + 1, 8, 9, '#7c1f33', S2) : h === 'sourit' ? t('M-8 ' + (b - 3) + 'q8 9 16 0', 2.8) : h === 'ecoute' ? e(0, b, 3, 2.6, '#a2283a', S2) : t('M-5 ' + b + 'q5 3 10 0', 2.8));
    return s;
  }
  var GENS = [
    { nom: 'fille', pull: '#ffb629', main: '#c98a5b', joue: '#dba077', o: {}, f: function () { return c(-26, -14, 11, '#2b1d30', S2) + c(26, -14, 11, '#2b1d30', S2) + c(0, 0, 26, '#c98a5b', S) + p('M-26 0Q-30-32 0-32T26 0Q18-14 0-16-18-14-26 0Z', '#2b1d30', S2) + c(-24, -9, 3.5, '#ff6b6b') + c(24, -9, 3.5, '#ff6b6b'); } },
    { nom: 'mamie', pull: '#8d6fd0', main: '#f6d3b0', joue: '#ffdfc0', o: { d: 10 }, f: function () { return c(0, -36, 11, '#e3e6ee', S2) + c(0, 0, 27, '#f6d3b0', S) + p('M-27 2Q-36-32 0-33T27 2Q22-16 2-17-16-14-27 2Z', '#e3e6ee', S2) + c(-10, -2, 9.5, 'none', ' stroke="#8a4f8f" stroke-width="2.2"') + c(10, -2, 9.5, 'none', ' stroke="#8a4f8f" stroke-width="2.2"') + t('M-1-2h2', 2.2, '#8a4f8f'); } },
    { nom: 'nounours', pull: '', main: '#c08a50', joue: '#dcae78', o: { y: -5, d: 11, b: 14 }, f: function () { return c(-21, -22, 10, '#c08a50', S) + c(21, -22, 10, '#c08a50', S) + c(-21, -22, 5, '#f0cf9f') + c(21, -22, 5, '#f0cf9f') + c(0, 0, 28, '#c08a50', S) + e(0, 11, 15, 12, '#f0cf9f') + e(0, 3, 4.500, 3.400, E); } },
    { nom: 'papa', pull: '#2f9e8f', main: '#f0bd94', joue: '#ffd2ae', o: {}, f: function () { return c(-27, 1, 5, '#f0bd94', S2) + c(27, 1, 5, '#f0bd94', S2) + p('M-26-4Q-26-30 0-30T26-4V8Q24 30 0 30T-26 8Z', '#f0bd94', S) + p('M-26-2Q-34-36 4-37 34-36 26-2 22-16 14-19-10-12-26-2Z', '#7a4324', S2) + p('M-26 6Q-22 32 0 32T26 6Q20 14 12 8 0 4-12 8-20 14-26 6Z', '#7a4324'); } },
    { nom: 'chat', pull: '', main: '#8d97b5', joue: '#b6bfd6', o: { d: 11, b: 14 }, f: function () { return p('M-26-6L-24-36-8-24H8L24-36 26-6Q28 26 0 26T-26-6Z', '#8d97b5', S) + p('M-20-26l1 9 7-5zM20-26l-1 9-7-5z', '#ffb3c0') + t('M-4-22v8M4-22v8M0-23v7', 2.600, '#5f6a8c') + e(0, 12, 12, 9, '#eef1f8') + p('M-4 4h8l-4 5z', '#ff8a9a') + t('M-20 10l-14-3M-20 14l-14 2M20 10l14-3M20 14l14 2', 1.800); } }
  ];
  function personne(i, h) {
    var g = GENS[i], levee = h === 'bravo' || h === 'rit' && i % 2 === 0, col = g.pull || g.main; return p('M-34 74Q-34 32 0 30T34 74Z', col, S) + g.f() + traits(h, { y: g.o.y, d: g.o.d, b: g.o.b, joue: g.joue })
      + (h === 'bravo' ? t('M-28 62Q-34 44-10 40M28 62Q34 44 10 40', 12) + t('M-28 62Q-34 44-10 40M28 62Q34 44 10 40', 7, col) + c(-6, 40, 7, g.main, S2) + c(6, 40, 7, g.main, S2) : h === 'baille' ? c(12, 24, 7, g.main, S2) : levee ? t('M-26 58Q-20 44-6 48', 12) + t('M-26 58Q-20 44-6 48', 7, col) + c(-4, 48, 6, g.main, S2) : '');
  }
  // un balcon, quand l'écran est assez haut pour le montrer
  function balcon() { var i, s = ''; for (i = 0; i < 9; i++) s += a(i * 45, -44, 0.6, p('M-30 60Q-30 20 0 20T30 60Z', '#4a3782') + c(0, 0, 21, '#4a3782')); s += p('M-300-26H660V-2Q640 14 600 14H-240Q-280 14-300-2Z', 'url(#tRideau)', S) + t('M-300-26H660', 5, '#ffc93c'); for (i = 0; i < 9; i++) s += t('M' + (i * 45 - 14) + '-12q14 18 28 0', 3, '#ffc93c'); return s; }
  // le public : une humeur pour tous. bord : ce qu'on voit de la scène, en bas
  T.salle = function (h, plus) {
    var i, s = r(-300, -320, 960, 760, 0, '#2a1c4e') + r(-300, 0, 960, 440, 0, 'url(#tSalle)') + '<g class="balcon">' + balcon() + '</g><g class="monte">' + [40, 130, 230, 320].map(function (x) { return c(x, 12, 26, 'url(#tHalo)', ' opacity=".5"') + p('M' + (x - 8) + ' 4h16l-4 14h-8z', 'url(#tOr)', S2); }).join('') + '</g>' + p('M-300 78H660V84H-300Z', '#d9a13a', ' opacity=".5"');
    for (i = 0; i < 13; i++) s += a(-90 + i * 45, 92, 0.62, p('M-30 60Q-30 20 0 20T30 60Z', '#3a2a66') + c(0, 0, 21, '#3a2a66'), 'fond');
    for (i = -3; i < 9; i++) s += p('M' + (i * 72 - 34) + ' 240V126q0-22 34-22t34 22V240Z', 'url(#tFauteuil)', S);
    for (i = 0; i < 5; i++) s += a(36 + i * 72, 128 + (i % 2 ? -4 : 0), 0.98, '<g class="tete t' + i + '">' + personne(i, h) + '</g>', 'gens ' + h);
    return s + r(-300, 206, 960, 240, 0, 'url(#tBois)', S) + t('M-300 214H660', 3, '#ffe08a') + (h === 'rit' ? [[70, 62, 'ha !', -12], [176, 46, 'ha ha !', 4], [292, 58, 'hi hi !', 12]] : h === 'etonne' ? [[92, 58, 'oh !', -8], [262, 52, 'ooh !', 8]] : []).map(function (q) { return '<text class="rire" x="' + q[0] + '" y="' + q[1] + '" font-size="21" text-anchor="middle" fill="#ffe08a" stroke="' + E + '" stroke-width="5" paint-order="stroke" transform="rotate(' + q[3] + ' ' + q[0] + ' ' + q[1] + ')">' + insec(q[2]) + '</text>'; }).join('') + (plus || '');
  };
  T.visage = function (h) { return T.svg('-42 -46 84 92', personne(0, h), 'visage'); };
  // l'air retenu : un ballon qui gonfle au-dessus de la scène ; k de 0 à 1
  T.souffle = function (k, bon) { var q = 9 + 21 * k; return '<g class="souffle" transform="translate(0 -128)">' + t('M180 214Q' + n(174 + 6 * k) + ' 208 180 ' + n(206 - 4 * k), 3) + e(180, 206 - 4 * k - q * 1.05, q, q * 1.1, bon ? '#ffd34d' : '#8ed0f5', S) + e(180 - q * 0.35, 200 - 4 * k - q * 1.4, q * 0.2, q * 0.32, '#fff', ' opacity=".8"') + '</g>'; };

  /* ---------- la voix qui monte : des perles sur un fil ---------- */
  // où écrire chaque morceau : au plus près de sa perle, sans passer sur une perle, sur l'image ni sur un autre morceau
  function placer(mots, P, image) {
    var pris = P.map(function (q) { return [q[0] - 19, q[1] - 19, q[0] + 19, q[1] + 19]; }), l = []; if (image) pris.push([298, 144, 354, 200]);
    mots.forEach(function (m, j) {
      var q = P[j], w = m.length * 4 + 2, mieux = null;
      [-27, 37, -44, 54, -61, 71, -78, -95].forEach(function (dy, r) { [0, 16, -16, 40, -40, 70, -70, 100, -100].forEach(function (dx) {
        var x = Math.max(6 + w, Math.min(354 - w, q[0] + dx)), y = q[1] + dy; if (y < 18 || y > 212) return;
        var b = [x - w, y - 14, x + w, y + 5], cout = Math.abs(dy - 5) + Math.abs(x - q[0]) * 0.6 + ((r % 2 === 0) === (j % 2 === 0) ? 0 : 6);
        pris.forEach(function (p) { var L = Math.min(b[2], p[2]) - Math.max(b[0], p[0]), H = Math.min(b[3], p[3]) - Math.max(b[1], p[1]); if (L > 0 && H > 0) cout += 1000 + L * H; });
        if (!mieux || cout < mieux.cout) mieux = { x: x, y: y, cout: cout, b: b };
      }); });
      pris.push(mieux.b); l.push(mieux);
    });
    return l;
  }
  T.placer = placer;
  T.perles = function (mots, fait, image, lg) {
    lg = lg ? ' lang="' + lg.slice(0, 2) + '"' : '';
    var k = mots.length, s = '', x0 = 34, pas = k > 1 ? (image ? 232 : 292) / (k - 1) : 0, i, P = []; for (i = 0; i < k; i++) P.push([x0 + i * pas, 168 - 88 * Math.pow(k > 1 ? i / (k - 1) : 1, 1.35)]);
    s += t('M' + P.map(function (q) { return n(q[0]) + ' ' + n(q[1]); }).join('L') + (image ? 'M' + n(P[k - 1][0] + 20) + ' ' + n(P[k - 1][1]) + 'Q326 84 326 150' : ''), 6, '#ffe08a', ' stroke-dasharray="1 11"');
    var textes = '', place = placer(mots, P, image);
    P.forEach(function (q, j) { var o = place[j]; s += '<g' + lg + ' data-p="' + j + '" role="button" tabindex="' + (j === fait ? 0 : -1) + '" aria-label="' + insec(mots[j]).replace(/"/g, '') + '">' + c(q[0], q[1], 26, 'transparent') + c(q[0], q[1], 18, j < fait ? '#ffd34d' : j === fait ? '#fff' : '#8d7fc0', S) + (j < fait ? t('M' + n(q[0] - 7) + ' ' + n(q[1]) + 'l5 6 9-11', 3.6) : j === fait ? '<circle class="appel" cx="' + n(q[0]) + '" cy="' + n(q[1]) + '" r="23" fill="none" stroke="#ffd34d" stroke-width="4"/>' : '') + '</g>'; textes += '<text' + lg + ' x="' + n(o.x) + '" y="' + n(o.y) + '" font-size="15" text-anchor="middle" fill="#fff" stroke="' + E + '" stroke-width="4" paint-order="stroke">' + insec(mots[j]) + '</text>'; });
    if (image) s += '<g data-p="' + k + '" role="button" tabindex="' + (k === fait ? 0 : -1) + '" aria-label="La chute">' + c(326, 172, 27, k < fait ? '#ffd34d' : '#fffaf0', S) + T.pose(image, 306, 152, 40) + (k === fait ? '<circle class="appel" cx="326" cy="172" r="32" fill="none" stroke="#ffd34d" stroke-width="4"/>' : '') + '</g>';
    s += textes;
    return r(-300, -320, 960, 760, 0, '#4a2f7d') + r(-300, 0, 960, 440, 0, 'url(#tFond)') + e(180, 220, 260, 40, 'url(#tHalo)', ' opacity=".5"') + '<g class="centre">' + s + '</g>';
  };
  // trois cadres sur la scène, pour ranger l'histoire ou s'en souvenir. vus : combien sont montrés ; touche : 1 si on peut les toucher ; faits : combien sont dits
  T.trois = function (ims, vus, faits, touche) {
    return T.scene([0, 1, 2].slice(0, ims.length).map(function (k) { var l = 74, x = 180 + (k - (ims.length - 1) / 2) * 84 - l / 2, y = 74, la = k < vus; return '<g' + (touche ? ' data-p="' + k + '" role="button" tabindex="0" aria-label="Image ' + (k + 1) + '"' : '') + '>' + r(x, y, l, 84, 12, la ? '#fffaf0' : 'rgba(255,250,240,.22)', k < faits ? ' stroke="#ffb629" stroke-width="5"' : la ? S : ' stroke="#fff3c4" stroke-width="3" stroke-dasharray="7 7"') + (la ? '<g class="surgit">' + T.pose(ims[k], x + 7, y + 6, 60) + '</g>' : '') + c(x + l / 2, y + 84, 11, k < faits ? '#ffd34d' : '#fff', S2) + (k < faits ? t('M' + n(x + l / 2 - 5) + ' ' + (y + 84) + 'l4 4 7-8', 3) : '<text x="' + n(x + l / 2) + '" y="' + (y + 89.500) + '" font-size="15" text-anchor="middle" fill="' + E + '">' + (k + 1) + '</text>') + (touche && k === faits ? '<rect class="appel" x="' + n(x - 6) + '" y="' + (y - 6) + '" width="' + (l + 12) + '" height="96" rx="17" fill="none" stroke="#ffd34d" stroke-width="4"/>' : '') + '</g>'; }).join(''));
  };
  // un chapeau sur la scène, d'où sort l'image du numéro
  T.tirage = function (g, i) { return T.scene(a(82, 142, 0.7, toucan('bravo'), 'parle') + '<g class="surgit">' + c(216, 86, 50, 'url(#tHalo)') + r(172, 40, 88, 88, 14, '#fffaf0', S) + T.pose(i, 181, 48, 70) + '</g>' + a(170, 112, 0.92, CH[g]())); };
  // trois coureurs pour le virelangue : la tortue, le chat, le lapin… et la fusée n'est pas invitée
  T.course = function (rang) { return r(-300, -320, 960, 760, 0, '#4a2f7d') + r(-300, 0, 960, 440, 0, 'url(#tFond)') + r(-300, 170, 960, 300, 0, 'url(#tBois)', S) + ['tortue', 'chat', 'courir'].map(function (i, k) { var x = 62 + k * 118; return (k === rang ? c(x, 112, 66, 'url(#tHalo)') : '') + '<g' + (k > rang ? ' opacity=".35"' : '') + (k === rang ? ' class="saute"' : '') + '>' + T.pose(i, x - 42, 84, 84) + '</g>' + (k < rang ? c(x + 34, 78, 13, '#5cbf5a', S2) + t('M' + (x + 28) + ' 78l5 5 8-10', 3.4, '#fff') : ''); }).join('') + ['Tout doux', 'Normal', 'Très vite'].map(function (m, k) { return '<text x="' + (62 + k * 118) + '" y="202" font-size="19" text-anchor="middle" fill="' + E + '">' + m + '</text>'; }).join(''); };

  /* ---------- les six chapeaux ---------- */
  var CH = {
    blague: function () { return e(50, 76, 40, 10, '#c22f4e', S) + p('M20 74Q22 20 50 16T80 74Q50 86 20 74Z', '#ef5a6b', S) + p('M28 38Q50 50 72 38M22 58Q50 72 78 58', 'none', ' stroke="#ffd34d" stroke-width="6"') + c(50, 14, 10, '#ffd34d', S) + c(50, 60, 0.1, E); },
    devinette: function () { return e(50, 78, 42, 9, '#4b3fa0', S) + p('M14 78L50 6 86 78Q50 92 14 78Z', '#6f5fd0', S) + '<text x="51" y="68" font-size="38" font-weight="800" text-anchor="middle" fill="#ffe08a" stroke="none">?</text>' + c(36, 74, 3, '#ffe08a') + c(68, 66, 2.6, '#ffe08a') + c(50, 8, 5, '#ffe08a', S2); },
    vrai: function () { return e(50, 74, 44, 13, '#b98a4e', S) + p('M22 70Q22 24 50 24T78 70Q50 82 22 70Z', '#d9ab6a', S) + p('M22 62Q50 76 78 62V70Q50 84 22 70Z', '#6b4a30', S2) + c(74, 34, 14, '#d8f1ff', S) + t('M84 44l10 12', 7) + t('M84 44l10 12', 3.4, '#d9a13a') + t('M68 32q2-6 8-6', 2.6, '#fff'); },
    virelangue: function () { return e(50, 78, 38, 9, '#1f7f78', S) + p('M24 76Q20 60 34 54 24 40 42 36 38 20 58 16 74 14 70 28 82 34 70 44 84 52 72 60 82 70 76 76 50 86 24 76Z', '#36b3a6', S) + t('M34 54Q56 62 72 50M42 36Q58 44 70 32M30 66q24 10 44-2', 3.4, '#bff0e6'); },
    tour: function () { return e(50, 80, 42, 10, '#23203a', S) + p('M26 78L22 24H78L74 78Q50 88 26 78Z', '#38345c', S) + e(50, 24, 28, 7, '#15122a', S) + p('M25 62L24.500 52Q50 62 75.500 52L75 62Q50 72 25 62Z', '#ef5a6b', S2) + p('M44 20Q36-4 42-6T50 18Q50-8 58-6T56 20Z', '#fff', S2) + p('M45 12q-3-10-2-12M54 12q3-10 2-12', 'none', ' stroke="#ffb3c0" stroke-width="3"') + c(47, 20, 1.6, E) + c(54, 20, 1.6, E); },
    appris: function () { return p('M8 42L50 24 92 42 50 60Z', '#3f78cf', S) + p('M26 52V72Q50 86 74 72V52L50 62Z', '#5a95e6', S) + t('M50 42L82 50V70', 3.4, '#ffd34d') + p('M78 68h8l3 16h-14z', '#ffd34d', S2) + '<path d="M50 4l4 8 9 1-7 6 2 9-8-5-8 5 2-9-7-6 9-1z" fill="#ffd34d"' + S2 + '/>'; }
  };
  T.chapeau = function (g) { return T.svg('-4 -10 108 108', CH[g](), 'chapeau'); };
  T.TONS = { blague: '#d6364f', devinette: '#5a4bbd', vrai: '#a8692a', virelangue: '#1f8a80', tour: '#38345c', appris: '#2f68bd' };
  T.enseigne = function () { return T.svg('0 0 360 150', '<g transform="translate(0 -44)">' + T.scene(a(180, 132, 0.86, toucan('bravo'), 'parle') + a(66, 154, 0.5, CH.blague()) + a(246, 154, 0.5, CH.tour())) + '</g>', 'enseigne'); };
  if (typeof module !== 'undefined') module.exports = T; else R.Theatre = T;
})(this);
