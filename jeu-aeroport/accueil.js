/* L'accueil de l'aéroport : six heures et demie, le soleil se lève au bout de la piste. L'avion est au parking, la soute se charge, la montgolfière se gonfle dans l'air calme du matin.
 * Lumière : contre-jour rose et or, longues ombres vers nous, les feux de piste encore allumés. Comme dans tout le jeu, des aplats sans contour. Tout se touche. */
window.AccueilAeroport = function (jeu) {
  'use strict';
  var D = window.Dessins, C = D.C, O = Lieu.outils(C.encre), p = O.p, l = O.l, el = O.el, pose = O.pose, t = O.t;
  function r(x, y, w, h, f, rx) { return O.r(x, y, w, h, f, rx, 0); }
  function c(x, y, k, f) { return O.c(x, y, k, f, 0); }
  function a(d, f) { return p(d, f, 0); }
  // les départs : heure, destination, vol, porte, remarque, comme sur un vrai tableau, dans l'ordre des heures
  var DEPARTS = [['06:40', 'Lisbonne', 'PP 204', 'B12', 'Embarquement', '#7be08f'], ['06:55', 'Dakar', 'PP 518', 'A4', 'À l’heure', '#ffffff'], ['07:10', 'Montréal', 'PP 731', 'C7', 'Retardé 07:35', '#ff9d8f'], ['07:25', 'Marrakech', 'PP 306', 'B9', 'À l’heure', '#ffffff']];
  function tableau(w, h, court) {
    var n = court ? 3 : 4, li = (h - 30) / n, s = r(0, 0, w, h, '#16283c', 7) + r(4, 4, w - 8, 20, '#22405e', 4) + a('M12 18l11 -5 -2 -5 3 -1 5 5 7 -3q4 -1 3 2l-24 10z', '#ffc93c') + t(46, 19, 14, 'Départs', '#ffc93c', 'start') + t(w - 10, 19, 14, '06:30', '#fff', 'end'), col = court ? [8, 50, 0, w - 78, w - 8] : [10, 58, w * 0.42, w * 0.57, w - 10];
    DEPARTS.slice(0, n).forEach(function (d, i) {
      var y = 28 + i * li; s += '<g class="volet v' + i + '">' + r(5, y, w - 10, li - 3, i % 2 ? '#1d3450' : '#1a2f48', 3) + t(col[0], y + li * 0.64, 13.5, d[0], '#ffc93c', 'start') + t(col[1], y + li * 0.64, 13.5, d[1], '#fff', 'start') + (court ? t(w - 10, y + li * 0.64, 13.5, d[3], '#ffc93c', 'end') : t(col[2], y + li * 0.64, 12, d[2], '#b9cfe4', 'start') + t(col[3], y + li * 0.64, 13.5, d[3], '#ffc93c', 'start') + t(col[4], y + li * 0.64, 12.5, d[4], d[5], 'end')) + '</g>';
    });
    return s;
  }
  // l'avion, de profil, le nez à droite : 470 × 180
  function avion() {
    var s = '', i;
    s += a('M300 96L214 26h26l118 66z', '#c9b4c4') + a('M26 74L4 6h42l52 62z', '#e8574a') + a('M20 58l-9 -28h40l24 28z', '#ffc93c');
    s += a('M8 74Q60 58 120 58H372Q430 60 456 92Q462 104 440 112Q420 120 380 120H110Q50 114 8 74z', '#fff6ee') + a('M52 104Q200 112 452 96Q458 104 440 112Q420 120 380 120H110Q76 116 52 104z', '#e8574a') + a('M8 74Q28 92 52 104Q200 112 452 97L454 92Q220 104 40 84z', '#ffc93c');
    s += a('M412 72Q432 76 444 88H416Q410 80 412 72z', '#22364d') + a('M418 76q12 3 18 9h-15z', '#8fd0f5');
    for (i = 0; i < 13; i++) if (i !== 6) s += r(118 + i * 19, 73, 9, 13, i % 4 === 1 ? '#8fb3d0' : '#ffd27a', 4.5);
    s += r(376, 68, 22, 40, '#ffe2a0', 4) + '<path d="M376 72q0 -4 4 -4h14q4 0 4 4v36h-22z" fill="none" stroke="#b9a5b5" stroke-width="2.500"/>';
    s += a('M286 100L176 146h40l126 -42z', '#dcc9d6') + a('M286 100L176 146h12l112 -44z', '#fff6ee') + r(214, 128, 58, 26, '#e8574a', 13) + '<ellipse cx="270" cy="141" rx="6" ry="12" fill="#22364d"/>';
    [[214, 164], [234, 164], [400, 166]].forEach(function (q) { s += l('M' + q[0] + ' 118V' + (q[1] - 6), '#7b8a9c', 5) + c(q[0], q[1], 10, '#22364d') + c(q[0], q[1], 4, '#9aa9b8'); });
    return s + '<circle class="feu" cx="452" cy="94" r="4" fill="#ff5a4a"/><circle class="feu" cx="8" cy="8" r="4" fill="#ff5a4a"/>';
  }
  function escalier() { return a('M0 0h20l40 74H44L14 22H0z', '#5d6f86') + l('M12 0L54 74M2 -20L58 52', '#dfe7ee', 4) + l('M16 20h12M25 36h12M33 52h12', '#dfe7ee', 3) + l('M10 -8v20M30 18v20M50 44v20', '#dfe7ee', 3) + r(36, 74, 26, 6, '#22364d', 3); }
  // la tour de contrôle : 150 × 330 ; quelqu'un veille derrière la vitre
  function tour() {
    return a('M56 326L62 118H92L98 326z', '#fff1e2') + a('M80 326L78 118H92L98 326z', '#e6c5c1') + [150, 196, 242].map(function (y) { return r(70, y, 13, 22, '#8a6f96', 6); }).join('') + r(66, 286, 22, 40, '#7a5f8a', 3) +
      a('M46 118L36 104H118L108 118z', '#b93c33') + a('M36 104L22 58H132L118 104z', '#ffdf9a') + a('M22 58H132L127 74H27z', '#fff3cf') + pose(52, 58, 0.48, D.o.hibou) + a('M36 104l-3 -10H121l-3 10z', '#22364d') + l('M55 58L62 104M99 58L92 104M22 58L36 104M132 58L118 104', '#22364d', 3.6) + r(14, 48, 126, 12, '#e8574a', 5) + a('M50 48q27 -18 54 0z', '#b93c33') + l('M77 38V8M65 20h24', '#22364d', 3.6) + '<circle class="feu" cx="77" cy="8" r="6" fill="#ff5a4a"/>';
  }
  function chariot() {
    return r(6, 58, 128, 12, '#e8574a', 4) + l('M8 58V22M132 58V22M4 22H136', '#6b7c8f', 4) + pose(16, 20, 0.4, D.o.valise) + '<g class="saut">' + r(56, 30, 34, 28, '#ffc93c', 5) + l('M67 30v-6h12v6', '#b07c12', 3.4) + l('M66 30v28M80 30v28', '#e0a21c', 3) + '</g>' + r(94, 38, 30, 20, '#58b368', 5) + l('M103 38v-5h12v5', '#3b8f4d', 3) + c(28, 76, 9, '#22364d') + c(112, 76, 9, '#22364d') + c(28, 76, 3.500, '#9aa9b8') + c(112, 76, 3.500, '#9aa9b8') + l('M134 64h22', '#22364d', 4);
  }
  // Pilou guide l'avion au sol avec ses deux bâtons lumineux
  function guide(h) {
    var svg = D.pilou(h).replace(/^<svg[^>]*>|<\/svg>$/g, '');
    return svg + (h === 'joie' ? '<g class="baton g">' + baton(11, 26, -24) + '</g><g class="baton d">' + baton(89, 26, 24) + '</g>' : baton(13, 79, -160) + baton(87, 79, 160));
  }
  function baton(x, y, o) { return '<g transform="rotate(' + o + ' ' + x + ' ' + y + ')">' + r(x - 6, y - 34, 12, 30, '#ffb347', 6).replace('/>', ' opacity=".35"/>') + r(x - 3.5, y - 32, 7, 26, '#ff7a2f', 3.5) + r(x - 2.6, y - 7, 5.2, 13, '#22364d', 2.6) + '</g>'; }

  function dessine(T) {
    var W = T.W, H = T.H, f = '', o = [], places, P, i;
    if (T.debout) {
      var z = H / 711, haut = 56 * T.px, u = W / 400, bas = H - 72 * T.px;
      P = { hor: 322 * z, aero: [W * 0.27, 226 * z, W * 0.5, 100 * z], ballon: [4, 128 * z, 152 * Math.min(z, 1.15)], tour: [W - 122 * u, 112 * z, 250 * z], avion: [W * 0.04, 318 * z, 330 * u], pilou: [W / 2 - 62, 400 * z - 8, 104 * Math.min(z, 1.2)], bag: null };
      places = { '.titre': [6, haut, W - 12, 50], '#age4': [4, 470 * z, W / 2 - 7, bas - 470 * z], '#age7': [W / 2 + 3, 470 * z, W / 2 - 7, bas - 470 * z] };
    } else {
      P = { hor: 338, aero: [W * 0.5 - Math.min(400, W * 0.42) / 2 - 10, 172, Math.min(400, W * 0.42), 170], ballon: [W > 950 ? 46 : 14, 104, 250], tour: [W - (W > 950 ? 230 : 184), 84, 340], avion: [W * 0.5 - (W > 950 ? 250 : 200), 316, W > 950 ? 470 : 390], pilou: [W / 2 - 74, 424, 160], bag: [W * 0.5 - (W > 950 ? 360 : 226), W > 950 ? 404 : 424, W > 950 ? 118 : 90] };
      places = { '.titre': [150 * T.px, 6, W - 300 * T.px, 70], '#age4': [10, 300, W * 0.5 - 100, 290], '#age7': [W * 0.5 + 90, 300, W * 0.5 - 100, 290] };
    }
    var hz = P.hor, sx = T.debout ? W * 0.13 : W * 0.705, sr = T.debout ? 40 : 66;
    f += '<defs>' + O.degrade('aurore', [[0, '#4f7fb8'], [0.4, '#b9a6cc'], [0.7, '#ff9f8c'], [1, '#ffd587']]) + O.degrade('tarmac', [[0, '#b0808c'], [0.25, '#7f6a86'], [1, '#4b4a68']]) + O.degrade('verre', [[0, '#7f9fc4'], [0.6, '#ffb49a'], [1, '#ffd9a0']]) + '<radialGradient id="soleilA"><stop offset="0" stop-color="#fff4c8" stop-opacity=".95"/><stop offset=".35" stop-color="#ffd98c" stop-opacity=".55"/><stop offset="1" stop-color="#ffc07a" stop-opacity="0"/></radialGradient></defs>';
    f += r(0, 0, W, hz + 2, 'url(#aurore)') + c(sx, hz - 30, sr * 3.1, 'url(#soleilA)') + c(sx, hz - 34, sr, '#fff0b8');
    // des nuages en longues bandes, éclairés par-dessous
    [[0.02, 0.3, 190], [0.2, 0.46, 150], [0.62, 0.36, 220], [0.8, 0.56, 170], [0.36, 0.24, 130]].forEach(function (q) { var x = W * q[0], y = hz * q[1], w = q[2]; f += '<g opacity=".8">' + r(x, y, w, 13, '#f3c4cf', 7) + r(x + w * 0.2, y - 8, w * 0.5, 14, '#f3c4cf', 7) + r(x + 8, y + 9, w - 20, 4, '#ffe2b0', 2) + '</g>'; });
    f += a('M0 ' + hz + 'V' + (hz - 34) + 'Q' + W * 0.16 + ' ' + (hz - 66) + ' ' + W * 0.34 + ' ' + (hz - 22) + 'T' + W * 0.66 + ' ' + (hz - 18) + 'Q' + W * 0.84 + ' ' + (hz - 60) + ' ' + W + ' ' + (hz - 30) + 'V' + hz + 'z', '#a5789a');
    // l'aérogare : une grande vitre où le ciel se reflète, et le tableau des départs
    var q = P.aero, X;
    f += a('M' + (q[0] - 14) + ' ' + (q[1] - 2) + 'Q' + (q[0] + q[2] / 2) + ' ' + (q[1] - 34) + ' ' + (q[0] + q[2] + 14) + ' ' + (q[1] - 2) + 'v14h-' + (q[2] + 28) + 'z', '#fff1e2') + r(q[0], q[1] + 8, q[2], hz - q[1] - 8, 'url(#verre)');
    for (X = q[0]; X <= q[0] + q[2]; X += q[2] / 8) f += r(X - 1.5, q[1] + 8, 3, hz - q[1] - 8, '#8b6f94');
    // le tarmac : l'herbe, la ligne jaune du roulage, les feux bleus, le reflet du soleil
    f += r(-5, hz, W + 10, H - hz + 5, 'url(#tarmac)') + r(-5, hz - 2, W + 10, 12, '#8f9a68') + '<path d="M' + (sx - 26) + ' ' + (hz + 10) + 'h52L' + (sx + 120) + ' ' + H + 'H' + (sx - 120) + 'z" fill="#ffc98a" opacity=".22"/>';
    f += '<path d="M' + W * 0.5 + ' ' + (hz + 10) + 'Q' + W * 0.5 + ' ' + (hz + 90) + ' ' + W * 0.32 + ' ' + H + '" fill="none" stroke="#ffc93c" stroke-width="6" opacity=".85"/>' + a('M' + -5 + ' ' + H + 'V' + (hz + 150) + 'Q' + W * 0.12 + ' ' + (hz + 120) + ' ' + W * 0.24 + ' ' + H + 'z', '#7c8c5e') + a('M' + (W + 5) + ' ' + H + 'V' + (hz + 140) + 'Q' + W * 0.86 + ' ' + (hz + 120) + ' ' + W * 0.74 + ' ' + H + 'z', '#7c8c5e');
    [[0.03, 26], [0.12, 60], [0.9, 48], [0.97, 22], [0.06, 110], [0.94, 100]].forEach(function (b) { var x = W * b[0], y = hz + b[1]; f += c(x, y - 5, 8 + b[1] / 12, '#6fb4ff').replace('/>', ' opacity=".28"/>') + r(x - 2, y - 5, 4, 7, '#22364d') + c(x, y - 6, 3 + b[1] / 40, '#a9d4ff'); });

    // un avion décolle, au loin, vers la droite
    var e = T.debout ? 74 : 110; o.push({ n: 'decolle', x: W * 0.56, y: T.debout ? 120 * z : 96, w: e, h: e * 0.8, vb: '0 14 100 80', c: 'decolle', s: '<g transform="rotate(-14 50 50)">' + D.o.avion + '</g>' });
    [[0.3, 0.32, 0], [0.36, 0.27, 1]].forEach(function (b) { o.push({ n: 'oiseau', x: W * b[0], y: hz * b[1] + (T.debout ? 30 : 0), w: 34, h: 34, c: 'oiseau', st: 'animation-delay:-' + b[2] * 3 + 's', s: '<g class="aile">' + D.o.mouette + '</g>' }); });
    var tw = q[2] * (T.debout ? 0.98 : 0.92), tH = T.debout ? 86 * Math.min(z, 1.1) : 120; o.push({ n: 'tableau', x: q[0] + (q[2] - tw) / 2, y: q[1] + (T.debout ? 2 : 14), w: tw, h: tH, vb: '0 0 ' + (T.debout ? 200 : 400) + ' ' + (T.debout ? tH * 200 / tw : tH * 400 / tw), s: tableau(T.debout ? 200 : 400, T.debout ? tH * 200 / tw : tH * 400 / tw, T.debout) });
    q = P.tour; o.push({ n: 'tour', x: q[0], y: q[1], w: q[2] * 150 / 330, h: q[2], vb: '0 0 150 330', s: '<path d="M56 324L98 324L190 420H130z" fill="#2e2c48" opacity=".22"/><g class="faisceau"><path d="M77 8L-190 -44V44z" fill="#fff3c0" opacity=".45"/></g>' + tour() });
    q = P.ballon; o.push({ n: 'ballon', x: q[0], y: q[1], w: q[2] * 0.96, h: q[2], vb: '2 0 96 104', c: 'flotte', s: '<circle class="flamme" cx="50" cy="60" r="34" fill="#ffe9a0"/>' + D.o.montgolfiere + '<path class="flamme2" d="M50 74q-6 8 0 13q6 -5 0 -13z" fill="#fff2a8"/>' });
    q = P.avion; var ea = q[2] / 470; o.push({ n: 'avion', x: q[0], y: q[1], w: q[2], h: 180 * ea, vb: '0 0 470 180', s: '<ellipse cx="240" cy="176" rx="220" ry="13" fill="#2e2c48" opacity=".3"/><g class="tremble">' + avion() + '</g><g transform="translate(378 106) scale(.86)">' + escalier() + '</g>' });
    // la soute : une valise monte sur le tapis, sans fin
    o.push({ x: q[0] + 128 * ea, y: q[1] + 106 * ea, w: 76 * ea, h: 72 * ea, vb: '0 0 76 72', s: l('M4 62L66 12', '#3d4a63', 9) + l('M4 59L66 9', '#9aa9b8', 3) + r(0, 60, 40, 8, '#ffc93c', 3) + c(8, 69, 5, '#22364d') + c(32, 69, 5, '#22364d') });
    [0, 1].forEach(function (n) { o.push({ x: q[0] + 122 * ea, y: q[1] + 138 * ea, w: 22 * ea, h: 22 * ea, c: 'monte', st: '--dx:' + 60 * ea + ';--dy:' + -48 * ea + ';animation-delay:-' + n * 2 + 's', s: n ? r(12, 26, 76, 60, '#58b368', 12) + l('M36 26v-14h28v14', '#3b8f4d', 9) : r(12, 26, 76, 60, '#3d8fd1', 12) + l('M36 26v-14h28v14', '#2b6ca6', 9) }); });
    if (P.bag) o.push({ n: 'valises', x: P.bag[0], y: P.bag[1], w: P.bag[2], h: P.bag[2] * 0.56, vb: '0 10 158 80', s: el(72, 84, 70, 6, 'rgba(30,28,60,.35)', 0) + chariot() });
    q = P.pilou; o.push({ n: 'pilou', x: q[0], y: q[1], w: q[2], h: q[2], c: 'vit', s: '<g class="calme">' + guide('') + '</g><g class="joie">' + guide('joie') + '</g>' });
    return { fond: f, objets: o, places: places };
  }
  var note = jeu.note, sons = jeu.sons;
  Lieu({ dessine: dessine, touche: function (n) {
    jeu.audio();
    if (n === 'pilou') { sons.plop(); jeu.bonjour(); }
    else if (n === 'tableau') { [0, 1, 2, 3, 4, 5].forEach(function (i) { note(900 + i * 40, i * 0.06, 0.03, 'square', 0.03); }); jeu.dire('Départs. Six heures quarante, Lisbonne, porte B 12\u00a0: embarquement.'); }
    else if (n === 'tour') { note(740, 0, 0.1, 'square', 0.03); note(988, 0.12, 0.14, 'square', 0.03); jeu.dire('Ici la tour\u00a0: piste libre, bon vol\u00a0!'); }
    else if (n === 'ballon') { note(110, 0, 0.9, 'sawtooth', 0.05, 150); }
    else if (n === 'avion' || n === 'decolle') { note(130, 0, 1.1, 'sawtooth', 0.05, 330); }
    else sons.plop();
  } });
};
