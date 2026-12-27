/* L'accueil de la poste : sept heures du matin, le courrier arrive. À gauche on trie, à droite Plume ouvre son guichet ; dehors, le jour se lève et le camion attend.
 * Lumière : bleu froid par la fenêtre, jaune chaud sous les lampes. Tout se touche. */
window.AccueilPoste = function (jeu) {
  'use strict';
  var D = window.Dessins, G = D.G, C = D.C, E = D.E;
  var O = Lieu.outils(E), S = O.S, r = O.r, p = O.p, c = O.c, pose = O.pose, hasard = O.hasard;
  var LETTRES = ['#fffaf0', '#fffaf0', '#f6d9d2', '#d4e6f7', '#fbe9b9', '#d8eed6'], BOIS = '#a8673c', BOIS2 = '#7d4627', BOIS3 = '#c98a55';

  // un meuble à cases, comme dans une vraie salle de tri : chaque case a son étiquette et plus ou moins de lettres, debout
  function casier(x, y, w, h, nc, nl, graine) {
    var s = r(x - 8, y - 8, w + 16, h + 16, BOIS, 5) + r(x, y, w, h, '#5c321d', 0, 2), cw = w / nc, ch = h / nl, i, j, k;
    for (j = 0; j < nl; j++) for (i = 0; i < nc; i++) {
      var n = Math.floor(hasard(graine + j * 9 + i * 3.7) * 6), X = x + i * cw, Y = y + j * ch;
      for (k = 0; k < n; k++) { var hh = ch * (0.5 + hasard(k + i * 5 + j * 11) * 0.24); s += r(X + 5 + k * (cw - 12) / 6, Y + ch - 9 - hh, (cw - 12) / 6 + 1.5, hh, LETTRES[Math.floor(hasard(i + j * 7 + k * 13) * 6)], 1, 1.4); }
      s += r(X, Y + ch - 9, cw, 9, BOIS3, 0, 1.6) + r(X + cw / 2 - 9, Y + ch - 7.5, 18, 6, '#fff8e6', 1, 0);
    }
    for (i = 1; i < nc; i++) s += r(x + i * cw - 2.5, y, 5, h, BOIS, 0, 1.4);
    return s;
  }
  // la rue à l'aube : le ciel qui rosit, les toits encore sombres, quelques fenêtres déjà allumées
  function fenetre(x, y, w, h) {
    var s = '<defs><linearGradient id="aube" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#5b7fbf"/><stop offset=".3" stop-color="#c3b4d2"/><stop offset=".55" stop-color="#ffc79a"/><stop offset="1" stop-color="#ffa56f"/></linearGradient><clipPath id="vitre"><rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '"/></clipPath></defs>' +
      r(x - 13, y - 13, w + 26, h + 26, '#f7ead0', 7) + '<g clip-path="url(#vitre)">' + r(x, y, w, h, 'url(#aube)', 0, 0) + '<circle cx="' + (x + w * 0.68) + '" cy="' + (y + h * 0.42) + '" r="' + h * 0.34 + '" fill="#ffe3b0" opacity=".55"/><circle cx="' + (x + w * 0.68) + '" cy="' + (y + h * 0.42) + '" r="' + h * 0.17 + '" fill="#fff0c4"/>', i, X = x - 14;
    for (i = 0; X < x + w; i++) {
      var L = 44 + hasard(i + 2) * 34, m = h * (0.22 + hasard(i * 3 + 1) * 0.2), b = y + h * 0.84, coul = i % 2 ? '#3f5686' : '#4b6596';
      s += '<path d="M' + X + ' ' + b + 'v-' + m + 'l' + L / 2 + ' -' + (12 + L * 0.2) + 'l' + L / 2 + ' ' + (12 + L * 0.2) + 'v' + m + 'z" fill="' + coul + '"/><path d="M' + (X + L * 0.7) + ' ' + (b - m - 14) + 'v-12h7v18z" fill="' + coul + '"/>';
      if (i % 3 !== 1) s += r(X + L * 0.24, b - m * 0.72, 9, 11, '#ffd978', 1, 0); if (i % 3) s += r(X + L * 0.58, b - m * 0.72, 9, 11, i % 2 ? '#ffd978' : '#33476f', 1, 0);
      X += L;
    }
    return s + r(x, y + h * 0.83, w, h * 0.2, '#6d7b9c', 0, 0) + r(x, y + h * 0.83, w, 3, '#a9b5d0', 0, 0) + '</g>';
  }
  function cadreFenetre(x, y, w, h, n) {
    var s = '', i; for (i = 1; i < n; i++) s += r(x + w * i / n - 3.5, y, 7, h, '#f7ead0', 0, 2);
    return s + '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" fill="none"' + S(3) + '/><path d="M' + (x + 12) + ' ' + (y + h * 0.5) + 'l' + h * 0.36 + ' -' + h * 0.4 + 'M' + (x + 26) + ' ' + (y + h * 0.58) + 'l' + h * 0.5 + ' -' + h * 0.55 + '" stroke="#fff" stroke-width="5" opacity=".22" stroke-linecap="round"/>' + r(x - 18, y + h + 9, w + 36, 12, BOIS3, 3);
  }
  function lampe(x, y) { return '<path d="M' + x + ' -10V' + y + '"' + S(3) + '/>' + p('M' + (x - 34) + ' ' + (y + 26) + 'q4-28 34-28t34 28z', '#2f7f74') + '<ellipse cx="' + x + '" cy="' + (y + 27) + '" rx="25" ry="7" fill="#ffe9a8"' + S(2.4) + '/>'; }
  function halo(id, x, y, larg, haut) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#ffe9a8" stop-opacity=".6"/><stop offset="1" stop-color="#ffe9a8" stop-opacity="0"/></linearGradient><path d="M' + (x - 25) + ' ' + y + 'h50L' + (x + larg) + ' ' + (y + haut) + 'H' + (x - larg) + 'z" fill="url(#' + id + ')"/>'; }
  // le chariot de tri : une caisse de toile sur roulettes, pleine de lettres
  function chariot(coul, clair) {
    return '<g class="saut"><g class="pile">' + pose(12, 0, 0.36, G.enveloppe()) + pose(36, -7, 0.36, G.enveloppe()) + pose(56, 2, 0.34, G.pasRouge()) + '</g>' + p('M6 26h88l-8 54H14z', coul) + p('M6 26h88l-1.500 9H7.500z', clair) + '<rect x="38" y="46" width="24" height="17" rx="2" fill="#fff"' + S(2.4) + '/><path d="M39 48l11 8 11-8" fill="none"' + S(2) + '/>' + c(24, 87, 7, '#5b6684') + c(76, 87, 7, '#5b6684') + '</g>';
  }
  var CLOCHE = '<g class="saut"><path d="M14 74c0-26 14-40 36-40s36 14 36 40z" fill="#ffd566"' + S(5) + '/><path d="M28 62c2-10 8-16 16-18" fill="none" stroke="#fff" stroke-width="6" stroke-linecap="round" opacity=".8"/><circle cx="50" cy="27" r="8" fill="#e19c1c"' + S(5) + '/>' + '<rect x="6" y="74" width="88" height="14" rx="5" fill="' + BOIS2 + '"' + S(5) + '/></g>';
  var TAMPON = '<g class="tape"><rect x="42" y="30" width="16" height="30" fill="' + BOIS + '"' + S(4) + '/><circle cx="50" cy="24" r="15" fill="' + C.rouge + '"' + S(4) + '/><rect x="26" y="58" width="48" height="16" rx="4" fill="' + BOIS3 + '"' + S(4) + '/></g><rect x="16" y="78" width="68" height="13" rx="4" fill="' + C.nuit + '"' + S(4) + '/>';
  var CACHET = '<g class="cachet" fill="none" stroke="#c23f37" stroke-width="4" opacity="0"><circle cx="66" cy="42" r="15"/><path d="M20 34q8-7 16 0t16 0M20 44q8-7 16 0t16 0"/></g>';

  function dessine(T) {
    var W = T.W, H = T.H, f = '', d = '', o = [], places = {}, P;
    if (T.debout) {
      var z = H / 711, haut = 56 * T.px, tz = haut + 56, u = W / 400, pp = 128 * Math.min(z, 1.3) * u;
      P = { sol: 452 * z, fen: [26, tz, W * 0.6, 218 * z - tz], pend: [W - 106, tz - 4, 80], tapis: [-20, 272 * z, W + 40], bacs: [W * 0.06, 284 * z, 74 * Math.min(z, 1.2), W * 0.32], cas: [W * 0.4, 470 * z, W * 0.56, 92 * z, 5, 2], compt: [0, 580 * z, W], plume: [14, 582 * z - pp * 0.95, pp], outils: [[W * 0.46, 56], [W * 0.65, 56], [W * 0.83, 50]], lampes: [[W * 0.3, tz - 32], [W * 0.87, tz - 48]], tas: null };
      places = { '.titre': [6, haut, W - 12, 50], '#age4': [10, 240 * z, W - 20, 220 * z], '#age7': [10, 474 * z, W - 20, H - 12 - 474 * z] };
    } else {
      var m = W * 0.54;
      P = { sol: 474, fen: [44, 116, Math.min(m - 170, 400), 150], pend: [m - 92, 128, 92], tapis: [-20, 338, m - 10], bacs: [30, 372, Math.min(100, (m - 112) / 3 - 14), (m - 112) / 3], cas: [m + 66, 104, W - m - 100, 210, W > 950 ? 7 : 5, 4], compt: [m + 26, 404, W - m + 10], plume: [m + 44, 228, 190], outils: [[m + (W > 950 ? 250 : 222), 76], [m + (W > 950 ? 350 : 290), 70], [W - 74, 62]], lampes: [[m * 0.5, 40], [m + (W - m) * 0.62, 34]], tas: 1 };
      places = { '.titre': [150 * T.px, 6, W - 300 * T.px, 70], '#age4': [16, 300, m - 40, 290], '#age7': [m + 34, 226, W - m - 46, 364] };
    }
    // le mur, les boiseries, le sol
    f += '<defs><linearGradient id="mur" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#d9a45f"/><stop offset=".55" stop-color="#f3d297"/><stop offset="1" stop-color="#eec583"/></linearGradient><linearGradient id="parq" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#8d5735"/><stop offset="1" stop-color="#6a3d24"/></linearGradient></defs>' + r(0, 0, W, H, 'url(#mur)', 0, 0);
    var lam = P.sol - (T.debout ? 60 * H / 711 : 110), i, X;
    f += r(-5, lam, W + 10, P.sol - lam, '#33698a', 0, 0); for (X = 0; X < W; X += 38) f += '<path d="M' + X + ' ' + lam + 'V' + P.sol + '" stroke="#2a5874" stroke-width="3"/>';
    f += r(-5, lam - 9, W + 10, 11, BOIS3, 0, 2.4) + r(-5, P.sol, W + 10, H - P.sol + 5, 'url(#parq)', 0, 0) + '<path d="M0 ' + P.sol + 'H' + W + '"' + S(3) + '/>';
    for (i = -4; i < 12; i++) f += '<path d="M' + (W / 2 + (i - 4) * W / 9) + ' ' + P.sol + 'L' + (W / 2 + (i - 4) * W / 5) + ' ' + H + '" stroke="#5a321d" stroke-width="2.500" opacity=".55"/>';
    f += casier.apply(0, P.cas.concat(4));
    P.lampes.forEach(function (l, n) { f += halo('h' + n, l[0], l[1] + 30, T.debout ? 90 : 150, P.sol - l[1] - 60); });
    f += fenetre.apply(0, P.fen);
    // la lumière du matin tombe de la fenêtre sur le sol
    if (!T.debout) f += '<path d="M' + P.fen[0] + ' ' + (P.sol + 2) + 'h' + P.fen[2] + 'l70 ' + (H - P.sol) + 'h-' + (P.fen[2] + 10) + 'z" fill="#ffd9ae" opacity=".18"/>';
    // le tapis roulant sort du mur
    var ty = P.tapis[1], tl = P.tapis[2] + P.tapis[0];
    for (X = 30; X < tl; X += Math.max(110, (tl - 60) / 3)) f += r(X, ty + 14, 12, P.sol - ty - 8, '#8b96ad', 2, 2.4);
    f += '<path d="M0 ' + (ty + 34) + 'H' + (tl - 20) + '" stroke="#2c3a5e" stroke-width="3" opacity=".25"/>' + r(P.tapis[0], ty, P.tapis[2], 22, '#4a566f', 11) + r(P.tapis[0], ty - 3, P.tapis[2] - 4, 7, '#2b3347', 3, 0);
    for (X = 14; X < tl - 6; X += 28) f += c(X, ty + 12, 5.5, '#aab4c8', 2);

    var camE = P.fen[3] * 0.62; o.push({ n: 'camion', x: P.fen[0] + P.fen[2] * 0.1, y: P.fen[1] + P.fen[3] - camE * 0.98, w: camE * 1.15, h: camE, vb: '0 20 100 72', s: '<g class="roule"><path class="phare" d="M94 60l60-8v26l-60-10z" fill="#ffe9a8" opacity=".55"/>' + G.vCamion() + '</g>' });
    o.push({ x: P.fen[0] - 20, y: P.fen[1] - 20, w: P.fen[2] + 40, h: P.fen[3] + 50, vb: [P.fen[0] - 20, P.fen[1] - 20, P.fen[2] + 40, P.fen[3] + 50].join(' '), s: cadreFenetre.apply(0, P.fen.concat(T.debout ? 3 : 4)) });
    // sept heures : la petite aiguille sur le 7, la grande sur le 12
    var q = P.pend, tics = ''; for (i = 0; i < 12; i++) tics += '<path d="M50 ' + (i % 3 ? 15 : 14) + 'v' + (i % 3 ? 5 : 9) + '" transform="rotate(' + i * 30 + ' 50 50)"' + S(i % 3 ? 2.4 : 4) + '/>';
    o.push({ n: 'pendule', x: q[0], y: q[1], w: q[2], h: q[2], s: '<g class="penche">' + c(50, 50, 46, BOIS) + c(50, 50, 38, '#fffaf0') + tics + '<path d="M50 50V22"' + S(4) + '/><path d="M50 50V31" transform="rotate(210 50 50)"' + S(6) + '/>' + c(50, 50, 4, C.rouge, 0) + '</g>' });
    P.lampes.forEach(function (l, n) { o.push({ n: 'lampe', x: l[0] - 45, y: 0, w: 90, h: l[1] + 44, vb: [l[0] - 45, 0, 90, l[1] + 44].join(' '), s: lampe(l[0], l[1]), c: 'balance' + (n ? ' b2' : '') }); });
    // ce qui avance sur le tapis
    var choses = [['enveloppe', 0.62, 6], ['colis', 0.9, -4], ['pasBleu', 0.62, 6], ['colisLong', 0.95, 2], ['tube', 0.85, 6], ['envJaune', 0.62, 6]], e0 = T.debout ? 56 : 66, L = tl + 80, combien = T.debout ? 5 : 6;
    choses.slice(0, combien).forEach(function (x, n) {
      var part = (n + 0.45) / combien, w = e0 * x[1], bas = { enveloppe: 24, pasBleu: 24, envJaune: 24, colis: 16, colisLong: 24, tube: 36 }[x[0]];
      o.push({ n: 'colis', x: part * L - 80, y: ty - 1 - w + w * bas / 100, w: w, h: w, c: 'avance', st: '--d:' + -part * L + ';--f:' + (1 - part) * L + ';animation-delay:' + -part * 30 + 's', s: '<g class="saut">' + G[x[0]]() + CACHET + '</g>' });
    });
    if (!T.debout) {   // au bout du tapis, le portique : trois voyants, et le courrier passe dessous
      d += '<g>' + r(tl - 52, ty - 84, 74, P.sol - ty + 90, '#4a76a8', 9) + r(tl - 44, ty - 74, 58, 20, '#1f3557', 5, 2) + ['#ea5b52', '#ffc94d', '#5fbf7a'].map(function (k, n) { return c(tl - 32 + n * 17, ty - 64, 5, k, 1.6); }).join('') + r(tl - 44, ty - 46, 58, 40, '#7fa6cf', 4, 2) + pose(tl - 33, ty - 45, 0.36, G.enveloppe()) + r(tl - 44, ty + 24, 58, P.sol - ty - 32, '#41699a', 4, 2) + '</g>';
    }
    var B = P.bacs; ['#ea5b52', '#4a9fe0', '#5fbf7a'].forEach(function (k, n) { o.push({ n: 'chariot' + n, x: B[0] + n * B[3], y: B[1], w: B[2], h: B[2], s: chariot(k, ['#f58b83', '#83bff0', '#92d8a6'][n]) }); });
    // le guichet : Plume, puis le comptoir devant lui
    var Q = P.compt, pl = P.plume;
    if (P.tas) o.push({ n: 'tas', x: P.compt[0] - 60, y: 430, w: 86, h: 150, vb: '0 0 86 150', s: '<g class="saut">' + pose(-6, 62, 0.98, G.colis()) + pose(10, 25, 0.76, G.colis()) + '</g>' });
    o.push({ n: 'plume', x: pl[0], y: pl[1], w: pl[2], h: pl[2], c: 'vit', s: '<g class="coucou"><g class="calme">' + G.plume() + '</g><g class="joie">' + G.plumeJoie() + '</g></g>' });
    var cy = Q[1], comptoir = r(Q[0] + 8, cy + 14, Q[2], H - cy, '#a9623a', 0) + r(Q[0] - 6, cy, Q[2] + 20, 22, '#dba068', 5);
    for (X = Q[0] + 24; X < W - 40; X += (W - Q[0] - 30) / (T.debout ? 3 : 3)) comptoir += r(X, cy + 38, (W - Q[0] - 30) / 3 - 16, H - cy, '#8d4d2c', 6, 2.4);
    comptoir += '<path d="M' + (Q[0] + 6) + ' ' + (cy + 6) + 'H' + W + '" stroke="#f6cf9d" stroke-width="4" opacity=".8"/>';
    o.push({ x: Q[0] - 10, y: cy - 4, w: W - Q[0] + 20, h: H - cy + 10, vb: [Q[0] - 10, cy - 4, W - Q[0] + 20, H - cy + 10].join(' '), s: comptoir });
    [['balance', '<g class="saut">' + G.balance() + '</g>', 0.9], ['tampon', TAMPON, 0.91], ['cloche', CLOCHE, 0.88]].forEach(function (x, n) { var a = P.outils[n]; o.push({ n: x[0], x: a[0], y: cy + 4 - a[1] * x[2], w: a[1], h: a[1], s: x[1] }); });
    // les coins s'assombrissent : la lumière reste au milieu
    o.push({ x: 0, y: 0, w: W, h: H, vb: '0 0 ' + W + ' ' + H, s: d + '<defs><radialGradient id="ombre" cx=".5" cy=".45" r=".75"><stop offset=".55" stop-color="#3a1c0c" stop-opacity="0"/><stop offset="1" stop-color="#2a1430" stop-opacity=".42"/></radialGradient></defs>' + r(0, 0, W, H, 'url(#ombre)', 0, 0) });
    return { fond: f, objets: o, places: places };
  }
  var sons = jeu.sons, note = jeu.note;
  Lieu({ dessine: dessine, touche: function (n) {
    jeu.audio();
    if (n === 'plume') { sons.plop(); jeu.bonjour(); }
    else if (n === 'cloche') { note(1568, 0, 0.9, 'sine', 0.16); note(2093, 0, 0.6, 'sine', 0.07); }
    else if (n === 'camion') { note(330, 0, 0.16, 'square', 0.04); note(330, 0.22, 0.24, 'square', 0.04); }
    else if (n === 'pendule') { note(880, 0, 0.05, 'square', 0.04); note(660, 0.25, 0.05, 'square', 0.04); jeu.parler('Il est sept heures. Le courrier part\u00a0!'); }
    else if (n === 'tampon' || n === 'colis') { note(120, 0, 0.12, 'triangle', 0.25); }
    else if (n === 'lampe') note(1200, 0, 0.12, 'sine', 0.06);
    else sons.plop();
  } });
};
