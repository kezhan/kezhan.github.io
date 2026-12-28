/* Le terrain de chaque épreuve : le même stade que l'accueil (accueil.js), vu depuis la pelouse. Tout est en SVG, écrit à la main, sans animation.
 * Vue de 200 sur 120, y vers le bas ; le décor déborde de la vue, à droite, à gauche, en haut et en bas, pour remplir l'écran (style.css : #scene passe derrière la consigne et les boutons).
 *   monde(y)            le ciel, les gradins, le premier rang, le muret dont le pied est à y, puis la pelouse
 *   couloirs(a, b, n)   n couloirs ; le plus proche va de a à b, les autres rétrécissent vers le fond. On court vers la droite : la pelouse est à la main gauche du coureur, donc au fond, avec le couloir 1.
 *   px(x, y, pied)      où tombe, à la hauteur y, une ligne tracée en travers de la piste qui passe par x à la hauteur pied
 *   ecran(dedans, h)    une image vue d'en haut, sur l'écran géant du stade
 * Rien ici ne donne une réponse : le starter ne lève son drapeau qu'avec le feu vert (jeu.js). */
(function () {
  'use strict';
  var L0 = -700, LARGE = 1600, V = -5, HAB = ['#ef5350', '#3f9ad6', '#ffc93c', '#5fc26b', '#9c83d6', '#ff9a4a', '#fffdf6'], POILS = ['#f28a3c', '#cfc6d8', '#a8744e', '#6cc56a', '#f4c15a', '#fffdf6', '#8f8aa3'], numero = 0;
  function n2(x) { return Math.round(x * 100) / 100; }
  function hasard(n) { var x = Math.sin(n * 127.1 + 11.7) * 43758.5453; return x - Math.floor(x); }
  function f(d, coul, o) { return '<path d="' + d + '" fill="' + coul + '"' + (o || '') + '/>'; }
  function r(x, y, w, h, coul, o) { return '<rect x="' + n2(x) + '" y="' + n2(y) + '" width="' + n2(w) + '" height="' + n2(h) + '" fill="' + coul + '"' + (o || '') + '/>'; }
  function e(x, y, a, b, coul, o) { return '<ellipse cx="' + n2(x) + '" cy="' + n2(y) + '" rx="' + a + '" ry="' + b + '" fill="' + coul + '"' + (o || '') + '/>'; }
  function l(d, coul, w, o) { return '<path d="' + d + '" fill="none" stroke="' + coul + '" stroke-width="' + n2(w) + '"' + (o || '') + '/>'; }
  function degrade(id, y1, y2, a) { return '<linearGradient id="' + id + '" gradientUnits="userSpaceOnUse" x1="0" x2="0" y1="' + y1 + '" y2="' + y2 + '">' + a.map(function (q) { return '<stop offset="' + q[0] + '" stop-color="' + q[1] + '"/>'; }).join('') + '</linearGradient>'; }
  function sol(s) { return '<g stroke="none" pointer-events="none">' + s + '</g>'; }
  function ombre(x, y, w) { return e(x, y, w, n2(Math.min(w * 0.2, 7)), 'rgba(40,30,30,.26)', ' stroke="none"'); }

  // un spectateur, assis derrière le muret : une tête d'animal, deux oreilles, un maillot
  function assis(x, y, k, n) {
    var p = POILS[Math.floor(hasard(n) * 7)], h = HAB[Math.floor(hasard(n + 50) * 7)], s = Math.floor(hasard(n + 90) * 3);
    return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')">' + f('M-13 24Q-13 7 0 7T13 24z', h) + (s === 0 ? f('M-10 -6L-9 -19L-1 -11zM10 -6L9 -19L1 -11z', p) : s === 1 ? e(-8, -11, 5, 5, p) + e(8, -11, 5, 5, p) : e(-5, -17, 3.4, 9, p) + e(5, -17, 3.4, 9, p)) + e(0, 0, 11, 11, p) + e(-4, -1, 1.8, 1.8, '#2e2a3b') + e(4, -1, 1.8, 1.8, '#2e2a3b') + '</g>';
  }
  function monde(y) {
    var h = 92, d, s, i, loin = '', pres = '';
    for (i = 0; i < 14; i++) { var a = (i % 7) * 8 + 4, b = i < 7 ? 4 : 12; loin += f('M' + (a - 2.8) + ' ' + (b + 4) + 'q0-2.8 2.8-2.8t2.8 2.8z', HAB[Math.floor(hasard(i + 1) * 7)]) + e(a, b, 2, 2, ['#a9744a', '#d9a05b', '#b9b3c6', '#f4efe6', '#8a5a3a'][Math.floor(hasard(i * 3 + 2) * 5)]); }
    for (i = 0; i < 9; i++) if (i !== 5) pres += assis(6 + i * 12, 11, 0.42, i * 7 + 3);      // une place vide : le stade se remplit encore
    d = '<defs><g stroke="none">' + degrade('t-ciel', y - 260, y, [[0, '#4aaeea'], [1, '#c9ecfb']]) + degrade('t-herbe', y, y + 140, [[0, '#8ad46d'], [1, '#55ad4e']]) +
      '<pattern id="t-loin" width="56" height="16" y="' + (y - 11) + '" patternUnits="userSpaceOnUse">' + r(0, 0, 56, 16, '#8fbfdc') + r(0, 7.6, 56, 0.8, '#74a8c8') + r(0, 15.4, 56, 0.6, '#74a8c8') + loin + '</pattern>' +
      '<pattern id="t-rang" width="108" height="22" y="' + (y - 28) + '" patternUnits="userSpaceOnUse">' + pres + '</pattern>' +
      '<pattern id="t-fanions" width="48" height="8" y="' + (y - h) + '" patternUnits="userSpaceOnUse">' + [0, 1, 2, 3].map(function (k) { return f('M' + (2 + k * 12) + ' 0h7l-3.5 6.5z', HAB[k]); }).join('') + '</pattern></g></defs>';
    s = r(L0, -900, LARGE, 900 + y, 'url(#t-ciel)') + '<g opacity=".5">' + r(L0, y - h, LARGE, h, 'url(#t-loin)');
    for (i = -9; i < 12; i++) s += r(i * 68 + 30, y - h, 5, h, '#e2eff7');
    s += '</g>' + r(L0, y - h - 2, LARGE, 2.4, '#fff') + r(L0, y - h, LARGE, 8, 'url(#t-fanions)') + r(L0, y - 28, LARGE, 22, 'url(#t-rang)');
    s += r(L0, y - 9, LARGE, 9, '#2a6fa5') + r(L0, y - 10, LARGE, 2.2, '#fffdf6') + r(L0, y - 0.8, LARGE, 1.6, '#1f5583') + r(L0, y, LARGE, 1000, 'url(#t-herbe)');
    for (i = -8; i < 9; i += 2) s += f('M' + (100 + i * 26) + ' ' + y + 'h26L' + (100 + (i + 1) * 190) + ' ' + (y + 600) + 'h-190z', '#fff', ' opacity=".09"');
    return d + sol(s);
  }

  function px(x, y, pied) { return n2(100 + (x - 100) * (y + 110) / (pied + 110)); }
  function bords(a, b, n) { var q = (b - V) / (a - V), t = [b], i; for (i = 0; i < n; i++) t.push(V + (t[i] - V) / q); return t.reverse(); }
  function couloirs(a, b, n, chiffres) {      // chiffres : où les écrire, à la hauteur des pieds
    var t = bords(a, b, n), s, i;
    s = '<defs>' + degrade('t-piste', t[0], b, [[0, '#cf5f38'], [1, '#e98358']]) + '</defs>' + r(L0, t[0] - 1.4, LARGE, b - t[0] + 3.6, '#a94b2b') + r(L0, t[0], LARGE, b - t[0], 'url(#t-piste)');
    for (i = 0; i <= n; i++) { var w = 0.5 + 1.1 * (t[i] - V) / (b - V); s += r(L0, t[i] - w / 2, LARGE, w, '#fff', ' opacity=".93"'); }
    if (chiffres) for (i = 0; i < n; i++) { var c = (t[i] + t[i + 1]) / 2, k = t[i + 1] - t[i]; s += '<text transform="translate(' + px(chiffres, c, (a + b) / 2) + ' ' + n2(c + k * 0.27) + ') scale(1.45 1)" font-size="' + n2(k * 0.76) + '" font-weight="800" text-anchor="middle" fill="#fff" opacity=".93">' + (i + 1) + '</text>'; }
    return sol(s);
  }
  // une ligne en travers de tous les couloirs ; damier : l'arrivée
  function travers(x, large, a, b, n, damier) {
    var t = bords(a, b, n), pied = (a + b) / 2, s = '', i, j, k;
    function bande(u, v, y, z, coul) { return f('M' + px(u, y, pied) + ' ' + n2(y) + 'L' + px(v, y, pied) + ' ' + n2(y) + 'L' + px(v, z, pied) + ' ' + n2(z) + 'L' + px(u, z, pied) + ' ' + n2(z) + 'z', coul); }
    s += bande(x, x + large, t[0], b, '#fff');
    if (damier) for (i = 0; i < n; i++) for (j = 0; j < 4; j++) { k = (t[i + 1] - t[i]) / 4; s += bande(x + (j % 2) * large / 2, x + (j % 2 + 1) * large / 2, t[i] + j * k, t[i] + (j + 1) * k, '#2e2a3b'); }
    return sol(s);
  }
  function blocs(x, y) { return l('M' + (x - 9) + ' ' + y + 'H' + (x + 7), '#5b6684', 2.4) + f('M' + (x - 6) + ' ' + (y - 0.6) + 'l-3-8 4-1 4 9z', '#ffc93c', ' stroke-width="1.4"') + f('M' + (x + 3) + ' ' + (y - 0.6) + 'l-3-7 4-1 3.500 8z', '#ef5350', ' stroke-width="1.4"'); }
  // le starter, sur la pelouse : une casquette, un gilet, un drapeau qu'il garde baissé
  function starter(D, x, pied, k) {
    return ombre(x, pied, 34 * k) + D.ici(x - 50 * k, pied - 135 * k, k, D.athlete('ours', {}) + D.P('M20 22Q24 -2 50 -3Q76 -2 80 22Q50 12 20 22Z', '#fffdf6') + D.P('M56 15q22-2 32 9q-14 4-30-1z', '#ef5350')) +
      '<g transform="translate(' + n2(x + 30 * k) + ' ' + n2(pied - 40 * k) + ')"><g class="drapeau" id="drapeau">' + l('M0 2V-' + n2(64 * k), '#a86f3c', 1.8) + f('M0 -' + n2(64 * k) + 'h' + n2(36 * k) + 'l-' + n2(9 * k) + ' ' + n2(12 * k) + ' ' + n2(9 * k) + ' ' + n2(12 * k) + 'h-' + n2(36 * k) + 'z', '#ffc93c', ' stroke-width="1.4"') + '</g></g>';
  }
  function feu(x, y, w, h, pied) { return ombre(x + w / 2, pied, w * 0.42) + l('M' + (x + w * 0.24) + ' ' + (y + h) + 'V' + pied + 'M' + (x + w * 0.76) + ' ' + (y + h) + 'V' + pied, '#2e2a3b', 4.6) + l('M' + (x + w * 0.24) + ' ' + (y + h) + 'V' + pied + 'M' + (x + w * 0.76) + ' ' + (y + h) + 'V' + pied, '#8d97a6', 2) + '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + n2(h * 0.3) + '" fill="#26324a"/>' + r(x + 3.5, y + 3.5, w - 7, h - 7, '#101a2c', ' rx="' + n2(h * 0.22) + '" stroke="none"'); }

  // la grande ligne droite, prête pour un départ, ou une arrivée
  function piste(o) { return monde(o.mur) + couloirs(o.a, o.b, o.n, o.chiffres) + (o.depart ? travers(o.depart, 4, o.a, o.b, o.n) : '') + (o.arrivee ? travers(o.arrivee, 8, o.a, o.b, o.n, 1) : ''); }

  // les sauts : une piste d'élan de 86 à 110, la pelouse autour, un bout de la grande piste au fond
  function elan(mode) {
    var s = r(L0, 65, LARGE, 11, '#a94b2b') + r(L0, 65.6, LARGE, 9.8, '#d9683f'), i, fin = mode === 'longueur' ? 196 : -L0 + 100;
    for (i = 0; i < 5; i++) s += r(L0, 65.6 + [0, 1.8, 4, 6.6, 9.4][i], LARGE, 0.5 + i * 0.1, '#fff', ' opacity=".85"');
    s += r(L0, 84.8, fin - L0 + 1.2, 27.6, '#a94b2b') + '<defs>' + degrade('t-elan', 86, 110, [[0, '#d9683f'], [1, '#e98358']]) + '<pattern id="t-sable" width="26" height="12" patternUnits="userSpaceOnUse">' + r(0, 0, 26, 12, '#f6dc9c') + l('M-2 4q7-3 14 0t16 0M-2 10q7-3 14 0t16 0', '#e3c077', 1) + e(6, 6.6, 0.7, 0.5, '#c79f55') + e(19, 1.8, 0.7, 0.5, '#c79f55') + '</pattern></defs>' + r(L0, 86, fin - L0, 24, 'url(#t-elan)') + r(L0, 86, fin - L0, 1, '#fff') + r(L0, 109, fin - L0, 1.3, '#fff');
    return monde(56) + sol(s);
  }
  // la barre du saut en hauteur : deux poteaux sur leur pied, et le gros tapis derrière ; les repères de jeu.js partent de x = 0
  function sautoir(D) {
    var pied = function (x, y) { return f('M' + (x - 6) + ' ' + y + 'h12l-3-4h-6z', '#5b6684', ' stroke-width="1.6"') + l('M' + x + ' ' + (y - 3) + 'V40', '#2e2a3b', 4.2) + l('M' + x + ' ' + (y - 3) + 'V40', '#e6ebf1', 1.8); };
    return ombre(66, 111, 38) + f('M34 92L42 84H100L94 92Z', '#7cc4ee', ' stroke-width="2"') + f('M94 92L100 84V102L94 111Z', '#2a6fa5', ' stroke-width="2"') + f('M34 92H94V111H34Z', '#3f9ad6', ' stroke-width="2"') + sol(r(35, 100.500, 58, 1.6, '#fff', ' opacity=".55"')) + pied(0, 111) + pied(26, 105) +
      l('M0 52H26', '#2e2a3b', 4.6) + l('M0 52H26', '#fffdf6', 2.4) + l('M0 52H6M10 52H16M20 52H26', '#ef5350', 2.4);
  }

  // le lancer : un cercle d'élan en dur, le secteur tracé à la chaux, une ligne tous les deux mètres ; x(g) vient de jeu.js
  function lancer(x) {
    var s = f('M34 95L' + (L0 + LARGE) + ' 32V60H34z', 'none'), i, X;
    s += f('M36 96.500L900 67V148L36 103.500Z', '#fff', ' opacity=".13"') + l('M36 96.500L900 67M36 103.500L900 148', '#fff', 1.3, ' opacity=".95"');
    for (i = 0; i <= 5; i++) { X = x(i / 5); var a = 96.5 - (X - 36) * 0.0341, b = 103.5 + (X - 36) * 0.0515; s += l('M' + n2(X - 1) + ' ' + n2(a) + 'Q' + n2(X + 5) + ' ' + n2((a + b) / 2) + ' ' + n2(X - 1) + ' ' + n2(b), '#fff', 1.1, ' opacity=".9"') + '<text x="' + n2(X) + '" y="' + n2(b + 8.6) + '" font-size="8.5" font-weight="800" text-anchor="middle" fill="#fff" stroke="#2f7d3a" stroke-width="2.2" paint-order="stroke">' + (i + 1) * 2 + '\u00a0m</text>'; }
    s += e(22, 101, 23, 8.4, '#8d97a6') + e(22, 100.2, 23, 8.2, '#fffdf6') + e(22, 100.2, 20.6, 6.9, '#d8cfc0') + l('M40 95.500q4.500 4.700 0 9.400', '#ef5350', 2);
    return monde(62) + sol(s) + ombre(22, 100, 13);
  }
  function seau(x) {      // derrière la balle, puis devant : elle tombe vraiment dedans
    return { derriere: e(x + 3, 100.5, 13, 3, 'rgba(30,60,20,.32)', ' stroke="none"') + l('M' + (x - 11) + ' 80Q' + x + ' 62 ' + (x + 11) + ' 80', '#2e2a3b', 1.8) + e(x, 80, 11, 3.6, '#1f5583', ' stroke-width="1.8"'),
      devant: f('M' + (x - 11) + ' 80Q' + x + ' 87.200 ' + (x + 11) + ' 80L' + (x + 7.500) + ' 99Q' + x + ' 102.500 ' + (x - 7.500) + ' 99Z', '#3f9ad6', ' stroke-width="1.8"') + f('M' + (x - 8) + ' 84.500l3 1.200 1.500 13-2-.600z', '#a9d9f5', ' stroke="none"') + l('M' + (x - 9) + ' 90.500Q' + x + ' 95.500 ' + (x + 9) + ' 90.500', '#fffdf6', 1.8) };
  }
  function cible(x) { return sol(e(x, 101, 21, 7.6, '#fffdf6') + e(x, 101, 19.4, 6.8, '#ef5350') + e(x, 101, 13.4, 4.6, '#fffdf6') + e(x, 101, 7, 2.4, '#ef5350')); }

  // la poutre de gymnastique, de 14 à 186, sur son tapis
  function poutre() {
    return monde(66) + ombre(100, 117, 110) + f('M10 101H190L206 115H-6Z', '#3f9ad6', ' stroke-width="2"') + f('M-6 115H206V119H-6Z', '#2a6fa5', ' stroke-width="2"') + sol(f('M18 103H182L192 112H8Z', 'none', ' stroke="#a9d9f5" stroke-width="1.2"')) +
      [34, 166].map(function (x) { return f('M' + (x - 3) + ' 92h6l7 17h-20z', '#cfd5dd', ' stroke-width="2"') + f('M' + (x - 12) + ' 108h24v3.500h-24z', '#5b6684', ' stroke-width="1.6"'); }).join('') +
      f('M14 84H186V93H14Z', '#d9a066', ' stroke-width="2.4"') + sol(r(15.5, 85.2, 169, 2.4, '#f1cd9b') + r(15.5, 90.2, 169, 1.6, '#b97f45'));
  }

  // l'écran géant du stade : ce qui se voit d'en haut. h : la hauteur de la vue
  function ecran(dedans, h) {
    var id = 't-ecran' + (++numero % 1000), y = h === 100 ? 0 : 4, H = h === 100 ? 100 : 112;
    return '<defs><clipPath id="' + id + '"><rect x="5" y="' + (y + 5) + '" width="190" height="' + (H - 10) + '" rx="4"/></clipPath></defs>' + r(0, y, 200, H, '#26324a', ' rx="8"') + '<g clip-path="url(#' + id + ')">' + dedans + '</g>' + r(5, y + 5, 190, H - 10, 'none', ' rx="4" stroke-width="1.6"') + sol(e(100, y + H - 2.4, 1.1, 1.1, '#7be08f'));
  }
  function tontes(x, w, a, b) { var s = '', i; for (i = 0; x + i * w < 200; i += 2) s += r(x + i * w, 0, w, 120, i % 4 ? a : b, ' opacity=".13"'); return sol(s); }
  function parquet() { var s = r(0, 0, 200, 120, '#e9b978'), i; for (i = 0; i < 15; i++) s += r(0, i * 8, 200, 0.7, '#c98f4f') + r((i * 53) % 90 + 12, i * 8, 0.7, 8, '#c98f4f') + r((i * 53) % 90 + 112, i * 8, 0.7, 8, '#c98f4f'); return sol(s); }
  function grains(x, y, w, h, coul, n) { var s = '', i; for (i = 0; i < n; i++) s += e(x + hasard(i * 3 + 1) * w, y + hasard(i * 5 + 2) * h, 0.7, 0.5, coul); return sol(s); }
  function banc() { var s = r(L0, 2, LARGE, 116, '#8a5630'), i; for (i = 0; i < 4; i++) { s += r(L0, 3 + i * 28, LARGE, 26, i % 2 ? '#d9a066' : '#d29758') + r(L0, 3 + i * 28, LARGE, 1.6, '#efc48f'); for (var k = -9; k < 11; k++) s += l('M' + (k * 74 + i * 31) + ' ' + (12 + i * 28) + 'q16-3 34 0t30 1', '#b97f45', 0.9); } return monde(2) + sol(s); }

  var X = { monde: monde, couloirs: couloirs, travers: travers, px: px, bords: bords, piste: piste, starter: starter, feu: feu, blocs: blocs, ombre: ombre, elan: elan, sautoir: sautoir, lancer: lancer, seau: seau, cible: cible, poutre: poutre, ecran: ecran, tontes: tontes, parquet: parquet, grains: grains, banc: banc, sol: sol };
  if (typeof window !== 'undefined') window.Terrains = X;
  if (typeof module !== 'undefined' && module.exports) module.exports = X;
})();
