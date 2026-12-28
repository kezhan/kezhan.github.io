/* L'accueil des olympiades : midi, le stade se remplit. On est sur la ligne droite, devant la ligne de départ : les coureurs nous regardent.
 * Comme sur une vraie piste : huit couloirs ; on court dans le sens inverse des aiguilles d'une montre, la pelouse est donc à la gauche des coureurs, à notre droite, et le couloir 1 est au bord de la pelouse.
 * Lumière : plein soleil, couleurs franches. Tout se touche. */
window.AccueilOlympiades = function (jeu) {
  'use strict';
  var D = window.Dessins, K = D.K, O = Lieu.outils(K.noir), S = O.S, r = O.r, p = O.p, l = O.l, c = O.c, el = O.el, t = O.t, pose = O.pose, hasard = O.hasard;
  var TR = '<g stroke="' + K.noir + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round" fill="none">';
  function g(d, x, y, e) { return pose(x, y, e, TR + d + '</g>'); }
  // un rang de spectateurs : des animaux de toutes les couleurs, assis serrés
  var POILS = ['#f28a3c', '#cfc6d8', '#a8744e', '#6cc56a', '#f4c15a', '#fffdf6', '#8f8aa3'], HABITS = ['#ef5350', '#3f9ad6', '#ffc93c', '#5fc26b', '#9c83d6', '#ff9a4a', '#fffdf6'];
  function spectateur(x, y, e, n) {
    var f = POILS[Math.floor(hasard(n) * 7)], h = HABITS[Math.floor(hasard(n + 50) * 7)], k = Math.floor(hasard(n + 90) * 3), s = '';
    if (hasard(n + 7) > 0.66) s += '<path d="M-9 8L-15 -14M9 8L15 -14" stroke="' + h + '" stroke-width="6" stroke-linecap="round"/>';
    s += k === 0 ? '<path d="M-10 -6L-9 -19L-1 -11zM10 -6L9 -19L1 -11z" fill="' + f + '"/>' : k === 1 ? '<circle cx="-8" cy="-11" r="5" fill="' + f + '"/><circle cx="8" cy="-11" r="5" fill="' + f + '"/>' : '<ellipse cx="-5" cy="-17" rx="3.400" ry="9" fill="' + f + '"/><ellipse cx="5" cy="-17" rx="3.400" ry="9" fill="' + f + '"/>';
    return '<g transform="translate(' + x.toFixed(1) + ' ' + y.toFixed(1) + ') scale(' + e.toFixed(2) + ')">' + s + '<path d="M-13 24Q-13 7 0 7T13 24z" fill="' + h + '"/><circle r="11" fill="' + f + '"/><circle cx="-4" cy="-1" r="1.800" fill="#2e2a3b"/><circle cx="4" cy="-1" r="1.800" fill="#2e2a3b"/></g>';
  }
  function dessine(T) {
    var W = T.W, H = T.H, f = '', o = [], P, places, i, j, n;
    if (T.debout) {
      var z = H / 711, haut = 56 * T.px, lien = Math.max(46 * T.px, 46);
      P = { haut: 128 * z, bas: 236 * z, hz: 236 * z + lien - 4, fuite: 40, dep: 574 * z, xa: 2, xb: W - 22, ath: 74, ecran: [W * 0.27, 106 * z, W * 0.46], podium: [W * 0.6, 396 * z, 132], bondi: 82 * z, blocs: 6 };
      places = { '.titre': [6, haut, W - 12, 50], '.ailleurs': [6, 236 * z - 6, W - 12, lien], '#age4': [W * 0.44, 300 * z, W * 0.55, 186 * z], '#age7': [8, 500 * z, W - 16, H - 12 - 500 * z] };
    } else {
      var large = W > 950; lien = Math.max(46 * T.px, 46);
      P = { haut: 118, bas: 250, hz: 250 + lien - 22, fuite: W * 0.2, dep: T.px > 1.3 ? 408 : 452, xa: 20, xb: W * (large ? 0.6 : 0.585), ath: large ? 100 : 82, ecran: [W * 0.62, 92, large ? 250 : 210], podium: [W * 0.665, T.px > 1.3 ? 446 : 470, large ? 270 : 220], bondi: T.px > 1.3 ? 128 : 150, blocs: large ? 10 : 8 };
      places = { '.titre': [150 * T.px, 6, W - 300 * T.px, 70], '.ailleurs': [large ? 40 : 14, 236, large ? 460 : 410, lien], '#age4': [W * 0.63, 300, W * 0.36, 290], '#age7': [W * 0.06, 330, W * 0.5, 262] };
    }
    // le ciel, les gradins vides
    f += '<defs>' + O.degrade('azur', [[0, '#4aaeea'], [1, '#c9ecfb']]) + O.degrade('gazon', [[0, '#79c95f'], [1, '#4fa64a']]) + O.degrade('tartan', [[0, '#d9683f'], [1, '#e98358']]) + O.degrade('toit', [[0, '#ffffff'], [1, '#d5e3ee']]) + '</defs>' + r(0, 0, W, H, 'url(#azur)', 0, 0);
    [[0.04, 0.3, 1], [0.44, 0.16, 0.7], [0.86, 0.24, 1.1]].forEach(function (a) { f += '<g fill="#fff" opacity=".9" transform="translate(' + W * a[0] + ' ' + P.haut * a[1] + ') scale(' + a[2] + ')"><ellipse cx="40" cy="22" rx="46" ry="13"/><ellipse cx="28" cy="12" rx="20" ry="14"/><ellipse cx="54" cy="8" rx="24" ry="17"/></g>'; });
    var hg = P.bas - P.haut, rangs = 5, creux = T.debout ? 14 : 26;
    function haut_(x) { var u = x / W * 2 - 1; return P.haut + creux * (1 - u * u); }      // les gradins sont en cuvette : plus hauts sur les côtés
    f += p('M-5 ' + P.haut + 'Q' + W / 2 + ' ' + (P.haut + creux * 2) + ' ' + (W + 5) + ' ' + P.haut + 'V' + (P.bas + 40) + 'H-5z', '#7fa9c9');
    for (j = 1; j < rangs; j++) f += '<path d="M0 ' + (P.haut + hg * j / rangs) + 'Q' + W / 2 + ' ' + (P.haut + hg * j / rangs + creux * 2 * (1 - j / rangs)) + ' ' + W + ' ' + (P.haut + hg * j / rangs) + '" fill="none" stroke="#5f8bae" stroke-width="3"/>';
    for (i = 1; i < P.blocs; i++) f += '<path d="M' + (W * i / P.blocs) + ' ' + haut_(W * i / P.blocs) + 'L' + (W / 2 + (W * i / P.blocs - W / 2) * 1.04) + ' ' + P.bas + '" stroke="#c4dbea" stroke-width="' + (T.debout ? 6 : 9) + '"/>';
    // le public arrive, bloc par bloc ; touché, un bloc se lève et la vague fait le tour
    for (i = 0; i < P.blocs; i++) {
      var x0 = W * i / P.blocs + 6, lb = W / P.blocs - 12, nb = Math.max(2, Math.round(lb / (T.debout ? 19 : 25))), e = lb / nb / 27, s = '';
      for (j = 0; j < rangs; j++) for (n = 0; n < nb; n++) if (hasard(i * 31 + j * 7 + n * 3.3) > 0.1) { var x = x0 + (n + 0.5) * lb / nb; s += spectateur(x - x0, (haut_(x) - P.haut) * (1 - j / rangs) + hg * (j + 0.42) / rangs, e, i * 97 + j * 13 + n); }
      o.push({ n: 'public' + i, x: x0, y: P.haut, w: lb, h: hg, vb: '0 0 ' + lb + ' ' + hg, c: 'public', st: 'animation-delay:' + (0.25 + hasard(i + 3) * 2.4).toFixed(2) + 's', s: '<g class="ola">' + s + '</g>' });
    }
    // des fanions tout autour, sans pays
    var fan = '', pas = T.debout ? 25 : 38; for (x = 4; x < W; x += pas) { fan += p('M' + x + ' ' + (haut_(x) - 13) + 'h' + pas * 0.56 + 'l-' + pas * 0.28 + ' ' + pas * 0.6 + 'z', HABITS[Math.round(x / pas) % 6], 2); }
    o.push({ x: 0, y: 0, w: W, h: P.haut + creux + 20, vb: '0 0 ' + W + ' ' + (P.haut + creux + 20), s: '<path d="M0 ' + (P.haut - 13) + 'Q' + W / 2 + ' ' + (P.haut - 13 + creux * 2) + ' ' + W + ' ' + (P.haut - 13) + '" fill="none"' + S(2.6) + '/>' + fan });
    // l'écran géant
    var q = P.ecran, he = q[2] * 0.4; o.push({ n: 'ecran', x: q[0], y: q[1], w: q[2], h: he + 40, vb: '0 0 250 ' + (100 + 40 * 250 / q[2]), s: r(60, 90, 12, 60, '#5b6684') + r(178, 90, 12, 60, '#5b6684') + r(0, 0, 250, 100, '#26324a', 9) + r(9, 9, 232, 82, '#101a2c', 4, 0) + '<g class="affiche">' + t(125, 40, 27, '100 mètres', '#ffc93c') + '</g><g class="affiche2">' + t(125, 74, 25, 'À vos marques…', '#fff') + '</g><g class="compte">' + t(125, 76, 34, 'Partez\u00a0!', '#7be08f') + '</g>' });
    // la pelouse et la piste : huit couloirs qui filent vers le fond
    var sol = r(-5, P.bas - 3, W + 10, H - P.bas + 8, 'url(#gazon)', 0, 0), hz = P.hz, vx = P.fuite;
    for (i = 0; i < 9; i += 2) sol += '<path d="M' + (vx + 30 + i * W * 0.16) + ' ' + hz + 'h' + W * 0.16 + 'l' + W * 0.22 * (i + 1) + ' ' + (H - hz) + 'h-' + W * 0.3 + 'z" fill="#fff" opacity=".07"/>';
    function X(u, y) { var a = P.xa + (P.xb - P.xa) * u, q = (y - hz) / (P.dep - hz), mince = 26; return vx + (u - 0.5) * mince * (1 - q) + (a - vx) * q; }
    sol += p('M' + X(-0.03, hz) + ' ' + hz + 'L' + X(1.03, hz) + ' ' + hz + 'L' + X(1.03, H + 5) + ' ' + (H + 5) + 'L' + X(-0.03, H + 5) + ' ' + (H + 5) + 'z', 'url(#tartan)');
    for (i = 0; i <= 8; i++) sol += '<path d="M' + (X(i / 8, hz) - 0.6) + ' ' + hz + 'h1.200L' + (X(i / 8, H) + 3) + ' ' + H + 'h-6z" fill="#fff"/>';
    sol += '<path d="M' + X(0, P.dep) + ' ' + P.dep + 'L' + X(1, P.dep) + ' ' + P.dep + 'L' + X(1, P.dep + 8) + ' ' + (P.dep + 8) + 'L' + X(0, P.dep + 8) + ' ' + (P.dep + 8) + 'z" fill="#fff"/>';
    for (i = 0; i < 8; i++) { var yn = P.dep + (T.debout ? 25 : 38); sol += '<text x="' + X((i + 0.5) / 8, yn) + '" y="' + yn + '" font-size="' + (P.xb - P.xa) / 8 * 0.52 + '" text-anchor="middle" fill="#fff">' + (8 - i) + '</text>'; }
    // le muret au pied des gradins
    sol = r(-5, P.bas - 8, W + 10, hz - P.bas + 9, '#2a6fa5', 0) + r(-5, P.bas - 10, W + 10, 7, '#fffdf6', 0, 2.4) + '<g>' + sol.replace('y="' + (P.bas - 3) + '"', 'y="' + hz + '"') + '</g>';
    o.push({ x: 0, y: 0, w: W, h: H, vb: '0 0 ' + W + ' ' + H, s: sol });
    // les coureurs, dans les couloirs du milieu, comme dans une vraie finale
    ['souris', 'renard', 'lapin', 'tortue', 'ours'].forEach(function (a, m) {
      var u = (m + 2.5) / 8, w = P.ath * 0.74, b = P.dep + 3; o.push({ n: 'coureur-' + a, duree: 2200, x: X(u, b) - w / 2, y: b - P.ath * 1.03, w: w, h: P.ath * 1.03, vb: '0 -8 100 148', c: 'coureur', st: 'animation-delay:-' + m * 0.5 + 's', s: el(50, 134, 30, 5, 'rgba(60,20,10,.28)', 0) + '<g class="trotte">' + TR + D.athlete(a, { h: m % 2 ? '' : 'joie' }) + '</g></g>' });
    });
    // la pelouse : le podium, Bondi dessus, des plots, un ballon
    q = P.podium; var hp = q[2] * 0.4;
    o.push({ n: 'podium', x: q[0], y: q[1] - hp, w: q[2], h: hp, vb: '0 0 250 100', s: el(125, 98, 128, 7, 'rgba(20,60,20,.25)', 0) + r(8, 44, 78, 54, '#c9d3dc', 4) + r(164, 60, 78, 38, '#d99a5b', 4) + r(84, 14, 82, 84, '#ffc93c', 4) + t(47, 84, 34, '2', '#fff').replace('stroke="none"', 'stroke="#2e2a3b" stroke-width="5" paint-order="stroke"') + t(125, 74, 44, '1', '#fff').replace('stroke="none"', 'stroke="#2e2a3b" stroke-width="6" paint-order="stroke"') + t(203, 91, 28, '3', '#fff').replace('stroke="none"', 'stroke="#2e2a3b" stroke-width="5" paint-order="stroke"') });
    o.push({ n: 'bondi', x: q[0] + q[2] / 2 - P.bondi / 3, y: q[1] - hp * 0.8 - P.bondi, w: P.bondi * 2 / 3, h: P.bondi, vb: '0 0 100 148', c: 'vit', s: '<g class="calme">' + TR + D.bondi('') + '</g></g><g class="joie">' + TR + D.bondi('joie') + '</g></g>' });
    if (!T.debout) { [0.965, 0.92].forEach(function (a, m) { o.push({ n: 'plot', x: W * a - 24, y: m ? 330 : 400, w: 44, h: 44, s: '<g class="saut">' + TR + D.G.plot + '</g></g>' }); }); }
    o.push({ n: 'ballon', duree: 1500, x: T.debout ? W * 0.5 : W * 0.625, y: q[1] - (T.debout ? 42 : 150), w: T.debout ? 32 : 48, h: T.debout ? 32 : 48, s: el(50, 90, 30, 6, 'rgba(20,60,20,.28)', 0) + '<g class="rebond">' + TR + D.G.ballonFoot + '</g></g>' });
    return { fond: f, objets: o, places: places };
  }
  var note = jeu.note, sons = jeu.sons, hote = document.getElementById('accueil');
  function allume(e, retard) { setTimeout(function () { e.classList.remove('vif'); void e.getBoundingClientRect(); e.classList.add('vif'); setTimeout(function () { e.classList.remove('vif'); }, 900); }, retard); }
  Lieu({ dessine: dessine, touche: function (n, e) {
    jeu.audio();
    if (n.indexOf('public') === 0) {      // la vague part du bloc touché
      var ici = +n.slice(6); hote.querySelectorAll('.public').forEach(function (b, i) { b.style.animation = 'none'; b.style.opacity = 1; if (b !== e) allume(b, Math.abs(i - ici) * 130); });
      [0, 0.1, 0.2, 0.3].forEach(function (x, i) { note(330 + i * 60, x, 0.3, 'triangle', 0.06); });
    }
    else if (n.indexOf('coureur') === 0) { note(700 + 60 * n.length, 0, 0.1, 'triangle', 0.08); sons.plop(); }
    else if (n === 'ecran') {      // à vos marques, prêts, partez : toute la ligne s'élance
      note(440, 0, 0.2, 'square', 0.04); note(440, 0.6, 0.2, 'square', 0.04); note(880, 1.2, 0.5, 'square', 0.05);
      hote.querySelectorAll('.coureur').forEach(function (b, i) { setTimeout(function () { b.classList.add('part'); setTimeout(function () { b.classList.remove('part'); }, 2600); }, 1200 + i * 60); });
    }
    else if (n === 'bondi') { sons.plop(); jeu.bonjour(); }
    else if (n === 'podium') { [523, 659, 784].forEach(function (x, i) { note(x, i * 0.12, 0.25, 'triangle', 0.1); }); }
    else sons.plop();
  } });
};
