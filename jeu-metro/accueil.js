/* L'accueil du métro : sous la terre, le soir. La rame entre en gare, ses portes s'ouvrent, on voit qui est dedans ; sur le quai, Pistache attend devant le grand plan.
 * Lumière : néons froids sur le carrelage, lumière chaude des fenêtres de la rame. Tout se touche. */
window.AccueilMetro = function (jeu) {
  'use strict';
  var D = window.Dessins, O = Lieu.outils('#3b3350'), S = O.S, r = O.r, p = O.p, l = O.l, c = O.c, t = O.t, pose = O.pose, dedans = D.dedans;
  var LIGNES = D.COULEURS;

  // une voiture vue de côté : 4 fenêtres, 2 portes ; à droite, la cabine. Dessinée dans 760 × 230.
  function porteRame(x, qui, n) {
    return r(x, 34, 92, 158, '#ffe7a6', 6) + r(x + 6, 150, 80, 40, '#e9b75c', 0, 0) + l('M' + (x + 46) + ' 36V190', '#c98f3a', 4) + pose(x + 8, 74, 0.8, corps(qui)) +
      '<g class="vantail g">' + vantail(x, n) + '</g><g class="vantail d">' + vantail(x + 46, n) + '</g>' + r(x - 3, 28, 98, 8, '#8f2f35', 3);
  }
  function vantail(x) { return r(x, 34, 46, 158, '#f4f1ea', 4) + r(x + 8, 48, 30, 66, '#a9d7ec', 6) + l('M' + (x + 14) + ' 66l12 -12', '#fff', 4); }
  function corps(qui) { return p('M22 150V104Q22 80 50 80T78 104V150Z', { lapin: '#5b8fd8', ours: '#4aa06a', renard: '#3d7fc0', grenouille: '#d9617c', chat: '#8a63c4' }[qui] || '#5b8fd8') + dedans(qui); }
  function voiture() {
    var s = '', qui = ['chat', 'souris', 'hibou', 'renard'], i;
    s += r(-400, 214, 1130, 10, '#2c2840', 0, 0);
    [60, 130, 560, 630].forEach(function (x) { s += c(x, 212, 17, '#4a4458') + c(x, 212, 7, '#b9b3c6', 2); });
    s += r(-420, 12, 400, 196, '#d8434a', 18) + r(-420, 122, 400, 26, '#fff4e2', 0, 0) + r(-400, 44, 130, 66, '#ffe39a', 10) + r(-240, 44, 130, 66, '#ffe39a', 10) + pose(-215, 48, 0.6, dedans('ours')) + r(-240, 100, 130, 12, '#d8434a', 0, 0) + r(-24, 60, 28, 130, '#4a4458', 4);      // la voiture d'avant, et le soufflet
    s += p('M20 12H650Q716 16 734 90L742 176Q742 208 712 208H20Q2 208 2 190V30Q2 12 20 12Z', '#e5484d') + '<path d="M3 122H738L741 150H3Z" fill="#fff4e2"/>' + l('M24 22H640', '#ff8d86', 6);
    [[24, 92], [252, 74], [346, 74], [560, 74]].forEach(function (f, n) {
      s += '<clipPath id="f' + n + '"><rect x="' + f[0] + '" y="44" width="' + f[1] + '" height="66" rx="10"/></clipPath>' + r(f[0], 44, f[1], 66, '#ffe39a', 10) + '<g clip-path="url(#f' + n + ')"><g class="tete t' + n + '">' + pose(f[0] + f[1] / 2 - 33, 52, 0.66, dedans(qui[n])) + '</g></g>' + '<rect x="' + f[0] + '" y="44" width="' + f[1] + '" height="66" rx="10" fill="none"' + S(3.4) + '/>';
    });
    s += p('M654 44H684Q706 48 714 88L716 104Q716 110 708 110H654Q648 110 648 104V50Q648 44 654 44Z', '#a9d7ec') + l('M664 66l14 -12M664 84l30 -28', '#fff', 4) + c(722, 172, 9, '#fff6c9') + r(268, 126, 44, 18, '#fff', 9, 2.4) + c(279, 135, 5, '#e5484d', 0) + l('M289 135h16', '#3b3350', 3);
    for (i = 0; i < 2; i++) s += porteRame([140, 446][i], ['lapin', 'grenouille'][i]);
    return s;
  }
  AccueilMetro.rame = voiture;      // la fête la fait revenir (dedans.js)
  function carreaux(id, x, y) { return '<pattern id="' + id + '" width="' + x + '" height="' + y * 2 + '" patternUnits="userSpaceOnUse"><rect width="' + x + '" height="' + y * 2 + '" fill="#e8f0ee"/><path d="M0 0H' + x + 'M0 ' + y + 'H' + x + 'M0 0V' + y + 'M' + x / 2 + ' ' + y + 'V' + y * 2 + '" stroke="#b6c9cb" stroke-width="2.400"/><path d="M4 4H' + (x - 5) + 'M4 ' + (y + 4) + 'H' + (x / 2 - 4) + 'M' + (x / 2 + 4) + ' ' + (y + 4) + 'H' + (x - 4) + '" stroke="#fff" stroke-width="2.200"/></pattern>'; }
  function affiche(x, y, w, h, sorte) {
    var s = r(x - 5, y - 5, w + 10, h + 10, '#2f7f74', 4);
    if (sorte === 0) return s + r(x, y, w, h, '#ffd97a', 0, 2) + c(x + w * 0.7, y + h * 0.3, h * 0.13, '#f2852e', 0) + p('M' + x + ' ' + (y + h) + 'V' + (y + h * 0.7) + 'Q' + (x + w * 0.4) + ' ' + (y + h * 0.4) + ' ' + (x + w) + ' ' + (y + h * 0.75) + 'V' + (y + h) + 'Z', '#5fa86a', 0) + pose(x + w * 0.1, y + h * 0.38, h * 0.0052, dedans('velo'));
    return s + r(x, y, w, h, '#9fd4ea', 0, 2) + pose(x + w * 0.5 - h * 0.35, y + h * 0.16, h * 0.007, dedans('bateau'));
  }
  // le grand plan : de vraies lignes, à angles de 45 degrés, avec leurs correspondances
  function plan(w, h) {
    function X(v) { return Math.round(v / 100 * w); } function Y(v) { return Math.round(v / 100 * h); }
    var s = r(-9, -9, w + 18, h + 18, '#27477f', 12) + r(0, 0, w, h, '#fffdf6', 5), e = Math.max(6, w / 34);
    s += p('M0 ' + Y(74) + 'C' + X(25) + ' ' + Y(60) + ' ' + X(35) + ' ' + Y(100) + ' ' + X(62) + ' ' + Y(84) + 'S' + X(90) + ' ' + Y(60) + ' ' + w + ' ' + Y(66) + 'V' + Y(80) + 'C' + X(85) + ' ' + Y(74) + ' ' + X(80) + ' ' + Y(94) + ' ' + X(62) + ' ' + Y(97) + 'S' + X(25) + ' ' + Y(76) + ' 0 ' + Y(88) + 'Z', '#cfe6f6', 0);
    var A = [[[8, 30], [34, 30], [50, 50], [92, 50]], [[22, 10], [22, 52], [36, 70], [84, 70]], [[92, 16], [66, 16], [66, 90]], [[8, 62], [50, 62], [80, 26], [80, 8]]], q = [0, 1, 2, 3];
    A.forEach(function (L, n) { s += l('M' + L.map(function (a) { return X(a[0]) + ' ' + Y(a[1]); }).join('L'), LIGNES[q[n]], e, ' class="ligne l' + n + '" pathLength="100"'); });
    [[8, 30, 0], [92, 50, 0], [22, 10, 1], [84, 70, 1], [92, 16, 2], [66, 90, 2], [8, 62, 3], [80, 8, 3], [35, 62, 3], [78, 50, 0], [22, 44, 1]].forEach(function (a) { s += c(X(a[0]), Y(a[1]), e * 0.62, '#fff', 0).replace('/>', ' stroke="' + LIGNES[a[2]] + '" stroke-width="' + e * 0.45 + '"/>'); });
    [[22, 30], [66, 50], [66, 70], [50, 62], [66, 43]].slice(0, 3).forEach(function (a) { s += c(X(a[0]), Y(a[1]), e * 0.95, '#fff', 3); });
    return s + '<g class="ici">' + p('M' + X(8) + ' ' + (Y(30) - e * 1.2) + 'c-' + e * 1.7 + ' -' + e * 2 + ' -' + e * 1.5 + ' -' + e * 4 + ' 0 -' + e * 4 + 's' + e * 1.7 + ' ' + e * 2 + ' 0 ' + e * 4 + 'z', '#e5484d') + c(X(8), Y(30) - e * 3.5, e * 0.7, '#fff', 0) + '</g>';
  }
  function banc() { var s = '', i; for (i = 0; i < 3; i++) s += p('M' + (10 + i * 62) + ' 10h46q6 0 6 7l2 32q0 6 -6 6h-44q-6 0 -6 -6v-32q-4 -7 2 -7z', '#f2852e') + r(6 + i * 62, 56, 58, 11, '#f7a45c', 5); return r(18, 64, 8, 34, '#4a4458', 0) + r(168, 64, 8, 34, '#4a4458', 0) + s; }

  function dessine(T) {
    var W = T.W, H = T.H, f = '', o = [], places, P;
    if (T.debout) {
      var z = H / 711, haut = 56 * T.px, u = W / 400;
      P = { voute: haut + 62, bord: 352 * z, rame: [-250 * u, 352 * z - 168 * z + 4, 168 * z / 230], ecran: [W * 0.5 - 118, haut + 58, 236], plan: [W * 0.4, 466 * z, W * 0.55, 98 * z], pied: 612 * z, pist: [6, 466 * z, 150 * z], banc: null };
      P.rame[0] = W - 20 - 740 * P.rame[2] + 130 * z;
      places = { '.titre': [6, haut, W - 12, 50], '#age4': [10, 184 * z, W - 20, 270 * z], '#age7': [10, 464 * z, W - 20, H - 12 - 464 * z] };
    } else {
      P = { voute: 92, bord: 398, rame: [0, 166, 1], ecran: [W * 0.17, 84, 250], plan: [W - 312, 178, 270, 204], pied: 480, pist: [W - 476, 316, 204], banc: W > 1000 ? [W * 0.5 - 60, 404, 190] : null };
      P.rame[0] = W - 330 - 740;
      places = { '.titre': [150 * T.px, 6, W - 300 * T.px, 70], '#age4': [24, 166, W - 500, 420], '#age7': [W - 338, 166, 322, 420] };
    }
    var ym = P.voute, yr = P.bord, i, X;
    // la voûte, ses néons, le mur carrelé de l'autre quai, les rails
    f += '<defs>' + carreaux('car', 44, 20) + O.degrade('vo', [[0, '#0f2338'], [1, '#24506b']]) + O.degrade('om', [[0, '#0f2338', 0.62], [0.35, '#0f2338', 0.05], [0.8, '#0f2338', 0.1], [1, '#0f2338', 0.55]]) + O.degrade('sol', [[0, '#cfc8d8'], [0.4, '#a9a2ba'], [1, '#6f6787']]) + O.degrade('neon', [[0, '#eafcff', 0.55], [1, '#eafcff', 0]]) + '</defs>';
    f += r(0, 0, W, ym + 40, 'url(#vo)', 0, 0) + r(0, ym, W, yr - ym, 'url(#car)', 0, 0);
    for (X = W / 2 - Math.ceil(W / 440) * 220; X < W + 220; X += 220) f += l('M' + X + ' ' + (ym + 6) + 'Q' + (X + 8) + ' ' + ym * 0.4 + ' ' + (X + (X - W / 2) * 0.25) + ' -10', '#0c1c2e', 9) + l('M' + (X + 5) + ' ' + (ym + 6) + 'Q' + (X + 13) + ' ' + ym * 0.4 + ' ' + (X + 5 + (X - W / 2) * 0.25) + ' -10', '#39718c', 2.4);
    f += r(-5, ym - 4, W + 10, 13, '#f4fdff', 6, 2.4) + '<path d="M0 ' + (ym + 9) + 'H' + W + 'V' + (yr - 30) + 'H0Z" fill="url(#neon)"/>';
    f += LIGNES.slice(0, 1).map(function () { return r(-5, ym + (yr - ym) * 0.62, W + 10, 14, '#2f86d6', 0, 0) + r(-5, ym + (yr - ym) * 0.62 + 16, W + 10, 5, '#1f5c96', 0, 0); }).join('');
    if (!T.debout) { f += affiche(20, ym + 40, 84, 116, 0); f += affiche(W - 130, ym + 36, 100, 40, 1); }
    f += r(0, ym, W, yr - ym, 'url(#om)', 0, 0);
    f += r(-5, yr - 26, W + 10, 40, '#221d33', 0, 0) + l('M0 ' + (yr - 12) + 'H' + W, '#8f8aa3', 5);
    // le quai : la bande jaune à plots, les dalles en fuite
    f += r(-5, yr + 6, W + 10, H - yr, 'url(#sol)', 0, 0) + r(-5, yr + 4, W + 10, 9, '#f5f1fb', 0, 2.4) + r(-5, yr + 20, W + 10, 16, '#ffc93c', 0, 0);
    for (X = 8; X < W; X += 16) f += '<circle cx="' + X + '" cy="' + (yr + 28) + '" r="3.200" fill="#e29a12"/>';
    for (i = -9; i < 10; i++) f += '<path d="M' + (W / 2 + i * 90) + ' ' + (yr + 38) + 'L' + (W / 2 + i * 190) + ' ' + H + '" stroke="#5d5575" stroke-width="2" opacity=".5"/>';
    [0.24, 0.6].forEach(function (k) { f += '<path d="M0 ' + (yr + 38 + (H - yr - 38) * k) + 'H' + W + '" stroke="#5d5575" stroke-width="2" opacity=".5"/>'; });

    var R = P.rame, k = R[2];
    o.push({ n: 'rame', duree: 5200, x: R[0], y: R[1], w: 760 * k, h: 230 * k, vb: '0 0 760 230', s: '<g class="arrive">' + voiture() + '<path d="M724 172l300 -70v120z" fill="#fff3b5" opacity=".34"/></g>' });
    // la lumière des portes, posée sur le quai
    o.push({ x: 0, y: yr + 4, w: W, h: H - yr, vb: '0 ' + (yr + 4) + ' ' + W + ' ' + (H - yr), c: 'lueur', s: '<defs>' + O.degrade('lue', [[0, '#ffe7a6', 0.75], [1, '#ffe7a6', 0]]) + '</defs>' + [140, 446].map(function (x) { var a = R[0] + x * k, b = 92 * k, h = (T.debout ? 90 : 150); return '<path d="M' + a + ' ' + (yr + 6) + 'h' + b + 'l' + b * 0.4 + ' ' + h + 'h-' + b * 1.8 + 'z" fill="url(#lue)"/>'; }).join('') });
    // l'afficheur, accroché à la voûte
    var q = P.ecran; o.push({ n: 'ecran', x: q[0], y: q[1] - 26, w: q[2], h: 78, vb: '0 -26 250 78', c: 'pend', s: l('M40 -40V4M210 -40V4', '#9fb7c4', 5) + r(0, 0, 250, 48, '#14202e', 8) + c(27, 24, 15, '#e5484d', 0) + t(27, 31, 21, '1', '#fff') + t(50, 32, 20, 'Centre', '#ffcf5a', 'start') + '<g class="cli">' + t(238, 32, 20, 'à quai', '#ffcf5a', 'end') + '</g>' });
    if (P.banc) o.push({ n: 'banc', x: P.banc[0], y: P.banc[1], w: P.banc[2], h: P.banc[2] / 2, vb: '0 0 196 98', s: '<g class="saut">' + pose(58, -34, 0.62, dedans('chat')) + '</g>' + banc() });
    q = P.plan; o.push({ n: 'plan', duree: 2600, x: q[0] - 12, y: q[1] - 12, w: q[2] + 24, h: P.pied - q[1] + 12, vb: '-12 -12 ' + (q[2] + 24) + ' ' + (P.pied - q[1] + 12), s: O.el(q[2] / 2, P.pied - q[1] - 2, q[2] * 0.5, 7, 'rgba(30,24,60,.28)', 0) + r(18, q[3], 12, P.pied - q[1] - q[3] - 4, '#27477f', 3) + r(q[2] - 30, q[3], 12, P.pied - q[1] - q[3] - 4, '#27477f', 3) + plan(q[2], q[3]) });
    q = P.pist; o.push({ n: 'pistache', x: q[0], y: q[1], w: q[2] * 2 / 3, h: q[2], vb: '0 0 100 150', c: 'vit', s: '<g class="calme">' + D.pistache('') + '</g><g class="joie">' + D.pistache('joie') + '</g>' });
    return { fond: f, objets: o, places: places };
  }
  var note = jeu.note, sons = jeu.sons;
  Lieu({ dessine: dessine, touche: function (n) {
    jeu.audio();
    if (n === 'rame') { [659, 523, 587, 392].forEach(function (f, i) { note(f, i * 0.16, 0.3, 'sine', 0.1); }); }
    else if (n === 'pistache') { sons.plop(); jeu.bonjour(); }
    else if (n === 'ecran') { note(988, 0, 0.12, 'sine', 0.08); jeu.dire('Ligne 1, direction Centre. Le train est à quai.'); }
    else if (n === 'plan') { [392, 494, 587, 784].forEach(function (f, i) { note(f, i * 0.22, 0.2, 'triangle', 0.09); }); jeu.dire('Le plan du métro\u00a0: chaque couleur est une ligne. Tu es ici, là où la pointe rouge descend.'); }
    else sons.plop();
  } });
};
