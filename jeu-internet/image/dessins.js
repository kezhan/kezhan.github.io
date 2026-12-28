/* Les dessins de « L’œil qui enquête » : la main aux cinq questions, la table, les épreuves photo, les petits mondes à cadrer. Les animaux viennent du village (jeu-village/dessins.js), la chouette de l’internet malin. Scènes de 360 × 300, mondes de 360 × 240. */
(function (R) {
  'use strict';
  var D = R.Dessins, O = R.Optique, G = { }, E = D.E, S2 = D.S2, S3 = D.S3, p = D.p, t = D.t, c = D.c, e = D.e, r = D.r, x = D.x, a = D.a, n = D.n, id = 0;
  G.defs = function () {
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs><linearGradient id="iTable" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#4b3f94"/><stop offset="1" stop-color="#332b6e"/></linearGradient><linearGradient id="iPeau" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#ffd9b0"/><stop offset="1" stop-color="#f3b07c"/></linearGradient><linearGradient id="iMer" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#6fc7ea"/><stop offset="1" stop-color="#2f86c4"/></linearGradient><linearGradient id="iGris" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#c3cfe2"/><stop offset="1" stop-color="#eef2f8"/></linearGradient><linearGradient id="iLac" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#8fd0ea"/><stop offset="1" stop-color="#3d8fc2"/></linearGradient>'
      + '<pattern id="iGrain" width="46" height="46" patternUnits="userSpaceOnUse"><path d="M23 6v6M23 34v6M6 23h6M34 23h6" stroke="#fff" stroke-opacity=".07" stroke-width="3" stroke-linecap="round"/></pattern></defs></svg>';
  };
  G.table = function () { return r(-900, -700, 2160, 1700, 0, 'url(#iTable)') + r(-900, -700, 2160, 1700, 0, 'url(#iGrain)'); };
  // une épreuve : le bord blanc, et le monde vu à travers la boîte v
  G.photo = function (X, Y, l, h, v, s, o) { return '<g>' + r(X - 3, Y + 1, l + 14, h + 14, 5, 'rgba(15,10,45,.35)') + r(X - 7, Y - 7, l + 14, h + 14, 5, '#fffdf6', S2) + '<svg x="' + n(X) + '" y="' + n(Y) + '" width="' + n(l) + '" height="' + n(h) + '" viewBox="' + v.map(n).join(' ') + '" preserveAspectRatio="xMidYMid slice">' + s + '</svg>' + r(X, Y, l, h, 1, 'none', ' stroke="' + E + '" stroke-width="1.5"') + (o || '') + '</g>'; };
  // la légende, sur sa bande de papier
  G.legende = function (Y, m, h, f) { h = h || 46; var s = m.length > 62 ? 15 : 16.5; return a(180, Y + h / 2, D.fiche(344, h, f)) + D.ecrit(180, Y + h / 2, s, m, 42); };
  G.prise = function (nom, k, X, Y, s, l, h) { return '<g data-p="' + k + '" role="button" tabindex="0" aria-label="' + D.insec(nom) + '" transform="translate(' + n(X) + ' ' + n(Y) + ')"><rect class="prise" x="' + -(l || 60) / 2 + '" y="' + -(h || 60) / 2 + '" width="' + (l || 60) + '" height="' + (h || 60) + '" rx="16" fill="#fff" fill-opacity="0"/>' + s + '</g>'; };
  G.fleches = function (v) { return '<g class="appel"' + (v ? ' transform="rotate(90)"' : '') + '>' + p('M-27 0L-17-8V8ZM27 0L17-8V8Z', '#ffcf4a', S2) + '</g>'; };

  /* ---------- la main : cinq questions, une par doigt ---------- */
  G.QUESTIONS = [
    { id: 'qui', mot: 'Qui ?', nom: 'Qui l’a faite, et comment ?', c: '#ff8a6b' }, { id: 'quand', mot: 'Quand ?', nom: 'C’était quand ?', c: '#ffcf4a' }, { id: 'ou', mot: 'Où ?', nom: 'Où était l’appareil ?', c: '#74d08a' },
    { id: 'pourquoi', mot: 'Pourquoi ?', nom: 'Pourquoi me la montre-t-on ?', c: '#6db8f2' }, { id: 'autour', mot: 'Autour ?', nom: 'Qu’y a-t-il autour ?', c: '#c79bf2' }];
  G.ICO = {
    qui: function () { return c(0, -5, 7, '#fff', S2) + p('M-13 15C-13 3 13 3 13 15Z', '#fff', S2); },
    quand: function () { return c(0, 0, 14, '#fff', S2) + t('M0-8V0L6 4', 3); },
    ou: function () { return r(-16, -8, 32, 21, 5, '#fff', S2) + r(-7, -13, 14, 6, 2, '#fff', S2) + c(0, 2, 6.5, '#8fd3f4', S2); },
    pourquoi: function () { return p('M-15-12H15V7H0L-7 14V7H-15Z', '#fff', S2) + x(0, 4, 17, '?'); },
    autour: function () { return r(-7, -6, 14, 11, 1, '#8fd3f4', S2) + t('M-15-5V-13H-7M7-13H15V-5M15 5V13H7M-7 13H-15V5', 3.4); },
    main: function () { return t('M-10 4V-6M-4 2V-12M3 2V-13M9 4V-9', 8, E) + p('M-15 2C-15 18 14 18 14 0Z', E) + t('M-10 4V-6M-4 2V-12M3 2V-13M9 4V-9', 4, '#ffd9b0') + p('M-12 3C-12 14 11 14 11 2Z', '#ffd9b0'); },
    musee: function () { return p('M-17-5L0-16L17-5Z', '#fff', S2) + r(-15, 10, 30, 5, 1, '#fff', S2) + t('M-10-3V9M0-3V9M10-3V9', 3.4); },
    vrai: function () { return p('M-16 1L0-13L16 1M-11-2V14H11V-2', '#fff', S3) + p('M0 11C-9 4-5-2 0 2C5-2 9 4 0 11Z', '#e8607a'); }
  };
  var DOIGTS = G.DOIGTS = [[42, 150, 118, 226], [104, 70, 142, 190], [180, 42, 180, 190], [256, 66, 218, 190], [322, 124, 250, 208]];
  G.main = function (choisi, etat) {
    var s = e(182, 296, 92, 9, 'rgba(15,10,45,.3)'), chem = DOIGTS.map(function (q) { return 'M' + q[2] + ' ' + q[3] + 'L' + q[0] + ' ' + q[1]; }).join('');
    s += t(chem, 47, E) + p('M112 180C108 232 116 286 180 292C244 286 258 232 252 178C214 150 150 150 112 180Z', E, ' stroke="' + E + '" stroke-width="7"') + t(chem, 40, '#f8c196') + p('M112 180C108 232 116 286 180 292C244 286 258 232 252 178C214 150 150 150 112 180Z', 'url(#iPeau)');
    s += '<g data-g="paume" role="button" tabindex="0" aria-pressed="' + (choisi === 'paume') + '" aria-label="Toute la main : les grandes enquêtes">' + c(182, 226, 45, choisi === 'paume' ? '#fff' : '#fff3df', S3) + (choisi === 'paume' ? c(182, 226, 50, 'none', ' stroke="#ffcf4a" stroke-width="5"') : '') + a(182, 214, G.loupe(), 0.62) + x(182, 256, 15, 'Enquêter') + '</g>';
    G.QUESTIONS.forEach(function (q, i) {
      var d = DOIGTS[i], on = choisi === q.id;
      s += '<g data-g="' + q.id + '" role="button" tabindex="0" aria-pressed="' + on + '" aria-label="' + D.insec(q.nom) + '">' + r(d[0] - 36, d[1] - 36, 72, 80, 20, '#fff', ' fill-opacity="0"') + (on ? c(d[0], d[1], 35, 'none', ' stroke="#ffcf4a" stroke-width="6"') : '') + c(d[0], d[1], 29, q.c, S3) + a(d[0], d[1], G.ICO[q.id](), 1.05) + r(d[0] - 38, d[1] + 24, 76, 23, 11, on ? '#ffcf4a' : '#fffaf0', S2) + x(d[0], d[1] + 41, 15, q.mot)
        + (etat ? etat(q.id).map(function (f, k, l) { return c(d[0] + (k - (l.length - 1) / 2) * 14, d[1] + 55, 4.6, f ? '#ffcf4a' : '#fff', S2); }).join('') : '') + '</g>';
    });
    return s;
  };
  G.loupe = function () { return t('M12 12L28 28', 10, E) + t('M12 12L28 28', 5, '#c98a4c') + c(0, 0, 18, '#cdeefb', S3) + t('M-9-4Q-6-11 2-11', 3.4, '#fff'); };

  /* ---------- les objets ---------- */
  // le dinosaure en plastique, pieds en (0, 0), cent de haut
  G.dino = function () { return e(0, 0, 44, 5, 'rgba(30,20,60,.2)') + p('M-34-20C-62-16-74-32-70-46C-60-34-48-38-36-46C-26-60-10-62-4-66C-10-92 4-102 24-100C46-98 50-84 46-76C38-70 30-72 26-70C30-50 26-26 18-18V-2H4V-14H-12V-2H-28Z', '#5fc27a', S3) + p('M20-66C24-48 20-28 12-20C2-24 2-52 8-66Z', '#d9f2b8') + p('M-44-42L-38-58L-28-52L-22-68L-12-60L-8-78L0-70', '#ff9d4d', S2) + c(26, -87, 5, '#fff', S2) + c(27.500, -87, 2.300, E) + t('M32-78Q40-76 45-79', 2.600) + t('M20-46Q32-44 32-36', 6.500, E) + t('M20-46Q32-44 32-36', 3, '#5fc27a'); };
  G.appareil = function () { return p('M-14 34L0 2L14 34M0 2V34', 'none', ' stroke="' + E + '" stroke-width="4" stroke-linecap="round"') + r(-17, -14, 30, 22, 5, '#4a56a8', S2) + r(-11, -20, 12, 7, 2, '#4a56a8', S2) + r(12, -10, 10, 14, 2, '#8fd3f4', S2) + c(-9, -6, 2.600, '#ff6f61'); };
  G.soleil = function () { var s = '', i, g; for (i = 0; i < 8; i++) { g = i * Math.PI / 4; s += t('M' + n(Math.cos(g) * 19) + ' ' + n(Math.sin(g) * 19) + 'L' + n(Math.cos(g) * 25) + ' ' + n(Math.sin(g) * 25), 4, '#ffcf4a'); } return s + c(0, 0, 15, '#ffd75e', S3) + t('M-7-3Q-5-8 0-9', 3, '#fff'); };
  G.parapluie = function (X, Y) { return a(X, Y, t('M0 0V58Q0 66-7 64', 4.400, E) + p('M-46 4C-42-34 42-34 46 4Q34-4 23 4Q11-4 0 4Q-11-4-23 4Q-34-4-46 4Z', '#e8607a', S3) + p('M-23 4Q-16-22 0-25Q16-22 23 4Q11-4 0 4Q-11-4-23 4Z', '#ff9db0') + t('M0-25V-31', 4)); };
  function goutte(X, Y) { return p('M' + X + ' ' + (Y - 8) + 'q6 9 0 12q-6-3 0-12Z', '#4fa9e0', D.S2.replace('2.2', '1.2')); }
  G.lampadaire = function () { return e(0, 0, 11, 3, 'rgba(30,20,60,.2)') + r(-6, -6, 12, 7, 2, '#4a56a8', S2) + r(-2.500, -80, 5, 76, 2, '#4a56a8', S2) + p('M-9-82H9L6-98H-6Z', '#ffe27a', S2) + p('M-9-98H9L0-106Z', '#4a56a8', S2); };
  G.sapin = function () { return r(-4, -14, 8, 14, 1, '#94602f', S2) + p('M-26-12L-10-36H-18L-6-56H-12L0-80L12-56H6L18-36H10L26-12Z', '#2f8a5e', S2); };
  G.poisson = function () { return p('M34-8C22-30-14-32-34-6C-14 18 22 16 34-4L52-22Q46-6 52 12Z', '#4fb6d8', S3) + p('M-34-6C-14 18 22 16 34-4C10 6-14 4-34-6Z', '#d3f1f6') + c(-19, -9, 5, '#fff', S2) + c(-20, -9, 2.400, E) + t('M-6-20Q0-8-6 4M6-18Q12-8 8 2', 2.600, '#2d7fa6') + p('M-2-24Q8-36 18-22Z', '#2d7fa6', S2); };
  G.gateau = function () { return e(0, 0, 24, 4, 'rgba(30,20,60,.18)') + r(-20, -16, 40, 16, 4, '#f7b7c6', S2) + r(-15, -30, 30, 15, 4, '#fff3df', S2) + t('M-20-10q5 5 10 0t10 0t10 0t10 0', 3, '#fff') + t('M0-30V-40', 3.400, '#6db8f2') + p('M0-48q4 5 0 8q-4-3 0-8Z', '#ffcf4a', S2); };
  // l'arbre au fil des mois : nu et blanc, en fleurs, vert, roux
  G.arbreMois = function (m) {
    var q = O.saison(m), nu = q === 0, f = ['', '#f7b3c8', '#5fae57', '#e8873a'][q], s = e(0, 0, 40, 5, 'rgba(30,20,60,.18)') + p('M-8 0L-5-44L-26-70M5-44L26-72M8 0L5-44M0-44V-84', 'none', ' stroke="' + E + '" stroke-width="10" stroke-linecap="round" stroke-linejoin="round"') + p('M-8 0L-5-44H5L8 0Z', '#94602f', S2) + t('M-4-44L-26-70M4-44L26-72M0-44V-84', 6, '#94602f');
    if (!nu) { s += p('M0-126C34-126 44-100 36-86C54-74 46-42 16-44H-16C-46-42-54-74-36-86C-44-100-34-126 0-126Z', f, S3) + t('M-20-104Q-10-116 4-114M-30-66Q-26-76-14-76', 4, '#fff', ' opacity=".5"'); if (q === 1) s += [[-20, -90], [6, -104], [22, -84], [-4, -72], [26, -60], [-28, -58]].map(function (z) { return c(z[0], z[1], 4.500, '#fff') + c(z[0], z[1], 1.700, '#ffcf4a'); }).join(''); if (q === 3) s += [[-34, 2], [-16, 6], [20, 5], [38, 1]].map(function (z) { return e(z[0], z[1], 6, 3, '#e8873a', S2); }).join(''); }
    else s += t('M-26-70l-6-10M26-72l8-8M0-84l-8-9M0-84l8-10', 4, '#94602f') + t('M-27-73L-8-52M27-75L8-52', 3, '#fff') + e(0, 0, 44, 7, '#fff', S2);
    return s;
  };
  G.paysage = function (m) { var q = O.saison(m); return r(-200, -200, 800, 700, 0, q === 0 ? 'url(#iGris)' : 'url(#vCiel)') + p('M-200 150Q60 120 180 146T600 140V500H-200Z', ['#ffffff', '#a8dc78', '#8ccb68', '#d9c277'][q], S2) + (q === 0 ? [[30, 30], [80, 70], [140, 24], [172, 92], [20, 110], [110, 120]].map(function (z) { return c(z[0], z[1], 3.400, '#fff'); }).join('') : '') + a(90, 158, G.arbreMois(m), 1); };

  /* ---------- les ombres couchées sur l'herbe ---------- */
  G.ombre = function (X, Y, h, angle, o) { var l = O.ombre(h, angle) * 0.92, b = Math.abs(l) * 0.2 + 3, w = h * 0.13; o = o || {}; return p('M' + n(X) + ' ' + n(Y - w * 0.5) + 'L' + n(X + l) + ' ' + n(Y + b - w) + 'Q' + n(X + l * 1.12) + ' ' + n(Y + b) + ' ' + n(X + l) + ' ' + n(Y + b + w) + 'L' + n(X) + ' ' + n(Y + w * 0.5) + 'Z', o.f || 'rgba(25,20,60,.42)', o.o || ''); };
  G.pointille = function (X, Y, h, angle, ok) { return G.ombre(X, Y, h, angle, { f: ok ? 'rgba(116,208,138,.45)' : 'none', o: ' stroke="' + (ok ? '#1f7a45' : '#fff') + '" stroke-width="3" stroke-dasharray="' + (ok ? 'none' : '7 5') + '" stroke-linejoin="round"' }); };

  /* ---------- les mondes à cadrer : 360 × 240. boites : ce qu'on voit ou non ---------- */
  function pre(sol) { return D.dehors(sol || 172); }
  function siege(X, Y, qui, i) { return a(X, Y, r(-17, -24, 34, 34, 7, '#c2483d', S2) + (qui ? D.tete(qui, i % 3 ? 'content' : 'content2', 0.42) : '') + r(-19, 8, 38, 13, 5, '#a5362f', S2)); }
  var PUBLIC = { '0-0': 'chat', '1-0': 'ours', '2-0': 'lapin', '0-1': 'souris', '1-1': 'renard', '2-1': 'poule' };
  G.SIEGES = []; for (var li = 0; li < 4; li++) for (var co = 0; co < 7; co++) G.SIEGES.push({ x: 42 + co * 46, y: 46 + li * 50, qui: PUBLIC[co + '-' + li] || '' });
  G.MONDES = {
    pluie: { boites: { chat: [66, 98, 92, 110], ours: [240, 18, 100, 116] }, debut: { x: 26, y: 88, l: 176 }, s: function () {
      return pre(178) + D.fleurs([[20, 214], [44, 224], [176, 220], [200, 210], [150, 228]]) + r(236, 128, 124, 112, 3, 'url(#vMur)', S3) + r(262, 160, 34, 40, 4, '#a9dcf2', S2) + t('M279 160V200', 2) + r(226, 124, 140, 9, 2, 'url(#vBois)', S2) + D.hab('ours', 296, 124, 0.84, 'content')
        + a(246, 72, t('M10 6Q22-4 22 12', 5, E) + p('M-10-6H12V18H-10Z', '#4a8fd6', S2) + p('M-10 2L-26-10L-30-4L-10 12Z', '#4a8fd6', S2) + t('M-32-14L-26 0', 5), 1, -18)
        + [[206, 78], [190, 92], [172, 86], [160, 108], [146, 92], [132, 78], [116, 84], [98, 72], [84, 88], [64, 96], [50, 112], [176, 122], [182, 152], [166, 140], [56, 142], [44, 164], [170, 176], [58, 184], [190, 186]].map(function (q) { return goutte(q[0], q[1]); }).join('') + D.hab('chat', 112, 206, 0.76, 'oh') + G.parapluie(124, 128); } },
    course: { boites: { loup: [74, 84, 74, 122], lapin: [176, 100, 60, 106], arrivee: [262, 44, 94, 84] }, debut: { x: 70, y: 82, l: 180 }, s: function () {
      return pre(168) + p('M-20 200Q180 184 380 200V226Q180 212-20 226Z', '#e9cf9c', S2) + D.hab('souris', 28, 210, 0.72, 'bravo') + D.hab('loup', 111, 208, 0.88, 'bravo') + D.hab('lapin', 206, 208, 0.84, 'bravo') + t('M70 150h-14M68 166h-20M170 160h-10', 3.400, '#fff')
        + r(268, 60, 6, 150, 2, '#7d7264', S2) + r(344, 60, 6, 150, 2, '#7d7264', S2) + r(262, 44, 94, 30, 6, '#ffcf4a', S3) + x(309, 65, 18, 'Arrivée') + D.hab('poule', 296, 170, 0.5, 'bravo') + D.hab('canard', 326, 170, 0.5, 'bravo'); } },
    salle: { boites: {}, debut: { x: 14, y: 14, l: 148 }, s: function () { return r(-200, -200, 800, 700, 0, '#5b3f7a') + [0, 1, 2, 3].map(function (i) { return r(-200, 66 + i * 50, 800, 8, 0, '#46305f'); }).join('') + G.SIEGES.map(function (q, i) { return siege(q.x, q.y, q.qui, i); }).join(''); } },
    gateau: { boites: { renard: [140, 78, 86, 130], fete: [246, 20, 108, 190] }, debut: { x: 70, y: 70, l: 170 }, s: function () {
      return D.dedans().replace(/y="236"/, 'y="190"').replace(/y="230"/, 'y="184"') + D.hab('poule', 104, 214, 0.86, 'bravo') + D.hab('renard', 178, 216, 0.88, 'content2') + a(206, 172, G.gateau(), 0.95) + r(250, 160, 104, 10, 3, '#fff', S2) + r(258, 170, 6, 48, 2, 'url(#vBois)', S2) + r(340, 170, 6, 48, 2, 'url(#vBois)', S2) + D.hab('souris', 282, 158, 0.6, 'bravo') + D.hab('ours', 324, 158, 0.5, 'bravo') + p('M240 20Q300 46 366 18V46Q300 74 240 48Z', '#ffcf4a', S2) + D.ecrit(302, 46, 13, 'Bon anniversaire !', 30)
        + [[256, 90, '#e8607a'], [352, 84, '#4a8fd6']].map(function (q) { return t('M' + q[0] + ' ' + (q[1] + 16) + 'q5 18-2 40', 2) + e(q[0], q[1], 13, 16, q[2], S2); }).join(''); } },
    neige: { boites: {}, debut: { x: 40, y: 40, l: 280 }, s: function () {
      return r(-200, -200, 800, 700, 0, 'url(#iGris)') + p('M-200 104H600V170H-200Z', 'url(#iMer)', S2) + t('M20 124q10-7 20 0t20 0M150 140q10-7 20 0t20 0M270 122q10-7 20 0t20 0', 3, '#e2f5ff') + p('M-200 158Q60 140 190 160T600 152V500H-200Z', '#fff', S2) + r(118, 92, 5, 112, 2, '#fff', S2) + p('M60 112C66 60 176 60 182 112Q150 100 121 112Q90 100 60 112Z', '#e8607a', S3) + p('M64 96C78 58 164 58 178 96Q160 84 144 92Q120 78 100 92Q82 84 64 96Z', '#fff', S2) + D.hab('canard', 230, 208, 0.86, 'content2', { hab: '#4a8fd6' }) + t('M212 176Q230 186 248 176M246 178L252 198', 7, '#e8607a')
        + p('M80 214C74 194 116 194 110 214Z', '#dfe9f4', S2) + p('M284 214C276 188 340 188 332 214Z', '#dfe9f4', S2) + r(302, 178, 10, 16, 2, '#dfe9f4', S2) + [[20, 40], [60, 70], [96, 24], [150, 50], [200, 30], [214, 84], [262, 60], [300, 26], [340, 78], [30, 180], [190, 186], [280, 160], [40, 220], [340, 200]].map(function (q) { return c(q[0], q[1], 4, '#fff', ' stroke="#aebdd4" stroke-width="1"'); }).join(''); } },
    marche: { boites: { canard: [110, 60, 100, 100], file: [236, 100, 110, 110] }, debut: { x: 60, y: 44, l: 200 }, s: function () {
      return pre(160) + D.maison(44, 176, 0.9) + p('M92 70L108 40H218L234 70Z', '#fff', S3) + p('M92 70L108 40H126L118 70ZM144 70L146 40H164L170 70ZM196 70L182 40H200L222 70Z', '#e8607a') + p('M92 70L108 40H218L234 70Z', 'none', S3) + D.hab('canard', 162, 168, 0.8, 'content2') + r(100, 72, 5, 130, 1, 'url(#vBois)', S2) + r(222, 72, 5, 130, 1, 'url(#vBois)', S2) + r(94, 150, 138, 52, 4, 'url(#vBois)', S3) + a(118, 150, G.gateau(), 0.62) + a(206, 150, G.gateau(), 0.62) + D.hab('souris', 262, 212, 0.74, 'content2') + D.hab('grenouille', 304, 212, 0.74, 'content2') + D.hab('lapin', 342, 212, 0.74, 'content2'); } }
  };
  G.monde = function (k, avant) { return G.MONDES[k].s(avant); };      // avant : la première copie, celle d’avant la ruse
  // le monde entier, assombri hors du cadre, avec sa poignée
  G.cadrer = function (k, q) {
    var h = O.haut(q); return G.monde(k) + p('M-300-300H700V600H-300ZM' + n(q.x) + ' ' + n(q.y) + 'V' + n(q.y + h) + 'H' + n(q.x + q.l) + 'V' + n(q.y) + 'Z', 'rgba(20,14,55,.66)', ' fill-rule="evenodd"') + '<g data-p="cadre" role="button" tabindex="0" aria-label="Déplacer le cadre">' + r(q.x, q.y, q.l, h, 2, 'rgba(255,255,255,0)', ' stroke="#fff" stroke-width="5"') + t('M' + n(q.x) + ' ' + n(q.y + 22) + 'V' + n(q.y) + 'H' + n(q.x + 22) + 'M' + n(q.x + q.l - 22) + ' ' + n(q.y) + 'H' + n(q.x + q.l) + 'V' + n(q.y + 22) + 'M' + n(q.x) + ' ' + n(q.y + h - 22) + 'V' + n(q.y + h) + 'H' + n(q.x + 22), 7, '#ffcf4a') + '</g>'
      + '<g data-p="coin" role="button" tabindex="0" aria-label="Agrandir ou rétrécir le cadre" transform="translate(' + n(q.x + q.l - 17) + ' ' + n(q.y + h - 17) + ')">' + r(-45, -45, 62, 62, 14, '#fff', ' class="prise" fill-opacity="0"') + c(0, 0, 17, '#ffcf4a', S3) + t('M-6-6L6 6M-7-1V-7H-1M7 1V7H1', 3.200) + '</g>';
  };
  /* ---------- vu de côté, et ce que voit l'appareil ---------- */
  G.X0 = 30; G.xDe = function (d) { return G.X0 + d / 2; }; G.dDe = function (X) { return (X - G.X0) * 2; };
  // o : { ami, tAmi, dAmi, objet: 'dino' ou 'poisson', t, d, rayons, regle }
  G.chose = function (o) { return o.objet === 'poisson' ? a(0, -50, G.poisson(), 1.55) : G.dino(); };
  G.viseur = function (o, X, Y, l, h) {
    var hz = h * 0.53, hA = O.paraitre(o.tAmi, o.dAmi), hJ = O.paraitre(o.t, o.d), k = h / 150, ami = a(l * 0.66, hz + O.pied(o.dAmi) * k, D.bete(o.ami, o.objet === 'poisson' ? 'bravo' : 'oh'), hA * k / 100), objet = a(l * 0.36, hz + O.pied(o.d) * k, G.chose(o), hJ * k / 100);
    return G.photo(X, Y, l, h, [0, 0, l, h], r(-10, -10, l + 20, h + 20, 0, 'url(#vCiel)') + D.nuage(l * 0.2, 26, 0.6) + D.nuage(l * 0.84, 18, 0.5) + p('M-10 ' + n(hz) + 'H' + (l + 10) + 'V' + (h + 10) + 'H-10Z', 'url(#vPre)', S2) + (o.d > o.dAmi ? objet + ami : ami + objet));
  };
  G.cote = function (o, Y) {
    var xa = G.xDe(o.dAmi), xj = G.xDe(o.d), oeil = [G.X0 + 14, Y - O.OEIL / 2], s = r(-900, Y, 2160, 10, 0, '#74c07a', S2) + r(-900, Y + 8, 2160, 900, 0, '#3f7a56');
    if (o.rayons) { var m = (Y - o.t / 2 - oeil[1]) / (xj - oeil[0]), bas = (Y - oeil[1]) / (xj - oeil[0]); s += p('M' + n(oeil[0]) + ' ' + n(oeil[1]) + 'L' + n(xa) + ' ' + n(oeil[1] + m * (xa - oeil[0])) + 'V' + n(Math.min(Y, oeil[1] + bas * (xa - oeil[0]))) + 'Z', 'rgba(255,207,74,.28)', ' stroke="#ffcf4a" stroke-width="2" stroke-dasharray="6 4"'); }
    if (o.regle) { for (var i = 0; i <= 600; i += 100) s += t('M' + G.xDe(i) + ' ' + (Y + 12) + 'v8', 2.400, '#fff') + (i % 200 ? '' : x(G.xDe(i) + (i ? 0 : 4), Y + 34, 13, i ? i : '0 cm', ' fill="#fff"')); }
    s += a(xa, Y, D.bete(o.ami, 'content'), o.tAmi / 200) + a(G.X0, Y - 20, G.appareil(), 0.62);
    return s + G.prise(o.objet === 'poisson' ? 'Le poisson, à approcher ou éloigner' : 'Le dinosaure, à approcher ou éloigner', 'jouet', xj, Y - 14, a(0, 14, G.chose(o), Math.max(0.2, o.t / 200)) + a(0, -34, G.fleches(), 0.8), 62, 74);
  };
  R.Epreuves = G; if (typeof module !== 'undefined' && module.exports) module.exports = G;
})(typeof window !== 'undefined' ? window : globalThis);
