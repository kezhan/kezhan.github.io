/* Les affiches de l'accueil, les frises de chaque peuple, et les petites images des mots et des réponses (repère 64 sur 64). */
window.Vignettes = (function () {
  'use strict';
  var D = window.Pantins, P = D.P, L = D.T, C = D.C, E = D.E, R = D.R, G = D.G, rep = D.rep, N = '#2b2230', S = ' stroke="' + N + '" stroke-width="2" stroke-linejoin="round"';
  function tete(x, y, c, v) { return P('M' + (x - 11) + ' ' + (y + 34) + 'C' + (x - 11) + ' ' + (y + 12) + ' ' + (x + 11) + ' ' + (y + 12) + ' ' + (x + 11) + ' ' + (y + 34) + 'Z', c, S) + C(x, y + 6, 8, v || '#d9a27a', S); }
  function soleil(x, y, r, c) { return rep(10, function (i) { return G('translate(' + x + ' ' + y + ') rotate(' + i * 36 + ')', P('M-3 ' + -(r + 2) + 'L0 ' + -(r + 10) + ' 3 ' + -(r + 2) + 'Z', c || '#f0a020')); }) + C(x, y, r, c || '#f6b92f', S); }
  var I = {
    fil: function () { return L('M6 56C20 60 18 44 30 46', '#c8372d', 4) + C(38, 32, 19, '#d8453a', S) + L('M22 24Q38 14 54 26M20 34Q38 22 57 36M24 44Q40 30 54 44M30 16Q22 32 32 49M46 15Q54 32 44 50', '#8e1f1a', 2); },
    dedale: function () { return R(6, 6, 52, 52, '#f3dcae', 5, S) + L('M32 6V16H16V48H48V24H32V38M58 32H48M24 24V40H40V32', '#a34a26', 4); },
    mer: function () { return C(32, 32, 27, '#bfe3ef', S) + P('M6 34Q12 28 19 34T32 34 45 34 58 34C56 50 46 59 32 59S8 50 6 34Z', '#2878a8') + L('M12 45Q18 40 24 45T36 45 48 45', '#fff', 2.5) + P('M28 32V12L44 30Z', '#fff', S) + P('M18 32H48L42 39H24Z', '#a34a26', S); },
    promesse: function () { return P('M4 34L18 26 34 32 46 28 60 36 48 48 34 52 20 48Z', '#d9a27a', S) + P('M4 28L16 24 18 46 6 50Z', '#3a6ea5', S) + P('M60 28L50 26 46 46 58 50Z', '#c8372d', S) + L('M28 38L36 42M26 43L33 47', N, 2); },
    coeur: function () { return P('M32 56C8 38 6 26 10 18 16 8 28 10 32 20 36 10 48 8 54 18 58 26 56 38 32 56Z', '#dc4a5a', S) + L('M17 24C18 19 22 17 25 18', '#fff', 3); },
    gens: function () { return tete(15, 20, '#1f9c92', '#a86a42') + tete(49, 20, '#e08a2c', '#f0c39a') + tete(32, 14, '#8a4fb0', '#6e452c'); },
    balance: function () { return L('M32 10V54M18 56H46M10 18H54', N, 4) + P('M2 36H22L12 46Z', '#e8b23a', S) + P('M42 36H62L52 46Z', '#e8b23a', S) + L('M12 18L4 36M12 18L20 36M52 18L44 36M52 18L60 36', N, 1.8) + C(32, 10, 4, '#e8b23a', S); },
    cadeau: function () { return R(10, 26, 44, 32, '#2a7f9e', 4, S) + R(6, 18, 52, 12, '#3fa2c2', 3, S) + R(28, 18, 8, 40, '#f2c14e') + P('M32 18C16 16 14 4 24 6 30 7 32 14 32 18 32 14 34 7 40 6 50 4 48 16 32 18Z', '#f2c14e', S); },
    oasis: function () { return C(32, 32, 28, '#ffe0a0', S) + soleil(48, 16, 6) + E(32, 48, 20, 7, '#3b9fc4', S) + L('M24 46C24 34 26 28 30 20', '#8a5a2e', 5) + L('M30 20C22 12 14 14 11 21M30 20C24 22 20 27 20 34M30 20C38 12 46 18 48 26M30 20C38 22 40 28 39 35', '#2f8a4a', 4.5); },
    bulle: function () { return P('M8 14H56V44H30L18 56V44H8Z', '#fff', S) + L('M16 24H48M16 33H40', '#7a5aa8', 4); },
    gateau: function () { return rep(12, function (i) { return C(32 + 22 * Math.cos(i * Math.PI / 6), 32 + 22 * Math.sin(i * Math.PI / 6), 7, '#c97b2e', S); }) + C(32, 32, 23, '#e09a46') + C(32, 32, 14, 'none', ' stroke="#9a531a" stroke-width="2.5"') + L('M32 22V42M22 32H42M25 25L39 39M39 25L25 39', '#9a531a', 2.5); },
    robot: function () { return P('M4 52Q32 38 60 52V60H4Z', '#cfd0d8', S) + R(18, 26, 28, 14, '#e8b23a', 3, S) + R(2, 20, 16, 9, '#2c5a9a', 1, S) + R(46, 20, 16, 9, '#2c5a9a', 1, S) + L('M32 26V12M26 10H38', N, 3) + C(22, 44, 6, '#555a6a', S) + C(42, 44, 6, '#555a6a', S); },
    lapin: function () { return C(32, 32, 28, '#ffe9a8', S) + E(26, 18, 4, 12, '#fff', S) + E(37, 18, 4, 12, '#fff', S) + C(32, 36, 14, '#fff', S) + C(27, 34, 2, N) + C(37, 34, 2, N) + L('M29 41Q32 44 35 41', N, 2); },
    soleil: function () { return soleil(32, 32, 17) + C(26, 30, 2, N) + C(38, 30, 2, N) + L('M26 37Q32 42 38 37', N, 2.2); },
    lune: function () { return C(32, 32, 28, '#2d3466', S) + P('M42 12A22 22 0 1 0 50 44 18 18 0 1 1 42 12Z', '#ffeaa0', S) + C(48, 24, 1.800, '#fff') + C(52, 34, 1.500, '#fff'); },
    avatar: function () { return R(6, 10, 52, 40, '#394a6b', 6, S) + R(11, 15, 42, 30, '#a6dcef', 3) + C(32, 26, 7, '#e0a060', S) + P('M19 45C19 34 45 34 45 45Z', '#e06a2c', S) + L('M22 57H42M32 50V57', N, 4); },
    lampe: function () { return C(32, 26, 20, '#fff0a8') + P('M32 8C40 20 40 28 32 34 24 28 24 20 32 8Z', '#f08a24', S) + P('M32 20C36 26 35 30 32 33 29 30 28 26 32 20Z', '#ffe27a') + P('M6 36H58C54 52 44 56 32 56S10 52 6 36Z', '#b5562c', S) + L('M14 44l5 5 5 -5 5 5 5 -5 5 5 5 -5 5 5', '#ffd27a', 2.5); },
    ombre: function () { return R(6, 6, 52, 44, '#ffdf8e', 3, S) + P('M26 48L30 34 22 30 14 22 17 19 27 26 30 24C24 18 28 10 34 12 40 13 40 21 36 24L42 27 50 18 53 21 43 33 38 34 42 48 36 48 34 38 31 48Z', '#7a2a1a') + L('M34 38V60', '#8a5a2e', 3); },
    montagne: function () { return P('M4 56L24 18 34 34 42 22 60 56Z', '#5a8a45', S) + P('M24 18L17 31 24 29 30 33 32 31Z', '#fff', S) + P('M8 58Q20 50 32 58T60 56V60H8Z', '#8fc4d8'); },
    araignee: function () { return L('M32 0V22', '#8a6a2a', 2) + L('M24 34Q10 22 4 34M24 38Q10 34 6 46M26 42Q16 46 14 58M40 34Q54 22 60 34M40 38Q54 34 58 46M38 42Q48 46 50 58', N, 3.2) + C(32, 38, 13, '#e8a92e', S) + C(32, 24, 8, '#c2451f', S) + C(29, 23, 1.800, '#fff') + C(35, 23, 1.800, '#fff') + L('M25 34H39M24 40H40', N, 2.5); },
    bateau: function () { return C(32, 32, 28, '#cfe8ef', S) + P('M8 40H56L48 52H16Z', '#8a4a26', S) + L('M32 40V10M20 40V18', N, 3) + P('M33 12Q50 20 33 34Z', '#fff4dc', S) + P('M19 20Q6 28 19 36Z', '#fff4dc', S) + L('M6 55Q14 50 22 55T38 55 56 54', '#2878a8', 3); },
    loupe: function () { return L('M40 40L56 56', '#8a4a26', 8) + C(26, 26, 19, '#d4f0f6', S) + E(26, 28, 6, 5, N) + L('M20 24L13 20M20 29L12 31M32 24L39 20M32 29L40 31', N, 2.4); },
    livre: function () { return P('M4 14C14 8 26 10 32 16 38 10 50 8 60 14V50C50 45 38 47 32 53 26 47 14 45 4 50Z', '#fff6e0', S) + L('M32 16V53', N, 2) + L('M11 22Q19 19 26 23M11 31Q19 28 26 32M38 23Q46 19 53 22M38 32Q46 28 53 31', '#b0562c', 2.5); },
    jour: function () { return R(8, 10, 48, 46, '#fff', 5, S) + P('M8 24V15Q8 10 13 10H51Q56 10 56 15V24Z', '#3a6ea5', S) + L('M20 6V15M44 6V15', N, 4) + G('translate(32 41) scale(.62) translate(0 6)', D.marteau()); },
    eclair: function () { return P('M12 28C4 26 6 14 16 16 20 4 38 4 42 14 54 10 62 24 52 30Z', '#8b93a8', S) + P('M34 26L20 44H30L24 60 44 38H34L40 26Z', '#ffd23a', S); },
    nuage: function () { return P('M12 40C0 38 4 22 16 25 20 8 42 8 45 22 60 18 64 38 52 40Z', '#5d6880', S) + L('M18 46L14 56M30 46L26 58M42 46L38 56', '#3a8ec4', 3.500); },
    masque: function () { return P('M8 16Q32 6 56 16C58 42 46 56 32 58 18 56 6 42 8 16Z', '#f2c14e', S) + P('M15 28Q22 22 28 29 22 34 15 28Z', '#fff', S) + P('M36 29Q42 22 49 28 42 34 36 29Z', '#fff', S) + P('M20 41Q32 46 44 41 40 52 32 52T20 41Z', '#a8231b', S); },
    cacao: function () { return G('rotate(-32 32 32)', E(32, 32, 13, 27, '#a8552a', S) + L('M32 6V58M25 10Q20 32 25 54M39 10Q44 32 39 54', '#5d2a14', 2.2)) + E(50, 48, 8, 6, '#5d2a14', S) + L('M46 48H54', '#c98a5a', 1.500) + E(14, 14, 8, 6, '#5d2a14', S); },
    balle: function () { return C(32, 32, 28, '#f0dcb0', S) + G('translate(32 32) scale(1.05)', D.balle()); },
    mais: function () { return P('M32 4C44 12 46 38 32 58 18 38 20 12 32 4Z', '#f6c63a', S) + rep(7, function (i) { return rep(3, function (j) { return C(25 + j * 7, 14 + i * 6, 2.500, '#d98f1a'); }); }) + P('M32 60C12 54 10 34 16 24 18 40 24 46 32 60Z', '#4f9a45', S) + P('M32 60C52 54 54 34 48 24 46 40 40 46 32 60Z', '#4f9a45', S); },
    moustique: function () { return C(32, 32, 28, '#ffe9c4', S) + G('translate(32 34) scale(1.35)', D.moustique()); },
    poisson: function () { return P('M4 32C16 10 38 12 46 28L60 16V48L46 36C38 52 16 54 4 32Z', '#1f8c8a', S) + C(15, 29, 3, '#fff', S) + L('M26 20Q32 32 26 44M34 22Q39 32 34 42', '#fff', 2.500); },
    interdit: function () { return C(32, 32, 26, '#fff', S) + C(32, 32, 21, 'none', ' stroke="#c8372d" stroke-width="7"') + L('M17 17L47 47', '#c8372d', 7); },
    tatau: function () { return R(10, 8, 44, 48, '#d9a27a', 14, S) + rep(3, function (j) { return rep(4, function (i) { return P('M' + (14 + i * 9.300) + ' ' + (24 + j * 13) + 'l4.600 -9 4.600 9Z', N); }); }) + L('M12 50H52', N, 3); },
    horloge: function () { return C(32, 32, 27, '#fff', S) + C(32, 32, 27, 'none', ' stroke="#8a4fb0" stroke-width="5"') + L('M32 32V15M32 32L44 38', N, 4) + C(32, 32, 3.500, N) + L('M32 9V12M55 32H52M32 55V52M9 32H12', N, 3); }
  };
  function image(k) { return '<svg viewBox="0 0 64 64" aria-hidden="true">' + (I[k] || I.livre)() + '</svg>'; }

  /* ---------- les affiches (repère 200 sur 200, les personnages ont les pieds en bas) ---------- */
  function f(k, s) { return '<svg viewBox="0 0 200 200" preserveAspectRatio="xMidYMid slice" aria-hidden="true">' + G('translate(-100 -50)', D.fond(k)) + s + '</svg>'; }
  function a(x, y, s, d) { return G('translate(' + x + ' ' + y + ') scale(' + s + ')', d); }
  var F = {
    ariane: function () { return f('ariane', R(-60, 178, 320, 60, '#201713') + L('M20 178V60H60V120H100V36H180V178', '#201713', 7) + L('M46 150C70 176 96 132 122 152S150 160 152 128', '#ffd34a', 5) + a(48, 178, 0.98, D.thesee({ bD: [96, -20], bG: [20, 30], jD: [18, 4], jG: [-16, 6] })) + a(150, 178, 0.98, '<g transform="scale(-1 1)">' + D.minotaure({ bD: [100, -30], bG: [70, -40] }) + '</g>')); },
    isis: function () { return f('isis', C(100, 74, 56, '#f2b632', ' stroke="#241b16" stroke-width="2"') + R(-60, 176, 320, 60, '#2b8f8c') + a(100, 182, 1.2, D.isis({ bD: [80, 0], bG: [-80, 0] }, true))); },
    yi: function () { return f('yi', a(158, 44, 0.72, D.soleilY(26) + D.corbeau(0.8)) + a(110, 28, 0.5, D.soleilY(26) + D.corbeau(0.8)) + a(176, 104, 0.5, D.soleilY(26) + D.corbeau(0.8)) + a(40, 60, 0.7, D.nuageY()) + D.montY(20, 200, 90, 60, '#d9443a') + D.montY(180, 200, 90, 80, '#cf3b32') + a(82, 190, 1.05, D.yi({ bD: [128, 0], bG: [120, 0], jD: [24, 0], jG: [-22, 0] }))); },
    hanuman: function () { return f('hanuman', P('M-60 168Q-30 152 0 168T60 168 120 168 180 168 240 168V260H-60Z', '#1f7f96', ' stroke="#231512" stroke-width="2"') + P('M-60 184Q-30 170 0 184T60 184 120 184 180 184 240 184V260H-60Z', '#17647a') + G('translate(74 158) rotate(18)', G('scale(1.12)', D.hanuman({ bD: [150, 10], bG: [40, 30], jD: [40, 20], jG: [-30, 40] })))); },
    ananse: function () { return f('ananse', L('M100 -20V80', '#ffe08a', 2.500) + G('translate(100 150)', G('scale(1.3)', D.ananse())) + G('translate(100 200) scale(.7)', D.coffret(true))); },
    thor: function () { return f('thor', D.montT(30, 190, 90, 110, '#8296a0') + D.montT(176, 190, 90, 140, '#7a8f9a') + R(-60, 182, 320, 60, '#26323f') + a(94, 188, 1.28, D.thor({ bD: [62, 40], bG: [40, 50] }, { torse: D.robeT() + D.colliersT(), tete: D.voileT(), main: G('scale(.8)', D.marteau()) }))); },
    jumeaux: function () { return f('jumeaux', D.gradins(-20, 186, 240, 5) + R(-60, 184, 320, 60, '#c2451f', 0, ' stroke="#231712" stroke-width="2"') + a(60, 186, 1.02, D.jumeau(0, { bD: [130, 10], bG: [40, 40] })) + a(140, 186, 1.02, G('scale(-1 1)', D.jumeau(1, { bD: [130, 10], bG: [40, 40] }))) + a(100, 42, 1.1, D.balle())); },
    maui: function () { return f('maui', a(138, 66, 0.92, D.soleilM('fache')) + R(-60, 184, 320, 60, '#1a1310') + L('M66 118Q90 60 106 40M66 118Q110 120 128 104', '#1a1310', 9) + L('M66 118Q90 60 106 40M66 118Q110 120 128 104', '#c79a5a', 6) + a(48, 188, 1.12, D.homme({ bD: [120, 10], bG: [90, 30], jD: [22, 0], jG: [-22, 0] }, { plume: 1, cape: 1 }))); }
  };
  /* ---------- les frises : une bande qui se répète en haut et en bas de la scène ---------- */
  var B = {
    ariane: ['#c9642f', L('M0 14H24M2 11V3H18V9H9V6', '#201713', 2.2)], isis: ['#f0dfb4', R(1, 2, 5, 12, '#2b6fa3') + R(9, 2, 5, 12, '#c8452e') + R(17, 2, 5, 12, '#2f9a78')],
    yi: ['#b8322a', L('M0 12C6 12 8 4 12 4S20 8 15 10 24 12 24 12', '#f4d58a', 2)], hanuman: ['#7a1f2a', C(12, 8, 5, '#f2a52c') + C(12, 8, 2, '#7a1f2a') + C(0, 8, 2, '#f7e3b0') + C(24, 8, 2, '#f7e3b0')],
    ananse: ['#1f1a17', R(0, 0, 12, 8, '#f0b429') + R(12, 8, 12, 8, '#2f8a4a') + R(4, 10, 4, 6, '#c8372d') + R(16, 0, 4, 6, '#c8372d')], thor: ['#26323f', L('M0 4C8 4 16 12 24 12M0 12C8 12 16 4 24 4', '#d9b56a', 3)],
    jumeaux: ['#fff6e0', L('M0 13H4V9H8V5H16V9H20V13H24', '#c2451f', 3)], maui: ['#1a1310', P('M0 16L6 4 12 16ZM12 16L18 4 24 16Z', '#f8eedb') + R(0, 0, 24, 2, '#a8231b')]
  };
  function frise(k) { return 'url("data:image/svg+xml,' + encodeURIComponent('<svg xmlns="http://www.w3.org/2000/svg" width="24" height="16" viewBox="0 0 24 16"><rect width="24" height="16" fill="' + B[k][0] + '"/>' + B[k][1] + '</svg>').replace(/'/g, '%27') + '")'; }
  return { image: image, affiche: function (k) { return F[k](); }, frise: frise, noms: Object.keys(I) };
})();
