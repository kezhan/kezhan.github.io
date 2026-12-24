// ¡Hola! La fiesta des mots : tous les dessins, en SVG, sans aucune image extérieure.
// Les images des mots tiennent dans une case de 100 sur 100, avec le même trait sombre et arrondi que dans les autres jeux de langues du site.
(function () {
  'use strict';
  var K = '#3a2f52', NS = ' stroke="none"', PEAU = '#e0a877';
  function c(x, y, r, f, a) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (a || '') + '/>'; }
  function e(x, y, rx, ry, f, a) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + rx + '" ry="' + ry + '" fill="' + f + '"' + (a || '') + '/>'; }
  function p(d, f, a) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (a || '') + '/>'; }
  function r(x, y, w, h, rx, f, a) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + rx + '" fill="' + f + '"' + (a || '') + '/>'; }
  function rot(d, x, y) { return ' transform="rotate(' + d + ' ' + x + ' ' + y + ')"'; }
  function yeux(x1, x2, y, t) { t = t || 3.6; return c(x1, y, t, K, NS) + c(x2, y, t, K, NS) + c(x1 + 1.2, y - 1.2, t * 0.36, '#fff', NS) + c(x2 + 1.2, y - 1.2, t * 0.36, '#fff', NS); }
  function joues(x1, x2, y) { return c(x1, y, 5, '#ff8fa3', NS + ' opacity=".55"') + c(x2, y, 5, '#ff8fa3', NS + ' opacity=".55"'); }
  function miroir(s) { return s + '<g transform="translate(100 0) scale(-1 1)">' + s + '</g>'; }
  function museau(y) { return p('M50 ' + y + 'v4M50 ' + (y + 4) + 'q-4 4-8 1M50 ' + (y + 4) + 'q4 4 8 1'); }
  function moustaches(y) { return p('M32 ' + y + 'l-17-3M32 ' + (y + 5) + 'l-16 3M68 ' + y + 'l17-3M68 ' + (y + 5) + 'l16 3', 'none', ' stroke-width="2"'); }
  function nuage(f) { var l = [[30, 52, 16], [48, 40, 19], [68, 48, 16], [50, 56, 16]], s = r(22, 50, 56, 20, 10, f); l.forEach(function (o) { s += c(o[0], o[1], o[2], f); }); s += r(24, 51, 52, 17, 8, f, NS); l.forEach(function (o) { s += c(o[0], o[1], o[2] - 1.4, f, NS); }); return s; }

  var D = {};
  // ----- les images communes aux jeux de langues du site (animaux, fruits, famille, temps, saluts) -----
  D.leon = function () { var s = '', i, a; for (i = 0; i < 12; i++) { a = i * Math.PI / 6; s += c((50 + 33 * Math.cos(a)).toFixed(1), (52 + 33 * Math.sin(a)).toFixed(1), 11, '#d9792b'); }
    return s + c(50, 52, 34, '#d9792b', NS) + c(50, 54, 25, '#f9cf6a') + e(50, 64, 11, 8, '#fff3d6', NS) + p('M45 58h10l-5 6z', '#7a4a2a') + museau(64) + yeux(40, 60, 48) + joues(33, 67, 58); };
  D.tigre = function () { return miroir(c(26, 27, 10, '#f39a2b') + c(26, 27, 4.5, '#ffd9c0', NS)) + c(50, 54, 31, '#f39a2b') + miroir(e(35, 65, 11, 9, '#fff', NS)) + e(50, 67, 12, 9, '#fff', NS) +
    p('M50 24v11M41 26l2 9M59 26l-2 9M19.500 50l10 2M20 60h9M80.500 50l-10 2M80 60h-9', 'none', ' stroke-width="4.500"') + p('M45 60h10l-5 6z', '#ff8fa3') + museau(66) + yeux(39, 61, 49) + moustaches(68); };
  D.elefante = function () { return miroir(e(17, 44, 15, 25, '#9aa7b8') + e(18, 45, 8, 16, '#f4b6c2', NS)) + c(50, 42, 28, '#aab6c6') +
    p('M41 56C40 78 44 93 57 93C67 93 69 82 63 80C59 79 59 85 55 84C51 83 58 72 59 56Z', '#aab6c6') + e(50, 56, 8.5, 4, '#aab6c6', NS) + p('M43 68h14M44.500 76h10') +
    miroir(p('M35 58q-4 10 3 14q1-6 3-12z', '#fff')) + yeux(38, 62, 40); };
  D.vaca = function () { return miroir(p('M30 26q-9-3-9-13q9 2 13 9z', '#f3e3c0') + e(17, 40, 10, 6, '#fff', rot(-15, 17, 40))) + p('M26 40C26 16 74 16 74 40L70 66C70 74 30 74 30 66z', '#fff') +
    p('M27.500 40C28 24 40 20 46 24C48 34 42 46 31 50z', '#4a4458', NS) + c(38, 46, 5.5, '#fff', NS) + e(50, 72, 21, 14, '#f7a8b8') + e(42, 72, 3, 4, '#c9667a', NS) + e(58, 72, 3, 4, '#c9667a', NS) + yeux(38, 62, 46); };
  D.cerdo = function () { return miroir(p('M24 31l-3-17 19 8z', '#f58fa5')) + c(50, 54, 31, '#f9b4c3') + e(50, 62, 14, 10, '#f58fa5') + e(45, 62, 2.2, 3.5, '#b8546c', NS) + e(55, 62, 2.2, 3.5, '#b8546c', NS) + yeux(37, 63, 46) + p('M42 77q8 5 16 0'); };
  D.caballo = function () { return p('M66 26C82 34 80 58 72 74L64 60z', '#4a2f1a') + miroir(p('M37 25l-3-17 13 10z', '#b5733c')) + p('M32 34C32 14 68 14 68 34L65 70C65 78 35 78 35 70z', '#b5733c') + p('M47 24h6l3 40h-12z', '#fff', NS) +
    e(50, 76, 17, 13, '#7a4a28') + e(43, 77, 2.4, 3.4, '#2a1a10', NS) + e(57, 77, 2.4, 3.4, '#2a1a10', NS) + p('M43 15C48 6 58 9 60 16C57 22 52 20 50 29C48 20 43 21 43 15z', '#4a2f1a') + yeux(39, 61, 43); };
  D.oveja = function () { var l = [[42, 50, 16], [58, 44, 16], [72, 52, 15], [64, 64, 14], [48, 66, 14], [80, 62, 9], [30, 36, 8]], s = r(36, 74, 6, 17, 2, '#4a4458') + r(47, 76, 6, 15, 2, '#4a4458') + r(60, 76, 6, 15, 2, '#4a4458') + r(71, 74, 6, 17, 2, '#4a4458');
    l.forEach(function (o) { s += c(o[0], o[1], o[2], '#fff'); }); l.forEach(function (o) { s += c(o[0], o[1], o[2] - 1.4, '#fff', NS); });
    return s + e(13, 44, 6, 3.5, '#4a4458', rot(-20, 13, 44)) + e(37, 44, 6, 3.5, '#4a4458', rot(20, 37, 44)) + e(25, 50, 11, 13, '#4a4458') + c(21, 48, 2.8, '#fff', NS) + c(29, 48, 2.8, '#fff', NS) + c(21.5, 48.5, 1.3, K, NS) + c(29.5, 48.5, 1.3, K, NS); };
  D.gallina = function () { return p('M26 58C10 52 8 36 14 27C18 35 22 33 22 25C31 31 33 44 36 52z', '#b5622a') + p('M44 82v10M39 93h9M58 82v10M53 93h9', 'none', ' stroke="#ff9a2e" stroke-width="3.500"') +
    p('M65 29q-1-9 5-6q1-7 7-3q6-1 4 7z', '#e2463f') + e(48, 64, 27, 21, '#e08a3c') + p('M58 62C58 40 62 27 72 27C83 27 85 40 81 50C79 58 75 64 68 70z', '#e08a3c') + e(61, 64, 8, 9, '#e08a3c', NS) +
    p('M83 35l10 4-10 4z', '#ffc83a') + e(82, 49, 3, 5, '#e2463f') + c(75, 37, 2.6, K, NS) + p('M31 60C35 75 55 75 59 60z', '#c97430'); };
  D.pato = function () { return p('M14 62C8 48 20 46 27 54C35 46 56 46 62 58C66 80 30 82 20 76C16 72 14 68 14 62z', '#ffd84a') + p('M79 33h12q4 4 0 8h-12q-3-4 0-8z', '#ff9a2e') + c(66, 36, 15, '#ffd84a') + e(61, 50, 8, 8, '#ffd84a', NS) +
    c(69, 32, 2.8, K, NS) + p('M30 62q10 11 22 0') + p('M5 86q8-6 16 0t16 0 16 0 16 0 16 0 8 0', 'none', ' stroke="#5ab0e8" stroke-width="4"'); };
  D.perro = function () { return miroir(p('M25 30C10 34 9 62 19 71C28 66 30 46 33 34z', '#8a5a3c')) + c(50, 52, 29, '#e9c08a') + e(38, 45, 10, 11, '#8a5a3c', NS) + e(50, 64, 14, 11, '#fff', NS) + p('M45 71h10v6q-5 6-10 0z', '#ff8fa3') +
    e(50, 59, 6, 4.5, K, NS) + museau(63) + yeux(39, 61, 45); };
  D.gato = function () { return miroir(p('M24 37l-3-25 23 12z', '#9aa3b5') + p('M27 31l-1-12 11 6z', '#ffb3c1', NS)) + e(50, 56, 31, 27, '#9aa3b5') + p('M50 30v8M42 31l2 7M58 31l-2 7', 'none', ' stroke="#6b7488" stroke-width="3.500"') +
    miroir(e(38, 52, 5.5, 6.5, '#c8ee6a') + e(38, 52, 1.9, 5, K, NS)) + p('M47 62h6l-3 4z', '#ff8fa3') + p('M50 66q-4 6-9 2M50 66q4 6 9 2') + moustaches(63); };
  D.conejo = function () { return miroir(e(38, 24, 8, 22, '#fff', rot(-8, 38, 24)) + e(38, 26, 3.5, 15, '#ffb3c1', NS + rot(-8, 38, 26))) + e(50, 62, 27, 25, '#fff') + joues(33, 67, 66) + yeux(40, 60, 56) +
    p('M47 65h6l-3 4z', '#ff8fa3') + p('M50 69v4') + r(46, 73, 8, 8, 1.5, '#fff') + p('M50 73v8', 'none', ' stroke-width="1.500"') + moustaches(66); };
  D.raton = function () { return miroir(c(26, 34, 17, '#b9b3c4') + c(26, 34, 10, '#ffb3c1', NS)) + p('M24 56C24 36 76 36 76 56C76 74 60 86 50 88C40 86 24 74 24 56z', '#b9b3c4') + c(50, 85, 4.5, '#ff8fa3') + yeux(40, 60, 58) +
    p('M43 80l-18-4M43 84l-18 4M57 80l18-4M57 84l18 4', 'none', ' stroke-width="2"'); };
  function feuille(x, y, d) { return p('M' + x + ' ' + y + 'c6-12 20-12 24-4c-6 9-17 10-24 4z', '#6cc04a', d ? rot(d, x, y) : ''); }
  function reflet(x, y) { return e(x, y, 5, 9, '#fff', NS + ' opacity=".45"' + rot(25, x, y)); }
  D.manzana = function () { return p('M50 36q0-12 7-18', 'none', ' stroke="#7a4a2a" stroke-width="4"') + feuille(54, 24) + p('M50 36C38 24 14 32 16 58C18 80 36 92 50 86C64 92 82 80 84 58C86 32 62 24 50 36z', '#e8423c') + reflet(30, 52); };
  D.platano = function () { return p('M17 30C21 62 50 84 84 71C89 69 89 62 84 60C60 62 36 50 28 26C26 21 17 23 17 30z', '#ffd84a') + p('M17 30C16 24 27 21 28 26', '#8a5a2c') + p('M84 60C90 62 89 69 84 71', '#8a5a2c') + p('M24 34C32 56 54 70 80 66', 'none', ' stroke="#e0b020" stroke-width="2"'); };
  D.naranja = function () { return c(50, 56, 32, '#ff9a2e') + feuille(50, 24, -10) + c(50, 25, 3, '#7a4a2a', NS) + reflet(34, 44) + c(58, 62, 1.2, '#e07a1a', NS) + c(66, 52, 1.2, '#e07a1a', NS) + c(52, 74, 1.2, '#e07a1a', NS) + c(40, 66, 1.2, '#e07a1a', NS); };
  D.fresa = function () { var s = p('M50 94C28 80 12 58 19 40C25 28 42 30 50 34C58 30 75 28 81 40C88 58 72 80 50 94z', '#e8423c'), g = [[34, 46], [50, 48], [66, 46], [40, 60], [58, 60], [48, 74], [30, 58], [70, 58]];
    g.forEach(function (o) { s += e(o[0], o[1], 1.8, 2.6, '#ffe89a', NS); }); return s + p('M50 34L34 22L44 22L50 12L56 22L66 22z', '#4fa83a') + p('M50 34L30 34L42 27zM50 34L70 34L58 27z', '#4fa83a'); };
  D.pera = function () { return p('M50 22q0-8 5-12', 'none', ' stroke="#7a4a2a" stroke-width="4"') + feuille(53, 16, 10) + p('M50 20C40 20 38 34 36 42C30 52 20 60 22 74C24 88 38 94 50 94C62 94 76 88 78 74C80 60 70 52 64 42C62 34 60 20 50 20z', '#c9d94a') + reflet(34, 68); };
  D.uvas = function () { var s = p('M50 10v14', 'none', ' stroke="#7a4a2a" stroke-width="4"') + feuille(52, 20), g = [[29, 38], [43, 38], [57, 38], [71, 38], [36, 51], [50, 51], [64, 51], [43, 64], [57, 64], [50, 77]];
    g.forEach(function (o) { s += c(o[0], o[1], 8.6, '#8a4fd0') + c(o[0] - 2.5, o[1] - 2.5, 2, '#c9a6f0', NS); }); return s; };
  D.limon = function () { return p('M8 54C14 40 30 26 54 28C70 28 80 36 88 44L95 50L88 58C80 70 66 78 50 76C30 76 16 68 8 54z', '#ffe14a') + feuille(52, 28, -30) + e(36, 44, 9, 5, '#fff', NS + ' opacity=".45"' + rot(-25, 36, 44)); };
  D.tomate = function () { return e(50, 58, 35, 30, '#ea4335') + p('M50 30L36 24L42 32L30 36L44 38L50 46L56 38L70 36L58 32L64 24z', '#4fa83a') + p('M50 30v-10', 'none', ' stroke="#4fa83a" stroke-width="4"') + reflet(30, 54); };
  D.pan = function () { return p('M12 70C6 50 20 34 50 34C80 34 94 50 88 70C88 78 82 80 78 80L22 80C18 80 12 78 12 70z', '#d99a4e') + p('M30 44q6 10 2 20M48 40q6 12 2 24M66 42q6 10 2 22', 'none', ' stroke="#f6d9a0" stroke-width="4"'); };
  D.queso = function () { return p('M8 68L78 28L92 44V80H8z', '#ffc93c') + p('M8 68L78 28L92 44L24 72z', '#ffe07a') + c(34, 76, 3, '#e0a020') + c(56, 68, 6, '#e0a020') + c(78, 70, 4.5, '#e0a020') + c(70, 54, 3.5, '#e0a020') + c(50, 48, 3.5, '#f0bd45'); };
  D.leche = function () { return p('M40 16h20v12c0 6 10 10 10 22v38c0 4-2 6-6 6H36c-4 0-6-2-6-6V50c0-12 10-16 10-22z', '#fff') + r(37, 8, 26, 9, 3, '#3f9fe0') + r(30, 54, 40, 22, 0, '#bfe0ff') + c(50, 65, 6, '#fff') + p('M36 34q-2 6-2 12', 'none', ' stroke="#bfe0ff" stroke-width="3"'); };
  D.huevo = function () { return e(50, 40, 20, 26, '#fff3dc') + p('M24 50h52c0 16-10 26-26 26S24 66 24 50z', '#3f9fe0') + r(45, 76, 10, 10, 0, '#3f9fe0') + e(50, 88, 18, 5, '#3f9fe0') + p('M30 58q20 8 40 0', 'none', ' stroke="#fff" stroke-width="3"') + e(43, 30, 4, 7, '#fff', NS + rot(20, 43, 30)); };
  D.pastel = function () { return e(50, 88, 42, 7, '#fff') + r(18, 50, 64, 37, 6, '#e9a56b') + p('M18 62v-6q0-8 8-8h48q8 0 8 8v6q-5 9-10.500 0q-5.500 9-10.500 0q-5.500 9-11 0q-5.500 9-10.500 0q-5.500 9-11 0z', '#ff9ec0') +
    r(30, 30, 6, 18, 2, '#3f9fe0') + r(47, 26, 6, 22, 2, '#ffd23f') + r(64, 30, 6, 18, 2, '#6cc04a') + p('M33 28q-4-6 0-10q4 4 0 10zM50 24q-4-6 0-10q4 4 0 10zM67 28q-4-6 0-10q4 4 0 10z', '#ff9a2e', ' stroke-width="1.500"') + p('M24 76h52', 'none', ' stroke="#c9844a" stroke-width="2.500"'); };
  D.pez = function () { return p('M12 50C26 28 58 26 72 44L92 28V72L72 56C58 74 26 72 12 50z', '#5ab0e8') + p('M44 34q10-12 18 0z', '#3f8fd0') + p('M34 38q8 12 0 24') + c(26, 46, 4, '#fff') + c(26.5, 46.5, 1.8, K, NS) + p('M46 48q5 4 0 8M56 48q5 4 0 8', 'none', ' stroke="#3f8fd0" stroke-width="2.500"'); };
  function perso(o) { return (o.dos || '') + p('M14 102C16 84 34 79 50 79C66 79 84 84 86 102z', o.habit) + (o.col || '') + c(24, 52, 5, PEAU) + c(76, 52, 5, PEAU) + c(50, 50, 26, PEAU) + (o.dessus || '') + yeux(40, 60, 52) + (o.sansJoues ? '' : joues(33, 67, 60)) + (o.bouche || p('M42 62q8 7 16 0')) + (o.plus || ''); }
  var LUNETTES = c(40, 52, 8.5, 'none', ' stroke-width="2.500"') + c(60, 52, 8.5, 'none', ' stroke-width="2.500"') + p('M48.500 52h3M31.500 51l-7-2M68.500 51l7-2', 'none', ' stroke-width="2.500"');
  D.mama = function () { return perso({ habit: '#e85d8a', dos: p('M20 56C14 12 86 12 80 56L85 92H15z', '#5a3320'), dessus: p('M25 47C28 21 72 21 75 47C64 32 40 34 25 47z', '#5a3320'), bouche: p('M42 62q8 8 16 0z', '#e2463f'), plus: c(24, 61, 3.2, '#ffd23f') + c(76, 61, 3.2, '#ffd23f') }); };
  D.papa = function () { return perso({ habit: '#3f7fd0', col: p('M40 80l10 9 10-9', 'none', ' stroke="#fff"'), sansJoues: 1, dessus: p('M23 46C20 15 80 15 77 46C70 34 60 32 50 32C40 32 30 34 23 46z', '#2a2238') + p('M25 56C26 88 74 88 75 56C68 66 60 61 50 61C40 61 32 66 25 56z', '#2a2238'), bouche: p('M44 68q6 5 12 0', 'none', ' stroke="#fff"') }); };
  D.hermana = function () { return perso({ habit: '#8a4fd0', dos: c(15, 54, 11, '#e0803a') + c(85, 54, 11, '#e0803a') + p('M20 40l-9-6v12zM20 40l9-6v12z', '#ff6fa5') + p('M80 40l-9-6v12zM80 40l9-6v12z', '#ff6fa5'), dessus: p('M24 48C24 17 76 17 76 48C66 34 34 34 24 48z', '#e0803a') }); };
  D.hermano = function () { return perso({ habit: '#2f9e6e', dessus: p('M24 44C24 15 76 15 76 44z', '#e2463f') + p('M70 44h22q3 8-4 8H64z', '#c0302a') + c(50, 20, 3, '#fff', NS), bouche: p('M40 61h20q-2 10-10 10t-10-10z', '#fff'),
    plus: c(35, 58, 1, '#a8703f', NS) + c(38, 60, 1, '#a8703f', NS) + c(65, 58, 1, '#a8703f', NS) + c(62, 60, 1, '#a8703f', NS) }); };
  D.bebe = function () { return p('M22 102C24 88 36 84 50 84C64 84 76 88 78 102z', '#ffe14a') + c(19, 54, 5.5, PEAU) + c(81, 54, 5.5, PEAU) + c(50, 52, 31, PEAU) + p('M50 21q-9-10 2-13q9 1 2 9', 'none', ' stroke="#5a3320"') + yeux(38, 62, 50, 4) + joues(30, 70, 60) +
    c(50, 67, 9.5, '#6cc5f0') + c(50, 67, 4, '#fff') + c(50, 80, 5, 'none', ' stroke="#6cc5f0" stroke-width="3"'); };
  D.abuela = function () { return perso({ habit: '#2f9e9e', dos: c(50, 15, 11, '#d5d9e2'), dessus: p('M23 48C22 17 78 17 77 48C70 34 30 34 23 48z', '#d5d9e2') + LUNETTES, plus: c(38, 86, 2.5, '#fff', ' stroke-width="1.500"') + c(46, 89, 2.5, '#fff', ' stroke-width="1.500"') + c(54, 89, 2.5, '#fff', ' stroke-width="1.500"') + c(62, 86, 2.5, '#fff', ' stroke-width="1.500"') }); };
  D.abuelo = function () { return perso({ habit: '#a8703f', sansJoues: 1, dessus: miroir(p('M24 54C16 44 20 30 30 28C26 36 28 46 27 54z', '#d5d9e2')) + LUNETTES, bouche: p('M35 63C42 55 48 59 50 61C52 59 58 55 65 63C58 69 52 67 50 65C48 67 42 69 35 63z', '#d5d9e2'),
    plus: p('M50 88l-10-6v12zM50 88l10-6v12z', '#e2463f') }); };
  function main(f) { return r(24, 26, 11, 34, 5.5, f) + r(37, 14, 11, 44, 5.5, f) + r(50, 16, 11, 42, 5.5, f) + r(63, 24, 11, 36, 5.5, f) + p('M31 72L13 51', 'none', ' stroke-width="17"') + p('M31 72L13 51', 'none', ' stroke="' + f + '" stroke-width="11"') + r(24, 48, 50, 42, 15, f) + r(26, 50, 46, 14, 5, f, NS) + r(25.6, 62, 8, 14, 3, f, NS); }
  D.mano = function () { return main(PEAU) + p('M36 72q12 6 26-2', 'none', ' stroke="#b0703f" stroke-width="2"'); };
  D.sol = function () { var s = '', i, a; for (i = 0; i < 8; i++) { a = i * Math.PI / 4; s += p('M' + (50 + 32 * Math.cos(a)).toFixed(1) + ' ' + (50 + 32 * Math.sin(a)).toFixed(1) + 'L' + (50 + 43 * Math.cos(a)).toFixed(1) + ' ' + (50 + 43 * Math.sin(a)).toFixed(1), 'none', ' stroke="#ffab1a" stroke-width="7"'); }
    return s + c(50, 50, 24, '#ffd23f') + yeux(42, 58, 47, 3) + p('M41 55q9 8 18 0') + joues(36, 64, 55); };
  D.nublado = function () { return '<g transform="translate(-14 -6) scale(1.28)">' + nuage('#fff') + '</g>' + p('M34 62q16 6 32 0', 'none', ' stroke="#bfd8ee" stroke-width="2.500"'); };
  function goutte(x, y) { return p('M' + x + ' ' + y + 'q-7 10 0 14q7-4 0-14z', '#4f9be0', ' stroke-width="2"'); }
  D.llueve = function () { return '<g transform="translate(0 -22)">' + nuage('#b8c4d6') + '</g>' + goutte(30, 58) + goutte(50, 62) + goutte(70, 58) + goutte(40, 78) + goutte(60, 80); };
  function flocon(x, y, t) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + t + ')">' + p('M0-8V8M-7-4L7 4M-7 4L7-4', 'none', ' stroke="#4fb0e8" stroke-width="2.800"') + '</g>'; }
  D.nieva = function () { return '<g transform="translate(0 -22)">' + nuage('#e4ecf6') + '</g>' + flocon(30, 66, 1) + flocon(52, 72, 1.2) + flocon(72, 64, 0.9) + flocon(40, 88, 0.9) + flocon(66, 88, 1); };
  D.viento = function () { return p('M8 38h50c14 0 14-20 0-18c-6 1-8 6-6 10M8 56h70c16 0 14 22-2 18c-5-2-6-6-4-10M16 74h30c10 0 10 14 0 13', 'none', ' stroke="#6fb0d6" stroke-width="6"') +
    p('M78 26c6-8 14-6 16 0c-4 6-12 6-16 0z', '#e08a3c') + p('M22 88c2-8 10-9 14-4c-2 6-9 8-14 4z', '#6cc04a'); };
  D.sombrero = function (f) { f = f || '#f6c85f'; return e(50, 68, 43, 13, f) + p('M25 66C25 28 75 28 75 66C60 74 40 74 25 66z', f) + p('M25.500 56Q50 66 74.500 56L75 66Q50 76 25 66z', '#fff'); };
  D.camiseta = function (f) { f = f || '#3f9fe0'; return p('M33 16L10 30L20 48L32 41V88H68V41L80 48L90 30L67 16C62 26 38 26 33 16z', f) + p('M33 16C38 26 62 26 67 16', 'none', ' stroke="#fff" stroke-width="2.500" transform="translate(0 4)"'); };
  function enfant(dos) { return p('M28 102C28 80 38 74 50 74C62 74 72 80 72 102z', '#3f9fe0') + p('M66 82L85 50', 'none', ' stroke-width="13"') + p('M66 82L85 50', 'none', ' stroke="#3f9fe0" stroke-width="7"') + c(86, 45, 8.5, PEAU) + p('M72 30q5-9 13-10M97 36q4 7 2 15') +
    c(50, 48, 23, PEAU) + (dos ? p('M27 50C24 18 76 18 73 50C73 70 27 70 27 50z', '#7a4a2a') : p('M27 46C26 18 74 18 73 46C64 34 36 34 27 46z', '#7a4a2a') + yeux(42, 58, 50) + joues(36, 64, 57) + p('M42 58h16q-2 9-8 9t-8-9z', '#fff')); }
  D.hola = function () { return c(16, 18, 10, '#ffd23f') + enfant(false); };
  D.adios = function () { return r(4, 20, 24, 76, 3, '#c58d55') + c(22, 60, 2.5, '#ffd23f') + '<g transform="translate(14 6) scale(.9)">' + enfant(true) + r(38, 78, 24, 22, 5, '#e2463f') + '</g>'; };
  D.buenasnoches = function () { return r(5, 5, 90, 90, 16, '#2c3a78') + p('M70 14a17 17 0 1 0 14 26a14 14 0 0 1-14-26z', '#ffe14a') + c(24, 22, 2.2, '#fff', NS) + c(42, 14, 1.8, '#fff', NS) + c(34, 36, 1.6, '#fff', NS) + c(54, 30, 2, '#fff', NS) +
    r(14, 56, 34, 20, 8, '#fff') + c(34, 62, 13, PEAU) + p('M22 58C24 44 44 44 46 58C40 52 28 52 22 58z', '#7a4a2a') + p('M27 63q3 3 6 0M37 63q3 3 6 0', 'none', ' stroke-width="2"') + p('M12 90V72C30 62 60 62 88 70V90z', '#e2463f') + p('M12 76C30 66 60 66 88 74', 'none', ' stroke="#fff" stroke-width="3"'); };
  D.gracias = function () { return p('M50 6C44-2 32 4 36 14C38 20 46 24 50 28C54 24 62 20 64 14C68 4 56-2 50 6z', '#ff6fa5', ' transform="translate(0 4)"') + r(22, 50, 56, 42, 4, '#e2463f') + r(18, 40, 64, 14, 4, '#ef6a5e') + r(44, 40, 12, 52, 0, '#ffd23f') +
    p('M50 40C40 28 28 32 34 40zM50 40C60 28 72 32 66 40z', '#ffd23f'); };
  function ballon(f) { return p('M50 78q-7 8 0 13q5 4 0 9', 'none', ' stroke-width="2"') + p('M45 80l5-8 5 8z', f) + e(50, 42, 28, 34, f) + e(39, 28, 6, 11, '#fff', NS + ' opacity=".5"' + rot(22, 39, 28)); }
  var TEINTES = ['#e2463f', '#3f7fd0', '#2f9e6e', '#f08a24', '#8a4fd0', '#d9488f'];
  function nombre(n) { var s = '<text x="50" y="' + (n > 10 ? 60 : 64) + '" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="' + (n > 9 ? 56 : 62) + '" fill="' + TEINTES[n % 6] + '" stroke-width="2.500" paint-order="stroke">' + n + '</text>', i, k, m;
    for (i = 0; i < n; i++) { k = i % 10; m = n > 10 ? (i < 10 ? 10 : n - 10) : n; s += c((50 - (m - 1) * 4.4 + k * 8.8).toFixed(1), n > 10 ? (i < 10 ? 76 : 87) : 82, 3.3, '#ffd23f', ' stroke-width="1.500"'); }
    return s; }

  // ----- les images propres à la fiesta -----
  D.burro = function () { return miroir(e(30, 22, 8, 21, '#9c9cb0', rot(-16, 30, 22)) + e(30, 24, 3.5, 14, '#f4b6c2', NS + rot(-16, 30, 24))) + p('M44 28q6-12 12 0l-2 8h-8z', '#5a5468') + p('M29 42C29 22 71 22 71 42L67 66C67 74 33 74 33 66z', '#9c9cb0') +
    e(50, 73, 19, 15, '#f3ead8') + e(43, 74, 2.4, 3.6, '#5a5468', NS) + e(57, 74, 2.4, 3.6, '#5a5468', NS) + p('M43 82q7 4 14 0', 'none', ' stroke-width="2"') + yeux(40, 60, 47); };
  D.pajaro = function () { return p('M26 58L6 48l5 22z', '#3f8fd0') + p('M44 78v12M56 78v12M38 91h10M50 91h10', 'none', ' stroke="#ff9a2e" stroke-width="3.500"') + p('M72 46l18 6-17 7z', '#ff9a2e') + e(50, 56, 27, 24, '#4fb0e8') + e(54, 66, 15, 10, '#fff7dc', NS) +
    p('M30 52C36 40 52 42 54 56C46 62 36 60 30 52z', '#3f8fd0') + c(63, 46, 4.2, '#fff') + c(64, 46, 2, K, NS) + p('M52 32q4-10 10-8', 'none', ' stroke="#3f8fd0" stroke-width="4"'); };
  D.sandia = function () { var s = p('M6 36h88a44 44 0 0 1-88 0z', '#3f9a3a') + p('M12.500 37.500h75a37.500 37.500 0 0 1-75 0z', '#e9f7c9', NS) + p('M18 37.500h64a32 32 0 0 1-64 0z', '#ef4b55', NS);
    [[34, 46], [50, 44], [66, 46], [42, 57], [58, 57], [50, 66]].forEach(function (o) { s += e(o[0], o[1], 1.9, 3, K, NS); }); return s + p('M6 36h88', 'none'); };
  D.pina = function () { return p('M50 36C38 28 34 16 36 6C44 12 48 18 50 24C52 18 56 12 64 6C66 16 62 28 50 36z', '#4fa83a') + p('M44 34C32 32 26 24 24 18C32 18 40 22 46 30zM56 34C68 32 74 24 76 18C68 18 60 22 54 30z', '#6cc04a') + e(50, 64, 25, 30, '#f2b632') +
    p('M32 48l34 36M28 62l26 30M40 38l32 34M68 48L34 84M72 62L46 92M60 38L28 72', 'none', ' stroke="#c98a1a" stroke-width="2"'); };
  D.melocoton = function () { return p('M50 26q0-9 6-14', 'none', ' stroke="#7a4a2a" stroke-width="4"') + feuille(54, 20, 10) + c(50, 58, 32, '#ffb074') + c(64, 64, 16, '#ff8a5c', NS + ' opacity=".6"') + p('M50 27q-12 22-2 46', 'none', ' stroke="#e07a4a" stroke-width="2.500"') + reflet(32, 46); };
  function verre(f) { return p('M27 16h46l-7 74H34z', '#f2faff') + p('M30.500 42h39l-4.500 46H35z', f, NS) + p('M27 16h46l-7 74H34z') + p('M35 24l3 50', 'none', ' stroke="#fff" stroke-width="4" opacity=".7"'); }
  D.agua = function () { return verre('#7fcdf5') + c(46, 60, 2.6, '#fff', NS) + c(56, 72, 2, '#fff', NS) + c(52, 52, 1.6, '#fff', NS); };
  D.zumo = function () { return p('M56 50L68 6', 'none', ' stroke-width="7"') + p('M56 50L68 6', 'none', ' stroke="#e8423c" stroke-width="3.500"') + verre('#ffab3d') + c(74, 22, 13, '#ff9a2e') + c(74, 22, 8, '#ffd08a', NS) + p('M74 14v16M66 22h16', 'none', ' stroke="#ff9a2e" stroke-width="1.500"'); };
  D.arroz = function () { var s = p('M18 54C20 28 80 28 82 54z', '#fff'); [[36, 44], [46, 38], [58, 40], [66, 47], [50, 47], [40, 50], [60, 50]].forEach(function (o, i) { s += e(o[0], o[1], 3.2, 1.6, '#e6dcc8', NS + rot(i * 40, o[0], o[1])); });
    return s + p('M10 52h80c0 24-16 38-40 38S10 76 10 52z', '#3f9fe0') + p('M20 64q30 10 60 0', 'none', ' stroke="#fff" stroke-width="3"') + r(38, 88, 24, 6, 3, '#3f9fe0'); };
  D.pollo = function () { return p('M44 62L22 82', 'none', ' stroke-width="11"') + p('M44 62L22 82', 'none', ' stroke="#fff7e6" stroke-width="5.500"') + c(17, 80, 6.5, '#fff7e6') + c(24, 88, 6.5, '#fff7e6') + c(21, 84, 5, '#fff7e6', NS) +
    p('M40 66C28 50 40 18 64 16C86 14 92 40 78 56C66 70 50 74 40 66z', '#d98a3c') + p('M56 26q14-4 20 8', 'none', ' stroke="#f6c27a" stroke-width="4"'); };
  D.chocolate = function () { return r(22, 10, 56, 60, 5, '#7a4a2a') + p('M22 30h56M22 50h56M40.500 10v50M59.500 10v50', 'none', ' stroke="#5a3320" stroke-width="2.500"') + p('M16 46l68 8v34q0 4-4 4H20q-4 0-4-4z', '#e8423c') + p('M16 60l68 6v10l-68-4z', '#ffd23f', NS) + p('M16 46l68 8v34q0 4-4 4H20q-4 0-4-4z'); };
  D.helado = function () { return p('M32 50L50 96L68 50z', '#e9a56b') + p('M38 60l22 12M44 76l14 8M62 60L44 72', 'none', ' stroke="#c9844a" stroke-width="2"') + c(50, 34, 24, '#ff9ec0') + p('M28 44q6 12 12 2q5 10 11 0q5 10 11 0q4 8 10-2', '#ff9ec0') + c(50, 9, 5, '#e8423c') + reflet(38, 26); };
  function thermo(f, h) { return r(60, 10, 16, 62, 8, '#fff') + c(68, 78, 13, f) + r(64.500, 70 - h, 7, h + 4, 3, f, NS) + p('M80 22h6M80 34h6M80 46h6', 'none', ' stroke-width="2.500"'); }
  D.calor = function () { var s = '', i, a; for (i = 0; i < 8; i++) { a = i * Math.PI / 4; s += p('M' + (30 + 19 * Math.cos(a)).toFixed(1) + ' ' + (38 + 19 * Math.sin(a)).toFixed(1) + 'L' + (30 + 27 * Math.cos(a)).toFixed(1) + ' ' + (38 + 27 * Math.sin(a)).toFixed(1), 'none', ' stroke="#ffab1a" stroke-width="5"'); }
    return s + c(30, 38, 14, '#ffd23f') + thermo('#e8423c', 50) + p('M16 74q6-6 0-12M28 80q6-6 0-12', 'none', ' stroke="#ff8a5c" stroke-width="3"'); };
  D.frio = function () { return flocon(26, 30, 1.5) + flocon(38, 62, 1.1) + flocon(16, 76, 0.9) + thermo('#4f9be0', 8); };
  D.porfavor = function () { return p('M24 102C24 84 36 76 50 76C64 76 76 84 76 102z', '#f08a24') + c(50, 44, 24, PEAU) + p('M26 42C26 14 74 14 74 42C64 30 36 30 26 42z', '#3a2a22') + p('M38 46q3-4 6 0M56 46q3-4 6 0', 'none') + joues(35, 65, 53) + p('M43 55q7 6 14 0') +
      p('M50 98C39 90 40 76 50 68C60 76 61 90 50 98z', PEAU) + p('M50 70v26', 'none', ' stroke="#b0703f" stroke-width="2"') + p('M22 20l-6-6M78 20l6-6M14 34H6M86 34h8', 'none', ' stroke="#ff6fa5" stroke-width="3"'); };
  D.buenosdias = function () { var s = r(5, 5, 90, 90, 16, '#ffd9a8'), i, a; for (i = 0; i < 7; i++) { a = Math.PI + i * Math.PI / 6; s += p('M' + (50 + 30 * Math.cos(a)).toFixed(1) + ' ' + (66 + 30 * Math.sin(a)).toFixed(1) + 'L' + (50 + 40 * Math.cos(a)).toFixed(1) + ' ' + (66 + 40 * Math.sin(a)).toFixed(1), 'none', ' stroke="#ff9a2e" stroke-width="5"'); }
    return s + p('M26 66a24 24 0 0 1 48 0z', '#ffd23f') + yeux(43, 57, 56, 2.6) + p('M44 61q6 4 12 0', 'none', ' stroke-width="2"') + p('M5 66h90v13q0 16-16 16H21q-16 0-16-16z', '#8fd070') + p('M5 66h90'); };
  D.si = function () { return c(50, 50, 38, '#2f9e6e') + p('M30 52l14 14 27-32', 'none', ' stroke="#fff" stroke-width="10"'); };
  D.no = function () { return c(50, 50, 38, '#e8423c') + p('M34 34l32 32M66 34L34 66', 'none', ' stroke="#fff" stroke-width="10"'); };
  D.arana = function () { return p('M40 50L18 36l-8 8M38 58L14 58l-6 10M40 66L20 80l-2 12M44 72L34 92M60 50L82 36l8 8M62 58L86 58l6 10M60 66L80 80l2 12M56 72L66 92', 'none', ' stroke-width="3.500"') + e(50, 62, 19, 21, '#5a5468') + c(50, 36, 14, '#6b6480') +
    c(44, 34, 4.2, '#fff') + c(56, 34, 4.2, '#fff') + c(44.500, 34.500, 1.9, K, NS) + c(56.500, 34.500, 1.9, K, NS) + p('M45 42q5 4 10 0', 'none', ' stroke="#fff" stroke-width="2"') + p('M50 2v20', 'none', ' stroke-width="1.500"'); };
  D.montana = function () { return c(78, 22, 11, '#ffd23f') + p('M4 88L36 24L60 70L72 50L96 88z', '#8fa0b8') + p('M36 24L25 46l9-4 5 7 6-7 4 2z', '#fff') + p('M72 50l-6 10 6-2 5 4z', '#fff') + p('M4 88h92', 'none'); };
  D.guitarra = function () { return p('M58 44L88 12', 'none', ' stroke-width="12"') + p('M58 44L88 12', 'none', ' stroke="#7a4a2a" stroke-width="6"') + r(80, 2, 14, 14, 3, '#7a4a2a', rot(45, 87, 9)) + p('M22 52C30 44 44 48 50 42C56 34 70 36 74 46C78 56 68 62 66 70C64 86 44 96 28 88C12 80 10 62 22 52z', '#e9a23c') +
    c(50, 58, 8, '#5a3320') + r(28, 68, 18, 6, 2, '#5a3320', rot(-45, 37, 71)) + p('M40 68L84 16M44 72L88 20', 'none', ' stroke="#fff" stroke-width="1.200"'); };
  D.musica = function () { return p('M36 72V22l40-9v50', 'none', ' stroke-width="5"') + p('M36 34l40-9', 'none', ' stroke-width="5"') + e(27, 74, 12, 9, '#e8423c', rot(-20, 27, 74)) + e(67, 65, 12, 9, '#3f9fe0', rot(-20, 67, 65)); };
  D.flor = function (f) { f = f || '#ff6fa5'; var s = p('M50 60C48 74 52 84 50 98', 'none', ' stroke-width="7"') + p('M50 60C48 74 52 84 50 98', 'none', ' stroke="#4fa83a" stroke-width="3.500"') + p('M50 84C38 84 30 78 28 70C40 68 48 74 50 84z', '#6cc04a'), i;
    for (i = 0; i < 6; i++) s += e(50, 18, 11, 15, f, rot(i * 60, 50, 38)); return s + c(50, 38, 10, '#ffd23f'); };
  D.globo = function (f) { return ballon(f || '#e8423c'); };
  D.farol = function (f) { f = f || '#e8423c'; return p('M50 2v12M50 86v6', 'none', ' stroke-width="2.500"') + e(50, 50, 30, 33, f) + p('M50 17v66M36 22q-12 28 0 56M64 22q12 28 0 56', 'none', ' stroke="#fff" stroke-width="2" opacity=".55"') + r(38, 12, 24, 8, 3, '#5a5468') + r(38, 80, 24, 8, 3, '#5a5468') +
    p('M46 92l-2 7M50 92v8M54 92l2 7', 'none', ' stroke="#ffd23f" stroke-width="2.500"') + e(38, 36, 5, 9, '#fff', NS + ' opacity=".45"' + rot(20, 38, 36)); };
  // les gestes de la comptine
  function gamin(bras, plus) { return p('M30 102C30 82 38 76 50 76C62 76 70 82 70 102z', '#f08a24') + bras.map(function (b) { var d = 'M' + b[0] + ' 84L' + b[1] + ' ' + b[2]; return p(d, 'none', ' stroke-width="12"') + p(d, 'none', ' stroke="#f08a24" stroke-width="6"') + c(b[1], b[2], 7.5, PEAU); }).join('') +
    c(50, 50, 22, PEAU) + p('M28 48C27 21 73 21 72 48C63 37 37 37 28 48z', '#3a2a22') + yeux(42, 58, 52, 3.2) + joues(36, 64, 59) + p('M42 60h16q-2 8-8 8t-8-8z', '#fff') + (plus || ''); }
  D.g_manos = function () { return gamin([[36, 14, 56], [64, 86, 56]], p('M6 44l3-7M14 40v-8M22 44l-3-7M78 44l3-7M86 40v-8M94 44l-3-7', 'none', ' stroke="#ff6fa5" stroke-width="2.500"')); };
  D.g_palmas = function () { return p('M30 102C30 82 38 76 50 76C62 76 70 82 70 102z', '#f08a24') + c(50, 44, 22, PEAU) + p('M28 42C27 15 73 15 72 42C63 31 37 31 28 42z', '#3a2a22') + yeux(42, 58, 46, 3.2) + joues(36, 64, 53) + p('M42 54h16q-2 8-8 8t-8-8z', '#fff') +
    p('M34 90L46 80M66 90L54 80', 'none', ' stroke-width="12"') + p('M34 90L46 80M66 90L54 80', 'none', ' stroke="#f08a24" stroke-width="6"') + e(46, 78, 6, 9, PEAU, rot(-12, 46, 78)) + e(54, 78, 6, 9, PEAU, rot(12, 54, 78)) + p('M50 64v-6M40 68l-6-5M60 68l6-5', 'none', ' stroke="#ff6fa5" stroke-width="3"'); };
  D.g_arriba = function () { return gamin([[36, 18, 30], [64, 82, 30]], p('M8 22V6M3 11l5-5 5 5M92 78v16M87 89l5 5 5-5', 'none', ' stroke="#2f9e6e" stroke-width="3"')); };
  D.g_vuelta = function () { return gamin([[36, 16, 70], [64, 84, 70]], p('M16 30A40 34 0 0 1 86 32', 'none', ' stroke="#3f8fe0" stroke-width="4"') + p('M88 20l-1 14-13-4', 'none', ' stroke="#3f8fe0" stroke-width="4"')); };
  // les drapeaux (simplifiés : les bandes et les couleurs, sans les blasons)
  function drapeau(dedans) { return r(8, 22, 84, 56, 0, '#fff', NS) + dedans + r(8, 22, 84, 56, 3, 'none'); }
  function bandesH(l) { var y = 22; return l.map(function (b) { var s = r(8, y, 84, b[1], 0, b[0], NS); y += b[1]; return s; }).join(''); }
  function bandesV(l) { return l.map(function (f, i) { return r(8 + i * 28, 22, 28, 56, 0, f, NS); }).join(''); }
  function etoile(x, y, t, f) { return '<path transform="translate(' + x + ' ' + y + ') scale(' + t + ')" d="M0-10l2.900 6 6.600.900-4.800 4.600 1.200 6.500L0 4.900l-5.900 3.100 1.200-6.500-4.800-4.600 6.600-.900z" fill="' + f + '" stroke="none"/>'; }
  D.f_es = function () { return drapeau(bandesH([['#c8102e', 14], ['#ffc400', 28], ['#c8102e', 14]])); };
  D.f_mx = function () { return drapeau(bandesV(['#006847', '#fff', '#ce1126']) + c(50, 50, 6, '#a8703f', NS)); };
  D.f_ar = function () { return drapeau(bandesH([['#74acdf', 18.700], ['#fff', 18.600], ['#74acdf', 18.700]]) + c(50, 50, 5.5, '#f6b40e', NS)); };
  D.f_co = function () { return drapeau(bandesH([['#fcd116', 28], ['#003893', 14], ['#ce1126', 14]])); };
  D.f_pe = function () { return drapeau(bandesV(['#d91023', '#fff', '#d91023'])); };
  D.f_cl = function () { return drapeau(bandesH([['#fff', 28], ['#d52b1e', 28]]) + r(8, 22, 28, 28, 0, '#0039a6', NS) + etoile(22, 37, 0.9, '#fff')); };
  D.f_cu = function () { return drapeau(bandesH([['#002a8f', 11.200], ['#fff', 11.200], ['#002a8f', 11.200], ['#fff', 11.200], ['#002a8f', 11.200]]) + p('M8 22L50 50L8 78z', '#cf142b', NS) + etoile(23, 51, 0.9, '#fff')); };
  D.f_br = function () { return drapeau(r(8, 22, 84, 56, 0, '#009b3a', NS) + p('M50 28L84 50L50 72L16 50z', '#fedf00', NS) + c(50, 50, 11, '#002776', NS)); };
  D.f_it = function () { return drapeau(bandesV(['#009246', '#fff', '#ce2b37'])); };
  // Luz dit « me gusta » ou « no me gusta »
  function frimousse(contente) { return p('M38 24q-6-14-14-14M62 24q6-14 14-14', 'none') + c(23, 9, 4.5, '#ffd23f') + c(77, 9, 4.5, '#ffd23f') + c(50, 54, 32, '#6a56d6') + c(39, 50, 9, '#fff') + c(61, 50, 9, '#fff') + c(40, 51, 4.2, K, NS) + c(60, 51, 4.2, K, NS) + joues(29, 71, 64) +
    (contente ? p('M40 66q10 10 20 0z', '#fff') : p('M40 72q10-9 20 0', 'none', ' stroke="#fff"') + p('M30 38l12 5M70 38l-12 5', 'none')); }
  D.megusta = function () { return frimousse(true) + p('M80 78C74 68 60 74 64 86C66 92 76 96 80 100C84 96 94 92 96 86C100 74 86 68 80 78z', '#ff4f7b', ' transform="translate(-4 -6)"'); };
  D.nomegusta = function () { return frimousse(false) + c(78, 80, 15, '#fff') + p('M70 72l16 16M86 72L70 88', 'none', ' stroke="#e8423c" stroke-width="5"'); };
  D.cesta = function () { return p('M22 44C22 6 78 6 78 44', 'none', ' stroke-width="9"') + p('M22 44C22 6 78 6 78 44', 'none', ' stroke="#b9793a" stroke-width="4"') + p('M8 42h84l-9 46q-1 6-8 6H25q-7 0-8-6z', '#e0a55a') +
    p('M12 56h76M15 70h70M18 84h64M30 42l4 52M50 42v52M70 42l-4 52', 'none', ' stroke="#b9793a" stroke-width="2.500"') + r(5, 38, 90, 9, 4.5, '#c98a45'); };
  D.euro = function () { return c(50, 50, 36, '#ffd23f') + c(50, 50, 27, '#ffe98a', NS) + p('M64 36C52 26 38 34 38 50C38 66 52 74 64 64M30 45h24M30 55h22', 'none', ' stroke-width="5"'); };

  function svg(dedans, cls) { return '<svg class="img ' + (cls || '') + '" viewBox="0 0 100 100" aria-hidden="true"><g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">' + dedans + '</g></svg>'; }
  // dessin(id, teinte, classe) : « n7 » dessine le nombre 7, une teinte colore les objets qui se colorent (globo, flor, sombrero, camiseta, farol)
  function brut(id, teinte) { var n = /^n(\d+)$/.exec(id); return n ? nombre(+n[1]) : D[id] ? D[id](teinte) : c(50, 50, 30, '#ddd'); }
  function dessin(id, teinte, cls) { return svg(brut(id, teinte), cls); }

  // ----- Luz la luciole -----
  function luz() {
    return '<svg class="luz" viewBox="0 0 120 140" aria-hidden="true"><g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">' +
      '<circle class="lueur" cx="60" cy="108" r="30" fill="#ffe14a" stroke="none" opacity=".35"/>' +
      '<g class="aile g"><ellipse cx="26" cy="74" rx="20" ry="12" fill="#d9f3ff" opacity=".9" transform="rotate(-24 26 74)"/></g><g class="aile d"><ellipse cx="94" cy="74" rx="20" ry="12" fill="#d9f3ff" opacity=".9" transform="rotate(24 94 74)"/></g>' +
      '<ellipse class="lampe" cx="60" cy="106" rx="19" ry="23" fill="#ffe14a"/><path d="M44 98q16 7 32 0M43 110q17 7 34 0" fill="none" stroke="#f0a81a" stroke-width="2.500"/>' +
      '<ellipse cx="60" cy="84" rx="18" ry="13" fill="#5646b8"/>' +
      '<path d="M44 86l-13 9M76 86l13 9" fill="none" stroke-width="3.500"/>' +
      '<path d="M47 26q-6-16-16-17M73 26q6-16 16-17" fill="none"/><circle cx="29" cy="8" r="5" fill="#ffd23f"/><circle cx="91" cy="8" r="5" fill="#ffd23f"/>' +
      '<circle cx="60" cy="48" r="31" fill="#6a56d6"/>' +
      '<circle cx="48" cy="45" r="9.500" fill="#fff"/><circle cx="72" cy="45" r="9.500" fill="#fff"/><circle cx="49.500" cy="46.500" r="4.500" fill="' + K + '" stroke="none"/><circle cx="70.500" cy="46.500" r="4.500" fill="' + K + '" stroke="none"/><circle cx="51" cy="44.500" r="1.600" fill="#fff" stroke="none"/><circle cx="72" cy="44.500" r="1.600" fill="#fff" stroke="none"/>' +
      '<circle cx="38" cy="59" r="5" fill="#ff8fa3" stroke="none" opacity=".7"/><circle cx="82" cy="59" r="5" fill="#ff8fa3" stroke="none" opacity=".7"/>' +
      '<path class="bouche" d="M50 60q10 11 20 0z" fill="#fff"/>' +
      '<g transform="translate(82 22)"><circle cx="0" cy="-7" r="5" fill="#ff6fa5"/><circle cx="6.600" cy="-2.200" r="5" fill="#ff6fa5"/><circle cx="4.100" cy="5.700" r="5" fill="#ff6fa5"/><circle cx="-4.100" cy="5.700" r="5" fill="#ff6fa5"/><circle cx="-6.600" cy="-2.200" r="5" fill="#ff6fa5"/><circle cx="0" cy="0" r="4" fill="#ffd23f"/></g>' +
      '</g></svg>';
  }
  // une guirlande de fanions, de x1 à x2, qui pend un peu
  var FANIONS = ['#e8423c', '#ffd23f', '#2fa8a0', '#ff6fa5', '#3f8fe0', '#f08a24', '#8a4fd0', '#6cc04a'];
  function guirlande(w, n, creux, dec) {
    var s = '', i, t, x, y, x2, y2, l = w / n; dec = dec || 0;
    function yc(t) { return 6 + creux * 4 * t * (1 - t); }
    s += '<path d="M0 6Q' + (w / 2) + ' ' + (6 + creux * 2) + ' ' + w + ' 6" fill="none" stroke="' + K + '" stroke-width="2.500"/>';
    for (i = 0; i < n; i++) { t = (i + 0.08) / n; x = t * w; y = yc(t); x2 = x + l * 0.84; y2 = yc((i + 0.92) / n); s += '<path d="M' + x.toFixed(1) + ' ' + y.toFixed(1) + 'L' + x2.toFixed(1) + ' ' + y2.toFixed(1) + 'L' + ((x + x2) / 2).toFixed(1) + ' ' + ((y + y2) / 2 + l * 0.95).toFixed(1) + 'z" fill="' + FANIONS[(i + dec) % FANIONS.length] + '" stroke="' + K + '" stroke-width="2.500" stroke-linejoin="round"/>'; }
    return '<svg class="guirlande" viewBox="0 -2 ' + w + ' ' + Math.round(10 + creux + l) + '" preserveAspectRatio="none" aria-hidden="true">' + s + '</svg>';
  }
  // un stand de la fête : un auvent rayé, un comptoir, une image posée dessus, un lampion (allumé quand le stand est réussi)
  function puesto(f, icone, allume, teinte) {
    var s = '', i;
    for (i = 0; i < 7; i++) s += '<path d="M' + (12 + i * 19.430) + ' 30h19.430v18a9.715 9.715 0 0 1-19.430 0z" fill="' + (i % 2 ? '#fff' : f) + '"/>';
    return '<svg class="puesto" viewBox="0 0 160 132" aria-hidden="true"><g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">' +
      '<path d="M22 50v76M138 50v76" fill="none" stroke-width="5"/><rect x="26" y="52" width="108" height="50" fill="#fff7e6" stroke="none"/>' +
      '<path d="M16 10h128l8 20H8z" fill="' + f + '"/>' + s +
      '<rect x="14" y="96" width="132" height="32" rx="5" fill="#c98a45"/><path d="M14 106h132" fill="none" stroke="#a86a2c" stroke-width="2.500"/>' +
      '<g transform="translate(52 44) scale(.56)">' + brut(icone, teinte) + '</g>' +
      '<g class="lampion' + (allume ? ' allume' : '') + '" transform="translate(120 46)"><circle class="halo" cx="0" cy="18" r="22" fill="#ffe14a" stroke="none" opacity="0"/><path d="M0 0v8" fill="none" stroke-width="2"/><ellipse cx="0" cy="18" rx="10" ry="11" fill="' + (allume ? '#ffd23f' : '#d5d9e2') + '"/><rect x="-5" y="5" width="10" height="4" rx="1.500" fill="#5a5468" stroke-width="2"/><rect x="-5" y="27" width="10" height="4" rx="1.500" fill="#5a5468" stroke-width="2"/></g>' +
      '</g></svg>';
  }
  // une piñata : une boule de papier frangé et sept pointes, de la couleur donnée
  function pinata(f) {
    var s = '', i;
    for (i = 0; i < 7; i++) s += '<g transform="rotate(' + (i * 360 / 7).toFixed(1) + ' 50 54)"><path d="M40 34L50 6L60 34z" fill="' + f + '"/><path d="M44.500 22h11" fill="none" stroke="#fff" stroke-width="2.500" opacity=".7"/><path d="M50 6l-3-5M50 6l3-5" fill="none" stroke="#ffd23f" stroke-width="2"/></g>';
    return '<svg class="img pinata" viewBox="-4 -2 108 112" aria-hidden="true"><g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">' + s +
      '<circle cx="50" cy="54" r="23" fill="' + f + '"/><path d="M30 46q5 5 10 0t10 0 10 0 10 0M29 58q5 5 10.500 0t10.500 0 10.500 0 10.500 0M34 69q4 4 8 0t8 0 8 0 8 0" fill="none" stroke="#fff" stroke-width="2.500" opacity=".75"/></g></svg>';
  }
  var HP = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9v6h4l5 4V5L8 9H4z"/><path d="M16 8.500a5 5 0 0 1 0 7M18.500 6a8.500 8.500 0 0 1 0 12" fill="none"/></svg>';
  var ETOILE = '<svg viewBox="0 0 40 40" aria-hidden="true"><path d="M20 3l5.200 10.800 11.800 1.600-8.600 8.300 2.100 11.700L20 29.800 9.500 35.400l2.100-11.700L3 15.400l11.800-1.600z"/></svg>';

  var api = { dessin: dessin, existe: function (id) { return !!D[id] || /^n\d+$/.test(id); }, noms: function () { return Object.keys(D); }, luz: luz, guirlande: guirlande, puesto: puesto, pinata: pinata, HP: HP, ETOILE: ETOILE, encre: K };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else window.FiestaDessins = api;
})();
