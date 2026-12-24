// Hello ! Le voyage en ballon : les mots (anglais britannique, relu mot par mot ; la prononciation « à la française » sert quand l'appareil n'a pas de voix anglaise), leurs dessins, les lieux de la ville.
// Tout est dessiné ici en SVG, dans une case de 100 sur 100, avec le même trait sombre et arrondi.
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
  // ----- le zoo -----
  D.lion = function () { var s = '', i, a; for (i = 0; i < 12; i++) { a = i * Math.PI / 6; s += c((50 + 33 * Math.cos(a)).toFixed(1), (52 + 33 * Math.sin(a)).toFixed(1), 11, '#d9792b'); }
    return s + c(50, 52, 34, '#d9792b', NS) + c(50, 54, 25, '#f9cf6a') + e(50, 64, 11, 8, '#fff3d6', NS) + p('M45 58h10l-5 6z', '#7a4a2a') + museau(64) + yeux(40, 60, 48) + joues(33, 67, 58); };
  D.tiger = function () { return miroir(c(26, 27, 10, '#f39a2b') + c(26, 27, 4.5, '#ffd9c0', NS)) + c(50, 54, 31, '#f39a2b') + miroir(e(35, 65, 11, 9, '#fff', NS)) + e(50, 67, 12, 9, '#fff', NS) +
    p('M50 24v11M41 26l2 9M59 26l-2 9M19.500 50l10 2M20 60h9M80.500 50l-10 2M80 60h-9', 'none', ' stroke-width="4.500"') + p('M45 60h10l-5 6z', '#ff8fa3') + museau(66) + yeux(39, 61, 49) + moustaches(68); };
  D.bear = function () { return miroir(c(24, 28, 11, '#a8703f') + c(24, 28, 5, '#e6c49a', NS)) + c(50, 55, 31, '#a8703f') + e(50, 66, 13, 10, '#f0d5b0', NS) + e(50, 61, 5.5, 4, K, NS) + museau(65) + yeux(38, 62, 49); };
  D.monkey = function () { return miroir(c(17, 52, 11, '#8a5a3c') + c(17, 52, 5.5, '#f2c9a0', NS)) + c(50, 50, 31, '#8a5a3c') + e(40, 46, 12, 13, '#f2c9a0', NS) + e(60, 46, 12, 13, '#f2c9a0', NS) + e(50, 63, 19, 14, '#f2c9a0', NS) +
    yeux(40, 60, 46) + c(47, 58, 1.3, K, NS) + c(53, 58, 1.3, K, NS) + p('M38 66q12 9 24 0') + p('M45 20q5-7 10 0'); };
  D.elephant = function () { return miroir(e(17, 44, 15, 25, '#9aa7b8') + e(18, 45, 8, 16, '#f4b6c2', NS)) + c(50, 42, 28, '#aab6c6') +
    p('M41 56C40 78 44 93 57 93C67 93 69 82 63 80C59 79 59 85 55 84C51 83 58 72 59 56Z', '#aab6c6') + e(50, 56, 8.5, 4, '#aab6c6', NS) + p('M43 68h14M44.500 76h10') +
    miroir(p('M35 58q-4 10 3 14q1-6 3-12z', '#fff')) + yeux(38, 62, 40); };
  D.giraffe = function () { return p('M39 102L42 58h16l3 44z', '#f7cf5a') + c(47, 74, 4, '#c98a3a', NS) + c(54, 88, 4.5, '#c98a3a', NS) + c(45, 94, 3, '#c98a3a', NS) +
    e(27, 32, 9, 5, '#f7cf5a', rot(-25, 27, 32)) + e(73, 32, 9, 5, '#f7cf5a', rot(25, 73, 32)) + p('M43 24v-12M57 24v-12', 'none', ' stroke-width="7"') + p('M43 24v-12M57 24v-12', 'none', ' stroke="#f7cf5a" stroke-width="3"') +
    c(43, 11, 4.5, '#8a5a2c') + c(57, 11, 4.5, '#8a5a2c') + e(50, 40, 17, 20, '#f7cf5a') + e(50, 55, 14, 10, '#fbe8b0') + c(45, 54, 1.6, K, NS) + c(55, 54, 1.6, K, NS) + p('M44 60q6 4 12 0') +
    yeux(41, 59, 39) + c(35, 47, 3, '#c98a3a', NS) + c(64, 31, 3, '#c98a3a', NS) + c(50, 27, 2.6, '#c98a3a', NS); };
  D.zebra = function () { return miroir(p('M31 27l-5-17 15 8z', '#fff')) + p('M42 21q8-15 16 0l-2 8h-12z', K) + p('M30 34C30 16 70 16 70 34L66 66C66 72 34 72 34 66z', '#fff') + e(50, 72, 17, 13, '#5a5468') +
    e(43, 73, 2.4, 3.4, '#2a2238', NS) + e(57, 73, 2.4, 3.4, '#2a2238', NS) + p('M31 34q5 3 9 1M33 53q5 2 8 1M33.500 61q4 2 7 0M69 34q-5 3-9 1M67 53q-5 2-8 1M66.500 61q-4 2-7 0M50 22v11', 'none', ' stroke-width="4.500"') + yeux(41, 59, 44); };
  D.snake = function () { var d = 'M12 80C20 50 38 50 44 68C50 88 66 88 68 66C69 54 66 46 72 36';
    return p(d, 'none', ' stroke-width="18"') + p('M84 20l8-6l5 0M92 14l1-5', 'none', ' stroke="#e2463f" stroke-width="2.500"') + e(75, 28, 14, 11, '#6cc04a', rot(-30, 75, 28)) + p(d, 'none', ' stroke="#6cc04a" stroke-width="12"') +
      p(d, 'none', ' stroke="#3f8f2e" stroke-width="12" stroke-dasharray="5 15" stroke-linecap="butt"') + c(71, 24, 2.8, K, NS) + c(80, 29, 2.8, K, NS); };
  D.penguin = function () { return e(40, 91, 9, 5, '#ff9a2e') + e(60, 91, 9, 5, '#ff9a2e') + miroir(e(22, 58, 7, 20, '#4a4a6a', rot(15, 22, 58))) + e(50, 54, 27, 36, '#4a4a6a') + e(50, 62, 18, 26, '#fff', NS) +
    c(41, 38, 8, '#fff', NS) + c(59, 38, 8, '#fff', NS) + yeux(42, 58, 38, 3) + p('M44 46h12l-6 8z', '#ff9a2e'); };
  D.crocodile = function () { return r(22, 64, 10, 14, 3, '#57a83a') + r(48, 64, 10, 14, 3, '#57a83a') + p('M18 52l5-8 5 7 5-8 5 7 5-7 5 7', '#57a83a') +
    p('M3 58C14 50 26 45 40 46L58 46C60 36 72 36 74 45L92 49C98 51 98 58 92 59L64 64C54 72 30 74 16 66C10 64 6 62 3 58z', '#6fbf4b') + p('M62 57L94 55') +
    p('M66 57.500l2 4 2-4 2 4 2-4 2 4 2-4 2 4 2-4 2 4 2-4 2 4 2-4', '#fff', ' stroke-width="1.500"') + c(66, 42, 4.5, '#fff') + c(67, 42, 2, K, NS) + c(91, 51, 1.2, K, NS) + p('M22 60q14 8 34 4', 'none', ' stroke="#4f9a35" stroke-width="2"'); };
  // ----- la ferme -----
  D.cow = function () { return miroir(p('M30 26q-9-3-9-13q9 2 13 9z', '#f3e3c0') + e(17, 40, 10, 6, '#fff', rot(-15, 17, 40))) + p('M26 40C26 16 74 16 74 40L70 66C70 74 30 74 30 66z', '#fff') +
    p('M27.500 40C28 24 40 20 46 24C48 34 42 46 31 50z', '#4a4458', NS) + c(38, 46, 5.5, '#fff', NS) + e(50, 72, 21, 14, '#f7a8b8') + e(42, 72, 3, 4, '#c9667a', NS) + e(58, 72, 3, 4, '#c9667a', NS) + yeux(38, 62, 46); };
  D.pig = function () { return miroir(p('M24 31l-3-17 19 8z', '#f58fa5')) + c(50, 54, 31, '#f9b4c3') + e(50, 62, 14, 10, '#f58fa5') + e(45, 62, 2.2, 3.5, '#b8546c', NS) + e(55, 62, 2.2, 3.5, '#b8546c', NS) + yeux(37, 63, 46) + p('M42 77q8 5 16 0'); };
  D.horse = function () { return p('M66 26C82 34 80 58 72 74L64 60z', '#4a2f1a') + miroir(p('M37 25l-3-17 13 10z', '#b5733c')) + p('M32 34C32 14 68 14 68 34L65 70C65 78 35 78 35 70z', '#b5733c') + p('M47 24h6l3 40h-12z', '#fff', NS) +
    e(50, 76, 17, 13, '#7a4a28') + e(43, 77, 2.4, 3.4, '#2a1a10', NS) + e(57, 77, 2.4, 3.4, '#2a1a10', NS) + p('M43 15C48 6 58 9 60 16C57 22 52 20 50 29C48 20 43 21 43 15z', '#4a2f1a') + yeux(39, 61, 43); };
  D.sheep = function () { var l = [[42, 50, 16], [58, 44, 16], [72, 52, 15], [64, 64, 14], [48, 66, 14], [80, 62, 9], [30, 36, 8]], s = r(36, 74, 6, 17, 2, '#4a4458') + r(47, 76, 6, 15, 2, '#4a4458') + r(60, 76, 6, 15, 2, '#4a4458') + r(71, 74, 6, 17, 2, '#4a4458');
    l.forEach(function (o) { s += c(o[0], o[1], o[2], '#fff'); }); l.forEach(function (o) { s += c(o[0], o[1], o[2] - 1.4, '#fff', NS); });
    return s + e(13, 44, 6, 3.5, '#4a4458', rot(-20, 13, 44)) + e(37, 44, 6, 3.5, '#4a4458', rot(20, 37, 44)) + e(25, 50, 11, 13, '#4a4458') + c(21, 48, 2.8, '#fff', NS) + c(29, 48, 2.8, '#fff', NS) + c(21.5, 48.5, 1.3, K, NS) + c(29.5, 48.5, 1.3, K, NS); };
  D.hen = function () { return p('M26 58C10 52 8 36 14 27C18 35 22 33 22 25C31 31 33 44 36 52z', '#b5622a') + p('M44 82v10M39 93h9M58 82v10M53 93h9', 'none', ' stroke="#ff9a2e" stroke-width="3.500"') +
    p('M65 29q-1-9 5-6q1-7 7-3q6-1 4 7z', '#e2463f') + e(48, 64, 27, 21, '#e08a3c') + p('M58 62C58 40 62 27 72 27C83 27 85 40 81 50C79 58 75 64 68 70z', '#e08a3c') + e(61, 64, 8, 9, '#e08a3c', NS) +
    p('M83 35l10 4-10 4z', '#ffc83a') + e(82, 49, 3, 5, '#e2463f') + c(75, 37, 2.6, K, NS) + p('M31 60C35 75 55 75 59 60z', '#c97430'); };
  D.duck = function () { return p('M14 62C8 48 20 46 27 54C35 46 56 46 62 58C66 80 30 82 20 76C16 72 14 68 14 62z', '#ffd84a') + p('M79 33h12q4 4 0 8h-12q-3-4 0-8z', '#ff9a2e') + c(66, 36, 15, '#ffd84a') + e(61, 50, 8, 8, '#ffd84a', NS) +
    c(69, 32, 2.8, K, NS) + p('M30 62q10 11 22 0') + p('M5 86q8-6 16 0t16 0 16 0 16 0 16 0 8 0', 'none', ' stroke="#5ab0e8" stroke-width="4"'); };
  D.dog = function () { return miroir(p('M25 30C10 34 9 62 19 71C28 66 30 46 33 34z', '#8a5a3c')) + c(50, 52, 29, '#e9c08a') + e(38, 45, 10, 11, '#8a5a3c', NS) + e(50, 64, 14, 11, '#fff', NS) + p('M45 71h10v6q-5 6-10 0z', '#ff8fa3') +
    e(50, 59, 6, 4.5, K, NS) + museau(63) + yeux(39, 61, 45); };
  D.cat = function () { return miroir(p('M24 37l-3-25 23 12z', '#9aa3b5') + p('M27 31l-1-12 11 6z', '#ffb3c1', NS)) + e(50, 56, 31, 27, '#9aa3b5') + p('M50 30v8M42 31l2 7M58 31l-2 7', 'none', ' stroke="#6b7488" stroke-width="3.500"') +
    miroir(e(38, 52, 5.5, 6.5, '#c8ee6a') + e(38, 52, 1.9, 5, K, NS)) + p('M47 62h6l-3 4z', '#ff8fa3') + p('M50 66q-4 6-9 2M50 66q4 6 9 2') + moustaches(63); };
  D.rabbit = function () { return miroir(e(38, 24, 8, 22, '#fff', rot(-8, 38, 24)) + e(38, 26, 3.5, 15, '#ffb3c1', NS + rot(-8, 38, 26))) + e(50, 62, 27, 25, '#fff') + joues(33, 67, 66) + yeux(40, 60, 56) +
    p('M47 65h6l-3 4z', '#ff8fa3') + p('M50 69v4') + r(46, 73, 8, 8, 1.5, '#fff') + p('M50 73v8', 'none', ' stroke-width="1.500"') + moustaches(66); };
  D.mouse = function () { return miroir(c(26, 34, 17, '#b9b3c4') + c(26, 34, 10, '#ffb3c1', NS)) + p('M24 56C24 36 76 36 76 56C76 74 60 86 50 88C40 86 24 74 24 56z', '#b9b3c4') + c(50, 85, 4.5, '#ff8fa3') + yeux(40, 60, 58) +
    p('M43 80l-18-4M43 84l-18 4M57 80l18-4M57 84l18 4', 'none', ' stroke-width="2"'); };
  // ----- le marché -----
  function feuille(x, y, d) { return p('M' + x + ' ' + y + 'c6-12 20-12 24-4c-6 9-17 10-24 4z', '#6cc04a', d ? rot(d, x, y) : ''); }
  function reflet(x, y) { return e(x, y, 5, 9, '#fff', NS + ' opacity=".45"' + rot(25, x, y)); }
  D.apple = function () { return p('M50 36q0-12 7-18', 'none', ' stroke="#7a4a2a" stroke-width="4"') + feuille(54, 24) + p('M50 36C38 24 14 32 16 58C18 80 36 92 50 86C64 92 82 80 84 58C86 32 62 24 50 36z', '#e8423c') + reflet(30, 52); };
  D.banana = function () { return p('M17 30C21 62 50 84 84 71C89 69 89 62 84 60C60 62 36 50 28 26C26 21 17 23 17 30z', '#ffd84a') + p('M17 30C16 24 27 21 28 26', '#8a5a2c') + p('M84 60C90 62 89 69 84 71', '#8a5a2c') + p('M24 34C32 56 54 70 80 66', 'none', ' stroke="#e0b020" stroke-width="2"'); };
  D.orange_f = function () { return c(50, 56, 32, '#ff9a2e') + feuille(50, 24, -10) + c(50, 25, 3, '#7a4a2a', NS) + reflet(34, 44) + c(58, 62, 1.2, '#e07a1a', NS) + c(66, 52, 1.2, '#e07a1a', NS) + c(52, 74, 1.2, '#e07a1a', NS) + c(40, 66, 1.2, '#e07a1a', NS); };
  D.strawberry = function () { var s = p('M50 94C28 80 12 58 19 40C25 28 42 30 50 34C58 30 75 28 81 40C88 58 72 80 50 94z', '#e8423c'), g = [[34, 46], [50, 48], [66, 46], [40, 60], [58, 60], [48, 74], [30, 58], [70, 58]];
    g.forEach(function (o) { s += e(o[0], o[1], 1.8, 2.6, '#ffe89a', NS); }); return s + p('M50 34L34 22L44 22L50 12L56 22L66 22z', '#4fa83a') + p('M50 34L30 34L42 27zM50 34L70 34L58 27z', '#4fa83a'); };
  D.pear = function () { return p('M50 22q0-8 5-12', 'none', ' stroke="#7a4a2a" stroke-width="4"') + feuille(53, 16, 10) + p('M50 20C40 20 38 34 36 42C30 52 20 60 22 74C24 88 38 94 50 94C62 94 76 88 78 74C80 60 70 52 64 42C62 34 60 20 50 20z', '#c9d94a') + reflet(34, 68); };
  D.grapes = function () { var s = p('M50 10v14', 'none', ' stroke="#7a4a2a" stroke-width="4"') + feuille(52, 20), g = [[29, 38], [43, 38], [57, 38], [71, 38], [36, 51], [50, 51], [64, 51], [43, 64], [57, 64], [50, 77]];
    g.forEach(function (o) { s += c(o[0], o[1], 8.6, '#8a4fd0') + c(o[0] - 2.5, o[1] - 2.5, 2, '#c9a6f0', NS); }); return s; };
  D.lemon = function () { return p('M8 54C14 40 30 26 54 28C70 28 80 36 88 44L95 50L88 58C80 70 66 78 50 76C30 76 16 68 8 54z', '#ffe14a') + feuille(52, 28, -30) + e(36, 44, 9, 5, '#fff', NS + ' opacity=".45"' + rot(-25, 36, 44)); };
  D.cherries = function () { return p('M34 62C36 40 50 22 68 14C66 30 70 46 68 62', 'none', ' stroke="#4fa83a" stroke-width="3.500"') + feuille(66, 16, 20) + c(32, 72, 17, '#d8283a') + c(68, 72, 17, '#d8283a') + reflet(26, 66) + reflet(62, 66); };
  D.carrot = function () { return p('M66 30C62 16 70 10 74 8C74 16 78 22 72 30M70 32C78 22 88 22 92 24C88 30 84 36 74 36M62 30C52 22 54 12 56 10C62 14 66 20 66 28', '#4fa83a') +
    p('M62 28C74 34 76 46 68 54L24 92C18 96 12 90 16 84L44 36C48 28 56 24 62 28z', '#ff8a2a') + p('M50 44l8 6M40 58l8 6M32 72l6 5', 'none', ' stroke="#c9641a" stroke-width="2.500"'); };
  D.tomato = function () { return e(50, 58, 35, 30, '#ea4335') + p('M50 30L36 24L42 32L30 36L44 38L50 46L56 38L70 36L58 32L64 24z', '#4fa83a') + p('M50 30v-10', 'none', ' stroke="#4fa83a" stroke-width="4"') + reflet(30, 54); };
  D.bread = function () { return p('M12 70C6 50 20 34 50 34C80 34 94 50 88 70C88 78 82 80 78 80L22 80C18 80 12 78 12 70z', '#d99a4e') + p('M30 44q6 10 2 20M48 40q6 12 2 24M66 42q6 10 2 22', 'none', ' stroke="#f6d9a0" stroke-width="4"'); };
  D.cheese = function () { return p('M8 68L78 28L92 44V80H8z', '#ffc93c') + p('M8 68L78 28L92 44L24 72z', '#ffe07a') + c(34, 76, 3, '#e0a020') + c(56, 68, 6, '#e0a020') + c(78, 70, 4.5, '#e0a020') + c(70, 54, 3.5, '#e0a020') + c(50, 48, 3.5, '#f0bd45'); };
  D.milk = function () { return p('M40 16h20v12c0 6 10 10 10 22v38c0 4-2 6-6 6H36c-4 0-6-2-6-6V50c0-12 10-16 10-22z', '#fff') + r(37, 8, 26, 9, 3, '#3f9fe0') + r(30, 54, 40, 22, 0, '#bfe0ff') + c(50, 65, 6, '#fff') + p('M36 34q-2 6-2 12', 'none', ' stroke="#bfe0ff" stroke-width="3"'); };
  D.egg = function () { return e(50, 40, 20, 26, '#fff3dc') + p('M24 50h52c0 16-10 26-26 26S24 66 24 50z', '#3f9fe0') + r(45, 76, 10, 10, 0, '#3f9fe0') + e(50, 88, 18, 5, '#3f9fe0') + p('M30 58q20 8 40 0', 'none', ' stroke="#fff" stroke-width="3"') + e(43, 30, 4, 7, '#fff', NS + rot(20, 43, 30)); };
  D.cake = function () { return e(50, 88, 42, 7, '#fff') + r(18, 50, 64, 37, 6, '#e9a56b') + p('M18 62v-6q0-8 8-8h48q8 0 8 8v6q-5 9-10.500 0q-5.500 9-10.500 0q-5.500 9-11 0q-5.500 9-10.500 0q-5.500 9-11 0z', '#ff9ec0') +
    r(30, 30, 6, 18, 2, '#3f9fe0') + r(47, 26, 6, 22, 2, '#ffd23f') + r(64, 30, 6, 18, 2, '#6cc04a') + p('M33 28q-4-6 0-10q4 4 0 10zM50 24q-4-6 0-10q4 4 0 10zM67 28q-4-6 0-10q4 4 0 10z', '#ff9a2e', ' stroke-width="1.500"') + p('M24 76h52', 'none', ' stroke="#c9844a" stroke-width="2.500"'); };
  D.fish = function () { return p('M12 50C26 28 58 26 72 44L92 28V72L72 56C58 74 26 72 12 50z', '#5ab0e8') + p('M44 34q10-12 18 0z', '#3f8fd0') + p('M34 38q8 12 0 24') + c(26, 46, 4, '#fff') + c(26.5, 46.5, 1.8, K, NS) + p('M46 48q5 4 0 8M56 48q5 4 0 8', 'none', ' stroke="#3f8fd0" stroke-width="2.500"'); };
  // ----- la famille -----
  function perso(o) { return (o.dos || '') + p('M14 102C16 84 34 79 50 79C66 79 84 84 86 102z', o.habit) + (o.col || '') + c(24, 52, 5, PEAU) + c(76, 52, 5, PEAU) + c(50, 50, 26, PEAU) + (o.dessus || '') + yeux(40, 60, 52) + (o.sansJoues ? '' : joues(33, 67, 60)) + (o.bouche || p('M42 62q8 7 16 0')) + (o.plus || ''); }
  var LUNETTES = c(40, 52, 8.5, 'none', ' stroke-width="2.500"') + c(60, 52, 8.5, 'none', ' stroke-width="2.500"') + p('M48.500 52h3M31.500 51l-7-2M68.500 51l7-2', 'none', ' stroke-width="2.500"');
  D.mother = function () { return perso({ habit: '#e85d8a', dos: p('M20 56C14 12 86 12 80 56L85 92H15z', '#5a3320'), dessus: p('M25 47C28 21 72 21 75 47C64 32 40 34 25 47z', '#5a3320'), bouche: p('M42 62q8 8 16 0z', '#e2463f'), plus: c(24, 61, 3.2, '#ffd23f') + c(76, 61, 3.2, '#ffd23f') }); };
  D.father = function () { return perso({ habit: '#3f7fd0', col: p('M40 80l10 9 10-9', 'none', ' stroke="#fff"'), sansJoues: 1, dessus: p('M23 46C20 15 80 15 77 46C70 34 60 32 50 32C40 32 30 34 23 46z', '#2a2238') + p('M25 56C26 88 74 88 75 56C68 66 60 61 50 61C40 61 32 66 25 56z', '#2a2238'), bouche: p('M44 68q6 5 12 0', 'none', ' stroke="#fff"') }); };
  D.sister = function () { return perso({ habit: '#8a4fd0', dos: c(15, 54, 11, '#e0803a') + c(85, 54, 11, '#e0803a') + p('M20 40l-9-6v12zM20 40l9-6v12z', '#ff6fa5') + p('M80 40l-9-6v12zM80 40l9-6v12z', '#ff6fa5'), dessus: p('M24 48C24 17 76 17 76 48C66 34 34 34 24 48z', '#e0803a') }); };
  D.brother = function () { return perso({ habit: '#2f9e6e', dessus: p('M24 44C24 15 76 15 76 44z', '#e2463f') + p('M70 44h22q3 8-4 8H64z', '#c0302a') + c(50, 20, 3, '#fff', NS), bouche: p('M40 61h20q-2 10-10 10t-10-10z', '#fff'),
    plus: c(35, 58, 1, '#a8703f', NS) + c(38, 60, 1, '#a8703f', NS) + c(65, 58, 1, '#a8703f', NS) + c(62, 60, 1, '#a8703f', NS) }); };
  D.baby = function () { return p('M22 102C24 88 36 84 50 84C64 84 76 88 78 102z', '#ffe14a') + c(19, 54, 5.5, PEAU) + c(81, 54, 5.5, PEAU) + c(50, 52, 31, PEAU) + p('M50 21q-9-10 2-13q9 1 2 9', 'none', ' stroke="#5a3320"') + yeux(38, 62, 50, 4) + joues(30, 70, 60) +
    c(50, 67, 9.5, '#6cc5f0') + c(50, 67, 4, '#fff') + c(50, 80, 5, 'none', ' stroke="#6cc5f0" stroke-width="3"'); };
  D.grandma = function () { return perso({ habit: '#2f9e9e', dos: c(50, 15, 11, '#d5d9e2'), dessus: p('M23 48C22 17 78 17 77 48C70 34 30 34 23 48z', '#d5d9e2') + LUNETTES, plus: c(38, 86, 2.5, '#fff', ' stroke-width="1.500"') + c(46, 89, 2.5, '#fff', ' stroke-width="1.500"') + c(54, 89, 2.5, '#fff', ' stroke-width="1.500"') + c(62, 86, 2.5, '#fff', ' stroke-width="1.500"') }); };
  D.grandpa = function () { return perso({ habit: '#a8703f', sansJoues: 1, dessus: miroir(p('M24 54C16 44 20 30 30 28C26 36 28 46 27 54z', '#d5d9e2')) + LUNETTES, bouche: p('M35 63C42 55 48 59 50 61C52 59 58 55 65 63C58 69 52 67 50 65C48 67 42 69 35 63z', '#d5d9e2'),
    plus: p('M50 88l-10-6v12zM50 88l10-6v12z', '#e2463f') }); };
  // ----- le corps -----
  D.head = function () { return c(21, 56, 6, PEAU) + c(79, 56, 6, PEAU) + c(50, 54, 30, PEAU) + p('M21 50C20 14 80 14 79 50C70 36 58 34 50 34C42 34 30 36 21 50z', '#7a4a2a') + yeux(39, 61, 56) + joues(31, 69, 65) + p('M41 68q9 8 18 0') + p('M50 58v4', 'none', ' stroke-width="2.500"'); };
  D.hair = function () { return r(42, 76, 16, 22, 4, PEAU) + p('M18 92C10 30 30 8 50 8C70 8 90 30 82 92C74 84 68 92 60 86C54 94 46 94 40 86C32 92 26 84 18 92z', '#e0803a') + p('M36 30C30 50 34 66 32 80M50 22C46 46 54 62 50 82M64 30C70 50 64 66 68 80', 'none', ' stroke="#b85f24" stroke-width="2.500"') +
    r(60, 12, 30, 12, 3, '#ff6fa5', rot(35, 60, 12)) + p('M61 24l-4 8M67 28l-4 8M73 32l-4 8M79 36l-4 8', 'none', ' stroke-width="2.500"'); };
  D.eye = function () { return p('M6 52Q50 12 94 52Q50 90 6 52z', '#fff') + c(50, 51, 19, '#4f9be0') + c(50, 51, 9, K, NS) + c(56, 45, 4, '#fff', NS) + p('M20 34l-6-8M36 25l-3-9M54 22l1-10M70 26l5-9M84 36l7-7'); };
  D.nose = function () { return p('M42 12C42 36 28 54 24 66C20 80 34 88 44 82C48 86 52 86 56 82C66 88 80 80 76 66C72 54 58 36 58 12', PEAU) + e(38, 76, 5, 3.5, '#8a4a2a', NS) + e(62, 76, 5, 3.5, '#8a4a2a', NS) + p('M44 82q6 4 12 0', 'none', ' stroke-width="2"'); };
  D.mouth = function () { return p('M10 42Q50 54 90 42Q84 82 50 84Q16 82 10 42z', '#7a2233', ' stroke="#e2463f" stroke-width="7"') + p('M19 46Q50 57 81 46L79 55Q50 65 21 55z', '#fff', NS) + e(50, 74, 18, 7, '#ff7f96', NS) + p('M36 53v8M50 55v8M64 53v8', 'none', ' stroke="#d5d9e2" stroke-width="1.500"'); };
  D.ear = function () { return p('M60 12C36 8 22 28 26 50C28 62 38 66 40 76C42 90 58 94 64 82C68 76 60 70 62 62C78 52 82 20 60 12z', PEAU) + p('M58 26C44 24 36 38 40 50C44 56 52 52 49 44M48 60q8 4 5 14', 'none', ' stroke="#b0703f"'); };
  function main(f) { return r(24, 26, 11, 34, 5.5, f) + r(37, 14, 11, 44, 5.5, f) + r(50, 16, 11, 42, 5.5, f) + r(63, 24, 11, 36, 5.5, f) + p('M31 72L13 51', 'none', ' stroke-width="17"') + p('M31 72L13 51', 'none', ' stroke="' + f + '" stroke-width="11"') + r(24, 48, 50, 42, 15, f) + r(26, 50, 46, 14, 5, f, NS) + r(25.6, 62, 8, 14, 3, f, NS); }
  D.hand = function () { return main(PEAU) + p('M36 72q12 6 26-2', 'none', ' stroke="#b0703f" stroke-width="2"'); };
  D.foot = function () { return p('M40 40C28 40 24 60 30 76C34 92 44 98 54 96C68 93 68 78 66 64C64 48 56 38 40 40z', PEAU) + c(32, 28, 8.5, PEAU) + c(47, 21, 7, PEAU) + c(60, 23, 6.3, PEAU) + c(70, 29, 5.6, PEAU) + c(78, 37, 5, PEAU); };
  D.arm = function () { return r(2, 58, 24, 32, 6, '#e2463f') + p('M24 62C34 46 54 48 60 60L64 30C66 20 82 22 81 32L78 70C76 88 50 92 24 88z', PEAU) + c(73, 21, 12, PEAU) + p('M66 16h13M65 22h12', 'none', ' stroke="#b0703f" stroke-width="2"') + p('M30 62q14-10 26 0', 'none', ' stroke="#b0703f" stroke-width="2"'); };
  D.leg = function () { return p('M36 28h26L60 72C72 76 86 80 86 90V94H40C34 94 32 90 33 84C36 66 37 48 36 28z', PEAU) + p('M32 6h34l-2 26H34z', '#3f7fd0') + p('M44 52q6 4 12 0M74 94v-7M80 94v-6', 'none', ' stroke="#b0703f" stroke-width="2"'); };
  // ----- la météo -----
  D.sun = function () { var s = '', i, a; for (i = 0; i < 8; i++) { a = i * Math.PI / 4; s += p('M' + (50 + 32 * Math.cos(a)).toFixed(1) + ' ' + (50 + 32 * Math.sin(a)).toFixed(1) + 'L' + (50 + 43 * Math.cos(a)).toFixed(1) + ' ' + (50 + 43 * Math.sin(a)).toFixed(1), 'none', ' stroke="#ffab1a" stroke-width="7"'); }
    return s + c(50, 50, 24, '#ffd23f') + yeux(42, 58, 47, 3) + p('M41 55q9 8 18 0') + joues(36, 64, 55); };
  D.cloud = function () { return '<g transform="translate(-14 -6) scale(1.28)">' + nuage('#fff') + '</g>' + p('M34 62q16 6 32 0', 'none', ' stroke="#bfd8ee" stroke-width="2.500"'); };
  function goutte(x, y) { return p('M' + x + ' ' + y + 'q-7 10 0 14q7-4 0-14z', '#4f9be0', ' stroke-width="2"'); }
  D.rain = function () { return '<g transform="translate(0 -22)">' + nuage('#b8c4d6') + '</g>' + goutte(30, 58) + goutte(50, 62) + goutte(70, 58) + goutte(40, 78) + goutte(60, 80); };
  function flocon(x, y, t) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + t + ')">' + p('M0-8V8M-7-4L7 4M-7 4L7-4', 'none', ' stroke="#4fb0e8" stroke-width="2.800"') + '</g>'; }
  D.snow = function () { return '<g transform="translate(0 -22)">' + nuage('#e4ecf6') + '</g>' + flocon(30, 66, 1) + flocon(52, 72, 1.2) + flocon(72, 64, 0.9) + flocon(40, 88, 0.9) + flocon(66, 88, 1); };
  D.wind = function () { return p('M8 38h50c14 0 14-20 0-18c-6 1-8 6-6 10M8 56h70c16 0 14 22-2 18c-5-2-6-6-4-10M16 74h30c10 0 10 14 0 13', 'none', ' stroke="#6fb0d6" stroke-width="6"') +
    p('M78 26c6-8 14-6 16 0c-4 6-12 6-16 0z', '#e08a3c') + p('M22 88c2-8 10-9 14-4c-2 6-9 8-14 4z', '#6cc04a'); };
  D.storm = function () { return '<g transform="translate(0 -24)">' + nuage('#7d8799') + '</g>' + p('M54 46L36 72h12l-6 24 24-32H54l8-18z', '#ffd23f'); };
  D.rainbow = function () { var k = ['#e8423c', '#ff9a2e', '#ffe14a', '#6cc04a', '#4f9be0', '#8a4fd0'], s = p('M9.500 76a40.500 40.500 0 0 1 81 0', 'none', ' stroke-width="3"') + p('M38.500 76a11.500 11.500 0 0 1 23 0', 'none', ' stroke-width="3"');
    k.forEach(function (f, i) { var q = 38 - i * 5; s += p('M' + (50 - q) + ' 76a' + q + ' ' + q + ' 0 0 1 ' + (2 * q) + ' 0', 'none', ' stroke="' + f + '" stroke-width="5.200" stroke-linecap="butt"'); });
    return s + '<g transform="translate(-9 44) scale(.55)">' + nuage('#fff') + '</g><g transform="translate(54 44) scale(.55)">' + nuage('#fff') + '</g>'; };
  // ----- les vêtements (la couleur se choisit) -----
  D.hat = function (f) { f = f || '#f6c85f'; return e(50, 68, 43, 13, f) + p('M25 66C25 28 75 28 75 66C60 74 40 74 25 66z', f) + p('M25.500 56Q50 66 74.500 56L75 66Q50 76 25 66z', '#fff'); };
  D.tshirt = function (f) { f = f || '#3f9fe0'; return p('M33 16L10 30L20 48L32 41V88H68V41L80 48L90 30L67 16C62 26 38 26 33 16z', f) + p('M33 16C38 26 62 26 67 16', 'none', ' stroke="#fff" stroke-width="2.500" transform="translate(0 4)"'); };
  D.dress = function (f) { f = f || '#ff6fa5'; return p('M38 10L35 24C40 30 40 36 38 42L16 90H84L62 42C60 36 60 30 65 24L62 10C56 20 44 20 38 10z', f) + p('M38 42h24', 'none', ' stroke="#fff" stroke-width="4"') + c(36, 68, 3, '#fff', NS) + c(52, 60, 3, '#fff', NS) + c(64, 74, 3, '#fff', NS) + c(46, 80, 3, '#fff', NS); };
  D.trousers = function (f) { f = f || '#3f7fd0'; return p('M27 10h46l7 82H56l-6-52-6 52H20z', f) + p('M27.500 20h45', 'none', ' stroke="#fff" stroke-width="2.500"') + p('M34 26q0 8 8 8M66 26q0 8-8 8', 'none', ' stroke-width="2"'); };
  function chaussure(f) { return p('M8 62C8 50 14 44 22 44H36C40 52 52 58 66 60C80 62 88 66 88 74V80H8z', f) + r(6, 76, 84, 9, 4.5, '#fff') + p('M40 50l8-5M47 55l8-5M54 58l7-4', 'none', ' stroke="#fff" stroke-width="2.500"'); }
  D.shoes = function (f) { f = f || '#e2463f'; return '<g transform="translate(18 -26) scale(.82)">' + chaussure(f) + '</g><g transform="translate(0 8)">' + chaussure(f) + '</g>'; };
  function chaussette(f) { return p('M34 10h24v44l18 14C84 74 82 90 70 90H46C36 90 32 80 34 68z', f) + r(32, 8, 28, 12, 4, '#fff') + p('M35 30h22M35 40h22', 'none', ' stroke="#fff" stroke-width="3.500"'); }
  D.socks = function (f) { f = f || '#6cc04a'; return '<g transform="translate(-22 0) scale(.92)">' + chaussette(f) + '</g><g transform="translate(18 8) scale(.92)">' + chaussette(f) + '</g>'; };
  D.coat = function (f) { f = f || '#a8703f'; return p('M36 8L16 20L6 62L21 67L28 44L26 94H74L72 44L79 67L94 62L84 20L64 8L50 24z', f) + p('M50 24V94M36 8L50 24L64 8', 'none') + c(43, 40, 2.6, '#fff') + c(43, 56, 2.6, '#fff') + c(43, 72, 2.6, '#fff') + p('M56 66h12', 'none', ' stroke-width="2.500"'); };
  D.scarf = function (f) { f = f || '#e2463f'; return r(30, 40, 16, 50, 3, f) + r(52, 40, 16, 38, 3, f) + p('M33 90v7M38 90v7M43 90v7M55 78v7M60 78v7M65 78v7', 'none', ' stroke-width="2.500"') + p('M31 62h14M31 74h14M53 56h14M53 66h14', 'none', ' stroke="#fff" stroke-width="3.500"') +
    p('M22 34C22 14 78 14 78 34C78 52 22 52 22 34z', f) + e(50, 30, 15, 7, '#fff') + p('M30 42l5-7M46 46l1-8M62 45l-3-8', 'none', ' stroke="#fff" stroke-width="3.500"'); };
  D.skirt = function (f) { f = f || '#8a4fd0'; return p('M30 32h40l20 52q-40 14-80 0z', f) + r(28, 20, 44, 12, 4, f) + p('M28 26h44', 'none', ' stroke="#fff" stroke-width="2.500"') + p('M40 34l-8 54M50 34v58M60 34l8 54', 'none', ' stroke-width="2"'); };
  D.gloves = function (f) { f = f || '#3f9fe0'; var g = main(f) + r(26, 82, 46, 14, 4, '#fff'); return '<g transform="translate(-6 20) scale(.6)">' + g + '</g><g transform="translate(106 20) scale(-.6 .6)">' + g + '</g>'; };
  // ----- les salutations -----
  function enfant(dos) { return p('M28 102C28 80 38 74 50 74C62 74 72 80 72 102z', '#3f9fe0') + p('M66 82L85 50', 'none', ' stroke-width="13"') + p('M66 82L85 50', 'none', ' stroke="#3f9fe0" stroke-width="7"') + c(86, 45, 8.5, PEAU) + p('M72 30q5-9 13-10M97 36q4 7 2 15') +
    c(50, 48, 23, PEAU) + (dos ? p('M27 50C24 18 76 18 73 50C73 70 27 70 27 50z', '#7a4a2a') : p('M27 46C26 18 74 18 73 46C64 34 36 34 27 46z', '#7a4a2a') + yeux(42, 58, 50) + joues(36, 64, 57) + p('M42 58h16q-2 9-8 9t-8-9z', '#fff')); }
  D.hello = function () { return c(16, 18, 10, '#ffd23f') + enfant(false); };
  D.goodbye = function () { return r(4, 20, 24, 76, 3, '#c58d55') + c(22, 60, 2.5, '#ffd23f') + '<g transform="translate(14 6) scale(.9)">' + enfant(true) + r(38, 78, 24, 22, 5, '#e2463f') + '</g>'; };
  D.goodnight = function () { return r(5, 5, 90, 90, 16, '#2c3a78') + p('M70 14a17 17 0 1 0 14 26a14 14 0 0 1-14-26z', '#ffe14a') + c(24, 22, 2.2, '#fff', NS) + c(42, 14, 1.8, '#fff', NS) + c(34, 36, 1.6, '#fff', NS) + c(54, 30, 2, '#fff', NS) +
    r(14, 56, 34, 20, 8, '#fff') + c(34, 62, 13, PEAU) + p('M22 58C24 44 44 44 46 58C40 52 28 52 22 58z', '#7a4a2a') + p('M27 63q3 3 6 0M37 63q3 3 6 0', 'none', ' stroke-width="2"') + p('M12 90V72C30 62 60 62 88 70V90z', '#e2463f') + p('M12 76C30 66 60 66 88 74', 'none', ' stroke="#fff" stroke-width="3"'); };
  D.thanks = function () { return p('M50 6C44-2 32 4 36 14C38 20 46 24 50 28C54 24 62 20 64 14C68 4 56-2 50 6z', '#ff6fa5', ' transform="translate(0 4)"') + r(22, 50, 56, 42, 4, '#e2463f') + r(18, 40, 64, 14, 4, '#ef6a5e') + r(44, 40, 12, 52, 0, '#ffd23f') +
    p('M50 40C40 28 28 32 34 40zM50 40C60 28 72 32 66 40z', '#ffd23f'); };
  // ----- couleurs et nombres -----
  function ballon(f) { return p('M50 78q-7 8 0 13q5 4 0 9', 'none', ' stroke-width="2"') + p('M45 80l5-8 5 8z', f) + e(50, 42, 28, 34, f) + e(39, 28, 6, 11, '#fff', NS + ' opacity=".5"' + rot(22, 39, 28)); }
  var TEINTES = ['#e2463f', '#3f7fd0', '#2f9e6e', '#f08a24', '#8a4fd0', '#d9488f'];
  function nombre(n) { var s = '<text x="50" y="' + (n > 10 ? 60 : 64) + '" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="' + (n > 9 ? 56 : 62) + '" fill="' + TEINTES[n % 6] + '" stroke-width="2.500" paint-order="stroke">' + n + '</text>', i, k, m;
    for (i = 0; i < n; i++) { k = i % 10; m = n > 10 ? (i < 10 ? 10 : n - 10) : n; s += c((50 - (m - 1) * 4.4 + k * 8.8).toFixed(1), n > 10 ? (i < 10 ? 76 : 87) : 82, 3.3, '#ffd23f', ' stroke-width="1.500"'); }
    return s; }

  function svg(dedans, cls) { return '<svg class="img ' + (cls || '') + '" viewBox="0 0 100 100" aria-hidden="true"><g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">' + dedans + '</g></svg>'; }

  // ----- les mots : [id, anglais, français, « prononciation », article, pluriel, en plus] -----
  // la prononciation est celle de l'anglais britannique (le r final ne s'entend pas) ; une consonne finale qui se dit est doublée ou suivie d'un e, sinon un lecteur français la croirait muette (« foot » : foutt)
  // le « th » : « ç » quand on souffle, la langue entre les dents (mouth : maouç, à ne pas confondre avec mouse : maouss) ; « z » quand la voix vibre (mother : meu-zeu). Contrôle : verifier.js
  var MOTS = {}, THEMES = {};
  function theme(nom, liste) { THEMES[nom] = liste.map(function (l) { var m = { id: l[0], en: l[1], fr: l[2], pron: l[3], art: l[4] || '', pl: l[5] || '', theme: nom }, x = l[6] || {}, k; for (k in x) m[k] = x[k]; MOTS[m.id] = m; return m.id; }); }
  theme('famille', [
    ['mother', 'mother', 'la mère', 'meu-zeu', 'a', 'mothers', { mon: 'ma mère' }], ['father', 'father', 'le père', 'fa-zeu', 'a', 'fathers', { mon: 'mon père' }],
    ['sister', 'sister', 'la sœur', 'sis-teu', 'a', 'sisters', { mon: 'ma sœur' }], ['brother', 'brother', 'le frère', 'breu-zeu', 'a', 'brothers', { mon: 'mon frère' }],
    ['baby', 'baby', 'le bébé', 'bèï-bi', 'a', 'babies'], ['grandma', 'grandma', 'mamie', 'grann-ma', 'a', 'grandmas', { mon: 'ma mamie' }], ['grandpa', 'grandpa', 'papi', 'grann-pa', 'a', 'grandpas', { mon: 'mon papi' }]]);
  theme('couleurs', [
    ['red', 'red', 'rouge', 'rèd', '', '', { hex: '#e8423c' }], ['blue', 'blue', 'bleu', 'blou', '', '', { hex: '#3f8fe0' }], ['yellow', 'yellow', 'jaune', 'yè-lô', '', '', { hex: '#ffd92e' }], ['green', 'green', 'vert', 'grine', '', '', { hex: '#4fb04a' }],
    ['orange', 'orange', 'orange', 'o-rinndj', '', '', { hex: '#ff8f1f' }], ['pink', 'pink', 'rose', 'pinnk', '', '', { hex: '#ff7fb6' }], ['purple', 'purple', 'violet', 'peu-peul', '', '', { hex: '#8a4fd0' }], ['black', 'black', 'noir', 'blak', '', '', { hex: '#3a3440' }],
    ['white', 'white', 'blanc', 'ouaïtt', '', '', { hex: '#ffffff' }], ['brown', 'brown', 'marron', 'braoune', '', '', { hex: '#96592c' }]]);
  var NB = ['one,ouane,un', 'two,tou,deux', 'three,çrii,trois', 'four,fô,quatre', 'five,faïv,cinq', 'six,siks,six', 'seven,sè-veune,sept', 'eight,èïtt,huit', 'nine,naïne,neuf', 'ten,tène,dix', 'eleven,i-lè-veune,onze', 'twelve,touèlv,douze',
    'thirteen,çeu-tine,treize', 'fourteen,fô-tine,quatorze', 'fifteen,fif-tine,quinze', 'sixteen,siks-tine,seize', 'seventeen,sè-veune-tine,dix-sept', 'eighteen,èï-tine,dix-huit', 'nineteen,naïne-tine,dix-neuf', 'twenty,touènn-ti,vingt'];
  theme('nombres', NB.map(function (t, i) { t = t.split(','); return ['n' + (i + 1), t[0], t[2], t[1], '', '', { n: i + 1 }]; }));
  theme('zoo', [
    ['lion', 'lion', 'un lion', 'laï-eune', 'a', 'lions'], ['elephant', 'elephant', 'un éléphant', 'è-li-feunnte', 'an', 'elephants'], ['monkey', 'monkey', 'un singe', 'meunn-ki', 'a', 'monkeys'], ['giraffe', 'giraffe', 'une girafe', 'dji-raf', 'a', 'giraffes'],
    ['zebra', 'zebra', 'un zèbre', 'zè-bra', 'a', 'zebras'], ['tiger', 'tiger', 'un tigre', 'taï-gueu', 'a', 'tigers'], ['bear', 'bear', 'un ours', 'bè-eu', 'a', 'bears'], ['snake', 'snake', 'un serpent', 'snèïk', 'a', 'snakes'],
    ['penguin', 'penguin', 'un manchot', 'pènn-gouine', 'a', 'penguins'], ['crocodile', 'crocodile', 'un crocodile', 'cro-co-daïl', 'a', 'crocodiles']]);
  theme('ferme', [
    ['cow', 'cow', 'une vache', 'kaou', 'a', 'cows', { les: 'vaches' }], ['pig', 'pig', 'un cochon', 'pig', 'a', 'pigs', { les: 'cochons' }], ['horse', 'horse', 'un cheval', 'hôss', 'a', 'horses', { les: 'chevaux' }], ['sheep', 'sheep', 'un mouton', 'chiip', 'a', 'sheep', { les: 'moutons' }],
    ['hen', 'hen', 'une poule', 'hène', 'a', 'hens', { les: 'poules' }], ['duck', 'duck', 'un canard', 'deuk', 'a', 'ducks', { les: 'canards' }], ['dog', 'dog', 'un chien', 'dog', 'a', 'dogs', { les: 'chiens' }], ['cat', 'cat', 'un chat', 'katt', 'a', 'cats', { les: 'chats' }],
    ['rabbit', 'rabbit', 'un lapin', 'ra-bitt', 'a', 'rabbits', { les: 'lapins' }], ['mouse', 'mouse', 'une souris', 'maouss', 'a', 'mice', { les: 'souris' }]]);
  theme('nourriture', [
    ['apple', 'apple', 'une pomme', 'a-peul', 'an', 'apples', { les: 'pommes', aime: 'les pommes', compte: 1 }], ['banana', 'banana', 'une banane', 'beu-na-na', 'a', 'bananas', { les: 'bananes', aime: 'les bananes', compte: 1 }],
    ['orange_f', 'orange', 'une orange', 'o-rinndj', 'an', 'oranges', { les: 'oranges', aime: 'les oranges', compte: 1 }], ['strawberry', 'strawberry', 'une fraise', 'strô-beu-ri', 'a', 'strawberries', { les: 'fraises', aime: 'les fraises', compte: 1 }],
    ['pear', 'pear', 'une poire', 'pè-eu', 'a', 'pears', { les: 'poires', aime: 'les poires', compte: 1 }], ['grapes', 'grapes', 'du raisin', 'grèïps', '', 'grapes', { aime: 'le raisin' }],
    ['lemon', 'lemon', 'un citron', 'lè-meune', 'a', 'lemons', { les: 'citrons', aime: 'les citrons', compte: 1 }], ['cherries', 'cherries', 'des cerises', 'tchè-rize', '', 'cherries', { aime: 'les cerises' }],
    ['carrot', 'carrot', 'une carotte', 'ka-reutt', 'a', 'carrots', { les: 'carottes', aime: 'les carottes', compte: 1 }], ['tomato', 'tomato', 'une tomate', 'teu-ma-tô', 'a', 'tomatoes', { les: 'tomates', aime: 'les tomates', compte: 1 }],
    ['bread', 'bread', 'du pain', 'brèd', '', 'bread', { aime: 'le pain' }], ['cheese', 'cheese', 'du fromage', 'tchiiz', '', 'cheese', { aime: 'le fromage' }], ['milk', 'milk', 'du lait', 'milk', '', 'milk', { aime: 'le lait' }],
    ['egg', 'egg', 'un œuf', 'èg', 'an', 'eggs', { les: 'œufs', aime: 'les œufs', compte: 1 }], ['cake', 'cake', 'un gâteau', 'kèïk', 'a', 'cakes', { les: 'gâteaux', aime: 'les gâteaux', compte: 1 }], ['fish', 'fish', 'un poisson', 'fich', 'a', 'fish', { aime: 'le poisson' }]]);
  theme('corps', [
    ['head', 'head', 'la tête', 'hèd', 'a', 'heads', { ton: 'ta tête' }], ['eye', 'eye', 'l’œil', 'aï', 'an', 'eyes', { ton: 'ton œil' }], ['nose', 'nose', 'le nez', 'nôze', 'a', 'noses', { ton: 'ton nez' }], ['mouth', 'mouth', 'la bouche', 'maouç', 'a', 'mouths', { ton: 'ta bouche' }],
    ['ear', 'ear', 'l’oreille', 'i-eu', 'an', 'ears', { ton: 'ton oreille' }], ['hand', 'hand', 'la main', 'hannd', 'a', 'hands', { ton: 'ta main' }], ['foot', 'foot', 'le pied', 'foutt', 'a', 'feet', { ton: 'ton pied' }], ['arm', 'arm', 'le bras', 'âm', 'an', 'arms', { ton: 'ton bras' }],
    ['leg', 'leg', 'la jambe', 'lèg', 'a', 'legs', { ton: 'ta jambe' }], ['hair', 'hair', 'les cheveux', 'hè-eu', '', 'hair', { ton: 'tes cheveux' }]]);
  theme('meteo', [
    ['sun', 'sun', 'le soleil', 'seune', '', '', { adj: 'sunny', ilfait: 'Il y a du soleil.' }], ['cloud', 'cloud', 'le nuage', 'klaoud', 'a', 'clouds', { adj: 'cloudy', ilfait: 'Il y a des nuages.' }], ['rain', 'rain', 'la pluie', 'rèïne', '', '', { adj: 'rainy', ilfait: 'Il pleut.' }],
    ['snow', 'snow', 'la neige', 'snô', '', '', { adj: 'snowy', ilfait: 'Il neige.' }], ['wind', 'wind', 'le vent', 'ouinnd', '', '', { adj: 'windy', ilfait: 'Il y a du vent.' }], ['storm', 'storm', 'l’orage', 'stôm', 'a', 'storms', { adj: 'stormy', ilfait: 'Il y a de l’orage.' }],
    ['rainbow', 'rainbow', 'l’arc-en-ciel', 'rèïne-bô', 'a', 'rainbows']]);
  theme('vetements', [
    ['hat', 'hat', 'un chapeau', 'hatt', 'a', 'hats', { teint: 1, acc: 'm' }], ['tshirt', 'T-shirt', 'un tee-shirt', 'ti-cheutt', 'a', 'T-shirts', { teint: 1, acc: 'm' }], ['dress', 'dress', 'une robe', 'drèss', 'a', 'dresses', { teint: 1, acc: 'f' }], ['trousers', 'trousers', 'un pantalon', 'traou-zeuz', '', 'trousers', { teint: 1, acc: 'm' }],
    ['shoes', 'shoes', 'des chaussures', 'chouze', '', 'shoes', { teint: 1, acc: 'fp' }], ['socks', 'socks', 'des chaussettes', 'soks', '', 'socks', { teint: 1, acc: 'fp' }], ['coat', 'coat', 'un manteau', 'kôtt', 'a', 'coats', { teint: 1, acc: 'm' }], ['scarf', 'scarf', 'une écharpe', 'skâf', 'a', 'scarves', { teint: 1, acc: 'f' }],
    ['skirt', 'skirt', 'une jupe', 'skeutt', 'a', 'skirts', { teint: 1, acc: 'f' }], ['gloves', 'gloves', 'des gants', 'gleuvz', '', 'gloves', { teint: 1, acc: 'mp' }]]);
  theme('salut', [['hello', 'hello', 'bonjour', 'hè-lô'], ['goodbye', 'goodbye', 'au revoir', 'goud-baï'], ['goodnight', 'good night', 'bonne nuit', 'goud naïtt'], ['thanks', 'thank you', 'merci', 'çannk iou']]);

  // la couleur en français, accordée avec le vêtement : une robe verte, des chaussures bleues (orange et marron ne changent jamais)
  var FEM = { bleu: 'bleue', vert: 'verte', violet: 'violette', noir: 'noire', blanc: 'blanche' };
  function habille(vet, coul) {
    var c = MOTS[coul].fr, a = MOTS[vet].acc;
    if (c !== 'orange' && c !== 'marron') { if (a.charAt(0) === 'f') c = FEM[c] || c; if (a.charAt(1) === 'p') c += 's'; }
    return MOTS[vet].fr + ' ' + c;
  }

  function dessin(id, teinte, cls) {
    var m = MOTS[id];
    if (m.theme === 'couleurs') return svg(ballon(m.hex), cls);
    if (m.theme === 'nombres') return svg(nombre(m.n), cls);
    return svg(D[id](teinte), cls);
  }

  // ----- Kiko le perroquet et la montgolfière -----
  function kiko() {
    return '<svg class="kiko" viewBox="0 0 120 140" aria-hidden="true"><g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">' +
      p('M38 98L22 132Q34 134 40 126Q44 136 54 132L58 108z', '#e2463f') + e(60, 84, 30, 36, '#3fb56a') + e(54, 120, 8, 4.5, '#ff9a2e') + e(72, 119, 8, 4.5, '#ff9a2e') + e(65, 92, 17, 24, '#ffe14a', NS) +
      '<g class="aile">' + p('M33 72C25 96 38 114 52 112C52 96 46 84 33 72z', '#2b8f52') + '</g>' + p('M53 20C48 4 60 4 61 14C66 0 78 6 71 20z', '#e2463f') + c(61, 44, 27, '#3fb56a') +
      '<g class="bec">' + p('M80 54q8 2 9 13q-9 1-12-8z', '#e07a1a') + '</g>' + p('M82 40C99 40 102 58 90 65C91 57 87 53 79 54z', '#ff9a2e') + c(69, 39, 9.5, '#fff') + c(71.5, 40, 4.4, K, NS) + c(73, 38.5, 1.6, '#fff', NS) + '</g></svg>';
  }
  function montgolfiere() {
    return '<g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">' + p('M47 124l5 20M73 124l-5 20M60 124v20') +
      p('M60 4C24 4 6 32 6 58C6 86 34 104 46 120H74C86 104 114 86 114 58C114 32 96 4 60 4z', '#e8423c') + p('M60 4C36 18 32 80 50 120H70C88 80 84 18 60 4z', '#ffd23f') + p('M60 4C53 30 53 90 57 120H63C67 90 67 30 60 4z', '#3fb5c9') +
      r(43, 118, 34, 8, 4, '#8a4fd0') + c(60, 138, 9, '#3fb56a') + p('M66 136q8 0 7 7q-5 1-8-3z', '#ff9a2e') + c(62, 135, 2, K, NS) + p('M57 129q3-6 7 0', '#e2463f') + r(46, 142, 28, 22, 5, '#c58d55') + p('M46 150h28M46 157h28M55 142v22M65 142v22', 'none', ' stroke="#8a5a2e" stroke-width="1.500"') + '</g>';
  }

  // ----- les huit lieux (dans une case de 160 sur 130, posés sur le sol en y = 124) -----
  var L = {};
  L.maison = function () { return r(104, 22, 14, 30, 2, '#c0302a') + c(112, 12, 6, '#fff', NS + ' opacity=".8"') + c(120, 2, 8, '#fff', NS + ' opacity=".7"') + r(34, 60, 92, 64, 4, '#fff3d6') + p('M20 66L80 16L140 66z', '#e2463f') + c(80, 46, 8, '#8ec5ff') +
    r(69, 86, 22, 38, 4, '#8a5a3c') + c(86, 106, 2, '#ffd23f', NS) + r(42, 76, 20, 18, 3, '#8ec5ff') + r(98, 76, 20, 18, 3, '#8ec5ff') + p('M52 76v18M42 85h20M108 76v18M98 85h20', 'none', ' stroke-width="2"') + c(30, 116, 12, '#4fb36a') + c(132, 118, 10, '#4fb36a'); };
  L.parc = function () { return r(32, 70, 9, 54, 2, '#8a5a3c') + c(36, 50, 28, '#4fb36a') + c(26, 44, 4, '#e8423c', NS) + c(44, 58, 4, '#e8423c', NS) + c(40, 36, 4, '#e8423c', NS) + r(118, 80, 8, 44, 2, '#8a5a3c') + c(122, 62, 22, '#7fcf6a') +
    p('M66 124v-14M104 124v-14M62 110h46M62 98h46M66 110V92M104 110V92', 'none', ' stroke="#c58d55" stroke-width="5"') + c(78, 120, 4, '#ff7fb6') + c(92, 121, 4, '#ffd92e') + c(146, 120, 4, '#8a4fd0') + c(12, 120, 4, '#ff8f1f'); };
  L.ecole = function () { return r(18, 60, 124, 64, 3, '#ffe6a8') + r(58, 32, 44, 92, 3, '#ffd27a') + p('M80 10V-8', 'none') + p('M80-8h16l-5 5 5 5H80z', '#3f9fe0') + p('M52 34L80 10L108 34z', '#d9534a') + c(80, 50, 10, '#fff') + p('M80 50v-6M80 50l4 3', 'none', ' stroke-width="2"') +
    p('M69 124V98a11 11 0 0 1 22 0v26z', '#8a5a3c') + r(26, 72, 22, 18, 3, '#8ec5ff') + r(112, 72, 22, 18, 3, '#8ec5ff') + r(26, 98, 22, 18, 3, '#8ec5ff') + r(112, 98, 22, 18, 3, '#8ec5ff'); };
  L.zoo = function () { return r(120, 6, 11, 50, 4, '#f7cf5a') + e(131, 4, 12, 8, '#f7cf5a') + c(134, 2, 1.6, K, NS) + c(124, 24, 3, '#c98a3a', NS) + c(127, 40, 3, '#c98a3a', NS) + p('M124-3v-7', 'none') + r(20, 52, 24, 72, 3, '#e9c08a') + r(116, 52, 24, 72, 3, '#e9c08a') +
    p('M14 56C28 6 132 6 146 56H126C116 32 44 32 34 56z', '#4fb36a') + '<text x="80" y="38" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="24" fill="#fff" stroke-width="4" paint-order="stroke" letter-spacing="3">ZOO</text>' +
    p('M50 124V76M62 124V70M74 124V66M86 124V66M98 124V70M110 124V76', 'none', ' stroke="#8a5a3c" stroke-width="3.500"'); };
  L.ferme = function () { return r(110, 44, 26, 80, 6, '#cfd3dc') + p('M110 48a13 13 0 0 1 26 0z', '#9aa7b8') + p('M22 124V70L34 46L66 32L98 46L110 70V124z', '#d9534a') + r(50, 84, 32, 40, 2, '#fff3d6') + p('M50 84l32 40M82 84l-32 40', 'none') + r(58, 52, 16, 14, 2, '#fff3d6') +
    c(140, 112, 12, '#f6c85f') + p('M133 106q7 6 0 12M141 104q7 8 0 16', 'none', ' stroke="#c99a2e" stroke-width="2"') + p('M2 124v-16M14 124v-16M-2 112h22', 'none', ' stroke="#c58d55" stroke-width="4"'); };
  function etal(x, y, f) { return '<g transform="translate(' + x + ' ' + y + ')">' + p('M8 40v60M72 40v60', 'none', ' stroke="#8a5a3c" stroke-width="4"') + r(6, 72, 68, 28, 3, '#c58d55') + c(18, 68, 6, '#e8423c') + c(31, 68, 6, '#ff8f1f') + c(44, 68, 6, '#ffd92e') + c(57, 68, 6, '#6cc04a') + c(66, 70, 4, '#8a4fd0') +
    p('M0 42L12 14H68L80 42q-5 8-10 0q-5 8-10 0q-5 8-10 0q-5 8-10 0q-5 8-10 0q-5 8-10 0q-5 8-10 0q-5 8-10 0z', f) + p('M24 14L20 42q5 8 10 0L32 14zM48 14L50 42q5 8 10 0L56 14z', '#fff', ' stroke-width="1.500"') + '</g>'; }
  L.marche = function () { return etal(74, 14, '#3f8fe0') + etal(4, 24, '#e8423c'); };
  L.plage = function () { return p('M72 116L86 40', 'none', ' stroke-width="4"') + p('M34 58C46 22 108 10 132 44C104 36 66 42 34 58z', '#e8423c') + p('M62 34C74 24 98 22 110 34C92 32 76 36 66 46z', '#fff', ' stroke-width="1.500"') + r(104, 96, 34, 24, 2, '#e9c46a') + r(100, 84, 12, 16, 2, '#e9c46a') + r(130, 84, 12, 16, 2, '#e9c46a') +
    p('M106 84V72M136 84V72', 'none', ' stroke-width="2"') + p('M106 72h9l-3 3.500 3 3.500h-9zM136 72h9l-3 3.500 3 3.500h-9z', '#3f8fe0', ' stroke-width="1.500"') + p('M116 120v-9a5 5 0 0 1 10 0v9z', '#8a5a3c') + c(36, 108, 13, '#fff') + p('M36 95a13 13 0 0 1 11 20L36 108zM36 108L25 115a13 13 0 0 1 0-14z', '#ffd92e') + p('M36 108l11 7a13 13 0 0 1-22 0z', '#3f8fe0'); };
  L.fete = function () { return p('M80 20V2', 'none') + p('M80 2h16l-5 5 5 5H80z', '#ffd92e') + r(26, 72, 108, 52, 0, '#fff3d6') + r(40, 72, 14, 52, 0, '#e8423c') + r(106, 72, 14, 52, 0, '#e8423c') + p('M68 124C68 98 76 88 80 86C84 88 92 98 92 124z', '#5a3320') +
    p('M16 76L80 20L144 76z', '#e8423c') + p('M80 20L54 76H68zM80 20L92 76H106z', '#fff', ' stroke-width="1.500"') + p('M150 124V60M10 124V60', 'none') + c(150, 44, 11, '#3f8fe0') + c(141, 58, 9, '#ffd92e') + c(10, 46, 11, '#ff7fb6') + c(20, 60, 9, '#6cc04a'); };
  function lieu(id) { return '<g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">' + L[id]() + '</g>'; }

  var LIEUX = [
    { id: 'maison', nom: 'la maison', sujet: 'la famille', themes: ['famille'], dit: 'Bienvenue à la maison\u00a0! Voici la famille.', ciel: '#bfe6fb', sol: '#a7dc7c' },
    { id: 'parc', nom: 'le parc', sujet: 'les couleurs', themes: ['couleurs'], dit: 'Bienvenue au parc\u00a0! Regarde les ballons de toutes les couleurs.', ciel: '#c9efff', sol: '#8fd46b' },
    { id: 'ecole', nom: 'l’école', sujet: 'les nombres', themes: ['nombres'], dit: 'Bienvenue à l’école\u00a0! Ici, on compte.', ciel: '#ffe9c4', sol: '#f3c98b' },
    { id: 'zoo', nom: 'le zoo', sujet: 'les animaux du zoo', themes: ['zoo'], dit: 'Bienvenue au zoo\u00a0! Voici les animaux.', ciel: '#d6f3d0', sol: '#f0d28a' },
    { id: 'ferme', nom: 'la ferme', sujet: 'les animaux de la ferme', themes: ['ferme'], dit: 'Bienvenue à la ferme\u00a0! Voici les animaux de la ferme.', ciel: '#cfeaff', sol: '#b6dd77' },
    { id: 'marche', nom: 'le marché', sujet: 'les fruits et la nourriture', themes: ['nourriture'], dit: 'Bienvenue au marché\u00a0! Miam, que de bonnes choses.', ciel: '#ffe3d1', sol: '#e9c7a0' },
    { id: 'plage', nom: 'la plage', sujet: 'le corps et la météo', themes: ['corps', 'meteo'], dit: 'Bienvenue à la plage\u00a0! Voici le corps, et le temps qu’il fait.', ciel: '#bfe9ff', sol: '#f6dc9a' },
    { id: 'fete', nom: 'la fête', sujet: 'les vêtements et les salutations', themes: ['vetements', 'salut'], dit: 'Bienvenue à la fête\u00a0! On s’habille et on se dit bonjour.', ciel: '#e6d9ff', sol: '#ffc9de' }
  ];

  window.Anglais = { MOTS: MOTS, THEMES: THEMES, LIEUX: LIEUX, habille: habille, dessin: dessin, kiko: kiko, montgolfiere: montgolfiere, lieu: lieu, encre: K };
})();
