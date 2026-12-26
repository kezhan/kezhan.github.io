// Le métro des explorateurs : tous les dessins, en SVG (aucune image à télécharger, aucun emoji).
// D.un(nom, options) rend un dessin dans un carré de 100 ; D.pistache(humeur) la taupe en pied ; D.plan(R, o) un plan de lignes.
(function () {
  'use strict';
  var E = '#3b3350', D = {};
  D.COULEURS = ['#e5484d', '#2f86d6', '#2fa35d', '#f2b300', '#9461d3', '#f2852e'];
  function T(w) { return ' stroke="' + E + '" stroke-width="' + (w || 3) + '" stroke-linejoin="round" stroke-linecap="round"'; }
  function c(x, y, r, f, plus) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (plus === 0 ? '' : T(plus)) + '/>'; }
  function el(x, y, rx, ry, f, plus, rot) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + rx + '" ry="' + ry + '" fill="' + f + '"' + (plus === 0 ? '' : T(plus)) + (rot ? ' transform="rotate(' + rot + ' ' + x + ' ' + y + ')"' : '') + '/>'; }
  function r(x, y, w, h, rx, f, plus) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + (rx || 0) + '" fill="' + f + '"' + (plus === 0 ? '' : T(plus)) + '/>'; }
  function p(d, f, plus) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (plus === 0 ? '' : T(plus)) + '/>'; }
  function l(d, coul, w) { return '<path d="' + d + '" fill="none" stroke="' + (coul || E) + '" stroke-width="' + (w || 3) + '" stroke-linecap="round" stroke-linejoin="round"/>'; }
  function dans(x, y, s, quoi) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')">' + quoi + '</g>'; }
  function yeux(x1, x2, y, k) { return c(x1, y, k || 3.6, E, 0) + c(x2, y, k || 3.6, E, 0) + c(x1 + 1.2, y - 1.3, 1.2, '#fff', 0) + c(x2 + 1.2, y - 1.3, 1.2, '#fff', 0); }
  D.svg = function (dedans, vb, plus) { return '<svg viewBox="' + (vb || '0 0 100 100') + '" aria-hidden="true"' + (plus || '') + '>' + dedans + '</svg>'; };

  /* ───────── Pistache, la taupe conductrice ───────── */
  // la tête, centrée en (50, 50)
  function tetePistache(h) {
    var bouche = h === 'joie' ? p('M41 66 Q50 77 59 66 Z', '#8a2c3c', 2.4) : h === 'oups' ? el(50, 69, 4, 5, '#8a2c3c', 2.4) : l('M43 66 Q50 72 57 66', E, 2.6);
    return c(50, 50, 33, '#8a6a58') +
      el(50, 60, 17, 13, '#f6d5c3', 2.6) +
      el(50, 53, 6.5, 5, '#ee6f8e', 2.4) + bouche +
      c(35, 41, 9.5, '#fffdf6', 2.6) + c(65, 41, 9.5, '#fffdf6', 2.6) + l('M44.5 41 h11', E, 2.6) +
      (h === 'joie' ? l('M30.5 42 q4.5 -5 9 0 M60.5 42 q4.5 -5 9 0', E, 2.8) : h === 'oups' ? c(35, 42, 2.6, E, 0) + c(65, 42, 2.6, E, 0) + l('M27 28 l10 3 M73 28 l-10 3', E, 2.6) : c(36, 42, 3.4, E, 0) + c(64, 42, 3.4, E, 0) + c(37, 40.8, 1.1, '#fff', 0) + c(65, 40.8, 1.1, '#fff', 0)) +
      p('M19 33 Q22 8 50 9 Q78 8 81 33 Q50 22 19 33 Z', '#2f6fb8') + p('M17 34 Q50 20 83 34 Q84 39 79 38 Q50 27 21 38 Q16 39 17 34 Z', '#1d4f8c') + c(50, 18, 5.5, '#ffc93c', 2.2);
  }
  D.tete = function (h) { return tetePistache(h); };
  D.pistache = function (h) {
    var bras = h === 'joie'
      ? el(16, 78, 9, 7, '#f6b9c6', 2.6, -40) + el(84, 78, 9, 7, '#f6b9c6', 2.6, 40) + l('M26 92 L18 82 M74 92 L82 82', '#8a6a58', 9)
      : el(18, 108, 9, 7, '#f6b9c6', 2.6, 20) + el(82, 108, 9, 7, '#f6b9c6', 2.6, -20);
    return el(50, 146, 30, 4, 'rgba(40,40,70,.15)', 0) + el(36, 141, 12, 6, '#f6b9c6', 2.6) + el(64, 141, 12, 6, '#f6b9c6', 2.6) +
      el(50, 108, 31, 35, '#8a6a58') + el(50, 114, 19, 23, '#f6d5c3', 0) + bras +
      p('M28 82 Q50 94 72 82 L70 92 Q50 102 30 92 Z', '#e5484d', 2.6) + p('M60 92 l10 18 l-11 -3 Z', '#e5484d', 2.6) +
      dans(8, 2, 0.84, tetePistache(h));
  };

  /* ───────── les voyageurs et les fruits (les stations en images) ───────── */
  var I = {};
  function tete(f, museau, plus, dessus) { return (plus || '') + c(50, 56, 30, f) + (dessus || '') + yeux(39, 61, 51) + (museau === undefined ? el(50, 63, 4.5, 3.5, E, 0) + l('M43 70 Q50 76 57 70', E, 2.4) : museau); }
  I.renard = function () { return tete('#f28a3c', undefined, p('M22 44 L20 12 L44 30 Z', '#f28a3c') + p('M78 44 L80 12 L56 30 Z', '#f28a3c'), p('M26 66 Q38 58 50 66 Q62 58 74 66 Q66 86 50 86 Q34 86 26 66 Z', '#fff7ea', 0)); };
  I.lapin = function () { return tete('#e9e4ee', undefined, el(36, 20, 9, 22, '#e9e4ee', 3, -8) + el(64, 20, 9, 22, '#e9e4ee', 3, 8) + el(36, 22, 4, 14, '#f7b6c8', 0, -8) + el(64, 22, 4, 14, '#f7b6c8', 0, 8), el(50, 63, 4, 3, '#ee6f8e', 0) + l('M43 70 Q50 76 57 70', E, 2.4) + '<g></g>'); };
  I.ours = function () { return tete('#a8744e', undefined, c(26, 32, 11, '#a8744e') + c(74, 32, 11, '#a8744e') + c(26, 32, 5, '#e6c3a3', 0) + c(74, 32, 5, '#e6c3a3', 0), el(50, 66, 14, 11, '#e6c3a3', 0)); };
  I.souris = function () { return tete('#b9b3c6', undefined, c(24, 34, 15, '#b9b3c6') + c(76, 34, 15, '#b9b3c6') + c(24, 34, 8, '#f7b6c8', 0) + c(76, 34, 8, '#f7b6c8', 0), l('M30 64 h-12 M30 68 l-11 4 M70 64 h12 M70 68 l11 4', E, 1.8)); };
  I.chat = function () { return tete('#f4c15a', undefined, p('M24 42 L22 16 L44 30 Z', '#f4c15a') + p('M76 42 L78 16 L56 30 Z', '#f4c15a'), l('M28 62 h-12 M28 67 l-11 4 M72 62 h12 M72 67 l11 4', E, 1.8) + l('M44 28 v8 M50 27 v9 M56 28 v8', '#d79a2b', 2.6)); };
  I.hibou = function () { return p('M24 34 L18 16 L38 28 Z', '#9a6b47') + p('M76 34 L82 16 L62 28 Z', '#9a6b47') + c(50, 56, 30, '#9a6b47') + c(38, 50, 12, '#fff7ea', 2.6) + c(62, 50, 12, '#fff7ea', 2.6) + c(38, 50, 5, E, 0) + c(62, 50, 5, E, 0) + c(39.5, 48.5, 1.6, '#fff', 0) + c(63.5, 48.5, 1.6, '#fff', 0) + p('M45 61 L55 61 L50 71 Z', '#f2a23a', 2.4); };
  I.grenouille = function () { return c(32, 32, 12, '#6cc56a') + c(68, 32, 12, '#6cc56a') + el(50, 58, 32, 27, '#6cc56a') + c(32, 31, 6.5, '#fff', 2.2) + c(68, 31, 6.5, '#fff', 2.2) + c(33, 32, 3, E, 0) + c(69, 32, 3, E, 0) + l('M34 64 Q50 78 66 64', E, 2.8) + c(28, 62, 4, '#f7a8b8', 0) + c(72, 62, 4, '#f7a8b8', 0); };
  I.pingouin = function () { return c(50, 54, 32, '#39405a') + p('M50 34 Q30 30 28 54 Q30 80 50 80 Q70 80 72 54 Q70 30 50 34 Z', '#fff', 0) + yeux(40, 60, 50) + p('M43 59 L57 59 L50 69 Z', '#f2a23a', 2.4); };
  function feuille(x, y, rot) { return '<g transform="rotate(' + (rot || 0) + ' ' + x + ' ' + y + ')">' + p('M' + x + ' ' + y + ' q14 -14 26 -4 q-12 12 -26 4 Z', '#5fbf62', 2.6) + '</g>'; }
  I.pomme = function () { return l('M50 30 q0 -10 6 -15', '#7a5230', 4) + feuille(53, 24, -10) + p('M50 32 Q30 20 20 42 Q14 66 34 84 Q42 90 50 84 Q58 90 66 84 Q86 66 80 42 Q70 20 50 32 Z', '#e94f4f') + el(34, 48, 5, 9, 'rgba(255,255,255,.5)', 0, 20); };
  I.cerise = function () { return l('M34 62 Q40 30 62 18 M68 60 Q66 36 62 18', '#5a8f3c', 3.5) + feuille(62, 18, 10) + c(33, 70, 17, '#d7263d') + c(69, 68, 17, '#d7263d') + el(27, 64, 3.5, 6, 'rgba(255,255,255,.5)', 0, 30) + el(63, 62, 3.5, 6, 'rgba(255,255,255,.5)', 0, 30); };
  I.citron = function () { return p('M12 52 Q16 44 22 42 Q36 22 58 26 Q78 30 84 46 Q92 50 88 56 Q84 76 60 80 Q36 84 22 64 Q14 62 12 52 Z', '#ffd93b') + el(44, 42, 10, 5, 'rgba(255,255,255,.55)', 0, -20); };
  I.fraise = function () { return p('M50 90 Q16 62 22 38 Q30 24 50 30 Q70 24 78 38 Q84 62 50 90 Z', '#ef4056') + p('M30 32 L42 22 L50 30 L58 22 L70 32 L58 36 L50 44 L42 36 Z', '#5fbf62', 2.6) + l('M38 50 v3 M50 56 v3 M62 50 v3 M44 66 v3 M56 66 v3 M50 76 v2', '#ffe9a8', 3); };
  I.poire = function () { return l('M50 22 q2 -8 8 -12', '#7a5230', 4) + feuille(54, 18, -5) + p('M50 22 Q38 22 38 40 Q22 52 24 70 Q28 90 50 90 Q72 90 76 70 Q78 52 62 40 Q62 22 50 22 Z', '#c5d94a') + el(38, 66, 5, 10, 'rgba(255,255,255,.45)', 0, 15); };
  I.orange = function () { return c(50, 56, 32, '#ff9a2e') + feuille(50, 24, -20) + c(50, 25, 3, '#5a8f3c', 0) + el(36, 44, 6, 9, 'rgba(255,255,255,.45)', 0, 30) + c(60, 66, 1.4, '#e07a12', 0) + c(48, 72, 1.4, '#e07a12', 0) + c(66, 52, 1.4, '#e07a12', 0); };
  I.banane = function () { return p('M18 30 Q22 26 26 30 Q34 62 70 66 Q84 66 88 60 Q90 70 80 78 Q46 92 22 56 Q16 44 18 30 Z', '#ffd93b') + p('M18 30 Q22 26 26 30 L25 36 Q21 37 18 35 Z', '#8a6a3a', 2.4) + l('M28 50 Q46 74 78 72', '#e6b820', 2.6); };
  I.prune = function () { return l('M52 26 q2 -8 8 -12', '#7a5230', 4) + feuille(56, 20, -5) + el(50, 58, 29, 32, '#7c4aa8') + l('M52 28 Q44 56 52 88', '#5d3585', 2.6) + el(36, 48, 5, 9, 'rgba(255,255,255,.4)', 0, 20); };

  /* ───────── les transports ───────── */
  function roue(x, y, k) { return c(x, y, k || 9, '#4a4458') + c(x, y, (k || 9) * 0.4, '#d9d5e3', 0); }
  I.bus = function () { return r(8, 26, 84, 46, 10, '#ff8a3c') + r(8, 56, 84, 16, 6, '#e0621a', 0) + r(8, 26, 84, 46, 10, 'none') + r(16, 33, 14, 16, 3, '#cfeeff', 2.4) + r(34, 33, 14, 16, 3, '#cfeeff', 2.4) + r(52, 33, 14, 16, 3, '#cfeeff', 2.4) + r(71, 33, 14, 30, 3, '#cfeeff', 2.4) + c(14, 62, 3, '#ffe27a', 0) + roue(28, 74) + roue(70, 74); };
  I.metro = function () { return p('M4 92 V46 Q4 10 50 10 Q96 10 96 46 V92 Z', '#4a4458') + p('M14 92 V48 Q14 20 50 20 Q86 20 86 48 V92 Z', '#2b2738', 0) + r(24, 34, 52, 50, 12, '#2f86d6') + r(30, 40, 40, 20, 5, '#cfeeff', 2.4) + r(24, 66, 52, 8, 0, '#ffc93c', 0) + r(24, 34, 52, 50, 12, 'none') + c(34, 76, 3.6, '#fff7c2', 2) + c(66, 76, 3.6, '#fff7c2', 2) + l('M20 92 h60', '#8d879c', 4); };
  I.tram = function () { return l('M4 12 h92', E, 2.6) + l('M40 30 L50 13 L60 30', E, 3) + r(10, 30, 80, 44, 14, '#35b37e') + r(10, 58, 80, 16, 8, '#f5f1e6', 0) + r(10, 30, 80, 44, 14, 'none') + r(18, 37, 16, 16, 3, '#cfeeff', 2.4) + r(42, 37, 16, 30, 3, '#cfeeff', 2.4) + r(66, 37, 16, 16, 3, '#cfeeff', 2.4) + roue(28, 76, 6) + roue(72, 76, 6) + l('M4 84 h92', '#8d879c', 4); };
  I.velo = function () { return c(24, 66, 18, 'none', 4) + c(76, 66, 18, 'none', 4) + l('M24 66 L42 38 L68 38 L76 66 M42 38 L52 66 L24 66 M52 66 L68 38', '#e5484d', 4.5) + l('M38 30 h10 M64 28 l4 10 M60 26 h10', E, 4.5) + c(52, 66, 4, E, 0) + c(24, 66, 3, E, 0) + c(76, 66, 3, E, 0); };
  I.bateau = function () { return r(46, 16, 10, 16, 2, '#e5484d', 2.6) + r(30, 30, 40, 22, 5, '#fffdf6') + c(42, 41, 4.5, '#9ad0f5', 2.4) + c(58, 41, 4.5, '#9ad0f5', 2.4) + p('M8 52 H92 L80 76 H20 Z', '#2f6fb8') + l('M12 60 H88', '#fff', 3) + p('M0 80 q8 -8 16 0 t16 0 t16 0 t16 0 t16 0 t16 0 t16 0 V96 H0 Z', '#7cc4f2', 2.6); };
  // la rame vue de face : sa couleur, et l'image de sa destination si on la donne
  I.rame = function (o) {
    o = o || {}; var coul = o.coul || '#2f86d6';
    return r(16, 14, 68, 70, 16, coul) + r(24, 22, 52, 26, 7, '#cfeeff', 2.6) + (o.icone ? c(50, 38, 22, '#fffdf6', 2.6) + dans(29, 17, 0.42, I[o.icone]()) : l('M32 42 L44 28 M44 42 L56 28', '#fff', 3)) +
      r(16, 58, 68, 8, 0, 'rgba(255,255,255,.55)', 0) + r(16, 14, 68, 70, 16, 'none') + c(30, 72, 4.5, '#fff7c2', 2.2) + c(70, 72, 4.5, '#fff7c2', 2.2) + r(42, 68, 16, 8, 3, 'rgba(0,0,0,.25)', 0) + l('M24 92 h52', '#8d879c', 4) + r(26, 84, 10, 6, 2, '#4a4458', 0) + r(64, 84, 10, 6, 2, '#4a4458', 0);
  };

  /* ───────── les objets, les gestes, les panneaux ───────── */
  I.ticket = function (o) { var f = (o && o.coul) || '#fff3c4'; return '<g transform="rotate(-12 50 50)">' + p('M12 32 H88 V44 A6 6 0 0 0 88 56 V68 H12 V56 A6 6 0 0 0 12 44 Z', f) + l('M30 34 v32', E, 2) + r(38, 42, 30, 5, 2, '#2f86d6', 0) + r(38, 52, 20, 5, 2, '#e5484d', 0) + c(21, 50, 3.4, '#2fa35d', 0) + '</g>'; };
  I.ticketOr = function () { return I.ticket({ coul: '#ffd34d' }) + p('M74 12 l3 7 l7 1 l-5 5 l1 7 l-6 -4 l-6 4 l1 -7 l-5 -5 l7 -1 Z', '#fff7c2', 2); };
  I.ticketArgent = function () { return I.ticket({ coul: '#dfe6ee' }); };
  I.ticketBronze = function () { return I.ticket({ coul: '#e9b58a' }); };
  I.composteur = function () { return r(26, 10, 48, 64, 8, '#ffc93c') + r(34, 18, 32, 14, 3, '#2b2738', 2.4) + c(42, 25, 2.5, '#6cf08a', 0) + r(34, 42, 32, 8, 3, '#4a4458', 0) + p('M38 46 h24 v14 h-24 Z', '#fff3c4', 2.4) + r(44, 74, 12, 18, 0, '#8d879c') + r(30, 88, 40, 6, 3, '#4a4458', 0); };
  I.poubelle = function () { return p('M26 30 H74 L68 90 H32 Z', '#8fa3b8') + r(20, 20, 60, 10, 5, '#6f8499') + r(42, 12, 16, 8, 3, '#6f8499', 2.6) + l('M40 40 l2 40 M50 40 v40 M60 40 l-2 40', E, 2.6); };
  I.boite = function () { return r(22, 14, 56, 60, 8, '#ffd93b') + r(30, 26, 40, 7, 3, '#2b2738', 0) + r(34, 42, 32, 20, 2, '#fffdf6', 2.4) + l('M34 42 l16 12 l16 -12', E, 2.4) + r(44, 74, 12, 18, 0, '#c9a51e'); };
  I.oui = function () { return c(50, 50, 38, '#5fc26b') + l('M32 52 L45 65 L70 36', '#fff', 10); };
  I.non = function () { return c(50, 50, 38, '#ef5350') + l('M36 36 L64 64 M64 36 L36 64', '#fff', 10); };
  function bonhomme(x, y, f) { return c(x, y, 8, f || '#8a6a58', 2.6) + p('M' + (x - 9) + ' ' + (y + 30) + ' Q' + (x - 9) + ' ' + (y + 9) + ' ' + x + ' ' + (y + 9) + ' Q' + (x + 9) + ' ' + (y + 9) + ' ' + (x + 9) + ' ' + (y + 30) + ' Z', f || '#8a6a58', 2.6); }
  function fleche(d, coul) { return l(d, coul, 6); }
  I.gPorte = function () { return r(12, 12, 40, 74, 4, '#9ad0f5') + l('M32 12 v74', E, 2.6) + bonhomme(40, 40, '#f28a3c') + fleche('M52 60 H82 M72 50 L84 60 L72 70', '#2fa35d') + bonhomme(86, 22, '#b9b3c6') ; };
  I.gBarre = function () { return l('M62 8 V92', '#8d879c', 7) + bonhomme(38, 38) + l('M46 52 L60 44', '#8a6a58', 7) + c(62, 43, 6, '#f6b9c6', 2.6); };
  I.gCoeur = function () { return siege(30, 46) + p('M70 30 q-10 -14 -18 -2 q-4 10 18 24 q22 -14 18 -24 q-8 -12 -18 2 Z', '#ef5a7a') ; };
  function siege(x, y) { return r(x - 18, y - 30, 12, 48, 5, '#2f86d6') + r(x - 18, y + 8, 44, 12, 5, '#2f86d6') + l('M' + (x - 10) + ' ' + (y + 20) + ' v18 M' + (x + 18) + ' ' + (y + 20) + ' v18', E, 4); }
  I.icoSiege = function () { return siege(44, 44); };
  I.gChut = function () { return c(50, 46, 32, '#f6d5c3') + yeux(39, 61, 38) + el(50, 58, 5, 4, '#8a2c3c', 2.4) + r(45, 52, 10, 36, 5, '#f6b9c6', 2.6) + l('M47 60 h6', E, 1.6) + l('M12 30 q-5 8 0 16 M88 30 q5 8 0 16', '#2f86d6', 3.5); };
  I.gMain = function () { return bonhomme(34, 26, '#8a6a58') + dans(44, 36, 0.7, bonhomme(20, 20, '#f28a3c')) + l('M42 46 L52 58', '#8a6a58', 6) + p('M70 22 q-6 -8 -11 -1 q-2 6 11 14 q13 -8 11 -14 q-5 -7 -11 1 Z', '#ef5a7a', 2.4); };
  I.gPousse = function () { return bonhomme(30, 34, '#e5484d') + l('M38 48 L56 44', '#e5484d', 7) + '<g transform="rotate(18 72 50)">' + bonhomme(72, 34, '#b9b3c6') + '</g>' + l('M82 14 l6 -6 M88 22 l8 -2 M86 32 l8 4', E, 2.6); };
  I.gCourir = function () { return c(56, 22, 9, '#f28a3c', 2.6) + l('M54 32 L44 56 L58 70 L52 88 M44 56 L28 62 L18 54 M50 40 L66 48 L78 40 M50 40 L34 38', '#f28a3c', 7) + l('M8 30 h14 M4 42 h12 M10 72 h12', E, 2.6); };
  I.gPieds = function () { return siege(58, 44) + p('M14 60 Q30 44 50 48 Q56 52 50 58 L22 68 Q14 68 14 60 Z', '#7a5230') + l('M10 20 l8 6 M22 12 l4 9', E, 2.6); };
  I.gCri = function () { return c(40, 50, 30, '#f6d5c3') + l('M26 36 l10 4 M54 36 l-10 4', E, 2.6) + c(31, 44, 3, E, 0) + c(49, 44, 3, E, 0) + el(40, 62, 8, 10, '#8a2c3c', 2.6) + l('M76 30 l14 -8 M78 50 h16 M76 70 l14 8', '#e5484d', 4.5); };
  function quai(x) { return r(0, 68, 72, 28, 0, '#c9c4d6', 0) + r(50, 68, 12, 9, 0, '#ffc93c', 0) + r(72, 86, 28, 10, 0, '#4a4458', 0) + l('M76 84 h24', '#8d879c', 3) + l('M0 68 h72 v20', E, 3) + dans(x, 16, 1.7, bonhomme(0, 0)); }
  I.quaiBon = function () { return quai(24); };
  I.quaiBord = function () { return quai(60); };
  I.gBord = function () { return quai(60) + l('M88 14 v26 M88 50 v2', '#e5484d', 6); };
  I.gPapier = function () { return bonhomme(34, 22) + p('M60 70 l10 -6 l8 8 l-6 10 l-10 -2 Z', '#fffdf6', 2.6) + l('M48 44 q12 2 14 16', E, 2.4) + l('M6 92 h88', '#8d879c', 4); };
  function panneau(f, dedans) { return r(8, 8, 84, 84, 16, f) + dedans; }
  function blanc(x, y) { return c(x, y, 6.5, '#fff', 0) + p('M' + (x - 8) + ' ' + (y + 32) + ' V' + (y + 14) + ' Q' + (x - 8) + ' ' + (y + 9) + ' ' + x + ' ' + (y + 9) + ' Q' + (x + 8) + ' ' + (y + 9) + ' ' + (x + 8) + ' ' + (y + 14) + ' V' + (y + 32) + ' Z', '#fff', 0); }
  I.pSortie = function () { return panneau('#2fa35d', r(52, 22, 28, 56, 3, 'none', 0) + l('M52 78 V22 H80 V78', '#fff', 5) + c(34, 30, 6.5, '#fff', 0) + l('M34 40 L30 56 L40 64 L38 78 M30 56 L20 70 M33 44 L46 50 M33 44 L22 48', '#fff', 5.5) + l('M58 50 H74 M68 43 L75 50 L68 57', '#fff', 5)); };
  I.pToilettes = function () { return panneau('#2f6fb8', blanc(32, 26) + c(68, 32, 6.5, '#fff', 0) + p('M68 41 L56 68 H62 V76 H74 V68 H80 Z', '#fff', 0) + l('M50 24 V78', '#fff', 3)); };
  I.pAscenseur = function () { return panneau('#2f6fb8', l('M26 26 H74 V78 H26 Z', '#fff', 5) + blanc(50, 38) + p('M34 20 L42 10 L50 20 Z', '#fff', 0) + p('M50 10 L58 20 L66 10 Z', '#fff', 0)); };
  I.pEscalier = function () { return panneau('#2f6fb8', l('M20 76 H36 V62 H50 V48 H64 V34 H80', '#fff', 6) + l('M30 44 L50 24 M38 24 H50 V36', '#fff', 5)); };
  I.pBillets = function () { return panneau('#2f6fb8', '<g transform="rotate(-12 50 50)">' + p('M22 34 H78 V44 A6 6 0 0 0 78 56 V66 H22 V56 A6 6 0 0 0 22 44 Z', '#fff', 0) + l('M36 38 v24', '#2f6fb8', 3) + l('M44 46 h24 M44 55 h16', '#2f6fb8', 4) + '</g>'); };
  I.pInfo = function () { return panneau('#2f6fb8', c(50, 28, 7, '#fff', 0) + l('M42 44 H52 V74 M40 76 H64', '#fff', 8)); };
  I.pPoubelle = function () { return panneau('#2f6fb8', p('M32 40 H68 L64 80 H36 Z', '#fff', 0) + l('M28 32 H72 M44 32 V24 H56 V32', '#fff', 5) + l('M44 46 l1 28 M56 46 l-1 28', '#2f6fb8', 3)); };
  I.son = function () { return p('M18 40 H34 L56 22 V78 L34 60 H18 Z', '#2f6fb8') + l('M66 38 q8 12 0 24 M76 28 q16 22 0 44', '#2f6fb8', 5); };

  /* ───────── les lieux de la ville ───────── */
  I.depot = function () { return p('M10 86 V50 Q10 16 50 16 Q90 16 90 50 V86 Z', '#8d879c') + p('M24 86 V52 Q24 30 50 30 Q76 30 76 52 V86 Z', '#2b2738', 2.6) + l('M40 86 L46 52 M60 86 L54 52', '#8d879c', 3) + dans(30, 34, 0.4, tetePistache('')); };
  I.ecole = function () { return p('M12 46 L50 18 L88 46 Z', '#e5484d') + r(18, 46, 64, 42, 2, '#fff3c4') + r(42, 62, 16, 26, 3, '#8a6a58', 2.6) + r(24, 54, 12, 12, 2, '#9ad0f5', 2.4) + r(64, 54, 12, 12, 2, '#9ad0f5', 2.4) + c(50, 36, 6, '#fff', 2.2) + l('M50 36 v-4 M50 36 h3', E, 1.6); };
  I.parc = function () { return r(45, 56, 10, 30, 2, '#8a6a58') + c(50, 38, 26, '#5fc26b') + c(34, 50, 14, '#5fc26b') + c(66, 50, 14, '#5fc26b') + c(50, 44, 22, '#5fc26b', 0) + l('M10 88 h80', '#3b914b', 5); };
  I.piscine = function () { return r(10, 34, 80, 52, 10, '#7cc4f2') + l('M20 52 q8 -7 15 0 t15 0 t15 0 t15 0 M20 68 q8 -7 15 0 t15 0 t15 0 t15 0', '#fff', 4) + l('M26 40 V16 q0 -6 6 -6 M42 40 V16 q0 -6 6 -6 M26 22 h16 M26 31 h16', '#8d879c', 4); };
  I.marche = function () { return p('M10 40 L18 18 H82 L90 40 Z', '#fff') + p('M18 18 H34 L30 40 H10 Z', '#e5484d', 0) + p('M50 18 H66 L70 40 H50 Z', '#e5484d', 0) + p('M10 40 L18 18 H82 L90 40 Z', 'none') + l('M18 40 V88 M82 40 V88', E, 4) + r(18, 62, 64, 20, 3, '#c9a06a') + c(34, 58, 7, '#ff9a2e', 2.2) + c(50, 58, 7, '#e94f4f', 2.2) + c(66, 58, 7, '#c5d94a', 2.2); };
  I.zoo = function () { return r(10, 18, 80, 70, 8, '#ffe9a8') + dans(22, 28, 0.56, I.ours()) + l('M26 18 V88 M42 18 V88 M58 18 V88 M74 18 V88', E, 3.5) + r(10, 18, 80, 70, 8, 'none'); };

  /* ───────── les images des voyages ───────── */
  I.icoLigne = function () { return l('M10 72 Q30 72 40 50 T70 28 H90', '#e5484d', 8) + l('M10 30 Q32 30 44 52 T90 74', '#2f86d6', 8) + c(10, 72, 7, '#fff') + c(90, 28, 7, '#fff') + c(10, 30, 7, '#fff') + c(90, 74, 7, '#fff'); };
  I.icoArrets = function () { return l('M10 62 H90', '#2fa35d', 8) + [18, 50, 82].map(function (x, i) { return c(x, 62, 9, '#fff') + '<text x="' + x + '" y="40" text-anchor="middle" font-size="24" font-weight="800" fill="' + E + '">' + (i + 1) + '</text>'; }).join(''); };
  I.icoPlan = function () { return r(10, 14, 80, 72, 8, '#fffdf6') + l('M20 34 H80', '#e5484d', 6) + l('M20 66 H80', '#2f86d6', 6) + l('M36 22 V78', '#2fa35d', 6) + l('M64 22 V78', '#f2b300', 6) + c(36, 34, 5, '#fff', 2.4) + c(64, 34, 5, '#fff', 2.4) + c(36, 66, 5, '#fff', 2.4) + c(64, 66, 5, '#fff', 2.4); };
  I.icoCorr = function () { return l('M10 50 H90', '#e5484d', 9) + l('M50 10 V90', '#2f86d6', 9) + c(50, 50, 12, '#fff', 4); };
  I.icoCorr2 = function () { return l('M8 30 H92', '#e5484d', 8) + l('M30 30 V70', '#2f86d6', 8) + l('M8 70 H92', '#2fa35d', 8) + l('M30 30 V70', '#2f86d6', 8) + c(30, 30, 10, '#fff', 4) + c(30, 70, 10, '#fff', 4); };
  I.icoCourt = function () { return l('M16 70 Q16 16 50 16 Q84 16 84 70', '#b3adc2', 7) + l('M16 70 H84', '#2fa35d', 9) + c(16, 70, 10, '#fff', 4) + c(84, 70, 10, '#fff', 4); };
  I.icoChrono = function () { return r(44, 8, 12, 10, 3, '#8d879c', 2.6) + c(50, 56, 34, '#fffdf6', 4) + l('M50 56 V34 M50 56 L66 64', E, 5) + c(50, 56, 4, '#e5484d', 0); };
  I.icoHorloge = function () { return c(50, 50, 38, '#fffdf6', 4) + l('M50 50 V26 M50 50 H68', E, 5) + l('M50 16 v5 M50 79 v5 M16 50 h5 M79 50 h5', E, 3) + c(50, 50, 4, '#e5484d', 0); };
  I.icoFiche = function () { return r(18, 8, 64, 84, 8, '#fffdf6') + r(18, 8, 64, 20, 8, '#2f86d6') + l('M30 42 h14 M56 42 h14 M30 56 h14 M56 56 h14 M30 70 h14 M56 70 h14', E, 5); };
  I.icoBillets = function () { return dans(0, -6, 0.86, I.ticket()) + c(72, 70, 20, '#ffd34d') + '<text x="72" y="79" text-anchor="middle" font-size="26" font-weight="800" fill="' + E + '">€</text>'; };
  I.travaux = function () { return l('M20 40 V90 M80 40 V90', E, 6) + r(10, 30, 80, 26, 4, '#fff') + p('M22 30 L36 30 L24 56 L10 56 Z M50 30 L64 30 L52 56 L38 56 Z M78 30 L90 30 L90 34 L80 56 L66 56 Z', '#e5484d', 0) + r(10, 30, 80, 26, 4, 'none') + c(20, 22, 6, '#ffc93c', 2.4) + c(80, 22, 6, '#ffc93c', 2.4); };
  I.icoRails = function () { return l('M22 92 L38 8 M78 92 L62 8', '#8d879c', 6) + l('M22 80 H78 M25 62 H75 M28 44 H72 M32 26 H68', '#8a6a58', 7); };
  I.icoRegul = function () { return c(50, 50, 34, 'none', 0) + '<circle cx="50" cy="50" r="34" fill="none" stroke="#b3adc2" stroke-width="8"/>' + c(50, 16, 10, '#e5484d') + c(21, 67, 10, '#2f86d6') + c(79, 67, 10, '#2fa35d'); };
  // l'enseigne de la ville (imaginaire) : une bouche de tunnel et une étoile
  I.logo = function () { return c(50, 50, 44, '#2f6fb8', 4) + p('M24 74 V50 Q24 26 50 26 Q76 26 76 50 V74 Z', '#fffdf6', 3) + p('M36 74 V52 Q36 38 50 38 Q64 38 64 52 V74 Z', '#2b2738', 0) + p('M50 6 l3 6 l7 1 l-5 5 l1 7 l-6 -3 l-6 3 l1 -7 l-5 -5 l7 -1 Z', '#ffc93c', 2.2); };
  I.euro = function (o) { return c(50, 50, 40, o && o.coul || '#ffd34d', 4) + '<text x="50" y="66" text-anchor="middle" font-size="46" font-weight="800" fill="' + E + '">' + ((o && o.mot) || '€') + '</text>'; };
  I.billet = function (o) { return r(6, 26, 88, 48, 6, o && o.coul || '#bfe3b4') + c(50, 50, 15, 'rgba(255,255,255,.6)', 0) + '<text x="50" y="60" text-anchor="middle" font-size="28" font-weight="800" fill="' + E + '">' + ((o && o.mot) || '') + '</text>'; };

  D.I = I;
  D.a = function (nom) { return !!I[nom]; };
  D.dedans = function (nom, o) { return I[nom] ? I[nom](o) : ''; };
  D.un = function (nom, o) { return D.svg(D.dedans(nom, o)); };
  D.place = dans;

  /* ───────── le plan des lignes ───────── */
  // o : { haut (écran en hauteur : le plan est couché), min (afficher les minutes), chemin (stations déjà choisies), coupe (tronçon fermé),
  //       de, vers (départ et arrivée), marque (stations entourées), boutons (les stations se touchent) }
  D.plan = function (R, o) {
    o = o || {};
    var H = !!o.haut, W = H ? 484 : 730, HT = H ? 652 : 460, s = '', i;
    function X(st) { return H ? 52 + st.y * 95 : 60 + st.x * 122; }
    function Y(st) { return H ? 44 + st.x * 112 : 44 + st.y * 92; }
    var surChemin = {}, ch = o.chemin || [];
    for (i = 1; i < ch.length; i++) { var e = R.cle[Math.min(ch[i - 1], ch[i]) + '-' + Math.max(ch[i - 1], ch[i])]; if (e !== undefined) surChemin[e] = 1; }
    // les tronçons : d'abord le surlignage du chemin, puis les lignes
    R.ar.forEach(function (a, k) { if (surChemin[k]) { var A = R.st[a.a], B = R.st[a.b]; s += '<path class="trace" d="M' + X(A) + ' ' + Y(A) + ' L' + X(B) + ' ' + Y(B) + '"/>'; } });
    R.ar.forEach(function (a, k) {
      var A = R.st[a.a], B = R.st[a.b], coupe = o.coupe === k;
      s += '<path class="voie' + (coupe ? ' coupee' : '') + '" d="M' + X(A) + ' ' + Y(A) + ' L' + X(B) + ' ' + Y(B) + '" stroke="' + R.li[a.l].c + '"/>';
    });
    R.ar.forEach(function (a, k) {
      var A = R.st[a.a], B = R.st[a.b], mx = (X(A) + X(B)) / 2, my = (Y(A) + Y(B)) / 2;
      if (o.coupe === k) s += '<g class="barre" transform="translate(' + mx + ' ' + my + ')"><circle r="17" fill="#fff" stroke="#e5484d" stroke-width="5"/><path d="M-9 -9 L9 9 M9 -9 L-9 9" stroke="#e5484d" stroke-width="5" stroke-linecap="round"/></g>';
      else if (o.min) s += '<g class="minute" transform="translate(' + mx + ' ' + my + ')"><circle r="13"/><text y="6" text-anchor="middle">' + a.min + '</text></g>';
    });
    // les stations : le rond, puis le nom, placé là où il ne gêne ni une ligne, ni un rond, ni un autre nom
    function estGros(st) { return o.de === st.id || o.vers === st.id || o.but === st.id || (o.via || []).indexOf(st.id) >= 0 || (o.marque || []).indexOf(st.id) >= 0; }
    function coupeBoite(x1, y1, x2, y2, b) {        // le segment touche-t-il la boîte [gauche, haut, droite, bas] ?
      var t0 = 0, t1 = 1, dx = x2 - x1, dy = y2 - y1, pq = [[-dx, x1 - b[0]], [dx, b[2] - x1], [-dy, y1 - b[1]], [dy, b[3] - y1]], k, r;
      for (k = 0; k < 4; k++) { if (pq[k][0] === 0) { if (pq[k][1] < 0) return false; } else { r = pq[k][1] / pq[k][0]; if (pq[k][0] < 0) { if (r > t1) return false; if (r > t0) t0 = r; } else { if (r < t0) return false; if (r < t1) t1 = r; } } }
      return true;
    }
    function seTouchent(a, b) { return a[0] < b[2] && b[0] < a[2] && a[1] < b[3] && b[1] < a[3]; }
    var prises = [], noms = {};
    R.ar.forEach(function (a, k) { if (o.min || o.coupe === k) { var A = R.st[a.a], B = R.st[a.b], mx = (X(A) + X(B)) / 2, my = (Y(A) + Y(B)) / 2; prises.push([mx - 15, my - 15, mx + 15, my + 15]); } });
    R.st.slice().sort(function (a, b) { return R.adj[b.id].length - R.adj[a.id].length || a.id - b.id; }).forEach(function (st) {
      var x = X(st), y = Y(st), gros = estGros(st), large = st.nom.length * (gros ? 10.2 : 9.4) + 4, g = gros ? 7 : 0, haut = gros ? 19 : 17;
      var places = [[x, y + 31 + g, 'middle'], [x, y - 17 - g, 'middle'], [x + 17 + g, y + 6, 'start'], [x - 17 - g, y + 6, 'end'], [x + 13 + g, y + 28 + g / 2, 'start'], [x - 13 - g, y - 15 - g / 2, 'end'], [x + 13 + g, y - 15 - g / 2, 'start'], [x - 13 - g, y + 28 + g / 2, 'end'],
        [x, y + 44 + g, 'middle'], [x, y - 30 - g, 'middle']];
      var best = null, bestC = Infinity;
      places.forEach(function (p, rang) {
        var gauche = p[2] === 'middle' ? p[0] - large / 2 : p[2] === 'start' ? p[0] : p[0] - large, b = [gauche, p[1] - haut + 3, gauche + large, p[1] + 4], c = rang * (rang > 7 ? 6 : 1);
        if (b[0] < 3 || b[2] > W - 3 || b[1] < 2 || b[3] > HT - 2) c += 1000;
        prises.forEach(function (q) { if (seTouchent(b, q)) c += 120; });
        R.st.forEach(function (t) { if (t.id !== st.id) { var r = estGros(t) ? 21 : 12; if (seTouchent(b, [X(t) - r, Y(t) - r, X(t) + r, Y(t) + r])) c += 80; } });
        R.ar.forEach(function (a) { var A = R.st[a.a], B = R.st[a.b]; if (coupeBoite(X(A), Y(A), X(B), Y(B), [b[0] + 2, b[1] + 3, b[2] - 2, b[3] - 3])) c += 40; });
        if (c < bestC) { bestC = c; best = { p: p, b: b }; }
      });
      prises.push(best.b); noms[st.id] = best.p;
    });
    R.st.forEach(function (st) {
      var x = X(st), y = Y(st), tx = noms[st.id][0], ty = noms[st.id][1], anc = noms[st.id][2];
      var k = ch.indexOf(st.id), cls = 'st' + (st.l.length > 1 ? ' corr' : '') + (k >= 0 ? ' pris' : '') + (k >= 0 && k === ch.length - 1 ? ' bout' : '') + (o.de === st.id ? ' de' : '') + (o.vers === st.id ? ' vers' : '') + ((o.marque || []).indexOf(st.id) >= 0 ? ' marque' : '') + (o.but === st.id ? ' vers' : '');
      if ((o.via || []).indexOf(st.id) >= 0) cls += ' via';
      var lettre = o.de === st.id ? 'D' : (o.vers === st.id || o.but === st.id) ? 'A' : (o.marque || []).indexOf(st.id) >= 0 ? 'D' : (o.via || []).indexOf(st.id) >= 0 ? 'V' : '';
      s += '<g class="' + cls + '" data-s="' + st.id + '"' + (o.boutons ? ' role="button" tabindex="0" aria-label="Station ' + st.nom + (o.de === st.id ? ' (départ)' : o.vers === st.id ? ' (arrivée)' : '') + '"' : '') + '>' +
        (o.boutons ? '<circle class="zone" cx="' + x + '" cy="' + y + '" r="' + (H ? 46 : 44) + '"/>' : '') +
        '<circle class="halo" cx="' + x + '" cy="' + y + '" r="21"/><circle class="rond" cx="' + x + '" cy="' + y + '" r="' + (lettre ? 14 : st.l.length > 1 ? 11 : 8.5) + '"/>' +
        (lettre ? '<text class="lettre" x="' + x + '" y="' + (y + 6) + '" text-anchor="middle">' + lettre + '</text>' : '') +
        '<text x="' + tx + '" y="' + ty + '" text-anchor="' + anc + '">' + st.nom + '</text></g>';
    });
    return { vb: '0 0 ' + W + ' ' + HT, html: s, w: W, h: HT };
  };

  /* ───────── les études de la série difficile : un petit dessin de 480 sur 200, les nombres sont sur les cartes à côté ───────── */
  function mot(x, y, t, k, coul, a) { return '<text class="mote" x="' + x + '" y="' + y + '" text-anchor="' + (a || 'middle') + '" font-size="' + (k || 22) + '" font-weight="800" fill="' + (coul || E) + '">' + t + '</text>'; }
  function virgule(x) { return String(x).replace('.', ','); }
  function rame(x, y, s, coul) { return dans(x - 50 * s, y - 50 * s, s, I.rame({ coul: coul || '#e5484d' })); }
  var ET = {};
  ET.horloge = function (o) {
    var h = o.t / 60 % 12, m = o.t % 60, s = c(240, 100, 86, '#fffdf6', 6), i, a;
    function bout(t, r) { a = t * Math.PI * 2; return (240 + r * Math.sin(a)).toFixed(1) + ' ' + (100 - r * Math.cos(a)).toFixed(1); }
    for (i = 0; i < 60; i++) s += l('M' + bout(i / 60, i % 5 ? 77 : 70) + ' L' + bout(i / 60, 80), E, i % 5 ? 1.5 : 4);
    for (i = 3; i <= 12; i += 3) { var q = bout(i / 12, 54).split(' '); s += mot(q[0], +q[1] + 7, i, 20); }
    return s + l('M240 100 L' + bout(h / 12, 40), E, 8) + l('M240 100 L' + bout(m / 60, 64), '#e5484d', 5) + c(240, 100, 6, E, 0) + rame(76, 128, 0.9, '#2f86d6') + dans(352, 78, 0.9, I.quaiBon());
  };
  ET.route = function (o) {
    var s = r(0, 140, 480, 60, 0, '#c9c4d6', 0) + l('M20 132 H460', '#8d879c', 6), i, x;
    for (i = 0; i < o.n; i++) { x = 40 + i * 400 / (o.n - 1); s += c(x, 132, 10, '#fffdf6', 4); }
    return s + rame(240, 78, 1.1) + (o.n > 5 ? rame(84, 88, 0.7, '#2f86d6') + rame(396, 88, 0.7, '#2fa35d') : l('M96 66 H164 M112 84 H164 M96 102 H164', '#b3adc2', 6)) + mot(240, 180, 'Bellefeuille', 20, '#27477f');
  };
  ET.boucle = function (o) {
    var s = '<ellipse cx="240" cy="100" rx="186" ry="66" fill="none" stroke="#fffdf6" stroke-width="22"/><ellipse cx="240" cy="100" rx="186" ry="66" fill="none" stroke="#2fa35d" stroke-width="10"/>', i, a, k = o.k || 1, L = [];
    for (i = 0; i < k; i++) { a = (i + 0.5) / k * Math.PI * 2; L.push([240 + 186 * Math.sin(a), 100 - 66 * Math.cos(a)]); }
    L.sort(function (u, v) { return u[1] - v[1]; }).forEach(function (q) { s += rame(q[0], q[1], k > 6 ? 0.5 : 0.62, '#e5484d'); });
    return s + (o.k ? dans(205, 65, 0.7, tetePistache('')) : mot(240, 118, '?', 54, '#c23a3a'));
  };
  ET.echelle = function (o) {
    var tot = o.l.reduce(function (a, b) { return a + b; }, 0), u = Math.min(46, 420 / tot), x = 240 - tot * u / 2, s = r(6, 6, 468, 188, 14, '#eef3fb', 3), i;
    for (i = 1; i < 12; i++) s += l('M' + i * 40 + ' 10 V190', '#d5dcec', 1.5); for (i = 1; i < 5; i++) s += l('M10 ' + i * 40 + ' H470', '#d5dcec', 1.5);
    var pts = [x]; o.l.forEach(function (v) { pts.push(pts[pts.length - 1] + v * u); });
    s += l('M' + pts[0] + ' 84 H' + pts[pts.length - 1], '#e5484d', 10);
    o.l.forEach(function (v, k) { s += mot((pts[k] + pts[k + 1]) / 2, 64, virgule(v) + ' cm', o.l.length > 1 ? 19 : 26); });
    pts.forEach(function (q) { s += c(q, 84, 11, '#fffdf6', 4); });
    return s + l('M' + (240 - u / 2) + ' 150 h' + u + ' m0 -9 v18 M' + (240 - u / 2) + ' 141 v18', '#2a66a5', 5) + mot(240, 132, '1 cm', 19, '#2a66a5');
  };
  ET.triangle = function (o) {
    var a = o.c[0], b = o.c[1], u = Math.min(130 / a, 330 / b), x = 240 - b * u / 2, y = 26, w = b * u, h = a * u, s = r(6, 2, 468, 196, 14, '#eef3fb', 3);
    y = 100 - h / 2 - 8;
    s += '<path d="M' + x + ' ' + y + ' L' + (x + w) + ' ' + (y + h) + '" fill="none" stroke="#2a66a5" stroke-width="5" stroke-dasharray="4 12" stroke-linecap="round"/>' + l('M' + x + ' ' + y + ' V' + (y + h) + ' H' + (x + w), '#e5484d', 9);
    [[x, y], [x, y + h], [x + w, y + h]].forEach(function (q) { s += c(q[0], q[1], 10, '#fffdf6', 4); });
    return s + mot(x - 18, y + h / 2 + 7, a + ' cm', 21, '#c23a3a', 'end') + mot(x + w / 2, y + h + 30, b + ' cm', 21, '#c23a3a') + mot(x + w / 2 + 22, y + h / 2 - 12, o.c[2] + ' cm', 21, '#2a66a5', 'start');
  };
  ET.tunnel = function (o) {
    var s = r(6, 6, 468, 188, 14, '#b98d62', 3) + r(8, 8, 464, 34, 12, '#a7d98a', 0) + r(8, 74, 344, 76, 0, '#4a4458', 0) + l('M20 140 H330', '#b3adc2', 5), i;
    for (i = 0; i < 9; i++) s += c(40 + i * 53, i % 2 ? 60 : 172, 5 + i % 3 * 2, '#96704b', 0);
    s += rame(80, 112, 0.62) + r(236, 80, 100, 64, 10, '#ffc93c') + r(336, 70, 26, 84, 10, '#8d879c') + l('M349 78 v68 M340 94 h18 M340 112 h18 M340 130 h18', E, 4) + c(264, 104, 13, '#cfeeff');
    return s + l('M30 30 H450 M40 22 L30 30 L40 38 M440 22 L450 30 L440 38', E, 4) + r(170, 12, 140, 36, 18, '#fffdf6') + mot(240, 38, String(o.txt).replace(/ /g, '\u00a0'), 23);
  };
  ET.course = function () { return r(0, 60, 480, 12, 0, '#c9c4d6', 0) + r(0, 164, 480, 12, 0, '#a7d98a', 0) + rame(300, 34, 0.68) + l('M170 24 H240 M190 42 H240', '#b3adc2', 6) + dans(80, 84, 0.84, I.velo()) + l('M34 116 H70 M20 136 H70', '#b3adc2', 6) + l('M440 10 V190', E, 5) + p('M440 12 h34 l-10 13 l10 13 h-34 Z', '#e5484d'); };
  ET.billets = function (o) { var s = '', i; for (i = 0; i < o.n; i++) s += '<g transform="rotate(' + (i - (o.n - 1) / 2) * 13 + ' 240 440)">' + dans(170, 24, 1.4, I.ticket({ coul: ['#fff3c4', '#cfeeff', '#ffd0b0', '#dff6da'][i % 4] })) + '</g>'; return s; };
  D.etude = function (nom, o) { return D.svg(ET[nom](o), '0 0 480 200', ' class="etudesvg"'); };
  D.ET = ET;

  window.Dessins = D;
})();
