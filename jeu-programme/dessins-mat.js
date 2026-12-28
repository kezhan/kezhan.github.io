/* Les dessins de la petite et de la moyenne section, dans un carré de 100, de la même main que images-fr.js (trait brun de 3, bouts ronds, couleurs franches).
 * Exos.mat.d(nom, x, y, t) pose un dessin dans une scène ; il cherche ici, puis dans images-fr.js (« chat »), puis dans dessins-sci.js (« o:oeuf »). Chaque dessin porte son nom (data-m) : c'est ce que relit le contrôle. */
(function (monde) {
  'use strict';
  var O = monde.Exos, IM = monde.ImagesFr, K = '#4a3526', D = {};
  function p(d, f, plus) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (plus || '') + '/>'; }
  function c(x, y, r, f, plus) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + (f || 'none') + '"' + (plus || '') + '/>'; }
  function e(x, y, a, b, f, plus) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + (f || 'none') + '"' + (plus || '') + '/>'; }
  function r(x, y, l, h, f, rx, plus) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="' + (rx || 0) + '" fill="' + (f || 'none') + '"' + (plus || '') + '/>'; }
  var NU = ' stroke="none"', FIN = ' stroke-width="2"';
  function blanc(d) { return p(d, 'none', ' stroke="#fff" stroke-width="4" opacity=".75"'); }

  /* des mots qui se ressemblent à l'oreille */
  D.nain = function () { return p('M50 4Q32 14 27 38h46Q70 14 50 4z', '#e2543b') + c(50, 45, 19, '#f7cda6') + c(42, 43, 2.6, K, NU) + c(58, 43, 2.600, K, NU) + p('M27 50q23 8 46 0-2 28-23 36-21-8-23-36z', '#fff') + e(50, 51, 6, 4.500, '#f0a58c') + p('M43 60q7 5 14 0') + p('M28 70l-8 14q30 14 60 0l-8-14q-8 14-22 17-14-3-22-17z', '#3fa66a') + p('M33 90h14v7H29zM53 90h14l4 7H53z', '#7a4a2a'); };
  D.carte = function () { return '<g transform="rotate(-8 50 50)">' + r(24, 10, 52, 80, '#fff', 7) + p('M50 68C30 54 32 38 42 38q6 0 8 7 2-7 8-7c10 0 12 16-8 30z', '#e2543b') + p('M36 24c-6-4-5-9-2-9q2 0 2 2 0-2 2-2c3 0 4 5-2 9zM64 84c-6-4-5-9-2-9q2 0 2 2 0-2 2-2c3 0 4 5-2 9z', '#e2543b', NU) + '</g>'; };
  D.tarte = function () { return e(50, 62, 44, 24, '#d9944a') + p('M6 58q-3-7 4-8 1-7 9-6 4-7 12-4 6-6 13-2 6-5 12 0 7-4 13 2 8-3 12 4 8-1 9 6 7 1 4 8', '#efb765') + e(50, 57, 36, 15, '#fff0c9', FIN) + [[30, 56], [45, 51], [60, 51], [72, 57], [38, 64], [54, 64]].map(function (a) { return p('M' + (a[0] - 6) + ' ' + a[1] + 'q0-7 6-6 6-1 6 6-3 6-6 6-3 0-6-6z', '#e8384f', FIN); }).join(''); };
  D.tube = function () { return '<g transform="rotate(24 50 50)">' + r(42, 4, 16, 14, '#e2543b', 3) + p('M36 22q14-8 28 0l8 62H28z', '#a5dcff') + p('M33 46h34l3 22H30z', '#2f8fd0') + p('M43 57h14M50 50v14', 'none', ' stroke="#fff" stroke-width="4"') + r(24, 84, 52, 9, '#fff', 2) + '</g>'; };
  D.fil = function () { return p('M66 34q18 4 12 20t8 22q6 14-6 18', 'none', ' stroke="#e2543b" stroke-width="4"') + r(24, 8, 46, 13, '#e6b06c', 5) + r(30, 21, 34, 54, '#ef6a52') + p('M30 31l34-6M30 41l34-6M30 51l34-6M30 61l34-6M30 71l34-6', 'none', ' stroke-width="2.200"') + r(24, 75, 46, 13, '#e6b06c', 5); };
  D.cil = function () { return p('M6 56Q28 28 50 28t44 28Q72 80 50 80T6 56z', '#fff') + c(50, 55, 19, '#4a9fe0') + c(50, 55, 9, '#33261c', NU) + c(56, 48, 4, '#fff', NU) + p('M12 44L3 33M25 34l-7-14M41 27l-3-15M59 27l3-15M75 34l7-14M88 44l9-11', 'none', ' stroke-width="5"'); };
  D.pot = function () { return p('M20 34h60l-8 56H28z', '#e08a4e') + r(14, 22, 72, 15, '#f0a064', 5) + blanc('M30 46l3 30'); };
  D.baton = function () { return p('M14 82L74 20q8-6 13 0t-1 13L26 93q-8 5-13 0t1-11z', '#b9793f') + p('M58 37L46 20M40 57l19 4') + p('M46 20q-10-8-13 0 3 9 13 0z', '#5fb35a') + p('M34 72l18-18M66 40l8-8', 'none', ' stroke-width="2" opacity=".6"'); };
  D.champ = function () { return r(4, 14, 92, 76, '#bfe6fa', 12) + c(76, 30, 9, '#ffd23f') + p('M4 52q24-14 46-4t46-2v32q0 12-12 12H16Q4 90 4 78z', '#8fcf6a') + p('M20 90Q34 62 44 48M42 90q6-24 8-42M66 90Q60 64 56 47M88 88Q74 60 62 46', 'none', ' stroke="#5a9a3c" stroke-width="5"') + p('M14 66v-9M11 60l3 3 3-3M84 62v-9M81 56l3 3 3-3', 'none', ' stroke="#d99a1c"'); };
  /* des visages : les mots des émotions. i : quel enfant */
  var PEAU = ['#f7cda6', '#a8714a', '#f3c7a0', '#8a5a3a', '#f9dcc0'], CHEVEUX = ['#5a3a22', '#2b2b2b', '#e0a63c', '#33241c', '#b5522b'];
  function tete(i, h, bas) { var b = CHEVEUX[i], coiffe = [p('M14 50Q10 10 50 9t36 41q-6-20-20-24-24 8-38 0-10 8-14 24z', b), p('M14 46q-6-10 2-16-2-12 10-13 4-10 15-7 9-8 18 0 11-3 15 7 12 1 10 13 8 6 2 16-10-18-36-18T14 46z', b), p('M12 78Q4 12 50 9t38 69l-10 2q4-34-8-48-24 4-36-6-14 14-12 54z', b), p('M15 48Q14 14 50 14t35 34q-10-18-35-18T15 48z', b) + c(18, 18, 11, b) + c(82, 18, 11, b), p('M14 48Q12 8 52 9q36 2 34 39Q74 24 50 34 40 22 28 28 18 34 14 48z', b)][i]; return (i === 2 ? coiffe : '') + c(50, 54, 36, PEAU[i]) + (i === 2 ? p('M15 50Q14 10 50 10t35 40Q76 26 58 22 40 40 15 50z', b) : coiffe) + h + bas; }
  function yeux(y) { return c(36, y, 4, '#33261c', NU) + c(64, y, 4, '#33261c', NU); }
  D.content = function (i) { return tete(i, p('M30 52q6-8 12 0M58 52q6-8 12 0', 'none', ' stroke-width="4"'), p('M32 63h36q-2 18-18 18T32 63z', '#fff') + p('M39 76q11-8 22 0-4 5-11 5t-11-5z', '#ef7a74', NU) + c(24, 64, 5, '#f29a8a', NU) + c(76, 64, 5, '#f29a8a', NU)); };
  D.triste = function (i) { return tete(i, p('M27 46l13-6M73 46l-13-6', 'none', ' stroke-width="4"') + yeux(54), p('M37 77q13-12 26 0', 'none', ' stroke-width="4"') + p('M33 61q-7 10 0 13 7-3 0-13z', '#5bb8f0', FIN)); };
  D.colere = function (i) { return tete(i, p('M26 41l16 8M74 41l-16 8', 'none', ' stroke-width="5"') + yeux(56), p('M35 80q2-13 15-13t15 13z', '#fff') + p('M43 69v9M50 67v12M57 69v9', 'none', FIN) + e(23, 66, 6, 5, '#e2543b', NU) + e(77, 66, 6, 5, '#e2543b', NU)); };
  D.peur = function (i) { return tete(i, p('M27 38q6-6 13-2M73 38q-6-6-13-2', 'none', ' stroke-width="3.500"') + c(35, 53, 9, '#fff') + c(65, 53, 9, '#fff') + c(35, 54, 3, '#33261c', NU) + c(65, 54, 3, '#33261c', NU), p('M36 78q4-8 7 0t7 0 7 0 7 0', 'none', ' stroke-width="4"')); };
  /* les contraires */
  D.verreplein = function () { return p('M26 26h48l-7 62H33z', '#ff9a3d', NU) + p('M20 10h60l-10 82H30z', 'rgba(190,228,250,.28)') + p('M24 26q13 6 26 0t26 0') + blanc('M34 38l3 34'); };
  D.verrevide = function () { return p('M20 10h60l-10 82H30z', '#eef8ff') + p('M31 84h38', 'none', FIN) + blanc('M31 22l6 50'); };
  D.boiteouverte = function () { return p('M18 46h64v44H18z', '#e6b06c') + p('M18 46L6 26h36l8 20zM82 46l12-20H58l-8 20z', '#f3cb91') + p('M26 46h48l-6 10H32z', '#8a5a34') + p('M30 74h16', 'none', FIN); };
  D.boitefermee = function () { return p('M18 34h64v56H18z', '#e6b06c') + p('M12 22h76v16H12z', '#f3cb91') + p('M43 22h14v26H43z', '#fff3d6', FIN) + p('M28 76h16', 'none', FIN); };
  D.crayonlong = function () { return p('M4 50l16-9v18z', '#f7dfb8') + p('M20 41h62v18H20z', '#f2a52b') + p('M20 50h62', 'none', FIN) + p('M4 50l6-3.400v6.800z', K) + r(82, 41, 13, 18, '#ef8fb1', 3); };
  D.crayoncourt = function () { return p('M34 50l16-9v18z', '#f7dfb8') + p('M50 41h10v18H50z', '#f2a52b') + p('M34 50l6-3.400v6.800z', K) + r(60, 41, 11, 18, '#ef8fb1', 3); };
  D.lampeallumee = function () { return p('M50 2v8M14 16l7 6M86 16l-7 6M4 48h9M96 48h-9', 'none', ' stroke="#f2a52b" stroke-width="5"') + c(50, 44, 27, '#ffd94d') + r(39, 70, 22, 18, '#aab4c4', 4) + p('M39 79h22M44 90h12') + p('M42 46l5 8 3-9 3 9 5-8', 'none', FIN); };
  D.lampeeteinte = function () { return c(50, 44, 27, '#eef1f5') + r(39, 70, 22, 18, '#aab4c4', 4) + p('M39 79h22M44 90h12') + p('M42 46l5 8 3-9 3 9 5-8', 'none', FIN) + blanc('M33 38q2-9 10-12'); };
  D.jour = function () { return r(3, 10, 94, 80, '#a9def8', 14) + c(68, 36, 15, '#ffd23f') + p('M68 12v5M68 55v5M44 36h5M87 36h5') + p('M3 66q24-14 48-2t46-4v16q0 14-14 14H17Q3 90 3 76z', '#8fcf6a') + p('M14 40q0-8 8-7 4-8 12-2 9 0 7 9z', '#fff'); };
  D.nuit = function () { return r(3, 10, 94, 80, '#34457f', 14) + p('M72 20a17 17 0 1 0 10 28 15 15 0 0 1-10-28z', '#ffe17a') + p('M3 66q24-14 48-2t46-4v16q0 14-14 14H17Q3 90 3 76z', '#3c6b52') + [[20, 26], [38, 38], [26, 50], [46, 20]].map(function (a) { return c(a[0], a[1], 2.600, '#fff', NU); }).join(''); };
  /* des histoires en images */
  D.pommecroquee = function () { return p('M50 27c-12-9-36-5-36 21 0 24 16 44 27 44 4 0 6-2 9-2s5 2 9 2c9 0 19-11 24-26-8 2-13-4-10-10-8-1-10-9-4-14-3-7 4-13 10-11-8-10-20-10-29-4z', '#e8384f') + p('M83 66c-8 2-13-4-10-10-8-1-10-9-4-14-3-7 4-13 10-11', '#fff4d8') + p('M50 27q-1-12 6-19', 'none', ' stroke-width="4"') + p('M56 15q9-12 22-7-6 13-22 7z', '#5fb35a') + blanc('M24 44q2-9 10-11'); };
  D.trognon = function () { return p('M34 22q16 8 32 0-2 12-10 20-4 12 2 24 6 8 6 20-14 8-28 0 0-12 6-20 6-12 2-24-9-8-10-20z', '#fff0c9') + p('M34 22q16-10 32 0-2 6-5 10-11 4-22 0-4-4-5-10zM36 88q0-6 2-10 12 5 24 0 2 4 2 10-14 8-28 0z', '#e8384f') + p('M50 17q0-8 5-12', 'none', ' stroke-width="4"') + e(48, 52, 2.500, 4, K, NU) + e(54, 60, 2.500, 4, K, NU); };
  D.bougielongue = function () { return bougie(28); }; D.bougiemoyenne = function () { return bougie(50); }; D.bougiecourte = function () { return bougie(70); };
  function bougie(y) { return r(38, y, 24, 90 - y, '#fff8ea', 4) + p('M38 ' + (y + 5) + 'q4 12 8 2 3 6 8 0 4 8 8 0', 'none', FIN) + p('M50 ' + y + 'v-5') + p('M50 ' + (y - 26) + 'q12 13 0 21-12-8 0-21z', '#ff9a3d') + e(50, 90, 32, 7, '#7fb7e8'); }
  D.bonhomme = function () { return c(50, 70, 25, '#fff') + c(50, 34, 18, '#fff') + p('M36 18h28M40 18V4h20v14', '#4a5063') + c(43, 31, 2.600, K, NU) + c(57, 31, 2.600, K, NU) + p('M50 35l13 4-13 3z', '#ff9a3d', FIN) + c(50, 62, 2.600, K, NU) + c(50, 73, 2.600, K, NU) + p('M26 62L8 50M74 62l18-12') + p('M36 48q14 8 28 0l-1 7q-13 6-26 0z', '#e2543b'); };
  D.bonhommefond = function () { return p('M20 92q-2-30 22-32-2-18 10-18t11 18q22 4 19 32z', '#fff') + '<g transform="rotate(14 54 40)">' + p('M42 38h24M45 38V26h17v12', '#4a5063') + '</g>' + c(48, 56, 2.600, K, NU) + c(60, 57, 2.600, K, NU) + p('M53 62l12 6-13 1z', '#ff9a3d', FIN) + e(50, 92, 44, 6, '#8fd0f0'); };
  D.flaqueneige = function () { return e(50, 82, 44, 11, '#8fd0f0') + '<g transform="rotate(-10 40 68)">' + p('M24 72h34M29 72V56h23v16', '#4a5063') + '</g>' + p('M62 76l18 4-18 4z', '#ff9a3d', FIN) + c(24, 84, 2.600, K, NU) + p('M66 88q8-3 14 0', 'none', ' stroke="#fff"'); };

  function brut(m, i) {
    var v, s; if (D[m]) return [[0, 0, 100], '<g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round" fill="none">' + D[m](i || 0) + '</g>'];
    if (m.slice(0, 2) === 'o:') { s = O.objet(m.slice(2)); return s ? [[0, 0, 48], s.replace(/^<svg[^>]*>|<\/svg>$/g, '')] : null; }
    if (!IM[m]) return null; v = IM[m][0].split(' ').map(Number); return [[v[0], v[1], v[2]], IM[m][1]];
  }
  function d(m, x, y, t, i) { var b = brut(m, i), k; if (!b) throw new Error('dessin inconnu : ' + m); k = Math.round(t / b[0][2] * 1000) / 1000; return '<g class="o" data-m="' + m + '" transform="translate(' + x + ' ' + y + ') scale(' + k + ')' + (b[0][0] ? ' translate(' + -b[0][0] + ' ' + -b[0][1] + ')' : '') + '">' + b[1] + '</g>'; }
  O.mat = { d: d, D: D, p: p, c: c, e: e, r: r, connu: function (m) { return !!brut(m); } };
})(typeof window === 'undefined' ? global : window);
