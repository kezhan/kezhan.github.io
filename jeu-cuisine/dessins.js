// Les petits chefs du monde : toutes les illustrations, dessinées en SVG (aucune image extérieure).
// Chaque dessin tient dans un carré de 100 ; la mappemonde est calculée à partir de côtes simplifiées (longitude, latitude).
(function (racine) {
  'use strict';
  var K = '#3b2a20';                       // l'encre des contours
  var N = ' stroke="none"';
  function P(d, f, x) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (x || '') + '/>'; }
  function L(d, c, w) { return '<path d="' + d + '" fill="none"' + (c ? ' stroke="' + c + '"' : '') + (w ? ' stroke-width="' + w + '"' : '') + '/>'; }
  function C(x, y, r, f, e) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + (f || 'none') + '"' + (e || '') + '/>'; }
  function E(x, y, rx, ry, f, e) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + rx + '" ry="' + ry + '" fill="' + (f || 'none') + '"' + (e || '') + '/>'; }
  function HL(d) { return '<path d="' + d + '" fill="none" stroke="#fff" stroke-width="4" opacity=".65"/>'; }
  function T(t, s) { return '<g transform="' + t + '">' + s + '</g>'; }
  var VERT = '#59b44a', FONCE = '#3fa35b';
  var feuille = function (x, y, a, c) { return T('translate(' + x + ' ' + y + ') rotate(' + (a || 0) + ')', P('M0 0C6-10 20-10 26-4C20 6 8 8 0 0Z', c || VERT)); };
  var assiette = C(50, 54, 43, '#fffdf7') + C(50, 54, 33, 'none', ' stroke="#e3d6bd" stroke-width="2"');
  var vapeur = L('M38 20c-5-5 5-8 0-14M50 22c-5-6 5-9 0-16M62 20c-5-5 5-8 0-14', '#b9a48c', 2.5);

  var D = {};
  /* ───── fruits ───── */
  D.pomme = P('M50 30C38 20 16 26 16 52C16 76 34 90 50 84C66 90 84 76 84 52C84 26 62 20 50 30Z', '#e8413a') + L('M50 30C50 22 53 15 58 11') + feuille(56, 19, -25) + HL('M27 50C28 41 33 36 40 34');
  D.banane = P('M15 30C13 60 44 90 84 77C91 75 91 66 84 66C58 68 38 52 28 27C26 21 15 22 15 30Z', '#ffd23f') + L('M22 36C30 58 52 76 80 72', '#d9a400', 2) + P('M84 66C91 66 91 75 84 77C81 74 81 69 84 66Z', '#7a5a2a') + P('M15 30C15 24 20 20 24 22L28 27C24 25 18 26 15 30Z', '#7a5a2a');
  D.fraise = P('M50 92C28 78 14 58 18 42C22 28 38 26 50 32C62 26 78 28 82 42C86 58 72 78 50 92Z', '#e8413a') +
    [[34, 48], [50, 46], [66, 48], [40, 62], [58, 62], [50, 76], [28, 58], [72, 58]].map(function (p) { return E(p[0], p[1], 1.8, 2.8, '#ffe08a', N); }).join('') +
    P('M50 32C42 34 34 30 26 24C34 20 42 22 50 30C58 22 66 20 74 24C66 30 58 34 50 32Z', VERT) + L('M50 30V16');
  D.orange = C(50, 54, 34, '#ff9f1c') + [[38, 44], [60, 40], [66, 60], [44, 68], [54, 54], [32, 60]].map(function (p) { return C(p[0], p[1], 1.5, '#d97a00', N); }).join('') + feuille(50, 21, -20) + L('M50 21V15') + HL('M27 52C28 42 34 34 42 31');
  D.clementine = C(50, 56, 31, '#ff8a1c') + [[38, 48], [60, 46], [64, 64], [44, 70], [52, 58]].map(function (p) { return C(p[0], p[1], 1.5, '#d96a00', N); }).join('') + feuille(50, 26, -30) + feuille(50, 26, -150, FONCE) + L('M50 26V19') + HL('M29 54C30 45 35 39 42 36');
  D.citron = P('M10 54C16 32 38 22 60 26C72 28 80 34 90 36C93 44 88 50 86 56C80 74 58 84 38 78C26 76 18 68 10 64C7 60 8 57 10 54Z', '#ffe14d') + HL('M26 50C30 40 40 34 50 33');
  D.poire = P('M50 18C42 18 40 28 38 38C36 48 22 54 22 70C22 84 36 92 50 92C64 92 78 84 78 70C78 54 64 48 62 38C60 28 58 18 50 18Z', '#c5d943') + L('M50 18C50 12 52 8 56 6') + feuille(54, 12, -15) + HL('M31 68C31 60 36 55 41 52');
  D.cerise = L('M34 60C36 40 46 22 62 12M68 64C69 44 66 26 62 12', '#6b8e23', 3.5) + feuille(62, 12, 5) + C(32, 72, 17, '#d81e3a') + C(68, 76, 17, '#d81e3a') + HL('M22 70C23 64 27 61 31 60') + HL('M58 74C59 68 63 65 67 64');
  D.raisin = L('M50 26V10') + feuille(50, 16, -10) + [[30, 38], [50, 36], [70, 38], [40, 54], [60, 54], [50, 70], [50, 86]].map(function (p, i) { return C(p[0], p[1], i === 6 ? 9 : 12, '#7b4bb0') + C(p[0] - 4, p[1] - 4, 2.5, '#c9a6ec', N); }).join('');
  D.ananas = P('M46 38C34 36 26 28 22 20C32 20 40 26 46 34Z', FONCE) + P('M54 38C66 36 74 28 78 20C68 20 60 26 54 34Z', FONCE) + P('M50 36C40 28 36 16 38 6C46 12 50 22 50 36Z', VERT) + P('M50 36C60 28 64 16 62 6C54 12 50 22 50 36Z', VERT) +
    P('M50 36C44 24 46 10 50 2C54 10 56 24 50 36Z', '#7fca4d') + E(50, 64, 25, 30, '#f2b134') + L('M34 46L60 90M28 60L46 92M46 36L72 74M66 46L40 90M72 60L54 92M54 36L28 74', '#b8791a', 2);
  D.mangue = P('M22 60C18 40 34 20 56 20C74 20 86 34 82 54C78 76 58 88 40 84C30 82 24 72 22 60Z', '#ffb52e') + P('M58 21C74 22 86 35 82 54C80 63 76 69 71 74C76 54 71 34 58 21Z', '#f0573a', N) +
    P('M22 60C18 40 34 20 56 20C74 20 86 34 82 54C78 76 58 88 40 84C30 82 24 72 22 60Z') + L('M56 20C56 14 60 10 64 9') + feuille(62, 10, -10) + HL('M31 58C31 47 37 38 45 34');
  D.coco = C(50, 54, 37, '#8a5a33') + L('M22 40C20 46 19 52 20 58M82 44C84 52 84 58 82 64M36 86C42 89 50 90 56 89', '#5e3b1e', 2) + C(50, 54, 28, '#fffdf5') + C(50, 54, 17, '#efe4cc', ' stroke-width="2"') + HL('M30 46C33 38 39 33 46 31');
  D.pasteque = P('M10 40C10 70 28 88 50 88C72 88 90 70 90 40Z', '#3fa35b') + P('M18 41C18 66 32 80 50 80C68 80 82 66 82 41Z', '#f4f3d0', N) + P('M23 41C23 62 35 75 50 75C65 75 77 62 77 41Z', '#ef4b5a', N) + L('M10 40H90') +
    [[36, 52], [50, 48], [64, 52], [43, 63], [57, 63]].map(function (p) { return E(p[0], p[1], 2, 3.2, K, N); }).join('');
  /* ───── légumes ───── */
  D.carotte = P('M62 32C60 20 64 10 72 8C74 16 70 26 62 32Z', VERT) + P('M62 32C70 22 82 18 90 22C86 30 74 34 62 32Z', FONCE) + P('M62 32C74 34 84 42 86 50C76 50 66 42 62 32Z', VERT) +
    P('M58 30C68 34 72 44 68 52L30 90C26 93 20 88 22 84L46 34C48 30 54 28 58 30Z', '#ff8c2b') + L('M48 44l8 5M42 58l7 4M34 72l6 3', '#c65f10', 2);
  D.patate = P('M18 56C14 38 30 26 50 28C70 26 88 38 84 58C82 76 64 84 46 82C30 82 20 72 18 56Z', '#d9a760') + L('M36 46q3 3 6 0M60 42q3 3 6 0M54 62q3 3 6 0M32 64q2 2 5 0M68 60q2 2 5 0', '#9a6b30', 2.2) + HL('M27 52C28 44 34 38 42 36');
  D.salade = P('M50 16C60 10 72 16 74 26C86 28 92 40 86 50C94 60 88 74 76 76C72 88 58 92 50 86C42 92 28 88 24 76C12 74 6 60 14 50C8 40 14 28 26 26C28 16 40 10 50 16Z', '#7fca4d') +
    P('M50 32C58 28 68 34 68 44C74 48 74 58 68 62C66 72 56 74 50 70C44 74 34 72 32 62C26 58 26 48 32 44C32 34 42 28 50 32Z', '#b5e07a', ' stroke-width="2"') + L('M50 42V62M43 48C45 54 47 58 50 62M57 48C55 54 53 58 50 62', '#5c9a34', 2);
  D.brocoli = P('M40 56C42 72 40 84 36 92H64C60 84 58 72 60 56Z', '#9ccc65') + P('M22 56C10 54 8 38 20 34C20 20 36 14 44 22C52 10 72 14 72 28C86 26 94 42 82 52C80 60 70 62 64 58C58 64 44 64 38 58C32 62 24 60 22 56Z', '#3f9a47') +
    L('M28 42q4-5 9 0M46 32q5-6 10 0M64 40q4-5 9 0M40 50q4-4 8 0M56 50q4-4 8 0', '#2a6e31', 2);
  D.radis = P('M50 30C40 24 34 14 36 4C46 8 50 18 50 30Z', VERT) + P('M50 30C60 24 66 14 64 4C54 8 50 18 50 30Z', FONCE) + P('M36 70C42 76 46 82 50 96C54 82 58 76 64 70Z', '#fff') +
    P('M26 52C26 36 38 28 50 28C62 28 74 36 74 52C74 66 62 76 50 76C38 76 26 66 26 52Z', '#e9457a') + HL('M34 50C35 42 40 37 46 36');
  D.oignon = L('M50 22C48 16 50 10 54 6') + L('M44 88v5M50 88v6M56 88v5', K, 2) + P('M50 22C44 30 20 38 20 60C20 78 34 88 50 88C66 88 80 78 80 60C80 38 56 30 50 22Z', '#e3a04a') + L('M50 30C40 44 38 70 44 86M50 30C60 44 62 70 56 86', '#a8692a', 2) + HL('M29 60C30 50 35 44 41 40');
  D.tomate = P('M50 30C30 22 12 36 14 58C16 78 34 88 50 86C66 88 84 78 86 58C88 36 70 22 50 30Z', '#e8413a') + P('M50 30L36 24L45 33L34 40L50 35L66 40L55 33L64 24Z', FONCE) + L('M50 30V20') + HL('M24 56C25 46 30 40 37 37');
  D.potiron = P('M46 34C46 26 44 20 40 18L50 12C54 18 54 26 54 34Z', FONCE) + E(50, 60, 39, 28, '#f28c28') + L('M50 32C36 42 36 78 50 88M50 32C64 42 64 78 50 88M30 38C18 50 20 72 32 82M70 38C82 50 80 72 68 82', '#b85f0e', 2);
  D.poireau = L('M14 86l-6 2M16 90l-5 5M20 93l-2 6', K, 2) + P('M14 86L22 94L58 54L48 44Z', '#fff8e0') + P('M48 44L58 54L72 40L62 30Z', '#a9d66b') + P('M62 30L72 40C80 34 90 22 92 10C84 16 80 20 76 12C72 20 68 24 62 30Z', FONCE) + L('M30 74L50 52', '#d8cfae', 2);
  D.asperge = [30, 50, 70].map(function (x, i) { var h = i === 1 ? 10 : 18; return P('M' + (x - 7) + ' 90V' + (h + 18) + 'C' + (x - 7) + ' ' + (h + 8) + ' ' + x + ' ' + h + ' ' + x + ' ' + h + 'C' + x + ' ' + h + ' ' + (x + 7) + ' ' + (h + 8) + ' ' + (x + 7) + ' ' + (h + 18) + 'V90Z', i === 1 ? '#8fcf5a' : '#7dbb4c') +
      L('M' + (x - 4) + ' ' + (h + 16) + 'l4-6 4 6M' + (x - 3) + ' ' + (h + 30) + 'l3-4 3 4', '#4d8a2c', 2); }).join('') + P('M20 60H80V72H20Z', '#e8413a');
  D.chataigne = T('translate(-8 6) scale(.78)', P('M50 14C52 22 80 34 82 58C84 78 66 88 50 88C34 88 16 78 18 58C20 34 48 22 50 14Z', '#8a4b24') + P('M22 68C36 76 64 76 78 68C76 80 64 88 50 88C36 88 24 80 22 68Z', '#e0c097', ' stroke-width="2"') + HL('M30 56C31 46 36 40 42 36')) +
    T('translate(34 26) scale(.62) rotate(12 50 50)', P('M50 14C52 22 80 34 82 58C84 78 66 88 50 88C34 88 16 78 18 58C20 34 48 22 50 14Z', '#9a5a2c', ' stroke-width="4"') + P('M22 68C36 76 64 76 78 68C76 80 64 88 50 88C36 88 24 80 22 68Z', '#e0c097', ' stroke-width="3"'));
  D.avocat = P('M50 10C38 10 34 26 30 40C26 52 18 60 20 74C22 88 36 94 50 94C64 94 78 88 80 74C82 60 74 52 70 40C66 26 62 10 50 10Z', '#4d7a2c') + P('M50 20C42 20 40 32 37 44C34 54 28 62 29 73C30 82 40 86 50 86C60 86 70 82 71 73C72 62 66 54 63 44C60 32 58 20 50 20Z', '#d7e58a', ' stroke-width="2"') + C(50, 66, 13, '#9a6230');
  D.aubergine = P('M38 26C30 22 30 14 36 10L44 14C50 10 58 12 60 18C56 24 46 28 38 26Z', FONCE) + P('M40 26C24 34 14 56 22 76C30 94 56 96 70 82C84 68 80 42 60 22C54 26 46 28 40 26Z', '#6b4a8e') + HL('M28 62C28 52 32 44 38 38');
  /* ───── la ferme, la mer ───── */
  D.oeuf = P('M50 12C34 12 22 38 22 58C22 78 34 90 50 90C66 90 78 78 78 58C78 38 66 12 50 12Z', '#fbe9cf') + HL('M33 52C34 40 39 30 45 24');
  D.lait = P('M38 16H62V28C62 34 72 38 72 50V84C72 88 68 92 64 92H36C32 92 28 88 28 84V50C28 38 38 34 38 28Z', '#fff') + P('M36 8H64V17H36Z', '#4aa8d8') + P('M28 54H72V76H28Z', '#bfe3f5') + P('M50 58C46 64 44 66 44 69C44 72 47 74 50 74C53 74 56 72 56 69C56 66 54 64 50 58Z', '#fff', ' stroke-width="2"');
  D.fromage = P('M10 62L70 30L90 52V80H10Z', '#ffd04a') + P('M10 62L70 30L90 52Z', '#ffe58a') + C(32, 71, 5, '#e3a700', ' stroke-width="2"') + C(58, 68, 7, '#e3a700', ' stroke-width="2"') + C(77, 72, 4, '#e3a700', ' stroke-width="2"') + E(62, 46, 6, 3, '#e9c14a', ' stroke-width="2"');
  D.miel = P('M28 36H72V80C72 86 68 90 62 90H38C32 90 28 86 28 80Z', '#f5a623') + P('M24 24H76V36H24Z', '#fff3c4') + E(50, 62, 15, 13, '#fff8ea', ' stroke-width="2"') + E(50, 63, 7, 5, '#ffd23f', ' stroke-width="2"') + L('M48 58v10M52 58v10', K, 1.8) + E(47, 56, 4, 2.5, '#dff1fb', ' stroke-width="1.5"') + E(54, 56, 4, 2.5, '#dff1fb', ' stroke-width="1.5"') + HL('M34 46V70');
  D.sardine = P('M8 52C22 34 54 30 72 46L92 32C90 44 90 60 92 72L72 58C54 74 22 70 8 52Z', '#6fb7dc') + P('M10 54C24 68 52 70 70 58C52 62 28 62 10 54Z', '#e6f1f5', N) + P('M8 52C22 34 54 30 72 46L92 32C90 44 90 60 92 72L72 58C54 74 22 70 8 52Z') +
    C(26, 48, 4.5, '#fff', ' stroke-width="2"') + C(27, 48, 1.8, K, N) + L('M40 40C44 48 44 56 40 62') + P('M48 36C52 28 60 28 64 38Z', '#3f8fba');
  D.crevette = L('M72 22C80 15 88 15 94 20M72 25C80 23 86 27 90 33', K, 2) + P('M58 80L76 92L71 78L82 72L54 68Z', '#ff6a55') + P('M72 20C48 12 20 30 20 54C20 76 40 88 58 80L54 68C44 71 35 64 35 54C35 42 50 34 66 38C74 38 78 28 72 20Z', '#ff9c88') +
    L('M52 18L54 35M37 26L45 39M23 42L36 47M22 62L36 58M36 79L44 68', '#d9523f', 2) + C(68, 28, 2.6, K, N);
  D.crabe = L('M28 66L13 72M30 73L17 84M72 66L87 72M70 73L83 84M26 59L12 60M74 59L88 60') +
    [0, 1].map(function (m) { return T(m ? 'translate(100 0) scale(-1 1)' : '', P('M28 50C18 48 12 40 16 32C10 26 12 16 20 14C21 20 25 23 30 22C33 30 29 36 25 38C28 41 30 44 32 48Z', '#e8413a')); }).join('') +
    L('M42 44V34M58 44V34') + E(50, 60, 27, 19, '#e8413a') + C(42, 31, 5, '#fff', ' stroke-width="2"') + C(58, 31, 5, '#fff', ' stroke-width="2"') + C(42, 31, 2, K, N) + C(58, 31, 2, K, N) + L('M43 63q7 6 14 0');
  /* ───── sucré, salé ───── */
  D.gateau = E(50, 84, 42, 7, '#e9dcc3', ' stroke-width="2"') + P('M14 50H86V82H14Z', '#7a4a28') + P('M14 63H86V69H14Z', '#fff3dc', ' stroke-width="2"') +
    P('M14 50C14 42 20 38 28 38H72C80 38 86 42 86 50C80 56 74 48 68 54C62 58 56 48 50 54C44 58 38 48 32 54C26 58 20 54 14 50Z', '#4a2a14') + L('M50 22C52 16 56 13 60 12', K, 2) + C(50, 29, 8, '#e8413a');
  D.confiture = P('M28 38H72V82C72 87 68 90 64 90H36C32 90 28 87 28 82Z', '#d81e3a') + P('M20 22H80L74 38H26Z', '#fff') + L('M34 22L36 38M48 22V38M62 22L60 38M24 30H76', '#e8413a', 2) + P('M36 52H64V76H36Z', '#fff8ea', ' stroke-width="2"') + C(50, 65, 6, '#e8413a', N) + P('M50 59l-4-3h8Z', VERT, N);
  D.glace = P('M34 54L50 96L66 54Z', '#e2a85a') + L('M39 62L58 74M43 74l10 7M61 62L42 74', '#a8743a', 2) + C(50, 42, 19, '#ffa9c0') + C(50, 20, 14, '#fff3c4') + HL('M38 40C39 34 42 31 46 30') + C(50, 6, 4, '#e8413a', ' stroke-width="2"');
  D.frites = [[30, 20], [39, 12], [49, 22], [58, 14], [66, 24]].map(function (p) { return P('M' + p[0] + ' 60V' + p[1] + 'h8V60Z', '#ffd23f'); }).join('') + P('M24 48H76L69 92H31Z', '#e8413a') + P('M38 60H62V78H38Z', '#fff3c4', ' stroke-width="2"');
  D.olives = E(32, 44, 11, 9, '#7a9a2e') + E(54, 40, 11, 9, '#3a2f2a') + E(72, 46, 10, 8, '#7a9a2e') + C(27, 43, 2.6, '#e8413a', N) + C(68, 45, 2.4, '#e8413a', N) + P('M12 52H88C88 74 72 88 50 88C28 88 12 74 12 52Z', '#4aa8d8') + L('M22 64C30 72 40 76 50 76', '#bfe3f5', 3);
  D.poulet = P('M42 66L62 86C60 92 66 96 70 92C76 94 80 88 76 84C80 80 74 74 68 78L48 60Z', '#fff8ea') + P('M20 44C20 26 38 14 54 20C70 26 74 44 64 56C58 64 52 66 48 72L40 64C34 64 20 60 20 44Z', '#c7772e') + HL('M29 44C29 36 34 30 41 27');
  /* ───── les étapes des recettes en images ───── */
  var PAIN = 'M22 40C14 30 22 16 36 20C44 12 56 12 64 20C78 16 86 30 78 40V84H22Z';
  D.pain = P(PAIN, '#f6d9a4', ' stroke="#9a5f24" stroke-width="5"') + [[40, 40], [58, 34], [50, 56], [34, 62], [64, 66]].map(function (p) { return E(p[0], p[1], 3, 2, '#e0b877', N); }).join('');
  D.tartiner = P(PAIN, '#f6d9a4', ' stroke="#9a5f24" stroke-width="5"') + P('M28 40C24 32 28 24 38 27C44 20 54 20 60 26L34 78H28Z', '#d81e3a', N) + P('M48 60L84 22L92 30L58 68Z', '#dfe6ea') + P('M84 22L93 12L100 19L92 30Z', '#4aa8d8');
  D.croque = P('M22 40C14 30 22 16 36 20C44 12 52 12 56 16C54 24 60 30 67 28C67 36 73 41 80 39V84H22Z', '#f6d9a4', ' stroke="#9a5f24" stroke-width="5"') + P('M29 40C24 32 28 24 38 27C43 21 48 20 52 21C52 28 58 34 64 34C65 39 68 43 73 45V78H29Z', '#d81e3a', N) +
    C(82, 18, 2.5, '#e0b877', N) + C(90, 28, 2, '#e0b877', N) + C(76, 10, 2, '#e0b877', N);
  var demi = function (x, y) { return C(x, y, 23, '#ff9f1c') + C(x, y, 18, '#ffc978', ' stroke-width="2"') + L('M' + x + ' ' + (y - 16) + 'V' + (y + 16) + 'M' + (x - 14) + ' ' + (y - 8) + 'L' + (x + 14) + ' ' + (y + 8) + 'M' + (x - 14) + ' ' + (y + 8) + 'L' + (x + 14) + ' ' + (y - 8), '#f08a00', 2); };
  D.orange2 = demi(30, 60) + demi(70, 44);
  D.presse = P('M30 60C30 38 40 28 50 28C60 28 70 38 70 60Z', '#ff9f1c') + L('M40 44q10-8 20 0', '#ffd08a', 3) + P('M10 60H90C90 78 76 90 50 90C24 90 10 78 10 60Z', '#bfe3f5') + L('M20 68C28 78 38 82 50 82', '#fff', 3) +
    P('M82 20C79 25 78 27 78 29C78 32 80 33 82 33C84 33 86 32 86 29C86 27 85 25 82 20Z', '#ffb52e', ' stroke-width="2"') + P('M18 26C15 31 14 33 14 35C14 38 16 39 18 39C20 39 22 38 22 35C22 33 21 31 18 26Z', '#ffb52e', ' stroke-width="2"');
  D.verrejus = L('M56 44L72 6', '#e8413a', 5) + P('M28 24H72L66 90H34Z', '#fff') + P('M30 42H70L66 90H34Z', '#ffb52e', N) + P('M28 24H72L66 90H34Z') + HL('M38 50L40 78') + T('translate(74 26)', C(0, 0, 11, '#ff9f1c', ' stroke-width="2"') + C(0, 0, 7, '#ffc978', N));
  var PATTE = function (x, y, a) { return T('translate(' + x + ' ' + y + ') rotate(' + a + ')', E(0, 0, 17, 21, '#b9783f') + E(0, 5, 8, 7, '#f1d3ae', N) + C(-9, -9, 3.4, '#f1d3ae', N) + C(0, -13, 3.4, '#f1d3ae', N) + C(9, -9, 3.4, '#f1d3ae', N)); };
  D.mains = P('M58 6H86V18H72V24H58Z', '#b8c4cc') + L('M65 26V44', '#4aa8d8', 6) + PATTE(36, 64, -20) + PATTE(66, 66, 20) +
    [[18, 36, 7], [84, 46, 8], [50, 38, 6], [28, 90, 5], [76, 90, 6], [10, 60, 4]].map(function (b) { return C(b[0], b[1], b[2], '#eaf7fd', ' stroke="#4aa8d8" stroke-width="2"'); }).join('');
  var passoire = function (cs) {
    return [[34, 44, 14], [56, 38, 15], [70, 48, 12]].map(function (p, i) { return C(p[0], p[1], p[2], cs[i]); }).join('') + P('M10 52H90C90 76 74 90 50 90C26 90 10 76 10 52Z', '#b8c4cc') + L('M4 54H14M86 54H96', K, 4) +
      [[30, 64], [42, 64], [54, 64], [66, 64], [36, 75], [48, 75], [60, 75], [50, 84]].map(function (p) { return C(p[0], p[1], 2.4, K, N); }).join('') +
      [[24, 14], [50, 8], [76, 14]].map(function (p) { return P('M' + p[0] + ' ' + p[1] + 'c-3 5-4 7-4 9a4 4 0 0 0 8 0c0-2-1-4-4-9Z', '#4aa8d8', ' stroke-width="2"'); }).join('');
  };
  D.passoireF = passoire(['#e8413a', '#ffd23f', '#7b4bb0']);
  D.passoireL = passoire(['#ff8c2b', '#7fca4d', '#e8413a']);
  D.planche = P('M8 30H80C86 30 92 36 92 44V76C92 82 86 86 80 86H8Z', '#dcab6c') + C(82, 40, 3, K, N) + P('M18 56C18 44 28 38 38 40V64C28 66 18 64 18 56Z', '#e8413a') + P('M38 40V64C34 62 32 52 38 40Z', '#fff8ea', ' stroke-width="2"') +
    [[52, 48], [64, 54], [54, 66], [70, 70]].map(function (p) { return C(p[0], p[1], 7, '#fff3c4', ' stroke-width="2"') + C(p[0], p[1], 2, '#e0b84a', N); }).join('') + P('M24 22L70 6L74 14L30 30Z', '#dfe6ea') + P('M70 6L92 0L94 8L74 14Z', '#4aa8d8');
  D.saladier = L('M62 40L84 8', '#c98b52', 6) + [[30, 44, '#e8413a'], [46, 40, '#ffd23f'], [60, 46, '#7b4bb0'], [72, 42, '#ff9f1c'], [38, 50, '#7fca4d']].map(function (p) { return C(p[0], p[1], 9, p[2]); }).join('') +
    P('M8 50H92C92 76 76 90 50 90C24 90 8 76 8 50Z', '#fffdf7') + L('M18 60C26 74 38 80 50 80', '#4aa8d8', 3);
  D.casserole = vapeur + P('M18 40H82V70C82 76 78 80 72 80H28C22 80 18 76 18 70Z', '#8fa3ad') + L('M82 48H98', K, 6) + P('M14 34H86V42H14Z', '#b8c4cc') +
    P('M32 96C28 90 34 86 36 82C40 88 44 88 42 96ZM54 96C50 90 56 86 58 82C62 88 66 88 64 96Z', '#ff8c2b', ' stroke-width="2"') + HL('M28 50V68');
  D.bolsoupe = vapeur + E(50, 50, 40, 10, '#ff9f4a') + P('M10 50C10 74 26 90 50 90C74 90 90 74 90 50C80 58 20 58 10 50Z', '#4aa8d8') + L('M20 62C26 74 36 80 50 80', '#bfe3f5', 3) + L('M60 50L88 26', '#b8c4cc', 6) + feuille(40, 50, -20);
  D.four = P('M12 14H88V90H12Z', '#b8c4cc') + P('M20 40H80V82H20Z', '#3a2f2a') + P('M26 46H74V76H26Z', '#ffb52e', ' stroke-width="2"') + L('M24 34H76', K, 4) + C(26, 24, 4, '#e8413a', ' stroke-width="2"') + C(40, 24, 4, '#fff', ' stroke-width="2"') + L('M34 66H66M38 58C42 54 58 54 62 58', '#c65f10', 3);
  D.couteau = P('M10 58L66 22C70 34 68 44 60 50L18 66Z', '#dfe6ea') + P('M60 50L66 22L92 8C96 12 96 18 92 22Z', '#4a2a14') + C(76, 22, 2, '#fff', N) + C(86, 14, 2, '#fff', N) + L('M4 86H96', '#dcab6c', 6);
  D.table = E(50, 56, 44, 34, '#fffdf7') + E(50, 56, 30, 22, '#fff', ' stroke="#e3d6bd" stroke-width="2"') + L('M6 30V74M2 30V44C2 48 10 48 10 44V30', K, 3) + L('M94 30V78M94 30C88 36 88 48 94 52', K, 3);
  D.savon = P('M16 50C16 40 24 34 34 34H66C76 34 84 40 84 50V68C84 78 76 84 66 84H34C24 84 16 78 16 68Z', '#ffa9c0') + HL('M26 52C26 46 30 42 36 42') + [[30, 18, 8], [56, 12, 10], [78, 24, 7], [90, 46, 5]].map(function (b) { return C(b[0], b[1], b[2], '#eaf7fd', ' stroke="#4aa8d8" stroke-width="2"'); }).join('');
  D.bouilloire = vapeur + P('M24 38H70L78 84H16Z', '#e8413a') + P('M30 28H64V38H30Z', '#8fa3ad') + L('M70 46C88 44 90 70 76 72', K, 5) + P('M24 44L6 34L8 48L20 54Z', '#e8413a') + HL('M30 48L26 74');
  D.plaque = P('M8 30H92V78H8Z', '#3a2f2a') + [[30, 54], [70, 54]].map(function (p) { return C(p[0], p[1], 15, '#e8413a', ' stroke-width="2"') + C(p[0], p[1], 8, '#ff9f4a', ' stroke-width="2"'); }).join('') + P('M8 78H92V90H8Z', '#b8c4cc') + C(30, 84, 3, K, N) + C(70, 84, 3, K, N);
  /* ───── les bacs de tri ───── */
  D.arbre = P('M42 60H58V92H42Z', '#9a6230') + P('M24 62C8 60 6 40 20 34C18 18 38 8 50 18C62 8 82 18 80 34C94 40 92 60 76 62C66 70 34 70 24 62Z', '#59b44a') + C(34, 40, 6, '#e8413a', ' stroke-width="2"') + C(62, 34, 6, '#e8413a', ' stroke-width="2"') + C(52, 54, 6, '#e8413a', ' stroke-width="2"') + L('M6 92H94');
  D.terre = P('M4 44H96V96H4Z', '#a8703c') + P('M4 44H96V52C80 58 70 48 54 54C38 60 22 50 4 56Z', '#7fca4d') + L('M50 44C46 32 38 26 30 26M50 44C52 30 60 22 70 22M50 44V20', FONCE, 4) + P('M40 52H60L52 90C51 93 49 93 48 90Z', '#ff8c2b') +
    L('M14 76q5-5 10 0t10 0', '#f1b0a0', 3.5) + C(78, 72, 3, '#7a4f26', N) + C(70, 86, 2.5, '#7a4f26', N) + C(22, 64, 2.5, '#7a4f26', N);
  D.ferme = P('M10 50L40 24L70 50V90H10Z', '#e8413a') + P('M4 52L40 20L76 52', 'none', ' stroke-width="5"') + P('M30 62H50V90H30Z', '#fff3c4') + L('M30 62L50 90M50 62L30 90', K, 2) + C(40, 40, 5, '#fff3c4', ' stroke-width="2"') +
    P('M70 92V86M82 92V86', 'none') + E(78, 76, 14, 11, '#fff') + C(88, 64, 7, '#fff') + P('M94 64l6 2-6 2Z', '#ffb52e', ' stroke-width="2"') + P('M84 58c0-5 4-5 4 0c0-5 5-4 4 0', '#e8413a', ' stroke-width="2"') + C(89, 63, 1.4, K, N) + L('M4 92H96');
  D.mer = C(76, 22, 12, '#ffd23f') + P('M4 50C14 42 22 42 32 50C42 58 50 58 60 50C70 42 78 42 96 52V96H4Z', '#4aa8d8') + P('M4 70C14 62 22 62 32 70C42 78 50 78 60 70C70 62 78 62 96 72V96H4Z', '#2f86b8', ' stroke-width="2"') +
    P('M20 44H50L44 54H26Z', '#e8413a') + P('M34 44V18L48 40Z', '#fff') + L('M34 44V16');
  D.sucre = P('M14 56H86C86 76 72 90 50 90C28 90 14 76 14 56Z', '#ffa9c0') + [[28, 40, -8], [46, 34, 6], [62, 42, -4]].map(function (p) { return T('translate(' + p[0] + ' ' + p[1] + ') rotate(' + p[2] + ')', P('M0 0H16V16H0Z', '#fff')); }).join('') + L('M14 56H86') + L('M24 68C30 78 40 82 50 82', '#fff', 3) +
    T('translate(80 22) rotate(20)', C(0, 0, 9, '#e8413a', ' stroke-width="2"') + P('M-9 0l-8-6v12ZM9 0l8-6v12Z', '#ffd23f', ' stroke-width="2"'));
  D.sel = P('M32 40H68L74 90H26Z', '#fff') + P('M34 22C34 12 66 12 66 22V40H34Z', '#b8c4cc') + C(44, 24, 2, K, N) + C(50, 20, 2, K, N) + C(56, 24, 2, K, N) + L('M58 58C50 53 42 56 42 62C42 68 58 66 58 72C58 78 48 81 42 76', '#4aa8d8', 4) + [[14, 20], [20, 34], [84, 26], [88, 42], [10, 48]].map(function (p) { return C(p[0], p[1], 2.4, '#fff', ' stroke-width="1.5"'); }).join('');
  D.printemps = L('M10 90C30 80 44 60 50 30M38 66C30 62 24 54 22 46M48 44C56 40 64 32 66 22', '#9a6230', 4) + [[50, 26], [20, 42], [68, 18], [34, 74], [62, 50]].map(function (p) {
    return [0, 72, 144, 216, 288].map(function (a) { return T('translate(' + p[0] + ' ' + p[1] + ') rotate(' + a + ')', E(0, -6, 4, 6, '#ffb3cf', ' stroke-width="1.5"')); }).join('') + C(p[0], p[1], 3, '#ffd23f', N); }).join('') + feuille(70, 70, -30) + feuille(76, 60, -70, FONCE);
  D.ete = [0, 45, 90, 135, 180, 225, 270, 315].map(function (a) { return T('translate(50 50) rotate(' + a + ')', P('M-6-30L0-46L6-30Z', '#ffb52e')); }).join('') + C(50, 50, 26, '#ffd23f') + C(42, 46, 3, K, N) + C(58, 46, 3, K, N) + L('M40 56q10 9 20 0') + C(36, 54, 4, '#ff9f8a', N + ' opacity=".7"') + C(64, 54, 4, '#ff9f8a', N + ' opacity=".7"');
  D.automne = P('M50 92C50 80 50 70 50 60M50 60C30 64 14 54 12 38C20 40 24 36 22 26C32 30 38 24 38 12C46 18 50 14 50 6C50 14 54 18 62 12C62 24 68 30 78 26C76 36 80 40 88 38C86 54 70 64 50 60Z', '#f28c28') + L('M50 60V20M50 46L30 34M50 46L70 34M50 56L26 50M50 56L74 50', '#b85f0e', 2) + L('M50 60V94', K, 3.5);
  D.hiver = [0, 60, 120].map(function (a) { return T('translate(50 50) rotate(' + a + ')', L('M0-40V40M0-26L-10-36M0-26L10-36M0 26L-10 36M0 26L10 36M0-12L-7-19M0-12L7-19M0 12L-7 19M0 12L7 19', '#4aa8d8', 5)); }).join('') + C(50, 50, 5, '#fff', ' stroke="#4aa8d8"');
  D.balance = P('M14 60H86L92 90H8Z', '#e8413a') + C(50, 76, 11, '#fff', ' stroke-width="2"') + L('M50 76L56 70', '#e8413a', 2.5) + L('M50 60V50') + P('M12 40H88C88 48 78 50 50 50C22 50 12 48 12 40Z', '#b8c4cc') + C(40, 30, 10, '#e8413a') + C(58, 28, 11, '#7fca4d');
  D.verredoseur = P('M24 16H70L66 90H28Z', '#fff') + P('M26 50H68L66 90H28Z', '#bfe3f5', N) + P('M24 16H70L66 90H28Z') + L('M70 28C90 28 90 62 68 62', K, 5) + L('M30 30H44M30 42H38M30 54H44M30 66H38M30 78H44', '#e8413a', 2.5) + P('M24 16L16 12', 'none');
  D.cuilleres = T('rotate(-18 36 50)', E(36, 26, 15, 19, '#c9d3d9') + P('M32 44H40L39 92H33Z', '#c9d3d9') + HL('M30 20C31 16 33 14 36 13')) + T('rotate(14 70 56)', E(70, 40, 10, 13, '#c9d3d9') + P('M67 52H73L72 88H68Z', '#c9d3d9'));
  var perso = function (x, y, s, c) { return T('translate(' + x + ' ' + y + ') scale(' + s + ')', P('M-18 50C-18 26 -10 16 0 16C10 16 18 26 18 50Z', c) + C(0, 0, 14, '#f1d3ae') + C(-5, -2, 1.8, K, N) + C(5, -2, 1.8, K, N) + L('M-5 5q5 4 10 0', K, 2)); };
  D.seul = perso(50, 34, 1.1, '#4aa8d8') + T('translate(80 26)', P('M0-14L4-4L14-4L6 3L9 13L0 7L-9 13L-6 3L-14-4L-4-4Z', '#ffd23f', ' stroke-width="2"'));
  D.adulte = perso(36, 24, 1.25, '#3fa35b') + perso(72, 50, .8, '#4aa8d8') + L('M50 62L62 70', K, 3);
  /* ───── les plats du monde ───── */
  var maki = function (x, y, c) { return C(x, y, 12, '#26332c') + C(x, y, 8.5, '#fff', ' stroke-width="1.5"') + C(x, y, 3.6, c, N); };
  D.sushi = assiette + maki(32, 42, '#ff8f5a') + maki(56, 36, '#7dbb4c') + E(46, 70, 20, 9, '#fff') + P('M26 66C30 55 62 55 66 66C62 71 30 71 26 66Z', '#ff8f5a') + L('M36 61l4 7M46 59l2 9M56 61l-2 7', '#ffd3bd', 2) + L('M72 22L88 80M80 20L93 78', '#c98b52', 4);
  D.pizza = C(50, 54, 42, '#e9b872') + C(50, 54, 34, '#e8413a', N) + [[36, 42, 9, 7], [60, 40, 8, 8], [66, 62, 9, 7], [42, 68, 8, 7], [50, 54, 6, 6]].map(function (m) { return E(m[0], m[1], m[2], m[3], '#fff8ea', N); }).join('') +
    T('translate(44 30) scale(.5)', P('M0 0C6-10 20-10 26-4C20 6 8 8 0 0Z', FONCE, ' stroke-width="3"')) + T('translate(66 50) scale(.5) rotate(60)', P('M0 0C6-10 20-10 26-4C20 6 8 8 0 0Z', FONCE, ' stroke-width="3"')) + T('translate(30 58) scale(.5) rotate(20)', P('M0 0C6-10 20-10 26-4C20 6 8 8 0 0Z', FONCE, ' stroke-width="3"')) +
    L('M50 54L50 12M50 54L88 70M50 54L14 72', '#b5802f', 1.6);
  D.tacos = E(50, 82, 44, 9, '#fffdf7', ' stroke-width="2"') + P('M20 52C22 38 32 26 40 30C44 20 56 20 60 30C68 26 78 38 80 52Z', '#7fca4d') + [[36, 38], [50, 32], [64, 38], [44, 42], [58, 44]].map(function (p, i) { return C(p[0], p[1], 4, i % 2 ? '#e8413a' : '#8a4b24', ' stroke-width="1.5"'); }).join('') +
    P('M14 80C14 54 30 42 50 42C70 42 86 54 86 80Z', '#f2c14e') + [[30, 66], [46, 58], [62, 64], [72, 74], [40, 74], [56, 74]].map(function (p) { return C(p[0], p[1], 1.6, '#c98b1e', N); }).join('');
  D.tajine = T('translate(0 -4)', vapeur) + P('M12 70H88C88 82 80 90 70 90H30C20 90 12 82 12 70Z', '#b9552f') + P('M20 70C30 56 42 36 45 22H55C58 36 70 56 80 70Z', '#d9773f') + C(50, 17, 7, '#b9552f') + L('M30 62l5-6 5 6 5-6 5 6 5-6 5 6 5-6 5 6', '#fff3c4', 2.5) + L('M12 70H88');
  D.dal = C(46, 50, 38, '#b8c4cc') + C(46, 50, 31, '#f2b134', ' stroke-width="2"') + L('M30 46C36 38 46 40 46 50C46 58 56 60 62 54', '#fff3c4', 3) + C(36, 60, 2.5, FONCE, N) + C(56, 40, 2.5, FONCE, N) + C(48, 66, 2.5, '#e8413a', N) + C(40, 36, 2.5, '#e8413a', N) +
    P('M58 68C70 58 90 62 94 76C92 90 74 96 62 88C54 82 54 74 58 68Z', '#f6d9a4') + C(70, 74, 3, '#c98b52', N) + C(82, 78, 3.5, '#c98b52', N) + C(72, 86, 2.5, '#c98b52', N);
  D.thieb = assiette + E(50, 60, 32, 22, '#e8692a') + [[30, 62], [40, 72], [54, 74], [66, 68], [72, 58], [46, 62], [60, 60]].map(function (p) { return E(p[0], p[1], 2.4, 1.4, '#ffc08f', N); }).join('') +
    P('M28 42C38 30 62 30 72 42C62 54 38 54 28 42Z', '#c5d3da') + L('M40 36L44 48M50 34V50M60 36L56 48', '#7d8f99', 2) + P('M20 66C18 60 26 56 30 60L42 74C40 80 32 80 28 76Z', '#ff8c2b') + P('M62 76C62 66 72 62 82 66C82 76 74 82 62 76Z', '#b5e07a') + P('M40 82C38 76 44 72 50 76C52 82 46 86 40 82Z', '#6b4a8e', ' stroke-width="2"');
  var cube = function (x, y, a, c) { return T('translate(' + x + ' ' + y + ') rotate(' + a + ')', '<rect x="-7" y="-7" width="14" height="14" rx="3" fill="' + c + '" stroke-width="2"/>'); };
  D.ratatouille = L('M2 54H12M88 54H98', K, 6) + C(50, 54, 42, '#3a3f4a') + C(50, 54, 35, '#c9452e', ' stroke-width="2"') +
    [[34, 40, 10, '#6b4a8e'], [50, 34, -15, '#7dbb4c'], [66, 42, 20, '#f2b134'], [28, 56, -10, '#e8413a'], [44, 52, 25, '#f2b134'], [60, 58, -20, '#6b4a8e'], [74, 60, 10, '#7dbb4c'], [36, 70, 15, '#7dbb4c'], [52, 72, -5, '#e8413a'], [66, 74, 30, '#6b4a8e']].map(function (c) { return cube(c[0], c[1], c[2], c[3]); }).join('') +
    T('translate(42 60) scale(.45) rotate(-30)', P('M0 0C6-10 20-10 26-4C20 6 8 8 0 0Z', '#2f8a45', ' stroke-width="3"'));
  var ravioli = function (x, y, a) { return T('translate(' + x + ' ' + y + ') rotate(' + a + ')', P('M-15 4C-13-10 13-10 15 4C10 10-10 10-15 4Z', '#fffdf7', ' stroke-width="2"') + L('M-9-3l2 5M-3-5l1 6M3-5l-1 6M9-3l-2 5', '#c9b892', 1.6)); };
  D.jiaozi = C(50, 54, 43, '#d9a760') + C(50, 54, 35, '#f5e3bd', ' stroke-width="2"') + L('M22 40H78M17 54H83M22 68H78', '#dcc79a', 2) + ravioli(36, 40, -15) + ravioli(64, 42, 20) + ravioli(34, 64, 10) + ravioli(62, 66, -12) + ravioli(50, 53, 0);
  D.feijoada = C(40, 58, 32, '#b9552f') + C(40, 58, 25, '#33241f', ' stroke-width="2"') + [[30, 50], [42, 48], [50, 58], [34, 62], [44, 68], [28, 68], [52, 46]].map(function (p, i) { return T('translate(' + p[0] + ' ' + p[1] + ') rotate(' + (i * 40) + ')', E(0, 0, 4.5, 3, '#5b4038', ' stroke="#1c1310" stroke-width="1"')); }).join('') +
    E(80, 72, 16, 13, '#fff') + L('M72 70l4 2M80 66l4 2M82 76l4 1M74 78l3 0', '#d8d0c0', 2) + C(76, 30, 15, '#ff9f1c') + C(76, 30, 10.5, '#ffc978', ' stroke-width="1.5"') + L('M76 20V40M67 25L85 35M67 35L85 25', '#f08a00', 1.6);
  D.pho = C(50, 54, 43, '#fffdf7') + C(50, 54, 35, '#e3b86a', ' stroke-width="2"') + L('M26 52C32 42 40 62 48 50C54 42 62 60 72 50M30 64C38 56 44 72 52 62C58 56 64 68 70 62', '#fff8e0', 4) +
    P('M30 40C34 32 46 32 48 40C44 46 34 46 30 40Z', '#b87f6a', ' stroke-width="2"') + P('M62 68C66 60 80 62 78 72C72 78 62 76 62 68Z', '#8fd14f', ' stroke-width="2"') + feuille(52, 36, -30, FONCE) + feuille(60, 44, 10, VERT) + C(40, 70, 3.4, '#e8413a', ' stroke-width="1.5"') + C(46, 74, 3, '#e8413a', ' stroke-width="1.5"') +
    L('M74 14L92 70M82 12L97 66', '#c98b52', 4);
  D.guacamole = P('M10 50H90C90 76 74 90 50 90C26 90 10 76 10 50Z', '#8a5a33') + E(50, 50, 40, 12, '#a9cf5a') + C(38, 48, 2.5, '#e8413a', N) + C(56, 52, 2.5, '#e8413a', N) + C(66, 46, 2, '#fff', N) + C(46, 54, 2, '#fff', N) + P('M58 46L72 14L90 30Z', '#f2c14e') + P('M24 46L16 16L40 22Z', '#f2c14e');
  D.etoile = P('M50 8L61 36L92 38L68 58L76 90L50 72L24 90L32 58L8 38L39 36Z', '#ffd23f');
  D.toque = P('M26 60C8 56 8 32 26 30C28 12 46 8 52 20C60 8 80 14 76 32C94 34 92 58 76 60V86H26Z', '#fff') + L('M26 72H76M40 40V56M62 40V56', K, 2.5);
  D.globe = C(50, 50, 40, '#8fd0ee') + P('M30 22C38 18 48 22 46 30C44 38 34 36 32 44C30 50 22 48 20 40C18 32 22 26 30 22Z', '#8fd14f', ' stroke-width="2"') + P('M56 40C64 36 76 42 76 52C76 62 68 70 60 68C54 66 56 58 52 52C50 46 50 42 56 40Z', '#8fd14f', ' stroke-width="2"') + P('M34 62C40 60 46 66 44 74C42 80 34 78 32 72C30 68 30 64 34 62Z', '#8fd14f', ' stroke-width="2"') + HL('M22 34C26 26 32 22 38 20') + L('M50 92V98M34 98H66');
  D.livre = P('M10 22C24 16 38 16 50 24C62 16 76 16 90 22V84C76 78 62 78 50 86C38 78 24 78 10 84Z', '#fff8ea') + L('M50 24V86') + L('M20 36C28 33 36 34 42 37M20 48C28 45 36 46 42 49M20 60C28 57 36 58 42 61M58 37C64 34 72 33 80 36M58 49C64 46 72 45 80 48M58 61C64 58 72 57 80 60', '#c9a96a', 2.5);
  D.double = T('translate(-14 4) scale(.62)', D.pomme) + T('translate(34 8) scale(.42)', D.pomme) + T('translate(54 38) scale(.42)', D.pomme);
  D.moitie = P('M50 14C34 6 12 18 14 48C16 76 34 92 50 86Z', '#e8413a') + P('M50 20V84C40 80 30 66 30 50C30 36 40 24 50 20Z', '#fff8ea', ' stroke-width="2"') + C(44, 52, 2.5, K, N) + L('M50 14C50 8 52 4 56 2') + P('M62 22C76 18 90 30 88 52C86 74 72 88 62 84Z', '#e8413a', ' stroke-dasharray="5 6" opacity=".55"');
  D.banquet = T('translate(4 30) scale(.5)', D.pizza) + T('translate(46 30) scale(.5)', D.pho) + T('translate(25 -2) scale(.5)', D.thieb) + L('M8 92H92', '#c98b52', 6);

  /* ───── Pistou, l'ourson chef ───── */
  function pistou(tete) {
    var poil = '#b9783f', clair = '#f1d3ae';
    var s = '<svg class="pistou" viewBox="' + (tete ? '34 6 132 150' : '10 4 190 224') + '" aria-hidden="true"><g stroke="' + K + '" stroke-width="3.5" stroke-linejoin="round" stroke-linecap="round">';
    if (!tete) {
      s += E(80, 216, 18, 9, poil) + E(120, 216, 18, 9, poil) + P('M64 152C54 172 54 198 66 212H134C146 198 146 172 136 152C124 162 76 162 64 152Z', poil) +
        P('M78 162H122V208H78Z', '#fff') + P('M90 182H110V196H90Z', '#fff', ' stroke-width="2.5"') + '<g class="bras-g">' + T('rotate(24 54 178)', E(54, 178, 11, 20, poil)) + '</g>' +
        '<g class="bras-d">' + L('M150 168L172 122', '#c98b52', 7) + T('rotate(24 176 110)', E(176, 110, 11, 15, '#dcab6c')) + T('rotate(-38 146 168)', E(146, 168, 11, 21, poil)) + '</g>' +
        P('M68 148C86 162 114 162 132 148L137 159C116 173 84 173 63 159Z', '#e8413a');
    }
    s += '<g class="tete">' + C(58, 96, 17, poil) + C(58, 96, 8, clair, N) + C(142, 96, 17, poil) + C(142, 96, 8, clair, N) +
      E(100, 114, 53, 44, poil) + P('M62 66C40 62 38 34 60 32C62 12 92 8 100 22C108 8 138 12 140 32C162 34 160 62 138 66V82H62Z', '#fff') + L('M62 74H138') +
      E(100, 128, 25, 19, clair, N) + E(100, 119, 8, 6, K, N) + L('M100 125V131M89 133C93 140 100 139 100 132C100 139 107 140 111 133', K, 3) +
      '<g class="yeux">' + C(79, 108, 5.5, K, N) + C(121, 108, 5.5, K, N) + C(81, 106, 1.8, '#fff', N) + C(123, 106, 1.8, '#fff', N) + '</g>' +
      C(66, 124, 7, '#f4a58a', N + ' opacity=".75"') + C(134, 124, 7, '#f4a58a', N + ' opacity=".75"') + '</g>';
    return s + '</g></svg>';
  }

  /* ───── la mappemonde (projection cylindrique de Patterson, de 84° nord à 58° sud) ─────
     Les contours sont dans monde.js (Natural Earth, domaine public), fabriqué par outils/carte.js. */
  var LARGEUR = 1000, HAUTEUR = 486, NORD = 84, SUD = -58, OUEST = -169;
  var MONDE = racine.MondeChefs || null;
  if (!MONDE && typeof require === 'function') { try { MONDE = require('./monde.js'); } catch (e) { /* outils/carte.js va le fabriquer */ } }
  MONDE = MONDE || { terres: {}, pays: {} };
  function patterson(lat) { var f = lat * Math.PI / 180, c = f * f; return f * (1.0148 + c * c * (0.23185 + c * (-0.14499 + c * 0.02406))); }
  function projeter(lon, lat) {
    var haut = patterson(NORD), bas = patterson(SUD);
    return [Math.round((lon - OUEST) / 360 * LARGEUR * 10) / 10, Math.round((haut - patterson(Math.max(SUD, Math.min(NORD, lat)))) / (haut - bas) * HAUTEUR * 10) / 10];
  }
  // chaque continent a sa couleur ; un pays du jeu prend la même, plus vive
  var TEINTES = { AN: ['#f6cf8f', '#f0a63c'], SU: ['#cfe3a0', '#8fc043'], EU: ['#d9c6ea', '#a57fce'], AF: ['#f7dd86', '#eebb2b'], AS: ['#f7bfa8', '#ee8257'], OC: ['#a9dcc3', '#5bb98f'] };
  var CONTINENT = { france: 'EU', italie: 'EU', maroc: 'AF', senegal: 'AF', mexique: 'AN', bresil: 'SU', inde: 'AS', chine: 'AS', vietnam: 'AS', japon: 'AS' };
  var NOMS = [['Amérique du Nord', -103, 50], ['Amérique du Sud', -60, -26], ['Europe', 32, 56], ['Afrique', 21, 4], ['Asie', 95, 59], ['Océanie', 134, -25.5]];
  var OCEANS = [['Océan', 'Atlantique', -36, 24], ['Océan', 'Pacifique', -126, -30], ['Océan', 'Indien', 78, -26]];
  function carte(ids) {
    var T = MONDE.terres, cles = Object.keys(T), tout = cles.map(function (c) { return T[c]; }).join(''), i;
    ids = ids || Object.keys(MONDE.pays);
    var s = '<svg class="monde" viewBox="0 0 ' + LARGEUR + ' ' + HAUTEUR + '" preserveAspectRatio="xMidYMid meet" aria-hidden="true">';
    s += '<g fill="none" stroke="#fff" stroke-width="1.2" opacity=".35">';
    for (i = -120; i <= 180; i += 60) s += '<path d="M' + projeter(i, 0)[0] + ' -400V900"/>';
    [66.5, 23.4, -23.4].forEach(function (l) { s += '<path d="M-400 ' + projeter(0, l)[1] + 'H1400" stroke-dasharray="7 7"/>'; });
    s += '</g><path d="M-400 ' + projeter(0, 0)[1] + 'H1400" stroke="#fff" stroke-width="2.2" stroke-dasharray="3 8" stroke-linecap="round" opacity=".9"/>';
    // le bord de mer : une eau plus claire, puis le trait de côte, puis les terres (le trait de même couleur efface les frontières)
    s += '<g stroke-linejoin="round" fill="none"><path d="' + tout + '" stroke="#c9ecf8" stroke-width="15"/><path d="' + tout + '" stroke="#5a4632" stroke-width="3.2"/></g>';
    s += cles.map(function (c) { return '<path d="' + T[c] + '" fill="' + TEINTES[c][0] + '" stroke="' + TEINTES[c][0] + '" stroke-width=".9" stroke-linejoin="round"/>'; }).join('');
    s += ids.map(function (id) { return '<path class="pays" data-pays="' + id + '" d="' + MONDE.pays[id] + '" fill="' + TEINTES[CONTINENT[id]][1] + '" stroke="#5a4632" stroke-width="1.6" stroke-linejoin="round"/>'; }).join('');
    s += '<g font-family="\'Baloo 2\',sans-serif" font-weight="800" text-anchor="middle">';
    s += NOMS.map(function (n) { var p = projeter(n[1], n[2]); return '<text x="' + p[0] + '" y="' + p[1] + '" font-size="15" letter-spacing="1.5" fill="#5a4632" opacity=".72">' + n[0].toUpperCase() + '</text>'; }).join('');
    s += OCEANS.map(function (n) { var p = projeter(n[2], n[3]); return '<text x="' + p[0] + '" y="' + p[1] + '" font-size="13" font-style="italic" fill="#2f7ea6">' + n[0] + '<tspan x="' + p[0] + '" dy="14">' + n[1] + '</tspan></text>'; }).join('') + '</g>';
    // la rose des vents et un petit voilier
    s += '<g transform="translate(52 432)" stroke="#5a4632" stroke-linejoin="round"><circle r="25" fill="#fff8ea" stroke-width="2.4"/><path d="M0-21L5 0L0 21L-5 0Z" fill="#fff" stroke-width="1.6"/><path d="M0-21L5 0H-5Z" fill="#e8413a" stroke-width="1.6"/><path d="M-19 0H-10M10 0H19" stroke-width="2.4" stroke-linecap="round"/><text y="-29" text-anchor="middle" font-family="\'Baloo 2\',sans-serif" font-weight="800" font-size="14" fill="#5a4632" stroke="none">N</text></g>';
    s += '<g transform="translate(436 398)" stroke="#5a4632" stroke-width="2" stroke-linejoin="round"><path d="M-14 6H14L9 14H-9Z" fill="#e8413a"/><path d="M-1 4V-17L-12 4Z" fill="#fff8ea"/><path d="M2 4V-13L11 4Z" fill="#ffc233"/></g>';
    return s + '</svg>';
  }

  var Dessins = {
    liste: Object.keys(D),
    a: function (id) { return Object.prototype.hasOwnProperty.call(D, id); },
    svg: function (id, cls) {
      return '<svg class="d' + (cls ? ' ' + cls : '') + '" viewBox="0 0 100 100" aria-hidden="true"><g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">' + (D[id] || '') + '</g></svg>';
    },
    pistou: pistou, carte: carte, projeter: projeter, LARGEUR: LARGEUR, HAUTEUR: HAUTEUR, NORD: NORD, SUD: SUD
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = Dessins; else racine.Dessins = Dessins;
})(typeof window !== 'undefined' ? window : this);
