// La boîte à mélodies : tous les dessins (SVG écrits à la main). Chaque dessin tient dans un carré de 100, sauf la boîte (400 × 340).
//   Dessins.un('ours')                     un dessin, dans son <svg>
//   Dessins.picot('joie')                  Picot, le hérisson horloger ('' | 'joie' | 'oups' | 'ecoute')
//   Dessins.boite({ roue: 1, … })          la boîte à musique, avec les pièces déjà en place
(function (racine) {
  'use strict';
  var C = { encre: '#33243f', nuit: '#1c4750', creme: '#fff6e4', papier: '#fbe9c6', laiton: '#efbb52', laiton2: '#bd8427', laiton3: '#ffe09a', bois: '#b06f41', bois2: '#7f492b', bois3: '#cf9058', corail: '#ee6a55', corail2: '#c44a38', menthe: '#6fcaa6', menthe2: '#2d8565', rose: '#f7b0a6', bleu: '#6aa9f0', violet: '#8e6fd0', gris: '#b9a7b8' };
  var I = {};
  function svg(d, vb) { return '<svg viewBox="' + (vb || '0 0 100 100') + '" aria-hidden="true" focusable="false">' + d + '</svg>'; }
  function p(d, f, plus) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (plus || '') + '/>'; }
  function t(d, c, w, plus) { return '<path d="' + d + '" fill="none" stroke="' + c + '" stroke-width="' + (w || 4) + '" stroke-linecap="round" stroke-linejoin="round"' + (plus || '') + '/>'; }
  function c(x, y, r, f, plus) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (plus || '') + '/>'; }
  function e(x, y, a, b, f, plus) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + f + '"' + (plus || '') + '/>'; }
  function r(x, y, w, h, k, f, plus) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + k + '" fill="' + f + '"' + (plus || '') + '/>'; }
  function g(d, plus) { return '<g' + (plus || '') + '>' + d + '</g>'; }
  function oeil(x, y, k) { return c(x, y, k, C.encre) + c(x + k * 0.35, y - k * 0.35, k * 0.34, '#fff'); }
  function dort(x, y, k) { return t('M' + (x - k) + ' ' + y + 'q' + k + ' ' + k * 0.9 + ' ' + 2 * k + ' 0', C.encre, 2.6); }

  /* ───────── Picot : un hérisson dont les piquants sont les picots de laiton d'un cylindre ───────── */
  function piquants() {
    var s = '', i, a, R;
    for (R = 0; R < 2; R++) for (i = 0; i < 13 - R; i++) {
      a = (-200 + (i + R * 0.5) * 18.5) * Math.PI / 180; var l = R ? 33 : 42, x = 47 + Math.cos(a) * l, y = 51 + Math.sin(a) * l, x0 = 47 + Math.cos(a) * 20, y0 = 51 + Math.sin(a) * 20;
      s += t('M' + x0.toFixed(1) + ' ' + y0.toFixed(1) + 'L' + x.toFixed(1) + ' ' + y.toFixed(1), R ? '#8a5a4a' : '#6d4238', R ? 7 : 8) + c(x.toFixed(1), y.toFixed(1), R ? 2.6 : 3.3, C.laiton);
    }
    return s;
  }
  function visage(h) {
    var yeux = h === 'joie' ? t('M44 51q4-5 8 0M61 51q4-5 8 0', C.encre, 3) : h === 'ecoute' ? dort(48, 51, 4) + dort(65, 51, 4) : oeil(48, 51, 4.2) + oeil(65, 51, 4.2);
    var bouche = h === 'joie' ? p('M50 65q7 9 14 0z', C.corail2) : h === 'oups' ? c(57, 67, 2.6, C.encre) : t('M51 65q6 5 12 0', C.encre, 2.6);
    return p('M34 54q0-20 22-20t23 20q0 21-22 22-23 0-23-22z', '#fbdcb7') + e(42, 60, 4.5, 3, C.rose) + e(72, 60, 4.5, 3, C.rose) + yeux + e(57.500, 58, 4.4, 3.4, C.encre) + e(56.500, 57, 1.4, 0.9, '#fff') + bouche;
  }
  function loupe(leve) { return leve ? t('M33 42q22-16 47-1', C.laiton2, 4) + c(66, 33, 9, C.laiton) + c(66, 33, 6, '#cfeff2') + t('M62 32q2-3 5-3', '#fff', 2) : ''; }
  function picot(h) {
    return svg(piquants() + c(47, 53, 32, '#7a4c40') +
      e(38, 94, 9, 4.5, '#e2b086') + e(62, 94, 9, 4.5, '#e2b086') + p('M32 70q0-10 24-10t24 10l-3 17q-3 6-21 6t-21-6z', C.corail) + p('M42 78h28v7q0 5-14 5t-14-5z', C.corail2) + c(56, 73, 2, C.laiton) +
      (h === 'joie' ? t('M34 73q-10-4-13-15M78 73q10-4 12-15', '#fbdcb7', 7) : h === 'ecoute' ? t('M78 73q12-6 5-17', '#fbdcb7', 7) + t('M34 74q-8 4-7 11', '#fbdcb7', 7) : t('M34 74q-8 4-7 11M78 74q8 4 7 11', '#fbdcb7', 7)) +
      visage(h) + c(37, 38, 5.500, '#fbdcb7') + c(37, 38, 2.6, C.rose) + c(77, 40, 5.500, '#fbdcb7') + c(77, 40, 2.6, C.rose) + loupe(true));
  }
  function tete(h) { return svg(piquants() + c(47, 53, 32, '#7a4c40') + visage(h) + c(37, 38, 5.500, '#fbdcb7') + c(77, 40, 5.500, '#fbdcb7') + loupe(true), '12 10 78 78'); }

  /* ───────── les animaux ───────── */
  I.souris = function () { return c(27, 30, 17, '#c9bdd6') + c(27, 30, 10, C.rose) + c(73, 30, 17, '#c9bdd6') + c(73, 30, 10, C.rose) + p('M50 26q28 0 28 28 0 26-28 32-28-6-28-32 0-28 28-28z', '#dcd2e6') + oeil(39, 53, 4.6) + oeil(61, 53, 4.6) + e(50, 66, 4, 3, C.corail) + t('M44 74q6 5 12 0', C.encre, 2.6) + t('M30 66l-14-3M30 71l-13 4M70 66l14-3M70 71l13 4', '#8d7f9b', 2); };
  I.ours = function () { return c(23, 27, 13, '#8f5a3c') + c(23, 27, 7, '#d59d74') + c(77, 27, 13, '#8f5a3c') + c(77, 27, 7, '#d59d74') + e(50, 54, 40, 37, '#a86d49') + e(50, 67, 20, 16, '#f0cfa8') + oeil(35, 48, 5) + oeil(65, 48, 5) + e(50, 60, 7, 5, C.encre) + t('M50 65v4M41 72q9 6 18 0', C.encre, 3); };
  function chat(ouvert) {
    return p('M10 84q0-10 10-10h60q10 0 10 10t-10 10H20q-10 0-10-10z', C.corail2) + e(54, 68, 34, 20, '#f2a65a') + t('M66 52q4 5 3 12M76 56q4 5 2 12M56 50q3 4 3 10', '#d07f36', 4) + t('M86 74q8-12-4-16', '#f2a65a', 8) +
      (ouvert ? g(p('M12 30l4-20 14 9h12l14-9 4 20q3 26-24 26T12 30z', '#f7b56c') + p('M17 17l1 9 7-5zM55 17l-1 9-7-5z', C.rose) + c(26, 36, 7, '#fff') + c(46, 36, 7, '#fff') + c(26, 36, 4, C.encre) + c(46, 36, 4, C.encre) + e(36, 45, 3, 2.2, C.corail2) + e(36, 51, 3.4, 3, C.corail2)) + t('M70 22l6-9M80 30l10-5M62 14l1-9', C.laiton, 4)
        : g(p('M10 52l4-18 14 8h12l14-8 4 18q3 25-24 25T10 52z', '#f7b56c') + p('M15 41l1 8 7-5zM53 41l-1 8-7-5z', C.rose) + dort(25, 58, 5) + dort(43, 58, 5) + e(34, 65, 3, 2.2, C.corail2) + t('M30 69q4 3 8 0', C.encre, 2.2)) + '<path d="M66 40h11l-11 11h11M82 20h8l-8 8h8" fill="none" stroke="#8fb4d8" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/>') + r(10, 80, 80, 13, 6.500, C.corail) + t('M18 86h64', C.rose, 3, ' stroke-dasharray="1 8"');
  }
  I.chatReveil = function () { return chat(true); };
  I.chatDort = function () { return chat(false); };
  I.tortue = function () { return e(30, 78, 8, 7, '#8fcb62') + e(62, 78, 8, 7, '#8fcb62') + p('M74 62q0-20 12-20t11 13q-1 12-19 17z', '#8fcb62') + oeil(87, 51, 3.4) + t('M87 60q4 1 6-2', C.encre, 2.2) + p('M10 72q0-40 34-40t36 40z', '#3f9d78') + p('M10 72h70q0 7-7 7H17q-7 0-7-7z', '#d9b36a') + p('M44 40l12 8-4 14H36l-4-14z', C.menthe) + t('M32 48l-14 4M56 48l13 6M36 62l-5 9M52 62l5 9', '#2d7e5e', 3); };
  I.lievre = function () { return p('M56 38Q40 8 50 5t18 28z', '#e8d3bd') + p('M58 34Q47 14 51 11t13 21z', C.rose) + p('M66 36Q64 4 74 6t2 32z', '#f5e4d1') + p('M12 66q6-24 34-20l22 2q8 20-8 28H30q-18 0-18-10z', '#f5e4d1') + c(72, 45, 16, '#f5e4d1') + c(11, 62, 7, '#fff') + oeil(77, 42, 3.8) + c(87, 47, 2.8, C.corail) + t('M80 53q4 1 6-1', C.encre, 2.2) + t('M30 74l-14 10M60 74l18 8', '#f5e4d1', 8) + t('M4 32h16M2 44h10M8 90h20', '#8fb4d8', 3.500); };
  function robe(x) { return c(38 + x, 17, 8, '#c9bdd6') + c(38 + x, 17, 4.500, C.rose) + c(62 + x, 17, 8, '#c9bdd6') + c(62 + x, 17, 4.500, C.rose) + c(50 + x, 26, 13, '#dcd2e6') + dort(45 + x, 26, 2.6) + dort(55 + x, 26, 2.6) + e(50 + x, 31, 2, 1.500, C.corail); }
  I.danseuse = function () { return t('M44 44Q26 34 34 14M56 44Q74 34 66 14', '#dcd2e6', 5) + p('M42 38h16l3 18H39z', C.corail) + p('M50 50q30 2 34 18-17 8-34 6-17 2-34-6 4-16 34-18z', C.rose) + p('M50 50q18 2 22 12-22 7-44 0 4-10 22-12z', '#fcd5cd') + t('M46 73v18M54 73q8 4 4 12', '#dcd2e6', 5) + p('M42 91h8v4h-8z', C.corail) + robe(0) + c(50, 13, 3, C.laiton); };

  /* ───────── les choses ───────── */
  I.ballon = function () { return p('M50 6q34 0 34 32 0 20-24 36H40Q16 58 16 38 16 6 50 6z', C.corail) + p('M50 6q14 0 14 32 0 20-8 36H44q-8-16-8-36Q36 6 50 6z', C.laiton) + t('M42 74l2 8M58 74l-2 8', C.bois2, 2.500) + r(40, 81, 20, 13, 3, C.bois) + t('M40 86h20', C.bois2, 2.500) + t('M90 64V38M83 46l7-9 7 9', C.menthe2, 5); };
  I.toboggan = function () { return t('M18 92V22M34 92V24M18 36h16M18 52h16M18 68h16M18 84h16', C.bois2, 5) + p('M14 22h22q8 0 12 16 8 36 44 42v12q-52-2-58-44-1-8-6-8H14z', C.corail) + t('M38 26q6 4 8 18 8 36 44 42', C.rose, 3.500) + t('M74 14v26M66 32l8 9 8-9', C.menthe2, 5); };
  I.maison = function () { return p('M66 18h11v18H66z', C.corail2) + p('M50 12L90 46H10z', C.corail) + r(20, 44, 60, 44, 4, C.papier) + r(42, 60, 17, 28, 3, C.bois) + c(55, 75, 1.8, C.laiton) + r(26, 54, 11, 12, 2, C.laiton3) + r(64, 54, 11, 12, 2, C.laiton3) + t('M8 89h84', C.menthe, 6); };
  I.chemin = function () { return p('M0 60q26-22 50-6t50-8v54H0z', C.menthe) + p('M36 100q-8-18 10-26t6-20h7q8 14-8 24t2 22z', C.papier) + p('M70 14l8 14h-5v16h-6V28h-5z', C.corail, ' transform="rotate(90 70 29)"') + r(64, 34, 5, 26, 2, C.bois2) + e(24, 26, 14, 7, '#fff') + e(34, 22, 9, 7, '#fff'); };
  I.soleil = function () { var s = '', i; for (i = 0; i < 12; i++) s += '<path d="M50 4l5 16H45z" fill="' + (i % 2 ? C.laiton : '#f79c45') + '" transform="rotate(' + i * 30 + ' 50 50)"/>'; return s + c(50, 50, 29, C.laiton3) + c(50, 50, 24, '#ffd05e') + oeil(41, 47, 3.500) + oeil(59, 47, 3.500) + t('M40 57q10 9 20 0', C.encre, 3) + e(35, 55, 4, 2.500, '#f79c45') + e(65, 55, 4, 2.500, '#f79c45'); };
  I.lune = function () { return c(50, 50, 45, '#3c4f8c') + p('M62 14A37 37 0 1 0 86 62 30 30 0 0 1 62 14z', '#f7e6b0') + dort(37, 52, 4) + t('M40 64q6 3 10-1', C.encre, 2.6) + c(74, 28, 2.6, '#fff') + c(82, 44, 1.8, '#fff') + c(64, 44, 1.8, '#fff'); };
  function face(f, y, b) { return c(50, 50, 42, f) + p('M50 8a42 42 0 0 1 0 84 48 48 0 0 0 0-84z', 'rgba(51,36,63,.08)') + y + b; }
  I.joyeux = function () { return face('#ffd05e', t('M28 44q6-8 12 0M60 44q6-8 12 0', C.encre, 4), p('M30 56h40q-3 20-20 20T30 56z', C.corail2) + p('M39 68q11-6 22 0-4 8-11 8t-11-8z', C.rose)); };
  I.triste = function () { return face('#8fb9ec', oeil(35, 46, 5) + oeil(65, 46, 5) + t('M26 36l12-5M74 36l-12-5', C.encre, 3.500), t('M36 70q14-12 28 0', C.encre, 4) + p('M70 54q6 9 0 12-6-3 0-12z', '#e8f5ff')); };
  I.calme = function () { return face('#8fd8b9', dort(35, 46, 7) + dort(65, 46, 7), t('M38 64q12 7 24 0', C.encre, 4) + e(26, 58, 5, 3, C.rose) + e(74, 58, 5, 3, C.rose)); };
  I.mystere = function () { return face('#b79bec', oeil(35, 48, 5) + oeil(65, 48, 5) + t('M27 38h14M59 34q8-4 14 2', C.encre, 3.500), t('M40 68q12 3 20-5', C.encre, 4) + p('M80 6l3 8 8 3-8 3-3 8-3-8-8-3 8-3z', C.laiton)); };
  I.oreille = function () { return p('M30 48Q28 12 56 12t26 34q-1 14-13 22-8 6-9 14-2 10-14 8-9-2-8-13', '#fbdcb7') + t('M42 44q0-18 14-18t13 18q-1 8-8 12-9 6-9 14', '#d59d74', 5) + t('M14 34q-8 14 0 28M24 38q-5 10 0 20', C.laiton, 4.500); };
  I.oeil = function () { return p('M6 50q18-28 44-28t44 28q-18 28-44 28T6 50z', '#fff') + t('M6 50q18-28 44-28t44 28q-18 28-44 28T6 50z', C.encre, 5) + c(50, 50, 15, C.menthe2) + c(50, 50, 7, C.encre) + c(55, 45, 3.500, '#fff'); };
  function bulle(x, y, k, f) { return c(x, y, k, f) + p('M' + (x - k * 0.55) + ' ' + (y - k * 0.2) + 'q' + k * 0.12 + ' ' + (-k * 0.42) + ' ' + k * 0.55 + ' ' + (-k * 0.45), 'none', ' stroke="#fff" stroke-width="' + k * 0.2 + '" stroke-linecap="round" opacity=".8"'); }
  function ruban(d) { return p('M4 20q6-4 12 0t12 0 12 0 12 0 12 0 12 0 12 0 8 0v62q-6 4-12 0t-12 0-12 0-12 0-12 0-12 0-12 0-8 0z', C.papier) + t('M10 29h80M10 74h80', '#dcc190', 3, ' stroke-dasharray="1 8"') + d; }
  I.aPareil = function () { return [0, 1].map(function (i) { var y = 8 + i * 44; return r(8, y, 84, 40, 7, C.bois) + r(14, y + 6, 72, 28, 5, C.bois3) + c(50, y + 20, 11, i ? '#f0705f' : '#f0705f') + bulle(50, y + 20, 11, '#f0705f'); }).join(''); };
  I.aBulles = function () { return ruban(bulle(22, 58, 9, '#f0705f') + bulle(42, 48, 9, '#f8cf4a') + bulle(62, 40, 9, '#45c1ae') + bulle(80, 55, 9, '#6aa9f0')); };
  I.aAtelier = function () { return ruban(bulle(20, 60, 8, '#f0705f') + bulle(36, 44, 8, '#45c1ae') + bulle(52, 54, 8, '#f8cf4a')) + g(p('M0 0h12v44H0z', C.corail) + p('M0 44h12L6 58z', C.papier) + p('M3.500 52h5L6 58z', C.encre) + r(0, -8, 12, 9, 3, C.rose), ' transform="translate(88 14) rotate(28)"'); };
  I.aAigu = function () { return g(I.ours(), ' transform="translate(0 38) scale(.62)"') + g(I.souris(), ' transform="translate(56 4) scale(.42)"') + t('M80 88V58M73 66l7-9 7 9', C.laiton2, 4.500); };
  I.aVite = function () { return g(I.lievre(), ' transform="translate(26 0) scale(.72)"') + g(I.tortue(), ' transform="translate(0 44) scale(.56)"'); };
  I.aMonte = function () { return g(I.ballon(), ' transform="translate(38 0) scale(.62)"') + g(I.toboggan(), ' transform="translate(0 36) scale(.62)"'); };
  // la série la plus difficile : les intervalles (on compte les notes), puis une image par activité
  [2, 3, 4, 5, 8].forEach(function (n) { I['i' + n] = function () { var s = '', k, q = Math.min(17, 74 / (n - 1)); for (k = 0; k < n; k++) s += c(50 + (k - (n - 1) / 2) * q * 1.05, 50 - (k - (n - 1) / 2) * q * 0.95, k && k < n - 1 ? Math.min(6, q * 0.42) : 10, k && k < n - 1 ? '#cbb9c6' : k ? '#6aa9f0' : '#f0705f'); return s; }; });
  I.aIntervalles = function () { return I.i5(); };
  I.aAccords = function () { return c(50, 74, 17, '#f0705f') + c(50, 49, 17, '#f8cf4a') + c(50, 24, 17, '#45c1ae') + t('M22 20q-9 30 0 60M78 20q9 30 0 60', C.laiton2, 4.5); };
  I.aBatir = function () { return c(50, 76, 16, '#f0705f') + c(50, 24, 16, '#45c1ae') + c(50, 50, 13, '#fff', ' stroke="' + C.laiton2 + '" stroke-width="4" stroke-dasharray="7 5"'); };
  I.aDemiton = function () { return [16, 39, 84].map(function (x, i) { return c(x, 34, 10, ['#f0705f', '#f79c45', '#45c1ae'][i]) + c(x, 74, 10, ['#f0705f', '#f79c45', '#45c1ae'][i]); }).join('') + c(62, 34, 10, '#6aa9f0') + c(62, 65, 10, '#8767c4') + t('M62 84v8m-4-4 4 4 4-4', C.encre, 3); };
  I.aEnvers = function () { return [[20, 62], [40, 48], [60, 34], [80, 48]].map(function (x, i) { return c(x[0], x[1] + 12, 9, ['#f0705f', '#f79c45', '#f8cf4a', '#45c1ae'][i]); }).join('') + t('M84 22H22m12-11L20 22l14 11', C.corail2, 5.5); };
  I.aTranspose = function () { return [[14, 84], [32, 70], [50, 78]].map(function (x) { return c(x[0], x[1], 8.5, '#f0705f'); }).join('') + [[50, 38], [68, 24], [86, 32]].map(function (x) { return c(x[0], x[1], 8.5, '#6aa9f0'); }).join('') + t('M20 58q2-26 18-30m-10-6 11 6-7 10', C.encre, 4); };
  I.aDictee = function () { return r(10, 34, 66, 50, 6, C.papier, ' stroke="' + C.laiton2 + '" stroke-width="3"') + c(24, 66, 7, '#f0705f') + c(41, 56, 7, '#f8cf4a') + c(58, 47, 7, '#45c1ae') + p('M58 74 84 22l10 5-26 52-11 6z', C.laiton) + p('M58 74l10 5-11 6z', C.encre) + t('M84 22l10 5', C.corail2, 5); };
  I.aEcho = function () { return [['#f0705f', 80], ['#f79c45', 70], ['#f8cf4a', 60], ['#45c1ae', 49], ['#6aa9f0', 39]].map(function (x, i) { return r(9 + i * 17, 88 - x[1], 14, x[1] - 8, 5, x[0]); }).join('') + r(5, 78, 90, 15, 5, C.laiton) + [0, 1, 2, 3, 4].map(function (i) { return c(16 + i * 17, 85.500, 2.6, C.laiton2); }).join(''); };
  I.aIntrus = function () { return ruban(bulle(22, 52, 9, '#45c1ae') + bulle(42, 52, 9, '#45c1ae') + bulle(80, 52, 9, '#45c1ae')) + c(61, 38, 14, '#cfeff2') + bulle(61, 38, 9, '#f0705f') + c(61, 38, 14, 'none', ' stroke="' + C.laiton2 + '" stroke-width="4.500"') + t('M71 48l13 15', C.laiton2, 7); };
  I.aReponse = function () { return p('M8 12h50q8 0 8 8v20q0 8-8 8H28L16 58V48H8q-6 0-6-8V20q0-8 6-8z', C.corail) + p('M46 44h46q6 0 6 8v22q0 8-6 8h-4v11L76 82H46q-8 0-8-8V52q0-8 8-8z', C.menthe) + bulle(16, 34, 6, '#fff') + bulle(32, 28, 6, '#fff') + bulle(49, 22, 6, '#fff') + bulle(53, 58, 6, '#fff') + bulle(68, 63, 6, '#fff') + bulle(84, 70, 6, '#fff'); };
  I.aHumeur = function () { return g(I.lune(), ' transform="translate(34 34) scale(.64)"') + g(I.soleil(), ' transform="translate(0 0) scale(.64)"'); };
  function carteAB(l, f) { return r(0, 0, 44, 56, 8, f) + '<text x="22" y="41" text-anchor="middle" font-size="36" font-weight="800" fill="#fff" font-family="\'Baloo 2\',sans-serif">' + l + '</text>'; }
  I.aForme = function () { return g(carteAB('A', C.corail2), ' transform="translate(6 16) rotate(-7)"') + g(carteAB('B', C.menthe2), ' transform="translate(50 26) rotate(7)"'); };
  I.aBasse = function () { return g(I.ours(), ' transform="translate(0 0) scale(.66)"') + p('M78 30q10 0 10 10 0 7-3 11 9 5 9 18 0 20-17 20T60 69q0-13 9-18-3-4-3-11 0-10 12-10z', C.bois) + r(74, 6, 6, 58, 2, C.bois2) + t('M77 20v58', C.laiton3, 1.8) + r(70, 76, 14, 4, 2, C.bois2) + t('M58 58l40-6', C.laiton, 3); };
  // les réglages de l'atelier
  I.boite = function () { return p('M16 44l8-26h52l8 26z', C.corail2) + p('M24 40l5-17h42l5 17z', C.corail) + r(10, 42, 80, 44, 7, C.bois) + r(20, 52, 60, 24, 4, C.nuit) + r(26, 58, 48, 11, 5, C.laiton) + [32, 42, 52, 62, 69].map(function (x, i) { return c(x, i % 2 ? 61 : 65, 1.8, C.laiton2); }).join('') + t('M90 62h5v-12', C.laiton2, 5) + c(95, 49, 4, C.corail); };
  I.flute = function () { return g(r(-6, 0, 12, 96, 6, '#e9d8bd') + r(-7, 16, 14, 6, 2, C.laiton) + r(-7, 80, 14, 6, 2, C.laiton) + [32, 42, 52, 62, 72].map(function (y) { return c(0, y, 2.8, C.encre); }).join('') + r(-3, 7, 6, 4, 2, C.encre), ' transform="translate(84 14) rotate(45)"'); };
  I.xylo = function () { return t('M10 34L90 44M10 80L90 66', C.bois2, 6) + [['#f0705f', 24, 90], ['#f8cf4a', 28, 84], ['#8fcb62', 32, 79], ['#6aa9f0', 36, 74], ['#b48af0', 40, 69]].map(function (x, i) { return r(12 + i * 16, x[1], 12, x[2] - x[1], 4, x[0]); }).join('') + t('M50 6l18 26', C.bois, 4) + c(69, 34, 6, C.corail2); };
  I.guitare = function () { return g(p('M0 40q14 0 14 13 0 6-3 9 8 5 8 16 0 18-19 18T-19 78q0-11 8-16-3-3-3-9 0-13 14-13z', '#d98a4a') + c(0, 66, 7, C.encre) + r(-3.500, 0, 7, 58, 2, C.bois2) + r(-6, -9, 12, 13, 3, C.encre) + t('M0 0v80', C.laiton3, 1.8) + r(-8, 79, 16, 4, 2, C.bois2), ' transform="translate(77 13) rotate(38) scale(.86)"'); };
  I.accordeon = function () { return r(6, 24, 22, 54, 6, C.corail2) + r(72, 24, 22, 54, 6, C.corail2) + p('M28 28l7 5 7-5 8 5 8-5 7 5 7-5v46l-7-5-7 5-8-5-8 5-7-5-7 5z', C.papier) + t('M35 33v36M42 28v46M50 33v36M58 28v46M65 33v36', C.laiton2, 2.500) + [34, 44, 54, 64].map(function (y) { return c(17, y + 2, 3.2, '#fff') + r(78, y - 1, 12, 6, 2, '#fff'); }).join(''); };
  I.chatMarche = function () { return p('M22 48h42q10 0 10 14v6H18q-4-14 4-20z', '#f2a65a') + t('M20 52Q4 46 10 26', '#f2a65a', 7) + t('M28 66v20M40 66v20M58 66v20M69 66v20', '#f2a65a', 8) + p('M60 24l3-12 9 7h8l9-7 3 12q2 24-16 24T60 24z', '#f7b56c') + oeil(70, 32, 3.2) + oeil(82, 32, 3.2) + e(76, 38, 2.4, 1.8, C.corail2) + t('M36 50v8M46 49v8', '#d07f36', 4); };
  I.rien = function () { return c(50, 50, 38, 'none', ' stroke="' + C.gris + '" stroke-width="7"') + t('M24 76L76 24', C.gris, 7); };
  I.bourdon = function () { return e(38, 34, 20, 12, '#e4f3fa', ' transform="rotate(-24 38 34)"') + e(60, 32, 18, 11, '#e4f3fa', ' transform="rotate(20 60 32)"') + e(48, 60, 34, 24, '#ffd05e') + p('M36 38h11v44H36zM56 38h11v43H56z', C.encre) + c(78, 56, 13, C.encre) + c(82, 53, 3.4, '#fff') + t('M80 44l6-10', C.encre, 3); };
  I.pompe = function () { return [[14, 68, 11, C.corail], [38, 42, 8, C.laiton], [62, 68, 11, C.corail], [86, 42, 8, C.laiton]].map(function (x) { return bulle(x[0], x[1], x[2], x[3]); }).join('') + t('M20 56q8-16 12-14M44 40q10 4 13 18M68 56q8-16 12-14', C.gris, 3); };
  I.arpege = function () { return t('M10 78L32 54 54 30 78 54 92 68', C.gris, 3) + bulle(12, 76, 9, C.corail) + bulle(33, 53, 9, C.laiton) + bulle(55, 29, 9, C.menthe) + bulle(78, 54, 9, C.laiton); };
  I.cadeau = function () { return r(18, 12, 64, 78, 7, C.corail) + r(24, 18, 52, 66, 5, C.papier) + p('M50 30l6 13 14 2-10 10 2 14-12-7-12 7 2-14-10-10 14-2z', C.laiton); };

  /* ───────── les huit pièces : l'icône (carré de 100) et la place dans la boîte ───────── */
  function dents(n, R, w, h, f) { var s = '', i; for (i = 0; i < n; i++) s += '<rect x="' + (50 - w / 2) + '" y="' + (50 - R - h) + '" width="' + w + '" height="' + (h + 4) + '" rx="2" fill="' + f + '" transform="rotate(' + (i * 360 / n) + ' 50 50)"/>'; return s; }
  I.roue = function () { return dents(12, 34, 11, 11, C.laiton2) + c(50, 50, 36, C.laiton) + c(50, 50, 27, C.laiton2) + c(50, 50, 24, C.laiton3) + t('M50 30v40M30 50h40', C.laiton2, 6) + c(50, 50, 9, C.laiton2) + c(50, 50, 4, C.encre); };
  I.ressort = function () { return c(50, 50, 44, C.laiton2) + c(50, 50, 38, C.nuit) + t('M50 50q6-8 12 0t-10 14-22-8 10-26 32 2-2 38-44 4-4-52', C.laiton3, 5) + c(50, 50, 5, C.laiton); };
  I.cylindre = function () { var s = r(4, 26, 92, 48, 12, C.laiton2) + r(9, 26, 82, 48, 9, C.laiton) + r(9, 30, 82, 9, 4.500, C.laiton3), i; for (i = 0; i < 17; i++) s += c(16 + (i * 29) % 70, 44 + (i * 11) % 27, 2.500, C.bois2); return s + r(0, 43, 7, 14, 3, C.bois2) + r(93, 43, 7, 14, 3, C.bois2); };
  I.peigne = function () { var s = '', i; for (i = 0; i < 9; i++) s += r(8 + i * 9.600, 14 + i * 4.500, 7, 62 - i * 4.500, 2.500, i % 2 ? '#a9bac7' : '#c3d0da'); return s + r(4, 66, 92, 20, 5, '#7d92a2') + c(20, 76, 4, C.encre) + c(80, 76, 4, C.encre); };
  I.manivelle = function () { return t('M14 74h34V32h30', C.laiton2, 10) + t('M14 74h34V32h30', C.laiton, 5) + r(70, 20, 20, 24, 9, C.corail) + r(6, 64, 14, 20, 4, C.bois2); };
  I.miroir = function () { return e(50, 50, 40, 45, C.laiton2) + e(50, 50, 36, 41, C.laiton) + e(50, 50, 30, 35, '#bfe6ea') + p('M34 62L58 22q10 3 14 12L46 80q-9-6-12-18z', '#e6f8f8') + c(50, 6, 5, C.corail); };
  I.clochettes = function () { function k(x, y, s) { return g(p('M-15 14q4-6 4-16 0-13 11-13t11 13q0 10 4 16z', C.laiton) + p('M-7 4q0-14 7-14', 'none', ' stroke="' + C.laiton3 + '" stroke-width="3.500" stroke-linecap="round"') + r(-17, 13, 34, 5, 2.500, C.laiton2) + c(0, 21, 4, C.bois2), ' transform="translate(' + x + ' ' + y + ') scale(' + s + ')"'); } return t('M10 16q40 22 80 0', C.corail, 4) + k(28, 48, 1.15) + k(72, 48, 1.15) + k(50, 66, 1.150); };

  /* ───────── la boîte à musique entière ───────── */
  function place(nom, x, y, w, h, la) {     // une pièce à sa place, ou son creux en pointillés
    return la ? '<svg class="pc pc-' + nom + '" x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" viewBox="0 0 100 100" overflow="visible"><g class="mob">' + I[nom]() + '</g></svg>' :
      '<rect class="creux" x="' + (x + 3) + '" y="' + (y + 3) + '" width="' + (w - 6) + '" height="' + (h - 6) + '" rx="' + Math.min(w, h) / 2.4 + '"/>';
  }
  function boite(a) {
    a = a || {};
    var i, pic = '', lam = '';
    for (i = 0; i < 46; i++) pic += c(6 + (i * 53) % 168, 6 + (i * 17) % 33, 1.900, C.bois2);
    for (i = 0; i < 18; i++) lam += r(i * 10, 4 + i * 0.7, 7.500, 22 - i * 0.7, 2, i % 2 ? '#c8d3db' : '#eef3f6');
    var fond = e(200, 318, 178, 14, 'rgba(20,30,40,.28)') +
      // le couvercle ouvert
      p('M52 172L78 26q2-12 14-12h216q12 0 14 12l26 146z', C.bois2) + p('M64 168L88 32q1-7 8-7h208q7 0 8 7l24 136z', C.corail2) + p('M76 168L98 40q1-6 7-6h190q6 0 7 6l22 128z', C.corail) +
      [0, 1, 2, 3, 4, 5, 6].map(function (k) { return t('M' + (104 + k * 32) + ' 36L' + (84 + k * 38.600) + ' 168', 'rgba(255,255,255,.1)', 3); }).join('') +
      (a.miroir ? '<svg class="pc pc-miroir" x="128" y="36" width="144" height="104" viewBox="0 0 100 100" preserveAspectRatio="none"><g class="mob">' + I.miroir() + '</g></svg>' : '<ellipse class="creux" cx="200" cy="88" rx="66" ry="46"/>') +
      // les clochettes, sous le haut du couvercle
      (a.clochettes ? '<svg class="pc pc-clochettes" x="86" y="26" width="44" height="44" viewBox="0 0 100 100"><g class="mob">' + I.clochettes() + '</g></svg><svg class="pc pc-clochettes" x="270" y="26" width="44" height="44" viewBox="0 0 100 100"><g class="mob">' + I.clochettes() + '</g></svg>' : a.sansCloches ? '' : '<rect class="creux" x="90" y="34" width="36" height="28" rx="12"/><rect class="creux" x="274" y="34" width="36" height="28" rx="12"/>');
    var corps = r(28, 158, 344, 26, 8, C.bois3) + r(36, 178, 328, 128, 12, C.bois) + p('M36 290h328v6q0 12-12 12H48q-12 0-12-12z', C.bois2) + r(28, 298, 40, 18, 7, C.bois2) + r(332, 298, 40, 18, 7, C.bois2) +
      t('M48 190h304', C.laiton, 2.500, ' stroke-dasharray="2 9"') +
      r(54, 198, 292, 88, 14, C.laiton) + r(60, 204, 280, 76, 10, C.nuit) + r(60, 204, 280, 18, 9, 'rgba(0,0,0,.18)');
    var meca = place('roue', 62, 212, 58, 58, a.roue) + place('ressort', 282, 212, 56, 56, a.ressort) +
      (a.cylindre ? '<svg class="pc pc-cylindre" x="122" y="210" width="156" height="36" viewBox="0 0 180 42" preserveAspectRatio="none">' + r(0, 0, 180, 42, 8, C.laiton) + r(0, 3, 180, 8, 4, C.laiton3) + '<g class="picots">' + pic + g(pic, ' transform="translate(0 42)"') + '</g></svg>' : '<rect class="creux" x="124" y="212" width="152" height="32" rx="9"/>') +
      (a.peigne ? '<svg class="pc pc-peigne" x="122" y="248" width="156" height="28" viewBox="0 0 180 34" preserveAspectRatio="none">' + lam + r(0, 24, 180, 10, 3, '#9fb0bd') + '</svg>' : '<rect class="creux" x="124" y="250" width="152" height="24" rx="6"/>');
    var haut = e(200, 160, 40, 8, C.laiton2) + e(200, 157, 36, 7, C.laiton) + (a.danseuse ? '<svg class="pc pc-danseuse" x="155" y="70" width="90" height="90" viewBox="0 0 100 100" overflow="visible"><g class="mob">' + I.danseuse() + '</g></svg>' : '<rect class="creux" x="178" y="84" width="44" height="68" rx="20"/>');
    var man = r(362, 232, 12, 22, 3, C.bois2) + (a.manivelle ? '<svg class="pc pc-manivelle" x="366" y="196" width="34" height="94" viewBox="0 0 34 94" overflow="visible"><g class="mob">' + t('M4 47h12', C.laiton2, 9) + t('M16 47V14', C.laiton2, 9) + t('M16 47V14', C.laiton, 4) + r(12, 4, 22, 15, 7, C.corail) + '</g></svg>' : '<rect class="creux" x="374" y="206" width="22" height="46" rx="9"/>');
    return svg(fond + corps + meca + haut + man, '0 0 400 340');
  }

  function un(nom) { return I[nom] ? svg(I[nom]()) : ''; }
  racine.Dessins = { C: C, I: I, un: un, picot: picot, tete: tete, boite: boite, bulle: bulle, svg: svg, COULEURS: ['#f0705f', '#f79c45', '#f8cf4a', '#6fcaa6', '#6aa9f0', '#b48af0'] };
})(typeof window !== 'undefined' ? window : this);
