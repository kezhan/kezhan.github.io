// Le labo des couleurs : le modèle des couleurs, partagé par le jeu (navigateur) et par verifier.js (node).
// Peinture : chaque pigment a un spectre de réflexion (31 bandes de 400 à 700 nm). On mélange à la manière de
// Kubelka-Munk (on moyenne l'absorption K/S, pas les couleurs), puis on convertit le spectre obtenu en sRVB.
// C'est ce qui fait qu'un bleu et un jaune donnent un vert, et pas un gris.
// Lumière : on additionne simplement les intensités linéaires des trois projecteurs.
(function (racine) {
  'use strict';
  var N = 31, L0 = 400, PAS = 10;
  function sig(x, c, l) { return 1 / (1 + Math.exp(-(x - c) / l)); }
  function gau(x, c, l) { return Math.exp(-0.5 * (x - c) * (x - c) / (l * l)); }
  function spectre(f) { var s = []; for (var i = 0; i < N; i++) s.push(Math.min(0.97, Math.max(0.02, f(L0 + i * PAS)))); return s; }

  // force : le pouvoir colorant d'une goutte (le noir est violent, le blanc est doux, comme en vrai)
  var PIGMENTS = {
    rouge: { nom: 'rouge', motif: 'pois', force: 1, r: spectre(function (x) { return 0.04 + 0.86 * sig(x, 594, 13) + 0.13 * gau(x, 425, 34); }) },
    jaune: { nom: 'jaune', motif: 'rayures', force: 2.2, r: spectre(function (x) { return 0.05 + 0.87 * sig(x, 503, 8); }) },
    bleu:  { nom: 'bleu', motif: 'vagues', force: 0.8, r: spectre(function (x) { return 0.035 + 0.62 * gau(x, 452, x < 452 ? 40 : 58) + 0.25 * sig(x, 665, 12); }) },
    blanc: { nom: 'blanc', motif: 'uni', force: 3.5, r: spectre(function () { return 0.95; }) },
    noir:  { nom: 'noir', motif: 'croix', force: 0.12, r: spectre(function () { return 0.025; }) }
  };
  var ORDRE = ['rouge', 'jaune', 'bleu', 'blanc', 'noir'];
  ORDRE.forEach(function (k) {
    PIGMENTS[k].ks = PIGMENTS[k].r.map(function (R) { return (1 - R) * (1 - R) / (2 * R); });
  });

  // Fonctions colorimétriques de l'observateur standard (approximation analytique de Wyman, Sloan et Shirley, 2013)
  function g2(x, m, s1, s2) { var t = (x - m) / (x < m ? s1 : s2); return Math.exp(-0.5 * t * t); }
  var CMF = [], BLANC = [0, 0, 0];
  for (var i = 0; i < N; i++) {
    var l = L0 + i * PAS;
    var c = [1.056 * g2(l, 599.8, 37.9, 31.0) + 0.362 * g2(l, 442.0, 16.0, 26.7) - 0.065 * g2(l, 501.1, 20.4, 26.2),
             0.821 * g2(l, 568.8, 46.9, 40.5) + 0.286 * g2(l, 530.9, 16.3, 31.1),
             1.217 * g2(l, 437.0, 11.8, 36.0) + 0.681 * g2(l, 459.0, 26.0, 13.8)];
    CMF.push(c); BLANC[0] += c[0]; BLANC[1] += c[1]; BLANC[2] += c[2];
  }
  var D65 = [0.9505, 1, 1.089];

  function gamma(v) { v = Math.min(1, Math.max(0, v)); return v <= 0.0031308 ? 12.92 * v : 1.055 * Math.pow(v, 1 / 2.4) - 0.055; }
  function lineaire(v) { v /= 255; return v <= 0.04045 ? v / 12.92 : Math.pow((v + 0.055) / 1.055, 2.4); }

  // recette : { rouge: 2, jaune: 1 } (les quantités peuvent être fractionnaires, pour animer un mélange) -> [r, v, b] de 0 à 255
  function peinture(recette) {
    var tot = 0, k, i, ks = [];
    for (i = 0; i < N; i++) ks.push(0);
    for (k in recette) {
      if (!recette[k] || !PIGMENTS[k]) continue;
      var p = recette[k] * PIGMENTS[k].force; tot += p;
      for (i = 0; i < N; i++) ks[i] += p * PIGMENTS[k].ks[i];
    }
    if (!tot) return [244, 240, 232];
    var X = 0, Y = 0, Z = 0;
    for (i = 0; i < N; i++) {
      var q = ks[i] / tot, R = 1 + q - Math.sqrt(q * q + 2 * q);
      X += R * CMF[i][0]; Y += R * CMF[i][1]; Z += R * CMF[i][2];
    }
    X *= D65[0] / BLANC[0]; Y *= D65[1] / BLANC[1]; Z *= D65[2] / BLANC[2];
    var rl = 3.2406 * X - 1.5372 * Y - 0.4986 * Z, vl = -0.9689 * X + 1.8758 * Y + 0.0415 * Z, bl = 0.0557 * X - 0.2040 * Y + 1.0570 * Z;
    // une couleur hors du gamut est ramenée vers son gris plutôt que coupée (la teinte ne tourne pas)
    var mn = Math.min(rl, vl, bl);
    if (mn < 0) { var t = Y / (Y - mn); rl = Y + (rl - Y) * t; vl = Y + (vl - Y) * t; bl = Y + (bl - Y) * t; }
    return [Math.round(255 * gamma(rl)), Math.round(255 * gamma(vl)), Math.round(255 * gamma(bl))];
  }

  // niveaux des projecteurs : 0 éteint, 1 à moitié, 2 à fond
  var NIVEAU = [0, 0.24, 1];
  // n peut être fractionnaire (un projecteur qui s'allume doucement) : valeur sRVB de 0 à 255
  function intensite(n) { n = Math.min(2, Math.max(0, n || 0)); return Math.round(255 * gamma(n <= 1 ? NIVEAU[1] * n : NIVEAU[1] + (n - 1) * (1 - NIVEAU[1]))); }
  function lumiere(e) { return [intensite(e.r), intensite(e.v), intensite(e.b)]; }

  function oklab(c) {
    var r = lineaire(c[0]), g = lineaire(c[1]), b = lineaire(c[2]);
    var l = Math.cbrt(0.4122214708 * r + 0.5363325363 * g + 0.0514459929 * b),
        m = Math.cbrt(0.2119034982 * r + 0.6806995451 * g + 0.1073969566 * b),
        s = Math.cbrt(0.0883024619 * r + 0.2817188376 * g + 0.6299787005 * b);
    return [0.2104542553 * l + 0.7936177850 * m - 0.0040720468 * s,
            1.9779984951 * l - 2.4285922050 * m + 0.4505937099 * s,
            0.0259040371 * l + 0.7827717662 * m - 0.8086757660 * s];
  }
  // écart entre deux couleurs : 0 identiques, environ 2 à peine visible, 100 du noir au blanc
  function ecart(a, b) { var p = oklab(a), q = oklab(b); return 100 * Math.sqrt((p[0] - q[0]) * (p[0] - q[0]) + (p[1] - q[1]) * (p[1] - q[1]) + (p[2] - q[2]) * (p[2] - q[2])); }

  // Le nom d'une couleur, pour ne jamais dépendre de la couleur seule (enfants daltoniens)
  function nom(c) {
    var o = oklab(c), L = o[0], C = Math.sqrt(o[1] * o[1] + o[2] * o[2]), h = Math.atan2(o[2], o[1]) * 180 / Math.PI;
    if (h < 0) h += 360;
    if (C < 0.035) return L > 0.9 ? 'blanc' : L < 0.34 ? 'noir' : L > 0.72 ? 'gris clair' : L < 0.48 ? 'gris foncé' : 'gris';
    if (L < 0.2) return 'noir';
    var base;
    if (h < 12 || h >= 335) base = 'rose';
    else if (h < 40) base = 'rouge';
    else if (h < 75) base = 'orange';
    else if (h < 112) base = 'jaune';
    else if (h < 172) base = 'vert';
    else if (h < 215) base = 'turquoise';
    else if (h < 285) base = 'bleu';
    else base = 'violet';
    if (base === 'rouge' && L > 0.7) base = h < 28 ? 'rose' : 'orange';
    if (base === 'rose' && L < 0.57) base = (h >= 348 || h < 12) ? 'rouge' : 'violet';   // un rose sombre (rouge et noir) est un rouge, pas un rose
    if (base === 'rouge' && C < 0.085) return L > 0.75 ? 'beige' : 'marron';
    if (base === 'orange' || base === 'jaune') {
      if (L > 0.84 && C < 0.09) return 'beige';
      if (L < 0.7 || C < 0.075) return h < 93 ? 'marron' : 'kaki';
    }
    var clair = { rouge: 0.99, orange: 0.82, jaune: 0.99, vert: 0.78, turquoise: 0.82, bleu: 0.7, violet: 0.66, rose: 0.84 }[base];
    var fonce = { rouge: 0.4, orange: 0, jaune: 0, vert: 0.45, turquoise: 0.45, bleu: 0.48, violet: 0.4, rose: 0 }[base];
    return base + (L > clair ? ' clair' : L < fonce ? ' foncé' : '');
  }

  var NOMS_LUMIERE = { '000': 'noir', '200': 'rouge', '020': 'vert', '002': 'bleu', '220': 'jaune', '022': 'cyan', '202': 'magenta', '222': 'blanc', '210': 'orange' };
  function nomLumiere(e) { return NOMS_LUMIERE['' + (e.r | 0) + (e.v | 0) + (e.b | 0)] || nom(lumiere(e)); }

  function hex(c) { return '#' + c.map(function (v) { return (v < 16 ? '0' : '') + v.toString(16); }).join(''); }
  function clair(c) { return 0.2126 * lineaire(c[0]) + 0.7152 * lineaire(c[1]) + 0.0722 * lineaire(c[2]) > 0.36; }

  var api = { PIGMENTS: PIGMENTS, ORDRE: ORDRE, peinture: peinture, lumiere: lumiere, intensite: intensite, ecart: ecart, nom: nom, nomLumiere: nomLumiere, hex: hex, clair: clair, oklab: oklab };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Couleurs = api;
})(typeof self !== 'undefined' ? self : this);
