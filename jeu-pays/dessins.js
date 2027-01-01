/* Les dessins de « Drapeaux jumeaux ». Une seule main : trait d'encre, formes pleines, lumière en haut à gauche. Une icône tient dans un cercle de rayon 32 autour de (0, 0).
 * Les drapeaux viennent de drapeaux.js (proportions et teintes officielles) : ici on les pose, on ne les redessine pas. */
(function (R) {
  'use strict';
  var F = R.Drapeaux || (typeof require !== 'undefined' && require('./drapeaux.js')), D = {}, E = '#1d2440';
  var n = D.n = function (x) { return Math.round(x * 10) / 10; };
  function s(w) { return ' stroke="' + E + '" stroke-width="' + (w || 2.4) + '" stroke-linejoin="round" stroke-linecap="round"'; }
  D.p = function (d, f, w, plus) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (w === 0 ? '' : s(w)) + (plus || '') + '/>'; };
  D.r = function (x, y, l, h, rx, f, w, plus) { return '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(Math.max(0, l)) + '" height="' + n(Math.max(0, h)) + '" rx="' + (rx || 0) + '" fill="' + f + '"' + (w === 0 ? '' : s(w)) + (plus || '') + '/>'; };
  D.c = function (x, y, r, f, w, plus) { return '<circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + f + '"' + (w === 0 ? '' : s(w)) + (plus || '') + '/>'; };
  D.t = function (x, y, h, txt, f, plus) { return '<text x="' + n(x) + '" y="' + n(y) + '" font-size="' + h + '" text-anchor="middle" fill="' + (f || E) + '"' + (plus || '') + '>' + String(txt).replace(/&/g, '&amp;').replace(/</g, '&lt;') + '</text>'; };
  D.a = function (x, y, d, k, plus) { return '<g transform="translate(' + n(x) + ' ' + n(y) + ')' + (k && k !== 1 ? ' scale(' + k + ')' : '') + '"' + (plus || '') + '>' + d + '</g>'; };
  // un texte sur plusieurs lignes, coupé aux espaces ; l : lettres par ligne
  // dans une autre langue, on mesure et on coupe la phrase traduite, marquée de sa langue (D.lg) pour que personne ne la retraduise
  D.dans = function (t) { return typeof window !== 'undefined' && window.Langues && Langues.active ? Langues.t(String(t)) : String(t); };
  D.lg = function () { return typeof window !== 'undefined' && window.Langues && Langues.active ? ' lang="' + Langues.langue + '"' : ''; };
  D.lignes = function (t, l) { var r = [''], m = D.dans(t).split(' '); m.forEach(function (x) { var k = r.length - 1; if (r[k] && (r[k] + ' ' + x).length > l) r.push(x); else r[k] += (r[k] ? ' ' : '') + x; }); return r; };
  D.bloc = function (x, y, h, t, l, f, plus) { var a = D.lignes(t, l); return a.map(function (u, i) { return D.t(x, y + (i - (a.length - 1) / 2) * h * 1.12 + h * 0.35, h, u, f, (plus || '') + D.lg()); }).join(''); };

  /* ---------- les drapeaux ---------- */
  D.ratio = function (k) { var v = F[k][0].split(' '); return v[2] / v[3]; };
  // le tissu : un drapeau de hauteur h, coin en haut à gauche à (0, 0) ; brut : sans ombre, pour comparer les couleurs
  D.drapeau = function (k, h, brut) {
    var l = h * D.ratio(k); return '<svg x="0" y="0" width="' + n(l) + '" height="' + n(h) + '" viewBox="' + F[k][0] + '" preserveAspectRatio="none">' + F[k][1] + '</svg>' + (brut ? '' : '<rect width="' + n(l) + '" height="' + n(h) + '" fill="url(#gTissu)"/>') + '<rect width="' + n(l) + '" height="' + n(h) + '" fill="none" stroke="' + E + '" stroke-opacity=".55" stroke-width="1.6"/>';
  };
  D.mat = function (h, H) { return D.r(-7, -10, 7, H, 3, '#e9c46a', 2) + D.c(-3.500, -13, 6, '#ffd34d', 2); };
  // un bouton de papier : le drapeau dans un cadre
  D.vignette = function (k, h) { var v = F[k][0].split(' '); return '<svg class="fanion" viewBox="' + F[k][0] + '" style="aspect-ratio:' + v[2] + '/' + v[3] + (h ? ';height:' + h + 'px' : '') + '" aria-hidden="true">' + F[k][1] + '</svg>'; };

  D.defs = function () {
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' +
      '<linearGradient id="gTissu" x1="0" y1="0" x2="1" y2=".22"><stop offset="0" stop-color="#000" stop-opacity=".12"/><stop offset=".16" stop-color="#fff" stop-opacity=".2"/><stop offset=".36" stop-color="#000" stop-opacity=".1"/><stop offset=".56" stop-color="#fff" stop-opacity=".16"/><stop offset=".78" stop-color="#000" stop-opacity=".11"/><stop offset="1" stop-color="#fff" stop-opacity=".08"/></linearGradient>' +
      '<linearGradient id="gCiel" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#8fd0ee"/><stop offset="1" stop-color="#e9f7f6"/></linearGradient>' +
      '<linearGradient id="gMer" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#5bb6d6"/><stop offset="1" stop-color="#1f7ba6"/></linearGradient>' +
      '<linearGradient id="gPre" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#a5d46a"/><stop offset="1" stop-color="#6fae4a"/></linearGradient>' +
      '<linearGradient id="gRoche" x1="0" y1="0" x2="1" y2="1"><stop offset="0" stop-color="#e6cfa4"/><stop offset="1" stop-color="#b08d5b"/></linearGradient>' +
      '<radialGradient id="gHalo"><stop offset="0" stop-color="#ffe680" stop-opacity=".95"/><stop offset="1" stop-color="#ffe680" stop-opacity="0"/></radialGradient>' +
      '<pattern id="gCarte" width="22" height="22" patternUnits="userSpaceOnUse"><rect width="22" height="22" fill="#bfe3ec"/><path d="M0 11q5.500-4 11 0t11 0" fill="none" stroke="#a5d3e1" stroke-width="1.4"/></pattern>' +
      '<pattern id="gHachure" width="7" height="7" patternUnits="userSpaceOnUse" patternTransform="rotate(45)"><rect width="7" height="7" fill="#e6dcc3"/><rect width="2.4" height="7" fill="#d0c29f"/></pattern></defs></svg>';
  };

  /* ---------- Zita, l'hirondelle ---------- */
  D.zita = function (h) {
    var yeux = h === 'bravo' ? D.p('M46 41q4-5 8 0M66 41q4-5 8 0', '', 3) : D.c(50, 41, h === 'cherche' ? 5 : 4.4, E, 0) + D.c(70, 41, h === 'cherche' ? 5 : 4.4, E, 0) + D.c(51.600, 39.400, 1.6, '#fff', 0) + D.c(71.600, 39.400, 1.6, '#fff', 0);
    return '<svg viewBox="0 0 120 124">' + D.p('M42 96L18 122L48 108zM78 96l24 26l-30-14z', '#23336e') +
      (h === 'bravo' ? D.p('M36 62Q4 48 6 14Q34 22 48 50zM84 62Q116 48 114 14Q86 22 72 50z', '#2c4390') : D.p('M34 58Q10 74 12 104Q36 98 46 74zM86 58q24 16 22 46q-24-6-34-30z', '#2c4390')) +
      D.p('M60 14C32 14 28 40 30 62C32 92 46 108 60 108S88 92 90 62C92 40 88 14 60 14z', '#33509f') + D.p('M60 58C44 58 40 74 44 88Q50 104 60 104T76 88C80 74 76 58 60 58z', '#fff6e2', 1.8) +
      D.p('M38 47Q40 62 60 62T82 47Q74 53 60 53T38 47z', '#d9572f', 1.8) + D.c(50, 41, 9.500, '#fff', 1.6) + D.c(70, 41, 9.500, '#fff', 1.6) + yeux + D.p('M53 50q7-6 14 0l-7 ' + (h === 'bravo' ? 13 : 9) + 'z', '#ffb629', 2) +
      D.p('M37 27Q60 6 83 27L81 32Q60 20 39 32z', '#c8553d', 2) + D.c(60, 19, 3.4, '#ffd34d', 1.6) + '</svg>';
  };

  /* ---------- les icônes ---------- */
  var I = D.I = {
    des: function () { return D.p('M-24-6L-4-16L14-6L14 14L-6 24L-24 13z', '#fff') + D.p('M-24-6L-6 3L14-6M-6 3V24', '', 2) + D.c(-5, -7, 2.600, E, 0) + D.c(-19, 4, 2.200, E, 0) + D.c(-11, 13, 2.200, E, 0) + D.c(0, 6, 2.200, E, 0) + D.c(8, 10, 2.200, E, 0) + D.c(4, 14, 2.200, E, 0) + D.p('M10-22q10-4 14 6M22-10l3-6l5 5', '', 2.600); },
    famille: function () { return D.p('M0 28V2M0 12Q-14 8-16-8M0 6Q14 4 16-10', '', 5) + D.c(-16, -12, 11, '#7cc36a') + D.c(16, -14, 11, '#ffb629') + D.c(0, -12, 12, '#e8604c') + D.p('M-14 28h28', '', 4); },
    copie: function () { return D.r(-26, -20, 28, 36, 3, '#fff') + D.p('M-20-12h16M-20-4h16M-20 4h10', '', 2.4) + D.r(-4, -12, 28, 36, 3, '#fff3c9') + D.p('M2-4h16M2 4h16', '', 2.400) + D.p('M12 20L26-6l6 4L18 24l-7 3z', '#4a86d0'); },
    couronne: function () { return D.p('M-24 16L-28-12L-13 1L0-20L13 1L28-12L24 16z', '#ffc933') + D.r(-24, 14, 48, 9, 3, '#e8a51c') + D.c(0, -21, 4, '#e8604c', 2) + D.c(-28, -13, 3.5, '#4a86d0', 2) + D.c(28, -13, 3.5, '#4a86d0', 2) + D.c(0, 4, 4, '#e8604c', 1.8); },
    piece: function () { return D.c(0, 0, 26, '#ffd34d') + D.c(0, 0, 20, '#ffe48c', 1.8) + D.p('M10-9A12 12 0 1 0 10 9M-15-3.500H3M-15 3.500H2', '', 4); },
    velo: function () { return D.c(-16, 10, 13, 'none', 3) + D.c(17, 10, 13, 'none', 3) + D.p('M-16 10L-6-10H12L0 10H-16M0 10L-8-14M-13-14h9M17 10L9-16h8', '', 3.4, ' stroke="#d9572f"').replace(' stroke="' + E + '"', '') + D.c(0, 10, 3.500, '#ffd34d', 2); },
    moulin: function () { return D.p('M-11 26L-7-6H7L11 26z', '#fff') + D.p('M-9-5Q0-18 9-5z', '#c8553d') + D.r(-4, 14, 8, 12, 3, '#8a5a2b', 2) + '<g transform="translate(0 -6) rotate(20)">' + [0, 90, 180, 270].map(function (a) { return '<g transform="rotate(' + a + ')">' + D.p('M0 0V-26', '', 2.4) + D.r(0, -26, 8, 19, 1, '#fff3c9', 2) + '</g>'; }).join('') + '</g>' + D.c(0, -6, 3, '#ffd34d', 2); },
    tulipe: function () { return D.p('M0 28V-2', '', 3.400) + D.p('M0 24Q-20 20-20 2Q-4 6 0 24zM0 24Q18 20 20 6Q5 8 0 24z', '#6fb84c') + D.p('M-13-24Q-2-20 0-28Q2-20 13-24Q17-2 0 0Q-17-2-13-24z', '#e8604c'); },
    navire: function () { return D.p('M-28 8H28L20 22H-20z', '#d9572f') + D.r(-20, -4, 13, 12, 1, '#4a86d0', 2) + D.r(-7, -4, 13, 12, 1, '#ffc933', 2) + D.r(-14, -15, 13, 11, 1, '#6fb84c', 2) + D.r(10, -18, 12, 26, 2, '#fff', 2) + D.p('M13-11h6', '', 2.4) + D.p('M-30 26q6-5 12 0t12 0t12 0t12 0t12 0', '', 2.4); },
    bus: function () { return D.r(-28, -18, 56, 34, 7, '#4a86d0') + D.r(-22, -12, 12, 12, 2, '#dff3fb', 2) + D.r(-7, -12, 12, 12, 2, '#dff3fb', 2) + D.r(10, -12, 12, 22, 2, '#dff3fb', 2) + D.p('M-28 5H8', '', 2) + D.c(-15, 17, 6.500, '#fff') + D.c(16, 17, 6.500, '#fff') + D.p('M-3-30l6 0M12-26l16-8', '', 0) + D.c(20, -20, 11, '#ffd34d') + D.t(20, -14.500, 16, '0'); },
    chateau: function () { return D.p('M-30 28Q-18 6 0 8T30 28z', '#b9a27a') + D.r(-15, -8, 30, 20, 0, '#f3e3bd') + D.r(-20, -16, 11, 29, 0, '#f3e3bd') + D.r(9, -16, 11, 29, 0, '#f3e3bd') + D.p('M-23-15L-14.500-30L-6-15zM6-15L14.500-30L23-15z', '#4a6fb0') + D.p('M-5 12V2a5 5 0 0 1 10 0V12z', '#8a5a2b', 2); },
    moien: function () { return D.p('M-30-20H30V10H4L-8 24V10H-30z', '#fff') + D.t(0, 0.500, 16.500, 'Moien'); },
    hallo: function () { return D.p('M-30-20H30V10H8L-4 24V10H-30z', '#fff') + D.t(0, 0.500, 16.500, 'Hallo'); },
    ecole: function () { return D.r(-28, -20, 56, 34, 3, '#2f7d5b') + D.t(0, -7.500, 11, 'Moien', '#fff') + D.t(0, 1.500, 9.500, 'Guten Tag', '#ffe48c') + D.t(0, 11, 11, 'Bonjour', '#fff') + D.p('M-16 16l-5 10M16 16l5 10', '', 3); },
    riviere: function () { return D.r(-28, -22, 56, 44, 5, '#a5d46a') + D.p('M-28-6Q-8-14 0-2T28 12V22H6Q2 10-10 8T-28 8z', '#5bb6d6', 2) + D.c(-16, -14, 5, '#5d9b46', 2) + D.c(17, -11, 7, '#5d9b46', 2) + D.c(-19, 15, 3, '#fff', 1.500); },
    epees: function () { return D.p('M-22-24L14 12M22-24L-14 12', '', 6) + D.p('M-22-24L14 12M22-24L-14 12', '', 2.600, ' style="stroke:#e6edf5"') + D.p('M4 20L22 2M-4 20L-22 2M14 12l9 10M-14 12l-9 10', '', 4); },
    navireVieux: function () { return D.p('M-26 8H26Q22 24 8 24H-10Q-22 24-26 8z', '#8a5a2b') + D.p('M0 8V-26', '', 3) + D.p('M3-22Q22-14 20 2H3zM-3-20Q-20-10-18 2H-3z', '#fff6e2') + D.p('M-30 28q6-5 12 0t12 0t12 0t12 0t12 0', '', 2.4); },
    prince: function () { return D.p('M-24 28Q-22 6 0 6T24 28z', '#ff9238') + D.c(0, -9, 13, '#f2c9a0') + D.p('M-16-13Q-14-28 2-27T17-12Q6-18-4-17T-16-13z', '#5a3520') + D.p('M-15 5Q0 15 15 5L12 1Q0 8-12 1z', '#fff', 2) + D.c(-5, -8, 1.700, E, 0) + D.c(5, -8, 1.700, E, 0) + D.p('M-4-2q4 3 8 0', '', 2); },
    cle: function () { return D.c(-12, -8, 12, '#ffc933') + D.c(-12, -8, 4.500, '#fff', 2) + D.p('M-3 0L20 22M12 14l7-7M18 20l6-6', '', 5); }
  };
  // le lion rouge sur raies blanches et bleues : une silhouette simple, pour dire « voilà les couleurs », pas un blason exact
  D.ecuLux = function () {
    var i, b = ''; for (i = 0; i < 5; i++) b += '<rect x="-24" y="' + (-28 + i * 11) + '" width="48" height="5.600" fill="#00a3e0"/>';
    return '<clipPath id="ecu"><path d="M-22-27H22V2Q22 21 0 29Q-22 21-22 2z"/></clipPath><g clip-path="url(#ecu)"><rect x="-24" y="-30" width="48" height="62" fill="#fff"/>' + b + '</g>' + D.p('M-22-27H22V2Q22 21 0 29Q-22 21-22 2z', '', 2.600) +
      '<path d="M-6 21l3-9l-6-3l-6 4l1-6l7-4l-1-5l-8 0l3-5l7 0l-1-6l5-5l6 1l3 5l-3 3l2 4l7-3l-1 5l-6 4l1 5l7 4l-2 7l-5 2l2-6l-7-3l-3 9zM11 12q9-3 6-13q6 9-2 16z" fill="#ef3340" stroke="#a11c28" stroke-width="1"/><path d="M-3-18l2-4l3 3l3-3l1 4z" fill="#ffc933" stroke="#a87a10" stroke-width=".8"/>';
  };
  I.ecu = D.ecuLux;
  // les sept pas d'un voyage
  D.PAS = [
    '<path d="M6 21V3M6 4q5-3 9 0t6 0v9q-3 3-7 0t-8 0"/>', '<path d="M3 6l6-3l6 3l6-3v15l-6 3l-6-3l-6 3zM9 3v15M15 6v15"/>', '<path d="M4 21V10l5-4v15M9 21V3h7v18M16 9h4v12M2 21h20M12 7h1M12 11h1M12 15h1"/>',
    '<circle cx="12" cy="12" r="9"/><path d="M12 7v5l-4 3"/>', '<path d="M9 18V5l11-2v13"/><circle cx="6.500" cy="18" r="2.800"/><circle cx="17.500" cy="16" r="2.800"/>', '<circle cx="12" cy="12" r="9"/><path d="M3 12h18M12 3q-7 9 0 18M12 3q7 9 0 18"/>', '<path d="M3 4h7v16H3zM14 4h7v16h-7zM3 9.500h7M14 9.500h7M3 15h7M14 15h7"/>'];
  D.pas = function (i) { return '<svg viewBox="0 0 24 24" aria-hidden="true">' + D.PAS[i] + '</svg>'; };
  R.Dessins = D; if (typeof module !== 'undefined' && module.exports) module.exports = D;
})(typeof window !== 'undefined' ? window : globalThis);
