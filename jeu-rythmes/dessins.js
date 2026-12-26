// Le carnaval des rythmes : tous les dessins, en SVG écrit à la main (aucune image, aucun emoji).
(function () {
'use strict';
var C = { encre: '#2e2147', violet: '#6a3fb5', violet2: '#4b2a8a', rose: '#ff5d8f', rose2: '#d93a6e', jaune: '#ffc93c', jaune2: '#e0a21c', turquoise: '#1fb5a9', turquoise2: '#128a80',
  orange: '#ff8a3c', rouge: '#e8483f', vert: '#2fb56a', creme: '#fff8ea', bois: '#c98a4b', bois2: '#8a5a2b', gris: '#a9a3b8' };
var COULEURS = [C.rose, C.jaune, C.turquoise, C.violet, C.orange, C.vert];
var D = { C: C, COULEURS: COULEURS };
function svg(dedans, vb, cls) { return '<svg viewBox="' + vb + '"' + (cls ? ' class="' + cls + '"' : '') + ' aria-hidden="true" focusable="false">' + dedans + '</svg>'; }
D.svg = svg;

/* ───────── Samba le perroquet, chef de la fanfare ───────── */
D.perroquetDedans = function (joie) {
  return '<path d="M42 92 26 126l13-6 3 10 12-28z" fill="' + C.turquoise2 + '"/><path d="M50 96 42 128l10-8 6-22z" fill="' + C.rose + '"/>' +
    '<path d="M52 118v8m-5 0h10M70 118v8m-5 0h10" stroke="' + C.orange + '" stroke-width="3.500" stroke-linecap="round" fill="none"/>' +
    '<ellipse cx="60" cy="84" rx="26" ry="33" fill="' + C.vert + '"/><ellipse cx="65" cy="92" rx="15" ry="21" fill="#ffe27a"/>' +
    '<path class="aile" d="M40 68q-14 24 4 44 12-16 8-40z" fill="' + C.turquoise + '"/>' +
    '<circle cx="66" cy="46" r="22" fill="' + C.rouge + '"/><circle cx="73" cy="44" r="11" fill="#fff"/>' +
    (joie ? '<path d="M68 44q5-7 10 0" stroke="' + C.encre + '" stroke-width="3" fill="none" stroke-linecap="round"/>' : '<circle cx="74" cy="44" r="4.500" fill="' + C.encre + '"/><circle cx="75.500" cy="42.500" r="1.500" fill="#fff"/>') +
    '<path d="M84 38q22 4 14 24-5 8-14 1z" fill="' + C.jaune + '"/><path d="M84 54q7 9 12 5" stroke="' + C.jaune2 + '" stroke-width="2.500" fill="none" stroke-linecap="round"/>' +
    '<path d="M49 28 53 6h26l4 22z" fill="' + C.violet + '"/><rect x="46" y="25" width="40" height="7" rx="3.500" fill="' + C.jaune + '"/><circle cx="66" cy="5" r="5.500" fill="' + C.rose + '"/><path d="M58 18h16" stroke="' + C.jaune + '" stroke-width="3" stroke-linecap="round"/>';
};
D.perroquet = function (joie) { return svg(D.perroquetDedans(joie), '0 -2 120 134'); };
D.tete = function () { return svg('<g transform="translate(-22 -2)">' + D.perroquetDedans(false) + '</g>', '18 0 84 70'); };

/* ───────── les bêtes de la fanfare ───────── */
var BETES = {
  ours: { c: '#b9774a', c2: '#e9c9a0' }, lapin: { c: '#f2eee6', c2: '#ffffff' }, grenouille: { c: '#62c65a', c2: '#c9f0a6' },
  chat: { c: '#f6a63b', c2: '#ffe2b0' }, souris: { c: '#b6b2c4', c2: '#e9e6f0' }
};
D.beteDedans = function (type) {
  var b = BETES[type] || BETES.ours, o = '', t = '';
  if (type === 'ours') o = '<circle cx="30" cy="20" r="10" fill="' + b.c + '"/><circle cx="70" cy="20" r="10" fill="' + b.c + '"/><circle cx="30" cy="20" r="5" fill="' + b.c2 + '"/><circle cx="70" cy="20" r="5" fill="' + b.c2 + '"/>';
  if (type === 'lapin') o = '<ellipse cx="38" cy="8" rx="7.500" ry="19" fill="' + b.c + '" stroke="#d8d2c6" stroke-width="1.500"/><ellipse cx="62" cy="8" rx="7.500" ry="19" fill="' + b.c + '" stroke="#d8d2c6" stroke-width="1.500"/><ellipse cx="38" cy="9" rx="3.500" ry="13" fill="#ffb3c7"/><ellipse cx="62" cy="9" rx="3.500" ry="13" fill="#ffb3c7"/>';
  if (type === 'chat') o = '<path d="M26 30 28 8l18 12zM74 30 72 8 54 20z" fill="' + b.c + '"/><path d="M31 24 32 14l8 6zM69 24 68 14l-8 6z" fill="#ffb3c7"/>';
  if (type === 'souris') o = '<circle cx="27" cy="22" r="14" fill="' + b.c + '"/><circle cx="73" cy="22" r="14" fill="' + b.c + '"/><circle cx="27" cy="22" r="8" fill="#ffb3c7"/><circle cx="73" cy="22" r="8" fill="#ffb3c7"/>';
  if (type === 'grenouille') {
    t = '<circle cx="50" cy="42" r="24" fill="' + b.c + '"/><circle cx="35" cy="22" r="11" fill="' + b.c + '"/><circle cx="65" cy="22" r="11" fill="' + b.c + '"/><circle cx="35" cy="22" r="7" fill="#fff"/><circle cx="65" cy="22" r="7" fill="#fff"/>' +
      '<circle cx="36" cy="23" r="3.500" fill="' + C.encre + '"/><circle cx="64" cy="23" r="3.500" fill="' + C.encre + '"/><path d="M36 48q14 11 28 0" stroke="' + C.encre + '" stroke-width="2.800" fill="none" stroke-linecap="round"/><circle cx="33" cy="46" r="3.500" fill="#ff9fb5" opacity=".7"/><circle cx="67" cy="46" r="3.500" fill="#ff9fb5" opacity=".7"/>';
  } else {
    t = '<circle cx="50" cy="42" r="24" fill="' + b.c + '"' + (type === 'lapin' ? ' stroke="#d8d2c6" stroke-width="1.500"' : '') + '/><ellipse cx="50" cy="50" rx="11" ry="8" fill="' + b.c2 + '"/>' +
      '<circle cx="41" cy="39" r="3.400" fill="' + C.encre + '"/><circle cx="59" cy="39" r="3.400" fill="' + C.encre + '"/><circle cx="42" cy="38" r="1.100" fill="#fff"/><circle cx="60" cy="38" r="1.100" fill="#fff"/>' +
      '<ellipse cx="50" cy="47" rx="3.600" ry="2.600" fill="' + (type === 'ours' ? C.encre : '#e8648a') + '"/><path d="M45 52q5 4 10 0" stroke="' + C.encre + '" stroke-width="2" fill="none" stroke-linecap="round"/>' +
      (type === 'chat' || type === 'souris' ? '<path d="M30 46h-10M30 50l-9 3M70 46h10M70 50l9 3" stroke="' + C.encre + '" stroke-width="1.300" stroke-linecap="round" opacity=".6"/>' : '');
  }
  return '<ellipse cx="50" cy="106" rx="24" ry="4" fill="rgba(46,33,71,.14)"/>' +
    '<ellipse cx="38" cy="102" rx="9" ry="5.500" fill="' + b.c + '"' + (type === 'lapin' ? ' stroke="#d8d2c6" stroke-width="1.500"' : '') + '/><ellipse cx="62" cy="102" rx="9" ry="5.500" fill="' + b.c + '"' + (type === 'lapin' ? ' stroke="#d8d2c6" stroke-width="1.500"' : '') + '/>' +
    '<ellipse cx="50" cy="82" rx="23" ry="24" fill="' + b.c + '"' + (type === 'lapin' ? ' stroke="#d8d2c6" stroke-width="1.500"' : '') + '/><ellipse cx="50" cy="86" rx="13" ry="15" fill="' + b.c2 + '"/>' +
    '<ellipse class="bras" cx="27" cy="78" rx="6" ry="11" fill="' + b.c + '" transform="rotate(24 27 78)"' + (type === 'lapin' ? ' stroke="#d8d2c6" stroke-width="1.500"' : '') + '/><ellipse class="bras" cx="73" cy="78" rx="6" ry="11" fill="' + b.c + '" transform="rotate(-24 73 78)"' + (type === 'lapin' ? ' stroke="#d8d2c6" stroke-width="1.500"' : '') + '/>' +
    o + t;
};
D.bete = function (type) { return svg(D.beteDedans(type), '0 -14 100 126'); };
D.tortueDedans = function () {
  return '<ellipse cx="60" cy="84" rx="44" ry="4" fill="rgba(46,33,71,.14)"/><ellipse cx="32" cy="76" rx="9" ry="8" fill="#7cc36a"/><ellipse cx="78" cy="76" rx="9" ry="8" fill="#7cc36a"/><path d="M14 70q-10-2-10 4 6 2 12 0z" fill="#7cc36a"/>' +
    '<circle cx="100" cy="52" r="14" fill="#8fd47b"/><circle cx="104" cy="48" r="2.800" fill="' + C.encre + '"/><path d="M100 58q5 3 9 0" stroke="' + C.encre + '" stroke-width="2" fill="none" stroke-linecap="round"/>' +
    '<path d="M16 72a40 40 0 0 1 78 0z" fill="#3f9a5a"/><path d="M34 70q4-24 22-30M76 70q-4-24-20-30M24 60h62" stroke="#2c7a45" stroke-width="2.600" fill="none" stroke-linecap="round"/><path d="M14 72h82" stroke="#2c7a45" stroke-width="4" stroke-linecap="round"/>';
};
D.tortue = function () { return svg(D.tortueDedans(), '0 20 120 70'); };

/* ───────── les instruments ───────── */
D.instr = {
  tambour: '<path d="M14 36v34a36 13 0 0 0 72 0V36z" fill="' + C.rouge + '"/><path d="M14 42 26 72 38 46 50 76 62 46 74 72 86 42" stroke="' + C.jaune + '" stroke-width="3" fill="none" stroke-linejoin="round"/>' +
    '<path d="M14 70a36 13 0 0 0 72 0" stroke="' + C.jaune2 + '" stroke-width="5" fill="none"/><ellipse cx="50" cy="36" rx="36" ry="13" fill="' + C.creme + '" stroke="' + C.jaune2 + '" stroke-width="5"/>' +
    '<path d="M22 8 46 32M78 8 54 32" stroke="' + C.bois2 + '" stroke-width="4.500" stroke-linecap="round"/><circle cx="46" cy="32" r="4" fill="' + C.bois + '"/><circle cx="54" cy="32" r="4" fill="' + C.bois + '"/>',
  clave: '<rect x="8" y="43" width="84" height="14" rx="7" fill="' + C.bois2 + '" transform="rotate(32 50 50)"/><rect x="8" y="43" width="84" height="14" rx="7" fill="' + C.bois + '" transform="rotate(-32 50 50)"/>' +
    '<path d="M22 64l52-32" stroke="#e9b77c" stroke-width="3" stroke-linecap="round" opacity=".8"/><path d="M50 12v9M36 16l4 8M64 16l-4 8" stroke="' + C.jaune2 + '" stroke-width="3" stroke-linecap="round"/>',
  maracas: '<g transform="rotate(-24 34 56)"><rect x="30" y="56" width="8" height="36" rx="4" fill="' + C.bois + '"/><ellipse cx="34" cy="38" rx="18" ry="24" fill="' + C.orange + '"/><path d="M17 34q17 8 34 0M17 44q17 8 34 0" stroke="' + C.jaune + '" stroke-width="3" fill="none"/></g>' +
    '<g transform="rotate(24 66 56)"><rect x="62" y="56" width="8" height="36" rx="4" fill="' + C.bois + '"/><ellipse cx="66" cy="38" rx="18" ry="24" fill="' + C.turquoise + '"/><path d="M49 34q17 8 34 0M49 44q17 8 34 0" stroke="' + C.creme + '" stroke-width="3" fill="none"/></g>',
  cloche: '<path d="M40 22q0-12 10-12t10 12" stroke="' + C.bois2 + '" stroke-width="5" fill="none"/><path d="M32 22h36l16 56H16z" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="3" stroke-linejoin="round"/>' +
    '<ellipse cx="50" cy="78" rx="34" ry="9" fill="' + C.jaune2 + '"/><ellipse cx="50" cy="79" rx="24" ry="5" fill="#7a5410"/><path d="M40 30 32 64" stroke="#fff3c4" stroke-width="5" stroke-linecap="round" opacity=".8"/>',
  trompette: '<path d="M10 42h50l26-18v52L60 58H10z" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="3" stroke-linejoin="round"/><ellipse cx="86" cy="50" rx="7" ry="27" fill="' + C.jaune2 + '"/><rect x="2" y="44" width="10" height="12" rx="3" fill="' + C.jaune2 + '"/>' +
    '<rect x="24" y="28" width="7" height="16" rx="2" fill="' + C.gris + '"/><rect x="36" y="28" width="7" height="16" rx="2" fill="' + C.gris + '"/><rect x="48" y="28" width="7" height="16" rx="2" fill="' + C.gris + '"/><path d="M22 28h11M34 28h11M46 28h11" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/><path d="M22 62q14 12 30 0" stroke="' + C.jaune2 + '" stroke-width="5" fill="none"/>'
};
D.instrument = function (id) { return svg(D.instr[id], '0 0 100 100'); };

/* ───────── les figures de rythme : une carte large de 60 par temps ───────── */
function tetePleine(x) { return '<ellipse cx="' + x + '" cy="58" rx="10" ry="7.300" fill="' + C.encre + '" transform="rotate(-22 ' + x + ' 58)"/>'; }
function hampe(x) { return '<path d="M' + (x + 8.600) + ' 56V15" stroke="' + C.encre + '" stroke-width="3.200" stroke-linecap="round"/>'; }
D.fig = {
  n: function () { return tetePleine(27) + hampe(27); },
  c: function () { return tetePleine(15) + hampe(15) + tetePleine(41) + hampe(41) + '<path d="M23.600 16h26" stroke="' + C.encre + '" stroke-width="6.500" stroke-linecap="square"/>'; },
  b: function () { return '<ellipse cx="27" cy="58" rx="9" ry="6.300" fill="#fff" stroke="' + C.encre + '" stroke-width="3.400" transform="rotate(-22 27 58)"/>' + hampe(27) + '<path d="M48 58h54" stroke="' + C.violet + '" stroke-width="3" stroke-linecap="round" stroke-dasharray="1 8" opacity=".55"/>'; },
  s: function () { return '<path d="M24 14 36 29q-10 9-1 19l8 10q-13-5-14 4 0 6 7 10" stroke="' + C.encre + '" stroke-width="5" fill="none" stroke-linecap="round" stroke-linejoin="round"/>'; }
};
// la série la plus difficile (grands.js) : d, t, p (le temps se coupe en deux) et x, y, z, w (il se coupe en trois)
function croche(x) { return tetePleine(x) + hampe(x) + '<path d="M' + (x + 8.6) + ' 15q2 9 7 12 4 5 0 12" stroke="' + C.encre + '" stroke-width="3.6" fill="none" stroke-linecap="round"/>'; }
function point(x) { return '<circle cx="' + x + '" cy="56" r="3.6" fill="' + C.encre + '"/>'; }
function trois(haut) { return [10, 28, 46].map(function (x) { return '<ellipse cx="' + x + '" cy="60" rx="8" ry="6" fill="' + C.encre + '" transform="rotate(-22 ' + x + ' 60)"/><path d="M' + (x + 6.8) + ' 58V' + haut + '" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/>'; }).join('') + '<path d="M17 ' + (haut + 1) + 'h36" stroke="' + C.encre + '" stroke-width="6.5" stroke-linecap="square"/>'; }
D.fig.d = function () { return '<circle cx="12" cy="33" r="4.4" fill="' + C.encre + '"/><path d="M12 36q8 2 13-6L17 60" stroke="' + C.encre + '" stroke-width="3.6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>' + croche(38); };
D.fig.t = function () { return trois(29) + '<text x="35" y="22" text-anchor="middle" font-size="19" font-weight="800" fill="' + C.violet + '" font-family="inherit">3</text>'; };
D.fig.p = function () { return tetePleine(27) + hampe(27) + point(46) + croche(95); };
D.fig.x = function () { return trois(18); };
D.fig.y = function () { return tetePleine(12) + hampe(12) + croche(38); };
D.fig.z = function () { return tetePleine(27) + hampe(27) + point(46); };
D.fig.w = function () { return D.fig.b().replace('M48 58h54', 'M60 58h42') + point(46); };
var LARGE = { b: 1, p: 1, w: 1 };
D.figure = function (id, cls) { var w = LARGE[id] ? 120 : 60; return svg(D.fig[id](), '0 4 ' + w + ' 72', cls || 'figure'); };

/* ───────── long et court : le serpentin et le confetti ───────── */
D.motif = function (sons) {        // 'LC' → un grand serpentin puis un confetti
  var x = 8, s = '', i;
  for (i = 0; i < sons.length; i++) {
    if (sons.charAt(i) === 'L') { s += '<path d="M' + x + ' 30q7-16 14 0t14 0 14 0 14 0" stroke="' + COULEURS[(i * 2) % 6] + '" stroke-width="9" fill="none" stroke-linecap="round"/>'; x += 70; }
    else { s += '<circle cx="' + (x + 9) + '" cy="30" r="9" fill="' + COULEURS[(i * 2 + 1) % 6] + '"/>'; x += 32; }
  }
  return svg(s, '0 0 ' + (x + 2) + ' 60', 'motif');
};

/* ───────── le char de carnaval ───────── */
D.charDedans = function (bete) {
  return '<g transform="translate(42 -6) scale(.56)">' + D.beteDedans(bete || 'ours') + '</g>' +
    '<path d="M8 56h124v22a8 8 0 0 1-8 8H16a8 8 0 0 1-8-8z" fill="' + C.violet + '"/><path d="M8 56h124v8q-7.750 9-15.500 0t-15.500 0-15.500 0-15.500 0-15.500 0-15.500 0-15.500 0-15.500 0z" fill="' + C.jaune + '"/>' +
    '<circle cx="30" cy="76" r="4" fill="' + C.rose + '"/><circle cx="70" cy="78" r="4" fill="' + C.turquoise + '"/><circle cx="110" cy="76" r="4" fill="' + C.orange + '"/>' +
    '<path d="M14 56V22M126 56V22" stroke="' + C.bois2 + '" stroke-width="4" stroke-linecap="round"/><path d="M14 24q56 18 112 0" stroke="' + C.encre + '" stroke-width="1.500" fill="none"/>' +
    '<path d="M24 27l6 12 5-10zM46 32l6 12 5-11zM84 33l5 11 6-12zM105 29l5 10 6-12z" fill="' + C.rose + '"/><path d="M35 30l6 12 5-10zM94 31l5 11 6-12z" fill="' + C.turquoise + '"/>' +
    '<g class="roue"><circle cx="34" cy="88" r="11" fill="' + C.encre + '"/><circle cx="34" cy="88" r="4.500" fill="' + C.jaune + '"/></g><g class="roue"><circle cx="106" cy="88" r="11" fill="' + C.encre + '"/><circle cx="106" cy="88" r="4.500" fill="' + C.jaune + '"/></g>';
};
D.char = function (bete) { return svg(D.charDedans(bete), '0 0 140 102'); };
D.drapeau = function () { return svg('<path d="M10 4v58" stroke="' + C.bois2 + '" stroke-width="5" stroke-linecap="round"/><path d="M12 6h34l-8 11 8 11H12z" fill="' + C.rose + '"/><circle cx="24" cy="17" r="4" fill="' + C.jaune + '"/>', '0 0 50 66'); };
D.metronome = function () {
  return svg('<path d="M30 96 42 12h16l12 84z" fill="' + C.bois + '" stroke="' + C.bois2 + '" stroke-width="3" stroke-linejoin="round"/><path d="M38 78h24" stroke="' + C.bois2 + '" stroke-width="3"/><rect x="26" y="92" width="48" height="8" rx="3" fill="' + C.bois2 + '"/>' +
    '<g class="tige"><path d="M50 84V18" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/><rect x="44" y="34" width="12" height="10" rx="2" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="1.500"/></g><circle cx="50" cy="84" r="4" fill="' + C.encre + '"/>', '0 0 100 104', 'metronome');
};

/* ───────── les petites images des boutons ───────── */
D.ico = {
  ecoute: '<path d="M5 9v6h4l5 4V5L9 9z" fill="currentColor" stroke="none"/><path d="M17 8.500a5 5 0 0 1 0 7M19.500 6a8.500 8.500 0 0 1 0 12"/>',
  gomme: '<path d="M9 5h11v14H9l-6-7z"/><path d="M12 9.500l5 5M17 9.500l-5 5"/>',
  joue: '<path d="M7 4.500v15l12-7.500z" fill="currentColor"/>',
  vide: '<path d="M5 7h14M10 7V4.500h4V7M7 7l1 12.500h8L17 7"/>'
};
D.icone = function (id) { return '<svg viewBox="0 0 24 24" aria-hidden="true">' + D.ico[id] + '</svg>'; };

/* ───────── une image par char, pour le défilé ───────── */
function g(t, dedans) { return '<g transform="' + t + '">' + dedans + '</g>'; }
function carte(x, y, id, k) { return g('translate(' + x + ' ' + y + ') scale(' + (k || 0.5) + ')', '<rect x="0" y="0" width="' + (LARGE[id] ? 120 : 60) + '" height="80" rx="10" fill="#fff" stroke="' + C.violet + '" stroke-width="3"/>' + D.fig[id]()); }
D.vignette = function (id) {
  var v = {
    pulse: g('translate(8 4) scale(.62)', D.beteDedans('ours')) + g('translate(52 46) scale(.46)', D.instr.tambour),
    fortdoux: g('translate(2 2) scale(.66)', D.beteDedans('ours')) + g('translate(60 52) scale(.36)', D.beteDedans('souris')),
    vitelent: g('translate(4 6) scale(.5)', D.beteDedans('lapin')) + g('translate(36 26) scale(.52)', D.tortueDedans()) + '<path d="M58 22h14M56 32h10M60 12h10" stroke="' + C.turquoise + '" stroke-width="3.500" stroke-linecap="round"/>',
    echo: g('translate(4 10) scale(.62)', D.perroquetDedans(false)) + '<path d="M74 36q8 10 0 22M84 28q14 18 0 38" stroke="' + C.rose + '" stroke-width="4" fill="none" stroke-linecap="round"/>',
    qui: '<path d="M8 12h84v76H8z" fill="' + C.violet2 + '"/><path d="M8 12h44q0 50-44 76zM92 12H48q0 50 44 76z" fill="' + C.rouge + '"/><rect x="4" y="8" width="92" height="9" rx="4" fill="' + C.jaune + '"/><text x="50" y="76" text-anchor="middle" font-size="44" font-weight="800" fill="#fff" font-family="inherit">?</text>',
    longcourt: '<path d="M10 34q8-18 16 0t16 0 16 0 16 0 16 0" stroke="' + C.rose + '" stroke-width="10" fill="none" stroke-linecap="round"/><circle cx="50" cy="72" r="11" fill="' + C.turquoise + '"/><circle cx="20" cy="76" r="5" fill="' + C.jaune + '"/><circle cx="80" cy="70" r="5" fill="' + C.orange + '"/>',
    char: g('translate(4 12) scale(.66)', D.charDedans('grenouille')),
    tempo: g('translate(10 0) scale(.8)', '<path d="M30 96 42 12h16l12 84z" fill="' + C.bois + '" stroke="' + C.bois2 + '" stroke-width="3" stroke-linejoin="round"/><rect x="26" y="92" width="48" height="8" rx="3" fill="' + C.bois2 + '"/><path d="M50 84 66 22" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/><rect x="54" y="36" width="12" height="10" rx="2" fill="' + C.jaune + '" transform="rotate(14 60 41)"/><circle cx="50" cy="84" r="4" fill="' + C.encre + '"/>'),
    figures: carte(6, 10, 'n', 0.55) + carte(50, 10, 'c', 0.55) + carte(6, 54, 'b', 0.42) + carte(62, 54, 's', 0.42),
    lire: carte(8, 8, 'c') + carte(42, 8, 'n') + g('translate(26 46) scale(.5)', D.instr.tambour),
    dictee: g('translate(2 2) scale(.56)', D.instr.trompette) + carte(34, 52, 'n', 0.5) + '<rect x="68" y="52" width="26" height="40" rx="5" fill="none" stroke="' + C.violet + '" stroke-width="3" stroke-dasharray="6 5"/><path d="M60 14q8 8 0 18M70 8q13 15 0 30" stroke="' + C.rose + '" stroke-width="3.500" fill="none" stroke-linecap="round"/>',
    mesures: '<rect x="8" y="16" width="84" height="68" rx="12" fill="#fff" stroke="' + C.violet + '" stroke-width="3"/><text x="50" y="64" text-anchor="middle" font-size="34" font-weight="800" fill="' + C.encre + '" font-family="inherit">2 3 4</text>',
    completer: carte(4, 30, 'n') + '<rect x="38" y="30" width="28" height="40" rx="5" fill="#fff6d6" stroke="' + C.jaune2 + '" stroke-width="3" stroke-dasharray="6 5"/><text x="52" y="60" text-anchor="middle" font-size="26" font-weight="800" fill="' + C.jaune2 + '" font-family="inherit">?</text>' + carte(68, 30, 'n'),
    contretemps: g('translate(4 4) scale(.5)', D.beteDedans('ours')) + carte(56, 8, 'd', 0.6) + g('translate(30 52) scale(.46)', D.instr.tambour),
    figures2: carte(6, 6, 't', 0.62) + carte(54, 6, 'd', 0.62) + carte(16, 60, 'p', 0.5),
    completer2: carte(4, 8, 'x', 0.62) + '<rect x="52" y="8" width="37" height="50" rx="6" fill="#fff6d6" stroke="' + C.jaune2 + '" stroke-width="3" stroke-dasharray="6 5"/><text x="70" y="44" text-anchor="middle" font-size="30" font-weight="800" fill="' + C.jaune2 + '" font-family="inherit">?</text><text x="50" y="90" text-anchor="middle" font-size="26" font-weight="800" fill="' + C.encre + '" font-family="inherit">6/8</text>',
    triolets: carte(20, 2, 't', 0.95) + '<path d="M22 90h12M44 90h12M66 90h12" stroke="' + C.turquoise + '" stroke-width="6" stroke-linecap="round"/>',
    valse: g('translate(2 8) scale(.56)', D.beteDedans('chat')) + g('translate(44 8) scale(.56)', D.beteDedans('lapin')) + '<text x="50" y="94" text-anchor="middle" font-size="26" font-weight="800" fill="' + C.encre + '" font-family="inherit">1 2 3</text>',
    sixhuit: carte(4, 6, 'x', 0.68) + carte(52, 6, 'x', 0.68) + '<text x="50" y="92" text-anchor="middle" font-size="28" font-weight="800" fill="' + C.encre + '" font-family="inherit">6/8</text>',
    dictee2: g('translate(2 2) scale(.52)', D.instr.trompette) + carte(56, 6, 't', 0.58) + carte(16, 54, 'd', 0.52) + carte(54, 54, 'n', 0.52),
    mains2: g('translate(0 4) scale(.5)', D.instr.tambour) + g('translate(50 4) scale(.5)', D.instr.clave) + [0, 1, 2, 3].map(function (i) { return '<circle cx="' + (16 + i * 20) + '" cy="68" r="6.5" fill="' + COULEURS[0] + '"/><circle cx="' + (26 + i * 20) + '" cy="86" r="6.5" fill="' + COULEURS[1] + '"/>'; }).join(''),
    boucle2: (function () { var s = '', i, j, on = [[1, 0, 0, 1, 0, 0, 1, 0], [0, 0, 1, 0, 0, 0, 0, 1], [0, 1, 1, 0, 1, 1, 0, 1], [0, 1, 0, 1, 0, 1, 0, 1]]; for (j = 0; j < 4; j++) for (i = 0; i < 8; i++) s += '<rect x="' + (7 + i * 11) + '" y="' + (20 + j * 15) + '" width="9" height="12" rx="3" fill="' + (on[j][i] ? COULEURS[j] : '#efe7f7') + '"/>'; return s; })(),
    deuxmains: g('translate(0 22) scale(.54)', D.instr.tambour) + g('translate(48 22) scale(.54)', D.instr.clave),
    boucle: (function () { var s = '', i, j, on = [[1, 0, 1, 0, 1, 0], [0, 0, 1, 0, 0, 1], [1, 1, 1, 1, 1, 1], [1, 0, 0, 1, 0, 0]]; for (j = 0; j < 4; j++) for (i = 0; i < 6; i++) s += '<rect x="' + (9 + i * 14) + '" y="' + (20 + j * 15) + '" width="11.500" height="12" rx="3" fill="' + (on[j][i] ? COULEURS[j] : '#efe7f7') + '"/>'; return s; })()
  };
  return svg(v[id] || '', '0 0 100 100', 'image');
};
window.Dessins = D;
})();
