// Les petits docteurs : tous les dessins du jeu, en SVG écrit à la main (aucune image, aucun emoji).
// Chaque pictogramme tient dans un carré de 100 sur 100. Le fichier ne touche pas au DOM : verifier.js le charge aussi.
(function (racine) {
  'use strict';
  var E = '#1f3a4d', P = '#ffd7b0', CH = '#7a4a2b', B = '#c98f5a', EAU = '#6cc3f0', MENTHE = '#37b89a', CORAIL = '#ff7a66', SOLEIL = '#ffc94a';
  var N = ' stroke="none"', L = ' fill="none"';

  // une main ouverte, doigts vers le haut, centrée en (x, y)
  var MAIN = '<ellipse cx="-19" cy="8" rx="5" ry="11" transform="rotate(-28 -19 8)"/><path d="M-16 20V-8a4 4 0 0 1 8 0V-20a4 4 0 0 1 8 0V-24a4 4 0 0 1 8 0V-14a4 4 0 0 1 8 0V20a8 8 0 0 1-8 8H-8a8 8 0 0 1-8-8z"/>';
  function main(x, y, s, r, miroir) {
    return '<g transform="translate(' + x + ' ' + y + ') rotate(' + (r || 0) + ') scale(' + (miroir ? -s : s) + ' ' + s + ')" fill="' + P + '">' + MAIN + '</g>';
  }
  function bulles(l) { return l.map(function (b) { return '<circle cx="' + b[0] + '" cy="' + b[1] + '" r="' + b[2] + '" fill="#e6f6ff"/>'; }).join(''); }
  function gouttes(l) { return l.map(function (g) { return '<path d="M' + g[0] + ' ' + g[1] + 'c-4 6-5 9-5 11a5 5 0 0 0 10 0c0-2-1-5-5-11z" fill="' + EAU + '"/>'; }).join(''); }
  // un visage de face : yeux 'o' ouverts, 'u' rieurs, '-' fatigués ; bouche 's' sourire, 'o' ouverte, 't' triste, 'p' plate
  function visage(cx, cy, r, yeux, bouche, cheveux) {
    var k = r / 30, ex = 11 * k, ey = cy - 3 * k, s = '<circle cx="' + cx + '" cy="' + cy + '" r="' + r + '" fill="' + P + '"/>';
    if (cheveux !== false) s += '<path d="M' + (cx - r) + ' ' + (cy - 4 * k) + 'a' + r + ' ' + r + ' 0 0 1 ' + (2 * r) + ' 0q-' + (16 * k) + '-' + (14 * k) + '-' + (30 * k) + '-' + (10 * k) + 't-' + (30 * k) + ' ' + (10 * k) + 'z" fill="' + (cheveux || CH) + '"/>';
    if (yeux === 'u') s += '<path d="M' + (cx - ex - 4 * k) + ' ' + ey + 'q' + (4 * k) + '-' + (5 * k) + ' ' + (8 * k) + ' 0M' + (cx + ex - 4 * k) + ' ' + ey + 'q' + (4 * k) + '-' + (5 * k) + ' ' + (8 * k) + ' 0"' + L + '/>';
    else if (yeux === '-') s += '<path d="M' + (cx - ex - 4 * k) + ' ' + ey + 'h' + (8 * k) + 'M' + (cx + ex - 4 * k) + ' ' + ey + 'h' + (8 * k) + '"' + L + '/>';
    else s += '<circle cx="' + (cx - ex) + '" cy="' + ey + '" r="' + (3 * k) + '" fill="' + E + '"' + N + '/><circle cx="' + (cx + ex) + '" cy="' + ey + '" r="' + (3 * k) + '" fill="' + E + '"' + N + '/>';
    var by = cy + 11 * k;
    if (bouche === 'o') s += '<ellipse cx="' + cx + '" cy="' + (by + 2 * k) + '" rx="' + (6 * k) + '" ry="' + (8 * k) + '" fill="#b5485a"/>';
    else if (bouche === 't') s += '<path d="M' + (cx - 8 * k) + ' ' + (by + 4 * k) + 'q' + (8 * k) + '-' + (8 * k) + ' ' + (16 * k) + ' 0"' + L + '/>';
    else if (bouche === 'p') s += '<path d="M' + (cx - 7 * k) + ' ' + (by + 1 * k) + 'h' + (14 * k) + '"' + L + '/>';
    else s += '<path d="M' + (cx - 9 * k) + ' ' + by + 'q' + (9 * k) + ' ' + (10 * k) + ' ' + (18 * k) + ' 0"' + L + '/>';
    s += '<circle cx="' + (cx - 17 * k) + '" cy="' + (cy + 7 * k) + '" r="' + (4 * k) + '" fill="#ffb3a3"' + N + '/><circle cx="' + (cx + 17 * k) + '" cy="' + (cy + 7 * k) + '" r="' + (4 * k) + '" fill="#ffb3a3"' + N + '/>';
    return s;
  }
  // une tête de profil qui penche : en avant (r > 0) ou en arrière (r < 0)
  function profil(r, pince) {
    return '<path d="M20 100q0-24 30-24t30 24z" fill="' + EAU + '"/><g transform="rotate(' + r + ' 50 74)">' +
      '<rect x="43" y="62" width="14" height="16" fill="' + P + '"/><circle cx="50" cy="42" r="24" fill="' + P + '"/><path d="M72 38q11 5 1 11" fill="' + P + '"/>' +
      '<path d="M26 44a24 24 0 0 1 42-18q-14-1-22 7t-20 11z" fill="' + CH + '"/><circle cx="60" cy="38" r="2.6" fill="' + E + '"' + N + '/><path d="M60 55q5 2 9-1"' + L + '/>' +
      (pince ? '<path d="M96 96q0-30-12-44" fill="none" stroke="' + E + '" stroke-width="15"/><path d="M96 96q0-30-12-44" fill="none" stroke="' + EAU + '" stroke-width="8"/><circle cx="81" cy="46" r="8" fill="' + P + '"/>' : '') + '</g>';
  }
  function dent(triste) {
    return '<path d="M26 34c0-18 16-20 24-13 8-7 24-5 24 13 0 16-7 22-9 40-1 9-9 9-10 0l-5-18-5 18c-1 9-9 9-10 0-2-18-9-24-9-40z" fill="#fff"/>' +
      (triste ? '<circle cx="62" cy="34" r="7" fill="#8a6b4a"/><circle cx="36" cy="42" r="2.6" fill="' + E + '"' + N + '/><circle cx="50" cy="42" r="2.6" fill="' + E + '"' + N + '/><path d="M36 54q7-6 14 0"' + L + '/>'
        : '<circle cx="40" cy="38" r="2.8" fill="' + E + '"' + N + '/><circle cx="60" cy="38" r="2.8" fill="' + E + '"' + N + '/><path d="M40 47q10 9 20 0"' + L + '/><path d="M78 16v10M73 21h10"' + L + ' stroke="' + SOLEIL + '"/>');
  }
  function bol(couleur, dedans) { return dedans + '<path d="M12 48h76q0 36-38 36T12 48z" fill="' + couleur + '"/><path d="M36 84h28v6H36z" fill="' + couleur + '"/>'; }
  function calendrier(pleins) {
    var s = '<rect x="14" y="20" width="72" height="66" rx="8" fill="#fff"/><path d="M14 36h72V28a8 8 0 0 0-8-8H22a8 8 0 0 0-8 8z" fill="' + CORAIL + '"/><path d="M32 12v14M68 12v14"' + L + '/>';
    for (var i = 0; i < 6; i++) s += '<circle cx="' + (30 + (i % 3) * 20) + '" cy="' + (52 + Math.floor(i / 3) * 20) + '" r="6.5" fill="' + (pleins.indexOf(i) >= 0 ? MENTHE : '#e3edf0') + '"' + N + '/>';
    return s;
  }

  var I = {
    // ── l'hygiène
    robinet: '<path d="M14 32h38a18 18 0 0 1 18 18v6H54v-4a4 4 0 0 0-4-4H14z" fill="#c9d6de"/><rect x="30" y="16" width="10" height="16" fill="#9fb3bf"/><rect x="21" y="9" width="28" height="9" rx="4.5" fill="' + CORAIL + '"/>' + gouttes([[62, 62], [62, 80]]),
    savon: '<rect x="18" y="50" width="64" height="34" rx="15" fill="#ff9fb0"/><path d="M32 62h24"' + L + ' stroke="#fff" stroke-width="5"/>' + bulles([[32, 30, 11], [57, 22, 7], [72, 38, 6]]),
    mainsMousse: main(34, 58, 1.15, 28) + main(66, 58, 1.15, -28, true) + bulles([[50, 26, 10], [30, 22, 6], [70, 20, 7], [50, 52, 8], [84, 44, 5], [16, 44, 5]]),
    rincer: '<path d="M30 4h40v14H30z" fill="#c9d6de"/>' + gouttes([[38, 22], [50, 26], [62, 22]]) + main(50, 68, 1.2, 0),
    serviette: '<path d="M22 14h56v64q-7 8-14 0t-14 0-14 0-14 0z" fill="' + MENTHE + '"/><path d="M22 30h56M22 40h56"' + L + ' stroke="#fff" stroke-width="5"/><path d="M14 14h72"' + L + ' stroke-width="6"/>',
    mainsSales: main(50, 54, 1.7, 0) + '<g fill="#9b7b55"' + N + '><circle cx="42" cy="58" r="6"/><circle cx="62" cy="72" r="5"/><circle cx="58" cy="30" r="4"/><circle cx="36" cy="80" r="4"/></g><g fill="#8fd25e" stroke-width="2"><circle cx="60" cy="52" r="6"/><circle cx="44" cy="34" r="4.5"/></g>',
    microbe: '<g fill="#9bdc6a"><path d="M50 14v12M50 78v12M12 52h12M76 52h12M23 25l9 9M68 70l9 9M77 25l-9 9M32 70l-9 9"' + L + '/><circle cx="50" cy="12" r="5"/><circle cx="50" cy="92" r="5"/><circle cx="10" cy="52" r="5"/><circle cx="90" cy="52" r="5"/><circle cx="21" cy="23" r="5"/><circle cx="79" cy="81" r="5"/><circle cx="79" cy="23" r="5"/><circle cx="21" cy="81" r="5"/><circle cx="50" cy="52" r="27"/></g><circle cx="40" cy="46" r="7" fill="#fff"/><circle cx="60" cy="46" r="7" fill="#fff"/><circle cx="41" cy="47" r="3" fill="' + E + '"' + N + '/><circle cx="61" cy="47" r="3" fill="' + E + '"' + N + '/><path d="M38 62q12 10 24 0"' + L + '/>',
    mouchoir: '<path d="M32 40q2-22 10-26 4 10 10 4 8 6 16 22z" fill="#fff"/><rect x="12" y="40" width="76" height="44" rx="8" fill="' + EAU + '"/><ellipse cx="50" cy="42" rx="22" ry="5" fill="' + E + '"/>',
    toilettes: '<rect x="56" y="12" width="26" height="42" rx="6" fill="#fff"/><path d="M16 50h56q0 24-22 26l4 14H30l2-14Q16 72 16 50z" fill="#fff"/><rect x="12" y="44" width="62" height="9" rx="4.5" fill="#c9d6de"/><circle cx="69" cy="24" r="3" fill="' + EAU + '"/>',
    coude: '<path d="M10 100q0-26 40-26t40 26z" fill="' + CORAIL + '"/>' + visage(50, 40, 30, 'u', 'p') + '<path d="M92 96Q84 62 40 62" fill="none" stroke-width="25"/><path d="M92 96Q84 62 40 62" fill="none" stroke="' + CORAIL + '" stroke-width="18"/><path d="M8 30l8 4M6 44h9M10 58l8-3"' + L + ' stroke="' + EAU + '"/>',
    // ── les dents
    brosse: '<g transform="rotate(-35 50 50)"><rect x="6" y="46" width="88" height="11" rx="5.5" fill="' + EAU + '"/><rect x="62" y="30" width="28" height="17" rx="3" fill="#fff"/><path d="M69 30v16M76 30v16M83 30v16"' + L + ' stroke-width="2"/><path d="M64 30q4-10 12-6t12-2q2 8-4 8z" fill="#8fe0c8"/></g>',
    dentifrice: '<g transform="rotate(-30 50 50)"><path d="M18 34h52l8 8v16l-8 8H18z" fill="#fff"/><path d="M18 34h14v32H18z" fill="' + MENTHE + '"/><rect x="78" y="43" width="12" height="14" rx="2" fill="' + CORAIL + '"/><path d="M42 50h22"' + L + ' stroke="' + MENTHE + '" stroke-width="6"/></g>',
    petitPois: '<g transform="rotate(-35 50 50)"><rect x="2" y="50" width="92" height="12" rx="6" fill="' + EAU + '"/><rect x="50" y="34" width="40" height="17" rx="3" fill="#fff"/><path d="M60 34v16M70 34v16M80 34v16"' + L + ' stroke-width="2"/><circle cx="70" cy="28" r="7" fill="#8fe0c8"/></g>',
    grosDentifrice: '<g transform="rotate(-35 50 50)"><rect x="2" y="50" width="92" height="12" rx="6" fill="' + EAU + '"/><rect x="50" y="34" width="40" height="17" rx="3" fill="#fff"/><path d="M48 34q-2-14 10-12 4-12 14-4 12-6 14 6 10 2 4 10z" fill="#8fe0c8"/></g>',
    dent: dent(false),
    carie: dent(true),
    bonbon: '<path d="M30 50L8 34v32zM70 50l22-16v32z" fill="' + SOLEIL + '"/><circle cx="50" cy="50" r="23" fill="' + CORAIL + '"/><path d="M36 40q14-6 22 6t-8 20"' + L + ' stroke="#fff" stroke-width="5"/>',
    gateau: '<path d="M22 52h56l-7 36H29z" fill="' + EAU + '"/><path d="M36 54l4 32M50 54v32M64 54l-4 32"' + L + ' stroke-width="2"/><path d="M18 54q-4-18 14-20 2-14 18-14t18 14q18 2 14 20z" fill="#ffc0d0"/><circle cx="50" cy="16" r="7" fill="' + CORAIL + '"/>',
    soda: '<path d="M62 8L54 30"' + L + ' stroke-width="5"/><path d="M28 30h44l-5 58H33z" fill="#b5674a"/><path d="M26 30h48" stroke-width="6"' + L + '/><g fill="#fff"' + N + '><circle cx="44" cy="48" r="4"/><circle cx="57" cy="60" r="3"/><circle cx="46" cy="72" r="3.5"/><circle cx="58" cy="42" r="2.5"/></g>',
    verre: '<path d="M26 14h48l-6 74H32z" fill="#f2fbff"/><path d="M29 38h42l-4 48H33z" fill="' + EAU + '"' + N + '/><path d="M26 14h48l-6 74H32z"' + L + '/><path d="M38 48v22"' + L + ' stroke="#fff" stroke-width="4"/>',
    gourde: '<rect x="40" y="6" width="20" height="14" rx="4" fill="' + CORAIL + '"/><path d="M34 20h32q8 6 8 16v46a8 8 0 0 1-8 8H34a8 8 0 0 1-8-8V36q0-10 8-16z" fill="' + EAU + '"/><path d="M26 50h48v20H26z" fill="#fff"/>' + '<path d="M50 53c-4 5-5 7-5 9a5 5 0 0 0 10 0c0-2-1-4-5-9z" fill="' + EAU + '" stroke-width="2"/>',
    matinSoir: '<circle cx="32" cy="50" r="15" fill="' + SOLEIL + '"/><path d="M32 22v6M32 72v6M4 50h6M12 30l5 5M52 30l-5 5M12 70l5-5M52 70l-5-5"' + L + '/><path d="M82 30a22 22 0 1 0 12 36 18 18 0 0 1-12-36z" fill="#fff3b8"/>',
    // ── le sommeil
    lit: '<rect x="8" y="26" width="10" height="60" rx="3" fill="' + B + '"/><rect x="84" y="46" width="9" height="40" rx="3" fill="' + B + '"/><rect x="16" y="54" width="70" height="22" rx="4" fill="#fff"/><rect x="20" y="42" width="26" height="16" rx="8" fill="#fff"/><path d="M44 54h42v22H44z" fill="' + EAU + '"/><path d="M52 62h8M68 68h8"' + L + ' stroke="#fff" stroke-width="4"/>',
    dormir: '<rect x="6" y="40" width="10" height="48" rx="3" fill="' + B + '"/><rect x="14" y="62" width="78" height="20" rx="4" fill="#fff"/><rect x="16" y="50" width="34" height="16" rx="8" fill="#fff"/>' + visage(34, 50, 15, 'u', 's') + '<path d="M40 62h52v20H40z" fill="#8fa8e8"/><path d="M62 30h12l-12 14h12M80 12h9l-9 11h9"' + L + '/>',
    lune: '<path d="M62 12a38 38 0 1 0 26 58 32 32 0 0 1-26-58z" fill="#fff3b8"/><path d="M78 22v12M72 28h12M90 44v8M86 48h8"' + L + ' stroke="' + SOLEIL + '"/>',
    livre: '<path d="M50 26q-18-10-40-6v56q22-4 40 6 18-10 40-6V20q-22-4-40 6z" fill="#fff"/><path d="M50 26v56"' + L + '/><path d="M18 36q12-2 24 3M18 50q12-2 24 3M58 39q12-5 24-3M58 53q12-5 24-3"' + L + ' stroke="' + EAU + '" stroke-width="3"/><path d="M4 80q24-4 46 8 22-12 46-8" fill="none" stroke="' + CORAIL + '" stroke-width="5"/>',
    tablette: '<rect x="10" y="22" width="80" height="58" rx="9" fill="' + E + '"/><rect x="18" y="29" width="64" height="44" rx="3" fill="#bfe9ff"/><path d="M43 40l18 11-18 11z" fill="#fff"/>',
    pyjama: '<path d="M30 14l-22 14 8 18 12-6v46h44V40l12 6 8-18-22-14q-10 10-20 0z" fill="#b9a8f0"/><path d="M30 52h40M30 68h40"' + L + ' stroke="#fff" stroke-width="5"/><path d="M82 18a10 10 0 1 0 8 14 8 8 0 0 1-8-14z" fill="' + SOLEIL + '" stroke-width="2.5"/>',
    doudou: '<ellipse cx="36" cy="22" rx="8" ry="18" fill="#e9c9b0" transform="rotate(-12 36 22)"/><ellipse cx="64" cy="22" rx="8" ry="18" fill="#e9c9b0" transform="rotate(12 64 22)"/><ellipse cx="50" cy="76" rx="22" ry="18" fill="#e9c9b0"/><circle cx="50" cy="48" r="21" fill="#e9c9b0"/><circle cx="42" cy="46" r="2.8" fill="' + E + '"' + N + '/><circle cx="58" cy="46" r="2.8" fill="' + E + '"' + N + '/><path d="M46 55q4 4 8 0"' + L + '/><ellipse cx="50" cy="78" rx="10" ry="8" fill="#fff"/>',
    forme: visage(50, 54, 32, 'u', 's') + '<path d="M86 8v14M79 15h14M12 14v10M7 19h10"' + L + ' stroke="' + SOLEIL + '"/>',
    fatigue: visage(50, 54, 32, '-', 'o') + '<path d="M30 60q4 3 8 0M62 60q4 3 8 0"' + L + ' stroke="#b9a8f0" stroke-width="3"/>',
    // ── bouger
    ballon: '<circle cx="50" cy="52" r="36" fill="#fff"/><path d="M50 16q-22 36 0 72 22-36 0-72z" fill="' + CORAIL + '"/><path d="M17 38q33 14 66 0M17 66q33-14 66 0"' + L + '/>',
    velo: '<circle cx="24" cy="66" r="18" fill="#fff"/><circle cx="76" cy="66" r="18" fill="#fff"/><path d="M24 66l16-30h28l8 30M40 36l16 30h20M56 66l12-30M34 30h12M64 28h12"' + L + ' stroke="' + CORAIL + '" stroke-width="5"/><path d="M24 66l16-30h28l8 30M40 36l16 30"' + L + ' stroke-width="1.5"/>',
    casque: '<path d="M10 62q0-44 40-44t40 44z" fill="' + CORAIL + '"/><path d="M28 30q6 14 4 32M50 22v40M72 30q-6 14-4 32"' + L + ' stroke="#fff" stroke-width="5"/><path d="M6 62h88v8H6z" fill="' + E + '"/><path d="M24 70q4 18 26 18"' + L + '/>',
    courir: '<path d="M8 66q0-14 12-22l14 8 14-22 12 4q0 18 22 22 10 2 10 12v8H8z" fill="' + MENTHE + '"/><path d="M8 68h84v8H8z" fill="#fff"/><path d="M40 42l8 6M46 34l8 6"' + L + ' stroke="#fff"/><path d="M2 40h14M0 54h10"' + L + '/>',
    ecran: '<rect x="12" y="10" width="76" height="50" rx="6" fill="' + E + '"/><rect x="19" y="17" width="62" height="36" rx="2" fill="#bfe9ff"/><path d="M44 60v8M56 60v8M34 68h32"' + L + '/><path d="M18 92V80q0-6 6-6h52q6 0 6 6v12z" fill="#b9a8f0"/><path d="M10 92h80"' + L + '/>',
    // ── manger
    pomme: '<path d="M50 30q-14-10-26 0t-6 34q8 26 22 22 6-2 10 0 6-2 10 0 14 4 22-22 6-24-6-34t-26 0z" fill="#f2584e"/><path d="M50 30q0-12 6-18"' + L + '/><path d="M56 18q12-10 20-2-10 10-20 2z" fill="#7cc95b"/><path d="M30 46q-2 10 2 18"' + L + ' stroke="#fff" stroke-width="4"/>',
    banane: '<path d="M18 26q4 44 44 52 16 2 24-10-36 4-56-44l-6-8z" fill="#ffd84a"/><path d="M18 26l-4-10h8l2 8"' + L + '/><path d="M30 44q14 24 40 28"' + L + ' stroke-width="2"/>',
    carotte: '<path d="M52 36q-8-22-2-28 8 6 8 26M64 38q6-18 18-18-2 14-12 22M40 40Q30 24 18 26q0 12 14 20" fill="#7cc95b"/><path d="M30 46q22-18 40 0Q64 78 50 94 36 78 30 46z" fill="#ff9a3c"/><path d="M40 56h10M52 68h8M44 78h8"' + L + ' stroke-width="2.5"/>',
    brocoli: '<path d="M42 56h16l4 34H38z" fill="#b6dd7a"/><circle cx="30" cy="46" r="17" fill="#4caf50"/><circle cx="70" cy="46" r="17" fill="#4caf50"/><circle cx="50" cy="30" r="19" fill="#4caf50"/><circle cx="50" cy="52" r="13" fill="#4caf50"' + N + '/><path d="M42 26q6-6 14-2M24 44q4-4 8-2"' + L + ' stroke="#b6dd7a" stroke-width="3"/>',
    tomate: '<circle cx="50" cy="56" r="34" fill="#f2584e"/><path d="M50 26l-14-8 6 12-14 2 14 6-4 12 12-10 12 10-4-12 14-6-14-2 6-12z" fill="#4caf50"/><path d="M28 58q0 12 8 18"' + L + ' stroke="#fff" stroke-width="4"/>',
    haricots: '<path d="M14 30q30 4 56 44 6 10 14 8-2-22-58-58z" fill="#6cc24a"/><path d="M10 56q30-8 60 20 8 6 14 2-12-28-70-30z" fill="#8fd25e"/><path d="M86 14Q60 30 40 80q-2 8 4 12 20-20 44-72z" fill="#6cc24a"/>',
    salade: '<path d="M50 92Q8 88 10 46q10-8 18 2-2-22 22-32 24 10 22 32 8-10 18-2 2 42-40 46z" fill="#9bdc6a"/><path d="M50 90V34M50 70q-14-4-22-18M50 62q14-4 20-16"' + L + ' stroke="#5aa83a"/>',
    pain: '<g transform="rotate(-28 50 50)"><rect x="4" y="34" width="92" height="32" rx="16" fill="#e7b36a"/><path d="M26 38l8 14M44 38l8 14M62 38l8 14"' + L + ' stroke="#fbe3b5" stroke-width="5"/></g>',
    pates: bol('#fff', '<path d="M18 48q-4-22 14-24t18 10q2-16 18-14t14 28z" fill="#ffd978"/><path d="M28 38q8-8 14 2M54 32q10-6 16 6M38 44q10-6 20 0"' + L + ' stroke-width="2.5"/>'),
    riz: bol(EAU, '<path d="M14 48q4-26 36-26t36 26z" fill="#fff"/><path d="M30 38h6M46 32h6M60 40h6M40 44h6M68 34h4"' + L + ' stroke-width="2.5"/>'),
    patate: '<path d="M14 56q-2-26 26-32t44 12-2 44-38 8T14 56z" fill="#d9b382"/><g fill="#a8824f"' + N + '><circle cx="36" cy="44" r="3"/><circle cx="60" cy="38" r="2.5"/><circle cx="68" cy="62" r="3"/><circle cx="42" cy="68" r="2.5"/></g>',
    lait: '<path d="M38 6h24v14q10 8 10 22v44a6 6 0 0 1-6 6H34a6 6 0 0 1-6-6V42q0-14 10-22z" fill="#fff"/><rect x="36" y="4" width="28" height="10" rx="3" fill="' + EAU + '"/><path d="M28 50h44v22H28z" fill="' + EAU + '"/><path d="M40 61h20"' + L + ' stroke="#fff" stroke-width="5"/>',
    yaourt: '<path d="M22 34h56l-7 52H29z" fill="#fff"/><path d="M16 26h68v10H16z" fill="' + EAU + '"/><path d="M27 52h46l-2 16H29z" fill="#ffc0d0"' + N + '/><path d="M60 26L84 6"' + L + ' stroke="#9fb3bf" stroke-width="6"/><path d="M22 34h56l-7 52H29z"' + L + '/>',
    fromage: '<path d="M8 62L78 26q14 10 14 36z" fill="#ffd84a"/><path d="M8 62h84v22H8z" fill="#ffc22e"/><circle cx="34" cy="72" r="5" fill="#e79a00"/><circle cx="64" cy="74" r="4" fill="#e79a00"/><circle cx="62" cy="48" r="5" fill="#ffc22e"/>',
    poisson: '<path d="M72 50l20-18v36z" fill="#5db6e8"/><path d="M8 50q14-26 40-24t30 24q-6 22-30 24T8 50z" fill="#8fd0f5"/><circle cx="28" cy="44" r="4" fill="' + E + '"' + N + '/><path d="M44 34q8 16 0 32M56 38q5 12 0 24"' + L + ' stroke-width="2.5"/>',
    oeuf: '<path d="M50 8q-22 0-26 36 0 26 26 26t26-26Q72 8 50 8z" fill="#fff6e6"/><path d="M22 52q4 20 28 20t28-20q0 30-18 34l6 8H34l6-8q-18-4-18-34z" fill="' + EAU + '"/><path d="M40 26q-4 6-4 14"' + L + ' stroke="#f0d9b8" stroke-width="4"/>',
    poulet: '<path d="M16 34q14-22 40-14t24 34-34 22-30-42z" fill="#d98a4a"/><path d="M62 66l14 14" fill="none" stroke-width="13"/><path d="M62 66l14 14" fill="none" stroke="#fff6e6" stroke-width="7"/><circle cx="84" cy="78" r="6" fill="#fff6e6"/><circle cx="76" cy="88" r="6" fill="#fff6e6"/><path d="M30 38q10-8 22-4"' + L + ' stroke="#f0b47c" stroke-width="4"/>',
    chips: '<path d="M22 14q8 6 14 0 6 6 14 0 8 6 14 0 6 6 14 0l-6 76H28z" fill="' + SOLEIL + '"/><ellipse cx="50" cy="52" rx="16" ry="11" fill="#fff6c8"/><path d="M40 50q10 8 20 0"' + L + ' stroke-width="2.5"/>',
    // ── le soleil
    soleil: '<path d="M50 4v14M50 82v14M4 50h14M82 50h14M17 17l10 10M73 73l10 10M83 17L73 27M27 73L17 83"' + L + ' stroke="#f0a400" stroke-width="5"/><circle cx="50" cy="50" r="24" fill="' + SOLEIL + '"/>',
    chapeau: '<ellipse cx="50" cy="66" rx="46" ry="14" fill="#f4d58a"/><path d="M22 64q0-42 28-42t28 42q-28 10-56 0z" fill="#f4d58a"/><path d="M23 54q27 9 54 0l1 10q-28 10-56 0z" fill="' + CORAIL + '"/>',
    lunettes: '<path d="M6 34q-2-14 10-16M94 34q2-14-10-16M42 48q8-6 16 0"' + L + '/><rect x="6" y="34" width="38" height="30" rx="13" fill="#3a4c6b"/><rect x="56" y="34" width="38" height="30" rx="13" fill="#3a4c6b"/><path d="M14 46q4-6 12-6M64 46q4-6 12-6"' + L + ' stroke="#fff" stroke-width="3"/>',
    creme: '<rect x="38" y="6" width="24" height="14" rx="3" fill="#fff"/><path d="M30 20h40l6 62a8 8 0 0 1-8 8H32a8 8 0 0 1-8-8z" fill="#ffb347"/><circle cx="50" cy="56" r="11" fill="' + SOLEIL + '"/><path d="M50 36v5M50 71v5M30 56h5M65 56h5M36 42l4 4M64 42l-4 4M36 70l4-4M64 70l-4-4"' + L + ' stroke="#fff" stroke-width="3"/>',
    tshirt: '<path d="M32 14L6 30l10 20 12-6v42h44V44l12 6 10-20-26-16q-18 12-36 0z" fill="' + MENTHE + '"/><path d="M32 14q18 14 36 0"' + L + '/>',
    parasol: '<path d="M50 20v72"' + L + ' stroke-width="5"/><path d="M4 52Q8 10 50 10t46 42q-11-10-23 0-11-10-23 0-11-10-23 0-11-10-23 0z" fill="' + CORAIL + '"/><path d="M27 52q4-34 23-42 19 8 23 42-11-10-23 0-11-10-23 0z" fill="#fff"/><path d="M30 92h40"' + L + '/>',
    pleinSoleil: '<path d="M30 2v9M30 49v9M2 30h9M49 30h9M10 10l7 7M50 10l-7 7M10 50l7-7"' + L + ' stroke="#f0a400" stroke-width="4"/><circle cx="30" cy="30" r="16" fill="' + SOLEIL + '"/>' + '<circle cx="60" cy="66" r="27" fill="#ffb09c"/><path d="M33 62a27 27 0 0 1 54 0q-14-12-27-9t-27 9z" fill="' + CH + '"/><path d="M46 64h8M66 64h8M52 80q8-6 16 0"' + L + '/>',
    nuage: '<circle cx="74" cy="30" r="16" fill="' + SOLEIL + '"/><path d="M26 82a18 18 0 0 1-2-36 24 24 0 0 1 46-4 20 20 0 0 1 6 40z" fill="#fff"/>',
    bonnet: '<circle cx="50" cy="16" r="11" fill="#fff"/><path d="M16 70q0-46 34-46t34 46z" fill="' + EAU + '"/><rect x="10" y="64" width="80" height="20" rx="10" fill="#fff"/><path d="M30 44l8 8 8-8 8 8 8-8 8 8"' + L + ' stroke="#fff" stroke-width="4"/>',
    // ── les premiers gestes
    pansement: '<g transform="rotate(-35 50 50)"><rect x="4" y="32" width="92" height="36" rx="18" fill="#f3c9a0"/><rect x="34" y="32" width="32" height="36" fill="#fff6e6"/><g fill="' + E + '"' + N + '><circle cx="14" cy="42" r="2"/><circle cx="14" cy="58" r="2"/><circle cx="24" cy="50" r="2"/><circle cx="86" cy="42" r="2"/><circle cx="86" cy="58" r="2"/><circle cx="76" cy="50" r="2"/></g></g>',
    adulte: '<path d="M10 100q0-30 40-30t40 30z" fill="' + MENTHE + '"/>' + visage(50, 42, 30, 'o', 's', '#3d2b1f') + '<circle cx="50" cy="10" r="9" fill="#3d2b1f"/><rect x="29" y="33" width="17" height="13" rx="5"' + L + ' stroke-width="2.5"/><rect x="54" y="33" width="17" height="13" rx="5"' + L + ' stroke-width="2.5"/><path d="M46 39h8"' + L + ' stroke-width="2.5"/>',
    prevenir: '<path d="M44 100q0-24 26-24t26 24z" fill="' + MENTHE + '"/>' + visage(70, 52, 23, 'o', 's', '#3d2b1f') + '<path d="M2 100q0-16 18-16t18 16z" fill="' + CORAIL + '"/>' + visage(20, 68, 15, 'o', 'o') + '<path d="M8 8h34a6 6 0 0 1 6 6v18a6 6 0 0 1-6 6H26l-8 9v-9H8a6 6 0 0 1-6-6V14a6 6 0 0 1 6-6z" fill="#fff"/><path d="M25 14v12"' + L + ' stroke="' + CORAIL + '" stroke-width="5"/><circle cx="25" cy="33" r="2.5" fill="' + CORAIL + '"' + N + '/>',
    telephone: '<rect x="26" y="6" width="48" height="88" rx="10" fill="' + E + '"/><rect x="32" y="16" width="36" height="62" rx="3" fill="#dff7ee"/><circle cx="50" cy="47" r="14" fill="' + MENTHE + '"/><path d="M43 42q0 12 12 12l3-4-5-3-2 2q-3-1-4-4l2-2-3-5z" fill="#fff"' + N + '/><circle cx="50" cy="86" r="3" fill="#fff"' + N + '/>',
    nezAvant: profil(24, true) + '<path d="M16 16q-10 14-2 28m-8-6l8 8 5-10"' + L + ' stroke="' + MENTHE + '" stroke-width="4"/>',
    nezArriere: profil(-32, false) + '<path d="M86 60q12-14 4-30m9 6l-10-8-4 11"' + L + ' stroke="' + CORAIL + '" stroke-width="4"/>',
    glacon: '<path d="M14 40l24-10 22 10v26L38 78 14 66z" fill="#d6f1ff"/><path d="M14 40l24 10 22-10M38 50v28"' + L + '/><path d="M52 62l20-8 18 8v20l-18 10-20-10z" fill="#eaf8ff"/><path d="M52 62l20 8 18-8M72 70v22"' + L + '/><path d="M70 18v16M62 26h16M64 20l12 12M76 20L64 32"' + L + ' stroke="' + EAU + '" stroke-width="3"/>',
    beurre: '<ellipse cx="50" cy="76" rx="44" ry="12" fill="#fff"/><path d="M20 44l14-12h46v28L66 72H20z" fill="#ffe27a"/><path d="M20 44h46l14-12M66 44v28"' + L + '/>',
    genou: '<path d="M14 6h38v34q0 10 8 16l22 18q6 6 2 14H50L22 60q-8-8-8-20z" fill="' + P + '"/><path d="M14 6h38v16H14z" fill="' + EAU + '"/><circle cx="34" cy="46" r="13" fill="#ffb3a3" stroke="' + CORAIL + '" stroke-width="2.5" stroke-dasharray="5 4"/><path d="M28 43l12 2M28 49l10 2"' + L + ' stroke="' + CORAIL + '" stroke-width="3"/>',
    eauFraiche: '<path d="M0 12h44a16 16 0 0 1 16 16v6H46v-3a4 4 0 0 0-4-4H0z" fill="#c9d6de"/>' + gouttes([[53, 38], [53, 54]]) + '<g transform="translate(58 82) rotate(-70) scale(1.15)" fill="' + P + '">' + MAIN + '</g><path d="M82 12v16M74 20h16M76 14l12 12M88 14L76 26"' + L + ' stroke="' + EAU + '" stroke-width="3"/>',
    plat: '<path d="M30 30q-6-8 0-14t0-12M50 30q-6-8 0-14t0-12M70 30q-6-8 0-14t0-12"' + L + ' stroke="#9fb3bf"/><path d="M12 44h76v30a12 12 0 0 1-12 12H24a12 12 0 0 1-12-12z" fill="' + CORAIL + '"/><path d="M2 50h10M88 50h10"' + L + ' stroke-width="7"/><rect x="8" y="38" width="84" height="9" rx="4.5" fill="#c9d6de"/>',
    maison: '<path d="M18 48h64v42H18z" fill="#fff6e6"/><path d="M8 50L50 12l42 38z" fill="' + CORAIL + '"/><rect x="42" y="62" width="16" height="28" rx="2" fill="' + B + '"/><rect x="62" y="56" width="13" height="13" fill="' + EAU + '"/><rect x="25" y="56" width="13" height="13" fill="' + EAU + '"/>',
    nomMaison: '<path d="M50 54h44v38H50z" fill="#fff6e6"/><path d="M44 56l28-26 28 26z" fill="' + CORAIL + '"/><rect x="66" y="68" width="12" height="24" fill="' + B + '"/>' + '<path d="M2 100q0-18 20-18t20 18z" fill="' + EAU + '"/>' + visage(22, 62, 18, 'o', 'o') + '<path d="M40 10h30a6 6 0 0 1 6 6v10a6 6 0 0 1-6 6H52l-8 8v-8h-4a6 6 0 0 1-6-6V16a6 6 0 0 1 6-6z" fill="#fff"/><path d="M42 21h26"' + L + ' stroke="' + MENTHE + '" stroke-width="4"/>',
    pompiers: '<path d="M6 40h56v36H6z" fill="#ef4f45"/><path d="M62 50h20l12 14v12H62z" fill="#ef4f45"/><path d="M68 54h12l8 10H68z" fill="#dff3ff"/><path d="M10 32h48M18 26v12M30 26v12M42 26v12M54 26v12"' + L + ' stroke="#c9d6de" stroke-width="3"/><rect x="66" y="40" width="10" height="10" rx="3" fill="' + EAU + '"/><circle cx="26" cy="78" r="10" fill="#fff"/><circle cx="76" cy="78" r="10" fill="#fff"/><path d="M14 56h40"' + L + ' stroke="#fff" stroke-width="5"/>',
    samu: '<path d="M6 34h60v42H6z" fill="#fff"/><path d="M66 46h16l12 16v14H66z" fill="#fff"/><path d="M70 50h10l8 12H70z" fill="#dff3ff"/><rect x="38" y="24" width="12" height="10" rx="3" fill="' + EAU + '"/><circle cx="26" cy="78" r="10" fill="#c9d6de"/><circle cx="76" cy="78" r="10" fill="#c9d6de"/><path d="M36 44c-6-8-18-2-12 8l12 12 12-12c6-10-6-16-12-8z" fill="' + CORAIL + '"/>',
    europe: '<circle cx="50" cy="50" r="44" fill="#3b5fc4"/><g fill="' + SOLEIL + '"' + N + '>' + [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11].map(function (i) { var a = i * Math.PI / 6; return '<circle cx="' + (50 + 33 * Math.sin(a)).toFixed(1) + '" cy="' + (50 - 33 * Math.cos(a)).toFixed(1) + '" r="4"/>'; }).join('') + '</g><text x="50" y="60" text-anchor="middle" font-family="Baloo 2, sans-serif" font-weight="800" font-size="27" fill="#fff"' + N + '>112</text>',
    blague: visage(44, 56, 30, 'u', 'o') + '<rect x="70" y="8" width="24" height="40" rx="5" fill="' + E + '"/><rect x="74" y="14" width="16" height="24" fill="#dff7ee"/><path d="M8 14l8 6M20 4l4 9M2 30l9 1"' + L + ' stroke="' + SOLEIL + '"/>',
    evanoui: '<path d="M4 84h92"' + L + ' stroke="#9fb3bf" stroke-width="5"/><rect x="38" y="58" width="56" height="24" rx="12" fill="#b9a8f0"/>' + '<g transform="rotate(-90 24 62)">' + visage(24, 62, 19, '-', 'p', '#c9d6de') + '</g><path d="M62 20q-10 0-10 9t10 9q0 6 6 8-2-4-1-8 9 0 9-9t-10-9z" fill="#fff"/><path d="M60 26q4-3 5 1t-4 4"' + L + ' stroke-width="2.5"/>',
    fumee: '<path d="M22 54h50v38H22z" fill="#fff6e6"/><path d="M14 56l33-28 33 28z" fill="' + CORAIL + '"/><rect x="40" y="68" width="14" height="24" fill="' + B + '"/><g fill="#c9d1d6"><circle cx="70" cy="34" r="10"/><circle cx="80" cy="20" r="12"/><circle cx="66" cy="12" r="9"/></g>',
    // ── les médicaments, les produits de la maison, le vaccin
    medicament: '<rect x="12" y="16" width="76" height="68" rx="9" fill="#dfe8ed"/><g><circle cx="32" cy="38" r="9" fill="' + CORAIL + '"/><circle cx="56" cy="38" r="9" fill="' + SOLEIL + '"/><circle cx="32" cy="64" r="9" fill="' + SOLEIL + '"/><circle cx="56" cy="64" r="9" fill="' + CORAIL + '"/></g><path d="M74 24v52"' + L + ' stroke="#9fb3bf" stroke-width="3" stroke-dasharray="4 6"/>',
    sirop: '<rect x="36" y="6" width="28" height="15" rx="4" fill="#fff"/><path d="M40 21h20v8q14 5 14 18v37a8 8 0 0 1-8 8H34a8 8 0 0 1-8-8V47q0-13 14-18z" fill="#b5674a"/><rect x="26" y="50" width="48" height="26" fill="#fff"/><path d="M50 55v16M42 63h16"' + L + ' stroke="' + MENTHE + '" stroke-width="6"/>',
    menager: '<path d="M34 8h30q8 0 8 8v6H34z" fill="' + CORAIL + '"/><path d="M38 22q0 12-6 16"' + L + ' stroke-width="5"/><path d="M46 22h16v14H46z" fill="#fff"/><path d="M46 36h16q14 8 14 22v26a8 8 0 0 1-8 8H40a8 8 0 0 1-8-8V58q0-14 14-22z" fill="' + MENTHE + '"/><rect x="38" y="58" width="32" height="22" rx="4" fill="#fff"/><path d="M45 69h18"' + L + ' stroke="' + MENTHE + '" stroke-width="4"/><g fill="' + EAU + '" stroke-width="2.5"><circle cx="20" cy="14" r="4"/><circle cx="10" cy="24" r="3.5"/><circle cx="10" cy="6" r="3.5"/></g>',
    lessive: '<path d="M10 40q0-10 10-9 14 4 28 0 10-1 10 9-4 12 0 24 0 10-10 9-14-4-28 0-10 1-10-9 4-12 0-24z" fill="#e6f6ff"/><path d="M34 38q-14 0-14 14t14 14z" fill="' + EAU + '"/><path d="M34 38q14 0 14 14T34 66z" fill="' + CORAIL + '"/><path d="M66 12q0-7 6-6 7 2 14 0 6-1 6 6-2 7 0 14 0 7-6 6-7-2-14 0-6 1-6-6 2-7 0-14z" fill="#e6f6ff"/><circle cx="79" cy="19" r="7" fill="' + EAU + '"/><g fill="#fff" stroke-width="2.5"><circle cx="76" cy="58" r="6"/><circle cx="88" cy="74" r="4"/><circle cx="72" cy="82" r="5"/></g>',
    soignant: '<path d="M10 100q0-30 40-30t40 30z" fill="#fff"/>' + visage(50, 42, 30, 'o', 's', '#3d2b1f') + '<path d="M34 73q0 16 14 18M66 73q2 10-3 14"' + L + ' stroke="' + MENTHE + '" stroke-width="5"/><circle cx="52" cy="92" r="5" fill="#dff3ff"/>',
    microbeDort: '<g fill="#cfe8bd"><path d="M50 18v10M50 80v10M14 54h10M76 54h10M25 29l8 8M67 71l8 8M75 29l-8 8M33 71l-8 8"' + L + '/><circle cx="50" cy="54" r="27"/></g><path d="M35 50q5 5 10 0M55 50q5 5 10 0M44 65h12"' + L + '/><path d="M72 6h9l-9 11h9M88 18h7l-7 9h7"' + L + '/>',
    loupe: '<path d="M66 66l24 24" stroke-width="13"' + L + '/><path d="M67 67l22 22" stroke="' + CORAIL + '" stroke-width="7"' + L + '/><circle cx="42" cy="42" r="34" fill="#e6f6ff"/><g fill="#9bdc6a" stroke-width="3"><path d="M42 18v7M42 59v7M18 42h7M59 42h7M25 25l5 5M54 54l5 5M59 25l-5 5M30 54l-5 5"' + L + '/><circle cx="42" cy="42" r="16"/></g><circle cx="36" cy="40" r="2.4" fill="' + E + '"' + N + '/><circle cx="48" cy="40" r="2.4" fill="' + E + '"' + N + '/>',
    bouclier: '<path d="M50 6q18 12 38 12 2 50-38 76Q10 68 12 18 32 18 50 6z" fill="' + MENTHE + '"/><path d="M50 18q13 8 27 9 0 36-27 54z" fill="#8fe0c8"' + N + '/><path d="M34 48l12 13 21-24"' + L + ' stroke="#fff" stroke-width="9"/>',
    // ── les réponses
    bon: '<circle cx="50" cy="50" r="42" fill="#7ed9a6"/><path d="M30 44q6-8 12 0M58 44q6-8 12 0M30 58q20 22 40 0"' + L + ' stroke-width="4.5"/>',
    vrai: '<circle cx="50" cy="50" r="42" fill="#7ed9a6"/><path d="M28 52l15 15 30-32"' + L + ' stroke="#fff" stroke-width="11"/><path d="M28 52l15 15 30-32"' + L + ' stroke-width="4"/>',
    pasbon: '<circle cx="50" cy="50" r="42" fill="#ffb17a"/><circle cx="36" cy="42" r="4.5" fill="' + E + '"' + N + '/><circle cx="64" cy="42" r="4.5" fill="' + E + '"' + N + '/><path d="M32 66q9-8 18 0t18 0"' + L + '/>',
    faux: '<circle cx="50" cy="50" r="42" fill="#ffb17a"/><path d="M32 32l36 36M68 32L32 68"' + L + ' stroke="#fff" stroke-width="11"/><path d="M32 32l36 36M68 32L32 68"' + L + ' stroke-width="4"/>',
    tousLesJours: calendrier([0, 1, 2, 3, 4, 5]),
    parfois: calendrier([4]),
    etoile: '<path d="M50 6l13 28 31 4-23 21 6 31-27-15-27 15 6-31L6 38l31-4z" fill="' + SOLEIL + '"/>',
    cadenas: '<path d="M30 46V32a20 20 0 0 1 40 0v14"' + L + ' stroke-width="7"/><rect x="18" y="44" width="64" height="46" rx="10" fill="#c9d6de"/><circle cx="50" cy="64" r="6" fill="' + E + '"' + N + '/><path d="M50 66v10"' + L + ' stroke-width="5"/>'
  };

  function ico(nom, classe) {
    return '<svg class="ico' + (classe ? ' ' + classe : '') + '" viewBox="0 0 100 100" aria-hidden="true" focusable="false"><g stroke="' + E + '" stroke-width="3.5" stroke-linecap="round" stroke-linejoin="round">' + (I[nom] || '') + '</g></svg>';
  }
  // une image de carte : un pictogramme, ou deux côte à côte
  function image(img) {
    if (!img) return '';
    if (typeof img === 'string') return ico(img);
    return '<span class="duo">' + img.map(function (n) { return ico(n); }).join('') + '</span>';
  }

  // ── Miel, l'ourson docteur
  function ours() {
    return '<svg class="ours" viewBox="0 0 200 236" aria-hidden="true" focusable="false"><g stroke="' + E + '" stroke-width="4" stroke-linecap="round" stroke-linejoin="round">' +
      '<g class="saute">' +
      '<g class="bras"><ellipse cx="164" cy="170" rx="13" ry="28" transform="rotate(-38 164 170)" fill="#fff"/><circle cx="182" cy="146" r="11" fill="' + B + '"/></g>' +
      '<ellipse cx="36" cy="176" rx="13" ry="28" transform="rotate(24 36 176)" fill="#fff"/><circle cx="26" cy="200" r="11" fill="' + B + '"/>' +
      '<path d="M46 234q-10-80 54-84 64 4 54 84z" fill="#fff"/><path d="M100 150v84"' + L + ' stroke="#d5e3e8" stroke-width="3"/>' +
      '<path d="M118 196c-5-7-15-2-10 6l10 10 10-10c5-8-5-13-10-6z" fill="' + CORAIL + '" stroke-width="3"/>' +
      '<path d="M72 152q-8 44 14 50" fill="none" stroke="' + MENTHE + '" stroke-width="6"/><path d="M128 152q4 22-8 30" fill="none" stroke="' + MENTHE + '" stroke-width="6"/><circle cx="88" cy="204" r="9" fill="#dff3ff" stroke-width="3"/>' +
      '<circle cx="48" cy="40" r="22" fill="' + B + '"/><circle cx="152" cy="40" r="22" fill="' + B + '"/><circle cx="48" cy="40" r="10" fill="#f3c9a0"' + N + '/><circle cx="152" cy="40" r="10" fill="#f3c9a0"' + N + '/>' +
      '<ellipse cx="100" cy="92" rx="68" ry="62" fill="' + B + '"/>' +
      '<path d="M38 66q62-34 124 0" fill="none" stroke-width="13"/><path d="M38 66q62-34 124 0" fill="none" stroke="' + MENTHE + '" stroke-width="7"/><circle cx="100" cy="46" r="15" fill="#eaf8ff"/><circle cx="100" cy="46" r="5" fill="#c9d6de" stroke-width="2.5"/>' +
      '<ellipse cx="100" cy="114" rx="31" ry="25" fill="#f6dcc0"/><ellipse cx="100" cy="101" rx="11" ry="8" fill="' + E + '"/><path class="bouche" d="M100 109v8m-13 2q13 11 26 0"' + L + '/>' +
      '<g class="yeux"><circle cx="72" cy="86" r="7" fill="' + E + '"' + N + '/><circle cx="128" cy="86" r="7" fill="' + E + '"' + N + '/><circle cx="74" cy="84" r="2.2" fill="#fff"' + N + '/><circle cx="130" cy="84" r="2.2" fill="#fff"' + N + '/></g>' +
      '<circle cx="52" cy="108" r="9" fill="#f29d8a"' + N + ' opacity=".7"/><circle cx="148" cy="108" r="9" fill="#f29d8a"' + N + ' opacity=".7"/>' +
      '</g></g></svg>';
  }

  // ── les grandes scènes à frotter (600 × 420). Chaque tache : x, y, rayon, et un mot pour les 7 ans.
  function grandeMain(x, miroir, dos) {
    return '<g transform="translate(' + x + ' 236) scale(' + (miroir ? -5.6 : 5.6) + ' 5.6)" fill="' + P + '" stroke-width=".7">' +
      '<rect x="-13" y="24" width="26" height="14" fill="' + P + '"/>' + MAIN +
      (dos ? '<g fill="#ffeede" stroke-width=".5"><rect x="-14.5" y="-11" width="5" height="5" rx="2"/><rect x="-6.5" y="-23" width="5" height="5" rx="2"/><rect x="1.5" y="-27" width="5" height="5" rx="2"/><rect x="9.5" y="-17" width="5" height="5" rx="2"/></g>'
        : '<path d="M-9 8q8-7 17 0M-8 15q8 4 15 0" fill="none" stroke="#e8b58c" stroke-width=".6"/>') + '</g>';
  }
  var SCENES = {
    mains: {
      outil: 'savon',
      fond: function () { return '<rect x="0" y="0" width="600" height="420" rx="26" fill="#d9f1fb"' + N + '/><path d="M0 330q150-40 300 0t300 0v64a26 26 0 0 1-26 26H26a26 26 0 0 1-26-26z" fill="#bfe6f7"' + N + '/>' + grandeMain(170, false, false) + grandeMain(430, true, true); },
      taches: [
        { x: 170, y: 290, r: 34, mot: 'la paume' }, { x: 100, y: 172, r: 28, mot: 'entre les doigts' }, { x: 62, y: 286, r: 28, mot: 'le pouce' }, { x: 190, y: 96, r: 28, mot: 'le bout des doigts' },
        { x: 430, y: 280, r: 34, mot: 'le dos de la main' }, { x: 402, y: 104, r: 28, mot: 'les ongles' }, { x: 430, y: 384, r: 24, mot: 'le poignet' }, { x: 498, y: 180, r: 28, mot: 'entre les doigts' },
        { x: 170, y: 384, r: 24, mot: 'le poignet' }, { x: 240, y: 190, r: 28, mot: 'chaque doigt' }
      ]
    },
    dents: {
      outil: 'brosse',
      fond: function () {
        var s = '<rect x="0" y="0" width="600" height="420" rx="26" fill="#ffe9d6"' + N + '/><circle cx="110" cy="210" r="46" fill="#ffc9b8"' + N + '/><circle cx="490" cy="210" r="46" fill="#ffc9b8"' + N + '/>' +
          '<path d="M70 150Q300 40 530 150q20 150-230 230Q50 300 70 150z" fill="#c95468" stroke-width="5"/><path d="M190 290q110-70 220 0-40 62-110 74-70-12-110-74z" fill="#f08a9a" stroke-width="4"/>';
        for (var i = 0; i < 6; i++) {
          s += '<rect x="' + (123 + i * 59) + '" y="' + (106 + Math.abs(2.5 - i) * 9) + '" width="56" height="' + ((i === 0 || i === 5) ? 62 : 78) + '" rx="16" fill="#fff" stroke-width="4"/>';
        }
        for (var j = 0; j < 4; j++) s += '<rect x="' + (182 + j * 59) + '" y="' + (j === 0 || j === 3 ? 252 : 284) + '" width="56" height="56" rx="16" fill="#fff" stroke-width="4"/>';
        return s;
      },
      taches: [
        { x: 151, y: 170, r: 26, mot: 'les dents du fond' }, { x: 210, y: 160, r: 26, mot: 'en haut' }, { x: 269, y: 152, r: 26, mot: 'devant' }, { x: 328, y: 152, r: 26, mot: 'devant' },
        { x: 387, y: 160, r: 26, mot: 'en haut' }, { x: 446, y: 170, r: 26, mot: 'les dents du fond' },
        { x: 210, y: 282, r: 26, mot: 'en bas' }, { x: 269, y: 312, r: 26, mot: 'en bas' }, { x: 328, y: 312, r: 26, mot: 'en bas' }, { x: 387, y: 282, r: 26, mot: 'en bas' }
      ]
    },
    creme: {
      outil: 'creme',
      fond: function () {
        return '<rect x="0" y="0" width="600" height="420" rx="26" fill="#bfe9ff"' + N + '/><circle cx="520" cy="76" r="44" fill="' + SOLEIL + '" stroke="#f0a400"/><path d="M0 340q150-30 300 0t300-8v62a26 26 0 0 1-26 26H26a26 26 0 0 1-26-26z" fill="#ffe7a8"' + N + '/>' +
          '<path d="M128 420V360q0-66 76-70h192q76 4 76 70v60z" fill="' + P + '" stroke-width="5"/><path d="M214 420V320q0-28 30-30h112q30 2 30 30v100z" fill="' + MENTHE + '" stroke-width="5"/>' +
          '<rect x="270" y="248" width="60" height="52" fill="' + P + '" stroke-width="5"/><circle cx="192" cy="170" r="26" fill="' + P + '" stroke-width="5"/><circle cx="408" cy="170" r="26" fill="' + P + '" stroke-width="5"/>' +
          '<circle cx="300" cy="160" r="108" fill="' + P + '" stroke-width="5"/><path d="M194 140a108 108 0 0 1 212 0q-50-50-106-34t-106 34z" fill="' + CH + '" stroke-width="5"/>' +
          '<circle cx="262" cy="160" r="9" fill="' + E + '"' + N + '/><circle cx="338" cy="160" r="9" fill="' + E + '"' + N + '/><path d="M270 218q30 26 60 0" fill="none" stroke-width="5"/>';
      },
      taches: [
        { x: 300, y: 122, r: 26, mot: 'le front' }, { x: 300, y: 186, r: 22, mot: 'le nez' }, { x: 232, y: 206, r: 24, mot: 'les joues' }, { x: 368, y: 206, r: 24, mot: 'les joues' },
        { x: 192, y: 170, r: 22, mot: 'les oreilles' }, { x: 408, y: 170, r: 22, mot: 'les oreilles' }, { x: 300, y: 272, r: 22, mot: 'le cou' },
        { x: 172, y: 330, r: 28, mot: 'les épaules' }, { x: 428, y: 330, r: 28, mot: 'les épaules' }, { x: 164, y: 386, r: 24, mot: 'les bras' }, { x: 436, y: 386, r: 24, mot: 'les bras' }
      ]
    }
  };
  // ce qui recouvre une tache avant qu'on frotte
  function tache(modele, t, i) {
    var s = '<g class="tache" data-i="' + i + '" transform="translate(' + t.x + ' ' + t.y + ')">';
    // le microbe est mis à l'échelle par un groupe à part : la classe « sale » déplace l'origine des transformations (pour
    // l'animation), ce qui décalait le dessin d'une vingtaine de points par rapport à l'endroit à frotter
    if (modele === 'mains') s += '<g transform="scale(' + (t.r / 52) + ') translate(-50 -52)"><g class="sale" stroke="' + E + '" stroke-width="4" stroke-linecap="round" stroke-linejoin="round">' + I.microbe + '</g></g>';
    else if (modele === 'dents') s += '<path class="sale" d="M-22 -4q4-16 16-12t14-2 14 10-4 18-16 8-18-2-6-20z" fill="#e8d36a" stroke="#b89c2a" stroke-width="3"/>';
    else s += '<circle class="sale" r="' + t.r + '" fill="rgba(255,255,255,.35)" stroke="#f0704c" stroke-width="4" stroke-dasharray="9 8"/>';
    s += '<g class="propre">' + (modele === 'creme' ? '<circle r="' + (t.r - 4) + '" fill="#fff" opacity=".78"/>' : '') + '<path d="M0 -15v30M-15 0h30M-10 -10l20 20M10 -10l-20 20" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round"/></g></g>';
    return s;
  }
  function scene(modele) {
    var S = SCENES[modele];
    return '<svg class="grande" viewBox="0 0 600 420" aria-hidden="true" focusable="false"><g stroke="' + E + '" stroke-width="4" stroke-linecap="round" stroke-linejoin="round">' + S.fond() + '</g>' +
      S.taches.map(function (t, i) { return tache(modele, t, i); }).join('') + '<g class="mousse"></g></svg>';
  }

  // l'assiette de la mission « bien manger » : une moitié, deux quarts
  function assiette() {
    return '<svg class="plat" viewBox="0 0 300 300" aria-hidden="true" focusable="false"><g stroke="' + E + '" stroke-width="4" stroke-linecap="round">' +
      '<circle cx="150" cy="150" r="144" fill="#fff"/><circle cx="150" cy="150" r="118" fill="#f4fbfa" stroke="#cfe3e0" stroke-width="3"/>' +
      '<path d="M150 32v236M150 150h118" fill="none" stroke="#9fc7c0" stroke-width="4" stroke-dasharray="2 12"/></g></svg>';
  }

  var api = { I: I, ico: ico, image: image, ours: ours, scene: scene, SCENES: SCENES, assiette: assiette };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Dessins = api;
})(this);
