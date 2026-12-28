/* Les images des grandes cartes : une clé (« g:Japon », « c:levier »…) donne un dessin rond, ou une photo. Rien n'est téléchargé ailleurs que sur le site.
 * Les terres viennent de jeu-tour-du-monde/monde.js (Natural Earth, domaine public). Le globe est une vraie projection : on voit la Terre comme de l'espace, tournée vers l'endroit montré.
 * La Russie est sur deux continents : elle est coupée au méridien 60 degrés est, à peu près l'Oural. Des frontières si petites ne sont qu'indicatives. */
window.IMAGES_CARTES = (function () {
  'use strict';
  var COUL = { Amérique: '#e2643b', Europe: '#3f6fd8', Asie: '#e0a21b', Océanie: '#8a5bd0', Afrique: '#2f9d63', Antarctique: '#f4f8fb' };
  var CODE = { AN: 'Amérique', AM: 'Amérique', EU: 'Europe', AS: 'Asie', OC: 'Océanie', AF: 'Afrique', AQ: 'Antarctique' };
  var VUES = { Amérique: [-85, 12, 1], Europe: [16, 50, 2.3], Asie: [92, 32, 1.15], Océanie: [150, -22, 1.35], Afrique: [18, 3, 1.25] }, terres = null, faits = {};
  function n(x) { return Math.round(x * 10) / 10; }
  // garder d'un anneau ce qui est à l'est (sens 1) ou à l'ouest (-1) d'un méridien
  function couper(l, lim, sens) {
    var r = [], i, a, b, A, B; for (i = 0; i < l.length; i++) { a = l[i]; b = l[(i + 1) % l.length]; A = (a[0] - lim) * sens >= 0; B = (b[0] - lim) * sens >= 0; if (A) r.push(a); if (A !== B) r.push([lim, a[1] + (b[1] - a[1]) * (lim - a[0]) / (b[0] - a[0])]); } return r;
  }
  function lire() {
    if (terres) return terres; terres = []; (window.MONDE || []).forEach(function (p) {
      var a = p[2].map(function (q) { var l = [], i; for (i = 0; i < q.length; i += 2) l.push([q[i] / 10, q[i + 1] / 10]); var x = l.map(function (p) { return p[0]; }); if (p[1] !== 'AQ' && Math.max.apply(0, x) - Math.min.apply(0, x) > 180) l.forEach(function (p) { if (p[0] < 0) p[0] += 360; }); return l; });      // une terre à cheval sur le méridien 180 reste d'un seul morceau
      if (p[1] === 'EU+AS') { terres.push({ nom: p[0], ou: 'Europe', a: a.map(function (l) { return l[0][0] < -100 ? [] : couper(l, 60, -1); }) }); terres.push({ nom: p[0], ou: 'Asie', a: a.map(function (l) { return l[0][0] < -100 ? l : couper(l, 60, 1); }) }); }
      else terres.push({ nom: p[0], ou: CODE[p[1]], a: a });
    }); return terres;
  }
  function melange(c, f) { var v = [1, 3, 5].map(function (i) { return Math.round(parseInt(c.substr(i, 2), 16) * (1 - f) + 255 * f); }); return 'rgb(' + v + ')'; }

  /* ---------- le globe : lon, lat au centre, z le grossissement ---------- */
  function globe(lon, lat, z, clair) {
    var R = 48 * z, L = lon * Math.PI / 180, F = lat * Math.PI / 180, sF = Math.sin(F), cF = Math.cos(F), s = '', k = 'gl' + (globe.n = (globe.n || 0) + 1);
    function xy(p) { var a = p[0] * Math.PI / 180 - L, b = p[1] * Math.PI / 180, c = sF * Math.sin(b) + cF * Math.cos(b) * Math.cos(a), x = Math.cos(b) * Math.sin(a), y = cF * Math.sin(b) - sF * Math.cos(b) * Math.cos(a), h; if (c < 0) { h = Math.hypot(x, y) || 1; x /= h; y /= h; } return [50 + R * x, 50 - R * y, c >= 0]; }
    lire().forEach(function (t) {
      var d = t.a.map(function (l) { var q = l.map(xy); return q.some(function (x) { return x[2]; }) && q.some(function (x) { return x[0] > -20 && x[0] < 120 && x[1] > -20 && x[1] < 120; }) ? 'M' + q.map(function (x) { return n(x[0]) + ' ' + n(x[1]); }).join('L') + 'Z' : ''; }).join('');
      if (!d) return; var v = clair(t); s += '<path d="' + d + '" fill="' + v[0] + '" stroke="' + v[1] + '" stroke-width="' + v[2] + '" stroke-linejoin="round"/>';
    });
    return '<svg viewBox="0 0 100 100" aria-hidden="true"><defs><radialGradient id="' + k + '" cx=".36" cy=".3" r=".8"><stop offset="0" stop-color="#fff" stop-opacity=".34"/><stop offset=".45" stop-color="#fff" stop-opacity="0"/><stop offset="1" stop-color="#0a2a55" stop-opacity=".42"/></radialGradient></defs><rect width="100" height="100" fill="#8fd0f2"/>' + s + '<rect width="100" height="100" fill="url(#' + k + ')"/></svg>';
  }
  function continent(c) { var v = VUES[c]; return globe(v[0], v[1], v[2], function (t) { return t.ou === c ? [COUL[c], melange(COUL[c], 0.45), 0.4] : ['#dfe9d2', '#dfe9d2', 0.3]; }); }
  function boite(nom) {      // le plus grand morceau du pays dit où regarder
    var g = null, m = -1; lire().forEach(function (t) { if (t.nom === nom) t.a.forEach(function (l) { var x = l.map(function (p) { return p[0]; }), y = l.map(function (p) { return p[1]; }), b = [Math.min.apply(0, x), Math.min.apply(0, y), Math.max.apply(0, x), Math.max.apply(0, y), t.ou], a = (b[2] - b[0]) * (b[3] - b[1]); if (a > m) { m = a; g = b; } }); }); return g;
  }
  function pays(nom) {
    var b = boite(nom); if (!b) return ''; var lo = (b[0] + b[2]) / 2, la = (b[1] + b[3]) / 2, d = Math.max((b[2] - b[0]) * Math.cos(la * Math.PI / 180), b[3] - b[1], 1), z = Math.max(1, Math.min(6, 38 / d)), c = COUL[b[4]];
    var s = globe(lo, la, z, function (t) { return t.nom === nom ? [c, '#fff', 1] : t.ou === b[4] ? [melange(c, 0.62), '#fff', 0.35] : ['#dfe9d2', '#fff', 0.3]; });
    return d * 48 * z / 57 < 16 ? s.replace('</svg>', '<circle cx="50" cy="50" r="13" fill="none" stroke="' + c + '" stroke-width="3"/><circle cx="50" cy="50" r="13" fill="none" stroke="#fff" stroke-width="1"/></svg>') : s;      // un tout petit pays, ou une île : un rond l'entoure
  }
  // le monde à plat : un continent touché s'ouvre (data-terre)
  function monde() {
    var s = ''; Object.keys(COUL).forEach(function (c) { s += '<path data-terre="' + c + '" fill="' + COUL[c] + '" stroke="' + COUL[c] + '" stroke-width=".6" stroke-linejoin="round" d="' + lire().filter(function (t) { return t.ou === c; }).map(function (t) { return t.a.map(function (l) { return l.length ? 'M' + l.map(function (p) { return n(p[0]) + ' ' + n(-p[1] * 1.08); }).join('L') + 'Z' : ''; }).join(''); }).join('') + '"/>'; });
    return '<svg class="plat" viewBox="-180 -92 360 184" aria-hidden="true"><rect x="-180" y="-92" width="360" height="184" fill="#a9dcf5"/>' + s + '</svg>';
  }

  // la même terre, sans cadre, pour carte-du-monde.js : seul = un continent en couleur, les autres pâles ; siens = les pays dont on parle, plus foncés
  function fond(seul, siens) {
    function trace(l) { return l.map(function (t) { return t.a.map(function (l) { return l.length ? 'M' + l.map(function (p) { return n(p[0]) + ' ' + n(-p[1] * 1.08); }).join('L') + 'Z' : ''; }).join(''); }).join(''); }
    function chemin(f, l, a) { return '<path fill="' + f + '" stroke="' + (seul ? '#fff' : f) + '" stroke-width="' + (seul ? 1 : 0.6) + '"' + (seul ? ' vector-effect="non-scaling-stroke"' : '') + ' stroke-linejoin="round"' + (a || '') + ' d="' + trace(l) + '"/>'; }
    var s = chemin('#f6f8fb', lire().filter(function (t) { return !COUL[t.ou]; })); Object.keys(COUL).forEach(function (c) { s += chemin(!seul ? COUL[c] : c === seul ? melange(COUL[c], 0.55) : '#e6ecd9', lire().filter(function (t) { return t.ou === c && (!siens || siens.indexOf(t.nom) < 0); }), seul ? '' : ' data-terre="' + c + '"'); });
    if (siens) s += chemin(COUL[seul], lire().filter(function (t) { return t.ou === seul && siens.indexOf(t.nom) >= 0; }));
    return '<svg aria-hidden="true"><g>' + s + '</g></svg>';
  }

  /* ---------- quelques dessins à nous ---------- */
  function c(x, y, r, f, t) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (t === 0 ? '' : ' stroke="#1d2342" stroke-width="2.4"') + '/>'; }
  function p(d, f, w) { return '<path d="' + d + '" fill="' + (f || 'none') + '" stroke="#1d2342" stroke-width="' + (w || 2.4) + '" stroke-linejoin="round" stroke-linecap="round"/>'; }
  function atome(x, y, r, f) { return c(x, y, r, f) + '<circle cx="' + (x - r * 0.35) + '" cy="' + (y - r * 0.38) + '" r="' + r * 0.22 + '" fill="#fff" opacity=".85"/>'; }
  function trio(x, y, z, a) { return '<g transform="translate(' + x + ' ' + y + ') rotate(' + (a || 0) + ') scale(' + z + ')">' + atome(-17, 14, 11, '#f6f8ff') + atome(17, 14, 11, '#f6f8ff') + atome(0, 0, 18, '#e8504a') + '</g>'; }
  function toile(f, x) { return '<svg viewBox="0 0 100 100" aria-hidden="true"><rect width="100" height="100" fill="' + f + '"/>' + x + '</svg>'; }
  function minet(x, y, z, f) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + z + ')">' + p('M-15 -3L-16 -19 -6 -13Q0 -15 6 -13L16 -19 15 -3Q17 14 0 15 -17 14 -15 -3Z', f) + c(-6, -1, 2, '#1d2342', 0) + c(6, -1, 2, '#1d2342', 0) + p('M-2.500 4H2.500L0 7ZM0 7Q-3 11 -6 8M0 7Q3 11 6 8', '#ffa3c0', 1.6) + p('M-11 5L-20 3M-11 8L-19 10M11 5L20 3M11 8L19 10', '', 1.3) + '</g>'; }
  function toutou(x, y, z) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + z + ')">' + p('M-13 -6Q-12 -16 0 -16 12 -16 13 -6 15 14 0 16 -15 14 -13 -6Z', '#f4cda0') + p('M-11 -13Q-20 -14 -20 0 -19 9 -14 6 -11 0 -11 -13ZM11 -13Q20 -14 20 0 19 9 14 6 11 0 11 -13Z', '#a86f3c') + c(-5, -3, 2, '#1d2342', 0) + c(5, -3, 2, '#1d2342', 0) + '<ellipse cx="0" cy="4" rx="4" ry="3" fill="#1d2342"/>' + p('M0 6V9Q-3 13 -6 10M0 9Q3 13 6 10', '', 1.6) + '</g>'; }
  var M = {
    monde: monde,
    ruban: function () { var d = ['M-8 24C10 24 14 30 24 40', 'M24 40C34 50 38 60 50 60', 'M50 60C62 60 62 40 74 40', 'M74 40C86 40 80 74 66 78', 'M66 78C52 82 40 74 24 84'], k = ['#a3602c', '#d08a1e', '#4d7f3a', '#2f7fb0', '#c0405a']; return toile('#fff1d4', d.map(function (x) { return '<path d="' + x + '" fill="none" stroke="#1d2342" stroke-width="21" stroke-linecap="round"/>'; }).join('') + d.map(function (x, i) { return '<path d="' + x + '" fill="none" stroke="' + k[i] + '" stroke-width="16" stroke-linecap="round"/>'; }).join('') + [[12, 28], [37, 53], [62, 50], [78, 62], [40, 80]].map(function (q) { return c(q[0], q[1], 3.6, '#fff'); }).join('')); },
    maths: function () { return toile('#efe6fb', p('M52 47L74 15L89 47Z', '#ffd23f', 3) + c(69, 72, 14, '#4fb8a0') + '<path d="M69 72V58A14 14 0 0 1 83 72Z" fill="#fff" stroke="#1d2342" stroke-width="2.4"/>' + '<path d="M22 32Q26 21 36 22 47 24 45 35 43 44 33 44 47 45 47 57 45 70 33 70 22 69 19 59" fill="none" stroke="#1d2342" stroke-width="14" stroke-linecap="round" stroke-linejoin="round"/><path d="M22 32Q26 21 36 22 47 24 45 35 43 44 33 44 47 45 47 57 45 70 33 70 22 69 19 59" fill="none" stroke="#8a5bd0" stroke-width="8.500" stroke-linecap="round" stroke-linejoin="round"/>'); },
    fiole: function () { return toile('#e2f5e6', p('M41 16V40L22 74Q18 84 29 84H71Q82 84 78 74L59 40V16Z', '#fff') + '<path d="M33 56H67L77 74Q80 82 71 82.500H29Q20 82 23 74Z" fill="#4fb865"/>' + p('M41 16V40L22 74Q18 84 29 84H71Q82 84 78 74L59 40V16') + p('M36 15H64', '', 5) + c(42, 70, 5, '#a9e5b4', 0) + c(57, 64, 3.6, '#a9e5b4', 0) + c(60, 75, 3, '#a9e5b4', 0) + c(48, 48, 3, '#4fb865', 0) + c(53, 33, 2.4, '#4fb865', 0)); },
    eau: function () { return toile('#d9f0f2', trio(50, 44, 1.5)); },
    briques: function () { return toile('#e4eefc', p('M33 33L50 50M67 33L50 50M50 50V72', '', 6) + atome(30, 30, 12, '#3f8fe8') + atome(70, 30, 12, '#ffd23f') + atome(50, 51, 14, '#4d5674') + atome(50, 78, 11, '#e8504a')); },
    tableau: function () { var s = '', i, j, T = ['#ffd23f', '#ff9a3d', '#4fb865', '#3f8fe8', '#8f6be0', '#e8504a'], h = [0, 2, 2, 1, 1, 0]; for (i = 0; i < 6; i++) for (j = h[i]; j < 4; j++) s += '<rect x="' + (17 + i * 11.2) + '" y="' + (28 + j * 11.8) + '" width="9.600" height="10.200" rx="2" fill="' + T[i] + '" stroke="#1d2342" stroke-width="1.600"/>'; return toile('#fff6d9', s); },
    // les mots : une lettre A et le caractère de la montagne (trois sommets : un trait debout, puis le bas en une fois, puis le trait de droite)
    bulles: function () { return toile('#fdeef0', p('M12 36Q12 14 37 14 62 14 62 36 62 56 38 56L22 69 25 53Q12 49 12 36Z', '#fff') + p('M27 46L37 23L47 46M31 38H43', '', 5) + p('M90 64Q90 86 66 86 41 86 41 64 41 43 66 43 90 43 90 64Z', '#ffd23f') + p('M66 48V77M54 66V77H78M78 65V79', '', 4)); },
    bouche: function () { return toile('#ffe6dc', p('M20 46Q30 26 42 32 50 36 58 32 70 26 80 46 72 78 50 78 28 78 20 46Z', '#f0788c', 3) + p('M29 47Q50 38 71 47 66 68 50 68 34 68 29 47Z', '#5b1830', 2.4) + '<path d="M33 46Q50 40 67 46L65 52Q50 48 35 52Z" fill="#fff"/><path d="M38 64Q50 53 62 64 57 67 50 67 43 67 38 64Z" fill="#ff8fa0"/>' + p('M9 40Q5 50 9 60M91 40Q95 50 91 60', '', 3)); },
    // les quatre tons du chinois, dans l'ordre : haut et plat, qui monte, qui plonge et remonte, qui tombe
    tons: function () { return toile('#e8f1fd', '<path d="M12 30H88M12 43H88M12 56H88M12 69H88" stroke="#c3d5ee" stroke-width="1.600"/>' + [['M14 30H29', '#e8504a'], ['M35 50L48 30', '#e0951b'], ['M54 57L60 69L69 43', '#2f9d63'], ['M75 30L86 69', '#3f6fd8']].map(function (x) { return p(x[0], '', 9.5) + '<path d="' + x[0] + '" fill="none" stroke="' + x[1] + '" stroke-width="5.500" stroke-linecap="round" stroke-linejoin="round"/>'; }).join('')); },
    ordre: function () { return toile('#e2f5e6', minet(29, 52, 1, '#ff9a3d') + toutou(71, 52, 1) + p('M32 27Q50 13 68 26M61 26.500L68.500 26.500 67 19M68 77Q50 90 32 77M39 77.500L31.500 77 33 84.500', '', 3.4)); },
    chats: function () { return toile('#fff1d4', minet(50, 32, 0.95, '#8f6be0') + p('M22 55H78', '', 2.4) + minet(33, 75, 0.8, '#8f6be0') + minet(66, 75, 0.8, '#8f6be0')); },
    virgule: function () { return toile('#e2f5e6', p('M50 22A17 17 0 1 0 52 56Q52 70 36 79 68 76 68 42 67 23 50 22Z', '#2f9d63', 3.4) + '<ellipse cx="44" cy="33" rx="6" ry="4" fill="#fff" opacity=".7" transform="rotate(-30 44 33)"/>'); },
    tasse: function () { return toile('#fff0d0', p('M70 50H78Q88 50 86 60 84 70 68 69', '', 6) + p('M22 44H74Q74 78 56 80H40Q22 78 22 44Z', '#fff') + '<ellipse cx="48" cy="44" rx="26" ry="7" fill="#c9702a" stroke="#1d2342" stroke-width="2.400"/>' + p('M16 85H80', '', 3.4) + p('M38 32Q32 26 38 20 43 15 38 10M54 32Q48 26 54 20 59 15 54 10', '', 2.6) + p('M40 63Q48 53 58 60 50 70 40 63ZM40 63L52 61', '#4fb865', 2)); },
    orange: function () { return toile('#e8f6df', c(43, 50, 26, '#ff9a3d') + p('M43 25Q44 18 49 15M45 23Q58 10 69 20 58 31 45 23Z', '#4fb865') + '<ellipse cx="33" cy="39" rx="6" ry="4" fill="#fff" opacity=".7" transform="rotate(-35 33 39)"/>' + c(70, 69, 18, '#ff9a3d') + c(70, 69, 14, '#ffe2a8', 0) + [0, 60, 120, 180, 240, 300].map(function (a) { return '<path d="M70 66.500L65.500 58.500Q70 55.500 74.500 58.500Z" fill="#ffb347" transform="rotate(' + a + ' 70 69)"/>'; }).join('')); },
    tennis: function () { return toile('#dff3e4', '<g transform="rotate(38 46 44)">' + p('M42 66H50V92Q46 95 42 92Z', '#c0405a') + p('M37 58L43 68H49L55 58', '', 4) + '<ellipse cx="46" cy="38" rx="20" ry="24" fill="#fff" stroke="#1d2342" stroke-width="9"/><ellipse cx="46" cy="38" rx="20" ry="24" fill="none" stroke="#3f8fe8" stroke-width="4.500"/><path d="M34 22V54M42 17V59M50 17V59M58 22V54M29 30H63M28 38H64M29 46H63" stroke="#8a94ab" stroke-width="1.500"/></g>' + c(69, 72, 11, '#dfee3f') + '<path d="M61 65Q68 71 63 80M77 64Q70 71 76 79" fill="none" stroke="#fff" stroke-width="2.400"/>'); },
    gant: function () { return toile('#efe6fb', p('M31 84V52Q31 47 30 41L28 28Q28 22 33 22 37 22 38 28L41 43 42 20Q43 15 47 15 51 15 51 20L52 42 56 20Q58 15 62 17 65 19 64 24L61 45 66 33Q69 28 73 30 76 32 74 38L68 58Q79 52 82 56 85 61 78 66L66 78V84Z', '#e8504a', 3) + p('M28 80H69V90H28Z', '#fff') + p('M41 52L57 60M57 52L41 60M41 63L57 71M57 63L41 71', '', 2.6) + [[41, 52], [57, 52], [41, 60], [57, 60], [41, 71], [57, 71]].map(function (q) { return c(q[0], q[1], 1.8, '#ffd23f'); }).join('')); },
    // une portée et une pause : le petit rectangle pend sous la quatrième ligne (on compte depuis le bas)
    pause: function () { return toile('#e9f2ff', '<rect x="30" y="35" width="40" height="20" rx="9" fill="#ffd23f"/><path d="M8 30H92M8 41H92M8 52H92M8 63H92M8 74H92" stroke="#1d2342" stroke-width="1.800"/><rect x="38" y="41" width="24" height="6.500" fill="#1d2342"/>' + p('M20 30V74M80 30V74', '', 1.8)); },
    palette: function () { return toile('#ffeadf', p('M50 20C74 20 88 34 86 51 84 64 70 60 64 65 57 71 66 81 52 83 30 85 13 70 14 50 15 32 30 20 50 20Z', '#e8b878', 3) + c(34, 38, 7, '#e8504a') + c(53, 32, 7, '#ffd23f') + c(71, 42, 7, '#3f8fe8') + c(27, 56, 7, '#4fb865') + c(38, 70, 6.5, '#8f6be0') + c(53, 72, 4.500, '#ffeadf') + p('M52 58L84 82', '', 6.5) + '<path d="M56 61L84 82" stroke="#ffd23f" stroke-width="3" stroke-linecap="round"/>' + p('M55 55L49 62Q42 60 39 50 48 50 55 55Z', '#e8504a', 2.4)); },
    // « Aujourd'hui » : une fusée part de la Terre, et quelqu'un regarde par le hublot
    fusee: function () { return toile('#2f3f78', [[14, 22], [30, 11], [84, 18], [90, 44], [12, 50], [73, 9]].map(function (q, i) { return c(q[0], q[1], i % 2 ? 1.300 : 1.900, '#fff', 0); }).join('') + c(50, 128, 52, '#3f8fe8') + p('M18 89Q30 78 42 82 46 90 36 95 24 98 18 89ZM58 80Q74 79 82 89 76 97 66 92 56 88 58 80Z', '#4fb865', 1.8) + '<g transform="rotate(12 50 48)">' + p('M41 68Q38 80 50 95 62 80 59 68Z', '#ff9a3d') + p('M46 69Q45 77 50 85 55 77 54 69Z', '#ffd23f', 1.4) + p('M35 48L23 63V74L37 67ZM65 48L77 63V74L63 67Z', '#e8504a') + p('M50 8Q68 24 67 48 66 60 62 69H38Q34 60 33 48 32 24 50 8Z', '#fff', 3) + p('M50 8Q61 18 64.500 30H35.500Q39 18 50 8Z', '#e8504a') + c(50, 45, 11.500, '#a5dcff') + '<path d="M41.500 50Q43 37 50 37T58.500 50Q55 55 50 55T41.500 50Z" fill="#f4cda0"/><path d="M41 45Q41 35.500 50 35.500T59 45Q54 40.500 50 41 45 40.500 41 45Z" fill="#6b4226"/>' + c(46.500, 46.500, 1.400, '#1d2342', 0) + c(53.500, 46.500, 1.400, '#1d2342', 0) + p('M46.500 50Q50 53 53.500 50', '', 1.4) + '<circle cx="50" cy="45" r="11.500" fill="none" stroke="#1d2342" stroke-width="3"/>' + p('M39 63H61', '', 2) + '</g>'); },
    // les minutes : soixante petits traits, et un quart d'heure en couleur
    minutes: function () { var s = '', i, a, g; for (i = 0; i < 60; i++) { a = i * Math.PI / 30; g = i % 5 === 0; s += '<path d="M' + n(50 + (g ? 29 : 32) * Math.sin(a)) + ' ' + n(50 - (g ? 29 : 32) * Math.cos(a)) + 'L' + n(50 + 35.500 * Math.sin(a)) + ' ' + n(50 - 35.500 * Math.cos(a)) + '" stroke="#1d2342" stroke-width="' + (g ? 3 : 1.200) + '" stroke-linecap="round"/>'; } return toile('#fff1d4', c(50, 50, 42, '#e0a21b') + c(50, 50, 37.500, '#fff') + '<path d="M50 50V23A27 27 0 0 1 77 50Z" fill="#ffd23f"/>' + s + p('M50 50V24', '', 5) + '<path d="M50 50L67 60" stroke="#e8504a" stroke-width="6" stroke-linecap="round"/>' + c(50, 50, 4.500, '#1d2342', 0)); },
    chou: function () { function v(x, k) { return '<path d="M' + (x - 9.5) + ' 50H' + (x + 9.5) + 'L' + (x + 8) + ' 78H' + (x - 8) + 'Z" fill="' + k + '"/>' + p('M' + (x - 11) + ' 34L' + (x - 8) + ' 78H' + (x + 8) + 'L' + (x + 11) + ' 34'); } return toile('#f3ecfb', v(23, '#ff7fa8') + v(50, '#8f6be0') + v(77, '#4fb8a0') + p('M12 81H88', '', 3)); }
  };
  var FONDS = { c: '../cartes/images/', f: '../jeu-frise/images/', a: '../jeux/apercus/', e: '../jeu-musee/vraies/', o: '../jeu-grandes-oeuvres/vraies/', v: '../jeu-films/vraies/', y: '../jeu-films/affiches/', q: '../jeu-grandes-musiques/vignettes/', r: '../jeu-recits/vignettes/', i: '../jeu-instruments/tenues/', x: '../jeu-scene/vraies/' };
  // les vraies œuvres et les photos : qui, quelle licence, quelle page. Recopié des jeux qui les montrent ; verifier-cartes.js compare.
  var CREDITS = {
    'v:pleinelune': ['NASA, JPL, USGS, sonde Galileo, 7 décembre 1992', 'domaine public', 'https://commons.wikimedia.org/wiki/File:Full_moon.jpeg'],
    'e:prelude': ['Jean-Sébastien Bach, en 1722', 'domaine public', 'https://commons.wikimedia.org/wiki/File:Bach-wtc1-title-ms.jpg'],
    'e:cinquieme': ['Joseph Karl Stieler, en 1820', 'domaine public', 'https://commons.wikimedia.org/wiki/File:Beethoven.jpg'],
    'e:soundjata': ['Eugène Mage', 'domaine public', 'https://commons.wikimedia.org/wiki/File:Griot_de_Niantanso-1872.jpg'],
    'e:nuit': ['Vincent van Gogh', 'domaine public', 'https://commons.wikimedia.org/wiki/File:Van_Gogh_-_Starry_Night_-_Google_Art_Project.jpg'],
    'v:nuit': ['Vincent van Gogh, 1889', 'domaine public', 'https://commons.wikimedia.org/wiki/File:Van_Gogh_-_Starry_Night_-_Google_Art_Project.jpg'],
    'e:seurat': ['Georges Seurat', 'domaine public', 'https://commons.wikimedia.org/wiki/File:A_Sunday_on_La_Grande_Jatte,_Georges_Seurat,_1884.jpg'],
    'v:perle': ['Johannes Vermeer, vers 1665', 'domaine public', 'https://commons.wikimedia.org/wiki/File:1665_Girl_with_a_Pearl_Earring.jpg'],
    'o:rue': ['Gustave Caillebotte, Art Institute of Chicago', 'domaine public (CC0)', 'https://www.artic.edu/artworks/20684/paris-street-rainy-day'],
    'o:coq': ['Georges de La Tour, Cleveland Museum of Art', 'domaine public (CC0)', 'https://www.clevelandart.org/art/1951.454'],
    'v:joconde': ['Léonard de Vinci, entre 1503 et 1519', 'domaine public', 'https://commons.wikimedia.org/wiki/File:Mona_Lisa,_by_Leonardo_da_Vinci,_from_C2RMF_retouched.jpg'],
    'e:samothrace': ['Marie-Lan Nguyen', 'domaine public', 'https://commons.wikimedia.org/wiki/File:Nike_of_Samothrake_Louvre_Ma2369_n4.jpg'],
    'o:antilope': ['Cleveland Museum of Art, 1935.306', 'domaine public (CC0)', 'https://www.clevelandart.org/art/1935.306'],
    'e:ife': ['Ji-Elle', 'CC BY-SA 3.0', 'https://commons.wikimedia.org/wiki/File:T%C3%AAte_Ife-Mus%C3%A9e_ethnologique_de_Berlin.jpg'],
    'e:taj': ['Yann Forget, Jim Carter', 'CC BY-SA 4.0', 'https://commons.wikimedia.org/wiki/File:Taj_Mahal_(Edited).jpeg'],
    'e:alhambra': ['Jebulon', 'CC0', 'https://commons.wikimedia.org/wiki/File:Pavillon_Cour_des_Lions_Alhambra_Granada_Spain.jpg'],
    'e:eiffel': ['Benh Lieu Song', 'CC BY-SA 3.0', 'https://commons.wikimedia.org/wiki/File:Tour_Eiffel_Wikimedia_Commons.jpg'],
    'e:wayang': ['FaizAttariqi', 'CC BY-SA 4.0', 'https://commons.wikimedia.org/wiki/File:Pertunjukan_Wayang_Kulit.jpg'],
    'e:cheval': ['Eadweard Muybridge', 'domaine public', 'https://commons.wikimedia.org/wiki/File:The_Horse_in_Motion_high_res.jpg'],
    'x:no-femme': ['Cleveland Museum of Art', 'domaine public (CC0)', 'https://www.clevelandart.org/art/1955.557']
  };
  function credit(k) { return CREDITS[k.replace(/-p$/, '')] || null; }
  var CADRE = { 'e:samothrace': '50% 20%', 'e:soundjata': '50% 10%', 'e:cinquieme': '50% 15%', 'e:ife': '50% 25%', 'e:eiffel': '50% 30%', 'e:prelude': '50% 0%', 'v:joconde': '50% 12%', 'v:perle': '50% 40%', 'x:no-femme': '50% 45%', 'i:erhu': '50% 20%', 'i:guitare': '50% 20%' };      // dans un rond, ce qu'il ne faut pas couper (object-position)
  function de(k) {
    var s = k.slice(0, 1), v = k.slice(2), S = window.SIGNES_IDEES, x; if (faits[k]) return faits[k];
    if (s === 'm') x = M[v] ? M[v]() : ''; else if (s === 'g') x = VUES[v] ? continent(v) : pays(v);
    else if (s === 's' || s === 'n') x = S ? S.de(s === 's' ? v : k) : ''; else if (s === 't') { x = (window.DESSINS_TEMPS && window.DESSINS_TEMPS(v) || '').replace('<svg ', '<svg class="scene" preserveAspectRatio="xMidYMid slice" '); if (!x) x = '<img src="temps/' + v + '.webp" alt="" class="objet" draggable="false">'; }
    else x = '<img src="' + FONDS[s] + v + (s === 'a' ? '.jpg' : '.webp') + '" alt="" draggable="false"' + (/^objet-/.test(v) ? ' class="objet"' : '') + (CADRE[k] ? ' style="object-position:' + CADRE[k] + '"' : '') + '>';
    return faits[k] = x;
  }
  return { de: de, pays: pays, fond: fond, credit: credit, credits: CREDITS };
})();
