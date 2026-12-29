// L'internet malin : tous les dessins, faits à la main en SVG (et quelques « photos » d'animaux peintes poil par poil sur un canvas).
// Chaque dessin tient dans un carré de 100 sur 100. G : les dessins par nom ; D.un(nom) rend un <svg> prêt à poser.
(function () {
  'use strict';
  var N = '#2a2350', G = {}, D = { N: N, G: G };
  var K = { rouge: '#ff6f61', rouge2: '#d94c48', orange: '#ff9d4d', jaune: '#ffcf4a', creme: '#fff4dc', vert: '#6cc47a', vert2: '#3f9a5c', bleu: '#4f9fe8', bleu2: '#2f6fc0', ciel: '#bfe6fa', violet: '#9d8df1', rose: '#ff9ebb', gris: '#c9cede', gris2: '#8b91ab', brun: '#a5683f', brun2: '#7a4a2c', nuit: '#3b3478', blanc: '#ffffff' };
  D.K = K;
  /* ───────── petits outils : cercle, ellipse, rectangle, forme, trait, ombre, lumière ───────── */
  function c(x, y, r, f, p) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + (f || 'none') + '"' + (p || '') + '/>'; }
  function e(x, y, a, b, f, p) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + (f || 'none') + '"' + (p || '') + '/>'; }
  function r(x, y, w, h, k, f, p) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + (k || 0) + '" fill="' + (f || 'none') + '"' + (p || '') + '/>'; }
  function p(d, f, q) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (q || '') + '/>'; }
  function l(d, col, w) { return '<path d="' + d + '" fill="none"' + (col ? ' stroke="' + col + '"' : '') + (w ? ' stroke-width="' + w + '"' : '') + '/>'; }
  var S0 = ' stroke="none"';
  function om(d) { return p(d, 'rgba(42,35,80,.16)', S0); }                 // une ombre
  function lu(d, a) { return p(d, 'rgba(255,255,255,' + (a || 0.5) + ')', S0); } // une lumière
  function t(x, y, s, txt, f, a) { return '<text x="' + x + '" y="' + y + '" font-size="' + s + '" fill="' + (f || N) + '" stroke="none" text-anchor="' + (a || 'middle') + '" font-family="Baloo 2, system-ui, sans-serif" font-weight="800">' + txt + '</text>'; }
  function g(tr, s) { return '<g transform="' + tr + '">' + s + '</g>'; }
  D.TRAIT = '<g stroke="' + N + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">';
  D.svg = function (s, vb, plus) { return '<svg viewBox="' + (vb || '0 0 100 100') + '" aria-hidden="true"' + (plus || '') + '>' + D.TRAIT + s + '</g></svg>'; };
  D.un = function (nom) { return D.svg(G[nom] || ''); };
  function dans(nom, x, y, k) { return g('translate(' + x + ' ' + y + ') scale(' + k + ')', G[nom]); }

  function coeur(x, y, k, f) { return g('translate(' + x + ' ' + y + ') scale(' + k + ')', p('M0 12C-26-6-14-26 0-13 14-26 26-6 0 12Z', f || K.rouge)); }
  function etoile(x, y, R, f) { var s = '', i, a, q; for (i = 0; i < 10; i++) { a = -Math.PI / 2 + i * Math.PI / 5; q = i % 2 ? R * 0.48 : R; s += (i ? 'L' : 'M') + (x + Math.cos(a) * q).toFixed(1) + ' ' + (y + Math.sin(a) * q).toFixed(1); } return p(s + 'Z', f || K.jaune); }
  D.etoile = etoile; D.coeur = coeur;

  /* ═════════ LA CHOUETTE : vue de face, casquette et sacoche. h : '', joie, oups, dort, loin ═════════ */
  D.chouette = function (h, o) {
    o = o || {}; h = h || '';
    var haut = o.ailes === 'haut', yeux;
    if (h === 'joie') yeux = l('M34 53q8-10 16 0M70 53q8-10 16 0', N, 4);
    else if (h === 'dort') yeux = l('M34 50q8 8 16 0M70 50q8 8 16 0', N, 4);
    else { var dx = h === 'loin' ? 5 : 0, dy = h === 'loin' ? -4 : 0; yeux = c(42, 51, 11, '#fff') + c(78, 51, 11, '#fff') + c(43 + dx, 52 + dy, 6.5, N, S0) + c(77 + dx, 52 + dy, 6.5, N, S0) + c(45.5 + dx, 49 + dy, 2.2, '#fff', S0) + c(79.5 + dx, 49 + dy, 2.2, '#fff', S0) + (h === 'oups' ? l('M30 38l14 4M90 38l-14 4', N, 3.4) : ''); }
    var aile = 'M0 0C-16 6-20 30-10 46 2 40 8 20 0 0Z';
    return '<g class="chouette">' +
      l('M50 124v6m-6 0h12M70 124v6m-6 0h12', '#e07b2a', 4) +
      p('M22 60C18 96 32 126 60 126S102 96 98 60Z', '#c98350') + p('M36 78C36 108 46 120 60 120S84 108 84 78Z', '#ffe7c2') +
      l('M48 88q4 5 8 0M64 88q4 5 8 0M56 98q4 5 8 0M48 107q4 5 8 0M64 107q4 5 8 0', '#d79a63', 2.6) +
      p('M20 52C16 30 20 22 24 14 34 20 42 22 60 22S86 20 96 14C100 22 104 30 100 52 98 74 82 82 60 82S22 74 20 52Z', '#c98350') +
      p('M60 40C48 30 28 36 28 53S46 74 60 68C74 74 92 70 92 53S72 30 60 40Z', '#ffe7c2') +
      yeux + p('M54 58h12l-6 11Z', K.orange) + (h === 'joie' ? p('M55 69q5 6 10 0Z', K.rouge2, ' stroke-width="2"') : '') +
      e(32, 65, 5, 3, 'rgba(255,111,97,.45)', S0) + e(88, 65, 5, 3, 'rgba(255,111,97,.45)', S0) +
      // la casquette de facteur
      p('M28 24C30 6 44 0 60 0S90 6 92 24C80 18 40 18 28 24Z', K.bleu2) + p('M26 25C44 15 76 15 94 25 92 32 88 32 84 30 70 25 50 25 36 30 32 32 28 32 26 25Z', N) + p('M54 6h12v8q-6 5-12 0Z', K.jaune, ' stroke-width="2"') +
      // la sacoche
      l('M30 76L82 112', K.brun2, 5) + p('M72 98l26-2 2 20q0 5-5 5l-18 1q-5 0-5-5Z', K.rouge) + p('M72 98l26-2-12 13Z', '#ff9186') + c(86, 108, 2.6, K.jaune, ' stroke-width="2"') +
      '<g class="aile-g">' + g(haut ? 'translate(24 72) rotate(128)' : 'translate(24 72)', p(aile, '#a8653a')) + '</g>' +
      '<g class="aile-d">' + g(haut ? 'translate(96 72) scale(-1 1) rotate(128)' : 'translate(96 72) scale(-1 1)', p(aile, '#a8653a')) + '</g></g>';
  };
  D.tete = function (h) { return D.svg(D.chouette(h), '6 -6 108 138'); };
  D.entiere = function (h, o) { return D.svg(D.chouette(h, o), '-14 -6 148 142'); };
  // la chouette de profil, en vol, avec une lettre
  D.vol = D.TRAIT + '<g class="envol">' + p('M18 40C6 34 2 26 0 16 14 20 24 26 30 34Z', '#a8653a') + p('M20 44C28 26 56 22 74 34 82 48 66 66 44 64 30 62 20 56 20 44Z', '#c98350') + p('M34 60C44 66 62 62 72 48 60 48 44 50 34 60Z', '#ffe7c2') +
    c(76, 32, 17, '#c98350') + c(81, 33, 10, '#ffe7c2') + c(83, 31, 4, N, S0) + c(84.4, 29.6, 1.4, '#fff', S0) + p('M91 34l11 4-10 5Z', K.orange) + p('M60 24C62 10 78 6 90 16L94 22 62 27Z', K.bleu2) + p('M84 18l18 4-8 5-12-3Z', N) +
    '<g class="battre">' + p('M44 42C36 22 40 6 54-6 62 10 66 28 58 44Z', '#a8653a') + '</g>' + g('translate(60 62) rotate(8)', r(0, 0, 26, 18, 2, '#fff') + l('M0 2l13 9 13-9') + '') + '</g></g>';
  G.chouette = g('translate(8 2) scale(.72)', D.chouette(''));

  /* ═════════ LES PERSONNES : un buste. o : peau, chev, coiffe, habit, h (humeur), plus ═════════ */
  var PEAU = ['#ffd9b8', '#e8b088', '#b97a4e', '#8a5636'];
  function perso(o) {
    var P = o.peau, C = o.chev, k = o.coiffe, s = '', h = o.h || '';
    var derriere = { long: p('M22 44C18 14 82 14 78 44L82 78H18Z', C), couettes: c(18, 48, 11, C) + c(82, 48, 11, C), chignon: c(50, 10, 11, C), boucles: c(26, 36, 13, C) + c(74, 36, 13, C) + c(36, 20, 13, C) + c(64, 20, 13, C) + c(50, 15, 12, C), carre: p('M24 40C20 12 80 12 76 40L78 62H22Z', C) }[k] || '';
    s += derriere + p('M14 100C14 78 30 72 50 72S86 78 86 100Z', o.habit) + (o.col ? p('M38 73l12 12 12-12', '#fff') : om('M68 74c12 3 18 12 18 26H74Z'));
    s += p('M42 60h16v14q-8 6-16 0Z', P) + c(25, 46, 5, P) + c(75, 46, 5, P) + c(50, 44, 25, P);
    s += { long: p('M25 42C24 16 76 16 75 42 66 38 60 32 56 26 48 36 36 40 25 42Z', C), court: p('M25 42C20 12 80 10 75 42 72 32 62 30 50 30S28 32 25 42Z', C), couettes: p('M25 42C24 16 76 16 75 42 62 36 56 30 50 24 44 30 38 36 25 42Z', C), chignon: p('M25 42C22 14 78 14 75 42 68 30 60 28 50 28S32 30 25 42Z', C), boucles: p('M26 38c2-10 10-14 24-14s22 4 24 14q-6-6-12-3-6-6-12 0-6-6-12 0-6-3-12 3Z', C), carre: p('M25 42C24 16 76 16 75 42L74 36H26Z', C), chauve: p('M25 44c-5-3-5-12 1-15 1 5 0 10-1 15ZM75 44c5-3 5-12-1-15-1 5 0 10 1 15Z', C), bebe: l('M50 19c-6-6 4-10 4-3', C, 3.4), epi: p('M26 38C24 24 34 20 38 14 42 18 48 12 54 11 54 16 62 15 68 20 66 24 76 28 74 38 60 28 40 28 26 38Z', C), capuche: p('M22 48C16 6 84 6 78 48 74 28 66 24 50 24S26 28 22 48Z', C) }[k] || '';
    var oeil = { joie: l('M36 46q4-6 8 0M56 46q4-6 8 0'), triste: c(40, 46, 2.6, N, S0) + c(60, 46, 2.6, N, S0) + l('M34 39l8-3M66 39l-8-3', N, 2.4) + p('M38 50q-4 7 0 8 4-1 0-8Z', '#7cc8f5', ' stroke-width="1.6"'), peur: c(40, 45, 5, '#fff', ' stroke-width="2"') + c(60, 45, 5, '#fff', ' stroke-width="2"') + c(40, 45, 2, N, S0) + c(60, 45, 2, N, S0), dort: l('M36 46q4 4 8 0M56 46q4 4 8 0') }[h] || c(40, 45, 3, N, S0) + c(60, 45, 3, N, S0) + c(41, 44, 1, '#fff', S0) + c(61, 44, 1, '#fff', S0);
    var bouche = { joie: p('M41 53q9 12 18 0Z', '#c8434a', ' stroke-width="2.4"'), triste: l('M43 60q7-7 14 0', N, 2.6), peur: e(50, 58, 4, 4.5, '#8c2f3c', ' stroke-width="2"'), dort: l('M46 57q4 3 8 0', N, 2.6) }[h] || l('M43 55q7 6 14 0', N, 2.6);
    s += e(34, 53, 4, 2.6, 'rgba(255,111,97,.4)', S0) + e(66, 53, 4, 2.6, 'rgba(255,111,97,.4)', S0) + oeil + bouche;
    if (o.lunettes) s += c(40, 45, 7.5, 'rgba(255,255,255,.3)', ' stroke-width="2.4"') + c(60, 45, 7.5, 'rgba(255,255,255,.3)', ' stroke-width="2.4"') + l('M47.500 45h5', N, 2.4);
    if (o.barbe) s += p('M27 52C28 74 40 78 50 78S72 74 73 52C68 58 62 60 58 58 54 56 46 56 42 58 38 60 32 58 27 52Z', C) + l('M44 64q6 5 12 0', N, 2.4);
    if (o.moustache) s += p('M50 52c-4-3-12-1-14 5 6 1 11 0 14-3 3 3 8 4 14 3-2-6-10-8-14-5Z', C, ' stroke-width="2.4"');
    return s + (o.plus || '');
  }
  var QUI = {
    lou: { peau: PEAU[0], chev: '#c65a2e', coiffe: 'couettes', habit: K.rouge }, sam: { peau: PEAU[3], chev: '#2c2030', coiffe: 'boucles', habit: K.bleu },
    zoe: { peau: PEAU[1], chev: '#3b2636', coiffe: 'carre', habit: K.vert }, tim: { peau: PEAU[0], chev: '#e5b04a', coiffe: 'epi', habit: K.jaune },
    maman: { peau: PEAU[2], chev: '#33202e', coiffe: 'long', habit: K.violet, h: 'joie' }, papa: { peau: PEAU[0], chev: '#7a4a2c', coiffe: 'court', habit: K.vert2, barbe: 1 },
    mamie: { peau: PEAU[0], chev: '#e6e6f2', coiffe: 'chignon', habit: K.rose, lunettes: 1, h: 'joie' }, papi: { peau: PEAU[1], chev: '#e6e6f2', coiffe: 'chauve', habit: '#7f8fd0', moustache: 1, lunettes: 1 },
    maitresse: { peau: PEAU[1], chev: '#8a4a2a', coiffe: 'chignon', habit: K.orange, col: 1, h: 'joie' }, bebe: { peau: PEAU[0], chev: '#c98350', coiffe: 'bebe', habit: K.ciel, plus: l('M43 55q7 6 14 0', PEAU[0], 5) + c(50, 57, 6, K.jaune) + c(50, 57, 2.4, '#fff', ' stroke-width="2"') }
  };
  function qui(n, plus) { var o = {}, k; for (k in QUI[n]) o[k] = QUI[n][k]; for (k in plus || {}) o[k] = plus[k]; return perso(o); }
  D.qui = qui;
  Object.keys(QUI).forEach(function (n) { G[n] = qui(n); });
  G.enfantcasque = qui('sam', { coiffe: 'epi', chev: '#4a3a7a', peau: PEAU[1], habit: K.violet, h: 'joie', plus: l('M24 44C22 10 78 10 76 44', K.rouge, 6) + r(18, 38, 11, 18, 5, K.rouge) + r(71, 38, 11, 18, 5, K.rouge) });
  G.inconnu = p('M14 100C14 78 30 72 50 72S86 78 86 100Z', K.gris2) + c(50, 42, 27, K.gris) + t(50, 56, 40, '?', K.nuit);

  /* ═════════ LES MACHINES ═════════ */
  G.photo = r(8, 28, 84, 54, 10, K.rouge) + om('M12 66h76v8q0 6-8 6H20q-8 0-8-6Z') + p('M34 28l6-12h20l6 12Z', K.rouge2) + c(50, 55, 20, '#fff') + c(50, 55, 13, K.nuit) + c(45, 50, 4, 'rgba(255,255,255,.8)', S0) + r(74, 35, 10, 7, 2, K.jaune) + r(14, 20, 12, 8, 3, K.gris);
  G.telephone = p('M14 60C14 48 26 44 50 44S86 48 86 60L92 84q0 6-6 6H14q-6 0-6-6Z', K.vert) + p('M8 34C10 14 90 14 92 34L90 44q-1 4-5 4H74q-4 0-5-4l-2-7q-17-4-34 0l-2 7q-1 4-5 4H15q-4 0-5-4Z', K.vert2) + c(50, 68, 15, '#fff') + [[50, 58], [58, 62], [60, 70], [54, 77], [45, 77], [40, 70], [42, 62]].map(function (a) { return c(a[0], a[1], 2, N, S0); }).join('') + c(50, 68, 3.4, K.jaune, ' stroke-width="2"');
  G.radio = l('M26 30L74 8', N, 3.4) + r(8, 30, 84, 54, 10, K.orange) + om('M12 70h76v6q0 6-8 6H20q-8 0-8-6Z') + c(34, 58, 17, K.brun2) + c(34, 58, 9, K.orange) + c(34, 58, 3, N) + r(58, 40, 26, 13, 3, K.creme) + l('M64 41v10M70 41v6M76 41v10', K.rouge2, 2.4) + c(64, 68, 6, K.creme) + c(80, 68, 6, K.creme) + r(16, 84, 10, 6, 2, N) + r(74, 84, 10, 6, 2, N);
  G.lampe = p('M58 38L98 14V86L58 62Z', 'rgba(255,220,110,.75)', S0) + p('M44 36l16-8v44l-16-8Z', K.bleu2) + r(8, 38, 36, 24, 6, K.bleu) + r(20, 44, 12, 7, 3, K.rouge) + lu('M12 41h28v3H12Z') + p('M60 30v40', null, ' stroke="' + K.jaune + '" stroke-width="5"');
  G.imprimante = p('M26 38V12h48v26Z', '#fff') + r(8, 38, 84, 34, 8, K.gris) + om('M10 60h80v4q0 6-7 6H17q-7 0-7-6Z') + r(22, 58, 56, 6, 3, K.nuit) + p('M26 62h48v28H26Z', '#fff') + c(40, 74, 6, K.jaune) + p('M30 87l10-9 8 6 8-10 14 13Z', K.vert, ' stroke-width="2"') + c(80, 47, 3.4, K.vert);
  G.reveil = c(24, 22, 13, K.jaune) + c(76, 22, 13, K.jaune) + l('M50 14v-6M26 84l-8 8M74 84l8 8', N, 5) + c(50, 54, 34, K.rouge) + c(50, 54, 25, '#fff') + l('M50 54V38M50 54l11 7', N, 4) + c(50, 54, 3, N) + l('M50 33v2M71 54h-2M50 75v-2M29 54h2', N, 3) + l('M4 34l-2-8M96 34l2-8', K.orange, 3.4);
  G.television = l('M36 6l14 14L66 4', N, 3.4) + r(6, 20, 88, 60, 10, K.brun) + r(14, 28, 60, 44, 8, '#7fd3f7') + p('M14 62q14-12 28-2 16-12 32 0v4q0 8-8 8H22q-8 0-8-8Z', K.vert) + c(60, 40, 6, K.jaune) + c(84, 40, 5, K.creme) + c(84, 56, 5, K.creme) + l('M26 80l-6 12M74 80l6 12', N, 4) + lu('M18 34q0-3 3-3h10L18 46Z', 0.45);
  G.aspirateur = l('M34 58C10 40 22 8 48 14S70 40 84 72', K.gris2, 7) + p('M72 74h26v14H70Z', K.nuit) + p('M8 74C8 52 26 46 40 46S66 56 66 74v8H8Z', K.rouge) + c(24, 82, 10, N) + c(24, 82, 4, K.gris) + c(56, 84, 7, N) + c(38, 62, 6, K.jaune);
  G.thermometre = p('M40 60V16q0-10 10-10t10 10v44q12 7 8 22-5 12-18 12T32 82q-4-15 8-22Z', '#fff') + c(50, 76, 11, K.rouge) + l('M50 72V30', K.rouge, 8) + l('M66 22h8M66 34h6M66 46h8', N, 3) + lu('M44 14q1-4 4-4v40h-4Z', 0.6);
  G.tablette = r(8, 16, 84, 68, 9, K.nuit) + r(16, 23, 68, 54, 4, '#8fdcf5') + p('M16 64q18-14 34-2 18-12 34 0v11q0 4-4 4H20q-4 0-4-4Z', K.vert) + c(68, 38, 8, K.jaune) + lu('M20 27h16L20 50Z', 0.4);
  G.smartphone = r(26, 5, 48, 90, 9, K.nuit) + r(31, 14, 38, 68, 3, '#a8e2f8') + r(36, 20, 11, 11, 3, K.rouge) + r(53, 20, 11, 11, 3, K.jaune) + r(36, 37, 11, 11, 3, K.vert) + r(53, 37, 11, 11, 3, K.violet) + c(50, 88, 3, '#fff', S0);
  G.console = r(4, 30, 92, 44, 16, K.rouge) + om('M8 60h84q-2 12-14 12H22Q10 72 8 60Z') + r(30, 35, 40, 30, 4, '#8fdcf5') + p('M30 58h40v3q0 4-4 4H34q-4 0-4-4Z', K.vert) + c(46, 51, 5, K.jaune) + l('M17 45v12M11 51h12', N, 5) + c(80, 46, 4.4, K.jaune) + c(86, 56, 4.4, K.bleu);
  G.ordinateur = r(14, 12, 72, 52, 7, K.nuit) + r(20, 18, 60, 40, 3, '#fff') + r(20, 18, 60, 10, 2, K.violet) + l('M28 37h28M28 46h38', K.gris2, 3.4) + p('M8 72h84l6 14q0 5-5 5H7q-5 0-5-5Z', K.gris) + l('M20 78h60M42 85h16', N, 3);
  G.serveur = r(20, 6, 60, 88, 7, K.nuit) + [14, 34, 54, 74].map(function (y, i) { return r(27, y, 46, 14, 3, ['#7ad7e0', '#fff4dc', '#7ad7e0', '#fff4dc'][i], ' stroke-width="2.4"') + c(34, y + 7, 2.6, K.vert, S0) + c(42, y + 7, 2.6, K.orange, S0) + l('M52 ' + (y + 7) + 'h14', N, 2.4); }).join('');
  G.box = l('M20 52V20M80 52V20', N, 5) + c(20, 18, 5, K.rouge) + c(80, 18, 5, K.rouge) + r(8, 50, 84, 32, 9, '#fff') + om('M10 70h80v4q0 6-7 6H17q-7 0-7-6Z') + c(26, 64, 4, K.vert) + c(40, 64, 4, K.vert) + c(54, 64, 4, K.jaune) + l('M38 36q12-10 24 0M44 43q6-5 12 0', K.bleu, 4) + l('M74 82v10', N, 5);
  G.antenne = p('M50 26L28 94h8L50 50l14 44h8Z', K.rouge) + l('M40 66h20M35 82h30', N, 3.4) + c(50, 24, 7, K.jaune) + l('M34 12q-8 12 0 24M66 12q8 12 0 24', K.bleu, 4) + l('M22 6q-14 18 0 36M78 6q14 18 0 36', K.bleu, 4);
  G.relais = p('M26 92l6-48h36l6 48Z', K.gris) + om('M56 44h12l6 48H60Z') + r(18, 26, 64, 24, 8, K.bleu) + c(32, 38, 4.500, K.vert) + c(46, 38, 4.500, K.jaune) + l('M58 38h14', N, 3.400) + l('M50 26V10', N, 4) + c(50, 9, 5, K.rouge) + l('M18 93h64', N, 5);
  G.cable = p('M2 30q12-8 24 0t24 0 24 0 24 0V96H2Z', '#58b7e6') + p('M2 84q22-10 46-2t50-4v18H2Z', '#e9cf95') + l('M0 72C24 90 40 58 60 72S88 78 100 66', N, 11) + l('M0 72C24 90 40 58 60 72S88 78 100 66', K.orange, 5) + p('M62 46q10-8 20 0l8-6v12l-8-6q-10 8-20 0Z', K.jaune) + c(68, 45, 1.6, N, S0);
  G.reseau = l('M50 48L18 22M50 48L82 20M50 48L16 76M50 48L84 78M18 22L82 20M16 76L50 90 84 78', K.bleu2, 4) + [[18, 22, K.rouge], [82, 20, K.jaune], [16, 76, K.vert], [84, 78, K.violet], [50, 90, K.orange]].map(function (a) { return c(a[0], a[1], 9, a[2]); }).join('') + c(50, 48, 15, '#fff') + coeur(50, 51, 0.5);
  G.souris = p('M50 36C50 10 74 24 70 2', null, ' stroke-width="4"') + p('M22 60C22 38 34 32 50 32S78 38 78 60 68 96 50 96 22 82 22 60Z', '#fff') + om('M62 92c12-6 16-18 16-32H68c0 14 0 24-6 32Z') + l('M22 58h56M50 33v25', N, 3) + r(46, 40, 8, 13, 4, K.jaune);
  G.robot = l('M50 20V8', N, 4) + c(50, 7, 5, K.rouge) + r(18, 20, 64, 46, 12, '#7ad7e0') + r(26, 28, 48, 28, 9, K.nuit) + c(39, 41, 5, K.jaune, S0) + c(61, 41, 5, K.jaune, S0) + l('M43 50q7 4 14 0', K.jaune, 3) + r(28, 68, 44, 26, 8, K.gris) + c(50, 80, 6, K.rouge) + r(8, 34, 10, 18, 4, K.orange) + r(82, 34, 10, 18, 4, K.orange) + l('M28 76l-12 8M72 76l12 8', N, 5);

  /* ═════════ LES CHOSES ═════════ */
  G.livre = p('M50 26C38 14 18 14 6 18v60c12-4 32-4 44 8 12-12 32-12 44-8V18c-12-4-32-4-44 8Z', K.bleu) + p('M50 28C40 18 22 18 12 21v50c10-3 28-3 38 7 10-10 28-10 38-7V21c-10-3-28-3-38 7Z', '#fff') + l('M50 28v50M20 32q12-2 22 4M20 44q12-2 22 4M20 56q12-2 22 4', K.gris2, 2.6) + c(72, 42, 8, K.jaune) + p('M60 64q10-12 22-6v5Q70 58 60 66Z', K.vert, ' stroke-width="2"');
  G.velo = c(24, 66, 19, 'rgba(255,255,255,.5)') + c(76, 66, 19, 'rgba(255,255,255,.5)') + c(24, 66, 3, N) + c(76, 66, 3, N) + l('M24 66l16-30h28L48 66H24M40 36l8 30M68 36l8 30', K.rouge, 5) + l('M68 36l-3-14h11', N, 4) + p('M30 28h18v6H34Z', K.nuit) + c(48, 66, 5, K.jaune);
  G.cubes = r(8, 50, 40, 40, 5, K.rouge) + r(52, 50, 40, 40, 5, K.bleu) + r(30, 10, 40, 40, 5, K.jaune) + t(28, 80, 28, 'B', '#fff') + t(72, 80, 28, 'C', '#fff') + t(50, 40, 28, 'A', N);
  G.arbre = p('M42 60h16l4 34H38Z', K.brun) + p('M50 6C32 4 26 18 28 24 10 26 8 48 22 54 26 68 44 68 50 62 58 70 76 66 78 54 94 48 90 28 74 24 74 10 62 4 50 6Z', K.vert) + om('M50 62c8 8 26 4 28-8 14-6 12-22 0-28 4 18-10 32-28 36Z') + c(36, 34, 4, K.rouge) + c(60, 28, 4, K.rouge) + c(58, 48, 4, K.rouge);
  G.ballon = c(50, 50, 40, '#fff') + p('M50 34l15 11-6 18H41l-6-18Z', K.nuit) + l('M50 34V11M65 45l22-8M59 63l13 20M41 63L28 83M35 45L13 37', N, 3) + om('M50 90c24 0 40-18 40-40 0-4-1-8-2-12-2 28-22 44-52 48 4 3 10 4 14 4Z');
  G.doudou = c(28, 20, 12, K.brun) + c(72, 20, 12, K.brun) + e(50, 74, 28, 23, K.brun) + e(50, 78, 16, 15, K.creme) + c(50, 38, 28, K.brun) + e(50, 47, 12, 9, K.creme) + c(40, 34, 3, N, S0) + c(60, 34, 3, N, S0) + e(50, 43, 4, 3, N, S0) + l('M46 50q4 3 8 0', N, 2.4) + e(22, 70, 9, 12, K.brun) + e(78, 70, 9, 12, K.brun) + c(50, 78, 2, K.rouge, S0);
  G.oreiller = p('M10 28C30 20 70 20 90 28 98 44 98 58 90 74 70 82 30 82 10 74 2 58 2 44 10 28Z', '#e7e1ff') + om('M10 74c20 8 60 8 80 0 3-6 5-12 6-18C80 70 30 70 4 56c1 6 3 12 6 18Z') + etoile(34, 46, 8) + etoile(62, 42, 6) + etoile(54, 60, 5);
  G.lit = r(4, 20, 10, 66, 4, K.brun) + r(86, 40, 10, 46, 4, K.brun) + r(10, 56, 80, 20, 4, K.brun) + r(16, 40, 26, 18, 7, '#fff') + p('M34 52C50 44 72 46 88 52v18H34Z', K.violet) + etoile(52, 60, 5) + etoile(72, 60, 5) + g('translate(66 4) scale(.24)', p('M60 6C30 10 20 40 34 64S78 94 92 74C60 78 44 40 60 6Z', K.jaune));
  G.panierecrans = p('M6 44h88l-10 44q-1 6-7 6H23q-6 0-7-6Z', '#e0a35c') + l('M20 58h60M23 72h54M34 46l5 46M50 46v46M66 46l-5 46', K.brun2, 2.6) + r(20, 18, 30, 28, 4, K.nuit) + r(25, 23, 20, 18, 2, '#5c6bb0', S0) + r(56, 12, 18, 34, 4, K.nuit) + t(35, 37, 13, 'z z', K.creme) + l('M4 44h92', N, 5);
  G.maison = p('M50 8L6 46h10v46h68V46h10Z', K.creme) + p('M50 6L4 48l7 6 39-35 39 35 7-6Z', K.rouge) + r(40, 60, 20, 32, 3, K.bleu) + r(22, 56, 13, 13, 2, K.jaune) + r(66, 56, 13, 13, 2, K.jaune) + c(56, 77, 1.8, K.jaune, S0) + r(70, 12, 9, 18, 1, K.brun);
  G.ecole = r(8, 44, 84, 48, 3, K.creme) + p('M30 44l20-20 20 20Z', K.rouge) + l('M50 24V6', N, 3) + p('M50 6h18l-5 6 5 6H50Z', K.bleu) + c(50, 38, 5, '#fff', ' stroke-width="2.4"') + r(41, 66, 18, 26, 2, K.vert2) + [16, 28, 64, 76].map(function (x) { return r(x, 66, 9, 12, 1, '#8fdcf5', ' stroke-width="2.4"'); }).join('') + t(50, 59, 15, 'ÉCOLE');
  G.phare = p('M38 30h24l8 62H30Z', '#fff') + p('M36.500 46h27l1.600 13H35ZM33.500 72h33l1.600 13H31.800Z', K.rouge) + r(36, 16, 28, 14, 2, K.jaune) + p('M34 16l16-12 16 12Z', K.rouge2) + p('M66 18l30-8v22l-30-6Z', 'rgba(255,220,110,.7)', S0) + l('M22 92h56', N, 5);
  G.bateau = l('M50 60V8', N, 4) + p('M54 12L86 54H54Z', '#fff') + p('M46 18L20 54h26Z', K.jaune) + p('M8 60h84L78 82H22Z', K.rouge) + l('M4 88q8-7 16 0t16 0 16 0 16 0 16 0 12 0', K.bleu, 5) + c(34, 70, 3, '#fff') + c(50, 70, 3, '#fff') + c(66, 70, 3, '#fff');
  G.lune = p('M60 6C30 10 14 34 22 60S62 98 88 78C56 78 40 42 60 6Z', K.jaune) + etoile(76, 24, 10, '#fff') + etoile(84, 50, 6, '#fff');
  G.soleil = [0, 45, 90, 135, 180, 225, 270, 315].map(function (a) { return '<path d="M50 4v12" stroke="' + K.orange + '" stroke-width="7" transform="rotate(' + a + ' 50 50)"/>'; }).join('') + c(50, 50, 26, K.jaune) + c(42, 47, 2.6, N, S0) + c(58, 47, 2.6, N, S0) + l('M42 57q8 7 16 0', N, 3);
  G.etoile = etoile(50, 53, 46); G.coeur = coeur(50, 62, 2.05) + lu('M26 34q4-10 14-8-10 2-10 14-5 0-4-6Z', 0.6);
  G.fleur = l('M50 58v36M50 82q14 0 18-12M50 88q-12-2-16-12', K.vert2, 5) + [0, 72, 144, 216, 288].map(function (a) { return g('rotate(' + a + ' 50 38)', e(50, 20, 11, 14, K.rose)); }).join('') + c(50, 38, 11, K.jaune);
  G.poisson = p('M70 50L96 28v44Z', K.orange) + p('M6 50C18 24 58 20 78 50 58 80 18 76 6 50Z', K.orange) + c(28, 44, 5, '#fff') + c(27, 44, 2, N, S0) + l('M46 36q8 14 0 28M58 38q7 12 0 24', N, 3);
  G.nuage = p('M24 76C4 76 2 50 22 48 22 26 52 20 60 38 78 30 92 44 86 56 100 62 94 76 82 76Z', '#fff') + om('M24 76C10 76 6 64 10 58c14 10 60 12 78 0 6 8 2 18-6 18Z');
  G.orage = p('M24 62C4 62 2 38 22 36 22 14 52 8 60 26 78 18 92 32 86 44 100 50 94 62 82 62Z', K.gris2) + p('M52 50L36 74h12l-6 20 24-28H52l8-16Z', K.jaune);
  G.cadeau = r(12, 44, 76, 48, 5, K.rouge) + r(6, 30, 88, 18, 5, '#ff9186') + r(43, 30, 14, 62, 0, K.jaune) + p('M50 30C30 28 24 8 36 8S50 22 50 30C50 22 52 8 64 8S70 28 50 30Z', K.jaune);
  G.panier = l('M4 14h12l12 48h48l10-36H22', N, 5) + p('M20 26h66l-9 34H28Z', K.jaune) + l('M36 28l4 30M52 28v30M68 28l-4 30M23 42h58', N, 2.6) + c(38, 80, 8, K.rouge) + c(70, 80, 8, K.rouge);
  G.boutonrouge = e(50, 76, 44, 16, K.gris2) + e(50, 70, 44, 16, K.gris) + p('M20 56v12q30 16 60 0V56Z', K.rouge2) + e(50, 54, 30, 16, K.rouge) + lu('M30 50q8-8 24-7-14 4-22 12-3-2-2-5Z', 0.6);
  G.appel = g('rotate(-10 50 50)', G.smartphone) + l('M10 34q-6 14 0 28M90 34q6 14 0 28M20 42q-3 8 0 14M80 42q3 8 0 14', K.orange, 4);
  G.pointinterro = c(50, 50, 42, K.violet) + t(50, 73, 64, '?', '#fff');
  G.cloche = c(50, 88, 8, K.orange) + p('M50 10c-24 0-28 22-28 40 0 14-4 20-12 28h80c-8-8-12-14-12-28 0-18-4-40-28-40Z', K.jaune) + r(44, 3, 12, 10, 4, K.orange) + om('M62 78h28c-8-8-12-14-12-28 0-18-4-34-18-39 12 22 12 48 2 67Z') + lu('M34 30q3-9 10-11-6 12-6 30h-6q-1-10 2-19Z', 0.6);
  G.enveloppe = r(6, 20, 88, 60, 5, '#fff') + om('M8 66h84v8q0 4-4 4H12q-4 0-4-4Z') + l('M8 24l42 32 42-32', N, 3.4) + l('M8 76l28-28M92 76L64 48', K.gris, 2.6) + coeur(50, 58, 0.55);
  G.paquet = p('M8 30L50 12l42 18v42L50 92 8 72Z', '#e0a35c') + p('M8 30l42 18 42-18-42-18Z', '#f2c283') + l('M50 48v44M29 21l42 18v14', N, 3) + om('M50 48l42-18v42L50 92Z') + t(29, 72, 24, '3', '#fff');
  G.cle = c(28, 34, 22, K.jaune) + c(28, 34, 9, '#fff') + p('M42 44l8-8 44 44v12H80V82H70V72H60Z', K.jaune) + lu('M14 26q4-9 12-10-6 6-6 14-6 2-6-4Z', 0.7);
  G.cadenas = l('M28 46V32C28 4 72 4 72 32v14', N, 13) + l('M28 46V32C28 4 72 4 72 32v14', K.gris, 7) + r(14, 44, 72, 48, 9, K.jaune) + om('M14 78h72v6q0 8-9 8H23q-9 0-9-8Z') + c(50, 64, 7, N) + l('M50 66v12', N, 6);
  G.coffre = p('M8 46C8 20 24 14 50 14s42 6 42 32Z', K.brun) + r(8, 44, 84, 46, 5, K.brun) + om('M8 74h84v10q0 6-6 6H14q-6 0-6-6Z') + r(18, 16, 10, 74, 0, K.jaune) + r(72, 16, 10, 74, 0, K.jaune) + r(38, 38, 24, 26, 5, K.jaune) + c(50, 48, 4, N) + l('M50 50v7', N, 4);
  G.bulle = p('M12 12h76q8 0 8 8v40q0 8-8 8H46L26 90V68H12q-8 0-8-8V20q0-8 8-8Z', '#fff') + c(30, 40, 5, K.bleu) + c(50, 40, 5, K.jaune) + c(70, 40, 5, K.rouge);
  G.hamecon = l('M58 4v56C58 90 20 90 20 62l10 8M20 62l-6 12', N, 7) + l('M58 4v56C58 90 20 90 20 62', K.gris, 3) + c(58, 8, 5, '#fff') + g('translate(48 18) scale(.46)', G.cadeau);
  G.boite = r(44, 60, 12, 36, 2, K.brun2) + p('M8 34q0-20 20-20h44q20 0 20 20v30H8Z', K.jaune) + om('M8 54h84v10H8Z') + r(22, 34, 56, 9, 4, N) + p('M36 2h28v34l-14-8-14 8Z', '#fff') + coeur(50, 18, 0.45) + coeur(50, 55, 0.42);
  G.corbeille = p('M16 30h68l-8 58q-1 6-7 6H31q-6 0-7-6Z', K.gris) + l('M34 40l4 44M50 40v44M66 40l-4 44', K.gris2, 3.4) + r(10, 20, 80, 12, 5, K.gris2) + l('M40 20v-8h20v8', N, 4) + om('M66 32h18l-8 56q-1 6-7 6h-8Z');
  G.cadre = r(8, 12, 84, 76, 4, '#fff') + r(15, 19, 70, 52, 2, '#9ad7a6') + e(50, 52, 17, 15, '#8a7a6c') + p('M34 44l3-16 11 8h4l11-8 3 16Z', '#8a7a6c') + c(43, 47, 2.6, K.jaune, ' stroke-width="1.6"') + c(57, 47, 2.6, K.jaune, ' stroke-width="1.6"') + l('M48 53h4M40 55l-14-2M40 58l-13 3M60 55l14-2M60 58l13 3', '#fff', 1.4);
  G.pinceau = p('M94 6C74 14 46 44 40 54l8 8C60 56 88 28 94 6Z', K.orange) + p('M40 54l8 8q-2 6-7 7L33 61q2-5 7-7Z', K.gris) + p('M33 61l8 8C38 86 22 92 6 90 16 84 14 66 33 61Z', K.bleu) + l('M56 86q10-10 18 0t18-2', K.rouge, 5);
  G.pouce = p('M30 46L46 12c10-4 16 6 12 18l-3 10h26c10 0 12 10 6 14 5 4 3 12-3 13 3 5 0 11-5 12 1 6-3 11-9 11H44L30 82Z', K.jaune) + r(8, 44, 22, 44, 5, K.bleu);
  G.main = p('M30 92C14 78 8 60 6 48c0-6 7-7 9-2l7 12V20c0-8 11-8 11 0v22-30c0-8 12-8 12 0v29-27c0-8 12-8 12 0v29-20c0-8 11-8 11 0v38c0 20-10 31-22 31Z', '#ffd9b8') + g('translate(66 58) scale(.36)', c(50, 50, 44, K.rouge) + l('M30 30l40 40M70 30L30 70', '#fff', 14));
  G.oeil = p('M4 50C22 20 78 20 96 50 78 80 22 80 4 50Z', '#fff') + c(50, 50, 20, K.bleu) + c(50, 50, 10, N) + c(56, 43, 5, '#fff', S0) + l('M22 24l-6-10M50 16V6M78 24l6-10', N, 4);
  G.loupe = l('M66 66l26 26', N, 14) + l('M68 68l22 22', K.brun, 7) + c(42, 42, 32, K.jaune) + c(42, 42, 24, '#d8f2fd') + lu('M26 40q2-14 16-16-10 6-10 18-5 2-6-2Z', 0.9);
  G.carnet = r(16, 8, 68, 84, 6, K.vert) + r(24, 16, 52, 68, 3, '#fff') + l('M34 32h32M34 44h32M34 56h20', K.gris2, 3.4) + l('M54 66l8 8 18-22', K.rouge, 6) + l('M10 22h12M10 40h12M10 58h12M10 76h12', N, 4);
  G.megaphone = p('M10 42l12-4v26l-12-4q-4-2-4-9t4-9Z', K.gris) + p('M22 38L76 12v76L22 64Z', K.orange) + p('M30 66l12 4 4 22H34Z', K.brun2) + e(76, 50, 9, 38, '#ffd3a3') + l('M90 30l7-6M92 50h7M90 70l7 6', K.rouge, 4);
  G.photocadre = r(10, 6, 80, 88, 4, '#fff') + r(18, 14, 64, 56, 2, '#8fdcf5') + p('M18 58q16-14 32-2 16-14 32 0v12q0 2-2 2H20q-2 0-2-2Z', K.vert) + c(50, 42, 12, '#ffd9b8') + p('M37 40C36 24 64 24 63 40 56 34 44 34 37 40Z', K.brun2) + c(46, 43, 1.6, N, S0) + c(54, 43, 1.6, N, S0) + l('M46 48q4 3 8 0', N, 2) + p('M34 70q2-14 16-14t16 14Z', K.rouge);
  G.etiquette = p('M8 30L30 8h54q8 0 8 8v52q0 8-8 8H30L8 54Z', K.creme, ' transform="translate(0 8)"') + c(24, 50, 5, '#fff') + l('M40 40h40', K.rouge, 5) + l('M40 54h40M40 66h26', K.gris2, 4);
  G.gateau = p('M10 56q0-12 12-12h56q12 0 12 12v34H10Z', K.rose) + p('M10 56q0-12 12-12h56q12 0 12 12-6 12-13 0-7 12-14 0-7 12-13 0-7 12-14 0-7 12-13 0-7 12-13 0Z', '#fff') + [32, 50, 68].map(function (x, i) { return r(x - 3, 24, 6, 20, 2, [K.bleu, K.jaune, K.vert][i], ' stroke-width="2.4"') + p('M' + x + ' 8q7 8 0 14-7-6 0-14Z', K.orange, ' stroke-width="2.4"'); }).join('') + l('M4 91h92', N, 5);
  G.crepe = e(50, 74, 45, 15, '#fff') + e(50, 66, 36, 10, '#e9ad56') + e(50, 60, 36, 10, '#f3c274') + e(50, 53, 36, 10, '#e9ad56') + e(50, 46, 36, 10, '#f3c274') + p('M30 44q20-10 38 0-4 8-10 5 0 12-6 10-6 0-5-10-12 4-17-5Z', K.brun2) + l('M40 26q-5-6 0-12M54 26q-5-6 0-12', K.gris2, 3);
  G.puzzle = p('M14 34h20c-8-20 24-20 16 0h20v20c20-8 20 24 0 16v20H50c8-18-24-18-16 0H14V70c18 8 18-24 0-16Z', K.vert, ' transform="translate(2 2)"');
  G.planete = c(50, 50, 28, '#f0b860') + om('M50 78c18 0 28-14 28-28 0-6-2-12-5-16-2 22-16 36-38 40 4 3 10 4 15 4Z') + l('M26 40q22 8 47-4M23 54q26 8 54-4', '#d48f3e', 4) + p('M24 60C2 72 2 80 14 78 38 76 88 46 97 28 98 20 88 22 76 38 88 32 82 40 66 50 48 62 22 72 24 60Z', K.violet);
  G.basket = p('M8 34c10 6 20 4 24-6l10 8c10 14 24 18 44 20 8 2 10 8 10 16H8Z', K.bleu) + r(4, 70, 92, 14, 6, '#fff') + l('M36 34l-8 9M44 42l-8 9M54 49l-7 9', '#fff', 4) + p('M60 58q14-2 26 0-6 8-26 8Z', K.jaune, ' stroke-width="2"') + om('M4 78h92v1q0 5-6 5H10q-6 0-6-5Z');
  G.biscuit = c(50, 50, 40, '#e2a75b') + om('M50 90c24 0 40-18 40-40 0-6-1-11-3-15 0 26-22 46-50 46 4 6 9 9 13 9Z') + [[34, 34], [58, 28], [70, 50], [48, 52], [32, 62], [58, 72]].map(function (a) { return e(a[0], a[1], 6, 5, K.brun2); }).join('');
  G.coche = c(50, 50, 42, K.vert) + l('M28 52l15 16 29-34', N, 15) + l('M28 52l15 16 29-34', '#fff', 9);
  G.croix = c(50, 50, 42, K.rouge) + l('M33 33l34 34M67 33L33 67', N, 15) + l('M33 33l34 34M67 33L33 67', '#fff', 9);
  G.coupe = l('M24 20H8c0 22 10 30 24 30M76 20h16c0 22-10 30-24 30', K.orange, 6) + p('M22 8h56v26c0 22-12 32-28 32S22 56 22 34Z', K.jaune) + r(44, 64, 12, 16, 0, K.orange) + r(28, 80, 44, 13, 4, K.brun) + t(50, 46, 30, '1');
  G.cirque = p('M50 14L6 50l6 42h76l6-42Z', '#fff') + p('M50 14L26 51l4 41h-18L6 50ZM50 14l24 37-4 41h18l6-42Z', K.rouge) + p('M40 92V66q10-12 20 0v26Z', K.nuit) + l('M50 14V2', N, 3) + p('M50 2h16l-5 5 5 5H50Z', K.jaune);
  G.piscine = r(4, 44, 92, 46, 8, '#58c3ee') + l('M12 62q8-7 16 0t16 0 16 0 16 0 14 0M12 76q8-7 16 0t16 0 16 0 16 0 14 0', '#fff', 3.4) + l('M66 60V20q0-10 10-10M84 60V20q0-10 10-10M66 34h18M66 48h18', K.gris2, 5) + c(28, 44, 13, K.rouge) + c(28, 44, 5, '#58c3ee') + l('M19 35l5 5M37 35l-5 5M19 53l5-5M37 53l-5-5', '#fff', 4);
  G.neige = c(50, 70, 24, '#fff') + c(50, 34, 17, '#fff') + c(44, 31, 2, N, S0) + c(56, 31, 2, N, S0) + p('M50 35l16 4-16 3Z', K.orange, ' stroke-width="2"') + p('M36 22h28l-3-3V4H39v15Z', K.nuit) + l('M34 50h32', K.rouge, 7) + c(50, 66, 2.4, N, S0) + c(50, 77, 2.4, N, S0) + l('M12 18v10M7 23h10M86 50v10M81 55h10M14 62v8M10 66h8', K.bleu, 3);
  G.fusee = p('M34 62L16 82l20-4ZM66 62l18 20-20-4Z', K.rouge) + p('M50 4C28 22 30 56 36 76h28C70 56 72 22 50 4Z', '#fff') + p('M50 4c-8 7-13 15-15 23h30C63 19 58 11 50 4Z', K.rouge) + c(50, 44, 9, K.bleu) + p('M40 78q10 26 20 0Z', K.jaune);
  G.botte = p('M30 8h32v44c4 8 26 6 30 22v14H30Z', K.jaune) + r(26, 86, 68, 8, 3, K.brun2) + r(28, 8, 36, 10, 3, K.orange) + lu('M36 24h6v30h-6Z', 0.5);
  G.violon = l('M50 46V8', K.brun2, 7) + p('M50 38C30 34 30 52 36 58 26 64 28 92 50 92S74 64 64 58C70 52 70 34 50 38Z', K.orange) + l('M50 42v44M46 42v44M54 42v44', '#fff', 1.4) + l('M40 62q-3 6 0 12M60 62q3 6 0 12', N, 2.6) + c(44, 10, 3, N) + c(56, 14, 3, N) + l('M86 14L74 88', K.brun, 4);
  G.cactus = p('M40 82V28q0-16 10-16t10 16v18h6V36q0-6 6-6t6 6v14q0 10-10 10h-8v22ZM40 70h-8q-10 0-10-10V50q0-6 6-6t6 6v8h6Z', K.vert) + p('M28 76h44l-6 18H34Z', K.rouge) + c(50, 11, 6, K.rose) + l('M50 26v4M50 40v4M50 56v4M72 40v2M28 52v2', '#fff', 2.4);
  G.parapluie = l('M50 14V82q0 12-11 10-7-2-6-9', N, 5) + p('M6 52C8 24 28 12 50 12s42 12 44 40q-8-9-15 0-7-9-14 0-8-9-15 0-7-9-15 0-7-9-14 0-7-9-15 0Z', K.violet) + p('M35 52c0-18 6-32 15-40 9 8 15 22 15 40-8-9-15 0-15 0s-8-9-15 0Z', '#c7bcff');
  G.glace = p('M28 46h44L50 96Z', '#e9ad56') + l('M34 56l24 22M44 48l20 18M66 56L42 78', K.brun, 2.4) + c(38, 36, 17, '#fff4c9') + c(62, 36, 17, K.rose) + c(50, 20, 16, '#fff4c9') + c(50, 6, 5, K.rouge);
  G.chiffres = r(10, 6, 80, 88, 9, K.gris) + ['1', '2', '3', '4'].map(function (x, i) { var a = 18 + (i % 2) * 34, b = 14 + Math.floor(i / 2) * 38; return r(a, b, 30, 34, 6, '#fff') + t(a + 15, b + 26, 27, x); }).join('');
  G.zouf = l('M36 20Q26 8 20 12M64 20q10-12 16-8', N, 4) + c(19, 12, 5, K.jaune) + c(81, 12, 5, K.jaune) + p('M14 60C10 28 32 16 50 16s40 12 36 44c-2 16 6 30-6 32-8 1-8-8-14-8s-6 9-16 9-10-9-16-9-6 9-14 8c-12-2-4-16-6-32Z', K.violet) + c(38, 46, 9, '#fff') + c(62, 46, 9, '#fff') + c(40, 47, 4, N, S0) + c(60, 47, 4, N, S0) + p('M38 62q12 12 24 0Z', '#fff');
  G.blop = p('M50 6C62 30 92 44 88 68 84 90 66 94 50 94S16 90 12 68C8 44 38 30 50 6Z', K.vert) + c(50, 52, 14, '#fff') + c(51, 53, 7, N, S0) + c(54, 49, 2.4, '#fff', S0) + l('M36 76q14 10 28 0', N, 4) + p('M44 80v7h6v-6Z', '#fff', ' stroke-width="2"') + lu('M28 52q4-10 10-14-4 10-5 20-6 1-5-6Z', 0.5);
  G.calendrier = r(6, 14, 88, 78, 7, '#fff') + p('M6 36V21q0-7 7-7h74q7 0 7 7v15Z', K.rouge) + t(50, 32, 15, 'SEMAINE', '#fff') + (typeof window !== 'undefined' && window.Langues && window.Langues.langue === 'en' ? 'MTWTFSS' : 'LMMJVSD').split('').map(function (x, i) { var a = i < 4 ? 11 + i * 20 : 21 + (i - 4) * 20, b = i < 4 ? 42 : 66; return r(a, b, 18, 20, 3, i > 4 ? '#ffe08a' : '#d8f2fd', ' stroke-width="2.4"') + t(a + 9, b + 15, 14, x); }).join('');
  G.pommes = [[20, 26], [50, 22], [80, 26], [34, 54], [66, 54], [22, 82], [78, 82]].map(function (a) { return g('translate(' + a[0] + ' ' + a[1] + ')', p('M0-7C-14-13-16 10-4 12-1 12.500 1 12.500 4 12 16 10 14-13 0-7Z', K.rouge, ' stroke-width="2.600"') + l('M0-7q0-5 4-7', K.brun2, 2.6) + lu('M-8-2q2-4 5-4-3 3-3 7-2 0-2-3Z', 0.6)); }).join('');

  /* ═════════ LES ANIMAUX DESSINÉS ═════════ */
  function minou(f, plus) { return p('M22 40L20 8l24 14h12L80 8l-2 32Z', f) + p('M26 16l12 8-10 8ZM74 16l-12 8 10 8Z', K.rose, ' stroke-width="2"') + e(50, 52, 34, 30, f) + c(37, 46, 4.4, N, S0) + c(63, 46, 4.4, N, S0) + c(38.5, 44.500, 1.5, '#fff', S0) + c(64.5, 44.500, 1.5, '#fff', S0) + p('M46 55h8l-4 5Z', K.rouge, ' stroke-width="2"') + l('M50 60q-5 7-10 2M50 60q5 7 10 2', N, 2.6) + l('M22 54L6 50M22 60L6 63M78 54l16-4M78 60l16 3', N, 2.2) + (plus || ''); }
  G.chat = minou('#f2a65a', l('M50 24v10M41 25l2 8M59 25l-2 8', K.brun2, 3));
  G.chien = c(50, 48, 32, '#fff') + p('M24 24C4 22 2 52 14 62 24 62 28 44 30 34ZM76 24c20-2 22 28 10 38-10 0-14-18-16-28Z', K.brun) + p('M56 22c18 0 24 16 18 28-12 4-20-12-18-28Z', '#e8c095', S0) + e(50, 60, 16, 12, K.creme) + e(50, 53, 6, 4.4, N) + c(38, 44, 4, N, S0) + c(62, 44, 4, N, S0) + l('M50 58v5q-6 6-10 0M50 63q6 6 10 0', N, 2.6) + p('M46 66q4 14 9 0Z', K.rouge, ' stroke-width="2.2"') + l('M28 82q22 10 44 0', K.rouge, 7) + c(50, 88, 5, K.jaune);
  G.poissonrouge = p('M22 24h56q16 14 16 34 0 34-44 34T6 58q0-20 16-34Z', '#d8f2fd') + p('M10 42q20-6 40 0t40 0q4 8 4 16 0 34-44 34T6 58q0-8 4-16Z', '#8fd6f5') + p('M58 60l20-12v24Z', K.orange) + e(44, 60, 20, 13, K.orange) + c(34, 57, 3, N, S0) + c(20, 48, 3, '#fff') + l('M20 24h60', N, 5) + l('M74 88q-6-14 2-24', K.vert2, 4);
  G.renard = p('M16 12l24 18h20l24-18-2 36C80 68 60 86 50 88 40 86 20 68 18 48Z', K.orange) + p('M18 48c10 0 22 6 28 24l4 6 4-6c6-18 18-24 28-24-2 20-22 38-32 40-10-2-30-20-32-40Z', '#fff') + e(50, 82, 6, 5, N) + c(36, 48, 3.8, N, S0) + c(64, 48, 3.8, N, S0) + p('M22 20l10 9-8 6ZM78 20l-10 9 8 6Z', N, S0);
  G.dauphin = p('M4 66C14 34 44 22 70 34l14-4q12 6 14 14-14 4-22 2C60 62 40 58 26 66 24 78 14 84 4 88q0-12 0-22Z', K.bleu) + p('M40 32q4-16 18-16-6 8-2 16Z', K.bleu2) + p('M40 58q6 14 18 16-2-10 0-20Z', K.bleu2) + c(74, 38, 2.6, N, S0) + p('M34 60C50 52 62 54 76 46 84 48 92 46 98 44 84 40 78 42 70 46 56 48 42 50 34 60Z', '#fff', S0) + l('M6 94q8-6 16 0t16 0 16 0 16 0 16 0', K.bleu, 3.4);
  G.ver = p('M10 74C10 58 30 60 40 66S66 74 74 54', null, ' stroke-width="19"') + l('M10 74C10 58 30 60 40 66S66 74 74 54', K.brun, 13) + c(12, 74, 16, 'rgba(230,255,120,.45)', S0) + c(12, 74, 8, '#e8ff7a') + c(76, 44, 12, K.brun) + c(73, 42, 2.2, '#fff', S0) + c(81, 42, 2.2, '#fff', S0) + l('M72 33l-5-9M80 33l5-9', N, 3) + l('M2 56l5 5M26 90l-4-5M4 92l4-5', '#d6e85a', 3.4) + g('translate(20 8) scale(.24)', G.lune);
  G.dino = p('M8 88C6 66 20 52 38 52 48 52 52 40 52 26 52 10 62 4 76 6 90 8 96 16 94 26 88 32 78 30 72 32 74 50 76 62 72 88H60V76H40v12H28V78C22 82 16 88 8 88Z', K.vert) + c(74, 17, 3.4, N, S0) + l('M80 25q6 1 10-2', N, 2.6) + p('M50 20l-9 4 8 6-9 5 7 6-10 4 4 7Z', K.orange) + c(40, 64, 3.4, K.vert2, S0) + c(54, 60, 3.4, K.vert2, S0) + c(50, 70, 2.6, K.vert2, S0);
  G.vache = p('M22 26C8 20 4 30 10 38 16 42 24 40 26 36ZM78 26c14-6 18 4 12 12-6 4-14 2-16-2Z', K.rose) + p('M30 18q-6-8-2-14M70 18q6-8 2-14', null, ' stroke-width="6"') + p('M24 40C22 18 78 18 76 40L72 76H28Z', '#fff') + p('M54 22c22 0 24 10 22 24-10 6-22-4-22-24Z', N) + e(50, 74, 28, 18, K.rose) + e(40, 74, 4, 5, N, S0) + e(60, 74, 4, 5, N, S0) + c(38, 44, 4.4, N, S0) + c(63, 44, 4.400, '#fff', S0) + c(63, 44, 2.4, N, S0) + l('M42 85q8 4 16 0', N, 2.4);
  G.baleine = p('M4 56C6 28 32 24 52 26 78 30 82 52 86 44 78 36 80 26 82 20 88 24 90 28 92 30 94 26 97 24 100 22 102 36 96 44 94 50 92 80 60 88 38 84 14 82 4 74 4 56Z', K.bleu) + p('M5 62C20 70 40 72 62 68 56 80 46 85 38 84 16 82 6 74 5 62Z', '#fff') + c(22, 52, 3.4, N, S0) + l('M36 22V10M36 10q-8-8-14 0M36 10q8-8 14 0', '#58b7e6', 4) + p('M46 66q6 12 18 12-2-10-6-14Z', K.bleu2);
  G.manchot = p('M50 6C30 6 28 24 28 38 18 50 12 62 14 74 20 74 24 68 26 64 26 84 34 92 50 92S74 84 74 64c2 4 6 10 12 10 2-12-4-24-14-36C72 24 70 6 50 6Z', N) + p('M50 34C40 22 32 34 36 46 30 60 34 88 50 88S70 60 64 46C68 34 60 22 50 34Z', '#fff') + c(43, 30, 2.8, N, S0) + c(57, 30, 2.8, N, S0) + p('M44 38h12l-6 8Z', K.orange) + p('M30 92q8-8 16 0ZM54 92q8-8 16 0Z', K.orange);
  G.papillon = p('M50 46C36 8 6 10 8 34 9 48 26 54 46 52 26 54 14 70 24 84 36 96 48 74 50 56 52 74 64 96 76 84 86 70 74 54 54 52 74 54 91 48 92 34 94 10 64 8 50 46Z', K.orange) + c(24, 32, 7, K.jaune) + c(76, 32, 7, K.jaune) + c(32, 74, 5, '#fff') + c(68, 74, 5, '#fff') + r(46, 34, 8, 40, 4, N) + l('M48 34Q42 20 36 18M52 34q6-14 12-16', N, 3);
  // la pieuvre et ses huit bras, l'araignée et ses huit pattes : on doit pouvoir les compter
  G.pieuvre = [[26, 58, 3, 60, 5, 44], [28, 64, 6, 78, 13, 92], [36, 68, 22, 84, 31, 96], [45, 70, 41, 84, 45, 97], [55, 70, 59, 84, 56, 97], [64, 68, 78, 84, 70, 96], [72, 64, 94, 78, 87, 92], [74, 58, 97, 60, 95, 44]].map(function (a) { var d = 'M' + a[0] + ' ' + a[1] + 'Q' + a[2] + ' ' + a[3] + ' ' + a[4] + ' ' + a[5]; return l(d, N, 10) + l(d, K.rouge, 5); }).join('') + p('M22 40C22 14 36 6 50 6s28 8 28 34c0 18-4 32-28 32S22 58 22 40Z', K.rouge) + c(40, 42, 7, '#fff') + c(60, 42, 7, '#fff') + c(41, 43, 3.2, N, S0) + c(59, 43, 3.2, N, S0) + l('M44 56q6 5 12 0', N, 3) + lu('M32 26q4-10 12-12-6 7-6 14-6 4-6-2Z', 0.5);
  G.araignee = [0, 1, 2, 3].map(function (i) { var y = [36, 45, 55, 64][i], a = [14, 34, 64, 86][i], b = [8, 28, 72, 96][i]; return l('M34 ' + y + 'L' + [18, 12, 12, 18][i] + ' ' + a + 'L' + [10, 2, 2, 10][i] + ' ' + b + 'M66 ' + y + 'L' + [82, 88, 88, 82][i] + ' ' + a + 'L' + [90, 98, 98, 90][i] + ' ' + b, N, 4); }).join('') + e(50, 58, 22, 24, K.violet) + c(50, 32, 14, K.violet) + c(44, 30, 4, '#fff') + c(56, 30, 4, '#fff') + c(44.500, 30.500, 1.8, N, S0) + c(55.500, 30.500, 1.8, N, S0) + l('M46 38q4 3 8 0', N, 2.4) + c(42, 58, 3, '#c7bcff', S0) + c(58, 58, 3, '#c7bcff', S0) + c(50, 68, 3, '#c7bcff', S0);
  // les animaux de dessin animé (4 ans) : rigoureusement impossibles
  G.dchat = g('translate(26 2) scale(.5)', minou('#7fb8ff')) + p('M4 66q0-8 8-10l10-2 8-12q2-3 6-3h36q4 0 6 3l8 13 6 2q6 2 6 9v14H4Z', K.rouge) + p('M34 54l5-10h12v10ZM56 54V44h13l6 10Z', '#d8f2fd') + c(26, 80, 12, N) + c(26, 80, 5, '#fff') + c(74, 80, 12, N) + c(74, 80, 5, '#fff') + c(92, 66, 3, K.jaune);
  G.dpoisson = l('M50 6V58', N, 4) + p('M14 34C16 12 34 4 50 4s34 8 36 30q-9-8-18 0-9-8-18 0-9-8-18 0-9-8-18 0Z', K.jaune) + g('translate(4 34) scale(.9 .68)', G.poisson.replace(new RegExp(K.orange, 'g'), K.rose)) + l('M26 72q5 5 10 1', N, 3);
  G.dlapin = p('M36 40C22 10 30 0 36 2 44 6 46 24 46 38ZM64 40C78 10 70 0 64 2 56 6 54 24 54 38Z', '#6fb4ff') + e(50, 82, 22, 18, '#6fb4ff') + c(50, 52, 24, '#6fb4ff') + e(50, 60, 11, 8, '#fff') + c(41, 48, 3.6, N, S0) + c(59, 48, 3.6, N, S0) + e(50, 56, 3.6, 2.8, K.rose) + l('M44 63q6 5 12 0', N, 2.4) + l('M30 78L14 68M70 78l16-10', N, 5) + c(10, 58, 8, K.rouge) + c(90, 58, 8, K.jaune) + c(84, 24, 8, K.vert) + c(14, 26, 8, K.violet);
  G.delephant = l('M50 40L26 20M50 40V14M50 40L74 20', N, 2.4) + e(24, 14, 10, 12, K.rouge) + e(50, 12, 10, 12, K.jaune) + e(76, 14, 10, 12, K.vert) + e(48, 62, 28, 20, '#a9b6e0') + r(28, 74, 12, 18, 4, '#a9b6e0') + r(54, 74, 12, 18, 4, '#a9b6e0') + c(76, 56, 17, '#a9b6e0') + e(64, 56, 10, 15, '#c9d2ee') + l('M90 60q8 10 0 20t-8 4', N, 10) + l('M90 60q8 10 0 20t-8 4', '#a9b6e0', 5) + c(80, 52, 2.8, N, S0) + l('M20 60q-8 4-6 12', N, 3.4) + l('M4 90h14M80 94h16', '#fff', 4);
  G.dours = c(26, 16, 11, '#d9a066') + c(74, 16, 11, '#d9a066') + p('M24 96C16 70 30 56 50 56s34 14 26 40Z', '#8fc4ff') + l('M34 64v30M50 58v38M66 64v30', '#fff', 4) + c(50, 36, 28, '#d9a066') + e(50, 45, 12, 9, K.creme) + c(40, 33, 3.4, N, S0) + c(60, 33, 3.4, N, S0) + e(50, 41, 4.4, 3.2, N, S0) + l('M44 48q6 5 12 0', N, 2.6) + p('M26 18C34-2 66-4 88 14 90 22 86 30 84 34 78 26 70 20 58 16 46 12 36 14 26 18Z', '#8fc4ff') + c(85, 36, 6, '#fff') + c(50, 74, 3, K.jaune) + c(50, 86, 3, K.jaune);
  G.dtortue = c(26, 84, 9, N) + c(26, 84, 3.6, K.jaune) + c(64, 84, 9, N) + c(64, 84, 3.6, K.jaune) + r(14, 70, 62, 8, 4, K.rouge) + p('M12 68C12 40 28 26 45 26S78 40 78 68Z', K.vert2) + p('M45 32l12 10-4 14H37l-4-14ZM22 54l10-2 4 14H16ZM68 54l-10-2-4 14h20Z', K.vert) + p('M76 62C76 40 98 38 98 54 98 64 88 66 78 68Z', '#a7dd8c') + c(90, 50, 2.8, N, S0) + l('M88 58q5 1 7-2', N, 2.4) + l('M2 50h10M0 62h8', '#fff', 4);

  /* ═════════ LES IMAGES DES MESSAGES (4 ans) ═════════ */
  function petit(n, h, x, y, k) { return g('translate(' + x + ' ' + y + ') scale(' + k + ')', qui(n, { h: h })); }
  G.mcoeur = petit('lou', 'joie', 2, 28, 0.7) + coeur(74, 30, 1.3) + coeur(88, 58, 0.6, K.rose) + coeur(58, 14, 0.5, K.rose);
  G.mgateau = petit('sam', 'joie', 0, 26, 0.66) + g('translate(52 34) scale(.46)', G.gateau) + etoile(64, 16, 7) + etoile(86, 20, 5, K.rose);
  G.mballon = petit('zoe', 'joie', -2, 28, 0.62) + petit('tim', 'joie', 40, 28, 0.62) + g('translate(36 4) scale(.3)', G.ballon);
  G.mmerci = petit('tim', 'joie', 0, 28, 0.7) + g('translate(50 10) scale(.52)', G.fleur);
  G.mpansement = petit('zoe', 'joie', 4, 26, 0.72) + g('rotate(-28 72 30)', r(48, 21, 50, 19, 9, '#f5c9a0') + r(64, 21, 18, 19, 0, K.creme) + coeur(73, 32, 0.4));
  G.mpardon = petit('sam', '', -4, 28, 0.62) + petit('lou', 'joie', 42, 28, 0.62) + coeur(50, 20, 1);
  G.mbravo = petit('zoe', 'joie', 12, 26, 0.74) + etoile(20, 20, 13) + etoile(80, 18, 13) + etoile(50, 12, 8, K.rose);
  G.mcalin = petit('maman', 'joie', 0, 12, 0.74) + petit('tim', 'dort', 40, 42, 0.56) + coeur(82, 22, 0.9);
  G.mnul = petit('zoe', 'triste', -2, 28, 0.68) + r(50, 26, 44, 44, 3, '#fff') + l('M60 58q10-26 24-6', K.vert, 4) + c(66, 40, 5, K.jaune, ' stroke-width="2"') + l('M54 30l36 36M90 30L54 66', K.rouge, 6);
  G.mseul = petit('sam', 'triste', -4, 30, 0.6) + petit('lou', '', 46, 8, 0.42) + petit('tim', '', 66, 8, 0.42) + l('M46 62h48M52 54v22M66 54v22M80 54v22', K.brun, 5);
  G.mrire = petit('tim', 'joie', 6, 24, 0.76) + t(70, 24, 20, 'HA', K.rouge) + t(84, 44, 16, 'HA', K.rouge) + t(18, 22, 14, 'HA', K.rouge);
  G.mtape = petit('lou', 'peur', -4, 28, 0.66) + g('translate(52 40) scale(.42)', G.cubes) + p('M56 6l8 14 14-8-4 14 18 2-14 10 10 12-18-4-6 14-6-14-16 4 8-14-14-8 18-2Z', K.orange);
  G.mlangue = petit('tim', '', 6, 24, 0.76) + p('M39 64q6 18 12 0Z', K.rouge) + g('translate(56 2) scale(.42)', qui('bebe', { h: 'triste' }));
  G.etriste = qui('lou', { h: 'triste', plus: l('M8 20v10M20 8v10M84 10v10M94 26v10', '#7cc8f5', 4) });
  G.emalade = g('translate(2 -4)', qui('sam', { h: 'dort' })) + p('M0 74C30 62 70 62 100 74V100H0Z', K.violet) + l('M56 50l22-10', '#fff', 6) + l('M56 50l22-10', K.rouge, 2.4) + l('M4 84q12-8 24 0t24 0 24 0 24 0', '#c7bcff', 4);
  G.efier = petit('zoe', 'joie', 2, 24, 0.7) + r(54, 24, 42, 50, 3, '#fff') + g('translate(58 32) scale(.34)', G.papillon) + etoile(20, 16, 8);
  function ecran(s) { return r(6, 14, 88, 72, 9, K.nuit) + r(14, 21, 72, 58, 4, '#fff') + s; }
  G.tcolorier = ecran(p('M22 70q28-30 56 0Z', K.vert) + c(36, 38, 8, K.jaune)) + g('translate(44 34) scale(.56)', G.pinceau);
  G.thistoire = ecran(g('translate(26 26) scale(.48)', G.livre)) + g('translate(54 44) scale(.5)', l('M20 60V20q30-28 60 0v40', N, 8) + r(8, 52, 22, 34, 9, K.rouge) + r(70, 52, 22, 34, 9, K.rouge));
  G.teteindre = r(6, 24, 88, 56, 9, K.nuit) + r(14, 31, 72, 42, 4, '#5c6bb0') + t(50, 60, 24, 'z z z', K.creme) + l('M0 88h100', K.brun, 7) + g('translate(66 0) scale(.3)', G.lune);
  G.tpanier = ecran(g('translate(24 24) scale(.5)', G.panier)); G.tnouveau = ecran(l('M50 30v26M38 46l12 12 12-12', K.bleu, 8) + l('M32 68h36', N, 6));
  G.tappel = G.appel; G.tprise = r(4, 18, 56, 60, 10, '#fff') + c(32, 48, 18, K.gris) + c(25, 48, 3, N, S0) + c(39, 48, 3, N, S0) + c(32, 38, 3, K.gris2, S0) + l('M98 82C80 88 92 52 76 50', N, 6) + r(58, 38, 22, 22, 6, K.rouge) + l('M58 44h-9M58 54h-9', N, 4);
  G.tenvoi = ecran(g('translate(20 24) scale(.46)', G.photocadre) + l('M66 60L84 34M84 34l-14 2M84 34l2 14', K.rouge, 6));
  G.souvenir = p('M6 84h88v8H6Z', '#ecd08a') + p('M22 84V56h-4v-8h6v5h5v-5h6v5h5v-5h6v8h-4v6h16v-6h-4v-8h6v5h5v-5h6v5h5v-5h6v8h-4v28Z', '#f2cf7e') + p('M44 84V72q6-8 12 0v12Z', K.brun2) + l('M50 48V26', N, 3) + p('M50 26l18 6-18 6Z', K.rouge) + l('M78 38l12-10M82 46l12-4', K.bleu, 3) + l('M6 20h16M6 20v16M94 20H78M94 20v10', N, 4);
  G.mamieloin = g('translate(30 6) scale(.7)', G.mamie) + l('M4 88q14-22 28-8t26 2', N, 3.4) + l('M4 88q14-22 28-8t26 2', K.jaune, 1.4) + g('translate(0 34) scale(.34)', G.maison);
  G.musique = l('M34 74V24l40-10v48', N, 6) + p('M34 24l40-10v12L34 36Z', N) + e(24, 76, 12, 9, K.rouge) + e(64, 64, 12, 9, K.rouge) + c(14, 26, 4, K.jaune) + c(90, 34, 4, K.vert);
  G.noir = r(4, 6, 92, 88, 10, '#2c2660') + p('M50 26L16 82h68Z', '#6b5fb5') + p('M50 26L40 82h20Z', '#1b1740') + c(47, 60, 2.6, '#fff', S0) + c(54, 60, 2.6, '#fff', S0) + etoile(20, 24, 5) + etoile(80, 20, 6) + etoile(74, 42, 3.500);
  G.papier = p('M18 6h46l18 18v70H18Z', '#fff') + p('M64 6v18h18', K.gris) + p('M26 78q14-26 26-8 12-16 22 8Z', K.vert) + c(38, 38, 9, K.jaune) + l('M58 34l10 10M68 34L58 44', K.rouge, 4);
  G.dodo = petit('papa', 'dort', -2, 30, 0.7) + g('translate(56 2) scale(.42)', G.soleil) + t(80, 66, 18, 'z z'); G.film = r(6, 18, 88, 56, 5, K.nuit) + r(13, 25, 74, 42, 2, '#ffe08a') + g('translate(32 26) scale(.4)', G.renard) + p('M20 74l-8 20h12l4-20ZM80 74l8 20H76l-4-20Z', K.brun) + [18, 34, 50, 66, 82].map(function (x) { return r(x - 3, 8, 6, 7, 1, '#fff', ' stroke-width="2"'); }).join('');
  G.miettes = e(50, 66, 46, 24, K.violet) + e(50, 66, 35, 16, '#c7bcff') + [[30, 62], [44, 72], [56, 60], [68, 70], [60, 76], [40, 58], [74, 60]].map(function (a) { return p('M' + a[0] + ' ' + a[1] + 'l5-3 3 4-4 4Z', K.orange, ' stroke-width="2"'); }).join('') + g('translate(32 4) scale(.34)', G.biscuit);
  G.fievre = qui('tim', { h: 'triste', plus: e(32, 53, 8, 5, 'rgba(255,80,70,.55)', S0) + e(68, 53, 8, 5, 'rgba(255,80,70,.55)', S0) + l('M14 14q4 6 0 12M26 6q4 6 0 12M86 14q4 6 0 12', K.rouge, 3.4) });
  G.retourner = g('rotate(-14 50 54)', r(12, 28, 76, 52, 9, K.nuit) + c(50, 54, 7, K.gris2)) + l('M22 20Q50-2 78 18M78 18l-14 0M78 18l2-13', K.rouge, 6);
  G.appelergrand = petit('tim', 'peur', -4, 44, 0.56) + petit('papa', 'joie', 42, 14, 0.6) + g('translate(6 2) scale(.4)', G.bulle);
  D.monstre = p('M8 100C2 60 20 30 34 26L28 8l18 14q10-3 18 0L82 8l-6 18c16 6 24 36 16 74Z', '#4b3f96') + c(38, 46, 9, '#fff') + c(64, 46, 9, '#fff') + c(38, 48, 4, N, S0) + c(64, 48, 4, N, S0) + p('M30 66q21 18 42 0l-5 12-6-5-6 8-6-7-6 6-6-7Z', '#fff');

  /* ═════════ LES PHOTOS TRUQUÉES (7 ans) : 160 sur 100. Les zones à toucher sont dans donnees.js ═════════ */
  var F = D.PHOTOS = {};
  function fond(ciel, sol, y) { return '<rect width="160" height="100" fill="' + ciel + '" stroke="none"/><rect y="' + y + '" width="160" height="' + (100 - y) + '" fill="' + sol + '" stroke="none"/>'; }
  function gros(s, w) { return '<g stroke-width="' + (w || 1.6) + '">' + s + '</g>'; }
  F.main = fond('#a9dcf6', '#8fd08a', 70) + gros(c(21, 21, 10, K.jaune) + p('M0 70q40-16 80-4t80-6v12H0Z', '#76bd74', S0) +
    p('M50 100c0-32 12-42 24-42 16 0 24 12 22 42Z', K.rouge) + l('M53 76h42M52 88h44', '#fff', 5) +
    p('M88 68C100 62 104 56 104 44h11c0 18-6 30-20 38Z', '#ffd9b8') +
    [[97, 34, -42], [101, 27, -22], [106.500, 24, -8], [112, 24, 8], [117, 27, 22], [121, 34, 44]].map(function (a) { return g('translate(' + a[0] + ' ' + a[1] + ') rotate(' + a[2] + ')', r(-2.6, -7, 5.2, 16, 2.600, '#ffd9b8', ' stroke-width="1.3"')); }).join('') + e(109, 40, 8.500, 8.500, '#ffd9b8', S0) + l('M104 44q5 3 10 0', '#d99a78', 1.2) +
    p('M56 30C52 8 92 8 88 30L90 52H54Z', '#7a4a2c') + r(67, 42, 10, 17, 3, '#ffd9b8') + c(72, 32, 14, '#ffd9b8') + p('M58 30C58 14 86 14 86 30 78 28 74 24 72 20 70 24 66 28 58 30Z', '#7a4a2c') + c(67, 32, 1.700, N, S0) + c(77, 32, 1.700, N, S0) + p('M67 38q5 6 10 0Z', '#c8434a') + e(63, 37, 2.500, 1.600, 'rgba(255,111,97,.5)', S0) + e(81, 37, 2.500, 1.600, 'rgba(255,111,97,.5)', S0) +
    c(140, 78, 13, '#fff') + p('M140 72l6 4-2 7h-8l-2-7Z', N) + l('M140 72v-7M146 76l6-3M144 83l4 6M136 83l-4 6M134 76l-6-3', N, 1.4));
  F.ombres = fond('#a9e3f7', '#f3d99a', 58) + gros('<rect y="40" width="160" height="19" fill="#4fb4dd" stroke="none"/>' + c(17, 17, 10, K.jaune) + l('M17 2v3M17 29v3M2 17h3M29 17h3M6 6l3 3M28 28l-3-3M6 28l3-3', K.orange, 2.4) +
    l('M78 48V36', N, 1.6) + p('M79 36l10 11H79Z', '#fff') + p('M68 48h24l-4 6H72Z', K.rouge) + l('M4 46q5-3 10 0t10 0M124 48q5-3 10 0t10 0', '#fff', 1.4) +
    l('M48 82L66 92', 'rgba(60,40,60,.38)', 3) + e(72, 94, 15, 4.500, 'rgba(60,40,60,.38)', S0) + l('M48 82V52', N, 2.4) + p('M30 56C32 42 42 38 48 38s16 4 18 18q-4-4-9 0-4-4-9 0-5-4-9 0-5-4-9 0Z', K.rouge) + p('M40 56q2-14 8-18 6 4 8 18-4-4-8 0-4-4-8 0Z', '#fff') +
    p('M122 86L108 90C98 86 90 90 90 94 92 99 104 98 110 94L128 89Z', 'rgba(60,40,60,.38)', S0) +
    g('translate(10 0)', p('M108 66q7-8 14 0l2 14h-18Z', K.bleu) + l('M111 80v7M119 80v7', '#8a5636', 4) + r(112, 55, 6, 9, 1, '#8a5636') + c(115, 48, 10, '#8a5636') + p('M105 46c0-12 20-12 20 0-6-4-14-4-20 0Z', '#2c2030') + c(111.500, 49, 1.400, N, S0) + c(118.500, 49, 1.400, N, S0) + l('M112 53q3 2 6 0', N, 1.3) + l('M107 68l-6 7M123 68l6 7', '#8a5636', 3.4) + p('M126 74h10l-1.500 10h-7Z', K.jaune)));
  F.reflet = fond('#bfe6fa', '#6fc3e6', 52) + gros(
    p('M8 50L28 14 46 50Z', '#8f97c4') + p('M21 26l7-12 6.500 12-4-2-3 4-3-4Z', '#fff') + p('M8 54l20 36 18-36Z', 'rgba(110,120,180,.55)', S0) + p('M21 78l7 12 6.500-12-4 2-3-4-3 4Z', 'rgba(255,255,255,.6)', S0) +
    r(132, 40, 5, 11, 0, K.brun) + p('M134.500 10l13 18h-7l9 13h-30l9-13h-7Z', K.vert2) + p('M134.500 94l13-18h-7l9-13h-30l9 13h-7Z', 'rgba(50,130,90,.5)', S0) + r(132, 53, 5, 10, 0, 'rgba(120,80,50,.5)', S0) +
    p('M0 50h160v3H0Z', '#7fbf6e', S0) +
    l('M79 42V22', N, 2) + p('M81 23l13 16H81Z', '#fff') + p('M77 26L67 39h10Z', '#fff') + p('M62 42h34l-6 9H68Z', K.rouge) +
    p('M62 66h34l-6-8H68Z', '#53b867', ' stroke="rgba(42,35,80,.35)"') + p('M81 86l13-17H81ZM77 83L67 69h10Z', 'rgba(255,255,255,.75)', S0) + l('M79 67v18', 'rgba(42,35,80,.4)', 1.6) +
    l('M52 72h10M100 80h12M6 96h16M104 58h10', 'rgba(255,255,255,.8)', 1.6));
  F.enseigne = fond('#cfeaf7', '#c9c4bd', 92) + gros(r(18, 4, 104, 88, 2, '#f6d7a8') + r(24, 7, 92, 20, 3, K.brun2) + t(70, 22, 13, 'BOULNAGIERE', '#ffe7b0').replace('<text', '<text textLength="82" lengthAdjust="spacingAndGlyphs"') +
    [0, 1, 2, 3, 4, 5].map(function (i) { return p('M' + (22 + i * 16) + ' 28h16v5q-8 7-16 0Z', i % 2 ? '#fff' : K.rouge); }).join('') +
    r(26, 40, 46, 34, 2, '#e3f6ff') + l('M26 60h46', N, 1.4) + e(38, 55, 9, 4.500, '#e2a75b') + l('M34 53l2 4M38 52l2 5M42 53l1 4', K.brun2, 1) + e(60, 54, 6, 5, '#e2a75b') + l('M33 71l12-8M44 71l12-8M55 71l12-8', N, 5) + l('M33 71l12-8M44 71l12-8M55 71l12-8', '#e2a75b', 3) +
    r(85, 40, 28, 52, 2, K.vert2) + r(90, 45, 18, 24, 2, '#e3f6ff') + c(108, 75, 2, K.jaune) + lu('M92 47h8L92 60Z', 0.7) +
    p('M130 80h16l-3 12h-10Z', K.orange) + l('M138 80V70', K.brun2, 3) + c(138, 60, 12, K.vert) + c(133, 57, 1.500, K.rose, S0) + c(142, 62, 1.500, K.rose, S0));
  F.chien = fond('#ffe0b8', '#c9905e', 78) + gros('<rect y="76" width="160" height="3" fill="#a86f42" stroke="none"/>' + r(8, 8, 22, 16, 1, '#fff') + g('translate(12 9) scale(.14)', G.fleur) + e(76, 91, 46, 5, 'rgba(60,40,60,.22)', S0) +
    l('M36 50C22 50 20 40 24 32', N, 8.500) + l('M36 50C22 50 20 40 24 32', '#e8b27a', 5.500) +
    [44, 56, 68, 80, 92].map(function (x, i) { return p('M' + (x - 4.500) + ' 56h9v32q0 4-4 4h-6q-3 0-2-4Z', i % 2 ? '#d99c62' : '#e8b27a'); }).join('') +
    p('M34 54C34 38 50 38 70 38S100 36 102 52 98 70 90 70H46C38 70 34 64 34 54Z', '#e8b27a') + p('M56 38c8 12 20 12 26 0Z', '#fff', S0) +
    c(112, 40, 15, '#e8b27a') + p('M101 30C92 32 92 50 98 54 104 50 106 40 107 32ZM120 27c8-1 12 12 8 20-6-2-10-10-11-17Z', K.brun) + e(120, 47, 9, 7, '#fff') + e(126, 43, 3.400, 2.600, N) + c(112, 37, 1.900, N, S0) + c(121, 36, 1.900, N, S0) + l('M116 50q5 3 9-1', N, 1.4) + l('M99 55q7 6 16 2', K.rouge, 4) +
    p('M130 78h24l-3 12h-18Z', K.bleu) + e(142, 78, 12, 4, K.brun2) + coeur(142, 85, 0.200, '#fff'));
  F.velo = fond('#c6ecf9', '#a8d690', 78) + gros(p('M110 78V52h12V40h14v14h12v24Z', '#dfe5f2', S0) + p('M0 78q24-24 52-10t60 10Z', '#8cc67c', S0) + e(82, 89, 62, 5, 'rgba(60,40,60,.2)', S0) +
    c(47, 69, 19, 'rgba(255,255,255,.35)', ' stroke-width="3.400"') + l('M47 50v38M28 69h38M34 55l26 28M60 55L34 83', N, 0.8) + c(47, 69, 2.600, K.gris) +
    r(101, 51, 36, 36, 2, 'rgba(255,255,255,.35)', ' stroke-width="3.400"') + l('M119 51v36M101 69h36M103 53l32 32M135 53l-32 32', N, 0.8) + c(119, 69, 2.600, K.gris) +
    l('M47 69l14-28h40L80 69H47M61 41l19 28M101 41l18 28', N, 5.500) + l('M47 69l14-28h40L80 69H47M61 41l19 28M101 41l18 28', K.rouge, 3) + c(80, 69, 5, K.jaune) + l('M80 69l4 9M80 78h9', N, 2.4) +
    l('M61 41l-3-8', N, 3) + p('M46 28h22q4 0 3 3l-10 4-12-1Z', K.nuit) + l('M101 41l-3-16h13q5 1 4 6', N, 3) + p('M108 23h7v5h-7Z', K.rouge));

  /* ═════════ LES « PHOTOS » D'ANIMAUX (4 ans) : peintes poil par poil, une seule fois, puis gardées en mémoire ═════════ */
  function hasard(k) { var s = k * 7919 + 13; return function () { s = (s * 16807) % 2147483647; return s / 2147483647; }; }
  var BETES = {
    chat: { fond: ['#7c9a72', '#c5d2a0'], teinte: [28, 10, 48], ventre: [32, 22, 82], oreilles: 'pointe', yeux: '#9ccf5a', fente: 1, moustaches: 1, raies: 1, nez: '#d98a8a' },
    lapin: { fond: ['#6fa05c', '#cfe39a'], teinte: [28, 34, 46], ventre: [34, 30, 84], oreilles: 'longue', yeux: '#3a2214', moustaches: 1, nez: '#c98b80' },
    ours: { fond: ['#5b7a58', '#a8bb84'], teinte: [24, 45, 26], ventre: [30, 40, 52], oreilles: 'ronde', yeux: '#2a160c', nez: '#1c1412', long: 1.35, museau: 1 },
    renard: { fond: ['#7d8f5e', '#d9c48a'], teinte: [20, 82, 50], ventre: [35, 40, 94], oreilles: 'pointe', yeux: '#d99a2c', fente: 1, moustaches: 1, nez: '#1c1412', fin: 1, bout: 1 },
    poussin: { fond: ['#6fa652', '#d7ea9c'], teinte: [47, 92, 62], ventre: [50, 95, 76], yeux: '#1a1210', bec: 1, court: 1 },
    herisson: { fond: ['#80663f', '#c9b27a'], teinte: [30, 22, 34], ventre: [34, 38, 74], yeux: '#120c0a', nez: '#16100e', piquants: 1 }
  };
  D.BETES = Object.keys(BETES);
  var cache = {};
  D.photo = function (nom) {
    if (cache[nom]) return cache[nom];
    var b = BETES[nom], W = 420, H = 340, cv = document.createElement('canvas'); cv.width = W; cv.height = H;
    var x = cv.getContext('2d'), h = hasard(nom.length * 31 + nom.charCodeAt(1)), i, a;
    if (!x) return '';
    // le fond : un jardin flou
    var gr = x.createLinearGradient(0, 0, 0, H); gr.addColorStop(0, b.fond[1]); gr.addColorStop(1, b.fond[0]); x.fillStyle = gr; x.fillRect(0, 0, W, H);
    for (i = 0; i < 26; i++) { var R = 18 + h() * 46, X = h() * W, Y = h() * H * 0.75, q = x.createRadialGradient(X, Y, 0, X, Y, R); q.addColorStop(0, 'rgba(255,255,230,' + (0.08 + h() * 0.2) + ')'); q.addColorStop(0.85, 'rgba(255,255,230,.08)'); q.addColorStop(1, 'rgba(255,255,230,0)'); x.fillStyle = q; x.fillRect(X - R, Y - R, 2 * R, 2 * R); }
    function hsl(c0, dl, al) { return 'hsla(' + (c0[0] + (h() - 0.5) * 7) + ',' + c0[1] + '%,' + Math.max(4, Math.min(97, c0[2] + dl)) + '%,' + (al || 0.85) + ')'; }
    // n poils dans une forme ; dir(x,y) : le sens du poil ; les plus loin d'abord
    function poils(n, cx, cy, rx, ry, L, w, sens, couleur, dedans) {
      var t = [], k, u, v;
      for (k = 0; k < n; k++) { u = Math.sqrt(h()) ; v = h() * 6.2832; var px = cx + Math.cos(v) * u * rx, py = cy + Math.sin(v) * u * ry; if (dedans && !dedans(px, py)) continue; t.push([px, py, sens(px, py)]); }
      t.sort(function (m, o) { var am = m[2], ao = o[2]; return (o[0] * Math.cos(ao) + o[1] * Math.sin(ao)) - (m[0] * Math.cos(am) + m[1] * Math.sin(am)); });
      t.forEach(function (m) {
        var an = m[2] + (h() - 0.5) * 0.5, le = L * (0.7 + h() * 0.6); x.strokeStyle = couleur(m[0], m[1]); x.lineWidth = w * (0.6 + h() * 0.8); x.beginPath(); x.moveTo(m[0], m[1]);
        x.quadraticCurveTo(m[0] + Math.cos(an) * le * 0.5 + (h() - 0.5) * 3, m[1] + Math.sin(an) * le * 0.5, m[0] + Math.cos(an) * le, m[1] + Math.sin(an) * le); x.stroke();
      });
    }
    x.lineCap = 'round';
    var cx = W / 2, cy = 158, L = 20 * (b.long || 1), rx = b.fin ? 88 : 94, ry = b.fin ? 80 : 82;
    if (b.court) { cy = 130; rx = 66; ry = 62; L = 13; }
    function bas(px, py) { return Math.PI / 2 + (px - cx) * 0.004; }
    function rayon(px, py) { return Math.atan2(py - (cy + 26), px - cx); }
    if (b.piquants) {
      cy = 210; var tousP = [];
      for (i = 0; i < 2600; i++) { a = Math.PI + h() * Math.PI; var ra = Math.sqrt(h()); tousP.push([cx + Math.cos(a) * ra * 138, 262 + Math.sin(a) * ra * 176, a, ra]); }
      tousP.sort(function (m, o) { return o[3] - m[3]; });
      tousP.forEach(function (m) { var an = m[2] + (h() - 0.5) * 0.5, le = 26 + h() * 14, x2 = m[0] + Math.cos(an) * le, y2 = m[1] + Math.sin(an) * le, gd = x.createLinearGradient(m[0], m[1], x2, y2), dl = h() * 14 - 7; gd.addColorStop(0, 'hsl(28,30%,' + (20 + dl) + '%)'); gd.addColorStop(0.55, 'hsl(30,24%,' + (30 + dl) + '%)'); gd.addColorStop(0.8, 'hsl(38,40%,' + (74 + dl) + '%)'); gd.addColorStop(1, 'hsl(30,30%,30%)'); x.strokeStyle = gd; x.lineWidth = 2.200; x.beginPath(); x.moveTo(m[0], m[1]); x.lineTo(x2, y2); x.stroke(); });
      rx = 74; ry = 58; cy = 238; L = 14;
      poils(3800, cx, cy, rx, ry, L, 1.500, function (px, py) { return Math.atan2(py - (cy + 14), px - cx); }, function (px, py) { var d = Math.hypot((px - cx) / rx, (py - cy) / ry); return hsl(d < 0.45 ? [30, 30, 58] : b.ventre, (h() - 0.5) * 18 - d * 6); });
    } else {
      // le corps
      poils(b.court ? 5200 : 3600, cx, b.court ? 232 : H - 12, b.court ? 98 : 112, b.court ? 84 : 92, L, 1.700, bas, function (px, py) { var m = Math.abs(px - cx) < (b.court ? 0 : 42) ? b.ventre : b.teinte; return hsl(m, (h() - 0.5) * 20 - Math.abs(px - cx) * 0.12 + (b.raies && Math.abs(px - cx) > 42 && Math.sin(py * 0.22 + Math.abs(px - cx) * 0.05) > 0.5 ? -20 : 0)); });
      // les oreilles
      [-1, 1].forEach(function (s) {
        if (!b.oreilles) return;
        var ox = cx + s * (b.oreilles === 'longue' ? 38 : 62), oy = b.oreilles === 'longue' ? 48 : b.oreilles === 'ronde' ? 88 : 78;
        if (b.oreilles === 'longue') {
          poils(1700, ox + s * 6, oy, 21, 62, 15, 1.500, function () { return -Math.PI / 2 + s * 0.12; }, function (px) { return hsl(b.teinte, (h() - 0.5) * 18); });
          poils(500, ox + s * 5, oy + 8, 10, 46, 11, 1.300, function () { return -Math.PI / 2; }, function () { return hsl([12, 42, 72], (h() - 0.5) * 12, 0.7); });
        } else if (b.oreilles === 'ronde') {
          poils(1100, ox, oy, 28, 27, 14, 1.700, function (px, py) { return Math.atan2(py - oy - 14, px - ox); }, function () { return hsl(b.teinte, (h() - 0.5) * 16); });
          poils(260, ox, oy + 6, 14, 13, 9, 1.500, bas, function () { return hsl([24, 36, 18], (h() - 0.5) * 10); });
        } else {
          var tri = function (px, py) { var v = (py - (oy - 52)) / 78; return v > 0 && v < 1 && Math.abs(px - (ox + s * 10 * (1 - v))) < 36 * v; };
          poils(2800, ox, oy - 8, 44, 60, 12, 1.500, function () { return -Math.PI / 2 + s * 0.25; }, function (px, py) { return hsl(b.bout && py < oy - 24 ? [20, 20, 14] : b.teinte, (h() - 0.5) * 18); }, tri);
          poils(420, ox, oy + 4, 18, 28, 12, 1.300, function () { return -Math.PI / 2 + s * 0.3; }, function () { return hsl(b.bout ? [35, 30, 88] : [10, 40, 74], (h() - 0.5) * 12, 0.75); }, function (px, py) { var v = (py - (oy - 30)) / 48; return v > 0 && v < 1 && Math.abs(px - ox) < 18 * v; });
        }
      });
      // la tête
      poils(b.court ? 4200 : 6800, cx, cy, rx, ry, L * 0.8, 1.500, rayon, function (px, py) {
        var dx = Math.abs(px - cx), dy = py - cy, m = b.teinte, dl = (h() - 0.5) * 18 - Math.hypot(dx / rx, dy / ry) * 6;
        if (b.fin ? dy > -4 + dx * 0.05 && dx > 16 || dy > 34 : !b.court && !b.long && (dy > 26 && dx < 46)) m = b.ventre;
        if (b.museau && Math.hypot(dx / 38, (dy - 34) / 28) < 1) m = b.ventre;
        if (b.court && dy > 6) m = b.ventre;
        if (b.raies && m === b.teinte && (dy < -18 && Math.sin(dx * 0.34 + 1.5) > 0.35 || dx > 52 && Math.sin(dy * 0.24) > 0.45)) dl -= 24;
        return hsl(m, dl);
      });
    }
    // les yeux, humides et brillants
    var ey = b.piquants ? cy - 6 : b.court ? cy - 8 : cy - 10, ex = b.piquants ? 27 : b.court ? 33 : 39, er = b.piquants ? 7 : b.court ? 8 : b.fente ? 15 : 10.5;
    [-1, 1].forEach(function (s) {
      var X = cx + s * ex; x.fillStyle = '#17100c'; x.beginPath(); x.ellipse(X, ey, er + 3, (er + 3) * (b.fente ? 0.88 : 1), s * 0.15, 0, 7); x.fill();
      if (b.fente) { var y = x.createRadialGradient(X, ey + 4, 1, X, ey, er); y.addColorStop(0, '#fff3b8'); y.addColorStop(0.5, b.yeux); y.addColorStop(1, '#3d3a14'); x.fillStyle = y; x.beginPath(); x.ellipse(X, ey, er, er * 0.86, s * 0.15, 0, 7); x.fill(); x.fillStyle = '#0c0808'; x.beginPath(); x.ellipse(X, ey, 4.600, er * 0.76, 0, 0, 7); x.fill(); }
      else { x.fillStyle = b.yeux; x.beginPath(); x.arc(X, ey, er, 0, 7); x.fill(); }
      x.fillStyle = 'rgba(255,255,255,.95)'; x.beginPath(); x.arc(X - er * 0.3, ey - er * 0.35, er * 0.26, 0, 7); x.fill(); x.fillStyle = 'rgba(255,255,255,.35)'; x.beginPath(); x.arc(X + er * 0.3, ey + er * 0.4, er * 0.18, 0, 7); x.fill();
    });
    if (b.bec) {
      var bg = x.createLinearGradient(0, cy, 0, cy + 24); bg.addColorStop(0, '#ffb45a'); bg.addColorStop(1, '#d9762a'); x.fillStyle = bg; x.beginPath(); x.moveTo(cx - 13, cy + 4); x.quadraticCurveTo(cx, cy - 6, cx + 13, cy + 4); x.quadraticCurveTo(cx + 5, cy + 22, cx, cy + 24); x.quadraticCurveTo(cx - 5, cy + 22, cx - 13, cy + 4); x.fill(); x.strokeStyle = 'rgba(120,50,10,.7)'; x.lineWidth = 1.600; x.beginPath(); x.moveTo(cx - 12, cy + 7); x.quadraticCurveTo(cx, cy + 13, cx + 12, cy + 7); x.stroke();
    } else {
      var ny = b.piquants ? cy + 22 : cy + 26, nw = b.long ? 17 : b.piquants ? 11 : 10; x.fillStyle = b.nez; x.beginPath(); x.moveTo(cx - nw, ny - nw * 0.4); x.quadraticCurveTo(cx, ny - nw * 0.95, cx + nw, ny - nw * 0.4); x.quadraticCurveTo(cx + nw * 0.6, ny + nw * 0.7, cx, ny + nw * 0.8); x.quadraticCurveTo(cx - nw * 0.6, ny + nw * 0.7, cx - nw, ny - nw * 0.4); x.fill();
      x.fillStyle = 'rgba(255,255,255,.4)'; x.beginPath(); x.ellipse(cx - nw * 0.25, ny - nw * 0.35, nw * 0.4, nw * 0.16, 0, 0, 7); x.fill();
      x.strokeStyle = 'rgba(40,20,16,.75)'; x.lineWidth = 2; x.beginPath(); x.moveTo(cx, ny + nw * 0.8); x.lineTo(cx, ny + nw * 0.8 + 7); x.quadraticCurveTo(cx - 9, ny + nw + 15, cx - 18, ny + nw + 7); x.moveTo(cx, ny + nw * 0.8 + 7); x.quadraticCurveTo(cx + 9, ny + nw + 15, cx + 18, ny + nw + 7); x.stroke();
      if (b.moustaches) for (i = 0; i < 12; i++) { var s = i % 2 ? 1 : -1, k = Math.floor(i / 2); x.strokeStyle = 'rgba(255,255,255,.8)'; x.lineWidth = 1.200; x.beginPath(); x.moveTo(cx + s * 20, ny + 4 + k * 2); x.quadraticCurveTo(cx + s * 60, ny - 10 + k * 7, cx + s * (92 + h() * 16), ny - 12 + k * 12); x.stroke(); }
    }
    // l'herbe floue devant, et le bord de l'image un peu plus sombre
    for (i = 0; i < 70; i++) { var gx = h() * W, gh = 22 + h() * 34; x.strokeStyle = 'hsla(' + (85 + h() * 25) + ',38%,' + (28 + h() * 22) + '%,.75)'; x.lineWidth = 2 + h() * 3; x.beginPath(); x.moveTo(gx, H + 4); x.quadraticCurveTo(gx + (h() - 0.5) * 12, H - gh * 0.6, gx + (h() - 0.5) * 34, H - gh); x.stroke(); }
    var vg = x.createRadialGradient(W / 2, H / 2, 120, W / 2, H / 2, 280); vg.addColorStop(0, 'rgba(20,12,30,0)'); vg.addColorStop(1, 'rgba(20,12,30,.38)'); x.fillStyle = vg; x.fillRect(0, 0, W, H);
    try { cache[nom] = cv.toDataURL('image/jpeg', 0.88); } catch (err) { cache[nom] = ''; }
    return cache[nom];
  };

  /* ═════════ LA VILLE ═════════ */
  // une maison de la carte : f forme du toit, col couleur, faite : fenêtres allumées
  D.logis = function (f, col, etat, ico) {
    var allume = etat === 'fait', vitre = allume ? '#ffe37a' : '#4a4590', toit = ['#5a4fa8', '#c9506b', '#2f8d95', '#d9793a'][f % 4], s = '';
    s += e(50, 96, 46, 4, 'rgba(20,14,60,.3)', S0);
    s += [p('M50 6L6 42h88Z', toit), p('M14 42C14 12 86 12 86 42Z', toit), p('M10 42l12-28h56l12 28Z', toit), p('M8 42V24l28-14v14l28-14v14l28-14v32Z', toit)][f % 4];
    s += r(14, 42, 72, 54, 3, col) + om('M70 42h16v51q0 3-3 3H70Z') + r(20, 72, 14, 14, 3, vitre) + r(66, 72, 14, 14, 3, vitre) + p('M41 96V80q9-9 18 0v16Z', K.brun2) + c(54, 88, 1.6, K.jaune, S0);
    s += l('M74 16V2M68 5h12M70 10h8', N, 2.6);
    s += c(50, 50, 21, '#fff') + g('translate(35 35) scale(.3)', '<g stroke-width="4.500">' + (G[ico] || '') + '</g>');
    return s;
  };
  // le grand décor de l'accueil : 1200 sur 420. Les câbles ont une classe « fil » : les lettres y circulent
  D.ville = function () {
    var s = '', i, cols = ['#ff8a75', '#ffc766', '#7fc8d8', '#b79cf0', '#8fcf8a', '#ff9ebb', '#f2b27a'], toits = ['#5a4fa8', '#c9506b', '#2f8d95', '#d9793a'], h = hasard(5);
    s += '<path d="M0 420V260q90-60 190-20t210-30 220 10 200-34 190 30 190-10v214Z" fill="#6a5cb8" stroke="none" opacity=".55"/><path d="M0 420V320q140-60 300-20t320-20 300 10 280-20v150Z" fill="#4d4398" stroke="none" opacity=".7"/>';
    var M = [[20, 96, 120], [136, 84, 170], [240, 104, 128], [366, 88, 190], [470, 110, 110], [600, 92, 150], [708, 100, 200], [826, 96, 126], [938, 86, 176], [1040, 120, 132]], tops = [];
    M.forEach(function (m, i) {
      var x = m[0], w = m[1], H = m[2], y = 400 - H, k, j;
      tops.push([x + w / 2, y - 44]);
      s += l('M' + (x + w / 2) + ' ' + (y - 6) + 'V' + (y - 44) + 'm-10 8h20m-16 8h12', N, 3) + c(x + w / 2, y - 46, 4, K.rouge, ' stroke-width="2"');
      s += i % 3 === 0 ? p('M' + (x - 8) + ' ' + (y + 4) + 'L' + (x + w / 2) + ' ' + (y - 34) + 'L' + (x + w + 8) + ' ' + (y + 4) + 'Z', toits[i % 4]) : i % 3 === 1 ? p('M' + (x - 4) + ' ' + (y + 4) + 'v-18h' + (w + 8) + 'v18Z', toits[i % 4]) : p('M' + (x - 4) + ' ' + (y + 4) + 'Q' + (x + w / 2) + ' ' + (y - 46) + ' ' + (x + w + 4) + ' ' + (y + 4) + 'Z', toits[i % 4]);
      s += r(x, y, w, H + 20, 3, cols[i % 7]) + '<rect x="' + (x + w * 0.76) + '" y="' + y + '" width="' + w * 0.24 + '" height="' + (H + 20) + '" fill="rgba(42,35,80,.16)" stroke="none"/>';
      var nx = w > 100 ? 3 : 2, ny = Math.floor((H - 46) / 38);
      for (j = 0; j < ny; j++) for (k = 0; k < nx; k++) s += r(x + (k + 0.5) * w / nx - 10, y + 16 + j * 38, 20, 24, 3, h() < 0.68 ? '#ffe37a' : '#514a96', ' stroke-width="2.600"');
      s += p('M' + (x + w / 2 - 12) + ' 402v-30q12-12 24 0v30Z', K.brun2);
    });
    // les câbles, d'antenne en antenne
    for (i = 0; i < tops.length - 1; i++) { var a = tops[i], b = tops[i + 1], d = 'M' + a[0] + ' ' + a[1] + 'Q' + (a[0] + b[0]) / 2 + ' ' + (Math.max(a[1], b[1]) + 34) + ' ' + b[0] + ' ' + b[1]; s += l(d, N, 4.500) + '<path class="fil" d="' + d + '" fill="none" stroke="#ffd76a" stroke-width="1.800"/>'; }
    s += '<path d="M-20 398H1220V430H-20Z" fill="#3b3478"/>' + l('M20 412h60M140 412h60M260 412h60M380 412h60M500 412h60M620 412h60M740 412h60M860 412h60M980 412h60M1100 412h60', '#ffe9b0', 3);
    return s;
  };
  D.lettre = r(-15, -10, 30, 20, 3, '#fff') + l('M-15-8L0 3 15-8') + c(9, -5, 3, K.rouge, ' stroke-width="1.500"');
  window.Dessins = D;
})();
