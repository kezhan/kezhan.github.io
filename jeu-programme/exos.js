/* Les exercices du cahier de l'école : une fonction par ligne du programme, qui tire une question au hasard. k va de 0 (la plus simple) à 4.
 * Une question : { type, dit (la consigne, lue à voix haute), vue (dessin SVG), aide (ce qu'on explique après une erreur) } et, selon le type :
 *   choix   options [{ t texte ou v dessin, n nom lu }], bon                nombre  bon (un entier), u (unité écrite après)
 *   touche  la vue contient des cibles data-k, bon (la bonne)                ordre   items [{ t ou v, n }], bon [places dans l'ordre]
 *   construire  bon (dizaines et unités à poser)                              monnaie pieces [valeurs offertes], bon (somme), max (nombre de pièces au plus)
 *   points  l, h (quadrillage), traits [[a, b]], n (points à toucher), juste(points), sol (une solution), ferme (figure à fermer)
 *   robot   l, h, depart [x, y, sens], but [x, y], sol (un programme)        barres  noms, bon [hauteurs]
 *           cercle : le premier point est le centre, le deuxième est sur le cercle
 *   multi   options [{ v, g genre }], bon { genre: combien }                  cubes   modele [hauteurs, 3 sur 3], plan (dessin montré à la place du modèle)
 * Aucune question n'est tirée deux fois de suite dans une mission (jeu.js) ; verifier.js en tire des milliers et refait les calculs. */
(function (monde) {
  'use strict';
  var N = '\u00a0';
  function r(a, b) { return a + Math.floor(Math.random() * (b - a + 1)); }
  function un(t) { return t[r(0, t.length - 1)]; }
  function mel(t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = r(0, i), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function serie(n, f) { var t = []; for (var i = 0; i < n; i++) t.push(f(i)); return t; }
  function jusqua(f, ok) { for (var i = 0; i < 900; i++) { var x = f(); if (ok(x)) return x; } throw new Error('tirage impossible'); }
  // plusieurs nombres différents entre a et b
  function varies(n, a, b) { var t = []; while (t.length < n) { var x = r(a, b); if (t.indexOf(x) < 0) t.push(x); } return t; }
  function choix(bon, faux, plus) {      // bon et faux : du texte, ou { v, n }
    var o = function (x) { return typeof x === 'object' ? x : { t: String(x) }; }, vus = {}, t = [o(bon)], q; vus[t[0].t || t[0].n] = 1;
    faux.map(o).forEach(function (x) { var c = x.t || x.n; if (!vus[c]) { vus[c] = 1; t.push(x); } });
    q = mel(t); var res = { type: 'choix', options: q, bon: q.indexOf(t[0]) }; Object.keys(plus || {}).forEach(function (c) { res[c] = plus[c]; }); return res;
  }
  function nombre(bon, dit, vue, aide, u) { return { type: 'nombre', bon: bon, dit: dit, vue: vue || '', aide: aide || '', u: u || '' }; }

  /* ---------- les nombres en lettres (orthographe de 1990, comme dans le programme) ---------- */
  var L20 = 'zéro un deux trois quatre cinq six sept huit neuf dix onze douze treize quatorze quinze seize dix-sept dix-huit dix-neuf'.split(' '), L10 = ['', '', 'vingt', 'trente', 'quarante', 'cinquante', 'soixante'];
  function lettres(n) {
    if (n > 999) { var g = Math.floor(n / 1000), f = n % 1000; return (g > 1 ? L20[g] + '-' : '') + 'mille' + (f ? '-' + lettres(f) : ''); } if (n > 99) { var c = Math.floor(n / 100), s = n % 100; return (c > 1 ? L20[c] + '-' : '') + 'cent' + (s ? '-' + lettres(s) : c > 1 ? 's' : ''); } if (n < 20) return L20[n]; var d = Math.floor(n / 10), u = n % 10;
    if (n < 70) return L10[d] + (u === 1 ? '-et-un' : u ? '-' + L20[u] : ''); if (n < 80) return 'soixante-' + (u === 1 ? 'et-onze' : L20[10 + u]); return 'quatre-vingt' + (n === 80 ? 's' : '-' + L20[n - 80]);
  }
  var RANGS = 'premier deuxième troisième quatrième cinquième sixième septième huitième neuvième dixième onzième douzième treizième quatorzième quinzième seizième dix-septième dix-huitième dix-neuvième vingtième'.split(' ');
  function rang(n, f) { return n === 1 && f ? 'première' : n < 21 ? RANGS[n - 1] : lettres(n).replace(/(^|[^i])s$/, '$1').replace(/quatre$/, 'quatr').replace(/cinq$/, 'cinqu').replace(/neuf$/, 'neuv').replace(/([dntzr])e$/, '$1') + 'ième'; }

  /* ---------- les dessins ---------- */
  var C = ['#e2543b', '#2f8fd0', '#3fa66a', '#f2a52b', '#7a5bd0', '#e0669c'], NC = ['rouge', 'bleu', 'vert', 'orange', 'violet', 'rose'], E = '#2b3358';
  function svg(l, h, d) { return '<svg viewBox="0 0 ' + l + ' ' + h + '" aria-hidden="true" stroke-linecap="round" stroke-linejoin="round">' + d + '</svg>'; }
  function rect(x, y, l, h, f, s, w, rx) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" fill="' + (f || 'none') + '"' + (s ? ' stroke="' + s + '" stroke-width="' + (w || 2) + '"' : '') + (rx ? ' rx="' + rx + '"' : '') + '/>'; }
  function rond(x, y, R, f, s, w) { return '<circle cx="' + x + '" cy="' + y + '" r="' + R + '" fill="' + (f || 'none') + '"' + (s ? ' stroke="' + s + '" stroke-width="' + (w || 2) + '"' : '') + '/>'; }
  function trait(x, y, X, Y, s, w, plus) { return '<line x1="' + x + '" y1="' + y + '" x2="' + X + '" y2="' + Y + '" stroke="' + (s || E) + '" stroke-width="' + (w || 3) + '"' + (plus || '') + '/>'; }
  function forme(d, f, s, w) { return '<path d="' + d + '" fill="' + (f || 'none') + '" stroke="' + (s || E) + '" stroke-width="' + (w || 2.5) + '"/>'; }
  function mot(x, y, t, T, f, a) { return '<text x="' + x + '" y="' + y + '" font-size="' + (T || 20) + '" fill="' + (f || E) + '" text-anchor="' + (a || 'middle') + '" font-weight="800">' + t + '</text>'; }
  function a(x, y, d, e) { return '<g transform="translate(' + x + ' ' + y + ')' + (e ? ' scale(' + e + ')' : '') + '">' + d + '</g>'; }
  function cible(k, nom, x, y, l, h, d) { return '<g class="cible" data-k="' + k + '" role="button" tabindex="0" aria-label="' + nom + '"><rect class="fond" x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="10"/>' + d + '</g>'; }

  function barre(x, y, n, c) { return serie(n, function (i) { return rect(x, y + i * 12, 12, 12, c || '#f7c552', '#a87512', 1.5); }).join(''); }
  // d barres de dix, puis u cubes
  function cubes10(d, u) {
    var l = d * 22 + Math.ceil(u / 5) * 20 + 20, s = '', x = 6, i; for (i = 0; i < d; i++) { s += barre(x, 6, 10); x += 22; } x += 6;
    for (i = 0; i < u; i++) s += rect(x + Math.floor(i / 5) * 20, 6 + (i % 5) * 20, 13, 13, '#8fd0f0', '#1f6f9e', 1.5); return svg(Math.max(l, 90), 132, s);
  }
  function semis(n) {      // n perles posées sans ordre
    var t = [], s = ''; for (var i = 0; i < n; i++) t.push(jusqua(function () { return [r(12, 308), r(12, 158)]; }, function (p) { return t.every(function (q) { return Math.hypot(p[0] - q[0], p[1] - q[1]) > (n > 30 ? 18 : 22); }); }));
    t.forEach(function (p) { s += rond(p[0], p[1], 7.5, C[1], '#1d5f8d', 1.5); }); return svg(320, 170, s);
  }
  function piece(v, x, y) {      // euros : pièces de 1 et 2, billets de 5, 10, 20, 50
    if (v <= 2) return a(x, y, rond(24, 24, 22, v === 1 ? '#f0c64a' : '#d5d9de', '#8a6d1d', 2) + rond(24, 24, 14, v === 1 ? '#dfe3e7' : '#f0c64a', '#a88a35', 1) + mot(24, 31, v, 20));
    return a(x, y, rect(0, 4, 78, 40, { 5: '#cfd3cf', 10: '#f3a79a', 20: '#9cc3ea', 50: '#f6c987' }[v], '#5d6170', 2, 4) + rond(58, 24, 11, 'rgba(255,255,255,.55)') + mot(27, 31, v + N + '€', 19));
  }
  function bourse(t, l) { var x = 4, y = 4, s = '', L = l || 300, m = 0; t.forEach(function (v) { var w = v <= 2 ? 54 : 84; if (x + w > L) { x = 4; y += 54; } s += piece(v, x, y); x += w; m = Math.max(m, x); }); return { d: s, l: m + 2, h: y + 54 }; }
  function vueBourse(t, l) { var b = bourse(t, l); return svg(b.l, b.h, b.d); }
  var somme = function (t) { return t.reduce(function (s, x) { return s + x; }, 0); };
  function horloge(h, cibles) {
    var s = rond(100, 100, 94, '#fff', E, 6), i, x, y, g; for (i = 1; i <= 12; i++) { g = i * Math.PI / 6; x = 100 + 72 * Math.sin(g); y = 100 - 72 * Math.cos(g); s += cibles ? cible(i, String(i), x - 19, y - 19, 38, 38, mot(x, y + 8, i, 22)) : mot(x, y + 8, i, 22); }
    s += trait(100, 100, 100, 46, C[1], 6); if (h) { g = h * Math.PI / 6; s += trait(100, 100, 100 + 34 * Math.sin(g), 100 - 34 * Math.cos(g), C[0], 9); } return svg(200, 200, s + rond(100, 100, 7, E));
  }
  function regle(n, u) { var s = rect(0, 0, n * u + 24, 44, '#ffe9a8', '#b98a1c', 2, 4); for (var i = 0; i <= n; i++) { s += trait(12 + i * u, 0, 12 + i * u, 14, E, 2); if (i < n) s += trait(12 + (i + 0.5) * u, 0, 12 + (i + 0.5) * u, 8, E, 1); s += mot(12 + i * u, 32, i, 15); } return s; }
  function crayon(l, c) { return '<path d="M0 0h' + (l - 16) + 'l16 8-16 8H0z" fill="' + c + '" stroke="' + E + '" stroke-width="2"/><path d="M' + (l - 6) + ' 5l6 3-6 3z" fill="' + E + '"/>'; }
  function figure(f, T, c) {
    T = T || 60; c = c || C[1]; var b = 4, g = T - 4; return f === 'disque' ? rond(T / 2, T / 2, T / 2 - 4, c, E, 2.5) : f === 'carré' ? rect(b, b, T - 8, T - 8, c, E, 2.5) : f === 'rectangle' ? rect(b, T * 0.22, T - 8, T * 0.5, c, E, 2.5) : f === 'triangle' ? forme('M' + T / 2 + ' ' + b + 'L' + g + ' ' + (T - 6) + 'H' + b + 'z', c)
      : f === 'losange' ? forme('M' + T / 2 + ' ' + b + 'L' + T * 0.82 + ' ' + T / 2 + 'L' + T / 2 + ' ' + g + 'L' + T * 0.18 + ' ' + T / 2 + 'z', c) : f === 'ovale' ? '<ellipse cx="' + T / 2 + '" cy="' + T / 2 + '" rx="' + (T / 2 - 4) + '" ry="' + T * 0.27 + '" fill="' + c + '" stroke="' + E + '" stroke-width="2.5"/>'
        : forme(serie(5, function (i) { var g5 = i * Math.PI * 0.4; return (i ? 'L' : 'M') + (T / 2 + (T / 2 - 4) * Math.sin(g5)).toFixed(1) + ' ' + (T / 2 - (T / 2 - 4) * Math.cos(g5)).toFixed(1); }).join('') + 'z', c);      // pentagone
  }
  function solide(f, c) {      // carré de 100 sur 100
    c = c || C[1]; var o = 'rgba(0,0,0,.18)', w = 'rgba(255,255,255,.35)';
    if (f === 'boule') return rond(50, 50, 40, c, E, 2.5) + '<ellipse cx="38" cy="34" rx="12" ry="8" fill="' + w + '"/>' + '<path d="M12 60q38 20 76 0" fill="none" stroke="' + o + '" stroke-width="2.5"/>';
    if (f === 'cylindre') return forme('M20 22v56c0 14 60 14 60 0V22', c) + '<ellipse cx="50" cy="22" rx="30" ry="11" fill="' + c + '" stroke="' + E + '" stroke-width="2.5"/><ellipse cx="50" cy="22" rx="30" ry="11" fill="' + w + '"/>';
    if (f === 'cône') return forme('M50 8L18 78c0 14 64 14 64 0z', c) + '<path d="M18 78c0-13 64-13 64 0" fill="none" stroke="' + E + '" stroke-width="1.5" stroke-dasharray="4 4"/>';
    var b = f === 'cube' ? [18, 34, 48, 48, 18] : [6, 44, 70, 34, 18], x = b[0], y = b[1], l = b[2], h = b[3], p = b[4];
    return forme('M' + x + ' ' + y + 'l' + p + ' ' + -p + 'h' + l + 'l' + -p + ' ' + p + 'z', c) + forme('M' + x + ' ' + y + 'l' + p + ' ' + -p + 'h' + l + 'l' + -p + ' ' + p + 'z', w) + forme('M' + (x + l) + ' ' + y + 'l' + p + ' ' + -p + 'v' + h + 'l' + -p + ' ' + p + 'z', c) + forme('M' + (x + l) + ' ' + y + 'l' + p + ' ' + -p + 'v' + h + 'l' + -p + ' ' + p + 'z', o) + rect(x, y, l, h, c, E, 2.5);
  }
  // des objets de la maison qui ont la forme d'un solide (carré de 100)
  var OBJETS = {
    de: ['cube', 'le dé', function () { return solide('cube', '#fff') + rond(30, 46, 4, E) + rond(54, 70, 4, E) + rond(42, 58, 4, E); }], cadeau: ['cube', 'le cadeau', function () { return solide('cube', '#ef8fb1') + rect(38, 34, 9, 48, '#ffd44d') + forme('M42 25q-14-16-16-4t20 6q14-16 18-4t-22 2', '#ffd44d', E, 2); }],
    balle: ['boule', 'la balle', function () { return solide('boule', '#d9e84f') + '<path d="M20 24q24 26 0 52M80 24q-24 26 0 52" fill="none" stroke="#fff" stroke-width="4"/>'; }], orange: ['boule', 'l’orange', function () { return solide('boule', '#f79a2e') + forme('M50 12q8-12 18-6-4 10-18 6z', '#4fae5d', E, 2); }],
    conserve: ['cylindre', 'la boite de conserve', function () { return solide('cylindre', '#cfd6dc') + rect(21, 38, 58, 28, '#e2543b') + mot(50, 57, 'POIS', 15, '#fff'); }], tambour: ['cylindre', 'le tambour', function () { return solide('cylindre', '#e8505b') + forme('M20 36l15 38 15-34 15 34 15-38', 'none', '#ffd44d', 3); }],
    chaussures: ['pavé', 'la boite à chaussures', function () { return solide('pavé', '#d9a566') + rect(6, 44, 70, 9, '#b57d3f', E, 1.5); }], brique: ['pavé', 'la brique', function () { return solide('pavé', '#cf6a48'); }],
    cornet: ['cône', 'le chapeau de fête', function () { return solide('cône', '#9c7ae0') + rond(50, 9, 7, '#ffd44d', E, 2) + rond(44, 48, 5, '#fff') + rond(58, 66, 5, '#fff'); }], plot: ['cône', 'le plot de chantier', function () { return solide('cône', '#f5813a') + forme('M39 32q11 5 22 0l6 14q-17 7-34 0z', '#fff', E, 1.5); }]
  };
  function tete(i, x, y, e) { var cheveux = ['#5a3a22', '#e0a63c', '#2b2b2b', '#b5522b', '#7b4a2a', '#3b2a50'][i % 6], peau = ['#f7cda6', '#e8b48a', '#a8714a', '#f9dcc0', '#8a5a3a', '#f3c7a0'][i % 6]; return a(x, y, rond(20, 22, 16, peau, E, 2) + forme('M4 20Q6 2 20 3t16 17q-8-9-16-9T4 20z', cheveux, E, 2) + rond(14, 23, 2, E) + rond(26, 23, 2, E) + '<path d="M14 30q6 5 12 0" fill="none" stroke="' + E + '" stroke-width="2"/>', e); }
  var PRENOMS = ['Lina', 'Tom', 'Maya', 'Noé', 'Zoé', 'Sami', 'Alba', 'Hugo', 'Inès', 'Léo', 'Jade', 'Aliou'];
  function rangees(n, parRang, L, H, un1) { return svg(L * parRang, H * Math.ceil(n / parRang), serie(n, function (i) { return un1(i, (i % parRang) * L, Math.floor(i / parRang) * H); }).join('')); }
  function voiture(x, y, c) { return a(x, y, forme('M4 30v-9l8-2 7-10h20l9 10 8 2v9z', c, E, 2) + forme('M20 18l4-6h6v6zM33 18v-6h5l6 6z', '#dff2fb', E, 1.5) + rond(17, 31, 6, '#333', '#111', 2) + rond(43, 31, 6, '#333', '#111', 2)); }

  /* ---------- petits textes ---------- */
  function pl(n, m, M) { return n + N + (n > 1 ? M || m + 's' : m); }
  function cap(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function op(x, y, z) { return '<span class="calcul">' + [x, y, z].join(N) + '</span>'; }

  var X = {
    /* ===== les nombres ===== */
    compter: function (k) {
      if (k > 2) { var m = r(21, k > 3 ? 45 : 32); return nombre(m, 'Combien de perles ? Fais des paquets de dix dans ta tête.', semis(m), 'Compte les perles par paquets de dix, puis celles qui restent. Il y en a ' + m + '.'); }
      var d = r(k ? 3 : 1, k ? 8 : 3), u = k === 2 ? r(11, 18) : r(1, 9), n = d * 10 + u; if (k === 2) d = r(2, 7), n = d * 10 + u;
      return nombre(n, 'Combien de cubes ? Une barre, c’est dix cubes.', cubes10(d, u), u > 9 ? 'Avec dix petits cubes, on refait une barre : ' + (d + 1) + ' dizaines et ' + pl(u - 10, 'unité') + ', cela fait ' + n + '.' : pl(d, 'dizaine') + ' et ' + pl(u, 'unité') + ', cela fait ' + n + '.');
    },
    construire: function (k) { var n = k < 1 ? r(11, 29) : k < 3 ? r(31, 69) : r(71, 99), d = Math.floor(n / 10), u = n % 10; return { type: 'construire', bon: n, dit: 'Pose ' + (k % 2 ? lettres(n) : n) + ' cubes.', aide: n + ', c’est ' + pl(d, 'barre') + ' de dix et ' + pl(u, 'cube') + '.' }; },
    suite: function (k) {
      var p = [1, 1, 10, 2, 10][k], arriere = k > 3 || k === 1 && r(0, 1), n0 = p === 10 ? r(1, 45) : r(k ? 57 : 8, 88), t = serie(5, function (i) { return n0 + i * p; }), i = r(1, 4), bon; if (arriere) t.reverse(); bon = t[i];
      return nombre(bon, 'Quel nombre manque dans la file ?', svg(330, 74, t.map(function (x, j) { return a(4 + j * 65, 6, rect(0, 0, 60, 60, j === i ? '#fff7d6' : '#e8f3fb', j === i ? C[3] : '#7fb0d0', 3, 12) + mot(30, 40, j === i ? '?' : x, 27)); }).join('')), 'On ' + (arriere ? 'recule' : 'avance') + ' de ' + p + ' à chaque fois. Il manque ' + bon + '.');
    },
    ecritures: function (k) {
      var n = k < 2 ? r(17, 49) : r(51, 99), d = Math.floor(n / 10), u = n % 10; if (!u) { n += 3; u = 3; } var inv = u && d !== u ? u * 10 + d : n + 10 > 99 ? n - 10 : n + 10, proche = [inv, n + 1 > 99 ? n - 1 : n + 1, n > 60 ? n - 10 : n + 10];
      var F = [function (x) { return (x - x % 10) + ' + ' + x % 10; }, function (x) { return pl(Math.floor(x / 10), 'dizaine') + ' et ' + pl(x % 10, 'unité'); }, lettres, function (x) { return String(x); }], f = k === 1 || k === 3 ? 2 : k === 2 ? 1 : k === 4 ? un([0, 2]) : 0;
      proche = proche.filter(function (x) { return x % 10 && x > 10 && x < 100; }); if (k === 3) return choix(String(n), proche.map(String), { dit: 'Quel nombre est écrit ? ' + cap(lettres(n)) + '.', vue: '<p class="grand">' + lettres(n) + '</p>', aide: cap(lettres(n)) + ' s’écrit ' + n + '.' });
      return choix(F[f](n), proche.map(F[f]), { dit: 'Quelle étiquette va avec ' + n + ' ?', vue: k ? '<p class="grand">' + n + '</p>' : cubes10(d, u), aide: n + ', c’est ' + pl(d, 'dizaine') + ' et ' + pl(u, 'unité') + ' : ' + F[f](n) + '.' });
    },
    valeur: function (k) {
      var d = r(2, 9), u = jusqua(function () { return r(1, 9); }, function (x) { return x !== d; }), n = d * 10 + u, v = '<p class="grand">' + n + '</p>', m;
      if (k < 2) { m = k ? 'unités' : 'dizaines'; return nombre(k ? u : d, 'Dans ' + n + ', quel est le chiffre des ' + m + ' ?', v, 'Dans ' + n + ', le ' + d + ' compte les dizaines, le ' + u + ' compte les unités.'); }
      if (k === 2) return choix(pl(d * 10, 'cube'), [pl(d, 'cube'), pl(u, 'cube'), pl(u * 10, 'cube')], { dit: 'Dans ' + n + ', combien de cubes représente le chiffre ' + d + ' ?', vue: v, aide: 'Le ' + d + ' compte des dizaines : ' + d + ' dizaines, c’est ' + d * 10 + '.' });
      if (k === 3) return nombre(n, 'Quel nombre a ' + pl(u, 'unité') + ' et ' + pl(d, 'dizaine') + ' ?', '', pl(d, 'dizaine') + ', c’est ' + d * 10 + '. Avec ' + pl(u, 'unité') + ', cela fait ' + n + '.');
      return choix(d + ' dizaines', [d + ' unités', d * 10 + ' dizaines'], { dit: 'Pourquoi ' + n + ' n’est pas ' + (u * 10 + d) + ' ? Dans ' + n + ', le ' + d + ' veut dire…', vue: v, aide: 'Les mêmes chiffres, mais pas à la même place : dans ' + n + ', il y a ' + d + ' dizaines.' });
    },
    comparer: function (k) {
      var x = r(20, 98), y = k === 0 ? r(10, 99) : k === 1 ? (x % 10) * 10 + Math.floor(x / 10) : 0, n;
      if (k < 2) { if (y < 10) y += 10; if (r(0, 5) === 0) y = x; return choix(x < y ? '<' : x > y ? '>' : '=', ['<', '=', '>'], { dit: 'Quel signe va entre ' + x + ' et ' + y + ' ?', vue: '<p class="grand">' + x + ' <i class="trou">?</i> ' + y + '</p>', aide: x === y ? 'Les deux nombres sont égaux.' : 'Regarde d’abord les dizaines. ' + Math.max(x, y) + ' est plus grand que ' + Math.min(x, y) + ' : la pointe montre le plus petit.' }); }
      if (k === 2) { n = r(21, 88); return choix(n, [n - r(3, 9), n + r(12, 19) > 100 ? n - 12 : n + r(4, 9), n - 2], { dit: 'Quel nombre peut-on mettre entre ' + (n - 1) + ' et ' + (n + 2) + ' ?', vue: '<p class="grand">' + (n - 1) + ' &lt; <i class="trou">?</i> &lt; ' + (n + 2) + '</p>', aide: n + ' est plus grand que ' + (n - 1) + ' et plus petit que ' + (n + 2) + '.' }); }
      if (k === 3) { n = r(3, 9) * 10 - r(0, 1); return choix((n - 1) + ' et ' + (n + 1), [(n - 2) + ' et ' + n, n + ' et ' + (n + 2), (n - 10) + ' et ' + (n + 10 > 100 ? n + 9 : n + 10)], { dit: 'Quels nombres sont juste avant et juste après ' + n + ' ?', vue: '<p class="grand">' + n + '</p>', aide: 'Juste avant ' + n + ' : ' + (n - 1) + '. Juste après : ' + (n + 1) + '.' }); }
      n = jusqua(function () { return r(21, 98); }, function (z) { return z % 10; }); var b = n - n % 10; return choix(b + ' et ' + (b + 10), [b - 10 + ' et ' + b, b + 10 + ' et ' + (b + 20)].filter(function (z) { return !/1[1-9]0/.test(z); }), { dit: 'Entre quelles dizaines se trouve ' + n + ' ?', vue: '<p class="grand">' + n + '</p>', aide: n + ' est après ' + b + ' et avant ' + (b + 10) + '.' });
    },
    ranger: function (k) {
      var n = [3, 4, 4, 5, 5][k], t = k < 2 ? varies(n, 5, 60) : k < 4 ? varies(n, 11, 99) : jusqua(function () { var d = r(2, 8), u = r(2, 8); return mel([d * 10 + u, u * 10 + d, d * 10 + u + 1, u * 10, d * 10]); }, function (z) { return z.every(function (x, i) { return z.indexOf(x) === i; }); }), dec = k === 2 || k === 4, bon = t.map(function (x, i) { return i; }).sort(function (i, j) { return dec ? t[j] - t[i] : t[i] - t[j]; });
      return { type: 'ordre', items: t.map(function (x) { return { t: String(x) }; }), bon: bon, dit: dec ? 'Range du plus grand au plus petit : c’est l’ordre décroissant.' : 'Range du plus petit au plus grand : c’est l’ordre croissant.', aide: 'Compare d’abord les dizaines. L’ordre est : ' + bon.map(function (i) { return t[i]; }).join(', ') + '.' };
    },
    droite: function (k) {
      var o = k < 1 ? 0 : k < 3 ? r(1, 8) * 10 : r(11, 88), i = jusqua(function () { return r(k > 2 ? 2 : 1, 9); }, function (x) { return k > 2 || x !== 5; }), n = o + i;
      return { type: 'placer', n: 10, grand: 5, noms: serie(11, function (j) { return j === 0 || k < 3 && j === 10 || k < 2 && j === 5 || k > 2 && j === 1 ? o + j : ''; }), valeurs: serie(11, function (j) { return o + j; }), bon: i, dit: 'Plante le drapeau sur ' + n + '.', piste: 'Chaque trait, c’est un de plus.', aide: 'Chaque trait, c’est un de plus. On part de ' + o + ' et on avance de ' + i + ' : voilà ' + n + '.' };
    },
    ordinaux: function (k) { var n = [6, 10, 14, 20, 20][k], b = k < 1 ? r(2, 5) : r(Math.max(2, n - 9), n - 1), cs = serie(n, function () { return un(C); }); if (k > 2 && r(0, 2) === 0) b = 20; return { type: 'touche', bon: b, dit: 'Touche la ' + rang(b, 1) + ' voiture. La première est en haut à gauche.', vue: rangees(n, 5, 66, 58, function (i, x, y) { return cible(i + 1, 'voiture', x + 2, y + 2, 62, 54, voiture(x + 3, y + 12, cs[i]) + (i ? '' : mot(x + 33, y + 14, '1re', 13))); }), aide: 'On compte depuis la première, ligne par ligne : la ' + rang(b, 1) + ' est entourée.' }; },
    gobelets: function (k) {
      var n = k < 2 ? 5 : 7, b = r(2, n - 1), droite = k % 2 === 1 || k > 3, g = '<path d="M9 8h30l-5 40H14z" fill="#f28c5a" stroke="' + E + '" stroke-width="2.5"/><path d="M8 8h32v7H8z" fill="#ffd0a8" stroke="' + E + '" stroke-width="2"/>';
      return { type: 'touche', bon: droite ? n + 1 - b : b, dit: 'Le jeton est caché sous le ' + rang(b) + ' gobelet en partant de la ' + (droite ? 'droite' : 'gauche') + '. Touche-le.', vue: rangees(n, n, 48, 60, function (i, x, y) { return cible(i + 1, 'gobelet', x, y + 2, 48, 56, a(x, y + 4, g)); }), aide: 'On part de la ' + (droite ? 'droite' : 'gauche') + ' et on compte jusqu’à ' + b + '.' };
    },
    rang: function (k) {
      var p = un([2, 3, 4, 5]), o = r(1, 12), t = k > 2 ? varies(6, 3, 90) : serie(5 + (k > 1), function (i) { return o + i * p; }), b = r(2, t.length), v = svg(t.length * 56, 58, t.map(function (x, i) { return a(i * 56 + 3, 4, rect(0, 0, 50, 50, '#eef6ee', '#6fae7c', 2.5, 10) + mot(25, 34, x, 23)); }).join(''));
      if (k % 2) return choix(rang(b), [rang(b - 1), rang(b + 1), rang(b === 5 ? 3 : 5)], { dit: 'Dans cette liste, à quelle place est le nombre ' + t[b - 1] + ' ?', vue: v, aide: 'On compte les places depuis la gauche : ' + t[b - 1] + ' est le ' + rang(b) + '.' });
      return nombre(t[b - 1], 'Quel est le ' + rang(b) + ' nombre de la liste ?', v, 'On compte les places depuis la gauche : le ' + rang(b) + ' nombre est ' + t[b - 1] + '.');
    },
    devant: function (k) {
      var n = k < 2 ? r(5, 7) : r(9, 14), b = r(3, n - 1), q = k % 3, v = k < 2 ? svg(n * 42 + 36, 48, rect(0, 4, 30, 40, '#d98f4e', E, 2, 4) + mot(15, 30, '€', 20) + serie(n, function (i) { return (i === b - 1 ? rect(35 + i * 42, 1, 42, 46, '#fff0b8', C[3], 3, 9) : '') + tete(i, 36 + i * 42, 2); }).join('')) : '';
      if (q === 2) return nombre(b + 1, 'Dans la file, il y a ' + b + ' personnes devant moi. À quelle place suis-je ? Écris le nombre.', '', b + ' personnes passent avant, puis c’est moi : je suis à la place ' + (b + 1) + '.');
      return q ? nombre(n - b, 'Il y a ' + n + ' personnes dans la file. Je suis le ' + rang(b) + '. Combien de personnes sont derrière moi ?', v, 'Jusqu’à moi, il y a ' + b + ' personnes. ' + n + ' − ' + b + ' = ' + (n - b) + '.') : nombre(b - 1, 'Il y a ' + n + ' personnes à la caisse. Je suis le ' + rang(b) + ' dans la file. Combien de personnes sont devant moi ?', v, 'Si je suis le ' + rang(b) + ', ' + (b - 1) + ' personnes passent avant moi.');
    },
    motifs: function (k) {
      if (k === 4) { var o = r(1, 3), p = un([2, 3, 5]), b1 = r(7, 9), t = serie(5, function (i) { return o + i * p; }); return nombre(o + (b1 - 1) * p, 'Dans cette suite, quel est le ' + rang(b1) + ' nombre ?', '<p class="grand">' + t.join(', ') + '…</p>', 'On avance de ' + p + ' à chaque fois. Le ' + rang(b1) + ' nombre est ' + (o + (b1 - 1) * p) + '.'); }
      var L = k < 1 ? 2 : k < 3 ? 3 : 4, l = k % 2 === 1, m = l ? mel('ABGFKR'.split('')).slice(0, L) : mel(['disque', 'carré', 'triangle', 'losange']).slice(0, L), b = k < 1 ? r(9, 13) : r(14, 20), c = {}, d = function (x, T) { return l ? mot(T / 2, T * 0.78, x, T * 0.8) : figure(x, T, c[x]); }; m.forEach(function (x, i) { c[x] = C[i]; });
      var vu = L * 2 + 1, bon = m[(b - 1) % L], opt = function (x) { return { v: svg(50, 50, d(x, 50)), n: x }; };
      return choix(opt(bon), m.filter(function (x) { return x !== bon; }).map(opt), { dit: 'La suite se répète. ' + (l ? 'Quelle est la ' + rang(b, 1) + ' lettre ?' : 'Quelle est la ' + rang(b, 1) + ' figure ?'), vue: svg(vu * 38 + 26, 40, serie(vu, function (i) { return a(i * 38, 2, d(m[i % L], 36)); }).join('') + mot(vu * 38 + 12, 28, '…', 26)), aide: 'Le motif a ' + L + ' dessins, puis il recommence. On compte jusqu’à ' + b + '.' });
    },

    /* ===== les opérations ===== */
    sens: function (k) {
      var y = r(2, 8), x = jusqua(function () { return r(9, 30); }, function (z) { return z !== 3 * y; }), A = x + ' + ' + y, B = x + ' − ' + y, D = y + ' + ' + y, h = un(k < 2 ? [['Tom a ' + x + ' billes. Il en gagne ' + y + '.', A], ['Il y a ' + x + ' oiseaux. ' + y + ' s’envolent.', B], ['Zoé a ' + x + ' images. Elle en donne ' + y + '.', B]] : [['Lina a ' + x + ' euros. Tom a ' + y + ' euros de moins. Combien a Tom ?', B], ['Il reste ' + x + ' bonbons. J’en ai mangé ' + y + '. Combien y en avait-il avant ?', A], ['Sami a gagné ' + y + ' billes. Il en a maintenant ' + x + '. Combien en avait-il avant ?', B]]);
      if (k > 2) { var p = r(12, 40), q = jusqua(function () { return r(11, 45); }, function (z) { return z !== p; }), s = p + q; return choix(q, [s, p, s + p], { dit: 'On sait que ' + p + ' + ' + q + ' = ' + s + '. Combien fait ' + s + ' − ' + p + ' ?', vue: '<p class="grand">' + p + ' + ' + q + ' = ' + s + '<br>' + s + ' − ' + p + ' = <i class="trou">?</i></p>', aide: 'La soustraction défait l’addition : si on enlève ' + p + ' à ' + s + ', il reste ' + q + '.' }); }
      return choix(h[1], [A, B, D], { dit: h[0] + ' Quel calcul raconte cette histoire ?', vue: '', aide: 'Fais l’histoire dans ta tête : en a-t-on plus, ou moins ? C’est ' + h[1] + '.' });
    },
    symboles: function (k) {
      var x = r(6, 20), y = r(2, 5), plus = r(0, 1);
      if (k < 2) return choix(plus ? '+' : '−', ['+', '−', '='], { dit: 'Quel signe manque ?', vue: '<p class="grand">' + x + ' <i class="trou">?</i> ' + y + ' = ' + (plus ? x + y : x - y) + '</p>', aide: x + (plus ? ' + ' : ' − ') + y + ' = ' + (plus ? x + y : x - y) + '. ' + (plus ? 'On a ajouté.' : 'On a enlevé.') });
      if (k === 2) return choix(y + ' + ' + x, [x + ' − ' + y, y + ' + ' + (x + 1), x + y + ' + ' + y], { dit: 'Qu’est-ce qui est égal à ' + x + ' + ' + y + ' ?', vue: '<p class="grand">' + x + ' + ' + y + ' = <i class="trou">?</i></p>', aide: 'Quand on ajoute, l’ordre ne change rien : ' + x + ' + ' + y + ' = ' + y + ' + ' + x + '.' });
      var u = r(3, 8), b = r(1, 5) * 10 + 10 - u, d = b + u, z = r(1, 6), vrai = r(0, 1), e = vrai ? b + ' + ' + u + ' = ' + d : b + ' + ' + u + ' = ' + d + ' + ' + z; if (k > 3 && vrai) e = b + ' + ' + (u + z) + ' = ' + d + ' + ' + z;
      return choix(vrai ? 'vrai' : 'faux', ['vrai', 'faux'], { dit: 'Cette égalité est-elle vraie ou fausse ?', vue: '<p class="grand">' + e + '</p>', aide: 'Le signe = dit que les deux côtés valent pareil. ' + (vrai ? 'Ici, c’est vrai.' : 'Ici, à gauche ' + d + ', à droite ' + (d + z) + ' : c’est faux.') });
    },
    posee: function (k) {
      var t = k < 1 ? jusqua(function () { return [r(12, 60), r(12, 39)]; }, function (z) { return z[0] % 10 + z[1] % 10 < 10; }) : k < 4 ? jusqua(function () { return [r(15, 68), r(k < 3 ? 13 : 4, k < 3 ? 39 : 9)]; }, function (z) { return z[0] % 10 + z[1] % 10 > 9 && z[0] + z[1] <= 100; }) : jusqua(function () { return [r(14, 40), r(3, 9), r(21, 48)]; }, function (z) { return somme(z) <= 100; }), n = somme(t), u = somme(t.map(function (x) { return x % 10; }));
      return nombre(n, 'Calcule cette addition posée.', svg(130, 30 + t.length * 34, t.map(function (x, i) { return (x > 9 ? mot(66, 28 + i * 34, Math.floor(x / 10), 30) : '') + mot(96, 28 + i * 34, x % 10, 30) + (i ? mot(30, 28 + i * 34, '+', 28) : ''); }).join('') + trait(18, 8 + t.length * 34 + 4, 116, 8 + t.length * 34 + 4, E, 4)), 'On commence par les unités : ' + t.map(function (x) { return x % 10; }).join(' + ') + ' = ' + u + (u > 9 ? '. On écrit ' + u % 10 + ' et on retient ' + Math.floor(u / 10) + '.' : '.') + ' Le résultat est ' + n + '.');
    },
    fois: function (k) {
      var g = r(2, k < 2 ? 4 : 5), p = jusqua(function () { return r(2, 6); }, function (z) { return z !== g && g * z <= 30; }), v = svg(g * 74, 74, serie(g, function (i) { return a(i * 74 + 3, 4, '<ellipse cx="34" cy="34" rx="33" ry="32" fill="#fff3dc" stroke="#d6a45c" stroke-width="2.5"/>' + serie(p, function (j) { return rond(20 + (j % 3) * 14, p > 3 ? 25 + Math.floor(j / 3) * 18 : 34, 6.5, C[0], '#8c2c1c', 1.5); }).join('')); }).join('')), add = serie(g, function () { return p; }).join(' + ');
      if (k < 2) return choix(g + ' fois ' + p, [g + ' et ' + p, g + ' fois ' + (p + 1), (g + 1) + ' fois ' + p], { dit: 'Quels mots vont avec ce dessin ?', vue: v, aide: 'Il y a ' + g + ' assiettes, et ' + p + ' cerises dans chacune : ' + g + ' fois ' + p + '.' });
      if (k === 2) return choix(add, [g + ' + ' + p, serie(g + 1, function () { return p; }).join(' + '), p + ' + ' + p + ' + ' + g], { dit: 'Quelle addition dit la même chose que ' + g + ' fois ' + p + ' ?', vue: v, aide: g + ' fois ' + p + ', c’est ' + add + '.' });
      return nombre(g * p, 'Combien font ' + g + ' fois ' + p + ' ?', k > 3 ? '' : v, g + ' fois ' + p + ', c’est ' + add + ' = ' + g * p + '.');
    },

    /* ===== le calcul dans la tête ===== */
    tables: function (k) { var x = r(k < 2 ? 1 : 3, k < 1 ? 5 : 10), y = r(k < 2 ? 1 : 3, k < 1 ? 5 : 10), s = x + y, f = k < 2 ? 0 : k === 2 ? 1 : r(1, 3), T = '<i class="trou">?</i>', v = [x + ' + ' + y + ' = ' + T, x + ' + ' + T + ' = ' + s, T + ' + ' + y + ' = ' + s, s + ' = ' + x + ' + ' + T][f], b = [s, y, x, y][f]; return nombre(b, 'Complète l’égalité.', '<p class="grand">' + v + '</p>', x + ' + ' + y + ' = ' + s + '. Il fallait ' + b + '.'); },
    doubles: function (k) {
      var x = k < 3 ? r(2, 10) : un([20, 30, 40, 50]), f = k === 1 || k === 4 ? 1 : k === 2 ? 2 : 0;
      return f === 1 ? nombre(x, 'Quelle est la moitié de ' + 2 * x + ' ?', '', 'La moitié de ' + 2 * x + ' est ' + x + ', car ' + x + ' + ' + x + ' = ' + 2 * x + '.') : f === 2 ? nombre(x, 'De quel nombre ' + 2 * x + ' est-il le double ?', '<p class="grand">double de <i class="trou">?</i> = ' + 2 * x + '</p>', x + ' + ' + x + ' = ' + 2 * x + ' : ' + 2 * x + ' est le double de ' + x + '.') : nombre(2 * x, 'Quel est le double de ' + x + ' ?', '', 'Le double de ' + x + ', c’est ' + x + ' + ' + x + ' = ' + 2 * x + '.');
    },
    pm2: function (k) { var y = k < 2 ? 1 : 2, n = k > 2 ? r(2, 8) * 10 + (r(0, 1) ? 9 : 1) : r(12, 88), m = n % 10 === 1 || n % 10 !== 9 && r(0, 1); return nombre(m ? n - y : n + y, 'Combien font ' + n + (m ? ' moins ' : ' plus ') + y + ' ?', op(n, m ? '−' : '+', y), (m ? 'On recule' : 'On avance') + ' de ' + y + N + 'pas' + ' dans la file des nombres : ' + (m ? n - y : n + y) + '.'); },
    pm10: function (k) { var n = r(k ? 21 : 11, 89), m = k % 2 === 1 || k > 3; return nombre(m ? n - 10 : n + 10, 'Combien font ' + n + (m ? ' moins ' : ' plus ') + '10 ?', op(n, m ? '−' : '+', 10), 'On ' + (m ? 'enlève' : 'ajoute') + ' une dizaine, les unités ne bougent pas : ' + (m ? n - 10 : n + 10) + '.'); },
    pmdiz: function (k) { var m = k % 2 === 1 || k > 3, y = (k < 1 ? r(2, 4) : r(2, 7)) * 10, n = m ? r(y + 1, 99) : r(11, 99 - y), v = m ? n - y : n + y; return nombre(v, 'Combien font ' + n + (m ? ' moins ' : ' plus ') + y + ' ?', op(n, m ? '−' : '+', y), y + ', c’est ' + y / 10 + ' dizaines. On les ' + (m ? 'enlève' : 'ajoute') + ', et les unités ne bougent pas : ' + v + '.'); },
    complement: function (k) { var u = r(1, 9), d = k < 1 ? r(1, 2) : r(3, 9), n = d * 10 + u, h = (d + 1) * 10; return nombre(10 - u, 'Combien faut-il ajouter à ' + n + ' pour arriver à ' + h + ' ?', '<p class="grand">' + n + ' + <i class="trou">?</i> = ' + h + '</p>', 'De ' + u + ' à 10, il faut ' + (10 - u) + '. Donc ' + n + ' + ' + (10 - u) + ' = ' + h + '.'); },
    petit: function (k) { var t = jusqua(function () { return [r(11, 91), r(2, 8)]; }, function (z) { var s = z[0] % 10 + z[1]; return k < 2 ? s < 10 : s > 10 && z[0] < 90; }), n = t[0], y = t[1], c = 10 - n % 10; return nombre(n + y, 'Combien font ' + n + ' plus ' + y + ' ?', op(n, '+', y), k < 2 ? 'Seules les unités changent : ' + n % 10 + ' + ' + y + ' = ' + (n % 10 + y) + '. Cela fait ' + (n + y) + '.' : 'On va d’abord à la dizaine : ' + n + ' + ' + c + ' = ' + (n + c) + ', puis encore ' + (y - c) + '. Cela fait ' + (n + y) + '.'); },
    plus9: function (k) { var n = jusqua(function () { return r(k < 1 ? 12 : 23, k < 1 ? 28 : 90); }, function (x) { return x % 10 > 1; }); return nombre(n + 9, 'Combien font ' + n + ' plus 9 ?', op(n, '+', 9), 'On ajoute 10, puis on enlève 1 : ' + n + ' + 10 = ' + (n + 10) + ', et ' + (n + 10) + ' − 1 = ' + (n + 9) + '.'); },
    deux: function (k) { var t = jusqua(function () { return [r(12, 79), r(11, 79)]; }, function (z) { var u = z[0] % 10 + z[1] % 10; return z[0] + z[1] <= 100 && z[1] % 10 && (k < 2 ? u < 10 : u > 10); }), x = t[0], y = t[1], d = x - x % 10 + y - y % 10, u = x % 10 + y % 10; return nombre(x + y, 'Combien font ' + x + ' plus ' + y + ' ?', op(x, '+', y), 'Les dizaines ensemble : ' + d + '. Les unités ensemble : ' + u + '. ' + d + ' + ' + u + ' = ' + (x + y) + '.'); },
    moitie: function (k) { var d = k < 1 ? 1 : k < 3 ? un([2, 4]) : un([6, 8, 3, 5]), u = r(1, 4) * 2, n = d * 10 + u, h = n / 2; return nombre(h, 'Quelle est la moitié de ' + n + ' ?', k < 2 ? cubes10(d, u) : '', n + ', c’est ' + d * 10 + ' et ' + u + '. La moitié de ' + d * 10 + ' est ' + d * 5 + ', la moitié de ' + u + ' est ' + u / 2 + '. Cela fait ' + h + '.'); },
    casser: function (k) { var d = k < 1 ? r(1, 3) : r(4, 9), y = r(2, 9), n = d * 10; return nombre(n - y, 'Combien font ' + n + ' moins ' + y + ' ?', k < 2 ? cubes10(d, 0) : op(n, '−', y), 'On casse une dizaine : 10 − ' + y + ' = ' + (10 - y) + '. Il reste ' + (n - y) + '.'); },

    /* ===== les problèmes ===== */
    pb1: function (k) {
      var x = k < 1 ? r(12, 19) : r(24, 58), y = k < 1 ? r(2, 9) : k < 3 ? r(4, 9) : r(12, 21), z = r(8, 15), s = x + y, q = [[y + ' + ' + x, s, 'Il y a ' + x + ' filles et ' + y + ' garçons dans la cour. Combien d’enfants en tout ?', x + ' + ' + y],
        ['', x - y, 'Léa a ' + x + ' euros. Elle achète un livre à ' + y + ' euros. Combien lui reste-t-il ?', x + ' − ' + y], ['', y, 'Il y avait ' + s + ' oiseaux dans l’arbre. Il n’en reste plus que ' + x + '. Combien se sont envolés ?', s + ' − ' + x],
        ['', s, 'J’ai mangé ' + y + ' bonbons de la boite. Il en reste ' + x + '. Combien y en avait-il avant ?', x + ' + ' + y], ['', s + z, 'Le train a trois wagons : ' + x + ' passagers dans le premier, ' + y + ' dans le deuxième, ' + z + ' dans le troisième. Combien de passagers en tout ?', x + ' + ' + y + ' + ' + z]][k];
      return nombre(q[1], q[2], '', q[3] + ' = ' + q[1] + '.');
    },
    pb2: function (k) {
      var x = r(18, 28), y = r(3, 9), z = r(2, Math.min(7, 30 - x + y)), w = r(5, 12), v = r(3, 9), p = r(2, 8), q = [['Il y avait ' + x + ' enfants dans le bus. ' + y + ' descendent, puis ' + z + ' montent. Combien d’enfants sont dans le bus maintenant ?', x - y + z, x + ' − ' + y + ' = ' + (x - y) + ', puis ' + (x - y) + ' + ' + z + ' = ' + (x - y + z) + '.'],
        ['Sur l’étagère, il y a ' + x + ' livres : ' + y + ' albums, ' + z + ' bandes dessinées, et le reste, des livres sur les animaux. Combien de livres sur les animaux ?', x - y - z, y + ' + ' + z + ' = ' + (y + z) + ', puis ' + x + ' − ' + (y + z) + ' = ' + (x - y - z) + '.'],
        ['Maya a ' + w + ' billes. Elle en gagne ' + v + ' le matin et ' + p + ' l’après-midi. Combien en a-t-elle le soir ?', w + v + p, w + ' + ' + v + ' = ' + (w + v) + ', puis ' + (w + v) + ' + ' + p + ' = ' + (w + v + p) + '.']][k % 3 === 0 ? 0 : k % 3 === 1 ? 2 : 1]; return nombre(q[1], q[0], '', q[2]);
    },
    pb3: function (k) {
      var g = r(2, 5), p = jusqua(function () { return r(2, 9); }, function (z) { return z * g <= 30 && z * g > 7; }), n = g * p, f = k < 2 ? 0 : k === 2 ? 1 : k === 3 ? 2 : r(1, 2), croix = svg(200, Math.ceil(n / 10) * 22 + 4, serie(n, function (i) { return a((i % 10) * 19 + Math.floor((i % 10) / 5) * 8 + 3, Math.floor(i / 10) * 22 + 4, trait(0, 0, 11, 11, C[1], 3) + trait(11, 0, 0, 11, C[1], 3)); }).join(''));
      return f === 0 ? nombre(n, 'Paul apporte ' + g + ' paquets de biscuits. Il y a ' + p + ' biscuits dans chaque paquet. Combien de biscuits en tout ?', '', g + ' fois ' + p + ' : ' + serie(g, function () { return p; }).join(' + ') + ' = ' + n + '.')
        : f === 1 ? nombre(p, 'Il y a ' + n + ' élèves. On fait des équipes de ' + g + '. Combien d’équipes ?', croix, 'On fait des groupes de ' + g + ' jusqu’à ' + n + ' : il y en a ' + p + '.') : nombre(p, g + ' enfants se partagent ' + n + ' images. Chacun en a autant. Combien d’images pour chaque enfant ?', croix, 'On distribue une image à chacun, encore et encore : chacun en a ' + p + ', car ' + g + ' fois ' + p + ' = ' + n + '.');
    },

    /* ===== longueurs et masses ===== */
    lexlong: function (k) {
      if (k % 2) { var pres = r(0, 1), px = [70, 150, 280], o = mel([0, 1, 2]), b = pres ? 0 : 2; return { type: 'touche', bon: b, dit: 'Touche l’arbre qui est le plus ' + (pres ? 'près' : 'loin') + ' de la maison.', vue: svg(330, 110, trait(0, 98, 330, 98, '#7fb56a', 6) + rect(6, 56, 40, 40, '#f3d9a4', E, 2.5) + forme('M2 58L26 32l24 26z', C[0]) + px.map(function (x, i) { return cible(i, 'arbre', x - 6, 28, 48, 70, a(x, 34, rect(14, 34, 8, 28, '#8a5a34', E, 2) + rond(18, 22, 18, ['#4fae5d', '#6dbb58', '#3b8f55'][o[i]], E, 2.5))); }).join('')), aide: 'L’arbre le plus ' + (pres ? 'près' : 'loin') + ' est entouré.' }; }
      var l = varies(2, 5, 15).map(function (x) { return x * 18; }), long = r(0, 1), bon = (l[0] > l[1]) === !!long ? 0 : 1; if (Math.abs(l[0] - l[1]) < 36) l[l[0] > l[1] ? 0 : 1] += 36;
      return { type: 'touche', bon: bon, dit: 'Touche le serpent le plus ' + (long ? 'long' : 'court') + '.', vue: svg(340, 128, l.map(function (x, i) { return cible(i, 'serpent', 2, 4 + i * 62, 336, 56, a(16, 32 + i * 62, trait(0, 0, x, 0, C[2 + i], 18) + rond(x - 2, -3, 2.5, '#fff') + trait(x + 9, 0, x + 18, 0, C[0], 2))); }).join('')), aide: 'Ils partent du même endroit : celui qui va le plus loin est le plus long.' };
    },
    objets: function (k) {
      var n = k < 2 ? 3 : 5, t = varies(n, 6, k < 3 ? 16 : 14).map(function (x) { return x * (k < 3 ? 17 : 12); }), long = r(0, 1), b, dec = t.map(function () { return k < 3 ? 6 : r(0, 9) * 12; });
      if (k > 0 && k < 4) return { type: 'ordre', items: t.map(function (x, i) { return { v: svg(280, 24, a(2, 4, crayon(x, C[i]))), n: 'crayon ' + NC[i] }; }), bon: t.map(function (x, i) { return i; }).sort(function (i, j) { return t[i] - t[j]; }), haut: true, dit: 'Range les crayons, du plus court au plus long.', aide: 'Regarde où s’arrête chaque crayon : ils partent tous du même côté.' };
      b = t.indexOf(Math[long ? 'max' : 'min'].apply(null, t)); return { type: 'touche', bon: b, dit: 'Touche le crayon le plus ' + (long ? 'long' : 'court') + '.', vue: svg(300, n * 46, t.map(function (x, i) { return cible(i, 'crayon ' + NC[i], 2, i * 46 + 1, 296, 44, a(dec[i], i * 46 + 15, crayon(x, C[i]))); }).join('')), aide: k < 3 ? 'Ils partent du même côté : on regarde où ils s’arrêtent.' : 'Attention, ils ne partent pas du même endroit ! Il faut regarder toute la longueur.' };
    },
    segments: function (k) {
      var u = 18, x = r(5, 12), y = jusqua(function () { return r(4, 13); }, function (z) { return z !== x && (k > 1 || Math.abs(z - x) > 1); }), dessus = k > 2, s = function (i, l, Y, c) { return cible(i, 'trait ' + NC[c], 2, Y - 24, 316, 48, serie(l, function (j) { return rect(20 + j * u + (i ? (k ? 36 : 0) : 0), Y - 16, u, 7, j % 2 ? '#fff' : '#ffe08a', '#b98a1c', 1); }).join('') + trait(20 + (i && k ? 36 : 0), Y, 20 + (i && k ? 36 : 0) + l * u, Y, C[c], 6)); };
      return dessus ? segEcart(x, y, svg(320, 104, s(0, x, 30, 0) + s(1, y, 82, 1)))
        : { type: 'touche', bon: x > y ? 0 : 1, dit: 'Compte les cases de la bandelette. Touche le trait le plus long.', vue: svg(320, 104, s(0, x, 30, 0) + s(1, y, 82, 1)), aide: 'Le trait rouge mesure ' + x + ' cases, le trait bleu ' + y + '.' };
    },
    regle: function (k) {
      var L = k < 2 ? r(2, 6) : r(4, 10), u = 32, d = k === 4 ? r(1, 3) : 0; if (d) L = Math.min(L, 10 - d); var n = 10;
      if (k === 3) { var s = rect(0, 30, n * u + 24, 44, '#ffe9a8', '#b98a1c', 2, 4) + trait(12, 16, 26, 16, C[0], 5), i; for (i = 0; i <= n; i++) s += cible(i, i + ' centimètres', 12 + i * u - 16, 2, 32, 74, trait(12 + i * u, 30, 12 + i * u, 44, E, 2) + mot(12 + i * u, 64, i, 15)); return { type: 'touche', bon: L, dit: 'Je trace un trait de ' + L + ' centimètres, en partant du zéro. Touche l’endroit où je m’arrête.', vue: svg(n * u + 26, 80, s), aide: 'On part de 0 et on s’arrête à ' + L + '.' }; }
      return nombre(L, 'Combien de centimètres mesure ce trait ?', svg(n * u + 26, 78, trait(12 + d * u, 14, 12 + (d + L) * u, 14, C[0], 6) + a(0, 28, regle(n, u))), d ? 'Le trait ne part pas de zéro : il va de ' + d + ' à ' + (d + L) + '. ' + (d + L) + ' − ' + d + ' = ' + L + '.' : 'Le trait part de 0 et s’arrête à ' + L + ' : il mesure ' + L + ' centimètres.', 'cm');
    },
    unites: function (k) { var q = un([['un crayon', 'cm'], ['un livre', 'cm'], ['une gomme', 'cm'], ['une piscine', 'm'], ['un autobus', 'm'], ['une cuillère', 'cm'], ['le couloir de l’école', 'm'], ['un arbre', 'm']]); if (k % 2) { var c = r(0, 1); return choix(c ? 'cm' : 'm', ['cm', 'm', 'kg'], { dit: 'Comment écrit-on ' + (c ? 'centimètre' : 'mètre') + ' en abrégé ?', vue: '<p class="grand">' + (c ? 'centimètre' : 'mètre') + '</p>', aide: 'm, c’est le mètre. cm, c’est le centimètre.' }); } return choix(q[1] === 'cm' ? 'en centimètres' : 'en mètres', ['en centimètres', 'en mètres'], { dit: 'Pour mesurer ' + q[0] + ', on compte plutôt…', vue: '', aide: 'Un centimètre, c’est la largeur d’un doigt. Un mètre, c’est un grand pas. Pour ' + q[0] + ', on prend le ' + (q[1] === 'cm' ? 'centimètre' : 'mètre') + '.' }); },
    reperes: function (k) { var t = [['une trousse', '20 cm', ['2 cm', '1 m']], ['la hauteur d’une porte', '2 m', ['20 cm', '20 m']], ['un lit d’enfant', '1 m et 60 cm', ['16 cm', '16 m']], ['la largeur d’un doigt', '1 cm', ['1 m', '30 cm']], ['une baguette de pain', '60 cm', ['6 cm', '6 m']], ['une petite voiture (le jouet)', '7 cm', ['70 cm', '7 m']], ['un autobus', '12 m', ['12 cm', '1 m']], ['une brosse à dents', '15 cm', ['2 cm', '1 m']], ['un grand pas d’adulte', '1 m', ['10 cm', '10 m']], ['une fourmi', '1 cm', ['20 cm', '1 m']]], q = t[(k * 2 + r(0, 1)) % 10]; return choix(q[1], q[2], { dit: 'Quelle est la longueur la plus juste pour ' + q[0] + ' ?', vue: '', aide: 'Pense à ta règle, puis à une porte de 2 m. Pour ' + q[0] + ', c’est environ ' + q[1] + '.' }); },
    cent: function (k) { var x = r(1, 9) * 10; if (k === 0) return nombre(100, 'Un mètre, c’est combien de centimètres ?', '<p class="grand">1 m = <i class="trou">?</i> cm</p>', 'Un mètre, c’est cent centimètres.', 'cm'); if (k === 2) return choix('1 m', [x + ' cm'], { dit: 'Qu’est-ce qui est le plus long ?', vue: '', aide: '1 m, c’est 100 cm. C’est plus long que ' + x + ' cm.' }); if (k === 4) { x = r(11, 89); return nombre(100 - x, 'Un ruban mesure un mètre. J’en coupe ' + x + ' centimètres. Combien de centimètres reste-t-il ?', '', '1 m = 100 cm. 100 − ' + x + ' = ' + (100 - x) + '.', 'cm'); } return nombre(100 - x, 'Combien de centimètres manque-t-il pour faire un mètre ?', '<p class="grand">' + x + ' cm + <i class="trou">?</i> cm = 1 m</p>', '1 m = 100 cm, et ' + x + ' + ' + (100 - x) + ' = 100.', 'cm'); },
    lexmasse: function (k) { var t = [['une plume', 0], ['un éléphant', 9], ['une feuille de papier', 1], ['un vélo', 6], ['une pomme', 3], ['une voiture', 8], ['un ballon de baudruche', 0.5], ['une chaise', 5], ['un œuf', 2], ['un camion', 8.5]], lourd = r(0, 1), n = k < 2 ? 2 : 3, q = jusqua(function () { return mel(t).slice(0, n); }, function (z) { z = z.map(function (x) { return x[1]; }).sort(function (x, y) { return x - y; }); return z.every(function (x, i) { return !i || x - z[i - 1] >= 1; }); }).sort(function (x, y) { return lourd ? y[1] - x[1] : x[1] - y[1]; }); return lexMasse(q, lourd); },
    balance: function (k) {
      var boite = function (x, y, i) { return a(x, y, rect(0, 0, 40, 32, C[i], E, 2.5, 4) + mot(20, 24, 'ABC'[i], 22, '#fff')); }, bal = function (i, j) { return a(0, 0, forme('M80 128h40M100 128V44', 'none', E, 6) + trait(34, 34 + 18, 166, 34 - 6, '#b98a1c', 7) + a(14, 52, forme('M-6 40h52q-4 14-26 14T-6 40z', '#d8dde3') + boite(0, 8, i)) + a(146, 26, forme('M-6 40h52q-4 14-26 14T-6 40z', '#d8dde3') + boite(0, 8, j)) + rond(100, 44, 6, E)); };      // i est du côté bas : plus lourd
      if (k < 2) { var h = r(0, 1), L = r(0, 1), v = bal(h, 1 - h); return choix({ t: 'la boite ' + 'AB'[L ? h : 1 - h] }, [{ t: 'la boite ' + 'AB'[L ? 1 - h : h] }], { dit: 'Quelle boite est la plus ' + (L ? 'lourde' : 'légère') + ' ?', vue: svg(200, 134, v), aide: 'Le plateau qui descend porte la boite la plus lourde.' }); }
      var o = mel([0, 1, 2]), croissant = k !== 3; return { type: 'ordre', items: serie(3, function (i) { return { t: 'ABC'[i], n: 'boite ' + 'ABC'[i] }; }), bon: croissant ? [o[2], o[1], o[0]] : o, dit: 'Regarde les deux pesées. Range les boites, de la plus ' + (croissant ? 'légère à la plus lourde.' : 'lourde à la plus légère.'), vue: svg(410, 134, (k > 3 ? bal(o[1], o[2]) + a(210, 0, bal(o[0], o[1])) : bal(o[0], o[1]) + a(210, 0, bal(o[1], o[2])))), aide: 'ABC'[o[0]] + ' est plus lourde que ' + 'ABC'[o[1]] + ', et ' + 'ABC'[o[1]] + ' est plus lourde que ' + 'ABC'[o[2]] + '.' };
    },

    /* ===== la monnaie et l'heure ===== */
    lexmonnaie: function (k) {
      var x = r(4, 20), y = jusqua(function () { return r(3, 25); }, function (z) { return z !== x; }), cher = r(0, 1), t = [['un ballon', x], ['un livre', y]].sort(function (p, q) { return cher ? q[1] - p[1] : p[1] - q[1]; });
      if (k % 2 === 0 && k < 4) return choix(t[0][0] + ' à ' + t[0][1] + ' €', [t[1][0] + ' à ' + t[1][1] + ' €'], { dit: 'Qu’est-ce qui est le ' + (cher ? 'plus' : 'moins') + ' cher ?', vue: '', aide: 'Le ' + (cher ? 'plus' : 'moins') + ' cher, c’est le prix le plus ' + (cher ? 'grand' : 'petit') + ' : ' + t[0][1] + ' euros.' });
      var q = un([['Je paie 7 € avec un billet de 10 €. Le marchand me redonne 3 €. Il me…', 'rend la monnaie', ['fait un cadeau', 'vend un billet']], ['L’argent en papier, c’est…', 'un billet', ['une pièce', 'un reste']], ['L’argent rond, en métal, c’est…', 'une pièce', ['un billet', 'une somme']], ['Ce qu’on n’a pas dépensé, c’est…', 'le reste', ['le prix', 'la pièce']], ['Tout l’argent mis ensemble, c’est…', 'la somme', ['le reste', 'le billet']]]); return choix(q[1], q[2], { dit: q[0], vue: '', aide: 'On dit : ' + q[1] + '.' });
    },
    deuxbourses: function (k) {
      var t = jusqua(function () { var g = k < 2 ? [1, 2, 5] : [1, 2, 5, 10, 20], p = serie(r(4, 6), function () { return un([1, 2]); }), q = serie(k < 2 ? 1 : 2, function () { return un(g.slice(2)); }); return r(0, 1) ? [p, q] : [q, p]; }, function (z) { return somme(z[0]) !== somme(z[1]); }), m = somme(t[0]) > somme(t[1]) ? 0 : 1, b = t.map(function (x) { return bourse(x, 170); }), h = Math.max(b[0].h, b[1].h) + 12, H = b.map(function (x) { return x.h; });
      if (k === 3) { var n = 10; return choix({ t: 'pareil' }, [{ t: 'les pièces' }, { t: 'le billet' }], { dit: 'Dix pièces de 1 euro, ou un billet de 10 euros : qu’est-ce qui vaut le plus ?', vue: vueBourse(serie(n, function () { return 1; }).concat([10]), 280), aide: 'Dix fois 1 euro, cela fait 10 euros : c’est pareil.' }); }
      return { type: 'touche', bon: m, dit: 'Touche la bourse qui vaut le plus d’argent.', vue: svg(372, h, cible(0, 'bourse de gauche', 2, 2, 180, h - 4, a(8, 6 + (h - 12 - H[0]) / 2, b[0].d)) + cible(1, 'bourse de droite', 190, 2, 180, h - 4, a(196, 6 + (h - 12 - H[1]) / 2, b[1].d))), aide: 'À gauche : ' + somme(t[0]) + ' euros. À droite : ' + somme(t[1]) + ' euros. Le nombre de pièces ne compte pas, c’est leur valeur.' };
    },
    bourse: function (k) { var t = k < 1 ? serie(r(3, 5), function () { return un([1, 2]); }) : k < 3 ? [10].concat(serie(r(2, 4), function () { return un([1, 2, 5]); })) : jusqua(function () { return serie(r(4, 6), function () { return un([1, 2, 5, 10, 20, 50]); }); }, function (z) { return somme(z) <= 100 && somme(z) > 30; }); t.sort(function (x, y) { return y - x; }); if (k > 1) t = mel(t); return nombre(somme(t), 'Combien d’euros en tout ?', vueBourse(t, 290), 'On commence par les plus grands : ' + t.slice().sort(function (x, y) { return y - x; }).join(' + ') + ' = ' + somme(t) + '.', '€'); },
    payer: function (k) { var P = k < 2 ? [1, 2, 5] : k < 4 ? [1, 2, 5, 10] : [2, 5, 10, 20], n = k < 1 ? r(4, 9) : k < 2 ? r(8, 14) : k < 4 ? r(13, 38) : un([24, 26, 27, 29, 32, 34, 37, 42]), g = moins(n, P); return { type: 'monnaie', pieces: P, bon: n, max: k > 2 ? g.length : 0, dit: k > 2 ? 'Paie ' + n + ' euros avec le moins de pièces et de billets possible.' : 'Paie juste ' + n + ' euros.', aide: 'Par exemple : ' + g.join(' + ') + ' = ' + n + '.' }; },
    rendre: function (k) {
      var b = k < 2 ? 10 : k < 4 ? 20 : 50, p = k < 2 ? r(2, 8) : r(b - 9, b - 2), o = un(['un livre', 'un ballon', 'une plante', 'un jeu de cartes']);
      if (k === 1 || k === 4) { var x = r(3, 6), y = r(2, 9 - x); if (k === 1) return nombre(x + y, 'J’achète un cahier à ' + x + ' euros et un stylo à ' + y + ' euros. Combien dois-je payer en tout ?', '', x + ' + ' + y + ' = ' + (x + y) + '.', '€'); }
      if (k === 3) return { type: 'monnaie', pieces: [1, 2, 5], bon: b - p, max: 0, dit: 'Ton client achète ' + o + ' à ' + p + ' euros. Il donne un billet de ' + b + ' euros. Rends-lui la monnaie.', aide: 'De ' + p + ' à ' + b + ', il manque ' + (b - p) + ' euros.' };
      return nombre(b - p, 'J’achète ' + o + ' à ' + p + ' euros. Je donne un billet de ' + b + ' euros. Combien me rend-on ?', vueBourse([b]), 'De ' + p + ' à ' + b + ', il y a ' + (b - p) + '. On me rend ' + (b - p) + ' euros.', '€');
    },
    heure: function (k) { var h = k < 1 ? un([3, 6, 9]) : r(1, 12); if (k > 1 && k < 4) return choix({ v: horloge(h), n: heures(h) }, varies(4, 1, 12).filter(function (x) { return x !== h; }).slice(0, 2).map(function (x) { return { v: horloge(x), n: heures(x) }; }), { dit: 'Quelle horloge montre ' + heures(h) + ' ?', vue: '', aide: 'La grande aiguille est sur 12. La petite, la rouge, montre ' + h + '.' }); return choix(heures(h), [heures(h === 12 ? 6 : 12), heures(h % 12 + 1), heures((h + 6) % 12 + 1)], { dit: 'Quelle heure est-il ?', vue: horloge(h), aide: 'La grande aiguille est sur 12. La petite, la rouge, montre ' + h + ' : il est ' + heures(h) + '.' }); },
    aiguilles: function (k) { var h = k < 1 ? un([3, 6, 9]) : r(1, 12), m = k > 2; return { type: 'touche', bon: h, dit: 'Il est ' + heures(h) + (m && h < 6 ? ' de l’après-midi' : m && h > 6 && h < 12 ? ' du matin' : '') + '. Sur quel nombre va la petite aiguille ?', vue: horloge(0, true), aide: 'À ' + heures(h) + ', la petite aiguille est sur ' + h + ', et la grande sur 12.', horloge: true }; },
    moments: function (k) { var t = [['On se lève', 7, 'le matin'], ['On déjeune', 12, 'à midi'], ['On goute', 4, 'l’après-midi'], ['On se couche', 8, 'le soir'], ['L’école commence', 8, 'le matin']], q = t[k], f = mel([2, 3, 10, 11, 5].filter(function (x) { return x !== q[1]; })).slice(0, 2); return choix({ v: horloge(q[1]), n: heures(q[1]) }, f.map(function (x) { return { v: horloge(x), n: heures(x) }; }), { dit: q[0] + ' ' + q[2] + '. Quelle horloge va le mieux ?', vue: '', aide: q[0] + ' vers ' + heures(q[1]) + '.' }); },

    /* ===== solides et figures ===== */
    solides: function (k) {
      var S = ['cube', 'boule', 'cône', 'cylindre', 'pavé'], b = un(S), v, t;
      if (k < 2) { t = mel(S); return { type: 'touche', bon: b, dit: 'Touche ' + LE[b] + '.', vue: rangees(5, 3, 104, 104, function (i, x, y) { return cible(t[i], 'solide ' + (i + 1), x + 1, y + 1, 102, 102, a(x + 2, y + 2, solide(t[i], C[(i * 2 + 1) % 6]))); }), aide: 'Voilà ' + LE[b] + (b === 'boule' ? ', entourée.' : ', entouré.') }; }
      t = Object.keys(OBJETS); v = mel(t.filter(function (o) { return OBJETS[o][0] === b; }))[0]; t = mel([v].concat(mel(t.filter(function (o) { return OBJETS[o][0] !== b; })).slice(0, k < 4 ? 3 : 5)));
      return { type: 'touche', bon: v, dit: 'Quel objet a la forme d’' + { cube: 'un cube', boule: 'une boule', 'cône': 'un cône', cylindre: 'un cylindre', 'pavé': 'un pavé' }[b] + ' ?', vue: rangees(t.length, t.length > 4 ? 3 : 2, 104, 104, function (i, x, y) { return cible(t[i], OBJETS[t[i]][1], x + 1, y + 1, 102, 102, a(x + 2, y + 2, OBJETS[t[i]][2]())); }), aide: cap(OBJETS[v][1]) + ' a la forme d’' + (b === 'boule' ? 'une ' : 'un ') + b + '.' };
    },
    nomsolides: function (k) { var b = ['cube', 'boule', 'pavé', 'cube', 'pavé'][k], o = k > 2 ? un(Object.keys(OBJETS).filter(function (x) { return OBJETS[x][0] === b; })) : ''; return choix((b === 'boule' ? 'une ' : 'un ') + b, ['un cube', 'une boule', 'un pavé'].concat(k > 1 ? ['un cylindre'] : []), { dit: 'Comment s’appelle ce solide ?', vue: svg(100, 100, o ? OBJETS[o][2]() : solide(b, un(C))), aide: { cube: 'Toutes ses faces sont des carrés : c’est un cube.', boule: 'C’est rond de partout et ça roule : c’est une boule.', 'pavé': 'Il est en longueur, comme une boite à chaussures : c’est un pavé.' }[b] }); },
    face: function (k) {
      var b = k % 2 ? 'pavé' : 'cube'; if (k < 2) return nombre(6, 'Combien de faces a ce ' + b + ' ? Pense aux faces cachées.', svg(100, 100, solide(b, C[2])), 'Dessus, dessous, devant, derrière, et deux côtés : 6 faces.');
      if (k === 2) return nombre(3, 'Sur ce dessin, combien de faces du cube voit-on ?', svg(100, 100, solide('cube', C[4])), 'On voit le dessus, le devant et un côté : 3 faces. Les 3 autres sont cachées.');
      if (k === 3) { var c = r(1, 5); return nombre(6 - c, 'Je colle une gommette sur ' + pl(c, 'face') + ' d’un pavé. Combien de faces n’ont pas de gommette ?', svg(100, 100, solide('pavé', C[3])), 'Un pavé a 6 faces. 6 − ' + c + ' = ' + (6 - c) + '.'); }
      return choix('une boule', ['un cube', 'un pavé'], { dit: 'Quel solide n’a pas de face plate ?', vue: '', aide: 'La boule est ronde de partout : elle n’a aucune face plate.' });
    },
    faces: function (k) {
      if (k === 0) return choix('un carré', ['un triangle', 'un disque', 'un rectangle allongé'], { dit: 'Toutes les faces d’un cube ont la même forme. Laquelle ?', vue: svg(100, 100, solide('cube', C[1])), aide: 'Les 6 faces d’un cube sont des carrés.' });
      if (k === 1) return choix('6 carrés', ['4 carrés', '6 triangles', '2 carrés'], { dit: 'Quelles sont les faces d’un cube ?', vue: svg(100, 100, solide('cube', C[5])), aide: 'Un cube a 6 faces, et ce sont toutes des carrés.' });
      if (k === 2) return choix('des rectangles', ['des triangles', 'des disques'], { dit: 'Quelle forme ont les faces de cette boite ?', vue: svg(100, 100, solide('pavé', C[3])), aide: 'Les faces de cette boite sont des rectangles.' });
      if (k === 3) return choix('un cube', ['un pavé', 'un cylindre'], { dit: 'J’ai 6 faces, et ce sont 6 carrés. Qui suis-je ?', vue: '', aide: '6 carrés pareils : c’est le cube.' });
      return nombre(2, 'Ce pavé a deux bouts carrés. Combien de ses faces sont des carrés ?', svg(130, 100, a(6, 0, rect(0, 44, 84, 34, C[2], E, 2.5) + forme('M0 44l18-18h84l-18 18z', '#8fd3a6') + forme('M84 44l18-18v34L84 78z', '#ffd44d'))), 'Les deux bouts sont des carrés. Les 4 autres faces sont des rectangles.');
    },
    assembler: function (k) {
      var f = function (l, h, c) { return svg(100, 80, rect(50 - l / 2, 40 - h / 2, l, h, c, E, 2.5)); }, o = function (g, l, h, c, n) { return { v: f(l, h, c), g: g, n: n }; }, t, b;
      if (k < 2) { t = serie(6, function () { return o('carré', 46, 46, C[1], 'carré'); }).concat(serie(k ? 3 : 2, function () { return o('faux', 86, 46, C[3], 'rectangle'); })); b = { 'carré': 6 }; return { type: 'multi', options: mel(t), bon: b, dit: 'Choisis les faces pour fabriquer un cube.', modele: svg(100, 100, solide('cube', C[1])), aide: 'Un cube a besoin de 6 carrés pareils.' }; }
      t = []; [['grand', 90, 60, C[3], 'grand rectangle'], ['long', 90, 26, C[2], 'rectangle long et fin'], ['petit', 60, 26, C[1], 'petit rectangle']].forEach(function (x) { for (var i = 0; i < (k > 3 ? 3 : 2); i++) t.push(o(x[0], x[1], x[2], x[3], x[4])); }); if (k < 4) t.push(o('faux', 60, 60, '#fff', 'carré'), o('faux', 60, 60, '#fff', 'carré')); if (k === 3) t.push(o('grand', 90, 60, C[3], 'grand rectangle'));
      return { type: 'multi', options: mel(t), bon: { grand: 2, long: 2, petit: 2 }, dit: 'Choisis les 6 faces pour fabriquer ce pavé. Elles vont par deux.', modele: svg(130, 100, a(4, 0, rect(0, 54, 90, 26, C[2], E, 2.5) + forme('M0 54l30-34h90L90 54z', C[3]) + forme('M90 54l30-34v26L90 80z', C[1]))), aide: 'Deux grandes (dessus, dessous), deux longues (devant, derrière), deux petites (les bouts).' };
    },
    formes: function (k) {
      var F = ['disque', 'carré', 'rectangle', 'triangle'], b = un(F), t;
      if (k < 2) { t = mel(F.concat(k ? ['losange', 'pentagone'] : ['ovale'])); return { type: 'touche', bon: b, dit: 'Touche ' + LE[b] + '.', vue: rangees(t.length, 3, 90, 90, function (i, x, y) { return cible(t[i], 'figure ' + (i + 1), x + 1, y + 1, 88, 88, a(x + 10, y + 10, figure(t[i], 70, C[i]))); }), aide: 'Voilà ' + LE[b] + ', entouré en jaune.' }; }
      if (k === 2) { t = { 'carré': [44, 74, 34, 34], rectangle: [104, 74, 34, 56], disque: [0], triangle: [0] }; b = un(F); return { type: 'touche', bon: b, dit: 'Dans l’image, touche ce qui a la forme d’un ' + b + '.', vue: svg(200, 180, rect(26, 62, 148, 100, '#fbe3b8', E, 2.5) + cible('triangle', 'le toit', 46, 2, 134, 60, forme('M100 6L182 62H18z', C[0])) + cible('disque', 'le soleil', 0, 0, 44, 44, rond(22, 22, 17, '#ffd44d', E, 2.5)) + cible('carré', 'la fenêtre', 38, 74, 50, 50, rect(43, 79, 40, 40, '#dff2fb', E, 2.5)) + cible('rectangle', 'la porte', 108, 84, 48, 78, rect(114, 88, 36, 74, '#8a5a34', E, 2.5))), aide: { disque: 'Le soleil est dessiné comme un disque.', 'carré': 'La fenêtre est un carré.', rectangle: 'La porte est un rectangle.', triangle: 'Le toit est un triangle.' }[b] }; }
      if (k === 3) return choix('deux triangles', ['deux carrés', 'un disque et un triangle'], { dit: 'Avec quoi ce rectangle est-il fait ?', vue: svg(150, 90, forme('M10 10h130L10 80z', C[2]) + forme('M140 10v70H10z', C[3])), aide: 'Une ligne d’un coin à l’autre coupe le rectangle en deux triangles.' });
      t = r(3, 5); return nombre(t, 'Combien de triangles dans cette guirlande ?', svg(7 * 46, 60, trait(0, 6, 322, 6, E, 3) + mel(serie(7, function (i) { return i < t ? 'triangle' : un(['carré', 'disque', 'losange']); })).map(function (x, i) { return a(i * 46, 6, x === 'triangle' ? forme('M4 2h38L23 40z', C[i % 6]) : figure(x, 46, C[i % 6])); }).join('')), 'Un triangle a 3 côtés. Il y en a ' + t + '.');
    },
    nomformes: function (k) { var F = ['disque', 'carré', 'rectangle', 'triangle'], b = k < 4 ? F[(k + 1) % 4] : un(F), p = b === 'triangle' ? svg(100, 90, forme(un(['M10 80L90 70 30 10z', 'M10 12h80L70 80z', 'M12 80V14l76 66z']), un(C))) : svg(100, 90, a(50, 45, '<g transform="rotate(' + (b === 'disque' ? 0 : un([0, 0, 20, 35, 45])) + ')">' + (b === 'disque' ? rond(0, 0, 36, un(C), E, 2.5) : b === 'carré' ? rect(-26, -26, 52, 52, un(C), E, 2.5) : rect(-38, -19, 76, 38, un(C), E, 2.5)) + '</g>')); return choix('un ' + b, F.map(function (x) { return 'un ' + x; }), { dit: 'Comment s’appelle cette figure ?', vue: p, aide: { disque: 'Il est rond, sans côté : c’est un disque.', 'carré': 'Quatre côtés de la même longueur et des coins bien droits : c’est un carré, même s’il est penché.', rectangle: 'Quatre coins droits, deux côtés longs et deux courts : c’est un rectangle.', triangle: 'Trois côtés : c’est un triangle.' }[b] }); },
    sommets: function (k) {
      var F = [['triangle', 3], ['carré', 4], ['rectangle', 4], ['pentagone', 5]], f = F[k < 3 ? k : r(0, 3)], c = k % 2;
      if (k === 4) return choix('un carré', ['un triangle', 'un rectangle allongé'], { dit: 'J’ai 4 sommets, et mes 4 côtés ont la même longueur. Qui suis-je ?', vue: '', aide: 'Quatre côtés égaux et des coins droits : c’est le carré.' });
      return nombre(f[1], 'Combien de ' + (c ? 'côtés' : 'sommets') + ' a cette figure ?', svg(100, 100, figure(f[0], 100, C[k])), c ? 'Un côté, c’est un bord droit. Il y en a ' + f[1] + '.' : 'Un sommet, c’est une pointe. Il y en a ' + f[1] + '.');
    },
    oeil: function (k) {
      var n = k < 2 ? 5 : 6, b = r(1, n - 2), p = [0, 0.25, -0.2, 0.4, -0.35][k], e = [30, 26, 24, 22, 20][k] * (r(0, 1) ? 1 : -1), pts = serie(n, function (i) { var x = 34 + i * (n > 5 ? 52 : 64), y = 75 + (x - 165) * p * 0.6; return [x, i === b ? y + e : y]; });
      return { type: 'touche', bon: b, dit: 'Un plot n’est pas aligné avec les autres. Touche-le.', vue: svg(330, 160, pts.map(function (z, i) { return cible(i, 'plot', z[0] - 24, z[1] - 28, 48, 56, forme('M' + z[0] + ' ' + (z[1] - 16) + 'l11 30h-22z', C[3]) + trait(z[0] - 14, z[1] + 15, z[0] + 14, z[1] + 15, E, 4)); }).join('')), aide: 'Imagine une ligne droite qui passe par tous les plots : un seul est à côté.' };
    },
    verifregle: function (k) {
      var al = r(0, 1), p = [0, 0.3, -0.25, 0.15, -0.4][k], d = [16, 14, 12, 10, 9][k] * (r(0, 1) ? 1 : -1), f = function (x) { return 80 + (x - 160) * p; }, x2 = r(110, 210), P = [[36, f(36)], [x2, f(x2) + (al ? 0 : d)], [284, f(284)]], ang = Math.atan2(P[2][1] - P[0][1], P[2][0] - P[0][0]) * 180 / Math.PI;
      return ouiNon(al, P, ang);
    },
    trait: function (k) { var l = 7, h = 5, P = k < 1 ? (function () { var y = r(0, 4); return [[0, y], [r(4, 6), y]]; })() : k < 2 ? (function () { var x = r(0, 6); return [[x, 0], [x, r(3, 4)]]; })() : jusqua(function () { return [[r(0, 6), r(0, 4)], [r(0, 6), r(0, 4)]]; }, function (z) { return Math.abs(z[0][0] - z[1][0]) > 1 && Math.abs(z[0][1] - z[1][1]) > 0; }), i = P.map(function (z) { return z[1] * l + z[0]; }); return { type: 'points', l: l, h: h, traits: [], croix: i, n: 2, sol: i, trace: true, juste: function (s) { return s.length === 2 && i.indexOf(s[0]) >= 0 && i.indexOf(s[1]) >= 0 && s[0] !== s[1]; }, dit: 'Trace la droite qui passe par les deux croix : touche une croix, puis l’autre.', aide: 'La règle se pose sur les deux croix.' }; },
    quadrillage: function (k) {
      var l = 7, h = 6, I = function (x, y) { return y * l + x; }, x, y, w, t;
      if (k === 0 || k === 2) { w = k ? r(4, 5) : r(3, 5); t = k ? r(3, 5) : 2; if (w === t) t--; x = r(0, 6 - w); y = r(0, 5 - t); var c = [I(x, y), I(x + w, y), I(x + w, y + t), I(x, y + t)], o = r(0, 3), bon = c[(o + 3) % 4]; return { type: 'points', l: l, h: h, traits: [[c[o], c[(o + 1) % 4]], [c[(o + 1) % 4], c[(o + 2) % 4]]], n: 1, sol: [bon], ferme: [c[(o + 2) % 4], c[o]], juste: function (s) { return s.length === 1 && s[0] === bon; }, dit: 'Finis le rectangle : touche le sommet qui manque.', aide: 'En face, les côtés d’un rectangle ont la même longueur. Compte les carreaux.' }; }
      if (k === 1 || k === 3) { w = k > 1 ? 3 : 2; x = r(0, 6 - w); y = r(0, 5 - w); var v = k > 1, A = I(x, y), B = v ? I(x, y + w) : I(x + w, y); return { type: 'points', l: l, h: h, traits: [[A, B]], n: 2, ferme: [B, A], sol: v ? [I(x + w, y + w), I(x + w, y)] : [I(x + w, y + w), I(x, y + w)], juste: function (s) { var g = function (q, w2) { return v ? q >= 0 && s.indexOf(I(q, y)) >= 0 && s.indexOf(I(q, y + w)) >= 0 && q < l : q >= 0 && q < h && s.indexOf(I(x, q)) >= 0 && s.indexOf(I(x + w, q)) >= 0; }; return s.length === 2 && (v ? g(x + w) || g(x - w) : g(y + w) || g(y - w)); }, dit: 'Finis le carré : touche les deux sommets qui manquent.', aide: 'Les 4 côtés d’un carré ont la même longueur : ici, ' + w + ' carreaux.' }; }
      x = r(0, 3); y = r(1, 4); A = I(x, y); B = I(x + 3, y); return { type: 'points', l: l, h: h, traits: [[A, B]], n: 1, ferme: [B, A], sol: [I(x + 1, y - 1)], juste: function (s) { return s.length === 1 && Math.floor(s[0] / l) !== y; }, dit: 'Fabrique un triangle : touche un troisième sommet.', aide: 'Le troisième sommet ne doit pas être sur la même ligne que les deux autres.' };
    },

    /* ===== se repérer ===== */
    mots: function (k) {
      var lits = { 'sur': [100, 32], 'sous': [100, 118], 'à gauche de': [26, 118], 'à droite de': [174, 118], 'au-dessus de': [100, 4] }, n = k < 2 ? ['sur', 'sous'] : ['sur', 'sous', 'à gauche de', 'à droite de'], b;
      if (k > 2) { var dv = r(0, 1), bx = rect(66, 50, 68, 60, C[3], E, 3, 5), bl = rond(k > 3 ? 84 : 116, dv ? 98 : 48, 24, C[0], E, 2.5); return choix(dv ? 'devant la boite' : 'derrière la boite', ['devant la boite', 'derrière la boite', 'dans la boite'], { dit: 'Où est la balle ?', vue: svg(200, 130, dv ? bx + bl : bl + bx), aide: dv ? 'On voit toute la balle, et elle cache un morceau de la boite : elle est devant.' : 'La boite cache un morceau de la balle : la balle est derrière.' }); }
      b = un(n); var ta = function (x) { return x + ' la table'; }; return choix(ta(b), n.concat(['sur', 'sous', 'à gauche de']).map(ta), { dit: 'Où est le ballon ?', vue: svg(200, 140, rect(56, 52, 88, 12, '#b97a45', E, 2.5) + rect(62, 64, 9, 72, '#8a5a34', E, 2) + rect(129, 64, 9, 72, '#8a5a34', E, 2) + rond(lits[b][0], lits[b][1] + 2, 17, C[1], E, 2.5)), aide: 'Le ballon est ' + ta(b) + '.' });
    },
    situer: function (k) {
      var n = k < 2 ? 5 : 9, p = mel(serie(12, function (i) { return i; })).slice(0, n), v = function () { return rangees(n, k < 2 ? 5 : 3, 78, 74, function (i, x, y) { return cible(i, PRENOMS[p[i]], x + 2, y + 1, 74, 72, tete(p[i], x + 18, y + 4) + mot(x + 39, y + 64, PRENOMS[p[i]], 16)); }); }, b, d;
      if (k === 0) { b = r(1, 3); d = 'Qui est entre ' + PRENOMS[p[b - 1]] + ' et ' + PRENOMS[p[b + 1]] + ' ?'; } else if (k === 1) { var g = r(0, 1), o = r(1, 3); b = g ? o - 1 : o + 1; d = 'Sur l’image, qui est juste à ' + (g ? 'gauche' : 'droite') + ' de ' + PRENOMS[p[o]] + ' ?'; }
      else { var s = un(k === 2 ? [[0, -1, 'juste au-dessus de'], [0, 1, 'juste en dessous de']] : [[1, 0, 'juste à droite de'], [-1, 0, 'juste à gauche de'], [0, -1, 'juste au-dessus de'], [0, 1, 'juste en dessous de']]), q = jusqua(function () { return [r(0, 2), r(0, 2)]; }, function (z) { var X1 = z[0] + s[0], Y1 = z[1] + s[1]; return X1 >= 0 && X1 < 3 && Y1 >= 0 && Y1 < 3; }); b = (q[1] + s[1]) * 3 + q[0] + s[0]; d = 'Sur l’image, qui est ' + s[2] + ' ' + PRENOMS[p[q[1] * 3 + q[0]]] + ' ?'; }
      return { type: 'touche', bon: b, dit: d, vue: v(), aide: 'C’est ' + PRENOMS[p[b]] + '.' };
    },
    plan: function (k) {
      var L = 4, H = k < 2 ? 2 : 3, b = r(0, L * H - 1), mini = '', i, x, y, s, coul = serie(L * H, function () { return un(C); }), tab = 'M', memo = k === 4;
      for (i = 0; i < L * H; i++) { x = i % L; y = Math.floor(i / L); mini += rect(12 + x * 32, 24 + y * 24, 22, 14, '#fff', E, 1.5) + (i === b ? trait(17 + x * 32, 26 + y * 24, 29 + x * 32, 36 + y * 24, C[0], 3.5) + trait(29 + x * 32, 26 + y * 24, 17 + x * 32, 36 + y * 24, C[0], 3.5) : ''); }
      mini = rect(2, 2, 136, 24 + H * 24 + 2, '#f3f7fb', '#7f93a8', 2, 4) + rect(34, 7, 72, 6, '#2f6b4c', E, 1) + mini;
      s = a(172, 0, rect(10, 2, 150, 20, '#2f6b4c', '#8a5a34', 3) + mot(85, 17, 'Bonjour !', 13, '#fff')); for (i = 0; i < L * H; i++) { x = i % L; y = Math.floor(i / L); s += cible(i, 'table', 152 + x * 50, 28 + y * 46, 48, 44, a(156 + x * 50, 32 + y * 46, forme('M6 12h28l6 14H0z', '#d9a566', E, 2) + rect(2, 26, 4, 9, '#8a5a34') + rect(34, 26, 4, 9, '#8a5a34') + rond(13, 18, 3.5, coul[i]) + rect(20, 15, 11, 6, coul[(i + 3) % coul.length]))); }
      return { type: 'touche', bon: b, dit: 'Le trésor est caché sous une table. La croix du plan te montre laquelle. Touche-la dans la classe.', vue: svg(356, 34 + H * 46, a(0, 8, mini) + s), aide: 'Le tableau est en haut, sur le plan comme dans la classe. ' + cap(rang(Math.floor(b / L) + 1, 1)) + ' rangée, ' + rang(b % L + 1, 1) + ' table en partant de la gauche.' };
    },
    cubes: function (k) {      // hauteurs sur 3 cases sur 3 ; rien n'est caché : devant, jamais plus haut que derrière, et le bout droit cache moins que le gauche
      var n = [3, 4, 5, 6, 8][k], m = jusqua(function () { var t = serie(9, function () { return 0; }); for (var i = 0; i < n; i++) t[r(0, 8)]++; return t; }, function (t) { return visible(t) && t.every(function (z) { return z <= 3; }) && (k < 2 || t.some(function (z) { return z > 1; })); });
      return { type: 'cubes', modele: m, dit: 'Fais la même construction. Touche une case pour poser un cube.', aide: 'Regarde case par case, en partant du fond. Il faut ' + n + ' cubes.' };
    },
    chemin: function (k) { var g = trajet(k < 2 ? 2 : 3, k); return { type: 'touche', bon: g.fin[1] * g.l + g.fin[0], dit: 'Le robot regarde vers ' + SENS[g.dep[2]] + '. Il fait : ' + dictee(g.prog) + '. Touche la case où il arrive.', vue: plateau(g.l, g.h, g.dep, null, null, true), aide: 'On suit les ordres un par un. Pour tourner, le robot reste sur sa case.' }; },
    itineraire: function (k) { var g = trajet(k < 2 ? 2 : 3, k), faux = [], o = dictee(g.prog); for (var i = 0; i < 40 && faux.length < 2; i++) { var p = g.prog.slice(), j = r(0, p.length - 1), c = p[j]; p[j] = c === 'g' ? 'd' : c === 'd' ? 'g' : c; if (c === 'a') p.splice(j, 0, 'a'); var t = dictee(p); if (t !== o && faux.indexOf(t) < 0) faux.push(t); } return choix(o, faux, { dit: 'Quelles paroles racontent ce chemin ? Le robot part en regardant vers ' + SENS[g.dep[2]] + '.', vue: plateau(g.l, g.h, g.dep, g.fin, g.cases), aide: 'On suit la ligne : ' + o + '.', etroit: true }); },
    code: function (k) { var g = trajet(k < 1 ? 1 : k < 3 ? 2 : 3, k); return { type: 'robot', l: g.l, h: g.h, depart: g.dep, but: g.fin, sol: g.prog, dit: 'Programme le robot pour qu’il arrive au drapeau, puis appuie sur Partir.', aide: 'Un programme qui marche : ' + dictee(g.prog) + '.' }; },

    /* ===== les enquêtes ===== */
    enquete: function (k) {
      var S = [['fruit préféré', ['orange', 'fraise', 'banane', 'kiwi']], ['animal préféré', ['chat', 'chien', 'poisson', 'lapin']], ['couleur préférée', ['rouge', 'bleu', 'vert', 'jaune']]][k % 3], n = k < 1 ? 3 : 4, t = varies(n, 1, k < 2 ? 5 : 8), l = [];
      if (k === 4) { var i1 = 0; t.forEach(function (x, i) { if (x > t[i1]) i1 = i; }); var j1 = i1 ? 0 : 1; return nombre(t[i1] - t[j1], 'Regarde le diagramme. Combien d’enfants de plus ont choisi « ' + S[1][i1] + ' » que « ' + S[1][j1] + ' » ?', diagramme(S[1].slice(0, n), t), t[i1] + ' − ' + t[j1] + ' = ' + (t[i1] - t[j1]) + '.'); }
      t.forEach(function (x, i) { for (var j = 0; j < x; j++) l.push(i); }); l = mel(l);
      return { type: 'barres', noms: S[1].slice(0, n), bon: t, dit: 'Voici les réponses des enfants : ' + S[0] + '. Compte-les, puis monte chaque barre à la bonne hauteur.', vue: svg(6 * 62, Math.ceil(l.length / 6) * 28 + 2, l.map(function (x, i) { return a((i % 6) * 62 + 1, Math.floor(i / 6) * 28 + 1, rect(0, 0, 58, 24, ['#ffe0c2', '#ffd0d6', '#fff0a8', '#d5efc8'][x], '#8b8f9f', 1.5, 6) + mot(29, 17, S[1][x], 13)); }).join('')), aide: 'Il fallait : ' + t.map(function (x, i) { return S[1][i] + ' ' + x; }).join(', ') + '.' };
    },
    tableau: function (k) {
      var F = mel(['disque', 'carré', 'triangle', 'losange']).slice(0, k < 2 ? 2 : 3), c = varies(k < 1 ? 2 : 3, 0, 5), b = r(0, F.length * c.length - 1), T = 58, s = '', nf = F[Math.floor(b / c.length)], nc = b % c.length, L = 62 + c.length * T, cache = k > 2;
      c.forEach(function (x, i) { s += rond(62 + i * T + T / 2, 20, 13, C[x], E, 2); }); F.forEach(function (f, i) { s += a(10, 42 + i * T + 8, figure(f, 42, '#fff')); });
      serie(F.length * c.length, function (i) { var X1 = 62 + (i % c.length) * T, Y1 = 42 + Math.floor(i / c.length) * T, plein = i !== b && (cache ? i % 2 === b % 2 && i < 3 : true); s += cible(i, 'case ' + (i + 1), X1 + 1, Y1 + 1, T - 2, T - 2, rect(X1 + 1, Y1 + 1, T - 2, T - 2, 'none', '#9aa3bb', 2) + (plein && !cache ? a(X1 + 8, Y1 + 8, figure(F[Math.floor(i / c.length)], 42, C[c[i % c.length]])) : '')); });
      if (!cache) return choix({ v: svg(50, 50, figure(nf, 50, C[c[nc]])), n: nf + ' ' + NC[c[nc]] }, c.filter(function (x, i) { return i !== nc; }).map(function (x) { return { v: svg(50, 50, figure(nf, 50, C[x])), n: nf + ' ' + NC[x] }; }).concat(F.filter(function (f) { return f !== nf; }).map(function (f) { return { v: svg(50, 50, figure(f, 50, C[c[nc]])), n: f + ' ' + NC[c[nc]] }; })).slice(0, 3), { dit: 'Quelle figure va dans la case vide ?', vue: svg(L, 44 + F.length * T, s).replace(/ class="cible"/g, '').replace(/ role="button" tabindex="0"/g, '').replace(/class="fond"/g, 'fill="none"'), aide: 'La ligne donne la forme, la colonne donne la couleur : ' + nf + ' ' + NC[c[nc]] + '.' });
      return { type: 'touche', bon: b, dit: 'Touche la case où l’on range cette figure : ' + nf + ' ' + NC[c[nc]] + '.', vue: svg(L, 44 + F.length * T, s), aide: 'On cherche la ligne de la forme et la colonne de la couleur : la case est là où elles se croisent.' };
    }
  };
  var LE = { cube: 'le cube', boule: 'la boule', 'cône': 'le cône', cylindre: 'le cylindre', 'pavé': 'le pavé', disque: 'le disque', 'carré': 'le carré', rectangle: 'le rectangle', triangle: 'le triangle' };
  function heures(h) { return h === 12 ? 'midi' : h === 1 ? 'une heure' : lettres(h) + ' heures'; }
  function moins(n, P) { var m = [[]], i; for (i = 1; i <= n; i++) { m[i] = null; P.forEach(function (p) { if (i >= p && m[i - p] && (!m[i] || m[i - p].length + 1 < m[i].length)) m[i] = m[i - p].concat([p]); }); } return m[n].sort(function (x, y) { return y - x; }); }
  function segEcart(x, y, v) { var e = Math.abs(x - y), f = [e + 1, e + 2].concat(e > 1 ? [e - 1] : []); return choix(pl(e, 'case'), f.map(function (z) { return pl(z, 'case'); }), { dit: 'De combien de cases le trait le plus long dépasse-t-il l’autre ?', vue: fige(v), aide: 'L’un mesure ' + x + ' cases, l’autre ' + y + ' : ' + Math.max(x, y) + ' − ' + Math.min(x, y) + ' = ' + e + '.' }); }
  function fige(v) { return v.replace(/ class="cible" data-k="[^"]*" role="button" tabindex="0"/g, '').replace(/class="fond"/g, 'fill="none"'); }
  function lexMasse(q, lourd) { return choix(q[0][0], q.slice(1).map(function (x) { return x[0]; }), { dit: 'Qu’est-ce qui est le plus ' + (lourd ? 'lourd' : 'léger') + ' ?', vue: '', aide: 'Imagine que tu les portes : le plus ' + (lourd ? 'lourd' : 'léger') + ', c’est ' + q[0][0] + '.' }); }
  function ouiNon(al, P, ang) { var o = [{ t: 'oui' }, { t: 'non' }]; return { type: 'choix', options: o, bon: al ? 0 : 1, regle: true, dit: 'Ces trois points sont-ils alignés ? Pose la règle pour vérifier.', aide: al ? 'La règle passe par les trois points : ils sont alignés.' : 'La règle passe par deux points, mais pas par celui du milieu : ils ne sont pas alignés.',
    vue: svg(320, 160, '<g class="regle" transform="translate(' + P[0][0] + ' ' + P[0][1].toFixed(1) + ') rotate(' + ang.toFixed(2) + ')">' + rect(-24, 0, 300, 34, 'rgba(255,216,110,.75)', '#b98a1c', 2, 3) + '</g>' + P.map(function (z) { return trait(z[0] - 7, z[1] - 7, z[0] + 7, z[1] + 7, C[0], 3) + trait(z[0] - 7, z[1] + 7, z[0] + 7, z[1] - 7, C[0], 3); }).join('')) }; }
  function diagramme(noms, t) { var m = 8, s = '', i; for (i = 0; i <= m; i++) s += trait(30, 180 - i * 20, 40 + noms.length * 70, 180 - i * 20, '#d5dbe8', 1.5) + mot(18, 185 - i * 20, i, 14); noms.forEach(function (n, j) { s += rect(44 + j * 70, 180 - t[j] * 20, 46, t[j] * 20, C[(j + 1) % 6], E, 2) + mot(67 + j * 70, 200, n, 15); }); return svg(44 + noms.length * 70, 208, s); }
  // vue de trois quarts : chaque hauteur doit se lire sans deviner. Le dernier cube d'une pile (et celui qu'on pourrait croire dessus) ne doit être caché ni par la pile juste devant, ni par les deux piles voisines ensemble.
  function visible(t) {
    var H = function (x, y) { return x < 3 && y < 3 ? t[y * 3 + x] : 0; };
    for (var y = 0; y < 3; y++) for (var x = 0; x < 3; x++) { var m = Math.max(1, H(x, y)); for (var d = 1; d < 3; d++) if (H(x + d, y + d) >= m + d) return false; if (H(x + 1, y) > m && H(x, y + 1) > m) return false; }
    return true;
  }
  function cubesIso(t, T) {
    T = T || 26; var X0 = T * 3 + 4, Y0 = T * 3 + 12, s = '', w = T * 0.95, h = T * 0.5, H = T * 1.02, P = function (x, y, z) { return [X0 + (x - y) * w, Y0 + (x + y) * h - z * H]; }, pt = function (p) { return p[0].toFixed(1) + ' ' + p[1].toFixed(1); };
    var face = function (p, f) { return '<path d="M' + p.map(pt).join('L') + 'z" fill="' + f + '" stroke="' + E + '" stroke-width="1.6"/>'; }, x, y, z;
    for (y = 0; y < 3; y++) for (x = 0; x < 3; x++) s += face([P(x, y, 0), P(x + 1, y, 0), P(x + 1, y + 1, 0), P(x, y + 1, 0)], '#eef2f7');
    for (y = 0; y < 3; y++) for (x = 0; x < 3; x++) for (z = 0; z < t[y * 3 + x]; z++) { var c = [['#ffd97a', '#e0a530', '#c48a1f'], ['#8fd0f0', '#4d9fcb', '#2f7fab'], ['#a9dfb0', '#62b271', '#46945a']][z]; s += face([P(x, y, z + 1), P(x + 1, y, z + 1), P(x + 1, y + 1, z + 1), P(x, y + 1, z + 1)], c[0]) + face([P(x, y + 1, z + 1), P(x + 1, y + 1, z + 1), P(x + 1, y + 1, z), P(x, y + 1, z)], c[1]) + face([P(x + 1, y, z + 1), P(x + 1, y + 1, z + 1), P(x + 1, y + 1, z), P(x + 1, y, z)], c[2]); }
    return svg(X0 * 2, Y0 + T * 3 + 8, s);
  }
  // le robot : sens 0 haut, 1 droite, 2 bas, 3 gauche
  var DX = [0, 1, 0, -1], DY = [-1, 0, 1, 0], SENS = ['le haut', 'la droite', 'le bas', 'la gauche'];
  function pas(p, c) { return c === 'a' ? [p[0] + DX[p[2]], p[1] + DY[p[2]], p[2]] : [p[0], p[1], (p[2] + (c === 'd' ? 1 : 3)) % 4]; }
  function trajet(bouts, k) {      // au plus deux virages et dix ordres, comme dans le programme
    var l = 5, h = 4; return jusqua(function () {
      var p = [r(0, l - 1), r(0, h - 1), k < 1 ? 1 : r(0, 3)], g = { l: l, h: h, dep: p, prog: [], cases: [[p[0], p[1]]] }, ok = true;
      for (var i = 0; i < bouts; i++) { if (i) { var v = un(['g', 'd']); g.prog.push(v); p = pas(p, v); } for (var n = r(bouts < 2 ? 2 : 1, 3); n > 0; n--) { p = pas(p, 'a'); g.prog.push('a'); if (p[0] < 0 || p[1] < 0 || p[0] >= l || p[1] >= h || g.cases.some(function (c) { return c[0] === p[0] && c[1] === p[1]; })) ok = false; g.cases.push([p[0], p[1]]); } }
      g.fin = p; g.ok = ok; return g; }, function (g) { return g.ok && g.prog.length <= 10; });
  }
  function dictee(p) { var t = [], i = 0; while (i < p.length) { if (p[i] === 'a') { var n = 0; while (p[i] === 'a') { n++; i++; } t.push('avance de ' + n + ' case' + (n > 1 ? 's' : '')); } else { t.push('tourne à ' + (p[i] === 'd' ? 'droite' : 'gauche')); i++; } } return t.join(', '); }
  function robotDessin(x, y, s, T) { return '<g class="robot" transform="translate(' + (x * T + T / 2) + ' ' + (y * T + T / 2) + ') rotate(' + s * 90 + ')">' + rect(-14, -11, 28, 26, '#7fc4e8', E, 2.5, 6) + forme('M-8-12L0-22 8-12z', C[0], E, 2) + rond(-6, 0, 3, E) + rond(6, 0, 3, E) + '</g>'; }
  function plateau(l, h, dep, but, cases, cib) { var T = 60, s = ''; serie(l * h, function (i) { var x = i % l, y = Math.floor(i / l), d = rect(x * T + 2, y * T + 2, T - 4, T - 4, (x + y) % 2 ? '#eef5e6' : '#e2efd8', '#b9cfa6', 1.5, 6); s += cib ? cible(i, 'case', x * T + 1, y * T + 1, T - 2, T - 2, d) : d; }); if (cases) s += '<path d="M' + cases.map(function (c) { return (c[0] * T + T / 2) + ' ' + (c[1] * T + T / 2); }).join('L') + '" fill="none" stroke="' + C[3] + '" stroke-width="7" stroke-dasharray="2 13"/>'; if (but) s += a(but[0] * T, but[1] * T, trait(22, 12, 22, 50, E, 4) + forme('M22 12l22 9-22 9z', C[0])); return svg(l * T, h * T, s + robotDessin(dep[0], dep[1], dep[2], T)); }

  // « de Inès », « que il », « la horloge » : les phrases faites de morceaux perdent leur voyelle ici, une fois la question tirée. Seulement les exercices nommés : on ne touche pas à ce qui est faux exprès.
  function elider(noms) {
    function net(o) {
      if (typeof o === 'string') return o.replace(/(^|[\s\u00a0«(>])(parce que|que|de|le|la)[ \u00a0](?=[aeiouàâéèêëîïôûœ]|horloge)/gi, function (t, avant, mot) { return avant + mot.slice(0, -1) + '’'; });
      if (Array.isArray(o)) return o.map(net); if (!o || Object.getPrototypeOf(o) !== Object.prototype) return o;
      Object.keys(o).forEach(function (c) { o[c] = net(o[c]); }); return o;
    }
    noms.split(' ').forEach(function (n) { var f = X[n]; X[n] = function (k) { return net(f(k)); }; });
  }

  monde.Exos = { X: X, lettres: lettres, rang: rang, svg: svg, piece: piece, vueBourse: vueBourse, cubes10: cubes10, cubesIso: cubesIso, horloge: horloge, plateau: plateau, pas: pas, moins: moins, visible: visible, heures: heures, COULEURS: C,
    outils: { r: r, un: un, mel: mel, serie: serie, jusqua: jusqua, varies: varies, choix: choix, nombre: nombre, rect: rect, trait: trait, mot: mot, a: a, cible: cible, pl: pl, cap: cap, E: E, elider: elider },
    dessins: { rond: rond, forme: forme, crayon: crayon, figure: figure, solide: solide, OBJETS: OBJETS, tete: tete, PRENOMS: PRENOMS, diagramme: diagramme, trajet: trajet, dictee: dictee, SENS: SENS, fige: fige } };
  elider('situer');
})(typeof window === 'undefined' ? global : window);
