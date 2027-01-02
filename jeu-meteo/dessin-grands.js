// La station météo : les schémas de la troisième série (baromètre, carte de pression, montagne, vapeur dans l'air, fronts, climats…).
// Même principe que dessin.js : du SVG écrit à la main. Chaque schéma s'ajoute à Dessin.tab, chaque pictogramme à Dessin.ic.
(function () {
  'use strict';
  var D = window.Dessin, E = '#26304f', TR = 'stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', BLEU = '#3aa7e8', ROUGE = '#e8443a';
  function f(n) { return Math.round(n * 10) / 10; }
  function moins(v) { return (v < 0 ? '−' + (-v) : String(v)).replace('.', ','); }
  function mot(x, y, s, t, c, a) { return '<text x="' + f(x) + '" y="' + f(y) + '" text-anchor="' + (a || 'middle') + '" style="font-weight:800;font-size:' + (t || 22) + 'px' + (c ? ';fill:' + c : '') + '">' + s + '</text>'; }
  function carte(W, H, s, fond) { return '<svg viewBox="0 0 ' + W + ' ' + H + '" class="t-graphe" aria-hidden="true" focusable="false"><rect class="ombre" x="8" y="16" width="' + (W - 16) + '" height="' + (H - 18) + '" rx="26"/><rect x="8" y="8" width="' + (W - 16) + '" height="' + (H - 18) + '" rx="26" fill="' + (fond || '#fff8ea') + '" ' + TR + '/>' + s + '</svg>'; }
  function fleche(x1, y1, x2, y2, c, l) { var a = Math.atan2(y2 - y1, x2 - x1), p = 7 + (l || 5) * 1.6, X = x2 - Math.cos(a) * p, Y = y2 - Math.sin(a) * p; return '<path d="M' + f(x1) + ' ' + f(y1) + ' L' + f(X) + ' ' + f(Y) + '" stroke="' + c + '" stroke-width="' + (l || 5) + '" stroke-linecap="round" fill="none"/><path d="M' + f(x2) + ' ' + f(y2) + ' L' + f(X - Math.sin(a) * p * 0.75) + ' ' + f(Y + Math.cos(a) * p * 0.75) + ' L' + f(X + Math.sin(a) * p * 0.75) + ' ' + f(Y - Math.cos(a) * p * 0.75) + 'Z" fill="' + c + '"/>'; }
  function nuage(x, y, s, c) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><path d="M-46 22 Q-62 20 -58 2 Q-54 -12 -36 -10 Q-32 -34 -8 -32 Q14 -40 24 -18 Q46 -24 52 -4 Q62 18 42 22Z" fill="' + (c || '#fff') + '" ' + TR + '/></g>'; }
  function soleil(x, y, r) { var s = '', i, a; for (i = 0; i < 8; i++) { a = i * Math.PI / 4; s += '<path d="M' + f(x + Math.cos(a) * r * 1.3) + ' ' + f(y + Math.sin(a) * r * 1.3) + ' L' + f(x + Math.cos(a) * r * 1.65) + ' ' + f(y + Math.sin(a) * r * 1.65) + '" ' + TR + '/>'; } return s + '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="#ffd23c" ' + TR + '/>'; }
  function gouttes(x, y, n, w, h) { var s = '', i; for (i = 0; i < n; i++) s += '<path d="M' + f(x + (i + 0.5) * w / n) + ' ' + f(y + (i % 2) * 14) + ' l-6 ' + (h || 22) + '" stroke="' + BLEU + '" stroke-width="4" stroke-linecap="round"/>'; return s; }
  var T = D.tab;

  /* ───────── le baromètre : 960 à 1050 hPa ───────── */
  T.baro = function (o) {
    var s = '', p, a, L, pt = function (v, r) { var g = (-135 + (v - 960) * 3) * Math.PI / 180; return [220 + Math.sin(g) * r, 205 - Math.cos(g) * r]; };
    s += '<circle cx="220" cy="205" r="172" fill="#b9783f" ' + TR + '/><circle cx="220" cy="205" r="154" fill="#fffdf6" ' + TR + '/>';
    for (p = 960; p <= 1050; p += 5) { a = pt(p, 146); L = pt(p, p % 10 ? 134 : 126); s += '<path d="M' + f(a[0]) + ' ' + f(a[1]) + ' L' + f(L[0]) + ' ' + f(L[1]) + '" stroke="' + E + '" stroke-width="' + (p % 10 ? 2.4 : 4) + '"/>'; if (p % 10 === 0 && (p % 20 === 0 || p === 1010)) { L = pt(p, 102); if (p !== 1010) s += mot(L[0], L[1] + 7, p, 21); } }
    [[o.avant, '#9aa3b8', 5], [o.v, ROUGE, 8]].forEach(function (x) { if (x[0] == null) return; a = pt(x[0], 122); s += '<path d="M220 205 L' + f(a[0]) + ' ' + f(a[1]) + '" stroke="' + x[1] + '" stroke-width="' + x[2] + '" stroke-linecap="round"/>'; });
    s += '<circle cx="220" cy="205" r="13" fill="' + E + '"/>' + mot(220, 298, 'hPa', 24) + (o.avant != null ? mot(220, 330, 'gris : hier', 19, '#6c7590') : '');
    return carte(440, 420, s);
  };

  /* ───────── la carte de pression : un anticyclone (A), une dépression (D), des villes ───────── */
  var ISO_A = [[1030, 34], [1025, 64], [1020, 94], [1015, 124]], ISO_D = [[990, 24], [995, 44], [1000, 64], [1005, 84], [1010, 104]];
  T.isobares = function (o) {
    var k = o.miroir ? 1 : 0, xa = k ? 392 : 150, xd = k ? 132 : 412, s = '<rect x="8" y="8" width="544" height="394" rx="26" fill="#bfe3f5" ' + TR + '/><path d="M60 330 Q110 250 220 270 T400 240 Q500 250 552 300 V376 Q552 402 526 402 H34 Q8 402 8 376 Q30 350 60 330Z" fill="#cfe3a8" ' + TR + ' stroke-width="2"/>';
    ISO_A.forEach(function (i) { s += '<circle cx="' + xa + '" cy="190" r="' + i[1] + '" fill="none" stroke="#c2452f" stroke-width="3"/>'; }); ISO_D.forEach(function (i) { s += '<circle cx="' + xd + '" cy="190" r="' + i[1] + '" fill="none" stroke="#2f62b8" stroke-width="3"/>'; });
    ISO_A.forEach(function (i) { s += '<rect x="' + (xa - 25) + '" y="' + (190 - i[1] - 11) + '" width="50" height="21" rx="6" fill="#fff"/>' + mot(xa, 190 - i[1] + 6, i[0], 18, '#a3331f'); }); ISO_D.forEach(function (i, n) { if (n % 2) return; s += '<rect x="' + (xd - 25) + '" y="' + (190 - i[1] - 11) + '" width="50" height="21" rx="6" fill="#fff"/>' + mot(xd, 190 - i[1] + 6, i[0], 18, '#234f9a'); });
    s += mot(xa, 201, 'A', 34, '#c2452f') + mot(xd, 200, 'D', 28, '#2f62b8');
    (o.villes || []).forEach(function (v) { var c = v[1] === 'A' ? xa : xd, a = v[3] * Math.PI / 180 * (k ? 1 : 1), x = c + Math.sin(a) * v[2] * (k ? -1 : 1), y = 190 + Math.cos(a) * v[2]; s += '<circle cx="' + f(x) + '" cy="' + f(y) + '" r="9" fill="#ffd23c" ' + TR + '/><rect x="' + f(x - 34) + '" y="' + f(y + 13) + '" width="68" height="26" rx="8" fill="#fff" ' + TR + ' stroke-width="2"/>' + mot(x, y + 33, v[0], 19); });
    return '<svg viewBox="0 0 560 412" class="t-graphe" aria-hidden="true" focusable="false">' + s + '</svg>';
  };
  T.pressionVille = function (v) { var l = v[1] === 'A' ? ISO_A : ISO_D, i; for (i = 0; i < l.length; i++) if (l[i][1] === v[2]) return l[i][0]; return null; };

  /* ───────── un petit tableau de nombres ───────── */
  T.table = function (o) {
    var n = o.cols.length, W = 560, L = 150, w = (W - 40 - L) / (n - 1), h = 58, s = mot(W / 2, 46, o.titre, 23), y0 = 66, H = y0 + (o.lignes.length + 1) * h + 26;
    [o.cols].concat(o.lignes).forEach(function (l, i) { l.forEach(function (c, j) { var x = j ? 20 + L + (j - 1) * w : 20, ww = j ? w : L; s += '<rect x="' + f(x) + '" y="' + (y0 + i * h) + '" width="' + f(ww) + '" height="' + h + '" fill="' + (!i || !j ? '#d6ecff' : '#fff') + '" ' + TR + ' stroke-width="2.4"/>' + mot(x + ww / 2, y0 + i * h + h / 2 + 8, typeof c === 'number' ? moins(c) + (o.unite || '') : c, 22); }); });
    return carte(W, H, s);
  };

  /* ───────── la brise, au bord de la mer ───────── */
  T.brise = function (o) {
    var j = !o.nuit, s = '<g><path d="M10 300 V34 Q10 10 34 10 H526 Q550 10 550 34 V300Z" fill="' + (j ? '#cdeeff' : '#41508a') + '"/><path d="M10 300 H290 V400 H34 Q10 400 10 376Z" fill="#4db2e6"/><path d="M290 300 Q330 276 550 270 V376 Q550 400 526 400 H290Z" fill="#e6c98a" ' + TR + '/></g>', c = '#fff';
    s += j ? soleil(470, 66, 26) : '<path d="M478 40 a30 30 0 1 0 22 46 a24 24 0 0 1 -22 -46Z" fill="#fff3c4" ' + TR + '/>';
    s += mot(140, 352, 'la mer', 26, '#fff') + mot(140, 384, o.mer + ' °C', 24, '#fff') + mot(424, 340, 'la terre', 26) + mot(424, 374, o.terre + ' °C', 24);
    if (o.montre !== 0) s += fleche(j ? 420 : 140, 250, j ? 420 : 140, 140, '#ff8a2a', 11) + mot(j ? 420 : 140, 120, 'l’air chaud monte', 20, j ? E : '#fff'); void c;
    s += mot(280, 246, '?', 50, j ? E : '#fff'); return '<svg viewBox="0 0 560 412" class="t-graphe" aria-hidden="true" focusable="false">' + s + '<rect x="10" y="10" width="540" height="390" rx="24" fill="none" ' + TR + '/></svg>';
  };

  /* ───────── ce que l'air peut contenir de vapeur d'eau (grammes par mètre cube) ───────── */
  var MAX = { 0: 5, 10: 9, 20: 17, 30: 30 }; T.MAX = MAX;
  T.air = function (o) {
    var s = mot(280, 44, 'Vapeur d’eau dans 1 mètre cube d’air', 23), y = function (g) { return 350 - g * 8.6; };
    [0, 10, 20, 30].forEach(function (t, i) {
      var x = 44 + i * 124, m = MAX[t], on = o.t === t; s += '<rect x="' + x + '" y="' + f(y(m)) + '" width="96" height="' + f(350 - y(m)) + '" rx="6" fill="' + (on ? '#d6ecff' : '#f1ead8') + '" ' + TR + (on ? '' : ' stroke-dasharray="7 7"') + '/>';
      if (on && o.g != null) s += '<rect x="' + (x + 5) + '" y="' + f(y(o.g)) + '" width="86" height="' + f(347 - y(o.g)) + '" rx="4" fill="#5bb8e8"/>' + mot(x + 48, y(o.g) + 26, o.g + ' g', 22, '#fff');
      s += mot(x + 48, y(m) - 10, 'max ' + m + ' g', 20) + mot(x + 48, 380, t + ' °C', 23);
    });
    return carte(560, 412, s);
  };

  /* ───────── la montagne et sa température ───────── */
  T.montagne = function (o) {
    var y = function (h) { return 352 - h * 0.078; }, s = '<path d="M10 370 V34 Q10 8 34 8 H526 Q552 8 552 34 V376 Q552 402 526 402 H34 Q8 402 10 370Z" fill="#cdeeff" ' + TR + '/>', h;
    s += '<path d="M120 352 L270 190 L322 118 L372 196 L520 352Z" fill="#a9a3b8" ' + TR + '/>'; if (o.neige != null) s += '<clipPath id="cimeN"><rect x="0" y="0" width="560" height="' + f(y(o.neige)) + '"/></clipPath><path d="M120 352 L270 190 L322 118 L372 196 L520 352Z" fill="#fff" clip-path="url(#cimeN)" ' + TR + '/>';
    s += '<path d="M10 352 H552 V376 Q552 402 526 402 H34 Q8 402 10 376Z" fill="#8fd06a" ' + TR + '/>';
    for (h = 0; h <= 3000; h += 1000) s += '<path d="M96 ' + f(y(h)) + ' H540" stroke="' + E + '" stroke-width="2" stroke-dasharray="6 7" opacity=".45"/>' + mot(88, y(h) + (h ? 7 : -5), h ? h / 1000 + ' 000 m' : '0 m', 20, null, 'end');
    [[0, o.v, 175]].concat(o.vers ? [[o.vers, '?', 440]] : []).forEach(function (q) { s += '<rect x="' + (q[2] - 44) + '" y="' + f(y(q[0]) - 40) + '" width="88" height="36" rx="10" fill="' + (q[1] === '?' ? '#ffd23c' : '#fff') + '" ' + TR + '/>' + mot(q[2], y(q[0]) - 14, q[1] === '?' ? '?' : moins(q[1]) + ' °C', 23); });
    if (o.limite) s += nuage(430, 66, 0.9, '#c3c9d3');
    return '<svg viewBox="0 0 560 412" class="t-graphe" aria-hidden="true" focusable="false">' + s + '</svg>';
  };

  /* ───────── les étages de l'atmosphère ───────── */
  T.etages = function () {
    var L = [['espace', 'plus de 600 km', '#26304f', 1], ['thermosphère', 'aurores polaires', '#3b4a86', 1], ['mésosphère', 'étoiles filantes', '#5a77bd', 1], ['stratosphère', 'couche d’ozone', '#86b4e6', 0], ['troposphère', '0 à 12 km', '#c5e9ff', 0]], s = '';
    L.forEach(function (l, i) { var y = 16 + i * 66; s += '<rect x="18" y="' + y + '" width="404" height="66" fill="' + l[2] + '"/>' + mot(38, y + 30, l[0], 23, l[3] ? '#fff' : E, 'start') + mot(38, y + 54, l[1], 18, l[3] ? '#dbe4ff' : '#3f4c70', 'start'); });
    s += '<path d="M18 346 H422 V384 Q422 402 402 402 H38 Q18 402 18 384Z" fill="#8fd06a"/>' + mot(220, 382, 'le sol', 22) + '<path d="M330 330 l26 -34 14 18 10 -12 24 28Z" fill="#a9a3b8" ' + TR + ' stroke-width="2"/><path d="M322 258 q30 -18 60 0" stroke="#5a2a8a" stroke-width="4" fill="none" stroke-dasharray="4 5"/><path d="M360 176 l34 -18" stroke="#fff3c4" stroke-width="5" stroke-linecap="round"/><path d="M310 104 q14 -16 28 0 t28 0 t28 0" stroke="#7dffb0" stroke-width="5" fill="none"/><circle cx="380" cy="44" r="3" fill="#fff"/><circle cx="350" cy="30" r="2" fill="#fff"/><circle cx="400" cy="60" r="2" fill="#fff"/>';
    return '<svg viewBox="0 0 440 418" class="t-graphe" aria-hidden="true" focusable="false">' + s + '<rect x="18" y="16" width="404" height="386" rx="18" fill="none" ' + TR + ' stroke-width="5"/></svg>';
  };

  /* ───────── les fronts, vus en coupe ───────── */
  T.front = function (o) {
    var froid = o.f === 'froid', s = '<rect x="8" y="8" width="544" height="394" rx="26" fill="#ffe3cf" ' + TR + '/>';
    if (froid) s += '<path d="M10 340 V170 Q180 180 262 250 Q290 284 294 340Z" fill="#a9d2f7" ' + TR + '/>' + nuage(318, 118, 1.55, '#7a839c') + gouttes(262, 166, 7, 116, 40) + fleche(326, 316, 360, 196, '#ff8a2a', 8) + mot(118, 258, 'air froid', 26, '#1f5fa8') + mot(456, 280, 'air chaud', 26, '#b4491c') + fleche(70, 296, 200, 296, '#1f5fa8', 9);
    else s += '<path d="M250 340 Q380 300 552 150 V340Z" fill="#a9d2f7" ' + TR + '/>' + nuage(220, 176, 1.1, '#9ea7b6') + nuage(330, 128, 1, '#c3c9d3') + '<path d="M420 86 q40 -20 80 0 M430 104 q40 -18 76 0" stroke="#fff" stroke-width="6" fill="none" stroke-linecap="round"/>' + gouttes(170, 210, 7, 120, 30) + fleche(262, 300, 420, 196, '#ff8a2a', 8) + mot(118, 282, 'air chaud', 26, '#b4491c') + mot(466, 312, 'air froid', 26, '#1f5fa8') + fleche(60, 316, 190, 316, '#b4491c', 9);
    return '<svg viewBox="0 0 560 412" class="t-graphe" aria-hidden="true" focusable="false">' + s + '<path d="M10 340 H550 V376 Q550 400 526 400 H34 Q10 400 10 376Z" fill="#8fd06a" ' + TR + '/></svg>';
  };

  /* ───────── le front avance vers la ville ───────── */
  T.trajet = function (o) {
    var s = mot(280, 48, 'La pluie avance à ' + o.vit + ' km/h', 25), i, n = o.km / 50;
    s += '<path d="M90 250 H480" stroke="' + E + '" stroke-width="4"/>'; for (i = 0; i <= n; i++) s += '<path d="M' + f(90 + i * 390 / n) + ' ' + (i % 2 ? 242 : 236) + ' V264" stroke="' + E + '" stroke-width="3"/>' + (i % 2 && n > 4 ? '' : mot(90 + i * 390 / n, 290, i * 50, 20)); s += mot(285, 322, 'kilomètres', 20);
    s += nuage(92, 130, 1.05, '#9ea7b6') + gouttes(50, 160, 6, 90, 34) + fleche(170, 140, 300, 140, BLEU, 9) + '<g ' + TR + '><path d="M452 228 V176 L480 150 L508 176 V228Z" fill="#fff"/><path d="M444 180 L480 146 L516 180" fill="none" stroke="#e8574a" stroke-width="9"/></g>' + mot(480, 130, 'la ville', 21);
    return carte(560, 352, s);
  };

  /* ───────── le diagramme d'un climat : 12 mois de pluie et de température ───────── */
  var MOIS = ['J', 'F', 'M', 'A', 'M', 'J', 'J', 'A', 'S', 'O', 'N', 'D'];
  // Sur un téléphone, dans les deux sens, le dessin est plus large et ses écritures plus grosses : tenu couché, la hauteur manque et la place est à côté.
  T.climat = function (o) {
    var tel = Math.min(window.innerWidth, window.innerHeight) <= 520, W = tel ? 700 : 560, B = tel ? 338 : 344, G = tel ? 78 : 70, R = tel ? 606 : 490, t = tel ? 30 : 18, d = tel ? 10 : 7;
    var y = function (p) { return B - p * (tel ? 0.8 : 0.85); }, yt = function (v) { return B - (v + 10) * (tel ? 5.1 : 5.4); }, X = function (k) { return tel ? 100 + k * 44 : 88 + k * 35; }, pts = '', i;
    var s = mot(W / 2, 42, o.nom || 'Ville mystère', tel ? 31 : 24);
    for (i = 0; i <= 300; i += 100) s += '<path d="M' + G + ' ' + f(y(i)) + ' H' + R + '" stroke="#dccfae" stroke-width="2"/>' + mot(G - 8, y(i) + d, i, t, '#1f6fae', 'end'); for (i = -10; i <= 30; i += 10) s += mot(R + (tel ? 7 : 10), yt(i) + d, moins(i) + '°', t, '#b8322a', 'start');
    o.p.forEach(function (p, k) { if (p) s += '<rect x="' + (X(k) - 12) + '" y="' + f(y(p)) + '" width="24" height="' + f(B - y(p)) + '" rx="3" fill="#5bb8e8" stroke="' + E + '" stroke-width="2"/>'; s += mot(X(k), 368, MOIS[k], tel ? 30 : 19); pts += (k ? ' L' : 'M') + X(k) + ' ' + f(yt(o.t[k])); });
    s += '<path d="M' + G + ' ' + B + ' H' + R + '" stroke="' + E + '" stroke-width="3"/><path d="' + pts + '" fill="none" stroke="#fff" stroke-width="9" stroke-linejoin="round"/><path d="' + pts + '" fill="none" stroke="' + ROUGE + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>' + mot(tel ? 46 : 40, tel ? 66 : 72, 'mm', t, '#1f6fae') + mot(tel ? 640 : 516, tel ? 66 : 72, '°C', t, '#b8322a') + mot(W / 2, tel ? 399 : 392, 'bleu : la pluie · rouge : la température', tel ? 28 : 17, '#5a6480');
    return carte(W, 420, s).replace('class="t-graphe"', 'class="t-graphe' + (tel ? ' t-large' : '') + '"');
  };

  /* ───────── l'effet de serre ───────── */
  T.serre = function (o) {
    var s = '<rect x="8" y="8" width="544" height="394" rx="26" fill="#d9f0ff" ' + TR + '/>' + soleil(80, 78, 30);
    s += '<path d="M10 176 Q280 118 550 176" fill="none" stroke="#b48ad6" stroke-width="' + (o.plus ? 38 : 20) + '" opacity=".55"/>' + mot(300, 122, 'gaz à effet de serre', 21, '#6b3f94');
    s += '<path d="M10 330 Q280 280 550 330 V376 Q550 400 526 400 H34 Q10 400 10 376Z" fill="#8fd06a" ' + TR + '/>' + mot(280, 372, 'la Terre', 25);
    s += fleche(112, 112, 230, 288, '#ffb000', 9) + mot(118, 226, 'lumière', 20) + fleche(320, 286, 350, 176, ROUGE, 8) + fleche(350, 170, 420, 288, ROUGE, 8) + (o.plus ? fleche(370, 160, 480, 290, ROUGE, 8) : fleche(330, 286, 480, 62, ROUGE, 5)) + mot(488, 232, 'chaleur', 20);
    return '<svg viewBox="0 0 560 412" class="t-graphe" aria-hidden="true" focusable="false">' + s + '</svg>';
  };

  /* ───────── une probabilité : dix jours qui se ressemblent ───────── */
  T.proba = function (o) {
    var s = mot(280, 46, 'Dix jours comme celui de demain', 24), i, x, y;
    for (i = 0; i < 10; i++) { x = 70 + (i % 5) * 105; y = 112 + Math.floor(i / 5) * 124; s += '<rect x="' + (x - 46) + '" y="' + (y - 48) + '" width="92" height="110" rx="16" fill="' + (i < o.n ? '#d6ecff' : '#fff3c4') + '" ' + TR + ' stroke-width="2.4"/>' + (i < o.n ? nuage(x, y - 6, 0.62, '#9ea7b6') + gouttes(x - 28, y + 16, 5, 56, 18) : soleil(x, y + 6, 18)); }
    return carte(560, 330, s);
  };

  /* ───────── les pictogrammes des missions ───────── */
  function P(s) { return '<svg viewBox="0 0 100 100" class="ic" aria-hidden="true" focusable="false">' + s + '</svg>'; }
  var PLUS = {
    baro: P('<circle cx="50" cy="50" r="40" fill="#fffdf6" ' + TR + ' stroke-width="7"/><path d="M50 50 L70 26" stroke="' + ROUGE + '" stroke-width="7" stroke-linecap="round"/><circle cx="50" cy="50" r="6" fill="' + E + '"/><path d="M18 60 l7 -2 M22 34 l6 4 M50 16 v8 M82 60 l-7 -2" ' + TR + '/>'),
    manche: P('<path d="M20 92 V14" ' + TR + ' stroke-width="6"/><path d="M22 18 L84 30 Q92 40 82 50 L22 52Z" fill="#fff" ' + TR + '/><path d="M38 21 L38 51.500 L54 51 L54 24Z M70 27 L70 50 L82 50 Q92 40 84 30Z" fill="#ff6b5a"/>'),
    vapeurs: P('<path d="M50 10 Q80 50 80 66 A30 28 0 0 1 20 66 Q20 50 50 10Z" fill="#5bb8e8" ' + TR + '/>' + mot(50, 76, '%', 34, '#fff')),
    sommet: P('<path d="M6 86 L42 26 L58 50 L68 38 L94 86Z" fill="#a9a3b8" ' + TR + '/><path d="M42 26 L55 46 L46 44 L40 50 L30 46Z" fill="#fff" ' + TR + ' stroke-width="2"/>'),
    releves: P('<path d="M14 12 V86 H90" ' + TR + ' stroke-width="5" fill="none"/><path d="M22 66 L38 44 L54 56 L70 28 L86 36" fill="none" stroke="' + ROUGE + '" stroke-width="6" stroke-linejoin="round" stroke-linecap="round"/>'),
    front: P('<path d="M6 82 V40 Q44 44 56 82Z" fill="#8ec5f5" ' + TR + '/>' + '<g transform="translate(60 34) scale(.6)"><path d="M-46 22 Q-62 20 -58 2 Q-54 -12 -36 -10 Q-32 -34 -8 -32 Q14 -40 24 -18 Q46 -24 52 -4 Q62 18 42 22Z" fill="#9ea7b6" ' + TR + ' stroke-width="5"/></g><path d="M68 56 l-5 16 M82 56 l-5 16" stroke="' + BLEU + '" stroke-width="5" stroke-linecap="round"/>'),
    climat: P('<circle cx="50" cy="50" r="38" fill="#5bb8e8" ' + TR + '/><path d="M28 30 Q44 18 54 30 Q50 44 36 46 Q24 42 28 30Z M58 52 Q76 44 82 58 Q74 78 60 78 Q52 64 58 52Z M26 62 Q38 58 42 70 Q38 80 34 78Z" fill="#9bd66f" ' + TR + ' stroke-width="2"/>'),
    ballon: P('<path d="M38 62 L42 78 M62 62 L58 78" ' + TR + '/><path d="M50 6 C86 6 86 42 62 62 H38 C14 42 14 6 50 6Z" fill="#ff6b5a" ' + TR + '/><path d="M50 6 C66 14 66 46 56 62 H44 C34 46 34 14 50 6Z" fill="#ffd23c" ' + TR + '/><rect x="39" y="77" width="22" height="17" rx="4" fill="#b07a3c" ' + TR + '/>'),
    radar: P('<circle cx="50" cy="50" r="40" fill="#dff1fb" ' + TR + '/><circle cx="50" cy="50" r="22" fill="none" stroke="#7fa7bd" stroke-width="3"/><path d="M50 50 L78 22 A40 40 0 0 0 50 10Z" fill="#3fbf9f" opacity=".6"/><path d="M50 50 L78 22" ' + TR + '/><path d="M26 66 q-4 -12 8 -12 q8 -8 14 2 q10 2 4 12 q-14 8 -26 -2Z" fill="#3a8fe0" ' + TR + '/>'),
    prevoir: P('<rect x="12" y="18" width="76" height="70" rx="10" fill="#fff" ' + TR + '/><path d="M12 38 H88" ' + TR + '/><path d="M30 10 V26 M70 10 V26" ' + TR + ' stroke-width="6"/>' + mot(50, 76, '?', 40, ROUGE))
  }, vieux = D.ic;
  D.ic = function (nom) { return PLUS[nom] || vieux(nom); };
})();
