/* La station météo : tous les dessins (SVG), tracés à la main. Aucune image extérieure.
 * Les scènes font 800 × 500 ; les pictogrammes 100 × 100. Les animations sont dans style.css. */
(function () {
  'use strict';
  var ENCRE = '#1f3558', PEAU = '#f8cfa6', n = 0;
  function uid(p) { return p + (++n); }
  // un petit hasard toujours pareil, pour que les dessins ne changent pas d'une fois sur l'autre
  function hasard(g) { return function () { g = (g * 16807) % 2147483647; return g / 2147483647; }; }
  function r1(v) { return Math.round(v * 10) / 10; }

  /* ───────── briques ───────── */
  function soleil(cx, cy, r, tourne) {
    var s = '<g class="' + (tourne ? 'tourne' : '') + '" style="transform-origin:' + cx + 'px ' + cy + 'px"><g stroke="#ffb52e" stroke-width="' + r1(r * .24) + '" stroke-linecap="round">';
    for (var i = 0; i < 8; i++) { var a = i * Math.PI / 4, c = Math.cos(a), d = Math.sin(a); s += '<path d="M' + r1(cx + c * r * 1.32) + ' ' + r1(cy + d * r * 1.32) + 'L' + r1(cx + c * r * 1.72) + ' ' + r1(cy + d * r * 1.72) + '"/>'; }
    return s + '</g></g><circle cx="' + cx + '" cy="' + cy + '" r="' + r + '" fill="#ffd447"/><circle cx="' + r1(cx - r * .3) + '" cy="' + r1(cy - r * .3) + '" r="' + r1(r * .22) + '" fill="#fff" opacity=".5"/>';
  }
  function nuage(x, y, k, c, extra) {
    return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')" fill="' + c + '"' + (extra || '') + '><circle cx="-24" cy="2" r="17"/><circle cx="-2" cy="-10" r="23"/><circle cx="24" cy="0" r="19"/><rect x="-42" y="0" width="86" height="20" rx="10"/></g>';
  }
  function flocon(x, y, r, c) {
    var s = '<g stroke="' + (c || '#fff') + '" stroke-width="' + r1(r * .28) + '" stroke-linecap="round">';
    for (var i = 0; i < 3; i++) { var a = i * Math.PI / 3, co = Math.cos(a) * r, si = Math.sin(a) * r; s += '<path d="M' + r1(x - co) + ' ' + r1(y - si) + 'L' + r1(x + co) + ' ' + r1(y + si) + '"/>'; }
    return s + '</g>';
  }
  function eclair(x, y, k) { return '<path transform="translate(' + x + ' ' + y + ') scale(' + k + ')" d="M8-30-14 4h12l-8 28 26-38H10l8-24Z" fill="#ffd447" stroke="#f29a1f" stroke-width="2.5" stroke-linejoin="round"/>'; }
  function goutte(x, y, k, c) { return '<path transform="translate(' + x + ' ' + y + ') scale(' + k + ')" d="M0-16C8-4 12 2 12 8A12 12 0 0 1-12 8C-12 2-8-4 0-16Z" fill="' + (c || '#3f8fe0') + '"/>'; }
  function thermoIcone(x, niveau, couleur) { // un petit thermomètre, pour les pictogrammes
    var h = 52 * niveau;
    return '<rect x="' + (x - 9) + '" y="10" width="18" height="66" rx="9" fill="#fff" stroke="' + ENCRE + '" stroke-width="4"/><circle cx="' + x + '" cy="78" r="15" fill="#fff" stroke="' + ENCRE + '" stroke-width="4"/>' +
      '<circle cx="' + x + '" cy="78" r="9.5" fill="' + couleur + '"/><rect x="' + (x - 4) + '" y="' + r1(70 - h) + '" width="8" height="' + r1(h + 6) + '" rx="4" fill="' + couleur + '"/>';
  }
  function manche(x, y, dir, force, k) { // la manche à air : une chaussette rayée au bout d'un mât
    var ang = [78, 36, 5][force], s = '<g transform="translate(' + x + ' ' + y + ') scale(' + (k || 1) + ')"><path d="M0 150V-8" stroke="#7b8794" stroke-width="7" stroke-linecap="round"/><circle cx="0" cy="-10" r="6" fill="#7b8794"/>' +
      '<g transform="scale(' + dir + ' 1) rotate(' + ang + ')"><g class="flotte f' + force + '">';
    for (var i = 0; i < 5; i++) { var a = 15 - i * 1.8, b = 15 - (i + 1) * 1.8; s += '<path d="M' + i * 19 + ' ' + r1(-a) + 'L' + (i + 1) * 19 + ' ' + r1(-b) + 'V' + r1(b) + 'L' + i * 19 + ' ' + r1(a) + 'Z" fill="' + (i % 2 ? '#fff' : '#e8483a') + '" stroke="' + ENCRE + '" stroke-width="1.5" stroke-linejoin="round"/>'; }
    return s + '</g></g></g>';
  }
  function souffle(dir, y0, y1, nb, feuilles) { // les traits du vent, qui défilent
    var h = hasard(77), s = '', un = '';
    for (var i = 0; i < nb; i++) {
      var x = Math.round(h() * 700), y = Math.round(y0 + (i + h() * .6) * (y1 - y0) / nb), l = 34 + Math.round(h() * 30);
      un += '<path d="M' + x + ' ' + y + 'q' + l / 2 + '-12 ' + l + ' 0t' + l + ' 0" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".8"/>';
      if (feuilles && i % 2 === 0) un += '<path transform="translate(' + Math.round(h() * 760) + ' ' + Math.round(y0 + h() * (y1 - y0)) + ') rotate(' + Math.round(h() * 180) + ')" d="M0 0Q10-12 24 0 10 10 0 0Z" fill="' + ['#e8843a', '#6fba52', '#f2b53c'][i % 3] + '"/>';
    }
    for (var k = -1; k <= 1; k++) s += '<g transform="translate(' + k * 800 + ' 0)">' + un + '</g>';
    return '<g class="souffle" style="--dir:' + dir + '">' + s + '</g>';
  }
  function coupe(x, y, l, h, dedans, op) { var id = uid('cp'); return '<defs><clipPath id="' + id + '"><rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '"/></clipPath></defs><g clip-path="url(#' + id + ')" opacity="' + (op || 1) + '">' + dedans + '</g>'; }
  function motif(id, l, h, dedans) { return '<defs><pattern id="' + id + '" width="' + l + '" height="' + h + '" patternUnits="userSpaceOnUse">' + dedans + '</pattern></defs>'; }
  function pluie(fort) {
    var id = uid('pl');
    return motif(id, 90, 100, '<path d="M22 6l-5 22M62 38l-5 22M84 74l-5 20M40 66l-4 18' + (fort ? 'M8 50l-5 22M72 4l-4 18' : '') + '" stroke="#2f77cf" stroke-width="4" stroke-linecap="round" opacity=".85"/>') +
      '<rect class="pluie" x="-100" y="-420" width="1100" height="960" fill="url(#' + id + ')"/>';
  }
  function neige() {
    var a = uid('ng'), b = uid('ng');
    return motif(a, 120, 120, '<g fill="#fff"><circle cx="20" cy="18" r="6"/><circle cx="82" cy="50" r="5"/><circle cx="46" cy="96" r="6.5"/><circle cx="104" cy="104" r="4"/></g>') +
      motif(b, 90, 90, '<g fill="#fff" opacity=".8"><circle cx="12" cy="60" r="3.5"/><circle cx="56" cy="20" r="3"/><circle cx="74" cy="72" r="3.5"/></g>') +
      '<rect class="neige n2" x="-100" y="-200" width="1000" height="800" fill="url(#' + b + ')"/><rect class="neige" x="-100" y="-200" width="1000" height="800" fill="url(#' + a + ')"/>';
  }
  function arc(cx, cy, r, ep, classe) { // les six bandes de l'arc-en-ciel, le rouge à l'extérieur
    var C = ['#e8483a', '#f58a1f', '#ffd23f', '#4fae5a', '#3f8fe0', '#8a5cc7'], s = '';
    for (var i = 0; i < 6; i++) { var q = r - i * ep; s += '<path class="' + (classe || '') + '" data-i="' + i + '" d="M' + (cx - q) + ' ' + cy + 'A' + q + ' ' + q + ' 0 0 1 ' + (cx + q) + ' ' + cy + '" fill="none" stroke="' + C[i] + '" stroke-width="' + (ep + .6) + '"/>'; }
    return s;
  }

  /* ───────── Lou et ses habits (repère 240 × 312, de -20 -12 à 220 300) ───────── */
  var HABITS = {
    chapeau: { vb: '40 -4 120 56', svg: '<ellipse cx="100" cy="36" rx="54" ry="12" fill="#f2c14e"/><path d="M70 36q0-34 30-34t30 34Z" fill="#f7d774"/><path d="M70 29h60v7H70Z" fill="#e8674a"/>' },
    lunettes: { vb: '66 48 68 38', svg: '<rect x="75" y="58" width="23" height="18" rx="8" fill="#2b2b3a"/><rect x="102" y="58" width="23" height="18" rx="8" fill="#2b2b3a"/><path d="M97 65h6" stroke="#2b2b3a" stroke-width="4"/><path d="M80 63l5-2M107 63l5-2" stroke="#fff" stroke-width="2.5" stroke-linecap="round" opacity=".7"/>' },
    sandales: { vb: '58 246 84 40', svg: '<rect x="68" y="272" width="32" height="7" rx="3.5" fill="#9a6a44"/><rect x="100" y="272" width="32" height="7" rx="3.5" fill="#9a6a44"/><path d="M71 271q13-12 26 0M103 271q13-12 26 0M84 262v8M116 262v8" fill="none" stroke="#c9762e" stroke-width="4.5" stroke-linecap="round"/>' },
    imper: { vb: '34 10 132 224', capuche: '<path d="M56 76q-6-64 44-64t44 64q-10-40-44-40T56 76Z" fill="#ffd23f" stroke="#e0a800" stroke-width="2"/>',
      svg: '<path d="M70 102h60l28 30v46h-17v-32l-9-9v82H68v-82l-9 9v32H42v-46Z" fill="#ffd23f" stroke="#e0a800" stroke-width="2" stroke-linejoin="round"/><path d="M100 104v114" stroke="#e0a800" stroke-width="2"/><g fill="#e0a800"><circle cx="108" cy="128" r="3.5"/><circle cx="108" cy="154" r="3.5"/><circle cx="108" cy="180" r="3.5"/></g>' },
    bottes: { vb: '58 226 84 58', svg: '<g fill="#e8483a"><rect x="75" y="234" width="21" height="38" rx="5"/><path d="M64 278q0-15 17-15h15v15Z"/><rect x="104" y="234" width="21" height="38" rx="5"/><path d="M136 278q0-15-17-15h-15v15Z"/></g><path d="M75 239h21M104 239h21" stroke="#fff" stroke-width="5"/>' },
    parapluie: { vb: '90 -12 132 196', svg: '<path d="M156 180V4" stroke="#6b4a3a" stroke-width="5" stroke-linecap="round"/><path d="M96 34Q156-44 216 34q-10-9-20 0-10-9-20 0-10-9-20 0-10-9-20 0-10-9-20 0-10-9-20 0Z" fill="#e8483a" stroke="#b9352a" stroke-width="2" stroke-linejoin="round"/><path d="M156-4q-18 14-20 38M156-4q18 14 20 38" fill="none" stroke="#b9352a" stroke-width="2"/><circle cx="156" cy="-5" r="4" fill="#6b4a3a"/>' },
    bonnet: { vb: '52 -6 96 70', svg: '<path d="M63 52q0-44 37-44t37 44Z" fill="#e8483a"/><path d="M76 40q4-18 12-26M100 40V10M124 40q-4-18-12-26" fill="none" stroke="#c23527" stroke-width="3"/><rect x="59" y="42" width="82" height="16" rx="8" fill="#fff" stroke="#d9dfe8" stroke-width="2"/><circle cx="100" cy="6" r="10" fill="#fff" stroke="#d9dfe8" stroke-width="2"/>' },
    echarpe: { vb: '68 86 64 62', svg: '<rect x="76" y="92" width="48" height="17" rx="8.5" fill="#4fae6a"/><rect x="107" y="100" width="17" height="42" rx="5" fill="#4fae6a"/><path d="M107 124h17M107 132h17M88 92v17M98 92v17" stroke="#fff" stroke-width="3" opacity=".8"/>' },
    manteau: { vb: '34 92 132 180', svg: '<g fill="#2d4f8f"><rect x="76" y="204" width="20" height="62" rx="6"/><rect x="104" y="204" width="20" height="62" rx="6"/></g><path d="M70 102h60l28 30v46h-17v-32l-9-9v76H68v-76l-9 9v32H42v-46Z" fill="#3f78c4" stroke="#2d4f8f" stroke-width="2" stroke-linejoin="round"/><path d="M100 104v108M68 150h64M68 182h64" stroke="#2d4f8f" stroke-width="2"/><path d="M42 168h17M141 168h17" stroke="#fff" stroke-width="6"/>' },
    moufles: { vb: '24 152 152 42', icone: '<svg class="dessin" viewBox="0 0 100 100" aria-hidden="true"><g fill="#e8483a"><path d="M12 46q0-24 17-24t17 24v20H12Z"/><circle cx="46" cy="46" r="9"/><path d="M54 46q0-24 17-24t17 24v20H54Z"/><circle cx="54" cy="46" r="9"/></g><path d="M10 66h38v16H10ZM52 66h38v16H52Z" fill="#fff" stroke="#d9dfe8" stroke-width="2.5" stroke-linejoin="round"/></svg>', svg: '<g fill="#e8483a"><circle cx="44" cy="178" r="12"/><circle cx="55" cy="170" r="5.5"/><circle cx="156" cy="178" r="12"/><circle cx="145" cy="170" r="5.5"/></g><path d="M36 164h17M147 164h17" stroke="#fff" stroke-width="6" stroke-linecap="round"/>' }
  };
  // Lou, avec la liste des habits qu'elle porte
  function lou(habits) {
    var a = {}; (habits || []).forEach(function (h) { a[h] = 1; });
    var s = '<g fill="' + PEAU + '"><rect x="78" y="206" width="16" height="60" rx="7"/><rect x="106" y="206" width="16" height="60" rx="7"/><ellipse cx="83" cy="270" rx="15" ry="8"/><ellipse cx="117" cy="270" rx="15" ry="8"/></g>';
    if (a.sandales) s += HABITS.sandales.svg;
    s += '<path d="M72 178h56l5 36h-27l-6-16-6 16H67Z" fill="#3f78c4"/><rect x="92" y="90" width="16" height="18" fill="' + PEAU + '"/>' +
      '<path d="M55 140 44 174M145 140l11 34" stroke="' + PEAU + '" stroke-width="13" stroke-linecap="round"/>' +
      '<path d="M72 104h56l24 26-13 14-11-11v53H72v-53l-11 11-13-14Z" fill="#ff8a5c"/><path d="M90 104q10 9 20 0" fill="none" stroke="#fff" stroke-width="4"/>';
    if (a.manteau) s += HABITS.manteau.svg;
    if (a.bottes) s += HABITS.bottes.svg;
    if (a.imper) s += HABITS.imper.svg;
    if (a.echarpe) s += HABITS.echarpe.svg;
    s += '<circle cx="44" cy="176" r="8.5" fill="' + PEAU + '"/><circle cx="156" cy="176" r="8.5" fill="' + PEAU + '"/>';
    if (a.moufles) s += HABITS.moufles.svg;
    s += '<path d="M59 74q-5-54 41-54t41 54q0 12-7 20H66q-7-8-7-20Z" fill="#7a4a2b"/><circle cx="100" cy="66" r="31" fill="' + PEAU + '"/>' +
      '<path d="M69 60q8-28 31-26 23-2 31 26-17-15-31-13-14-2-31 13Z" fill="#7a4a2b"/>' +
      '<circle cx="80" cy="79" r="5.5" fill="#ff9d9d" opacity=".6"/><circle cx="120" cy="79" r="5.5" fill="#ff9d9d" opacity=".6"/>' +
      '<circle cx="88" cy="68" r="3.8" fill="' + ENCRE + '"/><circle cx="112" cy="68" r="3.8" fill="' + ENCRE + '"/><path d="M89 80q11 10 22 0" fill="none" stroke="' + ENCRE + '" stroke-width="3" stroke-linecap="round"/>';
    if (a.imper) s += HABITS.imper.capuche;
    if (a.bonnet) s += HABITS.bonnet.svg;
    if (a.chapeau) s += HABITS.chapeau.svg;
    if (a.lunettes) s += HABITS.lunettes.svg;
    if (a.parapluie) s += HABITS.parapluie.svg;
    return s;
  }
  function louSvg(habits, x, y, l, h) { return '<svg class="lou" x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" viewBox="-20 -12 240 312">' + lou(habits) + '</svg>'; }
  function habit(id) { var v = HABITS[id]; if (v.icone) return v.icone; return '<svg class="dessin" viewBox="' + v.vb + '" aria-hidden="true">' + (v.capuche || '') + v.svg + '</svg>'; }

  /* ───────── les pictogrammes (100 × 100) ───────── */
  var GRIS = '#8fa3b8', SOMBRE = '#5b6b85', BORD = ' stroke="#9db7d0" stroke-width="2"';
  var PICTOS = {
    soleil: function () { return soleil(50, 50, 21); },
    nuages: function () { return nuage(62, 40, .8, GRIS) + nuage(44, 60, 1, '#fff', BORD); },
    pluie: function () { return nuage(50, 38, 1, GRIS) + '<path d="M32 66l-5 16M50 66l-5 16M68 66l-5 16" stroke="#2f77cf" stroke-width="6" stroke-linecap="round"/>'; },
    neige: function () { return nuage(50, 36, 1, '#fff', BORD) + flocon(30, 74, 8, '#4f9be0') + flocon(52, 80, 8, '#4f9be0') + flocon(72, 72, 8, '#4f9be0'); },
    vent: function () { return '<g fill="none" stroke="#4f7fb5" stroke-width="6.5" stroke-linecap="round"><path d="M10 38h46a11 11 0 1 0-11-11"/><path d="M10 56h66a11 11 0 1 1-11 11"/><path d="M10 74h30"/></g><path transform="translate(70 24) rotate(-20)" d="M0 0Q8-10 20 0 8 9 0 0Z" fill="#e8843a"/>'; },
    orage: function () { return nuage(50, 34, 1, SOMBRE) + eclair(50, 70, .75); },
    arcenciel: function () { return arc(50, 76, 42, 5) + nuage(16, 76, .36, '#fff', BORD) + nuage(84, 76, .36, '#fff', BORD); },
    brouillard: function () { return '<path d="M30 78V40M30 46q-16-4-14-22 14-4 14 12 0-22 16-18 4 20-16 28" fill="#9fc79a" stroke="#9fc79a" stroke-width="3" opacity=".7"/><g stroke="#fff" stroke-width="10" stroke-linecap="round"><path d="M12 32h60M26 50h62M10 68h58M30 86h56"/></g><g stroke="#a9bccf" stroke-width="2.5" stroke-linecap="round" opacity=".7"><path d="M12 39h60M26 57h62M10 75h58M30 93h56"/></g>'; },
    eclaircies: function () { return soleil(64, 36, 17) + nuage(42, 62, 1, '#fff', BORD); },
    chaud: function () { return thermoIcone(34, 1, '#e8483a') + soleil(74, 34, 11); },
    froid: function () { return thermoIcone(34, .12, '#3f8fe0') + flocon(74, 34, 15, '#4f9be0'); },
    thermoBas: function () { return thermoIcone(50, .08, '#3f8fe0'); },
    thermoMilieu: function () { return thermoIcone(50, .5, '#f2a03c'); },
    thermoHaut: function () { return thermoIcone(50, 1, '#e8483a'); },
    thermometre: function () { return thermoIcone(50, .7, '#e8483a') + '<path d="M66 20h10M66 32h7M66 44h10M66 56h7" stroke="' + ENCRE + '" stroke-width="3" stroke-linecap="round"/>'; },
    souffleG: function () { return nuage(30, 44, .78, '#fff', BORD) + '<circle cx="24" cy="42" r="3" fill="' + ENCRE + '"/><circle cx="40" cy="42" r="3" fill="' + ENCRE + '"/><circle cx="46" cy="52" r="4.5" fill="none" stroke="' + ENCRE + '" stroke-width="2.5"/><circle cx="19" cy="50" r="4" fill="#ff9d9d" opacity=".7"/>' +
      '<g fill="none" stroke="#4f7fb5" stroke-width="5.5" stroke-linecap="round"><path d="M58 42h32M58 54h36M58 66h28"/><path d="M84 34l8 8-8 8" stroke-linejoin="round"/></g>'; },
    souffleD: function () { return '<g transform="translate(100 0) scale(-1 1)">' + PICTOS.souffleG() + '</g>'; },
    mer: function () { return soleil(72, 26, 11) + '<path d="M4 54q12-12 24 0t24 0 24 0 20-4V96H4Z" fill="#3f8fe0"/><path d="M8 72q10-9 20 0t20 0 20 0 20 0" fill="none" stroke="#bfe4f7" stroke-width="4" stroke-linecap="round"/><path d="M26 52h34l-7 12H33ZM42 50V22l16 22H42" fill="#fff" stroke="' + ENCRE + '" stroke-width="2.5" stroke-linejoin="round"/>'; },
    goutte: function () { return goutte(50, 50, 2.8) + '<path d="M38 60q0 12 12 14" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".7"/>'; },
    flocon: function () { return flocon(50, 50, 36, '#4f9be0') + '<circle cx="50" cy="50" r="9" fill="#fff" stroke="#4f9be0" stroke-width="5"/>'; },
    glacon: function () { return '<path d="M22 36 54 22l28 14v34L50 86 22 70Z" fill="#cfeaff" stroke="#6fb0e6" stroke-width="4" stroke-linejoin="round"/><path d="M22 36l28 14 32-14M50 50v36" fill="none" stroke="#6fb0e6" stroke-width="4" stroke-linejoin="round"/><path d="M30 48v14M60 60l12-6" stroke="#fff" stroke-width="5" stroke-linecap="round"/>'; },
    parapluie: function () { return '<path d="M50 20v58a9 9 0 0 0 18 0" fill="none" stroke="#6b4a3a" stroke-width="5.5" stroke-linecap="round"/><path d="M8 52Q50-10 92 52q-7-7-14 0-7-7-14 0-7-7-14 0-7-7-14 0-7-7-14 0-7-7-14 0Z" fill="#e8483a" stroke="#b9352a" stroke-width="2.5" stroke-linejoin="round"/>'; },
    manche: function () { return manche(22, 28, 1, 2, .62) ; },
    luge: function () { return '<path d="M14 72h62q12 0 12-12" fill="none" stroke="#9a6a44" stroke-width="7" stroke-linecap="round"/><path d="M26 72V54M64 72V54" stroke="#9a6a44" stroke-width="6"/><rect x="14" y="44" width="62" height="12" rx="5" fill="#e8483a"/><path d="M76 50q14-4 18-18" fill="none" stroke="' + ENCRE + '" stroke-width="3" stroke-linecap="round"/>'; },
    glace: function () { return '<path d="M32 48h36L50 94Z" fill="#e6b676" stroke="#b98443" stroke-width="3" stroke-linejoin="round"/><path d="M38 60l22 8M44 76l12-22" stroke="#b98443" stroke-width="2.5"/><circle cx="40" cy="40" r="16" fill="#ff9ec4"/><circle cx="60" cy="40" r="16" fill="#fff3bf"/><circle cx="50" cy="24" r="16" fill="#8fd0a0"/>'; },
    seau: function () { return '<path d="M20 44h44l-6 44H26Z" fill="#3f8fe0" stroke="#2c62a6" stroke-width="3" stroke-linejoin="round"/><path d="M20 44q22-34 44 0" fill="none" stroke="#2c62a6" stroke-width="4"/><path d="M82 20v40" stroke="#9a6a44" stroke-width="6" stroke-linecap="round"/><path d="M72 58h20v16q0 12-10 12T72 74Z" fill="#e8483a"/><path d="M30 62l5 6 5-6 5 6 5-6" fill="none" stroke="#ffd447" stroke-width="3.5" stroke-linejoin="round"/>'; },
    cycle: function () { return goutte(50, 52, 1.5) + '<g fill="none" stroke="#3aa364" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"><path d="M18 46A33 33 0 0 1 78 32"/><path d="M82 54A33 33 0 0 1 22 68"/><path d="M66 30l13 3 3-13M34 70l-13-3-3 13"/></g>'; },
    pluviometre: function () { return '<path d="M30 14h40l-8 14v54q0 6-6 6H44q-6 0-6-6V28Z" fill="#eaf6ff" stroke="' + ENCRE + '" stroke-width="4" stroke-linejoin="round"/><rect x="40" y="52" width="20" height="33" rx="3" fill="#3f8fe0"/><path d="M62 40h-8M62 52h-8M62 64h-8M62 76h-8" stroke="' + ENCRE + '" stroke-width="2.5"/>' + goutte(18, 30, .5) + goutte(84, 42, .5); },
    girouette: function () { return '<path d="M50 92V30" stroke="' + ENCRE + '" stroke-width="5" stroke-linecap="round"/><path d="M12 30h70M70 18l16 12-16 12ZM12 30l-2-12h16l6 12-6 12H10Z" fill="#e8483a" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/><path d="M30 62h40M50 52v20" stroke="' + ENCRE + '" stroke-width="3.5" stroke-linecap="round"/><circle cx="50" cy="30" r="5" fill="#ffd447" stroke="' + ENCRE + '" stroke-width="3"/>'; },
    courbe: function () { return '<rect x="10" y="12" width="80" height="76" rx="8" fill="#fff" stroke="' + ENCRE + '" stroke-width="4"/><path d="M20 62h60" stroke="#b9c7d6" stroke-width="2.5" stroke-dasharray="4 4"/><path d="M20 50l14 16 14 8 14-24 16-18" fill="none" stroke="#e8483a" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/><g fill="#e8483a"><circle cx="20" cy="50" r="4.5"/><circle cx="48" cy="74" r="4.5"/><circle cx="78" cy="32" r="4.5"/></g>'; },
    carte: function () { return '<rect x="6" y="12" width="88" height="76" rx="10" fill="#7cc4ee"/><path d="M28 30q16-12 34-4 18 6 14 24-2 18-22 22-22 4-30-12-8-16 4-30Z" fill="#8fd07a" stroke="#4f9e52" stroke-width="3"/>' + soleil(58, 60, 7) + nuage(40, 42, .3, '#fff'); },
    micro: function () { return '<rect x="36" y="10" width="28" height="46" rx="14" fill="#5b6b85" stroke="' + ENCRE + '" stroke-width="4"/><path d="M40 24h20M40 34h20M40 44h20" stroke="#c9d4e2" stroke-width="3"/><path d="M26 44q0 24 24 24t24-24M50 68v18M36 88h28" fill="none" stroke="' + ENCRE + '" stroke-width="5" stroke-linecap="round"/>'; },
    linge: function () { return soleil(78, 22, 10) + '<path d="M6 30q44 12 88 0" fill="none" stroke="' + ENCRE + '" stroke-width="3"/><path d="M16 34l10-2 8 4 8-3 10 1 4 12-8 4v32H24V50l-8-4Z" fill="#ff8a5c" stroke="' + ENCRE + '" stroke-width="2.5" stroke-linejoin="round"/><path d="M60 37l22-3v40H62Z" fill="#fff" stroke="' + ENCRE + '" stroke-width="2.5" stroke-linejoin="round"/>' + goutte(38, 92, .32) + goutte(72, 84, .32); },
    abri: function () { return '<path d="M30 54v40M70 54v40M30 80h40" stroke="#9a6a44" stroke-width="5" stroke-linecap="round"/><path d="M16 22 50 8l34 14v6H16Z" fill="#e3e9f0" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/><rect x="22" y="28" width="56" height="30" fill="#fff" stroke="' + ENCRE + '" stroke-width="3"/><path d="M22 36h56M22 44h56M22 52h56" stroke="#9db0c4" stroke-width="2.5"/>'; },
    anemometre: function () { return '<path d="M50 94V46" stroke="' + ENCRE + '" stroke-width="5" stroke-linecap="round"/><g class="tourne-vite" style="transform-origin:50px 42px"><path d="M50 42 18 30M50 42l32-12M50 42v34" stroke="' + ENCRE + '" stroke-width="3.5"/><path d="M8 22a11 11 0 0 0 20 8ZM72 30a11 11 0 0 0 20-8ZM40 80a11 11 0 0 0 20 0Z" fill="#e8483a" stroke="' + ENCRE + '" stroke-width="2.5" stroke-linejoin="round"/></g><circle cx="50" cy="42" r="6" fill="#ffd447" stroke="' + ENCRE + '" stroke-width="3"/>'; }
  };
  function picto(id) { return '<svg class="dessin" viewBox="0 0 100 100" aria-hidden="true">' + (PICTOS[id] ? PICTOS[id]() : '') + '</svg>'; }

  /* ───────── le paysage vu de la station ───────── */
  var CIELS = { soleil: ['#5fbaf0', '#d2effc'], eclaircies: ['#6fbfee', '#d9f0fb'], nuages: ['#9db4cc', '#dde7f0'], pluie: ['#7d92ad', '#c6d2df'], neige: ['#aebdd6', '#eef2f8'], vent: ['#74c0ee', '#dbf1fb'],
    orage: ['#343f5e', '#77819f'], arcenciel: ['#74b2e2', '#d9edf8'], brouillard: ['#c3cdd8', '#e6eaee'] };
  function ciel(temps) { var id = uid('ci'), c = CIELS[temps] || CIELS.soleil; return '<defs><linearGradient id="' + id + '" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="' + c[0] + '"/><stop offset="1" stop-color="' + c[1] + '"/></linearGradient></defs><rect width="800" height="500" fill="url(#' + id + ')"/>'; }
  function paysage(o) {
    var t = o.temps || 'soleil', blanc = o.sol === 'neige' || t === 'neige', nuit = t === 'orage', dir = o.vent || 0, force = o.force == null ? (t === 'vent' ? 2 : 0) : o.force;
    if (t === 'vent' && !dir) dir = 1;
    var s = ciel(t), i;
    if (t === 'soleil' || t === 'eclaircies' || t === 'vent' || t === 'arcenciel') s += soleil(t === 'arcenciel' ? 120 : 650, t === 'arcenciel' ? 96 : 104, 50, true);
    if (t === 'arcenciel') s += '<g opacity=".92">' + arc(430, 400, 300, 15) + '</g>';
    var N = { soleil: [[150, 90, 1.2, '#fff']], eclaircies: [[610, 130, 1.9, '#fff'], [200, 90, 1.4, '#fff']], vent: [[180, 80, 1.3, '#fff'], [430, 130, 1, '#fff']],
      nuages: [[140, 90, 2.2, '#fff'], [400, 70, 2.6, '#c3cfdc'], [640, 110, 2.3, '#fff'], [300, 150, 1.8, '#dfe6ee']], pluie: [[140, 70, 2.4, '#8598ae'], [400, 60, 2.8, '#6f839b'], [660, 80, 2.4, '#8598ae']],
      neige: [[140, 70, 2.4, '#dbe3ee'], [400, 60, 2.8, '#c9d4e2'], [660, 80, 2.4, '#dbe3ee']], orage: [[140, 70, 2.6, '#4a5673'], [400, 56, 3.1, '#3b4663'], [670, 76, 2.6, '#4a5673']],
      arcenciel: [[640, 80, 2.2, '#aab8c9'], [470, 60, 1.6, '#c3cfdc']], brouillard: [] }[t] || [];
    s += '<g class="nuages-ciel' + (dir ? ' file' : '') + '" style="--dir:' + (dir || 1) + '">'; for (i = 0; i < N.length; i++) s += nuage(N[i][0], N[i][1], N[i][2], N[i][3]); s += '</g>';
    if (t === 'orage') s += '<g class="eclair">' + eclair(300, 210, 2.6) + '</g>';
    // les collines, la maison et l'arbre
    s += '<path d="M0 350Q200 286 420 340T800 316V500H0Z" fill="' + (blanc ? '#dfe8f6' : nuit ? '#4a8a58' : t === 'brouillard' ? '#a9cfa6' : '#93d58a') + '"/>' +
      '<path d="M0 392Q220 360 430 386T800 372V500H0Z" fill="' + (blanc ? '#f6f9ff' : nuit ? '#3f7a4c' : t === 'brouillard' ? '#93c191' : '#6fc163') + '"/>';
    s += '<g><rect x="650" y="256" width="16" height="34" fill="#b9532a"/><rect x="560" y="300" width="120" height="86" fill="#fff3dc"/><path d="M546 306 620 246l74 60Z" fill="#e8674a"/>' +
      (blanc ? '<path d="M552 302 620 248l68 54" fill="none" stroke="#fff" stroke-width="13" stroke-linecap="round" stroke-linejoin="round"/>' : '') +
      '<rect x="607" y="338" width="26" height="48" rx="3" fill="#9a6a44"/><rect x="572" y="322" width="24" height="24" rx="3" fill="' + (nuit ? '#ffe27a' : '#bfe4f7') + '" stroke="#c9a56b" stroke-width="3"/><rect x="644" y="322" width="24" height="24" rx="3" fill="' + (nuit ? '#ffe27a' : '#bfe4f7') + '" stroke="#c9a56b" stroke-width="3"/></g>';
    var pen = dir * [0, 4, 9][force];
    s += '<g class="arbre' + (pen ? ' penche' : '') + '" style="--pen:' + pen + 'deg;transform-origin:170px 394px"><rect x="160" y="296" width="20" height="100" rx="6" fill="#8a5a3c"/><g fill="' + (blanc ? '#5d9d72' : nuit ? '#3d8a52' : '#4fae5a') + '"><circle cx="170" cy="248" r="62"/><circle cx="124" cy="284" r="44"/><circle cx="216" cy="284" r="44"/><circle cx="170" cy="302" r="48"/></g>' +
      (blanc ? '<g fill="#fff"><ellipse cx="170" cy="196" rx="44" ry="15"/><ellipse cx="120" cy="250" rx="30" ry="11"/><ellipse cx="220" cy="250" rx="30" ry="11"/></g>' : '<g fill="#8ed061" opacity=".6"><circle cx="150" cy="226" r="20"/><circle cx="206" cy="270" r="14"/></g>') + '</g>';
    if (o.manche) s += manche(400, 256, dir || 1, force);
    if (o.bonhomme) s += '<g><circle cx="430" cy="410" r="40" fill="#fff" stroke="#cfdbea" stroke-width="3"/><circle cx="430" cy="350" r="28" fill="#fff" stroke="#cfdbea" stroke-width="3"/><circle cx="421" cy="344" r="3.5" fill="' + ENCRE + '"/><circle cx="439" cy="344" r="3.5" fill="' + ENCRE + '"/><path d="M430 352l20 5-20 4Z" fill="#f58a1f"/><path d="M408 372q22 12 44 0" fill="none" stroke="#e8483a" stroke-width="8" stroke-linecap="round"/><path d="M394 400l-34-22M466 400l34-22" stroke="#8a5a3c" stroke-width="5" stroke-linecap="round"/><path d="M410 322h40v-22h-28v22" fill="' + ENCRE + '"/></g>';
    if (!blanc && (t === 'soleil' || t === 'eclaircies' || t === 'arcenciel')) { var h = hasard(31); for (i = 0; i < 9; i++) { var fx = Math.round(260 + h() * 500), fy = Math.round(420 + h() * 60); s += '<path d="M' + fx + ' ' + fy + 'v-16" stroke="#3f8a3f" stroke-width="3"/><circle cx="' + fx + '" cy="' + (fy - 18) + '" r="7" fill="' + ['#fff', '#ff9ec4', '#ffd447'][i % 3] + '"/><circle cx="' + fx + '" cy="' + (fy - 18) + '" r="3" fill="#f29a1f"/>'; } }
    if (t === 'pluie' || t === 'orage') s += '<g fill="#9cc6ec" opacity=".8"><ellipse cx="330" cy="446" rx="60" ry="10"/><ellipse cx="520" cy="470" rx="44" ry="8"/></g>';
    if (t === 'pluie' || t === 'orage') s += pluie(t === 'orage');
    if (t === 'arcenciel') s += '' + coupe(440, 0, 360, 500, pluie(false), .5) + '';
    if (t === 'neige') s += neige();
    if (dir && force) s += souffle(dir, 150, 470, force > 1 ? 9 : 5, true);
    if (t === 'brouillard') s += '<g class="brume" fill="#fff"><rect x="-80" y="130" width="700" height="70" rx="35" opacity=".6"/><rect x="200" y="210" width="760" height="80" rx="40" opacity=".66"/><rect x="-120" y="290" width="760" height="86" rx="43" opacity=".72"/><rect x="160" y="370" width="800" height="90" rx="45" opacity=".66"/></g><rect width="800" height="500" fill="#e6eaee" opacity=".3"/>';
    if (t === 'orage') s += '<rect class="flash" width="800" height="500" fill="#fff"/>';
    if (o.lou) s += louSvg(o.lou, 330, 176, 240, 312);
    return s;
  }

  /* ───────── le thermomètre ───────── */
  // c : { x, haut, bas, min, max, trait (un petit trait tous les…), chiffre (un nombre tous les…), enfant }
  function thermoY(c, v) { return c.bas - (v - c.min) / (c.max - c.min) * (c.bas - c.haut); }
  function thermoV(c, y) { return c.min + (c.bas - y) / (c.bas - c.haut) * (c.max - c.min); }
  function couleurDe(v) { return v <= 0 ? '#3f8fe0' : v < 15 ? '#4bb3b0' : v < 25 ? '#f2a03c' : '#e8483a'; }
  function thermo(c, v, nom) {
    var x = c.x, s = '<g class="thermo">', i, y;
    if (c.enfant) {
      var y0 = thermoY(c, 0), y25 = thermoY(c, 25);
      s += '<rect x="' + (x + 30) + '" y="' + r1(y0) + '" width="64" height="' + r1(c.bas - y0 + 8) + '" rx="14" fill="#cfe6fb"/><rect x="' + (x + 30) + '" y="' + (c.haut - 8) + '" width="64" height="' + r1(y25 - c.haut + 8) + '" rx="14" fill="#ffd9c9"/>' +
        flocon(x + 62, (y0 + c.bas) / 2 + 4, 20, '#4f9be0') + soleil(x + 62, (c.haut + y25) / 2 - 4, 13);
    }
    s += '<rect x="' + (x - 17) + '" y="' + (c.haut - 22) + '" width="34" height="' + (c.bas - c.haut + 50) + '" rx="17" fill="#fff" stroke="' + ENCRE + '" stroke-width="5"/><circle cx="' + x + '" cy="' + (c.bas + 34) + '" r="33" fill="#fff" stroke="' + ENCRE + '" stroke-width="5"/>' +
      '<rect x="' + (x - 14.5) + '" y="' + (c.bas + 2) + '" width="29" height="12" fill="#fff"/>';
    if (!c.enfant) {
      for (i = c.min; i <= c.max; i += c.trait) {
        y = r1(thermoY(c, i)); var gros = i % c.chiffre === 0, moyen = c.demi && i % c.demi === 0;
        s += '<path d="M' + (x + 22) + ' ' + y + 'h' + (gros ? 22 : moyen ? 16 : 10) + '" stroke="' + (i === 0 ? '#2f77cf' : ENCRE) + '" stroke-width="' + (gros ? 3.5 : 2) + '" stroke-linecap="round"/>';
        if (gros) s += '<text class="t' + (i === 0 ? ' zero' : '') + '" x="' + (x + 52) + '" y="' + (y + 8) + '" font-size="24">' + String(i).replace('-', '−') + '</text>';
      }
      s += '<text class="t" x="' + (x - 26) + '" y="' + (c.haut - 6) + '" font-size="22" text-anchor="end">°C</text>';
    }
    y = thermoY(c, v);
    s += '<circle class="th-bulbe" cx="' + x + '" cy="' + (c.bas + 34) + '" r="23" fill="' + couleurDe(v) + '"/><rect class="th-liq" x="' + (x - 7.5) + '" y="' + r1(y) + '" width="15" height="' + r1(c.bas + 20 - y) + '" rx="4" fill="' + couleurDe(v) + '"/>' +
      '<circle cx="' + (x - 9) + '" cy="' + (c.bas + 26) + '" r="6" fill="#fff" opacity=".55"/>';
    if (nom) s += '<text class="t" x="' + x + '" y="' + (c.haut - 36) + '" font-size="26" text-anchor="middle">' + nom + '</text>';
    return s + '</g>';
  }
  // la mare : gelée, fraîche, douce ou chaude (c'est data-etat, sur le dessin, qui choisit)
  function etatMare(v) { return v <= 0 ? 'gel' : v < 15 ? 'frais' : v < 25 ? 'doux' : 'chaud'; }
  function vueMare(x, l) {
    var id = uid('cm'), m = x + l / 2;
    return '<defs><clipPath id="' + id + '"><rect x="' + x + '" y="40" width="' + l + '" height="420" rx="26"/></clipPath></defs><g clip-path="url(#' + id + ')">' +
      '<rect class="m-ciel" x="' + x + '" y="40" width="' + l + '" height="420"/>' +
      '<g class="m-soleil">' + soleil(x + l - 80, 110, 34, true) + '</g><g class="m-nuage">' + nuage(x + 110, 110, 1.5, '#fff') + nuage(x + l - 120, 120, 1.7, '#e3e9f0') + '</g>' +
      '<path class="m-loin" d="M' + x + ' 300q' + l / 4 + '-50 ' + l / 2 + '-10t' + l / 2 + '-16V460H' + x + 'Z"/><path class="m-sol" d="M' + x + ' 340q' + l / 4 + '-26 ' + l / 2 + '-6t' + l / 2 + '-10V460H' + x + 'Z"/>' +
      '<g transform="translate(' + (x + 90) + ' 0)"><rect x="-8" y="250" width="16" height="84" rx="5" fill="#8a5a3c"/><g class="m-feuilles"><circle cx="0" cy="214" r="46"/><circle cx="-34" cy="244" r="32"/><circle cx="34" cy="244" r="32"/></g><g class="m-gel" fill="#fff"><ellipse cx="0" cy="174" rx="32" ry="11"/><ellipse cx="-36" cy="218" rx="22" ry="8"/><ellipse cx="36" cy="218" rx="22" ry="8"/></g></g>' +
      '<ellipse class="m-rive" cx="' + (m + 40) + '" cy="398" rx="150" ry="40"/><ellipse class="m-eau" cx="' + (m + 40) + '" cy="398" rx="134" ry="31"/>' +
      '<path class="m-vague" d="M' + (m - 30) + ' 392q14-8 28 0t28 0M' + (m + 50) + ' 408q14-8 28 0t28 0" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/>' +
      '<g class="m-gel"><path d="M' + (m - 50) + ' 390l40 14-16 12M' + (m + 70) + ' 384l-24 20 30 8" fill="none" stroke="#fff" stroke-width="3.5" stroke-linecap="round" stroke-linejoin="round"/>' +
      '<g transform="translate(' + (m + 150) + ' 300)"><circle cx="0" cy="36" r="26" fill="#fff" stroke="#cfdbea" stroke-width="2.5"/><circle cx="0" cy="-2" r="18" fill="#fff" stroke="#cfdbea" stroke-width="2.5"/><circle cx="-6" cy="-6" r="2.6" fill="' + ENCRE + '"/><circle cx="6" cy="-6" r="2.6" fill="' + ENCRE + '"/><path d="M0-1l13 3-13 3Z" fill="#f58a1f"/><path d="M-14 12q14 8 28 0" fill="none" stroke="#e8483a" stroke-width="6" stroke-linecap="round"/></g>' + neige() + '</g>' +
      '<g class="m-chaud">' + [[-120, 430], [-60, 446], [150, 440], [100, 350], [-150, 360], [190, 380]].map(function (p, i) { var fx = m + p[0], fy = p[1]; return '<path d="M' + fx + ' ' + fy + 'v-18" stroke="#3f8a3f" stroke-width="3"/><circle cx="' + fx + '" cy="' + (fy - 20) + '" r="8" fill="' + ['#ff9ec4', '#fff', '#ffd447'][i % 3] + '"/><circle cx="' + fx + '" cy="' + (fy - 20) + '" r="3.2" fill="#f29a1f"/>'; }).join('') +
      '<g class="papillon" transform="translate(' + (m - 20) + ' 250)"><path d="M0 0q-22-26-26-4 0 14 26 4 26 10 26-4-4-22-26 4Z" fill="#ff8a5c" stroke="' + ENCRE + '" stroke-width="2"/></g></g>' +
      '</g><rect x="' + x + '" y="40" width="' + l + '" height="420" rx="26" fill="none" stroke="#fff" stroke-width="8"/>';
  }
  // le bocal : glace, eau liquide ou eau qui bout
  function etatEau(v) { return v <= 0 ? 'glace' : v < 100 ? 'liquide' : 'vapeur'; }
  var NOM_ETAT = { glace: 'SOLIDE : de la glace', liquide: 'LIQUIDE : de l’eau', vapeur: 'GAZ : de la vapeur d’eau' };
  function vueBocal(x, l) {
    var m = x + l / 2, s = '<rect x="' + x + '" y="40" width="' + l + '" height="420" rx="26" fill="#fdf6e3" stroke="#fff" stroke-width="8"/><rect x="' + (x + 30) + '" y="396" width="' + (l - 60) + '" height="18" rx="9" fill="#c9a56b"/>';
    s += '<g class="b-vapeur"><g class="fume">' + [[-40, 150, 22], [10, 120, 28], [48, 156, 20], [-8, 176, 18]].map(function (p, i) { return '<circle class="bouffee" style="--i:' + i + '" cx="' + (m + p[0]) + '" cy="' + p[1] + '" r="' + p[2] + '" fill="#fff" stroke="#d5dfea" stroke-width="2"/>'; }).join('') + '</g></g>';
    s += '<g class="b-flamme" style="transform-origin:' + m + 'px 396px"><path d="M' + (m - 34) + ' 396q-10-26 12-44 0 16 10 18-4-26 14-40 4 24 20 34 12 12 6 32Z" fill="#f58a1f"/><path d="M' + (m - 14) + ' 396q-6-16 10-28 2 12 12 18 6 6 2 10Z" fill="#ffd447"/></g>';
    s += '<g class="b-froid">' + flocon(m - 110, 380, 13, '#4f9be0') + flocon(m + 110, 380, 13, '#4f9be0') + flocon(m - 130, 330, 9, '#4f9be0') + flocon(m + 128, 326, 9, '#4f9be0') + '</g>';
    s += '<path d="M' + (m - 84) + ' 190v150q0 22 22 22h124q22 0 22-22V190" fill="#eaf6ff" fill-opacity=".7" stroke="' + ENCRE + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>';
    s += '<g class="b-liquide"><path class="niveau" d="M' + (m - 80) + ' 246q20-10 40 0t40 0 40 0 40 0v94q0 18-18 18H' + (m - 62) + 'q-18 0-18-18Z" fill="#5fb0ee"/><path d="M' + (m - 60) + ' 270v50" stroke="#fff" stroke-width="6" stroke-linecap="round" opacity=".5"/></g>';
    s += '<g class="b-bulles">' + [[-50, 330, 7], [-16, 344, 5], [20, 328, 8], [52, 340, 6], [0, 310, 5], [-34, 300, 6], [40, 300, 5]].map(function (p, i) { return '<circle class="bulle" style="--i:' + i + '" cx="' + (m + p[0]) + '" cy="' + p[1] + '" r="' + p[2] + '" fill="#fff" opacity=".85"/>'; }).join('') + '</g>';
    s += '<g class="b-glace"><path d="M' + (m - 70) + ' 250l24-12h92l24 12v88q0 14-14 14H' + (m - 56) + 'q-14 0-14-14Z" fill="#d6eeff" stroke="#7fb9ea" stroke-width="4" stroke-linejoin="round"/><path d="M' + (m - 70) + ' 250h140M' + (m - 46) + ' 270v40M' + (m + 30) + ' 290l20-12" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round"/><path d="M' + (m - 20) + ' 300l16 20 22-8" fill="none" stroke="#7fb9ea" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/></g>';
    s += '<text class="t b-nom" x="' + m + '" y="92" font-size="27" text-anchor="middle"></text>';
    return s;
  }
  function regle(o) { // un thermomètre que l'on règle, et ce qui se passe à côté
    return '<rect width="800" height="500" fill="#bfe4f7"/>' + (o.vue === 'bocal' ? vueBocal(300, 470) : vueMare(300, 470)) + thermo(o.cfg, o.val);
  }

  /* ───────── le cycle de l'eau ───────── */
  function cycle(o) {
    var s = ciel('soleil') + '<g class="c-soleil">' + soleil(104, 92, 44, true) + '</g>';
    s += '<path d="M300 500 470 380l60-70 70-120q14-22 28 0l60 96 112 70V500Z" fill="#8fbf7a"/><path d="M574 232l26-42q14-22 28 0l24 40-22-12-14 18-16-20Z" fill="#fff"/><path d="M470 380l60-70 30 60-30 40 60 90H300Z" fill="#7cb36a" opacity=".6"/>';
    s += '<path d="M0 372q50-14 100 0t100 0 100 0 110 4l30 124H0Z" fill="#3f8fe0"/><path d="M30 410q20-10 40 0t40 0M180 440q20-10 40 0t40 0M90 470q20-10 40 0t40 0M250 398q20-10 40 0t40 0" fill="none" stroke="#bfe4f7" stroke-width="4" stroke-linecap="round" opacity=".8"/>';
    s += '<path class="c-lit" d="M622 250q-30 40 0 66t-44 60-70 40-96 34" fill="none" stroke="#6da35c" stroke-width="16" stroke-linecap="round"/><path class="c-riviere" pathLength="100" d="M622 250q-30 40 0 66t-44 60-70 40-96 34" fill="none" stroke="#4f9be8" stroke-width="10" stroke-linecap="round"/>';
    s += '<g><rect x="690" y="384" width="54" height="40" fill="#fff3dc"/><path d="M682 388l35-28 35 28Z" fill="#e8674a"/><rect x="710" y="402" width="14" height="22" fill="#9a6a44"/></g>' +
      [[520, 440], [560, 462], [640, 436], [470, 470], [760, 452]].map(function (p) { return '<g class="c-fleur"><path d="M' + p[0] + ' ' + p[1] + 'v-16" stroke="#3f8a3f" stroke-width="3"/><circle cx="' + p[0] + '" cy="' + (p[1] - 18) + '" r="7" fill="#ff9ec4"/><circle cx="' + p[0] + '" cy="' + (p[1] - 18) + '" r="3" fill="#ffd447"/></g>'; }).join('');
    s += '<g class="c-vapeur" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round">' + [110, 170, 230, 290].map(function (x, i) { return '<path class="monte" style="--i:' + i + '" d="M' + x + ' 350q-12-14 0-28t0-28 0-28"/>'; }).join('') + '</g>';
    s += '<g class="c-pluie">' + [560, 590, 620, 650, 680].map(function (x, i) { return '<path class="tombe" style="--i:' + i + '" d="M' + x + ' 150l-5 22M' + (x + 8) + ' 200l-5 22" stroke="#2f77cf" stroke-width="5" stroke-linecap="round"/>'; }).join('') + '</g>';
    s += '<g class="c-nuage"><g class="c-corps">' + nuage(0, 0, 2.3, 'currentColor') + '</g></g>';
    if (o.mots) s += '<g class="c-mots">' +
      '<g class="c-mot" data-m="evaporation"><path d="M56 348V250m-14 16 14-18 14 18" fill="none" stroke="#e8483a" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"/><text class="t fond" x="78" y="238" font-size="25">évaporation</text></g>' +
      '<g class="c-mot" data-m="condensation"><text class="t fond" x="230" y="46" font-size="25" text-anchor="middle">condensation</text></g>' +
      '<g class="c-mot" data-m="precipitations"><text class="t fond" x="780" y="178" font-size="25" text-anchor="end">précipitations</text></g>' +
      '<g class="c-mot" data-m="ruissellement"><path d="M560 392l-66 30m18-20-20 21 28 5" fill="none" stroke="#e8483a" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"/><text class="t fond" x="440" y="372" font-size="25" text-anchor="middle">ruissellement</text></g></g>';
    if (o.fleches) s += '<g fill="none" stroke="#e8483a" stroke-width="8" stroke-linecap="round" stroke-linejoin="round"><path d="M70 350V200m-16 18 16-20 16 20"/><path d="M250 60q90-40 190-10m-22-16 24 16-20 20"/><path d="M736 120v110m-16-18 16 20 16-20"/><path d="M560 392l-70 32m20-22-22 23 30 5"/></g>' +
      '<g class="num">' + [[70, 372, 1], [342, 22, 2], [736, 96, 3], [584, 384, 4]].map(function (p) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="17" fill="#e8483a"/><text x="' + p[0] + '" y="' + (p[1] + 8) + '" font-size="23" text-anchor="middle" fill="#fff" font-weight="800">' + p[2] + '</text>'; }).join('') + '</g>';
    return s;
  }

  /* ───────── les nuages ───────── */
  function solBas() { return '<path d="M0 460q200-24 400-6t400-10v56H0Z" fill="#6fc163"/><g><rect x="96" y="436" width="30" height="24" fill="#fff3dc"/><path d="M90 438l21-17 21 17Z" fill="#e8674a"/></g><g fill="#4fae5a"><circle cx="170" cy="438" r="13"/><circle cx="640" cy="434" r="15"/><circle cx="662" cy="440" r="11"/></g><path d="M170 448v12M646 446v14" stroke="#8a5a3c" stroke-width="4"/>'; }
  function cumulus(x, y, k) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')"><g fill="#fff"><circle cx="-50" cy="-8" r="34"/><circle cx="-10" cy="-40" r="46"/><circle cx="42" cy="-22" r="40"/><circle cx="84" cy="-2" r="26"/><rect x="-84" y="-10" width="194" height="34" rx="17"/></g><rect x="-76" y="12" width="178" height="12" rx="6" fill="#d5deea"/></g>'; }
  function cirrus(x, y, k) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')" fill="none" stroke="#fff" stroke-linecap="round"><path d="M-90 20q60-50 150-30 30 6 40-12" stroke-width="7"/><path d="M-70 40q70-40 140-20 26 6 44-6" stroke-width="5" opacity=".85"/><path d="M-100 0q50-36 110-28" stroke-width="4" opacity=".8"/><path d="M-30 56q50-22 100-10" stroke-width="4" opacity=".7"/></g>'; }
  function stratus(y, h) { return '<g fill="#b3bfcd"><rect x="-40" y="' + y + '" width="880" height="' + h + '" rx="' + h / 2 + '"/></g><g fill="#c9d3de"><rect x="-60" y="' + (y - h * .45) + '" width="520" height="' + h * .8 + '" rx="' + h * .4 + '"/><rect x="380" y="' + (y - h * .3) + '" width="520" height="' + h * .7 + '" rx="' + h * .35 + '"/></g><g fill="#9eabbb"><rect x="120" y="' + (y + h * .55) + '" width="560" height="' + h * .5 + '" rx="' + h * .25 + '"/></g>'; }
  function cumulonimbus(x, bas, haut, l) {
    var h = bas - haut, s = '<g transform="translate(' + x + ' 0)">';
    s += '<ellipse cx="0" cy="' + (haut + 26) + '" rx="' + l + '" ry="30" fill="#f4f6fa"/><path d="M' + (-l) + ' ' + (haut + 28) + 'q' + l + ' 40 ' + 2 * l + ' 0-' + l * .4 + ' 30-' + l * .62 + ' 44H' + (-l * .38) + 'q-' + l * .2 + '-14-' + l * .62 + '-44Z" fill="#e3e8f0"/>';
    s += '<g fill="#cbd3df"><circle cx="' + (-l * .2) + '" cy="' + (haut + h * .42) + '" r="' + l * .34 + '"/><circle cx="' + l * .22 + '" cy="' + (haut + h * .4) + '" r="' + l * .36 + '"/><circle cx="0" cy="' + (haut + h * .26) + '" r="' + l * .34 + '"/></g>';
    s += '<g fill="#8b97ab"><circle cx="' + (-l * .34) + '" cy="' + (haut + h * .7) + '" r="' + l * .34 + '"/><circle cx="' + l * .34 + '" cy="' + (haut + h * .7) + '" r="' + l * .36 + '"/><circle cx="0" cy="' + (haut + h * .62) + '" r="' + l * .38 + '"/></g>';
    s += '<rect x="' + (-l * .74) + '" y="' + (bas - h * .2) + '" width="' + l * 1.48 + '" height="' + h * .2 + '" rx="' + h * .1 + '" fill="#5d6980"/>';
    return s + '</g>';
  }
  function sceneNuage(o) {
    var g = o.type, s = ciel(g === 'stratus' ? 'nuages' : g === 'cumulonimbus' ? 'pluie' : 'soleil');
    if (g === 'cumulus') s += soleil(660, 90, 40, true) + cumulus(250, 170, 1.3) + cumulus(560, 260, .9) + cumulus(120, 320, .6);
    if (g === 'cirrus') s += soleil(660, 300, 40, true) + cirrus(220, 90, 1.5) + cirrus(560, 150, 1.3) + cirrus(330, 220, .9);
    if (g === 'stratus') s += stratus(250, 110) + '<g opacity=".5">' + pluie(false) + '</g>';
    if (g === 'cumulonimbus') s += cumulonimbus(400, 330, 30, 250) + '<g class="eclair">' + eclair(420, 392, 1.5) + '</g>' + coupe(190, 330, 420, 170, pluie(true), .8) + '';
    return s + solBas();
  }
  function etages() { // qui flotte à quelle hauteur ?
    var s = ciel('soleil'), y = function (km) { return 456 - km * 41; }, i;
    for (i = 0; i <= 10; i += 2) s += '<path d="M64 ' + y(i) + 'h736" stroke="#fff" stroke-width="2" stroke-dasharray="6 8" opacity=".6"/><text class="t" x="56" y="' + (y(i) + 7) + '" font-size="20" text-anchor="end">' + i + ' km</text>';
    s += '<path d="M64 ' + y(10) + 'V460" stroke="' + ENCRE + '" stroke-width="3"/>';
    s += cirrus(250, y(9), .9) + '<text class="t fond" x="372" y="' + (y(9) + 6) + '" font-size="23">cirrus</text>';
    s += cumulus(230, y(1.8), .62) + '<text class="t fond" x="316" y="' + (y(1.8) - 6) + '" font-size="23">cumulus</text>';
    s += '<g transform="translate(96 ' + (y(.5) - 12) + ') scale(.36 .5)">' + stratus(0, 60) + '</g><text class="t fond" x="412" y="' + (y(.5) + 8) + '" font-size="23">stratus</text>';
    s += cumulonimbus(640, y(1), y(10.2), 130) + '<text class="t fond" x="640" y="' + (y(0) + 4) + '" font-size="23" text-anchor="middle">cumulonimbus</text>';
    return s + '<path d="M0 462h800v38H0Z" fill="#6fc163"/>';
  }

  /* ───────── le vent ───────── */
  var CAP = { O: 0, N: 90, E: 180, S: 270 };
  function rose(lettres) {
    var s = '<rect width="800" height="500" fill="#bfe4f7"/><circle cx="400" cy="250" r="168" fill="#fff" stroke="' + ENCRE + '" stroke-width="5"/><circle cx="400" cy="250" r="140" fill="none" stroke="#c9d6e4" stroke-width="3" stroke-dasharray="3 9"/>';
    for (var i = 0; i < 4; i++) s += '<g transform="rotate(' + (45 + i * 90) + ' 400 250)"><path d="M400 150l16 100h-32Z" fill="#c9d6e4"/></g>';
    for (i = 0; i < 4; i++) s += '<g transform="rotate(' + i * 90 + ' 400 250)"><path d="M400 96l26 154h-26Z" fill="' + (i ? '#3f78c4' : '#e8483a') + '"/><path d="M400 96l-26 154h26Z" fill="' + (i ? '#7fb0ea' : '#ff8a7a') + '"/></g>';
    s += '<circle cx="400" cy="250" r="12" fill="#ffd447" stroke="' + ENCRE + '" stroke-width="4"/>';
    if (lettres) s += '<g class="t" font-size="34" text-anchor="middle"><text x="400" y="66">N</text><text x="400" y="458">S</text><text x="606" y="262">E</text><text x="194" y="262">O</text></g>';
    return s;
  }
  function girouette(o) { // vue du dessus : la flèche pointe vers l'endroit d'où vient le vent
    var a = CAP[o.de], s = ciel('vent') + '<g transform="rotate(' + a + ' 400 250)">' + souffle(1, -150, 650, 12, false) + '</g>';
    s += '<circle cx="400" cy="250" r="178" fill="#fff" fill-opacity=".85" stroke="' + ENCRE + '" stroke-width="5"/><path d="M400 100v300M250 250h300" stroke="' + ENCRE + '" stroke-width="5" stroke-linecap="round"/>';
    s += '<g class="t" font-size="38" text-anchor="middle"><text x="400" y="62" fill="#e8483a">N</text><text x="400" y="468">S</text><text x="606" y="263">E</text><text x="194" y="263">O</text></g>';
    s += '<g transform="rotate(' + a + ' 400 250)"><g class="vire" style="transform-origin:400px 250px"><path d="M286 250h214" stroke="' + ENCRE + '" stroke-width="12" stroke-linecap="round"/><path d="M262 250l52-30v60Z" fill="#e8483a" stroke="' + ENCRE + '" stroke-width="5" stroke-linejoin="round"/><path d="M470 250l30-38h44l-22 38 22 38h-44Z" fill="#ffd447" stroke="' + ENCRE + '" stroke-width="5" stroke-linejoin="round"/></g></g>';
    return s + '<circle cx="400" cy="250" r="13" fill="#ffd447" stroke="' + ENCRE + '" stroke-width="5"/>';
  }

  /* ───────── mesurer la pluie, tracer la semaine ───────── */
  var JOURS = ['lun.', 'mar.', 'mer.', 'jeu.', 'ven.', 'sam.', 'dim.'];
  function pluvio(o) {
    var s = ciel('pluie') + nuage(170, 110, 2.4, '#7f93ad') + '' + coupe(30, 130, 270, 320, pluie(false)) + '<path d="M0 452q400-22 800 0v48H0Z" fill="#6fc163"/>';
    var y = function (mm) { return 420 - mm * 11; };
    s += '<path d="M430 452v-20M510 452v-20" stroke="#7b8794" stroke-width="8"/><rect x="422" y="70" width="96" height="364" rx="10" fill="#eef8ff" fill-opacity=".85" stroke="' + ENCRE + '" stroke-width="5"/>' +
      '<rect x="426" y="' + y(o.mm) + '" width="88" height="' + (430 - y(o.mm)) + '" rx="6" fill="#4f9be8"/><path d="M426 ' + y(o.mm) + 'h88" stroke="#bfe4f7" stroke-width="4"/>' +
      '<path d="M398 40h144l-26 34h-92Z" fill="#dfeaf5" stroke="' + ENCRE + '" stroke-width="5" stroke-linejoin="round"/>';
    for (var i = 0; i <= 30; i++) { var g = i % 5 === 0; s += '<path d="M518 ' + y(i) + 'h' + (g ? 24 : 12) + '" stroke="' + ENCRE + '" stroke-width="' + (g ? 3.5 : 2) + '" stroke-linecap="round"/>'; if (g) s += '<text class="t" x="552" y="' + (y(i) + 8) + '" font-size="24">' + i + '</text>'; }
    return s + '<text class="t" x="552" y="72" font-size="24">mm</text>';
  }
  function barres(o) {
    var s = '<rect width="800" height="500" fill="#fdf6e3"/><text class="t" x="400" y="40" font-size="26" text-anchor="middle">' + o.titre + '</text>', y = function (v) { return 430 - v * 340 / o.max; }, i;
    for (i = 0; i <= o.max; i += o.pas) { var g = i % o.chiffre === 0; s += '<path d="M96 ' + y(i) + 'h674" stroke="' + (i ? '#d9cfb4' : ENCRE) + '" stroke-width="' + (i ? (g ? 2.5 : 1.5) : 4) + '"/>'; if (g) s += '<text class="t" x="84" y="' + (y(i) + 8) + '" font-size="23" text-anchor="end">' + i + '</text>'; }
    s += '<path d="M96 ' + y(o.max) + 'V430" stroke="' + ENCRE + '" stroke-width="4"/><text class="t" x="24" y="' + (y(o.max) - 14) + '" font-size="21">' + o.unite + '</text>';
    o.valeurs.forEach(function (v, k) { var x = 118 + k * 94; if (v) s += '<rect x="' + x + '" y="' + y(v) + '" width="58" height="' + (430 - y(v)) + '" rx="5" fill="#4f9be8" stroke="' + ENCRE + '" stroke-width="3"/>'; s += '<text class="t" x="' + (x + 29) + '" y="464" font-size="23" text-anchor="middle">' + JOURS[k] + '</text>'; });
    return s;
  }
  function courbe(o) {
    var s = '<rect width="800" height="500" fill="#fdf6e3"/><text class="t" x="400" y="40" font-size="26" text-anchor="middle">' + o.titre + '</text>', y = function (v) { return 420 - (v - o.min) * 350 / (o.max - o.min); }, i, pts = '';
    s += '<rect x="96" y="' + y(0) + '" width="674" height="' + (420 - y(0)) + '" fill="#d9ecff"/>';
    for (i = o.min; i <= o.max; i += o.pas) { var g = i % o.chiffre === 0; s += '<path d="M96 ' + y(i) + 'h674" stroke="' + (i === 0 ? '#2f77cf' : '#d9cfb4') + '" stroke-width="' + (i === 0 ? 4 : g ? 2.5 : 1.5) + '"/>'; if (g) s += '<text class="t' + (i === 0 ? ' zero' : '') + '" x="84" y="' + (y(i) + 8) + '" font-size="23" text-anchor="end">' + String(i).replace('-', '−') + '</text>'; }
    s += '<path d="M96 ' + y(o.max) + 'V420" stroke="' + ENCRE + '" stroke-width="4"/><text class="t" x="24" y="' + (y(o.max) - 14) + '" font-size="21">' + o.unite + '</text>';
    o.valeurs.forEach(function (v, k) { var x = 147 + k * 94; pts += (k ? 'L' : 'M') + x + ' ' + r1(y(v)); s += '<path d="M' + x + ' ' + y(o.min) + 'V' + y(o.max) + '" stroke="#e6dcc2" stroke-width="1.5"/><text class="t" x="' + x + '" y="462" font-size="23" text-anchor="middle">' + JOURS[k] + '</text>'; });
    s += '<path d="' + pts + '" fill="none" stroke="#e8483a" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>';
    o.valeurs.forEach(function (v, k) { s += '<circle cx="' + (147 + k * 94) + '" cy="' + r1(y(v)) + '" r="9" fill="#fff" stroke="#e8483a" stroke-width="5"/>'; });
    return s;
  }

  /* ───────── l'île aux Nuages ───────── */
  var ZONES = { N: { x: 400, y: 118, nom: 'Nord' }, S: { x: 400, y: 384, nom: 'Sud' }, O: { x: 196, y: 252, nom: 'Ouest' }, E: { x: 604, y: 252, nom: 'Est' } };
  function ile(o) {
    var s = '<rect width="800" height="500" fill="#62b4ea"/><path d="M40 90q30-14 60 0M660 440q30-14 60 0M690 70q24-12 48 0M60 420q24-12 48 0" fill="none" stroke="#bfe4f7" stroke-width="5" stroke-linecap="round"/>' +
      '<path d="M130 150Q240 20 400 34T668 140q76 110 2 226T404 480Q232 492 126 372T130 150Z" fill="#f3e3a8"/><path d="M146 160Q250 42 400 54t252 98q66 100 0 204T404 462Q240 472 142 362T146 160Z" fill="#9fdb85"/>' +
      '<path d="M400 54V462M106 258h588" stroke="#fff" stroke-width="4" stroke-dasharray="4 12" stroke-linecap="round" opacity=".8" transform="rotate(45 400 258)"/>' +
      '<g transform="translate(730 60)"><circle r="30" fill="#fff" stroke="' + ENCRE + '" stroke-width="3"/><path d="M0-24l8 24H-8Z" fill="#e8483a"/><path d="M0 24l8-24H-8Z" fill="#3f78c4"/><text class="t" x="0" y="-36" font-size="20" text-anchor="middle">N</text></g>';
    Object.keys(ZONES).forEach(function (k) {
      var z = ZONES[k], m = (o.meteo || {})[k];
      s += '<text class="t fond" x="' + z.x + '" y="' + (z.y - 58) + '" font-size="22" text-anchor="middle">' + z.nom + '</text>';
      if (m) s += '<circle cx="' + z.x + '" cy="' + (z.y - 6) + '" r="46" fill="#bfe4f7" stroke="#fff" stroke-width="4"/><svg x="' + (z.x - 40) + '" y="' + (z.y - 46) + '" width="80" height="80" viewBox="0 0 100 100">' + PICTOS[m.p]() + '</svg>' +
        (m.temp != null ? '<text class="t fond gros" x="' + z.x + '" y="' + (z.y + 66) + '" font-size="27" text-anchor="middle">' + String(m.temp).replace('-', '−') + ' °C</text>' : '');
    });
    return s;
  }

  /* ───────── l'orage ───────── */
  function orage() {
    return ciel('orage') + nuage(160, 70, 2.8, '#4a5673') + nuage(420, 50, 3.4, '#3b4663') + nuage(680, 80, 2.8, '#4a5673') +
      '<g class="o-eclair">' + eclair(330, 220, 3) + '</g>' +
      '<path d="M0 370Q200 320 420 360T800 340V500H0Z" fill="#3f7a4c"/><path d="M0 410Q220 384 430 404T800 392V500H0Z" fill="#356b42"/>' +
      '<g><rect x="560" y="320" width="110" height="80" fill="#c9bfa6"/><path d="M546 326 615 270l69 56Z" fill="#a8473a"/><rect x="603" y="356" width="24" height="44" fill="#6b4a3a"/><rect x="572" y="340" width="22" height="22" fill="#ffe27a"/><rect x="636" y="340" width="22" height="22" fill="#ffe27a"/></g>' +
      '<g><rect x="150" y="320" width="18" height="86" rx="5" fill="#5e4030"/><circle cx="159" cy="280" r="54" fill="#2f6b42"/><circle cx="120" cy="312" r="36" fill="#2f6b42"/><circle cx="198" cy="312" r="36" fill="#2f6b42"/></g>' +
      '<g opacity=".7">' + pluie(true) + '</g><rect class="o-flash" width="800" height="500" fill="#fff"/>' +
      '<text class="o-boum" x="400" y="250" font-size="84" text-anchor="middle" font-weight="800" fill="#ffd447" stroke="' + ENCRE + '" stroke-width="5" paint-order="stroke">BRROUM !</text>';
  }

  /* ───────── l'arc-en-ciel à colorier ───────── */
  function arcScene() {
    return '<rect class="a-ciel" width="800" height="500" fill="#8fa5bf"/><g class="a-soleil">' + soleil(668, 92, 50, true) + '</g>' +
      '<g class="a-arc">' + arc(400, 420, 310, 30, 'bande') + '</g>' + nuage(170, 80, 2.2, '#8598ae') + '<g class="a-nuage">' + nuage(586, 136, 3, '#7d90a8') + '</g>' +
      '<path d="M0 404Q220 372 430 396T800 384V500H0Z" fill="#6fc163"/>' + coupe(0, 0, 430, 500, pluie(false), .7) + '' + louSvg(['imper', 'bottes'], 610, 318, 130, 170);
  }

  /* ───────── deux fenêtres côte à côte (pour ranger) ───────── */
  function deux(o) {
    function cadre(x, sc) { return '<svg x="' + x + '" y="34" width="360" height="225" viewBox="0 0 800 500" preserveAspectRatio="xMidYMid slice">' + paysage(sc) + '</svg><rect x="' + x + '" y="34" width="360" height="225" rx="18" fill="none" stroke="#fff" stroke-width="10"/>'; }
    return '<rect width="800" height="500" fill="#bfe4f7"/>' + cadre(30, o.a) + cadre(410, o.b);
  }
  function image(o) { return '<rect width="800" height="500" fill="#bfe4f7"/><circle cx="400" cy="250" r="200" fill="#fff" opacity=".6"/><svg x="225" y="75" width="350" height="350" viewBox="0 0 100 100">' + PICTOS[o.p]() + '</svg>'; }
  function thermos(o) {
    var s = '<rect width="800" height="500" fill="#bfe4f7"/>';
    o.liste.forEach(function (e, i) { var x = o.liste.length === 2 ? 230 + i * 310 : 400; s += '<rect x="' + (x - 110) + '" y="16" width="250" height="474" rx="24" fill="#fdf6e3" stroke="#fff" stroke-width="6"/>' + thermo({ x: x - 20, haut: 100, bas: 400, min: o.min, max: o.max, trait: 1, chiffre: 5 }, e.val, e.nom); });
    return s;
  }
  function lecture(o) { // un seul thermomètre à lire, et la mare à côté
    return '<rect width="800" height="500" fill="#bfe4f7"/>' + vueMare(360, 410) + '<rect x="40" y="16" width="270" height="474" rx="24" fill="#fdf6e3" stroke="#fff" stroke-width="6"/>' + thermo({ x: 140, haut: 70, bas: 400, min: o.min, max: o.max, trait: 1, chiffre: 5 }, o.val);
  }

  var SCENES = { paysage: paysage, regle: regle, cycle: cycle, nuage: sceneNuage, etages: etages, rose: function (o) { return rose(o.lettres); }, girouette: girouette, pluvio: pluvio, barres: barres, courbe: courbe,
    ile: ile, orage: orage, arc: arcScene, deux: deux, image: image, thermos: thermos, lecture: lecture };
  function interieur(o) { return SCENES[o.t](o); }
  function scene(o, tranche) {
    var etat = o.t === 'lecture' ? ' data-etat="' + etatMare(o.val) + '"' : '';
    return '<svg class="dessin" viewBox="0 0 800 500" preserveAspectRatio="xMidYMid ' + (tranche ? 'slice' : 'meet') + '"' + etat + ' aria-hidden="true">' + interieur(o) + '</svg>';
  }

  var D = { scene: scene, interieur: interieur, picto: picto, habit: habit, lou: lou, louSvg: louSvg, thermoY: thermoY, thermoV: thermoV, couleurDe: couleurDe, etatMare: etatMare, etatEau: etatEau,
    NOM_ETAT: NOM_ETAT, ZONES: ZONES, PICTOS: PICTOS, HABITS: HABITS, SCENES: SCENES, JOURS: JOURS, soleil: soleil, nuage: nuage };
  if (typeof module !== 'undefined' && module.exports) module.exports = D; else window.Dessins = D;
})();
