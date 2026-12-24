// La ferme des quatre saisons : tous les dessins, en SVG tracé à la main (cases de 100 × 100, contour à l'encre brune).
//   Dessins.svg('vache')      → une illustration complète
//   Dessins.paysage()         → le panorama des quatre saisons de l'accueil
//   Dessins.collines('ete')   → la bande de collines au bas des missions
(function (racine) {
  'use strict';
  var K = '#3b2a20', N = ' stroke="none"';
  var BLANC = '#fffdf7', ROSE = '#f6a5b5', BRUN = '#b9763f', JAUNE = '#ffd23f', ORANGE = '#f58a1f', ROUGE = '#e5483b',
    VERT = '#58b24a', FONCE = '#2f8a3e', BLEU = '#56b7e6', LAINE = '#fbf3e2', BOIS = '#c98b52', BLE = '#f2c14e', TERRE = '#8a5a2b';

  function el(x, y, rx, ry, f, a) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + rx + '" ry="' + ry + '" fill="' + f + '"' + (a || '') + '/>'; }
  function ci(x, y, r, f, a) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (a || '') + '/>'; }
  function pa(d, f, a) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (a || '') + '/>'; }
  function li(d, a) { return '<path d="' + d + '" fill="none"' + (a || '') + '/>'; }
  function re(x, y, w, h, f, r, a) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + (r || 0) + '" fill="' + f + '"' + (a || '') + '/>'; }
  function tr(c, a) { return ' stroke="' + c + '"' + (a ? ' stroke-width="' + a + '"' : ''); }
  function rot(a, x, y) { return ' transform="rotate(' + a + ' ' + x + ' ' + y + ')"'; }
  function oe(x, y, r) { r = r || 2.6; return ci(x, y, r, K, N) + ci(x - r * 0.3, y - r * 0.35, r * 0.36, '#fff', N); }
  function tete(x, y, s, dedans) { return '<g class="tete"><g' + (s ? ' transform="translate(' + x + ' ' + y + ') scale(' + s + ') translate(' + -x + ' ' + -y + ')"' : '') + '>' + dedans + '</g></g>'; }
  function petit(dedans) { return '<g transform="translate(15 30) scale(.7)">' + dedans + '</g>' + li('M8 97h84', tr('#7fbf4d', 3)); }
  function pattes(xs, y, h, f, w) { return xs.map(function (x) { return re(x, y, w || 7, h, f, 3); }).join(''); }

  /* ───────── les animaux ───────── */
  function vache(b) {
    var c = b ? '#d9a066' : BLANC;
    return pattes([31, 43, 62, 73], 60, 28, c) + (b ? '' : el(60, 73, 8, 6, ROSE)) + li('M85 46q9 6 5 22') + ci(90, 70, 3, K)
      + el(57, 52, 30, 19, c) + (b ? pa('M52 38q10-4 14 3q-2 8-10 7q-7-2-4-10z', '#f3dcc0', N) : pa('M52 36q12-5 17 4q-1 11-12 9q-9-2-5-13zM74 50q8-2 9 6q-3 8-9 4z', K, N))
      + tete(24, 42, b ? 1.12 : 0, (b ? '' : pa('M17 32q-8-5-4-13q5 4 9 9z', '#f3e2b3') + pa('M31 32q8-5 4-13q-5 4-9 9z', '#f3e2b3'))
        + el(9, 37, 7, 4, c, rot(-20, 9, 37)) + el(39, 37, 7, 4, c, rot(20, 39, 37)) + el(24, 42, 13, 13, c) + (b ? '' : el(31, 38, 5, 6, K, N))
        + el(24, 51, 10, 7, ROSE) + ci(20, 51, 1.4, K, N) + ci(28, 51, 1.4, K, N) + oe(18, 40) + oe(30, 40));
  }
  function cochon(b) {
    var c = b ? '#ffc6d0' : ROSE;
    return pattes([34, 46, 64, 75], 68, 20, c, 8) + li('M86 50q9-5 7 3q-7 2-2 7') + el(57, 56, 30, 22, c)
      + tete(26, 50, b ? 1.1 : 0, pa('M11 42l1-15l13 8z', c) + pa('M41 42l-1-15l-13 8z', c) + ci(26, 50, 17, c)
        + el(26, 57, 9, 7, '#ee8fa3') + ci(23, 57, 1.5, K, N) + ci(29, 57, 1.5, K, N) + oe(19, 46) + oe(33, 46));
  }
  function mouton(b) {
    var f = '#e8c9a0', l = b ? '#ffffff' : LAINE;
    return pattes([37, 47, 63, 72], 64, 26, '#5a463a', 6)
      + [[36, 50, 12], [48, 40, 13], [64, 39, 13], [78, 50, 12], [72, 62, 12], [56, 66, 12], [42, 62, 11]].map(function (p) { return ci(p[0], p[1], p[2], l); }).join('') + el(57, 52, 24, 15, l, N)
      + tete(22, 46, b ? 1.1 : 0, el(9, 44, 6, 3.5, f, rot(-15, 9, 44)) + el(35, 44, 6, 3.5, f, rot(15, 35, 44)) + el(22, 47, 10, 12, f) + ci(22, 35, 7, l) + ci(16, 37, 4.5, l) + ci(28, 37, 4.5, l) + ci(22, 36, 5, l, N)
        + oe(18, 46) + oe(26, 46) + li('M20 54q2 2 4 0'));
  }
  function cheval(b) {
    var c = b ? '#d9a066' : BRUN, m = '#5a3a22';
    return pa('M83 44q13 4 9 32q-9-8-11-24z', m) + pattes([37, 47, 66, 75], 58, b ? 36 : 32, c, 6) + pattes([36.5, 46.5, 65.5, 74.5], b ? 90 : 86, 5, m, 7)
      + el(59, 50, 27, 16, c) + pa('M36 50L27 26l16-8l12 24z', c) + li('M36 50L55 42', tr(c, 3))
      + tete(26, 24, b ? 1.08 : 0, pa('M34 14l2-9l6 8z', c) + el(24, 27, 14, 9, c, rot(24, 24, 27)) + pa('M36 12q10 6 15 28l-7 2q-3-16-12-22z', m) + oe(30, 23) + ci(14, 28, 1.4, K, N) + li('M13 33q3 2 6 0'));
  }
  function poule(c, a) {
    c = c || '#e0954a'; a = a || '#bd6b2b';
    return li('M50 76v13M45 90h9M60 76v13M55 90h9', tr(ORANGE, 3)) + pa('M72 50q14-18 15-4q5-2 2 8q-7 8-17 5z', a) + el(54, 58, 24, 20, c) + pa('M50 56q12-7 19 3q-6 11-19 5z', a)
      + '<g class="tete">' + pa('M25 28q0-9 5-3q1-9 6-2q5-5 5 5z', ROUGE) + ci(32, 38, 11, c) + pa('M22 37l-9 3l9 4z', ORANGE) + el(25, 47, 3, 4.5, ROUGE) + oe(29, 36) + '</g>';
  }
  function poussin() {
    return li('M50 84v8M45 93h9M62 84v8M57 93h9', tr(ORANGE, 3)) + ci(56, 68, 19, JAUNE) + pa('M56 66q10-4 13 5q-6 7-13 2z', '#f2b21c')
      + '<g class="tete">' + li('M40 32q-2-7 3-8M44 32q2-6 6-5') + ci(42, 48, 15, JAUNE) + pa('M29 48l-8 3l8 3z', ORANGE) + oe(37, 45) + '</g>';
  }
  function canard(b) {
    var c = b ? JAUNE : BLANC, a = b ? '#f2b21c' : '#e6dfd0';
    return pa('M48 76v7l-8 6h15l-7-6M62 76v7l-8 6h15l-7-6', ORANGE) + pa('M80 54l11-9l-2 13z', c) + el(56, 60, 27, 17, c) + pa('M50 58q14-6 22 4q-8 10-22 4z', a)
      + '<g class="tete">' + pa('M27 40h14v16h-14z', c, N) + li('M27 42v12M41 42v8') + ci(31, 33, 12, c) + el(17, 37, 9, 4, ORANGE) + oe(28, 31) + '</g>';
  }
  function chevre(b) {
    var c = b ? '#f4ebdb' : '#e3d3b8';
    return pattes([35, 44, 66, 74], 60, 30, c, 6) + pa('M82 44q8-8 9 0q-3 5-8 5z', c) + el(58, 52, 26, 15, c) + (b ? '' : el(64, 67, 6, 4, ROSE))
      + tete(26, 40, b ? 1.1 : 0, (b ? '' : pa('M21 30q-2-16 9-20q-1 10 0 19z', '#b9b3a8') + pa('M31 30q2-14 12-15q-4 8-5 17z', '#b9b3a8'))
        + el(10, 40, 8, 4, c, rot(12, 10, 40)) + el(42, 40, 8, 4, c, rot(-12, 42, 40)) + pa('M15 36q0-8 11-8q11 0 11 8q0 14-11 20q-11-6-11-20z', c)
        + (b ? '' : pa('M22 55q2 11 4 12q3-3 4-12z', '#8d7b6b')) + oe(20, 40) + oe(32, 40) + el(26, 50, 3, 2, '#c98b8b', N));
  }
  function lapin(b) {
    var c = b ? '#e6dccb' : '#c9b49c';
    return ci(82, 72, 7, BLANC) + el(58, 66, 24, 21, c) + el(44, 86, 10, 5, c) + el(68, 86, 12, 5, c)
      + tete(34, 48, b ? 1.1 : 0, el(28, 22, 6, 16, c, rot(-8, 28, 22)) + el(42, 22, 6, 16, c, rot(10, 42, 22)) + el(28, 23, 2.5, 10, ROSE, N + rot(-8, 28, 22)) + el(42, 23, 2.5, 10, ROSE, N + rot(10, 42, 22))
        + ci(34, 48, 15, c) + oe(28, 45) + oe(40, 45) + el(34, 52, 2.6, 2, '#e77a92', N) + li('M34 54v3M30 59q4 3 8 0'));
  }
  function abeille() {
    return el(44, 32, 11, 17, '#dff3ff', rot(-28, 44, 32)) + el(62, 30, 11, 17, '#dff3ff', rot(18, 62, 30)) + pa('M76 56l12 2l-12 4z', K) + el(54, 56, 24, 17, JAUNE)
      + pa('M46 40q-5 16 0 32h8q-5-16 0-32zM62 41q-4 15 0 30h7q-3-15-1-28z', K, N) + li('M20 44q-4-10-10-10M26 42q0-10-4-14') + ci(26, 54, 11, '#5a463a') + ci(22, 52, 3.4, '#fff', N) + ci(21.5, 52.5, 1.6, K, N) + li('M20 60q3 2 6 0', tr('#fff', 1.6));
  }
  function chien() {
    var c = '#c98b52';
    return pattes([36, 46, 66, 75], 62, 26, c, 7) + pa('M82 50q8-14 12-18q2 12-6 22z', c) + el(58, 56, 26, 15, c)
      + tete(28, 42, 0, ci(28, 42, 15, c) + el(14, 44, 5.5, 11, '#7a4a25', rot(12, 14, 44)) + el(42, 44, 5.5, 11, '#7a4a25', rot(-12, 42, 44)) + el(28, 50, 9, 7, '#f3dcc0') + el(28, 46, 3.2, 2.4, K, N) + pa('M25 53q3 7 6 0z', '#ee6b7d') + oe(22, 39) + oe(34, 39));
  }
  function renard() {
    return pattes([40, 49, 66, 74], 62, 26, '#5a3a22', 6) + pa('M78 56q20-14 18 10q-8 8-20 0z', ORANGE) + pa('M90 55q7 4 6 11q-5 4-9 3z', BLANC) + el(60, 56, 24, 14, ORANGE)
      + tete(28, 44, 0, pa('M14 38l0-17l13 9z', ORANGE) + pa('M42 38l0-17l-13 9z', ORANGE) + pa('M12 42q0-12 16-12q16 0 16 12q-4 16-16 20q-12-4-16-20z', ORANGE)
        + pa('M13 46q8 2 15 15q7-13 15-15q-4 15-15 15q-11 0-15-15z', BLANC, N) + el(28, 58, 3, 2.4, K, N) + oe(21, 41) + oe(35, 41));
  }
  function mulot() {
    var c = '#b08968';
    return li('M78 66q15 2 12 16') + el(58, 66, 23, 15, c) + el(48, 82, 6, 3, '#e8c9a0') + el(68, 82, 7, 3, '#e8c9a0')
      + '<g class="tete">' + ci(40, 48, 9, c) + ci(40, 48, 5, ROSE, N) + pa('M12 66q8-16 26-14q8 6 6 16q-8 8-20 6q-8-2-12-8z', c) + ci(12, 66, 2.6, '#e77a92', N) + oe(28, 60) + li('M16 68l-8 5M17 64l-9-2') + '</g>';
  }
  function chouette() {   // tête ronde, sans « oreilles » de plumes : c'est le hibou qui en a
    var c = '#c9a37f';
    return li('M8 88h84', tr(TERRE, 5)) + li('M42 88v-6M58 88v-6', tr(ORANGE, 3)) + el(26, 60, 8, 20, '#a8825e', rot(10, 26, 60)) + el(74, 60, 8, 20, '#a8825e', rot(-10, 74, 60)) + el(50, 56, 24, 30, c)
      + pa('M26 40q0-16 24-12q24-4 24 12q0 14-24 22q-24-8-24-22z', BLANC) + ci(40, 42, 6, K, N) + ci(60, 42, 6, K, N) + ci(38.4, 40.4, 2, '#fff', N) + ci(58.4, 40.4, 2, '#fff', N)
      + pa('M47 50l3 7l3-7z', ORANGE) + li('M42 70q2 3 4 0M54 70q2 3 4 0M48 77q2 3 4 0', tr('#8a6a48', 2));
  }
  function limace() {
    var c = '#e0a468';
    return li('M22 60l-8-17M31 58l-1-18') + ci(13, 41, 3.2, K) + ci(30, 38, 3.2, K) + pa('M10 82q-4-20 14-24q12 0 26-4q26-6 40 20q2 8-6 8z', c)
      + pa('M40 62q22-8 38 6', 'none', tr('#c07f43', 2.4)) + ci(52, 70, 2.2, '#c07f43', N) + ci(64, 72, 2.2, '#c07f43', N) + ci(74, 76, 2, '#c07f43', N) + ci(12.4, 40.2, 1.1, '#fff', N) + ci(29.4, 37.2, 1.1, '#fff', N) + li('M14 74q4 3 8 0') + li('M4 84h92', tr('#9fc3dd', 3));
  }
  function herisson() {
    return pa('M28 78q-6-34 26-40q34-2 36 32q0 8-8 8z', '#7a5a3c') + li('M38 46l-5-9M50 40l-2-10M62 39l3-10M74 44l7-8M84 54l8-4M46 54l-3-7M58 50l0-8M70 54l4-7M78 64l7-3M52 64l-2-6M64 64l2-6')
      + pa('M30 78q-14 0-22-7q10-15 26-12q4 10-4 19z', '#f3dcc0') + ci(8, 71, 3, K) + oe(22, 65) + el(40, 80, 6, 3, '#f3dcc0') + el(70, 80, 6, 3, '#f3dcc0');
  }
  function sauterelle() {
    var c = '#7cc44f';
    return li('M22 50q-2-20-12-26M26 50q4-18 0-28') + pa('M56 62l14-28l5 2l-11 28zM72 34l14 36l-5 2l-13-34z', c) + li('M36 64l-6 14M46 66l-2 12') + el(52, 60, 28, 8, c, rot(-6, 52, 60))
      + pa('M40 53q20-6 38 2', 'none') + ci(24, 57, 8, c) + oe(21, 55);
  }

  /* ───────── ce que donnent les animaux, ce qu'on fabrique ───────── */
  function lait() {
    return pa('M38 32V20h24v12q9 8 9 18v36q0 5-5 5H34q-5 0-5-5V50q0-10 9-18z', BLANC) + re(36, 11, 28, 10, BLEU, 3) + re(29, 54, 42, 20, BLEU, 0) + pa('M50 58q-5 6-5 9q0 4 5 4q5 0 5-4q0-3-5-9z', BLANC);
  }
  function oeuf() { return pa('M50 16q20 6 26 40q0 28-26 30q-26-2-26-30q6-34 26-40z', '#f7e3c4') + li('M36 40q3-10 9-14', tr('#fff', 4)); }
  function laine() {
    return li('M70 78q14 10 24-2', tr('#d9c9a3', 4)) + ci(48, 54, 30, '#f1e4c8') + li('M24 42q24-14 48 0M19 56q29-16 58 0M24 70q24-12 48 0M38 27q-14 27 2 54M58 27q14 27-2 54', tr('#d9c9a3', 2.4));
  }
  function miel() {
    return re(26, 36, 48, 50, '#f2a516', 12) + re(24, 22, 52, 14, BLANC, 5) + el(50, 62, 15, 11, '#fff3c4') + pa('M44 62h12M50 56v12', 'none', tr('#f2a516', 2.4))
      + pa('M30 36q2 14 7 14q4 0 4-8q2-2 4-6z', '#ffcf5a', N);
  }
  function fromage() {
    return pa('M10 62l58-30q20 6 22 30z', JAUNE) + pa('M10 62h80v20H10z', '#f7b733') + ci(30, 73, 4, '#e59a16', N) + ci(58, 70, 5, '#e59a16', N) + ci(78, 76, 3, '#e59a16', N) + el(56, 50, 5, 3, '#f7b733', N) + el(72, 54, 3, 2, '#f7b733', N);
  }
  function pain() {
    return el(50, 60, 40, 24, '#d9954a') + pa('M14 60q36-34 72 0q-36-18-72 0z', '#eab06a', N) + li('M30 50q5 9 0 18M46 46q5 12 0 24M62 46q5 12 0 24M76 52q4 8 0 14', tr('#8a4b2a', 2.6));
  }
  function farine() {
    return pa('M26 34q24 8 48 0l6 50q-30 9-60 0z', '#f3e7cf') + pa('M28 34q22-18 44 0q-22 9-44 0z', '#e6d5b3') + li('M34 30q16-8 32 0', tr(ROUGE, 3))
      + li('M50 78V56', tr('#c99a2e', 2.4)) + el(46, 62, 3, 5, BLE, rot(-25, 46, 62)) + el(54, 62, 3, 5, BLE, rot(25, 54, 62)) + el(46, 70, 3, 5, BLE, rot(-25, 46, 70)) + el(54, 70, 3, 5, BLE, rot(25, 54, 70)) + el(50, 53, 3, 5, BLE);
  }
  function beurre() {
    return el(50, 80, 44, 7, BLANC) + re(18, 46, 56, 30, '#ffe27a', 5) + pa('M74 50l14 6v18l-14 2z', '#f7cf52') + li('M30 46v30M44 46v30', tr('#f0c33c', 2));
  }
  function pull() {
    return pa('M30 24L8 40l8 16l12-8v38h44V48l12 8l8-16l-22-16q-10 10-20 0z', ROUGE) + li('M28 58h44M28 68h44', tr(BLANC, 3)) + li('M28 80h44', tr('#b3312a', 3));
  }
  function biberon() {
    return '<g transform="rotate(-18 50 55)">' + pa('M40 30q0-9 5-11q0-9 5-9q5 0 5 9q5 2 5 11z', '#f2b279') + re(35, 38, 30, 52, BLANC, 9) + pa('M36 58h28v24q0 7-7 7H43q-7 0-7-7z', '#fff6e0', N)
      + li('M36 58h28', tr('#d9c9a3', 2)) + re(33, 30, 34, 10, BLEU, 3) + li('M56 50h6M56 62h6M56 74h6', tr('#8d7b6b', 2)) + '</g>';
  }
  function os() {
    return '<g' + rot(-25, 50, 55) + '>' + ci(22, 46, 9, BLANC) + ci(22, 62, 9, BLANC) + ci(78, 46, 9, BLANC) + ci(78, 62, 9, BLANC) + re(22, 46, 56, 16, BLANC, 0) + re(24, 47.5, 52, 13, BLANC, 0, N) + '</g>';
  }
  function foin() {
    return li('M22 40l-6-10M40 38l-2-12M62 38l4-12M80 42l7-9', tr('#c99a2e', 3)) + re(14, 38, 72, 46, '#e8c35a', 9) + li('M24 50h14M48 46h18M30 62h20M58 60h18M22 74h16M46 74h24', tr('#c99a2e', 2.2)) + li('M34 38v46M66 38v46', tr(ROUGE, 3));
  }
  function grains() {
    var g = '', p = [[36, 52], [48, 46], [60, 50], [44, 56], [56, 58], [68, 56], [30, 58], [52, 52]];
    p.forEach(function (q, i) { g += el(q[0], q[1], 4, 2.6, '#c9902a', N + rot(i * 40, q[0], q[1])); });
    return pa('M18 60q32-36 64 0z', BLE) + g + pa('M10 60h80q-4 28-40 28q-36 0-40-28z', '#a56a3a') + li('M22 72q28 10 56 0', tr('#8a5330', 2.4));
  }
  function fleur() {
    var p = '';
    for (var i = 0; i < 6; i++) p += el(50, 20, 9, 12, '#ff9ec0', rot(i * 60, 50, 36));
    return li('M50 94V50', tr(FONCE, 5)) + pa('M50 78q-18-2-22-16q16-2 22 16z', VERT) + pa('M50 70q16-4 20-18q-16 0-20 18z', VERT) + p + ci(50, 36, 9, JAUNE);
  }
  function herbe() { return pa('M12 90q4-32 12-46q2 22 8 34q2-32 14-54q0 30 6 50q6-24 16-40q-4 24 0 40q6-14 16-24q-6 20-2 40z', VERT) + li('M6 90h88', tr(FONCE, 3)); }

  /* ───────── fruits, légumes, cultures ───────── */
  function feuille(x, y, a) { return pa('M0 0q10-10 20-3q-9 10-20 3z', VERT, ' transform="translate(' + x + ' ' + y + ') rotate(' + (a || 0) + ')"'); }
  function pomme() { return pa('M50 34q-24-12-30 12q-2 30 18 38q12 4 12 0q0 4 12 0q20-8 18-38q-6-24-30-12z', ROUGE) + li('M50 34q0-10 6-15') + feuille(56, 22, -8) + li('M30 48q2-8 8-10', tr('#ff9c8f', 4)); }
  function poire() { return pa('M50 22q-10 0-12 16q-18 14-14 34q4 16 26 16q22 0 26-16q4-20-14-34q-2-16-12-16z', '#c9d44a') + li('M50 22q0-8 5-12') + feuille(55, 14, -5) + li('M36 62q0-8 5-13', tr('#e6ee8a', 4)); }
  function cerise() { return li('M34 58q4-28 22-38M66 62q-2-24-10-42') + feuille(56, 22, 12) + ci(34, 72, 15, ROUGE) + ci(66, 76, 15, ROUGE) + li('M27 67q2-5 6-6M59 71q2-5 6-6', tr('#ff9c8f', 3.4)); }
  function fraise() {
    var g = '', p = [[38, 46], [50, 44], [62, 46], [32, 58], [44, 58], [56, 58], [68, 58], [40, 70], [52, 70], [62, 70], [50, 80]];
    p.forEach(function (q) { g += el(q[0], q[1], 1.6, 2.4, '#ffe27a', N); });
    return pa('M50 92q-30-18-30-46q0-14 30-14q30 0 30 14q0 28-30 46z', ROUGE) + g + pa('M50 34l-22 6l10-12l-4-10l12 6l4-10l4 10l12-6l-4 10l10 12z', VERT);
  }
  function carotte() {
    return pa('M50 36q-16-20-7-28q6 8 7 14q0-16 6-20q7 9 0 20q9-10 13-6q0 12-19 20z', VERT) + pa('M36 34q14-8 28 0q-2 38-14 60q-12-22-14-60z', ORANGE) + li('M40 46h8M52 56h8M42 66h7M50 76h5', tr('#c96a10', 2.2));
  }
  function salade() {
    return pa('M50 24q10-6 16 2q12-2 14 10q10 6 6 18q6 12-6 18q-2 12-14 12q-8 8-16 2q-8 6-16-2q-12 0-14-12q-12-6-6-18q-4-12 6-18q2-12 14-10q6-8 16-2z', '#7cc44f')
      + pa('M50 38q14-4 18 10q6 12-6 20q-12 8-24 0q-12-8-6-20q4-14 18-10z', '#a5d86a') + ci(50, 56, 9, '#cdea8f') + li('M50 47v18M42 56h16', tr('#8fc75a', 2));
  }
  function radis() {
    return pa('M50 46q-18-22-10-30q8 6 10 16q2-14 10-18q8 10-10 32z', VERT) + pa('M50 42q24 0 24 22q0 18-24 22q-24-4-24-22q0-22 24-22z', '#e84a7a') + pa('M31 76q19 12 38 0q-7 10-19 10q-12 0-19-10z', BLANC, N) + li('M50 86v10');
  }
  function poireau() {
    return pa('M40 54L22 14l18 12l10-20l10 20l18-12l-18 40z', VERT) + li('M50 6v44M40 26l6 26M60 26l-6 26', tr(FONCE, 2)) + re(40, 50, 20, 38, BLANC, 6) + li('M42 88l-4 8M48 88l-1 9M54 88l2 9M58 88l4 8', tr('#8d7b6b', 2));
  }
  function pdt() { return el(50, 58, 36, 25, '#d9b07a', rot(-10, 50, 58)) + ci(34, 54, 2.4, '#8a6a48', N) + ci(52, 46, 2.4, '#8a6a48', N) + ci(64, 62, 2.4, '#8a6a48', N) + ci(44, 70, 2.4, '#8a6a48', N) + li('M26 48q6-8 14-9', tr('#ecd0a6', 4)); }
  function tomate() { return el(50, 60, 33, 29, ROUGE) + pa('M50 34l-18 4l10 6l-4 12l12-10l12 10l-4-12l10-6z', VERT) + li('M50 34v-9', tr(FONCE, 4)) + li('M28 54q2-8 8-11', tr('#ff9c8f', 4)); }
  function melon() { return ci(50, 58, 33, '#e6dc8a') + li('M50 25q-20 33 0 66M50 25q20 33 0 66M32 32q-22 26 0 52M68 32q22 26 0 52', tr('#9bb04a', 2.6)) + li('M50 25q0-8 8-10', tr(FONCE, 4)); }
  function epi(x, y, c, s) {
    var g = li('M0 80V20', tr(c === BLE ? '#c99a2e' : FONCE, 3));
    for (var i = 0; i < 5; i++) g += el(-6, 18 + i * 9, 5, 7, c, rot(-22, -6, 18 + i * 9)) + el(6, 18 + i * 9, 5, 7, c, rot(22, 6, 18 + i * 9));
    g += el(0, 7, 4.6, 7, c) + li('M-8 12l-6-12M8 12l6-12M0 0v-8', tr(c === BLE ? '#c99a2e' : FONCE, 1.8));
    return '<g transform="translate(' + x + ' ' + y + ') scale(' + (s || 1) + ')">' + g + '</g>';
  }
  function ble() { return epi(50, 14, BLE, 1.02); }
  function moisson() { return '<g' + rot(-16, 50, 80) + '>' + epi(50, 12, BLE, 0.86) + '</g><g' + rot(16, 50, 80) + '>' + epi(50, 12, BLE, 0.86) + '</g>' + epi(50, 8, BLE, 0.9) + re(40, 70, 20, 8, ROUGE, 3) + li('M10 95h80', tr('#c99a2e', 3)); }
  function blevert() {
    return pa('M6 94q44-18 88 0z', TERRE) + li('M26 84q-2-22-8-30M26 84q2-26 10-34M50 82q-4-30-10-40M50 82q2-32 10-42M74 84q-2-24-8-32M74 84q4-24 10-30', tr(VERT, 5));
  }
  function semis() {
    return pa('M4 96q46-30 92 0z', TERRE) + li('M18 88q32-14 64 0M30 80q20-8 40 0', tr('#5e3c1a', 2.6)) + [[30, 30], [44, 22], [58, 30], [70, 24], [38, 46], [52, 42], [64, 48], [48, 60]].map(function (q, i) { return el(q[0], q[1], 3.4, 5, BLE, rot(i * 37, q[0], q[1])); }).join('')
      + li('M26 14q24-12 48 0', tr('#8d7b6b', 2)) ;
  }
  function labour() {
    return pa('M2 96q48-12 96 0z', TERRE) + li('M10 92q40-8 80 0', tr('#5e3c1a', 2.4)) + re(56, 22, 5, 14, '#5a463a', 2) + re(24, 46, 40, 22, ROUGE, 5) + pa('M46 46V26h26l4 20z', '#bfe6ff') + re(44, 22, 34, 6, ROUGE, 3)
      + ci(66, 72, 17, '#4a3a30') + ci(66, 72, 7, JAUNE) + ci(30, 78, 10, '#4a3a30') + ci(30, 78, 4, JAUNE);
  }
  function peche() { return ci(50, 58, 31, '#ffab5e') + el(62, 62, 14, 18, '#f0704a', N + ' opacity=".55"') + li('M50 28q-9 18 0 36') + li('M50 28q0-8 5-11') + feuille(54, 18, -4); }
  function raisin() {
    var g = '', r = [[29, 43, 57, 71], [36, 50, 64], [43, 57], [50]];
    r.forEach(function (l, j) { l.forEach(function (x) { g += ci(x, 42 + j * 14, 9, '#7a4bb0') + ci(x - 3, 39 + j * 14, 2, '#b89ae0', N); }); });
    return li('M50 34V16', tr(TERRE, 4)) + pa('M52 20q16-14 30-4q-10 16-30 4z', VERT) + g;
  }
  function citrouille() {
    return el(50, 62, 38, 27, ORANGE) + li('M50 36q-18 26 0 52M50 36q18 26 0 52M30 42q-16 20 0 40M70 42q16 20 0 40', tr('#c96a10', 2.6)) + pa('M46 36q-2-12 8-16l4 5q-6 3-4 11z', FONCE);
  }
  function chataigne() { return pa('M50 28q32 8 32 32q0 22-32 26q-32-4-32-26q0-24 32-32z', '#8a4b2a') + pa('M21 68q29 12 58 0q-5 17-29 18q-24-1-29-18z', '#d9b38a') + li('M50 28v-9') + li('M32 46q4-8 12-10', tr('#b97a4e', 4)); }
  function chou() {
    return ci(50, 58, 33, '#8fce7a') + pa('M20 70q-6-22 10-36q-2 26 14 44q-16 4-24-8zM80 70q6-22-10-36q2 26-14 44q16 4 24-8z', '#6fb55e') + li('M50 30q-4 28 0 56M50 46q-10-4-16-12M50 54q10-4 16-12M50 66q-10 0-18-6M50 70q10 0 18-6', tr('#5c9c4e', 2.2));
  }
  function asperge() {
    var g = '';
    [[30, 26], [45, 16], [60, 24]].forEach(function (q) {
      g += re(q[0], q[1] + 10, 11, 66 - q[1], '#9ccc65', 5) + pa('M' + q[0] + ' ' + (q[1] + 14) + 'q5.5-22 11 0z', '#6fa24a') + li('M' + (q[0] + 2) + ' ' + (q[1] + 30) + 'l4-5M' + (q[0] + 5) + ' ' + (q[1] + 44) + 'l4-5', tr('#6fa24a', 2));
    });
    return g + re(24, 66, 53, 10, ROUGE, 4);
  }
  function petitspois() { return pa('M8 58q42-40 84 0q-42 34-84 0z', FONCE) + pa('M16 58q34-26 68 0q-34 20-68 0z', '#3f9a4b', N) + ci(30, 58, 8.5, '#a5d86a') + ci(50, 57, 9.5, '#a5d86a') + ci(70, 58, 8.5, '#a5d86a') + li('M8 58q-4-8-2-14', tr(FONCE, 3)); }
  function mais() {
    return el(50, 50, 18, 38, JAUNE) + li('M38 30h24M34 42h32M33 54h34M34 66h32M42 14v60M50 12v64M58 14v60', tr('#e0a51a', 1.8))
      + pa('M50 92q-26-8-24-44q12 20 24 44z', VERT) + pa('M50 92q26-8 24-44q-12 20-24 44z', VERT);
  }
  function tournesol() {
    var p = '';
    for (var i = 0; i < 12; i++) p += el(50, 14, 6, 12, JAUNE, rot(i * 30, 50, 38));
    return li('M50 96V52', tr(FONCE, 5)) + pa('M50 82q-20 0-24-16q18-2 24 16z', VERT) + pa('M50 74q18-2 22-18q-18 0-22 18z', VERT) + p + ci(50, 38, 15, '#6b4423') + li('M43 34l14 8M43 42l14-8', tr('#4a2e15', 1.6));
  }
  function betterave() {
    return pa('M48 40q-22-10-26-30q16 2 24 20q-2-16 4-26q8 10 4 26q8-18 24-20q-4 20-26 30z', VERT) + pa('M28 44q22-12 44 0q-2 30-22 52q-20-22-22-52z', '#f3ead2') + li('M36 56h10M54 64h10M42 74h9', tr('#cdbf9a', 2.2));
  }
  function endive() { return pa('M50 12q22 28 16 62q-16 12-32 0q-6-34 16-62z', '#fbf3c4') + pa('M50 12q10 12 12 26q-12-8-24 0q2-14 12-26z', '#e8e27a', N) + li('M50 22v60M42 40q2 24 2 40M58 40q-2 24-2 40', tr('#d6cc8a', 2)) + li('M50 12q22 28 16 62q-16 12-32 0q-6-34 16-62z'); }
  function graine() { return pa('M8 92q42-20 84 0z', TERRE) + el(50, 54, 13, 19, '#b9763f', rot(20, 50, 54)) + li('M46 44q6 8 6 18', tr('#8a4b2a', 2.2)) + el(26, 74, 5, 7, '#b9763f', rot(-30, 26, 74)) + el(74, 72, 5, 7, '#b9763f', rot(40, 74, 72)); }
  function pousse() { return pa('M6 92q44-26 88 0z', TERRE) + li('M50 80V46', tr(VERT, 5)) + pa('M50 50q-22 2-26-18q20-2 26 18z', '#7cc44f') + pa('M50 46q20-2 24-22q-20 0-24 22z', '#7cc44f'); }

  /* ───────── les maisons des animaux ───────── */
  function poulailler() {
    return li('M26 78v16M74 78v16', tr(TERRE, 5)) + re(20, 38, 60, 42, BOIS, 3) + li('M20 52h60M20 66h60', tr('#a56a3a', 2)) + pa('M12 40l38-26l38 26z', ROUGE) + pa('M40 80V62q10-12 20 0v18z', '#4a3a30') + pa('M40 80L22 96h10l14-16z', '#e8c9a0') + ci(50, 30, 4, BLANC);
  }
  function etable() {
    return pa('M10 90V44l40-28l40 28v46z', ROUGE) + pa('M6 46l44-32l44 32', 'none', tr(K, 5)) + li('M8 46l42-30l42 30', tr(BLANC, 2)) + re(32, 54, 36, 36, '#8a4b2a', 0) + li('M32 54l36 36M68 54L32 90M50 54v36', tr(BLANC, 2.6)) + re(32, 54, 36, 36, 'none', 0, tr(BLANC, 3)) + ci(50, 36, 6, '#4a3a30');
  }
  function ruche() {
    return re(14, 84, 72, 8, BOIS, 3) + pa('M22 84q-2-58 28-60q30 2 28 60z', BLE) + li('M26 42q24-10 48 0M23 56q27-10 54 0M22 70q28-10 56 0', tr('#c99a2e', 2.4)) + el(50, 76, 7, 6, '#4a3a30')
      + '<g transform="translate(64 2) scale(.26)">' + abeille() + '</g>';
  }
  function niche() {
    return re(22, 46, 56, 44, '#e8c9a0', 3) + pa('M12 48l38-30l38 30z', BLEU) + pa('M38 90V68q12-14 24 0v22z', '#4a3a30') + '<g transform="translate(40 32) scale(.2)">' + os() + '</g>';
  }
  function mare() {
    return li('M16 60V30M24 62V36M84 58V34', tr(FONCE, 3)) + el(16, 30, 3.4, 8, TERRE) + el(84, 34, 3.4, 8, TERRE) + el(50, 68, 44, 22, '#7fd0f0') + li('M28 66q8-5 16 0M54 76q8-5 16 0', tr('#fff', 2.6))
      + pa('M62 60a10 6 0 1 0 10 6l-10-1z', '#58b24a');
  }

  /* ───────── les saisons ───────── */
  function soleil() {
    var r = '';
    for (var i = 0; i < 8; i++) r += li('M50 14v10', tr(ORANGE, 5) + rot(i * 45, 50, 50));
    return '<g class="rayons">' + r + '</g>' + ci(50, 50, 20, JAUNE);
  }
  function feuilleMorte() { return li('M50 94V70', tr(TERRE, 4)) + pa('M50 10q8 12 20 10q-4 12 10 20q-12 6-8 18q-12-2-22 14q-10-16-22-14q4-12-8-18q14-8 10-20q12 2 20-10z', ORANGE) + li('M50 26v44M50 46l-14-10M50 46l14-10M50 60l-12-6M50 60l12-6', tr('#c96a10', 2.2)); }
  function flocon() {
    var b = '';
    for (var i = 0; i < 6; i++) b += li('M50 50V12M50 22l-8-8M50 22l8-8M50 34l-6-6M50 34l6-6', tr('#3f9fd0', 4.4) + rot(i * 60, 50, 50));
    return ci(50, 50, 40, '#eaf6fd', N) + b;
  }
  function arbre(s) {
    var tronc = pa('M43 94q5-22 0-40h14q-5 18 0 40z', BOIS), h = [[34, 44, 17], [50, 30, 19], [66, 44, 17], [50, 50, 16]];
    function houppier(c) { return h.map(function (p) { return ci(p[0], p[1], p[2], c); }).join('') + el(50, 42, 22, 14, c, N); }
    function semis2(pts, f) { return pts.map(f).join(''); }
    var pts = [[32, 40], [46, 24], [58, 34], [68, 46], [44, 48], [56, 52], [38, 30]];
    if (s === 'printemps') return tronc + houppier('#bfe58a') + semis2(pts, function (p) { return ci(p[0], p[1], 4.4, '#ffb3cf', tr('#e77a9f', 1.4)) + ci(p[0], p[1], 1.5, JAUNE, N); }) + li('M8 94h84', tr('#7fbf4d', 3));
    if (s === 'ete') return '<g transform="translate(66 -2) scale(.34)">' + soleil() + '</g>' + tronc + houppier(VERT) + semis2(pts.slice(0, 5), function (p) { return ci(p[0], p[1], 3.6, '#b6dc5a', tr(FONCE, 1.4)); }) + li('M8 94h84', tr(FONCE, 3));
    if (s === 'automne') return tronc + houppier('#f0a03c') + semis2(pts.slice(0, 5), function (p) { return ci(p[0], p[1], 4.6, ROUGE, tr('#a12a22', 1.4)); })
      + pa('M14 66q5-5 9 0q-4 5-9 0zM80 72q5-5 9 0q-4 5-9 0zM24 86q5-5 9 0q-4 5-9 0zM72 88q5-5 9 0q-4 5-9 0z', ORANGE, tr('#c96a10', 1.4)) + li('M8 94h84', tr('#c98b3a', 3));
    return el(50, 94, 44, 5, '#fff', tr('#b9cfe0', 2)) + tronc + li('M50 56V26M50 44L32 28M50 40l18-14M40 35l-10 0M61 32l11 2M50 30l-8-12M50 30l8-10', tr(BOIS, 5)) + li('M50 56V26M50 44L32 28M50 40l18-14', tr(K, 0.01))
      + [[20, 20], [80, 16], [14, 52], [86, 50], [30, 70], [74, 72], [50, 10]].map(function (p) { return ci(p[0], p[1], 3, '#fff', tr('#9fc3dd', 1.4)); }).join('');
  }
  function bonhomme() {
    return li('M30 62L12 48M70 62l18-14', tr(TERRE, 3.4)) + ci(50, 70, 24, '#fff') + ci(50, 36, 16, '#fff') + re(38, 8, 24, 14, '#4a3a30', 2) + re(32, 20, 36, 5, '#4a3a30', 2) + pa('M50 38l-16 5l16 2z', ORANGE)
      + ci(44, 32, 2.2, K, N) + ci(57, 32, 2.2, K, N) + re(36, 48, 28, 7, ROUGE, 3) + pa('M58 50l6 18l-9 1l-2-16z', ROUGE) + ci(50, 66, 2.4, K, N) + ci(50, 78, 2.4, K, N);
  }

  /* ───────── les étapes : du grain au pain, du lait au fromage ───────── */
  function moulin() {
    var a = '';
    for (var i = 0; i < 4; i++) a += '<g' + rot(i * 90 + 20, 50, 38) + '>' + re(47, 2, 12, 30, '#fff6e0', 1) + li('M53 2v36M47 12h12M47 22h12', tr(TERRE, 1.8)) + '</g>';
    return pa('M32 92l8-52h20l8 52z', '#f3e7cf') + pa('M36 42l14-16l14 16z', ROUGE) + pa('M44 92V76q6-8 12 0v16z', '#8a4b2a') + re(45, 54, 10, 10, BLEU, 2) + '<g class="ailes">' + a + ci(50, 38, 4.4, TERRE) + '</g>';
  }
  function petrin() {
    return pa('M40 44q-8-14 2-18q8 6 6 18zM58 44q8-14-2-18q-8 6-6 18z', '#f2c9a0') + el(50, 52, 30, 14, '#f3dcc0') + pa('M10 52h80q-2 34-40 36q-38-2-40-36z', BLEU) + li('M20 66q30 12 60 0', tr('#3f9fd0', 2.4))
      + ci(20, 28, 2, '#e6d5b3', N) + ci(82, 30, 2, '#e6d5b3', N) + ci(74, 20, 1.6, '#e6d5b3', N) + ci(28, 18, 1.6, '#e6d5b3', N);
  }
  function pate() {
    return pa('M22 56q-2-34 28-36q30 2 28 36z', '#f3dcc0') + pa('M10 54h80q-2 34-40 36q-38-2-40-36z', BLEU) + ci(40, 40, 3, '#fff6e0', tr('#d9b98a', 1.6)) + ci(56, 34, 4, '#fff6e0', tr('#d9b98a', 1.6)) + ci(62, 46, 2.6, '#fff6e0', tr('#d9b98a', 1.6))
      + li('M50 14V4M46 8l4-5l4 5M30 20l-5-8M70 20l5-8', tr(ORANGE, 2.6));
  }
  function four() {
    return pa('M10 92V50q0-36 40-36q40 0 40 36v42z', '#c9623f') + li('M12 60h14M74 60h14M16 40h12M72 40h12M40 22h20M12 78h10M78 78h10', tr('#8f3f25', 2)) + pa('M28 92V62q0-20 22-20q22 0 22 20v30z', '#3b2a20')
      + pa('M36 92q-4-16 4-24q0 10 6 12q-2-14 6-22q0 12 8 18q2-6 2-10q8 10 2 26z', ORANGE, N) + pa('M44 92q-2-8 4-14q2 8 6 10q2-4 2-8q6 8 0 12z', JAUNE, N) + el(50, 88, 14, 6, '#d9954a');
  }
  function traite() {
    return el(50, 10, 26, 12, ROSE) + re(34, 16, 6, 12, ROSE, 3) + re(47, 18, 6, 12, ROSE, 3) + re(60, 16, 6, 12, ROSE, 3) + li('M50 34v8M37 32v6', tr('#bcd9ea', 3))
      + li('M24 50q26-22 52 0', tr('#6b7b88', 3)) + pa('M22 48h56l-7 42H29z', '#c3ced6') + el(50, 48, 28, 7, BLANC) + li('M27 64h46', tr('#8f9ba5', 2.4));
  }
  function creme() {
    return pa('M14 52h72q-2 34-36 36q-34-2-36-36z', '#f2a0a0') + el(50, 52, 36, 10, '#fff6d8') + li('M34 52q8-6 16 0q8 6 16 0', tr('#e6d5a0', 2.4)) + '<g' + rot(28, 70, 30) + '>' + re(67, 6, 6, 34, '#b9c4cc', 3) + el(70, 44, 9, 12, '#fff6d8') + '</g>';
  }
  function baratte() {
    return re(46, 4, 8, 34, BOIS, 3) + re(36, 2, 28, 7, BOIS, 3) + pa('M32 36h36l7 54H25z', BOIS) + li('M30 50h40M27 74h46', tr('#6b7b88', 4)) + re(30, 30, 40, 8, '#a56a3a', 3)
      + li('M16 22q-6 8 0 16M84 22q6 8 0 16', tr(ORANGE, 2.6));
  }
  function caille() {
    return li('M12 50H4M88 50h8', tr('#4f5c66', 5)) + pa('M16 44h68v26q0 20-34 20q-34 0-34-20z', '#6b7b88') + el(50, 44, 34, 9, BLANC) + re(32, 38, 12, 9, '#fff', 2) + re(50, 40, 13, 8, '#fff', 2) + re(40, 44, 11, 7, '#fff', 2)
      + li('M34 22q-4-6 0-12M50 24q-4-6 0-12M66 22q-4-6 0-12', tr('#b9c4cc', 2.6));
  }
  function moule() {
    var t = '';
    [[36, 46], [50, 46], [64, 46], [36, 58], [50, 58], [64, 58]].forEach(function (q) { t += ci(q[0], q[1], 2.6, '#b9c4cc', N); });
    return el(50, 30, 26, 8, BLANC) + pa('M24 30v36q0 8 26 8q26 0 26-8V30q0 8-26 8q-26 0-26-8z', '#eef3f6') + t + el(50, 28, 20, 5, '#fff6d8', N)
      + pa('M36 80q-3 5-3 7q0 3 3 3q3 0 3-3q0-2-3-7zM64 80q-3 5-3 7q0 3 3 3q3 0 3-3q0-2-3-7zM50 84q-3 5-3 7q0 3 3 3q3 0 3-3q0-2-3-7z', '#bfe6ff', tr('#3f9fd0', 1.6));
  }
  function sel() {
    return '<g' + rot(35, 62, 28) + '>' + re(52, 10, 20, 30, BLANC, 6) + re(52, 6, 20, 9, '#b9c4cc', 4) + '</g>' + [[40, 40], [34, 48], [46, 50], [28, 42], [38, 56]].map(function (q) { return ci(q[0], q[1], 1.8, '#fff', tr('#8f9ba5', 1.2)); }).join('')
      + pa('M12 74v10q0 8 36 8q36 0 36-8V74z', '#f7b733') + el(48, 74, 36, 10, JAUNE);
  }
  function cave() {
    function meule(x, y) { return pa('M' + (x - 12) + ' ' + y + 'v8q0 4 12 4q12 0 12-4v-8z', '#f7b733') + el(x, y, 12, 4, JAUNE); }
    return pa('M8 94V44q0-34 42-34q42 0 42 34v50z', '#8d7b6b') + pa('M16 94V46q0-28 34-28q34 0 34 28v48z', '#5a4a40', N) + meule(36, 38) + meule(64, 38) + re(18, 50, 64, 5, BOIS, 1) + meule(34, 64) + meule(62, 64) + re(18, 76, 64, 5, BOIS, 1);
  }
  function outils() {
    return '<g' + rot(-28, 50, 50) + '>' + re(47, 30, 6, 62, BOIS, 3) + li('M38 30h24M38 30V8M50 30V6M62 30V8', tr('#6b7b88', 4.4)) + '</g>'
      + '<g' + rot(32, 50, 50) + '>' + re(46, 34, 8, 54, '#b9c4cc', 3) + pa('M40 34q-4-18 6-22v12h8V12q10 4 6 22z', '#b9c4cc') + '</g>';
  }
  function paille() { return li('M8 92h84', tr('#c99a2e', 3)) + ci(50, 58, 33, BLE) + li('M50 58q8-2 8 6q0 10-12 8q-12-4-10-18q4-14 20-12q16 4 16 22q-4 18-24 18', tr('#c99a2e', 2.4)); }
  function etoile() { return pa('M50 8l12 27l30 3l-22 20l6 30l-26-15l-26 15l6-30L8 38l30-3z', JAUNE); }
  function cadenas() { return li('M34 46V32q0-16 16-16q16 0 16 16v14', tr(K, 6)) + re(24, 44, 52, 40, '#e6dcc8', 8) + ci(50, 62, 5, K, N) + li('M50 62v10', tr(K, 4)); }

  var DEF = {
    vache: function () { return vache(); }, veau: function () { return petit(vache(1)); }, cochon: function () { return cochon(); }, porcelet: function () { return petit(cochon(1)); },
    mouton: function () { return mouton(); }, agneau: function () { return petit(mouton(1)); }, cheval: function () { return cheval(); }, poulain: function () { return petit(cheval(1)); },
    poule: function () { return poule(); }, poussin: poussin, canard: function () { return canard(); }, caneton: function () { return petit(canard(1)); },
    chevre: function () { return chevre(); }, chevreau: function () { return petit(chevre(1)); }, lapin: function () { return lapin(); }, lapereau: function () { return petit(lapin(1)); },
    abeille: abeille, chien: chien, renard: renard, mulot: mulot, chouette: chouette, limace: limace, herisson: herisson, sauterelle: sauterelle,
    lait: lait, oeuf: oeuf, laine: laine, miel: miel, fromage: fromage, pain: pain, farine: farine, beurre: beurre, pull: pull, biberon: biberon, os: os, foin: foin, grains: grains, fleur: fleur, herbe: herbe,
    pomme: pomme, poire: poire, cerise: cerise, fraise: fraise, carotte: carotte, salade: salade, radis: radis, poireau: poireau, pdt: pdt, tomate: tomate, melon: melon, ble: ble, moisson: moisson, blevert: blevert,
    semis: semis, labour: labour, peche: peche, raisin: raisin, citrouille: citrouille, chataigne: chataigne, chou: chou, asperge: asperge, petitspois: petitspois, mais: mais, tournesol: tournesol, betterave: betterave,
    endive: endive, graine: graine, pousse: pousse, poulailler: poulailler, etable: etable, ruche: ruche, niche: niche, mare: mare,
    printemps: fleur, ete: soleil, automne: feuilleMorte, hiver: flocon,
    arbre_printemps: function () { return arbre('printemps'); }, arbre_ete: function () { return arbre('ete'); }, arbre_automne: function () { return arbre('automne'); }, arbre_hiver: function () { return arbre('hiver'); }, bonhomme: bonhomme,
    moulin: moulin, petrin: petrin, pate: pate, four: four, traite: traite, creme: creme, baratte: baratte, caille: caille, moule: moule, sel: sel, cave: cave, outils: outils, paille: paille, etoile: etoile, cadenas: cadenas
  };
  var cache = {};
  function g(id) {
    if (!DEF[id]) return '';
    if (!cache[id]) cache[id] = '<g stroke="' + K + '" stroke-width="2.6" stroke-linejoin="round" stroke-linecap="round">' + DEF[id]() + '</g>';
    return cache[id];
  }
  function svg(id, cls) { return '<svg class="d ' + (cls || '') + '" data-d="' + id + '" viewBox="0 0 100 100" aria-hidden="true" focusable="false">' + g(id) + '</svg>'; }
  function pose(id, x, y, t, miroir) {
    return '<svg x="' + x + '" y="' + y + '" width="' + t + '" height="' + t + '" viewBox="0 0 100 100" overflow="visible">' + (miroir ? '<g transform="translate(100 0) scale(-1 1)">' + g(id) + '</g>' : g(id)) + '</svg>';
  }

  /* ───────── le panorama : le même vallon, du printemps à l'hiver ───────── */
  function nuage(x, y, s, c) { return '<g class="nuage ' + (c || '') + '" transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><path d="M0 30q-18 0-18-14q0-14 16-13q4-16 22-14q16 0 20 14q18-2 20 13q0 14-18 14z" fill="#fff" opacity=".92"/></g>'; }
  function paysage() {
    var s = '<svg class="paysage" viewBox="0 0 1200 420" preserveAspectRatio="xMidYMax slice" aria-hidden="true" focusable="false">'
      + '<defs><linearGradient id="pre" x1="0" x2="1" y1="0" y2="0"><stop offset="0" stop-color="#8fd05a"/><stop offset=".5" stop-color="#9ccf55"/><stop offset=".66" stop-color="#d3b256"/><stop offset=".8" stop-color="#e7dcc0"/><stop offset=".9" stop-color="#ffffff"/></linearGradient></defs>'
      + nuage(170, 60, 1.3) + nuage(520, 34, 1, 'n2') + nuage(840, 74, 1.5, 'n3')
      + '<g stroke="' + K + '" stroke-width="3" stroke-linejoin="round">'
      + '<path d="M-10 236Q160 150 340 222V430H-10z" fill="#bfe58a"/><path d="M270 232Q450 140 650 222V430H270z" fill="#f4d35e"/><path d="M580 228Q760 150 940 226V430H580z" fill="#eaa85c"/><path d="M870 232Q1040 150 1210 210V430H870z" fill="#f4f8fc"/></g>'
      + '<path d="M330 236q120-52 250-22M320 262q140-56 290-22M330 290q130-50 300-22" fill="none" stroke="#d9ae2c" stroke-width="4" stroke-linecap="round" stroke-dasharray="2 12"/>'
      + pose('arbre_printemps', 40, 110, 140) + pose('arbre_printemps', 190, 150, 100) + pose('fleur', 150, 226, 44) + pose('fleur', 262, 236, 36)
      + pose('moulin', 380, 96, 130) + pose('arbre_ete', 296, 142, 96) + pose('etable', 520, 100, 170) + pose('moisson', 470, 214, 60)
      + pose('arbre_automne', 720, 118, 130) + pose('arbre_automne', 850, 152, 96) + pose('citrouille', 690, 236, 46) + pose('citrouille', 826, 244, 36)
      + pose('arbre_hiver', 960, 112, 130) + pose('bonhomme', 1090, 176, 92)
      + '<path d="M-10 318Q300 286 600 312T1210 300V430H-10z" fill="url(#pre)" stroke="' + K + '" stroke-width="3"/>'
      + pose('mare', 404, 318, 120)
      + '<g stroke="' + K + '" stroke-width="3" stroke-linecap="round" fill="#e8c9a0">' + [20, 110, 200, 290].map(function (x) { return '<rect x="' + x + '" y="296" width="12" height="46" rx="4"/>'; }).join('') + '<path d="M0 308H300M0 326H300" fill="none" stroke="#e8c9a0" stroke-width="9"/><path d="M0 303H296M0 313H296M0 321H296M0 331H296" fill="none" stroke-width="2"/></g>'
      + pose('vache', 96, 286, 128) + pose('poule', 300, 336, 70) + pose('poussin', 356, 364, 40) + pose('poussin', 268, 372, 34, 1) + pose('canard', 500, 326, 62, 1)
      + pose('cochon', 620, 316, 100) + pose('mouton', 790, 300, 104, 1) + pose('agneau', 880, 318, 84, 1) + pose('lapin', 1030, 318, 76) + pose('cheval', 1090, 262, 120, 1)
      + '</svg>';
    return s;
  }
  var TEINTES = { printemps: ['#bfe58a', '#8fd05a'], ete: ['#f4d35e', '#9ccf55'], automne: ['#eaa85c', '#d3b256'], hiver: ['#e7eef5', '#ffffff'] };
  function collines(s) {
    var t = TEINTES[s] || TEINTES.printemps, a = 'arbre_' + s;
    return '<svg class="collines" viewBox="0 0 1200 170" preserveAspectRatio="xMidYMax slice" aria-hidden="true" focusable="false">'
      + '<path d="M-10 96Q200 20 430 86T860 70T1210 78V180H-10z" fill="' + t[0] + '" stroke="' + K + '" stroke-width="3"/>' + pose(a, 60, 4, 96) + pose(a, 1040, -4, 104) + pose(a, 560, 10, 70)
      + '<path d="M-10 132Q300 96 620 128T1210 116V180H-10z" fill="' + t[1] + '" stroke="' + K + '" stroke-width="3"/></svg>';
  }

  var Dessins = { svg: svg, g: g, paysage: paysage, collines: collines, existe: function (id) { return !!DEF[id]; }, liste: Object.keys(DEF) };
  if (typeof module !== 'undefined' && module.exports) module.exports = Dessins; else racine.Dessins = Dessins;
})(typeof window !== 'undefined' ? window : this);
