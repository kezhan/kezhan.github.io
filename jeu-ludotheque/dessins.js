// La ludothèque : tous les dessins (SVG tracés à la main, aucune image extérieure) : les pions de Soleil et de Lune,
// les images du jeu de mémoire, les dominos, le dé, les chevaux, les quatre adversaires et les couvercles des boîtes.
(function () {
  'use strict';
  var T = '#3a2a1c';   // le trait
  function svg(vb, corps, classe) { return '<svg viewBox="' + vb + '"' + (classe ? ' class="' + classe + '"' : '') + ' aria-hidden="true" focusable="false">' + corps + '</svg>'; }
  var COULEUR = [{ c: '#ff7a59', f: '#e2553a', l: '#ffd9a8' }, { c: '#4f8fe0', f: '#2f68b8', l: '#d6e8ff' }];

  // les rayons du soleil, le croissant de la lune : l'emblème de chaque joueur, lisible même sans les couleurs
  function emblemeCorps(j, x, y, r) {
    if (j === 0) {
      var h = '';
      for (var k = 0; k < 8; k++) { var a = k * Math.PI / 4; h += '<path d="M' + (x + Math.cos(a) * r * 0.62).toFixed(1) + ' ' + (y + Math.sin(a) * r * 0.62).toFixed(1) + 'L' + (x + Math.cos(a) * r).toFixed(1) + ' ' + (y + Math.sin(a) * r).toFixed(1) + '" stroke="#fff3c4" stroke-width="' + (r * 0.2).toFixed(1) + '" stroke-linecap="round"/>'; }
      return h + '<circle cx="' + x + '" cy="' + y + '" r="' + (r * 0.42).toFixed(1) + '" fill="#fff3c4"/>';
    }
    return '<path d="M' + (x + r * 0.25) + ' ' + (y - r * 0.8) + 'a' + (r * 0.82) + ' ' + (r * 0.82) + ' 0 1 0 ' + (r * 0.5) + ' ' + (r * 1.25) + 'a' + (r * 0.66) + ' ' + (r * 0.66) + ' 0 1 1 ' + (-r * 0.5) + ' ' + (-r * 1.25) + 'z" fill="#f4f8ff"/>';
  }
  function pion(j, dame) {
    var k = COULEUR[j];
    return svg('0 0 100 100', '<ellipse cx="50" cy="56" rx="43" ry="41" fill="' + k.f + '"/><circle cx="50" cy="48" r="42" fill="' + k.c + '" stroke="' + T + '" stroke-width="4"/>' +
      '<circle cx="50" cy="48" r="32" fill="none" stroke="' + k.f + '" stroke-width="3" opacity=".55"/>' + emblemeCorps(j, 50, 48, 24) +
      (dame ? '<path d="M24 30 l10 14 l16 -22 l16 22 l10 -14 l-5 30 h-42z" fill="#ffd23f" stroke="' + T + '" stroke-width="4" stroke-linejoin="round" transform="translate(0 -16) scale(1 .8)"/>' : ''), 'pion j' + j);
  }
  function embleme(j) { return svg('0 0 100 100', '<circle cx="50" cy="50" r="46" fill="' + COULEUR[j].c + '" stroke="' + T + '" stroke-width="4"/>' + emblemeCorps(j, 50, 50, 28), 'embleme j' + j); }

  // un cheval de jeu : une tête sur un socle
  function cheval(j) {
    var k = COULEUR[j];
    return svg('0 0 100 100', '<ellipse cx="50" cy="88" rx="30" ry="9" fill="' + k.f + '" stroke="' + T + '" stroke-width="4"/>' +
      '<path d="M30 84 q-2 -30 14 -46 q-6 -4 -4 -14 l10 8 q22 -4 30 22 q4 12 -4 16 q-6 2 -12 -6 q-8 2 -10 8 q-2 6 6 12z" fill="' + k.c + '" stroke="' + T + '" stroke-width="4" stroke-linejoin="round"/>' +
      '<path d="M40 38 q-10 12 -10 30" fill="none" stroke="' + k.l + '" stroke-width="6" stroke-linecap="round"/><circle cx="62" cy="40" r="4" fill="' + T + '"/>', 'cheval j' + j);
  }

  // un domino : deux moitiés, des points colorés (une couleur par nombre, pour s'y retrouver d'un coup d'œil)
  var POINTS = [[], [[1, 1]], [[0, 0], [2, 2]], [[0, 0], [1, 1], [2, 2]], [[0, 0], [2, 0], [0, 2], [2, 2]], [[0, 0], [2, 0], [1, 1], [0, 2], [2, 2]], [[0, 0], [2, 0], [0, 1], [2, 1], [0, 2], [2, 2]]];
  var TEINTE = ['#b9a58c', '#e2553a', '#2f8f5b', '#2f68b8', '#b0478f', '#d9821a', '#1f9aa6'];
  function moitie(n, x) { return POINTS[n].map(function (p) { return '<circle cx="' + (x + 12 + p[0] * 13) + '" cy="' + (12 + p[1] * 13) + '" r="5.2" fill="' + TEINTE[n] + '"/>'; }).join(''); }
  function domino(a, b, cache, debout) {
    var vb = debout ? '0 0 54 104' : '0 0 104 54', g = debout ? '<g transform="matrix(0 1 -1 0 54 0)">' : '<g>';
    if (cache) return svg(vb, g + '<rect x="2" y="2" width="100" height="50" rx="9" fill="#7a5a3c" stroke="' + T + '" stroke-width="3"/><path d="M14 14h76v26h-76z" fill="none" stroke="#a9825a" stroke-width="3" stroke-dasharray="5 6" stroke-linejoin="round"/></g>', 'domino dos');
    return svg(vb, g + '<rect x="2" y="2" width="100" height="50" rx="9" fill="#fffaf0" stroke="' + T + '" stroke-width="3"/><path d="M52 8v38" stroke="' + T + '" stroke-width="2.5" stroke-linecap="round"/>' + moitie(a, 1) + moitie(b, 53) + '</g>', 'domino');
  }
  function de(n) {
    return svg('0 0 54 54', '<rect x="3" y="5" width="48" height="48" rx="11" fill="#d9c7a8"/><rect x="3" y="2" width="48" height="48" rx="11" fill="#fffaf0" stroke="' + T + '" stroke-width="3"/>' +
      (n ? POINTS[n].map(function (p) { return '<circle cx="' + (14 + p[0] * 13) + '" cy="' + (13 + p[1] * 13) + '" r="5" fill="' + T + '"/>'; }).join('') :
        '<text x="27" y="37" text-anchor="middle" font-size="30" font-weight="800" fill="#c9b594" font-family="inherit">?</text>'), 'de');
  }

  /* ───────── les dix images du jeu de mémoire ───────── */
  var s4 = ' stroke="' + T + '" stroke-width="4" stroke-linejoin="round" stroke-linecap="round"';
  var MOTIFS = [
    { nom: 'le soleil', d: '<g stroke="#f5a623" stroke-width="7" stroke-linecap="round"><path d="M50 8v12M50 80v12M8 50h12M80 50h12M20 20l9 9M71 71l9 9M80 20l-9 9M29 71l-9 9"/></g><circle cx="50" cy="50" r="22" fill="#ffd23f"' + s4 + '/><path d="M42 47v4M58 47v4M43 58q7 6 14 0" fill="none"' + s4 + '/>' },
    { nom: 'la lune', d: '<path d="M60 12a40 40 0 1 0 28 54a32 32 0 1 1 -28 -54z" fill="#b9cdf5"' + s4 + '/><path d="M46 44v4M40 60q6 5 12 1" fill="none"' + s4 + '/><path d="M74 26l2 6l6 2l-6 2l-2 6l-2 -6l-6 -2l6 -2z" fill="#ffd23f"/>' },
    { nom: 'l’étoile', d: '<path d="M50 8l12 27l29 3l-22 20l7 29l-26 -15l-26 15l7 -29l-22 -20l29 -3z" fill="#ffb347"' + s4 + '/><path d="M43 46v4M57 46v4M44 57q6 5 12 0" fill="none"' + s4 + '/>' },
    { nom: 'la fleur', d: '<path d="M50 60v32M50 78q-14 0 -18 -12M50 84q12 0 16 -10" fill="none" stroke="#2f8f5b" stroke-width="6" stroke-linecap="round"/><g fill="#ff8fb1"' + s4 + '><circle cx="50" cy="20" r="13"/><circle cx="28" cy="36" r="13"/><circle cx="72" cy="36" r="13"/><circle cx="36" cy="58" r="13"/><circle cx="64" cy="58" r="13"/></g><circle cx="50" cy="42" r="12" fill="#ffd23f"' + s4 + '/>' },
    { nom: 'le poisson', d: '<path d="M10 50q24 -30 52 -4l24 -18v44l-24 -18q-28 26 -52 -4z" fill="#4fc3c8"' + s4 + '/><circle cx="30" cy="46" r="4" fill="' + T + '"/><path d="M44 38q8 12 0 24" fill="none" stroke="' + T + '" stroke-width="3" stroke-linecap="round"/>' },
    { nom: 'la maison', d: '<path d="M18 46h64v44h-64z" fill="#ffe6b8"' + s4 + '/><path d="M8 48l42 -36l42 36z" fill="#e2553a"' + s4 + '/><path d="M42 90v-24h16v24" fill="#8a5a36"' + s4 + '/><path d="M64 56h10v10h-10z" fill="#9fd8f0" stroke="' + T + '" stroke-width="3"/>' },
    { nom: 'l’arbre', d: '<path d="M44 92v-34h12v34z" fill="#8a5a36"' + s4 + '/><path d="M50 8q30 2 30 28q8 22 -18 26q-12 6 -24 0q-26 -4 -18 -26q0 -26 30 -28z" fill="#5fbf7a"' + s4 + '/><circle cx="40" cy="34" r="4" fill="#e2553a"/><circle cx="62" cy="44" r="4" fill="#e2553a"/><circle cx="52" cy="24" r="4" fill="#e2553a"/>' },
    { nom: 'le champignon', d: '<path d="M38 52q-6 30 0 38h24q6 -8 0 -38z" fill="#fff3dc"' + s4 + '/><path d="M8 54q4 -42 42 -42t42 42z" fill="#e2553a"' + s4 + '/><circle cx="34" cy="34" r="7" fill="#fff"/><circle cx="60" cy="26" r="6" fill="#fff"/><circle cx="70" cy="44" r="5" fill="#fff"/>' },
    { nom: 'le bateau', d: '<path d="M50 10v54" stroke="' + T + '" stroke-width="4" stroke-linecap="round"/><path d="M54 14l28 44h-28z" fill="#fff"' + s4 + '/><path d="M46 24l-22 34h22z" fill="#ffd23f"' + s4 + '/><path d="M10 66h80l-12 22h-56z" fill="#4f8fe0"' + s4 + '/>' },
    { nom: 'la pomme', d: '<path d="M50 30q-34 -14 -36 18q0 34 26 40q10 2 10 -2q0 4 10 2q26 -6 26 -40q-2 -32 -36 -18z" fill="#e2553a"' + s4 + '/><path d="M50 30q0 -12 6 -18" fill="none"' + s4 + '/><path d="M58 18q14 -10 22 2q-12 8 -22 -2z" fill="#5fbf7a" stroke="' + T + '" stroke-width="3" stroke-linejoin="round"/><path d="M28 46q2 -8 10 -10" fill="none" stroke="#ffb3a0" stroke-width="5" stroke-linecap="round"/>' }
  ];
  function motif(i) { return svg('0 0 100 100', MOTIFS[i].d, 'motif'); }
  var DOS = svg('0 0 100 100', '<rect x="10" y="10" width="80" height="80" rx="14" fill="none" stroke="#ffe1a0" stroke-width="4" stroke-dasharray="2 10" stroke-linecap="round"/><path d="M50 26l7 16l17 2l-13 12l4 17l-15 -9l-15 9l4 -17l-13 -12l17 -2z" fill="#ffe1a0"/>', 'dos');

  /* ───────── les quatre adversaires ───────── */
  var ADVERSAIRES = [
    { nom: 'Doudou', mot: 'très gentil', d: '<circle cx="24" cy="26" r="15" fill="#c98d5a"' + s4 + '/><circle cx="76" cy="26" r="15" fill="#c98d5a"' + s4 + '/><circle cx="24" cy="26" r="6" fill="#f3c9a0"/><circle cx="76" cy="26" r="6" fill="#f3c9a0"/><circle cx="50" cy="54" r="38" fill="#dba56e"' + s4 + '/><ellipse cx="50" cy="66" rx="16" ry="12" fill="#f8e2c4"/><path d="M44 60h12l-6 7z" fill="' + T + '"/><path d="M42 72q8 6 16 0" fill="none"' + s4 + '/><circle cx="36" cy="48" r="4" fill="' + T + '"/><circle cx="64" cy="48" r="4" fill="' + T + '"/><circle cx="26" cy="62" r="6" fill="#ff9f8a" opacity=".7"/><circle cx="74" cy="62" r="6" fill="#ff9f8a" opacity=".7"/>' },
    { nom: 'Filou', mot: 'malin', d: '<path d="M12 10l24 26l-24 10z" fill="#f08a3c"' + s4 + '/><path d="M88 10l-24 26l24 10z" fill="#f08a3c"' + s4 + '/><path d="M12 36q38 -22 76 0q0 34 -38 56q-38 -22 -38 -56z" fill="#f08a3c"' + s4 + '/><path d="M14 44q14 6 24 30l12 16l12 -16q10 -24 24 -30q-2 26 -36 48q-34 -22 -36 -48z" fill="#fff6e6"/><path d="M43 80h14l-7 8z" fill="' + T + '"/><path d="M30 50q6 -5 12 0M58 50q6 -5 12 0" fill="none"' + s4 + '/>' },
    { nom: 'Hibou', mot: 'réfléchi', d: '<path d="M14 18q6 14 14 8M86 18q-6 14 -14 8" fill="#8a6bbf"' + s4 + '/><path d="M12 40q0 -26 38 -26t38 26v20q0 32 -38 32t-38 -32z" fill="#a487d6"' + s4 + '/><path d="M28 70q22 26 44 0" fill="#e9dcff"/><circle cx="34" cy="44" r="15" fill="#fff"' + s4 + '/><circle cx="66" cy="44" r="15" fill="#fff"' + s4 + '/><circle cx="36" cy="45" r="6" fill="' + T + '"/><circle cx="64" cy="45" r="6" fill="' + T + '"/><path d="M44 58h12l-6 10z" fill="#ffb347"' + s4 + '/>' },
    { nom: 'Reine', mot: 'championne', d: '<path d="M10 34q-6 44 40 58q46 -14 40 -58q-6 22 -18 22h-44q-12 0 -18 -22z" fill="#e8962e"' + s4 + '/><path d="M20 52q0 -26 30 -26t30 26q0 34 -30 38q-30 -4 -30 -38z" fill="#ffc65c"' + s4 + '/><path d="M24 30l-4 -24l16 12l14 -14l14 14l16 -12l-4 24z" fill="#ffd23f"' + s4 + '/><circle cx="50" cy="20" r="4" fill="#e2574c"/><circle cx="33" cy="24" r="3" fill="#4f8fe0"/><circle cx="67" cy="24" r="3" fill="#4f8fe0"/><ellipse cx="50" cy="70" rx="15" ry="11" fill="#fff1d2"/><path d="M43 62h14l-7 8z" fill="' + T + '"/><path d="M50 70v4M41 75q9 6 18 0" fill="none"' + s4 + '/><circle cx="37" cy="50" r="4.5" fill="' + T + '"/><circle cx="63" cy="50" r="4.5" fill="' + T + '"/><path d="M29 41l12 3M71 41l-12 3" fill="none"' + s4 + '/>' }
  ];
  function adversaire(n) { return svg('0 0 100 100', ADVERSAIRES[n - 1].d, 'tete'); }

  /* ───────── les couvercles des boîtes ───────── */
  function rond(x, y, r, j) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + COULEUR[j].c + '" stroke="' + T + '" stroke-width="2.5"/>'; }
  var BOITES = {
    memoire: { fond: '#7d5fc2', d: '<g transform="rotate(-8 34 40)"><rect x="12" y="14" width="44" height="52" rx="8" fill="#5b3fa0" stroke="' + T + '" stroke-width="3"/><path d="M34 26l4 9l10 1l-8 7l3 10l-9 -5l-9 5l3 -10l-8 -7l10 -1z" fill="#ffe1a0"/></g><g transform="rotate(7 84 40)"><rect x="62" y="12" width="44" height="52" rx="8" fill="#fffaf0" stroke="' + T + '" stroke-width="3"/><circle cx="84" cy="38" r="11" fill="#ffd23f" stroke="' + T + '" stroke-width="3"/><g stroke="#f5a623" stroke-width="4" stroke-linecap="round"><path d="M84 18v5M84 53v5M64 38h5M99 38h5M70 24l4 4M94 48l4 4M98 24l-4 4M74 48l-4 4"/></g></g>' },
    morpion: { fond: '#2f9e8f', d: '<path d="M48 10v60M72 10v60M26 30h68M26 50h68" stroke="#fffaf0" stroke-width="5" stroke-linecap="round"/>' + rond(37, 20, 8, 0) + rond(60, 40, 8, 0) + rond(83, 60, 8, 0) + rond(83, 20, 8, 1) + rond(37, 60, 8, 1) },
    dominos: { fond: '#d9821a', d: '<g transform="translate(10 12) scale(.62)">' + '<rect x="2" y="2" width="100" height="50" rx="9" fill="#fffaf0" stroke="' + T + '" stroke-width="4"/><path d="M52 8v38" stroke="' + T + '" stroke-width="3"/>' + moitie(3, 1) + moitie(5, 53) + '</g><g transform="translate(50 42) scale(.62)">' + '<rect x="2" y="2" width="100" height="50" rx="9" fill="#fffaf0" stroke="' + T + '" stroke-width="4"/><path d="M52 8v38" stroke="' + T + '" stroke-width="3"/>' + moitie(5, 1) + moitie(2, 53) + '</g>' },
    chevaux: { fond: '#5fa84a', d: '<ellipse cx="60" cy="42" rx="46" ry="28" fill="none" stroke="#fffaf0" stroke-width="12"/><ellipse cx="60" cy="42" rx="46" ry="28" fill="none" stroke="#3d7a2e" stroke-width="2" stroke-dasharray="1 9" stroke-linecap="round"/><g transform="translate(40 18) scale(.42)"><path d="M30 84 q-2 -30 14 -46 q-6 -4 -4 -14 l10 8 q22 -4 30 22 q4 12 -4 16 q-6 2 -12 -6 q-8 2 -10 8 q-2 6 6 12z" fill="#ff7a59" stroke="' + T + '" stroke-width="6" stroke-linejoin="round"/><circle cx="62" cy="40" r="5" fill="' + T + '"/></g><g transform="translate(64 26)"><rect width="22" height="22" rx="5" fill="#fffaf0" stroke="' + T + '" stroke-width="2.5"/><circle cx="6" cy="6" r="2.4" fill="' + T + '"/><circle cx="11" cy="11" r="2.4" fill="' + T + '"/><circle cx="16" cy="16" r="2.4" fill="' + T + '"/></g>' },
    quatre: { fond: '#3d6fd0', d: '<rect x="20" y="8" width="80" height="64" rx="8" fill="#2a4fa0" stroke="' + T + '" stroke-width="3"/>' + (function () { var h = '', g = ['.....', '..1..', '.10..', '0010.']; for (var r = 0; r < 4; r++) for (var c = 0; c < 5; c++) { var x = g[r].charAt(c); h += '<circle cx="' + (30 + c * 15) + '" cy="' + (17 + r * 15) + '" r="5.6" fill="' + (x === '.' ? '#dfeaff' : COULEUR[+x].c) + '"' + (x === '.' ? '' : ' stroke="' + T + '" stroke-width="1.5"') + '/>'; } return h; })() },
    dames: { fond: '#b0478f', d: (function () { var h = '<rect x="24" y="4" width="72" height="72" rx="4" fill="#f6e3c0" stroke="' + T + '" stroke-width="3"/>'; for (var r = 0; r < 4; r++) for (var c = 0; c < 4; c++) if ((r + c) % 2) h += '<rect x="' + (24 + c * 18) + '" y="' + (4 + r * 18) + '" width="18" height="18" fill="#8a5a36"/>'; return h + rond(51, 13, 6.5, 1) + rond(87, 13, 6.5, 1) + rond(33, 67, 6.5, 0) + rond(69, 67, 6.5, 0) + rond(51, 49, 6.5, 0); })() },
    nim: { fond: '#1f9aa6', d: (function () { var h = ''; for (var k = 0; k < 7; k++) h += '<ellipse cx="' + (16 + k * 15) + '" cy="' + (44 + (k % 2) * 5) + '" rx="7.5" ry="6" fill="' + (k > 4 ? '#ffd23f' : '#e8eef2') + '" stroke="' + T + '" stroke-width="2.5" transform="rotate(' + (k * 23 % 40 - 20) + ' ' + (16 + k * 15) + ' 44)"/>'; return h + '<path d="M84 24q10 -12 22 -2" fill="none" stroke="#fffaf0" stroke-width="3" stroke-linecap="round" stroke-dasharray="1 6"/>'; })() },
    awale: { fond: '#a8683a', d: '<rect x="8" y="14" width="104" height="52" rx="24" fill="#c98d5a" stroke="' + T + '" stroke-width="3"/>' + (function () { var h = ''; for (var r = 0; r < 2; r++) for (var c = 0; c < 5; c++) { var x = 24 + c * 18, y = 30 + r * 20; h += '<circle cx="' + x + '" cy="' + y + '" r="7.5" fill="#8a5a36"/><circle cx="' + (x - 2) + '" cy="' + (y - 1) + '" r="2.2" fill="#f6e3c0"/><circle cx="' + (x + 2.5) + '" cy="' + (y + 1.5) + '" r="2.2" fill="#f6e3c0"/>' + ((r + c) % 2 ? '<circle cx="' + (x + 1) + '" cy="' + (y - 3) + '" r="2.2" fill="#f6e3c0"/>' : ''); } return h; })() },
    moulin: { fond: '#c44d58', d: '<g fill="none" stroke="#fffaf0" stroke-width="3"><rect x="28" y="8" width="64" height="64"/><rect x="40" y="20" width="40" height="40"/><rect x="50" y="30" width="20" height="20"/><path d="M60 8v22M60 50v22M28 40h22M70 40h22"/></g>' + rond(28, 8, 6, 0) + rond(60, 8, 6, 0) + rond(92, 8, 6, 0) + rond(40, 40, 6, 1) + rond(80, 60, 6, 1) }
  };
  function boite(id) { return svg('0 0 120 80', BOITES[id].d, 'couvercle'); }

  window.Dessins = { pion: pion, embleme: embleme, cheval: cheval, domino: domino, de: de, motif: motif, MOTIFS: MOTIFS, DOS: DOS, ADVERSAIRES: ADVERSAIRES, adversaire: adversaire,
    boite: boite, BOITES: BOITES, COULEUR: COULEUR, TEINTE: TEINTE,
    ETOILE: svg('0 0 24 24', '<path d="M12 2l3 6.6 7.2.8-5.4 4.9 1.5 7.1L12 17.8 5.7 21.4l1.5-7.1L1.8 9.4 9 8.6z"/>', 'etoile') };
})();
