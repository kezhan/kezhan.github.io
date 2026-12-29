/* « La petite boutique » : le stand, la rue, les clients, les petites images. Le cadre utile fait 380 × 290 ; le décor déborde de tous les côtés, pour remplir n'importe quel écran.
 * Les clients et le vendeur sont les personnages des joueurs (joueurs/joueurs.js) ; Marcel, les pièces et la tirelire viennent de dessins.js. */
(function () {
  'use strict';
  var E = '#2b2140', D = window.Dessins, T = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', T2 = ' stroke="' + E + '" stroke-width="2.2" stroke-linejoin="round" stroke-linecap="round"';
  function g(x, y, s, h, cl) { return '<g' + (cl ? ' class="' + cl + '"' : '') + ' transform="translate(' + x + ' ' + y + ')' + (s && s !== 1 ? ' scale(' + s + ')' : '') + '">' + h + '</g>'; }
  function txt(x, y, s, t, c, a) { return '<text x="' + x + '" y="' + y + '" font-size="' + s + '" text-anchor="' + (a || 'middle') + '" fill="' + (c || E) + '">' + t + '</text>'; }
  function pose(svg, x, y, w, h) { return svg.replace('<svg ', '<svg x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" '); }
  // un citron, centré, de 20 de large
  var CITRON = '<path d="M-11.500 1Q-9-.5-7.500-3Q-3-8.500 4-7Q8-6 9-3Q10.500-1.500 12-1.500Q11 0 10 2.500Q7 8 0 7.500Q-6 7-8.500 3.500Q-10 1.500-11.500 1Z" fill="#ffdf3d"' + T2 + '/><path d="M-4.500-3Q-1.500-5.500 3-4.800" fill="none" stroke="#fff" stroke-width="2.200" stroke-linecap="round"/>';
  var VERT = '#3f9d6b';
  function verre(plein) { return '<path d="M-7-17H7L5 0H-5Z" fill="#fff" fill-opacity=".75"' + T2 + '/>' + (plein ? '<path d="M-6-11.500H6L4.600-1.300H-4.600Z" fill="#ffe36a"/><path d="M1-9L5-23" stroke="#f0553f" stroke-width="2.400" stroke-linecap="round"/><path d="M-7-17H7L5 0H-5Z" fill="none"' + T2 + '/>' : ''); }
  function carafe(part) {
    var h = 34 * Math.max(0, Math.min(1, part)), y = -3 - h;
    return '<path d="M15-34Q30-34 28-19Q26-9 15-11" fill="none" stroke="' + E + '" stroke-width="8" stroke-linecap="round"/><path d="M15-34Q30-34 28-19Q26-9 15-11" fill="none" stroke="#e9f7ff" stroke-width="3.600" stroke-linecap="round"/><path d="M-15-44Q-20-48-23-45L-16-38L-17 0H17L15-44Z" fill="#fff" fill-opacity=".72"' + T + '/>' +
      (part > 0 ? '<path class="jus" d="M-14.600 ' + y + 'H14.600L15-2.500H-15Z" fill="#ffe36a"/><ellipse cx="0" cy="' + y + '" rx="14.400" ry="2.500" fill="#fff2a6"/>' + (h > 14 ? '<circle cx="-4" cy="' + (y + 9) + '" r="5.500" fill="#fff7c9" stroke="#e8b400" stroke-width="2"/><path d="M-4 ' + (y + 4.500) + 'v9M-8.500 ' + (y + 9) + 'h9" stroke="#e8b400" stroke-width="1.200"/>' : '') : '') +
      '<path d="M-10-36V-12" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".9"/>';
  }
  function maison(x, w, h, mur, toit, o) {
    var s = '<rect x="' + x + '" y="' + (240 - h) + '" width="' + w + '" height="' + h + '" fill="' + mur + '"/><path d="M' + (x - 6) + ' ' + (240 - h) + 'L' + (x + w / 2) + ' ' + (240 - h - w * 0.42) + 'L' + (x + w + 6) + ' ' + (240 - h) + 'Z" fill="' + toit + '"/>', i, j;
    for (j = 0; j * 40 < h - 50; j++) for (i = 0; i < 2; i++) s += '<rect class="fenetre" x="' + (x + w * (i ? 0.6 : 0.16)) + '" y="' + (240 - h + 14 + j * 40) + '" width="' + w * 0.24 + '" height="24" rx="' + (o ? 9 : 2) + '"/>';
    return s + '<path d="M' + (x + w / 2 - 9) + ' 240v-26a9 9 0 0 1 18 0v26z" fill="' + toit + '"/>';
  }
  function arbre(x, y, s, c) { return g(x, y, s, '<path d="M-5 0V-40H5V0Z" fill="#8a5a36"/><path d="M0-112C24-112 34-96 32-82C46-74 42-48 24-46C14-34-14-34-24-46C-42-48-46-74-32-82C-34-96-24-112 0-112Z" fill="' + c + '"/><path d="M-22-78Q-18-96-2-100" fill="none" stroke="#fff" stroke-width="6" stroke-linecap="round" opacity=".28"/>'); }
  function nuage(x, y, s) { return g(x, y, s, '<path d="M-40 10Q-58 8-54-8Q-48-22-32-16Q-24-36-2-30Q14-42 28-24Q50-26 50-6Q50 10 34 10Z" fill="#fff" opacity=".92"/>'); }
  var DECOR = (function () {
    var s = '<defs><linearGradient id="bqCiel" x1="0" y1="0" x2="0" y2="1"><stop offset="0" class="c1"/><stop offset="1" class="c2"/></linearGradient><linearGradient id="bqSol" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#f0d5a4"/><stop offset="1" stop-color="#ddb77c"/></linearGradient></defs>' +
      '<rect x="-900" y="-900" width="2200" height="1145" class="ciel-bas"/><rect x="-900" y="-260" width="2200" height="505" fill="url(#bqCiel)"/>', i, x;
    s += '<g class="soleil"><circle cx="318" cy="26" r="44" fill="#fff3b0" opacity=".55"/><circle cx="318" cy="26" r="27" fill="#ffd447"/></g>';
    s += '<g class="nuages">' + nuage(70, -34, 0.900) + nuage(280, -84, 1.100) + nuage(-150, -20, 1.200) + nuage(520, -30, 1) + nuage(170, -150, 1.300) + '</g>';
    s += '<path d="M-900 200Q-640 120-420 178Q-240 110-60 170Q120 100 300 166Q470 104 640 170Q860 110 1300 190V245H-900Z" fill="#a8d49b"/>';
    s += '<g class="maisons">' + maison(-330, 78, 104, '#f7d9c0', '#c96a4a') + maison(-240, 64, 132, '#d9e6f2', '#5f7fb0', 1) + maison(-120, 82, 112, '#fbe7ad', '#c98a3a') + maison(-28, 62, 140, '#f3cfd3', '#a9536b', 1) + maison(250, 66, 124, '#d6ecd9', '#4f8f6a') + maison(322, 76, 100, '#fbe3b6', '#cf7442', 1) + maison(470, 64, 138, '#e3dcf3', '#7a68ab') + maison(542, 84, 108, '#f7d9c0', '#b85a4a', 1) + maison(690, 70, 126, '#d9e6f2', '#5f7fb0') + '</g>';
    s += arbre(-62, 244, 0.850, '#6fb35c') + arbre(432, 244, 1, '#7dbd66') + arbre(-380, 244, 1.100, '#7dbd66') + arbre(652, 244, 0.950, '#6fb35c');
    s += '<rect x="-900" y="238" width="2200" height="900" fill="url(#bqSol)"/><path d="M-900 238H1300" stroke="#c79a5e" stroke-width="3"/>';
    for (i = 0; i < 46; i++) { x = -420 + (i * 157) % 1260; s += '<ellipse cx="' + x + '" cy="' + (252 + (i * 37) % 130) + '" rx="' + (9 + i % 4 * 3) + '" ry="3.200" fill="#c99f63" opacity=".45"/>'; }
    // en haut, une montgolfière et des oiseaux ; devant, des pots de fleurs, un banc et un chat : on ne les voit que sur un écran haut
    s += '<g class="ballon">' + g(84, -128, 1, '<path d="M0-52C34-52 46-26 40-6C34 14 14 26 9 36H-9C-14 26-34 14-40-6C-46-26-34-52 0-52Z" fill="#f0553f"/><path d="M0-52C14-52 20-26 17-6C14 14 6 26 4 36H-4C-6 26-14 14-17-6C-20-26-14-52 0-52Z" fill="#ffd447"/><path d="M-8 36L-6 48M8 36L6 48" stroke="' + E + '" stroke-width="1.600"/><path d="M-9 48H9L7 60H-7Z" fill="#b9742f"/>') + '</g>';
    s += '<path d="M230-60q7-8 13 0q7-8 13 0M262-42q5-6 10 0q5-6 10 0M208-34q5-6 10 0q5-6 10 0" fill="none" stroke="#4a6a8a" stroke-width="2.400" stroke-linecap="round"/>';
    function pot(x, y, c) { return g(x, y, 1, '<path d="M-10 0V-20M0 0V-28M10 0V-18" stroke="#4f8f4a" stroke-width="3"/>' + [[-10, -23], [0, -32], [10, -21]].map(function (q) { return '<circle cx="' + q[0] + '" cy="' + q[1] + '" r="7.500" fill="' + c + '"/><circle cx="' + q[0] + '" cy="' + q[1] + '" r="2.800" fill="#ffd447"/>'; }).join('') + '<path d="M-17-4H17L13 20H-13Z" fill="#cf7442"' + T2 + '/>'); }
    s += '<g class="devant2">' + pot(30, 330, '#f28ab0') + pot(68, 336, '#fff') + pot(352, 326, '#8f7bd6') + pot(-120, 330, '#fff') + pot(500, 334, '#f28ab0');
    s += g(196, 346, 1, '<path d="M26-6Q46-8 42-28" fill="none" stroke="#5a5470" stroke-width="7" stroke-linecap="round"/><path d="M-26 0Q-30-24-4-25Q26-26 28 0Z" fill="#6d6785"/><path d="M-36-20L-35-37L-26-30H-19L-10-37L-9-20Q-10-9-22-9Q-35-9-36-20Z" fill="#6d6785"/><path d="M-30-20q3 3 6 0M-21-20q3 3 6 0" fill="none" stroke="#fff" stroke-width="1.800" stroke-linecap="round"/>');
    s += '</g>';
    return s;
  })();
  // les fanions, d'un bord à l'autre
  var FANIONS = (function () { var s = '<g class="fanions2"><path d="M-460-6Q-240 40-20 0Q190 44 400 0Q610 44 840-6" fill="none" stroke="' + E + '" stroke-width="2"/>', C = ['#f0553f', '#ffd447', '#3f9d6b', '#4a8fd9'], i, u, x, y; for (i = 0; i < 34; i++) { u = ((i * 36 + 14) % 420) / 420; x = -440 + i * 36; y = -4 + 80 * u * (1 - u); s += '<path d="M' + (x - 9) + ' ' + y + 'H' + (x + 9) + 'L' + x + ' ' + (y + 20) + 'Z" fill="' + C[i % 4] + '"/>'; } return s + '</g>'; })();
  // le stand : e = { stock, plein (stock du matin), prix (texte ou ''), pieces (dans la boîte), vendeur (svg) }
  function stand(e) {
    var s = '', i, rangs = Math.min(20, e.stock);
    s += '<ellipse cx="126" cy="268" rx="132" ry="9" fill="#a97a3f" opacity=".45"/>';
    s += '<rect x="20" y="40" width="9" height="226" fill="#c98b4a"' + T + '/><rect x="223" y="40" width="9" height="226" fill="#c98b4a"' + T + '/>';
    if (e.vendeur) s += '<g class="vendeur">' + pose(e.vendeur, 88, 66, 82, 120) + '</g>';
    // le comptoir
    s += '<path d="M14 190H238V264H14Z" fill="#fff6de"' + T + '/>'; for (i = 0; i < 7; i++) s += '<path d="M' + (14 + i * 32) + ' 190h16v74h-16z" fill="#ffd447" opacity=".85"/>'; s += '<path d="M14 190H238V264H14Z" fill="none"' + T + '/>';
    s += '<rect x="6" y="178" width="240" height="15" rx="5" fill="#d99a4e"' + T + '/><path d="M12 189H240" stroke="#b9742f" stroke-width="3" stroke-linecap="round"/>';
    s += '<g class="carafe">' + g(42, 178, 0.98, carafe(e.plein ? e.stock / e.plein : 0)) + '</g>';
    s += '<g class="verres">'; for (i = 0; i < Math.min(3, e.stock); i++) s += g(72 + i * 13, 178, 0.780, verre(true)); s += '</g>';
    // la boîte à pièces
    s += '<g id="bqBoite">' + g(206, 178, 1, '<path d="M-21-25H21V0H-21Z" fill="#7fc0e8"' + T + '/><path d="M-23-31H23V-24H-23Z" fill="#a9d8f3"' + T + '/><rect x="-9" y="-29.500" width="18" height="3" rx="1.500" fill="' + E + '"/><circle cx="0" cy="-12" r="8" fill="#ffd447"' + T2 + '/>' + txt(0, -8, 11, '€')) + '</g>';
    // l'ardoise du prix
    s += '<g class="ardoise2" transform="rotate(-2 126 226)"><rect x="86" y="201" width="80" height="48" rx="7" fill="#2f5d50" stroke="#c98b52" stroke-width="5"/><rect x="83" y="198" width="86" height="54" rx="9" fill="none" stroke="' + E + '" stroke-width="2.600"/>' + txt(126, e.prix ? 234 : 236, e.prix && e.prix.length > 5 ? 22 : 27, e.prix || '?', '#fff8ea') + '</g>';
    // la cagette, devant
    s += '<g class="cagette2">'; for (i = 0; i < rangs; i++) { var r = Math.floor(i / 5); s += g(20 + (i % 5) * 13 + (r % 2) * 6, 252 - r * 9, 0.800, CITRON); }
    s += '<path d="M8 256H92L88 281H12Z" fill="#e2b06a"' + T + '/><path d="M10 268H90" stroke="' + E + '" stroke-width="2.200"/>' + '<g id="bqCompte">' + (e.stock ? '<rect x="35" y="258" width="30" height="21" rx="10" fill="#fff8ea"' + T2 + '/>' + txt(50, 274, 16, e.stock) : '') + '</g></g>';
    // l'auvent
    s += '<rect x="58" y="14" width="136" height="30" rx="9" fill="#2f5d50"' + T + '/>' + txt(126, 36, 20, 'LIMONADE', '#fff8ea');
    for (i = 0; i < 8; i++) s += '<path d="M' + (22 + i * 26) + ' 44h26l' + ((i - 3) * 1.6 + 1) + ' 30a15 13 0 0 1-' + (28.4) + ' 0z" fill="' + (i % 2 ? '#fff8ea' : '#ffc928') + '"' + T2 + '/>';
    return '<g class="stand">' + s + '</g>';
  }
  // les clients : chacun son animal, sa couleur, son accessoire ; toujours le même à la même place
  var QUI = [['lapin', 4, { cou: 'echarpe' }], ['ours', 0, { tete: 'casquette' }], ['grenouille', 3, { cou: 'noeud' }], ['chat', 5, {}], ['hibou', 1, { yeux: 'lunettes' }], ['panda', 2, { cou: 'echarpe' }], ['renard', 3, { tete: 'casquette' }], ['lion', 0, { cou: 'noeud' }], ['lapin', 1, { tete: 'magicien' }], ['chat', 2, { yeux: 'lunettes' }]];
  function client(i) { var q = QUI[i % QUI.length], J = window.Joueurs; return J && J.dessin ? J.dessin({ perso: q[0], couleur: J.COULEURS[(q[1] + Math.floor(i / QUI.length) * 2) % 6], tenue: q[2] }, '', true) : D.marchand(); }
  function vendeur() { var J = window.Joueurs, j = null; try { j = J && J.actif(); } catch (e) { /* sans joueur */ } return J && J.dessin ? J.dessin(j ? { perso: j.perso, couleur: j.couleur, tenue: j.tenue } : { perso: 'renard', couleur: '#3fa66a', tenue: { cou: 'noeud' } }, '', true) : D.marchand(); }
  function bulle(t, ton) { var w = Math.max(64, t.length * 9.600 + 22), x = Math.min(376 - w, 304 - w / 2); return '<g class="bulle ' + (ton || '') + '"><path d="M' + (x + 12) + ' 88H' + (x + w - 12) + 'q12 0 12 12v14q0 12-12 12H312l-8 12l-8-12H' + (x + 12) + 'q-12 0-12-12v-14q0-12 12-12Z" fill="' + (ton === 'non' ? '#ffe0da' : ton === 'oui' ? '#dff5e4' : '#fff') + '"' + T2 + '/>' + txt(x + w / 2, 113, 17, t) + '</g>'; }
  function scene(e, bord) {
    return '<svg id="bqScene" viewBox="0 0 380 290" preserveAspectRatio="xMidYMax meet" aria-hidden="true" focusable="false">' + DECOR + FANIONS + stand(e) + '<g id="bqGens"></g>' + (bord || '') + '</svg>';
  }

  /* ---------- petites images, dans un carré de 100 ---------- */
  function carre(h, cl) { return '<svg class="ico ' + (cl || '') + '" viewBox="0 0 100 100" aria-hidden="true" focusable="false">' + h + '</svg>'; }
  function sou(x, y, r, n) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="#ffd447"' + T2 + '/><circle cx="' + x + '" cy="' + y + '" r="' + r * 0.7 + '" fill="none" stroke="#e3a116" stroke-width="1.600"/>' + (n ? txt(x, y + r * 0.36, r, n) : ''); }
  function pile(x, y, n) { var s = '', i; for (i = 0; i < n; i++) s += '<path d="M' + (x - 13) + ' ' + (y - i * 7) + 'v-5a13 4.500 0 0 1 26 0v5a13 4.500 0 0 1-26 0z" fill="#ffd447"' + T2 + '/><ellipse cx="' + x + '" cy="' + (y - 5 - i * 7) + '" rx="13" ry="4.500" fill="#ffe88a"' + T2 + '/>'; return s; }
  var bocal = '<path d="M24 30H76Q86 38 86 50V80Q86 92 74 92H26Q14 92 14 80V50Q14 38 24 30Z" fill="#e9f7ff"' + T + '/>', col = '<rect x="22" y="18" width="56" height="13" rx="6" fill="#d99a4e"' + T + '/>';
  var ICO = {
    entre: pile(34, 88, 4) + pile(66, 88, 6) + '<path d="M50 6V34M37 22L50 36L63 22" fill="none" stroke="' + VERT + '" stroke-width="8" stroke-linecap="round" stroke-linejoin="round"/>',
    sort: g(32, 74, 1.700, CITRON) + g(66, 66, 1.700, CITRON) + g(48, 86, 1.500, CITRON) + '<path d="M50 40V10M37 22L50 8L63 22" fill="none" stroke="#e8543c" stroke-width="8" stroke-linecap="round" stroke-linejoin="round"/>',
    reste: bocal + col + sou(36, 76, 12) + sou(62, 78, 12) + sou(50, 58, 12) + '<path d="M26 46V66" stroke="#fff" stroke-width="5" stroke-linecap="round"/>',
    verre: g(50, 92, 3.500, verre(true)), citron: g(50, 52, 3.700, CITRON), gobelet: g(34, 88, 2.600, verre(false)) + g(62, 92, 2.900, verre(false)),
    sucre: '<path d="M22 34L30 16H70L78 34V88H22Z" fill="#fff"' + T + '/><path d="M22 34H78" fill="none"' + T + '/><path d="M22 46h56v24H22z" fill="#7fc0e8"' + T + '/>' + txt(50, 64, 17, 'sucre', '#fff'),
    pieces: pile(30, 88, 3) + pile(58, 88, 5) + sou(80, 78, 13), tirelire: pose(D.tirelire(), 4, 14, 92, 74), gateau: pose(D.objet('gateau'), 6, 6, 88, 88),
    place: '<path d="M16 88V44M84 88V44" stroke="#c98b4a" stroke-width="7" stroke-linecap="round"/><path d="M10 26H90L96 46H4Z" fill="#ffc928"' + T + '/><path d="M30 26L28 46M50 26V46M70 26L72 46"' + T2 + '/><rect x="14" y="62" width="72" height="12" rx="4" fill="#d99a4e"' + T + '/>',
    jour: '<path d="M16 88V44M84 88V44" stroke="#c98b4a" stroke-width="7" stroke-linecap="round"/><path d="M10 20H90L96 42H4Z" fill="#ffc928"' + T + '/><path d="M30 20L28 42M50 20V42M70 20L72 42"' + T2 + '/><rect x="8" y="66" width="84" height="22" rx="4" fill="#d99a4e"' + T + '/>' + g(34, 66, 1, verre(true)) + g(62, 60, 1.100, CITRON),
    prix: '<g transform="rotate(-10 50 50)"><path d="M12 50L34 24H88V76H34Z" fill="#fff8ea"' + T + '/><circle cx="34" cy="50" r="5" fill="' + E + '"/>' + txt(64, 61, 30, '?') + '</g>',
    citrons: [0, 1, 2, 3, 4, 5].map(function (i) { return g(26 + (i < 3 ? i * 24 : i < 5 ? 12 + (i - 3) * 24 : 24), i < 3 ? 62 : i < 5 ? 44 : 26, 1.150, CITRON); }).join('') + '<path d="M8 66H92L86 92H14Z" fill="#e2b06a"' + T + '/><path d="M12 79H88"' + T2 + '/>',
    malin: '<path d="M50 8C30 8 18 23 20 40C22 52 34 56 36 68H64C66 56 78 52 80 40C82 23 70 8 50 8Z" fill="#ffd447"' + T + '/><path d="M37 74H63M40 83H60M46 92H54" stroke="' + E + '" stroke-width="5" stroke-linecap="round"/>' + txt(50, 50, 28, '×2'),
    but: pose(D.tirelire(), 4, 24, 92, 74) + sou(52, 16, 13),
    carte: '<circle cx="24" cy="30" r="17" fill="#cdeed8"' + T + '/><circle cx="76" cy="30" r="17" fill="#ffd3ca"' + T + '/><circle cx="50" cy="76" r="18" fill="#ffe99c"' + T + '/><path d="M41 30H58M34 45L41 60M66 45L59 60"' + T + '/>',
    /* les histoires */
    boutique: '<path d="M10 14V92M90 14V92M10 50H90M10 90H90" stroke="#a9682d" stroke-width="6" stroke-linecap="round"/><path d="M24 47Q16 34 22 24H36Q42 34 34 47ZM62 47Q54 34 60 24H74Q80 34 72 47Z" fill="#d9744a"' + T2 + '/><path d="M24 24V17H34V24M62 24V17H72V24" fill="#d9744a"' + T2 + '/><path d="M22 87V64H44V87ZM56 87V68H80V87Z" fill="#f2d5a0"' + T2 + '/>',
    etiquette: '<path d="M50 6L82 38V92H18V38Z" fill="#fff8ea"' + T + '/><circle cx="50" cy="28" r="6" fill="' + E + '"/>' + txt(50, 62, 22, '2 €') + '<path d="M30 74H70"' + T2 + '/>',
    limonade: '<rect x="44" y="26" width="36" height="52" rx="12" fill="#d99a4e"' + T + '/><path d="M44 40H80M44 62H80" stroke="#8a5a2b" stroke-width="4"/><path d="M80 70H92V80" fill="none"' + T + '/><path d="M44 34Q24 36 24 54V78H44" fill="none" stroke="#a9682d" stroke-width="6"/>' + g(90, 98, 0.850, verre(true)) + '<circle cx="24" cy="26" r="13" fill="#f2c29b"' + T + '/><path d="M8 20H40L32 8H16Z" fill="#4a6a9a"' + T + '/>',
    benefice: '<path d="M50 84C10 58 14 22 36 22C46 22 50 32 50 36C50 32 54 22 64 22C86 22 90 58 50 84Z" fill="#f28a7a"' + T + '/>' + sou(50, 50, 14, '€'),
    banque: '<path d="M6 52H94V64H6Z" fill="#d99a4e"' + T + '/><path d="M18 64L12 94M82 64L88 94M18 80H82" stroke="#a9682d" stroke-width="6" stroke-linecap="round"/>' + pile(28, 50, 4) + pile(52, 50, 2) + pile(76, 50, 5),
    salaire: '<path d="M26 36Q12 60 18 82Q34 94 52 82Q58 60 44 36Z" fill="#e8dcc6"' + T + '/><path d="M24 36H46L50 26Q35 32 20 26Z" fill="#e8dcc6"' + T + '/>' + txt(35, 70, 17, 'sel') + '<path d="M64 24L88 48M88 24L64 48" stroke="#e8543c" stroke-width="7" stroke-linecap="round"/>' + pile(78, 88, 3),
    pieces1: '<circle cx="50" cy="50" r="42" fill="#e9c65a"' + T + '/><path d="M28 62Q18 40 34 26Q46 16 62 24L58 32Q70 34 78 46L66 50L76 58Q66 66 56 62Q50 74 36 74Z" fill="#c9982f"' + T2 + '/><circle cx="54" cy="40" r="3" fill="' + E + '"/>',
    cent: '<circle cx="50" cy="50" r="42" fill="#fff8ea"' + T + '/>' + txt(50, 66, 48, '%', '#c2452f')
  };
  // avant la réponse, l'image pose la question sans la donner
  ICO.boutiqueQ = g(0, 0, 1, '<path d="M30 92Q10 62 24 34H76Q90 62 70 92Z" fill="#d9744a"' + T + '/><path d="M32 34V18H68V34" fill="#d9744a"' + T + '/>') + txt(50, 78, 44, '?', '#fff8ea');
  ICO.limonadeQ = g(34, 92, 3.300, verre(true)) + txt(82, 66, 48, '?');
  ICO.beneficeQ = sou(50, 50, 40, '?');
  ICO.banqueQ = pile(20, 90, 4) + pile(50, 90, 2) + pile(80, 90, 5) + txt(50, 60, 46, '?');
  ICO.salaireQ = ICO.salaire.replace(/<path d="M64 24L88 48[^>]*>/, txt(76, 50, 44, '?'));
  ICO.pieces1Q = '<circle cx="50" cy="50" r="42" fill="#e9c65a"' + T + '/><circle cx="50" cy="50" r="33" fill="none" stroke="#c9982f" stroke-width="3" stroke-dasharray="3 7" stroke-linecap="round"/>' + txt(50, 67, 48, '?');
  ICO.centQ = '<circle cx="50" cy="50" r="42" fill="#fff8ea"' + T + '/>' + txt(50, 66, 46, '%', '#c2452f');
  function ico(n) { return carre(ICO[n] || ICO.citron, 'i-' + n); }
  window.DessinsBoutique = { scene: scene, stand: stand, client: client, vendeur: vendeur, bulle: bulle, pose: pose, ico: ico, citron: carre(ICO.citron), verre: carre(ICO.verre), decor: function () { return DECOR; }, ICO: ICO, brut: { g: g, txt: txt, verre: verre, CITRON: CITRON } };
})();
