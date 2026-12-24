// La caserne des pompiers : tous les dessins, en SVG, écrits à la main. Aucune image à télécharger.
// Chaque dessin tient dans un carré de 100 sur 100. Pimpon, le dalmatien de la caserne, a sa tête et son corps entier.
(function () {
  'use strict';
  var K = { noir: '#33282c', rouge: '#e5483f', rouge2: '#b8322c', jaune: '#ffc83d', jaune2: '#e09a1b', orange: '#ff8f3a', bleu: '#3f9ad6', bleu2: '#2a6fa5', ciel: '#cfeaf8',
    vert: '#5cb86b', vert2: '#3b8f4d', gris: '#c9d1d6', gris2: '#8d99a3', blanc: '#ffffff', creme: '#fff3dc', bois: '#d9a066', bois2: '#a86f3c', rose: '#f7a8b8', violet: '#9a7fd1',
    peau: '#f6c9a0', marine: '#2f4368', acier: '#e8eef2' };
  var T = ' stroke="none"';
  function R(x, y, w, h, f, rx, o) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + (rx || 0) + '" fill="' + f + '"' + (o || '') + '/>'; }
  function O(cx, cy, rx, ry, f, o) { return '<ellipse cx="' + cx + '" cy="' + cy + '" rx="' + rx + '" ry="' + ry + '" fill="' + f + '"' + (o || '') + '/>'; }
  function C(cx, cy, r, f, o) { return '<circle cx="' + cx + '" cy="' + cy + '" r="' + r + '" fill="' + f + '"' + (o || '') + '/>'; }
  function P(d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }
  function S(coul, w) { return ' stroke="' + coul + '" stroke-width="' + w + '"'; }
  function L(d, coul, w) { return P(d, 'none', S(coul, w)); }
  function ici(x, y, s, quoi) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')">' + quoi + '</g>'; }
  var TRAIT = '<g stroke="' + K.noir + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round" fill="none">';
  function svg(dedans, vb, attr) { return '<svg viewBox="' + (vb || '0 0 100 100') + '" aria-hidden="true"' + (attr || '') + '>' + TRAIT + dedans + '</g></svg>'; }

  var G = {};
  var FLAMME = 'M50 8C58 28 80 40 76 64C73 82 62 92 50 92C36 92 24 81 24 64C24 52 31 46 35 36C40 44 43 46 45 41C48 31 46 20 50 8Z';
  var COEUR = 'M50 46C55 55 63 61 62 73C61 82 56 87 50 87C43 87 38 81 38 73C38 63 46 57 50 46Z';
  G.flamme = P(FLAMME, K.orange) + P(COEUR, K.jaune, T);
  function petiteFlamme(x, y, s) { return ici(x, y, s, P(FLAMME, K.orange, S(K.noir, 3 / s > 9 ? 9 : 3 / s)) + P(COEUR, K.jaune, T)); }
  function vapeur(x, y) { return L('M' + x + ' ' + y + 'c-5-5 5-8 0-13M' + (x + 10) + ' ' + y + 'c-5-5 5-8 0-13', K.gris2, 2.5); }

  /* ───────── ce qui est dangereux ───────── */
  G.allumettes = R(16, 46, 66, 36, K.bleu, 4) + R(16, 70, 66, 12, K.bois2) + petiteFlamme(36, 46, 0.24) + L('M28 38L66 22', K.bois, 5) + C(70, 20, 5, K.rouge) + L('M40 42L80 32', K.bois, 5) + C(84, 31, 5, K.rouge);
  G.briquetEteint = R(34, 38, 30, 50, K.vert, 6) + R(34, 26, 22, 14, K.gris, 2) + C(60, 31, 6, K.gris2);
  G.briquet = R(34, 38, 30, 50, K.vert, 6) + R(34, 26, 22, 14, K.gris, 2) + C(60, 31, 6, K.gris2) + petiteFlamme(31, 0, 0.28);
  G.couteau = P('M8 56C24 40 44 38 60 40V58H8Z', K.acier) + R(58, 40, 36, 18, K.bois2, 7) + C(68, 49, 2, K.noir, T) + C(82, 49, 2, K.noir, T);
  G.ciseaux = P('M52 52L26 10l-7 5L45 56Z', K.acier) + P('M48 52L74 10l7 5L55 56Z', K.acier) + C(36, 76, 11, 'none', S(K.rouge, 7)) + C(64, 76, 11, 'none', S(K.rouge, 7)) + C(50, 51, 3, K.noir, T);
  G.casserole = vapeur(34, 34) + R(18, 48, 50, 30, K.gris, 6) + R(14, 44, 58, 8, K.gris2, 3) + R(70, 45, 28, 7, K.noir, 3);
  G.fer = vapeur(30, 34) + P('M10 74C12 50 34 42 70 42H86V74Z', K.bleu) + R(8, 72, 82, 8, K.gris, 3) + L('M36 42C36 26 78 26 80 42', K.noir, 6);
  G.medicaments = R(12, 38, 46, 42, K.blanc, 4) + R(29, 47, 12, 24, K.vert, 0, T) + R(23, 53, 24, 12, K.vert, 0, T) + R(60, 66, 32, 14, K.rouge, 7) + R(76, 66, 16, 14, K.blanc, 7) + C(72, 46, 8, K.blanc) + C(86, 54, 6, K.jaune);
  function clp(dedans) { return '<path d="M50 5L95 50 50 95 5 50Z" fill="#fff" stroke="#e02a20" stroke-width="7" stroke-linejoin="round"/><g stroke="none" fill="#151515">' + dedans + '</g>'; }
  var N = '#151515';
  var CLP = {
    inflammable: '<path d="M50 24C55 36 66 42 64 56C63 66 57 71 50 71C43 71 36 66 36 56C36 49 40 46 42 40C45 46 46 47 47 44C49 38 48 31 50 24Z"/><rect x="33" y="74" width="34" height="5"/>',
    comburant: '<path d="M50 20C54 29 61 33 60 43C59 47 57 50 54 51A12 12 0 1 1 46 51C43 50 41 47 40 43C40 38 43 36 44 32C46 36 47 37 48 35C49 31 49 25 50 20Z"/><circle cx="50" cy="62" r="6" fill="#fff"/><rect x="33" y="77" width="34" height="5"/>',
    explosif: '<circle cx="50" cy="56" r="11"/><path d="M50 40L46 22 54 28ZM38 46L20 38 30 50ZM62 46L80 36 70 50ZM36 62L18 70 32 68ZM64 62L82 72 68 68ZM44 70L36 84 50 74ZM58 70L64 84 52 74Z"/>',
    gaz: '<rect x="28" y="44" width="40" height="15" rx="7" transform="rotate(-28 50 52)"/><rect x="64" y="34" width="12" height="7" rx="2" transform="rotate(-28 50 52)" x-ignore=""/><rect x="34" y="72" width="32" height="5"/>',
    corrosif: '<path d="M22 24l16 8-4 8-16-8zM62 24l16-8 4 8-16 8z"/><path d="M32 42c2 4 3 6 0 8-3-2-2-4 0-8zM68 40c2 4 3 6 0 8-3-2-2-4 0-8z"/><path d="M14 58h26l-4-5h8l-4 5h10v6H14zM54 62c8-6 22-6 30-2v8H62c-4 0-8-2-8-6z"/><rect x="30" y="74" width="40" height="5"/>',
    toxique: '<path d="M50 20c11 0 17 8 17 17 0 6-3 10-6 12v7H39v-7c-3-2-6-6-6-12 0-9 6-17 17-17z"/><circle cx="43" cy="38" r="5" fill="#fff"/><circle cx="57" cy="38" r="5" fill="#fff"/><path d="M48 47h4l-2-5z" fill="#fff"/><path d="M28 62l44 16 2-5-44-16zM72 62L28 78l-2-5 44-16z"/>',
    nocif: '<path d="M44 24h12l-3 36h-6z"/><circle cx="50" cy="71" r="6.500"/>',
    sante: '<circle cx="50" cy="31" r="9"/><path d="M28 80c0-24 8-36 22-36s22 12 22 36z"/><path d="M50 50l3 8 8-3-4 7 7 4-8 1 1 8-7-5-7 5 1-8-8-1 7-4-4-7 8 3z" fill="#fff"/>',
    environnement: '<path d="M30 70V38h3v32zM31 46l-10-8 2-2 9 7zM32 42l9-10 2 2-9 10zM31 54l10-6 1 3-10 6z"/><path d="M48 66c8-8 20-8 28 0-8 8-20 8-28 0zM76 66l8-6v12z"/><circle cx="56" cy="64" r="1.800" fill="#fff"/><rect x="18" y="74" width="66" height="5"/>'
  };
  CLP.gaz = '<g transform="rotate(-28 50 52)"><rect x="26" y="44" width="40" height="16" rx="8"/><rect x="66" y="48" width="8" height="8"/><rect x="72" y="45" width="5" height="14" rx="1"/></g><rect x="34" y="74" width="32" height="5"/>';
  Object.keys(CLP).forEach(function (k) { G['clp_' + k] = clp(CLP[k]); });
  G.produit = P('M28 34h26v8l14 10v38H28Z', K.jaune) + R(32, 22, 18, 12, K.rouge, 3) + ici(32, 50, 0.32, clp(CLP.toxique));
  G.prise = R(22, 24, 56, 56, K.blanc, 12) + C(50, 52, 20, '#f1ede4') + C(42, 54, 3.5, K.noir, T) + C(58, 54, 3.5, K.noir, T) + C(50, 41, 2.5, K.gris2, T) + P('M84 4l-12 18h9l-7 16 18-22h-9z', K.jaune, S(K.noir, 2));
  G.bougieEteinte = R(38, 46, 24, 40, K.creme, 3) + L('M50 46v-8', K.noir, 3) + O(50, 88, 28, 6, K.bleu);
  G.bougie = R(38, 46, 24, 40, K.creme, 3) + L('M50 46v-8', K.noir, 2.5) + petiteFlamme(36, 6, 0.28) + O(50, 88, 28, 6, K.bleu);
  G.four = R(16, 14, 68, 74, K.gris, 6) + R(26, 40, 48, 38, K.noir, 4) + R(31, 45, 38, 28, K.orange, 3, T) + C(30, 27, 4, K.noir, T) + C(44, 27, 4, K.noir, T) + C(70, 27, 4, K.rouge, T);
  G.verreCasse = P('M18 84l12-38 12 32z', K.ciel) + P('M46 86l8-50 18 44z', K.ciel) + P('M72 64l16-12 2 30z', K.ciel) + P('M34 30l4-10 4 10 10 4-10 4-4 10-4-10-10-4z', K.blanc, S(K.gris2, 2));
  G.scie = P('M8 56L68 38v16L8 62Z', K.acier) + L('M8 62l5 5 5-6 5 5 5-7 5 5 5-7 5 5 5-7 5 5 5-7 5 5 5-6', K.noir, 2.5) + R(66, 32, 28, 30, K.bois, 6) + R(74, 40, 12, 14, K.creme, 5);
  G.aiguille = L('M16 86L78 22', K.gris2, 5) + O(80, 20, 4, 8, K.blanc, ' transform="rotate(44 80 20)"' + S(K.gris2, 3)) + L('M82 16C96 30 70 44 84 58C92 70 74 78 66 70', K.rouge, 3);
  G.cactus = R(40, 20, 20, 54, K.vert, 10) + R(22, 36, 12, 24, K.vert, 6) + R(30, 50, 14, 10, K.vert, 0, T) + R(66, 28, 12, 26, K.vert, 6) + R(56, 44, 14, 10, K.vert, 0, T) +
    L('M40 30l-6-3M60 36l6-3M40 46l-6-2M50 20v-7M60 60l6 2M22 42l-5-3M78 34l5-3M44 34l3 3M54 50l3 3', K.noir, 2) + P('M32 72h36l-5 20H37Z', K.orange);
  G.punaise = P('M46 60h8l-4 32z', K.acier) + R(45, 50, 10, 12, K.rouge2) + C(50, 34, 22, K.rouge) + O(43, 27, 7, 4, '#ff8d85', T);
  G.rose = L('M50 94C50 72 48 62 52 46', K.vert2, 5) + P('M50 76l-11-5 11-3z', K.vert2) + P('M51 62l11-6-10-2z', K.vert2) + P('M50 84C60 74 72 76 74 84C66 90 56 90 50 84Z', K.vert) + C(52, 30, 18, K.rouge) + L('M52 30c-6-4-2-10 4-8 7 2 6 12-3 13-10 0-12-12-4-17', K.rouge2, 2.5);
  G.abeille = O(42, 34, 14, 10, K.ciel) + O(60, 32, 14, 10, K.ciel) + O(50, 58, 26, 18, K.jaune) + L('M42 42v32M54 41v34M65 45v26', K.noir, 5) + P('M76 58l14 3-14 4z', K.noir) + C(30, 54, 3, K.noir, T) + L('M26 46l-6-8M32 44l-2-9', K.noir, 2.5);
  G.bouilloire = vapeur(84, 38) + P('M28 86C22 62 30 38 50 38C70 38 78 62 72 86Z', K.rouge) + P('M72 58l16-10 3 6-15 13z', K.rouge) + L('M34 40C34 20 66 20 66 40', K.noir, 5) + C(50, 35, 4, K.noir, T);
  G.barbecue = L('M34 68L26 94M66 68l8 26', K.noir, 4) + petiteFlamme(30, 12, 0.26) + petiteFlamme(48, 16, 0.24) + P('M16 44h68C84 64 68 72 50 72C32 72 16 64 16 44Z', K.noir) + L('M18 44h64', K.gris2, 4);
  G.rasoir = R(45, 38, 10, 52, K.bleu, 5) + R(26, 20, 48, 18, K.gris, 4) + L('M32 29h36', K.noir, 2.5);
  G.seche = L('M57 90C57 100 82 98 92 84', K.noir, 3) + R(50, 54, 14, 36, K.violet, 5) + P('M14 28h46c10 0 16 7 16 15s-6 15-16 15H14Z', K.violet) + R(6, 31, 10, 24, K.gris2, 2) + L('M62 34v18', K.noir, 2.5);
  G.multiprise = L('M24 38C24 20 14 16 12 6M42 38C42 22 46 16 44 6M60 38C60 22 66 18 68 8M78 38C78 26 88 22 90 12', K.noir, 3) + R(8, 54, 84, 24, K.blanc, 7) + R(17, 36, 14, 22, K.noir, 3) + R(35, 36, 14, 22, K.noir, 3) + R(53, 36, 14, 22, K.noir, 3) + R(71, 36, 14, 22, K.noir, 3) +
    P('M50 80l-7 10h6l-4 9 11-12h-6z', K.jaune, S(K.noir, 2));
  G.essence = P('M22 32h40l14 12v46H22Z', K.rouge) + R(30, 22, 22, 12, K.rouge, 3) + P('M62 32l14-12 5 5-9 11', K.jaune) + ici(30, 50, 0.34, clp(CLP.inflammable));
  G.tondeuse = L('M66 62L92 20M84 18l14 8', K.noir, 4) + P('M14 62h54l8 16H10Z', K.vert) + R(28, 46, 26, 18, K.noir, 4) + C(24, 82, 9, K.noir) + C(24, 82, 3, K.gris, T) + C(64, 82, 9, K.noir) + C(64, 82, 3, K.gris, T);
  G.secateur = L('M47 56L32 92', K.rouge, 9) + L('M53 56l17 36', K.rouge, 9) + P('M50 56L30 16c-9 6-9 17-3 25Z', K.acier) + P('M50 56L64 14c8 5 10 15 6 24Z', K.acier) + C(50, 55, 4, K.noir, T);
  G.piscine = O(50, 60, 47, 27, K.blanc) + O(50, 60, 39, 20, K.bleu) + L('M26 58c5-4 9 4 14 0M48 66c5-4 9 4 14 0M60 54c5-4 9 4 14 0', K.blanc, 2.5) + L('M80 40v22M88 42v22M80 48h8M80 55h8', K.gris2, 3);
  G.echelleBois = L('M22 96L52 6M56 96l22-88', K.bois2, 6) + L('M28 80l32 1M34 62l31 1M40 44l29 1M46 26l27 1', K.bois2, 5);
  G.flaque = O(50, 72, 42, 15, '#9fd4f2') + O(38, 68, 12, 4, K.blanc, T) + P('M70 34c5 8 7 11 7 15a7 7 0 0 1-14 0c0-4 2-7 7-15z', '#9fd4f2');
  G.torchon = P('M22 18h52l6 62-14 8-12-8-12 8-14-8z', K.blanc) + L('M26 30h46M25 42h48', K.rouge, 4);
  G.rateau = L('M50 84L92 96', K.bois2, 6) + R(12, 74, 74, 10, K.gris2, 4) + L('M20 74V54M32 74V54M44 74V54M56 74V54M68 74V54M80 74V54', K.gris2, 5);
  G.peinture = R(20, 42, 60, 46, K.gris, 6) + O(50, 42, 30, 9, '#eef1f3') + O(50, 42, 22, 5, K.bleu, T) + P('M70 44c0 10 8 12 6 22-1 5-8 5-8-1z', K.bleu) + ici(34, 54, 0.3, clp(CLP.nocif));
  G.robinet = vapeur(74, 50) + R(63, 56, 10, 34, '#bfe3f5', 5, T) + P('M24 32h34c12 0 18 7 18 17v7H60v-6c0-3-2-4-5-4H24Z', K.gris) + R(30, 16, 18, 16, K.rouge, 4);
  G.sac = L('M36 38C36 14 64 14 64 38', K.gris2, 4) + P('M22 38h56l6 54H16Z', '#e3f3fb') + L('M32 52c8 10 28 10 36 0', K.gris2, 2.5);
  G.cable = L('M6 72C24 50 36 88 54 66', K.noir, 7) + L('M54 66l5-4', K.orange, 4) + P('M66 40l3 8 8-4-4 8 8 3-8 3 4 8-8-4-3 8-3-8-8 4 4-8-8-3 8-3-4-8 8 4z', K.jaune, S(K.noir, 2)) + R(80, 64, 14, 18, K.noir, 3);

  /* ───────── ce qui ne l'est pas ───────── */
  G.doudou = C(33, 24, 9, K.bois) + C(67, 24, 9, K.bois) + O(28, 66, 8, 12, K.bois) + O(72, 66, 8, 12, K.bois) + O(38, 90, 10, 6, K.bois) + O(62, 90, 10, 6, K.bois) + O(50, 70, 21, 21, K.bois) + O(50, 72, 11, 12, K.creme, T) +
    C(50, 36, 21, K.bois) + O(50, 43, 9, 7, K.creme, T) + C(42, 33, 2.6, K.noir, T) + C(58, 33, 2.6, K.noir, T) + O(50, 40, 3, 2, K.noir, T) + L('M46 45q4 4 8 0', K.noir, 2);
  G.ballon = C(50, 52, 36, K.rouge) + P('M17 40C36 52 64 52 83 40C86 48 86 58 83 66C64 54 36 54 17 66C14 58 14 48 17 40Z', K.blanc, T) + C(50, 52, 36, 'none') + P('M50 44l2 5h5l-4 3 2 6-5-4-5 4 2-6-4-3h5z', K.jaune, T);
  G.livre = R(20, 18, 60, 68, K.vert, 5) + R(20, 18, 12, 68, K.vert2, 3) + R(42, 32, 28, 16, K.creme, 3) + L('M48 40h16', K.noir, 2);
  G.cubes = R(12, 54, 34, 34, K.rouge, 5) + R(50, 54, 34, 34, K.bleu, 5) + R(31, 18, 34, 34, K.jaune, 5) + C(29, 71, 7, K.blanc, T) + R(60, 64, 14, 14, K.blanc, 2, T) + P('M48 26l8 16H40z', K.blanc, T);
  G.voiturette = P('M10 68c0-8 4-11 10-11l9-15h30l11 15c12 0 18 3 18 11v8H10Z', K.bleu) + P('M33 57l6-10h20l7 10z', K.ciel, S(K.noir, 2)) + C(32, 77, 10, K.noir) + C(32, 77, 3.5, K.gris, T) + C(68, 77, 10, K.noir) + C(68, 77, 3.5, K.gris, T);
  G.coussin = P('M16 30C40 24 60 24 84 30C90 46 90 62 84 78C60 84 40 84 16 78C10 62 10 46 16 30Z', K.violet) + C(50, 54, 4, K.noir, T) + L('M30 40c8 4 12 10 16 12M70 40c-8 4-12 10-16 12M32 70c6-6 10-10 14-12M68 70c-6-6-10-10-14-12', '#7b62b8', 2.5);
  G.pomme = P('M50 36C36 24 16 34 18 56C20 78 36 94 50 86C64 94 80 78 82 56C84 34 64 24 50 36Z', K.rouge) + L('M50 36C50 28 52 22 56 16', K.bois2, 4) + P('M56 24C64 14 76 16 78 24C70 30 62 30 56 24Z', K.vert) + O(34, 52, 5, 9, '#ff8d85', T);
  G.canard = O(46, 66, 32, 21, K.jaune) + C(68, 40, 16, K.jaune) + P('M81 40l15 4-14 7z', K.orange) + C(71, 36, 2.8, K.noir, T) + P('M28 64C34 54 50 54 56 66C48 76 34 76 28 64Z', K.jaune2);
  G.plante = O(34, 40, 10, 22, K.vert, ' transform="rotate(-28 34 40)"') + O(66, 40, 10, 22, K.vert, ' transform="rotate(28 66 40)"') + O(50, 34, 10, 24, K.vert) + P('M30 62h40l-6 30H36Z', K.orange) + R(27, 58, 46, 8, K.orange, 3);
  G.arrosoir = L('M28 48C8 48 8 78 28 78', K.bleu2, 5) + P('M68 58l22-18 5 6-20 24z', K.bleu) + R(28, 40, 42, 46, K.bleu, 7) + O(92, 42, 5, 8, K.bleu2, ' transform="rotate(40 92 42)"');
  G.fleur = L('M50 56v38', K.vert2, 5) + P('M50 82C40 72 30 74 28 80C36 88 44 88 50 82Z', K.vert) + C(50, 22, 12, K.rose) + C(30, 36, 12, K.rose) + C(70, 36, 12, K.rose) + C(38, 56, 12, K.rose) + C(62, 56, 12, K.rose) + C(50, 40, 11, K.jaune);
  G.serviette = L('M30 12h40', K.gris2, 5) + R(22, 14, 56, 70, K.ciel, 5) + R(22, 62, 56, 9, K.bleu, 0, T) + R(22, 50, 56, 4, K.bleu, 0, T) + R(22, 14, 56, 70, 'none', 5);
  G.brosse = R(53, 14, 8, 52, K.vert, 3) + R(51, 8, 12, 16, K.blanc, 3) + R(40, 22, 7, 46, K.rose, 3) + P('M30 50h40l-5 42H35Z', '#e3f3fb') + L('M34 62h32', K.gris2, 2);
  G.velo = C(24, 66, 17, 'none', S(K.noir, 5)) + C(76, 66, 17, 'none', S(K.noir, 5)) + L('M24 66l16-28h28l8 28M40 38l12 28h-28M52 66l16-28M36 32h10M66 30l-2-8h10', K.rouge, 4) + C(80, 20, 5, K.jaune);

  /* ───────── les véhicules et les bruits ───────── */
  function roue(x, y) { return C(x, y, 10, K.noir) + C(x, y, 4, K.gris, T); }
  G.camion = R(74, 20, 10, 10, K.bleu, 4) + R(8, 28, 56, 7, K.gris, 2) + L('M16 28v7M26 28v7M36 28v7M46 28v7M56 28v7', K.gris2, 2.5) + R(6, 40, 64, 36, K.rouge, 4) + R(66, 30, 28, 46, K.rouge, 6) + R(74, 37, 15, 15, K.ciel, 3) +
    R(6, 60, 88, 6, K.jaune, 0, T) + C(38, 50, 7, K.jaune2) + C(38, 50, 2.5, K.noir, T) + R(6, 40, 64, 36, 'none', 4) + roue(26, 78) + roue(74, 78);
  G.ambulance = R(40, 22, 12, 9, K.bleu, 4) + P('M6 30h58l26 20v26H6Z', K.blanc) + P('M64 37l17 13H64Z', K.ciel, S(K.noir, 2)) + R(6, 64, 84, 5, K.rouge, 0, T) + R(6, 69, 84, 4, K.jaune, 0, T) + R(29, 36, 9, 24, K.bleu, 2, T) + R(21.5, 43.5, 24, 9, K.bleu, 2, T) +
    P('M6 30h58l26 20v26H6Z') + roue(26, 78) + roue(72, 78);
  G.police = R(44, 26, 12, 9, K.bleu, 4) + P('M4 64c0-7 5-9 11-9l9-16c2-3 4-4 8-4h30c4 0 6 1 8 4l10 16c10 0 14 2 14 9v12H4Z', K.blanc) + P('M29 55l7-13h13v13zM53 42h13l8 13H53z', K.ciel, S(K.noir, 2)) +
    R(4, 62, 90, 6, K.bleu2, 0, T) + R(4, 68, 90, 3, K.rouge, 0, T) + P('M4 64c0-7 5-9 11-9l9-16c2-3 4-4 8-4h30c4 0 6 1 8 4l10 16c10 0 14 2 14 9v12H4Z') + roue(26, 78) + roue(74, 78);
  G.bus = R(4, 26, 92, 50, K.vert, 8) + R(10, 34, 16, 16, K.ciel, 3) + R(30, 34, 16, 16, K.ciel, 3) + R(50, 34, 16, 16, K.ciel, 3) + R(72, 34, 18, 34, K.ciel, 3) + R(4, 58, 64, 5, K.blanc, 0, T) + roue(24, 78) + roue(62, 78);
  G.tracteur = L('M58 30V12', K.noir, 5) + R(40, 44, 46, 24, K.vert, 5) + P('M14 28h30v40H14Z', K.vert) + R(20, 34, 18, 16, K.ciel, 3) + C(30, 72, 19, K.noir) + C(30, 72, 8, K.jaune) + C(76, 80, 11, K.noir) + C(76, 80, 4, K.jaune);
  G.oiseau = O(48, 60, 26, 20, K.jaune) + C(68, 42, 14, K.jaune) + P('M80 40l14 4-13 6z', K.orange) + C(71, 38, 2.6, K.noir, T) + P('M30 58C38 48 52 50 56 62C48 70 36 70 30 58Z', K.jaune2) + L('M44 80v10M54 80v10', K.orange, 3) + P('M22 62L8 54l4 16z', K.jaune2) +
    L('M22 26v-14l10-3v13', K.noir, 2.5) + C(19, 27, 4, K.noir, T) + C(29, 23, 4, K.noir, T);
  G.telephone = R(28, 8, 44, 84, K.noir, 9) + R(33, 16, 34, 60, K.ciel, 3, T) + C(50, 84, 3, K.gris, T) + C(50, 46, 13, K.vert, T) + P('M44 40c-2 6 6 14 12 12l-1-4-4-1-2 2c-2-1-3-2-4-4l2-2-1-4z', K.blanc, T);
  G.europe = R(8, 22, 84, 56, '#2a4fa8', 6) + [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11].map(function (i) { var a = i * Math.PI / 6; return C(Math.round((50 + 19 * Math.cos(a)) * 10) / 10, Math.round((50 + 19 * Math.sin(a)) * 10) / 10, 3, K.jaune, T); }).join('');

  /* ───────── les gens, les gestes, les lieux ───────── */
  G.appeler = P('M46 92C46 58 52 44 66 44C80 44 86 58 86 92Z', K.bleu) + C(66, 26, 14, K.peau) + P('M52 22c2-12 26-12 28 0-8-4-20-4-28 0z', K.bois2) + C(61, 27, 1.8, K.noir, T) + C(71, 27, 1.8, K.noir, T) + L('M62 33q4 3 8 0', K.noir, 2) +
    P('M12 92C12 74 16 66 26 66C36 66 40 74 40 92Z', K.jaune) + L('M36 72l10-12', K.peau, 6) + C(26, 52, 11, K.peau) + P('M15 50c2-10 20-10 22 0-6-3-16-3-22 0z', K.noir) + C(22, 53, 1.6, K.noir, T) + C(30, 53, 1.6, K.noir, T) + O(26, 58, 2.5, 2, K.rouge2, T) +
    L('M40 46l5-4M41 52h7', K.rouge, 3);
  G.toucher = R(32, 44, 38, 44, K.peau, 12) + R(33, 14, 9, 38, K.peau, 4.5) + R(43, 8, 9, 44, K.peau, 4.5) + R(53, 11, 9, 40, K.peau, 4.5) + R(62, 20, 8, 32, K.peau, 4) + R(16, 50, 11, 28, K.peau, 5.5, ' transform="rotate(-35 21 64)"') + R(34, 50, 34, 20, K.peau, 0, T);
  G.gouter = C(46, 52, 36, K.peau) + P('M12 44C14 10 78 10 80 44 62 30 30 30 12 44Z', K.bois2) + C(34, 48, 3.4, K.noir, T) + C(58, 48, 3.4, K.noir, T) + O(46, 70, 11, 9, K.rouge2) + C(80, 72, 8, K.blanc) + L('M75 72h10', K.gris2, 2);
  G.cacher = R(10, 58, 6, 30, K.bois2) + R(84, 58, 6, 30, K.bois2) + R(16, 60, 68, 26, '#4a4458', 0, T) + C(42, 74, 6, K.blanc, T) + C(58, 74, 6, K.blanc, T) + C(43, 75, 2.6, K.noir, T) + C(59, 75, 2.6, K.noir, T) +
    R(6, 40, 88, 22, K.violet, 7) + R(12, 26, 30, 16, K.blanc, 7);
  function nuage(x, y, s, coul) { return ici(x, y, s, C(30, 56, 18, coul, T) + C(52, 44, 22, coul, T) + C(72, 56, 17, coul, T) + C(50, 62, 18, coul, T)); }
  G.fumee = nuage(0, 0, 1, K.gris2) + nuage(8, 6, 0.86, K.gris) + L('M30 86c-6-6 6-10 0-16M70 86c-6-6 6-10 0-16', K.gris2, 3);
  G.baisser = nuage(-14, -32, 0.9, K.gris) + nuage(36, -34, 0.86, K.gris2) + O(44, 72, 24, 11, K.bleu) + L('M30 78l-4 14M58 78l6 14M24 70l-10 16', K.bleu2, 6) + C(74, 62, 11, K.peau) + P('M64 58c2-10 20-10 21 1-6-4-14-4-21-1z', K.bois2) + C(78, 64, 1.6, K.noir, T) +
    P('M10 44v12h-6l10 10 10-10h-6V44z', K.vert, S(K.noir, 2));
  G.porte = R(24, 8, 52, 86, K.bois2, 3) + R(29, 13, 42, 81, K.bois, 2) + R(35, 20, 30, 26, K.bois2, 2, ' opacity=".35"' + T) + R(35, 54, 30, 32, K.bois2, 2, ' opacity=".35"' + T) + C(64, 52, 4, K.jaune);
  G.sortir = R(14, 8, 46, 86, K.ciel, 2) + P('M60 8l24 10v84l-24-8z', K.bois) + C(66, 54, 3, K.jaune) + P('M20 44h18V34l18 17-18 17V58H20z', K.vert);
  G.fenetre = R(14, 14, 72, 72, K.ciel, 4) + L('M50 14v72M14 50h72', K.blanc, 6) + R(14, 14, 72, 72, 'none', 4) + L('M50 14v72M14 50h72', K.noir, 1.5) + C(68, 66, 9, K.peau) + L('M78 60l8-12', K.peau, 5);
  G.ascenseur = R(16, 10, 68, 82, K.gris, 4) + R(24, 26, 25, 60, K.acier, 0) + R(51, 26, 25, 60, K.acier, 0) + P('M42 14l6 8H36zM58 22l6-8H52z', K.noir, T);
  G.escalier = P('M8 90V74h18V58h18V42h18V26h18V10h12v80z', K.bois) + L('M8 62L64 6', K.bois2, 4);
  G.rassemblement = R(46, 66, 8, 30, K.gris2) + R(18, 8, 64, 60, K.vert, 7) + C(42, 34, 4.5, K.blanc, T) + C(58, 34, 4.5, K.blanc, T) + C(50, 28, 4.5, K.blanc, T) + P('M34 54c0-9 4-13 8-13 3 0 5 1 8 1s5-1 8-1c4 0 8 4 8 13z', K.blanc, T) +
    P('M24 14l10 2-3 3 6 6-3 3-6-6-3 3zM76 14l-10 2 3 3-6 6 3 3 6-6 3 3z', K.blanc, T);
  G.detecteur = C(50, 52, 36, K.blanc) + C(50, 52, 24, 'none', S(K.gris, 3)) + L('M34 52h10M56 52h10M50 36v10M50 58v10', K.gris2, 3) + C(50, 52, 5, K.rouge, T) + L('M8 30c-6 12-6 30 0 44M92 30c6 12 6 30 0 44', K.rouge, 3.5);
  G.pile = R(22, 34, 56, 34, K.jaune2, 5) + R(22, 34, 20, 34, K.noir, 5) + R(78, 44, 7, 14, K.gris2, 2) + L('M56 51h12M62 45v12', K.noir, 3);
  G.loupe = L('M62 62l26 26', K.bois2, 11) + C(42, 42, 27, K.ciel, S(K.noir, 6)) + L('M28 38c2-8 8-12 14-12', K.blanc, 4);
  G.plan = R(10, 14, 80, 72, K.blanc, 5) + L('M10 46h30M40 14v20M40 46v16M60 86V58M60 58h30', K.noir, 3) + L('M24 30v30h24v14h34', K.vert, 4.5, ' stroke-dasharray="1 9"') + C(24, 28, 5, K.rouge, T) + P('M82 66l2.500 5 5.500.500-4 4 1 5.500-5-2.500-5 2.500 1-5.500-4-4 5.500-.500z', K.vert, T);
  G.plan = G.plan.replace(' stroke-dasharray="1 9"', '');
  G.bulle = P('M10 14h80v50H46L26 84V64H10Z', K.blanc) + C(34, 39, 4.5, K.rouge, T) + C(50, 39, 4.5, K.rouge, T) + C(66, 39, 4.5, K.rouge, T);
  G.maison = P('M50 8L6 46h12v44h64V46h12Z', K.creme) + P('M50 8L6 46h88Z', K.rouge) + R(42, 60, 16, 30, K.bois2, 2) + R(24, 54, 12, 12, K.ciel, 2) + R(64, 54, 12, 12, K.ciel, 2);
  G.placard = R(12, 10, 76, 50, K.bois, 5) + L('M50 10v50', K.bois2, 3) + C(43, 36, 3, K.jaune) + C(57, 36, 3, K.jaune) + P('M50 66l-12 14h8v14h8V80h8z', K.vert);
  G.chat = L('M70 84c14 0 18-12 12-22', K.orange, 7) + O(50, 68, 22, 24, K.orange) + P('M33 26l1-20 16 12z', K.orange) + P('M67 26l-1-20-16 12z', K.orange) + C(50, 36, 20, K.orange) + O(50, 76, 10, 13, K.creme, T) +
    O(42, 34, 2.6, 3.6, K.noir, T) + O(58, 34, 2.6, 3.6, K.noir, T) + P('M47 41h6l-3 3z', K.rose, S(K.noir, 1.5)) + L('M50 44v3M44 49q6 4 12 0M30 40l-10-2M30 44l-10 2M70 40l10-2M70 44l10 2', K.noir, 1.8);
  G.enfant = C(50, 50, 34, K.peau) + P('M18 44C18 8 82 8 82 44C66 30 34 30 18 44Z', K.bois2) + C(38, 54, 3.5, K.noir, T) + C(62, 54, 3.5, K.noir, T) + L('M40 66q10 8 20 0', K.noir, 3) + C(28, 62, 5, K.rose, T) + C(72, 62, 5, K.rose, T);

  /* ───────── les signes des boutons ───────── */
  G.pouce = C(50, 50, 45, K.vert) + P('M27 48h11v28H27zM42 48l9-22c8 0 11 6 9 14l-1 5h12c6 0 8 6 5 9 3 3 2 7-1 9 2 3 0 7-3 8 1 4-2 6-6 6H50c-4 0-8-2-8-4z', K.blanc, S(K.noir, 2.5));
  G.stop = C(50, 50, 45, K.rouge) + '<g stroke-width="2.500">' + R(35, 44, 32, 34, K.blanc, 11) + R(35, 20, 7.5, 32, K.blanc, 3.7) + R(43.5, 15, 7.5, 36, K.blanc, 3.7) + R(52, 17, 7.5, 34, K.blanc, 3.7) + R(60, 24, 7, 28, K.blanc, 3.5) +
    R(21, 48, 9, 24, K.blanc, 4.5, ' transform="rotate(-35 25.500 60)"') + R(36.5, 46, 29, 14, K.blanc, 0, T) + '</g>';
  G.epine = P('M50 4l9 28 29-10-21 23 27 15-31 3 5 31-17-26-22 22 8-30-31-4 28-13-15-27 27 16z', K.jaune);
  G.oui = C(50, 50, 45, K.vert) + L('M28 52l15 15 30-32', K.blanc, 11);
  G.non = C(50, 50, 45, K.rouge) + L('M32 32l36 36M68 32L32 68', K.blanc, 11);

  /* ───────── la tenue et le matériel ───────── */
  G.pantalon = P('M28 12h44l6 78H56L50 44 44 90H22Z', K.marine) + P('M24.500 66h20.500l-1 8H24zM55 66h20.500l.500 8H56z', K.jaune, T) + L('M36 12v10M64 12v10', K.jaune, 3) + P('M28 12h44l6 78H56L50 44 44 90H22Z');
  G.bottes = P('M52 22h20v40h12c8 0 10 6 10 12v10H52Z', '#4a4046') + P('M12 14h22v46h14c8 0 10 6 10 12v12H12Z', K.noir) + R(12, 78, 46, 6, K.jaune, 0, T) + P('M12 14h22v46h14c8 0 10 6 10 12v12H12Z');
  G.veste = P('M30 18l12-6h16l12 6 18 24-12 10-8-9v47H32V43l-8 9-12-10z', K.marine) + R(32, 64, 36, 8, K.jaune, 0, T) + P('M15 38l10 9-3 4-10-9zM85 38l-10 9 3 4 10-9z', K.jaune, T) + L('M50 14v76', K.noir, 2) +
    P('M30 18l12-6h16l12 6 18 24-12 10-8-9v47H32V43l-8 9-12-10z');
  G.casque = P('M16 62C16 30 32 14 50 14C68 14 84 30 84 62Z', K.rouge) + R(45, 8, 10, 54, K.jaune, 5) + R(8, 60, 84, 12, K.rouge2, 6) + P('M38 44h24l-3 12H41z', K.jaune);
  G.gants = R(28, 78, 46, 14, K.noir, 3) + R(30, 40, 42, 42, K.jaune2, 11) + R(30, 14, 9.5, 36, K.jaune2, 4.7) + R(41, 8, 9.5, 42, K.jaune2, 4.7) + R(52, 10, 9.5, 40, K.jaune2, 4.7) + R(62.5, 18, 9, 32, K.jaune2, 4.5) +
    R(15, 46, 11, 28, K.jaune2, 5.5, ' transform="rotate(-32 20 60)"') + R(31.5, 44, 39, 16, K.jaune2, 0, T);
  G.lance = L('M20 52C4 52 2 72 10 88', K.jaune2, 9) + R(34, 58, 11, 24, K.noir, 4) + R(18, 42, 44, 18, K.rouge, 5) + P('M62 40l22 5v12l-22 5z', K.gris) + P('M90 44l6-3M91 51h7M90 58l6 3', K.bleu, S(K.bleu, 3.5));
  G.tuyau = C(48, 52, 34, 'none', S(K.noir, 12)) + C(48, 52, 34, 'none', S(K.jaune2, 7)) + C(48, 52, 20, 'none', S(K.noir, 12)) + C(48, 52, 20, 'none', S(K.jaune2, 7)) + C(48, 52, 6, K.jaune2) + R(78, 74, 18, 12, K.gris, 3);
  G.grandeEchelle = L('M22 62L84 10M32 68l60-50', K.gris2, 4) + L('M34 52l9 8M46 42l9 8M58 32l9 8M70 22l9 8', K.gris2, 3) + R(8, 64, 62, 20, K.rouge, 4) + R(60, 54, 22, 30, K.rouge, 5) + R(66, 59, 11, 10, K.ciel, 2) + roue(24, 86) + roue(66, 86);
  G.ari = L('M38 30C24 34 22 60 30 78M62 30c14 4 16 30 8 48', K.noir, 5) + R(36, 26, 28, 60, K.jaune, 13) + R(44, 14, 12, 14, K.gris2, 3) + L('M36 46h28M36 66h28', K.noir, 3) + L('M56 16C78 10 86 20 84 32', K.noir, 3) + O(84, 44, 11, 13, K.gris) + O(84, 42, 6, 6, K.ciel);
  G.hache = R(40, 20, 9, 74, K.bois, 4, ' transform="rotate(24 44 57)"') + P('M50 12l24 6c6 8 6 20 2 28l-26-8c2-9 2-17 0-26z', K.rouge) + L('M75 19c5 8 5 18 1 26', K.acier, 4);
  G.extincteur = L('M58 26C78 26 80 44 74 58', K.noir, 4) + R(32, 30, 34, 60, K.rouge, 11) + R(41, 20, 16, 12, K.noir, 3) + L('M41 20l-13-7M57 22h14', K.noir, 5) + R(39, 48, 20, 16, K.blanc, 3, T) + P('M72 56l8 4-4 8-8-4z', K.noir);
  G.radio = L('M42 30V6', K.noir, 5) + R(32, 28, 36, 64, K.noir, 7) + R(39, 36, 22, 14, K.vert, 2, T) + L('M40 62h20M40 70h20M40 78h20', K.gris2, 3) + C(60, 22, 5, K.rouge);
  G.lampe = P('M26 26L2 12v70l24-14z', '#fff3a8', T + ' opacity=".9"') + P('M44 30l-18-8v52l18-8z', K.gris) + R(44, 34, 48, 28, K.jaune, 6) + R(58, 30, 14, 7, K.noir, 3);
  G.gyro = L('M14 40L4 34M50 24V10M86 40l10-6M28 28l-7-10M72 28l7-10', K.bleu, 5) + P('M26 68C26 34 74 34 74 68Z', K.bleu) + O(42, 52, 5, 9, K.ciel, T + ' transform="rotate(20 42 52)"') + R(18, 66, 64, 14, K.noir, 5);
  G.parapluie = L('M50 12V84C50 96 36 96 36 84', K.noir, 4) + P('M6 54C10 26 30 12 50 12C70 12 90 26 94 54C86 47 79 47 72 54C65 47 57 47 50 54C43 47 35 47 28 54C21 47 14 47 6 54Z', K.violet);
  G.guitare = R(46, 4, 8, 42, K.bois2, 2) + O(50, 46, 17, 15, K.bois) + O(50, 72, 25, 22, K.bois) + C(50, 62, 8, K.bois2) + L('M48 8v72M52 8v72', K.noir, 1.2) + R(40, 80, 20, 5, K.noir, 2);
  G.gateau = R(16, 50, 68, 36, K.rose, 7) + P('M16 56c0-8 8-12 16-12h36c8 0 16 4 16 12 0 8-8 8-11 2-3 8-12 8-14 0-3 8-12 8-14 0-3 8-12 8-14 0-3 6-15 6-15-2z', K.blanc) + C(50, 36, 9, K.rouge) + L('M50 28c2-6 6-8 10-9', K.vert2, 3);

  /* ───────── ce qui brûle, ce qui ne brûle pas ───────── */
  G.bois = R(10, 54, 72, 24, K.bois, 12) + O(82, 66, 8, 12, K.creme) + C(82, 66, 3, 'none', S(K.bois2, 2)) + R(20, 30, 66, 22, K.bois, 11, ' transform="rotate(-8 50 42)"') + L('M24 66h30M34 44l24-3', K.bois2, 2.5);
  G.papier = P('M24 10h38l14 14v66H24Z', K.blanc) + P('M62 10v14h14', K.creme) + L('M34 38h32M34 50h32M34 62h32M34 74h20', K.gris2, 3);
  G.pierre = P('M14 76C10 54 26 34 48 32C70 30 90 46 88 70C87 84 70 88 50 88C32 88 16 86 14 76Z', K.gris) + L('M40 46l8 12-6 10M66 52l-6 10', K.gris2, 3);
  G.eau = P('M50 8C64 32 78 46 78 62C78 80 66 92 50 92C34 92 22 80 22 62C22 46 36 32 50 8Z', K.bleu) + P('M34 62c0 8 5 14 12 16', 'none', S(K.blanc, 4));
  G.sable = P('M6 86C28 82 38 40 50 40C62 40 72 82 94 86Z', '#f0d38a') + C(40, 70, 1.8, K.bois2, T) + C(56, 62, 1.8, K.bois2, T) + C(50, 78, 1.8, K.bois2, T) + C(66, 78, 1.8, K.bois2, T) + C(30, 80, 1.8, K.bois2, T);
  G.cle = C(28, 50, 16, 'none', S(K.noir, 13)) + C(28, 50, 16, 'none', S(K.gris, 8)) + R(42, 44, 50, 12, K.gris, 3) + R(72, 54, 8, 12, K.gris, 2) + R(84, 54, 7, 9, K.gris, 2);
  G.glacon = P('M50 14l32 17v36L50 86 18 67V31Z', '#dff3fc') + L('M18 31l32 18 32-18M50 49v37', K.gris2, 2.5) + L('M28 44v14', K.blanc, 4);
  G.tissu = P('M14 30c14-8 22 6 36 0s22-8 36 0v44c-14-8-22 6-36 0s-22-8-36 0z', K.rose) + L('M14 44c14-8 22 6 36 0s22-8 36 0M14 58c14-8 22 6 36 0s22-8 36 0', K.blanc, 4);

  // le triangle du feu ; sans : le côté qu'on enlève ('air', 'chaleur', 'combustible'), et la flamme s'éteint
  function triangle(sans) {
    function cote(d, coul, mot, tx, ty, rot, nom) {
      var off = sans === nom;
      return P(d, 'none', S(off ? '#d5d9dc' : coul, 15) + (off ? ' stroke-dasharray="1 20"' : '')) +
        (off ? '' : '<text x="' + tx + '" y="' + ty + '" transform="rotate(' + rot + ' ' + tx + ' ' + ty + ')" text-anchor="middle" dominant-baseline="central" font-size="9.500" font-weight="800" fill="#fff" stroke="none">' + mot + '</text>');
    }
    return cote('M50 10L10 84', K.bleu, 'air', 30, 47, -61.6, 'air') + cote('M50 10L90 84', K.rouge, 'chaleur', 70, 47, 61.6, 'chaleur') + cote('M10 84H90', K.bois2, 'combustible', 50, 84.5, 0, 'combustible') +
      (sans ? nuage(32, 34, 0.36, K.gris2) : ici(34, 36, 0.32, P(FLAMME, K.orange, S(K.noir, 8)) + P(COEUR, K.jaune, T)));
  }
  G.triangle = triangle('');
  G.triangle_air = triangle('air'); G.triangle_chaleur = triangle('chaleur'); G.triangle_combustible = triangle('combustible');

  /* ───────── Pimpon, le dalmatien de la caserne ───────── */
  // humeur : '', 'joie', 'oups' ; casque : avec ou sans
  function tete(humeur, casque) {
    var bouche = humeur === 'joie' ? P('M41 67Q50 82 59 67Z', '#b8322c', S(K.noir, 2.5)) + P('M46 72q4 6 8 0z', K.rose, T) : humeur === 'oups' ? O(50, 71, 3.5, 4, K.noir, T) : L('M43 68Q50 75 57 68', K.noir, 2.5);
    return P('M23 38C7 36 3 60 11 72C21 74 27 62 28 46Z', K.noir) + P('M77 38C93 36 97 60 89 72C79 74 73 62 72 46Z', K.noir) + O(50, 56, 30, 28, K.blanc) +
      O(37, 50, 10, 11, K.noir, T) + C(67, 40, 3, K.noir, T) + C(73, 58, 2.5, K.noir, T) + C(62, 77, 2, K.noir, T) + C(30, 70, 2.2, K.noir, T) +
      C(37, 51, 5, K.blanc, T) + C(38, 52, 2.8, K.noir, T) + C(62, 51, 3.4, K.noir, T) + C(63, 50, 1, K.blanc, T) + C(39, 51, 1, K.blanc, T) +
      (humeur === 'oups' ? L('M30 40l12 3M70 40l-12 3', K.noir, 2.5) : '') +
      O(50, 66, 13, 10, '#fff6ea', S(K.noir, 2)) + O(50, 61, 5, 3.6, K.noir, T) + bouche +
      (casque === false ? '' : P('M23 36C23 12 77 12 77 36Z', K.rouge) + R(46, 9, 8, 26, K.jaune, 4) + R(16, 33, 68, 8, K.rouge2, 4) + P('M42 24h16l-2 8H44z', K.jaune, S(K.noir, 2)));
  }
  // en entier, dans une boîte de 100 sur 150 ; tenue : { pantalon, bottes, veste, casque, gants }
  function pimpon(humeur, tenue) {
    tenue = tenue || { pantalon: 1, bottes: 1, veste: 1, casque: 1, gants: 1 };
    var s = L('M66 104Q84 100 82 84', K.noir, 8) + L('M66 104Q84 100 82 84', K.blanc, 4);
    s += R(37, 104, 11, 32, K.blanc, 5) + R(52, 104, 11, 32, K.blanc, 5) + C(42, 122, 1.8, K.noir, T) + C(58, 114, 1.8, K.noir, T);
    if (tenue.pantalon) s += P('M33 98h34l1 36H53l-3-20-3 20H32Z', K.marine) + R(33, 122, 14, 5, K.jaune, 0, T) + R(53, 122, 14.500, 5, K.jaune, 0, T);
    if (tenue.bottes) s += P('M33 130h14v8h4c4 0 4 8 0 8H33Z', K.noir) + P('M53 130h14v8h4c4 0 4 8 0 8H53Z', K.noir);
    else s += O(41, 140, 10, 5.5, K.blanc) + O(59, 140, 10, 5.5, K.blanc);
    s += O(50, 88, 18, 22, K.blanc) + C(44, 92, 2.2, K.noir, T) + C(56, 82, 2.6, K.noir, T) + C(54, 100, 1.8, K.noir, T);
    s += O(29, 90, 6.5, 16, K.blanc, ' transform="rotate(16 29 90)"') + O(71, 90, 6.5, 16, K.blanc, ' transform="rotate(-16 71 90)"');
    if (tenue.veste) s += P('M34 68h32l4 38H30Z', K.marine) + R(31, 94, 38, 6, K.jaune, 0, T) + O(29, 88, 8, 15, K.marine, ' transform="rotate(16 29 88)"') + O(71, 88, 8, 15, K.marine, ' transform="rotate(-16 71 88)"') + L('M50 70v36', K.noir, 1.5) + P('M34 68h32l4 38H30Z');
    if (tenue.gants) s += C(25, 104, 7.5, K.jaune2) + C(75, 104, 7.5, K.jaune2);
    else s += C(25, 104, 6, K.blanc) + C(75, 104, 6, K.blanc);
    return s + ici(17, 2, 0.66, tete(humeur, !!tenue.casque));
  }

  /* ───────── les pièces de la maison : un fond de 120 sur 100, le sol commence à 72 ───────── */
  function mur(c1, c2) { return R(0, 0, 120, 73, c1, 0, T) + R(0, 72, 120, 28, c2, 0, T) + L('M0 72h120', 'rgba(0,0,0,.18)', 1.5); }
  var FOND = {
    cuisine: mur('#fff0cc', '#e6d5b8') + R(46, 6, 26, 22, K.ciel, 2) + L('M59 6v22', K.blanc, 2) + R(2, 52, 76, 22, '#f6f3ec', 2) + R(0, 49, 80, 5, K.bois2, 2) + L('M34 54v20M56 54v20', K.gris2, 1.5) +
      R(6, 57, 24, 15, K.gris, 2) + R(10, 60, 16, 9, K.noir, 1, T) + O(13, 49, 5, 1.6, K.noir, T) + O(25, 49, 5, 1.6, K.noir, T) + R(82, 61, 36, 4, K.bois, 2) + R(85, 65, 3, 24, K.bois2) + R(112, 65, 3, 24, K.bois2),
    sdb: mur('#d9eff6', '#cdd7dc') + L('M0 18h120M0 36h120M0 54h120M20 0v72M40 0v72M60 0v72M80 0v72M100 0v72', 'rgba(255,255,255,.7)', 1) + R(82, 12, 22, 22, K.ciel, 4) + R(78, 47, 30, 8, K.blanc, 4) + R(89, 55, 8, 22, K.blanc) +
      R(4, 54, 54, 26, K.blanc, 9) + R(1, 50, 60, 7, K.blanc, 3.5) + O(74, 92, 16, 4.5, K.rose),
    salon: mur('#f6e7da', '#dcb98c') + R(34, 10, 18, 14, K.creme, 1) + P('M36 22l5-7 4 4 3-3 2 6z', K.vert, T) + R(6, 40, 56, 26, K.vert, 8) + R(3, 56, 62, 18, K.vert2, 6) + R(5, 74, 5, 5, K.bois2) + R(58, 74, 5, 5, K.bois2) +
      R(70, 70, 44, 5, K.bois, 2) + R(73, 75, 3, 15, K.bois2) + R(108, 75, 3, 15, K.bois2),
    chambre: mur('#e8e2f8', '#dcb98c') + R(36, 22, 40, 3, K.bois2, 1) + R(4, 40, 6, 38, K.bois2, 2) + R(8, 58, 54, 14, K.blanc, 4) + R(26, 56, 37, 17, K.bleu, 4) + R(11, 52, 14, 9, K.blanc, 4) + R(58, 72, 4, 6, K.bois2) +
      R(66, 57, 17, 21, K.bois, 2) + C(74.5, 67, 1.5, K.noir, T) + R(92, 62, 24, 18, K.rouge, 3) + L('M92 68h24', K.rouge2, 1.5),
    garage: mur('#dfe2e6', '#b9bec4') + R(64, 12, 52, 61, '#eef0f2', 2) + L('M64 24h52M64 36h52M64 48h52M64 60h52', K.gris, 1.5) + R(8, 10, 36, 20, '#cdb38c', 2) + L('M16 14v10M24 14l6 9M36 14v12', K.gris2, 2.5) +
      R(2, 50, 52, 5, K.bois2, 1) + R(5, 55, 4, 20, K.bois2) + R(47, 55, 4, 20, K.bois2),
    jardin: R(0, 0, 120, 52, K.ciel, 0, T) + C(104, 14, 9, K.jaune, T) + R(0, 50, 120, 50, '#a9db8c', 0, T) + [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11].map(function (i) { return P('M' + (i * 10 + 2) + ' 52V38l3-3 3 3v14z', K.blanc, S(K.gris2, 1)); }).join('') +
      L('M0 43h120', K.gris2, 1) + R(54, 24, 6, 28, K.bois2) + C(57, 18, 15, K.vert) + C(46, 24, 9, K.vert) + C(68, 24, 9, K.vert)
  };
  // l'étagère tout en haut, où Pimpon range ce qui est dangereux
  function etagere(x, y) { return R(x, y + 15, 34, 3, K.bois2, 1) + L('M' + (x + 3) + ' ' + (y + 18) + 'v5M' + (x + 31) + ' ' + (y + 18) + 'v5', K.bois2, 2); }

  window.Dessins = { K: K, G: G, svg: svg, un: function (nom, attr) { return svg(G[nom] || '', '0 0 100 100', attr); }, tete: tete, pimpon: pimpon, FOND: FOND, etagere: etagere, ici: ici, TRAIT: TRAIT, nuage: nuage, FLAMME: FLAMME, COEUR: COEUR, R: R, O: O, C: C, P: P, L: L, T: T, S: S,
    COULEURS: [K.rouge, K.jaune, K.bleu, K.vert, K.orange] };
})();
