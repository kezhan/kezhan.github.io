/* Les planches de l'histoire-géographie : le plan de la classe, la rose des vents, le monde, la France, l'Union européenne. Les fonds viennent de cartes-hg.js.
 * Deux ronds sont toujours à plus de 46 l'un de l'autre, pour le doigt. */
(function (monde) {
  'use strict';
  var O = monde.Exos, U = O.plume, c = U.c, r = U.r, p = U.p, l = U.l, T = U.T, fois = U.fois, P = O.planches, F = O.fonds;
  var MER = '#d3ebfa', TON = { AM: '#ffb36b', EU: '#8fc6f5', AS: '#ffd86b', AF: '#8fd19e', OC: '#c9a7ee', AN: '#ffb36b', AQ: '#ffffff' };
  function fin(d) { return '<g stroke-width=".8">' + d + '</g>'; }
  function terre(gris) { return r(0, 0, 340, 196, MER, 0, '') + fin(Object.keys(F.monde).sort().map(function (k) { return p(F.monde[k], gris ? '#e9e2cf' : TON[k]); }).join('')); }
  function geo(lat, lon) { return [Math.round((lon + 6.6) * 18.59), Math.round((51.7 - lat) * 27)]; }
  function france(d) { return r(0, 0, 320, 292, MER, 0, '') + fin(F.france.regions.map(function (x) { return p(x, '#f6eccf', '#cbbd92'); }).join('')) + d; }
  function rose() { return c(150, 135, 70, 'w') + p('M150 72l14 49 49 14-49 14-14 49-14-49-49-14 49-14z', 'j') + p('M150 72l14 49h-28z', 'r') + c(150, 135, 5, 'k'); }

  P.classe = { w: 320, h: 240, mots: { 'le tableau': [160, 30], 'la porte': [36, 200], 'la fenêtre': [290, 120], 'le bureau du maitre': [92, 70], 'les tables des élèves': [180, 160] },
    image: r(12, 12, 296, 216, '#f7ead2', 4) + r(100, 14, 120, 10, 'V', 1) + r(60, 56, 64, 28, 'n', 3) + c(92, 48, 6, 'G') + fois(9, function (i) { return r(96 + i % 3 * 66, 108 + Math.floor(i / 3) * 40, 40, 18, 't', 3) + c(116 + i % 3 * 66, 132 + Math.floor(i / 3) * 40, 5, 'G'); }) + r(302, 70, 10, 100, 'c', 1) + p('M12 222h48', 'w', 'w', 8) + p('M12 228V180q42 4 48 48', '', 'k', 2) };
  P.rose = { w: 300, h: 270, mots: { 'le nord': [150, 34], 'le sud': [150, 236], 'l’est': [250, 135], 'l’ouest': [50, 135] }, image: rose() };
  P.continents = { w: 340, h: 196, mots: { 'l’Amérique': [80, 60], 'l’Europe': [194, 45], 'l’Afrique': [190, 97], 'l’Asie': [259, 54], 'l’Océanie': [296, 122], 'l’Antarctique': [207, 170] }, image: terre() };
  P.oceans = { w: 340, h: 196, mots: { 'le Pacifique': [38, 103], 'l’Atlantique': [134, 72], 'l’océan Indien': [243, 124], 'l’océan Arctique': [160, 24], 'l’océan Austral': [120, 166] }, image: terre(true) };
  P.fleuvesfr = { w: 320, h: 292, mots: { 'la Seine': [146, 62], 'la Loire': [100, 116], 'la Garonne': [122, 200], 'le Rhône': [216, 188], 'le Rhin': [280, 88] }, image: france(Object.keys(F.france.fleuves).map(function (k) { return p(F.france.fleuves[k], '', 'b', 4); }).join('')) };
  P.massifsfr = { w: 320, h: 292, mots: { 'les Vosges': geo(48.35, 6.95), 'le Jura': geo(46.65, 5.75), 'les Alpes': geo(44.9, 6.5), 'le Massif central': geo(45.2, 2.9), 'les Pyrénées': geo(42.8, 0.7) }, image: france(Object.keys(F.france.massifs).map(function (k) { return p(F.france.massifs[k], '#c79a6b', 'n', 1.2); }).join('')) };
  P.union = { w: 320, h: 290, mots: { 'la France': [96, 181], 'l’Espagne': [50, 247], 'l’Italie': [170, 223], 'l’Allemagne': [149, 143], 'la Pologne': [217, 131], 'la Suède': [185, 49], 'la Grèce': [234, 251], 'la Roumanie': [255, 190] }, image: r(0, 0, 320, 290, MER, 0, '') + '<g transform="translate(0 -26)">' + fin(p(F.europe.HORS, '#e6e1d3', '#b9b29c') + p(F.europe.UE, '#8fb5ee', 'N')) + '</g>' };

  function e2(x, y) { return c(x, y, 7, 'b') + l('M' + (x - 5) + ' ' + y + 'h10', 'w'); }
  /* ---------- petits dessins ---------- */
  var D = O.objets;
  D.rose = function () { return c(24, 24, 18, 'w') + p('M24 8l4 12 12 4-12 4-4 12-4-12-12-4 12-4z', 'j') + p('M24 8l4 12h-8z', 'r'); };
  D.montre = function () { return r(17, 3, 14, 42, 'n', 3) + c(24, 24, 12, 'w') + l('M24 24v-7M24 24l5 3', 'k', 2.4); };
  D.tablette = function () { return r(9, 7, 30, 34, 't', 5) + l('M15 15l4 3M23 15l4 3M31 15l3 3M15 24l4 3M23 24l4 3M15 33l4 3M23 33l4 3M31 33l3 3', 'n', 2.4); };
  D.faucille = function () { return p('M34 6q-24 2-22 20 3 6 7 9l3-4q-8-14 12-25z', 'g') + p('M18 34l5-4 7 9-6 5z', 'n'); };
  D.poterie = function () { return p('M15 9h18l-3 7q11 6 9 17-3 9-15 9T9 33q-2-11 9-17z', 'o') + l('M10 27l5 4 5-4 4 4 5-4 5 4 4-4', 'k', 1.6); };
  D.menhir = function () { return p('M13 43q-2-26 9-38 12 2 13 38z', 'G') + l('M4 43h40M20 16l3 6', 'k'); };
  D.bison = function () { return p('M6 21q6-13 18-11 8 5 14 3 8 3 6 12l-5 5-7-1-2 11h-4l-1-10H14l-2 10H8l-1-11z', 'n') + l('M38 12q4-1 4-6', 'k', 2.4) + c(38, 20, 1.2, 'k', ''); };
  D.mosaique = function () { return fois(25, function (i) { return r(6 + i % 5 * 7.4, 6 + Math.floor(i / 5) * 7.4, 6, 6, ['b', 'w', 'r', 'w', 'j'][(i % 5 + Math.floor(i / 5)) % 5], 1, 'k', 1); }); };
  D.voie = function () { return p('M18 6h12l14 37H4z', '#d9c79a') + p('M20 12h8l1 5H19zM17 21h14l2 7H15zM13 32h22l3 8H10z', 'g', 'k', 1.2); };
  D.cocarde = function () { return c(24, 24, 18, 'b') + c(24, 24, 12, 'w') + c(24, 24, 6, 'r'); };
  D.plumeoie = function () { return p('M38 4Q18 8 14 32l4 2Q38 28 38 4z', 'w') + l('M34 10L10 43', 'k') + l('M4 43h12', 'b', 3); };
  D.cathedrale = function () { return r(8, 14, 10, 30, 't') + r(30, 14, 10, 30, 't') + r(18, 22, 12, 22, 't') + c(24, 28, 4, 'b') + p('M20 44v-6q4-5 8 0v6z', 'n') + p('M8 14l5-9 5 9zM30 14l5-9 5 9z', 'G'); };
  D.etalmarche = function () { return p('M5 18l5-10h28l5 10z', 'r') + p('M14 18l2-10h7v10zM30 18l-2-10h5l3 10z', 'w') + r(6, 29, 36, 8, 'n', 1) + l('M8 18v26M40 18v26') + c(14, 26, 3.4, 'o') + c(22, 26, 3.4, 'v') + c(30, 26, 3.4, 'r'); };
  D.journal = function () { return r(8, 6, 32, 37, 'w', 2) + r(12, 11, 24, 6, 'k', 1) + r(12, 22, 11, 10, 'c', 1) + l('M27 23h9M27 28h9M12 37h24', 'G'); };
  D.tracteur = function () { return p('M8 18h14v-9h13v18h7v8H8z', 'r') + r(25, 12, 8, 9, 'c', 1) + c(15, 35, 8, 'G') + c(37, 37, 5.4, 'G') + l('M13 18v-7'); };
  D.colombe = function () { return p('M6 24q10 2 15-6 2-10 12-14 0 9-5 14 8-3 14 1-6 2-7 8-4 10-16 9-9 0-13-12z', 'w') + c(34, 21, 1.2, 'k', '') + l('M42 20q3 6 0 10M42 26l3 2', 'v'); };
  D.europedrap = function () { return r(4, 10, 40, 28, 'N', 2) + fois(12, function (i) { var a = i * Math.PI / 6; return c(24 + 9.5 * Math.cos(a), 24 + 9.5 * Math.sin(a), 1.6, 'j', ''); }); };
  D.mairie = function () { return r(8, 20, 32, 23, 't') + p('M5 20L24 8l19 12z', 'r') + r(20, 31, 8, 12, 'n', 1) + r(12, 25, 5, 7, 'c', 1) + r(31, 25, 5, 7, 'c', 1) + l('M24 8V2h7v4h-7', 'b'); };
  D.immeuble = function () { return r(6, 16, 15, 28, 'o') + r(22, 5, 20, 39, 'b') + fois(8, function (i) { return r(26 + i % 2 * 8, 10 + Math.floor(i / 2) * 7, 4, 4, 'c', 0, 'k', 1); }) + fois(6, function (i) { return r(9 + i % 2 * 6, 21 + Math.floor(i / 2) * 7, 3, 4, 'w', 0, 'k', 1); }); };
  D.trottinette = function () { return l('M30 8h8M34 8l4 27M10 36h28', 'k', 3) + c(10, 38, 4, 'r') + c(39, 38, 4, 'r'); };
  D.valise = function () { return r(6, 15, 36, 26, 'o', 4) + l('M18 15V8h12v7M14 15v26M34 15v26'); };
  D.drapeau = function () { return l('M8 4v40', 'n', 3) + r(9, 7, 11, 22, 'b') + r(20, 7, 11, 22, 'w') + r(31, 7, 11, 22, 'r'); };
  D.station = function () { return r(4, 22, 40, 20, 'g', 3) + e2(15, 32) + e2(33, 32) + l('M4 16h14v6', 'n', 3); };
  D.planclasse = function () { return r(5, 7, 38, 34, '#f7ead2', 2) + r(14, 9, 20, 4, 'V', 1) + fois(4, function (i) { return r(11 + i % 2 * 15, 20 + Math.floor(i / 2) * 10, 11, 6, 'n', 1); }); };
  D.massif = function () { return p('M3 40L17 12l9 15 6-9 13 22z', 'G') + p('M12 22l5-10 5 9-3 3-3-3z', 'w'); };
  D.planville = function () { return r(5, 5, 38, 38, 'w', 2) + p('M5 20h38v7H5zM20 5h7v38h-7z', 'g', '') + r(9, 9, 8, 8, 'o', 1) + r(31, 31, 8, 8, 'v', 1) + r(31, 9, 8, 7, 'r', 1) + r(9, 31, 8, 8, 'b', 1); };

  /* ---------- prévoir ---------- */
  var E = O.essais, sol = function () { return l('M8 102h184', 'k', 2.4); };
  // une orange pelée ne se pose à plat qu'en se déchirant : voilà pourquoi une carte plate trompe un peu
  E.orangeplate = function (vu) { return sol() + (vu ? fois(6, function (i) { return p('M' + (28 + i * 29) + ' 30q14 34 0 68-14-34 0-68z', 'o'); }) + T(100, 20, 'à plat', 12) : c(100, 58, 40, 'o') + l('M100 18q-26 40 0 80M100 18q26 40 0 80M100 18v80', 'n', 1.6)); };
  // en France, à midi au soleil, l'ombre va vers le nord
  E.ombrenord = function (vu) { return r(0, 0, 200, 110, '#d9ecbf', 0, '') + l(vu ? 'M100 62V26' : 'M100 62L52 50', '#5b5f7a', 7) + c(100, 64, 6, 'n') + U.va(144, 28, 0.9, D.rose()) + T(166, 26, 'N', 13) + T(48, 96, vu ? 'à midi' : 'le matin', 13); };
  // quelques grains semés, un épi de chaque : c'est l'idée qui a tout changé au Néolithique
  E.semer = function (vu) { return r(0, 78, 200, 32, 'n', 0, '') + (vu ? fois(5, function (i) { var x = 30 + i * 35; return l('M' + x + ' 82V34', '#c99a1c', 2.4) + fois(5, function (j) { return U.e(x - 4, 34 + j * 7, 3.4, 4.4, 'j', 'k', 1.2) + U.e(x + 4, 34 + j * 7, 3.4, 4.4, 'j', 'k', 1.2); }); }) : fois(5, function (i) { return U.e(30 + i * 35, 88, 4, 5, 'j'); })); };

  /* ---------- régler ---------- */
  var S = O.scenes, VENTS = ['le nord', 'le nord-est', 'l’est', 'le sud-est', 'le sud', 'le sud-ouest', 'l’ouest', 'le nord-ouest'];
  O.nomsVents = VENTS;
  S.vents = {
    dessin: function (v) { return U.svg(260, 230, c(130, 122, 92, 'w') + fois(8, function (i) { return U.tour(i * 45, 130, 122, l('M130 38v' + (i % 2 ? 8 : 14), 'k', i % 2 ? 1.6 : 3)); }) + T(130, 24, 'Nord', 18, 'r') + U.tour(v * 45, 130, 122, p('M130 56l16 26h-10v66h-12V82h-10z', 'b')) + c(130, 122, 7, 'k'), 'reglable'); },
    lire: function (v) { return 'La flèche montre ' + VENTS[v]; }, plus: 'Tourner à droite', moins: 'Tourner à gauche', trop: ['Tourne-la encore, à droite.', 'Tourne-la dans l’autre sens.']
  };
  // un curseur sur une ligne du temps ; q.reperes : les dates écrites
  S.ligne = {
    dessin: function (v, q) { var x = function (a) { return U.n(24 + (a - q.min) * 292 / (q.max - q.min)); }; return U.svg(340, 150, r(14, 78, 312, 14, '#ffe7b0', 7) + q.reperes.map(function (a) { return l('M' + x(a) + ' 72v26', 'k', 2.4) + T(x(a), 118, S.ligne.an(a), 13); }).join('') + p('M' + x(v) + ' 76l-12-20v-24h24v24z', 'r') + c(x(v), 44, 5, 'w'), 'reglable'); },
    an: function (v) { return String(v).replace('-', '−'); }, lire: function (v) { return v ? 'Année ' + S.ligne.an(v) : 'Entre l’année −1 et l’année 1'; }, plus: 'Plus tard', moins: 'Plus tôt', trop: ['C’est trop tôt : va vers la droite.', 'C’est trop tard : va vers la gauche.']
  };
  // un plan : v centimètres entre la maison et l'école
  S.echelle = {
    dessin: function (v, q) { var X = 34 + v * 25; return U.svg(320, 180, r(0, 0, 320, 180, '#eef4e2', 0, '') + l('M34 92H' + X, 'o', 5) + U.va(16, 52, 0.75, r(8, 20, 30, 22, 't') + p('M4 20L23 6l19 14z', 'r')) + U.va(X - 18, 50, 0.75, D.ecole ? D.ecole() : '') + r(26, 118, 268, 28, 'j', 2) + fois(11, function (i) { return l('M' + (34 + i * 25) + ' 118v10', 'k', 1.6) + T(34 + i * 25, 141, i, 12); }) + T(160, 168, '1 cm sur le plan = ' + q.vaut + ' m en vrai', 14), 'reglable'); },
    lire: function (v) { return v + ' cm sur le plan'; }, plus: 'Plus loin', moins: 'Plus près', trop: ['C’est trop près.', 'C’est trop loin.']
  };
})(typeof window === 'undefined' ? global : window);
