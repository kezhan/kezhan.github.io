/* Les exercices de la petite section (Ps) et de la moyenne section (Ms) : même forme que exos.js, rien à lire, une consigne très courte, peu d'objets, de gros dessins.
 * Dessins : dessins-mat.js et images-fr.js. Gestes : gestes-mat.js. Chaque question est refaite, d'après ce que voit et entend l'enfant, par outils/refaire-mat.js.
 * Partout, on montre d'abord la bonne façon de regarder : le groupe entier (deux, et encore un), la paire, l'objet aligné. Dans une image, tout objet dessiné porte son nom (data-m). */
(function (monde) {
  'use strict';
  var O = monde.Exos, U = O.outils, X = O.X, A = O.mat, d = A.d, p = A.p, c = A.c, R = A.r, svg = O.svg, r = U.r, un = U.un, mel = U.mel, serie = U.serie, choix = U.choix, cible = U.cible, a = U.a, mot = U.mot, K = '#4a3526';
  var COUL = ['#e2543b', '#2f8fd0', '#f2b52b', '#3fa66a', '#8f7ae0'], NOMBRE = ['zéro', 'un', 'deux', 'trois', 'quatre', 'cinq', 'six'];
  // un téléphone tenu debout : les dessins s'empilent ou se dressent, pour remplir la hauteur
  function haut() { return !!(monde.matchMedia && monde.matchMedia('(max-width: 699px) and (max-aspect-ratio: 4/5)').matches); }
  // les noms : [un ou une, au singulier, au pluriel]
  var N = {}; ('m chat chats,m lapin lapins,m canard canards,f vache vaches,m mouton moutons,m poisson poissons,f souris souris,f poule poules,m lion lions,m ours ours,f grenouille grenouilles,m éléphant éléphants,m loup loups,m hibou hiboux,m écureuil écureuils,f abeille abeilles,m papillon papillons,m escargot escargots,f tortue tortues,m singe singes,m renard renards,m cochon cochons,' +
    'f pomme pommes,f banane bananes,f carotte carottes,f fraise fraises,f cerise cerises,f poire poires,m citron citrons,m fromage fromages,f noix noix,m gâteau gâteaux,f fleur fleurs,f étoile étoiles,m ballon ballons,' +
    'f voiture voitures,m train trains,m avion avions,m bateau bateaux,m bus bus,m vélo vélos,f fusée fusées,m hélicoptère hélicoptères,m chapeau chapeaux,f botte bottes,m manteau manteaux,m pantalon pantalons,f chaussure chaussures,f robe robes,m pull pulls,m gant gants,f jupe jupes,' +
    'm lit lits,f chaise chaises,f table tables,f tasse tasses,m livre livres,m savon savons,f lampe lampes,f cloche cloches,m tambour tambours,f trompette trompettes,m parapluie parapluies,f clé clés,m soleil soleils,f lune lunes,m arbre arbres,f maison maisons,m moulin moulins,m chou choux,f horloge horloges,m champignon champignons').split(',').forEach(function (x) { var t = x.split(' '); N[t[1]] = [t[0] === 'f' ? 'une' : 'un', t[1], t[2]]; });
  N['o:oeuf'] = ['un', 'œuf', 'œufs']; N['o:salade'] = ['une', 'salade', 'salades']; N['o:poussinS'] = ['un', 'poussin', 'poussins'];
  function nb(m, n) { return (n === 1 ? N[m][0] : NOMBRE[n]) + ' ' + N[m][n > 1 ? 2 : 1]; }
  function le(m) { var x = N[m]; return /^[aeéiouœ]/.test(x[1]) || x[1] === 'hélicoptère' || x[1] === 'horloge' ? 'l’' + x[1] : (x[0] === 'une' ? 'la ' : 'le ') + x[1]; }
  function de(m) { return (/^[aeéiouœ]/.test(N[m][2]) || /^(hélic|horl)/.test(m) ? 'd’' : 'de ') + N[m][2]; }
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function image(m, n, i) { return { v: svg(100, 100, d(m, 4, 4, 92, i)), n: n || N[m][1] }; }
  function sauf(t, x) { return t.filter(function (y) { return y !== x; }); }

  /* ---------- des collections que l'œil saisit d'un coup : comme sur un dé, ou deux et deux ---------- */
  var DE = { 1: [[50, 50]], 2: [[27, 27], [73, 73]], 3: [[50, 25], [26, 72], [74, 72]], 4: [[27, 27], [73, 27], [27, 73], [73, 73]], 5: [[22, 22], [78, 22], [50, 50], [22, 78], [78, 78]], 6: [[24, 18], [24, 50], [24, 82], [76, 18], [76, 50], [76, 82]] },
    PAIRES = { 1: [[50, 50]], 2: [[27, 50], [73, 50]], 3: [[27, 28], [73, 28], [27, 74]], 4: [[27, 28], [73, 28], [27, 74], [73, 74]], 5: [[27, 18], [73, 18], [27, 50], [73, 50], [27, 82]], 6: [[27, 18], [73, 18], [27, 50], [73, 50], [27, 82], [73, 82]] },
    LIGNE = { 1: [[50, 50]], 2: [[27, 50], [73, 50]], 3: [[18, 50], [50, 50], [82, 50]], 4: [[27, 30], [73, 30], [27, 72], [73, 72]], 5: [[18, 30], [50, 30], [82, 30], [34, 72], [66, 72]], 6: [[18, 30], [50, 30], [82, 30], [18, 72], [50, 72], [82, 72]] };
  function groupe(m, n, T, L, t) { t = t || (n < 3 ? 0.44 : n < 5 ? 0.42 : 0.3) * T; L[n].forEach(function (u, i) { L[n].slice(0, i).forEach(function (v) { t = Math.min(t, Math.max(Math.abs(u[0] - v[0]), Math.abs(u[1] - v[1])) * T / 100); }); }); return L[n].map(function (q) { return d(m, Math.round(q[0] * T / 100 - t / 2), Math.round(q[1] * T / 100 - t / 2), Math.round(t)); }).join(''); }
  function paquet(m, n, L, t) { return { v: svg(120, 120, groupe(m, n, 120, L || DE, t)), n: nb(m, n) }; }
  function boite(k, x, y, l, h, dedans) { return a(x, y, cible(k, 'boite ' + (k + 1), 0, 0, l, h, R(2, 2, l - 4, h - 4, '#fff', 18, ' stroke="#cfdcec" stroke-width="3"') + '<g class="boite">' + dedans + '</g>')); }
  var MORCEAUX = { 1: 'Un, tout seul.', 2: 'Deux : un, et encore un.', 3: 'Trois : deux, et encore un.', 4: 'Quatre : deux, et encore deux.', 5: 'Cinq : quatre, et encore un.', 6: 'Six : trois, et encore trois.' };

  /* ============================== PETITE SECTION, les nombres ============================== */
  var BETES = ['canard', 'chat', 'lapin', 'poisson', 'grenouille', 'escargot'];
  X.voirPs = function (k) {
    var n = [r(1, 2), r(1, 3), r(2, 3), 3, r(1, 3)][k], m = un(BETES), autres = k === 0 ? [n === 1 ? 3 : r(0, 1) ? 1 : 3] : sauf([1, 2, 3], n), M = mel(BETES), f = function (x, i) { return paquet(k === 4 ? M[i] : m, x, k > 1 && r(0, 1) ? PAIRES : DE); };
    return choix(f(n, 0), autres.map(function (x, i) { return f(x, i + 1); }), { dit: k === 4 ? 'Où y en a-t-il ' + (n === 1 ? 'un seul' : NOMBRE[n]) + ' ?' : n === 1 ? 'Où y a-t-il ' + N[m][0] + (N[m][0] === 'une' ? ' seule ' : ' seul ') + N[m][1] + ' ?' : 'Où y a-t-il ' + nb(m, n) + ' ?', aide: MORCEAUX[n] });
  };
  var REPAS = [['lapin', 'carotte'], ['souris', 'fromage'], ['chat', 'poisson'], ['écureuil', 'noix'], ['escargot', 'o:salade'], ['tortue', 'fraise'], ['abeille', 'fleur']];
  function assiette(m) { return svg(100, 100, d(m, 0, 0, 100)); }
  function servir(m, n, plus, q) { q.type = 'panier'; q.sorte = m; q.bon = n; q.reserve = n + plus; q.dessin = assiette(m); q.petits = true; return q; }
  X.panierPs = function (k) { var n = [1, 2, r(2, 3), 3, 4][k], x = un(REPAS); return servir(x[1], n, k < 2 ? 2 : r(1, 2), { dit: 'Donne ' + nb(x[1], n) + ' ' + (/^[aeéiouœ]/.test(x[0]) ? 'à l’' : N[x[0]][0] === 'une' ? 'à la ' : 'au ') + x[0] + '.', vue: svg(120, 100, d(x[0], 10, 0, 100)), aide: MORCEAUX[n] }); };
  X.beaucoupPs = function (k) {
    var peu = k === 1 || k > 2 && !!r(0, 1), m = un(['fraise', 'étoile', 'poisson', 'fleur', 'ballon', 'cerise']), n = [r(1, 2), r(7, 9)], gros = k > 2 ? 0.44 : 0.26, dessin = [groupe(m, n[0], 140, DE, gros * 140), mel(serie(9, function (i) { return i; })).slice(0, n[1]).map(function (i) { return d(m, 7 + i % 3 * 44, 7 + Math.floor(i / 3) * 44, 38); }).join('')], ordre = mel([0, 1]), H = haut(), i = ordre.indexOf(peu ? 0 : 1);
    return { type: 'touche', bon: i, dit: peu ? 'Où y en a-t-il très peu ?' : 'Où y en a-t-il beaucoup ?', vue: svg(H ? 160 : 320, H ? 324 : 160, ordre.map(function (x, j) { return boite(j, H ? 2 : j * 164, H ? 2 + j * 164 : 2, 156, 156, a(8, 8, dessin[x])); }).join('')), aide: peu ? 'Ici, très peu. Là, beaucoup !' : 'Ici, il y en a beaucoup. Là, très peu.' };
  };
  X.chacunPs = function (k) { var n = [2, 2, 3, 3, 4][k], x = un(REPAS); return servir(x[1], n, r(1, 2), { invites: assiette(x[0]), dit: 'Donne ' + nb(x[1], 1) + ' à chaque ' + x[0] + '.', vue: '', aide: maj(nb(x[1], 1)) + ' pour chaque ' + x[0] + '. Pas plus !' }); };
  X.taperPs = function (k) {
    var n = [1, 2, r(2, 3), 3, 4][k], x = [['tambour', 'Tape sur le tambour', 'boum'], ['cloche', 'Fais sonner la cloche', 'coup'], ['tambour', 'Tape sur le tambour', 'boum'], ['cloche', 'Fais sonner la cloche', 'coup'], un([['tambour', 'Tape sur le tambour', 'boum'], ['cloche', 'Fais sonner la cloche', 'coup']])][k];
    return { type: 'frapper', bon: n, max: 5, image: svg(100, 100, d(x[0], 0, 0, 100)), nom: x[1], clair: x[2], compte: NOMBRE.slice(1, 6), dit: x[1] + ', ' + (n === 1 ? 'une' : NOMBRE[n]) + ' fois.', aide: maj(n === 1 ? 'une' : NOMBRE[n]) + ' fois : ' + NOMBRE.slice(1, n + 1).join(', ') + '. Et on s’arrête.' };
  };

  /* ===== les formes ===== */
  var FORMES = { rond: function (f, q) { return c(50, 50, 40, f, q); }, carré: function (f, q) { return R(14, 14, 72, 72, f, 3, q); }, triangle: function (f, q) { return p('M50 12L90 84H10z', f, q); }, rectangle: function (f, q) { return R(5, 27, 90, 46, f, 3, q); } };
  function plane(s, f, t, tour, vide) { return '<g class="f" data-f="' + s + '" transform="translate(' + (50 - t / 2) + ' ' + (50 - t / 2) + ') scale(' + t / 100 + ')' + (tour ? ' rotate(' + tour + ' 50 50)' : '') + '" stroke="' + (vide ? '#8a98ad' : K) + '" stroke-width="' + (vide ? 4 : 3) + '" stroke-linejoin="round"' + (vide ? ' stroke-dasharray="9 7"' : '') + '>' + FORMES[s](f, '') + '</g>'; }
  function tri(sortes, items, plus) { plus.type = 'trier'; plus.boites = sortes; plus.items = items; return plus; }
  function boiteForme(s) { return { v: svg(100, 100, plane(s, '#eef3fa', 88, 0, true)), n: 'la boite ' + (s === 'rond' ? 'des ronds' : 'des ' + s + 's') }; }
  function trierFormes(S, n, f) { var sac = S.concat(S); while (sac.length < n) sac.push(un(S)); sac = mel(sac.slice(0, n)); return tri(S.map(boiteForme), sac.map(function (s, i) { var o = f(s, i); return { b: S.indexOf(s), n: s, dit: maj(s) + '.', v: svg(100, 100, plane(s, o[0], o[1], o[2])) }; }), {}); }
  X.formesPs = function (k) {
    var S = mel([['rond', 'carré'], ['rond', 'triangle'], ['carré', 'triangle'], ['rond', 'carré'], ['rond', 'carré', 'triangle']][k]), C = mel(COUL), q = trierFormes(S, k ? 4 : 3, function (s, i) { return [k < 2 ? C[S.indexOf(s)] : C[i % 5], k < 3 ? 96 : un([96, 76]), 0]; });
    q.dit = 'Range chaque forme dans sa boite.'; q.aide = S.map(function (s) { return { rond: 'Le rond tourne, sans pointe.', carré: 'Le carré a quatre coins.', triangle: 'Le triangle a trois pointes.' }[s]; }).join(' '); return q;
  };
  /* les encastrements : [forme, x, y, largeur, hauteur, couleur] ; les pièces de même forme et de même taille s'échangent */
  function piece(s, l, h, f, vide) { var S = vide ? ' stroke="#8a98ad" stroke-width="3" stroke-dasharray="8 6"' : ' stroke="' + K + '" stroke-width="3" stroke-linejoin="round"'; f = vide ? '#eef3fa' : f; return '<g class="f" data-f="' + s + '">' + (s === 'rond' ? A.e(0, 0, l / 2 - 2, h / 2 - 2, f, S) : s === 'triangle' ? p('M0 ' + (2 - h / 2) + 'L' + (l / 2 - 2) + ' ' + (h / 2 - 2) + 'H' + (2 - l / 2) + 'z', f, S) : R(2 - l / 2, 2 - h / 2, l - 4, h - 4, f, 4, S)) + '</g>'; }
  var PUZZLES = [
    ['la maison', [['triangle', 108, 52, 190, 88, '#e2543b'], ['carré', 108, 158, 118, 118, '#ffe0a0']]],
    ['l’arbre', [['rectangle', 108, 176, 62, 88, '#b9793f'], ['rond', 108, 74, 136, 124, '#6cbf5a']]],
    ['le camion', [['rectangle', 74, 98, 138, 92, '#2f8fd0'], ['carré', 176, 112, 64, 64, '#ffc93c'], ['rond', 50, 176, 64, 64, '#5a6072'], ['rond', 162, 176, 64, 64, '#5a6072']]],
    ['le chat', [['rond', 108, 140, 156, 146, '#f5a13a'], ['triangle', 58, 40, 66, 66, '#f5a13a'], ['triangle', 158, 40, 66, 66, '#f5a13a']], '<g class="yeux">' + c(82, 128, 6, K) + c(134, 128, 6, K) + p('M100 150h16l-8 9z', '#ef7a74', ' stroke="' + K + '" stroke-width="2.500"') + p('M108 160q-10 12-20 4M108 160q10 12 20 4M46 146l28 4M46 162l28-2M170 146l-28 4M170 162l-28-2', 'none', ' stroke="' + K + '" stroke-width="3" stroke-linecap="round"') + '</g>'],
    ['la fusée', [['triangle', 108, 46, 84, 76, '#e2543b'], ['carré', 108, 126, 80, 80, '#eef1f5'], ['triangle', 33, 134, 62, 66, '#2f8fd0'], ['triangle', 183, 134, 62, 66, '#2f8fd0'], ['rond', 108, 194, 62, 62, '#ff9a3d']]]
  ];
  X.puzzlePs = function (k) {
    var P = PUZZLES[k], cle = function (x) { return x[0] + x[3] + 'x' + x[4]; };
    var V = haut(); return { type: 'encastrer', haut: V, l: V ? 220 : 340, h: V ? 346 : 226, tas: V ? [110, 288] : [284, 113], fond: P[2] || '', trous: P[1].map(function (x) { return { x: x[1], y: x[2], w: x[3], h: x[4], c: cle(x), n: 'place du ' + x[0], vide: a(x[1], x[2], piece(x[0], x[3], x[4], '', true)) }; }), items: mel(P[1]).map(function (x) { return { c: cle(x), n: x[0], d: piece(x[0], x[3], x[4], x[5]), l: x[3], h: x[4] }; }), dit: 'Fais ' + P[0] + '. Pose chaque morceau à sa place.', aide: 'Regarde la forme et la taille du morceau.', vue: '' };
  };

  /* ===== les longueurs : tout part du même bord, comme on le ferait à la main ===== */
  var LONGS = {
    serpent: ['le serpent', 'm', function (L, f) { var o = ''; for (var x = 30; x < L - 44; x += 26) o += c(x, 26, 4.500, '#fff', ' opacity=".7"'); return R(3, 13, L - 6, 26, f, 13, ' class="corps" stroke="' + K + '" stroke-width="3"') + o + c(L - 16, 22, 3, '#33261c') + p('M' + (L - 3) + ' 28l9 0m0 0l5-4m-5 4l5 4', 'none', ' stroke="#e2543b" stroke-width="2.500" stroke-linecap="round"'); }],
    crayon: ['le crayon', 'm', function (L, f) { return R(2, 12, L - 28, 28, f, 4, ' class="corps" stroke="' + K + '" stroke-width="3"') + R(2, 12, 14, 28, '#ef8fb1', 4, ' stroke="' + K + '" stroke-width="3"') + p('M18 26h' + (L - 46), 'none', ' stroke="' + K + '" stroke-width="1.500" opacity=".5"') + p('M' + (L - 26) + ' 12L' + (L - 2) + ' 26l-24 14z', '#f7dfb8', ' stroke="' + K + '" stroke-width="3" stroke-linejoin="round"') + p('M' + (L - 9) + ' 22l7 4-7 4z', K); }],
    ruban: ['le ruban', 'm', function (L, f) { return R(2, 14, L - 4, 24, f, 3, ' class="corps" stroke="' + K + '" stroke-width="3"') + p('M10 20h' + (L - 20) + 'M10 32h' + (L - 20), 'none', ' stroke="#fff" stroke-width="2" stroke-dasharray="7 6" opacity=".8"'); }]
  };
  function long(s, L, f) { return '<g class="long" data-l="' + L + '">' + LONGS[s][2](L, f) + '</g>'; }
  function depart(h) { return p('M12 4V' + (h - 4), 'none', ' stroke="#b9c6da" stroke-width="4" stroke-linecap="round"'); }
  // debout sur un téléphone, les objets se dressent, tous posés sur le même trait, comme des bâtons dans la main
  function couche(l, h, s) { return haut() ? svg(h, l, '<g transform="translate(0 ' + l + ') rotate(-90)">' + s + '</g>') : svg(l, h, s); }
  X.longPs = function (k) {
    var court = k === 2 || k === 4, s = un(['serpent', 'crayon', 'ruban']), T = k < 3 ? [r(90, 130), r(230, 270)] : [r(80, 100), r(150, 180), r(240, 270)], C = mel(COUL), H = 74, t = mel(T), i = t.indexOf(Math[court ? 'min' : 'max'].apply(null, t));
    return { type: 'touche', bon: i, dit: 'Touche ' + LONGS[s][0] + ' le plus ' + (court ? 'court.' : 'long.'), vue: couche(320, H * t.length, depart(H * t.length) + t.map(function (L, j) { return a(14, j * H, cible(j, s + ' ' + (j + 1), 0, 3, 304, 68, a(4, 11, long(s, L, C[j])))); }).join('')), aide: 'Ils partent du même trait. ' + (court ? 'Le plus court s’arrête le premier.' : 'Le plus long va le plus loin.') };
  };
  // la tour : deux cubes, trois, quatre ; puis un tronc d'un seul morceau, où rien ne se compte : on ne compare plus que la hauteur
  X.tourPs = function (k) {
    var n = [2, 3, 4, 3, r(4, 5)][k], x = un([['chat', 'poisson', 'du chat'], ['lapin', 'carotte', 'du lapin'], ['souris', 'fromage', 'de la souris'], ['écureuil', 'noix', 'de l’écureuil'], ['tortue', 'fraise', 'de la tortue']]), S = ' stroke="' + K + '" stroke-width="3" stroke-linejoin="round"', H = 28;
    var V = haut(); return { type: 'tourelle', bon: n, max: 6, haut: V, tas: V ? [118, 286] : [284, 113], ami: d(x[0], 0, 0, 46), but: d(x[1], 0, 0, 40), modele: k > 2 ? R(-31, -n * H, 62, n * H, '#c98d4f', 5, S) + p('M-16 -8V' + (14 - n * H) + 'M2 -14V' + (22 - n * H) + 'M18 -8V' + (12 - n * H), 'none', ' stroke="#8a5a34" stroke-width="3" stroke-linecap="round"') : serie(n, function (i) { return R(-31, -(i + 1) * H, 62, H, '#aebbd0', 5, S); }).join(''), dit: 'Fais une tour aussi haute que celle ' + x[2] + '.', aide: 'La planche est droite : les deux tours sont aussi hautes.', vue: '' };
  };
  X.pareilPs = function (k) {
    var s = un(['serpent', 'crayon', 'ruban']), E = k < 2 ? 90 : k < 4 ? 60 : 45, L = r(110, 170), t = mel(k < 2 ? [L, L + E] : [L - E, L, L + E]), C = mel(COUL), H = 66, h = 62 + t.length * H;
    return { type: 'touche', bon: t.indexOf(L), dit: 'Touche ' + LONGS[s][0] + ' aussi long que celui d’en haut.', vue: svg(320, h, R(2, 2, 316, 56, '#fff3cf', 14) + '<g class="modele">' + a(18, 4, long(s, L, C[4])) + '</g>' + depart(h) + p('M' + (18 + L) + ' 8V' + (h - 6), 'none', ' stroke="#f2a52b" stroke-width="3" stroke-dasharray="3 8" stroke-linecap="round" class="arrivee"') + t.map(function (x, j) { return a(14, 60 + j * H, cible(j, s + ' ' + (j + 1), 0, 1, 304, 64, a(4, 7, long(s, x, C[j])))); }).join('')), aide: 'Regarde les petits points : il s’arrête juste au même endroit.' };
  };

  /* ===== les suites, avec les oreilles et les mains ===== */
  var PADS = [['canard', 'grenouille'], ['soleil', 'lune'], ['étoile', 'fleur'], ['chat', 'poisson'], ['pomme', 'banane']];
  X.motifPs = function (k) {
    var x = mel(PADS[k]), S = [[0, 1], [1, 0, 1], [0, 0, 1], [0, 1, 0, 1], [0, 1, 0, 1, 0, 1]][k];
    return { type: 'rejouer', touches: x.map(function (m, i) { return { v: svg(100, 100, d(m, 6, 6, 88)), n: N[m][1], f: [392, 659][i] }; }), suite: S, dit: 'Regarde, écoute, puis refais pareil.', aide: maj(S.map(function (i) { return N[x[i]][1]; }).join(', ')) + '.', vue: '' };
  };

  /* ============================== PETITE SECTION, le langage ============================== */
  var THEMES = { bete: ['chat', 'lapin', 'canard', 'vache', 'mouton', 'poisson', 'éléphant', 'tortue', 'grenouille', 'lion'], fruit: ['pomme', 'banane', 'fraise', 'cerise', 'poire', 'citron'], roule: ['voiture', 'train', 'bus', 'vélo', 'avion', 'bateau'], habit: ['chapeau', 'botte', 'manteau', 'pantalon', 'robe', 'pull', 'gant'], maison: ['lit', 'chaise', 'table', 'tasse', 'livre', 'lampe', 'clé'] };
  var DEVINE = [['Touche ce qui vole dans le ciel.', 'avion', ['chaise', 'poisson', 'botte'], 'L’avion vole dans le ciel.'], ['Touche ce qui nage dans l’eau.', 'poisson', ['voiture', 'chapeau', 'table'], 'Le poisson nage dans l’eau.'], ['Touche ce qui sert à dormir.', 'lit', ['pomme', 'vélo', 'clé'], 'On dort dans un lit.'], ['Touche ce qui se met sur la tête.', 'chapeau', ['botte', 'banane', 'lampe'], 'Le chapeau se met sur la tête.'], ['Touche ce qui se met au pied.', 'botte', ['chapeau', 'livre', 'gant'], 'La botte se met au pied.'], ['Touche ce qui protège de la pluie.', 'parapluie', ['tasse', 'lit', 'cerise'], 'Le parapluie protège de la pluie.'], ['Touche ce qui ouvre la porte.', 'clé', ['fraise', 'pull', 'poisson'], 'La clé ouvre la porte.']];
  X.nommerPs = function (k) {
    if (k > 2) { var v = DEVINE[(k - 3) * 4 + r(0, k > 3 ? 2 : 3)]; return choix(image(v[1]), mel(v[2]).slice(0, 2).map(function (x) { return image(x); }), { dit: v[0], aide: v[3] }); }
    var t = mel(THEMES[['bete', 'habit', 'maison'][k]]), m = t[0]; return choix(image(m), [image(t[1]), image(t[2])], { dit: 'Où est ' + le(m) + ' ?', aide: 'Voici ' + le(m) + '. Dis-le aussi : ' + N[m][1] + ' !' });
  };
  var FAMILLES = { bete: ['Les animaux', 'des animaux'], fruit: ['Les fruits', 'des fruits'], roule: ['Ce qui nous transporte', 'de ce qui nous transporte'], habit: ['Les habits', 'des habits'] };
  X.famillePs = function (k) {
    var F = mel([['bete', 'fruit'], ['bete', 'roule'], ['habit', 'fruit'], ['roule', 'habit'], ['bete', 'fruit', 'habit']][k]), L = F.map(function (f) { return mel(THEMES[f]); }), items = []; F.forEach(function (f, j) { L[j].slice(0, F.length > 2 ? 2 : k ? r(2, 3) : 2).forEach(function (m) { items.push({ v: svg(100, 100, d(m, 2, 2, 96)), n: N[m][1], b: j, dit: maj(N[m][1]) + '.' }); }); });
    return tri(F.map(function (f, j) { return { v: svg(150, 80, d(L[j][3], 2, 6, 68) + d(L[j][4], 80, 6, 68)), n: 'la boite ' + FAMILLES[f][1] }; }), mel(items), { dit: 'Range chaque image avec sa famille.', aide: F.map(function (f) { return FAMILLES[f][0]; }).join(', et ').replace(/, et L/, ', et l').replace(/, et C/, ', et c') + '.' });
  };
  var CRIS = [['vache', 'Meuh ! Meuh !'], ['mouton', 'Bêê ! Bêê !'], ['chat', 'Miaou ! Miaou !'], ['canard', 'Coin, coin !'], ['poule', 'Cot, cot, cot, codett !'], ['grenouille', 'Croa ! Croa !'], ['hibou', 'Hou ! Hou !']];
  var BRUITS = [['cloche', 'cloche'], ['tambour', 'tambour'], ['horloge', 'horloge'], ['pluie', 'parapluie'], ['trompette', 'trompette']];
  X.sonsPs = function (k) {
    var t, x; if (k < 2) { t = mel(CRIS); x = t[0]; var q = choix(image(x[0]), t.slice(1, 3).map(function (y) { return image(y[0]); }), { cri: x[1], dit: 'Quel animal fait ce bruit ?', voix: 'Écoute. ' + x[1] + ' Quel animal fait ce bruit ?', secours: x[1] + ' Quel animal fait ce bruit ?', aide: maj(le(x[0])) + ' fait : ' + x[1].toLowerCase() }); q.type = 'ecouter'; return q; }
    t = mel(BRUITS); x = t[0]; if (k === 4) x = BRUITS[3]; t = mel(BRUITS.filter(function (y) { return y !== x; })); q = choix(image(x[1], x[0] === 'pluie' ? 'pluie' : ''), t.slice(0, 2).map(function (y) { return image(y[1], y[0] === 'pluie' ? 'pluie' : ''); }), { son: x[0], dit: 'Écoute. Qu’est-ce que c’est ?', secours: { cloche: 'Ding, dong !', tambour: 'Boum, boum, boum !', horloge: 'Tic, tac, tic, tac !', pluie: 'Plic, ploc, plic, ploc !', trompette: 'Taratata !' }[x[0]] + ' Qu’est-ce que c’est ?', aide: x[0] === 'pluie' ? 'C’est la pluie qui tombe.' : 'C’est ' + le(x[1]) + '.' }); q.type = 'ecouter'; return q;
  };
  var PROCHES = [['main', 'nain', 'la main', 'le nain'], ['carte', 'tarte', 'la carte', 'la tarte'], ['fil', 'cil', 'le fil', 'le cil'], ['cube', 'tube', 'le cube', 'le tube']], NASALES = [['pot', 'pont', 'le pot', 'le pont'], ['bateau', 'baton', 'le bateau', 'le bâton'], ['chat', 'champ', 'le chat', 'le champ'], ['nez', 'nain', 'le nez', 'le nain']];
  function paire(x, j) { var i = 1 - j, n = function (z) { return x[z + 2].replace(/^l[ea] /, ''); }; return choix({ v: image(x[j], n(j)).v, n: n(j) }, [{ v: image(x[i], n(i)).v, n: n(i) }], { dit: 'Écoute bien. Touche ' + x[j + 2] + '.', aide: 'Ici, ' + x[j + 2] + '. Là, ' + x[i + 2] + '. Répète : ' + n(j) + ', ' + n(i) + '.' }); }
  X.prochesPs = function (k) { return paire(PROCHES[k % 4], k === 4 ? 1 - (X.prochesPs.j || 0) : k ? r(0, 1) : X.prochesPs.j = r(0, 1)); };
  /* sur, sous, dans : une vraie petite scène, et une seule chose à poser */
  function table(x, y, l, h, f) { return R(x + 10, y + 8, 12, h - 8, f || '#c98d4f', 3) + R(x + l - 22, y + 8, 12, h - 8, f || '#c98d4f', 3) + R(x, y, l, 14, '#e6b06c', 6); }
  function trace(s) { return '<g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">' + s + '</g>'; }
  function placer(scene, ou, m, fin) { var q = { type: 'encastrer', l: 340, h: 226, tas: [284, 113], fond: scene.fond, trous: scene.trous.map(function (t) { return { x: t[1], y: t[2], w: t[3], h: t[4], c: t[0], n: t[0], arriere: !!t[5], vide: R(t[1] - t[3] / 2 + 5, t[2] - t[4] / 2 + 5, t[3] - 10, t[4] - 10, 'rgba(255,255,255,.55)', 14, ' stroke="#8a98ad" stroke-width="3" stroke-dasharray="8 6"') }; }), vue: '' }, t = scene.trous.filter(function (z) { return z[0] === ou; })[0], T = Math.min(t[3], t[4]) - 2; q.items = [{ c: ou, n: N[m][1], d: d(m, -T / 2, -T / 2, T) }]; q.dit = 'Pose ' + le(m) + ' ' + ou + '.'; q.aide = fin || maj(le(m)) + ' est ' + ou + '.'; return q; }
  var SCENE_PS = { fond: R(0, 206, 340, 20, '#e9dcc3', 8) + trace(table(4, 104, 122, 104) + p('M146 128h74v80h-74z', '#e6b06c') + p('M146 128l-8-16M220 128l8-16', 'none') + p('M160 190h20', 'none')), trous: [['sur la table', 64, 62, 84, 80], ['sous la table', 64, 165, 74, 82], ['dans la boite', 183, 108, 74, 82, 1]] };
  X.positionPs = function (k) { var m = mel(['chat', 'lapin', 'canard', 'souris', 'poule', 'tortue', 'ballon'])[0]; return placer(SCENE_PS, ['sur la table', 'sous la table', 'dans la boite', 'sous la table', un(['sur la table', 'dans la boite'])][k], m); };

  /* les lettres : celles du prénom de l'enfant qui joue, s'il l'a écrit ici ; elles ne quittent pas l'appareil. Sinon, des lettres fréquentes */
  var COURANTES = 'AEILMNORSTU'.split('');
  function prenom() { var j, t = ''; try { j = monde.Joueurs && monde.Joueurs.actif && monde.Joueurs.actif(); t = j ? j.nom : ''; } catch (e) { /* pas de joueur */ } t = String(t || '').normalize('NFD').replace(/[^A-Za-z]/g, '').toUpperCase().split('').filter(function (x, i, l) { return l.indexOf(x) === i; }); return t.length > 2 && t.join('') !== 'JOUER' ? t : COURANTES; }
  var PROCHE = { M: 'NW', N: 'MZ', E: 'F', F: 'E', I: 'LJ', O: 'QCD', Q: 'O', C: 'GO', G: 'C', P: 'RB', R: 'P', B: 'RP', U: 'V', V: 'U', A: 'V', L: 'I', J: 'I', D: 'O', W: 'M', Z: 'N', S: 'Z', T: 'I', K: 'X', X: 'K', Y: 'V', H: 'N' };
  function lettre(l, i) { return { v: svg(100, 100, mot(50, 80, l, 84, COUL[i % 5])), n: l }; }
  function lettres(l, n, dur) { var t = mel('AEILMNOPRSTUVBCD'.split('').filter(function (x) { return x !== l && (dur || PROCHE[l].indexOf(x) < 0); })); if (dur) { var v = PROCHE[l].charAt(0); t = [v].concat(sauf(t, v)); } return t.slice(0, n); }
  var COMME = { A: 'avion', B: 'ballon', C: 'canard', D: 'dauphin', E: 'escargot', F: 'fleur', G: 'gâteau', H: 'hibou', I: 'île', J: 'jupe', K: 'koala', L: 'lapin', M: 'maison', N: 'nid', O: 'ours', P: 'pomme', Q: 'quille', R: 'robot', S: 'soleil', T: 'tortue', U: 'usine', V: 'vache', W: 'wagon', X: 'xylophone', Y: 'yaourt', Z: 'zèbre' };
  function lettreDe(k) { var t = prenom(); return t === COURANTES ? COURANTES[(k * 2 + r(0, 1)) % 11] : t[k % t.length]; }
  X.lettrePs = function (k) { var l = lettreDe(k), C = r(0, 4); return choix(lettre(l, C), lettres(l, k < 2 ? 1 : 2).map(function (x) { return lettre(x, C); }), { dit: 'Touche la lettre ' + l + '.', aide: l + ', comme ' + COMME[l] + '.' }); };
  var COMPTINES = [['Une souris verte, qui courait dans l’herbe.', 'souris'], ['Promenons-nous dans les bois, pendant que le loup n’y est pas.', 'loup'], ['Au clair de la lune, mon ami Pierrot.', 'lune'], ['Bateau sur l’eau, la rivière, la rivière.', 'bateau'], ['Savez-vous planter les choux, à la mode de chez nous ?', 'chou'], ['Meunier, tu dors, ton moulin va trop vite.', 'moulin'], ['Il pleut, il mouille, c’est la fête à la grenouille.', 'grenouille'], ['Une poule sur un mur, qui picote du pain dur.', 'poule'], ['Pomme de reinette et pomme d’api.', 'pomme']];
  X.comptinePs = function (k) { var x = COMPTINES[(k * 2 + (k < 4 ? r(0, 1) : 0)) % 9], t = mel(['voiture', 'chaise', 'lion', 'banane', 'chapeau', 'fusée', 'tortue', 'avion']); return choix(image(x[1]), t.slice(0, 2).map(function (y) { return image(y); }), { dit: 'Touche ce que tu entends dans la comptine.', voix: x[0] + ' Touche ce que tu entends dans la comptine.', secours: x[0] + ' Touche l’image qui va avec.', aide: 'C’est ' + le(x[1]) + '. ' + x[0] }); };

  /* ===== suivre un chemin ===== */
  function chemin(f, n) { return serie(n + 1, function (i) { var q = f(i / n); return [Math.round(q[0] * 10) / 10, Math.round(q[1] * 10) / 10]; }); }
  function centre(m, t) { return d(m, -t / 2, -t / 2, t); }
  function suivre(x, dit, aide, pts, h, fond) { return { type: 'suivre', l: 340, h: h || 210, pts: pts, fond: fond || '', mobile: centre(x[0], 62), but: centre(x[1], 62), dit: dit, aide: aide, vue: '' }; }
  var AMENE = 'Avec ton doigt, amène ';
  X.suivrePs = function (k) {
    var P = Math.PI; return [
      function () { return suivre(['escargot', 'o:salade'], AMENE + 'l’escargot à sa salade.', 'Une ligne toute droite, couchée.', chemin(function (t) { return [42 + 256 * t, 105]; }, 40)); },
      function () { return suivre(['hérisson', 'pomme'], AMENE + 'le hérisson à la pomme, tout en bas.', 'Une ligne debout, de haut en bas.', chemin(function (t) { return [170, 36 + 138 * t]; }, 26)); },
      function () { return suivre(['abeille', 'fleur'], AMENE + 'l’abeille à la fleur.', 'Une ligne qui monte, puis qui redescend : un pont.', chemin(function (t) { return [42 + 256 * t, 165 - 118 * Math.sin(P * t)]; }, 52)); },
      function () { return suivre(['souris', 'fromage'], AMENE + 'la souris au fromage.', 'Une ligne penchée.', chemin(function (t) { return [42 + 256 * t, 40 + 130 * t]; }, 44)); },
      function () { return suivre(['train', 'maison'], 'Fais faire un grand rond au train.', 'Un rond : on tourne, et on revient à la maison.', chemin(function (t) { var g = 2 * P * (0.04 + 0.86 * t); return [170 + 112 * Math.sin(g), 105 - 68 * Math.cos(g)]; }, 78)); }][k]();
  };
  var FACES = { content: 'content', triste: 'triste', colere: 'en colère', peur: 'effrayé' }, VIT = [['Léo a perdu son doudou.', 'triste', ['content']], ['C’est la fête. Mila souffle ses bougies.', 'content', ['triste', 'colere']], ['Tom voit un très gros chien. Il court se cacher.', 'peur', ['content', 'colere']], ['On a cassé la tour de Nina, exprès. Elle tape du pied.', 'colere', ['content', 'peur']]];
  function visage(m, i) { return image(m, 'visage ' + FACES[m], i); }
  X.emotionPs = function (k) {
    var i = r(0, 4), D = { content: 'Qui est content ?', triste: 'Qui est triste ?', colere: 'Qui est en colère ?', peur: 'Qui a peur ?' }, S = { content: 'Il sourit : il est content.', triste: 'Une larme coule : il est triste.', colere: 'Il serre les dents : il est en colère.', peur: 'Il ouvre de grands yeux : il a peur.' }, x, m;
    if (k < 3) { m = [un(['content', 'triste']), un(['colere', 'peur']), un(['content', 'triste', 'colere', 'peur'])][k]; x = mel(sauf(Object.keys(FACES), m)); if (k === 0) x = [m === 'content' ? 'triste' : 'content']; return choix(visage(m, i), x.slice(0, 2).map(function (y, j) { return visage(y, k > 1 ? (i + j + 1) % 5 : i); }), { dit: D[m], aide: S[m] }); }
    x = VIT[(k - 3) * 2 + r(0, 1)]; return choix(visage(x[1], i), x[2].map(function (y) { return visage(y, i); }), { dit: 'Quel visage va avec cette histoire ?', voix: x[0] + ' Quel visage va avec cette histoire ?', secours: x[0] + ' Quel visage ?', aide: { content: 'Quelle joie ! On sourit.', triste: 'C’est triste. On pleure un peu, et on peut le dire.', colere: 'C’est la colère. On respire, et on peut le dire.', peur: 'C’est la peur. On peut appeler un grand.' }[x[1]] });
  };

  /* ============================== MOYENNE SECTION, les nombres ============================== */
  X.voirMs = function (k) {
    var n = [r(2, 4), r(3, 5), r(4, 6), r(4, 5), 6][k], m = un(BETES), x = un(REPAS); if (k > 2) return servir(x[1], n, r(1, 2), { dit: 'Donne ' + nb(x[1], n) + ' ' + (/^[aeéiouœ]/.test(x[0]) ? 'à l’' : N[x[0]][0] === 'une' ? 'à la ' : 'au ') + x[0] + '.', vue: svg(120, 100, d(x[0], 10, 0, 100)), aide: MORCEAUX[n] });
    return choix(paquet(m, n, DE), (n === 6 ? [5, 4] : n === 2 ? [3, 1] : [n - 1, n + 1]).map(function (y) { return paquet(m, y, un([DE, PAIRES])); }), { dit: 'Où y a-t-il ' + nb(m, n) + ' ?', aide: MORCEAUX[n] });
  };
  X.autantMs = function (k) { var n = [3, 4, r(3, 5), 5, 6][k], x = un(REPAS); return servir(x[1], n, r(1, 2), { dit: 'Mets autant ' + de(x[1]) + ' que ' + de(x[0]) + '.', compagnon: assiette(x[0]), vue: svg(210, n > 3 ? 140 : 72, serie(n, function (i) { return d(x[0], 2 + i % 3 * 70, 2 + Math.floor(i / 3) * 70, 64); }).join('')), aide: 'Un pour chacun : ' + nb(x[0], n) + ', ' + nb(x[1], n) + '.' }); };
  X.quantiteMs = function (k) {
    var n = [r(2, 3), r(3, 4), r(4, 5), r(4, 5), r(5, 6)][k], M = mel(['canard', 'pomme', 'étoile', 'fleur', 'poisson', 'ballon', 'cerise']), gros = k > 1, f = n === 6 ? [5, 4] : n === 2 ? [1, 3] : [n - 1, n + 1];
    return choix(paquet(k ? M[1] : M[0], n, LIGNE, gros ? 24 : 0), f.map(function (x, i) { return paquet(k ? M[k > 2 ? i + 2 : 1] : M[0], x, un([LIGNE, PAIRES]), 0); }), { dit: 'Où y en a-t-il autant qu’en haut ?', vue: svg(180, 120, R(2, 2, 176, 116, '#fff3cf', 18) + a(30, 0, groupe(M[0], n, 120, DE))), aide: maj(NOMBRE[n]) + ' et ' + NOMBRE[n] + ' : c’est autant. Gros ou petit, rangé ou non, cela ne change rien.' });
  };
  X.comparerMs = function (k) {
    var moins = k === 1 || k === 3 && !!r(0, 1), m = un(['pomme', 'fraise', 'étoile', 'fleur', 'canard', 'poisson']), n, i, v, tailles = [0, 0, 0]; if (k === 4) { v = r(3, 5); n = mel([v - 1, v, v + 1]); i = n.indexOf(v); } else { v = [r(2, 3), r(3, 5), r(4, 5), r(2, 4)][k]; n = mel(k === 3 ? [v, v + 1, v + 2] : [v, v + (k ? 1 : 2)]); i = n.indexOf(Math[moins ? 'min' : 'max'].apply(null, n)); }
    if (k === 2) tailles = n.map(function (x) { return x === Math.max.apply(null, n) ? 26 : 38; }); var V = n.length < 3 && haut(), B = n.length > 2 ? 104 : 156, T = B - 12, haut4 = k === 4 ? 84 : 0;
    return { type: 'touche', bon: i, dit: k === 4 ? 'Touche la boite où il y en a autant que d’abeilles.' : 'Où y en a-t-il le ' + (moins ? 'moins' : 'plus') + ' ?', vue: svg(V ? 160 : 320, haut4 + (V ? 2 : 1) * (B + 4), (k === 4 ? '<g class="modele">' + serie(v, function (j) { return d('abeille', 160 - v * 28 + j * 56, 10, 52); }).join('') + '</g>' : '') + n.map(function (x, j) { return boite(j, V ? 2 : j * (B + 4) + (n.length > 2 ? 0 : 2), haut4 + 2 + (V ? j * (B + 4) : 0), B, B, a(6, 6, groupe(m, x, T, PAIRES, tailles[j]))); }).join('')), aide: k === 4 ? 'Une abeille pour chacun : autant, c’est pareil, ' + NOMBRE[v] + ' et ' + NOMBRE[v] + '.' : 'On regarde deux par deux. Le ' + (moins ? 'moins' : 'plus') + ', c’est ' + NOMBRE[n[i]] + '.' };
  };
  function boiteOeufs(n, v) { var c2 = n / 2, L = c2 * 76 + 20; return svg(L + 152, 176, serie(Math.max(0, v - n), function (i) { return d('o:oeuf', L + 84, 96 - i * 78, 64); }).join('') + a(76, 0, trace(R(3, 3, c2 * 76 + 14, 170, '#cdb58c', 18)) + serie(n, function (i) { var x = 10 + i % c2 * 76, y = 10 + Math.floor(i / c2) * 80; return A.e(x + 38, y + 40, 33, 34, '#a98e62', ' class="creux"') + (i < v ? d('o:oeuf', x + 6, y + 6, 64) : ''); }).join(''))); }
  X.decomposerMs = function (k) {
    var n = [4, 6, 6, r(4, 5), 6][k], v = [r(1, 3), r(3, 5), r(1, 4), r(2, 3), r(2, 5)][k], b = n - v, f = mel(sauf([1, 2, 3, 4, 5], b).filter(function (x) { return Math.abs(x - b) < 3; })).slice(0, 2), o = function (x) { return paquet('o:oeuf', x, PAIRES); };
    // on compte les places vides, puis on va chercher les œufs, en une fois : la boite montre alors la place sans œuf, ou l'œuf sans place
    if (k < 3) return servir('o:oeuf', b, k ? 2 : 1, { dit: 'Apporte juste les œufs qui manquent dans la boite.', vue: boiteOeufs(n, v), vues: serie(b + 3, function (i) { return boiteOeufs(n, v + i); }), aide: 'Autant d’œufs que de places vides : ' + NOMBRE[b] + '. ' + maj(NOMBRE[v]) + ' et ' + NOMBRE[b] + ', ' + NOMBRE[n] + '.' });
    return choix(o(b), f.map(o), { dit: 'La poule a ' + NOMBRE[n] + ' œufs. Combien en cache-t-elle ?', vue: svg(330, 130, trace(A.e(75, 112, 72, 16, '#e6b06c')) + '<g class="cache">' + d('poule', 18, 0, 116) + '</g>' + serie(v, function (i) { return d('o:oeuf', 156 + i % 3 * 56, v > 3 ? 8 + Math.floor(i / 3) * 60 : 40, 54); }).join('')), aide: 'On en voit ' + NOMBRE[v] + '. ' + maj(NOMBRE[v]) + ' et ' + NOMBRE[b] + ', ' + NOMBRE[n] + '.' });
  };
  X.rangMs = function (k) {
    var n = [3, 4, 4, 5, 5][k], i = [0, 1, n - 1, 2, r(1, 3)][k], M = mel(['chat', 'lapin', 'canard', 'souris', 'ours', 'grenouille', 'tortue', 'hérisson', 'mouton']).slice(0, n), g = r(0, 1), L = n * 68 + 34, W = k === 2 ? 'dernier' : O.rang(i + 1);
    return { type: 'touche', bon: i, dit: 'Ils attendent leur glace. Touche le ' + W + ' animal.', vue: svg(L, 100, p('M4 92H' + (L - 4), 'none', ' stroke="#d9c7a4" stroke-width="6" stroke-linecap="round"') + a(g ? 0 : L - 34, 34, d('glace', 0, 0, 34)) + serie(n, function (j) { return a(g ? 34 + j * 68 : L - 34 - (j + 1) * 68, 10, cible(j, 'un animal', 0, 0, 68, 78, d(M[j], 4, 10, 60))); }).join('')), aide: 'Le premier est tout près de la glace.' + (k === 2 ? ' Le dernier est tout au bout.' : i ? ' Puis : ' + serie(i, function (j) { return O.rang(j + 2); }).join(', ') + '.' : '') };
  };
  function scene(p1, p2, signe) { return svg(330, 112, R(2, 2, 326, 108, '#fff', 18, ' stroke="#cfdcec" stroke-width="3"') + '<g class="p1">' + p1 + '</g>' + (signe || '') + '<g class="p2">' + p2 + '</g>'); }
  function rang(m, n, x, y, t, par) { return serie(n, function (i) { return d(m, x + i % (par || 3) * t, y + Math.floor(i / (par || 3)) * t, t - 4); }).join(''); }
  function fleche(x, y, inv) { return '<g transform="translate(' + x + ' ' + y + ')' + (inv ? ' scale(-1 1)' : '') + '">' + p('M-16-7H2v-11L20 0 2 18V7h-18z', '#ffc93c', ' stroke="' + K + '" stroke-width="2.500" stroke-linejoin="round"') + '</g>'; }
  X.problemeMs = function (k) {
    var m = un(['canard', 'lapin', 'chat', 'souris']), x = [r(2, 3), r(3, 4), r(2, 3), 2, r(2, 4)][k], y = [1, r(1, 2), r(1, 3), r(2, 3), 2][k], f = un(['pomme', 'fraise', 'carotte']), b, dit, vue, s = m, aide;
    var E = N[m][0] === 'une';
    if (k === 0 || k === 4) { b = x + y; dit = maj(nb(m, x)) + '. ' + (y === 1 ? (E ? 'Une autre arrive.' : 'Un autre arrive.') : 'Deux autres arrivent.') + ' Combien maintenant ?'; vue = scene(rang(m, x, 8, x > 2 ? 6 : 28, 52, 2), rang(m, y, 212, 28, 56, 2), fleche(166, 56, 1)); aide = maj(NOMBRE[x]) + ', et encore ' + (y === 1 ? 'un' : 'deux') + ' : ' + NOMBRE[b] + '.'; }
    else if (k === 1) { b = x - y; dit = maj(nb(m, x)) + '. ' + (y === 1 ? (E ? 'Une s’en va.' : 'Un s’en va.') : 'Deux s’en vont.') + ' Combien en reste-t-il ?'; vue = scene(rang(m, b, 8, b > 2 ? 6 : 28, 52, 2), rang(m, y, 212, 28, 56, 2), fleche(162, 56)); aide = 'On cache ceux qui partent. Il en reste ' + (b === 1 && E ? 'une' : NOMBRE[b]) + '.'; }
    else if (k === 2) { s = f; b = x + y; dit = maj(nb(f, x)) + ' dans un panier, ' + nb(f, y) + ' dans l’autre. On met tout ensemble. Combien ?'; vue = scene(p('M10 60h140l-14 44H24z', '#e6b06c', ' stroke="' + K + '" stroke-width="3"') + rang(f, x, x > 2 ? 12 : 34, 24, 46), p('M180 60h140l-14 44H194z', '#e6b06c', ' stroke="' + K + '" stroke-width="3"') + rang(f, y, y > 2 ? 182 : y > 1 ? 204 : 226, 24, 46)); aide = maj(NOMBRE[x]) + ' et ' + NOMBRE[y] + ', ' + NOMBRE[b] + '.'; }
    else { s = f; b = y; dit = 'Deux ' + N[m][2] + ' partagent ' + nb(f, 2 * y) + '. Chacun' + (E ? 'e' : '') + ' en a autant. Combien pour ' + (E ? 'une seule ?' : 'un seul ?'); vue = scene(rang(m, 2, 8, 26, 64, 2), rang(f, 2 * y, 172, y > 2 ? 6 : 6, 50, y)); aide = 'Un pour toi, un pour moi. Chacun' + (E ? 'e' : '') + ' en a ' + (b === 1 ? 'un' : NOMBRE[b]) + '.'; }
    return choix(paquet(s, b, PAIRES), mel([b - 1, b + 1, b + 2].filter(function (z) { return z > 0 && z < 7; })).slice(0, 2).map(function (z) { return paquet(s, z, PAIRES); }), { dit: dit, vue: vue, aide: aide });
  };
  X.formeMs = function (k) {
    var S = mel([['rond', 'carré'], ['carré', 'triangle'], ['carré', 'rectangle'], ['rond', 'carré', 'triangle'], ['carré', 'rectangle', 'triangle']][k]), q = trierFormes(S, k < 3 ? 5 : 6, function (s) { return [un(COUL), un([98, 82, 66]), k && s !== 'rond' ? un([0, 0, 20, 45, 90, 180]) : 0]; });
    q.dit = 'Range chaque forme dans sa boite.'; q.aide = 'La couleur ne compte pas. ' + S.map(function (s) { return { rond: 'Le rond n’a pas de coin.', carré: 'Le carré a quatre côtés pareils.', triangle: 'Le triangle a trois côtés.', rectangle: 'Le rectangle a deux côtés plus longs.' }[s]; }).join(' '); return q;
  };
  X.rangerMs = function (k) {
    var n = k < 2 ? 3 : 4, E = [28, 22, 22, 16, 14][k], bas = r(34, 42), h = mel(serie(n, function (i) { return bas + i * E; })), C = mel(COUL), CN = { '#e2543b': 'rouge', '#2f8fd0': 'bleu', '#f2b52b': 'jaune', '#3fa66a': 'vert', '#8f7ae0': 'violet' }, inv = k === 3, o = h.map(function (x, i) { return i; }).sort(function (i, j) { return (h[i] - h[j]) * (inv ? -1 : 1); });
    return { type: 'ordre', debout: true, items: h.map(function (H, i) { return { n: 'crayon ' + CN[C[i]], v: svg(44, 116, '<g class="long" data-l="' + H + '">' + trace(p('M9 ' + (114 - H + 20) + 'L22 ' + (114 - H) + 'l13 20z', '#f7dfb8') + R(9, 114 - H + 20, 26, H - 20, C[i], 2)) + p('M18 ' + (114 - H + 7) + 'l4-7 4 7z', K) + '</g>') }; }), bon: o, dit: inv ? 'Range les crayons, du plus grand au plus petit.' : 'Range les crayons, du plus petit au plus grand.', aide: 'Ils sont tous posés en bas. ' + (inv ? 'On cherche le plus grand, puis le plus grand de ceux qui restent.' : 'On cherche le plus petit, puis le plus petit de ceux qui restent.') };
  };
  /* la balançoire : le plus lourd descend. Les grands ne sont pas toujours les plus lourds */
  var LOURDS = [['éléphant', 'souris'], ['vache', 'poule'], ['o:caillou', 'ballon'], ['ours', 'papillon'], ['livre', 'ballon'], ['pomme', 'fraise'], ['marteau', 'gant']], TAILLE = { éléphant: 92, souris: 60, vache: 92, poule: 62, 'o:caillou': 58, ballon: 88, ours: 92, papillon: 60, livre: 62, pomme: 62, fraise: 62, marteau: 70, gant: 70 };
  X.masseMs = function (k) {
    var leger = k === 3 || k === 4 && !!r(0, 1), x = LOURDS[[0, r(1, 3), 2, r(4, 5), r(4, 6)][k]], g = r(0, 1), P = g ? [0, 1] : [1, 0], y = function (i) { return P[i] ? 108 : 158; };
    return { type: 'touche', bon: P.indexOf(leger ? 1 : 0), dit: 'Qu’est-ce qui est le plus ' + (leger ? 'léger' : 'lourd') + ' ? Touche-le.', vue: svg(330, 224, trace(p('M165 146l28 72h-56z', '#8f7ae0') + p('M24 ' + (y(0) + 4) + 'L306 ' + (y(1) + 4), 'none', ' stroke-width="13"') + p('M24 ' + (y(0) + 4) + 'L306 ' + (y(1) + 4), 'none', ' stroke="#ffc93c" stroke-width="7"')) + [0, 1].map(function (i) { var m = x[P[i]], T = TAILLE[m]; return a(i ? 204 : 10, y(i) - 96, cible(i, 'un côté de la balançoire', 0, -4, 116, 102, d(m, 58 - T / 2, 96 - T, T))); }).join('')), aide: leger ? 'Le plus léger monte.' : 'Le plus lourd descend.' + (k === 2 ? ' Et pourtant, il est petit !' : '') };
  };
  // le collier : une perle se reconnait à sa couleur et à sa forme
  var PERLES = [['rouge', function () { return c(0, 0, 17, '#e2543b'); }], ['bleu', function () { return R(-15, -15, 30, 30, '#2f8fd0', 4); }], ['jaune', function () { return p('M0 -20L19 14H-19z', '#ffc93c'); }], ['vert', function () { return p('M0 -20L18 0L0 20L-18 0z', '#3fa66a'); }]];
  X.collierMs = function (k) {
    var P = mel(PERLES).slice(0, k ? 3 : 2), S = [[0, 1], [0, 1], [0, 0, 1], [0, 1, 2], [0, 1, 1]][k], n = [7, 8, 9, 9, 9][k], t = serie(n, function (i) { return S[i % S.length]; }), x = un([['ours', 'de l’ours'], ['lapin', 'du lapin'], ['chat', 'du chat'], ['lion', 'du lion']]);
    return { type: 'enfiler', perles: P.map(function (y) { return { n: y[0], v: '<g class="o" data-m="' + y[0] + '" stroke="' + K + '" stroke-width="3" stroke-linejoin="round">' + y[1]() + '</g>' }; }), suite: t, pas: S.length, depart: n - 3, bon: t.slice(n - 3), ami: d(x[0], 0, 0, 104), dit: 'Continue le collier ' + x[1] + '.', aide: 'On dit la suite : ' + t.map(function (i) { return P[i][0]; }).join(', ') + '.', vue: '' };
  };
  X.motifMs = function (k) {
    var M = mel(['pomme', 'fleur', 'étoile', 'canard', 'poisson', 'ballon', 'soleil', 'chat']), S = [[0, 1], [0, 1], [0, 0, 1], [0, 1, 2], [0, 1, 1]][k], n = 6, t = serie(n, function (i) { return S[i % S.length]; }), h = k === 0 ? n - 1 : k === 1 ? r(2, 3) : r(3, 5), b = t[h], f = S.length > 2 && k === 3 ? sauf([0, 1, 2], b) : [1 - b, 2];
    return choix(image(M[b]), f.map(function (x) { return image(M[x]); }), { dit: 'Qu’est-ce qui va dans le trou ?', vue: svg(n * 56 + 8, 64, R(1, 1, n * 56 + 6, 62, '#fff', 14, ' stroke="#cfdcec" stroke-width="2"') + t.map(function (x, i) { return i === h ? '<g class="o" data-m="?">' + R(7 + i * 56, 7, 50, 50, '#fff3cf', 12, ' stroke="#f2a52b" stroke-width="3" stroke-dasharray="7 5"') + '</g>' : d(M[x], 8 + i * 56, 8, 48); }).join('')), aide: 'On dit la suite : ' + t.map(function (x) { return N[M[x]][1]; }).join(', ') + '.' });
  };

  /* ============================== MOYENNE SECTION, le langage ============================== */
  // des mots sans « e » muet à la fin : le nombre de syllabes est le même, quel que soit l'accent
  var SYL = {}, DITSYL = {}; ('chat:chat,loup:loup,lit:lit,la-pin:la pain,cha-peau:cha peau,mou-ton:mou ton,bal-lon:bas long,ba-teau:bas taux,ca-nard:cas nard,pois-son:pois son,man-teau:ment taux,tam-bour:temps bour,es-car-got:ès car go,pa-pil-lon:pas pis yon,cham-pi-gnon:champ pis gnon,pan-ta-lon:pan ta long,é-lé-phant:é lé fend,hé-ris-son:hé ris son,cho-co-lat:chaud co la').split(',').forEach(function (x) { var t = x.split(':'), m = t[0].replace(/-/g, ''); SYL[m] = t[0].split('-'); DITSYL[m] = t[1].split(' '); });      // ce qui se lit, puis ce que dit la voix : des petits mots qui sonnent pareil
  function mots(n) { return Object.keys(SYL).filter(function (m) { return SYL[m].length === n; }); }
  function leMot(m) { return N[m] ? N[m][1] : m; }
  X.syllabeMs = function (k) {
    var n = [2, r(1, 2), 3, 2, 3][k], m = un(mots(n)), s = SYL[m], t; if (k < 3) return { type: 'frapper', bon: n, max: 4, clair: 'boum', image: svg(100, 100, d(m, 2, 2, 96)), nom: 'Frapper', compte: DITSYL[m], mot: m, dit: 'Tape les morceaux du mot : ' + m + '.', aide: maj(s.join('-')) + '. On tape ' + ['', 'une', 'deux', 'trois'][n] + ' fois.' };
    t = mel(mots(n).filter(function (x) { return x !== m && SYL[x][0] !== s[0]; })).slice(0, 1).concat(mel(mots(k === 3 ? 3 : 2)).slice(0, 1)); return choix(image(m, m), t.map(function (x) { return image(x, x); }), { dit: 'Quel est ce mot ?', mot: m, voix: DITSYL[m].join('… ') + '… Quel est ce mot ?', secours: s.join(' - ') + '. Quel est ce mot ?', aide: s.join('-') + ' : ' + m + ' !' });
  };
  X.nasaleMs = function (k) { return paire(NASALES[k % 4], k === 4 ? 1 - (X.nasaleMs.j || 0) : k ? r(0, 1) : X.nasaleMs.j = r(0, 1)); };
  X.criMs = function (k) { var t = mel(CRIS).slice(0, k < 2 ? 2 : 3), S = [[0, 1], [1, 1, 0], [2, 0, 1], [0, 2, 2], [1, 0, 2, 1]][k]; return { type: 'rejouer', lent: 1.9, touches: t.map(function (x) { return { v: svg(100, 100, d(x[0], 6, 6, 88)), n: x[0], cri: x[1].split(/ (?=[A-Z])/)[0] }; }), suite: S, dit: 'Écoute les animaux, puis refais pareil. Avec ta voix aussi !', aide: maj(S.map(function (i) { return t[i][0]; }).join(', ')) + '.', vue: '' }; };
  var DEHORS = { fond: p('M0 196q170-16 340 0v12q0 18-18 18H18q-18 0-18-18z', '#a9d98a') + trace(p('M6 82L52 40l46 42z', '#e2543b') + R(14, 82, 76, 116, '#ffe0a0', 3) + R(24, 96, 22, 24, '#bfe6fa', 3) + R(58, 96, 22, 24, '#bfe6fa', 3) + R(178, 118, 18, 82, '#b9793f', 4) + p('M187 14q36 0 32 34 14 34-14 44-20 26-40 4-26-8-14-44 0-38 36-38z', '#6cbf5a')), trous: [['derrière l’arbre', 190, 160, 66, 74, 1], ['sur le toit', 52, 34, 66, 64], ['devant la maison', 52, 176, 70, 70], ['entre la maison et l’arbre', 121, 166, 62, 74]] },
    DEDANS = { fond: R(0, 212, 340, 14, '#e9dcc3', 6) + trace(table(14, 140, 194, 74)), trous: [['au-dessus de la table', 111, 36, 90, 66], ['sur la table', 111, 105, 90, 68], ['sous la table', 111, 183, 120, 62]] };
  X.placeMs = function (k) { var ou = ['devant la maison', 'entre la maison et l’arbre', 'derrière l’arbre', 'sous la table', 'au-dessus de la table'][k], m = k === 4 ? un(['papillon', 'abeille']) : un(['chat', 'lapin', 'canard', 'poule', 'tortue', 'mouton']); if (k === 1 && r(0, 1)) ou = 'sur le toit'; if (k === 3 && r(0, 1)) ou = 'sur la table'; return placer(k < 3 ? DEHORS : DEDANS, ou, m); };
  var CONTRAIRES = [['verreplein', 'verrevide', 'un verre plein', 'un verre vide'], ['boiteouverte', 'boitefermee', 'une boite ouverte', 'une boite fermée'], ['lampeallumee', 'lampeeteinte', 'une lampe allumée', 'une lampe éteinte'], ['crayonlong', 'crayoncourt', 'un crayon long', 'un crayon court'], ['jour', 'nuit', 'le jour', 'la nuit'], ['content', 'triste', 'un enfant content', 'un enfant triste']];
  X.contraireMs = function (k) { var x = CONTRAIRES[k === 4 ? r(4, 5) : k], y = CONTRAIRES[(k + r(1, 3)) % 4], s = r(0, 1), i = r(0, 4), nu = function (t) { return t.replace(/^(une?|la|le) /, ''); }; if (y === x) y = CONTRAIRES[(k + 1) % 4]; return choix(image(x[1 - s], nu(x[3 - s]), i), [image(x[s], nu(x[2 + s]), i)].concat(k ? [image(y[r(0, 1)], 'autre chose')] : []), { dit: 'Voici ' + x[2 + s] + '. Touche le contraire.', vue: svg(130, 116, R(2, 2, 126, 112, '#fff3cf', 18) + d(x[s], 15, 8, 100, i)), aide: 'Le contraire : ' + x[3 - s] + '.' }); };
  var HISTOIRES = [[['bebe', 'le bébé'], ['enfant', 'l’enfant'], ['adulte', 'le grand']], [['oeuf', 'l’œuf'], ['poussinS', 'le poussin'], ['@poule', 'la poule']], [['@pomme', 'la pomme entière'], ['*pommecroquee', 'la pomme croquée'], ['*trognon', 'le trognon']], [['graines', 'les graines'], ['germe', 'la petite pousse'], ['plantepot', 'la plante']], [['chenille', 'la chenille'], ['chrysalide', 'le cocon'], ['@papillon', 'le papillon']], [['*bonhomme', 'le bonhomme de neige'], ['*bonhommefond', 'il commence à fondre'], ['*flaqueneige', 'il a fondu']], [['*bougielongue', 'la bougie neuve'], ['*bougiemoyenne', 'la bougie à moitié'], ['*bougiecourte', 'la petite bougie']]];
  X.histoireMs = function (k) { var h = HISTOIRES[[r(0, 1), 2, 3, r(4, 5), 6][k]], t = mel([0, 1, 2]); if (t.join() === '0,1,2') t = [1, 2, 0]; return { type: 'ordre', items: t.map(function (i) { var m = h[i][0].replace(/^[@*]/, ''); return { v: svg(100, 100, d(/^[@*]/.test(h[i][0]) ? m : 'o:' + m, 2, 2, 96)), n: h[i][1] }; }), bon: [0, 1, 2].map(function (i) { return t.indexOf(i); }), dit: 'Range les images. Que se passe-t-il au début ? Et après ?', aide: 'D’abord, ' + h[0][1] + '. Ensuite, ' + h[1][1] + '. À la fin, ' + h[2][1] + '.' }; };
  // [l'histoire, la question, la bonne image, les autres, l'explication]
  var RECITS = [
    ['Un petit lapin a très faim. Il cherche une carotte dans le jardin. Son amie la tortue lui en donne une.', [['Qui a très faim ?', 'lapin', ['tortue', 'chat'], 'C’est le petit lapin. L’histoire parle surtout de lui.'], ['Qui aide le lapin ?', 'tortue', ['lapin', 'loup'], 'C’est la tortue. Elle lui donne une carotte.']]],
    ['La souris a perdu son chapeau. Le canard cherche avec elle. Le chapeau était sur la tête du mouton !', [['Qui a perdu son chapeau ?', 'souris', ['canard', 'mouton'], 'C’est la souris. L’histoire parle surtout d’elle.'], ['Qui a le chapeau sur la tête ?', 'mouton', ['souris', 'canard'], 'C’est le mouton !']]],
    ['Un ours veut dormir. Mais l’abeille fait trop de bruit. L’ours lui donne une fleur, et elle se tait.', [['Qui veut dormir ?', 'ours', ['abeille', 'poule'], 'C’est l’ours. L’histoire parle surtout de lui.'], ['Qui fait trop de bruit ?', 'abeille', ['ours', 'lapin'], 'C’est l’abeille.']]],
    ['Un petit éléphant a peur de l’eau. La grenouille lui tient la patte. Maintenant, il nage très bien.', [['Qui a peur de l’eau ?', 'éléphant', ['grenouille', 'poisson'], 'C’est le petit éléphant. L’histoire parle surtout de lui.'], ['Qui lui tient la patte ?', 'grenouille', ['éléphant', 'canard'], 'C’est la grenouille.']]],
    ['Le chat ne trouve plus sa maison. Il demande au hibou. Le hibou vole devant lui et montre le chemin.', [['Qui ne trouve plus sa maison ?', 'chat', ['hibou', 'souris'], 'C’est le chat. L’histoire parle surtout de lui.'], ['Qui montre le chemin ?', 'hibou', ['chat', 'renard'], 'C’est le hibou.']]] ];
  X.personnageMs = function (k) { var h = RECITS[k], x = h[1][k ? r(0, 1) : 0]; return choix(image(x[1]), x[2].map(function (m) { return image(m); }), { dit: x[0], voix: 'Écoute l’histoire. ' + h[0] + ' ' + x[0], secours: h[0] + ' ' + x[0], aide: x[3] }); };
  var MOTS4 = ['loup', 'lune', 'main', 'chat', 'lion', 'ours', 'robe', 'nid', 'pont'];
  X.lettreMs = function (k) {
    if (k < 3) { var l = lettreDe(k), C = r(0, 4); return choix(lettre(l, C), lettres(l, 2 + (k > 1), k > 0).map(function (x) { return lettre(x, C); }), { dit: 'Touche la lettre ' + l + ', comme ' + COMME[l] + '.', aide: 'Voici la lettre ' + l + '.' }); }
    var m = un(MOTS4), t = m.toUpperCase().split(''), i = k === 3 ? 0 : r(1, t.length - 1), L = t.length * 72 + 8; return { type: 'touche', bon: i, mot: m, dit: 'Voici le mot ' + m + '. Touche la lettre ' + t[i] + '.', vue: svg(L, 170, a(L / 2 - 46, 0, d(m, 0, 0, 92)) + t.map(function (x, j) { return a(4 + j * 72, 98, cible(j, 'lettre ' + x, 1, 0, 70, 70, R(4, 3, 64, 64, '#fff', 14, ' stroke="#cfdcec" stroke-width="3"') + mot(36, 52, x, 48, COUL[1]))); }).join('')), aide: 'La lettre ' + t[i] + ' est ici, dans ' + m + '.' };
  };
  X.traceMs = function (k) {
    var P = Math.PI; return [
      function () { return suivre(['bateau', 'île'], AMENE + 'le bateau à son île.', 'Des vagues : on monte, on descend, sans s’arrêter.', chemin(function (t) { return [42 + 256 * t, 105 - 46 * Math.sin(3 * P * t)]; }, 70)); },
      function () { return suivre(['grenouille', 'fleur'], 'Fais sauter la grenouille jusqu’à la fleur.', 'Des ponts : on monte, on redescend, et on repart.', chemin(function (t) { return [42 + 256 * t, 160 - 100 * Math.abs(Math.sin(3 * P * t))]; }, 90)); },
      function () { return suivre(['lapin', 'carotte'], AMENE + 'le lapin à sa carotte.', 'Des pointes : on va tout droit, puis on tourne d’un coup.', chemin(function (t) { var z = t * 4, i = Math.min(3, Math.floor(z)), f = z - i; return [42 + 64 * z, i % 2 ? 45 + 120 * f : 165 - 120 * f]; }, 80)); },
      function () { return suivre(['avion', 'étoile'], 'Fais faire des boucles à l’avion.', 'Des boucles : on tourne, et on continue plus loin.', chemin(function (t) { var g = 4 * P * t; return [46 + 248 * t + 34 * Math.sin(g), 105 + 52 * Math.cos(g)]; }, 110)); },
      function () { return suivre(['escargot', 'o:salade'], 'Suis la coquille avec l’escargot, jusqu’au milieu.', 'Une spirale : on tourne, de plus en plus petit.', chemin(function (t) { var g = 4 * P * t, q = 1 - 0.86 * t; return [170 - 128 * q * Math.cos(g), 113 - 80 * q * Math.sin(g)]; }, 120), 226); }][k]();
  };
  O.mat.NOMS = N; O.mat.SYL = SYL; O.mat.RECITS = RECITS;
})(typeof window === 'undefined' ? global : window);
