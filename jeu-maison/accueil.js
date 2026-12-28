/* L'accueil de la maison : la fin de l'après-midi, la maison ouverte comme une maison de poupée. On voit toutes les pièces, et chacun y fait quelque chose.
 * Lumière : le ciel qui se couche dehors, les lampes déjà allumées dedans. On touche une pièce : la lampe s'éteint ; on touche encore : elle se rallume. */
window.AccueilMaison = function (jeu) {
  'use strict';
  var D = window.Dessins, K = D.K, G = D.G, O = Lieu.outils(K.noir), S = O.S, r = O.r, p = O.p, l = O.l, c = O.c, el = O.el, pose = O.pose, hasard = O.hasard;
  function g(nom, x, y, e, plus) { return pose(x, y, e, D.TRAIT + '<g' + (plus || '') + '>' + (G[nom] || nom) + '</g></g>'); }
  // quelqu'un en pied, 100 sur 150 : le corps de Noé, une autre tête
  function gens(qui, porte, h) { return D.TRAIT + D.noe(porte, h || '').replace(D.tete('noe', h || ''), D.tete(qui, h || '')) + '</g>'; }
  var ROBE = p('M36 53H64L70 104Q50 112 30 104Z', '#9c83d6') + p('M36 53H64L66 66H34Z', '#c9b8ee');

  // une fenêtre : le ciel du soir, un rideau de chaque côté
  function fen(x, y, w, h, rideau) { return r(x, y, w, h, 'url(#soir)', 3) + l('M' + (x + w / 2) + ' ' + y + 'v' + h + 'M' + x + ' ' + (y + h / 2) + 'h' + w, '#fffaf0', 3) + p('M' + (x - 5) + ' ' + (y - 3) + 'h' + w * 0.36 + 'q-2 ' + h * 0.6 + ' -' + w * 0.24 + ' ' + (h + 8) + 'h-' + w * 0.12 + 'z', rideau, 2.4) + p('M' + (x + w + 5) + ' ' + (y - 3) + 'h-' + w * 0.36 + 'q2 ' + h * 0.6 + ' ' + w * 0.24 + ' ' + (h + 8) + 'h' + w * 0.12 + 'z', rideau, 2.4) + l('M' + (x - 9) + ' ' + (y - 4) + 'h' + (w + 18), '#a9713f', 4); }
  function cadre(x, y, w, h, d) { return r(x, y, w, h, '#fffaf0', 2, 3) + d; }
  // les pièces : dessinées dans 140 de haut et L de large ; m : le mur, s : le sol
  var PIECES = {
    noe: { nom: 'La chambre de Noé', m: '#a9d3ee', m2: '#98c6e6', s: '#d9a066', d: function (L) {
      return fen(18, 24, 40, 40, '#4aa3df') + cadre(74, 24, 32, 26, g('dino', 76, 23, 0.28)) + r(12, 92, 84, 12, '#dba86c', 3) + r(8, 72, 9, 58, '#c08a4f', 3) + p('M16 92Q18 78 34 80H96V104H16Z', '#ef6351') + '<g>' + pose(12, 60, 0.36, D.TRAIT + G.doudou + '</g>') + '</g>' + r(92, 84, 8, 46, '#c08a4f', 3) + el(L * 0.72, 130, L * 0.2, 7, '#ffd97a', 2) + g('caisse', L - 58, 84, 0.46) + (L > 200 ? g('cubes', 112, 96, 0.34) : ''); } },
    mila: { nom: 'La chambre de Mila', m: '#ffe3a0', m2: '#fbd685', s: '#c98d5a', d: function (L) {
      return fen(L - 62, 24, 40, 40, '#9c83d6') + g('bibli', 4, 52, 0.78) + g('grandePlante', 4, 22, 0.32) + r(L - 92, 88, 82, 8, '#dba86c', 2) + r(L - 88, 96, 6, 34, '#a9713f') + r(L - 22, 96, 6, 34, '#a9713f') + g('dictionnaire', L - 46, 66, 0.24) + g('cahierVert', L - 78, 68, 0.22) + g('cartable', L - 74, 98, 0.32) + (L > 240 ? cadre(92, 22, 30, 24, g('musique', 95, 22, 0.24)) : ''); } },
    bain: { nom: 'La salle de bain', m: '#bfe9e4', m2: '#a8dcd6', s: '#e9f3f3', carreaux: 1, d: function (L) {
      return r(L * 0.5 - 18, 22, 36, 34, '#e8f7fb', 17) + l('M' + (L * 0.5 - 8) + ' 40l12 -12', '#fff', 4) + g('serviette', 6, 48, 0.3) + g('bain', L * 0.5 - 46, 52, 0.92) + g('savon', L - 34, 104, 0.26); } },
    salon: { nom: 'Le salon', m: '#c9e3b4', m2: '#b9d8a1', s: '#b97a45', d: function (L) {
      return cadre(L * 0.5 - 22, 22, 44, 30, p('M' + (L * 0.5 - 20) + ' 50l12 -14 9 9 7 -8 12 13z', '#63bd77', 0) + c(L * 0.5 + 10, 32, 4, '#ff9a4a', 0)) + el(L * 0.5, 131, L * 0.4, 7, '#e8745f', 2) + p('M10 130V84Q10 60 34 60H58Q80 60 80 84V130Z', '#ff9a4a') + g('mamie', 24, 42, 0.42) + p('M30 86Q45 78 62 86L64 108H28Z', '#4aa3df') + r(28, 100, 36, 18, '#ffb06e', 4) + r(4, 90, 18, 40, '#f07f2c', 8) + r(68, 90, 18, 40, '#f07f2c', 8) + g('livre', 34, 84, 0.26) + r(L - 40, 96, 30, 34, '#a9713f', 3) + g('plante', L - 45, 58, 0.42); } },
    entree: { nom: 'L’entrée', m: '#f6d2c4', m2: '#f0c2b1', s: '#c98d5a', d: function (L) {
      return g('partir', 2, 44, 0.88) + g('portemanteau', L - 58, 38, 0.6) + g('bottes', L - 40, 104, 0.26) + r(24, 128, 44, 6, '#8d97a3', 2, 2); } },
    cuisine: { nom: 'La cuisine', m: '#ffd2ae', m2: '#ffc498', s: '#f2ead9', dames: 1, d: function (L) {
      return fen(L * 0.5 - 20, 20, 40, 32, '#63bd77') + g('frigo', L - 72, 40, 0.92) + '<g>' + pose(L * 0.5 - 38, 40, 0.62, gens('papa', { pull: 1, pantalon: 1, chaussures: 1 })) + '</g>' + r(6, 90, L * 0.5 - 24, 40, '#fffaf0', 3) + r(3, 86, L * 0.5 - 18, 7, '#dba86c', 2) + l('M' + (6 + (L * 0.5 - 24) / 2) + ' 94V130', K.noir, 2) + c((L * 0.5 - 24) / 2 - 1, 108, 2.4, K.gris2, 1.6) + c((L * 0.5 - 24) / 2 + 13, 108, 2.4, K.gris2, 1.6); } },
    grenier: { nom: 'La buanderie, sous le toit', m: '#e6cfae', m2: '#d9bd95', s: '#b97a45', d: null }
  };
  function piece(nom, L) {
    var q = PIECES[nom], s = r(0, 0, L, 140, q.m, 0, 0), X, i;
    if (q.carreaux) { s += '<path d="'; for (X = 0; X < L; X += 16) s += 'M' + X + ' 62V130'; for (i = 62; i < 130; i += 16) s += 'M0 ' + i + 'H' + L; s += '" stroke="#fff" stroke-width="2" opacity=".8"/>'; }
    else for (X = 10; X < L; X += 24) s += r(X, 0, 9, 130, q.m2, 0, 0);
    s += r(0, 124, L, 5, '#fffaf0', 0, 0) + r(0, 129, L, 11, q.s, 0, 0);
    if (q.dames) for (X = 0; X < L; X += 24) s += r(X, 129, 12, 11, '#e8745f', 0, 0);
    s += q.d(L);
    // la lampe et sa lumière ; éteinte, la pièce passe au bleu du soir
    var x = L * (nom === 'entree' ? 0.5 : nom === 'bain' ? 0.24 : nom === 'noe' ? 0.7 : nom === 'mila' ? 0.42 : nom === 'salon' ? 0.76 : 0.3);
    return '<g class="jour">' + s + '<path d="M' + (x - 11) + ' 25L' + (x - 52) + ' 129H' + (x + 52) + 'L' + (x + 11) + ' 25Z" fill="url(#clarte)"/></g><rect class="nuit" width="' + L + '" height="140" fill="#26305e"/>' + l('M' + x + ' 0V14', K.noir, 2.4) + p('M' + (x - 13) + ' 26Q' + (x - 11) + ' 13 ' + x + ' 13T' + (x + 13) + ' 26Z', '#ef6351', 2.4) + '<ellipse class="ampoule" cx="' + x + '" cy="26" rx="8" ry="3.500" fill="#fff6c9"/>' + '<rect width="' + L + '" height="140" fill="none"' + S(3.4) + '/>';
  }
  function arbre() { return p('M46 100L50 52H62L66 100Z', '#8a5a3a') + p('M54 66L40 52M58 62L72 48', 'none', 5) + c(34, 40, 21, '#5fa35c') + c(78, 38, 21, '#4f9350') + c(56, 24, 25, '#6db266') + '<circle cx="56" cy="38" r="24" fill="#6db266"/>' + [[34, 38], [60, 20], [78, 34], [52, 42]].map(function (a) { return c(a[0], a[1], 3.6, '#ef6351', 1.8); }).join(''); }

  function dessine(T) {
    var W = T.W, H = T.H, f = '', o = [], places, m = {}, i, X;
    if (T.debout) {
      var z = H / 711, haut = 56 * T.px, e0 = 100 * z;
      m = { x: 26, w: W - 52, faite: haut + 60, sol: 498 * z, etage: e0 };
      m.toit = m.sol - 3 * e0; m.plan = [['noe', 'mila'], ['bain', 'salon'], ['entree', 'cuisine']]; m.parts = [[0.5, 0.5], [0.42, 0.58], [0.4, 0.6]];
      places = { '.titre': [6, haut, W - 12, 50], '#age4': [4, 504 * z, W - 12, (H - 520 * z) / 2 - 2], '#age7': [8, 504 * z + (H - 520 * z) / 2 + 2, W - 12, (H - 520 * z) / 2 - 2] };
    } else {
      m.w = Math.min(W - 170, 880); m.x = (W - m.w) / 2 + 14; m.faite = 82; m.etage = 142; m.sol = 472; m.toit = m.sol - 2 * 142;
      m.plan = [['noe', 'bain', 'mila'], ['salon', 'entree', 'cuisine']]; m.parts = [[0.38, 0.25, 0.37], [0.37, 0.22, 0.41]];
      places = { '.titre': [150 * T.px, 6, W - 300 * T.px, 70], '#age4': [14, 404, W / 2 - 54, 188], '#age7': [W / 2 + 40, 404, W / 2 - 54, 188] };
    }
    f += '<defs>' + O.degrade('ciel', [[0, '#6f7fc0'], [0.35, '#c69bc4'], [0.62, '#ffb68a'], [0.85, '#ffd9a0']]) + O.degrade('soir', [[0, '#8e8fcb'], [1, '#ffbf90']]) + O.degrade('clarte', [[0, '#fff3c0', 0.75], [1, '#fff3c0', 0.05]]) + O.degrade('herbe', [[0, '#8fbf62'], [1, '#4f8a4a']]) + '<radialGradient id="lumiere"><stop offset="0" stop-color="#fff0c0" stop-opacity=".9"/><stop offset="1" stop-color="#fff0c0" stop-opacity="0"/></radialGradient><pattern id="tuiles" width="28" height="22" patternUnits="userSpaceOnUse"><rect width="28" height="22" fill="#cf4f3a"/><path d="M0 0q7 12 14 0q7 12 14 0M-7 11q7 12 14 0q7 12 14 0q7 12 14 0" fill="none" stroke="#a83a2a" stroke-width="2.600"/></pattern></defs>';
    f += r(0, 0, W, H, 'url(#ciel)', 0, 0);
    [[0.06, 0.06], [0.2, 0.03], [0.94, 0.1], [0.78, 0.04], [0.5, 0.02]].forEach(function (a) { f += c(W * a[0], H * a[1] + 6, 2.2, '#fff', 0); });
    f += '<circle cx="' + W * 0.12 + '" cy="' + (m.sol - 40) + '" r="' + (T.debout ? 90 : 130) + '" fill="url(#lumiere)"/>' + '<path d="M0 ' + (m.sol - 50) + 'Q' + W * 0.25 + ' ' + (m.sol - 120) + ' ' + W * 0.5 + ' ' + (m.sol - 60) + 'T' + W + ' ' + (m.sol - 80) + 'V' + H + 'H0Z" fill="#a98bb0"/><path d="M0 ' + (m.sol - 10) + 'Q' + W * 0.2 + ' ' + (m.sol - 50) + ' ' + W * 0.5 + ' ' + (m.sol - 20) + 'T' + W + ' ' + (m.sol - 34) + 'V' + H + 'H0Z" fill="#7f9b72"/>';
    // le jardin : l'herbe, l'allée, la clôture, les fleurs
    f += r(-5, m.sol - 2, W + 10, H - m.sol + 8, 'url(#herbe)', 0, 0);
    for (X = 4; X < W; X += 26) if (X < m.x - 16 || X > m.x + m.w + 2) f += p('M' + X + ' ' + (m.sol + 6) + 'v-36l8 -9 8 9v36z', '#fffaf0', 2.4);
    f += l('M0 ' + (m.sol - 18) + 'H' + (m.x - 8) + 'M' + (m.x + m.w + 8) + ' ' + (m.sol - 18) + 'H' + W, '#fffaf0', 6);
    var ent = m.x + m.w * (T.debout ? 0.2 : 0.48); f += '<path d="M' + (ent - 24) + ' ' + m.sol + 'h48L' + (W / 2 + 62) + ' ' + H + 'H' + (W / 2 - 62) + 'Z" fill="#e6cfa4"/>';
    for (i = 0; i < 26; i++) { var fx = hasard(i) * W, fy = m.sol + 16 + hasard(i + 40) * (H - m.sol - 24); if (Math.abs(fx - W / 2) > 74) f += '<circle cx="' + fx + '" cy="' + fy + '" r="4" fill="' + ['#fffaf0', '#ffc94d', '#f8a9bd'][i % 3] + '"/><circle cx="' + fx + '" cy="' + fy + '" r="1.600" fill="#e19c1c"/>'; }
    if (!T.debout) o.push({ n: 'arbre', x: -34, y: m.sol - 262, w: 210, h: 262, vb: '0 0 112 100', c: 'arbre', st: 'overflow:visible', s: arbre() });
    // la maison : la cheminée, le toit de tuiles, les murs
    var xg = m.x - 10, xd = m.x + m.w + 10, mil = m.x + m.w / 2, deb = T.debout ? 14 : 30, chx = m.x + m.w * 0.78, pente = (m.toit - m.faite) / (m.w / 2 + 10 + deb);
    f += r(chx, m.faite + (chx - mil) * pente - 26, 34, 70, '#c98d5a') + r(chx - 5, m.faite + (chx - mil) * pente - 34, 44, 12, '#a9713f', 2);
    [0, 1, 2].forEach(function (n) { o.push({ x: chx + 2, y: m.faite + (chx - mil) * pente - 62, w: 30, h: 30, c: 'fumee', st: 'animation-delay:' + -n * 2 + 's', s: c(50, 50, 40, '#fff6ee', 0) }); });
    f += p('M' + (xg - deb) + ' ' + (m.toit + 6) + 'L' + mil + ' ' + m.faite + 'L' + (xd + deb) + ' ' + (m.toit + 6) + 'Z', 'url(#tuiles)') + r(xg, m.toit - 2, xd - xg, m.sol - m.toit + 8, '#f3e3c8', 3);
    // le grenier, ouvert dans le toit : la lessive sèche sur son fil
    var hg = m.toit - m.faite, gb = (m.w / 2) * 0.74, gh = hg * 0.74, base = m.toit - 2, gx = mil - gb, haut2 = base - gh, plat = gb * 0.26;
    f += p('M' + gx + ' ' + base + 'L' + (mil - plat) + ' ' + haut2 + 'H' + (mil + plat) + 'L' + (mil + gb) + ' ' + base + 'Z', '#f0dcb8') + '<path d="M' + (gx + 8) + ' ' + (base - 6) + 'H' + (mil + gb - 8) + '" stroke="#b97a45" stroke-width="9"/>' + l('M' + mil + ' ' + haut2 + 'v' + gh * 0.16, '#a9713f', 5);
    var fil = haut2 + gh * 0.3, th = Math.min(gh * 0.5, 48); f += l('M' + (mil - gb * 0.52) + ' ' + fil + 'Q' + (mil - 10) + ' ' + (fil + 9) + ' ' + (mil + gb * 0.42) + ' ' + fil, K.noir, 2.4);
    ['tshirt', 'ch-vert-raies', 'pantalon', 'tshirtJaune'].forEach(function (n, k) { var nb = gb * 0.9 / 4; if (k < 3 || !T.debout) o.push({ n: 'linge', x: mil - gb * 0.5 + k * nb, y: fil + 1, w: th, h: th, c: 'linge', st: 'animation-delay:-' + k * 0.7 + 's', s: D.TRAIT + G[n] + '</g>' }); });
    o.push({ n: 'machine', x: mil + gb * 0.46, y: base - th * 1.1 - 5, w: th * 1.1, h: th * 1.1, s: '<g class="tremble">' + D.TRAIT + G.machine + '</g></g>' });
    // les pièces
    m.plan.forEach(function (rang, j) {
      var x = m.x, Y = m.toit + j * m.etage + 4;
      rang.forEach(function (nom, k) {
        var w = m.w * m.parts[j][k], ech = (m.etage - 8) / 140, L = (w - 6) / ech;
        o.push({ n: 'piece-' + nom, x: x + 3, y: Y, w: w - 6, h: m.etage - 8, vb: '0 0 ' + L + ' 140', c: 'piecem', s: piece(nom, L) });
        function pos(n, a, b, t, d, cl) { o.push({ n: n, x: x + 3 + a * ech, y: Y + b * ech, w: t * ech, h: t * ech, c: cl, s: d }); }
        if (nom === 'cuisine') pos('marmite', (L * 0.5 - 24) / 2 - 16, 50, 44, '<g class="vapeur">' + l('M36 18q-8 -10 0 -20M58 16q-8 -10 0 -20', '#fff', 5) + '</g><g class="tremble">' + D.TRAIT + G.marmite + '</g></g>');
        if (nom === 'salon') pos('telephone', L - 42, 72, 28, '<g class="tremble">' + D.TRAIT + G.telephone + '</g></g>');
        if (nom === 'noe' && L > 150) pos('ballon', L * 0.6, 98, 32, '<g class="rebond">' + D.TRAIT + G.ballon + '</g></g>');
        x += w;
      });
    });
    // devant : Noé, Mila et Praline
    var a4 = places['#age4'], a7 = places['#age7'], ht = T.debout ? a4[3] * 0.98 : 178, lt = ht * 2 / 3;
    o.push({ n: 'noe', x: a4[0] + (T.debout ? 22 : 18), y: a4[1] + a4[3] - ht, w: lt, h: ht, vb: '0 0 100 150', c: 'vit', s: el(50, 145, 28, 4, 'rgba(30,50,20,.3)', 0) + '<g class="calme">' + gens('noe', { tshirt: 1, pantalon: 1, chaussures: 1 }) + '</g><g class="joie">' + gens('noe', { tshirt: 1, pantalon: 1, chaussures: 1 }, 'joie') + '</g>' });
    o.push({ n: 'mila', x: a7[0] + a7[2] - lt - (T.debout ? 22 : 14), y: a7[1] + a7[3] - ht, w: lt, h: ht, vb: '0 0 100 150', c: 'vit v2', s: el(50, 145, 28, 4, 'rgba(30,50,20,.3)', 0) + ['', 'joie'].map(function (h) { return '<g class="' + (h || 'calme') + '">' + gens('mila', { bottes: 1 }, h).replace(D.tete('mila', h), '') + ROBE + pose(22, 0, 0.56, D.TRAIT + D.tete('mila', h) + '</g>') + '</g>'; }).join('') });
    var pc = T.debout ? 52 : 84; o.push({ n: 'chat', x: T.debout ? m.x + m.w * 0.68 : W / 2 - pc / 2, y: T.debout ? m.toit + 2 * m.etage - pc : H - pc - 28, w: pc, h: pc, c: 'chat', s: el(48, 95, 30, 4, 'rgba(30,50,20,.3)', 0) + '<g class="saut">' + D.TRAIT + G.chatAssis + '</g></g>' });
    return { fond: f, objets: o, places: places };
  }
  var note = jeu.note, sons = jeu.sons;
  Lieu({ dessine: dessine, touche: function (n, e) {
    jeu.audio();
    if (n.indexOf('piece-') === 0) { var noir = e.classList.toggle('eteint'); note(noir ? 420 : 620, 0, 0.05, 'square', 0.05); if (!noir) jeu.dire(PIECES[n.slice(6)].nom + '.'); }
    else if (n === 'chat') { note(620, 0, 0.18, 'sawtooth', 0.04, 880); note(880, 0.18, 0.3, 'sawtooth', 0.04, 480); }
    else if (n === 'noe' || n === 'mila') { sons.plop(); jeu.bonjour(); }
    else if (n === 'telephone') { [0, 0.12, 0.24].forEach(function (x) { note(1320, x, 0.08, 'sine', 0.08); }); }
    else if (n === 'marmite' || n === 'machine') { [0, 0.18, 0.36, 0.54].forEach(function (x) { note(150, x, 0.12, 'triangle', 0.16); }); }
    else sons.plop();
  } });
};
