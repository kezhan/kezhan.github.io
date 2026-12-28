// Les olympiades des animaux : tous les dessins, en SVG, écrits à la main. Aucune image à télécharger.
// Chaque objet tient dans un carré de 100 sur 100. Les animaux ont une tête (tete) et un corps de sportif (athlete).
// Bondi, la grenouille championne, a aussi son portrait en pied. Les anneaux sont ceux du jeu : une ronde à nous.
(function () {
  'use strict';
  var K = { noir: '#2e2a3b', rouge: '#ef5350', rouge2: '#c23a3a', jaune: '#ffc93c', jaune2: '#e29a12', orange: '#ff8a3c', bleu: '#3f9ad6', bleu2: '#2a6fa5', ciel: '#d6efff',
    vert: '#5fc26b', vert2: '#3b914b', herbe: '#7ccb6a', gris: '#cfd5dd', gris2: '#8d97a6', blanc: '#ffffff', creme: '#fff3dc', bois: '#d9a066', bois2: '#a86f3c', rose: '#f8a9bd', violet: '#9a7fd1',
    piste: '#e0764e', piste2: '#c95f3b', sable: '#f6dc9c', turquoise: '#2fb8ac', or: '#ffc93c', argent: '#cfd5dd', bronze: '#d68b4f' };
  var T = ' stroke="none"', X = typeof module !== 'undefined' && module.exports ? require('./terrains.js') : window.Terrains;      // X : le sol, la piste, les gradins (terrains.js) ; records.html s'en passe
  function R(x, y, w, h, f, rx, o) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + (rx || 0) + '" fill="' + f + '"' + (o || '') + '/>'; }
  function O(cx, cy, rx, ry, f, o) { return '<ellipse cx="' + cx + '" cy="' + cy + '" rx="' + rx + '" ry="' + ry + '" fill="' + f + '"' + (o || '') + '/>'; }
  function C(cx, cy, r, f, o) { return '<circle cx="' + cx + '" cy="' + cy + '" r="' + r + '" fill="' + f + '"' + (o || '') + '/>'; }
  function P(d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }
  function S(coul, w) { return ' stroke="' + coul + '" stroke-width="' + w + '"'; }
  function L(d, coul, w) { return P(d, 'none', S(coul || K.noir, w || 3)); }
  function ici(x, y, s, quoi, o) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')"' + (o || '') + '>' + quoi + '</g>'; }
  function txt(x, y, s, t, coul, o) { return '<text x="' + x + '" y="' + y + '" font-size="' + s + '" text-anchor="middle" font-weight="800" fill="' + (coul || K.noir) + '" stroke="none"' + (o || '') + '>' + t + '</text>'; }
  var D, TRAIT = '<g stroke="' + K.noir + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round" fill="none">';
  function svg(dedans, vb, attr) { return '<svg viewBox="' + (vb || '0 0 100 100') + '" aria-hidden="true"' + (attr || '') + '>' + TRAIT + dedans + '</g></svg>'; }

  /* ───────── les animaux ───────── */
  var ANIMAUX = {
    grenouille: { nom: 'Bondi', le: 'la grenouille', coul: '#6fcf5c', maillot: K.rouge },
    lapin: { nom: 'Flèche', le: 'le lapin', coul: '#f1ebe3', maillot: K.bleu },
    tortue: { nom: 'Douce', le: 'la tortue', coul: '#9ad672', maillot: K.jaune },
    renard: { nom: 'Roux', le: 'le renard', coul: '#f28b3d', maillot: K.vert },
    ours: { nom: 'Bouba', le: 'l’ours', coul: '#b98654', maillot: K.violet },
    souris: { nom: 'Mimi', le: 'la souris', coul: '#bfc3cf', maillot: K.rose }
  };
  function visage(h, y) {
    var yeux = h === 'joie' ? L('M35 ' + y + 'q5-6 10 0M55 ' + y + 'q5-6 10 0', K.noir, 3)
      : C(40, y, 3.8, K.noir, T) + C(60, y, 3.8, K.noir, T) + C(41.3, y - 1.3, 1.3, '#fff', T) + C(61.3, y - 1.3, 1.3, '#fff', T);
    var bouche = h === 'joie' ? P('M41 ' + (y + 12) + 'q9 13 18 0z', '#c23a3a', S(K.noir, 2.5)) : h === 'oups' ? O(50, y + 16, 4, 5, '#7a3b3b', S(K.noir, 2)) : L('M42 ' + (y + 13) + 'q8 7 16 0', K.noir, 3);
    return yeux + bouche + (h === 'oups' ? L('M33 ' + (y - 10) + 'l9 3M67 ' + (y - 10) + 'l-9 3', K.noir, 2.5) : '');
  }
  function joues(y) { return C(30, y, 5, K.rose, T + ' opacity=".7"') + C(70, y, 5, K.rose, T + ' opacity=".7"'); }
  function tete(nom, h) {
    var c = ANIMAUX[nom].coul;
    if (nom === 'lapin') return O(36, 22, 9, 21, c) + O(36, 24, 4, 14, K.rose, T) + O(64, 22, 9, 21, c) + O(64, 24, 4, 14, K.rose, T) + O(50, 63, 30, 27, c) + joues(70) + C(50, 66, 2.8, K.rose, T) + visage(h, 58);
    if (nom === 'tortue') return O(50, 70, 42, 24, K.bois) + L('M22 62q8 14 4 26M78 62q-8 14-4 26M38 90l4-10M62 90l-4-10', K.bois2, 2.5) + O(50, 48, 27, 28, c) + joues(60) + visage(h, 48);
    if (nom === 'renard') return P('M22 42 24 10 46 28Z', c) + P('M78 42 76 10 54 28Z', c) + P('M27 34l1-15 10 9z', K.noir, T) + P('M73 34l-1-15-10 9z', K.noir, T) + O(50, 61, 32, 27, c) + O(33, 73, 13, 10, K.blanc, T) + O(67, 73, 13, 10, K.blanc, T) + O(50, 66.5, 4, 3, K.noir, T) + visage(h, 57);
    if (nom === 'ours') return C(26, 33, 11, c) + C(26, 33, 5, K.creme, T) + C(74, 33, 11, c) + C(74, 33, 5, K.creme, T) + C(50, 59, 31, c) + O(50, 71, 14, 11, K.creme, T) + O(50, 65.5, 4.5, 3.3, K.noir, T) + visage(h, 56);
    if (nom === 'souris') return C(24, 33, 17, c) + C(24, 33, 9, K.rose, T) + C(76, 33, 17, c) + C(76, 33, 9, K.rose, T) + O(50, 63, 27, 26, c) + L('M24 68l-12-3M24 73l-12 3M76 68l12-3M76 73l12 3', K.gris2, 2) + C(50, 66, 3, K.rose, T) + visage(h, 58);
    // Bondi, la grenouille : deux gros yeux en haut de la tête et un bandeau rouge de championne
    var oeil = function (x) { return C(x, 33, 14, c) + C(x, 33, 8.5, K.blanc, S(K.noir, 2.5)) + (h === 'joie' ? L('M' + (x - 5) + ' 34q5-6 10 0', K.noir, 3) : C(x + 1, 34, 4, K.noir, T) + C(x + 2.3, 32.6, 1.3, '#fff', T)); };
    return O(50, 64, 35, 27, c) + oeil(31) + oeil(69) + P('M17 52Q50 43 83 52L82 60Q50 51 18 60Z', K.rouge) + joues(72) +
      (h === 'joie' ? P('M34 70q16 18 32 0z', '#c23a3a', S(K.noir, 2.5)) : h === 'oups' ? O(50, 76, 5, 6, '#7a3b3b', S(K.noir, 2)) + L('M19 22l10 2M81 22l-10 2', K.noir, 2.5) : L('M32 71q18 13 36 0', K.noir, 3));
  }
  // un sportif debout, 100 sur 140 ; o.temoin : il porte le témoin du relais
  function athlete(nom, o) {
    var a = ANIMAUX[nom], c = a.coul; o = o || {};
    return R(38, 98, 10, 30, c, 5) + R(52, 98, 10, 30, c, 5) + O(40, 131, 10, 5.5, K.blanc) + O(62, 131, 10, 5.5, K.blanc) +
      R(17, 70, 11, 28, c, 5.5, ' transform="rotate(18 22 70)"') + R(72, 70, 11, 28, c, 5.5, ' transform="rotate(-18 78 70)"') +
      (o.temoin ? R(80, 86, 7, 24, K.jaune, 3, ' transform="rotate(-50 83 98)"') : '') +
      R(29, 64, 42, 42, a.maillot, 14) + R(41, 80, 18, 14, K.blanc, 3, S(K.noir, 2)) + ici(10, -6, 0.8, tete(nom, o.h || ''));
  }
  // Bondi en pied, 100 sur 150, médaille au cou
  function bondi(h) {
    var c = ANIMAUX.grenouille.coul;
    return O(28, 141, 16, 7, c) + O(72, 141, 16, 7, c) + P('M22 100q-12 8-6 22', 'none', S(K.noir, 12)) + P('M22 100q-12 8-6 22', 'none', S(c, 7)) + P('M78 100q12 8 6 22', 'none', S(K.noir, 12)) + P('M78 100q12 8 6 22', 'none', S(c, 7)) +
      O(50, 110, 30, 31, c) + O(50, 115, 18, 21, '#dcf4b8', T) + L('M36 86 50 106 64 86', K.bleu, 5) + C(50, 110, 9, K.or) + txt(50, 114, 10, '1', K.jaune2) + ici(5, 0, 0.9, tete('grenouille', h));
  }

  /* ───────── le matériel ───────── */
  var G = {};
  G.ballonFoot = C(50, 50, 36, K.blanc) + P('M50 37l12 9-4.500 14h-15L38 46z', K.noir) + L('M50 37V15M62 46l20-8M57.500 60l12 18M42.500 60 30 78M38 46l-20-8', K.noir, 3);
  G.ballonBasket = C(50, 50, 36, K.orange) + L('M14 50h72M50 14v72M24 25c14 13 14 37 0 50M76 25c-14 13-14 37 0 50', K.noir, 3);
  G.ballonRugby = '<g transform="rotate(-32 50 50)">' + O(50, 50, 40, 24, K.bois) + L('M32 50h36M38 44v12M46 44v12M54 44v12M62 44v12', K.blanc, 3) + '</g>';
  G.balleTennis = C(50, 50, 30, '#d9e84a') + L('M27 31c13 9 13 29 0 38M73 31c-13 9-13 29 0 38', K.blanc, 4);
  G.raquette = '<g transform="rotate(35 50 50)">' + R(45, 58, 10, 38, K.rouge, 4) + O(50, 34, 23, 28, K.creme) + L('M38 12v44M50 6v56M62 12v44M28 24h44M27 36h46M30 48h40', K.gris2, 1.6) + O(50, 34, 23, 28, 'none', S(K.bleu2, 5)) + '</g>';
  G.raquettePing = '<g transform="rotate(-25 50 50)">' + R(44, 60, 12, 32, K.bois, 4) + C(50, 38, 27, K.rouge) + '</g>' + C(82, 24, 8, K.blanc);
  G.volant = P('M50 86 22 34q28-18 56 0z', K.blanc) + L('M50 84 36 28M50 84V24M50 84l14-56', K.gris2, 2) + P('M40 78q10 16 20 0z', K.rouge);
  G.lunettes = L('M8 44q42-22 84 0', K.bleu2, 5) + O(31, 54, 19, 15, K.ciel) + O(69, 54, 19, 15, K.ciel) + L('M47 52h6', K.noir, 4) + L('M22 50q5-6 12-5M60 50q5-6 12-5', K.blanc, 3);
  G.palmes = P('M30 14h14l10 44-34 28-8-10z', K.turquoise) + L('M36 30 24 74M44 34 38 80', K.noir, 2) + P('M62 20h14l12 40-30 30-10-9z', K.turquoise) + L('M70 36 60 78M77 40l-5 38', K.noir, 2);
  G.velo = C(25, 66, 19, 'none', S(K.noir, 5)) + C(75, 66, 19, 'none', S(K.noir, 5)) + L('M25 66 42 36h28l5 30M42 36l12 30H25M70 36l-4-12h10M36 34h12', K.rouge, 5);
  G.casque = P('M12 62Q14 20 52 20Q88 22 90 62Q50 50 12 62Z', K.rouge) + L('M34 30q-6 12-6 24M54 24v24M72 30q6 10 6 22', K.blanc, 4) + L('M22 62q6 18 22 22M80 60q-4 16-14 22', K.noir, 3);
  G.ski = '<g transform="rotate(20 50 50)">' + R(30, 6, 10, 88, K.bleu, 5) + R(60, 6, 10, 88, K.bleu, 5) + R(29, 44, 12, 12, K.noir, 2, T) + R(59, 44, 12, 12, K.noir, 2, T) + '</g>' + L('M12 20 30 84M88 20 70 84', K.gris2, 3) + C(12, 18, 4, K.rouge) + C(88, 18, 4, K.rouge);
  G.patin = P('M34 12h22v34l26 10q6 3 6 12v6H30z', K.blanc) + L('M40 26h12M40 36h12', K.bleu, 3) + L('M36 74v10M78 74v10', K.noir, 3) + P('M22 84h70q0 8-10 8H22z', K.gris);
  G.luge = P('M14 50h66l8-10v18l-8 6H14z', K.rouge) + L('M24 64v14M70 64v14', K.noir, 4) + L('M10 80h72q10 0 12-12', K.gris2, 5);
  G.crosse = L('M70 8 40 76q-4 8-14 8H14', K.bois2, 9) + L('M70 8 40 76q-4 8-14 8H14', K.bois, 4) + O(74, 84, 14, 6, K.noir);
  G.pierre = O(50, 66, 36, 20, K.gris) + O(50, 60, 36, 18, K.gris) + O(50, 56, 22, 9, K.rouge) + L('M38 54V36q0-8 8-8h22', K.rouge2, 7);
  G.surf = '<g transform="rotate(-28 50 50)">' + R(8, 36, 84, 28, K.violet, 14) + R(30, 40, 8, 20, K.noir, 2, T) + R(62, 40, 8, 20, K.noir, 2, T) + '</g>';
  G.judo = P('M30 16h40l20 22-12 12-8-8v44H30V42l-8 8-12-12z', K.blanc) + L('M40 16l10 18 10-18', K.noir, 3) + R(30, 56, 40, 9, K.noir, 2) + L('M46 64l-6 16M54 64l6 16', K.noir, 6);
  G.epee = L('M18 82 80 16', K.gris2, 5) + P('M14 74q12-4 18 6q-8 10-18 8z', K.jaune) + C(82, 14, 3, K.rouge);
  G.arc = L('M30 10Q78 50 30 90', K.bois2, 6) + L('M30 10V90', K.gris2, 2) + L('M18 50h68', K.noir, 3) + P('M86 50 74 43v14z', K.rouge) + L('M18 44l8 6-8 6', K.bleu, 3);
  G.voilier = P('M10 70h80l-12 18H22z', K.rouge) + L('M50 70V10', K.bois2, 4) + P('M54 14v48h30z', K.blanc) + P('M46 22v40H22z', K.jaune);
  G.ruban = L('M14 86 34 52', K.bois2, 5) + L('M34 52c30-30 40 10 20 12s-10-34 16-36s20 30 4 34', K.rose, 6);
  G.haltere = R(28, 46, 44, 8, K.gris2, 3) + R(12, 26, 10, 48, K.noir, 3) + R(22, 32, 8, 36, K.bleu, 3) + R(78, 26, 10, 48, K.noir, 3) + R(70, 32, 8, 36, K.bleu, 3);
  G.haie = R(14, 20, 72, 16, K.blanc, 2) + R(14, 20, 16, 16, K.rouge, 2) + R(42, 20, 16, 16, K.rouge, 2) + R(70, 20, 16, 16, K.rouge, 2) + L('M20 36v52M80 36v52M10 88h22M68 88h22', K.gris2, 5);
  G.gourde = R(30, 34, 40, 56, K.turquoise, 10) + R(38, 22, 24, 14, K.blanc, 3) + R(44, 10, 12, 14, K.bleu2, 4) + L('M38 52q12 8 24 0M38 66q12 8 24 0', K.blanc, 3);
  G.baskets = P('M10 70V44h22l8 10 34 8q16 4 16 14v6H10z', K.rouge) + R(8, 76, 84, 10, K.blanc, 5) + L('M40 52l-6 8M50 55l-6 9M60 58l-5 8', K.blanc, 3) + P('M14 48h14v10H14z', K.jaune, T);
  G.bottes = P('M32 10h28v52l26 8q6 3 6 12v6H32z', K.jaune) + R(28, 82, 68, 8, K.jaune2, 4) + R(30, 8, 32, 10, K.jaune2, 4);
  G.chaussons = P('M12 66q0-22 26-22h14l28 14q10 5 10 14v6H12z', K.violet) + C(46, 46, 10, K.rose) + C(42, 43, 1.8, K.noir, T) + C(50, 43, 1.8, K.noir, T) + R(10, 76, 82, 8, K.blanc, 4);
  G.serviette = R(18, 16, 64, 70, K.ciel, 6) + R(18, 28, 64, 10, K.bleu, 0) + R(18, 64, 64, 10, K.bleu, 0) + L('M24 86v6M34 86v6M44 86v6M54 86v6M64 86v6M74 86v6', K.bleu2, 3);
  G.tenue = P('M30 8h40l18 14-10 12-8-6v24H30V28l-8 6-10-12z', K.rouge) + L('M40 8q10 10 20 0', K.noir, 3) + P('M30 60h40l4 32H54l-4-16-4 16H26z', K.bleu) + L('M30 68h40', K.blanc, 3);
  G.manteau = P('M28 10h44l20 26-12 10-6-8v50H26V38l-6 8-12-10z', K.violet) + L('M50 12v76', K.noir, 3) + C(56, 34, 2.5, K.jaune) + C(56, 52, 2.5, K.jaune) + C(56, 70, 2.5, K.jaune) + P('M34 10q16 14 32 0l4 8q-20 14-40 0z', K.creme);
  G.gateau = R(16, 52, 68, 34, K.rose, 6) + P('M16 58q8 10 17 0t17 0t17 0t17 0V52H16z', K.blanc) + L('M34 52V34M50 52V30M66 52V34', K.bleu, 4) + P('M34 22q5 6 0 10q-5-4 0-10zM50 18q5 6 0 10q-5-4 0-10zM66 22q5 6 0 10q-5-4 0-10z', K.jaune, S(K.orange, 2));
  G.robot = R(24, 36, 52, 44, K.gris, 8) + R(32, 12, 36, 26, K.bleu, 6) + C(42, 24, 4, K.jaune) + C(58, 24, 4, K.jaune) + L('M50 12V4M14 46v22M86 46v22M38 80v12M62 80v12', K.noir, 5) + R(36, 48, 28, 14, K.rouge, 3);
  G.sac = L('M32 36q0-22 18-22t18 22', K.noir, 6) + R(10, 34, 80, 50, K.bleu, 14) + R(10, 52, 80, 8, K.jaune, 0) + R(40, 44, 20, 24, K.blanc, 4);
  G.sifflet = P('M10 34h46v12a22 22 0 1 1-22 22V46H10z', K.jaune) + C(56, 68, 8, K.blanc) + L('M70 20l8-10M80 30l12-6M84 44h10', K.noir, 3);
  G.chrono = R(44, 6, 12, 12, K.gris2, 3) + L('M74 22l8-8', K.noir, 5) + C(50, 56, 36, K.blanc) + C(50, 56, 36, 'none', S(K.bleu, 6)) + L('M50 56V32M50 56l14 10', K.rouge, 4) + C(50, 56, 4, K.noir, T) + L('M50 24v5M50 83v5M18 56h5M77 56h5', K.noir, 3);
  function medaille(coul, n) { return P('M30 6h16l8 30H42zM54 6h16L58 36H46z', K.bleu) + C(50, 62, 28, coul) + C(50, 62, 20, 'none', S('rgba(0,0,0,.18)', 3)) + txt(50, 72, 28, n, 'rgba(46,42,59,.75)'); }
  G.or = medaille(K.or, '1'); G.argent = medaille(K.argent, '2'); G.bronze = medaille(K.bronze, '3');
  G.coupe = P('M28 12h44v20q0 24-22 24T28 32z', K.or) + L('M28 20H14q0 20 18 22M72 20h14q0 20-18 22', K.noir, 4) + R(44, 56, 12, 16, K.jaune2, 2) + R(30, 72, 40, 14, K.bois2, 4) + P('M50 20l3.500 7 8 1-6 5.500 1.500 8-7-4-7 4 1.500-8-6-5.500 8-1z', K.blanc, T);
  G.temoin = R(14, 40, 72, 20, K.jaune, 10, ' transform="rotate(-25 50 50)"') + L('M34 46l10 14M54 38l10 14', K.rouge, 5);
  G.podium = R(36, 30, 28, 58, K.or, 3) + R(8, 50, 28, 38, K.argent, 3) + R(64, 62, 28, 26, K.bronze, 3) + txt(50, 58, 22, '1') + txt(22, 76, 20, '2') + txt(78, 84, 18, '3');
  G.torche = P('M40 52h20l-6 40h-8z', K.bois) + R(34, 44, 32, 10, K.jaune, 4) + P('M50 6C58 20 68 26 66 38C65 46 58 48 50 48C42 48 35 45 34 38C33 30 40 26 42 18C46 24 48 16 50 6Z', K.orange) + P('M50 26c4 6 8 10 7 15q-2 5-7 5t-7-5c-1-5 4-8 7-15z', K.jaune, T);
  G.cible = C(50, 50, 40, K.blanc) + C(50, 50, 30, K.rouge) + C(50, 50, 20, K.blanc) + C(50, 50, 10, K.rouge);
  G.plot = P('M40 14h20l18 62H22z', K.orange) + P('M36 34h28l5 16H31z', K.blanc, T) + R(10, 76, 80, 12, K.orange, 4);
  G.fauteuil = C(56, 62, 26, 'none', S(K.noir, 5)) + L('M56 36v52M30 62h52M38 44l36 36M74 44 38 80', K.gris2, 2) + C(56, 62, 5, K.rouge) + L('M56 62 26 78H10', K.bleu, 5) + C(10, 82, 7, 'none', S(K.noir, 4)) + P('M40 30h26l6 22H46z', K.bleu) + L('M44 30V16', K.noir, 4);
  G.lame = R(40, 6, 20, 34, K.gris, 6) + L('M50 40q4 26-14 34q-10 5-18 14h36', K.noir, 9) + L('M50 40q4 26-14 34q-10 5-18 14h36', K.gris2, 4);
  G.ballonGrelots = C(50, 52, 34, K.bleu) + L('M16 52h68M50 18v68', K.blanc, 3) + C(36, 38, 5, K.jaune) + C(64, 66, 5, K.jaune) + L('M84 20q8 8 4 20M10 84q-6-10 0-20', K.noir, 3);
  G.bandeau = P('M8 40q42-16 84 0v20q-42 16-84 0z', K.noir) + L('M22 48q28-8 56 0', K.gris2, 3);
  G.coeur = P('M50 86C20 62 10 46 14 32C18 16 40 14 50 30C60 14 82 16 86 32C90 46 80 62 50 86Z', K.rouge) + L('M26 34q2-10 12-10', K.blanc, 4);
  G.poumons = L('M50 8v30', K.gris2, 6) + P('M46 34q-4-2-14 8q-18 20-18 38q0 10 10 10q22 0 22-22z', K.rose) + P('M54 34q4-2 14 8q18 20 18 38q0 10-10 10q-22 0-22-22z', K.rose) + L('M50 38l-12 14M50 38l12 14', K.gris2, 4);
  G.muscle = P('M14 78q-2-22 16-32l8-26q4-12 16-8t6 16l-6 20q30-6 34 20q2 18-14 20H22q-8 0-8-10z', '#f6c9a0') + L('M44 50q18-6 26 8', K.noir, 3);
  G.sueur = P('M50 10C64 34 76 48 76 64A26 26 0 0 1 24 64C24 48 36 34 50 10Z', K.ciel) + L('M36 62q0 12 12 16', K.blanc, 4);
  G.eau = P('M26 14h48l-6 74H32z', K.blanc) + P('M29 38h42l-4 48H33z', K.bleu, T + ' opacity=".75"') + L('M36 48v24', K.blanc, 3);
  G.soda = R(30, 18, 40, 72, K.rouge, 8) + R(34, 10, 32, 10, K.gris, 3) + P('M30 44q20-12 40 0v20q-20 12-40 0z', K.blanc, T) + L('M56 10l8-8', K.noir, 3);
  G.lit = R(8, 50, 84, 28, K.bleu, 6) + R(8, 30, 12, 60, K.bois, 3) + R(84, 44, 8, 46, K.bois, 3) + R(22, 40, 26, 14, K.blanc, 6) + L('M60 22h10l-10 10h10M76 10h8l-8 8h8', K.violet, 3);
  G.soleil = C(50, 50, 22, K.jaune) + L('M50 8v12M50 80v12M8 50h12M80 50h12M20 20l9 9M71 71l9 9M80 20l-9 9M29 71l-9 9', K.jaune2, 5);
  G.flocon = L('M50 8v84M14 29l72 42M86 29 14 71M50 22l-9-9M50 22l9-9M50 78l-9 9M50 78l9 9M26 36l-12 3M26 36l-3-12M74 64l12-3M74 64l3 12M74 36l12 3M74 36l3-12M26 64l-12-3M26 64l-3 12', K.bleu, 5);
  G.main = P('M8 44h20l14-8h16l18 12h16v26H74l-18 10q-8 4-14-2L28 70H8z', '#f6c9a0') + L('M42 36 30 50q-3 6 4 8l14-10M58 48l12 12M50 54l12 12M42 60l10 10', K.noir, 3) + R(4, 40, 10, 34, K.bleu, 3) + R(86, 44, 10, 34, K.rouge, 3);
  G.oui = C(50, 50, 38, K.vert) + L('M30 52l14 14 28-30', K.blanc, 9);
  G.non = C(50, 50, 38, K.rouge) + L('M34 34l32 32M66 34 34 66', K.blanc, 9);
  G.feuVert = R(28, 8, 44, 84, K.noir, 12) + C(50, 32, 14, '#5b5566') + C(50, 68, 14, K.vert);
  G.feuRouge = R(28, 8, 44, 84, K.noir, 12) + C(50, 32, 14, K.rouge) + C(50, 68, 14, '#5b5566');
  // les anneaux du jeu : cinq anneaux en ronde, aux couleurs du stade (ce n'est pas l'emblème officiel)
  var RONDE = [[50, 22, K.orange], [77, 42, K.turquoise], [67, 74, K.violet], [33, 74, K.rose], [23, 42, K.vert]];
  G.anneaux = RONDE.map(function (a) { return C(a[0], a[1], 17, 'none', S(K.noir, 9)) + C(a[0], a[1], 17, 'none', S(a[2], 5)); }).join('');
  // les gestes de l'échauffement
  G.gSaut = ici(22, 6, 0.56, tete('grenouille', 'joie')) + L('M26 70q24 22 48 0', K.vert2, 5) + L('M50 96V80M40 88l10-10 10 10', K.noir, 4);
  G.gAiles = C(50, 46, 18, K.jaune) + P('M66 46l14 5-14 5z', K.orange) + C(55, 41, 2.5, K.noir, T) + P('M34 42Q10 20 6 44Q14 58 34 54Z', K.jaune) + P('M40 62q10 18 26 4z', K.jaune) + L('M8 20q8-8 16 0M76 20q8-8 16 0', K.noir, 3) + L('M44 68v14M56 68v14', K.orange, 4);
  G.gChat = P('M14 70Q20 30 50 44Q74 22 86 44Q92 62 80 70V84H70V70H30V84H20z', K.orange) + P('M76 32l4-14 8 12z', K.orange) + P('M88 36l8-10 0 14z', K.orange) + C(82, 44, 2, K.noir, T) + L('M14 70Q2 60 8 44', K.orange, 6) + L('M34 30q16-12 32 0', K.noir, 3);
  G.gOurs = ici(26, 0, 0.48, tete('ours', '')) + R(34, 44, 32, 34, ANIMAUX.ours.coul, 12) + L('M38 78v14M62 78v14', K.noir, 7) + L('M34 52 16 40M66 52l18-12', K.noir, 7) + L('M8 34q4-8 12-6M92 34q-4-8-12-6', K.noir, 3);

  /* ───────── les vues : de petites scènes, chacune avec son cadre ───────── */
  function piste(w, y, h, k) { var s = R(0, y, w, h, K.piste, 6), i; for (i = 1; i < k; i++) s += R(0, y + h * i / k - 0.75, w, 1.5, K.blanc, 0, T); return s; }
  function damier(x, y, h) { var s = R(x, y, 8, h, K.blanc, 0, T), i; for (i = 0; i < h / 4; i++) s += R(x + (i % 2) * 4, y + i * 4, 4, 4, K.noir, 0, T); return s; }
  function vent(x, y, k) { var s = '', i; for (i = 0; i < k; i++) s += L('M' + (x - 6 - i * 7) + ' ' + (y - 6 + i * 6) + 'h-' + (9 - i * 2), K.blanc, 2.5); return s; }
  var VUES = {
    // trois couloirs, une ligne d'arrivée : couloirs = les animaux de haut en bas, ordre = du premier au dernier
    arrivee: function (v) {
      var ou = [163, 112, 58], s = X.piste({ mur: 10, a: 77, b: 113, n: 4, arrivee: 170 }), t = X.bords(77, 113, 4);
      v.couloirs.forEach(function (a, i) { var r = v.ordre.indexOf(a), y = t[i + 1] + (t[i + 2] - t[i + 1]) * 0.7, k = [0.27, 0.31, 0.36][i]; s += X.ombre(ou[r], y, 36 * k) + vent(ou[r] - 14, y - 70 * k, 3 - r) + ici(ou[r] - 50 * k, y - 135 * k, k, athlete(a, { h: r === 0 ? 'joie' : '' })); });
      return svg(s, '0 0 200 120');
    },
    // deux coureurs qui passent, l'un vite, l'autre lentement
    course: function (v) {
      var s = X.piste({ mur: 24, a: 74, b: 97, n: 4 });
      [v.a, v.b].forEach(function (a, i) { var vite = v.vite === a; s += '<g class="coureur" style="--d:' + (vite ? 1.5 : 5.5) + 's;--x:' + (vite ? 130 : 30) + 'px">' + X.ombre(27, 49 + i * 40, 13) + (vite ? vent(14, 26 + i * 40, 3) : '') + ici(10, 3 + i * 40, 0.34, athlete(a, {})) + '</g>'; });
      return svg(X.ecran(s, 100), '0 0 200 100', ' class="defile"');
    },
    // le ballon et la ligne de touche (foot), ou la balle et la ligne (tennis). ou : 'dedans', 'sur', 'dehors'
    ligne: function (v) {
      var tennis = v.sport === 'tennis', r = tennis ? 9 : 14, x = v.ou === 'dedans' ? 78 : v.ou === 'sur' ? 131 + (tennis ? 6 : 8) : 131 + r + 16;
      var s = R(0, 6, 200, 108, tennis ? '#4f96cf' : K.herbe, 0, T) + (tennis ? R(134, 6, 66, 108, K.vert2, 0, T) + X.grains(0, 6, 126, 108, '#7fb9e4', 60) : X.tontes(-6, 22, '#fff', '#1f6b2c')) + R(128, 6, 6, 108, K.blanc, 0, T) +
        txt(60, 104, 10, 'TERRAIN', '#fff', ' style="paint-order:stroke;stroke:#24513a;stroke-width:2.5px"') + txt(166, 104, 10, 'DEHORS', '#fff', ' style="paint-order:stroke;stroke:#24513a;stroke-width:2.5px"') + C(x + 1.5, 61.5, r, 'rgba(20,40,30,.22)', T);
      s += tennis ? ici(x - r, 60 - r, r / 50, G.balleTennis) : ici(x - r, 60 - r, r / 50, G.ballonFoot);
      return svg(X.ecran(s), '0 0 200 120');
    },
    // le panier de basket : le ballon passe dedans, ou rebondit à côté
    panier: function (v) {
      var s = R(0, 6, 200, 108, '#cfe6f2', 0, T) + R(0, 78, 200, 14, '#7fb0cf', 0, T) + R(0, 91, 200, 25, '#dfa765', 0, T) + L('M0 91H200', '#a86f3c', 1.6) + L('M0 98H200M0 106H200', '#c98f4f', 0.8) + X.ombre(146, 107, 16) + R(142, 78, 6, 28, K.gris2, 0) + R(134, 104, 24, 5, '#5b6684', 2) + R(140, 14, 10, 66, K.blanc, 2) + L('M145 34V56', K.rouge, 2.5) + R(126, 58, 14, 4, K.rouge, 0);
      var filet = L('M84 60l6 30h24l6-30M92 60l3 30M102 60v30M112 60l-3 30M87 74h30', K.blanc, 2);
      if (v.dedans) s += O(102, 60, 22, 6, 'none', S(K.rouge, 4)) + ici(88, 62, 0.28, G.ballonBasket) + filet + L('M102 18v18M96 30l6 7 6-7', K.noir, 3);
      else s += O(102, 60, 22, 6, 'none', S(K.rouge, 4)) + filet + ici(44, 24, 0.28, G.ballonBasket) + L('M78 50q-8-2-12-10M52 20l-8-8M40 26l-12-2', K.noir, 3);
      return svg(X.ecran(s), '0 0 200 120');
    },
    // le terrain de basket vu d'en haut : le tireur est avant ou après la grande ligne courbe
    tir: function (v) {
      var s = X.parquet() + P('M200 17H172A61 43 0 0 0 172 103H200', '#d9824a', S(K.blanc, 3) + ' fill-opacity=".75"') + R(158, 44, 44, 32, '#c8603a', 0, S(K.blanc, 2)) + R(184, 46, 4, 28, K.blanc, 0) + C(176, 60, 7, 'none', S(K.rouge, 3));
      var x = v.loin ? 70 : 132;
      s += C(x, 60, 15, 'rgba(60,30,10,.22)', T) + ici(x - 14, 44, 0.28, tete(v.qui || 'renard', '')) + L('M' + (x + 18) + ' 46Q' + (x + 176) / 2 + ' ' + (v.loin ? 18 : 28) + ' 173 53', K.noir, 2.5 + '" stroke-dasharray="5 5') + ici(x + 9, 39, 0.12, G.ballonBasket);
      return svg(X.ecran(s), '0 0 200 120');
    },
    // la planche d'appel du saut en longueur, vue d'en haut : le pied est avant la limite, ou il mord dessus
    planche: function (v) {
      var x = v.mord ? 116 : 96;
      var s = R(0, 6, 200, 108, K.herbe, 0, T) + R(0, 16, 200, 88, K.piste, 0) + X.grains(0, 18, 108, 84, '#f0a07c', 70) + R(146, 16, 54, 88, K.sable, 0) + X.grains(150, 18, 46, 84, '#c79f55', 50) + R(110, 16, 26, 88, K.blanc, 0) + R(136, 16, 10, 88, K.rouge, 0) + '<g transform="translate(3 4)" opacity=".25">' + P('M' + (x - 22) + ' 50q0-12 14-12h14q22 2 22 12t-22 12h-14q-14 0-14-12z', K.noir, T) + '</g>' +
        P('M' + (x - 22) + ' 50q0-12 14-12h14q22 2 22 12t-22 12h-14q-14 0-14-12z', K.bleu) + R(x - 16, 44, 14, 12, K.blanc, 4, T) + L('M' + (x + 2) + ' 45v10M' + (x + 8) + ' 45v10M' + (x + 14) + ' 46v8', K.blanc, 2.5) + txt(172, 98, 10, 'SABLE', '#7a5a1a');
      return svg(X.ecran(s), '0 0 200 120');
    },
    // le départ : le feu est rouge ou vert, le coureur est encore dans ses marques ou déjà parti
    depart: function (v) {
      var s = X.piste({ mur: 38, a: 92, b: 113, n: 4, depart: 60, chiffres: 152 }) + X.starter(D, 128, 51, 0.27).replace('class="drapeau" id="drapeau"', 'class="drapeau' + (v.feu === 'vert' ? ' leve' : '') + '"') + X.feu(150, 6, 40, 26, 50) + C(162, 19, 8, v.feu === 'rouge' ? K.rouge : '#5b5566') + C(178, 19, 8, v.feu === 'vert' ? K.vert : '#5b5566');
      s += X.blocs(20, 103) + X.ombre(v.parti ? 113 : 34, 103, 14) + (v.parti ? vent(94, 78, 3) + ici(94, 53, 0.37, athlete(v.qui || 'lapin', {})) : ici(15, 53, 0.37, athlete(v.qui || 'lapin', {})));
      return svg(s, '0 0 200 120');
    },
    // le bac à sable et la règle : la marque est à v.val mètres
    regle: function (v) {
      var x = function (m) { return 22 + (m - v.min) / (v.max - v.min) * 176; }, s = X.monde(-6) + X.ombre(110, 106, 112) + R(4, 6, 212, 52, K.bois, 3) + R(9, 10, 202, 44, K.sable, 2, S(K.bois2, 1.5)) + L('M14 18h192M14 25h192M14 32h192M14 39h192M14 46h192', '#e3c077', 1.2) + X.grains(12, 12, 196, 40, '#c79f55', 60) + O(x(v.val), 50, 7, 2.6, '#c79f55', T) + R(4, 64, 212, 40, '#ffe7a3', 5), i, m;
      for (i = 0; i <= Math.round((v.max - v.min) * 10); i++) {
        m = v.min + i / 10;
        s += R(x(m) - (i % 10 ? 0.6 : 1), 64, i % 10 ? 1.2 : 2, i % 10 === 0 ? 15 : i % 5 === 0 ? 11 : 7, K.noir, 0, T);
        if (i % 10 === 0) s += txt(x(m), 96, 12, Math.round(m) + ' m');
      }
      s += L('M' + x(v.val) + ' 14V66', K.rouge, 2.5) + P('M' + x(v.val) + ' 12h20l-6 8 6 8h-20z', K.rouge) + ici(x(v.val) - 34, 26, 0.28, tete(v.qui || 'lapin', ''));
      return svg(s, '0 0 220 110');
    },
    // des fiches : un animal et sa marque (un temps, une longueur)
    fiches: function (v) {
      var n = v.qui.length, w = 200 / n, s = '';
      v.qui.forEach(function (a, i) { var cx = w * i + w / 2; s += R(cx - 28, 6, 56, 88, K.blanc, 6) + R(cx - 26.5, 7.5, 53, 7, ANIMAUX[a].maillot, 3, T) + [[-22, 11], [22, 11], [-22, 89], [22, 89]].map(function (q) { return C(cx + q[0], q[1], 1.9, K.gris2, S(K.noir, 1)); }).join('') + ici(cx - 20, 10, 0.4, tete(a, '')) + R(cx - 24, 56, 48, 22, K.creme, 6, S(K.noir, 2)) + txt(cx, 72, v.val[i].length > 6 ? 11 : 13, v.val[i]) + txt(cx, 90, 8, ANIMAUX[a].nom, K.gris2); });
      return svg(s, '0 0 200 100');
    },
    // un graphique en barres : une ligne toutes les « pas », dix demi-pas en tout ; sous chaque barre, l'équipe
    barres: function (v) {
      var s = R(1, 1, 198, 118, K.blanc, 6), k, y = function (x) { return 94 - x / (v.pas * 5) * 80; };
      for (k = 0; k <= 5; k++) s += L('M24 ' + y(k * v.pas) + 'H194', k ? '#c3d3e2' : K.noir, k ? 1 : 2) + txt(13, y(k * v.pas) + 3, 9, String(k * v.pas));
      v.val.forEach(function (x, i) { var cx = 46 + i * 42; s += R(cx - 11, y(x), 22, 94 - y(x), [K.rouge, K.bleu, K.vert, K.jaune][i], 2, S(K.noir, 1.8)) + ici(cx - 11, 96, 0.22, tete(v.qui[i], '')); });
      return svg(s, '0 0 200 120');
    },
    // les battements du cœur, minute par minute : une ligne tous les 20
    courbe: function (v) {
      var s = R(1, 1, 198, 118, K.blanc, 6), k, x = function (i) { return 32 + i * 26; }, y = function (b) { return 100 - (b - 60) / 180 * 88; };
      for (k = 60; k <= 240; k += 20) s += L('M26 ' + y(k) + 'H194', k > 60 ? '#c3d3e2' : K.noir, k > 60 ? 0.8 : 2) + txt(14, y(k) + 2.8, 8, String(k));
      v.y.forEach(function (b, i) { s += L('M' + x(i) + ' ' + y(b) + 'V100', '#e2b7b7', 0.8) + txt(x(i), 110, 9, String(i)); });
      s += L('M' + v.y.map(function (b, i) { return x(i) + ' ' + y(b); }).join('L'), K.rouge, 3) + v.y.map(function (b, i) { return C(x(i), y(b), 3.2, K.jaune, S(K.noir, 1.6)); }).join('') + txt(178, 117, 7, 'minutes', K.gris2);
      return svg(s, '0 0 200 120');
    },
    // le coureur aveugle et son guide, reliés par un lien
    guide: function () {
      var s = X.piste({ mur: 40, a: 78, b: 102, n: 4 }) + X.ombre(71, 90, 22) + X.ombre(135, 90, 22) + ici(40, 6, 0.62, athlete('ours')) + ici(104, 6, 0.62, athlete('renard')) + R(54, 22, 34, 9, K.noir, 3) + L('M96 62q6 8 12 0', K.jaune, 5);
      return svg(s, '0 0 200 120');
    },
    image: function (v) { return svg(G[v.img]); }
  };
  function vue(v) { return VUES[v.s](v); }

  /* ───────── le parcours de motricité : un obstacle et des chemins à choisir ───────── */
  var CHEMINS = {
    haie: { dessus: ['M38 92Q100 -22 162 92', 100, 30], dessous: ['M38 96H162', 100, 82], autour: ['M38 104Q100 150 162 104', 100, 124] },
    pont: { dessus: ['M22 92Q40 30 100 24Q160 30 178 92', 100, 14], dessous: ['M22 100H178', 100, 86] },
    plot: { autour: ['M100 128Q30 120 44 66Q60 14 100 20Q146 26 152 70', 46, 62], dessus: ['M100 128V20', 100, 96] },
    plots: { entre: ['M100 128V14', 100, 44], autour: ['M100 128Q-14 110 16 50Q30 20 60 14', 20, 66] }
  };
  function parcours(sc, choisi) {
    var ch = CHEMINS[sc], s = X.monde(sc === 'plot' || sc === 'plots' ? 2 : 76), noms = Object.keys(ch), COUL = [K.bleu2, K.violet, K.rouge2];
    function trace(k, i) { var on = choisi === k; return P(ch[k][0], 'none', S('#fffef6', on ? 10 : 6.5) + ' opacity=".85"') + P(ch[k][0], 'none', S(on ? K.jaune : COUL[i], on ? 6 : 3.5) + (on ? '' : ' stroke-dasharray="2 9"') + ' class="chemin"'); }
    var derriere = '', devant = '';
    noms.forEach(function (k, i) { if (k === 'autour' && sc === 'haie') devant += trace(k, i); else derriere += trace(k, i); });
    if (sc === 'haie') s += X.ombre(100, 99, 36) + derriere + L('M68 98h16M116 98h16', K.noir, 5) + R(72, 44, 56, 10, K.blanc, 2) + R(72, 44, 14, 10, K.rouge, 2) + R(100, 44, 14, 10, K.rouge, 2) + L('M76 54v44M124 54v44', K.gris2, 5) + devant;
    if (sc === 'pont') s += X.ombre(100, 101, 78) + P('M36 100V60Q100 10 164 60V100H140V74Q100 44 60 74V100Z', K.bois) + L('M40 63Q100 17 160 63', '#f1cd9b', 3) + L('M48 58v11M60 51v11M72 46v11M86 42v10M100 41v10M114 42v10M128 46v11M140 51v11M152 58v11M38 80h20M142 80h20', K.bois2, 2.4) + derriere;
    if (sc === 'plot') s += X.ombre(100, 83, 20) + derriere + ici(78, 44, 0.44, G.plot);
    if (sc === 'plots') s += X.ombre(65, 63, 17) + X.ombre(135, 63, 17) + derriere + ici(46, 30, 0.38, G.plot) + ici(116, 30, 0.38, G.plot);
    var bx = sc === 'plot' || sc === 'plots' ? 100 : sc === 'pont' ? 14 : 30, by = sc === 'plot' || sc === 'plots' ? 122 : 86;
    s += X.ombre(bx, by + 15, 9) + ici(bx - 13, by - 22, 0.26, bondi(choisi ? 'joie' : ''));
    noms.forEach(function (k, i) {
      s += '<g role="button" tabindex="0" class="pastille" data-r="' + k + '" aria-label="' + k + '">' + C(ch[k][1], ch[k][2], 15, COUL[i], S(K.blanc, 3)) + P('M' + (ch[k][1] - 5) + ' ' + ch[k][2] + 'h9m-4-4 4 4-4 4', 'none', S(K.blanc, 3)) + '</g>';
    });
    return svg(s, '0 -6 200 148');
  }

  D = { X: X, K: K, G: G, ANIMAUX: ANIMAUX, VUES: VUES, CHEMINS: CHEMINS, COULEURS: [K.rouge, K.jaune, K.bleu, K.vert, K.violet, K.orange, K.turquoise],
    R: R, O: O, C: C, P: P, L: L, S: S, T: T, ici: ici, txt: txt, svg: svg, tete: tete, athlete: athlete, bondi: bondi, vue: vue, parcours: parcours, piste: piste, damier: damier,
    un: function (nom) { return ANIMAUX[nom] ? svg(tete(nom, '')) : svg(G[nom] || ''); } };
  if (typeof window !== 'undefined') window.Dessins = D;
  if (typeof module !== 'undefined' && module.exports) module.exports = D;
})();
