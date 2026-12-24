// La maison des grands : tous les dessins, en SVG, écrits à la main. Aucune image à télécharger.
// Chaque dessin tient dans un carré de 100 sur 100. La famille (Noé, Mila, Papa, Maman, Mamie, le chat Praline) a ses têtes ;
// Noé a un corps entier (100 sur 150) qu'on habille vêtement par vêtement. Les gestes (lacets, pliages) tiennent dans 120 sur 100.
(function () {
  'use strict';
  var K = { noir: '#3a2e39', rouge: '#ef6351', rouge2: '#c4432f', jaune: '#ffc94d', jaune2: '#e19c1c', orange: '#ff9a4a', bleu: '#4aa3df', bleu2: '#2d74ad', ciel: '#d3ecfa',
    vert: '#63bd77', vert2: '#3c8f52', gris: '#cdd3d9', gris2: '#8d97a3', blanc: '#ffffff', creme: '#fff4de', bois: '#dba86c', bois2: '#a9713f', rose: '#f8a9bd', violet: '#9c83d6',
    peau: '#f7cda6', peau2: '#c98f62', marine: '#35507f', turquoise: '#3bb8b0', turquoise2: '#23877f', marron: '#8a5a3a' };
  var T = ' stroke="none"';
  function R(x, y, w, h, f, rx, o) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + (rx || 0) + '" fill="' + f + '"' + (o || '') + '/>'; }
  function O(cx, cy, rx, ry, f, o) { return '<ellipse cx="' + cx + '" cy="' + cy + '" rx="' + rx + '" ry="' + ry + '" fill="' + f + '"' + (o || '') + '/>'; }
  function C(cx, cy, r, f, o) { return '<circle cx="' + cx + '" cy="' + cy + '" r="' + r + '" fill="' + f + '"' + (o || '') + '/>'; }
  function P(d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }
  function S(coul, w) { return ' stroke="' + coul + '" stroke-width="' + w + '"'; }
  function L(d, coul, w) { return P(d, 'none', S(coul || K.noir, w || 3)); }
  function ici(x, y, s, quoi) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')">' + quoi + '</g>'; }
  function txt(x, y, t, taille, coul) { return '<text x="' + x + '" y="' + y + '" font-size="' + taille + '" text-anchor="middle" font-weight="800" fill="' + (coul || K.noir) + '" stroke="none" font-family="\'Baloo 2\',system-ui,sans-serif">' + t + '</text>'; }
  function membre(d, coul, w) { return L(d, K.noir, w + 5) + L(d, coul, w); }      // un trait épais avec son contour
  var TRAIT = '<g stroke="' + K.noir + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round" fill="none">';
  function svg(dedans, vb, attr) { return '<svg viewBox="' + (vb || '0 0 100 100') + '" aria-hidden="true"' + (attr || '') + '>' + TRAIT + dedans + '</g></svg>'; }

  var G = {};

  /* ───────── la famille ───────── */
  var QUI = {
    noe: { nom: 'Noé', peau: K.peau, poil: '#8a5a3a', coiffe: 'court' },
    mila: { nom: 'Mila', peau: K.peau, poil: '#5b3a29', coiffe: 'couettes' },
    papa: { nom: 'Papa', peau: '#eebd92', poil: '#4a3530', coiffe: 'barbe' },
    maman: { nom: 'Maman', peau: K.peau, poil: '#b5562c', coiffe: 'long' },
    mamie: { nom: 'Mamie', peau: '#f5d2b3', poil: '#e3e5ea', coiffe: 'chignon' }
  };
  function visage(h) {
    var yeux = h === 'joie' ? L('M34 55Q39 49 44 55M56 55Q61 49 66 55', K.noir, 3.2) : C(39, 55, 3.6, K.noir, T) + C(61, 55, 3.6, K.noir, T);
    var bouche = h === 'joie' ? P('M39 65Q50 80 61 65Z', K.rouge2, S(K.noir, 2.6)) : h === 'oups' ? L('M43 72Q50 65 57 72', K.noir, 3) : L('M41 66Q50 74 59 66', K.noir, 3);
    return yeux + bouche + C(30, 65, 4.5, K.rose, T + ' opacity=".7"') + C(70, 65, 4.5, K.rose, T + ' opacity=".7"') + (h === 'oups' ? L('M33 46L43 49M67 46L57 49', K.noir, 2.6) : '');
  }
  function tete(qui, h) {
    if (qui === 'chat') return chatTete(h);
    var q = QUI[qui] || QUI.noe, s = '';
    if (q.coiffe === 'long') s += P('M16 58C10 14 90 14 84 58C86 78 80 90 72 92H28C20 90 14 78 16 58Z', q.poil);
    if (q.coiffe === 'couettes') s += C(15, 50, 11, q.poil) + C(85, 50, 11, q.poil) + C(22, 44, 4, K.rouge) + C(78, 44, 4, K.rouge);
    if (q.coiffe === 'chignon') s += C(50, 14, 12, q.poil);
    s += C(19, 58, 6, q.peau) + C(81, 58, 6, q.peau) + C(50, 56, 31, q.peau);
    if (q.coiffe === 'barbe') s += P('M21 62C24 92 76 92 79 62C70 74 62 70 50 70C38 70 30 74 21 62Z', q.poil);
    s += q.coiffe === 'long' ? P('M20 50C20 16 80 16 80 50C66 46 56 38 50 28C44 38 34 46 20 50Z', q.poil)
      : q.coiffe === 'couettes' ? P('M20 52C16 16 84 16 80 52C72 40 60 34 50 34C40 34 28 40 20 52Z', q.poil)
      : q.coiffe === 'chignon' ? P('M20 50C18 18 82 18 80 50C70 36 30 36 20 50Z', q.poil)
      : P('M20 52C14 18 86 14 80 52C76 40 66 34 56 36C46 30 30 36 20 52Z', q.poil);
    s += visage(h);
    if (q.coiffe === 'chignon') s += C(39, 55, 9, 'none', S(K.bleu2, 2.6)) + C(61, 55, 9, 'none', S(K.bleu2, 2.6)) + L('M48 55H52', K.bleu2, 2.6);
    return s;
  }
  function chatTete(h) {
    return P('M20 44L16 12L40 28Z', K.orange) + P('M80 44L84 12L60 28Z', K.orange) + P('M23 34L21 20L33 29Z', K.rose, T) + P('M77 34L79 20L67 29Z', K.rose, T) +
      O(50, 58, 34, 30, K.orange) + P('M42 30L50 42L58 30', 'none', S(K.rouge2, 3)) +
      (h === 'joie' ? L('M32 54Q38 48 44 54M56 54Q62 48 68 54', K.noir, 3.2) : O(38, 54, 4, 5.5, K.noir, T) + O(62, 54, 4, 5.5, K.noir, T)) +
      P('M46 63H54L50 68Z', K.rose) + L(h === 'oups' ? 'M43 76Q50 70 57 76' : 'M40 71Q45 77 50 70Q55 77 60 71', K.noir, 2.6) + L('M10 60L26 63M10 70L26 68M90 60L74 63M90 70L74 68', K.noir, 2);
  }
  ['noe', 'mila', 'papa', 'maman', 'mamie', 'chat'].forEach(function (q) { G[q] = tete(q, ''); });
  G.chatAssis = O(46, 68, 24, 22, K.orange) + P('M68 80C92 82 92 54 80 50', 'none', S(K.noir, 11)) + P('M68 80C92 82 92 54 80 50', 'none', S(K.orange, 6)) + ici(18, 2, 0.56, chatTete('')) + O(36, 90, 8, 5, K.creme) + O(56, 90, 8, 5, K.creme);

  /* ───────── les vêtements (dessins seuls) ───────── */
  function tshirt(c) { return P('M30 18L42 14Q50 23 58 14L70 18L90 36L78 50L70 42V86H30V42L22 50L10 36Z', c); }
  function pull(c, c2) { return P('M32 16L42 12Q50 21 58 12L68 16L93 68L80 75L68 46V88H32V46L20 75L7 68Z', c) + L('M32 80H68M12 62L24 68M88 62L76 68', c2 || K.noir, 3); }
  function pantalon(c) { return P('M28 10H72L78 90H56L50 42L44 90H22Z', c) + L('M28 20H72', K.noir, 2.5); }
  function short(c) { return P('M26 24H74L80 72H56L50 50L44 72H20Z', c) + L('M27 34H73', K.noir, 2.5); }
  function chaussette(c, motif, c2) {
    var s = P('M36 12H60V50L78 64C88 72 84 88 70 86C56 84 42 76 36 62Z', c);
    c2 = c2 || K.blanc;
    if (motif === 'raies') s += L('M36 30H60M36 42H60M40 58L58 52', c2, 4.5);
    if (motif === 'pois') s += C(44, 30, 4, c2, T) + C(54, 44, 4, c2, T) + C(46, 56, 4, c2, T) + C(64, 68, 4, c2, T) + C(72, 78, 3.5, c2, T);
    if (motif === 'etoile') s += P('M48 28L51 36L60 36L53 42L56 50L48 45L40 50L43 42L36 36L45 36Z', c2, T);
    if (motif === 'coeur') s += P('M48 48C40 40 38 30 44 28C47 27 48 30 48 31C48 30 49 27 52 28C58 30 56 40 48 48Z', c2, T);
    return s + R(33, 8, 30, 11, K.blanc, 4) + P('M70 86C78 87 86 80 84 72', 'none', S(K.noir, 2.5));
  }
  function manteau(c, c2) { return P('M30 14L42 10L50 20L58 10L70 14L93 64L80 71L72 50V92H28V50L20 71L7 64Z', c) + L('M50 20V92', K.noir, 2.5) + C(57, 40, 3, c2 || K.jaune, T) + C(57, 56, 3, c2 || K.jaune, T) + C(57, 72, 3, c2 || K.jaune, T); }
  function serviette(c, c2) { return R(18, 20, 64, 62, c, 7) + L('M18 34H82M18 68H82', c2 || K.blanc, 5); }
  function cahier(c, lettre) { return R(22, 12, 58, 76, c, 5) + R(22, 12, 10, 76, K.noir, 3, T + ' opacity=".25"') + R(40, 28, 32, 18, K.blanc, 3) + (lettre ? txt(56, 43, lettre, 15) : L('M45 37H67', K.gris2, 2.5)); }
  function livre(c) { return P('M14 24C28 18 40 20 50 28C60 20 72 18 86 24V78C72 72 60 74 50 82C40 74 28 72 14 78Z', K.blanc) + P('M14 24V78C28 72 40 74 50 82V28C40 20 28 18 14 24Z', c) + L('M50 28V82M60 38L78 34M60 50L78 46M60 62L78 58', K.noir, 2.5); }

  G.tshirt = tshirt(K.rouge); G.tshirtBlanc = tshirt(K.blanc); G.tshirtBleu = tshirt(K.bleu); G.tshirtVert = tshirt(K.vert); G.tshirtJaune = tshirt(K.jaune);
  G.pull = pull(K.vert, K.vert2); G.pullLaine = pull(K.creme, K.bois) + L('M44 30L50 38L56 30M44 44L50 52L56 44M44 58L50 66L56 58', K.bois, 2.5); G.pullRouge = pull(K.rouge, K.rouge2);
  G.pantalon = pantalon(K.bleu); G.jean = pantalon(K.marine) + L('M34 28Q40 34 46 28M54 28Q60 34 66 28', K.jaune, 2); G.pantalonNoir = pantalon('#5a5560');
  G.short = short(K.orange);
  G.slip = P('M20 30H80L74 54Q56 54 50 72Q44 54 26 54Z', K.blanc) + L('M21 38H79', K.bleu, 3);
  G.maillot = P('M20 28H80L78 70H56L50 52L44 70H22Z', K.bleu) + L('M24 40Q32 34 40 40T56 40T72 40', K.blanc, 3) + L('M44 30V36M56 30V36', K.blanc, 2.5);
  G.chaussettes = ici(-8, 4, 0.78, chaussette(K.blanc, 'raies', K.rouge)) + ici(26, 14, 0.78, chaussette(K.blanc, 'raies', K.rouge));
  G.chaussetteBlanche = chaussette(K.blanc, 'raies', K.gris);
  G.chaussettesNoires = ici(-8, 4, 0.78, chaussette('#5a5560')) + ici(26, 14, 0.78, chaussette('#5a5560'));
  G.chaussures = P('M10 70C10 56 20 50 30 50L44 38C50 52 66 56 80 58C90 60 92 68 92 76H10Z', K.rouge) + R(8, 74, 86, 11, K.blanc, 5.5) + L('M40 50L48 44M46 56L54 50M54 60L60 55', K.blanc, 3);
  G.bottes = P('M34 12H62V56L84 64C92 68 92 80 88 82H34Z', K.jaune) + R(30, 80, 62, 9, K.jaune2, 4) + L('M34 22H62', K.jaune2, 3);
  G.sandales = O(50, 68, 40, 14, K.bois) + P('M22 62C30 40 70 40 78 62', 'none', S(K.noir, 12)) + P('M22 62C30 40 70 40 78 62', 'none', S(K.rouge, 7)) + L('M50 46V58', K.rouge2, 3);
  G.chaussons = O(50, 66, 38, 18, K.violet) + P('M18 62C22 36 62 34 66 62Z', K.violet) + C(40, 46, 7, K.rose);
  G.manteau = manteau(K.bleu); G.impermeable = manteau(K.jaune, K.bleu2) + P('M36 14C36 -4 64 -4 64 14', K.jaune);
  G.bonnet = P('M20 64C20 22 80 22 80 64Z', K.rouge) + R(13, 58, 74, 18, K.blanc, 9) + C(50, 20, 10, K.blanc);
  G.echarpe = R(12, 26, 76, 18, K.vert, 9) + R(56, 34, 18, 52, K.vert, 5) + L('M60 86V94M65 86V94M70 86V94M22 35H40', K.vert2, 3);
  G.gants = P('M22 90V52C22 30 52 30 52 52V56C56 46 68 48 66 60L58 78V90Z', K.violet) + R(20, 80, 40, 12, K.rose, 5) + ici(30, 4, 0.55, P('M22 90V52C22 30 52 30 52 52V56C56 46 68 48 66 60L58 78V90Z', K.violet));
  G.chapeau = O(50, 66, 42, 13, K.jaune) + P('M26 64C26 26 74 26 74 64Z', K.jaune) + P('M26.5 58C40 64 60 64 73.5 58', 'none', S(K.rouge, 5));
  G.pyjama = ici(2, -4, 0.6, tshirt(K.violet)) + ici(36, 40, 0.6, pantalon(K.violet)) + P('M70 12A12 12 0 1 0 84 28A10 10 0 0 1 70 12Z', K.jaune);
  G.robe = P('M40 10L50 18L60 10L66 30L60 40L82 90H18L40 40L34 30Z', K.rose) + L('M40 40H60', K.rouge, 3) + C(50, 60, 3, K.blanc, T) + C(40, 74, 3, K.blanc, T) + C(62, 76, 3, K.blanc, T);
  G.serviette = serviette(K.bleu); G.servietteBlanche = serviette(K.blanc, K.gris); G.servietteBain = serviette(K.turquoise);
  G.drap = R(14, 52, 72, 18, K.blanc, 6) + R(18, 36, 64, 18, K.blanc, 6) + R(22, 20, 56, 18, K.blanc, 6);
  G.lunettesSoleil = R(12, 38, 32, 24, K.noir, 10) + R(56, 38, 32, 24, K.noir, 10) + L('M44 46Q50 40 56 46', K.noir, 4);
  // les chaussettes à remettre par deux : couleur + motif
  var CH = { rouge: K.rouge, bleu: K.bleu, vert: K.vert, jaune: K.jaune, violet: K.violet, rose: K.rose, gris: K.gris };
  Object.keys(CH).forEach(function (c) { ['uni', 'raies', 'pois', 'etoile', 'coeur'].forEach(function (m) { G['ch-' + c + '-' + m] = chaussette(CH[c], m); }); });
  // un grand et un petit du même vêtement (à qui est-ce ?)
  G.grandPull = pull(K.marine, K.bleu); G.petitPull = ici(22, 26, 0.56, pull(K.rouge, K.rouge2));
  G.grandPantalon = pantalon('#5a5560'); G.petitPantalon = ici(24, 30, 0.52, pantalon(K.bleu));
  G.grandeChaussette = chaussette(K.gris, 'raies', K.marine); G.petiteChaussette = ici(26, 32, 0.5, chaussette(K.jaune, 'pois', K.rouge));
  G.grandTshirt = tshirt(K.vert); G.petitTshirt = ici(22, 26, 0.56, tshirt(K.orange));

  /* ───────── Noé en entier, à habiller : porte = { tshirt: 1, pantalon: 1, ... } ───────── */
  function noe(porte, h) {
    porte = porte || {};
    var s = '', pe = K.peau, bg = 'M36 62L23 90', bd = 'M64 62L77 90';
    if (porte.impermeable) s += C(50, 30, 25, K.jaune);
    s += membre(bg, pe, 8) + membre(bd, pe, 8) + membre('M43 98V136', pe, 9) + membre('M57 98V136', pe, 9) + O(40, 140, 9, 5.5, pe) + O(60, 140, 9, 5.5, pe) + R(35, 52, 30, 50, pe, 9);
    if (porte.slip) s += R(35, 86, 30, 16, K.blanc, 6) + L('M36 91H64', K.bleu, 2);
    if (porte.maillot) s += R(35, 84, 30, 22, K.bleu, 6) + L('M38 92Q44 88 50 92T62 92', K.blanc, 2);
    if (porte.chaussettes) s += membre('M43 124V136', K.blanc, 9) + membre('M57 124V136', K.blanc, 9) + O(40, 140, 9, 5.5, K.blanc) + O(60, 140, 9, 5.5, K.blanc) + L('M39 126H47M53 126H61', K.rouge, 2);
    if (porte.tshirt) s += P('M35 53H65L75 66L68 73L65 69V92H35V69L32 73L25 66Z', K.rouge) + P('M44 53Q50 60 56 53', K.peau);
    if (porte.pantalon) s += membre('M43 100V131', K.bleu, 11) + membre('M57 100V131', K.bleu, 11) + R(34, 86, 32, 18, K.bleu, 5);
    if (porte.short) s += membre('M43 100V107', K.orange, 11) + membre('M57 100V107', K.orange, 11) + R(34, 86, 32, 18, K.orange, 5);
    if (porte.pull) s += membre('M37 62L24 88', K.vert, 9) + membre('M63 62L76 88', K.vert, 9) + R(33, 52, 34, 42, K.vert, 8) + L('M34 88H66', K.vert2, 2.5);
    if (porte.chaussures) s += O(39, 139, 11, 7, K.rouge) + O(61, 139, 11, 7, K.rouge) + L('M34 143H44M56 143H66', K.blanc, 2.5);
    if (porte.bottes) s += membre('M43 120V134', K.jaune, 12) + membre('M57 120V134', K.jaune, 12) + O(39, 139, 12, 7, K.jaune) + O(61, 139, 12, 7, K.jaune);
    if (porte.sandales) s += O(40, 142, 10, 4, K.bois) + O(60, 142, 10, 4, K.bois) + L('M34 138Q40 132 46 138M54 138Q60 132 66 138', K.rouge, 3.5);
    var m = porte.manteau ? K.bleu : porte.impermeable ? K.jaune : '';
    if (m) s += membre('M37 62L24 88', m, 10) + membre('M63 62L76 88', m, 10) + R(32, 51, 36, 54, m, 8) + L('M50 54V105', K.noir, 2) + C(55, 68, 2, K.noir, T) + C(55, 82, 2, K.noir, T) + C(55, 96, 2, K.noir, T);
    if (!porte.gants) s += C(23, 91, 5.5, pe) + C(77, 91, 5.5, pe); else s += C(23, 91, 7, K.violet) + C(77, 91, 7, K.violet);
    s += ici(22, 0, 0.56, tete('noe', h));
    if (porte.echarpe) s += R(34, 46, 32, 10, K.vert, 5) + R(54, 50, 10, 24, K.vert, 4);
    if (porte.bonnet) s += P('M32 24C32 2 68 2 68 24Z', K.rouge) + R(29, 20, 42, 9, K.blanc, 4.5) + C(50, 5, 5, K.blanc);
    if (porte.chapeau) s += O(50, 20, 27, 6, K.jaune) + P('M35 19C35 2 65 2 65 19Z', K.jaune) + L('M36 15Q50 19 64 15', K.rouge, 3);
    if (porte.lunettesSoleil) s += R(37, 26, 11, 8, K.noir, 3.5) + R(52, 26, 11, 8, K.noir, 3.5) + L('M48 29H52', K.noir, 2);
    return s;
  }

  /* ───────── le temps qu'il fait ───────── */
  var NUAGE = 'M24 62C10 62 8 44 22 42C22 26 44 22 50 34C60 24 80 32 76 46C90 46 90 62 78 62Z';
  G.soleil = C(50, 50, 22, K.jaune) + L('M50 10V20M50 80V90M10 50H20M80 50H90M22 22L29 29M71 71L78 78M22 78L29 71M71 29L78 22', K.jaune2, 5);
  G.pluie = P(NUAGE, K.gris) + L('M30 72L26 84M46 72L42 84M62 72L58 84M74 72L70 84', K.bleu, 4.5);
  G.neige = P(NUAGE, K.blanc) + C(28, 76, 4, K.blanc) + C(44, 86, 4, K.blanc) + C(58, 74, 4, K.blanc) + C(72, 86, 4, K.blanc);
  G.froid = C(34, 40, 20, K.jaune) + P('M38 76C26 76 26 60 38 58C38 46 58 44 62 54C72 46 88 54 84 64C94 66 92 76 84 76Z', K.blanc) + L('M14 86H86', K.bleu, 4);
  G.piscine = R(8, 40, 84, 44, K.bleu, 8) + L('M16 56Q26 48 36 56T56 56T76 56T84 56M16 70Q26 62 36 70T56 70T76 70T84 70', K.blanc, 3) + L('M24 46V20Q24 12 32 12M40 46V20Q40 12 48 12M24 26H40M24 36H40', K.gris2, 4);
  G.nuit = R(8, 8, 84, 84, K.marine, 14) + P('M56 22A24 24 0 1 0 78 58A20 20 0 0 1 56 22Z', K.jaune) + C(28, 30, 2.5, K.blanc, T) + C(24, 60, 2, K.blanc, T) + C(44, 74, 2.5, K.blanc, T);

  /* ───────── la table ───────── */
  G.assiette = C(50, 50, 40, K.blanc) + C(50, 50, 26, K.creme, S(K.gris, 2.5));
  G.fourchette = P('M42 8V34C42 42 46 44 46 48V88C46 94 54 94 54 88V48C54 44 58 42 58 34V8', K.gris) + L('M47.5 10V32M52.5 10V32', K.noir, 2.5);
  G.couteau = P('M46 54V88C46 94 54 94 54 88V54Z', K.bois) + P('M46 54V20C46 10 56 8 58 10V54Z', K.gris);
  G.cuillere = O(50, 24, 13, 17, K.gris) + P('M47 40V88C47 93 53 93 53 88V40Z', K.gris);
  G.verre = P('M28 14H72L66 86H34Z', K.ciel) + P('M31 42H69L66 84H34Z', K.bleu, T + ' opacity=".55"') + L('M28 14H72L66 86H34Z', K.noir, 3);
  G.servietteTable = P('M24 20H76V80H24Z', K.rouge) + P('M24 20L76 80', 'none', S(K.rouge2, 3)) + L('M34 20V80', K.blanc, 2.5);
  G.bol = P('M12 40H88C88 70 72 84 50 84C28 84 12 70 12 40Z', K.bleu) + O(50, 40, 38, 9, K.creme);
  G.carafe = P('M36 12H60L58 28C74 40 74 88 62 88H34C22 88 22 40 38 28Z', K.ciel) + P('M27 56C28 80 30 86 36 86H60C66 86 68 80 69 56Z', K.bleu, T + ' opacity=".55"') + P('M68 40C84 40 84 66 70 66', 'none', S(K.noir, 3));
  G.pain = P('M12 64C8 44 30 30 50 30C70 30 92 44 88 64C88 74 12 74 12 64Z', K.bois) + L('M32 40L38 54M48 37L54 52M64 40L70 54', K.bois2, 3.5);
  G.table = R(8, 34, 84, 14, K.bois, 5) + R(16, 48, 9, 40, K.bois2, 3) + R(75, 48, 9, 40, K.bois2, 3) + ici(30, 10, 0.26, C(50, 50, 40, K.blanc)) + ici(52, 8, 0.24, P('M28 14H72L66 86H34Z', K.ciel));

  /* ───────── la chambre ───────── */
  G.cubes = R(14, 50, 34, 34, K.rouge, 4) + R(52, 50, 34, 34, K.bleu, 4) + R(33, 16, 34, 34, K.jaune, 4) + txt(31, 75, 'A', 22, K.blanc) + txt(69, 75, 'B', 22, K.blanc) + txt(50, 41, 'C', 22, K.blanc);
  G.voiture = P('M8 66V52C8 46 14 44 22 44L32 28H66L78 44C90 46 92 52 92 66Z', K.rouge) + P('M36 34H50V44H30ZM56 34H63L70 44H56Z', K.ciel) + C(28, 68, 10, K.noir) + C(72, 68, 10, K.noir) + C(28, 68, 4, K.gris, T) + C(72, 68, 4, K.gris, T);
  G.ballon = C(50, 50, 36, K.jaune) + P('M14 50C30 38 70 38 86 50', 'none', S(K.rouge, 5)) + P('M50 14C38 30 38 70 50 86', 'none', S(K.bleu, 5));
  G.doudou = O(50, 66, 24, 24, K.bois) + C(50, 34, 20, K.bois) + C(32, 18, 9, K.bois) + C(68, 18, 9, K.bois) + O(50, 40, 9, 7, K.creme) + C(43, 30, 2.6, K.noir, T) + C(57, 30, 2.6, K.noir, T) + C(50, 38, 2.6, K.noir, T) + O(50, 70, 12, 13, K.creme) + O(24, 62, 7, 10, K.bois) + O(76, 62, 7, 10, K.bois);
  G.dino = P('M14 70C14 50 30 40 44 44C46 26 58 16 70 20C82 22 86 36 80 42H64C62 54 70 62 70 78H58V70H42V78H28V72C22 74 14 76 14 70Z', K.vert) + C(72, 29, 2.8, K.noir, T) + L('M30 46L34 38L38 45M44 40L48 30', K.vert2, 3);
  G.puzzle = P('M18 26H40C36 14 58 14 54 26H78V46C90 42 90 64 78 60V82H18Z', K.violet);
  G.livre = livre(K.rouge); G.livreBleu = livre(K.bleu); G.livreVert = livre(K.vert);
  G.crayon = P('M22 78L28 56L66 18L82 34L44 72Z', K.jaune) + P('M22 78L28 56L44 72Z', K.creme) + P('M22 78L24.500 69L31 75.500Z', K.noir, T) + L('M60 24L76 40', K.noir, 2.5);
  G.feutre = P('M30 84L22 76L62 24L78 36L38 88Z', K.bleu) + P('M62 24L70 12L84 22L78 36Z', K.bleu2);
  G.crayons = ici(-10, 6, 0.8, P('M22 78L28 56L66 18L82 34L44 72Z', K.rouge) + P('M22 78L28 56L44 72Z', K.creme)) + ici(20, 14, 0.8, P('M22 78L28 56L66 18L82 34L44 72Z', K.bleu) + P('M22 78L28 56L44 72Z', K.creme));
  G.poupee = C(50, 28, 17, K.peau) + P('M33 28C31 6 69 6 67 28C60 20 40 20 33 28Z', K.jaune2) + P('M38 46H62L74 88H26Z', K.rose) + C(44, 28, 2.4, K.noir, T) + C(56, 28, 2.4, K.noir, T) + L('M45 35Q50 39 55 35', K.noir, 2.4);
  G.caisse = P('M10 36H90L84 88H16Z', K.orange) + R(6, 26, 88, 14, K.jaune, 5) + ici(30, 46, 0.4, P('M50 8L61 36L92 38L68 58L76 88L50 71L24 88L32 58L8 38L39 36Z', K.blanc, T));
  G.bibli = R(12, 10, 76, 80, K.bois, 5) + R(18, 16, 64, 30, K.creme, 2) + R(18, 52, 64, 32, K.creme, 2) + R(22, 20, 9, 26, K.rouge, 1) + R(31, 24, 8, 22, K.bleu, 1) + R(39, 19, 9, 27, K.vert, 1) + R(24, 58, 10, 26, K.violet, 1) + R(34, 62, 8, 22, K.jaune, 1) + R(54, 56, 9, 28, K.rouge, 1);
  G.panier = P('M16 38H84L76 88H24Z', K.bois) + L('M21 54H79M24 70H76M36 40L40 86M50 40V86M64 40L60 86', K.bois2, 2.5) + R(10, 30, 80, 12, K.bois, 6);
  G.pot = P('M26 40H74L70 88H30Z', K.turquoise) + P('M34 40L30 14L42 40M48 40V10L56 40M60 40L70 16L68 40', K.jaune);
  G.lit = R(8, 50, 84, 26, K.bleu, 6) + R(8, 30, 12, 56, K.bois, 4) + R(80, 44, 12, 42, K.bois, 4) + R(22, 40, 26, 14, K.blanc, 6);
  G.commode = R(14, 12, 72, 78, K.bois, 6) + R(20, 18, 60, 20, K.creme, 3) + R(20, 42, 60, 20, K.creme, 3) + R(20, 66, 60, 20, K.creme, 3) + C(50, 28, 3, K.bois2) + C(50, 52, 3, K.bois2) + C(50, 76, 3, K.bois2);
  function tiroir(quoi) { return R(8, 26, 84, 54, K.bois, 6) + R(16, 34, 68, 38, K.creme, 4) + ici(31, 34, 0.38, quoi) + L('M40 26V18H60V26', K.bois2, 4); }
  G.tiroirTshirts = tiroir(tshirt(K.rouge)); G.tiroirPantalons = tiroir(pantalon(K.bleu)); G.tiroirChaussettes = tiroir(chaussette(K.vert, 'raies')); G.tiroirPulls = tiroir(pull(K.vert, K.vert2));

  /* ───────── la journée ───────── */
  G.reveil = C(50, 54, 30, K.blanc) + C(50, 54, 30, 'none', S(K.rouge, 6)) + L('M50 54V38M50 54L62 60', K.noir, 4) + P('M22 28C16 20 26 10 34 16Z', K.rouge) + P('M78 28C84 20 74 10 66 16Z', K.rouge) + L('M30 82L24 90M70 82L76 90', K.noir, 4);
  G.petitDej = ici(0, 14, 0.8, G.bol) + R(62, 30, 26, 36, K.jaune, 5) + L('M40 28C36 22 44 18 40 12M52 28C48 22 56 18 52 12', K.gris2, 2.5) + P('M10 86H90', 'none', S(K.bois2, 4));
  G.brosseDents = R(12, 56, 72, 12, K.turquoise, 6) + R(60, 40, 26, 18, K.blanc, 3) + L('M66 40V56M73 40V56M80 40V56', K.gris, 2) + P('M60 36C64 26 78 24 88 30C82 38 70 40 60 36Z', K.bleu);
  G.partir = R(22, 8, 56, 84, K.bois, 4) + R(30, 16, 40, 30, K.ciel, 3) + C(68, 54, 4, K.jaune) + L('M14 92H86', K.noir, 3);
  G.diner = ici(10, 14, 0.8, G.assiette) + ici(-22, 14, 0.8, G.fourchette) + ici(42, 14, 0.8, G.couteau) + O(50, 52, 12, 8, K.vert, T) + C(56, 58, 6, K.orange, T);
  G.histoire = ici(0, 6, 1, livre(K.violet)) + P('M70 6L73 14L81 14L75 19L77 27L70 22L63 27L65 19L59 14L67 14Z', K.jaune);
  G.dodo = R(6, 54, 88, 26, K.violet, 6) + R(6, 38, 12, 50, K.bois, 4) + R(82, 50, 12, 38, K.bois, 4) + R(20, 44, 26, 14, K.blanc, 6) + ici(20, 26, 0.3, tete('noe', 'joie')) + P('M70 8A14 14 0 1 0 88 26A12 12 0 0 1 70 8Z', K.jaune);
  G.bain = P('M8 46H92V58C92 76 80 84 66 84H34C20 84 8 76 8 58Z', K.blanc) + L('M20 84L16 92M80 84L84 92', K.noir, 4) + C(30, 38, 7, K.ciel) + C(44, 32, 9, K.ciel) + C(58, 38, 7, K.ciel) + L('M82 46V20Q82 12 74 12', K.gris2, 4);
  G.deshabille = ici(-2, 2, 0.6, tshirt(K.rouge)) + ici(40, 36, 0.6, pantalon(K.bleu)) + L('M14 80Q26 92 40 82', K.noir, 3) + P('M40 82L32 80L36 88Z', K.noir);
  G.seche = serviette(K.jaune, K.orange) + C(24, 14, 4, K.bleu, T) + C(80, 10, 3, K.bleu, T) + C(88, 50, 4, K.bleu, T);
  G.mains = P('M30 86V52C24 40 26 30 32 32L38 46V20C38 12 48 12 48 20V40V14C48 6 58 6 58 14V40V20C58 12 68 12 68 20V46V32C68 24 78 24 78 32V62C78 76 70 86 62 86Z', K.peau) + C(18, 22, 5, K.ciel) + C(84, 16, 4, K.ciel) + C(12, 44, 3.5, K.ciel);
  G.portemanteau = L('M50 10V90M30 90H70', K.bois2, 6) + L('M50 22L28 34M50 22L72 34', K.bois2, 5) + ici(52, 26, 0.4, manteau(K.bleu));

  /* ───────── les sacs et ce qu'on y met ───────── */
  G.sacDos = R(22, 22, 56, 66, K.rouge, 14) + R(32, 52, 36, 26, K.rouge2, 6) + P('M36 22C36 4 64 4 64 22', 'none', S(K.noir, 4)) + L('M22 40H78', K.noir, 2.5) + C(50, 64, 3, K.jaune);
  G.cartable = R(14, 24, 72, 62, K.bleu, 8) + P('M14 32C14 26 18 24 24 24H76C82 24 86 26 86 32V50C60 60 40 60 14 50Z', K.bleu2) + R(42, 46, 16, 14, K.jaune, 3) + P('M38 24C38 8 62 8 62 24', 'none', S(K.noir, 4));
  G.sacPiscine = P('M24 30H76L82 88H18Z', K.turquoise) + L('M30 30C30 6 70 6 70 30', K.noir, 3.5) + L('M26 58Q38 50 50 58T74 58', K.blanc, 3.5);
  G.valise = R(12, 30, 76, 56, K.orange, 8) + L('M38 30V18H62V30', K.noir, 4) + L('M30 30V86M70 30V86', K.jaune, 5);
  G.sacSport = P('M10 44C10 36 16 34 24 34H76C84 34 90 36 90 44V74C90 82 84 84 76 84H24C16 84 10 82 10 74Z', K.vert) + L('M30 34C30 14 70 14 70 34', K.noir, 4) + L('M10 54H90', K.vert2, 3) + ici(36, 56, 0.28, C(50, 50, 36, K.blanc));
  G.gourde = R(34, 30, 32, 60, K.turquoise, 10) + R(40, 14, 20, 18, K.gris, 4) + L('M34 52H66', K.blanc, 4);
  G.gouter = R(16, 34, 68, 48, K.jaune, 8) + L('M16 46H84', K.jaune2, 3) + ici(30, 44, 0.4, P('M50 26C30 10 10 30 18 58C24 80 40 92 50 84C60 92 76 80 82 58C90 30 70 10 50 26Z', K.rouge));
  G.bonnetBain = P('M16 66C12 20 88 20 84 66C70 72 30 72 16 66Z', K.bleu) + L('M24 46Q50 34 76 46', K.blanc, 3.5);
  G.lunettesNat = O(30, 50, 16, 13, K.ciel) + O(70, 50, 16, 13, K.ciel) + L('M46 50H54', K.noir, 4) + L('M14 46C4 40 4 60 14 54M86 46C96 40 96 60 86 54', K.rouge, 4);
  G.bouee = C(50, 50, 38, K.rouge) + C(50, 50, 16, K.creme) + L('M24 24L38 38M76 24L62 38M24 76L38 62M76 76L62 62', K.blanc, 7);
  G.casserole = R(18, 40, 54, 36, K.gris, 6) + R(70, 46, 26, 8, K.noir, 4) + R(14, 34, 62, 9, K.gris2, 4);
  G.parapluie = P('M10 52C12 22 88 22 90 52C82 44 74 44 70 52C64 44 56 44 50 52C44 44 36 44 30 52C26 44 18 44 10 52Z', K.violet) + L('M50 20V12M50 52V80Q50 90 40 88', K.noir, 4);
  G.telecommande = R(34, 10, 32, 80, K.noir, 8) + C(50, 26, 6, K.rouge, T) + C(43, 46, 3.5, K.gris, T) + C(57, 46, 3.5, K.gris, T) + C(43, 60, 3.5, K.gris, T) + C(57, 60, 3.5, K.gris, T) + R(42, 70, 16, 8, K.gris, 3, T);
  G.dentifrice = P('M22 34H70L78 44V56L70 66H22Z', K.blanc) + R(78, 42, 12, 16, K.rouge, 3) + L('M30 42H62M30 56H56', K.bleu, 4);
  G.cremeSolaire = R(30, 28, 40, 62, K.orange, 9) + R(40, 12, 20, 18, K.blanc, 4) + ici(34, 42, 0.32, C(50, 50, 22, K.jaune) + L('M50 10V20M50 80V90M10 50H20M80 50H90', K.jaune, 6));
  G.cahier = cahier(K.jaune); G.cahierRouge = cahier(K.rouge, 'F'); G.cahierBleu = cahier(K.bleu, 'M'); G.cahierVert = cahier(K.vert, 'S'); G.cahierViolet = cahier(K.violet, 'A');
  G.trousse = R(10, 34, 80, 36, K.rouge, 16) + L('M18 44H82', K.jaune, 3) + R(72, 40, 12, 8, K.jaune, 2);
  G.agenda = R(20, 12, 60, 76, K.marine, 6) + R(30, 24, 40, 16, K.blanc, 3) + L('M36 32H64', K.gris2, 2.5) + L('M28 12V8M40 12V8M52 12V8M64 12V8', K.gris2, 4) + R(20, 60, 60, 8, K.rouge, 0);
  G.flute = P('M10 62L80 22L88 34L18 74Z', K.creme) + C(34, 56, 3, K.noir, T) + C(46, 49, 3, K.noir, T) + C(58, 42, 3, K.noir, T) + C(70, 35, 3, K.noir, T) + P('M10 62L18 74L10 78L4 68Z', K.bois);
  G.peinture = R(12, 46, 76, 36, K.blanc, 6) + C(26, 64, 7, K.rouge) + C(44, 64, 7, K.jaune) + C(62, 64, 7, K.bleu) + P('M70 44L84 12L90 16L78 48Z', K.bois) + P('M70 44L78 48L72 58C68 56 66 50 70 44Z', K.noir);
  G.regle = P('M10 60L80 20L90 38L20 78Z', K.jaune) + L('M24 62L28 69M36 55L40 62M48 48L52 55M60 41L64 48M72 34L76 41', K.noir, 2.5);
  G.console = R(10, 30, 80, 44, K.gris2, 14) + R(34, 38, 32, 26, K.ciel, 3) + L('M20 52H30M25 47V57', K.noir, 4) + C(74, 47, 3.5, K.rouge, T) + C(80, 57, 3.5, K.jaune, T);
  G.baskets = ici(-4, -14, 0.78, G.chaussures) + ici(26, 22, 0.78, G.chaussures);
  G.dictionnaire = R(18, 14, 64, 72, K.vert2, 5) + R(18, 14, 12, 72, K.vert, 3) + txt(56, 58, 'Aa', 24, K.blanc);

  /* ───────── les plantes et le chat ───────── */
  function potFleur(c) { return P('M30 62H70L64 90H36Z', c || K.orange) + R(26, 54, 48, 11, c || K.orange, 4); }
  G.plante = potFleur() + P('M50 54C50 36 34 30 26 34C28 46 40 52 50 54ZM50 54C50 30 64 22 74 26C74 40 62 50 50 54ZM50 54C46 34 50 20 52 14C58 24 56 42 50 54Z', K.vert);
  G.grandePlante = ici(8, 30, 0.84, potFleur(K.turquoise)) + P('M50 76C48 50 28 44 16 48C20 62 36 70 50 76ZM50 76C50 44 70 30 86 34C86 54 68 68 50 76ZM50 76C42 46 48 20 52 6C62 22 60 52 50 76ZM50 76C40 60 26 30 30 16C44 28 50 54 50 76Z', K.vert);
  G.cactus = potFleur(K.jaune) + P('M40 54V26C40 12 60 12 60 26V54Z', K.vert) + P('M60 40H68C74 40 74 30 74 26M40 44H32C26 44 26 34 26 32', 'none', S(K.noir, 11)) + P('M60 40H68C74 40 74 30 74 26M40 44H32C26 44 26 34 26 32', 'none', S(K.vert, 6)) + L('M46 24V30M54 34V40M47 42V48', K.vert2, 2.5) + C(50, 12, 4, K.rose);
  G.fleur = potFleur(K.bleu) + L('M50 54V34', K.vert2, 4) + C(50, 12, 8, K.rose) + C(38, 22, 8, K.rose) + C(62, 22, 8, K.rose) + C(42, 34, 8, K.rose) + C(58, 34, 8, K.rose) + C(50, 24, 7, K.jaune) + P('M50 48C42 46 38 40 38 40C44 40 48 42 50 48Z', K.vert);
  G.arrosoir = P('M30 36H68V84H30Z', K.turquoise) + P('M68 50L90 30L94 36L68 66Z', K.turquoise) + P('M30 44C10 44 10 74 30 72', 'none', S(K.noir, 4)) + R(26, 30, 46, 9, K.turquoise2, 4) + C(93, 32, 5, K.turquoise2);
  G.goutte = P('M50 10C64 34 76 46 76 62C76 78 64 90 50 90C36 90 24 78 24 62C24 46 36 34 50 10Z', K.bleu) + P('M38 62C38 70 42 76 50 78', 'none', S(K.blanc, 4));
  G.gamelle = P('M10 54H90L82 82H18Z', K.rouge) + O(50, 54, 40, 10, K.creme) + ici(36, 62, 0.28, P('M50 20C40 6 20 14 26 34C10 36 10 60 30 58C30 80 70 80 70 58C90 60 90 36 74 34C80 14 60 6 50 20Z', K.blanc, T));
  G.croquettes = P('M26 22H74L80 88H20Z', K.orange) + P('M26 22L32 10H68L74 22Z', K.jaune) + ici(32, 40, 0.36, chatTete(''));
  G.croquette = O(50, 50, 30, 24, K.bois2) + C(42, 44, 4, K.bois, T);
  G.bolEau = P('M10 54H90L82 82H18Z', K.bleu) + O(50, 54, 40, 10, K.ciel);
  G.poisson = P('M14 50C30 24 60 26 72 50C60 74 30 76 14 50Z', K.orange) + P('M72 50L92 32V68Z', K.orange) + C(30, 46, 3.5, K.noir, T) + L('M46 38Q52 50 46 62', K.rouge2, 2.5);
  G.bocalPoisson = P('M26 22H74C92 40 90 86 70 88H30C10 86 8 40 26 22Z', K.ciel) + ici(30, 40, 0.4, G.poisson) + L('M30 32Q40 26 50 32T70 32', K.bleu, 3);
  G.paillette = C(30, 30, 6, K.orange) + C(60, 26, 6, K.rouge) + C(46, 52, 6, K.jaune) + C(70, 60, 6, K.orange) + C(28, 70, 6, K.rouge);

  /* ───────── les mots magiques ───────── */
  function bulle(c) { return P('M10 16C10 10 14 6 20 6H80C86 6 90 10 90 16V62C90 68 86 72 80 72H44L24 92V72H20C14 72 10 68 10 62Z', c); }
  var MAIN = 'M34 64V40C28 30 30 22 35 24L40 34V16C40 9 48 9 48 16V30V12C48 5 56 5 56 12V30V16C56 9 64 9 64 16V34V24C64 17 72 17 72 24V48C72 58 66 64 60 64Z';
  G.bonjour = bulle(K.jaune) + ici(8, 2, 0.84, P(MAIN, K.peau)) + L('M22 24Q18 32 22 40M80 20Q84 28 80 36', K.jaune2, 3);
  G.stp = bulle(K.ciel) + P('M30 58C30 40 42 36 50 14C58 36 70 40 70 58Z', K.peau) + L('M50 20V56', K.noir, 2.5) + P('M26 22L28 28L34 30L28 32L26 38L24 32L18 30L24 28Z', K.jaune, T) + P('M76 14L77.500 19L82 20L77.500 21.500L76 26L74.500 21.500L70 20L74.500 19Z', K.jaune, T);
  var COEUR = 'M50 62C30 46 22 34 28 24C34 16 46 18 50 28C54 18 66 16 72 24C78 34 70 46 50 62Z';
  G.merci = bulle(K.rose) + P(COEUR, K.rouge);
  G.pardon = bulle(K.gris) + P(COEUR, K.violet) + ici(0, 0, 1, '<g transform="rotate(-30 50 40)">' + R(34, 34, 32, 12, K.creme, 5) + C(50, 40, 2, K.bois2, T) + '</g>');
  G.aurevoir = bulle(K.vert) + ici(2, 4, 0.72, P(MAIN, K.peau)) + L('M66 40H82M76 33L83 40L76 47', K.noir, 3.5);
  G.gateau = P('M14 56H86V84H14Z', K.bois) + P('M14 56C14 44 86 44 86 56C80 66 74 56 68 62C62 68 56 58 50 62C44 68 38 58 32 62C26 68 20 60 14 56Z', K.rose) + L('M50 44V28', K.bleu, 4) + P('M50 28C46 22 50 16 50 14C52 18 54 22 50 28Z', K.orange);
  G.cadeau = R(16, 40, 68, 46, K.rouge, 5) + R(12, 28, 76, 16, K.rouge, 4) + R(44, 28, 12, 58, K.jaune, 0) + P('M50 28C40 10 24 14 30 24C34 28 44 28 50 28ZM50 28C60 10 76 14 70 24C66 28 56 28 50 28Z', K.jaune);
  G.tour = R(34, 60, 30, 26, K.rouge, 3) + R(38, 36, 26, 24, K.bleu, 3) + '<g transform="rotate(24 70 30)">' + R(56, 12, 24, 22, K.jaune, 3) + '</g>' + L('M14 88H86', K.noir, 3);
  G.portail = R(14, 14, 72, 76, K.creme, 4) + R(38, 40, 24, 50, K.turquoise, 3) + C(56, 66, 2.5, K.jaune) + P('M8 30L50 6L92 30', 'none', S(K.rouge, 6));
  G.sel = R(34, 30, 32, 58, K.blanc, 8) + R(36, 14, 28, 18, K.gris, 6) + C(44, 22, 2, K.noir, T) + C(50, 20, 2, K.noir, T) + C(56, 22, 2, K.noir, T) + txt(50, 68, 'S', 22, K.bleu2);
  G.pied = P('M30 20C40 14 52 20 52 40C52 56 70 60 74 72C76 82 66 88 54 86C36 84 26 70 26 46C26 34 24 24 30 20Z', K.peau) + L('M78 30L88 22M82 44L94 42M74 18L80 8', K.rouge, 4);
  G.porte = G.partir;

  /* ───────── le linge et la machine ───────── */
  G.machine = R(14, 8, 72, 84, K.blanc, 8) + C(50, 56, 23, K.ciel) + C(50, 56, 23, 'none', S(K.gris2, 5)) + C(28, 20, 4, K.rouge) + R(46, 16, 30, 8, K.gris, 3) + L('M38 60Q46 52 54 60T66 58', K.bleu, 3);
  G.panierBlanc = G.panier + ici(30, 2, 0.4, tshirt(K.blanc));
  G.panierCouleurs = G.panier + ici(18, 2, 0.38, tshirt(K.rouge)) + ici(44, 2, 0.38, tshirt(K.bleu));
  G.panierFonce = G.panier + ici(30, 2, 0.4, tshirt('#5a5560'));
  G.fil = L('M4 20Q50 34 96 20', K.gris2, 3) + ici(14, 22, 0.4, tshirt(K.jaune)) + ici(50, 22, 0.4, chaussette(K.rouge, 'pois')) + L('M30 22V30M66 24V30', K.bois2, 4);
  // les symboles des étiquettes
  var CUVE = P('M12 34L22 82H78L88 34', K.blanc) + L('M12 44Q24 36 37 44T62 44T88 44', K.noir, 3);
  var BARRE = L('M14 16L86 88M86 16L14 88', K.rouge2, 6);
  G.lave30 = CUVE + txt(50, 74, '30', 26); G.lave40 = CUVE + txt(50, 74, '40', 26); G.lave60 = CUVE + txt(50, 74, '60', 26);
  G.laveMain = CUVE + P('M40 60V30C40 24 48 24 48 30V44L62 46C70 47 70 56 66 62', K.peau);
  G.lavePas = CUVE + BARRE;
  G.secheOui = R(14, 14, 72, 72, K.blanc, 4) + C(50, 50, 28, K.blanc) + C(50, 50, 4, K.noir, T);
  G.sechePas = R(14, 14, 72, 72, K.blanc, 4) + C(50, 50, 28, K.blanc) + BARRE;
  var FER = P('M12 76H88C86 50 68 38 40 38H30L28 48H52M12 76C12 62 18 52 28 48', K.blanc);
  G.ferOui = FER + C(52, 62, 3.5, K.noir, T); G.ferPas = FER + BARRE;
  G.javelPas = P('M50 12L90 84H10Z', K.blanc) + BARRE;
  G.etiquette = R(22, 10, 56, 80, K.blanc, 5) + L('M50 10V2', K.gris2, 4) + ici(32, 20, 0.36, CUVE) + ici(32, 54, 0.36, FER);

  /* ───────── les courses et le goûter ───────── */
  var POMME = 'M50 30C34 16 12 30 18 58C22 78 38 90 50 84C62 90 78 78 82 58C88 30 66 16 50 30Z';
  G.pomme = P(POMME, K.rouge) + L('M50 30C50 22 52 16 56 12', K.marron, 3.5) + P('M56 16C64 8 74 12 74 12C70 20 62 22 56 16Z', K.vert);
  G.banane = P('M16 30C22 60 50 78 84 70C88 68 90 62 86 60C62 62 36 50 26 26C22 22 14 24 16 30Z', K.jaune) + L('M17 28L12 20', K.marron, 4);
  G.clementine = C(50, 54, 30, K.orange) + P('M50 26C44 18 50 12 56 12C58 18 56 24 50 26Z', K.vert) + C(40, 46, 1.6, K.jaune2, T) + C(58, 62, 1.6, K.jaune2, T) + C(46, 68, 1.6, K.jaune2, T);
  G.raisin = C(36, 40, 11, K.violet) + C(58, 40, 11, K.violet) + C(47, 56, 11, K.violet) + C(69, 56, 11, K.violet) + C(58, 72, 11, K.violet) + L('M48 30V14L60 10', K.marron, 3.5);
  G.fraises = P('M30 34C10 40 28 82 40 84C52 82 62 44 48 34Z', K.rouge) + P('M28 34L40 26L50 36L40 40Z', K.vert) + ici(34, 14, 0.7, P('M30 34C10 40 28 82 40 84C52 82 62 44 48 34Z', K.rouge) + P('M28 34L40 26L50 36L40 40Z', K.vert));
  G.carotte = P('M30 30L70 70C76 76 72 82 66 78L24 44C18 36 24 26 30 30Z', K.orange) + P('M28 32L10 26L22 22L16 8L28 18L32 6L36 26Z', K.vert);
  G.salade = C(50, 54, 34, K.vert) + P('M50 24C34 34 34 70 50 84C66 70 66 34 50 24Z', '#8ad69a') + L('M50 34V78', K.vert2, 3);
  G.tomate = C(50, 56, 32, K.rouge) + P('M50 30L38 22L46 34L32 34L46 38L50 30L54 38L68 34L54 34L62 22Z', K.vert);
  G.baguette = P('M10 74C6 68 10 62 18 58L74 20C84 14 94 22 88 30L28 78C20 82 14 80 10 74Z', K.bois) + L('M32 54L38 62M46 44L52 52M60 34L66 42', K.bois2, 3.5);
  G.croissant = P('M12 62C10 34 36 14 58 22C78 26 92 44 86 62C78 50 66 44 52 46C38 44 22 50 12 62Z', K.bois) + L('M34 28L40 46M52 22V44M68 28L62 46', K.bois2, 3);
  G.tartine = P('M16 34C10 20 30 12 50 16C70 12 90 20 84 34V82H16Z', K.bois) + P('M24 38C22 28 78 28 76 38V74H24Z', K.creme, T);
  G.lait = P('M30 30L42 12H62L74 30V88H30Z', K.blanc) + P('M30 30H74', 'none', S(K.noir, 3)) + R(30, 50, 44, 20, K.bleu, 0) + L('M42 12V4H62V12', K.noir, 3);
  G.yaourt = P('M24 28H76L68 86H32Z', K.blanc) + R(20, 20, 60, 10, K.rose, 4) + C(50, 56, 9, K.rose);
  G.fromage = P('M8 66L60 26C84 28 92 46 92 66Z', K.jaune) + P('M8 66H92V82H8Z', K.jaune) + C(52, 52, 5, K.jaune2) + C(72, 74, 4, K.jaune2) + C(30, 74, 4, K.jaune2);
  G.oeufs = R(10, 48, 80, 34, K.gris, 8) + O(28, 46, 11, 14, K.creme) + O(50, 46, 11, 14, K.creme) + O(72, 46, 11, 14, K.creme);
  G.beurre = R(12, 40, 76, 36, K.jaune, 6) + R(12, 40, 30, 36, K.blanc, 6) + L('M50 52H78', K.jaune2, 3);
  G.pates = R(24, 14, 52, 74, K.bleu, 6) + R(32, 34, 36, 30, K.creme, 4) + L('M38 42Q44 36 50 42T62 42M38 54Q44 48 50 54T62 54', K.jaune2, 3.5);
  G.riz = P('M26 24H74L80 88H20Z', K.blanc) + P('M26 24L30 12H70L74 24Z', K.rouge) + O(42, 52, 4, 2.5, K.gris2, T) + O(56, 60, 4, 2.5, K.gris2, T) + O(46, 70, 4, 2.5, K.gris2, T) + O(60, 46, 4, 2.5, K.gris2, T);
  G.confiture = R(26, 30, 48, 58, K.rouge, 10) + R(24, 16, 52, 16, K.jaune, 5) + R(34, 48, 32, 20, K.blanc, 4);
  G.cereales = R(22, 10, 56, 80, K.jaune, 5) + ici(28, 36, 0.44, G.bol) + C(40, 28, 4, K.orange) + C(54, 24, 4, K.orange) + C(62, 34, 4, K.orange);
  G.savon = R(14, 44, 72, 36, K.rose, 14) + C(30, 28, 8, K.ciel) + C(48, 20, 6, K.ciel) + C(62, 30, 5, K.ciel);
  G.shampoing = R(30, 34, 40, 54, K.vert, 10) + R(42, 18, 16, 16, K.blanc, 3) + R(40, 10, 28, 9, K.blanc, 3) + C(50, 60, 8, K.blanc);
  G.papierToilette = O(50, 30, 30, 14, K.blanc) + P('M20 30V72C20 80 34 86 50 86C66 86 80 80 80 72V30', K.blanc) + O(50, 30, 9, 4, K.gris);
  G.glace = P('M28 44H72L52 92H48Z', K.bois) + C(50, 34, 24, K.rose) + L('M34 54L60 72M66 54L42 76', K.bois2, 2.5) + C(58, 14, 5, K.rouge);
  G.petitsPois = R(16, 22, 68, 62, K.vert, 8) + C(38, 48, 8, '#8ad69a') + C(56, 44, 8, '#8ad69a') + C(50, 62, 8, '#8ad69a') + L('M16 34H84', K.blanc, 3) + P('M70 12L72 18L78 18L73 22L75 28L70 24L65 28L67 22L62 18L68 18Z', K.ciel);
  G.eau = P('M38 22H62C62 30 70 34 70 44V84C70 88 66 90 62 90H38C34 90 30 88 30 84V44C30 34 38 30 38 22Z', K.ciel) + R(40, 10, 20, 12, K.bleu, 3) + R(30, 52, 40, 18, K.bleu, 0);
  G.soda = R(30, 16, 40, 72, K.rouge, 8) + O(50, 16, 20, 5, K.gris) + L('M36 40Q50 30 64 40M36 60Q50 50 64 60', K.blanc, 4) + C(74, 22, 3, K.jaune) + C(80, 34, 2.5, K.jaune);
  G.jus = P('M30 30L42 14H62L74 30V88H30Z', K.orange) + ici(36, 44, 0.32, C(50, 54, 30, K.jaune)) + L('M60 14L70 2', K.rouge, 4);
  G.bonbons = P('M30 50L12 36V64Z', K.rose) + P('M70 50L88 36V64Z', K.rose) + O(50, 50, 22, 16, K.rose) + L('M42 38Q48 50 42 62M56 38Q62 50 56 62', K.blanc, 4);
  G.chips = P('M26 18Q50 26 74 18L80 84Q50 92 20 84Z', K.jaune) + O(50, 52, 16, 11, K.orange) + L('M26 18Q50 10 74 18', K.noir, 3);
  G.chocolat = R(18, 22, 64, 60, K.marron, 5) + L('M18 42H82M18 62H82M40 22V82M60 22V82', '#6b432a', 2.5) + P('M60 22H82V50L60 22Z', K.gris);
  G.biscuits = C(36, 44, 22, K.bois) + C(62, 60, 22, K.bois) + C(30, 40, 2.5, K.marron, T) + C(42, 48, 2.5, K.marron, T) + C(58, 56, 2.5, K.marron, T) + C(68, 66, 2.5, K.marron, T) + C(60, 68, 2.5, K.marron, T) + C(38, 36, 2.5, K.marron, T);
  G.compote = P('M34 30H66L72 86C72 92 28 92 28 86Z', K.vert) + R(42, 10, 16, 20, K.blanc, 4) + ici(36, 46, 0.3, P(POMME, K.rouge));
  G.noix = O(50, 52, 30, 26, K.bois) + L('M50 26V78M36 36Q44 52 36 68M64 36Q56 52 64 68', K.bois2, 3);
  G.patisserie = P('M20 60H80L74 88H26Z', K.rose) + P('M18 60C14 44 30 40 34 46C36 30 64 30 66 46C70 40 86 44 82 60Z', K.creme) + C(50, 30, 7, K.rouge);
  G.frites = P('M26 46H74L68 90H32Z', K.rouge) + L('M34 46V20M42 46V12M50 46V18M58 46V10M66 46V22', K.noir, 9) + L('M34 46V20M42 46V12M50 46V18M58 46V10M66 46V22', K.jaune, 5);
  G.chariot = P('M8 18H22L32 62H78L86 30H26', K.ciel) + C(38, 78, 7, K.noir) + C(72, 78, 7, K.noir) + L('M40 30L44 62M56 30V62M70 30L68 62', K.gris2, 2.5);
  G.caisseMagasin = R(10, 50, 80, 36, K.gris, 5) + R(50, 24, 32, 28, K.noir, 4) + R(55, 29, 22, 12, K.vert, 2) + R(16, 58, 28, 8, K.noir, 2);
  G.liste = R(22, 8, 56, 84, K.blanc, 5) + L('M40 26H66M40 42H66M40 58H66M40 74H60', K.gris2, 3) + L('M29 25L32 28L36 22M29 41L32 44L36 38', K.vert2, 3) + R(29, 54, 7, 7, K.blanc, 1) + R(29, 70, 7, 7, K.blanc, 1);
  // les rayons du magasin (une enseigne par rayon)
  G.rayonFruits = ici(0, 6, 0.6, P(POMME, K.rouge)) + ici(40, 30, 0.6, G.carotte);
  G.rayonPain = ici(4, 6, 0.9, G.baguette);
  G.rayonFrais = ici(-2, 10, 0.62, G.lait) + ici(38, 26, 0.62, G.fromage);
  G.rayonEpicerie = ici(0, 8, 0.6, G.pates) + ici(40, 22, 0.6, G.confiture);
  G.rayonHygiene = ici(0, 14, 0.6, G.savon) + ici(42, 14, 0.62, G.shampoing);
  G.rayonSurgeles = P('M50 8V92M14 28L86 72M86 28L14 72M50 8L42 18M50 8L58 18M50 92L42 82M50 92L58 82', 'none', S(K.bleu, 5));
  // les familles d'aliments
  G.famFruits = ici(0, 4, 0.62, P(POMME, K.rouge)) + ici(36, 34, 0.62, G.banane);
  G.famCereales = ici(0, 0, 0.66, G.baguette) + ici(34, 34, 0.62, G.tartine);
  G.famLait = ici(-4, 6, 0.64, G.lait) + ici(40, 30, 0.6, G.yaourt);
  G.famSucre = ici(0, 6, 0.62, G.bonbons) + ici(38, 32, 0.6, G.soda);
  G.plateau = R(6, 30, 88, 50, K.bois, 12) + R(14, 38, 72, 34, K.creme, 8);

  /* ───────── les poubelles ───────── */
  function bac(c, c2) { return P('M24 32H76L70 88H30Z', c) + R(18, 22, 64, 12, c2, 4) + L('M40 22V16H60V22', K.noir, 3) + C(36, 90, 5, K.noir) + C(64, 90, 5, K.noir); }
  G.bacJaune = bac(K.jaune, K.jaune2) + ici(36, 44, 0.28, G.eau);
  G.bacGris = bac(K.gris2, '#6d7480');
  G.bacVerre = P('M22 30C22 10 78 10 78 30V88H22Z', K.vert) + C(40, 44, 7, K.noir) + C(60, 44, 7, K.noir) + ici(38, 56, 0.24, G.verre);
  G.compost = P('M18 34H82L76 88H24Z', K.marron) + P('M14 34L50 12L86 34Z', K.bois2) + ici(36, 48, 0.28, P(POMME, K.vert) );
  G.bornePiles = R(30, 14, 40, 76, K.orange, 8) + R(40, 26, 20, 6, K.noir, 3) + ici(34, 44, 0.32, R(30, 20, 40, 70, K.blanc, 6) + R(42, 10, 16, 12, K.gris, 2));
  G.bouteillePlastique = G.eau;
  G.carton = P('M14 36L50 24L86 36V76L50 90L14 76Z', K.bois) + L('M14 36L50 50L86 36M50 50V90', K.bois2, 3);
  G.conserve = R(26, 20, 48, 64, K.gris, 6) + O(50, 20, 24, 7, K.gris) + R(26, 38, 48, 26, K.rouge, 0) + L('M26 28H74', K.gris2, 2);
  G.brique = G.lait;
  G.bocal = R(26, 28, 48, 60, K.ciel, 10) + R(28, 14, 44, 16, K.gris2, 4) + L('M36 44V74', K.blanc, 4);
  G.bouteilleVerre = P('M42 8H58V30C70 38 70 46 70 56V86C70 90 30 90 30 86V56C30 46 30 38 42 30Z', K.vert) + L('M38 56V78', K.blanc, 3.5);
  G.epluchures = P('M14 60C24 40 40 70 50 50C58 34 76 50 86 34', 'none', S(K.noir, 12)) + P('M14 60C24 40 40 70 50 50C58 34 76 50 86 34', 'none', S(K.orange, 7)) + P('M20 82C34 66 50 86 64 72', 'none', S(K.noir, 11)) + P('M20 82C34 66 50 86 64 72', 'none', S(K.jaune, 6));
  G.trognon = P('M34 20C40 30 60 30 66 20C74 26 62 40 60 50C62 60 74 74 66 80C60 72 40 72 34 80C26 74 38 60 40 50C38 40 26 26 34 20Z', K.creme) + L('M50 22V10', K.marron, 3.5) + C(47, 48, 2, K.marron, T) + C(53, 54, 2, K.marron, T);
  G.mouchoir = P('M18 30L46 18L82 28L74 58L84 80L50 74L22 84L28 56Z', K.blanc) + L('M40 40L60 44M36 56L62 60', K.gris, 3);
  G.eponge = R(14, 40, 72, 40, K.jaune, 8) + R(14, 40, 72, 14, K.vert, 6) + C(34, 66, 3, K.jaune2, T) + C(54, 62, 3, K.jaune2, T) + C(70, 70, 3, K.jaune2, T);
  G.pile = R(30, 22, 40, 68, K.vert2, 7) + R(30, 22, 40, 22, K.jaune, 7) + R(42, 12, 16, 12, K.gris, 2) + L('M44 34H56M50 28V40', K.noir, 3);
  G.ampoule = P('M50 10C30 10 22 28 28 42C32 52 38 54 38 64H62C62 54 68 52 72 42C78 28 70 10 50 10Z', K.jaune) + R(38, 64, 24, 18, K.gris, 3) + L('M38 72H62', K.gris2, 2.5);
  G.journal = R(14, 20, 72, 62, K.blanc, 4) + R(22, 28, 30, 20, K.gris, 2) + L('M58 30H78M58 40H78M22 56H78M22 66H78', K.gris2, 3);
  G.potYaourt = G.yaourt;
  G.sachetThe = P('M30 40H66V84H30Z', K.bois) + L('M48 40V22L70 12', K.noir, 2.5) + R(64, 6, 18, 14, K.rouge, 2);
  G.jouetCasse = ici(0, 0, 1, P('M8 66V52C8 46 14 44 22 44L32 28H50L46 44L54 52L48 66Z', K.rouge) + P('M62 66L58 52L66 42L60 28H66L78 44C90 46 92 52 92 66Z', K.rouge) + C(28, 68, 10, K.noir) + C(78, 80, 9, K.noir));
  G.coquille = P('M22 60C16 30 40 12 56 16L50 34L62 40L54 54L66 62C60 80 28 84 22 60Z', K.creme) + P('M66 30L78 24L74 40L86 44L74 54Z', K.creme);
  G.camionPoubelle = R(8, 34, 56, 40, K.vert, 6) + P('M64 44H82L92 58V74H64Z', K.blanc) + R(70, 50, 12, 10, K.ciel, 2) + C(26, 78, 9, K.noir) + C(76, 78, 9, K.noir) + L('M20 46V64M32 46V64M44 46V64', K.vert2, 3);

  /* ───────── les tâches de la famille ───────── */
  G.aspirateur = O(40, 70, 26, 16, K.rouge) + C(26, 84, 6, K.noir) + C(54, 84, 6, K.noir) + P('M60 62C76 50 70 26 82 12', 'none', S(K.noir, 7)) + P('M60 62C76 50 70 26 82 12', 'none', S(K.gris, 3)) + R(74, 6, 18, 8, K.noir, 3);
  G.laveVaisselle = R(14, 10, 72, 80, K.blanc, 6) + L('M14 28H86', K.noir, 3) + C(26, 19, 3, K.vert) + ici(26, 34, 0.26, G.assiette) + ici(48, 34, 0.26, G.assiette) + ici(36, 58, 0.26, G.verre);
  G.marmite = R(16, 40, 68, 40, K.rouge, 8) + R(12, 34, 76, 9, K.rouge2, 4) + L('M6 52H16M84 52H94', K.noir, 5) + L('M40 26C36 20 44 16 40 10M58 26C54 20 62 16 58 10', K.gris2, 2.5);
  G.ferRepasser = P('M10 74H90C88 46 68 36 40 36H30L26 48C16 52 10 62 10 74Z', K.bleu) + R(8, 72, 84, 8, K.gris, 3) + L('M30 36C30 22 60 22 66 30', K.noir, 4);
  G.faireLit = G.lit + P('M70 16L73 24L81 24L75 29L77 37L70 32L63 37L65 29L59 24L67 24Z', K.jaune);
  G.etendre = G.fil;
  G.balai = L('M70 8L40 62', K.bois2, 6) + P('M22 62H58L64 90H16Z', K.jaune) + L('M28 70V88M40 70V88M52 70V88', K.jaune2, 2.5);
  G.courrier = R(12, 26, 76, 50, K.blanc, 5) + L('M12 30L50 56L88 30', K.noir, 3) + R(66, 34, 12, 12, K.rouge, 2);
  G.voitureLaver = ici(0, 14, 1, G.voiture) + C(20, 22, 7, K.ciel) + C(38, 14, 6, K.ciel) + C(80, 22, 6, K.ciel);
  G.sacCourses = P('M22 34H78L84 90H16Z', K.bois) + L('M36 34C36 12 64 12 64 34', K.noir, 3.5) + ici(34, 14, 0.3, G.baguette);
  G.coeur = P('M50 84C16 58 8 40 16 26C24 14 42 16 50 30C58 16 76 14 84 26C92 40 84 58 50 84Z', K.rouge);

  /* ───────── les mots à écrire ───────── */
  G.stylo = P('M22 84L26 64L68 16L84 30L42 80Z', K.bleu) + P('M22 84L26 64L42 80Z', K.creme) + L('M62 22L78 36', K.noir, 2.5);
  G.motDoux = P('M16 14H84V70L66 88H16Z', K.jaune) + P('M84 70H66V88Z', K.jaune2) + L('M28 32H72M28 46H72M28 60H56', K.jaune2, 3.5);
  G.frigo = R(22, 6, 56, 88, K.blanc, 7) + L('M22 38H78', K.noir, 3) + L('M30 16V30M30 46V66', K.gris2, 4);
  G.telephone = R(28, 8, 44, 84, K.noir, 8) + R(33, 16, 34, 60, K.ciel, 3) + C(50, 84, 3, K.gris, T);
  G.judo = C(50, 20, 12, K.peau) + P('M34 36H66L76 60L66 64L62 54V70L70 92H56L50 76L44 92H30L38 70V54L34 64L24 60Z', K.blanc) + L('M38 62H62', K.noir, 5) + L('M44 36L50 50L56 36', K.noir, 2.5);
  G.musique = L('M36 72V20L78 12V64', K.noir, 5) + O(28, 74, 11, 8, K.noir) + O(70, 66, 11, 8, K.noir);
  G.anniversaire = G.gateau;
  G.poesie = R(18, 12, 64, 76, K.creme, 5) + L('M30 30H62M30 44H70M30 58H58M30 72H66', K.violet, 3.5);
  G.maths = R(14, 14, 72, 72, K.bleu, 10) + txt(50, 46, '1+2', 22, K.blanc) + txt(50, 74, '=3', 22, K.jaune);
  G.dictee = G.stylo;
  G.lecture = livre(K.orange);
  G.jeuLibre = G.ballon;
  G.ecran = R(10, 16, 80, 54, K.noir, 6) + R(16, 22, 68, 42, K.ciel, 3) + L('M50 70V82M32 84H68', K.noir, 5);
  G.velo = C(24, 66, 18, 'none', S(K.noir, 5)) + C(76, 66, 18, 'none', S(K.noir, 5)) + L('M24 66L42 36H66L76 66M42 36L52 66H24M66 36L62 26H72M36 30H48', K.rouge, 5);

  /* ───────── petits signes ───────── */
  G.oui = C(50, 50, 40, K.vert) + L('M30 52L44 66L70 36', K.blanc, 9);
  G.maison = P('M14 46L50 14L86 46V88H14Z', K.creme) + P('M6 50L50 10L94 50', 'none', S(K.rouge, 8)) + R(42, 58, 16, 30, K.turquoise, 3) + R(22, 54, 14, 14, K.ciel, 2) + R(64, 54, 14, 14, K.ciel, 2);
  G.lacets = ici(0, 6, 0.95, G.chaussures) + P('M40 40C28 26 22 36 34 42M40 40C44 22 56 26 46 40', K.jaune, S(K.noir, 2.5));
  G.semaine = R(10, 16, 80, 72, K.blanc, 6) + R(10, 16, 80, 16, K.rouge, 6) + L('M30 32V88M50 32V88M70 32V88M10 60H90', K.gris, 2.5) + R(14, 38, 12, 16, K.jaune, 2, T) + R(54, 66, 12, 16, K.vert, 2, T) + R(74, 38, 12, 16, K.bleu, 2, T);
  G.tableauTaches = R(10, 10, 80, 80, K.creme, 6) + L('M10 30H90M36 10V90', K.bois, 3) + ici(13, 34, 0.2, tete('mila', '')) + ici(13, 62, 0.2, tete('noe', '')) + C(50, 46, 6, K.vert) + C(70, 46, 6, K.vert) + C(50, 74, 6, K.vert) + C(70, 74, 6, K.gris);
  G.tshirtPlie = R(26, 30, 48, 44, K.rouge, 5) + P('M40 30Q50 40 60 30', K.creme) + L('M26 62H74', K.rouge2, 2.5);

  /* ───────── les gestes : lacets et pliages, état par état (120 sur 100) ───────── */
  function lacet(d, c) { return L(d, K.noir, 6.5) + L(d, c, 3.6); }
  var SOULIER = P('M22 100V58C22 22 98 22 98 58V100Z', K.turquoise) + P('M40 100V60C40 44 80 44 80 60V100Z', K.creme) + C(44, 66, 4, K.blanc) + C(76, 66, 4, K.blanc) + C(42, 84, 4, K.blanc) + C(78, 84, 4, K.blanc) + L('M42 84L76 66M78 84L44 66', K.gris2, 3.5);
  var RG = K.rouge, BL = K.bleu;
  var GESTES = {
    lacets: [
      SOULIER + lacet('M44 66C30 60 18 46 12 28', RG) + lacet('M76 66C90 60 102 46 108 28', BL),
      SOULIER + lacet('M76 66C62 54 40 40 22 22', BL) + lacet('M44 66C58 54 80 40 98 22', RG),
      SOULIER + lacet('M76 66C66 58 62 54 56 50C46 44 36 34 28 24', BL) + lacet('M44 66C54 58 64 52 66 46C68 40 58 40 58 48C58 54 76 40 92 24', RG),
      SOULIER + lacet('M76 66L60 58L8 46', BL) + lacet('M44 66L60 58L112 46', RG) + C(60, 58, 5, K.jaune),
      SOULIER + lacet('M44 66L60 58L112 46', RG) + lacet('M76 66L60 58C30 20 6 24 18 42C24 50 44 54 58 60L40 88', BL) + C(60, 58, 5, K.jaune),
      SOULIER + lacet('M76 66L60 58C30 20 6 24 18 42C24 50 44 54 58 60L40 88', BL) + lacet('M44 66L60 58C74 50 66 40 54 44C44 48 46 62 58 64C70 66 80 74 84 88', RG) + C(60, 58, 5, K.jaune),
      SOULIER + lacet('M76 66L60 58C30 20 6 24 18 42C24 50 44 54 58 60L42 90', BL) + lacet('M44 66L60 58C90 20 114 24 102 42C96 50 76 54 62 60L78 90', RG) + C(60, 59, 6, K.jaune)
    ],
    tshirt: (function () {
      var c = K.rouge, c2 = '#f58d7e', col = P('M50 16Q60 26 70 16', K.creme);
      return [
        P('M40 16H80L104 30L96 44L84 38V90H36V38L24 44L16 30Z', c) + col,
        P('M52 16H80L104 30L96 44L84 38V90H52Z', c) + R(52, 16, 16, 74, c2, 2) + col,
        R(44, 16, 32, 74, c, 3) + R(44, 16, 16, 74, c2, 2) + R(60, 16, 16, 74, c2, 2) + L('M60 16V90', K.rouge2, 2.5),
        R(44, 16, 32, 38, c, 3) + P('M52 16Q60 24 68 16', K.creme) + L('M44 48H76', K.rouge2, 2.5)
      ];
    })(),
    serviette: (function () {
      var c = K.turquoise, c2 = '#7fd6cf', b = K.blanc;
      return [
        R(14, 12, 92, 76, c, 5) + L('M14 24H106M14 76H106', b, 4),
        R(60, 12, 46, 76, c, 5) + R(60, 12, 46, 76, c2, 5) + L('M60 24H106M60 76H106', b, 4),
        R(60, 12, 46, 38, c, 5) + L('M60 24H106', b, 4) + L('M60 46H106', K.turquoise2, 2.5),
        R(83, 12, 23, 38, c, 4) + L('M83 24H106', b, 4) + L('M87 46H106M87 42H106', K.turquoise2, 2)
      ];
    })(),
    pantalon: (function () {
      var c = K.bleu, c2 = '#86c3ee';
      return [
        P('M30 10H90L98 92H68L60 40L52 92H22Z', c) + L('M30 20H90', K.noir, 2.5),
        P('M60 10H90L98 92H68L60 40Z', c) + P('M60 10H90L98 92H68L60 40Z', c2) + L('M61 20H90', K.noir, 2.5),
        P('M60 10H90L94 52H64Z', c) + L('M64 48H94', K.bleu2, 2.5) + L('M61 20H91', K.noir, 2.5),
        R(60, 10, 32, 24, c, 3) + L('M60 30H92M60 26H92', K.bleu2, 2)
      ];
    })()
  };

  G.tartineFraises = G.tartine + ici(26, 34, 0.24, P('M30 34C10 40 28 82 40 84C52 82 62 44 48 34Z', K.rouge)) + ici(46, 44, 0.24, P('M30 34C10 40 28 82 40 84C52 82 62 44 48 34Z', K.rouge)) + ici(36, 56, 0.24, P('M30 34C10 40 28 82 40 84C52 82 62 44 48 34Z', K.rouge));
  Object.keys(GESTES).forEach(function (o) { GESTES[o].forEach(function (g, i) { G['g-' + o + '-' + i] = ici(0, 8, 0.833, g); }); });

  function un(id) { return svg(G[id] || G.oui); }
  window.Dessins = { K: K, G: G, QUI: QUI, GESTES: GESTES, TRAIT: TRAIT, svg: svg, un: un, tete: tete, noe: noe, ici: ici, R: R, C: C, L: L, P: P, txt: txt,
    COULEURS: [K.rouge, K.jaune, K.bleu, K.vert, K.orange, K.violet, K.turquoise] };
})();
