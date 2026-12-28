// La caserne des pompiers — « Sous le lit » : un enfant se cache quand le secours arrive. Un moment à vivre, porté par joueurs/autre.js.
// La consigne ne change pas : on se montre, on ne se cache jamais. Ici on voit pourquoi un enfant se cache, et ce qu'un pompier peut en faire.
// Sources : outils-jeux/sources.md, « Comprendre l'autre ». Personne n'est blessé.
(function (A) {
  'use strict';
  var E = '#33282c', S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"';
  function r(x, y, l, h, f, a, p) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="' + (a || 0) + '" fill="' + f + '"' + (p === undefined ? S : p) + '/>'; }
  function c(x, y, a, b, f, p) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + f + '"' + (p === undefined ? S : p) + '/>'; }
  function p(d, f, w) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (w === undefined ? S : w) + '/>'; }
  function t(o, dedans) { return '<g transform="' + o + '">' + dedans + '</g>'; }
  function fumee(h, op) { return '<g opacity="' + (op || .82) + '">' + p('M0 0H400V' + h + 'q-22 22-50 6-26 24-58 4-30 22-60 2-30 24-62 2-26 20-58 2-30 22-60 2-30 14-52-6Z', '#7d7680', '') + p('M0 0H400V' + (h - 34) + 'q-40 20-90 0-50 24-110 2-50 22-110 0-50 14-90 0Z', '#5f5965', '') + '</g>'; }
  function chambre() { return r(0, 0, 400, 300, '#f3d9b8', 0, '') + r(0, 222, 400, 80, '#c99a6b', 0, '') + p('M0 222H400') + r(28, 92, 62, 62, '#8fb7d6', 4) + p('M59 92v62M28 123h62') + p('M124 246q60-18 150 0', '', ' stroke="#a9774a" stroke-width="3" opacity=".5"'); }
  // le lit, vu de côté : dessous, une cachette sombre
  function lit(dedans) { return r(206, 206, 172, 58, '#4a3a4a', 0, '') + (dedans || '') + r(196, 142, 14, 124, '#a86f3c', 5) + r(370, 118, 14, 148, '#a86f3c', 5) + r(204, 176, 172, 32, '#6fa8dc', 8) + p('M204 190q30 12 58 0t58 0 56 0', '', ' stroke="#4c86bb" stroke-width="4" fill="none"') + r(322, 158, 48, 22, '#fff', 9); }
  function yeux(x, y) { return c(x - 8, y, 5.500, 6.500, '#fff', '') + c(x + 8, y, 5.500, 6.500, '#fff', '') + c(x - 8.500, y + .5, 2.500, 3.500, E, '') + c(x + 7.500, y + .5, 2.500, 3.500, E, ''); }
  function tom(x, y, h) { return t('translate(' + x + ' ' + y + ')', p('M8 6Q44-8 74 8V20H8Z', '#7ac08a') + c(0, 0, 16, 15, '#e9b98f') + p('M-15-4Q-14-19 2-18 17-16 16-2 8-10-2-9-11-9-15-4Z', '#5b3a24') + c(-7, 1, 1.900, 2.600, E, '') + c(5, 1, 1.900, 2.600, E, '') + (h === 'joie' ? p('M-6 7q5 5 9 0') : p('M-5 9q4-4 8 0'))); }
  // Sam : casque, masque, bouteille d'air. masque : 1 sur le visage, 2 vitre éclairée où l'on voit son visage, 0 enlevé
  function casque() { return p('M-22-104Q-22-132 0-132T22-104Z', '#e5483f') + p('M-27-103Q0-114 27-103L26-97Q0-107-26-97Z', '#b8322c') + p('M0-127l5 8-5 6-5-6Z', '#ffc83d'); }
  function sam(x, y, o) {
    o = o || {}; var m = o.masque === undefined ? 1 : o.masque;
    var d = casque() + p('M-15-50H15M-16-40H16', '', ' stroke="#ffe45c" stroke-width="5"') + (m ? p('M-15-103Q0-109 15-103L15-90Q12-76 0-75-12-76-15-90Z', m === 2 ? 'rgba(255,240,190,.45)' : '#39424f') + c(0, -80, 6, 6, '#20242c') + (m === 1 ? p('M-9-100l7-1', '', ' stroke="#fff" stroke-width="3" stroke-linecap="round"') : '') : '');
    return A.perso({ x: x, y: y, s: o.s || 1.3, peau: '#b87b4f', cheveux: '#2b1d18', coiffe: 'ras', haut: '#2f4368', bas: '#2f4368', humeur: o.h || 'calme', mains: o.m || [[-24, -44], [24, -44]], tourne: o.g, encre: E, plus: r(-24, -72, 14, 40, '#ffc83d', 6), dessus: d });
  }
  function lampe(x, y, a, b) { return p('M' + x + ' ' + y + 'L' + a + ' ' + (b - 34) + 'V' + (b + 34) + 'Z', '#fff3a8', ' opacity=".55"'); }
  function lunettes() { return p('M-12-103Q0-107 12-103V-93Q0-88-12-93Z', 'none'); }
  function scene(e) {
    if (e === 'place') return r(0, 0, 400, 300, '#2a2229', 0, '') + r(20, 74, 360, 226, '#8a7f86', 0, '') + '<g opacity=".7">' + c(110, 120, 90, 34, '#6d646b', '') + c(290, 104, 100, 34, '#6d646b', '') + '</g>' + p('M200 214L30 300H370Z', '#fff3a8', ' opacity=".3"')
      + t('translate(200 372) scale(2.150)', p('M-44-20Q-44-72-20-74H20Q44-72 44-20Z', '#1d2740') + p('M-30-56H30M-34-42H34', '', ' stroke="#cbb94c" stroke-width="5"') + p('M-24-104Q-24-134 0-134T24-104Z', '#5a2320') + p('M-29-103Q0-114 29-103L28-97Q0-107-28-97Z', '#3c1714') + p('M-18-103Q0-110 18-103V-88Q14-70 0-69-14-70-18-88Z', '#0d1016') + p('M-13-99L-3-101M6-101l7 2', '', ' stroke="#fff3a8" stroke-width="3" stroke-linecap="round"') + c(0, -76, 8, 8, '#30353f') + c(-1, -76, 3, 3, '#0d1016', ''))
      + '<g class="flotte" font-weight="800" font-size="27" fill="#fff" stroke="#2a2229" stroke-width="5" paint-order="stroke"><text x="24" y="150">Pfff…</text><text x="282" y="172">Kchhh…</text></g>' + r(0, 0, 400, 76, '#5b4353', 0, '') + p('M0 76H400M50 0v60M120 0v60M190 0v60M260 0v60M330 0v60', '', ' stroke="#3f2e3a" stroke-width="6"') + p('M0 300V88q20 100 0 212ZM400 300V88q-20 100 0 212Z', '#1c161b', '');
    if (e === 'vrai' || e === 'apres') return r(0, 0, 400, 300, '#fff0cf', 0, '') + r(0, 224, 400, 80, '#e6b47c', 0, '') + p('M0 224H400') + r(24, 34, 104, 66, '#4d8a68', 5) + p('M38 78l16-24 14 18 10-10 16 16', '', ' stroke="#fff" stroke-width="4" fill="none"')
      + (e === 'vrai' ? sam(206, 274, { masque: 0, h: 'joie', m: [[-30, -56], [32, -60]] }) + t('translate(262 196)', p('M-15-14Q0-20 15-14V0Q12 14 0 15-12 14-15 0Z', '#39424f') + c(0, 10, 6, 6, '#20242c')) : sam(206, 274, { m: [[-24, -44], [34, -88]] }))
      + A.perso({ x: 312, y: 286, s: .74, peau: '#f3c9a2', cheveux: '#a4532d', coiffe: 'long', haut: '#f48a7a', bas: '#5c7bd0', humeur: e === 'vrai' ? 'ronde' : 'joie', regard: -1, mains: [[-24, e === 'vrai' ? -44 : -92], [24, -44]], encre: E }) + A.perso({ x: 366, y: 290, s: .74, peau: '#8a5a3a', cheveux: '#2b1d18', coiffe: 'boucle', haut: '#7ac08a', bas: '#41506f', humeur: 'joie', regard: -1, encre: E }) + A.perso({ x: 78, y: 288, s: .74, peau: '#e9b98f', cheveux: '#2b1d18', coiffe: 'court', haut: '#ffc83d', bas: '#7a5bd0', humeur: e === 'vrai' ? 'calme' : 'joie', regard: 1, encre: E });
    if (e === 'dehors') return r(0, 0, 400, 300, '#cfeaf8', 0, '') + p('M0 212Q100 180 200 208T400 200V300H0Z', '#8fce8a', '') + r(24, 76, 116, 140, '#f3d9b8') + p('M12 82L82 28 152 82Z', '#b8322c') + r(64, 154, 38, 62, '#a86f3c') + '<g opacity=".7">' + c(118, 38, 18, 13, '#7d7680', '') + c(140, 20, 24, 14, '#7d7680', '') + '</g>' + sam(236, 276, { masque: 0, h: 'joie', m: [[-24, -44], [29, -52]] }) + A.perso({ x: 300, y: 282, s: .78, peau: '#e9b98f', cheveux: '#5b3a24', coiffe: 'court', haut: '#7ac08a', bas: '#41506f', humeur: 'joie', mains: [[-28, -72], [24, -44]], encre: E }) + A.perso({ x: 360, y: 280, s: 1.12, peau: '#e9b98f', cheveux: '#5b3a24', coiffe: 'long', haut: '#9a7fd1', bas: '#41506f', humeur: 'joie', regard: -1, mains: [[-36, -62], [24, -44]], encre: E });
    if (e === 'tire') return chambre() + lit(tom(306, 238)) + t('translate(108 282) rotate(8)', sam(0, 0, { m: [[-24, -44], [44, -26]] })) + '<g class="tremble">' + p('M200 226q6-6 0-12M214 224q8-8 0-18', '', ' stroke="#e5483f" stroke-width="4" fill="none" stroke-linecap="round"') + '</g>' + fumee(62);
    if (e === 'sans') return chambre() + lit(yeux(296, 238)) + sam(112, 276, { masque: 0, h: 'ronde', m: [[-20, -86], [24, -52]] }) + fumee(74) + A.bulle(196, 100, 124, 40, ['Keuf ! Keuf !'], [138, 150], false, 17);
    if (e === 'nom') return chambre() + lampe(150, 214, 258, 232) + lit(tom(248, 236, 'joie')) + t('translate(118 316)', sam(0, 0, { masque: 2, h: 'joie', m: [[-24, -60], [46, -74]] })) + fumee(46, .7) + A.bulle(150, 92, 218, 50, ['Je m’appelle Sam. Je suis', 'pompier. Prends ma main !'], [128, 146], false, 15);
    var parle = e === 'demande' || e === 'ouvre' || e === 'ferme';
    return chambre() + (parle ? lampe(146, 226, 262, 238) : lampe(140, 212, 300, 238)) + lit(e === 'ouvre' ? tom(258, 238) : yeux(e === 'ferme' ? 336 : 290, 238)) + (parle ? t('translate(112 318)', sam(0, 0, { m: [[-24, -60], [28, -70]] })) : sam(108, 276, { m: [[-24, -44], [26, -50]] }))
      + (e === 'ouvre' ? A.bulle(262, 126, 190, 48, ['Tu fais un bruit bizarre.', 'J’ai cru à un monstre.'], [262, 220], false, 15) : e === 'ferme' ? A.bulle(118, 122, 100, 38, ['SORS DE LÀ !'], [112, 170], false, 14) : '') + fumee(e === 'debut' ? 70 : 56);
  }
  A.jouer({
    cle: 'pompiers-v1', id: 'lit', titre: 'Sous le lit', de: 'de Tom', retour: 'La caserne', scene: scene,
    etonne: { s: 'debut', t: 'De la fumée ! Sam, le pompier, entre pour aider Tom. Mais quand Tom le voit, il recule sous son lit.' },
    pari: { q: 'À ton avis, pourquoi Tom se cache-t-il ?', choix: [['Il joue à cache-cache', 'Tu avais parié sur un jeu. En fait, Tom a eu peur.'], ['Il a peur de Sam', 'Tu avais parié sur la peur. Tu sais maintenant ce que Tom a vu.'], ['Il n’a pas vu la fumée', 'Tu avais parié sur la fumée. En fait, c’est Sam qui lui a fait peur.']] },
    regarde: { s: 'debut', t: 'Regarde bien. Touche les deux loupes.', points: [[289, 236, 'Deux yeux grands ouverts, tout au fond. Tom regarde Sam sans bouger.', 'sous le lit'], [108, 158, 'Le masque cache tout le visage de Sam. Il l’aide à respirer dans la fumée.', 'Sam']] },
    demande: { s: 'demande', q: 'Sam se baisse. Que dit-il ?', choix: [['Tom, tu m’entends ? Qu’est-ce qui te fait peur ?', 'Tom répond tout bas : « Tu fais un bruit bizarre. J’ai cru à un monstre. »', 1, 'ouvre'], ['Sors de là tout de suite !', 'La grosse voix sort du masque. Tom recule encore plus loin.', 0, 'ferme']] },
    place: { s: 'place', bouton: 'Me mettre à sa place', t: 'Voilà Sam, vu par Tom. Pas de visage, une grosse lampe, et un souffle : pfff, kchhh.' },
    decide: { s: 'demande', q: 'Que doit faire Sam ?', choix: [
      ['Le tirer par le pied', 'Tom s’accroche au lit et se débat. On perd du temps, et la fumée descend.', 0, 'tire'],
      ['Enlever son masque', 'Tom voit son visage. Mais Sam tousse et ne peut plus aider ! Comprendre la peur de Tom, oui. Enlever le masque, non.', 0, 'sans'],
      ['Éclairer son visage et dire son nom', 'Sam garde son masque. Derrière la vitre, Tom voit deux yeux et un sourire. Il prend la main. Ils sortent !', 1, 'nom']] },
    vrai: { s: 'vrai', q: 'Des pompiers vont dans les écoles et mettent leur tenue devant les enfants, morceau par morceau. Pourquoi ?', choix: ['Pour jouer un spectacle', 'Pour montrer qu’il y a quelqu’un dessous', 'Pour vérifier le casque'], bon: 1, apres: 'apres',
      t: 'Beaucoup d’enfants se cachent, parce que le masque fait peur. Quand on a vu la personne le mettre, on la reconnaît. Le jour où il le faut, on va vers elle.' },
    fin: 'dehors', relie: 'Et toi, si un pompier te cherche : montre-toi et crie « Je suis là ! »'
  });
})(typeof window === 'undefined' ? globalThis.Autre : window.Autre);
