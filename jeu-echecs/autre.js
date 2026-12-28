// Le royaume des échecs — « Le cadeau du cavalier » : pourquoi donne-t-on une pièce ? Se mettre de l'autre côté du plateau, puis refuser. Porté par joueurs/autre.js.
// La position est vérifiée par moteur.js (outils : verifier.js). La partie de Légal : outils-jeux/sources.md, « Comprendre l'autre ».
(function (A) {
  'use strict';
  var E = '#3b2d5c', S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', P = (typeof window === 'undefined' ? {} : window).Pieces;
  // l'enfant joue les pièces foncées ; Nour vient de poser son cavalier clair en d5
  var LIGNES = ['...r..k.', 'pp...ppp', '..n.....', '...N....', '........', '........', 'PP...PPP', '....R.K.'], K = 35, X0 = 8, Y0 = 10;
  function r(x, y, l, h, f, a, p) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="' + (a || 0) + '" fill="' + f + '"' + (p === undefined ? S : p) + '/>'; }
  function c(x, y, a, b, f, p) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + f + '"' + (p === undefined ? S : p) + '/>'; }
  function p(d, f, w) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (w === undefined ? S : w) + '/>'; }
  function bouge(l, coups) { var t = l.map(function (x) { return x.split(''); }); coups.forEach(function (k) { t[k[3]][k[2]] = t[k[1]][k[0]]; t[k[1]][k[0]] = '.'; }); return t.map(function (x) { return x.join(''); }); }
  // o.nour : vu du côté de Nour ; o.fleches : [[x1, y1, x2, y2, couleur]] ; o.cases : [[x, y, couleur]]
  function plateau(l, o) {
    o = o || {}; function cx(x) { return X0 + (o.nour ? 7 - x : x) * K; } function cy(y) { return Y0 + (o.nour ? 7 - y : y) * K; } var h = r(X0 - 5, Y0 - 5, 8 * K + 10, 8 * K + 10, '#8d6bc0', 8), x, y;
    for (y = 0; y < 8; y++) for (x = 0; x < 8; x++) h += r(cx(x), cy(y), K, K, (x + y) % 2 ? '#a78bd6' : '#fbf1dc', 0, '');
    (o.cases || []).forEach(function (q) { h += r(cx(q[0]), cy(q[1]), K, K, q[2], 0, ' opacity=".75"'); });
    for (y = 0; y < 8; y++) for (x = 0; x < 8; x++) { var s = l[y][x]; if (s !== '.' && P) h += P.svg(s.toUpperCase(), s === s.toUpperCase() ? 'w' : 'b').replace('<svg ', '<svg x="' + (cx(x) - 1) + '" y="' + (cy(y) - 2) + '" width="' + (K + 2) + '" height="' + (K + 2) + '" '); }
    (o.fleches || []).forEach(function (f) { var x1 = cx(f[0]) + K / 2, y1 = cy(f[1]) + K / 2, x2 = cx(f[2]) + K / 2, y2 = cy(f[3]) + K / 2, a = Math.atan2(y2 - y1, x2 - x1), d = Math.hypot(x2 - x1, y2 - y1); h += '<g transform="translate(' + x1 + ' ' + y1 + ') rotate(' + a * 180 / Math.PI + ')">' + p('M10-4H' + (d - 18) + 'V-11L' + (d - 2) + ' 0 ' + (d - 18) + ' 11V4H10Z', f[4], ' stroke="#fff" stroke-width="2" stroke-linejoin="round" opacity=".93"') + '</g>'; });
    return h;
  }
  function nour(h, o) { o = o || {}; return A.perso({ x: o.x || 346, y: o.y || 290, s: o.s || 1.16, peau: '#c98d5e', cheveux: '#2b1d18', coiffe: 'long', haut: '#e79a1b', bas: '#4b3a88', humeur: h || 'calme', mains: o.m || [[-24, -44], [24, -44]], regard: o.r === undefined ? -1 : o.r, encre: E }); }
  var PRIS = bouge(LIGNES, [[3, 0, 3, 3]]), MAT = bouge(PRIS, [[4, 7, 4, 0]]), AIR = bouge(LIGNES, [[7, 1, 7, 2]]);
  function fond() { return r(0, 0, 400, 300, '#dff0e2', 0, '') + r(298, 0, 110, 300, '#cfe6fb', 0, ''); }
  function scene(e) {
    if (e === 'place') return r(0, 0, 400, 300, '#ffe9bd', 0, '') + '<g transform="translate(40 28) scale(.8)">' + plateau(PRIS, { nour: 1, cases: [[4, 0, '#f2664b'], [5, 0, '#ffd27a'], [6, 0, '#ffd27a']], fleches: [[4, 7, 4, 0, '#e2533b']] }) + A.bulle(346, 90, 92, 60, ['Et là,', 'mat !'], [346, 150], true, 20) + A.perso({ x: 346, y: 290, s: 1.16, peau: '#c98d5e', cheveux: '#2b1d18', coiffe: 'long', haut: '#e79a1b', bas: '#4b3a88', humeur: 'joie', regard: -1, encre: E }) + '</g>';
    if (e === 'prendre') return fond() + plateau(MAT, { cases: [[6, 0, '#f2664b'], [4, 0, '#ffd27a']], fleches: [[4, 0, 6, 0, '#e2533b']] }) + nour('joie') + A.bulle(346, 92, 96, 44, ['Échec', 'et mat !'], [346, 142], false, 15);
    if (e === 'reprends') return fond() + plateau(LIGNES, { cases: [[3, 3, '#ffd27a']] }) + nour('joie') + A.bulle(346, 88, 98, 50, ['Non, c’est', 'joué !'], [346, 142], false, 16);
    if (e === 'refuser') return fond() + plateau(AIR, { cases: [[7, 1, '#8fe0a0'], [3, 3, '#ffd27a']], fleches: [[6, 0, 7, 1, '#3fa565']] }) + nour('ronde') + A.bulle(346, 88, 98, 50, ['Oh !', 'Tu as vu.'], [346, 142], false, 16);
    if (e === 'vrai' || e === 'apres') { var z = e === 'apres'; return r(0, 0, 400, 300, '#5b4353', 0, '') + r(0, 210, 400, 90, '#3f2e3a', 0, '') + r(20, 24, 62, 88, '#e9c46a', 4) + r(28, 32, 46, 72, '#7a8f6a', 2, '') + r(318, 24, 62, 88, '#e9c46a', 4) + r(326, 32, 46, 72, '#6a7f9a', 2, '') + p('M200 0V26M170 40H230M170 40v-10M200 40v-12M230 40v-10', '', ' stroke="#e9c46a" stroke-width="4"') + c(170, 26, 4, 7, '#ffd27a', '') + c(200, 24, 4, 7, '#ffd27a', '') + c(230, 26, 4, 7, '#ffd27a', '')
      + perruque(92, 262, '#7a3b52', z ? 'joie' : 'calme', 1) + perruque(308, 262, '#3f6f8f', z ? 'ronde' : 'joie', -1) + r(112, 206, 176, 14, '#c98a52', 4) + p('M132 220L118 292M268 220L282 292') + p('M140 206L156 184H244L260 206Z', '#fbf1dc') + p('M150 192H250M170 184L160 206M200 184V206M230 184L240 206', '', ' stroke="#8d6bc0" stroke-width="3"') + [['Q', 'w', z ? 268 : 178, z ? 170 : 142], ['N', 'w', 206, 148], ['K', 'b', 232, 144]].map(function (q) { return P ? P.svg(q[0], q[1]).replace('<svg ', '<svg x="' + (q[2] - 20) + '" y="' + q[3] + '" width="44" height="44" ') : ''; }).join(''); }
    if (e === 'fin') return fond() + plateau(bouge(AIR, [[3, 3, 4, 5]]), { cases: [[7, 1, '#8fe0a0']] }) + nour('joie', { m: [[-34, -66], [24, -44]] }) + A.bulle(346, 88, 98, 50, ['Encore', 'une partie ?'], [346, 142], false, 15);
    var parle = e === 'ouvre' || e === 'ferme';
    return fond() + plateau(LIGNES, { cases: [[3, 3, '#ffd27a']], fleches: e === 'debut' ? [[3, 0, 3, 3, '#6a55b0']] : [] }) + nour('calme') + (parle ? A.bulle(346, 82, 100, 62, e === 'ouvre' ? ['Joue, et', 'tu verras !'] : ['…'], [346, 142], false, 16) : '');
  }
  function perruque(x, y, haut, h, regard) { return A.perso({ x: x, y: y, s: 1.32, peau: '#f3c9a2', cheveux: '#f4f0ea', coiffe: 'long', haut: haut, bas: '#d8cfe6', humeur: h, regard: regard, mains: [[-22, -46], [24, -56]], encre: '#231942', dessus: p('M-6-74L0-58 6-74Z', '#fff') }); }
  A.POSITION = LIGNES;
  A.jouer({
    cle: 'echecs-royaume', id: 'cadeau', titre: 'Le cadeau du cavalier', de: 'de Nour', retour: 'Le royaume', scene: scene,
    etonne: { s: 'debut', t: 'Tu joues les pièces violettes. Nour joue très bien. Pourtant, son cavalier vient se poser juste devant ta tour. Tu peux le prendre !' },
    pari: { q: 'À ton avis, pourquoi ?', choix: [['Nour s’est trompée', 'Tu avais parié sur une erreur. En fait, Nour avait tout prévu.'], ['Nour veut être gentille', 'Tu avais parié sur la gentillesse. En fait, c’est un piège. Et c’est permis !'], ['Nour prépare quelque chose', 'Tu avais parié sur un plan. Bien vu, et tu sais maintenant lequel.']] },
    regarde: { s: 'calme', t: 'Regarde bien. Touche les deux loupes.', points: [[130, 28, 'Ta tour garde toute la rangée du haut. Si elle s’en va, plus personne ne la garde.', 'ta tour'], [235, 28, 'Ton roi est enfermé derrière ses pions. Il ne peut pas fuir.', 'ton roi']] },
    demande: { s: 'calme', q: 'Dans une partie, on ne demande pas le plan de l’autre. Quelle question te poses-tu ?', choix: [['Que veut Nour ?', 'Voilà la bonne question. Nour sourit : « Joue, et tu verras ! »', 1, 'ouvre'], ['Combien de points je gagne ?', 'Un cavalier, trois points. Oui, mais cela ne dit pas pourquoi Nour te le donne.', 0, 'ferme']] },
    place: { s: 'place', bouton: 'Passer de son côté', t: 'Vu de sa chaise, tout est clair : ta tour prend le cavalier, et la tour de Nour descend droit sur ton roi.' },
    decide: { s: 'calme', q: 'Alors, que joues-tu ?', choix: [
      ['Prendre le cavalier', 'La tour de Nour arrive au bout : échec et mat ! Le cadeau coûtait cher. On remet les pièces.', 0, 'prendre'],
      ['Demander à Nour de rejouer', 'Nour sourit : « Non, c’est joué ! » C’est la règle. À toi de trouver.', 0, 'reprends'],
      ['Refuser, et ouvrir une porte à ton roi', 'Un pion avance d’une case : ton roi peut sortir. Le piège ne marche plus, et c’est Nour qui doit sauver son cavalier !', 1, 'refuser']] },
    vrai: { s: 'vrai', legende: 'Une histoire à moitié vraie', q: 'À Paris, il y a plus de deux cents ans, Monsieur de Légal laisse prendre sa dame, la pièce la plus forte. Que se passe-t-il ?', choix: ['Il perd', 'Il fait mat juste après', 'Il s’en va'], bon: 1, apres: 'apres',
      t: 'Son adversaire prend la dame, tout content. Et trois petites pièces font mat ! Ce piège porte encore le nom de Légal.', doute: 'Le piège existe vraiment. Mais la date, souvent 1750, est sans doute fausse, et les coups ont été arrangés plus tard.' },
    fin: 'fin', relie: 'Comprendre l’autre, ce n’est pas lui obéir : tu as compris, et tu as dit non merci.'
  });
})(typeof window === 'undefined' ? globalThis.Autre : window.Autre);
