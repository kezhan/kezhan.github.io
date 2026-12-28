// La ville des métiers — « La machine qui fait peur » : à l'hôpital, une petite fille ne veut pas s'allonger. Un moment à vivre, porté par joueurs/autre.js.
// L'histoire vraie (Doug Dietz) : outils-jeux/sources.md, « Comprendre l'autre ».
(function (A) {
  'use strict';
  var E = A.ENCRE, S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"';
  function r(x, y, l, h, f, a, p) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="' + (a || 0) + '" fill="' + f + '"' + (p === undefined ? S : p) + '/>'; }
  function c(x, y, a, b, f, p) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + f + '"' + (p === undefined ? S : p) + '/>'; }
  function p(d, f, w) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (w === undefined ? S : w) + '/>'; }
  function t(o, dedans) { return '<g transform="' + o + '">' + dedans + '</g>'; }
  function salle(mur, sol) { return r(0, 0, 400, 300, mur, 0, '') + r(0, 214, 400, 90, sol, 0, '') + p('M0 214H400'); }
  // la machine : un gros anneau vu de trois quarts, et son lit qui glisse
  function machine(x, coque, lit) { return t('translate(' + x + ' 0)', p('M-84 236V128Q-84 48 0 48T84 128V236Z', coque) + c(0, 138, 46, 46, '#4d4a73') + c(0, 138, 33, 33, '#2f2c52', '') + p('M-60 222H60', '', ' stroke="' + E + '" stroke-width="2" opacity=".35"') + r(-76 + (lit || 0), 168, 150, 15, '#fffaf0', 7) + r(-26, 183, 52, 53, '#c9d6ea', 4)); }
  function doudou(x, y, s) { return t('translate(' + x + ' ' + y + ') scale(' + (s || 1) + ')', c(-7, -34, 4, 12, '#f5c06a') + c(7, -34, 4, 12, '#f5c06a') + c(0, -8, 11, 13, '#f5c06a') + c(0, -20, 11, 10, '#f5c06a') + c(-4, -21, 1.4, 1.8, E, '') + c(4, -21, 1.4, 1.8, E, '') + p('M-3-16q3 3 6 0')); }
  function lina(x, y, o) { o = o || {}; return A.perso({ x: x, y: y, s: o.s || .82, peau: '#c98d5e', cheveux: '#3a2622', coiffe: 'boucle', haut: '#ffd15c', bas: '#5c7bd0', humeur: o.h || 'peur', mains: o.m || [[-17, -92], [17, -92]], regard: o.r || 0 }); }
  function papa(x, o) { o = o || {}; return A.perso({ x: x, y: 274, s: 1.32, peau: '#c98d5e', cheveux: '#3a2622', coiffe: 'ras', haut: '#4d9a86', bas: '#41506f', humeur: o.h || 'calme', mains: o.m || [[-24, -44], [20, -56]], regard: 1 }); }
  function ines(x, o) { o = o || {}; return A.perso({ x: x, y: o.y || 270, s: 1.28, peau: '#f3c9a2', cheveux: '#a4532d', coiffe: 'chignon', haut: '#fff', bas: '#69b7c9', humeur: o.h || 'calme', mains: o.m || [[-24, -44], [24, -44]], regard: o.r === undefined ? -1 : o.r }); }
  function tac(x, y, s, m) { return '<g class="flotte"><text x="' + x + '" y="' + y + '" font-size="' + s + '" font-weight="800" fill="#e2533b" stroke="#fff" stroke-width="5" paint-order="stroke" text-anchor="middle">' + (m || 'TAC TAC TAC') + '</text></g>'; }
  // l'image faite par la machine : un genou, net ou bougé
  function image(x, y, net) { var os = p('M-13-34h26q4 15-2 25 6 9 0 15h-22q-6-6 0-15-6-10-2-25Z', '#eef4ff', '') + p('M-11 13h22q4 6 0 11l-2 18h-18l-2-18q-4-5 0-11Z', '#eef4ff', '') + c(17, 5, 5, 8, '#cfdcf5', ''); return t('translate(' + x + ' ' + y + ')', r(-46, -48, 92, 100, '#20264a', 8) + (net ? os : t('translate(-11 0)', '<g opacity=".4">' + os + '</g>') + '<g opacity=".5">' + os + '</g>' + t('translate(11 3)', '<g opacity=".4">' + os + '</g>'))); }
  function pirate(vu) { return salle('#bfe3ee', '#e8c68d') + p('M0 60Q50 38 100 60T200 60T300 60T400 60V0H0Z', '#8fcfe2', '') + (vu ? p('M44 214q-4-60-14-92M30 122q-26-10-34 10M30 122q-6-26-30-22M30 122q16-24 36-10M30 122q22 0 26 20', '', ' stroke="#3f8f5a" stroke-width="7" fill="none" stroke-linecap="round"') : '')
    + t('translate(236 0)', p('M-120 176Q-104 246-70 246H74Q112 240 124 164L88 178H-92Z', '#a86a3c') + p('M-104 200H112M-92 222H100', '', ' stroke="' + E + '" stroke-width="2" opacity=".4"') + p('M-84 178V128Q-84 48 0 48T84 128V178Z', '#c98a52') + c(0, 124, 46, 46, '#7a4a28') + c(0, 124, 34, 34, '#2f4a7a', '') + r(-74, 158, 148, 13, '#fffaf0', 6) + (vu ? p('M0 48V6L46 18 0 30', '#e2533b') : '')); }
  function scene(e) {
    if (e === 'place') return r(0, 0, 400, 300, '#3a3864', 0, '') + p('M0 300L70 214H330L400 300Z', '#57548a', '') + p('M30 300V120Q30-46 200-46T370 120V300Z', '#8f93bd') + c(200, 150, 122, 118, '#4d4a73') + c(200, 154, 96, 92, '#1d1a38', '') + c(200, 160, 62, 58, '#0f0d22', '') + p('M108 120l16 26 14-32 17 30 15-32 17 31 13-31 15 32 17-31 14 32 17-30 13 32 16-27', '', ' stroke="#8f93bd" stroke-width="5" fill="none" stroke-linejoin="round" opacity=".75"') + p('M96 262H304L336 300H64Z', '#e9e6ff') + tac(96, 58, 30, 'TAC !') + tac(310, 46, 38, 'TAC !') + tac(210, 84, 24, 'TAC TAC');
    if (e === 'vrai') return salle('#d8dff0', '#b9c1dc') + machine(262, '#eef0fa') + A.perso({ x: 84, y: 272, s: 1.32, peau: '#f3c9a2', cheveux: '#9a9aa5', coiffe: 'court', haut: '#7a8fc4', bas: '#41506f', humeur: 'ronde', mains: [[-22, -46], [12, -78]], regard: 1 }) + A.bulle(96, 48, 150, 56, ['Que changer ?'], [90, 116], true, 18);
    if (e === 'apres') return pirate(true) + A.perso({ x: 60, y: 286, s: .95, peau: '#f3c9a2', cheveux: '#d79a3b', coiffe: 'long', haut: '#f48a7a', bas: '#5c7bd0', humeur: 'joie', mains: [[-26, -52], [32, -84]], regard: 1 });
    var fond = salle('#cdeae6', '#a7d3cf') + p('M30 34h60v46H30z', '#fff') + p('M36 72l16-20 12 14 8-8 12 14z', '#8ccf9a', '') + r(118, 40, 22, 30, '#fff', 3) + p('M129 47v16M121 55h16', '', ' stroke="#e2533b" stroke-width="4"');
    if (e === 'force') return fond + machine(286, '#e6ebf7') + tac(292, 34, 20) + papa(56, { h: 'triste' }) + ines(150, { m: [[-24, -44], [34, -66]], r: 1 }) + t('rotate(-86 226 160)', lina(226, 212, { s: .62, h: 'peur', m: [[-26, -60], [26, -100]] })) + image(350, 60, false);
    if (e === 'doudou') return fond + machine(286, '#e6ebf7') + doudou(270, 169, 1) + p('M326 116q9-8 0-17M338 122q15-14 0-30', '', ' stroke="#e2533b" stroke-width="4" fill="none" stroke-linecap="round"') + papa(52, { h: 'joie' }) + lina(118, 282, { h: 'joie', m: [[-18, -46], [30, -76]], r: 1 }) + ines(176, { h: 'joie', m: [[-26, -50], [32, -72]], r: 1 }) + image(352, 62, true);
    if (e === 'maison') return fond + machine(300, '#e6ebf7') + papa(66, { m: [[-24, -44], [30, -46]] }) + lina(134, 284, { h: 'calme', m: [[-24, -58], [16, -30]] }) + p('M127 263l-7 7 8 7', '', ' stroke="#e2533b" stroke-width="4" fill="none" stroke-linecap="round"') + ines(206, { h: 'triste' }) + A.bulle(206, 60, 116, 46, ['Et son genou ?'], [206, 118], false, 15);
    if (e === 'fin') return fond + machine(300, '#e6ebf7') + papa(56, { h: 'joie' }) + lina(136, 284, { h: 'joie', m: [[-26, -88], [22, -50]] }) + doudou(158, 252, .9) + ines(208, { h: 'joie' });
    var parle = e === 'demande' || e === 'ouvre' || e === 'ferme';
    return fond + machine(300, '#e6ebf7') + tac(300, 34, 20) + papa(66) + lina(118, 284, { r: 1, h: e === 'ferme' ? 'triste' : 'peur', m: parle && e === 'ouvre' ? [[-20, -56], [18, -92]] : undefined }) + ines(parle ? 198 : 214, { y: parle ? 288 : 270, h: 'calme' })
      + (e === 'ouvre' ? A.bulle(150, 68, 172, 50, ['Elle va m’avaler !', 'Et elle fait TAC TAC.'], [122, 186], false, 15) : e === 'ferme' ? A.bulle(118, 140, 60, 38, ['…'], [120, 186], false, 24) : '');
  }
  A.jouer({
    cle: 'metiers-progres', id: 'machine', titre: 'La machine qui fait peur', de: 'de Lina', retour: 'La ville', scene: scene,
    etonne: { s: 'debut', t: 'Lina a mal au genou. Inès doit prendre une image de l’intérieur, avec cette machine. Cela ne fait pas mal. Mais Lina ne veut pas s’allonger.' },
    pari: { q: 'À ton avis, pourquoi ?', choix: [['Elle fait un caprice', 'Tu avais parié sur un caprice. En fait, elle a peur.'], ['Elle a peur de quelque chose', 'Tu avais parié sur la peur. Et maintenant, tu sais de quoi.'], ['Elle s’ennuie', 'Tu avais parié sur l’ennui. En fait, elle a peur.']] },
    regarde: { s: 'debut', t: 'Regarde bien. Touche les deux loupes.', points: [[118, 206, 'Lina se bouche les oreilles.', 'Lina'], [300, 138, 'Un grand trou noir. Et la machine tape très fort : TAC TAC TAC !', 'la machine']] },
    demande: { s: 'demande', q: 'Inès s’accroupit. Que demande-t-elle ?', choix: [['Qu’est-ce qui te gêne ?', 'Lina chuchote : « Elle va m’avaler. Et elle fait TAC TAC. »', 1, 'ouvre'], ['Tu as bientôt fini ?', 'Lina baisse la tête. Elle ne dit plus rien. Cette question ne cherche pas à savoir.', 0, 'ferme']] },
    place: { s: 'place', bouton: 'Me mettre à sa place', t: 'Voilà la machine, vue par Lina. Pour Inès, c’est un outil. Pour elle, c’est une bouche.' },
    decide: { s: 'demande', q: 'Que ferais-tu, à la place d’Inès ?', choix: [
      ['La tenir pour aller vite', 'Lina bouge, l’image est toute floue. Il faut recommencer. Aller vite a pris plus de temps.', 0, 'force'],
      ['Faire passer le doudou d’abord', 'Le doudou entre, ça fait TAC TAC, et il ressort. Lina essaie à son tour. Elle ne bouge pas : l’image est nette !', 1, 'doudou'],
      ['Dire : « Rentre chez toi »', 'Lina est soulagée. Mais son genou fait toujours mal, et personne ne sait pourquoi. Comprendre sa peur ne suffit pas.', 0, 'maison']] },
    vrai: { s: 'vrai', q: 'Doug Dietz dessinait ces machines, en Amérique. Un jour, il voit une petite fille pleurer devant la sienne. Que change-t-il ?', choix: ['Le moteur', 'Le décor et l’histoire', 'La taille du trou'], bon: 1, apres: 'apres',
      t: 'La machine reste la même. Mais à l’hôpital pour enfants de Pittsburgh, elle devient un bateau de pirates, ou une fusée. Une petite fille a même demandé à revenir le lendemain !', doute: 'La première salle décorée a ouvert vers 2005. Doug Dietz a d’abord écouté des enfants.' },
    fin: 'fin', relie: 'Construire un pont ou un jeu, c’est pareil : on demande à ceux qui vont s’en servir.'
  });
})(typeof window === 'undefined' ? globalThis.Autre : window.Autre);
