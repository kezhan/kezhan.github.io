// Le phare et les ombres : les silhouettes des objets et les défis des deux âges.
// Les défis de miroirs (type 'banc') et du prisme portent une solution ; node jeu-lumiere/verifier.js la rejoue avec
// le calcul du jeu (lumiere.js) et cherche toutes les autres.
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) module.exports = fabrique(require('./lumiere.js')); else racine.Defis = fabrique(racine.Lum);
})(this, function (Lum) {
  'use strict';

  /* ------------------------------------------------------------------ silhouettes
     Repère de l'objet : origine au pied, y vers le haut. 'e' : ellipse (cx, cy, rx, ry, rotation°), 'p' : polygone.
     corps : ce qui arrête la lumière (et fait l'ombre) ; details : dessinés seulement sur l'objet en couleur. */
  var FORMES = {
    lapin: { nom: 'le lapin', du: 'du lapin', lui: 'lui', indice: 'Regarde les deux longues oreilles.', corps: [
      ['e', -18, 6, 16, 8, 0, '#e4d6bd'], ['e', 18, 6, 16, 8, 0, '#e4d6bd'], ['e', 34, 26, 10, 10, 0, '#fffaf0'],
      ['e', 0, 38, 34, 38, 0, '#f6ecd9'], ['e', -12, 126, 8.5, 27, 8, '#f6ecd9'], ['e', 12, 126, 8.5, 27, -8, '#f6ecd9'], ['e', 0, 88, 27, 24, 0, '#f6ecd9']
    ], details: [['e', -12, 126, 3.6, 18, 8, '#f3a7b5'], ['e', 12, 126, 3.6, 18, -8, '#f3a7b5'], ['e', -10, 92, 3.4, 4, 0, '#2a2140'], ['e', 10, 92, 3.4, 4, 0, '#2a2140'], ['e', 0, 83, 3.4, 2.5, 0, '#e9819a'], ['e', 0, 34, 18, 22, 0, '#fffaf0']] },
    chat: { nom: 'le chat', du: 'du chat', lui: 'lui', indice: 'Regarde les oreilles pointues et la queue.', corps: [
      ['p', [[24, 12], [50, 18], [62, 44], [56, 72], [45, 70], [50, 46], [42, 30], [22, 28]], '#e08a3c'],
      ['e', -14, 5, 13, 7, 0, '#e08a3c'], ['e', 14, 5, 13, 7, 0, '#e08a3c'], ['e', 0, 36, 32, 36, 0, '#f0a04b'],
      ['p', [[-26, 92], [-23, 124], [-5, 104]], '#f0a04b'], ['p', [[26, 92], [23, 124], [5, 104]], '#f0a04b'], ['e', 0, 84, 28, 23, 0, '#f0a04b']
    ], details: [['p', [[-21, 98], [-20, 114], [-11, 103]], '#f7c9a0'], ['p', [[21, 98], [20, 114], [11, 103]], '#f7c9a0'], ['e', -10, 87, 3.6, 4.4, 0, '#2a2140'], ['e', 10, 87, 3.6, 4.4, 0, '#2a2140'], ['e', 0, 78, 3.2, 2.4, 0, '#c2543f'], ['e', 0, 30, 17, 22, 0, '#fbdcb6']] },
    ours: { nom: 'le nounours', du: 'du nounours', lui: 'lui', indice: 'Regarde les petites oreilles rondes.', corps: [
      ['e', -20, 7, 17, 10, 0, '#a2683d'], ['e', 20, 7, 17, 10, 0, '#a2683d'], ['e', -38, 52, 11, 21, 22, '#a2683d'], ['e', 38, 52, 11, 21, -22, '#a2683d'],
      ['e', 0, 40, 38, 40, 0, '#b9794a'], ['e', -24, 117, 11.5, 11.5, 0, '#b9794a'], ['e', 24, 117, 11.5, 11.5, 0, '#b9794a'], ['e', 0, 95, 30, 26, 0, '#b9794a']
    ], details: [['e', -24, 117, 5.5, 5.5, 0, '#e2b48a'], ['e', 24, 117, 5.5, 5.5, 0, '#e2b48a'], ['e', 0, 36, 22, 25, 0, '#e2b48a'], ['e', 0, 88, 13, 10, 0, '#e2b48a'], ['e', -11, 100, 3.4, 4, 0, '#2a2140'], ['e', 11, 100, 3.4, 4, 0, '#2a2140'], ['e', 0, 92, 4.4, 3.2, 0, '#2a2140']] },
    maison: { nom: 'la maison', du: 'de la maison', lui: 'elle', indice: 'Regarde le toit pointu et la cheminée.', corps: [
      ['p', [[22, 80], [38, 80], [38, 120], [22, 120]], '#b8564a'], ['p', [[-45, 0], [45, 0], [45, 62], [-45, 62]], '#efd3ab'], ['p', [[-58, 58], [0, 114], [58, 58]], '#d9614f']
    ], details: [['p', [[-10, 0], [10, 0], [10, 34], [-10, 34]], '#8a5a3c'], ['p', [[-36, 28], [-18, 28], [-18, 46], [-36, 46]], '#8fd0ff'], ['p', [[18, 28], [36, 28], [36, 46], [18, 46]], '#8fd0ff'], ['e', 6, 16, 2, 2, 0, '#ffd24d']] },
    sapin: { nom: 'le sapin', du: 'du sapin', lui: 'lui', indice: 'Regarde les branches pointues.', corps: [
      ['p', [[-8, 0], [8, 0], [8, 24], [-8, 24]], '#8a5a3c'], ['p', [[-52, 20], [52, 20], [0, 72]], '#2f8f6b'], ['p', [[-41, 52], [41, 52], [0, 102]], '#39a57c'], ['p', [[-29, 84], [29, 84], [0, 134]], '#45b98b']
    ], details: [['e', -20, 30, 4, 4, 0, '#ffd24d'], ['e', 16, 40, 4, 4, 0, '#ff7f6e'], ['e', -8, 64, 4, 4, 0, '#8fd0ff'], ['e', 10, 92, 4, 4, 0, '#ffd24d']] },
    canard: { nom: 'le canard', du: 'du canard', lui: 'lui', indice: 'Regarde le bec.', corps: [
      ['e', 2, 4, 17, 5, 0, '#f08a3c'], ['p', [[-34, 46], [-62, 66], [-28, 58]], '#f2c53d'], ['e', 0, 34, 42, 28, 0, '#ffd95a'],
      ['p', [[42, 82], [68, 75], [42, 68]], '#f08a3c'], ['e', 26, 78, 20, 19, 0, '#ffd95a']
    ], details: [['e', -6, 36, 22, 14, -8, '#f2c53d'], ['e', 31, 83, 3.4, 4, 0, '#2a2140']] },
    disque: { nom: 'le disque', du: 'du disque', corps: [
      ['e', 0, 2.5, 22, 5, 0, '#6b7396'], ['p', [[-2.5, 0], [2.5, 0], [2.5, 64], [-2.5, 64]], '#8d96bd'], ['e', 0, 110, 49, 49, 0, '#ff8f6b']
    ], details: [['e', 0, 110, 36, 36, 0, '#ffa98a'], ['e', 0, 110, 4, 4, 0, '#c9563a']] }
  };
  function polygone(f, dz, dy, ech) {        // une forme ['e'|'p', ...] en polygone [[z, y], ...]
    var pts = [], k, n = 22;
    ech = ech || 1;
    if (f[0] === 'p') pts = f[1].map(function (q) { return [q[0], q[1]]; });
    else {
      var r = (f[5] || 0) * Math.PI / 180, c = Math.cos(r), s = Math.sin(r);
      for (k = 0; k < n; k++) { var t = k / n * 2 * Math.PI, x = f[3] * Math.cos(t), y = f[4] * Math.sin(t); pts.push([f[1] + x * c - y * s, f[2] + x * s + y * c]); }
    }
    var aire = 0;                            // tous les polygones tournent dans le même sens : leur réunion se remplit d'un seul geste
    for (k = 0; k < pts.length; k++) { var q1 = pts[k], q2 = pts[(k + 1) % pts.length]; aire += q1[0] * q2[1] - q2[0] * q1[1]; }
    if (aire < 0) pts.reverse();
    return pts.map(function (q) { return [q[0] * ech + (dz || 0), q[1] * ech + (dy || 0)]; });
  }
  function silhouette(nom, dz, dy, ech) { return FORMES[nom].corps.map(function (f) { return polygone(f, dz, dy, ech); }); }

  /* ------------------------------------------------------------------ défis
     Chaque défi est un modèle : D.tirer(modele) en fait une partie, jamais tout à fait la même (objet, étoile, heure,
     question, ordre des réponses, angle de départ des miroirs, table retournée de gauche à droite…).
     Dans les textes, {le} {Le} {du} {lui} désignent l'objet tiré, {h} l'heure, {gauche} le côté après retournement. */
  var REFLEXION = 'Loi de la réflexion : l’angle d’arrivée (i, l’angle d’incidence) est égal à l’angle de départ (r, l’angle de réflexion). On les mesure à partir de la droite en pointillé, perpendiculaire au miroir.';
  var D = { FORMES: FORMES, polygone: polygone, silhouette: silhouette, LAT: 47 };

  D['4'] = [
    { type: 'theatre', titre: 'À qui est l’ombre ?', dire: 'Regarde l’ombre sur le drap. À qui est-elle ?',
      objet: 'lapin', objets: ['lapin', 'maison', 'sapin'], choix: ['maison', 'lapin', 'sapin'],
      bravo: 'Oui, c’est l’ombre {du} ! {Le} arrête la lumière de la lampe : derrière {lui}, il y a son ombre.' },
    { type: 'piece', titre: 'La grande ombre', dire: 'Glisse la lampe. Fais grandir l’ombre jusqu’à l’étoile !',
      objet: 'ours', objets: ['ours', 'chat', 'lapin'], bouge: 'lampe', lampe: 440, pose: 150, etoile: 232, agrandi: [2, 2.3, 2.6], marge: 20,
      aides: { petit: 'L’ombre est encore trop petite. Approche la lampe {du}.', grand: 'L’ombre dépasse l’étoile. Recule un peu la lampe.' },
      bravo: 'Quand la lampe est tout près {du}, son ombre est très grande !' },
    { type: 'piece', titre: 'La petite ombre', dire: 'Glisse la lampe. Fais une petite ombre, jusqu’à l’étoile !',
      objet: 'sapin', objets: ['sapin', 'maison'], bouge: 'lampe', lampe: 228, pose: 150, etoile: 182, agrandi: [1.55, 1.7, 1.85], marge: 14,
      aides: { petit: 'L’ombre est trop petite maintenant. Approche un peu la lampe.', grand: 'L’ombre est encore trop grande. Éloigne la lampe {du}.' },
      bravo: 'Quand la lampe est loin {du}, son ombre est plus petite.' },
    { type: 'banc', titre: 'Le miroir', dire: 'Tourne le miroir. Envoie la lumière sur la lanterne de Plume !',
      lampe: { x: 110, y: 470, a: 0 }, miroirs: [{ x: 720, y: 470, l: 150, a: 12 }], murs: [], cible: { x: 720, y: 150, r: 52 }, solution: [135],
      aides: { defaut: 'La lumière rebondit sur le miroir, comme une balle sur un mur. Tourne le miroir tout doucement pour l’envoyer sur la lanterne.' },
      bravo: 'Bravo ! La lumière rebondit sur le miroir et arrive sur la lanterne. Avec un vrai miroir, n’envoie jamais la lumière dans les yeux !' },
    { type: 'matiere', titre: 'Derrière le panneau', dire: 'Quel panneau laisse le mieux passer la lumière jusqu’à Plume ?',
      mode: 'choisir', but: 'net', panneaux: ['carton', 'calque', 'vitre'],
      aides: { carton: 'Le carton arrête la lumière. Derrière lui, il y a de l’ombre.', calque: 'Le papier calque laisse passer un peu de lumière, toute douce. Cherche un panneau à travers lequel on voit bien !' },
      bravo: 'La vitre laisse passer la lumière : on dit qu’elle est transparente.' },
    { type: 'matiere', titre: 'Chut, Plume dort', dire: 'Plume veut dormir. Choisis le panneau qui arrête la lumière.',
      mode: 'choisir', but: 'ombre', panneaux: ['vitre', 'carton', 'calque'],
      aides: { vitre: 'La lumière traverse la vitre. Plume est encore éclairée !', calque: 'Le papier calque laisse encore passer un peu de lumière.' },
      bravo: 'Le carton arrête la lumière. Plume dort bien, à l’ombre.' },
    { type: 'terre', titre: 'Le jour et la nuit', dire: 'Tourne la Terre pour faire la nuit sur la maison de Plume.',
      etapes: [{ but: 'nuit', bravo: 'C’est la nuit ! Le Soleil n’éclaire plus la maison.', dire: 'Maintenant, tourne encore la Terre pour faire revenir le jour.' }, { but: 'jour' }],
      aides: { nuit: 'La maison est encore du côté du Soleil. Tourne la Terre pour l’emmener de l’autre côté.', jour: 'La maison est encore du côté sombre. Tourne la Terre pour la ramener vers le Soleil.' },
      bravo: 'La Terre tourne comme une toupie. Du côté du Soleil, c’est le jour. De l’autre côté, c’est la nuit. Et dehors, on ne regarde jamais le Soleil en face : il abîme les yeux !' },
    { type: 'theatre', titre: 'Encore une ombre', dire: 'Regarde bien cette ombre. À qui est-elle ?',
      objet: 'chat', objets: ['chat', 'ours'], choix: ['ours', 'chat', 'lapin'],
      bravo: 'Oui, c’est l’ombre {du} ! L’ombre montre son contour, mais pas ses yeux ni ses couleurs.' },
    { type: 'banc', titre: 'Derrière le mur', dire: 'Plume est cachée derrière le mur. Tourne le miroir pour l’éclairer !',
      lampe: { x: 150, y: 100, a: 90 }, miroirs: [{ x: 150, y: 470, l: 150, a: 0 }], murs: [{ x: 380, y: 0, w: 56, h: 300 }], cible: { x: 700, y: 430, r: 52 }, solution: [42.9],
      aides: { mur: 'La lumière va tout droit : elle ne traverse pas le mur. Tourne le miroir pour passer dessous.', defaut: 'La lumière rebondit sur le miroir. Tourne-le tout doucement pour l’envoyer vers Plume.' },
      bravo: 'Bravo ! La lumière va toujours tout droit. Le miroir la renvoie dans une autre direction.' },
    { type: 'piece', titre: '{Le} voyage', dire: 'Cette fois, glisse {le}. Fais grandir son ombre jusqu’à l’étoile !',
      objet: 'canard', objets: ['canard', 'chat', 'ours'], bouge: 'objet', lampe: 440, pose: 90, etoile: 200, agrandi: [2.6, 3, 3.4], marge: 20,
      aides: { petit: 'L’ombre est trop petite. Approche {le} de la lampe.', grand: 'L’ombre dépasse l’étoile. Éloigne un peu {le} de la lampe.' },
      bravo: 'Plus {le} est près de la lampe, plus son ombre est grande !' }
  ];

  D['7'] = [
    { type: 'banc', titre: 'Le rayon rebondit', dire: 'Tourne le miroir pour que le rayon arrive sur la lanterne de Plume.',
      lampe: { x: 100, y: 120, a: 20 }, miroirs: [{ x: 664, y: 325, l: 140, a: 150 }], murs: [{ x: 150, y: 300, w: 210, h: 36 }], cible: { x: 330, y: 530, r: 34 }, solution: [84.2],
      aides: { mur: 'Le rayon va en ligne droite et s’arrête sur le mur. Change l’angle du miroir.', defaut: 'Regarde les deux angles : ils sont toujours égaux. Tourne le miroir pour viser la lanterne.' },
      bravo: REFLEXION },
    { type: 'piece', titre: 'L’ombre grandit', dire: 'Le disque mesure 20 cm. Déplace-le pour que son ombre mesure {but1} cm de large.',
      objet: 'disque', bouge: 'objet', mesure: true, lampe: 441, pose: 98, cm: 4.9, largeur: 20, suites: [[40, 60], [60, 40], [40, 100]],
      etapes: [{ but: 40, dire: 'Et maintenant, fais une ombre de {but2} cm de large.' }, { but: 60 }],
      aides: { petit: 'L’ombre est trop petite. Approche le disque de la lampe : il arrête alors plus de lumière.', grand: 'L’ombre est trop grande. Éloigne le disque de la lampe.' },
      bravo: 'Plus l’objet est près de la lampe, plus son ombre est grande. À mi-chemin entre la lampe et le mur, elle est 2 fois plus large ; au tiers du chemin, 3 fois.' },
    { type: 'banc', titre: 'Deux miroirs', dire: 'Le rayon doit rebondir sur les deux miroirs avant d’arriver sur la lanterne.',
      lampe: { x: 90, y: 500, a: 0 }, miroirs: [{ x: 820, y: 500, l: 130, a: 80 }, { x: 420, y: 120, l: 130, a: 10 }], murs: [{ x: 640, y: 260, w: 360, h: 36 }], cible: { x: 900, y: 150, r: 34 }, solution: [111.8, 113.6],
      aides: { mur: 'Le rayon s’arrête sur le mur. Règle d’abord le premier miroir pour atteindre le second.', defaut: 'Procède par étapes : vise le second miroir avec le premier, puis la lanterne avec le second.' },
      bravo: 'À chaque miroir, le rayon repart avec le même angle qu’à l’arrivée. C’est ainsi qu’on guide la lumière.' },
    { type: 'matiere', titre: 'Transparent, translucide, opaque', dire: 'Observe la lumière derrière chaque matière, puis range-la dans la bonne famille.',
      mode: 'classer', objets: ['vitre', 'carton', 'calque', 'eau', 'bois', 'depoli'],
      regles: { transparent: 'Transparent : la lumière traverse et on voit nettement à travers.', translucide: 'Translucide : une partie de la lumière traverse, mais elle est diffusée dans toutes les directions. On ne voit pas nettement à travers.', opaque: 'Opaque : la lumière ne traverse pas. Derrière, il y a une ombre.' },
      bravo: 'Transparent : on voit nettement à travers. Translucide : la lumière passe, mais brouillée. Opaque : la lumière est arrêtée, il y a une ombre.' },
    { type: 'soleil', titre: 'L’ombre du bâton', dire: 'Déplace le Soleil dans le ciel pour que l’ombre du bâton soit la plus courte possible.',
      mode: 'baton', depart: 8, departs: [7.6, 8.2, 8.8, 15.2, 15.8, 16.4], fois: [2, 3],
      etapes: [{ but: 'courte', bravo: 'En France, à midi solaire, le Soleil est au plus haut dans le ciel, vers le sud : l’ombre est la plus courte et pointe vers le nord.', dire: 'Maintenant, fais une ombre {fois} fois plus longue que le bâton.' }, { but: 'fois', fois: 2 }],
      aides: { courte: 'L’ombre raccourcit quand le Soleil monte. Cherche le moment où il est le plus haut.', fois: 'Plus le Soleil est bas, plus l’ombre est longue. Regarde le nombre affiché en haut de l’image : il doit être {fois}.' },
      bravo: 'Le matin, le Soleil est du côté est et l’ombre part vers l’ouest ; le soir, c’est l’inverse. En réalité, c’est la Terre qui tourne sur elle-même. Dehors, regarde l’ombre, jamais le Soleil : il abîme les yeux.' },
    { type: 'soleil', titre: 'Le cadran solaire', dire: 'Le triangle doré s’appelle le style. Déplace le Soleil pour que son ombre indique {h} h sur le cadran.',
      mode: 'cadran', depart: 8.5, heures: [9, 10, 14, 15, 16], questions: [8, 9, 10, 11, 13, 14, 15, 16],
      etapes: [{ but: 15, bravo: '{h} h ! {moment}', dire: 'Le Soleil a bougé. Quelle heure lit-on maintenant sur le cadran ?' }, { question: 10, choix: [8, 10, 14] }],
      aides: { cadran: 'Le matin, l’ombre est du côté ouest ; l’après-midi, du côté est. Amène-la sur le trait marqué {h}.', lecture: 'Suis l’ombre jusqu’au bord du cadran et lis le nombre le plus proche. {indice}' },
      matin: 'Le matin, le Soleil est à l’est : l’ombre pointe du côté ouest.', soir: 'L’après-midi, le Soleil est passé à l’ouest : l’ombre pointe du côté est.',
      indices: { matin: 'Le Soleil est encore à l’est : c’est le matin.', soir: 'Le Soleil est passé à l’ouest : c’est l’après-midi.' },
      bravo: 'L’ombre du style avance avec les heures : elle sert d’aiguille. Le style est penché vers l’étoile Polaire, comme l’axe de la Terre ; ainsi le cadran reste juste toute l’année. Il donne l’heure solaire : en France, la montre avance d’environ une heure en hiver et deux heures en été.' },
    { type: 'banc', titre: 'Le labyrinthe', dire: 'Deux miroirs et des murs : trouve le chemin du rayon jusqu’à la lanterne.',
      lampe: { x: 500, y: 60, a: 90 }, miroirs: [{ x: 500, y: 520, l: 130, a: 0 }, { x: 120, y: 300, l: 130, a: 150 }], murs: [{ x: 660, y: 380, w: 40, h: 130 }, { x: 250, y: 90, w: 36, h: 120 }], cible: { x: 880, y: 300, r: 34 }, solution: [150, 105],
      aides: { mur: 'Le rayon bute sur un mur : la lumière ne contourne pas les obstacles. Essaie de passer par l’autre miroir.', defaut: 'Envoie d’abord le rayon vers le miroir de {gauche}, puis règle celui-ci.' },
      bravo: 'La lumière se propage en ligne droite. Pour contourner un obstacle, il faut la faire rebondir. Attention : ne vise jamais les yeux avec une lampe, et ne joue jamais avec un laser.' },
    { type: 'prisme', titre: 'Le prisme', dire: 'Tourne le prisme de verre pour que la lumière le traverse et arrive sur l’écran.',
      lampe: { x: 90, y: 410, a: -28 }, prisme: { x: 440, y: 240, c: 170, a: 62 }, ecran: { x: 800, y1: 290, y2: 570 }, solution: 2, depart: [40, 85],
      etapes: [{ but: 'ecran', bravo: 'La lumière blanche ressort du prisme étalée en couleurs : rouge, orange, jaune, vert, bleu, indigo, violet. On passe de l’une à l’autre petit à petit.', dire: 'Regarde bien l’écran. Quelle couleur est la {sens} déviée par le prisme ?' }, { question: 'violet', choix: ['rouge', 'vert', 'violet'] }],
      aides: { ecran: 'Le rayon change de direction en entrant dans le verre, puis en sortant. Tourne le prisme jusqu’à ce que les couleurs sortent vers l’écran.', totale: 'Ici, la lumière rebondit à l’intérieur du verre et ressort par une autre face. Tourne encore un peu le prisme.' },
      questions: {
        plus: { question: 'violet', aides: { rouge: 'Le rouge est celui qui change le moins de direction : il reste le plus près du chemin de départ, en pointillé.', vert: 'Le vert est au milieu. Cherche la couleur tout au bout, la plus éloignée du chemin de départ, en pointillé.' } },
        moins: { question: 'rouge', aides: { violet: 'Le violet est celui qui change le plus de direction : il est le plus loin du chemin de départ, en pointillé.', vert: 'Le vert est au milieu. Cherche la couleur la plus proche du chemin de départ, en pointillé.' } } },
      bravo: 'Cette lumière blanche, comme celle du Soleil, est un mélange de couleurs. En entrant dans le verre, puis en sortant, elle change de direction : c’est la réfraction. Le violet est le plus dévié, le rouge le moins. Les gouttes de pluie séparent de la même façon la lumière du Soleil : c’est l’arc-en-ciel.' },
    { type: 'banc', titre: 'Trois miroirs', dire: 'Trois miroirs à régler : fais descendre le rayon jusqu’à la lanterne de Plume.',
      lampe: { x: 80, y: 80, a: 0 }, miroirs: [{ x: 890, y: 80, l: 130, a: 45 }, { x: 300, y: 290, l: 130, a: 30 }, { x: 760, y: 470, l: 130, a: 150 }],
      murs: [{ x: 0, y: 170, w: 300, h: 24 }, { x: 620, y: 250, w: 380, h: 24 }, { x: 300, y: 440, w: 300, h: 24 }], cible: { x: 430, y: 545, r: 34 }, solution: [80.2, 90.9, 94.3],
      aides: { mur: 'Le rayon s’arrête sur une étagère. Règle les miroirs un par un, dans l’ordre où la lumière les rencontre.', defaut: 'Un miroir à la fois : le premier vise le deuxième, le deuxième vise le troisième, le troisième vise la lanterne.' },
      bravo: 'Trois réflexions, et à chaque fois l’angle de départ est égal à l’angle d’arrivée. Un périscope guide la lumière de cette façon, avec deux miroirs.' },
    { type: 'lune', titre: 'Les phases de la Lune', dire: 'On regarde d’au-dessus : le Soleil éclaire la Terre et la Lune. Déplace la Lune autour de la Terre pour voir la pleine Lune.',
      depart: 40, departs: [40, 115, 245, 320], quartiers: [90, 270],
      etapes: [
        { but: 180, bravo: 'Pleine Lune : la Lune est à l’opposé du Soleil. Depuis la Terre, on voit toute sa moitié éclairée. Son orbite est un peu penchée : presque toujours, elle passe au-dessus ou au-dessous de l’ombre de la Terre.', dire: 'Maintenant, place la Lune pour voir le {quartier} quartier.' },
        { but: 90, bravo: '{Quartier} quartier : depuis la Terre, on ne voit que la moitié de la moitié éclairée. En France, c’est le côté {cote}.', dire: 'Pour finir, place la Lune pour avoir la nouvelle Lune.' },
        { but: 0 }],
      aides: { 180: 'Pour voir toute la face éclairée, la Lune doit être de l’autre côté de la Terre par rapport au Soleil.',
        90: 'Au premier quartier, la Lune a fait un quart de tour depuis la nouvelle Lune. Suis le sens de la flèche et regarde le dessin « Vue depuis la Terre ».',
        270: 'Au dernier quartier, la Lune a fait trois quarts de tour depuis la nouvelle Lune. Suis le sens de la flèche et regarde le dessin « Vue depuis la Terre ».',
        0: 'À la nouvelle Lune, la Lune est entre la Terre et le Soleil : elle nous montre sa moitié non éclairée.' },
      bravo: 'Le Soleil éclaire toujours une moitié de la Lune. Selon sa place autour de la Terre, on voit plus ou moins cette moitié : ce sont les phases. Elles ne viennent pas de l’ombre de la Terre. Un cycle dure environ 29 jours et demi.' }
  ];

  /* ------------------------------------------------------------------ règles : quand un défi est-il réussi ?
     Le jeu et le script de vérification posent la question ici, avec les calculs de lumiere.js. */
  D.PIECE = { lampe: [215, 450], objet: [60, 330], mesure: [49, 353] };
  D.MATIERE = { lampe: { x: 130, y: 300 }, panneau: { x: 470, y1: 215, y2: 385 }, cible: { x: 800, y: 300 } };
  D.SOLEIL = { heures: [6.7, 17.3], baton: 60, style: 78 };
  // déclinaison du Soleil à une étape (0 : équinoxe) et heures où il est assez haut pour jouer
  D.decl = function (defi, etape) { var e = defi.etapes[etape]; return e && e.decl || 0; };
  D.heures = function (defi, etape) {
    var a = D.SOLEIL.heures[0], b = D.SOLEIL.heures[1], d = D.decl(defi, etape);
    if (d < 0) { while (Lum.soleil(a, D.LAT, d).U < 0.08) a += 0.1; b = 24 - a; }
    return [a, b];
  };
  D.regles = {
    banc: function (defi, angles) {
      var sc = { lampe: defi.lampe, murs: defi.murs, cible: defi.cible, miroirs: defi.miroirs.map(function (m, k) { return { x: m.x, y: m.y, l: m.l, a: angles ? angles[k] : m.a }; }) };
      var r = Lum.tracer(sc); r.gagne = r.cible; return r;
    },
    // pos = { lampe, pose } : distances au mur de la lampe et de l'objet
    piece: function (defi, etape, pos) {
      var S = { p: pos.lampe, z: 0, y: defi.mesure ? 110 : 50 }, o = Lum.ombre(S, pos.pose, silhouette(defi.objet)), b = Lum.etendue(o.mur);
      var r = { S: S, ombre: o, k: o.k, haut: b.y1, gauche: b.z0, droite: b.z1 };
      if (defi.mesure) {
        r.cm = defi.largeur * o.k; r.dObjet = (pos.lampe - pos.pose) / defi.cm; r.dMur = pos.lampe / defi.cm;
        r.but = defi.etapes[etape].but; r.ecart = Math.round(r.cm) - r.but;
      } else { r.but = defi.etoile; r.ecart = Math.abs(r.haut - defi.etoile) <= defi.marge ? 0 : r.haut - defi.etoile; }
      r.gagne = r.ecart === 0;
      return r;
    },
    matiere: function (matiere) { return Lum.traverse(D.MATIERE.lampe, D.MATIERE.cible, { x: D.MATIERE.panneau.x, y1: D.MATIERE.panneau.y1, y2: D.MATIERE.panneau.y2, matiere: matiere }); },
    // a : angle de la maison sur la Terre vue de dessus ; le Soleil est à gauche (180°)
    terre: function (but, a) { var e = Lum.eclairement(a, 180); return { e: e, gagne: but === 'nuit' ? e < -0.3 : e > 0.3 }; },
    soleil: function (defi, etape, h) {
      var s = Lum.soleil(h, D.LAT, D.decl(defi, etape)), but = defi.etapes[etape].but, r = { s: s };
      if (defi.mode === 'baton') {
        r.ombre = Lum.ombreBaton(defi.baton || D.SOLEIL.baton, s); r.rapport = r.ombre.longueur / (defi.baton || D.SOLEIL.baton);
        var fois = defi.etapes[etape].fois || 2;
        r.gagne = but === 'courte' ? Math.abs(h - 12) <= 0.3 : Math.abs(r.rapport - fois) <= 0.05 * fois;
      } else {
        r.ombre = Lum.ombreStyle(D.SOLEIL.style, D.LAT, s);
        r.gagne = typeof but === 'number' && Lum.ecartAngle(r.ombre.angle, Lum.ligneHoraire(but, D.LAT)) <= 2.5;
      }
      return r;
    },
    prisme: function (defi, a) {
      if (defi.mode === 'renvoi') { var v = Lum.renvoi({ lampe: defi.lampe, prisme: { x: defi.prisme.x, y: defi.prisme.y, c: defi.prisme.c, a: a } }, defi.cible); v.gagne = v.ok; return v; }
      var r = Lum.spectre({ lampe: defi.lampe, prisme: { x: defi.prisme.x, y: defi.prisme.y, c: defi.prisme.c, a: a }, ecran: defi.ecran });
      r.gagne = r.ok && r.etale >= 14; return r;
    },
    lune: function (but, e) { var r = Lum.lune(e); r.gagne = Lum.ecartAngle(e, but) <= 12; return r; }
  };
  /* ------------------------------------------------------------------ tirage d'une partie
     alea : une fonction qui rend un nombre de [0, 1[ (Math.random par défaut ; le script de vérification en donne une
     à graine pour rejouer les mêmes tirages). Le modèle n'est jamais modifié. */
  function melange(t, alea) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var k = Math.floor(alea() * (i + 1)), x = t[i]; t[i] = t[k]; t[k] = x; } return t; }
  function pris(t, alea) { return t[Math.floor(alea() * t.length)]; }
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function ecartMiroir(a, b) { var d = Math.abs(a - b) % 180; return d > 90 ? 180 - d : d; }
  function retourne(d) {                     // la table vue dans un miroir : la gauche devient la droite
    function ang(a) { return Math.round((((180 - a) % 180 + 180) % 180) * 10) / 10; }
    d.lampe = { x: Lum.W - d.lampe.x, y: d.lampe.y, a: 180 - d.lampe.a };
    d.miroirs.forEach(function (m) { m.x = Lum.W - m.x; m.a = ang(m.a); });
    d.murs.forEach(function (m) { m.x = Lum.W - m.x - m.w; });
    d.cible.x = Lum.W - d.cible.x;
    d.solution = d.solution.map(ang);
  }
  D.tirer = function (modele, alea) {
    alea = alea || Math.random;
    var d = JSON.parse(JSON.stringify(modele)), mots = {}, k, n, a, essai;
    if (d.objets && d.type !== 'matiere') {
      d.objet = pris(d.objets, alea);
      var f = FORMES[d.objet]; mots.le = f.nom; mots.Le = maj(f.nom); mots.du = f.du; mots.lui = f.lui;
    }
    if (modele.preparer) modele.preparer(d, mots, alea);
    if (modele.preparer && d.type !== 'banc') { /* la troisième série tire elle-même ses nombres */ }
    else if (d.type === 'theatre') d.choix = melange(d.choix, alea);
    else if (d.type === 'piece' && d.agrandi) {
      // l'étoile est posée à la hauteur de l'ombre agrandie k fois (la lampe est à 50 de haut)
      d.etoile = Math.round(50 + (Lum.etendue(silhouette(d.objet)).y1 - 50) * pris(d.agrandi, alea));
    } else if (d.type === 'piece' && d.suites) {
      var suite = pris(d.suites, alea);
      d.etapes.forEach(function (e, i) {
        e.but = suite[i]; mots['but' + (i + 1)] = suite[i];
        var fois = suite[i] / d.largeur, ou = fois === 2 ? 'à mi-chemin entre la lampe et le mur' : fois === 3 ? 'au tiers du chemin entre la lampe et le mur' : 'au cinquième du chemin entre la lampe et le mur';
        if (i < d.etapes.length - 1) e.bravo = suite[i] + ' cm : le disque est ' + ou + ', son ombre est ' + fois + ' fois plus large que lui.';
      });
    } else if (d.type === 'banc') {
      if (alea() < 0.5) { retourne(d); mots.gauche = 'droite'; } else mots.gauche = 'gauche';
      // angle de départ de chaque miroir : loin de la solution, et le défi n'est pas gagné d'avance (ni presque gagné)
      for (essai = 0; essai < 40; essai++) {
        var angles = d.miroirs.map(function (m, i) { do { a = Math.floor(alea() * 36) * 5; } while (ecartMiroir(a, d.solution[i]) < 30); return a; }), libre = true;
        for (k = 0; k < d.miroirs.length && libre; k++) for (n = -8; n <= 8 && libre; n += 2) { var essaiA = angles.slice(); essaiA[k] += n; if (D.regles.banc(d, essaiA).gagne) libre = false; }
        if (libre) { d.miroirs.forEach(function (m, i) { m.a = angles[i]; }); break; }
      }
    } else if (d.type === 'matiere') {
      if (d.panneaux) d.panneaux = melange(d.panneaux, alea);
      if (d.objets) d.objets = melange(d.objets, alea);
    } else if (d.type === 'soleil' && d.mode === 'baton') {
      d.depart = pris(d.departs, alea); d.etapes[1].fois = mots.fois = pris(d.fois, alea);
    } else if (d.type === 'soleil') {
      var h = pris(d.heures, alea), q, autres;
      d.etapes[0].but = mots.h = h; d.depart = h > 12 ? 8.5 : 15.5; mots.moment = h > 12 ? d.soir : d.matin;
      do { q = pris(d.questions, alea); } while (q === h);
      // la bonne heure, sa jumelle de l'autre demi-journée (même longueur d'ombre, de l'autre côté) et une voisine
      autres = [24 - q, q + (q === 8 || q === 13 || (q !== 11 && q !== 16 && alea() < 0.5) ? 2 : -2)];
      d.etapes[1].question = q; d.etapes[1].choix = [q].concat(autres).sort(function (x, y) { return x - y; });
      mots.indice = q < 12 ? d.indices.matin : d.indices.soir;
    } else if (d.type === 'prisme') {
      d.prisme.a = Math.round(d.depart[0] + alea() * (d.depart[1] - d.depart[0]));
      var sens = alea() < 0.5 ? 'plus' : 'moins', qu = d.questions[sens];
      mots.sens = sens; d.etapes[1].question = qu.question; d.etapes[1].choix = melange(d.etapes[1].choix, alea);
      for (k in qu.aides) d.aides[k] = qu.aides[k];
    } else if (d.type === 'lune') {
      d.depart = pris(d.departs, alea); d.etapes[1].but = pris(d.quartiers, alea);
      var premier = d.etapes[1].but === 90;
      mots.quartier = premier ? 'premier' : 'dernier'; mots.Quartier = maj(mots.quartier); mots.cote = premier ? 'droit' : 'gauche';
    } else if (d.type === 'terre') d.depart = 150 + Math.floor(alea() * 61);
    function ecrit(t) { return typeof t === 'string' ? t.replace(/\{(\w+)\}/g, function (x, c) { return mots[c] !== undefined ? mots[c] : x; }) : t; }
    d.titre = ecrit(d.titre); d.dire = ecrit(d.dire); d.bravo = ecrit(d.bravo);
    if (d.aides) for (k in d.aides) d.aides[k] = ecrit(d.aides[k]);
    (d.etapes || []).forEach(function (e) { e.bravo = ecrit(e.bravo); e.dire = ecrit(e.dire); for (var c in e.aides || {}) e.aides[c] = ecrit(e.aides[c]); });
    return d;
  };
  return D;
});
