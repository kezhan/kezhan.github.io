// La station météo : les six étapes (l'étoile pour la maternelle, puis une par année de primaire), et six missions où l'on agit.
// Les missions ajoutées vont à la fin de leur série : la sauvegarde retient des numéros, les anciennes parties restent valables.
//   linge      : étendre, sécher, rentrer (acte) ; flaque : la faire sécher          calendrier : noter le temps de cinq jours (jours)
//   tours      : une tour par temps, aussi haute que le nombre de jours              ombre : déplacer le Soleil (cible, tol ; but « tour » ; dessin, banc ou cache)
//   souffle    : régler la force du vent (cible) ; lire : trouver la force que montre le paysage
//   ballon     : monter et descendre pour trouver le bon vent (vents par altitude, depart, but, mont)
//   radar      : deux images de pluie, a à l'heure ta et b à l'heure tb (en minutes) ; quoi : lieu, heure ou vitesse
(function (racine) {
  'use strict';
  var M = typeof module !== 'undefined' && module.exports ? require('./grands.js') : racine.METEO, T5 = ['soleil', 'pluie', 'neige', 'vent', 'orage'];

  /* ───────── ★ : le linge ───────── */
  M[4].push({ id: 'linge', titre: 'Le linge de Lou', icone: 'vent', manches: [
    { type: 'linge', acte: 'etendre', q: 'Le linge est tout mouillé. Touche chaque habit pour l’accrocher au fil.', sc: { t: 'nuages', s: 'printemps' }, savoir: 'Le linge est accroché ! Des gouttes d’eau tombent : il est encore mouillé.' },
    { type: 'linge', acte: 'secher', q: 'Fais sécher le linge ! Qu’est-ce qui va l’aider ?', sc: { t: 'nuages', s: 'printemps' }, options: ['pluie', 'soleil', 'vent'], aide: 'Oh ! La pluie mouille encore plus le linge. Essaie autre chose.',
      savoir: 'Le linge est sec ! Le soleil et le vent font partir l’eau dans l’air.' },
    { type: 'linge', acte: 'rentrer', q: 'De gros nuages gris arrivent. Vite, touche chaque habit pour le ranger dans le panier !', sc: { t: 'nuages', s: 'printemps' }, ap: { t: 'pluie' }, savoir: 'Ouf ! Il pleut, et le linge est resté bien sec dans le panier.' },
    { type: 'linge', acte: 'flaque', q: 'La pluie a laissé une grande flaque. Fais-la disparaître !', sc: { t: 'nuages', s: 'printemps' }, options: ['vent', 'pluie', 'soleil'], aide: 'La pluie remplit encore la flaque. Essaie autre chose.',
      savoir: 'La flaque a séché, comme le linge. L’eau est partie dans l’air : on ne la voit plus.' }
  ] });

  /* ───────── 1 : le calendrier du temps ───────── */
  function semaine(s, jours, tours, savoir) { return [{ sc: { t: jours[0], s: s }, jours: jours }, { sc: { t: 'soleil', s: s }, jours: jours, tours: tours, savoir: savoir }]; }
  var AVRIL = [
    semaine('printemps', ['soleil', 'pluie', 'pluie', 'vent', 'pluie'], ['soleil', 'pluie', 'vent'], 'La pluie a la tour la plus haute : 3 jours. C’est le temps qu’on a vu le plus souvent cette semaine.'),
    semaine('printemps', ['pluie', 'soleil', 'vent', 'soleil', 'soleil'], ['soleil', 'pluie', 'vent'], 'Le soleil a la tour la plus haute : 3 jours. C’est le temps qu’on a vu le plus souvent cette semaine.')];
  var JANVIER = [
    semaine('hiver', ['neige', 'neige', 'soleil', 'neige', 'vent'], ['soleil', 'neige', 'vent'], 'La neige a la tour la plus haute : 3 jours. Le soleil et le vent ont la même : 1 jour chacun.'),
    semaine('hiver', ['vent', 'neige', 'pluie', 'vent', 'vent'], ['pluie', 'neige', 'vent'], 'Le vent a la tour la plus haute : 3 jours. La pluie et la neige ont la même : 1 jour chacune.')];
  function calendrier(S) { return { type: 'calendrier', q: 'Remplis le calendrier du temps. Regarde bien dehors, puis touche la bonne image.', options: T5, savoir: 'Le calendrier est rempli ! On regarde dehors chaque jour, puis on note le temps qu’il fait.', var: S.map(function (x) { return x[0]; }) }; }
  function tours(S) { return { type: 'tours', suit: 1, q: 'Construis une tour pour chaque temps : un cube par jour. Compte dans le calendrier !', var: S.map(function (x) { return x[1]; }) }; }
  M[4].push({ id: 'calendrier', titre: 'Le calendrier du temps', icone: 'releves', manches: [calendrier(AVRIL), tours(AVRIL), calendrier(JANVIER), tours(JANVIER)] });

  /* ───────── 2 : les ombres ───────── */
  M[7].push({ id: 'ombres', titre: 'Le Soleil et les ombres', icone: 'soleil', manches: [
    { type: 'ombre', but: 'tour', q: 'Fais avancer le Soleil du matin jusqu’au soir, et regarde bien l’ombre de l’arbre.', sc: { t: 'nuages', s: 'ete' }, v: 1, cible: 11, tol: 0,
      savoir: 'L’ombre tourne et change de longueur toute la journée. Elle est toujours du côté opposé au Soleil.' },
    { type: 'ombre', q: 'Place le Soleil pour avoir l’ombre la plus courte, puis valide.', sc: { t: 'nuages', s: 'ete' }, v: 2, cible: 6, tol: 1, savoir: 'L’ombre est la plus courte quand le Soleil est au plus haut, au milieu de la journée.' },
    { type: 'ombre', q: 'Place le Soleil pour que l’ombre remplisse le dessin en pointillé, puis valide.', sc: { t: 'nuages', s: 'ete' }, dessin: 1, tol: 0, savoir: 'Quand le Soleil est bas, l’ombre est longue. Quand il monte, l’ombre raccourcit.', var: [{ v: 8, cible: 2 }, { v: 4, cible: 10 }, { v: 9, cible: 3 }] },
    { type: 'ombre', q: 'Lou veut lire à l’ombre. Place le Soleil pour que l’ombre de l’arbre arrive sur le banc.', sc: { t: 'nuages', s: 'ete' }, banc: 1, tol: 0, savoir: 'Lou est bien à l’ombre. Mais le Soleil avance : dans une heure, l’ombre aura tourné !', var: [{ v: 3, cible: 9 }, { v: 9, cible: 3 }] },
    { type: 'ombre', q: 'Un nuage cachait le Soleil. Regarde l’ombre de l’arbre, et remets le Soleil à sa place.', sc: { t: 'nuages', s: 'ete' }, cache: 1, tol: 0, savoir: 'L’ombre dit où est le Soleil : du côté opposé, et d’autant plus bas que l’ombre est longue.', var: [{ v: 6, cible: 2 }, { v: 6, cible: 10 }] }
  ] });

  /* ───────── 3 : la force du vent ───────── */
  M.FORCES = ['la fumée monte tout droit', 'la fumée penche', 'les feuilles frémissent', 'le drapeau est bien tendu', 'les papiers s’envolent', 'le petit arbre se balance', 'le parapluie est difficile à tenir'];
  function regler(f, q, savoir) { return { q: q, cible: f, v: f > 3 ? 1 : 5, savoir: savoir }; }
  function lire(f) { return { cible: f, v: f > 3 ? 1 : 5, savoir: 'Force ' + f + ' : ' + M.FORCES[f] + '. On peut donc mesurer le vent rien qu’en regardant autour de soi.' }; }
  M[7].push({ id: 'vent', titre: 'Le vent de 0 à 6', icone: 'vent', manches: [
    { type: 'souffle', sc: { t: 'nuages' }, var: [
      regler(0, 'Règle le vent pour que la fumée monte tout droit, puis valide.', 'Force 0 : pas de vent du tout. On dit que l’air est calme.'),
      regler(1, 'Règle le vent pour que la fumée penche, mais que les feuilles ne bougent pas.', 'Force 1 : on ne sent presque rien, mais la fumée montre déjà où va le vent.')] },
    { type: 'souffle', sc: { t: 'nuages' }, var: [
      regler(2, 'Règle le vent pour que les feuilles frémissent, mais que le drapeau ne soit pas encore tendu.', 'Force 2 : on sent le vent sur son visage, et les feuilles frémissent.'),
      regler(3, 'Règle le vent pour que le drapeau soit bien tendu, mais que les papiers restent par terre.', 'Force 3 : le drapeau est tendu, et les feuilles bougent sans arrêt.')] },
    { type: 'souffle', sc: { t: 'nuages' }, var: [
      regler(4, 'Règle le vent pour que les papiers s’envolent, mais que l’arbre reste droit.', 'Force 4 : le vent soulève la poussière et les papiers. Il souffle à plus de 20 km/h.'),
      regler(5, 'Règle le vent pour que l’arbre se balance, mais que Lou tienne encore bien son parapluie.', 'Force 5 : les petits arbres se balancent. Le vent souffle à environ 30 km/h.')] },
    { type: 'souffle', lire: 1, sc: { t: 'nuages' }, q: 'Quelle est la force du vent ? Règle le nombre, lis ce qu’il veut dire, et compare avec le paysage.', var: [lire(3), lire(4), lire(2)] },
    { type: 'souffle', lire: 1, sc: { t: 'nuages' }, q: 'Le vent a changé ! Quelle est sa force maintenant ?', var: [lire(6), lire(5), lire(1)] }
  ] });

  /* ───────── 4 : la montgolfière ───────── */
  M[9].push({ id: 'ballon', titre: 'La montgolfière', icone: 'ballon', manches: [
    { type: 'ballon', q: 'Chauffe l’air du ballon pour monter, laisse-le refroidir pour descendre. À chaque geste, le vent te pousse. Pose-toi sur le terrain.', sc: { t: 'soleil', s: 'ete' },
      savoir: 'L’air chaud est plus léger que l’air froid : le ballon monte. Quand l’air refroidit, il redescend.', var: [{ vents: [0, 1, 2], depart: 0, but: 3 }, { vents: [0, -1, -2], depart: 7, but: 4 }] },
    { type: 'ballon', q: 'Ici, le vent ne souffle pas du même côté en bas et en haut. Regarde les flèches, et pose-toi sur le terrain.', sc: { t: 'soleil', s: 'ete' },
      savoir: 'Une montgolfière n’a pas de volant. Pour changer de direction, le pilote change d’altitude.', var: [{ vents: [0, 1, -1], depart: 4, but: 1 }, { vents: [0, -1, 1], depart: 3, but: 6 }] },
    { type: 'ballon', q: 'Trois vents différents, du plus bas au plus haut. Deux flèches poussent de deux cases.', sc: { t: 'vent', s: 'ete' },
      savoir: 'À chaque altitude, son vent. Avant le départ, le pilote cherche à connaître ceux d’en haut.', var: [{ vents: [0, -1, 2, 1], depart: 1, but: 5 }, { vents: [0, 1, -2, -1], depart: 6, but: 2 }] },
    { type: 'ballon', q: 'Une montagne barre la route : passe au-dessus, puis pose-toi sur le terrain.', sc: { t: 'vent', s: 'ete' },
      savoir: 'Tu as choisi ton altitude pour passer, puis ton vent pour arriver : c’est le travail du pilote.', var: [{ vents: [0, -1, 1, 2], depart: 1, but: 6, mont: [4, 1] }, { vents: [0, 1, -1, -2], depart: 6, but: 1, mont: [3, 1] }] }
  ] });

  // Un geste du pilote : d change l'altitude, puis le vent de la nouvelle altitude pousse, case par case.
  M.volBallon = function (m, e, d) {
    var h = e.h + d, x = e.x, n = Math.abs(m.vents[h]), choc = function () { return !!m.mont && x === m.mont[0] && h <= m.mont[1]; }, r = choc();
    while (n-- > 0 && !r) { x += m.vents[h] > 0 ? 1 : -1; r = choc(); }
    return { x: x, h: h, choc: r, sorti: x < 0 || x > 7 };
  };
  // Le plus court chemin jusqu'au terrain (verifier.js et le robot).
  M.cheminBallon = function (m) {
    var file = [{ x: m.depart, h: 0, c: [] }], vus = {}, e, r, i;
    while ((e = file.shift())) for (i = 1; i >= -1; i--) {
      if (e.h + i < 0 || e.h + i >= m.vents.length || !e.h && i <= 0) continue;
      r = M.volBallon(m, e, i); if (r.choc || r.sorti) continue;
      if (!r.h && r.x === m.but) return e.c.concat(i);
      if (!vus[r.x + '/' + r.h]) { vus[r.x + '/' + r.h] = 1; file.push({ x: r.x, h: r.h, c: e.c.concat(i) }); }
    }
    return null;
  };

  /* ───────── 5 : le radar de pluie ───────── */
  function heure(t) { var h = Math.floor(t / 60), m = t % 60; return h + '\u00a0h' + (m ? '\u00a0' + m : ''); }
  M.heure = heure;
  function lieu(a, b, tb, t) { var n = (t - tb) / (tb - 840); return { a: a, b: b, tb: tb, t: t, cible: [b[0] + (b[0] - a[0]) * n, b[1] + (b[1] - a[1]) * n], q: 'Le radar a vu la pluie à 14 h, puis à ' + heure(tb) + '. Où sera-t-elle à ' + heure(t) + ' ?' }; }
  function quand(a, b, ville, cible) { return { a: a, b: b, tb: 870, ville: ville, cible: cible, q: 'La pluie continue tout droit, à la même vitesse. À quelle heure arrivera-t-elle sur la ville ?' }; }
  function vite(a, b, tb, cible) { return { a: a, b: b, tb: tb, cible: cible, q: 'La pluie était ici à 14 h, et là à ' + heure(tb) + '. Un carreau mesure 10 km. À quelle vitesse avance-t-elle ?' }; }
  M[9].push({ id: 'radar', titre: 'Le radar de pluie', icone: 'radar', manches: [
    { type: 'radar', quoi: 'lieu', sc: { t: 'nuages' }, savoir: 'En une heure, la pluie avance toujours d’autant de carreaux : on reporte le même pas.', var: [lieu([1, 2], [3, 2], 900, 960), lieu([1, 3], [4, 3], 900, 960)] },
    { type: 'radar', quoi: 'lieu', sc: { t: 'pluie' }, savoir: 'Deux fois plus de temps, deux fois plus de chemin : c’est une situation de proportionnalité.', var: [lieu([1, 1], [3, 2], 870, 930), lieu([1, 4], [3, 3], 870, 930)] },
    { type: 'radar', quoi: 'heure', sc: { t: 'pluie' }, savoir: 'Tu as compté les pas de 30 minutes jusqu’à la ville. C’est ainsi qu’on prévoit la pluie une heure à l’avance.', var: [quand([1, 1], [3, 2], [7, 4], 930), quand([0, 5], [2, 4], [8, 1], 960)] },
    { type: 'radar', quoi: 'vitesse', sc: { t: 'nuages' }, savoir: 'Une vitesse en km/h, c’est le chemin parcouru en une heure.', var: [vite([1, 2], [4, 2], 900, 30), vite([1, 3], [3, 3], 870, 40), vite([2, 1], [5, 1], 870, 60)] }
  ] });

  M.ETAPES = [
    { nom: 'Le temps qu’il fait', fin: 'Soleil, pluie, neige et vent : tu sais regarder le ciel.', l: [[4, 0], [4, 1], [4, 8], [4, 2], [4, 4]] },
    { nom: 'Les saisons', fin: 'Saisons, orage et calendrier : tu sais noter le temps qu’il fait.', l: [[4, 3], [4, 5], [4, 9], [4, 6], [4, 7]] },
    { nom: 'Les instruments', fin: 'Température, vent, pluie et nuages : tu sais mesurer le temps.', l: [[7, 0], [7, 8], [7, 1], [7, 2], [7, 4]] },
    { nom: 'L’eau et la Terre', fin: 'Cycle de l’eau, saisons et bulletin : tu sais expliquer le temps.', l: [[7, 3], [7, 5], [7, 9], [7, 7], [7, 6]] },
    { nom: 'Le grand ciel', fin: 'Pression, altitude, fronts et climats : tu comprends d’où vient le temps.', l: [[9, 0], [9, 3], [9, 8], [9, 5], [9, 6]] },
    { nom: 'Prévoir', fin: 'Tu calcules, tu compares et tu prévois : tu raisonnes comme les météorologues.', l: [[9, 1], [9, 2], [9, 4], [9, 9], [9, 7]] }
  ];
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
})(this);
