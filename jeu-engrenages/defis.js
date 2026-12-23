// Les défis de l'atelier. Chaque roue est décrite par son nombre de dents n ; sa place est donnée en clair (x, y),
// ou « de » une autre roue dans une direction a (en degrés), ou « entre » deux roues qu'elle touche toutes les deux.
// trou : un axe libre où l'enfant pose une roue du tiroir (n = la roue prévue, piege = aucune roue ne doit y aller).
// Le plan de travail mesure 1000 × 500. verifier.js prouve que chaque défi, sous chacune de ses présentations, a une
// solution et que les réponses sont justes. Les textes sont écrits avec des espaces simples : jeu.js pose les espaces
// insécables devant ! ? ; : au moment de les afficher.
(function (racine) {
  'use strict';
  var Sim = racine.Sim || (typeof require !== 'undefined' ? require('./sim.js') : null);

  // Variété : d'une partie à l'autre, un défi change sans changer de leçon. « variantes » : d'autres versions du défi (chaque
  // entrée remplace les champs qu'elle cite). En plus, selon « libre » : m = miroir gauche-droite, s = moteur dans l'autre
  // sens ; et le tiroir est toujours mélangé. verifier.js essaie TOUTES les combinaisons.
  var D4 = [
    { genre: 'roues', titre: 'La roue qui manque', consigne: 'Glisse la roue sur le trou pour réparer la machine.',
      m: 5, pieces: [{ id: 'M', n: 20, x: 300, y: 245, moteur: 1 }, { id: 'h', n: 20, de: 'M', a: 0, trou: 1 }, { id: 'T', n: 20, de: 'h', a: 0, cible: 1 }],
      tiroir: [20], but: {}, gadget: 'moulinet', libre: 'ms',
      variantes: [{}, { pieces: [{ id: 'M', n: 15, x: 350, y: 245, moteur: 1 }, { id: 'h', n: 15, de: 'M', a: 0, trou: 1 }, { id: 'T', n: 15, de: 'h', a: 0, cible: 1 }], tiroir: [15], gadget: 'fleur' }],
      bravo: 'Les dents se touchent : chaque roue pousse sa voisine.' },
    { genre: 'roues', titre: 'La bonne roue', consigne: 'Quelle roue touche ses deux voisines ?',
      m: 5, pieces: [{ id: 'M', n: 15, x: 325, y: 245, moteur: 1 }, { id: 'h', n: 20, de: 'M', a: 0, trou: 1 }, { id: 'T', n: 15, de: 'h', a: 0, cible: 1 }],
      tiroir: [10, 20], but: {}, gadget: 'fleur', libre: 'ms',
      variantes: [{}, { pieces: [{ id: 'M', n: 20, x: 325, y: 245, moteur: 1 }, { id: 'h', n: 15, de: 'M', a: 0, trou: 1 }, { id: 'T', n: 20, de: 'h', a: 0, cible: 1 }], tiroir: [10, 15] },
        { pieces: [{ id: 'M', n: 15, x: 350, y: 245, moteur: 1 }, { id: 'h', n: 15, de: 'M', a: 0, trou: 1 }, { id: 'T', n: 15, de: 'h', a: 0, cible: 1 }], tiroir: [10, 15], gadget: 'moulinet' }],
      bravo: 'Pour tourner ensemble, les dents doivent se toucher.' },
    { genre: 'roues', titre: 'Ni trop grande, ni trop petite', consigne: 'Trouve la roue qui va juste bien.',
      m: 5, pieces: [{ id: 'M', n: 20, x: 325, y: 245, moteur: 1 }, { id: 'h', n: 15, de: 'M', a: 0, trou: 1 }, { id: 'T', n: 20, de: 'h', a: 0, cible: 1 }],
      tiroir: [10, 20, 15], but: {}, gadget: 'etoile', libre: 'ms',
      variantes: [{}, { pieces: [{ id: 'M', n: 15, x: 350, y: 245, moteur: 1 }, { id: 'h', n: 15, de: 'M', a: 0, trou: 1 }, { id: 'T', n: 15, de: 'h', a: 0, cible: 1 }] },
        { pieces: [{ id: 'M', n: 20, x: 340, y: 245, moteur: 1 }, { id: 'h', n: 15, de: 'M', a: 0, trou: 1 }, { id: 'T', n: 15, de: 'h', a: 0, cible: 1 }], gadget: 'fleur' }],
      bravo: 'Trop petite, elle ne touche pas. Trop grande, elle ne rentre pas.' },
    { genre: 'roues', titre: 'À l’envers !', consigne: 'La roue jaune tourne comme la flèche. Et la roue verte ?',
      m: 5, pieces: [{ id: 'M', n: 20, x: 400, y: 250, moteur: 1 }, { id: 'T', n: 15, de: 'M', a: 0, cible: 1 }],
      tiroir: [], but: {}, gadget: 'moulinet', libre: 'ms', question: { type: 'sens', aide: 'Regarde bien les dents : la jaune pousse la verte, alors la verte tourne à l’envers de la jaune.' },
      variantes: [{}, { consigne: 'La roue verte tourne comme la flèche. Et la roue jaune ?', pieces: [{ id: 'M', n: 15, x: 420, y: 250, moteur: 1 }, { id: 'T', n: 20, de: 'M', a: 0, cible: 1 }], gadget: 'fleur',
        question: { type: 'sens', aide: 'Regarde bien les dents : la verte pousse la jaune, alors la jaune tourne à l’envers de la verte.' } }],
      bravo: 'Deux roues qui se touchent tournent en sens inverse.' },
    { genre: 'roues', titre: 'La plus rapide', consigne: 'Touche la roue qui tourne le plus vite.',
      m: 5, pieces: [{ id: 'M', n: 20, x: 330, y: 255, moteur: 1 }, { id: 'A', n: 10, de: 'M', a: 0 }, { id: 'B', n: 15, de: 'A', a: 0 }],
      tiroir: [], but: {}, libre: 'ms', question: { type: 'rapide', aide: 'Non, celle-ci tourne moins vite. Regarde les points blancs : c’est la plus petite roue qui fait le plus de tours.' },
      variantes: [{}, { pieces: [{ id: 'M', n: 15, x: 330, y: 255, moteur: 1 }, { id: 'A', n: 20, de: 'M', a: 0 }, { id: 'B', n: 10, de: 'A', a: 0 }] },
        { pieces: [{ id: 'M', n: 10, x: 330, y: 255, moteur: 1 }, { id: 'A', n: 15, de: 'M', a: 0 }, { id: 'B', n: 20, de: 'A', a: 0 }] }],
      bravo: 'La petite roue tourne le plus vite.' },
    { genre: 'roues', titre: 'La plus lente', consigne: 'Touche la roue qui tourne le plus lentement.',
      m: 5, pieces: [{ id: 'M', n: 10, x: 300, y: 255, moteur: 1 }, { id: 'A', n: 20, de: 'M', a: 0 }, { id: 'B', n: 15, de: 'A', a: 0 }],
      tiroir: [], but: {}, libre: 'ms', question: { type: 'lente', aide: 'Non, celle-ci tourne plus vite. Regarde les points blancs : c’est la plus grande roue qui tourne le plus lentement.' },
      variantes: [{}, { pieces: [{ id: 'M', n: 15, x: 310, y: 255, moteur: 1 }, { id: 'A', n: 10, de: 'M', a: 0 }, { id: 'B', n: 20, de: 'A', a: 0 }] },
        { pieces: [{ id: 'M', n: 20, x: 330, y: 255, moteur: 1 }, { id: 'A', n: 15, de: 'M', a: 0 }, { id: 'B', n: 10, de: 'A', a: 0 }] }],
      bravo: 'La grande roue tourne le plus lentement.' },
    { genre: 'balance', titre: 'La balançoire', consigne: 'Assieds le petit pour que la balançoire soit bien droite.',
      places: [1, 2, 3, 4], fixes: [{ d: -3, m: 1 }], tiroir: [{ m: 1 }], solution: { p3: 0 }, libre: 'm',
      variantes: [{}, { fixes: [{ d: -2, m: 1 }], solution: { p2: 0 } }, { fixes: [{ d: -4, m: 1 }], solution: { p4: 0 } }],
      bravo: 'Même poids, même distance du milieu : c’est l’équilibre.' },
    { genre: 'balance', titre: 'Le gros et le petit', consigne: 'Le gros est lourd. Où asseoir le petit ?',
      places: [1, 2, 3, 4], fixes: [{ d: -2, m: 2 }], tiroir: [{ m: 1 }], solution: { p4: 0 }, libre: 'm',
      variantes: [{}, { fixes: [{ d: -1, m: 2 }], solution: { p2: 0 } }],
      bravo: 'Le plus léger s’assoit plus loin du milieu.' },
    { genre: 'roues', titre: 'Deux roues à poser', consigne: 'Il manque deux roues. Pose-les au bon endroit.',
      m: 4, pieces: [{ id: 'M', n: 15, x: 215, y: 300, moteur: 1 }, { id: 'h1', n: 20, de: 'M', a: -22, trou: 1 }, { id: 'A', n: 10, de: 'h1', a: 30 },
        { id: 'h2', n: 15, de: 'A', a: -28, trou: 1 }, { id: 'T', n: 15, de: 'h2', a: 22, cible: 1 }],
      tiroir: [15, 20], but: {}, gadget: 'fleur', libre: 'ms',
      variantes: [{}, { pieces: [{ id: 'M', n: 15, x: 215, y: 215, moteur: 1 }, { id: 'h1', n: 20, de: 'M', a: 22, trou: 1 }, { id: 'A', n: 10, de: 'h1', a: -30 },
        { id: 'h2', n: 15, de: 'A', a: 28, trou: 1 }, { id: 'T', n: 15, de: 'h2', a: -22, cible: 1 }], gadget: 'moulinet' }],
      bravo: 'Chaque roue entraîne la suivante, jusqu’au bout.' },
    { genre: 'roues', titre: 'La grande machine', consigne: 'Répare la grande machine : trois roues à poser.',
      m: 4, pieces: [{ id: 'M', n: 10, x: 130, y: 250, moteur: 1 }, { id: 'h1', n: 20, de: 'M', a: 25, trou: 1 }, { id: 'h2', n: 15, de: 'h1', a: -30, trou: 1 },
        { id: 'A', n: 20, de: 'h2', a: 28 }, { id: 'h3', n: 10, de: 'A', a: -25, trou: 1 }, { id: 'T', n: 15, de: 'h3', a: 20, cible: 1 }],
      tiroir: [10, 15, 20], but: {}, gadget: 'etoile', libre: 'ms',
      variantes: [{}, { pieces: [{ id: 'M', n: 10, x: 130, y: 250, moteur: 1 }, { id: 'h1', n: 20, de: 'M', a: -25, trou: 1 }, { id: 'h2', n: 15, de: 'h1', a: 30, trou: 1 },
        { id: 'A', n: 20, de: 'h2', a: -28 }, { id: 'h3', n: 10, de: 'A', a: 25, trou: 1 }, { id: 'T', n: 15, de: 'h3', a: -20, cible: 1 }] }],
      bravo: 'Bravo ! Toute la machine tourne, roue après roue.' }
  ];

  var D7 = [
    { genre: 'roues', titre: 'La roue qui manque', consigne: 'Glisse sur l’axe libre la roue qui touche ses deux voisines. Le nombre écrit sur chaque roue, c’est son nombre de dents.',
      m: 4, pieces: [{ id: 'M', n: 10, x: 330, y: 300, moteur: 1 }, { id: 'h', n: 20, de: 'M', a: -20, trou: 1 }, { id: 'T', n: 15, de: 'h', a: 25, cible: 1 }],
      tiroir: [10, 15, 30, 20], but: {}, gadget: 'moulinet', libre: 'ms',
      variantes: [{}, { pieces: [{ id: 'M', n: 15, x: 330, y: 220, moteur: 1 }, { id: 'h', n: 20, de: 'M', a: 20, trou: 1 }, { id: 'T', n: 10, de: 'h', a: -25, cible: 1 }] },
        { pieces: [{ id: 'M', n: 20, x: 330, y: 290, moteur: 1 }, { id: 'h', n: 15, de: 'M', a: -20, trou: 1 }, { id: 'T', n: 10, de: 'h', a: 25, cible: 1 }] }],
      bravo: 'Les dents s’emboîtent : la roue du moteur entraîne la suivante, qui entraîne la dernière.' },
    { genre: 'roues', titre: 'Dans quel sens ?', consigne: 'Le moteur va démarrer dans le sens de la flèche. Dans quel sens tournera l’hélice, tout au bout ?',
      m: 4, pieces: [{ id: 'M', n: 15, x: 230, y: 290, moteur: 1 }, { id: 'A', n: 10, de: 'M', a: -25 }, { id: 'B', n: 20, de: 'A', a: 20 }, { id: 'T', n: 15, de: 'B', a: -20, cible: 1 }],
      tiroir: [], but: {}, gadget: 'moulinet', libre: 'ms',
      question: { type: 'sens', aide: 'Suis la chaîne avec ton doigt : chaque roue tourne à l’envers de celle qui la pousse. Sens, contresens, sens…' },
      variantes: [{}, { pieces: [{ id: 'M', n: 10, x: 240, y: 220, moteur: 1 }, { id: 'A', n: 20, de: 'M', a: 25 }, { id: 'B', n: 15, de: 'A', a: -20 }, { id: 'T', n: 10, de: 'B', a: 20, cible: 1 }] }],
      bravo: 'Chaque roue inverse le sens. Quatre roues : la 1re et la 3e tournent dans un sens, la 2e et la 4e dans l’autre.' },
    { genre: 'roues', titre: 'Le bon chemin', consigne: 'L’hélice doit tourner dans le même sens que le moteur. Par en haut ou par en bas ? Choisis ton chemin.',
      m: 5, pieces: [{ id: 'M', n: 10, x: 375, y: 235, moteur: 1 }, { id: 'T', n: 10, x: 625, y: 235, cible: 1 },
        { id: 'h1', n: 20, entre: ['M', 'T'], cote: -1, trou: 1 }, { id: 'h2', n: 15, de: 'M', a: 66.42, trou: 1, piege: 1 }, { id: 'h3', n: 15, de: 'T', a: 113.58, trou: 1, piege: 1 }],
      tiroir: [15, 20, 15], but: { sens: 1 }, gadget: 'moulinet', libre: 'ms',
      variantes: [{}, { pieces: [{ id: 'M', n: 10, x: 375, y: 255, moteur: 1 }, { id: 'T', n: 10, x: 625, y: 255, cible: 1 },
        { id: 'h1', n: 20, entre: ['M', 'T'], cote: 1, trou: 1 }, { id: 'h2', n: 15, de: 'M', a: -66.42, trou: 1, piege: 1 }, { id: 'h3', n: 15, de: 'T', a: -113.58, trou: 1, piege: 1 }] }],
      aides: { sens: 'L’hélice tourne à l’envers ! Par ce chemin, il y a quatre roues : la dernière tourne à l’opposé de la première. Essaie l’autre chemin.',
        bloque: 'Tout est coincé ! Les deux chemins se contredisent : par en haut l’hélice veut tourner dans un sens, par en bas dans l’autre. Enlève des roues.' },
      bravo: 'Trois roues à la file : la première et la dernière tournent dans le même sens.' },
    { genre: 'roues', titre: 'Deux fois plus de dents', consigne: 'La roue de 10 dents entraîne la roue de 20 dents. Quand la petite fait 2 tours, combien de tours fait la grande ?',
      m: 6, pieces: [{ id: 'M', n: 10, x: 380, y: 265, moteur: 1 }, { id: 'T', n: 20, de: 'M', a: 0, cible: 1 }],
      tiroir: [], but: {}, compteurs: 1, libre: 'ms',
      question: { type: 'tours', tours: 2, choix: [1, 2, 4], aide: 'À chaque tour, la petite roue fait avancer 10 dents. La grande en a 20 : il lui faut plus de temps pour faire un tour.' },
      variantes: [{},
        { titre: 'Trois fois plus de dents', consigne: 'La roue de 10 dents entraîne la roue de 30 dents. Quand la petite fait 3 tours, combien de tours fait la grande ?',
          m: 5, pieces: [{ id: 'M', n: 10, x: 340, y: 265, moteur: 1 }, { id: 'T', n: 30, de: 'M', a: 0, cible: 1 }],
          question: { type: 'tours', tours: 3, choix: [1, 3, 9], aide: 'À chaque tour, la petite roue fait avancer 10 dents. La grande en a 30 : il lui faut bien plus de temps pour faire un tour.' },
          bravo: '10 dents entraînent 30 dents : la grande tourne 3 fois moins vite. Trois tours de la petite, un seul tour de la grande.' },
        { titre: 'Deux fois moins de dents', consigne: 'La roue de 20 dents entraîne la roue de 10 dents. Quand la grande fait 1 tour, combien de tours fait la petite ?',
          pieces: [{ id: 'M', n: 20, x: 400, y: 265, moteur: 1 }, { id: 'T', n: 10, de: 'M', a: 0, cible: 1 }],
          question: { type: 'tours', tours: 1, choix: [1, 2, 4], aide: 'À chaque tour, la grande roue fait avancer 20 dents. La petite n’en a que 10 : elle a déjà fini son tour à la moitié du chemin.' },
          bravo: '20 dents entraînent 10 dents : la petite tourne 2 fois plus vite. Un tour de la grande, deux tours de la petite.' }],
      bravo: '10 dents entraînent 20 dents : la grande tourne 2 fois moins vite. Deux tours de la petite, un seul tour de la grande.' },
    { genre: 'roues', titre: 'Le manège au ralenti', consigne: 'Le manège doit tourner 3 fois moins vite que le moteur. Choisis la roue du moteur et la roue du manège.',
      m: 4.5, pieces: [{ id: 'hM', n: 10, x: 410, y: 240, trou: 1, moteur: 1 }, { id: 'hT', n: 30, de: 'hM', a: 0, trou: 1, cible: 1 }],
      tiroir: [20, 30, 10, 20], but: { rapport: 1 / 3 }, gadget: 'manege', compteurs: 1, nom: 'le manège', libre: 'ms',
      variantes: [{}, { consigne: 'Le manège doit tourner 2 fois moins vite que le moteur. Choisis la roue du moteur et la roue du manège.',
        m: 6, pieces: [{ id: 'hM', n: 10, x: 410, y: 245, trou: 1, moteur: 1 }, { id: 'hT', n: 20, de: 'hM', a: 0, trou: 1, cible: 1 }],
        tiroir: [15, 20, 10, 15], but: { rapport: 1 / 2 }, bravo: '10 dents entraînent 20 dents : il faut 2 tours de moteur pour 1 tour de manège.' }],
      bravo: '10 dents entraînent 30 dents : il faut 3 tours de moteur pour 1 tour de manège.' },
    { genre: 'force', machine: 'levier', titre: 'Le levier', consigne: 'La caisse pèse 12. Boulon appuie avec une force de 5 seulement. Où doit-il se placer pour la soulever ?',
      poids: 12, dCharge: 1, force: 5, places: [1, 2, 3, 4], tiroir: [{ robot: 1 }], solution: { p3: 0 },
      variantes: [{}, { consigne: 'La caisse pèse 18. Boulon appuie avec une force de 7 seulement. Où doit-il se placer pour la soulever ?', poids: 18, force: 7 },
        { consigne: 'La caisse pèse 24. Boulon appuie avec une force de 7 seulement. Où doit-il se placer pour la soulever ?', poids: 24, force: 7, solution: { p4: 0 } }],
      bravo: 'Plus on appuie loin du pivot, moins il faut de force : {n} fois plus loin que la caisse, {n} fois moins de force.' },
    { genre: 'force', machine: 'poulie', titre: 'Les poulies', consigne: 'La caisse pèse 12. Boulon tire avec une force de 4. Quel montage de poulies lui faut-il ?',
      poids: 12, force: 4, tiroir: [{ v: 1 }, { v: 4 }, { v: 2 }], solution: { ici: 1 },
      variantes: [{}, { consigne: 'La caisse pèse 12. Boulon tire avec une force de 7. Quel montage de poulies lui faut-il ?', force: 7 },
        { consigne: 'La caisse pèse 20. Boulon tire avec une force de 6. Quel montage de poulies lui faut-il ?', poids: 20, force: 6 }],
      bravos: { 2: 'Deux brins de corde portent la caisse : chacun n’en porte que la moitié. En échange, Boulon tire 2 fois plus de corde.' },
      bravo: 'Quatre brins de corde portent la caisse : chacun n’en porte que le quart. En échange, Boulon tire 4 fois plus de corde.' },
    { genre: 'force', machine: 'plan', titre: 'Le plan incliné', consigne: 'Le chariot pèse 12. Boulon pousse avec une force de 5. Quelle planche choisir pour monter sur l’estrade ?',
      poids: 12, hauteur: 1, force: 5, tiroir: [{ v: 2 }, { v: 4 }, { v: 3 }], solution: { ici: 1 },
      variantes: [{}, { consigne: 'Le chariot pèse 20. Boulon pousse avec une force de 6. Quelle planche choisir pour monter sur l’estrade ?', poids: 20, force: 6 },
        { consigne: 'Le chariot pèse 18. Boulon pousse avec une force de 5. Quelle planche choisir pour monter sur l’estrade ?', poids: 18, force: 5 }],
      bravo: 'Plus la pente est longue et douce, moins il faut de force. En échange, le chemin est plus long.' },
    { genre: 'roues', titre: 'La machine à pièges', consigne: 'Fais tourner l’étoile. Attention : tous les axes libres ne sont pas bons à prendre !',
      m: 3.5, pieces: [{ id: 'M', n: 10, x: 190, y: 300, moteur: 1 }, { id: 'h1', n: 20, de: 'M', a: -28, trou: 1 }, { id: 'A', n: 15, de: 'h1', a: 22 },
        { id: 'h3', n: 10, entre: ['h1', 'A'], cote: 1, trou: 1, piege: 1 }, { id: 'h2', n: 15, de: 'A', a: -32, trou: 1 }, { id: 'T', n: 20, de: 'h2', a: 28, cible: 1 }],
      tiroir: [10, 20, 10, 15], but: {}, gadget: 'etoile', libre: 'ms',
      variantes: [{}, { pieces: [{ id: 'M', n: 10, x: 190, y: 200, moteur: 1 }, { id: 'h1', n: 20, de: 'M', a: 28, trou: 1 }, { id: 'A', n: 15, de: 'h1', a: -22 },
        { id: 'h3', n: 10, entre: ['h1', 'A'], cote: -1, trou: 1, piege: 1 }, { id: 'h2', n: 15, de: 'A', a: 32, trou: 1 }, { id: 'T', n: 20, de: 'h2', a: -28, cible: 1 }] }],
      aides: { bloque: 'Tout est coincé ! Trois roues qui se touchent toutes les trois ne peuvent pas tourner : chacune devrait tourner à l’envers de ses deux voisines. Enlève-en une.' },
      bravo: 'Une chaîne de roues tourne ; trois roues en triangle se bloquent.' },
    { genre: 'roues', titre: 'La machine sur mesure', consigne: 'L’hélice doit tourner dans le même sens que le moteur, et 2 fois moins vite. Pose tes roues sur le rail.',
      m: 6, pieces: [{ id: 'M', n: 10, x: 190, y: 240, moteur: 1 }, { id: 'r2', x: 310, y: 240, trou: 1, piege: 1 }, { id: 'r3', n: 20, x: 370, y: 240, trou: 1 },
        { id: 'r4', x: 430, y: 240, trou: 1, piege: 1 }, { id: 'r5', x: 490, y: 240, trou: 1, piege: 1 }, { id: 'r6', x: 550, y: 240, trou: 1, piege: 1 },
        { id: 'r7', n: 20, x: 610, y: 240, trou: 1, cible: 1 }],
      tiroir: [10, 20, 10, 30, 20], but: { sens: 1, rapport: 1 / 2 }, gadget: 'moulinet', compteurs: 1, nom: 'l’hélice', libre: 'ms',
      variantes: [{}, { consigne: 'L’hélice doit tourner dans le même sens que le moteur, et 3 fois moins vite. Pose tes roues sur le rail.',
        pieces: [{ id: 'M', n: 10, x: 190, y: 240, moteur: 1 }, { id: 'r2', n: 10, x: 310, y: 240, trou: 1 }, { id: 'r3', x: 370, y: 240, trou: 1, piege: 1 },
          { id: 'r4', x: 430, y: 240, trou: 1, piege: 1 }, { id: 'r5', x: 490, y: 240, trou: 1, piege: 1 }, { id: 'r6', n: 30, x: 550, y: 240, trou: 1, cible: 1 }],
        but: { sens: 1, rapport: 1 / 3 }, bravo: 'La roue du milieu ne change pas la vitesse, seulement le sens. Ce qui compte : 10 dents au départ, 30 dents à l’arrivée.' }],
      aides: { sens: 'La vitesse est bonne, mais l’hélice tourne à l’envers. Chaque roue inverse le sens : il faut un nombre impair de roues en tout.' },
      bravo: 'La roue du milieu ne change pas la vitesse, seulement le sens. Ce qui compte : 10 dents au départ, 20 dents à l’arrivée.' }
  ];

  function tangente(A, B, r, cote) {            // centre d'une roue de rayon r qui touche les roues A et B
    var da = A.r + r, db = B.r + r, dx = B.x - A.x, dy = B.y - A.y, d = Math.hypot(dx, dy);
    var a = (da * da - db * db + d * d) / (2 * d), h2 = da * da - a * a;
    if (h2 < 0) throw new Error('pas de place entre ' + A.id + ' et ' + B.id);
    var h = Math.sqrt(h2), ux = dx / d, uy = dy / d;
    return { x: A.x + a * ux - cote * h * uy, y: A.y + a * uy + cote * h * ux };
  }

  // toutes les façons de présenter un défi (variante × miroir × sens du moteur), et un tirage au hasard parmi elles
  function facons(def) {
    var res = [], nv = def.variantes ? def.variantes.length : 1, libre = def.libre || '';
    for (var v = 0; v < nv; v++) [false, true].forEach(function (mi) {
      if (mi && libre.indexOf('m') < 0) return;
      [1, -1].forEach(function (s) { if (s < 0 && libre.indexOf('s') < 0) return; res.push({ v: v, miroir: mi, sens: s }); });
    });
    return res;
  }
  function tirer(def, hasard) {
    hasard = hasard || Math.random;
    var f = facons(def), c = f[Math.floor(hasard() * f.length) % f.length], n = def.tiroir.length, ordre = [], i, j, t;
    c = { v: c.v, miroir: c.miroir, sens: c.sens };
    for (i = 0; i < n; i++) ordre.push(i);
    for (i = n - 1; i > 0; i--) { j = Math.floor(hasard() * (i + 1)); t = ordre[i]; ordre[i] = ordre[j]; ordre[j] = t; }
    c.ordre = ordre;                                       // le tiroir mélangé : la pièce i du tiroir est la pièce ordre[i] du défi
    return c;
  }

  // lit un défi : choisit sa présentation c (voir tirer), calcule les places, sépare roues fixes et axes libres, retrouve la solution
  function lire(def, c) {
    c = c || {};
    var d = {}, k, va = def.variantes && def.variantes[c.v || 0] || {}, cote = c.miroir ? -1 : 1, sens = c.sens || 1;
    for (k in def) if (k !== 'variantes') d[k] = def[k];
    for (k in va) d[k] = va[k];
    var ordre = c.ordre && c.ordre.length === d.tiroir.length ? c.ordre : d.tiroir.map(function (x, i) { return i; });
    d.tiroir = ordre.map(function (i) { return d.tiroir[i]; });
    d.choix = { v: c.v || 0, miroir: !!c.miroir, sens: sens, ordre: ordre };
    if (d.genre === 'roues') {
      var par = {}; d.roues = []; d.trous = []; d.solution = {};
      var pris = {};
      d.but = {}; for (k in (va.but || def.but || {})) d.but[k] = (va.but || def.but)[k];
      if (d.but.sens) d.but.sens *= sens;                  // « dans le même sens que le moteur »
      d.pieces.forEach(function (p) {
        var o = { id: p.id, n: p.n || 0, moteur: (p.moteur || 0) * sens, cible: !!p.cible, piege: !!p.piege };
        o.r = Sim.rayon(o.n, d.m);
        if (p.de) { var q = par[p.de], t = p.a * Math.PI / 180; o.x = q.x + (q.r + o.r) * Math.cos(t); o.y = q.y + (q.r + o.r) * Math.sin(t); }
        else if (p.entre) { var e = tangente(par[p.entre[0]], par[p.entre[1]], o.r, p.cote || 1); o.x = e.x; o.y = e.y; }
        else { o.x = p.x; o.y = p.y; }
        par[o.id] = o;
        if (p.trou) {
          d.trous.push(o);
          if (!o.piege) {
            var i = -1; d.tiroir.forEach(function (n, j) { if (i < 0 && n === o.n && !pris[j]) i = j; });
            if (i < 0) throw new Error(d.titre + ' : pas de roue de ' + o.n + ' dents pour ' + o.id);
            pris[i] = true; d.solution[o.id] = i;
          }
        } else d.roues.push(o);
      });
      if (c.miroir) d.roues.concat(d.trous).forEach(function (o) { o.x = 1000 - o.x; });
      if (d.question) { var q0 = d.question; d.question = {}; for (k in q0) d.question[k] = q0[k]; d.question.reponse = Sim.reponse(d); }   // la réponse est toujours celle de la simulation
    } else {
      if (d.genre === 'balance' || d.machine === 'levier') {
        d.trous = d.places.map(function (p) { return { id: 'p' + p, d: p * cote }; });
        if (d.fixes) d.fixes = d.fixes.map(function (f) { return { d: f.d * cote, m: f.m }; });
      } else d.trous = [{ id: 'ici' }];
      var sol = {}; for (k in d.solution) sol[k] = ordre.indexOf(d.solution[k]); d.solution = sol;
    }
    return d;
  }

  var api = { '4': D4, '7': D7, lire: lire, facons: facons, tirer: tirer };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Defis = api;
})(this);
