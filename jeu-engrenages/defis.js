// L’atelier des engrenages : les établis et leurs défis. verifier.js (node verifier.js) rejoue tout avec sim.js.
//
// Positions en unités (1 unité = le rayon d'une roue de 10 dents). Rayons : 10 dents = 1, 20 = 2, 30 = 3, 40 = 4.
// Deux roues s'engrènent quand leurs centres sont écartés de la somme de leurs rayons.
//   roues    les roues déjà en place : R(x, y, dents, { moteur: 1 ou -1, machine, but, c: couche, axe })
//   axes     les axes libres où l'enfant pose une roue du tiroir : A(x, y, { moteur, machine, but, depart: dents })
//   tiroir   les roues proposées (leurs nombres de dents) ; solution : la roue attendue sur chaque axe (0 = rien)
//   Les textes sont écrits avec des espaces simples : Dessin.typo pose les espaces insécables au moment de les afficher.
//   but      { sens: 1 (aiguilles d'une montre) ou -1, vite: [n, d] (n/d tours par tour de moteur) } ; sans but, il suffit de tourner
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) module.exports = fabrique(require('./sim.js'));
  else racine.Defis = fabrique(racine.Sim);
})(this, function (Sim) {
  'use strict';
  var U = Sim.U;
  function px(v) { return Math.round(v * U * 100) / 100; }
  function R(x, y, z, o) { var r = { x: px(x), y: px(y), z: z }; for (var k in (o || {})) r[k] = o[k]; return r; }
  var A = function (x, y, o) { return R(x, y, 0, o); };
  // le point à la distance ra de a et rb de b (en unités) ; cote = +1 : en dessous de la ligne a→b, −1 : au-dessus
  function croise(a, ra, b, rb, cote) {
    var dx = b[0] - a[0], dy = b[1] - a[1], d = Math.sqrt(dx * dx + dy * dy);
    var l = (ra * ra - rb * rb + d * d) / (2 * d), h = Math.sqrt(ra * ra - l * l);
    return [a[0] + (l * dx - cote * h * dy) / d, a[1] + (l * dy + cote * h * dx) / d];
  }
  var M = { moteur: 1 }, TRI = croise([0, 0], 4, [4, 0], 4, 1), HAUT = croise([0, 0], 5, [6, 0], 4, -1), BAS = croise([1.8, 2.4], 3, [6, 0], 3, 1);

  /* ------------------------------------------------------------------ 4 ans */
  var ROUES4 = [
    { type: 'roues', titre: 'La roue qui manque', montre: true,
      dire: 'Le manège ne tourne plus : il manque une roue ! Glisse la roue sur le petit rond.',
      bravo: 'Bravo ! Les dents se touchent : le manège tourne !',
      roues: [R(0, 0, 20, M), R(8, 0, 20, { machine: 'manege' })], axes: [A(4, 0)], tiroir: [20], solution: [20] },
    { type: 'roues', titre: 'La petite roue',
      dire: 'Quelle roue rentre dans le trou ? Essaie !',
      bravo: 'Oui ! La petite roue rentre juste entre les deux.',
      roues: [R(0, 0, 20, M), R(6, 0, 20, { machine: 'helice' })], axes: [A(3, 0)], tiroir: [30, 10], solution: [10] },
    { type: 'roues', titre: 'La grande roue',
      dire: 'Il faut que les dents se touchent. Quelle roue est assez grande ?',
      bravo: 'Bien vu ! Il fallait la grande roue pour toucher les deux autres.',
      roues: [R(0, 0, 10, M), R(8, 0, 10, { machine: 'fleur' })], axes: [A(4, 0)], tiroir: [10, 30, 20], solution: [30] },
    { type: 'quiz', question: 'sens', titre: 'En sens contraire', montre: true,
      dire: 'Regarde la flèche du moteur. Dans quel sens va tourner l’autre roue ? Touche la bonne flèche.',
      bravo: 'Oui ! Deux roues qui se touchent tournent en sens contraire.',
      explique: 'Regarde : deux roues qui se touchent tournent en sens contraire.',
      roues: [R(0, 0, 20, M), R(4, 0, 20)], cible: 1, reponse: -1 },
    { type: 'roues', titre: 'Deux roues à poser',
      dire: 'Il manque deux roues. Trouve la bonne place pour chacune.',
      bravo: 'Super ! Toutes les roues se touchent : la boîte à musique joue.',
      roues: [R(0, 0, 20, M), R(10, 0, 20, { machine: 'musique' })], axes: [A(4, 0), A(7, 0)], tiroir: [10, 20], solution: [20, 10] },
    { type: 'quiz', question: 'sens', titre: 'Et la dernière ?',
      dire: 'Trois roues à la suite. Dans quel sens va tourner la dernière ? Touche la bonne flèche.',
      bravo: 'Bravo ! Un coup dans un sens, un coup dans l’autre : la dernière tourne comme la première.',
      explique: 'Regarde : la roue du milieu tourne à l’envers, et la dernière tourne comme la première.',
      roues: [R(0, 0, 20, { moteur: -1 }), R(3, 0, 10), R(6, 0, 20)], cible: 2, reponse: -1 },
    { type: 'quiz', question: 'rapide', titre: 'La plus rapide', montre: true,
      dire: 'Regarde bien les roues tourner. Touche celle qui tourne le plus vite !',
      bravo: 'Oui ! La petite roue tourne le plus vite.',
      explique: 'Regarde le point blanc de chaque roue : c’est la plus petite roue qui fait le plus de tours.',
      roues: [R(0, 0, 20, M), R(3, 0, 10), R(7, 0, 30)], reponse: 1 },
    { type: 'quiz', question: 'lente', titre: 'La plus lente',
      dire: 'Et maintenant, touche la roue qui tourne le plus lentement.',
      bravo: 'Bravo ! La grande roue tourne le plus lentement.',
      explique: 'Regarde le point blanc de chaque roue : c’est la plus grande roue qui met le plus de temps à faire un tour.',
      roues: [R(0, 0, 10, M), R(3, 0, 20), R(8, 0, 30)], reponse: 2 },
    { type: 'roues', titre: 'Le chemin qui tourne',
      dire: 'Le chemin des roues tourne au coin. Pose les roues pour aller jusqu’au manège.',
      bravo: 'Bravo ! Le mouvement passe de roue en roue jusqu’au manège.',
      roues: [R(0, 0, 20, M), R(4, 6, 20, { machine: 'manege' })], axes: [A(4, 0), A(4, 3)], tiroir: [20, 10, 30], solution: [20, 10] }
  ];
  var BASCULE4 = [
    { type: 'lourd', titre: 'Qui est le plus lourd ?', montre: true,
      dire: 'La bascule penche. Touche la caisse la plus lourde !',
      bravo: 'Oui ! Le côté le plus lourd descend.',
      caisses: [3, 1], reponse: 0 },
    { type: 'lourd', titre: 'Encore une pesée',
      dire: 'Et maintenant, quelle caisse est la plus lourde ?',
      bravo: 'Bravo ! La caisse qui descend est la plus lourde.',
      caisses: [1, 2], reponse: 1 },
    { type: 'bascule', titre: 'Deux robots pareils', bras: 3, montre: true,
      dire: 'Le robot veut jouer à la bascule avec son jumeau. Où doit-il s’asseoir pour que la bascule soit bien à plat ?',
      bravo: 'Bravo ! Même poids, même distance : la bascule est à plat.',
      fixes: [{ d: -2, p: 2 }], pieces: [2], solution: [2] },
    { type: 'bascule', titre: 'Le petit et le gros', bras: 3,
      dire: 'Le petit robot est plus léger. Où doit-il s’asseoir pour que la bascule soit bien à plat ?',
      bravo: 'Oui ! Le plus léger s’assoit plus loin du milieu.',
      fixes: [{ d: -1, p: 2 }], pieces: [1], solution: [2] },
    { type: 'bascule', titre: 'Le gros robot', bras: 3,
      dire: 'Le petit robot est assis tout au bout. Où le gros robot doit-il s’asseoir pour que la bascule soit bien à plat ?',
      bravo: 'Bravo ! Le plus lourd s’assoit tout près du milieu.',
      fixes: [{ d: -3, p: 1 }], pieces: [3], solution: [1] },
    { type: 'bascule', titre: 'Deux contre un', bras: 3,
      dire: 'Deux petits robots contre un moyen. Trouve leurs places pour que la bascule soit bien à plat.',
      bravo: 'Super ! À deux, les petits robots font le poids.',
      fixes: [{ d: -2, p: 2 }], pieces: [1, 1], solution: [1, 3] }
  ];
  var PENTE4 = [
    { type: 'pente', titre: 'La cloche', montre: true, but: 'cloche', a: 2, depart: 1,
      dire: 'Lève la planche avec la flèche, puis lâche la bille. Fais sonner la cloche !',
      bravo: 'Ding ! Plus la planche est penchée, plus la bille va loin.' },
    { type: 'pente', titre: 'La cloche est loin', but: 'cloche', a: 4, depart: 2,
      dire: 'La cloche est plus loin. Penche bien la planche !',
      bravo: 'Ding ! La bille est partie de plus haut : elle a roulé plus loin.' },
    { type: 'pente', titre: 'Sur l’étoile', but: 'tapis', a: 3, depart: 5,
      dire: 'La bille doit s’arrêter sur l’étoile. Ni trop loin, ni trop près !',
      bravo: 'Pile sur l’étoile ! Tu as trouvé la bonne pente.' },
    { type: 'pente', titre: 'Tout doucement', but: 'tapis', a: 1, depart: 3,
      dire: 'L’étoile est tout près. Il faut une toute petite pente.',
      bravo: 'Bravo ! Une petite pente, et la bille roule tout doucement.' },
    { type: 'pente', titre: 'Tout au bout', but: 'tapis', a: 5, depart: 2,
      dire: 'L’étoile est tout au bout. Quelle pente faut-il ?',
      bravo: 'Bravo ! La plus grande pente pour aller le plus loin.' },
    { type: 'pente', titre: 'Le tapis qui gratte', but: 'tapis', a: 2, depart: 2, rugueux: true,
      dire: 'Attention, ce tapis gratte : il freine la bille. Fais-la s’arrêter sur l’étoile.',
      bravo: 'Bien joué ! Sur le tapis qui gratte, la bille va moins loin : il faut pencher plus.' }
  ];
  var MACHINES4 = [
    { type: 'roues', titre: 'La pièce qui manque', montre: true,
      dire: 'Il manque une pièce dans la machine. Laquelle rentre dans le trou ?',
      bravo: 'Bravo ! Tu as trouvé la pièce qui manquait.',
      roues: [R(0, 0, 20, M), R(4, 0, 20), R(10, 0, 20, { machine: 'manege' })], axes: [A(7, 0)], tiroir: [20, 10, 30], solution: [10] },
    { type: 'roues', titre: 'Le manège et le moulin',
      dire: 'Le moteur est au milieu. Fais tourner le manège et le moulin en même temps !',
      bravo: 'Bravo ! Un seul moteur fait tourner deux machines.',
      roues: [R(0, 0, 20, M), R(-6, 0, 20, { machine: 'manege' }), R(7, 0, 10, { machine: 'helice' })], axes: [A(-3, 0), A(4, 0)],
      tiroir: [20, 30, 10], solution: [10, 20] },
    { type: 'roues', titre: 'La boîte à musique',
      dire: 'Le chemin fait des zigzags. Pose trois roues pour faire jouer la boîte à musique.',
      bravo: 'Quelle jolie musique ! Toutes les roues tournent ensemble.',
      roues: [R(0, 0, 10, M), R(9, 4, 20, { machine: 'musique' })], axes: [A(3, 0), A(3, 4), A(6, 4)], tiroir: [10, 20, 30, 20], solution: [20, 20, 10] },
    { type: 'roues', titre: 'L’atelier en fête',
      dire: 'Trois machines à réparer ! Fais-les tourner toutes les trois.',
      bravo: 'Bravo ! Tout l’atelier tourne grâce à toi.',
      roues: [R(0, 0, 20, M), R(-6, 0, 20, { machine: 'manege' }), R(7, 0, 10, { machine: 'helice' }), R(0, 7, 10, { machine: 'musique' })],
      axes: [A(-3, 0), A(4, 0), A(0, 4)], tiroir: [20, 10, 30, 20], solution: [10, 20, 20] }
  ];

  /* ------------------------------------------------------------------ 7 ans */
  var SENS7 = [
    { type: 'quiz', question: 'sens', titre: 'Trois roues', montre: true,
      dire: 'Le moteur va tourner dans le sens de la flèche. Dans quel sens tournera la dernière roue ?',
      bravo: 'Exact ! Chaque roue inverse le sens : la première et la troisième tournent pareil.',
      explique: 'Chaque roue tourne à l’envers de sa voisine : la deuxième est inversée, la troisième retrouve le sens du moteur.',
      roues: [R(0, 0, 20, M), R(4, 0, 20), R(8, 0, 20)], cible: 2, reponse: 1 },
    { type: 'quiz', question: 'sens', titre: 'Quatre roues',
      dire: 'Une roue de plus ! Suis le mouvement de roue en roue : dans quel sens tournera la dernière ?',
      bravo: 'Oui ! Avec quatre roues, la dernière tourne à l’envers du moteur.',
      explique: 'Quatre roues : le sens change trois fois. La dernière tourne à l’envers du moteur.',
      roues: [R(0, 0, 20, M), R(3, 0, 10), R(6, 0, 20), R(9, 0, 10)], cible: 3, reponse: -1 },
    { type: 'quiz', question: 'sens', titre: 'Pair ou impair ?',
      dire: 'Des roues en serpent. Astuce : compte-les. Nombre pair ou impair ? Dans quel sens tournera la dernière ?',
      bravo: 'Bravo ! Nombre pair de roues : la dernière tourne à l’envers de la première.',
      explique: 'Six roues, c’est un nombre pair : la dernière tourne à l’envers de la première.',
      roues: [R(0, 0, 20, M), R(3, 0, 10), R(6, 0, 20), R(6, 4, 20), R(3, 4, 10), R(1, 4, 10)], cible: 5, reponse: -1 },
    { type: 'quiz', question: 'sens', titre: 'Petites et grandes',
      dire: 'Cinq roues de toutes les tailles. Dans quel sens tournera la dernière ?',
      bravo: 'Exact ! La taille ne change rien au sens : nombre impair de roues, même sens que la première.',
      explique: 'La taille des roues ne change pas le sens. Cinq roues, nombre impair : même sens que la première.',
      roues: [R(0, 0, 10, { moteur: -1 }), R(4, 0, 30), R(8, 0, 10), R(11, 0, 20), R(14, 0, 10)], cible: 4, reponse: -1 },
    { type: 'roues', titre: 'Dans le bon sens',
      dire: 'Le manège doit tourner à l’envers du moteur. Deux chemins sont possibles : lequel choisir ?',
      indice: 'Chaque roue inverse le sens. Pour finir à l’envers du moteur, il faut un nombre pair de roues, en comptant celles du moteur et du manège.',
      bravo: 'Bien joué ! Quatre roues à la suite : le manège tourne à l’envers du moteur.',
      roues: [R(0, 0, 20, M), R(8, 0, 20, { machine: 'manege', but: { sens: -1 } })], axes: [A(4, -3), A(3, 0), A(5, 0)],
      tiroir: [30, 10, 10], solution: [0, 10, 10] },
    { type: 'quiz', question: 'bloque', titre: 'Le triangle',
      dire: 'Trois roues qui se touchent toutes les trois. Si le moteur démarre, est-ce que ça tourne ?',
      bravo: 'Exact ! Chaque roue voudrait tourner à l’envers de ses deux voisines : impossible, tout se bloque.',
      explique: 'Deux voisines tournent en sens contraire. Ici, la troisième touche les deux autres : elle ne peut pas tourner à l’envers des deux. Tout est bloqué.',
      roues: [R(0, 0, 20, M), R(4, 0, 20), R(TRI[0], TRI[1], 20)], reponse: false },
    { type: 'roues', titre: 'La roue de trop',
      dire: 'La machine est bloquée ! Une roue est en trop. Touche-la pour l’enlever.',
      indice: 'Trois roues qui se touchent en triangle se bloquent. Quelle roue peut partir sans couper le chemin du moteur au moulin ?',
      bravo: 'Débloqué ! Sans le triangle, les roues tournent de nouveau.',
      roues: [R(0, 0, 20, M), R(8, 0, 20, { machine: 'helice' })], axes: [A(4, 0, { depart: 20 }), A(TRI[0], TRI[1], { depart: 20 })],
      tiroir: [], solution: [20, 0] }
  ];
  var VITESSE7 = [
    { type: 'quiz', question: 'vite', titre: 'La plus rapide', montre: true,
      dire: 'La petite roue entraîne la grande. Laquelle fera le plus de tours ?',
      bravo: 'Oui ! La petite roue a moins de dents : elle doit faire plus de tours.',
      explique: 'Les dents avancent une par une. La petite roue a moins de dents : elle fait plus de tours.',
      roues: [R(0, 0, 10, M), R(4, 0, 30)], paire: [0, 1], reponse: 0 },
    { type: 'quiz', question: 'tours', titre: '10 dents et 20 dents',
      dire: 'La roue de 10 dents entraîne la roue de 20 dents. Quand la petite fait 2 tours, combien de tours fait la grande ?',
      bravo: 'Exact ! 2 tours de 10 dents, c’est 20 dents : juste 1 tour de la grande.',
      explique: '2 tours de la petite font passer 20 dents : c’est exactement 1 tour de la grande.',
      roues: [R(0, 0, 10, M), R(3, 0, 20)], cible: 1, toursMoteur: 2, choix: [1, 2, 4], reponse: 1 },
    { type: 'quiz', question: 'tours', titre: 'La grande entraîne la petite',
      dire: 'Maintenant, c’est la roue de 20 dents qui entraîne celle de 10. Quand la grande fait 3 tours, combien en fait la petite ?',
      bravo: 'Bravo ! 3 tours de 20 dents, c’est 60 dents : 6 tours de la petite.',
      explique: '3 tours de la grande font passer 60 dents : la petite, qui en a 10, fait 6 tours.',
      roues: [R(0, 0, 20, M), R(3, 0, 10)], cible: 1, toursMoteur: 3, choix: [1, 3, 6], reponse: 6 },
    { type: 'quiz', question: 'tours', titre: 'La roue du milieu',
      dire: 'Une grande roue relie deux petites roues de 10 dents. Quand la première fait 3 tours, combien en fait la dernière ?',
      bravo: 'Bien vu ! La roue du milieu passe les dents une par une : elle ne change pas la vitesse.',
      explique: 'La roue du milieu transmet chaque dent. La première et la dernière ont 10 dents : elles font le même nombre de tours.',
      roues: [R(0, 0, 10, M), R(4, 0, 30), R(8, 0, 10)], cible: 2, toursMoteur: 3, choix: [1, 3, 9], reponse: 3 },
    { type: 'roues', titre: 'Deux fois plus vite', compte: true,
      dire: 'Pose une roue sur le moteur et une sur le manège. Le manège doit tourner 2 fois plus vite que le moteur.',
      indice: 'Moins une roue a de dents, plus elle tourne vite. Pour aller 2 fois plus vite, le manège doit avoir 2 fois moins de dents que le moteur.',
      bravo: 'Gagné ! 20 dents entraînent 10 dents : le manège fait 2 tours quand le moteur en fait 1.',
      roues: [], axes: [A(0, 0, { moteur: 1 }), A(3, 0, { machine: 'manege', but: { vite: [2, 1] } })], tiroir: [10, 20, 30], solution: [20, 10] },
    { type: 'roues', titre: 'Trois fois moins vite', compte: true,
      dire: 'Ce manège va trop vite ! Il doit tourner 3 fois moins vite que le moteur.',
      indice: 'Plus une roue a de dents, plus elle tourne lentement. Pour aller 3 fois moins vite, le manège doit avoir 3 fois plus de dents que le moteur.',
      bravo: 'Bravo ! 10 dents entraînent 30 dents : il faut 3 tours de moteur pour 1 tour de manège.',
      roues: [], axes: [A(0, 0, { moteur: 1 }), A(4, 0, { machine: 'manege', but: { vite: [1, 3] } })], tiroir: [20, 30, 10, 20], solution: [10, 30] },
    { type: 'roues', titre: 'Chacun sa vitesse', compte: true,
      dire: 'Un moteur, deux machines. Le manège : 2 fois moins vite que le moteur. Le moulin : 3 fois moins vite.',
      indice: 'Le manège doit avoir 2 fois plus de dents que le moteur, et le moulin 3 fois plus.',
      bravo: 'Parfait ! La même petite roue entraîne une roue de 20 dents et une roue de 30 dents.',
      roues: [], axes: [A(0, 0, { moteur: 1 }), A(-3, 0, { machine: 'manege', but: { vite: [1, 2] } }), A(4, 0, { machine: 'helice', but: { vite: [1, 3] } })],
      tiroir: [20, 10, 30, 20], solution: [10, 20, 30] }
  ];
  var LEVIERS7 = [
    { type: 'bascule', titre: 'À égalité', bras: 4, montre: true,
      dire: 'Accroche le poids à droite pour mettre le levier à l’équilibre.',
      bravo: 'Équilibre ! 2 × 2 à gauche, 2 × 2 à droite.',
      fixes: [{ d: -2, p: 2 }], pieces: [2], solution: [2] },
    { type: 'bascule', titre: 'Poids × distance', bras: 4,
      dire: 'À gauche : 3 × 2 = 6. Où accrocher le poids de 2 pour faire 6 aussi ?',
      bravo: 'Oui ! 2 × 3 = 6 : un poids plus léger, mais plus loin du pivot.',
      fixes: [{ d: -2, p: 3 }], pieces: [2], solution: [3] },
    { type: 'bascule', titre: 'Le petit poids', bras: 4,
      dire: 'Un gros poids de 4 est tout près du pivot. Où accrocher le petit poids de 1 pour l’équilibrer ?',
      bravo: 'Bravo ! 1 × 4 = 4 × 1 : loin du pivot, un petit poids en vaut un gros.',
      fixes: [{ d: -1, p: 4 }], pieces: [1], solution: [4] },
    { type: 'bascule', titre: 'Quel poids ?', bras: 4, places: [2], unSeul: true,
      dire: 'Un seul crochet à droite, à la distance 2. Quel poids faut-il y accrocher ?',
      bravo: 'Exact ! À gauche 2 × 3 = 6 ; à droite il fallait 3 × 2 = 6.',
      fixes: [{ d: -3, p: 2 }], pieces: [1, 2, 3], solution: [0, 0, 2] },
    { type: 'bascule', titre: 'Soulever la caisse', bras: 4, but: 'soulever',
      dire: 'La caisse pèse 6, le poids seulement 2. Où le poser pour soulever la caisse ?',
      bravo: 'La caisse décolle ! 2 × 4 = 8, c’est plus que 6 × 1. Avec un levier, un petit soulève un gros.',
      fixes: [{ d: -1, p: 6, caisse: true }], pieces: [2], solution: [4] },
    { type: 'bascule', titre: 'Le grand équilibre', bras: 4,
      dire: 'À gauche : 3 × 2 et 1 × 3, cela fait 9. Accroche les deux poids pour faire 9 à droite.',
      bravo: 'Parfait ! 2 × 4 + 1 × 1 = 9 des deux côtés.',
      fixes: [{ d: -2, p: 3 }, { d: -3, p: 1 }], pieces: [2, 1], solution: [4, 1] }
  ];
  var POULIES7 = [
    { type: 'poulie', mode: 'tirer', brins: 1, charge: 4, hauteur: 2, titre: 'Tirer pour monter', montre: true,
      dire: 'Tire la corde vers le bas pour monter la caisse jusqu’à l’étagère.',
      bravo: 'Avec une poulie, on tire vers le bas pour faire monter : c’est plus commode, mais pas moins lourd.',
      question: { texte: 'Tu as tiré 2 m de corde. De combien la caisse est-elle montée ?', choix: [1, 2, 4], unite: ' m', sur: 'caisse', reponse: 2,
        explique: 'Avec une seule poulie, la caisse monte d’autant que la corde descend : 2 m.' } },
    { type: 'poulie', mode: 'contrepoids', brins: 1, charge: 6, hauteur: 2, titre: 'Le robot contrepoids',
      dire: 'La caisse pèse 6 kg. Quel robot, en s’accrochant à la corde, la fera monter ?',
      bravo: 'Oui ! Avec une poulie simple, il faut tirer plus fort que le poids de la caisse.',
      choix: [4, 6, 8], reponse: 8 },
    { type: 'poulie', mode: 'tirer', brins: 2, charge: 4, hauteur: 2, titre: 'Le palan',
      dire: 'Voici un palan : la caisse pend à une poulie qui monte avec elle. Tire la corde et regarde bien les compteurs.',
      bravo: 'Avec le palan, deux brins de corde portent la caisse : c’est 2 fois plus facile, mais il faut tirer 2 fois plus de corde.',
      question: { texte: 'La caisse est montée de 2 m. Combien de corde as-tu tirée ?', choix: [2, 4, 8], unite: ' m', sur: 'corde', reponse: 4,
        explique: 'Deux brins portent la caisse : pour la monter de 2 m, chaque brin raccourcit de 2 m. Il faut tirer 4 m.' } },
    { type: 'poulie', mode: 'contrepoids', brins: 2, charge: 6, hauteur: 2, titre: 'Deux fois plus facile',
      dire: 'La caisse pèse encore 6 kg, mais avec le palan. Quel est le plus petit robot qui la fera monter ?',
      bravo: 'Exact ! Le palan divise l’effort par 2 : il suffit de tirer plus fort que 3 kg.',
      choix: [2, 3, 4], reponse: 4 },
    { type: 'poulie', mode: 'systeme', charge: 8, robot: 5, hauteur: 2, titre: 'Poulie ou palan ?',
      dire: 'La caisse pèse 8 kg et le robot seulement 5 kg. Que faut-il installer pour qu’il la soulève ?',
      bravo: 'Bravo ! Avec le palan, 8 kg se soulèvent comme 4 kg : le robot de 5 kg y arrive.',
      choix: [1, 2], reponse: 2 }
  ];
  // Le plan incliné : un chariot de « charge » kg, une estrade haute de « hauteur » m, une planche longue de « planche » m.
  // Sur la planche (chariot à roulettes, sans frottement), l'effort vaut charge × hauteur ÷ longueur.
  var PLAN7 = [
    { type: 'plan', mode: 'pousser', planche: 2, hauteur: 1, charge: 12, titre: 'La planche', montre: true,
      dire: 'Le chariot pèse 12 kg : trop lourd à soulever ! Pousse-le sur la planche jusqu’à l’estrade.',
      bravo: 'Sur la planche, le chariot semble moins lourd : on pousse 6 kg au lieu d’en soulever 12.',
      question: { texte: 'La planche mesure 2 m pour monter de 1 m. Quel effort a-t-il fallu pour pousser les 12 kg ?', choix: [3, 6, 12], unite: ' kg', sur: 'effort', reponse: 6,
        explique: 'La planche est 2 fois plus longue que l’estrade n’est haute : l’effort est divisé par 2. 12 ÷ 2 = 6 kg.' } },
    { type: 'plan', mode: 'robot', planche: 2, hauteur: 1, charge: 12, titre: 'Quel robot ?',
      dire: 'Le chariot pèse 12 kg. La planche mesure 2 m pour monter de 1 m. Quel est le plus petit robot qui le poussera jusqu’en haut ?',
      bravo: 'Exact ! Avec cette planche, l’effort est divisé par 2 : il faut pousser plus fort que 6 kg.',
      choix: [4, 6, 8], reponse: 8 },
    { type: 'plan', mode: 'pousser', planche: 4, hauteur: 1, charge: 12, titre: 'La longue planche',
      dire: 'Voici une planche bien plus longue : la pente est toute douce. Pousse le chariot et regarde bien les compteurs.',
      bravo: 'Avec une planche 4 fois plus longue que l’estrade n’est haute, on pousse 4 fois moins fort, mais le chemin est 4 fois plus long.',
      question: { texte: 'Le chariot est monté de 1 m. Quelle longueur de planche a-t-il parcourue ?', choix: [1, 2, 4], unite: ' m', sur: 'chemin', reponse: 4,
        explique: 'Pour monter de 1 m, le chariot a roulé d’un bout à l’autre de la planche : 4 m.' } },
    { type: 'plan', mode: 'robot', planche: 4, hauteur: 1, charge: 20, titre: 'Le gros chariot',
      dire: 'Ce chariot pèse 20 kg. La planche mesure 4 m pour monter de 1 m. Quel est le plus petit robot qui le poussera jusqu’en haut ?',
      bravo: 'Exact ! La planche divise l’effort par 4 : il faut pousser plus fort que 5 kg.',
      choix: [4, 5, 6], reponse: 6 },
    { type: 'plan', mode: 'planche', hauteur: 2, charge: 12, robot: 5, titre: 'Quelle planche ?',
      dire: 'Le chariot pèse 12 kg, l’estrade est à 2 m de haut et le robot ne pousse que 5 kg. Quelle planche lui faut-il ?',
      bravo: 'Bravo ! La planche de 6 m est 3 fois plus longue que l’estrade n’est haute : 12 kg se poussent comme 4 kg.',
      choix: [3, 4, 6], reponse: 6 }
  ];
  var MACHINES7 = [
    { type: 'roues', titre: 'Plus vite, dans le même sens', compte: true,
      dire: 'Le moulin doit tourner 2 fois plus vite que le moteur, et dans le même sens. Attention : deux chemins à la fois, ça bloque !',
      indice: 'Compte les roues : avec une seule roue entre les deux, le moulin retrouve le sens du moteur. La taille de cette roue ne change pas la vitesse.',
      bravo: 'Bien pensé ! Une seule roue entre les deux : le sens du moteur est retrouvé, et la vitesse est doublée.',
      roues: [R(0, 0, 20, M), R(6, 0, 10, { machine: 'helice', but: { sens: 1, vite: [2, 1] } })],
      axes: [A(HAUT[0], HAUT[1]), A(1.8, 2.4), A(BAS[0], BAS[1])], tiroir: [10, 30, 20], solution: [30, 0, 0] },
    { type: 'quiz', question: 'tours', titre: 'La roue double',
      dire: 'Deux roues collées sur le même axe tournent ensemble. Le moteur fait 4 tours : combien de tours fait la dernière roue ?',
      bravo: 'Exact ! La vitesse est divisée par 2, puis encore par 2 : 4 tours deviennent 1 tour.',
      explique: '10 dents entraînent 20 dents : 2 fois moins vite. La petite roue collée dessus entraîne encore 20 dents : encore 2 fois moins vite.',
      roues: [R(0, 0, 10, M), R(3, 0, 20, { axe: 'a' }), R(3, 0, 10, { axe: 'a', c: 1 }), R(6, 0, 20, { c: 1 })],
      cible: 3, toursMoteur: 4, choix: [1, 2, 4, 8], reponse: 1 },
    { type: 'roues', titre: 'Le manège tout doux', compte: true,
      dire: 'Trois axes à garnir. Le manège doit tourner 2 fois moins vite que le moteur, et dans le même sens.',
      indice: 'Le manège doit avoir 2 fois plus de dents que le moteur. La roue du milieu, elle, ne change pas la vitesse.',
      bravo: 'Gagné ! Seules la première et la dernière roue comptent pour la vitesse : 20 dents et 40 dents.',
      roues: [], axes: [A(0, 0, { moteur: 1 }), A(3, 0), A(8, 0, { machine: 'manege', but: { sens: 1, vite: [1, 2] } })],
      tiroir: [10, 20, 30, 40], solution: [20, 10, 40] },
    { type: 'quiz', question: 'sens', titre: 'Le piège de la roue double',
      dire: 'Attention à la roue double : ses deux roues sont collées. Dans quel sens tournera la grande roue verte ?',
      bravo: 'Bravo ! Les deux roues collées tournent ensemble : il n’y a que deux changements de sens.',
      explique: 'La roue double tourne à l’envers du moteur, d’un seul bloc. La grande roue qu’elle entraîne retrouve le sens du moteur.',
      roues: [R(0, 0, 20, M), R(4, 0, 20, { axe: 'a' }), R(4, 0, 10, { axe: 'a', c: 1 }), R(8, 0, 30, { c: 1 })], cible: 3, reponse: 1 },
    { type: 'roues', titre: 'La grande machine', compte: true,
      dire: 'Le manège : même sens que le moteur, 2 fois moins vite. Le moulin : sens contraire, 2 fois plus vite. Et gare au triangle !',
      indice: 'Le moteur a 20 dents. Pour aller 2 fois moins vite, il faut 2 fois plus de dents. Pour aller 2 fois plus vite, 2 fois moins de dents.',
      bravo: 'Magnifique ! Sens, vitesse, blocage : tu sais régler toutes les machines.',
      roues: [R(0, 0, 20, M)],
      axes: [A(4, 0), A(10, 0, { machine: 'manege', but: { sens: 1, vite: [1, 2] } }), A(-3, 0, { machine: 'helice', but: { sens: -1, vite: [2, 1] } }), A(TRI[0], TRI[1], { depart: 20 })],
      tiroir: [40, 10, 20], solution: [20, 40, 10, 0] }
  ];

  var ATELIERS = {
    '4': [
      { cle: 'roues', nom: 'Les roues dentées', quoi: 'Pose les roues qui manquent', icone: 'roues', defis: ROUES4 },
      { cle: 'bascule', nom: 'La bascule', quoi: 'Lourd, léger, équilibre', icone: 'bascule', defis: BASCULE4 },
      { cle: 'pente', nom: 'La bille qui roule', quoi: 'Penche la planche', icone: 'pente', defis: PENTE4 },
      { cle: 'machines', nom: 'Les machines', quoi: 'Répare tout l’atelier', icone: 'machines', defis: MACHINES4 }
    ],
    '7': [
      { cle: 'sens', nom: 'Le sens des roues', quoi: 'Pair, impair et triangle bloqué', icone: 'roues', defis: SENS7 },
      { cle: 'vitesse', nom: 'Vite ou lentement', quoi: 'Compter les dents et les tours', icone: 'vitesse', defis: VITESSE7 },
      { cle: 'leviers', nom: 'Les leviers', quoi: 'Poids × distance', icone: 'bascule', defis: LEVIERS7 },
      { cle: 'poulies', nom: 'Les poulies', quoi: 'Poulie simple et palan', icone: 'poulie', defis: POULIES7 },
      { cle: 'plan', nom: 'Le plan incliné', quoi: 'Une pente pour pousser moins fort', icone: 'plan', defis: PLAN7 },
      { cle: 'machines', nom: 'Les grandes machines', quoi: 'Sens, vitesse et pièges', icone: 'machines', defis: MACHINES7 }
    ]
  };

  /* ------------------------------------------------------------------ règles (partagées avec verifier.js) */
  // les roues d'un défi, une fois posées : pose[i] = nombre de dents sur l'axe i (0 = rien)
  function scene(defi, pose) {
    var l = (defi.roues || []).map(function (r, i) { var c = R(0, 0, r.z, r); c.x = r.x; c.y = r.y; c.fixe = i; return c; });
    (defi.axes || []).forEach(function (a, i) {
      var z = pose ? pose[i] : 0; if (!z) return;
      var c = R(0, 0, z, a); c.x = a.x; c.y = a.y; c.z = z; c.axeLibre = i; delete c.depart; l.push(c);
    });
    return l;
  }
  function depart(defi) { return (defi.axes || []).map(function (a) { return a.depart || 0; }); }
  function tiroir(defi) { return (defi.axes || []).filter(function (a) { return a.depart; }).map(function (a) { return a.depart; }).concat(defi.tiroir || []); }
  function butAtteint(but, e) {
    if (!e || e.bloque || !e.v) return false;
    if (!but) return true;
    if (but.sens && e.sens !== but.sens) return false;
    if (but.vite && !Sim.egal(Sim.frac(Math.abs(e.w.n), e.w.d), Sim.frac(but.vite[0], but.vite[1]))) return false;
    return true;
  }
  // rend { gagne, res, machines: [{ i (indice dans la scène ou −1), ok }] }
  function juge(defi, pose) {
    var sc = scene(defi, pose), res = Sim.engrenages(sc), machines = [], tout = !res.bloque && !res.chevauche.length;
    (defi.roues || []).forEach(function (r, i) { if (r.machine) machines.push({ machine: r.machine, but: r.but, i: i }); });
    (defi.axes || []).forEach(function (a, i) {
      if (!a.machine) return;
      var k = -1; sc.forEach(function (c, n) { if (c.axeLibre === i) k = n; });
      machines.push({ machine: a.machine, but: a.but, i: k, axe: i });
    });
    machines.forEach(function (m) { m.ok = m.i >= 0 && butAtteint(m.but, res.roues[m.i]); if (!m.ok) tout = false; });
    return { gagne: tout && machines.length > 0, res: res, scene: sc, machines: machines };
  }
  // la bonne réponse d'une question, calculée par la simulation
  function reponse(defi) {
    var sc = scene(defi), res = Sim.engrenages(sc), m = -1;
    sc.forEach(function (r, i) { if (r.moteur) m = i; });
    if (defi.question === 'sens') return res.roues[defi.cible].sens;
    if (defi.question === 'bloque') return !res.bloque;
    if (defi.question === 'tours') return Math.abs(res.roues[defi.cible].v / res.roues[m].v) * defi.toursMoteur;
    // combien de tours de moteur pour que la cible en fasse toursCible ; ou pour que chaque roue ait fait un nombre entier de tours
    if (defi.question === 'moteur') return defi.toursCible * res.roues[defi.cible].w.d / Math.abs(res.roues[defi.cible].w.n);
    if (defi.question === 'repere') return res.roues.reduce(function (p, e) { return p * Sim.frac(p, e.w.d).d; }, 1);
    if (defi.question === 'rapide' || defi.question === 'lente') {
      var mieux = -1, ex = false;
      res.roues.forEach(function (e, i) {
        var v = Math.abs(e.v), vm = mieux < 0 ? null : Math.abs(res.roues[mieux].v);
        if (vm === null || (defi.question === 'rapide' ? v > vm : v < vm)) { mieux = i; ex = false; } else if (v === vm) ex = true;
      });
      return ex ? -1 : mieux;
    }
    if (defi.question === 'vite') {
      var a = Math.abs(res.roues[defi.paire[0]].v), b = Math.abs(res.roues[defi.paire[1]].v);
      return a > b ? 0 : b > a ? 1 : -1;
    }
  }
  // la bascule : pose[k] = distance choisie pour la pièce k (0 = pas posée)
  function pese(defi, pose) {
    var ch = defi.fixes.slice(), nb = 0, vus = {}, double = false;
    defi.pieces.forEach(function (p, k) { var d = pose ? pose[k] : 0; if (!d) return; nb++; if (vus[d]) double = true; vus[d] = 1; ch.push({ d: d, p: p }); });
    var l = Sim.levier(ch), complet = defi.unSeul ? nb === 1 : nb === defi.pieces.length;
    var ok = complet && !double && (defi.but === 'soulever' ? l.penche > 0 : l.penche === 0);
    return { gagne: ok, complet: complet, levier: l, charges: ch };
  }
  // le levier à la caisse mystère : essai = le poids supposé (null : le vrai)
  function suppose(defi, essai) { return Sim.levier(defi.fixes.map(function (c) { return { d: c.d, p: c.inconnu && essai != null ? essai : c.p }; })); }
  function places(defi) { var l = defi.places; if (!l) { l = []; for (var d = 1; d <= defi.bras; d++) l.push(d); } return l; }
  // la pente : 'gagne', 'court' ou 'long'
  function roule(defi, cran) {
    var c = Sim.bille(cran, defi.rugueux).cases;
    if (defi.but === 'cloche') return c >= defi.a - 0.01 ? 'gagne' : 'court';
    return Math.abs(c - defi.a) < 0.3 ? 'gagne' : c < defi.a ? 'court' : 'long';
  }

  // le plan incliné : +1 le chariot monte, 0 égalité (rien ne bouge), −1 trop lourd
  function pousse(defi, longueur, force) {
    var effort = Sim.plan(defi.charge, defi.hauteur, longueur).effort;
    return force > effort ? 1 : force === effort ? 0 : -1;
  }

  // Variété : d'une partie à l'autre, un défi change d'allure sans changer de leçon. c = { miroir, sens, ordre } :
  // miroir gauche-droite, moteur dans l'autre sens, tiroir mélangé (ordre[i] = la pièce du défi rangée à la place i).
  // verifier.js vérifie TOUTES les présentations de chaque défi.
  function facons(defi) {
    if (defi.type === 'lourd') return [{ miroir: false, sens: 1 }, { miroir: true, sens: 1 }];
    if (defi.type !== 'roues' && defi.type !== 'quiz') return [{ miroir: false, sens: 1 }];
    return [{ miroir: false, sens: 1 }, { miroir: true, sens: 1 }, { miroir: false, sens: -1 }, { miroir: true, sens: -1 }];
  }
  function tirer(defi, hasard) {
    hasard = hasard || Math.random;
    var f = facons(defi), c = f[Math.floor(hasard() * f.length) % f.length], n = (defi.tiroir || []).length, ordre = [], i, j, t;
    for (i = 0; i < n; i++) ordre.push(i);
    for (i = n - 1; i > 0; i--) { j = Math.floor(hasard() * (i + 1)); t = ordre[i]; ordre[i] = ordre[j]; ordre[j] = t; }
    return { miroir: c.miroir, sens: c.sens, ordre: ordre };
  }
  function presente(defi, c) {
    var d = {}, k;
    for (k in defi) d[k] = defi[k];
    if (!c) return d;
    if (defi.type === 'lourd') { if (c.miroir) { d.caisses = [defi.caisses[1], defi.caisses[0]]; d.reponse = 1 - defi.reponse; } return d; }
    if (defi.type !== 'roues' && defi.type !== 'quiz') return d;
    function tourne(r) {
      var o = {}, q;
      for (q in r) o[q] = r[q];
      if (c.miroir) o.x = -r.x;
      if (c.sens < 0) {
        if (r.moteur) o.moteur = -r.moteur;
        if (r.but && r.but.sens) { o.but = {}; for (q in r.but) o.but[q] = r.but[q]; o.but.sens = -r.but.sens; }
      }
      return o;
    }
    if (defi.roues) d.roues = defi.roues.map(tourne);
    if (defi.axes) d.axes = defi.axes.map(tourne);
    if (defi.tiroir && c.ordre && c.ordre.length === defi.tiroir.length) d.tiroir = c.ordre.map(function (i) { return defi.tiroir[i]; });
    if (defi.type === 'quiz' && defi.question === 'sens' && c.sens < 0) d.reponse = -defi.reponse;
    return d;
  }

  return { ATELIERS: ATELIERS, CRANS: 5, pousse: pousse, facons: facons, tirer: tirer, presente: presente, scene: scene, depart: depart, tiroir: tiroir, juge: juge, reponse: reponse, pese: pese, suppose: suppose, places: places, roule: roule, R: R, px: px };
});
