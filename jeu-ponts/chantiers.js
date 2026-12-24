// Les chantiers des deux âges. Chaque chantier porte sa solution : verifier.js (node verifier.js) la rejoue avec
// physique.js et vérifie aussi que les mauvaises réponses échouent. Poutres : [colonne, rang, colonne, rang],
// rang 0 = le tablier, rangs négatifs au-dessus, positifs en dessous.
(function (racine) {
  'use strict';
  function tablier(n) { var t = []; for (var i = 0; i < n; i++) t.push([i, 0, i + 1, 0]); return t; }
  function pont(o) {
    o.type = 'pont'; o.pas = 100; o.rangs = o.rangs || [-1, 1];
    o.ancres = [[0, 0], [o.portee, 0]].concat(o.ancres || []); o.fixes = tablier(o.portee);
    return o;
  }
  var POIDS = { souris: 1, lapin: 2, renard: 3, ours: 4 };

  var QUATRE = [
    { type: 'planche', portee: 250, rocher: 96, choix: [170, 320], animal: 'lapin', dire: 'Le lapin veut traverser. Touche une planche assez longue !' },
    { type: 'planche', portee: 230, rocher: 84, choix: [400, 190, 300], animal: 'souris', dire: 'Touche la bonne planche : ni trop courte, ni trop longue !' },
    { type: 'bascule', gauche: ['ours'], choix: ['souris', 'ours', 'lapin'], animal: 'renard', solution: [1], dire: 'Qui pèse aussi lourd que l’ours ? Touche-le !' },
    { type: 'pile', cible: 120, baseL: 150, blocs: [{ l: 120, h: 60 }, { l: 120, h: 60 }], ordre: [0, 1], animal: 'lapin', dire: 'Touche les blocs pour les empiler jusqu’au trait.' },
    { type: 'planche', portee: 300, rocher: 70, choix: [290, 240, 420, 370], animal: 'renard', dire: 'Regarde bien la largeur de la rivière, puis touche la bonne planche.' },
    { type: 'bascule', gauche: ['souris', 'souris'], choix: ['souris', 'ours', 'souris', 'souris'], animal: 'lapin', solution: [0, 2], dire: 'Il faut autant de souris de chaque côté. Touche des souris !' },
    { type: 'pile', cible: 132, baseL: 190, blocs: [{ l: 80, h: 44 }, { l: 170, h: 44 }, { l: 125, h: 44 }], ordre: [1, 2, 0], animal: 'ours', dire: 'Touche les blocs pour les empiler, le plus large en bas.' },
    { type: 'bascule', gauche: ['ours'], choix: ['lapin', 'souris', 'lapin', 'renard'], animal: 'souris', solution: [0, 2], dire: 'À plusieurs, on peut peser comme l’ours. Touche les animaux qu’il faut !' },
    { type: 'pile', cible: 132, baseL: 200, blocs: [{ l: 100, h: 33 }, { l: 180, h: 33 }, { l: 60, h: 33 }, { l: 140, h: 33 }], ordre: [1, 3, 0, 2], animal: 'ours', dire: 'Touche les blocs pour les empiler, du plus large au plus petit.' },
    { type: 'planche', portee: 340, rocher: 60, choix: [350, 440, 395, 310], animal: 'ours', dire: 'C’est la dernière rivière ! Touche la bonne planche pour l’ours.' }
  ];
  var QUATRE_LIBRE = { type: 'pile', libre: true, baseL: 220, animal: 'souris', dire: 'Construis la plus haute tour ! Touche les blocs pour les empiler.',
    blocs: [{ l: 190, h: 50 }, { l: 160, h: 50 }, { l: 130, h: 50 }, { l: 110, h: 44 }, { l: 90, h: 44 }, { l: 70, h: 44 }, { l: 54, h: 40 }, { l: 40, h: 40 }] };

  var SEPT = [
    pont({ portee: 2, ancres: [[1, 1]], budget: 1, vehicules: ['trottinette'], solution: [[1, 1, 1, 0]],
      titre: 'Le premier chantier', consigne: 'Le tablier est trop souple. Tire une poutre entre le rocher et le milieu du pont, puis teste.' }),
    { type: 'pont', forme: true, pas: 150, portee: 1, retrait: 86, rangs: [0, 1], ancres: [[0, 1], [1, 1]],
      fixes: [[0, 0, 1, 0], [0, 1, 0, 0], [1, 1, 1, 0]], budget: 1, vehicules: ['grenouille'], solution: [[0, 1, 1, 0]],
      titre: 'Le carré qui danse', consigne: 'Un carré se couche dès qu’on le pousse. Ajoute une seule poutre pour en faire deux triangles.' },
    pont({ portee: 2, budget: 3, vehicules: ['trottinette', 'voiture'], solution: [[0, 0, 1, -1], [1, -1, 2, 0], [1, -1, 1, 0]],
      titre: 'Le chapeau pointu', consigne: 'Pas de rocher ici. Construis un triangle au-dessus du pont pour tenir le milieu.' }),
    { type: 'balance', bras: 4, posees: [{ d: -3, p: 2 }], poids: [3], solution: [2],
      titre: 'La balance', consigne: 'Poids × distance doit être pareil des deux côtés. Où accrocher le 3 ?' },
    pont({ portee: 3, budget: 6, vehicules: ['trottinette', 'voiture'],
      solution: [[0, 0, 1, -1], [1, -1, 2, -1], [2, -1, 3, 0], [1, -1, 1, 0], [2, -1, 2, 0], [1, -1, 2, 0]],
      titre: 'Attention au carré', consigne: 'Un pont plus long. S’il reste un carré au milieu, il va se déformer : coupe-le en triangles.' }),
    { type: 'balance', bras: 4, posees: [{ d: -4, p: 1 }, { d: -1, p: 2 }], poids: [2], solution: [3],
      titre: 'Deux contre un', consigne: 'À gauche : 1 × 4 et 2 × 1. Où accrocher le 2 pour faire pareil ?' },
    pont({ portee: 3, ancres: [[0, 1], [3, 1]], budget: 3, vehicules: ['voiture', 'camionnette'],
      solution: [[0, 1, 1, 0], [3, 1, 2, 0]],
      titre: 'Par en dessous', consigne: 'Très peu de poutres ! Appuie le pont sur la falaise, par en dessous.' }),
    { type: 'balance', bras: 4, posees: [{ d: -2, p: 3 }, { d: -3, p: 1 }], poids: [2, 1], solution: [4, 1],
      titre: 'Le grand équilibre', consigne: 'À gauche : 3 × 2 et 1 × 3. Accroche le 2 et le 1 pour arriver au même total.' },
    pont({ portee: 4, ancres: [[2, 1]], budget: 4, vehicules: ['voiture', 'camion'],
      solution: [[2, 1, 2, 0], [2, 1, 1, 0], [2, 1, 3, 0]],
      titre: 'Le rocher du milieu', consigne: 'Le camion est lourd. Fais partir du rocher des poutres en éventail.' }),
    pont({ portee: 4, budget: 10, vehicules: ['voiture', 'camionnette', 'camion'],
      solution: [[0, 0, 1, -1], [1, -1, 2, -1], [2, -1, 3, -1], [3, -1, 4, 0], [1, -1, 1, 0], [2, -1, 2, 0], [3, -1, 3, 0], [1, -1, 2, 0], [3, -1, 2, 0]],
      titre: 'Le grand pont', consigne: 'Le plus long pont, sans rocher. Des triangles partout, et le camion passera !' })
  ];
  var SEPT_LIBRE = pont({ portee: 5, rangs: [-2, 1], ancres: [[0, 1], [5, 1]], budget: 26, libre: true, vehicules: [],
    solution: [[0, 0, 1, -1], [1, -1, 2, -1], [2, -1, 3, -1], [3, -1, 4, -1], [4, -1, 5, 0], [1, -1, 1, 0], [2, -1, 2, 0], [3, -1, 3, 0], [4, -1, 4, 0], [1, -1, 2, 0], [2, -1, 3, 0], [4, -1, 3, 0], [0, 1, 1, 0], [5, 1, 4, 0]],
    titre: 'Chantier libre', consigne: 'Construis le pont que tu veux. Les véhicules seront de plus en plus lourds : jusqu’où tiendra-t-il ?' });

  var C = { 4: QUATRE, 7: SEPT, libre: { 4: QUATRE_LIBRE, 7: SEPT_LIBRE }, POIDS: POIDS };
  if (typeof module !== 'undefined' && module.exports) module.exports = C; else racine.Chantiers = C;
})(this);
