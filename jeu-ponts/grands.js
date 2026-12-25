// La série difficile : dix chantiers après ceux de chantiers.js, vérifiés par le même verifier.js. Trois idées nouvelles :
//  - le câble : une poutre [colonne, rang, colonne, rang, 1] qui tire mais ne pousse pas (« cables » : combien on en a) ;
//  - les pièces : une poutre droite coûte 10, une poutre en travers 14 (« pieces » : ce qu'on peut dépenser) ;
//  - la balance pour peser : un poids mystère (m: true) se calcule une fois le bras en équilibre.
// « demande » : 'pousse' ou 'tire', la poutre sur laquelle porte la question posée après la traversée.
(function (racine) {
  'use strict';
  var C = typeof module !== 'undefined' && module.exports ? require('./chantiers.js') : racine.Chantiers;
  function pont(o) {
    o.type = 'pont'; o.pas = 100; o.rangs = o.rangs || [-1, 1]; o.fixes = [];
    o.ancres = [[0, 0], [o.portee, 0]].concat(o.ancres || []);
    for (var i = 0; i < o.portee; i++) o.fixes.push([i, 0, i + 1, 0]);
    return o;
  }
  C[9] = [
    { type: 'balance', bras: 5, posees: [{ d: -4, p: 3 }, { d: -1, p: 2 }, { d: 5, p: 1 }], poids: [2, 1], solution: [4, 1],
      titre: 'Déjà chargée', consigne: 'Le petit poids de droite compte aussi ! Accroche le 2 et le 1 pour égaler la gauche.',
      lecon: 'On fait la somme de chaque côté : 3 × 4 + 2 × 1 = 14, et le petit 1 posé au bout en valait déjà 5.' },
    pont({ portee: 3, ancres: [[0, -1], [3, -1], [0, 1], [3, 1]], budget: 0, cables: 2, vehicules: ['voiture', 'camionnette'], mats: [0, 3],
      solution: [[0, -1, 1, 0, 1], [3, -1, 2, 0, 1]],
      titre: 'Le pont de câbles', consigne: 'Tu n’as que deux câbles. Un câble tire, mais il ne pousse jamais. Où les attacher ?',
      lecon: 'Accroché au-dessus, un câble retient le pont en tirant. En dessous, il deviendrait tout mou.' }),
    { type: 'balance', bras: 5, posees: [{ d: -3, p: 5, m: true }], poids: [4, 3], solution: [3, 1], mystere: 5, choix: [15, 5, 7, 12],
      titre: 'Le poids mystère', consigne: 'Mets le bras en équilibre avec le 4 et le 3. Ensuite, calcule le poids mystère.',
      lecon: 'Une balance sert à peser ce qu’on ne connaît pas : ? × 3 = 15, donc le poids mystère pèse 5.' },
    pont({ portee: 6, ancres: [[2, 1], [4, 1]], budget: 20, pieces: 65, vehicules: ['voiture', 'camion'], demande: 'pousse',
      solution: [[1, 0, 2, 1], [5, 0, 4, 1], [2, 0, 2, 1], [4, 0, 4, 1], [3, 0, 2, 1]],
      titre: 'Chaque pièce compte', consigne: '65 pièces à dépenser. Une poutre droite coûte 10, une poutre en travers 14.',
      lecon: 'Un bon ingénieur fait solide avec peu : chaque poutre va droit d’un point faible à un rocher.' }),
    { type: 'balance', bras: 5, posees: [{ d: -5, p: 4 }, { d: -3, p: 4 }, { d: -1, p: 4 }], poids: [4, 3, 2], solution: [5, 4, 2],
      titre: 'Trois contre trois', consigne: 'Calcule d’abord le total de gauche, puis place les trois poids pour l’égaler.',
      lecon: 'Le même poids 4 vaut 20, 12 ou 4 selon sa place : c’est la distance qui fait la force.' },
    pont({ portee: 5, rangs: [-1, 0], budget: 8, cables: 7, vehicules: ['voiture', 'camionnette'], demande: 'pousse',
      solution: [[0, 0, 1, -1], [1, -1, 2, -1], [2, -1, 3, -1], [3, -1, 4, -1], [4, -1, 5, 0], [2, -1, 3, 0], [3, -1, 2, 0],
        [1, -1, 1, 0, 1], [1, -1, 2, 0, 1], [2, -1, 2, 0, 1], [3, -1, 3, 0, 1], [4, -1, 3, 0, 1], [4, -1, 4, 0, 1]],
      titre: 'Tirer ou pousser', consigne: 'Des poutres là où ça pousse, des câbles là où ça tire. Touche l’établi pour changer.',
      lecon: 'Le haut du pont est écrasé, il lui faut des poutres. Ce qui pend dessous est étiré : un câble suffit.' }),
    { type: 'balance', bras: 5, posees: [{ d: -4, p: 4, m: true }, { d: -3, p: 1 }, { d: -1, p: 4, m: true }], poids: [4, 3], solution: [5, 1], mystere: 4, choix: [20, 5, 4, 3],
      titre: 'Les deux jumeaux', consigne: 'Les deux poids mystères sont pareils. Trouve l’équilibre, puis calcule combien pèse chacun.',
      lecon: '? × 4 et ? × 1 font 5 fois le même poids. 23 – 3 = 20, et 20 = 5 × 4 : chacun pèse 4.' },
    pont({ portee: 5, ancres: [[0, 1], [5, 1]], budget: 20, pieces: 110, vehicules: ['voiture', 'camion'], demande: 'tire',
      solution: [[0, 1, 1, 1], [1, 0, 0, 1], [0, 0, 1, 1], [2, 0, 1, 1], [5, 1, 4, 1], [4, 0, 5, 1], [5, 0, 4, 1], [3, 0, 4, 1]],
      titre: 'Les deux bras', consigne: '110 pièces, et rien au milieu. Fais avancer un bras de chaque falaise.',
      lecon: 'Ce pont est en porte-à-faux : deux bras tenus à la falaise se tendent la main au milieu.' }),
    pont({ portee: 6, rangs: [-2, 0], ancres: [[3, -2]], budget: 2, cables: 10, vehicules: ['voiture', 'camion'], mats: [3],
      solution: [[2, -1, 3, -1], [3, -1, 4, -1], [3, -2, 2, -1, 1], [3, -2, 4, -1, 1], [3, -2, 3, -1, 1], [2, -1, 1, 0, 1], [4, -1, 5, 0, 1],
        [2, -1, 3, 0, 1], [4, -1, 3, 0, 1], [3, -1, 2, 0, 1], [3, -1, 4, 0, 1], [3, -1, 3, 0, 1]],
      titre: 'Le grand mât', consigne: 'Tout pend au mât du milieu. Tes deux poutres servent à garder les câbles écartés.',
      lecon: 'C’est l’idée du pont à haubans, comme le viaduc de Millau : le mât porte tout grâce à ses câbles.' }),
    pont({ portee: 6, ancres: [[0, 1], [6, 1]], budget: 16, cables: 8, vehicules: ['voiture', 'camion', 'camion'],
      solution: [[0, 0, 1, -1], [1, -1, 2, -1], [2, -1, 3, -1], [3, -1, 4, -1], [4, -1, 5, -1], [5, -1, 6, 0], [2, -1, 3, 0], [4, -1, 3, 0], [3, -1, 2, 0], [3, -1, 4, 0],
        [1, 0, 0, 1], [5, 0, 6, 1], [3, 0, 2, 1], [3, 0, 4, 1], [1, -1, 2, 0, 1], [5, -1, 4, 0, 1], [1, 0, 2, 1, 1], [5, 0, 4, 1, 1], [2, 1, 3, 1, 1], [3, 1, 4, 1, 1]],
      titre: 'Le chef-d’œuvre', consigne: 'La plus large rivière, sans rocher ni mât. Une arche au-dessus, des câbles en dessous !',
      lecon: 'Une arche qui pousse en haut, des câbles qui tirent en bas : chaque pièce fait le travail qui lui va.' })
  ];
  C.libre[9] = C.libre[7];
  if (typeof module !== 'undefined' && module.exports) module.exports = C;
})(this);
