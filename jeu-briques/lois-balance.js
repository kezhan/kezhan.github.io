/* Les lois de la règle posée sur une brique, sans aucun dessin (balance.js s'en sert ; outils/preuves-balance.js les refait avec de vrais poids).
 * Une pile : { c: côté (-1 à gauche, 1 à droite), n: combien de paquets, k: à combien de pas du milieu }. Un paquet : deux briques de 2 sur 4. Un pas : 3 cm sur la vraie table (à 2 cm, le bord de l'appui peut cacher une erreur d'un pas).
 * Ce qui compte est « paquets × pas », ajouté de chaque côté. */
(function (monde) {
  'use strict';
  var B = {};
  B.cote = function (l, c) { return l.reduce(function (s, p) { return s + (p.c === c ? p.n * p.k : 0); }, 0); };
  // 1 : la droite descend ; -1 : la gauche ; 0 : à plat
  B.sens = function (l) { var d = B.cote(l, 1) - B.cote(l, -1); return d > 0 ? 1 : d < 0 ? -1 : 0; };
  /* Les défis, par niveau. fixe : ce que le jeu pose ; n : la pile que l'enfant place, à droite ; bon : la seule place juste ; long : les pas dessinés de chaque côté */
  B.LONG = [4, 6, 6];
  B.DEFIS = [
    [{ fixe: [{ c: -1, n: 2, k: 2 }], n: 1, bon: 4 }],
    [{ fixe: [{ c: -1, n: 2, k: 3 }], n: 1, bon: 6 }, { fixe: [{ c: -1, n: 2, k: 2 }], n: 1, bon: 4 }, { fixe: [{ c: -1, n: 3, k: 2 }], n: 2, bon: 3 }],
    [{ fixe: [{ c: -1, n: 3, k: 2 }], n: 1, bon: 6 }, { fixe: [{ c: -1, n: 3, k: 4 }], n: 2, bon: 6 }, { fixe: [{ c: -1, n: 2, k: 5 }, { c: 1, n: 1, k: 4 }], n: 2, bon: 3 }]
  ];
  // ce que l'on refait sur la vraie table
  B.TABLE = [{ g: 2, k: 2, d: 1, bon: 4 }, { g: 2, k: 2, d: 1, bon: 4 }, { g: 3, k: 2, d: 2, bon: 3 }];
  monde.LoisBalance = B;
})(typeof window === 'undefined' ? global : window);
