// Le labo des couleurs : les défis des deux âges. Lu par le jeu et par verifier.js (node verifier.js).
(function (racine) {
  'use strict';
  var P3 = ['rouge', 'jaune', 'bleu'], TOUS = ['rouge', 'jaune', 'bleu', 'blanc', 'noir'];

  // 4 ans : on touche des pots, le mélange se fait tout seul au bout de `gouttes` gouttes. `base` est déjà dans le bocal.
  var QUATRE = [
    { cible: { bleu: 1, jaune: 1 }, pots: P3, gouttes: 2, objet: 'feuille', comme: 'la feuille' },
    { cible: { rouge: 1, jaune: 1 }, pots: P3, gouttes: 2, objet: 'orange', comme: 'l’orange' },
    { cible: { rouge: 1, bleu: 1 }, pots: P3, gouttes: 2, objet: 'raisin', comme: 'le raisin' },
    { cible: { rouge: 1, blanc: 1 }, pots: ['rouge', 'jaune', 'blanc'], gouttes: 2, objet: 'fleur', comme: 'la fleur' },
    { cible: { bleu: 1, blanc: 1 }, pots: ['rouge', 'bleu', 'blanc'], gouttes: 2, objet: 'papillon', comme: 'le papillon' },
    { cible: { noir: 1, blanc: 1 }, pots: ['jaune', 'blanc', 'noir'], gouttes: 2, objet: 'souris', comme: 'la souris' },
    { cible: { bleu: 1, noir: 1 }, pots: ['bleu', 'blanc', 'noir'], gouttes: 2, objet: 'nuit', comme: 'la nuit' },
    { base: { bleu: 1, jaune: 1 }, cible: { bleu: 1, jaune: 1, blanc: 2 }, pots: ['blanc', 'noir'], gouttes: 2, objet: 'pomme', comme: 'la pomme', geste: 'éclaircir' },
    { base: { rouge: 1, jaune: 1 }, cible: { rouge: 1, jaune: 1, noir: 1 }, pots: ['blanc', 'noir'], gouttes: 1, objet: 'chocolat', comme: 'le chocolat', geste: 'foncer' },
    { base: { rouge: 1, bleu: 1 }, cible: { rouge: 1, bleu: 1, blanc: 2 }, pots: ['blanc', 'noir'], gouttes: 2, objet: 'glace', comme: 'la glace', geste: 'éclaircir' }
  ];

  // 7 ans : cinq teintes à doser dans un bocal de `max` gouttes (aide : 'recette' tout est écrit, 'pots' on sait lesquels et combien de gouttes,
  // 'total' on ne sait que le nombre de gouttes), puis cinq défis de lumière (niveaux : 0 éteint, 1 à moitié, 2 à fond).
  var SEPT = [
    { cible: { rouge: 1, jaune: 2 }, pots: P3, max: 3, aide: 'recette', teinte: 'orange mandarine' },
    { cible: { bleu: 2, jaune: 1 }, pots: P3, max: 3, aide: 'recette', teinte: 'vert sapin' },
    { cible: { rouge: 1, blanc: 2 }, pots: ['rouge', 'jaune', 'blanc', 'noir'], max: 3, aide: 'pots', teinte: 'rose bonbon' },
    { cible: { rouge: 1, bleu: 1, blanc: 2 }, pots: TOUS, max: 4, aide: 'pots', teinte: 'lilas' },
    { cible: { rouge: 1, jaune: 2, noir: 1 }, pots: ['rouge', 'jaune', 'bleu', 'noir'], max: 4, aide: 'total', teinte: 'caramel' },
    { lumiere: { r: 2, v: 2, b: 0 }, niveaux: 2, dit: 'Avec la lumière, tout change ! Allume des projecteurs pour éclairer l’écran en jaune.',
      su: 'Rouge et vert donnent du jaune ! Plus on ajoute de lumière, plus c’est clair.' },
    { lumiere: { r: 2, v: 0, b: 2 }, niveaux: 2, dit: 'Éclaire l’écran en magenta, ce rose très vif.',
      su: 'Rouge et bleu donnent du magenta.' },
    { lumiere: { r: 2, v: 2, b: 2 }, niveaux: 2, dit: 'Et pour une lumière toute blanche ?',
      su: 'Rouge, vert et bleu ensemble : du blanc ! En peinture, tout mélanger donne du marron.' },
    { lumiere: { r: 2, v: 1, b: 0 }, niveaux: 3, dit: 'Les projecteurs ont maintenant deux puissances. Éclaire l’écran en orange.',
      su: 'Beaucoup de rouge, un peu de vert : orange. Les écrans fabriquent toutes leurs couleurs ainsi.' },
    { lumiere: { r: 0, v: 2, b: 2 }, niveaux: 2, ombres: true, dit: 'Léon monte sur scène. Fais-lui une ombre verte et une ombre bleue.',
      su: 'Chaque projecteur fait son ombre. Là où Léon cache le vert, il ne reste que le bleu !' }
  ];

  // SEUIL : en dessous de cet écart, deux couleurs comptent pour la même. MARGE : aucune autre recette possible ne doit
  // s'en approcher autant (4 ans : des couleurs franchement différentes ; 7 ans : des dosages voisins, donc plus proches).
  var api = { 4: QUATRE, 7: SEPT, SEUIL: 3, MARGE: { 4: 6, 7: 4 }, TOUS: TOUS };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Defis = api;
})(typeof self !== 'undefined' ? self : this);
