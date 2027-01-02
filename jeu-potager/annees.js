/* Le potager, année par année : quatre missions de plus, et les six étapes (l'étoile pour la maternelle, puis 1 à 5).
 * Une mission garde son identifiant et sa série : une ancienne sauvegarde reste vraie. Une étape tient les quatre saisons. */
(function (racine) {
  'use strict';
  var P = typeof module !== 'undefined' && module.exports ? require('./grands.js') : racine.Potager;

  P.MISSIONS[4].push(
    { id: 'p4-semer', saison: 'printemps', type: 'semis', titre: 'Semer en rang', recolte: 'mais',
      rangs: [
        { dessin: 'radis', trous: 5, par: 1, consigne: 'Les radis : mets 1 graine dans chaque trou, puis recouvre de terre.', fini: 'Un radis par trou : 5 graines en tout. Ils ont tous de la place.' },
        { dessin: 'mais', trous: 4, par: 2, consigne: 'Le maïs : mets 2 graines dans chaque trou, puis recouvre de terre.', fini: '2 et 2 et 2 et 2 : cela fait 8 graines. Si une graine ne germe pas, l’autre pousse !' },
        { dessin: 'haricot', trous: 4, par: 3, consigne: 'Les haricots : mets 3 graines dans chaque trou, puis recouvre de terre.', fini: '3 et 3 et 3 et 3 : cela fait 12 graines. Ton rang est semé !' }],
      bravo: 'Tu as semé trois rangs, avec le bon nombre de graines dans chaque trou.' },
    { id: 'e4-arroser', saison: 'ete', type: 'arrosage', titre: 'Juste assez d’eau', recolte: 'courgette',
      jours: [
        { pluie: 0, plantes: [['oignon', 1], ['tomate', 3], ['courgette', 5]], consigne: 'Il n’a pas plu. Touche chaque plante pour l’arroser : donne-lui le nombre de gouttes écrit sur son étiquette.', fini: 'L’oignon boit peu. La courgette boit beaucoup !' },
        { pluie: 1, plantes: [['oignon', 1], ['salade', 2], ['courgette', 5]], consigne: 'Cette nuit, il a plu : chaque plante a déjà 1 goutte. Donne seulement les gouttes qui manquent.', fini: 'La pluie a suffi à l’oignon : il n’avait plus soif.' },
        { pluie: 2, plantes: [['salade', 2], ['tomate', 3], ['courgette', 5]], consigne: 'Il a plu plus fort : chaque plante a déjà 2 gouttes. Donne seulement les gouttes qui manquent.', fini: 'Après la pluie, le jardinier arrose moins : il ne gaspille pas l’eau.' }],
      bravo: 'Ni trop, ni trop peu : tu donnes à chaque plante l’eau qu’il lui faut.' }
  );

  P.MISSIONS[7].push(
    { id: 'a7-cordeau', saison: 'automne', type: 'cordeau', titre: 'Planter au cordeau', recolte: 'ail',
      rangs: [
        { dessin: 'bulbe', fleur: 'tulipe', pas: 10, long: 50, consigne: 'Plante un bulbe de tulipe tous les 10 cm. Avance la marque le long de la règle, puis touche « Planter ».', fini: '10, 20, 30, 40, 50 : tu as avancé de 10 en 10. Au printemps, les tulipes seront bien alignées.' },
        { dessin: 'ail', fleur: 'ail', pas: 15, long: 75, consigne: 'Maintenant, plante une gousse d’ail tous les 15 cm.', fini: '15, 30, 45, 60, 75 : tu as avancé de 15 en 15.' },
        { dessin: 'plant', fleur: 'fraise', pas: 30, long: 120, consigne: 'Les fraisiers ont besoin de plus de place : plante un pied tous les 30 cm.', fini: '30, 60, 90, 120 : chaque fraisier a sa place, sa lumière et son eau.' }],
      bravo: 'Trois rangs plantés à la bonne distance, avec une règle et un cordeau.' },
    { id: 'e7-mesure', saison: 'ete', type: 'mesure', titre: 'Le carnet de mesures', recolte: 'tournesol',
      releves: [
        { plante: 'haricot', pas: 2, max: 40, hauteurs: [4, 10, 20, 32, 38], consigne: 'Chaque semaine, lis la hauteur du haricot sur la règle. Monte la barre du carnet à la même hauteur, puis touche « Noter ».', fini: 'Regarde tes barres : c’est entre la semaine 3 et la semaine 4 que le haricot a le plus grandi, de 12 cm.' },
        { plante: 'tournesol', pas: 5, max: 100, hauteurs: [5, 15, 35, 60, 90], consigne: 'Voici un tournesol. Attention, la règle est plus grande : ici, chaque petit trait vaut 5 cm.', fini: 'Le tournesol a grandi de plus en plus vite : 30 cm de plus la dernière semaine !' }],
      bravo: 'Mesurer, noter, comparer : ton carnet montre à quel moment une plante grandit le plus vite.' }
  );

  P.ETAPES = [
    { nom: 'Semer et récolter', fin: 'Tu sais semer, arroser et récolter.', l: ['p4-radis', 'p4-abeille', 'e4-tomate', 'e4-recolte', 'a4-citrouille', 'a4-quiestce', 'h4-tulipe', 'h4-recolte'] },
    { nom: 'La vie du jardin', fin: 'Tu sais comment vivent les plantes, et qui les aide.', l: ['p4-haricot', 'p4-amis', 'p4-semer', 'e4-ou', 'e4-amis', 'e4-arroser', 'a4-tournesol', 'a4-fruits', 'h4-ou', 'h4-pommier'] },
    { nom: 'Les expériences', fin: 'Tu sais mener une expérience : on ne change qu’une seule chose.', l: ['p7-eau', 'p7-germe', 'e7-lumiere', 'e7-cycle', 'a7-parties', 'a7-cordeau', 'h7-chaleur', 'h7-parties'] },
    { nom: 'Le carnet du jardinier', fin: 'Tu sais mesurer, noter et prévoir.', l: ['p7-verger', 'p7-cal', 'e7-courgette', 'e7-betes', 'e7-mesure', 'a7-planche', 'a7-compost', 'a7-cal', 'h7-cal', 'h7-bilan'] },
    { nom: 'L’équilibre du jardin', fin: 'Tu sais comment les êtres vivants du jardin dépendent les uns des autres.', l: ['p9-comparer', 'p9-pucerons', 'e9-chaine', 'e9-vols', 'a9-voyage', 'a9-rang', 'h9-plan', 'h9-dates'] },
    { nom: 'Les calculs du jardinier', fin: 'Tu sais observer, calculer et prévoir comme un scientifique.', l: ['p9-germe', 'p9-photo', 'e9-eau', 'e9-courbes', 'a9-rotation', 'a9-compost', 'h9-serre', 'h9-conseil'] }
  ];
  P.parId = {};
  Object.keys(P.MISSIONS).forEach(function (s) { P.MISSIONS[s].forEach(function (m) { P.parId[m.id] = m; }); });
  delete P.NIVEAUX;
  if (typeof module !== 'undefined' && module.exports) module.exports = P;
})(typeof window !== 'undefined' ? window : this);
