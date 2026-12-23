// Les défis de l'atelier, dans l'ordre, pour chaque âge. Trois étapes par âge ; chaque étape réussie donne un paquet de cartes.
(function (racine) {
  'use strict';
  function ligne(pts) { return pts.map(function (p, i) { var q = pts[(i + 1) % pts.length]; return [p[0], p[1], q[0], q[1]]; }); }
  var D = { ETAPES: { 4: ['Les formes', 'Les dessins', 'Les grands dessins'], 7: ['L’apprenti', 'Le compagnon', 'Le maître'] }, PAR_ETAPE: { 4: 4, 7: 9 } };

  D[4] = [
    { type: 'puzzle', figure: 'trous3', dire: 'Voici un rond, un carré et un triangle. Glisse chaque forme dans son trou.' },
    { type: 'puzzle', figure: 'trous4', dire: 'Et voici le rectangle ! Range les quatre formes.' },
    { type: 'puzzle', figure: 'trous6', tournees: 1, dire: 'Des grandes et des petites formes ! Touche une forme pour la tourner.' },
    { type: 'puzzle', figure: 'maison', dire: 'Un triangle et un carré. Construis la maison !' },
    { type: 'puzzle', figure: 'bateau', dire: 'Construis le bateau avec un rectangle et deux triangles.' },
    { type: 'puzzle', figure: 'poisson', tournees: 1, dire: 'Un grand rond, un triangle, un petit rond. Fais le poisson !' },
    { type: 'puzzle', figure: 'glace', tournees: 1, dire: 'Miam ! Construis la glace.' },
    { type: 'puzzle', figure: 'sapin', dire: 'Trois triangles : un petit, un moyen, un grand. Fais le sapin !' },
    { type: 'puzzle', figure: 'fusee', tournees: 1, dire: 'Cinq pièces pour la fusée. Prêt à décoller ?' },
    { type: 'puzzle', figure: 'camion', tournees: 1, dire: 'Construis le camion. Les ronds sont les roues.' },
    { type: 'puzzle', figure: 'chateau', tournees: 2, dire: 'Deux tours, un mur et deux toits. Construis le château !' },
    { type: 'puzzle', figure: 'bonhomme', tournees: 2, dire: 'Un chapeau, une tête, un ventre et deux jambes. Fais le bonhomme !' }
  ];

  var TAN = 'Remplis toute la silhouette avec les 7 pièces. Touche une pièce pour la tourner.';
  D[7] = [
    { type: 'puzzle', figure: 'maison', titre: 'Les sept pièces', texte: 'Voici le tangram : 7 pièces. Suis le plan pour construire la maison. Touche une pièce pour la tourner.' },
    { type: 'compte', titre: 'Côtés et sommets', texte: 'Un côté est un trait droit du bord. Un sommet est un coin. Compte sans rien oublier.', etapes: [
      { quoi: 'cotes', pts: [[1, 4.2], [5, 4.2], [3, 0.6]] },
      { quoi: 'sommets', pts: [[0.6, 1], [5.4, 1], [5.4, 4], [0.6, 4]] },
      { quoi: 'cotes', pts: [[1, 4.4], [1, 2.2], [3, 0.5], [5, 2.2], [5, 4.4]] },
      { quoi: 'sommets', pts: [[1.6, 0.5], [4.4, 0.5], [5.8, 2.5], [4.4, 4.5], [1.6, 4.5], [0.2, 2.5]] },
      { quoi: 'cotes', pts: [[0.2, 1.7], [3.2, 1.7], [3.2, 0.4], [5.8, 2.5], [3.2, 4.6], [3.2, 3.3], [0.2, 3.3]] }] },
    { type: 'tangram', figure: 'voilier', donnes: 3, titre: 'Le voilier', texte: 'Trois pièces sont déjà posées. Place les quatre autres pour finir le voilier.' },
    { type: 'angles', titre: 'L’angle droit', texte: 'Un angle droit, c’est le coin d’une feuille. Touche tous les angles droits.', figures: [
      [[0.6, 1], [5.4, 1], [5.4, 4], [0.6, 4]], [[1, 0.6], [1, 4.2], [5.2, 4.2]], [[1, 1], [3.4, 1], [5.4, 4.2], [1, 4.2]]] },
    { type: 'tangram', figure: 'poisson', donnes: 2, titre: 'Le poisson', texte: 'Deux pièces sont posées. À toi de trouver la place des cinq autres.' },
    { type: 'reproduire', titre: 'Sur le quadrillage', texte: 'Reproduis la figure : touche un point, puis un autre, pour tracer un trait.', etapes: [
      { taille: [5, 5], segs: ligne([[0, 4], [0, 2], [2, 0], [4, 2], [4, 4]]) },
      { taille: [5, 5], segs: ligne([[0, 3], [4, 3], [3, 4], [1, 4]]).concat([[2, 3, 2, 0], [2, 0, 4, 2], [4, 2, 2, 2]]) }] },
    { type: 'tangram', figure: 'fusee', donnes: 1, titre: 'La fusée', texte: TAN },
    { type: 'mesure', titre: 'Le périmètre', texte: 'Le périmètre, c’est le tour de la figure. Compte les côtés de carreaux sur le bord.', etapes: [
      { quoi: 'perimetre', dessin: ['####', '####'] }, { quoi: 'perimetre', dessin: ['##..', '##..', '####'] }, { quoi: 'perimetre', dessin: ['.#.', '###', '.#.'] }] },
    { type: 'tangram', figure: 'renard', donnes: 1, titre: 'Le renard', texte: TAN },

    { type: 'mesure', titre: 'L’aire', texte: 'L’aire, c’est la place que prend la figure. Compte les carreaux à l’intérieur.', etapes: [
      { quoi: 'aire', dessin: ['####', '####', '####'] }, { quoi: 'aire', dessin: ['#..', '##.', '###'] }, { quoi: 'aire', dessin: ['.##.', '####', '.##.'] }] },
    { type: 'tangram', figure: 'sapin', titre: 'Le sapin', texte: TAN },
    { type: 'pavage', figure: 'coudes', titre: 'Le pavage des coudes', texte: 'Paver, c’est tout recouvrir, sans trou et sans chevauchement. Pave le rectangle avec les 4 coudes.' },
    { type: 'tangram', figure: 'pont', titre: 'Le pont', texte: TAN },
    { type: 'triangles', titre: 'Les triangles cachés', texte: 'Combien de triangles vois-tu ? Attention, des petits triangles peuvent en former un grand.', etapes: [
      { rep: 3, segs: [[0, 4, 6, 4], [0, 4, 3, 0], [6, 4, 3, 0], [3, 0, 3, 4]] },
      { rep: 8, segs: [[1, 0, 5, 0], [5, 0, 5, 4], [5, 4, 1, 4], [1, 4, 1, 0], [1, 0, 5, 4], [5, 0, 1, 4]] }] },
    { type: 'tangram', figure: 'baleine', titre: 'La baleine', texte: TAN },
    { type: 'reproduire', titre: 'Encore le quadrillage', texte: 'Reproduis la figure, avec ses traits penchés.', etapes: [
      { taille: [6, 5], segs: ligne([[0, 1], [1, 2], [0, 3]]).concat(ligne([[1, 2], [3, 0], [5, 2], [3, 4]])) },
      { taille: [5, 5], segs: ligne([[2, 0], [3, 1], [3, 3], [4, 4], [0, 4], [1, 3], [1, 1]]) }] },
    { type: 'tangram', figure: 'goelette', titre: 'Le deux-mâts', texte: TAN },
    { type: 'angles', titre: 'Les angles droits cachés', texte: 'Attention : un angle droit peut être penché ! Touche tous les angles droits.', figures: [
      [[3, 0.3], [5.2, 2.5], [3, 4.7], [0.8, 2.5]], [[1, 4.6], [1, 2.6], [3, 0.6], [5, 2.6], [5, 4.6]], [[3, 0.3], [5, 2.3], [3, 5], [1, 2.3]]] },

    { type: 'mesure', titre: 'Aire et périmètre', texte: 'Deux demi-carreaux font un carreau entier.', etapes: [
      { quoi: 'aire', dessin: ['.ba.', 'b##a', '####'] }, { quoi: 'perimetre', dessin: ['#...', '##..', '###.', '####'] }, { quoi: 'aire', dessin: ['b#a', '###', 'c#d'] }] },
    { type: 'tangram', figure: 'paquebot', titre: 'Le paquebot', texte: TAN },
    { type: 'pavage', figure: 'els', titre: 'Le pavage des L', texte: 'Pave le carré avec les 4 pièces en L. Touche une pièce pour la tourner.' },
    { type: 'tangram', figure: 'montagne', titre: 'La montagne', texte: 'Un seul grand triangle, avec les 7 pièces !' },
    { type: 'triangles', titre: 'Encore des triangles', texte: 'Compte bien tous les triangles : les petits, les moyens, les grands.', etapes: [
      { rep: 6, segs: [[0, 4, 6, 4], [0, 4, 3, 0], [6, 4, 3, 0], [3, 0, 2, 4], [3, 0, 4, 4]] },
      { rep: 5, segs: [[0, 4, 6, 4], [0, 4, 3, 0], [6, 4, 3, 0], [1.5, 2, 4.5, 2], [1.5, 2, 3, 4], [4.5, 2, 3, 4]] },
      { rep: 12, segs: [[0, 0, 6, 0], [6, 0, 6, 4], [6, 4, 0, 4], [0, 4, 0, 0], [0, 0, 6, 4], [6, 0, 0, 4], [3, 0, 3, 4]] }] },
    { type: 'tangram', figure: 'rectangle', titre: 'Le rectangle', texte: TAN },
    { type: 'tangram', figure: 'trapeze', titre: 'Le trapèze', texte: TAN },
    { type: 'tangram', figure: 'parallelogramme', titre: 'Le parallélogramme', texte: 'Pense à retourner une pièce avec le bouton.' },
    { type: 'tangram', figure: 'carre', titre: 'Le défi du maître', texte: 'Le grand carré : le plus célèbre des tangrams. Prends ton temps !' }
  ];
  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Defis = D;
})(this);
