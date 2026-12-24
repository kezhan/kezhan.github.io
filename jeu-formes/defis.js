// Les défis de l'atelier, dans l'ordre, pour chaque âge. Trois étapes par âge ; chaque étape réussie donne un paquet de cartes.
// « retiens » : la phrase à garder en tête, montrée (et dite aux 4 ans) quand le défi est réussi.
// un(a, b, …) : une question tirée au sort parmi plusieurs, pour que les parties ne se ressemblent pas.
(function (racine) {
  'use strict';
  function un() { return { parmi: [].slice.call(arguments) }; }
  function ligne(pts) { return pts.map(function (p, i) { var q = pts[(i + 1) % pts.length]; return [p[0], p[1], q[0], q[1]]; }); }
  var D = { ETAPES: { 4: ['Les formes', 'Les dessins', 'Les grands dessins'], 7: ['L’apprenti', 'Le compagnon', 'Le maître'] }, PAR_ETAPE: { 4: 4, 7: 9 } };

  D[4] = [
    { type: 'puzzle', figure: 'trous3', dire: 'Voici un rond, un carré et un triangle. Glisse chaque forme dans son trou.', retiens: 'Le rond n’a pas de coin. Le triangle a trois coins, le carré en a quatre.' },
    { type: 'puzzle', figure: 'trous4', dire: 'Et voici le rectangle ! Range les quatre formes.', retiens: 'Le rectangle a quatre coins, comme le carré. Celui-ci a deux grands côtés et deux petits.' },
    { type: 'puzzle', figure: 'trous6', tournees: 1, dire: 'De grandes et de petites formes ! Touche une forme pour la tourner, puis glisse-la dans son trou.', retiens: 'Grande ou petite, une forme garde son nom : un petit rond est toujours un rond.' },
    { type: 'puzzle', figure: 'maison', dire: 'Un triangle et un carré. Construis la maison !', retiens: 'Le toit est un triangle, le mur est un carré.' },
    { type: 'puzzle', figure: 'bateau', dire: 'Construis le bateau avec un rectangle et deux triangles.', retiens: 'La coque est un rectangle, les voiles sont des triangles.' },
    { type: 'puzzle', figure: 'poisson', tournees: 1, dire: 'Un grand rond, un triangle, un petit rond. Fais le poisson !', retiens: 'Le corps est un rond, la queue est un triangle.' },
    { type: 'puzzle', figure: 'glace', tournees: 1, dire: 'Miam ! Construis la glace.', retiens: 'Le cornet est un triangle, la pointe en bas. Même tourné, un triangle reste un triangle.' },
    { type: 'puzzle', figure: 'sapin', dire: 'Trois triangles : un petit, un moyen, un grand. Et un carré pour le tronc. Fais le sapin !', retiens: 'Trois triangles rangés du plus petit au plus grand : petit, moyen, grand.' },
    { type: 'puzzle', figure: 'fusee', tournees: 1, dire: 'Cinq pièces pour la fusée. On décolle ?', retiens: 'Dans la fusée, il y a un rectangle et quatre triangles.' },
    { type: 'puzzle', figure: 'camion', tournees: 1, dire: 'Construis le camion. Les deux ronds sont les roues, le triangle va sur le toit.', retiens: 'Les roues sont des ronds : un rond roule, un carré ne roule pas.' },
    { type: 'puzzle', figure: 'chateau', tournees: 2, dire: 'Deux tours, un mur et deux toits. Construis le château !', retiens: 'Les tours sont des rectangles debout, les toits sont des triangles.' },
    { type: 'puzzle', figure: 'bonhomme', tournees: 2, dire: 'Un chapeau, une tête, un ventre et deux jambes. Fais le bonhomme !', retiens: 'Avec le rond, le carré, le triangle et le rectangle, on peut construire plein de choses.' }
  ];

  var TAN = 'Remplis toute la silhouette avec les 7 pièces. Touche une pièce pour la tourner.';
  D[7] = [
    { type: 'puzzle', figure: 'maison', titre: 'Les sept pièces', retiens: 'Le tangram a 7 pièces : 5 triangles, 1 carré et 1 parallélogramme.', texte: 'Voici le tangram : 7 pièces. Suis le plan pour construire la maison. Touche une pièce pour la tourner.' },
    { type: 'compte', titre: 'Côtés et sommets', retiens: 'Une figure aux côtés droits a toujours autant de sommets que de côtés.', texte: 'Un côté est un trait droit du bord. Un sommet est un coin. Compte sans rien oublier.', etapes: [
      un({ quoi: 'cotes', pts: [[1, 4.2], [5, 4.2], [3, 0.6]] }, { quoi: 'cotes', pts: [[0.8, 4.3], [5.3, 4.3], [4.3, 1], [1.9, 0.7]] }),
      un({ quoi: 'sommets', pts: [[0.6, 1], [5.4, 1], [5.4, 4], [0.6, 4]] }, { quoi: 'sommets', pts: [[1, 0.7], [1, 4.3], [5.3, 4.3]] }),
      un({ quoi: 'cotes', pts: [[1, 4.4], [1, 2.2], [3, 0.5], [5, 2.2], [5, 4.4]] }, { quoi: 'cotes', pts: [[0.5, 4.3], [5.5, 4.3], [4.3, 0.9], [1.7, 0.9]] }),
      un({ quoi: 'sommets', pts: [[1.6, 0.5], [4.4, 0.5], [5.8, 2.5], [4.4, 4.5], [1.6, 4.5], [0.2, 2.5]] }, { quoi: 'sommets', pts: [[3, 0.4], [5.5, 2.2], [4.5, 4.6], [1.5, 4.6], [0.5, 2.2]] }),
      un({ quoi: 'cotes', pts: [[0.2, 1.7], [3.2, 1.7], [3.2, 0.4], [5.8, 2.5], [3.2, 4.6], [3.2, 3.3], [0.2, 3.3]] }, { quoi: 'cotes', pts: [[0.8, 0.5], [3, 0.5], [3, 2.7], [5.2, 2.7], [5.2, 4.6], [0.8, 4.6]] })] },
    { type: 'tangram', figure: 'voilier', donnes: 3, titre: 'Le voilier', retiens: 'Les 5 triangles du tangram ont tous un angle droit.', texte: 'Trois pièces sont déjà posées. Place les quatre autres pour finir le voilier.' },
    { type: 'angles', titre: 'L’angle droit', retiens: 'Le carré et le rectangle ont 4 angles droits. On vérifie un angle droit avec l’équerre.', texte: 'Un angle droit, c’est le coin d’une feuille. Touche tous les angles droits.', figures: [
      un([[0.6, 1], [5.4, 1], [5.4, 4], [0.6, 4]], [[1.2, 0.7], [4.8, 0.7], [4.8, 4.3], [1.2, 4.3]]), un([[1, 0.6], [1, 4.2], [5.2, 4.2]], [[1.4, 0.8], [1.4, 4.2], [4.2, 4.2]]),
      un([[1, 1], [3.4, 1], [5.4, 4.2], [1, 4.2]], [[1, 4.4], [1, 0.8], [3, 0.8], [5.2, 2.6], [5.2, 4.4]])] },
    { type: 'tangram', figure: 'poisson', donnes: 2, titre: 'Le poisson', retiens: 'Deux petits triangles assemblés peuvent former un carré.', texte: 'Deux pièces sont posées. À toi de trouver la place des cinq autres.' },
    { type: 'reproduire', titre: 'Sur le quadrillage', retiens: 'Pour reproduire une figure, on repère chaque sommet en comptant les points.', texte: 'Reproduis la figure : touche un point, puis un autre, pour tracer un trait.', etapes: [
      { taille: [5, 5], segs: ligne([[0, 4], [0, 2], [2, 0], [4, 2], [4, 4]]) },
      { taille: [5, 5], segs: ligne([[0, 3], [4, 3], [3, 4], [1, 4]]).concat([[2, 3, 2, 0], [2, 0, 4, 2], [4, 2, 2, 2]]) }] },
    { type: 'tangram', figure: 'fusee', donnes: 1, titre: 'La fusée', retiens: 'Une pièce que l’on tourne garde la même forme et la même taille.', texte: TAN },
    { type: 'mesure', titre: 'Défi : le périmètre', retiens: 'Le périmètre est la longueur du tour d’une figure.', texte: 'Le périmètre, c’est le tour de la figure. Compte les côtés de carreaux sur le bord.', etapes: [
      un({ quoi: 'perimetre', dessin: ['####', '####'] }, { quoi: 'perimetre', dessin: ['###', '###'] }, { quoi: 'perimetre', dessin: ['#####', '#####'] }),
      un({ quoi: 'perimetre', dessin: ['##..', '##..', '####'] }, { quoi: 'perimetre', dessin: ['#..', '#..', '###'] }, { quoi: 'perimetre', dessin: ['##.', '.##'] }),
      un({ quoi: 'perimetre', dessin: ['.#.', '###', '.#.'] }, { quoi: 'perimetre', dessin: ['#.#', '###'] }, { quoi: 'perimetre', dessin: ['#..', '##.', '###'] })] },
    { type: 'tangram', figure: 'renard', donnes: 1, titre: 'Le renard', retiens: 'Le parallélogramme a 4 côtés, parallèles deux à deux.', texte: TAN },

    { type: 'mesure', titre: 'L’aire', retiens: 'L’aire est la place que prend une figure : ici, on la compte en carreaux.', texte: 'L’aire, c’est la place que prend la figure. Compte les carreaux à l’intérieur.', etapes: [
      un({ quoi: 'aire', dessin: ['####', '####', '####'] }, { quoi: 'aire', dessin: ['#####', '#####'] }, { quoi: 'aire', dessin: ['###', '###', '###'] }),
      un({ quoi: 'aire', dessin: ['#..', '##.', '###'] }, { quoi: 'aire', dessin: ['##..', '###.', '####'] }, { quoi: 'aire', dessin: ['#.#', '###'] }),
      un({ quoi: 'aire', dessin: ['.##.', '####', '.##.'] }, { quoi: 'aire', dessin: ['.#.', '###', '###'] }, { quoi: 'aire', dessin: ['.#..', '####', '..#.'] })] },
    { type: 'tangram', figure: 'sapin', titre: 'Le sapin', retiens: 'Faites avec les mêmes 7 pièces, toutes les figures du tangram ont la même aire.', texte: TAN },
    { type: 'pavage', figure: 'coudes', titre: 'Le pavage des coudes', retiens: 'Paver, c’est tout recouvrir, sans trou et sans chevauchement.', texte: 'Paver, c’est tout recouvrir, sans trou et sans chevauchement. Pave le rectangle avec les 4 coudes.' },
    { type: 'tangram', figure: 'pont', titre: 'Le pont', retiens: 'À eux deux, les grands triangles couvrent la moitié du tangram.', texte: TAN },
    { type: 'triangles', titre: 'Les triangles cachés', retiens: 'Deux petits triangles peuvent en former un grand : il faut les compter tous.', texte: 'Combien de triangles vois-tu ? Attention, des petits triangles peuvent en former un grand.', etapes: [
      un({ rep: 3, segs: [[0, 4, 6, 4], [0, 4, 3, 0], [6, 4, 3, 0], [3, 0, 3, 4]] }, { rep: 2, segs: [[1, 0, 5, 0], [5, 0, 5, 4], [5, 4, 1, 4], [1, 4, 1, 0], [1, 0, 5, 4]] }, { rep: 3, segs: [[0, 4, 6, 4], [0, 4, 3, 0], [6, 4, 3, 0], [0, 4, 4.5, 2]] }),
      { rep: 8, segs: [[1, 0, 5, 0], [5, 0, 5, 4], [5, 4, 1, 4], [1, 4, 1, 0], [1, 0, 5, 4], [5, 0, 1, 4]] }] },
    { type: 'tangram', figure: 'baleine', titre: 'La baleine', retiens: 'Le carré, le triangle moyen et le parallélogramme ont la même aire : deux petits triangles.', texte: TAN },
    { type: 'reproduire', titre: 'Encore le quadrillage', retiens: 'Un trait penché se reproduit en comptant les points : tant sur le côté, tant vers le haut ou le bas.', texte: 'Reproduis la figure, avec ses traits penchés.', etapes: [
      { taille: [6, 5], segs: ligne([[0, 1], [1, 2], [0, 3]]).concat(ligne([[1, 2], [3, 0], [5, 2], [3, 4]])) },
      { taille: [5, 5], segs: ligne([[2, 0], [3, 1], [3, 3], [4, 4], [0, 4], [1, 3], [1, 1]]) }] },
    { type: 'tangram', figure: 'goelette', titre: 'Le deux-mâts', retiens: 'Retournée, une pièce devient son image dans un miroir.', texte: TAN },
    { type: 'angles', titre: 'Les angles droits cachés', retiens: 'Un angle droit reste un angle droit, même quand la figure est penchée.', texte: 'Attention : un angle droit peut être penché ! Touche tous les angles droits.', figures: [
      [[3, 0.3], [5.2, 2.5], [3, 4.7], [0.8, 2.5]], [[1, 4.6], [1, 2.6], [3, 0.6], [5, 2.6], [5, 4.6]], [[3, 0.3], [4.2, 1.5], [3, 4.8], [1.8, 1.5]]] },

    { type: 'mesure', titre: 'Défi : aire et périmètre', retiens: 'L’aire, c’est l’intérieur ; le périmètre, c’est le tour.', texte: 'Lis bien : l’aire, c’est l’intérieur, le périmètre, c’est le tour. Deux demi-carreaux font un carreau.', etapes: [
      un({ quoi: 'aire', dessin: ['.ba.', 'b##a', '####'] }, { quoi: 'aire', dessin: ['ba', '##', '##'] }), un({ quoi: 'perimetre', dessin: ['#...', '##..', '###.', '####'] }, { quoi: 'perimetre', dessin: ['.##.', '####', '.##.'] }),
      un({ quoi: 'aire', dessin: ['b#a', '###', 'c#d'] }, { quoi: 'aire', dessin: ['b##a', 'c##d'] })] },
    { type: 'tangram', figure: 'paquebot', titre: 'Le paquebot', retiens: 'Deux figures de formes différentes peuvent avoir la même aire.', texte: TAN },
    { type: 'pavage', figure: 'els', titre: 'Le pavage des L', retiens: 'Quatre pièces de 4 carreaux pavent un carré de 16 carreaux : 4 fois 4 font 16.', texte: 'Pave le carré avec les 4 pièces en L. Touche une pièce pour la tourner.' },
    { type: 'tangram', figure: 'montagne', titre: 'La montagne', retiens: 'Un grand triangle peut être fait de triangles plus petits.', texte: 'Un seul grand triangle, avec les 7 pièces !' },
    { type: 'triangles', titre: 'Encore des triangles', retiens: 'Pour ne rien oublier, on compte d’abord les petits triangles, puis les grands.', texte: 'Compte bien tous les triangles : les petits, les moyens, les grands.', etapes: [
      { rep: 6, segs: [[0, 4, 6, 4], [0, 4, 3, 0], [6, 4, 3, 0], [3, 0, 2, 4], [3, 0, 4, 4]] },
      { rep: 5, segs: [[0, 4, 6, 4], [0, 4, 3, 0], [6, 4, 3, 0], [1.5, 2, 4.5, 2], [1.5, 2, 3, 4], [4.5, 2, 3, 4]] },
      { rep: 12, segs: [[0, 0, 6, 0], [6, 0, 6, 4], [6, 4, 0, 4], [0, 4, 0, 0], [0, 0, 6, 4], [6, 0, 0, 4], [3, 0, 3, 4]] }] },
    { type: 'tangram', figure: 'rectangle', titre: 'Le rectangle', retiens: 'Le rectangle a 4 angles droits, et ses côtés opposés ont la même longueur.', texte: TAN },
    { type: 'tangram', figure: 'trapeze', titre: 'Le trapèze', retiens: 'Le trapèze a 4 côtés, dont 2 sont parallèles.', texte: TAN },
    { type: 'tangram', figure: 'parallelogramme', titre: 'Le parallélogramme', retiens: 'Le parallélogramme a ses côtés opposés parallèles et de même longueur.', texte: 'Remplis la silhouette. Si une pièce ne rentre jamais, essaie de la retourner avec le bouton.' },
    { type: 'tangram', figure: 'carre', titre: 'Le défi du maître', retiens: 'Le carré a 4 côtés de même longueur et 4 angles droits.', texte: 'Le grand carré : le plus célèbre des tangrams. Prends ton temps !' }
  ];
  // L'ordre du jeu, du plus simple au plus difficile. « memo » garde la place d'origine : la sauvegarde s'en sert, une réussite déjà notée reste donc la bonne.
  // Le périmètre et l'aire comparés au périmètre (plutôt cours moyen) attendent la dernière étape, annoncés comme des défis.
  var ORDRE = { 4: [0, 1, 3, 2, 4, 5, 6, 7, 8, 9, 10, 11], 7: [0, 1, 2, 3, 4, 5, 6, 15, 8, 9, 10, 11, 12, 13, 14, 17, 16, 20, 19, 7, 21, 18, 22, 23, 24, 25, 26] };
  [4, 7].forEach(function (a) { D[a].forEach(function (d, i) { d.memo = i; }); D[a] = ORDRE[a].map(function (i) { return D[a][i]; }); });
  D.ORDRE = ORDRE;
  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Defis = D;
})(this);
