// Les défis de l'atelier, dans l'ordre, pour chaque âge. Trois étapes par âge ; chaque étape réussie donne un paquet de cartes.
// « retiens » : la phrase à garder en tête, montrée (et dite aux 4 ans) quand le défi est réussi.
// un(a, b, …) : une question tirée au sort parmi plusieurs, pour que les parties ne se ressemblent pas.
(function (racine) {
  'use strict';
  function un() { return { parmi: [].slice.call(arguments) }; }
  function ligne(pts) { return pts.map(function (p, i) { var q = pts[(i + 1) % pts.length]; return [p[0], p[1], q[0], q[1]]; }); }
  var D = { ETAPES: { 4: ['Les formes', 'Les dessins', 'Les grands dessins'], 7: ['L’apprenti', 'Le compagnon', 'Le maître'], 9: ['Miroirs et figures', 'Aires et périmètres', 'En relief'] }, PAR_ETAPE: { 4: 4, 7: 9, 9: 5 } };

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

  // Trois ans : les mêmes douze places, avec deux pièces, ou deux formes et une question. Tout est dit à voix haute.
  D.PETIT = [
    { type: 'puzzle', figure: 'deuxRC', dire: 'Un rond et un carré. Glisse chaque forme dans son trou.', retiens: 'Le rond n’a pas de coin.' },
    { type: 'puzzle', figure: 'deuxTC', dire: 'Un triangle et un rond. Glisse chaque forme dans son trou.', retiens: 'Le triangle a des coins qui piquent.' },
    { type: 'montre', dire: 'Regarde bien les deux formes.', retiens: 'Le rond roule, il n’a pas de coin.', etapes: [{ l: ['rond', 'carre'], bon: 'rond' }, { l: ['triangle', 'rond'], bon: 'rond' }] },
    { type: 'puzzle', figure: 'maison', dire: 'Un triangle et un carré. Fais la maison !', retiens: 'Le toit est un triangle.' },
    { type: 'puzzle', figure: 'deuxRR', dire: 'Un grand rond et un petit rond. Mets-les dans leur trou.', retiens: 'Grand ou petit, c’est toujours un rond.' },
    { type: 'puzzle', figure: 'voilier2', dire: 'Un rectangle et un triangle. Fais le bateau !', retiens: 'La voile est un triangle.' },
    { type: 'montre', dire: 'Regarde bien les deux formes.', retiens: 'Le carré a quatre coins.', etapes: [{ l: ['rond', 'carre'], bon: 'carre' }, { l: ['carre', 'triangle'], bon: 'carre' }] },
    { type: 'puzzle', figure: 'glace2', dire: 'Miam, une glace ! Le triangle va en bas, le rond en haut.', retiens: 'La boule est un rond.' },
    { type: 'montre', dire: 'Regarde bien les deux formes.', retiens: 'Le triangle a trois coins.', etapes: [{ l: ['triangle', 'carre'], bon: 'triangle' }, { l: ['rond', 'triangle'], bon: 'triangle' }] },
    { type: 'puzzle', figure: 'poisson2', dire: 'Un rond et un triangle. Fais le poisson !', retiens: 'La queue du poisson est un triangle.' },
    { type: 'puzzle', figure: 'sapin2', dire: 'Un triangle et un carré. Fais le sapin !', retiens: 'Le sapin est un triangle.' },
    { type: 'montre', dire: 'Une grande forme et une petite forme.', retiens: 'Grand ou petit, un carré reste un carré.', etapes: [{ l: ['carre', 'carre petit'], bon: 'carre' }, { l: ['rond petit', 'rond'], bon: 'rond petit' }] }
  ];
  D.PETIT.forEach(function (d, i) { d.memo = D[4][i].memo; });

  // De neuf à douze ans : quinze grands défis, dont les questions sont fabriquées dans grands.js.
  D[9] = [
    ['axes', 'Les axes de symétrie', 'Un axe de symétrie, c’est un pli : les deux moitiés se recouvrent.', 'Une figure peut avoir plusieurs axes de symétrie, ou aucun.'],
    ['miroir', 'Le miroir', 'Chaque point et son image sont à la même distance du miroir.', 'Un point et son image sont à la même distance de l’axe, juste en face l’un de l’autre.'],
    ['angles', 'Mesurer un angle', 'Un angle se mesure en degrés. L’angle droit mesure 90°.', 'Angle aigu : moins de 90°. Angle droit : 90°. Angle obtus : entre 90° et 180°.'],
    ['famille', 'La famille des quadrilatères', 'Un quadrilatère a 4 côtés. Son nom dépend de ses côtés et de ses angles.', 'Le carré est à la fois un rectangle et un losange.'],
    ['cercle', 'Le cercle', 'Tous les points d’un cercle sont à la même distance de son centre.', 'Le diamètre est le double du rayon. Le tour mesure environ 3,14 fois le diamètre.'],
    ['rectangle', 'L’aire du rectangle', 'Un centimètre carré, 1 cm², est un carreau de 1 cm de côté.', 'Aire du rectangle : longueur × largeur.'],
    ['comparer', 'Aire ou périmètre ?', 'L’aire est l’intérieur, le périmètre est le tour. Compare les deux figures.', 'L’aire et le périmètre ne varient pas ensemble : l’un peut changer sans l’autre.'],
    ['decoupe', 'Découper pour mesurer', 'Pour une figure compliquée, découpe-la en figures simples.', 'On ajoute les aires des morceaux, on soustrait celle des trous.'],
    ['triangle', 'L’aire du triangle', 'Un triangle prend la moitié d’un rectangle.', 'Aire du triangle : base × hauteur ÷ 2.'],
    ['agrandir', 'Agrandir', 'Quand une figure grandit, son tour et son aire ne grandissent pas pareil.', 'Si on double les côtés, le périmètre double, mais l’aire est multipliée par 4.'],
    ['solides', 'Faces, arêtes, sommets', 'Les traits en pointillé sont cachés derrière le solide.', 'Un cube a 6 faces, 12 arêtes et 8 sommets.'],
    ['patron', 'Les patrons du cube', 'Un patron est un solide déplié, à plat. Il faut le replier dans sa tête.', 'Il existe 11 patrons différents du cube.'],
    ['oppose', 'Face à face', 'Deux faces opposées d’un cube ne se touchent jamais.', 'Dans un patron, sur une rangée de 3 cases, la première et la troisième sont opposées.'],
    ['volume', 'Le volume', 'Le volume, c’est la place que prend un solide. On le compte en petits cubes.', 'Volume du pavé droit : longueur × largeur × hauteur.'],
    ['maitre', 'Le chef-d’œuvre', 'Cinq questions mélangées. Lis bien chaque figure.', 'Longueur en cm, aire en cm², volume en cm³ : l’unité dit ce que l’on mesure.']
  ].map(function (x, i) { return { type: x[0] === 'miroir' ? 'miroir' : 'grand', id: x[0], titre: x[1], texte: x[2], retiens: x[3], memo: i }; });

  // l'âge auquel chaque défi convient, dans l'ordre du jeu : ceux qui sont trop faciles pour le joueur sont ouverts d'avance
  D.AGES = {
    4: [3, 3, 3.4, 3.7, 4, 4, 4.3, 4.6, 5, 5, 5.3, 5.6],
    7: [5.6, 5.8, 6, 6, 6.2, 6.3, 6.4, 6.5, 6.6, 6.7, 6.8, 6.9, 7, 7.1, 7.2, 7.3, 7.4, 7.5, 7.6, 7.7, 7.8, 7.9, 8, 8.1, 8.2, 8.3, 8.4],
    9: [8.5, 8.7, 8.9, 9, 9.3, 9.3, 9.5, 9.8, 10, 10.2, 10.3, 10.6, 11.2, 11.4, 11.6]
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Defis = D;
})(this);
