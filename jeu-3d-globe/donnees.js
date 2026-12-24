/* Le globe des explorateurs : ce que le jeu raconte. Les lieux, les animaux, les missions.
 *
 * Tout ce qui est affirmé ici est du savoir bien établi, dit simplement. Les nombres sont arrondis :
 *   - la mer couvre environ 71 % de la Terre ; l'océan Pacifique (environ 165 millions de km²) est plus vaste
 *     que toutes les terres réunies (environ 149 millions de km²) ;
 *   - l'équateur mesure environ 40 075 km ; l'axe de la Terre est penché de 23,4 degrés ;
 *   - Everest 8 849 m ; Nil environ 6 650 km ; cordillère des Andes environ 7 000 km ;
 *   - Sahara environ 9 millions de km², Europe environ 10 millions de km² ;
 *   - la Terre passe au plus près du Soleil début janvier : ce n'est pas la distance qui fait les saisons.
 * Le relief du globe est très exagéré pour qu'on le voie, et les nuages sont inventés.
 */

/* Les codes de textures/lieux.png (fabriquée par outils/textures.py). */
export const LIEUX = {
  1: {nom: 'l’Europe', court: 'Europe', terre: true}, 2: {nom: 'l’Asie', court: 'Asie', terre: true}, 3: {nom: 'l’Afrique', court: 'Afrique', terre: true},
  4: {nom: 'l’Amérique du Nord', court: 'Amérique du Nord', terre: true}, 5: {nom: 'l’Amérique du Sud', court: 'Amérique du Sud', terre: true},
  6: {nom: 'l’Océanie', court: 'Océanie', terre: true}, 7: {nom: 'l’Antarctique', court: 'Antarctique', terre: true},
  10: {nom: 'l’océan Atlantique', court: 'Océan Atlantique'}, 11: {nom: 'l’océan Pacifique', court: 'Océan Pacifique'}, 12: {nom: 'l’océan Indien', court: 'Océan Indien'},
  13: {nom: 'l’océan Arctique', court: 'Océan Arctique'}, 14: {nom: 'l’océan Austral', court: 'Océan Austral'}, 15: {nom: 'la mer Méditerranée', court: 'Mer Méditerranée'},
  16: {nom: 'la mer Noire', court: 'Mer Noire'}, 17: {nom: 'la mer Rouge', court: 'Mer Rouge'}, 18: {nom: 'la mer Caspienne', court: 'Mer Caspienne'}, 19: {nom: 'un lac', court: 'Lac'}
};
export const EUROPE = 1, ASIE = 2, AFRIQUE = 3, AMNORD = 4, AMSUD = 5, OCEANIE = 6, ANTARCTIQUE = 7;
export const ATLANTIQUE = 10, PACIFIQUE = 11, INDIEN = 12, ARCTIQUE = 13, AUSTRAL = 14;

/* Les pays dont le jeu connaît le contour (terre.js). ce : « Ça, c'est… » ou « Ça, ce sont… ». */
export const NOMS_PAYS = {
  france: {nom: 'la France'}, espagne: {nom: 'l’Espagne'}, italie: {nom: 'l’Italie'}, allemagne: {nom: 'l’Allemagne'}, royaumeuni: {nom: 'le Royaume-Uni'},
  egypte: {nom: 'l’Égypte'}, algerie: {nom: 'l’Algérie'}, afriquesud: {nom: 'l’Afrique du Sud'}, madagascar: {nom: 'l’île de Madagascar'},
  bresil: {nom: 'le Brésil'}, argentine: {nom: 'l’Argentine'}, etatsunis: {nom: 'les États-Unis', pluriel: true}, canada: {nom: 'le Canada'}, mexique: {nom: 'le Mexique'},
  chine: {nom: 'la Chine'}, inde: {nom: 'l’Inde'}, japon: {nom: 'le Japon'}, russie: {nom: 'la Russie'}, australie: {nom: 'l’Australie'},
  groenland: {nom: 'le Groenland'}, arabie: {nom: 'l’Arabie saoudite'}, indonesie: {nom: 'l’Indonésie'}, nouvellezelande: {nom: 'la Nouvelle-Zélande'}
};
/* Un pays entouré d'un seul autre : terre.js n'a que le contour extérieur du grand, voici celui du petit (lon, lat…), de même
 * source (Natural Earth, domaine public). Le Lesotho n'est pas l'Afrique du Sud. */
export const ENCLAVES = [
  {dans: 'afriquesud', nom: 'le Lesotho', contour: [28.98, -28.96, 29.32, -29.26, 29.02, -29.74, 28.85, -30.07, 28.29, -30.23, 28.11, -30.55, 27.75, -30.64, 27, -29.88, 27.53, -29.24, 28.07, -28.85, 28.54, -28.65, 28.98, -28.96]}
];
export const NOMS_FLEUVES = {
  nil: 'le Nil, en Afrique', amazone: 'l’Amazone, en Amérique du Sud', mississippi: 'le Mississippi, en Amérique du Nord', yangzi: 'le Yangzi Jiang, le « fleuve Bleu », en Chine'
};

export const ANIMAUX = [
  {id: 'manchot', nom: 'le manchot', lat: -72.5, lon: 14},
  {id: 'ours', nom: 'l’ours blanc', lat: 77, lon: 8},
  {id: 'lion', nom: 'le lion', lat: -3, lon: 35},
  {id: 'kangourou', nom: 'le kangourou', lat: -24, lon: 134}
];
const OU_VIT = {
  manchot: 'Ça, c’est le manchot ! Il vit tout en bas, sur la glace.', ours: 'Ça, c’est l’ours blanc ! Il vit tout en haut, sur la glace.',
  lion: 'Ça, c’est le lion ! Il vit en Afrique, où il fait chaud.', kangourou: 'Ça, c’est le kangourou ! Il vit en Australie.'
};
export const ouVit = id => OU_VIT[id];

const HIMALAYA = [[35.5, 74], [32.5, 77.5], [30.5, 80], [28.6, 84], [27.9, 87], [27.8, 90], [28.3, 93], [29.3, 95.5], [33, 82], [33, 90]];
const ANDES = [[10.5, -73], [4.5, -74.5], [-2, -78.6], [-9.5, -77.3], [-15.5, -71.5], [-20.5, -68], [-28, -68.7], [-36, -70.5], [-44, -72], [-51.5, -73.2]];

/* ---------------------------------------------------------------- 4 ans ----
 * Une seule chose à faire par mission. texte : ce qui est écrit (très court) ; dit : ce qui est lu à voix haute. */
const M4 = [
  {id: 'terre', nom: 'La terre', picto: 'terre', etapes: [{
    type: 'touche', cible: {g: 'terre'}, vue: [15, 20],
    texte: 'Touche la terre !',
    dit: 'Voici notre planète. Fais-la tourner avec ton doigt ! Puis touche la terre : elle est verte ou jaune.',
    aide: 'La terre est verte ou jaune. Touche-la !',
    sinon: h => h.glace ? 'Ça, c’est de la glace qui flotte sur la mer. Cherche une terre verte ou jaune.' : 'Ça, c’est la mer : c’est de l’eau. La terre est verte ou jaune.',
    bravo: 'Bravo ! Ici, c’est la terre. On peut y marcher et y construire des maisons.'}]},
  {id: 'mer', nom: 'La mer', picto: 'mer', etapes: [{
    type: 'touche', cible: {g: 'mer'}, vue: [10, -30],
    texte: 'Touche la mer !',
    dit: 'Maintenant, touche la mer. Elle est toute bleue.',
    aide: 'La mer est toute bleue. Touche le bleu !',
    sinon: () => 'Ça, c’est la terre. La mer est toute bleue.',
    bravo: 'Oui ! C’est la mer. Sur notre planète, il y a plus de mer que de terre.'}]},
  {id: 'froid', nom: 'Le froid', picto: 'froid', etapes: [{
    type: 'touche', cible: {g: 'froid'}, vue: [68, -30],
    texte: 'Où fait-il très froid ?',
    dit: 'Où fait-il très froid ? Touche la glace blanche.',
    aide: 'La glace est blanche. Elle est tout en haut et tout en bas.',
    sinon: () => 'Ici, il ne fait pas assez froid. Cherche le blanc, tout en haut ou tout en bas.',
    bravo: 'Brr ! Tout en haut et tout en bas de notre planète, il fait très froid. Il y a de la glace toute l’année.'}]},
  {id: 'chaud', nom: 'Le chaud', picto: 'chaud', etapes: [{
    type: 'touche', cible: {g: 'desert'}, vue: [22, 12],
    texte: 'Où fait-il très chaud ?',
    dit: 'Où fait-il très chaud ? Touche le grand désert jaune.',
    aide: 'Le désert est une grande tache jaune.',
    sinon: h => h.froid ? 'Oh non, ici il gèle ! Le désert chaud est tout jaune.' : 'Ici, ce n’est pas le désert. Cherche la grande tache jaune.',
    bravo: 'Quelle chaleur ! C’est le désert. Il y fait très chaud le jour, et il ne pleut presque jamais.'}]},
  {id: 'manchot', nom: 'Le manchot', picto: 'manchot', etapes: [{
    type: 'touche', cible: {g: 'animal', id: 'manchot'}, vue: [-55, 14],
    texte: 'Trouve le manchot !',
    dit: 'Trouve le manchot ! Il vit sur la glace, tout en bas.',
    aide: 'Le manchot est tout en bas, sur la glace.',
    bravo: 'C’est le manchot empereur ! Il vit en Antarctique, tout en bas de la planète. Il ne sait pas voler, mais il nage très bien.'}]},
  {id: 'ours', nom: 'L’ours blanc', picto: 'ours', etapes: [{
    type: 'touche', cible: {g: 'animal', id: 'ours'}, vue: [62, 8],
    texte: 'Trouve l’ours blanc !',
    dit: 'Trouve l’ours blanc ! Il vit sur la glace, tout en haut.',
    aide: 'L’ours blanc est tout en haut, sur la glace.',
    bravo: 'C’est l’ours blanc ! Il vit tout en haut de la planète, sur la glace qui flotte. Lui et le manchot ne se rencontrent jamais !'}]},
  {id: 'lion', nom: 'Le lion', picto: 'lion', etapes: [{
    type: 'touche', cible: {g: 'animal', id: 'lion'}, vue: [0, 30],
    texte: 'Trouve le lion !',
    dit: 'Trouve le lion ! Il vit en Afrique, où il fait chaud.',
    aide: 'Le lion est en Afrique, la grande terre au milieu.',
    bravo: 'C’est le lion ! Il vit en Afrique, dans la savane : une grande plaine d’herbes hautes où il fait chaud.'}]},
  {id: 'kangourou', nom: 'Le kangourou', picto: 'kangourou', etapes: [{
    type: 'touche', cible: {g: 'animal', id: 'kangourou'}, vue: [-22, 134],
    texte: 'Trouve le kangourou !',
    dit: 'Trouve le kangourou ! Il vit très loin, sur une grande île.',
    aide: 'Le kangourou est sur une grande île, l’Australie.',
    bravo: 'C’est le kangourou ! Il vit en Australie. Son bébé grandit bien au chaud dans sa poche.'}]},
  {id: 'france', nom: 'La France', picto: 'france', etapes: [{
    type: 'touche', cible: {g: 'pays', id: 'france'}, vue: [46.5, 2.5, 1.5], depart: [34, 14, 1.3], montre: {pays: ['france']}, etiquette: 'France',
    texte: 'Trouve la France !',
    dit: 'Trouve la France. Regarde bien : elle brille !',
    aide: 'La France est là : elle brille. Touche-la !',
    bravo: 'Bravo ! C’est la France. Sa capitale s’appelle Paris.'}]},
  {id: 'nuit', nom: 'Le jour et la nuit', picto: 'nuit', nuit: true, etapes: [{
    type: 'touche', cible: {g: 'nuit'}, vue: null,
    texte: 'Où fait-il nuit ?',
    dit: 'Où fait-il nuit ? Touche le côté tout sombre.',
    aide: 'Le côté sombre, c’est la nuit. Touche-le !',
    sinon: () => 'Ici, il fait jour : le Soleil éclaire. Cherche le côté sombre.',
    bravo: 'Oui ! Le Soleil éclaire un seul côté de la planète. De ce côté, il fait jour. De l’autre côté, il fait nuit : c’est l’heure de dormir.'}]}
];

/* ---------------------------------------------------------------- 7 ans ----
 * Plusieurs étapes par mission. touche : toucher le bon endroit ; quiz : choisir une réponse ;
 * tourne : faire tourner la Terre, dans son vrai sens (vers l'est), jusqu'à ce que le jour se lève (ou que la nuit tombe) quelque part ; saison : changer de mois. */
const touche = (texte, cible, vue, etiquette, aide, bravo, plus) => Object.assign({type: 'touche', texte, cible, vue, etiquette, aide, bravo}, plus || {});
const quiz = (question, choix, bravo, plus) => Object.assign({type: 'quiz', texte: question, choix, bravo}, plus || {});

const M7 = [
  {id: 'continents1', nom: 'Trois continents', picto: 'continents', etapes: [
    touche('Touche l’Afrique.', {g: 'continent', code: AFRIQUE}, [5, 20], 'Afrique',
      'L’Afrique est au sud de l’Europe. On y voit la grande étendue jaune du Sahara.',
      'L’Afrique ! C’est le continent du Sahara, le plus grand désert chaud du monde, et de la savane où vivent les lions, les girafes et les éléphants.'),
    touche('Touche l’Europe.', {g: 'continent', code: EUROPE}, [50, 15], 'Europe',
      'L’Europe est au nord de l’Afrique, de l’autre côté de la mer Méditerranée. C’est un petit continent tout découpé.',
      'L’Europe ! C’est le continent de la France. Il est petit, mais il compte près de cinquante pays.'),
    touche('Touche l’Asie.', {g: 'continent', code: ASIE}, [45, 90], 'Asie',
      'L’Asie est à l’est de l’Europe : c’est la plus grande terre du globe.',
      'L’Asie ! C’est le plus grand continent. Plus de la moitié des habitants de la Terre y vivent.')]},
  {id: 'continents2', nom: 'Les autres continents', picto: 'continents', etapes: [
    touche('Touche l’Amérique du Nord.', {g: 'continent', code: AMNORD}, [45, -100], 'Amérique du Nord',
      'Depuis l’Europe, traverse l’océan Atlantique vers l’ouest.',
      'L’Amérique du Nord ! On y trouve le Canada, les États-Unis et le Mexique.'),
    touche('Touche l’Amérique du Sud.', {g: 'continent', code: AMSUD}, [-12, -58], 'Amérique du Sud',
      'L’Amérique du Sud est juste sous l’Amérique du Nord. Elle a la forme d’un cornet de glace.',
      'L’Amérique du Sud ! La plus grande forêt tropicale du monde, l’Amazonie, y pousse.'),
    touche('Touche l’Océanie.', {g: 'continent', code: OCEANIE}, [-25, 134], 'Océanie',
      'Cherche l’Australie, la très grande île au sud-est de l’Asie.',
      'L’Océanie ! Elle réunit l’Australie, la Nouvelle-Zélande et des milliers d’îles de l’océan Pacifique.'),
    touche('Touche l’Antarctique.', {g: 'continent', code: ANTARCTIQUE}, [-80, 30], 'Antarctique',
      'L’Antarctique est tout en bas du globe, autour du pôle Sud. Fais glisser le globe vers le haut pour le voir.',
      'L’Antarctique ! C’est le continent le plus froid. Il est presque entièrement recouvert de glace. Personne n’y habite pour toujours : seuls des scientifiques y séjournent.')]},
  {id: 'oceans', nom: 'Les cinq océans', picto: 'mer', etapes: [
    touche('Touche l’océan Atlantique.', {g: 'ocean', code: ATLANTIQUE}, [15, -38], 'Océan Atlantique',
      'L’océan Atlantique sépare l’Europe et l’Afrique de l’Amérique.',
      'L’océan Atlantique ! C’est le deuxième plus grand océan. Il borde toute la côte ouest de la France.'),
    touche('Touche l’océan Pacifique.', {g: 'ocean', code: PACIFIQUE}, [0, -150], 'Océan Pacifique',
      'L’océan Pacifique est immense : il s’étend entre l’Amérique et l’Asie.',
      'L’océan Pacifique ! C’est le plus grand et le plus profond des océans. À lui seul, il est plus vaste que toutes les terres réunies.'),
    touche('Touche l’océan Indien.', {g: 'ocean', code: INDIEN}, [-20, 78], 'Océan Indien',
      'L’océan Indien est au sud de l’Inde, entre l’Afrique et l’Australie.',
      'L’océan Indien ! C’est le troisième plus grand océan. Il baigne l’Afrique, l’Asie et l’Australie.'),
    touche('Touche l’océan Arctique.', {g: 'ocean', code: ARCTIQUE}, [84, 0], 'Océan Arctique',
      'L’océan Arctique est tout en haut du globe, autour du pôle Nord.',
      'L’océan Arctique ! C’est le plus petit des océans. Une grande partie est couverte de glace flottante : la banquise.'),
    touche('Touche l’océan Austral.', {g: 'ocean', code: AUSTRAL}, [-64, 90], 'Océan Austral',
      'L’océan Austral entoure l’Antarctique, tout en bas du globe.',
      'L’océan Austral ! Il fait tout le tour de l’Antarctique. Avec lui, la Terre compte cinq océans.')]},
  {id: 'equateur', nom: 'L’équateur et les pôles', picto: 'equateur', etapes: [
    touche('Touche le pôle Nord.', {g: 'zone', lat: 90, lon: 0, rayon: 11}, [90, 0], 'Pôle Nord',
      'Le pôle Nord est tout en haut du globe. Fais glisser le globe vers le bas pour le voir.',
      'Le pôle Nord ! Il n’y a pas de terre ici : seulement la banquise, de la glace qui flotte sur l’océan Arctique.'),
    touche('Touche le pôle Sud.', {g: 'zone', lat: -90, lon: 0, rayon: 11}, [-90, 0], 'Pôle Sud',
      'Le pôle Sud est tout en bas du globe, au milieu de l’Antarctique.',
      'Le pôle Sud ! Lui se trouve sur un continent, l’Antarctique. Ici, la terre est cachée sous près de 3 kilomètres de glace.'),
    touche('Touche l’équateur.', {g: 'equateur'}, [0, 20], null,
      'L’équateur est une ligne imaginaire qui fait le tour de la Terre, à égale distance des deux pôles : au milieu.',
      'L’équateur ! Cette ligne imaginaire partage la Terre en deux moitiés : l’hémisphère Nord et l’hémisphère Sud. Elle mesure environ 40 000 kilomètres.',
      {apres: {equateur: true}}),
    quiz('La France est-elle dans l’hémisphère Nord ou dans l’hémisphère Sud ?', [
      {t: 'Dans l’hémisphère Nord', ok: true},
      {t: 'Dans l’hémisphère Sud', aide: 'Regarde le globe : la France est au-dessus de l’équateur, du côté du pôle Nord.'}],
      'Oui ! La France est dans l’hémisphère Nord, à peu près à mi-chemin entre l’équateur et le pôle Nord.',
      {montre: {equateur: true, pays: ['france']}, vue: [18, 2.5]})]},
  {id: 'pays', nom: 'Des pays du monde', picto: 'france', etapes: [
    touche('Touche la France.', {g: 'pays', id: 'france'}, [46.5, 2.5, 1.5], 'France',
      'La France est à l’ouest de l’Europe, au bord de l’océan Atlantique. Elle a la forme d’un hexagone.',
      'La France ! On la surnomme l’Hexagone, parce que sa forme a à peu près six côtés.'),
    touche('Touche le Brésil.', {g: 'pays', id: 'bresil'}, [-10, -52], 'Brésil',
      'Le Brésil occupe presque la moitié de l’Amérique du Sud, du côté de l’océan Atlantique.',
      'Le Brésil ! C’est le plus grand pays d’Amérique du Sud. On y parle portugais.'),
    touche('Touche l’Égypte.', {g: 'pays', id: 'egypte'}, [26.5, 30, 1.4], 'Égypte',
      'L’Égypte est au nord-est de l’Afrique, entre la mer Méditerranée et la mer Rouge.',
      'L’Égypte ! C’est le pays des pyramides. Presque tout le pays est un désert, traversé par un grand fleuve : le Nil.'),
    touche('Touche la Chine.', {g: 'pays', id: 'chine'}, [35, 103], 'Chine',
      'La Chine est un immense pays de l’est de l’Asie.',
      'La Chine ! Plus d’un milliard de personnes y vivent.'),
    touche('Touche l’Australie.', {g: 'pays', id: 'australie'}, [-25, 134], 'Australie',
      'L’Australie est une île immense de l’hémisphère Sud, entre l’océan Indien et l’océan Pacifique.',
      'L’Australie ! C’est à la fois une île géante et un pays : le pays des kangourous et des koalas.')]},
  {id: 'capitales', nom: 'Les capitales', picto: 'capitale', etapes: [
    quiz('Quelle est la capitale de la France ?', [
      {t: 'Paris', ok: true},
      {t: 'Lyon', aide: 'Lyon est une grande ville de France, mais ce n’est pas la capitale.'},
      {t: 'Marseille', aide: 'Marseille est une grande ville de France, au bord de la mer Méditerranée, mais ce n’est pas la capitale.'}],
      'Paris ! La capitale est la ville principale d’un pays. C’est le plus souvent là que travaille son gouvernement.', {ville: [48.86, 2.35, 'Paris'], vue: [46.5, 2.5, 1.5], montre: {pays: ['france']}}),
    quiz('Quelle est la capitale du Japon ?', [
      {t: 'Pékin', aide: 'Pékin est la capitale de la Chine, le pays voisin.'},
      {t: 'Tokyo', ok: true},
      {t: 'Séoul', aide: 'Séoul est la capitale de la Corée du Sud.'}],
      'Tokyo ! C’est la capitale du Japon, et l’une des plus grandes villes du monde.', {ville: [35.68, 139.76, 'Tokyo'], vue: [36, 138, 1.4], montre: {pays: ['japon']}}),
    quiz('Quelle est la capitale de l’Égypte ?', [
      {t: 'Alexandrie', aide: 'Alexandrie est une grande ville d’Égypte, au bord de la mer, mais ce n’est pas la capitale.'},
      {t: 'Rabat', aide: 'Rabat est la capitale du Maroc.'},
      {t: 'Le Caire', ok: true}],
      'Le Caire ! La capitale de l’Égypte est au bord du Nil, tout près des grandes pyramides.', {ville: [30.05, 31.25, 'Le Caire'], vue: [26.5, 30, 1.4], montre: {pays: ['egypte']}}),
    quiz('Quelle est la capitale du Brésil ?', [
      {t: 'Rio de Janeiro', aide: 'Rio de Janeiro est très célèbre, mais elle n’est plus la capitale depuis 1960.'},
      {t: 'Brasília', ok: true},
      {t: 'São Paulo', aide: 'São Paulo est la plus grande ville du Brésil, mais ce n’est pas sa capitale.'}],
      'Brasília ! Cette ville a été construite exprès pour devenir la capitale, en 1960.', {ville: [-15.8, -47.9, 'Brasília'], vue: [-12, -52], montre: {pays: ['bresil']}}),
    quiz('Quelle est la capitale des États-Unis ?', [
      {t: 'New York', aide: 'New York est la plus grande ville des États-Unis, mais ce n’est pas la capitale.'},
      {t: 'Los Angeles', aide: 'Los Angeles est une très grande ville de la côte ouest, mais ce n’est pas la capitale.'},
      {t: 'Washington', ok: true}],
      'Washington ! C’est là que travaille le président des États-Unis, à la Maison-Blanche.', {ville: [38.9, -77.04, 'Washington'], vue: [40, -97], montre: {pays: ['etatsunis']}})]},
  {id: 'fleuves', nom: 'Les grands fleuves', picto: 'fleuve', etapes: [
    touche('Quatre grands fleuves brillent sur le globe. Touche le Nil.', {g: 'fleuve', id: 'nil'}, [18, 31.5, 1.3], 'Nil',
      'Le Nil coule en Afrique, du sud vers le nord. Il traverse le désert jusqu’à la mer Méditerranée.',
      'Le Nil ! Avec environ 6 650 kilomètres, c’est l’un des deux plus longs fleuves du monde. Il traverse le Sahara et se jette dans la mer Méditerranée.',
      {montre: {fleuves: ['nil', 'amazone', 'mississippi', 'yangzi']}}),
    touche('Touche l’Amazone.', {g: 'fleuve', id: 'amazone'}, [-3.3, -62, 1.3], 'Amazone',
      'L’Amazone traverse l’Amérique du Sud d’ouest en est, tout près de l’équateur.',
      'L’Amazone ! C’est le fleuve qui transporte le plus d’eau au monde. Il naît dans les montagnes des Andes et traverse la grande forêt d’Amazonie.',
      {montre: {fleuves: ['nil', 'amazone', 'mississippi', 'yangzi']}}),
    quiz('Où un fleuve termine-t-il son voyage ?', [
      {t: 'Au sommet d’une montagne', aide: 'C’est l’inverse : un fleuve naît souvent dans la montagne, puis il descend.'},
      {t: 'Dans la mer ou dans l’océan', ok: true},
      {t: 'Dans un nuage', aide: 'L’eau des nuages retombe en pluie et remplit les rivières, mais le fleuve, lui, coule sur la terre.'}],
      'Oui ! Un fleuve descend toujours, depuis sa source jusqu’à la mer ou l’océan, où il se jette.',
      {montre: {fleuves: ['nil', 'amazone', 'mississippi', 'yangzi']}, vue: [18, 31.5, 1.3]})]},
  {id: 'montagnes', nom: 'Montagnes et déserts', picto: 'montagne', etapes: [
    touche('Touche le désert du Sahara.', {g: 'sahara'}, [23, 10], 'Sahara',
      'Le Sahara occupe presque tout le nord de l’Afrique : c’est la grande étendue jaune.',
      'Le Sahara ! C’est le plus grand désert chaud du monde : il est presque aussi grand que toute l’Europe.'),
    touche('Touche l’Himalaya, la plus haute chaîne de montagnes.', {g: 'ligne', pts: HIMALAYA, tol: 3.2}, [30, 85, 1.3], 'Himalaya',
      'L’Himalaya est en Asie, juste au nord de l’Inde : cherche la longue chaîne blanche de neige.',
      'L’Himalaya ! C’est la plus haute chaîne de montagnes du monde. Son plus haut sommet, l’Everest, culmine à 8 849 mètres.'),
    touche('Touche la cordillère des Andes.', {g: 'ligne', pts: ANDES, tol: 3.2}, [-18, -69], 'Andes',
      'La cordillère des Andes longe toute la côte ouest de l’Amérique du Sud.',
      'La cordillère des Andes ! Avec environ 7 000 kilomètres, c’est la plus longue chaîne de montagnes de tous les continents.'),
    quiz('Qu’est-ce qu’un désert ?', [
      {t: 'Un endroit où il fait toujours chaud', aide: 'Pas toujours ! Il existe des déserts glacés : l’Antarctique est même le plus grand désert du monde.'},
      {t: 'Un endroit plein de sable', aide: 'Beaucoup de déserts sont faits de cailloux, ou même de glace, et pas de sable.'},
      {t: 'Un endroit où il ne pleut presque jamais', ok: true}],
      'Oui ! Un désert est un endroit où il ne pleut presque jamais. Il peut être brûlant comme le Sahara, ou glacé comme l’Antarctique, le plus grand désert du monde.',
      {vue: [23, 10]})]},
  {id: 'journuit', nom: 'Le jour et la nuit', picto: 'nuit', nuit: true, etapes: [
    touche('Touche un endroit où il fait nuit en ce moment.', {g: 'nuit'}, null, null,
      'Le Soleil est à droite. Le côté de la Terre qu’il n’éclaire pas est sombre : c’est là qu’il fait nuit.',
      'Oui ! Le Soleil n’éclaire qu’une moitié de la Terre à la fois : là, c’est le jour. Dans l’autre moitié, c’est la nuit.',
      {sinon: () => 'Ici, il fait jour. '}),
    {type: 'tourne', lieu: [46.5, 2.5], nuit: false, texte: 'Il fait nuit en France. Fais tourner la Terre pour que le jour se lève.', montre: {pays: ['france']}, vue: [35, 50],
     aide: 'Fais glisser le globe vers la droite : c’est dans ce sens que la Terre tourne. Quand la France arrive du côté éclairé, le jour se lève.',
     bravo: 'Le jour se lève sur la France ! Le Soleil n’a pas bougé : c’est la Terre qui a tourné.'},
    quiz('Pourquoi le jour et la nuit se suivent-ils ?', [
      {t: 'Parce que le Soleil s’éteint', aide: 'Le Soleil brille tout le temps ! Il éclaire toujours un côté de la Terre, jamais les deux.'},
      {t: 'Parce que la Terre tourne sur elle-même', ok: true},
      {t: 'Parce que les nuages cachent le Soleil', aide: 'Les nuages rendent le jour plus gris, mais ils ne font pas la nuit.'}],
      'Oui ! La Terre tourne sur elle-même comme une toupie : chaque endroit passe du côté éclairé, puis du côté sombre. Un tour complet dure 24 heures : un jour et une nuit.'),
    quiz('Quand il est midi à Paris, que se passe-t-il en Nouvelle-Zélande, de l’autre côté du globe ?', [
      {t: 'Il est midi aussi', aide: 'Non : le Soleil ne peut pas éclairer les deux côtés de la Terre en même temps.'},
      {t: 'C’est le milieu de la nuit', ok: true},
      {t: 'Le Soleil se lève', aide: 'Pas tout à fait : la Nouvelle-Zélande est presque à l’opposé de la France, en plein du côté sombre.'}],
      'Oui ! Quand il est midi à Paris, il est presque minuit en Nouvelle-Zélande.', {montre: {pays: ['france', 'nouvellezelande']}})]},
  {id: 'saisons', nom: 'Les saisons', picto: 'saisons', saisons: true, etapes: [
    {type: 'saison', vers: 'decembre', texte: 'La Terre est penchée. Appuie sur « Décembre » et regarde bien le pôle Nord.', vue: [40, 2.5],
     aide: 'Le bouton « Décembre » est en bas de l’écran.',
     bravo: 'En décembre, le pôle Nord reste dans l’ombre : il y fait nuit pendant des mois. La moitié nord de la Terre reçoit moins de soleil : c’est l’hiver en France.'},
    quiz('En décembre, c’est l’hiver en France. Quelle saison fait-il en Australie, dans l’hémisphère Sud ?', [
      {t: 'L’hiver aussi', aide: 'Regarde le globe : en décembre, c’est la moitié sud qui est la mieux éclairée.'},
      {t: 'L’été', ok: true},
      {t: 'Il n’y a pas de saisons en Australie', aide: 'Si, il y a des saisons en Australie, mais pas en même temps que chez nous.'}],
      'L’été ! Les saisons sont inversées entre le nord et le sud. En Australie, Noël tombe en plein été.',
      {vue: [-25, 134], montre: {pays: ['australie'], equateur: true}}),
    {type: 'saison', vers: 'juin', texte: 'Et maintenant, appuie sur « Juin ».', vue: [40, 2.5],
     aide: 'Le bouton « Juin » est en bas de l’écran.',
     bravo: 'En juin, c’est le contraire : la moitié nord est mieux éclairée. C’est l’été en France, et l’hiver en Australie.'},
    touche('Nous sommes en juin. Touche le pôle où le Soleil ne se couche pas.', {g: 'zone', lat: 90, lon: 0, rayon: 14}, [90, 0], 'Pôle Nord',
      'En juin, quel pôle est dans la lumière ? Fais glisser le globe pour regarder tout en haut, puis tout en bas.',
      'Le pôle Nord ! En juin, le Soleil n’y disparaît jamais : c’est le soleil de minuit. Au pôle Sud, au même moment, c’est la longue nuit polaire.',
      {sinon: h => h.lat < -60 ? 'Au pôle Sud, en juin, il fait nuit tout le temps. Regarde l’autre pôle ! ' : null}),
    quiz('Pourquoi y a-t-il des saisons ?', [
      {t: 'Parce que la Terre s’approche puis s’éloigne du Soleil', aide: 'C’est ce que beaucoup de gens croient, mais non : la Terre est même un peu plus près du Soleil en janvier, en plein hiver français !'},
      {t: 'Parce que le Soleil chauffe plus fort en été', aide: 'Le Soleil brille toujours pareil. C’est la façon dont ses rayons arrivent sur la Terre qui change.'},
      {t: 'Parce que la Terre est penchée', ok: true}],
      'Oui ! La Terre est penchée. Pendant qu’elle fait le tour du Soleil, en un an, chaque moitié est tour à tour la mieux éclairée : c’est ce qui fait les saisons.')]},
  {id: 'voyage', nom: 'Le grand voyage', picto: 'voyage', etapes: [
    touche('Énigme : touche le plus grand océan du monde.', {g: 'ocean', code: PACIFIQUE}, [0, -150], 'Océan Pacifique',
      'Il s’étend entre l’Amérique et l’Asie : c’est l’océan Pacifique.', 'L’océan Pacifique, bien sûr !'),
    touche('Touche le continent le plus froid.', {g: 'continent', code: ANTARCTIQUE}, [-80, 30], 'Antarctique',
      'Il est tout en bas du globe, couvert de glace : c’est l’Antarctique.', 'L’Antarctique, le continent de glace !'),
    touche('Touche le pays des pyramides, traversé par le Nil.', {g: 'pays', id: 'egypte'}, [26.5, 30, 1.4], 'Égypte',
      'C’est l’Égypte, au nord-est de l’Afrique.', 'L’Égypte !'),
    touche('Touche la plus haute chaîne de montagnes du monde.', {g: 'ligne', pts: HIMALAYA, tol: 3.2}, [30, 85, 1.3], 'Himalaya',
      'C’est l’Himalaya, en Asie, au nord de l’Inde.', 'L’Himalaya, le toit du monde !'),
    touche('Touche le plus grand pays d’Amérique du Sud.', {g: 'pays', id: 'bresil'}, [-10, -52], 'Brésil',
      'C’est le Brésil, du côté de l’océan Atlantique.', 'Le Brésil !'),
    touche('Touche le pays des kangourous.', {g: 'pays', id: 'australie'}, [-25, 134], 'Australie',
      'C’est l’Australie, la très grande île de l’hémisphère Sud.', 'L’Australie !'),
    touche('Pour finir, rentre à la maison : touche la France.', {g: 'pays', id: 'france'}, [46.5, 2.5, 1.5], 'France',
      'La France est à l’ouest de l’Europe, au bord de l’océan Atlantique.', 'Te voilà de retour en France. Quel voyage ! Faire le tour de la Terre, c’est parcourir environ 40 000 kilomètres.')]}
];

export const MISSIONS = {4: M4, 7: M7};
