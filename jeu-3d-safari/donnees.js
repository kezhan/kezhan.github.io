// Le grand safari — les données : les quatre milieux, les animaux, les missions des deux âges.
// Tous les faits ont été relus un par un ; les tailles des petits animaux sont grossies dans le jeu pour qu'on les voie de la jeep.

export const MILIEUX = [
  { id: 'savane', nom: 'La savane', ou: 'en Afrique', dans: 'dans la savane', temp: 'chaud', coul: '#e2a93b',
    arrivee: 'La savane d’Afrique : de grandes herbes, quelques arbres, et il fait chaud.' },
  { id: 'jungle', nom: 'La jungle', ou: 'en Amazonie, en Amérique du Sud', dans: 'dans la jungle', temp: 'chaud', coul: '#2f9a4a',
    arrivee: 'La forêt d’Amazonie, en Amérique du Sud : il fait chaud et il pleut presque tous les jours.' },
  { id: 'banquise', nom: 'La banquise', ou: 'en Arctique, autour du pôle Nord', dans: 'sur la banquise', temp: 'froid', coul: '#5fb4de',
    arrivee: 'La banquise de l’Arctique, au pôle Nord : de la mer gelée. Pas de manchots ici : ils vivent à l’autre bout de la Terre, au sud !' },
  { id: 'desert', nom: 'Le désert', ou: 'au Sahara, en Afrique', dans: 'dans le désert', temp: 'chaud', coul: '#e8873a',
    arrivee: 'Le désert du Sahara, en Afrique : du sable, des cailloux, presque jamais de pluie.' }
];

// histoire : une question posée dans l'album (dès 7 ans), la bonne réponse en premier (le jeu les mélange), puis ce qu'il y a derrière ; lien : un autre jeu qui continue l'histoire, montré après la réponse. Sources : outils-jeux/sources.md
// place : dr = distance à la piste (vers l'extérieur), s = décalage le long de la piste (mètres) ; ech = grossissement dans le jeu
// tour = le petit circuit que l'animal parcourt (demi-axes en mètres), vit = sa vitesse de marche (m/s)
export const ANIMAUX = [
  { id: 'lion', nom: 'lion', le: 'le lion', du: 'du lion', un: 'un lion', milieu: 0, dr: 7, s: -2.8, ech: 1.35, tour: [2.6, 1.5], vit: .9, pas: 1.25,
    classe: 'mammifère', regime: 'carnivore', mange: 'Il chasse des zèbres, des gnous, des antilopes. Ce sont surtout les lionnes qui chassent.',
    signe: 'Le lion a une grosse crinière autour de la tête.',
    fait: 'Seul le mâle porte une crinière. Les lions vivent en famille : une troupe.',
    pres: 'Les petits points sombres où poussent ses moustaches sont différents chez chaque lion : les savants s’en servent pour les reconnaître.',
    menace: 'Menacé : la savane sauvage rétrécit et il reste de moins en moins de lions.', cri: 'rugit', verbe: 'Le lion rugit.' },
  { id: 'zebre', nom: 'zèbre', le: 'le zèbre', du: 'du zèbre', un: 'un zèbre', milieu: 0, dr: 10.5, s: 3.1, ech: 1.2, tour: [3, 1.6], vit: 1.0, pas: 1.4,
    classe: 'mammifère', regime: 'herbivore', mange: 'Il broute de l’herbe toute la journée.',
    signe: 'Le zèbre a des rayures noires et blanches.',
    fait: 'Chaque zèbre a ses propres rayures : il n’y en a pas deux pareils, comme tes empreintes de doigts.',
    histoire: { q: 'Des savants ont mis des manteaux rayés à des chevaux, puis ils les ont filmés. Qu’ont-ils vu, à ton avis ?', r: ['Moins de mouches s’y posent', 'Ils courent plus vite', 'Ils ont moins chaud'],
      puis: 'Les taons, de grosses mouches qui piquent, se posaient bien moins sur un manteau rayé que sur un noir ou un blanc. Près d’un zèbre, ils arrivent trop vite et se cognent au lieu d’atterrir. En Afrique, des mouches donnent des maladies : voilà peut-être à quoi servent les rayures.' },
    pres: 'Sa patte arrière a l’air de plier à l’envers : cette articulation n’est pas son genou, c’est sa cheville !',
    menace: null, cri: 'hennit', verbe: 'Le zèbre hennit.' },
  { id: 'girafe', nom: 'girafe', le: 'la girafe', du: 'de la girafe', un: 'une girafe', milieu: 0, dr: 18, s: -6, ech: 1, tour: [3.2, 1.9], vit: 1.0, pas: 2.7,
    classe: 'mammifère', regime: 'herbivore', mange: 'Elle mange les feuilles des acacias, tout en haut.',
    signe: 'La girafe a un très long cou.',
    fait: 'C’est le plus haut de tous les animaux : jusqu’à plus de 5 mètres. Son long cou attrape les feuilles que les autres n’atteignent pas.',
    pres: 'Quand elle marche, les deux pattes du même côté avancent presque ensemble.',
    menace: 'Menacée : il y a de moins en moins de girafes, car leur savane devient des champs.', cri: 'presque muette', verbe: 'La girafe est presque muette : elle fait de tout petits bruits.' },
  { id: 'elephant', nom: 'éléphant', le: 'l’éléphant', du: 'de l’éléphant', un: 'un éléphant', milieu: 0, dr: 17.5, s: 7.3, ech: .92, tour: [2.6, 1.6], vit: .8, pas: 3.0,
    classe: 'mammifère', regime: 'herbivore', mange: 'Il mange de l’herbe, des feuilles, des écorces : plus de 100 kilos par jour.',
    signe: 'L’éléphant est tout gris, avec une trompe et de grandes oreilles.',
    fait: 'C’est le plus gros animal qui marche sur la terre. Il agite ses grandes oreilles pour se rafraîchir.',
    pres: 'Il marche sur la pointe des doigts, posés sur un gros coussin de graisse.',
    menace: 'Menacé : des braconniers le tuent pour l’ivoire de ses défenses, et il manque de place pour vivre.', cri: 'barrit', verbe: 'L’éléphant barrit.' },
  { id: 'elephanteau', modele: 'elephanteau', bebe: 'elephant', nom: 'éléphanteau', le: 'l’éléphanteau', du: 'de l’éléphanteau', un: 'un éléphanteau', milieu: 0, dr: 12.3, s: 8.5, ech: 1.05, tour: [1.7, 1.1], vit: .7, pas: 1.0,
    signe: 'L’éléphanteau est le bébé de l’éléphant : il est tout petit à côté de sa maman.', cri: 'barrit', verbe: 'L’éléphanteau barrit, tout doucement.' },

  { id: 'jaguar', nom: 'jaguar', le: 'le jaguar', du: 'du jaguar', un: 'un jaguar', milieu: 1, dr: 10.4, s: 1.3, ech: 1.75, tour: [2.8, 1.4], vit: .8, pas: .9,
    classe: 'mammifère', regime: 'carnivore', mange: 'Il chasse des cabiais, des tortues, des poissons et même des caïmans.',
    signe: 'Le jaguar est un gros chat jaune couvert de taches noires.',
    fait: 'C’est le plus grand félin d’Amérique. Ses taches le cachent dans les feuillages, et il nage très bien.',
    pres: 'Regarde ses taches : il y a souvent de petits points au milieu. Le léopard, lui, n’en a presque jamais.',
    menace: 'De moins en moins nombreux : on coupe sa forêt (c’est la déforestation).', cri: 'rugit', verbe: 'Le jaguar rugit d’une voix rauque, comme une scie.' },
  { id: 'toucan', nom: 'toucan', le: 'le toucan', du: 'du toucan', un: 'un toucan', milieu: 1, dr: 6.5, s: -6.2, ech: 2.6, perche: true,
    classe: 'oiseau', regime: null, mange: 'Il mange surtout des fruits.',
    signe: 'Le toucan est un oiseau noir avec un énorme bec orange.',
    fait: 'Son bec est énorme mais très léger : dedans, il est plein de petits trous, comme une éponge. Il s’en sert pour cueillir les fruits au bout des branches.',
    pres: 'Quand il a chaud, il envoie du sang dans son bec, qui laisse partir la chaleur comme un radiateur.',
    menace: null, cri: 'croasse', verbe: 'Le toucan croasse.' },
  { id: 'capucin', nom: 'singe capucin', le: 'le singe capucin', du: 'du singe capucin', un: 'un singe capucin', court: 'singe', milieu: 1, dr: 5.6, s: -2.2, ech: 2.9, tour: [1.9, 0.9], vit: .7, pas: .42,
    classe: 'mammifère', regime: 'omnivore', mange: 'Il mange de tout : des fruits, des noix, des insectes, des œufs.',
    signe: 'Le singe a une longue queue et un visage clair.',
    fait: 'Très malin : certains capucins se servent de pierres comme d’outils pour casser les noix.',
    histoire: { q: 'On lui a donné le nom de gens qui portaient un capuchon. Lesquels ?', r: ['Des moines', 'Des pirates', 'Des bergers'],
      puis: 'Les moines capucins ont une robe brune à capuchon. Les poils sombres sur la tête du singe ont fait penser à eux. En italien, un capuchon se dit « cappuccio ». Le café « cappuccino » porte aussi leur nom : il est brun, comme leur robe !' },
    pres: 'Sa queue peut s’accrocher aux branches : elle l’aide à se pencher la tête en bas pour attraper à manger.',
    menace: null, cri: 'crie', verbe: 'Le singe capucin siffle et pousse des cris aigus.' },
  { id: 'caiman', nom: 'caïman', le: 'le caïman', du: 'du caïman', un: 'un caïman', milieu: 1, dr: 8.8, s: 6.5, ech: 1.5, tour: [1.1, 0.45], vit: .35, pas: .5, bas: true,
    classe: 'reptile', regime: 'carnivore', mange: 'Il attrape des poissons et d’autres animaux au bord de l’eau.',
    signe: 'Le caïman est un cousin du crocodile, vert et couvert d’écailles.',
    fait: 'Ses yeux et ses narines sont sur le dessus de la tête : il voit et respire en restant caché sous l’eau.',
    pres: 'Quand sa gueule est fermée, ses grandes dents du bas sont cachées. Chez le crocodile, une dent du bas dépasse.',
    menace: null, cri: 'grogne', verbe: 'Le caïman grogne.' },

  { id: 'ours', nom: 'ours polaire', le: 'l’ours polaire', du: 'de l’ours polaire', un: 'un ours polaire', milieu: 2, dr: 14.5, s: 2.6, ech: 1.3, tour: [3.3, 1.6], vit: .8, pas: 1.4,
    classe: 'mammifère', regime: 'carnivore', mange: 'Il chasse surtout des phoques, depuis la glace.',
    signe: 'L’ours polaire est un très gros ours tout blanc.',
    fait: 'Une épaisse couche de graisse et une fourrure très serrée le protègent du froid. Sous ses poils, sa peau est noire.',
    histoire: { q: 'L’Arctique, où il vit, porte un nom qui vient du grec « arktos ». Que veut dire « arktos » ?', r: ['Un ours', 'De la glace', 'Le froid'],
      puis: 'Mais ce n’est pas lui ! Les Grecs parlaient de la Grande Ourse, des étoiles que l’on voit vers le nord : l’Arctique, c’est le pays sous l’Ourse. L’Antarctique est juste à l’opposé, et là-bas il n’y a aucun ours.',
      lien: ['../jeu-3d-globe/', 'Voir les deux pôles sur le globe'] },
    pres: 'Sous ses pattes, de minuscules bosses l’aident à ne pas glisser sur la glace.',
    menace: 'Menacé : le climat se réchauffe, la banquise fond, et sans glace il ne peut plus chasser les phoques.', cri: 'grogne', verbe: 'L’ours polaire grogne.' },
  { id: 'ourson', modele: 'ourson', bebe: 'ours', nom: 'ourson', le: 'l’ourson', du: 'de l’ourson', un: 'un ourson', milieu: 2, dr: 11, s: 8.4, ech: 1.5, tour: [1.8, 1.1], vit: .6, pas: .55,
    signe: 'L’ourson est le bébé de l’ours : il est tout petit à côté de sa maman.', cri: 'grogne', verbe: 'L’ourson grogne, tout doucement.' },
  { id: 'phoque', nom: 'phoque', le: 'le phoque', du: 'du phoque', un: 'un phoque', milieu: 2, dr: 7.2, s: -2, ech: 2.1, couche: true,
    classe: 'mammifère', regime: 'carnivore', mange: 'Il pêche des poissons et des crevettes sous la glace.',
    signe: 'Le phoque est gris, tout rond, sans pattes : il a des nageoires.',
    fait: 'Il vit dans l’eau mais respire de l’air : il garde des trous ouverts dans la glace pour remonter respirer.',
    histoire: { q: 'L’eau est toute noire sous la glace. À ton avis, à quoi servent ses moustaches ?', r: ['À sentir l’eau bouger', 'À se tenir chaud', 'À faire joli'],
      puis: 'Un poisson qui nage laisse derrière lui des remous. Des savants ont bandé les yeux d’un phoque commun, un cousin de celui-ci : il a suivi la trace d’un petit sous-marin. Quand on a couvert ses moustaches, il l’a perdue !' },
    pres: 'Sur la glace, il ne marche pas : il avance sur le ventre, en pliant le dos comme une chenille.',
    menace: 'Il a besoin de la banquise pour mettre son petit à l’abri : sa fonte le menace aussi.', cri: 'aboie', verbe: 'Le phoque pousse des cris qui ressemblent à des aboiements.' },
  { id: 'renard', nom: 'renard polaire', le: 'le renard polaire', du: 'du renard polaire', un: 'un renard polaire', milieu: 2, dr: 7, s: 5, ech: 2.7, tour: [2.3, 1.1], vit: .9, pas: .42,
    classe: 'mammifère', regime: 'carnivore', mange: 'Il chasse surtout de petits rongeurs, les lemmings.',
    signe: 'Le renard polaire est un petit renard tout blanc.',
    fait: 'Son pelage est blanc en hiver pour se cacher dans la neige, puis brun-gris en été quand la neige a fondu.',
    pres: 'Le dessous de ses pattes est couvert de poils : il marche sur la neige comme en chaussons.',
    menace: null, cri: 'glapit', verbe: 'Le renard polaire glapit.' },

  { id: 'dromadaire', nom: 'dromadaire', le: 'le dromadaire', du: 'du dromadaire', un: 'un dromadaire', milieu: 3, dr: 13, s: 3.6, ech: 1.15, tour: [3.3, 1.8], vit: .9, pas: 1.9,
    classe: 'mammifère', regime: 'herbivore', mange: 'Il mange des plantes sèches et épineuses.',
    signe: 'Le dromadaire a une bosse sur le dos.',
    fait: 'Sa bosse n’est pas pleine d’eau : c’est une réserve de graisse. Il peut rester plusieurs jours sans boire. Aujourd’hui, presque tous les dromadaires vivent avec des humains.',
    histoire: { q: 'Son nom vient du grec « dromas ». Que veut dire ce mot, à ton avis ?', r: ['Celui qui court', 'Celui qui a une bosse', 'Celui qui n’a pas soif'],
      puis: 'Les Grecs l’appelaient « le chameau coureur ». « Dromos », c’est la course. On retrouve ce petit mot dans « hippodrome », la piste où courent les chevaux.',
      lien: ['../jeu-origines/#hippopotame', 'Un autre nom d’animal venu du grec'] },
    pres: 'Il a deux rangées de longs cils, qui empêchent le sable d’entrer dans ses yeux.',
    menace: null, cri: 'blatère', verbe: 'Le dromadaire blatère.' },
  { id: 'fennec', nom: 'fennec', le: 'le fennec', du: 'du fennec', un: 'un fennec', milieu: 3, dr: 7, s: -1.3, ech: 3.3, tour: [2.3, 1.1], vit: .9, pas: .3,
    classe: 'mammifère', regime: 'omnivore', mange: 'Il mange des insectes, de petits animaux, des fruits et des racines.',
    signe: 'Le fennec est un petit renard du désert aux très grandes oreilles.',
    fait: 'Ses immenses oreilles laissent partir la chaleur de son corps, et entendent les insectes sous le sable.',
    histoire: { q: 'Son nom a voyagé avant d’arriver en français. De quelle langue vient « fennec » ?', r: ['De l’arabe', 'Du latin', 'De l’anglais'],
      puis: 'En arabe, on dit « fanak ». Il y a longtemps, ce mot servait aussi pour d’autres petites bêtes à belle fourrure. Le fennec vit au Sahara, où beaucoup de gens parlent arabe : son nom vient de chez lui.' },
    pres: 'Il a des poils sous les pattes : ils le protègent du sable brûlant.',
    menace: null, cri: 'glapit', verbe: 'Le fennec glapit.' },
  { id: 'vipere', nom: 'vipère à cornes', le: 'la vipère à cornes', du: 'de la vipère à cornes', un: 'une vipère à cornes', court: 'vipère', milieu: 3, dr: 6, s: 6.6, ech: 5, tour: [1.8, 0.7], vit: .25, serpent: true,
    classe: 'reptile', regime: 'carnivore', mange: 'Elle avale des lézards et de petits rongeurs.',
    signe: 'La vipère est un serpent : elle n’a pas de pattes.',
    fait: 'Elle avance de côté sur le sable brûlant et s’y enterre pour se cacher. Attention, son venin est dangereux : on ne touche jamais un serpent.',
    histoire: { q: 'Ses cornes ne sont pas en os : ce sont deux écailles dressées. À ton avis, à quoi servent-elles ?', r: ['On n’en est pas sûr', 'À se battre', 'À creuser le sable'],
      puis: 'Les savants ont une idée : les cornes cassent la forme de sa tête, et ses proies la voient moins bien. Mais ce n’est pas encore prouvé, et certaines vipères naissent sans cornes. Il reste des choses à découvrir !' },
    pres: 'Elle n’a pas de paupières : elle ne cligne jamais des yeux. Une écaille transparente les protège.',
    menace: null, cri: 'siffle', verbe: 'La vipère frotte ses écailles : cela fait comme un sifflement.' }
];
export const A = Object.fromEntries(ANIMAUX.map(a => [a.id, a]));
export const ALBUM = ANIMAUX.filter(a => !a.bebe).map(a => a.id);       // les 14 pages de l'album

const Maj = t => t.charAt(0).toUpperCase() + t.slice(1);
const estUn = (...ids) => id => ids.includes(id);

// ------------------------------------------------------------------ les étapes
// photo : toucher le bon animal dans le paysage.  bon(id) dit si c'est le bon ; lieu = le milieu où il se trouve.
// choix : une question, des réponses (une seule bonne) ; chaque mauvaise réponse a son explication.
// ordre : une chaîne alimentaire à remettre dans l'ordre.
const photo = (cible, lieu, dire, indice, apres, plus = {}) => ({ t: 'photo', bon: typeof cible === 'function' ? cible : estUn(...[].concat(cible)), montre: typeof cible === 'string' ? cible : null, lieu, dire, indice, apres, ...plus });
const choix = (lieu, dire, options, apres, plus = {}) => ({ t: 'choix', lieu, dire, options, apres, ...plus });
const ordre = (lieu, dire, chaine, apres) => ({ t: 'ordre', lieu, dire, chaine, apres });
const O = (txt, ok, pourquoi, plus = {}) => ({ txt, ok: !!ok, pourquoi, ...plus });

export const MISSIONS = {
  4: [
    { titre: 'Les animaux de la savane', etapes: [
      photo('lion', 0, 'Trouve le lion, et touche-le pour le prendre en photo !', A.lion.signe, 'Clic ! Le lion est dans ton album.'),
      photo('girafe', 0, 'Maintenant, trouve la girafe !', A.girafe.signe, 'Bravo ! La girafe est le plus haut des animaux.'),
      photo(estUn('elephant', 'elephanteau'), 0, 'Et l’éléphant, où est-il ?', A.elephant.signe, 'Oui ! L’éléphant attrape tout avec sa trompe.', { montre: 'elephant' })
    ] },
    { titre: 'Qui fait ce cri ?', etapes: [
      photo('lion', 0, 'Écoute bien… Qui rugit comme ça ?', 'Cherche un gros chat avec une crinière.', 'Oui ! Le lion rugit.', { cri: 'lion', sansImage: true }),
      photo(estUn('elephant', 'elephanteau'), 0, 'Écoute… Qui fait ce bruit de trompette ?', 'Cherche celui qui souffle dans sa trompe !', 'Oui ! L’éléphant barrit.', { cri: 'elephant', sansImage: true }),
      photo('capucin', 1, 'Écoute… Dans la jungle, qui pousse ces petits cris aigus ?', 'Cherche celui qui a un visage clair et de petites mains.', 'Oui ! C’est le singe.', { cri: 'capucin', sansImage: true })
    ] },
    { titre: 'Petit et grand', etapes: [
      photo('girafe', 0, 'Qui est le plus haut dans la savane ? Touche-le !', 'Regarde qui dépasse tous les autres, avec son long cou.', 'Oui ! La girafe est la plus haute.', { sansImage: true }),
      photo('ours', 2, 'Sur la banquise, qui est le plus gros ? Touche-le !', 'Le plus gros est tout blanc, et bien plus grand que le renard.', 'Oui ! L’ours polaire est énorme.', { sansImage: true }),
      choix(3, 'Qui est le plus petit : le dromadaire ou le fennec ?', [
        O('', 0, 'Le dromadaire est très grand : plus haut qu’un adulte !', { animal: 'dromadaire' }),
        O('', 1, '', { animal: 'fennec' })
      ], 'Oui ! Le fennec est tout petit : plus petit qu’un chat.')
    ] },
    { titre: 'Le bébé et sa maman', etapes: [
      photo('elephanteau', 0, 'Trouve le bébé éléphant !', 'Le bébé est le plus petit des deux éléphants.', 'Oui ! Le bébé éléphant s’appelle l’éléphanteau.', { sansImage: true, non: { elephant: 'Ça, c’est la maman : elle est très grande. Le bébé est plus petit.' } }),
      photo('ours', 2, 'L’ourson cherche sa maman. Où est-elle ?', 'La maman est la plus grande des deux ours blancs.', 'Oui ! Voilà la maman ourse.', { sansImage: true, non: { ourson: 'Ça, c’est le bébé, l’ourson. Sa maman est plus grande.' } }),
      choix(0, 'Qui est la maman de ce bébé : la girafe, l’éléphant ou le zèbre ?', [
        O('', 0, 'La girafe a un long cou et des taches. Le bébé est gris, avec une trompe.', { animal: 'girafe' }),
        O('', 1, '', { animal: 'elephant' }),
        O('', 0, 'Le zèbre a des rayures. Le bébé est gris, avec une trompe.', { animal: 'zebre' })
      ], 'Oui ! La maman de l’éléphanteau s’appelle l’éléphante.', { image: 'elephanteau' })
    ] },
    { titre: 'Chaud ou froid ?', etapes: [
      choix(0, 'Le lion vit-il dans le chaud ou dans le froid ?', [O('chaud', 1, '', { icone: 'chaud' }), O('froid', 0, 'Regarde autour du lion : pas de neige, un grand soleil. Il vit dans le chaud.', { icone: 'froid' })], 'Oui ! Dans la savane, il fait chaud.', { vedette: 'lion' }),
      choix(2, 'L’ours polaire vit-il dans le chaud ou dans le froid ?', [O('chaud', 0, 'Regarde : de la glace et de la neige partout ! L’ours polaire vit dans le froid.', { icone: 'chaud' }), O('froid', 1, '', { icone: 'froid' })], 'Oui ! Sur la banquise, il fait très froid.', { vedette: 'ours' }),
      choix(2, 'Et le phoque : le chaud ou le froid ?', [O('chaud', 0, 'Le phoque nage sous la glace : il vit dans le froid.', { icone: 'chaud' }), O('froid', 1, '', { icone: 'froid' })], 'Oui ! Le phoque vit dans l’eau glacée.', { vedette: 'phoque' }),
      choix(3, 'Le dromadaire vit-il dans le chaud ou dans le froid ?', [O('chaud', 1, '', { icone: 'chaud' }), O('froid', 0, 'Regarde : du sable et un soleil brûlant. Le dromadaire vit dans le chaud.', { icone: 'froid' })], 'Oui ! Dans le désert, il fait très chaud.', { vedette: 'dromadaire' })
    ] },
    { titre: 'Les animaux de la jungle', etapes: [
      photo('toucan', 1, 'En route pour la jungle ! Trouve le toucan.', A.toucan.signe, 'Clic ! Quel bec, ce toucan !'),
      photo('jaguar', 1, 'Trouve le jaguar !', A.jaguar.signe, 'Bravo ! Le jaguar a des taches partout.'),
      photo('caiman', 1, 'Trouve le caïman !', A.caiman.signe, 'Oui ! Le caïman aime l’eau.'),
      photo('capucin', 1, 'Et le singe ?', A.capucin.signe, 'Bravo ! Le singe est très malin.')
    ] },
    { titre: 'La glace et le sable', etapes: [
      photo('ours', 2, 'En route pour la banquise ! Trouve l’ours polaire.', A.ours.signe, 'Bravo ! Ici, c’est le pôle Nord. Pas de manchots : ils vivent tout au sud !', { non: { ourson: 'Ça, c’est son bébé, l’ourson. L’ours polaire est le plus grand.' } }),
      photo('phoque', 2, 'Trouve le phoque !', A.phoque.signe, 'Clic ! Le phoque a des nageoires pour nager.'),
      photo('renard', 2, 'Et le petit renard tout blanc ?', A.renard.signe, 'Oui ! Le renard polaire se cache dans la neige.'),
      photo('dromadaire', 3, 'En route pour le désert ! Trouve le dromadaire.', A.dromadaire.signe, 'Oui ! Le dromadaire a une seule bosse.'),
      photo('fennec', 3, 'Trouve le fennec !', A.fennec.signe, 'Bravo ! Quelles grandes oreilles !')
    ] },
    { titre: 'Les devinettes', etapes: [
      photo('girafe', 0, 'Qui a un très, très long cou ?', 'Regarde qui dépasse tous les autres, dans la savane.', 'Oui ! C’est la girafe.', { sansImage: true }),
      photo('zebre', 0, 'Qui a des rayures noires et blanches ?', 'Cherche un animal qui ressemble à un petit cheval, dans la savane.', 'Oui ! C’est le zèbre.', { sansImage: true }),
      photo(estUn('elephant', 'elephanteau'), 0, 'Qui a une trompe ?', 'Cherche un animal tout gris, avec de très grandes oreilles.', 'Oui ! C’est l’éléphant.', { sansImage: true }),
      photo('dromadaire', 3, 'Qui a une bosse sur le dos ?', 'Cherche le plus grand animal du désert.', 'Oui ! C’est le dromadaire.', { sansImage: true }),
      photo('vipere', 3, 'Qui n’a pas de pattes et glisse sur le sable ?', 'Cherche un animal qui rampe tout près de la piste, dans le désert.', 'Oui ! C’est la vipère, un serpent. Un serpent, on ne le touche jamais !', { sansImage: true })
    ] }
  ],

  7: [
    { titre: 'Chacun son milieu', etapes: [
      choix(null, 'Où vit le fennec, ce petit renard aux immenses oreilles ?', [
        O('Dans la savane', 0, 'La savane est chaude aussi, mais couverte d’herbes. Le fennec, couleur de sable, vit là où il ne pleut presque jamais.'),
        O('Dans la jungle', 0, 'Dans la jungle il pleut presque tous les jours. Le fennec vit là où il ne pleut presque jamais.'),
        O('Sur la banquise', 0, 'Sur la banquise vit un autre renard, tout blanc : le renard polaire. Le fennec, lui, craint le froid.'),
        O('Dans le désert', 1)
      ], 'Oui : le fennec vit dans le désert du Sahara, en Afrique. Allons le voir !', { puis: 3 }),
      choix(null, 'Où vit le jaguar ?', [
        O('Dans la savane d’Afrique', 0, 'Les grands félins de la savane d’Afrique sont le lion, le léopard et le guépard. Le jaguar vit sur un autre continent : l’Amérique.'),
        O('Dans la forêt d’Amazonie', 1),
        O('Dans le désert du Sahara', 0, 'Le jaguar a besoin d’eau et d’arbres pour se cacher : il n’y en a presque pas dans le désert.')
      ], 'Oui : le jaguar vit dans la grande forêt d’Amérique du Sud.', { puis: 1 }),
      choix(2, 'Lequel de ces animaux ne vit PAS en Arctique, près du pôle Nord ?', [
        O('L’ours polaire', 0, 'L’ours polaire vit bien en Arctique : regarde, il est devant toi.'),
        O('Le manchot empereur', 1),
        O('Le renard polaire', 0, 'Le renard polaire vit bien en Arctique : regarde, il est devant toi.'),
        O('Le phoque annelé', 0, 'Le phoque annelé vit bien en Arctique : c’est même le repas préféré de l’ours polaire.')
      ], 'Bravo ! Les manchots vivent au sud de la Terre, et le manchot empereur en Antarctique, au pôle Sud. L’ours polaire vit au nord : ils ne se rencontrent jamais.'),
      photo(id => A[id].milieu === 0, null, 'Photographie un animal qui vit dans la savane.', 'La savane, c’est la grande plaine d’herbes jaunes, avec les acacias.', 'Bien vu ! La savane est une grande plaine d’herbes, en Afrique.', { non: id => `${Maj(A[id].le)} vit ${MILIEUX[A[id].milieu].dans}, pas dans la savane.` })
    ] },
    { titre: 'Bien équipés pour vivre là', etapes: [
      photo('dromadaire', null, 'Je peux rester plusieurs jours sans boire, et je porte une bosse. Trouve-moi et photographie-moi.', 'Cherche dans le milieu le plus sec.', 'C’est le dromadaire ! Il n’a qu’une bosse ; le chameau en a deux.', { sansImage: true }),
      choix(3, 'Que contient la bosse du dromadaire ?', [
        O('De l’eau', 0, 'Beaucoup de gens le croient, mais non : il n’y a pas de poche d’eau dans la bosse.'),
        O('De la graisse', 1),
        O('De l’air', 0, 'Non : la bosse est lourde et ferme, elle n’est pas gonflée d’air.')
      ], 'Oui ! La bosse est une réserve de graisse : de l’énergie pour les jours sans repas. Et quand il trouve de l’eau, le dromadaire peut en boire 100 litres d’un coup.'),
      choix(2, 'Qu’est-ce qui protège l’ours polaire du froid ?', [
        O('Il court sans arrêt pour se réchauffer', 0, 'Courir tout le temps l’épuiserait. Il marche lentement et garde sa chaleur autrement.'),
        O('Une épaisse couche de graisse et une fourrure très serrée', 1),
        O('Il dort tout l’hiver sous la glace', 0, 'Non : l’ours polaire chasse sur la banquise en plein hiver.')
      ], 'Oui ! Sa graisse fait jusqu’à 10 centimètres d’épaisseur, sous une fourrure très dense.', { vedette: 'ours' }),
      choix(0, 'À quoi le long cou de la girafe lui sert-il surtout ?', [
        O('À atteindre les feuilles tout en haut des arbres', 1),
        O('À boire sans se baisser', 0, 'Au contraire ! Pour boire, la girafe doit écarter les pattes avant et se pencher très bas.'),
        O('À nager la tête hors de l’eau', 0, 'La girafe ne va presque jamais dans l’eau.')
      ], 'Oui ! Elle mange là où les autres herbivores n’arrivent pas. Et pourtant, son cou n’a que 7 os, comme le tien.', { vedette: 'girafe' }),
      photo('fennec', null, 'Mes immenses oreilles laissent partir la chaleur de mon corps. Photographie-moi.', 'Cherche un petit renard couleur de sable, dans le désert.', 'C’est le fennec ! Ses oreilles lui servent aussi à entendre les insectes sous le sable.', { sansImage: true })
    ] },
    { titre: 'Qui mange quoi ?', etapes: [
      choix(0, 'Le zèbre broute de l’herbe toute la journée. Il est…', [
        O('herbivore', 1), O('carnivore', 0, 'Un carnivore mange d’autres animaux. Le zèbre ne mange que de l’herbe.'), O('omnivore', 0, 'Un omnivore mange des plantes ET des animaux. Le zèbre ne mange que de l’herbe.')
      ], 'Oui : un herbivore ne mange que des plantes.', { vedette: 'zebre' }),
      choix(0, 'Le lion chasse des zèbres et des antilopes. Il est…', [
        O('herbivore', 0, 'Un herbivore mange des plantes. Le lion mange de la viande.'), O('carnivore', 1), O('omnivore', 0, 'Un omnivore mange aussi des plantes. Le lion ne mange presque que de la viande.')
      ], 'Oui : un carnivore mange d’autres animaux.', { vedette: 'lion' }),
      choix(1, 'Le singe capucin mange des fruits, des noix, des insectes et des œufs. Il est…', [
        O('herbivore', 0, 'Il mange des fruits, mais aussi des insectes et des œufs : pas seulement des plantes.'), O('carnivore', 0, 'Il mange des insectes, mais aussi des fruits et des noix : pas seulement des animaux.'), O('omnivore', 1)
      ], 'Oui : un omnivore mange des plantes ET des animaux. Comme toi !', { vedette: 'capucin' }),
      photo(id => A[id].milieu === 1 && A[id].regime === 'carnivore', null, 'Photographie un carnivore de la jungle.', 'Dans la jungle, deux animaux ne mangent que de la viande ou du poisson : l’un a des taches, l’autre des écailles.', 'Bien vu ! Le jaguar et le caïman sont les deux grands chasseurs de cette forêt.',
        { non: id => A[id].milieu !== 1 ? `${Maj(A[id].le)} ne vit pas dans la jungle.` : id === 'toucan' ? 'Le toucan mange surtout des fruits.' : 'Le singe capucin est omnivore : il mange de tout.' }),
      photo(id => A[id].regime === 'herbivore' || A[id].bebe === 'elephant', null, 'Photographie un herbivore, dans le milieu que tu veux.', 'Cherche un animal qui ne mange que de l’herbe ou des feuilles.', 'Oui ! Le zèbre, la girafe, l’éléphant et le dromadaire ne mangent que des plantes.',
        { non: id => `${Maj(A[id].le)} n’est pas herbivore. ${A[A[id].bebe || id].mange || ''}` })
    ] },
    { titre: 'La chaîne alimentaire', etapes: [
      ordre(0, 'Remets cette chaîne alimentaire dans l’ordre. La flèche veut dire « est mangé par ».', ['l’herbe', 'le zèbre', 'le lion'],
        'Oui ! L’herbe pousse grâce au soleil, le zèbre mange l’herbe, le lion mange le zèbre.'),
      ordre(2, 'Et sur la banquise ? Qui est mangé par qui ?', ['le plancton', 'la morue polaire', 'le phoque', 'l’ours polaire'],
        'Oui ! Le plancton, ce sont de minuscules algues et bêtes qui flottent dans l’eau. La morue polaire, un poisson, l’avale ; le phoque pêche la morue ; l’ours polaire chasse le phoque.'),
      ordre(1, 'Dans la forêt d’Amazonie, une chaîne surprenante…', ['les fruits', 'le poisson', 'le caïman', 'le jaguar'],
        'Oui ! En Amazonie, des poissons mangent les fruits tombés dans la rivière. Et le jaguar est si fort qu’il chasse même les caïmans.'),
      ordre(3, 'Et dans le désert ?', ['les plantes', 'le criquet', 'le fennec'],
        'Oui ! Une chaîne alimentaire commence presque toujours par des plantes ou des algues : elles grandissent avec la lumière du soleil, sans manger personne.')
    ] },
    { titre: 'Poils, plumes ou écailles ?', etapes: [
      choix(1, 'Le toucan a des plumes, un bec, et il pond des œufs. C’est…', [
        O('un mammifère', 0, 'Un mammifère a des poils et allaite ses petits. Le toucan a des plumes.'), O('un oiseau', 1), O('un reptile', 0, 'Un reptile a la peau couverte d’écailles. Le toucan a des plumes.')
      ], 'Oui ! Des plumes et un bec : c’est un oiseau.', { vedette: 'toucan' }),
      choix(1, 'Le caïman a la peau couverte d’écailles et pond des œufs. C’est…', [
        O('un mammifère', 0, 'Un mammifère a des poils et allaite ses petits. Le caïman a des écailles.'), O('un oiseau', 0, 'Un oiseau a des plumes. Le caïman a des écailles.'), O('un reptile', 1)
      ], 'Oui ! Les crocodiles, les serpents, les lézards et les tortues sont des reptiles.', { vedette: 'caiman' }),
      choix(2, 'Le phoque vit dans l’eau, il a des nageoires… mais aussi des poils, et la maman allaite son petit. C’est…', [
        O('un poisson', 0, 'Il nage, mais il respire de l’air avec des poumons et il allaite son petit : ce n’est pas un poisson.'), O('un mammifère', 1), O('un reptile', 0, 'Un reptile a des écailles. Le phoque a des poils.')
      ], 'Oui ! Des poils et du lait pour les petits : c’est un mammifère, comme toi.', { vedette: 'phoque' }),
      photo('vipere', null, 'Photographie un reptile du désert.', 'Un reptile a des écailles. Dans le désert, cherche un animal sans pattes, tout près de la piste.', 'C’est la vipère à cornes : un serpent, donc un reptile.',
        { non: id => A[id].classe === 'reptile' ? 'Le caïman est bien un reptile, mais il vit dans la jungle.' : `${Maj(A[id].le)} a des ${A[id].classe === 'oiseau' ? 'plumes : c’est un oiseau' : 'poils : c’est un mammifère'}.` }),
      photo(id => A[A[id].bebe || id].classe === 'mammifère' && A[id].milieu === 2, null, 'Photographie un mammifère de la banquise.', 'Sur la banquise, tous les animaux que tu vois ont des poils.', 'Oui ! L’ours, le renard polaire et le phoque sont tous des mammifères.',
        { non: id => `${Maj(A[id].le)} ne vit pas sur la banquise.` })
    ] },
    { titre: 'Sur la piste des empreintes', etapes: [
      photo('zebre', null, 'À qui est cette empreinte ? Trouve l’animal et photographie-le.', 'Cherche un cousin du cheval : il marche sur un seul sabot, tout rond.', 'Oui ! Le zèbre, comme le cheval, marche sur un seul doigt par patte : son sabot.', { empreinte: 'sabot', sansImage: true }),
      photo('lion', null, 'Et celle-ci ? Un gros coussinet, quatre doigts, pas de griffes…', 'Cherche un félin de la savane : il rentre ses griffes en marchant, comme un chat.', 'Oui ! Le lion rentre ses griffes pour marcher : elles ne marquent pas le sol.', { empreinte: 'felin', sansImage: true, non: { jaguar: 'Bien vu, c’est un félin ! Mais cette empreinte a été trouvée dans la savane.' } }),
      photo('ours', null, 'Une empreinte très large dans la neige : cinq doigts, cinq griffes…', 'L’empreinte est dans la neige : cherche le plus gros animal de la banquise.', 'Oui ! Les pattes de l’ours polaire sont larges comme des raquettes : il ne s’enfonce pas dans la neige.', { empreinte: 'ours', sansImage: true, non: { ourson: 'Presque ! L’ourson a la même empreinte, mais bien plus petite. Celle-ci est très large.' } }),
      photo('dromadaire', null, 'Et celle-ci, dans le sable ? Deux gros doigts posés sur un large coussin…', 'Cherche dans le désert : ce large coussin empêche l’animal de s’enfoncer dans le sable.', 'Oui ! Le pied du dromadaire s’étale sur le sable, comme une raquette.', { empreinte: 'coussin', sansImage: true }),
      photo('toucan', null, 'Une petite dernière : deux doigts vers l’avant, deux vers l’arrière.', 'Cherche un oiseau qui s’agrippe aux branches, dans la jungle.', 'Oui ! Avec deux doigts devant et deux derrière, le toucan serre fort sa branche.', { empreinte: 'oiseau', sansImage: true })
    ] },
    { titre: 'Les animaux menacés', etapes: [
      choix(2, 'L’ours polaire est menacé. Pourquoi ?', [
        O('Il a trop froid', 0, 'Non : sa graisse et sa fourrure le protègent très bien du froid.'),
        O('La banquise fond parce que le climat se réchauffe', 1),
        O('Les manchots mangent ses poissons', 0, 'Impossible : les manchots vivent au sud de la Terre, très loin de l’ours polaire.')
      ], 'Oui. L’ours chasse les phoques depuis la glace. Quand la banquise fond, il ne peut plus chasser.', { vedette: 'ours' }),
      choix(0, 'Pourquoi des braconniers tuent-ils des éléphants ?', [
        O('Pour l’ivoire de leurs défenses', 1),
        O('Pour leurs grandes oreilles', 0, 'Non : ce sont leurs défenses que les braconniers veulent.'),
        O('Parce qu’ils sont dangereux', 0, 'Non : ils les tuent pour vendre quelque chose de précieux.')
      ], 'Oui. Vendre de l’ivoire est interdit presque partout, mais le braconnage continue. Les éléphants manquent aussi de place pour vivre.', { vedette: 'elephant' }),
      choix(1, 'Le jaguar est de moins en moins nombreux. Pourquoi ?', [
        O('Il ne trouve plus d’eau', 0, 'L’eau ne manque pas en Amazonie : il y pleut presque tous les jours.'),
        O('On coupe sa forêt', 1),
        O('Il fait trop chaud pour lui', 0, 'Non : le jaguar a toujours vécu dans cette forêt chaude.')
      ], 'Oui. On coupe la forêt pour faire des champs et des élevages : c’est la déforestation. Le jaguar perd sa maison.', { vedette: 'jaguar' }),
      photo(estUn('elephant', 'elephanteau'), null, 'Photographie le plus gros animal terrestre, menacé par le braconnage.', 'Cherche dans la savane un géant qui porte deux défenses en ivoire.', 'C’est l’éléphant d’Afrique. Des gardes le protègent dans de grands parcs.'),
      choix(null, 'Comment aider les animaux menacés ?', [
        O('Protéger les endroits où ils vivent', 1),
        O('Les garder tous à la maison', 0, 'Un animal sauvage a besoin de son milieu, de beaucoup d’espace et des siens.'),
        O('Ne plus jamais parler d’eux', 0, 'Au contraire : mieux on les connaît, mieux on les protège.')
      ], 'Oui ! Protéger la savane, la forêt et la banquise, c’est protéger tous ceux qui y vivent.')
    ] },
    { titre: 'Le grand reportage', etapes: [
      photo('toucan', null, 'Je suis un oiseau. Mon bec est énorme, mais très léger : il est presque creux.', 'Cherche dans la jungle, sur une branche.', 'Le toucan ! Son bec lui sert à cueillir les fruits au bout des branches.', { sansImage: true }),
      photo('vipere', null, 'Je suis un reptile. J’avance de côté sur le sable brûlant.', 'Cherche dans le désert, tout près de la piste.', 'La vipère à cornes ! En avançant de côté, son corps touche à peine le sable brûlant.', { sansImage: true }),
      photo('renard', null, 'Mon pelage est blanc l’hiver et brun-gris l’été.', 'Cherche un petit animal sur la banquise.', 'Le renard polaire ! Il change de pelage pour rester caché toute l’année.', { sansImage: true }),
      photo('zebre', null, 'Mes rayures sont uniques, comme tes empreintes de doigts.', 'Cherche un cousin du cheval, dans la savane.', 'Le zèbre ! Il n’existe pas deux zèbres avec les mêmes rayures.', { sansImage: true }),
      photo('caiman', null, 'Mes yeux et mes narines sont sur le dessus de ma tête : je vois et je respire en restant sous l’eau.', 'Cherche un reptile au bord de l’eau, dans la jungle.', 'Le caïman ! Seul le dessus de sa tête dépasse de l’eau.', { sansImage: true }),
      photo(estUn('elephant', 'elephanteau'), null, 'Je suis le plus gros animal qui marche sur la terre.', 'Cherche dans la savane : il attrape l’herbe et l’eau avec sa trompe.', 'L’éléphant d’Afrique ! Un grand mâle peut peser 6 tonnes, autant que quatre voitures.', { sansImage: true })
    ] }
  ]
};
