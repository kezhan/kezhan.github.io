// Le moulin à mots : les mots, leurs syllabes, leurs sons, et la fabrique des questions.
// Lu par le jeu (jeu.js) et par le script de contrôle (node verifier.js), qui rejoue des milliers de séries
// pour prouver que chaque question a bien une seule bonne réponse.
(function (racine) {
  'use strict';

  /* ---------- Les mots illustrés ----------
   * m : le mot ; g : genre (m ou f) ; s : syllabes écrites (comme au CP, le e muet compte) ;
   * o : nombre de syllabes qu'on entend, s'il diffère ; so : ces syllabes-là, à dire à voix haute ;
   * a : le son du début (vide si le mot commence par une voyelle) ; v : les voyelles qu'on entend, dans l'ordre ;
   * r : la rime, si ce n'est pas simplement la dernière voyelle ('?' : on ne s'en sert pas pour rimer) ;
   * L : faux si la première lettre ne « fait » pas le son du début ; flou : sons qu'on entend à moitié ;
   * grand : mot réservé aux 7 ans (on ne joue pas avec ses sons à 4 ans). */
  var MOTS = {
    chat:      { m: 'chat', g: 'm', s: ['chat'], a: 'ch', v: ['a'] },
    lit:       { m: 'lit', g: 'm', s: ['lit'], a: 'l', v: ['i'] },
    pain:      { m: 'pain', g: 'm', s: ['pain'], a: 'p', v: ['in'] },
    nez:       { m: 'nez', g: 'm', s: ['nez'], a: 'n', v: ['é'] },
    roi:       { m: 'roi', g: 'm', s: ['roi'], a: 'r', v: ['oi'], flou: ['a'] },
    loup:      { m: 'loup', g: 'm', s: ['loup'], a: 'l', v: ['ou'] },
    main:      { m: 'main', g: 'f', s: ['main'], a: 'm', v: ['in'] },
    dent:      { m: 'dent', g: 'f', s: ['dent'], a: 'd', v: ['an'] },
    cle:       { m: 'clé', g: 'f', s: ['clé'], a: 'k', v: ['é'] },
    de:        { m: 'dé', g: 'm', s: ['dé'], a: 'd', v: ['é'] },
    noix:      { m: 'noix', g: 'f', s: ['noix'], a: 'n', v: ['oi'], flou: ['a'] },
    chou:      { m: 'chou', g: 'm', s: ['chou'], a: 'ch', v: ['ou'] },
    rat:       { m: 'rat', g: 'm', s: ['rat'], a: 'r', v: ['a'] },
    feu:       { m: 'feu', g: 'm', s: ['feu'], a: 'f', v: ['eu'] },
    gant:      { m: 'gant', g: 'm', s: ['gant'], a: 'g', v: ['an'] },

    bateau:    { m: 'bateau', g: 'm', s: ['ba', 'teau'], a: 'b', v: ['a', 'o'] },
    lapin:     { m: 'lapin', g: 'm', s: ['la', 'pin'], a: 'l', v: ['a', 'in'] },
    mouton:    { m: 'mouton', g: 'm', s: ['mou', 'ton'], a: 'm', v: ['ou', 'on'] },
    chapeau:   { m: 'chapeau', g: 'm', s: ['cha', 'peau'], a: 'ch', v: ['a', 'o'] },
    ballon:    { m: 'ballon', g: 'm', s: ['bal', 'lon'], a: 'b', v: ['a', 'on'] },
    gateau:    { m: 'gâteau', g: 'm', s: ['gâ', 'teau'], a: 'g', v: ['a', 'o'] },
    souris:    { m: 'souris', g: 'f', s: ['sou', 'ris'], a: 's', v: ['ou', 'i'] },
    velo:      { m: 'vélo', g: 'm', s: ['vé', 'lo'], a: 'v', v: ['é', 'o'] },
    maison:    { m: 'maison', g: 'f', s: ['mai', 'son'], a: 'm', v: ['è', 'on'] },
    bonbon:    { m: 'bonbon', g: 'm', s: ['bon', 'bon'], a: 'b', v: ['on', 'on'] },
    canard:    { m: 'canard', g: 'm', s: ['ca', 'nard'], a: 'k', v: ['a', 'a'], r: 'ar' },
    poisson:   { m: 'poisson', g: 'm', s: ['pois', 'son'], a: 'p', v: ['oi', 'on'], flou: ['a'] },
    chateau:   { m: 'château', g: 'm', s: ['châ', 'teau'], a: 'ch', v: ['a', 'o'] },
    robot:     { m: 'robot', g: 'm', s: ['ro', 'bot'], a: 'r', v: ['o', 'o'] },
    sapin:     { m: 'sapin', g: 'm', s: ['sa', 'pin'], a: 's', v: ['a', 'in'] },
    hibou:     { m: 'hibou', g: 'm', s: ['hi', 'bou'], a: '', v: ['i', 'ou'] },
    fourmi:    { m: 'fourmi', g: 'f', s: ['four', 'mi'], a: 'f', v: ['ou', 'i'] },
    tapis:     { m: 'tapis', g: 'm', s: ['ta', 'pis'], a: 't', v: ['a', 'i'] },
    balai:     { m: 'balai', g: 'm', s: ['ba', 'lai'], a: 'b', v: ['a', 'è'] },
    cadeau:    { m: 'cadeau', g: 'm', s: ['ca', 'deau'], a: 'k', v: ['a', 'o'] },
    marteau:   { m: 'marteau', g: 'm', s: ['mar', 'teau'], a: 'm', v: ['a', 'o'] },
    bougie:    { m: 'bougie', g: 'f', s: ['bou', 'gie'], a: 'b', v: ['ou', 'i'] },
    moulin:    { m: 'moulin', g: 'm', s: ['mou', 'lin'], a: 'm', v: ['ou', 'in'] },
    radis:     { m: 'radis', g: 'm', s: ['ra', 'dis'], a: 'r', v: ['a', 'i'] },
    panier:    { m: 'panier', g: 'm', s: ['pa', 'nier'], a: 'p', v: ['a', 'é'], flou: ['i'] },
    citron:    { m: 'citron', g: 'm', s: ['ci', 'tron'], a: 's', v: ['i', 'on'], L: false },

    domino:    { m: 'domino', g: 'm', s: ['do', 'mi', 'no'], a: 'd', v: ['o', 'i', 'o'] },
    pantalon:  { m: 'pantalon', g: 'm', s: ['pan', 'ta', 'lon'], a: 'p', v: ['an', 'a', 'on'] },
    elephant:  { m: 'éléphant', g: 'm', s: ['é', 'lé', 'phant'], a: '', v: ['é', 'é', 'an'] },
    champignon: { m: 'champignon', g: 'm', s: ['cham', 'pi', 'gnon'], a: 'ch', v: ['an', 'i', 'on'] },
    papillon:  { m: 'papillon', g: 'm', s: ['pa', 'pil', 'lon'], a: 'p', v: ['a', 'i', 'on'] },
    chocolat:  { m: 'chocolat', g: 'm', s: ['cho', 'co', 'lat'], a: 'ch', v: ['o', 'o', 'a'] },
    perroquet: { m: 'perroquet', g: 'm', s: ['per', 'ro', 'quet'], a: 'p', v: ['è', 'o', 'è'] },
    toboggan:  { m: 'toboggan', g: 'm', s: ['to', 'bog', 'gan'], a: 't', v: ['o', 'o', 'an'] },
    escargot:  { m: 'escargot', g: 'm', s: ['es', 'car', 'got'], a: '', v: ['è', 'a', 'o'] },
    parapluie: { m: 'parapluie', g: 'm', s: ['pa', 'ra', 'pluie'], a: 'p', v: ['a', 'a', 'i'] },
    ananas:    { m: 'ananas', g: 'm', s: ['a', 'na', 'nas'], a: '', v: ['a', 'a', 'a'], r: '?', L: true },
    ordinateur: { m: 'ordinateur', g: 'm', s: ['or', 'di', 'na', 'teur'], a: '', v: ['o', 'i', 'a', 'eu'], r: 'eur', L: true },
    helicoptere: { m: 'hélicoptère', g: 'm', s: ['hé', 'li', 'cop', 'tè', 're'], o: 4, so: ['hé', 'li', 'cop', 'tère'], a: '', v: ['é', 'i', 'o', 'è'], r: 'ère', muet: true },

    tortue:    { m: 'tortue', g: 'f', s: ['tor', 'tue'], grand: true },
    girafe:    { m: 'girafe', g: 'f', s: ['gi', 'ra', 'fe'], grand: true },
    banane:    { m: 'banane', g: 'f', s: ['ba', 'na', 'ne'], grand: true },
    tomate:    { m: 'tomate', g: 'f', s: ['to', 'ma', 'te'], grand: true },
    etoile:    { m: 'étoile', g: 'f', s: ['é', 'toi', 'le'], grand: true },
    nuage:     { m: 'nuage', g: 'm', s: ['nu', 'a', 'ge'], grand: true },
    montagne:  { m: 'montagne', g: 'f', s: ['mon', 'ta', 'gne'], grand: true },
    baleine:   { m: 'baleine', g: 'f', s: ['ba', 'lei', 'ne'], grand: true },
    lune:      { m: 'lune', g: 'f', s: ['lu', 'ne'], grand: true },
    fleur:     { m: 'fleur', g: 'f', s: ['fleur'], grand: true },
    fromage:   { m: 'fromage', g: 'm', s: ['fro', 'ma', 'ge'], grand: true },
    carotte:   { m: 'carotte', g: 'f', s: ['ca', 'rot', 'te'], grand: true },
    guitare:   { m: 'guitare', g: 'f', s: ['gui', 'ta', 're'], grand: true },
    fusee:     { m: 'fusée', g: 'f', s: ['fu', 'sée'], grand: true }
  };

  // Comment dire une syllabe toute seule : la voix de l'appareil lit ce texte-là à la place.
  var DIT = {
    teau: 'to', peau: 'po', deau: 'do', bot: 'bo', got: 'go', lat: 'la', lo: 'lo', ris: 'ri', pis: 'pi', dis: 'di', gie: 'ji', mi: 'mi',
    lai: 'lè', mai: 'mè', quet: 'kè', nier: 'nié', nard: 'nar', phant: 'fan', gnon: 'gnon', pil: 'pi', bal: 'ba', bog: 'bo', gan: 'gan',
    'gâ': 'ga', 'châ': 'cha', hi: 'i', ci: 'si', cham: 'chan', pois: 'poi', per: 'pèr', es: 'èss', nas: 'na', 'hé': 'é', cop: 'cop',
    'tère': 'tère', teur: 'teur', son: 'son', co: 'ko', ca: 'ka', car: 'car', four: 'four', mar: 'mar', or: 'or'
  };

  // Sons voisins : on ne les met pas face à face (sauf au dernier niveau, exprès, pour le début des mots).
  var DEBUTS_PROCHES = { p: 'b', b: 'p', t: 'd', d: 't', k: 'g', g: 'k', f: 'v', v: 'f', s: 'ch', ch: 's', m: 'n', n: 'm' };
  var RIMES_PROCHES = { 'é': ['è', 'ère'], 'è': ['é', 'ère'], 'ère': ['é', 'è'], a: ['ar', 'oi'], ar: ['a'], oi: ['a'], eu: ['eur'], eur: ['eu'], i: ['ui'], ui: ['i'] };
  var SONS = {   // la chasse au son : ce que la voix dit, et les sons trop voisins qu'on écarte des pièges
    a: { dit: 'a', proches: ['oi', 'an'] }, i: { dit: 'i', proches: ['in'] }, o: { dit: 'o', proches: ['on'] },
    ou: { dit: 'ou', proches: ['oi'] }, on: { dit: 'on', proches: ['an', 'o'] }
  };
  var LETTRES_PROCHES = { B: 'DP', D: 'BT', P: 'B', M: 'N', N: 'M', F: 'V', V: 'F', C: 'G', G: 'C', T: 'D' };

  /* ---------- 7 ans : le son caché ---------- [mot, graphème, rang de ce graphème dans le mot (0 : le premier)] */
  var SONS_CACHES = {
    1: [['loup', 'ou'], ['mouton', 'ou'], ['chou', 'ou'], ['souris', 'ou'], ['hibou', 'ou'], ['fourmi', 'ou'], ['bougie', 'ou'], ['moulin', 'ou'],
      ['ballon', 'on'], ['bonbon', 'on', 1], ['citron', 'on'], ['pantalon', 'on'], ['papillon', 'on'], ['mouton', 'on'], ['maison', 'on'], ['montagne', 'on'],
      ['roi', 'oi'], ['noix', 'oi'], ['poisson', 'oi'], ['etoile', 'oi'],
      ['gant', 'an'], ['pantalon', 'an'], ['elephant', 'an'], ['toboggan', 'an'],
      ['lapin', 'in'], ['sapin', 'in'], ['moulin', 'in'],
      ['chat', 'ch'], ['chou', 'ch'], ['chapeau', 'ch'], ['chateau', 'ch'], ['chocolat', 'ch']],
    2: [['bateau', 'eau'], ['chapeau', 'eau'], ['gateau', 'eau'], ['chateau', 'eau'], ['cadeau', 'eau'], ['marteau', 'eau'],
      ['maison', 'ai'], ['balai', 'ai'], ['pain', 'ain'], ['main', 'ain'], ['dent', 'en'], ['baleine', 'ei'],
      ['feu', 'eu'], ['fleur', 'eu'], ['ordinateur', 'eu'],
      ['champignon', 'gn'], ['montagne', 'gn'], ['elephant', 'ph'], ['perroquet', 'qu'], ['guitare', 'gu'], ['champignon', 'am'], ['champignon', 'ch']]
  };
  // Les graphèmes proposés comme pièges, par sorte ; ceux d'une même ligne de PAREILS se prononcent pareil : jamais ensemble.
  var GRAPHEMES = { voyelles1: ['ou', 'on', 'oi', 'an', 'in'], voyelles2: ['eau', 'ai', 'eu', 'ou', 'oi', 'on', 'an', 'in', 'ain', 'en', 'ei', 'am'], consonnes: ['ch', 'gn', 'ph', 'qu', 'gu', 'll', 'ss'] };
  var PAREILS = [['an', 'en', 'am', 'em'], ['in', 'ain', 'ein', 'im'], ['eau', 'au', 'o'], ['ai', 'ei'], ['on', 'om'], ['ph', 'f'], ['qu', 'c', 'k']];
  // Pièges interdits parce qu'ils fabriquent un vrai mot (m + on = « mon ») ou un mot qui se prononce comme un vrai.
  var FAUX_AMIS = ['man', 'mon', 'pin', 'pan', 'don', 'fin', 'foi', 'fou', 'fan', 'loi', 'lin', 'mai', 'moi', 'mou', 'peau', 'peu', 'pou', 'rai', 'nain', 'gain',
    'chai', 'baton', 'chapon', 'châtain', 'châton', 'citrin', 'dont', 'doit', 'flair', 'gout', 'gnou', 'gâtai', 'lapon', 'martin', 'menton', 'moison',
    'men', 'montasse', 'lapai', 'moulai', 'éteule', 'ballai', 'sapai'];

  /* ---------- 7 ans : syllabes en vrac, niveau 3 : des mots longs à deviner ---------- */
  var DEVINETTES = [
    ['ordinateur', ['or', 'di', 'na', 'teur'], 'Il a un écran, un clavier et une souris.'],
    ['hélicoptère', ['hé', 'li', 'cop', 'tè', 're'], 'Il vole grâce à une grande hélice.'],
    ['caméléon', ['ca', 'mé', 'lé', 'on'], 'Ce petit animal change de couleur.'],
    ['aspirateur', ['as', 'pi', 'ra', 'teur'], 'Il avale la poussière en faisant du bruit.'],
    ['télévision', ['té', 'lé', 'vi', 'sion'], 'On y regarde des dessins animés.'],
    ['coccinelle', ['coc', 'ci', 'nel', 'le'], 'Petite bête rouge à points noirs.'],
    ['mandarine', ['man', 'da', 'ri', 'ne'], 'Petit fruit orange de l’hiver.'],
    ['dinosaure', ['di', 'no', 'sau', 're'], 'Animal d’il y a très longtemps, parfois géant.'],
    ['locomotive', ['lo', 'co', 'mo', 'ti', 've'], 'Elle tire les wagons du train.'],
    ['bibliothèque', ['bi', 'bli', 'o', 'thè', 'que'], 'On y emprunte des livres.'],
    ['anniversaire', ['an', 'ni', 'ver', 'sai', 're'], 'Ce jour-là, on souffle ses bougies.'],
    ['trampoline', ['tram', 'po', 'li', 'ne'], 'On saute dessus pour rebondir très haut.'],
    ['boulangerie', ['bou', 'lan', 'ge', 'rie'], 'On y achète le pain et les croissants.'],
    ['crocodile', ['cro', 'co', 'di', 'le'], 'Grand reptile aux dents pointues.'],
    ['confiture', ['con', 'fi', 'tu', 're'], 'On l’étale sur les tartines.'],
    ['hippopotame', ['hip', 'po', 'po', 'ta', 'me'], 'Gros animal qui adore se baigner.'],
    ['photographie', ['pho', 'to', 'gra', 'phie'], 'Une image prise avec un appareil.'],
    ['marionnette', ['ma', 'rion', 'net', 'te'], 'Une poupée qu’on fait bouger avec les mains.']
  ];

  /* ---------- 7 ans : l'intrus de la famille ---------- [trois mots de la même famille, l'intrus] */
  var FAMILLES = {
    1: [[['dent', 'dentiste', 'dentifrice'], 'danser'], [['lait', 'laitier', 'laitage'], 'laine'], [['fleur', 'fleuriste', 'fleurir'], 'flaque'],
      [['jardin', 'jardinier', 'jardinage'], 'jambon'], [['chant', 'chanter', 'chanteur'], 'chameau'], [['saut', 'sauter', 'sautiller'], 'sapin'],
      [['colle', 'coller', 'collage'], 'couleur'], [['neige', 'neiger', 'enneigé'], 'nuage'], [['danse', 'danser', 'danseur'], 'dauphin'],
      [['boulanger', 'boulangerie', 'boulangère'], 'ballon']],
    2: [[['gros', 'grossir', 'grosseur'], 'grotte'], [['poisson', 'poissonnier', 'poissonnerie'], 'poison'], [['lent', 'lentement', 'ralentir'], 'lentille'],
      [['terre', 'terrain', 'terrasse'], 'terrible'], [['vent', 'venteux', 'ventilateur'], 'vendredi'], [['mer', 'marin', 'marée'], 'mari'],
      [['long', 'longueur', 'allonger'], 'loin'], [['cuisine', 'cuisinier', 'cuisiner'], 'cuisse'], [['glace', 'glaçon', 'glacier'], 'glisser'],
      [['mont', 'montagne', 'montagnard'], 'montre']],
    3: [[['chaud', 'chaleur', 'réchauffer'], 'chaussure'], [['main', 'manuel', 'manette'], 'matin'], [['mer', 'maritime', 'amerrir'], 'mère'],
      [['fleur', 'floraison', 'fleuriste'], 'flotter'], [['nom', 'nommer', 'surnom'], 'nombre'], [['bois', 'boisé', 'déboiser'], 'boisson'],
      [['pied', 'piéton', 'pédale'], 'pierre'], [['nuit', 'nocturne', 'minuit'], 'nuage'], [['sel', 'saler', 'salière'], 'salle'],
      [['hiver', 'hiverner', 'hivernal'], 'hier'], [['voir', 'vue', 'revoir'], 'voiture'], [['école', 'écolier', 'scolaire'], 'escalier']]
  };

  /* ---------- 7 ans : la phrase à trous ---------- [phrase avec ___, bonne réponse, pièges] */
  var PHRASES = {
    1: [['Le meunier porte un ___ de farine.', 'sac', ['lac', 'sel']], ['Le chat boit du ___.', 'lait', ['lit', 'loup']],
      ['La ___ brille dans la nuit.', 'lune', ['dune', 'lime']], ['Il pleut : je mets mon ___.', 'manteau', ['marteau', 'râteau']],
      ['Le ___ fait tourner les ailes du moulin.', 'vent', ['dent', 'gant']], ['La poule a pondu un ___.', 'œuf', ['bœuf', 'neuf']],
      ['Le boulanger fait cuire le ___ dans le four.', 'pain', ['bain', 'main']], ['Mon chien remue la ___ quand il est content.', 'queue', ['roue', 'joue']],
      ['Le lapin croque une ___.', 'carotte', ['culotte', 'marmotte']], ['À l’école, j’écris avec un ___.', 'stylo', ['vélo', 'piano']],
      ['L’oiseau fait son ___ dans l’arbre.', 'nid', ['lit', 'riz']], ['Il fait froid : je mets mes ___.', 'gants', ['dents', 'chants']]],
    2: [['Le poisson rouge nage dans son ___.', 'bocal', ['bancal', 'vocal']], ['Papa coupe le gâteau avec un ___.', 'couteau', ['chapeau', 'rouleau']],
      ['Le ___ du château porte une couronne.', 'roi', ['rat', 'riz']], ['Je suis malade : j’ai de la ___.', 'fièvre', ['chèvre', 'lèvre']],
      ['La ___ nous donne du lait.', 'vache', ['hache', 'tache']], ['Le bébé dort dans son ___.', 'berceau', ['cerceau', 'morceau']],
      ['Le train entre en ___.', 'gare', ['mare', 'rare']], ['Le pirate cherche un ___ sur l’île.', 'trésor', ['tricot', 'tracteur']],
      ['La sorcière vole sur son ___.', 'balai', ['palais', 'balcon']], ['Il pleut : ouvre vite ton ___ !', 'parapluie', ['parachute', 'paravent']],
      ['Le jardinier arrose les ___.', 'fleurs', ['pleurs', 'fleuves']], ['L’___ tisse sa toile dans un coin.', 'araignée', ['armoire', 'assiette']]],
    3: [['Le moulin ___ très vieux.', 'est', ['et']], ['Le meunier ___ son âne montent la colline.', 'et', ['est']],
      ['Le meunier ___ un grand chapeau.', 'a', ['à']], ['Ce matin, il va ___ la boulangerie.', 'à', ['a']],
      ['Les souris ___ mangé tout le grain.', 'ont', ['on']], ['Ce soir, ___ mange des crêpes !', 'on', ['ont']],
      ['Les ailes du moulin ___ immenses.', 'sont', ['son']], ['Le chat dort dans ___ panier.', 'son', ['sont']],
      ['Les enfants ___ dans la cour.', 'jouent', ['joue', 'jouons']], ['Nous ___ du pain chaque matin.', 'mangeons', ['mangez', 'mangent']],
      ['Tu ___ une belle histoire.', 'lis', ['lit', 'lisent']], ['Les oiseaux ___ dans le ciel.', 'volent', ['vole', 'volons']]]
  };
  // La petite règle rappelée après la réponse, pour les mots qu'on confond.
  var REGLES_PHRASES = {
    est: '« est », c’est le verbe être : on peut dire « était ».', et: '« et » relie deux mots : on peut dire « et puis ».',
    a: '« a », c’est le verbe avoir : on peut dire « avait ».', 'à': '« à » avec un accent : on ne peut pas dire « avait ».',
    ont: '« ont », c’est le verbe avoir : on peut dire « avaient ».', on: '« on » : on peut dire « il » à la place.',
    sont: '« sont », c’est le verbe être : on peut dire « étaient ».', son: '« son » : c’est le sien, on peut dire « mon ».'
  };

  /* ---------- 7 ans : un ou une ? ---------- */
  var GENRES_VOYELLE = [['étoile', 'f'], ['arbre', 'm'], ['école', 'f'], ['avion', 'm'], ['île', 'f'], ['orage', 'm'], ['araignée', 'f'], ['éléphant', 'm'],
    ['oreille', 'f'], ['escalier', 'm'], ['armoire', 'f'], ['ours', 'm'], ['orange', 'f'], ['œuf', 'm'], ['épaule', 'f'], ['oiseau', 'm'],
    ['image', 'f'], ['écureuil', 'm'], ['épée', 'f'], ['éclair', 'm'], ['assiette', 'f'], ['ananas', 'm']];
  // [masculin, féminin, pièges] : les pièges sont de vrais mots (un autre féminin, un mot de la même famille, un mot qui ressemble),
  // jamais une forme inventée : on ne montre pas d'orthographe fausse à un enfant qui apprend à lire.
  var FEMININS = [['lion', 'lionne', ['lionceau', 'tigresse']], ['chat', 'chatte', ['chaton', 'chienne']], ['boulanger', 'boulangère', ['boulangerie', 'bergère']],
    ['prince', 'princesse', ['reine', 'pince']], ['danseur', 'danseuse', ['danse', 'chanteuse']], ['voisin', 'voisine', ['cousine', 'voiture']],
    ['sorcier', 'sorcière', ['sorcellerie', 'fermière']], ['magicien', 'magicienne', ['magie', 'musicienne']], ['acteur', 'actrice', ['action', 'directrice']],
    ['roi', 'reine', ['rose', 'princesse']], ['coq', 'poule', ['coque', 'cane']], ['cheval', 'jument', ['chèvre', 'biche']],
    ['loup', 'louve', ['loupe', 'louche']], ['tigre', 'tigresse', ['tige', 'lionne']], ['cuisinier', 'cuisinière', ['cuisine', 'cuillère']],
    ['ami', 'amie', ['amis', 'âme']], ['chanteur', 'chanteuse', ['chanson', 'danseuse']], ['fermier', 'fermière', ['ferme', 'fermeture']],
    ['chien', 'chienne', ['chaîne', 'chatte']], ['directeur', 'directrice', ['direction', 'actrice']]];

  /* ---------- 7 ans : un ou plusieurs ? ---------- */
  var DETERMINANTS = [['___ chats dorment au soleil.', 'Les', ['Le', 'La']], ['___ moulin tourne dans le vent.', 'Le', ['Les', 'La']],
    ['___ poules picorent le grain.', 'Les', ['La', 'Le']], ['___ fleur sent très bon.', 'La', ['Les', 'Le']],
    ['___ sacs sont très lourds.', 'Les', ['Le', 'La']], ['___ boulangère vend du pain.', 'La', ['Le', 'Les']],
    ['___ oiseaux chantent le matin.', 'Les', ['L’', 'Le']], ['___ âne porte les sacs.', 'L’', ['Les', 'La']],
    ['___ ailes du moulin tournent.', 'Les', ['L’', 'La']], ['___ meunier se lève tôt.', 'Le', ['Les', 'La']],
    ['___ souris grignotent le blé.', 'Les', ['La', 'Le']], ['___ farine est toute blanche.', 'La', ['Le', 'Les']]];
  // [singulier, pluriel, la règle] : on choisit seulement la lettre de la fin, s ou x (le mot mal écrit n'est jamais affiché).
  var R_OU = 'Les mots en « ou » prennent un s… sauf bijou, caillou, chou, genou, hibou, joujou et pou, qui prennent un x.';
  var R_EAU = 'Les mots en « eau » et en « eu » prennent un x au pluriel, sauf bleu et pneu.', R_S = 'Au pluriel, on ajoute le plus souvent un s.';
  var PLURIELS_SX = [['hibou', 'hiboux', R_OU], ['chou', 'choux', R_OU], ['genou', 'genoux', R_OU], ['bijou', 'bijoux', R_OU], ['caillou', 'cailloux', R_OU],
    ['trou', 'trous', R_OU], ['clou', 'clous', R_OU], ['bisou', 'bisous', R_OU], ['kangourou', 'kangourous', R_OU],
    ['gâteau', 'gâteaux', R_EAU], ['chapeau', 'chapeaux', R_EAU], ['bateau', 'bateaux', R_EAU], ['feu', 'feux', R_EAU], ['jeu', 'jeux', R_EAU], ['cheveu', 'cheveux', R_EAU],
    ['chat', 'chats', R_S], ['moulin', 'moulins', R_S], ['lapin', 'lapins', R_S]];
  var R_AL = 'Les mots en « al » font leur pluriel en « aux ».', R_BAL = 'Exception : bal, carnaval, festival et chacal prennent un s.';
  var R_INV = 'Un mot qui finit déjà par s, x ou z ne change pas au pluriel.';
  // [singulier, pluriel, pièges, la règle] : les pièges sont de vrais mots (le singulier, un autre mot au pluriel), jamais une forme inventée.
  var PLURIELS_AL = [['cheval', 'chevaux', ['cheval', 'cheveux'], R_AL], ['animal', 'animaux', ['animal', 'anneaux'], R_AL], ['journal', 'journaux', ['journal', 'journées'], R_AL],
    ['bocal', 'bocaux', ['bocal', 'bateaux'], R_AL], ['hôpital', 'hôpitaux', ['hôpital', 'hôtels'], R_AL], ['canal', 'canaux', ['canal', 'canards'], R_AL],
    ['bal', 'bals', ['bal', 'baux'], R_BAL], ['carnaval', 'carnavals', ['carnaval', 'canaux'], R_BAL], ['festival', 'festivals', ['festival', 'festins'], R_BAL],
    ['chacal', 'chacals', ['chacal', 'chameaux'], R_BAL],
    ['souris', 'souris', ['sourires', 'souriceaux'], R_INV], ['nez', 'nez', ['nids', 'nœuds'], R_INV], ['noix', 'noix', ['noisettes', 'noyaux'], R_INV],
    ['tapis', 'tapis', ['tapirs', 'tapisseries'], R_INV], ['prix', 'prix', ['princes', 'prises'], R_INV], ['bois', 'bois', ['boîtes', 'boissons'], R_INV]];

  /* ---------- Les sacs à moudre : une activité par sac, trois niveaux chacune ---------- */
  // Du plus simple au plus difficile : à 4 ans, les syllabes et les rimes (moyenne section) avant le son du début et les lettres (grande section).
  // La progression est gardée par « id » : l'ordre peut changer sans rien perdre.
  var ACTIVITES = {
    4: [
      { id: 'tape', titre: 'Tape les syllabes', quoi: 'Un coup de tambour par syllabe', pain: 'baguette' },
      { id: 'rime', titre: 'Ça rime !', quoi: 'Le même son à la fin du mot', pain: 'brioche' },
      { id: 'assemble', titre: 'Le moulin à syllabes', quoi: 'Deux syllabes font un mot', pain: 'tartelette' },
      { id: 'debut', titre: 'Ça commence pareil', quoi: 'Le même son au début du mot', pain: 'croissant' },
      { id: 'son', titre: 'La chasse au son', quoi: 'Les mots où le son se cache', pain: 'bretzel' },
      { id: 'lettre', titre: 'La première lettre', quoi: 'La lettre qui commence le mot', pain: 'cookie' }
    ],
    7: [
      { id: 'syllabes', titre: 'Syllabes en vrac', quoi: 'Remets les syllabes dans l’ordre', pain: 'baguette' },
      { id: 'cache', titre: 'Le son caché', quoi: 'ou, on, oi, eau, gn, ph…', pain: 'brioche' },
      { id: 'genre', titre: 'Un ou une ?', quoi: 'Masculin et féminin', pain: 'tartelette' },
      { id: 'pluriel', titre: 'Un ou plusieurs ?', quoi: 'Singulier et pluriel', pain: 'eclair' },
      { id: 'phrase', titre: 'La phrase à trous', quoi: 'Le mot qui manque', pain: 'cookie' },
      { id: 'famille', titre: 'L’intrus de la famille', quoi: 'Un mot n’est pas de la famille', pain: 'bretzel' },
      { id: 'anagramme', titre: 'Lettres en pagaille', quoi: 'Retrouve le mot mélangé', pain: 'croissant' }
    ]
  };
  var PAINS = { baguette: 'la baguette', croissant: 'le croissant', brioche: 'la brioche', bretzel: 'le bretzel', cookie: 'le cookie', tartelette: 'la tartelette', eclair: 'l’éclair au chocolat' };
  var LONGUEUR = { 4: 5, 7: 6 };   // nombre de questions par série

  /* ---------- Petits outils ---------- */
  var IDS = Object.keys(MOTS), PETITS = IDS.filter(function (k) { return !MOTS[k].grand; });
  function oral(k) { return MOTS[k].o || MOTS[k].s.length; }
  function rime(k) { var m = MOTS[k]; return m.r || m.v[m.v.length - 1]; }
  function voyelle(mot) { return /^[aeiouyéèêâîôœ]/i.test(mot); }
  function le(k) { var m = MOTS[k]; return (voyelle(m.m) || m.muet) ? 'l’' + m.m : (m.g === 'm' ? 'le ' : 'la ') + m.m; }
  function un(k) { var m = MOTS[k]; return (m.g === 'm' ? 'un ' : 'une ') + m.m; }
  function lettre(k) { return MOTS[k].m.charAt(0).toUpperCase().normalize('NFD').charAt(0); }
  function aLettre(k) { var m = MOTS[k]; return !m.grand && m.L !== false && m.a !== 'ch' && (m.a !== '' || m.L === true); }
  function majuscules(mot) { return mot.toLocaleUpperCase('fr-FR'); }
  function dit(s) { return DIT[s] || s; }
  function melanger(t, alea) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(alea() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function prendre(t, n, alea) { return melanger(t, alea).slice(0, n); }
  // Mélange qui ne retombe pas sur l'ordre de départ (quand c'est possible).
  function brouiller(t, alea) { var m = melanger(t, alea), n = 0; while (m.join('|') === t.join('|') && n++ < 20) m = melanger(t, alea); return m; }
  function trou(mot, graph, rang) {
    var i = -1, n = rang || 0; do { i = mot.indexOf(graph, i + 1); } while (i >= 0 && n-- > 0);
    return i < 0 ? null : [mot.slice(0, i), mot.slice(i + graph.length)];
  }
  function pareils(a, b) { return PAREILS.some(function (g) { return g.indexOf(a) >= 0 && g.indexOf(b) >= 0; }); }

  /* ---------- La fabrique : une série de questions pour un sac et un niveau ---------- */
  var FABRIQUES = {
    // 4 ans : combien de syllabes ? Niveau 1 : 1 ou 2 ; niveau 2 : jusqu'à 3 ; niveau 3 : jusqu'à 4.
    tape: function (niv, alea) {
      var plan = melanger(niv === 1 ? [1, 2, 2, 1, 2] : niv === 2 ? [2, 1, 3, 2, 3] : [3, 2, 4, 3, 4], alea), pris = {};
      return plan.map(function (n) {
        var k = melanger(PETITS.filter(function (x) { return oral(x) === n && !pris[x]; }), alea)[0]; pris[k] = 1;
        return { t: 'tape', mot: k, n: n, parts: (MOTS[k].so || MOTS[k].s).slice() };
      });
    },
    // 4 ans : quel mot commence comme… ? De 2 à 4 images ; au niveau 3, un piège au son voisin (p/b, t/d…).
    debut: function (niv, alea) {
      var groupes = {}, sons;
      PETITS.forEach(function (k) { var a = MOTS[k].a; if (a) (groupes[a] = groupes[a] || []).push(k); });
      sons = prendre(Object.keys(groupes).filter(function (a) { return groupes[a].length >= 2; }), LONGUEUR[4], alea);
      return sons.map(function (a) {
        var duo = prendre(groupes[a], 2, alea), n = niv, voisin = DEBUTS_PROCHES[a], pieges = [];
        if (niv === 3 && groupes[voisin]) pieges.push(prendre(groupes[voisin], 1, alea)[0]);
        melanger(PETITS, alea).forEach(function (k) {
          var b = MOTS[k].a; if (pieges.length >= n || b === a || b === voisin || duo.indexOf(k) >= 0) return;
          if (pieges.some(function (p) { return MOTS[p].a === b; })) return;   // des débuts tous différents
          pieges.push(k);
        });
        return { t: 'images', genre: 'debut', cible: duo[0], bon: duo[1], choix: melanger([duo[1]].concat(pieges), alea) };
      });
    },
    // 4 ans : quel mot rime avec… ?
    rime: function (niv, alea) {
      var groupes = {}, rimes;
      PETITS.forEach(function (k) { var r = rime(k); if (r !== '?') (groupes[r] = groupes[r] || []).push(k); });
      rimes = prendre(Object.keys(groupes).filter(function (r) { return groupes[r].length >= 2; }), LONGUEUR[4], alea);
      return rimes.map(function (r) {
        var duo = prendre(groupes[r], 2, alea), pieges = [], proches = RIMES_PROCHES[r] || [];
        melanger(PETITS, alea).forEach(function (k) {
          var q = rime(k); if (pieges.length >= niv || q === r || q === '?' || proches.indexOf(q) >= 0) return;
          if (pieges.some(function (p) { return rime(p) === q; })) return;
          pieges.push(k);
        });
        return { t: 'images', genre: 'rime', cible: duo[0], bon: duo[1], choix: melanger([duo[1]].concat(pieges), alea) };
      });
    },
    // 4 ans : la chasse au son. Niveau 1 : 4 images, 2 à trouver ; niveau 2 : 6 images, 3 à trouver ; niveau 3 : 6 images, de 2 à 4.
    son: function (niv, alea) {
      var liste = niv === 1 ? ['a', 'i', 'o'] : niv === 2 ? ['a', 'i', 'o', 'ou'] : ['a', 'i', 'o', 'ou', 'on'], serie = melanger(liste, alea);
      while (serie.length < LONGUEUR[4]) serie = serie.concat(melanger(liste, alea));
      return serie.slice(0, LONGUEUR[4]).map(function (s) {
        var total = niv === 1 ? 4 : 6, nb = niv === 1 ? 2 : niv === 2 ? 3 : 2 + Math.floor(alea() * 3), interdit = [s].concat(SONS[s].proches);
        var net = function (k) { return (MOTS[k].flou || []).indexOf(s) < 0; };
        var bons = prendre(PETITS.filter(function (k) { return net(k) && MOTS[k].v.indexOf(s) >= 0; }), nb, alea);
        var pieges = prendre(PETITS.filter(function (k) { return net(k) && !MOTS[k].v.some(function (v) { return interdit.indexOf(v) >= 0; }); }), total - nb, alea);
        return { t: 'chasse', son: s, bons: bons, choix: melanger(bons.concat(pieges), alea) };
      });
    },
    // 4 ans : la première lettre. Au niveau 3, une lettre voisine se glisse parmi les pièges (B et P, M et N…).
    lettre: function (niv, alea) {
      var mots = PETITS.filter(aLettre), lettres = [], pris = {}, serie = [];
      mots.forEach(function (k) { if (lettres.indexOf(lettre(k)) < 0) lettres.push(lettre(k)); });
      melanger(mots, alea).forEach(function (k) { if (serie.length < LONGUEUR[4] && !pris[lettre(k)]) { pris[lettre(k)] = 1; serie.push(k); } });
      return serie.map(function (k) {
        var l = lettre(k), proches = LETTRES_PROCHES[l] || '', pieges = [];
        if (niv === 3) { var v = melanger(proches.split('').filter(function (x) { return lettres.indexOf(x) >= 0; }), alea)[0]; if (v) pieges.push(v); }
        melanger(lettres, alea).forEach(function (x) {
          if (pieges.length >= niv || x === l || proches.indexOf(x) >= 0 || pieges.indexOf(x) >= 0) return;
          if (/[CS]/.test(x) && /[CS]/.test(l)) return;   // C et S : parfois le même son (citron), jamais ensemble
          pieges.push(x);
        });
        return { t: 'qcm', forme: 'lettre', mot: k, bon: l, choix: melanger([l].concat(pieges), alea) };
      });
    },
    // 4 ans : deux syllabes font un mot. Niveau 2 : une syllabe en trop ; niveau 3 : des mots de trois syllabes.
    assemble: function (niv, alea) {
      var n = niv === 3 ? 3 : 2, mots = prendre(PETITS.filter(function (k) { return MOTS[k].s.length === n; }), LONGUEUR[4], alea);
      return mots.map(function (k) {
        var s = MOTS[k].s, pieces = s.slice();
        if (niv === 2) pieces.push(intrus(k, 1, alea, true)[0]);
        return { t: 'ordre', forme: 'syllabes', mot: k, texte: MOTS[k].m, solution: s.slice(), pieces: brouiller(pieces, alea), parle: true };
      });
    },
    // 7 ans : syllabes en vrac. Niveau 1 : trois syllabes ; niveau 2 : deux intruses en plus ; niveau 3 : mots longs à deviner.
    syllabes: function (niv, alea) {
      if (niv === 3) return prendre(DEVINETTES, LONGUEUR[7], alea).map(function (d) {
        var autres = [];
        melanger(DEVINETTES, alea).forEach(function (x) { x[1].forEach(function (y) { if (autres.length < 1 && d[1].indexOf(y) < 0) autres.push(y); }); });
        return { t: 'ordre', forme: 'syllabes', mot: null, texte: d[0], indice: d[2], solution: d[1].slice(), pieces: brouiller(d[1].concat(autres), alea) };
      });
      return prendre(IDS.filter(function (k) { return MOTS[k].s.length === 3; }), LONGUEUR[7], alea).map(function (k) {
        var s = MOTS[k].s;
        return { t: 'ordre', forme: 'syllabes', mot: k, texte: MOTS[k].m, solution: s.slice(), pieces: brouiller(niv === 2 ? s.concat(intrus(k, 2, alea, false)) : s, alea) };
      });
    },
    // 7 ans : lettres en pagaille. Niveau 1 : 3 ou 4 lettres ; niveau 2 : 5 ; niveau 3 : 6 ou 7.
    anagramme: function (niv, alea) {
      var mots = IDS.filter(function (k) { var n = MOTS[k].m.length; return niv === 1 ? n <= 4 : niv === 2 ? n === 5 : n === 6 || n === 7; });
      return prendre(mots, LONGUEUR[7], alea).map(function (k) {
        var l = majuscules(MOTS[k].m).split('');
        return { t: 'ordre', forme: 'lettres', mot: k, texte: MOTS[k].m, solution: l, pieces: brouiller(l, alea) };
      });
    },
    // 7 ans : le son caché. Niveau 1 : ou, on, oi, an, in, ch ; niveau 2 : eau, ai, eu, gn, ph… ; niveau 3 : tout mélangé.
    cache: function (niv, alea) {
      var items = niv === 3 ? SONS_CACHES[1].concat(SONS_CACHES[2]) : SONS_CACHES[niv], pris = {}, serie = [];
      melanger(items, alea).forEach(function (it) { if (serie.length < LONGUEUR[7] && !pris[it[0]]) { pris[it[0]] = 1; serie.push(it); } });
      return serie.map(function (it) {
        var mot = MOTS[it[0]].m, g = it[1], t = trou(mot, g, it[2]), cons = GRAPHEMES.consonnes.indexOf(g) >= 0;
        var bassin = cons ? GRAPHEMES.consonnes : niv === 1 ? GRAPHEMES.voyelles1 : GRAPHEMES.voyelles2, pieges = [];
        melanger(bassin, alea).forEach(function (x) {
          if (pieges.length >= (niv === 1 ? 2 : 3) || x === g || pareils(x, g) || FAUX_AMIS.indexOf(t[0] + x + t[1]) >= 0) return;
          if (pieges.some(function (p) { return pareils(p, x); })) return;
          pieges.push(x);
        });
        return { t: 'qcm', forme: 'cache', mot: it[0], avant: t[0], apres: t[1], bon: g, choix: melanger([g].concat(pieges), alea) };
      });
    },
    famille: function (niv, alea) {
      return prendre(FAMILLES[niv], LONGUEUR[7], alea).map(function (f) {
        return { t: 'qcm', forme: 'famille', famille: f[0].slice(), bon: f[1], choix: melanger(f[0].concat([f[1]]), alea) };
      });
    },
    phrase: function (niv, alea) {
      return prendre(PHRASES[niv], LONGUEUR[7], alea).map(function (p) {
        return { t: 'qcm', forme: 'phrase', phrase: p[0], bon: p[1], choix: melanger([p[1]].concat(p[2]), alea), regle: niv === 3 ? REGLES_PHRASES[p[1]] || '' : '' };
      });
    },
    // 7 ans : un ou une ? Niveau 1 : avec l'image ; niveau 2 : des mots qui commencent par une voyelle ; niveau 3 : le féminin des noms.
    genre: function (niv, alea) {
      if (niv === 1) return prendre(IDS, LONGUEUR[7], alea).map(function (k) {
        return { t: 'qcm', forme: 'genre', mot: k, texte: MOTS[k].m, bon: MOTS[k].g === 'm' ? 'un' : 'une', choix: ['un', 'une'] };
      });
      if (niv === 2) return prendre(GENRES_VOYELLE, LONGUEUR[7], alea).map(function (x) {
        return { t: 'qcm', forme: 'genre', mot: null, texte: x[0], bon: x[1] === 'm' ? 'un' : 'une', choix: ['un', 'une'] };
      });
      return prendre(FEMININS, LONGUEUR[7], alea).map(function (x) {
        return { t: 'qcm', forme: 'feminin', masculin: x[0], bon: x[1], choix: melanger([x[1]].concat(x[2]), alea) };
      });
    },
    // 7 ans : un ou plusieurs ? Niveau 1 : le, la ou les ; niveau 2 : s ou x ; niveau 3 : les mots en « al » et ceux qui ne changent pas.
    pluriel: function (niv, alea) {
      if (niv === 1) return prendre(DETERMINANTS, LONGUEUR[7], alea).map(function (p) {
        return { t: 'qcm', forme: 'phrase', phrase: p[0], bon: p[1], choix: melanger([p[1]].concat(p[2]), alea), regle: '' };
      });
      if (niv === 2) return prendre(PLURIELS_SX, LONGUEUR[7], alea).map(function (p) {
        return { t: 'qcm', forme: 'fin', singulier: p[0], pluriel: p[1], bon: p[1].slice(-1), choix: ['s', 'x'], regle: p[2] };
      });
      return prendre(PLURIELS_AL, LONGUEUR[7], alea).map(function (p) {
        return { t: 'qcm', forme: 'pluriel', singulier: p[0], bon: p[1], choix: melanger([p[1]].concat(p[2]), alea), regle: p[3] };
      });
    }
  };

  // Des syllabes en trop, prises à d'autres mots : jamais une syllabe du mot, ni une qui se dit pareil,
  // ni (à 4 ans) une qui permettrait de fabriquer un autre mot illustré (ba + teau… ou gâ + teau).
  function intrus(k, n, alea, strict) {
    var s = MOTS[k].s, vus = s.map(dit), r = [], bassin = strict ? PETITS : IDS;
    melanger(bassin, alea).forEach(function (x) {
      MOTS[x].s.forEach(function (y) {
        if (r.length >= n || vus.indexOf(dit(y)) >= 0 || y.length < 2) return;
        if (strict && s.some(function (z) { return bassin.some(function (w) { var j = MOTS[w].s.join('|'); return w !== k && (j === y + '|' + z || j === z + '|' + y); }); })) return;
        r.push(y); vus.push(dit(y));
      });
    });
    return r;
  }

  function fabriquer(id, niveau, alea) { return FABRIQUES[id](niveau, alea || Math.random); }

  var DONNEES = {
    mots: MOTS, activites: ACTIVITES, pains: PAINS, longueur: LONGUEUR, sons: SONS, fabriquer: fabriquer,
    le: le, un: un, dit: dit, oral: oral, rime: rime, lettre: lettre, majuscules: majuscules, trou: trou, pareils: pareils, melanger: melanger, prendre: prendre, brouiller: brouiller,
    // pour le contrôle
    brut: { PETITS: PETITS, DIT: DIT, DEBUTS_PROCHES: DEBUTS_PROCHES, RIMES_PROCHES: RIMES_PROCHES, LETTRES_PROCHES: LETTRES_PROCHES, SONS_CACHES: SONS_CACHES,
      GRAPHEMES: GRAPHEMES, PAREILS: PAREILS, FAUX_AMIS: FAUX_AMIS, DEVINETTES: DEVINETTES, FAMILLES: FAMILLES, PHRASES: PHRASES, REGLES_PHRASES: REGLES_PHRASES,
      GENRES_VOYELLE: GENRES_VOYELLE, FEMININS: FEMININS, DETERMINANTS: DETERMINANTS, PLURIELS_SX: PLURIELS_SX, PLURIELS_AL: PLURIELS_AL }
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = DONNEES;
  else racine.MOULIN_DONNEES = DONNEES;
})(typeof window !== 'undefined' ? window : this);
