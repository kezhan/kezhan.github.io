// Les petits docteurs : les missions, en données. Huit missions par âge, de plus en plus difficiles.
// Une mission est une suite de manches. Les types de manche :
//   frotte   : frotter les taches d'une grande image (mains, dents, creme). Pas d'erreur possible.
//   ordre    : remettre des cartes dans l'ordre (elles sont écrites ici dans le bon ordre, le jeu les mélange).
//   tri      : ranger chaque carte dans le bon bac (bon / pas bon, vrai / faux, familles d'aliments).
//   choix    : une situation, trois réponses affichées, une seule bonne ; chaque mauvaise réponse a son explication.
//              S'il y a plus de deux mauvaises réponses écrites, le jeu en tire deux au sort à chaque partie.
//   assiette : composer une assiette équilibrée avec les aliments du plateau.
//   appel    : composer un numéro d'urgence sur le téléphone.
// txt : la consigne affichée ; dire : ce qui est lu à voix haute (4 ans) ; savoir : ce qu'on retient, montré après la réussite.
// node verifier.js prouve que chaque manche a une solution et que chaque erreur a son explication.
(function (racine) {
  'use strict';
  var BON = [{ id: 'oui', mot: 'Bon', img: 'bon' }, { id: 'non', mot: 'Pas bon', img: 'pasbon' }];
  var VRAI = [{ id: 'oui', mot: 'Vrai', img: 'vrai' }, { id: 'non', mot: 'Faux', img: 'faux' }];
  var TOUCHER = [{ id: 'oui', mot: 'Je peux y toucher', img: 'bon' }, { id: 'non', mot: 'Jamais tout seul', img: 'pasbon' }];
  var JOURS = [{ id: 'oui', mot: 'Tous les jours', img: 'tousLesJours' }, { id: 'non', mot: 'De temps en temps', img: 'parfois' }];
  var FAMILLES = [
    { id: 'fl', mot: 'Fruits et légumes', img: ['pomme', 'carotte'] }, { id: 'fe', mot: 'Féculents', img: ['pain', 'pates'] },
    { id: 'la', mot: 'Produits laitiers', img: ['lait', 'fromage'] }, { id: 'vpo', mot: 'Viande, poisson, œuf', img: ['poisson', 'oeuf'] }
  ];
  // les aliments de l'assiette : fam = legume, fruit, feculent, laitier, vpo, eau, sucre (produits et boissons sucrés ou gras, pour de temps en temps)
  var ALIMENTS = {
    carotte: { mot: 'carottes', fam: 'legume' }, brocoli: { mot: 'brocoli', fam: 'legume' }, tomate: { mot: 'tomates', fam: 'legume' }, haricots: { mot: 'haricots verts', fam: 'legume' }, salade: { mot: 'salade', fam: 'legume' },
    pomme: { mot: 'pomme', fam: 'fruit' }, banane: { mot: 'banane', fam: 'fruit' },
    pain: { mot: 'pain', fam: 'feculent' }, pates: { mot: 'pâtes', fam: 'feculent' }, riz: { mot: 'riz', fam: 'feculent' }, patate: { mot: 'pommes de terre', fam: 'feculent' },
    lait: { mot: 'lait', fam: 'laitier' }, yaourt: { mot: 'yaourt', fam: 'laitier' }, fromage: { mot: 'fromage', fam: 'laitier' },
    poisson: { mot: 'poisson', fam: 'vpo' }, oeuf: { mot: 'œuf', fam: 'vpo' }, poulet: { mot: 'poulet', fam: 'vpo' },
    verre: { mot: 'eau', fam: 'eau' }, soda: { mot: 'soda', fam: 'sucre' }, bonbon: { mot: 'bonbons', fam: 'sucre' }, gateau: { mot: 'gâteau', fam: 'sucre' }, chips: { mot: 'chips', fam: 'sucre' }
  };
  var NOMS_FAM = { legume: 'un légume', fruit: 'un fruit', feculent: 'un féculent', laitier: 'un produit laitier', vpo: 'de la famille viande, poisson, œuf', eau: 'de l’eau', sucre: 'un produit sucré ou gras, pour de temps en temps' };
  // les cases de l'assiette
  var CASES = {
    moitie: { mot: 'La moitié : des légumes', veut: ['legume'], aide: 'La moitié de l’assiette, ce sont des légumes.' },
    quartF: { mot: 'Un quart : des féculents', veut: ['feculent'], aide: 'Dans ce quart, on met un féculent : pain, pâtes, riz ou pommes de terre.' },
    quartV: { mot: 'Un quart : viande, poisson ou œuf', veut: ['vpo'], aide: 'Dans ce quart, on met de la viande, du poisson ou un œuf.' },
    boisson: { mot: 'À boire', veut: ['eau'], aide: 'À table, la boisson, c’est l’eau.' },
    dessert: { mot: 'Pour finir : un fruit ou un laitage', veut: ['fruit', 'laitier'], aide: 'Pour finir le repas : un fruit ou un produit laitier.' }
  };

  var M = { 4: [], 7: [] };

  /* ═════════════════════════ 4 ANS ═════════════════════════ */
  M[4].push({
    id: 'mains', titre: 'Les mains propres', ico: 'savon', teinte: '#ffd1da',
    retenir: 'Je lave mes mains avec de l’eau et du savon avant de manger et après les toilettes.',
    manches: [
      { t: 'frotte', modele: 'mains', txt: 'Frotte les mains avec le savon !', dire: 'Oh, des microbes sur les mains ! Frotte partout avec le savon pour les faire partir.', savoir: 'Le savon fait partir les microbes. Bravo !' },
      { t: 'ordre', txt: 'Dans l’ordre !', dire: 'Comment on se lave les mains ? Touche les images dans l’ordre.',
        cartes: [{ img: 'robinet', mot: 'Je mouille' }, { img: 'mainsMousse', mot: 'Je frotte avec le savon' }, { img: 'rincer', mot: 'Je rince' }, { img: 'serviette', mot: 'Je sèche' }],
        savoir: 'Je mouille, je frotte avec le savon, je rince, je sèche.' },
      { t: 'choix', img: ['pomme', 'pain'], txt: 'Tu vas manger. Que fais-tu d’abord ?',
        options: [{ img: 'mainsMousse', mot: 'Je lave mes mains', ok: 1 }, { img: 'ballon', mot: 'Je joue au ballon', aide: 'Le ballon, c’est pour après. Avant de manger, on lave ses mains.' }, { img: 'doudou', mot: 'Je prends mon doudou', aide: 'Le doudou attend. Avant de manger, on lave ses mains.' }],
        savoir: 'Avant de manger, je lave mes mains.' },
      { t: 'choix', img: 'toilettes', txt: 'Tu sors des toilettes. Que fais-tu ?',
        options: [{ img: 'tablette', mot: 'Je regarde un dessin animé', aide: 'Pas tout de suite. Après les toilettes, on lave ses mains.' }, { img: 'mainsMousse', mot: 'Je lave mes mains', ok: 1 },
          { img: 'ballon', mot: 'Je retourne jouer', aide: 'Pas encore. Après les toilettes, il y a des microbes sur les mains : on les lave d’abord.' }, { img: 'pomme', mot: 'Je mange une pomme', aide: 'Pas avec ces mains-là ! Après les toilettes, on lave d’abord ses mains.' }],
        savoir: 'Après les toilettes, je lave mes mains.' },
      { t: 'tri', txt: 'Bon ou pas bon ?', dire: 'Bon, ou pas bon pour rester en forme ?', bacs: BON, n: 4, items: [
        { img: 'mainsMousse', mot: 'Laver ses mains avec du savon', bac: 'oui', aide: 'Laver ses mains avec du savon, c’est très bien : les microbes s’en vont.' },
        { img: ['mainsSales', 'pomme'], mot: 'Manger avec les mains sales', bac: 'non', aide: 'Avec les mains sales, les microbes vont dans la bouche. On les lave d’abord.' },
        { img: 'coude', mot: 'Éternuer dans son coude', bac: 'oui', aide: 'Éternuer dans son coude, c’est bien : les microbes ne s’envolent pas partout.' },
        { img: 'mouchoir', mot: 'Se moucher dans un mouchoir', bac: 'oui', aide: 'Un mouchoir pour se moucher, c’est bien. Ensuite, on le jette et on lave ses mains.' },
        { img: 'mainsSales', mot: 'Mettre ses doigts sales dans la bouche', bac: 'non', aide: 'Les doigts sales apportent des microbes dans la bouche. On lave d’abord ses mains.' },
        { img: ['toilettes', 'mainsMousse'], mot: 'Laver ses mains après les toilettes', bac: 'oui', aide: 'Après les toilettes, on lave toujours ses mains : c’est très bien.' }
      ], savoir: 'Des mains propres, et j’éternue dans mon coude.' }
    ]
  });
  M[4].push({
    id: 'dents', titre: 'Les dents qui brillent', ico: 'dent', teinte: '#d6f0ff',
    retenir: 'Je brosse mes dents le matin et le soir, pendant 2 minutes. Un adulte m’aide à bien brosser.',
    manches: [
      { t: 'frotte', modele: 'dents', txt: 'Brosse toutes les dents !', dire: 'Les dents sont toutes sales. Brosse-les toutes, en haut et en bas !', savoir: 'Toutes les dents brillent. On brosse pendant 2 minutes.' },
      { t: 'ordre', txt: 'Dans l’ordre !', dire: 'Comment on se brosse les dents ? Touche les images dans l’ordre.',
        cartes: [{ img: 'dentifrice', mot: 'Je prends le dentifrice' }, { img: 'petitPois', mot: 'Un petit pois sur la brosse' }, { img: 'dent', mot: 'Je brosse partout' }],
        savoir: 'Un petit pois de dentifrice, et je brosse partout. Un adulte m’aide.' },
      { t: 'choix', img: 'brosse', txt: 'Quand brosses-tu tes dents ?',
        options: [{ img: 'matinSoir', mot: 'Le matin et le soir', ok: 1 }, { img: 'gateau', mot: 'Seulement à mon anniversaire', aide: 'Oh non, c’est trop peu ! On brosse ses dents tous les jours, le matin et le soir.' },
          { img: 'parfois', mot: 'De temps en temps', aide: 'De temps en temps, ce n’est pas assez. On brosse ses dents tous les jours, le matin et le soir.' }, { img: 'lune', mot: 'Seulement le soir', aide: 'Le soir, c’est bien, mais il manque le matin. On brosse ses dents le matin et le soir.' }],
        savoir: 'Je brosse mes dents le matin et le soir.' },
      { t: 'choix', img: 'lit', txt: 'Tes dents sont brossées, tu vas au lit. Tu as soif…', dire: 'Tes dents sont brossées, tu vas au lit. Tu as soif. Que bois-tu ?',
        options: [{ img: 'soda', mot: 'Un soda', aide: 'Le soda est plein de sucre : il abîme les dents. Après le brossage, on boit de l’eau.' }, { img: 'verre', mot: 'De l’eau', ok: 1 },
          { img: 'lait', mot: 'Du lait', aide: 'Dans le lait aussi, il y a un peu de sucre. Après le brossage du soir, on boit seulement de l’eau.' }],
        savoir: 'Après le brossage du soir, je bois seulement de l’eau.' },
      { t: 'tri', txt: 'Bon ou pas bon pour les dents ?', bacs: BON, n: 4, items: [
        { img: 'brosse', mot: 'Brosser ses dents', bac: 'oui', aide: 'Brosser ses dents, c’est très bien : elles restent solides.' },
        { img: ['bonbon', 'lit'], mot: 'Des bonbons au lit', bac: 'non', aide: 'Les bonbons collent aux dents toute la nuit et font des trous. Pas de bonbons au lit.' },
        { img: 'verre', mot: 'Boire de l’eau', bac: 'oui', aide: 'L’eau, c’est très bien pour les dents.' },
        { img: 'soda', mot: 'Du soda toute la journée', bac: 'non', aide: 'Le soda est très sucré. Le sucre abîme les dents.' },
        { img: 'pomme', mot: 'Croquer une pomme', bac: 'oui', aide: 'Croquer un fruit, c’est bien pour les dents et pour tout le corps.' }
      ], savoir: 'Le sucre abîme les dents. L’eau et le brossage les protègent.' }
    ]
  });
  M[4].push({
    id: 'dodo', titre: 'Au dodo !', ico: 'lune', teinte: '#e3dcff',
    retenir: 'Je me couche tôt et je dors beaucoup : pendant que je dors, je grandis et je me repose.',
    manches: [
      { t: 'ordre', txt: 'Le soir, dans l’ordre !', dire: 'C’est le soir. Que fait-on, dans l’ordre ?',
        cartes: [{ img: 'pates', mot: 'Je dîne' }, { img: 'brosse', mot: 'Je brosse mes dents' }, { img: 'livre', mot: 'Une histoire dans mon lit' }, { img: 'dormir', mot: 'Je dors' }],
        savoir: 'Le dîner, les dents, une histoire, et dodo !' },
      { t: 'choix', img: 'lune', txt: 'Il fait nuit, tu bâilles. Que fais-tu ?',
        options: [{ img: 'tablette', mot: 'Je regarde un écran', aide: 'L’écran réveille les yeux et la tête. Quand on bâille, on va au lit.' }, { img: 'dormir', mot: 'Je vais au lit', ok: 1 }, { img: 'ballon', mot: 'Je joue au ballon', aide: 'Le ballon, c’est pour demain. Quand on bâille, on va au lit.' }],
        savoir: 'Quand je bâille, mon corps dit : au lit !' },
      { t: 'choix', img: 'lit', txt: 'Qui a bien dormi ?',
        options: [{ img: 'forme', mot: 'Je suis en forme', ok: 1 }, { img: 'fatigue', mot: 'Je bâille tout le temps', aide: 'Lui, il bâille : il n’a pas assez dormi. Quand on a bien dormi, on est en forme.' },
          { img: 'pasbon', mot: 'Je suis grognon', aide: 'Lui, il est grognon : il n’a pas assez dormi. Quand on a bien dormi, on est en forme.' }],
        savoir: 'Quand j’ai bien dormi, je suis en forme pour jouer.' },
      { t: 'tri', txt: 'Bon ou pas bon pour bien dormir ?', bacs: BON, n: 4, items: [
        { img: 'livre', mot: 'Écouter une histoire', bac: 'oui', aide: 'Une histoire, c’est calme : c’est très bien pour s’endormir.' },
        { img: ['tablette', 'lit'], mot: 'Un écran dans le lit', bac: 'non', aide: 'L’écran empêche de s’endormir. Pas d’écran dans le lit.' },
        { img: 'doudou', mot: 'Un câlin à son doudou', bac: 'oui', aide: 'Un câlin au doudou, c’est doux et calme : très bien pour dormir.' },
        { img: ['bonbon', 'lit'], mot: 'Des bonbons au lit', bac: 'non', aide: 'Les dents sont brossées : au lit, plus de bonbons. Le sucre resterait collé aux dents toute la nuit.' },
        { img: 'pyjama', mot: 'Se coucher tôt', bac: 'oui', aide: 'Se coucher tôt, c’est très bien : le corps a besoin de beaucoup dormir.' }
      ], savoir: 'Le soir : du calme, une histoire, et pas d’écran.' }
    ]
  });
  M[4].push({
    id: 'bouger', titre: 'Je bouge, je bois', ico: 'ballon', teinte: '#d3f3e4',
    retenir: 'Je bouge tous les jours et je bois de l’eau.',
    manches: [
      { t: 'choix', img: 'courir', txt: 'Tu as couru, tu as soif. Que bois-tu ?',
        options: [{ img: 'verre', mot: 'De l’eau', ok: 1 }, { img: 'soda', mot: 'Un soda', aide: 'Le soda est très sucré. Quand on a soif, la meilleure boisson, c’est l’eau.' },
          { img: 'bonbon', mot: 'Un bonbon', aide: 'Un bonbon ne donne pas à boire. Quand on a soif, on boit de l’eau.' }, { img: 'gateau', mot: 'Un gâteau', aide: 'Un gâteau ne donne pas à boire. Quand on a soif, on boit de l’eau.' }],
        savoir: 'Quand j’ai soif, je bois de l’eau.' },
      { t: 'tri', txt: 'Est-ce que ça fait bouger ?', dire: 'Est-ce que ça fait bouger le corps ? Bon, ou pas bon pour bouger ?', bacs: BON, n: 4, items: [
        { img: 'ballon', mot: 'Jouer au ballon', bac: 'oui', aide: 'Jouer au ballon fait bouger tout le corps : c’est très bien.' },
        { img: ['velo', 'casque'], mot: 'Faire du vélo avec un casque', bac: 'oui', aide: 'Le vélo fait bouger les jambes. Et avec le casque, la tête est protégée.' },
        { img: 'ecran', mot: 'Rester toute la journée devant l’écran', bac: 'non', aide: 'Devant l’écran, le corps ne bouge pas. Un petit moment, pas toute la journée.' },
        { img: 'courir', mot: 'Courir dehors', bac: 'oui', aide: 'Courir dehors, c’est très bien pour le cœur et les muscles.' },
        { img: ['tablette', 'lit'], mot: 'Regarder la tablette dans son lit', bac: 'non', aide: 'Avec la tablette dans le lit, le corps ne bouge pas du tout.' },
        { img: ['courir', 'forme'], mot: 'Jouer à chat avec les copains', bac: 'oui', aide: 'À chat, on court et on rit : tout le corps bouge, c’est très bien.' }
      ], savoir: 'Courir, sauter, pédaler : mon corps aime bouger tous les jours.' },
      { t: 'ordre', txt: 'Dans l’ordre !', dire: 'Regarde l’histoire et touche les images dans l’ordre.',
        cartes: [{ img: 'courir', mot: 'Je cours' }, { img: 'soleil', mot: 'J’ai chaud et soif' }, { img: 'gourde', mot: 'Je bois de l’eau' }],
        savoir: 'Quand je bouge, j’ai chaud : je bois de l’eau.' },
      { t: 'choix', img: 'velo', txt: 'Tu fais du vélo. Que mets-tu sur ta tête ?',
        options: [{ img: 'bonnet', mot: 'Un bonnet', aide: 'Le bonnet tient chaud, mais il ne protège pas si on tombe. À vélo, on met un casque.' }, { img: 'casque', mot: 'Un casque', ok: 1 },
          { img: 'chapeau', mot: 'Un chapeau de soleil', aide: 'Le chapeau protège du soleil, mais pas si on tombe. À vélo, on met un casque.' }],
        savoir: 'À vélo, je mets toujours mon casque.' }
    ]
  });
  M[4].push({
    id: 'manger', titre: 'Miam, bien manger', ico: 'pomme', teinte: '#ffe2c2',
    retenir: 'Des fruits et des légumes tous les jours. Les bonbons, c’est de temps en temps.',
    manches: [
      { t: 'choix', img: 'bon', txt: 'Trouve le fruit !',
        options: [{ img: 'pain', mot: 'Le pain', aide: 'Ça, c’est du pain. Le fruit, c’est la pomme : elle pousse sur un arbre.' }, { img: 'pomme', mot: 'La pomme', ok: 1 }, { img: 'fromage', mot: 'Le fromage', aide: 'Ça, c’est du fromage. Le fruit, c’est la pomme.' }],
        savoir: 'La pomme est un fruit.' },
      { t: 'choix', img: 'bon', txt: 'Trouve le légume !',
        options: [{ img: 'carotte', mot: 'La carotte', ok: 1 }, { img: 'gateau', mot: 'Le gâteau', aide: 'Ça, c’est un gâteau. Le légume, c’est la carotte.' }, { img: 'oeuf', mot: 'L’œuf', aide: 'Ça, c’est un œuf. Le légume, c’est la carotte : elle pousse dans la terre.' }],
        savoir: 'La carotte est un légume.' },
      { t: 'tri', txt: 'Tous les jours, ou de temps en temps ?', bacs: JOURS, n: 5, items: [
        { img: 'pomme', mot: 'Des fruits', bac: 'oui', aide: 'Les fruits, on en mange tous les jours.' },
        { img: 'brocoli', mot: 'Des légumes', bac: 'oui', aide: 'Les légumes, on en mange tous les jours.' },
        { img: 'bonbon', mot: 'Des bonbons', bac: 'non', aide: 'Les bonbons sont pleins de sucre : c’est seulement de temps en temps.' },
        { img: 'verre', mot: 'De l’eau', bac: 'oui', aide: 'L’eau, on en boit tous les jours, autant qu’on veut.' },
        { img: 'soda', mot: 'Du soda', bac: 'non', aide: 'Le soda est très sucré : c’est seulement de temps en temps.' },
        { img: 'chips', mot: 'Des chips', bac: 'non', aide: 'Les chips sont grasses et salées : c’est seulement de temps en temps.' },
        { img: 'pain', mot: 'Du pain', bac: 'oui', aide: 'Le pain donne de l’énergie : on peut en manger tous les jours.' }
      ], savoir: 'Fruits, légumes et eau : tous les jours. Bonbons, soda et chips : de temps en temps.' },
      { t: 'ordre', txt: 'Le repas, dans l’ordre !', dire: 'C’est l’heure du dîner. Que fait-on, dans l’ordre ?',
        cartes: [{ img: 'mainsMousse', mot: 'Je lave mes mains' }, { img: 'pates', mot: 'Je mange' }, { img: 'brosse', mot: 'Je brosse mes dents' }],
        savoir: 'Je lave mes mains, je mange, puis je brosse mes dents.' }
    ]
  });
  M[4].push({
    id: 'soleil', titre: 'Attention, soleil !', ico: 'soleil', teinte: '#fff0b8',
    retenir: 'Au soleil : chapeau, lunettes, tee-shirt, crème, et je joue à l’ombre.',
    manches: [
      { t: 'frotte', modele: 'creme', txt: 'Étale la crème partout !', dire: 'Le soleil tape fort. Étale la crème solaire sur tous les ronds.', savoir: 'La crème protège la peau. Un adulte en remet souvent.' },
      { t: 'choix', img: 'soleil', txt: 'Le soleil tape. Que mets-tu sur ta tête ?',
        options: [{ img: 'bonnet', mot: 'Un bonnet de laine', aide: 'Le bonnet de laine, c’est pour l’hiver. Au soleil, on met un chapeau.' }, { img: 'chapeau', mot: 'Un chapeau', ok: 1 },
          { img: 'casque', mot: 'Un casque de vélo', aide: 'Le casque, c’est pour le vélo. Au soleil, on met un chapeau : il fait de l’ombre sur le visage.' }],
        savoir: 'Au soleil, je mets un chapeau.' },
      { t: 'choix', img: 'soleil', txt: 'Il fait très chaud. Que fais-tu ?',
        options: [{ img: 'parasol', mot: 'Je joue à l’ombre', ok: 1 }, { img: 'pleinSoleil', mot: 'Je joue en plein soleil', aide: 'En plein soleil, la peau brûle : ça fait un coup de soleil. On joue à l’ombre.' },
          { img: 'tshirt', mot: 'J’enlève mon tee-shirt', aide: 'Le tee-shirt protège la peau du soleil : on le garde. Et on joue à l’ombre.' }],
        savoir: 'Quand le soleil tape, je joue à l’ombre.' },
      { t: 'tri', txt: 'Bon ou pas bon au soleil ?', bacs: BON, n: 5, items: [
        { img: 'chapeau', mot: 'Mettre un chapeau', bac: 'oui', aide: 'Le chapeau protège la tête et le visage : c’est très bien.' },
        { img: 'lunettes', mot: 'Mettre des lunettes de soleil', bac: 'oui', aide: 'Les lunettes de soleil protègent les yeux : c’est très bien.' },
        { img: 'pleinSoleil', mot: 'Rester en plein soleil sans rien', bac: 'non', aide: 'Sans protection, le soleil brûle la peau. On se protège.' },
        { img: 'tshirt', mot: 'Garder son tee-shirt', bac: 'oui', aide: 'Le tee-shirt protège la peau du soleil : c’est très bien.' },
        { img: 'gourde', mot: 'Boire de l’eau', bac: 'oui', aide: 'Quand il fait chaud, on boit souvent de l’eau : c’est très bien.' },
        { img: 'parasol', mot: 'Jouer à l’ombre', bac: 'oui', aide: 'À l’ombre, le soleil ne brûle pas la peau : c’est très bien.' },
        { img: 'creme', mot: 'Mettre de la crème solaire', bac: 'oui', aide: 'La crème solaire protège la peau : c’est très bien. Un adulte en remet souvent.' },
        { img: ['pleinSoleil', 'fatigue'], mot: 'Jouer longtemps au soleil sans boire', bac: 'non', aide: 'Au soleil, le corps a très chaud et il a besoin d’eau. On boit souvent et on va à l’ombre.' }
      ], savoir: 'Chapeau, lunettes, tee-shirt, crème, de l’ombre et de l’eau.' }
    ]
  });
  M[4].push({
    id: 'bobos', titre: 'Les petits bobos', ico: 'pansement', teinte: '#ffd9cf',
    retenir: 'Quand je me fais mal, je préviens tout de suite un adulte. Je ne touche jamais tout seul aux médicaments ni aux produits de la maison.',
    manches: [
      { t: 'choix', img: 'genou', txt: 'Tu es tombé, ton genou fait mal. Que fais-tu ?',
        options: [{ img: 'ballon', mot: 'Je continue à jouer', aide: 'Le bobo a besoin d’être nettoyé. On va d’abord voir un adulte.' }, { img: 'prevenir', mot: 'Je préviens un adulte', ok: 1 },
          { img: 'doudou', mot: 'Je me cache', aide: 'Il ne faut pas se cacher : un adulte peut t’aider. On va le voir tout de suite.' }, { img: 'mainsSales', mot: 'Je frotte avec ma main', aide: 'La main est pleine de microbes : on ne touche pas le bobo. On va voir un adulte.' }],
        savoir: 'Un bobo ? Je préviens tout de suite un adulte.' },
      { t: 'ordre', txt: 'Soigner un bobo, dans l’ordre !', dire: 'Comment on soigne un petit bobo ? Touche les images dans l’ordre.',
        cartes: [{ img: 'prevenir', mot: 'Je préviens un adulte' }, { img: 'rincer', mot: 'On nettoie à l’eau et au savon' }, { img: 'pansement', mot: 'Un pansement' }],
        savoir: 'On prévient un adulte, on nettoie à l’eau et au savon, puis un pansement.' },
      { t: 'choix', img: 'mouchoir', txt: 'Ton nez saigne un peu. Comment mets-tu ta tête ?', dire: 'Ton nez saigne un peu. Tu préviens un adulte. Et comment mets-tu ta tête ?',
        options: [{ img: 'nezAvant', mot: 'En avant, et je pince mon nez', ok: 1 }, { img: 'nezArriere', mot: 'En arrière', aide: 'Pas en arrière : ça coule dans la gorge. On penche la tête en avant et on pince le nez.' },
          { img: 'lit', mot: 'Je m’allonge', aide: 'Pas allongé : ça coule dans la gorge. On s’assoit, la tête en avant, et on pince le nez.' }],
        savoir: 'Nez qui saigne : assis, la tête en avant, je pince mon nez. Et je préviens un adulte.' },
      { t: 'choix', img: 'plat', txt: 'Aïe, tu t’es brûlé le doigt ! Que fais-tu vite ?', dire: 'Aïe, tu as touché quelque chose de chaud, ton doigt brûle ! Que fais-tu vite ?',
        options: [{ img: 'glacon', mot: 'Un glaçon', aide: 'Pas de glaçon : c’est trop froid, ça abîme la peau. On met le doigt sous l’eau fraîche.' }, { img: 'eauFraiche', mot: 'Sous l’eau fraîche', ok: 1 }, { img: 'doudou', mot: 'Je me cache', aide: 'Il ne faut pas se cacher. On met le doigt sous l’eau fraîche et on appelle un adulte.' }],
        savoir: 'Une brûlure : vite sous l’eau fraîche, longtemps, et j’appelle un adulte.' },
      { t: 'tri', txt: 'Bon ou pas bon pour un bobo ?', bacs: BON, n: 4, items: [
        { img: 'prevenir', mot: 'Prévenir un adulte', bac: 'oui', aide: 'Prévenir un adulte, c’est toujours la bonne idée.' },
        { img: ['mainsSales', 'genou'], mot: 'Toucher le bobo avec les mains sales', bac: 'non', aide: 'Les mains sales mettent des microbes dans le bobo. On ne touche pas.' },
        { img: 'pansement', mot: 'Mettre un pansement propre', bac: 'oui', aide: 'Un pansement propre protège le bobo : c’est très bien. Un adulte t’aide à le mettre.' },
        { img: 'rincer', mot: 'Nettoyer à l’eau et au savon', bac: 'oui', aide: 'L’eau et le savon nettoient le bobo : c’est très bien.' },
        { img: 'glacon', mot: 'Un glaçon sur une brûlure', bac: 'non', aide: 'Pas de glaçon sur une brûlure : c’est trop froid pour la peau. On la met sous l’eau fraîche.' },
        { img: 'eauFraiche', mot: 'Une brûlure sous l’eau fraîche', bac: 'oui', aide: 'L’eau fraîche calme la brûlure : c’est très bien. Et on appelle un adulte.' }
      ], savoir: 'Un bobo se nettoie, se protège, et on le montre à un adulte.' },
      { t: 'choix', img: 'sirop', txt: 'Tu es malade. Qui peut te donner un médicament ?',
        options: [{ img: ['adulte', 'soignant'], mot: 'Un adulte de ma famille ou un docteur', ok: 1 }, { img: 'forme', mot: 'Un copain', aide: 'Ton copain est un enfant, comme toi. Un médicament, c’est un adulte de la famille ou un docteur qui le donne.' },
          { img: 'medicament', mot: 'Personne, je le prends tout seul', aide: 'Jamais tout seul. Un médicament, c’est un adulte de la famille ou un docteur qui le donne.' }],
        savoir: 'Un médicament, c’est un adulte de ma famille ou un docteur qui me le donne.' },
      { t: 'tri', txt: 'Peux-tu y toucher tout seul ?', dire: 'Peux-tu y toucher tout seul ? Si oui, touche le rond vert. Si c’est jamais tout seul, touche le rond orange.', bacs: TOUCHER, n: 5, items: [
        { img: 'medicament', mot: 'Des médicaments de toutes les couleurs', bac: 'non', aide: 'On dirait des bonbons, mais ce sont des médicaments. On n’y touche jamais tout seul.' },
        { img: 'lessive', mot: 'De la lessive en petits coussins', bac: 'non', aide: 'C’est joli comme un bonbon, mais c’est du savon pour le linge. On n’y touche jamais tout seul.' },
        { img: 'menager', mot: 'Le produit pour nettoyer', bac: 'non', aide: 'Ce produit nettoie la maison. Il peut faire mal à la peau et au ventre : on n’y touche jamais tout seul.' },
        { img: 'sirop', mot: 'Une bouteille de sirop pour la toux', bac: 'non', aide: 'Même s’il sent bon, ce sirop est un médicament. On n’y touche jamais tout seul.' },
        { img: 'doudou', mot: 'Mon doudou', bac: 'oui', aide: 'Ton doudou, tu peux le prendre quand tu veux : il est tout doux.' },
        { img: 'ballon', mot: 'Mon ballon', bac: 'oui', aide: 'Le ballon est un jouet : tu peux y toucher.' },
        { img: 'livre', mot: 'Mon livre', bac: 'oui', aide: 'Ton livre, tu peux le prendre et tourner les pages.' }
      ], savoir: 'Même si ça ressemble à un bonbon, je n’y touche pas : je demande à un adulte.' }
    ]
  });
  M[4].push({
    id: 'secours', titre: 'J’appelle à l’aide', ico: 'telephone', teinte: '#d6f3ee',
    retenir: 'Si quelqu’un est en danger, je préviens un adulte. Les secours : le 15, le 18 ou le 112.',
    manches: [
      { t: 'choix', img: 'genou', txt: 'Ton copain s’est fait très mal. Que fais-tu ?',
        options: [{ img: 'prevenir', mot: 'Je cours prévenir un adulte', ok: 1 }, { img: 'ballon', mot: 'Je continue à jouer', aide: 'Ton copain a besoin d’aide. On va vite prévenir un adulte.' },
          { img: 'blague', mot: 'Je rigole', aide: 'Ce n’est pas drôle : ton copain a mal. On va vite prévenir un adulte.' }, { img: 'doudou', mot: 'Je me cache', aide: 'Il ne faut pas se cacher : ton copain a besoin d’aide. On va vite prévenir un adulte.' }],
        savoir: 'Quelqu’un s’est fait mal ? Je préviens vite un adulte.' },
      { t: 'appel', numero: '15', guide: 1, img: 'samu', txt: 'Appelle les docteurs : le 1, puis le 5.', dire: 'S’il n’y a aucun adulte pour aider, on peut appeler les docteurs des secours. Tape le 1, puis le 5, puis le bouton vert.',
        savoir: 'Le 15, ce sont les docteurs des secours.' },
      { t: 'appel', numero: '18', guide: 1, img: 'pompiers', txt: 'Appelle les pompiers : le 1, puis le 8.', dire: 'Pour appeler les pompiers, tape le 1, puis le 8, puis le bouton vert.',
        savoir: 'Le 18, ce sont les pompiers.' },
      { t: 'choix', img: ['medicament', 'menager'], txt: 'Oh ! Tu as avalé quelque chose qui n’est pas à manger. Que fais-tu ?',
        options: [{ img: 'doudou', mot: 'Je me cache', aide: 'Il ne faut pas se cacher. Dis-le tout de suite à un adulte : il va t’aider, et tu ne seras pas grondé.' }, { img: 'prevenir', mot: 'Je le dis tout de suite à un adulte', ok: 1 },
          { img: 'ballon', mot: 'Je vais jouer sans rien dire', aide: 'Il faut le dire, même si tu n’as pas mal. Un adulte va t’aider, et tu ne seras pas grondé.' }],
        savoir: 'Si j’ai avalé un médicament ou un produit, je le dis tout de suite. Je ne serai pas grondé.' },
      { t: 'choix', img: 'telephone', txt: 'Au téléphone des secours, que dis-tu ?',
        options: [{ img: 'blague', mot: 'Une blague', aide: 'Les secours, ce n’est pas pour jouer. On dit son nom et où on est.' }, { img: 'nomMaison', mot: 'Mon nom et où je suis', ok: 1 },
          { img: 'telephone', mot: 'Rien, je raccroche vite', aide: 'Il ne faut pas raccrocher : les secours doivent savoir qui tu es et où tu es.' }],
        savoir: 'Je dis mon nom et où je suis. Je ne raccroche pas.' },
      { t: 'appel', numero: '112', guide: 1, img: 'europe', txt: 'Le numéro qui marche partout en Europe : 1, 1, 2.', dire: 'Il y a aussi un numéro qui marche partout en Europe. Tape le 1, encore le 1, puis le 2, puis le bouton vert.',
        savoir: 'Le 112 marche partout en Europe. On appelle seulement quand c’est grave, jamais pour jouer.' }
    ]
  });

  /* ═════════════════════════ 7 ANS ═════════════════════════ */
  M[7].push({
    id: 'mains', titre: 'La chasse aux microbes', ico: 'microbe', teinte: '#dff5c9',
    retenir: 'Je me lave les mains à l’eau et au savon pendant 30 secondes : avant de manger, après les toilettes, après m’être mouché et en rentrant à la maison. J’éternue dans mon coude. Et le vaccin apprend à mon corps à reconnaître un microbe avant de le rencontrer.',
    manches: [
      { t: 'frotte', modele: 'mains', mots: 1, txt: 'Les microbes sont minuscules : on ne les voit pas, mais ils se cachent partout sur les mains. Frotte chaque endroit avec le savon.', savoir: 'Paumes, dos des mains, entre les doigts, pouces, ongles et poignets : on frotte partout, pendant environ 30 secondes.' },
      { t: 'ordre', txt: 'Remets le lavage des mains dans l’ordre.',
        cartes: [{ img: 'robinet', mot: 'Je mouille mes mains' }, { img: 'savon', mot: 'Je prends du savon' }, { img: 'mainsMousse', mot: 'Je frotte partout, 30 secondes' }, { img: 'rincer', mot: 'Je rince sous l’eau' }, { img: 'serviette', mot: 'Je sèche avec une serviette propre' }],
        aide: 'Pense à ce que tu fais devant le lavabo : l’eau d’abord, le savon ensuite, et la serviette tout à la fin.',
        savoir: 'Le savon décroche les microbes, l’eau les emporte. Bien sécher compte aussi : les microbes aiment les mains humides.' },
      { t: 'tri', txt: 'Vrai ou faux ?', bacs: VRAI, n: 5, items: [
        { img: 'microbe', mot: 'Les microbes sont si petits qu’on ne peut pas les voir avec nos yeux.', bac: 'oui', aide: 'C’est vrai : il faut un microscope pour les voir. Des mains qui ont l’air propres peuvent en porter beaucoup.' },
        { img: 'robinet', mot: 'Passer ses mains sous l’eau, sans savon, suffit.', bac: 'non', aide: 'C’est faux : sans savon, beaucoup de microbes restent accrochés à la peau. Le savon les décroche.' },
        { img: 'mainsMousse', mot: 'Il faut frotter ses mains environ 30 secondes.', bac: 'oui', aide: 'C’est vrai : 30 secondes, le temps de compter tranquillement jusqu’à 30.' },
        { img: 'yaourt', mot: 'Tous les microbes rendent malade.', bac: 'non', aide: 'C’est faux : beaucoup de microbes sont utiles. Certains aident à digérer, d’autres servent à fabriquer le yaourt.' },
        { img: 'coude', mot: 'Quand j’éternue, c’est mieux dans mon coude que dans ma main.', bac: 'oui', aide: 'C’est vrai : la main touche ensuite les poignées, les jouets, les copains. Le coude ne touche presque rien.' },
        { img: 'mouchoir', mot: 'Un mouchoir en papier peut servir toute la journée.', bac: 'non', aide: 'C’est faux : il est plein de microbes. On le jette après s’être mouché, puis on se lave les mains.' }
      ], savoir: 'Le savon et 30 secondes de frottage : voilà ce qui chasse les microbes qui rendent malade.' },
      { t: 'choix', img: 'maison', txt: 'Tu rentres de l’école et ton goûter t’attend sur la table. Que fais-tu ?',
        options: [
          { img: 'pain', mot: 'Je goûte tout de suite, j’ai trop faim', aide: 'À l’école, tes mains ont touché des tables, des ballons, des poignées. Les microbes iraient droit dans ta bouche avec le goûter.' },
          { img: 'mainsMousse', mot: 'Je me lave les mains, puis je goûte', ok: 1 },
          { img: 'serviette', mot: 'J’essuie mes mains sur mon pantalon', aide: 'Essuyer ne suffit pas : les microbes restent sur la peau. Il faut de l’eau et du savon.' }
        ], savoir: 'En rentrant à la maison et avant de manger : on se lave les mains.' },
      { t: 'choix', img: 'microbe', txt: 'Tu sens que tu vas éternuer et tu n’as pas de mouchoir. Que fais-tu ?',
        options: [
          { img: 'mainsSales', mot: 'J’éternue dans ma main', aide: 'Ta main touchera ensuite tout ce qui t’entoure et y déposera les microbes. Mieux vaut le coude.' },
          { img: 'coude', mot: 'J’éternue dans le pli de mon coude', ok: 1 },
          { img: 'forme', mot: 'J’éternue en l’air, loin de moi', aide: 'Un éternuement envoie des gouttelettes pleines de microbes jusqu’à plusieurs mètres. On le bloque avec le coude.' }
        ], savoir: 'J’éternue et je tousse dans mon coude ou dans un mouchoir en papier, que je jette.' },
      { t: 'ordre', txt: 'À quoi sert un vaccin ? Remets l’histoire dans l’ordre.',
        cartes: [{ img: 'soignant', mot: 'Un soignant me fait un vaccin' }, { img: 'microbeDort', mot: 'Le vaccin montre à mon corps un microbe sans danger' }, { img: 'loupe', mot: 'Mon corps apprend à le reconnaître' }, { img: 'microbe', mot: 'Plus tard, le vrai microbe arrive' }, { img: 'bouclier', mot: 'Mon corps le reconnaît et se défend vite' }],
        aide: 'Le vaccin vient en premier : le corps s’entraîne d’abord, et le vrai microbe n’arrive que plus tard.',
        savoir: 'Le vaccin est un entraînement : il apprend au corps à reconnaître un microbe avant de le rencontrer. Le jour venu, le corps se défend plus vite et mieux.' }
    ]
  });
  M[7].push({
    id: 'dents', titre: 'Stop aux caries', ico: 'carie', teinte: '#d6f0ff',
    retenir: 'Je me brosse les dents 2 fois par jour, matin et soir, pendant 2 minutes, avec un dentifrice au fluor adapté à mon âge. Après le brossage du soir, seulement de l’eau. Le dentiste : une fois par an.',
    manches: [
      { t: 'ordre', txt: 'Comment une carie arrive-t-elle ? Remets l’histoire dans l’ordre.',
        cartes: [{ img: 'bonbon', mot: 'Je mange ou je bois du sucré' }, { img: 'microbe', mot: 'Les bactéries de ma bouche mangent ce sucre' }, { img: 'dent', mot: 'Elles fabriquent un acide qui attaque la dent' }, { img: 'carie', mot: 'Un trou se creuse : c’est une carie' }],
        aide: 'Tout commence par le sucre. Ce sont ensuite les bactéries, des microbes de la bouche, qui s’en nourrissent.',
        savoir: 'Sucre + bactéries = acide. Se brosser les dents enlève les bactéries et les restes de sucre.' },
      { t: 'frotte', modele: 'dents', txt: 'La plaque dentaire est une pellicule collante pleine de bactéries. Brosse chaque dent, en haut et en bas, jusqu’au fond.', savoir: 'Un vrai brossage dure 2 minutes : le dessus, l’extérieur et l’intérieur de toutes les dents.' },
      { t: 'choix', img: 'brosse', txt: 'Quelle quantité de dentifrice faut-il sur la brosse ?',
        options: [
          { img: 'grosDentifrice', mot: 'Un gros boudin sur toute la brosse', aide: 'C’est beaucoup trop : on risque d’en avaler. La taille d’un petit pois suffit pour bien nettoyer.' },
          { img: 'petitPois', mot: 'La taille d’un petit pois', ok: 1 },
          { img: 'verre', mot: 'Aucun, l’eau suffit', aide: 'Le dentifrice contient du fluor, qui rend l’émail des dents plus solide. L’eau seule ne protège pas autant.' }
        ], savoir: 'Un petit pois de dentifrice au fluor, adapté à ton âge, sur une brosse souple.' },
      { t: 'tri', txt: 'Vrai ou faux ?', bacs: VRAI, n: 5, items: [
        { img: 'matinSoir', mot: 'On se brosse les dents 2 fois par jour, pendant 2 minutes.', bac: 'oui', aide: 'C’est vrai : le matin et le soir, 2 minutes à chaque fois.' },
        { img: ['brosse', 'soda'], mot: 'Après le brossage du soir, je peux boire un jus de fruits.', bac: 'non', aide: 'C’est faux : le sucre du jus resterait sur les dents toute la nuit. Après le brossage du soir, on ne boit que de l’eau.' },
        { img: 'carie', mot: 'On va chez le dentiste seulement quand on a mal.', bac: 'non', aide: 'C’est faux : on y va une fois par an, même sans douleur. Une petite carie se soigne bien mieux qu’une grosse.' },
        { img: 'brosse', mot: 'On change de brosse à dents environ tous les 3 mois.', bac: 'oui', aide: 'C’est vrai : au bout de 3 mois, les poils sont écrasés et nettoient mal.' },
        { img: 'dent', mot: 'Les dents de lait vont tomber : pas besoin d’en prendre soin.', bac: 'non', aide: 'C’est faux : une carie sur une dent de lait fait mal et peut abîmer la dent définitive qui pousse dessous.' },
        { img: 'bonbon', mot: 'Grignoter du sucré toute la journée abîme plus les dents qu’un dessert à la fin du repas.', bac: 'oui', aide: 'C’est vrai : à chaque grignotage sucré, les bactéries refabriquent de l’acide. Mieux vaut un dessert au repas.' }
      ], savoir: 'Deux brossages de 2 minutes par jour, peu de grignotage sucré, et une visite chez le dentiste chaque année.' },
      { t: 'choix', img: 'lit', txt: 'Tu t’es brossé les dents, tu es au lit, et tu as un peu faim. Que fais-tu ?',
        options: [
          { img: 'gateau', mot: 'Je mange un biscuit, ce n’est pas grand-chose', aide: 'La nuit, on fabrique moins de salive pour nettoyer la bouche : le sucre du biscuit attaquerait tes dents pendant des heures.' },
          { img: 'verre', mot: 'Je bois un peu d’eau et j’attends le petit-déjeuner', ok: 1 },
          { img: 'lait', mot: 'Je bois un verre de lait', aide: 'Le lait contient un sucre, le lactose. Après le brossage du soir, seule l’eau est sans danger pour les dents.' }
        ], savoir: 'Après le brossage du soir : seulement de l’eau. Si tu as vraiment faim, dis-le à un adulte, et brosse-toi les dents ensuite.' }
    ]
  });
  M[7].push({
    id: 'dodo', titre: 'Les secrets du sommeil', ico: 'lune', teinte: '#e3dcff',
    retenir: 'À 7 ans, il faut dormir environ 10 heures par nuit (entre 9 et 11). Pas d’écran avant de dormir, et des heures de coucher régulières.',
    manches: [
      { t: 'choix', img: 'dormir', txt: 'Combien d’heures un enfant de 7 ans a-t-il besoin de dormir chaque nuit ?',
        options: [
          { gros: '6 h', mot: 'Environ 6 heures', aide: 'C’est bien trop peu : même les adultes ont besoin de plus. À ton âge, il faut entre 9 et 11 heures.' },
          { gros: '10 h', mot: 'Environ 10 heures', ok: 1 },
          { gros: '15 h', mot: 'Environ 15 heures', aide: 'C’est le sommeil d’un bébé. À 7 ans, il faut entre 9 et 11 heures par nuit.' }
        ], savoir: 'Entre 6 et 12 ans, on a besoin de 9 à 11 heures de sommeil par nuit.' },
      { t: 'tri', txt: 'Que se passe-t-il pendant le sommeil ? Vrai ou faux ?', bacs: VRAI, n: 5, items: [
        { img: 'dormir', mot: 'Pendant que je dors, mon corps fabrique de quoi grandir.', bac: 'oui', aide: 'C’est vrai : l’hormone de croissance est surtout fabriquée pendant le sommeil profond.' },
        { img: 'livre', mot: 'La nuit, mon cerveau range ce que j’ai appris dans la journée.', bac: 'oui', aide: 'C’est vrai : pendant le sommeil, le cerveau trie et fixe les souvenirs. On retient mieux ses leçons.' },
        { img: 'fatigue', mot: 'Quand je dors peu, je me concentre mieux à l’école.', bac: 'non', aide: 'C’est faux : la fatigue rend distrait et grognon, et on apprend moins bien.' },
        { img: 'microbe', mot: 'Bien dormir aide mon corps à se défendre contre les microbes.', bac: 'oui', aide: 'C’est vrai : pendant le sommeil, les défenses du corps se renforcent.' },
        { img: 'lit', mot: 'Quand je dors, mon cerveau s’éteint complètement.', bac: 'non', aide: 'C’est faux : le cerveau travaille toute la nuit. C’est même là que naissent les rêves.' },
        { img: 'matinSoir', mot: 'Se coucher à peu près à la même heure chaque soir aide à s’endormir.', bac: 'oui', aide: 'C’est vrai : le corps a une horloge intérieure, qui aime les habitudes.' }
      ], savoir: 'Pendant le sommeil, on grandit, on range sa mémoire et on renforce ses défenses.' },
      { t: 'choix', img: 'matinSoir', txt: 'Demain, tu te lèves à 7 heures pour l’école. Pour dormir 10 heures, à quelle heure dois-tu t’endormir ?',
        options: [
          { gros: '20 h', mot: 'À 20 heures', aide: 'De 20 heures à 7 heures, cela fait 11 heures : c’est très bien aussi, mais on cherche 10 heures tout juste.' },
          { gros: '21 h', mot: 'À 21 heures', ok: 1 },
          { gros: '23 h', mot: 'À 23 heures', aide: 'De 23 heures à 7 heures, cela ne fait que 8 heures. Compte : de 21 heures à 7 heures, il y a 10 heures.' }
        ], savoir: 'De 21 heures à 7 heures : 3 heures jusqu’à minuit, plus 7 heures, cela fait 10 heures de sommeil.' },
      { t: 'ordre', txt: 'Prépare une bonne soirée avant l’école : remets-la dans l’ordre.',
        cartes: [{ img: 'pates', mot: 'Je dîne' }, { img: 'brosse', mot: 'Après le repas, je me brosse les dents' }, { img: 'pyjama', mot: 'Je me glisse dans mon lit' }, { img: 'livre', mot: 'Au lit, je lis une histoire' }, { img: 'dormir', mot: 'J’éteins la lumière et je dors' }],
        aide: 'Les dents se brossent après le repas, et l’histoire se lit une fois au lit, juste avant d’éteindre.',
        savoir: 'Les écrans s’éteignent au moins une heure avant de dormir : leur lumière fait croire au cerveau qu’il fait encore jour.' },
      { t: 'choix', img: 'tablette', txt: 'Il est l’heure de dormir, mais tu veux finir ta partie sur la tablette. Que fais-tu ?',
        options: [
          { img: ['tablette', 'lit'], mot: 'Je finis ma partie sous la couette', aide: 'La lumière de l’écran et l’excitation du jeu retardent le sommeil. Demain, tu serais fatigué toute la journée.' },
          { img: 'livre', mot: 'J’éteins, et je finirai demain', ok: 1 },
          { img: 'bonbon', mot: 'Je mange un bonbon pour me consoler', aide: 'Tes dents sont brossées : le sucre y resterait collé toute la nuit. Et la partie peut attendre demain.' }
        ], savoir: 'Le jeu sera encore là demain. Le sommeil perdu, lui, ne se rattrape pas facilement.' }
    ]
  });
  M[7].push({
    id: 'bouger', titre: 'Bouger et boire', ico: 'velo', teinte: '#d3f3e4',
    retenir: 'Je bouge au moins 1 heure par jour. L’eau est la seule boisson indispensable : j’en bois toute la journée, et davantage quand il fait chaud ou que je fais du sport.',
    manches: [
      { t: 'choix', img: 'courir', txt: 'Combien de temps un enfant de ton âge devrait-il bouger chaque jour ?',
        options: [
          { gros: '10 min', mot: 'Au moins 10 minutes', aide: 'C’est trop peu pour le cœur, les muscles et les os. Il faut au moins 1 heure par jour.' },
          { gros: '1 h', mot: 'Au moins 1 heure', ok: 1 },
          { gros: '1 fois', mot: 'Une fois par semaine suffit', aide: 'Le corps a besoin de bouger tous les jours : au moins 1 heure, même en plusieurs fois.' }
        ], savoir: 'Au moins 1 heure d’activité par jour : marcher, courir, jouer, pédaler, danser… tout compte.' },
      { t: 'tri', txt: 'Vrai ou faux ?', bacs: VRAI, n: 5, items: [
        { img: 'ballon', mot: 'Seul le sport en club compte comme activité physique.', bac: 'non', aide: 'C’est faux : aller à l’école à pied, jouer à chat, monter les escaliers, tout cela compte aussi.' },
        { img: 'verre', mot: 'L’eau est la seule boisson dont le corps a vraiment besoin.', bac: 'oui', aide: 'C’est vrai : l’eau est la seule boisson indispensable. On peut en boire à volonté.' },
        { img: 'gourde', mot: 'Il vaut mieux attendre d’avoir très soif pour boire.', bac: 'non', aide: 'C’est faux : quand on a très soif, le corps manque déjà d’eau. On boit un peu tout au long de la journée.' },
        { img: 'soleil', mot: 'Quand il fait chaud ou que je fais du sport, je dois boire plus.', bac: 'oui', aide: 'C’est vrai : en transpirant, le corps perd de l’eau. Il faut la remplacer.' },
        { img: 'soda', mot: 'Une canette de soda contient à peu près 6 ou 7 morceaux de sucre.', bac: 'oui', aide: 'C’est vrai : environ 35 grammes de sucre dans une canette. C’est pour cela que le soda reste pour de rares occasions.' },
        { img: 'ecran', mot: 'Rester assis longtemps devant un écran ne change rien pour le corps.', bac: 'non', aide: 'C’est faux : le corps a besoin de bouger souvent. On se lève et on s’active régulièrement.' },
        { img: ['velo', 'casque'], mot: 'À vélo, à trottinette ou en rollers, je mets un casque.', bac: 'oui', aide: 'C’est vrai : le casque protège la tête en cas de chute. En France, il est obligatoire à vélo pour les enfants de moins de 12 ans.' }
      ], savoir: 'Bouger tous les jours, s’asseoir moins longtemps, et boire de l’eau sans attendre la soif.' },
      { t: 'choix', img: 'ecran', txt: 'Il pleut. Tu as déjà regardé deux dessins animés et tu te sens tout mou. Que fais-tu ?',
        options: [
          { img: 'tablette', mot: 'Je lance un troisième dessin animé', aide: 'Plus on reste assis, plus on se sent mou. Ton corps réclame du mouvement, même à l’intérieur.' },
          { img: 'ballon', mot: 'J’invente un parcours ou une danse dans le salon', ok: 1 },
          { img: 'chips', mot: 'Je prends des chips pour me redonner de l’énergie', aide: 'Ce n’est pas la faim qui te rend mou, c’est d’être resté assis. Bouger réveille le corps.' }
        ], savoir: 'Même à l’intérieur, on peut bouger : danser, faire un parcours, jouer à cache-cache.' },
      { t: 'choix', img: 'ballon', txt: 'Après le match, tu as très soif. Que choisis-tu ?',
        options: [
          { img: 'soda', mot: 'Un grand soda bien frais', aide: 'Le soda apporte beaucoup de sucre et désaltère mal. Après l’effort, le corps a besoin d’eau.' },
          { img: 'gourde', mot: 'De l’eau, à ma gourde', ok: 1 },
          { img: 'gateau', mot: 'Rien, je mangerai un gâteau', aide: 'En transpirant, tu as perdu de l’eau : il faut boire. Le gâteau ne la remplace pas.' }
        ], savoir: 'Avant, pendant et après le sport : de l’eau.' },
      { t: 'choix', img: 'pomme', txt: 'Et le jus de fruits : combien peut-on en boire ?',
        options: [
          { img: 'verre', mot: 'Autant que d’eau, c’est pareil', aide: 'Même sans sucre ajouté, un jus de fruits contient le sucre des fruits. Ce n’est pas comme de l’eau.' },
          { gros: '1', mot: 'Pas plus d’un verre par jour', ok: 1 },
          { gros: '0', mot: 'Jamais, c’est interdit', aide: 'Rien n’est interdit ! Un verre de jus de fruits par jour, pas plus : voilà le repère.' }
        ], savoir: 'Un jus de fruits : un verre par jour au maximum. Et un fruit entier, c’est encore mieux.' }
    ]
  });
  M[7].push({
    id: 'manger', titre: 'L’assiette équilibrée', ico: 'brocoli', teinte: '#ffe2c2',
    retenir: 'Au moins 5 fruits et légumes par jour, des féculents à chaque repas, 3 produits laitiers par jour, de l’eau à volonté. Produits sucrés, gras et salés : de temps en temps.',
    manches: [
      { t: 'tri', txt: 'Range chaque aliment dans sa famille.', bacs: FAMILLES, n: 6, items: [
        { img: 'pomme', mot: 'la pomme', bac: 'fl', aide: 'La pomme est un fruit : elle pousse sur un arbre, le pommier.' }, { img: 'brocoli', mot: 'le brocoli', bac: 'fl', aide: 'Le brocoli est un légume : on en mange les petits bouquets verts.' }, { img: 'banane', mot: 'la banane', bac: 'fl', aide: 'La banane est un fruit : elle pousse en régime sur le bananier.' },
        { img: 'pain', mot: 'le pain', bac: 'fe', aide: 'Le pain est fait avec de la farine de blé : c’est un féculent.' }, { img: 'pates', mot: 'les pâtes', bac: 'fe', aide: 'Les pâtes sont faites avec du blé : ce sont des féculents.' },
        { img: 'lait', mot: 'le lait', bac: 'la', aide: 'Le lait est un produit laitier, bien sûr ! Il apporte du calcium pour les os.' }, { img: 'fromage', mot: 'le fromage', bac: 'la', aide: 'Le fromage est fabriqué avec du lait : c’est un produit laitier.' },
        { img: 'poisson', mot: 'le poisson', bac: 'vpo', aide: 'Le poisson va dans la famille « viande, poisson, œuf ».' }, { img: 'poulet', mot: 'le poulet', bac: 'vpo', aide: 'Le poulet est une viande : il va dans la famille « viande, poisson, œuf ».' }
      ], savoir: 'Chaque famille apporte quelque chose de différent : il les faut toutes.' },
      { t: 'tri', txt: 'Plus difficile : attention aux pièges !', bacs: FAMILLES, n: 6, toujours: ['patate', 'oeuf', 'yaourt'], items: [
        { img: 'patate', mot: 'la pomme de terre', bac: 'fe', aide: 'Piège ! La pomme de terre pousse dans la terre, mais on la range avec les féculents, comme le pain et les pâtes.' },
        { img: 'oeuf', mot: 'l’œuf', bac: 'vpo', aide: 'L’œuf n’est pas un produit laitier : il va dans la famille « viande, poisson, œuf ».' },
        { img: 'yaourt', mot: 'le yaourt', bac: 'la', aide: 'Le yaourt est fabriqué avec du lait : c’est un produit laitier.' },
        { img: 'riz', mot: 'le riz', bac: 'fe', aide: 'Le riz est une céréale : c’est un féculent.' }, { img: 'tomate', mot: 'la tomate', bac: 'fl', aide: 'La tomate va dans la famille des fruits et légumes : elle pousse sur une plante du potager.' },
        { img: 'carotte', mot: 'la carotte', bac: 'fl', aide: 'La carotte est un légume : on mange sa racine, qui pousse dans la terre.' }, { img: 'salade', mot: 'la salade', bac: 'fl', aide: 'La salade est un légume : on mange ses feuilles.' }, { img: 'haricots', mot: 'les haricots verts', bac: 'fl', aide: 'Les haricots verts sont des légumes : on mange leurs gousses.' }
      ], savoir: 'La pomme de terre est un féculent, l’œuf n’est pas un produit laitier.' },
      { t: 'choix', img: ['pomme', 'carotte'], txt: 'Combien de fruits et légumes faut-il manger chaque jour ?',
        options: [
          { gros: '1', mot: 'Un seul suffit', aide: 'Un seul, c’est trop peu pour les vitamines et les fibres. Le repère, c’est au moins 5 par jour.' },
          { gros: '5', mot: 'Au moins 5', ok: 1 },
          { gros: '0', mot: 'Seulement quand on en a envie', aide: 'Le corps en a besoin tous les jours. Le repère, c’est au moins 5 par jour.' }
        ], savoir: 'Au moins 5 fruits et légumes par jour : par exemple 3 portions de légumes et 2 fruits.' },
      { t: 'assiette', etiquettes: 1, cases: ['moitie', 'quartF', 'quartV'], plateau: ['brocoli', 'pates', 'poisson', 'bonbon', 'carotte', 'chips'],
        txt: 'Compose le plat : la moitié de légumes, un quart de féculents, un quart de viande, poisson ou œuf.',
        savoir: 'Un repère simple pour le déjeuner et le dîner : la moitié de l’assiette en légumes, un quart en féculents, un quart en viande, poisson ou œuf. Les lentilles et les pois chiches peuvent remplacer la viande.' },
      { t: 'assiette', etiquettes: 0, cases: ['moitie', 'quartF', 'quartV', 'boisson', 'dessert'], plateau: ['haricots', 'riz', 'oeuf', 'verre', 'yaourt', 'soda', 'gateau', 'patate', 'tomate', 'pomme'],
        txt: 'Un repas complet, de mémoire : l’assiette, la boisson, et de quoi finir le repas.',
        savoir: 'Avec le plat : de l’eau, puis un fruit ou un produit laitier. Les sodas et les gâteaux, c’est pour de temps en temps.' }
    ]
  });
  M[7].push({
    id: 'soleil', titre: 'Le soleil, ami et danger', ico: 'soleil', teinte: '#fff0b8',
    retenir: 'En été, j’évite le soleil entre 12 h et 16 h. Je porte un chapeau, des lunettes et un tee-shirt, je cherche l’ombre, et on remet de la crème toutes les 2 heures et après chaque baignade.',
    manches: [
      { t: 'choix', img: 'soleil', txt: 'En été, à quelles heures le soleil est-il le plus dangereux pour la peau ?',
        options: [
          { gros: '8 h – 10 h', mot: 'Le matin, de 8 h à 10 h', aide: 'Le matin, le soleil est encore bas et ses rayons sont moins forts. Le danger est maximal entre 12 h et 16 h.' },
          { gros: '12 h – 16 h', mot: 'De midi à 16 h', ok: 1 },
          { gros: '18 h – 20 h', mot: 'Le soir, de 18 h à 20 h', aide: 'Le soir, le soleil redescend et ses rayons faiblissent. Le danger est maximal entre 12 h et 16 h.' }
        ], savoir: 'Entre 12 h et 16 h, les rayons ultraviolets (UV) sont les plus forts : on reste à l’ombre ou à l’intérieur.' },
      { t: 'frotte', modele: 'creme', mots: 1, txt: 'Étale la crème solaire sur toutes les zones qui dépassent des vêtements. Certaines sont souvent oubliées !', savoir: 'Nez, oreilles, nuque, épaules et dessus des pieds sont souvent oubliés. Un adulte t’aide à en remettre toutes les 2 heures.' },
      { t: 'tri', txt: 'Vrai ou faux ?', bacs: VRAI, n: 5, items: [
        { img: 'nuage', mot: 'Quand il y a des nuages, on ne peut pas attraper de coup de soleil.', bac: 'non', aide: 'C’est faux : une grande partie des rayons UV traverse les nuages. On se protège même si le ciel est voilé.' },
        { img: 'creme', mot: 'On remet de la crème toutes les 2 heures et après chaque baignade.', bac: 'oui', aide: 'C’est vrai : la crème s’en va avec l’eau, la sueur et les frottements.' },
        { img: 'tshirt', mot: 'Un tee-shirt, un chapeau et de l’ombre protègent mieux que la crème seule.', bac: 'oui', aide: 'C’est vrai : la crème ne suffit pas. Les vêtements et l’ombre sont la meilleure protection.' },
        { img: 'pleinSoleil', mot: 'Une peau déjà bronzée n’a plus besoin d’être protégée.', bac: 'non', aide: 'C’est faux : le bronzage protège très peu. Les rayons UV abîment la peau, bronzée ou non.' },
        { img: 'lunettes', mot: 'Les yeux aussi doivent être protégés du soleil.', bac: 'oui', aide: 'C’est vrai : les UV abîment les yeux. On porte des lunettes de soleil, et on ne regarde jamais le soleil en face.' },
        { img: 'gourde', mot: 'Quand il fait très chaud, il faut boire souvent de l’eau.', bac: 'oui', aide: 'C’est vrai : on boit régulièrement, sans attendre d’avoir soif.' }
      ], savoir: 'L’ombre et les vêtements d’abord, la crème en plus, et de l’eau.' },
      { t: 'choix', img: 'parasol', txt: 'Il est 13 heures à la plage. Tes copains jouent en plein soleil. Que fais-tu ?',
        options: [
          { img: 'pleinSoleil', mot: 'Je les rejoins en maillot, j’ai mis de la crème ce matin', aide: 'La crème du matin ne protège plus, et à 13 heures le soleil est au plus fort. La peau brûlerait.' },
          { img: 'parasol', mot: 'Je propose de jouer à l’ombre, avec tee-shirt et chapeau', ok: 1 },
          { img: 'nuage', mot: 'J’attends un nuage et j’y vais', aide: 'Les rayons UV traversent les nuages. À cette heure-là, le mieux reste l’ombre.' }
        ], savoir: 'Entre 12 h et 16 h : à l’ombre, couvert, et la crème en renfort.' },
      { t: 'choix', img: 'pleinSoleil', txt: 'Le soir, ta peau est rouge, chaude, et elle pique : un coup de soleil. Que fais-tu ?',
        options: [
          { img: 'prevenir', mot: 'Je le montre à un adulte et je reste à l’ombre', ok: 1 },
          { img: 'soleil', mot: 'Je retourne au soleil pour bronzer par-dessus', aide: 'Un coup de soleil est une brûlure. Y retourner l’aggraverait : il faut laisser la peau guérir à l’abri.' },
          { img: 'doudou', mot: 'Je ne dis rien, ça passera', aide: 'Un adulte peut soulager la brûlure et vérifier qu’elle n’est pas grave. On le lui montre toujours.' }
        ], savoir: 'Un coup de soleil est une brûlure : on prévient un adulte, on rafraîchit, on boit de l’eau, et plus de soleil tant que la peau n’est pas guérie.' }
    ]
  });
  M[7].push({
    id: 'bobos', titre: 'Les premiers gestes', ico: 'pansement', teinte: '#ffd9cf',
    retenir: 'Petite plaie : je préviens un adulte, on lave à l’eau et au savon, puis un pansement. Nez qui saigne : je me mouche doucement, puis, assis, la tête penchée en avant, je pince mon nez 10 minutes. Brûlure : tout de suite sous l’eau fraîche qui coule, pendant au moins 15 minutes. Médicaments et produits ménagers : jamais tout seul.',
    manches: [
      { t: 'ordre', txt: 'Ton genou est écorché. Remets les gestes dans l’ordre.',
        cartes: [{ img: 'prevenir', mot: 'Je préviens un adulte' }, { img: 'mainsMousse', mot: 'On se lave les mains' }, { img: 'rincer', mot: 'On nettoie la plaie à l’eau et au savon' }, { img: 'serviette', mot: 'On sèche en tamponnant doucement' }, { img: 'pansement', mot: 'On protège avec un pansement' }],
        aide: 'On prévient toujours un adulte d’abord. Et avant de toucher une plaie, celui qui soigne se lave les mains.',
        savoir: 'On nettoie la plaie à l’eau et au savon pour enlever la saleté et les microbes, puis on la protège.' },
      { t: 'choix', img: 'mouchoir', txt: 'Ton nez se met à saigner. Tu préviens un adulte. Quelle est la bonne position ?',
        options: [
          { img: 'nezArriere', mot: 'La tête en arrière, pour que ça ne coule plus', aide: 'Surtout pas : le sang coulerait dans la gorge et pourrait donner mal au cœur. On penche la tête en avant.' },
          { img: 'nezAvant', mot: 'Assis, la tête penchée en avant, en pinçant le nez', ok: 1 },
          { img: 'lit', mot: 'Allongé sur le dos', aide: 'Allongé, le sang coule dans la gorge. On reste assis, la tête penchée en avant.' }
        ], savoir: 'On se mouche doucement une fois, puis, assis, la tête penchée en avant, on pince le nez 10 minutes sans relâcher, en respirant par la bouche. Si cela saigne encore, l’adulte demande un avis médical.' },
      { t: 'choix', img: 'plat', txt: 'Tu as touché un plat chaud : ton doigt est rouge et il brûle. Quel est le premier geste ?',
        options: [
          { img: 'glacon', mot: 'Je pose un glaçon dessus', aide: 'La glace est trop froide : elle peut abîmer encore plus la peau. Il faut de l’eau fraîche, pas glacée.' },
          { img: 'beurre', mot: 'Je mets du beurre ou du dentifrice', aide: 'Ni beurre, ni dentifrice : cela garde la chaleur et peut salir la brûlure. Il faut de l’eau fraîche.' },
          { img: 'eauFraiche', mot: 'Je mets mon doigt sous l’eau fraîche qui coule', ok: 1 }
        ], savoir: 'Brûlure : tout de suite sous l’eau fraîche qui coule doucement, pendant au moins 15 minutes, et on prévient un adulte. Ni glace, ni beurre, ni dentifrice.' },
      { t: 'tri', txt: 'Vrai ou faux ?', bacs: VRAI, n: 5, items: [
        { img: 'eauFraiche', mot: 'On refroidit une brûlure sous l’eau fraîche pendant au moins 15 minutes.', bac: 'oui', aide: 'C’est vrai : il faut du temps pour arrêter la chaleur qui continue de brûler sous la peau.' },
        { img: 'plat', mot: 'Si une cloque apparaît sur une brûlure, il faut la percer.', bac: 'non', aide: 'C’est faux : la cloque protège la peau qui se répare. On n’y touche pas et on la montre à un adulte.' },
        { img: 'nezAvant', mot: 'Quand le nez saigne, on le pince pendant 10 minutes sans relâcher.', bac: 'oui', aide: 'C’est vrai : il faut ce temps pour que le sang s’arrête de couler. On respire par la bouche.' },
        { img: ['mainsSales', 'genou'], mot: 'On peut toucher une plaie avec les mains sales, ça ne risque rien.', bac: 'non', aide: 'C’est faux : les microbes des mains pourraient entrer dans la plaie et l’infecter.' },
        { img: 'prevenir', mot: 'Même pour un petit bobo, je préviens un adulte.', bac: 'oui', aide: 'C’est vrai : l’adulte vérifie que ce n’est pas grave et aide à bien soigner.' },
        { img: 'pansement', mot: 'Une plaie pleine de terre, on met vite un pansement dessus sans la laver.', bac: 'non', aide: 'C’est faux : on lave toujours d’abord à l’eau et au savon. Sinon la saleté reste enfermée dessous.' }
      ], savoir: 'De l’eau, du savon, du calme, et toujours un adulte prévenu.' },
      { t: 'choix', img: 'velo', txt: 'Ton ami tombe de vélo. Il pleure, son genou est écorché et tu es seul avec lui au parc. Que fais-tu ?',
        options: [
          { img: 'pansement', mot: 'Je le soigne tout seul avec ce que je trouve', aide: 'Tu n’as ni eau propre ni pansement, et tu ne peux pas savoir si c’est grave. Il faut un adulte.' },
          { img: 'prevenir', mot: 'Je le rassure et je vais chercher un adulte tout près', ok: 1 },
          { img: 'velo', mot: 'Je lui dis de remonter vite sur son vélo', aide: 'Il a mal et sa plaie doit être nettoyée. On le rassure et on va chercher un adulte.' }
        ], savoir: 'Rassurer, ne pas rester seul avec le problème, et aller chercher un adulte : c’est déjà porter secours.' },
      { t: 'tri', txt: 'Médicaments et produits ménagers : vrai ou faux ?', bacs: VRAI, n: 5, items: [
        { img: 'soignant', mot: 'Seul un adulte de ma famille ou un soignant peut me donner un médicament.', bac: 'oui', aide: 'C’est vrai : il sait lequel choisir, et combien il en faut. Je n’en prends jamais tout seul.' },
        { img: ['medicament', 'bonbon'], mot: 'Si un médicament ressemble à un bonbon, je peux le goûter.', bac: 'non', aide: 'C’est faux : la couleur et le goût sucré ne changent rien. Un médicament n’est jamais une friandise.' },
        { img: 'medicament', mot: 'Le médicament d’un copain peut aussi me soigner.', bac: 'non', aide: 'C’est faux : un médicament est choisi pour une seule personne. Ce qui soigne ton copain pourrait te rendre malade.' },
        { img: 'menager', mot: 'Les produits ménagers se rangent en hauteur, loin des petits.', bac: 'oui', aide: 'C’est vrai : les plus petits mettent tout à la bouche. Si un produit traîne, je préviens un adulte.' },
        { img: 'gourde', mot: 'Je ne bois pas dans une bouteille si je ne sais pas ce qu’il y a dedans.', bac: 'oui', aide: 'C’est vrai : un produit peut ressembler à de l’eau ou à du jus. Je demande d’abord à un adulte.' },
        { img: 'lessive', mot: 'Les dosettes de lessive sont des jouets, puisqu’elles sont jolies.', bac: 'non', aide: 'C’est faux : si elles éclatent, le produit abîme les yeux et la bouche. Seuls les adultes s’en servent.' }
      ], savoir: 'Je ne touche jamais seul à un médicament ni à un produit ménager, même s’il ressemble à un bonbon.' }
    ]
  });
  M[7].push({
    id: 'secours', titre: 'Allô, les secours ?', ico: 'telephone', teinte: '#d6f3ee',
    retenir: 'Le 15 : le SAMU. Le 18 : les pompiers. Le 112 : le numéro d’urgence partout en Europe. Je dis mon nom, où je suis et ce qui se passe, et je ne raccroche pas le premier. On appelle seulement pour une vraie urgence.',
    manches: [
      { t: 'tri', txt: 'À qui correspond chaque numéro ?', n: 3,
        bacs: [{ id: '15', mot: 'Le 15', gros: '15' }, { id: '18', mot: 'Le 18', gros: '18' }, { id: '112', mot: 'Le 112', gros: '112' }], items: [
          { img: 'samu', mot: 'Le SAMU : les médecins des urgences', bac: '15', aide: 'Le SAMU, pour les urgences médicales, c’est le 15.' },
          { img: 'pompiers', mot: 'Les pompiers', bac: '18', aide: 'Les pompiers, c’est le 18 : incendie, accident, personne en danger.' },
          { img: 'europe', mot: 'Le numéro d’urgence qui marche dans toute l’Europe', bac: '112', aide: 'Le numéro d’urgence européen, c’est le 112. Il marche dans tous les pays d’Europe.' }
        ], savoir: '15 : le SAMU. 18 : les pompiers. 112 : partout en Europe. Ces appels sont gratuits.' },
      { t: 'appel', numero: '15', img: 'evanoui', txt: 'Tu es seul à la maison avec ton grand-père. Il fait un malaise et ne répond plus. Compose le numéro du SAMU.',
        aide: 'Le SAMU, les médecins des urgences, c’est le 15.',
        savoir: 'Le 15, c’est le SAMU. Le 18 et le 112 marchent aussi : les secours se passent l’appel entre eux.' },
      { t: 'tri', txt: 'Tu es en ligne avec les secours. À faire, ou à ne pas faire ?', n: 5,
        bacs: [{ id: 'oui', mot: 'À faire', img: 'vrai' }, { id: 'non', mot: 'À ne pas faire', img: 'faux' }], items: [
          { img: 'forme', mot: 'Dire mon nom', bac: 'oui', aide: 'À faire : on commence par dire qui on est.' },
          { img: 'maison', mot: 'Dire où je suis : l’adresse, la ville, l’étage', bac: 'oui', aide: 'À faire : c’est le plus important, pour que les secours arrivent au bon endroit.' },
          { img: 'evanoui', mot: 'Expliquer ce qui se passe', bac: 'oui', aide: 'À faire : on dit ce qu’on voit, simplement. Par exemple : « Mon grand-père est tombé et ne répond plus. »' },
          { img: 'telephone', mot: 'Raccrocher vite pour ne pas déranger', bac: 'non', aide: 'À ne pas faire : on ne raccroche que lorsque les secours le disent. Ils ont peut-être encore des questions ou des conseils.' },
          { img: 'adulte', mot: 'Répondre calmement aux questions', bac: 'oui', aide: 'À faire : la personne au téléphone pose des questions pour envoyer la bonne aide.' },
          { img: 'blague', mot: 'Appeler pour faire une blague', bac: 'non', aide: 'À ne pas faire : pendant une blague, une personne vraiment en danger attend au bout du fil.' }
        ], savoir: 'Mon nom, où je suis, ce qui se passe. Je réponds aux questions et je ne raccroche pas le premier.' },
      { t: 'choix', img: 'fumee', txt: 'Depuis ta chambre, tu vois de la fumée sortir de la maison des voisins. Tes parents sont dans le salon. Que fais-tu ?',
        options: [
          { img: 'maison', mot: 'Je vais voir de plus près ce qui brûle', aide: 'Jamais : le feu et la fumée sont très dangereux. On s’éloigne et on prévient.' },
          { img: 'prevenir', mot: 'Je préviens tout de suite mes parents', ok: 1 },
          { img: 'tablette', mot: 'Ce n’est pas chez moi, je retourne jouer', aide: 'Quelqu’un est peut-être en danger. Prévenir, c’est déjà porter secours.' }
        ], savoir: 'Quand un adulte est là, on le prévient d’abord : c’est lui qui appelle le 18.' },
      { t: 'appel', numero: '18', img: 'pompiers', txt: 'Tes parents te tendent le téléphone : « Compose le numéro des pompiers ! »',
        aide: 'Les pompiers, c’est le 18.', savoir: 'Le 18 : les pompiers, pour un incendie, un accident, une personne en danger.' },
      { t: 'appel', numero: '112', img: 'europe', txt: 'Tu es en vacances en Espagne. Un passant fait un malaise. Quel numéro d’urgence marche partout en Europe ?',
        aide: 'Le numéro d’urgence européen a trois chiffres : 1, 1, 2.', savoir: 'Le 112 marche dans toute l’Europe, depuis un téléphone fixe ou portable. Il existe aussi le 114, par SMS, pour les personnes sourdes ou qui entendent mal.' },
      { t: 'choix', img: ['medicament', 'menager'], txt: 'Ta petite sœur a avalé un produit. Elle dit qu’elle n’a pas mal. Ton père est dans la cuisine. Que fais-tu ?',
        options: [
          { img: 'verre', mot: 'Je lui donne à boire pour faire passer', aide: 'Surtout pas : boire ou se faire vomir peut aggraver les choses. On prévient l’adulte, qui appelle les secours.' },
          { img: 'prevenir', mot: 'Je préviens mon père tout de suite', ok: 1 },
          { img: 'doudou', mot: 'Je ne dis rien, elle se ferait gronder', aide: 'On ne gronde pas un enfant qui a avalé quelque chose : on l’aide. Plus on le dit vite, mieux c’est.' }
        ], savoir: 'On le dit tout de suite, même sans douleur, et personne ne sera grondé. L’adulte appelle le 15 ou le 112, et garde la boîte ou la bouteille pour dire ce que c’était.' },
      { t: 'choix', img: 'telephone', txt: 'Quelle situation mérite d’appeler les secours ?',
        options: [
          { img: 'doudou', mot: 'J’ai perdu mon doudou préféré', aide: 'C’est triste, mais ce n’est pas une urgence : personne n’est en danger. On demande de l’aide à un adulte.' },
          { img: 'evanoui', mot: 'Je suis seul avec quelqu’un qui est tombé et ne répond plus', ok: 1 },
          { img: 'genou', mot: 'Je me suis un peu écorché le genou', aide: 'Un petit bobo se soigne à la maison avec un adulte. Les secours, c’est pour ce qui est grave.' }
        ], savoir: 'On appelle les secours quand une personne est en danger et qu’aucun adulte ne peut le faire à notre place.' }
    ]
  });

  // La typographie française, posée une fois pour toutes sur tous les textes : une espace insécable avant ? ! : ; et »,
  // après «, et entre un nombre et son unité (« 10 h », « 2 minutes »), pour qu'aucun signe ne se retrouve seul en début de ligne.
  function typo(s) {
    return String(s).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (%|°C|mars|g|battements|malades|cycles|h|heures?|minutes?|min|secondes?|ans|mois|fois|morceaux|grammes|mètres)(?![a-zà-ÿ])/g, '$1\u00a0$2');
  }
  function partout(o) {
    Object.keys(o).forEach(function (k) {
      if (typeof o[k] === 'string') { if (/^(txt|dire|savoir|aide|mot|titre|retenir|gros)$/.test(k)) o[k] = typo(o[k]); } else if (o[k] && typeof o[k] === 'object') partout(o[k]);
    });
  }
  partout({ M: M, A: ALIMENTS, C: CASES, N: NOMS_FAM, B: [BON, VRAI, TOUCHER, JOURS, FAMILLES] });
  Object.keys(NOMS_FAM).forEach(function (k) { NOMS_FAM[k] = typo(NOMS_FAM[k]); });

  var api = { M: M, ALIMENTS: ALIMENTS, CASES: CASES, NOMS_FAM: NOMS_FAM, typo: typo, partout: partout };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Missions = api;
})(this);
