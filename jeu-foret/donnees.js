/* Les détectives de la forêt : les animaux, ce qu'on en dit, et les enquêtes.
 * Les faits sont volontairement simples et sûrs ; quand la nature est nuancée (l'ours, l'écureuil, le blaireau), la phrase le dit. */
(function () {
  'use strict';

  // le : avec l'article ; du : « de + article » ; il : pronom ; faits : deux phrases du carnet.
  var ANIMAUX = {
    mesange: { nom: 'Mésange bleue', le: 'la mésange', du: 'de la mésange', il: 'elle',
      faits: ['Elle fait son nid dans un trou d\'arbre.', 'Au printemps, elle apporte des chenilles à ses petits.'] },
    grenouille: { nom: 'Grenouille rousse', le: 'la grenouille', du: 'de la grenouille', il: 'elle',
      faits: ['Au début du printemps, elle pond ses œufs dans l\'eau.', 'Des œufs sortent des têtards, qui deviennent des grenouilles.'] },
    lapin: { nom: 'Lapin de garenne', le: 'le lapin', du: 'du lapin', il: 'il', empreinte: 'lapin',
      faits: ['Il vit en famille dans un terrier.', 'Il mange de l\'herbe et avance par bonds.'] },
    renard: { nom: 'Renard roux', le: 'le renard', du: 'du renard', il: 'il', empreinte: 'renard',
      faits: ['Il élève ses renardeaux dans un terrier.', 'Il chasse surtout des mulots, même l\'hiver.'] },
    pic: { nom: 'Pic épeiche', le: 'le pic', du: 'du pic', il: 'il',
      faits: ['Il creuse son nid dans un tronc avec son bec.', 'Il tambourine sur le bois : toc toc toc !'] },
    ecureuil: { nom: 'Écureuil roux', le: 'l\'écureuil', du: 'de l\'écureuil', il: 'il', empreinte: 'ecureuil',
      faits: ['En automne, il cache des noisettes et des glands.', 'Il n\'hiberne pas : les jours de grand froid, il reste dans son nid en boule.'] },
    herisson: { nom: 'Hérisson', le: 'le hérisson', du: 'du hérisson', il: 'il', empreinte: 'herisson',
      faits: ['Il hiberne dans un nid de feuilles.', 'La nuit, il mange des insectes, des vers et des limaces.'] },
    chouette: { nom: 'Chouette hulotte', le: 'la chouette', du: 'de la chouette', il: 'elle',
      faits: ['Elle chasse la nuit, surtout des mulots.', 'Elle vole sans bruit et dort le jour, souvent dans un arbre creux.'] },
    chevreuil: { nom: 'Chevreuil', le: 'le chevreuil', du: 'du chevreuil', il: 'il', empreinte: 'chevreuil',
      faits: ['L\'hiver, il mange des ronces, du lierre et des bourgeons.', 'Son petit s\'appelle le faon.'] },
    blaireau: { nom: 'Blaireau', le: 'le blaireau', du: 'du blaireau', il: 'il', empreinte: 'blaireau',
      faits: ['Il creuse un grand terrier avec ses longues griffes.', 'Il mange beaucoup de vers de terre. L\'hiver, il sort moins, mais il n\'hiberne pas.'] },
    sanglier: { nom: 'Sanglier', le: 'le sanglier', du: 'du sanglier', il: 'il', empreinte: 'sanglier',
      faits: ['Il retourne la terre avec son groin pour trouver à manger.', 'Ses petits, les marcassins, ont le dos rayé.'] },
    cerf: { nom: 'Cerf', le: 'le cerf', du: 'du cerf', il: 'il', empreinte: 'cerf',
      faits: ['Ses bois tombent à la fin de l\'hiver, puis repoussent.', 'En automne, il brame : on l\'entend de très loin.'] },
    coucou: { nom: 'Coucou gris', le: 'le coucou', du: 'du coucou', il: 'il',
      faits: ['Il passe l\'hiver en Afrique et revient au printemps.', 'La femelle pond ses œufs dans le nid d\'autres oiseaux.'] },
    ours: { nom: 'Ours brun', le: 'l\'ours', du: 'de l\'ours', il: 'il',
      faits: ['L\'hiver, il dort dans sa tanière sans manger.', 'Son corps reste presque chaud et il peut se réveiller : ce n\'est pas le sommeil profond du hérisson.'] },
    loir: { nom: 'Loir gris', le: 'le loir', du: 'du loir', il: 'il' },
    hirondelle: { nom: 'Hirondelle', le: 'l\'hirondelle', du: 'de l\'hirondelle', il: 'elle' },
    chauvesouris: { nom: 'Chauve-souris', le: 'la chauve-souris', du: 'de la chauve-souris', il: 'elle' },
    mulot: { nom: 'Mulot', le: 'le mulot', du: 'du mulot', il: 'il' }
  };

  var OBJETS = {
    chenille: { nom: 'Chenille', le: 'la chenille' }, herbe: { nom: 'Herbe', le: 'l\'herbe' }, noisette: { nom: 'Noisette', le: 'la noisette' },
    gland: { nom: 'Gland', le: 'le gland' }, ver: { nom: 'Ver de terre', le: 'le ver de terre' }, champignon: { nom: 'Champignon', le: 'le champignon' },
    ronce: { nom: 'Ronce', le: 'la ronce' }, feuilleChene: { nom: 'Feuille de chêne', le: 'la feuille' }, mulot: { nom: 'Mulot', le: 'le mulot' },
    mare: { nom: 'La mare' }, terrier: { nom: 'Le terrier' }, trouArbre: { nom: 'Le trou dans l\'arbre' }, tasFeuilles: { nom: 'Le tas de feuilles' }, nid: { nom: 'Le nid de branches' }
  };

  var SAISONS = [
    { id: 'printemps', nom: 'Printemps', le: 'le printemps' }, { id: 'ete', nom: 'Été', le: 'l\'été' },
    { id: 'automne', nom: 'Automne', le: 'l\'automne' }, { id: 'hiver', nom: 'Hiver', le: 'l\'hiver' }
  ];

  /* ---------- 4 ans : je retrouve l'animal caché, puis je lui rends son abri ou son repas ---------- */
  var Q4 = [
    { id: 'mesange', saison: 'printemps', animal: 'mesange', genre: 'repas', question: 'Que donne la mésange à ses petits ?',
      bon: 'chenille', autres: ['herbe', 'champignon'], bravo: 'Au printemps, la mésange apporte des chenilles à ses petits.' },
    { id: 'grenouille', saison: 'printemps', animal: 'grenouille', genre: 'abri', question: 'Où la grenouille va-t-elle pondre ses œufs ?',
      bon: 'mare', autres: ['nid', 'terrier'], bravo: 'La grenouille pond ses œufs dans l\'eau de la mare.' },
    { id: 'lapin', saison: 'printemps', animal: 'lapin', genre: 'repas', question: 'Que mange le lapin ?',
      bon: 'herbe', autres: ['ver', 'mulot'], bravo: 'Le lapin mange de l\'herbe bien verte.' },
    { id: 'renard', saison: 'ete', animal: 'renard', genre: 'abri', question: 'Où habitent les bébés du renard ?',
      bon: 'terrier', autres: ['nid', 'mare'], bravo: 'Les renardeaux grandissent dans un terrier.' },
    { id: 'pic', saison: 'ete', animal: 'pic', genre: 'abri', question: 'Où le pic fait-il son nid ?',
      bon: 'trouArbre', autres: ['terrier', 'tasFeuilles'], bravo: 'Le pic creuse son nid dans un tronc, avec son bec.' },
    { id: 'ecureuil', saison: 'automne', animal: 'ecureuil', genre: 'repas', question: 'Que cache l\'écureuil pour l\'hiver ?',
      bon: 'noisette', autres: ['ver', 'herbe'], bravo: 'L\'écureuil cache des noisettes pour l\'hiver.' },
    { id: 'herisson', saison: 'automne', animal: 'herisson', genre: 'abri', question: 'Où le hérisson va-t-il dormir tout l\'hiver ?',
      bon: 'tasFeuilles', autres: ['mare', 'nid'], bravo: 'Le hérisson dort tout l\'hiver dans un nid de feuilles.' },
    { id: 'chouette', saison: 'automne', animal: 'chouette', genre: 'repas', question: 'Que chasse la chouette, la nuit ?',
      bon: 'mulot', autres: ['herbe', 'gland'], bravo: 'La nuit, la chouette chasse des mulots.' },
    { id: 'chevreuil', saison: 'hiver', animal: 'chevreuil', genre: 'repas', question: 'Que mange le chevreuil en hiver ?',
      bon: 'ronce', autres: ['ver', 'mulot'], bravo: 'En hiver, le chevreuil mange des feuilles de ronce.' },
    { id: 'blaireau', saison: 'hiver', animal: 'blaireau', genre: 'abri', question: 'Où le blaireau se met-il à l\'abri du froid ?',
      bon: 'terrier', autres: ['nid', 'mare'], bravo: 'Quand il fait froid, le blaireau reste dans son terrier.' }
  ];

  /* ---------- 7 ans : empreintes, indices, chaînes alimentaires, hiver ---------- */
  var HIVER3 = [
    { id: 'hiberne', nom: 'Hiberne', sous: 'dort tout l\'hiver', icone: 'dodo' },
    { id: 'migre', nom: 'Migre', sous: 's\'envole vers le sud', icone: 'envol' },
    { id: 'reste', nom: 'Reste actif', sous: 'cherche à manger ici', icone: 'traces' }
  ];
  var Q7 = [
    { id: 'cerf', saison: 'printemps', animal: 'cerf', type: 'indices', titre: 'Indices',
      indices: [{ dessin: 'boisCerf', txt: 'Un bois tombé par terre' }, { empreinte: 'cerf', txt: 'Une grande empreinte de sabot : 8 centimètres' }, { dessin: 'pousse', txt: 'De jeunes pousses broutées' }],
      choix: ['cerf', 'sanglier', 'renard'],
      pourquoi: { sanglier: 'Le sanglier n\'a pas de bois sur la tête.', renard: 'Le renard n\'a pas de sabots, et il ne broute pas les arbres.' },
      bravo: 'C\'est le cerf ! Ses bois tombent à la fin de l\'hiver, et de nouveaux bois repoussent.' },
    { id: 'chaine-mesange', saison: 'printemps', animal: 'mesange', type: 'chaine', titre: 'Qui mange qui ?',
      maillons: ['feuilleChene', 'chenille', 'mesange'],
      bravo: 'La chenille mange la feuille, et la mésange mange la chenille. C\'est une chaîne alimentaire !' },
    { id: 'blaireau', saison: 'printemps', animal: 'blaireau', type: 'empreintes', titre: 'Empreintes', sol: 'boue',
      indices: ['Cinq doigts, presque alignés', 'De longues griffes, loin devant', 'Un coussinet très large'],
      choix: ['renard', 'blaireau', 'chevreuil'],
      pourquoi: { renard: 'Le renard n\'a que quatre doigts, et son empreinte est étroite.', chevreuil: 'Le chevreuil marche sur deux sabots pointus, sans griffes.' },
      bravo: 'C\'est le blaireau ! Avec ses longues griffes, il creuse son terrier.' },
    { id: 'sanglier', saison: 'ete', animal: 'sanglier', type: 'empreintes', titre: 'Empreintes', sol: 'boue',
      indices: ['Deux gros sabots', 'Derrière, deux petites marques : les gardes', 'Les gardes dépassent sur les côtés'],
      choix: ['chevreuil', 'renard', 'sanglier'],
      pourquoi: { chevreuil: 'Chez le chevreuil, on voit seulement deux sabots fins : en marchant, ses gardes ne touchent pas le sol.', renard: 'Le renard a quatre doigts ronds et des griffes, pas de sabots.' },
      bravo: 'C\'est le sanglier ! Ses gardes, deux petits doigts à l\'arrière, laissent presque toujours leur marque.' },
    { id: 'chaine-renard', saison: 'ete', animal: 'renard', type: 'chaine', titre: 'Qui mange qui ?',
      maillons: ['herbe', 'lapin', 'renard'],
      bravo: 'Le lapin mange l\'herbe, et le renard mange le lapin. Tout commence par une plante !' },
    { id: 'ecureuil', saison: 'automne', animal: 'ecureuil', type: 'indices', titre: 'Indices',
      indices: [{ dessin: 'cone', txt: 'Une pomme de pin rongée jusqu\'au trognon' }, { dessin: 'coquilles', txt: 'Des coquilles de noisette cassées en deux' }, { dessin: 'nidBoule', txt: 'Un nid en boule, tout en haut d\'un arbre' }],
      choix: ['herisson', 'ecureuil', 'chevreuil'],
      pourquoi: { herisson: 'Le hérisson ne grimpe pas aux arbres.', chevreuil: 'Le chevreuil ne casse pas les noisettes et ne fait pas de nid.' },
      bravo: 'C\'est l\'écureuil ! Il ronge les pommes de pin pour manger leurs graines.' },
    { id: 'hiver-arrive', saison: 'automne', animal: 'coucou', type: 'tri', titre: 'L\'hiver arrive', question: 'L\'hiver arrive. Que fait chaque animal ?',
      bacs: HIVER3,
      cartes: [
        { a: 'herisson', bac: 'hiberne', aide: 'Le hérisson s\'endort dans un nid de feuilles jusqu\'au printemps.' },
        { a: 'coucou', bac: 'migre', aide: 'Le coucou mange des chenilles. L\'hiver, il n\'y en a plus ici : il s\'envole vers l\'Afrique.' },
        { a: 'renard', bac: 'reste', aide: 'Le renard a un pelage épais, et il chasse même dans la neige.' },
        { a: 'loir', bac: 'hiberne', aide: 'Le loir dort plus de six mois, roulé en boule dans un trou.' },
        { a: 'hirondelle', bac: 'migre', aide: 'L\'hirondelle attrape des insectes en vol. L\'hiver, elle part en Afrique.' },
        { a: 'mesange', bac: 'reste', aide: 'La mésange reste ici tout l\'hiver et cherche des graines.' }
      ],
      bravo: 'Bravo ! Le coucou passe l\'hiver en Afrique et revient chanter au printemps.' },
    { id: 'chaine-chouette', saison: 'automne', animal: 'chouette', type: 'chaine', titre: 'Qui mange qui ?',
      maillons: ['gland', 'mulot', 'chouette'],
      bravo: 'Le mulot mange le gland, et la chouette mange le mulot. C\'est une chaîne alimentaire !' },
    { id: 'lapin', saison: 'hiver', animal: 'lapin', type: 'empreintes', titre: 'Empreintes', sol: 'neige',
      indices: ['Devant : deux longues pattes arrière, côte à côte', 'Derrière : deux petites pattes avant, l\'une après l\'autre', 'L\'animal avance par bonds'],
      choix: ['ecureuil', 'herisson', 'lapin'],
      pourquoi: { ecureuil: 'L\'écureuil bondit aussi, mais ses petites pattes avant se posent côte à côte.', herisson: 'En hiver, le hérisson hiberne : il ne laisse pas de traces dans la neige.' },
      bravo: 'C\'est le lapin ! Quand il bondit, ses pattes arrière se posent devant ses pattes avant.' },
    { id: 'vrai-sommeil', saison: 'hiver', animal: 'ours', type: 'tri', titre: 'Vrai sommeil d\'hiver ?', question: 'Qui hiberne vraiment, et qui se repose seulement ?',
      bacs: [{ id: 'vrai', nom: 'Hiberne vraiment', sous: 'corps tout froid, cœur très lent', icone: 'dodo' }, { id: 'repos', nom: 'Se repose seulement', sous: 'peut se réveiller et ressortir', icone: 'reveil' }],
      cartes: [
        { a: 'herisson', bac: 'vrai', aide: 'Le corps du hérisson devient tout froid, et son cœur bat très lentement.' },
        { a: 'ours', bac: 'repos', aide: 'L\'ours dort dans sa tanière, mais son corps reste presque chaud et il peut se réveiller vite.' },
        { a: 'loir', bac: 'vrai', aide: 'Le loir dort plus de six mois, tout froid, roulé en boule.' },
        { a: 'ecureuil', bac: 'repos', aide: 'L\'écureuil reste dans son nid quand il gèle, puis ressort manger ses provisions.' },
        { a: 'chauvesouris', bac: 'vrai', aide: 'La chauve-souris se suspend dans une grotte ou un arbre creux, toute froide, presque sans bouger.' },
        { a: 'blaireau', bac: 'repos', aide: 'Le blaireau reste dans son terrier quand il gèle, mais il ressort les nuits plus douces.' }
      ],
      bravo: 'Bravo ! L\'ours ne dort pas comme le hérisson : son corps reste presque chaud, et il peut se réveiller.' }
  ];

  window.Foret = { ANIMAUX: ANIMAUX, OBJETS: OBJETS, SAISONS: SAISONS, ENQUETES: { '4': Q4, '7': Q7 } };
})();
