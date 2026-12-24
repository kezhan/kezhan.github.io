/* Les gardiens de la planète : les missions des deux âges.
 * Les consignes de tri suivent les règles les plus courantes en France (tous les emballages et les papiers dans le bac jaune,
 * le verre à part, les restes de fruits et légumes au compost) ; elles varient selon les communes, et le jeu le dit.
 * Les durées et les faits sont des ordres de grandeur prudents. */
(function () {
  'use strict';

  var BACS = {
    verre: { id: 'verre', nom: 'Verre', d: 'bacVerre', dans: 'dans le bac du verre', regle: 'Le conteneur à verre ne prend que les bouteilles, les pots et les bocaux en verre.' },
    jaune: { id: 'jaune', nom: 'Emballages et papiers', court: 'Bac jaune', d: 'bacJaune', dans: 'dans le bac jaune', regle: 'Le bac jaune prend tous les emballages (sauf ceux en verre) et les papiers.' },
    compost: { id: 'compost', nom: 'Compost', d: 'bacCompost', dans: 'au compost', regle: 'Au compost, on met ce qui pourrit et redevient de la terre, comme les restes de plantes.' },
    reste: { id: 'reste', nom: 'Le reste', d: 'bacReste', dans: 'dans la poubelle grise' },
    collecte: { id: 'collecte', nom: 'Point de collecte', d: 'bacCollecte', regle: 'Au point de collecte, on rapporte ce qui a sa propre filière : ce qui contient des produits dangereux, ou ce qui peut resservir.' }
  };
  var NOTE_TRI = 'Les couleurs des bacs et les consignes changent un peu selon les communes : regarde celles de ta ville.';

  // Ce que chaque étape réussie change dans la ville.
  var VILLE = {
    rues: 'Les rues sont propres : chaque déchet a trouvé sa place.',
    energie: 'L’usine ne fume plus : le vent et le soleil prennent le relais.',
    riviere: 'La rivière redevient claire : les poissons sont de retour.',
    arbres: 'Des arbres poussent partout dans la ville.',
    facades: 'Les maisons retrouvent leurs couleurs et se couvrent de fleurs.',
    parc: 'Le parc revit, avec sa mare et ses fleurs.',
    transport: 'L’air est plus pur : place au bus et aux vélos.',
    vie: 'Les oiseaux et les papillons reviennent : la ville est vivante !'
  };

  /* ====================== 4 ans ====================== */
  var o4 = {
    bouteilleVerre: { d: 'bouteilleVerre', nom: 'la bouteille en verre', bac: 'verre', aide: 'La bouteille est en verre. Elle va dans le bac du verre.' },
    bocal: { d: 'bocal', nom: 'le pot en verre', bac: 'verre', aide: 'Le pot est en verre. Il va dans le bac du verre.' },
    journal: { d: 'journal', nom: 'le journal', bac: 'jaune', aide: 'Le journal, c’est du papier. Il va dans le bac jaune.' },
    carton: { d: 'carton', nom: 'la boîte en carton', bac: 'jaune', aide: 'La boîte en carton va dans le bac jaune.' },
    bouteillePlastique: { d: 'bouteillePlastique', nom: 'la bouteille en plastique', bac: 'jaune', aide: 'La bouteille en plastique est un emballage. Elle va dans le bac jaune.' },
    conserve: { d: 'conserve', nom: 'la boîte de conserve', bac: 'jaune', aide: 'La boîte de conserve est un emballage. Elle va dans le bac jaune.' },
    brique: { d: 'brique', nom: 'la brique de lait', bac: 'jaune', aide: 'La brique de lait est un emballage. Elle va dans le bac jaune.' },
    canette: { d: 'canette', nom: 'la canette', bac: 'jaune', aide: 'La canette est un emballage. Elle va dans le bac jaune.' },
    banane: { d: 'banane', nom: 'la peau de banane', bac: 'compost', aide: 'La peau de banane va au compost. Elle deviendra de la terre pour le jardin.' },
    trognon: { d: 'trognon', nom: 'le trognon de pomme', bac: 'compost', aide: 'Le trognon de pomme va au compost. Il deviendra de la terre pour le jardin.' },
    brosse: { d: 'brosse', nom: 'la brosse à dents', bac: 'reste', aide: 'La vieille brosse à dents ne se recycle pas. Elle va dans la poubelle grise.' },
    eponge: { d: 'eponge', nom: 'l’éponge', bac: 'reste', aide: 'La vieille éponge ne se recycle pas. Elle va dans la poubelle grise.' }
  };
  var PLACES = [[90, 372], [240, 372], [390, 372], [540, 372], [690, 372], [160, 500], [310, 500], [460, 500], [610, 500], [300, 286], [640, 286], [900, 300], [760, 500]];
  function surLaPlage(liste) {
    return liste.map(function (o, i) { var p = PLACES[o.p]; return { d: o.d, nom: o.nom, animal: !!o.animal, dire: o.dire, x: p[0], y: p[1], r: [-18, 24, -40, 12, 70, -64, 30, -8, 50][i % 9] * (o.animal ? 0 : 1) }; });
  }
  var D4 = { bouteillePlastique: 'une bouteille', canette: 'une canette', sacPlastique: 'un sac en plastique', gobelet: 'un gobelet', conserve: 'une boîte de conserve', brique: 'une brique' };
  function dechet(d, p) { return { d: d, nom: D4[d], p: p }; }

  var M4 = [
    { id: 'tri1', retiens: 'Le verre va dans le bac du verre. Les autres emballages et les papiers vont dans le bac jaune.', titre: 'Le verre et le bac jaune', icone: 'bacJaune', ville: 'rues', etapes: [{
      type: 'classer', consigne: 'Touche la bonne poubelle : verte pour le verre, jaune pour les autres emballages et les papiers.', note: 'Parents : ' + NOTE_TRI.charAt(0).toLowerCase() + NOTE_TRI.slice(1),
      bacs: [BACS.verre, BACS.jaune], nb: 6, objets: [o4.bouteilleVerre, o4.journal, o4.bocal, o4.carton, o4.bouteillePlastique, o4.conserve, o4.brique, o4.canette] }] },
    { id: 'maison1', retiens: 'Quand il fait jour, on éteint les lampes : le soleil suffit.', titre: 'Les lumières', icone: 'ampoule', ville: 'energie', etapes: [{
      type: 'maison', soir: false, consigne: 'Il fait jour ! Touche les lampes pour les éteindre.', bravo: 'Bravo ! Le soleil éclaire toute la maison.' }] },
    { id: 'plage1', retiens: 'Un déchet ne se jette jamais par terre : il va à la poubelle.', titre: 'La plage', icone: 'gobelet', ville: 'riviere', etapes: [{
      type: 'plage', consigne: 'Touche les déchets pour les ramasser.', bravo: 'La plage est toute propre !',
      objets: surLaPlage([dechet('bouteillePlastique', 0), dechet('canette', 2), dechet('sacPlastique', 9), dechet('gobelet', 4), dechet('conserve', 5), dechet('brique', 7), dechet('canette', 10), dechet('gobelet', 6)]) }] },
    { id: 'arbres1', retiens: 'Pour grandir, un arbre a besoin de terre, d’eau et de soleil.', titre: 'Les arbres', icone: 'pousse', ville: 'arbres', etapes: [{
      type: 'planter', outils: false, coins: [170, 390, 610, 830], consigne: 'Touche la terre pour planter un arbre. Touche encore pour l’arroser.', bravo: 'Quatre beaux arbres ! Les oiseaux arrivent.' }] },
    { id: 'tri2', retiens: 'Les épluchures vont au compost. Ce qui ne se recycle pas va dans la poubelle grise.', titre: 'Les quatre poubelles', icone: 'bacCompost', ville: 'transport', etapes: [{
      type: 'classer', consigne: 'Quatre poubelles ! La brune, c’est le compost. La grise, c’est pour le reste. Touche la bonne poubelle.', note: 'Parents : ' + NOTE_TRI.charAt(0).toLowerCase() + NOTE_TRI.slice(1),
      bacs: [BACS.verre, BACS.jaune, BACS.compost, BACS.reste], nb: 8, objets: [o4.bocal, o4.brique, o4.banane, o4.brosse, o4.canette, o4.trognon, o4.eponge, o4.bouteilleVerre, o4.journal, o4.carton, o4.bouteillePlastique, o4.conserve] }] },
    { id: 'maison2', retiens: 'On ferme le robinet et on éteint la lumière dès qu’on n’en a plus besoin.', titre: 'Lumières et robinets', icone: 'robinet', ville: 'parc', etapes: [{
      type: 'maison', soir: true, consigne: 'C’est le soir. Touche les robinets qui coulent, puis les lampes et la télé que personne n’utilise.', bravo: 'Bravo ! Plus rien ne coule, plus rien ne brille pour rien.',
      garde: 'Quelqu’un lit ici : cette lampe est utile. On la laisse allumée.' }] },
    { id: 'plage2', retiens: 'On ramasse les déchets avec un adulte et des gants, et on laisse les animaux chez eux.', titre: 'Les animaux de la plage', icone: 'crabe', ville: 'vie', etapes: [{
      type: 'plage', consigne: 'Touche les déchets pour les ramasser. Laisse les animaux tranquilles !', bravo: 'La plage est propre, et les animaux sont chez eux.',
      objets: surLaPlage([dechet('bouteillePlastique', 0), { d: 'crabe', nom: 'un crabe', animal: 1, p: 1, dire: 'Le crabe habite ici. On le laisse tranquille.' }, dechet('canette', 2), dechet('gobelet', 3), { d: 'etoile', nom: 'une étoile de mer', animal: 1, p: 4, dire: 'L’étoile de mer est vivante. On la laisse tranquille.' }, dechet('sacPlastique', 9), dechet('conserve', 5),
        { d: 'coquillage', nom: 'un coquillage', animal: 1, p: 6, dire: 'Le coquillage fait partie de la plage. On le laisse là.' }, dechet('brique', 7), dechet('canette', 8), dechet('bouteillePlastique', 10), { d: 'crabe', nom: 'un crabe', animal: 1, p: 11, dire: 'Le crabe habite ici. On le laisse tranquille.' }, dechet('gobelet', 12)]) }] },
    { id: 'jardin', retiens: 'Pour planter un arbre : on creuse, on pose la petite pousse, puis on arrose.', titre: 'Le grand jardin', icone: 'arrosoir', ville: 'facades', etapes: [{
      type: 'planter', outils: true, coins: [130, 315, 500, 685, 870], consigne: 'Pour chaque arbre, touche la pelle, puis la terre. Ensuite, la petite pousse et l’arrosoir.', bravo: 'Quel beau jardin ! Tu sais planter un arbre.' }] }
  ];

  /* ====================== 7 ans ====================== */
  var M7 = [
    { id: 'tri', titre: 'Le centre de tri', icone: 'pile', ville: 'rues',
      savoir: 'Depuis 2024, les communes doivent proposer une solution pour trier les restes de repas : compost, bac spécial ou point d’apport.',
      etapes: [{ type: 'classer', consigne: 'Trie tout ! Attention aux pièges : certains déchets se rapportent dans un point de collecte.', note: NOTE_TRI,
        bacs: [BACS.verre, BACS.jaune, BACS.compost, { id: 'reste', nom: 'Ordures ménagères', d: 'bacReste', regle: 'Les ordures ménagères, c’est seulement pour ce qui ne peut aller nulle part ailleurs.' }, BACS.collecte],
        nb: 11,   // onze déchets tirés parmi seize : la partie change, les pièges restent
        objets: [
          { d: 'bouteilleVerre', nom: 'Bouteille en verre', bac: 'verre', aide: 'Le verre se recycle à l’infini : les bouteilles vont au conteneur à verre, sans bouchon.' },
          { d: 'bouteillePlastique', nom: 'Bouteille en plastique', bac: 'jaune', aide: 'Les bouteilles et les flacons en plastique sont des emballages : bac jaune, bien vidés.' },
          { d: 'carton', nom: 'Boîte en carton', bac: 'jaune', aide: 'Les boîtes en carton sont des emballages : bac jaune, aplaties pour gagner de la place.' },
          { d: 'banane', nom: 'Épluchures', bac: 'compost', aide: 'Les épluchures sont des biodéchets : au compost ou dans le bac à biodéchets, elles redeviennent de la terre.' },
          { d: 'brosse', nom: 'Brosse à dents', bac: 'reste', aide: 'Une brosse à dents est en plastique, mais ce n’est pas un emballage : elle va aux ordures ménagères, pas dans le bac jaune.' },
          { d: 'bocal', nom: 'Bocal en verre', bac: 'verre', aide: 'Bouteilles, pots et bocaux en verre vont au conteneur à verre, sans bouchon ni couvercle.' },
          { d: 'brique', nom: 'Brique de lait', bac: 'jaune', aide: 'Tous les emballages vont dans le bac jaune : briques, bouteilles et pots en plastique, boîtes en métal, cartons.' },
          { d: 'canette', nom: 'Canette', bac: 'jaune', aide: 'Les emballages en métal se recyclent très bien : bac jaune.' },
          { d: 'journal', nom: 'Journal', bac: 'jaune', aide: 'Dans la plupart des communes, les papiers se trient avec les emballages, dans le bac jaune.' },
          { d: 'trognon', nom: 'Trognon de pomme', bac: 'compost', aide: 'Les restes de fruits et de légumes vont au compost ou dans le bac à biodéchets.' },
          { d: 'assiette', toujours: 1, nom: 'Assiette cassée', bac: 'reste', aide: 'Piège ! La vaisselle ne fond pas comme le verre des bouteilles : elle ne va pas au conteneur à verre, mais aux ordures ménagères, bien emballée pour ne blesser personne.' },
          { d: 'eponge', nom: 'Éponge usée', bac: 'reste', aide: 'Une éponge usée ne se recycle pas : ordures ménagères.' },
          { d: 'pile', toujours: 1, nom: 'Pile', bac: 'collecte', aide: 'Les piles contiennent des métaux qui polluent : on les rapporte dans un point de collecte, par exemple à l’entrée d’un magasin.' },
          { d: 'ampoule', nom: 'Ampoule', bac: 'collecte', aide: 'Les ampoules à LED ou à économie d’énergie se rapportent en magasin ou à la déchèterie.' },
          { d: 'medicaments', toujours: 1, nom: 'Médicaments', bac: 'collecte', aide: 'Les médicaments qui restent se rapportent à la pharmacie, jamais à la poubelle ni dans les toilettes.' },
          { d: 'tshirt', nom: 'Vieux tee-shirt', bac: 'collecte', aide: 'Les vêtements, même usés, se déposent propres et secs dans une borne à textiles : ils seront portés de nouveau ou recyclés.' }
        ] }] },
    { id: 'recycle', titre: 'Une seconde vie', icone: 'boucle', ville: 'facades',
      savoir: 'Recycler, c’est bien. Mais le meilleur déchet est celui qu’on ne produit pas : une gourde, un sac en tissu, un objet réparé…',
      etapes: [{ type: 'classer', produits: true, consigne: 'Que devient chaque déchet une fois recyclé ? Associe-le à sa nouvelle vie.',
        bacs: [{ id: 'bouteille', nom: 'Bouteille en verre neuve', d: 'bouteilleNeuve', regle: 'Cette bouteille neuve est en verre : il faut du verre pour la fabriquer.' }, { id: 'pull', nom: 'Pull polaire', d: 'pull', regle: 'Un pull polaire est fait avec des fils de plastique.' }, { id: 'velo', nom: 'Vélo en aluminium', d: 'velo', regle: 'Ce cadre de vélo est en aluminium, un métal léger qui ne rouille pas.' }, { id: 'cahier', nom: 'Cahier', d: 'cahier', regle: 'Les pages d’un cahier sont en papier.' }, { id: 'terreau', nom: 'Terre pour le jardin', d: 'terreau', regle: 'Cette terre se forme quand des restes de plantes pourrissent.' }, { id: 'cle', nom: 'Outil en acier', d: 'cle', regle: 'Cet outil est en acier, un métal solide et assez lourd, attiré par les aimants.' }],
        objets: [
          { d: 'bouteilleVerre', nom: 'Bouteille en verre', bac: 'bouteille', aide: 'Le verre fondu redevient du verre, encore et encore, sans s’abîmer : la bouteille redevient bouteille.' },
          { d: 'bouteillePlastique', nom: 'Bouteille en plastique', bac: 'pull', aide: 'Le plastique des bouteilles peut être transformé en fibres pour fabriquer des pulls polaires (ou en nouvelles bouteilles).' },
          { d: 'canette', nom: 'Canette en aluminium', bac: 'velo', aide: 'L’aluminium des canettes est fondu pour fabriquer d’autres objets légers en métal, comme un cadre de vélo ou de nouvelles canettes.' },
          { d: 'journal', nom: 'Vieux journal', bac: 'cahier', aide: 'Les vieux papiers redeviennent de la pâte à papier : cahiers, journaux, cartons…' },
          { d: 'banane', nom: 'Épluchures', bac: 'terreau', aide: 'Les épluchures se décomposent et deviennent du compost : une terre riche qui nourrit les plantes.' },
          { d: 'conserve', nom: 'Boîte de conserve', bac: 'cle', aide: 'L’acier des boîtes de conserve est fondu pour fabriquer de nouveaux objets en acier : outils, boîtes, pièces de voiture…' }
        ] }] },
    { id: 'temps', titre: 'Le temps qui passe', icone: 'sablier', ville: 'riviere',
      savoir: 'Ce sont des ordres de grandeur : tout dépend de l’endroit, du soleil, de l’eau… Et le plastique ne disparaît jamais vraiment : il se casse en morceaux minuscules. Le bon geste : ne rien laisser dans la nature.',
      etapes: [
        { type: 'ordonner', debut: 'Disparaît le plus vite', fin: 'Reste le plus longtemps', consigne: 'Abandonnés dans la nature, les déchets mettent longtemps à disparaître. Range-les du plus rapide au plus lent.',
          aide: 'Indice : ce qui vient d’une plante disparaît vite. Le métal rouille lentement. Le verre, lui, ne pourrit pas.',
          cartes: [{ d: 'trognon', nom: 'Trognon de pomme', detail: 'quelques mois' }, { d: 'conserve', nom: 'Boîte de conserve', detail: 'des dizaines d’années' }, { d: 'bouteilleVerre', nom: 'Bouteille en verre', detail: 'des milliers d’années' }] },
        { type: 'ordonner', debut: 'Disparaît le plus vite', fin: 'Reste le plus longtemps', consigne: 'Encore ! Du plus rapide au plus lent.',
          aide: 'Indice : le papier vient du bois, il disparaît en quelques mois. Le plastique reste des centaines d’années, le verre encore plus.',
          cartes: [{ d: 'journal', nom: 'Journal', detail: 'quelques mois' }, { d: 'chewing', nom: 'Chewing-gum', detail: 'environ 5 ans' }, { d: 'bouteillePlastique', nom: 'Bouteille en plastique', detail: 'des centaines d’années' }, { d: 'bouteilleVerre', nom: 'Bouteille en verre', detail: 'des milliers d’années' }] },
        { type: 'ordonner', debut: 'Disparaît le plus vite', fin: 'Reste le plus longtemps', consigne: 'Le grand classement : cinq déchets, du plus rapide au plus lent.',
          aide: 'Indice : pomme, puis chewing-gum, puis métal, puis plastique… et le verre en dernier.',
          cartes: [{ d: 'trognon', nom: 'Trognon de pomme', detail: 'quelques mois' }, { d: 'chewing', nom: 'Chewing-gum', detail: 'environ 5 ans' }, { d: 'conserve', nom: 'Boîte de conserve', detail: 'des dizaines d’années' }, { d: 'sacPlastique', nom: 'Sac en plastique', detail: 'des centaines d’années' }, { d: 'bouteilleVerre', nom: 'Bouteille en verre', detail: 'des milliers d’années' }] }
      ] },
    { id: 'sources', titre: 'D’où vient l’électricité ?', icone: 'soleil', ville: 'energie',
      savoir: 'Une énergie renouvelable se reconstitue toute seule : le soleil brille, le vent souffle, la pluie remplit les rivières. Les autres sont des réserves qui se vident.',
      etapes: [{ type: 'classer', consigne: 'Pour fabriquer de l’électricité, il faut une source d’énergie. Lesquelles se renouvellent ? Lesquelles s’épuisent ?',
        bacs: [{ id: 'oui', nom: 'Renouvelable : elle revient toujours', d: 'boucle' }, { id: 'non', nom: 'Non renouvelable : elle s’épuise', d: 'sablier' }],
        objets: [
          { d: 'soleil', nom: 'Le soleil', bac: 'oui', aide: 'Le soleil brille chaque jour : son énergie est renouvelable. Les panneaux solaires la transforment en électricité.' },
          { d: 'vent', nom: 'Le vent', bac: 'oui', aide: 'Le vent ne s’épuise pas : il est renouvelable. Il fait tourner les éoliennes.' },
          { d: 'eau', nom: 'L’eau des rivières', bac: 'oui', aide: 'La pluie remplit sans cesse les rivières : l’eau est renouvelable. Dans un barrage, elle fait tourner des turbines.' },
          { d: 'charbon', nom: 'Le charbon', bac: 'non', aide: 'Le charbon s’est formé sous terre pendant des millions d’années : une fois brûlé, il n’y en a plus. Et sa fumée pollue l’air et réchauffe le climat.' },
          { d: 'gaz', nom: 'Le gaz', bac: 'non', aide: 'Le gaz vient du sous-sol, comme le charbon et le pétrole : il s’épuise, et le brûler réchauffe le climat.' },
          { d: 'uranium', nom: 'L’uranium (nucléaire)', bac: 'non', aide: 'Les centrales nucléaires utilisent de l’uranium, un métal tiré du sol : il n’est pas renouvelable. En France, elles produisent la plus grande partie de l’électricité, presque sans réchauffer le climat, mais leurs déchets doivent être gardés en sécurité très longtemps.' }
        ] }] },
    { id: 'mix', titre: 'Le courant de la ville', icone: 'eclair', ville: 'arbres',
      savoir: 'Dans la vraie vie aussi, on mélange plusieurs énergies, on stocke un peu d’électricité… et on évite d’en gaspiller.',
      etapes: [
        { type: 'mix', jour: true, vent: false, eco: false, consigne: 'Midi, grand soleil, pas un souffle de vent. Installe de quoi fournir 6 éclairs à la ville, sans fumée.' },
        { type: 'mix', jour: false, vent: true, eco: false, consigne: 'Il fait nuit et le vent souffle fort. Fournis 6 éclairs à la ville, sans fumée.' },
        { type: 'mix', jour: false, vent: false, eco: true, consigne: 'Nuit sans vent : le plus difficile ! Fournis assez d’éclairs, sans fumée. Cherche bien, il y a une astuce…' }
      ] },
    { id: 'eau', titre: 'Le voyage de l’eau', icone: 'robinet', ville: 'parc',
      savoir: 'L’eau nettoyée par la station d’épuration retourne à la rivière, pas directement au robinet. Pour l’aider : ni lingettes, ni huile, ni peinture dans les toilettes ou l’évier.',
      etapes: [
        { type: 'ordonner', debut: 'Départ', fin: 'Arrivée', consigne: 'Avant d’arriver chez toi, l’eau fait un long voyage. Remets les étapes dans l’ordre.',
          aide: 'Indice : on puise l’eau dans la nature, on la nettoie dans une usine, on la garde en hauteur dans le château d’eau, puis elle descend jusqu’au robinet.',
          cartes: [{ d: 'riviere', nom: 'Rivière ou nappe souterraine', detail: 'on puise l’eau' }, { d: 'usineEau', nom: 'Usine d’eau potable', detail: 'on la rend bonne à boire' }, { d: 'chateauEau', nom: 'Château d’eau', detail: 'on la garde en hauteur' }, { d: 'robinet', nom: 'Robinet', detail: 'elle arrive chez toi' }] },
        { type: 'ordonner', debut: 'Départ', fin: 'Arrivée', consigne: 'Et après l’évier ou la douche ? Suis l’eau sale jusqu’au bout.',
          aide: 'Indice : l’eau sale part de la maison par les égouts. La station d’épuration la nettoie avant de la rendre à la rivière.',
          cartes: [{ d: 'maison', nom: 'Maison', detail: 'évier, douche, toilettes' }, { d: 'egouts', nom: 'Égouts', detail: 'des tuyaux sous la rue' }, { d: 'station', nom: 'Station d’épuration', detail: 'on nettoie l’eau sale' }, { d: 'riviere', nom: 'Rivière', detail: 'l’eau retourne à la nature' }] }
      ] },
    { id: 'mare', titre: 'La mare', icone: 'tetard', ville: 'vie',
      savoir: 'Dans une chaîne alimentaire, chacun dépend des autres. Protéger les plantes et l’eau, c’est protéger tous les animaux.',
      etapes: [
        { type: 'ordonner', mare: '', debut: 'Début de la chaîne', fin: 'Fin de la chaîne', lien: 'est mangé par', consigne: 'Dans la mare, qui mange qui ? Construis la chaîne alimentaire.',
          aide: 'Indice : cette chaîne commence par ce qui pousse grâce au soleil. Le têtard broute les algues, la perche avale le têtard, et le héron pêche la perche.',
          cartes: [{ d: 'algue', nom: 'Algues', detail: 'elles poussent avec le soleil' }, { d: 'tetard', nom: 'Têtard', detail: 'il broute les algues' }, { d: 'perche', nom: 'Perche', detail: 'elle mange des têtards' }, { d: 'heron', nom: 'Héron', detail: 'il pêche les poissons' }] },
        { type: 'quiz', mare: 'abimee', consigne: 'La mare est abîmée…', questions: [{
          q: 'Des produits et des déchets ont été jetés dans la mare : les algues et les plantes meurent. Qui est en difficulté ?',
          choix: [
            { nom: 'Seulement les têtards', msg: 'Les têtards n’ont plus rien à manger, c’est vrai… mais alors, que mangeront les perches ?' },
            { nom: 'Seulement le héron', msg: 'Le héron ne mange pas d’algues, mais les poissons qu’il pêche dépendent des têtards, qui dépendent des algues.' },
            { nom: 'Toute la chaîne, l’un après l’autre', ok: 1, msg: 'Oui ! Sans plantes, les têtards n’ont plus à manger, puis les perches, puis le héron. Quand un maillon casse, toute la chaîne souffre.' }
          ] }] },
        { type: 'classer', mare: 'abimee', repare: true, consigne: 'Répare la mare ! Quels gestes l’aident, lesquels l’abîment ?',
          bacs: [{ id: 'oui', nom: 'Ça aide la mare', d: 'bien' }, { id: 'non', nom: 'Ça abîme la mare', d: 'mal' }],
          objets: [
            { d: 'sacDechets', nom: 'Ramasser les déchets', bac: 'oui', aide: 'Ramasser les déchets aide la mare : l’eau reste propre pour les animaux.' },
            { d: 'roseaux', nom: 'Laisser pousser les plantes du bord', bac: 'oui', aide: 'Les plantes du bord aident la mare : elles abritent les œufs, les insectes et les têtards.' },
            { d: 'bidon', nom: 'Verser un reste de peinture', bac: 'non', aide: 'Même un peu de peinture ou d’huile suffit à empoisonner les petits animaux. Ces produits se portent à la déchèterie.' },
            { d: 'poissonRouge', nom: 'Relâcher un poisson rouge', bac: 'non', aide: 'Un poisson rouge relâché dévore les œufs et les têtards : il déséquilibre toute la mare.' },
            { d: 'pain', nom: 'Jeter du pain aux canards', bac: 'non', aide: 'Le pain n’est pas bon pour les canards, et il pourrit dans l’eau.' },
            { d: 'cisaille', nom: 'Couper toutes les plantes', bac: 'non', aide: 'Sans plantes, plus d’abri ni de nourriture : la chaîne alimentaire commence par elles.' }
          ] }
      ] },
    { id: 'trajets', titre: 'En route !', icone: 'velo', ville: 'transport',
      savoir: 'Marcher et pédaler ne font pas de fumée et font du bien au corps. Pour aller loin, le bus ou le train partagent le trajet entre beaucoup de passagers.',
      etapes: [{ type: 'quiz', trajets: true, melange: true, consigne: 'Quel est le moyen le plus malin pour chaque trajet ?', questions: [
        { q: 'Aller chercher le pain à la boulangerie, à 300 mètres de la maison.', choix: [
          { d: 'pied', nom: 'À pied', ok: 1, msg: 'Parfait : 300 mètres, c’est moins de cinq minutes de marche. Aucune fumée, et ça dégourdit les jambes.' },
          { d: 'velo', nom: 'À vélo', ok: 1, msg: 'Ça marche très bien aussi ! Mais pour 300 mètres, le temps de sortir le vélo, on est déjà arrivé à pied.' },
          { d: 'bus', nom: 'En bus', msg: 'Attendre le bus pour 300 mètres ? On est arrivé à pied avant qu’il passe.' },
          { d: 'voiture', nom: 'En voiture', msg: 'Pour un trajet si court, la voiture pollue pour rien : à pied, on arrive presque aussi vite.' }] },
        { q: 'Aller à l’école, à 2 kilomètres, par une piste cyclable.', choix: [
          { d: 'pied', nom: 'À pied', msg: 'C’est possible, mais il faut compter une bonne demi-heure. Il y a plus rapide, et sans fumée…' },
          { d: 'velo', nom: 'À vélo', ok: 1, msg: 'Oui ! 2 kilomètres à vélo, c’est environ dix minutes, sans fumée, et la piste cyclable te protège des voitures.' },
          { d: 'bus', nom: 'En bus', msg: 'Le bus est une bonne idée quand il y en a un. Mais ici, une piste cyclable t’emmène tout droit à l’école…' },
          { d: 'voiture', nom: 'En voiture', msg: 'La voiture ajoute des bouchons et de la fumée devant l’école. Regarde la piste cyclable !' }] },
        { q: 'Aller à la piscine, à 8 kilomètres, à l’autre bout de la ville. Une ligne de bus y va.', choix: [
          { d: 'pied', nom: 'À pied', msg: '8 kilomètres, c’est environ deux heures de marche : trop long avant de nager !' },
          { d: 'velo', nom: 'À vélo', msg: '8 kilomètres à travers la ville, c’est long et fatigant pour un enfant. Il y a une solution toute prête…' },
          { d: 'bus', nom: 'En bus', ok: 1, msg: 'Oui ! Un bus bien rempli transporte autant de monde que des dizaines de voitures : bien moins de fumée par passager.' },
          { d: 'voiture', nom: 'En voiture', msg: 'Ça marche, mais un bus fait déjà le trajet : autant en profiter et laisser la voiture au repos.' }] },
        { q: 'Toute la classe, 25 élèves, va au musée à 10 kilomètres.', choix: [
          { d: 'pied', nom: 'À pied', msg: '10 kilomètres à pied avec toute la classe : on arriverait après la fermeture du musée !' },
          { d: 'velo', nom: 'À vélo', msg: '25 vélos sur 10 kilomètres, c’est une vraie expédition. Pour une sortie de classe, il y a plus simple.' },
          { d: 'bus', nom: 'En car', ok: 1, msg: 'Oui ! Un seul car emmène toute la classe, au lieu de six ou sept voitures.' },
          { d: 'voiture', nom: 'En voiture', msg: 'Il faudrait au moins six ou sept voitures. Un seul véhicule peut emmener tout le monde…' }] },
        { q: 'Emmener mamie et ses deux grosses valises à la gare, à 15 kilomètres, depuis un village sans bus.', choix: [
          { d: 'pied', nom: 'À pied', msg: '15 kilomètres avec deux grosses valises, c’est impossible pour mamie.' },
          { d: 'velo', nom: 'À vélo', msg: 'Deux grosses valises sur un vélo pendant 15 kilomètres : mamie préfère éviter !' },
          { d: 'bus', nom: 'En bus', msg: 'Ce serait bien… mais aucun bus ne passe dans ce village.' },
          { d: 'voiture', nom: 'En voiture', ok: 1, msg: 'Oui : ici, la voiture est le bon choix. Elle est très utile quand il n’y a rien d’autre, surtout bien remplie. Et à la gare, mamie continue en train !' }] }
      ] }] }
  ];

  window.MISSIONS = { 4: M4, 7: M7, VILLE: VILLE, ORDRE: ['rues', 'energie', 'riviere', 'arbres', 'facades', 'parc', 'transport', 'vie'] };
})();
