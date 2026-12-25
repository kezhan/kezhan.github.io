// Les petits chefs du monde : tout ce qui s'apprend (aliments, pays, plats, recettes, missions).
// Ce sont des données : node verifier.js prouve que chaque défi a une solution, et une seule.
(function (racine) {
  'use strict';

  /* n : le nom avec son article (lu à voix haute) · c : l'étiquette · i : l'indice donné après une erreur · pl : pluriel */
  var ALIMENTS = {
    pomme: { n: 'la pomme', c: 'pomme', i: 'La pomme est ronde, avec une petite queue.' },
    banane: { n: 'la banane', c: 'banane', i: 'La banane est jaune et longue.', plus: 'Les bananes poussent en gros bouquets, les régimes, dans les pays chauds.' },
    fraise: { n: 'la fraise', c: 'fraise', i: 'La fraise est rouge, avec de petits grains dessus.' },
    orange: { n: 'l’orange', c: 'orange', i: 'L’orange est ronde et… orange !' },
    clementine: { n: 'la clémentine', c: 'clémentine', i: 'La clémentine ressemble à une petite orange.' },
    citron: { n: 'le citron', c: 'citron', i: 'Le citron est jaune, avec deux bouts pointus.' },
    poire: { n: 'la poire', c: 'poire', i: 'La poire est plus large en bas qu’en haut.' },
    cerise: { n: 'les cerises', c: 'cerises', pl: true, i: 'Les cerises sont petites, rouges, et vont souvent par deux.' },
    raisin: { n: 'le raisin', c: 'raisin', i: 'Le raisin, c’est une grappe de petits grains.' },
    ananas: { n: 'l’ananas', c: 'ananas', i: 'L’ananas a des feuilles piquantes sur la tête.', plus: 'L’ananas pousse dans les pays chauds.' },
    mangue: { n: 'la mangue', c: 'mangue', i: 'La mangue est ovale, jaune et rouge.', plus: 'La mangue pousse sur un grand arbre, le manguier, dans les pays chauds.' },
    coco: { n: 'la noix de coco', c: 'noix de coco', i: 'La noix de coco est marron dehors et blanche dedans.', plus: 'La noix de coco pousse tout en haut d’un palmier : le cocotier.' },
    pasteque: { n: 'la pastèque', c: 'pastèque', i: 'La pastèque est verte dehors et rouge dedans.', plus: 'La pastèque est pleine d’eau. Elle pousse au soleil, posée par terre.' },
    carotte: { n: 'la carotte', c: 'carotte', i: 'La carotte est orange et pointue.' },
    patate: { n: 'la pomme de terre', c: 'pomme de terre', i: 'La pomme de terre est marron et toute bosselée.' },
    salade: { n: 'la salade', c: 'salade', i: 'La salade est faite de grandes feuilles vertes.' },
    brocoli: { n: 'le brocoli', c: 'brocoli', i: 'Le brocoli ressemble à un petit arbre vert.' },
    radis: { n: 'le radis', c: 'radis', i: 'Le radis est petit, rose et blanc.' },
    oignon: { n: 'l’oignon', c: 'oignon', i: 'L’oignon est rond, avec une peau dorée.' },
    tomate: { n: 'la tomate', c: 'tomate', i: 'La tomate est rouge et ronde, avec une étoile verte.' },
    potiron: { n: 'le potiron', c: 'potiron', i: 'Le potiron est gros et orange.' },
    poireau: { n: 'le poireau', c: 'poireau', i: 'Le poireau est long, blanc en bas et vert en haut.' },
    asperge: { n: 'les asperges', c: 'asperges', pl: true, i: 'Les asperges sont de longues tiges vertes.' },
    oeuf: { n: 'l’œuf', c: 'œuf', i: 'L’œuf est ovale, avec une coquille.' },
    lait: { n: 'le lait', c: 'lait', i: 'Le lait est blanc, dans sa bouteille.' },
    fromage: { n: 'le fromage', c: 'fromage', i: 'Ce fromage est jaune, avec des trous.' },
    miel: { n: 'le miel', c: 'miel', i: 'Le miel est doré, dans un pot.' },
    sardine: { n: 'la sardine', c: 'sardine', i: 'La sardine est un petit poisson bleu.' },
    crevette: { n: 'la crevette', c: 'crevette', i: 'La crevette est rose et toute courbée.' },
    crabe: { n: 'le crabe', c: 'crabe', i: 'Le crabe est rouge, avec deux pinces.' },
    gateau: { n: 'le gâteau au chocolat', c: 'gâteau', i: 'Le gâteau est marron, avec une cerise dessus.' },
    confiture: { n: 'la confiture', c: 'confiture', i: 'La confiture est dans un pot rouge.' },
    glace: { n: 'la glace', c: 'glace', i: 'La glace est posée sur un cornet.' },
    frites: { n: 'les frites', c: 'frites', pl: true, i: 'Les frites sont de petits bâtons jaunes.' },
    olives: { n: 'les olives', c: 'olives', pl: true, i: 'Les olives sont petites, vertes ou noires.' },
    chataigne: { n: 'les châtaignes', c: 'châtaignes', pl: true, i: 'Les châtaignes sont marron et brillantes.' },
    poulet: { n: 'le poulet rôti', c: 'poulet rôti', i: 'Le poulet rôti est doré, avec un os.' }
  };

  var BACS = {
    arbre: { nom: 'Sur un arbre', dit: 'Sur un arbre' },
    terre: { nom: 'Dans la terre', dit: 'Dans la terre' },
    ferme: { nom: 'À la ferme', dit: 'Chez les animaux de la ferme' },
    mer: { nom: 'Dans la mer', dit: 'Dans la mer' },
    sucre: { nom: 'Sucré', dit: 'C’est sucré' },
    sel: { nom: 'Salé', dit: 'C’est salé' },
    printemps: { nom: 'Printemps', dit: 'Le printemps' },
    ete: { nom: 'Été', dit: 'L’été' },
    automne: { nom: 'Automne', dit: 'L’automne' },
    hiver: { nom: 'Hiver', dit: 'L’hiver' },
    balance: { nom: 'La balance', sous: 'grammes (g), kilos (kg)' },
    verredoseur: { nom: 'Le verre doseur', sous: 'litres (L), centilitres (cl)' },
    cuilleres: { nom: 'Les cuillères', sous: 'à café, à soupe' },
    seul: { nom: 'Je peux le faire seul' },
    adulte: { nom: 'Avec un adulte' }
  };

  /* lon, lat : l'endroit du repère sur la mappemonde · vers : de quel côté s'écarte la bulle à toucher */
  var PAYS = {
    france: { nom: 'France', le: 'la France', lon: 2.5, lat: 46.5, vers: [-0.5, -1], ou: 'La France est à l’ouest de l’Europe, au bord de l’océan Atlantique.' },
    italie: { nom: 'Italie', le: 'l’Italie', lon: 12.5, lat: 42.5, vers: [0.9, -0.8], ou: 'L’Italie est au sud de l’Europe : une botte qui avance dans la mer Méditerranée.' },
    maroc: { nom: 'Maroc', le: 'le Maroc', lon: -7, lat: 32, vers: [-1, -0.5], ou: 'Le Maroc est tout au nord-ouest de l’Afrique, juste en face de l’Espagne.' },
    senegal: { nom: 'Sénégal', le: 'le Sénégal', lon: -14.5, lat: 14.5, vers: [-0.45, 1], ou: 'Le Sénégal est à la pointe ouest de l’Afrique, au bord de l’océan Atlantique.' },
    mexique: { nom: 'Mexique', le: 'le Mexique', lon: -102, lat: 23.5, vers: [-0.8, 0.8], ou: 'Le Mexique est dans le sud de l’Amérique du Nord, là où le continent devient étroit.' },
    bresil: { nom: 'Brésil', le: 'le Brésil', lon: -52, lat: -10, vers: [0.75, 1], ou: 'Le Brésil est le plus grand pays d’Amérique du Sud.' },
    inde: { nom: 'Inde', le: 'l’Inde', lon: 78.5, lat: 21, vers: [-0.3, 1], ou: 'L’Inde est au sud de l’Asie : un grand triangle qui avance dans l’océan Indien.' },
    chine: { nom: 'Chine', le: 'la Chine', lon: 104, lat: 36, vers: [-0.2, -1], ou: 'La Chine est un très grand pays de l’est de l’Asie.' },
    vietnam: { nom: 'Vietnam', le: 'le Vietnam', lon: 108.2, lat: 14, vers: [0.8, 0.9], ou: 'Le Vietnam est en Asie du Sud-Est : un pays tout en longueur, au bord de la mer.' },
    japon: { nom: 'Japon', le: 'le Japon', lon: 138, lat: 36.5, vers: [1, -0.4], ou: 'Le Japon est un archipel : des îles tout à l’est de l’Asie.' }
  };

  var PLATS = {
    ratatouille: { nom: 'La ratatouille', pays: 'france', desc: 'Des légumes du soleil mijotés ensemble : aubergines, courgettes, poivrons et tomates.', fait: 'La ratatouille vient de Provence, dans le sud de la France.' },
    pizza: { nom: 'La pizza', pays: 'italie', desc: 'Une pâte fine cuite au four, garnie de tomate et de mozzarella.', fait: 'La pizza est née à Naples, une ville du sud de l’Italie.' },
    sushi: { nom: 'Les sushis', pays: 'japon', desc: 'Du riz vinaigré avec du poisson ou des légumes, parfois roulé dans une feuille d’algue.', fait: 'Au Japon, on mange les sushis avec des baguettes… ou avec les doigts !' },
    tacos: { nom: 'Les tacos', pays: 'mexique', desc: 'Une petite galette de maïs, la tortilla, pliée autour d’une garniture.', fait: 'Au Mexique, on cultive le maïs depuis des milliers d’années.' },
    tajine: { nom: 'Le tajine', pays: 'maroc', desc: 'Des légumes et de la viande ou du poisson, mijotés tout doucement avec des épices.', fait: 'Le tajine, c’est aussi le nom du plat en terre au couvercle pointu dans lequel il cuit.' },
    thieb: { nom: 'Le thiéboudiène', pays: 'senegal', desc: 'Du riz cuit dans une sauce tomate, avec du poisson et des légumes.', fait: 'Son nom veut dire « riz au poisson » en wolof. C’est le plat national du Sénégal.' },
    dal: { nom: 'Le dal', pays: 'inde', desc: 'Des lentilles mijotées avec des épices, servies avec du riz ou une galette de pain.', fait: 'Le dal est l’un des plats les plus courants en Inde.' },
    jiaozi: { nom: 'Les raviolis jiaozi', pays: 'chine', desc: 'De petits chaussons de pâte farcis, cuits à la vapeur, à l’eau ou à la poêle.', fait: 'En Chine, on les prépare en famille pour fêter le Nouvel An, surtout dans le nord du pays.' },
    pho: { nom: 'Le phở', pays: 'vietnam', desc: 'Une grande soupe parfumée, avec des nouilles de riz, des herbes et de la viande.', fait: 'Au Vietnam, on mange souvent le phở dès le petit-déjeuner.' },
    feijoada: { nom: 'La feijoada', pays: 'bresil', desc: 'Des haricots noirs mijotés longtemps avec de la viande.', fait: 'Au Brésil, on la sert avec du riz et des tranches d’orange.' }
  };

  var RECETTES = {
    saladeFruits: {
      titre: 'Salade de fruits', pour: 4,
      ingredients: ['2 pommes', '2 bananes', '1 orange', '200 g de fraises', '1 cuillère à soupe de miel'],
      etapes: ['Lave-toi les mains, puis lave les fruits.', 'Avec un adulte, coupe les pommes, les bananes et les fraises en morceaux.', 'Presse l’orange et verse son jus sur les fruits.', 'Ajoute le miel et mélange doucement.', 'Laisse 30 minutes au frais avant de servir.']
    }
  };

  function trouve(bon, choix) { return { type: 'trouve', bon: bon, choix: choix }; }
  function t(id, bac, fait) { return { id: id, bac: bac, fait: fait }; }
  function tx(txt, img, bac, fait) { return { txt: txt, img: img, bac: bac, fait: fait }; }
  function q(question, choix, bon, aide, bravo, img) { return { type: 'qcm', q: question, choix: choix, bon: bon, aide: aide, bravo: bravo, img: img }; }

  var MISSIONS = { 4: [], 7: [] };

  /* ─────────────────────────── 4 ans ─────────────────────────── */
  MISSIONS[4] = [
    { id: 'fruits', titre: 'Le panier de fruits', icone: 'pomme', savais: 'Les fruits sont pleins de vitamines. Miam !',
      manches: [trouve('pomme', ['pomme', 'banane', 'fraise']), trouve('banane', ['orange', 'banane', 'poire']), trouve('fraise', ['fraise', 'cerise', 'pomme']), trouve('orange', ['citron', 'poire', 'orange']), trouve('poire', ['pomme', 'poire', 'citron'])], plus: [trouve('cerise', ['fraise', 'cerise', 'raisin']), trouve('citron', ['banane', 'citron', 'orange']), trouve('raisin', ['raisin', 'cerise', 'poire'])] },
    { id: 'potager', titre: 'Au potager', icone: 'carotte', savais: 'Dans un potager, on fait pousser de quoi manger.',
      manches: [trouve('carotte', ['salade', 'carotte', 'patate']), trouve('salade', ['salade', 'brocoli', 'radis']), trouve('tomate', ['radis', 'potiron', 'tomate', 'oignon']), trouve('brocoli', ['salade', 'brocoli', 'poireau', 'carotte']), trouve('poireau', ['oignon', 'carotte', 'patate', 'poireau'])], plus: [trouve('radis', ['radis', 'tomate', 'carotte']), trouve('potiron', ['potiron', 'tomate', 'oignon', 'carotte']), trouve('oignon', ['oignon', 'patate', 'radis', 'salade']), trouve('patate', ['patate', 'oignon', 'potiron', 'brocoli'])] },
    { id: 'arbre-terre', titre: 'Ça pousse où ?', icone: 'arbre', savais: 'Certains aliments poussent en l’air, sur un arbre. D’autres se cachent dans la terre.',
      manches: [{ type: 'tri', consigne: 'Où est-ce que ça pousse ? Sur un arbre, ou dans la terre ?', bacs: ['arbre', 'terre'], items: [
        t('pomme', 'arbre', 'La pomme pousse sur un arbre : le pommier.'), t('carotte', 'terre', 'La carotte pousse dans la terre. C’est une racine !'),
        t('cerise', 'arbre', 'Les cerises poussent sur un arbre : le cerisier.'), t('patate', 'terre', 'La pomme de terre pousse cachée sous la terre.'),
        t('orange', 'arbre', 'L’orange pousse sur un arbre : l’oranger.'), t('radis', 'terre', 'Le radis pousse dans la terre. On le tire par ses feuilles.')], plus: [
        t('poire', 'arbre', 'La poire pousse sur un arbre : le poirier.'), t('citron', 'arbre', 'Le citron pousse sur un arbre : le citronnier.'), t('oignon', 'terre', 'L’oignon pousse dans la terre.')] }] },
    { id: 'ferme-mer', titre: 'La ferme et la mer', icone: 'sardine', savais: 'La poule pond les œufs. La vache donne le lait. Et dans la mer, on pêche !',
      manches: [{ type: 'tri', consigne: 'D’où ça vient ? De la ferme, ou de la mer ?', bacs: ['ferme', 'mer'], items: [
        t('oeuf', 'ferme', 'L’œuf vient de la ferme. C’est la poule qui le pond.'), t('sardine', 'mer', 'La sardine est un poisson. Elle vit dans la mer.'),
        t('lait', 'ferme', 'Le lait vient de la ferme. C’est la vache qui le donne.'), t('crevette', 'mer', 'Cette crevette rose vit dans la mer.'),
        t('fromage', 'ferme', 'Le fromage est fait avec du lait. Il vient de la ferme.'), t('crabe', 'mer', 'Le crabe vit dans la mer. Il marche de côté !')] }] },
    { id: 'sucre-sale', titre: 'Sucré ou salé ?', icone: 'glace', savais: 'Notre langue sent si c’est sucré ou salé.',
      manches: [{ type: 'tri', consigne: 'C’est sucré, ou c’est salé ?', bacs: ['sucre', 'sel'], items: [
        t('gateau', 'sucre', 'Le gâteau au chocolat est sucré.'), t('frites', 'sel', 'Les frites sont salées. On met du sel dessus.'),
        t('confiture', 'sucre', 'La confiture est sucrée. Ce sont des fruits cuits avec du sucre.'), t('fromage', 'sel', 'Le fromage est salé.'),
        t('miel', 'sucre', 'Le miel est sucré. Ce sont les abeilles qui le fabriquent.'), t('olives', 'sel', 'Les olives sont salées.')], plus: [
        t('glace', 'sucre', 'La glace est sucrée, et très froide !'), t('poulet', 'sel', 'Le poulet rôti est salé.')] }] },
    { id: 'recette-3', titre: 'Mes premières recettes', icone: 'tartiner', savais: 'Une recette, c’est comme une histoire : il y a un début et une fin. Et avant de commencer, on se lave les mains !',
      manches: [
        { type: 'ordre', titre: 'La tartine de confiture', plat: 'croque', etapes: [
          { img: 'pain', txt: 'Prends une tranche de pain.', aide: 'D’abord, il faut le pain !' },
          { img: 'tartiner', txt: 'Étale la confiture.', aide: 'Avant de manger, on étale la confiture sur le pain.' },
          { img: 'croque', txt: 'Miam ! Croque la tartine.', aide: 'On mange à la fin, quand tout est prêt.' }] },
        { type: 'ordre', titre: 'Le jus d’orange', plat: 'verrejus', etapes: [
          { img: 'orange2', txt: 'Un adulte coupe l’orange en deux.', aide: 'D’abord, un adulte coupe l’orange en deux.' },
          { img: 'presse', txt: 'Presse l’orange.', aide: 'On presse l’orange pour faire sortir le jus.' },
          { img: 'verrejus', txt: 'Verse le jus dans le verre, et bois !', aide: 'On boit à la fin, quand le jus est dans le verre.' }] }] },
    { id: 'fruits-monde', titre: 'Les fruits du soleil', icone: 'ananas', savais: 'Ces fruits aiment beaucoup la chaleur. Certains, comme l’ananas, viennent de très loin en bateau.',
      manches: [trouve('ananas', ['ananas', 'citron', 'poire', 'raisin']), trouve('mangue', ['orange', 'mangue', 'pomme', 'citron']), trouve('coco', ['patate', 'oignon', 'coco', 'raisin']), trouve('pasteque', ['fraise', 'tomate', 'pomme', 'pasteque']), trouve('banane', ['citron', 'banane', 'mangue', 'ananas'])] },
    { id: 'recette-4', titre: 'Les grandes recettes', icone: 'saladier', savais: 'Avant de cuisiner, les chefs se lavent toujours les mains.',
      manches: [
        { type: 'ordre', titre: 'La salade de fruits', plat: 'saladier', etapes: [
          { img: 'mains', txt: 'Lave-toi les mains.', aide: 'On commence toujours par se laver les mains.' },
          { img: 'passoireF', txt: 'Lave les fruits.', aide: 'Avant de les couper, on lave les fruits sous l’eau.' },
          { img: 'planche', txt: 'Un adulte coupe les fruits.', aide: 'Un adulte coupe les fruits avant de les mélanger.' },
          { img: 'saladier', txt: 'Mélange tout dans le saladier.', aide: 'À la fin, on mélange tout dans le saladier.' }] },
        { type: 'ordre', titre: 'La soupe de légumes', plat: 'bolsoupe', etapes: [
          { img: 'mains', txt: 'Lave-toi les mains.', aide: 'On commence toujours par se laver les mains.' },
          { img: 'passoireL', txt: 'Lave les légumes.', aide: 'Avant de les cuire, on lave les légumes sous l’eau.' },
          { img: 'casserole', txt: 'Un adulte coupe et fait cuire les légumes.', aide: 'C’est un adulte qui coupe et fait cuire les légumes. C’est très chaud !' },
          { img: 'bolsoupe', txt: 'La soupe est prête. Attention, c’est chaud !', aide: 'On sert la soupe à la fin, quand elle est cuite.' }] }] },
    { id: 'marche', titre: 'Le grand marché', icone: 'ferme', savais: 'Tu sais maintenant d’où vient ce que tu manges. Bravo, petit chef !',
      manches: [{ type: 'tri', consigne: 'D’où ça vient ? D’un arbre, de la terre, des animaux de la ferme, ou de la mer ?', bacs: ['arbre', 'terre', 'ferme', 'mer'], items: [
        t('poire', 'arbre', 'La poire pousse sur un arbre : le poirier.'), t('oeuf', 'ferme', 'L’œuf vient de la ferme. C’est la poule qui le pond.'),
        t('oignon', 'terre', 'L’oignon pousse dans la terre.'), t('crabe', 'mer', 'Le crabe vit dans la mer.'),
        t('citron', 'arbre', 'Le citron pousse sur un arbre : le citronnier.'), t('lait', 'ferme', 'Le lait vient de la ferme. C’est la vache qui le donne.'),
        t('carotte', 'terre', 'La carotte pousse dans la terre. C’est une racine !'), t('sardine', 'mer', 'La sardine est un poisson. Elle vit dans la mer.')], plus: [
        t('pomme', 'arbre', 'La pomme pousse sur un arbre : le pommier.'), t('patate', 'terre', 'La pomme de terre pousse cachée sous la terre.'),
        t('fromage', 'ferme', 'Le fromage est fait avec du lait. Il vient de la ferme.'), t('crevette', 'mer', 'Cette crevette rose vit dans la mer.')] }] }
  ];

  /* ─────────────────────────── 7 ans ─────────────────────────── */
  MISSIONS[7] = [
    { id: 'cap', titre: 'Cap sur le monde', icone: 'globe', savais: 'Chaque pays a ses plats : on cuisine souvent ce qui pousse près de chez soi.',
      manches: [{ type: 'carte', etiquettes: true, plats: ['ratatouille', 'pizza', 'sushi', 'tacos', 'tajine'] }] },
    { id: 'lire', titre: 'Lire une recette', icone: 'livre', savais: 'Une recette a deux parties : la liste des ingrédients, puis les étapes dans l’ordre.',
      manches: [
        q('Pour combien de personnes est cette recette ?', ['2 personnes', '4 personnes', '6 personnes'], 1, 'Regarde tout en haut de la recette, juste sous le titre.', 'Oui ! C’est écrit sous le titre : pour 4 personnes.'),
        q('Combien de fraises faut-il ?', ['200 g', '2 fraises', '100 g'], 0, 'Cherche le mot « fraises » dans la liste des ingrédients.', 'Oui : 200 g de fraises. Le « g » veut dire grammes.'),
        q('Que fait-on en tout premier ?', ['On coupe les fruits', 'On ajoute le miel', 'On se lave les mains'], 2, 'Lis bien l’étape numéro 1.', 'Oui ! On commence toujours par se laver les mains.'),
        q('Que fait-on avec l’orange ?', ['On la coupe en morceaux', 'On la presse pour son jus', 'On la laisse entière'], 1, 'Relis l’étape 3.', 'Oui : on presse l’orange, et son jus arrose les fruits.'),
        q('Combien de temps la salade attend-elle au frais ?', ['3 minutes', '3 heures', '30 minutes'], 2, 'La réponse est dans la dernière étape.', 'Oui, 30 minutes : une demi-heure.')
      ].map(function (m) { m.recette = 'saladeFruits'; return m; }) },
    { id: 'unites', titre: 'Balance, verre ou cuillère ?', icone: 'balance', savais: 'On pèse en grammes, on mesure les liquides en litres. Pour un tout petit peu, une cuillère suffit.',
      manches: [
        { type: 'tri', consigne: 'Quel instrument faut-il pour mesurer chaque ingrédient ?', bacs: ['balance', 'verredoseur', 'cuilleres'], items: [
          tx('250 g de farine', null, 'balance', 'Les grammes (g) se pèsent : il faut la balance.'),
          tx('1 L de lait', null, 'verredoseur', 'Le litre (L) mesure les liquides : on prend le verre doseur.'),
          tx('1 cuillère à café de sel', null, 'cuilleres', 'Pour une toute petite quantité, la cuillère suffit.'),
          tx('50 cl d’eau', null, 'verredoseur', 'Les centilitres (cl) mesurent aussi les liquides. 50 cl, c’est un demi-litre.'),
          tx('500 g de carottes', null, 'balance', '500 g : ce sont des grammes, on pèse avec la balance.'),
          tx('2 cuillères à soupe d’huile', null, 'cuilleres', 'C’est écrit dans la recette : on compte 2 cuillères à soupe.')] },
        q('1 kilogramme (1 kg), c’est…', ['100 g', '1 000 g', '10 g'], 1, '« Kilo » veut dire mille.', 'Oui : 1 kg = 1 000 g. Un paquet de farine pèse souvent 1 kg.', 'balance'),
        q('1 litre (1 L), c’est…', ['10 cl', '1 000 cl', '100 cl'], 2, '« Centi » : il en faut cent pour faire un litre.', 'Oui : 1 L = 100 cl. Une brique de lait contient souvent 1 litre.', 'verredoseur'),
        q('Laquelle contient le plus ?', ['La cuillère à soupe', 'La cuillère à café', 'Elles contiennent autant'], 0, 'Regarde le dessin : l’une est bien plus grande que l’autre.', 'Oui ! Une cuillère à soupe contient à peu près 3 cuillères à café.', 'cuilleres')] },
    { id: 'prudent', titre: 'Chef prudent', icone: 'savon', savais: 'Un bon chef a les mains propres, et demande de l’aide pour ce qui coupe et ce qui brûle.',
      manches: [
        { type: 'tri', consigne: 'En cuisine, que peux-tu faire seul ? Pour quoi faut-il un adulte ?', bacs: ['seul', 'adulte'], items: [
          tx('Laver les légumes', 'passoireL', 'seul', 'Laver les légumes : rien ne coupe, rien ne brûle. Tu peux le faire seul.'),
          tx('Couper avec un couteau pointu', 'couteau', 'adulte', 'Un couteau pointu peut blesser : un adulte t’aide, ou le fait pour toi.'),
          tx('Mettre la table', 'table', 'seul', 'Mettre la table, tu peux le faire seul. Merci, chef !'),
          tx('Sortir le plat du four', 'four', 'adulte', 'Le four est brûlant : c’est toujours un adulte qui sort le plat.'),
          tx('Mélanger la pâte froide', 'saladier', 'seul', 'Mélanger dans le saladier, loin du feu : tu peux le faire seul.'),
          tx('Verser l’eau bouillante', 'bouilloire', 'adulte', 'L’eau bouillante brûle très fort : c’est un adulte qui la verse.'),
          tx('Me laver les mains', 'savon', 'seul', 'Se laver les mains, tu sais le faire seul, et c’est le premier geste du chef.'),
          tx('Allumer la plaque de cuisson', 'plaque', 'adulte', 'On n’allume jamais la plaque sans un adulte.')] },
        q('Avant de cuisiner, que fais-tu en premier ?', ['Je goûte les ingrédients', 'Je me lave les mains avec du savon', 'J’allume le four'], 1, 'Sur nos mains, il y a des microbes invisibles. Comment les enlever ?', 'Oui ! On frotte bien avec du savon pendant 30 secondes, puis on rince.', 'savon'),
        q('Tu viens de casser des œufs crus. Et maintenant ?', ['Je continue sans rien faire', 'Je m’essuie sur mon pantalon', 'Je me relave les mains'], 2, 'L’œuf cru peut porter des microbes : il ne faut pas les promener partout.', 'Oui ! Après l’œuf, la viande ou le poisson crus, on se relave les mains.', 'oeuf'),
        q('Sur le feu, de quel côté tourne-t-on le manche de la casserole ?', ['Vers l’intérieur, au-dessus du plan de travail', 'Vers le bord, pour l’attraper vite', 'Peu importe'], 0, 'Imagine quelqu’un qui passe tout près, et qui accroche le manche…', 'Oui ! Manche tourné vers l’intérieur : personne ne renverse la casserole en passant.', 'casserole')] },
    { id: 'saisons', titre: 'Les quatre saisons', icone: 'automne', savais: 'Un fruit de saison, cueilli près de chez nous, a plus de goût et voyage moins.',
      manches: [{ type: 'tri', consigne: 'En France, à quelle saison récolte-t-on surtout ces fruits et légumes ?', bacs: ['printemps', 'ete', 'automne', 'hiver'], items: [
        t('fraise', 'printemps', 'En France, les fraises mûrissent au printemps, surtout en mai et en juin.'),
        t('potiron', 'automne', 'Le potiron se récolte en automne.'),
        t('tomate', 'ete', 'La tomate a besoin de beaucoup de soleil : elle mûrit en été.'),
        t('poireau', 'hiver', 'Le poireau ne craint pas le froid : on le récolte tout l’hiver.'),
        t('asperge', 'printemps', 'Les asperges sortent de terre au printemps, d’avril à juin.'),
        t('chataigne', 'automne', 'Les châtaignes tombent des arbres en automne, en octobre et en novembre.'),
        t('pasteque', 'ete', 'La pastèque, gorgée d’eau, se récolte en été.'),
        t('clementine', 'hiver', 'La clémentine se mange surtout en hiver. En Corse, on la cueille de novembre à janvier.')], plus: [
        t('pomme', 'automne', 'On cueille la plupart des pommes en automne. Bien rangées, elles se gardent tout l’hiver.'), t('orange', 'hiver', 'L’orange est un fruit d’hiver. En France, elle pousse surtout en Corse.')] }] },
    { id: 'double', titre: 'Deux fois plus d’invités', icone: 'double', savais: 'Doubler, c’est ajouter le nombre à lui-même : 150 + 150 = 300.',
      manches: [
        { type: 'quantites', titre: 'Le guacamole', sous: 'Mexique', plat: 'guacamole', de: 2, vers: 4, lignes: [
          { q: 2, un: 'avocat mûr', des: 'avocats mûrs', pas: 1 }, { q: 1, un: 'tomate', des: 'tomates', pas: 1 }, { q: 1, ou: [2], un: 'citron vert', des: 'citrons verts', pas: 1 }, { q: 4, ou: [3, 5, 6], un: 'brin de coriandre', des: 'brins de coriandre', pas: 1 }] },
        { type: 'quantites', titre: 'Le dal', sous: 'Inde', plat: 'dal', de: 3, vers: 6, lignes: [
          { q: 150, ou: [200, 250], u: 'g', nom: 'de lentilles corail', pas: 50 }, { q: 40, ou: [50, 60], u: 'cl', nom: 'd’eau', pas: 10 }, { q: 1, un: 'oignon', des: 'oignons', pas: 1 }, { q: 2, ou: [3], un: 'cuillère à café d’épices', des: 'cuillères à café d’épices', pas: 1 }] }] },
    { id: 'ordre', titre: 'Dans le bon ordre', icone: 'toque', savais: 'Si on mélange les étapes, la recette ne marche plus : l’ordre compte !',
      manches: [
        { type: 'ordre', titre: 'La pâte à pizza', plat: 'pizza', etapes: [
          { txt: 'Mélange la farine, l’eau, la levure et le sel.', aide: 'Pour faire une pâte, on commence par réunir les ingrédients.' },
          { txt: 'Pétris la pâte jusqu’à ce qu’elle soit bien lisse.', aide: 'Une fois les ingrédients mélangés, on pétrit la pâte.' },
          { txt: 'Laisse reposer 1 heure : la pâte gonfle.', aide: 'La pâte doit gonfler avant d’être étalée.' },
          { txt: 'Étale la pâte, puis ajoute la sauce tomate et la mozzarella.', aide: 'On garnit la pizza avant de la cuire.' },
          { txt: 'Un adulte la glisse dans le four très chaud.', aide: 'La cuisson vient en dernier, et c’est un adulte qui s’occupe du four.' }] },
        { type: 'ordre', titre: 'La ratatouille', plat: 'ratatouille', etapes: [
          { txt: 'Lave-toi les mains, puis lave les légumes.', aide: 'On commence toujours par se laver les mains.' },
          { txt: 'Avec un adulte, coupe les légumes en morceaux.', aide: 'Les légumes sont propres : maintenant, on peut les couper.' },
          { txt: 'Verse les morceaux dans la cocotte, avec un filet d’huile d’olive.', aide: 'Une fois coupés, les morceaux vont dans la cocotte.' },
          { txt: 'Un adulte allume le feu : les légumes mijotent 45 minutes.', aide: 'Tout est dans la cocotte : c’est le moment de cuire.' },
          { txt: 'Sers la ratatouille, chaude ou froide.', aide: 'On sert le plat à la toute fin, quand il est cuit.' }] }] },
    { id: 'moitie', titre: 'Moitié moins', icone: 'moitie', savais: 'Prendre la moitié, c’est partager en deux parts égales : la moitié de 600, c’est 300.',
      manches: [
        { type: 'quantites', titre: 'La ratatouille', sous: 'France', plat: 'ratatouille', de: 8, vers: 4, lignes: [
          { q: 4, ou: [6], un: 'courgette', des: 'courgettes', pas: 1 }, { q: 2, un: 'aubergine', des: 'aubergines', pas: 1 }, { q: 6, ou: [8, 10], un: 'tomate', des: 'tomates', pas: 1 }, { q: 2, ou: [4], un: 'poivron', des: 'poivrons', pas: 1 }] },
        { type: 'quantites', titre: 'Le thiéboudiène', sous: 'Sénégal', plat: 'thieb', de: 6, vers: 3, lignes: [
          { q: 600, ou: [400, 500], u: 'g', nom: 'de riz', pas: 50 }, { q: 500, ou: [600, 800], u: 'g', nom: 'de poisson', pas: 50 }, { q: 4, ou: [6], un: 'carotte', des: 'carottes', pas: 1 }, { q: 2, un: 'oignon', des: 'oignons', pas: 1 }] }] },
    { id: 'tour', titre: 'Le grand tour', icone: 'thieb', savais: 'Du Brésil au Japon, tu as fait le tour de la Terre en sept assiettes !',
      manches: [{ type: 'carte', etiquettes: false, plats: ['thieb', 'feijoada', 'dal', 'sushi', 'jiaozi', 'tajine', 'pho'] }] },
    { id: 'banquet', titre: 'Le banquet des chefs', icone: 'banquet', savais: 'Lire, mesurer, respecter les saisons, rester prudent : tu cuisines comme un chef.',
      manches: [
        q('Quel ingrédient trouve-t-on dans tous les sushis ?', ['Des pâtes', 'Du riz', 'Des lentilles'], 1, 'C’est une céréale blanche, qu’on cuit puis qu’on parfume au vinaigre.', 'Oui ! Sans riz vinaigré, pas de sushi.', 'sushi'),
        q('Avec quoi fabrique-t-on la tortilla traditionnelle des tacos ?', ['Du maïs', 'Du riz', 'Des pommes de terre'], 0, 'C’est une céréale aux grains jaunes, cultivée au Mexique depuis très longtemps.', 'Oui : la tortilla est une galette de maïs.', 'tacos'),
        q('Dans quel pays le thiéboudiène, le « riz au poisson », est-il le plat national ?', ['Au Japon', 'Au Brésil', 'Au Sénégal'], 2, 'Son nom vient du wolof, une langue parlée en Afrique de l’Ouest.', 'Oui, au Sénégal ! En wolof, « thiéb » veut dire riz.', 'thieb'),
        q('La recette est pour 4 personnes, mais vous êtes 8 à table. Que fais-tu ?', ['Je divise tout par deux', 'Je double toutes les quantités', 'Je ne change rien'], 1, '8, c’est deux fois 4 : il faut deux fois plus de tout.', 'Oui ! Deux fois plus d’invités, deux fois plus de chaque ingrédient.', 'double'),
        q('Il faut 300 g de riz pour 6 personnes. Et pour 3 personnes ?', ['600 g', '100 g', '150 g'], 2, '3 personnes, c’est la moitié de 6. Cherche la moitié de 300.', 'Oui : 150 + 150 = 300. La moitié de 300 g, c’est 150 g.', 'moitie'),
        q('En France, à quelle saison les tomates mûrissent-elles au jardin ?', ['En été', 'En hiver', 'Au printemps'], 0, 'La tomate a besoin de beaucoup de soleil et de chaleur.', 'Oui, en été : le soleil les rend rouges et sucrées.', 'tomate'),
        q('Le gratin est cuit. Qui le sort du four ?', ['Moi, avec un torchon', 'Le plus rapide', 'Un adulte, toujours'], 2, 'Le four et le plat sont brûlants.', 'Oui : le four, c’est toujours l’affaire d’un adulte.', 'four'),
        q('Avec quoi prépare-t-on le dal, en Inde ?', ['Des lentilles', 'Des nouilles', 'Du poisson'], 0, 'Ce sont de petites graines rondes, qui mijotent longtemps avec des épices.', 'Oui, des lentilles ! Le dal se mange avec du riz ou du pain.', 'dal')] }
  ];

  /* Les manches d'une partie : tirées dans la mission et sa réserve (`plus`), dans un ordre qui change.
     Un tri garde autant d'objets par bac ; une recette à doubler peut changer de quantités (`ou`) ; les réponses d'une question se mélangent. */
  function melange(t) { var a = t.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  function copie(o, change) { var r = {}, k; for (k in o) r[k] = o[k]; for (k in change) r[k] = change[k]; return r; }
  function manche(k) {
    if (k['var']) return manche(melange(k['var'])[0]);   // une version parmi plusieurs
    if (k.type === 'tri' && k.plus) return copie(k, { items: k.bacs.reduce(function (r, b) {
      function ici(x) { return x.bac === b; }
      return r.concat(melange(k.items.concat(k.plus).filter(ici)).slice(0, k.items.filter(ici).length));
    }, []) });
    if (k.type === 'carte') return copie(k, { plats: melange(k.plats) });
    if (k.type === 'quantites') return copie(k, { lignes: k.lignes.map(function (l) { return l.ou ? copie(l, { q: melange(l.ou.concat(l.q))[0] }) : l; }) });
    if (k.type === 'qcm') { var o = melange([0, 1, 2]); return copie(k, { choix: o.map(function (i) { return k.choix[i]; }), bon: o.indexOf(k.bon) }); }
    return k;
  }
  function tirage(m) {
    var L = m.manches;
    if (L[0].type === 'trouve') L = melange(L.concat(m.plus || [])).slice(0, L.length);
    // les questions se mélangent entre elles, sauf la lecture de recette, qui suit le texte
    else if (L.some(function (k) { return k.type === 'qcm'; }) && !L[0].recette) L = L.filter(function (k) { return k.type !== 'qcm'; }).concat(melange(L.filter(function (k) { return k.type === 'qcm'; })));
    return L.map(manche);
  }

  var Donnees = { tirage: tirage,  ALIMENTS: ALIMENTS, BACS: BACS, PAYS: PAYS, PLATS: PLATS, RECETTES: RECETTES, MISSIONS: MISSIONS };
  if (typeof module !== 'undefined' && module.exports) module.exports = Donnees; else racine.Donnees = Donnees;
})(typeof window !== 'undefined' ? window : this);
