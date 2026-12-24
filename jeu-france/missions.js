// Les missions des deux âges et les repères posés à la main (monuments, embouchures, mers).
// Chaque question dit sa bonne réponse (bon) et l'aide qui l'explique : verifier.js les contrôle une par une.
// D'une partie à l'autre, l'étape change (jeu.js, composer) :
//   - les questions sont posées dans un ordre tiré au sort (rang : 1 = après les autres, 2 = en dernier ; ordre : 1 = ordre gardé) ;
//   - « tire: { lot: n } » ne garde que n questions, au hasard, parmi celles du lot ;
//   - « leurres: { parmi, n } » tire au sort les mauvaises réponses posées sur la carte à côté de la bonne ;
//   - retiens : la phrase à retenir, redite sur le carton de fin d'étape.
(function (racine) {
  'use strict';

  // ---- repères en latitude / longitude (posés à la main, voir SOURCES.md) ----
  var REPERES = {
    lieux: {
      eiffel:    { nom: 'la tour Eiffel', lat: 48.858, lon: 2.294, region: 'idf', dessin: 'eiffel' },
      msm:       { nom: 'le Mont-Saint-Michel', lat: 48.636, lon: -1.511, region: 'nor', dessin: 'msm' },
      chambord:  { nom: 'le château de Chambord', lat: 47.616, lon: 1.517, region: 'cvl', dessin: 'chambord' },
      carnac:    { nom: 'les menhirs de Carnac', lat: 47.585, lon: -3.078, region: 'bre', dessin: 'carnac' },
      gard:      { nom: 'le pont du Gard', lat: 43.947, lon: 4.535, region: 'occ', dessin: 'gard' },
      blanc:     { nom: 'le mont Blanc', lat: 45.85, lon: 6.8, region: 'ara', dessin: 'blanc' },
      pilat:     { nom: 'la dune du Pilat', lat: 44.589, lon: -1.213, region: 'naq', dessin: 'pilat' },
      bretzel:   { nom: 'le bretzel', lat: 48.58, lon: 7.75, region: 'ges', dessin: 'bretzel' },
      camembert: { nom: 'le camembert', lat: 48.893, lon: 0.177, region: 'nor', dessin: 'camembert' }
    },
    bouches: {                       // là où chaque fleuve rejoint la mer
      seine:   { nom: 'la Manche', lat: 49.45, lon: 0.2, fleuve: 'seine' },
      loire:   { nom: 'l’océan Atlantique', lat: 47.27, lon: -2.15, fleuve: 'loire' },
      garonne: { nom: 'l’océan Atlantique', lat: 45.55, lon: -1.05, fleuve: 'garonne' },
      rhone:   { nom: 'la mer Méditerranée', lat: 43.33, lon: 4.85, fleuve: 'rhone' }
    },
    mers: {                          // boite : [ouest, sud, est, nord] ; la terre, dessinée par-dessus, n'en fait pas partie
      manche:       { nom: 'la Manche', mot: ['Manche'], lat: 50.1, lon: -1.2, boite: [-6.6, 48.45, 1.9, 51.7] },
      atlantique:   { nom: 'l’océan Atlantique', mot: ['océan', 'Atlantique'], lat: 46.75, lon: -4.3, boite: [-6.6, 40.9, -0.9, 48.45] },
      mediterranee: { nom: 'la mer Méditerranée', mot: ['mer', 'Méditerranée'], lat: 42.45, lon: 5.9, boite: [2.9, 40.9, 10.6, 44.45] }
    },
    centres: {                       // là où l'aide clignote pour ces massifs : du côté français (leur contour déborde sur la Suisse et l'Italie)
      'massif:alpes': { lat: 45.0, lon: 6.35 }, 'massif:jura': { lat: 47.14, lon: 6.65 }
    },
    zones: {                         // un point sûr de chaque grand milieu, pour l'aide
      mer: { lat: 46.1, lon: -4.2 }, terre: { lat: 47.3, lon: 2.3 }, montagne: { lat: 45.0, lon: 6.4 }, campagne: { lat: 48.25, lon: 1.4 }
    },
    decor: {                         // petits dessins posés sur la carte des 4 ans
      arbres: [[48.3, 1.2], [47.4, 0.3], [46.5, -0.4], [49.6, 2.9], [48.2, -2.9], [44.2, 0.2], [48.7, 4.6], [46.9, 1.9], [45.7, 0.4], [47.7, 3.9], [49.2, 0.3], [43.7, 0.6]],
      voiliers: [[46.9, -4.6], [50.25, -2.6], [42.7, 4.9], [44.3, -3.3], [41.9, 6.6]],
      poissons: [[45.4, -4.9], [48.0, -5.9], [42.2, 3.9], [43.2, 8.1]]
    }
  };

  var NSEO = [{ id: 'nord', mot: 'nord' }, { id: 'ouest', mot: 'ouest' }, { id: 'est', mot: 'est' }, { id: 'sud', mot: 'sud' }];
  var PAYSAGES4 = [{ id: 'mer', dessin: 'p-mer', mot: 'la mer' }, { id: 'montagne', dessin: 'p-montagne', mot: 'la montagne' }, { id: 'campagne', dessin: 'p-campagne', mot: 'la campagne' }, { id: 'ville', dessin: 'p-ville', mot: 'la ville' }];
  var PAYSAGES3 = PAYSAGES4.slice(0, 3);
  var FLEUVES = [{ id: 'seine', mot: 'la Seine' }, { id: 'loire', mot: 'la Loire' }, { id: 'garonne', mot: 'la Garonne' }, { id: 'rhone', mot: 'le Rhône' }];
  var OM = [{ id: 'guadeloupe', om: 1 }, { id: 'martinique', om: 1 }, { id: 'guyane', om: 1 }, { id: 'mayotte', om: 1 }, { id: 'reunion', om: 1 }];
  var MER_TERRE = ['zone:mer', 'zone:terre'], MILIEUX = ['zone:mer', 'zone:montagne', 'zone:campagne'];
  var AIDE_MER = 'La mer, c’est tout le bleu de la carte.', AIDE_TERRE = 'La terre, c’est là où l’on marche : tout ce qui n’est pas bleu.';
  var AUTRES_VILLES = ['marseille', 'bordeaux', 'strasbourg', 'brest', 'lyon', 'lille', 'nantes', 'toulouse'].map(function (v) { return 'ville:' + v; });   // toutes loin de Paris et loin les unes des autres
  var AIDE_MONT = 'Les montagnes, ce sont les petits pics dessinés sur la carte.', AIDE_CHAMPS = 'Les grands champs sont là où la carte est toute verte et toute plate, sans montagne.';

  // ======================= 4 ans =======================
  var m4 = [
    { id: 'a1', titre: 'Mer ou terre ?', icone: 'bateau', calques: { decor: 1, massifs: 1 }, tire: { terre: 3 },
      intro: 'Voici la France ! Le bleu, c’est la mer. Le reste, c’est la terre.', retiens: 'Sur la carte, le bleu, c’est la mer. Le reste, c’est la terre.',
      questions: [
        { id: 'bateau', t: 'Où va le bateau ?', dit: 'Le bateau flotte sur l’eau. Touche la mer !', montre: 'bateau', cibles: MER_TERRE, bon: 'zone:mer', aide: AIDE_MER + ' Le bateau flotte sur l’eau.', bravo: 'Oui ! Le bateau vogue sur la mer.' },
        { id: 'vache', lot: 'terre', t: 'Où va la vache ?', dit: 'La vache broute de l’herbe. Touche la terre !', montre: 'vache', cibles: MER_TERRE, bon: 'zone:terre', aide: AIDE_TERRE + ' La vache broute l’herbe.', bravo: 'Oui ! La vache vit sur la terre.' },
        { id: 'poisson', t: 'Où va le poisson ?', dit: 'Le poisson nage. Où va-t-il ?', montre: 'poisson', cibles: MER_TERRE, bon: 'zone:mer', aide: AIDE_MER + ' Le poisson nage dans l’eau.', bravo: 'Oui ! Le poisson nage dans la mer.' },
        { id: 'maison', lot: 'terre', t: 'Où va la maison ?', dit: 'Où construit-on la maison ?', montre: 'maison', cibles: MER_TERRE, bon: 'zone:terre', aide: AIDE_TERRE + ' On construit les maisons sur la terre.', bravo: 'Oui ! La maison est sur la terre.' },
        { id: 'dauphin', t: 'Où va le dauphin ?', dit: 'Le dauphin saute dans les vagues. Où va-t-il ?', montre: 'dauphin', cibles: MER_TERRE, bon: 'zone:mer', aide: AIDE_MER + ' Le dauphin vit dans la mer.', bravo: 'Oui ! Le dauphin vit dans la mer.' },
        { id: 'arbre', lot: 'terre', t: 'Où va l’arbre ?', dit: 'Où pousse l’arbre ?', montre: 'arbre', cibles: MER_TERRE, bon: 'zone:terre', aide: AIDE_TERRE + ' L’arbre pousse dans la terre.', bravo: 'Oui ! L’arbre pousse sur la terre.' },
        { id: 'tracteur', lot: 'terre', t: 'Où va le tracteur ?', dit: 'Où roule le tracteur ?', montre: 'tracteur', cibles: MER_TERRE, bon: 'zone:terre', aide: AIDE_TERRE + ' Le tracteur roule dans les champs.', bravo: 'Oui ! Le tracteur roule sur la terre.' },
        { id: 'poule', lot: 'terre', t: 'Où va la poule ?', dit: 'Où picore la poule ?', montre: 'poule', cibles: MER_TERRE, bon: 'zone:terre', aide: AIDE_TERRE + ' La poule picore sur la terre.', bravo: 'Oui ! La poule vit sur la terre.' }
      ] },
    { id: 'a2', titre: 'Les paysages', icone: 'p-montagne', sansCarte: 1, melange: 1, tire: { devinette: 3 },
      intro: 'En France, il y a la mer, la montagne, la campagne et la ville.', retiens: 'En France, il y a la mer, la montagne, la campagne et la ville.',
      questions: [
        { id: 'mer', t: 'Montre la mer.', choix: PAYSAGES4, bon: 'mer', aide: 'La mer, c’est une très grande étendue d’eau salée, avec des vagues et des plages.', bravo: 'Oui, c’est la mer !' },
        { id: 'montagne', t: 'Montre la montagne.', choix: PAYSAGES4, bon: 'montagne', aide: 'La montagne monte très haut, jusqu’à la neige.', bravo: 'Oui, c’est la montagne !' },
        { id: 'ville', t: 'Montre la ville.', choix: PAYSAGES4, bon: 'ville', aide: 'En ville, il y a beaucoup de maisons, d’immeubles et de rues.', bravo: 'Oui, c’est la ville !' },
        { id: 'campagne', t: 'Montre la campagne.', choix: PAYSAGES4, bon: 'campagne', aide: 'À la campagne, il y a des champs, des fermes et des animaux.', bravo: 'Oui, c’est la campagne !' },
        { id: 'neige', lot: 'devinette', rang: 1, t: 'Où y a-t-il de la neige tout en haut ?', choix: PAYSAGES4, bon: 'montagne', aide: 'Tout en haut des montagnes, il fait très froid : la neige y reste longtemps.', bravo: 'Oui ! La neige est en haut de la montagne.' },
        { id: 'sable', lot: 'devinette', rang: 1, t: 'Où fait-on des châteaux de sable ?', choix: PAYSAGES4, bon: 'mer', aide: 'Le sable se trouve sur la plage, au bord de la mer.', bravo: 'Oui ! Sur la plage, au bord de la mer.' },
        { id: 'immeubles', lot: 'devinette', rang: 1, t: 'Où y a-t-il beaucoup d’immeubles ?', choix: PAYSAGES4, bon: 'ville', aide: 'Les immeubles, ce sont de grandes maisons à étages. Il y en a beaucoup en ville.', bravo: 'Oui ! Les immeubles sont en ville.' },
        { id: 'ferme', lot: 'devinette', rang: 1, t: 'Où trouve-t-on la ferme ?', choix: PAYSAGES4, bon: 'campagne', aide: 'La ferme est à la campagne, au milieu des champs.', bravo: 'Oui ! La ferme est à la campagne.' },
        { id: 'voilier', lot: 'devinette', rang: 1, t: 'Où navigue le voilier ?', choix: PAYSAGES4, bon: 'mer', aide: 'Le voilier avance sur l’eau, poussé par le vent : il navigue sur la mer.', bravo: 'Oui ! Le voilier navigue sur la mer.' },
        { id: 'voitures', lot: 'devinette', rang: 1, t: 'Où y a-t-il beaucoup de rues et de voitures ?', choix: PAYSAGES4, bon: 'ville', aide: 'En ville, les maisons se serrent le long des rues, et beaucoup de voitures y roulent.', bravo: 'Oui ! Les rues et les voitures sont en ville.' }
      ] },
    // de plus en plus de villes autour de Paris, jamais les mêmes ; jamais moins de trois points : on ne gagne pas au hasard
    { id: 'a3', titre: 'Où est Paris ?', icone: 'eiffel', calques: { fleuves: ['seine'], massifs: 1 }, ordre: 1,
      intro: 'Voici Paris, la capitale de la France. Regarde bien où elle est !', demo: 'ville:paris', retiens: 'Paris est la capitale de la France. Elle est en haut de la carte, au bord d’un fleuve : la Seine.',
      questions: [2, 3, 4, 5].map(function (n, i) {
        return { id: 'paris' + (i + 1), t: 'Touche Paris !', dit: i ? 'Et maintenant, où est Paris ?' : 'À toi ! Touche Paris.', cibles: ['ville:paris'], leurres: { parmi: AUTRES_VILLES, n: n }, bon: 'ville:paris',
          aide: 'Paris est ici, en haut de la carte, là où passe un fleuve : la Seine.', bravo: 'Bravo ! Voilà Paris et sa tour Eiffel.', revele: 'eiffel' };
      }) },
    { id: 'a4', titre: 'Qui habite où ?', icone: 'marmotte', sansCarte: 1, melange: 1,
      intro: 'Chaque animal a sa maison : la mer, la montagne ou la campagne.', retiens: 'Le dauphin vit dans la mer, la marmotte dans la montagne, la vache à la campagne.',
      questions: [
        { id: 'dauphin', t: 'Où vit le dauphin ?', montre: 'dauphin', choix: PAYSAGES3, bon: 'mer', aide: 'Le dauphin nage dans la mer.', bravo: 'Oui ! Le dauphin vit dans la mer.' },
        { id: 'marmotte', t: 'Où vit la marmotte ?', montre: 'marmotte', choix: PAYSAGES3, bon: 'montagne', aide: 'La marmotte creuse son terrier dans la montagne. Elle dort tout l’hiver.', bravo: 'Oui ! La marmotte vit dans la montagne.' },
        { id: 'vache', t: 'Où vit la vache ?', dit: 'La vache habite à la ferme, au milieu des champs. Où est-ce ?', montre: 'vache', choix: PAYSAGES3, bon: 'campagne', aide: 'La ferme est à la campagne, avec des champs et des prés. L’été, certaines vaches vont aussi à la montagne.', bravo: 'Oui ! La vache vit à la campagne.' },
        { id: 'poisson', t: 'Où vit le poisson ?', montre: 'poisson', choix: PAYSAGES3, bon: 'mer', aide: 'Ce poisson nage dans l’eau de la mer.', bravo: 'Oui ! Le poisson vit dans la mer.' },
        { id: 'bouquetin', t: 'Où vit le bouquetin ?', montre: 'bouquetin', choix: PAYSAGES3, bon: 'montagne', aide: 'Le bouquetin grimpe sur les rochers de la montagne avec ses grandes cornes.', bravo: 'Oui ! Le bouquetin grimpe dans la montagne.' },
        { id: 'poule', t: 'Où vit la poule ?', montre: 'poule', choix: PAYSAGES3, bon: 'campagne', aide: 'La poule vit à la ferme, à la campagne.', bravo: 'Oui ! La poule vit à la campagne.' }
      ] },
    { id: 'a5', titre: 'Mer, montagne ou champs ?', icone: 'tracteur', calques: { decor: 1, massifs: 1 }, tire: { mer: 2 },
      intro: 'Sur la carte, il y a la mer en bleu, les montagnes avec leurs pics, et les grands champs tout plats.', retiens: 'Sur la carte, la mer est bleue, les montagnes ont des pics, et les grands champs sont tout plats.',
      questions: [
        { id: 'marmotte', t: 'Où va la marmotte ?', dit: 'La marmotte habite la montagne. Touche une montagne !', montre: 'marmotte', cibles: MILIEUX, bon: 'zone:montagne', aide: AIDE_MONT + ' La marmotte y habite.', bravo: 'Oui ! La marmotte est dans la montagne.' },
        { id: 'bateau', lot: 'mer', t: 'Où va le bateau ?', dit: 'Où va le bateau ?', montre: 'bateau', cibles: MILIEUX, bon: 'zone:mer', aide: AIDE_MER + ' Le bateau flotte sur l’eau.', bravo: 'Oui ! Le bateau est sur la mer.' },
        { id: 'tracteur', t: 'Où va le tracteur ?', dit: 'Le tracteur travaille dans les grands champs tout plats. Où va-t-il ?', montre: 'tracteur', cibles: MILIEUX, bon: 'zone:campagne', aide: AIDE_CHAMPS + ' Le tracteur y travaille.', bravo: 'Oui ! Le tracteur est dans les champs.' },
        { id: 'bouquetin', t: 'Où va le bouquetin ?', dit: 'Où va le bouquetin ?', montre: 'bouquetin', cibles: MILIEUX, bon: 'zone:montagne', aide: AIDE_MONT + ' Le bouquetin grimpe sur les rochers.', bravo: 'Oui ! Le bouquetin grimpe dans la montagne.' },
        { id: 'poisson', lot: 'mer', t: 'Où va le poisson ?', dit: 'Où va le poisson ?', montre: 'poisson', cibles: MILIEUX, bon: 'zone:mer', aide: AIDE_MER + ' Le poisson nage dans l’eau.', bravo: 'Oui ! Le poisson est dans la mer.' },
        { id: 'dauphin', lot: 'mer', t: 'Où va le dauphin ?', dit: 'Où va le dauphin ?', montre: 'dauphin', cibles: MILIEUX, bon: 'zone:mer', aide: AIDE_MER + ' Le dauphin vit dans la mer.', bravo: 'Oui ! Le dauphin est dans la mer.' }
      ] },
    { id: 'a6', titre: 'Le chemin de l’eau', icone: 'goutte', calques: { fleuves: ['seine', 'loire', 'garonne', 'rhone'], massifs: 1, bouches: 1 },
      intro: 'L’eau des fleuves descend des collines et des montagnes, et coule jusqu’à la mer.', retiens: 'L’eau des fleuves coule toujours jusqu’à la mer.',
      questions: ['seine', 'rhone', 'loire', 'garonne'].map(function (f) {
        var nom = { seine: 'la Seine', loire: 'la Loire', garonne: 'la Garonne', rhone: 'le Rhône' }[f], passe = { seine: 'Elle passe à Paris.', loire: 'C’est le plus long fleuve de France.', garonne: 'Elle descend des montagnes des Pyrénées.', rhone: 'Il descend des montagnes des Alpes.' }[f];
        return { id: f, t: 'Où arrive le petit bateau ?', dit: 'Et ce bateau-là ? Suis le fleuve jusqu’à la mer.', dit1: 'Suis le fleuve avec ton doigt. Où le petit bateau arrive-t-il dans la mer ?', fleuve: f, cibles: ['bouche:seine', 'bouche:loire', 'bouche:garonne', 'bouche:rhone'], bon: 'bouche:' + f,
          aide: 'Pars du petit bateau et suis le trait bleu qui brille, jusqu’au bout.', bravo: 'Bravo ! Ce fleuve, c’est ' + nom + '. ' + passe };
      }) },
    { id: 'a7', titre: 'En haut, en bas', icone: 'fleches', calques: { massifs: 1 },
      intro: 'Sur la carte, il y a des villes en haut, en bas et au milieu.', retiens: 'Lille est tout en haut de la carte. Marseille est tout en bas, au bord de la mer.',
      questions: [
        { id: 'haut', t: 'La ville tout en haut ?', dit: 'Touche la ville qui est tout en haut de la carte.', cibles: ['ville:lille', 'ville:clermont', 'ville:marseille', 'ville:brest'], bon: 'ville:lille', aide: 'En haut, c’est vers le haut de l’écran. Cette ville s’appelle Lille.', bravo: 'Oui ! C’est Lille, tout en haut.', nomme: 1 },
        { id: 'bas', t: 'La ville tout en bas ?', dit: 'Touche la ville qui est tout en bas, au bord de la mer.', cibles: ['ville:lille', 'ville:clermont', 'ville:marseille', 'ville:brest'], bon: 'ville:marseille', aide: 'En bas, c’est vers le bas de l’écran. Cette ville s’appelle Marseille.', bravo: 'Oui ! C’est Marseille, au bord de la mer.', nomme: 1 },
        { id: 'milieu', t: 'La ville au milieu ?', dit: 'Touche la ville qui est au milieu de la France.', cibles: ['ville:lille', 'ville:clermont', 'ville:marseille', 'ville:brest'], bon: 'ville:clermont', aide: 'Au milieu, c’est loin de tous les bords. Cette ville s’appelle Clermont-Ferrand.', bravo: 'Oui ! C’est Clermont-Ferrand, au milieu.', nomme: 1 },
        { id: 'paris', rang: 1, t: 'Et Paris ?', dit: 'Tu te souviens ? Touche Paris, la capitale.', cibles: ['ville:paris', 'ville:lille', 'ville:clermont', 'ville:marseille', 'ville:brest'], bon: 'ville:paris', aide: 'Paris est ici, en haut de la carte, juste sous Lille.', bravo: 'Oui ! Voilà Paris.', revele: 'eiffel' }
      ] },
    { id: 'a8', titre: 'Le grand voyage en ballon', icone: 'ballon', calques: { decor: 1, massifs: 1, fleuves: ['seine'], ballon: 'paris' },
      intro: 'Le ballon s’envole de Paris pour un grand voyage !', retiens: 'En France, il y a des mers, des montagnes, des champs et des villes. La capitale, c’est Paris.',
      questions: [
        { id: 'mer', t: 'Emmène le ballon à la mer.', dit: 'Le ballon veut voir la mer. Touche la mer !', cibles: MILIEUX, bon: 'zone:mer', aide: AIDE_MER, bravo: 'Le ballon survole la mer !', vol: 1 },
        { id: 'montagne', t: 'Emmène le ballon à la montagne.', dit: 'Le ballon veut voir la montagne. Touche une montagne !', cibles: MILIEUX, bon: 'zone:montagne', aide: AIDE_MONT, bravo: 'Le ballon passe au-dessus des montagnes !', vol: 1 },
        { id: 'bas', t: 'La ville tout en bas ?', dit: 'Le ballon va dans la ville tout en bas de la carte. Touche-la !', cibles: ['ville:lille', 'ville:clermont', 'ville:marseille', 'ville:brest'], bon: 'ville:marseille', aide: 'En bas, c’est vers le bas de l’écran. Cette ville s’appelle Marseille.', bravo: 'Le ballon arrive à Marseille !', vol: 1, nomme: 1 },
        { id: 'champs', t: 'Emmène le ballon dans les champs.', dit: 'Le ballon veut se poser dans les grands champs tout plats.', cibles: MILIEUX, bon: 'zone:campagne', aide: AIDE_CHAMPS, bravo: 'Le ballon se pose dans les champs !', vol: 1 },
        { id: 'paris', rang: 2, t: 'Ramène le ballon à Paris.', dit: 'Le voyage est fini. Ramène le ballon à Paris !', cibles: ['ville:paris', 'ville:marseille', 'ville:bordeaux', 'ville:strasbourg', 'ville:brest'], bon: 'ville:paris', aide: 'Paris est ici, en haut de la carte, là où passe la Seine.', bravo: 'Le ballon est rentré à Paris. Quel beau voyage !', vol: 1, revele: 'eiffel' }
      ] }
  ];

  // ======================= 7 ans =======================
  var V8 = ['paris', 'lille', 'strasbourg', 'lyon', 'marseille', 'toulouse', 'bordeaux', 'nantes'];
  var AIDE_VILLE = {
    paris: 'Paris, la capitale, est dans le nord de la France, sur la Seine.',
    lille: 'Lille est tout au nord, près de la Belgique.',
    strasbourg: 'Strasbourg est tout à l’est, près de l’Allemagne et du Rhin.',
    lyon: 'Lyon est à l’est du Massif central, là où la Saône rejoint le Rhône.',
    marseille: 'Marseille est au sud, au bord de la mer Méditerranée.',
    toulouse: 'Toulouse est dans le sud-ouest, sur la Garonne.',
    bordeaux: 'Bordeaux est dans le sud-ouest, sur la Garonne, près de l’océan Atlantique.',
    nantes: 'Nantes est à l’ouest, sur la Loire, près de l’océan Atlantique.'
  };
  var AIDE_FLEUVE = {
    seine: 'La Seine naît en Bourgogne, traverse Paris et se jette dans la Manche, près du Havre.',
    loire: 'La Loire est le plus long fleuve de France : environ 1 000 kilomètres. Née dans le Massif central, elle rejoint l’océan Atlantique après Nantes.',
    garonne: 'La Garonne descend des Pyrénées, passe à Toulouse puis à Bordeaux, et rejoint l’océan Atlantique.',
    rhone: 'Le Rhône vient des Alpes suisses, traverse le lac Léman, passe à Lyon et rejoint la mer Méditerranée.'
  };
  var AIDE_MASSIF = {
    alpes: 'Les Alpes sont à l’est, à la frontière de l’Italie et de la Suisse. On y trouve le mont Blanc, le plus haut sommet de France : environ 4 800 mètres.',
    pyrenees: 'Les Pyrénées sont au sud-ouest : elles séparent la France de l’Espagne.',
    central: 'Le Massif central est au centre-sud de la France. Ses volcans d’Auvergne sont endormis depuis des milliers d’années.',
    vosges: 'Les Vosges sont au nord-est, entre la Lorraine et l’Alsace. Leurs sommets arrondis s’appellent des ballons.',
    jura: 'Le Jura est à l’est, le long de la Suisse, entre les Vosges et les Alpes.'
  };
  var AIDE_REGION = {
    bre: 'La Bretagne est la grande pointe à l’ouest, qui avance dans l’océan.',
    nor: 'La Normandie est au nord-ouest, au bord de la Manche.',
    hdf: 'Les Hauts-de-France sont tout au nord : c’est la région de Lille.',
    idf: 'L’Île-de-France est la petite région autour de Paris.',
    ges: 'Le Grand Est est au nord-est : c’est la région de Strasbourg.',
    pdl: 'Les Pays de la Loire sont à l’ouest, sous la Bretagne : la Loire y rejoint l’océan.',
    cvl: 'Le Centre-Val de Loire est au milieu, au sud de Paris : la Loire le traverse.',
    bfc: 'La Bourgogne-Franche-Comté est à l’est, entre Paris et la Suisse : c’est la région de Dijon.',
    naq: 'La Nouvelle-Aquitaine est la plus grande région : elle longe l’océan Atlantique, autour de Bordeaux.',
    ara: 'L’Auvergne-Rhône-Alpes va des volcans d’Auvergne jusqu’aux Alpes, autour de Lyon.',
    occ: 'L’Occitanie est au sud, entre les Pyrénées et la Méditerranée : c’est la région de Toulouse.',
    paca: 'La Provence-Alpes-Côte d’Azur est dans le coin sud-est, au bord de la Méditerranée : on y trouve Marseille et Nice.',
    cor: 'La Corse est une île de la mer Méditerranée.'
  };
  var NOM_REGION = { bre: 'la Bretagne', nor: 'la Normandie', hdf: 'les Hauts-de-France', idf: 'l’Île-de-France', ges: 'le Grand Est', pdl: 'les Pays de la Loire', cvl: 'le Centre-Val de Loire',
    bfc: 'la Bourgogne-Franche-Comté', naq: 'la Nouvelle-Aquitaine', ara: 'l’Auvergne-Rhône-Alpes', occ: 'l’Occitanie', paca: 'la Provence-Alpes-Côte d’Azur', cor: 'la Corse' };
  var AIDE_VOISIN = {
    'mer:atlantique': ['l’océan Atlantique', 'L’océan Atlantique borde tout l’ouest de la France.'],
    'mer:manche': ['la Manche', 'La Manche est la mer du nord-ouest, entre la France et le Royaume-Uni.'],
    'mer:mediterranee': ['la mer Méditerranée', 'La mer Méditerranée est au sud-est : Marseille et Nice sont sur son rivage.'],
    'pays:esp': ['l’Espagne', 'L’Espagne est au sud-ouest, de l’autre côté des Pyrénées.'],
    'pays:ita': ['l’Italie', 'L’Italie est au sud-est, de l’autre côté des Alpes.'],
    'pays:deu': ['l’Allemagne', 'L’Allemagne est au nord-est, de l’autre côté du Rhin.'],
    'pays:bel': ['la Belgique', 'La Belgique est au nord, juste après Lille.'],
    'pays:che': ['la Suisse', 'La Suisse est à l’est, entre le Jura et les Alpes.'],
    'pays:gbr': ['le Royaume-Uni', 'Le Royaume-Uni est au nord-ouest, de l’autre côté de la Manche : il ne touche pas la France.'],
    'pays:lux': ['le Luxembourg', 'Le Luxembourg est un tout petit pays au nord-est, entre la Belgique et l’Allemagne.']
  };
  var VOISINS = Object.keys(AIDE_VOISIN), REGIONS = Object.keys(AIDE_REGION).map(function (r) { return 'region:' + r; });
  var MASSIFS = Object.keys(AIDE_MASSIF).map(function (r) { return 'massif:' + r; }), FL = Object.keys(AIDE_FLEUVE).map(function (r) { return 'fleuve:' + r; });
  var NOM_MASSIF = { alpes: 'les Alpes', pyrenees: 'les Pyrénées', central: 'le Massif central', vosges: 'les Vosges', jura: 'le Jura' };
  var NOM_VILLE = { clermont: 'Clermont-Ferrand' };
  function nomVille(v) { return NOM_VILLE[v] || v.charAt(0).toUpperCase() + v.slice(1); }
  var CARD4 = ['ville:lille', 'ville:strasbourg', 'ville:brest', 'ville:marseille'];
  var AIDE_CAP = 'Sur une carte, le nord est en haut, le sud en bas, l’est à droite et l’ouest à gauche.';
  var MOT_CAP = { nord: 'le nord', sud: 'le sud', est: 'l’est', ouest: 'l’ouest' };
  function trajet(de, vers, cap) {
    return { id: de + '-' + vers, lot: 't-' + cap, t: 'Le ballon est à ' + nomVille(de) + '. Pour aller à ' + nomVille(vers) + ', il part vers…', choix: NSEO, croix: 1, bon: cap, depart: de, arrivee: vers,
      aide: nomVille(vers) + ' est ' + { nord: 'plus haut', sud: 'plus bas', est: 'plus à droite', ouest: 'plus à gauche' }[cap] + ' que ' + nomVille(de) + ' sur la carte : il faut aller vers ' + MOT_CAP[cap] + '. ' + AIDE_CAP, vol: 1 };
  }
  function arrivee(de, cap, vers, autres) {
    return { id: de + '-' + cap, lot: 'a-' + cap, rang: 1, t: 'Le ballon part de ' + nomVille(de) + ' vers ' + MOT_CAP[cap] + '. Dans quelle ville arrive-t-il ?', cibles: [vers].concat(autres).map(function (v) { return 'ville:' + v; }), bon: 'ville:' + vers, depart: de, cap: cap, seules: 1,
      aide: 'Vers ' + MOT_CAP[cap] + ', c’est ' + { nord: 'vers le haut', sud: 'vers le bas', est: 'vers la droite', ouest: 'vers la gauche' }[cap] + ' de la carte : en partant de ' + nomVille(de) + ', on arrive à ' + nomVille(vers) + '.', vol: 1 };
  }
  var TRESORS = {
    eiffel: ['Où se dresse la tour Eiffel ?', 'La tour Eiffel est à Paris. Elle mesure environ 330 mètres de haut.'],
    msm: ['Où se trouve le Mont-Saint-Michel ?', 'Le Mont-Saint-Michel est en Normandie, sur un îlot rocheux que la mer entoure lors des grandes marées.'],
    chambord: ['Où se trouve le château de Chambord ?', 'Chambord est dans le Centre-Val de Loire, près de la Loire, comme beaucoup de grands châteaux.'],
    carnac: ['Où sont les menhirs de Carnac ?', 'Carnac est en Bretagne : près de 3 000 pierres y ont été dressées il y a des milliers d’années.'],
    gard: ['Où se trouve le pont du Gard ?', 'Le pont du Gard est en Occitanie, près de Nîmes : les Romains l’ont construit pour transporter de l’eau.'],
    blanc: ['Où s’élève le mont Blanc ?', 'Le mont Blanc est dans les Alpes : c’est le plus haut sommet de France, environ 4 800 mètres.'],
    pilat: ['Où se trouve la dune du Pilat ?', 'La dune du Pilat est au bord de l’océan Atlantique, près d’Arcachon, au sud-ouest de Bordeaux : c’est la plus haute dune de sable d’Europe.'],
    bretzel: ['Où le bretzel est-il une spécialité ?', 'En France, le bretzel est une spécialité d’Alsace, autour de Strasbourg, dans le Grand Est. On en mange beaucoup aussi en Allemagne, juste à côté.'],
    camembert: ['D’où vient le camembert ?', 'Le camembert est un fromage de Normandie.']
  };
  var LIEUX = Object.keys(TRESORS).map(function (k) { return 'lieu:' + k; });
  var AIDE_OM = {
    guadeloupe: 'La Guadeloupe est dans les Antilles, entre la mer des Caraïbes et l’océan Atlantique. Vue du ciel, ses deux grandes îles dessinent un papillon.',
    martinique: 'La Martinique est une île des Antilles, au sud de la Guadeloupe. Son volcan s’appelle la montagne Pelée.',
    guyane: 'La Guyane est en Amérique du Sud. Elle est couverte par la forêt amazonienne, et les fusées européennes décollent de Kourou.',
    reunion: 'La Réunion est une île de l’océan Indien, à l’est de Madagascar. Son volcan, le piton de la Fournaise, se réveille souvent.',
    mayotte: 'Mayotte est un petit archipel de l’océan Indien, entre l’Afrique et Madagascar, entouré d’un grand lagon.'
  };
  var NOM_OM = { guadeloupe: 'la Guadeloupe', martinique: 'la Martinique', guyane: 'la Guyane', reunion: 'La Réunion', mayotte: 'Mayotte' };

  var m7 = [
    { id: 'b1', titre: 'Les points cardinaux', icone: 'rose', observe: 1, calques: { villes: ['lille', 'strasbourg', 'brest', 'marseille'], rose: 1, noms: { villes: 1, pays: 1, mers: 1 }, garde: { villes: 1, pays: 1, mers: 1 } },
      intro: AIDE_CAP + ' Regarde la rose des vents.', retiens: AIDE_CAP, tire: { 'p-sud': 1, 'p-est': 1, 'p-nord': 1 },
      questions: [
        { id: 'v-nord', t: 'Touche la ville la plus au nord.', cibles: CARD4, bon: 'ville:lille', aide: 'Le nord est en haut de la carte : la ville la plus haute est Lille.' },
        { id: 'v-sud', t: 'Touche la ville la plus au sud.', cibles: CARD4, bon: 'ville:marseille', aide: 'Le sud est en bas de la carte : la ville la plus basse est Marseille.' },
        { id: 'v-est', t: 'Touche la ville la plus à l’est.', cibles: CARD4, bon: 'ville:strasbourg', aide: 'L’est est à droite de la carte : la ville la plus à droite est Strasbourg.' },
        { id: 'v-ouest', t: 'Touche la ville la plus à l’ouest.', cibles: CARD4, bon: 'ville:brest', aide: 'L’ouest est à gauche de la carte : la ville la plus à gauche est Brest.' },
        { id: 'espagne', lot: 'p-sud', rang: 1, t: 'L’Espagne est au … de la France.', choix: NSEO, croix: 1, bon: 'sud', aide: 'L’Espagne est en bas de la carte, sous les Pyrénées : c’est le sud.' },
        { id: 'allemagne', lot: 'p-est', rang: 1, t: 'L’Allemagne est à l’… de la France.', choix: NSEO, croix: 1, bon: 'est', aide: 'L’Allemagne est à droite de la carte : c’est l’est.' },
        { id: 'atlantique', rang: 1, t: 'L’océan Atlantique est à l’… de la France.', choix: NSEO, croix: 1, bon: 'ouest', aide: 'L’océan Atlantique est à gauche de la carte : c’est l’ouest.' },
        { id: 'belgique', lot: 'p-nord', rang: 1, t: 'La Belgique est au … de la France.', choix: NSEO, croix: 1, bon: 'nord', aide: 'La Belgique est en haut de la carte, au-dessus de Lille : c’est le nord.' },
        { id: 'mediterranee', lot: 'p-sud', rang: 1, t: 'La mer Méditerranée est au … de la France.', choix: NSEO, croix: 1, bon: 'sud', aide: 'La mer Méditerranée est en bas de la carte, sous Marseille : c’est le sud.' },
        { id: 'suisse', lot: 'p-est', rang: 1, t: 'La Suisse est à l’… de la France.', choix: NSEO, croix: 1, bon: 'est', aide: 'La Suisse est à droite de la carte : c’est l’est.' },
        { id: 'royaume-uni', lot: 'p-nord', rang: 1, t: 'Le Royaume-Uni est au … de la France.', choix: NSEO, croix: 1, bon: 'nord', aide: 'Le Royaume-Uni est en haut de la carte, de l’autre côté de la Manche : c’est le nord, un peu vers l’ouest.' }
      ] },
    { id: 'b2', titre: 'Les grandes villes', icone: 'ville', observe: 1, calques: { villes: V8, fleuves: ['seine', 'loire', 'garonne', 'rhone'], massifs: 1, noms: { villes: 1 } },
      intro: 'Voici huit grandes villes de France. Regarde bien où elles sont : leurs noms vont disparaître !', retiens: 'Paris est la capitale. Lille est au nord, Strasbourg à l’est, Marseille au sud, Nantes et Bordeaux à l’ouest, près de l’océan.',
      questions: V8.map(function (v) { return { id: v, t: 'Où est ' + nomVille(v) + ' ?', cibles: V8.map(function (w) { return 'ville:' + w; }), bon: 'ville:' + v, aide: AIDE_VILLE[v], nomme: 1 }; }) },
    { id: 'b3', titre: 'Les fleuves', icone: 'goutte', observe: 1, melange: 'etape', retiens: 'La Seine passe à Paris, la Loire à Nantes, la Garonne à Toulouse et à Bordeaux, le Rhône à Lyon.', calques: { fleuves: ['seine', 'loire', 'garonne', 'rhone'], massifs: 1, villes: ['paris', 'lyon', 'nantes', 'toulouse', 'bordeaux'], noms: { fleuves: 1, villes: 1 }, garde: { villes: 1 } },
      intro: 'Un fleuve est un cours d’eau qui se jette dans la mer. Voici quatre grands fleuves de France.',
      questions: Object.keys(AIDE_FLEUVE).map(function (f) { return { id: f, t: 'Touche ' + FLEUVES.filter(function (x) { return x.id === f; })[0].mot + '.', cibles: FL, bon: 'fleuve:' + f, aide: AIDE_FLEUVE[f], nomme: 1 }; }).concat([
        { id: 'q-paris', rang: 1, t: 'Quel fleuve traverse Paris ?', choix: FLEUVES, bon: 'seine', aide: AIDE_FLEUVE.seine },
        { id: 'q-long', rang: 1, t: 'Quel est le plus long fleuve de France ?', choix: FLEUVES, bon: 'loire', aide: AIDE_FLEUVE.loire },
        { id: 'q-lyon', rang: 1, t: 'Quel fleuve passe à Lyon, puis se jette dans la Méditerranée ?', choix: FLEUVES, bon: 'rhone', aide: AIDE_FLEUVE.rhone },
        { id: 'q-toulouse', rang: 1, t: 'Quel fleuve passe à Toulouse et à Bordeaux ?', choix: FLEUVES, bon: 'garonne', aide: AIDE_FLEUVE.garonne }
      ]) },
    { id: 'b4', titre: 'Les montagnes', icone: 'p-montagne', observe: 1, calques: { massifs: 1, noms: { massifs: 1, pays: 1 }, garde: { pays: 1 } },
      intro: 'Voici cinq grands massifs de montagnes de France. Les plus hauts, les Alpes et les Pyrénées, ont des sommets couverts de neige.',
      retiens: 'Les Alpes et les Pyrénées sont les plus hautes montagnes de France. Le mont Blanc, dans les Alpes, mesure environ 4 800 mètres.',
      questions: Object.keys(AIDE_MASSIF).map(function (m) { return { id: m, t: 'Touche ' + NOM_MASSIF[m] + '.', cibles: MASSIFS, bon: 'massif:' + m, aide: AIDE_MASSIF[m], nomme: 1 }; }).concat([
        { id: 'q-blanc', rang: 1, t: 'Dans quel massif se trouve le mont Blanc, le plus haut sommet de France ?', cibles: MASSIFS, bon: 'massif:alpes', aide: AIDE_MASSIF.alpes, nomme: 1 },
        { id: 'q-espagne', rang: 1, t: 'Quelles montagnes séparent la France de l’Espagne ?', cibles: MASSIFS, bon: 'massif:pyrenees', aide: AIDE_MASSIF.pyrenees, nomme: 1 },
        { id: 'q-volcans', rang: 1, t: 'Où sont les volcans endormis d’Auvergne ?', cibles: MASSIFS, bon: 'massif:central', aide: AIDE_MASSIF.central, nomme: 1 }
      ]) },
    { id: 'b5', titre: 'Mers et pays voisins', icone: 'bateau', observe: 1, calques: { massifs: 1, noms: { pays: 1, mers: 1 } },
      intro: 'En Europe, la France touche huit pays : la Belgique, le Luxembourg, l’Allemagne, la Suisse, l’Italie, Monaco, l’Espagne et Andorre. Elle est bordée par la Manche, l’océan Atlantique et la mer Méditerranée, et même par un petit bout de la mer du Nord, tout en haut.',
      retiens: 'En Europe, la France touche huit pays. Elle est bordée par la mer du Nord, la Manche, l’océan Atlantique et la mer Méditerranée.',
      questions: VOISINS.map(function (k) { return { id: k.split(':')[1], t: 'Touche ' + AIDE_VOISIN[k][0] + '.', cibles: VOISINS, bon: k, aide: AIDE_VOISIN[k][1], nomme: 1 }; }) },
    { id: 'b6', titre: 'Voyage en ballon', icone: 'ballon', calques: { villes: ['paris', 'lille', 'brest', 'strasbourg', 'lyon', 'marseille', 'nice', 'toulouse', 'bordeaux', 'rennes', 'nantes'], rose: 1, massifs: 1, noms: { villes: 1 }, garde: { villes: 1 }, ballon: 'paris' },
      intro: 'Le ballon voyage de ville en ville. À toi de lui donner la bonne direction !',
      retiens: 'Vers le nord, on monte sur la carte ; vers le sud, on descend ; vers l’est, on va à droite ; vers l’ouest, à gauche.',
      tire: { 't-nord': 1, 't-est': 1, 't-sud': 1, 't-ouest': 1, 'a-est': 1, 'a-sud': 1, 'a-ouest': 1 },      // un trajet par direction, tiré parmi deux
      questions: [
        trajet('paris', 'lille', 'nord'), trajet('marseille', 'lyon', 'nord'), trajet('brest', 'strasbourg', 'est'), trajet('toulouse', 'nice', 'est'),
        trajet('lyon', 'marseille', 'sud'), trajet('lille', 'paris', 'sud'), trajet('nice', 'toulouse', 'ouest'), trajet('strasbourg', 'brest', 'ouest'),
        arrivee('bordeaux', 'est', 'lyon', ['lille', 'rennes', 'brest']), arrivee('marseille', 'est', 'nice', ['toulouse', 'lyon', 'paris']),
        arrivee('strasbourg', 'sud', 'nice', ['lille', 'paris', 'brest']), arrivee('paris', 'sud', 'toulouse', ['lille', 'brest', 'strasbourg']),
        arrivee('toulouse', 'nord', 'paris', ['marseille', 'lyon', 'bordeaux']),
        arrivee('rennes', 'ouest', 'brest', ['paris', 'nantes', 'lille']), arrivee('lyon', 'ouest', 'bordeaux', ['lille', 'marseille', 'strasbourg'])
      ] },
    { id: 'b7', titre: 'Les régions du nord', icone: 'regions', observe: 1, calques: { regions: 1, noms: { regions: 1 } },
      intro: 'La France de métropole est découpée en treize régions. Commençons par celles de la moitié nord.',
      retiens: 'La France de métropole compte treize régions. Paris est en Île-de-France, Lille dans les Hauts-de-France, Strasbourg dans le Grand Est.',
      questions: ['bre', 'nor', 'hdf', 'idf', 'ges', 'pdl', 'cvl'].map(function (r) { return { id: r, t: 'Touche ' + NOM_REGION[r] + '.', cibles: REGIONS, bon: 'region:' + r, aide: AIDE_REGION[r], nomme: 1 }; }) },
    { id: 'b8', titre: 'Les régions du sud', icone: 'regions', observe: 1, calques: { regions: 1, noms: { regions: 1 } },
      intro: 'Voici maintenant les régions de la moitié sud, et une île : la Corse.', retiens: 'La Nouvelle-Aquitaine est la plus grande région. La Corse est une île de la mer Méditerranée.',
      questions: ['bfc', 'naq', 'ara', 'occ', 'paca', 'cor'].map(function (r) { return { id: r, t: 'Touche ' + NOM_REGION[r] + '.', cibles: REGIONS, bon: 'region:' + r, aide: AIDE_REGION[r], nomme: 1 }; }).concat([
        { id: 'q-marseille', rang: 1, t: 'Dans quelle région se trouve Marseille ?', cibles: REGIONS, bon: 'region:paca', aide: AIDE_REGION.paca, nomme: 1 },
        { id: 'q-toulouse', rang: 1, t: 'Dans quelle région se trouve Toulouse ?', cibles: REGIONS, bon: 'region:occ', aide: AIDE_REGION.occ, nomme: 1 }
      ]) },
    { id: 'b9', titre: 'Trésors de France', icone: 'eiffel', observe: 1, calques: { lieux: Object.keys(TRESORS), fleuves: ['seine', 'loire', 'garonne', 'rhone'], massifs: 1, noms: { lieux: 1 } },
      intro: 'Chaque coin de France a ses monuments et ses spécialités. Touche les épingles pour les découvrir.', retiens: 'La tour Eiffel est à Paris, le Mont-Saint-Michel en Normandie, le mont Blanc dans les Alpes.',
      questions: Object.keys(TRESORS).map(function (k) { return { id: k, t: TRESORS[k][0], montre: k, legende: REPERES.lieux[k].nom, cibles: LIEUX, bon: 'lieu:' + k, aide: TRESORS[k][1], revele: k }; }) },
    { id: 'b10', titre: 'L’outre-mer', icone: 'palmier', observe: 1, monde: 1, calques: {}, melange: 'etape',
      retiens: 'La Guadeloupe et la Martinique sont aux Antilles, la Guyane en Amérique du Sud, La Réunion et Mayotte dans l’océan Indien.',
      intro: 'La France, ce sont aussi des terres très loin d’ici, de l’autre côté des océans : l’outre-mer. En voici cinq ; il en existe d’autres, comme la Polynésie française ou Saint-Pierre-et-Miquelon.',
      questions: Object.keys(AIDE_OM).map(function (k) { return { id: k, t: 'Où est ' + NOM_OM[k] + ' ?', choix: OM, bon: k, aide: AIDE_OM[k] }; }).concat([
        { id: 'q-fusees', rang: 1, t: 'Les fusées européennes décollent de Kourou. C’est…', choix: OM, bon: 'guyane', aide: AIDE_OM.guyane },
        { id: 'q-volcan', rang: 1, t: 'Sur quelle île se trouve le piton de la Fournaise, un volcan très actif ?', choix: OM, bon: 'reunion', aide: AIDE_OM.reunion },
        { id: 'q-papillon', rang: 1, t: 'Laquelle ressemble à un papillon, vue du ciel ?', choix: OM, bon: 'guadeloupe', aide: AIDE_OM.guadeloupe }
      ]) },
    // douze questions tirées dans tout le programme : jamais deux fois le même grand tour
    { id: 'b11', titre: 'Le grand tour de France', icone: 'coupe', melange: 'etape',
      intro: 'Dernière étape : un peu de tout ce que tu as appris. Bonne route !',
      tire: { b2: 1, b3: 2, b4: 1, b5: 2, b6: 2, b7: 1, b8: 1, b9: 1, b10: 1 }, questions: [] }
  ];
  m7.slice(1, 10).forEach(function (src) { src.questions.forEach(function (q) { m7[10].questions.push({ ref: [src.id, q.id] }); }); });

  // une question « ref » reprend la question d'une autre mission, avec sa carte
  m7.forEach(function (m) {
    m.questions = m.questions.map(function (q) {
      if (!q.ref) return q;
      var src = m7.filter(function (x) { return x.id === q.ref[0]; })[0], o = src.questions.filter(function (x) { return x.id === q.ref[1]; })[0], c = {};
      if (!o) throw new Error('question introuvable : ' + q.ref.join('/'));
      Object.keys(o).forEach(function (k) { c[k] = o[k]; });
      c.id = q.ref.join('-'); c.calques = src.calques; c.monde = src.monde; c.sansNoms = 1; c.lot = src.id; c.rang = 0;
      return c;
    });
  });

  // Typographie française, appliquée à tous les textes : une espace insécable avant ? ! : ; à l'intérieur des guillemets
  // et dans les nombres (1 000). Les textes s'écrivent ci-dessus avec des espaces ordinaires.
  // (L'espace fine insécable U+202F serait plus juste avant ? ! ; mais la police du jeu ne la dessine pas : elle disparaît à l'écran.)
  function typo(t) {
    return String(t).replace(/ ([?!;:»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (\d{3})(?!\d)/g, '$1\u00a0$2');
  }
  function soigner(o) {
    Object.keys(o).forEach(function (k) { if (typeof o[k] === 'string') o[k] = typo(o[k]); else if (o[k] && typeof o[k] === 'object') soigner(o[k]); });
  }
  [m4, m7, REPERES, NOM_OM, AIDE_OM, AIDE_VILLE, AIDE_FLEUVE, AIDE_MASSIF, AIDE_REGION, AIDE_VOISIN, TRESORS, NOM_MASSIF, NOM_REGION].forEach(soigner);

  var M = { typo: typo, 4: m4, 7: m7, REPERES: REPERES, NOM_OM: NOM_OM, AIDE_OM: AIDE_OM, AIDE_VILLE: AIDE_VILLE, AIDE_FLEUVE: AIDE_FLEUVE, AIDE_MASSIF: AIDE_MASSIF, AIDE_REGION: AIDE_REGION,
    AIDE_VOISIN: AIDE_VOISIN, TRESORS: TRESORS, NOM_MASSIF: NOM_MASSIF, NOM_REGION: NOM_REGION, nomVille: nomVille };
  if (typeof module !== 'undefined' && module.exports) module.exports = M; else racine.MISSIONS = M;
})(this);
