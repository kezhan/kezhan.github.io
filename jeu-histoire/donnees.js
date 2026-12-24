/* La machine à remonter le temps : les époques, les objets, les missions.
 * Les dates sont des ordres de grandeur (« il y a environ… »), relus un par un. */
(function () {
  'use strict';

  const EPOQUES = [
    { id: 'p', nom: 'La Préhistoire', court: 'Préhistoire', quand: 'il y a environ 20 000 ans', ans: 20000, au: 'à la Préhistoire', sous: 'Les chasseurs de mammouths',
      objets: ['silex', 'sagaie', 'peinture', 'aiguille', 'tente', 'collier'],
      repere: 'La Préhistoire est la période la plus ancienne, et de très loin la plus longue. Elle s\'achève quand l\'écriture est inventée, il y a plus de 5 000 ans.' },
    { id: 'e', nom: 'L\'Égypte ancienne', court: 'Égypte ancienne', quand: 'il y a environ 4 500 ans', ans: 4500, au: 'au temps des pharaons', sous: 'Les pyramides et le Nil',
      objets: ['papyrus', 'chat', 'jarre', 'scarabee', 'pain', 'barque'],
      repere: 'L\'Égypte des pharaons vient après la Préhistoire : les grandes pyramides ont environ 4 500 ans.' },
    { id: 'g', nom: 'Gaulois et Romains', court: 'Gaulois et Romains', quand: 'il y a environ 2 000 ans', ans: 2000, au: 'au temps des Gaulois et des Romains', sous: 'Le village et la voie romaine',
      objets: ['tonneau', 'amphore', 'casque', 'bouclier', 'piece', 'tablette'],
      repere: 'Les Gaulois et les Romains vivent il y a environ 2 000 ans : bien après les pyramides, et bien avant les châteaux forts.' },
    { id: 'm', nom: 'Le Moyen Âge', court: 'Moyen Âge', quand: 'il y a environ 800 ans', ans: 800, au: 'au temps des chevaliers', sous: 'Les châteaux forts',
      objets: ['heaume', 'epee', 'ecu', 'couronne', 'plume', 'chandelle'],
      repere: 'Le Moyen Âge dure environ mille ans, après les Romains. Les châteaux forts en pierre ont entre 700 et 1 000 ans.' },
    { id: 'd', nom: 'Les grandes découvertes', court: 'Grandes découvertes', quand: 'il y a environ 500 ans', ans: 500, au: 'au temps des grandes découvertes', sous: 'Les caravelles',
      objets: ['boussole', 'carte', 'sablier', 'livre', 'mais', 'ancre'],
      repere: 'Les grandes découvertes commencent à la fin du Moyen Âge, il y a environ 500 ans.' },
    { id: 't', nom: 'Il y a cent ans', court: 'Il y a cent ans', quand: 'il y a environ 100 ans', ans: 100, au: 'il y a cent ans', sous: 'Le temps des arrière-grands-parents',
      objets: ['ampoule', 'telephone', 'velo', 'phono', 'encrier', 'auto'],
      repere: 'Les trains à vapeur et l\'électricité, c\'est tout près de nous : il y a cent à deux cents ans.' }
  ];

  // Missions « cache » : chercher + leurres + reserve forment le lot où l'on tire les objets à trouver (garde : toujours cherchés).
  // un : pour nommer ; le : pour en parler ; dit : une phrase très simple (4 ans) ; fait : une phrase pour le carnet (7 ans)
  const OBJETS = {
    silex: { ep: 'p', un: 'un silex taillé', le: 'le silex taillé', dit: 'C\'est une pierre taillée pour couper.', fait: 'Le silex taillé sert à couper la viande, le bois et les peaux.' },
    sagaie: { ep: 'p', un: 'une sagaie', le: 'la sagaie', dit: 'C\'est une lance pour chasser.', fait: 'La sagaie est une lance légère, à la pointe de pierre ou d\'os.' },
    peinture: { ep: 'p', un: 'une peinture sur la roche', le: 'la peinture sur la roche', dit: 'On peignait des animaux sur la roche.', fait: 'Dans la grotte de Lascaux, des animaux ont été peints il y a environ 20 000 ans.' },
    aiguille: { ep: 'p', un: 'une aiguille en os', le: 'l\'aiguille en os', dit: 'Elle sert à coudre les habits.', fait: 'Avec une aiguille en os, on coud des vêtements en peau bien chauds.' },
    tente: { ep: 'p', un: 'une tente en peaux', le: 'la tente en peaux', dit: 'C\'est une maison que l\'on peut déplacer.', fait: 'Les chasseurs sont nomades : ils déplacent leur campement pour suivre les troupeaux.' },
    collier: { ep: 'p', un: 'un collier de coquillages', le: 'le collier de coquillages', dit: 'Un joli collier de coquillages.', fait: 'Les humains de la Préhistoire fabriquent des bijoux en coquillages, en os et en dents d\'animaux.' },
    feu: { ep: 'p', un: 'un feu de camp', le: 'le feu de camp', dit: 'Le feu réchauffe, éclaire et cuit la viande.' },
    mammouth: { ep: 'p', un: 'un mammouth', le: 'le mammouth' },
    dino: { ep: 'avant', un: 'un dinosaure', le: 'le dinosaure' },

    papyrus: { ep: 'e', un: 'un papyrus', le: 'le papyrus', dit: 'On écrit dessus avec des petits dessins.', fait: 'Les scribes écrivent sur le papyrus, une feuille fabriquée avec une plante du Nil.' },
    chat: { ep: 'e', un: 'une statue de chat', le: 'la statue de chat', dit: 'Les Égyptiens aimaient beaucoup les chats.', fait: 'Les Égyptiens aiment les chats, qui chassent les souris des greniers. La déesse Bastet a une tête de chatte.' },
    jarre: { ep: 'e', un: 'une jarre', le: 'la jarre', dit: 'On y garde l\'eau et le grain.', fait: 'Les jarres en terre cuite conservent l\'eau, l\'huile et le grain.' },
    scarabee: { ep: 'e', un: 'un scarabée porte-bonheur', le: 'le scarabée', dit: 'C\'est un bijou porte-bonheur.', fait: 'Le scarabée est une amulette : pour les Égyptiens, il porte bonheur.' },
    pain: { ep: 'e', un: 'un pain', le: 'le pain', dit: 'Les Égyptiens mangeaient beaucoup de pain.', fait: 'Le pain est la nourriture de tous les jours en Égypte : le blé pousse bien au bord du Nil.' },
    barque: { ep: 'e', un: 'une barque', le: 'la barque', dit: 'Un bateau pour voguer sur le Nil.', fait: 'Le Nil est la grande route de l\'Égypte : on y circule en barque, à la voile ou à la rame.' },
    pyramide: { ep: 'e', un: 'une pyramide', le: 'la pyramide' },

    tonneau: { ep: 'g', un: 'un tonneau', le: 'le tonneau', dit: 'Les Gaulois fabriquaient des tonneaux en bois.', fait: 'Les Gaulois sont d\'habiles artisans : leurs tonneaux en bois servent à transporter les boissons.' },
    amphore: { ep: 'g', un: 'une amphore', le: 'l\'amphore', dit: 'Les Romains y mettaient de l\'huile.', fait: 'Les Romains transportent le vin et l\'huile d\'olive dans des amphores en terre cuite.' },
    casque: { ep: 'g', un: 'un casque gaulois', le: 'le casque gaulois', dit: 'Il protège la tête du guerrier.', fait: 'Les casques gaulois sont ronds, en fer ou en bronze. Ceux que l\'on a retrouvés n\'ont presque jamais d\'ailes, contrairement aux dessins animés !' },
    bouclier: { ep: 'g', un: 'un bouclier gaulois', le: 'le bouclier gaulois', dit: 'Il protège le guerrier.', fait: 'Le bouclier gaulois est long, en bois, souvent peint de couleurs vives.' },
    piece: { ep: 'g', un: 'une pièce de monnaie', le: 'la pièce de monnaie', dit: 'On paie avec des pièces.', fait: 'Gaulois et Romains utilisent déjà des pièces de monnaie pour acheter et vendre.' },
    tablette: { ep: 'g', un: 'une tablette de cire', le: 'la tablette de cire', dit: 'On écrit dessus avec un bâton pointu.', fait: 'Les Romains écrivent avec un stylet sur des tablettes couvertes de cire : pour effacer, on lisse la cire.' },
    chaumiere: { ep: 'g', un: 'une maison gauloise', le: 'la maison gauloise' },

    heaume: { ep: 'm', un: 'un heaume', le: 'le heaume', dit: 'C\'est le casque du chevalier.', fait: 'Le heaume protège toute la tête du chevalier, qui ne voit que par une fente.' },
    epee: { ep: 'm', un: 'une épée', le: 'l\'épée', dit: 'C\'est l\'épée du chevalier.', fait: 'L\'épée est l\'arme du chevalier : il la reçoit le jour où il est fait chevalier.' },
    ecu: { ep: 'm', un: 'un écu', le: 'l\'écu', dit: 'C\'est le bouclier du chevalier.', fait: 'Sur son écu, le chevalier fait peindre son blason pour être reconnu.' },
    couronne: { ep: 'm', un: 'une couronne', le: 'la couronne', dit: 'La couronne du roi ou de la reine.', fait: 'La couronne montre qui est le roi ou la reine.' },
    plume: { ep: 'm', un: 'une plume d\'oie et un parchemin', le: 'la plume d\'oie', dit: 'On écrivait avec une plume d\'oiseau.', fait: 'Au Moyen Âge, on écrit à la plume d\'oie sur du parchemin, fait avec de la peau d\'animal.' },
    chandelle: { ep: 'm', un: 'une chandelle', le: 'la chandelle', dit: 'Elle éclaire quand il fait nuit.', fait: 'Pas d\'électricité : on s\'éclaire à la chandelle et à la lueur de la cheminée.' },
    chateau: { ep: 'm', un: 'un château fort', le: 'le château fort' },

    boussole: { ep: 'd', un: 'une boussole', le: 'la boussole', dit: 'Son aiguille montre le nord.', fait: 'L\'aiguille de la boussole indique le nord : elle aide les marins à garder leur route.' },
    carte: { ep: 'd', un: 'une carte marine', le: 'la carte marine', dit: 'La carte montre le chemin sur la mer.', fait: 'Les cartes de l\'époque sont incomplètes : les explorateurs les complètent à chaque voyage.' },
    sablier: { ep: 'd', un: 'un sablier', le: 'le sablier', dit: 'Il compte le temps avec du sable.', fait: 'À bord, on mesure le temps avec un sablier, que l\'on retourne toutes les demi-heures.' },
    livre: { ep: 'd', un: 'un livre imprimé', le: 'le livre imprimé', dit: 'Un livre fabriqué avec une machine.', fait: 'Grâce à l\'imprimerie, mise au point en Europe par Gutenberg vers 1450, on fabrique les livres bien plus vite qu\'à la main.' },
    mais: { ep: 'd', un: 'un épi de maïs', le: 'l\'épi de maïs', dit: 'Le maïs vient d\'Amérique.', fait: 'Le maïs, la tomate, la pomme de terre et le cacao viennent d\'Amérique : les Européens les découvrent à cette époque.' },
    ancre: { ep: 'd', un: 'une ancre', le: 'l\'ancre', dit: 'Elle retient le bateau.', fait: 'L\'ancre, accrochée au fond de l\'eau, empêche le navire de dériver.' },
    caravelle: { ep: 'd', un: 'une caravelle', le: 'la caravelle' },

    ampoule: { ep: 't', un: 'une ampoule électrique', le: 'l\'ampoule électrique', dit: 'Elle éclaire grâce à l\'électricité.', fait: 'L\'ampoule électrique est mise au point vers 1880. Il y a cent ans, beaucoup de maisons s\'éclairent encore à la lampe à pétrole.' },
    telephone: { ep: 't', un: 'un téléphone ancien', le: 'le téléphone ancien', dit: 'Un vieux téléphone, avec un fil.', fait: 'Le téléphone est inventé en 1876. Il y a cent ans, il est encore rare, et toujours relié à un fil.' },
    velo: { ep: 't', un: 'une bicyclette', le: 'la bicyclette', dit: 'On pédale pour avancer.', fait: 'Vers 1900, la bicyclette devient très populaire : elle permet d\'aller loin sans cheval.' },
    phono: { ep: 't', un: 'un phonographe', le: 'le phonographe', dit: 'Il joue de la musique.', fait: 'Le phonographe joue de la musique enregistrée : on tourne une manivelle et le son sort du pavillon.' },
    encrier: { ep: 't', un: 'un encrier et un porte-plume', le: 'l\'encrier', dit: 'À l\'école, on trempait la plume dans l\'encre.', fait: 'À l\'école, on écrit à l\'encre violette avec un porte-plume que l\'on trempe dans l\'encrier.' },
    auto: { ep: 't', un: 'une automobile', le: 'l\'automobile', dit: 'Une des premières voitures.', fait: 'Les premières automobiles roulent un peu avant 1900. Il y a cent ans, peu de familles en possèdent une : on croise encore beaucoup de chevaux.' },
    locomotive: { ep: 't', un: 'un train à vapeur', le: 'le train à vapeur' },

    smartphone: { ep: 'x', un: 'un téléphone portable', le: 'le téléphone portable' },
    tele: { ep: 'x', un: 'une télévision', le: 'la télévision' },
    ordi: { ep: 'x', un: 'un ordinateur', le: 'l\'ordinateur' },
    fusee: { ep: 'x', un: 'une fusée spatiale', le: 'la fusée spatiale' },
    voiture: { ep: 'x', un: 'une voiture', le: 'la voiture' },
    basket: { ep: 'x', un: 'une basket', le: 'la basket' },
    casqueaudio: { ep: 'x', un: 'un casque audio', le: 'le casque audio' },
    roue: { ep: 'apres', un: 'une roue', le: 'la roue' }
  };

  const INVENTIONS = {
    feu: { nom: 'Le feu', ic: 'feu', quand: 'il y a environ 400 000 ans', repere: 'Maîtriser le feu est l\'une des plus anciennes conquêtes humaines : environ 400 000 ans, bien avant les villages et l\'écriture.' },
    roue: { nom: 'La roue', ic: 'roue', quand: 'il y a environ 5 500 ans', repere: 'La roue est inventée il y a environ 5 500 ans, à la toute fin de la Préhistoire.' },
    ecriture: { nom: 'L\'écriture', ic: 'papyrus', quand: 'il y a environ 5 300 ans', repere: 'L\'écriture naît il y a un peu plus de 5 000 ans, en Mésopotamie puis en Égypte. Elle marque la fin de la Préhistoire.' },
    imprimerie: { nom: 'L\'imprimerie', ic: 'livre', quand: 'vers 1450', repere: 'L\'imprimerie est mise au point en Europe vers 1450, à la fin du Moyen Âge. En Asie, on imprimait déjà depuis longtemps.' },
    vapeur: { nom: 'La machine à vapeur', ic: 'locomotive', quand: 'il y a environ 250 ans', repere: 'La machine à vapeur fait tourner les usines il y a environ 250 ans, puis tire les premiers trains vers 1830.' },
    ampoule: { nom: 'L\'ampoule électrique', ic: 'ampoule', quand: 'vers 1880', repere: 'L\'ampoule électrique date d\'environ 1880 : c\'est la plus récente de ces inventions.' }
  };

  const Q = { maison: 'Où habite-t-on ?', nourriture: 'Que mange-t-on ?', ecriture: 'Comment écrit-on ?', deplacement: 'Comment se déplace-t-on ?' };
  const ICQ = { maison: 'maison', nourriture: 'bol', ecriture: 'plume', deplacement: 'pas' };

  const M4 = [
    { id: 'p1', ep: 'p', type: 'cache', titre: 'Les objets des chasseurs', consigne: 'Trouve les 4 objets des chasseurs.', dit: 'Bienvenue à la Préhistoire ! Trouve les quatre objets des chasseurs.',
      chercher: ['silex', 'sagaie', 'collier', 'peinture'], leurres: [], reserve: ['aiguille', 'tente'], souvenir: 'silex', note: 'Les chasseurs de la Préhistoire fabriquaient leurs outils en pierre, en os et en bois.' },
    { id: 'p2', ep: 'p', type: 'intrus', titre: 'Qui s\'est trompé d\'époque ?', consigne: 'Touche l\'objet qui n\'existait pas à la Préhistoire.', dit: 'Oh ! Un objet d\'aujourd\'hui s\'est glissé ici. Touche l\'objet qui n\'existait pas à la Préhistoire.',
      manches: [{ intrus: 'smartphone', n: 3 }, { intrus: 'voiture', n: 3 }, { intrus: 'tele', n: 4 }], souvenir: 'mammouth', note: 'À la Préhistoire, pas de téléphone ni de voiture : on fait tout à la main, et à pied.' },
    { id: 'e1', ep: 'e', type: 'intrus', titre: 'L\'intrus des pyramides', consigne: 'Touche l\'objet qui n\'est pas de l\'Égypte ancienne.', dit: 'Nous voici en Égypte, au temps des pyramides. Touche l\'objet qui n\'est pas de cette époque.',
      manches: [{ intrus: 'fusee', n: 4 }, { intrus: 'ordi', n: 4 }, { intrus: 'basket', n: 4 }], souvenir: 'chat', note: 'En Égypte, on a construit d\'immenses pyramides, il y a très longtemps.' },
    { id: 'e2', ep: 'e', type: 'habille', titre: 'Habille le pharaon', consigne: 'Habille le pharaon, le roi d\'Égypte.', dit: 'Habille le pharaon, le roi d\'Égypte.', qui: 'Le pharaon',
      etapes: [
        { partie: 'tete', q: 'Que met-il sur la tête ?', bon: 'nemes', choix: ['nemes', 'casquette', 'heaume'], oui: 'Oui ! C\'est le némès, la coiffe rayée du pharaon.', non: { casquette: 'La casquette, c\'est d\'aujourd\'hui. Cherche la coiffe rayée.', heaume: 'Ça, c\'est le casque du chevalier. Cherche la coiffe rayée.' } },
        { partie: 'corps', q: 'Quel habit porte-t-il ?', bon: 'lin', choix: ['armure', 'lin', 'tshirt'], oui: 'Oui ! Un habit de lin blanc, bien léger, et un grand collier.', non: { armure: 'L\'armure, c\'est pour le chevalier. Il fait bien trop chaud en Égypte !', tshirt: 'Le tee-shirt, c\'est d\'aujourd\'hui. Cherche l\'habit blanc.' } },
        { partie: 'main', q: 'Que tient-il dans la main ?', bon: 'sceptre', choix: ['smartphone', 'epee', 'sceptre'], oui: 'Oui ! Le sceptre montre que c\'est lui le roi.', non: { smartphone: 'Le téléphone n\'existait pas encore ! Cherche le bâton doré.', epee: 'Cette épée est celle du chevalier. Cherche le bâton doré.' } }
      ], souvenir: 'pyramide', note: 'Le pharaon était le roi de l\'Égypte.' },
    { id: 'g1', ep: 'g', type: 'cache', titre: 'Cherche et trouve au village', consigne: 'Trouve les 4 objets des Gaulois et des Romains.', dit: 'Voici un village gaulois, et une route des Romains. Trouve les quatre objets.',
      chercher: ['tonneau', 'casque', 'piece', 'amphore'], leurres: ['bouclier'], reserve: ['tablette'], garde: ['tonneau'], caches: 1, souvenir: 'casque', note: 'Les Gaulois étaient de très bons artisans.' },
    { id: 'g2', ep: 'g', type: 'ordre', titre: 'Avant ou après ?', consigne: 'Lequel est le plus ancien ? Touche-le en premier.', dit: 'Lequel est le plus ancien ? Touche-le en premier.',
      manches: [
        { cartes: ['tente', 'chateau'], aide: 'La tente en peaux est la plus ancienne : elle vient de la Préhistoire. Le château fort est venu bien après.' },
        { cartes: ['feu', 'ampoule'], aide: 'Le feu de camp éclaire depuis la Préhistoire. L\'ampoule électrique est bien plus récente.' },
        { cartes: ['peinture', 'livre'], aide: 'On a peint sur la roche bien avant de fabriquer des livres.' }
      ], souvenir: 'chaumiere', note: 'Les maisons et les objets changent avec le temps.' },
    { id: 'm1', ep: 'm', type: 'intrus', titre: 'Un intrus chez les chevaliers', consigne: 'Quel objet n\'existait pas au temps des chevaliers ?', dit: 'Nous voici au temps des chevaliers. Quel objet n\'a rien à faire ici ?',
      manches: [{ intrus: 'smartphone', n: 4 }, { intrus: 'voiture', n: 5 }, { intrus: 'casqueaudio', n: 5 }], souvenir: 'ecu', note: 'Au temps des chevaliers, il n\'y avait ni électricité ni moteurs.' },
    { id: 'm2', ep: 'm', type: 'habille', titre: 'Habille le chevalier', consigne: 'Habille le chevalier.', dit: 'Habille le chevalier pour le tournoi.', qui: 'Le chevalier',
      etapes: [
        { partie: 'tete', q: 'Que met-il sur la tête ?', bon: 'heaume', choix: ['beret', 'heaume', 'casquette'], oui: 'Oui ! Le heaume protège sa tête.', non: { beret: 'Le béret est bien trop mou ! Cherche le casque en métal.', casquette: 'La casquette, c\'est d\'aujourd\'hui. Cherche le casque en métal.' } },
        { partie: 'corps', q: 'Quel habit porte-t-il ?', bon: 'armure', choix: ['lin', 'tshirt', 'armure'], oui: 'Oui ! L\'armure en métal le protège.', non: { lin: 'Cet habit léger est celui du pharaon. Cherche l\'habit en métal.', tshirt: 'Le tee-shirt, c\'est d\'aujourd\'hui. Cherche l\'habit en métal.' } },
        { partie: 'main', q: 'Que tient-il dans la main ?', bon: 'epee', choix: ['epee', 'ardoise', 'smartphone'], oui: 'Oui ! Le chevalier a son épée.', non: { ardoise: 'L\'ardoise, c\'est pour écrire à l\'école. Que tient un chevalier ?', smartphone: 'Le téléphone n\'existait pas encore ! Que tient un chevalier ?' } }
      ], souvenir: 'chateau', note: 'Le chevalier portait une armure pour se protéger.' },
    { id: 'd1', ep: 'd', type: 'cache', titre: 'Les trésors du port', consigne: 'Trouve les 4 objets des marins.', dit: 'Les grands bateaux partent explorer les mers. Trouve les quatre objets des marins.',
      chercher: ['boussole', 'carte', 'sablier', 'mais'], leurres: ['ancre', 'livre'], garde: ['boussole', 'carte'], caches: 1, souvenir: 'boussole', note: 'Les marins trouvaient leur chemin avec la boussole et les cartes.' },
    { id: 'd2', ep: 'd', type: 'ordre', titre: 'Du plus ancien au plus récent', consigne: 'Range du plus ancien au plus récent.', dit: 'Range les images, du plus ancien au plus récent. Touche d\'abord le plus ancien.',
      manches: [
        { cartes: ['tente', 'pyramide', 'chateau'], aide: 'D\'abord la tente de la Préhistoire, puis la pyramide d\'Égypte, puis le château fort.' },
        { cartes: ['caravelle', 'locomotive', 'fusee'], aide: 'D\'abord le bateau à voiles, puis le train à vapeur, puis la fusée.' },
        { cartes: ['feu', 'chandelle', 'ampoule'], aide: 'D\'abord le feu, puis la chandelle, puis l\'ampoule électrique.' }
      ], souvenir: 'caravelle', note: 'Avec le temps, on voyage de plus en plus vite, et de plus en plus loin.' },
    { id: 't1', ep: 't', type: 'intrus', titre: 'L\'intrus de la gare', consigne: 'Quel objet n\'existait pas il y a cent ans ?', dit: 'Voici le temps des trains à vapeur, il y a cent ans. Quel objet n\'existait pas encore ?',
      manches: [{ intrus: 'smartphone', n: 5 }, { intrus: 'ordi', n: 5 }, { intrus: 'fusee', n: 6 }], souvenir: 'ampoule', note: 'Il y a cent ans, il n\'y avait ni téléphone portable, ni ordinateur.' },
    { id: 't2', ep: 't', type: 'habille', titre: 'Habille l\'écolier', consigne: 'Habille l\'écolier d\'il y a cent ans.', dit: 'Habille l\'écolier d\'il y a cent ans.', qui: 'L\'écolier',
      etapes: [
        { partie: 'tete', q: 'Que met-il sur la tête ?', bon: 'beret', choix: ['casquette', 'nemes', 'beret'], oui: 'Oui ! Beaucoup d\'écoliers portaient un béret.', non: { casquette: 'Cette casquette est d\'aujourd\'hui. Cherche le chapeau tout rond.', nemes: 'Ça, c\'est la coiffe du pharaon. Cherche le chapeau tout rond.' } },
        { partie: 'corps', q: 'Quel habit porte-t-il ?', bon: 'blouse', choix: ['blouse', 'armure', 'tshirt'], oui: 'Oui ! La blouse protège ses habits des taches d\'encre.', non: { armure: 'L\'armure, c\'est pour le chevalier. Cherche la blouse d\'école.', tshirt: 'Ce tee-shirt est d\'aujourd\'hui. Cherche la blouse d\'école.' } },
        { partie: 'main', q: 'Que tient-il dans la main ?', bon: 'ardoise', choix: ['sceptre', 'ardoise', 'smartphone'], oui: 'Oui ! Sur l\'ardoise, on écrit à la craie, puis on efface.', non: { sceptre: 'Ça, c\'est le bâton du pharaon. Cherche de quoi écrire.', smartphone: 'Le téléphone portable n\'existait pas encore ! Cherche de quoi écrire.' } }
      ], souvenir: 'locomotive', note: 'À l\'école, on écrivait sur une ardoise et à la plume.' }
  ];

  const vie = (ep, cats) => Object.keys(cats).map(c => ({ cat: c, q: cats[c].q || Q[c], ic: ICQ[c], choix: cats[c].choix }));

  const M7 = [
    { id: 'p1', ep: 'p', type: 'intrus', titre: 'L\'intrus de la Préhistoire', consigne: 'Un objet n\'a rien à faire chez les chasseurs de mammouths. Trouve-le, puis explique pourquoi.',
      manches: [
        { intrus: 'dino', n: 4, q: 'Pourquoi le dinosaure est-il l\'intrus ?', bravo: 'Exact : les derniers grands dinosaures ont disparu il y a 66 millions d\'années. Aucun humain n\'en a jamais croisé ! Seuls leurs descendants, les oiseaux, sont encore là.',
          raisons: [{ t: 'Les dinosaures ont disparu bien avant l\'apparition des humains.', ok: 1 }, { t: 'Les dinosaures vivaient seulement dans la mer.', non: 'Non, beaucoup vivaient sur la terre ferme. Pense plutôt au temps : ont-ils vécu en même temps que les humains ?' }, { t: 'Les chasseurs les avaient tous mangés.', non: 'Impossible : aucun humain n\'a jamais vu de dinosaure vivant. Ils avaient disparu depuis des millions d\'années.' }] },
        { intrus: 'roue', n: 5, q: 'Pourquoi la roue est-elle l\'intrus ?', bravo: 'Oui : la roue apparaît il y a environ 5 500 ans, bien après ces chasseurs de mammouths.',
          raisons: [{ t: 'Elle est trop petite pour transporter un mammouth.', non: 'Ce n\'est pas une question de taille : à cette époque, personne n\'a encore eu l\'idée de la roue.' }, { t: 'La roue n\'a été inventée que bien plus tard.', ok: 1 }, { t: 'Au temps des mammouths, les roues étaient en pierre.', non: 'Les roues en pierre, c\'est dans les dessins animés ! Les premières roues sont en bois, et bien plus récentes.' }] }
      ], souvenir: 'mammouth', note: 'Aucun humain n\'a croisé de dinosaure : 66 millions d\'années les séparent. La roue, elle, n\'apparaît qu\'il y a environ 5 500 ans.' },
    { id: 'p2', ep: 'p', type: 'vie', titre: 'Vivre à la Préhistoire', consigne: 'Comment vivaient les chasseurs de la Préhistoire ?',
      questions: vie('p', {
        maison: { choix: [{ t: 'Tout au fond d\'une grotte sombre', non: 'Au fond des grottes, il fait noir et humide : on y peint parfois, mais on n\'y habite pas. On s\'abrite à l\'entrée, à la lumière.' }, { t: 'Sous une tente en peaux, ou à l\'entrée d\'une grotte', ic: 'tente', ok: 1, plus: 'Les chasseurs sont nomades : ils suivent les troupeaux et déplacent leur campement.' }, { t: 'Dans une maison en pierre', ic: 'maison', non: 'Pas encore : ces chasseurs se déplacent souvent. Il leur faut un abri léger, facile à démonter.' }] },
        nourriture: { choix: [{ t: 'Le gibier, le poisson, les fruits et les plantes sauvages', ic: 'sagaie', ok: 1, plus: 'On vit de la chasse, de la pêche et de la cueillette. Cultiver des champs viendra bien plus tard, il y a environ 10 000 ans.' }, { t: 'Du pain et des pâtes', ic: 'pain', non: 'Pour faire du pain, il faut cultiver du blé. Or l\'agriculture n\'existe pas encore.' }, { t: 'Des œufs de dinosaure', ic: 'dino', non: 'Impossible : les dinosaures ont disparu des millions d\'années avant les premiers humains.' }] },
        ecriture: { choix: [{ t: 'Avec des lettres gravées dans la pierre', non: 'Il n\'y a pas encore de lettres : personne n\'a inventé l\'écriture.' }, { t: 'Sur du papyrus', ic: 'papyrus', non: 'Le papyrus, ce sera en Égypte, bien plus tard. Pour l\'instant, personne ne sait écrire.' }, { t: 'On n\'écrit pas : on dessine et on peint', ic: 'peinture', ok: 1, plus: 'L\'écriture n\'existe pas encore. Quand elle sera inventée, il y a plus de 5 000 ans, la Préhistoire sera terminée : ce sera le début de l\'Histoire.' }] },
        deplacement: { choix: [{ t: 'À cheval', ic: 'cheval', non: 'À cette époque, les chevaux sont sauvages : on les chasse, on ne les monte pas.' }, { t: 'À pied', ic: 'pas', ok: 1, plus: 'On marche beaucoup, en portant ses affaires. Ni roue, ni animal à monter !' }, { t: 'En chariot', ic: 'roue', non: 'Pas de chariot sans roue… et la roue ne sera inventée que bien plus tard.' }] }
      }), souvenir: 'tente', note: 'À la Préhistoire, les chasseurs-cueilleurs sont nomades. Ils vivent sous des tentes ou à l\'entrée des grottes, et ne connaissent pas l\'écriture.' },

    { id: 'e1', ep: 'e', type: 'vie', titre: 'Vivre au bord du Nil', consigne: 'Comment vivaient les Égyptiens au temps des pyramides ?',
      questions: vie('e', {
        maison: { choix: [{ t: 'Dans une pyramide', ic: 'pyramide', non: 'Les pyramides sont des tombeaux pour les pharaons : personne n\'y habite.' }, { t: 'Sous une tente en peaux', ic: 'tente', non: 'Les Égyptiens ne sont pas nomades : ils cultivent leurs champs au bord du Nil et bâtissent de vraies maisons.' }, { t: 'Dans une maison en briques de terre séchée', ic: 'maisonterre', ok: 1, plus: 'Les briques sont faites avec la boue du Nil, séchée au soleil. Le toit plat sert de terrasse.' }] },
        nourriture: { choix: [{ t: 'Du pain, des oignons, du poisson et des fruits', ic: 'pain', ok: 1, plus: 'Le pain est la base des repas. Grâce au Nil, qui arrose les champs, le blé pousse bien.' }, { t: 'Des pommes de terre et des tomates', non: 'Elles poussent alors seulement en Amérique : personne ne les connaît en Égypte.' }, { t: 'De la viande de mammouth', ic: 'mammouth', non: 'Il n\'y a pas de mammouths en Égypte ! Les Égyptiens sont surtout des cultivateurs.' }] },
        ecriture: { choix: [{ t: 'Avec les lettres de notre alphabet', non: 'Notre alphabet arrivera bien plus tard. Les Égyptiens utilisent des signes dessinés.' }, { t: 'Avec des hiéroglyphes, sur du papyrus', ic: 'papyrus', ok: 1, plus: 'Les hiéroglyphes sont des centaines de petits dessins. Les scribes, qui savent les tracer, sont très respectés.' }, { t: 'On ne sait pas encore écrire', ic: 'peinture', non: 'Si ! L\'Égypte est l\'une des toutes premières civilisations à écrire, il y a plus de 5 000 ans.' }] },
        deplacement: { choix: [{ t: 'À dos de dromadaire', non: 'Surprise : au temps des pyramides, il n\'y a pas encore de dromadaires en Égypte. On charge des ânes.' }, { t: 'En chariot, sur des routes pavées', ic: 'roue', non: 'Les routes pavées, ce sera l\'affaire des Romains. En Égypte, on préfère le fleuve.' }, { t: 'En bateau sur le Nil, ou à pied', ic: 'barque', ok: 1, plus: 'Le Nil est la grande route de l\'Égypte. Sur la terre ferme, les charges voyagent à dos d\'âne.' }] }
      }), souvenir: 'papyrus', note: 'Les Égyptiens vivent au bord du Nil, dans des maisons en briques de terre. Ils écrivent en hiéroglyphes sur du papyrus.' },
    { id: 'e2', ep: 'e', type: 'intrus', titre: 'L\'intrus des pharaons', consigne: 'Attention, l\'intrus vient d\'une autre époque du passé. Trouve-le et explique pourquoi.',
      manches: [
        { intrus: 'heaume', n: 5, q: 'Pourquoi le heaume est-il l\'intrus ?', bravo: 'Oui : plus de 3 000 ans séparent les grandes pyramides des chevaliers du Moyen Âge.',
          raisons: [{ t: 'Il est trop lourd pour un pharaon.', non: 'Le poids n\'y change rien : ce casque n\'a pas encore été inventé. De quelle époque vient-il ?' }, { t: 'En Égypte, on ne connaît pas le métal.', non: 'Si, les Égyptiens travaillent le cuivre et l\'or. Mais ce casque-là est celui des chevaliers.' }, { t: 'Les chevaliers n\'existeront que des milliers d\'années plus tard.', ok: 1 }] },
        { intrus: 'piece', n: 5, q: 'Pourquoi la pièce de monnaie est-elle l\'intrus ?', bravo: 'Oui : on échange du grain, du pain ou des tissus. Les premières pièces de monnaie n\'apparaîtront que près de 2 000 ans plus tard.',
          raisons: [{ t: 'Au temps des pyramides, la monnaie n\'existe pas encore.', ok: 1 }, { t: 'Les Égyptiens n\'aiment pas l\'or.', non: 'Au contraire, ils adorent l\'or et en font des bijoux ! Mais ils n\'en font pas des pièces.' }, { t: 'En Égypte, les pièces sont carrées.', non: 'Ni rondes ni carrées : il n\'y a pas de pièces du tout. Alors, comment paie-t-on ? En échangeant des choses.' }] }
      ], souvenir: 'scarabee', note: 'Au temps des pyramides, il n\'y a pas de monnaie : on échange du grain, du pain, des tissus.' },

    { id: 'g1', ep: 'g', type: 'vie', titre: 'Vivre en Gaule', consigne: 'Comment vivaient les Gaulois et les Romains ?',
      questions: vie('g', {
        maison: { choix: [{ t: 'Dans une hutte en pierre, près d\'un menhir', non: 'Les menhirs sont bien plus vieux : ils ont été dressés des milliers d\'années avant les Gaulois.' }, { t: 'Dans une maison de bois et de terre, au toit de chaume', ic: 'chaumiere', ok: 1, plus: 'Les murs sont en torchis (de la terre et de la paille) et le toit en chaume. Les Romains, eux, bâtissent en pierre, avec des toits de tuiles.' }, { t: 'Dans un château fort', ic: 'chateau', non: 'Les châteaux forts datent du Moyen Âge, environ mille ans plus tard.' }] },
        nourriture: { choix: [{ t: 'Du sanglier rôti à chaque repas', non: 'C\'est une légende ! Les Gaulois chassent peu : ils élèvent surtout des cochons, des vaches et des moutons.' }, { t: 'Du maïs et du chocolat', ic: 'mais', non: 'Le maïs et le cacao poussent en Amérique : on ne les connaîtra en Europe que 1 500 ans plus tard.' }, { t: 'Des céréales, des légumes et du porc de leurs fermes', ic: 'pain', ok: 1, plus: 'Les Gaulois sont d\'excellents fermiers et éleveurs. Ils mangent des bouillies, des galettes, du porc… et très peu de sanglier !' }] },
        ecriture: { choix: [{ t: 'Les druides apprennent par cœur ; les Romains écrivent en latin', ic: 'tablette', ok: 1, plus: 'Les Gaulois écrivent très peu : leur savoir se transmet par la parole. Avec les Romains, le latin et l\'écriture se répandent.' }, { t: 'Avec des hiéroglyphes', ic: 'papyrus', non: 'Les hiéroglyphes sont l\'écriture des Égyptiens, pas celle des Gaulois ni des Romains.' }, { t: 'Dans des livres imprimés', ic: 'livre', non: 'L\'imprimerie ne sera mise au point en Europe que 1 500 ans plus tard.' }] },
        deplacement: { choix: [{ t: 'En bateau à vapeur', non: 'La machine à vapeur n\'arrivera que bien plus tard, il y a environ 250 ans.' }, { t: 'À pied, à cheval ou en chariot', ic: 'cheval', ok: 1, plus: 'Les Romains construisent de longues routes solides, couvertes de cailloux ou de pavés : les voies romaines. Certaines routes d\'aujourd\'hui suivent encore leur tracé.' }, { t: 'Toujours à pied : on ne sait pas monter à cheval', ic: 'pas', non: 'Si : Gaulois et Romains sont de bons cavaliers, et leurs chariots roulent sur les routes.' }] }
      }), souvenir: 'tonneau', note: 'Les Gaulois sont fermiers et artisans. Après la conquête de la Gaule par Jules César (vers 50 avant J.-C.), on vit peu à peu à la romaine : routes, aqueducs, latin.' },
    { id: 'g2', ep: 'g', type: 'frise', titre: 'La frise du temps (1)', consigne: 'Place les trois époques sur la frise, de la plus ancienne à la plus récente.',
      cartes: ['p', 'e', 'g'], souvenir: 'bouclier', note: 'Dans l\'ordre : la Préhistoire, l\'Égypte ancienne, puis les Gaulois et les Romains.' },
    { id: 'g3', ep: 'g', type: 'intrus', titre: 'L\'intrus de la voie romaine', consigne: 'Un objet vient d\'une époque plus récente. Trouve-le et explique pourquoi.',
      manches: [
        { intrus: 'livre', n: 5, q: 'Pourquoi le livre imprimé est-il l\'intrus ?', bravo: 'Oui : les Romains écrivent à la main, sur des rouleaux et des tablettes de cire. Les livres imprimés n\'arriveront que 1 500 ans plus tard.',
          raisons: [{ t: 'Les Romains ne savent pas lire.', non: 'Si, une partie des Romains savent lire et écrire, en latin. Regarde plutôt comment ce livre a été fabriqué.' }, { t: 'L\'imprimerie n\'existe pas encore : on écrit tout à la main.', ok: 1 }, { t: 'Le papier est interdit aux Gaulois.', non: 'Rien n\'est interdit : le papier et l\'imprimerie ne sont tout simplement pas encore connus en Europe.' }] },
        { intrus: 'boussole', n: 6, q: 'Pourquoi la boussole est-elle l\'intrus ?', bravo: 'Oui : la boussole vient de Chine, et n\'est utilisée en Europe que plus de mille ans après. Les Romains se repèrent avec le soleil, les étoiles et les côtes.',
          raisons: [{ t: 'Les Romains ne voyagent jamais.', non: 'Au contraire, ils voyagent beaucoup, sur leurs routes et sur la mer ! Mais sans cet instrument.' }, { t: 'Une boussole ne marche que sur un bateau.', non: 'Une boussole marche partout. Le problème, c\'est l\'époque : elle n\'est pas encore arrivée en Europe.' }, { t: 'La boussole n\'arrivera en Europe qu\'au Moyen Âge.', ok: 1 }] }
      ], souvenir: 'amphore', note: 'Les Romains n\'ont ni boussole ni livres imprimés : ils écrivent à la main et se repèrent avec le soleil et les étoiles.' },

    { id: 'm1', ep: 'm', type: 'intrus', titre: 'L\'intrus du château', consigne: 'Un objet n\'a rien à faire au Moyen Âge. Trouve-le et explique pourquoi.',
      manches: [
        { intrus: 'mais', n: 5, q: 'Pourquoi l\'épi de maïs est-il l\'intrus ?', bravo: 'Oui : le maïs n\'arrive en Europe qu\'après les voyages de Christophe Colomb, à partir de 1492.',
          raisons: [{ t: 'Le maïs pousse en Amérique, que les Européens ne connaissent pas encore.', ok: 1 }, { t: 'Les chevaliers ne mangent que de la viande.', non: 'Non : au Moyen Âge, on mange surtout du pain, des bouillies et des légumes. Mais d\'où vient le maïs ?' }, { t: 'Le maïs ne pousse que dans les pays froids.', non: 'C\'est plutôt une plante qui aime la chaleur. Demande-toi sur quel continent on la cultive alors.' }] },
        { intrus: 'telephone', n: 6, q: 'Pourquoi le téléphone est-il l\'intrus ?', bravo: 'Oui : le téléphone date de 1876. Au Moyen Âge, pour porter une nouvelle, on envoie un messager à cheval !',
          raisons: [{ t: 'Il n\'y a pas de fil assez long.', non: 'Fil ou pas, le téléphone n\'existe pas : il faudra d\'abord apprendre à se servir de l\'électricité.' }, { t: 'Seul le roi a le droit de téléphoner.', non: 'Même le roi ne le peut pas : l\'appareil ne sera inventé que bien plus tard.' }, { t: 'Le téléphone ne sera inventé que des siècles plus tard.', ok: 1 }] }
      ], souvenir: 'ecu', note: 'Au Moyen Âge, on ne connaît en Europe ni le maïs, ni la pomme de terre, ni la tomate : ils viennent d\'Amérique.' },
    { id: 'm2', ep: 'm', type: 'vie', titre: 'Vivre au Moyen Âge', consigne: 'Comment vivait-on au temps des châteaux forts ?',
      questions: vie('m', {
        maison: { choix: [{ t: 'Tout le monde habite au château', ic: 'chateau', non: 'Seuls le seigneur, sa famille, ses serviteurs et ses soldats vivent au château. Les paysans s\'y réfugient en cas de danger.' }, { t: 'Au village, dans une maison de bois et de terre', ic: 'chaumiere', ok: 1, plus: 'Neuf personnes sur dix sont des paysans. Leur maison n\'a souvent qu\'une seule pièce, où l\'on vit autour du feu.' }, { t: 'Sous des tentes, en changeant souvent d\'endroit', ic: 'tente', non: 'Non : les paysans restent près de leurs champs, dans leur village.' }] },
        nourriture: { choix: [{ t: 'Des frites et des tomates', non: 'Pommes de terre et tomates viennent d\'Amérique : au Moyen Âge, personne ne les connaît en Europe.' }, { t: 'Du gibier rôti tous les jours', non: 'La grande chasse, au cerf ou au sanglier, est surtout réservée aux seigneurs. Les paysans mangent peu de viande.' }, { t: 'Du pain, de la soupe et des bouillies', ic: 'pain', ok: 1, plus: 'On mange beaucoup de pain et de légumes : choux, pois, fèves. La viande est surtout pour les jours de fête… et pour la table du seigneur.' }] },
        ecriture: { choix: [{ t: 'À la plume d\'oie, sur du parchemin', ic: 'plume', ok: 1, plus: 'Peu de gens savent lire. Les livres sont copiés à la main, souvent par des moines : un seul livre peut demander des mois de travail.' }, { t: 'En hiéroglyphes, sur du papyrus', ic: 'papyrus', non: 'Ça, c\'est l\'Égypte ancienne. Au Moyen Âge, on écrit sur du parchemin, fait avec de la peau d\'animal.' }, { t: 'Avec une machine à imprimer, depuis toujours', ic: 'livre', non: 'L\'imprimerie n\'arrive en Europe qu\'à la toute fin du Moyen Âge, vers 1450. Avant, tout est copié à la main.' }] },
        deplacement: { choix: [{ t: 'À bicyclette', ic: 'velo', non: 'La bicyclette ne sera inventée qu\'au XIX<sup>e</sup> siècle, il y a environ deux cents ans.' }, { t: 'À pied, à cheval ou en charrette', ic: 'cheval', ok: 1, plus: 'La plupart des gens marchent, et s\'éloignent peu de leur village. Traverser la France à cheval prend plus de deux semaines.' }, { t: 'En train à vapeur', ic: 'locomotive', non: 'Les premiers trains ne rouleront que vers 1830.' }] }
      }), souvenir: 'couronne', note: 'Au Moyen Âge, neuf personnes sur dix sont des paysans. Les livres sont copiés à la main, souvent par des moines.' },
    { id: 'm3', ep: 'm', type: 'inventions', titre: 'Les grandes inventions (1)', consigne: 'Range ces quatre inventions, de la plus ancienne à la plus récente.',
      cartes: ['feu', 'roue', 'imprimerie', 'ampoule'], souvenir: 'chandelle', note: 'Le feu, puis la roue, puis l\'imprimerie, puis l\'ampoule électrique : chaque invention change la vie.' },

    { id: 'd1', ep: 'd', type: 'vie', titre: 'Vivre au temps des caravelles', consigne: 'Comment vivait-on au temps des grandes découvertes ?',
      questions: vie('d', {
        maison: { choix: [{ t: 'En ville, dans des maisons à colombages', ic: 'maison', ok: 1, plus: 'Les colombages sont des poutres de bois qui dessinent des croisillons sur les murs. On en voit encore dans certaines vieilles villes. Mais la plupart des gens vivent toujours à la campagne.' }, { t: 'Dans des immeubles de dix étages', non: 'Les très hauts immeubles n\'existent pas : sans ascenseur ni béton, on ne dépasse guère quelques étages.' }, { t: 'Dans des châteaux forts, comme tout le monde', ic: 'chateau', non: 'Même au Moyen Âge, presque personne n\'habitait au château. Et vers 1500, les rois préfèrent les beaux palais aux forteresses.' }] },
        nourriture: { q: 'Que mangent les marins pendant la traversée ?', choix: [{ t: 'Des fruits et des légumes frais chaque jour', non: 'Impossible : après quelques semaines de mer, les aliments frais sont épuisés ou abîmés.' }, { t: 'Des biscuits très durs et de la viande salée', ic: 'pain', ok: 1, plus: 'Sans réfrigérateur, on emporte ce qui se conserve : biscuits secs, viande et poisson salés. Faute de fruits frais, beaucoup de marins tombent malades.' }, { t: 'Des tomates et des pommes de terre', ic: 'mais', non: 'Au départ, les Européens ne connaissent pas encore ces plantes d\'Amérique : ils vont justement les découvrir !' }] },
        ecriture: { choix: [{ t: 'Tous les livres sont encore copiés à la main', ic: 'plume', non: 'Plus maintenant : l\'imprimerie vient d\'être mise au point en Europe.' }, { t: 'Sur des tablettes de cire, comme les Romains', ic: 'tablette', non: 'Vers 1500, on écrit surtout à la plume, sur du papier.' }, { t: 'À la plume, et on lit des livres imprimés', ic: 'livre', ok: 1, plus: 'Depuis 1450 environ, l\'imprimerie permet de fabriquer beaucoup de livres. Les récits des explorateurs circulent dans toute l\'Europe.' }] },
        deplacement: { q: 'Comment traverse-t-on l\'océan ?', choix: [{ t: 'Sur un bateau à vapeur', ic: 'locomotive', non: 'Les bateaux à vapeur n\'apparaîtront qu\'environ 300 ans plus tard.' }, { t: 'On ne traverse pas : on croit que la Terre est plate', non: 'C\'est une idée fausse ! Les savants savent depuis l\'Antiquité que la Terre est ronde. Ce qu\'ils ignorent, c\'est l\'existence de l\'Amérique.' }, { t: 'Sur une caravelle, poussée par le vent', ic: 'caravelle', ok: 1, plus: 'En 1492, Christophe Colomb part d\'Espagne et traverse l\'Atlantique : le voyage dure un peu plus de deux mois. Il croit arriver en Asie… mais il aborde en Amérique, où vivent déjà des millions de personnes.' }] }
      }), souvenir: 'carte', note: 'En 1492, Christophe Colomb traverse l\'Atlantique. L\'Amérique n\'est une découverte que pour les Européens : des peuples y vivent depuis des milliers d\'années.' },
    { id: 'd2', ep: 'd', type: 'frise', titre: 'La frise du temps (2)', consigne: 'Place les six époques sur la frise, de la plus ancienne à la plus récente.',
      cartes: ['p', 'e', 'g', 'm', 'd', 't'], souvenir: 'sablier', note: 'Préhistoire, Égypte ancienne, Gaulois et Romains, Moyen Âge, grandes découvertes, puis le temps des trains à vapeur.' },
    { id: 'd3', ep: 'd', type: 'intrus', titre: 'L\'intrus du port', consigne: 'Un objet n\'existe pas encore vers 1500. Trouve-le et explique pourquoi.',
      manches: [
        { intrus: 'ampoule', n: 5, q: 'Pourquoi l\'ampoule est-elle l\'intrus ?', bravo: 'Oui : l\'ampoule date d\'environ 1880. À bord, on s\'éclaire avec des lanternes et des chandelles.',
          raisons: [{ t: 'Le vent de la mer l\'éteindrait.', non: 'Le vent éteint une flamme, pas une ampoule ! Mais l\'ampoule n\'existe pas encore.' }, { t: 'On ne sait pas encore faire de la lumière avec l\'électricité.', ok: 1 }, { t: 'Les marins dorment toute la nuit.', non: 'Non, des marins veillent toujours la nuit. Ils s\'éclairent… mais avec quoi ?' }] },
        { intrus: 'velo', n: 6, q: 'Pourquoi la bicyclette est-elle l\'intrus ?', bravo: 'Oui : les premiers vélos datent du XIX<sup>e</sup> siècle. Vers 1500, on se déplace à pied, à cheval ou en bateau.',
          raisons: [{ t: 'La bicyclette ne sera inventée qu\'environ 300 ans plus tard.', ok: 1 }, { t: 'On ne peut pas pédaler sur un bateau.', non: 'C\'est vrai, mais même à terre personne n\'a de vélo : il n\'est pas encore inventé.' }, { t: 'Les vélos sont réservés aux rois.', non: 'Même les rois n\'en ont pas ! Cherche du côté de la date d\'invention.' }] }
      ], souvenir: 'ancre', note: 'Vers 1500, pas d\'électricité : on s\'éclaire à la lanterne. La bicyclette n\'existe pas non plus.' },

    { id: 't1', ep: 't', type: 'vie', titre: 'Vivre il y a cent ans', consigne: 'Comment vivait-on il y a cent ans, au temps des trains à vapeur ?',
      questions: vie('t', {
        maison: { choix: [{ t: 'Dans des maisons avec télévision et ordinateur', ic: 'tele', non: 'La télévision et l\'ordinateur n\'existent pas encore dans les maisons.' }, { t: 'Dans des châteaux forts', ic: 'chateau', non: 'Les châteaux forts ne servent plus depuis des siècles : ce sont déjà de vieilles pierres.' }, { t: 'Dans des maisons chauffées au poêle, souvent sans salle de bains', ic: 'maison', ok: 1, plus: 'On se chauffe au bois ou au charbon. Beaucoup de familles vont chercher l\'eau à la pompe ou à la fontaine.' }] },
        nourriture: { choix: [{ t: 'Des plats surgelés', non: 'Sans congélateur, pas de surgelés ! Ils n\'arriveront que bien plus tard.' }, { t: 'Les produits du jardin, de la ferme et du marché', ic: 'pain', ok: 1, plus: 'Pas de réfrigérateur dans les maisons : on garde les aliments à la cave ou dans un garde-manger, et l\'on fait ses courses souvent.' }, { t: 'Exactement la même chose qu\'au Moyen Âge', non: 'Pas tout à fait : depuis les grandes découvertes, on mange aussi des pommes de terre, des tomates, du chocolat…' }] },
        ecriture: { choix: [{ t: 'Au porte-plume, trempé dans l\'encrier', ic: 'encrier', ok: 1, plus: 'À l\'école, chaque pupitre a son encrier. Gare aux taches d\'encre violette sur le cahier !' }, { t: 'Au stylo à bille', non: 'Le stylo à bille ne se répandra que vers 1950.' }, { t: 'À la plume d\'oie, sur du parchemin', ic: 'plume', non: 'C\'était au Moyen Âge. Il y a cent ans, la plume est en métal et l\'on écrit sur du papier.' }] },
        deplacement: { choix: [{ t: 'En avion, pour partir en vacances', non: 'L\'avion vient d\'être inventé (premier vol à moteur en 1903) : il transporte encore très peu de voyageurs.' }, { t: 'En train à grande vitesse', non: 'Le TGV ne roulera en France qu\'à partir de 1981.' }, { t: 'En train à vapeur, à vélo, à cheval… parfois en automobile', ic: 'locomotive', ok: 1, plus: 'Le train à vapeur relie les villes. Les automobiles sont encore rares : dans les rues, on croise beaucoup de chevaux et de vélos.' }] }
      }), souvenir: 'encrier', note: 'Il y a cent ans : trains à vapeur, porte-plume et encrier, poêle à charbon. L\'électricité arrive peu à peu dans les maisons.' },
    { id: 't2', ep: 't', type: 'intrus', titre: 'L\'intrus de la gare', consigne: 'Un objet n\'existe pas encore il y a cent ans. Trouve-le et explique pourquoi.',
      manches: [
        { intrus: 'tele', n: 6, q: 'Pourquoi la télévision est-elle l\'intrus ?', bravo: 'Oui : il y a cent ans, on lit le journal, et la radio commence tout juste à entrer dans les maisons.',
          raisons: [{ t: 'Il n\'y a pas encore d\'électricité du tout.', non: 'Si : l\'électricité existe déjà et arrive peu à peu dans les villes. C\'est la télévision qui n\'est pas prête.' }, { t: 'La télévision n\'entrera dans les maisons que plus tard, vers 1950.', ok: 1 }, { t: 'Les écrans coûtent trop cher.', non: 'Ce n\'est pas une question de prix : on ne trouve encore aucun téléviseur dans les magasins.' }] },
        { intrus: 'ordi', n: 6, q: 'Pourquoi l\'ordinateur est-il l\'intrus ?', bravo: 'Oui : les premiers ordinateurs datent des années 1940, et ils sont grands comme une pièce ! Les ordinateurs portables arriveront bien après.',
          raisons: [{ t: 'Il n\'y a pas de bureau pour le poser.', non: 'Des bureaux, il y en a ! C\'est l\'ordinateur qui manque.' }, { t: 'On préfère écrire à la main.', non: 'On n\'a pas le choix : on écrit à la plume ou à la machine à écrire, car l\'ordinateur n\'est pas inventé.' }, { t: 'Les ordinateurs n\'existent pas encore.', ok: 1 }] }
      ], souvenir: 'phono', note: 'Ni télévision ni ordinateur il y a cent ans : on lit le journal, et l\'on écoutera bientôt la radio.' },
    { id: 't3', ep: 't', type: 'inventions', titre: 'Les grandes inventions (2)', consigne: 'Range les six inventions, de la plus ancienne à la plus récente.',
      cartes: ['feu', 'roue', 'ecriture', 'imprimerie', 'vapeur', 'ampoule'], egaux: [['roue', 'ecriture']], souvenir: 'locomotive',
      note: 'Feu, roue, écriture, imprimerie, machine à vapeur, électricité : six inventions qui ont changé le monde. La roue et l\'écriture ont presque le même âge.' }
  ];

  // Typographie française, appliquée à tous les textes : apostrophe courbe ; espace insécable devant « : ; ? ! », dans les
  // milliers (20 000) et entre un nombre et son unité (800 ans) ; jamais de « ? » ou de « 000 ans » tout seul en début de ligne.
  const typo = v => v.replace(/'/g, '\u2019').replace(/ ([:;?!»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d{3}(?!\d))/g, '$1\u00a0').replace(/(\d) (?=(ans|millions|siècles|mois|semaines|étages)(?![a-zà-ÿ]))/g, '$1\u00a0').replace(/ avant J\.-C\./g, '\u00a0avant\u00a0J.-C.');
  function inseca(o) { Object.keys(o).forEach(k => { const v = o[k]; if (typeof v === 'string') { if (/[ ']/.test(v)) o[k] = typo(v); } else if (v && typeof v === 'object') inseca(v); }); }
  inseca([EPOQUES, OBJETS, INVENTIONS, M4, M7]);

  // Le niveau où chaque mission convient (il se lit comme un âge) ; petits.js et grands.js ajoutent les séries 3 et 9.
  const AGES = { 4: [4, 4.2, 4.4, 4.5, 4.6, 4.8, 4.9, 5, 5.2, 5.3, 5.5, 5.6], 7: [6, 6.1, 6.2, 6.4, 6.5, 6.6, 6.8, 6.9, 7, 7.1, 7.2, 7.3, 7.4, 7.5, 7.6, 7.8] };

  window.Histoire = { EPOQUES: EPOQUES, OBJETS: OBJETS, INVENTIONS: INVENTIONS, MISSIONS: { 4: M4, 7: M7 }, AGES: AGES, inseca: inseca };
})();
