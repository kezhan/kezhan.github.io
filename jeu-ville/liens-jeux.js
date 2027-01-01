/* Where each game belongs in real life, and why: { place: { game: what the child reads when the game is met there } }.
 * The places: the shops (commerces.js), the schools, stations, laboratories… (lieux.js), and what one walks past outside: parc grass and trees, eau the river, pont a bridge, route traffic lights and crossings, histoire an old story on a panel, place anywhere else.
 * The sentence starts from the thing one sees, and leads to the game. A game may stand in several places. A new game: one line, in at least one place (node jeu-ville/outils/liens-jeux.js checks it). */
export const LIENS = {
  pain: {
    'jeu-patisserie': 'Le boulanger pèse sa farine au gramme près. Et toi, tu sais peser ?',
    'jeu-fractions': 'Une tarte, six amis, et personne ne veut la petite part. À toi de couper !',
    'jeu-metiers': 'Avant le pain, il y a la farine. Avant la farine, il y a le blé. Et qui fait tout ça ?'
  },
  epicerie: {
    'jeu-frigo': 'Les courses sont faites. Que faut-il manger en premier ? Le gardien du frigo lit les dates.',
    'jeu-monnaie': 'Ici, on paie et on rend la monnaie. Et si tu tenais la caisse ?',
    'jeu-cuisine': 'Que peut-on cuisiner avec tout cela ? Les petits chefs ont dix pays d’idées.',
    'jeu-mesures': 'Un kilo de pommes, un litre de lait : tout ici se pèse ou se mesure.'
  },
  fromage: {
    'jeu-ferme': 'Ce fromage a commencé dans un pré. Va voir qui a donné le lait.',
    'jeu-chimie': 'Comment le lait liquide devient-il un fromage dur ? Plonge dans la matière.'
  },
  chocolat: {
    'jeu-patisserie': 'Un gâteau au chocolat commence par une balance. Il finit par une assiette vide.',
    'jeu-saveurs': 'Tout le monde a un truc infaillible en cuisine. Une cheffe à huit bras vérifie.',
    'jeu-origines': 'Le mot « chocolat » a traversé un océan. D’autres mots cachent aussi leur histoire.'
  },
  cafe: {
    'jeu-quantique': 'Dans ce café-là, le serveur est un chat, et il parle de physique. Oui, un chat.',
    'jeu-philo': 'Au café, on refait le monde. Commence par une grande question.',
    'jeu-sommeil': 'Un café à 16 heures… et cette nuit ? Un loir te propose un pari.'
  },
  resto: {
    'jeu-cuisine': 'Le plat du jour vient peut-être de l’autre bout du monde. Enfile ta toque !',
    'jeu-fractions': 'Une pizza pour quatre, et voilà un cinquième ami. Vite, il faut recouper !',
    'jeu-saveurs': 'Faut-il saler l’eau des pâtes avant ou après ? Une cheffe à huit bras fait l’essai.'
  },
  livres: {
    'jeu-lettres': 'Tous ces livres n’ont que 26 lettres. Apprends à les tracer.',
    'jeu-recits': 'Un cyclope, un roi singe, un très long nez : entre dans leurs livres.',
    'jeu-histoires': 'Les histoires sont inventées par des gens. Toi, par exemple.',
    'jeu-coulisses': 'Qu’y a-t-il derrière le livre que tu aimes ? Passe dans les coulisses.'
  },
  fleurs: {
    'jeu-plante': 'Une plante ne crie pas quand elle a soif. Apprends à la comprendre.',
    'jeu-3d-abeilles': 'Une abeille visite ces fleurs toute la journée. Suis-la jusqu’à sa ruche.',
    'jeu-potager': 'Une graine, de l’eau, du soleil, et beaucoup de patience. Essaie au potager.'
  },
  jouets: {
    'jeu-briques': 'Un tas de briques, mille idées. Dis lesquelles tu as à la maison.',
    'jeu-robot': 'Ce petit robot fait exactement ce qu’on lui dit. Même les bêtises.',
    'jeu-ludotheque': 'Des jeux de société de toujours. Aucun pion perdu sous le canapé !'
  },
  habits: {
    'jeu-maison': 'La chaussette avant la chaussure : même s’habiller a un ordre. Aide Noé !',
    'jeu-argent': 'Soldes ! Est-ce vraiment une bonne affaire ? La pie, elle, sait compter.',
    'jeu-flocons': 'Ce motif se répète comme dans un miroir. Fabrique le tien en papier plié.'
  },
  chaussures: {
    'jeu-mesures': 'Ta pointure raconte la longueur de ton pied. Que sais-tu mesurer d’autre ?',
    'jeu-danse': 'Ces chaussures ont envie de danser. Dix pas à apprendre, puis les tiens.',
    'jeu-maison': 'Faire ses lacets, c’est un nœud et deux oreilles de lapin. Essaie !'
  },
  lunettes: {
    'jeu-lumiere': 'Un verre plie la lumière, un miroir la renvoie. À toi de la guider !',
    'jeu-microscope': 'Des lunettes pour voir loin, un microscope pour voir tout petit.',
    'jeu-braille': 'Et quand les yeux ne voient pas ? On peut lire avec le bout des doigts.'
  },
  bijoux: {
    'jeu-cristaux': 'Ces pierres qui brillent sont des cristaux. Et si tu en faisais pousser un ?',
    'jeu-horloge': 'Toutes ces montres disent l’heure. Sais-tu les écouter ?'
  },
  pharmacie: {
    'jeu-sante': 'Se laver les mains, dormir, bien manger : de bons remèdes, sans flacon.',
    'jeu-3d-corps': 'Où va un médicament, une fois avalé ? Prends le sous-marin et suis le chemin.',
    'jeu-chimie': 'Tout ce qui est dans ces flacons est fait d’atomes. Zoome jusqu’à les voir.'
  },
  coiffeur: {
    'jeu-logique': 'Ce coiffeur coiffe tous ceux qui ne se coiffent pas. Et lui, qui le coiffe ? D’autres énigmes par ici !',
    'jeu-persuasion': '« Avec ce shampoing, tout le monde t’aimera ! » Vraiment ? Un renard explique ses ruses.',
    'jeu-regards': 'Dans le miroir, tu te vois. Le peintre, lui, te verrait autrement.'
  },
  musique: {
    'jeu-instruments': 'Tous ces instruments dorment. Réveille-les : frotte, pince, souffle, tape !',
    'partitions': 'Un piano, une chanson, dix doigts. On peut commencer avec un seul.',
    'jeu-notes': 'Derrière un do se cache un nombre. Le piano le sait, et toi bientôt aussi.'
  },
  galerie: {
    'jeu-artistes': 'Des points, des papiers collés, des ombres : ces tableaux, tu peux les essayer.',
    'jeu-couleurs': 'Avec trois couleurs, un peintre en fabrique mille. Un caméléon te montre comment.',
    'jeu-grandes-oeuvres': 'Ce tableau a un secret, et la loupe est pour toi.'
  },
  sport: {
    'jeu-engrenages': 'Deux roues dentées et une chaîne : ton vélo est une machine. Répares-en d’autres !',
    'jeu-sports': 'Huit sports, huit pays : essaie le geste, sans rien casser dans le magasin.',
    'jeu-route': 'Un vélo tout neuf ? Avant de rouler, on apprend les panneaux.'
  },
  glace: {
    'jeu-matiere': 'Ta glace fond ? C’est une expérience. Vite, regarde avant de la finir !',
    'jeu-hasard': 'Quel parfum plaît le plus ? Compte, dessine des colonnes, et tu le sauras.'
  },
  // ---------- the places of lieux.js
  ecolemusique: {
    'jeu-solfege': 'Les notes se posent sur cinq lignes, comme des oiseaux sur un fil.',
    'jeu-melodies': 'Quelqu’un cherche un air à l’oreille. Aide-le à réparer la boîte à musique.',
    'jeu-orchestre': 'Un lutin par instrument, et le chef, c’est toi.',
    'jeu-rythmes': 'Ton pied tape déjà la mesure. Suis-le !',
    'jeu-instruments': 'Violon, flûte, xylophone : lequel a la même voix que toi ?',
    'jeu-ensemble': 'Jouer seul, c’est bien. Jouer à quatre, il faut s’écouter.',
    'partitions': 'Une chanson que tu connais est ouverte sur le piano. Elle attend tes doigts.',
    'jeu-carnet-musique': 'Cinq minutes par jour : voilà le secret de ceux qui jouent bien.',
    'jeu-grandes-musiques': 'Beethoven, Bach, Clara Schumann : entre dans leur musique, elle est ouverte.',
    'jeu-son': 'Une corde qui tremble, et tout l’air tremble avec elle. Viens voir un son.'
  },
  danse: {
    'jeu-danse': 'La musique est lancée. Dix pas à apprendre, puis ta danse à toi.',
    'jeu-rythmes': 'Un danseur compte dans sa tête : un, deux, trois, quatre. Et toi ?',
    'jeu-spectacle': 'Un casse-noisette, des flocons, des souris : entre dans le ballet.',
    'jeu-scene': 'Valse, samba, flamenco, claquettes : chaque pays a ses pieds.',
    'jeu-corps': 'Danse une minute, puis pose la main sur ton cœur. Pourquoi va-t-il si vite ?'
  },
  gym: {
    'jeu-karate': 'Au dojo, on commence par saluer. Les coups viennent après.',
    'jeu-sports': 'Huit sports de huit pays, et pas une seule goutte de sueur. Enfin, presque.',
    'jeu-olympiades': 'Courir, sauter, lancer : une grenouille t’attend sur la ligne de départ.',
    'jeu-corps': 'Sous ta peau, des muscles tirent sur des os. Viens voir la machine.',
    'jeu-emotions': 'Avant un match, le ventre se serre. Ce n’est pas une maladie, c’est une émotion.',
    'jeu-sommeil': 'Un champion s’entraîne aussi en dormant. Viens parier sur tes nuits.'
  },
  echecs: {
    'jeu-echecs': 'Le cavalier saute, la tour file tout droit, le roi a peur. Apprends-les un par un.',
    'jeu-ludotheque': 'La table d’à côté est libre. Neuf jeux, et un adversaire gentil si tu veux.',
    'jeu-logique': 'Un bon joueur réfléchit avant de bouger. Entraîne-toi avec ces énigmes.',
    'cartes': 'Des cartes d’animaux, d’étoiles et de savants. À gagner, pas à acheter.',
    'jeu-codes': 'Deviner le plan de l’autre, c’est un métier. Celui des agents secrets.',
    'jeu-chances': 'Aux échecs, pas de hasard. Aux dés, que du hasard. Une chèvre t’explique.',
    'jeu-enquetes': 'Trouver une preuve, c’est mettre une idée échec et mat.'
  },
  musee: {
    'jeu-3d-dinos': 'Le squelette de ce dinosaure est encore en morceaux. Tu m’aides à le remonter ?',
    'jeu-musee': 'Soixante œuvres du monde entier, sans avoir mal aux pieds.',
    'jeu-grandes-oeuvres': 'Une vague immense, un tout petit bateau. Entre dans le tableau, sans te mouiller.',
    'jeu-3d-egypte': 'Derrière cette vitrine, il y a le Nil, un scribe et une pyramide en chantier.',
    'jeu-histoire': 'Un vieil outil, une vieille roue : monte dans la machine et va voir leur époque.',
    'jeu-3d-chateau': 'Cette armure a froid sans son château. Va le visiter.',
    'jeu-regards': 'La même pomme, vue de douze façons. Laquelle est la vraie ?',
    'jeu-mythes': 'Un fil, un marteau, un labyrinthe : ces objets viennent d’histoires très anciennes.',
    'jeu-frise': 'Pendant qu’ici on bâtissait, que faisait-on à l’autre bout du monde ?'
  },
  decouvertes: {
    'jeu-lumiere': 'Éteins, allume, bouge la main : ton ombre est ta première expérience.',
    'jeu-circuits': 'Une pile, un fil, une ampoule. Il manque quelque chose : toi.',
    'jeu-3d-volcan': 'Une montagne qui crache du feu, on ne s’approche pas. Sauf ici.',
    'jeu-pomme': 'Une pomme tombe. La Lune, non. Pourquoi ? Viens lâcher des choses.',
    'jeu-atelier-robot': 'Deux moteurs, un capteur, et ton programme : ce robot attend un cerveau.',
    'jeu-son': 'Un son, cela se voit. Viens regarder une règle qui chante.',
    'jeu-foire': 'Mille dés lancés d’un coup, et le hasard devient presque sage.',
    'jeu-decouvertes': 'Comment a-t-on trouvé tout cela ? Refais les gestes des savants.',
    'jeu-terre': 'La Terre coupée en deux, comme une pêche. Regarde le noyau.'
  },
  labo: {
    'jeu-microscope': 'Une goutte d’eau, et tout un zoo dedans. Penche-toi sur le microscope.',
    'jeu-matiere': 'Le bouchon flotte, le caillou coule. Et l’éponge ? Devine, puis essaie.',
    'jeu-chimie': 'Un verre de limonade, et on zoome, on zoome… jusqu’au cœur de l’atome.',
    'jeu-vivant': 'La flamme bouge, le caillou non. Lequel est vivant ? Aucun des deux !',
    'jeu-cristaux': 'Un cristal pousse sans être vivant. Il lui faut du temps, et de la patience.',
    'jeu-experiences': 'Pas besoin de blouse : dix-huit expériences à faire avec ce qu’on a chez soi.',
    'jeu-quantique': 'Tout au fond du labo, les choses deviennent bizarres. Très bizarres.'
  },
  biblio: {
    'jeu-lecture': 'L et A, ça fait LA. Voilà comment on ouvre tous les livres d’ici.',
    'jeu-histoires': 'Douze histoires se sont mélangées sur l’étagère. Remets-les dans l’ordre !',
    'jeu-moulin': 'Les mots sont faits de petits morceaux. Le moulin les a tous mélangés.',
    'jeu-orthographe': 'O, au, eau : trois façons d’écrire le même son. Un écureuil les connaît toutes.',
    'jeu-recits': 'Certains livres ont plus de mille ans, et leurs héros courent encore.',
    'jeu-braille': 'Ce livre n’a pas d’encre, seulement des points. On le lit avec les doigts.',
    'jeu-origines': 'Pourquoi septembre n’est-il pas le septième mois ? Le dictionnaire sourit.',
    'jeu-riviere': 'La même petite pluie, racontée de quatorze façons. Et la tienne ?',
    'jeu-gazette': 'Au rayon des journaux, une pie cherche un reporter qui aime les chiffres.'
  },
  banque: {
    'jeu-monnaie': 'Avant le coffre, il y a la tirelire. Et avant de dépenser, on compte.',
    'jeu-codes': 'Le coffre s’ouvre avec un code. Pas celui-ci. Presque.',
    'jeu-train': 'Des pièces par paquets de dix, comme des wagons : c’est plus vite compté.',
    'jeu-argent': 'Un prêt, des intérêts, une dette : une pie t’explique tout avant de signer.',
    'jeu-chances': 'Gagner au loto, c’est possible. Mais une chèvre a fait le calcul.',
    'jeu-algebre': 'Combien y a-t-il dans la boîte fermée ? La balance le sait.'
  },
  station: {
    'jeu-metro': 'Trois lignes, un plan, et pas de panique : trouve le chemin le plus court.',
    'jeu-train': 'Le petit train part, mais ses wagons sont dans le désordre.',
    'jeu-horloge': 'Le train de 8 heures ne t’attendra pas. Sais-tu lire la grande horloge ?',
    'jeu-aeroport': 'Après le train, l’avion ! Un manchot pilote cherche son copilote.',
    'jeu-engrenages': 'Dans une locomotive, une roue en pousse une autre. Viens voir comment.',
    'jeu-france': 'D’ici, on peut aller à la mer, à la montagne ou au bord d’un fleuve. Regarde la carte de France.'
  },
  poste: {
    'jeu-poste': 'Un pigeon facteur a trop de lettres. Aide-le à les trier !',
    'jeu-ecriture': 'Sur l’enveloppe, l’adresse doit se lire. Le facteur te remercie d’avance.',
    'jeu-pays': 'Des timbres de partout, et deux drapeaux presque pareils. Lequel est lequel ?',
    'jeu-internet': 'Un message fait le tour de la Terre avant que tu dises « timbre ». Par où passe-t-il ?',
    'jeu-codes': 'Autrefois, on envoyait des mots avec des points et des traits. Essaie le morse.',
    'jeu-tournee-traineau': 'Il reste un dernier colis, et le traîneau attend tes ordres.'
  },
  docteur: {
    'jeu-sante': 'Un petit bobo ? D’abord on lave, ensuite on soigne. Mets la blouse !',
    'jeu-3d-corps': 'Le docteur écoute ton cœur de l’extérieur. Toi, va voir à l’intérieur.',
    'jeu-corps': 'Les yeux, les oreilles, le nez : tes cinq sens travaillent sans pause.',
    'jeu-emotions': 'On peut avoir mal sans avoir de bobo. Cela se soigne aussi : on en parle.',
    'jeu-sommeil': '« Et vous dormez bien ? » demande le docteur. Un loir connaît la réponse.'
  },
  planetarium: {
    'jeu-zoom': 'Pars de cette rue et recule : la Terre, la Lune, le Soleil, puis toute la galaxie.',
    'jeu-planetes': 'Le Soleil a huit planètes, et elles se sont mélangées. Prends la fusée !',
    'jeu-3d-fusee': 'Cinq, quatre, trois, deux… Construis d’abord ta fusée, ce serait mieux.',
    'jeu-3d-globe': 'Vue de là-haut, notre maison est ronde et bleue. Fais-la tourner.',
    'jeu-calendrier': 'Un an, c’est un tour de Soleil. Tu en as déjà fait combien ?',
    'jeu-pomme': 'Ce qui fait tomber une pomme retient aussi la Lune. Tu me crois ? Vérifie.',
    'jeu-terre': 'La Terre a quatre milliards et demi d’années. Remonte sa règle du temps.'
  },
  mairie: {
    'jeu-village': 'Tout un village doit choisir. À main levée, ou en secret ? C’est à toi.',
    'jeu-gardiens': 'La ville est un peu grise. Il ne manque que toi pour la rendre verte.',
    'jeu-metiers': 'Une ville a besoin de tout le monde. Qui fait quoi, et avec quel outil ?',
    'jeu-habiter': 'Un jour, il n’y avait rien ici. Pourquoi a-t-on bâti la ville à cet endroit ?',
    'jeu-calendrier': 'Le marché, c’est quel jour ? À la mairie, le calendrier est au mur.',
    'jeu-philo': 'Qu’est-ce qui est juste ? Un hérisson te laisse changer d’avis.'
  },
  ecole: {
    'jeu-lettres': 'Un trait, une boucle, un point : la maîtresse a laissé le tableau pour toi.',
    'jeu-calcul': 'Dans cette classe, c’est un dragon qui mange les calculs. Il a encore faim.',
    'jeu-tables': 'Sept fois huit… Un petit sorcier a une astuce, et une baguette.',
    'jeu-ecriture': 'Un cahier neuf, une page blanche. La première lettre est la plus belle.',
    'jeu-grammaire': 'Un chapeau, une otarie, des jongleurs : au cirque, les mots s’accordent.',
    'jeu-lecture': '« Ou », « on », « an » : quelqu’un a laissé tomber ses syllabes dans la cour.',
    'jeu-3d-sentier': 'La marelle de la cour va très loin : elle saute d’île en île.',
    'jeu-route': 'Le chemin de l’école se fait à pied, les yeux ouverts.',
    'jeu-programme': 'Qu’apprend-on ici, de la petite section au CM2 ? Tout est dans ce cahier.',
    'jeu-notions': 'Une addition toute simple mène très loin. Suis-la sur la carte.',
    'academia': 'Un village, des amis, et des Ombres à consoler en répondant juste. C’est l’école des aventures.'
  },
  cafelangues: {
    'jeu-anglais': '« Hello! » dit la voisine. Monte dans son ballon, tu sauras lui répondre.',
    'jeu-allemand': '« Guten Tag! » Le petit train de la forêt part avec tes premiers mots.',
    'jeu-espagnol': '« ¡Hola! » À la table du fond, c’est la fête. Tu es invité.',
    'jeu-chinois': 'Un panda écrit « montagne », et on dirait une montagne. Prends le pinceau.',
    'jeu-lire-chinois': 'Le panda tient un livre ouvert, sans images. À toi de lire, et de trouver la bonne.',
    'ile-aux-mots': 'Quatre langues sur la même île. Écoute, puis répète tout haut.',
    'jeu-langues': 'Du luxembourgeois, de l’allemand, de l’anglais, du chinois : quatre amis t’attendent.',
    'jeu-origines': '« OK » : tout le monde le dit, et presque personne ne sait d’où il vient.'
  },
  theatre: {
    'jeu-raconter': 'La scène est à toi : une blague, un silence… et la chute !',
    'jeu-emotions': 'Un acteur sait faire la joie, la peur et la colère. Et toi, tu les reconnais ?',
    'jeu-spectacle': 'Le rideau s’ouvre sur Casse-Noisette. Tu peux toucher le décor.',
    'jeu-mythes': 'Des ombres, des couleurs, et huit histoires plus vieilles que ce théâtre.',
    'jeu-scene': '« Viens ici. » Dis-le six fois, de six façons. Voilà, tu es acteur.',
    'jeu-grandes-musiques': 'L’orchestre s’accorde. Lève la main quand tu entends revenir l’air.',
    'jeu-persuasion': 'Le renard au chapeau te fait un tour, puis il t’explique le truc. Méfie-toi quand même.'
  },
  cinema: {
    'jeu-studio': 'Un dessin, puis un autre, puis un autre : tu tournes vite, et ça bouge !',
    'jeu-films': 'Dans ce cinéma, on ne reste pas assis : le film a besoin de toi.',
    'jeu-coulisses': 'Avant le héros, il y a quelqu’un qui a eu une idée. Va le rencontrer.',
    'jeu-scene': 'Une lampe, une caméra, des bruits de bouche : fais ton cinéma.',
    'jeu-chances': 'Trois portes, une voiture, deux chèvres. Tu changes de porte ?'
  },
  atelier: {
    'jeu-dessin': 'Deux ronds, un triangle : voilà déjà un chat. Prends un crayon.',
    'jeu-couleurs': 'Bleu et jaune se sont rencontrés sur la palette. Devine qui est né.',
    'jeu-artistes': 'Ce peintre ne fait que des points. De loin, c’est un tableau.',
    'jeu-pixel': 'Une case, une couleur, et la mosaïque apparaît.',
    'jeu-formes': 'Un rond, un carré, sept morceaux : de quoi faire un chat, un bateau, une fusée.',
    'jeu-flocons': 'Plie, coupe, déplie : la surprise est dans le papier.',
    'jeu-chinois': 'Un pinceau, de l’encre, huit gestes : ici, écrire, c’est dessiner.',
    'jeu-regards': 'Peins une pomme. Maintenant, peins-la autrement.'
  },
  chantier: {
    'jeu-3d-chantier': 'Une pelleteuse, une grue, un trou : il ne manque que l’école. On la construit ?',
    'jeu-3d-cubes': 'L’architecte dessine trois vues, et le maçon devine la maison. À toi !',
    'jeu-briques': 'Pourquoi pose-t-on les briques en décalé ? Essaie de casser le mur.',
    'jeu-ponts': 'Une planche plie, un triangle tient bon. Construis un pont pour le vérifier.',
    'jeu-engrenages': 'Une poulie, un levier, et tu soulèves plus lourd que toi.',
    'jeu-circuits': 'Les murs sont finis, mais il fait noir. Qui branche la lampe ?',
    'jeu-3d-chateau': 'Il y a huit cents ans, un chantier comme celui-ci donnait un château.'
  },
  caserne: {
    'jeu-pompiers': 'L’alarme sonne. On ne court pas, on ne se cache pas : on sort. Apprends les gestes.',
    'jeu-baignade': 'Le drapeau est-il vert, jaune ou rouge ? Une loutre t’apprend à lire la plage.',
    'jeu-metiers': 'Pompier, c’est un métier. Il y en a onze autres à essayer.',
    'jeu-olympiades': 'Courir, grimper, sauter : un pompier s’entraîne tous les jours.',
    'jeu-emotions': 'Même les pompiers ont peur. Ils savent juste quoi faire avec.'
  },
  marche: {
    'jeu-ferme': 'Ces œufs et ce lait étaient à la ferme ce matin. Va dire merci à la poule.',
    'jeu-potager': 'Des tomates en hiver ? Va demander au jardin ce qu’il en pense.',
    'jeu-monnaie': 'Deux salades, trois pommes, et ta tirelire. Ça fait combien ?',
    'jeu-hasard': 'Trie les fruits, compte-les, range-les en colonnes : tu fais des statistiques !',
    'jeu-marche-noel': 'Un chalet, des étoiles en pain d’épices, et des clients pressés. Tu tiens la caisse ?',
    'jeu-foire': 'Approchez, approchez ! Un stand où l’on gagne à tous les coups ? Vérifie d’abord.'
  },
  piscine: {
    'jeu-baignade': 'Avant de plonger, on regarde le drapeau et on prévient un grand.',
    'jeu-3d-ocean': 'Sous la surface, il y a des kilomètres d’eau, et des bêtes très bizarres dedans.',
    'jeu-matiere': 'La planche flotte, le bonnet flotte, la clé du casier… non. Pourquoi ?',
    'jeu-olympiades': 'Une grenouille nage, court et saute. Elle t’attend sur le plongeoir.'
  },
  voyages: {
    'jeu-3d-globe': 'Fais tourner le globe et pose ton doigt. Voilà, tu es arrivé.',
    'jeu-tour-du-monde': 'En décembre, chaque pays a sa fête. Un ballon t’emmène les voir toutes.',
    'jeu-3d-safari': 'Au pays des lions, on ne prend qu’une chose : des photos.',
    'jeu-aeroport': 'Pourquoi un avion si lourd ne tombe-t-il pas ? Un manchot, lui, s’est renseigné.',
    'jeu-france': 'Une carte de France, un sac à dos, et tu pars en exploration.',
    'jeu-pays': 'Deux drapeaux jumeaux, et deux pays très différents. Fais ta valise !',
    'jeu-3d-egypte': 'Le Nil, le sable, et un chantier qui a duré très longtemps.',
    'jeu-3d-parthenon': 'Billet pour Athènes : un temple blanc, qui autrefois avait des couleurs.',
    'jeu-3d-luxembourg': 'Un petit pays, des châteaux, des rochers et un labyrinthe. On y va ?',
    'jeu-3d-tour': 'Trois étages de fer et douze secrets. Billet pour la tour Eiffel !',
    'jeu-3d-notredame': 'À Paris, sur une île, une cathédrale t’attend. 424 marches, prends de l’élan.'
  },
  // ---------- outside: what a picture in the street stands next to
  parc: {
    'jeu-foret': 'Une trace dans la boue, une plume : qui est passé par ici ?',
    'jeu-3d-abeilles': 'Tu l’entends bourdonner ? Suis cette abeille de fleur en fleur.',
    'jeu-meteo': 'Lève la tête : ce nuage va-t-il nous arroser ? Présente la météo !',
    'jeu-tresor': 'Sous un arbre, à dix pas du banc… Une carte au trésor commence toujours comme ça.',
    'jeu-potager': 'Sous cette herbe, il y a de la terre. Et dans la terre, on peut semer.',
    'jeu-microscope': 'Prends une feuille. Dedans, il y a des milliers de petites chambres vertes.',
    'jeu-vivant': 'L’arbre, l’oiseau et toi, vous êtes cousins. De très loin, mais cousins.',
    'jeu-gardiens': 'Un papier par terre, une poubelle à côté : c’est là que tout commence.'
  },
  eau: {
    'jeu-baignade': 'L’eau est belle, mais on ne se baigne pas partout. Une loutre t’apprend les règles.',
    'jeu-3d-ocean': 'Cette rivière finit dans la mer. Prends le sous-marin et va voir au bout.',
    'jeu-meteo': 'Cette eau a déjà été un nuage. Elle le sera encore. Fais-la tourner.',
    'jeu-habiter': 'Presque toutes les vieilles villes sont au bord de l’eau. Bâtis la tienne.',
    'jeu-riviere': 'Une rivière raconte toujours la même chose, jamais de la même façon.',
    'jeu-terre': 'Une goutte peut rester mille ans sous la mer. Suis-la.'
  },
  pont: {
    'jeu-ponts': 'Un pont, c’est lourd, et pourtant il tient. Construis le tien, puis marche dessus.',
    'jeu-3d-luxembourg': 'Une arche de pierre tient sans colle. Monte celle du pont Adolphe.',
    'jeu-formes': 'Des ronds, des triangles, des carrés : tout ce pont est fait de formes.'
  },
  route: {
    'jeu-route': 'Rouge, je m’arrête. Vert, je regarde quand même. La suite est par ici.',
    'jeu-metro': 'Trop de voitures ? Sous tes pieds, une taupe prend le métro.',
    'jeu-robot': 'Avance, tourne, avance : un robot suit tes ordres, comme une voiture sage.',
    'jeu-engrenages': 'Dans chaque voiture, des roues dentées travaillent sans qu’on les voie.'
  },
  histoire: {
    'jeu-histoire': 'Il s’est passé quelque chose ici, il y a longtemps. Monte dans la machine !',
    'jeu-3d-chateau': 'Une ville ancienne avait des murs et des tours. Défends les tiens.',
    'jeu-frise': 'Une date sur un mur. Et ailleurs dans le monde, le même jour ?',
    'jeu-3d-notredame': 'Des gens ont bâti ces vieilles pierres sans machine. Va voir une cathédrale de près.',
    'jeu-origines': 'Les rues, les jours, les mots : tout a une petite histoire. Ouvre la malle.',
    'jeu-3d-parthenon': 'Encore plus vieux que ces murs : un temple grec de presque 2 500 ans.'
  },
  place: {
    'jeu-raconter': 'Tu connais une blague ? La place est pleine de monde. Entraîne-toi d’abord !',
    'jeu-emotions': 'Regarde les visages qui passent. Content, fâché, pressé ? Apprends à les lire.',
    'jeu-defi': 'Un défi par jour, pour de vrai. Celui d’aujourd’hui n’attend que toi.',
    'jeu-philo': 'Cinq routes se croisent, et un hérisson pose une grande question.',
    'jeu-sorties': 'La sortie est déjà commencée : regarde, touche, et garde une photo.',
    'jeu-tresor': 'Le nord est par là. Avec une boussole et une carte, on trouve des trésors.',
    'jeu-lumiere': 'Midi, ton ombre est courte. Le soir, elle est immense. Joue avec elle.',
    'cartes': 'Un tigre, une étoile, un savant : quelle carte vas-tu gagner ?',
    'jeu-gazette': 'Combien de pigeons sur cette place ? Un bon reporter compte avant d’écrire.',
    'jeu-3d-sentier': 'Compter en sautant, c’est plus drôle. D’une île à l’autre, hop !',
    'jeu-enquetes': '« Tout le monde le dit », alors c’est vrai ? Ouvre l’enquête.'
  },
  // ---------- at home, on the desk
  chezmoi: {
    'jeu-frigo': 'Le frigo ronronne dans la cuisine. Qui surveille les dates ? Toi !',
    'jeu-plante': 'Une plante vit peut-être chez toi. Vient-elle de boire, ou attend-elle ?',
    'jeu-maison': 'Mettre la table, préparer son cartable : la maison aussi a ses exploits.',
    'jeu-horloge': 'Le réveil est sur le bureau. Qui commande, lui ou toi ?',
    'jeu-briques': 'Les briques sont sous le lit, comme toujours. Avec trois, on fait déjà une tour.',
    'jeu-experiences': 'Un verre, de l’eau, du sel : ta cuisine est un laboratoire. Demande à un grand.',
    'jeu-defi': 'Ce soir, un défi à faire avec ce que tu as chez toi.',
    'jeu-ensemble': 'Une casserole, une chaise, une famille : c’est un orchestre.',
    'calendriers-avent': 'En décembre, une petite fenêtre par jour. On n’en ouvre qu’une. En principe.',
    'jeu-sommeil': 'Au lit ! Mais d’abord, un pari sur ta nuit, avec un loir.'
  }
};
export const SANS = { 'jeu-ville': 'the city itself: one is already in it' };
export const DEHORS = ['parc', 'eau', 'pont', 'route', 'histoire', 'place'];
