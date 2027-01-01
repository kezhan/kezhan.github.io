/* La carte de l'univers : un seul monde, Académia, et la place de chaque jeu dans ce monde. C'est le seul fichier à changer quand un jeu arrive ou déménage.
 *
 * L'histoire tient en trois phrases. Les Ombres ont soufflé les étincelles du savoir et les ont cachées dans tous les lieux du monde. Le héros (le joueur choisi par l'enfant)
 * entre dans chaque lieu avec ses compagnons ; ce qu'il y apprend rallume les étincelles. Un jeu n'a donc pas besoin d'être refait : le héros y entre par un passage et en ressort au même endroit.
 *
 * REGIONS : id = celle d'Académia (academia/js/compagnons.js), ou un lieu de plus (id seul) ; guide = le personnage qui ouvre les passages.
 * LIEUX : dossier du jeu : [région, ce que dit le guide avant d'entrer]. Les titres et les images restent dans ile-des-jeux/jeux.js : rien n'est écrit deux fois.
 * node univers/verifier.js contrôle que chaque jeu a une place, et une seule. */
var UNIVERS = {
  regions: {
    dojo: { nom: 'Dojo des Nombres', guide: 'sage' }, jardin: { nom: 'Jardin des Éclats', guide: 'jardiniere' }, observatoire: { nom: 'Observatoire', guide: 'forestier' },
    albion: { nom: 'Port d’Albion', guide: 'marin' }, germania: { nom: 'Montagne de Germania', guide: 'meunier' }, duche: { nom: 'Vallée du Grand-Duché', guide: 'gardienne' },
    ecole: { nom: 'École des Mots', guide: 'maitresse' }, kiosque: { nom: 'Kiosque à musique', guide: 'musicien' }, bourg: { nom: 'Bourg des Métiers', guide: 'boulangere' },
    portail: { nom: 'Porte des Mondes', guide: 'passeur' }, atelier: { nom: 'Atelier des Inventions', guide: 'cheffe' }, place: { nom: 'Place des Fêtes', guide: 'marchand' }
  },
  lieux: {
    'jeu-ville': ['portail', 'Une vraie ville et des habitants très bavards. On part par où ?'],
    'jeu-quantique': ['observatoire', 'Au café du chat, on parie avant de regarder. Et parfois, regarder change tout !'],
    'jeu-argent': ['dojo', 'La pie adore ce qui brille. Sauras-tu garder tes pièces ?'],
    'jeu-chances': ['dojo', 'Trois portes, une chèvre… Tu gardes ta porte, ou tu changes ?'],
    'jeu-persuasion': ['place', 'Le renard annonce ses tours avant de les faire. Même prévenu, tu vas voir !'],
    'jeu-saveurs': ['bourg', 'Huit bras, une cuisine, et une question : pourquoi ça cuit ?'],
    'jeu-sommeil': ['bourg', 'Chut, l’hôtel est plein ! Que fait ta tête pendant que tu dors ?'],
    'jeu-gazette': ['observatoire', 'Un nombre, ça se récolte ! Prends ton carnet, on part en reportage.'],
    'jeu-foire': ['dojo', 'Mille lancers d’un coup ? Parie d’abord, on regarde après !'],
    'jeu-enquetes': ['jardin', 'Vrai ou faux ? Une détective ne devine pas : elle prouve !'],
    'jeu-defi': ['atelier', 'Un défi neuf chaque matin, à faire pour de vrai. On essaie ?'],
    'jeu-baignade': ['place', 'Plouf ? Pas si vite ! Montre-moi d’abord ta main de l’eau.'],
    'jeu-briques': ['atelier', 'Deux briques, combien de façons de les accrocher ? Dis un nombre, et viens voir.'],
    'jeu-pays': ['portail', 'Deux drapeaux presque pareils… Un hasard ? Franchis le portail, on enquête !'],
    'jeu-habiter': ['portail', 'De là-haut, je vois tout le pays. Où poserais-tu ton village ?'],
    'jeu-village': ['place', 'Un village, neuf habitants, neuf avis. Et toi, comment décides-tu ?'],
    'jeu-philo': ['jardin', 'Une question peut ouvrir cinq chemins. Lequel prends-tu ?'],
    'jeu-algebre': ['dojo', 'Que cache cette boîte ? La balance le sait. Viens la faire parler !'],
    'jeu-calcul': ['dojo', 'Une Ombre a mélangé tous les calculs. Aide-moi à les remettre en ordre !'], 'jeu-tables': ['dojo', 'Les tables ont perdu leurs étincelles. Viens les rallumer !'],
    'jeu-3d-sentier': ['dojo', 'Ce sentier ne s’ouvre qu’à ceux qui comptent. On y va ?'], 'jeu-fractions': ['dojo', 'Des parts toutes pareilles, voilà le secret. Viens voir !'],
    'jeu-monnaie': ['dojo', 'Pour bien acheter, il faut bien compter. Prends ta bourse !'], 'jeu-mesures': ['dojo', 'Plus grand ou plus petit ? Mesurons ensemble !'],
    'jeu-notions': ['dojo', 'Une seule idée peut mener très loin. Suis le chemin !'],
    'jeu-programme': ['dojo', 'Ce cahier contient toutes les leçons. Ouvre-le, une ligne à la fois !'],
    'jeu-hasard': ['dojo', 'La chance a ses secrets. Tentons de les comprendre !'], 'jeu-horloge': ['dojo', 'Une Ombre a déréglé les horloges. Vite, à l’heure !'],
    'jeu-logique': ['jardin', 'Tout ici suit une règle cachée. Trouve-la !'], 'jeu-formes': ['jardin', 'Les fleurs de ce jardin ont des formes étonnantes. Regarde bien !'],
    'jeu-pixel': ['jardin', 'Case après case, un dessin va pousser.'], 'jeu-3d-cubes': ['jardin', 'Empile les cubes, et vois ce qui apparaît !'], 'jeu-ludotheque': ['jardin', 'Un peu de réflexion, et la partie est gagnée !'],
    'jeu-echecs': ['jardin', 'Le damier attend son champion.'], 'jeu-tresor': ['jardin', 'Une carte, un trésor : suis les indices !'], 'jeu-couleurs': ['jardin', 'L’Ombre a volé les couleurs. Rends-les au jardin !'],
    'jeu-zoom': ['observatoire', 'Recule encore, et encore : jusqu’à la galaxie !'], 'jeu-planetes': ['observatoire', 'Regarde là-haut : les planètes nous attendent !'], 'jeu-3d-fusee': ['observatoire', 'La fusée est prête. Il ne manque que toi !'], 'jeu-meteo': ['observatoire', 'Quel temps fera-t-il ? À toi de le deviner !'],
    'jeu-decouvertes': ['observatoire', 'Comment l’a-t-on trouvé ? Parie d’abord, puis refais-le toi-même !'], 'jeu-experiences': ['observatoire', 'Et si on essayait en vrai ? Devine d’abord !'], 'jeu-terre': ['observatoire', 'Pousse une montagne, avance d’un million d’années : à toi la Terre !'],
    'jeu-pomme': ['observatoire', 'Pourquoi la pomme tombe-t-elle ? Parie, puis lâche-la !'],
    'jeu-matiere': ['observatoire', 'Glace, eau, vapeur : la matière se transforme !'], 'jeu-cristaux': ['observatoire', 'Un germe, du sel, de la patience : fais pousser un cristal !'], 'jeu-lumiere': ['observatoire', 'Guide la lumière, elle chasse les Ombres !'], 'jeu-microscope': ['observatoire', 'Il y a tout un monde dans une goutte d’eau. Regarde !'], 'jeu-vivant': ['observatoire', 'De la Terre à l’ADN : tire, et plonge dans le vivant !'], 'jeu-chimie': ['observatoire', 'Du verre de limonade au noyau : de quoi tout est-il fait ?'],
    'jeu-corps': ['observatoire', 'Et si on visitait le corps humain ?'], 'jeu-3d-corps': ['observatoire', 'On va devenir tout petits, et voyager dans le corps !'], 'jeu-sante': ['observatoire', 'Un héros prend soin de lui. Montre-moi !'],
    'jeu-foret': ['observatoire', 'La forêt est pleine de secrets. Suis-moi sans bruit !'], 'jeu-gardiens': ['observatoire', 'La nature a besoin de gardiens. Tu viens ?'], 'jeu-frigo': ['bourg', 'Qu’est-ce qu’on mange ce soir ? Regardons ce qui attend dans le frigo.'], 'jeu-plante': ['observatoire', 'Une plante t’attend. A-t-elle soif, ou pas ?'], 'jeu-potager': ['observatoire', 'Une graine, de l’eau, du soleil : au travail !'],
    'jeu-3d-abeilles': ['observatoire', 'Les abeilles cherchent de l’aide à la ruche.'], 'jeu-anglais': ['albion', 'Au port d’Albion, on dit « Hello » !'], 'jeu-espagnol': ['albion', 'Ce bateau part vers l’Espagne. Monte à bord !'],
    'jeu-langues': ['duche', 'Moien ! Quatre langues, quatre amis : par laquelle commences-tu ?'],
    'jeu-allemand': ['germania', 'Dans la montagne, on dit « Guten Tag » !'], 'jeu-moulin': ['germania', 'Mon moulin tourne avec les mots. Aide-moi !'], 'jeu-tour-du-monde': ['portail', 'Le grand voyage commence ici. Prends ton passeport !'],
    'jeu-chinois': ['portail', 'Ce passage mène en Chine. Nǐ hǎo !'], 'jeu-lire-chinois': ['portail', 'Un livre est ouvert, tout en chinois. Tu lis avec moi ?'], 'jeu-france': ['portail', 'La France entière à visiter. En route !'], 'jeu-3d-globe': ['portail', 'Fais tourner le monde, et choisis où aller !'],
    'jeu-frise': ['portail', 'Tire le fil : le monde entier se déroule !'],
    'jeu-histoire': ['portail', 'Ce passage remonte le temps. N’aie pas peur !'], 'jeu-mythes': ['portail', 'Le rideau se lève : viens jouer les histoires du monde !'], 'jeu-musee': ['portail', 'Soixante œuvres ont perdu leurs couleurs. Tu les réveilles ?'], 'jeu-3d-egypte': ['portail', 'Sable chaud et pyramides de l’autre côté !'], 'jeu-3d-luxembourg': ['portail', 'Un grand pont, des pierres sans colle… Tu viens voir ?'], 'jeu-3d-notredame': ['portail', 'Une église à pattes d’araignée ! Viens compter ses rois.'], 'jeu-3d-parthenon': ['portail', 'Un temple tout droit… sauf que rien n’y est droit !'], 'jeu-3d-tour': ['portail', 'Une tour de fer, un bâton tout seul… Pourquoi ?'], 'jeu-3d-chateau': ['portail', 'Un château t’attend, avec ses chevaliers.'],
    'jeu-3d-dinos': ['portail', 'Attention où tu marches : il y a des dinosaures !'], 'jeu-3d-ocean': ['portail', 'Retiens ton souffle, on plonge !'], 'jeu-3d-safari': ['portail', 'Les animaux de la savane sont tout près.'],
    'jeu-3d-volcan': ['portail', 'Ça gronde ! Viens voir le volcan.'], 'jeu-lecture': ['ecole', 'Les mots se sont échappés des livres. Attrape-les !'], 'jeu-lettres': ['ecole', 'Chaque lettre a sa voix. Écoute !'],
    'jeu-ecriture': ['ecole', 'Prends ta plume, et suis le trait.'], 'jeu-orthographe': ['ecole', 'Une Ombre a changé des lettres. Corrige-les !'], 'jeu-grammaire': ['ecole', 'Les phrases sont en morceaux. Recollons-les !'],
    'jeu-histoires': ['ecole', 'Installe-toi, je te raconte une histoire.'], 'jeu-recits': ['ecole', 'Huit livres sont ouverts. Dans lequel sautes-tu ?'], 'jeu-raconter': ['ecole', 'Tu connais la blague de l’escargot ? Viens l’apprendre !'], 'jeu-braille': ['ecole', 'Ferme les yeux, tends le doigt : six points vont te parler.'], 'jeu-origines': ['ecole', 'Margot la pie a rempli sa malle de petites histoires. Tu l’ouvres ?'], 'jeu-riviere': ['ecole', 'Il pleut sur la ville… Monte dans le bateau, on va le raconter !'], 'ile-aux-mots': ['ecole', 'Une île entière faite de mots : tu veux voir ?'], 'jeu-emotions': ['ecole', 'Et toi, comment te sens-tu aujourd’hui ?'],
    'partitions': ['kiosque', 'Le piano est accordé. À toi de jouer !'], 'jeu-orchestre': ['kiosque', 'L’orchestre attend son chef.'], 'jeu-ensemble': ['kiosque', 'Il manque quelqu’un dans l’orchestre… Prends une place, on t’attend !'], 'jeu-rythmes': ['kiosque', 'Tape dans tes mains, le carnaval commence !'], 'jeu-danse': ['kiosque', 'Cinq, six, sept, huit… Entre dans la danse !'], 'jeu-spectacle': ['kiosque', 'Le rideau se lève : raconte-moi ce que tu as vu !'], 'jeu-son': ['kiosque', 'Chut… Tu entends la règle qui vibre ? Viens la voir !'], 'jeu-notes': ['kiosque', 'Mila écoute ta bouteille : est-ce un do ? Viens souffler !'], 'jeu-grandes-musiques': ['kiosque', 'Dix musiques sont ouvertes. Chut… dans laquelle entres-tu ?'], 'jeu-carnet-musique': ['kiosque', 'Cinq minutes de musique ? Je bats la mesure !'], 'jeu-instruments': ['kiosque', 'Xylophone, batterie, flûte, ukulélé ou guitare ? Choisis, et joue !'],
    'jeu-solfege': ['kiosque', 'Les notes sont des petites échelles de sons.'], 'jeu-melodies': ['kiosque', 'Une chanson se cache ici. Retrouve-la !'], 'jeu-ferme': ['bourg', 'La fermière a besoin d’un coup de main.'],
    'jeu-cuisine': ['bourg', 'Lave-toi les mains, on cuisine !'], 'jeu-patisserie': ['bourg', 'Mes gâteaux n’attendent plus que toi.'], 'jeu-metiers': ['bourg', 'Ici, chacun a son métier. Et toi, lequel ?'],
    'jeu-pompiers': ['bourg', 'La sirène sonne à la caserne. Vite !'], 'jeu-poste': ['bourg', 'Du courrier à livrer dans tout le village !'], 'jeu-maison': ['bourg', 'Une maison, ça se range et ça se soigne.'],
    'jeu-route': ['bourg', 'Avant de traverser, on regarde bien !'], 'jeu-metro': ['bourg', 'Le prochain métro part dans une minute.'], 'jeu-train': ['bourg', 'En voiture ! Le petit train va partir.'],
    'jeu-aeroport': ['bourg', 'Ton avion est annoncé. Bon voyage !'], 'jeu-robot': ['atelier', 'Ce robot ne fait que ce qu’on lui dit. Parle-lui bien !'], 'jeu-atelier-robot': ['atelier', 'Deux roues, deux moteurs, et c’est toi qui écris le code. On le monte ?'], 'jeu-codes': ['atelier', 'Un message secret est arrivé. Tu le lis ?'],
    'jeu-internet': ['atelier', 'Suis le message, de machine en machine.'], 'jeu-circuits': ['atelier', 'Branche les fils, et que la lumière soit !'], 'jeu-engrenages': ['atelier', 'Une roue en fait tourner une autre. Essaie !'],
    'jeu-ponts': ['atelier', 'Il faut un pont solide pour passer.'], 'jeu-3d-chantier': ['atelier', 'Mets ton casque, le chantier commence !'], 'jeu-dessin': ['atelier', 'Une feuille blanche, et tout est possible.'],
    'jeu-films': ['atelier', 'Silence, ça commence ! Dans ce cinéma, c’est toi qui fais bouger l’image.'], 'jeu-scene': ['kiosque', 'Trois coups, le rideau se lève… et c’est toi qui joues !'], 'jeu-grandes-oeuvres': ['atelier', 'Ne reste pas devant le tableau : entre dedans, une loupe à la main !'], 'jeu-regards': ['atelier', 'Une pomme, c’est toujours une pomme ? Viens la voir de douze façons !'], 'jeu-artistes': ['atelier', 'Un grand peintre a laissé son atelier ouvert.'], 'jeu-studio': ['atelier', 'Silence, on tourne ! Fais ton film.'], 'jeu-coulisses': ['place', 'Un livre, un jeu que tu aimes ? Viens voir ce qu’il y a derrière !'], 'jeu-sorties': ['place', 'On sort ! Grimpe, règle un carrefour, essaie un métier… puis fais-le en vrai !'], 'jeu-sports': ['place', 'Judo, capoeira, patinage : essaie les sports du monde entier !'], 'jeu-karate': ['place', 'On salue, on respire, et on apprend un geste à la fois. Entre dans le dojo !'], 'jeu-olympiades': ['place', 'Les jeux sont ouverts : à vos marques !'],
    'jeu-calendrier': ['place', 'Les jours et les mois défilent. Tu les connais ?'], 'jeu-marche-noel': ['place', 'Ça sent bon la cannelle au marché !'], 'jeu-tournee-traineau': ['place', 'Le traîneau est chargé. En route !'],
    'jeu-flocons': ['place', 'Chaque flocon est unique. Dessine le tien !'], 'calendriers-avent': ['place', 'Une petite porte par jour, pas plus !'], 'cartes': ['place', 'Montre-moi ta collection de cartes !']
  }
};
if (typeof module === 'object') module.exports = UNIVERS;
