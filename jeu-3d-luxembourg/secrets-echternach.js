/* Echternach : les lois (l'ordre du temps, le rythme, le soleil de midi, les triangles), les cachettes de la souris et les textes. Aucun dessin ici.
 * Ce qui est vrai vient des sources de outils-jeux/sources.md ; ce qui est imaginé le dit (« Et si… ») ; ce que l'on ignore devient une mission. verifier.js refait chaque réponse. */
(function (racine) {
  'use strict';
  var S = { FEUILLES: 136, DANSEURS: 8000, RANG: 5, LARGEUR: 33, NORD: 49.8, PENCHE: 23.4 };
  // les quatre statues : chacune aime une façon d'agir
  S.VERTUS = [['justice', 'La Justice'], ['courage', 'Le Courage'], ['prudence', 'La Prudence'], ['mesure', 'La Mesure']];
  S.SCENES = [
    ['justice', 'Il reste un gâteau pour trois. On le coupe en trois parts pareilles.', 'La Justice sourit : chacun a sa part.'],
    ['courage', 'Tu as cassé un vase. Tu as peur, mais tu le dis quand même.', 'Le Courage applaudit. Avoir peur et le faire quand même, c’est ça !'],
    ['prudence', 'Avant de traverser la rue, tu t’arrêtes et tu regardes partout.', 'La Prudence approuve. Elle ne sort jamais sans ses yeux.'],
    ['mesure', 'Encore un bonbon ? Non merci, trois, c’est assez.', 'La Mesure est ravie. Elle garde le reste pour demain.']];
  // le temps : on descend, et ce que l'on trouve est de plus en plus vieux
  S.TEMPS = [['Aujourd’hui', 'La grande église est debout.'], ['1944', 'La guerre a fait tomber l’église. En dessous, la crypte a tenu.'], ['Vers l’an 700', 'Une toute petite église. C’est la première.']];
  // le rythme : un pied puis l'autre, ni trop vite ni trop tard
  S.VITE = 0.22; S.TARD = 2.6; S.PASDANSE = 8;
  S.saut = function (avant, pied, temps) { return avant === null ? 'bon' : pied === avant ? 'meme' : temps < S.VITE ? 'vite' : temps > S.TARD ? 'tard' : 'bon'; };
  // la hauteur du soleil à midi, en degrés
  S.midi = function (ete) { return 90 - S.NORD + (ete ? 1 : -1) * S.PENCHE; };
  // un polygone, vu depuis un de ses coins
  S.triangles = function (cotes) { return cotes - 2; }; S.angles = function (cotes) { return 180 * S.triangles(cotes); };
  // la lettre d'or : un C, tracé d'un seul geste, dans un carré de 100
  S.LETTRE = (function () { var l = [], i, a; for (i = 0; i <= 16; i++) { a = (-48 - i * 264 / 16) * Math.PI / 180; l.push([54 + 33 * Math.cos(a), 50 + 36 * Math.sin(a)]); } return l; })();
  S.PRES = 13;

  // où se cache la souris (imaginée) : x, z, et ce qu'elle dit ; chaque phrase dit aussi une chose vraie, ou une mission
  S.CACHES = [
    ['marche', -152, 97, 'Echternach est la plus vieille ville du Luxembourg. Et moi, la plus vieille souris de la ville : j’ai deux ans et demi !'],
    ['mur', -190.5, 64.5, 'Autrefois, un mur d’environ 2 000 mètres entourait la ville. J’y connaissais toutes les portes. Surtout celles de trois centimètres.'],
    ['tours', -14, 44, 'Cette église a quatre tours : deux grandes devant, deux plus petites derrière. Les vois-tu toutes les quatre d’ici ?'],
    ['pierre', 58, 52, 'Regarde sur la petite butte : une autre église, avec deux tours. Elle s’appelle Saints-Pierre-et-Paul. Moi, je dis : chacun sa tour !'],
    ['cour', -14, -62, 'Aujourd’hui, cette grande abbaye est une école. Je suis très bonne élève : je dévore tous les cahiers.'],
    ['bassin', -84, -127, 'Combien de pelouses autour de ce rond ? J’ai compté trois fois en courant. J’ai trouvé trois nombres. Et toi ?'],
    ['jardin', -62, -168, 'Ce jardin est dessiné comme un tapis. J’ai voulu me rouler dedans. Il pèse un peu lourd.'],
    ['jeux', 24, -188, 'Il y a vraiment une aire de jeux ici. Mais je ne sais pas tout ce qu’on y trouve. Va voir un jour, et raconte-moi !'],
    ['quai', -70, -266, 'En face, c’est l’Allemagne. J’ai crié « Bonjour ! ». Une souris a répondu « Guten Tag ! ». C’est pareil, avec un autre chapeau.'],
    ['parc', 158, -160, 'Un avion a mesuré les arbres au laser : environ mille autour de nous. Moi, je me cache derrière mille et un.']];

  S.LISTE = [
    { id: 'denzelt', groupe: 'Sur la place du marché', lieu: 'La maison aux arcs', nom: 'Le secret des quatre statues', signe: 'Cette maison a des arcs pointus et des statues. Pourquoi mettre des statues sur une maison ?', bouton: 'Regarder les statues', formule: 'une statue peut dire une idée', sert: 'Ici, un tribunal décidait qui avait raison. Les statues disaient à tous : soyons justes.', vrai: 'Ce soir, raconte un moment de ta journée. Laquelle des quatre statues aurait souri ?', lien: ['../jeu-emotions/', 'Les émotions'],
      niveaux: [
        { q: 'Quatre statues de cette maison sont des idées. Quelle statue sourit ?', aide: 'Lis les quatre noms, puis cherche ce que cette personne fait de bien.',
          histoire: 'La maison s’appelle le Denzelt. Des juges y travaillaient. Ses statues datent de 1898 : la Justice, le Courage, la Prudence et la Mesure, avec la Vierge Marie et le roi Salomon.' },
        { q: 'L’abbé achète cette maison en 1374. Elle brûle en 1444. Combien d’années entre les deux ?', bon: 70, unite: 'années', dessin: 1, formule: 'durée = fin − début', sert: 'Avec deux dates, on sait toujours combien de temps a passé.', vrai: 'Demande à un grand en quelle année il est né. Combien d’années avant toi ?',
          aide: 'De 1374 à 1400 : 26 années. Puis de 1400 à 1444 ?',
          histoire: 'On l’a reconstruite, puis encore changée. Les arcs, eux, plaisent à tout le monde depuis très longtemps. Surtout quand il pleut.' },
        { q: 'Sur la place, la croix de justice est détruite vers 1794. On la refait en 1982. Combien d’années sans croix ?', bon: 188, unite: 'années', dessin: 2, formule: 'durée = fin − début', sert: 'Une chose disparue peut revenir, si quelqu’un a gardé les plans.', vrai: 'Dessine un objet que tu aimes, avec ses mesures. Quelqu’un pourrait-il le refaire ?',
          aide: 'De 1794 à 1800 : 6 années. De 1800 à 1982 : 182 années. Et ensemble ?',
          histoire: 'On l’a refaite d’après des dessins du 18e siècle. Moralité : range bien tes dessins, ils serviront peut-être dans 188 années !' }] },
    { id: 'or', groupe: 'À l’abbaye', lieu: 'L’atelier d’écriture', nom: 'Le secret du livre d’or', signe: 'Il y a mille ans, un livre a été écrit ici… avec de l’or. Et si on entrait pour voir ?', bouton: 'Entrer il y a mille ans', formule: 'avant l’imprimerie, on recopiait tout à la main', sert: 'Ce qui prend du temps se garde longtemps : ce livre a presque mille ans.', vrai: 'Avec un grand, taille une plume ou un petit bâton. Trempe-le dans du thé très fort et écris ton nom, le plus lentement possible.', lien: ['../jeu-ecriture/', 'Écrire des lettres'],
      niveaux: [
        { q: 'Il n’y a pas d’imprimerie. Il faut un livre. Comment fait-on ?', suite: 'Oui ! À la plume, et ici avec de l’encre d’or. Suis les points avec ton doigt.', aide: 'Pars du gros point, et suis les autres sans te presser.', crie: 'La souris crie toute l’histoire sur la place. Demain, tout le monde aura oublié la fin !', photo: 'Une photocopieuse ? Il faudrait une prise. Il y a mille ans, personne n’a de prise.',
          histoire: 'Dans le Livre d’or d’Echternach, tout le texte est écrit à l’encre d’or. Il est aujourd’hui dans un musée à Nuremberg, en Allemagne. L’atelier et sa souris sont imaginés : personne ne sait à quoi il ressemblait.' },
        { q: 'Le Livre d’or a 136 feuilles. On écrit devant et derrière. Combien de pages ?', bon: 272, unite: 'pages', dessin: 1, formule: 'pages = feuilles × 2', sert: 'Un cahier de 48 feuilles a 96 pages : le même calcul.', vrai: 'Prends un livre sans numéros, compte dix feuilles. Combien de pages ?',
          aide: '100 feuilles font 200 pages. Et 36 feuilles ?',
          histoire: 'Chaque page est grande : environ 44 centimètres sur 31. Tourner la page, c’était déjà du sport.' },
        { q: 'Les pages étaient en peau d’animal. Et si une peau, pliée en deux, donnait 2 feuilles ? Combien de peaux pour 136 feuilles ?', bon: 68, unite: 'peaux', dessin: 2, formule: 'plier en deux : une peau, deux feuilles', sert: 'Un livre d’aujourd’hui est fait aussi de grandes feuilles pliées, puis cousues ou collées.', vrai: 'Plie trois feuilles en deux, glisse-les l’une dans l’autre : tu as un livre de 12 pages.',
          aide: '10 peaux donnent 20 feuilles. 60 peaux en donnent 120. Combien en manque-t-il ?',
          histoire: '68 peaux pour un seul livre ! On ne laissait pas traîner un livre pareil sous la confiture.' }] },
    { id: 'eglise', groupe: 'À l’abbaye', lieu: 'La grande église', nom: 'Le secret de la sixième église', signe: 'Cette église a l’air très vieille. Pourtant, tes arrière-grands-parents l’ont peut-être vue toute neuve !', bouton: 'Remonter le temps', formule: 'plus on descend, plus c’est ancien', sert: 'Quand on creuse sous une ville, le plus vieux est souvent tout en bas.', vrai: 'Pose un livre chaque soir sur une pile. Au bout d’une semaine, lequel est le plus ancien ?', lien: ['../jeu-origines/', 'Remonter le temps'],
      niveaux: [
        { q: 'Tire la règle vers le passé. Qu’est-ce qui était déjà là, et qui n’a pas disparu ?', suite: 'Alors, le plus vieux morceau, c’est quoi ?', aide: 'Regarde sous la terre : une petite pièce ne bouge jamais.', choses: [['tours', 'Les tours'], ['rose', 'La fenêtre ronde'], ['crypte', 'La crypte, dessous']], bon2: 'crypte',
          histoire: 'La crypte a plus de mille ans. Le reste a été reconstruit : c’est la sixième église au même endroit. À chaque fois, des gens ont dit : « On recommence. »' },
        { q: 'L’église tombe en 1944. La nouvelle est prête en 1953. Combien d’années pour la remettre debout ?', bon: 9, unite: 'années', dessin: 1, formule: 'durée = fin − début', sert: 'Pour un grand chantier, on compte en années, pas en jours.', vrai: 'Construis une tour en cubes, puis fais-la tomber. Qu’est-ce qui va le plus vite ?',
          aide: 'De 1944 à 1950 : 6 années. De 1950 à 1953 ?',
          histoire: 'Casser prend une seconde. Reconstruire prend neuf ans, et beaucoup de gens. C’est vrai aussi pour les châteaux de sable.' },
        { q: 'La première église date d’environ l’an 700. Combien de siècles jusqu’à l’an 2000 ?', bon: 13, unite: 'siècles', dessin: 2, formule: '1 siècle = 100 années', sert: 'Pour les très longues histoires, on compte en siècles. On s’y perd moins.', vrai: 'Qui est la personne la plus âgée que tu connais ? A-t-elle vécu presque un siècle ?',
          aide: 'De 700 à 1000 : 3 siècles. De 1000 à 2000 ?',
          histoire: '13 siècles, c’est environ 52 générations : des parents, leurs parents, et ainsi de suite. Les premiers cuisinaient sans pommes de terre : il n’y en avait pas encore ici !' }] },
    { id: 'saute', groupe: 'À l’abbaye', lieu: 'La cour de la danse', nom: 'Le secret de la ville qui saute', signe: 'Un mardi par an, des milliers de gens sautillent dans la ville. Et si on essayait ?', bouton: 'Sauter avec les souris', formule: 'un pied, puis l’autre : c’est le rythme', sert: 'Quand on suit le même rythme, on peut bouger à plusieurs sans se cogner.', vrai: 'Mettez-vous à cinq, en vous tenant. Sautez d’un pied sur l’autre, tous ensemble, jusqu’à la porte.', lien: ['../jeu-rythmes/', 'Jouer des rythmes'],
      niveaux: [
        { q: 'Cinq par rangée, en se tenant ! Saute : un pied, puis l’autre.', aide: 'Oh, tout le monde s’emmêle ! Un pied, puis l’autre.', vite: 'Trop vite ! Tes souris ont les pattes en nœud. Recommence plus doucement.', tard: 'La rangée t’attend… On repart, sans s’endormir !',
          histoire: 'La vraie danse a lieu le mardi de la Pentecôte. Environ 8 000 personnes sautent, par rangées de cinq, de l’abbaye jusqu’à l’église. Notre petit air est inventé : le vrai s’écoute là-bas !' },
        { q: '8 000 danseurs, 5 par rangée. Combien de rangées ?', bon: 1600, unite: 'rangées', dessin: 1, formule: 'rangées = danseurs ÷ danseurs par rangée', sert: 'Pour ranger des chaises ou des élèves, on divise de la même façon.', vrai: 'Range vingt objets par rangées de cinq. Combien de rangées ?',
          aide: '1 000 danseurs font 200 rangées. Et 8 fois plus ?',
          histoire: 'Une vieille légende parle d’un violoniste : dès qu’il jouait, tout le monde dansait, même ceux qui ne voulaient pas. C’est une légende… mais fais attention à tes pieds.' },
        { q: 'Et si chaque rangée prenait 2 mètres de rue ? Quelle longueur pour 1 600 rangées ?', bon: 3200, unite: 'm', dessin: 2, formule: 'longueur = nombre de rangées × place d’une rangée', sert: 'Pour une fête dans la rue, on calcule la place avant de fermer la route.', vrai: 'Mesure la place que tu prends pour sauter sur place. Et pour ta classe, l’un derrière l’autre ?',
          aide: '1 000 rangées prennent 2 000 mètres. Et 600 rangées ?',
          histoire: 'Plus de 3 kilomètres de gens qui sautent ! Quand les premiers arrivent, les derniers cherchent encore leur chaussure.' }] },
    { id: 'saisons', groupe: 'Dans les jardins', lieu: 'Le palais des orangers', nom: 'Le secret des grandes fenêtres', signe: 'Un petit palais… pour des arbres ! Pourquoi a-t-il de si grandes fenêtres, et d’un seul côté ?', bouton: 'Aider les orangers', formule: 'du verre vers le soleil, un mur épais vers le froid', sert: 'Beaucoup de maisons se chauffent un peu ainsi : de grandes fenêtres au sud, de petites au nord.', vrai: 'À midi, quand il fait beau, cherche avec un grand la fenêtre où le soleil entre. C’est ton côté sud.', lien: ['../jeu-lumiere/', 'Jouer avec la lumière'],
      niveaux: [
        { q: 'L’hiver arrive. Les orangers ont froid et veulent du soleil. De quel côté mettre les grandes fenêtres ?', aide: 'Au milieu de la journée, où est le soleil ? Ici, il est au sud.', nord: 'Brrr ! Au nord, le soleil n’entre pas. Un oranger demande une écharpe.', partout: 'Beaucoup de lumière, oui. Mais le froid entre aussi de tous les côtés ! Garde un mur épais.',
          histoire: 'L’Orangerie date de 1736. Ses grandes fenêtres regardent le sud. Sur le mur, quatre statues : le printemps, l’été, l’automne et l’hiver. L’hiver, lui, aurait bien voulu entrer.' },
        { q: 'Ici, 5 grandes ouvertures, et une statue entre deux ouvertures : 4 statues. Et si le palais avait 9 ouvertures ?', bon: 8, unite: 'statues', dessin: 1, formule: 'espaces = ouvertures − 1', sert: 'Des arbres, des piquets, des doigts : entre eux, il y a toujours un espace de moins.', vrai: 'Écarte les doigts d’une main. Combien de doigts ? Combien d’espaces entre eux ?',
          aide: 'Entre 2 ouvertures, 1 statue. Entre 3 ouvertures, 2 statues. Continue.',
          histoire: '8 statues, et seulement 4 saisons. Il faudrait en inventer : la saison des crêpes, la saison des siestes…' },
        { q: 'À midi, le soleil monte ici jusqu’à 64 degrés en été, et 17 degrés en hiver. Combien de degrés de différence ?', bon: 47, unite: '°', dessin: 2, formule: 'soleil d’été − soleil d’hiver = 2 × l’inclinaison de la Terre', sert: 'En hiver, le soleil bas entre loin dans la pièce. C’est juste quand les orangers en ont besoin.', vrai: 'Marque au sol l’ombre d’un piquet à midi, aujourd’hui. Refais-le dans un mois. Qui a bougé ?',
          aide: 'De 17 à 20 : 3 degrés. De 20 à 64 ?',
          histoire: 'La Terre tourne en penchant un peu la tête, d’environ 23 degrés et demi. Sans cela, pas de saisons, et le sculpteur n’aurait eu qu’une statue à faire.' }] },
    { id: 'pavillon', groupe: 'Dans les jardins', lieu: 'Le pavillon du parc', nom: 'Le secret du pavillon', signe: 'Ce petit pavillon a une forme bizarre. D’en bas, on n’est jamais sûr…', bouton: 'Monter pour compter', formule: 'pour compter les côtés, on regarde d’en haut', sert: 'Un architecte dessine toujours sa maison vue de tout en haut : c’est le plan.', vrai: 'Fais le tour d’une petite maison, d’un kiosque ou d’un abri en comptant les coins.',
      niveaux: [
        { q: 'D’en bas, on croit voir un carré. Monte ! Combien de côtés a ce pavillon ?', suite: 'Combien de côtés comptes-tu ?', bon: 5, choix: [4, 5, 6], unite: 'côtés', aide: 'Pars d’un coin du toit, et suis le bord avec ton doigt, jusqu’à revenir au départ.',
          histoire: 'Cinq côtés, et tous de travers : un pentagone irrégulier ! On l’a construit vers 1765. La souris en a fait le tour douze fois : elle ne sait plus par où elle est arrivée.' },
        { q: 'Depuis un coin du pentagone, trace des traits vers les autres coins. En combien de triangles est-il coupé ?', bon: 3, unite: 'triangles', dessin: 1, formule: 'triangles = côtés − 2', sert: 'Toute forme à bords droits se découpe en triangles. Les images 3D sont faites ainsi.', vrai: 'Dessine une forme à 6 côtés et découpe-la en triangles, depuis un seul coin. Combien ?',
          aide: 'Les deux coins voisins sont déjà reliés. Il ne reste que deux traits à tracer.',
          histoire: 'Toute la ville que tu vois ici est faite de triangles. Des dizaines de milliers ! Même les pattes de la souris.' },
        { q: 'Les trois angles d’un triangle font ensemble 180 degrés. Et les cinq angles du pavillon ?', bon: 540, unite: '°', dessin: 2, formule: 'somme des angles = 180 × (côtés − 2)', sert: 'Avec cela, un charpentier vérifie qu’un toit se fermera bien.', vrai: 'Découpe un triangle en papier, déchire ses trois coins et pose-les côte à côte. Que vois-tu ?',
          aide: 'Le pentagone contient 3 triangles. 180 + 180 = 360. Encore une fois ?',
          histoire: 'Un pentagone tout tordu ou tout régulier : toujours 540 degrés. On peut le pousser, le tirer, il ne change pas d’avis.' }] },
    { id: 'riviere', groupe: 'Au bord de l’eau', lieu: 'Le canard de la frontière', nom: 'Le secret du canard', signe: 'De l’autre côté de l’eau, c’est l’Allemagne. Et ce canard, au milieu ?', bouton: 'Demander au canard', formule: 'ici, la rivière est aux deux pays, d’un bord à l’autre', sert: 'Une frontière n’est pas toujours un trait. Partager, c’est aussi une façon de décider.', vrai: 'Sur une carte, cherche avec un grand une frontière qui suit une rivière.', lien: ['../jeu-sorties/', 'Préparer une sortie'],
      niveaux: [
        { q: 'Dans quel pays nage ce canard ?', aide: 'Et si la rivière n’était pas coupée en deux ?', un: 'Il nage un peu plus loin… et toujours la même eau. Il n’y a pas de trait au milieu !',
          histoire: 'La rivière s’appelle la Sûre. Toute son eau est au Luxembourg ET à l’Allemagne, ensemble. Ce canard est dans deux pays à la fois. Il fait coin-coin dans les deux langues.' },
        { q: 'Les pays ont décidé de partager la rivière en 1816. Quel anniversaire en 2016 ?', bon: 200, unite: 'années', dessin: 1, formule: 'durée = fin − début', sert: 'Un accord bien fait sert encore, longtemps après ceux qui l’ont signé.', vrai: 'Avec quelqu’un, écris une règle de partage pour un jouet. Tient-elle toute une semaine ?',
          aide: 'De 1816 à 1916 : 100 années. Et encore jusqu’à 2016 ?',
          histoire: 'Depuis 200 années, les poissons ont deux pays. Aucun n’a demandé de passeport.' },
        { q: 'Ici, la rivière fait environ 33 mètres de large. Et si le canard avançait de 3 mètres en 10 secondes ? Combien de secondes pour traverser ?', bon: 110, unite: 's', dessin: 2, formule: 'temps = nombre de morceaux × temps d’un morceau', sert: 'Pour savoir quand on arrive, on coupe le chemin en morceaux pareils.', vrai: 'Compte tes pas pendant 10 secondes. Combien de temps pour aller au bout de la rue, avec un grand ?',
          aide: 'Combien de fois 3 mètres dans 33 mètres ? Chaque fois, 10 secondes.',
          histoire: 'Moins de deux minutes pour changer de rive, sans jamais changer d’eau. Le canard hausse les ailes : l’herbe a le même goût.' }] }];
  if (typeof module === 'object' && module.exports) module.exports = S; else racine.Secrets = S;
})(this);
