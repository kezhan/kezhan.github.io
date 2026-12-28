/* Les pages pour les parents (jeux/parents/) : par âge et par matière. Écrites ici, fabriquées par « node outils-jeux/trouver.js --ecrire ».
 *   age    : une page d'âge. Chaque jeu y montre sa fiche de pertinence (pourquoi, avec qui à cet âge, ce que fait le parent).
 *   matiere: une page de matière, en étapes. Chaque jeu y montre ce qu'il fait travailler et sa ligne officielle (joueurs/liens.js).
 * Un jeu est au plus sur une page d'âge et sur une page de matière : pas de page qui en répète une autre. Peu de pages, et utiles. */
module.exports = [
  { id: 'maternelle', age: 4, court: 'Maternelle', sous: '3 à 5 ans', couleur: '#b5461a', fond: '#fff0df', titre: 'Jeux éducatifs pour la maternelle, 3 à 5 ans', h1: 'Jeux pour la maternelle',
    desc: 'Quatorze jeux gratuits pour les 3 à 5 ans : formes, couleurs, premiers sons, animaux, gestes d’écriture. Pour chacun, ce que l’enfant apprend et avec qui jouer.',
    une: 'jeu-ferme',
    intro: ['À cet âge, on apprend avec les mains, les oreilles et quelqu’un à côté. Ces jeux n’ont presque rien à lire : une voix dit la consigne, une image montre quoi faire, et l’enfant touche.', 'Un jeu suffit pour une fois. Quand l’enfant décroche, on s’arrête, et on refait la même chose avec de vrais objets : c’est là que l’idée reste.'],
    parties: [
      { h2: 'Toucher, ranger, comparer', dit: 'Avant les chiffres, il y a les formes, les tailles et l’ordre des choses.', jeux: ['jeu-formes', 'jeu-ponts', 'jeu-engrenages'] },
      { h2: 'Écouter les mots, préparer l’écriture', dit: 'Entendre une syllabe et tenir un trait dans le bon sens : les deux gestes qui préparent le CP.', jeux: ['jeu-lettres', 'jeu-moulin', 'jeu-histoires'] },
      { h2: 'Découvrir le monde autour de soi', dit: 'Les animaux, le temps qu’il fait, son propre corps : ce que l’enfant voit chaque jour.', jeux: ['jeu-ferme', 'jeu-meteo', 'jeu-corps'] },
      { h2: 'Créer et écouter', dit: 'Mélanger, tracer, refaire une petite suite de notes : il n’y a rien à réussir du premier coup.', jeux: ['jeu-couleurs', 'jeu-dessin', 'jeu-orchestre'] },
      { h2: 'Avec vous', dit: 'Ces deux-là ne se jouent pas seul, et c’est tout leur intérêt.', jeux: ['jeu-sante', 'jeu-experiences'] }
    ],
    conseils: ['Laissez l’enfant toucher et se tromper avant d’expliquer : dans ces jeux, l’erreur ne casse rien.', 'Le son compte. Vérifiez qu’il est allumé avant de commencer : les consignes sont dites.', 'Après « La ferme », regardez ensemble d’où viennent trois aliments du repas. Après « Le labo des couleurs », sortez deux tubes de peinture.'] },

  { id: 'cp-ce1', age: 7, court: 'CP et CE1', sous: '6 et 7 ans', couleur: '#1f5fa8', fond: '#e4f0fd', titre: 'Jeux éducatifs CP et CE1, 6 et 7 ans', h1: 'Jeux pour le CP et le CE1',
    desc: 'Lire, écrire, calculer, lire l’heure, traverser la rue : douze jeux gratuits pour les 6 et 7 ans, avec ce que chacun apporte et la place du parent.',
    une: 'jeu-monnaie',
    intro: ['Au CP et au CE1, l’enfant apprend à lire, à écrire en attaché et à compter dans sa tête. Cela demande de répéter, et répéter lasse : un jeu aide à revenir dix minutes, un autre jour.', 'Dans la plupart, le niveau suit l’enfant : les questions montent quand il réussit, et une aide arrive quand il se trompe.'],
    parties: [
      { h2: 'Lire et écrire', dit: 'Un peu chaque jour vaut mieux qu’une longue séance. À continuer avec un vrai crayon et un vrai livre.', jeux: ['jeu-lecture', 'jeu-ecriture', 'jeu-orthographe'] },
      { h2: 'Compter, payer, lire l’heure', dit: 'Le nombre sert tout de suite : à la boulangerie, devant l’horloge.', jeux: ['jeu-calcul', 'jeu-monnaie', 'jeu-horloge'] },
      { h2: 'Comprendre comment ça marche', dit: 'Prévoir, essayer, regarder ce qui se passe, recommencer.', jeux: ['jeu-robot', 'jeu-lumiere', 'jeu-planetes'] },
      { h2: 'Grandir avec les autres', dit: 'Se préparer, dire ce que l’on ressent, faire attention dans la rue.', jeux: ['jeu-maison', 'jeu-emotions', 'jeu-route'] }
    ],
    conseils: ['Demandez à l’enfant de vous apprendre ce qu’il vient de faire. S’il sait l’expliquer, il l’a compris.', 'Payez une petite course avec des pièces, et laissez-le vérifier ce que l’on vous rend.', 'S’il lit encore mal, lisez la consigne à sa place : on ne travaille pas deux choses difficiles à la fois.'] },

  { id: 'ce2-cm2', age: 9, court: 'Du CE2 au CM2', sous: '8 à 10 ans', couleur: '#1c7a5a', fond: '#dff5ea', titre: 'Jeux éducatifs CE2, CM1, CM2, 8 à 10 ans', h1: 'Jeux du CE2 au CM2',
    desc: 'Tables, fractions, grammaire, carte de France, premier programme : treize jeux gratuits pour les 8 à 10 ans qui aiment comprendre pourquoi.',
    une: 'jeu-fractions',
    intro: ['À cet âge, un enfant peut suivre une idée un peu longue, et il aime savoir pourquoi une règle marche. Ces jeux montrent la raison avant la règle : un rectangle de cases avant la table de 7, une pizza coupée avant la fraction.', 'La plupart se jouent seul. Une question de vous à la fin (« comment tu as trouvé ? ») vaut un exercice de plus.'],
    parties: [
      { h2: 'Les maths qui demandent du temps', dit: 'Tables, fractions, mesures : trois endroits où l’on se perd souvent, et où l’image aide.', jeux: ['jeu-tables', 'jeu-fractions', 'jeu-mesures'] },
      { h2: 'Le français et l’école', dit: 'Par petites doses, à côté du cahier de la classe.', jeux: ['jeu-grammaire', 'jeu-programme'] },
      { h2: 'La France, le monde, le temps', dit: 'Savoir où l’on est, et ce qui s’est passé avant nous.', jeux: ['jeu-france', 'jeu-histoire', 'jeu-3d-tour'] },
      { h2: 'Réfléchir et construire', dit: 'Prévoir plusieurs coups, écrire un programme, trouver l’erreur.', jeux: ['jeu-atelier-robot', 'jeu-echecs', 'jeu-logique'] },
      { h2: 'Voir l’invisible', dit: 'Dans le corps, et au fond de l’océan.', jeux: ['jeu-3d-corps', 'jeu-3d-ocean'] }
    ],
    conseils: ['Pour les tables, cherchez ensemble le chemin court : 9 × 8, c’est 10 × 8, moins 8. Une astuce comprise se retient mieux.', 'Doublez une vraie recette : les mesures et les multiplications y sont déjà.', 'Un jeu trop facile se règle : dans beaucoup d’entre eux, un bouton mène à des missions plus difficiles.'] },

  { id: 'college', age: 12, court: 'Collège', sous: '11 ans et plus', couleur: '#6a3fb0', fond: '#eee6fb', titre: 'Jeux et expériences pour le collège, 11 ans et plus', h1: 'Jeux pour le collège',
    desc: 'Équations, statistiques, atomes, séismes, ADN, grandes questions : dix expériences gratuites à manipuler, pour comprendre avant d’apprendre le cours.',
    une: 'jeu-chimie',
    intro: ['Ici, on parie, on essaie, puis on comprend. Une balance penche vraiment, un dé roule mille fois, deux plaques se poussent : la formule arrive après, quand elle a quelque chose à raconter.', 'Ces jeux ne remplacent pas le cours. Ils donnent une image à laquelle l’accrocher, et ils conviennent aussi à un plus jeune, curieux et accompagné.'],
    parties: [
      { h2: 'Les maths, par le geste', dit: 'La lettre x et la médiane, avant les exercices.', jeux: ['jeu-algebre', 'jeu-foire', 'jeu-enquetes'] },
      { h2: 'Physique-chimie et SVT', dit: 'Quatre laboratoires où l’on change une seule chose à la fois.', jeux: ['jeu-chimie', 'jeu-vivant', 'jeu-terre', 'jeu-pomme'] },
      { h2: 'Lire, penser, douter', dit: 'Des textes et des questions qui n’ont pas une seule réponse.', jeux: ['jeu-riviere', 'jeu-philo', 'jeu-decouvertes'] }
    ],
    conseils: ['Demandez un pari avant l’essai : on retient mieux ce qui nous a surpris.', 'Pour une question de philosophie, donnez aussi votre avis, sans dire lequel est le bon.', 'Avant un contrôle, l’expérience rappelle l’idée ; les exercices du cours restent nécessaires.'] },

  { id: 'apprendre-a-lire', matiere: 'Lecture et écriture', court: 'Lire et écrire', sous: 'du premier son au premier récit', couleur: '#1f5fa8', fond: '#e4f0fd', titre: 'Apprendre à lire et à écrire : jeux gratuits, étape par étape', h1: 'Apprendre à lire et à écrire',
    desc: 'Entendre les sons, tracer les lettres, lier les syllabes, comprendre une histoire : le chemin de la lecture en cinq étapes, avec un jeu pour chacune.',
    une: 'jeu-poste',
    intro: ['Lire, c’est relier ce que l’on entend à ce que l’on voit. On commence donc par l’oreille, bien avant le livre : combien de syllabes dans « papillon », quel mot rime avec « chat » ?', 'Voici un chemin en cinq étapes. Un enfant peut être à deux étapes à la fois : regardez ce qu’il sait faire, pas son âge.'],
    parties: [
      { h2: 'Entendre les sons', dit: 'Taper les syllabes, trouver la rime, repérer le premier son. Tout se fait à l’oral, dans la voiture aussi.', jeux: ['jeu-moulin'] },
      { h2: 'Tracer les lettres', dit: 'Le sens du trait compte plus que la beauté de la lettre. D’abord le doigt, puis le crayon.', jeux: ['jeu-lettres', 'jeu-ecriture'] },
      { h2: 'Lier les syllabes, puis lire des mots', dit: 'C’est le grand travail du CP. L’enfant doit entendre la voix : gardez le son allumé.', jeux: ['jeu-lecture'] },
      { h2: 'Écrire sans se tromper', dit: 'Les lettres muettes, les accords, les mots qui se ressemblent : un peu à la fois.', jeux: ['jeu-orthographe', 'jeu-grammaire'] },
      { h2: 'Comprendre et raconter', dit: 'Déchiffrer ne suffit pas : on lit pour l’histoire, pour une lettre reçue, pour faire rire quelqu’un.', jeux: ['jeu-histoires', 'jeu-poste', 'jeu-recits', 'jeu-raconter'] }
    ],
    conseils: ['Continuez à lire des histoires à voix haute, même quand l’enfant sait lire : il comprend des récits bien plus riches que ceux qu’il déchiffre.', 'S’il se trompe de mot, laissez-lui trois secondes avant d’aider.', 'Si la lecture reste très difficile malgré l’effort, parlez-en à l’enseignant ou au médecin : un jeu ne dit pas pourquoi.'] },

  { id: 'maths', matiere: 'Mathématiques', court: 'Maths', sous: 'des premiers nombres aux équations', couleur: '#b5461a', fond: '#fff0df', titre: 'Jeux de maths : nombres, calcul mental, tables, fractions', h1: 'Jouer pour comprendre les maths',
    desc: 'Compter, calculer de tête, apprendre les tables, partager, mesurer, raisonner : des jeux de maths gratuits rangés du plus simple au plus difficile.',
    une: 'jeu-train',
    intro: ['En maths, une idée s’appuie sur la précédente : on ne comprend pas bien les fractions sans le partage, ni les tables sans les groupes égaux. Cette page suit cet ordre.', 'Si une étape résiste, revenez à celle d’avant pour quelques jours. Ce n’est pas reculer : c’est là que se trouve souvent le trou.'],
    parties: [
      { h2: 'Les nombres et le calcul', dit: 'Ranger, compléter à 10, puis calculer de tête avec des ruses.', jeux: ['jeu-train', 'jeu-calcul', 'jeu-3d-sentier'] },
      { h2: 'Multiplier et partager', dit: 'Des groupes égaux aux tables, et du partage aux fractions.', jeux: ['jeu-tables', 'jeu-fractions'] },
      { h2: 'Mesurer la vie de tous les jours', dit: 'L’argent, l’heure, les longueurs, les masses.', jeux: ['jeu-monnaie', 'jeu-horloge', 'jeu-mesures'] },
      { h2: 'Voir dans l’espace', dit: 'Les figures à plat, puis les volumes que l’on tourne.', jeux: ['jeu-formes', 'jeu-pixel', 'jeu-3d-cubes'] },
      { h2: 'Raisonner', dit: 'Trouver une règle, mesurer une chance, chercher un nombre inconnu.', jeux: ['jeu-logique', 'jeu-hasard', 'jeu-algebre'] }
    ],
    conseils: ['Demandez « comment as-tu fait ? » même quand la réponse est juste : il y a souvent plusieurs chemins, et l’un est plus court.', 'Sortez des boutons, des haricots ou des cubes. Les doigts aussi sont permis.', 'Dix minutes suffisent. On s’arrête sur une réussite.'] },

  { id: 'sciences', matiere: 'Sciences', court: 'Sciences', sous: 'nature, corps, matière, espace', couleur: '#1c7a5a', fond: '#dff5ea', titre: 'Jeux de sciences pour enfants : nature, corps, espace', h1: 'Jouer aux sciences',
    desc: 'Animaux, plantes, corps humain, ombres, électricité, planètes : des jeux de sciences gratuits où l’enfant prévoit, essaie et vérifie, et des expériences à la maison.',
    une: 'jeu-3d-corps',
    intro: ['Faire des sciences, c’est dire ce que l’on croit, essayer, puis accepter d’être surpris. Beaucoup de ces jeux suivent ces trois temps, et plusieurs se refont en vrai avec ce que l’on a à la maison.', 'Choisissez par la question que pose l’enfant en ce moment : c’est elle qui le tiendra, plus que le programme.'],
    parties: [
      { h2: 'Les animaux et les plantes', dit: 'D’où vient le pain ? Qui a laissé cette trace ? De quoi une graine a-t-elle besoin ?', jeux: ['jeu-ferme', 'jeu-foret', 'jeu-potager', 'jeu-3d-abeilles'] },
      { h2: 'Le corps', dit: 'Où va la pomme quand on l’avale ? Pourquoi le cœur bat-il plus vite ?', jeux: ['jeu-corps', 'jeu-3d-corps', 'jeu-microscope'] },
      { h2: 'La matière, la lumière, l’électricité', dit: 'Pourquoi ça flotte ? D’où vient mon ombre ? Que fait la pile ?', jeux: ['jeu-matiere', 'jeu-lumiere', 'jeu-circuits', 'jeu-aeroport'] },
      { h2: 'La Terre et l’espace', dit: 'Pourquoi fait-il nuit ? Qu’y a-t-il dans un volcan ?', jeux: ['jeu-meteo', 'jeu-planetes', 'jeu-3d-volcan', 'jeu-3d-dinos'] },
      { h2: 'En vrai, à la maison', dit: 'Avec de l’eau, du sel, une plante, et un adulte à côté.', jeux: ['jeu-experiences', 'jeu-plante'] }
    ],
    conseils: ['Avant l’essai, demandez à chacun son pari. Après, ne donnez pas la réponse tout de suite : « qu’est-ce que tu as vu ? »', 'Ne changez qu’une chose à la fois : plus d’eau, ou plus de soleil, pas les deux.', 'Eau chaude, couteau, pile, produits : c’est vous qui tenez.'] },

  { id: 'langues', matiere: 'Langues', court: 'Langues', sous: 'anglais, allemand, espagnol, chinois, luxembourgeois', couleur: '#a8322b', fond: '#fde9e6', titre: 'Jeux pour apprendre l’anglais, l’allemand, l’espagnol, le chinois', h1: 'Découvrir une langue en jouant',
    desc: 'Premiers mots d’anglais, d’allemand, d’espagnol, de chinois et de luxembourgeois : des jeux gratuits à écouter, puis à dire, et comment aider sans parler la langue.',
    une: 'jeu-anglais',
    intro: ['Un enfant apprend une langue par l’oreille : beaucoup écouter, comprendre avec l’image, puis oser dire. Lire et écrire viennent après.', 'Vous n’avez pas besoin de parler la langue. Écoutez avec lui, répétez, trompez-vous aussi : il osera plus facilement.'],
    parties: [
      { h2: 'Une première langue, mot après mot', dit: 'Un jeu par langue, avec son histoire et son compagnon. Choisissez-en une et restez-y quelques semaines.', jeux: ['jeu-anglais', 'jeu-allemand', 'jeu-espagnol', 'jeu-chinois'] },
      { h2: 'Aller plus loin, ou comparer', dit: 'Plusieurs langues au même endroit, pour les familles où l’on en parle deux ou trois.', jeux: ['jeu-langues', 'ile-aux-mots'] },
      { h2: 'Les mots voyagent', dit: 'Beaucoup de mots français viennent d’ailleurs, et chacun a son histoire.', jeux: ['jeu-origines', 'jeu-mythes'] }
    ],
    conseils: ['Cinq minutes par jour valent mieux qu’une heure le dimanche.', 'Pour l’anglais, l’allemand, l’espagnol et le chinois, la voix est celle de votre appareil. S’il n’a pas cette langue, elle s’ajoute dans ses réglages.', 'Nommez dans l’autre langue trois choses de la table, au même repas chaque jour.'] },

  { id: 'musique-arts', matiere: 'Musique et arts', court: 'Musique et arts', sous: 'écouter, jouer, dessiner, regarder', couleur: '#96377f', fond: '#f9e6f5', titre: 'Jeux de musique et de dessin pour enfants : rythme, solfège, arts', h1: 'La musique et les arts en jouant',
    desc: 'Taper un rythme, lire ses premières notes, jouer une chanson, dessiner pas à pas, entrer dans un tableau : des jeux gratuits pour l’oreille, la main et l’œil.',
    une: 'jeu-instruments',
    intro: ['On n’a pas besoin d’être doué, ni d’avoir un instrument. On commence par sentir : la pulsation avec les mains, l’aigu et le grave avec la voix, les formes cachées dans un objet.', 'Le solfège et la technique viennent ensuite, quand l’enfant a envie de refaire ce qu’il aime.'],
    parties: [
      { h2: 'L’oreille et le rythme', dit: 'Rien à lire : on écoute, on tape, on refait.', jeux: ['jeu-orchestre', 'jeu-rythmes', 'jeu-melodies'] },
      { h2: 'Lire et jouer', dit: 'La portée, puis un instrument à l’écran ou un vrai.', jeux: ['jeu-solfege', 'jeu-instruments', 'partitions', 'jeu-carnet-musique'] },
      { h2: 'La main et la couleur', dit: 'Regarder un objet assez longtemps pour y voir des ronds et des traits.', jeux: ['jeu-couleurs', 'jeu-dessin', 'jeu-artistes'] },
      { h2: 'Entrer dans une œuvre', dit: 'Écouter une musique en la dirigeant, fouiller un tableau à la loupe.', jeux: ['jeu-grandes-musiques', 'jeu-grandes-oeuvres', 'jeu-musee'] }
    ],
    conseils: ['Chantez avec l’enfant, même un peu faux : c’est votre voix qu’il suit le mieux.', 'Devant un dessin, dites ce que vous voyez plutôt que « c’est beau » : « tu as fait une très longue queue ».', 'Le son d’un écran est fabriqué. Dès que possible, faites entendre un vrai instrument.'] }
];
