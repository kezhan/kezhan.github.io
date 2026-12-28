/* Histoire-géographie, CM2, France : le programme de cycle 3 de 2026, prévu au CM2 pour la rentrée 2027 (jusque-là, le précédent).
 * Le texte entier n'a pas pu être ouvert d'ici : tout vient d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vérifiés ; ce n'est jamais une citation.
 * histoires : la petite histoire vraie qui se lit à la fin d'une ligne, et où la suivre. suite : ce que le cahier ne travaille pas encore. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-cm2-histgeo', pays: 'France', classe: 'CM2', matiere: 'Histoire-géographie', max: 1000000, dessins: true,
  carte: { dit: 'De 1792 à nos jours, puis la France, son eau et l’Europe.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><g fill="none" stroke="#1d2342" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><g transform="translate(-2 5)"><path d="M4 43V26l10-7v7l10-7v7l10-7v24z" fill="#e8504a"/><rect x="35" y="8" width="7" height="35" fill="#a86f3c"/><path d="M38 7q-6-4 0-6 6 1 4 5z" fill="#b4bccd"/><rect x="8" y="32" width="5" height="5" fill="#ffd23f"/><rect x="17" y="32" width="5" height="5" fill="#ffd23f"/><rect x="26" y="32" width="5" height="5" fill="#ffd23f"/></g><g transform="translate(36 10) scale(.92)"><rect x="4" y="10" width="40" height="28" rx="2" fill="#2a3470"/><circle cx="33.5" cy="24" r="1.6" fill="#ffd23f" stroke="none"/><circle cx="32.2" cy="28.8" r="1.6" fill="#ffd23f" stroke="none"/><circle cx="28.8" cy="32.2" r="1.6" fill="#ffd23f" stroke="none"/><circle cx="24" cy="33.5" r="1.6" fill="#ffd23f" stroke="none"/><circle cx="19.3" cy="32.2" r="1.6" fill="#ffd23f" stroke="none"/><circle cx="15.8" cy="28.8" r="1.6" fill="#ffd23f" stroke="none"/><circle cx="14.5" cy="24" r="1.6" fill="#ffd23f" stroke="none"/><circle cx="15.8" cy="19.3" r="1.6" fill="#ffd23f" stroke="none"/><circle cx="19.2" cy="15.8" r="1.6" fill="#ffd23f" stroke="none"/><circle cx="24" cy="14.5" r="1.6" fill="#ffd23f" stroke="none"/><circle cx="28.8" cy="15.8" r="1.6" fill="#ffd23f" stroke="none"/><circle cx="32.2" cy="19.2" r="1.6" fill="#ffd23f" stroke="none"/></g></g></svg>' },
  source: { titre: 'Programme d’histoire-géographie du cycle 3, arrêté du 22 avril 2026, Bulletin officiel n° 22 du 28 mai 2026',
    url: 'https://www.education.gouv.fr/bo/2026/Hebdo22/MENE2608631A' },
  suite: 'Au CM2, ce programme s’applique à la rentrée 2027. Les monuments et les témoins se rencontrent en vrai.',
  histoires: {
    empireH: ['La Révolution a inventé un calendrier : des semaines de dix jours, et pour chaque jour une plante, un animal ou un outil. Se reposer un jour sur dix ? Les gens ne l’ont pas aimé. Il a disparu le 1er janvier 1806.', '../jeu-calendrier/', 'La ronde du temps'],
    usineH: ['En 1829, à Rainhill, on fait courir des locomotives. L’une avance grâce à un cheval qui marche sur un tapis ! Il passe au travers. Seule la Rocket des Stephenson, « la Fusée », finit l’épreuve.', '../jeu-frise/', 'La grande frise du monde'],
    guerre14H: ['Pourquoi « poilu » ? On pense aux barbes des tranchées, mais le mot est plus vieux : au 19e siècle, il voulait déjà dire « courageux ». Entre eux, les soldats se disaient plutôt « les bonshommes ».', '../jeu-frise/', 'La grande frise du monde'],
    guerre39H: ['En 1944, un juriste juif polonais, Raphael Lemkin, invente le mot « génocide » : il n’y avait pas de mot pour ce crime. Il avait perdu presque toute sa famille. En 1948, le monde signe un traité pour l’interdire.', '../jeu-regards/', 'L’atelier des mille regards'],
    depuis45H: ['Le 29 avril 1945, les Françaises votent pour la première fois, aux élections municipales. La décision datait d’un an. Beaucoup de prisonniers et de déportés n’étaient pas encore rentrés.', '../jeu-frise/', 'La grande frise du monde'],
    territoireH: ['En 1790, on découpe la France en 83 départements. Il fallait pouvoir aller au chef-lieu et en revenir en une journée de cheval. Pour oublier les vieilles provinces, on prend des noms de rivières et de montagnes.', '../jeu-france/', 'Le tour de France des explorateurs'],
    eauH: ['En 1872, un Anglais de Paris, Richard Wallace, offre à la ville des fontaines d’eau potable, gratuite pour tous. Elles sont vertes, avec quatre statues. Il en reste plus de cent, et l’on y boit encore.', '../jeu-riviere/', 'La rivière des histoires'],
    europeH: ['Qui a trouvé le mot « euro » ? En 1995, Germain Pirlot, un professeur belge, le propose dans une lettre au président de la Commission européenne. Le nom est choisi à Madrid, en décembre de la même année.', '../jeu-france/', 'Le tour de France des explorateurs']
  },
  parties: [
    { nom: 'Le 19e siècle', dessin: 'temps', extrait: true, lignes: [
      ['empireH', 'République et Empire', 'À relire dans le texte officiel : comprendre ce que changent la République et l’Empire, de 1792 à 1815.', 'empireH', 'jeu-frise', 'Mesure la table avec ta main, puis avec celle d’un adulte. Pourquoi a-t-il fallu inventer le mètre ?'],
      ['republiqueH', 'Voter et apprendre', 'À relire dans le texte officiel : découvrir les droits gagnés sous la IIe et la IIIe République, et les colonies.', 'republiqueH', 'jeu-regards', 'Votez à la maison, à bulletin secret, pour le menu. Qui compte les voix, et comment être surs ?'],
      ['usineH', 'L’âge des usines', 'À relire dans le texte officiel : décrire l’âge industriel et la vie des ouvriers.', 'usineH', 'jeu-engrenages', 'À la chaine : l’un plie, l’autre colorie, le troisième range. Est-ce plus rapide ? Est-ce plus drôle ?']
    ] },
    { nom: 'Le 20e siècle', dessin: 'frise', extrait: true, lignes: [
      ['guerre14H', 'La guerre de 1914-1918', 'À relire dans le texte officiel : comprendre la Première Guerre mondiale, au front et à l’arrière.', 'guerre14H', 'jeu-frise', 'Avec un adulte, lis les noms du monument aux morts de ta commune. Vois-tu des noms qui se répètent ?'],
      ['guerre39H', 'La guerre de 1939-1945', 'À relire dans le texte officiel : comprendre la France pendant la Seconde Guerre mondiale, l’Occupation, la Shoah et la Résistance.', 'guerre39H', 'jeu-regards', 'Avec un adulte, cherche une plaque ou un nom de rue qui rappelle cette guerre. Qui était cette personne ?'],
      ['depuis45H', 'Depuis 1945', 'À relire dans le texte officiel : connaitre les grands changements de la France depuis 1945.', 'depuis45H', 'jeu-frise', 'Interroge trois personnes d’âges différents : quel objet a le plus changé leur vie ?']
    ] },
    { nom: 'La France et l’Europe', dessin: 'espace', extrait: true, lignes: [
      ['territoireH', 'Communes et régions', 'À relire dans le texte officiel : comprendre comment le territoire français est organisé, outre-mer compris.', 'territoireH', 'jeu-france', 'Va lire le panneau d’affichage de ta mairie. Quelle décision parle de ton école ?'],
      ['eauH', 'L’eau douce', 'À relire dans le texte officiel : décrire les usages de l’eau douce en France et son partage.', 'eauH', 'jeu-riviere', 'Pendant deux minutes, laisse couler un filet d’eau dans un seau, puis arrose une plante avec.'],
      ['europeH', 'L’Union européenne', 'À relire dans le texte officiel : situer l’Union européenne et comprendre ce qu’elle permet.', 'europeH', 'jeu-tour-du-monde', 'Regarde des pièces d’un et deux euros : le dos change selon le pays. Combien de pays as-tu chez toi ?']
    ] }
  ]
});
