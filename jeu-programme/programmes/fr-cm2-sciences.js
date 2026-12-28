/* Sciences et technologie, CM2, France : le programme de cycle 3 de 2026, prévu au CM2 pour la rentrée 2027 (jusque-là, le précédent).
 * Le texte entier n'a pas pu être ouvert d'ici : tout vient d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vérifiés ; ce n'est jamais une citation.
 * histoires : la petite histoire vraie qui se lit à la fin d'une ligne, et où la suivre. suite : ce que le cahier ne travaille pas encore. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-cm2-sciences', pays: 'France', classe: 'CM2', matiere: 'Sciences', max: 1000000, dessins: true,
  carte: { dit: 'La lumière, l’énergie, la Lune, le sang qui circule, un programme.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><g fill="none" stroke="#1d2342" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><g transform="translate(-2 5)"><path d="M22 22h4l2 22h-8z" fill="#ffffff"/><g transform="rotate(0 24 19)"><path d="M24 19q-4-8 0-16 4 8 0 16z" fill="#a5dcff"/></g><g transform="rotate(120 24 19)"><path d="M24 19q-4-8 0-16 4 8 0 16z" fill="#a5dcff"/></g><g transform="rotate(240 24 19)"><path d="M24 19q-4-8 0-16 4 8 0 16z" fill="#a5dcff"/></g><circle cx="24" cy="19" r="2.4" fill="#e8504a"/></g><g transform="translate(36 10) scale(.92)"><circle cx="24" cy="24" r="19" fill="#2b3358"/><path d="M24 5A19 19 0 0 1 24 43A13.4 19 0 0 0 24 5z" fill="#ffd23f" stroke="none"/><circle cx="24" cy="24" r="19" fill="none"/></g></g></svg>' },
  source: { titre: 'Programme de sciences et technologie du cycle 3, arrêté du 5 juin 2026, Bulletin officiel n° 24 du 11 juin 2026',
    url: 'https://www.education.gouv.fr/bo/2026/Hebdo24/MENE2611650A' },
  suite: 'Au CM2, ce programme s’applique à la rentrée 2027. Mener une enquête et fabriquer un objet se font en vrai, avec les essais de chaque ligne.',
  histoires: {
    naissanceS: ['En 1841, à La Réunion, Edmond Albius a douze ans et il est esclave. Il trouve le geste qui féconde la fleur de vanille à la main. On l’utilise encore partout. Lui n’en a rien gagné : il est mort pauvre.', '../jeu-potager/', 'Le potager des saisons'],
    luneS: ['À la fin de 1609, Galilée tourne sa lunette vers la Lune. Il y voit des ombres qui bougent : ce sont celles de montagnes ! La Lune n’est donc pas une boule lisse. Un Anglais, Harriot, l’avait regardée avant lui.', '../jeu-planetes/', 'Mission planètes'],
    sangS: ['En 1628, le médecin William Harvey montre que le sang tourne en rond, poussé par le cœur. Bien avant lui, au 13e siècle, Ibn al-Nafis avait déjà compris le trajet du sang par les poumons.', '../jeu-corps/', 'Mon corps, quelle machine !'],
    boucleS: ['En 1947, une machine à calculer américaine tombe en panne. Un papillon de nuit est coincé dedans ! L’équipe le colle dans son cahier. En anglais, « bug » veut dire « insecte », et on disait déjà « bug » pour une panne.', '../jeu-robot/', 'Le robot explorateur']
  },
  parties: [
    { nom: 'La lumière et l’énergie', dessin: 'lumiere', extrait: true, lignes: [
      ['lumiereS', 'Voir à travers', 'À relire dans le texte officiel : distinguer les matières transparentes, translucides et opaques.', 'lumiereS', 'jeu-lumiere', 'Pose un papier sur une lampe de poche, puis deux, puis trois. À combien ne vois-tu plus rien ?'],
      ['boucle2S', 'Deux ampoules', 'À relire dans le texte officiel : réaliser un circuit à une seule boucle, avec un ou deux récepteurs, en sécurité.', 'boucle2S', 'jeu-circuits', 'Avec un adulte : une pile de 4,5 volts et deux petites ampoules l’une après l’autre. Brillent-elles autant ?'],
      ['energieS', 'D’où vient l’énergie ?', 'À relire dans le texte officiel : reconnaitre des sources d’énergie, et des transformations.', 'energieS', 'jeu-gardiens', 'Avec un adulte, lis le compteur d’électricité le matin et le soir. Qu’est-ce qui a le plus tourné ?']
    ] },
    { nom: 'Le ciel', dessin: 'nature', extrait: true, lignes: [
      ['luneS', 'Les visages de la Lune', 'À relire dans le texte officiel : décrire et comprendre les phases de la Lune.', 'luneS', 'jeu-planetes', 'Dessine la Lune chaque soir pendant deux semaines. Certains soirs, cherche-la plutôt le matin.']
    ] },
    { nom: 'Le vivant et le corps', dessin: 'corps', extrait: true, lignes: [
      ['naissanceS', 'Naitre et grandir', 'À relire dans le texte officiel : décrire le développement d’un être vivant, de la fécondation à la naissance.', 'naissanceS', 'jeu-potager', 'Ouvre une fleur fanée de haricot ou de courgette : vois-tu le petit fruit qui commence ?'],
      ['reseauS', 'Tous reliés', 'À relire dans le texte officiel : comprendre un réseau alimentaire et la place des végétaux à sa base.', 'reseauS', 'jeu-foret', 'Dessine six êtres vivants du quartier. Trace une flèche de celui qui est mangé vers celui qui le mange.'],
      ['sangS', 'Le sang qui voyage', 'À relire dans le texte officiel : relier la digestion, la respiration et la circulation du sang.', 'sangS', 'jeu-3d-corps', 'Compte ton pouls pendant 30 secondes, saute une minute, puis recompte. De combien monte-t-il ?']
    ] },
    { nom: 'Les objets', dessin: 'objets', extrait: true, lignes: [
      ['inventerS', 'Inventer un objet', 'À relire dans le texte officiel : relier un besoin, une fonction, une matière et un objet technique.', 'inventerS', 'jeu-ponts', 'Fais un pont avec une feuille entre deux livres. Combien de pièces porte-t-il à plat, puis pliée ?'],
      ['boucleS', 'Lire un programme', 'À relire dans le texte officiel : lire, corriger et critiquer un programme simple.', 'boucleS', 'jeu-atelier-robot', 'Un joueur est le robot : guide-le jusqu’à la porte avec « avance » et « tourne ». Corrige tes ordres.']
    ] }
  ]
});
