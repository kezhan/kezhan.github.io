/* Sciences et technologie, CE1, France : le programme de cycle 2 de 2026, prévu au CE1 pour la rentrée 2027 (jusque-là, celui de 2020).
 * Le texte entier n'a pas pu être ouvert d'ici : tout vient d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vérifiés ; ce n'est jamais une citation.
 * histoires : la petite histoire vraie qui se lit à la fin d'une ligne, et où la suivre. suite : ce que le cahier ne travaille pas encore. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-ce1-sciences', pays: 'France', classe: 'CE1', matiere: 'Sciences', max: 1000, dessins: true,
  carte: { dit: 'Allumer une ampoule, trouver l’air caché, comprendre une plante.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><g fill="none" stroke="#1d2342" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><g transform="translate(-2 5)"><circle cx="24" cy="18" r="12" fill="#ffd23f"/><rect x="19" y="29" width="10" height="9" rx="1" fill="#b4bccd"/><path d="M19 33h10M20 20l4-5 4 5M24 38v4" fill="none" stroke="#1d2342"/></g><g transform="translate(36 10) scale(.92)"><path d="M8 33h32v9H8z" fill="#a86f3c"/><path d="M24 34V20" fill="none" stroke="#2f7d45" stroke-width="3"/><path d="M24 21q-10 1-11-9 10 0 11 9zM24 21q10 1 11-9-10 0-11 9z" fill="#4fb865"/></g></g></svg>' },
  source: { titre: 'Programme de sciences et technologie du cycle 2, arrêté du 5 juin 2026, Bulletin officiel n° 24 du 11 juin 2026',
    url: 'https://www.education.gouv.fr/bo/2026/Hebdo24/MENE2611650A' },
  suite: 'Au CE1, ce programme s’applique à la rentrée 2027. Fabriquer une maquette et tenir un cahier d’expériences se font en vrai, avec les essais de chaque ligne.',
  histoires: {
    circuitS: ['En 1800, l’Italien Alessandro Volta empile des rondelles de cuivre et de zinc, avec du carton mouillé entre elles. Le courant passe ! C’était une vraie pile de rondelles : voilà d’où vient le mot « pile ».', '../jeu-circuits/', 'L’atelier des guirlandes'],
    conduireS: ['En 1729, l’Anglais Stephen Gray suspend un très long fil pour voir si l’électricité y voyage. Avec des attaches en soie, cela marche ; avec du métal, elle s’échappe. Il venait de séparer conducteurs et isolants.', '../jeu-circuits/', 'L’atelier des guirlandes'],
    airS: ['Dans les années 1650, Otto von Guericke colle deux demi-boules de métal en retirant l’air qui est dedans. Des chevaux tirent de chaque côté : impossible de les séparer ! C’est l’air du dehors qui les serre.', '../jeu-experiences/', 'Des expériences à faire']
  },
  parties: [
    { nom: 'La matière et l’air', dessin: 'mesures', extrait: true, lignes: [
      ['etatsS', 'L’eau change d’état', 'À relire dans le texte officiel : connaitre les états physiques de l’eau et leurs changements.', 'etatsS', 'jeu-matiere', 'Trace à la craie le contour d’une flaque, puis reviens une heure après. Où est passée l’eau ?'],
      ['airS', 'L’air existe !', 'À relire dans le texte officiel : montrer que l’air est de la matière.', 'airS', 'jeu-experiences', 'Colle un papier au fond d’un verre, et enfonce-le tout droit, à l’envers, dans l’évier plein. Est-il mouillé ?']
    ] },
    { nom: 'L’électricité', dessin: 'electricite', extrait: true, lignes: [
      ['circuitS', 'Allumer une ampoule', 'À relire dans le texte officiel : réaliser un circuit simple avec une pile, un interrupteur et une ampoule.', 'circuitS', 'jeu-circuits', 'Avec un adulte : une pile plate de 4,5 volts et une petite ampoule. Allume-la sans aucun fil !'],
      ['conduireS', 'Le courant passe-t-il ?', 'À relire dans le texte officiel : distinguer des matériaux conducteurs et isolants.', 'conduireS', 'jeu-circuits', 'Avec un adulte, une pile plate et une ampoule : teste dix objets de ta trousse. Jamais avec une prise !']
    ] },
    { nom: 'Le vivant', dessin: 'nature', extrait: true, lignes: [
      ['planterS', 'Ce qu’il faut à une plante', 'À relire dans le texte officiel : trouver par l’expérience ce dont une plante a besoin, en ne changeant qu’une chose.', 'planterS', 'jeu-potager', 'Sème des lentilles sur deux cotons : un mouillé, un sec. Dessine-les chaque jour pendant une semaine.'],
      ['regimeS', 'Qui mange quoi ?', 'À relire dans le texte officiel : connaitre le régime alimentaire de quelques animaux.', 'regimeS', 'jeu-3d-safari', 'Pose des graines et un bout de pomme dehors. Regarde de loin, sans bouger : qui vient manger quoi ?']
    ] },
    { nom: 'Mon corps', dessin: 'corps', extrait: true, lignes: [
      ['dentsS', 'Mes dents', 'À relire dans le texte officiel : distinguer les dents de lait et les dents définitives, et leur rôle.', 'dentsS', 'jeu-corps', 'Croque dans une tranche de pomme et regarde les traces. Quelles dents l’ont coupée ?'],
      ['assietteS', 'Mon assiette', 'À relire dans le texte officiel : connaitre les bases de l’équilibre alimentaire.', 'assietteS', 'jeu-cuisine', 'Dessine tout ce que tu manges en un jour. Colorie en vert les fruits et les légumes : combien ?'],
      ['grandirS', 'Grandir', 'À relire dans le texte officiel : mesurer la croissance et reconnaitre les âges de la vie.', 'grandirS', 'jeu-corps', 'Demande des photos d’un grand à trois âges. Remets-les dans l’ordre. Qu’est-ce qui n’a pas changé ?']
    ] }
  ]
});
