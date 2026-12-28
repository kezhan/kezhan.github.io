/* Sciences et technologie, CM1, France : le programme de cycle 3 en vigueur au CM1 depuis la rentrée 2026.
 * Le texte entier n'a pas pu être ouvert d'ici : tout vient d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vérifiés ; ce n'est jamais une citation.
 * histoires : la petite histoire vraie qui se lit à la fin d'une ligne, et où la suivre. suite : ce que le cahier ne travaille pas encore. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-cm1-sciences', pays: 'France', classe: 'CM1', matiere: 'Sciences', max: 1000000, dessins: true,
  carte: { dit: 'Mélanger et séparer, lire une ombre, suivre une clé, ouvrir un volcan.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><g fill="none" stroke="#1d2342" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><g transform="translate(-2 5)"><path d="M4 42l14-24h12l14 24z" fill="#a86f3c"/><path d="M18 18h12l3 8-4 6-3-6-4 8-3-9-3-1z" fill="#e8504a"/><path d="M20 12q-6-4 0-8 5-3 8 0 7 2 2 8z" fill="#b4bccd"/><path d="M24 17v-5" fill="none" stroke="#ff9a3d" stroke-width="3"/></g><g transform="translate(36 10) scale(.92)"><path d="M10 14q8-6 12 2 12 2 12 11 1 9 11 14-16 0-17-12-1-8-9-6-9 1-9-9z" fill="#4fb865"/><circle cx="14" cy="14" r="1.4" fill="#1d2342" stroke="none"/><path d="M18 21l-7 6M31 27l7-5M27 32l-7 6" fill="none" stroke="#2f7d45" stroke-width="3"/></g></g></svg>' },
  source: { titre: 'Programme de sciences et technologie du cycle 3, arrêté du 5 juin 2026, Bulletin officiel n° 24 du 11 juin 2026',
    url: 'https://www.education.gouv.fr/bo/2026/Hebdo24/MENE2611650A' },
  suite: 'Le programme demande aussi de mener ses propres enquêtes et de fabriquer des objets : cela se fait en vrai, avec les essais de chaque ligne.',
  histoires: {
    naitreS: ['En 1799, le savant George Shaw reçoit à Londres un animal d’Australie : un bec de canard et des poils ! Il croit à une farce et cherche les coutures. Il n’y en a pas : c’était l’ornithorynque.', '../jeu-vivant/', 'Le labo du vivant'],
    terreS: ['En 1912, Alfred Wegener annonce que les continents se déplacent. On ne le croit pas : il ne sait pas dire ce qui les pousse. Il meurt en 1930. Dans les années 1960, on découvre qu’il avait raison.', '../jeu-terre/', 'Le labo de la Terre'],
    ombreS: ['Vers l’an 1020, le savant Ibn al-Haytham écrit un grand livre sur la lumière. Il montre par des expériences que l’œil ne lance pas de rayons : c’est la lumière des objets qui entre dans l’œil.', '../jeu-lumiere/', 'Le phare et les ombres']
  },
  parties: [
    { nom: 'La matière', dessin: 'mesures', extrait: true, lignes: [
      ['melangeS', 'Mélanges', 'À relire dans le texte officiel : distinguer un mélange homogène d’un mélange hétérogène.', 'melangeS', 'jeu-chimie', 'Secoue de l’eau et de l’huile dans un petit pot bien fermé. Combien de temps avant qu’elles se séparent ?'],
      ['separerS', 'Séparer', 'À relire dans le texte officiel : séparer un mélange par tamisage, décantation ou filtration.', 'separerS', 'jeu-chimie', 'Remue de l’eau et de la terre, attends une heure, puis filtre dans un mouchoir. On ne boit pas !'],
      ['dissoudreS', 'Dissoudre', 'À relire dans le texte officiel : étudier la dissolution dans l’eau, et la saturation.', 'dissoudreS', 'jeu-chimie', 'Compte les cuillères de sel qu’un verre d’eau peut dissoudre. À la dernière, il en reste au fond.']
    ] },
    { nom: 'La lumière et le mouvement', dessin: 'lumiere', extrait: true, lignes: [
      ['ombreS', 'Les ombres', 'À relire dans le texte officiel : distinguer l’ombre propre et l’ombre portée, et les expliquer.', 'ombreS', 'jeu-lumiere', 'Marque l’ombre d’un bâton à la craie, matin, midi et soir. Quand est-elle la plus courte ?'],
      ['mouvementS', 'Qui bouge ?', 'À relire dans le texte officiel : décrire un mouvement, rectiligne ou circulaire, selon l’observateur.', 'mouvementS', 'jeu-experiences', 'Fais rouler une bille sur un livre penché. Avec un livre de plus dessous, va-t-elle plus loin ?']
    ] },
    { nom: 'Le vivant', dessin: 'nature', extrait: true, lignes: [
      ['cleS', 'La clé des animaux', 'À relire dans le texte officiel : comprendre ce qu’est une espèce et utiliser une clé de détermination.', 'cleS', 'jeu-vivant', 'Mélange dix objets, puis invente trois questions par oui ou non pour deviner chacun d’eux.'],
      ['naitreS', 'D’un œuf ou d’un ventre', 'À relire dans le texte officiel : distinguer les animaux ovipares et vivipares.', 'naitreS', 'jeu-vivant', 'Avec un adulte, casse un œuf dans un bol. Trouve la membrane, le blanc, le jaune et le petit point clair.'],
      ['ecosystemeS', 'Vivre ensemble', 'À relire dans le texte officiel : décrire un écosystème et les relations entre ses êtres vivants.', 'ecosystemeS', 'jeu-foret', 'Pose un carré de ficelle dans l’herbe. Combien d’êtres vivants différents trouves-tu dedans ?']
    ] },
    { nom: 'La Terre et le corps', dessin: 'corps', extrait: true, lignes: [
      ['terreS', 'La Terre remue', 'À relire dans le texte officiel : savoir que la Terre est une planète active, et comment se protéger.', 'terreS', 'jeu-3d-volcan', 'Avec un adulte : du bicarbonate et du vinaigre dans un volcan en sable. Regarde la mousse couler.'],
      ['cerveauS', 'Le cerveau', 'À relire dans le texte officiel : connaitre quelques fonctions du cerveau : percevoir, faire attention, mémoriser.', 'cerveauS', 'jeu-corps', 'Apprends cinq mots le soir, et cinq autres le matin. Le lendemain, lesquels te reviennent ?']
    ] }
  ]
});
