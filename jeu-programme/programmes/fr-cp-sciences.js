/* Sciences et technologie, CP, France : le programme de cycle 2 en vigueur au CP depuis la rentrée 2026.
 * Le texte entier n'a pas pu être ouvert d'ici : tout vient d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vérifiés ; ce n'est jamais une citation.
 * histoires : la petite histoire vraie qui se lit à la fin d'une ligne, et où la suivre. suite : ce que le cahier ne travaille pas encore. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-cp-sciences', pays: 'France', classe: 'CP', matiere: 'Sciences', max: 100, dessins: true,
  carte: { dit: 'Peser, faire fondre, trier le vivant, et prendre soin de soi.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><g fill="none" stroke="#1d2342" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><g transform="translate(-2 5)"><path d="M10 17l14-7 14 7v15l-14 8-14-8z" fill="#a5dcff"/><path d="M10 17l14 7 14-7M24 24v16" fill="none" stroke="#1d2342"/><path d="M15 24v6" fill="none" stroke="#ffffff"/></g><g transform="translate(36 10) scale(.92)"><path d="M14 32h20l-3 12H17z" fill="#ff9a3d"/><path d="M24 32V12" fill="none" stroke="#2f7d45" stroke-width="3"/><path d="M24 24q-11 1-13-9 11-1 13 9zM24 20q10 1 13-9-11-1-13 9z" fill="#4fb865"/><circle cx="24" cy="9" r="5" fill="#e8504a"/></g></g></svg>' },
  source: { titre: 'Programme de sciences et technologie du cycle 2, arrêté du 5 juin 2026, Bulletin officiel n° 24 du 11 juin 2026',
    url: 'https://www.education.gouv.fr/bo/2026/Hebdo24/MENE2611650A' },
  suite: 'Le programme de sciences demande aussi de fabriquer, de dessiner et de raconter ce qu’on observe : cela se fait en vrai, avec les essais de chaque ligne.',
  histoires: {
    thermoS: ['Anders Celsius, un savant suédois, a inventé en 1742 une échelle de cent degrés. Mais la sienne était à l’envers : 0 pour l’eau qui bout, 100 pour la glace qui fond ! On l’a vite retournée.', '../jeu-meteo/', 'La station météo'],
    santeS: ['En 1847, à Vienne, le docteur Semmelweis demande aux médecins de se laver les mains. Il y a vite bien moins de malades. Beaucoup ne l’ont pas cru, car personne ne connaissait encore les microbes.', '../jeu-sante/', 'Les petits docteurs']
  },
  parties: [
    { nom: 'La matière', dessin: 'mesures', extrait: true, lignes: [
      ['peserS', 'Lourd ou léger ?', 'À relire dans le texte officiel : comparer et mesurer des masses avec une balance.', 'peserS', 'jeu-mesures', 'Prends un cintre et deux sacs : c’est une balance ! Cherche un petit objet plus lourd qu’un gros.'],
      ['thermoS', 'Le thermomètre', 'À relire dans le texte officiel : lire une température sur un thermomètre à liquide.', 'thermoS', 'jeu-meteo', 'Lis la température dehors le matin et le soir, trois jours de suite. Quand fait-il le plus chaud ?'],
      ['solliqS', 'Solide ou liquide ?', 'À relire dans le texte officiel : reconnaitre un solide à sa forme propre, et un liquide qui prend celle du récipient.', 'solliqS', 'jeu-matiere', 'Verse le même verre d’eau dans un bol, puis dans un plat. Y en a-t-il plus, moins, ou pareil ?'],
      ['glaceS', 'L’eau et la glace', 'À relire dans le texte officiel : reconnaitre l’eau à l’état solide et à l’état liquide, et passer de l’un à l’autre.', 'glaceS', 'jeu-matiere', 'Deux glaçons : l’un dans une assiette, l’autre dans un gant de laine. Lequel fondra le premier ?']
    ] },
    { nom: 'Le vivant', dessin: 'nature', extrait: true, lignes: [
      ['vivantS', 'Vivant ou pas ?', 'À relire dans le texte officiel : distinguer le vivant, le non-vivant, et ce que fabriquent des êtres vivants.', 'vivantS', 'jeu-vivant', 'Ramasse cinq choses dehors. Sont-elles vivantes, l’ont-elles été, ou jamais ? Fais trois tas.'],
      ['besoinsS', 'De quoi a-t-il besoin ?', 'À relire dans le texte officiel : connaitre des besoins des plantes et des animaux.', 'besoinsS', 'jeu-ferme', 'Occupe-toi d’une plante toute une semaine. Touche la terre : est-elle sèche ? Alors, elle a soif.']
    ] },
    { nom: 'Mon corps', dessin: 'corps', extrait: true, lignes: [
      ['pantinS', 'Où ça se plie ?', 'À relire dans le texte officiel : repérer les articulations et quelques os, et en faire un pantin.', 'pantinS', 'jeu-corps', 'Fabrique un pantin en carton avec des attaches. Peut-il lever le bras et plier le genou comme toi ?'],
      ['alimentsS', 'D’où vient ce que je mange ?', 'À relire dans le texte officiel : nommer des catégories d’aliments et leur origine.', 'alimentsS', 'jeu-cuisine', 'Choisis un plat du repas et cherche l’origine de chaque ingrédient : un animal, ou une plante ?'],
      ['santeS', 'Prendre soin de moi', 'À relire dans le texte officiel : connaitre des règles d’hygiène, et l’importance du sommeil et de l’activité.', 'santeS', 'jeu-sante', 'Mets un peu de paillettes sur tes mains, puis lave-les. Combien de temps faut-il pour tout enlever ?']
    ] },
    { nom: 'Les objets', dessin: 'objets', extrait: true, lignes: [
      ['besoinobjS', 'À quoi ça sert ?', 'À relire dans le texte officiel : associer un objet technique au besoin auquel il répond.', 'besoinobjS', 'jeu-metiers', 'Choisis un tiroir de la cuisine. Pour chaque objet, dis : « Il sert à… » Y en a-t-il un mystérieux ?'],
      ['electriqueS', 'Avec ou sans électricité ?', 'À relire dans le texte officiel : distinguer les objets selon qu’ils ont besoin ou non d’énergie électrique.', 'electriqueS', 'jeu-circuits', 'Avec un adulte, compte les objets électriques d’une pièce. Lesquels ont une pile, et non un fil ?']
    ] }
  ]
});
