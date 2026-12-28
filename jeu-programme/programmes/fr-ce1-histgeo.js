/* Histoire-géographie, CE1, France : le programme de cycle 2 de 2026, prévu au CE1 pour la rentrée 2027 (jusque-là, le précédent).
 * Le texte entier n'a pas pu être ouvert d'ici : tout vient d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vérifiés ; ce n'est jamais une citation.
 * histoires : la petite histoire vraie qui se lit à la fin d'une ligne, et où la suivre. suite : ce que le cahier ne travaille pas encore. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-ce1-histgeo', pays: 'France', classe: 'CE1', matiere: 'Histoire-géographie', max: 10000, dessins: true,
  carte: { dit: 'La grande frise, les traces du passé, le plan du quartier, les fleuves.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><g fill="none" stroke="#1d2342" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><g transform="translate(-2 5)"><path d="M3 40L24 9l21 31z" fill="#ffd23f"/><path d="M24 9l21 31H30z" fill="#ff9a3d"/><path d="M10 30h16M14 23h13" fill="none" stroke="#a86f3c" stroke-width="1.2"/></g><g transform="translate(36 10) scale(.92)"><path d="M18 6h8q-9 9 1 16t3 20H12q9-10-2-18t8-18z" fill="#3f8fe8"/><path d="M5 14q6-6 8 2M36 24q5-7 8 1" fill="none" stroke="#2f7d45" stroke-width="3"/></g></g></svg>' },
  source: { titre: 'Programme d’histoire-géographie du cycle 2, arrêté du 22 avril 2026, Bulletin officiel n° 22 du 28 mai 2026',
    url: 'https://www.education.gouv.fr/bo/2026/Hebdo22/MENE2608631A' },
  suite: 'Au CE1, ce programme s’applique à la rentrée 2027. Les sorties dans le quartier se font en vrai, avec les essais de chaque ligne.',
  histoires: {
    periodesH: ['« Moyen Âge » veut dire « l’âge du milieu ». Des savants l’ont inventé bien après, pour parler du temps entre l’Antiquité, qu’ils admiraient, et le leur. Personne, en l’an 1200, ne disait : « Je vis au Moyen Âge. »', '../jeu-frise/', 'La grande frise du monde'],
    globeH: ['Le plus vieux globe gardé jusqu’à nous a été fait à Nuremberg vers 1492. Son nom, « Erdapfel », veut dire « pomme de terre ». L’Amérique n’y est pas : l’Europe ne la connaissait pas encore.', '../jeu-3d-globe/', 'Le globe des explorateurs'],
    mondeH: ['En 1865, des Anglais donnent au plus haut sommet le nom d’un géomètre, George Everest. Lui n’en voulait pas : il préférait les noms du pays. Au Tibet on dit Chomolungma, et au Népal Sagarmatha.', '../jeu-tour-du-monde/', 'Noël autour du monde']
  },
  parties: [
    { nom: 'Le temps', dessin: 'temps', extrait: true, lignes: [
      ['periodesH', 'Les grandes périodes', 'À relire dans le texte officiel : placer les grandes périodes de l’histoire sur une frise.', 'periodesH', 'jeu-frise', 'Déroule dix mètres de ficelle : la Préhistoire en prend presque tout. Où finit-elle ? Marque-le.'],
      ['datesH', 'Lire une date', 'À relire dans le texte officiel : ranger des dates et lire une frise.', 'datesH', 'jeu-frise', 'Écris dix dates de ta famille sur des papiers. Mélange-les, puis range-les sur le sol.'],
      ['tracesH', 'Les traces du passé', 'À relire dans le texte officiel : comprendre comment on connait le passé, grâce à ses traces.', 'tracesH', 'jeu-musee', 'Trouve chez toi l’objet le plus vieux. Que raconte-t-il ? Qui s’en est servi ?']
    ] },
    { nom: 'L’espace', dessin: 'espace', extrait: true, lignes: [
      ['quartierH', 'Le plan du quartier', 'À relire dans le texte officiel : lire un plan, sa légende et ses distances.', 'quartierH', 'jeu-tresor', 'Avec un adulte, marche de chez toi à l’école et dessine le chemin. Compte tes pas entre deux rues.'],
      ['globeH', 'Le globe et la carte', 'À relire dans le texte officiel : passer du globe au planisphère, avec l’équateur et les pôles.', 'globeH', 'jeu-3d-globe', 'Pèle une clémentine en un seul morceau, puis essaie de poser la peau bien à plat.'],
      ['mondeH', 'Fleuves et montagnes', 'À relire dans le texte officiel : situer de grands fleuves et de grandes montagnes du monde.', 'mondeH', 'jeu-tour-du-monde', 'Sous la pluie, regarde l’eau courir dans le caniveau. D’où vient-elle, où va-t-elle ?']
    ] }
  ]
});
