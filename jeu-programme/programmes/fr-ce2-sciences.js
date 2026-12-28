/* Sciences et technologie, CE2, France : le programme de cycle 2 de 2026, prévu au CE2 pour la rentrée 2027 (jusque-là, celui de 2020).
 * Le texte entier n'a pas pu être ouvert d'ici : tout vient d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vérifiés ; ce n'est jamais une citation.
 * histoires : la petite histoire vraie qui se lit à la fin d'une ligne, et où la suivre. suite : ce que le cahier ne travaille pas encore. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-ce2-sciences', pays: 'France', classe: 'CE2', matiere: 'Sciences', max: 1000, dessins: true,
  carte: { dit: 'Un sablier, des mues, des muscles, des chaines et des robots.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><g fill="none" stroke="#1d2342" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><g transform="translate(-2 5)"><path d="M4 8h40" fill="none" stroke="#a86f3c" stroke-width="4"/><path d="M24 10q9 7 7 19-3 12-7 13-4-1-7-13-2-12 7-19z" fill="#2f7d45"/><path d="M18 21q6 3 12 0M17 28q7 3 14 0M19 35q5 3 10 0" fill="none" stroke="#4fb865"/></g><g transform="translate(36 10) scale(.92)"><ellipse cx="24" cy="28" rx="11" ry="13" fill="#2f7d45"/><path d="M16 17q8-10 16 0z" fill="#1d2342"/><path d="M24 17v24M13 23l-7-4M13 30H5M14 36l-6 5M35 23l7-4M35 30h8M34 36l6 5" fill="none" stroke="#1d2342"/></g></g></svg>' },
  source: { titre: 'Programme de sciences et technologie du cycle 2, arrêté du 5 juin 2026, Bulletin officiel n° 24 du 11 juin 2026',
    url: 'https://www.education.gouv.fr/bo/2026/Hebdo24/MENE2611650A' },
  suite: 'Au CE2, ce programme s’applique à la rentrée 2027. Construire le sablier ou le bras en carton se fait en vrai, avec les essais de chaque ligne.',
  histoires: {
    ficheS: ['Pendant longtemps, on a rangé la baleine avec les poissons. En 1758, le Suédois Carl von Linné la change de place : elle respire de l’air et allaite son petit. Même les grands savants corrigent leurs livres.', '../jeu-vivant/', 'Le labo du vivant'],
    muscleS: ['Le mot « muscle » vient du latin « musculus », qui veut dire « petite souris ». Plie le bras et regarde : on dirait une petite bête qui court sous la peau !', '../jeu-corps/', 'Mon corps, quelle machine !'],
    dechetsS: ['En 1883, le préfet de la Seine, à Paris, oblige chaque immeuble à avoir des boites pour les déchets. Il demande même de trier le verre et les coquilles d’huitres. Il s’appelait Eugène Poubelle !', '../jeu-gardiens/', 'Les gardiens de la planète'],
    robotsS: ['Le mot « robot » vient du théâtre. En 1920, l’écrivain tchèque Karel Čapek cherche un nom pour ses ouvriers artificiels. Son frère Josef lui souffle « robot », du mot tchèque « robota », la corvée.', '../jeu-robot/', 'Le robot explorateur'],
    ordiS: ['En 1955, une entreprise cherche un nom français pour sa machine à calculer. Un professeur de latin, Jacques Perret, propose « ordinateur » : celui qui met de l’ordre.', '../jeu-internet/', 'L’internet malin']
  },
  parties: [
    { nom: 'Mesurer le temps', dessin: 'mesures', extrait: true, lignes: [
      ['sablierS', 'Construire un sablier', 'À relire dans le texte officiel : construire un objet qui mesure une durée, et vérifier ses mesures.', 'sablierS', 'jeu-mesures', 'Avec un adulte pour percer le trou : deux bouteilles, du sable fin. Combien de temps coule-t-il ?']
    ] },
    { nom: 'Les êtres vivants', dessin: 'nature', extrait: true, lignes: [
      ['ficheS', 'Fiches d’identité', 'À relire dans le texte officiel : décrire et classer des êtres vivants d’après ce qu’ils ont.', 'ficheS', 'jeu-vivant', 'Fais la fiche d’une petite bête du jardin : pattes, ailes, antennes. Puis laisse-la repartir.'],
      ['muesS', 'Grandir par mues', 'À relire dans le texte officiel : comparer une croissance continue et une croissance par mues.', 'muesS', 'jeu-3d-abeilles', 'Cherche une peau vide sous une feuille ou sur un mur : une araignée ou un insecte a grandi là !'],
      ['chaineS', 'Qui est mangé par qui ?', 'À relire dans le texte officiel : relier des êtres vivants par leurs relations alimentaires.', 'chaineS', 'jeu-foret', 'Choisis ton gouter et remonte la chaine : qui a mangé quoi ? Arrives-tu toujours à une plante ?'],
      ['milieuS', 'Chacun chez soi', 'À relire dans le texte officiel : relier un être vivant à son milieu, et le protéger.', 'milieuS', 'jeu-3d-ocean', 'Pose un tas de feuilles dans un coin tranquille du jardin. Regarde dans un mois qui s’y est installé.'],
      ['dechetsS', 'Moins de déchets', 'À relire dans le texte officiel : trier, réduire ses déchets, et ne pas gaspiller.', 'dechetsS', 'jeu-gardiens', 'Garde tous les déchets secs d’une journée dans un sac. Lesquels aurait-on pu éviter ?']
    ] },
    { nom: 'Mon corps', dessin: 'corps', extrait: true, lignes: [
      ['muscleS', 'Le bras et ses muscles', 'À relire dans le texte officiel : comprendre le mouvement du bras avec un modèle : os, muscles, articulation.', 'muscleS', 'jeu-3d-corps', 'Deux règles en carton, une attache, deux élastiques : fabrique un bras qui se plie quand on tire.']
    ] },
    { nom: 'Les machines', dessin: 'objets', extrait: true, lignes: [
      ['robotsS', 'Commander un robot', 'À relire dans le texte officiel : écrire un algorithme simple et programmer les déplacements d’un robot.', 'robotsS', 'jeu-robot', 'Guide quelqu’un, les yeux bandés, avec trois ordres seulement : avance, tourne à droite, tourne à gauche.'],
      ['ordiS', 'Dans l’ordinateur', 'À relire dans le texte officiel : connaitre les parties d’un ordinateur et saisir un texte.', 'ordiS', 'jeu-atelier-robot', 'Tape ton prénom, puis une phrase, sans regarder qui t’attend. Combien de touches as-tu pressées ?']
    ] }
  ]
});
