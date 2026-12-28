/* Les grands schémas, les données. Tous ont la même forme : 1. une question d'enfant ; 2. un essai avec les mains ; 3. le mot savant, une fois l'idée comprise ; 4. ce qui la contredit ou l'élargit ; 5. tout au bout.
 * etapes : [la case de la carte des idées, ce qu'on dit]. forme : cinq points dans un cadre de 600 × 160, et le trait du décor. Le dessin, le niveau, la note des parents et ses sources viennent de la case : rien n'est recopié ici. */
(function () {
  'use strict';
  window.GrandsSchemas = {
    // les schémas qui ont leur jeu à eux : [adresse, question, nom, jusqu'où, forme, décor, classe de couleur]
    ailleurs: [['../jeu-pomme/', 'Pourquoi la pomme tombe-t-elle ?', 'Tomber, encore', 'd’Aristote à l’atome', [[60, 40], [180, 48], [300, 66], [420, 94], [540, 132]], 'marches', 'pomme'],
      ['../jeu-vivant/', 'Qu’est-ce qui est vivant ?', 'Vivre', 'de l’étang à l’ADN', [[60, 128], [180, 92], [300, 62], [420, 62], [540, 92]], 'arbre', 'vivre'],
      ['../jeu-melodies/notes.html', 'D’où viennent les notes ?', 'Les notes', 'de la règle qui vibre au piano', [[60, 80], [180, 80], [300, 80], [420, 80], [540, 80]], 'onde', 'notes'],
      ['../jeu-foire/', 'Peut-on prévoir le hasard ?', 'Prévoir', 'd’un lancer à la machine qui apprend', [[60, 60], [180, 72], [300, 84], [420, 96], [540, 108]], 'entonnoir', 'prevoir'],
      ['../jeu-gazette/', 'Un nombre peut-il mentir ?', 'Faire parler les nombres', 'd’un bâton dans un tableau au sondage', [[60, 126], [180, 112], [300, 84], [420, 56], [540, 28]], 'marches', 'gazette'],
      ['../jeu-chimie/', 'De quoi tout est-il fait ?', 'La matière', 'du verre de limonade au noyau', [[60, 60], [180, 100], [300, 60], [420, 100], [540, 60]], 'orbite', 'matiere'],
      ['../jeu-terre/', 'La Terre bouge-t-elle ?', 'Le temps long', 'd’une seconde à un milliard d’années', [[60, 132], [180, 122], [300, 100], [420, 66], [540, 30]], 'marches', 'terre'],
      ['../jeu-frise/', 'Et ailleurs, au même moment ?', 'Le fil du monde', 'du premier feu aux Nations unies', [[60, 110], [180, 50], [300, 120], [420, 40], [540, 90]], 'fil', 'frise'],
      ['../jeu-riviere/', 'Comment raconter la pluie ?', 'Raconter', 'du conteur au Nouveau Roman', [[60, 80], [180, 60], [300, 80], [420, 100], [540, 80]], 'onde', 'riviere'],
      ['../jeu-philo/', 'Est-ce que je rêve ?', 'Les grandes questions', 'd’un gâteau à la liberté', [[60, 120], [180, 70], [300, 104], [420, 54], [540, 40]], 'arbre', 'philo'],
      ['../jeu-regards/', 'Une pomme, est-ce toujours une pomme ?', 'Regarder', 'd’une main sur un rocher à l’arbre de Mondrian', [[60, 100], [180, 46], [300, 104], [420, 50], [540, 96]], 'fil', 'regards']],
    temps: ['La question', 'Essaie', 'Le mot', 'Et pourtant…', 'Tout au bout'],
    schemas: [
      { id: 'ajouter', nom: 'Ajouter', question: 'Peut-on additionner autre chose que des nombres ?', mot: 'Un groupe', forme: [[60, 112], [180, 52], [300, 112], [420, 52], [540, 88]], decor: 'fleches',
        etapes: [['reunir', 'Des coccinelles et des coccinelles : on les réunit, puis on les compte. Mais si on n’a rien à compter, peut-on encore additionner ?'],
          ['vecteurs', 'Voici deux flèches. On met l’une au bout de l’autre, et l’on obtient une nouvelle flèche. C’est leur somme !'],
          ['groupe', 'Sur l’horloge aussi, on ajoute, et on peut toujours défaire ce qu’on a fait. Quand tout peut se défaire ainsi, on appelle cela un groupe.'],
          ['fonctions', 'Une courbe n’est ni un nombre, ni une flèche. Et pourtant deux courbes s’additionnent, hauteur sur hauteur.'],
          ['espace', 'Flèches, courbes, images : tout cela s’ajoute et s’étire avec les mêmes règles. C’est un espace vectoriel. Ce qu’on y découvre une fois sert partout !']],
        suite: [['schema.html', 'Groupe, anneau, corps, espace'], ['../cartes/objets.html#groupe', 'Le groupe en 3D']] },
      { id: 'multiplier', nom: 'Multiplier', question: 'Quand on multiplie, est-ce toujours plus grand ?', mot: 'Commutatif', forme: [[52, 124], [160, 114], [280, 100], [406, 82], [538, 62]], decor: 'carres',
        etapes: [['paquets', 'Trois paquets de quatre, cela fait beaucoup plus que quatre. On dirait que multiplier agrandit toujours… Tu paries ?'],
          ['aire', 'Regarde ce rectangle : trois dixièmes, fois quatre dixièmes. Le résultat est plus petit que les deux ! Multiplier par un nombre plus petit que un, c’est ne prendre qu’un morceau.'],
          ['tourner', 'Tourne le potager : les rangées deviennent des colonnes, et il y a autant de salades. L’ordre ne change rien. Le mot savant : la multiplication est commutative.'],
          ['complexes', 'Et pourtant, il existe des nombres avec lesquels multiplier, c’est tourner. On les appelle les nombres complexes.'],
          ['composer', 'Tout au bout, on multiplie des gestes : tourner, puis étirer. Cette fois, l’ordre compte ! Ce qu’on croyait toujours vrai ne l’est plus.']],
        suite: [['../jeu-potager/', 'Le potager'], ['../jeu-tables/', 'Les tables']] },
      { id: 'trouver', nom: 'Trouver l’inconnue', question: 'Comment trouver un nombre caché sans deviner ?', mot: 'Une équation', forme: [[60, 126], [180, 104], [300, 80], [420, 56], [540, 34]], decor: 'marches',
        etapes: [['equilibre', 'La balance est droite : les deux côtés pèsent pareil. Si l’on enlève la même chose des deux côtés, que se passe-t-il ?'],
          ['lettres', 'On ne connaît pas un nombre ? On lui donne un nom, a ou b. On peut déjà calculer avec, sans savoir combien il vaut.'],
          ['equation', 'Une égalité avec un nombre à trouver, c’est une équation. On ne devine pas : on défait, geste après geste, et le nombre sort tout seul.'],
          ['systeme', 'Et pourtant, avec deux nombres cachés, une seule égalité ne suffit pas. Il en faut une deuxième : la réponse est là où les deux droites se croisent.'],
          ['matrices', 'Et avec mille nombres cachés ? On range tous les nombres dans un tableau, une matrice, et l’on calcule avec le tableau entier.']],
        suite: [['../jeu-algebre/', 'La balance mystère']] },
      { id: 'tomber', nom: 'Tomber', question: 'Pourquoi la Lune ne tombe-t-elle pas ?', mot: 'La force', forme: [[62, 118], [166, 58], [300, 36], [434, 58], [538, 118]], decor: 'orbite',
        etapes: [['pousser', 'Pour faire bouger le chariot, il faut le pousser ou le tirer. Et la Lune, là-haut, qui la tire ?'],
          ['aimants', 'Approche les aimants. Ils s’attirent sans se toucher ! On peut donc tirer de loin.'],
          ['fleches', 'Ce qui pousse ou ce qui tire s’appelle une force. On la dessine par une flèche : plus la force est grande, plus la flèche est longue.'],
          ['gravitation', 'Surprise : la Lune tombe ! Elle tombe sans arrêt vers la Terre. Mais elle avance si vite de côté qu’elle la manque toujours.'],
          ['generale', 'Einstein a une autre idée : la gravité ne serait pas une force. Ici, deux voyageurs partent tout droit et se rapprochent quand même, parce que le sol est courbe.']],
        suite: [['../jeu-3d-fusee/', 'La fusée'], ['../jeu-planetes/', 'Les planètes']] },
      { id: 'sonner', nom: 'Sonner bien ensemble', question: 'Pourquoi deux notes vont-elles bien ensemble ?', mot: 'Un intervalle', forme: [[60, 80], [180, 40], [300, 80], [420, 120], [540, 80]], decor: 'onde',
        etapes: [['hertz', 'Un son, c’est quelque chose qui vibre. Plus cela vibre vite, plus le son est aigu. Mais pourquoi deux sons s’entendent-ils bien ?'],
          ['fourier', 'Une note n’est jamais toute seule : c’est une addition de vagues. Ajoute-les une par une, et regarde le dessin changer.'],
          ['rapports', 'Pendant qu’une note vibre deux fois, l’autre vibre trois fois : elles se retrouvent souvent. La distance entre deux notes s’appelle un intervalle. Celui-ci est la quinte.'],
          ['comma', 'De quinte en quinte, on trouve toutes les notes, et l’on devrait revenir au départ. Et pourtant non : le cercle ne se ferme jamais tout à fait !'],
          ['douzieme', 'Alors, sur le piano, on triche un tout petit peu : on fait douze pas exactement égaux. Seule l’octave reste parfaite. Les autres sont presque justes, et l’oreille s’en contente !']],
        suite: [['../jeu-son/', 'Le labo des sons'], ['../jeu-instruments/', 'Le kiosque des instruments']] }
    ]
  };
})();
