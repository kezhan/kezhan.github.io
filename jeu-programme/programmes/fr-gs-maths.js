/* Mathématiques, grande section de maternelle, France (même forme que fr-cp-maths.js) : les objectifs « à partir de 5 ans » du programme de cycle 1.
 * Le texte entier n'a pas pu être ouvert depuis cette session : toutes les lignes viennent d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vus ; ce n'est pas une citation.
 * oral : rien à lire. La voix dit tout, les lignes se choisissent sur un dessin, et il n'y a pas de contrôle noté. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-gs-maths', pays: 'France', classe: 'Grande section', matiere: 'Mathématiques', oral: true,
  carte: { dit: 'Tout se dit à voix haute. On compte jusqu’à dix, on compare, on joue avec les formes.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><path fill="#f7cda6" stroke="#8a5a3a" stroke-width="2" stroke-linejoin="round" d="M27 57c-5-7-13-15-15-20-1-4 4-6 7-3l6 6-3-23c0-5 6-6 7-1l3 16 1-21c0-5 7-5 7 0l1 21 4-18c1-5 8-4 7 1l-3 20 5-10c2-4 8-2 7 3-2 8-5 20-10 29z"/><g fill="#e2543b"><circle cx="68" cy="10" r="4.500"/><circle cx="68" cy="22" r="4.500"/><circle cx="68" cy="34" r="4.500"/><circle cx="68" cy="46" r="4.500"/></g><circle cx="9" cy="14" r="4.500" fill="#2f8fd0"/></svg>' },
  suite: 'Le langage de la grande section a sa page à lui. La suite des mathématiques est au CP.',
  source: { titre: 'Programme d’enseignement pour l’acquisition des premiers outils mathématiques du cycle 1, annexe 2 du Bulletin officiel n° 41 du 31 octobre 2024',
    url: 'https://www.education.gouv.fr/sites/default/files/document/Annexe%202%20%E2%80%93%20Programme%20d%E2%80%99enseignement%20pour%20l%E2%80%99acquisition%20des%20premiers%20outils%20math%C3%A9matiques%20du%20cycle%201-403815.pdf' },
  parties: [
    { nom: 'Découvrir les nombres', dessin: 'nombres', extrait: true, lignes: [
      ['compter', 'Combien y en a-t-il ?', 'Dénombrer une collection d’objets (jusqu’à dix, voire au-delà).', 'compterG', 'jeu-train', 'Compte les marches d’un escalier en montant, une par une. Combien y en a-t-il ?'],
      ['construire', 'Remplir le panier', 'Constituer une collection d’un cardinal donné (jusqu’à dix, voire au-delà).', 'construireG', '', 'Mets la table : une assiette, un verre et une cuillère pour chaque personne. En manque-t-il ?'],
      ['comparer', 'Où y en a-t-il le plus ?', 'Comparer des quantités.', 'comparerG', '', 'Prends une poignée de haricots, un grand aussi. Qui en a le plus ? Comptez pour vérifier.'],
      ['composer', 'Le gobelet qui cache', 'À relire dans le texte officiel : composer et décomposer des nombres inférieurs ou égaux à dix.', 'composerG', 'jeu-train', 'Cache quelques billes sous un gobelet, parmi dix. Un grand devine combien sont cachées. Puis échangez.'],
      ['suivant', 'Un de plus, un de moins', 'À relire dans le texte officiel : comprendre que toute quantité s’obtient en ajoutant un à la quantité précédente.', 'unplusG', '', 'Construis une tour de briques. Dis le nombre chaque fois que tu poses une brique, puis en les enlevant.'],
      ['chiffres', 'Les nombres écrits', 'À relire dans le texte officiel : associer une quantité, le nom du nombre et son écriture en chiffres, jusqu’à dix.', 'chiffresG', 'jeu-lettres', 'Dans la rue, cherche les nombres de un à dix : sur les portes, les bus, les panneaux.'],
      ['rangement', 'Premier, deuxième, dernier', 'À relire dans le texte officiel : repérer le rang d’un objet dans une suite ordonnée.', 'rangG', '', 'Fais une course de petites voitures. Laquelle arrive première ? Et la troisième ?'],
      ['piste', 'Avancer sur la piste', 'À relire dans le texte officiel : déterminer l’effet d’un déplacement sur une position, par exemple sur une piste de jeu.', 'deplacerG', '', 'Joue à un jeu de l’oie. Avant de bouger ton pion, montre la case où il va arriver.'] ] },
    { nom: 'Les petits problèmes', dessin: 'problemes', extrait: true, lignes: [
      ['ensemble', 'Tous ensemble', 'À relire dans le texte officiel : déterminer le tout ou une partie dans un problème de parties-tout.', 'partiesG', '', 'Mets des fruits de deux sortes dans une coupe. Combien de chaque sorte ? Et combien en tout ?'],
      ['avantapres', 'Que s’est-il passé ?', 'Déterminer la quantité d’objets ayant été ajoutée ou retirée à une collection.', 'transformerG', '', 'Pose six bouchons. Ferme les yeux : un grand en enlève. Combien en a-t-il pris ?'],
      ['partager', 'Partager les pommes', 'À relire dans le texte officiel : résoudre des problèmes de partage et de groupement.', 'partagerG', 'jeu-fractions', 'Partage des biscuits entre toutes les personnes de la maison. Chacun en a-t-il autant ?'] ] },
    { nom: 'Les solides et les formes', dessin: 'solides', extrait: true, lignes: [
      ['solidesgs', 'Boule, cube, cylindre', 'À relire dans le texte officiel : reconnaitre et décrire des solides simples (cube, pavé, boule, cylindre, cône, pyramide).', 'solidesG', 'jeu-3d-cubes', 'Cherche dans la cuisine une boule, un cylindre et un pavé. Lesquels roulent ?'],
      ['formesgs', 'Triangle, disque, carré', 'À relire dans le texte officiel : reconnaitre, trier et classer des formes planes, sans tenir compte de la couleur, de la taille ni de l’orientation.', 'formesG', 'jeu-formes', 'Dehors, cherche des triangles et des disques : panneaux, fenêtres, roues.'],
      ['modele', 'Tout à fait pareil', 'Reproduire des assemblages de solides ou de formes planes.', 'assemblerG', 'jeu-formes', 'Un grand construit un petit modèle avec cinq briques. Refais exactement le même à côté.'] ] },
    { nom: 'Les grandeurs', dessin: 'mesures', extrait: true, lignes: [
      ['longueurs', 'Du plus court au plus long', 'À relire dans le texte officiel : ordonner jusqu’à cinq objets selon leur longueur.', 'longueurG', 'jeu-mesures', 'Range cinq bâtons ou cinq cuillères, du plus court au plus long. Aligne-les bien d’un côté.'],
      ['pareillong', 'Aussi long que', 'À relire dans le texte officiel : produire un objet rectiligne de même longueur qu’un objet donné.', 'memelongueurG', 'jeu-mesures', 'Coupe une ficelle aussi longue que ton bras. Qu’est-ce qui a la même longueur chez toi ?'],
      ['lourds', 'Le plus lourd', 'Ordonner les masses de trois objets.', 'masseG', 'jeu-mesures', 'Prends un objet dans chaque main. Lequel est le plus lourd ? Un gros objet peut être léger !'],
      ['aussilourd', 'Aussi lourd que', 'À relire dans le texte officiel : reconnaitre l’égalité de deux masses.', 'egalG', 'jeu-mesures', 'Fais une balance avec un cintre et deux sacs pareils. Peux-tu la mettre bien droite ?'] ] },
    { nom: 'Les suites', dessin: 'motifs', extrait: true, lignes: [
      ['motifs', 'Qu’est-ce qui vient après ?', 'Prolonger l’amorce d’un motif répétitif et verbaliser la règle de prolongement utilisée.', 'motifG', 'jeu-logique', 'Invente une suite avec ton corps : tape, tape, saute. Un grand la continue.'],
      ['erreur', 'Trouver l’erreur', 'Reconnaitre un motif répétitif à ses régularités.', 'intrusG', 'jeu-codes', 'Fais un collier de perles qui se répète, avec une erreur. Qui va la trouver ?'],
      ['traduire', 'La même suite autrement', 'Transcrire un motif visuel simple en utilisant des symboles différents de ceux qui le composent.', 'transcrireG', 'jeu-logique', 'Fais une suite avec des fourchettes et des cuillères. Refais-la avec des feuilles et des cailloux.'],
      ['grandir', 'Les tours qui grandissent', 'À relire dans le texte officiel : reproduire et compléter un motif évolutif à partir du motif de base et d’une règle d’évolution.', 'evolutifG', 'jeu-logique', 'Fais un escalier de briques : une, puis deux, puis trois. Jusqu’où peux-tu aller ?'] ] }
  ]
});
