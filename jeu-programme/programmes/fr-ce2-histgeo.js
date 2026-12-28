/* Histoire-géographie, CE2, France : le programme de cycle 2 de 2026, prévu au CE2 pour la rentrée 2027 (jusque-là, le précédent).
 * Le texte entier n'a pas pu être ouvert d'ici : tout vient d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vérifiés ; ce n'est jamais une citation.
 * histoires : la petite histoire vraie qui se lit à la fin d'une ligne, et où la suivre. suite : ce que le cahier ne travaille pas encore. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-ce2-histgeo', pays: 'France', classe: 'CE2', matiere: 'Histoire-géographie', max: 10000, dessins: true,
  carte: { dit: 'Des grottes peintes à la Gaule romaine, puis les fleuves de France.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><g fill="none" stroke="#1d2342" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><g transform="translate(-2 5)"><path d="M3 43q1-34 21-34t21 34z" fill="#7f8aa3"/><path d="M14 43q0-20 10-20t10 20z" fill="#1d2342"/></g><g transform="translate(36 10) scale(.92)"><rect x="3" y="9" width="42" height="6" fill="#f4cda0"/><path d="M3 15h42v28h-6V30q0-6-6-6t-6 6v13h-6V30q0-6-6-6t-6 6v13H3z" fill="#f4cda0"/></g></g></svg>' },
  source: { titre: 'Programme d’histoire-géographie du cycle 2, arrêté du 22 avril 2026, Bulletin officiel n° 22 du 28 mai 2026',
    url: 'https://www.education.gouv.fr/bo/2026/Hebdo22/MENE2608631A' },
  suite: 'Au CE2, ce programme s’applique à la rentrée 2027. La visite d’un musée ou d’un site se fait en vrai.',
  histoires: {
    paleoH: ['En septembre 1940, quatre jeunes descendent dans un trou, près de Montignac : c’est la grotte de Lascaux ! Le plus grand, Marcel Ravidat, a 18 ans. Et son chien Robot ? On l’a beaucoup raconté, mais ce n’est pas certain.', '../jeu-origines/', 'La malle aux petites histoires'],
    neoH: ['« Menhir » est un mot venu du breton : « men » veut dire pierre, et « hir » veut dire long. Une longue pierre ! Personne ne sait au juste pourquoi on en a dressé près de trois-mille à Carnac.', '../jeu-frise/', 'La grande frise du monde'],
    antiquiteH: ['« Alphabet » vient des deux premières lettres des Grecs : alpha et bêta. Comme si nous disions « l’abé » ! Les Grecs avaient eux-mêmes emprunté leurs lettres aux Phéniciens, de grands marins.', '../jeu-mythes/', 'Le théâtre des mythes'],
    romeH: ['« Juillet » vient de Jules César, et « aout » de l’empereur Auguste. Les Romains ont donné leurs noms à deux mois, et nous les disons encore deux-mille ans après.', '../jeu-calendrier/', 'La ronde du temps'],
    gauleH: ['Paris s’appelait Lutèce. Le peuple gaulois qui vivait là s’appelait les Parisii. Vers le 4e siècle, on a peu à peu donné à la ville le nom de son peuple : Paris !', '../jeu-metro/', 'Le métro des explorateurs']
  },
  parties: [
    { nom: 'La Préhistoire', dessin: 'temps', extrait: true, lignes: [
      ['paleoH', 'Au temps des grottes', 'À relire dans le texte officiel : découvrir la vie des humains du Paléolithique.', 'paleoH', 'jeu-origines', 'Pose ta main sur une feuille et tamponne de la peinture autour. Comparez vos mains en famille.'],
      ['neoH', 'Les premiers paysans', 'À relire dans le texte officiel : comprendre ce qui change au Néolithique : cultiver, élever, s’installer.', 'neoH', 'jeu-potager', 'Écrase quelques grains de blé ou de riz entre deux cailloux propres. Combien de temps pour une cuillère ?']
    ] },
    { nom: 'L’Antiquité', dessin: 'frise', extrait: true, lignes: [
      ['antiquiteH', 'Écrire et bâtir', 'À relire dans le texte officiel : situer l’Antiquité et ses grandes civilisations.', 'antiquiteH', 'jeu-3d-egypte', 'Grave un message dans de la pâte à modeler avec un bâton, comme sur une tablette d’argile.'],
      ['romeH', 'Vivre à Rome', 'À relire dans le texte officiel : découvrir la vie dans l’Empire romain.', 'romeH', 'jeu-frise', 'Colle de petits carrés de papier de couleur, bien serrés : voilà une mosaïque.'],
      ['gauleH', 'La Gaule romaine', 'À relire dans le texte officiel : décrire la Gaule avant et après la conquête romaine.', 'gauleH', 'jeu-frise', 'Avec un adulte, cherche une trace romaine près de chez toi : une route droite, un musée, un nom de ville.']
    ] },
    { nom: 'La France', dessin: 'espace', extrait: true, lignes: [
      ['fleuvesH', 'Les fleuves', 'À relire dans le texte officiel : situer les grands fleuves français.', 'fleuvesH', 'jeu-france', 'Trouve le nom du cours d’eau le plus proche. Suis-le sur une carte jusqu’à la mer.'],
      ['reliefsH', 'Les montagnes', 'À relire dans le texte officiel : situer les grands massifs de France.', 'reliefsH', 'jeu-france', 'Froisse une feuille, déplie-la un peu, et mouille-la de gouttes : où l’eau descend-elle ?'],
      ['paysagesH', 'Les paysages', 'À relire dans le texte officiel : décrire les grands paysages : littoral, montagne, campagne, ville, désert.', 'paysagesH', 'jeu-france', 'Dessine ce que tu vois par la fenêtre. Colorie en vert le naturel, en rouge ce que des gens ont bâti.']
    ] }
  ]
});
