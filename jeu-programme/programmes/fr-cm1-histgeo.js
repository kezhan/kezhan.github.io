/* Histoire-géographie, CM1, France : le programme de cycle 3 de 2026, en vigueur au CM1 depuis la rentrée 2026.
 * Le texte entier n'a pas pu être ouvert d'ici : tout vient d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vérifiés ; ce n'est jamais une citation.
 * histoires : la petite histoire vraie qui se lit à la fin d'une ligne, et où la suivre. suite : ce que le cahier ne travaille pas encore. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-cm1-histgeo', pays: 'France', classe: 'CM1', matiere: 'Histoire-géographie', max: 1000000, dessins: true,
  carte: { dit: 'Villages, rois, voyages, 1789, et vivre ailleurs dans le monde.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><g fill="none" stroke="#1d2342" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><g transform="translate(-2 5)"><path d="M6 43V14h4v4h4v-4h4v8h12v-8h4v4h4v-4h4v29z" fill="#b4bccd"/><path d="M19 43V33q5-7 10 0v10z" fill="#a86f3c"/></g><g transform="translate(36 10) scale(.92)"><path d="M4 32h40q-3 11-10 11H13Q6 43 4 32z" fill="#a86f3c"/><path d="M24 32V4M12 32V12M35 32V12" fill="none" stroke="#a86f3c"/><path d="M16 8q8 5 16 0v16q-8 4-16 0z" fill="#ffffff"/><path d="M24 10v13M17 16h14" fill="none" stroke="#e8504a" stroke-width="2.4"/></g></g></svg>' },
  source: { titre: 'Programme d’histoire-géographie du cycle 3, arrêté du 22 avril 2026, Bulletin officiel n° 22 du 28 mai 2026',
    url: 'https://www.education.gouv.fr/bo/2026/Hebdo22/MENE2608631A' },
  suite: 'Le programme demande aussi d’étudier des documents en classe et de raconter par écrit : le cahier n’en montre que quelques-uns.',
  histoires: {
    villageH: ['Au Moyen Âge, un vilain n’était pas méchant ! Le mot vient du latin « villa », la ferme : c’était un paysan. À force d’être dit avec mépris par des nobles et des gens de la ville, il a pris son sens d’aujourd’hui.', '../jeu-histoire/', 'La machine à remonter le temps'],
    roisH: ['En 1539, à Villers-Cotterêts, François Ier ordonne que les actes de justice soient écrits en français, et non plus en latin. Cette règle compte encore. Mais presque tous parlaient alors une autre langue de leur région.', '../jeu-frise/', 'La grande frise du monde'],
    explorerH: ['En 1507, à Saint-Dié, dans les Vosges, des savants dessinent une grande carte. Ils nomment la terre nouvelle « America », d’après Amerigo Vespucci. Colomb, lui, croyait être arrivé en Asie.', '../jeu-frise/', 'La grande frise du monde'],
    an1789H: ['En 1791, Olympe de Gouges réécrit la Déclaration : « La femme nait libre et demeure égale à l’homme en droits. » On ne l’écoute pas. Elle est condamnée à mort en 1793, pour ses écrits politiques.', '../jeu-regards/', 'L’atelier des mille regards'],
    mangerH: ['Le sandwich porte le nom d’un comte anglais du 18e siècle. On dit qu’il en mangeait pour ne pas quitter sa table de jeu. Un seul voyageur l’a raconté, peut-être pour se moquer : l’histoire n’est pas sure.', '../jeu-cuisine/', 'Les petits chefs du monde'],
    bougerH: ['« Métro » est un mot coupé ! À Londres, dès 1863, un train passe sous la ville : le Metropolitan Railway. Paris ouvre son « chemin de fer métropolitain » en 1900. C’était trop long à dire : métro !', '../jeu-metro/', 'Le métro des explorateurs'],
    internetH: ['En 1971, Ray Tomlinson envoie le premier courriel entre deux ordinateurs posés dans la même pièce. Il choisit le signe @ pour séparer le nom et la machine. Et le message ? Il l’a oublié !', '../jeu-internet/', 'L’internet malin']
  },
  parties: [
    { nom: 'Le Moyen Âge', dessin: 'temps', extrait: true, lignes: [
      ['villageH', 'Au village', 'À relire dans le texte officiel : décrire la vie des paysans et du seigneur, entre le 11e et le 13e siècle.', 'villageH', 'jeu-histoire', 'Partage dix biscuits : un pour l’Église, trois pour le seigneur. Que reste-t-il au paysan ?'],
      ['chateauH', 'Châteaux et villes', 'À relire dans le texte officiel : découvrir les châteaux, les villes et les cathédrales.', 'chateauH', 'jeu-3d-chateau', 'Bâtis un pont-levis avec du carton et deux ficelles. Comment le relever sans se fatiguer ?']
    ] },
    { nom: 'Rois et voyages', dessin: 'frise', extrait: true, lignes: [
      ['roisH', 'Trois rois', 'À relire dans le texte officiel : comprendre comment le pouvoir du roi change, de François Ier à Louis XIV.', 'roisH', 'jeu-frise', 'Fais deux portraits de toi : l’un très puissant, l’autre tout simple. Qu’as-tu changé ?'],
      ['explorerH', 'Les grands voyages', 'À relire dans le texte officiel : situer les voyages des Européens et leurs conséquences pour les autres peuples.', 'explorerH', 'jeu-3d-globe', 'Dans la cuisine, cherche cinq aliments venus d’Amérique : tomate, maïs, cacao…'],
      ['an1789H', 'L’année 1789', 'À relire dans le texte officiel : raconter l’année 1789 et la Déclaration des droits.', 'an1789H', 'jeu-frise', 'En famille, écrivez trois droits et trois devoirs pour la maison. Votez pour chacun.']
    ] },
    { nom: 'Vivre dans le monde', dessin: 'espace', extrait: true, lignes: [
      ['mangerH', 'Se nourrir', 'À relire dans le texte officiel : comparer les façons de se nourrir et suivre le trajet des aliments.', 'mangerH', 'jeu-3d-globe', 'Lis cinq étiquettes de fruits ou de légumes. De quels pays viennent-ils ? Cherche-les sur le globe.'],
      ['inegalH', 'Les inégalités', 'À relire dans le texte officiel : comprendre l’inégal accès à l’eau, à la santé et à l’école.', 'inegalH', 'jeu-regards', 'Porte un seau d’eau à moitié plein sur vingt mètres. Combien en faudrait-il pour une douche ?'],
      ['bougerH', 'Se déplacer', 'À relire dans le texte officiel : décrire ses déplacements et ceux des autres.', 'bougerH', 'jeu-metro', 'Pendant une semaine, note chaque trajet : à pied, à vélo, en bus, en voiture. Fais-en un graphique.'],
      ['internetH', 'Internet', 'À relire dans le texte officiel : comprendre comment Internet relie le monde, et pour qui.', 'internetH', 'jeu-internet', 'Avec un adulte, cherche une même information sur trois sites. Disent-ils la même chose ?']
    ] }
  ]
});
