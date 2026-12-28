/* « Les grandes cartes » : une carte simple par matière. Voir l'ensemble, relier, approfondir. Aucun calcul ici, seulement ce qui se lit.
 * UNE CARTE : { id, nom, forme: 'etoile' | 'ruban' | 'double', coeurs: [[nom, image, couleur]], branches }. Trois à cinq branches par cœur.
 * UNE BRANCHE : [clé, un mot, image, couleur, la phrase, ses idées, cœur (0, 1, ou 2 : les deux)].
 * UNE IDÉE : [clé, son nom, image, la phrase, où l'on fait l'expérience, ses « et pourquoi ? », le pays à montrer].
 * UN POURQUOI : [la question, la réponse, une mauvaise réponse ('' : on cherche tout haut, puis on ouvre), la source si c'est un fait].
 * UNE IMAGE : c: cartes/images, f: jeu-frise/images, t: univers/temps, s: signes.js, a: jeux/apercus, g: un continent ou un pays sur le globe, m: grandes-cartes-images.js.
 * UN PONT : [une idée, une idée d'une autre matière, la question, la bonne réponse, une mauvaise, pourquoi elles tiennent ensemble]. Trois ponts par planche, sans qu'un autre lien soit aussi bon.
 * Ce qui n'a pas de source écrite ici est dit dans outils-jeux/sources.md, « Les grandes cartes ». node univers/verifier-cartes.js contrôle tout. */
(function (racine) {
  'use strict';
  var N = '../jeu-notions/#', F = '../jeu-frise/#', X = '../jeu-experiences/#', K = '../jeu-chimie/#', S = '../jeu-son/#', P = '../jeu-pomme/#', T = '../jeu-terre/#', O = '../jeu-origines/#', J = '../jeu-';
  var CARTES = [
    { id: 'geo', nom: 'Le monde', titre: 'Géographie', forme: 'etoile', dit: 'Voici le monde entier. Cinq grandes terres habitées. Laquelle ouvres-tu ?', coeurs: [['Le monde', 'm:monde', '#2f8fd0']],
      plus: ['Pourquoi cinq ?', 'C’est un choix. Ailleurs, on en compte six ou sept. L’Antarctique existe aussi : personne n’y habite toute sa vie.', 'https://en.wikipedia.org/wiki/Continent'], branches: [
      ['amerique', 'Amérique', 'g:Amérique', '#e2643b', 'Une terre toute en longueur, du froid du nord au froid du sud.', [
        ['mexique', 'Mexique', 'f:teosinte', 'Le maïs vient d’ici. Au début, c’était une herbe.', F + 'graine', [
          ['Comment une herbe devient-elle du maïs ?', 'On sème les plus beaux grains, chaque année. Des milliers d’années plus tard, l’épi est énorme.', 'On l’arrose beaucoup, et elle grandit. En un seul été, l’épi devient énorme.', 'https://pmc.ncbi.nlm.nih.gov/articles/PMC2664021'],
          ['Et pourquoi cela marche-t-il ?', 'Les petits ressemblent à leurs parents. Un gros épi donne plus souvent de gros épis.', '']], 'Mexique'],
        ['perou', 'Pérou', 't:machu', 'Une ville de pierre, haut dans la montagne : Machu Picchu.', J + 'musee/#machu', [
          ['Pourquoi les murs tiennent-ils ?', 'Les pierres sont taillées pour s’emboîter. Presque rien ne les colle.', 'Les pierres sont collées avec un ciment très dur.', 'https://www.history.com/articles/machu-picchu-construction'],
          ['Et pourquoi construire si haut ?', 'C’était sans doute une maison du grand roi inca, loin de la ville. On cherche encore.', '', 'https://whc.unesco.org/en/list/274']], 'Pérou'],
        ['bresil', 'Brésil', 'g:Brésil', 'La plus grande partie de la forêt d’Amazonie pousse ici.', T + 'goutte', [
          ['Pourquoi y pleut-il autant ?', 'Les arbres boivent par les racines et rendent l’eau à l’air. La forêt aide à faire sa pluie.', 'La forêt est au bord de la mer. Toute la pluie vient des vagues.', 'https://www.jpl.nasa.gov/news/new-study-shows-the-amazon-makes-its-own-rainy-season'],
          ['Et si l’on coupe les arbres ?', 'Moins d’eau monte dans l’air, et il pleut moins. Même loin de la forêt.', '', 'https://www.discoverwildlife.com/environment/amazon-rainforest-aerial-rivers']], 'Brésil']]],
      ['europe', 'Europe', 'g:Europe', '#3f6fd8', 'Une petite terre, avec beaucoup de pays.', [
        ['france', 'France', 'g:France', 'Les Alpes sont pointues. Le Massif central est rond.', T + 'plaques', [
          ['Pourquoi les Alpes sont-elles si hautes ?', 'L’Afrique et l’Europe se poussent. Le sol s’est plissé, et il monte encore un peu.', 'Ce sont d’anciens volcans. La lave s’est empilée, couche après couche.', 'https://www.futura-sciences.com/planete/questions-reponses/alpes-sont-formees-alpes-16171/'],
          ['Et pourquoi d’autres sont-elles rondes ?', 'Elles sont bien plus vieilles. La pluie, le gel et le vent les usent depuis très longtemps.', '']], 'France'],
        ['grece', 'Grèce', 'f:ostrakon', 'À Athènes, on votait déjà il y a 2 500 ans.', F + 'vote', [
          ['Tout le monde votait-il ?', 'Non. Seulement les hommes citoyens : ni les femmes, ni les esclaves, ni les étrangers.', 'Oui. Tous les habitants : les femmes, les hommes, et même les esclaves.', 'https://www.worldhistory.org/Athenian_Democracy/'],
          ['Et pourquoi écrire sur un pot cassé ?', 'Un bout de pot ne coûte rien. On y écrivait le nom de celui qui devait quitter la ville.', '', 'https://www.worldhistory.org/Ostracism/']], 'Grèce'],
        ['luxembourg', 'Luxembourg', 'g:Luxembourg', 'Ce petit pays a commencé par un château sur un rocher.', J + '3d-chateau/', [
          ['Pourquoi sur un rocher ?', 'De haut, on voit venir de loin. Et c’est difficile à attaquer.', 'La terre y est très bonne. On y fait pousser beaucoup de blé.'],
          ['Et après le château ?', 'Des gens se sont installés autour. Une ville a grandi, puis un pays.', '', 'https://luxembourg.public.lu/en/society-and-culture/history/fondation-du-luxembourg.html']], 'Luxembourg']]],
      ['asie', 'Asie', 'g:Asie', '#e0a21b', 'La plus grande de toutes. Plus de la moitié des humains y vivent.', [
        ['chine', 'Chine', 't:papier', 'Le papier de ton cahier vient de Chine.', F + 'papier', [
          ['Avec quoi le fabriquait-on ?', 'De l’écorce et de vieux chiffons, mélangés à l’eau, puis séchés en feuilles.', 'Des feuilles d’arbre très larges, séchées au soleil, puis cousues.', 'https://content.lib.washington.edu/historicalbookartsweb/paper.html'],
          ['Et pourquoi a-t-il fait le tour du monde ?', 'Il est léger, et moins cher que la soie. De ville en ville, tout le monde en a voulu.', '', 'https://content.lib.washington.edu/historicalbookartsweb/paper.html']], 'Chine'],
        ['inde', 'Inde', 'g:Inde', 'En Inde, on a écrit les règles d’un nombre étrange, qui ne compte rien.', O + 'chiffres', [
          ['Pourquoi écrire « rien » ?', 'Sans lui, 205 et 25 se confondent. Il garde la place vide.', 'Pour faire joli. On peut l’enlever sans rien changer.', 'https://mathshistory.st-andrews.ac.uk/Biographies/Brahmagupta/'],
          ['Et pourquoi dit-on « chiffres arabes » ?', 'Ils sont nés en Inde. Les savants du monde arabe les ont fait connaître à l’Europe.', '', 'https://dictionary.obspm.fr/terms/zero']], 'Inde'],
        ['japon', 'Japon', 'g:Japon', 'Au Japon, la terre tremble très souvent.', T + 'faille', [
          ['Pourquoi là, et pas partout ?', 'La surface de la Terre est en morceaux, les plaques. Sous le Japon, quatre se rencontrent.', 'Les îles flottent sur la mer. Quand il y a des vagues, elles bougent.', 'https://www.livescience.com/56973-why-so-many-big-earthquakes-strike-japan.html'],
          ['Et pourquoi d’un seul coup ?', 'Les plaques se coincent et se tendent comme un ressort. Puis elles lâchent.', '', 'https://www.cbsnews.com/news/why-do-so-many-earthquakes-strike-japan']], 'Japon']]],
      ['oceanie', 'Océanie', 'g:Océanie', '#8a5bd0', 'Des milliers d’îles, dans le plus grand océan.', [
        ['australie', 'Australie', 't:australie', 'Des gens vivent ici depuis 50 000 ans, peut-être plus.', J + '3d-globe/', [
          ['Comment sont-ils venus ?', 'Par la mer ! Même quand l’eau était plus basse, il restait un bras de mer à traverser.', 'À pied ! La mer était si basse qu’on marchait jusque-là sans se mouiller.', 'https://www.washington.edu/news/2017/07/19/artifacts-suggest-humans-arrived-in-australia-earlier-than-thought/'],
          ['Et pourquoi l’eau était-elle plus basse ?', 'Il faisait bien plus froid. Beaucoup d’eau était de la glace, posée sur la terre.', '', 'https://reporter.anu.edu.au/all-stories/study-finds-most-likely-route-of-first-humans-into-australia']], 'Australie'],
        ['zelande', 'Nouvelle-Zélande', 't:pirogue', 'La dernière grande terre que des humains ont trouvée.', F + 'etoiles', [
          ['Comment trouver son chemin sans boussole ?', 'Avec les étoiles, les vagues et les oiseaux. Chaque étoile se lève toujours au même endroit.', 'En restant toujours près de la côte. On ne perdait jamais la terre de vue.', 'https://teara.govt.nz/en/when-was-new-zealand-first-settled'],
          ['Et pourquoi au même endroit ?', 'C’est la Terre qui tourne, toujours pareil. Vues d’ici, les étoiles défilent.', '']], 'Nouvelle-Zélande'],
        ['pacifique', 'Le Pacifique', 'c:baleine-bleue', 'Cet océan est plus grand que toutes les terres réunies.', J + '3d-globe/', [
          ['Pourquoi la mer est-elle salée ?', 'La pluie use les roches. Les rivières portent un peu de sel à la mer, et il y reste.', 'Les poissons et les algues fabriquent le sel, et il se mélange à l’eau.', 'https://oceanservice.noaa.gov/facts/whysalty.html'],
          ['Et pourquoi y reste-t-il ?', 'Le Soleil fait partir l’eau dans l’air. Le sel, lui, ne s’envole pas.', '', 'https://www.usgs.gov/water-science-school/science/why-ocean-salty']], 'Fidji']]],
      ['afrique', 'Afrique', 'g:Afrique', '#2f9d63', 'Tous les humains ont des ancêtres ici.', [
        ['egypte', 'Égypte', 'c:pharaon', 'Presque tout le monde y vit près d’un seul fleuve, le Nil.', J + '3d-egypte/', [
          ['Pourquoi si près du fleuve ?', 'Autour, c’est le désert. Le Nil donne l’eau, et on peut y cultiver.', 'Il pleut beaucoup près du fleuve. Ailleurs, il fait trop froid.', 'https://www.cia.gov/the-world-factbook/about/archives/2023/countries/egypt'],
          ['Et le lien avec les pyramides ?', 'De l’eau, donc des champs. Des champs, donc de quoi nourrir des milliers d’ouvriers.', '', 'https://www.worldhistory.org/Great_Pyramid_of_Giza/']], 'Égypte'],
        ['mali', 'Mali', 'f:atlas', 'Un roi du Mali a traversé le désert avec tant d’or qu’on en parle encore.', F + 'or', [
          ['Pourquoi avait-il tant d’or ?', 'Il y avait des mines au sud. Des marchands traversaient le désert : de l’or contre du sel.', 'Des bateaux d’Europe apportaient l’or, et repartaient avec du sable.', 'https://www.worldhistory.org/article/1383/the-gold-trade-of-ancient--medieval-west-africa'],
          ['Et pourquoi vouloir du sel ?', 'Le corps en a besoin, et il garde la viande. Loin de la mer, il est rare, donc cher.', '', 'https://www.worldhistory.org/article/1383/the-gold-trade-of-ancient--medieval-west-africa']], 'Mali'],
        ['madagascar', 'Madagascar', 'g:Madagascar', 'Une île pleine d’animaux qui ne vivent nulle part ailleurs, comme les lémuriens.', J + '3d-globe/', [
          ['Pourquoi nulle part ailleurs ?', 'L’île est seule depuis des millions et des millions d’années. Ses animaux ont changé de leur côté.', 'On les a apportés en bateau d’Afrique, puis il n’en est plus resté là-bas.', 'https://evolution.berkeley.edu/evolibrary/news/091001_madagascar'],
          ['Et comment y sont-ils venus ?', 'Sans doute sur des radeaux de plantes, poussés par la mer. Personne ne l’a vu !', '', 'https://www.nationalgeographic.com/animals/article/madagascar-wildlife-lemurs-evolution-rafts']], 'Madagascar']]]] },

    { id: 'hist', nom: 'Le temps', titre: 'Histoire', forme: 'ruban', dit: 'Voici le ruban du temps, du plus ancien à toi. Quelle époque ouvres-tu ?', coeurs: [['Le temps', 'm:ruban', '#a3602c']],
      plus: ['Qui a coupé le ruban ?', 'Des historiens d’Europe, pour s’y retrouver. En Chine ou au Mexique, on coupe autrement. Et la Préhistoire est de très loin la plus longue !', 'https://laviedesidees.fr/L-histoire-a-la-decoupe'], branches: [
      ['prehistoire', 'Préhistoire', 'f:mains', '#a3602c', 'Avant l’écriture. C’est de très loin la plus longue.', [
        ['foyer', 'Le feu', 't:sapiens', 'Avec le feu, la nuit devient claire et chaude.', F + 'lumiere', [
          ['Qu’est-ce que le feu a changé ?', 'On cuit, on se réchauffe, on éloigne les bêtes. Et le soir, on reste ensemble.', 'On a pu fondre du fer tout de suite, et construire des villes.'],
          ['Et comment le sait-on ?', 'On retrouve la place des feux : des cendres, et des os brûlés, très vieux.', '']]],
        ['grotte', 'Les grottes', 't:grotte', 'Des gens ont peint des animaux, et posé leurs mains sur les murs.', J + 'dessin/', [
          ['Comment dessiner sa main ?', 'On la pose à plat, et on souffle de la couleur tout autour.', 'On la trempe dans la couleur, puis on l’appuie sur le mur.', 'https://archeologie.culture.gouv.fr/chauvet/en/node/5566'],
          ['Et pourquoi l’ont-ils fait ?', 'Personne ne le sait. C’était avant l’écriture : ils n’ont rien pu nous expliquer.', '']]],
        ['champs', 'Les champs', 't:champs', 'On sème, et on reste au même endroit.', J + 'potager/', [
          ['Pourquoi arrêter de voyager ?', 'Un champ, il faut l’attendre et le garder. On construit sa maison à côté.', 'Il n’y avait plus aucun animal à chasser. On ne pouvait plus partir.', 'https://www.livescience.com/archaeology/who-were-the-first-farmers'],
          ['Et qu’est-ce que cela change ?', 'On garde des réserves. Certains peuvent faire autre chose : des pots, des outils, des maisons.', '']]]]],
      ['antiquite', 'Antiquité', 'c:pharaon', '#d08a1e', 'L’écriture, et les premières grandes villes.', [
        ['ecriture', 'L’écriture', 'f:tablette', 'En Mésopotamie, on a d’abord écrit pour compter.', F + 'compte', [
          ['Compter quoi ?', 'Des moutons, du grain, de la bière. On notait qui avait donné quoi.', 'Les jours et les étoiles. On écrivait surtout des poèmes.', 'https://artsandculture.google.com/asset/the-first-writing-counting-beer-for-the-workers/fgF9ioy89DC2Uw'],
          ['Et pourquoi cela change-t-il tout ?', 'Un mot écrit reste. On peut lire quelqu’un qui est mort depuis des milliers d’années.', '']]],
        ['pyramide', 'La pyramide', 't:pyramide', 'Des blocs de pierre, empilés sans aucun moteur.', J + '3d-egypte/', [
          ['Comment bouger des pierres si lourdes ?', 'À beaucoup, sur des traîneaux et sur des pentes.', 'En les faisant rouler sur des chariots tirés par des chevaux.', 'https://www.worldhistory.org/Great_Pyramid_of_Giza/'],
          ['Et pourquoi si grand ?', 'C’est le tombeau d’un roi. Il devait durer toujours, et se voir de loin.', '', 'https://www.worldhistory.org/Great_Pyramid_of_Giza/']]],
        ['aqueduc', 'L’aqueduc', 't:aqueduc', 'Les Romains faisaient venir l’eau jusqu’en ville.', J + 'ponts/', [
          ['Comment l’eau avance-t-elle toute seule ?', 'Le canal descend un tout petit peu, tout du long. L’eau suit la pente.', 'Des hommes la poussent avec des pompes, tout le long du canal.', 'https://whc.unesco.org/fr/list/344/'],
          ['Et pourquoi des arcs ?', 'Dans un arc, les pierres se serrent. Plus on appuie dessus, plus elles se tiennent.', '']]]]],
      ['moyenage', 'Moyen Âge', 't:luxembourg', '#4d7f3a', 'Des châteaux, et des idées qui voyagent.', [
        ['chateau', 'Le château', 't:zimbabwe', 'Un château protège ceux qui vivent autour.', J + '3d-chateau/', [
          ['Pourquoi des murs en pierre ?', 'Les premiers châteaux étaient souvent en bois. Mais le bois pourrit, et il brûle.', 'Il n’y avait plus d’arbres. La pierre était plus vite posée que le bois.', 'https://www.worldhistory.org/trans/fr/1-17039/motte-castrale/'],
          ['Et pourquoi n’en construit-on plus ?', 'Les canons ont fini par casser les murs. Il a fallu se protéger autrement.', '']]],
        ['echecs', 'Les échecs', 't:echecs', 'Un jeu né en Inde, arrivé jusqu’en Europe.', J + 'echecs/', [
          ['Comment un jeu voyage-t-il ?', 'Avec les gens : de l’Inde à la Perse, puis au monde arabe, puis en Europe.', 'Chaque pays l’a inventé tout seul, au même moment, avec les mêmes pièces.', 'https://www.worldhistory.org/article/2793/the-history-of-chess/'],
          ['Et que change le voyage ?', 'Le nom des pièces ! En chemin, l’éléphant est devenu le fou.', '', 'https://www.worldhistory.org/article/2793/the-history-of-chess/']]],
        ['imprimer', 'Imprimer', 'f:jikji', 'En Corée, on imprime avec des lettres de métal.', F + 'imprimer', [
          ['Pourquoi des lettres séparées ?', 'On les range, on imprime, on les mélange, et on fait une autre page.', 'Pour écrire plus gros, et que tout le monde lise de plus loin.'],
          ['Et en Europe ?', 'Gutenberg le fait à son tour, vers 1455. Les livres deviennent bien moins chers.', '', 'https://www.loc.gov/exhibits/bibles/interactives/gutenberg/index.html']]]]],
      ['modernes', 'Temps modernes', 'c:boussole', '#2f7fb0', 'On traverse les mers, et on regarde plus loin.', [
        ['rencontre', 'Deux mondes', 'f:america', 'Des bateaux traversent l’océan. Deux mondes se croisent.', F + 'rencontre', [
          ['Qu’est-ce qui a traversé ?', 'La tomate et le maïs dans un sens, le blé et le cheval dans l’autre. Et des maladies.', 'La tomate et le maïs sont partis d’Europe. Le blé et le cheval sont venus d’Amérique.', 'https://www.worldhistory.org/Columbian_Exchange/'],
          ['Était-ce bien pour tout le monde ?', 'Non. En Amérique, des millions de gens sont morts, surtout de maladies. On a pris leurs terres.', '', 'https://www.worldhistory.org/Columbian_Exchange/']]],
        ['lunette', 'La lunette', 'c:objet-lunette', 'Galilée tourne une lunette vers le ciel.', J + 'frise/annees.html#lunette', [
          ['Qu’a-t-il vu ?', 'Des montagnes sur la Lune, et quatre petites lunes autour de Jupiter.', 'Des étoiles aussi grosses que la Lune, et des villes sur Mars.', 'https://www.loc.gov/collections/finding-our-place-in-the-cosmos-with-carl-sagan/articles-and-essays/modeling-the-cosmos/galileo-and-the-telescope/'],
          ['Et pourquoi cela change-t-il tout ?', 'Si des lunes tournent autour de Jupiter, alors tout ne tourne pas autour de la Terre.', '', 'https://www.loc.gov/collections/finding-our-place-in-the-cosmos-with-carl-sagan/articles-and-essays/modeling-the-cosmos/galileo-and-the-telescope/']]],
        ['egaux', 'Libres et égaux', 'f:droits1789', 'En France, on écrit que les hommes naissent libres et égaux.', F + 'tetes', [
          ['Qu’est-ce qui n’était pas juste ?', 'Les plus nombreux payaient presque tous les impôts, et comptaient le moins.', 'Tout le monde payait le même impôt, et tout le monde votait.', 'https://alphahistory.com/frenchrevolution/harvest-failures/'],
          ['Et tout le monde a-t-il été libre ?', 'Pas tout de suite. À Saint-Domingue, les esclaves ont dû se libérer eux-mêmes.', '', 'https://www2.assemblee-nationale.fr/15/evenements/2021/abolition-de-l-esclavage-1794-et-1848/1794-la-premiere-abolition']]]]],
      ['aujourdhui', 'Aujourd’hui', 'c:objet-ordinateur', '#c0405a', 'Les machines, les droits, l’espace. Et toi !', [
        ['vapeur', 'La vapeur', 't:train', 'L’eau qui bout fait avancer des trains.', F + 'vapeur', [
          ['Qu’est-ce qui pousse le train ?', 'L’eau devient vapeur, et la vapeur veut beaucoup plus de place. Alors elle pousse.', 'Le feu souffle vers l’arrière, comme une fusée. Alors le train avance.', 'https://van.physics.illinois.edu/ask/listing/30776'],
          ['Et qu’est-ce que cela change ?', 'Une machine travaille sans vent, sans rivière et sans cheval. Les usines grandissent.', '', 'https://www.worldhistory.org/article/2166/the-steam-engine-in-the-british-industrial-revolution/']]],
        ['sel', 'Du sel, à pied', 'f:sel', 'En Inde, des gens marchent vers la mer, sans frapper personne.', F + 'sel', [
          ['Pourquoi du sel ?', 'Tout le monde en mange. Et une loi interdisait aux Indiens de ramasser leur propre sel.', 'Il n’y avait plus de sel en Inde. Il fallait en rapporter pour manger.', 'https://southasia.ucla.edu/history-politics/gandhi/dandi-march'],
          ['Et pourquoi sans frapper ?', 'Frapper quelqu’un qui ne frappe pas, cela se voit. Le monde entier a regardé.', '', 'https://southasia.ucla.edu/history-politics/gandhi/dandi-march']]],
        ['lune', 'Sur la Lune', 't:lune', 'Des humains ont marché sur la Lune.', J + '3d-fusee/', [
          ['Pourquoi y saute-t-on si haut ?', 'La Lune attire six fois moins fort que la Terre.', 'Sur la Lune, rien ne nous attire du tout.', 'https://www.esa.int/ESA_Multimedia/Images/2021/09/Moon_facts_Gravity'],
          ['Et qui les a aidés ?', 'Des milliers de gens : ils ont calculé, cousu, vissé, vérifié.', '', 'https://www.nasa.gov/mission/apollo-11/']]]]]] },

    { id: 'phys', nom: 'Physique et chimie', titre: 'Physique et chimie', forme: 'double', dit: 'Comment ça marche ? La physique. De quoi c’est fait ? La chimie. Elles se touchent !', coeurs: [['Physique', 's:gravitation', '#3f6fd8'], ['Chimie', 'm:fiole', '#2f9d63']],
      plus: ['Pourquoi se touchent-elles ?', 'Une bougie brûle : c’est de la chimie. Elle éclaire et chauffe : c’est de la physique. La chaleur est des deux côtés.', ''], branches: [
      ['bouger', 'Bouger', 'c:levier', '#e2643b', 'Pousser, tirer, tomber, tourner.', [
        ['levier', 'Le levier', 's:levier', 'Avec une planche, un enfant soulève un adulte.', N + 'levier', [
          ['Pourquoi est-ce plus facile ?', 'Ton côté est plus long. Tu pousses moins fort, mais sur un plus long chemin.', 'La planche porte une partie du poids. Tu pousses moins fort, sur le même chemin.'],
          ['Et combien de fois moins fort ?', 'Deux fois plus loin du point d’appui, deux fois moins fort.', '']]],
        ['plume', 'La plume', 's:poids', 'Sans air, une plume tombe aussi vite qu’un marteau.', P + 'feuille', [
          ['Alors pourquoi la plume traîne-t-elle ?', 'L’air la freine. Elle est légère et large : cela suffit à la retenir.', 'Elle est légère : la Terre l’attire, mais toujours moins vite.'],
          ['Et qui l’a montré ?', 'Un astronaute, sur la Lune, où il n’y a pas d’air. Les deux ont touché le sol ensemble.', '', 'https://nssdc.gsfc.nasa.gov/planetary/lunar/apollo_15_feather_drop.html']]],
        ['tourner', 'La Lune tourne', 's:restreinte', 'La Lune tombe tout le temps, et ne touche jamais la Terre.', P + 'canon', [
          ['Comment est-ce possible ?', 'Elle file sur le côté. Pendant qu’elle tombe, la Terre toute ronde s’en va sous elle.', 'Là-haut, la Terre ne l’attire plus du tout. Alors rien ne peut la faire tomber.'],
          ['Et pourquoi ne ralentit-elle pas ?', 'Là-haut, il n’y a pas d’air pour la freiner.', '']]]], 0],
      ['lumiere', 'Lumière', 'c:prisme', '#e0a21b', 'Elle va tout droit, et elle va très vite.', [
        ['ombre', 'L’ombre', 's:ombre', 'Une ombre, c’est un endroit où la lumière n’arrive pas.', N + 'ombre', [
          ['Pourquoi s’allonge-t-elle le soir ?', 'Le Soleil est bas. Sa lumière arrive presque à plat.', 'Le Soleil s’éloigne de nous. Sa lumière est plus faible.'],
          ['Et pourquoi a-t-elle ta forme ?', 'La lumière va tout droit : elle ne fait pas le tour de toi.', '']]],
        ['arc', 'L’arc-en-ciel', 'c:arc-en-ciel', 'La lumière blanche cache toutes les couleurs.', X + 'arc', [
          ['Qui les sépare ?', 'Les gouttes de pluie. La lumière s’y plie, et chaque couleur se plie un peu autrement.', 'Le Soleil. Il envoie d’abord du rouge, puis du jaune, puis du bleu.'],
          ['Et pourquoi un arc ?', 'Les gouttes qui te renvoient une couleur forment un cercle. Le sol en cache une partie.', '']]],
        ['passe', 'Voir le passé', 's:retard', 'Quand tu regardes une étoile, tu vois le passé.', N + 'retard', [
          ['Pourquoi le passé ?', 'La lumière doit voyager jusqu’à toi. Celle du Soleil met huit minutes.', 'Les étoiles sont vieilles. Quand on est vieux, on brille du passé.', 'https://imagine.gsfc.nasa.gov/features/cosmic/nearest_star_info.html'],
          ['Et une étoile très lointaine ?', 'Sa lumière voyage parfois des centaines d’années. Elle est partie bien avant ta naissance !', '']]]], 0],
      ['son', 'Son', 's:trembler', '#8a5bd0', 'Ça tremble, et l’air le raconte à ton oreille.', [
        ['trembler', 'Ça tremble', 'n:regle', 'Tout ce qui sonne tremble.', S + 'regle', [
          ['Comment le son vient-il jusqu’à toi ?', 'L’air tremble de proche en proche, jusqu’à ton oreille.', 'Un peu d’air part de la règle et vole jusqu’à ton oreille.'],
          ['Et sans air ?', 'Pas de son. Dans l’espace, tout se tait.', '']]],
        ['corde', 'La corde', 's:aigu', 'Plus la corde est courte, plus le son est aigu.', S + 'corde', [
          ['Pourquoi plus aigu ?', 'Une corde courte va et vient plus vite. Plus vite, c’est plus aigu.', 'Une corde courte est plus légère. Plus léger, c’est plus fort.'],
          ['Et si l’on en prend la moitié ?', 'Elle tremble deux fois plus vite. On entend la même note, plus haut : une octave.', '']]],
        ['vague', 'La vague', 's:voyage', 'Le son est une vague qui voyage.', N + 'voyage', [
          ['L’air voyage-t-il avec elle ?', 'Non. Chaque bout d’air pousse son voisin et revient. Seule la vague avance.', 'Oui. L’air part de la bouche et court jusqu’à l’oreille, comme un vent.'],
          ['Et pourquoi l’orage gronde-t-il après l’éclair ?', 'La lumière arrive presque tout de suite. Le son met environ trois secondes par kilomètre.', '']]]], 0],
      ['electricite', 'Électricité', 'c:objet-ampoule', '#d23f6b', 'Un courant qui fait le tour.', [
        ['boucle', 'La boucle', 's:lampe', 'Il faut un tour complet pour allumer la lampe.', N + 'lampe', [
          ['Pourquoi un tour complet ?', 'Le courant part et revient. Coupe le chemin n’importe où, et tout s’arrête.', 'Il en arrive par les deux fils. Un seul fil suffit, mais la lampe éclaire moins.'],
          ['Et que fait l’interrupteur ?', 'Il ouvre et il ferme le chemin, comme un pont-levis.', '']]],
        ['metal', 'Le métal', 's:conduire', 'Le métal laisse passer le courant. Le bois, non.', N + 'conduire', [
          ['Pourquoi le métal ?', 'Il est plein de grains minuscules, les électrons, qui passent d’un atome à l’autre.', 'Il est dur et lourd. Le courant passe mieux dans ce qui est lourd.'],
          ['Et pourquoi du plastique autour des fils ?', 'Il bloque le courant et te protège. Une prise, on n’y touche jamais.', '']]],
        ['aimant', 'L’aimant', 'c:aimant', 'Bouger un aimant près d’un fil fabrique du courant.', N + 'induction', [
          ['Où s’en sert-on ?', 'Dans les éoliennes et les barrages : le vent ou l’eau font tourner la machine.', 'Dans les bougies et les feux de bois : la flamme fait bouger un aimant.'],
          ['Et qui l’a trouvé ?', 'Faraday. Juste avant, Ørsted avait vu l’inverse : un courant fait bouger une boussole.', '', 'https://aps.org/apsnews/2008/07/1820-oersted-electromagnetism']]]], 0],
      ['chaleur', 'Chaleur', 'c:pop-corn', '#f07a2a', 'Elle est sur les deux cartes !', [
        ['etats', 'La glace fond', 's:fondre', 'La glace, l’eau et la vapeur : la même matière.', K + 'etats', [
          ['Alors, qu’est-ce qui change ?', 'La façon dont ses grains se tiennent : bien serrés, glissants, ou tout à fait libres.', 'Les grains changent. Il y a des grains de glace, des grains d’eau et des grains de vapeur.'],
          ['Et pourquoi la vapeur soulève-t-elle le couvercle ?', 'Ses grains sont très loin les uns des autres. Il lui faut plus de mille fois plus de place.', '', 'https://van.physics.illinois.edu/ask/listing/30776']]],
        ['pull', 'Le pull', 's:pull', 'Un pull ne chauffe pas !', N + 'pull', [
          ['Alors pourquoi as-tu chaud dedans ?', 'Il garde ta chaleur, avec l’air coincé dans la laine.', 'La laine est chaude. Elle fabrique de la chaleur toute seule.'],
          ['Et un pull sur un glaçon ?', 'Le glaçon fond moins vite ! Le pull freine la chaleur dans les deux sens.', '']]],
        ['agite', 'Ça s’agite', 's:agitation', 'Chaud veut dire : agité.', N + 'agitation', [
          ['Qu’est-ce qui s’agite ?', 'Les grains minuscules dont tout est fait. Plus c’est chaud, plus ils bougent.', 'L’air qui est autour. Les choses, elles, restent tout à fait immobiles.'],
          ['Et le plus grand froid ?', 'Vers 273 degrés sous zéro, ils ne bougent presque plus. On ne peut pas descendre plus bas.', '']]]], 2],
      ['melanger', 'Mélanger', 's:refraction', '#2f8fd0', 'On met ensemble, et on peut démêler.', [
        ['sucre', 'Le sucre', 'n:bouteille', 'Le sucre disparaît dans l’eau. Pourtant, il est toujours là.', K + 'sucre', [
          ['Comment le savoir ?', 'L’eau est sucrée ! Et si l’eau s’en va dans l’air, le sucre revient.', 'L’eau ne pèse pas plus lourd. Le sucre n’y est donc plus du tout.'],
          ['Et pourquoi ne le voit-on plus ?', 'Il s’est défait en grains trop petits pour ton œil, glissés entre ceux de l’eau.', '']]],
        ['trier', 'Démêler', 'c:objet-cailloux', 'Du sable, du sel et du fer mélangés ? On peut les trier.', K + 'separer', [
          ['Comment s’y prendre ?', 'Un aimant prend le fer. L’eau emporte le sel. Un filtre garde le sable.', 'On attend. Le fer, le sel et le sable se séparent tout seuls.'],
          ['Et pourquoi cela marche-t-il ?', 'Chaque matière a sa façon d’être. On cherche ce qu’elle fait et que les autres ne font pas.', '']]],
        ['peinture', 'La peinture', 'a:jeu-couleurs', 'La peinture, c’est une poudre dans un liquide.', J + 'couleurs/', [
          ['À quoi sert le liquide ?', 'À étaler la poudre, et à la coller.', 'À fabriquer la couleur. Sans lui, la poudre est blanche.'],
          ['Et d’où vient la poudre ?', 'Longtemps, de la terre et des pierres. L’ocre rouge contient du fer, comme la rouille.', '']]]], 1],
      ['transformer', 'Transformer', 'c:levure', '#b0622a', 'Une matière en devient une autre.', [
        ['bruler', 'Brûler', 'c:combustion', 'Le bois qui brûle devient autre chose.', K + 'reaction', [
          ['Où passe le bois ?', 'Il s’unit à l’oxygène de l’air. Presque tout part en gaz, il reste un peu de cendre.', 'Il disparaît pour toujours. Le feu l’a mangé, et il ne reste plus rien nulle part.'],
          ['Et peut-on revenir en arrière ?', 'Non. Un glaçon fondu regèle. Une bûche brûlée ne revient jamais.', '']]],
        ['pain', 'Le pain', 'c:tartine', 'La levure fait gonfler le pain.', X + 'levure', [
          ['Comment fait-elle ?', 'Elle est vivante. Elle mange du sucre et rejette un gaz : des bulles dans la pâte.', 'Elle fond avec la chaleur du four. C’est le beurre qui fait les bulles.'],
          ['Et pourquoi la croûte devient-elle brune ?', 'À grande chaleur, la pâte se transforme encore. Cela donne la couleur et la bonne odeur.', '']]],
        ['chou', 'Le chou rouge', 'm:chou', 'Le jus de chou rouge change de couleur.', X + 'chou', [
          ['Qu’est-ce qui le fait changer ?', 'Le citron le rend rose, le savon le rend vert. Il dit si c’est acide ou non.', 'Le citron le rend plus froid, le savon le rend plus chaud. Il dit la chaleur.', 'https://acs.org/education/activities/red-cabbage-indicator.html'],
          ['Et pourquoi une autre couleur ?', 'Dans l’acide, son colorant change un peu de forme. Autre forme, autre couleur.', '', 'https://davidson.weizmann.ac.il/en/node/5392']]]], 1],
      ['atomes', 'Atomes', 'm:eau', '#4f8a8b', 'Les briques de tout ce que tu touches.', [
        ['briques', 'Les briques', 'm:briques', 'Avec peu de sortes d’atomes, on fait des milliers de choses.', K + 'construire', [
          ['Que veut dire H₂O ?', 'Deux atomes d’hydrogène attachés à un atome d’oxygène : un petit trio d’eau.', 'Deux gouttes d’eau collées à un petit rond d’air : une bulle.'],
          ['Et si l’on ajoute une brique ?', 'Un oxygène de plus, et ce n’est plus de l’eau. On ne peut même plus la boire !', '']]],
        ['cristal', 'Le grain de sel', 'c:sel', 'Regarde un grain de sel à la loupe : c’est un petit cube.', X + 'sel', [
          ['Qui l’a taillé ?', 'Personne ! Ses atomes se rangent en damier, étage après étage.', 'La mer ! Les vagues l’ont frotté jusqu’à en faire un cube.'],
          ['Et le flocon ?', 'Les petits trios d’eau se rangent par six. C’est pour cela qu’il a six branches.', '']]],
        ['tableau', 'Le grand tableau', 'm:tableau', 'Une centaine de sortes d’atomes, bien rangées.', K + 'tableau', [
          ['Comment faire tant de choses avec si peu ?', 'Comme des mots avec vingt-six lettres : on les combine.', 'Chaque chose a ses atomes à elle : l’eau en a un, le pain un autre.'],
          ['Et d’où viennent-ils ?', 'Les plus simples, du début de l’Univers. Beaucoup d’autres, du cœur des étoiles.', '', 'https://science.nasa.gov/universe/overview/']]]], 1]] },

    { id: 'maths', nom: 'Les nombres et les formes', titre: 'Maths', forme: 'etoile', dit: 'Compter n’est qu’une branche des maths. Par où entres-tu ?', coeurs: [['Les maths', 'm:maths', '#8a5bd0']],
      plus: ['Et elles servent à quoi ?', 'À toutes les autres cartes ! Mesurer un pays, dater une époque, prévoir une chute : il faut des nombres.', ''], branches: [
      ['compter', 'Compter', 'c:objet-boulier', '#e2643b', 'Combien y en a-t-il ?', [
        ['dix', 'Les dizaines', 's:echange', 'Pour compter loin, on fait des paquets de dix.', N + 'echange', [
          ['Pourquoi dix ?', 'Sans doute parce que nous avons dix doigts.', 'Parce que c’est le plus grand des nombres.'],
          ['Et peut-on faire autrement ?', 'Oui ! Les ordinateurs comptent par deux. Et les minutes vont par soixante.', '']]],
        ['zero', 'Zéro', 'c:zero', 'Zéro veut dire rien, et il change tout.', O + 'zero', [
          ['Que fait un zéro au bout de 5 ?', 'Cinquante ! Le 5 avance d’une place : il vaut dix fois plus.', 'Toujours cinq ! Un zéro vaut rien, alors il ne change rien.'],
          ['Et partager huit en zéro part ?', 'Impossible. Zéro fois quelque chose fait toujours zéro, jamais huit.', '']]],
        ['doubler', 'Doubler', 's:doubler', 'À force de doubler, on arrive très vite très loin.', N + 'doubler', [
          ['1 grain, puis 2, puis 4… Et à la dixième case ?', '512 grains !', '20 grains'],
          ['Et pourquoi si vite ?', 'À chaque case, on ajoute autant que tout ce qu’on avait déjà, et même un de plus.', '']]]]],
      ['calculer', 'Calculer', 'c:addition', '#2f9d63', 'Le chemin court, et pourquoi il marche.', [
        ['malin', 'Le chemin court', 's:distribuer', 'Un calcul long a souvent un raccourci.', J + 'tables/malin.html#neuf', [
          ['9 × 8, vite ?', '10 × 8, moins 8 : 72.', '10 × 8, plus 8 : 88'],
          ['Et pourquoi a-t-on le droit ?', 'Neuf paquets de huit, c’est dix paquets de huit, moins un paquet.', '']]],
        ['fois', 'Fois', 's:paniers', '3 fois 6, c’est autant que 6 fois 3.', N + 'paniers', [
          ['Pourquoi est-ce pareil ?', 'Range-les en rectangle, puis tourne-le. Rien n’a été ajouté.', 'C’est un hasard. Avec d’autres nombres, cela ne marche pas.'],
          ['Est-ce vrai pour tout ?', 'Non ! 6 moins 3 n’est pas 3 moins 6. Et mets tes chaussettes avant tes chaussures.', '']]],
        ['moitie', 'La moitié', 's:fractions', 'Une fraction, c’est un partage en parts égales.', N + 'fractions', [
          ['Un quart ou un huitième : le plus gros ?', 'Le quart. Moins il y a de parts, plus chaque part est grosse.', 'Le huitième. Huit est plus grand que quatre, donc la part aussi.'],
          ['Et deux quarts ?', 'Exactement une moitié. Le même gâteau, coupé autrement.', '']]]]],
      ['formes', 'Formes', 's:coins', '#2f8fd0', 'Ce qu’on dessine, ce qui s’emboîte.', [
        ['triangle', 'Le triangle', 's:pythagore', 'Les trois coins d’un triangle font toujours un demi-tour.', N + 'coins', [
          ['Comment le voir ?', 'Déchire les trois coins et pose-les côte à côte : le bord est tout droit.', 'Mesure le tour : un grand triangle a de plus grands coins qu’un petit.'],
          ['Et sur un ballon ?', 'C’est faux ! Sur une boule, les coins s’ouvrent plus. La règle vaut pour une feuille à plat.', '']]],
        ['paver', 'Paver', 'c:hexagone', 'Les abeilles font des cases à six côtés.', N + 'paver', [
          ['Pourquoi six ?', 'Il ne reste pas de trou, et il faut le moins de cire possible.', 'Parce que l’abeille a six pattes, une pour chaque côté.', 'https://arxiv.org/abs/math/9906042'],
          ['Et pourquoi pas des ronds ?', 'Des ronds laissent des trous. En 1999, Thomas Hales a prouvé que le six gagne.', '', 'https://arxiv.org/abs/math/9906042']]],
        ['plier', 'Plier', 's:pliage', 'Plié en deux, le papillon tombe sur lui-même.', N + 'pliage', [
          ['Combien de façons de plier un carré ?', 'Quatre : deux plis droits, et deux plis de coin à coin.', 'Deux : un pli droit, et un pli de coin à coin.'],
          ['Et un rond ?', 'Autant qu’on veut, si le pli passe par le milieu.', '']]]]],
      ['mesurer', 'Mesurer', 'c:objet-plateaux', '#e0a21b', 'Comparer avec un même morceau.', [
        ['coudee', 'Bout à bout', 's:boutabout', 'Mesurer, c’est compter des morceaux pareils.', N + 'boutabout', [
          ['Pourquoi pas chacun avec ses pieds ?', 'Nos pieds ne sont pas de la même taille. Il faut un seul modèle pour tous.', 'Les pieds sont trop petits. Pour bien mesurer, il faut un grand bâton.'],
          ['Et les Égyptiens ?', 'Ils avaient une règle modèle, la coudée royale : environ du coude au bout des doigts.', '', 'https://en.wikipedia.org/wiki/Cubit']]],
        ['soixante', 'Les minutes', 'c:objet-commutatif', 'Une heure a soixante minutes.', O + 'soixante', [
          ['Pourquoi soixante ?', 'Soixante se partage en 2, 3, 4, 5 ou 6, sans reste. À Babylone, on comptait déjà ainsi.', 'C’est le temps d’un tour. Avec cent minutes, le jour serait bien plus long.'],
          ['Et avant les horloges ?', 'On regardait tourner une ombre, sur un cadran solaire.', '']]],
        ['cloture', 'Le jardin', 's:carreaux', 'Deux jardins aussi grands peuvent avoir des clôtures différentes.', N + 'carreaux', [
          ['Le rectangle qui a la plus petite clôture ?', 'Le carré. Plus un jardin est long et mince, plus son tour est long.', 'Le plus long et le plus mince. Il a deux tout petits côtés.'],
          ['Et si toutes les formes sont permises ?', 'Le rond gagne. La bulle de savon fait pareil : elle est ronde.', '']]]]],
      ['hasard', 'Hasard', 's:deuxdes', '#d23f6b', 'On ne sait pas, mais on peut compter ses chances.', [
        ['sac', 'Le sac', 's:sac', 'Trois billes rouges et une bleue : on tire sans regarder.', N + 'sac', [
          ['Laquelle va sortir ?', 'Plus souvent une rouge. Mais la bleue peut sortir !', 'Une rouge, à tous les coups : il y en a davantage.'],
          ['Et si l’on recommence mille fois ?', 'Environ trois rouges sur quatre. Avec beaucoup d’essais, on y voit plus clair.', '']]],
        ['piece', 'La pièce', 's:memoire', 'Une pièce n’a pas de mémoire.', N + 'memoire', [
          ['Cinq fois pile de suite. Et maintenant ?', 'Une chance sur deux, comme toujours.', 'Plutôt face : c’est son tour, maintenant.'],
          ['Et pourquoi croit-on le contraire ?', 'Six pile de suite, c’est rare. Mais les cinq premiers sont déjà faits !', '']]],
        ['des', 'Deux dés', 's:millefois', 'Avec deux dés, c’est le 7 qui sort le plus.', N + 'deuxdes', [
          ['Pourquoi le 7 ?', 'Il y a six façons de le faire, et une seule de faire 12.', 'Le 7 porte bonheur. Les dés tombent mieux dessus.'],
          ['Et avec un seul dé ?', 'Personne ne gagne : chaque face a une chance sur six.', '']]]]]] }
  ];

  var PONTS = [
    ['hist.pyramide', 'maths.coudee', 'Que fallait-il aux bâtisseurs ?', 'Une même mesure pour tous', 'Des pierres toutes rondes', 'Des milliers d’ouvriers, une seule coudée. Sans modèle commun, les côtés ne se rejoignent pas.'],
    ['geo.inde', 'maths.zero', 'Quel est ce nombre qui ne compte rien ?', 'Zéro', 'Mille', 'Le nombre a un pays ! Zéro a eu ses règles en Inde, puis il a voyagé jusqu’à ton cahier.'],
    ['phys.tourner', 'hist.lune', 'Pour viser la Lune, que faut-il savoir ?', 'Comment elle tourne', 'De quoi elle est faite', 'On a d’abord compris le chemin de la Lune, par le calcul. Près de trois cents ans plus tard, on y est allé.'],

    ['geo.chine', 'hist.imprimer', 'Que faut-il pour imprimer beaucoup de livres ?', 'Beaucoup de papier', 'Beaucoup d’encre d’or', 'Le papier est venu de Chine, puis on a imprimé dessus. Une invention en attendait une autre.'],
    ['phys.corde', 'maths.moitie', 'La moitié de la corde, cela donne…', 'La même note, plus haut', 'La même note, plus fort', 'Un demi, deux tiers : les notes qui vont bien ensemble sont des fractions de corde.'],
    ['hist.foyer', 'phys.bruler', 'Que faisaient-ils sans le savoir ?', 'De la chimie', 'De la magie', 'Le premier feu était déjà une réaction chimique. On s’en est servi très longtemps avant de l’expliquer.'],

    ['phys.ombre', 'maths.soixante', 'Comment lire l’heure avec un bâton ?', 'Son ombre tourne', 'Il grandit', 'La lumière va tout droit et la Terre tourne : l’ombre devient une aiguille.'],
    ['geo.pacifique', 'phys.cristal', 'L’eau de mer sèche au soleil. Que reste-t-il ?', 'Du sel, en petits cubes', 'Rien du tout', 'Le grain de sel de ta cuisine a peut-être été dans la mer. La carte du monde mène à celle des atomes.'],
    ['phys.levier', 'maths.fois', 'Deux fois plus loin de l’appui : combien de fois moins fort ?', 'Deux fois', 'Dix fois', 'Le levier fait une multiplication : la force fois la distance. Des deux côtés, on trouve pareil.'],

    ['geo.japon', 'phys.vague', 'Comment une secousse arrive-t-elle jusqu’à une ville lointaine ?', 'Comme une vague dans le sol', 'Par le vent, au-dessus du sol', 'Un séisme voyage dans la Terre un peu comme un son dans l’air. C’est ainsi qu’on trouve d’où il vient.'],
    ['hist.vapeur', 'phys.etats', 'Pourquoi l’eau qui bout peut-elle pousser un train ?', 'La vapeur prend bien plus de place', 'La vapeur est plus lourde', 'Des grains d’eau qui s’écartent, et les usines changent le monde : la physique a changé l’histoire.'],
    ['geo.bresil', 'maths.dix', 'Combien d’arbres dans la forêt ? Comment faire ?', 'Compter un petit carré, puis multiplier', 'Les compter tous, un par un', 'Personne ne compte des milliards d’arbres. On compte un petit bout, puis on fait des paquets.'],

    ['geo.zelande', 'phys.passe', 'Les marins suivaient des étoiles. Que voyaient-ils ?', 'De la lumière partie bien avant eux', 'De la lumière partie à l’instant', 'Pour trouver une île, ils suivaient une lumière très ancienne. Et ils avaient raison !'],
    ['hist.grotte', 'phys.peinture', 'Avec quoi peindre sur un mur de pierre ?', 'De la terre rouge et un peu d’eau', 'Des crayons de couleur', 'Écraser, mouiller, étaler : les peintres des grottes savaient déjà faire des mélanges.'],
    ['geo.luxembourg', 'hist.chateau', 'Pourquoi une ville grandit-elle près d’un château ?', 'On y est protégé', 'On y dort mieux', 'Regarde une carte : bien des villes sont nées près d’un château ou d’un pont. Le lieu raconte son histoire.']
  ];

  var par = {}, bra = {}, car = {};
  CARTES.forEach(function (c) {
    car[c.id] = c; c.branches = c.branches.map(function (b) {
      var B = { id: c.id + '.' + b[0], carte: c, nom: b[1], img: b[2], coul: b[3], dit: b[4], coeur: b[6] || 0 }; bra[B.id] = B;
      B.idees = b[5].map(function (i) { var I = { id: c.id + '.' + i[0], carte: c, branche: B, nom: i[1], img: i[2], dit: i[3], lien: i[4], pq: i[5].map(function (q) { return { q: q[0], r: q[1], non: q[2] || '', src: q[3] || '' }; }), pays: i[6] || '' }; if (par[I.id]) throw new Error('idée en double : ' + I.id); par[I.id] = I; return I; });
      return B;
    });
  });
  // l'étoile du grand réseau (reseau.js) qui correspond au jeu où mène l'idée : c'est la porte entre les deux
  function etoile(i) { var m = /^\.\.\/jeu-(notions|experiences|origines)\/#([\w-]+)$/.exec(i.lien); return m ? { notions: 's:', experiences: 'x:', origines: 'h:' }[m[1]] + m[2] : 'j:' + i.lien.split('/')[1]; }
  var R = { cartes: CARTES, carte: car, branche: bra, idee: par, etoile: etoile, ponts: PONTS.map(function (p, i) { return { id: 'p' + i, a: p[0], b: p[1], q: p[2], r: p[3], non: p[4], dit: p[5] }; }) };
  if (typeof module === 'object' && module.exports) module.exports = R; else racine.GRANDES_CARTES = R;
})(this);
