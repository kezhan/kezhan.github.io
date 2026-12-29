/* « Les grandes cartes » : une carte simple par matière. Voir l'ensemble, relier, approfondir. Aucun calcul ici, seulement ce qui se lit.
 * UNE CARTE : { id, nom, titre, forme, coeurs: [[nom, image, couleur]], branches }. Trois à cinq branches par cœur. UN DESSIN PAR SENS (E7), jamais mélangés :
 *   forme 'maison' : ces choses vont ensemble (toits : une couleur, ou deux pour deux maisons) ; 'frise' : ceci est venu avant ; 'monde' : la vraie carte. L'escalier (ESCALIERS) : ceci aide à faire cela.
 *   dit : comment lire le dessin, écrit et dit ; aussi : ce que la voix ajoute.
 * UNE BRANCHE : [clé, un mot, image, couleur, la phrase, ses idées, cœur (0, 1, ou 2 : les deux)].
 * UNE IDÉE : [clé, son nom, image, la phrase, où l'on fait l'expérience, ses « et pourquoi ? », le pays à montrer].
 * Deux « et pourquoi ? » pour tous, un troisième dès 9 ans.
 * UN POURQUOI : [la question, la réponse, une mauvaise réponse ('' : on cherche tout haut, puis on ouvre), la source si c'est un fait].
 * UNE IMAGE : c: cartes/images, f: jeu-frise/images, t: univers/temps, s: signes.js, a: jeux/apercus, e: jeu-musee/vraies, o: jeu-grandes-oeuvres/vraies, v: jeu-films/vraies, y: jeu-films/affiches, q: jeu-grandes-musiques/vignettes, r: jeu-recits/vignettes, i: jeu-instruments/tenues, x: jeu-scene/vraies, g: un continent ou un pays sur le globe, m: grandes-cartes-images.js.
 * UN PONT : [une idée, une idée d'une autre matière, la question, la bonne réponse, une mauvaise, pourquoi elles tiennent ensemble]. Trois ponts par planche, sans qu'un autre lien soit aussi bon.
 * Ce qui n'a pas de source écrite ici est recalculé ou marqué comme évidence (univers/outils/cartes-evidences.js), et dit dans outils-jeux/sources.md, « Les grandes cartes ». node univers/verifier-cartes.js contrôle tout. */
(function (racine) {
  'use strict';
  var N = '../jeu-notions/#', F = '../jeu-frise/#', X = '../jeu-experiences/#', K = '../jeu-chimie/#', S = '../jeu-son/#', P = '../jeu-pomme/#', T = '../jeu-terre/#', O = '../jeu-origines/#', J = '../jeu-';
  var CARTES = [
    { id: 'geo', nom: 'Le monde', titre: 'La carte du monde', forme: 'monde', dit: 'Voici le monde entier. Cinq grandes terres habitées. Laquelle ouvres-tu ?', coeurs: [['Le monde', 'm:monde', '#2f8fd0']],
      plus: ['Pourquoi cinq ?', 'C’est un choix. Ailleurs, on en compte six ou sept. L’Antarctique existe aussi : personne n’y habite toute sa vie.', 'https://en.wikipedia.org/wiki/Continent'], branches: [
      ['amerique', 'Amérique', 'g:Amérique', '#e2643b', 'Une terre toute en longueur, du froid du nord au froid du sud.', [
        ['mexique', 'Mexique', 'f:teosinte', 'Le maïs vient d’ici. Au début, c’était une herbe.', F + 'graine', [
          ['Comment une herbe devient-elle du maïs ?', 'On sème les plus beaux grains, chaque année. Des milliers d’années plus tard, l’épi est énorme.', 'On l’arrose beaucoup, et elle grandit. En un seul été, l’épi devient énorme.', 'https://pmc.ncbi.nlm.nih.gov/articles/PMC2664021'],
          ['Et pourquoi cela marche-t-il ?', 'Les petits ressemblent à leurs parents. Un gros épi donne plus souvent de gros épis.', '', 'https://learn.genetics.utah.edu/content/evolution/corn/']], 'Mexique'],
        ['perou', 'Pérou', 't:machu', 'Une ville de pierre, haut dans la montagne : Machu Picchu.', J + 'musee/#machu', [
          ['Pourquoi les murs tiennent-ils ?', 'Les pierres sont taillées pour s’emboîter. Presque rien ne les colle.', 'Les pierres sont collées avec un ciment très dur.', 'https://www.history.com/articles/machu-picchu-construction'],
          ['Et pourquoi construire si haut ?', 'C’était sans doute une maison du grand roi inca, loin de la ville. On cherche encore.', '', 'https://whc.unesco.org/en/list/274']], 'Pérou'],
        ['bresil', 'Brésil', 'g:Brésil', 'La plus grande partie de la forêt d’Amazonie pousse ici.', T + 'goutte', [
          ['Pourquoi y pleut-il autant ?', 'Les arbres boivent par les racines et rendent l’eau à l’air. La forêt aide à faire sa pluie.', 'La forêt est au bord de la mer. Toute la pluie vient des vagues.', 'https://www.jpl.nasa.gov/news/new-study-shows-the-amazon-makes-its-own-rainy-season'],
          ['Et si l’on coupe les arbres ?', 'Moins d’eau monte dans l’air, et il pleut moins. Même loin de la forêt.', '', 'https://www.discoverwildlife.com/environment/amazon-rainforest-aerial-rivers']], 'Brésil']]],
      ['europe', 'Europe', 'g:Europe', '#3f6fd8', 'Une petite terre, avec beaucoup de pays.', [
        ['france', 'France', 'g:France', 'Les Alpes sont pointues. Le Massif central est rond.', T + 'plaques', [
          ['Pourquoi les Alpes sont-elles si hautes ?', 'L’Afrique et l’Europe se poussent. Le sol s’est plissé, et il monte encore un peu.', 'Ce sont d’anciens volcans. La lave s’est empilée, couche après couche.', 'https://www.futura-sciences.com/planete/questions-reponses/alpes-sont-formees-alpes-16171/'],
          ['Et pourquoi d’autres sont-elles rondes ?', 'Elles sont bien plus vieilles. La pluie, le gel et le vent les usent depuis très longtemps.', '', 'https://www.larousse.fr/encyclopedie/autre-region/Massif_central/132176']], 'France'],
        ['grece', 'Grèce', 'f:ostrakon', 'À Athènes, on votait déjà il y a 2 500 ans.', F + 'vote', [
          ['Tout le monde votait-il ?', 'Non. Seulement les hommes citoyens : ni les femmes, ni les esclaves, ni les étrangers.', 'Oui. Tous les habitants : les femmes, les hommes, et même les esclaves.', 'https://www.worldhistory.org/Athenian_Democracy/'],
          ['Et pourquoi écrire sur un pot cassé ?', 'Un bout de pot ne coûte rien. On y écrivait le nom de celui qui devait quitter la ville.', '', 'https://www.worldhistory.org/Ostracism/']], 'Grèce'],
        ['luxembourg', 'Luxembourg', 'g:Luxembourg', 'Ce petit pays a commencé par un château sur un rocher.', J + '3d-chateau/', [
          ['Pourquoi sur un rocher ?', 'De haut, on voit venir de loin. Et c’est difficile à attaquer.', 'La terre y est très bonne. On y fait pousser beaucoup de blé.', 'https://luxembourg-city.com/en/place/fortification/bock-promontory'],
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
          ['Et pourquoi au même endroit ?', 'C’est la Terre qui tourne, toujours pareil. Vues d’ici, les étoiles défilent.', '', 'https://howthingsfly.si.edu/ask-an-explainer/why-do-stars-always-rise-east-and-set-west']], 'Nouvelle-Zélande'],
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

    { id: 'hist', nom: 'Le temps', titre: 'La frise de l’histoire', forme: 'frise', dit: 'Voici la frise de l’histoire. La flèche va du plus ancien jusqu’à toi. Touche une époque !', coeurs: [['Le temps', 'm:ruban', '#a3602c']],
      plus: ['Qui a découpé la frise ?', 'Des historiens d’Europe, pour s’y retrouver. En Chine ou au Mexique, on coupe autrement. Et la Préhistoire est de très loin la plus longue !', 'https://laviedesidees.fr/L-histoire-a-la-decoupe'], branches: [
      ['prehistoire', 'Préhistoire', 'f:mains', '#a3602c', 'Avant l’écriture. C’est de très loin la plus longue.', [
        ['foyer', 'Le feu', 't:sapiens', 'Avec le feu, la nuit devient claire et chaude.', F + 'lumiere', [
          ['Qu’est-ce que le feu a changé ?', 'On cuit, on se réchauffe, on éloigne les bêtes. Et le soir, on reste ensemble.', 'On a pu fondre du fer tout de suite, et construire des villes.', 'https://humanorigins.si.edu/evidence/behavior/hearths-shelters'],
          ['Et comment le sait-on ?', 'On retrouve des cendres et des os brûlés, très vieux. Pour les plus anciens, on discute encore.', '', 'https://pmc.ncbi.nlm.nih.gov/articles/PMC3356665']]],
        ['grotte', 'Les grottes', 't:grotte', 'Des gens ont peint des animaux, et posé leurs mains sur les murs.', J + 'dessin/', [
          ['Comment dessiner sa main ?', 'On la pose à plat, et on souffle de la couleur tout autour.', 'On la trempe dans la couleur, puis on l’appuie sur le mur.', 'https://archeologie.culture.gouv.fr/chauvet/en/node/5566'],
          ['Et pourquoi l’ont-ils fait ?', 'Personne ne le sait. C’était avant l’écriture : ils n’ont rien pu nous expliquer.', '', 'https://www.aip.org/inside-science/cave-paintings-may-depict-ice-age-sign-language']]],
        ['champs', 'Les champs', 't:champs', 'On sème, et on reste au même endroit.', J + 'potager/', [
          ['Pourquoi arrêter de voyager ?', 'Un champ, il faut l’attendre et le garder. On construit sa maison à côté.', 'Il n’y avait plus aucun animal à chasser. On ne pouvait plus partir.', 'https://www.livescience.com/archaeology/who-were-the-first-farmers'],
          ['Et qu’est-ce que cela change ?', 'On garde des réserves. Certains peuvent faire autre chose : des pots, des outils, des maisons.', '', 'https://digfir-published.macmillanusa.com/mckaywest11e/mckaywest11e_ch1_11.html']]]]],
      ['antiquite', 'Antiquité', 'c:pharaon', '#d08a1e', 'L’écriture, et les premières grandes villes.', [
        ['ecriture', 'L’écriture', 'f:tablette', 'En Mésopotamie, on a d’abord écrit pour compter.', F + 'compte', [
          ['Compter quoi ?', 'Des moutons, du grain, de la bière. On notait qui avait donné quoi.', 'Les jours et les étoiles. On écrivait surtout des poèmes.', 'https://artsandculture.google.com/asset/the-first-writing-counting-beer-for-the-workers/fgF9ioy89DC2Uw'],
          ['Et pourquoi cela change-t-il tout ?', 'Un mot écrit reste. On peut lire quelqu’un qui est mort depuis des milliers d’années.', '', 'https://www.worldhistory.org/Enheduanna/']]],
        ['pyramide', 'La pyramide', 't:pyramide', 'Des blocs de pierre, empilés sans aucun moteur.', J + '3d-egypte/', [
          ['Comment bouger des pierres si lourdes ?', 'À beaucoup, sur des traîneaux et sur des pentes.', 'En les faisant rouler sur des chariots tirés par des chevaux.', 'https://www.worldhistory.org/Great_Pyramid_of_Giza/'],
          ['Et pourquoi si grand ?', 'C’est le tombeau d’un roi. Il devait durer toujours, et se voir de loin.', '', 'https://www.worldhistory.org/Great_Pyramid_of_Giza/']]],
        ['aqueduc', 'L’aqueduc', 't:aqueduc', 'Les Romains faisaient venir l’eau jusqu’en ville.', J + 'ponts/', [
          ['Comment l’eau avance-t-elle toute seule ?', 'Le canal descend un tout petit peu, tout du long. L’eau suit la pente.', 'Des hommes la poussent avec des pompes, tout le long du canal.', 'https://whc.unesco.org/fr/list/344/'],
          ['Et pourquoi des arcs ?', 'Dans un arc, les pierres se serrent. Plus on appuie dessus, plus elles se tiennent.', '', 'https://ebsco.com/research-starters/architecture/arch-architecture']]]]],
      ['moyenage', 'Moyen Âge', 't:luxembourg', '#4d7f3a', 'Des châteaux, et des idées qui voyagent.', [
        ['chateau', 'Le château', 't:zimbabwe', 'Un château protège ceux qui vivent autour.', J + '3d-chateau/', [
          ['Pourquoi des murs en pierre ?', 'Les premiers châteaux étaient souvent en bois. Mais le bois pourrit, et il brûle.', 'Il n’y avait plus d’arbres. La pierre était plus vite posée que le bois.', 'https://www.worldhistory.org/trans/fr/1-17039/motte-castrale/'],
          ['Et pourquoi n’en construit-on plus ?', 'Les canons ont fini par casser les murs. Il a fallu se protéger autrement.', '', 'https://en.wikipedia.org/wiki/Castle']]],
        ['echecs', 'Les échecs', 't:echecs', 'Un jeu né en Inde, arrivé jusqu’en Europe.', J + 'echecs/', [
          ['Comment un jeu voyage-t-il ?', 'Avec les gens : de l’Inde à la Perse, puis au monde arabe, puis en Europe.', 'Chaque pays l’a inventé tout seul, au même moment, avec les mêmes pièces.', 'https://www.worldhistory.org/article/2793/the-history-of-chess/'],
          ['Et que change le voyage ?', 'Le nom des pièces ! En chemin, l’éléphant est devenu le fou.', '', 'https://www.worldhistory.org/article/2793/the-history-of-chess/']]],
        ['imprimer', 'Imprimer', 'f:jikji', 'En Corée, on imprime avec des lettres de métal.', F + 'imprimer', [
          ['Pourquoi des lettres séparées ?', 'On les range, on imprime, on les mélange, et on fait une autre page.', 'Pour écrire plus gros, et que tout le monde lise de plus loin.', 'https://blogs.loc.gov/bibliomania/2024/12/17/just-my-type-making-letters-at-the-type-foundry/'],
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
      ['aujourdhui', 'Aujourd’hui', 'm:fusee', '#c0405a', 'Les machines, les droits, l’espace. Et toi !', [
        ['vapeur', 'La vapeur', 't:train', 'L’eau qui bout fait avancer des trains.', F + 'vapeur', [
          ['Qu’est-ce qui pousse le train ?', 'L’eau devient vapeur, et la vapeur veut beaucoup plus de place. Alors elle pousse.', 'Le feu souffle vers l’arrière, comme une fusée. Alors le train avance.', 'https://van.physics.illinois.edu/ask/listing/30776'],
          ['Et qu’est-ce que cela change ?', 'Une machine travaille sans vent, sans rivière et sans cheval. Les usines grandissent.', '', 'https://www.worldhistory.org/article/2166/the-steam-engine-in-the-british-industrial-revolution/']]],
        ['sel', 'Du sel, à pied', 'f:sel', 'En Inde, des gens marchent vers la mer, sans frapper personne.', F + 'sel', [
          ['Pourquoi du sel ?', 'Tout le monde en mange. Et une loi interdisait aux Indiens de ramasser leur propre sel.', 'Il n’y avait plus de sel en Inde. Il fallait en rapporter pour manger.', 'https://southasia.ucla.edu/history-politics/gandhi/dandi-march'],
          ['Et pourquoi sans frapper ?', 'Frapper quelqu’un qui ne frappe pas, cela se voit. Le monde entier a regardé.', '', 'https://southasia.ucla.edu/history-politics/gandhi/dandi-march']]],
        ['lune', 'Sur la Lune', 't:lune', 'Des humains ont marché sur la Lune.', J + '3d-fusee/', [
          ['Pourquoi y saute-t-on si haut ?', 'La Lune attire six fois moins fort que la Terre.', 'Sur la Lune, rien ne nous attire du tout.', 'https://www.esa.int/ESA_Multimedia/Images/2021/09/Moon_facts_Gravity'],
          ['Et qui les a aidés ?', 'Des milliers de gens : ils ont calculé, cousu, vissé, vérifié.', '', 'https://www.nasa.gov/mission/apollo-11/']]]]]] },

    { id: 'phys', nom: 'Physique et chimie', titre: 'Physique et chimie : deux maisons', forme: 'maison', toits: ['#4a78d6', '#3f9f63'], dit: 'Voici deux maisons. Une pièce est aux deux ! Commence où tu veux.', aussi: 'Comment ça marche ? La physique. De quoi c’est fait ? La chimie.', coeurs: [['Physique', 's:gravitation', '#3f6fd8'], ['Chimie', 'm:fiole', '#2f9d63']],
      plus: ['Pourquoi se touchent-elles ?', 'Une bougie brûle : c’est de la chimie. Elle éclaire et chauffe : c’est de la physique. La chaleur est des deux côtés.', ''], branches: [
      ['bouger', 'Bouger', 'c:levier', '#e2643b', 'Pousser, tirer, tomber, tourner.', [
        ['levier', 'Le levier', 's:levier', 'Avec une planche, un enfant soulève un adulte.', N + 'levier', [
          ['Pourquoi est-ce plus facile ?', 'Ton côté est plus long. Tu pousses moins fort, mais sur un plus long chemin.', 'La planche porte une partie du poids. Tu pousses moins fort, sur le même chemin.', 'https://openstax.org/books/college-physics/pages/9-5-simple-machines'],
          ['Et combien de fois moins fort ?', 'Deux fois plus loin du point d’appui, deux fois moins fort.', '', 'https://openstax.org/books/college-physics/pages/9-5-simple-machines']]],
        ['plume', 'La plume', 's:poids', 'Sans air, une plume tombe aussi vite qu’un marteau.', P + 'feuille', [
          ['Alors pourquoi la plume traîne-t-elle ?', 'L’air la freine. Elle est légère et large : cela suffit à la retenir.', 'Elle est légère : la Terre l’attire, mais toujours moins vite.', 'https://science.nasa.gov/resource/the-apollo-15-hammer-feather-drop/'],
          ['Et qui l’a montré ?', 'Un astronaute, sur la Lune, où il n’y a pas d’air. Les deux ont touché le sol ensemble.', '', 'https://nssdc.gsfc.nasa.gov/planetary/lunar/apollo_15_feather_drop.html']]],
        ['tourner', 'La Lune tourne', 's:restreinte', 'La Lune tombe tout le temps, et ne touche jamais la Terre.', P + 'canon', [
          ['Comment est-ce possible ?', 'Elle file sur le côté. Pendant qu’elle tombe, la Terre toute ronde s’en va sous elle.', 'Là-haut, la Terre ne l’attire plus du tout. Alors rien ne peut la faire tomber.', 'https://www.esa.int/kids/en/learn/Our_Universe/Story_of_the_Universe/Gravity'],
          ['Et pourquoi ne ralentit-elle pas ?', 'Là-haut, il n’y a pas d’air pour la freiner.', '', 'https://theconversation.com/explainer-how-do-satellites-orbit-the-earth-28859']]]], 0],
      ['lumiere', 'Lumière', 'c:prisme', '#e0a21b', 'Elle va tout droit, et elle va très vite.', [
        ['ombre', 'L’ombre', 's:ombre', 'Une ombre, c’est un endroit où la lumière n’arrive pas.', N + 'ombre', [
          ['Pourquoi s’allonge-t-elle le soir ?', 'Le Soleil est bas. Sa lumière arrive presque à plat.', 'Le Soleil s’éloigne de nous. Sa lumière est plus faible.', 'https://www.schoolsobservatory.org/things-to-do/why-do-shadows-change-over-time'],
          ['Et pourquoi a-t-elle ta forme ?', 'La lumière va tout droit : elle ne fait pas le tour de toi.', '', 'https://www.pa.uky.edu/sciworks/courses/light/shy.htm']]],
        ['arc', 'L’arc-en-ciel', 'c:arc-en-ciel', 'La lumière blanche cache toutes les couleurs.', X + 'arc', [
          ['Qui les sépare ?', 'Les gouttes de pluie. La lumière s’y plie, et chaque couleur se plie un peu autrement.', 'Le Soleil. Il envoie d’abord du rouge, puis du jaune, puis du bleu.', 'https://www.astronomy.com/science/how-to-read-rainbows/'],
          ['Et pourquoi un arc ?', 'Les gouttes qui te renvoient une couleur forment un cercle. Le sol en cache une partie.', '', 'https://bigthink.com/starts-with-a-bang/rainbow-full-circle/']]],
        ['passe', 'Voir le passé', 's:retard', 'Quand tu regardes une étoile, tu vois le passé.', N + 'retard', [
          ['Pourquoi le passé ?', 'La lumière doit voyager jusqu’à toi. Celle du Soleil met huit minutes.', 'Les étoiles sont vieilles. Quand on est vieux, on brille du passé.', 'https://imagine.gsfc.nasa.gov/features/cosmic/nearest_star_info.html'],
          ['Et une étoile très lointaine ?', 'Sa lumière voyage parfois des centaines d’années. Elle est partie bien avant ta naissance !', '', 'https://openstax.org/books/astronomy/pages/18-1-a-stellar-census']]]], 0],
      ['son', 'Son', 's:trembler', '#8a5bd0', 'Ça tremble, et l’air le raconte à ton oreille.', [
        ['trembler', 'Ça tremble', 'n:regle', 'Tout ce qui sonne tremble.', S + 'regle', [
          ['Comment le son vient-il jusqu’à toi ?', 'L’air tremble de proche en proche, jusqu’à ton oreille.', 'Un peu d’air part de la règle et vole jusqu’à ton oreille.', 'https://www.physicsclassroom.com/class/sound/u11l1a'],
          ['Et sans air ?', 'Pas de son. Dans l’espace, tout se tait.', '', 'https://science.howstuffworks.com/humans-hear-in-space1.htm']]],
        ['corde', 'La corde', 's:aigu', 'Plus la corde est courte, plus le son est aigu.', S + 'corde', [
          ['Pourquoi plus aigu ?', 'Une corde courte va et vient plus vite. Plus vite, c’est plus aigu.', 'Une corde courte est plus légère. Plus léger, c’est plus fort.', 'https://hyperphysics.gsu.edu/hbase/Waves/string.html'],
          ['Et si l’on en prend la moitié ?', 'Elle tremble deux fois plus vite. On entend la même note, plus haut : une octave.', '', 'https://web.physics.ucsb.edu/~lecturedemonstrations/Composer/Pages/44.15.html']]],
        ['vague', 'La vague', 's:voyage', 'Le son est une vague qui voyage.', N + 'voyage', [
          ['L’air voyage-t-il avec elle ?', 'Non. Chaque bout d’air pousse son voisin et revient. Seule la vague avance.', 'Oui. L’air part de la bouche et court jusqu’à l’oreille, comme un vent.', 'https://www.physicsclassroom.com/class/sound/u11l1a'],
          ['Et pourquoi l’orage gronde-t-il après l’éclair ?', 'La lumière arrive presque tout de suite. Le son met environ trois secondes par kilomètre.', '', 'https://www.info.gouv.fr/index.php/actualite/orages-comment-se-proteger']]]], 0],
      ['electricite', 'Électricité', 'c:objet-ampoule', '#d23f6b', 'Un courant qui fait le tour.', [
        ['boucle', 'La boucle', 's:lampe', 'Il faut un tour complet pour allumer la lampe.', N + 'lampe', [
          ['Pourquoi un tour complet ?', 'Le courant part et revient. Coupe le chemin n’importe où, et tout s’arrête.', 'Il en arrive par les deux fils. Un seul fil suffit, mais la lampe éclaire moins.', 'https://www.ukpowernetworks.co.uk/power-up/under-11s/circuits'],
          ['Et que fait l’interrupteur ?', 'Il ouvre et il ferme le chemin, comme un pont-levis.', '', 'https://www.eia.gov/kids/energy-sources/electricity/science-of-electricity.php']]],
        ['metal', 'Le métal', 's:conduire', 'Le métal laisse passer le courant. Le bois, non.', N + 'conduire', [
          ['Pourquoi le métal ?', 'Il est plein de grains minuscules, les électrons, qui passent d’un atome à l’autre.', 'Il est dur et lourd. Le courant passe mieux dans ce qui est lourd.', 'https://www.open.edu/openlearn/science-maths-technology/chemistry/what-metal/content-section-2.1'],
          ['Et pourquoi du plastique autour des fils ?', 'Il bloque le courant et te protège. Une prise, on n’y touche jamais.', '', 'https://www.ukpowernetworks.co.uk/power-up/under-11s/conductors-and-insulators']]],
        ['aimant', 'L’aimant', 'c:aimant', 'Bouger un aimant près d’un fil fabrique du courant.', N + 'induction', [
          ['Où s’en sert-on ?', 'Dans les éoliennes et les barrages : le vent ou l’eau font tourner la machine.', 'Dans les bougies et les feux de bois : la flamme fait bouger un aimant.', 'https://www.eia.gov/energyexplained/electricity/how-electricity-is-generated.php'],
          ['Et qui l’a trouvé ?', 'Faraday. Juste avant, Ørsted avait vu l’inverse : un courant fait bouger une boussole.', '', 'https://aps.org/apsnews/2008/07/1820-oersted-electromagnetism']]]], 0],
      ['chaleur', 'Chaleur', 'c:pop-corn', '#f07a2a', 'Elle est dans les deux maisons !', [
        ['etats', 'La glace fond', 's:fondre', 'La glace, l’eau et la vapeur : la même matière.', K + 'etats', [
          ['Alors, qu’est-ce qui change ?', 'La façon dont ses grains se tiennent : bien serrés, glissants, ou tout à fait libres.', 'Les grains changent. Il y a des grains de glace, des grains d’eau et des grains de vapeur.', 'https://www.nasa.gov/aeronautics/aeronautics-stem/bga/phases-of-matter/'],
          ['Et pourquoi la vapeur soulève-t-elle le couvercle ?', 'Ses grains sont très loin les uns des autres. Il lui faut plus de mille fois plus de place.', '', 'https://van.physics.illinois.edu/ask/listing/30776']]],
        ['pull', 'Le pull', 's:pull', 'Un pull ne chauffe pas !', N + 'pull', [
          ['Alors pourquoi as-tu chaud dedans ?', 'Il garde ta chaleur, avec l’air coincé dans la laine.', 'La laine est chaude. Elle fabrique de la chaleur toute seule.', 'https://www.sciencelearn.org.nz/resources/875-wool-fibre-properties'],
          ['Et un pull sur un glaçon ?', 'Le glaçon fond moins vite ! Le pull freine la chaleur dans les deux sens.', '', 'https://www.questacon.edu.au/learn-and-play/activities/keep-your-cool']]],
        ['agite', 'Ça s’agite', 's:agitation', 'Chaud veut dire : agité.', N + 'agitation', [
          ['Qu’est-ce qui s’agite ?', 'Les grains minuscules dont tout est fait. Plus c’est chaud, plus ils bougent.', 'L’air qui est autour. Les choses, elles, restent tout à fait immobiles.', 'https://www.nasa.gov/aeronautics/aeronautics-stem/bga/phases-of-matter/'],
          ['Et le plus grand froid ?', 'Vers 273 degrés sous zéro, ils ne bougent presque plus. On ne peut pas descendre plus bas.', '', 'https://physicsworld.com/a/zero-point-motion-of-atoms-measured-directly-for-the-first-time/']]]], 2],
      ['melanger', 'Mélanger', 's:refraction', '#2f8fd0', 'On met ensemble, et on peut démêler.', [
        ['sucre', 'Le sucre', 'n:bouteille', 'Le sucre disparaît dans l’eau. Pourtant, il est toujours là.', K + 'sucre', [
          ['Comment le savoir ?', 'L’eau est sucrée ! Et si l’eau s’en va dans l’air, le sucre revient.', 'L’eau ne pèse pas plus lourd. Le sucre n’y est donc plus du tout.', 'https://www.scienceabc.com/pure-sciences/why-does-sugar-disappear-when-it-dissolves-in-water.html'],
          ['Et pourquoi ne le voit-on plus ?', 'Il s’est défait en grains trop petits pour ton œil, glissés entre ceux de l’eau.', '', 'https://www.scienceabc.com/pure-sciences/why-does-sugar-disappear-when-it-dissolves-in-water.html']]],
        ['trier', 'Démêler', 'c:objet-cailloux', 'Du sable, du sel et du fer mélangés ? On peut les trier.', K + 'separer', [
          ['Comment s’y prendre ?', 'Un aimant prend le fer. L’eau emporte le sel. Un filtre garde le sable.', 'On attend. Le fer, le sel et le sable se séparent tout seuls.', 'https://byjus.com/question-answer/how-will-you-separate-common-salt-sand-and-iron-filings-from-their-mixture-1'],
          ['Et pourquoi cela marche-t-il ?', 'Chaque matière a sa façon d’être. On cherche ce qu’elle fait et que les autres ne font pas.', '', 'https://chem.libretexts.org/Bookshelves/Introductory_Chemistry/Introductory_Chemistry_(CK-12)/02:_Matter_and_Change/2.10:_Separating_Mixtures']]],
        ['peinture', 'La peinture', 'a:jeu-couleurs', 'La peinture, c’est une poudre dans un liquide.', J + 'couleurs/', [
          ['À quoi sert le liquide ?', 'À étaler la poudre, et à la coller.', 'À fabriquer la couleur. Sans lui, la poudre est blanche.', 'https://instruct.uwo.ca/earth-sci/089g/paintpigment.pdf'],
          ['Et d’où vient la poudre ?', 'Longtemps, de la terre et des pierres. L’ocre rouge contient du fer, comme la rouille.', '', 'https://cameo.mfa.org/wiki/Red_ochre']]]], 1],
      ['transformer', 'Transformer', 'c:levure', '#b0622a', 'Une matière en devient une autre.', [
        ['bruler', 'Brûler', 'c:combustion', 'Le bois qui brûle devient autre chose.', K + 'reaction', [
          ['Où passe le bois ?', 'Il s’unit à l’oxygène de l’air. Presque tout part en gaz, il reste un peu de cendre.', 'Il disparaît pour toujours. Le feu l’a mangé, et il ne reste plus rien nulle part.', 'https://forestresearch.gov.uk/?p=108300'],
          ['Et peut-on revenir en arrière ?', 'Non. Un glaçon fondu regèle. Une bûche brûlée ne revient jamais.', '', 'https://www.scienceabc.com/pure-sciences/what-happens-to-wood-when-it-burns']]],
        ['pain', 'Le pain', 'c:tartine', 'La levure fait gonfler le pain.', X + 'levure', [
          ['Comment fait-elle ?', 'Elle est vivante. Elle mange du sucre et rejette un gaz : des bulles dans la pâte.', 'Elle fond avec la chaleur du four. C’est le beurre qui fait les bulles.', 'https://www.foodnetwork.com/how-to/packages/food-network-essentials/which-process-used-make-bread-rise'],
          ['Et pourquoi la croûte devient-elle brune ?', 'À grande chaleur, la pâte se transforme encore. Cela donne la couleur et la bonne odeur.', '', 'https://theconversation.edu.au/kitchen-science-from-sizzling-brisket-to-fresh-baked-bread-the-chemical-reaction-that-makes-our-favourite-foods-taste-so-good-58577']]],
        ['chou', 'Le chou rouge', 'm:chou', 'Le jus de chou rouge change de couleur.', X + 'chou', [
          ['Qu’est-ce qui le fait changer ?', 'Le citron le rend rose, le savon le rend vert. Il dit si c’est acide ou non.', 'Le citron le rend plus froid, le savon le rend plus chaud. Il dit la chaleur.', 'https://acs.org/education/activities/red-cabbage-indicator.html'],
          ['Et pourquoi une autre couleur ?', 'Dans l’acide, son colorant change un peu de forme. Autre forme, autre couleur.', '', 'https://davidson.weizmann.ac.il/en/node/5392']]]], 1],
      ['atomes', 'Atomes', 'm:eau', '#4f8a8b', 'Les briques de tout ce que tu touches.', [
        ['briques', 'Les briques', 'm:briques', 'Avec peu de sortes d’atomes, on fait des milliers de choses.', K + 'construire', [
          ['Que veut dire H₂O ?', 'Deux atomes d’hydrogène attachés à un atome d’oxygène : un petit trio d’eau.', 'Deux gouttes d’eau collées à un petit rond d’air : une bulle.'],
          ['Et si l’on ajoute une brique ?', 'Un oxygène de plus, et ce n’est plus de l’eau. On ne peut même plus la boire !', '', 'https://www.poison.org/articles/hydrogen-peroxide']]],
        ['cristal', 'Le grain de sel', 'c:sel', 'Regarde un grain de sel à la loupe : c’est un petit cube.', X + 'sel', [
          ['Qui l’a taillé ?', 'Personne ! Ses atomes se rangent en damier, étage après étage.', 'La mer ! Les vagues l’ont frotté jusqu’à en faire un cube.', 'https://chem.libretexts.org/Ancillary_Materials/Exemplars_and_Case_Studies/Exemplars/Culture/Lattices_and_Unit_Cells_of_Salt'],
          ['Et le flocon ?', 'Les petits trios d’eau se rangent par six. C’est pour cela qu’il a six branches.', '', 'https://www.noaa.gov/stories/how-do-snowflakes-form-science-behind-snow']]],
        ['tableau', 'Le grand tableau', 'm:tableau', 'Une centaine de sortes d’atomes, bien rangées.', K + 'tableau', [
          ['Comment faire tant de choses avec si peu ?', 'Comme des mots avec vingt-six lettres : on les combine.', 'Chaque chose a ses atomes à elle : l’eau en a un, le pain un autre.', 'https://bio.libretexts.org/Courses/Canada_College/Biol_011%3A_Human_Biology/03%3A_Chemistry_of_Life/3.02%3A_Elements_and_Compounds'],
          ['Et d’où viennent-ils ?', 'Les plus simples, du début de l’Univers. Beaucoup d’autres, du cœur des étoiles.', '', 'https://science.nasa.gov/universe/overview/']]]], 1]] },

    { id: 'maths', nom: 'Les nombres et les formes', titre: 'La maison des maths', forme: 'maison', toits: ['#8a5bd0'], dit: 'Voici la maison des maths. Chaque pièce est une façon d’en faire. Commence où tu veux !', aussi: 'Compter n’est qu’une partie des maths.', coeurs: [['Les maths', 'm:maths', '#8a5bd0']],
      plus: ['Et elles servent à quoi ?', 'À toutes les autres matières ! Mesurer un pays, dater une époque, prévoir une chute : il faut des nombres.', ''], branches: [
      ['compter', 'Compter', 'c:objet-boulier', '#e2643b', 'Combien y en a-t-il ?', [
        ['dix', 'Les dizaines', 's:echange', 'Pour compter loin, on fait des paquets de dix.', N + 'echange', [
          ['Pourquoi dix ?', 'Sans doute parce que nous avons dix doigts.', 'Parce que c’est le plus grand des nombres.', 'https://en.wikipedia.org/wiki/10'],
          ['Et peut-on faire autrement ?', 'Oui ! Les ordinateurs comptent par deux. Et les minutes vont par soixante.', '', 'https://web.mae.ufl.edu/uhk/decimal-system.pdf']]],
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
          ['Et sur un ballon ?', 'C’est faux ! Sur une boule, les coins s’ouvrent plus. La règle vaut pour une feuille à plat.', '', 'https://math.hmc.edu/funfacts/spherical-geometry/']]],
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
        ['soixante', 'Les minutes', 'm:minutes', 'Une heure a soixante minutes.', O + 'soixante', [
          ['Pourquoi soixante ?', 'À Babylone, on comptait déjà ainsi. Pourquoi ? Peut-être parce que 60 se partage en 2, 3, 4, 5, 6.', 'C’est le temps d’un tour. Avec cent minutes, le jour serait bien plus long.', 'https://scientificamerican.com/article/experts-time-division-days-hours-minutes'],
          ['Et avant les horloges ?', 'Le jour, une ombre tournait sur un cadran. La nuit, de l’eau coulait d’un vase à un autre.', '', 'https://www.nist.gov/pml/time-and-frequency-division/popular-links/walk-through-time/walk-through-time-early-clocks']]],
        ['cloture', 'Le jardin', 's:carreaux', 'Deux jardins aussi grands peuvent avoir des clôtures différentes.', N + 'carreaux', [
          ['Le rectangle qui a la plus petite clôture ?', 'Le carré. Plus un jardin est long et mince, plus son tour est long.', 'Le plus long et le plus mince. Il a deux tout petits côtés.'],
          ['Et si toutes les formes sont permises ?', 'Le rond gagne. La bulle de savon fait pareil : elle est ronde.', '', 'https://math.berkeley.edu/~hutching/pub/bubbles.html']]]]],
      ['hasard', 'Hasard', 's:deuxdes', '#d23f6b', 'On ne sait pas, mais on peut compter ses chances.', [
        ['sac', 'Le sac', 's:sac', 'Trois billes rouges et une bleue : on tire sans regarder.', N + 'sac', [
          ['Laquelle va sortir ?', 'Plus souvent une rouge. Mais la bleue peut sortir !', 'Une rouge, à tous les coups : il y en a davantage.'],
          ['Et si l’on recommence mille fois ?', 'Environ trois rouges sur quatre. Avec beaucoup d’essais, on y voit plus clair.', '']]],
        ['piece', 'La pièce', 's:memoire', 'Une pièce n’a pas de mémoire.', N + 'memoire', [
          ['Cinq fois pile de suite. Et maintenant ?', 'Une chance sur deux, comme toujours.', 'Plutôt face : c’est son tour, maintenant.'],
          ['Et pourquoi croit-on le contraire ?', 'Six pile de suite, c’est rare. Mais les cinq premiers sont déjà faits !', '']]],
        ['des', 'Deux dés', 's:millefois', 'Avec deux dés, c’est le 7 qui sort le plus.', N + 'deuxdes', [
          ['Pourquoi le 7 ?', 'Il y a six façons de le faire, et une seule de faire 12.', 'Le 7 porte bonheur. Les dés tombent mieux dessus.'],
          ['Et avec un seul dé ?', 'Personne ne gagne : chaque face a une chance sur six.', '']]]]]] },

    { id: 'vie', nom: 'Le vivant', titre: 'La maison du vivant', forme: 'maison', toits: ['#4fa860'], dit: 'Voici la maison du vivant. Chaque pièce montre un côté de la vie. Commence où tu veux !', aussi: 'Une fourmi, un chêne, toi : tout cela vit.', coeurs: [['Le vivant', 'c:arbres', '#2f9d63']],
      plus: ['Qu’est-ce qui vit ?', 'Ce qui se nourrit, grandit, et peut faire des petits. Un caillou ne fait rien de cela. Pour les virus, on discute encore !', ''], branches: [
      ['cellules', 'Cellules', 's:troiscellules', '#d23f6b', 'Tout ce qui vit est fait de petites cases.', [
        ['oignon', 'L’oignon', 'c:oignon', 'Une peau d’oignon, au microscope : des cases bien rangées.', N + 'oignon', [
          ['Et toi, de quoi es-tu fait ?', 'De cellules aussi ! Des milliers de milliards, de près de deux cents sortes.', 'De chair et d’os, sans aucune case. Seules les plantes en ont.', 'https://pubmed.ncbi.nlm.nih.gov/27541692/'],
          ['Et d’où vient le mot « cellule » ?', 'En 1665, Robert Hooke voit des cases dans du liège. Il pense aux petites chambres des moines.', '', 'https://ucmp.berkeley.edu/history/hooke.html']]],
        ['deux', 'Une, puis deux', 's:milliards', 'Une cellule se coupe en deux, et en voilà deux entières.', N + 'milliards', [
          ['Comment un bébé grandit-il ?', 'Ses cellules se multiplient : une, deux, quatre, huit… Et chacune reste petite.', 'Ses cellules gonflent comme des ballons. Leur nombre ne change jamais.', 'https://en.wikipedia.org/wiki/Cell_division'],
          ['Et quand tu t’écorches ?', 'Des cellules se multiplient, d’autres avancent depuis le bord, et le trou se referme.', '', 'https://askabiologist.asu.edu/cell-division'],
          ['Et pourquoi pas une seule cellule géante ?', 'Tout y entre par le bord. Trop grosse, son milieu manquerait de tout.', '', 'https://www2.nau.edu/lrm22/lessons/cell_size/cell_size.html']]],
        ['adn', 'Le plan', 's:adn', 'Dans presque chaque cellule, il y a un plan écrit avec quatre lettres.', N + 'adn', [
          ['Que dit ce plan ?', 'Comment fabriquer les pièces du corps. Il se lit trois lettres à la fois.', 'Ce que tu feras demain. Il change chaque jour, avec ton humeur.', 'https://www.genome.gov/genetics-glossary/Codon'],
          ['Et d’où vient le tien ?', 'De deux personnes, une moitié chacune. Et le mélange est tout neuf : c’est toi.', '', 'https://www.genome.gov/Pages/Education/Modules/BasicsPresentation.pdf'],
          ['Et les vrais jumeaux ?', 'Au début, ils étaient une seule cellule. Elle a donné deux bébés, avec presque le même plan.', '', 'https://www.livescience.com/identical-twins-dont-share-all-dna.html']]]]],
      ['plantes', 'Plantes', 's:graine', '#4d9a3a', 'Elles fabriquent leur repas elles-mêmes.', [
        ['saule', 'Le saule', 's:saule', 'Un arbre est très lourd. D’où vient tout ce bois ?', N + 'saule', [
          ['Mange-t-il la terre ?', 'Presque pas ! En cinq ans, un saule a pris 74 kilos, et la terre du pot, presque rien perdu.', 'Oui. Ses racines avalent la terre, et le pot se vide un peu chaque année.', 'https://employees.csbsju.edu/SSAUPE/biol115/van_helmont.htm'],
          ['Alors, de quoi est fait le bois ?', 'Surtout d’air et d’eau. La feuille prend un gaz dans l’air, et la lumière donne la force.', '', 'https://www.canr.msu.edu/news/where_do_trees_get_their_mass_from'],
          ['Et pourquoi Van Helmont s’est-il trompé ?', 'Il a cru que c’était l’eau, toute seule. Il n’a pas pensé à l’air : on ne le voit pas.', '', 'https://employees.csbsju.edu/SSAUPE/biol115/van_helmont.htm']]],
        ['feuille', 'La feuille', 's:feuille', 'Une feuille fabrique du sucre avec de la lumière.', N + 'feuille', [
          ['Pourquoi est-elle verte ?', 'Elle garde surtout le rouge et le bleu. Elle te renvoie du vert.', 'Elle boit le vert dans la terre. C’est l’eau qui est verte.', 'https://www.jic.ac.uk/blog/why-are-plants-green/'],
          ['Et à l’automne ?', 'Le vert disparaît. Le jaune était déjà là, caché dessous.', '', 'https://espacepourlavie.ca/les-couleurs-dautomne-des-arbres'],
          ['Et pourquoi l’arbre lâche-t-il ses feuilles ?', 'Une feuille perd de l’eau sans arrêt. L’hiver, l’arbre en trouve trop peu pour les garder.', '', 'https://www.waldwissen.net/fr/habitat-forestier/arbres-et-arbustes/le-mystere-des-couleurs-du-feuillage-en-automne']]],
        ['fleur', 'La fleur', 'c:colibri', 'Une fleur appelle quelqu’un.', N + 'fleurfruit', [
          ['À quoi sert sa couleur ?', 'À être vue. Une bête vient boire le sucre, et repart avec du pollen.', 'À avoir chaud. Une fleur rouge a plus chaud qu’une fleur blanche.', 'https://www.fs.usda.gov/wildflowers/pollinators/Plant_Strategies/visualcues.shtml'],
          ['Et pourquoi transporter du pollen ?', 'Sur une autre fleur, il aide à faire des graines. La plante, elle, ne peut pas marcher.', '', 'https://www.fs.usda.gov/wildflowers/pollinators/importance.shtml'],
          ['Et les fleurs qu’on ne remarque pas ?', 'Celles de l’herbe comptent sur le vent. Le vent n’a pas d’yeux : pas besoin de couleur !', '', 'https://fs.usda.gov/wildflowers/pollinators/wind.shtml']]]]],
      ['animaux', 'Animaux', 'c:axolotl', '#e2643b', 'Des millions de sortes, une seule grande famille.', [
        ['papillon', 'Le papillon', 's:deuxvies', 'La chenille et le papillon sont le même animal.', N + 'deuxvies', [
          ['À quoi bon changer de corps ?', 'La chenille mange des feuilles, le papillon boit aux fleurs. Ils ne se gênent pas.', 'Ce sont deux animaux. Le papillon a mangé la chenille dans son cocon.', 'https://www.nationalgeographic.com/animals/article/science-of-metamorphosis-butterflies-caterpillars'],
          ['Et que se passe-t-il dans la chrysalide ?', 'Une grande partie du corps se défait, puis se reconstruit autrement, avec des ailes.', '', 'https://www.scientificamerican.com/article/caterpillar-butterfly-metamorphosis-explainer/'],
          ['Et se souvient-il d’avoir été chenille ?', 'Un peu, peut-être. Des papillons de nuit évitaient une odeur apprise quand ils étaient chenilles.', '', 'https://pubmed.ncbi.nlm.nih.gov/18320055/']]],
        ['becs', 'Les becs', 's:becs', 'Aux îles Galápagos, chaque sorte de pinson a son bec.', N + 'becs', [
          ['Qui a changé les becs ?', 'Personne. Quand il ne reste que de grosses graines, les gros becs survivent mieux.', 'Chaque oiseau a tiré sur son bec, jusqu’à ce qu’il ait la bonne taille.', 'https://www.pbs.org/wgbh/evolution/library/01/6/l_016_01.html'],
          ['Et les petits ?', 'Leur bec ressemble à celui des parents. Quand un bec aide à vivre, il devient plus courant.', '', 'https://www.open.edu/openlearn/science-maths-technology/migration/content-section-3.4'],
          ['Et l’a-t-on vraiment vu ?', 'Oui. Après la sécheresse de 1977, Rosemary et Peter Grant ont mesuré des becs plus gros.', '', 'https://www.pbs.org/wgbh/evolution/library/01/6/l_016_01.html']]],
        ['cousins', 'Nos cousins', 's:cousins', 'Le chimpanzé est notre cousin, pas notre grand-père.', N + 'cousins', [
          ['Qu’est-ce que cela veut dire ?', 'Il y a des millions d’années, nous avions les mêmes ancêtres. Puis chacun a pris son chemin.', 'Un chimpanzé s’est levé un matin, il a marché debout, et il est devenu un humain.', 'https://humanorigins.si.edu/education/how-do-we-know/how-do-we-know-humans-are-primates'],
          ['Et avec un arbre ?', 'Cousins aussi, de très loin ! Son plan est écrit avec les mêmes quatre lettres.', '', 'https://www.mun.ca/biology/scarr/Universal_Genetic_Code.html'],
          ['Et comment le sait-on ?', 'On compare les plans. Moins il y a de différences, plus les cousins sont proches.', '', 'https://www.amnh.org/exhibitions/permanent/human-origins/understanding-our-past/dna-comparing-humans-and-chimps']]]]],
      ['corps', 'Ton corps', 's:pouls', '#2f8fd0', 'Tout y travaille ensemble, même quand tu dors.', [
        ['coeur', 'Le cœur', 's:pompes', 'Ton cœur bat environ cent mille fois par jour.', N + 'pouls', [
          ['Pourquoi va-t-il plus vite quand tu cours ?', 'Tes muscles veulent plus d’oxygène. Le sang doit l’apporter plus vite.', 'Tes pieds tapent le sol, et le cœur copie le bruit de tes pas.', 'https://kidshealth.org/en/kids/heart.html'],
          ['Et pourquoi a-t-il deux côtés ?', 'Un côté envoie le sang aux poumons. L’autre l’envoie partout ailleurs.', '', 'https://kidshealth.org/en/kids/heart.html'],
          ['Et le cœur d’une souris ?', 'Environ 600 coups par minute ! Un tout petit corps perd vite sa chaleur, et dépense beaucoup.', '', 'https://www.informatics.jax.org/mgihome/other/mouse_facts1.shtml']]],
        ['souffle', 'Le souffle', 's:souffle', 'Tu respires sans y penser.', N + 'souffle', [
          ['Qui fait entrer l’air ?', 'Un muscle, sous tes poumons. Il descend, la place grandit, et l’air entre.', 'Le vent. Il pousse l’air dans ton nez, et ton ventre le repousse.', 'https://www.nhlbi.nih.gov/health/lungs/breathing-benefits'],
          ['Et à quoi sert cet air ?', 'Son oxygène aide à brûler le sucre, tout doucement. Voilà ta force et ta chaleur.', '', 'https://www.nhlbi.nih.gov/health/lungs/breathing-benefits']]],
        ['vaccin', 'Le vaccin', 's:vaccin', 'Un vaccin, c’est un entraînement.', N + 'vaccin', [
          ['À quoi ton corps s’entraîne-t-il ?', 'À reconnaître un microbe. Le jour où il vient, tes gardes sont déjà prêts.', 'À ne plus avoir peur des piqûres. Le microbe, lui, s’en va tout seul.', 'https://who.int/news-room/feature-stories/detail/how-do-vaccines-work'],
          ['Et d’où vient ce mot ?', 'Du latin vacca, la vache ! Jenner protégeait les gens avec une maladie des vaches.', '', 'https://wwwnc.cdc.gov/eid/article/17/4/et-1704_article'],
          ['Et pourquoi à plusieurs ?', 'Si presque tous sont protégés, le microbe circule bien moins. Les bébés aussi risquent moins.', '', 'https://royalsociety.org/current-topics/health/vaccines-q-a/what-is-herd-immunity/']]]]],
      ['ensemble', 'Vivre ensemble', 's:quimange', '#e0a21b', 'Personne ne vit tout seul.', [
        ['loutre', 'La loutre', 's:loutre', 'Une loutre protège une forêt, sous la mer.', N + 'loutre', [
          ['Comment fait-elle ?', 'Elle mange les oursins. Sans elle, ils broutent presque toutes les grandes algues.', 'Elle plante des algues au fond de l’eau, une par une, avec ses pattes.', 'https://usgs.gov/centers/werc/news/emeritus-and-distinguished-alumni-profile-jim-estes-explains-how-sea-otters-run'],
          ['Et comment l’a-t-on compris ?', 'En comparant deux îles. Avec loutres, une forêt. Sans loutres, des oursins partout.', '', 'https://usgs.gov/centers/werc/news/emeritus-and-distinguished-alumni-profile-jim-estes-explains-how-sea-otters-run']]],
        ['morte', 'Rien ne se perd', 's:feuillemorte', 'Chaque automne, des feuilles tombent. Le sol ne déborde jamais.', N + 'feuillemorte', [
          ['Où vont-elles ?', 'Des vers, des champignons et des bactéries les mangent. Il reste de quoi nourrir l’arbre.', 'Le vent les emporte toutes jusqu’à la mer, et les poissons les mangent.', 'https://mdc.mo.gov/blogs/discover-nature-notes/decomposers'],
          ['Et si personne ne les mangeait ?', 'Elles s’empileraient, et les plantes n’auraient bientôt plus de quoi pousser.', '', 'https://soil.evs.buffalo.edu/index.php/Decomposing']]],
        ['buse', 'La buse', 's:pyramide', 'Beaucoup d’herbe, moins de souris, très peu de buses.', N + 'pyramide', [
          ['Pourquoi si peu de buses ?', 'À chaque repas, presque toute l’énergie sert à vivre. Il en passe environ un dixième.', 'Les buses ne s’aiment pas. Chacune chasse toutes les autres de la forêt.', 'https://education.nationalgeographic.org/resource/energy-flow-and-10-percent-rule/'],
          ['Et d’où vient cette énergie ?', 'Du Soleil ! L’herbe la prend, la souris mange l’herbe, la buse mange la souris.', '', 'https://education.nationalgeographic.org/resource/energy-flow-and-10-percent-rule/'],
          ['Et s’il y a soudain beaucoup de souris ?', 'Les buses en mangent plus. Dans certains pays, elles ont aussi plus de petits, ces années-là.', '', 'https://munin.uit.no/bitstream/10037/17141/2/article.pdf']]]]]] },

    { id: 'mots', nom: 'Les mots', titre: 'La maison des mots', forme: 'maison', toits: ['#c0405a'], dit: 'Voici la maison des mots. Chaque pièce montre ce qu’on en fait. Commence où tu veux !', aussi: 'On parle, on écrit, et les mots voyagent.', coeurs: [['Les mots', 'm:bulles', '#c0405a']],
      plus: ['Combien de langues ?', 'Environ sept mille. Mais la moitié des gens en parlent une vingtaine. Beaucoup de petites langues ont besoin qu’on les parle.', 'https://ethnologue.com/insights/how-many-languages'], branches: [
      ['sons', 'Parler', 'm:bouche', '#e2643b', 'Bien avant d’écrire, on a parlé.', [
        ['voix', 'La voix', 'm:bouche', 'Ta voix est un instrument, et tu l’as toujours sur toi.', S + 'voix', [
          ['Qu’est-ce qui tremble ?', 'Deux petits plis, dans ta gorge. Pose ta main dessus et dis « aaa » : tu les sens.', 'Tes dents. Si tu les serres très fort, plus aucun son ne sort.', 'https://www.nidcd.nih.gov/news/multimedia/how-does-human-body-produce-voice-and-speech-text-version'],
          ['Et comment faire « a », puis « ou » ?', 'Les plis tremblent pareil. C’est ta bouche qui change de forme.', '', 'https://www.nidcd.nih.gov/news/multimedia/how-does-human-body-produce-voice-and-speech-text-version']]],
        ['tons', 'Le ton', 'm:tons', 'En chinois, la mélodie change le mot.', J + 'langues/', [
          ['Que change un ton ?', 'Le sens ! Mā, tout en haut : maman. Mǎ, qui plonge et remonte : cheval.', 'Rien du tout. C’est seulement plus joli quand on chante.', 'https://www.phonetik.uni-muenchen.de/studium/skripten/languagedemos/Demos/mandarin.html'],
          ['Et en français ?', 'La voix monte aussi, mais pour demander : « Tu viens ? » Le mot, lui, ne change pas.', '', 'https://sherpas.com/blog/intonation-francais/']]],
        ['rime', 'La rime', 'r:corbeau', 'Le Corbeau et le Renard : les fins de vers se répondent.', J + 'recits/#corbeau', [
          ['À quoi sert une rime ?', 'À retenir. Si un mot t’échappe, le son qui revient t’aide à le retrouver.', 'À écrire plus vite. Un mot qui rime a toujours moins de lettres.', 'https://academic.oup.com/book/53811'],
          ['Et La Fontaine a-t-il inventé l’histoire ?', 'Non. Une fable grecque, qu’on dit d’Ésope, la racontait bien avant lui.', '', 'https://essentiels.bnf.fr/fr/extrait/6104b46f-c8a6-403b-a19a-a774aca8d49e-corbeau-et-renard-par-esope']]]]],
      ['ecrire', 'Écrire', 'c:objet-plume', '#3f6fd8', 'Dessiner la parole, pour qu’elle reste.', [
        ['a', 'La lettre A', 'y:boeuf', 'Retourne un A : voilà une tête de bœuf, avec ses cornes.', O + 'alphabet', [
          ['Pourquoi un bœuf ?', 'Bœuf se disait aleph. Le dessin servait sans doute à noter le premier son du mot.', 'Les premiers livres parlaient de bœufs. Il fallait écrire ce mot plus vite.', 'https://www.etymonline.com/word/alpha'],
          ['Et comment est-il arrivé jusqu’ici ?', 'Des Phéniciens aux Grecs, aux Étrusques, puis aux Romains. En chemin, on l’a tourné.', '', 'https://en.wikipedia.org/wiki/A'],
          ['Et d’où vient le mot « alphabet » ?', 'Des deux premières lettres grecques, alpha et bêta. Avant elles : aleph et beth, bœuf et maison !', '', 'https://www.merriam-webster.com/dictionary/alphabet']]],
        ['montagne', 'La montagne', 'y:hanzi', 'En chinois, le mot montagne ressemble à une montagne.', J + 'films/#hanzi', [
          ['Tous les caractères sont-ils des dessins ?', 'Non, très peu. La plupart ont deux parties : une pour le sens, une pour le son.', 'Oui. Il suffit de bien regarder, et on les comprend tous sans apprendre.', 'https://commons.princeton.edu/chinesecharacters/the-6-formation-of-characters/'],
          ['Et un exemple ?', 'Pour mā, maman : à gauche la femme, pour le sens. À droite le cheval, mǎ, pour le son.', '', 'https://commons.princeton.edu/chinesecharacters/%E5%A6%88/'],
          ['Et pourquoi garder ce système ?', 'À Pékin et à Canton, on parle très différemment. Mais à l’école, on apprend la même écriture.', '', 'https://languagelog.ldc.upenn.edu/nll/?p=548']]],
        ['muettes', 'L’orthographe', 'c:objet-machine', 'Vingt-six lettres, et plus de trente sons.', J + 'lecture/', [
          ['Pourquoi C et H ensemble ?', 'Il manquait une lettre pour ce son. On en a mis deux.', 'C’est une vieille faute que personne n’a corrigée.', 'https://en.wikipedia.org/wiki/Ch_(digraph)'],
          ['Et pourquoi des lettres muettes ?', 'Souvent, on les disait autrefois. Et elles aident : grand, parce qu’on dit grande.', '', 'https://vitrinelinguistique.oqlf.gouv.qc.ca/23737/lorthographe/problemes-lies-aux-consonnes/generalites-sur-les-consonnes-finales-muettes']]]]],
      ['phrase', 'La phrase', 'm:ordre', '#2f9d63', 'Des mots bien rangés, et l’on se comprend.', [
        ['ordre', 'L’ordre', 'm:ordre', 'Le chat suit le chien. Le chien suit le chat.', J + 'grammaire/', [
          ['Mêmes mots, autre histoire. Pourquoi ?', 'En français, la place dit qui agit. Le premier, c’est lui qui suit.', 'C’est la même histoire. L’ordre sert juste à faire joli.'],
          ['Et ailleurs ?', 'En japonais, le verbe attend la fin. De petits mots disent qui fait quoi.', '', 'https://human.libretexts.org/Bookshelves/Languages/Japanese/Japanese_Introductory_1_(Hamada)/03%3A_Welcome_to_Japanese_Learning_Communities_(2)/3.01%3A_Japanese_Word_Order'],
          ['Et en latin ?', 'La fin du mot dit qui agit. On peut changer l’ordre, et l’histoire reste la même.', '', 'https://en.wikipedia.org/wiki/Latin_syntax']]],
        ['accord', 'L’accord', 'm:chats', 'Le petit chat dort. Les petits chats dorment.', J + 'grammaire/', [
          ['Pourquoi tout change-t-il ensemble ?', 'Les mots qui vont ensemble se font signe. On voit ainsi lequel va avec lequel.', 'Pour rendre la dictée plus difficile. Cela ne sert à rien d’autre.', 'https://vitrinelinguistique.oqlf.gouv.qc.ca/24307/la-grammaire/la-grammaire-actuelle/les-classes-de-mots-et-les-groupes/les-donneurs-daccord-et-les-receveurs-daccord'],
          ['Et l’entend-on ?', 'Très peu ! Chat et chats se disent pareil. C’est « les » qui prévient ton oreille.', '', 'https://human.libretexts.org/Courses/Palomar_College/FREN_140:_Basic_French_Pronunciation/02:_Written_vs._Spoken_French/2.02:_Silent_Letters_at_the_End_of_Words']]],
        ['virgule', 'La virgule', 'm:virgule', '« On mange, les enfants ! » « On mange les enfants ! »', J + 'raconter/', [
          ['Que fait la virgule ?', 'Elle sépare. Avec elle, on parle aux enfants. Sans elle, on les mange !', 'Elle décore. Les deux phrases disent exactement la même chose.'],
          ['Et avant les virgules ?', 'Les Romains écrivaient souvent sans aucun espace. Pour comprendre, on lisait tout haut.', '', 'https://en.wikipedia.org/wiki/Scriptio_continua']]]]],
      ['voyage', 'En voyage', 'm:tasse', '#e0a21b', 'Un mot passe les frontières sans passeport.', [
        ['the', 'Le thé', 'm:tasse', 'Thé, tea, chaï : tous ces mots sont partis de Chine.', O + 'the', [
          ['Pourquoi deux sortes de noms ?', 'Par la mer, on a surtout pris « té ». Par la terre, plutôt « tcha ».', 'Le thé vert se dit toujours thé, et le noir toujours chaï.', 'https://wals.info/chapter/138'],
          ['Et pourquoi « té » par la mer ?', 'Les bateaux hollandais l’achetaient dans un coin de Chine où l’on disait té.', '', 'https://wals.info/chapter/138']]],
        ['orange', 'L’orange', 'm:orange', 'Le fruit est venu d’Asie, avec son nom.', O + 'orange', [
          ['Le fruit ou la couleur : qui fut le premier ?', 'Le fruit ! Il est arrivé avec son nom, et la couleur le lui a pris.', 'La couleur ! On a nommé le fruit après, parce qu’il était orange.', 'https://www.etymonline.com/word/Orange'],
          ['Et où est passé le n ?', 'En arabe, on dit naranj. En route, le n du début est tombé.', '', 'https://fr.wiktionary.org/wiki/orange']]],
        ['tennis', 'Le tennis', 'm:tennis', 'Un mot sans doute parti de France, et revenu d’Angleterre.', J + 'anglais/', [
          ['Quel mot se cache dans « tennis » ?', '« Tenez ! » C’est sans doute ce qu’on criait en lançant la balle.', '« Dix », en anglais. On jouait à dix, cinq de chaque côté.', 'https://www.etymonline.com/fr/word/tennis'],
          ['Et pourquoi revient-il changé ?', 'Chacun le dit avec sa bouche. En voyage, un mot s’use comme un galet dans la rivière.', '', 'https://wordhistories.net/2016/07/17/tennis/']]]]],
      ['familles', 'Familles', 'v:pleinelune', '#8a5bd0', 'Des langues se ressemblent, comme des cousines.', [
        ['latin', 'Filles du latin', 'v:pleinelune', 'Lune en français, luna en espagnol, luna en italien.', J + 'espagnol/', [
          ['Pourquoi se ressemblent-elles ?', 'Elles viennent du latin, la langue des Romains. Chacune a changé de son côté.', 'Elles se sont copiées il y a peu, pour aider les voyageurs.', 'https://www.worldhistory.org/Indo-European_Languages'],
          ['Et moon, Mond ?', 'Une autre branche. L’anglais et l’allemand sont cousins, eux aussi.', '', 'https://www.worldhistory.org/Indo-European_Languages'],
          ['Et le latin a-t-il des cousins ?', 'Oui : le grec, le russe, l’hindi. Leur ancêtre a des milliers d’années. Personne ne l’a écrit.', '', 'https://www.worldhistory.org/Indo-European_Languages']]],
        ['gant', 'Mots collés', 'm:gant', 'En allemand, un gant se dit Handschuh : la chaussure de la main !', J + 'allemand/', [
          ['Pourquoi coller des mots ?', 'On en fabrique un nouveau avec ceux que tout le monde connaît déjà.', 'Pour aller plus vite. Il n’y a pas d’espace sur leurs claviers.', 'https://en.wiktionary.org/wiki/Handschuh'],
          ['Et en français ?', 'Nous aussi ! Un portemanteau, un tire-bouchon, un arc-en-ciel.', '']]],
        ['papouasie', '800 langues', 'g:Papouasie-Nouvelle-Guinée', 'Un seul pays, et plus de 800 langues.', J + 'tour-du-monde/', [
          ['Pourquoi tant de langues ici ?', 'Montagnes et forêts séparent les vallées. Et chaque groupe tient à la sienne.', 'Une loi demande à chaque village d’en inventer une nouvelle.', 'https://www.omniglot.com/language/articles/pnglanguages.htm'],
          ['Et si plus aucun enfant ne parle une langue ?', 'Elle se tait. Parfois, on la réveille : l’hébreu est redevenu une langue de tous les jours.', '', 'https://www.nationalgeographic.com/history/article/hebrew-wasnt-spoken-for-2000-years-heres-how-it-was-revived']], 'Papouasie-Nouvelle-Guinée']]]] },

    { id: 'mus', nom: 'La musique', titre: 'La maison de la musique', forme: 'maison', toits: ['#2f8fd0'], dit: 'Voici la maison de la musique. Chaque pièce a ses sons. Commence où tu veux !', aussi: 'Du temps, des sons, et des gens ensemble.', coeurs: [['La musique', 's:aigu', '#8a5bd0']],
      plus: ['Et partout sur la Terre ?', 'On chante dans tous les peuples que l’on connaît. Mais les notes, les instruments et les gammes changent beaucoup.', ''], branches: [
      ['rythme', 'Rythme', 's:trembler', '#e2643b', 'Le temps, découpé en parts.', [
        ['battement', 'Le battement', 's:pouls', 'Ton pied tape tout seul : c’est le battement.', J + 'regards/#battement', [
          ['Et si personne ne le joue ?', 'Il continue dans ta tête. Ton cerveau devine le coup suivant.', 'Il s’arrête. Il faut un tambour pour le remettre en marche.', 'https://pmc.ncbi.nlm.nih.gov/articles/PMC5490067'],
          ['Et le rythme, alors ?', 'Le battement est régulier, comme des pas. Le rythme danse dessus : long, court, silence.', '', 'https://classicsforkids.com/wp-content/uploads/2023/09/Beethoven-Lesson-Plans-K-2.pdf']]],
        ['cloche', 'La cloche', 'q:agbadza', 'L’Agbadza, au Ghana et au Togo : une cloche guide tout le monde.', J + 'grandes-musiques/#agbadza', [
          ['Pourquoi une cloche ?', 'On l’entend au-dessus des tambours. Chacun se cale sur elle.', 'Elle annonce la fin. Quand elle sonne, on range les tambours.', 'https://en.wikipedia.org/wiki/Ewe_drumming'],
          ['Et comment jouer trois contre deux ?', 'Compte six petits temps. L’un frappe un temps sur deux, l’autre un temps sur trois.', ''],
          ['Et quand frappent-ils ensemble ?', 'Tous les six temps. Six est le premier nombre à la fois dans la table de 2 et dans celle de 3.', '']], 'Ghana'],
        ['silence', 'Le silence', 'm:pause', 'Un silence s’écrit, et il se joue.', J + 'rythmes/', [
          ['À quoi sert-il ?', 'Il fait attendre la suite. Sans lui, la musique ne respire pas.', 'Il sert à tourner la page. On ne le compte pas.', 'https://collaborate.princeton.edu/en/publications/silences-in-music-are-musical-not-silent-an-exploratory-study-of-/'],
          ['Et peut-on en faire toute une œuvre ?', 'John Cage l’a fait en 1952 : 4 minutes 33 sans jouer. On écoute la salle.', '', 'https://www.moma.org/collection/works/163616']]],
        ['vitesse', 'La vitesse', 'q:montagne', 'Chez les trolls de Grieg, un seul petit air, toujours plus vite.', J + 'grandes-musiques/#montagne', [
          ['Pourquoi cela fait-il peur ?', 'Tout grandit ensemble : plus vite, plus fort, plus haut. On sent que cela va éclater.', 'Parce que l’air change sans arrêt. On ne reconnaît plus jamais rien.', 'https://en.wikipedia.org/wiki/In_the_Hall_of_the_Mountain_King'],
          ['Et si on le joue lentement ?', 'C’est le même air, mais il se promène. La vitesse change l’humeur.', '']], 'Norvège']]],
      ['melodie', 'Mélodie', 'c:objet-partition', '#2f8fd0', 'Un chemin qui monte et qui descend.', [
        ['aigu', 'Grave, aigu', 's:demitons', 'Du ronron du chat au chant du merle.', J + 'notes/', [
          ['Qu’est-ce qu’un son aigu ?', 'Un son qui tremble vite. Le la du diapason : 440 fois par seconde.', 'Un son très fort. On l’entend de l’autre côté de la rue.', 'https://www.iso.org/fr/standard/3601.html'],
          ['Et pourquoi dit-on « haut » ?', 'C’est une image. En persan, on dit plutôt un son mince, et un son épais.', '', 'https://www.psychologicalscience.org/publications/observer/obsonline/metaphors-for-musical-pitch-vary-across-languages-but-the-basic-principles-are-the-same.html']]],
        ['doremi', 'Do, ré, mi', 'c:objet-partition', 'Ces noms viennent d’un chant, il y a mille ans.', O + 'notes', [
          ['Comment les a-t-on choisis ?', 'Le début de chaque vers : ut, ré, mi, fa, sol, la. Chaque vers montait d’une note.', 'Le début du prénom de sept musiciens : Dominique, Rémi, Michel…', 'https://www.christianitytoday.com/history/issues/issue-93/original-do-re-mi.html'],
          ['Et do ? Et si ?', 'Ut se chantait mal. Dans les années 1600, un Italien, Doni, a préféré do. Le si est venu bien après.', '', 'https://en.wikipedia.org/wiki/Giovanni_Battista_Doni']]],
        ['cinq', 'Cinq notes', 'q:jasmin', 'La fleur de jasmin, une chanson de Chine : cinq notes suffisent.', J + 'grandes-musiques/#jasmin', [
          ['Est-ce seulement en Chine ?', 'Non. On les trouve aussi en Écosse, en Afrique de l’Ouest et dans le blues.', 'Oui. Partout ailleurs, il faut au moins douze notes pour chanter.', 'https://isle.hanover.edu/isle3/Ch13Music/Ch13Pentatonic.html'],
          ['Et pourquoi sonnent-elles bien ensemble ?', 'Dans cette gamme, aucune n’est collée à sa voisine. Rien ne frotte.', '', 'https://en.wikipedia.org/wiki/Pentatonic_scale']]],
        ['motif', 'Le motif', 'q:cinquieme', 'Ta-ta-ta-taaa : quatre notes de Beethoven, et tout un orage.', J + 'grandes-musiques/#cinquieme', [
          ['Comment en faire toute une musique ?', 'On les répète partout, plus haut, plus bas, plus doux. On les reconnaît toujours.', 'On les joue une seule fois, au début. Ensuite, tout est nouveau.', 'https://en.wikipedia.org/wiki/Symphony_No._5_(Beethoven)'],
          ['Et si on les tape sur une table ?', 'On les reconnaît encore ! Il n’y a plus de hauteur, mais le rythme suffit.', '']], 'Autriche']]],
      ['ensemble', 'Ensemble', 's:accord', '#d23f6b', 'Plusieurs sons à la fois.', [
        ['quinte', 'La quinte', 's:rapports', 'Do et sol, ensemble : c’est large et calme.', S + 'quinte', [
          ['Pourquoi vont-elles si bien ensemble ?', 'Quand l’une tremble deux fois, l’autre tremble trois fois. Elles se retrouvent sans cesse.', 'Elles ont la même couleur sur le piano. Une blanche va avec une blanche.', 'https://en.wikipedia.org/wiki/Perfect_fifth'],
          ['Et est-ce vrai pour toutes les oreilles ?', 'Pas tout à fait. En Amazonie, les Tsimane trouvent les sons qui frottent tout aussi beaux.', '', 'https://news.mit.edu/2016/music-tastes-cultural-not-hardwired-brain-0713']]],
        ['prelude', 'Le prélude', 'e:prelude', 'Bach prend un accord, et joue ses notes une par une.', J + 'grandes-musiques/#prelude', [
          ['Où est la mélodie ?', 'Presque nulle part ! C’est l’accord qui change, et on a envie de la suite.', 'Elle est cachée. Il faut jouer la page à l’envers pour l’entendre.', 'https://www.udiscovermusic.com/classical-features/bach-prelude-c-major/'],
          ['Et que veut dire « bien tempéré » ?', 'Bien accordé : on peut jouer dans tous les tons sans que cela sonne faux.', '', 'https://en.wikipedia.org/wiki/Well_temperament'],
          ['Et pourquoi est-ce si difficile ?', 'Douze quintes justes dépassent un peu sept octaves. Il faut bien cacher ce petit reste.', '']]],
        ['orchestre', 'L’orchestre', 'e:cinquieme', 'La Cinquième de Beethoven : quatre notes, et tout l’orchestre répond.', J + 'musee/#cinquieme', [
          ['Comment jouer à cent sans se perdre ?', 'On écoute les autres, et on suit le chef. Sa main dit quand, et comment.', 'Chacun joue à son tour, du plus petit au plus grand.', 'https://www.southbankcentre.co.uk/magazine/arts-unravelled-what-does-a-conductor-do/'],
          ['Et comment Beethoven a-t-il fait, en perdant l’ouïe ?', 'Il entendait dans sa tête. Et il essayait ses idées dans des carnets, encore et encore.', '', 'https://en.wikipedia.org/wiki/Beethoven%27s_compositional_method']]],
        ['trio', 'Le trio', 'q:clara', 'Un piano, un violon, un violoncelle : Clara Schumann les fait parler.', J + 'grandes-musiques/#clara', [
          ['Comment savoir qui joue ?', 'À la couleur du son. La même note n’a pas le même goût au piano et au violon.', 'À la force. Le violon joue toujours plus fort que le piano.'],
          ['Et sans chef, comment partir ensemble ?', 'On se regarde, et on respire en même temps. Un signe de tête suffit.', '']], 'Allemagne']]],
      ['instruments', 'Instruments', 'i:guitare', '#2f9d63', 'Trois façons de faire trembler l’air.', [
        ['cordes', 'Les cordes', 'i:erhu', 'L’erhu de Chine, le violon, la kora : une corde et une caisse.', J + 'instruments/cordes.html', [
          ['À quoi sert la caisse ?', 'Une corde seule pousse très peu d’air. La caisse en pousse beaucoup.', 'À ranger l’archet. Sans elle, le son serait le même.', 'https://www.phys.unsw.edu.au/jw/violintro.html'],
          ['Et les trous du violon ?', 'L’air de la caisse y passe très vite. Ils renforcent les sons graves.', '', 'https://news.mit.edu/2015/violin-acoustic-power-0210']]],
        ['flute', 'La flûte', 'n:paille', 'Souffle dans une paille coupée : c’est l’air qui chante.', J + 'melodies/monde.html', [
          ['Pourquoi un tuyau court est-il aigu ?', 'L’air y fait l’aller et retour plus vite.', 'Il est plus léger, donc le son s’envole.', 'https://hyperphysics.gsu.edu/hbase/music/flute.html'],
          ['Et la plus vieille flûte ?', 'On en a trouvé en Allemagne, en os d’oiseau et en ivoire. Elles ont au moins 35 000 ans !', '', 'https://www.nationalgeographic.com/culture/article/bone-flute-is-oldest-instrument--study-says']]],
        ['tambour', 'Le tambour', 's:trembler', 'On frappe une peau, et elle danse.', N + 'trembler', [
          ['Pourquoi un grand tambour est-il grave ?', 'Sa peau est large : elle va et vient plus lentement.', 'Il est lourd : le son tombe par terre.', 'https://www.pas.rochester.edu/~sybenzvi/courses/phy103/2016f/phy103_drums.pdf'],
          ['Et si l’on tend la peau ?', 'Elle revient plus vite, et le son monte.', '', 'https://www.pas.rochester.edu/~sybenzvi/courses/phy103/2016f/phy103_drums.pdf']]]]],
      ['monde', 'Dans le monde', 'q:aloha', '#e0a21b', 'Derrière chaque musique, il y a des gens.', [
        ['aloha', 'Aloha ʻOe', 'q:aloha', 'C’est une future reine d’Hawaï qui a écrit ce chant.', J + 'grandes-musiques/#aloha', [
          ['De quoi parle-t-il ?', 'D’un au revoir : deux personnes qui s’aiment se serrent une dernière fois.', 'D’une grande bataille : une armée arrive par la mer, sur cent bateaux.', 'https://www.nps.gov/articles/000/queen-lili-uokalani.htm'],
          ['Et qu’est devenue la reine ?', 'En 1893, on lui a pris son royaume. Depuis, beaucoup y entendent aussi cet adieu.', '', 'https://www.smithsonianmag.com/smart-news/five-things-know-about-liliuokalani-last-queen-hawaii-180967155/']]],
        ['ragtime', 'Le ragtime', 'q:feuille', 'Scott Joplin, un piano, et l’envie de danser.', J + 'grandes-musiques/#feuille', [
          ['Pourquoi a-t-on envie de bouger ?', 'La main gauche marche tout droit. La droite tombe à côté, exprès.', 'Les deux mains jouent pareil, de plus en plus fort.', 'https://ccnmtl.columbia.edu/projects/jazzglossary/r/ragtime.html'],
          ['Et qui l’a inventé ?', 'Des musiciens noirs des États-Unis. Le ragtime a ouvert la porte au jazz.', '', 'https://timeline.carnegiehall.org/genres/ragtime']]],
        ['griot', 'Le griot', 'e:soundjata', 'Au Mali, le griot garde l’histoire, en paroles et en musique.', J + 'musee/#soundjata', [
          ['Pourquoi la chanter ?', 'Longtemps, elle n’a pas eu de livre. La musique aide à retenir, de parent en enfant.', 'Il était interdit de parler devant le roi. On pouvait seulement chanter.', 'https://www.metmuseum.org/perspectives/sahel-sunjata-stories-songs'],
          ['Et que raconte-t-elle ?', 'Soundjata a fondé l’empire du Mali. La légende dit qu’enfant, il ne marchait pas.', '', 'https://www.worldhistory.org/trans/fr/1-17936/soundiata-keita/']], 'Mali']]]] },

    { id: 'art', nom: 'Les arts', titre: 'La maison des arts', forme: 'maison', toits: ['#e2743b'], dit: 'Voici la maison des arts. Chaque pièce est un atelier. Commence où tu veux !', aussi: 'Peindre, tailler, bâtir, faire bouger.', coeurs: [['Les arts', 'm:palette', '#e2643b']],
      plus: ['À quoi sert l’art ?', 'À montrer, à se souvenir, à prier, à rêver, à jouer. Il y a plusieurs bonnes réponses. Quelle est la tienne ?', ''], branches: [
      ['couleur', 'Couleur', 'e:nuit-p', '#3f6fd8', 'Une couleur change selon sa voisine.', [
        ['nuit', 'La nuit étoilée', 'v:nuit', 'Van Gogh peint le ciel, et le ciel tourne.', J + 'grandes-oeuvres/#nuit', [
          ['Pourquoi ces étoiles semblent-elles briller ?', 'Du jaune orangé sur du bleu : des couleurs opposées se rendent plus vives.', 'De l’or est collé sur la toile, et il brille la nuit.', 'https://www.vangoghmuseum.nl/en/art-and-stories/stories/vincents-colours'],
          ['Et a-t-il vraiment vu cela ?', 'En partie, de sa fenêtre, avant l’aube. Le village, il l’a inventé.', '', 'https://www.moma.org/collection/works/79802']]],
        ['points', 'Des points', 'e:seurat', 'Seurat : de près, des points. De loin, un dimanche au bord de l’eau.', J + 'artistes/', [
          ['Qui mélange les couleurs ?', 'Ton œil et ton cerveau ! De loin, les petits points se fondent un peu.', 'Le peintre. Il remue tout avec un gros pinceau.', 'https://dspace.library.uu.nl/handle/1874/376794'],
          ['Et ton écran ?', 'Pareil : de minuscules points rouges, verts et bleus.', '', 'https://spectrum.ieee.org/computing/hardware/displays-of-a-different-stripe']]],
        ['bleu', 'Le bleu', 'v:perle', 'La Jeune Fille à la perle, de Vermeer. Regarde le turban.', J + 'films/#perle', [
          ['Pourquoi ce bleu coûtait-il si cher ?', 'On broyait une pierre rare, le lapis-lazuli. Elle venait d’Afghanistan.', 'On pressait des fleurs qui s’ouvrent seulement une nuit par an.', 'https://mauritshuis.nl/en/our-collection/restoration-and-research/closer-to-vermeer-and-the-girl/girl-with-a-blog/blue-pigment-girl-with-a-pearl-earring-vermeer'],
          ['Et aujourd’hui ?', 'On le fabrique. Guimet a trouvé comment en 1826, et le prix a beaucoup baissé.', '', 'https://www.webexhibits.org/pigments/indiv/history/ultramarine.html']]]]],
      ['espace', 'Profondeur', 'o:rue', '#5f6f7c', 'Faire entrer le loin dans une image plate.', [
        ['fuite', 'La rue au loin', 'o:rue', 'La toile est plate, et pourtant cette rue de Paris s’enfonce.', J + 'grandes-oeuvres/#rue', [
          ['Comment Caillebotte fait-il ?', 'Les lignes filent vers le lointain. Et plus c’est loin, plus c’est petit.', 'La toile est creuse au milieu. On pourrait y passer la main.', 'https://smarthistory.org/how-one-point-linear-perspective-works/'],
          ['Et qui a trouvé la règle ?', 'Brunelleschi, à Florence, vers 1420. Alberti l’a écrite en 1435.', '', 'https://mathshistory.st-andrews.ac.uk/HistTopics/Art/'],
          ['Et tout le monde dessine-t-il ainsi ?', 'Non. Sur un long rouleau chinois, ton regard se promène : pas de point unique.', '', 'https://nyu.manifoldapp.org/read/astor-court/section/bb6051ec-5864-4504-a196-848de9485cfd']]],
        ['lueur', 'Une lueur', 'o:coq', 'La Tour peint la nuit, sauf ce que la lumière touche.', J + 'grandes-oeuvres/#coq', [
          ['Pourquoi tant de noir ?', 'Ton œil court vers la lumière. Le peintre choisit ce que tu regardes.', 'Il n’avait plus de couleurs. Le noir était la moins chère.', 'https://theartstory.org/artist/la-tour-georges-de/'],
          ['Et comment changer un rond en boule ?', 'Un côté clair, un côté sombre, et une ombre posée par terre. Essaie !', '', 'https://thevirtualinstructor.com/howtodrawasphere.html']]],
        ['sourire', 'Le sourire', 'v:joconde', 'La Joconde. Regarde ses yeux, puis sa bouche. Sourit-elle ?', J + 'films/#joconde', [
          ['Pourquoi hésite-t-on ?', 'Du coin de l’œil, elle sourit. Regarde sa bouche : le sourire s’en va. Tout y est très doux.', 'La peinture n’est pas sèche. Elle coule un peu chaque jour.', 'https://www.discovermagazine.com/mona-lisa-smile-15255'],
          ['Et comment peindre du flou ?', 'Léonard posait des couches bien plus fines qu’un cheveu, l’une sur l’autre.', '', 'https://www.esrf.fr/news/general-old/general-2010/new-light-on-leonardo-da-vinci2019s-faces']]]]],
      ['sculpter', 'Sculpter', 'e:samothrace-p', '#a3602c', 'Une œuvre dont on fait le tour.', [
        ['antilope', 'L’antilope', 'o:antilope', 'Haute comme un pouce, elle servait à peser l’or, au Ghana.', J + 'grandes-oeuvres/#antilope', [
          ['Comment fait-on si petit, en métal ?', 'On la modèle en cire, puis on l’entoure d’argile. La cire fond, et le métal prend sa place.', 'On frotte un gros bloc de métal contre une pierre, pendant des années.', 'https://www.metmuseum.org/art/collection/search/310913'],
          ['Et peut-on en faire deux pareilles ?', 'Non : pour la sortir, il faut casser le moule. Chacune est unique.', '', 'https://emuseum.cornell.edu/objects/39515/rectangular-goldweight-with-central-asterisk-motif-and-tw']], 'Ghana'],
        ['victoire', 'La Victoire', 'e:samothrace', 'Du marbre très lourd, et pourtant elle s’envole.', J + 'musee/#samothrace', [
          ['D’où vient le vent ?', 'De sa robe ! Les plis se collent au corps et claquent derrière.', 'De la fenêtre. Le musée la laisse ouverte exprès.', 'https://www.louvre.fr/decouvrir/les-parcours-de-visite/chefs-d-oeuvre-du-louvre/un-formidable-elan'],
          ['Et sa tête, et ses bras ?', 'Perdus. On a retrouvé une main : elle est au Louvre, dans une vitrine tout près.', '', 'https://www.louvre.fr/decouvrir/le-palais/un-escalier-pour-la-victoire']]],
        ['ife', 'Un visage d’Ifè', 'e:ife', 'Au Nigeria, il y a environ 700 ans, quelqu’un a modelé ce visage.', J + 'musee/#ife', [
          ['Qu’ont cru des Européens, en 1910 ?', 'Que des Africains n’avaient pas pu faire si beau. C’était faux, et injuste.', 'Que c’était un vrai visage, changé en pierre par un sorcier.', 'https://www.nationalgeographic.com/history/history-magazine/article/nigerian-treasures-ife-heads-bronze'],
          ['Et comment sait-on qu’ils se trompaient ?', 'On a fouillé, daté, comparé. Les sculpteurs étaient bien les Yorubas d’Ifè.', '', 'https://www.nationalgeographic.com/history/history-magazine/article/nigerian-treasures-ife-heads-bronze']], 'Nigeria']]],
      ['batir', 'Bâtir', 'e:taj-p', '#2f9d63', 'Un art dans lequel on entre.', [
        ['taj', 'Le Taj Mahal', 'e:taj', 'En Inde, un monument blanc qui se regarde dans l’eau.', J + 'musee/#taj', [
          ['Pourquoi semble-t-il si calme ?', 'La gauche répond à la droite. Plie l’image : les moitiés se couvrent.', 'Il est blanc. Un bâtiment blanc a toujours l’air de dormir.', 'https://tajmahal.gov.in/architecture.aspx'],
          ['Et pour qui l’a-t-on construit ?', 'Pour Mumtaz Mahal. L’empereur Shah Jahan l’aimait : c’est son tombeau.', '', 'https://www.worldhistory.org/Taj_Mahal/'],
          ['Qu’est-ce qui n’est pas au milieu ?', 'Le tombeau de Shah Jahan. On l’a ajouté plus tard, à côté du sien.', '', 'https://www.smithsonianmag.com/travel/eight-secrets-taj-mahal-180962168/']], 'Inde'],
        ['motifs', 'Les motifs', 'e:alhambra', 'À l’Alhambra, en Espagne, des formes couvrent les murs sans fin.', J + 'musee/#alhambra', [
          ['Comment ne laisser aucun trou ?', 'On répète une forme : on la glisse, on la tourne, on la retourne.', 'On remplit les trous à la fin, avec du sable coloré.', 'https://structures.uni-heidelberg.de/blog/posts/2023_01_palace_crystallographic/index.php'],
          ['Et combien de façons de répéter ?', 'Dix-sept, pas une de plus ! On l’a prouvé en 1891, bien après ces artisans.', '', 'https://en.wikipedia.org/wiki/Wallpaper_group']], 'Espagne'],
        ['tour', 'La tour Eiffel', 'e:eiffel', 'Du fer, et surtout beaucoup de vide.', J + 'musee/#eiffel', [
          ['Pourquoi tant de trous ?', 'Le vent passe à travers. Et des poutres de fer croisées suffisent à la tenir.', 'Il n’y avait pas assez de fer. On devait la finir plus tard.', 'https://www.dlubal.com/fr/actualites-et-evenements/actualites/blog/000181'],
          ['Et pourquoi grandit-elle un peu l’été ?', 'Le fer chaud prend plus de place : quelques centimètres de plus, tout en haut.', '', 'https://www.futura-sciences.com/planete/questions-reponses/monuments-tour-eiffel-change-t-elle-taille-12124/']]]]],
      ['scene', 'En mouvement', 'e:wayang-p', '#c0405a', 'L’art qui bouge devant toi.', [
        ['cheval', 'Le cheval', 'e:cheval', 'Muybridge, 1878 : des photos à la file, et le cheval court.', J + 'scene/#bouge', [
          ['Pourquoi l’image bouge-t-elle ?', 'Elle ne bouge pas ! Ton cerveau relie des images qui passent vite.', 'Le cheval est vivant, derrière une vitre très fine.', 'https://thebrain.mcgill.ca/flash/i/i_02/i_02_s/i_02_s_vis/i_02_s_vis.html'],
          ['Et que voulait-on savoir ?', 'Si un cheval au galop quitte le sol. Oui : quand ses jambes sont repliées sous lui.', '', 'https://spectrum.ieee.org/consumer-electronics/audiovideo/june-1878-muybridge-photographs-a-galloping-horse']]],
        ['ombres', 'Les ombres', 'e:wayang', 'En Indonésie, des marionnettes de cuir racontent, toute la nuit.', J + 'scene/#ombres', [
          ['Comment faire grandir une ombre ?', 'On approche la marionnette de la lampe.', 'On éloigne la marionnette de la lampe.', 'https://www.scientificamerican.com/article/change-the-size-of-a-shadow/'],
          ['Et pourquoi le cuir est-il percé ?', 'La lumière passe par les trous : on voit les yeux, les bijoux, les habits.', '', 'https://en.wikipedia.org/wiki/Wayang_kulit']], 'Indonésie'],
        ['masque', 'Le masque', 'x:no-femme', 'Un vrai masque de nô, au Japon. Il est en bois.', J + 'scene/#masque', [
          ['Comment peut-il changer de visage ?', 'L’acteur le penche. Vers le haut, il s’éclaire. Vers le bas, il s’assombrit.', 'Il a des fils dans les joues. L’acteur tire dessus avec les dents.', 'https://the-noh.com/en/world/mask.html'],
          ['Et comment jouer sans visage ?', 'Avec tout le corps. Une main qui monte devant les yeux, et l’on comprend : il pleure.', '', 'https://db2.the-noh.com/edic/2008/12/shiori.html']], 'Japon']]]] }
  ];

  // UN CRAN PLUS LOIN, pour les plus grands : le troisième « et pourquoi ? » des quatre premières cartes. Dans les autres, il est écrit avec l'idée.
  var PLUS = {
    'geo.mexique': ['Et si l’on gardait un seul épi, le meilleur ?', 'Les plants seraient trop proches, et de moins en moins solides. On garde beaucoup d’épis.', '', 'https://pmc.ncbi.nlm.nih.gov/articles/PMC8722731'],
    'geo.zelande': ['Et l’étoile Polaire ?', 'Presque au-dessus du pôle Nord, elle ne bouge presque pas. Mais d’ici, on ne la voit jamais.', '', 'https://astronomy.com/science/is-polaris-visible-from-the-southern-hemisphere'],
    'geo.japon': ['Et peut-on prévoir le jour ?', 'Non. On sait où, mais pas quand. Alors on construit des maisons qui plient sans casser.', '', 'https://www.usgs.gov/faqs/can-you-predict-earthquakes'],
    'geo.pacifique': ['Et devient-elle de plus en plus salée ?', 'Presque pas. Du sel se dépose aussi au fond. Il en part à peu près autant qu’il en arrive.', '', 'https://www.usgs.gov/water-science-school/science/why-ocean-salty'],
    'hist.imprimer': ['Et pourquoi était-ce plus long en Chine ?', 'Avec 26 lettres, une petite boîte suffit. En chinois, il faut des milliers de caractères.', '', 'https://en.wikipedia.org/wiki/Movable_type'],
    'hist.lunette': ['Et l’a-t-on cru ?', 'Pas tout le monde. En 1633, l’Église l’a forcé à dire que la Terre ne bouge pas.', '', 'https://sourcebooks.web.fordham.edu/mod/1630galileo.asp'],
    'hist.vapeur': ['Et le prix à payer ?', 'On brûle du charbon. Une partie de son gaz reste des siècles dans l’air, et réchauffe la Terre.', '', 'https://www.annualreviews.org/doi/10.1146/annurev.earth.031208.100206'],
    'phys.levier': ['Et gagne-t-on quelque chose pour rien ?', 'Non. Deux fois moins fort, mais deux fois plus long. L’énergie est la même.', '', 'https://openstax.org/books/college-physics/pages/9-5-simple-machines'],
    'phys.tourner': ['Et si elle s’arrêtait net ?', 'Elle tomberait droit sur nous, en cinq jours à peu près. Son élan nous protège.', ''],
    'phys.arc': ['Et que voit ton voisin ?', 'Un autre arc ! D’autres gouttes lui envoient leurs couleurs. Chacun a le sien.', '', 'https://www.mentalfloss.com/science/physics/why-no-two-people-see-same-rainbow'],
    'phys.corde': ['Et si l’on tend la corde ?', 'Elle revient plus vite, et le son monte. Pour une octave, il faut tirer quatre fois plus fort.', '', 'https://hyperphysics.gsu.edu/hbase/Waves/string.html'],
    'phys.vague': ['Et à quelle distance est l’orage ?', 'Compte les secondes après l’éclair, et divise par trois : voilà les kilomètres.', '', 'https://www.info.gouv.fr/index.php/actualite/orages-comment-se-proteger'],
    'phys.etats': ['Et pourquoi la glace flotte-t-elle ?', 'En gelant, ses grains se rangent et laissent des vides. Elle prend plus de place.', '', 'https://www.usgs.gov/water-science-school/science/water-density'],
    'maths.doubler': ['Et sur les 64 cases ?', 'Plus de dix-huit milliards de milliards de grains. Aucun roi ne pourrait payer.', ''],
    'maths.malin': ['Et 99 × 7 ?', 'Cent fois 7, moins 7 : 693. Le même raccourci, un étage plus haut.', ''],
    'maths.moitie': ['Et un quart plus un huitième ?', 'Coupe le quart en deux : deux huitièmes. Avec l’autre, cela fait trois huitièmes.', ''],
    'maths.triangle': ['Et les coins d’un carré ?', 'Coupe-le en deux triangles : deux demi-tours, donc un tour entier. Et avec cinq côtés ?', '']
  };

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
    ['geo.luxembourg', 'hist.chateau', 'Pourquoi une ville grandit-elle près d’un château ?', 'On y est protégé', 'On y dort mieux', 'Regarde une carte : bien des villes sont nées près d’un château ou d’un pont. Le lieu raconte son histoire.'],

    ['mus.quinte', 'maths.moitie', 'On garde deux tiers de la corde. Quelle note entend-on ?', 'La quinte : do devient sol', 'La même note, moins fort', 'La moitié donne l’octave, deux tiers la quinte. Des partages simples, et des notes qui s’entendent bien.'],
    ['art.bleu', 'phys.tableau', 'Comment faire ce bleu sans la pierre ?', 'Assembler les mêmes atomes', 'Mettre du ciel en bouteille', 'La pierre a sa recette d’atomes. On l’a retrouvée, et ce bleu n’est plus réservé aux riches.'],
    ['mots.the', 'geo.chine', 'Pourquoi ce mot a-t-il fait le tour du monde ?', 'Il voyageait avec la feuille', 'Il était le plus court', 'Un mot part avec la chose qu’il nomme. Une carte des mots montre d’anciennes routes.'],

    ['vie.adn', 'mots.muettes', 'Quatre lettres, est-ce assez pour écrire un corps ?', 'Oui, si on les combine', 'Non, il en faut des millions', 'Vingt-six lettres font tous les livres. Quatre suffisent pour le plan d’une baleine : tout est dans l’ordre.'],
    ['art.taj', 'maths.plier', 'Qu’ont en commun ce palais et un papillon ?', 'Un pli au milieu', 'La même taille', 'Une moitié répond à l’autre : c’est la symétrie. Ton œil la trouve très vite, et il aime cela.'],
    ['mus.cloche', 'maths.soixante', 'L’un frappe tous les 2, l’autre tous les 3. Ensemble, c’est quand ?', 'Tous les 6 temps', 'Tous les 5 temps', 'Six se partage par 2 et par 3. Soixante aussi, et par bien d’autres : voilà pourquoi l’heure l’aime tant.'],

    ['vie.feuille', 'phys.arc', 'La lumière a toutes les couleurs. Que fait la feuille ?', 'Elle te renvoie le vert', 'Elle allume du vert', 'L’arc-en-ciel montre tout ce qui arrive. La feuille en garde une partie pour vivre, et te laisse le vert.'],
    ['mus.griot', 'hist.ecriture', 'Sans écrire, comment garder une très longue histoire ?', 'En la chantant', 'En la cachant', 'L’argile garde les mots, la voix aussi. Deux mémoires, et l’une n’est pas moins grande que l’autre.'],
    ['mots.latin', 'hist.aqueduc', 'Qui a porté le latin si loin ?', 'Les Romains, avec leurs routes', 'Les oiseaux, avec leurs plumes', 'Ils ont laissé des ponts, et une langue. L’eau ne coule plus dans l’aqueduc, mais on parle encore leurs mots.'],

    ['art.points', 'vie.oignon', 'De tout près, que voit-on des deux côtés ?', 'De petits morceaux', 'Rien du tout', 'Des points font un dimanche, des cellules font un être vivant. Recule, et tu vois l’ensemble.'],
    ['mus.tambour', 'phys.trembler', 'Des grains de riz sautent sur la peau. Pourquoi ?', 'La peau tremble', 'Le riz a peur du bruit', 'Ce que tes yeux voient sauter, tes oreilles l’entendent. La musique commence par de la physique.'],
    ['mots.virgule', 'maths.malin', 'La virgule range une phrase. Qui range un calcul ?', 'Les parenthèses', 'Les gros chiffres', '10 − 3 + 2 = 9, mais 10 − (3 + 2) = 5. Virgule ou parenthèses : un petit signe range les idées.'],

    ['art.motifs', 'maths.paver', 'Que font aussi les abeilles ?', 'Remplir sans laisser de trou', 'Peindre leurs murs', 'Des artisans et des abeilles, face au même problème : couvrir toute la place. Cela s’appelle paver.'],
    ['vie.coeur', 'mus.battement', 'Quel est ton tout premier tambour ?', 'Un cœur, avant de naître', 'La sonnette de l’école', 'Dans le ventre, un bébé entend battre un cœur. Et une chanson qui bouge va souvent à la vitesse d’un cœur qui court.'],
    ['mots.papouasie', 'geo.madagascar', 'Tant de langues ici, tant de bêtes rares là. Pourquoi ?', 'Longtemps séparés, on change', 'Il y fait toujours nuit', 'Une vallée, une île : chacun change de son côté. C’est vrai des mots comme des animaux.'],

    ['art.ombres', 'phys.ombre', 'Comment changer une petite marionnette en géant ?', 'La mettre tout près de la lampe', 'La peindre en noir', 'La lumière va tout droit. Près de la lampe, la marionnette en arrête beaucoup plus.'],
    ['vie.saule', 'maths.coudee', 'Comment savoir si l’arbre mange la terre ?', 'Peser avant, peser après', 'Goûter la terre', 'Van Helmont a mesuré au lieu de deviner. Une balance a répondu à une question vieille de deux mille ans.'],
    ['mus.flute', 'hist.grotte', 'Que faisaient aussi les gens des grottes ?', 'De la musique', 'Du vélo', 'Des flûtes en os ont plus de 35 000 ans, comme de très vieilles peintures. On peignait, et on jouait.']
  ];

  // À RANGER, avant d'ouvrir : [clé (SCENES_MAISON.objet), « le dé », la bonne branche, ce qu'on dit quand c'est trouvé]
  var PERDUS = {
    maths: [['de', 'le dé', 'hasard', 'On le lance, et personne ne sait d’avance.'], ['regle', 'la règle', 'mesurer', 'Elle compare tout avec le même centimètre.'], ['cube', 'le cube', 'formes', 'Six carrés, bien emboîtés.']],
    vie: [['escargot', 'l’escargot', 'animaux', 'Il mange, il grandit, et il avance tout seul.'], ['graine', 'la graine', 'plantes', 'Un peu d’eau, et elle pousse.'], ['stetho', 'le stéthoscope', 'corps', 'Il laisse entendre le cœur.']],
    mots: [['crayon', 'le crayon', 'ecrire', 'Il garde ce que la voix a dit.'], ['valise', 'la valise', 'voyage', 'Les mots partent, eux aussi.']],
    mus: [['violon', 'le violon', 'instruments', 'Quatre cordes, une caisse, et l’air tremble.'], ['metronome', 'le métronome', 'rythme', 'Tic, tac : il découpe le temps en parts égales.']],
    art: [['pinceau', 'le pinceau', 'couleur', 'Il pose la couleur, là où tu veux.'], ['brique', 'la brique', 'batir', 'Une, puis dix, puis un mur.']],
    phys: [['pile', 'la pile', 'electricite', 'Elle pousse le courant dans le fil.'], ['ballon', 'le ballon', 'bouger', 'On le pousse, il part. On le lâche, il tombe.'], ['sucre', 'le sucre', 'melanger', 'Il disparaît dans l’eau, et il y est toujours.']]
  };
  // LA FRISE : où commence chaque époque, et quand se passe chaque idée. Les dates : sources.md, « Un dessin par sens ».
  var DATES = {
    antiquite: 'Il y a 5 200 ans', moyenage: '476', modernes: '1492', aujourdhui: '1789',
    foyer: 'Il y a plus de 400 000 ans', grotte: 'Il y a 36 000 ans', champs: 'Il y a 11 000 ans', ecriture: 'Il y a 5 200 ans', pyramide: 'Il y a 4 600 ans', aqueduc: 'Il y a 2 000 ans', echecs: 'Vers 550', chateau: 'Vers 1100', imprimer: '1377', rencontre: '1492', lunette: '1609', egaux: '1789', vapeur: '1804', sel: '1930', lune: '1969'
  };
  // UN ESCALIER, seulement là où c'est vrai : la branche où il se trouve, et ses marches [clé, nom, couleur, ce qu'on dit, où l'essayer]. Les mêmes douze pommes, du bas jusqu'en haut.
  var ESCALIERS = { calcul: { id: 'calcul', titre: 'L’escalier du calcul', branche: 'maths.calculer', dit: 'Voici l’escalier du calcul. Chaque marche aide à monter la suivante. Touche une marche !', marches: [
    ['compter', 'Compter', '#e2643b', 'Compter : une pomme, puis une autre. Il y en a douze.', '../jeu-notions/#echange'], ['ajouter', 'Ajouter', '#e0a21b', 'Ajouter : 4, et 4, et encore 4. On compte plus vite.', '../jeu-calcul/'],
    ['multiplier', 'Multiplier', '#2f9d63', 'Multiplier : 3 fois 4. On ajoute plus vite.', '../jeu-notions/#paniers'], ['partager', 'Partager', '#2f8fd0', 'Partager : 12 en 3 parts. 3 fois 4 font 12, donc 4 chacun.', '../jeu-notions/#fractions']] } };

  var par = {}, bra = {}, car = {};
  CARTES.forEach(function (c) {
    car[c.id] = c; c.perdus = (PERDUS[c.id] || []).map(function (x) { return { id: x[0], nom: x[1], ou: c.id + '.' + x[2], dit: x[3] }; }); c.branches = c.branches.map(function (b) {
      var B = { id: c.id + '.' + b[0], carte: c, nom: b[1], img: b[2], coul: b[3], dit: b[4], coeur: b[6] || 0, date: c.id === 'hist' ? DATES[b[0]] || '' : '' }; bra[B.id] = B;
      B.idees = b[5].map(function (i) { var I = { id: c.id + '.' + i[0], carte: c, branche: B, nom: i[1], img: i[2], dit: i[3], lien: i[4], pq: i[5].map(function (q) { return { q: q[0], r: q[1], non: q[2] || '', src: q[3] || '' }; }), pays: i[6] || '', date: c.id === 'hist' ? DATES[i[0]] || '' : '' }; if (par[I.id]) throw new Error('idée en double : ' + I.id); par[I.id] = I; var p = PLUS[I.id]; if (p) I.pq.push({ q: p[0], r: p[1], non: p[2], src: p[3] || '' }); return I; });
      return B;
    });
  });
  // l'étoile du grand réseau (reseau.js) qui correspond au jeu où mène l'idée : c'est la porte entre les deux
  function etoile(i) { var m = /^\.\.\/jeu-(notions|experiences|origines)\/#([\w-]+)$/.exec(i.lien); return m ? { notions: 's:', experiences: 'x:', origines: 'h:' }[m[1]] + m[2] : 'j:' + i.lien.split('/')[1]; }
  var R = { cartes: CARTES, carte: car, branche: bra, idee: par, escalier: ESCALIERS, rang: function (i) { return Object.keys(DATES).indexOf(i.id.split('.')[1]); }, etoile: etoile, ponts: PONTS.map(function (p, i) { return { id: 'p' + i, a: p[0], b: p[1], q: p[2], r: p[3], non: p[4], dit: p[5] }; }) };
  if (typeof module === 'object' && module.exports) module.exports = R; else racine.GRANDES_CARTES = R;
})(this);
