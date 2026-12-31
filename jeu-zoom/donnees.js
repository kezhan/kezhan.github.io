/* The big zoom: the steps, the true volcanoes, the stars, the layers of the Earth, and every word said on the page (its English: joueurs/textes/en/jeu-zoom.js).
 * A text is a list by level: [few words, 4 to 6 ; explained, 7 and 8 ; with numbers, 9 and up ; all of it, for adults]. A missing level takes the one before.
 * Checked by verifier.js ; sources: outils-jeux/sources.md, last section. */
export const AL = 9.4607e15, UA = 1.495978707e11, RT = 6.371e6, DLUNE = 3.844e8, GC = 26700 * AL;      // light-year, Earth–Sun, radius of the Earth, Earth–Moon, Sun–centre of the galaxy, in metres

export const MAISONS = {
  paris: { nom: 'Paris', lat: 48.85725, lon: 2.342, large: 15382, ville: 'Paris', pays: 'la France', code: 'FRA', vuePays: 1.75e6, cPays: [46.9, 2.9] },
  luxembourg: { nom: 'Luxembourg', lat: 49.61065, lon: 6.13025, large: 7214, ville: 'Luxembourg', pays: 'le Luxembourg', code: 'LUX', vuePays: 1.9e5, cPays: [49.76, 6.13] }
};
// u: log10 of the width of the view, in metres. For the city and the country it depends on the city one comes from.
export const ETAPES = [
  { id: 'ville', u: 4, nom: 'La ville', de: {
    paris: ['Voici Paris, vu du ciel. On recule ?', 'Voici Paris, vu du ciel. Chaque rue est à sa vraie place. Recule, et regarde ce qui arrive.', 'Paris, vu du ciel : 15 kilomètres de large. Chaque cran de dix rend tout dix fois plus petit. Combien de crans jusqu’à la galaxie ?', 'Paris, 15 kilomètres de large. Il y a 17 puissances de dix entre cette carte et notre galaxie : le trajet entier tient dans ce curseur.'],
    luxembourg: ['Voici Luxembourg, vu du ciel. On recule ?', 'Voici Luxembourg, vu du ciel. Chaque rue est à sa vraie place. Recule, et regarde ce qui arrive.', 'Luxembourg, vu du ciel : 7 kilomètres de large. Chaque cran de dix rend tout dix fois plus petit. Combien de crans jusqu’à la galaxie ?', 'Luxembourg, 7 kilomètres de large. Il y a 17 puissances de dix entre cette carte et notre galaxie : le trajet entier tient dans ce curseur.'] },
    vrai: 'Dessine ta rue vue du ciel. Puis ton quartier, sur une feuille de la même taille. Qu’as-tu dû enlever ?',
    jeux: [['jeu-ville', 'Retourner dans la ville'], ['jeu-vivant', 'Vers le tout petit']] },
  { id: 'pays', u: 6.2, nom: 'Le pays', de: {
    paris: ['Voici la France. Touche un pays pour entendre son nom.', 'Voici la France et ses voisins. La grande ville n’est plus qu’une tache. Touche un pays pour savoir son nom.', 'La France, du nord au sud : environ 1 000 kilomètres. Paris et ses rues tiennent dans une petite tache grise.', 'La France et ses voisins. Une partie du pays est bien loin d’ici : la Guyane touche le Brésil et le Suriname.'],
    luxembourg: ['Voici le Luxembourg. Touche un pays pour entendre son nom.', 'Voici le Luxembourg et ses voisins. Touche un pays pour savoir son nom.', 'Le Luxembourg, du nord au sud : 82 kilomètres. Une heure de voiture, et l’on change de pays.', 'Le Luxembourg : 82 kilomètres du nord au sud, 57 de l’ouest à l’est. Trois voisins, et aucune mer.'] },
    vrai: 'Ce soir, à table : dans quels pays êtes-vous déjà allés ? Retrouvez-les ici.',
    jeuxDe: { paris: [['jeu-france', 'Le tour de France'], ['jeu-pays', 'Les drapeaux jumeaux']], luxembourg: [['jeu-3d-luxembourg', 'Le Luxembourg en vrai'], ['jeu-pays', 'Les drapeaux jumeaux']] } },
  { id: 'terre', u: 7.21, nom: 'La Terre', t: ['La Terre est une boule. Fais-la tourner !', 'La Terre est une boule, et nous vivons dessus. Fais-la tourner. Chaque image ouvre un vrai lieu.', 'La Terre : 12 742 kilomètres de large. Chaque image est posée à sa vraie place, et ouvre un jeu.', 'La Terre : 12 742 kilomètres de diamètre. Elle est dessinée d’après de vrais contours ; le relief est très exagéré. Chaque image est à sa vraie place.'],
    vrai: 'Prends une orange et une lampe. Éclaire un côté, fais tourner l’orange : voilà le jour et la nuit.',
    jeux: [['jeu-3d-globe', 'Le globe des explorateurs']] },
  { id: 'lune', u: 8.96, nom: 'La Lune', t: ['Le petit point, là-bas, c’est la Lune !', 'La Terre et la Lune, à leur vraie taille et à leur vraie distance. Entre les deux : rien.', 'Tailles vraies, distance vraie : 384 400 kilomètres. La Lune est dessinée là où elle est aujourd’hui.', 'Tailles et distance vraies : 384 400 kilomètres en moyenne. Le système est vu du dessus, avec la Lune dans sa direction d’aujourd’hui.'],
    mot: 'Lundi veut dire « le jour de la Lune ».',
    vrai: 'Ce soir, cherche la Lune. Ferme un œil et tends le bras : ton petit doigt la cache tout entière.',
    jeux: [['jeu-3d-fusee', 'Mission fusée'], ['jeu-3d-fusee/cabine.html', 'La cabine d’Apollo 11']] },
  { id: 'soleil', u: 12.97, nom: 'Le système solaire', t: ['Au milieu, le Soleil. Autour, les planètes tournent.', 'Le Soleil est au milieu. Huit planètes tournent autour de lui. La nôtre est la troisième.', 'Les vraies distances : Neptune est 30 fois plus loin du Soleil que nous. Les planètes sont dans leur vraie direction d’aujourd’hui.', 'Distances vraies, directions vraies pour la date du jour, vues du dessus. À cette échelle, aucune planète ne serait visible : elles sont dessinées bien trop grosses.'],
    mot: 'Planète vient du grec : « qui se promène ». Les étoiles gardent leur place entre elles, les planètes changent de place.',
    vrai: 'Pose une balle de golf par terre : voilà le Soleil. À cinq mètres environ, pose un grain de sable : voilà la Terre.',
    jeux: [['jeu-planetes', 'Mission planètes']] },
  { id: 'etoiles', u: 17.4, nom: 'Les étoiles voisines', t: ['Le Soleil est une étoile. Voici ses voisines.', 'Voici les étoiles les plus proches. Le Soleil est l’une d’elles. Entre elles, il n’y a presque rien.', 'La lumière met plus de 4 ans pour venir de la plus proche. Les distances sont vraies ; les directions sont aplaties sur l’écran.', 'Les distances sont vraies, les directions sont ramenées sur un plan. Une dizaine d’étoiles seulement : les plus proches sont surtout de petites étoiles rouges, invisibles à l’œil nu.'],
    mot: 'Une année-lumière, c’est une distance : le chemin que fait la lumière en un an.',
    vrai: 'Un soir d’hiver, cherche Sirius : c’est l’étoile la plus brillante de la nuit. Sa lumière est partie il y a plus de 8 ans. Tu avais quel âge ?',
    jeux: [['jeu-lumiere', 'Le phare et les ombres'], ['jeu-planetes', 'Mission planètes']] },
  { id: 'galaxie', u: 21.07, nom: 'Notre galaxie', t: ['Notre galaxie. C’est un dessin : personne ne l’a vue de dehors.', 'Notre galaxie, la Voie lactée. C’est un dessin : personne ne l’a jamais photographiée de dehors.', 'La Voie lactée : au moins 100 milliards d’étoiles. Ceci est un dessin, fait d’après des mesures. La lumière met plus de 100 000 ans à la traverser.', 'La Voie lactée : au moins 100 milliards d’étoiles, plus de 100 000 années-lumière. Un dessin, fait d’après des mesures. Le nombre exact d’étoiles et le tracé des bras se discutent encore.'],
    mot: 'Galaxie vient du grec « gala » : le lait. Dans une nuit très noire, on voit une traînée blanche, comme du lait renversé.',
    vrai: 'L’été, loin des lumières de la ville, regarde en haut : la longue traînée pâle, c’est notre galaxie, vue de dedans.',
    jeux: [['jeu-vivant', 'Vers le tout petit'], ['jeu-pomme', 'D’une pomme à l’atome']] }
];

// One asks first, then one explains. For each step: [for the small ones, for the bigger ones]. b: the right answer ; non: said after a wrong one.
export const QUESTIONS = {
  'pays-paris': [{ t: 'À ton avis, combien de pays touchent la France ? Compte-les sur la carte.', c: ['Trois', 'Huit', 'Vingt'], b: 1, o1: 1, non: 'Fais le tour de la France avec ton doigt. N’oublie pas les tout petits.', o: 'Huit ! Belgique, Luxembourg, Allemagne, Suisse, Italie, Monaco, Espagne, Andorre.' },
    { t: 'À ton avis, avec quel pays la France partage-t-elle sa plus longue frontière ?', c: ['L’Espagne', 'La Belgique', 'Le Brésil'], b: 2, non: 'Pense à toute la France, même celle qui est très loin d’ici, en Amérique.', o: 'Le Brésil ! La Guyane est en Amérique du Sud, et c’est la France. Une carte ne montre jamais tout : il faut savoir ce qui est hors du cadre.' }],
  'pays-luxembourg': [{ t: 'À ton avis, combien de pays touchent le Luxembourg ? Compte-les sur la carte.', c: ['Un', 'Trois', 'Huit'], b: 1, o1: 1, non: 'Fais le tour du Luxembourg avec ton doigt.', o: 'Trois : la Belgique, la France et l’Allemagne.' }],
  terre: [{ t: 'À ton avis, sur la Terre, il y a plus de mer ou plus de terre ?', c: ['Plus de mer', 'Plus de terre'], b: 0, non: 'Fais tourner la boule, jusqu’à l’océan Pacifique.', o: 'Plus de mer ! L’eau couvre presque les trois quarts de la Terre.' },
    { t: 'Sur un globe de 20 centimètres, quelle hauteur aurait l’Everest, à la bonne échelle ?', c: ['Un dixième de millimètre environ', 'Un demi-centimètre', 'Deux centimètres'], b: 0, non: 'L’Everest fait presque 9 kilomètres. La Terre en fait 12 742 de large. Compare.', o: 'Environ 0,14 millimètre : à peine plus qu’une feuille de papier. À cette échelle, la Terre est presque lisse.' }],
  lune: [{ t: 'À ton avis, combien de Terres peut-on aligner entre ici et la Lune ?', c: ['3', '10', '30'], b: 2, o1: 1, non: 'Regarde comme la Terre est petite, et comme la Lune est loin.', o: 'Trente ! Regarde-les, alignées. Dans les livres, la Lune est presque toujours dessinée bien trop près.', effet: 'trente' }],
  soleil: [{ t: 'À ton avis, quelle est la plus grosse planète ?', c: ['La Terre', 'Jupiter', 'Mars'], b: 1, non: 'Appuie sur « Vraies tailles », et compare.', o: 'Jupiter ! Il est environ onze fois plus large que la Terre. Le Soleil est encore dix fois plus large que Jupiter.', effet: 'tailles' },
    { t: 'La lumière part du Soleil. Combien de temps met-elle pour arriver jusqu’à toi ?', c: ['Rien : c’est immédiat', 'Environ 8 minutes', 'Environ un an'], b: 1, o1: 1, non: 'La lumière fait 300 000 kilomètres par seconde. Le Soleil est à 150 millions de kilomètres.', o: '150 millions divisés par 300 000 : 500 secondes, un peu plus de 8 minutes. Tu vois donc toujours le Soleil d’il y a 8 minutes.' }],
  etoiles: [{ t: 'À ton avis, le Soleil, c’est quoi ?', c: ['Une planète', 'Une étoile', 'Un grand feu de bois'], b: 1, non: 'Il brille tout seul, comme les points de la nuit.', o: 'Une étoile ! Il paraît énorme parce qu’il est tout près. Les autres sont si loin qu’elles ont l’air de points.' },
    { t: 'La sonde Voyager 1 fait 17 kilomètres par seconde. Pour franchir la distance de l’étoile la plus proche, combien de temps ?', c: ['75 ans', '7 500 ans', '75 000 ans'], b: 2, o1: 1, non: 'La lumière met 4 ans, et elle va presque 18 000 fois plus vite que la sonde.', o: 'Environ 75 000 ans. Voilà pourquoi personne n’est allé voir une autre étoile. Voyager 1, d’ailleurs, ne va vers aucune étoile en particulier.' }],
  galaxie: [{ t: 'À ton avis, peut-on photographier notre galaxie de dehors ?', c: ['Oui, avec une fusée', 'Non, on est dedans'], b: 1, non: 'Pour photographier une maison entière, où faut-il se mettre ?', o: 'Non : nous sommes dedans, et elle est immense. Alors on mesure les étoiles une par une, et on dessine le plan. Comme si tu dessinais ta maison sans jamais en sortir.' }],
  coupe: [{ t: 'À ton avis, sous nos pieds, le manteau, c’est quoi ?', c: ['Une mer de lave', 'De la roche dure', 'Du vide'], b: 1, non: 'La lave ne vient que de quelques poches, tout en haut du manteau.', o: 'De la roche dure ! Elle est très chaude et bouge tout doucement, mais elle n’est pas liquide. Seul le noyau externe est liquide.' },
    { t: 'Le trou le plus profond jamais creusé : jusqu’où est-il allé ?', c: ['12 kilomètres', '300 kilomètres', '3 000 kilomètres'], b: 0, o1: 1, non: 'Il n’a même pas traversé la croûte. Regarde comme elle est fine.', o: '12 kilomètres, à Kola, en Russie. Le centre est à 6 371 kilomètres. Alors, comment connaît-on le dedans ? En écoutant les séismes : leurs ondes traversent la Terre.' }],
  volcans: [{ t: 'À ton avis, où sont les volcans ?', c: ['Un peu partout, au hasard', 'Rangés sur des lignes', 'Seulement dans les pays chauds'], b: 1, non: 'Regarde bien : il y en a dans la glace, et il y a de grands trous sans aucun volcan. Fais tourner la Terre.', o: 'Beaucoup se suivent, comme des perles sur un fil. Mais quel fil ? À toi de le trouver.', effet: 'anneau' }],
  cours: [{ t: 'À ton avis, d’où vient la danse du lion ?', c: ['D’Afrique, avec les lions', 'De Chine', 'D’un cirque'], b: 1, non: 'Attention, il y a un piège : ceux qui l’ont inventée ne vivaient pas à côté des lions.', o: 'De Chine ! Pourtant, là-bas, aucun lion ne vit dans la nature. On l’a donc imaginé : grosse tête, grands yeux, et beaucoup de couleurs.' }],
  hawai: [{ t: 'Regarde Hawaï : aucune ligne à côté. Pourquoi y a-t-il des volcans, là, au milieu ?', c: ['La mer y est plus chaude', 'De la roche très chaude monte de loin en dessous', 'Quelqu’un s’est trompé de place'], b: 1, non: 'Le secret n’est pas dans la mer. Il est sous la plaque.', o: 'Un point chaud ! La plaque glisse lentement au-dessus, et chaque île naît à son tour : Hawaï est une file d’îles. D’où vient exactement cette chaleur ? Les savants en discutent encore.' }]
};
export const COURS = { t: ['Choisis ! Je te montre d’où ça vient.', 'Choisis une danse, une musique ou un sport. Je te montre d’où cela vient, et tu l’essaies.', 'Chaque danse, chaque musique vient de quelque part. Beaucoup ont voyagé. Choisis, regarde où, puis essaie.', 'Un point sur la carte simplifie toujours : une danse naît de plusieurs peuples, et change en voyageant. Choisis, regarde où, puis essaie.'],
  sortes: [['danse', 'La danse'], ['musique', 'La musique'], ['sport', 'Le sport']] };
export const ANNEAU = { t: 'Touche cinq volcans posés tout autour de l’océan Pacifique.', oui: ['Ces lignes jaunes, ce sont les bords de grands morceaux de Terre. Les volcans aiment les bords !', 'Ces lignes jaunes sont les bords des plaques, les grands morceaux de la croûte. Souvent, une plaque plonge sous l’autre, un peu de roche fond, et des volcans naissent.', 'Ces lignes jaunes sont les bords des plaques. Tout autour du Pacifique, souvent, une plaque plonge sous l’autre, un peu de roche fond, et des volcans naissent. On dit « la ceinture de feu ».'] };
export const GENRES = { plonge: 'Ici, une plaque plonge sous une autre.', ecarte: 'Ici, la croûte se déchire et s’écarte.', chaud: 'Ici, pas de bord de plaque : c’est un point chaud.', cherche: 'Pourquoi un volcan ici ? Les savants cherchent encore.' };
// lat, lon: Smithsonian, Global Volcanism Program. pac: on the edge of the Pacific.
export const VOLCANS = [
  { id: 'etna', nom: 'L’Etna', pays: 'Italie', lat: 37.734, lon: 15.004, g: 'cherche', t: 'Les Romains y mettaient la forge de Vulcain, le dieu du feu. Le mot volcan vient de lui.' },
  { id: 'vesuve', nom: 'Le Vésuve', pays: 'Italie', lat: 40.821, lon: 14.426, g: 'plonge', t: 'En l’an 79, il a recouvert la ville de Pompéi. On y marche encore dans les rues.' },
  { id: 'eyjafjallajokull', nom: 'L’Eyjafjallajökull', pays: 'Islande', lat: 63.633, lon: -19.633, g: 'ecarte', t: 'En 2010, ses cendres ont cloué au sol environ 100 000 vols en Europe.' },
  { id: 'dome', nom: 'Le puy de Dôme', pays: 'France', lat: 45.772, lon: 2.964, g: 'cherche', t: 'Il a environ 80 petits frères, en file. Ils dorment depuis des milliers d’années.' },
  { id: 'laacher', nom: 'Le Laacher See', pays: 'Allemagne', lat: 50.412, lon: 7.27, g: 'cherche', t: 'Il a explosé il y a environ 13 000 ans. Aujourd’hui, c’est un lac tranquille, à 120 kilomètres de Luxembourg. Du gaz sort encore du sol, tout autour.' },
  { id: 'kilimandjaro', nom: 'Le Kilimandjaro', pays: 'Tanzanie', lat: -3.07, lon: 37.35, g: 'ecarte', t: 'La plus haute montagne d’Afrique est faite de trois volcans. Deux sont éteints, le troisième dort.' },
  { id: 'fournaise', nom: 'Le piton de la Fournaise', pays: 'France', lat: -21.229, lon: 55.713, g: 'chaud', t: 'Sur l’île de La Réunion. L’un des volcans les plus actifs du monde.' },
  { id: 'krakatoa', nom: 'Le Krakatoa', pays: 'Indonésie', lat: -6.102, lon: 105.423, g: 'plonge', t: 'En 1883, on a entendu son explosion à presque 4 800 kilomètres de là.' },
  { id: 'tambora', nom: 'Le Tambora', pays: 'Indonésie', lat: -8.25, lon: 118, g: 'plonge', t: 'Il a explosé en 1815. L’année d’après, en Europe et en Amérique, on a parlé de « l’année sans été ».' },
  { id: 'pinatubo', nom: 'Le Pinatubo', pays: 'Philippines', lat: 15.13, lon: 120.35, g: 'plonge', pac: 1, t: 'En 1991, son nuage a un peu refroidi la Terre, pendant un an ou deux.' },
  { id: 'fuji', nom: 'Le mont Fuji', pays: 'Japon', lat: 35.361, lon: 138.728, g: 'plonge', pac: 1, t: 'La plus haute montagne du Japon : 3 776 mètres. Il ne s’est plus réveillé depuis 1707.' },
  { id: 'klioutchevskoi', nom: 'Le Klioutchevskoï', pays: 'Russie', lat: 56.056, lon: 160.642, g: 'plonge', pac: 1, t: 'Le plus haut volcan actif d’Asie et d’Europe : environ 4 750 mètres.' },
  { id: 'novarupta', nom: 'Le Novarupta', pays: 'États-Unis', lat: 58.27, lon: -155.16, g: 'plonge', pac: 1, t: 'En 1912, la plus grande éruption du 20e siècle. Presque personne n’habitait là.' },
  { id: 'helens', nom: 'Le mont Saint Helens', pays: 'États-Unis', lat: 46.2, lon: -122.18, g: 'plonge', pac: 1, t: 'En 1980, il a perdu 400 mètres de haut en un matin.' },
  { id: 'popocatepetl', nom: 'Le Popocatépetl', pays: 'Mexique', lat: 19.023, lon: -98.622, g: 'plonge', pac: 1, t: 'Son nom veut dire « la montagne qui fume », dans la langue des Aztèques.' },
  { id: 'cotopaxi', nom: 'Le Cotopaxi', pays: 'Équateur', lat: -0.677, lon: -78.436, g: 'plonge', pac: 1, t: 'Tout près de l’équateur, et pourtant couvert de glace : il est si haut qu’il y fait froid.' },
  { id: 'villarrica', nom: 'Le Villarrica', pays: 'Chili', lat: -39.42, lon: -71.93, g: 'plonge', pac: 1, t: 'De la neige dehors, un lac de lave dans son cratère.' },
  { id: 'ruapehu', nom: 'Le Ruapehu', pays: 'Nouvelle-Zélande', lat: -39.28, lon: 175.57, g: 'plonge', pac: 1, t: 'Un lac dans son cratère. Des savants prennent sa température, comme à un malade.' },
  { id: 'kilauea', nom: 'Le Kīlauea', pays: 'États-Unis', lat: 19.425, lon: -155.292, g: 'chaud', t: 'À Hawaï, au beau milieu de l’océan, à plus de 3 000 kilomètres du bord de sa plaque.' },
  { id: 'erebus', nom: 'L’Erebus', pays: 'Antarctique', lat: -77.53, lon: 167.17, g: 'cherche', t: 'Un lac de lave au pays de la glace : le volcan actif le plus au sud du monde.' }
];
// The inside of the Earth: from the centre, in km (rounded as in jeu-terre). The crust: 5 to 10 under the oceans, 30 and more under the continents.
export const COUCHES = [
  { id: 'croute', nom: 'La croûte', de: 6336, a: 6371, c: '#6b4a2c', t: ['Nous vivons dessus. Elle est très, très fine.', 'La peau de la Terre, en roche dure. Si la Terre était une pomme, sa croûte serait plus fine que la peau de la pomme.', 'Environ 5 kilomètres sous les océans, 30 et plus sous les continents. Ici, elle est dessinée à sa vraie épaisseur : un trait.', 'Environ 5 kilomètres sous les océans, 30 et plus sous les continents, jusqu’à 70 sous les hautes montagnes. Dessinée à l’échelle : 35 kilomètres sur 6 371, un trait.'] },
  { id: 'manteau', nom: 'Le manteau', de: 3480, a: 6336, c: '#c8603c', t: ['De la roche très chaude, mais dure.', 'De la roche très chaude, mais solide. Elle bouge aussi lentement que poussent tes ongles.', 'De la roche solide, jusqu’à 2 900 kilomètres de profondeur. Elle avance de quelques centimètres par an, et porte les plaques.', 'Solide, et pourtant il se déforme : quelques centimètres par an. On le sait parce que des ondes de séismes qui ne traversent pas les liquides le traversent.'] },
  { id: 'externe', nom: 'Le noyau externe', de: 1220, a: 3480, c: '#f39a2e', t: ['Du métal qui coule.', 'Du métal fondu, surtout du fer. C’est la seule couche liquide.', 'Du fer et du nickel liquides. En bougeant, ils font de la Terre un aimant : la boussole marche grâce à eux.', 'Du fer et du nickel liquides, avec un peu d’éléments plus légers. Leurs mouvements entretiennent le champ magnétique de la Terre.'] },
  { id: 'interne', nom: 'Le noyau interne', de: 0, a: 1220, c: '#ffe98a', t: ['Une boule de métal, dure et brûlante.', 'Une boule de métal dure, plus brûlante que tout le reste. Tout pèse sur elle : elle ne peut pas fondre.', 'Une boule solide de fer et de nickel, de 1 220 kilomètres de rayon. La pression l’empêche de fondre.', 'Une graine solide de 1 220 kilomètres de rayon. Personne ne l’a vue : elle a été découverte en 1936 par la sismologue Inge Lehmann, dans des tracés de séismes.'] }
];
// The planets: a (AU), e, mean longitude, longitude of the perihelion, and their rates by century (JPL, approximate positions, 1800–2050) ; km: diameter
export const PLANETES = [
  { id: 'mercure', nom: 'Mercure', a: 0.38709927, e: 0.20563593, l: 252.2503235, p: 77.45779628, dl: 149472.67411175, dp: 0.16047689, km: 4879, c: '#a39a92' },
  { id: 'venus', nom: 'Vénus', a: 0.72333566, e: 0.00677672, l: 181.9790995, p: 131.60246718, dl: 58517.81538729, dp: 0.00268329, km: 12104, c: '#e8d3a2' },
  { id: 'terre', nom: 'La Terre', a: 1.00000261, e: 0.01671123, l: 100.46457166, p: 102.93768193, dl: 35999.37244981, dp: 0.32327364, km: 12742, c: '#5fa8f0' },
  { id: 'mars', nom: 'Mars', a: 1.52371034, e: 0.0933941, l: -4.55343205, p: -23.94362959, dl: 19140.30268499, dp: 0.44441088, km: 6779, c: '#d9683c' },
  { id: 'jupiter', nom: 'Jupiter', a: 5.202887, e: 0.04838624, l: 34.39644051, p: 14.72847983, dl: 3034.74612775, dp: 0.21252668, km: 139820, c: '#d8b48a' },
  { id: 'saturne', nom: 'Saturne', a: 9.53667594, e: 0.05386179, l: 49.95424423, p: 92.59887831, dl: 1222.49362201, dp: -0.41897216, km: 116460, c: '#ecd9a0' },
  { id: 'uranus', nom: 'Uranus', a: 19.18916464, e: 0.04725744, l: 313.23810451, p: 170.9542763, dl: 428.48202785, dp: 0.40805281, km: 50724, c: '#a8dfe6' },
  { id: 'neptune', nom: 'Neptune', a: 30.06992276, e: 0.00859048, l: -55.12002969, p: 44.96476227, dl: 218.45945325, dp: -0.32241464, km: 49244, c: '#5f86e8' }
];
export const SOLEIL_KM = 1392700, LUNE_KM = 3475;
// name, distance in light-years, right ascension (degrees), declination, colour, size
export const ETOILES = [
  ['Alpha du Centaure', 4.37, 219.9, -60.8, '#fff1c4', 4.6], ['Proxima', 4.24, 217.4, -62.7, '#ff9a6b', 2.4], ['Étoile de Barnard', 5.96, 269.5, 4.7, '#ff9a6b', 2.4], ['Wolf 359', 7.9, 164.1, 7, '#ff8a5c', 2.2], ['Lalande 21185', 8.3, 165.8, 36, '#ff9a6b', 2.6],
  ['Sirius', 8.6, 101.3, -16.7, '#dbe8ff', 6.4], ['Epsilon Éridani', 10.5, 53.2, -9.5, '#ffd29a', 3.6], ['61 du Cygne', 11.4, 316.7, 38.7, '#ffbf82', 3.2], ['Procyon', 11.4, 114.8, 5.2, '#fff7e0', 5.4], ['Tau Ceti', 11.9, 26, -15.9, '#ffe9b0', 3.8]
];
export const VOYAGER = { jour: Date.UTC(2026, 10, 18), ua: 173.1, parAn: 3.57, lon: 256 };      // one light-day away on 18 November 2026 (NASA) ; then 17 km/s
export function voyagerUA(date) { return VOYAGER.ua + VOYAGER.parAn * (date - VOYAGER.jour) / 3.15576e10; }
/** Where a planet is, seen from above the Sun: [x, y] in metres (ecliptic plane, the tilt of the orbits left out). */
export function position(p, date) {
  const T = (date / 86400000 + 2440587.5 - 2451545) / 36525, r = Math.PI / 180, w = p.p + p.dp * T; let M = ((p.l + p.dl * T - w) % 360) * r, E = M; for (let i = 0; i < 12; i++) E -= (E - p.e * Math.sin(E) - M) / (1 - p.e * Math.cos(E));
  const x = p.a * (Math.cos(E) - p.e), y = p.a * Math.sqrt(1 - p.e * p.e) * Math.sin(E), c = Math.cos(w * r), s = Math.sin(w * r); return [(x * c - y * s) * UA, (x * s + y * c) * UA];
}
export function orbite(p, n = 120) { const l = [], c = Math.cos(p.p * Math.PI / 180), s = Math.sin(p.p * Math.PI / 180); for (let i = 0; i < n; i++) { const E = i / n * 2 * Math.PI, x = p.a * (Math.cos(E) - p.e), y = p.a * Math.sqrt(1 - p.e * p.e) * Math.sin(E); l.push([(x * c - y * s) * UA, (x * s + y * c) * UA]); } return l; }
export function longitudeLune(date) { const d = date / 86400000 + 2440587.5 - 2451545, r = Math.PI / 180; return 218.316 + 13.176396 * d + 6.289 * Math.sin((134.963 + 13.064993 * d) * r); }
/** Right ascension and declination → ecliptic longitude, in degrees. */
export function ecliptique(ad, dec) { const r = Math.PI / 180, e = 23.4393 * r; return Math.atan2(Math.sin(ad * r) * Math.cos(e) + Math.tan(dec * r) * Math.sin(e), Math.cos(ad * r)) / r; }
/** The point of the Earth right under the Sun, now: [lat, lon] in degrees (a few tenths of a degree). */
export function sousSoleil(date) { const d = date / 86400000 + 2440587.5 - 2451545, r = Math.PI / 180, g = (357.529 + 0.98560028 * d) * r, q = 280.459 + 0.98564736 * d, L = (q + 1.915 * Math.sin(g) + 0.02 * Math.sin(2 * g)) * r, e = 23.439 * r, ad = Math.atan2(Math.cos(e) * Math.sin(L), Math.cos(L)) / r, gmst = 280.46062 + 360.98564737 * d; return [Math.asin(Math.sin(e) * Math.sin(L)) / r, ((ad - gmst) % 360 + 540 + 360) % 360 - 180]; }
