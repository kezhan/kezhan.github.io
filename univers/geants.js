/* « Debout sur les épaules des géants » : des gens qui ont trouvé quelque chose, et de qui ils l'ont appris.
 * GENS : id : [nom, année de naissance pour ranger (négative avant notre ère), ce que l'enfant lit comme date, ce qu'il a fait, [les savoirs « s: » et les jeux « j: » qui viennent de là]].
 * SUITES : [celui d'avant, celui d'après, ce qui est passé de l'un à l'autre, où on l'a vérifié]. Un lien sans source ne s'écrit pas : une ressemblance n'est pas une transmission.
 * node univers/verifier.js contrôle : personne avant son maître, aucun bout perdu. Les portraits : node univers/outils/visages.js */
(function () {
  'use strict';
  var M = 'https://mathshistory.st-andrews.ac.uk/Biographies/', W = 'https://en.wikipedia.org/wiki/';
  var G = {
    gens: {
      ahmes: ['Ahmès', -1600, 'Il y a plus de 3 500 ans', 'Ce scribe égyptien a recopié un rouleau de calculs. On y multiplie en doublant.', ['s:distribuer', 'j:jeu-3d-egypte']],
      euclide: ['Euclide', -300, 'Il y a 2 300 ans', 'Il a rangé toute la géométrie dans un seul livre : les Éléments. On l’a étudié pendant 2 000 ans.', ['j:jeu-formes', 'j:jeu-3d-cubes']],
      archimede: ['Archimède', -287, 'Il y a 2 250 ans', 'Il a trouvé la règle du levier, et pourquoi les bateaux flottent.', ['s:levier', 'j:jeu-matiere', 'j:jeu-engrenages', 'c:miroir-archimede', 'c:levier']],
      brahmagupta: ['Brahmagupta', 598, 'Né en 598, en Inde', 'Il a écrit les règles du zéro et des nombres négatifs.', ['s:relatifs', 's:signes', 'c:zero']],
      alkhwarizmi: ['Al-Khwârizmî', 780, 'Il y a 1 200 ans, à Bagdad', 'Il a expliqué comment calculer avec les dix chiffres. Le mot « algorithme » vient de son nom.', ['s:echange', 's:lettres', 'j:jeu-calcul']],
      haytham: ['Ibn al-Haytham', 965, 'Né vers 965, à Bassora', 'Il a montré que l’on voit parce que la lumière entre dans l’œil.', ['j:jeu-lumiere', 'c:lumiere']],
      fibonacci: ['Fibonacci', 1170, 'En 1202, à Pise', 'Son livre a fait découvrir à l’Europe les chiffres que nous écrivons tous les jours.', ['j:jeu-monnaie', 'j:jeu-train']],
      copernic: ['Nicolas Copernic', 1473, 'Né en 1473', 'Il a mis le Soleil au centre, et la Terre en voyage autour.', ['j:jeu-planetes', 'c:soleil']],
      tycho: ['Tycho Brahe', 1546, 'Né en 1546', 'Nuit après nuit, il a noté la place des planètes dans le ciel.', ['j:jeu-planetes']],
      stevin: ['Simon Stevin', 1548, 'Né en 1548, à Bruges', 'Il a appris à tout le monde à calculer avec des dixièmes.', ['s:decimaux', 'j:jeu-mesures']],
      galilee: ['Galilée', 1564, 'Né en 1564', 'Il a mesuré comment une bille accélère, et vu quatre lunes tourner autour de Jupiter.', ['s:vitesse', 'j:jeu-planetes']],
      kepler: ['Johannes Kepler', 1571, 'Né en 1571', 'Il a découvert que les planètes ne tournent pas en rond : elles suivent une ellipse.', ['j:jeu-planetes', 's:gravitation']],
      descartes: ['René Descartes', 1596, 'Né en 1596', 'Il a relié les formes et les nombres : une courbe devient un calcul.', ['s:fonctions', 'j:jeu-tresor', 'j:jeu-pixel']],
      newton: ['Isaac Newton', 1643, 'Né à Noël 1642', 'La même loi fait tomber la pomme et tourner la Lune.', ['s:newton', 's:gravitation', 'c:prisme', 'j:jeu-3d-fusee']],
      bach: ['Jean-Sébastien Bach', 1685, 'Né en 1685', 'Il a écrit des musiques où plusieurs mélodies se répondent.', ['j:partitions', 'j:jeu-melodies']],
      haydn: ['Joseph Haydn', 1732, 'Né en 1732', 'Il a écrit plus de cent symphonies pour orchestre.', ['j:jeu-orchestre']],
      lagrange: ['Joseph-Louis Lagrange', 1736, 'Né en 1736', 'Il a cherché pourquoi certaines équations se laissent résoudre, et d’autres non.', ['s:action', 's:lettres']],
      beethoven: ['Ludwig van Beethoven', 1770, 'Né en 1770', 'Il a composé l’Hymne à la joie alors qu’il n’entendait plus.', ['j:partitions', 'j:jeu-orchestre']],
      gauss: ['Carl Friedrich Gauss', 1777, 'Né en 1777', 'Il a trouvé comment mesurer la courbure d’une surface sans en sortir.', ['s:generale', 's:complexes']],
      faraday: ['Michael Faraday', 1791, 'Né en 1791', 'Il a imaginé des lignes invisibles autour des aimants.', ['s:aimants', 'c:aimant', 'j:jeu-circuits']],
      babbage: ['Charles Babbage', 1791, 'Né en 1791', 'Il a dessiné une machine à calculer géante, tout en roues. Elle n’a jamais été finie.', ['j:jeu-engrenages']],
      hiroshige: ['Hiroshige', 1797, 'Né en 1797, au Japon', 'Il a gravé des paysages sous la pluie, la neige et les pruniers en fleur.', ['j:jeu-artistes', 'j:jeu-dessin']],
      galois: ['Évariste Galois', 1811, 'Né en 1811', 'À vingt ans, il a inventé une idée neuve : regarder les symétries d’une équation.', ['s:groupe', 'j:jeu-logique']],
      ada: ['Ada Lovelace', 1815, 'Née en 1815', 'Elle a écrit un programme pour une machine qui n’existait pas encore.', ['j:jeu-robot', 'j:jeu-codes']],
      riemann: ['Bernhard Riemann', 1826, 'Né en 1826', 'Il a imaginé des espaces courbes, à trois dimensions ou plus.', ['s:generale']],
      maxwell: ['James Clerk Maxwell', 1831, 'Né en 1831', 'Il a compris que la lumière est une onde d’électricité et d’aimant.', ['j:jeu-lumiere', 's:aimants']],
      dedekind: ['Richard Dedekind', 1831, 'Né en 1831', 'Il a parlé des groupes de Galois à ses étudiants, et cherché les règles cachées des nombres.', ['s:anneau', 's:groupe']],
      rontgen: ['Wilhelm Röntgen', 1845, 'Né en 1845', 'En 1895, il a découvert les rayons X : on voit les os à travers la peau.', ['j:jeu-3d-corps', 'c:squelette']],
      becquerel: ['Henri Becquerel', 1852, 'Né en 1852', 'Il a découvert que l’uranium envoie des rayons tout seul, sans lumière.', ['j:jeu-matiere']],
      vangogh: ['Vincent van Gogh', 1853, 'Né en 1853', 'Il a peint des tournesols et des nuits étoilées, avec des couleurs très vives.', ['j:jeu-artistes', 'j:jeu-couleurs']],
      tesla: ['Nikola Tesla', 1856, 'Né en 1856', 'Ses moteurs marchent avec un courant qui va et vient, comme celui de la maison.', ['j:jeu-circuits', 'c:courant']],
      curie: ['Marie Curie', 1867, 'Née en 1867', 'Elle a découvert deux éléments, et reçu deux prix Nobel.', ['j:jeu-matiere']],
      einstein: ['Albert Einstein', 1879, 'Né en 1879', 'Il a compris que le temps s’étire et que l’espace se courbe.', ['s:restreinte', 's:generale', 'c:trou-noir']],
      noether: ['Emmy Noether', 1882, 'Née en 1882', 'À chaque symétrie de la nature correspond une chose qui ne se perd jamais.', ['s:anneau', 's:action', 'c:flocon']],
      turing: ['Alan Turing', 1912, 'Né en 1912', 'Il a imaginé l’ordinateur, et percé des messages secrets.', ['j:jeu-codes', 'j:jeu-robot', 'j:jeu-internet']]
    },
    suites: [
      ['euclide', 'archimede', 'Archimède a sans doute étudié à Alexandrie, avec ceux qui continuaient Euclide.', M + 'Archimedes/'],
      ['brahmagupta', 'alkhwarizmi', 'Des livres indiens traduits à Bagdad lui font connaître les chiffres et les calculs de l’Inde.', M + 'Al-Khwarizmi/'],
      ['alkhwarizmi', 'fibonacci', 'En Afrique du Nord, Fibonacci apprend les chiffres qu’Al-Khwârizmî avait expliqués.', M + 'Fibonacci/'],
      ['archimede', 'stevin', 'Stevin reprend ses idées sur l’eau et les poids, et va plus loin.', 'https://www.lindahall.org/about/news/scientist-of-the-day/simon-stevin/'],
      ['archimede', 'galilee', 'À 22 ans, Galilée reconstruit la balance d’Archimède.', 'https://math.nyu.edu/Archimedes/Crown/bilancetta.html'],
      ['copernic', 'galilee', 'Galilée défend son idée : la Terre tourne autour du Soleil.', W + 'Dialogue_Concerning_the_Two_Chief_World_Systems'],
      ['copernic', 'kepler', 'Kepler croit à son Soleil au centre, et corrige la forme des chemins.', W + 'Johannes_Kepler'],
      ['tycho', 'kepler', 'Kepler travaille avec ses mesures de la planète Mars.', W + 'Tycho_Brahe'],
      ['haytham', 'kepler', 'Le livre de Kepler sur la lumière complète un livre publié avec le sien.', 'https://nls.uk/treasures/explore/astronomiae-pars-optica'],
      ['kepler', 'newton', 'Newton explique pourquoi les planètes suivent les règles de Kepler.', M + 'Newton/'],
      ['galilee', 'newton', 'Étudiant, Newton remplit un carnet en lisant Galilée.', 'https://cudl.lib.cam.ac.uk/view/MS-ADD-03996'],
      ['descartes', 'newton', 'Newton étudie sa géométrie, et l’aime tout de suite.', 'https://cudl.lib.cam.ac.uk/view/MS-ADD-03996'],
      ['euclide', 'newton', 'Newton s’achète les Éléments. Il les trouve d’abord trop faciles !', W + 'Early_life_of_Isaac_Newton'],
      ['lagrange', 'galois', 'Lycéen, Galois lit ses livres écrits pour les savants.', M + 'Galois/'],
      ['galois', 'dedekind', 'En 1858, Dedekind enseigne les idées de Galois.', 'https://mathshistory.st-andrews.ac.uk/Projects/Brunk/chapter-5'],
      ['dedekind', 'noether', '« Tout est déjà chez Dedekind », disait Emmy Noether.', 'https://www.tau.ac.il/~corry/publications/articles/pdf/LC-DedNoether.pdf'],
      ['gauss', 'riemann', 'Gauss lui demande un exposé sur la géométrie. Ce jour-là, Riemann change tout.', 'https://www.aps.org/apsnews/2013/06/riemanns-curved-space'],
      ['riemann', 'einstein', 'Ses espaces courbes attendaient Einstein depuis soixante ans.', 'https://www.aps.org/apsnews/2013/06/riemanns-curved-space'],
      ['faraday', 'maxwell', 'Maxwell met en équations les lignes imaginées par Faraday.', W + 'History_of_Maxwell%27s_equations'],
      ['maxwell', 'einstein', 'Einstein part de sa découverte sur la vitesse de la lumière.', M + 'Einstein/'],
      ['newton', 'einstein', 'Einstein avait son portrait au mur. Il a pourtant changé son idée de la gravité.', 'https://einsteinpapers.press.princeton.edu/vol15-doc/36'],
      ['einstein', 'noether', 'Sa théorie posait un problème d’énergie. Emmy Noether l’a résolu.', M + 'Noether_Emmy/'],
      ['babbage', 'ada', 'Ada étudie sa machine, et imagine ce qu’elle pourrait faire.', 'https://www.yorku.ca/christo/papers/Babbage-CogSci.htm'],
      ['ada', 'turing', 'Cent ans après, Turing répond à une phrase d’Ada : une machine peut-elle nous surprendre ?', 'https://www.repository.cam.ac.uk/handle/1810/372615'],
      ['rontgen', 'becquerel', 'Les rayons X lui donnent envie de chercher d’autres rayons.', 'https://www.aps.org/apsnews/2008/02/becquerel-discovers-radioactivity'],
      ['becquerel', 'curie', 'Marie Curie étudie ses rayons que personne ne regardait.', 'https://history.aip.org/exhibits/curie/resbr1.htm'],
      ['bach', 'beethoven', 'Jeune pianiste, Beethoven joue les préludes et fugues de Bach.', W + 'Ludwig_van_Beethoven'],
      ['haydn', 'beethoven', 'Beethoven part à Vienne prendre des leçons avec Haydn.', W + 'Ludwig_van_Beethoven'],
      ['hiroshige', 'vangogh', 'En 1887, Van Gogh recopie deux de ses estampes pour apprendre.', 'https://www.vangoghmuseum.nl/en/art-and-stories/stories/inspiration-from-japan']
    ],
    // des ponts entre deux jeux de domaines différents : ce que l'un apporte à l'autre
    ponts: [
      ['jeu-histoires', 'jeu-spectacle', 'Une histoire se lit, et se joue aussi sur une scène.'], ['jeu-histoires', 'jeu-emotions', 'Les histoires apprennent à comprendre ce que ressentent les autres.'], ['jeu-ecriture', 'jeu-dessin', 'Écrire et dessiner demandent la même main précise.'],
      ['jeu-lettres', 'jeu-3d-egypte', 'Les hiéroglyphes étaient déjà une écriture.'], ['jeu-lecture', 'jeu-solfege', 'Une partition se lit, comme un livre.'], ['jeu-moulin', 'jeu-melodies', 'Une rime, c’est de la musique dans les mots.'], ['jeu-moulin', 'jeu-rythmes', 'On frappe les syllabes comme un rythme.'],
      ['jeu-orthographe', 'jeu-codes', 'Changer une lettre change tout le message.'], ['jeu-grammaire', 'jeu-logique', 'La grammaire est un jeu de règles.'], ['jeu-grammaire', 'jeu-langues', 'Chaque langue range ses mots à sa façon.'], ['jeu-poste', 'jeu-tour-du-monde', 'Une lettre peut faire le tour du monde.'], ['jeu-poste', 'jeu-internet', 'Un courriel voyage comme une lettre, d’adresse en adresse.'],
      ['jeu-anglais', 'jeu-aeroport', 'Les pilotes du monde entier se parlent en anglais.'], ['jeu-allemand', 'jeu-orchestre', 'Bach et Beethoven parlaient allemand.'], ['jeu-espagnol', 'jeu-danse', 'Sur une fiesta, on parle, on chante et on danse.'], ['jeu-chinois', 'jeu-dessin', 'Un caractère chinois se trace au pinceau, trait après trait.'], ['jeu-chinois', 'jeu-karate', 'Le japonais écrit « karaté » avec des caractères venus de Chine.'],
      ['ile-aux-mots', 'jeu-langues', 'Un même mot, dans plusieurs langues.'], ['ile-aux-mots', 'jeu-lecture', 'Un mot s’entend, puis se lit.'], ['jeu-histoire', 'jeu-histoires', 'L’Histoire est une histoire vraie.'], ['jeu-calendrier', 'jeu-planetes', 'Un an, c’est un tour de la Terre autour du Soleil.'], ['jeu-horloge', 'jeu-rythmes', 'La musique découpe le temps, comme une horloge.'],
      ['jeu-karate', 'jeu-danse', 'Dans les deux, on retient une suite de gestes.'], ['jeu-sports', 'jeu-karate', 'Le karaté est né sur une île, Okinawa.'], ['jeu-sports', 'jeu-tour-du-monde', 'Chaque sport a son pays et son histoire.'], ['jeu-sports', 'jeu-engrenages', 'Une hanche de judoka est un levier.'], ['jeu-danse', 'jeu-rythmes', 'On danse sur la pulsation.'], ['jeu-instruments', 'jeu-matiere', 'Le bois, le métal, l’air : chaque matière a sa voix.'], ['jeu-carnet-musique', 'jeu-corps', 'Souffle, doigts, épaules : tout le corps fait la musique.'], ['jeu-olympiades', 'jeu-corps', 'Courir fait battre le cœur plus vite.'], ['jeu-sante', 'jeu-corps', 'Connaître son corps aide à en prendre soin.'], ['jeu-sante', 'jeu-microscope', 'Les microbes sont trop petits pour nos yeux.'], ['jeu-ponts', 'jeu-formes', 'Un triangle ne se déforme pas.'], ['jeu-metiers', 'jeu-3d-chantier', 'Sur un chantier, dix métiers travaillent ensemble.'],
      ['jeu-solfege', 'jeu-fractions', 'Une blanche vaut la moitié d’une ronde.'], ['jeu-3d-globe', 'jeu-tour-du-monde', 'Du globe au pays, on se rapproche.'], ['jeu-cristaux', 'jeu-flocons', 'La glace est un cristal : ses flocons ont six branches.'], ['jeu-patisserie', 'jeu-matiere', 'Un gâteau qui cuit, c’est de la matière qui change.']
    ],
    // ce qui relie chaque carte (hors des personnes) à un jeu où on la retrouve
    cartes: {
      tardigrade: 'microscope', komodo: '3d-safari', arbres: 'foret', scarabee: 'foret', dionee: 'potager', soleil: 'planetes meteo horloge calendrier', 'trou-noir': 'planetes 3d-fusee', lumiere: 'lumiere internet', orage: 'meteo circuits', 'raie-torpille': '3d-ocean',
      'baleine-bleue': '3d-ocean', narval: '3d-ocean', dauphin: '3d-ocean', pieuvre: '3d-ocean', 'poisson-archer': '3d-ocean', 'crevette-mante': '3d-ocean couleurs', axolotl: '3d-ocean', 't-rex': '3d-dinos', quetzalcoatlus: '3d-dinos', pakicetus: '3d-dinos 3d-ocean',
      cerveau: 'corps emotions echecs logique ludotheque lecture sante', squelette: '3d-corps corps danse sante', 'calmar-colossal': '3d-ocean', baudroie: '3d-ocean', araignee: 'foret', vampire: '3d-ocean', 'feu-follet': 'matiere', 'noyau-terre': '3d-volcan 3d-globe', guepard: '3d-safari olympiades', taupe: 'foret',
      volcan: '3d-volcan', salamandre: 'foret', 'fou-rire': 'emotions spectacle', 'arc-en-ciel': 'lumiere meteo', quokka: '3d-safari', pharaon: '3d-egypte histoire', ninja: 'karate', pliage: 'flocons fractions', hexagone: '3d-abeilles formes 3d-cubes', aurore: 'meteo 3d-globe', sapin: 'foret marche-noel', renne: 'tournee-traineau marche-noel', flocon: 'flocons',
      seiche: '3d-ocean', faucon: 'aeroport olympiades', 'chauve-souris': 'foret', colibri: 'potager', 'pop-corn': 'cuisine ferme', levure: 'patisserie', tartine: 'cuisine', oignon: 'cuisine potager', cameleon: '3d-safari couleurs pixel', 'grenouille-verre': 'foret',
      x3: 'tables', x2: 'tables fractions', addition: 'calcul monnaie', soustraction: 'calcul train', levier: 'engrenages 3d-chantier 3d-chateau', tsunami: '3d-globe', combustion: 'pompiers 3d-fusee', courant: 'circuits robot metro', zero: 'calcul', miroir: 'lumiere danse pixel', vantablack: 'couleurs', eclipse: 'planetes 3d-globe calendrier', prisme: 'lumiere couleurs', illusion: 'dessin studio artistes',
      loupe: 'microscope', 'miroir-archimede': 'lumiere', bathyscaphe: '3d-ocean', paratonnerre: 'meteo', aimant: 'matiere circuits', casque: 'orchestre solfege rythmes melodies', encre: 'codes ecriture lettres poste', sel: 'cuisine matiere', boussole: 'tresor 3d-globe tour-du-monde france'
    },
    // des voyages tout prêts : le chemin se calcule dans le réseau
    voyages: [['Des coccinelles à l’espace courbe', 's:reunir', 's:generale'], ['Du scribe d’Égypte à Einstein', 'g:ahmes', 'g:einstein'], ['De la baleine au piano', 'c:baleine-bleue', 'j:partitions'], ['Du pop-corn au trou noir', 'c:pop-corn', 'c:trou-noir'], ['De l’alphabet à Einstein', 'j:jeu-lettres', 'g:einstein'], ['Du robot à la machine de roues', 'j:jeu-internet', 'g:babbage']]
  };
  if (typeof module === 'object') module.exports = G; if (typeof window === 'object') window.GEANTS = G;
})();
