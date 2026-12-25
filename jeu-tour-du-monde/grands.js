/* Le grand tour du monde : douze étapes pour 9 à 12 ans (CM1 à sixième), et les premiers pas, pour 3 ans.
 * Ces deux voyages ne s'ouvrent qu'à un joueur dont le niveau le demande (voir « Le bon départ » dans jeu.js).
 * Une étape « grands » : trois ou quatre questions tirées au sort dans son paquet, puis un pays mystère à trouver sur le globe.
 * mots : quatre réponses, la première est la bonne (le jeu les mélange) ; suite : à toucher dans l'ordre écrit ; lieu : à toucher sur le globe.
 * Les nombres sont arrondis ; leurs sources sont dans SOURCES.md. outils/preuves.js refait les calculs et les tracés (node verifier.js). */
(racine => {
  'use strict';
  const mots = (id, t, c, aide, plus) => ({ id, type: 'mots', t, c, aide, ...plus });
  const suite = (id, t, c, aide, plus) => ({ id, type: 'suite', t, c, aide, ...plus });
  const pays = (id, t, nom, aide, plus) => ({ id, type: 'lieu', t, pays: nom, aide, ...plus });
  const cont = (id, t, code, aide, plus) => ({ id, type: 'lieu', t, continent: code, aide, ...plus });
  const ocean = (id, t, code, aide, plus) => ({ id, type: 'lieu', t, ocean: code, aide, ...plus });

  const FIGURES = {
    peuples: { type: 'tableau', titre: 'Cinq pays en 2024', tete: ['', "millions d'habitants", 'millions de km²'], lignes: [['Inde', '1 450', '3,3'], ['Chine', '1 420', '9,6'], ['États-Unis', '345', '9,5'], ['Brésil', '212', '8,5'], ['France', '68', '0,6']] },
    sommets: { type: 'barres', titre: 'Cinq sommets, en mètres', lignes: [['Everest', 8849], ['Aconcagua', 6961], ['Kilimandjaro', 5895], ['mont Blanc', 4806], ['mont Fuji', 3776]] },
    densites: { type: 'tableau', titre: 'Habitants par km²', tete: ['', 'densité'], lignes: [['Bangladesh', '1 200'], ['France', '120'], ['Canada', '4'], ['Mongolie', '2']] },
    climats: { type: 'tableau', titre: 'Le temps moyen dans quatre villes', tete: ['', 'janvier', 'juillet', 'pluie par an'], lignes: [['Singapour', '27 °C', '28 °C', '2 100 mm'], ['Le Caire', '15 °C', '28 °C', '20 mm'], ['Moscou', '−6 °C', '20 °C', '700 mm'], ['Sydney', '23 °C', '13 °C', '1 200 mm']] },
    heures: { type: 'tableau', titre: 'En décembre, quand il est midi à Paris', tete: ['ville', 'heure'], lignes: [['Los Angeles', '3 h'], ['New York', '6 h'], ['Paris', '12 h'], ['Tokyo', '20 h'], ['Sydney', '22 h']] },
  };
  const P = { fig: 'peuples' }, S = { fig: 'sommets' }, C = { fig: 'climats' }, H = { fig: 'heures' };
  const coord = (id, la, lo, nom) => pays(id, `Suis le quadrillage. Quel pays est à ${Math.abs(la)}° ${la > 0 ? 'nord' : 'sud'} et ${lo ? Math.abs(lo) + '° ' + (lo > 0 ? 'est' : 'ouest') : '0° de longitude'} ? Touche-le.`, nom,
    `Pars du croisement de l'équateur et du méridien zéro. ${la > 0 ? 'Monte vers le nord' : 'Descends vers le sud'} jusqu'à ${Math.abs(la)}°${lo ? `, puis va vers ${lo > 0 ? "l'est" : "l'ouest"} jusqu'à ${Math.abs(lo)}°` : ''}.`, { grille: 1, point: [la, lo], lot: 'c' });

  const VOYAGE9 = [
    { id: 'g-islande', niveau: 8.5, titre: 'Continents et océans', pays: 'Islande', le: "l'Islande", lat: 65, lon: -18.5, genre: 'noel', fete: 'Les treize lutins',
      enigme: "Je suis une île de volcans et de glaciers, dans le nord de l'océan Atlantique, juste sous le cercle polaire. Qui suis-je ?",
      questions: [
        mots('borde', "Quel océan touche à la fois l'Europe, l'Afrique et l'Amérique ?", ["l'océan Atlantique", "l'océan Pacifique", "l'océan Indien", "l'océan Austral"], "L'océan Atlantique sépare l'Amérique de l'Europe et de l'Afrique."),
        ocean('separe', "Touche l'océan qui sépare l'Afrique de l'Australie.", 'IND', "Entre l'Afrique, à l'ouest, et l'Australie, à l'est, s'étend l'océan Indien."),
        cont('tropiques', "Un seul continent est traversé par l'équateur et par les deux tropiques. Touche-le.", 'AF', "L'Afrique s'étend loin au nord et loin au sud de l'équateur : les deux tropiques la traversent."),
        suite('oceans', 'Touche ces océans, du plus grand au plus petit.', ['Pacifique', 'Atlantique', 'Indien', 'Arctique'], "Le Pacifique est immense, l'Atlantique vient après, puis l'océan Indien. L'Arctique est le plus petit."),
        mots('cheval', 'Quel pays est à cheval sur deux continents ?', ['la Russie', "l'Allemagne", 'le Canada', 'la Chine'], "La Russie commence en Europe et continue en Asie. Les monts Oural marquent la limite."),
        cont('science', 'Aucun pays ne le possède : il est réservé à la paix et à la science. Touche ce continent.', 'AQ', "C'est l'Antarctique, tout au sud. Un traité signé en 1959 en fait une terre de paix et de science."),
      ],
      recit: "En Islande, treize lutins farceurs descendent de la montagne avant Noël, un par nuit. Les enfants posent une chaussure près de la fenêtre : ceux qui ont été sages y trouvent un petit cadeau, les autres, parfois une pomme de terre !",
      objet: 'chaussure', nomObjet: 'Une chaussure à la fenêtre', teinte: '#24408f' },
    { id: 'g-maroc', niveau: 8.8, titre: 'Garder le cap', pays: 'Maroc', le: 'le Maroc', lat: 32, lon: -6, genre: 'autre', fete: 'Le nouvel an amazigh',
      enigme: "Mes côtes touchent l'océan Atlantique et la mer Méditerranée. L'Espagne n'est qu'à 14 kilomètres. Je suis en Afrique. Qui suis-je ?",
      questions: [
        mots('cap1', "Sur le globe, on va de la France à l'Islande. Quel cap suit-on ?", ['nord-ouest', 'nord-est', 'sud-ouest', 'sud-est'], "L'Islande est plus au nord que la France, et plus à l'ouest : on va vers le nord-ouest.", { cap: [[48.9, 2.3], [65, -18.5]] }),
        mots('cap2', "On va de l'Inde à Madagascar. Quel cap suit-on ?", ['sud-ouest', 'nord-ouest', 'sud-est', 'nord-est'], "Madagascar est de l'autre côté de l'équateur, donc plus au sud, et du côté de l'Afrique, donc plus à l'ouest.", { cap: [[22, 79], [-19, 46.7]] }),
        mots('suez', "Un bateau va de l'Inde à la France. Quel canal lui évite de faire le tour de l'Afrique ?", ['le canal de Suez', 'le canal de Panama', 'le canal du Midi', 'la Manche'], "Le canal de Suez, en Égypte, relie la mer Rouge à la mer Méditerranée."),
        mots('panama', "Un bateau va de New York à la Californie. Quel canal lui évite de faire le tour de l'Amérique du Sud ?", ['le canal de Panama', 'le canal de Suez', 'le canal du Midi', 'la Manche'], "Le canal de Panama relie l'océan Atlantique à l'océan Pacifique, là où l'Amérique est la plus étroite."),
        pays('sud', "Pars de Paris et va tout droit vers le sud. Quel est le premier pays d'Afrique que tu atteins ? Touche-le.", 'Algérie', "On traverse la France, le nord-est de l'Espagne, la mer Méditerranée, puis on arrive en Algérie.", { route: [48.9, 2.3, 'sud', 'AF'] }),
        pays('est', "Pars de Tokyo et va tout droit vers l'est. Quel est le premier pays que tu atteins ? Touche-le.", 'États-Unis', "À l'est du Japon, il n'y a que l'océan Pacifique… jusqu'à la côte ouest des États-Unis.", { route: [35.7, 141.5, 'est', ''] }),
      ],
      recit: "Au Maroc vivent beaucoup d'Amazighs, qu'on appelle aussi les Berbères. Leur nouvel an se fête à la mi-janvier, en famille, autour d'un grand repas. Depuis 2024, le 14 janvier est même un jour férié dans tout le pays.",
      objet: 'tajine', nomObjet: 'Un plat en terre cuite', teinte: '#ffd9a8' },
    { id: 'g-nigeria', niveau: 9, titre: 'Lire un tableau', pays: 'Nigeria', le: 'le Nigeria', lat: 9.5, lon: 8, genre: 'noel', fete: 'Noël au village',
      enigme: "Je suis le pays le plus peuplé d'Afrique, avec plus de 230 millions d'habitants. Je suis entre le Bénin, à l'ouest, et le Cameroun, à l'est. Qui suis-je ?",
      questions: [
        mots('deux', "À eux deux, l'Inde et la Chine ont environ combien d'habitants ?", ['2,9 milliards', '900 millions', '1,4 milliard', '8 milliards'], '1 450 millions + 1 420 millions = 2 870 millions. Mille millions font un milliard : environ 2,9 milliards.', P),
        mots('fois', "Les États-Unis ont environ combien de fois plus d'habitants que la France ?", ['5 fois', '2 fois', '10 fois', '50 fois'], '5 fois 68 font 340 : très près de 345. Environ 5 fois plus.', P),
        mots('grand', "Quel pays est presque aussi grand que la Chine, avec quatre fois moins d'habitants ?", ['les États-Unis', "l'Inde", 'le Brésil', 'la France'], 'Les États-Unis : 9,5 millions de km², presque comme la Chine, et 4 fois 345 font 1 380 millions, presque comme la Chine aussi.', P),
        suite('range', "Touche ces pays, du moins peuplé au plus peuplé.", ['France', 'Brésil', 'États-Unis', 'Chine'], 'Compare les nombres de la première colonne : 68, puis 212, puis 345, puis 1 420 millions.', P),
        mots('huit', "Sur la Terre, nous sommes environ 8 milliards. Sur 8 personnes, combien vivent en Inde ou en Chine ?", ['environ 3', 'environ 1', 'environ 5', 'environ 7'], "L'Inde et la Chine ont ensemble presque 3 milliards d'habitants. 3 milliards sur 8 milliards, c'est 3 personnes sur 8.", P),
        mots('piege', 'Le Brésil est bien plus grand que l’Inde. Que montre le tableau ?'.replace('’', "'"), ["il est moins peuplé que l'Inde", "il est plus peuplé que l'Inde", "il a autant d'habitants", 'il est plus grand que la Chine'], 'Un grand pays n\'est pas toujours très peuplé : le Brésil a 212 millions d\'habitants, l\'Inde 1 450 millions.', P),
      ],
      recit: "Au Nigeria, chrétiens et musulmans sont à peu près aussi nombreux. Avant Noël, beaucoup de familles quittent les grandes villes pour rejoindre leur village. On partage un grand plat de riz à la tomate et aux épices.",
      objet: 'bol', nomObjet: 'Un plat de riz à la tomate', teinte: '#d9f5c9' },
    { id: 'g-madagascar', niveau: 9.3, titre: 'Mesurer la Terre', pays: 'Madagascar', le: 'Madagascar', lat: -19, lon: 46.7, genre: 'noel', fete: 'Noël et les litchis',
      enigme: "Je suis la quatrième plus grande île du monde, dans l'océan Indien, à 400 kilomètres environ de l'Afrique. Presque tous les lémuriens vivent chez moi. Qui suis-je ?",
      questions: [
        mots('pole', "Le tour de la Terre mesure environ 40 000 km. Combien y a-t-il de l'équateur au pôle Nord ?", ['10 000 km', '5 000 km', '20 000 km', '40 000 km'], "De l'équateur au pôle, on fait un quart du tour de la Terre : 40 000 ÷ 4 = 10 000."),
        mots('echelle', 'Un globe a 40 cm de tour. La Terre a 40 000 km de tour. Sur ce globe, 1 cm vaut…', ['1 000 km', '10 km', '100 km', '10 000 km'], '40 cm valent 40 000 km. 1 cm, c\'est 40 fois moins : 40 000 ÷ 40 = 1 000 km.'),
        mots('avion', "De Paris à Tokyo, il y a environ 9 700 km. Un avion fait 800 km en une heure. Combien de temps vole-t-il, à peu près ?", ['12 heures', '5 heures', '24 heures', '50 heures'], '10 fois 800 font 8 000, et 12 fois 800 font 9 600 : environ 12 heures.', { km: [[48.9, 2.3], [35.7, 139.7], 9700] }),
        mots('bateau', 'Un cargo avance de 40 km par heure, jour et nuit. Combien fait-il en 24 heures ?', ['960 km', '240 km', '400 km', '4 000 km'], '20 fois 40 font 800, et 4 fois 40 font 160 : 800 + 160 = 960.'),
        suite('villes', 'Touche ces villes, de la plus proche à la plus éloignée de Paris.', ['Rome', 'Le Caire', 'New York', 'Sydney'], "Rome est en Europe, à 1 100 km. Le Caire est de l'autre côté de la Méditerranée, à 3 200 km. New York est à 5 800 km, et Sydney à presque 17 000 km.", { depuis: [48.9, 2.3], points: [[41.9, 12.5], [30.05, 31.25], [40.7, -74], [-33.9, 151.2]] }),
        mots('demi', "Deux villes sont exactement de part et d'autre de la Terre. Quelle distance les sépare, au plus court ?", ['20 000 km', '10 000 km', '40 000 km', '80 000 km'], "Au plus loin, on fait la moitié du tour : 40 000 ÷ 2 = 20 000. Au-delà, il vaut mieux passer de l'autre côté !"),
      ],
      recit: "À Madagascar, Noël tombe en été, à la saison des pluies. En décembre, les litchis sont mûrs : on en trouve partout, et on les partage au repas de fête.",
      objet: 'litchi', nomObjet: 'Des litchis', teinte: '#d9f5c9' },
    { id: 'g-turquie', niveau: 9.6, titre: 'Les capitales', pays: 'Turquie', le: 'la Turquie', lat: 39, lon: 35, genre: 'autre', fete: 'Le pays de saint Nicolas',
      enigme: "Ma plus grande ville, Istanbul, est à cheval sur l'Europe et l'Asie. Pourtant, ma capitale est Ankara. Qui suis-je ?",
      questions: [
        mots('australie', "Quelle est la capitale de l'Australie ?", ['Canberra', 'Sydney', 'Melbourne', 'Perth'], "Sydney et Melbourne se disputaient la place : on a construit Canberra entre les deux.", { lot: 'm' }),
        mots('canada', 'Quelle est la capitale du Canada ?', ['Ottawa', 'Toronto', 'Montréal', 'Vancouver'], "Toronto est la plus grande ville du Canada, mais la capitale est Ottawa.", { lot: 'm' }),
        mots('bresil', 'Quelle est la capitale du Brésil ?', ['Brasilia', 'Rio de Janeiro', 'Buenos Aires', 'Lima'], "Brasilia a été construite exprès, loin de la mer, et elle est la capitale depuis 1960. Avant, c'était Rio de Janeiro.", { lot: 'm' }),
        mots('usa', 'Quelle est la capitale des États-Unis ?', ['Washington', 'New York', 'Los Angeles', 'Chicago'], "New York est la plus grande ville des États-Unis, mais le président travaille à Washington, la capitale.", { lot: 'm' }),
        pays('nairobi', 'Nairobi est la capitale de quel pays ? Touche-le.', 'Kenya', "Nairobi est la capitale du Kenya, dans l'est de l'Afrique, sur l'équateur.", { lot: 'l' }),
        pays('lima', 'Lima est la capitale de quel pays ? Touche-le.', 'Pérou', "Lima est la capitale du Pérou, en Amérique du Sud, au bord de l'océan Pacifique.", { lot: 'l' }),
        pays('oslo', 'Oslo est la capitale de quel pays ? Touche-le.', 'Norvège', "Oslo est la capitale de la Norvège, dans le nord de l'Europe, à l'ouest de la Suède.", { lot: 'l' }),
        pays('oulan', 'Oulan-Bator est la capitale de quel pays ? Touche-le.', 'Mongolie', "Oulan-Bator est la capitale de la Mongolie, entre la Russie et la Chine.", { lot: 'l' }),
      ], tire: { m: 2, l: 2 },
      recit: "En Turquie, la plupart des habitants sont musulmans et ne fêtent pas Noël. Mais beaucoup de familles décorent un sapin pour le Nouvel An. Et saint Nicolas, qui a inspiré le Père Noël, vivait il y a très longtemps sur la côte sud de ce pays.",
      objet: 'sapin', nomObjet: 'Un sapin du Nouvel An', teinte: '#ffd9d0' },
    { id: 'g-nepal', niveau: 10, titre: 'Sommets et fosses', pays: 'Népal', le: 'le Népal', lat: 28.2, lon: 84, genre: 'autre', fete: 'Le jour des chiens',
      enigme: "Je suis un pays sans mer, coincé entre l'Inde et la Chine. L'Everest se dresse sur ma frontière nord. Qui suis-je ?",
      questions: [
        mots('ecart', "De combien de mètres l'Everest dépasse-t-il le mont Blanc ?", ['environ 4 000 m', 'environ 2 000 m', 'environ 6 000 m', 'environ 8 000 m'], '8 849 − 4 806 = 4 043 : environ 4 000 m de plus.', S),
        mots('glace', "Le Kilimandjaro est tout près de l'équateur. Pourquoi y a-t-il de la glace à son sommet ?", ['plus on monte, plus il fait froid', 'il est près du pôle Sud', "le Soleil ne l'éclaire jamais", 'la mer y est gelée'], "À 5 895 m d'altitude, il fait très froid, même près de l'équateur.", S),
        mots('fosse', "La fosse des Mariannes descend à 11 000 m sous la mer. Si on y posait l'Everest, où serait son sommet ?", ["2 000 m sous l'eau", "juste à la surface", "2 000 m au-dessus de l'eau", "8 000 m sous l'eau"], "L'Everest mesure presque 9 000 m. 11 000 − 9 000 = 2 000 : son sommet resterait à 2 000 m sous l'eau.", S),
        mots('froid', "En montagne, on perd environ 6 °C quand on monte de 1 000 m. Il fait 20 °C à 1 000 m. Combien fait-il à 4 000 m ?", ['2 °C', '14 °C', '8 °C', '−4 °C'], 'On monte de 3 000 m, soit 3 fois 1 000 m. On perd 3 × 6 = 18 °C : 20 − 18 = 2.'),
        mots('plaques', "Pourquoi les montagnes de l'Himalaya montent-elles encore, tout doucement ?", ["l'Inde pousse contre l'Asie", "la neige s'y entasse", 'le vent y apporte du sable', 'la mer se vide'], "L'Inde avance de quelques centimètres par an et pousse contre l'Asie : la roche se plisse et se soulève."),
        cont('andes', "La plus longue chaîne de montagnes sur terre, la cordillère des Andes, est sur quel continent ? Touche-le.", 'AM', "Les Andes longent toute la côte ouest de l'Amérique du Sud, sur environ 7 000 km."),
      ],
      recit: "En automne, le Népal fête la lumière pendant cinq jours. Un de ces jours est réservé aux chiens ! On les remercie d'être de bons gardiens et de bons amis : on leur passe un collier de fleurs et on leur donne un bon repas.",
      objet: 'fleurs', nomObjet: 'Un collier de fleurs', teinte: '#bfeaf5' },
    { id: 'g-coree', niveau: 10.3, titre: 'Serrés ou dispersés ?', pays: 'Corée du Sud', le: 'la Corée du Sud', lat: 36.3, lon: 128, genre: 'autre', fete: 'Le Nouvel An de la lune',
      enigme: "Je suis la moitié d'une presqu'île, entre la Chine et le Japon. Ma capitale est Séoul. Je suis petit, mais plus de 500 habitants vivent sur chacun de mes km². Qui suis-je ?",
      questions: [
        mots('calcul', "La densité, c'est le nombre d'habitants par km². Un pays a 20 millions d'habitants sur 100 000 km². Sa densité est de…", ['200', '20', '2 000', '2'], '20 000 000 ÷ 100 000 = 200 habitants par km².'),
        mots('fois', "Combien de fois la densité de la France est-elle plus forte que celle du Canada ?", ['30 fois', '3 fois', '300 fois', '4 fois'], '4 fois 30 font 120 : la densité de la France est 30 fois plus forte.', { fig: 'densites' }),
        mots('froid', "Pourquoi y a-t-il si peu d'habitants par km² au Canada ?", ['le pays est immense et son nord très froid', "il n'y a pas d'eau", "c'est un tout petit pays", 'le pays est couvert de désert de sable'], "Le Canada est le deuxième plus grand pays du monde. Presque tout le monde vit dans le sud, où il fait moins froid.", { fig: 'densites' }),
        mots('compare', "Le pays rouge a 10 millions d'habitants sur 50 000 km². Le pays bleu a 30 millions d'habitants sur 300 000 km². Où est-on le plus serré ?", ['dans le pays rouge', 'dans le pays bleu', 'pareil dans les deux', 'on ne peut pas savoir'], 'Pays rouge : 200 habitants par km². Pays bleu : 100 habitants par km². Le bleu a plus d\'habitants, mais bien plus de place.'),
        mots('terre', "La Terre compte 8 milliards d'habitants et 150 millions de km² de terres. Cela fait environ combien d'habitants par km² ?", ['50', '5', '500', '5 000'], '150 millions × 50 = 7 500 millions, soit 7,5 milliards : très près de 8. Environ 50 habitants par km².'),
        suite('range', 'Touche ces pays, du plus serré au moins serré.', ['Bangladesh', 'France', 'Canada', 'Mongolie'], 'Plus la densité est grande, plus les habitants sont serrés : 1 200, puis 120, puis 4, puis 2.', { fig: 'densites' }),
      ],
      recit: "En Corée du Sud, Noël est un jour férié. Mais la grande fête de famille est le Nouvel An de la lune, en janvier ou en février. Les enfants saluent leurs grands-parents et reçoivent un peu d'argent. On mange une soupe aux galettes de riz.",
      objet: 'soupe', nomObjet: 'Une soupe de fête', teinte: '#ffd9d0' },
    { id: 'g-indonesie', niveau: 10.6, titre: 'Lire un climat', pays: 'Indonésie', le: "l'Indonésie", lat: -0.5, lon: 114, genre: 'autre', fete: 'Le jour du silence',
      enigme: "Je suis fait de plus de 17 000 îles, entre l'océan Indien et l'océan Pacifique. L'équateur me traverse : il fait chaud et humide toute l'année. Qui suis-je ?",
      questions: [
        mots('desert', 'Laquelle de ces villes est dans un désert ?', ['Le Caire', 'Moscou', 'Singapour', 'Sydney'], 'Un désert, c\'est un endroit où il ne pleut presque jamais : 20 mm par an au Caire.', C),
        mots('sud', "Laquelle de ces villes est dans l'hémisphère Sud ?", ['Sydney', 'Moscou', 'Le Caire', 'Singapour'], "Dans l'hémisphère Sud, janvier est en été et juillet en hiver. À Sydney, il fait 23 °C en janvier et 13 °C en juillet.", C),
        mots('egal', "Dans quelle ville la température change-t-elle le moins entre janvier et juillet ?", ['Singapour', 'Moscou', 'Le Caire', 'Sydney'], "À Singapour, tout près de l'équateur : 27 °C et 28 °C. Un seul degré d'écart !", C),
        mots('ecart', "À Moscou, quel est l'écart entre janvier et juillet ?", ['26 °C', '14 °C', '20 °C', '6 °C'], 'De −6 à 0, il y a 6 degrés ; de 0 à 20, il y en a 20. 6 + 20 = 26.', C),
        mots('nom', 'Il fait chaud et il pleut beaucoup toute l\'année. Ce climat est…', ['équatorial', 'désertique', 'polaire', 'méditerranéen'], "C'est le climat équatorial, près de l'équateur. Il fait pousser les grandes forêts toujours vertes."),
        cont('foret', "La plus grande forêt équatoriale du monde est l'Amazonie. Touche son continent.", 'AM', "L'Amazonie est en Amérique du Sud, surtout au Brésil."),
      ],
      recit: "En Indonésie, on fête l'Aïd, Noël et bien d'autres jours. Sur l'île de Bali, en mars en général, le Nouvel An est un jour de silence : personne ne travaille, on reste chez soi, on éteint les lumières, et même l'aéroport est fermé !",
      objet: 'lune', nomObjet: 'Une nuit de silence', teinte: '#24408f' },
    { id: 'g-nouvelle-zelande', niveau: 10.9, titre: 'Saisons, jour et nuit', pays: 'Nouvelle-Zélande', le: 'la Nouvelle-Zélande', lat: -43.5, lon: 171.5, genre: 'noel', fete: 'Noël au début de l\'été',
      enigme: "Je suis formée de deux grandes îles, au sud-est de l'Australie. Mon oiseau célèbre, le kiwi, ne sait pas voler. Qui suis-je ?",
      questions: [
        mots('penche', 'Pourquoi y a-t-il des saisons ?', ['la Terre est penchée en tournant autour du Soleil', 'la Terre se rapproche du Soleil en été', 'le Soleil chauffe plus certains mois', "les nuages cachent le Soleil l'hiver"], "L'axe de la Terre est penché : pendant six mois, le nord est mieux éclairé ; les six autres mois, c'est le sud."),
        mots('noel', 'Dans lequel de ces pays Noël tombe-t-il en été ?', ["l'Argentine", 'le Canada', 'le Japon', 'la Suède'], "L'Argentine est dans l'hémisphère Sud : décembre y est en été."),
        mots('pole', 'Fin décembre, que se passe-t-il au pôle Sud ?', ['le Soleil ne se couche pas', 'il fait nuit toute la journée', 'le jour dure 12 heures', 'la glace fond entièrement'], "En décembre, le pôle Sud est penché vers le Soleil : il fait jour 24 heures sur 24. Au pôle Nord, c'est la nuit."),
        mots('juin', "Le 21 juin, c'est le début de l'été à Paris. À Sydney, c'est le début…", ["de l'hiver", "de l'été", 'du printemps', "de l'automne"], "Les saisons sont inversées d'un hémisphère à l'autre : l'été au nord, c'est l'hiver au sud."),
        mots('equateur', "À l'équateur, combien de temps dure le jour, du lever au coucher du Soleil ?", ["environ 12 heures, toute l'année", "16 heures en été, 8 heures en hiver", "24 heures en été", "environ 6 heures, toute l'année"], "À l'équateur, le jour et la nuit durent presque autant, en toute saison. Plus on s'en éloigne, plus la durée du jour change."),
        mots('lever', 'La Terre tourne vers l\'est. Un même matin, dans quelle ville le Soleil se lève-t-il en premier ?', ['Tokyo', 'New Delhi', 'Paris', 'New York'], "Le Soleil se lève d'abord sur les villes les plus à l'est : Tokyo, puis New Delhi, puis Paris, puis New York."),
      ],
      recit: "En Nouvelle-Zélande, Noël tombe au tout début de l'été. En décembre, un arbre du bord de mer se couvre de fleurs rouges : on l'appelle l'arbre de Noël de Nouvelle-Zélande. Beaucoup de familles pique-niquent dehors.",
      objet: 'fleur', nomObjet: 'Une fleur rouge de décembre', teinte: '#bfeaf5' },
    { id: 'g-equateur', niveau: 11.2, titre: 'Latitude et longitude', pays: 'Équateur', le: "l'Équateur", lat: -1.5, lon: -78.5, genre: 'autre', fete: "Adieu, l'année finie !", tire: { c: 2, m: 2 },
      enigme: "Je porte le nom de la ligne qui me traverse, à 0° de latitude. Je suis en Amérique du Sud, au bord du Pacifique, au nord du Pérou. Qui suis-je ?",
      questions: [
        coord('c-egypte', 30, 30, 'Égypte'), coord('c-algerie', 30, 0, 'Algérie'), coord('c-chine', 30, 100, 'Chine'), coord('c-australie', -30, 120, 'Australie'), coord('c-canada', 60, -110, 'Canada'), coord('c-bresil', -10, -50, 'Brésil'),
        mots('zero', 'Un bateau est à 0° de latitude et 0° de longitude. Où est-il ?', ["dans l'Atlantique, près de l'Afrique", "au milieu de l'Afrique", 'au pôle Nord', 'à Paris'], "C'est le croisement de l'équateur et du méridien de Greenwich, dans l'océan Atlantique, au sud du Ghana.", { lot: 'm', grille: 1, point: [0, 0] }),
        mots('sydney', 'Quelle ville est à 34° sud et 151° est ?', ['Sydney', 'Paris', 'New York', 'Pékin'], "34° sud : on est dans l'hémisphère Sud. Dans cette liste, seule Sydney s'y trouve.", { lot: 'm', grille: 1 }),
        mots('pole', 'Quelle est la latitude du pôle Nord ?', ['90° nord', '0°', '45° nord', '180° nord'], "On compte 0° à l'équateur et 90° aux pôles : c'est un quart de tour.", { lot: 'm', grille: 1 }),
        mots('moitie', "Quelle ville est à peu près à mi-chemin entre l'équateur et le pôle Nord ?", ['Bordeaux', 'Le Caire', 'Oslo', 'Singapour'], "À mi-chemin de 0° et de 90°, il y a 45° nord. Le 45e parallèle passe tout près de Bordeaux.", { lot: 'm', grille: 1, moitie: [44.8, 30.05, 59.9, 1.3] }),
      ],
      recit: "En Équateur, on fabrique à la fin de décembre de grands bonshommes de papier et de chiffon : ils représentent l'année qui finit. Le 31 décembre à minuit, on les brûle dans la rue, pour laisser partir les mauvais souvenirs.",
      objet: 'bonhomme', nomObjet: 'Un bonhomme de papier', teinte: '#ffe9b8' },
    { id: 'g-etats-unis', niveau: 11.5, titre: 'Quelle heure là-bas ?', pays: 'États-Unis', le: 'les États-Unis', sont: true, lat: 39.5, lon: -99, genre: 'noel', fete: 'Le compte à rebours',
      enigme: "Il faut six fuseaux horaires pour mes cinquante États, d'un océan à l'autre et jusqu'à Hawaï. Au nord, j'ai le Canada ; au sud, le Mexique. Qui suis-je ?",
      questions: [
        mots('tokyo', "Quel est le décalage entre Paris et Tokyo, en décembre ?", ['8 heures', '4 heures', '12 heures', '20 heures'], 'Quand il est 12 h à Paris, il est 20 h à Tokyo : 20 − 12 = 8.', H),
        mots('appel', "À 18 h, Léa appelle de Paris son cousin de New York. Quelle heure est-il chez lui ?", ['midi', '8 h', '14 h', 'minuit'], 'À New York, il est 6 heures de moins : 18 − 6 = 12.', H),
        mots('retour', "Il est 8 h du matin à Los Angeles. Quelle heure est-il à Paris ?", ['17 h', '23 h', '11 h', '1 h'], 'Midi à Paris, 3 h à Los Angeles : 9 heures d\'écart. 8 + 9 = 17.', H),
        mots('vol', "Un avion quitte Paris à 10 h et vole 8 heures. Quelle heure est-il à New York quand il arrive ?", ['midi', '18 h', '16 h', '4 h'], 'Il est 10 + 8 = 18 h à Paris. À New York, 6 heures de moins : 12 h.', H),
        mots('degres', "La Terre fait un tour, 360°, en 24 heures. De combien tourne-t-elle en une heure ?", ['15°', '24°', '30°', '60°'], '360 ÷ 24 = 15. Un fuseau horaire fait donc 15° de large, en gros.'),
        mots('demain', "Il est 15 h à Paris, le 31 décembre. Dans quelle ville est-on déjà en janvier ?", ['Sydney', 'Tokyo', 'New York', 'Los Angeles'], 'À Sydney, il y a 10 heures de plus : 15 + 10 = 25, donc 1 h du matin, le 1er janvier. À Tokyo, il n\'est que 23 h.', H),
      ],
      recit: "Le 31 décembre, à New York, des milliers de personnes se serrent sur une grande place. Une boule lumineuse descend le long d'un mât pendant la dernière minute de l'année. À zéro, tout le monde crie : bonne année !",
      objet: 'boule', nomObjet: 'La boule du Nouvel An', teinte: '#24408f' },
    { id: 'g-groenland', niveau: 12, titre: 'Les pièges des cartes', pays: 'Groenland', le: 'le Groenland', lat: 72, lon: -40, genre: 'noel', fete: 'Les étoiles orange', defi: 2,
      enigme: "Je suis la plus grande île du monde, presque toute couverte de glace. Je fais partie du royaume du Danemark. Qui suis-je ?",
      questions: [
        mots('afrique', "Sur certaines cartes plates, une île glacée de 2,2 millions de km² paraît aussi grande que l'Afrique, qui en fait 30 millions. En vrai, l'Afrique est…", ['14 fois plus grande', '2 fois plus grande', '100 fois plus grande', 'aussi grande'], '14 fois 2,2 font environ 30. Ces cartes agrandissent beaucoup ce qui est près des pôles.'),
        mots('plat', 'Pourquoi une carte plate du monde est-elle toujours un peu fausse ?', ["on ne peut pas aplatir une boule sans la déformer", 'les bateaux se trompent en mesurant', 'les continents bougent trop vite', "l'encre s'étale sur le papier"], "Essaie avec une peau d'orange : pour l'aplatir, il faut la déchirer ou l'étirer. Seul le globe garde les bonnes formes."),
        suite('vastes', 'Touche ces pays, du plus vaste au moins vaste.', ['Russie', 'Canada', 'Brésil', 'Inde'], 'Russie : 17 millions de km². Canada : 10 millions. Brésil : 8,5 millions. Inde : 3,3 millions.'),
        mots('antipode', "On creuse un tunnel tout droit, de Paris au centre de la Terre, puis on continue. Près de quel pays ressort-on ?", ['la Nouvelle-Zélande', 'la Chine', "l'Afrique du Sud", 'le Chili'], "De 49° nord, on passe à 49° sud, et de l'autre côté du globe : on ressort dans le Pacifique, au large de la Nouvelle-Zélande.", { antipode: [48.9, 2.3] }),
        mots('court', "De Paris à Los Angeles, les avions passent près du cercle polaire. Pourquoi ?", ["sur le globe, c'est le plus court chemin", 'pour éviter la pluie', 'pour voler en descente', 'pour voir des ours blancs'], "Tends un fil sur un globe entre les deux villes : il monte vers le nord. Sur une carte plate, ce chemin paraît courbe, mais c'est le plus court.", { arc: [[48.9, 2.3], [34, -118.2], 60] }),
      ],
      recit: "En décembre, dans le nord du Groenland, le Soleil ne se lève pas du tout. Alors, dès le début de l'Avent, on accroche de grandes étoiles orange allumées aux fenêtres : elles réchauffent la nuit jusqu'en janvier.",
      objet: 'etoile', nomObjet: 'Une étoile orange', teinte: '#24408f' },
  ];

  // 3 ans : six petites étapes. Une image à choisir sur deux, puis le même animal à toucher sur le globe, à côté d'un seul autre (avec).
  const a = (id, animal, le, lat, lon, dans, fond, lieu, avec, t, autre, recit, objet, nomObjet, teinte, niveau) => ({ id: 'e-' + id, animal, le, lat, lon, dans, fond, lieu, avec, paire: { t, autre }, recit, objet, nomObjet, teinte, niveau, genre: 'nature', fete: '' });
  const VOYAGE3 = [
    a('ours', 'ours', "l'ours blanc", 76, -66, null, '#8fd3ff', "L'Arctique", 'renne', 'Qui est tout blanc ?', 'ara', "Voici l'ours blanc. Il vit dans la neige et la glace.", 'flocon', 'Un flocon', '#24408f', 3),
    a('girafe', 'girafe', 'la girafe', -1, 37.5, 'Kenya', '#c9eeb4', 'La savane', 'elephant', 'Qui a un très long cou ?', 'ours', "Voici la girafe. Elle mange les feuilles tout en haut des arbres.", 'acacia', 'Un arbre', '#ffe2b0', 3.1),
    a('elephant', 'elephant', "l'éléphant", 20, 78, 'Inde', '#ffd9a8', "L'Inde", 'girafe', 'Qui a une trompe ?', 'renne', "Voici l'éléphant. Il boit avec sa trompe !", 'diya', 'Une petite lampe', '#3b2a7a', 3.2),
    a('panda', 'panda', 'le panda', 31, 103, 'Chine', '#bfeccb', 'La Chine', 'elephant', 'Qui est noir et blanc ?', 'kangourou', "Voici le panda. Il mange du bambou toute la journée.", 'lanterne', 'Une lanterne rouge', '#ffe9b8', 3.3),
    a('kangourou', 'kangourou', 'le kangourou', -25, 134, 'Australie', '#ffe08a', "L'Australie", 'panda', 'Qui fait de grands sauts ?', 'elephant', "Voici le kangourou. Le bébé voyage dans la poche de sa maman.", 'coquillage', 'Un coquillage', '#bfeaf5', 3.4),
    a('ara', 'ara', 'le perroquet', -5, -60, 'Brésil', '#b4f0dc', "L'Amazonie", 'ours', 'Qui a des ailes et des plumes ?', 'girafe', "Voici le perroquet. Il vole dans la grande forêt, là où il fait chaud.", 'plume', 'Une plume', '#d9f5c9', 3.5),
  ];
  // les niveaux où s'apprennent d'habitude les étapes des deux voyages d'origine
  const NIVEAUX = { 4: [4, 4.2, 4.4, 4.6, 4.8, 5, 5.2, 5.4], 7: [6.5, 6.7, 6.9, 7.1, 7.3, 7.5, 7.7, 7.9, 8, 8.1, 8.2, 8.4] };
  // les espaces insécables : devant ? ! : ;, dans les nombres, entre un nombre et son unité
  const typo = t => t.replace(/ ([?!:;»÷×=])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d{3}(?!\d))/g, '$1\u00a0').replace(/(\d) (?=(km|m|cm|mm|h|°C|fois|heures|millions?|milliards?)(?![\wéèà]))/g, '$1\u00a0');
  VOYAGE9.concat(VOYAGE3).forEach(s => {
    ['enigme', 'recit', 'fete'].forEach(k => { if (s[k]) s[k] = typo(s[k]); }); if (s.paire) s.paire.t = typo(s.paire.t);
    (s.questions || []).forEach(q => { q.t = typo(q.t); q.aide = typo(q.aide); if (q.c) q.c = q.c.map(typo); });
  });
  Object.values(FIGURES).forEach(f => { f.titre = typo(f.titre); if (f.type === 'tableau') f.lignes = f.lignes.map(l => l.map(typo)); });
  const G = { VOYAGE9, VOYAGE3, FIGURES, NIVEAUX };
  if (typeof module !== 'undefined' && module.exports) module.exports = G; else racine.GRANDS = G;
})(this);
