/* Les voyages. Un voyage : { id, a, b, titre, pas: [six pas { nom, etapes }, et un septième ajouté par compare.js] } ; une étape : un geste de gestes.js et ses données.
 * Un texte écrit en liste va du plus simple au plus fouillé : [on montre, on lit un peu, on cherche les raisons]. min / max : pour quels niveaux l'étape existe.
 * « suite » : la question qui donne envie d'aller plus loin ; elle est écrite sur le bouton. Chaque fait et son année : SOURCES.md. */
(function (R) {
  'use strict';
  var node = typeof require !== 'undefined', D = R.Dessins || node && require('./dessins.js'), X = R.Scenes || node && require('./scenes.js'), ONDES = R.Ondes || node && require('./ondes.js'), V = { liste: [] };
  V.toutes = function () { return (V.carte ? [V.carte] : []).concat(V.liste); };      // la carte des familles (familles.js), puis les voyages
  V.un = function (id) { return V.toutes().filter(function (x) { return x.id === id; })[0]; };
  V.noms = ['Les drapeaux', 'Les deux pays', 'Les capitales', 'Remonter le temps', 'Les hymnes', 'La grande famille'];
  V.ajouter = function (x) { x.pas = x.pas.map(function (l, i) { return { nom: V.noms[i], etapes: l }; }); V.liste.push(x); };
  V.PARI = [{ mot: 'Un hasard', ico: 'des' }, { mot: 'La même famille', ico: 'famille' }, { mot: 'Une copie', ico: 'copie' }];
  V.pari = function (a, b, plus) { var o = { type: 'choix', scene: X.enigme(a, b), cle: 'pari', choix: V.PARI, dit: ['Pourquoi ils se ressemblent ? À ton avis ?', 'Pourquoi se ressemblent-ils autant ? Fais ton pari.', 'Deux pays, presque le même drapeau. Comment est-ce arrivé ? Fais ton pari.'], oui: 'Garde ton idée : on ira la vérifier dans le passé.', suite: 'Et les deux pays, ils se ressemblent ?' }, k; for (k in plus) o[k] = plus[k]; return o; };

  V.pays = (R.Monde || node && require('./monde.js')).NOMS;
  var CADRE = { nl: [-230, -262, 200, 232] }, LIEUX = { nl: [{ k: 'nl', nom: 'Pays-Bas', c: [0, -90], r: 95, e: [0, -84], indice: ['Il a la mer !', 'Les Pays-Bas ont une longue côte, sur la mer.', 'Les Pays-Bas ont une longue côte, sur la mer.'], dit: 'Oui ! Et le Luxembourg ?' }, { k: 'lu', nom: 'Luxembourg', c: [37, 166], r: 44, e: [37, 216], indice: ['Le tout petit, en bas.', 'Le Luxembourg est tout petit, loin de la mer.', 'Le Luxembourg n’a aucune côte.'], dit: 'Oui ! Et les Pays-Bas ?' }] };
  var PHOTO = {
    lu: { type: 'photo', image: 'luxembourg.jpg', l: 960, h: 720, credit: 'Luxembourg · photo Cro-Cop, CC BY 4.0', dit: ['Voilà Luxembourg, tout en bas !', 'Luxembourg, en vrai : la ville basse, au pied du rocher.', 'Luxembourg, en vrai : le Grund, la ville basse, au pied du rocher.'], cherche: [
      { z: [[0.12, 0.72, 0.85, 1], [0.38, 0.53, 0.66, 0.72]], q: 'Touche la rivière.', oui: ['Oui !', 'Oui ! Elle s’appelle l’Alzette.', 'Oui ! L’Alzette. Retiens son nom : elle est aussi dans une chanson.'], non: 'Regarde en bas : elle brille.' },
      { z: [[0.31, 0.24, 0.7, 0.44]], q: 'Touche la pente couverte d’arbres.', oui: ['Oui ! En haut, il y a l’autre moitié de la ville.', 'Oui ! La ville a deux étages : une moitié en bas, l’autre là-haut.', 'Oui ! La ville a deux étages : la ville basse au bord de l’eau, la ville haute sur le rocher.'], non: 'Regarde au fond, derrière les maisons.' },
      { z: [[0.735, 0.3, 0.82, 0.52], [0.9, 0.35, 1, 0.52]], q: 'Des maisons ont du bois dans leurs murs. Trouve-les !', oui: 'Oui ! Des poutres croisées tiennent le mur : ce sont des colombages.', non: 'Cherche des lignes sombres sur un mur clair.' }], suite: 'Et la capitale des Pays-Bas ?' },
    nl: { type: 'photo', image: 'amsterdam.jpg', l: 960, h: 640, credit: 'Amsterdam · photo Tobias Niepel, CC BY 2.0', dit: ['Nous voilà à Amsterdam !', 'Amsterdam, en vrai !', 'Amsterdam, en vrai. Des canaux ont été creusés tout autour du barrage.'], cherche: [
      { z: [[0.205, 0.645, 0.29, 0.765], [0.235, 0.575, 0.295, 0.65], [0.65, 0.6, 0.82, 0.705], [0.54, 0.605, 0.65, 0.655], [0.45, 0.56, 0.52, 0.605]], q: 'Touche un bateau.', oui: ['Oui !', 'Oui ! Certains habitent même sur un bateau.', 'Oui ! Avec plus de 160 canaux, certains habitent même sur un bateau.'], non: 'Cherche sur l’eau.' },
      { z: [[0.02, 0.56, 0.23, 0.7], [0.82, 0.585, 1, 0.67]], q: 'Et les vélos ?', oui: 'Trouvé !', non: 'Cherche le long des barrières.' },
      { z: [[0.7, 0.26, 1, 0.6], [0.44, 0.38, 0.7, 0.57], [0, 0.26, 0.21, 0.56]], q: 'Touche les maisons serrées les unes contre les autres.', oui: ['Oui ! Elles sont posées sur des troncs d’arbres.', 'Oui ! Le sol est mou : elles tiennent sur des troncs d’arbres plantés dessous.', 'Oui ! Le sol est si mou qu’elles tiennent sur des troncs d’arbres, plantés très profond.'], non: 'Regarde au bord de l’eau.' }], suite: 'Et leurs drapeaux, qui les a inventés ?' }
  };

  /* ==================== Pays-Bas et Luxembourg ==================== */
  V.ajouter({ id: 'nl-lu', a: 'nl', b: 'lu', titre: 'Pays-Bas et Luxembourg', pas: [
    [
      { type: 'superposer', a: 'nl', b: 'lu', na: 'Pays-Bas', nb: 'Luxembourg',
        dit: ['Le même drapeau ? Pose celui des Pays-Bas sur l’autre !', 'Le même drapeau, deux fois ? Pose celui des Pays-Bas sur celui du Luxembourg.', 'On dirait le même. Pour en être sûr, pose l’un sur l’autre.'],
        trouve: ['Regarde bien ! Tire le rond jaune, et touche ce qui change.', 'Tire le rond jaune pour comparer. Touche ce qui change.', 'Deux choses changent. Tire le rond jaune pour comparer, et touche-les.'], indice: 'Là, c’est pareil. Tire le rond jaune et cherche encore.',
        diff: [{ z: [0, 2 / 3, 0.9, 1], mot: 'un autre bleu', dit: 'Oui ! Bleu foncé aux Pays-Bas, bleu ciel au Luxembourg.' }, { z: [0.9, 0, 1, 2 / 3], mot: 'plus long', haut: true, dit: 'Oui ! Celui du Luxembourg est plus long.' }],
        oui: ['Bravo ! Presque pareils : un autre bleu, et un peu plus long.', 'Bien vu : le bleu n’est pas le même, et la longueur non plus.', 'Bien vu. Rouge, blanc, bleu dans le même ordre : seuls le bleu et la longueur changent.'], suite: 'Mais pourquoi se ressemblent-ils ?' },
      V.pari('nl', 'lu')
    ], [
      { type: 'placer', carte: 'nl-lu', cadre: CADRE.nl, lieux: LIEUX.nl, noms: [['mer du Nord', -190, -160, 1], ['Allemagne', 160, 40], ['Belgique', -110, 125], ['France', -130, 290]],
        dit: ['Pose chaque drapeau sur son pays.', 'Où sont-ils ? Pose chaque drapeau sur son pays.', 'Où sont-ils ? Le Luxembourg n’a pas de mer. Pose chaque drapeau sur son pays.'],
        oui: ['Presque voisins ! Les Pays-Bas ont la mer. Le Luxembourg, non.', 'Presque voisins : la Belgique est entre les deux. Les Pays-Bas ont la mer ; le Luxembourg, non.', 'Presque voisins, la Belgique entre les deux. Un pays ouvert sur la mer, l’autre enfermé dans les terres.'], suite: 'Lequel est le plus grand ?' },
      { type: 'remplir', g: 'nl', m: 'lu', ng: 'Pays-Bas', nm: 'Luxembourg', choix: [3, 13, 40], vrai: 13,
        dit: ['Le Luxembourg est petit. Glisse-le dans les Pays-Bas !', 'Même échelle ! Combien de fois le Luxembourg tient-il dans les Pays-Bas ?', 'Les deux pays à la même échelle. Combien de Luxembourg pour couvrir les Pays-Bas ?'], pose: 'On vérifie : glisse le Luxembourg dans les Pays-Bas.',
        oui: ['Treize Luxembourg, et un petit bout ! Les Pays-Bas sont bien plus grands.', 'Treize fois, et un petit bout en plus.', 'Treize fois et demie environ, sans compter les grandes eaux.'], suite: 'Treize fois plus d’habitants aussi ?' },
      { type: 'gens', g: 'nl', m: 'lu', ng: 'Pays-Bas', nm: 'Luxembourg', pg: 181, pm: 7, max: 300, legende: '1 point = 100 000 habitants', serre: 'g',
        dit: ['Où y a-t-il le plus de monde ? Touche ton idée.', 'Au Luxembourg, 7 points de gens. Et aux Pays-Bas ? Tire le bonhomme.', 'Le Luxembourg : 7 points. Les Pays-Bas ont 13 fois sa place. Combien de points ? Tire le bonhomme.'],
        oui: ['Oh là là, que de monde aux Pays-Bas !', '181 points : 18 millions d’habitants. Au Luxembourg, moins d’un million.', '181 points, 26 fois plus que le Luxembourg !'],
        qSerre: 'Dans quel pays vit-on le plus serré ? Touche-le.', indiceSerre: 'Regarde l’espace entre deux points.', ouiSerre: '26 fois plus de gens pour 13 fois plus de place : aux Pays-Bas, on est deux fois plus serré.', suite: ['Et la place, d’où vient-elle ?', 'Où trouver de la place pour tout le monde ?', 'Où trouver de la place pour tout le monde ?'] },
      { type: 'curseur', scene: X.polder.scene, poignee: X.polder.poignee, vers: X.polder.vers, nomPoignee: 'l’aile du moulin', retient: true,
        dit: ['Fais tourner le moulin !', 'Le champ est sous l’eau ! Fais tourner le moulin pour la pomper.', 'Ici, le sol est plus bas que la mer. Fais tourner le moulin, et regarde l’eau.'], dits: [[0.3, 'L’eau repart derrière la digue. Encore !']],
        oui: ['Plus d’eau ! Maintenant, les fleurs poussent.', 'Un champ au sec, plus bas que la mer ! Aujourd’hui, des pompes à moteur font ce travail.', 'Un quart du pays, environ, est plus bas que la mer. Les pompes à moteur ont remplacé les moulins.'], suite: 'Et la vie de tous les jours ?' },
      { type: 'ranger', casiers: [{ id: 'nl', k: ['nl'], nom: 'Pays-Bas', f: '#ffe9d2' }, { id: '2', k: ['nl', 'lu'], nom: 'Les deux', f: '#fff6d6' }, { id: 'lu', k: ['lu'], nom: 'Luxembourg', f: '#ddf1fb' }],
        dit: ['Où est-ce ? Range l’image.', 'Une journée là-bas. Où sommes-nous ? Range chaque image.', 'Une journée là-bas. Quel pays ? Ou les deux ?'], cartes: [
          { id: 'moulin', ico: 'moulin', va: 'nl', mot: ['Le moulin', 'Des moulins contre l’eau', 'Des moulins pour pomper l’eau'], oui: 'Oui, les Pays-Bas !', non: 'Quel pays pompe son eau ?' },
          { id: 'rocher', ico: 'chateau', va: 'lu', mot: ['Le château sur un rocher', 'Une capitale sur un rocher', 'Une capitale sur un rocher'], oui: 'Oui ! Au Luxembourg, il y a des rochers et des vallées.', non: 'Aux Pays-Bas, c’est tout plat. Où trouver un rocher ?' },
          { id: 'velo', ico: 'velo', va: 'nl', mot: ['Des vélos partout', 'Plus de vélos que d’habitants', 'Plus de vélos que d’habitants'], oui: 'Oui ! Dans un pays plat, on roule partout.', non: 'Pédaler partout, c’est plus facile dans un pays plat.' },
          { id: 'moien', ico: 'bus', va: 'lu', mot: ['Le bus gratuit', 'Bus et trains gratuits', 'Bus et trains gratuits dans tout le pays'], oui: 'Oui ! Depuis 2020, on monte sans billet.', non: 'C’est le plus petit des deux.' },
          { id: 'couronne', ico: 'couronne', va: '2', mot: ['Une couronne', 'Un roi ou un grand-duc', 'Un roi ou un grand-duc'], oui: 'Oui, les deux ! Un roi d’un côté, un grand-duc de l’autre.', non: 'Un roi aux Pays-Bas, et au Luxembourg un grand-duc.' },
          { id: 'ecole', ico: 'ecole', va: 'lu', niv: 1, mot: ['', 'Trois langues à l’école', 'Trois langues à l’école'], oui: 'Oui ! On y apprend en luxembourgeois, en allemand et en français.', non: 'C’est un petit pays entouré de grands voisins.' },
          { id: 'navire', ico: 'navire', va: 'nl', niv: 1, mot: ['', 'Le plus grand port d’Europe', 'Le plus grand port d’Europe'], oui: 'Oui, Rotterdam !', non: 'Pour un port, il faut la mer.' },
          { id: 'piece', ico: 'piece', va: '2', niv: 2, mot: ['', '', 'On paie en euros'], oui: 'Oui, les deux.', non: 'Pense aux pièces de nos voisins d’Europe.' }],
        oui: ['On visite les villes ?', 'Une ville sur un rocher, une ville dans l’eau : allons voir !', 'Une capitale sur un rocher, l’autre presque dans l’eau : allons voir !'], suite: 'Pourquoi une ville sur un rocher ?' }
    ], [
      { type: 'batir', scene: X.rocher.scene, lieux: X.rocher.lieux, outil: X.rocher.outil, piece: 'chateau', nomPiece: 'le château', bon: 1, duree: 2600,
        dit: ['Pose le château là où personne ne peut l’attaquer.', 'Tu es comte, il y a mille ans. Où bâtir ton château pour être à l’abri ?', 'Tu es le comte Sigefroid, vers 963. Où bâtir ton château ?'],
        non: ['Ici, on peut arriver de tous les côtés.', '', 'En bas, tu ne verrais personne arriver.'],
        oui: ['De là-haut, on voit tout ! Et une ville a poussé autour : Luxembourg.', 'De là-haut, on voit tout. La ville de Luxembourg a grandi autour de ce rocher.', 'La ville a grandi autour. Lucilinburhuc, « petit château », est devenu Luxembourg, la ville puis le pays.'], suite: 'À quoi ressemble-t-elle, en vrai ?' },
      PHOTO.lu,
      { type: 'batir', scene: X.digue.scene, lieux: X.digue.lieux, outil: X.digue.outil, piece: 'digue', nomPiece: 'le barrage', bon: 1, duree: 3000,
        dit: ['La mer entre dans la rivière ! Pose le barrage.', 'Aux Pays-Bas, pas de rocher : de l’eau. Où barrer la rivière pour arrêter la mer ?', 'L’Amstel se jette dans la mer, et la mer remonte dedans. Où poser le barrage ?'],
        non: ['Trop loin : la mer serait déjà entrée.', '', 'Là, c’est la pleine mer. L’eau passerait tout autour.'],
        oui: ['Un barrage se dit « dam ». Amstel, dam… Amsterdam !', 'La rivière s’appelle l’Amstel, le barrage « dam ». Amstel, dam… Amsterdam !', 'Un barrage, « dam », sur l’Amstel : Amsterdam. Puis les habitants ont creusé des canaux tout autour.'], suite: 'On va s’y promener ?' },
      PHOTO.nl
    ], [
      { type: 'temps', dit: ['Aujourd’hui, deux pays, deux drapeaux. Remonte le temps !', 'Aujourd’hui : deux pays, deux drapeaux. Tire l’aiguille vers le passé.', 'Aujourd’hui : deux pays, deux souverains. Remonte le temps, et cherche ton indice.'],
        images: [
          { date: 'Aujourd’hui', scene: X.deux({ a: { k: 'nl', n: 'Pays-Bas', f: '#2c4390', echarpe: '#ff9238', cheveux: '#c79a5b', barbe: 0 }, b: { k: 'lu', n: 'Luxembourg', f: '#8a2f3f', echarpe: '#7cc7ea', cheveux: '#5a3520' } }), dit: 'Aujourd’hui.' },
          { date: '1972', niv: 1, scene: X.loi1972, dit: ['', 'Le Luxembourg écrit son bleu ciel dans la loi. Comme ça, on ne se trompe plus !', 'Une loi fixe le bleu ciel du Luxembourg, pour qu’on ne confonde plus.'] },
          { date: '1890', scene: X.deux({ trait: 1, a: { k: 'nl', n: 'Wilhelmine, 10 ans', t: 0.78, f: '#fff', robe: 1, long: 1, cheveux: '#b98545', couronne: 1 }, b: { k: 'lu', n: 'Adolphe, 73 ans', f: '#3a4a5e', barbe: 1, cheveux: '#e9e4da', couronne: 1 } }),
            dit: ['Une reine de dix ans ! Et au Luxembourg, un vieux cousin.', 'Le roi meurt. Sa fille de dix ans devient reine des Pays-Bas ; un cousin devient grand-duc de Luxembourg.', 'Le roi Guillaume III meurt. Sa fille, dix ans, hérite des Pays-Bas. Au Luxembourg, c’est un cousin qui hérite.'],
            quiz: { niv: 1, q: 'Et avant ce jour-là ?', choix: ['Un seul roi pour les deux', 'Un roi pour chacun'], bon: 0, oui: 'Un seul ! Remonte encore, tu vas le voir.', non: 'Ce jour-là, la couronne se partage en deux. Donc avant…' } },
          { date: 'vers 1845', niv: 1, scene: X.lever, dit: ['', 'Le Luxembourg veut son drapeau : rouge, blanc, bleu. Le roi des Pays-Bas est encore son chef !', 'Le Luxembourg choisit trois bandes : rouge, blanc, bleu. Son grand-duc est alors le roi des Pays-Bas.'] },
          { date: '1815', scene: X.unRoi, dit: ['Un seul roi pour les deux pays !', 'Une couronne pour deux : Guillaume est roi des Pays-Bas et grand-duc de Luxembourg.', 'Guillaume Ier est roi des Pays-Bas et grand-duc de Luxembourg. Cela va durer 75 ans.'] },
          { date: 'vers 1650', niv: 1, scene: X.deuxNavires, dit: ['', 'Tiens ! Sur les bateaux des Pays-Bas, l’orange devient rouge.', 'Aux Pays-Bas, la bande du haut passe peu à peu de l’orange au rouge.'] },
          { date: '1572', scene: X.prince, dit: ['Le prince d’Orange ! Son drapeau était orange, blanc, bleu.', 'Voilà d’où vient le drapeau des Pays-Bas : orange, blanc, bleu, pour le prince d’Orange.', 'Le prince Guillaume d’Orange mène la révolte contre l’Espagne. Ses hommes portent l’orange, le blanc et le bleu.'] },
          { date: 'il y a 750 ans', scene: X.lion, dit: ['Un lion rouge, sur des bandes blanches et bleues. C’est au Luxembourg !', 'Et au Luxembourg, bien avant : un lion rouge sur des bandes blanches et bleues.', 'Le blason des comtes de Luxembourg : un lion rouge, des bandes blanches et bleues.'],
            quiz: { niv: 1, q: 'Quelles couleurs vois-tu ?', choix: ['Rouge, blanc, bleu', 'Orange, blanc, bleu'], bon: 0, oui: 'Les trois couleurs du Luxembourg étaient déjà là.', non: 'Regarde le lion.' } }],
        oui: ['Un prince d’un côté, un lion de l’autre !', 'Un prince d’un côté, un lion de l’autre.', 'Un prince d’un côté, un lion de l’autre.'], suite: 'Alors, qui a donné ses couleurs à qui ?' },
      { type: 'ranger', casiers: [{ id: 'nl', k: ['nl'], nom: 'Pays-Bas', f: '#ffe9d2' }, { id: '2', k: ['nl', 'lu'], nom: 'Les deux', f: '#fff6d6' }, { id: 'lu', k: ['lu'], nom: 'Luxembourg', f: '#ddf1fb' }],
        dit: ['À qui est cet indice ?', 'Tes indices ! À quel drapeau vont-ils ?', 'Range tes indices : lequel explique quel drapeau ?'], cartes: [
          { id: 'prince', ico: 'prince', va: 'nl', mot: ['Le prince d’Orange', 'Les couleurs d’un prince', 'Les couleurs du prince d’Orange'], oui: 'Oui, les Pays-Bas. Et l’orange est devenu rouge.', non: 'Le prince d’Orange, c’est l’histoire de l’autre drapeau.' },
          { id: 'lion', ico: 'ecu', va: 'lu', mot: ['Le lion rouge', 'Le lion rouge du blason', 'Le lion rouge du blason'], oui: 'Oui, le lion du Luxembourg.', non: 'Ce lion rouge est celui des comtes de Luxembourg.' },
          { id: 'roi', ico: 'couronne', va: '2', mot: ['Le même roi', 'Le même roi, longtemps', 'Le même roi, de 1815 à 1890'], oui: 'Oui, les deux !', non: 'Ce roi-là avait une couronne pour deux pays.' }],
        oui: function (o) { var p = ['Tu avais dit « un hasard » : pas tout à fait ! ', 'Tu avais dit « la même famille » : bien vu, un même roi ! ', 'Tu avais dit « une copie » : peut-être un peu. '][o.paris] || ''; return p + ['Deux histoires, et un même roi.', 'Deux histoires, puis un même roi. Copie ou pas ? Personne n’en a la preuve.', 'Deux histoires différentes, puis un même roi quand le Luxembourg fixe son drapeau. L’a-t-il imité ? Les historiens n’ont pas de preuve.'][o.niv]; }, suite: 'Ce prince et ce pays ont leur chanson. On l’écoute ?' }
    ], [
      { type: 'hymne', k: 'nl', titre: 'Het Wilhelmus', son: 'nl.mp3', onde: ONDES.nl, dit: ['La chanson des Pays-Bas ! Touche le rond jaune.', 'L’hymne des Pays-Bas : on le chante avant les matchs. Touche le rond jaune.', 'Le Wilhelmus, l’hymne des Pays-Bas. Ses paroles ont plus de quatre cents ans. Touche le rond jaune.'],
        question: 'De qui parle cette chanson ?', choix: [{ mot: 'D’une rivière', ico: 'riviere', non: 'Non. Pense à l’homme à l’écharpe, sur le quai.' }, { mot: 'D’un prince', ico: 'prince' }, { mot: 'D’une tulipe', ico: 'tulipe', non: 'Non. Pense à l’homme sur le quai.' }], bon: 1,
        oui: ['Oui ! C’est Guillaume, le prince d’Orange.', 'Oui, Guillaume d’Orange ! Dans la chanson, c’est lui qui parle.', 'Oui : Guillaume d’Orange y parle lui-même, à son peuple.'], suite: ['Et la chanson du Luxembourg ?', 'Son nom est caché dedans. Où ?', 'Son nom est caché dedans. Où ?'] },
      { type: 'lettres', min: 1, mot: 'WILLEMVANNASSOV', blancs: [6, 9], dit: ['', 'La chanson a quinze strophes. Touche la première lettre de chacune.', 'Quinze strophes. Découvre la première lettre de chacune.'], oui: ['', 'Willem van Nassov : Guillaume de Nassau, son nom entier !', 'Willem van Nassov, Guillaume de Nassau. On a caché son nom au début des strophes.'], suite: 'Et la chanson du Luxembourg ?' },
      { type: 'hymne', k: 'lu', titre: 'Ons Heemecht', son: 'lu.mp3', onde: ONDES.lu, dit: ['Et celle du Luxembourg ! Touche le rond jaune.', '« Ons Heemecht » veut dire « Notre patrie ». Touche le rond jaune.', '« Ons Heemecht », « Notre patrie », chantée depuis 1864. Touche le rond jaune.'],
        question: 'Que raconte le début ?', choix: [{ mot: 'Des rivières', ico: 'riviere' }, { mot: 'Une bataille', ico: 'epees', non: 'Non, c’est une chanson paisible.' }, { mot: 'Un navire', ico: 'navireVieux', non: 'Le Luxembourg n’a pas la mer. Mais il a…' }], bon: 0,
        oui: ['Oui ! Des rivières et des prés.', 'Oui : l’Alzette et la Sûre, qui coulent dans les prés.', 'Oui : l’Alzette et la Sûre. Un prince d’un côté, un paysage de l’autre : deux pays, deux façons de se raconter.'], suite: 'D’autres drapeaux ont ces trois couleurs ?' }
    ], [
      { type: 'famille', max: 0, montre: ['nl', 'fr', 'id', 'lu', 'gb', 'no'], intrus: 'id', noms: V.pays, zoom: [-26, 71.5, 48, 35], dit: 'Rouge, blanc, bleu ! Un drapeau n’a pas les trois. Touche-le.', non: 'Lui, il a les trois couleurs.', oui: 'Oui, l’Indonésie ! Rouge et blanc, sans bleu.', suite: 'Il a un jumeau, lui aussi !' },
      { type: 'famille', min: 1, montre: ['nl', 'fr', 'cz', 'ru', 'id', 'lu', 'is', 'gb', 'no', 'sk', 'si', 'au'], intrus: 'id', noms: V.pays, zoom: [-28, 78, 180, -48], dit: ['', 'Rouge, blanc, bleu : ils sont nombreux ! Mais un intrus s’est glissé là. Touche-le.', 'Rouge, blanc, bleu : une grande bande, et un intrus. Touche-le.'],
        dits: { fr: 'La France a bien les trois. Les siennes datent de la Révolution.', no: 'La Norvège a les trois, en croix.', au: 'L’Australie a les trois, avec des étoiles.' }, non: 'Lui, il a bien les trois couleurs.',
        oui: ['', 'L’Indonésie : rouge et blanc, sans bleu. Les autres ont les mêmes couleurs, mais chacun son histoire.', 'L’Indonésie, rouge et blanc. Les autres ont les mêmes couleurs, mais chacun son histoire. Et en 1945, on a changé un drapeau néerlandais en drapeau indonésien. Comment ?'], suite: 'L’Indonésie a un jumeau, elle aussi !' }
    ]
  ] });
  R.Voyages = V; if (node && typeof module !== 'undefined') module.exports = V;
})(typeof window !== 'undefined' ? window : globalThis);
