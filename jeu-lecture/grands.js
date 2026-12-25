// La fabrique des syllabes, pour les plus grands (9 à 12 ans) : comprendre ce qu'on lit. Dix ateliers de lecture fine, et un grand mélange.
// Ajouté à donnees.js ; lu par le jeu et par verifier.js. Dans un texte, *…* met des mots en couleur.
(function (racine) {
  'use strict';
  var noeud = typeof module !== 'undefined' && module.exports, L = noeud ? require('./donnees.js') : racine.Lecture, melange = L.melange;

  /* De qui parle-t-on ? [texte, question, réponse, autres réponses, l'explication] */
  var REPRISES = [
    ['Léa prête son vélo à Hugo. *Il* le rend tout propre.', 'Qui rend le vélo ?', 'Hugo', ['Léa', 'le vélo'], '« Il » est masculin, et c’est Hugo qui a emprunté le vélo.'],
    ['La chatte guette la souris. Dès qu’*elle* sort du trou, la chatte bondit.', 'Qui sort du trou ?', 'la souris', ['la chatte', 'le chien'], 'La chatte bondit sur « elle » : « elle », c’est donc la souris.'],
    ['Papa a réparé la lampe de Nina. *Elle* éclaire de nouveau.', 'Que désigne « elle » ?', 'la lampe', ['Nina', 'Papa'], 'C’est une lampe qui éclaire, pas une personne.'],
    ['Les pompiers rassurent les habitants. *Ils* leur donnent des couvertures.', 'Qui donne les couvertures ?', 'les pompiers', ['les habitants', 'les voisins'], 'Ce sont les pompiers qui aident : « ils », ce sont eux. « Leur », ce sont les habitants.'],
    ['Tom cherche ses clefs et son bonnet. Il *le* trouve sous le lit.', 'Que trouve Tom ?', 'son bonnet', ['ses clefs', 'son lit'], '« Le » est masculin singulier. Pour les clefs, on dirait « les ».'],
    ['Zoé montre ses dessins à ses cousines. Elles *les* trouvent très beaux.', 'Que désigne « les » ?', 'les dessins', ['les cousines', 'les amis de Zoé'], '« Beaux » est masculin pluriel : ce sont les dessins.'],
    ['Le loup demande au renard de partir. *Ce dernier* refuse.', 'Qui refuse ?', 'le renard', ['le loup', 'le chasseur'], '« Ce dernier » désigne le dernier nommé : le renard.'],
    ['Un vieux marin vit sur l’île. Chaque soir, *l’homme* allume le phare.', 'Qui allume le phare ?', 'le vieux marin', ['un voisin', 'un pêcheur perdu'], '« L’homme » reprend « un vieux marin » avec d’autres mots.'],
    ['Maman gronde Zoé : *elle* a encore dessiné sur le mur.', 'Qui a dessiné sur le mur ?', 'Zoé', ['maman', 'une voisine'], 'On gronde celle qui a fait la bêtise : « elle », c’est donc Zoé.'],
    ['Le roi et la reine ont une fille. *Celle-ci* adore grimper aux arbres.', 'Qui grimpe aux arbres ?', 'la fille', ['la reine', 'le roi'], '« Celle-ci » désigne la personne qu’on vient de nommer : la fille.']
  ];
  /* Lire entre les lignes : [texte, question, réponse, autres, explication (elle cite l'indice)] */
  var INDICES = [
    ['Le sable brûle nos pieds. Vite, courons jusqu’aux vagues !', 'Où sont-ils ?', 'à la plage', ['dans le désert', 'à la piscine'], 'Du sable et des « vagues » : c’est la plage. Dans le désert, il n’y a pas de vagues.'],
    ['Chut ! Les lecteurs lèvent les yeux. Inès repose vite le livre sur l’étagère.', 'Où est Inès ?', 'à la bibliothèque', ['au cinéma', 'à la gare'], 'Des « lecteurs », des livres sur une « étagère », du silence : c’est la bibliothèque.'],
    ['Le docteur regarde la radio : « Six semaines de plâtre, jeune homme. »', 'Que s’est-il passé ?', 'Il s’est cassé un os.', ['Il a un rhume.', 'Il a perdu une dent.'], 'Le « plâtre » sert à tenir un os cassé.'],
    ['Noé souffle ses neuf bougies, puis il déchire les papiers cadeaux.', 'Que fête-t-on ?', 'son anniversaire', ['Noël', 'la rentrée'], 'Il y a des cadeaux, mais surtout « ses neuf bougies » : Noé a neuf ans.'],
    ['Les rideaux sont tirés. Dehors, une chouette hulule sous la lune.', 'À quel moment est-on ?', 'la nuit', ['le midi', 'le matin'], 'La « chouette » et la « lune » : c’est la nuit.'],
    ['Le moteur tousse, puis s’arrête. Papa regarde la jauge et soupire : zéro !', 'Quel est le problème ?', 'Il n’y a plus d’essence.', ['Un pneu est crevé.', 'Papa a perdu sa clef.'], 'La « jauge » montre ce qui reste dans le réservoir : « zéro », il est vide.'],
    ['Lina ne quitte pas le téléphone des yeux. Toujours pas de sonnerie !', 'Que fait Lina ?', 'Elle attend un appel.', ['Elle joue à un jeu.', 'Elle prend une photo.'], '« Toujours pas de sonnerie » : elle espère qu’on l’appelle.'],
    ['Samir ouvre son parapluie et saute par-dessus les flaques.', 'Quel temps fait-il ?', 'Il pleut.', ['Il neige.', 'Il fait très chaud.'], 'Un « parapluie » ouvert et des « flaques » : il pleut.'],
    ['« Dernier appel pour le vol 312, porte B. » Maya se met à courir.', 'Où est Maya ?', 'à l’aéroport', ['à la gare', 'à l’école'], 'Un « vol », c’est un voyage en avion : elle est à l’aéroport.'],
    ['Le maître-nageur siffle. Adam remet son bonnet et ses lunettes.', 'Où est Adam ?', 'à la piscine', ['à la montagne', 'au gymnase'], 'Bonnet et lunettes, on pense à la neige. Mais le « maître-nageur » surveille les bains : c’est la piscine.']
  ];
  /* Le mot inconnu : la phrase l'explique */
  var INCONNUS = [
    ['Ce chêne est si *robuste* que la tempête ne l’a pas fait bouger.', 'très solide', ['tout petit', 'très malade'], 'La tempête ne le fait pas bouger : il est solide.'],
    ['Le chien perdu était *famélique* : on voyait ses côtes.', 'très maigre', ['très joyeux', 'très gros'], 'Si on voit ses côtes, c’est qu’il est très maigre.'],
    ['La soupe est *fade* : personne n’a mis de sel ni d’herbes.', 'sans goût', ['trop chaude', 'trop salée'], 'Sans sel ni herbes, elle n’a pas de goût.'],
    ['Mon oncle est *taciturne* : il passe des heures sans dire un mot.', 'qui parle peu', ['qui court vite', 'qui ment souvent'], 'Des heures « sans dire un mot » : il parle peu.'],
    ['Le sentier *sinueux* tourne à droite, à gauche, puis encore à droite.', 'plein de virages', ['tout droit', 'couvert de neige'], 'Il tourne sans arrêt : il est plein de virages.'],
    ['L’eau est si *limpide* qu’on voit les cailloux au fond.', 'très claire', ['très froide', 'très sale'], 'On voit le fond : l’eau est claire, transparente.'],
    ['Elle a *dissimulé* le cadeau derrière un coussin, pour garder la surprise.', 'caché', ['ouvert', 'acheté'], '« Derrière un coussin », « la surprise » : elle l’a caché.'],
    ['Le sifflet lança un son *strident* : tout le monde se boucha les oreilles.', 'aigu et fort', ['doux et grave', 'presque muet'], 'On se bouche les oreilles quand un son est aigu et trop fort.'],
    ['Ce skieur *téméraire* descend sans casque, sans penser au danger.', 'qui prend trop de risques', ['qui a peur de tout', 'qui dort beaucoup'], '« Sans penser au danger » : il prend trop de risques.'],
    ['Malgré ses quatre-vingts ans, papi marche d’un pas *alerte*.', 'vif et rapide', ['lent et lourd', 'très bruyant'], '« Malgré ses quatre-vingts ans » annonce une surprise : son pas est vif.']
  ];
  /* Dans quel ordre ? [phrase, ce qui vient en premier (ou = pour en même temps), l'autre action, explication] */
  var MEME = 'tout en même temps';
  var ORDRES = [
    ['Avant de partir, Léo a fermé la fenêtre.', 'fermer la fenêtre', 'partir', '« Avant de partir » : le départ vient après. Il a d’abord fermé la fenêtre.'],
    ['Après avoir dîné, nous avons joué aux cartes.', 'dîner', 'jouer aux cartes', '« Après avoir dîné » : le dîner est déjà fini quand le jeu commence.'],
    ['Nina lit pendant que la pluie tombe.', '=', 'lire|la pluie', '« Pendant que » : les deux choses se passent en même temps.'],
    ['Le train était déjà parti quand Paul est arrivé sur le quai.', 'le départ du train', 'l’arrivée de Paul', '« Déjà » : le train est parti le premier. Paul l’a manqué !'],
    ['Dès que le rideau s’est levé, la salle s’est tue.', 'le lever du rideau', 'le silence de la salle', '« Dès que » : le rideau se lève, et le silence suit aussitôt.'],
    ['Zoé range ses crayons une fois son dessin terminé.', 'finir le dessin', 'ranger les crayons', '« Une fois son dessin terminé » : elle finit d’abord le dessin.'],
    ['Le cuisinier goûte la sauce avant d’ajouter du sel.', 'goûter la sauce', 'ajouter du sel', '« Avant d’ajouter du sel » : il goûte d’abord.'],
    ['Maman chante en conduisant.', '=', 'chanter|conduire', '« En conduisant » : elle chante et elle conduit en même temps.'],
    ['Nous avons mangé les crêpes que papi avait préparées.', 'préparer les crêpes', 'manger les crêpes', '« Avait préparées » : c’était fait avant le repas.'],
    ['Tandis que Tom met la table, Lou coupe le pain.', '=', 'mettre la table|couper le pain', '« Tandis que » : chacun fait sa part en même temps.'],
    ['Le chien a aboyé jusqu’à l’ouverture de la porte.', 'les aboiements', 'l’ouverture de la porte', '« Jusqu’à » : les aboiements commencent d’abord, et la porte les arrête.']
  ];
  /* Les mots qui relient : [début, mot, fin, autres mots, explication] */
  var LIENS = [
    ['Il pleuvait très fort.', 'Pourtant', ', nous avons joué dehors.', ['Donc', 'Par exemple'], '« Pourtant » annonce une surprise : avec la pluie, on attendait le contraire.'],
    ['Le lac est gelé,', 'donc', 'on peut patiner.', ['pourtant', 'par exemple'], '« Donc » annonce la conséquence : grâce à la glace, on patine.'],
    ['Léa met ses gants', 'parce que', 'la neige lui gèle les doigts.', ['pourtant', 'par exemple'], '« Parce que » donne la cause : voilà pourquoi elle met ses gants.'],
    ['Nous partons très tôt', 'pour', 'arriver avant midi.', ['malgré', 'pourtant'], '« Pour » donne le but : ce que l’on veut réussir.'],
    ['', 'Malgré', 'sa fatigue, la coureuse a gagné la course.', ['Grâce à', 'À cause de'], '« Malgré » : la fatigue aurait dû l’empêcher de gagner.'],
    ['J’aime beaucoup de fruits,', 'par exemple', 'les cerises et les pêches.', ['pourtant', 'donc'], '« Par exemple » : les cerises et les pêches sont deux de ces fruits.'],
    ['', 'Grâce à', 'son casque, Hugo n’a pas été blessé.', ['Malgré', 'Au lieu de'], '« Grâce à » donne une cause heureuse : le casque l’a protégé.'],
    ['', 'À cause du', 'brouillard, l’avion n’a pas pu décoller.', ['Grâce au', 'Au lieu du'], '« À cause de » donne une cause fâcheuse : le brouillard empêche le départ.'],
    ['D’abord, casse les œufs.', 'Ensuite', ', bats-les avec le sucre.', ['Pourtant', 'Au contraire'], '« D’abord… ensuite » : ce sont les étapes, dans l’ordre.'],
    ['Ce chien n’est pas gros.', 'Au contraire', ', il est minuscule !', ['C’est pourquoi', 'Ensuite'], '« Au contraire » : gros et minuscule sont opposés.'],
    ['Le musée est fermé le lundi.', 'C’est pourquoi', 'nous irons mardi.', ['Pourtant', 'Par exemple'], '« C’est pourquoi » annonce la conséquence : on choisit un autre jour.']
  ];
  /* Le bon titre : l'idée de tout le texte, pas un détail */
  var TITRES = [
    ['Les abeilles volent de fleur en fleur. Elles y prennent du nectar. À la ruche, elles en font du miel.', 'Comment naît le miel', ['La couleur des fleurs', 'Une ruche en bois'], 'Chaque phrase raconte une étape du miel.'],
    ['Le dromadaire peut rester des jours sans boire. Sa bosse garde de la graisse. Ses larges pieds marchent sur le sable.', 'Un animal fait pour le désert', ['Les pieds du dromadaire', 'Que boire au désert ?'], 'Les pieds ne sont qu’un détail : tout le texte dit comment il vit au désert.'],
    ['La Lune n’a pas de lumière à elle. Elle renvoie celle du Soleil. Voilà pourquoi on la voit briller.', 'Pourquoi la Lune brille', ['Voyage vers le Soleil', 'Les animaux de la nuit'], 'Tout le texte explique d’où vient cette lumière.'],
    ['Se brosser les dents, dormir assez, manger des légumes : ces petits gestes protègent notre corps.', 'Prendre soin de soi', ['La brosse à dents', 'Cuisiner des légumes'], 'Les dents et les légumes sont des exemples. L’idée, c’est de protéger son corps.'],
    ['Le vent pousse les ailes du moulin. Les ailes font tourner une meule. La meule écrase le blé en farine.', 'Comment marche un moulin', ['Le vent en hiver', 'Une journée de meunier'], 'Chaque phrase montre une partie du moulin qui travaille.'],
    ['En automne, les hirondelles partent en Afrique. Elles y trouvent des insectes. Au printemps, elles reviennent.', 'Le voyage des hirondelles', ['Les insectes d’Afrique', 'Le printemps en ville'], 'Partir, puis revenir : tout le texte suit leur voyage.'],
    ['Pour faire du papier, on coupe des arbres. En triant le vieux papier, on en fabrique du neuf.', 'Pourquoi trier le papier', ['Les arbres de la forêt', 'Écrire une lettre'], 'Le texte montre à quoi sert le tri : on coupe moins d’arbres.'],
    ['Le sol tremble. Une fumée noire monte du sommet. Bientôt, la lave coule sur les pentes.', 'Un volcan se réveille', ['Un village tranquille', 'Une promenade en montagne'], 'Sol qui tremble, fumée, lave : c’est un volcan qui se réveille.'],
    ['Autrefois, on copiait les livres à la main. Un seul demandait des mois. Ils étaient donc rares et chers.', 'Les livres d’avant l’imprimerie', ['Acheter un livre', 'Apprendre à écrire'], 'Tout le texte parle des livres copiés à la main, avant l’imprimerie.']
  ];
  /* Qui raconte ? */
  var NARRATEURS = [
    ['Je ronronne sur le canapé. Quand elle remplit ma gamelle, j’accours.', 'un chat', ['une petite fille', 'un chien'], '« Je ronronne », « ma gamelle » : c’est un chat qui parle.'],
    ['Quand la cloche sonne, je dis à mes élèves de ranger leurs cahiers.', 'une maîtresse', ['une élève', 'une maman'], '« Mes élèves » : c’est la maîtresse qui raconte.'],
    ['Chaque matin, on me remplit de cahiers et on me porte sur le dos.', 'un cartable', ['une bibliothèque', 'un écolier'], 'On le porte « sur le dos », plein de cahiers : c’est le cartable qui parle.'],
    ['Je tourne ma lumière toute la nuit pour guider les bateaux.', 'un phare', ['un marin', 'un poisson'], '« Ma lumière » guide les bateaux : c’est le phare qui parle.'],
    ['Mon petit-fils m’apprend à me servir d’un ordinateur.', 'une grand-mère', ['un enfant', 'un ordinateur'], '« Mon petit-fils » : seule une grand-mère ou un grand-père peut dire cela.'],
    ['J’ai six pattes. Je porte des miettes plus lourdes que moi.', 'une fourmi', ['une araignée', 'un oiseau'], 'La fourmi a six pattes. L’araignée en a huit, l’oiseau deux.'],
    ['Je suis en scène, sous les projecteurs, et j’ai oublié mon texte !', 'un comédien', ['un spectateur', 'un vendeur de billets'], '« En scène », « mon texte » : c’est le comédien.'],
    ['En automne, mes feuilles tombent et les oiseaux quittent mes branches.', 'un arbre', ['un oiseau', 'un livre'], '« Mes feuilles » et « mes branches » : c’est l’arbre qui parle.'],
    ['« Ouvrez grand la bouche, dis-je. Cette carie est minuscule. »', 'un dentiste', ['son patient', 'un boulanger'], '« Dis-je » montre qui parle : celui qui soigne la carie, le dentiste.'],
    ['J’ai sonné trois fois. Personne ! Je rapporterai le colis demain.', 'un facteur', ['un voisin fâché', 'un habitant de la maison'], '« Je rapporterai le colis » : c’est le facteur.']
  ];
  /* Fait ou opinion ? [ce qu'on cherche, la bonne phrase, les deux autres, explication] */
  var AVIS = [
    ['opinion', 'Le chocolat est délicieux.', ['Le chocolat contient du cacao.', 'Le chocolat fond à la chaleur.'], '« Délicieux » est un goût : tout le monde n’est pas d’accord.'],
    ['opinion', 'Paris est la plus belle ville.', ['Paris est en France.', 'La Seine traverse Paris.'], '« La plus belle » : chacun peut avoir un autre avis.'],
    ['opinion', 'Ce film est ennuyeux.', ['Ce film dure deux heures.', 'Ce film est sorti en mai.'], '« Ennuyeux » : c’est ce que pense quelqu’un. La durée et la date se vérifient.'],
    ['opinion', 'Le chat est plus gentil que le chien.', ['Le chat est un mammifère.', 'Le chat a des griffes.'], '« Plus gentil » ne se mesure pas : c’est un avis.'],
    ['opinion', 'L’hiver est trop long.', ['L’hiver commence en décembre.', 'Il gèle parfois en hiver.'], '« Trop long » : c’est ce que ressent celui qui parle.'],
    ['fait', 'La Terre tourne autour du Soleil.', ['La Lune est magnifique.', 'Le ciel est plus joli la nuit.'], 'On peut le vérifier. « Magnifique » et « plus joli » sont des avis.'],
    ['fait', 'Un triangle a trois côtés.', ['La géométrie est amusante.', 'Les calculs sont trop difficiles.'], 'On peut compter les côtés. « Amusante » et « trop difficiles » sont des avis.'],
    ['fait', 'Une équipe de football a onze joueurs.', ['Le football est le meilleur sport.', 'Ce match était superbe.'], 'On peut compter les joueurs. « Le meilleur » et « superbe » sont des avis.'],
    ['fait', 'Victor Hugo a écrit ce roman.', ['Ce roman est trop triste.', 'Ce héros est vraiment courageux.'], 'Le nom de l’auteur se vérifie. Les deux autres phrases jugent.'],
    ['fait', 'La baleine respire de l’air.', ['La baleine est fascinante.', 'Le dauphin est plus drôle qu’elle.'], 'Les savants l’ont vérifié. « Fascinante » et « plus drôle » sont des avis.']
  ];
  /* Quel genre de texte ? */
  var GENRES = [
    ['Mélangez la farine et les œufs, puis versez le lait peu à peu.', 'une recette', ['un conte', 'une lettre'], 'Des aliments et des étapes à suivre : c’est une recette.'],
    ['Il était une fois une princesse qui vivait en haut d’une tour.', 'un conte', ['un article de journal', 'une recette'], '« Il était une fois » ouvre les contes.'],
    ['Chère mamie, merci pour ton colis. Je t’embrasse très fort. Lucas', 'une lettre', ['un poème', 'une règle du jeu'], '« Chère mamie », puis une signature : c’est une lettre.'],
    ['Chacun lance le dé à son tour. Le premier arrivé gagne la partie.', 'une règle du jeu', ['un conte', 'une publicité'], 'Le dé, le tour, le gagnant : on explique comment jouer.'],
    ['Hier, vers midi, un incendie a détruit une grange. Il n’y a aucun blessé.', 'un article de journal', ['un conte', 'un mode d’emploi'], 'Quand, quoi, où : le journal informe sur un fait récent.'],
    ['Le vent fredonne, la feuille frissonne, voici l’automne.', 'un poème', ['un article de journal', 'une recette'], 'Les mots riment et chantent : c’est un poème.'],
    ['Volcan, nom masculin : montagne qui peut rejeter de la lave.', 'un article de dictionnaire', ['un poème', 'une lettre'], 'Un mot, sa nature, sa définition : c’est un dictionnaire.'],
    ['Goûtez Croquil, le biscuit qui croustille ! Deux paquets pour le prix d’un !', 'une publicité', ['une recette', 'un conte'], 'On veut nous faire acheter quelque chose : c’est une publicité.'],
    ['LE ROI, en colère : Sortez ! LE VALET, tremblant : Oui, Majesté.', 'une pièce de théâtre', ['un mode d’emploi', 'un poème'], 'Le nom de chaque personnage est écrit devant ce qu’il dit : c’est du théâtre.'],
    ['Appuyez sur le bouton rouge. Attendez le signal, puis ouvrez le couvercle.', 'un mode d’emploi', ['un conte', 'une publicité'], 'On explique comment se servir d’un appareil : c’est un mode d’emploi.']
  ];
  /* Les images de l'écrivain */
  var C = 'une comparaison', M = 'une métaphore', P = 'une personnification', TROIS = [C, M, P];
  var IMAGES9 = [
    ['La mer est lisse comme un miroir.', C, 'comme'], ['Il file tel un lièvre.', C, 'tel'], ['Ses cheveux, pareils à des fils d’or, brillent au soleil.', C, 'pareils à'], ['Le bébé dort comme une marmotte.', C, 'comme'],
    ['Sa chambre est une jungle.', M, 'la chambre en désordre et une jungle'], ['Les étoiles sont des diamants posés sur la nuit.', M, 'les étoiles et des diamants'], ['Ses yeux sont deux perles noires.', M, 'les yeux et des perles'], ['Cette salle de classe est une fourmilière.', M, 'la classe agitée et une fourmilière'],
    ['Le vent chuchote à mon oreille.', P, 'Le vent « chuchote »'], ['Le soleil joue à cache-cache avec les nuages.', P, 'Le soleil « joue à cache-cache »'], ['La vieille porte se plaint quand on l’ouvre.', P, 'La porte « se plaint »'], ['La lune sourit aux voyageurs perdus.', P, 'La lune « sourit »']
  ];

  function piece(prefixe, i, question, montre, bon, faux, pourquoi, h, extra) {
    var x = { id: prefixe + '-' + i, k: 'choix', court: question, dit: question, montre: montre, options: melange([{ k: 'mot', v: bon, ok: true }].concat(faux.map(function (f) { return { k: 'mot', v: f, ok: false }; })), h),
      aide: function () { return pourquoi; }, fin: { texte: bon, note: pourquoi, dit: pourquoi } };
    if (extra) Object.keys(extra).forEach(function (k) { x[k] = extra[k]; });
    return x;
  }
  var R = {
    reprise: function (h) { return REPRISES.map(function (d, i) { return piece('reprise', i, d[1], { recit: d[0] }, d[2], d[3], d[4], h); }); },
    indice: function (h) { return INDICES.map(function (d, i) { return piece('indice', i, d[1], { recit: d[0] }, d[2], d[3], d[4], h); }); },
    inconnu: function (h) { return INCONNUS.map(function (d, i) { return piece('inconnu', i, 'Que veut dire « ' + /\*(.+)\*/.exec(d[0])[1] + ' » ?', { recit: d[0] }, d[1], d[2], d[3], h); }); },
    temps: function (h) { return ORDRES.map(function (d, i) { var egal = d[1] === '=', a = d[2].split('|'); return piece('temps', i, 'Qu’est-ce qui se passe en premier ?', { recit: d[0] }, egal ? MEME : d[1], egal ? a : [d[2], MEME], d[3], h, { groupe: egal ? 'meme' : 'ordre' + i % 2 }); }); },
    lien: function (h) { return LIENS.map(function (d, i) { return piece('lien', i, 'Quel mot relie ces deux idées ?', { recit: d[0] + (d[0] ? ' ' : '') + '_' + (/^,/.test(d[2]) ? '' : ' ') + d[2] }, d[1], d[3], d[4], h); }); },
    titre: function (h) { return TITRES.map(function (d, i) { return piece('titre', i, 'Quel est le meilleur titre ?', { recit: d[0] }, d[1], d[2], d[3], h); }); },
    raconte: function (h) { return NARRATEURS.map(function (d, i) { return piece('raconte', i, 'Qui raconte ?', { recit: d[0] }, d[1], d[2], d[3], h); }); },
    genre: function (h) { return GENRES.map(function (d, i) { return piece('genre', i, 'D’où vient ce texte ?', { recit: d[0] }, d[1], d[2], d[3], h); }); },
    avis: function (h) { return AVIS.map(function (d, i) { return piece('avis', i, d[0] === 'fait' ? 'Quelle phrase dit un fait, que l’on peut vérifier ?' : 'Quelle phrase donne une opinion ?', { pancarte: d[0] === 'fait' ? 'Cherche le fait' : 'Cherche l’opinion' }, d[1], d[2], d[3], h, { groupe: d[0], cherche: d[0] }); }); },
    image: function (h) {
      return IMAGES9.map(function (d, i) {
        var q = d[1] === C ? '« ' + d[2] + ' » est l’outil qui rapproche deux choses : c’est une comparaison.' : d[1] === M ? 'Pour l’auteur, ' + d[2] + ' ne font qu’un. Il n’y a pas le mot « comme » : c’est une métaphore.' : d[2] + ', comme une personne : c’est une personnification.';
        return piece('image', i, 'Quelle image l’auteur a-t-il créée ?', { recit: d[0] }, d[1], TROIS.filter(function (x) { return x !== d[1]; }), q, h, { groupe: d[1] });
      });
    }
  };
  L.ETAPES[9] = [
    { titre: 'De qui parle-t-on ?', signe: 'il → ?', but: 6, lecon: 'Pour ne pas répéter un nom, on écrit « il », « elle », « le », « celle-ci »… Un bon lecteur sait toujours de qui on parle.', retiens: 'Un pronom reprend un nom déjà écrit. Le masculin, le féminin et le sens de la phrase aident à le retrouver.', reserve: R.reprise },
    { titre: 'Lire entre les lignes', signe: '…?', but: 6, lecon: 'Un texte ne dit pas tout. Cherche les indices, comme un détective, et devine ce qui n’est pas écrit.', retiens: 'Un seul indice peut tromper : on en rassemble plusieurs avant de conclure.', reserve: R.indice },
    { titre: 'Le mot inconnu', signe: 'mot ?', but: 6, lecon: 'Un mot difficile ? Pas de panique : le reste de la phrase aide souvent à deviner ce qu’il veut dire.', retiens: 'Devant un mot inconnu, on lit toute la phrase : elle l’explique souvent.', reserve: R.inconnu },
    { titre: 'Qui raconte ?', signe: '« je »', but: 6, lecon: 'Quand un texte dit « je », qui parle ? Un enfant, un animal, un objet ? Les détails le trahissent.', retiens: 'Celui qui raconte s’appelle le narrateur. « Je », ce n’est pas toujours l’auteur !', reserve: R.raconte },
    { titre: 'Quel texte est-ce ?', signe: '¶', but: 6, lecon: 'On ne lit pas une recette comme un conte. Regarde comment le texte est écrit, et à quoi il sert.', retiens: 'Raconter, informer, expliquer, faire acheter, faire rêver : chaque texte a un but.', reserve: R.genre },
    { titre: 'Dans quel ordre ?', signe: '1 → 2', but: 6, lecon: 'Une phrase ne raconte pas toujours les choses dans l’ordre. Cherche les petits mots du temps : avant, après, dès que, pendant que.', retiens: '« Avant de », « après avoir », « dès que », « pendant que » : ces mots donnent l’ordre des événements.', reserve: R.temps },
    { titre: 'Les mots qui relient', signe: 'donc', but: 6, lecon: '« Donc », « pourtant », « parce que » : ces petits mots disent comment deux idées vont ensemble.', retiens: '« Parce que » donne la cause, « donc » la conséquence, « pourtant » une surprise.', reserve: R.lien },
    { titre: 'Le bon titre', signe: 'Aa', but: 6, lecon: 'Un bon titre dit l’idée de tout le texte, pas seulement un détail. Lis jusqu’au bout avant de choisir.', retiens: 'L’idée principale, c’est ce dont parlent toutes les phrases ensemble.', reserve: R.titre },
    { titre: 'Fait ou opinion ?', signe: 'vrai ?', but: 6, lecon: 'Un fait peut se vérifier. Une opinion dit ce que quelqu’un pense ou ressent. Apprends à ne pas les confondre.', retiens: 'Un fait se vérifie, une opinion se discute. Les mots « beau », « trop », « le meilleur » trahissent une opinion.', reserve: R.avis },
    { titre: 'Les images de l’écrivain', signe: 'comme', but: 6, lecon: 'La comparaison utilise un outil : « comme », « tel », « pareil à ». La métaphore s’en passe. La personnification fait agir une chose comme une personne.', retiens: 'Avec « comme », c’est une comparaison. Sans outil, une métaphore. Une chose qui agit comme quelqu’un, une personnification.', reserve: R.image },
    { titre: 'Le grand atelier', signe: '★', but: 8, lecon: 'Tu sais lire entre les lignes. On mélange tout !', retiens: 'Comprendre, c’est chercher des indices, relier les idées et se demander qui parle.', reserve: function (h) { var out = []; Object.keys(R).forEach(function (k) { out = out.concat(melange(R[k](h), h).slice(0, 2)); }); return out.map(function (x) { delete x.groupe; return x; }); } }
  ];
  L.ETAPES[9].forEach(function (e, i) { e.memo = i; });
  // l'âge où chaque machine est de saison
  L.AGES = { 4: [4, 4, 4.3, 4.6, 4.8, 5, 5.2, 5.5, 5.6, 5.7, 5.8, 5.9], 7: [6.2, 6.4, 6.6, 6.9, 7, 7.2, 7.4, 7.6, 7.8, 8, 8.2, 8.5], 9: [9, 9, 9.4, 9.7, 10, 10.2, 10.4, 10.7, 11, 11.4, 11.8] };
})(typeof window !== 'undefined' ? window : globalThis);
