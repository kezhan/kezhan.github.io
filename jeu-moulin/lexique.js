// Le lexique du moulin à mots : tous les mots que le jeu peut afficher (mots illustrés, réponses, pièges, phrases, devinettes).
// Chaque mot a été relu et confronté à un dictionnaire. verifier.js refuse tout mot affiché qui n’est pas dans cette liste :
// on ne montre jamais une orthographe inventée à un enfant qui apprend à lire. Pour ajouter un mot au jeu, l’ajouter ici aussi.
// (d, j, l, qu : les mots élidés devant une apostrophe.)
'use strict';
module.exports = [
  'a', 'à', 'achète', 'acteur', 'action', 'actrice', 'adore', 'ai', 'ailes', 'allonger', 'âme', 'amerrir', 'ami', 'amie', 'amis', 'ananas', 'âne', 'animal', 'animaux',
  'animés', 'anneaux', 'anniversaire', 'appareil', 'araignée', 'arbre', 'armoire', 'arrose', 'aspirateur', 'assiette', 'au', 'aux', 'avale', 'avec', 'avion', 'bac',
  'baigner', 'bain', 'bal', 'balai', 'balcon', 'baleine', 'ballon', 'bals', 'banane', 'bancal', 'bateau', 'bateaux', 'baux', 'bébé', 'belle', 'berceau', 'bergère',
  'bête', 'bibliothèque', 'biche', 'bijou', 'bijoux', 'bisou', 'bisous', 'blanche', 'blé', 'bocal', 'bocaux', 'bœuf', 'bois', 'boisé', 'boisson', 'boissons', 'boit',
  'boîtes', 'bon', 'bonbon', 'bouger', 'bougie', 'bougies', 'boulanger', 'boulangère', 'boulangerie', 'brille', 'bruit', 'cadeau', 'caillou', 'cailloux', 'caméléon',
  'canal', 'canard', 'canards', 'canaux', 'cane', 'carnaval', 'carnavals', 'carotte', 'ce', 'cerceau', 'chacal', 'chacals', 'chaîne', 'chaleur', 'chameau', 'chameaux',
  'champignon', 'change', 'chanson', 'chant', 'chantent', 'chanter', 'chanteur', 'chanteuse', 'chants', 'chapeau', 'chapeaux', 'chaque', 'chat', 'château', 'chaton',
  'chats', 'chatte', 'chaud', 'chaussure', 'cherche', 'cheval', 'chevaux', 'cheveu', 'cheveux', 'chèvre', 'chien', 'chienne', 'chocolat', 'chou', 'choux', 'ciel',
  'citron', 'clavier', 'clé', 'clou', 'clous', 'coccinelle', 'coin', 'collage', 'colle', 'coller', 'colline', 'confiture', 'content', 'coq', 'coque', 'couleur', 'coupe',
  'cour', 'couronne', 'cousine', 'couteau', 'crêpes', 'crocodile', 'croissants', 'croque', 'cuillère', 'cuire', 'cuisine', 'cuisiner', 'cuisinier', 'cuisinière',
  'cuisse', 'culotte', 'd', 'dans', 'danse', 'danser', 'danseur', 'danseuse', 'dauphin', 'de', 'dé', 'déboiser', 'dent', 'dentifrice', 'dentiste', 'dents', 'des',
  'dessins', 'dessus', 'dinosaure', 'directeur', 'direction', 'directrice', 'domino', 'donne', 'dorment', 'dort', 'du', 'dune', 'éclair', 'école', 'écolier', 'écran',
  'écris', 'écureuil', 'éléphant', 'elle', 'emprunte', 'en', 'enfants', 'enneigé', 'entre', 'épaule', 'épée', 'escalier', 'escargot', 'est', 'et', 'étale', 'étoile',
  'faisant', 'fait', 'farine', 'ferme', 'fermeture', 'fermier', 'fermière', 'festins', 'festival', 'festivals', 'feu', 'feux', 'fièvre', 'flaque', 'fleur', 'fleurir',
  'fleuriste', 'fleurs', 'fleuves', 'floraison', 'flotter', 'four', 'fourmi', 'froid', 'fromage', 'fruit', 'fusée', 'gant', 'gants', 'gare', 'gâteau', 'gâteaux',
  'géant', 'genou', 'genoux', 'girafe', 'glace', 'glacier', 'glaçon', 'glisser', 'grâce', 'grain', 'grand', 'grande', 'grignotent', 'gros', 'grosseur', 'grossir',
  'grotte', 'guitare', 'hache', 'haut', 'hélice', 'hélicoptère', 'hibou', 'hiboux', 'hier', 'hippopotame', 'histoire', 'hiver', 'hivernal', 'hiverner', 'hôpital',
  'hôpitaux', 'hôtels', 'il', 'île', 'image', 'immenses', 'j', 'jambon', 'jardin', 'jardinage', 'jardinier', 'je', 'jeu', 'jeux', 'joue', 'jouent', 'jouons', 'jour-là',
  'journal', 'journaux', 'journées', 'jument', 'kangourou', 'kangourous', 'l', 'la', 'lac', 'laine', 'lait', 'laitage', 'laitier', 'lapin', 'lapins', 'le', 'lent',
  'lentement', 'lentille', 'les', 'lève', 'lèvre', 'lime', 'lion', 'lionceau', 'lionne', 'lis', 'lisent', 'lit', 'livres', 'locomotive', 'loin', 'long', 'longtemps',
  'longueur', 'louche', 'loup', 'loupe', 'lourds', 'louve', 'lune', 'magicien', 'magicienne', 'magie', 'main', 'mains', 'maison', 'malade', 'mandarine', 'manette',
  'mange', 'mangé', 'mangent', 'mangeons', 'mangez', 'manteau', 'manuel', 'mare', 'marée', 'mari', 'marin', 'marionnette', 'maritime', 'marmotte', 'marteau', 'matin',
  'mer', 'mère', 'mes', 'mets', 'meunier', 'minuit', 'mon', 'mont', 'montagnard', 'montagne', 'montent', 'montre', 'morceau', 'moulin', 'moulins', 'mouton',
  'musicienne', 'nage', 'neige', 'neiger', 'neuf', 'nez', 'nid', 'nids', 'nocturne', 'nœuds', 'noirs', 'noisettes', 'noix', 'nom', 'nombre', 'nommer', 'nous', 'noyaux',
  'nuage', 'nuit', 'œuf', 'oiseau', 'oiseaux', 'on', 'ont', 'orage', 'orange', 'ordinateur', 'oreille', 'ours', 'ouvre', 'pain', 'palais', 'panier', 'pantalon', 'papa',
  'papillon', 'parachute', 'parapluie', 'paravent', 'parfois', 'pédale', 'perroquet', 'petit', 'petite', 'photographie', 'piano', 'picorent', 'pied', 'pierre', 'piéton', 'pince',
  'pirate', 'pleurs', 'pleut', 'points', 'pointues', 'poison', 'poisson', 'poissonnerie', 'poissonnier', 'pondu', 'porte', 'poule', 'poules', 'poupée', 'pour',
  'poussière', 'prince', 'princes', 'princesse', 'prise', 'prises', 'prix', 'qu', 'quand', 'queue', 'qui', 'radis', 'ralentir', 'rare', 'rat', 'râteau', 'rebondir',
  'réchauffer', 'regarde', 'reine', 'remue', 'reptile', 'revoir', 'riz', 'robot', 'roi', 'rose', 'roue', 'rouge', 'rouleau', 'sa', 'sac', 'sacs', 'saler', 'salière',
  'salle', 'sapin', 'saut', 'saute', 'sauter', 'sautiller', 'scolaire', 'se', 'sel', 'sent', 'ses', 'soir', 'soleil', 'son', 'sont', 'sorcellerie', 'sorcier',
  'sorcière', 'souffle', 'souriceaux', 'sourires', 'souris', 'stylo', 'suis', 'sur', 'surnom', 'tache', 'tapirs', 'tapis', 'tapisseries', 'tartines', 'télévision',
  'terrain', 'terrasse', 'terre', 'terrible', 'tige', 'tigre', 'tigresse', 'tire', 'tisse', 'toboggan', 'toile', 'tomate', 'ton', 'tortue', 'tôt', 'tourne', 'tournent',
  'tourner', 'tout', 'toute', 'tracteur', 'train', 'trampoline', 'très', 'trésor', 'tricot', 'trou', 'trous', 'tu', 'un', 'une', 'va', 'vache', 'vélo', 'vend',
  'vendredi', 'vent', 'venteux', 'ventilateur', 'vieux', 'vite', 'vocal', 'voir', 'voisin', 'voisine', 'voiture', 'vole', 'volent', 'volons', 'vue', 'wagons', 'y'
];
