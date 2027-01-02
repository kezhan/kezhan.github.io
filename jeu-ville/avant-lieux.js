/* The small real task before a hidden game (ticket GR47): which gesture, on which thing of the place, leads to which game. The gestures themselves are in avant.js.
 * TACHES[place][game] = one of the tasks below. A task: g the kind of gesture (peser, pendule, ajuster, trouver, verser, ranger) and what it is done on,
 * dit what is asked and fin what is said once it is done: one sentence, or three [before reading, primary school, 11 and over] ; regle what a mistake explains (ranger).
 * In a sentence: {n} {n2} numbers of this very task, {h} {h2} hours, {x} a few words translated in turn, {=x} {=y} letters kept as they are.
 * A new place: one line in TACHES. A new task: the gesture must be the idea of the game behind it (node jeu-ville/outils/avant.js checks every line).
 * Nothing here is new knowledge: each fact is already taught by the game it leads to (outils-jeux/sources.md, « Avant le jeu »). */
const T = {
  lettre: { g: 'peser', chose: 'lettre',
    dit: ['Cette lettre veut partir ! Pose des poids sur l’autre plateau avec ton doigt, jusqu’à ce que la balance soit bien droite.', 'Combien pèse cette lettre ? Pose des poids sur l’autre plateau avec ton doigt, jusqu’à ce que la balance soit bien droite.'],
    fin: ['La balance est droite : la lettre pèse autant que tes poids. Elle peut partir !', 'La balance est droite : la lettre pèse {n} grammes. À la poste, on pèse, on trie, on colle le timbre.'] },
  farine: { g: 'peser', chose: 'farine',
    dit: ['Le boulanger a besoin de farine. Pose des poids sur l’autre plateau avec ton doigt, jusqu’à ce que la balance soit bien droite.', 'Combien pèse ce sac de farine ? Pose des poids sur l’autre plateau avec ton doigt, jusqu’à ce que la balance soit bien droite.'],
    fin: ['La balance est droite : c’est pareil des deux côtés. Le boulanger peut faire sa pâte !', 'La balance est droite : le sac pèse {n} grammes. En pâtisserie, on pèse tout avant de commencer.'] },
  pain: { g: 'ranger', decor: 'etapes', suite: 'pain', dit: 'Comment arrive le pain ? Glisse les images avec ton doigt pour les ranger : ce qui vient d’abord à gauche.',
    regle: 'Tout commence dans le champ, et tout finit chez le boulanger. Qu’est-ce qui vient entre les deux ?',
    fin: 'C’est dans l’ordre ! Du champ jusqu’au pain, chaque étape a besoin de celle d’avant. Et derrière chacune, il y a un métier.' },
  pousse: { g: 'ranger', decor: 'etapes', suite: 'plante', dit: 'Comment pousse une plante ? Glisse les images avec ton doigt pour les ranger : ce qui vient d’abord à gauche.',
    regle: 'Tout commence par une graine, et le fruit vient à la fin. Qu’est-ce qui vient entre les deux ?',
    fin: 'C’est dans l’ordre ! La graine, la pousse, la fleur, puis le fruit… qui porte de nouvelles graines.' },
  mains: { g: 'ranger', decor: 'etapes', suite: 'mains', dit: 'Avant de soigner, on se lave les mains. Dans quel ordre ? Glisse les images avec ton doigt pour les ranger : ce qui vient d’abord à gauche.',
    regle: 'On commence par mouiller, on finit par sécher. Et entre les deux ?',
    fin: 'C’est dans l’ordre ! On mouille, on savonne, on frotte, on rince, on sèche : des mains propres, c’est déjà se soigner.' },
  lait: { g: 'verser', skin: 'pichet',
    dit: ['Verse du lait dans le pichet, jusqu’au trait rouge : glisse la bouteille au-dessus avec ton doigt, et garde le doigt posé.', 'Il faut {x} de lait. Glisse la bouteille au-dessus du pichet, garde le doigt posé, et arrête-toi au bon trait.', 'Il faut {n} millilitres de lait. Glisse la bouteille au-dessus du pichet, garde le doigt posé, et arrête-toi au bon endroit.'],
    fin: ['Juste au trait ! Mesurer, c’est s’arrêter au bon endroit.', 'C’est mesuré : {x} de lait, juste au trait. Ici, tout se pèse ou se mesure.', 'C’est mesuré : {n} millilitres. Un litre, c’est 1 000 millilitres.'] },
  arrosoir: { g: 'verser', skin: 'arrosoir',
    dit: ['Une de ces plantes a soif. Laquelle ? Glisse l’arrosoir au-dessus d’elle avec ton doigt, et garde le doigt posé.', 'Une de ces plantes a soif : regarde les feuilles et la terre. Glisse l’arrosoir au-dessus d’elle, garde le doigt posé, et arrête-toi au trait rouge.', 'Deux de ces plantes ont soif : regarde les feuilles et la terre. Arrose chacune jusqu’à son trait rouge, pas plus.'],
    fin: ['Elle a bu : ses feuilles se relèvent. Une plante ne parle pas, mais elle montre quand elle a soif.', 'Elle a bu : ses feuilles se relèvent. Une plante ne parle pas, mais elle montre quand elle a soif.', 'Elles ont bu : leurs feuilles se relèvent. Une plante ne parle pas, mais elle montre quand elle a soif.'] },
  pendule: { g: 'pendule',
    dit: ['La pendule de la gare n’est pas à l’heure ! Tourne la petite aiguille rouge avec ton doigt, pour qu’elle soit comme sur le tableau.', 'La pendule de la gare n’est pas à l’heure ! Le train part à {h}. Tourne la grande aiguille rouge avec ton doigt.', 'La pendule de la gare s’est arrêtée. Le train part à {h} : mets-la à l’heure, en tournant la grande aiguille rouge.'],
    fin: ['Les deux pendules disent la même heure. Le train peut partir !', 'La pendule dit {h}, comme le tableau : le train part à l’heure. Un tour de grande aiguille, c’est une heure.', 'C’est l’heure ! {h} sur le tableau, c’est {h2} sur la pendule : l’après-midi, on enlève 12.'] },
  wagons: { g: 'ranger', decor: 'wagons',
    dit: ['Les wagons sont dans le désordre ! Glisse-les avec ton doigt : celui qui a le moins de points juste derrière la locomotive.', 'Les wagons sont dans le désordre ! Glisse-les avec ton doigt : le plus petit nombre juste derrière la locomotive, le plus grand au bout.'],
    regle: ['Compte les points de chaque wagon : le moins de points d’abord.', 'Compare les nombres deux par deux : lequel est le plus petit ?', 'Ces nombres se ressemblent. Regarde d’abord combien ils ont de chiffres, puis le chiffre de gauche.'],
    fin: 'Du plus petit au plus grand : le train est en ordre, il peut partir !' },
  quais: { g: 'trouver', decor: 'quais',
    dit: ['Sur quel quai est le train ? Touche le panneau qui porte le même dessin que le billet, en haut.', 'Le haut-parleur annonce le quai. Lis ce qu’il dit, en haut, et touche le bon panneau.'],
    fin: ['C’est le bon quai ! En voiture !', 'Quai {n} : c’est le bon. Dans une gare ou dans le métro, on lit les panneaux pour ne pas se perdre.'] },
  bornes: { g: 'trouver', decor: 'bornes',
    dit: ['Les pompiers doivent brancher leur tuyau. Touche la borne qui porte le même dessin que leur carte, en haut.', 'Les pompiers doivent brancher leur tuyau à une borne. Laquelle ? La radio donne son numéro, en haut : touche la bonne.'],
    fin: ['C’est la bonne borne : l’eau arrive !', 'Borne {n} : l’eau arrive ! Un pompier écoute bien, et il vérifie avant d’agir.'] },
  lettres: { g: 'trouver', decor: 'lettres',
    dit: ['Touche la lettre qui est la même que le modèle, en haut.', 'En haut, la lettre est en majuscule. Touche la même lettre, en minuscule.', 'En haut, la lettre est en majuscule. Touche sa minuscule : attention, plusieurs se ressemblent !'],
    fin: ['C’est la même ! Et avec ton doigt, tu sais la tracer ?', '« {=x} » et « {=y} » : la même lettre, grande et petite. Et avec ton doigt, tu sais les tracer ?'] },
  panneaux: { g: 'trouver', decor: 'panneaux',
    dit: ['Touche le panneau qui est le même que le modèle, en haut.', 'Sur le chemin, les panneaux parlent sans un mot. Touche {x}.'],
    fin: ['C’est le même ! Sa forme et sa couleur veulent dire quelque chose.', 'Oui ! La forme et la couleur d’un panneau parlent avant même son dessin.'] },
  livres: { g: 'ranger', decor: 'livres',
    dit: ['Les livres sont mal rangés ! Glisse-les avec ton doigt : du plus petit au plus grand.', 'Les livres sont mal rangés ! Glisse-les avec ton doigt, dans l’ordre de l’alphabet : regarde la lettre sur chaque dos.', 'Les livres sont mal rangés ! Glisse-les avec ton doigt, dans l’ordre de l’alphabet : regarde le nom sur chaque dos.'],
    regle: ['Le plus petit à gauche, le plus grand à droite.', 'Dans l’ordre de l’alphabet : A, B, C, D… Chante-le dans ta tête !', 'Même première lettre ? On regarde la deuxième. Encore la même ? On regarde la troisième.'],
    fin: ['Bien rangé : du plus petit au plus grand !', 'Bien rangé ! Dans une bibliothèque, l’alphabet sert à retrouver un livre parmi des milliers.', 'Bien rangé ! Quand la première lettre est la même, c’est la suivante qui décide, comme dans un dictionnaire.'] },
  corde: { g: 'ajuster', skin: 'corde',
    dit: 'Le musicien accorde sa guitare. Touche les deux cordes pour les écouter. Puis tourne la clé avec ton doigt, jusqu’à ce que ta corde bleue chante comme la corde dorée.',
    fin: ['Les deux cordes chantent la même note : la guitare est accordée !', 'Les deux cordes donnent la même note : la guitare est accordée. Plus une corde est tendue, plus elle sonne aigu.'] },
  lames: { g: 'ranger', decor: 'lames',
    dit: 'Les lames du xylophone sont mélangées. Touche-les pour les écouter, puis glisse-les avec ton doigt : la plus longue à gauche, la plus courte à droite.',
    regle: 'La lame la plus longue donne le son le plus grave. Écoute, compare, et range de la plus longue à la plus courte.',
    fin: 'Du grave à l’aigu : écoute, les notes montent ! Plus la lame est courte, plus le son est aigu.' },
  feuille: { g: 'ajuster', skin: 'net', sujet: 'feuille',
    dit: 'Une feuille est posée sous le microscope, mais tout est flou. Tourne la molette avec ton doigt, doucement, jusqu’à voir net.',
    fin: 'C’est net ! La feuille est faite de petites cases : des cellules. Et dans une goutte d’eau de mare, que voit-on ?' },
  trace: { g: 'ajuster', skin: 'net', sujet: 'trace',
    dit: 'Un animal a laissé une trace, là-bas, dans la boue. Mais les jumelles sont floues : tourne la molette avec ton doigt, doucement, jusqu’à voir net.',
    fin: 'C’est net : des doigts et un coussinet. Qui est passé par là ? Les détectives de la forêt savent lire les empreintes.' }
};
export const TACHES = {
  // the twelve places a child meets most
  pain: { 'jeu-patisserie': T.farine, 'jeu-metiers': T.pain },
  epicerie: { 'jeu-mesures': T.lait },
  poste: { 'jeu-poste': T.lettre },
  station: { 'jeu-horloge': T.pendule, 'jeu-train': T.wagons, 'jeu-metro': T.quais },
  ecole: { 'jeu-lettres': T.lettres, 'jeu-route': T.panneaux },
  biblio: { 'jeu-moulin': T.livres, 'jeu-orthographe': T.livres, 'jeu-lecture': T.lettres },
  fleurs: { 'jeu-plante': T.arrosoir, 'jeu-potager': T.pousse },
  musique: { 'jeu-instruments': T.corde, 'jeu-notes': T.corde, partitions: T.lames },
  caserne: { 'jeu-pompiers': T.bornes },
  pharmacie: { 'jeu-sante': T.mains },
  parc: { 'jeu-potager': T.arrosoir, 'jeu-microscope': T.feuille, 'jeu-foret': T.trace },
  route: { 'jeu-route': T.panneaux, 'jeu-metro': T.quais },
  // the same gestures, in other places
  ecolemusique: { 'jeu-instruments': T.corde, 'jeu-solfege': T.lames, 'jeu-melodies': T.lames, partitions: T.lames },
  docteur: { 'jeu-sante': T.mains },
  marche: { 'jeu-potager': T.pousse },
  labo: { 'jeu-microscope': T.feuille },
  lunettes: { 'jeu-microscope': T.feuille },
  chezmoi: { 'jeu-plante': T.arrosoir }
};
// the twelve places one begins with: each must have at least one task
export const DOUZE = ['pain', 'epicerie', 'poste', 'station', 'ecole', 'biblio', 'fleurs', 'musique', 'caserne', 'pharmacie', 'parc', 'route'];
/* The language of each city, for a number one hears before one reads it (trouver). Only languages whose numbers the site already teaches:
 * German, Luxembourgish and Chinese from ile-aux-mots/js/nombres.js, Spanish from jeu-espagnol/donnees.js. Rome, Oslo and Tokyo keep the language of the page. */
export const PARLE = { luxembourg: 'lb', paris: 'fr', defense: 'fr', jardin: 'fr', londres: 'en', berlin: 'de', seville: 'es', pekin: 'zh', shanghai: 'zh', wenzhou: 'zh' };
export const LANGUE = { fr: ['français', 'fr-FR'], en: ['anglais', 'en-GB'], de: ['allemand', 'de-DE'], es: ['espagnol', 'es-ES'], zh: ['chinois', 'zh-CN'], lb: ['luxembourgeois', ''] };      // lb: never the voice of the device
const UN = {
  fr: 'un deux trois quatre cinq six sept huit neuf dix onze douze'.split(' '),
  en: 'one two three four five six seven eight nine ten eleven twelve thirteen fourteen fifteen sixteen seventeen eighteen nineteen'.split(' '),
  de: 'eins zwei drei vier fünf sechs sieben acht neun zehn elf zwölf dreizehn vierzehn fünfzehn sechzehn siebzehn achtzehn neunzehn'.split(' '),
  lb: 'eent zwee dräi véier fënnef sechs siwen aacht néng zéng eelef zwielef dräizéng véierzéng fofzéng siechzéng siwwenzéng uechtzéng nonzéng'.split(' '),
  es: 'uno dos tres cuatro cinco seis siete ocho nueve diez once doce'.split(' '),
  zh: [...'一二三四五六七八九十']
}, DIX = {
  en: ' ten twenty thirty forty fifty sixty seventy eighty ninety'.split(' '),
  de: '  zwanzig dreißig vierzig fünfzig sechzig siebzig achtzig neunzig'.split(' '),
  lb: '  zwanzeg drësseg véierzeg fofzeg sechzeg siwwenzeg achtzeg nonzeg'.split(' ')
};
// a number from 1 to 99 in words, or null when the site does not teach it in this language
export function nombre(n, l) {
  const u = n % 10, d = (n - u) / 10, U = UN[l]; if (!U || n < 1 || n > 99) return null;
  if (l === 'zh') return (d > 1 ? U[d - 1] : '') + (d ? '十' : '') + (u ? U[u - 1] : '');
  if (n <= U.length) return U[n - 1]; if (!DIX[l]) return null; if (!u) return DIX[l][d];
  if (l === 'en') return DIX.en[d] + '-' + U[u - 1];
  if (l === 'de') return (u === 1 ? 'ein' : U[u - 1]) + 'und' + DIX.de[d];
  return (u === 1 ? 'een' : U[u - 1]) + (/^[aeiouäéëdtzhn]/.test(DIX.lb[d]) ? 'an' : 'a') + DIX.lb[d];      // the n stays before a vowel or d, t, z, h, n
}
