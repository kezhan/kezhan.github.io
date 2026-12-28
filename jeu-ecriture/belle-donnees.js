// Le cahier de belle écriture : ce qu'on y écrit. Les mots allemands, luxembourgeois, anglais et chinois, et leurs voix, sont ceux de jeu-langues
// (déjà relus par son vérificateur) ; les mots espagnols, ceux de jeu-espagnol. Les histoires de lettres ont leurs sources dans outils-jeux/sources.md.
// Un mot : [ce qu'on écrit, son sens, l'image, le son de jeu-langues]. Image : « lune » vient de la chasse aux mots, « a:bear » du voyage en ballon.
// verifier.js contrôle que chaque lettre a son modèle, chaque mot son image et chaque son son fichier.
(function (r) {
  'use strict';
  var B = {};
  B.LANGUES = [['fr', 'Français'], ['de', 'Deutsch'], ['lb', 'Lëtzebuergesch'], ['en', 'English'], ['es', 'Español'], ['zh', '中文']];
  B.FEUILLES = {
    fr: [
      { nom: 'Des mots tout courts', mots: [['lune', '', 'lune'], ['main', '', 'main'], ['chat', '', 'chat'], ['nez', '', 'nez'], ['sac', '', 'sac'], ['robot', '', 'robot']] },
      { nom: 'Avec un accent, une cédille, un œ', mots: [['clé', '', 'cle'], ['vélo', '', 'velo'], ['gâteau', '', 'gateau'], ['glaçon', '', 'glacon'], ['œuf', '', 'a:egg'], ['éléphant', '', 'elephant']] },
      { nom: 'Des mots longs', mots: [['papillon', '', 'papillon'], ['guitare', '', 'guitare'], ['escargot', '', 'escargot'], ['chaussure', '', 'chaussure'], ['champignon', '', 'champignon']] },
      { nom: 'Une petite phrase', mots: [['Le chat dort.', '', 'chat'], ['Un dauphin saute.', '', 'dauphin'], ['La lune brille la nuit.', '', 'lune']] }
    ],
    de: [
      { nom: 'Des mots tout courts', mots: [['der Hut', 'le chapeau', 'chapeau', 'hat'], ['der Mond', 'la lune', 'lune', 'moon'], ['die Nase', 'le nez', 'nez', 'nose'], ['das Brot', 'le pain', 'pain', 'bread'], ['der Hund', 'le chien', 'a:dog', 'dog'], ['die Katze', 'le chat', 'chat', 'cat']] },
      { nom: 'Avec ä, ö, ü et ß', mots: [['der Bär', 'l’ours', 'a:bear', 'bear'], ['der Löwe', 'le lion', 'a:lion', 'lion'], ['der Fuß', 'le pied', 'a:foot', 'foot'], ['der Käse', 'le fromage', 'a:cheese', 'cheese'], ['der Schlüssel', 'la clé', 'cle', 'key']] },
      { nom: 'Des mots longs', mots: [['die Banane', 'la banane', 'banane', 'banana'], ['der Elefant', 'l’éléphant', 'elephant', 'elephant'], ['die Erdbeere', 'la fraise', 'a:strawberry', 'strawberry'], ['der Schmetterling', 'le papillon', 'papillon', 'butterfly']] },
      { nom: 'Une petite phrase', mots: [['Die Sonne ist heiß.', 'Le soleil est chaud.', 'soleil', 'p27'], ['Der Bär schläft.', 'L’ours dort.', 'a:bear', 'p1'], ['Die Katze trinkt Milch.', 'Le chat boit du lait.', 'chat', 'p9']] }
    ],
    lb: [
      { nom: 'Des mots tout courts', mots: [['de Mound', 'la lune', 'lune', 'moon'], ['d’Kaz', 'le chat', 'chat', 'cat'], ['de Bus', 'le bus', 'bus', 'bus'], ['d’Brout', 'le pain', 'pain', 'bread'], ['den Hond', 'le chien', 'a:dog', 'dog'], ['d’Blumm', 'la fleur', 'fleur', 'flower']] },
      { nom: 'Avec ë, é et ä', mots: [['de Vëlo', 'le vélo', 'velo', 'bike'], ['de Kéis', 'le fromage', 'a:cheese', 'cheese'], ['de Fësch', 'le poisson', 'poisson', 'fish'], ['de Léiw', 'le lion', 'a:lion', 'lion'], ['d’Schwäin', 'le cochon', 'a:pig', 'pig']] },
      { nom: 'Des mots longs', mots: [['den Elefant', 'l’éléphant', 'elephant', 'elephant'], ['de Schlëssel', 'la clé', 'cle', 'key'], ['d’Kanéngchen', 'le lapin', 'lapin', 'rabbit'], ['de Päiperlek', 'le papillon', 'papillon', 'butterfly']] },
      { nom: 'Une petite phrase', mots: [['Moien, wéi geet et?', 'Bonjour, comment ça va ?', '', 'v-how-are-you'], ['Jo, du hues Recht!', 'Oui, tu as raison !', '', 'v-yes'], ['Rout ass meng Liblingsfaarf.', 'Le rouge est ma couleur préférée.', '', 'v-red']] }
    ],
    en: [
      { nom: 'Des mots tout courts', mots: [['cat', 'le chat', 'chat', 'cat'], ['sun', 'le soleil', 'soleil', 'sun'], ['hat', 'le chapeau', 'chapeau', 'hat'], ['bus', 'le bus', 'bus', 'bus'], ['moon', 'la lune', 'lune', 'moon'], ['cake', 'le gâteau', 'gateau', 'cake']] },
      { nom: 'Celles qui montent, celles qui descendent', mots: [['egg', 'l’œuf', 'a:egg', 'egg'], ['pig', 'le cochon', 'a:pig', 'pig'], ['key', 'la clé', 'cle', 'key'], ['fish', 'le poisson', 'poisson', 'fish'], ['bread', 'le pain', 'pain', 'bread']] },
      { nom: 'Des mots longs', mots: [['flower', 'la fleur', 'fleur', 'flower'], ['banana', 'la banane', 'banane', 'banana'], ['mushroom', 'le champignon', 'champignon', 'mushroom'], ['elephant', 'l’éléphant', 'elephant', 'elephant'], ['butterfly', 'le papillon', 'papillon', 'butterfly']] },
      { nom: 'Une petite phrase', mots: [['The dog runs.', 'Le chien court.', 'a:dog', 'p0'], ['I can swim.', 'Je sais nager.', '', 'p17'], ['My dog is happy.', 'Mon chien est content.', 'a:dog', 'p33']] }
    ],
    es: [
      { nom: 'Des mots tout courts', mots: [['la luna', 'la lune', 'lune'], ['el sol', 'le soleil', 'soleil'], ['el pan', 'le pain', 'pain'], ['el gato', 'le chat', 'chat'], ['la mano', 'la main', 'main'], ['la flor', 'la fleur', 'fleur']] },
      { nom: 'Avec un accent, un ñ, un ü', mots: [['el limón', 'le citron', 'citron'], ['el león', 'le lion', 'a:lion'], ['el niño', 'le petit garçon', 'a:brother'], ['la araña', 'l’araignée', ''], ['el pingüino', 'le manchot', 'a:penguin'], ['¡Hola!', 'Salut !', 'a:hello']] },
      { nom: 'Des mots longs', mots: [['la guitarra', 'la guitare', 'guitare'], ['el elefante', 'l’éléphant', 'elephant'], ['el zapato', 'la chaussure', 'chaussure'], ['la mariposa', 'le papillon', 'papillon']] },
      { nom: 'Une petite phrase', mots: [['El gato duerme.', 'Le chat dort.', 'chat'], ['¿Dónde está el pan?', 'Où est le pain ?', 'pain'], ['¡Feliz cumpleaños!', 'Joyeux anniversaire !', 'gateau']] }
    ],
    zh: [
      { nom: 'Un, deux, trois', mots: [['一', 'un · yī', 'a:n1', 'one'], ['二', 'deux · èr', 'a:n2', 'two'], ['三', 'trois · sān', 'a:n3', 'three'], ['十', 'dix · shí', 'a:n10', 'ten'], ['人', 'une personne · rén', ''], ['大', 'grand · dà', '']] },
      { nom: 'La nature', mots: [['山', 'la montagne · shān', ''], ['水', 'l’eau · shuǐ', '', 'water'], ['火', 'le feu · huǒ', ''], ['木', 'le bois · mù', ''], ['花', 'la fleur · huā', 'fleur', 'flower'], ['雨', 'la pluie · yǔ', 'a:rain', 'rain']] },
      { nom: 'Les animaux', mots: [['马', 'le cheval · mǎ', 'a:horse', 'horse'], ['鱼', 'le poisson · yú', 'poisson', 'fish'], ['鸟', 'l’oiseau · niǎo', '', 'bird'], ['猫', 'le chat · māo', 'chat', 'cat'], ['熊', 'l’ours · xióng', 'a:bear', 'bear']] },
      { nom: 'Deux caractères, ou trois', mots: [['你好', 'bonjour · nǐ hǎo', 'a:hello', 'hello'], ['朋友', 'un ami · péng you', ''], ['妈妈', 'maman · mā ma', 'a:mother', 'mum'], ['我爱你', 'je t’aime · wǒ ài nǐ', '', 'i-love-you']] }
    ]
  };
  // la calligraphie : on n'exige rien, on regarde ce que fait la plume. geste : [court, long]
  B.PLUMES = [
    { id: 'large', nom: 'La plume large', plume: 'large', style: 'script', couleur: '#22315f', geste: ['Tiens-la toujours penchée pareil.', 'Le bec est large, et il garde toujours la même pente : dans un sens il fait un trait gros, dans l’autre un trait fin.'], mots: ['Merci', 'Il était une fois', 'ROI'] },
    { id: 'delies', nom: 'Les pleins et les déliés', plume: 'pointue', style: 'lie', couleur: '#1f2f9c', geste: ['Gros en descendant, fin en montant.', 'Le bec s’ouvre quand on descend : c’est le plein. Il se referme quand on remonte : c’est le délié.'], mots: ['nuage', 'fleur', 'Bonne fête'] },
    { id: 'pinceau', nom: 'Le pinceau chinois', plume: 'pinceau', langue: 'zh', couleur: '#1c1a1a', geste: ['Va doucement : le trait grossit.', 'Le pinceau s’écrase quand tu ralentis, il s’affine quand tu files. Chaque trait finit en pointe.'], mots: ['水', '山', '月', '木'] }
  ];
  B.SENS = { '水': 'l’eau · shuǐ', '山': 'la montagne · shān', '月': 'la lune · yuè', '木': 'le bois · mù' };
  // les histoires : de = ce qui s'est collé, en = ce que c'est devenu ; dit : [court, long]
  B.HISTOIRES = [
    { id: 'eszett', nom: 'Le ß allemand', de: ['ſ', 's'], en: 'ß', langue: 'de', mot: 'Straße', sens: 'la rue', dit: ['Deux s qui se tiennent la main : ça fait un ß !', 'Autrefois, on écrivait aussi un s tout en longueur, le ſ. Collé à la lettre suivante, un s ou un z, il a donné le ß. Les savants discutent encore du détail. Il se dit comme « ss », et sa majuscule, ẞ, n’est entrée dans la règle officielle qu’en 2017.'] },
    { id: 'cedille', nom: 'La cédille', de: ['c', 'z'], en: 'ç', langue: 'fr', mot: 'garçon', sens: '', dit: ['Sous le ç, il y a un petit z caché.', 'Le mot vient de l’espagnol « cedilla », qui veut dire « petit z ». Ce crochet serait le reste d’un z écrit avec le c. Il change le son : « c » devant a, o, u se dit « k » ; avec sa cédille, il se dit « s ».'] },
    { id: 'esperluette', nom: 'L’esperluette', de: ['e', 't'], en: '&', langue: 'fr', mot: '&', sens: 'et', dit: ['Un e et un t collés : c’est &. Ça veut dire « et ».', 'À force d’écrire vite le mot latin « et », les copistes ont collé le e et le t en un seul signe. On l’appelle « esperluette », et l’origine de ce drôle de nom n’est pas certaine.'] },
    { id: 'enie', nom: 'Le ñ espagnol', de: ['n', 'n'], en: 'ñ', langue: 'es', mot: 'España', sens: 'l’Espagne', dit: ['Deux n, l’un sur l’autre : le petit est devenu une vague.', 'Au Moyen Âge, pour écrire deux n en prenant moins de place, les copistes n’en traçaient qu’un, avec un petit trait dessus. Ce trait est devenu la vague du ñ, et le ñ est aujourd’hui une vraie lettre de l’alphabet espagnol.'] },
    { id: 'question', nom: 'Le ¿ à l’envers', de: ['?'], en: '¿', langue: 'es', mot: '¿Qué tal?', sens: 'Comment ça va ?', dit: ['En espagnol, la question commence par un ¿ à l’envers.', 'En 1754, l’Académie espagnole a conseillé d’annoncer les longues questions par un signe retourné. L’habitude a mis du temps à s’installer. Aujourd’hui, dès la première lettre, on sait qu’il faut poser sa voix comme pour une question.'] }
  ];
  B.COULEURS = [['#1f2f9c', 'bleu'], ['#1c1a1a', 'noir'], ['#c0392b', 'rouge'], ['#1f7a4e', 'vert'], ['#7b3fa0', 'violet'], ['#b9820f', 'or']];

  // ---------- les cadres de la lettrine, dessinés ici (carré de 400) ----------
  function tour(n, f) { var s = '', i; for (i = 0; i < n; i++) s += f(i); return s; }
  function bord(c1, c2, dedans) { return '<rect x="6" y="6" width="388" height="388" rx="10" fill="' + c1 + '"/><rect x="16" y="16" width="368" height="368" rx="5" fill="none" stroke="' + c2 + '" stroke-width="4"/>' + dedans + '<rect x="66" y="66" width="268" height="268" rx="6" fill="#fffaf0" stroke="' + c2 + '" stroke-width="5"/>'; }
  function autour(n, d) { return tour(4, function (q) { return '<g transform="rotate(' + q * 90 + ' 200 200)">' + tour(n, function (i) { return d(66 + (i + 0.5) * 268 / n, 41, i); }) + '</g>'; }); }
  function coins(d) { return tour(4, function (q) { return '<g transform="rotate(' + q * 90 + ' 200 200)">' + d + '</g>'; }); }
  function fleur(x, y, r, c) { return tour(5, function (i) { var a = i * 1.2566; return '<circle cx="' + (x + Math.sin(a) * r).toFixed(1) + '" cy="' + (y - Math.cos(a) * r).toFixed(1) + '" r="' + (r * 0.72).toFixed(1) + '" fill="' + c + '"/>'; }) + '<circle cx="' + x + '" cy="' + y + '" r="' + (r * 0.55).toFixed(1) + '" fill="#f6c453"/>'; }
  B.CADRES = {
    lierre: { nom: 'Le lierre', svg: bord('#1f4d3a', '#e9c15a', autour(4, function (x, y, i) { return '<path d="M' + (x - 34) + ' ' + y + 'q17 ' + (i % 2 ? 26 : -26) + ' 34 0t34 0" fill="none" stroke="#8fc79a" stroke-width="4" stroke-linecap="round"/><path d="M' + (x - 16) + ' ' + (y + (i % 2 ? 12 : -12)) + 'c-10-14 6-20 12-4c8 14-6 16-12 4z" fill="#5fb878"/><path d="M' + (x + 17) + ' ' + (y + (i % 2 ? -12 : 12)) + 'c-10-14 6-20 12-4c8 14-6 16-12 4z" fill="#a9d99a"/>'; }) + coins(fleur(41, 41, 11, '#f4a6b7'))) },
    nuit: { nom: 'La nuit', svg: bord('#22315f', '#f6c453', autour(5, function (x, y, i) { return i % 2 ? '<circle cx="' + x + '" cy="' + y + '" r="5" fill="#dfe5ff"/>' : '<path transform="translate(' + x + ' ' + y + ')" d="M0-15L4-4 15 0 4 4 0 15-4 4-15 0-4-4z" fill="#f6c453"/>'; }) + coins('<path d="M46 26a17 17 0 1 0 12 26 14 14 0 1 1-12-26z" fill="#fff3c4"/>')) },
    vagues: { nom: 'Les vagues', svg: bord('#1b6f8f', '#fff3d6', autour(6, function (x, y) { return '<path d="M' + (x - 22) + ' ' + (y + 12) + 'c0-26 30-30 32-10c1 11-14 12-14 3" fill="none" stroke="#bfeaf2" stroke-width="5" stroke-linecap="round"/>'; }) + coins('<path d="M22 41c8-14 24-14 32 0c-8 14-24 14-32 0zM54 41l12-9v18z" fill="#ff9f6b"/><circle cx="31" cy="39" r="2.5" fill="#22315f"/>')) },
    fleurs: { nom: 'Les fleurs', svg: bord('#8e2f4a', '#f6d98a', autour(5, function (x, y, i) { return fleur(x, y, i % 2 ? 6 : 10, i % 2 ? '#ffd9e2' : '#f7a8a0'); }) + coins(fleur(41, 41, 14, '#ffe9b8'))) }
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = B; else r.Belle = B;
})(this);
