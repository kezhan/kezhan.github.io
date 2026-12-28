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
  // les huit gestes de 永 : t = le trait du caractère (cinq à l'école), de et a = le morceau de sa ligne du milieu (données de jeu-chinois). Les noms sont très vieux ;
  // les images qui vont avec sont des traditions, et sont dites comme telles. Sources : outils-jeux/sources.md
  B.HUIT = {
    mot: '永', sens: 'longtemps, toujours · yǒng',
    dit: ['Dans ce caractère, il y a huit gestes du pinceau. Touche-les !', 'Une vieille tradition chinoise dit que ce seul caractère apprend les huit gestes du pinceau. On raconte souvent que l’idée vient du grand calligraphe Wang Xizhi, mais d’autres récits nomment quelqu’un d’autre : personne n’en est sûr. À l’école, on y compte cinq traits, car certains enchainent plusieurs gestes.'],
    gestes: [
      { t: 0, de: 0, a: 99, han: '侧', pinyin: 'cè', nom: 'le point', dit: ['Comme un oiseau qui se penche.', 'Le pinceau se pose en biais, puis revient. On l’imagine comme un oiseau qui se penche pour descendre.'] },
      { t: 1, de: 0, a: 3, han: '勒', pinyin: 'lè', nom: 'le trait couché', dit: ['On retient son cheval.', 'Son vieux nom fait penser à la bride qui retient un cheval : on avance sans se presser.'] },
      { t: 1, de: 3, a: 6, han: '努', pinyin: 'nǔ', nom: 'le trait debout', dit: ['Debout, avec force !', 'Son nom veut dire « faire un effort ». Il descend avec force, sans être raide comme une règle.'] },
      { t: 1, de: 6, a: 99, han: '趯', pinyin: 'tì', nom: 'le crochet', dit: ['Hop, un petit coup de pied !', 'Son nom évoque un saut, un coup de pied : la force arrive jusqu’à la pointe, et le pinceau s’envole.'] },
      { t: 2, de: 0, a: 4, han: '策', pinyin: 'cè', nom: 'le petit trait qui monte', dit: ['Vif comme une cravache.', 'Son nom veut dire « cravache », la baguette du cavalier. Il est court et vif, et il monte un peu.'] },
      { t: 2, de: 4, a: 99, han: '掠', pinyin: 'lüè', nom: 'la longue glissade', dit: ['Un oiseau qui traverse le ciel.', 'Il file vers la gauche et s’affine peu à peu, comme un oiseau qui traverse le ciel d’un coup d’aile.'] },
      { t: 3, de: 0, a: 99, han: '啄', pinyin: 'zhuó', nom: 'la petite glissade', dit: ['Un oiseau qui picore.', 'Son nom veut dire « picorer » : un petit coup de bec, rapide, qui finit en pointe.'] },
      { t: 4, de: 0, a: 99, han: '磔', pinyin: 'zhé', nom: 'la glissade à droite', dit: ['Il s’ouvre, il s’étale, il file.', 'Le pinceau s’écrase de plus en plus, s’arrête un tout petit moment, puis file sur le côté.'] }
    ]
  };
  // pourquoi l'outil est fait ainsi, et un essai en vrai
  B.SECRETS = [
    { id: 'bec', nom: 'Pourquoi la plume est coupée large', dit: ['Le bec est plat, comme un ruban. En travers, il fait gros. Sur sa tranche, il fait fin.', 'Autrefois, on taillait souvent une plume d’oiseau au couteau, avec un bout large et plat. On la garde toujours dans le même angle, sans appuyer : en travers, le trait est gros ; sur la tranche du bec, il est fin.'], essai: ['Attache deux crayons ensemble, et écris une grande lettre.', 'Prends un feutre à bout biseauté, ou attache deux crayons côte à côte avec un élastique. Garde le même angle tout le temps, et écris une très grande lettre : où est-elle large ?'], svg: '<path d="M30 34L58 14L150 96L122 116Z" fill="#1f2f9c"/><path d="M150 96L222 40" stroke="#1f2f9c" stroke-width="5" fill="none"/><path d="M208 50L236 30L262 58L246 72Z" fill="#e3e7f0" stroke="#4a5174" stroke-width="2.5"/><path d="M256 66L296 118" stroke="#b9702f" stroke-width="13" stroke-linecap="round"/><path d="M208 50L236 30" stroke="#1c1a1a" stroke-width="5"/>' },
    { id: 'droit', nom: 'Pourquoi le pinceau se tient droit', dit: ['Tout droit, sa pointe reste au milieu du trait : les deux bords sont beaux.', 'Tenu droit, le pinceau garde sa pointe au milieu du trait, et ses bords sont nets. On raconte qu’un empereur demanda à Liu Gongquan comment bien écrire. « Le cœur droit, le pinceau droit », répondit le calligraphe. C’était aussi un conseil pour l’empereur.'], essai: ['Écris sur une ardoise avec un pinceau et de l’eau. Regarde : ton trait s’efface !', 'Trempe un pinceau dans l’eau et écris sur une ardoise, ou dehors sur un sol sec. L’eau sèche, le trait s’efface, et tu recommences. Dans des parcs, en Chine, des gens écrivent ainsi par terre, avec un très grand pinceau.'], svg: '<path d="M34 96C40 80 70 82 160 84C168 84 168 108 160 108C70 110 40 112 34 96Z" fill="#1c1a1a"/><path d="M48 96H160" stroke="#f6c453" stroke-width="2.500" stroke-dasharray="7 6"/><path d="M160 102C146 96 147 74 153 58H167C173 74 174 96 160 102Z" fill="#3a3230"/><path d="M160 58V8" stroke="#b9702f" stroke-width="12"/><path d="M196 20V100M188 90l8 11l8-11" stroke="#2fa36b" stroke-width="4" fill="none" stroke-linecap="round" stroke-linejoin="round"/>' }
  ];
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
