/* Real life, in the language of the place: what a waiter says and how one orders. Each sentence is [the words, how to say them when the letters are not ours].
 * PLATS: the names of the dishes ; LANGUES: v the voice, nom, bonjour, salut the right greeting, pas two wrong ones, plats [dish, sentence, how to say it], carte the title of the menu and the short names, note the bill, merci, mot a small fact. */
export const PLATS = { soupe: 'la soupe', poisson: 'le poisson', poulet: 'le poulet', tarte: 'la tarte aux pommes', pizza: 'la pizza', pates: 'les spaghettis', glace: 'la glace', omelette: 'l’omelette aux pommes de terre', flan: 'le flan', galettes: 'les galettes de pommes de terre', sushi: 'les sushis', ramen: 'les nouilles en soupe', tempura: 'les beignets de légumes et de crevettes', the: 'le thé', raviolis: 'les raviolis', nouilles: 'les nouilles', riz: 'le riz' };
export const LANGUES = {
  en: { v: 'en-GB', nom: 'l’anglais', bonjour: ['Good morning! What would you like?', ''], salut: ['Hello!', ''], pas: [['Goodbye!', ''], ['Good night!', '']],
    plats: [['soupe', 'I would like the soup, please.', ''], ['poisson', 'I would like the fish, please.', ''], ['poulet', 'I would like the chicken, please.', ''], ['tarte', 'I would like the apple pie, please.', '']],
    carte: [['Menu', ''], ['Soup', ''], ['Fish', ''], ['Chicken', ''], ['Apple pie', '']],
    note: ['The bill, please.', ''], merci: ['Thank you, goodbye!', ''], mot: '« Please » est une petite partie de « if it please you » : s’il te plaît, mot pour mot !' },
  fr: { v: 'fr-FR', nom: 'le français', bonjour: ['Bonjour ! Que désirez-vous ?', ''], salut: ['Bonjour !', ''], pas: [['Au revoir !', ''], ['Bonne nuit !', '']],
    plats: [['soupe', 'Je voudrais la soupe, s’il vous plaît.', ''], ['poisson', 'Je voudrais le poisson, s’il vous plaît.', ''], ['poulet', 'Je voudrais le poulet, s’il vous plaît.', ''], ['tarte', 'Je voudrais la tarte aux pommes, s’il vous plaît.', '']],
    carte: [['La carte', ''], ['Soupe', ''], ['Poisson', ''], ['Poulet', ''], ['Tarte aux pommes', '']],
    note: ['L’addition, s’il vous plaît.', ''], merci: ['Merci, au revoir !', ''], mot: '« S’il vous plaît » veut dire : si cela vous plaît. L’anglais « please » dit la même chose, en plus court.' },
  de: { v: 'de-DE', nom: 'l’allemand', bonjour: ['Guten Tag! Was möchten Sie?', ''], salut: ['Guten Tag!', ''], pas: [['Auf Wiedersehen!', ''], ['Gute Nacht!', '']],
    plats: [['soupe', 'Ich hätte gern die Suppe, bitte.', ''], ['poisson', 'Ich hätte gern den Fisch, bitte.', ''], ['poulet', 'Ich hätte gern das Hähnchen, bitte.', ''], ['tarte', 'Ich hätte gern den Apfelkuchen, bitte.', '']],
    carte: [['Speisekarte', ''], ['Suppe', ''], ['Fisch', ''], ['Hähnchen', ''], ['Apfelkuchen', '']],
    note: ['Die Rechnung, bitte.', ''], merci: ['Danke, auf Wiedersehen!', ''], mot: 'En allemand, tous les noms prennent une majuscule : die Suppe, der Fisch. Même la soupe est une dame importante.' },
  it: { v: 'it-IT', nom: 'l’italien', bonjour: ['Buongiorno! Che cosa desidera?', ''], salut: ['Buongiorno!', ''], pas: [['Arrivederci!', ''], ['Buonanotte!', '']],
    plats: [['pizza', 'Vorrei la pizza, per favore.', ''], ['pates', 'Vorrei gli spaghetti, per favore.', ''], ['soupe', 'Vorrei la zuppa, per favore.', ''], ['glace', 'Vorrei il gelato, per favore.', '']],
    carte: [['Menù', ''], ['Pizza', ''], ['Spaghetti', ''], ['Zuppa', ''], ['Gelato', '']],
    note: ['Il conto, per favore.', ''], merci: ['Grazie, arrivederci!', ''], mot: '« Spaghetti » est un pluriel : un seul se dit « uno spaghetto ». Mais qui en mange un seul ?' },
  es: { v: 'es-ES', nom: 'l’espagnol', bonjour: ['¡Buenos días! ¿Qué desea?', ''], salut: ['¡Buenos días!', ''], pas: [['¡Adiós!', ''], ['¡Buenas noches!', '']],
    plats: [['omelette', 'Quisiera la tortilla, por favor.', ''], ['poisson', 'Quisiera el pescado, por favor.', ''], ['soupe', 'Quisiera la sopa, por favor.', ''], ['flan', 'Quisiera el flan, por favor.', '']],
    carte: [['La carta', ''], ['Tortilla', ''], ['Pescado', ''], ['Sopa', ''], ['Flan', '']],
    note: ['La cuenta, por favor.', ''], merci: ['¡Gracias, adiós!', ''], mot: 'En Espagne, la « tortilla » est une omelette. Au Mexique, c’est une galette de maïs. Un même mot, deux repas !' },
  lb: { v: 'lb-LU', nom: 'le luxembourgeois', bonjour: ['Moien! Wat hätt Dir gär?', ''], salut: ['Moien!', ''], pas: [['Äddi!', ''], ['Gutt Nuecht!', '']],
    plats: [['soupe', 'Ech hätt gär d’Zopp, wann ech gelift.', ''], ['poisson', 'Ech hätt gär de Fësch, wann ech gelift.', ''], ['galettes', 'Ech hätt gär d’Gromperekichelcher, wann ech gelift.', ''], ['tarte', 'Ech hätt gär den Äppelkuch, wann ech gelift.', '']],
    carte: [['Menü', ''], ['Zopp', ''], ['Fësch', ''], ['Gromperekichelcher', ''], ['Äppelkuch', '']],
    note: ['D’Rechnung, wann ech gelift.', ''], merci: ['Merci, äddi!', ''], mot: '« Gromper », la pomme de terre, vient de « Grondbier » : la poire du sol. En français aussi, c’est un fruit de la terre.' },
  ja: { v: 'ja-JP', nom: 'le japonais', bonjour: ['いらっしゃいませ。ご注文は？', 'irasshaimase. go-chūmon wa?'], salut: ['こんにちは。', 'konnichiwa'], pas: [['さようなら。', 'sayōnara'], ['おやすみなさい。', 'oyasumi nasai']],
    plats: [['sushi', 'すしをください。', 'sushi o kudasai'], ['ramen', 'ラーメンをください。', 'rāmen o kudasai'], ['tempura', 'てんぷらをください。', 'tenpura o kudasai'], ['the', 'おちゃをください。', 'o-cha o kudasai']],
    carte: [['おしながき', 'oshinagaki'], ['すし', 'sushi'], ['ラーメン', 'rāmen'], ['てんぷら', 'tenpura'], ['おちゃ', 'o-cha']],
    note: ['おかいけいをおねがいします。', 'o-kaikei o onegai shimasu'], merci: ['ごちそうさまでした。', 'gochisōsama deshita'], mot: '« Itadakimasu » avant de manger, « gochisōsama deshita » après : on remercie pour le repas et pour ceux qui l’ont préparé.' },
  zh: { v: 'zh-CN', nom: 'le chinois', bonjour: ['你好！你想吃什么？', 'nǐ hǎo! nǐ xiǎng chī shénme?'], salut: ['你好！', 'nǐ hǎo'], pas: [['再见！', 'zàijiàn'], ['晚安！', 'wǎn’ān']],
    plats: [['raviolis', '我要饺子，谢谢。', 'wǒ yào jiǎozi, xièxie'], ['nouilles', '我要面条，谢谢。', 'wǒ yào miàntiáo, xièxie'], ['riz', '我要米饭，谢谢。', 'wǒ yào mǐfàn, xièxie'], ['the', '我要茶，谢谢。', 'wǒ yào chá, xièxie']],
    carte: [['菜单', 'càidān'], ['饺子', 'jiǎozi'], ['面条', 'miàntiáo'], ['米饭', 'mǐfàn'], ['茶', 'chá']],
    note: ['买单，谢谢。', 'mǎidān, xièxie'], merci: ['谢谢，再见！', 'xièxie, zàijiàn'], mot: 'En chinois, la voix monte ou descend, et le mot change. « Mǎi » veut dire acheter, « mài » veut dire vendre. Attention au magasin !' }
};
// a lost visitor: the question, straight on, left, right, behind, thanks
export const VISITEURS = {
  en: ['Excuse me, where is this place, please?', 'Straight on', 'On the left', 'On the right', 'Behind you', 'Thank you very much!'],
  fr: ['Pardon, où est cet endroit, s’il vous plaît ?', 'Tout droit', 'À gauche', 'À droite', 'Derrière vous', 'Merci beaucoup !'],
  de: ['Entschuldigung, wo ist dieser Ort, bitte?', 'Geradeaus', 'Links', 'Rechts', 'Hinter Ihnen', 'Vielen Dank!'],
  it: ['Scusi, dov’è questo posto, per favore?', 'Sempre dritto', 'A sinistra', 'A destra', 'Dietro di Lei', 'Grazie mille!'],
  es: ['Perdone, ¿dónde está este lugar, por favor?', 'Todo recto', 'A la izquierda', 'A la derecha', 'Detrás de usted', '¡Muchas gracias!'],
  lb: ['Pardon, wou ass dës Plaz, wann ech gelift?', 'Riichtaus', 'Lénks', 'Riets', 'Hannert Iech', 'Villmools merci!']
};
// words to pick up letter by letter in the street
export const MOTS = [
  { t: 'le pain', fr: 'PAIN', en: 'BREAD', de: 'BROT', it: 'PANE', es: 'PAN', lb: 'BROUT' },
  { t: 'l’eau', fr: 'EAU', en: 'WATER', de: 'WASSER', it: 'ACQUA', es: 'AGUA', lb: 'WAASSER' },
  { t: 'le livre', fr: 'LIVRE', en: 'BOOK', de: 'BUCH', it: 'LIBRO', es: 'LIBRO', lb: 'BUCH' },
  { t: 'la maison', fr: 'MAISON', en: 'HOUSE', de: 'HAUS', it: 'CASA', es: 'CASA', lb: 'HAUS' },
  { t: 'le pont', fr: 'PONT', en: 'BRIDGE', it: 'PONTE', es: 'PUENTE', lb: 'BRÉCK' },
  { t: 'la fleur', fr: 'FLEUR', en: 'FLOWER', de: 'BLUME', it: 'FIORE', es: 'FLOR', lb: 'BLUMM' },
  { t: 'le lait', fr: 'LAIT', en: 'MILK', de: 'MILCH', it: 'LATTE', es: 'LECHE', lb: 'MËLLECH' },
  { t: 'la rue', fr: 'RUE', en: 'STREET', it: 'STRADA', es: 'CALLE', lb: 'STROOSS' },
  { t: 'la lune', fr: 'LUNE', en: 'MOON', de: 'MOND', it: 'LUNA', es: 'LUNA', lb: 'MOUND' },
  { t: 'le chat', fr: 'CHAT', en: 'CAT', de: 'KATZE', it: 'GATTO', es: 'GATO', lb: 'KAZ' }
];
// tunes for the five notes on the ground: 0 do … 4 sol
export const AIRS = [
  { t: 'Au clair de la lune', n: [0,0,0,1,2,1] },
  { t: 'L’Ode à la joie, de Beethoven', n: [2,2,3,4,4,3,2,1] },
  { t: 'Frère Jacques', n: [0,1,2,0,0,1,2,0] },
  { t: 'Ah ! vous dirai-je, maman', n: [0,0,4,4] }
];
