// Le pinceau du panda : ce que l'on apprend. Chaque caractère a été relu un par un : sens, pinyin, ton, nombre de traits
// (table écrite à la main, comparée aux données par verifier.js). « aide » est une prononciation approchée « à la française ».
// « o » : le lien avec le dessin d'origine, seulement quand il est sûr et bien connu ; sinon rien.
(function () {
  'use strict';

  // c : caractère, p : pinyin, t : ton (1 à 4), s : sens court, le : avec l'article (pour les consignes), n : nombre de traits
  var CARACTERES = [
    // les nombres
    { c: '一', p: 'yī', t: 1, s: 'un', le: 'le un', aide: 'i', n: 1, o: 'Un seul trait pour dire un.' },
    { c: '二', p: 'èr', t: 4, s: 'deux', le: 'le deux', aide: 'eur', n: 2, o: 'Deux traits pour dire deux.' },
    { c: '三', p: 'sān', t: 1, s: 'trois', le: 'le trois', aide: 'sane', n: 3, o: 'Trois traits pour dire trois.' },
    { c: '四', p: 'sì', t: 4, s: 'quatre', le: 'le quatre', aide: 'sseu', n: 5 },
    { c: '五', p: 'wǔ', t: 3, s: 'cinq', le: 'le cinq', aide: 'ou', n: 4 },
    { c: '六', p: 'liù', t: 4, s: 'six', le: 'le six', aide: 'liou', n: 4 },
    { c: '七', p: 'qī', t: 1, s: 'sept', le: 'le sept', aide: 'tchi', n: 2 },
    { c: '八', p: 'bā', t: 1, s: 'huit', le: 'le huit', aide: 'ba', n: 2 },
    { c: '九', p: 'jiǔ', t: 3, s: 'neuf', le: 'le neuf', aide: 'djiou', n: 2 },
    { c: '十', p: 'shí', t: 2, s: 'dix', le: 'le dix', aide: 'cheu', n: 2 },
    // la nature
    { c: '人', p: 'rén', t: 2, s: 'personne', le: 'la personne', aide: 'jenn', n: 2, o: 'Une personne vue de côté, qui marche.', img: 'ren' },
    { c: '口', p: 'kǒu', t: 3, s: 'bouche', le: 'la bouche', aide: 'ko-ou', n: 3, o: 'Une bouche grande ouverte.', img: 'kou' },
    { c: '日', p: 'rì', t: 4, s: 'soleil', le: 'le soleil', aide: 'jeu', n: 4, o: 'Le soleil : un rond avec un point, devenu carré.', img: 'ri' },
    { c: '月', p: 'yuè', t: 4, s: 'lune', le: 'la lune', aide: 'yué', n: 4, o: 'Un croissant de lune.', img: 'yue' },
    { c: '山', p: 'shān', t: 1, s: 'montagne', le: 'la montagne', aide: 'chane', n: 3, o: 'Trois sommets de montagne.', img: 'shan' },
    { c: '水', p: 'shuǐ', t: 3, s: 'eau', le: 'l’eau', aide: 'chouei', n: 4, o: 'Une rivière qui coule, avec ses remous.', img: 'shui' },
    { c: '火', p: 'huǒ', t: 3, s: 'feu', le: 'le feu', aide: 'houo', n: 4, o: 'Des flammes qui montent.', img: 'huo' },
    { c: '木', p: 'mù', t: 4, s: 'arbre', le: 'l’arbre', aide: 'mou', n: 4, o: 'Un arbre : le tronc, les branches et les racines.', img: 'mu' },
    { c: '土', p: 'tǔ', t: 3, s: 'terre', le: 'la terre', aide: 'tou', n: 3 },
    { c: '天', p: 'tiān', t: 1, s: 'ciel', le: 'le ciel', aide: 'tiène', n: 4 },
    // taille et position
    { c: '大', p: 'dà', t: 4, s: 'grand', le: 'le mot « grand »', aide: 'da', n: 3, o: 'Une personne qui écarte grand les bras.' },
    { c: '小', p: 'xiǎo', t: 3, s: 'petit', le: 'le mot « petit »', aide: 'siao', n: 3 },
    { c: '上', p: 'shàng', t: 4, s: 'dessus', le: 'le mot « dessus »', aide: 'chang', n: 3, o: 'Un signe au-dessus de la ligne.' },
    { c: '下', p: 'xià', t: 4, s: 'dessous', le: 'le mot « dessous »', aide: 'sia', n: 3, o: 'Un signe en dessous de la ligne.' },
    { c: '中', p: 'zhōng', t: 1, s: 'milieu', le: 'le milieu', aide: 'djong', n: 4 },
    // la famille et le corps
    { c: '女', p: 'nǚ', t: 3, s: 'femme', le: 'la femme', aide: 'nu', n: 3 },
    { c: '子', p: 'zǐ', t: 3, s: 'enfant', le: 'l’enfant', aide: 'dzeu', n: 3 },
    { c: '手', p: 'shǒu', t: 3, s: 'main', le: 'la main', aide: 'cho-ou', n: 4 },
    { c: '目', p: 'mù', t: 4, s: 'œil', le: 'l’œil', aide: 'mou', n: 5, o: 'Un œil, dessiné debout.' },
    { c: '耳', p: 'ěr', t: 3, s: 'oreille', le: 'l’oreille', aide: 'eur', n: 6 },
    // animaux et choses
    { c: '马', p: 'mǎ', t: 3, s: 'cheval', le: 'le cheval', aide: 'ma', n: 3 },
    { c: '牛', p: 'niú', t: 2, s: 'vache', le: 'la vache', aide: 'niou', n: 4 },
    { c: '羊', p: 'yáng', t: 2, s: 'mouton', le: 'le mouton', aide: 'yang', n: 6, o: 'Une tête de mouton avec ses deux cornes.' },
    { c: '鱼', p: 'yú', t: 2, s: 'poisson', le: 'le poisson', aide: 'yu', n: 8 },
    { c: '鸟', p: 'niǎo', t: 3, s: 'oiseau', le: 'l’oiseau', aide: 'niao', n: 5 },
    { c: '门', p: 'mén', t: 2, s: 'porte', le: 'la porte', aide: 'menn', n: 3 },
    { c: '米', p: 'mǐ', t: 3, s: 'riz', le: 'le riz', aide: 'mi', n: 6 },
    { c: '云', p: 'yún', t: 2, s: 'nuage', le: 'le nuage', aide: 'yunn', n: 4 },
    { c: '雨', p: 'yǔ', t: 3, s: 'pluie', le: 'la pluie', aide: 'yu', n: 8, o: 'Des gouttes qui tombent du ciel.' },
    { c: '田', p: 'tián', t: 2, s: 'champ', le: 'le champ', aide: 'tiène', n: 5, o: 'Des champs séparés par des chemins.' },
    // pour les mots
    { c: '你', p: 'nǐ', t: 3, s: 'toi', le: 'le mot « toi »', aide: 'ni', n: 7 },
    { c: '好', p: 'hǎo', t: 3, s: 'bon, bien', le: 'le mot « bien »', aide: 'hao', n: 6, o: 'Une femme 女 et son enfant 子, côte à côte.' },
    { c: '国', p: 'guó', t: 2, s: 'pays', le: 'le pays', aide: 'gouo', n: 8 },
    { c: '朋', p: 'péng', t: 2, s: 'ami', le: 'l’ami', aide: 'peung', n: 8 },
    { c: '友', p: 'yǒu', t: 3, s: 'ami', le: 'l’ami', aide: 'yo-ou', n: 4 },
    { c: '谢', p: 'xiè', t: 4, s: 'remercier', le: 'le mot « merci »', aide: 'sié', n: 12 },
    { c: '妈', p: 'mā', t: 1, s: 'maman', le: 'maman', aide: 'ma', n: 6, o: 'À gauche 女, la femme ; à droite 马, qui donne le son « ma ».' },
    { c: '爸', p: 'bà', t: 4, s: 'papa', le: 'papa', aide: 'ba', n: 8 },
    // encore quelques-uns
    { c: '王', p: 'wáng', t: 2, s: 'roi', le: 'le roi', aide: 'ouang', n: 4 },
    { c: '白', p: 'bái', t: 2, s: 'blanc', le: 'le mot « blanc »', aide: 'baï', n: 5 },
    { c: '心', p: 'xīn', t: 1, s: 'cœur', le: 'le cœur', aide: 'sine', n: 4 },
    { c: '石', p: 'shí', t: 2, s: 'pierre', le: 'la pierre', aide: 'cheu', n: 5 },
    { c: '竹', p: 'zhú', t: 2, s: 'bambou', le: 'le bambou', aide: 'djou', n: 6, o: 'Deux tiges de bambou avec leurs feuilles.' },
    { c: '虫', p: 'chóng', t: 2, s: 'insecte', le: 'l’insecte', aide: 'tchong', n: 6 },
    { c: '车', p: 'chē', t: 1, s: 'voiture', le: 'la voiture', aide: 'tcheu', n: 4 },
    { c: '花', p: 'huā', t: 1, s: 'fleur', le: 'la fleur', aide: 'houa', n: 7 },
    { c: '我', p: 'wǒ', t: 3, s: 'moi, je', le: 'le mot « moi »', aide: 'ouo', n: 7 },
    { c: '爱', p: 'ài', t: 4, s: 'aimer', le: 'le mot « aimer »', aide: 'aï', n: 10 },
    { c: '熊', p: 'xióng', t: 2, s: 'ours', le: 'l’ours', aide: 'siong', n: 14 },
    { c: '猫', p: 'māo', t: 1, s: 'chat', le: 'le chat', aide: 'mao', n: 11 }
  ];

  // Les mots : m, pinyin (ton neutre sans accent), sens, et comment il est fait.
  // oral : ce qu'on entend quand deux tons creux se suivent (le premier devient montant ; le pinyin, lui, ne change pas à l'écrit).
  var MOTS = {
    '火山': { p: 'huǒshān', s: 'le volcan', de: 'feu + montagne', aide: 'houo-chane' },
    '山水': { p: 'shānshuǐ', s: 'le paysage', de: 'montagne + eau', aide: 'chane-chouei' },
    '大人': { p: 'dàren', s: 'l’adulte', de: 'grand + personne', aide: 'da-jenn' },
    '大小': { p: 'dàxiǎo', s: 'la taille', de: 'grand + petit', aide: 'da-siao' },
    '水牛': { p: 'shuǐniú', s: 'le buffle', de: 'eau + vache', aide: 'chouei-niou' },
    '小鸟': { p: 'xiǎoniǎo', s: 'le petit oiseau', de: 'petit + oiseau', aide: 'siao-niao', oral: 'xiáo niǎo' },
    '木马': { p: 'mùmǎ', s: 'le cheval de bois', de: 'arbre (ici, du bois) + cheval', aide: 'mou-ma' },
    '大米': { p: 'dàmǐ', s: 'le riz', de: 'grand + riz', aide: 'da-mi' },
    '水田': { p: 'shuǐtián', s: 'la rizière', de: 'eau + champ', aide: 'chouei-tiène' },
    '白云': { p: 'báiyún', s: 'le nuage blanc', de: 'blanc + nuage', aide: 'baï-yunn' },
    '竹子': { p: 'zhúzi', s: 'le bambou', de: 'bambou + un petit 子 qui termine le mot', aide: 'djou-dzeu' },
    '小心': { p: 'xiǎoxīn', s: 'attention !', de: 'petit + cœur', aide: 'siao-sine' },
    '你好': { p: 'nǐ hǎo', s: 'bonjour', de: 'toi + bien', aide: 'ni hao', oral: 'ní hǎo' },
    '朋友': { p: 'péngyou', s: 'l’ami, l’amie', de: '朋 + 友, deux signes qui veulent dire «\u00a0ami\u00a0»', aide: 'peung-yo-ou' },
    '谢谢': { p: 'xièxie', s: 'merci', de: 'remercier, deux fois', aide: 'sié-sié' },
    '妈妈': { p: 'māma', s: 'maman', de: 'maman, deux fois', aide: 'ma-ma' },
    '爸爸': { p: 'bàba', s: 'papa', de: 'papa, deux fois', aide: 'ba-ba' },
    '我爱你': { p: 'wǒ ài nǐ', s: 'je t’aime', de: 'moi + aimer + toi', aide: 'ouo aï ni' },
    '中国': { p: 'Zhōngguó', s: 'la Chine', de: 'milieu + pays', aide: 'djong-gouo' },
    '火车': { p: 'huǒchē', s: 'le train', de: 'feu + voiture', aide: 'houo-tcheu' },
    '国王': { p: 'guówáng', s: 'le roi', de: 'pays + roi', aide: 'gouo-ouang' },
    '熊猫': { p: 'xióngmāo', s: 'le panda', de: 'ours + chat', aide: 'siong-mao' }
  };

  // Les huit traits de base, pris dans de vrais caractères des données : [caractère, numéro du trait].
  var GESTES = {
    heng: { nom: '横', p: 'héng', fr: 'le trait couché', dit: 'Le trait couché : de gauche à droite.', de: ['一', 0] },
    shu: { nom: '竖', p: 'shù', fr: 'le trait debout', dit: 'Le trait debout : de haut en bas.', de: ['十', 1] },
    pie: { nom: '撇', p: 'piě', fr: 'la glissade à gauche', dit: 'La glissade : elle descend vers la gauche.', de: ['人', 0] },
    na: { nom: '捺', p: 'nà', fr: 'la glissade à droite', dit: 'L’autre glissade : elle descend vers la droite.', de: ['人', 1] },
    dian: { nom: '点', p: 'diǎn', fr: 'le point', dit: 'Le point : une petite goutte d’encre.', de: ['六', 0] },
    ti: { nom: '提', p: 'tí', fr: 'le trait qui remonte', dit: 'Le trait qui remonte : vers la droite, en montant.', de: ['我', 3] },
    zhe: { nom: '折', p: 'zhé', fr: 'le coin', dit: 'Le coin : on va à droite, puis on tourne vers le bas.', de: ['口', 1] },
    gou: { nom: '钩', p: 'gōu', fr: 'le crochet', dit: 'Le crochet : on descend, et hop, un petit crochet.', de: ['小', 0] }
  };

  // Les règles d'ordre des traits, découvertes par l'exemple : dans c, lequel des traits a ou b vient d'abord ? (toujours a)
  var REGLES = {
    'haut-bas': { c: '三', a: 0, b: 2, titre: 'De haut en bas', dit: 'On commence en haut, on finit en bas.' },
    'gauche-droite': { c: '八', a: 0, b: 1, titre: 'De gauche à droite', dit: 'On commence à gauche, on finit à droite.' },
    'couche-debout': { c: '十', a: 0, b: 1, titre: 'Le couché avant le debout', dit: 'Quand deux traits se croisent, le trait couché passe presque toujours d’abord.' },
    'dehors-dedans': { c: '月', a: 1, b: 2, titre: 'L’extérieur avant l’intérieur', dit: 'On construit la maison avant de la remplir.' },
    'porte': { c: '日', a: 2, b: 3, titre: 'On ferme la porte en dernier', dit: 'On entre dans la maison, et on ferme la porte en dernier.' },
    'milieu': { c: '小', a: 0, b: 1, titre: 'Le milieu avant les côtés', dit: 'Ici, le grand trait du milieu d’abord, puis les deux côtés. Pour le feu, c’est le contraire : le milieu vient après.' }
  };

  var TONS = [null,
    { nom: 'plat', dit: 'Le premier ton est plat : la voix reste en haut, comme si tu chantais une note.', ex: 'mā', sens: 'maman' },
    { nom: 'montant', dit: 'Le deuxième ton monte, comme quand tu demandes : quoi ?', ex: 'má', sens: 'le chanvre' },
    { nom: 'creux', dit: 'Le troisième ton descend puis remonte, comme une vallée.', ex: 'mǎ', sens: 'le cheval' },
    { nom: 'descendant', dit: 'Le quatrième ton tombe d’un coup, comme quand tu dis : non !', ex: 'mà', sens: 'gronder' }
  ];

  // Les étapes. gestes : traits de base ; neufs : caractères nouveaux ; regles : placées juste avant leur caractère.
  var ETAPES = {
    '4': [
      { id: 'gestes1', titre: 'Les gestes du pinceau', sous: 'couché, debout, glissades', signe: '十', gestes: ['heng', 'shu', 'pie', 'na'] },
      { id: 'gestes2', titre: 'Encore des gestes', sous: 'point, coin, crochet', signe: '小', gestes: ['dian', 'ti', 'zhe', 'gou'] },
      { id: 'un-deux-trois', titre: 'Un, deux, trois', sous: '一 二 三', signe: '三', neufs: ['一', '二', '三'] },
      { id: 'dix', titre: 'Dix et le bonhomme', sous: '十 人', signe: '人', neufs: ['十', '人'] },
      { id: 'grand', titre: 'Grand et petit', sous: '大 小', signe: '大', neufs: ['大', '小'] },
      { id: 'montagne', titre: 'La montagne', sous: '山 口', signe: '山', neufs: ['山', '口'] },
      { id: 'soleil', titre: 'Le soleil et la lune', sous: '日 月', signe: '日', neufs: ['日', '月'] },
      { id: 'arbre', titre: 'L’arbre et la terre', sous: '木 土', signe: '木', neufs: ['木', '土'] },
      { id: 'feu', titre: 'Le feu et l’eau', sous: '火 水', signe: '火', neufs: ['火', '水'] },
      { id: 'ciel', titre: 'Le ciel', sous: '天 上 下', signe: '天', neufs: ['天', '上', '下'] },
      { id: 'champ', titre: 'Au milieu du champ', sous: '中 田', signe: '田', neufs: ['中', '田'] },
      { id: 'rouleau', titre: 'Le grand rouleau', sous: 'tout ce que tu sais déjà', signe: '月', revus: ['人', '大', '山', '口', '日', '月', '木', '十'] }
    ],
    '7': [
      { id: 'gestes1', titre: 'Les gestes du pinceau', sous: '横 竖 撇 捺 et 一 二 三', signe: '三', gestes: ['heng', 'shu', 'pie', 'na'], neufs: ['一', '二', '三'], regles: { '三': 'haut-bas' } },
      { id: 'gestes2', titre: 'Le pinceau danse', sous: '点 提 折 钩 et 十 人 八', signe: '十', gestes: ['dian', 'ti', 'zhe', 'gou'], neufs: ['十', '人', '八'], regles: { '十': 'couche-debout', '八': 'gauche-droite' } },
      { id: 'nombres', titre: 'Compter jusqu’à dix', sous: '四 五 六 七 九', signe: '五', neufs: ['四', '五', '六', '七', '九'] },
      { id: 'tons', titre: 'Les quatre tons', sous: 'la musique du chinois', signe: '口', tons: true, neufs: ['口', '日', '月'], regles: { '日': 'porte', '月': 'dehors-dedans' } },
      { id: 'nature', titre: 'L’encre de la nature', sous: '山 水 火 木 土', signe: '山', neufs: ['山', '水', '火', '木', '土'], mots: ['火山', '山水'] },
      { id: 'taille', titre: 'Grand, petit, dessus, dessous', sous: '天 大 小 上 下', signe: '大', neufs: ['天', '大', '小', '上', '下'], regles: { '小': 'milieu' }, mots: ['大人', '大小'] },
      { id: 'corps', titre: 'La famille et le corps', sous: '女 子 好 手 目 耳', signe: '手', neufs: ['女', '子', '好', '手', '目', '耳'] },
      { id: 'animaux', titre: 'Les animaux', sous: '马 牛 羊 鱼 鸟 虫', signe: '马', neufs: ['马', '牛', '羊', '鱼', '鸟', '虫'], mots: ['水牛', '小鸟', '木马'] },
      { id: 'champs', titre: 'La pluie sur les champs', sous: '门 米 云 雨 田', signe: '雨', neufs: ['门', '米', '云', '雨', '田'], mots: ['大米', '水田'] },
      { id: 'jardin', titre: 'Le jardin de bambous', sous: '白 石 竹 花 心', signe: '竹', neufs: ['白', '石', '竹', '花', '心'], mots: ['白云', '竹子', '小心'] },
      { id: 'mots-doux', titre: 'Bonjour, merci', sous: '你好 朋友 谢谢', signe: '你', neufs: ['你', '朋', '友', '谢'], mots: ['你好', '朋友', '谢谢'] },
      { id: 'famille', titre: 'Je t’aime', sous: '妈妈 爸爸 我爱你', signe: '爱', neufs: ['妈', '爸', '我', '爱'], mots: ['妈妈', '爸爸', '我爱你'] },
      { id: 'chine', titre: 'Le pays du milieu', sous: '中国 火车 国王', signe: '国', neufs: ['中', '国', '王', '车'], mots: ['中国', '火车', '国王'] },
      { id: 'panda', titre: 'Le secret du panda', sous: '熊猫', signe: '熊', neufs: ['熊', '猫'], mots: ['熊猫'], defi: 4 }
    ]
  };

  // Petits dessins d'origine (pour 山 日 月 木 人 口 火 水), à l'encre, dans un carré de 100.
  var DESSINS = {
    shan: '<path d="M8 84 30 44l10 16 12-38 14 40 8-14 18 36z" fill="#3a4a4e" opacity=".85"/><path d="M52 22l5 15-9 2z" fill="#f4ecd9" opacity=".8"/>',
    ri: '<circle cx="50" cy="50" r="27" fill="#c8372d"/><circle cx="50" cy="50" r="38" fill="none" stroke="#c8372d" stroke-width="3" stroke-dasharray="3 12" stroke-linecap="round"/>',
    yue: '<path d="M62 12a40 40 0 1 0 0 76a31 31 0 0 1 0-76z" fill="#d9b44a"/><circle cx="28" cy="22" r="2.500" fill="#d9b44a"/><circle cx="84" cy="64" r="2" fill="#d9b44a"/>',
    mu: '<path d="M50 92V40" stroke="#5a4634" stroke-width="7" stroke-linecap="round"/><path d="M50 60 28 44M50 52l22-14M50 92 36 98M50 92l14 6" stroke="#5a4634" stroke-width="4" stroke-linecap="round" fill="none"/><circle cx="50" cy="30" r="22" fill="#5c8f6e"/><circle cx="30" cy="42" r="13" fill="#5c8f6e"/><circle cx="71" cy="40" r="14" fill="#5c8f6e"/>',
    ren: '<circle cx="46" cy="16" r="9" fill="#2a2725"/><path d="M46 26c-2 16-6 26-4 34M42 60 24 92M42 60l26 30M45 34 26 50M46 34l22 10" stroke="#2a2725" stroke-width="7" stroke-linecap="round" fill="none"/>',
    kou: '<path d="M14 44c6-22 66-22 72 0c2 30-14 42-36 42S12 74 14 44z" fill="#c8372d"/><path d="M26 46c8-8 40-8 48 0c0 18-10 26-24 26S26 64 26 46z" fill="#5a1f1a"/><path d="M38 66c6-6 18-6 24 0c-4 6-20 6-24 0z" fill="#e88a80"/>',
    huo: '<path d="M50 6c6 18 26 28 26 52a26 26 0 0 1-52 0c0-12 6-18 10-28c4 8 6 10 8 12c0-14 2-24 8-36z" fill="#c8372d"/><path d="M50 44c4 10 12 14 12 24a12 12 0 0 1-24 0c0-8 8-12 12-24z" fill="#e9b949"/>',
    shui: '<path d="M4 34c12-10 20 10 32 0s20 10 32 0 20 8 28 2M4 56c12-10 20 10 32 0s20 10 32 0 20 8 28 2M4 78c12-10 20 10 32 0s20 10 32 0 20 8 28 2" fill="none" stroke="#3f7f99" stroke-width="7" stroke-linecap="round"/>'
  };

  var index = {};
  CARACTERES.forEach(function (k) { index[k.c] = k; });
  var api = { CARACTERES: CARACTERES, CAR: index, MOTS: MOTS, GESTES: GESTES, REGLES: REGLES, TONS: TONS, ETAPES: ETAPES, DESSINS: DESSINS };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else window.LECONS = api;
})();
