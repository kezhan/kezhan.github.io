/* The Jardin d’Acclimatation: the children’s garden of the Bois de Boulogne, in Paris. Its real paths, its water, its pavilions, the little train; no car inside.
 * Everything the game says about this place is here. Facts: outils-jeux/sources.md, « Curiopolis : le Jardin d’Acclimatation » (read in search extracts only).
 * Not told here, on purpose: in the 19th century people from far away were shown in this garden like a curiosity. It is never a game or a joke; a sober word for the older ones would need a source read in full. */
export default {
  nom: 'Jardin d’Acclimatation', court: 'Le Jardin', pays: 'France', iso: 'fr', langues: ['fr', 'en'], restes: ['en', 'it', 'ja', 'es'], gauche: false, centre: [48.87814, 2.264672], regard: [48.87801, 2.26891],
  dit: 'des manèges, des animaux et un petit train', hop: 'Hop ! Le Jardin d’Acclimatation. Ici, pas de voitures : des allées, des animaux, des manèges et un petit train.', portail: 'paris', credit: 'Terrain Tiles',
  drapeau: ['0 0 3 2', '<path fill="#EC1920" d="M0 0h3v2H0z"/><path fill="#fff" d="M0 0h2v2H0z"/><path fill="#051440" d="M0 0h1v2H0z"/>'],
  // a merry-go-round: a striped roof, a flag, three horses on their poles
  dessin: '<path d="M32 6v8" stroke="#1d2340" stroke-width="2.600" stroke-linecap="round"/><path d="M32 6l9 3-9 3z" fill="#e2543b" stroke="#1d2340" stroke-width="1.600" stroke-linejoin="round"/><path d="M6 30L32 13l26 17z" fill="#f4f1ea" stroke="#1d2340" stroke-width="2.600" stroke-linejoin="round"/><path d="M19 30l13-17-4 17zM45 30L32 13l4 17z" fill="#e2543b"/><path d="M6 30L32 13l26 17z" fill="none" stroke="#1d2340" stroke-width="2.600" stroke-linejoin="round"/><path d="M6 30h52v5H6z" fill="#f0b429" stroke="#1d2340" stroke-width="2.600" stroke-linejoin="round"/><path d="M14 35v19M32 35v19M50 35v19" stroke="#1d2340" stroke-width="2"/><path d="M9 46c2-4 8-4 10 0l2-3 2 2-2 3v4h-3v-3h-5v3h-3zM27 44c2-4 8-4 10 0l2-3 2 2-2 3v4h-3v-3h-5v3h-3zM45 46c2-4 8-4 10 0l2-3 2 2-2 3v4h-3v-3h-5v3h-3z" fill="#8fc2e6" stroke="#1d2340" stroke-width="1.600" stroke-linejoin="round"/><path d="M4 56h56v4H4z" fill="#f4f1ea" stroke="#1d2340" stroke-width="2.600" stroke-linejoin="round"/>',
  // the large map: [drawing, latitude, longitude, name, year, what to know, the 3D place to visit when there is one]
  monuments: [
    ['dome', 48.87909, 2.26415, 'La Grande Volière', 1860, 'Une grande cage de verre et de fonte, dessinée par l’architecte Gabriel Davioud pour l’ouverture du jardin, en 1860. Des oiseaux venus de loin y vivent à l’abri.', ''],
    ['musee', 48.87802, 2.26888, 'La gare du petit train', 1878, 'Un premier petit train roule ici dès 1878. Ses rails sont écartés de 50 centimètres seulement. Il arrive de la porte Maillot, à travers le bois.', '']],
  loin: [
    ['arc', 48.87379, 2.29504, 'L’Arc de Triomphe', 1836, 'À deux kilomètres et demi vers l’est, au bout de l’avenue qui part de la porte Maillot.', '']],
  // the panels along the paths: a small true story where it happened. ou: latitude and longitude ; three answers, ok: the right one
  panneaux: {
    'jar-ouverture': { ou: [48.87816, 2.26948], t: 'Un jardin de 1860', q: 'Qui est venu ouvrir ce jardin, le 6 octobre 1860 ?', c: ['L’empereur Napoléon III', 'Le roi Louis-Philippe', 'Le président de la République'], ok: 0, r: 'L’empereur Napoléon III, avec l’impératrice Eugénie. Le jardin a plus de cent soixante ans : les grands-parents de tes grands-parents ont pu s’y promener.' },
    'jar-mot': { ou: [48.87812, 2.26839], t: 'Acclimater, quel drôle de mot !', q: 'Acclimater un animal, qu’est-ce que c’est ?', c: ['L’habituer à un nouveau climat', 'Lui apprendre des tours', 'Le soigner quand il est malade'], ok: 0, r: 'L’habituer à vivre sous un nouveau climat : dans « acclimater », on entend « climat ». En 1854, le savant Isidore Geoffroy Saint-Hilaire fonde une société pour faire venir de loin des animaux utiles. Ce jardin a été créé pour eux : on y voyait des lamas et des yacks.' },
    'jar-train': { ou: [48.87792, 2.26902], t: 'Le petit train', q: 'Au début, qui tirait les voitures du petit train ?', c: ['Des poneys', 'Une locomotive à vapeur', 'Des bœufs'], ok: 0, r: 'Des poneys ! Un premier petit train roule ici dès 1878. Ses rails sont écartés de 50 centimètres : presque trois fois moins que ceux d’un grand train. En 1910, des tracteurs remplacent les poneys.' },
    'jar-riviere': { ou: [48.87809, 2.26740], t: 'La Rivière enchantée', q: 'Depuis quand glisse-t-on en barque sur cette rivière ?', c: ['Depuis 1927', 'Depuis 1860', 'Depuis 1990'], ok: 0, r: 'Depuis 1927 : à peu près un siècle. Son mécanisme venait d’un autre parc, le Luna Park de la porte Maillot, juste à côté.' },
    'jar-voliere': { ou: [48.87897, 2.26426], t: 'Une cage de verre et de fonte', q: 'En quoi est bâtie la Grande Volière ?', c: ['En verre et en fonte', 'En bois et en grillage', 'En brique et en pierre'], ok: 0, r: 'En verre et en fonte, un fer que l’on coule dans un moule. L’architecte Gabriel Davioud l’a dessinée en 1860, pour l’ouverture du jardin. Les oiseaux y sont à l’abri du vent et du froid.' },
    'jar-ferme': { ou: [48.87933, 2.26142], t: 'La petite ferme', q: 'Qui vit à la petite ferme ?', c: ['Des chèvres naines', 'Des loups', 'Des singes'], ok: 0, r: 'Des chèvres naines ! Dans le jardin vivent aussi des moutons, des ânes, des cochons, des poules, des dindons, des lapins, des paons et des canards. Et des abeilles, dans leur rucher.' } },
  // The mission one does (faire2.js, « mener »): each boarder follows the child, who walks it to the place where it will thrive. The rock, the glasshouse and the tree are drawn by the kind ; places in the garden's metres
  faire: { sorte: 'mener', qui: 'galois', nom: 'Galois', fait: 'jardin-pensionnaires', ici: [303, 42], chez: [308, 34], lieux: { froid: [290, 52], chaud: [304, 58], murier: [318, 52] },
    textes: {
      demande: 'Acclimater, c’est donner à chacun, ici, ce qu’il avait chez lui. Des pensionnaires arrivent de loin. Monte sur le rond jaune : ils te suivront. Mène chacun là où il se plaira.',
      deja: 'Chacun a retrouvé ici un peu de chez lui : le froid de la montagne, la chaleur et les fleurs, les feuilles du mûrier.',
      barre: 'Mène chacun chez lui',
      alpaga0: 'Voici l’alpaga : il vient de très hautes montagnes, où il fait froid. Il te suit ! Mène-le sur le rocher enneigé, ou dans la serre aux fleurs : où se plaira-t-il ?',
      alpaga: 'Voici l’alpaga, des hautes montagnes : regarde sa laine épaisse. Il t’attend au rond jaune. Mène-le là où il se plaira.',
      lori: 'Le lori t’attend au rond jaune : un petit perroquet des pays chauds. Sa langue finit en pinceau, pour boire dans les fleurs. Va le chercher.',
      vers: 'Voici les vers à soie, sur leur chariot. Ils te suivent : mène-les là où tu as parié.',
      alpaga_bon: 'Il broute, bien au frais : comme dans sa montagne.',
      alpaga_chaud: 'Il halète et se couche : sous sa laine épaisse, il a trop chaud dans la serre. Emmène-le ailleurs.',
      alpaga_murier: 'Il ne reste pas là : il cherche le froid de sa montagne.',
      lori_bon: 'Il boit dans les fleurs, bien au chaud : comme dans son pays.',
      lori_froid: 'Il tremble et gonfle ses plumes : il vient de pays chauds. Emmène-le ailleurs.',
      lori_murier: 'Pas de fleurs sous cet arbre : il n’a rien à boire.',
      vers_bon: 'Ils mangent les feuilles du mûrier : c’est la seule feuille qui les fait grandir.',
      vers_froid: 'Ils ne touchent pas à l’herbe du rocher.',
      vers_chaud: 'Ils ne touchent pas aux fleurs.',
      merci1: 'L’alpaga a retrouvé le froid de sa montagne. Voici un autre pensionnaire : lui vient d’un pays chaud.', oui1: 'Je mène le suivant',
      fin0: 'L’alpaga vient de la haute montagne : ici, il lui faut du frais. Acclimater, c’est donner à chacun ce qu’il avait chez lui.',
      fin1: 'Le froid pour l’alpaga des montagnes, la chaleur et les fleurs pour le lori. Acclimater, c’est donner à chacun, ici, ce qu’il avait chez lui.',
      chezToi: 'Chez toi, regarde une plante : d’où vient-elle, et que lui faut-il ?',
      pari: 'Trois pensionnaires : des vers à soie, un alpaga et un lori. Commençons par les vers à soie. Où mangeront-ils ? Fais ton pari.',
      p0: 'Sur le rocher, dans l’herbe', p1: 'Dans la serre, parmi les fleurs', p2: 'Sous le mûrier',
      mesure: 'Pour nourrir les vers à soie, tu as essayé un nombre d’endroits égal à :', seul: 'Ils n’ont mangé que sous le mûrier.',
      pariJuste: 'Ton pari était le bon.', pariFaux: 'Ton pari disait autre chose.',
      sens: 'Autrefois, ce jardin élevait des vers à soie : il lui fallait donc des mûriers. Acclimater, c’est donner à chacun, ici, ce qu’il avait chez lui.' } },
  rues: [],
  // what lives and moves in the garden (parc.js): the animals, where they are, how many ; the little train runs on the track of the map
  parc: { animaux: [
    { sorte: 'chevre', ou: [48.87929, 2.26150], r: 9, n: 4 }, { sorte: 'mouton', ou: [48.87920, 2.26109], r: 8, n: 3 }, { sorte: 'ane', ou: [48.87949, 2.26175], r: 7, n: 2 },
    { sorte: 'alpaga', ou: [48.87908, 2.26208], r: 7, n: 2 }, { sorte: 'poule', ou: [48.87958, 2.26131], r: 5, n: 4 }, { sorte: 'paon', ou: [48.87760, 2.26440], r: 14, n: 2 }, { sorte: 'canard', ou: [48.87798, 2.26317], r: 8, n: 3 }, { sorte: 'poney', ou: [48.87850, 2.26109], r: 9, n: 3 }] }
};
