/* Oslo: the white opera house whose roof one walks on, the fortress above the fjord, and the days that stretch in summer and shrink in winter. Everything the game says about this city is here. Facts: outils-jeux/sources.md, « Curiopolis : Oslo ». */
export default {
  nom: 'Oslo', pays: 'Norvège', iso: 'no', langues: ['no'], restes: ['no', 'no', 'en', 'fr'], gauche: false, centre: [59.90775, 10.748], regard: [59.90750, 10.75270],
  dit: 'les jours longs et les jours courts, au bord de la mer', hop: 'Hop ! Oslo. Ici, l’été, le jour n’en finit pas, et l’hiver, il est tout petit. Cherche pourquoi.', portail: 'paris', credit: 'Terrain Tiles',
  drapeau: ['0 0 22 16', '<path fill="#BA0C2F" d="M0 0h22v16H0z"/><path fill="#fff" d="M6 0h4v16H6zM0 6h22v4H0z"/><path fill="#00205B" d="M7 0h2v16H7zM0 7h22v2H0z"/>'],
  // the opera house: a white slope that rises from the water, and the glass hall above it
  dessin: '<path d="M4 50L40 26h18v24z" fill="#f6f6f2" stroke="#1d2340" stroke-width="2.400" stroke-linejoin="round"/><path d="M30 33V20h22v6" fill="#bcd9e8" stroke="#1d2340" stroke-width="2.400" stroke-linejoin="round"/><path d="M36 21v9M42 20v6M47 20v6" fill="none" stroke="#1d2340" stroke-width="1.600"/><path d="M3 56c4-3 7-3 11 0s7 3 11 0 7-3 11 0 7 3 11 0 7-3 12 0" fill="none" stroke="#2f7fb5" stroke-width="2.400" stroke-linecap="round"/>',
  // the large map: [drawing, latitude, longitude, name, year, what to know, the 3D place to visit when there is one]
  monuments: [
    ['musee', 59.90750, 10.75270, 'L’opéra d’Oslo', 2008, 'Un grand bâtiment blanc au bord de l’eau. Son toit de marbre descend en pente jusqu’au fjord : tout le monde peut y monter à pied, gratuitement.', ''],
    ['chateau', 59.90762, 10.73684, 'La forteresse d’Akershus', 1299, 'Une forteresse au-dessus du port. Le roi Håkon V l’a fait bâtir quand Oslo est devenue capitale, en 1299.', '']],
  loin: [],
  // the panels in the street: a small true story where it happened. ou: latitude and longitude ; three answers, ok: the right one
  panneaux: {
    'osl-toit': { ou: [59.90836, 10.75223], t: 'Un toit où l’on marche', q: 'Ce grand bâtiment prend beaucoup de place au bord de l’eau. Comment les architectes ont-ils rendu cette place aux promeneurs ?', c: ['On se promène sur son toit', 'On passe par un tunnel', 'On a agrandi la rue'], ok: 0, r: 'On se promène sur son toit ! Il commence au bord de l’eau et monte en pente, comme une colline blanche. C’est ouvert à tous, gratuitement. L’opéra a ouvert en 2008.', petits: { q: 'En vrai, le toit blanc de l’opéra descend jusqu’à l’eau, comme une colline. Que peut-on faire dessus ?', c: ['S’y promener', 'Y garer une voiture', 'Y planter des arbres'], ok: 0, r: 'S’y promener ! On monte à pied, tout doucement, jusqu’en haut.' } },
    'osl-fort': { ou: [59.90613, 10.73939], t: 'La forteresse', q: 'Le roi Håkon V a fait bâtir cette forteresse vers 1299, sur une pointe de terre au-dessus du port. Pourquoi là ?', c: ['Pour voir venir les bateaux', 'Pour être loin de l’eau', 'Pour être près des champs'], ok: 0, r: 'Pour voir venir les bateaux. D’en haut, on voit loin sur l’eau : un bateau ennemi ne peut pas entrer dans le port sans être vu.', petits: { q: 'On a bâti la forteresse en hauteur, près de l’eau. D’en haut, que voyait-on venir de loin ?', c: ['Les bateaux', 'Les trains', 'Les poissons'], ok: 0, r: 'Les bateaux ! D’en haut, on voit loin. On savait qui arrivait.' } },
    'osl-cri': { ou: [59.90631, 10.75517], t: 'Le musée d’un peintre', q: 'Edvard Munch a peint « Le Cri ». Dans son testament, il a donné toutes les œuvres qu’il avait gardées : des milliers ! À qui, à ton avis ?', c: ['À la ville d’Oslo', 'À un riche marchand', 'À ses voisins'], ok: 0, r: 'À la ville d’Oslo. C’est pour cela qu’il a ici un musée pour lui tout seul, de treize étages. Il a ouvert au bord de l’eau le 22 octobre 2021.', petits: { q: 'Dans ce musée, il y a les tableaux d’un seul peintre. Pourquoi faut-il un musée si haut ?', c: ['Il a fait beaucoup de tableaux', 'Ses tableaux sont tout petits', 'Il habitait tout en haut'], ok: 0, r: 'Il a fait beaucoup, beaucoup de tableaux et de dessins ! Il s’appelait Edvard Munch.' } },
    'osl-gare': { ou: [59.91003, 10.75148], t: 'Le prix de la paix', q: 'Alfred Nobel était suédois. Dans son testament, il demande que le prix de la paix soit choisi dans un autre pays que le sien. Lequel ?', c: ['La Norvège', 'La France', 'Le Danemark'], ok: 0, r: 'La Norvège : c’est pourquoi on remet ce prix ici, à Oslo, chaque 10 décembre, à la mairie. Les autres prix Nobel sont remis en Suède. Pourquoi a-t-il voulu cela ? Il ne l’a pas écrit, et personne ne le sait au juste.', petits: { q: 'Chaque année, à Oslo, on donne un prix à quelqu’un qui aide la paix. La paix, c’est quand…', c: ['On ne fait pas la guerre', 'On gagne la guerre', 'On prépare la guerre'], ok: 0, r: 'On ne fait pas la guerre. Ce prix s’appelle le prix Nobel de la paix.' } },
    // Three plates on the long days and the short days (they were the plates of a mission one read ; the mission is now one that one does: « faire », below).
    'osl-m1': { ou: [59.90506, 10.75279], t: 'La plaque de l’été', q: 'À Oslo, le jour le plus long de l’année tombe en juin. Le soleil reste dans le ciel presque 19 heures. Combien d’heures de nuit reste-t-il ?', c: ['Environ 5', 'Environ 12', 'Aucune'], ok: 0, r: 'Environ 5 : une journée a 24 heures, et 24 moins 19 font 5. En juin, presque 19 heures de jour.', petits: { q: 'À Oslo, en juin, le soleil reste très, très longtemps dans le ciel. Quand tu vas au lit, le soir…', c: ['Il fait encore jour', 'Il fait nuit noire', 'Le soleil se lève'], ok: 0, r: 'Il fait encore jour ! En juin, à Oslo, le jour est très long.' } },
    'osl-m2': { ou: [59.90902, 10.75125], t: 'La plaque de l’hiver', q: 'À Oslo, le jour le plus court de l’année tombe en décembre. Le soleil ne reste dans le ciel que 6 heures environ. Quand tu sors de l’école à 4 heures de l’après-midi…', c: ['Il fait déjà nuit', 'Le soleil est haut', 'Le soleil se lève'], ok: 0, r: 'Il fait déjà nuit ! Six heures de jour, c’est peu : le soleil se lève en milieu de matinée et se couche en milieu d’après-midi. En décembre, environ 6 heures de jour.', petits: { q: 'À Oslo, en décembre, le soleil se couche très tôt. Quand tu sors de l’école, l’après-midi…', c: ['Il fait déjà nuit', 'Le soleil est haut', 'Le soleil se lève'], ok: 0, r: 'Il fait déjà nuit ! En décembre, à Oslo, le jour est tout petit.' } },
    'osl-m3': { ou: [59.90635, 10.75290], t: 'La plaque de la mer', q: 'L’eau devant toi est un fjord : ici, la mer entre loin dans les terres. Un bateau part de ce quai. Peut-il aller jusqu’en France sans jamais passer sur la terre ?', c: ['Oui, par la mer', 'Non, le fjord est fermé au bout', 'Non, c’est une rivière'], ok: 0, r: 'Oui : un fjord est un bras de mer, ouvert à l’autre bout. Le bateau descend le fjord, arrive dans la mer, puis suit les côtes jusqu’en France.', petits: { q: 'Cette eau touche la mer, là-bas, très loin. Alors, un bateau peut partir d’ici et aller…', c: ['Sur la mer', 'Seulement jusqu’au pont', 'Nulle part'], ok: 0, r: 'Sur la mer ! Cette eau s’appelle un fjord : la mer entre dans la terre.' } } },
  // The mission of Oslo is one that one DOES (faire.js, GR74): at Galileo's clock, on the quay, one makes the day run and stops it when the lamp lights (or goes out), in December then in June.
  // ou: the clock ; vers: what one faces (the water) ; saisons: sunrise and sunset by the clock. The lengths of the days are those of sources.md (about 6 hours, almost 19 hours) ;
  // the hours are worked out from them around the middle of the day, not read (in June the clocks are on summer time). Galileo in Oslo, his clock and his notebook are invented.
  faire: { sorte: 'heures', qui: 'galilee', nom: 'Galilée', fait: 'oslo-heures', ou: [59.908407, 10.751959], vers: [59.908146, 10.75144], saisons: { decembre: [9.25, 15.25], juin: [4, 22.75] },
    textes: {
      demande: 'Je note dans mon carnet l’heure où les lampes s’allument. Viens à mon horloge, sous l’étoile : c’est toi qui feras tourner la journée.',
      deja: 'Merci ! Mon carnet est rempli. Décembre et juin : la même rue, pas la même lumière.',
      sallume: 'La lampe s’allume !',
      seteint: 'La lampe s’éteint !',
      barreDec: 'Décembre',
      barreJuin: 'Juin',
      bAllume: 'La lampe s’allume',
      bEteint: 'La lampe s’éteint',
      prise0: 'Pousse le rond vers le haut : la journée avance. Quand la lampe s’allume, appuie sur le bouton.',
      prise: 'Nous sommes en décembre, il est midi. Pousse le rond vers le haut : la journée avance. Tire-le : elle recule. Quand la lampe s’allume, arrête-toi et appuie sur le bouton.',
      prise2: 'Nous sommes en décembre, il est minuit. Pousse le rond vers le haut : la journée avance. Quand le jour se lève, la lampe s’éteint : arrête-toi et appuie sur le bouton.',
      tropTotAllume: 'La lampe est encore éteinte : il fait jour. Fais avancer la journée.',
      tropTardAllume: 'Elle est allumée depuis longtemps. Tire le rond vers le bas : reviens au moment où elle s’allume.',
      tropTotEteint: 'La lampe est encore allumée : il fait nuit. Fais avancer la journée.',
      tropTardEteint: 'Elle est éteinte depuis longtemps. Tire le rond vers le bas : reviens au moment où elle s’éteint.',
      commeDec: 'En décembre, elle était allumée à cette heure-ci. En juin, il fait encore grand jour : fais avancer la journée.',
      leveDec: 'En décembre, le jour se lève après 9 heures du matin. Continue : quand la lampe se rallume, appuie sur le bouton.',
      leveJuin: 'En juin, le jour se lève vers 4 heures du matin. Continue : quand la lampe se rallume, appuie sur le bouton.',
      fin0: 'Il n’est que 3 heures de l’après-midi : ce n’est même pas encore l’heure du goûter, et la lampe s’allume déjà ! En décembre, à Oslo, la nuit tombe très tôt. Et en été ? La plaque de l’été te le dira.',
      merci1: 'En décembre, la lampe s’allume vers 3 heures de l’après-midi. Et en juin ? Même rue, même horloge : cherche l’heure où elle s’allume.',
      oui: 'D’accord',
      plusTard: 'Six mois plus tard… Juin.',
      priseJuin: 'Nous sommes en juin, il est midi. Fais avancer la journée jusqu’à ce que la lampe s’allume.',
      priseJuin2: 'Nous sommes en juin, il est minuit. Cherche d’abord l’heure où la lampe s’éteint.',
      fin1: 'En décembre, la lampe s’allume vers 3 heures de l’après-midi. En juin, vers 11 heures du soir ! À Oslo, le jour d’été est très long, et le jour d’hiver tout petit.',
      merci2: 'En décembre, le jour se lève après 9 heures et la nuit tombe vers 3 heures de l’après-midi : 6 heures de jour environ. Et en juin, combien d’heures de jour ? Fais ton pari.',
      p6: '6 heures aussi',
      p12: '12 heures',
      p19: 'Presque 19 heures',
      fin2: 'En juin, le jour se lève vers 4 heures du matin et la nuit tombe vers 11 heures du soir : presque 19 heures de jour, contre 6 environ en décembre. Treize heures de plus !',
      pariJuste: 'Ton pari était le bon.',
      pariFaux: 'Ton pari disait moins : maintenant, tu l’as mesuré.',
      penche: 'La Terre est penchée : en juin, le nord penche vers le Soleil, et en décembre, il s’en détourne.',
      chezToi: 'Chez toi aussi, les jours d’été sont plus longs que les jours d’hiver : regarde à quelle heure la nuit tombe.' } },
  // where the names of the streets come from: r the names (as in oslo-rues.json), q, c, ok, d what is told, p one step further
  rues: [
    { r: ['Operagata'], q: 'Cette rue mène à un grand bâtiment blanc. Lequel ?', c: ['L’opéra', 'La mairie', 'La gare'], ok: 0, d: 'L’opéra ! Son toit blanc descend jusqu’à l’eau.', p: 'On peut monter dessus à pied.' }]
};
