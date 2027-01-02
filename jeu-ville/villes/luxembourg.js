/* Luxembourg, the old town. One city = one small file like this one, named in liste.js. Its monuments, panels and street stories are older than this file: they are in monuments.js, histoire.js and histoires-rues.js. */
export default {
  nom: 'Luxembourg', pays: 'Luxembourg', iso: 'lu', langues: ['lb', 'fr', 'de'], gauche: false, centre: [49.61065, 6.13025],
  dit: 'des ponts et des rochers', hop: 'Hop ! Luxembourg. Attention à la marche : elle fait cinquante mètres.', portail: 'paris',
  drapeau: ['0 0 10 6', '<path fill="#00A3E0" d="M0 3h10v3H0z"/><path fill="#EF3340" d="M0 0h10v3H0z"/><path fill="#fff" d="M0 2h10v2H0z"/>'],
  // The mission one does (faire2.js, « rampe »): a pushchair must go up a terrace ; the ramp gets longer, and gentler, as one walks away. On the flat square of the Knuedler ; places in the game's metres
  faire: { sorte: 'rampe', qui: 'newton', nom: 'Newton', fait: 'luxembourg-rampe', ici: [-13, 23], vers: [1, 0], chez: [-6, 29],
    textes: {
      demande: 'Cette ville est bâtie sur un rocher : partout il faut monter et descendre. Avec une poussette, pas d’escalier ! Il faut une rampe. Monte sur le rond jaune : la rampe part du haut du mur et arrive à tes pieds.',
      deja: 'Pour monter sans escalier, il faut de la longueur : plus la rampe est longue, plus elle est douce.',
      barre: 'Monte la poussette',
      recule0: 'Tire le rond vers le bas : tu recules, la rampe s’allonge et devient plus douce. Quand elle est verte, avance vers le mur : tu pousses la poussette.',
      recule: 'La poussette monte si la rampe fait 10 mètres de long pour 1 mètre de haut. Tire le rond vers le bas pour reculer : la rampe s’allonge. Puis avance vers le mur pour pousser.',
      recule2: 'Ce mur est plus haut. Recule encore, puis reviens pousser.',
      raide: 'Trop raide ! Hauteur, en mètres :', raide2: 'Longueur de ta rampe, en mètres :', raide0: 'La poussette redescend. Recule plus loin !', raide3: 'La poussette redescend. Il faut 10 de long pour 1 de haut : recule plus loin.',
      merci1: 'La poussette est en haut ! 2 mètres de haut, 20 de long. Le mur suivant fait 3 mètres.', oui1: 'Je monte le suivant',
      fin0: 'La poussette est en haut ! Une rampe courte est raide. Une rampe longue est douce : il faut de la longueur pour monter.',
      fin1: '3 mètres de haut, 30 de long : quand le mur est plus haut, la rampe doit être plus longue. La pente, c’est la hauteur divisée par la longueur.',
      chezToi: 'Chez toi, cherche une rampe pour les fauteuils roulants : est-elle longue ?',
      pari: 'Pour un mur de 1 mètre et demi, la rampe doit faire 15 mètres. Ce mur-ci est deux fois plus haut : 3 mètres. Quelle longueur pour sa rampe ? Fais ton pari.',
      p0: '15 mètres, pareil', p1: '30 mètres, le double', p2: '60 mètres, quatre fois',
      mesure: 'Ta rampe monte de 3 mètres, sur une longueur en mètres de :', pour: 'Pour 1 mètre de haut, elle avance, en mètres, de :',
      pariJuste: 'Ton pari était le bon.', pariFaux: 'Ton pari disait autre chose.',
      sens: 'La pente, c’est la hauteur divisée par la longueur. Deux fois plus haut avec la même pente : deux fois plus long. En ville, regarde les chemins qui descendent vers la vallée : vont-ils tout droit ?' } },
  // the Adolphe bridge
  dessin: '<path d="M2 50h60v8H2z" fill="#7fae5c"/><path d="M2 22h60v30H2z" fill="#e8d2a6"/><path d="M14 52c0-34 36-34 36 0z" fill="#9ad0ee"/><path d="M14 52c0-34 36-34 36 0" fill="none" stroke="#1d2340" stroke-width="2.6"/><path d="M5 52V38c0-6 6-6 6 0v14zM53 52V38c0-6 6-6 6 0v14z" fill="#9ad0ee" stroke="#1d2340" stroke-width="2"/><path d="M2 22h60" stroke="#1d2340" stroke-width="3" stroke-linecap="round"/><path d="M6 21v-5M16 21v-5M26 21v-5M38 21v-5M48 21v-5M58 21v-5M4 16h56" stroke="#1d2340" stroke-width="1.6"/>'
};
