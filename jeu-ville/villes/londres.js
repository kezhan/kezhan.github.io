/* London: the clock tower and its bell, the abbey, the bridge over the Thames, the great wheel, Nelson on his column. Here one drives on the left (gauche: true; the only reader is cote.js). Everything the game says about this city is here. Facts: outils-jeux/sources.md, « Curiopolis : London ». */
// One arrives on the north pavement of Bridge Street, facing the clock tower across the street (GR74: the mission is to cross it), and not on the bridge: its deck is an island for the feet (GR72: nobody could walk off it, at either end).
export default {
  nom: 'Londres', pays: 'Royaume-Uni', iso: 'gb', langues: ['en'], gauche: true, centre: [51.50345, -0.12425], arrivee: [51.50105, -0.125347], regard: [51.500896, -0.125191],
  dit: 'Big Ben, la Tamise, et les voitures à gauche', hop: 'Hop ! Londres. Ici, les voitures roulent à gauche.', portail: 'paris', credit: 'Terrain Tiles',
  drapeau: ['0 0 60 30', '<clipPath id="ukx"><path d="M30 15h30v15zv15H0zH0V0zV0h30z"/></clipPath><path d="M0 0v30h60V0z" fill="#012169"/><path d="M0 0l60 30m0-30L0 30" stroke="#fff" stroke-width="6"/><path d="M0 0l60 30m0-30L0 30" clip-path="url(#ukx)" stroke="#C8102E" stroke-width="4"/><path d="M30 0v30M0 15h60" stroke="#fff" stroke-width="10"/><path d="M30 0v30M0 15h60" stroke="#C8102E" stroke-width="6"/>'],
  // the clock tower: a tall shaft, the dial, the pointed roof
  dessin: '<path d="M23 58V22h18v36z" fill="#ead6b0" stroke="#1d2340" stroke-width="2.400" stroke-linejoin="round"/><path d="M21 22h22l-3-7H24z" fill="#8b8f9a" stroke="#1d2340" stroke-width="2.400" stroke-linejoin="round"/><path d="M26 15l6-11 6 11z" fill="#6b7280" stroke="#1d2340" stroke-width="2.400" stroke-linejoin="round"/><circle cx="32" cy="31" r="6.500" fill="#fff" stroke="#1d2340" stroke-width="2"/><path d="M32 27v4l3 2" fill="none" stroke="#1d2340" stroke-width="1.600" stroke-linecap="round"/><path d="M27 43v15M32 43v15M37 43v15" fill="none" stroke="#1d2340" stroke-width="1.200"/>',
  // the large map: [drawing, latitude, longitude, name, year, what to know, the 3D place to visit when there is one]
  monuments: [
    ['tour', 51.50071, -0.12457, 'La tour Elizabeth et Big Ben', 1859, 'La tour fait 96 mètres. Big Ben, ce n’est pas la tour : c’est sa grande cloche, qui pèse 13,7 tonnes. Elle a sonné pour la première fois le 11 juillet 1859.', ''],
    ['eglise', 51.4994, -0.12741, 'L’abbaye de Westminster', 1245, 'On y couronne les rois et les reines d’Angleterre depuis 1066. L’église d’aujourd’hui a été commencée en 1245.', ''],
    ['pont', 51.50086, -0.1218, 'Le pont de Westminster', 1862, 'Sept arches de fer, peintes en vert comme les sièges des députés, juste à côté.', ''],
    ['boule', 51.50334, -0.11968, 'La grande roue', 2000, 'L’« Œil de Londres » : 135 mètres de haut, 32 cabines, un tour en trente minutes.', ''],
    ['colonne', 51.50776, -0.12793, 'La colonne de Nelson', 1843, 'Près de 52 mètres de haut, bâtie de 1840 à 1843. Quatre lions gardent son pied.', '']],
  loin: [],
  // the panels in the street: a small true story where it happened. ou: latitude and longitude ; three answers, ok: the right one
  panneaux: {
    'lon-regard': { ou: [51.50088, -0.12595], t: 'Avant de traverser', q: 'Ici, les voitures roulent à gauche. Regarde la rue devant toi : de quel côté arrive la première voiture, quand tu veux traverser ?', c: ['De ma droite', 'De ma gauche', 'Des deux côtés en même temps'], ok: 0, r: 'De ta droite ! Les voitures roulent du côté gauche de la rue : la voie la plus proche de toi les amène donc par ta droite. Arrivé au milieu, c’est l’inverse : regarde à gauche. En France, on fait tout le contraire. Et partout, on regarde des deux côtés, et on écoute.' },
    'lon-bigben': { ou: [51.50082, -0.12494], t: 'Qui est Big Ben ?', q: '« Big Ben », c’est le nom…', c: ['De la grande cloche', 'De toute la tour', 'De l’horloger'], ok: 0, r: 'De la cloche qui sonne les heures ! Elle pèse 13,7 tonnes, et on l’a entendue pour la première fois le 11 juillet 1859. La tour, haute de 96 mètres, s’appelle la tour Elizabeth depuis 2012.' },
    'lon-pont': { ou: [51.50086, -0.12367], t: 'Un pont vert', q: 'Pourquoi le pont de Westminster est-il peint en vert ?', c: ['Comme les sièges des députés, juste à côté', 'Comme l’eau de la Tamise', 'Comme les arbres du parc voisin'], ok: 0, r: 'Le vert rappelle les sièges de la Chambre des communes, la partie du Parlement la plus proche du pont. Ouvert le 24 mai 1862, il a sept arches : c’est le pont de la Tamise qui en compte le plus.' },
    'lon-abbaye': { ou: [51.49987, -0.12735], t: 'Quarante couronnements', q: 'Depuis quand couronne-t-on les rois et les reines dans cette abbaye ?', c: ['Depuis 1066', 'Depuis 1245', 'Depuis 1859'], ok: 0, r: 'Depuis 1066 : Guillaume le Conquérant y a été couronné le jour de Noël. Charles III a été le quarantième souverain couronné ici. L’église que tu vois a été commencée en 1245, sous le roi Henri III.' },
    'lon-zebre': { ou: [51.50336, -0.1261], t: 'Le passage zébré', q: 'Les balises rondes qui brillent au bord des passages piétons portent le nom…', c: ['D’un ministre', 'D’un fabricant de lampes', 'D’une rue de Londres'], ok: 0, r: 'D’un ministre des Transports, Leslie Hore-Belisha : ces balises datent de 1934. Les bandes blanches sont arrivées plus tard : le premier passage « zébré » a été peint à Slough, près de Londres, le 31 octobre 1951.' },
    'lon-miles': { ou: [51.50552, -0.12595], t: 'Vingt quoi ?', q: 'Ici, un panneau « 20 » compte en miles à l’heure. Un mile fait environ 1,6 kilomètre. 20 miles à l’heure, c’est environ…', c: ['12 km/h', '32 km/h', '20 km/h'], ok: 1, r: '32 km/h : 20 fois 1,6. Dans ce jeu, le compteur de ta voiture est en kilomètres à l’heure : nous avons arrondi les panneaux à 30.' },
    'lon-savoir': { ou: [51.50732, -0.12641], t: 'Le Savoir', q: 'Pour conduire un taxi de Londres, il faut réussir un examen que l’on appelle…', c: ['« Le Savoir »', '« Le Permis »', '« La Carte »'], ok: 0, r: '« The Knowledge », le Savoir : il faut connaître par cœur 320 trajets, et les rues à moins de six miles de Charing Cross, tout près d’ici. Cet examen existe depuis 1865.' },
    'lon-nelson': { ou: [51.50741, -0.12793], t: 'Tout en haut, un amiral', q: 'Quelle hauteur fait la colonne de Nelson ?', c: ['Environ 25 mètres', 'Environ 52 mètres', 'Environ 96 mètres'], ok: 1, r: 'Presque 52 mètres : un peu plus de la moitié de la tour de l’horloge, qui en fait 96. On l’a bâtie de 1840 à 1843. À son pied, quatre lions montent la garde : ils sont de Landseer.' },
    'lon-roue': { ou: [51.50237, -0.11992], t: 'Une demi-heure en l’air', q: 'Combien de temps la grande roue met-elle pour faire un tour ?', c: ['3 minutes', '30 minutes', '3 heures'], ok: 1, r: 'Trente minutes ! Elle mesure 135 mètres de haut, et porte 32 cabines : une pour chacun des 32 arrondissements de Londres.' } },
  // the mission of London is one that one DOES (faire.js, GR74): carry Newton's apple across Bridge Street, by the island. Nothing is asked: whoever looks where the cars come from gets across.
  // The place is 55 m from the traffic lights of the Embankment: nearer, the cars that wait at the red light stand in a queue across the crossing, and the street is never empty.
  // ou: the middle of the street, where the island is drawn ; de: the pavement one starts from ; chez: where Newton waits ; droit: the place without an island, metres along the street (level 2) ; cloche: seconds before the bell (level 2). The boat is invented.
  faire: { sorte: 'traverser', qui: 'newton', nom: 'Newton', fait: 'londres-traverser', ou: [51.500978, -0.125233], de: [51.501049, -0.125231], chez: [51.500896, -0.125191], droit: 16,
    textes: {
      demande: 'Ma pomme ! Elle a roulé de l’autre côté de la rue, sous l’étoile dorée. Tu me la rapportes ? Traverse par les pas dorés.',
      deja: 'Merci encore pour ma pomme !',
      barre: 'Porte la pomme à Newton', barreRetour: 'Retourne d’où tu viens',
      prise0: 'La pomme de Newton ! Un grand traverse avec toi, main dans la main : c’est toujours comme ça. Regardez d’où viennent les voitures, puis des deux côtés.',
      prise: 'La pomme de Newton ! Il t’attend en face. Regarde d’où viennent les voitures, puis des deux côtés, et avance.',
      pari: 'Ma montre est prête ! Deux chemins pour m’apporter la pomme : tout droit, toute la rue d’un coup ; ou par l’îlot, plus loin, une moitié à la fois. Lequel sera le plus rapide ? Prends tout ton temps : ma montre ne presse personne.',
      pariIle: 'Je parie : par l’îlot', pariDroit: 'Je parie : tout droit',
      prise2: 'La montre tourne, sans te presser. Ici, on traverse toute la rue d’un coup. L’îlot est plus loin : recule pour y aller.',
      ile: 'Te voilà sur l’îlot, au milieu de la rue. Et maintenant, d’où viennent-elles ?', ileRetour: 'Te voilà sur l’îlot, au milieu de la rue. Et maintenant, d’où viennent-elles ?',
      arrive: 'Tu as traversé ! Va donner la pomme à Newton.',
      merciRetour: 'Ma pomme ! Merci. Maintenant, retourne d’où tu viens : l’étoile t’y attend. De ce côté-ci, d’où viendront les premières voitures ? À toi de le voir.', ouiRetour: 'J’y retourne',
      retour: 'De ce côté aussi, regarde d’où elles viennent, et des deux côtés, avant d’avancer.',
      merci2: 'Ma pomme ! Merci.', tDroit: 'Tout droit :', tIle: 'Par l’îlot :',
      proposer: 'Veux-tu essayer l’autre chemin, pour le retour ? Ma montre comptera encore, et rien ne presse.', autreChemin: 'J’essaie l’autre chemin', assez: 'J’ai fini',
      retour2: 'Ma montre t’attend : traverse par l’autre chemin, sous l’étoile, quand tu veux.',
      signe: 'Newton te fait signe, de l’autre côté.',
      fin0: 'Ma pomme ! Merci ! Tu as regardé d’où venaient les voitures, et des deux côtés.',
      fin1: 'Newton te fait signe, de l’autre côté. À l’aller comme au retour, les premières voitures venaient de ta droite, et au milieu, de ta gauche : ici, elles roulent à gauche.',
      fin2ile: 'Par l’îlot, c’est le plus souvent plus court, et toujours plus simple : un seul côté à la fois. Tout droit, il faut que les deux sens soient vides en même temps, et c’est rare.',
      fin2droit: 'Cette fois, tout droit a été plus rapide : les deux sens se sont vidés ensemble au bon moment, c’est de la chance. Par l’îlot, c’est le plus souvent plus court, et toujours plus simple : un seul côté à la fois.',
      fin2un: 'Par l’îlot, c’est le plus souvent plus court, et toujours plus simple : un seul côté à la fois. Tout droit, il faut que les deux sens soient vides en même temps, et c’est rare.',
      pariJuste: 'Ton pari était le bon.', pariFaux: 'Ton pari disait l’inverse : maintenant, tu l’as mesuré.',
      chezToi0: 'Ici, les premières voitures viennent de la droite. Chez toi, en France ou au Luxembourg, de la gauche. Partout, regarde des deux côtés, et traverse avec un grand.',
      chezToi: 'Ici, les premières voitures viennent de la droite. Chez toi, en France ou au Luxembourg, de la gauche. Partout, regarde des deux côtés, et avec un grand quand on est petit.'
    } },
  // where the names of the streets come from: r the names (as in londres-rues.json), q, c, ok, d what is told, p one step further
  rues: [
    { r: ['Westminster Bridge'], q: '« Bridge », en anglais, c’est…', c: ['Un pont', 'Une brique', 'Une bride'], ok: 0, d: 'Un pont ! « Westminster Bridge », c’est le pont de Westminster.', p: 'En anglais, le nom vient d’abord, et la chose après : « Westminster Bridge », « Parliament Square », « Downing Street ».' }]
};
