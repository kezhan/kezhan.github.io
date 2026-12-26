// La série difficile du volcan : mesures et enchaînements de causes. Les calculs, puis les six missions (deux étapes de trois).
// Pas propres à cette série : regle (un curseur et un bouton), cartes (toucher les événements dans l'ordre où ils se causent),
// chrono (mesurer un temps ; la question de calcul qui suit part de cette mesure). verifier.js recalcule tout avec d'autres formules.
const ILE = { vue: 'ile', coupe: false, niveau: 1, eruption: 'repos', coulees: 0, deltas: 0, animaux: false };
const COUPE = { ...ILE, coupe: true, niveau: .06, eruption: null };
const nb = x => String(Math.round(x * 100) / 100).replace('.', ',').replace(/\B(?=(\d{3})+$)/g, '\u202f');
const compare = (v, but) => v < but ? -1 : v > but ? 1 : 0;
const c = (txt, bonne, ...autres) => ({ t: 'choix', txt, options: [{ l: bonne[0], ok: true, oui: bonne[1] }, ...autres.map(a => ({ l: a[0], aide: a[1] }))] });

export const CALCUL = {
  pression: metres => metres / 4,                 // 4 mètres de roche pèsent autant que tout l'air au-dessus de nous
  chaleur: km => 15 + 30 * km,                    // 15 °C dehors, puis 30 °C de plus par kilomètre
  temps: (distance, vitesse) => distance / vitesse,
  ecart: annees => annees * 2.5                   // centimètres
};

export const ETAPES9 = [{ nom: 'Le volcan mesuré' }, { nom: 'La Terre mesurée' }];
export const M9 = [
  { titre: 'La pression du magma', ico: 'monte', pas: [
    { t: 'regle', scene: COUPE, effet: 'profondeur', nom: 'Profondeur', unite: ' m', min: 200, max: 2000, pas: 100, val: 200, bouton: 'Vérifier', bon: [1200],
      txt: 'Sous terre, 4 mètres de roche appuient autant que tout l’air au-dessus de nous. À quelle profondeur appuient-elles 300 fois plus que l’air ?', juge: v => compare(v, 1200),
      moins: v => `À ${nb(v)} m, la roche appuie ${nb(CALCUL.pression(v))} fois plus que l’air. Descends encore.`, plus: v => `À ${nb(v)} m, c’est déjà ${nb(CALCUL.pression(v))} fois plus que l’air. Remonte un peu.`, oui: 'Oui ! 300 × 4 = 1 200 mètres. Là-dessous, les gaz du magma sont serrés comme dans une bouteille de soda fermée.' },
    c('Une bulle de gaz de 1 cm³ remonte de là jusqu’à la surface. La roche appuie 300 fois moins : la bulle devient 300 fois plus grosse. Quel est son volume ?',
      ['300 cm³, un grand verre', 'Oui ! Et il y a des milliards de bulles : voilà ce qui fait jaillir le magma.'],
      ['301 cm³', 'Tu as additionné. « 300 fois plus gros », c’est une multiplication.'],
      ['1 cm³, comme au départ', 'Quand on appuie moins sur un gaz, il prend plus de place. Pense au bouchon du soda !']),
    { t: 'cartes', scene: { niveau: .06 }, txt: 'Pourquoi le volcan explose-t-il ? Touche les événements dans l’ordre.', cartes: [
      { l: 'Le magma monte dans la cheminée', scene: { niveau: .45 }, aide: 'Au départ, tout est calme au fond. Qu’est-ce qui se met à bouger ?' },
      { l: 'La roche appuie de moins en moins sur lui', scene: { niveau: .6 }, aide: 'Le magma est plus haut : il y a moins de roche au-dessus de lui. Qu’est-ce que cela change ?' },
      { l: 'Ses bulles de gaz grossissent', scene: { niveau: .8 }, aide: 'On appuie moins sur le magma. Que font alors les gaz qu’il contient ?' },
      { l: 'La mousse brûlante jaillit du cratère', scene: { niveau: 1, eruption: 'explosive' }, aide: 'Les bulles prennent toute la place. Où le magma peut-il aller ?' }
    ], oui: 'Exactement comme un soda secoué qu’on ouvre d’un coup !' }
  ] },
  { titre: 'La vitesse de la lave', ico: 'chaud', pas: [
    { t: 'chrono', genre: 'lave', scene: { ...ILE, cam: 'rivage' }, durees: [6, 8, 10, 12], unite: ' h', bouton: 'Elle touche la mer !',
      txt: 'Mesure la coulée ! Une seconde du jeu vaut une heure. Touche Départ, puis arrête l’horloge quand la lave touche la mer.',
      moins: 'Trop tôt : la lave n’avait pas encore touché la mer. On recommence !', plus: 'Trop tard : la lave était déjà dans la mer. On recommence !',
      question: h => c(`La coulée a parcouru 6 000 mètres en ${h} heures. Quelle est sa vitesse ?`,
        [`${nb(6000 / h)} mètres par heure`, `Oui : 6 000 ÷ ${h} = ${nb(6000 / h)}. Une personne marche à 4 000 mètres par heure : on a le temps de s’éloigner.`],
        [`${nb(6000 * h)} mètres par heure`, `Tu as multiplié. En une heure, la lave fait ${h} fois moins de chemin qu’en ${h} heures.`],
        [`${nb(6000 - h)} mètres par heure`, 'On n’enlève pas des heures à des mètres. Partage plutôt le chemin entre les heures.']) },
    { t: 'regle', nom: 'Temps', unite: ' h', min: 1, max: 30, pas: 1, val: 5, bouton: 'Vérifier', bon: [15],
      txt: 'Un village est à 3 kilomètres. Une autre coulée avance de 200 mètres par heure. Dans combien d’heures arrivera-t-elle ?', juge: v => compare(v, 15),
      moins: v => `En ${v} h, la lave avance de ${nb(v * 200)} mètres. Le village est à 3 000 mètres.`, plus: v => `En ${v} h, la lave aurait avancé de ${nb(v * 200)} mètres : elle a déjà dépassé le village, à 3 000 mètres.`, oui: 'Oui : 15 × 200 = 3 000 mètres. Quinze heures pour mettre tout le monde à l’abri !' },
    { t: 'cartes', scene: { coulees: [null, null, null, null] }, txt: 'Comment la lave peut-elle couler très loin sans refroidir ? Touche les événements dans l’ordre.', cartes: [
      { l: 'La lave coule à l’air libre', scene: { coulees: ['chaud', 'chaud', null, null] }, aide: 'Commence par ce qu’on voit juste après la sortie du volcan.' },
      { l: 'Sa surface refroidit et durcit', aide: 'La lave est dehors. Quelle partie touche l’air froid ?' },
      { l: 'Cette croûte garde la chaleur, comme une couverture', aide: 'Une croûte dure recouvre la lave. À quoi peut-elle servir ?' },
      { l: 'Dessous, la lave file dans un tunnel', aide: 'La chaleur est bien gardée. Que peut faire la lave restée liquide ?' }
    ], oui: 'Quand la lave s’arrête, le tunnel se vide : à La Réunion ou à Hawaï, on peut parfois s’y promener.' }
  ] },
  { titre: 'Voir, puis entendre', ico: 'fumee', pas: [
    { t: 'chrono', genre: 'son', scene: { ...ILE, cam: 'loin' }, durees: [6, 9, 12, 15], unite: ' s', bouton: 'Je l’entends !',
      txt: 'Tu regardes le volcan de très loin. Touche Départ : tu verras l’explosion tout de suite. Arrête le chronomètre quand le bruit arrive !',
      moins: 'Trop tôt : le bruit n’était pas encore arrivé. On recommence !', plus: 'Trop tard : le bruit était déjà passé. On recommence !',
      question: s => c(`Le bruit est arrivé ${s} secondes après l’image. Le son met environ 3 secondes pour faire 1 kilomètre. À quelle distance est le volcan ?`,
        [`${s / 3} kilomètres`, `Oui : ${s} ÷ 3 = ${s / 3}. La lumière, elle, arrive aussitôt. Tu peux faire pareil avec un orage !`],
        [`${s * 3} kilomètres`, 'Tu as multiplié. Il faut 3 secondes pour un seul kilomètre : combien de fois 3 secondes as-tu comptées ?'],
        [`${s} kilomètres`, 'Il faudrait que le son fasse 1 kilomètre par seconde. Il lui faut 3 secondes !']) },
    { t: 'regle', scene: { eruption: 'explosive' }, nom: 'Temps', unite: ' h', min: 0.5, max: 6, pas: .5, val: 1, bouton: 'Vérifier', bon: [2.5],
      txt: 'Le vent pousse les cendres à 60 kilomètres par heure vers une ville, à 150 kilomètres. Dans combien de temps y seront-elles ?', juge: v => compare(v, 2.5),
      moins: v => `En ${nb(v)} h, les cendres font ${nb(v * 60)} kilomètres. La ville est à 150 kilomètres.`, plus: v => `En ${nb(v)} h, elles feraient ${nb(v * 60)} kilomètres : la ville est déjà dépassée.`, oui: 'Oui : 2 heures font 120 kilomètres, et la demi-heure en ajoute 30. On prévient aussi les avions !' },
    { t: 'cartes', scene: { eruption: 'repos' }, txt: 'En 1816, il y eut une « année sans été », après l’éruption du Tambora. Touche les événements dans l’ordre.', cartes: [
      { l: 'Le volcan explose', scene: { eruption: 'explosive' }, aide: 'Cherche le tout début de l’histoire.' },
      { l: 'Des gaz et des cendres montent très haut dans le ciel', aide: 'Le volcan vient d’exploser. Où va ce qu’il projette ?' },
      { l: 'Un voile arrête une partie de la lumière du Soleil', aide: 'Le ciel est plein de fines poussières et de gouttelettes. Qu’est-ce que cela change ?' },
      { l: 'Il fait plus froid et les récoltes sont mauvaises', aide: 'Moins de soleil arrive au sol. Que se passe-t-il ensuite ?' }
    ], oui: 'Un seul volcan, en Indonésie, a refroidi le temps jusqu’en Europe et en Amérique !' }
  ] },
  { titre: 'Descendre dans la Terre', ico: 'terre', pas: [
    { t: 'regle', scene: { vue: 'terre', ouvert: true }, montre: 'croute', nom: 'Température', unite: ' °C', min: 15, max: 300, pas: 15, val: 15, bouton: 'Vérifier', bon: [135],
      txt: 'Dehors, il fait 15 °C. Dans la croûte, on gagne environ 30 °C par kilomètre. Quelle température fait-il au fond d’une mine de 4 kilomètres ?', juge: v => compare(v, 135),
      moins: v => v === 120 ? '4 × 30 = 120, c’est ce qu’on gagne. N’oublie pas les 15 °C du départ.' : `${v} °C, c’est la température à ${nb((v - 15) / 30)} km. La mine est plus profonde.`, plus: v => `${v} °C, c’est la température à ${nb((v - 15) / 30)} km. La mine n’est pas si profonde.`, oui: 'Oui : 15 + 4 × 30 = 135 °C dans la roche. Dans les vraies mines très profondes, on souffle de l’air glacé pour les mineurs.' },
    Object.assign(c('On dessine la Terre : 1 centimètre pour 100 kilomètres. La croûte sous un continent fait 35 kilomètres. Quelle épaisseur sur le dessin ?',
      ['3,5 millimètres', 'Oui ! Sur un dessin où la Terre mesure plus d’un mètre de large, la croûte est fine comme deux pièces empilées.'],
      ['35 centimètres', 'Ce serait 3 500 kilomètres. 35 kilomètres, c’est moins que 100 : il faut moins d’un centimètre.'],
      ['3,5 centimètres', '3,5 centimètres, ce serait 350 kilomètres.']), { montre: 'croute' }),
    { t: 'cartes', txt: 'Comment le cœur de la Terre nous protège-t-il ? Touche les événements dans l’ordre.', cartes: [
      { l: 'Le métal liquide du noyau externe tourbillonne', montre: 'noyau_externe', aide: 'Tout commence très profond, dans la seule couche liquide.' },
      { l: 'La Terre devient un immense aimant', aide: 'Du métal liquide remue sans cesse. Que fabrique-t-il ?' },
      { l: 'Un bouclier invisible entoure la planète', aide: 'Cet aimant agit loin autour de la Terre. Qu’est-ce que cela forme ?' },
      { l: 'Il détourne les particules lancées par le Soleil', aide: 'Le bouclier est en place. De quoi nous protège-t-il ?' }
    ], oui: 'Près des pôles, quelques particules passent quand même : elles allument les aurores polaires.' }
  ] },
  { titre: 'Des plaques très lentes', ico: 'plaques', pas: [
    { t: 'regle', scene: { vue: 'plaques', plaques: 'ecart' }, nom: 'Temps', unite: ' ans', min: 10, max: 200, pas: 10, val: 10, bouton: 'Vérifier', bon: [80],
      txt: 'L’Europe et l’Amérique s’écartent de 2,5 centimètres par an. En combien d’années s’éloignent-elles de 2 mètres ?', juge: v => compare(v, 80),
      moins: v => `En ${v} ans, elles s’écartent de ${nb(CALCUL.ecart(v))} centimètres. 2 mètres font 200 centimètres.`, plus: v => `En ${v} ans, cela fait déjà ${nb(CALCUL.ecart(v))} centimètres. 2 mètres font 200 centimètres.`, oui: 'Oui : 80 × 2,5 = 200 centimètres. Le temps d’une vie, l’océan Atlantique s’élargit de la taille d’un lit !' },
    Object.assign(c('Les deux plaques poussent, et l’Himalaya se soulève d’environ 5 millimètres par an. Si rien ne l’usait, de combien monterait-il en 1 000 ans ?',
      ['5 mètres', 'Oui : 5 × 1 000 = 5 000 millimètres, donc 5 mètres. En vrai, la pluie et la glace l’usent en même temps.'],
      ['5 000 mètres', '5 × 1 000 = 5 000, mais ce sont des millimètres. Il en faut 1 000 pour un mètre.'],
      ['50 centimètres', '50 centimètres, ce serait en 100 ans.']), { scene: { plaques: 'rapproche' } }),
    { t: 'cartes', scene: { plaques: 'rapproche' }, txt: 'Pourquoi y a-t-il tant de volcans autour du Pacifique ? Touche les événements dans l’ordre.', cartes: [
      { l: 'La plaque de l’océan plonge sous le continent', aide: 'Deux plaques se rapprochent. La plus lourde ne peut pas rester en surface.' },
      { l: 'En profondeur, elle relâche l’eau de ses roches', aide: 'La plaque descend, chauffée et serrée. Que perd-elle, comme une éponge ?' },
      { l: 'La roche chaude, une fois mouillée, se met à fondre', aide: 'L’eau est arrivée dans les roches brûlantes du manteau. Quel effet a-t-elle ?' },
      { l: 'Le magma monte et un volcan naît', aide: 'De la roche a fondu. Elle est plus légère que les autres : où va-t-elle ?' }
    ], oui: 'C’est ainsi que sont nés le mont Fuji, au Japon, et les volcans des Andes.' }
  ] },
  { titre: 'Où est le séisme ?', ico: 'onde', pas: [
    { t: 'chrono', genre: 'onde', scene: { vue: 'plaques', plaques: 'tension' }, durees: [5, 7, 9, 10], unite: ' s', bouton: 'Grosse secousse !',
      txt: 'Un séisme envoie deux ondes. La première, rapide, fait à peine trembler. Le chronomètre part avec elle : arrête-le quand arrive la grosse secousse !',
      moins: 'Trop tôt : la grosse secousse n’était pas encore là. On recommence !', plus: 'Trop tard : la grosse secousse était déjà passée. On recommence !',
      question: s => c(`Il y a ${s} secondes entre les deux ondes. Chaque seconde d’écart veut dire 8 kilomètres de distance. Où est le séisme ?`,
        [`À ${s * 8} kilomètres`, `Oui : ${s} × 8 = ${s * 8}. Avec trois stations, on trace trois cercles : le séisme est là où ils se croisent.`],
        [`À ${s + 8} kilomètres`, 'Tu as additionné. Chaque seconde compte pour 8 kilomètres.'],
        [`À ${s * 8 + 80} kilomètres`, `C’est trop loin : 10 secondes d’écart font déjà 80 kilomètres, et tu en as mesuré ${s}.`]) },
    c('À chaque degré de magnitude, un séisme libère environ 30 fois plus d’énergie. Combien de fois plus un séisme de magnitude 7 qu’un séisme de magnitude 5 ?',
      ['900 fois', 'Oui : 30 × 30 = 900. Deux degrés de plus, et tout change !'],
      ['60 fois', '30 + 30, c’est une addition. Pour chaque degré, on multiplie par 30.'],
      ['2 fois', 'Il y a 2 degrés d’écart, mais chacun multiplie l’énergie par 30.']),
    { t: 'regle', nom: 'Temps', unite: ' min', min: 5, max: 60, pas: 5, val: 10, bouton: 'Vérifier', bon: [30],
      txt: 'En pleine mer, un tsunami file à 700 kilomètres par heure, comme un avion. Une île est à 350 kilomètres. Combien de minutes pour prévenir les habitants ?', juge: v => compare(v, 30),
      moins: v => `En ${v} minutes, la vague fait environ ${nb(Math.round(v * 700 / 60))} kilomètres. L’île est à 350 kilomètres.`, plus: v => `En ${v} minutes, elle ferait environ ${nb(Math.round(v * 700 / 60))} kilomètres : elle serait déjà arrivée.`, oui: 'Oui : 350 est la moitié de 700, donc la moitié d’une heure. Si tu sens un long séisme à la plage, monte vite sur une hauteur !' },
    { t: 'cartes', scene: { plaques: 'tension' }, txt: 'Comment naît un tsunami ? Touche les événements dans l’ordre.', cartes: [
      { l: 'Deux plaques se bloquent et se tendent', aide: 'Avant la secousse, il se passe quelque chose de long et de silencieux.' },
      { l: 'Les roches cassent d’un coup', secousse: 1.4, aide: 'La tension est trop forte. Que font les roches ?' },
      { l: 'Le fond de la mer se soulève', aide: 'La cassure est sous l’océan. Qu’est-ce qui bouge en premier ?' },
      { l: 'De longues vagues partent, et grandissent près des côtes', aide: 'Le fond a poussé toute l’eau. Que fait la mer ?' }
    ], oui: 'Au large, la vague passe presque inaperçue. C’est près du rivage qu’elle ralentit et se dresse.' }
  ] }
];
