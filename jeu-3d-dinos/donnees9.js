// La série difficile du musée : mesurer pour de vrai, calculer, placer dans le temps, retrouver l'ordre des causes.
// Sortes d'étapes, en plus de « choix » (donnees.js) :
//   regle  : un curseur ; outil 'ruban' = un mètre ruban déroulé sous l'animal, 'toise' = une règle debout à côté de sa patte ;
//   ligne  : la frise à l'échelle, de 252 millions d'années à aujourd'hui : on y pose une date ;
//   chaine : quatre événements à toucher dans l'ordre.
// verifier.js refait les calculs. Sources et simplifications : outils/LISEZMOI.md.
const O = (t, ico, ok, non) => ({ t, ico, ok: !!ok, non });
const nb = n => String(n).replace('.', ',').replace(/(\d)(?=(\d{3})+$)/g, '$1 ');

export const SALLES9 = [
  { nom: 'Le laboratoire des mesures', quoi: 'Mesurer, puis calculer' },
  { nom: 'Le laboratoire du temps', quoi: 'Des millions d’années, des causes' }
];

export const M9 = [
  { ico: '📐', etapes: [
    { t: 'regle', outil: 'ruban', scene: { t: 'taille', a: 'trex', ruban: true, avec: [{ quoi: 'enfant', cote: 'tete' }] }, img: ['📏', '❓'], nom: 'Ruban', unite: ' m', min: 1, max: 16, pas: 1, val: 4, bon: 12,
      q: 'Déroule le mètre ruban : du bout de la queue au bout du museau. Quelle est la longueur du tyrannosaure ?',
      moins: v => `À ${v} mètres, le ruban n’arrive pas encore au bout du museau.`, plus: v => `À ${v} mètres, le ruban dépasse le museau.`,
      bravo: 'Oui ! 12 mètres. On mesure les squelettes comme ça : d’un bout à l’autre, bien droit.' },
    { t: 'choix', manches: [{ scene: { t: 'taille', a: 'trex', avec: [{ quoi: 'enfant', cote: 'tete' }] }, img: ['🦖', '🧸'],
      q: 'Tu fabriques une maquette 40 fois plus petite que ce tyrannosaure de 12 mètres. Quelle sera sa longueur ?',
      options: [O('30 centimètres', '📏', 1), O('3 centimètres', '🔍', 0, '12 mètres font 1 200 centimètres. Partage 1 200 en 40.'), O('48 centimètres', '✖️', 0, 'Une maquette 40 fois plus petite : on divise, on ne multiplie pas. Et 12 mètres font 1 200 centimètres.')],
      bravo: 'Oui : 1 200 centimètres divisés par 40 font 30 centimètres, la longueur d’une règle d’écolier.' }] }] },

  { ico: '👣', etapes: [
    { t: 'regle', outil: 'toise', scene: { t: 'animal', a: 'trex', profil: true }, img: ['👣', '📏'], nom: 'Hanche', unite: ' cm', min: 100, max: 500, pas: 20, val: 160, bon: 340,
      q: 'On a trouvé une empreinte longue de 85 centimètres. La hanche est à peu près 4 fois plus haute que le pied n’est long. Règle la toise à cette hauteur.',
      moins: v => `${v} centimètres, c’est ${nb(Math.round(v / 85 * 10) / 10)} fois le pied. On cherche 4 fois 85.`, plus: v => `${v} centimètres, c’est ${nb(Math.round(v / 85 * 10) / 10)} fois le pied. On cherche 4 fois 85.`,
      bravo: 'Oui : 4 fois 85 font 340 centimètres. Une simple trace de pas suffit pour deviner la taille d’un géant !' },
    { t: 'choix', manches: [{ scene: { t: 'animal', a: 'trex', profil: true, marche: true }, img: ['👣', '⏱️'],
      q: 'Sur sa piste, il a fait 15 pas de 2 mètres. Il lui a fallu 20 secondes. À quelle vitesse marchait-il ?',
      options: [O('1,5 mètre par seconde', '🚶', 1), O('30 mètres par seconde', '🏎️', 0, '30 mètres, c’est tout le chemin. Il l’a fait en 20 secondes, pas en une seule.'), O('10 mètres par seconde', '🏃', 0, 'Trouve d’abord le chemin : 15 pas de 2 mètres. Puis partage-le en 20 secondes.')],
      bravo: 'Oui : 15 fois 2 font 30 mètres, en 20 secondes : 1,5 mètre par seconde. Il marchait à peu près comme toi !' }] }] },

  { ico: '🦕', etapes: [
    { t: 'regle', outil: 'ruban', scene: { t: 'taille', a: 'diplodocus', ruban: true, avec: [{ quoi: 'enfant', cote: 'tete' }] }, img: ['📏', '❓'], nom: 'Ruban', unite: ' m', min: 2, max: 32, pas: 1, val: 8, bon: 26,
      q: 'Mesure le diplodocus avec le mètre ruban, du bout de la queue au bout du museau.',
      moins: v => `À ${v} mètres, le ruban n’arrive pas encore au bout du museau.`, plus: v => `À ${v} mètres, le ruban dépasse le museau.`,
      bravo: 'Oui ! Environ 26 mètres. La moitié, c’est la queue !' },
    { t: 'choix', manches: [{ scene: { t: 'crane', a: 'diplodocus' }, img: ['🦷', '🔄'],
      q: 'Le diplodocus usait vite ses dents : chacune était remplacée tous les 35 jours. Combien de fois en une année de 365 jours ?',
      options: [O('Environ 10 fois', '🔟', 1), O('Environ 35 fois', '🦷', 0, '35, c’est le nombre de jours que dure une dent. Combien de fois 35 jours dans 365 jours ?'), O('1 fois', '1️⃣', 0, 'Une dent ne tient que 35 jours, à peine plus d’un mois. Et l’année en a douze !')],
      bravo: 'Oui : 10 fois 35 font 350 jours. Toi, tu ne changes de dents qu’une seule fois dans ta vie !' }] }] },

  { ico: '🪨', etapes: [
    { t: 'chaine', scene: { t: 'crane', a: 'trex' }, img: ['🦴', '🪨'], q: 'Comment un os devient-il un fossile ? Touche les étapes dans l’ordre.', cartes: [
      { t: 'L’animal meurt au bord d’une rivière', aide: 'Commence quand l’animal est encore entier.' },
      { t: 'La boue recouvre vite ses os', aide: 'Il vient de mourir. Qu’est-ce qui protège ses os de l’air et des charognards ?' },
      { t: 'L’eau y dépose des minéraux : l’os devient pierre', aide: 'Les os sont enterrés. Qu’est-ce qui les transforme, très lentement ?' },
      { t: 'Le vent et la pluie usent la roche : le voilà !', aide: 'Avant de réapparaître, l’os doit devenir de la pierre.' }],
      bravo: 'Oui ! Si la boue n’arrive pas vite, il ne reste rien. C’est pour cela que les fossiles sont si rares.' },
    { t: 'regle', scene: { t: 'crane', a: 'trex' }, img: ['🪨', '⏳'], nom: 'Durée', unite: ' ans', min: 50000, max: 500000, pas: 50000, val: 100000, bon: 250000,
      q: 'Dans cette rivière, 1 mètre de boue s’empile en 10 000 ans. Il y a 25 mètres de roche au-dessus du crâne. En combien de temps se sont-ils empilés ?',
      moins: v => `En ${nb(v)} ans, il ne s’empile que ${v / 10000} mètres. Il en faut 25.`, plus: v => `En ${nb(v)} ans, il s’en empile ${v / 10000} mètres. Il n’en faut que 25.`,
      bravo: 'Oui : 25 fois 10 000 font 250 000 ans. Plus une couche est profonde, plus elle est ancienne.' }] },

  { ico: '⏳', etapes: [
    { t: 'ligne', a: 'plateosaure', val: 120, bon: 210, q: 'Le stégosaure vivait il y a 150 millions d’années. Le platéosaure vivait 60 millions d’années avant lui. Place-le sur la frise.',
      tot: v => `Trop ancien : il y aurait ${v - 150} millions d’années entre les deux. On en veut 60.`, tard: v => v === 150 ? 'Là, ils vivraient en même temps. Remonte de 60 millions d’années dans le passé, à gauche.' : v > 150 ? `Il y aurait ${v - 150} millions d’années entre les deux. On en veut 60 : remonte encore dans le passé.` : 'Là, il vivrait après le stégosaure. « Avant », c’est plus loin dans le passé, à gauche.',
      bravo: 'Oui : 150 plus 60 font 210 millions d’années. Nous voilà au Trias, au début des dinosaures.' },
    { t: 'ligne', a: 'trex', val: 180, bon: 68, q: 'Le tyrannosaure est arrivé 82 millions d’années après ce stégosaure d’il y a 150 millions d’années. Place-le sur la frise.',
      tot: v => v === 150 ? 'Là, ils vivraient en même temps. Avance de 82 millions d’années vers aujourd’hui, à droite.' : v < 150 ? `Il y aurait ${150 - v} millions d’années entre les deux. On en veut 82 : rapproche-toi d’aujourd’hui.` : 'Là, il vivrait avant le stégosaure. « Après », c’est plus près d’aujourd’hui, à droite.', tard: v => `Trop récent : il y aurait ${150 - v} millions d’années entre les deux. On en veut 82.`,
      bravo: 'Oui : 150 moins 82 font 68 millions d’années, à la fin du Crétacé.' },
    { t: 'choix', manches: [{ scene: { t: 'animal', a: 'trex' }, img: ['🦖', '⏳'], q: 'De qui le tyrannosaure est-il le plus proche dans le temps ?',
      options: [O('De nous', '🧒', 1), O('Du stégosaure', '🦕', 0, 'Compte : 82 millions d’années le séparent du stégosaure. Et combien d’aujourd’hui ?'), O('Pareil', '🟰', 0, 'Compare les deux écarts : de 150 à 68, puis de 68 à aujourd’hui.')],
      bravo: 'Oui ! 68 millions d’années jusqu’à nous, 82 jusqu’au stégosaure. Les dinosaures ont régné très, très longtemps !' }] }] },

  { ico: '🧻', etapes: [
    { t: 'regle', scene: { t: 'animal', a: 'plateosaure' }, img: ['🧻', '📏'], nom: 'Ruban', unite: ' cm', min: 5, max: 200, pas: 5, val: 40, bon: 115,
      q: 'Sur un ruban, 1 centimètre vaut 2 millions d’années. Les premiers dinosaures ont 230 millions d’années. À quelle distance du bout « aujourd’hui » les dessines-tu ?',
      moins: v => `${v} centimètres, cela fait ${v * 2} millions d’années. Il en faut 230.`, plus: v => `${v} centimètres, cela fait ${v * 2} millions d’années. C’est trop : il en faut 230.`,
      bravo: 'Oui : 230 divisé par 2 font 115 centimètres. Presque ta taille !' },
    { t: 'choix', manches: [{ scene: { t: 'animal', a: 'plateosaure' }, img: ['🧻', '🧒'], q: 'Sur ce même ruban, 1 centimètre vaut 2 millions d’années. Notre espèce a 300 000 ans. Quelle place prend-elle ?',
      options: [O('1,5 millimètre', '🤏', 1), O('15 centimètres', '✋', 0, '15 centimètres vaudraient 30 millions d’années. Nous sommes bien plus jeunes !'), O('1,5 mètre', '🧍', 0, '1 mètre 50 vaudrait 300 millions d’années. Tu as confondu mille et million.')],
      bravo: 'Oui ! 1 millimètre vaut 200 000 ans : toute l’histoire des humains tient dans 1 millimètre et demi, au bout du ruban.' }] }] },

  { ico: '📜', etapes: [
    { t: 'chaine', scene: { t: 'animal', a: 'stegosaure' }, img: ['⏳', '➡️'], q: 'Remets ces moments dans l’ordre, du plus ancien au plus récent.', cartes: [
      { t: 'Le platéosaure marche au Trias', aide: 'La première période des dinosaures s’appelle le Trias.' },
      { t: 'Le stégosaure broute au Jurassique', aide: 'Après le Trias vient le Jurassique.' },
      { t: 'Le tyrannosaure chasse au Crétacé', aide: 'Après le Jurassique vient le Crétacé.' },
      { t: 'Des humains peignent des mammouths', aide: 'Il reste ceux qui n’ont jamais vu un tyrannosaure vivant.' }],
      bravo: 'Oui ! Entre le dernier tyrannosaure et ces peintures, il s’est écoulé 66 millions d’années.' },
    { t: 'choix', manches: [{ scene: { t: 'animal', a: 'stegosaure' }, img: ['⏳', '✖️'], q: 'Les grands dinosaures ont vécu de 230 à 66 millions d’années avant nous. Pendant combien de temps ?',
      options: [O('164 millions d’années', '⏳', 1), O('296 millions d’années', '➕', 0, 'Tu as additionné. Entre deux dates, on cherche l’écart.'), O('66 millions d’années', '☄️', 0, '66 millions d’années, c’est le temps écoulé depuis leur disparition.')],
      bravo: 'Oui : 230 moins 66 font 164 millions d’années. C’est environ 500 fois plus que l’âge de notre espèce !' }] }] },

  { ico: '☄️', etapes: [
    { t: 'choix', manches: [{ scene: { t: 'animal', a: 'triceratops' }, img: ['☄️', '⏱️'], q: 'Un astéroïde fonce vers la Terre à 20 kilomètres par seconde. L’atmosphère fait 100 kilomètres d’épaisseur. En combien de temps la traverse-t-il ?',
      options: [O('5 secondes', '⚡', 1), O('80 secondes', '➖', 0, 'On n’enlève pas une vitesse à une distance. Combien de fois 20 kilomètres dans 100 ?'), O('2 000 secondes', '✖️', 0, 'Tu as multiplié. À chaque seconde, il avance déjà de 20 kilomètres.')],
      bravo: 'Oui : 5 fois 20 font 100. En 5 secondes, il a frappé ! Il mesurait environ 10 kilomètres, plus que la hauteur de l’Everest.' }] },
    { t: 'chaine', scene: { t: 'animal', a: 'triceratops' }, img: ['☄️', '❓'], q: 'Pourquoi les grands dinosaures ont-ils disparu ? Touche les événements dans l’ordre.', cartes: [
      { t: 'L’astéroïde s’écrase au Mexique', aide: 'Commence par ce qui déclenche tout le reste.' },
      { t: 'Poussières et suie cachent le Soleil', aide: 'Le choc est terrible. Que devient tout ce qu’il a projeté en l’air ?' },
      { t: 'Sans lumière, les plantes meurent', aide: 'Le ciel est noir. Qui souffre en premier du manque de lumière ?' },
      { t: 'Herbivores, puis carnivores, n’ont plus à manger', aide: 'Les animaux ont faim quand les plantes ont disparu.' }],
      bravo: 'Oui ! C’est la même chaîne que « qui mange qui » : si les plantes tombent, tout le monde tombe.' },
    { t: 'choix', manches: [{ scene: { t: 'animal', a: 'trex' }, img: ['🦖', '❓'], q: 'Pourtant, certains dinosaures vivent encore parmi nous. Lesquels ?',
      options: [O('Les oiseaux', '🐦', 1), O('Les crocodiles', '🐊', 0, 'Les crocodiles sont des cousins : leur famille s’est séparée avant les premiers dinosaures.'), O('Les lézards', '🦎', 0, 'Les lézards sont des reptiles, mais d’une autre branche : leurs pattes partent sur les côtés, pas sous le corps.')],
      bravo: 'Oui ! Les oiseaux descendent de petits dinosaures à plumes. Le moineau de ta rue est un dinosaure !' }] }] }
];
