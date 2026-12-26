// La série difficile du voyage dans le corps : mesures et enchaînements de causes. Les calculs, puis les six missions.
// Étapes propres à cette série : compte (compter les battements pendant 15 secondes), regle (un curseur, un bouton, et le corps répond),
// ordre (toucher les événements dans l'ordre où ils se causent), reaction (mesurer son temps de réaction).
// verifier.js recalcule toutes les réponses avec d'autres formules.

export const CALCUL = {
  litres: battements => battements * 80 / 1000,                       // un battement pousse 80 mL
  air: respirations => respirations * .5,                             // une respiration : un demi-litre
  force: (kg, main, muscle) => kg * main / muscle,                    // le levier : forces × distances au coude égales
  bacteries: minutes => Math.pow(2, Math.floor(minutes / 20)),        // une division toutes les 20 minutes
  heure: (repas, estomac, grele) => repas + estomac + grele,
  signal: (metres, vitesse) => metres / vitesse
};
const nb = x => String(Math.round(x * 100) / 100).replace('.', ',');
const compare = (v, but) => v < but ? -1 : v > but ? 1 : 0;
const ORG = ['organes'];

// ce qui se calcule avec les mesures de l'enfant
export const MESURES = {
  tirage: () => 16 + Math.floor(Math.random() * 7),                   // de 16 à 22 battements en 15 secondes : de 64 à 88 par minute
  minute: n => ({ q: `Tu as compté ${n} battements en 15 secondes. Et en une minute ?`, options: [
    { t: String(n * 2), aide: `${n} × 2, c’est pour 30 secondes. Dans une minute, il y a 60 secondes.` },
    { t: String(n * 4), ok: true },
    { t: String(n * 3), aide: `${n} × 3, c’est pour 45 secondes. Combien de fois 15 secondes dans une minute ?` }
  ], oui: `Oui : 4 × ${n} = ${n * 4} battements par minute. Pose deux doigts sur ton poignet, et compte ton vrai pouls !` }),
  moyenne: (a) => {                                                   // trois temps en centièmes de seconde
    const s = a.reduce((x, y) => x + y, 0), m = Math.round(s / 3), d = x => nb(x / 100) + ' s';
    return { q: `Tes trois temps : ${a.map(d).join(', ')}. Quelle est ta moyenne, à peu près ?`, options: [
      { t: d(m), ok: true },
      { t: d(s), aide: 'Ça, c’est la somme des trois temps. Il reste à la partager en 3.' },
      { t: d(Math.round(s / 2)), aide: 'Tu as partagé en 2, mais il y a trois essais.' }
    ], oui: `Oui : tu réagis en ${d(m)} environ. Faire plusieurs essais donne une mesure plus sûre.` };
  }
};

export const M9 = [
  { id: 'pouls', titre: 'Le pouls', vignette: 'coeur', fait: 'Au repos, le cœur d’un enfant bat le plus souvent entre 60 et 100 fois par minute. Pendant un effort, il accélère pour nourrir les muscles.', etapes: [
    { t: 'compte', vue: 'poitrine', montre: ORG, duree: 15, dis: 'Mesure le pouls ! Touche Départ, puis compte les battements dans ta tête pendant 15 secondes.', combien: 'Combien de battements as-tu comptés ?',
      moins: 'Il y en avait plus que ça. Réécoute, et compte chaque « boum-boum » comme un seul battement.', plus: 'Il y en avait moins que ça. Réécoute : un « boum-boum », c’est un seul battement.' },
    { t: 'regle', vue: 'poitrine', montre: ORG, effet: 'bat', nom: 'Rythme', unite: ' par minute', min: 60, max: 200, pas: 10, val: 70, bouton: 'Vérifier', bon: [150],
      dis: 'Tu cours ! Tes muscles réclament 12 litres de sang par minute. Un battement en pousse 80 millilitres. Règle le rythme du cœur.', juge: v => compare(v, 150),
      moins: v => `${v} battements de 80 mL, cela fait ${nb(CALCUL.litres(v))} litres : pas assez pour courir.`, plus: v => `${v} battements de 80 mL, cela fait ${nb(CALCUL.litres(v))} litres : c’est trop.`, oui: 'Exact ! 150 × 80 mL = 12 000 mL, donc 12 litres par minute.' },
    { t: 'ordre', vue: 'haut', montre: ORG, q: 'Pourquoi ton cœur accélère-t-il quand tu cours ? Touche les événements dans l’ordre.', cartes: [
      { t: 'Les muscles travaillent plus fort', aide: 'Cherche le tout début : que fait ton corps quand tu cours ?' },
      { t: 'Ils rejettent plus de gaz carbonique dans le sang', aide: 'Les muscles travaillent. Qu’est-ce que cela change dans le sang ?' },
      { t: 'Le cerveau s’en aperçoit', brille: 'cerveau', aide: 'Le sang a changé : quelqu’un doit d’abord le remarquer !' },
      { t: 'Le cœur et les poumons accélèrent', brille: 'coeur', aide: 'Le cerveau est prévenu. Que commande-t-il ?' }
    ], oui: 'Et ainsi, plus d’oxygène arrive aux muscles. Le corps se règle tout seul !' }
  ] },
  { id: 'souffle', titre: 'Les litres d’air', vignette: 'poumons', fait: 'L’air que tu inspires contient 21 % d’oxygène. L’air que tu rejettes en contient encore environ 16 %.', etapes: [
    { t: 'regle', vue: 'poitrine', montre: ORG, effet: 'gonfle', nom: 'Rythme', unite: ' par minute', min: 6, max: 40, pas: 1, val: 8, bouton: 'Vérifier', bon: [16],
      dis: 'Un adulte au repos a besoin de 8 litres d’air par minute. Chaque respiration en fait entrer un demi-litre. Combien de respirations ?', juge: v => compare(v, 16),
      moins: v => `${v} respirations d’un demi-litre, cela fait ${nb(CALCUL.air(v))} litres. Il en faut 8.`, plus: v => `${v} respirations d’un demi-litre, cela fait ${nb(CALCUL.air(v))} litres. Il n’en faut que 8.`, oui: 'Oui : il faut deux demi-litres pour un litre, donc 16 respirations.' },
    { t: 'choix', vue: 'poitrine', montre: ORG, q: 'Dans 100 litres d’air inspiré, il y a 21 litres d’oxygène. À la sortie, il en reste 16. Combien ton corps en a-t-il gardé ?', options: [
      { t: '37 litres', aide: 'Tu as additionné. Le corps garde la différence entre ce qui entre et ce qui sort.' }, { t: '5 litres', ok: true }, { t: '21 litres', aide: '21 litres entrent, mais 16 ressortent !' } ],
      oui: '21 − 16 = 5. Le reste ressort : c’est pour cela que le bouche-à-bouche peut aider quelqu’un.' },
    { t: 'ordre', vue: 'haut', montre: ORG, q: 'Comment l’air entre-t-il ? Touche les événements dans l’ordre.', cartes: [
      { t: 'Le diaphragme, un muscle, se tend et descend', aide: 'Rien n’entre tout seul : il faut d’abord qu’un muscle travaille.' },
      { t: 'La poitrine s’agrandit', aide: 'Le muscle est descendu. Qu’est-ce que cela fait à la place dans la poitrine ?' },
      { t: 'L’air est aspiré dans les poumons', brille: 'poumons', aide: 'Il y a plus de place dans la poitrine. Qui vient la remplir ?' },
      { t: 'L’oxygène passe dans le sang', aide: 'L’air est dans les poumons. Où va son oxygène ?' }
    ], oui: 'Les poumons ne sont pas des muscles : c’est le diaphragme qui les ouvre, comme un soufflet.' }
  ] },
  { id: 'horloge', titre: 'L’horloge du repas', vignette: 'estomac', fait: 'Un repas descend en quelques secondes, mais il reste des heures dans l’estomac et l’intestin grêle, et souvent plus d’un jour dans le gros intestin.', etapes: [
    { t: 'ordre', vue: 'ventre', vuePetit: 'haut', montre: ORG, fantome: ['foie'], q: 'Où le repas reste-t-il le moins longtemps ? Range du passage le plus court au plus long.', cartes: [
      { t: 'L’œsophage', brille: 'oesophage', aide: 'Quand tu avales, cela descend tout de suite : un endroit est traversé en quelques secondes.' },
      { t: 'L’estomac', brille: 'estomac', aide: 'Cherche maintenant la poche qui brasse le repas : il y reste moins longtemps que dans les intestins.' },
      { t: 'L’intestin grêle', brille: 'grele', aide: 'Il reste les deux intestins. Dans le plus large, tout avance très lentement.' },
      { t: 'Le gros intestin', brille: 'gros', aide: 'C’est le dernier.' }
    ], oui: 'Environ 10 secondes, 3 heures, 5 heures, et souvent plus d’une journée !' },
    { t: 'regle', vue: 'ventre', vuePetit: 'haut', montre: ORG, fantome: ['foie'], effet: 'repas', nom: 'Il est', unite: ' h', min: 12, max: 24, pas: 1, val: 12, bouton: 'Vérifier', bon: [20],
      dis: 'Tu manges à midi. Le repas reste 3 heures dans l’estomac, puis 5 heures dans l’intestin grêle. À quelle heure arrive-t-il au gros intestin ?', juge: v => compare(v, 20),
      moins: v => v < 15 ? `À ${v} h, le repas est encore dans l’estomac.` : `À ${v} h, il est encore dans l’intestin grêle.`, plus: v => `À ${v} h, il y est déjà depuis un moment. Ajoute 3 heures, puis 5 heures, à midi.`, oui: '12 + 3 + 5 = 20. Le soir, à 20 h, ton repas de midi voyage encore !' },
    { t: 'choix', vue: 'ventre', vuePetit: 'haut', montre: ORG, fantome: ['foie'], q: 'Chez un adulte, l’intestin grêle mesure environ 6 mètres, et le gros intestin 1,5 mètre. Combien de fois plus long est le grêle ?', options: [
      { t: '4 fois', ok: true }, { t: '4,5 fois', aide: '6 − 1,5 = 4,5 : c’est la différence en mètres. Combien de fois 1,5 mètre tient-il dans 6 mètres ?' }, { t: '9 fois', aide: 'Tu as multiplié. Cherche combien de fois 1,5 mètre tient dans 6 mètres.' } ],
      oui: 'Oui : 4 × 1,5 = 6. On l’appelle « grêle » parce qu’il est fin, pas parce qu’il est court.' },
    { t: 'ordre', vue: 'haut', montre: ORG, q: 'Comment le pain te donne-t-il de la force ? Touche les événements dans l’ordre.', cartes: [
      { t: 'Les dents et la salive en font une bouillie', aide: 'Commence par le moment où tu manges.' },
      { t: 'La digestion le découpe en sucres minuscules', brille: 'grele', aide: 'Un morceau de pain ne peut pas passer dans le sang : il est bien trop gros.' },
      { t: 'Ces sucres passent dans le sang', aide: 'Les sucres sont dans l’intestin. Comment vont-ils voyager ?' },
      { t: 'Les muscles les brûlent pour bouger', aide: 'Le sang transporte les sucres. Qui s’en sert ?' }
    ], oui: 'Le pain, le riz et les pâtes deviennent du carburant pour tes muscles et ton cerveau.' }
  ] },
  { id: 'levier', titre: 'Le bras, un levier', vignette: 'muscle', fait: 'Le biceps tire tout près du coude : il doit tirer bien plus fort que le poids porté. En échange, la main bouge vite et loin.', etapes: [
    { t: 'regle', monde: 'bras', effet: 'levier', nom: 'Le muscle tire comme', unite: ' kg', min: 1, max: 24, pas: 1, val: 2, bouton: 'Lever', bon: [12],
      dis: 'Ta main tient un poids de 2 kg, à 30 cm du coude. Le biceps, lui, tire à 5 cm du coude. De quelle force a-t-il besoin ? (On oublie le poids du bras.)', juge: v => compare(v, 12),
      moins: v => `Avec ${v} kg, le bras ne tient pas. Le biceps est 6 fois plus près du coude que la main…`, plus: v => `Avec ${v} kg, le bras monte d’un coup ! La main est 6 fois plus loin du coude : il faut 6 fois 2 kg.`, oui: 'En équilibre ! 6 fois plus près, donc 6 fois plus fort : 6 × 2 = 12 kg.' },
    { t: 'choix', monde: 'bras', q: 'Pour la même raison, la main bouge 6 fois plus que l’attache du muscle. Si l’attache monte de 4 cm, de combien monte la main ?', options: [
      { t: '10 cm', aide: 'Tu as additionné. « 6 fois plus », c’est une multiplication.' }, { t: '24 cm', ok: true }, { t: '4 cm', aide: 'La main est plus loin du coude : elle fait un plus grand chemin.' } ],
      oui: 'Oui, 6 × 4 = 24 cm. Le muscle perd en force, mais la main gagne en vitesse.' },
    { t: 'ordre', vue: 'haut', montre: ORG, q: 'Tu décides de lever la main. Touche les événements dans l’ordre.', cartes: [
      { t: 'Le cerveau envoie un ordre', brille: 'cerveau', aide: 'Qui commande, quand tu décides de bouger ?' },
      { t: 'L’ordre descend dans la moelle épinière', aide: 'L’ordre part de la tête. Par où descend-il, dans le dos ?' },
      { t: 'Un nerf le porte jusqu’au biceps', aide: 'L’ordre est dans le dos, et le muscle dans le bras. Il manque un fil entre les deux.' },
      { t: 'Le biceps se raccourcit et tire sur l’os', aide: 'Le muscle a reçu l’ordre. Que fait-il ?' }
    ], oui: 'Tout cela prend moins d’un dixième de seconde.' }
  ] },
  { id: 'reflexe', titre: 'Le temps de réagir', vignette: 'cerveau', fait: 'Il faut environ un quart de seconde pour réagir à ce qu’on voit. Un réflexe est plus rapide : la moelle épinière répond sans attendre le cerveau.', etapes: [
    { t: 'reaction', vue: 'tete', montre: ORG, essais: 3, dis: 'Mesure ton temps de réaction : touche le rond dès qu’il devient vert !', tot: 'Trop tôt ! Attends que le rond devienne vert.' },
    { t: 'choix', vue: 'haut', montre: ORG, q: 'Un message file dans tes nerfs à 50 mètres par seconde. Combien de temps met-il pour faire 1 mètre, de la tête à la main ?', options: [
      { t: '50 secondes', aide: 'En une seconde, il ferait déjà 50 mètres. Pour 1 mètre, il faut 50 fois moins.' }, { t: '0,5 seconde', aide: 'En une demi-seconde, il ferait 25 mètres.' }, { t: '0,02 seconde', ok: true } ],
      oui: '1 ÷ 50 = 0,02. Presque tout ton temps de réaction sert donc à voir et à décider !' },
    { t: 'ordre', vue: 'haut', montre: ORG, q: 'Ta main touche un plat brûlant. Touche les événements dans l’ordre.', cartes: [
      { t: 'La peau sent le chaud', aide: 'Tout commence là où ta main touche le plat.' },
      { t: 'Un message file vers la moelle épinière', aide: 'La peau a senti le chaud. Il faut maintenant prévenir !' },
      { t: 'La moelle ordonne au bras de se retirer', aide: 'La moelle épinière n’attend pas l’avis du cerveau : elle répond tout de suite.' },
      { t: 'Le cerveau reçoit la douleur : aïe !', brille: 'cerveau', aide: 'C’est la fin : ta main est déjà à l’abri.' }
    ], oui: 'Ta main s’est retirée avant même que tu aies mal : c’est un réflexe !' }
  ] },
  { id: 'course', titre: 'La course des défenses', vignette: 'blanc', fait: 'Les microbes se multiplient vite, mais tes défenses se souviennent d’eux. Un vaccin leur apprend à reconnaître un microbe avant de le rencontrer.', etapes: [
    { t: 'regle', monde: 'tunnel', nom: 'Au bout de', unite: ' minutes', min: 0, max: 200, pas: 20, val: 20, bouton: 'Vérifier', bon: [120],
      dis: 'Une bactérie se coupe en deux toutes les 20 minutes : 1, puis 2, puis 4… Au bout de combien de temps sont-elles 64 ?', juge: v => compare(v, 120),
      moins: v => `Au bout de ${v} minutes, il y en a ${CALCUL.bacteries(v)}. Continue de doubler.`, plus: v => `Au bout de ${v} minutes, il y en a déjà ${CALCUL.bacteries(v)} !`, oui: '2, 4, 8, 16, 32, 64 : six fois 20 minutes, donc 2 heures. Vite, les défenses !' },
    { t: 'tunnel', mode: 'microbes', n: 6, dis: 'Le globule blanc est prêt. Touche six microbes pour qu’il les avale, et laisse passer les globules rouges.',
      aideRouge: 'Ça, c’est un globule rouge : il transporte l’oxygène, il faut le laisser passer. Ici, les microbes sont dessinés en vert ou en violet.', oui: 'Six microbes avalés !' },
    { t: 'choix', monde: 'tunnel', q: 'Un antibiotique combat les bactéries. Le rhume est causé par un virus. Un antibiotique guérit-il le rhume ?', options: [
      { t: 'Oui, plus vite', aide: 'Un virus n’est pas une bactérie : l’antibiotique ne peut rien lui faire.' }, { t: 'Non', ok: true }, { t: 'Oui, à double dose', aide: 'Même beaucoup d’antibiotique ne fait rien à un virus. Et seul un médecin choisit une dose.' } ],
      oui: 'Non : contre un rhume, ce sont tes globules blancs qui gagnent, avec du repos.' },
    { t: 'ordre', monde: 'tunnel', q: 'Comment un vaccin protège-t-il ? Touche les événements dans l’ordre.', cartes: [
      { t: 'Le vaccin montre un microbe rendu inoffensif', aide: 'Il faut d’abord que tes défenses aient quelque chose à observer.' },
      { t: 'Les globules blancs apprennent à le combattre', aide: 'Le modèle est arrivé. Que font tes défenses ?' },
      { t: 'Certains gardent son souvenir', aide: 'Ils ont appris. Que faut-il pour être prêt des mois plus tard ?' },
      { t: 'Le vrai microbe arrive : il est vite arrêté', aide: 'C’est la fin de l’histoire : tes défenses étaient prêtes.' }
    ], oui: 'Tes défenses ont pris de l’avance : elles gagnent la course.' }
  ] }
];
