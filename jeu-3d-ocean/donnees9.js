/* La grande plongée, série difficile : mesurer, calculer, enchaîner les causes. Mêmes textes contrôlés que donnees.js.
 *
 * Sortes de missions, en plus de « photo » et « quiz » :
 *   calcul : trouver une profondeur par le calcul, y conduire le sous-marin, puis toucher « C'est ici ! » (de … a : tolérance) ;
 *   chaine : quatre événements à toucher dans l'ordre ;
 *   sonar  : chronométrer l'aller-retour d'un son jusqu'au fond, puis en tirer la profondeur.
 * verifier.js refait tous les calculs de son côté. Sources et simplifications : outils/LISEZMOI.md. */
const nb = n => String(n).replace('.', ',');
const s = n => n >= 2 ? 's' : '';

export const M9 = [
  {type: 'photo', zone: 'lumiere', cible: ['dauphin'], texte: 'Pas un poisson, il allaite son petit, moins de 5 m : photographie-le.',
   dit: 'Enquête ! Je ne suis pas un poisson. La maman allaite son petit. Je mesure moins de 5 mètres. Qui suis-je ? Photographie-moi.',
   aide: 'Un animal qui allaite est un mammifère : il respire de l’air. Le plus petit de cet océan saute près de la surface.',
   autre: {tortue: 'La tortue respire de l’air, mais elle pond des œufs et n’allaite pas : c’est un reptile.',
           requin: 'Le requin a la même forme, mais c’est un poisson : il respire dans l’eau, avec ses branchies.',
           baleine: 'La baleine allaite son petit, oui ! Mais elle mesure 12 à 16 mètres. Cherche un mammifère plus petit.',
           cachalot: 'Le cachalot allaite son petit, oui ! Mais il est bien trop grand. Cherche un mammifère plus petit.'},
   bravo: 'Oui, le dauphin ! Tu as croisé trois indices, comme un scientifique.'},

  {type: 'calcul', zone: 'lumiere', juste: 90, de: 84, a: 96, picto: '10 bars', texte: 'Va là où la pression est de 10 bars.',
   dit: 'À la surface, l’air appuie déjà : 1 bar. Tous les 10 mètres d’eau ajoutent 1 bar. Descends là où la pression est de 10 bars, puis touche : C’est ici !',
   rappel: '1 bar à la surface, puis 1 bar de plus tous les 10 mètres.',
   aide: 'L’air compte déjà pour 1 bar. Combien de bars l’eau doit-elle ajouter ? Chacun demande 10 mètres.',
   ici: m => `À ${m} mètres, l’eau ajoute ${nb(Math.round(m) / 10)} bar${s(m / 10)}, plus 1 bar pour l’air : ${nb(Math.round(m + 10) / 10)} bar${s(m / 10 + 1)}.`,
   bravo: 'Oui, 90 mètres : 9 bars d’eau et 1 bar d’air. Ici, l’air d’un ballon n’occupe plus que le dixième de sa place !'},

  {type: 'calcul', zone: 'lumiere', juste: 120, de: 113, a: 127, picto: '1/16', texte: 'Va là où il reste 1/16 de la lumière bleue.',
   dit: 'Dans cette eau très claire, la moitié de la lumière bleue disparaît tous les 30 mètres. Descends là où il en reste un seizième, puis touche : C’est ici !',
   rappel: 'Tous les 30 mètres, il n’en reste que la moitié.',
   aide: 'Coupe en deux, encore et encore : un demi, un quart, un huitième, un seizième. Chaque coupe demande 30 mètres.',
   ici: m => m < 15 ? 'Ici, presque toute la lumière est encore là. Il faut la couper en deux plusieurs fois.' : `À ${m} mètres, on a coupé la lumière en deux ${m < 46 ? 'environ une fois' : 'environ ' + Math.round(m / 30) + ' fois'}. Compte combien de coupes donnent un seizième.`,
   bravo: 'Oui ! 4 fois 30 mètres : un demi, un quart, un huitième, un seizième. À 200 mètres, il ne reste presque plus rien pour les plantes.'},

  {type: 'chaine', zone: 'crepuscule', sous: 200, texte: 'Descends sous 200 mètres : qui mange qui ?',
   dit: 'Descends sous 200 mètres. Nous allons suivre l’énergie du soleil, de bouche en bouche.', aide: 'Descends encore : le profondimètre doit dépasser 200 mètres.',
   question: 'Comment l’énergie du soleil arrive-t-elle jusqu’au cachalot ? Touche les étapes dans l’ordre.',
   cartes: [
     {t: 'Un plancton végétal minuscule pousse grâce au soleil', aide: 'Commence par un être vivant qui n’a besoin de manger personne : la lumière lui suffit.'},
     {t: 'De minuscules crevettes broutent ce plancton', aide: 'Qui peut manger des plantes si petites qu’on ne les voit pas ?'},
     {t: 'Un poisson-lanterne avale les crevettes', aide: 'Les crevettes sont mangées par un petit poisson.'},
     {t: 'Un calmar attrape le poisson-lanterne', aide: 'Il reste celui que le cachalot vient chasser.'}],
   bravo: 'Et le cachalot mange le calmar ! C’est une chaîne alimentaire. Sans le soleil d’en haut, même le géant du noir n’aurait rien à manger.'},

  {type: 'calcul', zone: 'crepuscule', juste: 600, de: 555, a: 645, picto: '10 °C', panne: true, texte: 'Thermomètre en panne ! Va là où l’eau est à 10 °C.',
   dit: 'Le thermomètre est en panne ! À 200 mètres, l’eau est à 15 degrés. Ensuite, elle perd 1 degré tous les 80 mètres. Descends là où il fait 10 degrés, puis touche : C’est ici !',
   rappel: '15 °C à 200 mètres, puis 1 °C de moins tous les 80 mètres.',
   aide: 'De 15 à 10 degrés, combien de degrés faut-il perdre ? Chacun demande 80 mètres. Et n’oublie pas les 200 mètres du départ.',
   ici: m => m <= 200 ? 'Ici, l’eau est encore à 15 degrés ou plus. Descends sous 200 mètres.' : `À ${m} mètres, tu es ${m - 200} mètres sous les 200 mètres : l’eau a perdu environ ${nb(Math.round((m - 200) / 40) / 2)} degré${s(Math.round((m - 200) / 40) / 2)} depuis 15.`,
   bravo: 'Oui : 5 degrés à perdre, 5 fois 80 font 400, et 200 de départ : 600 mètres. Le thermomètre remarche : regarde !'},

  {type: 'quiz', zone: 'nuit', sous: 1000, texte: 'Descends sous 1000 mètres, là où chasse le cachalot.',
   dit: 'Descends sous 1000 mètres, là où chasse le cachalot. Une question t’y attend.', aide: 'Descends encore : le profondimètre doit dépasser 1000 mètres.',
   question: 'Un cachalot retient son souffle 50 minutes. Il plonge à 1200 mètres et nage à 80 mètres par minute, à l’aller comme au retour. Combien de temps peut-il chasser au fond ?',
   choix: [
     {t: '20 minutes', ok: true},
     {t: '35 minutes', aide: 'Tu as bien compté la descente, 15 minutes. Mais il doit aussi remonter pour respirer !'},
     {t: '15 minutes', aide: 'Ça, c’est le temps de la descente : 1200 ÷ 80. Que reste-t-il de ses 50 minutes, après l’aller et le retour ?'}],
   bravo: 'Oui ! 15 minutes pour descendre, 15 pour remonter : il reste 20 minutes. S’il traîne au fond, il ne pourra plus respirer à temps.'},

  {type: 'calcul', zone: 'nuit', juste: 3000, de: 2850, a: 3150, picto: '1 heure', texte: 'Va là où un vrai sous-marin arrive en 1 heure.',
   dit: 'Un vrai sous-marin des grands fonds descend d’environ 50 mètres par minute. Il quitte la surface. Où est-il au bout d’une heure ? Va à cette profondeur, puis touche : C’est ici !',
   rappel: '50 mètres par minute, pendant 1 heure.',
   aide: 'Il y a 60 minutes dans une heure. À chaque minute, il descend de 50 mètres.',
   ici: m => `Pour descendre à ${m} mètres, il lui faut environ ${Math.round(m / 50)} minutes. On cherche où il est au bout de 60 minutes.`,
   bravo: 'Oui : 60 fois 50 font 3000 mètres. Pour aller au fond et revenir, l’équipage part pour la journée !'},

  {type: 'sonar', zone: 'nuit', sous: 3300, durees: [4, 6, 10], texte: 'Descends sous 3300 mètres : écoute le sonar d’un bateau.',
   dit: 'Descends sous 3300 mètres. Là-haut, un bateau mesure l’océan avec du son.', aide: 'Descends encore : le profondimètre doit dépasser 3300 mètres.',
   question: 'Un bateau envoie un « ping » vers le fond. Touche Départ, puis arrête le chronomètre quand l’écho revient au bateau !',
   moins: 'Trop tôt : l’écho n’était pas encore remonté jusqu’au bateau. On recommence !', plus: 'Trop tard : l’écho était déjà arrivé. On recommence !',
   suite: s => ({question: `Le son a mis ${s} secondes pour l’aller et le retour. Dans l’eau, il fait 1500 mètres par seconde. Quelle est la profondeur ?`,
     choix: [
       {t: `${1500 * s / 2} mètres`, ok: true},
       {t: `${1500 * s} mètres`, aide: 'Ça, c’est tout le chemin du son : l’aller et le retour. Le fond n’est qu’à la moitié.'},
       {t: `${1500 / s} mètres`, aide: `Tu as divisé. En ${s} secondes, le son va ${s} fois plus loin qu’en une seule.`}],
     bravo: `Oui ! L’aller dure ${s / 2} secondes : ${s / 2} fois 1500 font ${1500 * s / 2} mètres. Les cartes du fond des mers sont dessinées comme ça.`})},

  {type: 'chaine', zone: 'abysses', sous: 4000, texte: 'Descends dans les abysses : que mange-t-on ici ?',
   dit: 'Descends sous 4000 mètres. Ici, aucune plante ne pousse. Alors, que mangent les animaux ?', aide: 'Descends encore : le profondimètre doit dépasser 4000 mètres.',
   question: 'Comment la nourriture arrive-t-elle dans les abysses ? Touche les étapes dans l’ordre.',
   cartes: [
     {t: 'Tout en haut, le plancton vit et meurt', aide: 'La nourriture se fabrique là où il y a du soleil. Commence par la surface.'},
     {t: 'Ses restes se collent en flocons', aide: 'Le plancton est mort. Que deviennent ses restes minuscules ?'},
     {t: 'Ces flocons tombent pendant des semaines', aide: 'Les flocons sont formés. Quel voyage font-ils ?'},
     {t: 'Concombres de mer et vers les mangent sur la vase', aide: 'Les flocons doivent d’abord arriver au fond.'}],
   bravo: 'On appelle cette pluie de miettes la neige marine. Regarde bien : elle tombe sans arrêt, même ici.'},

  {type: 'quiz', zone: 'abysses', sous: 4500, texte: 'Descends sous 4500 mètres pour la dernière énigme.',
   dit: 'Descends sous 4500 mètres, pour la dernière énigme.', aide: 'Descends encore : le profondimètre doit dépasser 4500 mètres.',
   question: 'Le fond le plus profond de l’océan est à environ 10900 mètres. Si l’on y posait l’Everest, haut de 8850 mètres, où serait son sommet ?',
   choix: [
     {t: 'À 2050 mètres sous l’eau', ok: true},
     {t: 'À 8850 mètres sous l’eau', aide: '8850 mètres, c’est la hauteur de la montagne. Quelle hauteur d’eau reste-t-il au-dessus d’elle ?'},
     {t: 'Au-dessus de l’eau, comme une île', aide: 'Compare : la montagne fait 8850 mètres, et l’eau 10900. Laquelle est la plus haute ?'}],
   bravo: 'Oui : 10900 moins 8850 font 2050 mètres. Cet endroit s’appelle la fosse des Mariannes. Seules quelques personnes y sont descendues.'}
];
