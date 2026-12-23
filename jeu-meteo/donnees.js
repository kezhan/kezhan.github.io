/* La station météo : les missions, les consignes et ce qu'on apprend.
 * Les faits sont simples et sûrs ; quand la réalité est plus nuancée, la phrase dit « souvent » ou « environ ».
 * Tout se contrôle avec : node jeu-meteo/verifier.js */
(function () {
  'use strict';

  // Le nom de chaque dessin, tel qu'on le dit à voix haute.
  var NOMS = {
    soleil: 'le soleil', nuages: 'les nuages', pluie: 'la pluie', neige: 'la neige', vent: 'le vent', orage: 'l’orage', arcenciel: 'l’arc-en-ciel', brouillard: 'le brouillard', eclaircies: 'les éclaircies',
    chaud: 'quand il fait chaud', froid: 'quand il fait froid', thermoBas: 'le thermomètre tout en bas', thermoMilieu: 'le thermomètre au milieu', thermoHaut: 'le thermomètre tout en haut',
    souffleG: 'le nuage de gauche', souffleD: 'le nuage de droite', mer: 'la mer', luge: 'la luge', glace: 'le cornet de glace', seau: 'le seau de plage'
  };
  // Ce que dit le bulletin pour chaque dessin.
  var BULLETIN = { soleil: 'un beau soleil', nuages: 'des nuages', pluie: 'de la pluie', neige: 'de la neige', vent: 'beaucoup de vent', orage: 'de l’orage', brouillard: 'du brouillard', eclaircies: 'des éclaircies' };
  var REGIONS = { N: 'Au nord', S: 'Au sud', E: 'À l’est', O: 'À l’ouest' };

  // Les habits de Lou : pour quel temps ?
  var HABITS = {
    chapeau: { nom: 'le chapeau de soleil', pour: ['soleil'] }, lunettes: { nom: 'les lunettes de soleil', pour: ['soleil'] }, sandales: { nom: 'les sandales', pour: ['soleil'] },
    imper: { nom: 'l’imperméable', pour: ['pluie'] }, parapluie: { nom: 'le parapluie', pour: ['pluie'] }, bottes: { nom: 'les bottes', pour: ['pluie', 'neige'] },
    bonnet: { nom: 'le bonnet', pour: ['neige'] }, echarpe: { nom: 'l’écharpe', pour: ['neige'] }, manteau: { nom: 'le manteau', pour: ['neige'] }, moufles: { nom: 'les moufles', pour: ['neige'] }
  };
  // Quand on propose un habit qui ne va pas : REFUS[le temps qu'il fait][le temps de l'habit]
  var REFUS = {
    soleil: { neige: 'Oh là là, Lou aurait bien trop chaud !', pluie: 'Pas besoin : il ne pleut pas !' },
    pluie: { soleil: 'Ça ne protège pas de la pluie !', neige: 'Il ne fait pas si froid. Cherche ce qui protège de la pluie !' },
    neige: { soleil: 'Brr ! Lou aurait trop froid.', pluie: 'Ça, c’est pour la pluie. Cherche ce qui tient bien chaud !' }
  };

  var P = function (temps, plus) { var o = { t: 'paysage', temps: temps }; for (var k in plus) o[k] = plus[k]; return o; };
  var CASES_ILE = [{ id: 'N', x: 400, y: 112, l: 104, h: 104, nom: 'le nord' }, { id: 'O', x: 196, y: 246, l: 104, h: 104, nom: 'l’ouest' }, { id: 'E', x: 604, y: 246, l: 104, h: 104, nom: 'l’est' }, { id: 'S', x: 400, y: 378, l: 104, h: 104, nom: 'le sud' }];
  var J = function (liste, va) { return liste.map(function (p) { return { id: p, p: p, nom: NOMS[p], va: va[p] || null }; }); };
  var SEMAINE_PLUIE = { t: 'barres', titre: 'La pluie de la semaine', unite: 'mm', max: 20, pas: 2, chiffre: 4, valeurs: [4, 0, 10, 8, 0, 16, 2] };
  var SEMAINE_TEMP = { t: 'courbe', titre: 'La température à 8 heures du matin', unite: '°C', min: -6, max: 8, pas: 1, chiffre: 2, valeurs: [3, 1, -2, -4, 1, 4, 6] };
  var CARTE_ETE = { t: 'ile', meteo: { N: { p: 'pluie', temp: 12 }, S: { p: 'soleil', temp: 24 }, E: { p: 'nuages', temp: 16 }, O: { p: 'vent', temp: 15 } } };
  var CARTE_HIVER = { t: 'ile', meteo: { N: { p: 'neige', temp: -3 }, S: { p: 'eclaircies', temp: 8 }, E: { p: 'brouillard', temp: 2 }, O: { p: 'pluie', temp: 6 } } };

  var CHAPITRES = {
    4: [{ id: 'ciel4', nom: 'Je regarde le ciel', picto: 'soleil' }, { id: 'mesure4', nom: 'Je mesure', picto: 'thermometre' }],
    7: [{ id: 'eau7', nom: 'L’eau voyage', picto: 'goutte' }, { id: 'instruments7', nom: 'Les instruments', picto: 'girouette' }, { id: 'bulletin7', nom: 'Le bulletin', picto: 'micro' }]
  };

  /* ───────────────────────── 4 ans ───────────────────────── */
  var M4 = [
    { id: 'temps', chap: 'ciel4', titre: 'Quel temps fait-il ?', picto: 'soleil', savoir: 'Soleil, nuages, pluie, neige ou vent : chaque jour, le ciel change. C’est la météo !', manches: [
      { type: 'qcm', mode: 'picto', scene: P('soleil'), dis: 'Regarde par la fenêtre. Quel temps fait-il ?', choix: ['soleil', 'pluie', 'neige'], bon: 'soleil', bravo: 'Oui ! Le soleil brille : il fait beau.' },
      { type: 'qcm', mode: 'picto', scene: P('pluie'), dis: 'Et maintenant, quel temps fait-il ?', choix: ['soleil', 'pluie', 'neige'], bon: 'pluie', bravo: 'Oui ! Il pleut : les gouttes tombent des nuages.' },
      { type: 'qcm', mode: 'picto', scene: P('neige', { bonhomme: true }), dis: 'Tout est blanc ! Quel temps fait-il ?', choix: ['pluie', 'neige', 'soleil'], bon: 'neige', bravo: 'Oui ! Il neige : les flocons sont tout blancs et tout froids.' },
      { type: 'qcm', mode: 'picto', scene: P('nuages'), dis: 'Regarde bien le ciel. Quel temps fait-il ?', choix: ['soleil', 'nuages', 'pluie'], bon: 'nuages', bravo: 'Oui ! Le ciel est plein de nuages, mais il ne pleut pas.' },
      { type: 'qcm', mode: 'picto', scene: P('vent', { vent: 1, manche: true }), dis: 'Les feuilles s’envolent ! Quel temps fait-il ?', choix: ['neige', 'vent', 'soleil'], bon: 'vent', bravo: 'Oui ! Il y a du vent : il pousse les feuilles et fait pencher l’arbre.' }
    ] },
    { id: 'habits', chap: 'ciel4', titre: 'J’habille Lou', picto: 'parapluie', savoir: 'Avant de sortir, on regarde le temps qu’il fait : c’est lui qui choisit les habits !', manches: [
      { type: 'habille', temps: 'soleil', bons: ['chapeau', 'lunettes', 'sandales'], autres: ['bonnet', 'moufles', 'parapluie'], dis: 'Il fait très beau. Habille Lou pour le soleil !', bravo: 'Lou est prête ! Le chapeau et les lunettes protègent sa tête et ses yeux du soleil.' },
      { type: 'habille', temps: 'pluie', bons: ['imper', 'bottes', 'parapluie'], autres: ['lunettes', 'sandales', 'echarpe'], dis: 'Il pleut. Habille Lou pour qu’elle reste bien au sec !', bravo: 'Avec l’imperméable, les bottes et le parapluie, Lou peut sauter dans les flaques !' },
      { type: 'habille', temps: 'neige', bons: ['bonnet', 'echarpe', 'manteau', 'moufles', 'bottes'], autres: ['sandales', 'chapeau'], dis: 'Il neige, il fait très froid. Habille Lou bien chaudement !', bravo: 'Bonnet, écharpe, manteau, moufles et bottes : Lou a bien chaud pour jouer dans la neige !' }
    ] },
    { id: 'surprises', chap: 'ciel4', titre: 'Les surprises du ciel', picto: 'orage', savoir: 'L’orage, c’est un éclair dans le ciel, puis le bruit du tonnerre. Vite, on rentre à la maison !', manches: [
      { type: 'qcm', mode: 'picto', scene: P('orage'), dis: 'Oh ! Que se passe-t-il dans le ciel ?', choix: ['orage', 'soleil', 'neige'], bon: 'orage', bravo: 'C’est l’orage ! On voit l’éclair, puis on entend le tonnerre : boum !' },
      { type: 'qcm', mode: 'picto', scene: P('arcenciel'), dis: 'Que vois-tu de toutes les couleurs dans le ciel ?', choix: ['nuages', 'arcenciel', 'neige'], bon: 'arcenciel', bravo: 'Un arc-en-ciel ! Il apparaît quand le soleil brille pendant la pluie.' },
      { type: 'qcm', mode: 'picto', scene: P('brouillard'), dis: 'On ne voit presque plus la maison ! Quel temps fait-il ?', choix: ['brouillard', 'soleil', 'pluie'], bon: 'brouillard', bravo: 'C’est le brouillard : un nuage posé par terre. On ne voit pas loin !' },
      { type: 'qcm', mode: 'scene', dis: 'Où est-ce qu’il neige ? Touche la bonne fenêtre.', choix: [{ id: 'a', scene: P('pluie'), nom: 'la fenêtre où il pleut' }, { id: 'b', scene: P('neige'), nom: 'la fenêtre où il neige' }, { id: 'c', scene: P('soleil'), nom: 'la fenêtre où il fait beau' }], bon: 'b', bravo: 'Oui ! Ici, il neige : tout devient blanc.' },
      { type: 'qcm', mode: 'scene', dis: 'Où y a-t-il du vent ? Touche la bonne fenêtre.', choix: [{ id: 'a', scene: P('vent', { vent: -1 }), nom: 'la fenêtre où il y a du vent' }, { id: 'b', scene: P('nuages'), nom: 'la fenêtre où il y a des nuages' }, { id: 'c', scene: P('neige'), nom: 'la fenêtre où il neige' }], bon: 'a', bravo: 'Oui ! Ici, le vent emporte les feuilles.' },
      { type: 'qcm', mode: 'scene', dis: 'Où gronde l’orage ? Touche la bonne fenêtre.', choix: [{ id: 'a', scene: P('soleil'), nom: 'la fenêtre où il fait beau' }, { id: 'b', scene: P('brouillard'), nom: 'la fenêtre où il y a du brouillard' }, { id: 'c', scene: P('orage'), nom: 'la fenêtre où il y a de l’orage' }], bon: 'c', bravo: 'Oui ! Le ciel est tout noir et l’éclair brille : c’est l’orage.' }
    ] },
    { id: 'arc', chap: 'ciel4', titre: 'L’arc-en-ciel', picto: 'arcenciel', savoir: 'Pour voir un arc-en-ciel, il faut de la pluie et du soleil en même temps.', manches: [
      { type: 'arc', dis: 'Il pleut. Touche le soleil pour qu’il sorte de derrière le nuage !', dis2: 'Un arc-en-ciel ! Colorie-le : touche la même couleur que la bande qui clignote.', bravo: 'Rouge, orange, jaune, vert, bleu, violet : ton arc-en-ciel est magnifique !' },
      { type: 'qcm', mode: 'picto', scene: P('arcenciel'), dis: 'Pour faire un arc-en-ciel, il faut du soleil et…', choix: ['pluie', 'neige', 'vent'], bon: 'pluie', bravo: 'De la pluie ! La lumière du soleil traverse les gouttes et se change en couleurs.' }
    ] },
    { id: 'chaud', chap: 'mesure4', titre: 'Chaud ou froid ?', picto: 'thermometre', savoir: 'Le thermomètre dit s’il fait chaud ou froid : il monte quand il fait chaud, il descend quand il fait froid.', manches: [
      { type: 'regle', vue: 'mare', min: -10, max: 35, pas: 1, val: 15, maxi: 0, dis: 'Fais venir le grand froid ! Glisse le thermomètre tout en bas, vers le flocon.', bravo: 'Brr ! Quand il fait très froid, l’eau de la mare gèle : elle devient de la glace.' },
      { type: 'regle', vue: 'mare', min: -10, max: 35, pas: 1, val: -5, mini: 25, dis: 'Maintenant, fais revenir la chaleur ! Glisse le thermomètre tout en haut, vers le soleil.', bravo: 'Ouf, il fait chaud ! La glace a fondu et les fleurs sont sorties.' },
      { type: 'qcm', mode: 'picto', scene: P('neige', { bonhomme: true }), dis: 'Regarde le bonhomme de neige. Fait-il chaud ou froid ?', choix: ['chaud', 'froid'], bon: 'froid', melange: false, bravo: 'Il fait froid ! Le thermomètre est tout en bas.' },
      { type: 'qcm', mode: 'picto', scene: P('soleil'), dis: 'Et ici, au grand soleil : fait-il chaud ou froid ?', choix: ['chaud', 'froid'], bon: 'chaud', melange: false, bravo: 'Il fait chaud ! Le thermomètre est monté tout en haut.' },
      { type: 'qcm', mode: 'picto', scene: P('soleil'), dis: 'Quel thermomètre montre qu’il fait très chaud ?', choix: ['thermoBas', 'thermoMilieu', 'thermoHaut'], bon: 'thermoHaut', bravo: 'Oui ! Plus il fait chaud, plus le rouge monte haut.' }
    ] },
    { id: 'vent', chap: 'mesure4', titre: 'D’où vient le vent ?', picto: 'manche', savoir: 'La manche à air est une grande chaussette : elle montre d’où vient le vent, et s’il souffle fort.', manches: [
      { type: 'qcm', mode: 'picto', scene: P('vent', { vent: 1, manche: true }), dis: 'Le vent pousse les feuilles. Quel nuage souffle ? Touche-le !', choix: ['souffleG', 'souffleD'], bon: 'souffleG', melange: false, bravo: 'Oui ! Le vent vient de ce côté, et il pousse tout vers l’autre côté.' },
      { type: 'qcm', mode: 'picto', scene: P('vent', { vent: -1, manche: true }), dis: 'Le vent a changé ! Quel nuage souffle maintenant ?', choix: ['souffleG', 'souffleD'], bon: 'souffleD', melange: false, bravo: 'Bravo ! Regarde la manche à air : elle s’envole du côté où va le vent.' },
      { type: 'qcm', mode: 'picto', scene: P('vent', { vent: 1, manche: true, force: 1 }), dis: 'Regarde bien la manche à air et l’arbre. Quel nuage souffle ?', choix: ['souffleG', 'souffleD'], bon: 'souffleG', melange: false, bravo: 'Oui ! La manche à air est une chaussette qui montre le vent.' },
      { type: 'qcm', mode: 'scene', dis: 'Où y a-t-il beaucoup de vent ? Touche la bonne fenêtre.', choix: [{ id: 'a', scene: P('soleil', { manche: true, force: 0 }), nom: 'la fenêtre sans vent' }, { id: 'b', scene: P('vent', { vent: 1, manche: true, force: 2 }), nom: 'la fenêtre avec beaucoup de vent' }], bon: 'b', bravo: 'Oui ! Quand le vent souffle fort, la manche à air est toute droite.' },
      { type: 'qcm', mode: 'scene', dis: 'Où n’y a-t-il pas de vent du tout ?', choix: [{ id: 'a', scene: P('vent', { vent: -1, manche: true, force: 2 }), nom: 'la fenêtre avec beaucoup de vent' }, { id: 'b', scene: P('soleil', { manche: true, force: 0 }), nom: 'la fenêtre sans vent' }, { id: 'c', scene: P('vent', { vent: 1, manche: true, force: 1 }), nom: 'la fenêtre avec un peu de vent' }], bon: 'b', bravo: 'Oui ! Sans vent, la manche à air pend comme une chaussette vide.' }
    ] },
    { id: 'pluie', chap: 'mesure4', titre: 'Je fabrique la pluie', picto: 'goutte', savoir: 'Le soleil chauffe la mer, l’eau monte dans le ciel et fait des nuages. Puis il pleut, et l’eau retourne à la mer.', manches: [
      { type: 'sim', etapes: ['Touche le soleil pour chauffer la mer !', 'L’eau chauffe et monte dans le ciel : elle fait un nuage ! Touche le nuage, le vent l’emporte.', 'Le nuage est tout gris, plein de gouttes. Touche-le pour faire tomber la pluie !'],
        bravo: 'Il pleut ! L’eau coule dans la rivière et retourne à la mer. Et tout recommence !' },
      { type: 'qcm', mode: 'picto', scene: { t: 'cycle' }, dis: 'Qu’est-ce qui chauffe l’eau de la mer ?', choix: ['soleil', 'neige', 'vent'], bon: 'soleil', bravo: 'C’est le soleil ! Sa chaleur fait monter l’eau dans le ciel.' },
      { type: 'qcm', mode: 'picto', scene: P('pluie'), dis: 'D’où tombe la pluie ?', choix: ['soleil', 'nuages', 'arcenciel'], bon: 'nuages', bravo: 'La pluie tombe des nuages : ils sont faits de toutes petites gouttes d’eau.' },
      { type: 'qcm', mode: 'picto', scene: { t: 'cycle' }, dis: 'Où va l’eau de la rivière ?', choix: ['mer', 'soleil', 'nuages'], bon: 'mer', bravo: 'La rivière coule jusqu’à la mer.' }
    ] },
    { id: 'range', chap: 'mesure4', titre: 'Chaque chose à sa place', picto: 'flocon', savoir: 'La luge et le bonnet pour la neige, le chapeau et le seau pour le soleil : à chaque temps ses affaires.', manches: [
      { type: 'pose', bacs: true, scene: { t: 'deux', a: P('soleil'), b: P('neige', { bonhomme: true }) }, dis: 'Range chaque chose : pour le soleil, ou pour la neige ?',
        cases: [{ id: 'a', x: 210, y: 250, l: 368, h: 476, nom: 'le soleil' }, { id: 'b', x: 590, y: 250, l: 368, h: 476, nom: 'la neige' }],
        jetons: [{ id: 'chapeau', h: 'chapeau', nom: 'le chapeau de soleil', va: 'a' }, { id: 'bonnet', h: 'bonnet', nom: 'le bonnet', va: 'b' }, { id: 'seau', p: 'seau', nom: 'le seau de plage', va: 'a' }, { id: 'luge', p: 'luge', nom: 'la luge', va: 'b' }, { id: 'glace', p: 'glace', nom: 'le cornet de glace', va: 'a' }, { id: 'moufles', h: 'moufles', nom: 'les moufles', va: 'b' }],
        bravo: 'Tout est rangé ! Le chapeau, le seau et la glace pour le soleil. Le bonnet, la luge et les moufles pour la neige.' },
      { type: 'pose', bacs: true, scene: { t: 'deux', a: P('pluie'), b: P('soleil') }, dis: 'Et maintenant : pour la pluie, ou pour le soleil ?',
        cases: [{ id: 'a', x: 210, y: 250, l: 368, h: 476, nom: 'la pluie' }, { id: 'b', x: 590, y: 250, l: 368, h: 476, nom: 'le soleil' }],
        jetons: [{ id: 'parapluie', h: 'parapluie', nom: 'le parapluie', va: 'a' }, { id: 'lunettes', h: 'lunettes', nom: 'les lunettes de soleil', va: 'b' }, { id: 'imper', h: 'imper', nom: 'l’imperméable', va: 'a' }, { id: 'sandales', h: 'sandales', nom: 'les sandales', va: 'b' }, { id: 'bottes', h: 'bottes', nom: 'les bottes', va: 'a' }, { id: 'chapeau', h: 'chapeau', nom: 'le chapeau de soleil', va: 'b' }],
        bravo: 'Bravo ! Parapluie, imperméable et bottes pour la pluie. Lunettes, sandales et chapeau pour le soleil.' }
    ] }
  ];

  /* ───────────────────────── 7 ans ───────────────────────── */
  var M7 = [
    { id: 'etats', chap: 'eau7', titre: 'Glace, eau, vapeur', picto: 'glacon', savoir: 'L’eau a trois états : solide (la glace) à 0 °C et en dessous, liquide entre 0 et 100 °C, gaz (la vapeur d’eau) quand elle bout à 100 °C.', manches: [
      { type: 'regle', vue: 'bocal', min: -20, max: 120, pas: 5, val: 20, maxi: 0, dis: 'Voici de l’eau à 20 °C. Refroidis-la jusqu’à ce qu’elle gèle !', bravo: 'À 0 °C, l’eau gèle : elle devient solide. C’est de la glace.' },
      { type: 'regle', vue: 'bocal', min: -20, max: 120, pas: 5, val: -15, mini: 5, maxi: 95, dis: 'Réchauffe la glace pour la faire fondre, mais sans faire bouillir l’eau.', bravo: 'Au-dessus de 0 °C, la glace fond : l’eau redevient liquide.' },
      { type: 'regle', vue: 'bocal', min: -20, max: 120, pas: 5, val: 20, mini: 100, dis: 'Chauffe l’eau jusqu’à ce qu’elle bouille !', bravo: 'À 100 °C, l’eau bout : elle se change en vapeur d’eau, un gaz invisible. Le petit nuage blanc au-dessus, ce sont déjà des gouttelettes.' },
      { type: 'qcm', scene: { t: 'image', p: 'glacon' }, dis: 'À quelle température l’eau gèle-t-elle ?', choix: ['0 °C', '10 °C', '100 °C'], bon: '0 °C', melange: false, bravo: '0 °C : c’est la température où l’eau devient de la glace… et où la glace commence à fondre.' },
      { type: 'qcm', scene: { t: 'image', p: 'flocon' }, dis: 'La neige et les glaçons, c’est de l’eau à l’état…', choix: ['solide', 'liquide', 'gazeux'], bon: 'solide', bravo: 'Solide ! Un flocon de neige est fait de minuscules cristaux de glace.' },
      { type: 'qcm', scene: { t: 'image', p: 'linge' }, dis: 'Le linge mouillé sèche au soleil. Où part l’eau ?', choix: ['Elle s’évapore dans l’air', 'Elle gèle', 'Elle tombe par terre'], bon: 'Elle s’évapore dans l’air', bravo: 'L’eau s’évapore : elle se change peu à peu en vapeur invisible. Pas besoin de bouillir pour ça !' }
    ] },
    { id: 'cycle', chap: 'eau7', titre: 'Le cycle de l’eau', picto: 'cycle', savoir: 'Évaporation, condensation, précipitations, ruissellement : l’eau voyage sans fin entre la mer, le ciel et la terre.', manches: [
      { type: 'sim', mots: true, etapes: ['Le Soleil chauffe la mer. Touche-le trois fois pour lancer l’évaporation !', 'En montant, la vapeur d’eau refroidit et se change en gouttelettes : c’est la condensation. Un nuage est né ! Touche-le : le vent le pousse vers la montagne.', 'Les gouttelettes grossissent et deviennent trop lourdes. Touche le nuage pour déclencher les précipitations !'],
        bravo: 'Il pleut sur la montagne ! L’eau ruisselle, rejoint la rivière, puis la mer… et le cycle recommence.' },
      { type: 'pose', scene: { t: 'cycle', fleches: true, fige: true }, dis: 'Place chaque mot sur la bonne flèche du cycle de l’eau.',
        cases: [{ id: 'evaporation', x: 182, y: 286, l: 196, h: 54, nom: 'la flèche 1, au-dessus de la mer' }, { id: 'condensation', x: 336, y: 100, l: 196, h: 54, nom: 'la flèche 2, vers le nuage' }, { id: 'precipitations', x: 694, y: 264, l: 196, h: 54, nom: 'la flèche 3, sous le nuage' }, { id: 'ruissellement', x: 600, y: 456, l: 196, h: 54, nom: 'la flèche 4, le long de la rivière' }],
        jetons: [{ id: 'precipitations', txt: 'précipitations', va: 'precipitations' }, { id: 'evaporation', txt: 'évaporation', va: 'evaporation' }, { id: 'ruissellement', txt: 'ruissellement', va: 'ruissellement' }, { id: 'condensation', txt: 'condensation', va: 'condensation' }],
        bravo: 'Évaporation, condensation, précipitations, ruissellement : tu connais le grand voyage de l’eau !' },
      { type: 'qcm', scene: { t: 'cycle', fleches: true, fige: true }, dis: 'Qu’est-ce qui fait s’évaporer l’eau de la mer ?', choix: ['La chaleur du Soleil', 'Le froid de la nuit', 'Les vagues'], bon: 'La chaleur du Soleil', bravo: 'C’est la chaleur du Soleil : il est le moteur du cycle de l’eau.' },
      { type: 'qcm', scene: { t: 'nuage', type: 'cumulus' }, dis: 'De quoi est fait un nuage ?', choix: ['De minuscules gouttes d’eau ou cristaux de glace', 'De fumée', 'De vapeur d’eau invisible seulement'], bon: 'De minuscules gouttes d’eau ou cristaux de glace', bravo: 'Un nuage, ce sont des milliards de gouttelettes ou de cristaux de glace, si légers qu’ils flottent dans l’air.' },
      { type: 'qcm', scene: P('neige'), dis: 'La pluie, la neige et la grêle sont des…', choix: ['précipitations', 'évaporations', 'condensations'], bon: 'précipitations', bravo: 'Tout ce qui tombe des nuages s’appelle des précipitations : la pluie, la neige, la grêle.' },
      { type: 'qcm', scene: { t: 'cycle', fleches: true, fige: true }, dis: 'L’eau qui tombe aujourd’hui vient-elle d’être fabriquée ?', choix: ['Non, c’est toujours la même eau qui voyage', 'Oui, les nuages en fabriquent chaque jour'], bon: 'Non, c’est toujours la même eau qui voyage', bravo: 'C’est la même eau qui tourne depuis des milliards d’années. Les dinosaures ont bu la même que toi !' }
    ] },
    { id: 'nuages', chap: 'eau7', titre: 'Le nom des nuages', picto: 'nuages', savoir: 'Cumulus dodu de beau temps, stratus en nappe grise, cirrus en cheveux tout là-haut, cumulonimbus géant de l’orage.', manches: [
      { type: 'qcm', scene: { t: 'nuage', type: 'cumulus' }, dis: 'Ce nuage ressemble à un gros chou-fleur blanc. Comment s’appelle-t-il ?', choix: ['cumulus', 'cirrus', 'stratus'], bon: 'cumulus', bravo: 'C’est un cumulus : un nuage de beau temps, bien dodu, à la base toute plate.' },
      { type: 'qcm', scene: { t: 'nuage', type: 'cirrus' }, dis: 'Ces nuages très hauts ressemblent à des cheveux blancs. Ce sont des…', choix: ['stratus', 'cumulus', 'cirrus'], bon: 'cirrus', bravo: 'Les cirrus flottent très haut, à plus de 6 km, là où il gèle : ils sont faits de cristaux de glace.' },
      { type: 'qcm', scene: { t: 'nuage', type: 'stratus' }, dis: 'Ce nuage forme une couche grise et basse, comme un couvercle. C’est un…', choix: ['cirrus', 'stratus', 'cumulus'], bon: 'stratus', bravo: 'Le stratus est une nappe grise toute plate. Il donne parfois de la bruine, une pluie très fine.' },
      { type: 'qcm', scene: { t: 'nuage', type: 'cumulonimbus' }, dis: 'Ce nuage géant monte très haut, et son sommet s’étale comme une enclume. C’est un…', choix: ['cumulonimbus', 'cumulus', 'cirrus'], bon: 'cumulonimbus', bravo: 'Le cumulonimbus est le nuage de l’orage : il apporte éclairs, grosses averses et parfois de la grêle.' },
      { type: 'qcm', mode: 'scene', dis: 'Quel nuage annonce l’orage ?', choix: [{ id: 'a', scene: { t: 'nuage', type: 'cumulus' }, nom: 'le cumulus' }, { id: 'b', scene: { t: 'nuage', type: 'cirrus' }, nom: 'les cirrus' }, { id: 'c', scene: { t: 'nuage', type: 'cumulonimbus' }, nom: 'le cumulonimbus' }], bon: 'c', bravo: 'Oui, le cumulonimbus ! Quand tu vois sa grande tour sombre, l’orage n’est pas loin.' },
      { type: 'qcm', scene: { t: 'etages' }, dis: 'Regarde le schéma. Quels nuages flottent le plus haut ?', choix: ['les cirrus', 'les stratus', 'les cumulus'], bon: 'les cirrus', bravo: 'Les cirrus sont les plus hauts. Le cumulonimbus, lui, est si grand qu’il traverse tous les étages !' }
    ] },
    { id: 'thermo', chap: 'instruments7', titre: 'Lire le thermomètre', picto: 'thermometre', savoir: 'Le thermomètre mesure la température en degrés Celsius (°C). En dessous de 0 °C, il gèle : on écrit −1, −2, −3…', manches: [
      { type: 'qcm', scene: { t: 'lecture', min: 0, max: 30, val: 12 }, dis: 'Quelle température indique le thermomètre ?', choix: ['12 °C', '14 °C', '22 °C'], bon: '12 °C', bravo: '12 °C : chaque petit trait compte pour 1 degré.' },
      { type: 'qcm', scene: { t: 'lecture', min: 10, max: 40, val: 27 }, dis: 'Et maintenant, quelle température fait-il ?', choix: ['25 °C', '27 °C', '32 °C'], bon: '27 °C', bravo: '27 °C : une belle journée d’été !' },
      { type: 'qcm', scene: { t: 'lecture', min: -15, max: 15, val: -4 }, dis: 'Attention, le liquide est descendu sous le zéro ! Quelle température fait-il ?', choix: ['4 °C', '−4 °C', '−6 °C'], bon: '−4 °C', bravo: '−4 °C : en dessous de zéro, on compte en descendant. Il gèle !' },
      { type: 'regle', vue: 'mare', min: -15, max: 15, pas: 1, val: 5, exact: -7, dis: 'Cette nuit, il a fait −7 °C. Règle le thermomètre sur −7 °C, puis valide.', bravo: '−7 °C : sept degrés en dessous de zéro. La mare est toute gelée !' },
      { type: 'regle', vue: 'mare', min: 0, max: 30, pas: 1, val: 8, exact: 19, dis: 'L’après-midi, il fait 19 °C. Règle le thermomètre sur 19 °C, puis valide.', bravo: '19 °C : une température douce, parfaite pour jouer dehors.' },
      { type: 'qcm', scene: { t: 'thermos', min: -15, max: 15, liste: [{ nom: 'lundi', val: -3 }, { nom: 'mardi', val: -8 }] }, dis: 'Quel jour a-t-il fait le plus froid ?', choix: ['lundi', 'mardi'], bon: 'mardi', melange: false, bravo: '−8 °C est plus froid que −3 °C : plus on descend sous zéro, plus il fait froid.' },
      { type: 'qcm', scene: { t: 'thermos', min: -10, max: 20, liste: [{ nom: 'le matin', val: -2 }, { nom: 'l’après-midi', val: 5 }] }, dis: 'Du matin à l’après-midi, de combien de degrés la température est-elle montée ?', choix: ['3 degrés', '5 degrés', '7 degrés'], bon: '7 degrés', melange: false, bravo: 'De −2 à 0, il y a 2 degrés. De 0 à 5, il y en a 5. En tout : 7 degrés.' },
      { type: 'qcm', scene: { t: 'image', p: 'abri' }, dis: 'Où place-t-on le thermomètre pour mesurer la température de l’air ?', choix: ['À l’ombre, dans un abri', 'En plein soleil', 'Près du radiateur'], bon: 'À l’ombre, dans un abri', bravo: 'Les météorologues mesurent toujours à l’ombre, dans un abri blanc bien aéré, à 1,50 m du sol.' }
    ] },
    { id: 'pluvio', chap: 'instruments7', titre: 'Le pluviomètre', picto: 'pluviometre', savoir: 'Le pluviomètre récolte la pluie. On la mesure en millimètres : 1 mm de pluie, c’est 1 litre d’eau sur chaque mètre carré.', manches: [
      { type: 'qcm', scene: { t: 'pluvio', mm: 12 }, dis: 'Le pluviomètre a récolté la pluie. Combien de millimètres est-il tombé ?', choix: ['10 mm', '12 mm', '20 mm'], bon: '12 mm', melange: false, bravo: '12 mm : sur chaque mètre carré de sol, il est tombé 12 litres d’eau !' },
      { type: 'qcm', scene: { t: 'pluvio', mm: 25 }, dis: 'Gros orage cette nuit ! Combien est-il tombé ?', choix: ['20 mm', '25 mm', '30 mm'], bon: '25 mm', melange: false, bravo: '25 mm en une nuit : c’est une très grosse averse.' },
      { type: 'qcm', scene: SEMAINE_PLUIE, calcul: 'max', dis: 'Voici la pluie de toute la semaine. Quel jour a-t-il plu le plus ?', choix: ['mercredi', 'jeudi', 'samedi'], bon: 'samedi', melange: false, bravo: 'Samedi : la barre la plus haute, 16 mm.' },
      { type: 'qcm', scene: SEMAINE_PLUIE, calcul: 'val:3', dis: 'Combien de millimètres est-il tombé jeudi ?', choix: ['6 mm', '8 mm', '12 mm'], bon: '8 mm', melange: false, bravo: '8 mm : le haut de la barre de jeudi arrive juste sur le trait du 8.' },
      { type: 'qcm', scene: SEMAINE_PLUIE, calcul: 'zeros', dis: 'Quels jours n’a-t-il pas plu du tout ?', choix: ['lundi et dimanche', 'mardi et vendredi', 'mercredi et samedi'], bon: 'mardi et vendredi', bravo: 'Mardi et vendredi : pas de barre, 0 mm. Le pluviomètre est resté vide.' },
      { type: 'qcm', scene: SEMAINE_PLUIE, calcul: 'somme:0+6', dis: 'Combien est-il tombé en tout, lundi et dimanche ?', choix: ['4 mm', '6 mm', '8 mm'], bon: '6 mm', melange: false, bravo: '4 mm lundi et 2 mm dimanche : 6 mm en tout.' },
      { type: 'qcm', scene: SEMAINE_PLUIE, calcul: 'total', dis: 'Défi ! Combien est-il tombé pendant toute la semaine ?', choix: ['30 mm', '36 mm', '40 mm'], bon: '40 mm', melange: false, bravo: '4 + 10 + 8 + 16 + 2 = 40 mm. Un vrai relevé de météorologue !' }
    ] },
    { id: 'vent', chap: 'instruments7', titre: 'La girouette', picto: 'girouette', savoir: 'La girouette pointe vers l’endroit d’où vient le vent. Un vent d’ouest vient de l’ouest et pousse les nuages vers l’est.', manches: [
      { type: 'pose', scene: { t: 'rose' }, dis: 'Place les quatre points cardinaux sur la rose des vents.',
        cases: [{ id: 'N', x: 400, y: 50, l: 132, h: 60, nom: 'en haut' }, { id: 'E', x: 644, y: 250, l: 132, h: 60, nom: 'à droite' }, { id: 'S', x: 400, y: 450, l: 132, h: 60, nom: 'en bas' }, { id: 'O', x: 156, y: 250, l: 132, h: 60, nom: 'à gauche' }],
        jetons: [{ id: 'E', txt: 'est', va: 'E' }, { id: 'S', txt: 'sud', va: 'S' }, { id: 'O', txt: 'ouest', va: 'O' }, { id: 'N', txt: 'nord', va: 'N' }],
        bravo: 'Nord en haut, sud en bas, est à droite, ouest à gauche : comme sur les cartes.' },
      { type: 'qcm', scene: { t: 'girouette', de: 'O' }, dis: 'La flèche de la girouette pointe vers l’endroit d’où vient le vent. D’où vient-il ?', choix: ['du nord', 'de l’est', 'du sud', 'de l’ouest'], bon: 'de l’ouest', melange: false, bravo: 'La flèche pointe vers l’ouest : c’est un vent d’ouest. En France, il apporte souvent la pluie de l’océan.' },
      { type: 'qcm', scene: { t: 'girouette', de: 'N' }, dis: 'Le vent a tourné ! D’où vient-il maintenant ?', choix: ['du nord', 'de l’est', 'du sud', 'de l’ouest'], bon: 'du nord', melange: false, bravo: 'Vent du nord ! En France, il apporte souvent de l’air froid.' },
      { type: 'qcm', scene: { t: 'girouette', de: 'S' }, dis: 'Et cette fois, d’où vient le vent ?', choix: ['du nord', 'de l’est', 'du sud', 'de l’ouest'], bon: 'du sud', melange: false, bravo: 'Vent du sud ! En France, il apporte souvent de l’air doux.' },
      { type: 'qcm', scene: { t: 'girouette', de: 'E' }, dis: 'Le vent vient de l’est. Vers où pousse-t-il les nuages ?', choix: ['vers l’est', 'vers l’ouest', 'vers le nord'], bon: 'vers l’ouest', bravo: 'Vers l’ouest ! Le vent pousse les nuages à l’opposé de l’endroit d’où il vient.' },
      { type: 'qcm', mode: 'scene', dis: 'Quelle manche à air montre le vent le plus fort ?', choix: [{ id: 'a', scene: P('soleil', { manche: true, force: 0 }), nom: 'la manche à air qui pend' }, { id: 'b', scene: P('vent', { vent: 1, manche: true, force: 1 }), nom: 'la manche à air à moitié levée' }, { id: 'c', scene: P('vent', { vent: 1, manche: true, force: 2 }), nom: 'la manche à air toute droite' }], bon: 'c', bravo: 'Plus le vent est fort, plus la manche à air se gonfle et se tend à l’horizontale.' },
      { type: 'qcm', scene: { t: 'image', p: 'anemometre' }, dis: 'Quel instrument mesure la vitesse du vent ?', choix: ['l’anémomètre', 'le thermomètre', 'le pluviomètre'], bon: 'l’anémomètre', bravo: 'L’anémomètre ! Ses petites coupelles tournent d’autant plus vite que le vent est fort.' }
    ] },
    { id: 'releve', chap: 'instruments7', titre: 'Le relevé de la semaine', picto: 'courbe', savoir: 'En notant la température chaque jour à la même heure, on peut tracer une courbe et comparer les jours.', manches: [
      { type: 'qcm', scene: SEMAINE_TEMP, calcul: 'min', dis: 'Voici la température relevée chaque matin. Quel matin a été le plus froid ?', choix: ['mercredi', 'jeudi', 'vendredi'], bon: 'jeudi', melange: false, bravo: 'Jeudi : le point le plus bas de la courbe, −4 °C.' },
      { type: 'qcm', scene: SEMAINE_TEMP, calcul: 'val:2', dis: 'Quelle température faisait-il mercredi matin ?', choix: ['2 °C', '−2 °C', '−4 °C'], bon: '−2 °C', bravo: '−2 °C : le point de mercredi est sous la ligne du zéro.' },
      { type: 'qcm', scene: SEMAINE_TEMP, calcul: 'negatifs', dis: 'Quels matins a-t-il gelé, en dessous de 0 °C ?', choix: ['lundi et mardi', 'mercredi et jeudi', 'samedi et dimanche'], bon: 'mercredi et jeudi', bravo: 'Mercredi et jeudi : les deux points sont dans la zone bleue, sous zéro.' },
      { type: 'qcm', scene: SEMAINE_TEMP, calcul: 'max', dis: 'Quel matin a été le plus doux ?', choix: ['lundi', 'samedi', 'dimanche'], bon: 'dimanche', melange: false, bravo: 'Dimanche, avec 6 °C : le point le plus haut de la courbe.' },
      { type: 'qcm', scene: SEMAINE_TEMP, calcul: 'ecart:3-6', dis: 'De jeudi à dimanche, la température…', choix: ['est montée de 2 degrés', 'est montée de 10 degrés', 'a baissé de 10 degrés'], bon: 'est montée de 10 degrés', bravo: 'De −4 à 0, il y a 4 degrés. De 0 à 6, il y en a 6. En tout : 10 degrés de plus !' },
      { type: 'qcm', scene: { t: 'image', p: 'abri' }, dis: 'Pourquoi relève-t-on la température chaque jour à la même heure ?', choix: ['Pour pouvoir comparer les jours entre eux', 'Parce que le thermomètre s’arrête la nuit', 'Pour aller plus vite'], bon: 'Pour pouvoir comparer les jours entre eux', bravo: 'Il fait presque toujours plus frais le matin que l’après-midi : pour comparer, il faut mesurer à la même heure.' }
    ] },
    { id: 'orage', chap: 'bulletin7', titre: 'L’orage', picto: 'orage', savoir: 'On voit l’éclair avant d’entendre le tonnerre, car la lumière va bien plus vite que le son. 3 secondes d’écart, c’est environ 1 km.', manches: [
      { type: 'orage', n: 3, choix: ['2', '3', '4'], bon: '3', dis: 'Lance l’éclair, puis compte les secondes jusqu’au tonnerre : un point par seconde.', dis2: 'Combien de secondes entre l’éclair et le tonnerre ?', bravo: '3 secondes ! La lumière de l’éclair arrive tout de suite, mais le son du tonnerre voyage bien moins vite.' },
      { type: 'orage', n: 6, choix: ['5', '6', '7'], bon: '6', dis: 'Un autre éclair ! Compte encore les secondes.', dis2: 'Combien de secondes cette fois ?', bravo: '6 secondes. Le son met environ 3 secondes pour parcourir 1 kilomètre.' },
      { type: 'qcm', scene: { t: 'orage' }, dis: '3 secondes, c’est environ 1 km. Si tu comptes 6 secondes, l’orage est à environ…', choix: ['1 km', '2 km', '6 km'], bon: '2 km', melange: false, bravo: '2 km : 3 secondes pour le premier kilomètre, 3 secondes pour le deuxième.' },
      { type: 'orage', n: 9, choix: ['8', '9', '10'], bon: '9', dis: 'Encore un éclair, plus loin. Compte bien !', dis2: 'Combien de secondes as-tu comptées ?', bravo: '9 secondes : cet éclair est tombé loin d’ici.' },
      { type: 'qcm', scene: { t: 'orage' }, dis: '9 secondes entre l’éclair et le tonnerre : l’orage est à environ…', choix: ['1 km', '3 km', '9 km'], bon: '3 km', melange: false, bravo: '3 km : 3 secondes par kilomètre, et 3 + 3 + 3 = 9.' },
      { type: 'qcm', scene: { t: 'orage' }, dis: 'On compte 9 secondes, puis 6, puis 3. L’orage…', choix: ['se rapproche', 's’éloigne', 'ne bouge pas'], bon: 'se rapproche', bravo: 'Il se rapproche : de moins en moins de secondes, c’est de moins en moins de kilomètres.' },
      { type: 'qcm', scene: { t: 'orage' }, dis: 'Pendant un orage, où se met-on à l’abri ?', choix: ['Dans une maison ou une voiture', 'Sous un grand arbre', 'Au milieu d’un champ'], bon: 'Dans une maison ou une voiture', bravo: 'Dans une maison ou une voiture fermée ! Jamais sous un arbre : la foudre tombe souvent sur ce qui est haut.' }
    ] },
    { id: 'carte', chap: 'bulletin7', titre: 'Lire la carte météo', picto: 'carte', savoir: 'Sur une carte météo, chaque dessin montre le temps prévu à un endroit, avec la température juste à côté.', manches: [
      { type: 'qcm', scene: CARTE_ETE, dis: 'Voici la carte météo de l’île aux Nuages. Où pleut-il ?', choix: ['au nord', 'au sud', 'à l’est', 'à l’ouest'], bon: 'au nord', melange: false, bravo: 'Au nord : le nuage avec des gouttes annonce la pluie.' },
      { type: 'qcm', scene: CARTE_ETE, dis: 'Où fait-il le plus chaud ?', choix: ['au nord', 'au sud', 'à l’est', 'à l’ouest'], bon: 'au sud', melange: false, bravo: 'Au sud : 24 °C sous un beau soleil. C’est la plus haute température de la carte.' },
      { type: 'qcm', scene: CARTE_ETE, dis: 'Quel temps fait-il à l’est ?', choix: ['ensoleillé', 'nuageux', 'pluvieux'], bon: 'nuageux', bravo: 'À l’est, le ciel est nuageux, mais il ne pleut pas.' },
      { type: 'qcm', scene: CARTE_HIVER, dis: 'Nouvelle carte, en hiver ! Où peut-on sortir la luge ?', choix: ['au nord', 'au sud', 'à l’est', 'à l’ouest'], bon: 'au nord', melange: false, bravo: 'Au nord : il neige, et il fait −3 °C.' },
      { type: 'qcm', scene: CARTE_HIVER, dis: 'Où faut-il rouler tout doucement, parce qu’on ne voit pas loin ?', choix: ['au nord', 'au sud', 'à l’est', 'à l’ouest'], bon: 'à l’est', melange: false, bravo: 'À l’est : les traits horizontaux annoncent du brouillard.' },
      { type: 'qcm', scene: CARTE_HIVER, dis: 'Combien de degrés d’écart y a-t-il entre le nord et le sud ?', choix: ['5 degrés', '8 degrés', '11 degrés'], bon: '11 degrés', melange: false, bravo: 'De −3 à 0, il y a 3 degrés. De 0 à 8, il y en a 8. En tout : 11 degrés d’écart.' }
    ] },
    { id: 'bulletin', chap: 'bulletin7', titre: 'À toi le bulletin !', picto: 'micro', savoir: 'Les météorologues rassemblent des milliers de mesures pour prévoir le temps… puis ils l’annoncent dans le bulletin météo.', manches: [
      { type: 'pose', bulletin: true, scene: { t: 'ile' }, dis: 'Prépare la carte : de la pluie au nord, du soleil au sud.', cases: [CASES_ILE[0], CASES_ILE[3]], jetons: J(['soleil', 'neige', 'pluie', 'vent'], { pluie: 'N', soleil: 'S' }) },
      { type: 'pose', bulletin: true, scene: { t: 'ile' }, dis: 'Du vent à l’ouest, des nuages à l’est, de la neige au nord et des éclaircies au sud.', cases: CASES_ILE, jetons: J(['nuages', 'eclaircies', 'pluie', 'neige', 'vent', 'orage'], { vent: 'O', nuages: 'E', neige: 'N', eclaircies: 'S' }) },
      { type: 'pose', bulletin: true, scene: { t: 'ile' }, dis: 'De l’orage au sud, de la pluie à l’ouest, du soleil à l’est et du brouillard au nord.', cases: CASES_ILE, jetons: J(['pluie', 'brouillard', 'soleil', 'neige', 'orage', 'nuages'], { orage: 'S', pluie: 'O', soleil: 'E', brouillard: 'N' }) },
      { type: 'pose', bulletin: true, libre: true, scene: { t: 'ile' }, dis: 'À toi ! Invente la météo de demain : pose un dessin dans chaque région, puis passe à l’antenne.', cases: CASES_ILE, jetons: J(['soleil', 'eclaircies', 'nuages', 'pluie', 'orage', 'neige', 'vent', 'brouillard'], {}) }
    ] }
  ];

  var M = { NOMS: NOMS, BULLETIN: BULLETIN, REGIONS: REGIONS, HABITS: HABITS, REFUS: REFUS, CHAPITRES: CHAPITRES, MISSIONS: { 4: M4, 7: M7 },
    COULEURS: [{ id: 'rouge', c: '#e8483a' }, { id: 'orange', c: '#f58a1f' }, { id: 'jaune', c: '#ffd23f' }, { id: 'vert', c: '#4fae5a' }, { id: 'bleu', c: '#3f8fe0' }, { id: 'violet', c: '#8a5cc7' }] };
  if (typeof module !== 'undefined' && module.exports) module.exports = M; else window.Meteo = M;
})();
